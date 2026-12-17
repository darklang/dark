/// What every sink shares: rendering `Stdlib.Secret.Piece`s to bytes, after checking this
/// machine's grant. The bytes go straight to the sink (a request, a key, an
/// env); nothing here hands one back to Dark.
module LibExecution.SecretUse

open Prelude
open LibExecution.RuntimeTypes

module Permission = LibExecution.Permissions
module Vault = LibExecution.HostSecrets
module Dval = LibExecution.Dval
module VT = LibExecution.ValueType

type Target = Permission.SecretTarget

/// Why a use failed. Never holds a value; Dark words it.
type UseError =
  | NotSet of SecretRef
  | BadValue of SecretRef * version : int64 * problem : string
  | VaultUnreadable of string

/// Which version of which secret a sink used.
type Use = { secret : SecretRef; version : int64 }

type Piece =
  | Plain of string
  | Value of SecretRef
  | Base64 of List<Piece>

/// The secret a `DSecret` names, as the package manager knows it: the Dval's own copy is not
/// trusted.
let resolve (state : ExecutionState) (s : SecretRef) : SecretRef =
  match state.values.secret s.hash with
  | Some declared -> declared
  | None -> Exception.raiseInternal "a secret whose declaration is not known" []

let rec pieceOfDval (state : ExecutionState) (dv : Dval) : Piece =
  match dv with
  | DEnum(_, _, _, "Plain", [ DString s ]) -> Plain s
  | DEnum(_, _, _, "Value", [ DSecret s ]) -> Value(resolve state s)
  | DEnum(_, _, _, "Base64", [ DList(_, Items items) ]) ->
    Base64(items |> List.map (pieceOfDval state))
  | _ -> Exception.raiseInternal "not a Stdlib.Secret.Piece" []

let piecesOfDval (state : ExecutionState) (dv : Dval) : List<Piece> =
  match dv with
  | DList(_, Items items) -> items |> List.map (pieceOfDval state)
  | _ -> Exception.raiseInternal "not a list of Stdlib.Secret.Piece" []

/// <param pieces> as bytes, and the versions used. Each secret has to be granted for
/// <param target> here; a refused grant raises, as every other permission does.
let render
  (check : SecretRef -> Option<Target> -> unit)
  (vault : Lazy<Result<Vault.Vault, string>>)
  (target : Option<Target>)
  (pieces : List<Piece>)
  : Result<byte[] * List<Use>, UseError> =
  let rec go (pieces : List<Piece>) : Result<List<byte[]> * List<Use>, UseError> =
    pieces
    |> List.fold
      (fun acc piece ->
        match acc with
        | Error e -> Error e
        | Ok(chunks, uses) ->
          match piece with
          | Plain s -> Ok(System.Text.Encoding.UTF8.GetBytes s :: chunks, uses)
          | Value s ->
            check s target
            match vault.Force() with
            | Error e -> Error(VaultUnreadable e)
            | Ok v ->
              match Vault.current s.key v with
              | None -> Error(NotSet s)
              | Some version ->
                Ok(
                  version.value :: chunks,
                  { secret = s; version = version.number } :: uses
                )
          | Base64 inner ->
            match go inner with
            | Error e -> Error e
            | Ok(innerChunks, innerUses) ->
              let encoded =
                innerChunks
                |> List.rev
                |> Array.concat
                |> System.Convert.ToBase64String
              Ok(
                System.Text.Encoding.ASCII.GetBytes encoded :: chunks,
                innerUses @ uses
              ))
      (Ok([], []))
  go pieces
  |> Result.map (fun (chunks, uses) ->
    (chunks |> List.rev |> Array.concat, uses |> List.rev |> List.distinct))

/// <param bytes> as text for a header, a query or an env: valid UTF-8, and no control character,
/// so no value can end a header early or start another.
let asText (uses : List<Use>) (bytes : byte[]) : Result<string, UseError> =
  let blame problem =
    match uses with
    | u :: _ -> Error(BadValue(u.secret, u.version, problem))
    | [] -> Error(VaultUnreadable problem)
  match
    (try
      Some((System.Text.UTF8Encoding(false, true)).GetString bytes)
     with _ ->
       None)
  with
  | None -> blame "bytes that are not UTF-8"
  | Some text when text |> Seq.exists (fun c -> c = '\r' || c = '\n') ->
    blame "a line break"
  | Some text when text |> Seq.exists (fun c -> System.Char.IsControl c && c <> '\t') ->
    blame "a control character"
  | Some text -> Ok text

/// The values the secrets in <param pieces> have here, as text, for `scrub`: what a sink may have
/// sent.
let valuesIn
  (vault : Lazy<Result<Vault.Vault, string>>)
  (pieces : List<Piece>)
  : List<string> =
  let rec secrets pieces =
    pieces
    |> List.collect (function
      | Plain _ -> []
      | Value s -> [ s ]
      | Base64 inner -> secrets inner)
  match secrets pieces with
  | [] -> []
  | used ->
    match vault.Force() with
    | Error _ -> []
    | Ok v ->
      used
      |> List.collect (fun s ->
        Map.tryFind s.key v
        |> Option.defaultValue []
        |> List.map (fun version ->
          System.Text.Encoding.UTF8.GetString version.value))
      |> List.filter (fun s -> s.Length >= 4)
      |> List.distinct

/// Each value as written and URL-encoded: the forms a host may echo back.
let private forms (values : List<string>) : List<string> =
  values
  |> List.collect (fun v -> [ v; System.Uri.EscapeDataString v ])
  |> List.distinct

let private mark = "<secret>"

/// The longest form of <param values>, in bytes: how much of a stream to hold back so a value
/// split across two reads is still found.
let longest (values : List<string>) : int =
  forms values
  |> List.map System.Text.Encoding.UTF8.GetByteCount
  |> List.fold max 0

/// <param bytes> with each of <param values> (as written, or URL-encoded) replaced by
/// `<secret>`: for a response body, or what a child prints.
let scrubBytes (values : List<string>) (bytes : byte[]) : byte[] =
  let patterns = forms values |> List.map System.Text.Encoding.UTF8.GetBytes
  let found (p : byte[]) =
    System.MemoryExtensions.IndexOf(System.ReadOnlySpan bytes, System.ReadOnlySpan p)
    >= 0
  if not (List.exists found patterns) then
    bytes
  else
    let out = ResizeArray<byte>(bytes.Length)
    let at (i : int) (p : byte[]) =
      i + p.Length <= bytes.Length
      && System.MemoryExtensions.SequenceEqual(
        System.ReadOnlySpan(bytes, i, p.Length),
        System.ReadOnlySpan p
      )
    let mutable i = 0
    while i < bytes.Length do
      match patterns |> List.tryFind (at i) with
      | Some p ->
        out.AddRange(System.Text.Encoding.UTF8.GetBytes mark)
        i <- i + p.Length
      | None ->
        out.Add bytes[i]
        i <- i + 1
    out.ToArray()

/// <param dv> with every text holding one of <param values> (as written, or URL-encoded)
/// rewritten without it: a second line behind the sinks, for an error or url a host echoes.
let rec scrub (values : List<string>) (dv : Dval) : Dval =
  if List.isEmpty values then
    dv
  else
    let forms = forms values
    let rec go (dv : Dval) : Dval =
      match dv with
      | DString s when forms |> List.exists (fun f -> s.Contains f) ->
        forms |> List.fold (fun (s : string) f -> s.Replace(f, mark)) s |> DString
      | DList(vt, Items items) -> DList(vt, Items(List.map go items))
      | DTuple(a, b, rest) -> DTuple(go a, go b, List.map go rest)
      | DRecord(source, runtime, args, fields) ->
        DRecord(source, runtime, args, RecordFields.map go fields)
      | DEnum(source, runtime, args, case, fields) ->
        DEnum(source, runtime, args, case, List.map go fields)
      | DDict(k, v, entries) -> DDict(k, v, DictMap.map go entries)
      | _ -> dv
    go dv


// -- Dark-side shapes (`Stdlib.Secret`) --

let private useType () =
  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Secret.use_ ())

let private useErrorType () =
  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Secret.useError ())

let private signedType () =
  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Secret.signed ())

let useKT () : KnownType = KTCustomType(useType (), [])
let useErrorKT () : KnownType = KTCustomType(useErrorType (), [])
let signedKT () : KnownType = KTCustomType(signedType (), [])

let useToDT (u : Use) : Dval =
  let t = useType ()
  DRecord(
    t,
    t,
    [],
    RecordFields.ofList
      [ "name", DString u.secret.name; "version", DInt64 u.version ]
  )

let usesToDT (uses : List<Use>) : Dval =
  uses |> List.map useToDT |> Dval.list (useKT ())

let useErrorToDT (e : UseError) : Dval =
  let t = useErrorType ()
  let case, fields =
    match e with
    | NotSet s -> "NotSet", [ DString s.name ]
    | BadValue(s, version, problem) ->
      "BadValue", [ DString s.name; DInt64 version; DString problem ]
    | VaultUnreadable message -> "VaultUnreadable", [ DString message ]
  DEnum(t, t, [], case, fields)

let signedToDT (signature : Dval) (uses : List<Use>) : Dval =
  let t = signedType ()
  DRecord(
    t,
    t,
    [],
    RecordFields.ofList [ "signature", signature; "used", usesToDT uses ]
  )
