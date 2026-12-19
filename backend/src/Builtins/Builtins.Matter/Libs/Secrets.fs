/// `dark secrets`: set, list, show and drop secret values on this machine
/// (`LibExecution.HostSecrets`). Only the CLI itself may; code it runs may sign with a secret it
/// is granted. No builtin hands a value to Dark: a reveal or copy goes straight to the terminal.
module Builtins.Matter.Libs.Secrets

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Effects
open LibExecution.Builtin.Shortcuts

module Dval = LibExecution.Dval
module VT = LibExecution.ValueType
module SecretVault = LibExecution.HostSecrets
module LocalFile = LibDB.LocalFile
module SecretUse = LibExecution.SecretUse
module PermissionCheck = LibExecution.PermissionCheck
module Bytes = LibExecution.Bytes
module NR = LibExecution.RuntimeTypes.NameResolution
module PT2DT = LibExecution.ProgramTypesToDarkTypes


let private requireHost (state : ExecutionState) : unit =
  if not state.canManagePolicies then
    RuntimeError.TrustedCommandOnly RuntimeError.TrustedCommands.Secrets |> raiseRTE

/// The value, from stdin: all of it when piped, less one final newline; typed without echo up to
/// Enter at a terminal.
let private readValue () : byte[] =
  if System.Console.IsInputRedirected then
    use stdin = System.Console.OpenStandardInput()
    use buffer = new System.IO.MemoryStream()
    stdin.CopyTo buffer
    let bytes = buffer.ToArray()
    let trim =
      if
        bytes.Length >= 2
        && bytes[bytes.Length - 2] = 13uy
        && bytes[bytes.Length - 1] = 10uy
      then
        2
      elif bytes.Length >= 1 && bytes[bytes.Length - 1] = 10uy then
        1
      else
        0
    Array.sub bytes 0 (bytes.Length - trim)
  else
    let rec typed (chars : List<char>) =
      let key = System.Console.ReadKey true
      match key.Key with
      | System.ConsoleKey.Enter -> chars
      | System.ConsoleKey.Backspace ->
        match chars with
        | [] -> typed []
        | _ :: rest -> typed rest
      | _ -> typed (key.KeyChar :: chars)
    let chars = typed [] |> List.rev |> Array.ofList
    System.Text.Encoding.UTF8.GetBytes(System.String chars)

let private change
  (state : ExecutionState)
  (f : SecretVault.Vault -> SecretVault.Vault * 'a)
  : Result<'a, string> =
  let paths = state.host.protectedPaths
  LocalFile.withExclusiveLock paths (fun () ->
    SecretVault.readKey paths
    |> Result.bind (fun key ->
      SecretVault.read paths
      |> Result.map (fun vault ->
        let key =
          match key with
          | Some key -> key
          | None ->
            let key = SecretVault.newKey ()
            LocalFile.writeAtomic paths SecretVault.keyFileName key
            key
        // the first write in a new format replaces the file, so the old one is kept beside it
        match LocalFile.read paths SecretVault.fileName with
        | LocalFile.Read bytes ->
          match SecretVault.storedVersion bytes with
          | Some v when v < SecretVault.formatVersion ->
            LocalFile.writeAtomic paths $"{SecretVault.fileName}.v{v}" bytes
          | _ -> ()
        | _ -> ()
        let (vault, answer) = f vault
        LocalFile.writeAtomic
          paths
          SecretVault.fileName
          (SecretVault.seal key vault)
        answer)))

let private resultOf (okType : KnownType) (result : Result<Dval, string>) : Dval =
  match result with
  | Ok v -> Dval.resultOk okType KTString v
  | Error e -> Dval.resultError okType KTString (DString e)

let private now () = System.DateTimeOffset.UtcNow.ToUnixTimeMilliseconds()

let private dateOf (unixMs : int64) : Dval =
  DDateTime(LibExecution.DarkDateTime.fromUnixMilliseconds unixMs)

let private versionKT = KTTuple(VT.int64, VT.dateTime, [ VT.string ])
let private useKT = KTTuple(VT.dateTime, VT.int64, [ VT.string; VT.string ])
let private heldKT =
  KTTuple(
    VT.uuid,
    VT.string,
    [ VT.list (VT.known versionKT); VT.list (VT.known useKT) ]
  )

let private terminal () =
  not System.Console.IsInputRedirected && not System.Console.IsOutputRedirected


let fns () : List<BuiltInFn> =
  [ { name = fn "secretSet" 0
      typeParams = []
      parameters =
        [ Param.make "key" TUuid "The key its declaration was given"
          Param.make "name" TString "The name it is declared as"
          Param.make
            "kind"
            (TCustomType(NR.ok (PT2DT.PackageSecret.Kind.typeName ()), []))
            "What its value is" ]
      returnType = TypeReference.result TInt64 TString
      description =
        "Reads a value from stdin, checks it is a <param kind>, and keeps it on this machine as "
        + "the next version of the secret with <param key>. Returns the version number."
      fn =
        (function
        | state, _, _, [| DUuid key; DString name; kind |] ->
          requireHost state
          let kind = PT2DT.PackageSecret.Kind.fromDT kind
          let input = readValue ()
          let result =
            if input.Length = 0 then
              Error "no value given on stdin"
            else
              SecretVault.parseInput kind input
              |> Result.bind (fun value ->
                change state (SecretVault.set key name kind value (now ())))
              |> Result.map DInt64
          resultOf KTInt64 result
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }

    { name = fn "secretHeld" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType =
        TypeReference.result
          (TList(
            TTuple(
              TUuid,
              TString,
              [ TList(TTuple(TInt64, TDateTime, [ TString ]))
                TList(TTuple(TDateTime, TInt64, [ TString; TString ])) ]
            )
          ))
          TString
      description =
        "Every secret with a value on this machine, declared or not: its key, the name it was "
        + "last set under, its versions newest first (number, when, a peek that gives nothing "
        + "away), and where its values went, newest first (when, version, how, where). Never "
        + "a value."
      fn =
        (function
        | state, _, _, [| DUnit |] ->
          let paths = state.host.protectedPaths
          // Asked from code the CLI runs (a test, a script), it is an answer, not a crash:
          // the workspace reads it on every screen.
          (if state.canManagePolicies then
             SecretVault.read paths
           else
             Error "only the CLI itself reads what this machine holds")
          |> Result.map (fun vault ->
            vault
            |> Map.toList
            |> List.map (fun (key, entry) ->
              let versions =
                entry.versions
                |> List.map (fun v ->
                  DTuple(
                    DInt64 v.number,
                    dateOf v.setAt,
                    [ DString(SecretVault.peek entry.kind v.value) ]
                  ))
                |> Dval.list versionKT
              let uses =
                SecretVault.logFor paths key
                |> List.map (fun e ->
                  DTuple(
                    dateOf e.at,
                    DInt64 e.version,
                    [ DString e.event; DString e.target ]
                  ))
                |> Dval.list useKT
              DTuple(DUuid key, DString entry.name, [ versions; uses ]))
            |> Dval.list heldKT)
          |> resultOf (KTList(VT.known heldKT))
        | _ -> incorrectArgs ())
      previewable = Impure
      // Names, versions and peeks of what this machine holds, behind the trusted check
      // above: no value, and no access a policy grants.
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "secretDrop" 0
      typeParams = []
      parameters =
        [ Param.make "key" TUuid "The key its value is filed under"
          Param.make
            "version"
            (TypeReference.option TInt64)
            "Which version; None for all" ]
      returnType = TypeReference.result TBool TString
      description =
        "Drops <param version> of the secret with <param key> from this machine, so the one "
        + "before it is current again, or every version. Returns whether there was one."
      fn =
        (function
        | state, _, _, [| DUuid key; version |] ->
          requireHost state
          let version =
            match version with
            | DEnum(_, _, _, "Some", [ DInt64 n ]) -> Some n
            | _ -> None
          change state (SecretVault.drop key version)
          |> Result.map DBool
          |> resultOf KTBool
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }

    { name = fn "secretRefile" 0
      typeParams = []
      parameters =
        [ Param.make "from" TUuid "The key the value is filed under"
          Param.make "into" TUuid "The key its declaration has now"
          Param.make "name" TString "The name it is declared as" ]
      returnType = TypeReference.result TBool TString
      description =
        "Files the value under <param from> under <param into> instead, when <param into> has "
        + "none: a value set before a merge kept another declaration of the same secret. "
        + "Returns whether it moved."
      fn =
        (function
        | state, _, _, [| DUuid from; DUuid into; DString name |] ->
          requireHost state
          change state (SecretVault.refile from into name)
          |> Result.map DBool
          |> resultOf KTBool
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }

    { name = fn "secretShow" 0
      typeParams = []
      parameters =
        [ Param.make "key" TUuid "The key its value is filed under"
          Param.make "how" TString "reveal (print it) or copy (to the clipboard)" ]
      returnType = TypeReference.result TInt64 TString
      description =
        "Writes the current value of the secret with <param key> straight to the terminal, "
        + "never to Dark: `reveal` prints it as its kind reads, `copy` sends it to the "
        + "clipboard with OSC 52. Only at a terminal, and the log records it. Returns the "
        + "version shown."
      fn =
        (function
        | state, _, _, [| DUuid key; DString how |] ->
          requireHost state
          let paths = state.host.protectedPaths
          let result =
            if not (terminal ()) then
              Error "only at a terminal"
            else
              SecretVault.read paths
              |> Result.bind (fun vault ->
                match Map.tryFind key vault with
                | Some({ versions = v :: _ } as entry) ->
                  let out = System.Console.Out
                  match how with
                  | "reveal" -> out.Write(SecretVault.reveal entry.kind v.value)
                  | "copy" ->
                    let text = SecretVault.reveal entry.kind v.value
                    let encoded =
                      System.Convert.ToBase64String(
                        System.Text.Encoding.UTF8.GetBytes text
                      )
                    out.Write("\u001b]52;c;" + encoded + "\u0007")
                  | _ -> incorrectArgs ()
                  out.Flush()
                  SecretVault.note
                    paths
                    [ { at = now ()
                        key = key
                        version = v.number
                        event = how
                        target = "" } ]
                  Ok(DInt64 v.number)
                | _ -> Error "it has no value here")
          resultOf KTInt64 result
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }

    { name = fn "secretHmac" 0
      typeParams = []
      parameters =
        [ Param.make
            "key"
            (TList(
              TCustomType(
                NR.ok (
                  FQTypeName.fqPackage (
                    LibExecution.PackageRefs.Type.Stdlib.Secret.piece ()
                  )
                ),
                []
              )
            ))
            "The key to sign with, with secrets in it"
          Param.make "algorithm" TString "md5, sha1, sha256 or sha384"
          Param.make "data" TBytes "What to sign" ]
      returnType =
        TypeReference.result
          (TCustomType(
            NR.ok (
              FQTypeName.fqPackage (
                LibExecution.PackageRefs.Type.Stdlib.Secret.signed ()
              )
            ),
            []
          ))
          (TCustomType(
            NR.ok (
              FQTypeName.fqPackage (
                LibExecution.PackageRefs.Type.Stdlib.Secret.useError ()
              )
            ),
            []
          ))
      description =
        "The HMAC of <param data>, keyed with <param key> as this machine fills it in, and "
        + "which version of each secret it used. Only the signature leaves, so any grant of the "
        + "secret covers it."
      fn =
        (function
        | state, vm, _, [| pieces; DString algorithm; DBytes data |] ->
          let access = vm.activeAccess
          let pieces = SecretUse.piecesOfDval state pieces
          let check (s : SecretRef) target =
            PermissionCheck.requireSecret state vm access s.name target
          let vault = lazy (SecretVault.read state.host.protectedPaths)
          let sign : byte[] -> byte[] -> byte[] =
            match algorithm with
            | "md5" -> fun k d -> System.Security.Cryptography.HMACMD5.HashData(k, d)
            | "sha1" ->
              fun k d -> System.Security.Cryptography.HMACSHA1.HashData(k, d)
            | "sha256" ->
              fun k d -> System.Security.Cryptography.HMACSHA256.HashData(k, d)
            | "sha384" ->
              fun k d -> System.Security.Cryptography.HMACSHA384.HashData(k, d)
            | _ -> incorrectArgs ()
          let ok = SecretUse.signedKT ()
          let error = SecretUse.useErrorKT ()
          match
            SecretUse.render (SecretUse.isDeleted state) check vault None pieces
          with
          | Error e -> Dval.resultError ok error (SecretUse.useErrorToDT e)
          | Ok(key, uses) ->
            SecretUse.note state "hmac" None uses
            let signature =
              Bytes.withBytes state data (sign key >> Bytes.newEphemeral)
            Dval.resultOk ok error (SecretUse.signedToDT signature uses)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Secret ]
      deprecated = NotDeprecated } ]


let builtins () = LibExecution.Builtin.make [] (fns ())
