/// `dark secrets`: set, list and remove secret values on this machine (`LibExecution.HostSecrets`).
/// Only the CLI itself may set, list or remove; code it runs may sign with a secret it is granted.
/// No builtin hands a value to Dark.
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
    System.Console.Error.WriteLine()
    System.Text.Encoding.UTF8.GetBytes(System.String chars)

let private change
  (state : ExecutionState)
  (f : SecretVault.Vault -> SecretVault.Vault * 'a)
  : Result<'a, string> =
  let paths = state.host.protectedPaths
  LocalFile.withExclusiveLock paths (fun () ->
    SecretVault.read paths
    |> Result.map (fun vault ->
      let (vault, answer) = f vault
      LocalFile.writeAtomic paths SecretVault.fileName (SecretVault.toBytes vault)
      answer))

let private resultOf (okType : KnownType) (result : Result<Dval, string>) : Dval =
  match result with
  | Ok v -> Dval.resultOk okType KTString v
  | Error e -> Dval.resultError okType KTString (DString e)


let fns () : List<BuiltInFn> =
  [ { name = fn "secretSet" 0
      typeParams = []
      parameters = [ Param.make "key" TUuid "The key its declaration was given" ]
      returnType = TypeReference.result TInt64 TString
      description =
        "Reads a value from stdin and keeps it on this machine as the next version of the secret "
        + "with <param key>. Returns the version number."
      fn =
        (function
        | state, _, _, [| DUuid key |] ->
          requireHost state
          let value = readValue ()
          let result =
            if value.Length = 0 then
              Error "no value given on stdin"
            else
              let now = System.DateTimeOffset.UtcNow.ToUnixTimeMilliseconds()
              change state (SecretVault.set key value now) |> Result.map DInt64
          resultOf KTInt64 result
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }

    { name = fn "secretVersions" 0
      typeParams = []
      parameters = [ Param.make "key" TUuid "The key its declaration was given" ]
      returnType =
        TypeReference.result (TList(TTuple(TInt64, TDateTime, []))) TString
      description =
        "The versions kept on this machine of the secret with <param key>, newest first: each "
        + "number and when it was set. Never a value."
      fn =
        (function
        | state, _, _, [| DUuid key |] ->
          requireHost state
          let rowKT = KTTuple(VT.int64, VT.dateTime, [])
          SecretVault.read state.host.protectedPaths
          |> Result.map (fun vault ->
            Map.tryFind key vault
            |> Option.defaultValue []
            |> List.map (fun v ->
              let setAt =
                System.DateTimeOffset.FromUnixTimeMilliseconds(v.setAt).UtcDateTime
              DTuple(
                DInt64 v.number,
                DDateTime(LibExecution.DarkDateTime.fromDateTime setAt),
                []
              ))
            |> Dval.list rowKT)
          |> resultOf (KTList(VT.known rowKT))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }

    { name = fn "secretKeys" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType = TypeReference.result (TList TUuid) TString
      description =
        "The keys of every secret with a value on this machine, declared or not. Never a value."
      fn =
        (function
        | state, _, _, [| DUnit |] ->
          requireHost state
          SecretVault.read state.host.protectedPaths
          |> Result.map (fun vault ->
            vault |> Map.keys |> Seq.map DUuid |> List.ofSeq |> Dval.list KTUuid)
          |> resultOf (KTList VT.uuid)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }

    { name = fn "secretRemoveVersion" 0
      typeParams = []
      parameters =
        [ Param.make "key" TUuid "The key its declaration was given"
          Param.make "version" TInt64 "Which version to drop" ]
      returnType = TypeReference.result TBool TString
      description =
        "Drops version <param version> of the secret with <param key> from this machine, so the "
        + "one before it is current again. Returns whether there was one."
      fn =
        (function
        | state, _, _, [| DUuid key; DInt64 number |] ->
          requireHost state
          change state (SecretVault.removeVersion key number)
          |> Result.map DBool
          |> resultOf KTBool
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }

    { name = fn "secretRemove" 0
      typeParams = []
      parameters = [ Param.make "key" TUuid "The key its declaration was given" ]
      returnType = TypeReference.result TBool TString
      description =
        "Deletes every version of the secret with <param key> from this machine. Returns whether "
        + "there was one."
      fn =
        (function
        | state, _, _, [| DUuid key |] ->
          requireHost state
          change state (SecretVault.remove key)
          |> Result.map DBool
          |> resultOf KTBool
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
          match SecretUse.render check vault None pieces with
          | Error e -> Dval.resultError ok error (SecretUse.useErrorToDT e)
          | Ok(key, uses) ->
            let signature =
              Bytes.withBytes state data (sign key >> Bytes.newEphemeral)
            Dval.resultOk ok error (SecretUse.signedToDT signature uses)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Secret ]
      deprecated = NotDeprecated } ]


let builtins () = LibExecution.Builtin.make [] (fns ())
