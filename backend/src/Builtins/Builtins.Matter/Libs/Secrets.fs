/// `dark secrets`: set, list and remove secret values on this machine (`LibExecution.HostSecrets`).
/// Only the CLI itself may call these, never code it runs, and no builtin hands a value to Dark.
module Builtins.Matter.Libs.Secrets

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Effects
open LibExecution.Builtin.Shortcuts

module Dval = LibExecution.Dval
module VT = LibExecution.ValueType
module SecretVault = LibExecution.HostSecrets
module LocalFile = LibDB.LocalFile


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

let private hostsOf (hosts : List<Dval>) : List<string> =
  hosts
  |> List.map (function
    | DString h -> h
    | _ -> Exception.raiseInternal "a host is not a string" [])


let fns () : List<BuiltInFn> =
  [ { name = fn "secretSet" 0
      typeParams = []
      parameters =
        [ Param.make "name" TString "The secret's declared name"
          Param.make "hosts" (TList TString) "The hosts its declaration lists now" ]
      returnType = TypeReference.result TInt64 TString
      description =
        "Reads a value for <param name> from stdin and keeps it on this machine as its next version, "
        + "with <param hosts>. Returns the version number."
      fn =
        (function
        | state, _, _, [| DString name; DList(_, Items hosts) |] ->
          requireHost state
          let hosts = hostsOf hosts
          let value = readValue ()
          let result =
            if value.Length = 0 then
              Error "no value given on stdin"
            else
              let now = System.DateTimeOffset.UtcNow.ToUnixTimeMilliseconds()
              change state (SecretVault.set name hosts value now)
          match result with
          | Ok version -> Dval.resultOk KTInt64 KTString (DInt64 version)
          | Error e -> Dval.resultError KTInt64 KTString (DString e)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }

    { name = fn "secretList" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType =
        TypeReference.result
          (TList(TTuple(TString, TInt64, [ TList TString ])))
          TString
      description =
        "The secrets with a value on this machine: each name, its current version and the hosts "
        + "kept with it. Never a value."
      fn =
        (function
        | state, _, _, [| DUnit |] ->
          requireHost state
          let rowKT = KTTuple(VT.string, VT.int64, [ VT.known (KTList VT.string) ])
          let listKT = KTList(VT.known rowKT)
          match SecretVault.read state.host.protectedPaths with
          | Ok vault ->
            vault
            |> Map.toList
            |> List.choose (fun (name, _) ->
              SecretVault.current name vault
              |> Option.map (fun v ->
                DTuple(
                  DString name,
                  DInt64 v.number,
                  [ v.hosts |> List.map DString |> Dval.list KTString ]
                )))
            |> Dval.list rowKT
            |> Dval.resultOk listKT KTString
          | Error e -> Dval.resultError listKT KTString (DString e)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }

    { name = fn "secretRemove" 0
      typeParams = []
      parameters = [ Param.make "name" TString "The secret's declared name" ]
      returnType = TypeReference.result TBool TString
      description =
        "Deletes every version of <param name> kept on this machine. Returns whether there was one."
      fn =
        (function
        | state, _, _, [| DString name |] ->
          requireHost state
          match
            change state (fun vault ->
              Map.remove name vault, Map.containsKey name vault)
          with
          | Ok had -> Dval.resultOk KTBool KTString (DBool had)
          | Error e -> Dval.resultError KTBool KTString (DString e)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated } ]


let builtins () = LibExecution.Builtin.make [] (fns ())
