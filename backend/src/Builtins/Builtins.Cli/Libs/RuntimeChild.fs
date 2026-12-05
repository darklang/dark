/// Managed launch/supervision units. No capture, retry, deadline or waiting loops.
module Builtins.Cli.Libs.RuntimeChild

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Effects
open LibExecution.Builtin.Shortcuts
module Builtin = LibExecution.Builtin
module Dval = LibExecution.Dval
module VT = LibExecution.ValueType
module Host = LibExecution.Host
module Interpreter = LibExecution.Interpreter
module Op = LibExecution.HostTypes
module SecretUse = LibExecution.SecretUse
module Vault = LibExecution.HostSecrets
module PermissionCheck = LibExecution.PermissionCheck
module Permission = LibExecution.Permissions
module NR = LibExecution.RuntimeTypes.NameResolution

let private make name parameters result kt body : BuiltInFn =
  { name = fn name 0
    typeParams = []
    parameters = parameters
    returnType = TypeReference.result result TInt64
    description = "One execution-owned child runtime operation"
    fn =
      (fun struct (_, vm, _, values) ->
        let op, shape = body values
        Interpreter.requestHost vm op (fun outcome ->
          match outcome with
          | Ok response -> (Dval.resultOk kt KTInt64 (shape response))
          | Error error ->
            (Dval.resultError kt KTInt64 (Dval.dint64 (int64 error.errno)))))
    previewable = Impure
    // Host checks the retained executable/argv grant, including on pipe uses.
    callEffects = set [ Effect.Process ]
    deprecated = NotDeprecated }

let private handle = [ Param.make "handle" TBigInt "Owned child token" ]
let private child name result kt constructor shape =
  make name handle result kt (function
    | [| DBigInt token |] -> constructor (DarkBigInt.toBigInt token), shape
    | _ -> incorrectArgs ())

/// <param env>'s pieces, checked against <param program> and its grants, filled in from the vault.
let private renderEnv
  (state : ExecutionState)
  (vm : VMState)
  (program : string)
  (env : List<Dval>)
  : Result<List<string * string>, SecretUse.UseError> =
  let access = vm.activeAccess
  let check (s : SecretRef) target =
    PermissionCheck.requireSecret state vm access s.name target
  let vault = lazy (Vault.read state.host.protectedPaths)
  let target = Some(Permission.SecretTarget.Program program)
  env
  |> List.fold
    (fun acc entry ->
      match acc, entry with
      | Error e, _ -> Error e
      | Ok done_, DTuple(DString name, pieces, []) ->
        SecretUse.piecesOfDval state pieces
        |> SecretUse.render check vault target
        |> Result.bind (fun (bytes, uses) -> SecretUse.asText uses bytes)
        |> Result.map (fun value -> done_ @ [ (name, value) ])
      | _ -> incorrectArgs ())
    (Ok [])

let private envType : TypeReference =
  TList(
    TTuple(
      TString,
      TList(
        TCustomType(
          NR.ok (
            FQTypeName.fqPackage (
              LibExecution.PackageRefs.Type.Stdlib.Secret.piece ()
            )
          ),
          []
        )
      ),
      []
    )
  )

let private useErrorType : TypeReference =
  TCustomType(
    NR.ok (
      FQTypeName.fqPackage (LibExecution.PackageRefs.Type.Stdlib.Secret.useError ())
    ),
    []
  )


let fns () =
  let optionKT =
    KTCustomType(Dval.optionType (), [ LibExecution.ValueType.known KTInt64 ])
  [ make
      "runtimeChildStart"
      [ Param.make "program" TString "Executable"
        Param.make "args" (TList TString) "Arguments"
        Param.make
          "inheritTerminal"
          TBool
          "Inherit terminal rather than capture pipes" ]
      TBigInt
      KTBigInt
      (function
       | [| DString program; DList(_, Items(args)); DBool inheritTerminal |] ->
         let args =
           args
           |> List.map (function
             | DString value -> value
             | _ -> incorrectArgs ())
         Op.Operation.ChildStart(program, args, inheritTerminal, []),
         (function
         | Op.Response.ChildHandle token -> Dval.bigInt token
         | _ -> incorrectArgs ())
       | _ -> incorrectArgs ())
    child
      "runtimeChildDescriptors"
      (TList TBigInt)
      (KTList(LibExecution.ValueType.known KTBigInt))
      Op.Operation.ChildDescriptors
      (function
       | Op.Response.ChildDescriptors tokens ->
         Dval.list KTBigInt (List.map Dval.bigInt tokens)
       | _ -> incorrectArgs ())
    child
      "runtimeChildPoll"
      (TypeReference.option TInt64)
      optionKT
      Op.Operation.ChildPoll
      (function
       | Op.Response.ChildStatus None -> Dval.optionNone KTInt64
       | Op.Response.ChildStatus(Some code) ->
         Dval.optionSome KTInt64 (Dval.dint64 (int64 code))
       | _ -> incorrectArgs ())
    child "runtimeChildWait" TInt64 KTInt64 Op.Operation.ChildWait (function
      | Op.Response.ChildStatus(Some code) -> Dval.dint64 (int64 code)
      | _ -> incorrectArgs ())
    child "runtimeChildKill" TUnit KTUnit Op.Operation.ChildKill (fun _ -> DUnit)
    child "runtimeChildClose" TUnit KTUnit Op.Operation.ChildClose (fun _ -> DUnit)
    make
      "runtimeChildClosePort"
      [ Param.make "handle" TBigInt "Owned child token"
        Param.make "index" TInt64 "stdin=0, stdout=1, stderr=2" ]
      TUnit
      KTUnit
      (function
       | [| DBigInt token; DInt64 index |] ->
         Op.Operation.ChildClosePort(
           DarkBigInt.toBigInt token,
           if index >= 0L && index <= 2L then int index else -1
         ),
         (fun _ -> DUnit)
       | _ -> incorrectArgs ())
    make
      "runtimeChildBufferGet"
      [ Param.make "handle" TBigInt "Owned child token"
        Param.make "index" TInt64 "Owned byte cell, 0 or 1" ]
      TBytes
      KTBytes
      (function
       | [| DBigInt token; DInt64 index |] ->
         Op.Operation.ChildBufferGet(
           DarkBigInt.toBigInt token,
           if index >= 0L && index <= 1L then int index else -1
         ),
         (function
         | Op.Response.Bytes bytes -> LibExecution.Bytes.newEphemeral bytes
         | _ -> incorrectArgs ())
       | _ -> incorrectArgs ())
    { name = fn "runtimeChildStartWithSecrets" 0
      typeParams = []
      parameters =
        [ Param.make "program" TString "Executable"
          Param.make "args" (TList TString) "Arguments"
          Param.make
            "inheritTerminal"
            TBool
            "Inherit terminal rather than capture pipes"
          Param.make
            "env"
            envType
            "Environment variables to add, with secrets in them; each secret has to list the program" ]
      returnType =
        TypeReference.result (TypeReference.result TBigInt TInt64) useErrorType
      description =
        "`runtimeChildStart`, with <param env> added to the child's environment as this machine "
        + "fills its secrets in. {{Error}} when a secret can't go to <param program>."
      fn =
        (fun struct (state, vm, _, values) ->
          match values with
          | [| DString program
               DList(_, Items args)
               DBool inheritTerminal
               DList(_, Items env) |] ->
            let args =
              args
              |> List.map (function
                | DString value -> value
                | _ -> incorrectArgs ())
            let rendered = renderEnv state vm program env
            let startedKT =
              KTCustomType(Dval.resultType (), [ VT.known KTBigInt; VT.int64 ])
            let ok = Dval.resultOk startedKT (SecretUse.useErrorKT ())
            match rendered with
            | Error e ->
              Dval.resultError
                startedKT
                (SecretUse.useErrorKT ())
                (SecretUse.useErrorToDT e)
            | Ok env ->
              let op = Op.Operation.ChildStart(program, args, inheritTerminal, env)
              Interpreter.requestHost vm op (fun outcome ->
                match outcome with
                | Ok(Op.Response.ChildHandle token) ->
                  Dval.resultOk KTBigInt KTInt64 (Dval.bigInt token) |> ok
                | Ok _ -> incorrectArgs ()
                | Error error ->
                  Dval.resultError
                    KTBigInt
                    KTInt64
                    (Dval.dint64 (int64 error.errno))
                  |> ok)
          | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Process; Effect.Secret ]
      deprecated = NotDeprecated }
    { name = fn "runtimeChildScrubWithSecrets" 0
      typeParams = []
      parameters =
        [ Param.make "program" TString "The executable <param env> was given to"
          Param.make "env" envType "The environment given to it"
          Param.make "data" TBytes "What it printed" ]
      returnType = TypeReference.result TBytes useErrorType
      description =
        "<param data> with each secret value in <param env> replaced by `<secret>`, so what a "
        + "child started with `runtimeChildStartWithSecrets` prints never holds the value."
      fn =
        (fun struct (state, vm, _, values) ->
          match values with
          | [| DString program; DList(_, Items env); DBytes data |] ->
            let ok = Dval.resultOk KTBytes (SecretUse.useErrorKT ())
            match renderEnv state vm program env with
            | Error e ->
              Dval.resultError
                KTBytes
                (SecretUse.useErrorKT ())
                (SecretUse.useErrorToDT e)
            | Ok _ ->
              let found =
                env
                |> List.collect (function
                  | DTuple(_, pieces, []) -> SecretUse.piecesOfDval state pieces
                  | _ -> incorrectArgs ())
                |> SecretUse.valuesIn (lazy (Vault.read state.host.protectedPaths))
              LibExecution.Bytes.withBytes state data (fun bytes ->
                SecretUse.scrubBytes found bytes
                |> LibExecution.Bytes.newEphemeral
                |> ok)
          | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Secret ]
      deprecated = NotDeprecated }
    { name = fn "runtimeChildBufferSet" 0
      typeParams = []
      parameters =
        [ Param.make "handle" TBigInt "Owned child token"
          Param.make "index" TInt64 "Owned byte cell, 0 or 1"
          Param.make
            "bytes"
            TBytes
            "Replacement value; no concatenation or limit policy" ]
      returnType = TypeReference.result TUnit TInt64
      description = "Replace one owned byte cell; Dark owns accumulation and limits"
      fn =
        (fun struct (state, vm, _, values) ->
          match values with
          | [| DBigInt token; DInt64 index; DBytes reference |] ->
            LibExecution.Bytes.withBytes state reference (fun bytes ->
              let op =
                Op.Operation.ChildBufferSet(
                  DarkBigInt.toBigInt token,
                  (if index >= 0L && index <= 1L then int index else -1),
                  bytes
                )
              Interpreter.requestHost vm op (fun outcome ->
                match outcome with
                | Ok _ -> (Dval.resultOk KTUnit KTInt64 DUnit)
                | Error error ->
                  (Dval.resultError
                    KTUnit
                    KTInt64
                    (Dval.dint64 (int64 error.errno)))))
          | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated } ]

/// Copies of the program, each running one function: compiled code (darkc) forks, which the
/// .NET host can't, so these answer ENOSYS (38) here and callers fall back.
let private copyOnly name parameters result kt : BuiltInFn =
  { name = fn name 0
    typeParams = []
    parameters = parameters
    returnType = TypeReference.result result TInt64
    description =
      "One operation on forked copies of this program; ENOSYS in the interpreter"
    fn = (fun _ -> Dval.resultError kt KTInt64 (Dval.dint64 38L))
    previewable = Impure
    callEffects = set [ Effect.Concurrency ]
    deprecated = NotDeprecated }

let private virtualClockMoved = ref 0L

let private copyFns () : List<BuiltInFn> =
  let token = Param.make "token" TInt64 "A copy, as runtimeForkStart named it"
  let waitMs =
    Param.make "waitMs" TInt64 "How long to wait; -1 for as long as it takes"
  let optionOf kt =
    KTCustomType(Dval.optionType (), [ LibExecution.ValueType.known kt ])
  [ copyOnly
      "runtimeForkStart"
      [ Param.makeWithArgs "f" (TFn(NEList.singleton TUnit, TString)) "" [] ]
      TInt64
      KTInt64
    copyOnly
      "runtimeForkResult"
      [ token; waitMs ]
      (TypeReference.option TString)
      (optionOf KTString)
    copyOnly
      "runtimeForkReady"
      [ Param.make "tokens" (TList TInt64) "Copies"; waitMs ]
      (TypeReference.option TInt64)
      (optionOf KTInt64)
    copyOnly
      "runtimeForkList"
      [ Param.make "unit" TUnit "" ]
      (TList(TTuple(TInt64, TBool, [])))
      (KTList(
        LibExecution.ValueType.known (
          KTTuple(
            LibExecution.ValueType.known KTInt64,
            LibExecution.ValueType.known KTBool,
            []
          )
        )
      ))
    { name = fn "runtimeVirtualClock" 0
      typeParams = []
      parameters = [ Param.make "advanceNs" TInt64 "How far to move it; 0 to read" ]
      returnType = TInt64
      description =
        "A clock for tests that moves only by what sleeps on it: how far it has moved, in ns"
      fn =
        (fun struct (_, _, _, values) ->
          match values with
          | [| DInt64 advance |] ->
            Dval.dint64 (
              System.Threading.Interlocked.Add(
                &virtualClockMoved.contents,
                max 0L advance
              )
            )
          | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Clock ]
      deprecated = NotDeprecated }
    { name = fn "runtimeTestCounter" 0
      typeParams = []
      parameters = [ Param.make "add" TInt64 "How much to add; 0 to read" ]
      returnType = TInt64
      description =
        "This run's test counter, the one Stdlib.Test.incrementCounter counts on in a package test, after adding <param add>; readable outside one too"
      fn =
        (fun struct (state, _, _, values) ->
          match values with
          | [| DInt64 add |] ->
            let added =
              System.Threading.Interlocked.Add(
                &state.test.sideEffectCount,
                int (max 0L add)
              )
            Dval.dint64 (int64 added)
          | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }
    copyOnly
      "runtimeForkStop"
      [ token; Param.make "hard" TBool "SIGKILL rather than SIGTERM" ]
      TUnit
      KTUnit ]

let builtins () = Builtin.make [] (fns () @ copyFns ())
