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
  : Result<List<string * string> * List<SecretUse.Use>, SecretUse.UseError> =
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
      | Ok(done_, used), DTuple(DString name, pieces, []) ->
        SecretUse.piecesOfDval state pieces
        |> SecretUse.render check vault target
        |> Result.bind (fun (bytes, uses) ->
          SecretUse.asText uses bytes |> Result.map (fun value -> value, uses))
        |> Result.map (fun (value, uses) -> done_ @ [ (name, value) ], used @ uses)
      | _ -> incorrectArgs ())
    (Ok([], []))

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


let private startedType = TTuple(TBigInt, TList TBigInt, [])

let private startedKT =
  KTTuple(VT.known KTBigInt, VT.known (KTList(VT.known KTBigInt)), [])

let private started (token : bigint) (ports : List<bigint>) : Dval =
  DTuple(Dval.bigInt token, Dval.list KTBigInt (List.map Dval.bigInt ports), [])

let fns () =
  [ make
      "runtimeChildStart"
      [ Param.make "program" TString "Executable"
        Param.make "args" (TList TString) "Arguments"
        Param.make
          "inheritTerminal"
          TBool
          "Inherit terminal rather than capture pipes" ]
      startedType
      startedKT
      (function
       | [| DString program; DList(_, Items(args)); DBool inheritTerminal |] ->
         let args =
           args
           |> List.map (function
             | DString value -> value
             | _ -> incorrectArgs ())
         Op.Operation.ChildStart(program, args, inheritTerminal, []),
         (function
         | Op.Response.ChildHandle(token, ports) -> started token ports
         | _ -> incorrectArgs ())
       | _ -> incorrectArgs ())
    make
      "runtimeChildWait"
      [ Param.make "handle" TBigInt "Owned child token"
        Param.make "block" TBool "Wait for the exit rather than answer at once" ]
      (TypeReference.option TInt64)
      (KTCustomType(Dval.optionType (), [ VT.known KTInt64 ]))
      (function
       | [| DBigInt token; DBool block |] ->
         Op.Operation.ChildWait(DarkBigInt.toBigInt token, block),
         (function
         | Op.Response.ChildStatus None -> Dval.optionNone KTInt64
         | Op.Response.ChildStatus(Some code) ->
           Dval.optionSome KTInt64 (Dval.dint64 (int64 code))
         | _ -> incorrectArgs ())
       | _ -> incorrectArgs ())
    child "runtimeChildKill" TUnit KTUnit Op.Operation.ChildKill (fun _ -> DUnit)
    child "runtimeChildClose" TUnit KTUnit Op.Operation.ChildClose (fun _ -> DUnit)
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
        TypeReference.result (TypeReference.result startedType TInt64) useErrorType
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
            let resultKT =
              KTCustomType(Dval.resultType (), [ VT.known startedKT; VT.int64 ])
            let ok = Dval.resultOk resultKT (SecretUse.useErrorKT ())
            match rendered with
            | Error e ->
              Dval.resultError
                resultKT
                (SecretUse.useErrorKT ())
                (SecretUse.useErrorToDT e)
            | Ok(env, uses) ->
              SecretUse.note
                state
                "env"
                (Some(Permission.SecretTarget.Program program))
                uses
              let op = Op.Operation.ChildStart(program, args, inheritTerminal, env)
              Interpreter.requestHost vm op (fun outcome ->
                match outcome with
                | Ok(Op.Response.ChildHandle(token, ports)) ->
                  Dval.resultOk startedKT KTInt64 (started token ports) |> ok
                | Ok _ -> incorrectArgs ()
                | Error error ->
                  Dval.resultError
                    startedKT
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
        "A clock for tests that moves only by what sleeps on it: how far it has moved, in ns, for this run's tests"
      fn =
        (fun struct (state, _, _, values) ->
          match values with
          | [| DInt64 advance |] ->
            Dval.dint64 (
              System.Threading.Interlocked.Add(
                &state.test.testClockMovedNs,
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
