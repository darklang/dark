/// Runtime support for package tests: execution, counters, and cache analysis.
module Builtins.Matter.Libs.PM.PackageTests

open System.Threading.Tasks

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts
open LibExecution.Effects
open Fumble
open LibDB.Sqlite

module Dval = LibExecution.Dval
module EffectsToDT = LibExecution.EffectsToDarkTypes
module PT = LibExecution.ProgramTypes
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module PT2DT = LibExecution.ProgramTypesToDarkTypes
module RT2DT = LibExecution.RuntimeTypesToDarkTypes
module NR = LibExecution.RuntimeTypes.NameResolution
module Execution = LibExecution.Execution
module PackageRefs = LibExecution.PackageRefs
module Permissions = LibExecution.Permissions
module PackagePermissions = LibDB.PackagePermissions
module Pending = LibExecution.Pending


let private requireRunningPackageTest
  (state : ExecutionState)
  (helper : string)
  : unit =
  if not state.test.isPackageTest then
    raiseRTE (
      RuntimeError.UncaughtException($"{helper} requires a running package test", [])
    )


/// Run the test body. The caller handles conversion to Dark values and decides whether the
/// test passed.
let private executeTestBody
  (state : ExecutionState)
  (test : PT.PackageTest.PackageTest)
  : Task<ExecutionResult> =
  // TODO: Store test instructions alongside PT, as functions do, to avoid
  // converting the body on every run. Verify that runtime upgrades regenerate
  // them and that expected-error tests still behave the same.
  let instructions = PT2RT.Expr.toRT Map.empty 0 None test.body
  Execution.executeExpr state instructions


/// Convert a test outcome into a Dark Result. Keep runtime errors structured
/// so expected-error assertions can compare their kind and fields.
let reflectOutcome (result : ExecutionResult) : Dval =
  let dvalKT =
    KTCustomType(
      FQTypeName.fqPackage (PackageRefs.Type.LanguageTools.RuntimeTypes.dval ()),
      []
    )
  let errorKT =
    KTCustomType(
      FQTypeName.fqPackage (
        PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.error ()
      ),
      []
    )
  match result with
  | Ok value -> Dval.resultOk dvalKT errorKT (RT2DT.Dval.toDT value)
  | Error(rte, _) -> Dval.resultError dvalKT errorKT (RT2DT.RuntimeError.toDT rte)

/// Execute the serialized request under the transported permissions. Dark owns
/// worker startup and files; this boundary preserves runtime values and errors.
let private executeWorker
  (pmOf : ExecutionState -> PT.PackageManager)
  (caller : ExecutionState)
  (requestBytes : byte[])
  (accessBytes : byte[])
  : Task<Dval> =
  let request = LibDB.TestProcess.Request.deserialize requestBytes
  use accessStream = new System.IO.MemoryStream(accessBytes)
  use reader = new System.IO.BinaryReader(accessStream)
  let inherited =
    LibSerialization.Binary.Serializers.Permissions.readExecutionAccess reader
  // Set up both request kinds once.
  let guest = LibDB.PolicyStore.testState request.accountID caller
  let workerState =
    { guest with
        access =
          guest.access
          |> Permissions.Access.constrainBy inherited
          |> Permissions.Access.constrainBy caller.access
        test = { guest.test with isPackageTest = true; sideEffectCount = 0 } }
  task {
    let! outcome =
      match request.target with
      | LibDB.TestProcess.Target.PackageTest(hash, seed) ->
        let test = (pmOf caller).getTest (PT.Hash hash)
        let result =
          match test with
          | None ->
            Task.FromResult(
              Error(RuntimeError.VariableNotFound $"package test {hash}", [])
            )
          | Some test ->
            // Execute the body directly: dispatching isolation again would recurse. On a
            // virtual clock, as its own process: the clock moves from the scheduler loop.
            // Its random values come from the run's seed, so a rerun with it repeats them.
            match
              LibExecution.Scheduler.Scheduler.Current,
              LibExecution.Scheduler.Scheduler.CurrentProcess
            with
            | Some s, Some parent ->
              let state =
                { workerState with
                    clock =
                      LibExecution.HostClock.startingAt (
                        NodaTime.SystemClock.Instance.GetCurrentInstant()
                      )
                    random = LibExecution.HostRandom.seeded seed hash }
              let instructions = PT2RT.Expr.toRT Map.empty 0 None test.body
              s.Spawn(
                state,
                (None, instructions),
                LibExecution.Scheduler.EntryExpr,
                Some parent.id,
                keepResult = false
              )
              |> s.Await
            | _ -> executeTestBody workerState test
        result |> Task.map (reflectOutcome >> Ok)
      | LibDB.TestProcess.Target.TestCallback(hash, argument) ->
        Execution.executeFunction
          workerState
          (FQFnName.fqPackage hash)
          []
          (NEList.singleton argument)
    let! value, code =
      match outcome with
      | Ok value -> Task.FromResult(value, 0)
      | Error(error, stack) ->
        task {
          let! rendered = Execution.runtimeErrorToString workerState error
          let message =
            match rendered with
            | Ok(DString s) -> s
            | _ -> Execution.runtimeErrorDebugString error
          let! stackText = Execution.callStackString workerState stack
          System.Console.Error.WriteLine($"{message}\n{stackText}")
          return DString message, 1
        }
    let result =
      DEnum(
        Dval.resultType (),
        Dval.resultType (),
        [ ValueType.Unknown; ValueType.Known KTString ],
        (if code = 0 then "Ok" else "Error"),
        [ value ]
      )
    let bytes = LibDB.TestProcess.WorkerResult.serialize result
    return
      DTuple(LibExecution.Bytes.newEphemeral bytes, Dval.dint64 (int64 code), [])
  }

/// Whether <param builtin> can hand back code no test wrote: a value of any type while nothing it
/// is given has a type variable to make it from (`applicableByHash`, `pmEvaluateValue`), or one
/// its return type says is a fn. A test that reaches one can call code the analysis never saw.
let private handsBackCode (builtin : BuiltInFn) : bool =
  let rec variables (t : TypeReference) : List<string> =
    match t with
    | TVariable name -> [ name ]
    | TStream t
    | TList t -> variables t
    | TDict(k, v) -> variables k @ variables v
    | TTuple(a, b, rest) -> (a :: b :: rest) |> List.collect variables
    | TCustomType(_, args) -> args |> List.collect variables
    | TFn(args, ret) -> (NEList.toList args @ [ ret ]) |> List.collect variables
    | _ -> []
  let rec hasFn (t : TypeReference) : bool =
    match t with
    | TFn _ -> true
    | TStream t
    | TList t -> hasFn t
    | TDict(k, v) -> hasFn k || hasFn v
    | TTuple(a, b, rest) -> List.exists hasFn (a :: b :: rest)
    | TCustomType(_, args) -> List.exists hasFn args
    | _ -> false
  let given =
    builtin.typeParams
    @ (builtin.parameters |> List.collect (fun p -> variables p.typ))
  hasFn builtin.returnType
  || (List.isEmpty given && not (List.isEmpty (variables builtin.returnType)))

/// The analysis of a test (<param body>, <param closure>), counting a builtin only when
/// <param admits> takes it. A test takes nothing in, so a call through a fn value calls code the
/// walk has seen, unless a builtin on the way handed back code of its own: those count as unknown.
let private testRequirements
  (admits : BuiltInFn -> bool)
  (state : ExecutionState)
  (closure : LibExecution.CallGraph.Requirements.Closure)
  (body : LibExecution.CallGraph.Analysis)
  : LibExecution.CallGraph.Requirements.Result =
  let callEffectsFor (name, version) =
    let key : FQFnName.Builtin = { name = name; version = version }
    match state.fns.builtIn.TryGetValue key with
    | true, builtin when admits builtin && not (handsBackCode builtin) ->
      Some builtin.callEffects
    | _ -> None
  LibExecution.CallGraph.Requirements.forClosedExpression callEffectsFor closure body

/// Whether the analysis of a test's body and everything it calls (<param closure>) is complete
/// and finds no effect at all (not even the clock), counting a builtin only when <param admits>
/// takes its `previewable` and as unknown otherwise. The one walk behind running a test
/// in-process and reusing its cached pass; the two differ only in which builtins they admit.
let private provablyEffectFree
  (admits : Previewable -> bool)
  (state : ExecutionState)
  (closure : LibExecution.CallGraph.Requirements.Closure)
  (body : LibExecution.CallGraph.Analysis)
  : bool =
  let result = testRequirements (fun b -> admits b.previewable) state closure body
  result.complete && not (LibExecution.Effects.performsAny result.requiredEffects)

/// The `Impure` builtins whose answer comes from the op log, its commits or the running build and
/// nothing else, all of which a pass kept at a store version is keyed by. Listed rather than
/// inferred: `configGet`, `scmBranches` or `cliTerminalSize` read state that moves without an op,
/// and their declared effects don't tell them apart.
let private answersFromTheOpLog : Set<string> =
  set
    [ "formatterParse"
      "getAllBuiltinFns"
      "getAllBuiltinValues"
      "getBuildHash"
      "getBuiltinFn"
      "getRuntimeHash"
      "parse"
      "pmBindingsNamed"
      "pmCallerCounts"
      "pmDependencyReview"
      "pmDependents"
      "pmDocsAt"
      "pmFind"
      "pmFindValuesByValueType"
      "pmGet"
      "pmGetCurrentDeprecation"
      "pmGetDeprecationSets"
      "pmGetFnSignature"
      "pmImplCandidates"
      "pmImplPathsBelow"
      "pmLiveReferenceSources"
      "pmLocations"
      "pmNamedReferences"
      "pmReferenceNameOverrides"
      "pmResolve"
      "pmRevisionOperations"
      "pmSearch"
      "pmSearchNamesAndHashes"
      "pmStoredReferenceSnapshots"
      "scmBindings"
      "scmCommits"
      "scmDeps"
      "scmOps"
      "toRepr" ]

/// Whether the analysis of a test (<param closure>, <param body>) is complete and finds package
/// reads and nothing else but raising, through builtins that are `Pure` or answer from the op log:
/// its pass holds for as long as the log holds the same.
let private readsOnlyPackages
  (state : ExecutionState)
  (closure : LibExecution.CallGraph.Requirements.Closure)
  (body : LibExecution.CallGraph.Analysis)
  : bool =
  let admits (b : BuiltInFn) =
    b.previewable = Pure || Set.contains b.name.name answersFromTheOpLog
  let result = testRequirements admits state closure body
  result.complete
  && Set.contains LibExecution.Effects.Effect.PackageRead result.requiredEffects
  && Set.isSubset
    result.requiredEffects
    (set
      [ LibExecution.Effects.Effect.PackageRead; LibExecution.Effects.Effect.Raise ])

/// In the runner, any builtin: one that is `Impure` stops the run before it is called.
let private inRunner (_ : Previewable) = true

/// For a cached pass, `Pure` builtins only: it outlives the run, and an `Impure` builtin may
/// answer differently next time (`toRepr` once a name moves).
let private reusable (previewable : Previewable) =
  match previewable with
  | Pure -> true
  | Impure -> false

// Shared state: concurrent runs read and write it, and it keeps a stopped test `false` for good.
let private inProcessMemo =
  System.Collections.Concurrent.ConcurrentDictionary<PT.Hash, bool>()

// Tests that ran in the runner but called an `Impure` builtin that answers the same there
// (`Interpreter.sameInRunner`): they keep running in the runner, but a pass is never reused.
let private passNotReusable =
  System.Collections.Concurrent.ConcurrentDictionary<PT.Hash, unit>()

/// Whether <param test> starts inside the runner rather than in a worker. Only on positive
/// evidence that it is provably effect free: it writes nothing, prints nothing and asks for no
/// permission. An `Impure` builtin with no declared effect may still be on the way, since many
/// sit only on a failure path (`Stdlib.Test.equal` renders with `toRepr` only when the values
/// differ); if the run actually reaches one it stops before the call and goes to a worker
/// (`executeInProcessTest`), so nothing `Impure` ever runs in the runner. A test's hash covers
/// its body and everything it calls, so the answer is kept for the life of the process, and a
/// test that was stopped is answered `false` from then on.
let private runsInProcess
  (state : ExecutionState)
  (test : PT.PackageTest.PackageTest)
  : bool =
  match inProcessMemo.TryGetValue test.hash with
  | true, known -> known
  | false, _ ->
    let bodies, closure =
      PackagePermissions.analyzeExpressions
        (PackagePermissions.Load.fromStore state.store)
        [ test.body ]
    let inProcess =
      provablyEffectFree inRunner state closure (List.exactlyOne bodies)
    inProcessMemo[test.hash] <- inProcess
    inProcess

/// The traits a `Pure` builtin picks an impl of at run time, by the type of what it is given:
/// what runs there is not in the hash of a test that calls it.
let private traitsPickedBy (builtin : string) : List<string> =
  match builtin with
  | "jsonSerialize"
  | "jsonCheckedSerialize" -> [ PackageRefs.Trait.Stdlib.Json.toJson () ]
  | "jsonParse" -> [ PackageRefs.Trait.Stdlib.Json.fromJson () ]
  | _ -> []

// Shared state, like `inProcessMemo`: a test's hash covers everything it reaches.
let private traitsPickedMemo =
  System.Collections.Concurrent.ConcurrentDictionary<string, Set<string>>()

/// Notes, for each of <param tests> (analyzed as <param bodies> over <param closure>), the traits
/// whose impls it can pick at run time (`traitsPickedBy`), anywhere in what it calls.
let private notePicked
  (closure : LibExecution.CallGraph.Requirements.Closure)
  (tests : List<PT.PackageTest.PackageTest>)
  (bodies : List<LibExecution.CallGraph.Analysis>)
  : unit =
  List.iter2
    (fun (test : PT.PackageTest.PackageTest) (body : LibExecution.CallGraph.Analysis) ->
      let seen = System.Collections.Generic.HashSet<PT.Hash>()
      let pending =
        System.Collections.Generic.Stack<PT.FQFnName.FQFnName>(body.names)
      let mutable traits = Set.empty
      while pending.Count > 0 do
        match pending.Pop() with
        | PT.FQFnName.Builtin b ->
          traits <- Set.union traits (Set.ofList (traitsPickedBy b.name))
        | PT.FQFnName.Package h when seen.Add h ->
          match Map.tryFind h closure with
          | Some(_, calls) -> calls.names |> List.iter pending.Push
          | None -> ()
        | _ -> ()
      let (PT.Hash hash) = test.hash
      traitsPickedMemo[hash] <- traits)
    tests
    bodies

/// For each of <param testHashes>, the traits whose impls the test can pick at run time.
let private traitsPicked
  (state : ExecutionState)
  (pm : PT.PackageManager)
  (testHashes : List<string>)
  : Map<string, Set<string>> =
  let tests =
    testHashes
    |> List.distinct
    |> List.filter (fun h -> not (traitsPickedMemo.ContainsKey h))
    |> List.choose (fun h -> pm.getTest (PT.Hash h))
  if not tests.IsEmpty then
    let bodies, closure =
      PackagePermissions.analyzeExpressions
        (PackagePermissions.Load.fromStore state.store)
        (tests |> List.map _.body)
    notePicked closure tests bodies
  testHashes
  |> List.map (fun h ->
    match traitsPickedMemo.TryGetValue h with
    | true, traits -> h, traits
    | _ -> h, Set.empty)
  |> Map.ofList

/// <param key>, keyed also by the impls on its branch of the traits its test can pick (<param
/// picked>): adding or changing one is a new key, so a pass stored before is not reused.
let private withImpls
  (state : ExecutionState)
  (picked : Map<string, Set<string>>)
  (key : LibDB.TestResults.Key)
  : LibDB.TestResults.Key =
  match Map.tryFind key.test picked, System.Guid.TryParse key.branch with
  | Some traits, (true, branch) when not traits.IsEmpty ->
    let impls =
      traits
      |> Set.toList
      |> List.collect (fun t ->
        state.fns.implCandidates (LibExecution.Branching.Id branch) (Hash t)
        |> List.map (fun c ->
          let (Hash source) = c.source
          $"{t} {source} {c.stamp}"))
      |> List.sort
      |> String.concat "\n"
    let digest =
      System.Security.Cryptography.SHA256.HashData(
        System.Text.Encoding.UTF8.GetBytes impls
      )
      |> System.Convert.ToHexString
    { key with runtime = $"{key.runtime} impls {digest.Substring(0, 16)}" }
  | _ -> key

/// When a passing result of each test may be reused, as the case name of
/// `LanguageTools.PackageManager.Test.CacheSafety`: `Always` when it is provably effect free and
/// every builtin on the way is `Pure` (stricter than `runsInProcess`); `AtStoreVersion` when all
/// it does is read packages; `Never` otherwise. Anything unknown reruns.
///
/// The tests share one closure, so a fn many of them call is analyzed once. The same walk
/// answers `runsInProcess` for each test, which is kept rather than worked out again when the
/// test runs; a test already stopped keeps its `false`.
let private areCacheSafe
  (state : ExecutionState)
  (tests : List<PT.PackageTest.PackageTest>)
  : List<string> =
  let bodies, closure =
    PackagePermissions.analyzeExpressions
      (PackagePermissions.Load.fromStore state.store)
      (tests |> List.map _.body)
  notePicked closure tests bodies
  List.map2
    (fun (test : PT.PackageTest.PackageTest) body ->
      inProcessMemo.TryAdd(
        test.hash,
        provablyEffectFree inRunner state closure body
      )
      |> ignore<bool>
      if provablyEffectFree reusable state closure body then "Always"
      elif readsOnlyPackages state closure body then "AtStoreVersion"
      else "Never")
    tests
    bodies

/// Run a test the analysis cleared in this process, under the same test policy a worker
/// gets, with a counter of its own. It shares the runner's warm package caches; a worker
/// starts cold and copies the store first. `None` when the run reached an `Impure` builtin
/// and stopped before calling it: the test then belongs in a worker.
let private executeInProcessTest
  (caller : ExecutionState)
  (vm : VMState)
  (branchId : System.Guid)
  (test : PT.PackageTest.PackageTest)
  : Task<Option<Dval>> =
  let guest = LibDB.PolicyStore.testState caller.accountID caller
  let state =
    { guest with
        branchId = LibExecution.Branching.BranchId.Id branchId
        access = guest.access |> Permissions.Access.constrainBy vm.activeAccess
        test =
          { guest.test with
              isPackageTest = true
              sideEffectCount = 0
              inRunner = true
              impureInRunner = NoImpure } }
  executeTestBody state test
  |> Task.map (fun result ->
    // Checked whatever the result: a builtin that catches its callee's failure could have
    // swallowed the stop.
    match state.test.impureInRunner with
    | StoppedAtImpure ->
      inProcessMemo[test.hash] <- false
      None
    | SameInRunner ->
      // answered here, but an `Impure` answer can change while the test's hash stays
      // (`toRepr` once a name moves), so its pass must not be reused
      passNotReusable[test.hash] <- ()
      Some(reflectOutcome result)
    | NoImpure -> Some(reflectOutcome result))

/// Every other package test executes its own hash in a fresh worker on a layer over the run's
/// starting store. If no layer can be made, it starts on a private copy.
let private executeIsolatedTest
  (caller : ExecutionState)
  (vm : VMState)
  (runId : System.Guid)
  (branchId : System.Guid)
  (workerHash : string)
  (hash : string)
  (seed : int64)
  : Task<Dval> =
  let guest = LibDB.PolicyStore.testState caller.accountID caller
  let access = guest.access |> Permissions.Access.constrainBy vm.activeAccess
  let request : LibDB.TestProcess.Request =
    { accountID = caller.accountID
      target = LibDB.TestProcess.Target.PackageTest(hash, seed) }
  let outcome =
    LibDB.TestProcess.run
      caller.store
      (LibDB.TestProcess.Layered runId)
      guest
      vm
      access
      branchId
      workerHash
      request
      120000
      80
      24
  let fail message =
    // A broken worker is a failed test, never an expected error from its body.
    let resultType = FQTypeName.fqPackage (PackageRefs.Type.Stdlib.test ())
    Ok(
      DEnum(
        resultType,
        resultType,
        [],
        "Fail",
        [ DList(ValueType.Known KTString, Items([ DString message ])) ]
      )
    )
    |> reflectOutcome
  outcome
  |> Task.map (fun outcome ->
    match outcome with
    | Error message -> fail message
    | Ok output ->
      match output.exitCode, output.cleanupErrors, output.result with
      | 0, [], Some(DEnum(_, _, _, "Ok", [ result ])) -> result
      | _ ->
        fail (
          let assertionMessages =
            match output.result with
            | Some(DEnum(_, _, _, "Ok", [ DEnum(_, _, _, "Ok", [ value ]) ])) ->
              match RT2DT.Dval.fromDT value with
              | DEnum(_, _, _, "Fail", [ DList(_, Items(messages)) ]) ->
                messages
                |> List.choose (function
                  | DString s -> Some s
                  | _ -> None)
              | _ -> []
            | _ -> []
          String.concat
            "\n"
            (assertionMessages
             @ [ $"Isolated test worker exited {output.exitCode} without a successful result"
                 output.stdout
                 output.stderr ]
             @ output.cleanupErrors)
        ))


/// `LanguageTools.PackageManager.Test.CacheSafety`
let private cacheSafetyName () =
  FQTypeName.fqPackage (
    PackageRefs.Type.LanguageTools.PackageManager.Test.cacheSafety ()
  )

/// `LanguageTools.PackageManager.Test.Placement`
let private placementName () =
  FQTypeName.fqPackage (
    PackageRefs.Type.LanguageTools.PackageManager.Test.placement ()
  )

let private resultKeyType () =
  TCustomType(
    NR.ok (
      FQTypeName.fqPackage (
        PackageRefs.Type.LanguageTools.PackageManager.Test.resultKey ()
      )
    ),
    []
  )

/// A `LanguageTools.PackageManager.Test.ResultKey` record, as the store keys on it.
let private resultKeyFromDT (dv : Dval) : Option<LibDB.TestResults.Key> =
  match dv with
  | DRecord(_, _, _, fields) ->
    match
      RecordFields.tryFind "test" fields,
      RecordFields.tryFind "runtime" fields,
      RecordFields.tryFind "branch" fields,
      RecordFields.tryFind "resultType" fields
    with
    | Some(DString test),
      Some(DString runtime),
      Some(DString branch),
      Some(DString resultType) ->
      Some
        { test = test; runtime = runtime; branch = branch; resultType = resultType }
    | _ -> None
  | _ -> None


let fns (pmOf : ExecutionState -> PT.PackageManager) : List<BuiltInFn> =
  [ { name = fn "pmTestWithStoreSnapshot" 0
      typeParams = [ "a" ]
      parameters =
        [ Param.make "branchId" TUuid "The branch the run's tests execute on"
          Param.makeWithArgs
            "run"
            (TFn(NEList.singleton TUuid, TVariable "a"))
            "The test run"
            [ "runId" ] ]
      returnType = TVariable "a"
      description =
        "Shares one starting store snapshot across a test run and cleans it up afterward."
      fn =
        (function
        | state, vm, _, [| DUuid branchId; DApplicable callback |] ->
          let guest = LibDB.PolicyStore.testState state.accountID state
          let access = guest.access |> Permissions.Access.constrainBy vm.activeAccess
          // Read now: by the time the snapshot is ready the VM may be running something else.
          let callerAccess = vm.activeAccess
          task {
            let! prepared =
              LibExecution.PermissionCheck.performHostWithAccess
                state
                vm
                access
                (LibExecution.HostTypes.Operation.FileSnapshot(
                  LibDB.TestProcess.createRunSnapshot state.store branchId
                ))
            match prepared with
            | Ok(LibExecution.HostTypes.Response.FileSnapshot snapshot) ->
              return!
                (LibDB.TestProcess.withStoreSnapshot state.store) snapshot (fun id ->
                  task {
                    // Keep the callback's permissions and per-test counter unchanged.
                    match!
                      Execution.executeApplicable1
                        state
                        callerAccess
                        callback
                        (DUuid id)
                    with
                    | Ok value -> return value
                    | Error(error, stack) ->
                      // VM error protocol: the callback's frames wait here for the raise.
                      vm.nestedCallStack <- stack
                      return raiseRTE error
                  })
            | Error error ->
              return raiseRTE (RuntimeError.UncaughtException(error.message, []))
            | _ -> return Exception.raiseInternal "Invalid test snapshot response" []
          }
          |> Pending.ofTask
        | _ -> incorrectArgs ())
      previewable = Impure
      // The callback may write. Keep it in program order, rather than letting
      // the interpreter defer this scope as an asynchronous package read.
      callEffects = set [ Effect.Native; Effect.Raise ]
      deprecated = NotDeprecated }

    { name = fn "pmTestWorkerExecute" 0
      typeParams = []
      parameters = [ Param.make "request" TBytes ""; Param.make "access" TBytes "" ]
      returnType = TTuple(TBytes, TInt64, [])
      description =
        "Executes a serialized test request with its inherited permissions and returns its serialized result and exit code."
      fn =
        (function
        | state, vm, _, [| DBytes request; DBytes access |] ->
          let request = LibExecution.Bytes.readBytes state request
          let access = LibExecution.Bytes.readBytes state access
          executeWorker pmOf { state with access = vm.activeAccess } request access
          |> Pending.ofTask
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native ]
      deprecated = NotDeprecated }

    { name = fn "pmTestResultGetMany" 0
      typeParams = []
      parameters =
        [ Param.make "keys" (TList(resultKeyType ())) "Which stored results" ]
      returnType = TList(TypeReference.option TString)
      description =
        "The outcome `dark test run` stored under each of <param keys>, in order, "
        + "or None where it has none. One read for all of them."
      fn =
        (function
        | exeState, _, _, [| DList(_, Items(keyDvals)) |] ->
          let keys = keyDvals |> List.choose resultKeyFromDT
          if keys.Length <> keyDvals.Length then
            incorrectArgs ()
          else
            let picked =
              traitsPicked exeState (pmOf exeState) (keys |> List.map _.test)
            let keys = keys |> List.map (withImpls exeState picked)
            let outcomes = LibDB.TestResults.getMany exeState.store keys
            outcomes
            |> List.map (Option.map DString >> Dval.option KTString)
            |> Dval.list (
              KTCustomType(
                Dval.optionType (),
                [ LibExecution.ValueType.known KTString ]
              )
            )
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    { name = fn "pmTestResultPut" 0
      typeParams = []
      parameters =
        [ Param.make "key" (resultKeyType ()) "Which stored result"
          Param.make
            "outcome"
            TString
            "The outcome to store, replacing any already there" ]
      returnType = TUnit
      description =
        "Stores <param outcome> under <param key> in the `dark test run` result cache."
      fn =
        (function
        | exeState, _, _, [| keyDval; DString outcome |] ->
          match resultKeyFromDT keyDval with
          | Some key ->
            let picked = traitsPicked exeState (pmOf exeState) [ key.test ]
            LibDB.TestResults.put
              exeState.store
              (withImpls exeState picked key)
              outcome
            DUnit
          | None -> incorrectArgs ()
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead; Effect.PackageWrite ]
      deprecated = NotDeprecated }

    { name = fn "pmExpressionEffects" 0
      typeParams = []
      parameters =
        [ Param.make
            "body"
            (TCustomType(NR.ok (PT2DT.Expr.typeName ()), []))
            "A resolved expression with no free variables" ]
      returnType =
        TTuple(
          TList(TCustomType(NR.ok (EffectsToDT.Effect.typeName ()), [])),
          TBool,
          []
        )
      description =
        "Reports the effects of an expression and whether analysis followed every "
        + "call, without saving or running the expression."
      fn =
        (function
        | state, _, _, [| body |] ->
          let bodies, closure =
            PackagePermissions.analyzeExpressions
              (PackagePermissions.Load.fromStore state.store)
              [ PT2DT.Expr.fromDT body ]
          let result =
            testRequirements (fun _ -> true) state closure (List.exactlyOne bodies)
          DTuple(EffectsToDT.toDT result.requiredEffects, DBool result.complete, [])
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    { name = fn "pmTestsAreCacheSafe" 0
      typeParams = []
      parameters =
        [ Param.make
            "testHashes"
            (TList(TCustomType(NR.ok (PT2DT.Hash.typeName ()), [])))
            "Hashes of the package tests to analyze" ]
      returnType = TList(TCustomType(NR.ok (cacheSafetyName ()), []))
      description =
        "Checks each test and the functions it calls to decide when a cached pass "
        + "can be reused, one answer per hash, in order: always, while the store holds "
        + "the same (a test that only reads packages), or never, when reuse cannot be "
        + "proved safe."
      fn =
        (function
        | state, _, _, [| DList(_, Items(hashes)) |] ->
          let pm = pmOf state
          let tests = hashes |> List.map (PT2DT.Hash.fromDT >> pm.getTest)
          let found = tests |> List.choose (fun test -> test)
          let safe = areCacheSafe state found
          let safe = List.zip (found |> List.map _.hash) safe |> Map.ofList
          let answer case =
            DEnum(cacheSafetyName (), cacheSafetyName (), [], case, [])
          tests
          |> List.map (function
            | Some test ->
              answer (Map.tryFind test.hash safe |> Option.defaultValue "Never")
            | None -> answer "Never")
          |> Dval.list (KTCustomType(cacheSafetyName (), []))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    { name = fn "testCounter" 0
      typeParams = []
      parameters =
        [ Param.make "increment" TBool "Whether to add one to the counter first" ]
      returnType = TInt64
      description =
        "This test's counter, which starts at zero for each test run, after adding one "
        + "if <param increment>. Use to check how often a callback or expression runs. "
        + "Only available while a package test is running."
      fn =
        (function
        | state, _, _, [| DBool increment |] ->
          requireRunningPackageTest
            state
            (if increment then
               "Stdlib.Test.incrementCounter"
             else
               "Stdlib.Test.counterValue")
          // Atomic: spawned children share their test's counter.
          let count =
            if increment then
              System.Threading.Interlocked.Increment(&state.test.sideEffectCount)
            else
              System.Threading.Volatile.Read(&state.test.sideEffectCount)
          count |> int64 |> Dval.int64
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Raise ]
      deprecated = NotDeprecated }

    { name = fn "testOnRealClock" 0
      typeParams = [ "a" ]
      parameters =
        [ Param.makeWithArgs
            "f"
            (TFn(NEList.singleton TUnit, TVariable "a"))
            ""
            [ "unit" ] ]
      returnType = TVariable "a"
      description =
        "Applies <param f> on the real clock, in a package test, which otherwise runs on a "
        + "virtual one. Only available while a package test is running."
      fn =
        (function
        | state, vm, _, [| DApplicable f |] ->
          requireRunningPackageTest state "Stdlib.Test.onRealClock"
          task {
            match!
              Execution.executeApplicable1
                { state with clock = LibExecution.HostClock.Real }
                vm.activeAccess
                f
                DUnit
            with
            | Ok value -> return value
            | Error(error, stack) ->
              vm.nestedCallStack <- stack
              return raiseRTE error
          }
          |> Pending.ofTask
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Clock; Effect.Raise ]
      deprecated = NotDeprecated }

    { name = fn "pmTestPlacement" 0
      typeParams = []
      parameters =
        [ Param.make
            "testHash"
            (TCustomType(NR.ok (PT2DT.Hash.typeName ()), []))
            "Hash of the package test to classify" ]
      returnType = TCustomType(NR.ok (placementName ()), [])
      description =
        "Where `pmExecuteTest` runs the test: inside this process only when analysis "
        + "shows it needs no effect, and in a fresh process and store from then on once a "
        + "run of it stopped at an `Impure` builtin. A pass is not reused once a run of it "
        + "called one that answers the same in this process."
      fn =
        (function
        | state, _, _, [| hashDval |] ->
          let case =
            match (pmOf state).getTest (PT2DT.Hash.fromDT hashDval) with
            | Some test when runsInProcess state test ->
              if passNotReusable.ContainsKey test.hash then
                "RunnerNotReused"
              else
                "Runner"
            | _ -> "Worker"
          DEnum(placementName (), placementName (), [], case, [])
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.PackageRead ]
      deprecated = NotDeprecated }

    { name = fn "pmExecuteTest" 0
      typeParams = []
      parameters =
        [ Param.make "runId" TUuid "The run whose starting store to use"
          Param.make "seed" TInt64 "The run's seed for the test's random values"
          Param.make "branchId" TUuid "The branch to execute on"
          Param.make
            "testHash"
            (TCustomType(NR.ok (PT2DT.Hash.typeName ()), []))
            "Hash of the package test to execute"
          Param.makeWithArgs
            "worker"
            (TFn(NEList.singleton (TList TString), TInt64))
            "The worker entry point"
            [ "args" ] ]
      returnType =
        TypeReference.result
          (TCustomType(
            NR.ok (
              FQTypeName.fqPackage (
                PackageRefs.Type.LanguageTools.RuntimeTypes.dval ()
              )
            ),
            []
          ))
          (TCustomType(
            NR.ok (
              FQTypeName.fqPackage (
                PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.error ()
              )
            ),
            []
          ))
      description =
        "Runs a package test with test permissions: in this process when analysis shows "
        + "it needs no effect and the run calls only `Pure` builtins, otherwise in a fresh "
        + "process and store, cleaned up "
        + "afterwards. Returns the value or runtime error. "
        + "The Dark caller decides whether it passed."
      fn =
        (function
        | exeState,
          vm,
          _,
          [| DUuid runId
             DInt64 seed
             DUuid branchId
             hashDval
             DApplicable(AppNamedFn { name = FQFnName.Package(Hash workerHash)
                                      argsSoFar = []
                                      typeArgs = [] }) |] ->
          let (PT.Hash hashStr as hash) = PT2DT.Hash.fromDT hashDval
          match (pmOf exeState).getTest hash with
          | None ->
            reflectOutcome (
              Error(RuntimeError.VariableNotFound $"package test {hashStr}", [])
            )
          | Some test ->
            // The process reads `vm.activeAccess` before anything waits, so the two runs see
            // this call's.
            let inRunner =
              if runsInProcess exeState test then
                executeInProcessTest exeState vm branchId test
              else
                Task.FromResult None
            let isolated () =
              executeIsolatedTest exeState vm runId branchId workerHash hashStr seed
            task {
              match! inRunner with
              | Some outcome -> return outcome
              | None -> return! isolated ()
            }
            |> Pending.ofTask
        | _ -> incorrectArgs ())
      previewable = Impure
      // Runs a whole test in a child process. As a package read alone the interpreter would
      // overlap it, so a `List.map` over tests would start one child per element at once.
      callEffects = set [ Effect.PackageRead; Effect.Native ]
      deprecated = NotDeprecated } ]


let builtins pmOf = LibExecution.Builtin.make [] (fns pmOf)


/// Builtins only our own package tests call. `dark test` and its workers add them; no other run
/// has them.
let testFns : List<BuiltInFn> =
  [ { name = fn "pmTestRaiseRuntimeError" 0
      typeParams = [ "a" ]
      parameters = [ Param.make "message" TString "The injected exception message" ]
      returnType = TVariable "a"
      description =
        "Raises a runtime error so a package test can check error propagation and messages. "
        + "Only available while a package test is running."
      fn =
        (function
        | state, _, _, [| DString message |] ->
          requireRunningPackageTest state "Darklang.Language.Tests.raiseRuntimeError"
          raiseRTE (RuntimeError.UncaughtException(message, []))
        | _ -> incorrectArgs ())
      // Pure: inside a test, the same message always raises the same error, so a test that
      // checks how an error propagates can run in-process and keep its cached pass.
      previewable = Pure
      callEffects = set [ Effect.Raise ]
      deprecated = NotDeprecated } ]


let testBuiltins () = LibExecution.Builtin.make [] testFns
