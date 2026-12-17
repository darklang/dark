/// Processes, as Dark sees them: the table `dark ps` renders, and spawn, await and cancel over
/// the scheduler.
///
/// Beside Reflection for the same reason: these report on the system executing the code.
/// Everything here is a copy taken on the scheduler thread through `Scheduler.Snapshot`; nothing
/// hands Dark a reference into a running VM. Rendering is Dark's (`cli/ps.dark`).
module Builtins.Language.Libs.Exec

open Prelude
open LibExecution.RuntimeTypes

module Builtin = LibExecution.Builtin
open Builtin.Shortcuts

module Dval = LibExecution.Dval
module RT2DT = LibExecution.RuntimeTypesToDarkTypes
module PackageRefs = LibExecution.PackageRefs
module NR = LibExecution.RuntimeTypes.NameResolution
module Scheduler = LibExecution.Scheduler
module HE = LibExecution.HostEvents
module HostTypes = LibExecution.HostTypes


let private typ (name : unit -> string) : FQTypeName.FQTypeName =
  FQTypeName.fqPackage (name ())

let private enumOf (name : unit -> string) (case : string) (fields : List<Dval>) =
  let tn = typ name
  DEnum(tn, tn, [], case, fields)

let private recordOf (name : unit -> string) (fields : List<string * Dval>) =
  let tn = typ name
  DRecord(tn, tn, [], RecordFields.ofList fields)


let private eventSpecToDT (spec : HE.EventSpec) : Dval =
  let case = enumOf PackageRefs.Type.Stdlib.Host.eventSpec
  match spec with
  | HE.EventSpec.Key -> case "Key" []
  | HE.EventSpec.Readable fd -> case "Readable" [ DInt64(int64 fd) ]
  | HE.EventSpec.Resized -> case "Resized" []
  | HE.EventSpec.StoreChanged -> case "StoreChanged" []
  | HE.EventSpec.Timer ms -> case "Timer" [ DInt64 ms ]
  | HE.EventSpec.ExecDone id -> case "ExecDone" [ DUuid id ]
  | HE.EventSpec.StdinLine -> case "StdinLine" []
  | HE.EventSpec.StdinBytes n -> case "StdinBytes" [ DInt64(int64 n) ]

let private parkedToDT (parked : Scheduler.Parked) : Dval =
  let case = enumOf PackageRefs.Type.LanguageTools.Exec.parkedOn
  match parked with
  | Scheduler.OnHost op -> case "Host" [ DString(HostTypes.describeOperation op) ]
  | Scheduler.OnBuiltin b -> case "Builtin" [ RT2DT.FQFnName.Builtin.toDT b ]
  | Scheduler.OnPackageFn h -> case "PackageFn" [ RT2DT.FQFnName.Package.toDT h ]
  | Scheduler.OnLambda -> case "Lambda" []
  | Scheduler.OnRareOpcode -> case "RareOpcode" []
  | Scheduler.OnEvent specs ->
    let specs = specs |> List.map eventSpecToDT
    case
      "Events"
      [ DList(
          ValueType.Known(
            KTCustomType(typ PackageRefs.Type.Stdlib.Host.eventSpec, [])
          ),
          Items(specs)
        ) ]
  | Scheduler.OnProcess pid -> case "Process" [ DUuid pid ]

let private statusToDT (status : Scheduler.Status) : Dval =
  let case = enumOf PackageRefs.Type.LanguageTools.Exec.status
  match status with
  | Scheduler.Runnable -> case "Runnable" []
  | Scheduler.Parked parked -> case "Parked" [ parkedToDT parked ]
  | Scheduler.Done -> case "Done" []
  | Scheduler.Failed(rte, _) -> case "Failed" [ RT2DT.RuntimeError.toDT rte ]

let private entryToDT (entry : Scheduler.Entry) : Dval =
  let case = enumOf PackageRefs.Type.LanguageTools.Exec.entry
  match entry with
  | Scheduler.EntryFunction name -> case "Function" [ RT2DT.FQFnName.toDT name ]
  | Scheduler.EntryExpr -> case "Expr" []

let summaryToDT (p : Scheduler.ProcessSummary) : Dval =
  recordOf
    PackageRefs.Type.LanguageTools.Exec.summary
    [ "id", DUuid p.id
      "entry", entryToDT p.entry
      "status", statusToDT p.status
      "parent", Dval.option KTUuid (p.parent |> Option.map DUuid)
      "started", DDateTime(LibExecution.DarkDateTime.fromDateTime p.started)
      "instructionsTaken", DInt64 p.instructionsTaken
      "allocated", DInt64 p.allocated
      "inflight", DInt64(int64 p.inflight) ]

let summaryType () =
  KTCustomType(typ PackageRefs.Type.LanguageTools.Exec.summary, [])

let private machineProcessToDT (e : LibExecution.HostRegistry.Entry) : Dval =
  recordOf
    PackageRefs.Type.LanguageTools.Exec.machineProcess
    [ "pid", DInt64(int64 e.pid)
      "title", DString e.title
      "command", DString e.command
      "branch", DString e.branch
      "started", DDateTime(LibExecution.DarkDateTime.fromDateTime e.started) ]

let private machineProcessType () =
  KTCustomType(typ PackageRefs.Type.LanguageTools.Exec.machineProcess, [])

let private detailToDT (p : Scheduler.ProcessSummary) : Dval =
  let frames = p.frames |> List.map RT2DT.ExecutionPoint.toDT
  recordOf
    PackageRefs.Type.LanguageTools.Exec.detail
    [ "summary", summaryToDT p
      "frames", Dval.list (RT2DT.ExecutionPoint.knownType ()) frames ]

/// What stderr says once when `exec.policy` cannot be used for a turn: the setting, what went
/// wrong, and how to put it back.
let policyComplaint (policy : string) (what : string) : string =
  $"warning: exec.policy: {policy} {what}; round robin for this turn.\n"
  + "  hint: `dark config unset exec.policy` resets it."

/// A scheduling policy written in Dark, as the scheduler's `Chooser`: `fn` takes the runnable
/// processes (`List<LanguageTools.Exec.Summary>`, oldest first) and answers `Some id` to step next, or
/// `None` for no preference. It runs on the scheduler's own thread, unscheduled, between slices,
/// so it should be quick and should not wait; a failure or an answer of another shape counts as
/// no preference for that turn, and the first failure is said once on stderr.
let chooserFor
  (state : ExecutionState)
  (fn : FQFnName.FQFnName)
  : List<Scheduler.ProcessSummary> -> Option<Scheduler.ProcessId> =
  // The policy's own calls are nobody's business: they are not in the trace of whatever runs.
  let state = { state with tracing = LibExecution.Execution.noTracing }
  let mutable complained = false
  let complain (what : string) =
    if not complained then
      complained <- true
      let name =
        LibExecution.Execution.now state (fun state ->
          LibExecution.Execution.fnNameToString state fn)
      System.Console.Error.WriteLine(policyComplaint name what)
  fun runnable ->
    let arg =
      DList(ValueType.Known(summaryType ()), Items(runnable |> List.map summaryToDT))
    try
      match
        LibExecution.Execution.now state (fun state ->
          LibExecution.Execution.executeFunction state fn [] (NEList.singleton arg))
      with
      | Ok(DEnum(_, _, _, "Some", [ DUuid id ])) -> Some id
      | Ok(DEnum(_, _, _, "None", [])) -> None
      | Ok other ->
        let shown =
          LibExecution.Execution.now state (fun state ->
            LibExecution.Execution.dvalToRepr state other)
        complain $"answered {shown} rather than a process id"
        None
      | Error(rte, _) ->
        let shown =
          LibExecution.Execution.now state (fun state ->
            LibExecution.Execution.runtimeErrorMessage state rte)
        complain $"failed ({shown})"
        None
    with ex ->
      complain $"failed ({ex.Message})"
      None


/// The table of the scheduler this call runs under; a run nobody scheduled sees the shared one,
/// where its own spawns live.
let private snapshot () : List<Scheduler.ProcessSummary> =
  Scheduler.Scheduler.CurrentOrShared.Snapshot()
  |> List.sortBy (fun p -> p.started)


/// `Stdlib.Exec.Handle<'a>`: what `spawn` hands back, `{ id }`.
let private handleOf (pid : Scheduler.ProcessId) : Dval =
  let tn = typ PackageRefs.Type.Stdlib.Exec.handle
  DRecord(tn, tn, [ ValueType.Unknown ], RecordFields.ofList [ "id", DUuid pid ])

let private pidOfHandle (h : Dval) : Scheduler.ProcessId =
  match h with
  | DRecord(_, _, _, fields) ->
    match RecordFields.tryFind "id" fields with
    | Some(DUuid pid) -> pid
    | _ -> RuntimeError.UncaughtException("not a handle", []) |> raiseRTE
  | _ -> RuntimeError.UncaughtException("not a handle", []) |> raiseRTE

/// The result a finished process gives its awaiter: its value, or its error raised again here
/// with the frames it failed in kept below the caller's. First, the counts of the finished
/// processes the caller spawned (the awaited one among them, when the caller spawned it) are
/// added to the caller's, on its thread: an await or select is where a spawner joins.
let private resultOf (vm : VMState) (result : ExecutionResult) : Dval =
  vm.stats.JoinFinished()
  match result with
  | Ok dv -> dv
  | Error(rte, stack) ->
    vm.nestedCallStack <- stack
    raiseRTE rte

/// A handle nothing answers to: never spawned on this instance, already awaited, or finished so
/// long ago that even its answer has been dropped.
let private noSuchProcess () : RuntimeError.Error =
  RuntimeError.UncaughtException(
    "no process has this handle: it was not spawned here, its answer was already awaited, "
    + "or it finished long enough ago that its answer was dropped",
    []
  )

/// Where the process behind a handle is: still in the scheduler's table, or gone from it with
/// its answer kept until somebody takes it, which is what makes a long `Exec.parallelMap` work.
type private Found =
  | Running of Scheduler.Process
  | Finished of ExecutionResult

/// Look up `pid`, taking its kept answer if its row has gone. Raises for a handle nobody has.
let private find (sched : Scheduler.Scheduler) (pid : Scheduler.ProcessId) : Found =
  match sched.Find pid with
  | Some p -> Running p
  | None ->
    match sched.TakeResult pid with
    | Some result -> Finished result
    | None -> noSuchProcess () |> raiseRTE

/// `Option<'a>` for a handle's `'a`, which nothing here knows: an unknown.
let private optionOfAny (dv : Option<Dval>) : Dval =
  let tn = Dval.optionType ()
  match dv with
  | Some dv -> DEnum(tn, tn, [ ValueType.Unknown ], "Some", [ dv ])
  | None -> DEnum(tn, tn, [ ValueType.Unknown ], "None", [])

/// Tell `ps` what the calling process is about to park on.
let private parkOn (p : Scheduler.Process) : unit =
  match Scheduler.Scheduler.CurrentProcess with
  | Some me -> me.parkHint <- ValueSome(Scheduler.OnProcess p.id)
  | None -> ()

/// `p`'s answer, now its awaiter's: the copy kept for a later await goes, so a long session does
/// not hold every answer it ever awaited.
let private taken
  (sched : Scheduler.Scheduler)
  (p : Scheduler.Process)
  (result : ExecutionResult)
  : ExecutionResult =
  sched.TakeResult p.id |> ignore<Option<ExecutionResult>>
  result

/// Wait for `p`, parking the calling process when there is one.
let private awaitProcess
  (sched : Scheduler.Scheduler)
  (vm : VMState)
  (p : Scheduler.Process)
  : Dval =
  let task = p.completion.Task
  if not task.IsCompletedSuccessfully then parkOn p
  task
  |> LibExecution.Pending.map (fun result -> resultOf vm (taken sched p result))


let fns () : List<BuiltInFn> =
  [ { name = fn "execMachineList" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType =
        TList(
          TCustomType(
            NR.ok (typ PackageRefs.Type.LanguageTools.Exec.machineProcess),
            []
          )
        )
      description =
        "Every Dark process on this machine that is still running, oldest first: pid, what it "
        + "runs, its command line, its branch, when it started. From the registry each CLI "
        + "writes under the rundir at startup."
      fn =
        (function
        | state, _, _, [| DUnit |] ->
          let rows =
            state.host.registry
            |> Option.map LibExecution.HostRegistry.list
            |> Option.defaultValue []
            |> List.map machineProcessToDT
          DList(ValueType.Known(machineProcessType ()), Items(rows))
        | _ -> incorrectArgs ())
      previewable = Impure
      deprecated = NotDeprecated
      // The table is not a trace; `TraceRead`/`TraceWrite` are borrowed because they are
      // on by default and a read is a read: `ps` needs no permission of its own.
      callEffects = set [ LibExecution.Effects.Effect.TraceRead ] }
    { name = fn "execList" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType =
        TList(
          TCustomType(NR.ok (typ PackageRefs.Type.LanguageTools.Exec.summary), [])
        )
      description =
        "Every process the scheduler in this instance knows, oldest first, finished ones "
        + "included. Empty when nothing is running under a scheduler."
      fn =
        (function
        | _, _, _, [| DUnit |] ->
          let rows = snapshot () |> List.map summaryToDT
          DList(ValueType.Known(summaryType ()), Items(rows))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ LibExecution.Effects.Effect.TraceRead ]
      deprecated = NotDeprecated }


    { name = fn "execInspect" 0
      typeParams = []
      parameters = [ Param.make "id" TUuid "" ]
      returnType =
        TypeReference.option (
          TCustomType(NR.ok (typ PackageRefs.Type.LanguageTools.Exec.detail), [])
        )
      description =
        "One process with its call stack (outermost first), or None for an id nobody has."
      fn =
        (function
        | _, _, _, [| DUuid id |] ->
          let found = snapshot () |> List.tryFind (fun p -> p.id = id)
          let detailType =
            KTCustomType(typ PackageRefs.Type.LanguageTools.Exec.detail, [])
          Dval.option detailType (found |> Option.map detailToDT)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ LibExecution.Effects.Effect.TraceRead ]
      deprecated = NotDeprecated }


    { name = fn "execWorkerCount" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType = TInt64
      description =
        "How many processes the scheduler runs at once: its worker threads, one per core this "
        + "process may use (so a CPU affinity or container limit counts, unlike the host's core "
        + "count)."
      fn =
        (function
        | state, _, _, [| DUnit |] -> Dval.dint64 (int64 state.exec.workers)
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "execSpawn" 0
      typeParams = [ "a" ]
      parameters =
        [ Param.makeWithArgs
            "f"
            (TFn(NEList.singleton TUnit, TVariable "a"))
            ""
            [ "unit" ] ]
      returnType =
        TCustomType(
          NR.ok (typ PackageRefs.Type.Stdlib.Exec.handle),
          [ TVariable "a" ]
        )
      description =
        "Start `f ()` as a process of its own, on another core when one is free, and hand back "
        + "the handle `await` takes. It runs under the same access as the caller had here."
      fn =
        (function
        | state, vm, _, [| DApplicable f |] ->
          let s = Scheduler.Scheduler.CurrentOrShared
          let parent =
            Scheduler.Scheduler.CurrentProcess |> Option.map (fun p -> p.id)
          // Counts of its own when this VM is counting: it runs on another worker at the same
          // time as this one. Added to this VM's when it finishes and this VM next joins.
          let p =
            s.SpawnApply(
              state,
              f,
              DUnit,
              parent,
              vm.activeAccess,
              ?stats = InterpreterStats.ForProcess vm.stats
            )
          handleOf p.id
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ LibExecution.Effects.Effect.Concurrency ]
      deprecated = NotDeprecated }


    { name = fn "execAwait" 0
      typeParams = [ "a" ]
      parameters =
        [ Param.make
            "handle"
            (TCustomType(
              NR.ok (typ PackageRefs.Type.Stdlib.Exec.handle),
              [ TVariable "a" ]
            ))
            "" ]
      returnType = TVariable "a"
      description =
        "The value the process behind `handle` finished with, waiting for it if it has not. Its "
        + "error, if it failed, is raised here."
      fn =
        (function
        | _, vm, _, [| handle |] ->
          let sched = Scheduler.Scheduler.CurrentOrShared
          match find sched (pidOfHandle handle) with
          | Running p -> awaitProcess sched vm p
          | Finished result -> (resultOf vm result)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ LibExecution.Effects.Effect.Raise ]
      deprecated = NotDeprecated }


    { name = fn "execAwaitWithin" 0
      typeParams = [ "a" ]
      parameters =
        [ Param.make "ms" TInt64 ""
          Param.make
            "handle"
            (TCustomType(
              NR.ok (typ PackageRefs.Type.Stdlib.Exec.handle),
              [ TVariable "a" ]
            ))
            "" ]
      returnType = TypeReference.option (TVariable "a")
      description =
        "`execAwait`, giving up after `ms` milliseconds: None then, and the process keeps "
        + "running."
      fn =
        (function
        | state, vm, _, [| DInt64 ms; handle |] ->
          let sched = Scheduler.Scheduler.CurrentOrShared
          let some (result : ExecutionResult) =
            optionOfAny (Some(resultOf vm result))
          match find sched (pidOfHandle handle) with
          | Finished result -> (some result)
          | Running p ->
            let task = p.completion.Task
            if task.IsCompletedSuccessfully then
              (some (taken sched p task.Result))
            elif ms <= 0L then
              (optionOfAny None)
            else
              parkOn p
              sched.AwaitWithin(p, int ms, state.clock)
              |> LibExecution.Pending.map (fun result ->
                match result with
                | Some result -> some (taken sched p result)
                | None -> optionOfAny None)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ LibExecution.Effects.Effect.Raise ]
      deprecated = NotDeprecated }


    { name = fn "execSelect" 0
      typeParams = [ "a" ]
      parameters =
        [ Param.make
            "handles"
            (TList(
              TCustomType(
                NR.ok (typ PackageRefs.Type.Stdlib.Exec.handle),
                [ TVariable "a" ]
              )
            ))
            "" ]
      returnType =
        TTuple(
          TCustomType(
            NR.ok (typ PackageRefs.Type.Stdlib.Exec.handle),
            [ TVariable "a" ]
          ),
          TVariable "a",
          []
        )
      description =
        "The first of `handles` to finish, with its value; waits when none has. An empty list "
        + "is an error."
      fn =
        (function
        | state, vm, _, [| DList(_, Items(handles)) |] ->
          let s = Scheduler.Scheduler.CurrentOrShared
          // A handle whose row has left the capped display table has finished, and its
          // answer is kept until taken, so it wins the race outright. Rows go once 64
          // OTHER processes finish, which any caller selecting over work that itself
          // spawns will reach.
          // one lookup per handle: a second one could miss a process that finished in between
          let rec look procs hs =
            match hs with
            | [] -> None, List.rev procs
            | h :: rest ->
              match find s (pidOfHandle h) with
              | Finished result -> Some(h, result), []
              | Running p -> look ((h, p) :: procs) rest
          let forgotten, procs = look [] handles
          match forgotten, procs with
          | Some(h, result), _ -> (DTuple(h, resultOf vm result, []))
          | None, [] ->
            RuntimeError.UncaughtException("select needs at least one handle", [])
            |> raiseRTE
          | None, _ ->
            let answer (h : Dval, p : Scheduler.Process) : Dval =
              DTuple(h, resultOf vm (taken s p p.completion.Task.Result), []) // landed
            match
              procs |> List.tryFind (fun (_, p) -> p.completion.Task.IsCompleted)
            with
            | Some done' -> (answer done')
            | None when state.clock.IsVirtual ->
              // awaited on the loop rather than `WhenAny`, whose hop through the pool would
              // let a virtual clock move before the winner is back
              let first = System.Threading.Tasks.TaskCompletionSource<Dval>()
              for won in procs do
                task {
                  let! _ = (snd won).completion.Task
                  first.TrySetResult(answer won) |> ignore<bool>
                }
                |> ignore<System.Threading.Tasks.Task<unit>>
              LibExecution.Pending.ofTask first.Task
            | None ->
              System.Threading.Tasks.Task.WhenAny(
                procs
                |> List.map (fun (_, p) ->
                  p.completion.Task :> System.Threading.Tasks.Task)
              )
              |> LibExecution.Pending.map (fun first ->
                match
                  procs
                  |> List.tryFind (fun (_, p) ->
                    obj.ReferenceEquals(p.completion.Task, first))
                with
                | Some won -> answer won
                | None ->
                  Exception.raiseInternal "select: the winner is not a handle" [])
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ LibExecution.Effects.Effect.Raise ]
      deprecated = NotDeprecated }


    { name = fn "execStop" 0
      typeParams = []
      parameters = [ Param.make "id" TUuid ""; Param.make "hard" TBool "" ]
      returnType = TBool
      description =
        "Stop the process with this id, and its children. It fails at its next "
        + "turn: with 'cancelled' after what it is doing on the host completes, or, if `hard`, "
        + "with 'killed from ps' without waiting for it (a parked one is given its turn now). "
        + "False for an id nobody has."
      fn =
        (function
        | _, _, _, [| DUuid id; DBool hard |] ->
          let sched = Scheduler.Scheduler.CurrentOrShared
          DBool(if hard then sched.Kill id else sched.Cancel id)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ LibExecution.Effects.Effect.TraceWrite ]
      deprecated = NotDeprecated } ]


let builtins () : Builtins = Builtin.make [] (fns ())
