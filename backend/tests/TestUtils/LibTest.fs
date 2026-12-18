module TestUtils.LibTest

// Functions which are not part of the Dark standard library, but which are
// useful for testing

open System.Threading.Tasks

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts

module VT = LibExecution.ValueType
module PT = LibExecution.ProgramTypes
module Dval = LibExecution.Dval
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module PackageRefs = LibExecution.PackageRefs
module Pending = LibExecution.Pending


/// Awaits a test can release by hand, so a scheduler test can decide the order things finish in.
module Gates =
  let private gates =
    System.Collections.Concurrent.ConcurrentDictionary<int64, TaskCompletionSource<unit>>()

  let private gate (n : int64) : TaskCompletionSource<unit> =
    gates.GetOrAdd(
      n,
      fun _ ->
        TaskCompletionSource<unit>(
          TaskCreationOptions.RunContinuationsAsynchronously
        )
    )

  let wait (n : int64) : Task<unit> = (gate n).Task

  let release (n : int64) : unit = (gate n).TrySetResult() |> ignore<bool>

  /// Gates something has waited on and nobody has released, in order.
  let waiting () : List<int64> =
    gates
    |> Seq.filter (fun kv -> not kv.Value.Task.IsCompleted)
    |> Seq.map (fun kv -> kv.Key)
    |> List.ofSeq
    |> List.sort

  /// Every gate released, then forgotten. Released, not just dropped: a test that failed
  /// before releasing its read would otherwise leave it in flight for good, counted against
  /// `Promises.maxInflight` by every test after it.
  let reset () : unit =
    for kv in gates do
      kv.Value.TrySetResult() |> ignore<bool>
    gates.Clear()


/// Reads in flight that land on the thread that lands them, with whatever context that thread
/// has: no continuation of theirs is queued or carries the waiter's context. A read from the
/// host can land like that; `Gates` cannot, since a gate's waiters always go to the pool.
module RawReads =
  let private reads =
    System.Collections.Concurrent.ConcurrentDictionary<int64, TaskCompletionSource<Dval>>()

  let private read (n : int64) : TaskCompletionSource<Dval> =
    reads.GetOrAdd(n, (fun _ -> TaskCompletionSource<Dval>()))

  let task (n : int64) : Task<Dval> = (read n).Task

  /// Lands read `n` with `value`, here, on the calling thread.
  let finish (n : int64) (value : Dval) : unit =
    (read n).TrySetResult value |> ignore<bool>

  let waiting (n : int64) : bool =
    match reads.TryGetValue n with
    | true, r -> not r.Task.IsCompleted
    | false, _ -> false


/// What ran, in what order, across processes. Test-only.
module Trace =
  let private entries = System.Collections.Concurrent.ConcurrentQueue<string>()
  let record (s : string) : unit = entries.Enqueue s
  /// Everything recorded so far, removed as it is read. One at a time: copying the queue and then
  /// clearing it would throw away a line recorded in between, and a test waiting for that line
  /// would wait out its whole timeout.
  let take () : List<string> =
    let all = ResizeArray<string>()
    let mutable entry = null
    while entries.TryDequeue(&entry) do
      all.Add entry
    List.ofSeq all


/// What each `testTrackedStream` saw, by its label: a "pull" per pull of the source, a
/// "dispose" each time its disposer ran. Per label, so tests running at once keep apart.
module StreamLog =
  let private logs =
    System.Collections.Concurrent.ConcurrentDictionary<string, ResizeArray<string>>()
  let record (label : string) (entry : string) : unit =
    let log = logs.GetOrAdd(label, (fun _ -> ResizeArray<string>()))
    lock log (fun () -> log.Add entry)
  let take (label : string) : List<string> =
    match logs.TryRemove label with
    | true, log -> List.ofSeq log
    | false, _ -> []


let fns () : List<BuiltInFn> =
  [ { name = fn "testGateWait" 0
      typeParams = []
      parameters = [ Param.make "gate" TInt64 "" ]
      returnType = TUnit
      description =
        "Waits until the test releases this gate (`LibTest.Gates.release`)."
      fn =
        (function
        | _, _, _, [| DInt64 n |] -> Gates.wait n |> Pending.map (fun () -> DUnit)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "testGateThreads" 0
      typeParams = []
      parameters = [ Param.make "gate" TInt64 "" ]
      returnType = TTuple(TInt64, TInt64, [])
      description =
        "Waits for the gate like `testGateWait`; answers the thread it was called on and the one its wait resumed on."
      fn =
        (function
        | _, _, _, [| DInt64 n |] ->
          let before = System.Threading.Thread.CurrentThread.ManagedThreadId
          task {
            do! Gates.wait n
            let after = System.Threading.Thread.CurrentThread.ManagedThreadId
            return DTuple(DInt64(int64 before), DInt64(int64 after), [])
          }
          |> Pending.ofTask
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "testGateBlock" 0
      typeParams = []
      parameters = [ Param.make "entered" TInt64 ""; Param.make "gate" TInt64 "" ]
      returnType = TUnit
      description =
        "Releases `entered`, then blocks its thread until the test releases `gate`: one instruction, so nothing can stop the process inside it."
      fn =
        (function
        | _, _, _, [| DInt64 entered; DInt64 n |] ->
          Gates.release entered
          (Gates.wait n).Wait()
          DUnit
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    /// A store read that first blocks its thread until the test releases `gate` (0: no gate),
    /// then records what it read in `Trace`: a test commits while a spread chunk sits between
    /// starting and reading.
    { name = fn "testBlockedConfigGet" 0
      typeParams = []
      parameters = [ Param.make "gate" TInt64 ""; Param.make "key" TString "" ]
      returnType = TypeReference.option TString
      description =
        "Blocks until the test releases the gate, then reads a config key."
      fn =
        (function
        | exeState, _, _, [| DInt64 n; DString key |] ->
          if n <> 0L then (Gates.wait n).Wait()
          let value = LibDB.Config.get exeState.store key
          Trace.record (Option.defaultValue "-" value)
          Dval.option KTString (Option.map DString value)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ LibExecution.Effects.Effect.PackageRead ]
      deprecated = NotDeprecated }

    /// A read that has to wait: `PackageRead` is an ambient read effect, and the gate is what it
    /// waits on. The interpreter hands it back as a promise, and the test decides when it lands.
    { name = fn "testRead" 0
      typeParams = []
      parameters = [ Param.make "gate" TInt64 "" ]
      returnType = TInt64
      description =
        "A read in flight until the test releases its gate; answers the gate number."
      fn =
        (function
        | _, _, _, [| DInt64 n |] -> Gates.wait n |> Pending.map (fun () -> DInt64 n)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ LibExecution.Effects.Effect.PackageRead ]
      deprecated = NotDeprecated }

    /// A read in flight that lands where the test lands it (`RawReads.finish`), on the test's own
    /// thread: answers what the test gives it.
    { name = fn "testRawRead" 0
      typeParams = []
      parameters = [ Param.make "read" TInt64 "" ]
      returnType = TInt64
      description = "A read in flight until the test lands it on its own thread."
      fn =
        (function
        | _, vm, _, [| DInt64 n |] ->
          let site = vm.currentFrame.executionPoint
          let name = FQFnName.Builtin(FQFnName.builtin "testRawRead" 0)
          (DPromise(Promise(RawReads.task n, name, site)))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    /// `testRead`, landing as any value: a tuple to destructure, a record field of the wrong
    /// type. Answers <param value> once the test releases the gate.
    { name = fn "testReadOf" 0
      typeParams = []
      parameters =
        [ Param.make "gate" TInt64 ""; Param.make "value" (TVariable "a") "" ]
      returnType = TVariable "a"
      description =
        "A read in flight until the test releases its gate; answers the value."
      fn =
        (function
        | _, _, _, [| DInt64 n; value |] ->
          Gates.wait n |> Pending.map (fun () -> value)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ LibExecution.Effects.Effect.PackageRead ]
      deprecated = NotDeprecated }

    /// A stream from the host that waits on every pull (the shape of a network stream): the
    /// element comes on a later thread, after a real await, so a transform over it is the
    /// "request after the builtin's first wait" case (`Interpreter.landBuiltin`).
    { name = fn "testSlowStream" 0
      typeParams = []
      parameters = [ Param.make "items" (TList TInt64) "" ]
      returnType = TStream TInt64
      description = "The items as a stream, each pull waiting on the host first."
      fn =
        (function
        | _, _, _, [| DList(_, Items(items)) |] ->
          let remaining = ref items
          let next () : ValueTask<Option<Dval>> =
            let pulled : Task<Option<Dval>> =
              task {
                do! Task.Delay 1
                match remaining.Value with
                | [] -> return None
                | first :: rest ->
                  remaining.Value <- rest
                  return Some first
              }
            ValueTask<Option<Dval>>(pulled)
          LibExecution.Stream.newFromIO (VT.known KTInt64) next None
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    /// An IO source that records its pulls and its disposal in `StreamLog`, so a test can
    /// see what a transform over it pulled and whether it closed it.
    { name = fn "testTrackedStream" 0
      typeParams = []
      parameters =
        [ Param.make "label" TString ""; Param.make "items" (TList TInt64) "" ]
      returnType = TStream TInt64
      description = "The items as a stream that logs each pull and its disposal."
      fn =
        (function
        | _, _, _, [| DString label; DList(_, Items(items)) |] ->
          let remaining = ref items
          let next () : ValueTask<Option<Dval>> =
            StreamLog.record label "pull"
            match remaining.Value with
            | [] -> ValueTask<_>(None)
            | first :: rest ->
              remaining.Value <- rest
              ValueTask<_>(Some first)
          let dispose () = StreamLog.record label "dispose"
          LibExecution.Stream.newFromIO (VT.known KTInt64) next (Some dispose)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "testFailingRead" 0
      typeParams = []
      parameters = [ Param.make "gate" TInt64 "" ]
      returnType = TInt64
      description = "A read that fails once the test releases its gate."
      fn =
        (function
        | _, _, _, [| DInt64 n |] ->
          Gates.wait n
          |> Pending.map (fun () ->
            RuntimeError.UncaughtException($"read {n} failed", []) |> raiseRTE)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects =
        set
          [ LibExecution.Effects.Effect.PackageRead
            LibExecution.Effects.Effect.Raise ]
      deprecated = NotDeprecated }

    { name = fn "testTrace" 0
      typeParams = []
      parameters = [ Param.make "entry" TString "" ]
      returnType = TUnit
      description = "Records an entry the test reads back with `LibTest.Trace.take`."
      fn =
        (function
        | _, _, _, [| DString s |] ->
          Trace.record s
          DUnit
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "testIncrementSideEffectCounter" 0
      typeParams = []
      parameters = [ Param.make "passThru" (TVariable "a") "which will be returned" ]
      returnType = TVariable "a"
      description =
        "Increases the side effect counter by one, to test real-world side-effects. Returns its argument."
      fn =
        (function
        | state, _, _, [| arg |] ->
          state.test.sideEffectCount <- state.test.sideEffectCount + 1
          (arg)
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated } ]

let builtins () = LibExecution.Builtin.make [] (fns ())
