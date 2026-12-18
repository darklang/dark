/// The scheduler: processes over the VM, the budget, the event queue and its sources.
module Tests.Scheduler

open System.Threading
open System.Threading.Tasks

open Expecto
open Prelude
open Fumble
open LibDB.Sqlite
open TestUtils.TestUtils

open TestUtils.PTShortcuts

module RT = LibExecution.RuntimeTypes
module PT = LibExecution.ProgramTypes
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module HostRegistry = LibExecution.HostRegistry
module RTE = RT.RuntimeError
module Scheduler = LibExecution.Scheduler
module HE = LibExecution.HostEvents
module Gates = TestUtils.LibTest.Gates
module Trace = TestUtils.LibTest.Trace

/// Compile a Dark expression to the instructions a process runs.
let private instrsFor (code : string) : Task<RT.Instructions> =
  task {
    let ptExpr = parsePTExpr code
    return PT2RT.Expr.toRT Map.empty 0 None ptExpr
  }

/// A scheduler with its loop on its own thread, running until `until` is done.
///
/// A dedicated thread, not the pool: the loop blocks on its queue while nothing is runnable,
/// and a test that fails before releasing what it waits for would otherwise hold a pool
/// thread for the rest of the run.
let private runOnThread
  (s : Scheduler.Scheduler)
  (until : Scheduler.Process)
  : Task<RT.ExecutionResult> =
  let done' =
    TaskCompletionSource<RT.ExecutionResult>(
      TaskCreationOptions.RunContinuationsAsynchronously
    )
  let thread =
    Thread(
      (fun () ->
        try
          done'.SetResult(s.RunUntil until)
        with ex ->
          done'.SetException ex),
      IsBackground = true
    )
  thread.Start()
  done'.Task

/// Spawn `code` as a process of `s`.
let private spawn
  (s : Scheduler.Scheduler)
  (state : RT.ExecutionState)
  (code : string)
  : Task<Scheduler.Process> =
  task {
    let! instrs = instrsFor code
    return s.Spawn(state, (None, instrs), Scheduler.EntryExpr, None)
  }

let private expectOk (result : RT.ExecutionResult) (what : string) : RT.Dval =
  match result with
  | Ok dv -> dv
  | Error(rte, _) -> failtest $"{what} failed: {rte}"

/// Where a virtual clock starts in these tests: 2026-01-01T00:00Z.
let private virtualStart = NodaTime.Instant.FromUtc(2026, 1, 1, 0, 0)

/// `state` on a fresh virtual clock: sleeps and timers take no real time.
let private onVirtualClock (state : RT.ExecutionState) : RT.ExecutionState =
  { state with clock = LibExecution.HostClock.startingAt virtualStart }

/// How long to wait for something before failing the test. Waits end as soon as it happens,
/// so passing tests never wait this long; it is generous so a busy machine doesn't fail them.
let private giveUpAfter = System.TimeSpan.FromSeconds 30.

/// Poll until `cond`, or give up after `giveUpAfter`.
let private waitFor (what : string) (cond : unit -> bool) : unit =
  let deadline = System.DateTime.UtcNow + giveUpAfter
  while not (cond ()) && System.DateTime.UtcNow < deadline do
    Thread.Sleep 5
  if not (cond ()) then failtest $"gave up waiting for {what}"

/// Poll the trace until it has said exactly `expected`, in that order, or give up. `Trace.take`
/// empties the trace, so entries that arrive between polls are gathered rather than compared
/// one poll at a time.
let private waitForTrace (what : string) (expected : List<string>) : unit =
  let mutable seen = []
  let deadline = System.DateTime.UtcNow + giveUpAfter
  while seen <> expected && System.DateTime.UtcNow < deadline do
    seen <- seen @ Trace.take ()
    if seen <> expected then Thread.Sleep 5
  Expect.equal seen expected what




let private capturedEval =
  testTask "a scheduled evaluation prints into its caller's capture" {
    let capture = NonBlockingConsole.Capture(NonBlockingConsole.Late(), false)
    let state =
      { executionStateFor pmPT false with output = NonBlockingConsole.kept capture }
    let s = Scheduler.Scheduler(10L)
    let! instrs = instrsFor """Stdlib.printLine("pane output")"""
    let p = s.Spawn(state, (None, instrs), Scheduler.EntryExpr, None)
    // A running loop does not inherit the flow that queued this evaluation.
    let running =
      use _suppress = ExecutionContext.SuppressFlow()
      runOnThread s p
    let! result = running
    expectOk result "printed" |> ignore<RT.Dval>
    let (all, _, _) = capture.Close()
    Expect.equal all "pane output\n" "output"
  }


let private resumedPrintsKeepTheirCapture =
  testTask "processes that sleep and resume each print into their own capture" {
    let state = onVirtualClock (executionStateFor pmPT false)
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let program (name : string) (naps : int) =
      [ 1..naps ]
      |> List.map (fun i ->
        $"let _ = Stdlib.printLine(\"{name} {i}\")\nlet _ = Stdlib.Cli.Posix.sleep(10.0)\n")
      |> String.concat ""
      |> fun body -> body + $"Stdlib.printLine(\"{name} done\")"
    let a = NonBlockingConsole.Capture(NonBlockingConsole.Late(), false)
    let b = NonBlockingConsole.Capture(NonBlockingConsole.Late(), false)
    let! pa =
      spawn s { state with output = NonBlockingConsole.kept a } (program "a" 2)
    let! pb =
      spawn s { state with output = NonBlockingConsole.kept b } (program "b" 3)
    let running =
      use _suppress = ExecutionContext.SuppressFlow()
      runOnThread s pb
    let! resultB = running
    expectOk resultB "b" |> ignore<RT.Dval>
    let! resultA = s.Await pa
    expectOk resultA "a" |> ignore<RT.Dval>
    let (printedA, _, _) = a.Close()
    let (printedB, _, _) = b.Close()
    Expect.equal printedA "a 1\na 2\na done\n" "a's capture"
    Expect.equal printedB "b 1\nb 2\nb 3\nb done\n" "b's capture"
  }


let private interleaving =
  testTask "two processes that each await interleave in the order the awaits finish" {
    Gates.reset ()
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (a : Scheduler.Process) =
      spawn
        s
        state
        """let _ = Builtin.testTrace("a1")
let _ = Builtin.testGateWait(1)
Builtin.testTrace("a2")
"""
    let! (b : Scheduler.Process) =
      spawn
        s
        state
        """let _ = Builtin.testTrace("b1")
let _ = Builtin.testGateWait(2)
Builtin.testTrace("b2")
"""
    // The loop stops when `a` finishes; `a` is released last, so `b` is done by then too.
    let running = runOnThread s a
    // Both are parked before either gate opens: the trace has both first halves.
    waitFor "both parked" (fun () ->
      match a.status, b.status with
      | Scheduler.Parked _, Scheduler.Parked _ -> true
      | _ -> false)
    Expect.equal
      (Trace.take ())
      [ "a1"; "b1" ]
      $"both parked after their first half (a: {a.status}, b: {b.status})"
    // One gate at a time: two releases back to back post their `Completed`s in whichever order
    // the pool runs them, and the loop stops when `a` finishes. The order that is fixed is the
    // order the queue sees, so the test feeds it one event at a time.
    Gates.release 2L
    let! bResult = s.Await b
    expectOk bResult "process b" |> ignore<RT.Dval>
    Gates.release 1L
    let! result = running
    expectOk result "process a" |> ignore<RT.Dval>
    Expect.equal
      (Trace.take ())
      [ "b2"; "a2" ]
      "resumed in the order the gates opened"
  }


let private budgetYields =
  testTask "a tight loop parks on its budget and another process runs between slices" {
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    // A Dark-level loop (a self-recursive nested fn runs in this VM's frames), long enough to
    // cost many slices, then a trace at the end.
    let! (loop : Scheduler.Process) =
      spawn
        s
        state
        """(let spin(n: Int64, acc: Int64): Int64 =
              if n == 0 then acc else spin(n - 1, acc + n)
            let total = spin(20000, 0)
            let _ = Builtin.testTrace("loop-done")
            total)"""
    let! (other : Scheduler.Process) =
      spawn
        s
        state
        """Builtin.testTrace("other")
"""
    let! result = runOnThread s loop
    let total = expectOk result "the loop"
    Expect.equal total (RT.DInt64 200010000L) "the loop's answer"
    Expect.isGreaterThan loop.slices 1L "the loop was preempted at least once"
    let! _ = s.Await other
    Expect.equal
      (Trace.take ())
      [ "other"; "loop-done" ]
      "the other process ran before the loop, spawned first, finished"
  }


/// What the terminal sends for the x key.
let private aKey : byte[] = "x"B

/// `Stdlib.Cli.Stdin.KeyRead` for the x key: what Dark decodes `aKey` to.
let private expectX (keyRead : RT.Dval) (what : string) : unit =
  match keyRead with
  | RT.DRecord(_, _, _, fields) ->
    Expect.equal
      (RT.RecordFields.tryFind "keyChar" fields)
      (Some(RT.DString "x"))
      what
  | other -> failtest $"{what}: not a KeyRead: {other}"


let private unkeptResultIsNotKept =
  testTask "a process spawned with keepResult = false leaves no result behind" {
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! kept = instrsFor "1"
    let! unkept = instrsFor "2"
    let kept = s.Spawn(state, (None, kept), Scheduler.EntryExpr, None)
    let unkept =
      s.Spawn(state, (None, unkept), Scheduler.EntryExpr, None, keepResult = false)
    let! _ = runOnThread s kept
    let! unkeptResult = runOnThread s unkept
    expectOk unkeptResult "the unkept process" |> ignore<RT.Dval>
    Expect.isSome (s.TakeResult kept.id) "a result for a handle is kept"
    Expect.isNone (s.TakeResult unkept.id) "the unkept one is not"
  }

let private hostAwaitTimerOrKey =
  testTask
    "hostAwait [Key; Timer 10] answers Timer with no key, Key when one was pushed first" {
    // stdin is not a terminal here, so only pushed keys arrive
    let state = onVirtualClock (executionStateFor pmPT false)
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let program =
      "(Stdlib.Host.await(Stdlib.Host.begin(), [ Stdlib.Host.EventSpec.Key, Stdlib.Host.EventSpec.Timer(10) ])).event"
    let! (timedOut : Scheduler.Process) = spawn s state program
    let! result = runOnThread s timedOut
    match expectOk result "the timer await" with
    | RT.DEnum(_, _, _, "Timer", []) -> ()
    | other -> failtest $"expected Timer, got {other}"

    // The key is pushed before the process runs, so it is waiting when the subscription
    // is made and wins over the timer.
    let! (keyed : Scheduler.Process) = spawn s state program
    s.PushEvent(HE.HostEvent.Key aKey)
    let! result = runOnThread s keyed
    match expectOk result "the key await" with
    | RT.DEnum(_, _, _, "Key", [ k ]) -> expectX k "the pushed key"
    | other -> failtest $"expected Key, got {other}"
  }


let private syscallPollDoesNotBlock =
  testTask "syscallPoll in one process does not stop a sleep in another" {
    Trace.take () |> ignore<List<string>>
    // the real clock: a virtual one waits for the read in flight before it moves
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (reader : Scheduler.Process) =
      spawn
        s
        state
        """let (_, ports) = Builtin.unwrap(Builtin.runtimeChildStart("/bin/sh", [ "-c", "sleep 2; echo x" ], false))
match ports with
| [ _, stdout, _ ] ->
  let _ = Builtin.unwrap(Builtin.syscallPoll([ (stdout, 1) ], 10000))
  let read = Builtin.unwrap(Builtin.syscallRead(stdout, 16))
  let _ = Builtin.testTrace("read")
  Stdlib.Utf8.decodeWithReplacement(read)
| _ -> "no pipes"
"""
    let! (sleeper : Scheduler.Process) =
      spawn
        s
        state
        """let _ = Stdlib.Cli.Posix.sleep(20.0)
Builtin.testTrace("slept")
"""
    let running = runOnThread s reader
    let! sleptResult = s.Await sleeper
    expectOk sleptResult "the sleeper" |> ignore<RT.Dval>
    Expect.equal
      (Trace.take ())
      [ "slept" ]
      "the sleeper finished while syscallPoll waited"
    Expect.isFalse running.IsCompleted "the reader is still waiting for its child"
    let! result = running
    Expect.equal
      (expectOk result "the reader")
      (RT.DString "x\n")
      "what the child wrote"
    Expect.equal (Trace.take ()) [ "read" ] "the reader ran on after its read"
  }


/// A fake stdin for the stdin tests: each read waits on a gate, then answers a line or that many
/// `x`s, and counts itself, so a test can say how many reads the runtime actually made.
let private fakeStdin (gate : int64) (reads : int ref) =
  fun (request : HE.StdinRequest) ->
    Gates.wait gate |> fun t -> t.Wait()
    Interlocked.Increment(&reads.contents) |> ignore<int>
    match request with
    | HE.StdinRequest.Line -> Ok(Some $"line {reads.Value}")
    | HE.StdinRequest.Bytes n -> Ok(Some(System.String('x', n)))


let private readLineDoesNotBlock =
  testTask
    "a wait for a line of stdin parks its process, and a sleep in another finishes meanwhile" {
    Gates.reset ()
    Trace.take () |> ignore<List<string>>
    let state = onVirtualClock (executionStateFor pmPT false)
    let reads = ref 0
    HE.sources.readStdin <- Some(fakeStdin 50L reads)
    try
      let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
      let! (reader : Scheduler.Process) =
        spawn
          s
          state
          """let l = (Stdlib.Host.await(Stdlib.Host.begin(), [ Stdlib.Host.EventSpec.StdinLine ])).event
let _ = Builtin.testTrace("line")
l"""
      let! (sleeper : Scheduler.Process) =
        spawn
          s
          state
          """let _ = Stdlib.Cli.Posix.sleep(20.0)
Builtin.testTrace("slept")
"""
      let running = runOnThread s reader
      let! sleptResult = s.Await sleeper
      expectOk sleptResult "the sleeper" |> ignore<RT.Dval>
      Expect.equal
        (Trace.take ())
        [ "slept" ]
        "the sleeper finished while the line was awaited"
      match reader.status with
      | Scheduler.Parked(Scheduler.OnEvent [ HE.EventSpec.StdinLine ]) -> ()
      | other -> failtest $"the reader should be parked on a line, was {other}"
      Gates.release 50L
      let! result = running
      match expectOk result "the reader" with
      | RT.DEnum(_, _, _, "Stdin", [ line ]) ->
        Expect.equal line (RT.DString "line 1") "the line"
      | other -> failtest $"expected Stdin, got {other}"
    finally
      HE.sources.readStdin <- None
  }



let private accessIsPerProcess =
  testTask
    "a process runs under its state's access and a denial fails that process only" {
    let state = onVirtualClock (executionStateFor pmPT false)
    let denied =
      LibExecution.Execution.restrictRun
        LibExecution.Permissions.Policy.denyAll
        state
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let program =
      "(Stdlib.Host.await(Stdlib.Host.begin(), [ Stdlib.Host.EventSpec.Timer(1) ])).event"
    let! (confined : Scheduler.Process) = spawn s denied program
    let! (free : Scheduler.Process) = spawn s state program
    let! freeResult = runOnThread s free
    match expectOk freeResult "the free process" with
    | RT.DEnum(_, _, _, "Timer", []) -> ()
    | other -> failtest $"expected Timer, got {other}"
    let! confinedResult = s.Await confined
    match confinedResult with
    | Error(RTE.PermissionDenied _, _) -> ()
    | other -> failtest $"expected a permission denial, got {other}"
  }


let private killWakesAParkedProcess =
  testTask "kill finishes a process parked on a builtin without waiting for it" {
    Gates.reset ()
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    // Parks on a gate nobody will ever open.
    let! (stuck : Scheduler.Process) = spawn s state "Builtin.testGateWait(50)"
    let! (killer : Scheduler.Process) =
      spawn
        s
        state
        $"match Stdlib.Uuid.parse(\"{stuck.id}\") with | Ok(id) -> Stdlib.Exec.kill(Stdlib.Exec.Handle {{ id = id }}) | Error(_) -> false"
    // The loop runs until the stuck one is finished, which the kill is what makes happen.
    let running = runOnThread s stuck
    let! killed = s.Await killer
    Expect.equal
      (expectOk killed "the killer")
      (RT.DBool true)
      "kill found the process"
    let! result = running
    match result with
    | Error(RTE.UncaughtException("killed from ps", _), _) -> ()
    | other -> failtest $"expected the stuck process to be killed, got {other}"
  }


/// Live's H2 as a scheduler rule: a running process keeps the hashes it resolved, an entry
/// resolved after the edit gets the new ones. The rebase relies on it. The "edit" is a
/// package manager whose location points at a different hash; the two fns are both known to
/// both managers, as two versions of one item are in the store.
let private editDoesNotReachAParkedProcess =
  testTask
    "a parked process finishes on the old hash; a fresh one on the same entry gets the new" {
    Gates.reset ()
    let location : PT.ItemLocation =
      { owner = "Tests"; modules = [ "Scheduler" ]; name = "entry" }
    let fnOf (hash : string) (body : PT.Expr) : PT.PackageFn.PackageFn =
      { hash = PT.Hash hash
        typeParams = []
        parameters =
          NEList.singleton { name = "unit"; typ = PT.TUnit; description = "" }
        returnType = PT.TString
        body = body
        description = ""
        bounds = [] }
    // The old version waits on a gate before answering; the new one answers at once.
    let oldFn =
      fnOf
        "0000000000000000000000000000000000000000000000000000000000000001"
        (eLet
          (lpUnit ())
          (eApply (eBuiltinFn "testGateWait" 0) [] [ eInt64 70L ])
          (eStr [ PT.StringText "old" ]))
    let newFn =
      fnOf
        "0000000000000000000000000000000000000000000000000000000000000002"
        (eStr [ PT.StringText "new" ])
    let pmWith (current : PT.PackageFn.PackageFn) : PT.PackageManager =
      // Both versions are gettable by hash; only the name moves.
      TestValues.pm
      |> PT.PackageManager.withExtras
        []
        []
        [ oldFn, { location with name = "entry-old" }
          newFn, { location with name = "entry-new" }
          current, location ]
        []
        []
    let callEntry (pm : PT.PackageManager) : Task<RT.Instructions> =
      task {
        let hash = pm.findFn location
        match hash with
        | None -> return failtest "the entry did not resolve"
        | Some(PT.Hash hash) ->
          let expr = eApply (ePackageFn hash) [] [ eUnit () ]
          return PT2RT.Expr.toRT Map.empty 0 None expr
      }

    let before = executionStateFor (pmWith oldFn) false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! oldInstrs = callEntry (pmWith oldFn)
    let parked = s.Spawn(before, (None, oldInstrs), Scheduler.EntryExpr, None)
    let running = runOnThread s parked

    // The edit lands while `parked` waits: the name now points at the new version.
    let after = executionStateFor (pmWith newFn) false
    let! newInstrs = callEntry (pmWith newFn)
    let fresh = s.Spawn(after, (None, newInstrs), Scheduler.EntryExpr, None)
    let! freshResult = s.Await fresh
    Expect.equal
      (expectOk freshResult "the fresh process")
      (RT.DString "new")
      "new code"
    // What this test does and does not prove, because the halves are not equal.
    //
    // It PROVES that the edit does not break a process that is parked across it: the status
    // check below, and the completion after `Gates.release`, both fail if the name moving
    // leaves the parked process unable to finish.
    //
    // It does NOT prove that a parked process cannot pick up the new body. `callEntry`
    // resolves the name to a hash and bakes that hash into the instructions BEFORE the
    // process spawns, so "the parked one answers old" holds by construction and no change to
    // the reload path could make it fail. Testing the redirect case needs a process whose
    // callee is resolved by NAME at call time, which is a different test than this one.
    match parked.status with
    | Scheduler.Parked _ -> ()
    | other -> failtest $"the first process should still be parked, was {other}"

    Gates.release 70L
    let! parkedResult = running
    Expect.equal
      (expectOk parkedResult "the parked process")
      (RT.DString "old")
      "old code"
  }


// -- Cores --

/// A root scheduler with `n` workers, for the tests below.
let private withWorkers
  (n : int)
  (body : Scheduler.Scheduler -> Task<unit>)
  : Task<unit> =
  task {
    let root = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let workers = root.WorkersFor { RT.ExecSettings.defaults () with workers = n }
    try
      do! body root
    finally
      workers.Stop()
  }

/// A Dark loop that costs about as much as it says: `spin n` runs `n` iterations in this VM's
/// frames (a nested self-recursive fn, so it budget-yields rather than re-entering).
let private spinProgram (n : int64) : string =
  $"""(let spin(n: Int64, acc: Int64): Int64 =
        if n == 0 then acc else spin(n - 1, acc + n)
      spin({n}, 0))"""

/// Spawn `count` copies of `code` with `spawn` and wait for all of them; the wall time.
let private timeAll
  (spawn : RT.Instructions -> Scheduler.Process)
  (await : Scheduler.Process -> Task<RT.ExecutionResult>)
  (instrs : RT.Instructions)
  (count : int)
  : Task<System.TimeSpan> =
  task {
    let watch = System.Diagnostics.Stopwatch.StartNew()
    let procs = List.init count (fun _ -> spawn instrs)
    for p in procs do
      let! result = await p
      expectOk result "a spinner" |> ignore<RT.Dval>
    return watch.Elapsed
  }


let private workersUseCores =
  testTask "four CPU-bound processes are spread across four workers" {
    let state = executionStateFor pmPT false
    // Long enough (about half a second each in Debug) that all four are still running when
    // the last is placed, so placement has four busy workers to choose between.
    let! instrs = instrsFor (spinProgram 40_000L)
    do!
      withWorkers 4 (fun root ->
        task {
          let! _ =
            timeAll
              (fun i -> root.SpawnOn(state, (None, i), Scheduler.EntryExpr, None))
              root.Await
              instrs
              4
          // The claim is that the work is spread, and that is asserted structurally: every
          // worker ran one of the four.
          //
          // This test used to assert a speedup too, spread under 0.9 of serial. It was
          // widened once from 0.8 and still failed in full-suite runs on a busy box (641 ms
          // spread against 645 ms serial), while passing alone, including at load average
          // 88 from outside CPU load. A wall-clock ratio measures the box as much as the
          // scheduler. Measured on an idle box it was 0.59 to 0.65 published (Debug 0.34),
          // not 1/4, because the interpreter allocates per value and the allocator gives four
          // threads about 1.6x (`docs/processes.md`).
          for w in root.Workers.Members do
            Expect.isGreaterThan
              (w.SnapshotHere()
               |> List.filter (fun p -> p.entry = Scheduler.EntryExpr)
               |> List.length)
              0
              "each worker ran a spinner"
        })
  }


/// `fix-types-cache-race` again, as processes: many of them on the workers, one state, all
/// resolving types, building records and enums, creating and applying lambdas at once. The
/// caches on `ExecutionState` are shared by reference, so this is the test that they can be.
let private sharedStateAcrossWorkers =
  testTask
    "sixteen processes on four workers share one state's caches without corruption" {
    let state = executionStateFor pmPT false
    let! instrs =
      instrsFor
        """(let step(i: Int64): Int64 =
              let r = Stdlib.Result.Result.Ok(i)
              let o = Stdlib.Option.Option.Some(i + 1)
              let xs = Stdlib.List.map([ 1, 2, 3 ], fun x -> x * i)
              let sum = Stdlib.List.fold(xs, 0, fun(acc, x) -> acc + x)
              match r, o with
              | Ok(a), Some(b) -> (a + b) + sum
              | _, _ -> 0
            let loop(n: Int64, acc: Int64): Int64 =
              if n == 0 then acc else loop(n - 1, acc + step(n))
            loop(2000, 0))"""
    do!
      withWorkers 4 (fun root ->
        task {
          let procs =
            List.init 16 (fun _ ->
              root.SpawnOn(state, (None, instrs), Scheduler.EntryExpr, None))
          for p in procs do
            let! result = root.Await p
            // step n = n + (n + 1) + 6n = 8n + 1, summed over 1..2000
            Expect.equal
              (expectOk result "a process")
              (RT.DInt64(8L * 2001000L + 2000L))
              "every process computed the same answer"
        })
  }


let private psSeesTheWholeGroup =
  testTask "ps and kill from the root see and reach a process on a worker" {
    Gates.reset ()
    let state = executionStateFor pmPT false
    let! instrs = instrsFor "Builtin.testGateWait(80)"
    do!
      withWorkers 2 (fun root ->
        task {
          let stuck = root.SpawnOn(state, (None, instrs), Scheduler.EntryExpr, None)
          waitFor "the worker's process parked" (fun () ->
            match stuck.status with
            | Scheduler.Parked _ -> true
            | _ -> false)
          let seen = root.Snapshot() |> List.tryFind (fun p -> p.id = stuck.id)
          Expect.isSome seen "the root's snapshot lists the worker's process"
          Expect.isTrue (root.Kill stuck.id) "kill found it through the group"
          let! result = root.Await stuck
          match result with
          | Error(RTE.UncaughtException("killed from ps", _), _) -> ()
          | other -> failtest $"expected cancelled, got {other}"
        })
  }


/// One trace, two processes on two threads: every row carries its process, and `seq` is one
/// order across both.
let private traceCarriesProcessAndSeq =
  testTask
    "a trace written by two processes on two workers keeps each one's calls apart" {
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    let! instrs =
      instrsFor
        // Impure on purpose: only impure calls are recorded, so a pure loop would write a
        // trace with no rows in it and prove nothing about which process wrote what.
        """(let record(n: Int64): Unit = Builtin.testTrace(Stdlib.display(n))
            let loop(n: Int64): Unit =
              if n == 0 then () else (record(n)
                                      loop(n - 1))
            loop(20))"""
    LibDB.Config.set store "trace.record" "on"
    try
      let traceId = LibExecution.AnalysisTypes.TraceID.create ()
      let tracer =
        LibDB.Tracing.createCliTracer
          store
          RT.Tracing.defaultCaps
          traceId
          "scheduler test"
          "expression"
          RT.DUnit
      let traced : RT.ExecutionState =
        { state with RT.ExecutionState.tracing = tracer.executionTracing }
      do!
        withWorkers 2 (fun root ->
          task {
            let a = root.SpawnOn(traced, (None, instrs), Scheduler.EntryExpr, None)
            let b = root.SpawnOn(traced, (None, instrs), Scheduler.EntryExpr, None)
            let! ra = root.Await a
            let! rb = root.Await b
            expectOk ra "a" |> ignore<RT.Dval>
            expectOk rb "b" |> ignore<RT.Dval>
            tracer.storeTraceResults traced
            let rows =
              Sql.query
                store
                "SELECT process_id, seq, ord FROM trace_fn_calls
                 WHERE trace_id = @t ORDER BY seq"
              |> Sql.parameters [ "t", Sql.string (string traceId) ]
              |> Sql.executeRows (fun read ->
                read.string "process_id", read.int64 "seq", read.int64 "ord")
            Expect.isGreaterThan (List.length rows) 10 "the trace has rows"
            let pids = rows |> List.map (fun (pid, _, _) -> pid) |> List.distinct
            Expect.equal
              (List.sort pids)
              (List.sort [ string a.id; string b.id ])
              "every row belongs to one of the two processes"
            Expect.equal
              (rows |> List.map (fun (_, seq, _) -> seq))
              (List.init (List.length rows) int64)
              "seq is 0..n-1 across both"
            // `seq` interleaves the two processes; `ord` is each process's own log, so within
            // one process it must count 0, 1, 2... with no gaps and no sharing.
            for pid in pids do
              let ords =
                rows
                |> List.filter (fun (p, _, _) -> p = pid)
                |> List.map (fun (_, _, ord) -> ord)
              Expect.equal
                ords
                (List.init (List.length ords) int64)
                "each process's ordinals count from zero, on their own"
          })
    finally
      Trace.take () |> ignore<List<string>>
      LibDB.Config.set store "trace.record" "off"
  }


// -- Reads are concurrent --

let private readsRunAtOnce =
  testTask "three reads under List.map are all in flight before anything waits" {
    Gates.reset ()
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        state
        """let xs = Stdlib.List.map([ 1, 2, 3 ], fun n -> Builtin.testRead(n))
let _ = Builtin.testTrace("mapped")
let total = Stdlib.List.fold(xs, 0, fun(a, b) -> a + b)
let _ = Builtin.testTrace("forced")
total"""
    let running = runOnThread s p
    // The map returned and the next statement ran while all three reads were still waiting.
    waitFor "the map to return" (fun () -> List.length (Gates.waiting ()) = 3)
    waitFor "the process to park on the fold" (fun () ->
      match p.status with
      | Scheduler.Parked _ -> true
      | _ -> false)
    Expect.equal (Trace.take ()) [ "mapped" ] "the statement after the map ran"
    Expect.equal (Gates.waiting ()) [ 1L; 2L; 3L ] "every read is in flight"
    Gates.release 2L
    Gates.release 3L
    Gates.release 1L
    let! result = running
    Expect.equal (expectOk result "the program") (RT.DInt64 6L) "the sum"
    Expect.equal (Trace.take ()) [ "forced" ] "the fold ran once the reads landed"
  }


let private writesKeepOrder =
  testTask
    "a read in flight does not hold up the writes after it, which stay in order" {
    Gates.reset ()
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        state
        """let a = Builtin.testRead(11)
let _ = Builtin.testTrace("w1")
let b = Builtin.testRead(12)
let _ = Builtin.testTrace("w2")
(a + b)"""
    let running = runOnThread s p
    waitFor "both reads in flight" (fun () -> Gates.waiting () = [ 11L; 12L ])
    waitForTrace
      "both writes ran, in order, before either read landed"
      [ "w1"; "w2" ]
    Gates.release 12L
    Gates.release 11L
    let! result = running
    Expect.equal (expectOk result "the program") (RT.DInt64 23L) "the sum"
  }


let private failedReadRaisesAtAwait =
  testTask "a read that fails raises where it is forced, naming the read" {
    Gates.reset ()
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        state
        """let a = Builtin.testFailingRead(21)
let _ = Builtin.testTrace("after the call")
Stdlib.await(a)"""
    let running = runOnThread s p
    waitFor "the read in flight" (fun () -> Gates.waiting () = [ 21L ])
    waitForTrace "the call itself did not raise" [ "after the call" ]
    Gates.release 21L
    let! result = running
    match result with
    | Error(RTE.UncaughtException(msg, _), stack) ->
      Expect.stringContains msg "read 21 failed" "the read's own error"
      Expect.isTrue
        (stack
         |> List.exists (fun ep ->
           match ep with
           | RT.Function(RT.FQFnName.Builtin b) -> b.name = "testFailingRead"
           | _ -> false))
        $"the stack names the read below the force site: {stack}"
    | other -> failtest $"expected the read's failure, got {other}"
  }


/// `code` on a scheduler of its own; `during` runs once it is going, then the result.
let private runWith
  (code : string)
  (during : Scheduler.Process -> unit)
  : Task<RT.ExecutionResult> =
  task {
    Gates.reset ()
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) = spawn s state code
    let running = runOnThread s p
    try
      during p
    with e ->
      // Say what the program did, not only what the test waited for in vain.
      Gates.reset ()
      let finished = running.Wait(System.TimeSpan.FromSeconds 5.0)
      let outcome = if finished then $"{running.Result}" else "still running"
      failtest $"{e.Message}\nthe program: {outcome}\nstatus: {p.status}"
    return! running
  }

/// `runWith`: once `reads` are in flight and `trace` has been said, release the reads.
let private runReleasing
  (code : string)
  (reads : List<int64>)
  (trace : List<string>)
  =
  runWith code (fun _ ->
    waitFor $"reads {reads} in flight" (fun () ->
      Gates.waiting () = List.sort reads)
    if not (List.isEmpty trace) then waitForTrace "the program ran on" trace
    for r in reads do
      Gates.release r)

let private isParked (p : Scheduler.Process) =
  match p.status with
  | Scheduler.Parked _ -> true
  | _ -> false

/// The run failed with read `gate`'s own error, the read named below the stack.
let private expectReadFailure (gate : int64) (result : RT.ExecutionResult) =
  match result with
  | Error(RTE.UncaughtException(msg, _), stack) ->
    Expect.stringContains msg $"read {gate} failed" "the read's own error"
    Expect.isTrue
      (stack
       |> List.exists (fun ep ->
         match ep with
         | RT.Function(RT.FQFnName.Builtin b) -> b.name = "testFailingRead"
         | _ -> false))
      $"the stack names the read: {stack}"
  | other -> failtest $"expected read {gate}'s failure, got {other}"

let private expectValue (expected : RT.Dval) (result : RT.ExecutionResult) =
  Expect.equal (expectOk result "the program") expected "the result"


let private callsDoNotWait =
  testTask "a Dark function and a lambda handed a read in flight run before it lands" {
    let! result =
      runReleasing
        """let a = Builtin.testRead(41)
let b = Stdlib.Fun.identity(a)
let _ = Builtin.testTrace("after the package call")
let f(x: Int64): Int64 =
  (Builtin.testTrace("in the lambda")
   x + 1)
f(b)"""
        [ 41L ]
        [ "after the package call"; "in the lambda" ]
    expectValue (RT.DInt64 42L) result
  }

let private failedReadRaisesInsideTheCallee =
  testTask
    "a failed read handed to a function raises where it is used, after what ran first" {
    let! result =
      runReleasing
        """let a = Builtin.testFailingRead(43)
let f(x: Int64): Int64 =
  (Builtin.testTrace("in f")
   x + 1)
f(a)"""
        [ 43L ]
        [ "in f" ]
    expectReadFailure 43L result
  }

let private containersHoldReads =
  testTask
    "a list, tuple and closure hold reads; a pattern waits only for what it looks at" {
    let! result =
      runWith """let xs = [ Builtin.testRead(51), Builtin.testRead(52) ]
let t = (Builtin.testRead(53), 7)
let f = fun () -> Stdlib.List.fold(xs, 0, fun(a, b) -> a + b)
let (_, seven) = t
let first =
  match xs with
  | [h, ...] -> h
  | [] -> 0
let _ = Builtin.testTrace("matched")
let one = first + 0
let _ = Builtin.testTrace("head landed")
one + seven + (f())""" (fun _ ->
        waitFor "reads in flight" (fun () -> Gates.waiting () = [ 51L; 52L; 53L ])
        waitForTrace
          "building, destructuring and matching did not wait"
          [ "matched" ]
        Gates.release 51L
        waitForTrace "the head's read alone was enough" [ "head landed" ]
        Expect.equal (Gates.waiting ()) [ 52L; 53L ] "the others are in flight"
        Gates.release 52L
        Gates.release 53L)
    expectValue (RT.DInt64 161L) result
  }

let private mapHoldsOneReadPerElement =
  testTask "List.map over reads holds one per element; the head waits for its own" {
    let! result =
      runWith """let xs = Stdlib.List.map([ 61, 62, 63 ], fun n -> Builtin.testRead(n))
let first =
  match xs with
  | [h, ...] -> h + 0
  | [] -> 0
let _ = Builtin.testTrace("first")
first + Stdlib.List.fold(xs, 0, fun(a, b) -> a + b)""" (fun _ ->
        waitFor "reads in flight" (fun () -> Gates.waiting () = [ 61L; 62L; 63L ])
        Gates.release 61L
        waitForTrace "the first element did not wait for the rest" [ "first" ]
        Gates.release 63L
        Gates.release 62L)
    expectValue (RT.DInt64 247L) result
  }

let private foldPushKeepsReadsInFlight =
  testTask
    "a fold that pushes reads onto a list has every read in flight before any lands" {
    let! result =
      runReleasing
        """let xs =
  Stdlib.List.fold([ 71, 72, 73 ], [], fun(acc, n) -> Stdlib.List.prepend(acc, Builtin.testRead(n)))
let _ = Builtin.testTrace("folded")
Stdlib.List.fold(xs, 0, fun(a, b) -> a + b)"""
        [ 71L; 72L; 73L ]
        [ "folded" ]
    expectValue (RT.DInt64 216L) result
  }

let private lengthCountsReadsInFlight =
  testTask "List.length counts a list of reads while every one is in flight" {
    let! result =
      runReleasing
        """let xs = [ Builtin.testRead(161), Builtin.testRead(162), Builtin.testRead(163) ]
let _ = Builtin.testTrace(Stdlib.display(Stdlib.List.length(xs)))
Stdlib.List.fold(xs, 0, fun(a, b) -> a + b)"""
        [ 161L; 162L; 163L ]
        [ "3" ]
    expectValue (RT.DInt64 486L) result
  }

let private dictSetAndGetMoveARead =
  testTask "Dict.set and Dict.get move a read value; only its use waits for it" {
    let! result =
      runReleasing
        """let d = Stdlib.Dict.set(Dict { }, "a", Builtin.testRead(171))
let got = Stdlib.Dict.get(d, "a")
let _ = Builtin.testTrace("got")
match got with
| Some(v) -> v + 0
| None -> 0"""
        [ 171L ]
        [ "got" ]
    expectValue (RT.DInt64 171L) result
  }

let private zipShortestWaitsForTheHeadAlone =
  testTask "List.zipShortest pairs reads; matching the head waits for its read alone" {
    let! result =
      runWith """let ps =
  Stdlib.List.zipShortest(
    [ Builtin.testRead(181), Builtin.testRead(182) ],
    [ Builtin.testRead(183), Builtin.testRead(184) ])
let first =
  match ps with
  | [(a, _), ...] -> a + 0
  | [] -> 0
let _ = Builtin.testTrace("first")
first""" (fun _ ->
        waitFor "reads in flight" (fun () ->
          Gates.waiting () = [ 181L; 182L; 183L; 184L ])
        Gates.release 181L
        waitForTrace "the other reads were not needed" [ "first" ]
        Expect.equal (Gates.waiting ()) [ 182L; 183L; 184L ] "the rest in flight"
        Gates.release 182L
        Gates.release 183L
        Gates.release 184L)
    expectValue (RT.DInt64 181L) result
  }

let private dictSetWaitsForAReadKey =
  testTask "Dict.set waits for a key that is a read, since it hashes the key" {
    let! result =
      runWith """let _ = Builtin.testTrace("before")
let d = Stdlib.Dict.set(Dict { }, Builtin.testReadOf(191, "k"), 1)
let _ = Builtin.testTrace("set")
match Stdlib.Dict.get(d, "k") with
| Some(v) -> v
| None -> 0""" (fun p ->
        waitFor "the key's read" (fun () -> Gates.waiting () = [ 191L ])
        waitForTrace "the program ran up to the set" [ "before" ]
        waitFor "the process to park on the key" (fun () -> isParked p)
        Expect.equal (Trace.take ()) [] "the set did not run before its key"
        Gates.release 191L
        waitForTrace "the set ran once the key landed" [ "set" ])
    expectValue (RT.DInt64 1L) result
  }

let private destructuredParamParks =
  testTask
    "a lambda destructuring a read from a builtin's callback parks, it does not block" {
    // Each step answers a read, so the next step's `(a, b)` has to look at one in flight.
    let! result =
      runWith """let (a, b) =
  Stdlib.List.fold([ 10, 20 ], (1, 2), fun((a, b), n) -> Builtin.testReadOf(110 + n, (a + n, b)))
a + b""" (fun p ->
        waitFor "the first step's read" (fun () -> Gates.waiting () = [ 120L ])
        waitFor "the process to park on it" (fun () -> isParked p)
        Gates.release 120L
        waitFor "the second step's read" (fun () -> Gates.waiting () = [ 130L ])
        Gates.release 130L)
    expectValue (RT.DInt64 33L) result
  }

let private recordFieldThroughShell =
  testTask "a record field is read through the shell, waiting for that field alone" {
    let! result =
      runWith """let r =
  Stdlib.HttpClient.Response
    { statusCode = Builtin.testReadOf(95, 200)
      headers = Builtin.testReadOf(96, [])
      body = Stdlib.Bytes.empty
      url = "" }
let code = r.statusCode
let _ = Builtin.testTrace("peeked")
let c = code + 0
let _ = Builtin.testTrace("code landed")
(Stdlib.display(c)) + (Stdlib.display(Stdlib.List.length(r.headers)))""" (fun _ ->
        waitForTrace "the field access did not wait" [ "peeked" ]
        Gates.release 95L
        waitForTrace "the field's own read was enough" [ "code landed" ]
        Expect.equal (Gates.waiting ()) [ 96L ] "the other field is in flight"
        Gates.release 96L)
    expectValue (RT.DString "2000") result
  }

let private wrongTypeRaisesAtRebuild =
  testTask
    "a read of the wrong type for its field raises where the record is waited for" {
    let! result =
      runReleasing
        """let r =
  Stdlib.HttpClient.Response
    { statusCode = Builtin.testReadOf(97, "nope")
      headers = []
      body = Stdlib.Bytes.empty
      url = "" }
let _ = Builtin.testTrace("built")
Stdlib.await(r)"""
        [ 97L ]
        [ "built" ]
    match result with
    | Error(rte, _) ->
      Expect.stringContains (string rte) "statusCode" "the field is named"
    | Ok dv -> failtest $"expected a type error, got {dv}"
  }

let private moreHoldersOfReads =
  testTask "a dict value and a lambda's capture hold a read without waiting for it" {
    let! result =
      runReleasing
        """let d = Dict { "a": Builtin.testReadOf(98, 1) }
let add = fun(x, y) -> x + y
let r = Builtin.testRead(103)
let g = fun y -> add(r, y)
let _ = Builtin.testTrace("built")
let v =
  match Stdlib.Dict.get(d, "a") with
  | Some(v) -> v
  | None -> 0
v + g(1)"""
        [ 98L; 103L ]
        [ "built" ]
    expectValue (RT.DInt64 105L) result
  }

let private nestedContainersHoldReads =
  testTask
    "a list of tuples holding reads: the head's first part waits for its own read" {
    let! result =
      runWith """let xs = [ (Builtin.testReadOf(101, 1), 2), (3, Builtin.testReadOf(102, 4)) ]
let first =
  match xs with
  | [(a, _), ...] -> a + 0
  | [] -> 0
let _ = Builtin.testTrace("first")
first""" (fun _ ->
        waitFor "reads in flight" (fun () -> Gates.waiting () = [ 101L; 102L ])
        Gates.release 101L
        waitForTrace "the other tuple's read was not needed" [ "first" ]
        Gates.release 102L)
    expectValue (RT.DInt64 1L) result
  }

/// When `[x, ...rest]` matches a list that holds reads, `rest` must still be a promise.
/// If it were a plain list, `==` would not wait for the reads inside it, and the
/// comparison at the end would fail.
let private consWalksAListOfReads =
  testTask "walking a list of reads with [x, ...rest] keeps every tail's reads" {
    let! result =
      runReleasing
        """let xs = [ Builtin.testRead(401), Builtin.testRead(402), Builtin.testRead(403) ]
let tails(l: List<Int64>): List<List<Int64>> =
  match l with
  | [] -> []
  | [_, ...rest] -> Stdlib.List.prepend(tails(rest), rest)
let ts = tails(xs)
let _ = Builtin.testTrace("walked")
ts == [ [ 402, 403 ], [ 403 ], [] ]"""
        [ 401L; 402L; 403L ]
        [ "walked" ]
    expectValue (RT.DBool true) result
  }

let private operatorsWaitForReads =
  testTask "==, an operator, && and || wait for a read" {
    let! result =
      runReleasing
        """let a = Builtin.testRead(106)
let b = Builtin.testRead(107)
let t = Builtin.testReadOf(111, true)
let f = Builtin.testReadOf(112, false)
let _ = Builtin.testTrace("all in flight")
if a == 106 && (f || t) then b + 1 else 0"""
        [ 106L; 107L; 111L; 112L ]
        [ "all in flight" ]
    expectValue (RT.DInt64 108L) result
  }

let private failedReadNamedFromNestedContainer =
  testTask "a failed read in a tuple in a list is named where the list is needed" {
    let! result =
      runReleasing
        """let xs = [ (1, Builtin.testFailingRead(108)) ]
let _ = Builtin.testTrace("built")
Stdlib.List.length(xs)"""
        [ 108L ]
        [ "built" ]
    expectReadFailure 108L result
  }

let private unlookedReadInAContainerFailsTheRun =
  testTask "a failed read in a list nobody looks at still fails the run at its end" {
    let! result =
      runReleasing
        """let xs = [ Builtin.testFailingRead(109) ]
let _ = Builtin.testTrace("built")
1"""
        [ 109L ]
        [ "built" ]
    expectReadFailure 109L result
  }


let private landedListKnowsItsElementType =
  testTask "a list a read was pushed onto has the read's element type once it lands" {
    let! result =
      runReleasing
        """let xs = Stdlib.List.prepend([], Builtin.testRead(113))
let _ = Builtin.testTrace("pushed")
Stdlib.List.concat(Stdlib.await(xs), [ "not an Int64" ])"""
        [ 113L ]
        [ "pushed" ]
    match result with
    | Error _ -> ()
    | Ok dv -> failtest $"a List<Int64> took a String: {dv}"
  }


let private filterAndFindFirstHoldTheirReads =
  testTask "filter and findFirst over reads answer lists equal to the landed values" {
    let! result =
      runReleasing
        """let xs = [ Builtin.testRead(201), Builtin.testRead(202) ]
let kept = Stdlib.List.filter(xs, fun _ -> true)
let first = Stdlib.List.findFirst(xs, fun _ -> true)
let _ = Builtin.testTrace("filtered")
(kept == [ 201, 202 ]) && (first == Stdlib.Option.Option.Some(201))"""
        [ 201L; 202L ]
        [ "filtered" ]
    expectValue (RT.DBool true) result
  }

let private filterMapKeepsReadsInFlight =
  testTask "filterMap keeps a Some built around a read without waiting for the read" {
    let! result =
      runReleasing
        """let xs =
  Stdlib.List.filterMap([ 1, 2, 3 ], fun n ->
    if n == 2 then
      Stdlib.Option.Option.None
    else
      Stdlib.Option.Option.Some(Builtin.testRead(230 + n)))
let _ = Builtin.testTrace("filterMapped")
Stdlib.List.fold(xs, 0, fun(a, b) -> a + b)"""
        [ 231L; 233L ]
        [ "filterMapped" ]
    expectValue (RT.DInt64 464L) result
  }

let private sortByKeyedThroughShells =
  testTask "sortBy sorts on keys read through shells, the reads still in flight" {
    let! result =
      runReleasing
        """let xs = [ ("b", Builtin.testRead(241)), ("a", Builtin.testRead(242)) ]
let sorted = Stdlib.List.sortBy(xs, fun((name, _)) -> name)
let _ = Builtin.testTrace("sorted")
match sorted with
| [(_, v), ...] -> v
| [] -> 0"""
        [ 241L; 242L ]
        [ "sorted" ]
    expectValue (RT.DInt64 242L) result
  }

let private sortByWaitsForTiesAlone =
  testTask "sortBy waits for elements whose keys tie, and only for those" {
    // The tie-break compares the elements, so the two keyed 1 have to land; the one keyed 0
    // does not.
    let! result =
      runWith """let xs =
  [ (1, Builtin.testReadOf(251, 9))
    (1, Builtin.testReadOf(252, 3))
    (0, Builtin.testReadOf(253, 5)) ]
let sorted = Stdlib.List.sortBy(xs, fun((k, _)) -> k)
let _ = Builtin.testTrace("sorted")
sorted == [ (0, 5), (1, 3), (1, 9) ]""" (fun p ->
        waitFor "reads in flight" (fun () ->
          Gates.waiting () = [ 251L; 252L; 253L ])
        waitFor "the process to park on a tie" (fun () -> isParked p)
        Expect.equal (Trace.take ()) [] "the sort did not finish before its ties"
        Gates.release 251L
        Gates.release 252L
        waitForTrace "the sort finished once the ties landed" [ "sorted" ]
        Expect.equal (Gates.waiting ()) [ 253L ] "the untied read still in flight"
        Gates.release 253L)
    expectValue (RT.DBool true) result
  }

let private streamMapCarriesReads =
  testTask "Stream.map drained to a list keeps every read in flight" {
    let! result =
      runReleasing
        """let xs =
  Stdlib.Stream.fromList([ 1, 2 ])
  |> Stdlib.Stream.map(fun n -> Builtin.testRead(260 + n))
  |> Stdlib.Stream.toList
let _ = Builtin.testTrace("drained")
Stdlib.List.fold(xs, 0, fun(a, b) -> a + b)"""
        [ 261L; 262L ]
        [ "drained" ]
    expectValue (RT.DInt64 523L) result
  }

let private unwrapHandsBackTheReadInside =
  testTask "unwrap of a Some built around a read hands the read back in flight" {
    let! result =
      runReleasing
        """let v = Builtin.unwrap(Stdlib.Option.Option.Some(Builtin.testRead(271)))
let _ = Builtin.testTrace("unwrapped")
let w = Builtin.unwrap(Builtin.testReadOf(272, Stdlib.Option.Option.Some(1)))
v + w"""
        [ 271L; 272L ]
        [ "unwrapped" ]
    expectValue (RT.DInt64 272L) result
  }

let private unwrapErrorShowsTheLandedValue =
  testTask "unwrap of an Error around a read raises with the value it landed as" {
    let! result =
      runReleasing
        """Builtin.unwrap(Stdlib.Result.Result.Error(Builtin.testReadOf(281, "boom")))"""
        [ 281L ]
        []
    match result with
    | Error(RTE.Unwrap(RTE.Unwraps.GotError(RT.DString "boom")), _) -> ()
    | other -> failtest $"expected GotError \"boom\", got {other}"
  }

let private readsHostCallIsNotTheProcesssWait =
  testTask "a GET in flight is not what a process parked on something else waits on" {
    // A read's host call is handed back as a promise and the process runs on, so `ps` names
    // what the process is actually parked on, not the GET. The test config lets a guest reach
    // loopback by IP, and `*.localhost` is the name that resolves there.
    let listener =
      new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> System.Net.IPEndPoint).Port
    let received = TaskCompletionSource<unit>()
    let answer = TaskCompletionSource<unit>()
    let serving =
      task {
        use! client = listener.AcceptTcpClientAsync()
        let stream = client.GetStream()
        let buffer = Array.zeroCreate<byte> 4096
        let! _ = stream.ReadAsync(buffer, 0, buffer.Length)
        received.SetResult()
        do! answer.Task
        let response =
          "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok"B
        do! stream.WriteAsync(response, 0, response.Length)
      }
    try
      let! result =
        runWith $"""let r = Stdlib.HttpClient.get("http://test.dlio.localhost:{port}/", [])
let x = Builtin.testRead(311)
(x + 0, Stdlib.Result.isOk(r))""" (fun p ->
          waitFor "the GET to reach the server" (fun () ->
            received.Task.IsCompleted)
          waitFor "the process to park on the read" (fun () -> isParked p)
          match p.status with
          | Scheduler.Parked(Scheduler.OnHost op) ->
            failtest $"ps names the GET in flight as the wait: {op}"
          | _ -> ()
          Gates.release 311L
          answer.SetResult())
      expectValue (RT.DTuple(RT.DInt64 311L, RT.DBool true, [])) result
      do! serving
    finally
      answer.TrySetResult() |> ignore<bool>
      listener.Stop()
  }

let private writesParkOnTheirHostCall =
  testList
    "an HTTP call that is not a read parks the process on it"
    [ for (label, call) in
        [ "a POST", "Stdlib.HttpClient.post(u, [], Stdlib.Bytes.empty)"
          "a GET with a body",
          "Stdlib.HttpClient.request(\"GET\", u, [], Stdlib.Utf8.encode(\"b\"))" ] do
        testTask label {
          // The same server as above, which answers only when told. A read would hand the
          // call back in flight and run on; this has to wait at it, in program order.
          let listener =
            new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
          listener.Start()
          let port = (listener.LocalEndpoint :?> System.Net.IPEndPoint).Port
          let received = TaskCompletionSource<unit>()
          let answer = TaskCompletionSource<unit>()
          let serving =
            task {
              use! client = listener.AcceptTcpClientAsync()
              let stream = client.GetStream()
              let buffer = Array.zeroCreate<byte> 4096
              let! _ = stream.ReadAsync(buffer, 0, buffer.Length)
              received.SetResult()
              do! answer.Task
              let response =
                "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok"B
              do! stream.WriteAsync(response, 0, response.Length)
            }
          try
            let! result =
              runWith $"""let u = "http://test.dlio.localhost:{port}/"
let r = {call}
let _ = Builtin.testTrace("ran on")
Stdlib.Result.isOk(r)""" (fun p ->
                waitFor "the request to reach the server" (fun () ->
                  received.Task.IsCompleted)
                waitFor "the process to park" (fun () -> isParked p)
                match p.status with
                | Scheduler.Parked(Scheduler.OnHost _) -> ()
                | other -> failtest $"expected a wait on the host call, got {other}"
                Expect.equal (Trace.take ()) [] "nothing after the call ran"
                answer.SetResult())
            expectValue (RT.DBool true) result
            do! serving
          finally
            answer.TrySetResult() |> ignore<bool>
            listener.Stop()
        } ]

let private dictValueOfTheWrongTypeRaises =
  testTask
    "a read set into a dict raises where it is waited for if its type is wrong" {
    let! result =
      runReleasing
        """let d = Stdlib.Dict.set(Dict { "a": 1 }, "b", Builtin.testReadOf(211, "s"))
let _ = Builtin.testTrace("set")
Stdlib.Dict.size(Stdlib.await(d))"""
        [ 211L ]
        [ "set" ]
    match result with
    | Error _ -> ()
    | Ok dv -> failtest $"a Dict<Int64> took a String: {dv}"
  }


let private unlookedReadFailsTheRunAtItsEnd =
  testTask
    "a read nobody looks at is waited for at the end of the run, and its failure fails the run" {
    Gates.reset ()
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        state
        """let a = Builtin.testFailingRead(23)
let _ = Builtin.testTrace("after the call")
1"""
    let running = runOnThread s p
    waitFor "the read in flight" (fun () -> Gates.waiting () = [ 23L ])
    waitForTrace "the program ran past the read" [ "after the call" ]
    // The program is over but the read is not: the run waits for it.
    Expect.isFalse
      running.IsCompleted
      "the run has not ended while the read is in flight"
    Gates.release 23L
    let! result = running
    match result with
    | Error(RTE.UncaughtException(msg, _), stack) ->
      Expect.stringContains msg "read 23 failed" "the read's own error"
      Expect.isTrue
        (stack
         |> List.exists (fun ep ->
           match ep with
           | RT.Function(RT.FQFnName.Builtin b) -> b.name = "testFailingRead"
           | _ -> false))
        $"the stack names the read: {stack}"
    | other ->
      failtest $"expected the read's failure at the end of the run, got {other}"
  }


/// A run that fails does not wait for its reads, so what a trace view kept from it can still be
/// a read in flight. The view waits for those to finish before it shows anything: converting one
/// still in flight was "a read still in flight reached toDT".
let private viewWaitsForReadsAFailedRunLeft =
  testTask
    "what a view kept from a run that failed is shown once the reads it left have finished" {
    Gates.reset ()
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    let collected =
      System.Collections.Generic.Dictionary<struct (System.Guid * int64), RT.Dval>()
    let frames =
      System.Collections.Generic.Dictionary<System.Guid, LibDB.Tracing.ViewFrame>()
    let lastByExpr = System.Collections.Generic.Dictionary<int64, RT.Dval>()
    let view = LibDB.Tracing.createViewTracer [] collected frames lastByExpr [] true
    // The view tracer, collecting as it does, but performing these test reads rather than
    // looking them up in a recorded log, which this run does not have.
    let rec watching () : RT.Tracing.Tracing =
      { view.executionTracing with
          viewEffect = None
          forProcess = fun _ -> watching () }
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        { state with tracing = watching () }
        """let a = Builtin.testRead(81)
let c = Builtin.testFailingRead(83)
let b = Builtin.testFailingRead(82)
Stdlib.await(b)"""
    let running = runOnThread s p
    waitFor "the reads in flight" (fun () -> Gates.waiting () = [ 81L; 82L; 83L ])
    Gates.release 82L
    let! result = running
    match result with
    | Error(RTE.UncaughtException(msg, _), _) ->
      Expect.stringContains msg "read 82 failed" "the run failed at the await"
    | other -> failtest $"expected read 82's failure, got {other}"
    let kept () =
      seq {
        yield! lastByExpr.Values
        yield! collected.Values
        for f in frames.Values do
          yield! f.args
      }
      |> List.ofSeq
    Expect.isTrue
      (kept ()
       |> List.exists (fun dv ->
         match dv with
         | RT.DPromise p -> not p.Task.IsCompleted
         | _ -> false))
      "the view kept a read the failed run left in flight"
    let finishing = LibExecution.Pending.allFinished (kept ())
    Expect.isFalse finishing.IsCompleted "it waits for the reads still in flight"
    Gates.release 81L
    Gates.release 83L
    do! finishing
    let shown = kept () |> List.map LibExecution.Pending.finished
    let landed = shown |> List.choose ValueOption.toOption
    Expect.contains landed (RT.DInt64 81L) "the read that landed shows its value"
    Expect.isTrue
      (List.exists ValueOption.isNone shown)
      "a read that failed has no value to show"
    // What the view hands to Dark, now that nothing in it is in flight.
    for dv in landed do
      LibExecution.RuntimeTypesToDarkTypes.Dval.toDT dv |> ignore<RT.Dval>
  }


let private denialRaisesAtTheCall =
  testTask
    "a read the policy denies raises at the call, before anything is in flight" {
    Gates.reset ()
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    let denied =
      LibExecution.Execution.restrictRun
        LibExecution.Permissions.Policy.denyAll
        state
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        denied
        """let a = Builtin.testRead(31)
let _ = Builtin.testTrace("after the call")
a"""
    let! result = runOnThread s p
    match result with
    | Error(RTE.PermissionDenied _, _) -> ()
    | other -> failtest $"expected a denial, got {other}"
    Expect.equal (Trace.take ()) [] "nothing after the call ran"
    Expect.equal (Gates.waiting ()) [] "no read started"
  }


let private inflightBoundHolds =
  testTask "past the in-flight bound a read is awaited in program order" {
    Gates.reset ()
    let bound = int64 LibExecution.Interpreter.Promises.maxInflight
    let last = bound + 2L
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        state
        $"""let xs = Stdlib.List.map(Stdlib.List.range(1, {last}), fun n -> Builtin.testRead(n))
Stdlib.List.fold(xs, 0, fun(a, b) -> a + b)"""
    let running = runOnThread s p
    // `bound` in flight, and the one after awaited before the last is even called.
    let started = [ 1L .. bound + 1L ]
    waitFor "the bound and one more started" (fun () -> Gates.waiting () = started)
    Thread.Sleep 50
    Expect.equal (Gates.waiting ()) started "the last waits for the one before"
    Gates.release (bound + 1L)
    waitFor "the last read" (fun () -> List.contains last (Gates.waiting ()))
    for n in 1L .. last do
      Gates.release n
    let! result = running
    Expect.equal
      (expectOk result "the program")
      (RT.DInt64(last * (last + 1L) / 2L))
      "the sum"
  }


let private spawnAwaitSelect =
  testTask "spawn runs on a worker; await and select collect it" {
    Gates.reset ()
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    do!
      withWorkers 2 (fun root ->
        task {
          let! (p : Scheduler.Process) =
            spawn
              root
              state
              """let slow = Stdlib.Exec.spawn(fun () -> (let _ = Builtin.testGateWait(51) in "slow"))
let fast = Stdlib.Exec.spawn(fun () -> "fast")
let (_, first) = Stdlib.Exec.select([ slow, fast ])
let _ = Builtin.testTrace(first)
Stdlib.Exec.await(slow)"""
          let running = runOnThread root p
          waitForTrace "select answered with the one that finished" [ "fast" ]
          // The slow one is a process of its own, parked on the gate, on a worker.
          let slowProc =
            root.Snapshot()
            |> List.tryFind (fun q ->
              q.parent = Some p.id
              && (match q.status with
                  | Scheduler.Parked _ -> true
                  | _ -> false))
          Expect.isSome
            slowProc
            "the spawned process is parked in the group's table"
          Gates.release 51L
          let! result = running
          Expect.equal
            (expectOk result "the program")
            (RT.DString "slow")
            "await's answer"
        })
  }

/// A worker never places what it spawns on itself while another worker exists: a builtin may wait
/// for its child in place, and a worker blocked on a child of its own would never run it.
let private spawnGoesToAnotherWorker =
  testTask "a process spawned from a worker goes to another worker" {
    Gates.reset ()
    let state = executionStateFor pmPT false
    do!
      withWorkers 2 (fun root ->
        task {
          let! spawnerInstrs =
            instrsFor
              """let _ = Builtin.testGateWait(92)
let h = Stdlib.Exec.spawn(fun () -> Builtin.testGateWait(93))
Stdlib.Exec.await(h)"""
          let! holderInstrs = instrsFor "Builtin.testGateWait(91)"
          let spawner =
            root.SpawnOn(state, (None, spawnerInstrs), Scheduler.EntryExpr, None)
          waitFor "the spawner parked" (fun () -> Gates.waiting () = [ 92L ])
          let holder =
            root.SpawnOn(state, (None, holderInstrs), Scheduler.EntryExpr, None)
          waitFor "the holder parked" (fun () -> List.length (Gates.waiting ()) = 2)
          // Each worker holds one process, so the least loaded is a tie the spawner's own wins
          // unless it is passed over.
          Gates.release 92L
          waitFor "the child parked" (fun () ->
            List.contains 93L (Gates.waiting ()))
          let workerOf (pid : Scheduler.ProcessId) =
            root.Workers.Members
            |> List.findIndex (fun w ->
              w.SnapshotHere() |> List.exists (fun q -> q.id = pid))
          let child =
            root.Snapshot()
            |> List.tryFind (fun q -> q.parent = Some spawner.id)
            |> Option.get
          Expect.notEqual
            (workerOf child.id)
            (workerOf spawner.id)
            "the child is on the other worker"
          Gates.release 93L
          Gates.release 91L
          let! spawned = root.Await spawner
          let! held = root.Await holder
          expectOk spawned "the spawner" |> ignore<RT.Dval>
          expectOk held "the holder" |> ignore<RT.Dval>
        })
  }

/// Writes keep program order, in a map too: the second waits until the first is done. Only
/// `Exec.parallelMap` (or `Exec.spawn` then `await`) overlaps them.
let private writesOverlapOnlyWhenAsked =
  testTask "writes run one after another unless spawned" {
    Gates.reset ()
    let state = executionStateFor pmPT false
    do!
      withWorkers 2 (fun root ->
        task {
          let! (p : Scheduler.Process) =
            spawn
              root
              state
              "Stdlib.List.map([ 71, 72 ], fun g -> Builtin.testGateWait(g))"
          let running = runOnThread root p
          waitFor "the first write" (fun () -> Gates.waiting () = [ 71L ])
          waitFor "the map to park on it" (fun () -> isParked p)
          Expect.equal (Gates.waiting ()) [ 71L ] "the second has not started"
          Gates.release 71L
          waitFor "the second write" (fun () -> Gates.waiting () = [ 72L ])
          Gates.release 72L
          let! _ = running
          let! (q : Scheduler.Process) =
            spawn
              root
              state
              "Stdlib.Exec.parallelMap([ 73, 74 ], fun g -> Builtin.testGateWait(g))"
          let running = runOnThread root q
          waitFor "both writes at once" (fun () -> Gates.waiting () = [ 73L; 74L ])
          Gates.release 73L
          Gates.release 74L
          let! result = running
          expectOk result "parallelMap" |> ignore<RT.Dval>
        })
  }


/// A run a builtin drives to its end itself (`Darklang.LanguageTools.Live.apply` here; the package test runner's
/// `withStoreSnapshot` in the wild) carries on after a wait in the context it waited in, so on
/// the scheduler it started on. It used to carry on in whatever context the thread that ended
/// the wait had: here the test's thread, which has no scheduler, so `Exec.await` asked the
/// process-wide one about a process spawned in this one and found none.
let private drivenRunKeepsItsScheduler =
  testTask "a run a builtin drives keeps its scheduler across a wait" {
    let state = executionStateFor pmPT false
    do!
      withWorkers 2 (fun root ->
        task {
          let! (p : Scheduler.Process) =
            spawn
              root
              state
              """let h = Stdlib.Exec.spawn(fun () -> 41 + 1)
Darklang.LanguageTools.Live.apply((fun _ -> (let n = Builtin.testRawRead(61) + 0 in Stdlib.Exec.await(h) + n - 61)), ())"""
          let running = runOnThread root p
          waitFor "the driven run waits on its read" (fun () ->
            TestUtils.LibTest.RawReads.waiting 61L)
          TestUtils.LibTest.RawReads.finish 61L (RT.DInt64 61L)
          let! result = running
          match expectOk result "the process" with
          | RT.DEnum(_, _, _, "Ok", [ RT.DInt64 42L ]) -> ()
          | other -> failtest $"expected Ok(42), got %A{other}"
        })
  }

let private spawnTakesACapturedRead =
  testTask "a closure capturing a read in flight is spawned without waiting for it" {
    Gates.reset ()
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    do!
      withWorkers 2 (fun root ->
        task {
          let! (p : Scheduler.Process) =
            spawn
              root
              state
              """let a = Builtin.testRead(81)
let h = Stdlib.Exec.spawn(fun () -> a + 1)
let _ = Builtin.testTrace("spawned")
Stdlib.Exec.await(h)"""
          let running = runOnThread root p
          waitFor "the read in flight" (fun () -> Gates.waiting () = [ 81L ])
          waitForTrace
            "spawn did not wait for what the closure captured"
            [ "spawned" ]
          Gates.release 81L
          let! result = running
          Expect.equal
            (expectOk result "the program")
            (RT.DInt64 82L)
            "await's answer"
        })
  }


let private spawnedErrorReachesAwait =
  testTask "a spawned process that fails raises at await, under the spawner's access" {
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    // Nothing is allowed. Spawning needs no grant, so the spawn itself goes through and the
    // child's read is what gets denied: the child inherits the spawner's access.
    let spawnOnly =
      LibExecution.Execution.restrictRun
        LibExecution.Permissions.Policy.denyAll
        state
    do!
      withWorkers 2 (fun root ->
        task {
          let! (p : Scheduler.Process) =
            spawn
              root
              spawnOnly
              """let h = Stdlib.Exec.spawn(fun () -> Builtin.testRead(61))
let _ = Builtin.testTrace("spawned")
Stdlib.Exec.await(h)"""
          let! result = runOnThread root p
          Expect.equal
            (Trace.take ())
            [ "spawned" ]
            "the program got past the spawn"
          match result with
          | Error(RTE.PermissionDenied _, _) -> ()
          | other -> failtest $"expected the child's denial at await, got {other}"
        })
  }


let private execDoneAnswersAFinishedProcess =
  testTask
    "Host.await [ExecDone id] returns for a process already over, and for one that failed" {
    let state = executionStateFor pmPT false
    do!
      withWorkers 2 (fun root ->
        task {
          let! (p : Scheduler.Process) =
            spawn
              root
              state
              """let done_ = Stdlib.Exec.spawn(fun () -> 1)
let _ = Stdlib.Exec.await(done_)
let bad = Stdlib.Exec.spawn(fun () -> 1 / 0)
let first = (Stdlib.Host.await(Stdlib.Host.begin(), [ Stdlib.Host.EventSpec.ExecDone(done_.id) ])).event
let second = (Stdlib.Host.await(Stdlib.Host.begin(), [ Stdlib.Host.EventSpec.ExecDone(bad.id) ])).event
match (first, second) with
| (ExecDone(a), ExecDone(b)) -> a == done_.id && b == bad.id
| _ -> false"""
          let! result = runOnThread root p
          Expect.equal
            (expectOk result "the program")
            (RT.DBool true)
            "both waits came back with the right id"
        })
  }


let private execDoneWakesForAFinishInTheGap =
  testTask
    "Host.await [ExecDone id] wakes for a process that finishes while the wait is being set up" {
    Gates.reset ()
    do!
      withWorkers 2 (fun root ->
        task {
          // The child runs on a worker; the wait is set up on root's thread. Finish the child
          // while `Subscribe` is between its two steps, which is where a lost wakeup would be.
          // Only the root process waits on an `ExecDone`.
          let state =
            let state = executionStateFor pmPT false
            { state with
                exec =
                  { state.exec with
                      betweenWatchAndCheck =
                        fun _ awaited ->
                          Gates.release 61L
                          let child = root.Find awaited |> Option.get
                          child.completion.Task.Wait giveUpAfter |> ignore<bool> } }
          let! (p : Scheduler.Process) =
            spawn
              root
              state
              """let child = Stdlib.Exec.spawn(fun () -> Builtin.testGateWait(61))
let woke = (Stdlib.Host.await(Stdlib.Host.begin(), [ Stdlib.Host.EventSpec.ExecDone(child.id) ])).event
match woke with
| ExecDone(id) -> id == child.id
| _ -> false"""
          let running = runOnThread root p
          let! first = Task.WhenAny(running, Task.Delay giveUpAfter)
          Expect.isTrue (obj.ReferenceEquals(first, running)) "the wait woke"
          let! result = running
          Expect.equal
            (expectOk result "the program")
            (RT.DBool true)
            "it woke for the child"
        })
  }


let private execDoneWatcherGoesWithItsWait =
  testTask
    "Host.await [ExecDone id; Timer] in a loop keeps one watcher on a process still running" {
    Gates.reset ()
    let state = onVirtualClock (executionStateFor pmPT false)
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        state
        """(let child = Stdlib.Exec.spawn(fun () -> Builtin.testGateWait(64))
 let poll(id: Uuid, n: Int64): Int64 =
   if n == 0 then
     0
   else
     let _ =
       Stdlib.Host.await(
         Stdlib.Host.begin(),
         [ Stdlib.Host.EventSpec.ExecDone(id), Stdlib.Host.EventSpec.Timer(1) ]
       )
     poll(id, n - 1)
 let _ = poll(child.id, 20)
 (Stdlib.Host.await(Stdlib.Host.begin(), [ Stdlib.Host.EventSpec.ExecDone(child.id) ])).event)"""
    let running = runOnThread s p
    // Past the loop: parked on the child alone.
    waitFor "the last wait to park" (fun () ->
      match p.status with
      | Scheduler.Parked(Scheduler.OnEvent [ HE.EventSpec.ExecDone _ ]) -> true
      | _ -> false)
    let c =
      s.Snapshot() |> List.tryFind (fun q -> q.parent = Some p.id) |> Option.get
    Expect.equal
      (Scheduler.Scheduler.ExecDoneWatchers c.id)
      1
      "the timer-woken waits took their watchers with them"
    Gates.release 64L
    let! result = running
    expectOk result "the program" |> ignore<RT.Dval>
    Expect.equal
      (Scheduler.Scheduler.ExecDoneWatchers c.id)
      0
      "the finish took the last one"
  }


// -- A function of a read, without waiting for it: `Stdlib.__whenReady`, and the HTTP client on it --

let private whenReadyKeepsTheReadInFlight =
  testTask
    "whenReady over a read in flight hands back a read, and applies the function on landing" {
    let! result =
      runReleasing
        """let r = Stdlib.__whenReady(Builtin.testRead(331), fun x -> x + 1)
let _ = Builtin.testTrace("ran on")
r + 0"""
        [ 331L ]
        [ "ran on" ]
    expectValue (RT.DInt64 332L) result
  }

let private whenReadyRefusesAnEffectAfterTheFact =
  testTask "whenReady's function may only compute once the program has moved on" {
    let! result =
      runReleasing
        """let r = Stdlib.__whenReady(Builtin.testRead(332), fun x -> Stdlib.printLine(Stdlib.display(x)))
let _ = Builtin.testTrace("ran on")
Stdlib.await(r)"""
        [ 332L ]
        [ "ran on" ]
    match result with
    | Error(RTE.Apply(RTE.Applications.EffectWhereOnlyComputing(RT.FQFnName.Builtin b)),
            _) -> Expect.equal b.name "consoleWrite" "names the call it refused"
    | other -> failtest $"expected the refusal, got {other}"
  }

let private whenReadyRefusesAnEffectOnALandedRead =
  testTask "whenReady refuses an effect even when the read has landed already" {
    let! result =
      runReleasing
        """let x = Builtin.testRead(333)
let _ = Stdlib.await(x)
let r = Stdlib.__whenReady(x, fun v -> Stdlib.printLine(Stdlib.display(v)))
Stdlib.await(r)"""
        [ 333L ]
        []
    match result with
    | Error(RTE.Apply(RTE.Applications.EffectWhereOnlyComputing _), _) -> ()
    | other -> failtest $"expected the refusal, got {other}"
  }

let private whenReadyOfAValueOnlyComputes =
  testTask "whenReady over a plain value refuses an effect too" {
    let code = "Stdlib.__whenReady(1, fun x -> Stdlib.printLine(Stdlib.display(x)))"
    let! result = runWith code (fun _ -> ())
    match result with
    | Error(RTE.Apply(RTE.Applications.EffectWhereOnlyComputing _), _) -> ()
    | other -> failtest $"expected the refusal, got {other}"
  }

/// A value already here is applied at once, with no process spawned for it to land in.
let private whenReadyOfAValueAnswersAtOnce =
  testTask "whenReady over a plain value answers at once" {
    let state = executionStateFor pmPT false
    let! fnInstrs = instrsFor "fun x -> x + 1"
    match! LibExecution.Execution.executeExpr state fnInstrs with
    | Ok(RT.DApplicable app) ->
      let vm =
        RT.VMState.createWithoutTLID
          { registerCount = 1
            instructions = [ RT.LoadVal(0, RT.DUnit) ]
            resultIn = 0 }
      let answer = LibExecution.Spread.whenLanded state vm app (RT.DInt64 41L)
      Expect.equal answer (RT.DInt64 42L) "the answer itself, not a read in flight"
    | other -> failtest $"expected a function, got {other}"
  }

/// A server on loopback that holds every response until `count` requests have arrived, then
/// answers them all. A client that sends them one at a time gets its first answer only after 3s,
/// once the server gives up waiting. Answers whether every response went out because all the
/// requests were in, rather than because the server gave up.
let private serveOnceAllArrive
  (listener : System.Net.Sockets.TcpListener)
  (count : int)
  =
  task {
    let all = TaskCompletionSource<unit>()
    // A counter the connections share; a ref cell, since a task cannot capture a mutable.
    let arrived = ref 0
    let one () =
      task {
        use! client = listener.AcceptTcpClientAsync()
        let stream = client.GetStream()
        let buffer = Array.zeroCreate<byte> 4096
        let! _ = stream.ReadAsync(buffer, 0, buffer.Length)
        if Interlocked.Increment &arrived.contents = count then
          all.TrySetResult() |> ignore<bool>
        // Answered once all have come, or after 3s, so a run that sends them one at a time
        // still finishes, and fails on the count rather than hanging.
        let! first = Task.WhenAny(all.Task, Task.Delay 3000)
        let response =
          "HTTP/1.1 200 OK\r\nETag: \"AbC\"\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok"B
        do! stream.WriteAsync(response, 0, response.Length)
        return obj.ReferenceEquals(first, all.Task)
      }
    let! together = Task.WhenAll [ for _ in 1..count -> one () ]
    return Array.forall (fun answeredTogether -> answeredTogether) together
  }

let private parallelGetsThrough (stack : string) (count : int) =
  task {
    let listener =
      new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> System.Net.IPEndPoint).Port
    try
      let serving = serveOnceAllArrive listener count
      let started = System.Diagnostics.Stopwatch.StartNew()
      let code =
        """let send = STACK
let urls = Stdlib.List.map(Stdlib.List.range(1, COUNT), fun i -> "http://test.dlio.localhost:PORT/" + Stdlib.display(i))
let responses =
  Stdlib.List.map(urls, fun u ->
    send(Stdlib.HttpClient.Request.make("GET", u, [], Stdlib.Bytes.empty)))
Stdlib.List.map(responses, fun r ->
  match r with
  | Ok(response) -> Stdlib.HttpClient.Response.header(response, "etag") |> Builtin.unwrap
  | Error(e) -> Stdlib.HttpClient.toString(e))"""
      let code =
        code
          .Replace("STACK", stack)
          .Replace("COUNT", string count)
          .Replace("PORT", string port)
      let! result = runWith code (fun _ -> ())
      let! together = serving
      return (together, started.ElapsedMilliseconds, result)
    finally
      listener.Stop()
  }

let private defaultStackKeepsGetsParallel =
  testTask
    "GETs through the default stack, response middleware and all, are in flight at once" {
    let! (together, _, result) =
      parallelGetsThrough
        "Stdlib.HttpClient.client(Stdlib.HttpClient.Middleware.defaults())"
        4
    Expect.isTrue
      together
      "all four requests reached the server before any was answered"
    match expectOk result "the program" with
    | RT.DList(_, RT.Items etags) ->
      Expect.equal
        etags
        (List.replicate 4 (RT.DString "\"AbC\""))
        "every ETag, case kept"
    | other -> failtest $"expected a list, got {other}"
  }

let private responseMiddlewareKeepsGetsParallel =
  testTask "GETs through onResponse, retries and redirects are in flight at once" {
    let! (together, _, result) =
      parallelGetsThrough
        "Stdlib.HttpClient.client(Stdlib.List.flatten([ Stdlib.HttpClient.Middleware.defaults(), [ Stdlib.HttpClient.Middleware.retry(3, 100), Stdlib.HttpClient.Middleware.lowercaseNames() ] ]))"
        4
    Expect.isTrue
      together
      "all four requests reached the server before any was answered"
    match expectOk result "the program" with
    | RT.DList(_, RT.Items etags) ->
      Expect.equal etags (List.replicate 4 (RT.DString "\"AbC\"")) "every ETag"
    | other -> failtest $"expected a list, got {other}"
  }

/// A server on loopback that counts the connections open at once, holding each for 50ms.
let private countConcurrentConnections (listener : System.Net.Sockets.TcpListener) =
  let open' = ref 0
  let most = ref 0
  let served = ref 0
  let one (client : System.Net.Sockets.TcpClient) : Task =
    task {
      use client = client
      let now = Interlocked.Increment &open'.contents
      let mutable seen = most.Value
      while now > seen
            && Interlocked.CompareExchange(&most.contents, now, seen) <> seen do
        seen <- most.Value
      let stream = client.GetStream()
      let buffer = Array.zeroCreate<byte> 4096
      let! _ = stream.ReadAsync(buffer, 0, buffer.Length)
      do! Task.Delay 50
      let response =
        "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok"B
      // before the answer goes out: the client opens its next connection as soon as it has
      // the answer, which can be before this write returns
      Interlocked.Decrement &open'.contents |> ignore<int>
      do! stream.WriteAsync(response, 0, response.Length)
      Interlocked.Increment &served.contents |> ignore<int>
    }
  let pending = ResizeArray<Task>()
  task {
    let mutable listening = true
    while listening do
      try
        let! client = listener.AcceptTcpClientAsync()
        pending.Add(one client)
      with _ ->
        listening <- false
    do! Task.WhenAll pending
    return (most.Value, served.Value)
  }

let private getsPerHostAreCapped =
  testTask "GETs to one host share 50 connections, and the rest wait their turn" {
    let listener =
      new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> System.Net.IPEndPoint).Port
    let counting = countConcurrentConnections listener
    let code =
      """let urls = Stdlib.List.map(Stdlib.List.range(1, 120), fun i -> "http://test.dlio.localhost:PORT/" + Stdlib.display(i))
let responses = Stdlib.List.map(urls, fun u -> Stdlib.HttpClient.get(u, []))
Stdlib.List.map(responses, fun r ->
  match r with
  | Ok(response) -> response.statusCode
  | Error(e) -> 0)"""
    let! result = runWith (code.Replace("PORT", string port)) (fun _ -> ())
    listener.Stop()
    let! (most, served) = counting
    match expectOk result "the program" with
    | RT.DList(_, RT.Items codes) ->
      Expect.equal
        codes
        (List.replicate 120 (RT.DInt64 200L))
        "every request answered"
    | other -> failtest $"expected a list, got {other}"
    Expect.equal served 120 "one connection per request"
    Expect.isLessThanOrEqual most 50 $"at most 50 at once ({most})"
    Expect.isGreaterThan most 1 $"but more than one ({most})"
  }

/// A request as a scripted server saw it.
type private Seen =
  { method : string; path : string; headers : List<string * string>; body : string }

/// A server on loopback that answers each request with `answer`, one connection per request.
/// Runs until the listener stops.
let private scriptedServer
  (listener : System.Net.Sockets.TcpListener)
  (answer : Seen -> string)
  : Task =
  let one (client : System.Net.Sockets.TcpClient) : Task =
    task {
      use client = client
      let stream = client.GetStream()
      let buffer = Array.zeroCreate<byte> 65536
      let mutable got = 0
      let mutable seen = None
      while Option.isNone seen do
        let! n = stream.ReadAsync(buffer, got, buffer.Length - got)
        got <- got + n
        let text = System.Text.Encoding.UTF8.GetString(buffer, 0, got)
        match text.IndexOf "\r\n\r\n" with
        | -1 when n > 0 -> ()
        | -1 -> seen <- Some { method = ""; path = ""; headers = []; body = "" }
        | ends ->
          let lines = text.Substring(0, ends).Split("\r\n")
          let parts = lines[0].Split(' ')
          let headers =
            lines
            |> Array.skip 1
            |> Array.map (fun line ->
              let i = line.IndexOf ':'
              (line.Substring(0, i), line.Substring(i + 1).Trim()))
            |> Array.toList
          let length =
            headers
            |> List.tryFind (fun (k, _) ->
              String.equalsCaseInsensitive k "Content-Length")
            |> Option.map (snd >> int)
            |> Option.defaultValue 0
          let body = text.Substring(ends + 4)
          if body.Length >= length || n = 0 then
            seen <-
              Some
                { method = parts[0]
                  path = parts[1]
                  headers = headers
                  body = body }
      let response = System.Text.Encoding.UTF8.GetBytes(answer seen.Value)
      do! stream.WriteAsync(response, 0, response.Length)
    }
  let pending = ResizeArray<Task>()
  task {
    let mutable listening = true
    while listening do
      try
        let! client = listener.AcceptTcpClientAsync()
        pending.Add(one client)
      with _ ->
        listening <- false
    do! Task.WhenAll pending
  }

let private httpAnswer (status : string) (headers : List<string>) (body : string) =
  let lines = String.concat "" [ for h in headers -> h + "\r\n" ]
  $"HTTP/1.1 {status}\r\n{lines}Content-Length: {body.Length}\r\nConnection: close\r\n\r\n{body}"

/// Runs `code` against a scripted server: `PORT` in it is the server's port. A second one, on
/// another port (another origin), answers the same way; `answer` is told its port.
let private againstServer (answer : int -> Seen -> string) (code : string) =
  task {
    let listen () =
      let listener =
        new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
      listener.Start()
      (listener, (listener.LocalEndpoint :?> System.Net.IPEndPoint).Port)
    let (listener, port) = listen ()
    let (other, otherPort) = listen ()
    let serving =
      [ scriptedServer listener (answer otherPort)
        scriptedServer other (answer otherPort) ]
    try
      return! runWith (code.Replace("PORT", string port)) (fun _ -> ())
    finally
      listener.Stop()
      other.Stop()
      (Task.WhenAll serving).Wait(5000) |> ignore<bool>
  }

/// What each redirect test needs: a chain, a 303 and a 307 to `/done`, a hop to another
/// origin (`otherPort`), and a loop. `/done` says what it was sent.
let private redirecting (otherPort : int) (seen : Seen) : string =
  let goTo status location = httpAnswer status [ $"Location: {location}" ] ""
  match seen.path with
  | "/r3" -> goTo "301 Moved Permanently" "/r2"
  | "/r2" -> goTo "302 Found" "/r1"
  | "/r1" -> goTo "303 See Other" "/done"
  | "/see" -> goTo "303 See Other" "/done"
  | "/temp" -> goTo "307 Temporary Redirect" "/done"
  | "/moved" -> goTo "301 Moved Permanently" "/done"
  | "/found" -> goTo "302 Found" "/done"
  | "/away" -> goTo "302 Found" $"http://test.dlio.localhost:{otherPort}/done"
  | "/loop" -> goTo "302 Found" "/loop"
  | _ ->
    let auth =
      seen.headers
      |> List.tryFind (fun (k, _) -> String.equalsCaseInsensitive k "Authorization")
      |> Option.map snd
      |> Option.defaultValue "-"
    httpAnswer "200 OK" [] $"{seen.method} {seen.body} auth={auth}"

let private exchangeOutcomes =
  """let base = "http://test.dlio.localhost:PORT"
let say = fun r ->
  match r with
  | Ok(response) -> Stdlib.display(response.statusCode) + " " + Stdlib.Utf8.decodeWithReplacement(response.body)
  | Error(e) -> Stdlib.HttpClient.toString(e)
let auth = [ ("Authorization", "Bearer x") ]
"""

let private redirectsAreFollowed =
  testTask "the default stack follows redirects by the fetch and curl -L rule" {
    let! result =
      againstServer
        redirecting
        (exchangeOutcomes
         + """[ say(Stdlib.HttpClient.request("GET", base + "/r3", auth, Stdlib.Bytes.empty))
  say(Stdlib.HttpClient.request("POST", base + "/see", [], Stdlib.Utf8.encode("hi")))
  say(Stdlib.HttpClient.request("POST", base + "/temp", [], Stdlib.Utf8.encode("hi")))
  say(Stdlib.HttpClient.request("POST", base + "/moved", [], Stdlib.Utf8.encode("hi")))
  say(Stdlib.HttpClient.request("PUT", base + "/moved", [], Stdlib.Utf8.encode("hi")))
  say(Stdlib.HttpClient.request("DELETE", base + "/found", [], Stdlib.Utf8.encode("hi")))
  say(Stdlib.HttpClient.request("PUT", base + "/see", [], Stdlib.Utf8.encode("hi")))
  say(Stdlib.HttpClient.request("GET", base + "/away", auth, Stdlib.Bytes.empty))
  say(Stdlib.HttpClient.request("GET", base + "/loop", [], Stdlib.Bytes.empty))
  say((Stdlib.HttpClient.client([]))(Stdlib.HttpClient.Request.make("GET", base + "/r3", [], Stdlib.Bytes.empty))) ]""")
    match expectOk result "the program" with
    | RT.DList(_, RT.Items outcomes) ->
      Expect.equal
        outcomes
        ([ "200 GET  auth=Bearer x" // a chain on one origin keeps the credentials
           "200 GET  auth=-" // a 303 makes a POST a GET with no body
           "200 POST hi auth=-" // a 307 keeps the method and body
           "200 GET  auth=-" // a 301 makes a POST a GET
           "200 PUT hi auth=-" // but keeps any other method, and its body
           "200 DELETE hi auth=-" // and so does a 302
           "200 GET  auth=-" // a 303 makes anything but a GET or HEAD a GET
           "200 GET  auth=-" // leaving the origin leaves the credentials behind
           "Too many redirects"
           "301 " ] // the raw builtin follows none
         |> List.map RT.DString)
        "each exchange"
    | other -> failtest $"expected a list, got {other}"
  }

let private retriesWaitAndStop =
  testTask "retry tries an idempotent request again, within its timeout" {
    let attempts = System.Collections.Concurrent.ConcurrentDictionary<string, int>()
    let answer (_ : int) (seen : Seen) =
      let n = attempts.AddOrUpdate(seen.path, 1, (fun _ n -> n + 1))
      match seen.path with
      | "/busy" when n < 3 ->
        httpAnswer "503 Service Unavailable" [ "Retry-After: 0" ] ""
      | "/busy" -> httpAnswer "200 OK" [] $"ok after {n}"
      // A date already past: retry at once. Read as anything else, the 2s backoff would not
      // fit in the 1.5s timeout, and the 503 would come back.
      | "/dated" when n < 2 ->
        httpAnswer
          "503 Service Unavailable"
          [ "Retry-After: Wed, 21 Oct 2015 07:28:00 GMT" ]
          ""
      | "/dated" -> httpAnswer "200 OK" [] "ok after a date"
      | "/limited" when n < 2 ->
        httpAnswer "429 Too Many Requests" [ "Retry-After: 0" ] ""
      | "/limited" -> httpAnswer "200 OK" [] "ok after a 429"
      | _ -> httpAnswer "503 Service Unavailable" [] ""
    let started = System.Diagnostics.Stopwatch.StartNew()
    let! result =
      againstServer
        answer
        (exchangeOutcomes
         + """let retrying = fun ms ->
  Stdlib.HttpClient.client(
    [ Stdlib.HttpClient.Middleware.timeout(ms), Stdlib.HttpClient.Middleware.retry(5, 2000) ])
[ say((retrying(0))(Stdlib.HttpClient.Request.make("GET", base + "/busy", [], Stdlib.Bytes.empty)))
  say((retrying(0))(Stdlib.HttpClient.Request.make("POST", base + "/post", [], Stdlib.Bytes.empty)))
  say((retrying(500))(Stdlib.HttpClient.Request.make("GET", base + "/always", [], Stdlib.Bytes.empty)))
  say((retrying(1500))(Stdlib.HttpClient.Request.make("GET", base + "/dated", [], Stdlib.Bytes.empty)))
  say((retrying(1500))(Stdlib.HttpClient.Request.make("GET", base + "/limited", [], Stdlib.Bytes.empty))) ]""")
    match expectOk result "the program" with
    | RT.DList(_, RT.Items outcomes) ->
      Expect.equal
        outcomes
        ([ "200 ok after 3"
           "503 "
           "503 "
           "200 ok after a date"
           "200 ok after a 429" ]
         |> List.map RT.DString)
        "each exchange"
    | other -> failtest $"expected a list, got {other}"
    Expect.equal attempts["/post"] 1 "a POST is sent once"
    Expect.equal attempts["/always"] 1 "a retry 2s away does not fit in 500ms"
    Expect.isLessThan
      started.ElapsedMilliseconds
      10_000L
      "Retry-After: 0 was honoured, and the 2s backoff never waited"
  }


/// A server whose `/drip` redirects to `/done` with a body that never ends, a chunk every 50ms.
/// Answers whether the client closed the redirect's connection, which it can only do by dropping
/// the response it left behind.
let private dripThenDone (listener : System.Net.Sockets.TcpListener) =
  let closed = TaskCompletionSource<bool>()
  let one (client : System.Net.Sockets.TcpClient) : Task =
    task {
      use client = client
      let stream = client.GetStream()
      let buffer = Array.zeroCreate<byte> 4096
      let! n = stream.ReadAsync(buffer, 0, buffer.Length)
      let request = System.Text.Encoding.UTF8.GetString(buffer, 0, n)
      if request.StartsWith "GET /drip" then
        let head =
          "HTTP/1.1 302 Found\r\nLocation: /done\r\nTransfer-Encoding: chunked\r\n\r\n"B
        do! stream.WriteAsync(head, 0, head.Length)
        let chunk = "1\r\nx\r\n"B
        let mutable writing = true
        let started = System.Diagnostics.Stopwatch.StartNew()
        while writing do
          try
            do! stream.WriteAsync(chunk, 0, chunk.Length)
            do! Task.Delay 50
            if started.ElapsedMilliseconds > 20_000L then
              closed.TrySetResult false |> ignore<bool>
              writing <- false
          with _ ->
            closed.TrySetResult true |> ignore<bool>
            writing <- false
      else
        let response =
          "HTTP/1.1 200 OK\r\nContent-Length: 4\r\nConnection: close\r\n\r\ndone"B
        do! stream.WriteAsync(response, 0, response.Length)
    }
  let pending = ResizeArray<Task>()
  let serving =
    task {
      let mutable listening = true
      while listening do
        try
          let! client = listener.AcceptTcpClientAsync()
          pending.Add(one client)
        with _ ->
          listening <- false
    }
  (closed.Task, serving)

let private droppedStreamsAreClosed =
  testTask "a stream left behind by a redirect is closed" {
    let listener =
      new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> System.Net.IPEndPoint).Port
    let (closed, _serving) = dripThenDone listener
    try
      let code =
        """match Stdlib.HttpClient.stream("GET", "http://test.dlio.localhost:PORT/drip", [], Stdlib.Bytes.empty) with
| Ok(r) ->
  match Stdlib.HttpClient.readBody(r.body) with
  | Ok(body) -> Stdlib.Utf8.decodeWithReplacement(body)
  | Error(e) -> Stdlib.HttpClient.toString(e)
| Error(e) -> Stdlib.HttpClient.toString(e)"""
      let! result = runWith (code.Replace("PORT", string port)) (fun _ -> ())
      expectValue (RT.DString "done") result
      let! closedIt = closed.WaitAsync(System.TimeSpan.FromSeconds 30.0)
      Expect.isTrue
        closedIt
        "the redirect's connection was closed, not left dripping"
    finally
      listener.Stop()
  }


/// A server that answers with less body than its `Content-Length` says, then closes.
let private aBodyCutShortEndsWithAnError =
  testTask "a streamed body cut short ends with an Error, not quietly" {
    let listener =
      new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> System.Net.IPEndPoint).Port
    let serving =
      task {
        use! client = listener.AcceptTcpClientAsync()
        let stream = client.GetStream()
        let buffer = Array.zeroCreate<byte> 4096
        let! _ = stream.ReadAsync(buffer, 0, buffer.Length)
        let answer = "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\nonly ten b"B
        do! stream.WriteAsync(answer, 0, answer.Length)
      }
    try
      let code =
        """match Stdlib.HttpClient.stream("GET", "http://test.dlio.localhost:PORT/", [], Stdlib.Bytes.empty) with
| Ok(r) ->
  match Stdlib.HttpClient.readBody(r.body) with
  | Ok(_) -> "read whole"
  | Error(e) -> Stdlib.HttpClient.toString(e)
| Error(e) -> Stdlib.HttpClient.toString(e)"""
      let! result = runWith (code.Replace("PORT", string port)) (fun _ -> ())
      do! serving
      match expectOk result "the program" with
      | RT.DString said ->
        Expect.stringStarts said "Request to" $"the read failed, and said so: {said}"
      | other -> failtest $"expected a string, got {other}"
    finally
      listener.Stop()
  }


let private onResponseOnlyComputesOnAPost =
  testTask "a printing onResponse fails a POST as it fails a GET" {
    let! result =
      againstServer
        (fun _ _ -> httpAnswer "200 OK" [] "ok")
        (exchangeOutcomes
         + """let send =
  Stdlib.HttpClient.client(
    [ Stdlib.HttpClient.Middleware.onResponse(fun r ->
        let _ = Stdlib.printLine("got one")
        r) ])
say(send(Stdlib.HttpClient.Request.make("POST", base + "/p", [], Stdlib.Bytes.empty)))""")
    match result with
    | Error(RTE.Apply(RTE.Applications.EffectWhereOnlyComputing(RT.FQFnName.Builtin b)),
            _) -> Expect.equal b.name "consoleWrite" "names the call it refused"
    | other -> failtest $"expected the refusal, got {other}"
  }

let private middlewareTimeoutReachesTheHost =
  testTask "Middleware.timeout is enforced by the host" {
    let listener =
      new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> System.Net.IPEndPoint).Port
    let release = TaskCompletionSource<unit>()
    let serving =
      task {
        // under load the client can give up before it connects (`Stop` cancels
        // the accept) or while it sends (the read sees a reset)
        try
          use! client = listener.AcceptTcpClientAsync()
          let stream = client.GetStream()
          let buffer = Array.zeroCreate<byte> 4096
          let! _ = stream.ReadAsync(buffer, 0, buffer.Length)
          do! release.Task
        with
        | :? System.Net.Sockets.SocketException
        | :? System.IO.IOException -> ()
      }
    try
      let started = System.Diagnostics.Stopwatch.StartNew()
      let code =
        """let send = Stdlib.HttpClient.client([ Stdlib.HttpClient.Middleware.timeout(300) ])
match send(Stdlib.HttpClient.Request.make("GET", "http://test.dlio.localhost:PORT/", [], Stdlib.Bytes.empty)) with
| Ok(_) -> "answered"
| Error(e) -> Stdlib.HttpClient.toString(e)"""
      let! result = runWith (code.Replace("PORT", string port)) (fun _ -> ())
      expectValue (RT.DString "Timeout") result
      Expect.isLessThan
        started.ElapsedMilliseconds
        10_000L
        "cut at 300ms, not the default 30s"
    finally
      release.TrySetResult() |> ignore<bool>
      listener.Stop()
    do! serving
  }


let private httpGetIsARead =
  test
    "the HTTP client's GET and HEAD with no body are reads, and nothing else it does is" {
    let http = set [ LibExecution.Effects.Effect.Http ]
    let isRead (builtin : string) (method : string) =
      LibExecution.Effects.readsByMethod builtin
      && LibExecution.Effects.isReadMethod method
    Expect.isTrue (isRead "httpSend" "GET") "a GET is a read"
    Expect.isTrue (isRead "httpSend" "head") "so is a HEAD, in any case"
    Expect.isFalse (isRead "httpSend" "POST") "a POST keeps its order"
    Expect.isFalse (isRead "httpOpen" "GET") "an open stream is not a read"
    Expect.isFalse (LibExecution.Effects.readsOnly http) "nor is every HTTP call"
  }


// -- No host re-entry: a lambda a builtin applies is a frame on the process's own stack --

/// A lambda a builtin applies is a frame of the process: parked inside it, `ps` shows the
/// lambda's frame, and the builtin finishes once the wait lands.
let private parkedInsideShowsTheLambda
  (name : string)
  (code : string)
  (gate : int64)
  (expected : RT.Dval)
  =
  testTask name {
    Gates.reset ()
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) = spawn s state code
    let running = runOnThread s p
    waitFor "the process to park inside the lambda" (fun () ->
      match p.status with
      | Scheduler.Parked _ -> true
      | _ -> false)
    let frames =
      s.Snapshot()
      |> List.tryFind (fun q -> q.id = p.id)
      |> Option.map (fun q -> q.frames)
      |> Option.defaultValue []
    Expect.isTrue
      (frames
       |> List.exists (fun ep ->
         match ep with
         | RT.Lambda _ -> true
         | _ -> false))
      $"the lambda's frame is on the stack: {frames}"
    Gates.release gate
    let! result = running
    Expect.equal (expectOk result name) expected "finished after the lambda resumed"
  }

let private mapped =
  RT.DList(RT.ValueType.Known RT.KTInt64, RT.Items([ RT.DInt64 2L; RT.DInt64 3L ]))

let private parkedInsideMapShowsTheLambda =
  parkedInsideShowsTheLambda
    "a process parked inside List.map f shows f's frame, and resumes"
    """Stdlib.List.map([ 1, 2 ], fun x -> (let _ = Builtin.testGateWait(91) in (x + 1)))"""
    91L
    mapped


let private budgetYieldInsideMap =
  testTask "a tight loop inside a mapped lambda is preempted and the map finishes" {
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (mapping : Scheduler.Process) =
      spawn
        s
        state
        """(let spin(n: Int64, acc: Int64): Int64 =
              if n == 0 then acc else spin(n - 1, acc + n)
            Stdlib.List.map([ 20000, 30000 ], fun n -> spin(n, 0)))"""
    let! (other : Scheduler.Process) =
      spawn
        s
        state
        """Builtin.testTrace("other")
"""
    let! result = runOnThread s mapping
    Expect.equal
      (expectOk result "the map")
      (RT.DList(
        RT.ValueType.Known RT.KTInt64,
        RT.Items([ RT.DInt64 200010000L; RT.DInt64 450015000L ])
      ))
      "both spins summed"
    Expect.isGreaterThan
      mapping.slices
      1L
      "the loops inside the lambda were preempted"
    let! _ = s.Await other
    Expect.equal
      (Trace.take ())
      [ "other" ]
      "the other process ran between the slices"
  }


let private errorInsideMapNamesTheLambda =
  testTask "an error inside a mapped lambda reports the lambda's frame" {
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn s state """Stdlib.List.map([ 1 ], fun x -> x / 0)"""
    let! result = runOnThread s p
    match result with
    | Error(_, stack) ->
      Expect.isTrue
        (stack
         |> List.exists (fun ep ->
           match ep with
           | RT.Lambda _ -> true
           | _ -> false))
        $"the stack names the lambda: {stack}"
    | Ok v -> failtest $"expected the division to fail, got {v}"
  }


/// A stream transform's callable is a frame of the pulling process too.
let private parkedInsideStreamMapShowsTheLambda =
  parkedInsideShowsTheLambda
    "a process parked inside a stream transform shows the lambda's frame"
    """Stdlib.Stream.toList(Stdlib.Stream.map(Stdlib.Stream.fromList([ 1, 2 ]), fun x -> (let _ = Builtin.testGateWait(93) in (x + 1))))"""
    93L
    mapped


/// The source waits on the host before every element (a network stream's shape), so the
/// transform is asked for after the pulling builtin's first wait: the frame is pushed from
/// where the wait lands, in the scheduler's step and in a plain run.
let private transformAfterTheSourceWaits =
  testTask "a transform over a stream that waits on the host runs as a frame" {
    let state = executionStateFor pmPT false
    let code =
      """Stdlib.Stream.toList(Stdlib.Stream.filter(Stdlib.Stream.map(Builtin.testSlowStream([ 1, 2, 3, 4 ]), fun x -> x * 10), fun x -> x > 10))"""
    let expected =
      RT.DList(
        RT.ValueType.Known RT.KTInt64,
        RT.Items([ RT.DInt64 20L; RT.DInt64 30L; RT.DInt64 40L ])
      )
    // Scheduled: the wait parks the process; the landing pushes the lambda's frame.
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) = spawn s state code
    let! result = runOnThread s p
    Expect.equal (expectOk result "the scheduled drain") expected "scheduled"
    // Unscheduled (a test's `execute`): the same landing in the task loop.
    let! instrs = instrsFor code
    let! plain = LibExecution.Execution.executeExpr state instrs
    Expect.equal (expectOk plain "the plain drain") expected "unscheduled"
  }


/// Two equal spinners on one scheduler: round robin lands the older first; a Dark policy
/// (`Darklang.LanguageTools.Exec.Policy.youngestFirst`) asked between slices lands the younger first.
let private darkPolicyOrders =
  testTask "a Dark scheduling policy decides which runnable process is stepped" {
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    let spinner (tag : string) =
      $"""(let spin(n: Int64, acc: Int64): Int64 =
              if n == 0 then acc else spin(n - 1, acc + n)
            let total = spin(20000, 0)
            let _ = Builtin.testTrace("{tag}")
            total)"""
    let runBoth (policy : Scheduler.Policy) =
      task {
        let s = Scheduler.Scheduler(Scheduler.defaultQuantum, policy)
        let! (older : Scheduler.Process) = spawn s state (spinner "older")
        let! (younger : Scheduler.Process) = spawn s state (spinner "younger")
        // Whichever finishes first ends the loop; a second run until the other one takes it
        // the rest of the way (or returns at once, when it is done already).
        let! result = runOnThread s older
        expectOk result "the older spinner" |> ignore<RT.Dval>
        let! result = runOnThread s younger
        expectOk result "the younger spinner" |> ignore<RT.Dval>
        return Trace.take ()
      }
    let! (plain : List<string>) = runBoth Scheduler.RoundRobin
    Expect.equal plain [ "older"; "younger" ] "round robin: the older finishes first"
    let location : PT.ItemLocation =
      { owner = "Darklang"
        modules = [ "LanguageTools"; "Exec"; "Policy" ]
        name = "youngestFirst" }
    let (found : Option<PT.FQFnName.Package>) = (pmPT.findFn location)
    let fn =
      match found with
      | Some p -> RT.FQFnName.Package(PT2RT.FQFnName.Package.toRT p)
      | None ->
        failtest
          "Darklang.LanguageTools.Exec.Policy.youngestFirst is not in the store"
    let! (chosen : List<string>) =
      runBoth (Scheduler.Chooser(Builtins.Language.Libs.Exec.chooserFor state fn))
    Expect.equal
      chosen
      [ "younger"; "older" ]
      "youngestFirst: the younger runs to the end before the older gets a slice"
  }


let private parkedOnAHostOperation =
  testTask "a process waiting on the host is parked on the operation, and resumes" {
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    // Shared Dark drains child pipes; the kernel-readiness leaf parks the VM.
    let! (p : Scheduler.Process) =
      spawn s state """(Stdlib.Cli.execute("sleep 0.3")).exitCode"""
    let running = runOnThread s p
    waitFor "the process to park on the host" (fun () ->
      match p.status with
      | Scheduler.Parked(Scheduler.OnHost(LibExecution.HostTypes.Operation.Posix(LibExecution.HostTypes.PosixOp.Poll _))) ->
        true
      | _ -> false)
    match p.status with
    | Scheduler.Parked(Scheduler.OnHost(LibExecution.HostTypes.Operation.Posix(LibExecution.HostTypes.PosixOp.Poll(descriptors,
                                                                                                                   timeout)))) ->
      Expect.isNonEmpty descriptors "parked on owned child pipes"
      Expect.equal
        timeout
        100
        "bounded readiness wait, not a monolithic process Builtin"
    | other ->
      failtest $"expected the process parked on the host operation, got {other}"
    let! result = running
    Expect.equal (expectOk result "the run") (RT.DUInt8 0uy) "the run finished"
  }


// -- Cancellation: soft and hard, and the tree --

let private cancelLetsTheWaitLand =
  testTask "cancel lets what a process waits on land, then stops it" {
    Gates.reset ()
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        state
        "let _ = Builtin.testGateWait(60) in Builtin.testTrace(\"after\")"
    let running = runOnThread s p
    waitFor "the process to park on the gate" (fun () ->
      match p.status with
      | Scheduler.Parked _ -> true
      | _ -> false)
    Expect.isTrue (s.Cancel p.id) "cancel found it"
    // Still parked: a soft stop does not abandon the wait.
    Thread.Sleep 100
    match p.status with
    | Scheduler.Parked _ -> ()
    | other -> failtest $"expected the cancelled process still parked, got {other}"
    Gates.release 60L
    let! result = running
    match result with
    | Error(RTE.UncaughtException("cancelled", _), _) -> ()
    | other -> failtest $"expected cancelled, got {other}"
    Expect.equal (Trace.take ()) [] "the code after the wait did not run"
  }


let private childrenDieWithTheParent =
  testTask "a parent's end stops its children" {
    Gates.reset ()
    Trace.take () |> ignore<List<string>>
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    // A child that would run forever; the parent finishes at once without awaiting it.
    let! (parent : Scheduler.Process) =
      spawn
        s
        state
        """(let spin(n: Int64): Int64 =
              if n == 0 then 1 else spin(n + 1)
            let child = Stdlib.Exec.spawn(fun () -> spin(1))
            child.id)"""
    let running = runOnThread s parent
    let! result = running
    let childId =
      match expectOk result "the parent" with
      | RT.DUuid c -> c
      | other -> failtest $"expected an id, got {other}"
    // a finished process leaves the table, so its `ps` row says how it ended
    let find (id : System.Guid) =
      s.Snapshot() |> List.find (fun q -> q.id = id) |> Option.get
    waitFor "the child to be stopped" (fun () ->
      match (find childId).status with
      | Scheduler.Failed _ -> true
      | _ -> false)
    match (find childId).status with
    | Scheduler.Failed(RTE.UncaughtException("its parent finished", _), _) -> ()
    | other ->
      failtest $"expected the child stopped by its parent's end, got {other}"
  }


/// What one run of `spawnedCountsReachTheSpawner` counted.
type private SpawnCounts =
  { joins : int64; builtinCalls : int64; instructions : int64 }

/// Spawned processes run on other workers, at the same time as their spawner. They each count
/// into a set of their own, handed to the spawner's as they finish and added in on the
/// spawner's thread when it next awaits. So the spawner's counts are exact, whether it awaits
/// its children itself or another process does, and the same on every run.
let private spawnedCountsReachTheSpawner =
  testTask "the processes a run spawns count into its counts, exactly" {
    let state = executionStateFor pmPT false
    let n = 200L
    // Each child makes two `stringJoin` calls.
    let spawnAll =
      $"""let hs = Stdlib.List.fold(Stdlib.List.range(1, {n}), [], fun(acc, i) -> Stdlib.List.prepend(acc, Stdlib.Exec.spawn(fun () -> Stdlib.String.join([ Stdlib.String.join([ "a", Stdlib.display(i) ], "-"), "b" ], ","))))"""
    let sum =
      "Stdlib.List.fold(hs, 0, fun(n, h) -> n + Stdlib.String.length(Stdlib.Exec.await(h)))"
    let awaitedHere = $"{spawnAll}\n{sum}"
    let awaitedBySibling =
      $"{spawnAll}\nlet collector = Stdlib.Exec.spawn(fun () -> {sum})\nStdlib.Exec.await(collector)"
    let counted (code : string) : Task<SpawnCounts> =
      task {
        let! instrs = instrsFor code
        let stats = RT.InterpreterStats.ForOneVM()
        do!
          withWorkers 4 (fun root ->
            task {
              let p =
                root.Spawn(state, (None, instrs), Scheduler.EntryExpr, None, stats)
              let! result = runOnThread root p
              expectOk result "the spawner" |> ignore<RT.Dval>
            })
        return
          { joins =
              match stats.builtinCallsByName.TryGetValue "stringJoin" with
              | true, c -> c
              | false, _ -> 0L
            builtinCalls = stats.builtinCallCount
            instructions = stats.instructionCount }
      }
    for (what, code) in
      [ "awaited by the spawner", awaitedHere
        "awaited by a sibling", awaitedBySibling ] do
      let! first = counted code
      Expect.equal first.joins (2L * n) $"{what}: two joins per child"
      for _ in 1..4 do
        let! again = counted code
        Expect.equal again first $"{what}: the same counts on every run"
  }


/// What one run of <param code> counted: instructions and frame pushes.
let private countsOf (code : string) : Task<int64 * int64> =
  task {
    let state = executionStateFor pmPT false
    let! instrs = instrsFor code
    let stats = RT.InterpreterStats.ForOneVM()
    do!
      withWorkers 1 (fun root ->
        task {
          let p =
            root.Spawn(state, (None, instrs), Scheduler.EntryExpr, None, stats)
          let! result = runOnThread root p
          expectOk result "the run" |> ignore<RT.Dval>
        })
    return (stats.instructionCount, stats.framePushCount)
  }

/// The counters are exact for a fixed workload, which is what makes `dark profile`'s and the perf
/// gates' instruction budgets possible: one frame per lambda application, the same every run.
let private countersAreExact =
  testTask "the interpreter's counts are the same every run, one frame per lambda" {
    let mapOver (n : int) =
      $"Stdlib.List.length(Stdlib.List.map(Stdlib.List.range(1, {n}), fun x -> x + 1))"
    let! fifty = countsOf (mapOver 50)
    let! again = countsOf (mapOver 50)
    let! ten = countsOf (mapOver 10)
    Expect.equal again fifty "the same counts on every run"
    Expect.equal (snd fifty - snd ten) 40L "one frame push per element"
  }

/// `Dict.get` forwards to its builtin, so it runs without a frame of its own: a lambda that calls
/// it pushes as many frames as one that does not.
let private forwarderPushesNoFrame =
  testTask "a fn that forwards to its builtin pushes no frame" {
    let over (body : string) =
      $"""(let d = Stdlib.Dict.singleton("a", 1) in Stdlib.List.length(Stdlib.List.map(Stdlib.List.range(1, 20), fun _ -> {body})))"""
    let! (_, viaGet) = countsOf (over "Stdlib.Dict.get(d, \"a\")")
    let! (_, plain) = countsOf (over "Stdlib.Option.Option.Some(1)")
    Expect.equal viaGet plain "Dict.get adds no frame to the lambda's"
  }

let private awaitWithinTimesOut =
  testTask "awaitWithin gives up on a slow child, which then can be cancelled" {
    Gates.reset ()
    let state = onVirtualClock (executionStateFor pmPT false)
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        state
        """(let h = Stdlib.Exec.spawn(fun () -> Builtin.testGateWait(61))
            let first = Stdlib.Exec.awaitWithin(50, h)
            let _ = Stdlib.Exec.cancel(h)
            (first, h.id))"""
    let running = runOnThread s p
    let! result = running
    let childId =
      match expectOk result "the program" with
      | RT.DTuple(RT.DEnum(_, _, _, "None", []), RT.DUuid id, []) -> id
      | other -> failtest $"expected None and the child's id, got {other}"
    // The child was cancelled softly, so it is still parked on its gate until that lands.
    let child = s.Find childId |> Option.get
    match child.status with
    | Scheduler.Parked _ -> ()
    | other -> failtest $"expected the child still parked, got {other}"
    Gates.release 61L
    // on a virtual clock the child shares the parent's scheduler, so its loop runs again
    let! childResult = runOnThread s child
    match childResult with
    | Error(RTE.UncaughtException("cancelled", _), _) -> ()
    | other -> failtest $"expected the child cancelled, got {other}"
  }


let private killCascadesHard =
  testTask "ps kill of a parent reaches a child stuck on the host, at once" {
    Gates.reset ()
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (parent : Scheduler.Process) =
      spawn
        s
        state
        """let h = Stdlib.Exec.spawn(fun () -> Builtin.testGateWait(62))
Stdlib.Exec.await(h)"""
    let running = runOnThread s parent
    let deadline = System.DateTime.UtcNow + giveUpAfter
    while (match parent.status with
           | Scheduler.Parked _ -> false
           | _ -> true)
          && System.DateTime.UtcNow < deadline do
      Thread.Sleep 5
    match parent.status with
    | Scheduler.Parked _ -> ()
    | other -> failtest $"the parent never parked on its child: {other}"
    let child : Scheduler.ProcessSummary =
      s.Snapshot() |> List.find (fun q -> q.parent = Some parent.id) |> Option.get
    let childProcess = s.Find child.id |> Option.get
    Expect.isTrue (s.Kill parent.id) "kill found the parent"
    let! result = running
    match result with
    | Error(RTE.UncaughtException("killed from ps", _), _) -> ()
    | other -> failtest $"expected the parent killed, got {other}"
    let! childResult = s.Await childProcess
    match childResult with
    | Error(RTE.UncaughtException("killed from ps", _), _) -> ()
    | other -> failtest $"expected the child killed with it, got {other}"
  }


/// A parent that `ps kill` stops mid-slice finishes on its own, after `Kill` has already
/// looked for its children, so the children it spawned since hear of the stop only from its
/// end. They were killed from ps as much as it was.
let private killedParentPassesItsReason =
  testTask "a parent killed from ps passes that reason to children it spawned after" {
    Gates.reset ()
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (parent : Scheduler.Process) =
      spawn
        s
        state
        """let _ = Builtin.testGateBlock(66, 67)
let h = Stdlib.Exec.spawn(fun () -> Builtin.testGateWait(68))
let _ = Builtin.testGateBlock(69, 70)
h.id"""
    let running = runOnThread s parent
    let blockedOn (gate : int64) =
      task {
        let! first = Task.WhenAny(Gates.wait gate :> Task, running :> Task)
        if first = (running :> Task) then
          failtestf "the parent ended before gate %d: %A" gate running.Result
      }
    do! blockedOn 66L
    Expect.isTrue (s.Kill parent.id) "kill found the parent"
    Expect.isEmpty
      (s.Snapshot() |> List.filter (fun q -> q.parent = Some parent.id))
      "no child yet when the kill looked"
    Gates.release 67L
    do! blockedOn 69L
    let child =
      s.Snapshot()
      |> List.find (fun q -> q.parent = Some parent.id)
      |> Option.get
      |> fun q -> s.Find q.id |> Option.get
    waitFor "the child parked on its gate" (fun () ->
      match child.status with
      | Scheduler.Parked _ -> true
      | _ -> false)
    Gates.release 70L
    let! result = running
    match result with
    | Error(RTE.UncaughtException("killed from ps", _), _) -> ()
    | other -> failtestf "expected the parent killed, got %A" other
    let! childResult = s.Await child
    match childResult with
    | Error(RTE.UncaughtException("killed from ps", _), _) -> ()
    | other -> failtestf "expected the child killed from ps, got %A" other
  }


/// A `ps kill` that lands while the process is running is left for its next turn. A slice that
/// then ends in a wait has to give it that turn, or the kill waits on the wait.
let private killMidSliceThenPark =
  testTask "ps kill during a slice that then waits ends the process at once" {
    Gates.reset ()
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        state
        """let _ = Builtin.testGateBlock(71, 72)
Builtin.testGateWait(73)"""
    let running = runOnThread s p
    do! Gates.wait 71L
    Expect.isTrue (s.Kill p.id) "kill found it"
    Gates.release 72L
    let! first = Task.WhenAny(running :> Task, Task.Delay giveUpAfter)
    let status = p.status
    Gates.release 73L
    let! result = running
    Expect.isTrue
      (first = (running :> Task))
      $"it ended without its wait landing; status before the wait landed: {status}"
    match result with
    | Error(RTE.UncaughtException("killed from ps", _), _) -> ()
    | other -> failtest $"expected it killed, got {other}"
  }


let private outOfStackIsARuntimeError =
  testTask "running out of stack in a process is the out-of-stack error" {
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        state
        """let a =
  Stdlib.List.fold(Stdlib.List.range(1, 100000), Stdlib.AltJson.Json.Null, fun (acc, _) ->
    Stdlib.AltJson.Json.Array([ acc ]))
a == a"""
    match! runOnThread s p with
    | Error(RTE.UncaughtException(msg, []), _) ->
      Expect.equal msg LibExecution.Execution.outOfStackMessage "the message"
    | other -> failtest $"expected the out-of-stack error, got {other}"
  }


let private capsEndARunaway =
  testTask
    "a process over exec.maxInstructions ends with the reason; ps shows what it ran" {
    let state = executionStateFor pmPT false
    // Three slices' worth, so the cap is crossed after three refills. A slice the budget ends is
    // charged one less than the quantum, for the turn the next spends re-entering its frame.
    let state =
      { state with
          exec =
            { state.exec with
                maxInstructions = 3L * (Scheduler.defaultQuantum - 1L) } }
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (loop : Scheduler.Process) =
      spawn
        s
        state
        """(let spin(n: Int64, acc: Int64): Int64 =
              if n == 0 then acc else spin(n - 1, acc + n)
            spin(2000000, 0))"""
    let! result = runOnThread s loop
    match result with
    | Ok dv -> failtest $"the runaway finished: {dv}"
    | Error(rte, _) ->
      Expect.stringContains
        (string rte)
        "over 29997 instructions"
        "the reason names the cap"
    Expect.equal loop.slices 3L "it got its three slices"
    let summary = s.SummaryOf loop
    Expect.isGreaterThanOrEqual
      summary.instructionsTaken
      (3L * (Scheduler.defaultQuantum - 1L))
      "and the instructions it ran are counted"
    Expect.isGreaterThan summary.allocated 0L "allocation was accounted per slice"
  }


let private registryListsAndForgets =
  testTask "the machine registry lists a live pid and drops a dead one" {
    let dir =
      System.IO.Path.Combine(
        System.IO.Path.GetTempPath(),
        $"dark-ps-test-{System.Guid.NewGuid()}"
      )
    System.IO.Directory.CreateDirectory dir |> ignore<System.IO.DirectoryInfo>
    try
      // A stale entry: a pid no process has.
      let psDir = System.IO.Path.Combine(dir, "run", "ps")
      System.IO.Directory.CreateDirectory psDir |> ignore<System.IO.DirectoryInfo>
      System.IO.File.WriteAllText(
        System.IO.Path.Combine(psDir, "999999.json"),
        "{\"pid\":999999,\"title\":\"dark gone\",\"command\":\"dark gone\",\"branch\":\"\",\"started\":\"2026-01-01T00:00:00.0000000Z\"}"
      )
      // A quote in the command line is what a hand-rolled reader trips on.
      HostRegistry.register dir "dark tests" "dark eval \"1\"" "main"
      let entries = HostRegistry.list dir
      let me = System.Environment.ProcessId
      Expect.isTrue
        (entries
         |> List.exists (fun e ->
           e.pid = me && e.title = "dark tests" && e.command = "dark eval \"1\""))
        "this process is listed with its title and command"
      Expect.isFalse
        (entries |> List.exists (fun e -> e.pid = 999999))
        "the dead pid is gone"
      Expect.isFalse
        (System.IO.File.Exists(
          System.IO.Path.Combine(dir, "run", "ps", "999999.json")
        ))
        "and its file was removed"
    finally
      System.IO.Directory.Delete(dir, true)
  }


let private byteCapEndsARunaway =
  testTask "a process over exec.maxBytes ends with a reason that names the cap" {
    let state = executionStateFor pmPT false
    let state = { state with exec = { state.exec with maxBytes = 1L } }
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (loop : Scheduler.Process) =
      spawn
        s
        state
        """(let spin(n: Int64, acc: Int64): Int64 =
              if n == 0 then acc else spin(n - 1, acc + n)
            spin(2000000, 0))"""
    let! result = runOnThread s loop
    match result with
    | Ok dv -> failtest $"the runaway finished: {dv}"
    | Error(rte, _) ->
      Expect.stringContains (string rte) "bytes allocated" "the reason names the cap"
  }


/// The polite stop reaches the children too: a cancelled parent's child waits for what it has
/// in flight, then fails with the parent's reason.
let private cancelCascadesSoftly =
  testTask
    "cancel of a parent lets the child's wait land, then stops it as cancelled" {
    Gates.reset ()
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (parent : Scheduler.Process) =
      spawn
        s
        state
        """(let h = Stdlib.Exec.spawn(fun () -> Builtin.testGateWait(63))
            let _ = Builtin.testGateWait(62)
            Stdlib.Exec.await(h))"""
    let running = runOnThread s parent
    waitFor "the child to park on its gate" (fun () ->
      s.Snapshot()
      |> List.exists (fun q ->
        q.parent = Some parent.id
        && (match q.status with
            | Scheduler.Parked _ -> true
            | _ -> false)))
    let (child : Scheduler.ProcessSummary) =
      s.Snapshot()
      |> List.tryFind (fun (q : Scheduler.ProcessSummary) ->
        q.parent = Some parent.id)
      |> Option.get
    Expect.isTrue (s.Cancel parent.id) "the parent was found"
    // Neither has been given its turn yet: both waits are still in flight.
    Gates.release 62L
    let! result = running
    match result with
    | Error(RTE.UncaughtException("cancelled", _), _) -> ()
    | other -> failtest $"expected the parent cancelled, got {other}"
    let childProc = s.Find child.id |> Option.get
    match childProc.status with
    | Scheduler.Parked _ -> ()
    | other -> failtest $"expected the child still parked on its gate, got {other}"
    Gates.release 63L
    let! childResult = s.Await childProc
    match childResult with
    | Error(RTE.UncaughtException("cancelled", _), _) -> ()
    | other ->
      failtest $"expected the child cancelled after its wait landed, got {other}"
  }


// -- Cancelling a process that is busy, not parked --

let private cancelStopsAnEmptyLambdaMap =
  testTask "a cancel stops a map whose lambda runs no instructions" {
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    // `fun x -> x` compiles to no instructions: each element is a frame pushed and returned. Long
    // enough to take seconds if nothing preempts it.
    //
    // Serial: spread, the map runs on other cores, and what this is about is the budget preempting
    // it on this one. It used to pass spread too, only because `length` walked the five million
    // results afterwards for long enough for the cancel to land.
    let! (p : Scheduler.Process) =
      spawn
        s
        { state with spread = { state.spread with on = false } }
        "Stdlib.List.length(Stdlib.List.map(Stdlib.List.range(0, 5000000), fun x -> x))"
    let running = runOnThread s p
    // Preempted at least once, so it is mid-map rather than still building the range.
    let deadline = System.DateTime.UtcNow.AddSeconds 60.
    while p.slices < 2L
          && not running.IsCompleted
          && System.DateTime.UtcNow < deadline do
      Thread.Sleep 1
    if running.IsCompleted then
      failtest $"the map finished in {p.slices} slice(s), never preempted"
    Expect.isTrue (s.Cancel p.id) "cancel found it"
    let sw = System.Diagnostics.Stopwatch.StartNew()
    let! result = running
    match result with
    | Error(RTE.UncaughtException("cancelled", _), _) -> ()
    | other -> failtest $"expected cancelled, got {other}"
    Expect.isLessThan sw.ElapsedMilliseconds 1000L "it stopped within a slice or so"
  }


let private cancelDuringOneLongCallIsNotOk =
  testTask "a cancel that lands during one long builtin call does not report success" {
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    // One instruction that takes seconds: the slice cannot end until the call does.
    let! (p : Scheduler.Process) =
      spawn s state "Stdlib.List.length(Stdlib.List.range(0, 15000000))"
    let running = runOnThread s p
    let deadline = System.DateTime.UtcNow.AddSeconds 60.
    while p.slices < 1L
          && not running.IsCompleted
          && System.DateTime.UtcNow < deadline do
      Thread.Sleep 1
    if running.IsCompleted then failtest "the range finished before the cancel"
    Expect.isTrue (s.Cancel p.id) "cancel found it"
    let! result = running
    match result with
    | Error(RTE.UncaughtException("cancelled", _), _) -> ()
    | other -> failtest $"expected cancelled, got {other}"
  }


let private waitResumesOnTheLoop =
  testTask "what a process waited for resumes on its scheduler's thread" {
    Gates.reset ()
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) = spawn s state "Builtin.testGateThreads(1)"
    let running = runOnThread s p
    waitFor "parked" (fun () ->
      match p.status with
      | Scheduler.Parked _ -> true
      | _ -> false)
    Gates.release 1L
    let! result = running
    match expectOk result "the process" with
    | RT.DTuple(RT.DInt64 before, RT.DInt64 after, []) ->
      Expect.equal after before "resumed on the thread it waited on"
    | other -> failtest $"expected two thread ids, got {other}"
  }

let private eventWakesAParkedProcess =
  testTask
    "an event taken while the loop drains its queue wakes the process it is for" {
    let state = executionStateFor pmPT false
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        state
        "(Stdlib.Host.await(Stdlib.Host.begin(), [ Stdlib.Host.EventSpec.Key ])).event"
    let running = runOnThread s p
    waitFor "parked" (fun () ->
      match p.status with
      | Scheduler.Parked _ -> true
      | _ -> false)
    // Behind a wake, so the key is taken from the queue while the loop drains it rather than
    // where it blocks.
    s.PushEvent HE.HostEvent.Wake
    s.PushEvent(HE.HostEvent.Key aKey)
    let! first = Task.WhenAny(running, Task.Delay giveUpAfter)
    if not (obj.ReferenceEquals(first, running)) then
      failtest "the process stayed parked after its key arrived"
    let! result = running
    match expectOk result "the key await" with
    | RT.DEnum(_, _, _, "Key", [ k ]) -> expectX k "the pushed key"
    | other -> failtest $"expected Key, got {other}"
  }

/// The watcher reads nothing: it says a descriptor has something, once, and the reader reads it.
let private watcherSaysWhenReadable =
  testTask
    "a wait on a descriptor is told once it has something to read, and nothing before" {
    use pipe =
      new System.IO.Pipes.AnonymousPipeServerStream(
        System.IO.Pipes.PipeDirection.Out
      )
    use reader =
      new System.IO.Pipes.AnonymousPipeClientStream(
        System.IO.Pipes.PipeDirection.In,
        pipe.ClientSafePipeHandle
      )
    let fd = int (reader.SafePipeHandle.DangerousGetHandle())
    let q = HE.Queue()
    HE.Shared.requestReadable q fd
    let anything (q : HE.Queue) =
      let mutable ev = HE.HostEvent.Wake
      q.TryTake(&ev)
    do! Task.Delay 100
    Expect.isFalse (anything q) "nothing before anything was written"
    pipe.Write([| 1uy |], 0, 1)
    pipe.Flush()
    let told = Task.Run(fun () -> q.Take())
    let! first = Task.WhenAny(told, Task.Delay giveUpAfter)
    if not (obj.ReferenceEquals(first, told)) then
      failtest "nothing said the descriptor was readable"
    Expect.equal told.Result (HE.HostEvent.Readable fd) "told which descriptor"
    Expect.equal (reader.ReadByte()) 1 "and the byte is still there to read"
  }

let private runHereResumesHere =
  testCase "runHere resumes what it awaits on the calling thread" (fun () ->
    let here = Thread.CurrentThread.ManagedThreadId
    let resumedOn =
      HE.runHere (fun () ->
        task {
          do! Task.Delay 5
          return Thread.CurrentThread.ManagedThreadId
        })
    Expect.equal resumedOn here "resumed on the calling thread")

let private nestedRunLandsTheOuterWait =
  testCase
    "a run inside another on one thread still lands what the outer one awaits"
    (fun () ->
      let answer =
        HE.runHere (fun () ->
          let outer =
            task {
              do! Task.Delay 20
              return 1
            }
          Task.FromResult(HE.runHere (fun () -> outer)))
      Expect.equal answer 1 "the inner run saw the outer wait land")


// -- Virtual clocks --

let private virtualSleepIsInstant =
  testTask
    "on a virtual clock an hour's sleep takes no time, and now moves by exactly that" {
    let state = onVirtualClock (executionStateFor pmPT false)
    let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
    let! (p : Scheduler.Process) =
      spawn
        s
        state
        """let before = Stdlib.DateTime.toMilliseconds(Stdlib.DateTime.now())
let _ = Stdlib.Cli.Posix.sleep(3600000.0)
(before, Stdlib.DateTime.toMilliseconds(Stdlib.DateTime.now()))"""
    let sw = System.Diagnostics.Stopwatch.StartNew()
    let! result = runOnThread s p
    let start = virtualStart.ToUnixTimeMilliseconds()
    Expect.equal
      (expectOk result "the sleeper")
      (RT.DTuple(RT.DInt64 start, RT.DInt64(start + 3_600_000L), []))
      "now starts where the clock does and moves by the hour slept"
    Expect.isLessThan sw.ElapsedMilliseconds 10_000L "and no real hour went by"
  }


/// Three processes waiting on time three ways: a sleep, a timer event, and an `awaitWithin`
/// that gives up. Each says when it woke, in virtual milliseconds.
let private wakeOrder =
  """let t0 = Stdlib.DateTime.toMilliseconds(Stdlib.DateTime.now())
let at = fun name -> Builtin.testTrace(name + " " + Stdlib.display(Stdlib.DateTime.toMilliseconds(Stdlib.DateTime.now()) - t0))
let a = Stdlib.Exec.spawn(fun () -> (let _ = Stdlib.Cli.Posix.sleep(30.0) in at("sleep")))
let b = Stdlib.Exec.spawn(fun () -> (let _ = (Stdlib.Host.await(Stdlib.Host.begin(), [ Stdlib.Host.EventSpec.Timer(10) ])).event in at("timer")))
let c = Stdlib.Exec.spawn(fun () -> (let slow = Stdlib.Exec.spawn(fun () -> Stdlib.Cli.Posix.sleep(1000.0)) in (let _ = Stdlib.Exec.awaitWithin(20, slow) in at("awaitWithin"))))
(Stdlib.Exec.await(a), Stdlib.Exec.await(b), Stdlib.Exec.await(c))"""

let private virtualWakesAreExact =
  testTask
    "on a virtual clock sleeps, timers and awaitWithin wake at their exact times, every run" {
    for run in 1..10 do
      Trace.take () |> ignore<List<string>>
      let state = onVirtualClock (executionStateFor pmPT false)
      let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
      let! (p : Scheduler.Process) = spawn s state wakeOrder
      let! result = runOnThread s p
      expectOk result "the program" |> ignore<RT.Dval>
      Expect.equal
        (Trace.take ())
        [ "timer 10"; "awaitWithin 20"; "sleep 30" ]
        $"run {run}: each woke at its own time, in deadline order"
  }


let private virtualHostOrderIsFixed =
  testTask
    "on a virtual clock host results are taken in spawn order, not landing order" {
    let answer (_ : int) (seen : Seen) =
      if seen.path = "/slow" then Thread.Sleep 150
      httpAnswer "200 OK" [] seen.path
    let code =
      """let post = fun path -> Stdlib.HttpClient.request("POST", "http://test.dlio.localhost:PORT" + path, [], Stdlib.Bytes.empty)
let slow = Stdlib.Exec.spawn(fun () -> (let _ = post("/slow") in Builtin.testTrace("slow")))
let fast = Stdlib.Exec.spawn(fun () -> (let _ = post("/fast") in Builtin.testTrace("fast")))
(Stdlib.Exec.await(slow), Stdlib.Exec.await(fast))"""
    let runOn (clock : RT.ExecutionState -> RT.ExecutionState) =
      task {
        Trace.take () |> ignore<List<string>>
        let listener =
          new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
        listener.Start()
        let port = (listener.LocalEndpoint :?> System.Net.IPEndPoint).Port
        let serving = scriptedServer listener (answer port)
        try
          let state = clock (executionStateFor pmPT false)
          let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
          let! (p : Scheduler.Process) =
            spawn s state (code.Replace("PORT", string port))
          let! result = runOnThread s p
          expectOk result "the program" |> ignore<RT.Dval>
          return Trace.take ()
        finally
          listener.Stop()
          serving.Wait(5000) |> ignore<bool>
      }
    let! fixedOrder = runOn onVirtualClock
    Expect.equal
      fixedOrder
      [ "slow"; "fast" ]
      "on a virtual clock the first spawned is"
  }


/// A host answer that is back before the process that asked could park (a working-directory
/// read answers in place) still waits for the ones asked before it. On a loaded machine an HTTP
/// answer is back that soon too, and it used to be taken at once, ahead of a slower one asked
/// first.
let private virtualHostAnswerBackAtOnceWaitsItsTurn =
  testTask "on a virtual clock a host answer back at once still waits its turn" {
    let answer (_ : int) (seen : Seen) =
      if seen.path = "/slow" then Thread.Sleep 50
      httpAnswer "200 OK" [] seen.path
    let code =
      """let slow = Stdlib.Exec.spawn(fun () -> (let _ = Stdlib.HttpClient.request("POST", "http://test.dlio.localhost:PORT/slow", [], Stdlib.Bytes.empty) in Builtin.testTrace("slow")))
let fast = Stdlib.Exec.spawn(fun () -> (let cwd = Stdlib.Cli.Dir.current() in Builtin.testTrace(if Stdlib.Result.isOk(cwd) then "fast" else "no cwd")))
(Stdlib.Exec.await(slow), Stdlib.Exec.await(fast))"""
    Trace.take () |> ignore<List<string>>
    let listener =
      new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> System.Net.IPEndPoint).Port
    let serving = scriptedServer listener (answer port)
    try
      let state = onVirtualClock (executionStateFor pmPT false)
      let s = Scheduler.Scheduler(Scheduler.defaultQuantum)
      let! (p : Scheduler.Process) =
        spawn s state (code.Replace("PORT", string port))
      let! result = runOnThread s p
      expectOk result "the program" |> ignore<RT.Dval>
      Expect.equal (Trace.take ()) [ "slow"; "fast" ] "the first spawned is first"
    finally
      listener.Stop()
      serving.Wait(5000) |> ignore<bool>
  }


// Sequenced: the tests share the process-wide trace, gates and key source in `LibTest` and
// `HostEvents`.
let tests =
  testSequenced (
    testList
      "scheduler"
      [ capturedEval
        resumedPrintsKeepTheirCapture
        interleaving
        budgetYields
        unkeptResultIsNotKept
        hostAwaitTimerOrKey
        watcherSaysWhenReadable
        syscallPollDoesNotBlock
        readLineDoesNotBlock
        accessIsPerProcess
        killWakesAParkedProcess
        editDoesNotReachAParkedProcess
        workersUseCores
        sharedStateAcrossWorkers
        psSeesTheWholeGroup
        traceCarriesProcessAndSeq
        readsRunAtOnce
        writesKeepOrder
        failedReadRaisesAtAwait
        callsDoNotWait
        failedReadRaisesInsideTheCallee
        containersHoldReads
        mapHoldsOneReadPerElement
        foldPushKeepsReadsInFlight
        lengthCountsReadsInFlight
        dictSetAndGetMoveARead
        zipShortestWaitsForTheHeadAlone
        dictSetWaitsForAReadKey
        destructuredParamParks
        recordFieldThroughShell
        wrongTypeRaisesAtRebuild
        moreHoldersOfReads
        nestedContainersHoldReads
        consWalksAListOfReads
        operatorsWaitForReads
        failedReadNamedFromNestedContainer
        unlookedReadInAContainerFailsTheRun
        landedListKnowsItsElementType
        filterAndFindFirstHoldTheirReads
        filterMapKeepsReadsInFlight
        sortByKeyedThroughShells
        sortByWaitsForTiesAlone
        streamMapCarriesReads
        unwrapHandsBackTheReadInside
        unwrapErrorShowsTheLandedValue
        readsHostCallIsNotTheProcesssWait
        writesParkOnTheirHostCall
        dictValueOfTheWrongTypeRaises
        unlookedReadFailsTheRunAtItsEnd
        viewWaitsForReadsAFailedRunLeft
        denialRaisesAtTheCall
        inflightBoundHolds
        spawnAwaitSelect
        spawnGoesToAnotherWorker
        writesOverlapOnlyWhenAsked
        drivenRunKeepsItsScheduler
        spawnTakesACapturedRead
        spawnedErrorReachesAwait
        execDoneAnswersAFinishedProcess
        execDoneWakesForAFinishInTheGap
        execDoneWatcherGoesWithItsWait
        httpGetIsARead
        whenReadyKeepsTheReadInFlight
        whenReadyRefusesAnEffectAfterTheFact
        whenReadyRefusesAnEffectOnALandedRead
        whenReadyOfAValueOnlyComputes
        whenReadyOfAValueAnswersAtOnce
        defaultStackKeepsGetsParallel
        responseMiddlewareKeepsGetsParallel
        getsPerHostAreCapped
        redirectsAreFollowed
        retriesWaitAndStop
        onResponseOnlyComputesOnAPost
        droppedStreamsAreClosed
        aBodyCutShortEndsWithAnError
        middlewareTimeoutReachesTheHost
        parkedInsideMapShowsTheLambda
        budgetYieldInsideMap
        errorInsideMapNamesTheLambda
        parkedInsideStreamMapShowsTheLambda
        transformAfterTheSourceWaits
        darkPolicyOrders
        parkedOnAHostOperation
        cancelLetsTheWaitLand
        childrenDieWithTheParent
        spawnedCountsReachTheSpawner
        countersAreExact
        forwarderPushesNoFrame
        awaitWithinTimesOut
        killCascadesHard
        killMidSliceThenPark
        killedParentPassesItsReason
        outOfStackIsARuntimeError
        capsEndARunaway
        byteCapEndsARunaway
        cancelCascadesSoftly
        cancelStopsAnEmptyLambdaMap
        cancelDuringOneLongCallIsNotOk
        registryListsAndForgets
        waitResumesOnTheLoop
        eventWakesAParkedProcess
        runHereResumesHere
        nestedRunLandsTheOuterWait
        virtualSleepIsInstant
        virtualWakesAreExact
        virtualHostOrderIsFixed
        virtualHostAnswerBackAtOnceWaitsItsTurn ]
  )
