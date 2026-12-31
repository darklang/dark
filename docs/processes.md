# Processes and the scheduler

A running computation is a value the runtime can step, park, resume and
inspect; one thread runs many of them, and a group of worker threads (one per
core) runs many more. Reads run concurrently on their own and writes keep
their order; `Exec.spawn`/`await` and `Exec.parallelMap` run writes, timeouts
and background work side by side. A trace is
a TRACE: one row, kept with the log of what it did to the world, suspended by
Ctrl-C, resumed or forked by replaying that log, and read back beside the code
that made it. A lambda a builtin applies is a frame on the process's own
stack; a builtin that needs the host names the operation and the loop performs
it. `dark docs processes` is the short, user-facing version of this document.

In one paragraph: a process is a `VMState` plus the `ExecutionState` it runs
under plus a status. A scheduler steps a process until it finishes, has to
wait for something, or spends its instruction budget. A waiting process is
parked on the task it waits for; when that completes, an event lands on the
scheduler's queue and the scheduler thread resumes the process. A preempted
process goes to the back of the line. Keys, timers and store changes arrive
on the same queue, so `readKey` parks instead of holding the thread. A
scheduler is one thread; a process spawned on a worker scheduler runs on
another core for its whole life, sharing nothing with its neighbours but the
state's concurrent caches.

---

## The three types it rests on

Three additions to `LibExecution/RuntimeTypes.fs`, worth reading first because every later
section assumes them.

**A VM carries a budget and what it is waiting on.**

```fsharp
type VMState =
  { ...
    /// Instructions left in this slice. -1 when nothing is scheduling this VM,
    /// and -1 never reaches zero, so an unscheduled run is never preempted.
    mutable budget : int64
    /// Reads handed out as promises and not settled yet.
    mutable pendingReads : ResizeArray<Promise>
    /// The host operation this VM is waiting on, so `ps` can name the wait.
    mutable hostInflight : Operation option }
```

**A value can be a read that has not landed.**

```fsharp
type Dval =
  | DInt64 of int64
  ...
  | DPromise of Promise

and Promise =
  { /// The read itself. Settling waits on this.
    Task : Task<Dval>
    /// The frame that made it, and the builtin that made it: what a failure is
    /// reported against, at the point someone looks at the value.
    frame : CallFrame
    fn : FQFnName }
```

A `DPromise` only ever sits at the top of a register, as a frame's result, or as a builtin's
return value, so no builtin body is ever handed one. Forcing one is `forceOperand`, and every
opcode that needs a real value goes through it.

**The tracer answers three questions**, not two: "record this call", "what is this call's
ordinal", and "what should this effectful call DO":

```fsharp
type Tracing =
  { ...
    /// A resume: the log's answer for this call, by (process, ordinal), checked against
    /// the builtin's name and arguments.
    replayEffect : int64 -> string -> Dval[] -> ReplayStep
    /// A view: the log's answer by (name, arguments), or `ValueNone` when the log
    /// cannot answer, in which case the view stops rather than performing anything.
    viewEffect : Option<string -> Dval[] -> ReplayStep voption>
    /// Which package functions a trace went through, name and hash, for `traces calls`.
    noteFunction : Hash -> unit }

and ReplayStep =
  /// Hand back the recorded value.
  | Serve of Dval
  /// Perform this one for real and go on replaying: a spawn, whose recorded
  /// result names a process that no longer exists, or an environment read,
  /// whose result was never stored.
  | PerformOnce
  /// The log has run out; this call and everything after it is live.
  | PerformOnwards
  /// The log has an answer here, for a different call: the resume stops.
  | Diverged of message : string
```

`viewEffect` is `None` on an ordinary run, so the cost on the hot path is one null test and
no allocation.

---

## What a process is

`LibExecution/Scheduler.fs`:

- `Process`: `vm`, `exeState`, `entry` (the function it was spawned on, or
  `EntryExpr`), `parent`, `started`, `status`, `instructionsTaken` (what its
  slices have spent of the budget, the `steps` column in `ps`), `slices` (how many times the
  budget was refilled), the completion F# callers await, and the park state.
- `Status`: `Runnable | Parked of Parked | Done | Failed of rte * stack`. A
  finished process leaves the table; `ps` keeps a summary of the last 64 to
  finish on each scheduler, and the answer is kept apart until an await takes it.
- `Parked`: what a parked process waits for, for `ps`. `OnHost op` (a host
  operation the loop is performing: a file read, an HTTP request, a process
  run), `OnBuiltin name` (a `sleep`, the script an `eval` runs),
  `OnPackageFn hash`, `OnLambda`, `OnRareOpcode` (the interpreter waiting on
  the store), `OnEvent specs` (a `Host.await`), `OnProcess id` (an
  `Exec.await`).

`VMState` is self-contained (its own frames, frame pool, caches); `budget` is
the one field the scheduler reads and writes.

## The step

`Interpreter.executeSync exeState vm : StepOutcome` is the scheduler's whole
view of the interpreter:

- `StepDone dv`: the root frame returned.
- `StepBudget`: the budget ran out with work left. Nothing is half done; the
  counter sits on the instruction that has not run.
- `StepAwait (wait, resume)`: something has to be waited for. `wait` is the
  builtin's or package call's task; `resume` writes its result into the frame's
  register (or, for a request made after the wait, pushes the callable's
  frame) and is run on the scheduler thread when the process's turn comes.
  For the rare opcodes and the deferred return-type check, `wait` is a task
  that advances the VM itself as it completes, and `resume` does nothing.

There is one loop. `executeSync` runs frames until something has to be waited
for and answers a `StepOutcome`; `awaitOf` turns the wait into `(wait,
resume)` at the bail site. `executeSync` is that loop; an unscheduled run
(`execute`: tests, a host running a function itself) is
`driveToEnd`, fifteen lines that await each `wait` in place and step again.
Its budget is negative, so it never sees `StepBudget`. A wait is decided
once, where it happens, and the scheduler and the plain run differ only in
who waits.

## The budget

`runSyncInstructions` counts `vm.budget` down by one per instruction and stops
at zero; `runFrame` reports that as `FrameBudget`. The default quantum is
10,000 instructions (`Scheduler.defaultQuantum`), refilled before every slice.
A negative budget means unlimited, which is what every VM nobody schedules runs
with. (A callable a builtin applies is a frame of the same VM, so it is
preempted like anything else.) The per-instruction check is within noise on
`interp-arith`, `interp-list` and `eval-listheavy` (`docs/perf/history.md`).

## The one rule

Only a process's own scheduler thread steps it. Everything else (the reader
thread, timer callbacks, the store poll, task continuations, other schedulers)
only posts to the queue. `Step` checks the thread id and raises if it is ever
wrong.

The one exception is documented at `StepOutcome`: a rare opcode's deferred
completion writes the VM it belongs to, on whatever thread completes it. The
process is parked meanwhile and nothing looks at its VM until the completion
has posted, so it is exclusive, not shared.

## The event queue and its sources

`LibExecution/HostEvents.fs`. One `Queue` per scheduler; one console and one
store per OS process, so the descriptor watcher and the store poll are
process-wide (`HostEvents.Shared`) and deliver to whichever queue asked:

- `Readable fd`, `Resized`: from the descriptor watcher thread, which polls the
  descriptors queues asked about and tells each once one has something to
  read, or the terminal was resized. It reads nothing: `Stdlib.Host.wait`
  reads the terminal itself and `Stdlib.Cli.Stdin.Input` decodes the bytes, so
  nothing eats keys meant for a `readLine` after a TUI has quit. It starts on
  the first such subscription, so a trace that never waits on a key never
  polls the console. Readiness nobody is waiting for is dropped; the next wait
  finds it again.
- `Key(Bytes)`: bytes the host read itself, pushed: a test pressing keys, or a
  browser tab's. Kept for the next `Key` subscriber when nobody is waiting.
- `Timer id`: a one-shot `System.Threading.Timer` armed per `Timer ms` spec,
  disposed when something else satisfies the subscription; a late fire posts
  an id nobody wants and is dropped.
- `StoreChanged`: a poll of `PRAGMA data_version` every `exec.storePollMs`
  (25 ms) on a connection of its own (the pragma answers per connection),
  posted to every queue watching. It carries nothing: which ops landed is
  Dark's question, answered by `LanguageTools.Live.poll` inside `Stdlib.Host.await`
  before the loop sees the event. Latched per process: a process that
  subscribes after a change it has not been told about is woken at once, so
  a change during a render is not lost.
- `Completed pid`: internal; the parked task finished.
- `ExecDone pid`: a process finished, well or badly, for Dark subscribers
  (`Exec.await` says how). Posted to the schedulers with a subscriber for it,
  which may not be the one that ran it; a subscription to a process already
  over, or forgotten, is answered at once.
- `Wake`: nothing to route; the loop, blocked with nothing runnable, looks
  again (a spawn from another thread, a `Stop`).

What a process awaits resumes on its scheduler's thread, between slices, not
on the pool: the loop is the thread's `SynchronizationContext`
(`HostEvents.Loop`). I/O starts off the loop (`Task.offLoop`, in `Host.perform`
and for the HTTP server's listener), so only what it answers lands there. A
continuation posted after the loop has left runs on the pool. The CLI's main
thread waits the same way (`HostEvents.runHere`) rather than blocking on a task.

The sources `LibExecution` cannot provide itself (stdin's lines, the store) are
installed by the host: `Stdin.fs` installs the stdin line reader, `Cli.fs` the store
version.

## `Host.await`, the contract

```
module Darklang.Stdlib.Host
type EventSpec = Key | Readable(fd: Int64) | Resized | StoreChanged | Timer(ms: Int64) | ExecDone(id: Uuid) | ...
type Event<'change> = Key(KeyRead) | Readable(fd: Int64) | StoreChanged('change) | Timer | ExecDone(id: Uuid) | ...
type Watch = { store: LanguageTools.Live.Watch; input: Cli.Stdin.Input.Pending }
type Awaited = { watch: Watch; event: Event<LanguageTools.Live.Change> }
let begin(): Watch
let await(watch: Watch, specs: List<EventSpec>): Awaited
let wait(input: Cli.Stdin.Input.Pending, specs: List<EventSpec>): (Event<Unit> * Cli.Stdin.Input.Pending)
```

Under the scheduler the calling process parks on the first spec to fire.
Outside one (a plain `execute`) it blocks the thread, polling. `wait` is the
wait itself, with nothing of the store in it, so it compiles: a `Key` on a
terminal is a wait for stdin to be readable (and for a resize), then a read,
so `Builtin.hostAwait` waits on descriptors, timers and processes and darkc can
do it as one poll. A `StoreChanged` from the runtime carries nothing; `await` asks
`LanguageTools.Live.poll` what landed since `watch` and hands the loop the
`Change` with the watch moved past it, and a move that carried no op (a config
write) is absorbed. The watch also carries bytes read but not yet decoded, so a
burst's leftover key is the next `Key`. Each loop keeps its own watch (from `begin()`) and passes the
returned one to its next `await`, so two loops in one process, such as a view
opened from the CLI, each see every change. A change the watch has not reported
is answered before parking. `Builtin.hostAwait` declares
`{Stdin; PackageRead}` statically, the union of what any spec could need.

`readKey(pending)` takes the bytes left from the last read and returns the key
with what is left after it; under the scheduler it parks on `[Key]` when there is
nothing left to decode.

## Cores: workers

A `Scheduler` is one loop on one thread. `Scheduler.Workers` is a group: the
root plus N more schedulers, each looping on a background thread of its own
(`dark-worker-<i>`), started the first time anything asks for them. N is
`exec.workers` in the store's config (`dark config set exec.workers 4`), or
one per core, which is the default nobody needs to set; `Cli.fs` reads it
into the run's `ExecutionState` (`exec.workers`), and the group takes its size
from the first state that asks for it. No environment variable shadows it.

- `root.SpawnOn(...)` spawns on the least loaded worker (fewest runnable or
  parked processes); the process runs there for its whole life. `Spawn`
  keeps it on the calling scheduler.
- `Await` is the process's completion task and works from anywhere. `ps` and
  `kill` from any scheduler in the group see and reach every process in it.
- The Http server's request handlers and `Exec.spawn` are what use the
  workers; the CLI's root and each `eval` expression stay on the root. A CLI
  run that never spawns on a worker never starts the threads.
- Four CPU-bound processes on four workers finish in about 0.6 of one
  thread's time, not 0.25: the interpreter allocates per value and the
  allocator's scaling is the ceiling, so the allocation work in
  `docs/perf/roadmap.md` is also the multi-core work (the numbers:
  `docs/perf/history.md`). The test bounds the ratio at 0.8.

## Entry points

- `Cli.fs` `main`: the entry function is the root process of a fresh scheduler
  that traces on the main thread until it finishes. (`dark --no-scheduler`, in
  `Cli.fs`, runs the function as a plain unscheduled `execute`; a bisect
  switch for whoever is asking whether an oddity is the scheduler's, not a
  setting.)
- `cliParseAndExecuteScript`: each expression is a child process of the CLI's,
  awaited in order. So a script budget-yields, a `readKey` in it parks, and
  `ps` lists it. Daemons are launched as `eval` and ride the same path.
- `execute` everywhere else, unchanged.

## What a process shares and what it owns

The audit of `ExecutionState`, field by field, for two processes on two
threads under one state. The short answer: the interpreter already ran on
many threads with one state (the Http server's handlers, the parallel test
suite), and the caches are concurrent for that, so a process copies almost
nothing.

Shared by reference, safe as is:

- `lambdaInstrCache`, `packageFnCallCache`: `ConcurrentDictionary`, keyed by
  a lambda's expression id and a package fn's content hash, holding immutable
  compiled data. Shared on purpose: a lambda created in one process is
  callable from another (an `eval` expression's lambda from an HTTP handler,
  say), which a copy-on-spawn would break. The one mutable inside,
  `PackageFnCallData.policy`, is a memo of an immutable record whose owner is
  compared by reference; two writers racing both write a correct answer.
- `Types.find`'s declaration cache: a `ConditionalWeakTable` of
  `ConcurrentDictionary`, per `Types` instance.
- `builtins`, `types`, `fns`, `values`, `blobs`, `program`, `access`,
  `packagePolicy`, `isBundledPackageFn`, `accountID`, `branchId`, the flags,
  `reportException`, `notify`: immutable, or functions over the package
  manager, whose own caches are content-keyed and concurrent.
- The SQLite connection: not on the state at all; every statement takes a
  pooled connection (`Pooling=true`), so there is nothing per thread to keep.

Shared, and written under a lock:

- `deniedRequests`, `permissionWarnings`: the host installs a list, runs the
  script, reads the list. A child's denial has to land in the parent's list,
  so they are shared and the two appends (`PermissionCheck.raiseDenial`,
  `recordPermissionViolation`) lock. Denials are rare; the lock is never hot.
- `test`: the package test context, shared with the test's child processes.

One process's own:

- `tracing`: the recorder keeps a call stack to pair frame entries with
  exits, and one stack cannot hold two processes' frames. At spawn the
  scheduler asks the parent's tracer for a per-process view
  (`Tracing.forProcess pid`, `Scheduler.stateForProcess`): the same event
  list, the process's own stack, and every event stamped with the process id
  and a `seq` across the whole trace. `noTracing` answers itself, so an
  untraced spawn copies nothing. See "Traces" below.
- `VMState`: never shared; that was already the rule.

So `stateForProcess` is one record copy when tracing is on and the parent's
state itself when it is off.

## Reads are concurrent

A call whose effects are all reads (a file, env, package or trace read; an
HTTP GET or HEAD with no body) that has to wait does not stop your program. You get its
result back at once, as a read still in flight, and it is waited for only
where the value is needed. Passing it to a Dark function, binding it,
returning it, or storing it in a list, record, tuple, enum, dict value or
closure does not wait. Every write (`print`, `File.write`, a POST)
runs when it is reached, in program order. So

```
let pages = List.map(urls, fun u -> HttpClient.get(u, []))  // every GET in flight, at once
Stdlib.printLine("fetching")                               // a write: runs now
let first = List.head(pages)                               // the first GET only
Cli.File.writeBytes(out, first.body)                  // in order
```

and a fold that pushes each response onto a list, a recursion that builds one,
or a map pairing each url with its response all have every read in flight
before the first is waited for.

Writes overlap only where you ask: `Exec.parallelMap(urls, fun u ->
HttpClient.post(u, [], body))`, or `Exec.spawn` then `Exec.await`, runs each in
a process of its own. Plain `List.map` runs them one after another, spread or
not, since a spread chunk refuses every write.

Where it waits, which a second implementation has to match, since the order
is observable (`let a = get bad` then `f a` runs `f`, prints included, and
raises where `f` first uses `a`):

- a builtin's arguments, except a closure passed to a function parameter, and
  a parameter the builtin declares `Param.moved`: one whose `'a` values it only
  moves, never looks at. A moved `'a` takes a read as it is, a moved `List<'a>`
  or `Dict<'a>` takes a container holding reads as it is (`List.length`,
  `List.prepend`, `Dict.set`'s value, `List.map`'s list), and the result is
  wrapped again along the return type. A moved body that does look looks
  through the shell and waits itself for what it cannot see: `unwrap` hands
  back the read inside a `Some` or `Ok` and lands anything else before it
  raises, and `List.sortBy` waits only for elements whose keys tie, since its
  tie-break compares them
- the callee of a call, unless it is a closure holding reads
- a trait method's arguments; `if`, `&&`, `||`, string interpolation, dict keys
- a `let` or `match` pattern, only where it looks at a value rather than
  binding a name: `[h, ...]` on a mapped list waits for the head alone
- `Stdlib.await(x)` (through the builtin `runtimeForce`), and the end of the run

`Stdlib.__whenReady(x, f)` (the builtin `runtimeWhenReady`) is the one way to
use a read's value without waiting for it. Over a read in flight, landed or not,
its call is a read too (`Interpreter.callReadsOnly`, decided by the argument's
shape so the answer does not change once the body has waited), and its body
waits for the read and applies `f` in a process of its own, as a spread chunk is
(`Spread.whenLanded`, `ComputeOnly.AndReadsInFlight`). That process may only
compute and make further reads that are handed back in flight (an HTTP GET): it
runs whenever the read lands, after the program has moved on, so any other
effect there would be out of order, and the chunk's refusal
(`EffectWhereOnlyComputing`) is what the read then fails with. A plain value
goes the same way, so `f` behaves the same whatever it is given.
`HttpClient.Middleware.onResponse` is built on it (`Scheduler.Tests`, "GETs
through onResponse"), and so is `HttpClient.sendRaw`, which follows a GET's
redirects and retries there.

How it works (`Interpreter.Promises`, `LibExecution.Pending`):

- A read call whose builtin answered a wait (`Pending.ofTask`) puts a `DPromise` in the
  register instead of parking (`Interpreter.callReadsOnly`: all-read effects
  (`Effects.readsOnly`), or an `httpSend` whose hop is a GET or HEAD with
  no body (`Effects.readsByMethod`), since `http` stays one word in the
  permission language). A read that finishes synchronously (most file
  reads in this tree) is never a promise.
- A value built around reads is itself a `DPromise` whose `Shell` is the value
  as built; its task lands as the value rebuilt by the same constructor, so a
  read of the wrong type for a record field raises where the record is waited
  for. So a value that is not a `DPromise` holds no read anywhere, and
  equality, dict keys, serialization and the builtin boundary still test only
  the top. A value whose reads have already landed is built plain.
- Waiting parks the frame with the counter on the instruction
  (`FrameAwaitForce`), as a builtin wait does. A failed read raises there with
  its own error and its call site below the stack, the read inside a container
  rather than the container. A read nothing waits for is waited for at the end
  of the run (`VMState.pendingReads`), and fails the run if it failed.
- That is the loop's wait (`Promises.settle`). A builtin waits through one
  other, `Interpreter.withValue`: a builtin's arguments
  (`landWhere`), a lambda's patterns (`landThenRequest`) and a builtin's
  continuations. It waits again when a read lands as another read, and raises
  a failed one the same way.
- A read's host operation is named as the body's first move. Once it has had
  to wait, the read looks at nothing on the VM, since the process has run on
  and whatever the VM holds is another builtin's (`performRequested`'s
  `owns`). So a read's continuation answers a value, never another request.
- `List.map` holds one read per element; `List.fold` passes its accumulator
  on as it is; a builtin's callback runs under the access the builtin was
  called with.
- At most `Promises.maxInflight` (256) reads in flight per OS process; past
  that a read is awaited in program order.
- Tracing records a builtin's result when it lands, and a frame's arguments as
  their values where they have landed.
- With nothing in flight: one type test per operand of the instructions that
  wait, and per argument of an `Apply`.

Measured in `Scheduler.Tests.fs`, the reads group.

## Computation spreads by itself

`List.map`, `filter`, `filterMap`, `indexedMap` and `map2Shortest`, the keys
of `List.sortBy` (the sort itself stays serial), the searches `List.any` and
`findFirst`, and `Dict.map` and `Dict.filter` decide for themselves whether to
spread across cores. Nobody writes anything for it. A list op starts serially,
as it always did, and after 2, 4, 8... elements it asks whether the rest is
worth spreading: the interpreted instructions the elements so far took, times
how many are left, against a crossover (`SpreadSettings.crossover`). Instructions
rather than time, so the decision, and what a run allocates, is the same on a
loaded box as on an idle one. The first element is not counted, since the
first call of a body is the one that loads what it calls. So the decision
depends on the body's cost as well as the count, and a short or cheap map
never spreads.

Each element also has to cost at least `minPerElement` (20)
instructions, so a one-operation body over a long collection stays serial.
Spread, such a body finishes sooner only when the op is little but the body,
and spends two to three times the CPU either way.

It can predict before it spreads, with `exec.spreadPredict on`; the shipped
default is off, which observes: try, and fall back on an effect. The A/B is in
`docs/perf/history.md`. Predicting, the callable is asked whether anything it
can reach would be refused in a chunk (`Interpreter.spreadRefuses`, below): the
lambda's own instructions and the values it closed over are walked at the call
(`Spread.predict`), and every package fn it reaches is answered by the
permission analysis over the store, by hash, memoised for the life of the
process (`LibDB.PackagePermissions.purity`). Not stored with the item: the
answer depends on this host's builtins, which a release can change. A trait
call nobody decided at save is pure when every implementation of that method
is. Predicted impure, the list runs serially and no chunk starts. Predicted
pure or unknown, it spreads.

What the prediction is for, honestly: it does not make pure code faster. A
pure body spreads the same either way. It saves the one wasted spread a
callable known to be impure would otherwise pay (about 15 ms and 2.2 MB over
1,024 elements, once per callable per process), and it makes the decision
knowable before the call. Its cost is the other side of that: a body that CAN
reach an effect but does not on this run, a print on an error say, is
predicted impure and runs serially where observing would have spread it.

A spread hands the rest out in contiguous chunks (`LibExecution/Spread.fs`),
none smaller than `minChunk` instructions of work and only as many as there
are idle workers to take them, two each. With no worker idle it stays serial,
so on `serve` a request spreads only into cores no other request is using.
Each chunk is a process running the same builtin serially over its stretch,
and the chunks are collected in input order. All nine ops run one loop
(`Spread.Walk`): an op says how to run one element, how its answers combine,
and which builtin a chunk runs.

Spreading may change only time and CPU. These hold, each with tests in
`Spread.Tests.fs`:

1. **The same results, effects and errors as a serial run.** A chunk
   computes and reads the package store. It runs with `computeOnly`, under
   which any other call that would take an effect ordinal, and the three
   `Exec.await*` (`Interpreter.spreadRefuses`), is refused before it does
   anything, even before the permission check, so no denial is recorded. A
   store read is made only when the policy already allows it, and never
   waits. The store's version (`PRAGMA data_version`) is read before a
   chunk's first read and again before each chunk is taken: a chunk that saw
   it move runs again here, so every chunk taken read one store, as a serial
   run reads it between two commits. Files, the environment and HTTP have no
   such version, so their reads stay refused. At the first chunk
   that did not finish, for any reason, the later ones are cancelled and the
   spreading process carries on serially from that chunk's first element:
   everything before it was pure, and from there on it IS a serial run. An
   effect happens in its place in the order, and an error is raised by the
   element that raises it serially, under the same frames. A chunk checks its
   callable's answers against the callback types the enclosing fns declared,
   as a serial run does. A search answers the first hit in input order, and
   nothing after it is seen. Every List and Dict test in the store is run
   forced to spread and with spreading off, and compared.
2. **The same decision on any load.** Whether the rest is worth spreading is
   counted in instructions, never time. How many cores it then gets depends on
   how many are idle.
3. **The same trace.** A recorded run spreads. Each chunk records apart
   (`Tracing.forChunk`): the recorder counts a chunk's loop passes and
   function calls on their own, and adds them to the trace when the chunk is
   taken, so the trace is a serial run's. A chunk that is not taken (after a
   hit, or one that runs again here) leaves nothing. Its store reads are
   logged apart and take the spreading process's ordinals when it is taken;
   while a run is resumed, a chunk does not read. What differs is time: a
   function's time in a chunk is that chunk's, added up across cores. A view
   stays serial, since it keeps every value of every pass.
4. **Limits give the same verdict.** A chunk is charged to its process only
   when it is taken, and less what applying its builtin cost, so a spread op
   charges exactly the instructions and builtin calls a serial run does,
   however the work was split and however many workers were idle. (A process
   is never charged for re-entering the frame a slice stopped in, so where its
   slices end does not move the count either.) So `exec.maxInstructions`
   counts what a serial run would; `exec.maxBytes` counts what the taken
   chunks allocated. A process over either stops when the chunk that took it
   there is taken. A chunk
   also has caps of its own, several times what the elements so far cost:
   past them it stops and its stretch runs here. That is a cost misjudged,
   not an effect, so the body is tried again next time.
5. **A stop stops every chunk.** A process asked to stop (Ctrl-C, `Exec.cancel`,
   `ps cancel`) while its chunks run answers the stop rather than falling
   back, and its chunks go with it.
6. **Bounded resources.** At most two chunks per idle worker, at most two per
   worker in flight across the whole process, each capped as above, and one
   level only: a map inside a chunk runs serially.

A callable that made a spread fall back is not spread again in that process
(`Process.spreadFellBack`); another process, a later request say, tries it
afresh. `groupBy`, `uniqueBy`, `maxBy` and `fold` stay serial, and so does
user-written recursion: `Exec.spawn` and `Exec.parallelMap` are the way to
ask for it.

`dark config set exec.spread off` turns it off, and `dark --no-spread
<command>` does for one command, like `--no-trace`. Knobs, for measuring:
`exec.spreadCrossover <instructions>` (0 spreads anything with two elements
left) and `exec.spreadMinChunk`, beside the other `exec.*` settings. And
`exec.spreadPredict on`, which makes a map skip code known to reach an effect
instead of trying it and falling back. Under telemetry, a `spread` event at exit
says how many spreads ran, fell back, and were predicted each way: the way to
tell a run that spread from one that matched serial without spreading.
`scripts/perf/workloads/probes/spread.dark` is the grid the defaults came
from.

## `Exec.spawn`, `await`, `awaitWithin`, `select`, `cancel`

`Exec.spawn(f)` starts `f ()` as a process of its own on a worker (the least
loaded), under the access the caller had at the spawn, like a closure, and
hands back a `Handle<'a>`; `Exec.await(h)` is the value it finished with, or
its error raised again with the child's frames kept below the caller's;
`Exec.awaitWithin(ms, h)` is `None` after `ms` milliseconds and leaves the
process running; `Exec.select(hs)` is the first to finish with its value.
`Exec.cancel(h)` asks it to stop (cancel and kill, and what reaches children:
the "`dark ps`" section). `spawn` carries the
`Concurrency` effect, which is information and not a permission: a spawned
process can do nothing the spawner could not. `Exec.parallelMap` is `spawn`
per element then `await` in order, and is the way to overlap writes. For
computation and reads it adds nothing: plain `List.map` spreads computation
by itself (above), in chunks rather than a process per element, and reads run
concurrently under it already.

From a trace nobody scheduled (a test's `execute`, an HTTP handler)
`spawn` uses a process-wide scheduler with workers of its own
(`Scheduler.CurrentOrShared`), started on first use, and `await` blocks that
thread on the completion as any builtin wait would.

## No host re-entry: a builtin asks, the interpreter applies

A builtin that takes a callable does not run it: it asks
(`Interpreter.requestApply`) and the interpreter pushes the callable's frame
on the process's own stack, so `ps` sees it, the budget preempts it, and a
read in it does not hold the .NET stack. (`Execution.executeApplicable`, a
nested VM on the host stack, remains for the callers in the Edges section.)

- The builtin's body calls `requestApply vm applicable arg moreArgs next` and
  returns what it returns (a placeholder). The interpreter, at the call site,
  sees the request (`VMState.pendingNext` and the three slots beside it: no
  record, so a chain of a thousand applications allocates nothing for them),
  pushes the callable's frame in the same VM from the calling frame, with
  `next` on it (`CallFrame.continuation`), and stops the drain as it would for
  any pushed frame. A builtin or package function passed as the callable is
  called through the ordinary paths and its result driven straight on.
- When that frame returns, its result does not go into the caller's register:
  `returnFromFrame` hands it to `next`, and `drive` looks at what `next`
  answered. A further request (the next element) pushes the next frame at
  once; a value ends the chain, into the register the `Apply` named, with the
  frame's counter moved past it, and `finish` records the builtin's result in
  the trace, since the builtin's own return was the placeholder; a wait (a
  `next` that awaits) parks the process on it (`FrameAwaitContinuation`) and
  drives on when it lands.
- `Interpreter.withValue` is for a continuation that has to look at the
  callable's result (a predicate, a key, a fold's accumulator): it waits for a
  read still in flight first. `List.map` and its kin
  carry the result along unlooked-at, so a read in a mapped lambda stays in
  flight and the list comes back as one promise. `filterMap` looks only at
  the case, through the shell, so `Some (get u)` keeps its read in flight.
- A request is usually the body's first move, and the call site sees it.
  A body that had to wait first (a stream pulling from the network, then
  applying its transform) may still ask: its wait lands where its result
  would have gone into the register, and that landing (`landBuiltin`, in
  all three loops) pushes the frame instead and picks up what records the
  chain's result from the VM (`pendingFinish`). Never for a read: its wait
  may land on another thread, mid-way through another builtin's chain, so a
  request on the VM then is that builtin's. A continuation may await and then
  request; that is `drive`'s ordinary path.
- The frame runs under the builtin's applying access narrowed by what the
  callable captured, exactly as `Apply` narrows a frame's. Errors inside the
  lambda propagate through the process's own frames, so the stack names the
  lambda without `nestedCallStack`.

The list builtins that take a callable: `List.map`, `indexedMap`,
`map2Shortest`, `fold`, `filter`, `filterMap`, `findFirst`, `any`, `sortBy`
(`Builtins.Pure/Libs/List.fs`), each with one continuation over two mutable
cells rather than a closure per element. `Dict`, `Option`, `Result` and
`String` take no callable in F# (they are Dark).

Streams (`Stream.unfold`, `map`, `filter`; `Builtins.Pure/Libs/Stream.fs`):
a stream is an immutable value, and a transform node holds its callable, not a
closure over it (`StreamImpl.Unfold/Mapped/Filtered`). A pull is a step machine
(`Stream.pull`): `Pulled` an element and the rest of the stream, `Apply` this
callable to this element and continue, or `Wait` on native IO and continue.
Native IO is read once per cell (`StreamCell`) and kept, so two processes
holding one stream see the same elements; the callables re-run for each. A
byte source (an HTTP body) is a `Stream<Bytes>`, one element per read. The pulling builtin (`next`, `toList`) drives it: an `Apply` is a `requestApply`, so the transform runs
as a frame of the pulling process and its answer handed back to the pull,
waited for first (`withValue`) where the node looks at it (`filter`,
`unfold`) and in flight where it does not (`map`), so a drained `map` of
reads is a list of reads. A `Wait` is waited
for, and a request after it is the landing case above. The builder's active access is folded into the
callable once, when the transform is built (`narrowedBy`), and the frame push
narrows the puller's access by it, as `Apply` narrows any frame's. So a
narrow producer's transform stays narrow under a wide consumer, and the
deferred-execution matrix in `PermissionsGate` still holds. F# code that
owns a native stream (the HTTP client's body, tests) pulls with
`Stream.readNext` (the element and the rest), which drives `Wait` and raises
on `Apply`: a stream that
runs Dark code is pulled from a Dark process.

Still through `Execution.executeApplicable`, on purpose: `Router.step` per
request in `HttpServer.fs` (a poll and at most one check, on the thread that
took the request, before the handler is spawned) and the `onListening`
callback.

Tests (`Scheduler.Tests.fs`, the frames group): a process parked inside
`List.map(xs, f)` or a stream transform shows the lambda's frame in `ps` and
resumes; a tight loop in a mapped lambda is preempted; an error in one names
the lambda's frame; a transform over a stream whose source waits on the host
before every element runs as a frame, scheduled and unscheduled. The cost is
within noise on the gate and the bench (`docs/perf/history.md`).

## Host operations are requests: a builtin names, the loop performs

A builtin that touches the OS names the operation (`Interpreter.requestHost
vm op next`) and the loop performs it; nothing is checked or awaited inside
the body (in `Builtins.Cli`: `File`,
`Directory`, `Environment`, `Execution`, `Posix`; in the HTTP client: the
guest request and the stream open):

- The body puts the `Host.Operation` and a continuation on the VM
  (`VMState.pendingHostOp`, `pendingHostNext`; no record, same as an apply
  request) and returns a placeholder. Right after the body returns,
  `invokeBuiltin` sees the request and performs it through the one checked
  boundary (`PermissionCheck.performHostWithAccess`, under the body's access),
  then hands the outcome to `next`; a continuation may name another operation,
  or ask for an apply, and is driven the same way (`performRequested`). The
  body itself is a value again: no builder, nothing awaited inside it.
- A synchronous operation (every file, directory, environment and libc call:
  microseconds, and a pool hop would cost more than the wait) completes on the
  spot and nothing parks. One that waits (an HTTP request; a process run or a
  round of process IO, which `Host.blocking` moves to the pool so a `sleep 10`
  in one process does not stall a scheduler's others) parks the process as any
  wait does, and the VM records the operation (`hostInflight`) so `ps` says
  `the host: process-run /bin/bash` rather than the builtin's name.
- A body that had to wait before it could name the operation (`File.write` of
  a persisted blob reads the bytes from the store first) names it from the
  continuation of that wait, and the landing performs it. Rare; the
  ephemeral-blob case, which is nearly every write, names it at once.
- Denials and rejections raise at the call: the check runs on the loop's
  thread, before anything is performed, under the same access the body ran
  with.

One OS-facing call still performs from inside the body, on purpose.
The HTTP server's bind is performed under the
child guest state's access, not the calling frame's, and `serve` then runs
its listener in the same body; the bind is synchronous, so nothing parks
there anyway.

The host boundary (`Host.perform`: resolve, check, execute, audit) is called
from one line in the loop for every OS-facing builtin. An operation is a value
the host answers, which is what lets `ps` name the wait.

## An HTTP request is a process

`serve` spawns each request's handler as a process on a worker, with the
server's process as its parent: `ps` shows it under the server with its own
frames, the budget can preempt it, a read inside it is a value in flight, and
a slow handler never holds up another (a request that sleeps 800 ms sits
beside three that answer at once; the batch takes one slow request, not four).
The handler's outcome is the response:

- It returns a `Http.Response`: that is the response.
- It raises: 500, the body says `The handler failed: <the error>`.
- It runs past the request timeout: the server cancels it (politely, so
  what it has on the host completes and its children stop with it) and
  answers 504, `The handler ran for more than N ms and was cancelled`. The
  limit is the store's `http.requestTimeoutMs`, read once when `serve`
  starts; 30 s unset; 0 means no limit.
- It is stopped from outside (`dark ps cancel`/`kill` on the request's
  process): 503, `The request was stopped: <reason>`.
- The router has no usable version (a live `serve` whose newest router
  fails its checks and has no last good one): 503, `Service Unavailable`.

A finished leaf process (a request, a spawned read) skips the group-wide
scan for children: `childCounts` says whether it ever had any. That scan
was most of a request's cost as a process.

## Traces

`trace_fn_calls` rows carry `process_id`, `seq` and `ord`
(`migrations/schema/00-initial-schema.sql`, defaulting to `''`, `0` and `-1`). `seq` is assigned
as calls complete, under the tracer's lock, across every process writing the
trace: all the rows in `seq` order are the interleaving. `ord` is an effectful
builtin call's ordinal among its process's effectful calls, taken when the
call is made (`Tracing.nextEffect`), so a read that lands late keeps its
place; one process's rows in `ord` order are its log, and what a replay keys
on. `Tracing.FnCall` in Dark carries `processId : Option<Uuid>` and `seq`. A
run nobody scheduled writes `''`.

Recording is on or off, and off is what a shipped binary does until somebody
asks (`TraceDetail.Off | On`). On, a trace keeps its own row -- what it was, what
it was given, what it answered, how long it took -- plus every impure call in
order, builtins with a non-empty `callEffects`, each with its arguments, its
result, its ordinal and its duration. That is the classic rule for what an
effect is, and it is the smallest log a trace can be resumed, forked or
previewed from, so there is no middle setting to pick: anything less than the
log is a row you can read and nothing you can do.

Two ways to ask for it, narrowest first, and the first beats the second:

- `dark --trace <command>`, or `--no-trace`, for one command.
- `trace.record` in the store's config, written by `dark traces record on` or
  `dark config set trace.record on`, for this instance until changed. The host
  reads it at startup (`TraceDetail.resolve`). A dev store starts with it on
  (`scripts/build/run-migrations`), so a clone records and a gate can assert on
  what a command did.

**Pure calls are not stored, at any setting.** Recording every frame and
lambda as well costs 300x the bytes (0.59 MB against 0.002 MB for the same ten
thousand calls) and buys one thing: a call tree for profiling. A night of
ordinary work with that on left 15.8 GB in `trace_fn_calls`. Nothing a person
does with a recorded trace needs it: the preview (`traces show`) re-runs the
pure code against the recorded impure answers, so a pure value is recomputed
rather than stored -- which is also why it follows an edit to a pure function,
and a stored value would not. Storing them for profiling is worth its own
feature, with its own switch and its own retention, rather than a third
setting here.

What that buys back, beyond the disk: the interpreter keeps its fast paths and
its per-frame bookkeeping stays off in a recorded trace, because nothing about a
frame is recorded (`skipTracing` is always true for the recorder). A trace is
a SEQUENCE of impure calls, not a tree of frames, so `parent_call_id`,
`lambda_expr_id` and `kind` are written flat.

The log is thin enough to leave on because retention keeps the tables
bounded: after a store, the oldest traces past `trace.keep` (200 unset) or
`trace.maxMb` (256 unset) go, counting each trace's input, logged calls and
captured blobs, except one a running, suspended or pinned run needs, and the
newest run of each of the 20 most recent entries.

Every logged result is kept in the trace's own `trace_blobs`, once per distinct
value, and its row's `result` is that value's hash. A type check reads the same
package items (`pmGet`) and gets the same small answers over
and over, so most rows of a heavy trace share a few values; and a replay serves
what the run got even after an item has left the store. A blob a trace captured (a request body,
a file's bytes) is kept in `trace_blobs` with the trace and goes when it goes.

Two kinds of secret are taken out before anything is written
(`Tracing.Redact`), and nothing else is.

HTTP credentials, on both sides: what HttpClient sent and got back, and a
served request with the response its handler gave. One rule decides, by name:
a header or query parameter whose name contains `auth`, `cookie`, `key`,
`token`, `secret`, `password`, `session` or `credential`, in any case, is
stored as `[redacted]`. That takes `Authorization`, `Proxy-Authorization`,
`Cookie`, `Set-Cookie`, `X-API-Key`, `X-Auth-Token` and `?access_token=`. The
`user:password@` of a URL goes the same way. An argument can be redacted
freely, since a replay serves results, not arguments; a response's headers and
a served request are replayed as stored, so a replay sees `[redacted]` where
the credential was.

An environment read's secret IS its result, so the result is not stored at
all, and a replay runs that one call again for real instead of serving a value
it does not have (`ReplayStep.PerformOnce`, decided by the builtin's name in
the row) and goes on replaying everything else. So a resumed trace reads the
environment of the machine resuming it, which is also the honest answer on
another machine.

Everything else the effects were given and returned is in the log as it is: a
key file's bytes a trace read, a request or response body, what a trace
printed. A secret you do not want on disk is one to keep out of an effect, or
run with `--no-trace`.

## What a trace is

One row (`LibDB.Traces`, the `traces` table): what was run (`eval`,
`run <file>`, `GET /path`), its input, its status (`running`, `done`,
`failed`, `suspended`, or `lost` for a run whose process died while it ran), whether it is pinned, and, for a fork, the trace and the
position it branched from. Its calls are `trace_fn_calls` under the same id.
`dark traces` lists them; `traces inspect|show|resume|fork|pin|rerun|delete`.
`Darklang.Tracing.Store` is the Dark side. It runs no SQL of its own: every read and
write of the trace tables is a `traces*` builtin over `LibDB.Traces`.

A CLI run's invocation is a row in `trace_cli_invocations`, under the trace's id:
whether it was an eval or a script, the source, and for a script its filename,
argument list and run switches. Recording and every replay mode read this same
row, and a fork copies it.
Arguments stay separate strings, so spaces, empty strings and flag-like values
survive without shell quoting or reconstruction from a display label.

It is plain columns rather than a stored `Tracing.ScriptOrEvalInput` value on
purpose: a stored Dval carries its package type's hash, which moves whenever the
type is edited, and every older row would stop decoding. The Dark value is built
from the row when Dark asks for it (`Trace.scriptOrEvalInput`).
`Trace.input` holds the source or request as a structured value.
`Tracing.Format.inputText` formats it for display.

A trace with no invocation, or one whose arguments do not decode, is refused for
replay rather than filled in with defaults: guessing could change the input. That includes traces recorded before the table existed. The
table's CHECKs refuse an incomplete row when it is written.
Host permission grants are never saved as part of the invocation; current policy
is checked again.

- Ctrl-C during a traced run: the CLI's handler cancels what the trace spawned
  and gives it a quarter of a second to land (`Cli.fs`,
  `stopChildrenPolitely`), stores the log as it stands, marks the trace
  suspended, prints the resume command and leaves
  (`installSuspendOnInterrupt`; `Traces.Foreground`). Cancelling first is
  what makes the log's end mean something: a child mid-write finishes the
  write and stops at its next turn, rather than being cut by process exit
  with half of it done and none of it logged. A TUI reading keys takes Ctrl-C
  as input and never gets here. A trace the suspend took out of the foreground
  stores nothing more if it goes on (a test's does; the CLI's has exited).
- `resume`: the same input through the ordinary `eval` or `run` path, under
  the trace's own id; the script runner sees a run with that id exists and
  replays it in place of a fresh tracer (`Tracing.createReplayTracer`). Every effectful call whose
  `(process, ordinal)` the log has is answered from it, and not performed: a
  replayed `printLine` is echoed dimmed, so the person resuming sees where
  the trace had got to without the world seeing it twice. Three kinds of call
  are not answered from the log:

  - A handle the old process owned and this one cannot have (an OS
    subprocess, an open HTTP stream) stops the resume at that step, naming
    it, and leaves the trace as it was (its status and its log).
  - `Exec.spawn` (and `cancel`, `kill`) is performed again:
    serving the old handle would name a process nothing answers to, so the
    resume really spawns, and the new child replays the recorded child's own
    rows through the matching below. A trace that spawned resumes like any
    other, children included.
  - An environment read has no result in the log (it is the secret that is
    kept out of it), so it is read again from the environment of the machine
    resuming the trace.

  Either of the last two performs the call and goes on replaying everything
  else (`ReplayStep.PerformOnce`; the set is `Tracing.Redact.performAgain`).

  Before any step is answered, the call is checked against the row: the same
  builtin, with the same arguments, compared as the recorder stores them
  (redacted, a blob by its hash). A package edit since the run can change what
  an effect is called with, and the log's answer then belongs to an effect this
  program is not making: a `httpPost` to staging answering one to prod, a write
  reported done that never happened. So the resume stops there
  (`ReplayStep.Diverged`), names the step and the arguments that differ, and
  leaves the run as it was, as it does at a handle. An edit that left the
  effects alone resumes as before. One consequence: an environment read is
  performed again on resume, so a value derived from it on another machine
  can change a later call's arguments, and that resume is refused rather than
  answered with the first machine's effects. A logged file read whose file has changed
  since the trace was recorded warns and continues on what it read then. The
  first ordinal a process asks for that the log lacks ends that process's
  replay for good, so nothing later in the log can be handed to it after a
  live call; from there the trace is live, still recording, and the stored
  trace ends up as the replayed prefix plus what ran after. The recorded
  process ids are the recorded trace's; a resumed trace's processes are matched
  to them in the order they first appear in the log, which is the order a
  script's expressions start in. A spawned child is the exception: it is
  matched through its parent, to the child the recorded spawn at the same
  step named in its handle. The log is in completion order, and a child on
  another core can finish its first call before its parent's spawn is
  logged, so first appearance would hand the parent the child's rows.
  A trace nobody scheduled (a plain `execute`, as in the test harness) records
  and replays under `Guid.Empty`, which is seeded directly and is NOT in the
  list the matching pops from: leaving it in hands the first spawned child
  the root's rows, and the child's own log is never reached.
- `fork`: a new trace with the same input, holding a copy of the parent's rows
  with `seq` below the position (the whole log with no `--at`), suspended;
  resume it and it diverges where the log ends. Cutting
  by `seq` can leave a process's later ordinals without earlier ones, which
  the rule above turns into "live from the first hole".
- Replay after a package edit: the input is re-parsed, so names resolve to
  the new code, and the effects come from the log: the new pure code runs
  against the old I/O. Live values (`docs/live.md`) are this, one call at a
  time.
- A builtin declared `Impure` with no effects (`cliTerminalSize`,
  `tracesRecording`, a stream pull) is logged and answered from the log
  like any other, unless it only orchestrates (applies a callable, awaits);
  `isLogged` in `Interpreter.fs` is the rule. Every pure builtin answers the
  same twice on the same inputs; Dark's dict is an ordered map, so enumeration is deterministic.
  `bigIntRandom`, which `Uuid.generate` draws from, declares `Random` and is in the log.

Tested in `packages/darklang/tests/cli/traceVerbs.dark`, through the CLI: record and
resume, fork at a position, replay after an edit, a spawn resuming with its child's own
log. In `CliTraceVerbs.Tests.fs`, where the log's rows or a seam are needed: suspend
mid-way and resume, retention (the count cap sparing a suspended trace, the byte cap
sparing the newest, the newest of each entry surviving the count cap), the echo and the
refusal.

## A trace's id

A plain random UUID, and `dark traces` prints the shortest prefix that tells the listed runs
apart: eight characters, unless two of the listed ids collide there.

Random, with no structure in front, because an id is something a person TYPES -- `traces
resume`, `traces inspect`, `traces fork` all take one -- and a short prefix has to be unique.
Anything ordered in front (a timestamp, say) makes two runs from the same moment agree for a
dozen characters and every short id ambiguous. Nothing needs order out of the id: SQLite sorts
by a column, and every listing orders by `timestamp` or `rowid`.

Not content-addressed, unlike an op id or a commit id, and deliberately. An id has to exist
when the trace STARTS, before there is a log to hash; and content-addressing pays when two
parties independently produce the same thing, which is true of an edit and false of a trace --
two runs of the same input an hour apart are different events. Syncing runs needs the id to
travel with the row, which it does, and a namespace two instances cannot collide in, which a
random UUID gives.

## Preview: looking at a trace

A resume takes a trace forward. A PREVIEW looks at one, and the difference is the whole design:
a preview never performs an effect.

`dark traces show <fn> [<run>]` replays a recorded trace with every effectful call answered
from that trace's log, collects the value of every expression on the way, and prints the
function you asked about with `// = value` beside each call. `dark traces calls <fn>` is the
list of traces to choose from.

This is classic's Preview (`classic-dark/backend/src/LibExecution/Interpreter.fs`, the
`realOrPreview = Preview` arms), with two things taken from it deliberately:

- **An impure call is answered or nothing happens.** Classic returned `DIncomplete` for a call
  the trace could not answer, and let it propagate; we have no such value, so the preview stops
  there and the view says which call stopped it. Pure code runs for real in both, because it is
  cheap and deterministic.
- **The key is `(name, arguments)`, not a position.** A resume keys on `(process, ordinal)`,
  which keeps order and tells two identical calls apart. A view cannot: add a call in the
  middle and every ordinal after it shifts, so an ordinal-keyed view would go blank from there.
  Classic keyed on `(fnname, id, hash)` for the same reason, and a name-and-arguments key still
  answers every call you did not touch. Each key holds a QUEUE and a lookup consumes one, so
  the n-th identical call gets the n-th recorded answer; last-write-wins served one
  `Uuid.generate ()` to every caller.

The pieces:

- `RT.Tracing.viewEffect`, consulted in `invokeBuiltin` before the ordinal replay. `None` on
  an ordinary run, so the cost there is one null test and no allocation.
- `Tracing.createViewTracer`: the lookup table, the value collector, and `forProcess`
  returning another view tracer -- the CLI spawns each expression as its own process, and
  handing back the default there would hand back a tracer that performs effects.
- `cliViewTrace`: one builtin that loads the log, replays, and hands back the values. No armed
  mode and no shared slot, so two views at once cannot take each other's log.
- Two ways in, because a trace has two shapes. An `eval` or a `run <file>` replays its source. A
  served request's input is a record, so the row carries `entry_hash`, the handler that served
  it, and the preview applies that handler to the recorded request.
- `trace_fns`: which functions a trace went through, name and hash, written while recording. Without it, "which runs went through this sub-router" is
  unanswerable, because a package call is never recorded. Each row also says how many times the
  trace called the function and how long it spent inside it (`calls`, `total_us`, `slowest_us`):
  a clock read and a dictionary write at each frame push and pop, timed from the outermost call
  so recursion is not counted once per level. A call answered without a frame (a forwarder to a
  builtin) is counted and has no time. `traces calls <fn>` shows both.

What a preview does not do: it does not write, it is not a trace, and it does not echo a logged
print (that echo belongs to a resume, where somebody is taking the trace forward).

**Everything that shows a value beside code comes through here.** `dark traces show` and the
the workspace's side panel both call `Live.Values.replay`, which is the
preview with the newest run that went through the function. There is no second mechanism; the
one that used to re-run a single function on its recorded arguments, and perform its effects
for real, is deleted (`docs/live.md`, "Live values").

## A trace on another machine

Not built, and deliberately not. A half-answer to "move a run" is worse than
none: a text bundle of the rows carries no code, no blobs and no argv, so it
moves the traces whose log happens to be self-contained and quietly goes live
early for the rest. The real version is part of a design for moving traces between
machines, and it should arrive with the rest of that rather than ahead of it.
## `dark ps`

`LanguageTools.Exec.list/inspect` and `Stdlib.Exec.stop` over `Builtin.execList/execInspect/execStop`
(`Builtins.Language/Libs/Exec.fs`; `Exec.cancel` is `stop` without `hard`, and
`ps kill` is `stop` with it); rendered by
`cli/ps.dark` as a tree, a process
under the one that spawned it. Rows are copies;
nothing hands Dark a reference into a running VM. A process on a worker is
snapshotted from another thread: its call stack is read best-effort (a frame
popped under the read comes back as no frames, never a fault). One group per
OS process, so `dark ps` from a shell is the CLI alone; from inside an `eval`
it is the CLI parked on `cliEvaluateExpression` plus the expression's process,
with `ps show` giving both call stacks.

Two ways to stop a process, one asymmetry: `cancel` (`Exec.cancel`, `ps
cancel`) lets what the process is doing on the host complete before it stops
at its next turn, while `kill` (`ps kill`) gives a parked process that turn
at once and abandons what it waited for, which is the escape hatch for a
process stuck in a call that never returns. Both set a reason the process
fails with ("cancelled", "killed from ps"); a wait on events
(`Host.await`, `readKey`) is cut by either, since nothing is in flight
there; a running process finishes its slice first, so a short program that
stops itself completes. Both reach the process's children, now and again
when it finishes (`Scheduler.Stop`, `StopChildrenOf`), as hard or as
politely as the parent's stop was. Tested: cancel lets a gate land, then
stops; children die with the parent; `awaitWithin` times out
and the child is cancelled after; a kill of a parent reaches a child stuck on
the host at once (`Scheduler.Tests.fs`, the cancellation group).

## Every Dark process on the machine

`dark ps` from any shell prints this instance's own processes first, then the
other Dark processes on the box: a `serve`, a daemon, another terminal's TUI.
Each CLI writes one file under
`<rundir>/run/ps/<pid>.json` at startup (pid, the title a system monitor
shows, the command line, the branch, when it started) and removes it at exit;
a reader drops any whose pid is gone, which is what survives a crash. The
registry is the outer ring, one row per OS process; what is inside another
process (its own Dark process tree) is its own, and no instance can read
another's. Reaching into a row is a signal: `ps cancel
<pid>` sends INT, the Ctrl-C path that suspends a traced run; `ps kill <pid>`
sends KILL. `ps --watch` repaints both tables every half second with a cursor
(`c`, `k`, Escape), and the workspace's processes browser lists the machine's
rows under its own.

What a daemon is, in these terms: one OS process whose root process is the daemon's
step loop; anything it spawns is a child in its own table. The registry
outlives the CLI that started the daemon, since the daemon writes its own row.
Nothing in the tree starts one today; the runner it would use is `cli/liveview/runner.dark`.

## The scheduling policy, in Dark

Which runnable process a scheduler steps next is round robin: the one that
has waited longest. That is F#, and the default. An expert setting, for
someone studying scheduling rather than using Dark: a store can name a Dark
function instead:

    dark config set exec.policy Darklang.LanguageTools.Exec.Policy.youngestFirst

`dark config unset exec.policy` goes back to round robin.

The function takes the runnable
processes of the scheduler that is asking, as `List<LanguageTools.Exec.Summary>`,
oldest first, and answers `Option<Uuid>`: the one to step, or `None` for no
preference. `LanguageTools.Exec.Policy` ships `roundRobin`, `youngestFirst` and
`leastRunFirst`; a policy of your own is any function of that shape.

What holds it honest:

- It is asked only when there is a choice, two or more runnable on the same
  scheduler, between slices. One process at a time never pays for it, and
  neither does a process alone on its worker.
- It runs on the scheduler's own thread, outside the scheduler's lock, as an
  unscheduled run of its own, untraced. It may call `Exec.list`. It should be
  quick and should not wait: the whole scheduler waits with it.
- An answer that names no runnable process, or a failure, counts as no
  preference for that turn, and the first failure is said once on stderr. A
  name that does not resolve is said at start and ignored.
- The scheduler still owns the budget and the parking: a policy chooses among
  the runnable, it cannot keep a process past its slice or wake a parked one.

Each scheduler asks for itself; with workers, that is per core.

## Replay, effect by effect

The rule is uniform: every call with a declared effect has its result in the execution's
log, and `dark traces resume` or `fork` hands the logged result back without
performing the effect, until the log runs out and the trace goes live. Below, "from the
log" means exactly that: the recorded result is handed back and the effect is not
performed again. "Re-perform" means do it again; "refuse" means the resume stops there
and says so.

| effect kind | what a resume does | why (and what goes wrong otherwise) |
|---|---|---|
| stdout, stderr writes | from the log; in a fresh terminal, echo the logged output dimmed (display, not a re-perform; off in the same terminal) | the world saw it once; silent serve leaves a person mid-conversation with no scrollback |
| readLine, readKey | from the log | the input was given once; re-asking blocks on a key already pressed |
| file read | from the log; warn if the file's mtime is newer than the log | the trace decided on those bytes; re-reading diverges silently |
| file write, append, delete, rename, chmod, mkdir, symlink | from the log | re-performing appends twice or deletes the wrong generation |
| directory list, stat, cwd, readlink | from the log | a snapshot the trace reasoned about |
| HTTP GET, HEAD | from the log | idempotent, but the response is what the trace acted on; re-fetching costs a call per resume and can diverge |
| HTTP POST, PUT, DELETE, PATCH | from the log | sent once; twice charges the card twice |
| HTTP stream open | from the log for the open; refuse past the first unlogged chunk | later chunks were never logged; serving blindly hangs, re-performing opens a second connection |
| process run, exec | from the log | output is logged; re-running is a second `rm` or deploy |
| process spawn | performed again; the new child replays the recorded child's rows | a recorded result names a process that no longer exists |
| `Exec.awaitWithin`, `Exec.select` | performed again, with the outcome from the log: a wait that ran out runs out at once, one that saw the process finish waits for it, a select waits for the process that won | the processes' sleeps return at once, so the race would come out another way |
| process IO, terminate | from the log; refuse past a handle that was alive at suspend | the subprocess died with the old trace; nothing to serve |
| environment read | performed again; the value is never stored | it is the secret kept out of the log, so a resume reads the resuming machine's environment |
| environment write, chdir | from the log, then re-apply to the resuming process before going live | the live suffix assumes the env the old process set |
| clock | from the log | time must not jump backwards then forwards inside one trace |
| random | from the log | a fork that re-rolls is not a fork |
| sleep, timers | from the log, returning at once | the wait already happened |
| package store read | from the log | replay-after-an-edit depends on it: prefix on the old results, live suffix on the current store |
| package store write | from the log | landing an op twice is a duplicate or a conflict |
| permission prompt | not logged; re-checked every call, never replayed | a fork must not inherit an approval nobody gave it |
| trace read, write | from the log; the live suffix records itself | a trace write during replay would write into the log being replayed |
| native (FFI) | refuse unless declared pure | nothing is known about what it did |

The principle that falls out: reads are answered from the log; writes are never
re-performed; non-deterministic sources (clock, random, input) are answered from it so a
resume and a fork see the same past; and the trace's own process state that died with the
old process (cwd, env it set, spawned subprocess handles, open streams) is the
exception: re-apply what can be re-applied, refuse to cross what cannot.

---

## Edges

What is deliberately not here, and where the seams are:

- A policy chooses which runnable process to step, not where a spawn lands:
  `Exec.spawn` goes to the least loaded worker, in F#.
- A resume matches recorded processes to new ones by start order; a trace that
  spawned from Dark may not line up. `resume` is the CLI's, since it runs the
  input through the CLI's own paths; `Exec.fork` from Dark exists.
- `ps show` says how many reads a process has in flight, not which, and shows
  the call stack, not registers.
- A builtin answers a `Dval`. One that really waits (a timer, a process, a
  nested run, a stream from the network) starts a task and answers
  `Pending.ofTask` of it; the interpreter takes that where the builtin
  returns. Store reads are plain calls: SQLite has no asynchronous I/O, so
  `LibDB` answers on the calling thread.
- `sleep` parks on its timer task, not on a `Timer` event; `ps` says `sleep`.
- `Event.ExecDone` carries only the id (a Dark enum cannot hold an untyped
  value); `Exec.await` is how a value comes back.
- Traces moved to another machine are files; a route that serves them would be its own
  change.
- The host's answer comes back through the task the loop parks on (the scheduler's
  `Completed` post), not as a `Response` event of its own. If a `Response` event is ever
  wanted (a remote host), `performRequested` is the one place to change.
- The HTTP
  server's bind performs inline under the child guest's access (`HttpServer.fs`).
- `Exec.awaitWithin` uses `Task.Delay` with a cancellation source, not the queue's
  `Timer` event; same effect, one less path through the scheduler.
- A cancel of a process parked on a task that never completes waits forever; that is
  what `ps kill` is for, said in the ps help. A stop reason is a string on the process
  ("cancelled", "killed from ps", "its parent finished") and the awaiter sees it as
  an `UncaughtException` with that message.
- `ps` shows the tree from the `parent` field; a process whose parent has been forgotten
  (the finished-process cap, 64 per scheduler) becomes a root.
- `Effects.readsOnly` is a name table with one entry. If a second builtin needs it, that
  is the moment to consider a real `HttpRead` effect and what it costs the policy
  language.
- The stdin line reader thread has not been checked on Windows.

---

## Working on this

Where things are and what bites, for whoever changes the scheduler or the live side next. The
rest of this file is what the system does; this section is how to move around in it.

### Where the bodies are

- `LibExecution/Scheduler.fs`: `Process` (the record; `stopReason`/`stopHard`
  are the cancellation state), `Scheduler.Step` (the one place a VM is stepped; the
  thread check is there), `Finish` (also the parent-to-children cascade),
  `Stop`/`Cancel`/`Kill`/`StopChildrenOf`, `Describe` (what `ps` says a parked process
  waits on: `hostInflight` first, then the instruction under the counter), `Dispatch`
  (events to processes), `Workers` (the group: root plus one scheduler per worker
  thread; `SpawnOn` picks the least loaded), `CurrentOrShared` (the process-wide
  scheduler a trace nobody scheduled uses). `Scheduler.Current`/`CurrentProcess` are
  `AsyncLocal`s: a fresh thread sees `None` and takes the no-scheduler path.
- `LibExecution/HostEvents.fs`: the queue (`Queue.Post`/`Take`/`ArmTimer`), the sources
  (`sources.readStdin`/`storeVersion`, installed from `Cli/Cli.fs` and
  `Builtins.Cli/Libs/Stdin.fs`), `Shared.requestReadable`/`watchStore` (one descriptor
  watcher and one store poll per OS process, demand-driven).
- `LibExecution/Interpreter.fs`: `executeSync` is the loop, `awaitOf` turns a bail into
  a `StepOutcome`, `driveToEnd` is the unscheduled run; `invokeBuiltin` (the effect
  check, the replay lookup, `performRequested` for host requests, the read deferral
  through `Promises.tryMake`, `finishBuiltin`);
  `requestApply`/`beginRequest`/`drive`/`landBuiltin` are the apply-request protocol (a
  builtin asks the loop to apply a callable as a frame);
  `requestHost`/`performRequested` are the host-request protocol (a builtin names a
  `Host.Operation`, the loop performs it under `vm.activeAccess` and drives the
  continuation). `Promises` (`maxInflight`, `settle`) is the read-in-flight machinery.
  The budget is `vm.budget`, counted down in `runSyncInstructions`.
- `LibExecution/Effects.fs`: `isRead` (which effects overlap), `readsOnly` and
  `readsByMethod` (the per-call exception: an `httpSend` GET or HEAD), `isScoped` (which effects are checked by the
  body's exact request rather than the ambient gate).
- `LibExecution/Host/Host.fs`: `perform` (resolve, check, execute, audit), `blocking` (a
  process run or process IO goes to the pool so the scheduler thread is free); only the
  HTTP arms are asynchronous, every file and libc call completes on the calling thread.
- `LibDB/Tracing.fs` (`traceEffects`, `nextEffect`, `replayEffect`,
  `createReplayTracer`) and `LibDB/Traces.fs` (`Replay.load`): the effect-only log
  and the replay `dark traces resume` uses; `Builtins.CliHost/Libs/Cli.fs` is where
  the CLI loads it for a run under an existing trace's id.
- `Builtins.Language/Libs/Exec.fs`: the ps and Exec builtins (`execList`, `execInspect`,
  `execSpawn`, `execAwait`, `execAwaitWithin`, `execSelect`,
  `execStop`), `summaryToDT`/`parkedToDT` (the RT-to-Dark mirror of
  `ProcessSummary`), and the policy chooser (the Dark policy called from the F# loop).
- Dark: `stdlib/exec.dark` (the user surface), `languageTools/exec.dark` (`ParkedOn`/`Summary`),
  `stdlib/await.dark` (`Stdlib.await`), `languageTools/execPolicy.dark`,
  `stdlib/hostAwait.dark`, `cli/ps.dark` (`treeRows` is the tree; the workspace's
  processes browser in `cli/workspace/loaders.dark` lists the same processes).
- `Cli/Cli.fs`: `main` through the scheduler,
  `workerCount`/`installPolicy`, the store-version source on `Host.Config`, the Ctrl-C
  suspend, `--no-scheduler`.

Where live meets the scheduler, for whoever changes one side and has to walk the other:
`Stdlib.Host.await` and its `EventSpec`/`Event` types (`stdlib/hostAwait.dark`), the host
loop in `cli/liveview/host.dark` and the workspace's loop in `cli/loop.dark`; the store version
source `Host.Config.storeVersion`, set in `Cli/Cli.fs` to
`LibDB.Caching.storeVersion`; `Scheduler.SpawnApply` and `AwaitWithin` in `HttpServer.fs`; the
test harness's `loopDriver`/`stepOn`/`pushKey`/`pushTick` over `Scheduler.PushEvent`;
`cli/ps.dark` and the workspace's processes browser over `Exec.list`/`inspect`/`cancel`; live
values (`noteValue` and `storeExprResult` in `Interpreter.fs`, `DebugSymbols` in
`RuntimeTypes.fs`, `Tracing.createViewTracer`); and `Cli/Cli.fs`, where main-through-the-scheduler sits beside
`--no-scheduler`.

### Rules that bite

- Only a process's own scheduler thread steps it; everything else posts to its queue.
  `Step` raises if the thread is wrong. A task continuation that touches a VM is the race
  you will never reproduce on purpose.
- A `PackageRefs` change (a type F# reads by hash: `LanguageTools.Exec.*`, the
  `Stdlib.HttpClient` fns) means: build (the hashes file regenerates; if the CLI dies
  with "hash not found", empty `backend/src/LibExecution/package-ref-hashes.txt` and
  build again), then `scripts/run-local-exec export-seed rundir/seed.db` before any
  `--optimize` build, or the published build refuses with "cannot produce this binary's
  package refs". This happened on nearly every landing.
- Inside the source tree every binary, saved perf snapshots included, reads the current
  `package-ref-hashes.txt` (`PackageRefs.loadHashes` prefers the source tree over the
  embedded copy). So after a `PackageRefs` change an older saved binary cannot run on
  its own fixture: it looks up new hashes in an old store. Not fixed. Workaround used:
  run both arms on the new fixture when the workloads do not touch the changed type; the
  real fix is for `bench bin save` to pin the hashes file beside the snapshot and for
  `run_once` to point the binary at it.
- `scripts/perf/bench` restores "the dev store" at the end of an `ab`, which is whatever
  `rundir/data.db` was when it started. If you copied a fixture over `data.db` by hand
  first, that is what it puts back, and the next `gate` run dies with a hash error. Keep
  a copy of `data.db` in `rundir/discard/` before hand experiments.
- Dark embedded in F# tests (`Scheduler.Tests.fs`): a multi-statement program with a
  self-recursive nested fn needs the parenthesised, indented form; a program with `let`s
  and no nested fn needs the column-zero form (`let h = ...` on its own line, the
  expression on the next); mixing them gives `VariableNotFound`. The closing triple
  quote goes on its own line when the program ends in a string literal. Test states are
  allow-all: `executionStateFor pmPT false Map.empty`.
- Prelude shadows `List.find` to return an `Option`; `| null ->` does not compile
  against a DU (use `obj.ReferenceEquals`); a member that calls another member needs
  `this.`, not `_.`.
- `Builtin.Tests` enforces one Dark wrapper per builtin. `Exec.stop` is `execStop`'s one
  wrapper; `Exec.cancel` and `ps cancel`/`ps kill` go through it. A handle is built from an
  id as `Stdlib.Exec.Handle { id = ... }`.
- A process run (`Stdlib.Cli.execute`) parks now (`Host.blocking`); a file or libc call
  never does. A test process that parks on the host: run `sleep 1`; one that parks
  forever: `Builtin.testGateWait(n)`, released by `Gates.release n` from F#.
- `exec.maxInflight` is a `mutable` in `Interpreter.Promises`, not a config key, because one
  test lowers it to 2 to see the bound hold.
- Two traps under the perf gate, both in `docs/perf/history.md`: a `scripts/dev/build
  --optimize` binary reads about 0.3 MB higher than CI's
  `scripts/build/build-release-cli-exes.sh`, and a store that has just run the suite reads
  another 2.5% high. Build with the CI script and `reload-packages` before trusting a
  published number.
- Never wait on a suite with a `pgrep -f` that matches itself; run it in the foreground
  or wait on the `Tests` pid. Two suites in one clone destroy each other.

### Tests, and which are slow

- `scripts/dev/build --optimize --test` is the full published suite, about 5m45s. It needs
  the seed export first after a `PackageRefs` change.
- Groups worth knowing (`./scripts/run-fsharp-tests --filter <group>`, seconds after
  the reload): `tests/scheduler` (about 10 s, `testSequenced` because gates, trace and
  the fake key source are process-wide), `tests/LibExecution` (the stdlib testfiles,
  about 40 s), `tests/HttpClient` (4 s), `tests/CliWorkspace` (16 s, the workspace and
  live), `tests/builtin` (the one-wrapper rule),
  `tests/Interpreter/PermissionsGate`, `tests/permissions`, `tests/PermissionEscape`,
  `tests/bytes`. `--groups` lists everything with counts.
- Test-only builtins in `TestUtils/LibTest.fs`: `testGateWait n`, `testTrace s`,
  `testRead n`; `Gates.release`/`reset`, `Trace.take` from F#.
