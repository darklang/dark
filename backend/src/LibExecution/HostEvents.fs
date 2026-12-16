/// The event queue a scheduler feeds its processes from, and the sources that post to it.
///
/// One queue per scheduler. Everything that happens outside a process (a key pressed, a timer
/// firing, the store changing, a parked await completing) becomes a `HostEvent` on this queue,
/// and the scheduler thread is the only consumer. Sources post from wherever they run: the stdin
/// reader thread, `System.Threading.Timer` callbacks, the store poll, thread-pool continuations.
/// None of them ever touch a VM; that is the whole discipline (`docs/processes.md`).
///
/// Several schedulers can live in one OS process (the CLI's root scheduler and its workers, one
/// per core), and there is still one console and one store. So the reader thread and the store
/// poll are process-wide, below, and deliver to whichever queue asked: a key goes to the queue
/// that requested it, a store change to every queue watching.
///
/// This module is the queues and the sources only. It has no idea what a process is.
/// `Scheduler.fs` owns subscriptions (which process wants which event) and matching.
module LibExecution.HostEvents

open System.Collections.Concurrent
open System.Threading

open Prelude

module RT = RuntimeTypes

type ProcessId = System.Guid

type TimerId = int64

/// What a process can wait for: `Stdlib.Host.EventSpec`, as F#.
type EventSpec =
  /// The next input typed at the terminal.
  | Key
  /// Input typed at the terminal within this many milliseconds, or nothing. Only the builtin
  /// that reads the rest of a burst asks for it.
  | KeyWithin of ms : int
  /// The package store changed (any op landed, in this instance or pulled).
  | StoreChanged
  /// Fires once, after this many milliseconds.
  | Timer of ms : int64
  /// A process finished.
  | ExecDone of ProcessId
  /// The next line of stdin, without its line ending.
  | StdinLine
  /// The next this-many BYTES of stdin, as text (a `Content-Length` body).
  | StdinBytes of bytes : int

module EventSpec =
  let isKey (spec : EventSpec) : bool =
    match spec with
    | Key
    | KeyWithin _ -> true
    | _ -> false

/// What one read of stdin asked for. Lines and byte counts come off the same reader in the order
/// they were asked for, so a wait that something else beat leaves its read outstanding, and the
/// next stdin wait has to ask for the same thing (`StdinReader`).
type StdinRequest =
  | Line
  | Bytes of int

module StdinRequest =
  /// For messages. Not `%A`, which a release build cannot run properly.
  let describe (request : StdinRequest) : string =
    match request with
    | Line -> "a line"
    | Bytes n -> $"{n} bytes"

/// What one read of stdin came back with: the text, `None` at end of input, or an error that
/// means the stream is out of step (a byte count that ends inside a character, input that ends
/// partway through a body).
type StdinResult = Result<Option<string>, string>

/// One read of the terminal (`sources.readInput`).
type InputRead =
  /// The bytes typed.
  | Typed of byte[]
  /// The window was resized while the read waited.
  | Resized
  /// Nothing arrived in time.
  | Nothing

/// What arrives on the queue.
type HostEvent =
  /// Bytes typed at the terminal, undecoded: Dark (`Stdlib.Cli.Stdin.Input`) makes keys of them.
  /// Empty for a resize, or for a `KeyWithin` that ran out.
  | Key of bytes : byte[]
  /// The store's data version moved. Carries nothing: which ops landed is Dark's question,
  /// answered by `Stdlib.Host.await` before the loop sees the event.
  | StoreChanged
  /// A timer registered by a subscription fired.
  | Timer of TimerId
  /// The task a process was parked on finished (well or badly). Internal: the scheduler resumes
  /// the process on its own thread.
  | Completed of ProcessId
  /// A process finished, well or badly. For Dark subscribers (`ExecDone id`), who ask
  /// `Exec.await` how; F# callers await the process directly. Posted to the schedulers with a
  /// subscriber for it (`Scheduler.Finish`), which may not be the one that ran it.
  | ExecDone of ProcessId
  /// One read of stdin, answering the request it names.
  | Stdin of StdinRequest * StdinResult
  /// Nothing to route: a process became runnable from outside the loop (a spawn from another
  /// thread), or the loop was asked to stop, and the loop, blocked on the queue with nothing
  /// runnable, has to look again.
  | Wake


/// A source of one kind of event, installed by the host that has it.
///
/// `LibExecution` can read neither the console nor the store, so the host (the CLI's `main`)
/// installs what it has, once per OS process. A queue without a source for some spec still works:
/// a process parked on it waits forever, exactly as a blocking read with nobody typing would.
type Sources =
  // Mutable fields: the host installs these after this module has loaded, and tests swap them.
  {
    /// Wait up to this many ms for input at the terminal and read what is there; with `true`, a
    /// resize ends the wait too. `None` when stdin is not a terminal (the reader thread then never
    /// starts).
    mutable readInput : Option<int -> bool -> InputRead>
    /// Block until one line, or one byte count, of stdin has been read. Called only from the
    /// stdin reader thread, so two reads never interleave.
    mutable readStdin : Option<StdinRequest -> StdinResult>
  }

let sources : Sources = { readInput = None; readStdin = None }


/// One scheduler's queue, plus the one-shot timers it arms.
type Queue() =
  let events = new BlockingCollection<HostEvent>(new ConcurrentQueue<HostEvent>())

  /// A queue outlives its scheduler's loop: a late source posting after `Stop` reaches
  /// nobody, and that is fine.
  member _.Post(ev : HostEvent) : unit = events.Add ev

  /// Take the next event, blocking until there is one.
  member _.Take() : HostEvent = events.Take()

  member _.TryTake(ev : byref<HostEvent>) : bool = events.TryTake(&ev)

  /// Arm a one-shot timer that posts `Timer id` after `ms`. The returned disposable cancels it; a
  /// timer that fires after its subscription was satisfied by something else posts an id nobody
  /// wants any more, and the scheduler drops it.
  member this.ArmTimer(id : TimerId, ms : int64) : System.IDisposable =
    let ms = max 0L ms
    // One-shot, so a timer that has fired holds nothing; its subscription disposes it either way.
    new Timer(
      (fun _ -> this.Post(HostEvent.Timer id)),
      null,
      ms,
      int64 Timeout.Infinite
    )
    :> System.IDisposable



/// A thread's event loop, as the `SynchronizationContext` its awaits resume on: what a process
/// waited for lands back on its scheduler's thread, never on the pool. One per thread: a
/// scheduler run inside another on the same thread (a builtin running a function to the end)
/// shares it, so what the outer one waited for still lands while the inner one runs. `wake`
/// rouses whichever run is innermost. Once closed, a late continuation runs on the pool, so a
/// read still in flight when its run ends still lands.
type Loop private (outer : SynchronizationContext, firstWake : unit -> unit) =
  inherit SynchronizationContext()
  let posted = ConcurrentQueue<struct (SendOrPostCallback * obj)>()
  let gate = obj ()
  let mutable wake = firstWake
  let mutable closed = false

  let onPool (d : SendOrPostCallback) (state : obj) =
    ThreadPool.UnsafeQueueUserWorkItem((fun s -> d.Invoke s), state) |> ignore<bool>

  let drain (run : SendOrPostCallback -> obj -> unit) =
    let mutable next = Unchecked.defaultof<struct (SendOrPostCallback * obj)>
    while posted.TryDequeue(&next) do
      let struct (d, state) = next
      run d state

  override _.Post(d : SendOrPostCallback, state : obj) =
    let rouse =
      lock gate (fun () ->
        if closed then
          ValueNone
        else
          posted.Enqueue(struct (d, state))
          ValueSome wake)
    match rouse with
    | ValueSome rouse -> rouse ()
    | ValueNone -> onPool d state

  override this.CreateCopy() = this

  /// Run what has been posted so far, on the loop's thread.
  member _.RunPosted() : unit = drain (fun d state -> d.Invoke state)

  /// The calling thread's loop, made if it has none, with `wake` rousing this run. Answers how
  /// to leave: the run outside gets its wake back, or, for the outermost, the loop closes and
  /// whatever is still posted goes to the pool.
  static member Enter(wake : unit -> unit) : struct (Loop * (unit -> unit)) =
    match SynchronizationContext.Current with
    | :? Loop as loop ->
      let outerWake = lock loop.Gate (fun () -> loop.SwapWake wake)
      let leave () =
        lock loop.Gate (fun () -> loop.SwapWake outerWake) |> ignore<unit -> unit>
        if not loop.IsEmpty then outerWake ()
      struct (loop, leave)
    | outer ->
      let loop = new Loop(outer, wake)
      SynchronizationContext.SetSynchronizationContext loop
      struct (loop, loop.Close)

  member private _.Gate = gate
  member private _.IsEmpty = posted.IsEmpty

  member private _.SwapWake(next : unit -> unit) : unit -> unit =
    let previous = wake
    wake <- next
    previous

  member private _.Close() : unit =
    SynchronizationContext.SetSynchronizationContext outer
    lock gate (fun () -> closed <- true)
    drain onPool

/// What `start` answers, with this thread as the loop its awaits come back to. For a thread
/// with nothing else to do (the CLI's main), instead of blocking on the task.
let runHere (start : unit -> System.Threading.Tasks.Task<'a>) : 'a =
  let queue = Queue()
  let struct (loop, leave) = Loop.Enter(fun () -> queue.Post HostEvent.Wake)
  try
    let t = start ()
    t.ContinueWith(
      (fun (_ : System.Threading.Tasks.Task<'a>) -> queue.Post HostEvent.Wake),
      System.Threading.Tasks.TaskContinuationOptions.ExecuteSynchronously
    )
    |> ignore<System.Threading.Tasks.Task>
    loop.RunPosted()
    while not t.IsCompleted do
      queue.Take() |> ignore<HostEvent>
      loop.RunPosted()
    t.GetAwaiter().GetResult() // landed
  finally
    leave ()


/// Stack size, in bytes, for every thread this module and `Scheduler` start.
///
/// A thread we create gets the platform default, and musl's is about 128 KB against glibc's 8 MB.
/// The interpreter calls `RuntimeHelpers.EnsureSufficientExecutionStack()` before recursing over
/// nested types (`ValueType.mergeKnownTypes`, `Dval.equals`), and that throws on how much stack is
/// LEFT rather than on depth, so on a 128 KB thread it throws at once and every command dies
/// before doing anything. Execution runs on threads we start, so the size is ours to pick.
///
/// 16 MB rather than glibc's 8: how deep that recursion goes is a function of how deeply a user
/// nests a type, which is not ours to bound, and recursing on type structure is exactly what the
/// check above exists for.
let threadStackBytes = 16 * 1024 * 1024

/// The terminal reader thread, for one `readInput` source: reads per request and posts what was
/// typed to the queue that asked. "Demand-driven" is load-bearing: a thread that read
/// continuously would eat input meant for a `readLine` after the TUI has quit, and would hold the
/// terminal in read mode while nothing is listening.
///
/// One read at a time, oldest request first. An unbounded request waits in slices, so a bounded
/// one behind it (the rest of a burst) still gets its answer, nothing, on time. An unbounded wait
/// satisfied by something else (a timer) leaves its request standing; the next input goes to that
/// queue, which keeps it for its next wait.
type private KeyReader(readInput : int -> bool -> InputRead) =
  let sync = obj ()
  let wake = new SemaphoreSlim(0)
  /// Who asked, oldest first: the queue to answer, and for a bounded read when to give up.
  let waiting = System.Collections.Generic.List<Queue * Option<int64>>()

  let serve () =
    let mutable serving = true
    while serving do
      let now = System.Environment.TickCount64
      let (expired, head) =
        lock sync (fun () ->
          let expired =
            waiting
            |> Seq.filter (fun (_, until) ->
              until |> Option.exists (fun t -> t <= now))
            |> List.ofSeq
          for e in expired do
            waiting.Remove e |> ignore<bool>
          (expired, Seq.tryHead waiting))
      for (q, _) in expired do
        q.Post(HostEvent.Key [||])
      match head with
      | None -> serving <- false
      | Some(q, until) ->
        let sliceMs =
          match until with
          | None -> 15
          | Some t -> int (min 15L (max 0L (t - now)))
        match readInput sliceMs until.IsNone with
        | Nothing -> ()
        | Typed bytes ->
          lock sync (fun () -> waiting.RemoveAt 0)
          q.Post(HostEvent.Key bytes)
        | Resized ->
          lock sync (fun () -> waiting.RemoveAt 0)
          q.Post(HostEvent.Key [||])

  do
    let thread =
      Thread(
        (fun () ->
          try
            while true do
              wake.Wait()
              serve ()
          with _ ->
            // The console went away (stdin closed under us). Stop reading; the subscribers
            // stay parked, as they would have blocked before.
            ()),
        threadStackBytes,
        IsBackground = true,
        Name = "dark-stdin-reader"
      )
    thread.Start()

  member _.Request(q : Queue, waitMs : Option<int>) : unit =
    let until =
      waitMs |> Option.map (fun ms -> System.Environment.TickCount64 + int64 ms)
    // a queue needs one unbounded read at most: what it brings is kept for the next wait
    let standing =
      lock sync (fun () ->
        let standing =
          until.IsNone
          && waiting
             |> Seq.exists (fun (w, t) -> obj.ReferenceEquals(w, q) && t.IsNone)
        if not standing then waiting.Add((q, until))
        standing)
    if not standing then wake.Release() |> ignore<int>


/// The stdin reader thread, for one `readStdin` source: what lets a process park on its next line
/// of input instead of holding its scheduler's thread inside a blocking read.
///
/// The same discipline as `KeyReader`: demand-driven, so nothing is read that nobody asked for (a
/// later synchronous read would find it gone), and at most one read in flight. A wait that a
/// timer or another process beat leaves its read outstanding; the next request takes that read's
/// answer rather than starting a second one. Because the answer is already decided by the request
/// that started it, a request for something ELSE while one is outstanding is refused: it would get
/// a line where it asked for a body.
type private StdinReader(readStdin : StdinRequest -> StdinResult) =
  let sync = obj ()
  let requests = new SemaphoreSlim(0)
  /// Who asked, oldest first, and for what. Each entry is one read.
  let waiting = System.Collections.Generic.Queue<Queue * StdinRequest>()
  // Shared by the reader thread and requesters, always under `sync`.
  let mutable inFlight : Option<StdinRequest> = None
  /// End of input was read: every later request is answered at once, without a read.
  let mutable ended = false

  do
    let thread =
      Thread(
        (fun () ->
          while not ended do
            requests.Wait()
            let (q, request) = lock sync (fun () -> waiting.Peek())
            let result =
              try
                readStdin request
              with e ->
                Error $"reading stdin failed: {e.Message}"
            let rest =
              lock sync (fun () ->
                waiting.Dequeue() |> ignore<Queue * StdinRequest>
                match result with
                | Ok None -> ended <- true
                | _ -> ()
                if ended then
                  // Nobody else gets a read; they all get the end.
                  inFlight <- None
                  let rest = List.ofSeq waiting
                  waiting.Clear()
                  rest
                else
                  match Seq.tryHead waiting with
                  | Some(_, next) ->
                    inFlight <- Some next
                    requests.Release() |> ignore<int>
                    []
                  | None ->
                    inFlight <- None
                    [])
            q.Post(HostEvent.Stdin(request, result))
            for (q, request) in rest do
              q.Post(HostEvent.Stdin(request, Ok None))),
        threadStackBytes,
        IsBackground = true,
        Name = "dark-stdin-line-reader"
      )
    thread.Start()

  /// Ask for one read, delivered to `q`. `Error` when a read of a different kind is queued
  /// ahead of it: its answer is already decided, and it would arrive where this one is expected.
  member _.Request(q : Queue, request : StdinRequest) : Result<unit, string> =
    lock sync (fun () ->
      if ended then
        q.Post(HostEvent.Stdin(request, Ok None))
        Ok()
      else
        match inFlight with
        | Some other when other <> request ->
          let asked = StdinRequest.describe request
          let ahead = StdinRequest.describe other
          Error
            $"a stdin wait asked for {asked} while a read for {ahead} is still outstanding"
        | _ ->
          waiting.Enqueue((q, request))
          if inFlight.IsNone then
            inFlight <- Some request
            requests.Release() |> ignore<int>
          Ok())


/// The store poll: `PRAGMA data_version` on a timer, posting `StoreChanged` to every watching
/// queue once it has STOPPED moving. One per `storeVersion` source.
///
/// Settling, rather than posting on the first tick that sees a change, is what lets the interval
/// be short. One save is several ops -- the value, its propagation, the commit -- and a poll fast
/// enough to land between two of them reports a half-written save, which costs a reload: every
/// reload drops the name caches, so the render after it is a cold one. Waiting for one quiet tick
/// makes a save arrive once however many ops it took, and makes the interval a question about how
/// soon you hear rather than how often you are interrupted.
///
/// The ceiling is for a writer that never goes quiet (a long pull): after `maxHoldMs` of
/// continuous movement it reports anyway, so a live view is never starved while ops stream in.
type private StorePoll(version : unit -> int64, intervalMs : int) =
  let watchers = ConcurrentDictionary<Queue, unit>()
  let maxHoldMs = 500L

  // Carried from one timer tick to the next; only the timer callback writes them.
  let mutable lastVersion =
    try
      version ()
    with _ ->
      -1L

  /// When the still-unreported movement started; 0 for nothing pending.
  let mutable movingSince = 0L

  let timer =
    new Timer(
      (fun _ ->
        let now =
          try
            version ()
          with _ ->
            lastVersion

        let post () =
          movingSince <- 0L
          for q in watchers.Keys do
            q.Post HostEvent.StoreChanged

        if now <> lastVersion then
          lastVersion <- now
          if movingSince = 0L then movingSince <- System.Environment.TickCount64
          elif System.Environment.TickCount64 - movingSince >= maxHoldMs then post ()
        elif movingSince <> 0L then
          post ()),
      null,
      intervalMs,
      intervalMs
    )

  member _.Watch(q : Queue) : unit = watchers.TryAdd(q, ()) |> ignore<bool>

  member _.Unwatch(q : Queue) : unit = watchers.TryRemove q |> ignore<bool * unit>

  interface System.IDisposable with
    member _.Dispose() = timer.Dispose()


/// The process-wide sources, started lazily on the first request that needs them, so a run that
/// never waits on a key never reads the console and one that never waits on the store never polls.
///
/// Keyed on the installed source function: a test that installs a fake console gets a reader of
/// its own, and one left blocked in an earlier test's read cannot starve it.
module Shared =
  let private sync = obj ()
  // Process-wide singletons, started lazily under `sync`.
  let mutable private reader : Option<(int -> bool -> InputRead) * KeyReader> = None
  let mutable private poll : Option<(unit -> int64) * StorePoll> = None
  let mutable private stdinReader
    : Option<(StdinRequest -> StdinResult) * StdinReader> =
    None

  /// Ask for one read of the terminal, delivered to `q`, waiting at most <param waitMs> when
  /// given. Without a source (stdin is not a terminal) an unbounded request is never answered and
  /// a bounded one is answered with nothing at once.
  let requestKey (q : Queue) (waitMs : Option<int>) : unit =
    match sources.readInput, waitMs with
    | None, None -> ()
    | None, Some _ -> q.Post(HostEvent.Key [||])
    | Some readInput, _ ->
      let r =
        lock sync (fun () ->
          match reader with
          | Some(source, r) when obj.ReferenceEquals(source, readInput) -> r
          | _ ->
            let r = KeyReader readInput
            reader <- Some(readInput, r)
            r)
      r.Request(q, waitMs)

  /// Ask for one read of stdin, delivered to `q` as `Stdin`. `Error` without a source (nothing
  /// would ever answer), or when a read of a different kind is outstanding.
  let requestStdin (q : Queue) (request : StdinRequest) : Result<unit, string> =
    match sources.readStdin with
    | None -> Error "no stdin source is installed"
    | Some readStdin ->
      let r =
        lock sync (fun () ->
          match stdinReader with
          | Some(source, r) when obj.ReferenceEquals(source, readStdin) -> r
          | _ ->
            let r = StdinReader readStdin
            stdinReader <- Some(readStdin, r)
            r)
      r.Request(q, request)

  /// Start delivering `StoreChanged` to `q` every time <param storeVersion> moves, polling
  /// every `intervalMs`. Idempotent. No-op without a version source.
  let watchStore
    (storeVersion : Option<unit -> int64>)
    (q : Queue)
    (intervalMs : int)
    : unit =
    match storeVersion with
    | None -> ()
    | Some version ->
      let p =
        lock sync (fun () ->
          match poll with
          | Some(source, p) when obj.ReferenceEquals(source, version) -> p
          | _ ->
            poll
            |> Option.iter (fun (_, old) -> (old :> System.IDisposable).Dispose())
            let p = new StorePoll(version, intervalMs)
            poll <- Some(version, p)
            p)
      p.Watch q

  /// Stop delivering store changes to `q` (a scheduler that has stopped).
  let unwatchStore (q : Queue) : unit =
    lock sync (fun () -> poll |> Option.iter (fun (_, p) -> p.Unwatch q))
