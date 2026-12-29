/// The recorder: what the interpreter calls as a run goes, and what is written at the end.
module LibDB.Tracing

open Fumble

open Prelude

module PT = LibExecution.ProgramTypes
module RT = LibExecution.RuntimeTypes
module AT = LibExecution.AnalysisTypes
module Exe = LibExecution.Execution
module Bytes = LibExecution.Bytes
module RTToDT = LibExecution.RuntimeTypesToDarkTypes
module BinarySer = LibSerialization.Binary.Serialization

/// Whether a run is recorded at all. Two settings, `off` and `on`:
///
///   off   nothing is stored. Nothing to list, resume, fork or read values from.
///   on    the run -- what it was, what it answered, where it stands -- and every impure
///         call in order, with its arguments, its result and how long it took. That log is
///         what a resume answers from, what a fork branches, and what `dark traces show`
///         reads to put a run's values beside your code.
///
/// Off is the default, so nothing is recorded until someone asks for it. Two ways to ask,
/// narrowest first:
///
///   `dark --trace <command>`     this one command (and `--no-trace` for the opposite)
///   `trace.record` in config     this instance, until changed (`dark traces record on`)
///
/// A dev store starts with `trace.record` on (`scripts/build/run-migrations`).
///
/// What is NOT stored, at any setting: the pure calls. The view re-runs pure code against
/// the recorded impure answers, so a pure value is recomputed rather than kept. Storing them
/// as well cost 300x the bytes (0.59 MB against 0.002 MB for the same ten thousand calls) and
/// bought only a call tree for profiling, which is worth its own feature rather than a third
/// setting here.
module TraceDetail =
  type T =
    | Off
    /// The run and its impure calls (non-empty `callEffects`), each with its ordinal and its
    /// duration: what a resume serves from and what a view answers from
    /// (`docs/processes.md`).
    | On

  /// `Some` for `on` or `off`, `None` for anything else, so a caller can refuse a typo rather
  /// than quietly recording something the person did not ask for.
  let parse (s : string) : Option<T> =
    match s with
    | "off" -> Some Off
    | "on" -> Some On
    | _ -> None

  /// What `traces record` prints back, and what the setting is spelled as everywhere.
  let name (level : T) : string =
    match level with
    | Off -> "off"
    | On -> "on"

  /// What a run records: `--trace` / `--no-trace` if it was given one, else the store's
  /// `trace.record`, read now. A read-only store can't keep a trace. An unreadable stored value
  /// records nothing: recording is opt-in, so an unreadable opt-in has not happened.
  let forRun (store : Store) (caps : RT.Tracing.Caps) : T =
    match caps.record with
    | Some true -> On
    | Some false -> Off
    | None ->
      if Sqlite.isReadOnly store.path then
        Off
      else
        Config.get store "trace.record"
        |> Option.bind parse
        |> Option.defaultValue Off



/// One run's recorder: the hooks the interpreter calls, and the write at the end.
type T =
  {
    /// The interpreter hooks for this run.
    executionTracing : RT.Tracing.Tracing

    /// Write what was collected, under the run's account (from the live `ExecutionState`). An
    /// ephemeral blob ref dies when the request scope pops, so its bytes are kept with the trace
    /// before anything is serialized; without that a trace records refs to bytes that are gone
    /// and `traces inspect` cannot reconstruct a request body.
    storeTraceResults : RT.ExecutionState -> unit

    /// Whether this run gets a row of its own. A view does not: looking at a run is not a run.
    enabled : bool

    /// Write the calls from position n on that are not stored yet, so the trace can be read
    /// while the run goes on. Answers the position to start from next time.
    flushSoFar : int -> int

    /// `storeTraceResults` for a run whose calls before position n are stored already, by
    /// `flushSoFar`: it adds the rest rather than writing the whole log again.
    storeAfter : int -> RT.ExecutionState -> unit
  }


/// Resolve package fn hashes to human-readable names. Cached in-process so
/// only the first reference to each hash hits the DB; subsequent calls
/// return the resolved name directly. Falls back to the raw hash if the
/// fn isn't found (e.g. it was deleted).
module FnNameCache =
  open LibDB.Sqlite

  let private caches =
    Store.Slot(fun _ ->
      System.Collections.Concurrent.ConcurrentDictionary<string, string>())

  let resolve (store : Store) (hash : string) : string =
    let cache = caches.Get store
    match cache.TryGetValue hash with
    | true, name -> name
    | false, _ ->
      let result =
        try
          Sql.query
            store
            "SELECT owner, modules, name FROM locations
             WHERE item_hash = @hash AND item_type = 'fn'
             LIMIT 1"
          |> Sql.parameters [ "hash", Sql.string hash ]
          |> Sql.executeRowOption (fun read ->
            let owner = read.string "owner"
            let modules = read.string "modules"
            let name = read.string "name"
            let modules = if modules = "" then "" else $"{modules}."
            $"{owner}.{modules}{name}")
          |> Ok
        with ex ->
          printErr $"[tracing] FnNameCache failed to resolve {hash}: {ex.Message}"
          Telemetry.event
            "trace.fnNameCacheResolveFailed"
            [ "hash", hash; "message", ex.Message ]
          Error()

      // Cache the miss too, as the raw hash. Caching only hits means a hash with no row in `locations`
      // re-queries SQLite on every reference. A miss is as stable an answer as a hit, and the contract is
      // already that a trace records the name as of execution time.
      //
      // A *failure* is not a miss, though, and must not be cached: the store being briefly unreadable
      // (locked mid-reload, say) would otherwise degrade every later reference in the process to a raw
      // hash, permanently, for a transient reason. Fall back to the hash for this one lookup and retry
      // next time.
      match result with
      | Error() -> hash
      | Ok found ->
        let resolved =
          match found with
          | Some name -> name
          | None -> hash
        cache[hash] <- resolved
        resolved


/// Display name written into the fn_hash column. Resolved at write time
/// (via FnNameCache for package fns) so the reader can render traces with
/// a flat SELECT — no JOIN against locations needed. The trade-off: the
/// trace records the name as it was at execution time, so subsequent
/// renames/deletions don't change historical traces.
let private fnNameToSimpleString
  (store : Store)
  (name : RT.FQFnName.FQFnName)
  : string =
  match name with
  | RT.FQFnName.Builtin b ->
    if b.version = 0 then b.name else $"{b.name}_v{b.version}"
  | RT.FQFnName.Package(RT.Hash h) -> FnNameCache.resolve store h
  | RT.FQFnName.TraitMethod { trait_ = RT.Hash t; method_ = m; implFn = _ } ->
    $"{FnNameCache.resolve store t}.{m}"


/// One recorded call, ready to write to `trace_fn_calls`.
///
/// Only impure calls are recorded, so every one of these is a builtin, there is no nesting to
/// record, and the row's `parent_call_id`, `lambda_expr_id` and `kind` columns are written flat
/// (`TraceStorage.store`). The log is a SEQUENCE, not a tree, and that is the whole shape.
type CompletedEvent =
  {
    callId : string
    /// The builtin's name, as the reader renders it.
    fnName : string
    args : List<RT.Dval>
    result : RT.Dval
    /// Wall clock for the call. For a read in flight it is measured at the landing, so an HTTP
    /// call carries its round trip.
    durationMs : int64
    /// The process that made the call. `Guid.Empty` for a run nobody scheduled.
    processId : System.Guid
    /// Position in the whole trace, across processes: the order the calls completed in. Reading
    /// them all in `seq` order is the interleaving.
    seq : int64
    /// The call's ordinal among its process's effectful calls, taken when the call was made.
    /// One process's rows in `ord` order are its log, and what a replay keys on.
    ord : int64
  }


/// Cap on how many call events a single trace retains.
///
/// A trace is a debugging aid a human reads; past a few thousand calls it stops being one. Meanwhile every
/// retained event pins its arguments and result alive, gets walked by `prepareTraceForStorage`, and gets
/// binary-serialized twice (args and result) at store time. Uncapped, a list-heavy script spends most of
/// its run and most of its allocation writing the trace rather than executing the program.
///
/// `dark config set trace.maxEvents <n>` overrides it (`TraceRetention.caps`); 0 means unlimited, for
/// when you genuinely need the whole thing and are willing to pay for it.
/// Mutable per-trace tracer state. Captures every event in completion order and keeps one open
/// call stack per process, so children find their parent in their own process's stack.
///
/// One trace, many processes: a script's expressions and anything they spawn write here from
/// whichever scheduler thread steps them, so every touch is under `sync`. Uncontended in the
/// one-process case, which is nearly every run.
/// What the log recorded at one step of a run: which builtin, with what arguments. A resume
/// checks the call it is about to answer against it, so a program that has changed since the
/// run is not handed the old program's answers. `args` is None when the row's arguments could
/// not be read back; the builtin's name is still checked. `spawned` is the process a recorded
/// `Exec.spawn` started, read from the handle it returned, so a resume can hand the new child
/// that process's rows.
type RecordedCall =
  { builtin : string; args : Option<List<RT.Dval>>; spawned : Option<System.Guid> }


/// What a run spent in one package function: how many times it was called, and the wall clock
/// inside it, in Stopwatch ticks.
///
/// The time is counted from the OUTERMOST call only. A recursive function's inner calls are
/// inside the outer one's span, and adding them again would count the same instant once per
/// level of recursion. `slowest` is the longest of those outermost calls.
[<Struct>]
type FnCost = { calls : int64; ticks : int64; slowest : int64 }

/// `FnCost` while the run is going, for one process: plus how deep the process is in the
/// function right now, and when its outermost call started. Updated in place.
type FnSpan = { mutable cost : FnCost; mutable depth : int; mutable started : int64 }

/// One process's spans, by hash, and the one it met last. A recursive function, or a loop that
/// calls one function, meets the same span call after call, and finding it in the table was most
/// of what recording a call cost; the interpreter hands over the same `Hash` each time, so
/// telling it is the same one is a reference test.
///
/// Only that process writes it, so its frames take its own lock, never contended but by
/// `storeTrace`'s copy (a suspended run stores while its processes may still be recording),
/// instead of the lock every process shares.
type ProcessSpans() =
  let table = System.Collections.Generic.Dictionary<RT.Hash, FnSpan>()
  let mutable lastHash : RT.Hash = Unchecked.defaultof<_>
  let mutable last : FnSpan = Unchecked.defaultof<_>

  member _.Table = table

  /// <param hash>'s span, or null when the process has not met the function yet.
  member _.Find(hash : RT.Hash) : FnSpan =
    if obj.ReferenceEquals(hash, lastHash) then
      last
    else
      let mutable span = Unchecked.defaultof<FnSpan>
      if table.TryGetValue(hash, &span) then
        lastHash <- hash
        last <- span
      span

  member _.Add(hash : RT.Hash, span : FnSpan) : unit =
    table.Add(hash, span)
    lastHash <- hash
    last <- span

// Written on every traced call under `sync`; mutable collections keep that write allocation-free.
type TracerState =
  {
    events : System.Collections.Generic.List<CompletedEvent>
    /// How many events this trace keeps (`RT.Tracing.Caps.maxEvents`); 0 is no cap.
    maxEvents : int
    /// Events past `maxEvents`, counted so the trace can say it was truncated rather than
    /// quietly looking complete.
    mutable dropped : int
    /// How many bytes one trace may hold (`RT.Tracing.Caps.maxBytes`); 0 is no cap.
    maxBytes : int64
    /// What the calls written so far weigh, against `maxBytes`.
    mutable written : int64
    /// A write hit `maxBytes`: nothing more is kept, and later calls count as `dropped`.
    mutable full : bool
    /// The next `seq`, handed out as events complete.
    mutable nextSeq : int64
    /// The next effectful-call ordinal per process, handed out as calls are made.
    ordinals : System.Collections.Generic.Dictionary<System.Guid, int64 ref>
    /// What a replay answers from: the recorded result of each effectful call, by process and
    /// ordinal. Empty for a fresh run.
    replay :
      System.Collections.Generic.Dictionary<struct (System.Guid * int64), RT.Tracing.ReplayStep>
    /// The package functions this run went through and what it spent in each, per process,
    /// for the `trace_fns` index. One lookup per frame push and per pop, added up by hash and
    /// resolved to names once at store time. Under `sync` only to add a process.
    fns : System.Collections.Generic.Dictionary<System.Guid, ProcessSpans>
    /// How many times each loop went round, by the lambda's own expression id.
    ///
    /// A COUNT, not a tree. The only question anyone asks of a recorded run's shape is how many
    /// passes a loop had, so that a view which could not reach them all can still say "pass 3
    /// of 5" instead of "pass 3 of 3". Storing a row per frame to answer it wrote 8,523 rows
    /// for a 2000-pass loop.
    loopPasses : System.Collections.Generic.Dictionary<int64, int>

    /// Processes whose replay has ended: the log had no answer for an ordinal they asked for,
    /// so they are live from there and nothing later in the log may be handed to them (a fork
    /// cut by position can leave a later ordinal without its earlier ones).
    replayEnded : System.Collections.Generic.HashSet<System.Guid>
    /// What the log recorded at each step a replay answers, by the same key as `replay`.
    expected :
      System.Collections.Generic.Dictionary<struct (System.Guid * int64), RecordedCall>
    /// The recorded process each process of a replay stands for. Empty for a fresh run.
    matched : System.Collections.Generic.Dictionary<System.Guid, System.Guid>
    /// The run being resumed, for the message a refusal prints. Empty for a fresh run.
    resuming : string
    /// Wall clock for the whole run, started when the tracer was made. What `traces inspect` prints
    /// as `took`, and the only honest source for it: the row's `timestamp` and `updated` are
    /// both the store instant for a served request, and on a resumed run they span however long
    /// it sat suspended. A resumed run's clock is its own, replay included.
    elapsed : System.Diagnostics.Stopwatch
    sync : obj
  }


let private newState (caps : RT.Tracing.Caps) (resuming : string) : TracerState =
  { events = System.Collections.Generic.List<CompletedEvent>()
    maxEvents = caps.maxEvents
    fns = System.Collections.Generic.Dictionary()
    dropped = 0
    maxBytes = caps.maxBytes
    written = 0L
    full = false
    nextSeq = 0L
    ordinals = System.Collections.Generic.Dictionary()
    replay = System.Collections.Generic.Dictionary()
    replayEnded = System.Collections.Generic.HashSet()
    expected = System.Collections.Generic.Dictionary()
    matched = System.Collections.Generic.Dictionary()
    resuming = resuming
    loopPasses = System.Collections.Generic.Dictionary()
    elapsed = System.Diagnostics.Stopwatch.StartNew()
    sync = obj () }


/// The spans of <param pid>, made the first time it records. Under `sync`.
let private spansOf (state : TracerState) (pid : System.Guid) : ProcessSpans =
  match state.fns.TryGetValue pid with
  | true, spans -> spans
  | false, _ ->
    let spans = ProcessSpans()
    state.fns[pid] <- spans
    spans

let private firstCall (started : int64) (depth : int) : FnSpan =
  { cost = { calls = 1L; ticks = 0L; slowest = 0L }
    depth = depth
    started = started }


/// One more call of <param hash>, answered without a frame. Under the process's lock.
let private countCall (spans : ProcessSpans) (hash : RT.Hash) : unit =
  let span = spans.Find hash
  if isNull (box span) then
    spans.Add(hash, firstCall 0L 0)
  else
    span.cost <- { span.cost with calls = span.cost.calls + 1L }


/// The process entered a frame of <param hash>. Under the process's lock.
///
/// The clock is read only for the outermost call, here and in `leave`: a clock read is a system
/// call on a host whose clock source is HPET, about 1.3 us, which on a recursive function was
/// most of what recording cost.
let private enter (spans : ProcessSpans) (hash : RT.Hash) : unit =
  let span = spans.Find hash
  if isNull (box span) then
    spans.Add(hash, firstCall (System.Diagnostics.Stopwatch.GetTimestamp()) 1)
  else
    span.cost <- { span.cost with calls = span.cost.calls + 1L }
    if span.depth = 0 then
      span.started <- System.Diagnostics.Stopwatch.GetTimestamp()
    span.depth <- span.depth + 1


/// The process left a frame of <param hash>; the outermost one adds its span. Under the
/// process's lock. A frame pushed before recording began (depth 0 here) is ignored.
let private leave (spans : ProcessSpans) (hash : RT.Hash) : unit =
  let span = spans.Find hash
  if isNull (box span) then
    ()
  elif span.depth = 1 then
    let took = System.Diagnostics.Stopwatch.GetTimestamp() - span.started
    span.depth <- 0
    span.cost <-
      { span.cost with
          ticks = span.cost.ticks + took
          slowest = max span.cost.slowest took }
  elif span.depth > 1 then
    span.depth <- span.depth - 1


/// The next ordinal for `pid`'s effectful calls. Under `sync`.
let private nextOrdinal (state : TracerState) (pid : System.Guid) : int64 =
  match state.ordinals.TryGetValue pid with
  | true, r ->
    let n = r.Value
    r.Value <- n + 1L
    n
  | false, _ ->
    state.ordinals[pid] <- ref 1L
    0L


/// Keep an event unless we are at the cap. Under `sync`; `seq` is assigned here, so the order of
/// `seq` is the order of completion across every process writing this trace.
let private addEvent (state : TracerState) (ev : CompletedEvent) : unit =
  if
    not state.full && (state.maxEvents = 0 || state.events.Count < state.maxEvents)
  then
    let seq = state.nextSeq
    state.nextSeq <- seq + 1L
    state.events.Add { ev with seq = seq }
  else
    state.dropped <- state.dropped + 1


let private newCallId () : string = string (System.Guid.NewGuid())


module Redact =
  /// A header or query parameter carries a credential when its name says so: it contains one
  /// of these, in any case. `Authorization`, `Proxy-Authorization`, `Cookie`, `Set-Cookie`,
  /// `X-API-Key`, `X-Auth-Token`, `?api_key=` and `?access_token=` all do.
  let private secretWords =
    [ "auth"
      "cookie"
      "key"
      "token"
      "secret"
      "password"
      "session"
      "credential" ]

  let isSecretName (name : string) : bool =
    let name = name.ToLowerInvariant()
    secretWords |> List.exists (fun word -> name.Contains word)

  /// Builtins whose result is a secret the log must not keep. Their rows are written with no
  /// result at all.
  let secretResults : Set<string> =
    Set.ofList
      [ "environmentGet"
        "environmentGetAll"
        "runtimeEnvironmentGet"
        "runtimeEnvironmentGetAll" ]

  /// Reads of a package item by its content hash. The answer is the item at that hash, and a
  /// traced type check reads the same items over and over: on one dev store these reads were
  /// 571 MB of 795 MB of logged results, 20 MB of it distinct per trace. So each distinct
  /// answer is serialized once (`TraceStorage`), and a replay gets exactly what the run got,
  /// whether or not the store still holds the item.
  let fromTheStore : Set<string> = Set.ofList [ "pmGet" ]

  /// Builtins a replay performs again instead of serving from the log, going on replaying
  /// after (`ReplayStep.PerformOnce`). Two reasons land a name here:
  ///
  /// - the log has no result to serve, because the result was the secret (`secretResults`);
  /// - the logged result is a HANDLE, which only means something inside the run that made it.
  ///   A spawned process's id names a process that no longer exists, so serving it would make
  ///   the next `Exec.await` fail with "no process has this handle". Spawning again is what
  ///   makes the resume work: the new child replays the recorded child's own rows.
  let performAgain : Set<string> =
    Set.union secretResults (Set.ofList [ "execSpawn"; "execStop" ])

  let private redacted = "[redacted]"

  /// <param url> without its credentials: the `user:password@` of an absolute URL, and the
  /// value of each query parameter `isSecretName` picks. Takes a path with a query too, as a
  /// served request's description has it. Anything else is kept as it was written.
  let url (url : string) : string =
    let url =
      match url.IndexOf "://" with
      | -1 -> url
      | scheme ->
        let start = scheme + 3
        let authorityEnd =
          match url.IndexOfAny([| '/'; '?'; '#' |], start) with
          | -1 -> url.Length
          | i -> i
        match url.LastIndexOf('@', authorityEnd - 1, authorityEnd - start) with
        | -1 -> url
        | at -> url.Substring(0, start) + redacted + url.Substring at
    match url.IndexOf '?' with
    | -1 -> url
    | q ->
      let queryEnd =
        match url.IndexOf('#', q) with
        | -1 -> url.Length
        | i -> i
      let param (p : string) =
        match p.IndexOf '=' with
        | -1 -> p
        | eq when isSecretName (p.Substring(0, eq)) ->
          p.Substring(0, eq + 1) + redacted
        | _ -> p
      let query =
        url.Substring(q + 1, queryEnd - q - 1).Split '&'
        |> Array.map param
        |> String.concat "&"
      url.Substring(0, q + 1) + query + url.Substring queryEnd

  /// A header, `(name, value)`, or a header for one origin, `(origin, name, value)`, as a
  /// request's `originHeaders` hold them.
  let private isHeader (dv : RT.Dval) : bool =
    match dv with
    | RT.DTuple(RT.DStr _, RT.DStr _, [])
    | RT.DTuple(RT.DStr _, RT.DStr _, [ RT.DStr _ ]) -> true
    | _ -> false

  /// An HTTP value as a trace stores it: in every header list (a list of (name, value)
  /// pairs, or of (origin, name, value) triples) a secret header's value is replaced. So
  /// are the credentials in every string, by `url` above: that covers request URLs and the
  /// origin of an origin header. Together these cover a request's arguments, the `Response`
  /// a request returns, a served `Request`, and the `Response` its handler answered.
  let rec http (dv : RT.Dval) : RT.Dval =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match dv with
    | RT.DString s -> RT.DString(url s)
    | RT.DList(vt, RT.Items(items)) when
      not (List.isEmpty items) && List.forall isHeader items
      ->
      let redactOne (item : RT.Dval) : RT.Dval =
        match item with
        | RT.DTuple(RT.DString name, _, []) when isSecretName name ->
          RT.DTuple(RT.DString name, RT.DString redacted, [])
        | RT.DTuple(RT.DString origin, RT.DString name, [ RT.DString value ]) ->
          let value = if isSecretName name then redacted else value
          RT.DTuple(RT.DString(url origin), RT.DString name, [ RT.DString value ])
        | other -> other
      RT.DList(vt, RT.Items(List.map redactOne items))
    | RT.DRecord(tn, original, typeArgs, fields) ->
      RT.DRecord(tn, original, typeArgs, RT.RecordFields.map http fields)
    | RT.DEnum(tn, original, typeArgs, case, fields) ->
      RT.DEnum(tn, original, typeArgs, case, List.map http fields)
    | other -> other

  let private isHttp (builtin : string) : bool = builtin.StartsWith "http"

  /// The arguments of `builtin` as they should be stored.
  let args (builtin : string) (args : List<RT.Dval>) : List<RT.Dval> =
    if isHttp builtin then List.map http args else args

  /// The result of `builtin` as it should be stored.
  let result (builtin : string) (result : RT.Dval) : RT.Dval =
    if Set.contains builtin secretResults then RT.DUnit
    elif isHttp builtin then http result
    else result


/// Fired when a call completes. Only impure calls reach here -- the interpreter decides, by
/// `ord >= 0` (`Interpreter.recordsCall`) -- so a package frame's return is never recorded and
/// the `ord = -1` case is ignored.
let private makeStoreFnResult
  (store : Store)
  (state : TracerState)
  (pid : System.Guid)
  : RT.Tracing.StoreFnResult =
  fun name meta args result ->
    if meta.ord >= 0L then
      let simpleName = fnNameToSimpleString store name
      lock state.sync (fun () ->
        addEvent
          state
          { callId = newCallId ()
            fnName = simpleName
            args = Redact.args simpleName (NEList.toList args)
            result = Redact.result simpleName result
            durationMs = meta.durationMs
            processId = pid
            seq = 0L
            ord = meta.ord })


/// The interpreter hooks for one process writing this trace. `forProcess` hands a spawned process
/// its own; they share the event list and get their own ordinals.
///
/// `collectFrames` is TRUE, and costs the fast paths nothing: a lambda application and a package
/// call push a real frame either way, and the only frames a shortcut skips are elided operator
/// wrappers, which no reader wants a frame for. What it buys is the SHAPE, which a replay cannot
/// always recover -- a run suspended mid-loop has passes the replay will never reach. Pruned at
/// store time to the frames a recorded call actually sits under.
/// Whether the call a resume is about to answer is the call the log recorded at that step.
module ReplayCheck =
  /// The arguments changed the way the trace changed them when it stored them, so a
  /// call can be compared with its recording: secrets redacted, and streams replaced
  /// by their stub. Bytes need no change, because saved and unsaved Bytes with the
  /// same contents are already equal. Every function value is replaced by Unit, so
  /// any function matches any other: the trace can't record what a function captures.
  let private asStored (builtin : string) (args : List<RT.Dval>) : List<RT.Dval> =
    let leaf (dv : RT.Dval) : RT.Dval option =
      match dv with
      | RT.DStream impl -> Some(RTToDT.Dval.streamStubDT impl)
      | RT.DApplicable _ -> Some RT.DUnit
      | _ -> None
    Redact.args builtin args |> List.map (RT.Dval.rewriteWith leaf)

  let private brief (store : Store) (dv : RT.Dval) : string =
    // Bytes that are text, such as what a print wrote, show as that text.
    let bytes =
      match dv with
      | RT.DBytes(RT.Ephemeral e) -> Some(e.ToArray())
      | RT.DBytes(RT.Persistent(hash, _)) -> LibDB.RuntimeTypes.Bytes.get store hash
      | _ -> None
    let s =
      match bytes |> Option.bind UTF8.ofBytesOpt with
      | Some text -> LibExecution.Dval.toDebugString (RT.DString text)
      | None -> LibExecution.Dval.toDebugString dv
    if s.Length > 80 then s.Substring(0, 77) + "..." else s

  /// None when the call is the one recorded; otherwise what differs, for the refusal.
  let difference
    (store : Store)
    (recorded : RecordedCall)
    (builtin : string)
    (args : RT.Dval[])
    : Option<string> =
    if recorded.builtin <> builtin then
      Some
        $"this program calls `{builtin}` where the run called `{recorded.builtin}`"
    else
      match recorded.args with
      | None -> None
      | Some recordedArgs ->
        let now = asStored builtin (List.ofArray args)
        let was = asStored builtin recordedArgs
        if List.length now <> List.length was then
          Some(
            $"this program calls `{builtin}` with {List.length now} arguments where the run "
            + $"gave it {List.length was}"
          )
        else
          let differing =
            List.zip was now
            |> List.indexed
            |> List.filter (fun (_, (w, n)) -> not (LibExecution.Dval.equals w n))
          match differing with
          | [] -> None
          | _ ->
            let lines =
              differing
              |> List.map (fun (i, (w, n)) ->
                $"argument {i + 1} was {brief store w}, now {brief store n}")
              |> String.concat "; "
            Some $"this program calls `{builtin}` differently from the run: {lines}"


/// How a replay comes out of a race the log recorded: the way the run did. A wait that ran out
/// runs out again at once (its answer is served); one that saw the process finish waits for it;
/// a select waits for the process that won it. `asRecorded` is `args` with the run's process
/// ids, as the log has them.
module Races =
  /// The longest wait `Exec.awaitWithin` takes.
  let private noLimit = RT.DInt64(int64 System.Int32.MaxValue)

  let private idOf (handle : RT.Dval) : Option<System.Guid> =
    match handle with
    | RT.DRecord(_, _, _, fields) ->
      match RT.RecordFields.tryFind "id" fields with
      | Some(RT.DUuid id) -> Some id
      | _ -> None
    | _ -> None

  let steer
    (builtin : string)
    (args : RT.Dval[])
    (asRecorded : RT.Dval[])
    (answer : RT.Tracing.ReplayStep)
    : RT.Tracing.ReplayStep =
    match builtin, answer with
    | "execAwaitWithin", RT.Tracing.ReplayStep.Serve(RT.DEnum(_, _, _, "Some", _)) ->
      RT.Tracing.ReplayStep.PerformWith [| noLimit; args[1] |]
    | "execSelect", RT.Tracing.ReplayStep.Serve(RT.DTuple(winner, _, [])) ->
      match asRecorded[0], args[0] with
      | RT.DList(_, RT.Items recorded), RT.DList(vt, RT.Items handles) ->
        match List.tryFindIndex (fun h -> idOf h = idOf winner) recorded with
        | Some i ->
          RT.Tracing.ReplayStep.PerformWith
            [| RT.DList(vt, RT.Items [ handles[i] ]) |]
        | None ->
          RT.Tracing.ReplayStep.Diverged
            "the run's select was won by a process this one has no handle for"
      | _ -> answer
    | _ -> answer


/// A spread chunk's hooks for this trace: loop passes, function spans and store reads of its own,
/// with no lock, added to the trace and to the spreading process's `spans` when the chunk is
/// taken. A read takes a slot when it is made and its ordinal when the chunk is taken, so the
/// log numbers it as the spreading process would have.
let private chunkOf
  (state : TracerState)
  (pid : System.Guid)
  (spans : ProcessSpans)
  (parent : RT.Tracing.Tracing)
  : RT.Tracing.ChunkTrace =
  let passes = System.Collections.Generic.Dictionary<int64, int>()
  let own = ProcessSpans()
  let reads =
    ResizeArray<voption<struct (RT.FQFnName.FQFnName *
    RT.Tracing.CallMeta *
    NEList<RT.Dval> *
    RT.Dval)>>()
  let rec tracing () : RT.Tracing.Tracing =
    { parent with
        storeFrameEntry =
          fun _ _ ep _ ->
            match ep with
            | RT.ExecutionPoint.Lambda(_, lambdaExprId, _) ->
              let key = int64 lambdaExprId
              passes[key] <-
                (Lookup.tryFindV key passes |> ValueOption.defaultValue 0) + 1
            | _ -> ()
        noteFunction = countCall own
        enterFunction = enter own
        leaveFunction = leave own
        nextEffect =
          fun () ->
            reads.Add ValueNone
            int64 (reads.Count - 1)
        storeFnResult =
          fun name meta args result ->
            if meta.ord >= 0L then
              reads[int meta.ord] <- ValueSome(struct (name, meta, args, result))
        forProcess = fun _ -> tracing () }
  let take _ _ =
    for read in reads do
      let ord = lock state.sync (fun () -> nextOrdinal state pid)
      match read with
      | ValueSome(struct (name, meta, args, result)) ->
        parent.storeFnResult name { meta with ord = ord } args result
      | ValueNone -> ()
    lock state.sync (fun () ->
      for KeyValue(key, n) in passes do
        state.loopPasses[key] <-
          (Lookup.tryFindV key state.loopPasses |> ValueOption.defaultValue 0) + n)
    lock spans (fun () ->
      for KeyValue(hash, chunk) in own.Table do
        let span = spans.Find hash
        if isNull (box span) then
          spans.Add(hash, chunk)
        // Inside the function already, the spreading process's own span holds the chunk's time.
        elif span.depth > 0 then
          span.cost <- { span.cost with calls = span.cost.calls + chunk.cost.calls }
        else
          span.cost <-
            { calls = span.cost.calls + chunk.cost.calls
              ticks = span.cost.ticks + chunk.cost.ticks
              slowest = max span.cost.slowest chunk.cost.slowest })
  { tracing = tracing (); take = take; mayRead = state.resuming = "" }


let rec private executionTracingFor
  (store : Store)
  (state : TracerState)
  (pid : System.Guid)
  : RT.Tracing.Tracing =
  let spans = lock state.sync (fun () -> spansOf state pid)
  { Exe.noTracing with
      storeFnResult = makeStoreFnResult store state pid
      noteFunction = (fun hash -> lock spans (fun () -> countCall spans hash))
      enterFunction = (fun hash -> lock spans (fun () -> enter spans hash))
      leaveFunction = (fun hash -> lock spans (fun () -> leave spans hash))
      collectExprValues = false
      collectFrames = true
      traceEffects = true
      // Count the lambda applications, and nothing else.
      //
      // Every pass of every loop, including the ones that made no impure call. That last part
      // is the point: the old shape kept only frames an effectful call sat under, so a pure
      // loop recorded nothing, its count came back zero, and a view silently reported "pass 3
      // of 3" about a loop that went round five times.
      storeFrameEntry =
        (fun _frameId _parentId ep _args ->
          match ep with
          | RT.ExecutionPoint.Lambda(_, lambdaExprId, _) ->
            let key = int64 lambdaExprId
            lock state.sync (fun () ->
              let seen =
                Lookup.tryFindV key state.loopPasses |> ValueOption.defaultValue 0
              state.loopPasses[key] <- seen + 1)
          | _ -> ())
      nextEffect = (fun () -> lock state.sync (fun () -> nextOrdinal state pid))
      replayEffect =
        (fun ord builtin args ->
          lock state.sync (fun () ->
            if state.replayEnded.Contains pid then
              RT.Tracing.ReplayStep.PerformOnwards
            else
              match state.replay.TryGetValue(struct (pid, ord)) with
              | true, answer ->
                // The run's processes had other ids, so a handle is taken as the one it stands
                // for.
                let asRecorded =
                  args
                  |> Array.map (
                    RT.Dval.rewriteWith (fun dv ->
                      match dv with
                      | RT.DUuid id ->
                        match state.matched.TryGetValue id with
                        | true, recorded -> Some(RT.DUuid recorded)
                        | false, _ -> None
                      | _ -> None)
                  )
                // The log's answer belongs to the call the old program made at this step. A
                // program edited since may make a different one here; answering it from the log
                // would report an effect that never happened as done.
                let difference =
                  match state.expected.TryGetValue(struct (pid, ord)) with
                  | true, recorded ->
                    ReplayCheck.difference store recorded builtin asRecorded
                  | false, _ -> None
                match difference with
                | None -> Races.steer builtin args asRecorded answer
                | Some what ->
                  RT.Tracing.ReplayStep.Diverged(
                    $"{what}. The log answers what that program did, not this one, so the "
                    + "run is left as it was."
                    + (if state.resuming = "" then
                         ""
                       else
                         $" `dark traces rerun {state.resuming}` runs it again from the start, "
                         + "performing every effect again, the ones already done included.")
                  )
              | false, _ ->
                state.replayEnded.Add pid |> ignore<bool>
                RT.Tracing.ReplayStep.PerformOnwards))
      forProcess = executionTracingFor store state
      forChunk =
        fun () -> chunkOf state pid spans (executionTracingFor store state pid) }


/// What the run spent in each function, across its processes. A process's spans are its own, so
/// recursion in one is not mistaken for nesting in another; the store wants one row per function.
/// Under `sync`; each process's spans are copied under its own lock.
let private addedUpByFunction
  (fns : System.Collections.Generic.Dictionary<System.Guid, ProcessSpans>)
  : List<RT.Hash * FnCost> =
  fns.Values
  |> List.ofSeq
  |> List.collect (fun spans ->
    lock spans (fun () ->
      spans.Table
      |> Seq.map (fun (KeyValue(hash, span)) -> hash, span.cost)
      |> List.ofSeq))
  |> Seq.groupBy fst
  |> Seq.map (fun (hash, costs) ->
    let costs = costs |> Seq.map snd |> List.ofSeq
    hash,
    { calls = costs |> List.sumBy (fun c -> c.calls)
      ticks = costs |> List.sumBy (fun c -> c.ticks)
      slowest = costs |> List.map (fun c -> c.slowest) |> List.max })
  |> List.ofSeq


/// The OS process running a trace: its pid, and when it started, so a pid the OS has since
/// handed to another process does not count as the run's.
module Owner =
  let private startOf (pid : int64) : Option<string> =
    try
      if System.OperatingSystem.IsLinux() then
        // Field 22 of /proc/<pid>/stat, counted from after the `)` that ends the command name,
        // which may itself hold spaces.
        let stat = System.IO.File.ReadAllText $"/proc/{pid}/stat"
        Some(stat.Substring(stat.LastIndexOf ')' + 2).Split(' ')[19])
      else
        let p = System.Diagnostics.Process.GetProcessById(int pid)
        Some(string (p.StartTime.ToUniversalTime().Ticks))
    with _ ->
      None

  let private me : Lazy<Option<int64 * string>> =
    lazy
      (let pid = int64 System.Environment.ProcessId
       startOf pid |> Option.map (fun start -> pid, start))

  let current () : Option<int64 * string> = me.Force()

  let alive (pid : int64) (start : string) : bool = startOf pid = Some start

  let params' () : List<string * Microsoft.Data.Sqlite.SqliteParameter> =
    match current () with
    | Some(pid, start) ->
      [ "ownerPid", Sql.int64 pid; "ownerStart", Sql.string start ]
    | None -> [ "ownerPid", Sql.dbnull; "ownerStart", Sql.dbnull ]


/// Keeps the trace tables bounded: after a store, the oldest traces past the caps go, except
/// one a RUNNING, suspended or pinned run needs (its log is what `resume` replays, and a
/// running one is still being written; a run whose process is gone is marked `lost` first and
/// goes like any other) and the newest run of each of the most recent entries,
/// which the count cap alone never drops. `trace.keep` is how many traces to keep (200 unset;
/// a served request is one), `trace.maxMb` how many megabytes they may hold, input, logged
/// calls and captured blobs together (256 unset); 0 disables a cap. Both are store config keys the
/// host reads at startup (`caps`). A pass runs at most every ten seconds, since a `serve`
/// stores a trace per request. The manual `traces prune|delete|clear` go through here too, so
/// a run and its log go together, always.
module TraceRetention =
  open LibDB.Sqlite

  /// When the last pass ran: the ten-second spacing is per process, whatever its runs.
  let mutable private lastPass = System.DateTime.MinValue

  /// This process's caps, from the store's `trace.maxEvents`, `trace.keep` and `trace.maxMb` as the
  /// host read them (a missing or unparseable value keeps the default).
  let caps
    (maxEvents : Option<string>)
    (keepTraces : Option<string>)
    (maxMb : Option<string>)
    : RT.Tracing.Caps =
    let parse (v : string) : Option<int64> =
      match System.Int64.TryParse v with
      | true, n when n >= 0L -> Some n
      | _ -> None
    { maxEvents =
        maxEvents
        |> Option.bind (fun v ->
          match System.Int32.TryParse v with
          | true, n when n >= 0 -> Some n
          | _ -> None)
        |> Option.defaultValue RT.Tracing.defaultCaps.maxEvents
      keep =
        keepTraces
        |> Option.bind parse
        |> Option.defaultValue RT.Tracing.defaultCaps.keep
      maxBytes =
        maxMb
        |> Option.bind parse
        |> Option.map (fun n -> n * 1024L * 1024L)
        |> Option.defaultValue RT.Tracing.defaultCaps.maxBytes
      record = None }

  /// Test seam: let the next store's pass run however recently the last one did.
  let resetSpacingForTesting () : unit = lastPass <- System.DateTime.MinValue

  /// Every table keyed by `trace_id`. A row in one of them outlives its trace with nothing that
  /// can ever read it again, so a table added here is dropped by both the delete and the sweep.
  let perTraceTables =
    [ "trace_fn_calls"
      "trace_fns"
      "trace_loops"
      "trace_blobs"
      "trace_cli_invocations" ]

  /// Delete these runs: their calls and their rows.
  let deleteTraces (store : Store) (ids : List<string>) : unit =
    match ids with
    | [] -> ()
    | _ ->
      let ps = ids |> List.map (fun id -> [ "id", Sql.string id ])
      Sql.executeTransactionSync
        store
        ((perTraceTables
          |> List.map (fun table -> $"DELETE FROM {table} WHERE trace_id = @id", ps))
         @ [ "DELETE FROM traces WHERE id = @id", ps ])
      |> ignore<List<int>>

  /// Delete the rows whose trace is gone: what an older `traces delete --all` left behind,
  /// since it missed `trace_blobs` (and `trace_loops` before that). Only the manual `traces
  /// delete` forms call it, so a traced run pays nothing for it.
  let sweepOrphans (store : Store) : unit =
    Sql.executeTransactionSync
      store
      (perTraceTables
       |> List.map (fun table ->
         $"DELETE FROM {table} WHERE trace_id NOT IN (SELECT id FROM traces)",
         [ [] ]))
    |> ignore<List<int>>

  /// Give the pages the deletes freed back to the disk once they are over a quarter of the
  /// file. SQLite only reuses free pages, so otherwise the file stays at its largest. `VACUUM`
  /// rewrites the whole store, hence the quarter, and only the manual `traces delete` forms
  /// call it, not retention.
  let vacuumIfMostlyFree (store : Store) : unit =
    let worth =
      Sql.query
        store
        "SELECT 1 AS n FROM pragma_freelist_count, pragma_page_count
         WHERE freelist_count * 4 > page_count"
      |> Sql.executeExists
    if worth then Sql.query store "VACUUM" |> Sql.executeStatement

  /// How many entries the floor protects. Without a bound the floor grows with every entry
  /// there has ever been, and an entry is a concrete path: `keep = 20` kept 120 traces after a
  /// server answered 100 distinct paths, every one of them the newest of its own entry.
  let floorEntries = 20

  /// Mark `lost` each running trace whose process is gone, so retention can drop it. A row with
  /// no owner (a served request, or one written before owners were kept) is left as it is.
  let markLost (store : Store) : unit =
    let gone =
      Sql.query
        store
        "SELECT id, owner_pid, owner_start FROM traces
         WHERE status = 'running' AND owner_pid IS NOT NULL AND owner_start IS NOT NULL"
      |> Sql.executeRows (fun read ->
        read.string "id", read.int64 "owner_pid", read.string "owner_start")
      |> List.filter (fun (_, pid, start) -> not (Owner.alive pid start))

    if not (List.isEmpty gone) then
      let updated =
        NodaTime.Text.InstantPattern.ExtendedIso.Format(NodaTime.Instant.now ())
      Sql.executeTransactionSync
        store
        [ "UPDATE traces SET status = 'lost', updated = @updated
           WHERE id = @id AND status = 'running'
             AND owner_pid = @pid AND owner_start = @start",
          gone
          |> List.map (fun (id, pid, start) ->
            [ "id", Sql.string id
              "updated", Sql.string updated
              "pid", Sql.int64 pid
              "start", Sql.string start ]) ]
      |> ignore<List<int>>

  /// Drop the oldest traces past `keepTraces` and `bytes` (`None`: no cap on that axis), never
  /// one a running, suspended or pinned run needs, never the newest over the byte cap alone, and
  /// never the newest run of an entry over the COUNT cap alone. Returns how many went.
  ///
  /// The last of those is the floor classic had as "the last 10 traces per route": without it,
  /// a `serve` under load writes a trace per request and evicts the `eval` you were working on
  /// within `trace.keep` requests. The entry is the trace's `handler_desc` (`eval`,
  /// `run <file>`, `GET /path`) with any query string cut off, so `/search?q=a` and
  /// `/search?q=b` are one entry rather than two. A path is still an entry of its own, so the
  /// floor covers only the `floorEntries` most recent entries. The BYTE cap still applies to a
  /// floored trace: one huge recording should not be kept forever because it is the newest of
  /// its kind.
  let prune
    (store : Store)
    (keepTraces : Option<int64>)
    (bytes : Option<int64>)
    : int =
    markLost store
    // Newest first, with each trace's byte weight (its own `bytes` column), whether it is
    // suspended or pinned, and its entry.
    let rows =
      Sql.query
        store
        "SELECT t.id AS id, t.bytes AS bytes,
                (t.status IN ('running', 'suspended') OR t.pinned = 1) AS needed,
                CASE
                  WHEN INSTR(t.handler_desc, '?') > 0
                  THEN SUBSTR(t.handler_desc, 1, INSTR(t.handler_desc, '?') - 1)
                  ELSE t.handler_desc
                END AS entry
         FROM traces t ORDER BY t.timestamp DESC, t.rowid DESC"
      |> Sql.executeRows (fun read ->
        read.string "id",
        read.int64 "bytes",
        read.int "needed" = 1,
        read.string "entry")
    // Walk newest to oldest, keeping until a cap is hit; everything older goes. The newest
    // stays even over the byte cap alone, so a run's own trace survives its own store.
    //
    // A run that cannot be dropped counts toward the COUNT cap -- `trace.keep` is a promise
    // about how many runs are here -- but not toward the BYTE cap. Counting its bytes would
    // let a handful of big pinned runs fill `trace.maxMb` on their own and evict every
    // ordinary run behind them, forever, which is the opposite of what pinning one asks for.
    let doomed =
      rows
      |> List.mapFold
        (fun (seenCount, seenBytes, entries) (id, bytes', needed, entry) ->
          let seenCount = seenCount + 1L
          let seenBytes = if needed then seenBytes else seenBytes + bytes'
          let newestOfEntry =
            Set.count entries < floorEntries && not (Set.contains entry entries)
          let entries = if newestOfEntry then Set.add entry entries else entries
          let overCount =
            match keepTraces with
            | Some n -> seenCount > n && not newestOfEntry
            | None -> false
          let overBytes =
            match bytes with
            | Some n -> seenBytes > n && seenCount > 1L
            | None -> false
          let isDoomed = (overCount || overBytes) && not needed
          (if isDoomed then Some id else None), (seenCount, seenBytes, entries))
        (0L, 0L, Set.empty)
      |> fst
      |> List.choose identity
    deleteTraces store doomed
    List.length doomed

  /// The pass after a store: at most every ten seconds, and only when a cap is exceeded. Both
  /// caps are checked from one read of `traces`, whatever the trace count; an early version
  /// skipped the byte check below 50 traces, so twelve traces held 790 MB under a 256 MB cap.
  let run (store : Store) (caps : RT.Tracing.Caps) : int =
    if caps.keep = 0L && caps.maxBytes = 0L then
      0
    else
      let now = System.DateTime.UtcNow
      if (now - lastPass).TotalSeconds < 10.0 then
        0
      else
        let (count, total) =
          Sql.query
            store
            "SELECT COUNT(*) AS n, COALESCE(SUM(bytes), 0) AS b FROM traces"
          |> Sql.executeRow (fun read -> read.int64 "n", read.int64 "b")
        let overCount = caps.keep > 0L && count > caps.keep
        let overBytes = caps.maxBytes > 0L && total > caps.maxBytes
        if not overCount && not overBytes then
          0
        else
          lastPass <- now
          let cap (n : int64) = if n = 0L then None else Some n
          prune store (cap caps.keep) (cap caps.maxBytes)


/// Store trace data to SQLite.
module TraceStorage =
  open LibDB.Sqlite

  /// Where `prepareDvalForStorage` keeps a blob captured after its trace was stored, such as a
  /// served response's body: in `trace_blobs` under that trace, counted in what it weighs. Only a
  /// blob the trace did not already hold adds to the weight.
  let keepBytesIn
    (store : Store)
    (traceId : System.Guid)
    : string -> byte[] -> unit =
    fun hash bytes ->
      // One write: the blob, and the weight only when the blob was new to this trace.
      Sql.executeTransactionSync
        store
        [ "INSERT OR IGNORE INTO trace_blobs (trace_id, hash, bytes)
           VALUES (@traceId, @hash, @bytes)",
          [ [ "traceId", Sql.string (string traceId)
              "hash", Sql.string hash
              "bytes", Sql.bytes bytes ] ]
          "UPDATE traces SET bytes = bytes + @n WHERE id = @traceId AND changes() > 0",
          [ [ "traceId", Sql.string (string traceId)
              "n", Sql.int64 (int64 bytes.Length) ] ] ]
      |> ignore<List<int>>


  /// Serialize a list of args as a single Dval (DList Unknown args) so
  /// the binary writer can roundtrip the whole sequence in one blob.
  /// `Unknown` value type is fine — args don't carry coherent type
  /// info at the trace boundary, and the reader just unwraps the list.
  let private serializeArgs (args : List<RT.Dval>) : byte[] =
    let asList = RT.DList(LibExecution.ValueType.unknownTODO, RT.Items(args))
    BinarySer.RT.Dval.serialize "trace_fn_calls.args" asList

  let private serializeDval (id : string) (dv : RT.Dval) : byte[] =
    BinarySer.RT.Dval.serialize id dv

  /// What one write holds: the calls, each with its arguments serialized and its result's
  /// hash, the blobs they need, and what all that weighs.
  type Batch =
    { calls : List<CompletedEvent * byte[] * string>
      blobs : List<string * byte[]>
      weight : int64 }

  /// Each call's arguments, and the hash of its result, with the results themselves by hash.
  ///
  /// Every result lives in the trace's blobs, once per distinct value, and its row holds the
  /// value's hash. A type check reads the same items and gets the same small answers over and
  /// over, so most rows of a heavy trace share a handful of values.
  ///
  /// Stops at the first call that would take the batch past <param budget> bytes: its
  /// arguments, its result unless already kept, and the bytes it captured (<param captured>, one
  /// list per call). The count cap alone let ten thousand calls with big arguments fill gigabytes.
  let serializeEvents
    (budget : int64)
    (events : CompletedEvent[])
    (captured : List<string * byte[]>[])
    : Batch =
    let blobs = System.Collections.Generic.Dictionary<string, byte[]>()
    // A by-hash read that found its item is serialized once per hash asked: an item IS its
    // hash, so a later `Some` for the same hash is the same item. Anything else is serialized
    // every time, since a `None` can turn into the item later in the run.
    let foundByAsk = System.Collections.Generic.Dictionary<string, string>()
    let calls = ResizeArray()
    let mutable weight = 0L
    let mutable i = 0
    let mutable fits = true
    while fits && i < events.Length do
      let ev = events[i]
      let argsBytes = serializeArgs ev.args
      let ask =
        match ev.result with
        | RT.DEnum(_, _, _, "Some", [ _ ]) when
          Set.contains ev.fnName Redact.fromTheStore
          ->
          Some(ev.fnName + ":" + System.Convert.ToBase64String argsBytes)
        | _ -> None
      let known =
        match ask with
        | Some a ->
          match foundByAsk.TryGetValue a with
          | true, hash -> Some hash
          | _ -> None
        | None -> None
      let (hash, result) =
        match known with
        | Some hash -> hash, []
        | None ->
          let bytes = serializeDval "trace_fn_calls.result" ev.result
          let hash = Bytes.sha256Hex bytes
          hash, [ hash, bytes ]
      let fresh =
        (result @ captured[i])
        |> List.distinctBy fst
        |> List.filter (fun (h, _) -> not (blobs.ContainsKey h))
      let w =
        int64 argsBytes.Length
        + (fresh |> List.sumBy (fun (_, bytes) -> int64 bytes.Length))
      if weight + w > budget then
        fits <- false
      else
        for (h, bytes) in fresh do
          blobs[h] <- bytes
        ask |> Option.iter (fun a -> foundByAsk[a] <- hash)
        calls.Add((ev, argsBytes, hash))
        weight <- weight + w
        i <- i + 1
    { calls = List.ofSeq calls
      blobs = blobs |> Seq.map (fun kv -> kv.Key, kv.Value) |> List.ofSeq
      weight = weight }

  // Skip the INSERT when empty: fumble rejects zero-param-row prepared statements, hit when a
  // trace errors before any call fires.
  //
  // `parent_call_id` and `lambda_expr_id` stay NULL and `kind` stays 'builtin': the log is a
  // sequence of impure calls, not a tree of frames. The columns stay because `08-traces.sql`
  // has merged and is frozen.
  let private eventStatements
    (insert : string)
    (traceIdStr : string)
    (serializedEvents : List<CompletedEvent * byte[] * string>)
    =
    match serializedEvents with
    | [] -> []
    | _ ->
      [ $"{insert} INTO trace_fn_calls
          (trace_id, call_id, parent_call_id, kind, fn_hash,
           lambda_expr_id, args, result, duration_ms, process_id, seq, ord)
         VALUES
          (@traceId, @callId, NULL, 'builtin', @fnHash,
           NULL, @args, @result, @durationMs, @processId, @seq, @ord)",
        serializedEvents
        |> List.map (fun (ev, argsBytes, resultHash) ->
          [ "traceId", Sql.string traceIdStr
            "callId", Sql.string ev.callId
            "fnHash", Sql.string ev.fnName
            "args", Sql.bytes argsBytes
            // The hash of the result, which is in `trace_blobs`.
            "result", Sql.string resultHash
            "durationMs", Sql.int64 ev.durationMs
            "processId",
            (if ev.processId = System.Guid.Empty then
               Sql.string ""
             else
               Sql.string (string ev.processId))
            "seq", Sql.int64 ev.seq
            "ord", Sql.int64 ev.ord ]) ]

  let private blobStatements (traceIdStr : string) (blobs : List<string * byte[]>) =
    match blobs with
    | [] -> []
    | _ ->
      [ "INSERT OR REPLACE INTO trace_blobs (trace_id, hash, bytes)
         VALUES (@traceId, @hash, @bytes)",
        blobs
        |> List.map (fun (hash, bytes) ->
          [ "traceId", Sql.string traceIdStr
            "hash", Sql.string hash
            "bytes", Sql.bytes bytes ]) ]

  // HOW MANY TIMES EACH LOOP WENT ROUND. One row per loop, not per pass.
  //
  // This is the whole of what anyone asks of a recorded run's shape, and it is asked for one
  // reason: a view recomputes values by replaying, so it can only show the passes it REACHES.
  // Without this a run whose log was capped, or which was suspended mid-loop, reports "pass 3
  // of 3" about a loop that went round five times. A row per frame would be 8,523 of them for a
  // 2000-iteration loop.
  let private loopStatements
    (traceIdStr : string)
    (loopPasses : System.Collections.Generic.Dictionary<int64, int>)
    =
    match List.ofSeq loopPasses with
    | [] -> []
    | passes ->
      [ "INSERT OR REPLACE INTO trace_loops (trace_id, call_site, passes)
         VALUES (@traceId, @callSite, @passes)",
        passes
        |> List.map (fun (KeyValue(callSite, n)) ->
          [ "traceId", Sql.string traceIdStr
            "callSite", Sql.string (string callSite)
            "passes", Sql.int64 (int64 n) ]) ]

  // Which functions the run went through (`trace_fns`), by name AND by the hash the run actually
  // went through, with what it spent in each. `INSERT OR REPLACE`, not IGNORE: a resume rewrites
  // its trace in place, and its live half may have gone through a newer hash for a name already
  // there.
  let private fnStatements
    (store : Store)
    (traceIdStr : string)
    (fns : List<RT.Hash * FnCost>)
    =
    let micros (ticks : int64) : int64 =
      int64 (
        float ticks * 1_000_000.0 / float System.Diagnostics.Stopwatch.Frequency
      )
    match fns with
    | [] -> []
    | _ ->
      [ "INSERT OR REPLACE INTO trace_fns
           (trace_id, fn_name, fn_hash, calls, total_us, slowest_us)
         VALUES (@traceId, @fnName, @fnHash, @calls, @totalUs, @slowestUs)",
        fns
        |> List.map (fun (hash, cost) ->
          [ "traceId", Sql.string traceIdStr
            "fnName",
            Sql.string (fnNameToSimpleString store (RT.FQFnName.Package hash))
            "fnHash", Sql.string (string hash)
            "calls", Sql.int64 cost.calls
            "totalUs", Sql.int64 (micros cost.ticks)
            "slowestUs", Sql.int64 (micros cost.slowest) ]) ]

  /// Add the calls a running trace made since its last write, and where it stands in its
  /// functions and loops, to what is stored already. The row is the one the run made at its
  /// start; `store` rewrites the whole trace when the run ends. A call already stored is left
  /// alone, so a write that lands after a suspend's `store` changes nothing.
  let append
    (store : Store)
    (traceID : AT.TraceID.T)
    (batch : Batch)
    (fns : List<RT.Hash * FnCost>)
    (loopPasses : System.Collections.Generic.Dictionary<int64, int>)
    : unit =
    let traceIdStr = string traceID
    Sql.executeTransactionSync
      store
      (eventStatements "INSERT OR IGNORE" traceIdStr batch.calls
       @ fnStatements store traceIdStr fns
       @ loopStatements traceIdStr loopPasses
       @ blobStatements traceIdStr batch.blobs
       // weighed as it goes, so retention sees a run that never gets to its final store
       @ [ "UPDATE traces SET bytes = bytes + @n WHERE id = @traceId",
           [ [ "traceId", Sql.string traceIdStr; "n", Sql.int64 batch.weight ] ] ])
    |> ignore<List<int>>

  let store
    (store : Store)
    (traceID : AT.TraceID.T)
    (handlerDesc : string)
    (inputVarName : string)
    (inputDval : RT.Dval)
    /// The blobs the input captured, one per hash. Kept in `trace_blobs`, with the trace.
    (blobs : List<string * byte[]>)
    (batch : Batch)
    (fns : List<RT.Hash * FnCost>)
    /// How many times each loop went round, by the lambda's expression id.
    (loopPasses : System.Collections.Generic.Dictionary<int64, int>)
    (accountID : Option<System.Guid>)
    /// The branch the run ran on. A row that already says one keeps it: a resume on another
    /// branch is still a run recorded where it was.
    (branch : PT.BranchId)
    /// Wall clock for the whole run, from the tracer's own stopwatch.
    (durationMs : int64)
    /// The retention caps the pass after this store applies.
    (caps : RT.Tracing.Caps)
    /// How many of the run's calls are stored already; <param batch> holds the ones after them.
    (stored : int)
    : unit =
    let traceIdStr = string traceID
    let timestamp = NodaTime.Instant.now().ToString()
    let traceIdParam = [ "traceId", Sql.string traceIdStr ]

    let inputBytes = serializeDval "traces.input_value" inputDval

    let serializedEvents = batch.calls
    let blobs = blobs @ batch.blobs

    let accountIDSql =
      match accountID with
      | Some a -> Sql.uuid a
      | None -> Sql.dbnull

    // DELETE-before-INSERT on trace_fn_calls matches the upsert on traces, so re-running
    // store for a trace replaces rather than accumulates; with calls stored already, it adds
    // the rest. Input is stored inline on the row. account_id is nullable: anonymous /
    // outer-CLI runs leave it NULL.
    //
    // An UPSERT that names only the recorder's own columns, NOT `INSERT OR REPLACE`: the row
    // is usually already there, written by `Traces.create` when the run started, and it
    // carries the run's half -- status, fork lineage, pinned, and the timestamp of the START.
    // A REPLACE would silently default all of that away on every flush, and a flush happens
    // on every suspend.
    let baseStatements =
      [ "INSERT INTO traces
        (id, root_tlid, handler_desc, timestamp,
         input_name, input_value, account_id, status, updated, duration_ms, bytes, branch_id)
       VALUES
        (@id, 0, @handlerDesc, @timestamp,
         @inputName, @inputValue, @accountId, 'done', @timestamp, @durationMs, 0, @branchId)
       ON CONFLICT(id) DO UPDATE SET
         branch_id = COALESCE(traces.branch_id, excluded.branch_id),
         handler_desc = excluded.handler_desc,
         input_name = excluded.input_name,
         input_value = excluded.input_value,
         account_id = excluded.account_id,
         updated = excluded.updated,
         duration_ms = excluded.duration_ms",
        [ [ "id", Sql.string traceIdStr
            "handlerDesc", Sql.string handlerDesc
            "timestamp", Sql.string timestamp
            "inputName", Sql.string inputVarName
            "inputValue", Sql.bytes inputBytes
            "accountId", accountIDSql
            "branchId", Sql.string (string branch)
            "durationMs", Sql.int64 durationMs ] ] ]

    let replaced =
      if stored = 0 then
        [ "DELETE FROM trace_fn_calls WHERE trace_id = @traceId", [ traceIdParam ]
          "DELETE FROM trace_loops WHERE trace_id = @traceId", [ traceIdParam ]
          "DELETE FROM trace_blobs WHERE trace_id = @traceId", [ traceIdParam ] ]
      else
        []

    // What the trace weighs, counted once everything is written, since part of it may have
    // been written before: input, calls, blobs and the saved CLI input.
    let weight =
      [ "UPDATE traces SET bytes = LENGTH(input_value)
           + (SELECT COALESCE(SUM(LENGTH(args) + LENGTH(result)), 0)
              FROM trace_fn_calls WHERE trace_id = @traceId)
           + (SELECT COALESCE(SUM(LENGTH(bytes)), 0)
              FROM trace_blobs WHERE trace_id = @traceId)
           + COALESCE(
               (SELECT LENGTH(CAST(source AS BLOB)) + COALESCE(LENGTH(args), 0)
                FROM trace_cli_invocations WHERE trace_id = @traceId),
               0)
         WHERE id = @traceId",
        [ traceIdParam ] ]

    let _ =
      Sql.executeTransactionSync
        store
        (baseStatements
         @ replaced
         @ eventStatements
             (if stored = 0 then "INSERT" else "INSERT OR IGNORE")
             traceIdStr
             serializedEvents
         @ fnStatements store traceIdStr fns
         @ loopStatements traceIdStr loopPasses
         @ blobStatements traceIdStr blobs
         @ weight)
    TraceRetention.run store caps |> ignore<int>


/// Rewrite a Dval for the trace-storage boundary:
///   - DStream → DStreamStub (the live pull fn closes over this VM's
///     exeState; draining would consume the user's stream).
///   - DBytes(Ephemeral _) → DBytes(Persistent _), handing the bytes to <param keep> so the
///     trace survives the producing VM.
///   - DBytes(Persistent _) stays, and its bytes, read with <param read>, go to <param keep>
///     too: a saved value's bytes are dropped from `package_blobs` by `pm-sweep-blobs` once no
///     value points at them.
/// So the trace keeps every blob it holds (`trace_blobs`). Recursion and container rebuilding
/// are handled by `Dval.rewriteWith`, so nested values (inside lists, records, closures, ...)
/// are handled just like top-level ones.
let private prepareWith
  (read : string -> Option<byte[]>)
  (keep : string -> byte[] -> unit)
  (dv : RT.Dval)
  : RT.Dval =
  let promoteBytes = Bytes.promoteEphemeralLeaf keep
  dv
  |> RT.Dval.rewriteWith (fun dv ->
    match dv with
    | RT.DStream impl -> Some(RTToDT.Dval.streamStubDT impl)
    | RT.DBytes(RT.Persistent(hash, _)) ->
      read hash |> Option.iter (keep hash)
      None
    | _ -> promoteBytes dv)

let prepareDvalForStorage
  (store : Store)
  (keep : string -> byte[] -> unit)
  (dv : RT.Dval)
  : RT.Dval =
  prepareWith (LibDB.RuntimeTypes.Bytes.get store) keep dv


/// Walk every captured Dval through [prepareDvalForStorage]. Mutates <param events> in place;
/// returns the prepared input dval, the blobs the input keeps, and the blobs each call keeps.
let private prepareTraceForStorage
  (store : Store)
  (inputDval : RT.Dval)
  (events : CompletedEvent[])
  : RT.Dval * List<string * byte[]> * List<string * byte[]>[] =
  // Each saved blob is read once, however many calls hold it.
  let saved = System.Collections.Generic.Dictionary<string, Option<byte[]>>()
  let read hash =
    match saved.TryGetValue hash with
    | true, bytes -> bytes
    | _ ->
      let bytes = LibDB.RuntimeTypes.Bytes.get store hash
      saved[hash] <- bytes
      bytes
  let collect () =
    let blobs = ResizeArray<string * byte[]>()
    let prep = prepareWith read (fun hash bytes -> blobs.Add((hash, bytes)))
    prep, blobs
  let (prepInput, inputBlobs) = collect ()
  let preparedInput = prepInput inputDval
  let captured =
    events
    |> Array.mapi (fun i ev ->
      let (prep, blobs) = collect ()
      events[i] <-
        { ev with args = ev.args |> List.map prep; result = prep ev.result }
      List.ofSeq blobs)
  (preparedInput, List.ofSeq inputBlobs |> List.distinctBy fst, captured)


/// The bytes the calls may still take: what `maxBytes` leaves after <param written>.
let private budget (state : TracerState) (written : int64) : int64 =
  if state.maxBytes = 0L then System.Int64.MaxValue else state.maxBytes - written


/// Shared helper: store a trace to SQLite with error handling. Runs
/// every captured Dval through [prepareTraceForStorage] first —
/// stubs DStream values and promotes ephemeral blob bytes so the
/// trace survives the producing VM.
let private storeTrace
  (store : Store)
  (caps : RT.Tracing.Caps)
  (traceID : AT.TraceID.T)
  (handlerDesc : string)
  (inputVarName : string)
  (inputDval : RT.Dval)
  (state : TracerState)
  (stored : int)
  (exeState : RT.ExecutionState)
  : unit =
  // Trace detail OFF must be a true no-op: `prepareTraceForStorage` (below) hashes every captured
  // ephemeral blob, and a request body can be megabytes. Bail here so neither the walk nor the store
  // runs. This is the single choke point for both the sqlite and CLI tracers (the serve uses the CLI one).
  if TraceDetail.forRun store caps = TraceDetail.Off then
    ()
  else

    let traceIdStr = string traceID
    use _span = Telemetry.span "trace.store" [ "traceId", traceIdStr ]
    // A copy taken under the lock: a run suspended by Ctrl-C stores while its processes may
    // still be recording, and the copy is what gets prepared and written.
    let struct (events, dropped, nextSeq, fns, loopPasses, written) =
      lock state.sync (fun () ->
        struct (state.events.GetRange(stored, state.events.Count - stored).ToArray(),
                state.dropped,
                state.nextSeq,
                addedUpByFunction state.fns,
                System.Collections.Generic.Dictionary(state.loopPasses),
                (if stored = 0 then 0L else state.written)))
    try
      let (preparedInput, blobs, captured) =
        prepareTraceForStorage store inputDval events
      let batch = TraceStorage.serializeEvents (budget state written) events captured
      let cut = events.Length - batch.calls.Length
      let missed = dropped + cut
      if missed > 0 then
        Telemetry.event
          "trace.truncated"
          [ "kept", string batch.calls.Length; "dropped", string missed ]
      // A truncated trace carries a final marker row rather than just ending. Without it the trace
      // reads as complete, and "the call I'm looking for isn't here" is indistinguishable from "it
      // never happened" -- which is the one thing a debugging aid must never be ambiguous about.
      let batch : TraceStorage.Batch =
        if missed = 0 then
          batch
        else
          let why =
            if cut > 0 || state.full then
              $"over trace.maxMb {state.maxBytes / (1024L * 1024L)}"
            else
              $"cap {state.maxEvents}, raise with `dark config set trace.maxEvents`"
          let marker =
            TraceStorage.serializeEvents
              System.Int64.MaxValue
              [| { callId = newCallId ()
                   fnName =
                     $"trace truncated: {missed} further calls not recorded ({why})"
                   args = []
                   result = RT.DUnit
                   durationMs = 0L
                   processId = System.Guid.Empty
                   seq = nextSeq
                   ord = -1L } |]
              [| [] |]
          { calls = batch.calls @ marker.calls
            blobs = batch.blobs @ marker.blobs
            weight = batch.weight + marker.weight }
      TraceStorage.store
        store
        traceID
        handlerDesc
        inputVarName
        preparedInput
        blobs
        batch
        fns
        loopPasses
        exeState.accountID
        exeState.branchId
        state.elapsed.ElapsedMilliseconds
        caps
        stored
      lock state.sync (fun () ->
        state.written <- written + batch.weight
        if cut > 0 then state.full <- true)
    with ex ->
      let inner =
        match ex.InnerException with
        | null -> ""
        | e -> $" ({e.Message})"
      System.Console.Error.WriteLine
        $"warning: could not store the trace: {ex.Message}{inner}"
      Telemetry.event
        "trace.storeFailed"
        [ "traceId", traceIdStr
          "exception", ex.GetType().FullName
          "message", ex.Message ]


/// Write what <param state> has recorded from call <param from> on, beside what is stored,
/// a thousand calls at a time, so a full log is never copied and serialized at once. Answers
/// where the next write starts. A failed write is reported and retried next time. Once the
/// trace is full nothing more is written, and the run's last store marks it truncated.
let private flushSoFar
  (store : Store)
  (traceID : AT.TraceID.T)
  (state : TracerState)
  (from : int)
  : int =
  let upTo = lock state.sync (fun () -> state.events.Count)
  let rec write (from : int) : int =
    if from >= upTo || state.full then
      from
    else
      let struct (events, fns, loopPasses, written) =
        lock state.sync (fun () ->
          struct (state.events.GetRange(from, min 1000 (upTo - from)).ToArray(),
                  addedUpByFunction state.fns,
                  System.Collections.Generic.Dictionary(state.loopPasses),
                  state.written))
      let result =
        try
          let (_, _, captured) = prepareTraceForStorage store RT.DUnit events
          let batch =
            TraceStorage.serializeEvents (budget state written) events captured
          TraceStorage.append store traceID batch fns loopPasses
          lock state.sync (fun () ->
            state.written <- state.written + batch.weight
            if batch.calls.Length < events.Length then state.full <- true)
          Ok batch.calls.Length
        with ex ->
          Error ex
      match result with
      | Ok kept -> write (from + kept)
      | Error ex ->
        Telemetry.event
          "trace.flushFailed"
          [ "traceId", string traceID; "message", ex.Message ]
        from
  write from


let createCliTracer
  (store : Store)
  (caps : RT.Tracing.Caps)
  (traceID : AT.TraceID.T)
  (description : string)
  (inputVarName : string)
  (inputDval : RT.Dval)
  : T =
  let state = newState caps ""

  // With detail off, collect nothing. `storeTrace` refuses to write in that case, so installing the
  // hooks anyway means building an event per frame and holding every argument and result alive for the
  // whole run, to discard all of it at the end.
  //
  // `Exe.noTracing` leaves everything off, which also lets the interpreter skip its own per-frame
  // per-frame bookkeeping rather than just calling no-op hooks.
  if TraceDetail.forRun store caps = TraceDetail.Off then
    { enabled = false
      executionTracing = Exe.noTracing
      storeTraceResults = fun _ -> ()
      flushSoFar = fun from -> from
      storeAfter = fun _ _ -> () }
  else
    { enabled = true
      executionTracing = executionTracingFor store state System.Guid.Empty
      storeTraceResults =
        storeTrace store caps traceID description inputVarName inputDval state 0
      flushSoFar = flushSoFar store traceID state
      storeAfter =
        storeTrace store caps traceID description inputVarName inputDval state }


/// A CLI tracer that replays a stored log: every effectful call whose `(process, ordinal)` the
/// log has is answered from it rather than performed, and the run records as it goes, so the
/// stored trace ends up as the replayed prefix plus whatever ran live after it.
///
/// The process ids in the log are the recorded run's; a resumed run's processes are new. A child
/// started by `Exec.spawn` is matched through its parent: the recorded spawn at the same step
/// names the recorded child in the handle it returned. Not by where the child first appears in
/// the log: the log is in completion order, and a child on another core can finish its first call
/// before the parent's spawn has been logged. Every other process (a script's expressions, one
/// after another) is matched to the next recorded process in the order they first appear in the
/// log (`forProcess`). Anything past the recorded list replays nothing.
let createReplayTracer
  (store : Store)
  (caps : RT.Tracing.Caps)
  (traceID : AT.TraceID.T)
  (description : string)
  (inputVarName : string)
  (inputDval : RT.Dval)
  (log : List<System.Guid * int64 * RT.Tracing.ReplayStep * RecordedCall>)
  (recordedAt : Option<System.DateTime>)
  : T =
  let state = newState caps ((string (AT.TraceID.toUUID traceID)).Substring(0, 8))
  // Each recorded spawn's child, by the process that spawned it and the spawn's ordinal.
  let spawnedAt =
    log
    |> List.choose (fun (pid, ord, _, recorded) ->
      recorded.spawned |> Option.map (fun child -> struct (pid, ord), child))
    |> Map.ofList
  let spawned = spawnedAt |> Map.values |> Set.ofSeq
  // The recorded processes, in the order they first appear in the log. `Guid.Empty` is NOT one
  // of them: those rows are the unscheduled root's, seeded below and answered through the root
  // hooks. Leaving it in the list would hand the FIRST spawned child the root's rows, and the
  // child's own log would never be reached (its first call would answer with the root's first
  // answer, which is how a replayed spawn came back with a fresh uuid). Spawned children are
  // not in it either: they are matched through their spawn.
  let mutable unmatched =
    log
    |> List.map (fun (pid, _, _, _) -> pid)
    |> List.distinct
    |> List.filter (fun pid ->
      pid <> System.Guid.Empty && not (Set.contains pid spawned))
  let replays = state.matched
  replays[System.Guid.Empty] <- System.Guid.Empty
  // A run nobody scheduled recorded under `Guid.Empty`, and a resume nobody schedules asks
  // under it too, through the root hooks below, so those rows answer directly as well as
  // through the matching.
  for (pid, ord, answer, recorded) in log do
    if pid = System.Guid.Empty then
      state.replay[struct (System.Guid.Empty, ord)] <- answer
      state.expected[struct (System.Guid.Empty, ord)] <- recorded
  let seed (pid : System.Guid) (recorded : System.Guid) : unit =
    replays[pid] <- recorded
    for (rpid, ord, answer, call) in log do
      if rpid = recorded then
        state.replay[struct (pid, ord)] <- answer
        state.expected[struct (pid, ord)] <- call
  let rec tracingFor
    (parent : System.Guid)
    (pid : System.Guid)
    : RT.Tracing.Tracing =
    lock state.sync (fun () ->
      // A spawn runs inside the parent's call, so the parent's latest ordinal is the spawn's.
      let viaSpawn =
        match replays.TryGetValue parent, state.ordinals.TryGetValue parent with
        | (true, recordedParent), (true, next) ->
          Map.tryFind (struct (recordedParent, next.Value - 1L)) spawnedAt
        | _ -> None
      match viaSpawn, unmatched with
      | Some recorded, _ -> seed pid recorded
      | None, recorded :: rest ->
        unmatched <- rest
        seed pid recorded
      | None, [] -> ())
    { executionTracingFor store state pid with
        forProcess = tracingFor pid
        resumeRecordedAt = recordedAt }
  { enabled = true
    // The root's own hooks (the CLI's process, which makes no effectful calls of its own in a
    // script; the expressions are child processes and go through `forProcess`).
    executionTracing =
      { executionTracingFor store state System.Guid.Empty with
          forProcess = tracingFor System.Guid.Empty
          resumeRecordedAt = recordedAt }
    storeTraceResults =
      storeTrace store caps traceID description inputVarName inputDval state 0
    // A resume's stored log is the recorded run's until the resume ends and rewrites it, so
    // nothing is added to it on the way.
    flushSoFar = fun from -> from
    storeAfter =
      fun _ ->
        storeTrace store caps traceID description inputVarName inputDval state 0 }


/// One frame the replay walked: what made it, what it runs, and what it was given.
///
/// `valuesKept` is false outside the window a view holds, where a frame is counted but its
/// values are not, so the view can still say how many iterations there were.
type ViewFrame =
  {
    parent : System.Guid
    executionPoint : RT.ExecutionPoint
    /// What this entry was given, in order. Paired with the declaration's parameter names when
    /// shown, so an iteration can say `n = 4` rather than leaving a reader to infer it. Dropped
    /// with the values when the frame falls out of the window.
    args : List<RT.Dval>
    /// Replay keeps the return value for as long as it keeps the arguments.
    result : Option<RT.Dval>
    /// The order this frame was pushed, across the whole view.
    ///
    /// The frames come back from a dictionary, whose iteration order is not a promise, and a
    /// count within one site cannot order frames at different sites. This is the one thing that
    /// says what happened first, and it is what numbers a loop's iterations.
    ord : int
    valuesKept : bool
  }


/// A tracer for VIEWING a run: every effectful call is answered by its name and arguments from
/// that run's log, none is performed, and every expression's value is collected on the way.
/// Classic called this Preview. Nothing is written: a view is not itself a run.
///
/// The key is `(name, arguments)` rather than the `(process, ordinal)` a resume uses, and for
/// the reason classic had: a view has to survive the code having moved on. Add a call in the
/// middle and every ordinal after it shifts, so an ordinal-keyed view would go blank from
/// there; a name-and-arguments key still answers every call you did not touch.
///
/// Classic then took the last write for a key (`DISTINCT ON ... ORDER BY timestamp DESC`). We do
/// not: a key holds a QUEUE and a lookup consumes one, so the n-th call gets the n-th recorded
/// answer. Last-write-wins served `Uuid.generate ()` the same value twice, and a run that made
/// ten uuids showed one of them ten times. The code below says it at more length.
///
/// `collected` is where the values land, keyed by (frame, source expression id). `frames` is
/// the frame tree the replay walked, which is what turns those values from a flat bag into
/// something a reader can navigate: a loop's passes are the sibling frames that share a parent
/// and a lambda id, in the order they ran.
///
/// `lastByExpr` is the flat view every current consumer still wants: one value per expression,
/// the last one executed. It is kept as the run goes rather than derived from `collected`
/// afterwards, because a dictionary does not iterate in insertion order and "the last pass" is
/// exactly what would be lost.
/// A cheap identity for the SITE a frame belongs to: the thing a trace can enter more than once.
///
/// For a lambda that is its own expression id, so the iterations of `List.map (fun x -> ...)`
/// share one. For a function it is a hash of its name, so the entries of a recursion, or of a
/// function a loop called once per iteration, share one too. Those are the same idea and
/// counting them is the same counting, which is why there is one key rather than two.
///
/// Not `string ep`: an `ExecutionPoint.Lambda` carries its parent, so formatting one walks and
/// allocates the whole chain, once per frame.
///
/// The function case is a structural hash, so two different functions called from ONE frame
/// could in principle collide and share a counter. The effect would be a wrong iteration number
/// on a call that is not a loop, where the number is not shown; the frame ids stay distinct
/// either way.
let siteKeyOf (ep : RT.ExecutionPoint) : int64 =
  match ep with
  | RT.ExecutionPoint.Source -> 0L
  | RT.ExecutionPoint.Lambda(_, lambdaExprId, _) -> int64 lambdaExprId
  | RT.ExecutionPoint.Function name -> int64 (hash name)


let createViewTracer
  (rows : List<string * byte[] * RT.Dval>)
  (collected :
    System.Collections.Generic.Dictionary<struct (System.Guid * int64), RT.Dval>)
  (frames : System.Collections.Generic.Dictionary<System.Guid, ViewFrame>)
  (lastByExpr : System.Collections.Generic.Dictionary<int64, RT.Dval>)
  /// Iterations to keep BESIDES the window, as (which site, which iteration, counting from 0).
  /// This is how one in the middle of a long loop is reached: the view runs again asking for
  /// it. Empty for an ordinary view.
  (focus : List<struct (int64 * int)>)
  /// False while the run is still going, or when it stopped before it could say: its log is
  /// only the part written so far, so a call past its end has not happened yet.
  (logIsWhole : bool)
  : T =
  // Every recorded result for a key, in the order it was recorded, rather than just the last.
  //
  // The key is (name, arguments), which is classic's and survives the code moving. What it does
  // NOT do on its own is tell two identical calls apart: `Uuid.generate ()` called twice has
  // one key and two answers, and last-write-wins served the second one to both callers. A run
  // that made ten different uuids showed one value, ten times, with no error and no marker.
  //
  // So the answers are a queue per key and a lookup CONSUMES one. The n-th call gets the n-th
  // recorded result, which is what a reader is looking at.
  //
  // When the queue runs out the last recorded value is served again. That is the old behaviour,
  // kept deliberately: replaying against code that now calls something more times than the
  // recording did should degrade to a repeated value rather than stop the whole view.
  //
  // Not for a log that is not whole. There a missing answer means the run had not got that far,
  // and serving the last one again spins a loop that polls an effect forever.
  let answers =
    System.Collections.Generic.Dictionary<string, System.Collections.Generic.Queue<RT.Dval>>()
  let lastAnswer = System.Collections.Generic.Dictionary<string, RT.Dval>()
  for (name, argsBytes, result) in rows do
    let key = name + "\u0000" + System.Convert.ToBase64String argsBytes
    let q =
      match Lookup.tryFindV key answers with
      | ValueSome q -> q
      | ValueNone ->
        let q = System.Collections.Generic.Queue<RT.Dval>()
        answers[key] <- q
        q
    q.Enqueue result
    lastAnswer[key] <- result

  // The queues are consumed, so two processes of a viewed run must not race on them.
  let answersGate = obj ()

  let lookup (name : string) (args : RT.Dval[]) : RT.Tracing.ReplayStep voption =
    // A race is waited out for real: the processes it waits on are viewed too.
    if
      Set.contains name Redact.performAgain
      || name = "execAwaitWithin"
      || name = "execSelect"
    then
      // Serving these is what `performAgain` exists to prevent: a spawn's recorded result is a
      // handle to a process that no longer exists, so serving it makes the next `await` fail.
      // They are made again instead. A spawned child inherits this tracer, so it is viewed too
      // and nothing it does reaches the world either.
      ValueSome RT.Tracing.ReplayStep.PerformOnce
    else
      // The same shape the recorder wrote: one `DList` blob of the arguments.
      // Match unsaved Bytes by their hash, as recording does. Only the lookup key changes;
      // the live arguments keep their bytes, and viewing writes nothing to the store.
      let args =
        RT.DList(LibExecution.ValueType.unknownTODO, RT.Items(List.ofArray args))
      let savedBytes dv =
        match dv with
        | RT.DBytes(RT.Ephemeral eph) ->
          Some(RT.DBytes(RT.Persistent(eph.ContentHash, int64 eph.count)))
        | _ -> None
      let keyArgs = RT.Dval.rewriteWith savedBytes args
      let argsBytes = BinarySer.RT.Dval.serialize "trace_fn_calls.args" keyArgs
      let key = name + "\u0000" + System.Convert.ToBase64String argsBytes
      lock answersGate (fun () ->
        match Lookup.tryFindV key answers with
        | ValueSome q when q.Count > 0 ->
          ValueSome(RT.Tracing.ReplayStep.Serve(q.Dequeue()))
        | _ ->
          // Either the code now makes this call more often than the recording did, or it never
          // made it at all. The first degrades to the last recorded value; the second has no
          // answer and the view stops there and says which call stopped it.
          if logIsWhole then
            Lookup.tryFindV key lastAnswer
            |> ValueOption.map RT.Tracing.ReplayStep.Serve
          else
            ValueNone)

  // Which iterations of one call site keep their values: the first few and the last few.
  //
  // Without a bound the values scale with the RUN rather than with what can be shown: `fib 20`
  // pushes about twenty-two thousand frames. The first N and the last N is ten frames a site
  // however many times it goes round, and it is the pair people actually compare -- how the
  // loop started against how it ended. A flat "first twenty" could not show the end of a long
  // loop at all, which is the half most often worth seeing.
  //
  // Anything in between is reached by asking for it: `focus` below replays again keeping that
  // one iteration, which costs what opening the trace costs. So nothing is unreachable, and
  // what is held at once is bounded by the window rather than by the loop.

  let headKept = 5
  let tailKept = 5

  // which call site -> how many frames have been seen there, across the whole view
  //
  // The site ALONE, with no parent in the key, because that is what every consumer means by a
  // site: `loopsOf` groups a function's passes by `callSite` and nothing else ("this is one
  // grouping key, not two"), `siteKeyOf` is built so recursion's entries share one key, and
  // `focus` below names an iteration by (site, index). Keying this by (parent, site) instead
  // made two things answer the same question differently, and the cost landed on recursion:
  // every recursive call has a DIFFERENT parent frame, so every call was the first at its own
  // key, `inHead` was always true, and nothing was ever evicted. `fib 20`'s twenty-two thousand
  // frames all kept their arguments and values. That is the quadratic: not the frame count, but
  // a window that recursion could never fall out of.
  //
  // What it means when one loop runs more than once: its passes merge into a single numbered
  // sequence in execution order, so a `List.map` inside a function called twice reads as one
  // loop of 2N rather than two of N. That is already what the page shows, since `loopsOf`
  // merges them; this makes the frames that are KEPT agree with the count that is displayed.
  // The window is five and five per site across the run, and anything in between is reached by
  // `focus`, which now keys the same way and so can actually reach it.
  let siteCounts = System.Collections.Generic.Dictionary<int64, int>()

  // The tail window: the most recent frames at each site that are still holding values, oldest
  // first. When an eleventh iteration arrives the sixth-from-last stops being in the last five,
  // so its values go. Head frames never enter this queue and so are never dropped.
  let tailWindow =
    System.Collections.Generic.Dictionary<int64, System.Collections.Generic.Queue<System.Guid>>()

  // Which expressions each frame wrote, so dropping one is a bounded amount of work rather than
  // a scan of everything collected so far.
  let writtenBy =
    System.Collections.Generic.Dictionary<System.Guid, ResizeArray<int64>>()

  let dropValuesOf (frameId : System.Guid) : unit =
    match Lookup.tryFindV frameId writtenBy with
    | ValueSome exprs ->
      for exprId in exprs do
        collected.Remove(struct (frameId, exprId)) |> ignore<bool>
      writtenBy.Remove frameId |> ignore<bool>
    | ValueNone -> ()
    // The frame itself stays, with `valuesKept` turned off: the COUNT has to remain honest, so
    // a view can still say a loop went round two thousand times while holding ten of them.
    match Lookup.tryFindV frameId frames with
    | ValueSome f ->
      frames[frameId] <- { f with valuesKept = false; args = []; result = None }
    | ValueNone -> ()

  let mutable frameOrd = 0

  // A scheduler is one thread, but a worker group is one per core, and every process of a
  // viewed run shares these three maps: `forProcess` hands each child a tracer that closes
  // over the same ones, which is how a spawned child's values reach the same view.
  //
  // So a viewed `parallelMap` writes to them from several threads at once. A plain
  // Dictionary corrupts under that -- a concurrent resize can spin forever, not merely lose a
  // write -- and the pass counter is a read-modify-write that has to be atomic or two passes
  // take the same number. The lock is held for a dictionary write, nowhere near the interpreter
  // loop, and it costs nothing measurable against what a view does per expression.
  let gate = obj ()

  let noteFrame
    (frameId : System.Guid)
    (parentId : System.Guid)
    (ep : RT.ExecutionPoint)
    (args : List<RT.Dval>)
    : unit =
    let site = siteKeyOf ep
    lock gate (fun () ->
      let seen = Lookup.tryFindV site siteCounts |> ValueOption.defaultValue 0
      siteCounts[site] <- seen + 1
      // `pass` is the ordinal among siblings at this call site, which is what a loop's passes
      // are numbered by. Kept on every frame, including those past the cap, so the view can
      // say "200 passes" truthfully while holding twenty of them.
      // Every pass gets a frame, so the COUNT is honest: a view has to be able to say a loop
      // went round two thousand times. Past the cap the frame is a marker -- no arguments, no
      // values -- which is what keeps the cost of a big loop in the count rather than in the
      // contents.
      let ord = frameOrd
      frameOrd <- frameOrd + 1

      // In the head, or the one iteration this view was asked to go and get.
      let isFocused =
        focus |> List.exists (fun (struct (site', at)) -> site' = site && at = seen)

      let inHead = seen < headKept

      frames[frameId] <-
        { parent = parentId
          executionPoint = ep
          ord = ord
          args = args
          result = None
          valuesKept = true }

      // Everything past the head joins the tail window, and the window pushes the oldest out.
      // A focused frame is not queued, so nothing can evict the iteration we came back for.
      if not inHead && not isFocused then
        let q =
          match Lookup.tryFindV site tailWindow with
          | ValueSome q -> q
          | ValueNone ->
            let q = System.Collections.Generic.Queue<System.Guid>()
            tailWindow[site] <- q
            q
        q.Enqueue frameId
        if q.Count > tailKept then dropValuesOf (q.Dequeue()))

  // Every process of the run is viewed, not just the first. The CLI spawns each expression as a
  // process of its own, and the scheduler asks the tracer for that process's own hooks
  // (`forProcess`); handing back the default there is handing back a tracer that performs
  // effects for real, which is the one thing a view must never do.
  let rec viewTracing () : RT.Tracing.Tracing =
    { Exe.noTracing with
        // Values, not calls. The fast paths stay on: a view reads the value a call left in
        // its register, which the shortcut writes just as the long way round does.
        collectExprValues = true
        collectFrames = true
        traceEffects = false
        // Keyed by (frame, expression). An expression id alone is not unique within a run: a
        // loop body writes the same id once per pass, so keying on it alone keeps only the last.
        //
        // Bounded by what can be SHOWN rather than by what ran, which is what stops a view
        // scaling with compute. The head-and-tail window is what keeps it so.
        storeExprResult =
          fun exprId frameId dv ->
            lock gate (fun () ->
              // Last EXECUTED wins, which is what every consumer had when the key was the
              // expression id alone and the values arrived as a list in execution order. A
              // dictionary does not iterate in insertion order, so flattening `collected`
              // afterwards would hand back an arbitrary pass instead of the last one. Kept
              // here, where the order is still known.
              lastByExpr[int64 exprId] <- dv
              // Only for a frame under the cap. Past it the frame is a marker that exists to
              // be counted; the flat view above still holds the last value, which is what a
              // collapsed line shows.
              match Lookup.tryFindV frameId frames with
              | ValueSome f when f.valuesKept ->
                collected[struct (frameId, int64 exprId)] <- dv
                let exprs =
                  match Lookup.tryFindV frameId writtenBy with
                  | ValueSome exprs -> exprs
                  | ValueNone ->
                    let exprs = ResizeArray()
                    writtenBy[frameId] <- exprs
                    exprs
                exprs.Add(int64 exprId)
              | _ -> ())
        storeFrameEntry = noteFrame
        storeFrameResult =
          fun frameId value ->
            lock gate (fun () ->
              match Lookup.tryFindV frameId frames with
              | ValueSome f when f.valuesKept ->
                frames[frameId] <- { f with result = Some value }
              | _ -> ())
        viewEffect = Some lookup
        forProcess = fun _ -> viewTracing () }

  // `enabled = false` is doing real work: it is what stops the host giving this run a row of
  // its own, and what makes the store a no-op.
  { enabled = false
    storeTraceResults = fun _ -> ()
    flushSoFar = fun from -> from
    storeAfter = fun _ _ -> ()
    executionTracing = viewTracing () }
