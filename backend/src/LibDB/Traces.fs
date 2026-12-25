/// A trace is a run: what was run, what it did to the world, where it stands, and, for a fork,
/// where it branched from. The rows behind `dark traces list/show/resume/fork`.
///
/// This file owns the ROW. `Tracing.fs` owns the RECORDER that fills it in, and the retention
/// that drops it. A run that is still going has a row with `status = running`; the recorder
/// upserts the input and the calls onto that same row when the run ends.
///
/// Resume and fork are record/replay: a resumed run re-runs the same input with a tracer that
/// answers every effectful call from the log by `(process, ordinal)` instead of performing it, and
/// goes live when the log runs out (`Tracing.createReplayTracer`). The log is thin because of the
/// classic rule: only calls with effects are in it. Nothing about frames is saved; the run is
/// recomputed, which is also what makes "replay after a package edit" run the new pure code
/// against the old I/O.
module LibDB.Traces

open System.Threading.Tasks

open Prelude
open Fumble
open LibDB.Sqlite

module RT = LibExecution.RuntimeTypes
module AT = LibExecution.AnalysisTypes
module BinarySer = LibSerialization.Binary.Serialization

/// Saved script options. Permission grants are not saved here.
type ScriptOptions = { allowHarmful : bool }

module ScriptOptions =
  let defaults = { allowHarmful = false }

  let typeName () =
    RT.FQTypeName.fqPackage (LibExecution.PackageRefs.Type.Tracing.scriptOptions ())

  let toDT (options : ScriptOptions) : RT.Dval =
    let tn = typeName ()
    RT.DRecord(
      tn,
      tn,
      [],
      RT.RecordFields.ofList [ "allowHarmful", RT.DBool options.allowHarmful ]
    )

/// Saved input for eval or a script.
/// Stored in trace_cli_invocations so package type hash changes cannot break replay.
type ScriptOrEvalInput =
  | EvalExpression of source : string * allowHarmful : bool
  | RunScript of
    filename : string *
    source : string *
    args : List<string> *
    options : ScriptOptions

module ScriptOrEvalInput =
  let typeName () =
    RT.FQTypeName.fqPackage (
      LibExecution.PackageRefs.Type.Tracing.scriptOrEvalInput ()
    )

  let source (input : ScriptOrEvalInput) : string =
    match input with
    | EvalExpression(source, _)
    | RunScript(_, source, _, _) -> source

  let options (input : ScriptOrEvalInput) : ScriptOptions =
    match input with
    | EvalExpression(_, allowHarmful) -> { allowHarmful = allowHarmful }
    | RunScript(_, _, _, options) -> options

  let toDT (input : ScriptOrEvalInput) : RT.Dval =
    let tn = typeName ()
    let case, fields =
      match input with
      | EvalExpression(source, allowHarmful) ->
        "Eval", [ RT.DString source; RT.DBool allowHarmful ]
      | RunScript(filename, source, args, options) ->
        "Script",
        [ RT.DString filename
          RT.DString source
          LibExecution.Dval.list RT.KTString (List.map RT.DString args)
          ScriptOptions.toDT options ]
    RT.DEnum(tn, tn, [], case, fields)

  /// Source text and labels for trace listings. Replay uses the saved invocation.
  let toTraceParams (input : ScriptOrEvalInput) =
    match input with
    | EvalExpression(source, _) -> "eval", "expression", RT.DString source
    | RunScript(filename, source, _, _) ->
      $"run {filename}", "code", RT.DString source

  /// Encode the argument count followed by each length-prefixed string.
  let private encodeArgs (args : List<string>) : byte[] =
    use stream = new System.IO.MemoryStream()
    use writer = new System.IO.BinaryWriter(stream, System.Text.Encoding.UTF8)
    writer.Write(List.length args)
    for arg in args do
      writer.Write(arg)
    writer.Flush()
    stream.ToArray()

  let private decodeArgs (bytes : byte[]) : Option<List<string>> =
    try
      use stream = new System.IO.MemoryStream(bytes)
      // Reject invalid UTF-8 so replay cannot silently change an argument.
      let strict = System.Text.UTF8Encoding(false, true)
      use reader = new System.IO.BinaryReader(stream, strict)
      let count = reader.ReadInt32()
      if count < 0 then
        None
      else
        let args = List.init count (fun _ -> reader.ReadString())
        if stream.Position = stream.Length then Some args else None
    with _ ->
      None

  /// Prefix invocation columns with `cli_` to avoid name clashes in joins.
  let selectColumns =
    [ "kind"; "source"; "filename"; "args"; "allow_harmful" ]
    |> List.map (fun c -> $"cli.{c} AS cli_{c}")
    |> String.concat ", "

  /// Join traces under <param alias> to their saved CLI input.
  let join (alias : string) : string =
    $"LEFT JOIN trace_cli_invocations cli ON cli.trace_id = {alias}.id"

  /// SQL and parameters for saving a CLI invocation.
  let insertStatement (traceId : System.Guid) (input : ScriptOrEvalInput) =
    let flag (b : bool) = Sql.int (if b then 1 else 0)
    let kind, filename, args =
      match input with
      | EvalExpression _ -> "eval", Sql.dbnull, Sql.dbnull
      | RunScript(filename, _, args, _) ->
        "script", Sql.string filename, Sql.bytes (encodeArgs args)
    "INSERT INTO trace_cli_invocations
      (trace_id, kind, source, filename, args, allow_harmful)
     VALUES
      (@traceId, @kind, @source, @filename, @args, @allowHarmful)",
    [ [ "traceId", Sql.uuid traceId
        "kind", Sql.string kind
        "source", Sql.string (source input)
        "filename", filename
        "args", args
        "allowHarmful", flag (options input).allowHarmful ] ]

  /// Read saved CLI input, or None if any required field is missing or invalid.
  let fromColumns (read : RowReader) : Option<ScriptOrEvalInput> =
    try
      let flag (column : string) =
        match read.int64OrNone column with
        | Some 0L -> Some false
        | Some 1L -> Some true
        | _ -> None
      match read.stringOrNone "cli_kind", read.stringOrNone "cli_source" with
      | Some "eval", Some source ->
        flag "cli_allow_harmful"
        |> Option.map (fun allowHarmful -> EvalExpression(source, allowHarmful))
      | Some "script", Some source ->
        match
          read.stringOrNone "cli_filename",
          read.bytesOrNone "cli_args" |> Option.bind decodeArgs,
          flag "cli_allow_harmful"
        with
        | Some filename, Some args, Some allowHarmful ->
          Some(RunScript(filename, source, args, { allowHarmful = allowHarmful }))
        | _ -> None
      | _ -> None
    with _ ->
      None


/// Input name used when recording HTTP requests.
let servedRequestInputName = "request"

let isServedRequest (inputName : string) : bool = inputName = servedRequestInputName


type Status =
  | Running
  | Done
  | Failed
  | Suspended
  /// Was running, but the process running it is gone: killed, or crashed, before it could say.
  | Lost

module Status =
  let name (s : Status) : string =
    match s with
    | Running -> "running"
    | Done -> "done"
    | Failed -> "failed"
    | Suspended -> "suspended"
    | Lost -> "lost"

  let tryParse (s : string) : Option<Status> =
    match s with
    | "running" -> Some Running
    | "done" -> Some Done
    | "failed" -> Some Failed
    | "suspended" -> Some Suspended
    | "lost" -> Some Lost
    | _ -> None

type Trace =
  {
    id : System.Guid
    /// `eval`, `run <file>`, or `GET /path`: what was run.
    entry : string
    inputName : string
    /// Source text for CLI runs, or the HTTP request.
    input : RT.Dval
    /// Saved CLI input for replay; None for HTTP requests and older traces.
    cli : Option<ScriptOrEvalInput>
    status : Status
    /// The trace this was forked from, and the `seq` it branched at: the parent's log below
    /// that position is the child's too.
    parent : Option<System.Guid * int64>
    /// Retention never drops a pinned trace, whatever the caps say.
    pinned : bool
    /// What the run answered, once it has. `None` while it is still going, for a run that
    /// failed, and for a run recorded before this column existed.
    result : Option<RT.Dval>
    /// Wall clock for the whole run, from the recorder's own stopwatch. 0 for a run still going,
    /// and for one recorded before this column existed. NOT `updated - timestamp`: those are the
    /// same instant for a served request, and on a resumed run they span the suspension.
    durationMs : int64
    /// For a served request: the handler that served it. What a view applies to the
    /// recorded request, since a request's input is not source it can re-run.
    entryHash : Option<string>
    /// The branch it ran on. None for a run recorded before this column existed.
    branch : Option<System.Guid>
    created : string
    updated : string
  }


/// Fractional seconds, so two rows made within a second still order.
let private now () : string =
  NodaTime.Text.InstantPattern.ExtendedIso.Format(NodaTime.Instant.now ())

/// Catch only decoding errors so database errors still surface.
let private tryReadValue
  (id : string)
  (column : string)
  (bytes : byte[])
  : Option<RT.Dval> =
  try
    Some(BinarySer.RT.Dval.deserialize column bytes)
  with :? Exception.InternalException as e ->
    Telemetry.event
      "trace.row.parseFailed"
      [ "traceId", id
        "column", column
        "error", e.GetBaseException().GetType().Name ]
    None

/// A run can have no result. If a recorded input or result is unreadable,
/// skip the run. Replay needs the original values.
let private readRow (read : RowReader) : Option<Trace> =
  let id = read.string "id"
  let input = tryReadValue id "traces.input_value" (read.bytes "input_value")
  let result =
    match read.bytesOrNone "result_value" with
    | None -> Some None
    | Some bytes -> tryReadValue id "traces.result_value" bytes |> Option.map Some
  // Optional metadata can be absent or malformed without losing the run.
  let guid (s : string) =
    match System.Guid.TryParse s with
    | true, g -> Some g
    | _ -> None
  let optionalId column = read.stringOrNone column |> Option.bind guid
  match guid id, Status.tryParse (read.string "status"), input, result with
  | Some traceId, Some status, Some input, Some result ->
    Some
      { id = traceId
        entry = read.string "handler_desc"
        inputName = read.string "input_name"
        input = input
        cli = ScriptOrEvalInput.fromColumns read
        status = status
        parent =
          match optionalId "parent_id", read.int64OrNone "parent_seq" with
          | Some p, Some seq -> Some(p, seq)
          | _ -> None
        pinned = read.int "pinned" = 1
        result = result
        durationMs = read.int64 "duration_ms"
        entryHash = read.stringOrNone "entry_hash"
        branch = optionalId "branch_id"
        created = read.string "timestamp"
        updated = read.string "updated" }
  | _ -> None

let private columns =
  [ "id"
    "handler_desc"
    "input_name"
    "input_value"
    "status"
    "parent_id"
    "parent_seq"
    "pinned"
    "timestamp"
    "updated"
    "entry_hash"
    "result_value"
    "duration_ms"
    "branch_id" ]
  |> List.map (fun c -> $"traces.{c}")
  |> String.concat ", "
  |> fun cs -> $"{cs}, {ScriptOrEvalInput.selectColumns}"

let private fromTraces =
  let join = ScriptOrEvalInput.join "traces"
  $"FROM traces {join}"

/// A run that has started, before the recorder has anything to say about it. `root_tlid` is 0
/// on every path that reaches here; the recorder's upsert fills in the rest.
let private insertSql =
  "INSERT INTO traces
    (id, root_tlid, handler_desc, timestamp, input_name, input_value, account_id,
     status, parent_id, parent_seq, pinned, updated, owner_pid, owner_start, branch_id)
   VALUES
    (@id, 0, @desc, @created, @inputName, @input, NULL,
     @status, @parentId, @parentSeq, 0, @updated, @ownerPid, @ownerStart, @branchId)"

let private insertParams
  (id : System.Guid)
  (branch : LibExecution.ProgramTypes.BranchId)
  (entry : string)
  (inputName : string)
  (input : byte[])
  (status : Status)
  (parent : Option<System.Guid * int64>)
  (created : string)
  (updated : string)
  =
  [ "id", Sql.uuid id
    "branchId", Sql.string (string branch)
    "desc", Sql.string entry
    "inputName", Sql.string inputName
    "input", Sql.bytes input
    "status", Sql.string (Status.name status)
    "parentId", (parent |> Option.map fst |> Sql.uuidOrNone)
    "parentSeq",
    (match parent with
     | Some(_, seq) -> Sql.int64 seq
     | None -> Sql.dbnull)
    "created", Sql.string created
    "updated", Sql.string updated ]
  @ Tracing.Owner.params' ()

/// Create a trace and save its CLI invocation, if any, in the same transaction.
let create
  (store : Store)
  (id : System.Guid)
  (branch : LibExecution.ProgramTypes.BranchId)
  (entry : string)
  (inputName : string)
  (input : RT.Dval)
  (cli : Option<ScriptOrEvalInput>)
  (status : Status)
  (parent : Option<System.Guid * int64>)
  : unit =
  let stamp = now ()
  let bytes = BinarySer.RT.Dval.serialize "traces.input_value" input
  let trace =
    insertSql,
    [ insertParams id branch entry inputName bytes status parent stamp stamp ]
  let invocation = cli |> Option.map (ScriptOrEvalInput.insertStatement id)
  Sql.executeTransactionSync store (trace :: Option.toList invocation)
  |> ignore<List<int>>

/// Whoever sets a status owns the run from then on: a resumed run is this process's now.
let setStatus (store : Store) (id : System.Guid) (status : Status) : unit =
  Sql.executeTransactionSync
    store
    [ "UPDATE traces
       SET status = @status, updated = @updated, owner_pid = @ownerPid, owner_start = @ownerStart
       WHERE id = @id",
      [ [ "id", Sql.uuid id
          "status", Sql.string (Status.name status)
          "updated", Sql.string (now ()) ]
        @ Tracing.Owner.params' () ] ]
  |> ignore<List<int>>

/// Read CLI input without decoding the trace's result or display value.
/// Corrupt values there must not block a rerun.
let getCliInput (store : Store) (id : System.Guid) : Option<ScriptOrEvalInput> =
  let row =
    Sql.query
      store
      $"SELECT {ScriptOrEvalInput.selectColumns}
        FROM trace_cli_invocations cli WHERE cli.trace_id = @id"
    |> Sql.parameters [ "id", Sql.uuid id ]
    |> Sql.executeRowOption ScriptOrEvalInput.fromColumns
  Option.flatten row

let get (store : Store) (id : System.Guid) : Option<Trace> =
  Sql.query store $"SELECT {columns} {fromTraces} WHERE traces.id = @id"
  |> Sql.parameters [ "id", Sql.uuid id ]
  |> Sql.executeRowOption readRow
  |> Option.flatten

/// A single reader keeps the ordering stable while new traces arrive. Only
/// readable runs count toward the limit.
let private readableRuns
  (store : Store)
  (limit : int64)
  (sql : string)
  parameters
  (project : RowReader -> Trace -> 'a)
  : List<'a> * int64 =
  Sql.chooseRows
    store
    $"{sql} ORDER BY traces.timestamp DESC, traces.rowid DESC"
    parameters
    limit
    (fun _ -> true)
    (fun read -> readRow read |> Option.map (project read))

let list (store : Store) (limit : int64) : List<Trace> * int64 =
  readableRuns store limit $"SELECT {columns} {fromTraces}" [] (fun _ -> identity)

/// Check the route before decoding values, in the same snapshot as the run.
let byRoute
  (store : Store)
  (matches : string -> bool)
  (window : int64)
  (limit : int64)
  : List<Trace> * int64 =
  Sql.chooseRows
    store
    $"SELECT {columns} {fromTraces}
      ORDER BY traces.timestamp DESC, traces.rowid DESC LIMIT @window"
    [ "window", Sql.int64 window ]
    limit
    (fun read -> matches (read.string "handler_desc"))
    readRow

/// Tail counts unreadable runs too. Route searches cover the latest 500 entries.
let nthRunId
  (store : Store)
  (n : int64)
  (route : Option<string -> bool>)
  : Option<string> =
  match route with
  | _ when n < 1L -> None
  | None ->
    Sql.query
      store
      "SELECT id FROM traces ORDER BY timestamp DESC, rowid DESC LIMIT 1 OFFSET @offset"
    |> Sql.parameters [ "offset", Sql.int64 (n - 1L) ]
    |> Sql.executeRowOption (fun read -> read.string "id")
  | Some _ when n > 500L -> None
  | Some matches ->
    let ids, _ =
      Sql.chooseRows
        store
        "SELECT id, handler_desc FROM traces ORDER BY timestamp DESC, rowid DESC LIMIT 500"
        []
        n
        (fun read -> matches (read.string "handler_desc"))
        (fun read -> Some(read.string "id"))
    List.tryItem (int n - 1) ids

/// Count unreadable rows toward the 2,000-row search window.
let searchWindow (store : Store) : List<Option<Trace>> =
  Sql.query
    store
    $"SELECT {columns} {fromTraces}
      ORDER BY traces.timestamp DESC, traces.rowid DESC LIMIT 2000"
  |> Sql.executeRows readRow

/// Find runs that called an effect whose name contains the given text.
/// Escape SQL wildcards so names with underscores match literally.
let calling (store : Store) (fnName : string) (limit : int64) : List<Trace> * int64 =
  let escaped = fnName.Replace(@"\", @"\\").Replace("%", @"\%").Replace("_", @"\_")
  readableRuns
    store
    limit
    $"SELECT DISTINCT {columns} {fromTraces}
      JOIN trace_fn_calls c ON traces.id = c.trace_id
      WHERE c.fn_hash LIKE @pattern ESCAPE '\\'"
    [ "pattern", Sql.string $"%%{escaped}%%" ]
    (fun _ -> identity)

/// Read each run and its function timings together so they stay paired
/// when we skip an unreadable run. Prefer the recorded name over an alias
/// matching today's hash. Rank before limiting so each run takes one slot.
let wentThrough
  (store : Store)
  (fnName : string)
  (fnHash : string)
  (limit : int64)
  : List<Trace * int64 * int64 * int64> * int64 =
  readableRuns
    store
    limit
    $"SELECT {columns}, f.calls, f.total_us, f.slowest_us {fromTraces}
      JOIN (
        SELECT trace_id, calls, total_us, slowest_us,
               ROW_NUMBER() OVER (
                 PARTITION BY trace_id ORDER BY (fn_name = @fn) DESC, fn_name
               ) AS preference
        FROM trace_fns
        WHERE fn_name = @fn OR (@hash <> '' AND fn_hash = @hash)
      ) f ON f.trace_id = traces.id AND f.preference = 1"
    [ "fn", Sql.string fnName; "hash", Sql.string fnHash ]
    (fun read trace ->
      trace, read.int64 "calls", read.int64 "total_us", read.int64 "slowest_us")

type CallEvent =
  { callId : string
    fnName : string
    args : List<RT.Dval>
    result : RT.Dval
    durationMs : int64
    processId : Option<System.Guid>
    seq : int64
    ord : int64 }

/// A damaged or missing value must not hide an effect from the test generator.
let callOrdinals (store : Store) (traceId : string) =
  Sql.query
    store
    "SELECT fn_hash, ord FROM trace_fn_calls
     WHERE trace_id = @traceId ORDER BY seq, rowid"
  |> Sql.parameters [ "traceId", Sql.string traceId ]
  |> Sql.executeRows (fun read ->
    (read.stringOrNone "fn_hash" |> Option.defaultValue "(unknown)"),
    read.int64 "ord")

type CallLog =
  { events : List<CallEvent>
    unreadableCalls : int64
    truncated : bool
    invalidOrder : bool }

/// Calls finish in global sequence order. Each process numbers its own
/// effects when they start, so check those positions independently.
let private hasValidCallPositions (events : List<CallEvent>) =
  let seen = System.Collections.Generic.HashSet<struct (System.Guid * int64)>()
  let inSequence =
    events
    |> List.forall (fun event ->
      let pid = Option.defaultValue System.Guid.Empty event.processId
      event.seq = int64 seen.Count && seen.Add(struct (pid, event.ord)))
  inSequence
  && (seen
      |> Seq.forall (fun struct (pid, ord) ->
        ord = 0L || seen.Contains(struct (pid, ord - 1L))))

/// Keep the marker even if its payload was damaged. Replay and inspection
/// must agree on whether this snapshot contains a complete log.
let readCallLog (store : Store) (traceId : string) : CallLog =
  let rows =
    Sql.query
      store
      "SELECT c.call_id, c.fn_hash, c.args, r.bytes AS result,
              c.duration_ms, c.process_id, c.seq, c.ord
       FROM trace_fn_calls c
       LEFT JOIN trace_blobs r ON r.trace_id = c.trace_id AND r.hash = c.result
       WHERE c.trace_id = @traceId
       ORDER BY c.seq, c.rowid"
    |> Sql.parameters [ "traceId", Sql.string traceId ]
    |> Sql.executeRows (fun read ->
      let args = tryReadValue traceId "trace_fn_calls.args" (read.bytes "args")
      let result =
        read.bytesOrNone "result"
        |> Option.bind (tryReadValue traceId "trace_fn_calls.result")
      let ord = read.int64 "ord"
      let processText = read.string "process_id"
      let processId =
        if processText = "" then
          Some System.Guid.Empty
        else
          match System.Guid.TryParse processText with
          | true, guid -> Some guid
          | _ -> None
      ord,
      match args, result, processId with
      | Some(RT.DList(_, RT.Items items)), Some value, Some pid ->
        Some
          { callId = read.string "call_id"
            fnName = read.stringOrNone "fn_hash" |> Option.defaultValue "(unknown)"
            args = items
            result = value
            durationMs = read.int64 "duration_ms"
            processId = if pid = System.Guid.Empty then None else Some pid
            seq = read.int64 "seq"
            ord = ord }
      | _ -> None)
  let events = List.choose snd rows
  let unreadableCalls = int64 (List.length rows - List.length events)
  let truncated = List.exists (fun (ord, _) -> ord < 0L) rows
  { events = events
    unreadableCalls = unreadableCalls
    truncated = truncated
    invalidOrder =
      unreadableCalls = 0L && not truncated && not (hasValidCallPositions events) }

/// Search the run itself first. Only load its calls if we still need a match.
/// A readable result can match even if the arguments are damaged, and vice versa.
let searchValues (store : Store) (trace : Trace) : seq<RT.Dval> =
  seq {
    yield trace.input
    yield! Option.toList trace.result
    let id = string trace.id
    let calls =
      Sql.query
        store
        "SELECT c.args, r.bytes AS result
         FROM trace_fn_calls c
         LEFT JOIN trace_blobs r ON r.trace_id = c.trace_id AND r.hash = c.result
         WHERE c.trace_id = @traceId"
      |> Sql.parameters [ "traceId", Sql.string id ]
      |> Sql.executeRows (fun read -> read.bytes "args", read.bytesOrNone "result")
    for args, result in calls do
      yield! tryReadValue id "trace_fn_calls.args" args |> Option.toList
      yield!
        result
        |> Option.bind (tryReadValue id "trace_fn_calls.result")
        |> Option.toList
  }

/// Use the run's own duration so time spent in pure code counts too.
let statsByHandler (store : Store) (traceLimit : int64) =
  Sql.query
    store
    "SELECT handler_desc, COUNT(*) AS runs,
            COALESCE(SUM(duration_ms), 0) AS total_ms,
            COALESCE(MAX(duration_ms), 0) AS max_ms
     FROM (
       SELECT handler_desc, duration_ms FROM traces
       ORDER BY rowid DESC LIMIT @traceLimit
     )
     GROUP BY handler_desc
     ORDER BY runs DESC, handler_desc"
  |> Sql.parameters [ "traceLimit", Sql.int64 traceLimit ]
  |> Sql.executeRows (fun read ->
    read.string "handler_desc",
    read.int64 "runs",
    read.int64 "total_ms",
    read.int64 "max_ms")

/// The 50 named effects with the most total time across recent runs.
let hotspots (store : Store) (traceLimit : int64) =
  Sql.query
    store
    "SELECT fn_hash, COUNT(*) AS calls,
            SUM(duration_ms) AS total_ms, MAX(duration_ms) AS max_ms
     FROM trace_fn_calls
     WHERE trace_id IN (
       SELECT id FROM traces ORDER BY rowid DESC LIMIT @traceLimit
     )
     AND fn_hash IS NOT NULL
     GROUP BY fn_hash
     ORDER BY total_ms DESC, calls DESC
     LIMIT 50"
  |> Sql.parameters [ "traceLimit", Sql.int64 traceLimit ]
  |> Sql.executeRows (fun read ->
    read.string "fn_hash",
    read.int64 "calls",
    read.int64 "total_ms",
    read.int64 "max_ms")

/// Call count, total time and slowest call for each function, in microseconds.
let costIn (store : Store) (traceID : string) =
  Sql.query
    store
    "SELECT fn_name, calls, total_us, slowest_us FROM trace_fns WHERE trace_id = @t
     ORDER BY fn_name"
  |> Sql.parameters [ "t", Sql.string traceID ]
  |> Sql.executeRows (fun read ->
    read.string "fn_name",
    read.int64 "calls",
    read.int64 "total_us",
    read.int64 "slowest_us")

/// Keep the recorded hash so we can tell if the function has changed since the run.
let fnsOf (store : Store) (traceID : string) =
  Sql.query
    store
    "SELECT fn_name, fn_hash FROM trace_fns WHERE trace_id = @t ORDER BY fn_name"
  |> Sql.parameters [ "t", Sql.string traceID ]
  |> Sql.executeRows (fun read -> read.string "fn_name", read.string "fn_hash")

/// Count each run once per function, even if it called the function several times.
let fnCounts (store : Store) (traceLimit : int64) =
  Sql.query
    store
    "SELECT f.fn_name, COUNT(DISTINCT f.trace_id) AS runs
     FROM trace_fns f
     WHERE f.trace_id IN
       (SELECT id FROM traces ORDER BY rowid DESC LIMIT @traceLimit)
     GROUP BY f.fn_name
     ORDER BY runs DESC, f.fn_name"
  |> Sql.parameters [ "traceLimit", Sql.int64 traceLimit ]
  |> Sql.executeRows (fun read -> read.string "fn_name", read.int64 "runs")

/// Use recorded counts because replay can stop partway through a loop.
let loopPasses (store : Store) (traceID : string) =
  Sql.query store "SELECT call_site, passes FROM trace_loops WHERE trace_id = @t"
  |> Sql.parameters [ "t", Sql.string traceID ]
  |> Sql.executeRows (fun read -> read.string "call_site", read.int64 "passes")

[<RequireQualifiedAccess>]
type Selection =
  | One of traceID : string
  | All
  | Before of cutoff : string

/// Deletion only needs IDs, so a damaged trace can still be removed.
let selectedIds (store : Store) (selection : Selection) : List<string> =
  let ids sql parameters =
    Sql.query store sql
    |> Sql.parameters parameters
    |> Sql.executeRows (fun read -> read.string "id")
  match selection with
  | Selection.One id ->
    ids "SELECT id FROM traces WHERE id = @id" [ "id", Sql.string id ]
  | Selection.All -> ids "SELECT id FROM traces" []
  | Selection.Before cutoff ->
    ids
      "SELECT id FROM traces WHERE timestamp < @cutoff"
      [ "cutoff", Sql.string cutoff ]

/// What the run answered. Written once, when the run ends well; a run that failed or was
/// suspended leaves it alone, because there is no answer to record.
/// The run's answer, counted in what the trace weighs (`bytes`): replacing an earlier answer
/// takes the old one's length back out, so a run that answers twice is not counted twice.
let setResult (store : Store) (id : System.Guid) (result : RT.Dval) : unit =
  let bytes = BinarySer.RT.Dval.serialize "traces.result_value" result
  Sql.executeTransactionSync
    store
    [ "UPDATE traces SET
         bytes = bytes - COALESCE(LENGTH(result_value), 0) + LENGTH(@result),
         result_value = @result, updated = @updated
       WHERE id = @id",
      [ [ "id", Sql.uuid id
          "result", Sql.bytes bytes
          "updated", Sql.string (now ()) ] ] ]
  |> ignore<List<int>>

/// Record which handler served the request.
let setEntryHash (store : Store) (id : System.Guid) (hash : string) : unit =
  Sql.executeTransactionSync
    store
    [ "UPDATE traces SET entry_hash = @hash WHERE id = @id",
      [ [ "id", Sql.uuid id; "hash", Sql.string hash ] ] ]
  |> ignore<List<int>>

/// Pin a run so retention never drops it, or unpin it. False when no run has that id.
let setPinned (store : Store) (id : string) (pinned : bool) : bool =
  let changed =
    Sql.query
      store
      "UPDATE traces SET pinned = @pinned, updated = @updated WHERE id = @id"
    |> Sql.parameters
      [ "id", Sql.string id
        "pinned", Sql.int (if pinned then 1 else 0)
        "updated", Sql.string (now ()) ]
    |> Sql.executeCount
  changed > 0

/// The ids that start with `prefix`, newest first, at most `limit` of them.
///
/// The prefix is bound as a parameter, never spliced into the SQL, and its `\`, `%` and `_`
/// are escaped, so whatever was typed (a quote included) is matched as plain text.
let idsStartingWith (store : Store) (prefix : string) (limit : int) : List<string> =
  let escaped = prefix.Replace(@"\", @"\\").Replace("%", @"\%").Replace("_", @"\_")
  Sql.query
    store
    @"SELECT id FROM traces WHERE id LIKE @pattern ESCAPE '\'
      ORDER BY rowid DESC LIMIT @limit"
  |> Sql.parameters [ "pattern", Sql.string (escaped + "%"); "limit", Sql.int limit ]
  |> Sql.executeRows (fun read -> read.string "id")

/// When the log a run replays was recorded: its own start, or for a fork, the start of the run
/// at the root of its lineage, since a fork's log is a copy of that run's.
let rec recordedAt (store : Store) (e : Trace) : string =
  match e.parent with
  | Some(pid, _) ->
    match get store pid with
    | Some p -> recordedAt store p
    | None -> e.created
  | None -> e.created

/// The effectful calls a trace recorded, as `(process, ordinal, answer, what was called)`, in
/// completion order. What a replay tracer answers from, and what it checks each call against
/// before answering it. A row whose builtin is in `Tracing.Redact.performAgain` (an environment
/// read, whose result is the secret; a spawn, whose result is a handle to a process that no
/// longer exists) answers `PerformOnce`, so the replay performs that one call again for real
/// and goes on replaying.
let log (store : Store) (id : System.Guid) =
  let calls = readCallLog store (string id)
  // A hole would end replay early and repeat the remaining effects live.
  if calls.truncated then
    Error "cannot resume an incomplete log: recording was truncated"
  elif calls.unreadableCalls > 0L then
    Error "cannot resume an incomplete log: recorded calls are missing or unreadable"
  elif calls.invalidOrder then
    Error "cannot resume an incomplete log: missing or duplicate call positions"
  else
    calls.events
    |> List.map (fun event ->
      let builtin = event.fnName
      let spawned =
        match builtin, event.result with
        | "execSpawn", RT.DRecord(_, _, _, fields) ->
          match RT.RecordFields.tryFind "id" fields with
          | Some(RT.DUuid child) -> Some child
          | _ -> None
        | _ -> None
      let call : Tracing.RecordedCall =
        { builtin = builtin; args = Some event.args; spawned = spawned }
      let answer =
        if Set.contains builtin Tracing.Redact.performAgain then
          RT.Tracing.ReplayStep.PerformOnce
        else
          RT.Tracing.ReplayStep.Serve event.result
      Option.defaultValue System.Guid.Empty event.processId, event.ord, answer, call)
    |> Ok

/// A new run branched from `id`: the same input, holding the parent's log up to `at` (a `seq`;
/// the whole log when `None`), suspended, so `resume` picks it up and it diverges from there.
/// One table now, so the child's row and the child's log are the same copy.
let fork
  (store : Store)
  (id : System.Guid)
  (at : Option<int64>)
  : Result<System.Guid, string> =
  match get store id with
  | None -> Error "no run has this id"
  | Some _parent ->
    let childId = System.Guid.NewGuid()
    // The whole log is "past its last row", stored as a position so `show` can say it.
    let cutoff =
      match at with
      | Some seq -> seq
      | None ->
        Sql.query
          store
          "SELECT COALESCE(MAX(seq), -1) + 1 AS n FROM trace_fn_calls WHERE trace_id = @t"
        |> Sql.parameters [ "t", Sql.uuid id ]
        |> Sql.executeRow (fun read -> read.int64 "n")
    // Copy the HTTP handler hash and CLI invocation so the child can be replayed.
    let counts =
      Sql.executeTransactionSync
        store
        [ $"INSERT INTO traces
            (id, root_tlid, handler_desc, timestamp, input_name, input_value, account_id,
             status, parent_id, parent_seq, pinned, updated, entry_hash, bytes, branch_id)
           SELECT @child, root_tlid, handler_desc, @stamp, input_name, input_value,
                  account_id, 'suspended', @parent, @cutoff, 0, @stamp, entry_hash, bytes,
                  branch_id
           FROM traces WHERE id = @parent",
          [ [ "child", Sql.uuid childId
              "parent", Sql.uuid id
              "cutoff", Sql.int64 cutoff
              "stamp", Sql.string (now ()) ] ]
          "INSERT INTO trace_cli_invocations
            (trace_id, kind, source, filename, args, allow_harmful)
           SELECT @child, kind, source, filename, args, allow_harmful
           FROM trace_cli_invocations WHERE trace_id = @parent",
          [ [ "child", Sql.uuid childId; "parent", Sql.uuid id ] ]
          "INSERT INTO trace_fn_calls
            (trace_id, call_id, parent_call_id, kind, fn_hash, lambda_expr_id, args, result,
             duration_ms, process_id, seq, ord)
           SELECT @child, call_id, parent_call_id, kind, fn_hash, lambda_expr_id, args,
                  result, duration_ms, process_id, seq, ord
           FROM trace_fn_calls WHERE trace_id = @parent AND seq < @cutoff",
          [ [ "child", Sql.uuid childId
              "parent", Sql.uuid id
              "cutoff", Sql.int64 cutoff ] ]
          // The child answers `traces calls <fn>` for the same functions the parent did, and
          // carries the HASHES too. Without `fn_hash` the column takes its `DEFAULT ''`, and
          // `resume` compares those against the store to decide what has been edited since, so
          // a forked run reported every function it went through as edited, immediately, with
          // nothing having changed. `trace_fn_calls` above copies its `fn_hash` for the same
          // reason.
          "INSERT OR IGNORE INTO trace_fns (trace_id, fn_name, fn_hash)
           SELECT @child, fn_name, fn_hash FROM trace_fns WHERE trace_id = @parent",
          [ [ "child", Sql.uuid childId; "parent", Sql.uuid id ] ]
          // A captured body belongs to the trace that holds it, so the child takes its own
          // copy: retention removing the parent must not take the child's request with it.
          "INSERT OR IGNORE INTO trace_blobs (trace_id, hash, bytes)
           SELECT @child, hash, bytes FROM trace_blobs WHERE trace_id = @parent",
          [ [ "child", Sql.uuid childId; "parent", Sql.uuid id ] ] ]
    // `INSERT ... SELECT` inserts nothing when the parent has gone -- retention runs every
    // ten seconds -- and reporting a child that does not exist sends the person to a resume
    // that cannot find it.
    match counts with
    | rowsInserted :: _ when rowsInserted = 0 ->
      Error "the run was deleted while it was being forked"
    | _ -> Ok childId


module Foreground =
  type T =
    {
      id : System.Guid
      /// Write the trace as it stands now.
      flush : unit -> unit
    }

  /// The runs in the foreground of each store's process, by id: one for a `dark`, one per
  /// instance a test runs commands in.
  let private runs =
    Store.Slot(fun _ ->
      System.Collections.Concurrent.ConcurrentDictionary<System.Guid, T>())

  let set (store : Store) (t : T) : unit = (runs.Get store)[t.id] <- t

  let active (store : Store) : bool = not (runs.Get store).IsEmpty

  /// Unregister `id` at the end of its run. False when it was not registered any more: a
  /// suspend took it, and the run's own ending must then leave the row and the stored log as
  /// the suspend left them (the CLI has exited by then; a test's run goes on).
  let clear (store : Store) (id : System.Guid) : bool =
    (runs.Get store).TryRemove id |> fst

  /// Suspend the foreground run, if there is one: its log so far is stored and it is marked
  /// suspended, so `dark traces resume <id>` can take it from there. Answers the id.
  let suspend (store : Store) : Option<System.Guid> =
    match Seq.tryHead (runs.Get store).Values with
    | None -> None
    | Some t when clear store t.id ->
      // Keep the run protected as running until its log is ready to resume.
      t.flush ()
      setStatus store t.id Suspended
      Some t.id
    | Some _ -> None


/// The recorded log of a run, as a view answers from: the name of each effectful call, the
/// arguments as they were stored, and the result. Keyed by name and arguments rather than by
/// ordinal (`Tracing.createViewTracer` says why), so this is the whole of what a view needs.
///
/// No arming and no shared slot: a view is one call that loads this, runs, and hands back
/// what it collected. Two of them at once cannot take each other's log, which matters when the
/// thing driving `dark` is an agent rather than a person at a prompt.
let viewLog (store : Store) (id : System.Guid) : List<string * byte[] * RT.Dval> =
  let rows =
    Sql.query
      store
      "SELECT c.fn_hash, c.args, r.bytes AS result
       FROM trace_fn_calls c
       JOIN trace_blobs r ON r.trace_id = c.trace_id AND r.hash = c.result
       WHERE c.trace_id = @t AND c.ord >= 0 ORDER BY c.seq"
    |> Sql.parameters [ "t", Sql.uuid id ]
    |> Sql.executeRows (fun read ->
      (read.stringOrNone "fn_hash" |> Option.defaultValue ""),
      read.bytes "args",
      read.bytes "result")
  rows
  |> List.choose (fun (name, args, resultBytes) ->
    try
      Some(
        name,
        args,
        BinarySer.RT.Dval.deserialize "trace_fn_calls.result" resultBytes
      )
    with _ ->
      None)


/// A resume: `dark traces resume <id>` runs that run's input through the ordinary `eval` or `run`
/// path under the run's own id, and the host's script runner loads this in place of a fresh
/// tracer (`Builtins.CliHost.Libs.Cli.execute`).
module Replay =
  type T =
    {
      run : Trace
      log : List<System.Guid * int64 * RT.Tracing.ReplayStep * Tracing.RecordedCall>
      /// When the log was recorded (`recordedAt`), for the stale-file warning.
      recordedAt : string
    }

  /// Claim only the version whose log we checked. Another resume may have
  /// started and finished while we were reading it.
  let private claim (store : Store) (run : Trace) =
    Sql.executeTransactionSync
      store
      [ "UPDATE traces
         SET status = 'running', updated = @now, owner_pid = @ownerPid,
             owner_start = @ownerStart
         WHERE id = @id AND status = @prior AND updated = @updated",
        [ [ "id", Sql.uuid run.id
            "prior", Sql.string (Status.name run.status)
            "updated", Sql.string run.updated
            "now", Sql.string (now ()) ]
          @ Tracing.Owner.params' () ] ]
    |> (=) [ 1 ]

  let tryStart (store : Store) (id : System.Guid) : Result<T, string> =
    match get store id with
    | None -> Error "cannot resume: the trace is missing or unreadable"
    | Some run when run.status = Running ->
      Error "cannot resume: this run is already running"
    | Some run ->
      log store run.id
      |> Result.bind (fun calls ->
        let replay = { run = run; log = calls; recordedAt = recordedAt store run }
        if claim store run then
          Ok replay
        else
          Error "cannot resume: the run changed while loading its log")
