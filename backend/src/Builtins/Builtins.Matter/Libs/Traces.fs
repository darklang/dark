/// Builtin functions for querying the trace store.
/// Companion to `LibDB.Tracing` (the recorder side).
module Builtins.Matter.Libs.Traces

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts
open LibExecution.Effects

module Traces = LibDB.Traces
module Dval = LibExecution.Dval
module RT2DT = LibExecution.RuntimeTypesToDarkTypes
module NR = LibExecution.RuntimeTypes.NameResolution
module VT = LibExecution.ValueType
module Execution = LibExecution.Execution
module TracesRefs = LibExecution.PackageRefs.Type.Tracing

let dvalTypeName () =
  FQTypeName.fqPackage (
    LibExecution.PackageRefs.Type.LanguageTools.RuntimeTypes.dval ()
  )
let traceTypeName () = FQTypeName.fqPackage (TracesRefs.trace ())
let statusTypeName () = FQTypeName.fqPackage (TracesRefs.status ())
let inputVarTypeName () = FQTypeName.fqPackage (TracesRefs.inputVar ())
let fnCallTypeName () = FQTypeName.fqPackage (TracesRefs.fnCall ())
let traceDataTypeName () = FQTypeName.fqPackage (TracesRefs.traceData ())
let traceQueryTypeName () = FQTypeName.fqPackage (TracesRefs.traceQuery ())
let functionRunTypeName () = FQTypeName.fqPackage (TracesRefs.functionRun ())
let traceAnswerTypeName () = FQTypeName.fqPackage (TracesRefs.traceAnswer ())
let traceSelectionTypeName () = FQTypeName.fqPackage (TracesRefs.traceSelection ())


let private traceToDT (trace : Traces.Trace) : Dval =
  let tn = traceTypeName ()
  let status =
    match trace.status with
    | Traces.Running -> "Running"
    | Traces.Failed -> "Failed"
    | Traces.Suspended -> "Suspended"
    | Traces.Lost -> "Lost"
    | Traces.Done -> "Done"
  let statusName = statusTypeName ()
  let parentKT = KTTuple(ValueType.Known KTString, ValueType.Known KTInt64, [])
  let parent =
    trace.parent
    |> Option.map (fun (p, seq) -> DTuple(DString(string p), DInt64 seq, []))
  DRecord(
    tn,
    tn,
    [],
    RecordFields.ofList
      [ "id", DString(string trace.id)
        "entry", DString trace.entry
        "input", RT2DT.Dval.toDT trace.input
        "servedRequest", DBool(Traces.isServedRequest trace.inputName)
        "scriptOrEvalInput",
        Dval.option
          (KTCustomType(Traces.ScriptOrEvalInput.typeName (), []))
          (Option.map Traces.ScriptOrEvalInput.toDT trace.cli)
        "result",
        Dval.option
          (KTCustomType(dvalTypeName (), []))
          (Option.map RT2DT.Dval.toDT trace.result)
        "status", DEnum(statusName, statusName, [], status, [])
        "parent", Dval.option parentKT parent
        "pinned", DBool trace.pinned
        "created", DString trace.created
        "updated", DString trace.updated
        "durationMs", DInt64 trace.durationMs
        "entryHash", Dval.option KTString (Option.map DString trace.entryHash)
        "branchId", Dval.option KTUuid (Option.map DUuid trace.branch) ]
  )

let private getTrace (store : Store) (traceID : string) : Option<Traces.Trace> =
  match System.Guid.TryParse traceID with
  | true, id -> Traces.get store id
  | _ -> None

let private callsToDT (events : List<Traces.CallEvent>) : Dval =
  let typeName = fnCallTypeName ()
  let dvalKT = KTCustomType(dvalTypeName (), [])
  events
  |> List.map (fun ev ->
    let fields =
      RecordFields.ofList
        [ "callId", DString ev.callId
          "fnName", DString ev.fnName
          "args", Dval.list dvalKT (List.map RT2DT.Dval.toDT ev.args)
          "result", RT2DT.Dval.toDT ev.result
          "durationMs", DInt64 ev.durationMs
          "processId", Dval.option KTUuid (Option.map DUuid ev.processId)
          "seq", DInt64 ev.seq
          "ord", DInt64 ev.ord ]
    DRecord(typeName, typeName, [], fields))
  |> Dval.list (KTCustomType(typeName, []))


// ───────── reads: one query, one answer ─────────

/// `Tracing.TraceQuery`, read off its Dval. One case per question Dark asks of the store.
type private Query =
  | Newest of limit : int64
  | NthRun of n : int64 * route : Option<string>
  | Calling of fnName : string * limit : int64
  | WentThrough of fnName : string * fnHash : string * limit : int64
  | ById of traceID : string
  | ByRoute of route : string * window : int64 * limit : int64
  | Containing of pattern : string * limit : int64
  | Detail of traceID : string
  | CallOrdinals of traceID : string
  | IdsStartingWith of prefix : string
  | SavedInput of traceID : string
  | FnsOf of traceID : string
  | CostIn of traceID : string
  | LoopPasses of traceID : string
  | FnCounts of traceLimit : int64
  | Hotspots of traceLimit : int64
  | StatsByHandler of traceLimit : int64

let private queryFromDT (q : Dval) : Query =
  match q with
  | DEnum(_, _, _, "Newest", [ DInt64 limit ]) -> Newest limit
  | DEnum(_, _, _, "NthRun", [ DInt64 n; route ]) ->
    NthRun(
      n,
      LibExecution.CommonToDarkTypes.Option.fromDT
        LibExecution.DvalDecoder.string
        route
    )
  | DEnum(_, _, _, "Calling", [ DString fnName; DInt64 limit ]) ->
    Calling(fnName, limit)
  | DEnum(_, _, _, "WentThrough", [ DString fnName; DString fnHash; DInt64 limit ]) ->
    WentThrough(fnName, fnHash, limit)
  | DEnum(_, _, _, "ById", [ DString traceID ]) -> ById traceID
  | DEnum(_, _, _, "ByRoute", [ DString route; DInt64 window; DInt64 limit ]) ->
    ByRoute(route, window, limit)
  | DEnum(_, _, _, "Containing", [ DString pattern; DInt64 limit ]) ->
    Containing(pattern, limit)
  | DEnum(_, _, _, "Detail", [ DString traceID ]) -> Detail traceID
  | DEnum(_, _, _, "CallOrdinals", [ DString traceID ]) -> CallOrdinals traceID
  | DEnum(_, _, _, "IdsStartingWith", [ DString prefix ]) -> IdsStartingWith prefix
  | DEnum(_, _, _, "SavedInput", [ DString traceID ]) -> SavedInput traceID
  | DEnum(_, _, _, "FnsOf", [ DString traceID ]) -> FnsOf traceID
  | DEnum(_, _, _, "CostIn", [ DString traceID ]) -> CostIn traceID
  | DEnum(_, _, _, "LoopPasses", [ DString traceID ]) -> LoopPasses traceID
  | DEnum(_, _, _, "FnCounts", [ DInt64 traceLimit ]) -> FnCounts traceLimit
  | DEnum(_, _, _, "Hotspots", [ DInt64 traceLimit ]) -> Hotspots traceLimit
  | DEnum(_, _, _, "StatsByHandler", [ DInt64 traceLimit ]) ->
    StatsByHandler traceLimit
  | _ -> Exception.raiseInternal "not a Tracing.TraceQuery" [ "query", q ]


/// Whether any of <param items> passes <param pred>, asking in order and stopping at the first.
let private anyAsync
  (pred : 'a -> System.Threading.Tasks.Task<bool>)
  (items : seq<'a>)
  : System.Threading.Tasks.Task<bool> =
  task {
    use e = items.GetEnumerator()
    let mutable found = false
    while not found && e.MoveNext() do
      let! hit = pred e.Current
      found <- hit
    return found
  }

/// Search the newest 2,000 runs for a case-sensitive match in the text of
/// recorded inputs, results and call arguments. Stop after `limit` matches.
let private containing
  (exeState : ExecutionState)
  (pattern : string)
  (limit : int64)
  : System.Threading.Tasks.Task<List<Dval> * int64> =
  let containsPattern (dv : Dval) : System.Threading.Tasks.Task<bool> =
    task {
      let! repr = Execution.dvalToRepr exeState dv
      return repr.Contains(pattern)
    }

  let traces = Traces.searchWindow exeState.store
  task {
    let hits = ResizeArray<Dval>()
    let mutable unreadable = 0L
    use e = (traces :> seq<_>).GetEnumerator()
    while int64 hits.Count < limit && e.MoveNext() do
      match e.Current with
      | None -> unreadable <- unreadable + 1L
      | Some trace ->
        let! hit =
          anyAsync containsPattern (Traces.searchValues exeState.store trace)
        if hit then hits.Add(traceToDT trace)
    return List.ofSeq hits, unreadable
  }


/// One run with its inputs and its calls, as a `Tracing.TraceData`.
let private detail (store : Store) (traceID : string) : Option<Dval> =
  match getTrace store traceID with
  | Some trace ->
    let calls = Traces.readCallLog store (string trace.id)
    let inputVarType = inputVarTypeName ()
    let inputFields =
      RecordFields.ofList
        [ "name", DString trace.inputName; "value", RT2DT.Dval.toDT trace.input ]
    let inputs =
      [ DRecord(inputVarType, inputVarType, [], inputFields) ]
      |> Dval.list (KTCustomType(inputVarType, []))
    let typeName = traceDataTypeName ()
    let fields =
      RecordFields.ofList
        [ "trace", traceToDT trace
          "inputs", inputs
          "functionCalls", callsToDT calls.events
          "unreadableCalls", DInt64 calls.unreadableCalls
          "invalidOrder", DBool calls.invalidOrder
          "truncated", DBool calls.truncated ]
    Some(DRecord(typeName, typeName, [], fields))
  | None -> None


/// A recorded CLI invocation, without its result. Served requests, and invocations that are
/// missing, incomplete or corrupt, have none.
let private savedInput (store : Store) (traceID : string) : Option<Dval> =
  match System.Guid.TryParse traceID with
  | false, _ -> None
  | true, id ->
    let input = LibDB.Traces.getCliInput store id
    Option.map LibDB.Traces.ScriptOrEvalInput.toDT input


let private functionRunToDT (run, calls, total, slowest) =
  let tn = functionRunTypeName ()
  DRecord(
    tn,
    tn,
    [],
    RecordFields.ofList
      [ "trace", traceToDT run
        "calls", DInt64 calls
        "totalUs", DInt64 total
        "slowestUs", DInt64 slowest ]
  )

let private totalToDT (name, calls, total, slowest) =
  DTuple(DString name, DInt64 calls, [ DInt64 total; DInt64 slowest ])

let private countToDT (name, count) = DTuple(DString name, DInt64 count, [])

type private Answer =
  { runs : List<Dval>
    functionRuns : List<Dval>
    unreadableRuns : int64
    detail : Option<Dval>
    ids : List<string>
    savedInput : Option<Dval>
    fns : List<Dval>
    callOrdinals : List<Dval>
    counts : List<Dval>
    totals : List<Dval> }

let private noAnswer : Answer =
  { runs = []
    functionRuns = []
    unreadableRuns = 0L
    detail = None
    ids = []
    savedInput = None
    fns = []
    callOrdinals = []
    counts = []
    totals = [] }

let private answerToDT (a : Answer) : Dval =
  let tn = traceAnswerTypeName ()
  let totalsKT = KTTuple(VT.string, VT.int64, [ VT.int64; VT.int64 ])
  DRecord(
    tn,
    tn,
    [],
    RecordFields.ofList
      [ "runs", Dval.list (KTCustomType(traceTypeName (), [])) a.runs
        "functionRuns",
        Dval.list (KTCustomType(functionRunTypeName (), [])) a.functionRuns
        "unreadableRuns", DInt64 a.unreadableRuns
        "detail", Dval.option (KTCustomType(traceDataTypeName (), [])) a.detail
        "ids", a.ids |> List.map DString |> Dval.list KTString
        "savedInput",
        Dval.option
          (KTCustomType(LibDB.Traces.ScriptOrEvalInput.typeName (), []))
          a.savedInput
        "fns", Dval.list (KTTuple(VT.string, VT.string, [])) a.fns
        "callOrdinals", Dval.list (KTTuple(VT.string, VT.int64, [])) a.callOrdinals
        "counts", Dval.list (KTTuple(VT.string, VT.int64, [])) a.counts
        "totals", Dval.list totalsKT a.totals ]
  )

/// Match whole characters with the same case mapping as Dark's String.toUppercase.
let private matchesRoute (route : string) =
  let upper = CaseMapping.toUppercase
  let pattern = upper route
  fun entry -> pattern = "" || String.egcIndexOf (upper entry) pattern >= 0

let private answer (store : Store) (query : Query) : Answer =
  match query with
  | Newest limit ->
    let runs, skipped = Traces.list store limit
    { noAnswer with runs = List.map traceToDT runs; unreadableRuns = skipped }
  | NthRun(n, route) ->
    let id = Traces.nthRunId store n (Option.map matchesRoute route)
    { noAnswer with ids = Option.toList id }
  | Calling(fnName, limit) ->
    let runs, skipped = Traces.calling store fnName limit
    { noAnswer with runs = List.map traceToDT runs; unreadableRuns = skipped }
  | WentThrough(fnName, fnHash, limit) ->
    let rows, skipped = Traces.wentThrough store fnName fnHash limit
    { noAnswer with
        functionRuns = List.map functionRunToDT rows
        unreadableRuns = skipped }
  | ById traceID ->
    let runs = getTrace store traceID |> Option.map traceToDT |> Option.toList
    { noAnswer with runs = runs }
  | ByRoute(route, window, limit) ->
    let runs, skipped = Traces.byRoute store (matchesRoute route) window limit
    { noAnswer with runs = List.map traceToDT runs; unreadableRuns = skipped }
  | Containing _ ->
    Exception.raiseInternal "a search waits, so tracesQuery answers it" []
  | Detail traceID ->
    let d = detail store traceID
    { noAnswer with detail = d }
  | CallOrdinals traceID ->
    let ordinals =
      Traces.callOrdinals store traceID
      |> List.map (fun (name, ordinal) -> DTuple(DString name, DInt64 ordinal, []))
    { noAnswer with callOrdinals = ordinals }
  | IdsStartingWith prefix ->
    // Six, not five: enough for the caller to tell "one more" from "several more".
    let ids = LibDB.Traces.idsStartingWith store prefix 6
    { noAnswer with ids = ids }
  | SavedInput traceID ->
    let input = savedInput store traceID
    { noAnswer with savedInput = input }
  | FnsOf traceID ->
    let rows =
      Traces.fnsOf store traceID
      |> List.map (fun (name, hash) -> DTuple(DString name, DString hash, []))
    { noAnswer with fns = rows }
  | CostIn traceID ->
    { noAnswer with totals = Traces.costIn store traceID |> List.map totalToDT }
  | LoopPasses traceID ->
    { noAnswer with counts = Traces.loopPasses store traceID |> List.map countToDT }
  | FnCounts limit ->
    { noAnswer with counts = Traces.fnCounts store limit |> List.map countToDT }
  | Hotspots limit ->
    { noAnswer with totals = Traces.hotspots store limit |> List.map totalToDT }
  | StatsByHandler limit ->
    { noAnswer with
        totals = Traces.statsByHandler store limit |> List.map totalToDT }


let private selectionFromDT (selection : Dval) : Traces.Selection =
  match selection with
  | DEnum(_, _, _, "One", [ DString id ]) -> Traces.Selection.One id
  | DEnum(_, _, _, "All", []) -> Traces.Selection.All
  | DEnum(_, _, _, "Before", [ DString cutoff ]) -> Traces.Selection.Before cutoff
  | _ ->
    Exception.raiseInternal "not a Tracing.TraceSelection" [ "selection", selection ]


let fns () : List<BuiltInFn> =
  [ { name = fn "tracesRecording" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType = TBool
      description =
        "Whether this run is being recorded. Worth asking before reporting an empty result, "
        + "since with recording off every query comes back empty whatever ran."
      fn =
        (function
        | state, _, _, [| DUnit |] ->
          (LibDB.Tracing.TraceDetail.forRun state.store state.traceCaps
           <> LibDB.Tracing.TraceDetail.Off)
          |> DBool
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "tracesIsSecretName" 0
      typeParams = []
      parameters = [ Param.make "name" TString "A header or query parameter name" ]
      returnType = TBool
      description = "Whether the HTTP trace recorder redacts this field."
      fn =
        (function
        | _, _, _, [| DString name |] ->
          DBool(LibDB.Tracing.Redact.isSecretName name)
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "tracesQuery" 0
      typeParams = []
      parameters =
        [ Param.make
            "query"
            (TCustomType(NR.ok (traceQueryTypeName ()), []))
            "what to read: runs, one run's detail, an id prefix, a run's saved input, the functions or loops one run went through, or totals over recent runs" ]
      returnType = TCustomType(NR.ok (traceAnswerTypeName ()), [])
      description =
        "Read the trace store. Runs come newest first. WentThrough pairs each run with its timing."
      fn =
        (function
        | exeState, _, _, [| q |] ->
          LibDB.Tracing.TraceRetention.markLost exeState.store
          match queryFromDT q with
          // Printing each stored value runs the printer, which can wait like any other run.
          | Containing(pattern, limit) ->
            task {
              let! rows, skipped = containing exeState pattern limit
              return
                answerToDT { noAnswer with runs = rows; unreadableRuns = skipped }
            }
            |> LibExecution.Pending.ofTask
          | query -> answerToDT (answer exeState.store query)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.TraceRead ]
      deprecated = NotDeprecated }


    { name = fn "tracesDelete" 0
      typeParams = []
      parameters =
        [ Param.make
            "which"
            (TCustomType(NR.ok (traceSelectionTypeName ()), []))
            "one run by full id, every run, the runs before a cutoff, or all but the newest few" ]
      returnType = TInt64
      description =
        "Delete the runs a `Tracing.TraceSelection` names, with their calls and the executions "
        + "they were the logs of. Returns how many runs went. `AllButNewest` is the same pass "
        + "retention runs after every store, so it keeps any run a suspended execution still "
        + "needs."
      fn =
        (function
        | exeState, _, _, [| DEnum(_, _, _, "AllButNewest", [ DInt64 keepN ]) |] ->
          let deleted =
            LibDB.Tracing.TraceRetention.prune exeState.store (Some keepN) None
          LibDB.Tracing.TraceRetention.sweepOrphans exeState.store
          LibDB.Tracing.TraceRetention.vacuumIfMostlyFree exeState.store
          Dval.dint64 (int64 deleted)
        | exeState, _, _, [| (DEnum _ as which) |] ->
          let ids = Traces.selectedIds exeState.store (selectionFromDT which)
          match which, ids with
          // One id nobody has: nothing to do, and no sweep either.
          | DEnum(_, _, _, "One", _), [] -> ()
          | _ ->
            LibDB.Tracing.TraceRetention.deleteTraces exeState.store ids
            LibDB.Tracing.TraceRetention.sweepOrphans exeState.store
            LibDB.Tracing.TraceRetention.vacuumIfMostlyFree exeState.store
          Dval.dint64 (int64 (List.length ids))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.TraceWrite ]
      deprecated = NotDeprecated }


    { name = fn "tracesSetPinned" 0
      typeParams = []
      parameters =
        [ Param.make "traceID" TString "the full id"; Param.make "pinned" TBool "" ]
      returnType = TBool
      description =
        "Pin a run so retention never drops it, or unpin it. Returns whether a run had that id."
      fn =
        (function
        | exeState, _, _, [| DString traceID; DBool pinned |] ->
          let found = LibDB.Traces.setPinned exeState.store traceID pinned
          DBool found
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.TraceWrite ]
      deprecated = NotDeprecated }


    // ───────── a trace is a run: resuming it, forking it ─────────

    { name = fn "tracesFork" 0
      typeParams = []
      parameters =
        [ Param.make "traceID" TString ""
          Param.make "at" (TypeReference.option TInt64) "" ]
      returnType = TypeReference.result TString TString
      description =
        "A new run branched from this one: the same input, its log up to `at` (a position in "
        + "the log; the whole log when None), suspended so `resume` takes it from there."
      fn =
        (function
        | exeState, _, _, [| DString traceID; at |] ->
          let at =
            match at with
            | DEnum(_, _, _, "Some", [ DInt64 n ]) -> Some n
            | _ -> None
          match System.Guid.TryParse traceID with
          | false, _ -> Dval.resultError KTString KTString (DString "not an id")
          | true, id ->
            match LibDB.Traces.fork exeState.store id at with
            | Ok child -> Dval.resultOk KTString KTString (DString(string child))
            | Error msg -> Dval.resultError KTString KTString (DString msg)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.TraceWrite ]
      deprecated = NotDeprecated }


    { name = fn "tracingLog" 0
      typeParams = [ "a" ]
      parameters =
        [ Param.make "field" TString ""; Param.make "value" (TVariable "a") "" ]
      returnType = TUnit
      description =
        "Add a field to this run's trace. Does nothing else: the trace's log keeps the call, "
        + "with its arguments, like any impure call."
      fn =
        (function
        | _, _, _, [| DString _; _ |] -> DUnit
        | _ -> incorrectArgs ())
      // Impure so it is logged; a replay answers it from the log like any other.
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated } ]


let builtins () = LibExecution.Builtin.make [] (fns ())
