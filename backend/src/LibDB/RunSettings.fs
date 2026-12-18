/// The settings each run reads from the store when it starts: the `exec.*` caps, how list ops
/// spread, and the `trace.*` caps. A `dark config set` reaches the next run, not the next start.
module LibDB.RunSettings

open Prelude

module RT = LibExecution.RuntimeTypes

let keys : List<string> =
  [ "exec.maxInstructions"
    "exec.maxBytes"
    "exec.spread"
    "exec.spreadCrossover"
    "exec.spreadMinChunk"
    "exec.spreadPredict"
    "trace.maxEvents"
    "trace.keep"
    "trace.maxMb" ]

/// The settings as the store has them now; empty when it cannot answer.
let read (store : Store) : Map<string, string> =
  try
    Config.getMany store keys
  with _ ->
    Map.empty

let private whole (settings : Map<string, string>) (key : string) : Option<int64> =
  match Map.tryFind key settings with
  | Some v ->
    match System.Int64.TryParse v with
    | true, n when n >= 0L -> Some n
    | _ -> None
  | None -> None

/// <param state> with the caps, spread and trace caps of <param settings>. A cap never goes below
/// 0 (none); the trace caps keep the state's `record`, which comes from a flag.
let apply
  (settings : Map<string, string>)
  (state : RT.ExecutionState)
  : RT.ExecutionState =
  let cap key = whole settings key |> Option.defaultValue 0L
  { state with
      exec =
        { state.exec with
            maxInstructions = cap "exec.maxInstructions"
            maxBytes = cap "exec.maxBytes" }
      spread =
        { state.spread with
            on = Map.tryFind "exec.spread" settings <> Some "off"
            crossover =
              whole settings "exec.spreadCrossover"
              |> Option.defaultValue (RT.SpreadSettings.defaults ()).crossover
            minChunk =
              whole settings "exec.spreadMinChunk"
              |> Option.defaultValue (RT.SpreadSettings.defaults ()).minChunk
            predict = Map.tryFind "exec.spreadPredict" settings = Some "on" }
      traceCaps =
        { Tracing.TraceRetention.caps
            (Map.tryFind "trace.maxEvents" settings)
            (Map.tryFind "trace.keep" settings)
            (Map.tryFind "trace.maxMb" settings) with
            record = state.traceCaps.record } }

/// <param state> with the settings its host reads now, when it has a reader.
let refreshed (state : RT.ExecutionState) : RT.ExecutionState =
  match state.host.settings with
  | Some readNow -> apply (readNow ()) state
  | None -> state
