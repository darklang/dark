/// `dark profile <command…>`: the report. `LibExecution.Profiler` collects the slices; this
/// names their package fns and writes them to a file, and `Darklang.Cli.Profile.summary` says what
/// is in it on stderr.
///
/// The file is JSON lines, one object per line:
///   {"kind":"run","command":…,"build":…,"commit":…,"started":…}
///   {"kind":"slice","index":…,"input":…,"wallMs":…,"instructions":…,"frames":…,
///    "builtinCalls":…,"packageCalls":…,"allocBytes":…,"fns":[{"fn":…,"kind":"package"|"builtin",
///    "calls":…,"ns":…,"allocBytes":…}, …]}
/// one slice per stretch between waits for input. A package fn's `ns` includes its callees (a
/// recursive fn's is taken at its outermost call only); a
/// builtin's `allocBytes` is what its body allocated (package fns have none).
module Cli.Profile

open System


open Prelude

module Profiler = LibExecution.Profiler
module PT = LibExecution.ProgramTypes
module RT = LibExecution.RuntimeTypes
module Exe = LibExecution.Execution

let private buildMode : string =
#if DEBUG
  "debug"
#else
  if Runtime.CompilerServices.RuntimeFeature.IsDynamicCodeSupported then
    "release-r2r"
  else
    "release-aot"
#endif

let private nsPerTick = 1_000_000_000.0 / float Diagnostics.Stopwatch.Frequency
let private ns (ticks : int64) : int64 = int64 (float ticks * nsPerTick)

/// A row of the report: one fn in one slice.
type private Row =
  { fn : string; kind : string; calls : int64; ns : int64; allocBytes : int64 }

/// Each hash's name, the shortest of the names it has; the hash itself where it has none.
let private namesOf
  (store : Store)
  (branch : PT.BranchId)
  (hashes : seq<string>)
  : Map<string, string> =
  let pm = LibDB.PackageManager.ptForBranch store branch
  hashes
  |> Seq.distinct
  |> Seq.map (fun h ->
    let name =
      try
        pm.getFnLocations (PT.Hash h)
        |> List.map (fun l ->
          String.concat "." ([ l.owner ] @ l.modules @ [ l.name ]))
        |> List.sortBy String.length
        |> List.tryHead
      with _ ->
        None
    h, name |> Option.defaultValue $"{h.Substring(0, min 12 h.Length)} (unnamed)")
  |> Map.ofSeq

let private rowsOf (names : Map<string, string>) (s : Profiler.Slice) : List<Row> =
  let rows
    (kind : string)
    (name : string -> string)
    (d : System.Collections.Generic.Dictionary<string, Profiler.FnRow>)
    =
    [ for kv in d ->
        { fn = name kv.Key
          kind = kind
          calls = kv.Value.calls
          ns = ns kv.Value.ticks
          allocBytes = kv.Value.allocBytes } ]
  rows "package" (fun h -> Map.find h names |> Option.defaultValue h) s.packageFns
  @ rows "builtin" (fun n -> $"Builtin.{n}") s.builtins

let private write
  (path : string)
  (command : string)
  (started : DateTime)
  (slices : List<Profiler.Slice * List<Row>>)
  : List<string> =
  let opts =
    Text.Json.JsonWriterOptions(
      Indented = false,
      Encoder = Text.Encodings.Web.JavaScriptEncoder.UnsafeRelaxedJsonEscaping
    )
  let line (f : Text.Json.Utf8JsonWriter -> unit) : string =
    use ms = new IO.MemoryStream()
    (use w = new Text.Json.Utf8JsonWriter(ms, opts)
     w.WriteStartObject()
     f w
     w.WriteEndObject())
    Text.Encoding.UTF8.GetString(ms.ToArray())
  let lines =
    [ line (fun w ->
        w.WriteString("kind", "run")
        w.WriteString("command", command)
        w.WriteString("build", buildMode)
        w.WriteString("commit", LibConfig.Config.buildHash)
        w.WriteString("started", started.ToString("o")))
      for i, (s, rows) in List.indexed slices do
        line (fun w ->
          w.WriteString("kind", "slice")
          w.WriteNumber("index", i)
          w.WriteString("input", s.input)
          w.WriteNumber("wallMs", Math.Round(float (ns s.ticks) / 1e6, 3))
          w.WriteNumber("instructions", s.instructions)
          w.WriteNumber("frames", s.frames)
          w.WriteNumber("builtinCalls", s.builtinCalls)
          w.WriteNumber("packageCalls", s.packageCalls)
          w.WriteNumber("allocBytes", s.allocBytes)
          w.WriteStartArray("fns")
          for r in rows |> List.sortByDescending (fun r -> r.ns) do
            w.WriteStartObject()
            w.WriteString("fn", r.fn)
            w.WriteString("kind", r.kind)
            w.WriteNumber("calls", r.calls)
            w.WriteNumber("ns", r.ns)
            if r.kind = "builtin" then w.WriteNumber("allocBytes", r.allocBytes)
            w.WriteEndObject()
          w.WriteEndArray()) ]
  IO.Directory.CreateDirectory(IO.Path.GetDirectoryName path)
  |> ignore<IO.DirectoryInfo>
  IO.File.WriteAllLines(path, lines)
  lines

/// Write the run's profile and print its summary on stderr.
let report
  (state : RT.ExecutionState)
  (command : string)
  (started : DateTime)
  (slices : List<Profiler.Slice>)
  : unit =
  try
    let names =
      slices
      |> Seq.collect (fun s -> s.packageFns.Keys)
      |> namesOf state.store state.branchId
    let slices = slices |> List.map (fun s -> s, rowsOf names s)
    let path =
      IO.Path.Combine(
        state.store.runDir,
        "profiles",
        $"""{started.ToString("yyyyMMdd-HHmmss")}-{Environment.ProcessId}.jsonl"""
      )
    let lines = write path command started slices
    let summary =
      RT.FQFnName.fqPackage (LibExecution.PackageRefs.Fn.Cli.Profile.summary ())
    let args =
      NEList.ofList (RT.DString path) [ RT.DString(String.concat "\n" lines) ]
    match
      LibExecution.HostEvents.runHere (fun () ->
        Exe.executeFunction state summary [] args)
    with
    | Ok(RT.DString text) -> Console.Error.WriteLine text
    | _ -> Console.Error.WriteLine $"profile  {path}"
  with e ->
    Console.Error.WriteLine $"error: could not write the profile ({e.Message})"
