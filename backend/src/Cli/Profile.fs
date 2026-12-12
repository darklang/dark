/// `dark profile <command…>`: the report. `LibExecution.Profiler` collects the slices; this
/// names their package fns, writes them to a file and prints a summary on stderr.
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
  (branch : PT.BranchId)
  (hashes : seq<string>)
  : Map<string, string> =
  let pm = LibDB.PackageManager.ptForBranch branch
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
  : unit =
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

let private bytes (n : int64) : string =
  if n >= 1024L * 1024L then $"{float n / 1048576.0:F1} MB"
  elif n >= 1024L then $"{float n / 1024.0:F1} KB"
  else $"{n} B"

let private ms (n : int64) : string = $"{float n / 1e6:F1}"

let private median (xs : List<int64>) : int64 =
  match List.sort xs with
  | [] -> 0L
  | sorted -> sorted[List.length sorted / 2]

/// The summary: one line per slice, then the fns that took the longest, package fns and
/// builtins apart (a package fn's time includes its callees, a builtin's does not).
let private summary
  (path : string)
  (slices : List<Profiler.Slice * List<Row>>)
  : List<string> =
  let many = List.length slices > 1
  let shown = 40
  let sliceLines =
    [ $"""  {"#", 4}  {"input", -14} {"wall ms", 9} {"instructions", 13} {"allocated", 10}"""
      for i, (s, _) in List.indexed slices |> List.truncate shown do
        let input = if s.input = "" then "(start)" else s.input
        $"  {i, 4}  {input, -14} {ms (ns s.ticks), 9} {s.instructions, 13:N0} {bytes s.allocBytes, 10}"
      if List.length slices > shown then
        $"  … {List.length slices - shown} more in the file" ]

  let top (kind : string) (count : int) =
    let byFn =
      slices
      |> List.collect (fun (_, rows) -> rows |> List.filter (fun r -> r.kind = kind))
      |> List.groupBy (fun r -> r.fn)
      |> Map.toList
      |> List.map (fun (fn, rows) ->
        let total = rows |> List.sumBy (fun r -> r.ns)
        let calls = rows |> List.sumBy (fun r -> r.calls)
        let perSlice = rows |> List.map (fun r -> r.ns)
        // A fn absent from a slice took nothing in it.
        let perSlice =
          perSlice @ List.replicate (List.length slices - List.length perSlice) 0L
        fn, total, calls, median perSlice, List.max perSlice)
      |> List.sortByDescending (fun (_, total, _, _, _) -> total)
      |> List.truncate count
    if List.isEmpty byFn then
      []
    else
      let header =
        if many then
          $"""  {"ms", 9} {"calls", 9} {"us/call", 10} {"median", 8} {"worst", 8}  {kind} (ms per input: median, worst)"""
        else
          $"""  {"ms", 9} {"calls", 9} {"us/call", 10}  {kind}"""
      ""
      :: header
      :: [ for fn, total, calls, med, worst in byFn ->
             let perCall =
               if calls = 0L then 0.0 else float total / float calls / 1000.0
             if many then
               $"  {ms total, 9} {calls, 9:N0} {perCall, 10:F1} {ms med, 8} {ms worst, 8}  {fn}"
             else
               $"  {ms total, 9} {calls, 9:N0} {perCall, 10:F1}  {fn}" ]

  [ $"profile  {path}"; "" ] @ sliceLines @ top "package" 15 @ top "builtin" 10

/// Write the run's profile and print its summary on stderr.
let report
  (branch : PT.BranchId)
  (command : string)
  (started : DateTime)
  (slices : List<Profiler.Slice>)
  : unit =
  try
    let names = slices |> Seq.collect (fun s -> s.packageFns.Keys) |> namesOf branch
    let slices = slices |> List.map (fun s -> s, rowsOf names s)
    let path =
      IO.Path.Combine(
        LibConfig.Config.runDir,
        "profiles",
        $"""{started.ToString("yyyyMMdd-HHmmss")}-{Environment.ProcessId}.jsonl"""
      )
    write path command started slices
    summary path slices |> List.iter Console.Error.WriteLine
  with e ->
    Console.Error.WriteLine $"error: could not write the profile ({e.Message})"
