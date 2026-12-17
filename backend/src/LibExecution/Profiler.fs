/// `dark profile`: the host turns on the interpreter's counters and per-call timing for one run,
/// and cuts the run into slices, a new one at every wait for input (a key in the interactive
/// CLI). Dark code never reads any of it.
///
/// Every VM counts into `InterpreterStats.Shared` while this is on. A slice is the difference
/// between that set at the start of a wait for input and at the start of the one before.
module LibExecution.Profiler

open System.Collections.Generic

open Prelude
open RuntimeTypes

type FnRow = { calls : int64; ticks : int64; allocBytes : int64 }

/// What ran between two waits for input. `ticks` are `now ()` ticks, so the wait is not in them.
type Slice =
  {
    /// What the wait before this slice answered ("" for the first slice): a key's name, or the
    /// kind of event.
    input : string
    ticks : int64
    instructions : int64
    frames : int64
    builtinCalls : int64
    packageCalls : int64
    /// Everything the process allocated, the host included.
    allocBytes : int64
    builtins : Dictionary<string, FnRow>
    /// By hash.
    packageFns : Dictionary<string, FnRow>
  }

type private Session =
  { slices : ResizeArray<Slice>
    mutable last : Slice
    mutable waitingSince : int64
    mutable nextInput : string }

let private sync = obj ()
let mutable private session : Session option = None

/// Ticks spent waiting for input so far, which `now` leaves out.
let mutable private waited = 0L

/// The clock per-call timing reads: the Stopwatch, less the time spent waiting for input, so a
/// fn that waits for a key (the interactive loop) is not charged for the wait.
let now () : int64 = System.Diagnostics.Stopwatch.GetTimestamp() - waited

let isOn () : bool = session.IsSome

let private rowsOf
  (timing : Dictionary<string, int64>)
  (counts : Dictionary<string, int64>)
  (alloc : Dictionary<string, int64>)
  : Dictionary<string, FnRow> =
  let rows = Dictionary<string, FnRow>()
  for kv in counts do
    let mutable t = 0L
    let mutable a = 0L
    timing.TryGetValue(kv.Key, &t) |> ignore<bool>
    alloc.TryGetValue(kv.Key, &a) |> ignore<bool>
    rows[kv.Key] <- { calls = kv.Value; ticks = t; allocBytes = a }
  rows

/// The shared set's totals now, as a slice from the start of the run.
let private totals (input : string) : Slice =
  let s = InterpreterStats.Shared
  s.JoinFinished()
  // Another process may be counting into these as they are copied; a copy that raced one is
  // taken again.
  let rec copy (tries : int) =
    try
      rowsOf s.builtinTiming s.builtinCounts s.builtinAlloc,
      rowsOf s.packageFnTiming s.packageFnCounts (Dictionary())
    with :? System.InvalidOperationException when tries > 0 ->
      copy (tries - 1)
  let builtins, packageFns = copy 5
  { input = input
    ticks = now ()
    instructions = s.instructionCount
    frames = s.framePushCount
    builtinCalls = s.builtinCallCount
    packageCalls = s.packageCallCount
    allocBytes = System.GC.GetTotalAllocatedBytes true
    builtins = builtins
    packageFns = packageFns }

let private minus
  (after : Dictionary<string, FnRow>)
  (before : Dictionary<string, FnRow>)
  : Dictionary<string, FnRow> =
  let rows = Dictionary<string, FnRow>()
  for kv in after do
    let b =
      match before.TryGetValue kv.Key with
      | true, b -> b
      | false, _ -> { calls = 0L; ticks = 0L; allocBytes = 0L }
    if kv.Value.calls > b.calls then
      rows[kv.Key] <-
        { calls = kv.Value.calls - b.calls
          ticks = max 0L (kv.Value.ticks - b.ticks)
          allocBytes = kv.Value.allocBytes - b.allocBytes }
  rows

/// Close the slice that ran since the last one: what it did, under the input that started it.
let private closeSlice (s : Session) : unit =
  let t = totals s.nextInput
  let l = s.last
  s.slices.Add
    { input = s.nextInput
      ticks = t.ticks - l.ticks
      instructions = t.instructions - l.instructions
      frames = t.frames - l.frames
      builtinCalls = t.builtinCalls - l.builtinCalls
      packageCalls = t.packageCalls - l.packageCalls
      allocBytes = t.allocBytes - l.allocBytes
      builtins = minus t.builtins l.builtins
      packageFns = minus t.packageFns l.packageFns }
  s.last <- t

/// Turn counting and per-call timing on for every VM, and start the first slice.
let start () : unit =
  lock sync (fun () ->
    let s = InterpreterStats.Shared
    s.reset ()
    s.enabled <- true
    s.detailedTiming <- true
    session <-
      Some
        { slices = ResizeArray()
          last = totals ""
          waitingSince = 0L
          nextInput = "" })

/// The program is about to wait for input: the slice so far ends here.
let waitingForInput () : unit =
  match session with
  | None -> ()
  | Some s ->
    lock sync (fun () ->
      if s.waitingSince = 0L then
        closeSlice s
        s.waitingSince <- System.Diagnostics.Stopwatch.GetTimestamp())

/// The wait ended with <param input>, which names the next slice.
let gotInput (input : string) : unit =
  match session with
  | None -> ()
  | Some s ->
    lock sync (fun () ->
      if s.waitingSince <> 0L then
        // `now` leaves the wait out from here on, so it carries on from where the last totals
        // were taken, as the wait began.
        waited <-
          waited + (System.Diagnostics.Stopwatch.GetTimestamp() - s.waitingSince)
        s.waitingSince <- 0L
        s.nextInput <- input)

/// What was typed, for a slice's name: control bytes in caret notation (`^[[B` for Down).
let typedName (bytes : byte[]) : string =
  System.Text.Encoding.UTF8.GetString bytes
  |> String.collect (fun c ->
    if c = '\u007f' then "^?"
    elif c < ' ' then "^" + string (char (int c + 64))
    else string c)

/// What a wait names the slice after it when all it said was that stdin has something to read.
let stdinReadable = "Readable"

/// A read of stdin brought <param bytes>: they name the slice when its wait only said
/// `stdinReadable`.
let readStdin (bytes : byte[]) : unit =
  match session with
  | Some s when bytes.Length > 0 ->
    lock sync (fun () ->
      if s.nextInput = stdinReadable then s.nextInput <- typedName bytes)
  | _ -> ()

/// End the run: close the last slice (unless the run ended waiting for input), turn counting
/// off and hand back every slice, in order.
let finish () : list<Slice> =
  lock sync (fun () ->
    match session with
    | None -> []
    | Some s ->
      if s.waitingSince = 0L then closeSlice s
      session <- None
      let stats = InterpreterStats.Shared
      stats.detailedTiming <- false
      stats.enabled <- false
      List.ofSeq s.slices)
