/// Standard libraries for reading data from the user via the CLI
module Builtins.Cli.Libs.Stdin

open System
open System.Threading.Tasks

open Prelude

open LibExecution.RuntimeTypes
open LibExecution.Effects
module Builtin = LibExecution.Builtin
module PackageRefs = LibExecution.PackageRefs
module NR = LibExecution.RuntimeTypes.NameResolution
module HE = LibExecution.HostEvents
module Scheduler = LibExecution.Scheduler
module Dval = LibExecution.Dval
module Bytes = LibExecution.Bytes

open Builtin.Shortcuts

module Pending = LibExecution.Pending

/// Terminal resize, so a full-screen view can repaint without waiting for a keystroke.
///
/// The render loop samples the terminal size at the top of each pass, but the pass blocks on a keypress, so
/// resizing while idle would leave a stale frame until a key. SIGWINCH sets a flag; `readKeyOrPaste`
/// polls it and reports a keypress nobody handles, which is enough to send the loop round again and repaint
/// at the new size.
module private Resize =
  let mutable private pending = false

  let private registration =
    lazy
      (try
        Some(
          System.Runtime.InteropServices.PosixSignalRegistration.Create(
            System.Runtime.InteropServices.PosixSignal.SIGWINCH,
            fun ctx ->
              // Don't cancel: SIGWINCH has no default action worth suppressing, and cancelling it on a
              // platform that reuses the handler for something else would be rude.
              pending <- true
          )
        )
       with _ ->
         // Windows, or a runtime without POSIX signals: a resize repaints on the next key there.
         None)

  /// Start listening. Idempotent, and safe to call from the read path.
  let arm () : unit =
    registration.Force()
    |> ignore<System.Runtime.InteropServices.PosixSignalRegistration option>

  /// Consume a pending resize, if there is one.
  let takePending () : bool =
    if pending then
      pending <- false
      true
    else
      false


/// How long a gap ends a burst, and how long a burst may run in total.
///
/// A wheel spin sends events a few ms apart, so 4ms of quiet is comfortably a pause without ever waiting on a
/// human. The budget is the backstop. These are two clocks on purpose - one restarted per key, one never
/// restarted: sharing one and restarting it makes the budget unreachable, because a continuous producer keeps
/// resetting the very clock the budget is measured on.
let private quietMs = 4.0
let private burstBudgetMs = 40.0

/// Mouse actions reported to `Stdlib.Cli.Stdin.Mouse.Button`.
type MouseButton =
  | Left
  | Middle
  | Right
  | WheelUp
  | WheelDown
  | Drag
  | Release

/// A press, wheel step, left drag or left release. Coordinates are zero-based.
type MouseEvent =
  { button : MouseButton
    row : int
    column : int
    shift : bool
    alt : bool
    ctrl : bool }

/// Parse the body and final letter of an SGR mouse report. Ignore unsupported
/// buttons, horizontal scrolling and motion or releases without the left button.
let parseSgrMouse (body : string) (final : char) : MouseEvent option =
  let number (s : string) : int option =
    match Int32.TryParse s with
    | true, n when n >= 0 -> Some n
    | _ -> None
  match body.Split ';' |> Array.map number with
  | [| Some code; Some x; Some y |] when
    (final = 'M' || final = 'm') && x >= 1 && y >= 1
    ->
    let button =
      // Bit 32 marks motion. The low two bits identify the button or, with bit 64
      // set, the wheel direction. A final `m` marks a release.
      if final = 'm' then
        if code &&& (64 ||| 128 ||| 3) = 0 then Some Release else None
      elif code &&& 32 <> 0 then
        if code &&& (64 ||| 128 ||| 3) = 0 then Some Drag else None
      else
        match code &&& (64 ||| 128 ||| 3) with
        | 0 -> Some Left
        | 1 -> Some Middle
        | 2 -> Some Right
        | 64 -> Some WheelUp
        | 65 -> Some WheelDown
        | _ -> None
    button
    |> Option.map (fun button ->
      { button = button
        row = y - 1
        column = x - 1
        shift = code &&& 4 <> 0
        alt = code &&& 8 <> 0
        ctrl = code &&& 16 <> 0 })
  | _ -> None


/// A single event before coalescing.
type private Raw =
  | RawKey of ConsoleKeyInfo
  | RawMouse of MouseEvent
  /// An unsupported mouse report. Skip it without exposing its bytes as keys.
  | RawIgnored

/// Replay keys that looked like the start of a mouse report in their original
/// order.
let private unread = ResizeArray<ConsoleKeyInfo>()

/// Keep the first event after a burst for the next read. For example, coalescing
/// Down Down Enter should return two Downs and leave Enter pending.
let mutable private pushedBack : Raw option = None

/// Is buffered or terminal input available without blocking?
let private inputWaiting () : bool =
  pushedBack.IsSome || unread.Count > 0 || Console.KeyAvailable

/// Wait up to `ms` for stdin to have something to read, returning as soon as it does. A sleep
/// in its place added up to `ms` to every key.
let private waitForInput (ms : int) : unit =
  if OperatingSystem.IsWindows() || not (LibExecution.HostPosix.waitForStdin ms) then
    Threading.Thread.Sleep ms

let private nextKey () : ConsoleKeyInfo =
  if unread.Count > 0 then
    let k = unread[0]
    unread.RemoveAt 0
    k
  else
    Console.ReadKey true

/// Read a key or assemble an SGR mouse event from the keys returned by
/// `Console.ReadKey`. Some runtimes combine Escape and `[` into Alt+[. If the
/// sequence turns out to be ordinary input, replay the keys in order.
let private readRaw () : Raw =
  match pushedBack with
  | Some raw ->
    pushedBack <- None
    raw
  | None ->
    let first = nextKey ()
    let consumed = ResizeArray<ConsoleKeyInfo>()
    // A report can span several reads.
    let more () : bool =
      if unread.Count > 0 || Console.KeyAvailable then
        true
      else
        waitForInput 5
        Console.KeyAvailable
    let take () : char option =
      if more () then
        let k = nextKey ()
        consumed.Add k
        Some k.KeyChar
      else
        None
    let notAReport () : Raw =
      unread.InsertRange(0, consumed)
      RawKey first
    let altBracket =
      first.KeyChar = '['
      && (first.Modifiers &&& ConsoleModifiers.Alt) <> ConsoleModifiers.None
    let opened =
      if altBracket then
        true
      elif
        first.Key = ConsoleKey.Escape && (unread.Count > 0 || Console.KeyAvailable)
      then
        take () = Some '['
      else
        false
    if not opened then
      notAReport ()
    elif take () <> Some '<' then
      notAReport ()
    else
      let body = Text.StringBuilder()
      let mutable final = None
      let mutable reading = true
      while reading do
        match take () with
        | Some c when Char.IsAsciiDigit c || c = ';' ->
          body.Append c |> ignore<Text.StringBuilder>
          if body.Length > 24 then reading <- false
        | Some c when c = 'M' || c = 'm' ->
          final <- Some c
          reading <- false
        | _ -> reading <- false
      match final with
      | None -> notAReport ()
      | Some final ->
        match parseSgrMouse (body.ToString()) final with
        | Some ev -> RawMouse ev
        | None -> RawIgnored


/// One terminal read, including any pasted text, key repeat count or wheel count.
type private Input =
  | KeyInput of ConsoleKeyInfo * string option * int
  | MouseInput of MouseEvent * int

/// Count consecutive events matching `sameRun` until a pause or the time limit.
/// Save the first nonmatching event for the next read.
let private countRun (sameRun : Raw -> bool) : int =
  let burstStart = Diagnostics.Stopwatch.StartNew()
  let sinceLast = Diagnostics.Stopwatch.StartNew()
  let mutable repeat = 1
  let mutable draining = true
  while draining do
    if inputWaiting () then
      match readRaw () with
      | RawIgnored -> ()
      | raw when sameRun raw ->
        repeat <- repeat + 1
        sinceLast.Restart()
      | raw ->
        pushedBack <- Some raw
        draining <- false
    elif
      sinceLast.Elapsed.TotalMilliseconds < quietMs
      && burstStart.Elapsed.TotalMilliseconds < burstBudgetMs
    then
      Threading.Thread.Sleep 1
    else
      draining <- false
  repeat

/// Read a key, paste or mouse event. Group repeated control keys and wheel events
/// so the caller can render once per burst. Decide whether a burst contains text
/// after reading it, since a paste can start with a newline or tab.
let rec private readKeyOrPaste () : Input =
  // What a single key contributes to pasted text (newlines/tabs preserved).
  let pasteText (k : ConsoleKeyInfo) : string option =
    match k.Key with
    | ConsoleKey.Enter -> Some "\n"
    | ConsoleKey.Tab -> Some "\t"
    | _ ->
      let c = k.KeyChar
      if c = '\u0000' || Char.IsControl c then None else Some(string c)

  // An ordinary printable character. A paste reports one of these as its key so
  // the Dark side inserts it instead of acting on Enter/Tab/etc.
  let isPrintable (k : ConsoleKeyInfo) =
    k.KeyChar <> '\u0000' && not (Char.IsControl k.KeyChar)

  // Redirected stdin (pipe / file / `< /dev/null` / daemon) isn't a TTY, so `Console.ReadKey` throws
  // InvalidOperation_ConsoleReadKeyOnFile mid-loop and crashes a full-screen view with a raw stack trace.
  // Report Escape (every view treats it as "quit") so it exits cleanly instead.
  if Console.IsInputRedirected then
    KeyInput(
      ConsoleKeyInfo('\u001b', ConsoleKey.Escape, false, false, false),
      None,
      1
    )
  else

    Resize.arm ()

    // Return any event saved at the end of the previous burst first.
    let held = pushedBack.IsSome

    // Poll so resizing the terminal can wake the loop without a keypress.
    let mutable resized = false
    while not (inputWaiting ()) && not resized do
      if Resize.takePending () then resized <- true else waitForInput 15

    if resized then
      // Wake the loop to check the new size and repaint.
      KeyInput(
        ConsoleKeyInfo('\u0000', ConsoleKey.NoName, false, false, false),
        None,
        1
      )
    else

      match readRaw () with
      | RawIgnored -> readKeyOrPaste ()
      | RawMouse ev ->
        match ev.button with
        | WheelUp
        | WheelDown ->
          // Group wheel events by direction even if the pointer moves.
          let sameNotch (raw : Raw) =
            match raw with
            | RawMouse next -> next.button = ev.button
            | _ -> false
          MouseInput(ev, countRun sameNotch)
        | Drag ->
          // Keep only the latest position in a drag.
          let mutable latest = ev
          let mutable draining = true
          while draining && inputWaiting () do
            match readRaw () with
            | RawMouse next when next.button = Drag -> latest <- next
            | RawIgnored -> ()
            | other ->
              pushedBack <- Some other
              draining <- false
          MouseInput(latest, 1)
        | Left
        | Middle
        | Right
        | Release -> MouseInput(ev, 1)
      | RawKey first ->
        if held || not (inputWaiting ()) then
          KeyInput(first, None, 1)
        else
          let sb = System.Text.StringBuilder()
          let append (text : string) : unit =
            sb.Append text |> ignore<System.Text.StringBuilder>
          let firstIsPrintable = isPrintable first
          let mutable printableKey = if firstIsPrintable then Some first else None
          pasteText first |> Option.iter append
          let sameRun (raw : Raw) : bool =
            match raw with
            | RawKey k when k.Key = first.Key && k.Modifiers = first.Modifiers ->
              pasteText k |> Option.iter append
              if isPrintable k then printableKey <- Some k
              true
            | RawKey k when firstIsPrintable ->
              // Once a paste starts, keep collecting different characters.
              pasteText k |> Option.iter append
              if isPrintable k then printableKey <- Some k
              true
            // A different key ends a control-key run, and so does the mouse.
            | _ -> false
          let repeat = countRun sameRun
          let pasted = sb.ToString()
          if pasted = "" then
            // No printable text appeared in this burst.
            KeyInput(first, None, repeat)
          else
            KeyInput(Option.defaultValue first printableKey, Some pasted, 1)

/// The Dark type name for a mouse event.
let private mouseEventType () : FQTypeName.FQTypeName =
  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Cli.Stdin.mouseEvent ())

/// Build a `Stdlib.Cli.Stdin.KeyRead` for a key or mouse event.
let private readToDval
  (readKey : ConsoleKeyInfo)
  (pasteText : string option)
  (repeat : int)
  (mouse : Dval)
  : Dval =
  let altHeld = (readKey.Modifiers &&& ConsoleModifiers.Alt) <> ConsoleModifiers.None
  let shiftHeld =
    (readKey.Modifiers &&& ConsoleModifiers.Shift) <> ConsoleModifiers.None
  let ctrlHeld =
    (readKey.Modifiers &&& ConsoleModifiers.Control) <> ConsoleModifiers.None

  let modifiers =
    let typeName =
      FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Cli.Stdin.modifiers ())
    let fields =
      [ "alt", DBool altHeld; "shift", DBool shiftHeld; "ctrl", DBool ctrlHeld ]
    DRecord(typeName, typeName, [], RecordFields.ofList fields)

  // Key's cases are named after ConsoleKey's, one for one
  let keyCaseName =
    if System.Enum.IsDefined readKey.Key then string readKey.Key else "None"

  let key =
    let typeName = FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Cli.Stdin.key ())
    DEnum(typeName, typeName, [], keyCaseName, [])

  // Get character representation based on keyboard layout.
  // For a paste, report the whole pasted run so it's inserted in one go;
  // otherwise only include keyChar for printable characters.
  let keyChar =
    match pasteText with
    | Some text -> DString(String.normalizeOutside text)
    | None ->
      let ch = readKey.KeyChar
      if System.Char.IsControl(ch) || ch = '\u0000' then
        DString "" // Empty string for control/special keys
      else
        ch |> string |> String.normalizeOutside |> DString

  let keyRead =
    let typeName =
      FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Cli.Stdin.keyRead ())
    DRecord(
      typeName,
      typeName,
      [],
      RecordFields.ofList
        [ "key", key
          "modifiers", modifiers
          "keyChar", keyChar
          "repeat", Dval.dint64 (int64 repeat)
          "mouse", mouse ]
    )

  keyRead


/// Convert a keypress to a Dark `KeyRead`.
let keyReadToDval
  (readKey : ConsoleKeyInfo)
  (pasteText : string option)
  (repeat : int)
  : Dval =
  readToDval
    readKey
    pasteText
    repeat
    (Dval.optionNone (KTCustomType(mouseEventType (), [])))


/// Store the mouse event in `KeyRead.mouse` and the wheel count in `repeat`.
let mouseReadToDval (ev : MouseEvent) (notches : int) : Dval =
  let buttonType =
    FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Cli.Stdin.mouseButton ())
  let eventType = mouseEventType ()
  let button =
    let case =
      match ev.button with
      | Left -> "Left"
      | Middle -> "Middle"
      | Right -> "Right"
      | WheelUp -> "WheelUp"
      | WheelDown -> "WheelDown"
      | Drag -> "Drag"
      | Release -> "Release"
    DEnum(buttonType, buttonType, [], case, [])
  let event =
    DRecord(
      eventType,
      eventType,
      [],
      RecordFields.ofList
        [ "button", button
          "row", Dval.dint64 (int64 ev.row)
          "column", Dval.dint64 (int64 ev.column) ]
    )
  // Mouse events carry modifiers but no key.
  let noKey = ConsoleKeyInfo('\u0000', enum<ConsoleKey> 0, ev.shift, ev.alt, ev.ctrl)
  readToDval noKey None notches (Dval.optionSome (KTCustomType(eventType, [])) event)


/// Block for one key; Ctrl+C is input while we read.
let private readOneKey () : Dval =
  Console.TreatControlCAsInput <- true
  let input = readKeyOrPaste ()
  Console.TreatControlCAsInput <- false
  match input with
  | KeyInput(readKey, pasteText, repeat) -> keyReadToDval readKey pasteText repeat
  | MouseInput(ev, notches) -> mouseReadToDval ev notches


/// The reader thread's source: installed on the first subscription that wants a key, so a
/// process that never waits on one never starts the thread. Only for a terminal; redirected
/// stdin keeps answering Escape synchronously (see `readKeyOrPaste`).
let private installKeySource () : unit =
  if not Console.IsInputRedirected && HE.sources.readKey.IsNone then
    HE.sources.readKey <- Some readOneKey


/// Read exactly `byteLength` BYTES of input from `reader`, as text.
///
/// The LSP frames each message with a `Content-Length` in bytes, and the header
/// before it is read a line at a time through the same buffered `Console.In`. So
/// the body has to come through that reader too (a raw-stream read would miss
/// whatever it already buffered), and its chars are counted back into the bytes
/// `encoding` decoded them from. Counting chars against a byte count would read
/// one char past the end per multi-byte char, into the next message's header.
///
/// Never asks for more chars than could fit in the bytes left, so it cannot
/// over-read. An `Error` when input ends early, or when the length ends inside a
/// character, which means the sender's count was wrong: the text would be mangled
/// and the stream is already out of step.
let readExactlyBytes
  (reader : IO.TextReader)
  (encoding : Text.Encoding)
  (byteLength : int)
  : Result<string, string> =
  let maxBytesPerChar = encoding.GetMaxByteCount 1
  let sb = Text.StringBuilder()
  let buffer = Array.zeroCreate<char> (max 2 (byteLength / maxBytesPerChar + 1))
  let mutable consumed = 0
  let mutable error = None
  while consumed < byteLength && Option.isNone error do
    let want = max 1 ((byteLength - consumed) / maxBytesPerChar)
    let mutable n = reader.Read(buffer, 0, want)
    // A surrogate pair is one character and encodes as a unit; never count half.
    if n > 0 && Char.IsHighSurrogate buffer[n - 1] then
      if reader.Read(buffer, n, 1) = 1 then n <- n + 1
    if n = 0 then
      error <- Some $"input ended after {consumed} of {byteLength} bytes"
    else
      consumed <- consumed + encoding.GetByteCount(buffer, 0, n)
      sb.Append(buffer, 0, n) |> ignore<Text.StringBuilder>
      if consumed > byteLength then
        error <-
          Some
            $"a length of {byteLength} bytes ends inside a character (read {consumed})"
  match error with
  | Some e -> Error e
  | None -> Ok(sb.ToString())


/// The reader every stdin read goes through. Redirected stdin is decoded strictly, so bytes that
/// are not UTF-8 are an error rather than U+FFFD. A terminal keeps `Console.In`, which echoes and
/// edits the line.
let private input : Lazy<IO.TextReader * Text.Encoding> =
  lazy
    (if Console.IsInputRedirected then
       let utf8 = Text.UTF8Encoding(false, true)
       let reader = new IO.StreamReader(Console.OpenStandardInput(), utf8, false)
       IO.TextReader.Synchronized reader, utf8
     else
       Console.In, Console.InputEncoding)

/// One read of stdin, as the stdin reader thread does it: a line, or a byte count read through
/// the same buffered reader (`readExactlyBytes`). The only place either is read once a scheduler
/// is running, so a header line and the body after it come off one reader in order.
let private readStdinFor (request : HE.StdinRequest) : HE.StdinResult =
  let reader, encoding = input.Force()
  try
    match request with
    | HE.StdinRequest.Line ->
      match reader.ReadLine() with
      | null -> Ok None
      | line -> Ok(Some line)
    | HE.StdinRequest.Bytes 0 -> Ok(Some "")
    | HE.StdinRequest.Bytes n ->
      readExactlyBytes reader encoding n |> Result.map Some
  with :? Text.DecoderFallbackException ->
    Error "stdin is not valid UTF-8"

/// Installed on the first wait for stdin, like the key source. Unlike keys it is installed for
/// redirected stdin too: a pipe is exactly what a language server reads.
let private installStdinSource () : unit =
  if HE.sources.readStdin.IsNone then HE.sources.readStdin <- Some readStdinFor

/// Park the calling process on one read of stdin, when there is a scheduler to park under.
/// `None` outside one: the caller reads synchronously.
let private parkOnStdin (spec : HE.EventSpec) : Option<Task<HE.StdinResult>> =
  match Scheduler.Scheduler.Current, Scheduler.Scheduler.CurrentProcess with
  | Some s, Some p ->
    installStdinSource ()
    let wake = s.Subscribe(p, [ spec ])
    Some(
      task {
        match! wake with
        | HE.HostEvent.Stdin(_, result) -> return result
        | other ->
          return
            Exception.raiseInternal
              "a stdin read woke on something that is not stdin"
              [ "event", other ]
      }
    )
  | _ -> None


/// One line of stdin, parked on under a scheduler and read synchronously outside one.
/// A wait for a line ends a `dark profile` slice (`LibExecution.Profiler`).
let private readLine () : Task<HE.StdinResult> =
  let read () =
    match parkOnStdin HE.EventSpec.StdinLine with
    | Some wait -> wait
    | None -> Task.FromResult(readStdinFor HE.StdinRequest.Line)
  if not (LibExecution.Profiler.isOn ()) then
    read ()
  else
    LibExecution.Profiler.waitingForInput ()
    task {
      let! line = read ()
      LibExecution.Profiler.gotInput "line"
      return line
    }


/// `Stdlib.Host.EventSpec`, as F#.
let private eventSpecOfDval (d : Dval) : HE.EventSpec =
  match d with
  | DEnum(_, _, _, "Key", []) -> HE.EventSpec.Key
  | DEnum(_, _, _, "StoreChanged", []) -> HE.EventSpec.StoreChanged
  | DEnum(_, _, _, "Timer", [ DInt64 ms ]) -> HE.EventSpec.Timer ms
  | DEnum(_, _, _, "ExecDone", [ DUuid id ]) -> HE.EventSpec.ExecDone id
  | DEnum(_, _, _, "StdinLine", []) -> HE.EventSpec.StdinLine
  | DEnum(_, _, _, "StdinBytes", [ DInt64 n ]) when
    n >= 0L && n <= int64 Int32.MaxValue
    ->
    HE.EventSpec.StdinBytes(int n)
  | _ ->
    RuntimeError.UncaughtException("hostAwait: not an EventSpec", [ "spec", d ])
    |> raiseRTE


/// `Stdlib.Host.RawEvent`, from what the queue delivered. `Stdlib.Host.await` turns it into an
/// `Event`, describing a store change on the way.
let private eventToDval (ev : HE.HostEvent) : Dval =
  let typeName = FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Host.rawEvent ())
  let case name fields = DEnum(typeName, typeName, [], name, fields)
  match ev with
  | HE.HostEvent.Key k -> case "Key" [ k ]
  | HE.HostEvent.StoreChanged -> case "StoreChanged" []
  | HE.HostEvent.Timer _ -> case "Timer" []
  | HE.HostEvent.ExecDone id -> case "ExecDone" [ DUuid id ]
  | HE.HostEvent.Stdin(_, Ok(Some text)) ->
    case "Stdin" [ DString(String.normalizeOutside text) ]
  | HE.HostEvent.Stdin(_, Ok None) -> case "StdinClosed" []
  // Out of step: what comes next cannot be trusted, and a guess would be read as a message.
  | HE.HostEvent.Stdin(_, Error e) ->
    RuntimeError.UncaughtException($"reading stdin: {e}", []) |> raiseRTE
  | HE.HostEvent.Completed _
  | HE.HostEvent.Wake ->
    Exception.raiseInternal
      "an internal event reached a Dark subscriber"
      [ "event", ev ]


/// Wait for the first of `specs` without a scheduler: the thread is held, polling, exactly
/// as `readKey` held it. `ExecDone` can never fire here (no scheduler, no processes) and is
/// ignored; a list of only `ExecDone` specs is an internal error rather than a hang.
let private awaitBlockingPolling
  (storeVersion : Option<unit -> int64>)
  (specs : HE.EventSpec list)
  : HE.HostEvent =
  let wantsKey = List.contains HE.EventSpec.Key specs
  let wantsStore = List.contains HE.EventSpec.StoreChanged specs
  let timer =
    specs
    |> List.tryPick (fun spec ->
      match spec with
      | HE.EventSpec.Timer ms -> Some ms
      | _ -> None)
  if not wantsKey && not wantsStore && timer.IsNone then
    Exception.raiseInternal
      "hostAwait outside the scheduler with nothing that can fire"
      []
  let started = Diagnostics.Stopwatch.StartNew()
  let versionAt = storeVersion |> Option.map (fun v -> v ())
  let mutable result = None
  while result.IsNone do
    if wantsKey && (Console.IsInputRedirected || inputWaiting ()) then
      result <- Some(HE.HostEvent.Key(readOneKey ()))
    else
      match timer with
      | Some ms when started.ElapsedMilliseconds >= ms ->
        result <- Some(HE.HostEvent.Timer 0L)
      | _ ->
        match wantsStore, versionAt, storeVersion with
        | true, Some before, Some version when version () <> before ->
          result <- Some HE.HostEvent.StoreChanged
        | _ -> if wantsKey then waitForInput 15 else Threading.Thread.Sleep 15
  Option.get result


/// `awaitBlockingPolling`, except that stdin on its own is a plain blocking read. Mixed with
/// anything else it would need the reader thread, which only a scheduler drains, and nothing
/// outside one asks for that.
let private awaitBlocking
  (storeVersion : Option<unit -> int64>)
  (specs : HE.EventSpec list)
  : HE.HostEvent =
  let isStdin (spec : HE.EventSpec) =
    match spec with
    | HE.EventSpec.StdinLine
    | HE.EventSpec.StdinBytes _ -> true
    | _ -> false
  match specs with
  | [ HE.EventSpec.StdinLine ] ->
    HE.HostEvent.Stdin(HE.StdinRequest.Line, readStdinFor HE.StdinRequest.Line)
  | [ HE.EventSpec.StdinBytes n ] ->
    HE.HostEvent.Stdin(
      HE.StdinRequest.Bytes n,
      readStdinFor (HE.StdinRequest.Bytes n)
    )
  | _ when List.exists isStdin specs ->
    Exception.raiseInternal
      "hostAwait outside the scheduler can wait for stdin only on its own"
      [ "specs", specs ]
  | _ -> awaitBlockingPolling storeVersion specs


/// What a read of input answered, to name `dark profile`'s next slice: a key's name, or the
/// kind of event.
let private inputName (dv : Dval) : string =
  let keyName (fields : RecordFields) =
    match RecordFields.tryFind "key" fields with
    | Some(DEnum(_, _, _, name, _)) -> name
    | _ -> "key"
  match dv with
  | DRecord(_, _, _, fields) -> keyName fields
  | DEnum(_, _, _, "Key", [ DRecord(_, _, _, fields) ]) -> keyName fields
  | DEnum(_, _, _, name, _) -> name
  | _ -> "input"

/// A read of input, for `dark profile` (`LibExecution.Profiler`): the slice so far ends as the
/// wait begins, and the next is named after what arrived.
let private profiledRead (read : unit -> Dval) : Dval =
  if not (LibExecution.Profiler.isOn ()) then
    read ()
  else
    LibExecution.Profiler.waitingForInput ()
    read ()
    |> Pending.andThen (fun dv ->
      LibExecution.Profiler.gotInput (inputName dv)
      dv)


let fns () : List<BuiltInFn> =
  [ { name = fn "stdinReadKey" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType =
        let typeName =
          FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Cli.Stdin.keyRead ())
        TCustomType(NR.ok typeName, [])
      description =
        "Reads one key press: the key, its modifiers, the text of a paste or the repeat count "
        + "of a burst. Under the scheduler the process parks until a key arrives."
      fn =
        (function
        | _, _, _, [| DUnit |] ->
          // Under the scheduler the process parks on the event queue and other processes keep
          // running while it waits; the reader thread posts the key. Redirected stdin never
          // parks: `readKeyOrPaste` answers Escape at once.
          installKeySource ()
          profiledRead (fun () ->
            match
              Scheduler.Scheduler.Current,
              Scheduler.Scheduler.CurrentProcess,
              HE.sources.readKey
            with
            | Some s, Some p, Some _ ->
              s.Subscribe(p, [ HE.EventSpec.Key ])
              |> Pending.map (fun ev ->
                match ev with
                | HE.HostEvent.Key k -> k
                | other ->
                  Exception.raiseInternal
                    "readKey woke on something that is not a key"
                    [ "event", other ])
            | _ -> (readOneKey ()))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Stdin ]
      deprecated = NotDeprecated }


    { name = fn "stdinReadLine" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType = TypeReference.option TString
      description =
        "Reads a single line from the standard input, or None at its end. Under the scheduler "
        + "the process parks until the line arrives."
      fn =
        (function
        | _, _, _, [| DUnit |] ->
          readLine ()
          |> Pending.map (fun result ->
            match result with
            | Ok line ->
              LibExecution.Dval.option
                KTString
                (Option.map (String.normalizeOutside >> DString) line)
            | Error e ->
              RuntimeError.UncaughtException($"stdinReadLine: {e}", []) |> raiseRTE)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Stdin; Effect.Raise ]
      deprecated = NotDeprecated }


    { name = fn "stdinCheckedReadLine" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType = TypeReference.result (TypeReference.option TString) TUnit
      description =
        "Reads a single line from the standard input, or None at its end. Error when the line is "
        + "not valid UTF-8."
      fn =
        (function
        | _, _, _, [| DUnit |] ->
          let okType =
            KTCustomType(
              LibExecution.Dval.optionType (),
              [ LibExecution.ValueType.string ]
            )
          readLine ()
          |> Pending.map (fun result ->
            match result with
            | Ok line ->
              LibExecution.Dval.option
                KTString
                (Option.map (String.normalizeOutside >> DString) line)
              |> Dval.resultOk okType KTUnit
            | Error _ -> Dval.resultError okType KTUnit DUnit)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Stdin ]
      deprecated = NotDeprecated }


    { name = fn "stdinReadAll" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType = TypeReference.result TString TBytes
      description =
        "Reads all available input from standard input until EOF. Blocks if "
        + "stdin is an interactive TTY with no EOF signal. Error holds the first bytes that "
        + "are not UTF-8."
      fn =
        (function
        | _, _, _, [| DUnit |] ->
          profiledRead (fun () ->
            let reader, _ = input.Force()
            try
              (Dval.resultOk
                KTString
                KTBytes
                (DString(String.normalizeOutside (reader.ReadToEnd()))))
            with :? Text.DecoderFallbackException as e ->
              let bad =
                Bytes.newEphemeral (
                  Option.ofObj e.BytesUnknown |> Option.defaultValue [||]
                )
              (Dval.resultError KTString KTBytes bad))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Stdin ]
      deprecated = NotDeprecated }


    { name = fn "hostAwait" 0
      typeParams = []
      parameters =
        [ Param.make
            "specs"
            (TList(
              TCustomType(
                NR.ok (
                  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Host.eventSpec ())
                ),
                []
              )
            ))
            "" ]
      returnType =
        TCustomType(
          NR.ok (FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Host.rawEvent ())),
          []
        )
      description =
        "Parks the calling process until the first of the given events happens, and returns "
        + "it. The contract every host loop is written against (docs/processes.md)."
      fn =
        (function
        | state, _, _, [| DList(_, Items(specs)) |] ->
          let specs = specs |> List.map eventSpecOfDval
          let isStdin (spec : HE.EventSpec) =
            match spec with
            | HE.EventSpec.StdinLine
            | HE.EventSpec.StdinBytes _ -> true
            | _ -> false
          let isInput (spec : HE.EventSpec) = spec = HE.EventSpec.Key || isStdin spec
          if List.contains HE.EventSpec.Key specs then installKeySource ()
          if List.exists isStdin specs then installStdinSource ()
          let wait () =
            match
              Scheduler.Scheduler.Current, Scheduler.Scheduler.CurrentProcess
            with
            | Some s, Some p -> s.Subscribe(p, specs) |> Pending.map eventToDval
            | _ -> (eventToDval (awaitBlocking state.host.storeVersion specs))
          if List.exists isInput specs then profiledRead wait else wait ()
        | _ -> incorrectArgs ())
      // Static, so the union of what any spec could need: a key is stdin, a store change is a
      // package read. A `[Timer 10]` alone still declares both; narrowing per call would need
      // the effect check to run inside the body, which nothing else does today.
      previewable = Impure
      callEffects = set [ Effect.Stdin; Effect.PackageRead; Effect.Raise ]
      deprecated = NotDeprecated } ]


let builtins () : Builtins = Builtin.make [] (fns ())
