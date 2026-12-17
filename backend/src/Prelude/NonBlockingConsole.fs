module NonBlockingConsole

type Stream =
  | Out
  | Err

/// SGR escape sequences (`ESC [ ... m`): colour and text style.
module Ansi =
  // Lazy: built the first time something needs stripping, not on every start.
  let private sgr =
    lazy
      System.Text.RegularExpressions.Regex(
        "\u001b\\[([0-9;]*)m",
        System.Text.RegularExpressions.RegexOptions.Compiled
      )

  let withoutSgr (text : string) : string =
    if text.IndexOf '\u001b' < 0 then text else sgr.Value.Replace(text, "")

  /// Foreground, background, and their bright variants; the rest is style or a reset.
  let private isColour (n : int) : bool =
    (n >= 30 && n <= 49) || (n >= 90 && n <= 107)

  /// For `NO_COLOR`, which asks for no colour, not no style: bold and the like stay.
  /// A reset that would only end a colour dropped earlier in the same text goes too.
  let withoutColour (text : string) : string =
    if text.IndexOf '\u001b' < 0 then
      text
    else
      let rec keep (ps : string list) : string list =
        match ps with
        | ("38" | "48") :: "5" :: _ :: rest -> keep rest
        | ("38" | "48") :: "2" :: _ :: _ :: _ :: rest -> keep rest
        | p :: rest ->
          match System.Int32.TryParse p with
          | true, n when isColour n -> keep rest
          | _ -> p :: keep rest
        | [] -> []
      // Since the last reset (or the start): was a style kept, and was a colour dropped? A reset
      // with no style to end and only a dropped colour behind it has nothing left to undo.
      let (pieces, last, _) =
        sgr.Value.Matches text
        |> Seq.fold
          (fun
               (pieces, at, (styled, dropped))
               (m : System.Text.RegularExpressions.Match) ->
            let before = text.Substring(at, m.Index - at)
            let ps =
              if m.Groups[1].Value = "" then
                [ "0" ]
              else
                List.ofArray (m.Groups[1].Value.Split ';')
            let kept = keep ps
            let code, state =
              match kept with
              | [] -> "", (styled, true)
              | _ when List.forall (fun p -> p = "0") kept ->
                (if dropped && not styled then "" else "\u001b[0m"), (false, false)
              | _ -> "\u001b[" + String.concat ";" kept + "m", (true, dropped)
            (code :: before :: pieces, m.Index + m.Length, state))
          ([], 0, (false, false))
      String.concat "" (List.rev (text.Substring last :: pieces))

  /// A pipe, a file or `TERM=dumb` gets no escape sequences; `CLICOLOR_FORCE` keeps them anyway.
  let decide (redirected : bool) : string -> string =
    let env (name : string) =
      match System.Environment.GetEnvironmentVariable name with
      | null -> ""
      | v -> v
    let force = env "CLICOLOR_FORCE"
    if force <> "" && force <> "0" then id
    elif redirected || env "TERM" = "dumb" then withoutSgr
    elif env "NO_COLOR" <> "" then withoutColour
    else id

/// Where a stream's text goes. A pipe or a terminal gets a stream of its own on the fd:
/// `Console.Out` ignores a broken pipe, so a run piped into `head` went on long after `head` had
/// exited, and the first write through `Console` to a terminal switches it to keypad mode
/// (`ESC[?1h ESC=`), which only the interactive loop wants. Not a file: a stream on a file would
/// write at its own offset, over what anything else sharing the fd wrote.
///
/// Also returns that stream of its own, when it made one, for writing bytes. The writer flushes
/// on every write, so text and bytes written in turn stay in order.
let private writerFor
  (fd : int)
  (console : unit -> System.IO.TextWriter)
  : System.IO.TextWriter * Option<System.IO.Stream> =
  if System.OperatingSystem.IsWindows() then
    console (), None
  else
    let stream =
      new System.IO.FileStream(
        new Microsoft.Win32.SafeHandles.SafeFileHandle(nativeint fd, false),
        System.IO.FileAccess.Write,
        1
      )
    if stream.CanSeek then
      stream.Dispose()
      console (), None
    else
      new System.IO.StreamWriter(
        stream,
        System.Text.UTF8Encoding false,
        AutoFlush = true
      ),
      Some stream

/// `write` failing with EPIPE: whoever read stdout has gone.
let private isBrokenPipe (e : exn) : bool =
  match e with
  | :? System.IO.IOException as e -> e.HResult = 32
  | _ -> false

/// One thing waiting to be written.
type private Queued =
  | Text of Stream * string
  /// UTF-8 bytes. Exactly as they are when `asWritten`; otherwise escape sequences go the way
  /// the stream's text would.
  | Bytes of Stream * byte[] * asWritten : bool

type private BlockingCollection =
  System.Collections.Concurrent.BlockingCollection<Queued>

/// What processes wrote to a capture after it closed: they outlived the command that opened it.
/// Kept, with the process that wrote it, for the run the command ran in (the workspace shows it in
/// its scrollback).
type Late() =
  let texts =
    System.Collections.Concurrent.ConcurrentQueue<Option<System.Guid> * string>()

  member _.Add(from : Option<System.Guid>, text : string) : unit =
    texts.Enqueue((from, text))

  member _.Take() : List<Option<System.Guid> * string> =
    let rec take acc =
      match texts.TryDequeue() with
      | true, item -> take (item :: acc)
      | false, _ -> List.rev acc
    take []

/// Text a run printed, kept for whoever started the run (a workspace pane, a test). Both streams
/// together, in order, and each on its own. With <param shown>, also printed where it would have gone.
type Capture(late : Late, shown : bool) =
  let gate = obj ()
  let all = System.Text.StringBuilder()
  let out = System.Text.StringBuilder()
  let err = System.Text.StringBuilder()
  let mutable isOpen = true

  member _.Late = late

  member _.Shown = shown

  /// False once closed, when the text went to `Late` instead.
  member _.Append
    (
      from : Option<System.Guid>,
      stream : Stream,
      value : string
    ) : bool =
    lock gate (fun () ->
      if isOpen then
        all.Append value |> ignore
        (match stream with
         | Out -> out
         | Err -> err)
          .Append
          value
        |> ignore
      else
        late.Add(from, value)
      isOpen)

  /// `(both, stdout, stderr)`. Later writes go to `Late`.
  member _.Close() : string * string * string =
    lock gate (fun () ->
      isOpen <- false
      (all.ToString(), out.ToString(), err.ToString()))

/// Where a run's output goes. Carried by the run itself, so whatever thread steps it writes to the
/// same place.
[<NoEquality; NoComparison>]
type Output =
  | Console of Late
  /// The capture, and where its text goes when it is shown too.
  | Captured of Capture * Output

  /// Where late text from captures opened under this output goes.
  member this.Late =
    match this with
    | Console late -> late
    | Captured(c, _) -> c.Late

// It seems like printing on the Console can cause a deadlock. I observed that all
// the tasks in the threadpool were blocking on Console.WriteLine, and that the
// logging thread in the background was blocked on one of those threads. This is
// like a known issue with a known solution:
// https://stackoverflow.com/a/3670628/104021.

// Note that there are sometimes other loggers, such as in IHosts, which may also
// need to move off the console logger.

// This adds a collection which receives all output from WriteLine. Then, a
// background thread writes the output to Console.
//
// Both streams go through the one queue. A stderr write that went straight to the console
// would overtake stdout lines still waiting in the queue, so an error could print above the
// output that led to it; it would also escape the browser sink below.
[<NoEquality; NoComparison>]
type private State =
  { isWasm : bool

    // Where output goes in the browser, when the host has said. `System.Console.Out` there is a
    // SyncTextWriter, and a write through it from inside a resumed task continuation left the
    // interpreter's next await unable to suspend (a blocking wait, fatal on the one browser
    // thread). The browser host hands in a plain buffer instead and drains it from JS.
    mutable browserSink : (string -> unit) option

    queue : BlockingCollection

    // One count per queued item, so the printer sleeps until there is something to print.
    queued : System.Threading.SemaphoreSlim

    out : Lazy<System.IO.TextWriter>
    // Where bytes for stdout go: the same place as `out`'s text.
    outBytes : Lazy<System.IO.Stream>
    err : Lazy<System.IO.TextWriter>
    errBytes : Lazy<System.IO.Stream>

    // Decided per stream, here, because the colouring helpers can't know where a string will land.
    forOut : Lazy<string -> string>
    forErr : Lazy<string -> string>

    // Use a lock so that wait() doesn't return until the thread has actually printed
    // (it would finish once it was removed from the queue). The printer pulses it when the
    // queue empties, which is what wait() sleeps on.
    printLock : obj }

/// The printer thread. It is handed the state rather than reading it back from a static, so it
/// cannot see the state half set up.
let private printLoop (s : State) () : unit =
  while true do
    // Wait OUTSIDE the lock for something to print. Taking and writing an item stays inside it,
    // so `wait()` cannot return between a value leaving the queue and reaching the console.
    s.queued.Wait()
    lock s.printLock (fun () ->
      try
        let mutable v = Text(Out, "")
        if s.queue.TryTake(&v) then
          match v with
          | Text(Out, text) -> s.out.Force().Write(s.forOut.Force () text)
          | Text(Err, text) -> s.err.Force().Write(s.forErr.Force () text)
          | Bytes(stream, bytes, asWritten) ->
            let target, decide =
              match stream with
              | Out -> s.outBytes.Force(), s.forOut
              | Err -> s.errBytes.Force(), s.forErr
            let bytes =
              if asWritten || System.Array.IndexOf(bytes, 0x1buy) < 0 then
                bytes
              else
                let text = System.Text.Encoding.UTF8.GetString bytes
                let decided = decide.Force () text
                if obj.ReferenceEquals(decided, text) then
                  bytes
                else
                  System.Text.Encoding.UTF8.GetBytes decided
            target.Write(bytes, 0, bytes.Length)
            target.Flush()
      with
      | e when isBrokenPipe e ->
        // Nobody reads the answer any more, so stop, quietly, as `yes | head` does. 141 is
        // what a shell reports for a process SIGPIPE ended.
        exit 141
      | e ->
        System.Console.Error.WriteLine(
          $"internal error: exception in blocking queue thread: {e.Message}"
        )
      if s.queue.Count = 0 then System.Threading.Monitor.PulseAll s.printLock)

/// The state is built by whichever thread first prints or waits, not by F# static
/// initialisation. F# runs a class's `static let`s from the whole file's initialiser, which the
/// CLR does not tie to the class's own: a thread that entered the file another way (say through
/// `Ansi` above) could leave the class marked ready while its statics were still being set, and a
/// second thread printing at that moment failed with "static data being accessed recursively".
/// A field with no initialiser has nothing to race: it is null until one complete `State` is
/// stored, and the thread that stores it is the one that starts the printer.
type private Instance =
  [<DefaultValue>]
  static val mutable private state : State

  static member Get() : State =
    let current = Instance.state
    if not (isNull (box current)) then
      current
    else
      // The lock is the type itself because a lock object of our own would be a static needing
      // initialisation, which is the thing this avoids. Nobody else can see this private type.
      lock typeof<Instance> (fun () ->
        if isNull (box Instance.state) then
          let out = lazy (writerFor 1 (fun () -> System.Console.Out))
          let err = lazy (writerFor 2 (fun () -> System.Console.Error))
          let fresh =
            { isWasm = System.OperatingSystem.IsBrowser()
              browserSink = None
              queue = new BlockingCollection()
              queued = new System.Threading.SemaphoreSlim(0)
              out = lazy (fst (out.Force()))
              outBytes =
                lazy
                  (match snd (out.Force()) with
                   | Some stream -> stream
                   | None -> System.Console.OpenStandardOutput())
              err = lazy (fst (err.Force()))
              errBytes =
                lazy
                  (match snd (err.Force()) with
                   | Some stream -> stream
                   | None -> System.Console.OpenStandardError())
              forOut = lazy (Ansi.decide System.Console.IsOutputRedirected)
              forErr = lazy (Ansi.decide System.Console.IsErrorRedirected)
              printLock = obj () }
          Instance.state <- fresh
          // Background threads aren't supported in Blazor
          if not fresh.isWasm then
            let thread = System.Threading.Thread(printLoop fresh)
            thread.IsBackground <- true
            thread.Name <- "Prelude.NonBlockingConsole printer"
            thread.Start()
        Instance.state)

type private Private =

  static member wait() : unit =
    let s = Instance.Get()
    lock s.printLock (fun () ->
      while s.queue.Count > 0 do
        System.Threading.Monitor.Wait s.printLock |> ignore<bool>)

  static member Enqueue(s : State, item : Queued) : unit =
    s.queue.Add item
    s.queued.Release() |> ignore<int>

  static member SetBrowserSink(sink : string -> unit) : unit =
    (Instance.Get()).browserSink <- Some sink

  static member ToConsole(stream : Stream, value : string) : unit =
    let s = Instance.Get()
    if s.isWasm then
      // The browser's terminal is the person's screen for both streams. Its `Console.Error` is
      // the devtools console, where a refusal would never be seen.
      match s.browserSink, stream with
      | Some sink, _ -> sink value
      | None, Out -> System.Console.Out.Write value
      | None, Err -> System.Console.Error.Write value
    else
      Private.Enqueue(s, Text(stream, value))

  static member Write
    (
      from : Option<System.Guid>,
      output : Output,
      stream : Stream,
      value : string
    ) : unit =
    match output with
    | Captured(c, outer) ->
      if c.Append(from, stream, value) && c.Shown then
        Private.Write(from, outer, stream, value)
    | Console _ -> Private.ToConsole(stream, value)

  /// UTF-8 bytes for either stream. A capture and the browser hold text, so there they are read
  /// as UTF-8.
  static member WriteBytes
    (
      from : Option<System.Guid>,
      output : Output,
      stream : Stream,
      value : byte[],
      asWritten : bool
    ) : unit =
    let s = Instance.Get()
    match output with
    | Console _ when not s.isWasm ->
      Private.Enqueue(s, Bytes(stream, value, asWritten))
    | _ ->
      Private.Write(from, output, stream, System.Text.Encoding.UTF8.GetString value)


let wait () : unit = Private.wait ()

/// To <param output>, in order with everything already queued for stdout; see the queue's
/// comment. <param from> is the process writing, if any, for text that arrives late.
let write
  (from : Option<System.Guid>)
  (output : Output)
  (stream : Stream)
  (value : string)
  : unit =
  Private.Write(from, output, stream, value)

/// UTF-8 bytes to <param stream> of <param output>, in order with everything already queued.
/// Exactly as they are when <param asWritten>; otherwise escape sequences are dropped as they are
/// from text.
let writeBytes
  (from : Option<System.Guid>)
  (output : Output)
  (stream : Stream)
  (value : byte[])
  (asWritten : bool)
  : unit =
  Private.WriteBytes(from, output, stream, value, asWritten)

// The console, for what belongs to no run: the host's own diagnostics.

let writeInline (value : string) : unit = Private.ToConsole(Out, value)

let writeLine (value : string) : unit = Private.ToConsole(Out, value + "\n")

let writeErrInline (value : string) : unit = Private.ToConsole(Err, value)

let writeErrLine (value : string) : unit = Private.ToConsole(Err, value + "\n")

/// Output kept in <param capture> and shown nowhere.
let kept (capture : Capture) : Output = Captured(capture, Console capture.Late)

/// Browser host only: route every write to <param sink> instead of `System.Console`.
let setBrowserSink (sink : string -> unit) : unit = Private.SetBrowserSink sink
