/// The Dark CLI, hosted in a browser tab: the seam to the page (`Browser`), the builtins a
/// tab has to answer differently (`BrowserBuiltins`), and boot + run (`Cli`).
namespace Darklang.Wasm

/// The seam between the CLI running in the tab and the page around it.
///
/// Output: everything the CLI prints lands in a buffer the page drains (`DrainOutput`)
/// into xterm.js. Input: JS pushes keys in through `PushKey`/`PushPaste`; the browser
/// `stdinReadKey` awaits the next one. Size: JS tells us the terminal's columns and rows
/// whenever they change.
///
/// Everything here is single-threaded by construction (the runtime has one thread
/// in its worker), so the queue and the waiter need no locking.
module Browser =
  open System
  open System.Collections.Generic
  open System.Threading.Tasks

  let mutable private logTo : Action<string> option = None

  /// Called once from `Startup.Start` with the page's `console.log`.
  let setLog (log : Action<string>) : unit = logTo <- Some log

  /// Output is buffered here and drained by the page (`DrainOutput`) on a short timer,
  /// never pushed through a synchronous JS call. A synchronous .NET -> JS call made from
  /// inside a resumed task continuation left the next await unable to suspend (it fell
  /// into a blocking wait, which a browser thread cannot do), and the interpreter prints
  /// from exactly there. Draining from JS also batches a whole TUI frame into one write.
  let private pending = Text.StringBuilder()

  /// While set, output goes here instead of the terminal: the command panel runs a one-shot
  /// command beside the workbench and shows its output in its own pane.
  let mutable private capture : Text.StringBuilder option = None

  /// Queue text for the page's terminal (or the capture, while one is open).
  let writeToTerminal (text : string) : unit =
    match capture with
    | Some c -> c.Append text |> ignore<Text.StringBuilder>
    | None -> pending.Append text |> ignore<Text.StringBuilder>

  /// Run <param f> with output captured; returns (result, everything it printed).
  let captured
    (f : unit -> Threading.Tasks.Task<'a>)
    : Threading.Tasks.Task<'a * string> =
    task {
      let c = Text.StringBuilder()
      capture <- Some c
      try
        let! r = f ()
        return (r, c.ToString())
      finally
        capture <- None
    }

  /// JS -> .NET: everything written since the last drain.
  let DrainOutput () : string =
    if pending.Length = 0 then
      ""
    else
      let s = pending.ToString()
      pending.Clear() |> ignore<Text.StringBuilder>
      s

  /// Boot diagnostics to the browser console; reaches DevTools even while the main thread
  /// is busy. Only for use outside the interpreter (boot, exception reports): see above.
  let log (text : string) : unit =
    match logTo with
    | Some l -> l.Invoke("[dark] " + text)
    | None -> ()

  /// A TextWriter that feeds the output buffer. Installed as Console.Out and
  /// Console.Error; `NonBlockingConsole` writes straight to Console in the browser, so
  /// every `print`/`printLine` and every frame the TUI paints lands here.
  type TerminalWriter() =
    inherit IO.TextWriter()
    override _.Encoding = Text.Encoding.UTF8
    override _.Write(c : char) = writeToTerminal (string c)
    override _.Write(s : string) = writeToTerminal s
    override _.Write(buffer : char[], index : int, count : int) =
      writeToTerminal (String(buffer, index, count))
    override _.WriteLine(s : string) = writeToTerminal (s + "\n")
    override _.WriteLine() = writeToTerminal "\n"

  /// What one keystroke or paste would have sent down a terminal's wire.
  type KeyEvent = byte[]

  let private queue = Queue<KeyEvent>()
  let mutable private waiter : TaskCompletionSource<KeyEvent> option = None

  let private deliver (ev : KeyEvent) : unit =
    match waiter with
    | Some w ->
      waiter <- None
      // Completed synchronously, so the interpreter resumes INSIDE this JS -> .NET call and
      // runs until it next waits for a key. Resuming it from the thread pool instead (a
      // TaskCompletionSource with RunContinuationsAsynchronously) worked for that one turn,
      // and then the next suspension fell into a blocking wait, which is fatal on the browser's
      // single thread. A suspension from an interop call context suspends cleanly.
      w.SetResult ev
    | None -> queue.Enqueue ev

  /// The next key event: immediately if one is queued, otherwise when JS pushes one.
  let nextKey () : Task<KeyEvent> =
    if queue.Count > 0 then
      Task.FromResult(queue.Dequeue())
    else
      let tcs = TaskCompletionSource<KeyEvent>()
      waiter <- Some tcs
      tcs.Task

  /// A key event already queued, or nothing: a tab cannot wait out a burst.
  let queuedKey () : KeyEvent = if queue.Count > 0 then queue.Dequeue() else [||]

  /// What the page's terminal does with keys, as a tty's line discipline would: raw hands each
  /// key over as typed; otherwise (the start) keys are edited into a line, handed over on Enter.
  let mutable private raw = false

  let setRaw (on : bool) : unit = raw <- on

  /// Read but not handed over yet: the rest of a key or line past what a read asked for.
  let mutable private unread : byte[] = [||]

  /// Up to <param count> of <param bytes>, keeping the rest for the next read.
  let private handOver (count : int) (bytes : byte[]) : byte[] =
    let all = Array.append unread bytes
    let n = min count all.Length
    unread <- all[n..]
    all[.. n - 1]

  /// One edited line, as a terminal hands it over: Backspace edits, escape sequences (arrows and
  /// the like) are skipped, Enter ends it as "\n", and Ctrl+D on an empty line is end of input.
  let private readLine () : Task<byte[]> =
    task {
      let sb = Text.StringBuilder()
      let mutable fin = None
      while fin.IsNone do
        let! ev = nextKey ()
        let text = Text.Encoding.UTF8.GetString ev
        let mutable i = 0
        while fin.IsNone && i < text.Length do
          match text[i] with
          | '\r'
          | '\n' -> fin <- Some(sb.ToString() + "\n")
          | '\u0004' when sb.Length = 0 -> fin <- Some ""
          | '\u007f' -> if sb.Length > 0 then sb.Length <- sb.Length - 1
          | '\u001b' ->
            // skip to the sequence's final letter
            i <- i + 1
            while i + 1 < text.Length
                  && not (Char.IsAsciiLetter text[i + 1] || text[i + 1] = '~') do
              i <- i + 1
            i <- i + 1
          | c when Char.IsControl c -> ()
          | c -> sb.Append c |> ignore<Text.StringBuilder>
          i <- i + 1
      return Text.Encoding.UTF8.GetBytes(Option.get fin)
    }

  /// An end of input (Ctrl+D on an empty line) a poll saw, for the read after it.
  let mutable private atEnd = false

  /// Whether the page's keys have something to read: an unbounded wait takes a key (raw) or a
  /// line (otherwise) and keeps it for the read, and a bounded one looks only at what is already
  /// queued. A raw wait that a resize wakes is EINTR (4), as on a terminal.
  let poll (waitMs : int64) : Task<Result<bool, int64>> =
    if atEnd || unread.Length > 0 || (raw && queue.Count > 0) then
      Task.FromResult(Ok true)
    elif waitMs >= 0L then
      Task.FromResult(Ok false)
    elif raw then
      task {
        let! ev = nextKey ()
        if ev.Length = 0 then
          return Error 4L
        else
          unread <- Array.append unread ev
          return Ok true
      }
    else
      task {
        let! line = readLine ()
        if line.Length = 0 then atEnd <- true else unread <- Array.append unread line
        return Ok true
      }

  /// Up to <param count> of the page's keys, waiting for a key (raw) or a line (otherwise) when
  /// none are there; empty once input has ended.
  let read (count : int) : Task<byte[]> =
    if atEnd then
      atEnd <- false
      Task.FromResult [||]
    elif unread.Length > 0 then
      Task.FromResult(handOver count [||])
    elif raw && queue.Count > 0 then
      Task.FromResult(handOver count (queuedKey ()))
    elif raw then
      task {
        let! ev = nextKey ()
        return handOver count ev
      }
    else
      task {
        let! line = readLine ()
        return handOver count line
      }

  let mutable private columns = 80L
  let mutable private rows = 24L

  let terminalSize () : int64 * int64 = (columns, rows)

  /// Map a DOM `KeyboardEvent.key` (plus modifiers) to the bytes an xterm sends for it.
  let private toBytes
    (domKey : string)
    (ctrl : bool)
    (alt : bool)
    (shift : bool)
    : KeyEvent =
    let modifier =
      1 + (if shift then 1 else 0) + (if alt then 2 else 0) + (if ctrl then 4 else 0)
    let csi (final : string) =
      if modifier = 1 then $"\u001b[{final}" else $"\u001b[1;{modifier}{final}"
    let tilde (n : int) =
      if modifier = 1 then $"\u001b[{n}~" else $"\u001b[{n};{modifier}~"
    let text =
      match domKey with
      | "Enter" -> "\r"
      | "Backspace" -> "\u007f"
      | "Tab" -> if shift then "\u001b[Z" else "\t"
      | "Escape" -> "\u001b"
      | "ArrowUp" -> csi "A"
      | "ArrowDown" -> csi "B"
      | "ArrowRight" -> csi "C"
      | "ArrowLeft" -> csi "D"
      | "Home" -> csi "H"
      | "End" -> csi "F"
      | "PageUp" -> tilde 5
      | "PageDown" -> tilde 6
      | "Insert" -> tilde 2
      | "Delete" -> tilde 3
      | "F1" -> "\u001bOP"
      | "F2" -> "\u001bOQ"
      | "F3" -> "\u001bOR"
      | "F4" -> "\u001bOS"
      | "F5" -> tilde 15
      | "F6" -> tilde 17
      | "F7" -> tilde 18
      | "F8" -> tilde 19
      | "F9" -> tilde 20
      | "F10" -> tilde 21
      | "F11" -> tilde 23
      | "F12" -> tilde 24
      | k when k.Length = 1 || (k.Length = 2 && Char.IsSurrogatePair(k, 0)) ->
        let upper = Char.ToUpperInvariant k[0]
        // A terminal sends Ctrl+<letter> as the control character; `Ctrl+C` is '\u0003'.
        let typed =
          if ctrl && upper >= 'A' && upper <= 'Z' then string (char (int upper - 64))
          elif ctrl && k = " " then "\u0000"
          else k
        if alt then "\u001b" + typed else typed
      | _ ->
        // Shift/Ctrl/Alt on their own, media keys, IME: nothing a CLI acts on.
        ""
    Text.Encoding.UTF8.GetBytes text

  /// JS -> .NET: one keydown.
  let PushKey (domKey : string, ctrl : bool, alt : bool, shift : bool) : unit =
    match toBytes domKey ctrl alt shift with
    | [||] -> ()
    | bytes -> deliver bytes

  /// JS -> .NET: pasted text, as one read, the way a terminal delivers it.
  let PushPaste (text : string) : unit =
    if not (String.IsNullOrEmpty text) then
      deliver (Text.Encoding.UTF8.GetBytes text)

  /// JS -> .NET: the terminal was (re)sized. Also wakes the read loop with an empty read,
  /// which is how SIGWINCH gets a repaint on the real host.
  let SetTerminalSize (cols : int, rws : int) : unit =
    let changed = int64 cols <> columns || int64 rws <> rows
    columns <- int64 (max 1 cols)
    rows <- int64 (max 1 rws)
    // Only a read that is already waiting needs waking; a loop that is busy samples the
    // size on its next pass, and a queued wake-up would be read as a keystroke later.
    if changed && waiter.IsSome then deliver [||]


/// The builtins the browser has to answer differently from a process on a tty.
///
/// Layered LAST in the CLI's builtin set (`Builtin.combine` keeps the later definition
/// of a name), so everything not listed here is the real implementation from
/// `Builtins.Cli`. Kept deliberately short: the point of the exercise is running the
/// real CLI, not a browser edition of it.
module BrowserBuiltins =
  open System
  open System.Threading.Tasks

  open Prelude
  open LibExecution.RuntimeTypes
  open LibExecution.Builtin.Shortcuts
  open LibExecution.Effects

  module Builtin = LibExecution.Builtin
  module PackageRefs = LibExecution.PackageRefs
  module NR = LibExecution.RuntimeTypes.NameResolution
  module Pending = LibExecution.Pending
  module Dval = LibExecution.Dval
  let private nativeRead =
    lazy
      (Builtins.Cli.Libs.Posix.fns ()
       |> List.filter (fun f -> f.name = fn "syscallRead" 0)
       |> List.exactlyOne)

  let private fns : List<BuiltInFn> =
    [ { name = fn "syscallPoll" 0
        typeParams = []
        parameters =
          [ Param.make "descriptors" (TList(TTuple(TBigInt, TInt64, []))) ""
            Param.make "timeoutMs" TInt64 "" ]
        returnType = TypeReference.result TBytes TInt64
        description =
          "Whether the keys the page pushes in, as stdin (0), have something to read, as its "
          + "pollfd record. A "
          + "bounded wait looks only at what is already queued. Any other descriptor is EBADF: "
          + "a tab has no files to read."
        fn =
          (function
          | _, _, _, [| DList(_, Items descriptors); DInt64 timeoutMs |] ->
            match descriptors with
            | [ DTuple(DBigInt fd, DInt64 events, []) ] when
              fd = DarkBigInt.Finite 0L
              ->
              Browser.poll timeoutMs
              |> Pending.map (function
                | Ok ready ->
                  // one pollfd record: fd 0, its events, then POLLIN when ready
                  let record =
                    Array.concat
                      [ BitConverter.GetBytes 0
                        BitConverter.GetBytes(int16 events)
                        BitConverter.GetBytes(if ready then 1s else 0s) ]
                  Dval.resultOk
                    KTBytes
                    KTInt64
                    (LibExecution.Bytes.newEphemeral record)
                | Error errno -> Dval.resultError KTBytes KTInt64 (Dval.dint64 errno))
            | _ -> Dval.resultError KTBytes KTInt64 (Dval.dint64 9L)
          | _ -> incorrectArgs ())
        previewable = Impure
        callEffects = set [ Effect.Stdin ]
        deprecated = NotDeprecated }

      { name = fn "syscallRead" 0
        typeParams = []
        parameters = [ Param.make "fd" TBigInt ""; Param.make "count" TInt64 "" ]
        returnType = TypeReference.result TBytes TInt64
        description =
          "Reads the keys the page pushes in, as stdin (0). Any other descriptor is a file in the tab's filesystem, read as natively."
        fn =
          (fun input ->
            match input with
            | _, _, _, [| DBigInt fd; DInt64 count |] when
              fd = DarkBigInt.Finite 0L && count >= 0L
              ->
              Browser.read (int (min count (int64 Int32.MaxValue)))
              |> Pending.map (fun bytes ->
                Dval.resultOk
                  KTBytes
                  KTInt64
                  (LibExecution.Bytes.newEphemeral bytes))
            | _ -> nativeRead.Force().fn input)
        previewable = Impure
        callEffects = set [ Effect.Stdin ]
        deprecated = NotDeprecated }

      { name = fn "ioTerminalMode" 0
        typeParams = []
        parameters =
          [ Param.make "fd" TInt64 ""
            Param.make "raw" TBool ""
            Param.make "atExit" (TypeReference.option TBytes) "" ]
        returnType = TypeReference.result TUnit TInt64
        description =
          "Raw mode for the page's terminal: keys as typed, or edited into lines. A page has no exit, so <param atExit> is never written."
        fn =
          (function
          | _, _, _, [| DInt64 _; DBool raw; _ |] ->
            Browser.setRaw raw
            Dval.resultOk KTUnit KTInt64 DUnit
          | _ -> incorrectArgs ())
        previewable = Impure
        callEffects = set [ Effect.Stdin; Effect.Stdout ]
        deprecated = NotDeprecated }

      { name = fn "cliTerminalSize" 0
        typeParams = []
        parameters =
          [ Param.make "fd" TInt64 "0 for stdin, 1 for stdout, 2 for stderr" ]
        returnType =
          TTuple(
            TBool,
            TypeReference.option (TTuple(TInt64, TInt64, [])),
            [ TTuple(TInt64, TInt64, []) ]
          )
        description =
          "The page's terminal is always a terminal, of the xterm.js (columns, rows) the page last reported."
        fn =
          (function
          | _, _, _, [| DInt64 fd |] ->
            let (width, height) = Browser.terminalSize ()
            let size = DTuple(Dval.dint64 width, Dval.dint64 height, [])
            let terminal = fd >= 0L && fd <= 2L
            DTuple(
              DBool terminal,
              Dval.option
                (KTTuple(ValueType.Known KTInt64, ValueType.Known KTInt64, []))
                (if terminal then Some size else None),
              [ size ]
            )
          | _ -> incorrectArgs ())
        previewable = Impure
        callEffects = Set.empty
        deprecated = NotDeprecated }

      // The prompt and every TUI park here. Without a tab-side answer the native builtin falls
      // through to `awaitBlocking`, which polls `Console.KeyAvailable` and sleeps between polls:
      // a tab may not sleep its only thread, so the first key wait would kill it. This answers
      // the specs a tab CAN answer and refuses the rest by name.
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
          "Parks until the first of the given events happens, as a tab can."
        fn =
          (function
          | _, _, _, [| DList(_, Items specs) |] ->
            let rawEvent =
              FQTypeName.fqPackage (PackageRefs.Type.Stdlib.Host.rawEvent ())
            let case name fields = DEnum(rawEvent, rawEvent, [], name, fields)

            // the page's keys are stdin: a wait for stdin to be readable is a wait for a key
            let wantsKey =
              specs
              |> List.exists (fun d ->
                match d with
                | DEnum(_, _, _, "Key", [])
                | DEnum(_, _, _, "Readable", _) -> true
                | _ -> false)

            let timerMs =
              specs
              |> List.tryPick (fun d ->
                match d with
                | DEnum(_, _, _, "Timer", [ DInt64 ms ]) -> Some ms
                | _ -> None)

            // Key first when both are asked for, which is what the prompt asks for
            // (`Host.await [Key, StoreChanged]`). A tab's only writer is itself, so a store
            // change cannot arrive while this process is the one parked.
            if wantsKey then
              Browser.nextKey ()
              |> Pending.map (fun ev ->
                case "Key" [ LibExecution.Bytes.newEphemeral ev ])
            else
              match timerMs with
              | Some ms ->
                task {
                  do! Task.Delay(int ms)
                  return case "Timer" []
                }
                |> Pending.ofTask
              | None ->
                RuntimeError.UncaughtException(
                  "This waits on something a browser tab cannot produce. "
                  + "Install the CLI to run it (darklang.com has the one-line installer).",
                  [ "waiting on",
                    DString(specs |> List.map string |> String.concat ", ") ]
                )
                |> raiseRTE
          | _ -> incorrectArgs ())
        previewable = Impure
        callEffects = set [ Effect.Stdin; Effect.PackageRead; Effect.Raise ]
        deprecated = NotDeprecated } ]

  let builtins () : Builtins = Builtin.make [] fns



/// The Dark CLI, hosted in a browser tab.
///
/// This is `Cli/Cli.fs:main` with the process parts removed. The store is the real
/// one: a copy of the shipped `data.db` is fetched at boot and written into
/// emscripten's in-memory filesystem, where SQLite (statically linked) opens it like
/// any other file. Everything above that runs unchanged; only the tty and the
/// process are stood in for (`Browser`, `BrowserBuiltins`).
///
/// Boot order matters and mirrors the CLI's: the rundir env var before anything
/// touches `LibConfig`, the policy directory before anything checks a permission,
/// the store file in place before `LibDB.Sqlite` opens a connection.
module Cli =
  open System
  open System.Threading.Tasks

  open Prelude

  module RT = LibExecution.RuntimeTypes
  module PT = LibExecution.ProgramTypes
  module Dval = LibExecution.Dval
  module Exe = LibExecution.Execution
  module PackageRefs = LibExecution.PackageRefs

  /// Where the store lives in the tab's virtual filesystem: `$HOME/.darklang`, as for the CLI,
  /// with HOME set to `/` in `configureEnvironment`.
  let runDir = "/.darklang"

  /// The tab's one store, under that HOME.
  let private store = Store.at "/"

  /// Set the environment the CLI expects to find. Called first thing in `Startup.Start`, so
  /// it precedes every module initializer that reads `LibConfig`.
  let configureEnvironment () : unit =
    Environment.SetEnvironmentVariable("HOME", "/")
    Environment.SetEnvironmentVariable("TERM", "xterm-256color")
    IO.Directory.CreateDirectory(IO.Path.Combine(runDir, "logs"))
    |> ignore<IO.DirectoryInfo>

  let private builtinsLazy : Lazy<RT.Builtins> =
    lazy
      (LibExecution.Builtin.combine
        // `builtinsToUse` is the CLI's whole table already.
        [ Builtins.CliHost.Libs.Cli.builtinsToUse ()
          // Last, so the browser's stdin/terminal answers win over Builtins.Cli's.
          BrowserBuiltins.builtins () ]
        [])

  /// `?env=NAME=value` on the page.
  let SetEnv (name : string, value : string) : unit =
    Environment.SetEnvironmentVariable(name, value)

  /// The tab's policy directory and package store, which guest file operations may never touch.
  let private protectedPaths () : LibExecution.HostSecurity.ProtectedPaths =
    LibExecution.HostSecurity.ProtectedPaths.forInstance
      (IO.Path.Combine(runDir, "policy"))
      (Some store.path)

  let mutable private booted = false

  /// What Boot did with a store the page put back from the browser's own storage.
  type private Restored =
    /// This build had already reconciled it, so it is used as it is.
    | Kept
    /// An older release saved it, and it was brought up to this one. Carries the names it held that
    /// the shipped store's newer ops may have taken back, for `UpgradeKeep` after the fold.
    | Upgraded of CatchUpStore.LocallyAuthored
    /// A newer release saved it, so it is left alone for that release and the tab starts fresh.
    | SavedByNewer of why : string
    /// It could not be brought up to this build, so the tab starts fresh.
    | Refused of why : string

  let mutable private restored : Option<Restored> = None

  /// What Boot did, for the page (`site.js`, `keepSaving`): "", "kept", "upgraded",
  /// "newer: <why>" or "refused: <why>".
  let RestoreOutcome () : string =
    match restored with
    | None -> ""
    | Some Kept -> "kept"
    | Some(Upgraded _) -> "upgraded"
    | Some(SavedByNewer why) -> "newer: " + why
    | Some(Refused why) -> "refused: " + why

  /// Fetch the shipped store. The host sends it brotli- or gzip-encoded and the browser's fetch
  /// inflates it: .NET 11's browser runtime has no brotli decoder of its own.
  let private fetchStore (storeUrl : string) : Task<byte[]> =
    task {
      use http = new Net.Http.HttpClient()
      return! http.GetByteArrayAsync storeUrl
    }

  /// The store files Boot may have to throw away, all of them, so a refused store leaves nothing behind
  /// for SQLite to pair with the shipped one.
  let private discardStore (dbPath : string) : unit =
    // Pooled connections to it would outlive the files and hand the next caller the deleted store.
    Microsoft.Data.Sqlite.SqliteConnection.ClearAllPools()
    for suffix in [ ""; "-wal"; "-shm"; "-journal" ] do
      let f = dbPath + suffix
      if IO.File.Exists f then IO.File.Delete f

  /// When the release a store came from was built: its newest commit's `origin_ts`. Every op and commit
  /// in a shipped store is stamped at build time, so for a store that is nothing but a shipped one,
  /// this orders releases. A build hash does not: it says "different", never "newer".
  let private builtAt (dbPath : string) : string =
    use conn = new Microsoft.Data.Sqlite.SqliteConnection($"Data Source={dbPath}")
    conn.Open()
    use cmd = conn.CreateCommand()
    cmd.CommandText <- "SELECT COALESCE(MAX(origin_ts), '') FROM commits"
    string (cmd.ExecuteScalar())

  let private releaseTable =
    "CREATE TABLE IF NOT EXISTS tab_release_v0 (id INTEGER PRIMARY KEY CHECK (id = 0), built_at TEXT NOT NULL)"

  /// The release the tab last brought this store up to, kept in the store so it travels with the
  /// snapshot. "" for a store with no record, which reads as older than any release.
  let private releaseOf (dbPath : string) : string =
    use conn = new Microsoft.Data.Sqlite.SqliteConnection($"Data Source={dbPath}")
    conn.Open()
    use cmd = conn.CreateCommand()
    cmd.CommandText <-
      releaseTable
      + "; SELECT COALESCE((SELECT built_at FROM tab_release_v0 WHERE id = 0), '')"
    string (cmd.ExecuteScalar())

  let private recordRelease (dbPath : string) (builtAt : string) : unit =
    use conn = new Microsoft.Data.Sqlite.SqliteConnection($"Data Source={dbPath}")
    conn.Open()
    use cmd = conn.CreateCommand()
    cmd.CommandText <-
      releaseTable
      + "; INSERT OR REPLACE INTO tab_release_v0 (id, built_at) VALUES (0, $at)"
    cmd.Parameters.AddWithValue("$at", builtAt)
    |> ignore<Microsoft.Data.Sqlite.SqliteParameter>
    cmd.ExecuteNonQuery() |> ignore<int>

  let private stampWithThisBuild (dbPath : string) : unit =
    let build = LibConfig.Config.buildHash
    if build <> "dev" then CatchUpStore.recordStoreStamp dbPath build

  /// Bring a store the page restored up to this build, as the desktop CLI does on upgrade: the
  /// schema and the release steps (`LibDB.Releases`), then the shipped store's package ops
  /// (`CatchUpStore`), then the stamp. Raises on any failure, deliberately: the caller drops the
  /// store rather than run a half-migrated one, which in a tab is worse than starting over.
  let private upgradeRestored (dbPath : string) (shipped : byte[]) : Restored =
    let releasePath = IO.Path.Combine(runDir, "incoming-store.db")
    IO.File.WriteAllBytes(releasePath, shipped)
    try
      // Checked before anything writes the store: an older build must not fold a newer release's
      // store back to its own, and the newer build will want it as it was.
      let shippedAt = builtAt releasePath
      let savedAt = releaseOf dbPath
      if savedAt > shippedAt then
        SavedByNewer
          $"saved by a release built {savedAt}; this one was built {shippedAt}"
      else
        match
          CatchUpStore.schemaFrom (Reflection.Assembly.GetExecutingAssembly())
        with
        | Some sql ->
          LibDB.Releases.applySchemaTables store sql
          LibDB.Releases.runPending store
          LibDB.Releases.applySchemaIndexes store sql
        | None -> Exception.raiseInternal "this build embeds no schema" []
        // No backup here: the page keeps the restored snapshot aside until this succeeds.
        let held = CatchUpStore.fromRelease dbPath releasePath
        recordRelease dbPath shippedAt
        stampWithThisBuild dbPath
        Upgraded held
    finally
      if IO.File.Exists releasePath then IO.File.Delete releasePath

  /// What Boot does with a store the page put back. Never raises: any failure is `Refused`.
  let private reconcileRestored
    (dbPath : string)
    (storeUrl : string)
    : Task<Restored> =
    task {
      let build = LibConfig.Config.buildHash
      if build <> "dev" && CatchUpStore.storeStamp dbPath = Some build then
        return Kept
      else
        try
          let! shipped = fetchStore storeUrl
          return upgradeRestored dbPath shipped
        with e ->
          // The first line: a database error carries its whole stack trace in its message.
          let firstLine (ex : exn) = (ex.Message.Split '\n' |> Array.head).Trim()
          return
            Refused(
              match e with
              | LibDB.Releases.StepFailed(step, inner) ->
                $"release step {step}: {firstLine inner}"
              | e -> firstLine e
            )
    }

  /// Fetch the store and bring the package manager up. Idempotent.
  ///
  /// When the page has put back a store from the browser's own storage (`site.js`, `restore`), that
  /// store is used instead of the shipped one: as it is, when this build reconciled it, or brought
  /// up to this build first when an older one saved it.
  let Boot (storeUrl : string) : Task =
    task {
      if not booted then
        let dbPath = store.path
        // Nothing else writes the store before Boot, so a store already here is one the page put back.
        if IO.File.Exists dbPath then
          let! r = reconcileRestored dbPath storeUrl
          restored <- Some r
        // The shipped store is this build's own, so a copy the page keeps of it needs nothing on the
        // next visit to this build.
        let startFromShipped () =
          task {
            let! bytes = fetchStore storeUrl
            IO.File.WriteAllBytes(dbPath, bytes)
            stampWithThisBuild dbPath
            CatchUpStore.markAllAsShipped dbPath
            recordRelease dbPath (builtAt dbPath)
          }
        match restored with
        | Some Kept
        | Some(Upgraded _) -> ()
        | Some(SavedByNewer _) ->
          discardStore dbPath
          Browser.writeToTerminal (
            "Your saved work in this browser was saved by a newer version of Darklang than "
            + "this page runs. It is left as it is, for that version; this tab starts fresh "
            + "and will not save.\r\n"
          )
          do! startFromShipped ()
        | Some(Refused why) ->
          discardStore dbPath
          Browser.writeToTerminal (
            "Your saved work in this browser could not be brought up to this version of "
            + $"Darklang ({why}). It is kept, unchanged; this tab starts fresh.\r\n"
          )
          do! startFromShipped ()
        | None -> do! startFromShipped ()

        // A tab gets the permissive policy, not `defaultInstance`, and the reason is that the
        // browser is already a tighter sandbox than this policy can describe. There is no
        // filesystem to read, no process to spawn and no environment to leak; the things
        // `defaultInstance` withholds are things a tab cannot do at all. Network is the one that
        // matters and granting it gives away nothing, because `fetch` is bound by CORS and the
        // page's origin either way: the page could already make the request.
        //
        // Without this, the first interesting thing anyone types dies with "permission denied by
        // instance policy" and advice (`permissions allow http GET ...`) that cannot be followed
        // in a tab, which reads as broken rather than as sandboxed.
        LibDB.PolicyStore.seedInstanceIfMissing
          (protectedPaths ())
          LibExecution.Permissions.Policy.allowAll
        |> ignore<List<string>>

        LibDB.Sqlite.Sql.warm store
        LibDB.Seed.growIfNeeded store (fun msg ->
          Browser.writeToTerminal (msg + "\r\n"))
        |> ignore<bool>
        // After the fold, never before: an edit the shipped store also carries has just lost its name
        // to the newer stamp, and this puts it back, as the desktop CLI does after an upgrade.
        match restored with
        | Some(Upgraded held) when not (List.isEmpty held) ->
          let kept = LibDB.UpgradeKeep.restore store held
          if not (List.isEmpty kept) then
            Browser.writeToTerminal (
              $"Kept {List.length kept} of your edits that this version also ships.\r\n"
            )
        | _ -> ()
        LibDB.BranchSelection.remember store PT.BranchId.Main
        Browser.log "boot: done"
        booted <- true
    }
    :> Task

  let private state () : RT.ExecutionState =
    let notify _ _ (_ : string) (_ : Metadata) = ()
    let sendException _ _ (metadata : Metadata) (exn : exn) =
      match exn with
      | :? Exception.StoreConditionException -> ()
      | _ ->
        // The terminal may be in the alternate screen, so the console gets it too.
        Browser.log
          $"exception: {exn.GetType().Name}: {exn.Message}\n{exn.StackTrace}"
        printException "Internal error" metadata exn
    Exe.createState
      store
      (builtinsLazy.Force())
      (LibDB.PackageManager.rt store)
      Exe.noTracing
      sendException
      notify
      (LibExecution.Host.Config.defaults (protectedPaths ()))

  /// The state a command runs with in a tab. Everything in a tab's store is bundled, which is
  /// why `isBundledPackageFn` is `true` rather than the `hashesOwnedBy "Darklang"` a native binary
  /// uses. Natively that set separates the stdlib that shipped with the binary from code a person
  /// authored or pulled, and only the former is trusted without an explicit `permissions
  /// approve`. A tab has no such distinction: the store is downloaded with the build, there is
  /// nothing in it that did not ship, and there is no way to approve anything anyway because an
  /// approval is written to `~/.darklang`, which a browser does not have.
  let private commandState () : RT.ExecutionState =
    { Exe.setInstancePolicy LibExecution.Permissions.Policy.allowAll (state ()) with
        branchId = LibDB.BranchSelection.stored store
        canManagePolicies = true
        isBundledPackageFn = fun _ -> true }

  /// The language server's loop between messages (`LanguageServer.Tab`): a tab has no stdin for
  /// it to wait on, so the host keeps it and hands it each message.
  let mutable private lspLoop : Option<RT.Dval> = None

  /// The test result cache, as JSON rows: a tab's test worker runs tests against a copy of the
  /// store, and the tab's own store keeps what it found (`KeepTestResults`).
  let TestResults () : string =
    use stream = new System.IO.MemoryStream()
    use w = new System.Text.Json.Utf8JsonWriter(stream)
    w.WriteStartArray()
    for (k, outcome) in LibDB.TestResults.all store do
      w.WriteStartArray()
      for v in [ k.test; k.runtime; k.branch; k.resultType; outcome ] do
        w.WriteStringValue(v)
      w.WriteEndArray()
    w.WriteEndArray()
    w.Flush()
    System.Text.Encoding.UTF8.GetString(stream.ToArray())

  /// Keep results from <fn TestResults>; how many.
  let KeepTestResults (json : string) : int =
    use doc = System.Text.Json.JsonDocument.Parse(json)
    let rows =
      [ for row in doc.RootElement.EnumerateArray() ->
          [| for v in row.EnumerateArray() -> v.GetString() |] ]
    for r in rows do
      LibDB.TestResults.put
        store
        { test = r[0]; runtime = r[1]; branch = r[2]; resultType = r[3] }
        r[4]
    rows.Length

  /// One JSON-RPC message from the editor in, and everything the server sends because of it out,
  /// framed (`Content-Length`), as the CLI's stdout would carry it.
  let LspStep (body : string) : Task<string> =
    task {
      let state = commandState ()
      let call (name : RT.FQFnName.FQFnName) (args : List<RT.Dval>) =
        Exe.executeFunction state name [] (NEList.ofList args.Head args.Tail)
      let! (_, printed) =
        Browser.captured (fun () ->
          task {
            let! loop =
              match lspLoop with
              | Some l -> Task.FromResult(Ok l)
              | None ->
                call
                  (RT.FQFnName.fqPackage (
                    PackageRefs.Fn.LanguageTools.LanguageServer.Tab.start ()
                  ))
                  [ RT.DUnit ]
                |> Task.map (Result.mapError fst)
            match loop with
            | Error rte -> Browser.log $"the language server did not start: {rte}"
            | Ok loop ->
              match!
                call
                  (RT.FQFnName.fqPackage (
                    PackageRefs.Fn.LanguageTools.LanguageServer.Tab.step ()
                  ))
                  [ loop; RT.DString body ]
              with
              | Ok next -> lspLoop <- Some next
              | Error(rte, _) ->
                Browser.log $"the language server failed on a message: {rte}"
          })
      return printed
    }

  /// Run the CLI entry point with these arguments, the way `dark <args>` would, and
  /// return its exit code. With no arguments this opens the workbench and does not return
  /// until the person quits.
  let RunCli (args : string[]) : Task<int> =
    task {
      let state = commandState ()
      let fnName = RT.FQFnName.fqPackage (PackageRefs.Fn.Cli.executeCliCommand ())
      let args =
        args
        |> Array.toList
        |> List.map RT.DString
        |> Dval.list RT.KTString
        |> NEList.singleton
      match! Exe.executeFunction state fnName [] args with
      | Ok(RT.DUInt8 code) -> return int code
      | Ok(RT.DInt64 code) -> return int code
      | Ok other ->
        Browser.writeToTerminal $"\r\nCLI returned {other}\r\n"
        return 0
      | Error(rte, _) ->
        let! msg = Exe.runtimeErrorToString state rte
        let text =
          match msg with
          | Ok(RT.DString s) -> s
          | _ -> $"{rte}"
        Browser.writeToTerminal $"\r\nEncountered a Runtime Error:\r\n{text}\r\n"
        return 1
    }

  /// Run one command beside whatever is already running (the workbench, waiting on a key),
  /// with its output captured rather than painted over the terminal. Same store, its own VM.
  /// Returns the output followed by a line with the exit code.
  let RunCommand (args : string[]) : Task<string> =
    task {
      let! (code, output) = Browser.captured (fun () -> RunCli args)
      return output + $"\n[exit {code}]"
    }
