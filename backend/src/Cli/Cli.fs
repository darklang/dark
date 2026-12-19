module Cli.Main

open System
open System.Threading.Tasks

open Prelude

module RT = LibExecution.RuntimeTypes
module Dval = LibExecution.Dval
module PT = LibExecution.ProgramTypes
module Exe = LibExecution.Execution
module PackageRefs = LibExecution.PackageRefs
module PT2DT = LibExecution.ProgramTypesToDarkTypes

// Log to stderr and, when possible, to cli.log.
let private logError (store : Store) (message : string) : unit =
  System.Console.Error.WriteLine message

  // Logging must not make the command fail.
  try
    let logPath = System.IO.Path.Combine(store.runDir, "logs", "cli.log")
    let logDir = System.IO.Path.GetDirectoryName(logPath)
    if not (IO.Directory.Exists logDir) then
      System.IO.Directory.CreateDirectory logDir |> ignore<IO.DirectoryInfo>

    let timestamp = System.DateTime.Now.ToString "yyyy-MM-dd HH:mm:ss"
    let logEntry = $"[{timestamp}] {message}\n"
    System.IO.File.AppendAllText(logPath, logEntry)
  with _ ->
    ()

// ---------------------
// Execution
// ---------------------

/// `dark test …` and the workers it starts, the only runs that get `Builtins.Matter.testBuiltins`.
/// <param args> is the whole command line, the binary first.
let private runsPackageTests (args : string[]) : bool =
  let rec command (args : List<string>) =
    match args with
    | ("--branch" | "--cli-under-test") :: _ :: rest -> command rest
    | flag :: rest when flag.StartsWith "-" -> command rest
    | word :: _ -> Some word
    | [] -> None
  Array.contains "--test-worker" args
  || command (List.ofArray args[1..]) = Some "test"


/// Made on first use, and that use must come after the grow.
///
/// Constructing the builtins resolves PackageRefs, and on a first run the hash file is still empty
/// at that point -- `Seed.growIfNeeded` regenerates it. A plain module-level value is built by F#'s
/// per-file static initializer, before `main` runs at all, so every ref would resolve to "" and the
/// builtins would disagree with the freshly grown package DB.
///
/// `builtinsToUse` already holds the CLI host's own fns and `Builtins.Cli`'s, so it is the whole
/// table; combining it with those two again built both a second time to replace them with copies.
///
/// One table for the process, whatever store a run is on: every builtin reads its store from the
/// run's state.
let private builtins : Lazy<RT.Builtins> =
  lazy
    (let shipped = Builtins.CliHost.Libs.Cli.builtinsToUse ()
     if runsPackageTests (System.Environment.GetCommandLineArgs()) then
       LibExecution.Builtin.combine
         [ shipped
           Builtins.Matter.Builtin.testBuiltins ()
           Builtins.CliHost.Builtin.testBuiltins () ]
         []
     else
       shipped)



let initSerializers () = ()

/// Ctrl-C while a traced `run` or `eval` is in the foreground: stop what it spawned, store its
/// log as it stands, mark the run suspended, say how to take it up again, and leave.
/// `dark traces resume <id>` then runs the same input, answering every call the log has instead
/// of performing it, and goes live where the log ends. With nothing in the foreground (no
/// traced run, or a TUI reading keys, which takes Ctrl-C as input and never gets here), the
/// process just ends as it always did.
///
/// The children go first, and politely. A process cancelled this way finishes what it already
/// handed the host -- the write in flight lands -- and then stops at its next turn, which is
/// what `Exec.cancel` means everywhere else. Without this, Ctrl-C flushed the log while
/// children were mid-call and then killed them by process exit, so the log ended at an
/// arbitrary point and a resume re-did work that had half happened. A quarter of a second is
/// the whole budget: this is an interrupt, and the person is waiting.
let private stopChildrenPolitely () : unit =
  try
    let sched = LibExecution.Scheduler.Scheduler.CurrentOrShared
    let live =
      sched.Snapshot()
      |> List.filter (fun p ->
        match p.status with
        | LibExecution.Scheduler.Runnable
        | LibExecution.Scheduler.Parked _ -> true
        | _ -> false)
    for p in live do
      sched.Cancel p.id |> ignore<bool>
    if not (List.isEmpty live) then
      let deadline = System.DateTime.UtcNow.AddMilliseconds 250.0
      let stillGoing () =
        sched.Snapshot()
        |> List.exists (fun p ->
          match p.status with
          | LibExecution.Scheduler.Runnable
          | LibExecution.Scheduler.Parked _ -> true
          | _ -> false)
      while System.DateTime.UtcNow < deadline && stillGoing () do
        System.Threading.Thread.Sleep 10
  with _ ->
    ()

/// A signal registration rather than `Console.CancelKeyPress`: subscribing to that switches a
/// terminal to keypad mode, which only the interactive loop wants.
let private installSuspendOnInterrupt
  (store : Store)
  : System.Runtime.InteropServices.PosixSignalRegistration =
  System.Runtime.InteropServices.PosixSignalRegistration.Create(
    System.Runtime.InteropServices.PosixSignal.SIGINT,
    fun args ->
      let suspended =
        try
          // only for a run being suspended: a `serve` lets its requests finish instead
          if LibDB.Traces.Foreground.active store then stopChildrenPolitely ()
          LibDB.Traces.Foreground.suspend store
        with _ ->
          None
      match suspended with
      | Some id ->
        args.Cancel <- true
        let prefix = (string id).Substring(0, 8)
        System.Console.Error.WriteLine ""
        System.Console.Error.WriteLine "stopped; the run is kept."
        System.Console.Error.WriteLine
          $"  hint: dark traces resume {prefix} takes it up again"
        exit 130
      | None -> ()
  )

/// Record host operations that were denied, rejected or failed in
/// `rundir/logs/host-audit.jsonl`, its newest lines only (`Telemetry.appendToLog`).
/// Allowed ones are not recorded. Set `DARK_AUDIT=off` to skip this audit file.
let private auditLog
  (store : Store)
  : LibExecution.Host.Operation -> LibExecution.Host.Outcome -> unit =
  if System.Environment.GetEnvironmentVariable "DARK_AUDIT" = "off" then
    fun _ _ -> ()
  else
    let logDir = System.IO.Path.Combine(store.runDir, "logs")
    let logPath = System.IO.Path.Combine(logDir, "host-audit.jsonl")
    let lockObj = obj ()
    (fun op outcome ->
      match outcome with
      | LibExecution.HostTypes.Outcome.Success _ -> ()
      | _ ->
        try
          let line =
            LibExecution.HostTypes.auditLine System.DateTime.UtcNow op outcome
          lock lockObj (fun () ->
            // a fresh home has no logs dir yet
            System.IO.Directory.CreateDirectory logDir
            |> ignore<System.IO.DirectoryInfo>
            Telemetry.appendToLog logPath line)
        with _ ->
          ())

/// What `ps`, `top` and htop show for this process (`setProcessTitle`), as (name, command line).
/// The command line says what runs: the fn, the script, the router and its port, the expression.
/// The name is the part of that which fits the kernel's 15 bytes.
let private processTitle (args : string list) : string * string =
  let rec split (args : string list) =
    match args with
    // `--branch` takes a value; `--trace` does NOT, so matching it here swallowed the
    // following argument and `dark --trace run app.dark` was titled `dark app.dark`.
    // The generic flag arm below drops it.
    | "--branch" :: _ :: rest -> split rest
    | flag :: rest when flag.StartsWith "--" -> split rest
    | _ -> args
  // One line, and short enough to leave a terminal's `ps aux` room for the rest of the row.
  let oneLine (words : string list) =
    let text =
      System.String.Join(" ", words |> List.map (fun w -> w.ReplaceLineEndings " "))
    if text.Length > 80 then text.Substring(0, 77) + "..." else text
  // `dark Todo.main`: the kernel keeps 15 bytes of a name, and a fn is most often `main`.
  let fnName (fn : string) =
    "dark "
    + String.concat
        "."
        (Array.toList (fn.Split '.') |> List.rev |> List.truncate 2 |> List.rev)
  // A package test's worker (`LibDB.TestProcess`) is told apart by the directory it runs in.
  let (|TestWorker|_|) (args : string list) =
    match args with
    | path :: _ ->
      match System.IO.Path.GetFileName(System.IO.Path.GetDirectoryName path) with
      | null -> None
      | dir when dir.StartsWith "dark-test-" -> Some(dir.Substring 10)
      | _ -> None
    | [] -> None
  match split args with
  | TestWorker id -> $"dark test {id}", $"dark test worker {id}"
  | [] -> "dark", "dark"
  | ("serve" | "http-server") :: rest ->
    let rec routerAndPort (router : string) (port : string) (rest : string list) =
      match rest with
      | "--port" :: p :: rest -> routerAndPort router p rest
      | "--max-body-bytes" :: _ :: rest -> routerAndPort router port rest
      | flag :: rest when flag.StartsWith "--" -> routerAndPort router port rest
      | r :: rest when router = "" -> routerAndPort r port rest
      | _ :: rest -> routerAndPort router port rest
      | [] -> router, port
    // 8080 is `serve`'s default port, `Darklang.Cli.Http.Serve.defaultArgs`.
    let router, port = routerAndPort "" "8080" rest
    $"dark :{port}",
    oneLine ([ "dark"; "serve"; router; $":{port}" ] |> List.filter ((<>) ""))
  | ("run" | "run-script") :: rest ->
    match split rest with
    | path :: scriptArgs ->
      (if path.EndsWith ".dark" then
         $"dark {System.IO.Path.GetFileNameWithoutExtension path}"
       else
         fnName path),
      oneLine ("dark" :: "run" :: path :: scriptArgs)
    | [] -> "dark run", "dark run"
  | cmd :: _ as rest -> $"dark {cmd}", oneLine ("dark" :: rest)

/// <param args> as (dark's words, the script and its arguments). Global flags stop at the script
/// path; later words belong to the script.
/// Isolated tests and the store top-up work in the temp dir. Where it can't be written (a
/// sandbox, a read-only container), point TMPDIR into the rundir, which dark writes anyway.
let private useWritableTemp (store : Store) : unit =
  try
    System.IO.Directory.Delete(
      System.IO.Directory.CreateTempSubdirectory("dark-").FullName
    )
  with _ ->
    try
      let dir = System.IO.Path.Combine(store.runDir, "tmp")
      System.IO.Directory.CreateDirectory dir |> ignore<IO.DirectoryInfo>
      System.Environment.SetEnvironmentVariable("TMPDIR", dir)
    with _ ->
      ()

/// Everything the CLI does. Called on a thread of our own; see `main`.
let private runCli (store : Store) (args : string[]) : int =
  try
    // Sampled before anything else in the process, including the environment read below. It is one
    // half of `cli.preMain`, and the other half -- the process start time -- costs milliseconds to
    // obtain, so taking this first is what keeps the measurement from including itself.
    let mainEntry = System.DateTime.UtcNow

    // `dark --cli-under-test <path> ...`: the package test runner starts its workers as <path>,
    // not as itself. `dark --test-worker <hash> ...`: a worker, running the worker fn's exact hash
    // (`LibDB.TestProcess`). First, so neither can ever be a script's argument.
    let cliUnderTest, args =
      if args.Length >= 2 && args[0] = "--cli-under-test" then
        Some args[1], args[2..]
      else
        None, args

    let testWorker, args =
      if args.Length >= 2 && args[0] = "--test-worker" then
        Some args[1], args[2..]
      else
        None, args

    // `dark profile <command…>`: the command, with the interpreter's counters and per-call timing
    // on, then a report (`Profile.fs`). `dark profile --help` and `dark profile compare` are the
    // `profile` command's own.
    // After any leading flags: `dark --pretty profile ...`.
    let profiling, args =
      let flags = args |> Array.takeWhile (fun a -> a.StartsWith "-")
      match List.ofArray args[flags.Length ..] with
      | "profile" :: ("--help" | "-h" | "help" | "compare") :: _ -> false, args
      | "profile" :: _ -> true, Array.append flags args[flags.Length + 1 ..]
      | _ -> false, args

    let bootWords, _ = Builtins.CliHost.Command.splitScript args

    // `--no-input`: before anything asks about stdin.
    if Array.contains "--no-input" bootWords then
      LibExecution.HostPosix.detachTerminalStdin ()

    // Measure startup before cli.total, including runtime and assembly loading.
    let telemetryEnabled = Array.contains "--telemetry" bootWords

    let preMainMs =
      if telemetryEnabled then
        // Keep Process initialization out of the startup measurement.
        let processStart =
          System.Diagnostics.Process.GetCurrentProcess().StartTime.ToUniversalTime()
        int64 (mainEntry - processStart).TotalMilliseconds
      else
        0L

    useWritableTemp store

    // a store made by this run has nothing of yours to back up yet
    let storeWasThere = System.IO.File.Exists store.path

    // Extract embedded resources FIRST: a published CLI seeds or upgrades its store here,
    // before anything opens it.
    let extractStart = System.Diagnostics.Stopwatch.GetTimestamp()
    let extracted = EmbeddedResources.extract store
    let extractTicks = System.Diagnostics.Stopwatch.GetTimestamp() - extractStart
    initSerializers ()

    let protectedPaths = Builtins.CliHost.Command.protectedPaths store
    Builtins.CliHost.Command.seedPolicy store |> List.iter (eprintfn "%s")

    use _interrupt = installSuspendOnInterrupt store
    let shortTitle, title = processTitle (List.ofArray args)
    LibExecution.HostProcess.setProcessTitle shortTitle title
    let commandLine = "dark " + String.concat " " args

    // Gated on `--telemetry`, which the Dark side gets too
    // (`executeCliCommand`), so both halves turn on together. Unconditional init would
    // also leave per-instruction counting on in the hot loop for every run.
    if telemetryEnabled then
      Telemetry.init (
        System.IO.Path.Combine(store.runDir, "logs", "telemetry.jsonl")
      )
    // The output path is available only after telemetry.init.
    Telemetry.event "cli.preMain" [ "ms", string preMainMs ]
    let ticksToMs (t : int64) = t * 1000L / System.Diagnostics.Stopwatch.Frequency
    Telemetry.event "cli.extractResources" [ "ms", string (ticksToMs extractTicks) ]
    // Resource extraction happened before telemetry had an output path.
    for (label, ticks) in extracted.timings do
      Telemetry.event $"cli.{label}" [ "ms", string (ticksToMs ticks) ]

    use _totalSpan = Telemetry.span "cli.total" []

    // Named so the phases inside `cli.total` sum to it, rather than landing in "the rest".
    Telemetry.time "cli.seedCheck" [] (fun () ->
      // If data.db is missing but seed.db exists, copy seed as data.db
      let dbPath = store.path
      let seedPath = System.IO.Path.Combine(store.runDir, "seed.db")
      if not (System.IO.File.Exists dbPath) && System.IO.File.Exists seedPath then
        System.Console.Error.WriteLine "Copying seed.db as data.db"
        System.IO.File.Copy(seedPath, dbPath))

    // Open the connection separately so its setup cost is measured on its own.
    Telemetry.time "cli.dbConnect" [] (fun () ->
      try
        LibDB.Sqlite.Sql.warm store
      with e when EmbeddedResources.isUnreadableStore e ->
        EmbeddedResources.refuseUnreadable store.path e)

    // the first `dark` of a day copies the store aside, quietly. not for a test worker or a
    // layer (test stores), and not for a quick `--version` or `help`
    Telemetry.time "cli.dailyBackup" [] (fun () ->
      let dbPath = store.path
      let quick =
        match
          Builtins.CliHost.Utils.ScriptArguments.split (List.ofArray bootWords)
        with
        | _, ("version" | "help") :: _ -> true
        | options, command ->
          options @ command
          |> List.exists (fun w ->
            List.contains w [ "--version"; "-v"; "--help"; "-h" ])
      try
        if
          storeWasThere
          && testWorker.IsNone
          && cliUnderTest.IsNone
          && not quick
          && not (LibDB.Sqlite.isLayer dbPath)
          && LibDB.StoreBackups.dailyDue dbPath System.DateTime.UtcNow
          && LibDB.Config.get store "backups.daily" <> Some "off"
        then
          match LibDB.StoreBackups.daily dbPath with
          | Ok _ -> ()
          | Error e -> Telemetry.event "cli.dailyBackupFailed" [ "error", e ]
      with e ->
        Telemetry.event "cli.dailyBackupFailed" [ "error", e.Message ])

    // Grow the database: apply any unapplied ops and evaluate values.
    let cliPackageManager =
      Telemetry.time "cli.createPM" [] (fun () -> LibDB.PackageManager.rt store)

    // Reads elsewhere TOLERATE an op they cannot decode, because a synced store legitimately holds a
    // peer's newer ops. This is the other case: everything here is unreadable, so there is nothing to
    // tolerate and the only honest answer is to say so and stop.
    let rec isBinaryFormatFailure (e : exn) : bool =
      match e with
      | null -> false
      | :? LibSerialization.Binary.BaseFormat.BinaryFormatException -> true
      | :? System.AggregateException as agg ->
        agg.InnerExceptions |> Seq.exists isBinaryFormatFailure
      | e -> isBinaryFormatFailure e.InnerException

    Telemetry.time "cli.growIfNeeded" [] (fun () ->
      // Under the upgrade lock: right after an upgrade every dark started at once finds the same ops
      // unapplied, and folding them side by side fails some with "database is locked". One folds;
      // the rest find nothing left. A start with nothing to grow, nearly every one, takes no lock,
      // so darks started together do not queue behind each other.
      try
        if LibDB.Seed.needsGrowing store then
          use _growing = EmbeddedResources.upgradeLock store.path
          LibDB.Seed.growIfNeeded
            store
            // quiet: a first run already said it is setting up, and an upgrade that it backed up
            ignore<string>
          |> ignore<bool>
      with ex when isBinaryFormatFailure ex ->
        let path = store.path

        [ "error: This store was written by a build whose serialization format differs from this one, so"
          "none of it can be read. Retrying will not help."
          ""
          "  Move it aside and a fresh store grows from this build's seed:"
          ""
          $"    mv {path} {path}.old"
          ""
          "  Anything only in that store is still in the `.old` copy, readable by the build that"
          "  wrote it." ]
        |> List.iter System.Console.Error.WriteLine

        exit 1)

    // After the grow, never before: see the comment on `builtins`. Forced explicitly so its cost
    // lands in a span of its own rather than inside `cli.execute`.
    Telemetry.time "cli.builtinsInit" [] (fun () ->
      builtins.Force().fns.Count |> ignore<int>)

    // After the fold, and only after it: an edit of yours that the build also ships has just lost
    // the name to the build's newer stamp, and this puts it back. Said out loud, since it is a
    // default rather than anything you asked for.
    Telemetry.time "cli.keepLocalEdits" [] (fun () ->
      match extracted.locallyAuthored with
      | [] -> ()
      | held ->
        match LibDB.UpgradeKeep.restore store held with
        | [] -> ()
        | kept ->
          let count = List.length kept
          let kept =
            kept
            |> List.map (fun k ->
              RT.DTuple(
                PT2DT.ItemLocation.toDT k.location,
                RT.DBool(k.source = "propagation"),
                []
              ))
            |> Dval.list (
              RT.KTTuple(
                LibExecution.ValueType.known (PT2DT.ItemLocation.knownType ()),
                LibExecution.ValueType.bool,
                []
              )
            )
          let state =
            Builtins.CliHost.Command.state
              store
              (builtins.Force())
              cliPackageManager
              (LibExecution.Host.Config.defaults protectedPaths)
          let keptEdits =
            RT.FQFnName.fqPackage (PackageRefs.Fn.Cli.Startup.keptEdits ())
          match
            LibExecution.HostEvents.runHere (fun () ->
              Exe.executeFunction state keptEdits [] (NEList.singleton kept))
          with
          | Ok(RT.DString warning) -> System.Console.Error.WriteLine warning
          | _ ->
            System.Console.Error.WriteLine
              $"warning: kept your versions of {count} names this build also ships")

    let boot =
      match Builtins.CliHost.Command.boot telemetryEnabled args with
      | Ok boot -> boot
      | Error lines ->
        List.iter (eprintfn "%s") lines
        exit 1

    let branchId =
      match Builtins.CliHost.Command.branch store boot.branch with
      | Ok(branchId, notes) ->
        List.iter (eprintfn "%s") notes
        branchId
      | Error lines ->
        List.iter (eprintfn "%s") lines
        exit 1

    // `--no-color` becomes `NO_COLOR`. Set before the console's first write, which is when it
    // reads `NO_COLOR`.
    if boot.noColor then System.Environment.SetEnvironmentVariable("NO_COLOR", "1")

    // Listed for `dark ps` from any shell, once the branch is known; the file goes when this
    // process does. The branch is its name where one was given, else the stored id, else main.
    LibExecution.HostRegistry.register
      store.runDir
      title
      commandLine
      (match boot.branch, branchId with
       | Some name, _ -> name
       | None, Some id -> string id
       | None, None -> "")

    let profileStarted = System.DateTime.UtcNow
    if profiling then LibExecution.Profiler.start ()

    let result =
      Telemetry.time "cli.execute" [] (fun () ->
        LibExecution.HostEvents.runHere (fun () ->
          Builtins.CliHost.Command.execute
            store
            (builtins.Force())
            cliPackageManager
            (NonBlockingConsole.Console(NonBlockingConsole.Late()))
            (Builtins.CliHost.Command.host
              store
              cliUnderTest
              // record host-operation decisions at the boundary
              (auditLog store)
              Map.empty)
            boot.trace
            (branchId |> Option.defaultValue PT.BranchId.Main)
            boot.noSpread
            testWorker
            boot.noScheduler
            boot.args))

    Telemetry.time "cli.consoleWait" [] NonBlockingConsole.wait

    if profiling then
      let slices = LibExecution.Profiler.finish ()
      // The summary is written by trusted Darklang functions shipped with the CLI.
      let state =
        Builtins.CliHost.Command.state
          store
          (builtins.Force())
          cliPackageManager
          (LibExecution.Host.Config.defaults protectedPaths)
        |> Exe.setInstancePolicy LibExecution.Permissions.Policy.allowAll
      Profile.report
        { state with branchId = branchId |> Option.defaultValue PT.BranchId.Main }
        commandLine
        profileStarted
        slices

    // Startup instrumentation, inert when telemetry is off; read it with
    // `scripts/perf/view-telemetry.py`. The counters say how many package items this run decoded,
    // which is only useful next to the spans.
    Telemetry.counterSnapshot ()
    |> List.iter (fun (name, n) -> Telemetry.event name [ "count", string n ])

    // Total the interpreter counters across every VM. A VM is per-`executeFunction` and the stats
    // hang off it, so without the sink the object is gone before anything could ask.
    if Telemetry.isEnabled () then
      // Under `dark profile` every VM counted into the shared set instead.
      let stats =
        RT.InterpreterStatsSink.all
        |> Seq.choose (fun o ->
          match o with
          | :? RT.InterpreterStats as s -> Some s
          | _ -> None)
        |> Seq.toList
        |> fun sets -> if profiling then RT.InterpreterStats.Shared :: sets else sets

      // Per-opcode allocation. Names come from reflection over the Instruction DU, so tag order
      // can't drift out of sync with a hand-written list.
      let opcodeNames = RT.Opcode.names
      let totalAlloc =
        Array.init 32 (fun i -> stats |> List.sumBy (fun s -> s.allocByOpcode[i]))
      let totalCount =
        Array.init 32 (fun i -> stats |> List.sumBy (fun s -> s.countByOpcode[i]))
      for i in 0..31 do
        if totalCount[i] > 0L then
          let name = if i < opcodeNames.Length then opcodeNames[i] else string i
          Telemetry.event
            $"opcode.{name}"
            [ "count", string totalCount[i]
              "allocBytes", string totalAlloc[i]
              "bytesPerOp", string (totalAlloc[i] / totalCount[i]) ]

      // Per-builtin allocation. Nearly all of what the process allocates happens inside builtin
      // bodies, not the interpreter around them.
      // Totals per builtin name, in the order each name first appears.
      let sumByName
        (counters :
          RT.InterpreterStats -> System.Collections.Generic.Dictionary<string, int64>)
        : List<string * int64> =
        stats
        |> Seq.collect counters
        |> Seq.groupBy (fun kv -> kv.Key)
        |> Seq.map (fun (name, kvs) -> (name, kvs |> Seq.sumBy (fun kv -> kv.Value)))
        |> List.ofSeq
      let callsByBuiltin = sumByName (fun s -> s.builtinCallsByName) |> Map.ofList
      sumByName (fun s -> s.builtinAlloc)
      |> List.sortByDescending snd
      |> List.truncate 20
      |> List.iter (fun (name, bytes) ->
        let calls = Map.tryFind name callsByBuiltin |> Option.defaultValue 0L
        Telemetry.event
          $"builtinAlloc.{name}"
          [ "bytes", string bytes
            "calls", string calls
            "bytesPerCall", string (if calls = 0L then 0L else bytes / calls) ])

      for i in 0 .. min (RT.ApplyStage.names.Length - 1) 31 do
        let total = stats |> List.sumBy (fun s -> s.allocByStage[i])
        let runs = stats |> List.sumBy (fun s -> s.countByStage[i])
        if total > 0L then
          Telemetry.event
            $"applyStage.{RT.ApplyStage.names[i]}"
            [ "bytes", string total
              "runs", string runs
              "bytesPerRun", string (if runs = 0L then 0L else total / runs) ]

      Telemetry.event
        "vm.stats"
        [ "vms", string (List.length stats)
          "instructions", string (stats |> List.sumBy (fun s -> s.instructionCount))
          "builtinCalls", string (stats |> List.sumBy (fun s -> s.builtinCallCount))
          "packageCalls", string (stats |> List.sumBy (fun s -> s.packageCallCount))
          "framePushes", string (stats |> List.sumBy (fun s -> s.framePushCount))
          "traitDispatches",
          string (stats |> List.sumBy (fun s -> s.traitDispatchCount))
          "traitDispatchMisses",
          string (stats |> List.sumBy (fun s -> s.traitDispatchMissCount))
          "registersAllocated",
          string (stats |> List.sumBy (fun s -> s.registersAllocated))
          "builtinBodyAlloc",
          string (stats |> List.sumBy (fun s -> s.builtinBodyAlloc))
          "tstSizeSum", string (stats |> List.sumBy (fun s -> s.tstSizeSum))
          "tstSizeMax",
          string (stats |> List.map (fun s -> s.tstSizeMax) |> List.fold max 0L) ]

    // Allocation per instruction, to separate "a Dval per operation" from "the async state machine
    // per operation". Process-total, so it costs one call at exit; GC counts come along because
    // collection pauses would show up as neither.
    if Telemetry.isEnabled () then
      Telemetry.event
        "gc.stats"
        [ "totalAllocatedBytes", string (System.GC.GetTotalAllocatedBytes(true))
          "gen0", string (System.GC.CollectionCount 0)
          "gen1", string (System.GC.CollectionCount 1)
          "gen2", string (System.GC.CollectionCount 2) ]

    Telemetry.timerSnapshot ()
    |> List.iter (fun (name, us) ->
      Telemetry.event name [ "us", string us; "ms", string (us / 1000L) ])

    Builtins.CliHost.Command.exitCode
      store
      (builtins.Force())
      cliPackageManager
      // A release binary carries its seed and brings the store up to itself on start.
      (EmbeddedResources.hasEmbeddedResource "data.db.br")
      (logError store)
      result


  with e ->
    // A store that cannot be used is an ENVIRONMENT, not a bug: a read-only mount, a store owned by
    // another user, a full disk. `LibDB.Sqlite` raises a `StoreConditionException` carrying a
    // sentence written for whoever ran the command, so all that is left is to print it.
    match Exception.findStoreCondition e with
    | Some s ->
      System.Console.Error.WriteLine $"error: {s.Message}"
      1
    | None ->

      let rec describe (depth : int) (ex : exn) : unit =
        let indent = String.replicate depth "  "
        System.Console.Error.WriteLine
          $"{indent}{ex.GetType().FullName}: {ex.Message}"
        match ex with
        | :? System.AggregateException as agg ->
          for inner in agg.InnerExceptions do
            describe (depth + 1) inner
        | _ ->
          if not (isNull ex.InnerException) then
            describe (depth + 1) ex.InnerException
        if depth = 0 && not (isNull ex.StackTrace) then
          System.Console.Error.WriteLine $"Stack trace:\n{ex.StackTrace}"
      System.Console.Error.WriteLine "internal error: Darklang CLI could not start:"
      describe 0 e
      1


#if DARK_STATIC_OPENSSL
/// Only in the statically linked musl build, which carries its own OpenSSL.
///
/// That OpenSSL reads the HOST's openssl.cnf, which was written for the host's
/// own OpenSSL build. Fedora's sets `config_diagnostics = 1` and a Red Hat-only
/// option, which upstream OpenSSL rejects; every TLS context then fails to be
/// created, and .NET's shim aborts the process on the first HTTPS call.
///
/// So unless the user names a config with OPENSSL_CONF, OpenSSL is told not to
/// load one: built-in defaults, as in an empty container. CA certificates don't
/// come from the config, so they are still found in /etc/ssl as before (or via
/// SSL_CERT_FILE / SSL_CERT_DIR). The config can only be skipped by the FIRST
/// OpenSSL init in the process, which is why this runs before anything else.
module private StaticOpenSsl =
  open System.Runtime.InteropServices

  // An `extern` compiles to a body that calls `failwith`, which Prelude bans.
  // Same shadow as HostKernel.
  let private failwith (s : string) : 'a = raise (Exception(s))

  // Bound at link time to the static libcrypto (DirectPInvoke in Cli.fsproj).
  [<DllImport("libcrypto", EntryPoint = "OPENSSL_init_crypto")>]
  extern int private initCrypto(uint64 opts, nativeint settings)

  let private noLoadConfig = 0x00000080UL
  // .NET passes this too: OpenSSL must not tear itself down at exit while the
  // runtime's threads may still use it, and the first init decides.
  let private noAtExit = 0x00080000UL

  let skipHostConfig () : unit =
    if isNull (Environment.GetEnvironmentVariable "OPENSSL_CONF") then
      initCrypto (noLoadConfig ||| noAtExit, 0n) |> ignore<int>
#endif


[<EntryPoint>]
let main (args : string[]) : int =
#if DARK_STATIC_OPENSSL
  StaticOpenSsl.skipHostConfig ()
#endif

  // Run on a thread we start, for its STACK SIZE, and not for concurrency.
  //
  // The interpreter recurses over nested types behind
  // `RuntimeHelpers.EnsureSufficientExecutionStack()`, which throws on how much stack is LEFT
  // rather than on how deep you already are, and on musl the runtime does not see the main
  // thread's real stack. Every command died at trivial depth on Alpine while glibc, macOS and arm
  // were green.
  //
  // Measured in Alpine: the main thread and a default-size thread both throw, while 8 MB and 16 MB
  // recurse 100,000 frames. `ulimit -s` is 8192 on BOTH platforms and 256 KB throws on both, so it
  // is neither the limit nor explicitness. It is that nothing sizes those two.
  //
  // `Scheduler.executeFunction` runs its loop on the CALLING thread, which is why sizing the
  // scheduler's own threads did not fix a plain `dark eval`. They still need their sizes, for
  // `serve` and for a worker group, so do not revert that.
  //
  // Threadpool threads are unsized, the runtime making them. No interpreter work runs on one today.
  let mutable exitCode = 1

  let thread =
    System.Threading.Thread(
      (fun () ->
        exitCode <-
          try
            match Array.toList args with
            | "--process-launch" :: program :: workerArgs ->
              LibExecution.HostProcess.launchOwnedProcess program workerArgs
            | [ "--write-compiler"; target ] ->
              EmbeddedResources.writeCompiler target
            | _ -> runCli (Store.forThisUser ()) args
          with e ->
            System.Console.Error.WriteLine
              $"internal error: Darklang CLI could not start: {e.Message}"
            1),
      LibExecution.HostEvents.threadStackBytes,
      IsBackground = false,
      Name = "dark-main"
    )

  thread.Start()
  thread.Join()
  exitCode
