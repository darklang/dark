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
let private builtinsOf =
  Store.Slot(fun store ->
    let shipped = Builtins.CliHost.Libs.Cli.builtinsToUse store
    if runsPackageTests (System.Environment.GetCommandLineArgs()) then
      LibExecution.Builtin.combine
        [ shipped; Builtins.Matter.Builtin.testBuiltins () ]
        []
    else
      shipped)



let state
  (store : Store)
  (packageManager : RT.PackageManager)
  (host : LibExecution.Host.Config)
  =
  let notify
    (_state : RT.ExecutionState)
    (_vm : RT.VMState)
    (_msg : string)
    (_metadata : Metadata)
    =
    ()

  let sendException
    (_ : RT.ExecutionState)
    (_ : RT.VMState)
    (metadata : Metadata)
    (exn : exn)
    =
    // A store condition already carries a sentence written for whoever ran the command, and
    // `printException` buries it under a stack trace. The exception still surfaces as a runtime
    // error, which prints that sentence once.
    match exn with
    | :? Exception.StoreConditionException -> ()
    | _ -> printException "internal error" metadata exn

  Exe.createState
    store
    (builtinsOf.Get store)
    packageManager
    Exe.noTracing
    sendException
    notify
    host




/// The store's startup settings, read in one query (each `Config.get` is a round trip of about
/// 8 KB, and the allocation gate counts startup): the scheduler's workers, policy and store poll
/// and the HTTP client's connection cap, which this process keeps, and the per-run settings
/// (`LibDB.RunSettings`), which each later run reads again.
/// Empty when the store cannot answer. All are `dark config set`; no environment variable
/// shadows any of them.
let private startupSettings (store : Store) : Map<string, string> =
  try
    LibDB.Config.getMany
      store
      ([ "exec.workers"
         "exec.policy"
         "exec.storePollMs"
         "http.maxConnectionsPerHost" ]
       @ LibDB.RunSettings.keys)
  with _ ->
    Map.empty

/// The guest HTTP client with the store's `http.maxConnectionsPerHost`, if it has one: higher for
/// a big fan-out, lower to be polite to one host.
let private hostFrom
  (settings : Map<string, string>)
  (host : LibExecution.Host.Config)
  : LibExecution.Host.Config =
  match Map.tryFind "http.maxConnectionsPerHost" settings with
  | Some v ->
    match System.Int32.TryParse v with
    | true, n when n >= 1 ->
      { host with
          guestHttp =
            LibExecution.HostHttp.profileOf
              { host.guestHttp.config with maxConnectionsPerHost = n } }
    | _ -> host
  | None -> host

/// The scheduler's settings for this process, from the store's `exec.*`. Workers never go below
/// one, and a store poll under 10 ms is ignored, because a busy loop on a timer is not a setting
/// anyone means (`config set` refuses one too).
let private execFrom
  (settings : Map<string, string>)
  (defaults : RT.ExecSettings)
  : RT.ExecSettings =
  let atLeast (least : int) (key : string) (otherwise : int) : int =
    match Map.tryFind key settings with
    | Some v ->
      match System.Int32.TryParse v with
      | true, n when n >= least -> n
      | _ -> otherwise
    | None -> otherwise
  { defaults with
      workers = atLeast 1 "exec.workers" defaults.workers
      storePollMs = atLeast 10 "exec.storePollMs" defaults.storePollMs }

/// The scheduling policy, an expert setting: `exec.policy` names a Dark function
/// (`Darklang.LanguageTools.Exec.Policy.youngestFirst`, say) that is asked which runnable process to
/// step next whenever there is a choice; unset, the scheduler round-robins in F# and never
/// asks. A name that does not resolve is said and ignored.
let private policyFrom
  (settings : Map<string, string>)
  (state : RT.ExecutionState)
  : LibExecution.Scheduler.Policy =
  let named = Map.tryFind "exec.policy" settings |> Option.defaultValue ""
  if named = "" then
    LibExecution.Scheduler.RoundRobin
  else
    match LibDB.PackageManager.resolveFnRef state.store named with
    | Some fn ->
      LibExecution.Scheduler.Chooser(Builtins.Language.Libs.Exec.chooserFor state fn)
    | None ->
      System.Console.Error.WriteLine(
        Builtins.Language.Libs.Exec.policyComplaint
          named
          "did not resolve to a function"
      )
      LibExecution.Scheduler.RoundRobin

let execute
  (store : Store)
  (packageManager : RT.PackageManager)
  (host : LibExecution.Host.Config)
  /// `--trace` / `--no-trace`, if this run was given one.
  (traceFlag : Option<bool>)
  /// The branch this run starts on.
  (branchId : PT.BranchId)
  /// `--no-spread`.
  (noSpread : bool)
  /// `--test-worker <hash>`: the package test runner's worker fn (`LibDB.TestProcess`).
  (testWorker : Option<string>)
  /// `--no-scheduler`.
  (noScheduler : bool)
  (args : List<string>)
  : Task<RT.ExecutionResult> =
  task {
    // The branch is resolved from the flag or the config before this runs; handing it to the
    // execution state is what makes everything underneath -- including the pretty printers, which
    // turn hashes back into names -- answer for this run's branch rather than for main.
    let state =
      Telemetry.time "cli.buildState" [] (fun () ->
        { state store packageManager host with branchId = branchId })
    // Bundled Darklang functions, for package-approval checks.
    let bundled = LibDB.ProgramTypes.Fn.ownedBy store "Darklang"
    let state =
      // CLI control code is trusted; guest `run`/`eval` create restricted states.
      { Exe.setInstancePolicy LibExecution.Permissions.Policy.allowAll state with
          // CLI control code may manage the instance policy.
          canManagePolicies = true
          isBundledPackageFn = fun (RT.Hash h) -> bundled h
          // What a list op asks before spreading a package fn across cores (`LibExecution.Spread`).
          fnPurity =
            LibDB.PackagePermissions.purity
              (LibDB.PackagePermissions.Load.fromStore store)
              state.fns.builtIn
              state.spread.counts }
    let settings = startupSettings store
    let fnName =
      match testWorker with
      | None -> RT.FQFnName.fqPackage (PackageRefs.Fn.Cli.executeCliCommand ())
      | Some hash ->
        if bundled hash then
          RT.FQFnName.fqPackage hash
        else
          invalidOp $"Not a bundled fn: {hash}"
    let args =
      args |> List.map RT.DString |> Dval.list RT.KTString |> NEList.singleton
    let state =
      { state with traceCaps = { state.traceCaps with record = traceFlag } }
    // The CLI's top level is a process: the scheduler runs on this thread until it finishes,
    // stepping whatever else gets spawned meanwhile (a script under `eval`, an `apps` daemon).
    // `--no-scheduler` is a bisect switch back to a plain run, for finding out whether an
    // oddity is the scheduler's; not a setting, not documented for users.
    if noScheduler then
      let! result = Exe.executeFunction state fnName [] args
      return result
    else
      // How many spreads ran and how many fell back, as a telemetry event at exit: the way to
      // tell a run that spread from one that matched serial without spreading.
      if Telemetry.isEnabled () then
        let counted = state.spread.counts.Get
        System.AppDomain.CurrentDomain.ProcessExit.Add(fun _ ->
          Telemetry.event
            "spread"
            [ "spreads", string (counted RT.SpreadCount.Spreads)
              "fallbacks", string (counted RT.SpreadCount.Fallbacks)
              "predictedPure", string (counted RT.SpreadCount.PredictedPure)
              "predictedImpure", string (counted RT.SpreadCount.PredictedImpure)
              "predictedUnknown", string (counted RT.SpreadCount.PredictedUnknown)
              "predictionFailures",
              string (counted RT.SpreadCount.PredictionFailures)
              "noChunks", string (counted RT.SpreadCount.NoChunks) ])
      // `--no-spread` wins over the store, for this run and every later one in this process
      let flagged (settings : Map<string, string>) =
        if noSpread then Map.add "exec.spread" "off" settings else settings
      let state =
        { state with
            exec = execFrom settings state.exec
            host =
              { hostFrom settings state.host with
                  // the store-change source for the scheduler's poll: `LibDB.Caching.storeVersion`,
                  // which also drops the package caches when another process wrote
                  storeVersion = Some(fun () -> LibDB.Caching.storeVersion store)
                  settings = Some(fun () -> flagged (LibDB.RunSettings.read store)) } }
      let state = LibDB.RunSettings.apply (flagged settings) state
      return
        LibExecution.Scheduler.executeFunction
          (policyFrom settings state)
          state
          fnName
          []
          args
  }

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
          if LibDB.Traces.Foreground.active () then stopChildrenPolitely ()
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
let private splitScript (args : string[]) : string[] * string[] =
  let split = Builtins.CliHost.Utils.ScriptArguments.split
  let globalOptions, command = split (Array.toList args)
  match command with
  | ("run" | "run-script" as name) :: rest ->
    let options, script = split rest
    List.toArray (globalOptions @ [ name ] @ options), List.toArray script
  | _ -> args, [||]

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

    let bootWords, _ = splitScript args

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

    // The policy belongs to the INSTANCE (see `ProtectedPaths.forInstance`), which is what the
    // rundir is; for an ordinary install that is `~/.darklang`, so this is the same file it always
    // was. The package store is protected from scoped guest file operations too.
    let protectedPaths =
      LibExecution.HostSecurity.ProtectedPaths.forInstance
        (System.IO.Path.Combine(store.runDir, "policy"))
        (Some store.path)

    try
      LibDB.PolicyStore.seedInstanceIfMissing
        protectedPaths
        LibExecution.Permissions.Policy.defaultInstance
      |> List.iter (eprintfn "note: %s")
      LibDB.PolicyStore.problem protectedPaths
      |> Option.iter (eprintfn "warning: %s")
    with e ->
      eprintfn
        "warning: could not initialize %s (%s); host effects are denied this run"
        (System.IO.Path.Combine(store.runDir, "policy"))
        e.Message

    use _interrupt = installSuspendOnInterrupt store
    let shortTitle, title = processTitle (List.ofArray args)
    LibExecution.HostProcess.setProcessTitle shortTitle title
    let commandLine = "dark " + String.concat " " args

    // Loopback for guest HTTP, off unless asked for BY NAME. The guest default blocks loopback,
    // RFC-1918, link-local and cloud-metadata as an SSRF guard, and a developer pointing the CLI
    // at a server on this machine needs the first of those and nothing else; `devLoopbackConfig`
    // widens exactly that one range and says why there.
    //
    // Deliberately NOT read from the instance policy, which can already express
    // `http LOCALHOST *`. A policy may also say `all`, and guest code includes `darklang serve`
    // handlers and package initialisation, so honouring the policy here would let a broad grant
    // switch the guard off.
    //
    // Anything other than `on` leaves it off: an unreadable opt-in has not happened.
    // `http.private` is the same shape, one range wider. Both are read when a request aims at
    // their range, so turning one on or off reaches this process without a restart.
    let requested (key : string) : bool =
      let stored =
        try
          LibDB.Config.get store key
        with _ ->
          None
      match stored with
      | Some v -> v.Trim().ToLower() = "on"
      | None -> false

    let whenOn
      (key : string)
      (w : LibExecution.HostHttp.Widening)
      : LibExecution.HostHttp.Widening =
      { ip = fun ip -> w.ip ip && requested key
        host = fun host -> w.host host && requested key }

    let guestHttp =
      LibExecution.HostHttp.profileOf (
        LibExecution.HostHttp.guestConfigWidenedBy
          [ whenOn "http.loopback" LibExecution.HostHttp.loopbackWidening
            whenOn "http.private" LibExecution.HostHttp.privateNetworkWidening ]
      )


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

    // After the grow, never before: see the comment on `builtinsOf`. Forced explicitly so its cost
    // lands in a span of its own rather than inside `cli.execute`.
    Telemetry.time "cli.builtinsInit" [] (fun () ->
      (builtinsOf.Get store).fns.Count |> ignore<int>)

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
            state
              store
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

    // `--branch <branch>` / `--branch=<branch>`, a name, an id or an id prefix: pick the branch for
    // THIS process: names resolve as that branch sees them, so nothing is switched persistently. Both spellings, because every other CLI takes
    // either. A missing value is an ERROR, not a fall-through to `current_branch`.
    let args, scriptTail = splitScript args

    let branchFlag =
      args
      |> Array.mapi (fun i a -> (i, a))
      |> Array.tryPick (fun (i, a) ->
        if a = "--branch" then
          // The next token, unless it's another flag: `--branch --json status` must
          // not create a branch NAMED `--json`.
          if i + 1 < args.Length && not (args[i + 1].StartsWith "-") then
            Some(Ok(args[i + 1]), i, 2)
          else
            Some(Error(), i, 1)
        elif a.StartsWith "--branch=" then
          let v = a.Substring "--branch=".Length
          if v <> "" then Some(Ok v, i, 1) else Some(Error(), i, 1)
        else
          None)

    match branchFlag with
    | Some(Error(), _, _) ->
      System.Console.Error.WriteLine "error: --branch needs a branch name or id"
      System.Console.Error.WriteLine
        "  usage: dark --branch <branch> <command>   (or `--branch=<branch>`)"
      exit 1
    | _ -> ()

    // `--trace` / `--no-trace`: whether THIS run is recorded, whatever the store and the
    // environment say, and touching nothing persistent. Recording is a yes or no, so these are
    // bare flags rather than `--trace <value>`; a value is refused by name, because
    // `--trace on run thing.dark` would otherwise try to run a command called `on`.
    let valueAfterTrace =
      args
      |> Array.mapi (fun i a -> (i, a))
      |> Array.tryPick (fun (i, a) ->
        if a.StartsWith "--trace=" then
          Some(a.Substring "--trace=".Length)
        elif a = "--trace" && i + 1 < args.Length then
          match args[i + 1] with
          | "on"
          | "off"
          | "io"
          | "complete"
          | "all"
          | "none" -> Some args[i + 1]
          | _ -> None
        else
          None)

    match valueAfterTrace with
    | Some v ->
      System.Console.Error.WriteLine $"error: --trace takes no value ('{v}')"
      System.Console.Error.WriteLine
        "  hint: `dark --trace <command>` records this one, `dark --no-trace <command>` does not,"
      System.Console.Error.WriteLine
        "  and `dark traces record on` changes the setting itself."
      exit 1
    | None -> ()

    if Array.contains "--trace" args && Array.contains "--no-trace" args then
      System.Console.Error.WriteLine
        "error: --trace and --no-trace ask for opposite things; pick one"
      exit 1

    let traceFlag =
      if Array.contains "--trace" args then Some true
      elif Array.contains "--no-trace" args then Some false
      else None

    // `--no-spread`: no list op in this run spreads across cores (`LibExecution.Spread`), for
    // ruling spreading out of a bisect in one step.
    let noSpread = Array.contains "--no-spread" args

    // `--no-scheduler`: run the entry fn as a plain unscheduled `execute` (see `execute`).
    let noScheduler = Array.contains "--no-scheduler" args

    // Which branch this process runs on: `--branch`, then the stored `current_branch`. The order
    // lives in `LibDB.BranchSelection`, where it has a test; this is where the outcome gets SAID. A
    // name we don't have is created and announced, because a typo would otherwise read as success;
    // a foreign uuid or an ambiguous prefix is refused, for the same reason.
    let flagName =
      match branchFlag with
      | Some(Ok name, _, _) -> Some name
      | _ -> None

    let branchId =
      match LibDB.BranchSelection.select store flagName with
      | Error(LibDB.BranchSelection.AmbiguousPrefix prefix) ->
        System.Console.Error.WriteLine
          $"error: '{prefix}' matches more than one branch; use more of the id, or its name"
        exit 1
      | Error(LibDB.BranchSelection.UnknownId id) ->
        System.Console.Error.WriteLine $"error: no branch with id {id} in this store"
        System.Console.Error.WriteLine "  hint: `dark branches` lists yours"
        exit 1
      | Ok selection ->
        selection.created
        |> Option.iter (fun name ->
          System.Console.Error.WriteLine $"created branch '{name}'")
        selection.goneStored
        |> Option.iter (fun label ->
          System.Console.Error.WriteLine
            $"current branch '{label}' is gone (archived or merged); now on main")
        selection.branchId

    // `--no-color` becomes `NO_COLOR`. Set before the console's first write, which is when it
    // reads `NO_COLOR`.
    if Array.contains "--no-color" args then
      System.Environment.SetEnvironmentVariable("NO_COLOR", "1")

    // Strip the boot flags so none of them reaches the entry-point fn as a positional
    // argument. `--branch` takes a value in its space form, so it goes by index and width;
    // the rest are bare and go by name. `--json` belongs to the command, so it moves after
    // it: `dark --json status` is `dark status --json`. `--telemetry` goes first, for
    // `executeCliCommand` to take.
    let args =
      let withoutBranch =
        match branchFlag with
        | Some(_, i, width) ->
          Array.append
            (Array.sub args 0 i)
            (Array.sub args (i + width) (args.Length - i - width))
        | None -> args
      let rest =
        withoutBranch
        |> Array.filter (fun a ->
          a <> "--trace"
          && a <> "--no-trace"
          && a <> "--no-spread"
          && a <> "--no-scheduler"
          && a <> "--no-input"
          && a <> "--no-color"
          && a <> "--telemetry"
          && a <> "--json")
      let json = if Array.contains "--json" args then [| "--json" |] else [||]
      let telemetry = if telemetryEnabled then [| "--telemetry" |] else [||]
      Array.concat [ telemetry; rest; json; scriptTail ]

    // Listed for `dark ps` from any shell, once the branch is known; the file goes when this
    // process does. The branch is its name where one was given, else the stored id, else main.
    LibExecution.HostRegistry.register
      store.runDir
      title
      commandLine
      (match flagName, branchId with
       | Some name, _ -> name
       | None, Some id -> string id
       | None, None -> "")

    let profileStarted = System.DateTime.UtcNow
    if profiling then LibExecution.Profiler.start ()

    let result =
      Telemetry.time "cli.execute" [] (fun () ->
        LibExecution.HostEvents.runHere (fun () ->
          execute
            store
            cliPackageManager
            { LibExecution.Host.Config.defaults protectedPaths with
                guestHttp = guestHttp
                cliUnderTest =
                  cliUnderTest |> Option.map System.IO.Path.GetFullPath
                registry = Some store.runDir
                // record host-operation decisions at the boundary
                audit = auditLog store }
            traceFlag
            (branchId |> Option.defaultValue PT.BranchId.Main)
            noSpread
            testWorker
            noScheduler
            (Array.toList args)))

    Telemetry.time "cli.consoleWait" [] NonBlockingConsole.wait

    if profiling then
      let slices = LibExecution.Profiler.finish ()
      // The summary is written by trusted Darklang functions shipped with the CLI.
      let state =
        state
          store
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

    // Exit codes are bounded; narrow safely rather than letting an out-of-Int32 result throw.
    let bigIntToExitCode (i : RT.DarkBigInt) : int =
      match RT.DarkBigInt.toInt32 i with
      | Some n -> n
      | None ->
        logError
          store
          $"internal error: main function returned a BigInt outside exit-code range: {RT.DarkBigInt.toBigInt i}"
        1

    match result with
    | Error(rte, callStack) ->
      // Error formatting uses trusted Darklang functions shipped with the CLI.
      let state =
        state
          store
          cliPackageManager
          (LibExecution.Host.Config.defaults protectedPaths)
        |> Exe.setInstancePolicy LibExecution.Permissions.Policy.allowAll

      let errorCallStackStr () =
        LibExecution.HostEvents.runHere (fun () ->
          LibExecution.Execution.callStackString state callStack)

      match rte with
      // A condition is a refusal with the sentence that resolves it: print that and nothing else,
      // with no header calling it a runtime error and no call stack under it.
      | RT.RuntimeError.Condition message -> logError store $"error: {message}"
      | _ ->
        let uncaughtError =
          RT.FQFnName.fqPackage (PackageRefs.Fn.Cli.Startup.uncaughtError ())
        let frames =
          callStack
          |> List.map LibExecution.RuntimeTypesToDarkTypes.ExecutionPoint.toDT
          |> Dval.list (
            LibExecution.RuntimeTypesToDarkTypes.ExecutionPoint.knownType ()
          )
        let args =
          NEList.ofList
            (RT.DUuid state.branchId.Guid)
            [ LibExecution.RuntimeTypesToDarkTypes.RuntimeError.toDT rte
              frames
              // A release binary carries its seed and brings the store up to itself on start.
              RT.DBool(EmbeddedResources.hasEmbeddedResource "data.db.br") ]
        match
          LibExecution.HostEvents.runHere (fun () ->
            Exe.executeFunction state uncaughtError [] args)
        with
        | Ok(RT.DString s) -> logError store s

        | Ok otherVal ->
          let rte = Exe.runtimeErrorDebugString rte
          let otherVal = Dval.toDebugString otherVal
          logError
            store
            $"internal error: Encountered a Runtime Error, stringified it, but somehow a non-string was returned.\nRuntime Error: {rte}\n'Stringified':\n{otherVal}\n{errorCallStackStr ()}"

        | Error(newErr, _) ->
          let rte = Exe.runtimeErrorDebugString rte
          let newErr = Exe.runtimeErrorDebugString newErr
          logError
            store
            $"internal error: Encountered a Runtime Error, tried to stringify it, and then _that_ failed.\nOriginal Error: {rte}\n{errorCallStackStr ()}\n\nError encountered when trying to stringify:\n{newErr}"

      1
    | Ok(RT.DUInt8 i) -> int i
    | Ok(RT.DInt64 i) -> bigIntToExitCode (RT.DarkBigInt.Finite i)
    | Ok(RT.DBigInt i) -> bigIntToExitCode i
    | Ok dval ->
      // Result formatting uses trusted Darklang functions shipped with the CLI.
      let state =
        state
          store
          cliPackageManager
          (LibExecution.Host.Config.defaults protectedPaths)
        |> Exe.setInstancePolicy LibExecution.Permissions.Policy.allowAll
      let output =
        LibExecution.HostEvents.runHere (fun () -> Exe.dvalToRepr state dval)
      logError
        store
        $"internal error: main function must return an int (returned {output})"
      1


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
