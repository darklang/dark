/// One CLI command against a store: its boot flags, its host and the state its entry fn runs in.
/// The CLI's `main` runs one per process; a test runs many in its own process, one per instance
/// (`Libs.Instances`).
module Builtins.CliHost.Command

open System.Threading.Tasks

open Prelude

module RT = LibExecution.RuntimeTypes
module Dval = LibExecution.Dval
module PT = LibExecution.ProgramTypes
module Exe = LibExecution.Execution
module PackageRefs = LibExecution.PackageRefs

/// The arguments before a script and the script's own. `run` and `run-script` stop at the script:
/// everything after it is the script's.
let splitScript (args : string[]) : string[] * string[] =
  let split = Utils.ScriptArguments.split
  let globalOptions, command = split (Array.toList args)
  match command with
  | ("run" | "run-script" as name) :: rest ->
    let options, script = split rest
    List.toArray (globalOptions @ [ name ] @ options), List.toArray script
  | _ -> args, [||]


/// What a command line's boot flags ask for, and what the entry fn gets.
type Boot =
  {
    /// The entry fn's arguments: the command line without the boot flags, `--json` after the
    /// command and `--telemetry` first.
    args : List<string>
    /// `--branch <branch>`: a name, an id or an id prefix.
    branch : Option<string>
    /// `--trace` / `--no-trace`.
    trace : Option<bool>
    noSpread : bool
    noScheduler : bool
    noColor : bool
  }

/// The boot flags of <param args>, or the lines that refuse them. <param telemetry> is
/// `--telemetry`, which the CLI reads before anything else.
let boot (telemetry : bool) (args : string[]) : Result<Boot, List<string>> =
  let args, scriptTail = splitScript args

  // `--branch <branch>` / `--branch=<branch>`, a name, an id or an id prefix: pick the branch for
  // THIS process: names resolve as that branch sees them, so nothing is switched persistently. Both
  // spellings, because every other CLI takes either. A missing value is an ERROR, not a
  // fall-through to `current_branch`.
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

  match branchFlag, valueAfterTrace with
  | Some(Error(), _, _), _ ->
    Error
      [ "error: --branch needs a branch name or id"
        "  usage: dark --branch <branch> <command>   (or `--branch=<branch>`)" ]
  | _, Some v ->
    Error
      [ $"error: --trace takes no value ('{v}')"
        "  hint: `dark --trace <command>` records this one, `dark --no-trace <command>` does not,"
        "  and `dark traces record on` changes the setting itself." ]
  | _ when Array.contains "--trace" args && Array.contains "--no-trace" args ->
    Error [ "error: --trace and --no-trace ask for opposite things; pick one" ]
  | _ ->
    // Strip the boot flags so none of them reaches the entry-point fn as a positional
    // argument. `--branch` takes a value in its space form, so it goes by index and width;
    // the rest are bare and go by name. `--json` belongs to the command, so it moves after
    // it: `dark --json status` is `dark status --json`. `--telemetry` goes first, for
    // `executeCliCommand` to take.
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
    let telemetryFlag = if telemetry then [| "--telemetry" |] else [||]
    Ok
      { args = List.ofArray (Array.concat [ telemetryFlag; rest; json; scriptTail ])
        branch =
          match branchFlag with
          | Some(Ok name, _, _) -> Some name
          | _ -> None
        trace =
          if Array.contains "--trace" args then Some true
          elif Array.contains "--no-trace" args then Some false
          else None
        // `--no-spread`: no list op in this run spreads across cores (`LibExecution.Spread`), for
        // ruling spreading out of a bisect in one step.
        noSpread = Array.contains "--no-spread" args
        // `--no-scheduler`: run the entry fn as a plain unscheduled `execute` (see `execute`).
        noScheduler = Array.contains "--no-scheduler" args
        noColor = Array.contains "--no-color" args }


/// Which branch a command runs on: `--branch`, then the stored `current_branch`, with what to say
/// about it on stderr; or the lines that refuse it. The order lives in `LibDB.BranchSelection`,
/// where it has a test; this is where the outcome gets SAID. A name we don't have is created and
/// announced, because a typo would otherwise read as success; a foreign uuid or an ambiguous prefix
/// is refused, for the same reason.
let branch
  (store : Store)
  (flag : Option<string>)
  : Result<Option<PT.BranchId> * List<string>, List<string>> =
  match LibDB.BranchSelection.select store flag with
  | Error(LibDB.BranchSelection.AmbiguousPrefix prefix) ->
    Error
      [ $"error: '{prefix}' matches more than one branch; use more of the id, or its name" ]
  | Error(LibDB.BranchSelection.UnknownId id) ->
    Error
      [ $"error: no branch with id {id} in this store"
        "  hint: `dark branches` lists yours" ]
  | Ok selection ->
    let created =
      selection.created
      |> Option.map (fun name -> $"created branch '{name}'")
      |> Option.toList
    let gone =
      selection.goneStored
      |> Option.map (fun label ->
        $"current branch '{label}' is gone (archived or merged); now on main")
      |> Option.toList
    Ok(selection.branchId, created @ gone)


let protectedPaths = LibExecution.Host.protectedPathsOf

/// Make <param store>'s instance policy if it has none, and what to say about it on stderr.
let seedPolicy (store : Store) : List<string> =
  let paths = protectedPaths store
  try
    (LibDB.PolicyStore.seedInstanceIfMissing
      paths
      LibExecution.Permissions.Policy.defaultInstance
     |> List.map (fun note -> $"note: {note}"))
    @ (LibDB.PolicyStore.problem paths
       |> Option.map (fun problem -> $"warning: {problem}")
       |> Option.toList)
  with e ->
    let dir = System.IO.Path.Combine(store.runDir, "policy")
    [ $"warning: could not initialize {dir} ({e.Message}); host effects are denied this run" ]

/// The host a command on <param store> runs with.
let host
  (store : Store)
  (cliUnderTest : Option<string>)
  (audit : LibExecution.Host.Operation -> LibExecution.Host.Outcome -> unit)
  (environment : Map<string, string>)
  : LibExecution.Host.Config =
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

  { LibExecution.Host.withGuestOptIns
      requested
      (LibExecution.Host.Config.defaults (protectedPaths store)) with
      cliUnderTest = cliUnderTest |> Option.map System.IO.Path.GetFullPath
      registry = Some store.runDir
      audit = audit
      environment = environment }


let state
  (store : Store)
  (builtins : RT.Builtins)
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
    builtins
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
    | true, n when n >= 1 -> LibExecution.Host.withMaxConnectionsPerHost n host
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
  (builtins : RT.Builtins)
  (packageManager : RT.PackageManager)
  /// Where the command prints.
  (output : NonBlockingConsole.Output)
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
        { state store builtins packageManager host with
            branchId = branchId
            output = output })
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


/// A command's exit code, from what its entry fn returned. A runtime error is said through
/// <param say>, rendered by the CLI's own Dark code; <param releaseSeeded> is whether this binary
/// carries its seed.
let exitCode
  (store : Store)
  (builtins : RT.Builtins)
  (packageManager : RT.PackageManager)
  (releaseSeeded : bool)
  (say : string -> unit)
  (result : RT.ExecutionResult)
  : int =
  // Exit codes are bounded; narrow safely rather than letting an out-of-Int32 result throw.
  let bigIntToExitCode (i : RT.DarkBigInt) : int =
    match RT.DarkBigInt.toInt32 i with
    | Some n -> n
    | None ->
      say
        $"internal error: main function returned a BigInt outside exit-code range: {RT.DarkBigInt.toBigInt i}"
      1

  match result with
  | Error(rte, callStack) ->
    // Error formatting uses trusted Darklang functions shipped with the CLI.
    let state =
      state
        store
        builtins
        packageManager
        (LibExecution.Host.Config.defaults (protectedPaths store))
      |> Exe.setInstancePolicy LibExecution.Permissions.Policy.allowAll

    let errorCallStackStr () =
      LibExecution.HostEvents.runHere (fun () ->
        LibExecution.Execution.callStackString state callStack)

    match rte with
    // A condition is a refusal with the sentence that resolves it: print that and nothing else,
    // with no header calling it a runtime error and no call stack under it.
    | RT.RuntimeError.Condition message -> say $"error: {message}"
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
            RT.DBool releaseSeeded ]
      match
        LibExecution.HostEvents.runHere (fun () ->
          Exe.executeFunction state uncaughtError [] args)
      with
      | Ok(RT.DString s) -> say s

      | Ok otherVal ->
        let rte = Exe.runtimeErrorDebugString rte
        let otherVal = Dval.toDebugString otherVal
        say
          $"internal error: Encountered a Runtime Error, stringified it, but somehow a non-string was returned.\nRuntime Error: {rte}\n'Stringified':\n{otherVal}\n{errorCallStackStr ()}"

      | Error(newErr, _) ->
        let rte = Exe.runtimeErrorDebugString rte
        let newErr = Exe.runtimeErrorDebugString newErr
        say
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
        builtins
        packageManager
        (LibExecution.Host.Config.defaults (protectedPaths store))
      |> Exe.setInstancePolicy LibExecution.Permissions.Policy.allowAll
    let output =
      LibExecution.HostEvents.runHere (fun () -> Exe.dvalToRepr state dval)
    say $"internal error: main function must return an int (returned {output})"
    1
