/// The CLI cases that reach past what a command prints -- the recorder's settings and limits,
/// the trace tables, the host's policy and process registry -- plus the single composition
/// point for all three CLI integration suites: `tests` below is the one list the runner sees.
/// Its in-process cases run one at a time, in an order that is deliberate (the slow sweeps run
/// last); the cases on CLI instances run beside the rest of the suite.
///
/// What a person sees at a shell from `eval`, `run` and `traces` is tested in Dark, in
/// `packages/darklang/tests/cli/evalAndRun.dark` and `traces.dark`.
module Tests.CliTraces

open Expecto
open System.Threading.Tasks

open Prelude
open Fumble
open LibDB.Sqlite

module RT = LibExecution.RuntimeTypes
module Traces = LibDB.Traces
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module Exe = LibExecution.Execution
module P = LibExecution.Permissions

open TestUtils.TestUtils

open Tests.CliTestHarness

module PT = LibExecution.ProgramTypes

/// A bottom-up `mkdir -p` must not name an existing common ancestor of its
/// target and the protected policy directory.
let private testMkdirRecursiveUnderPolicyAncestor =
  cliTest "mkdir -p under an ancestor of the policy directory" (fun state ->
    task {
      let root =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-mkdirp-test-{System.Guid.NewGuid()}"
        )
      let policy = System.IO.Path.Combine(root, "policy")
      let target = System.IO.Path.Combine(root, "work", "a", "b")
      System.IO.Directory.CreateDirectory root |> ignore<System.IO.DirectoryInfo>
      let state = withPolicyDirectory policy state
      let found =
        LibDB.ProgramTypes.Fn.find
          store
          PT.BranchId.Main
          { owner = "Darklang"
            modules = [ "Stdlib"; "Cli"; "Dir" ]
            name = "createRecursive" }
      let hash =
        match found with
        | Some(PT.Hash h) -> h
        | None -> Tests.failtestf "Stdlib.Cli.Dir.createRecursive not found"
      let createRecursive () =
        Exe.executeFunction
          (executionState state)
          (RT.FQFnName.fqPackage hash)
          []
          (NEList.singleton (RT.DString target))
      let expectOk (label : string) (result : RT.ExecutionResult) =
        match result with
        | Ok(RT.DEnum(_, _, _, "Ok", _)) -> ()
        | other -> Tests.failtestf "%s: expected Ok, got %A" label other
      try
        let! first = createRecursive ()
        expectOk "mkdir -p of missing levels beside the policy directory" first
        Expect.isTrue
          (System.IO.Directory.Exists target)
          "missing levels were created"
        let! again = createRecursive ()
        expectOk "mkdir -p on an existing directory" again
      finally
        if System.IO.Directory.Exists root then
          System.IO.Directory.Delete(root, true)
    })

// ─── Trace store ──────────────────────────────────────────────────────────

/// Recording, end to end: what `off` and `on` actually store.
///
/// Sequenced and restored, because the setting is process-global.
let private testRecordingSettings =
  testSequenced
  <| testTask "recording off stores nothing, and on stores the run and its calls" {
    do!
      withState (fun state ->
        task {
          let rows (tid : string) : Task<int> =
            task {
              let n =
                Sql.query
                  store
                  "SELECT COUNT(*) AS n FROM trace_fn_calls WHERE trace_id = @t"
                |> Sql.parameters [ "t", Sql.string tid ]
                |> Sql.executeRow (fun read -> read.int "n")
              return n
            }

          // A run with one impure call in it, with recording off and then on.
          let run () =
            runCli state [ "eval"; "Stdlib.printLine(\"x\")" ]
            |> Task.map ignore<string>

          try
            // `off`: no row at all.
            LibDB.Config.set store "trace.record" "off"
            let! _ = runCli state [ "traces"; "delete"; "--all"; "--yes" ]
            do! run ()
            let afterOff, _ = Traces.list store 10L
            Expect.isEmpty afterOff "off records nothing"

            // `on`: the row with its input and its answer, plus the impure call.
            LibDB.Config.set store "trace.record" "on"
            let! _ = runCli state [ "traces"; "delete"; "--all"; "--yes" ]
            do! run ()
            let afterOn, _ = Traces.list store 10L
            match afterOn with
            | [ (only : Traces.Trace) ] ->
              Expect.isSome only.result "on records what the run answered"
              let! n = rows (string only.id)
              Expect.equal n 1 "on records the one impure call"
              let logged =
                Sql.query
                  store
                  "SELECT fn_hash, kind, parent_call_id, ord FROM trace_fn_calls
                   WHERE trace_id = @t"
                |> Sql.parameters [ "t", Sql.string (string only.id) ]
                |> Sql.executeRow (fun read ->
                  read.string "fn_hash",
                  read.string "kind",
                  read.stringOrNone "parent_call_id",
                  read.int64 "ord")
              let (name, kind, parent, ord) = logged
              Expect.equal
                name
                "consoleWrite"
                "and it is the call that had the effect"
              // The log is a sequence, not a tree: every row is flat and has an ordinal.
              Expect.equal kind "builtin" "every logged call is a builtin"
              Expect.isNone parent "nothing is nested"
              Expect.equal ord 0L "and it is the first effect of its process"
            | other ->
              failtest
                $"expected one run with recording on, got {List.length other}"
          finally
            LibDB.Config.set store "trace.record" "off"
        })
  }


/// `ps show` names a pid in its own usage line, and a one-shot `ps` prints pids rather than ids
/// a person can use, so a pid from the machine table has to be something `show` takes.
let private testPsShowTakesAPid =
  cliTest "ps show takes a pid from the machine table" (fun state ->
    task {
      let dir =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-ps-show-{System.Guid.NewGuid()}"
        )
      System.IO.Directory.CreateDirectory dir |> ignore<System.IO.DirectoryInfo>
      let state =
        let exe = executionState state
        InProcess { exe with host = { exe.host with registry = Some dir } }
      try
        let command = "dark serve Demo.router --port 9095 --live"
        LibExecution.HostRegistry.register dir "dark serve :9095" command "main"
        let pid = string System.Environment.ProcessId
        let! (out, status) = runCliWithStatus state [ "ps"; "show"; pid ]
        Expect.equal status 0 $"a registered pid is shown: {out}"
        Expect.stringContains out command "with its whole command line"
        let! (_out, missing) = runCliWithStatus state [ "ps"; "show"; "999999" ]
        Expect.equal missing 1 "a pid nothing has is still a refusal"
      finally
        System.IO.Directory.Delete(dir, true)
    })

/// What is typed for a trace id is matched as text. A quote used to end the SQL string the id
/// was spliced into, so the command died with an SQLite syntax error; `%` and `_` would match
/// any id if they were read as wildcards, and with one run in the store that would pin it.
let private testTracesIdPrefixIsPlainText =
  cliTestWithFreshTraces
    "a quote or a wildcard in a trace id is just text"
    (fun state ->
      task {
        let! _ = runCli state [ "eval"; "1 + 2" ]
        for typed in [ "a'b"; "'"; "%"; "_" ] do
          let! out = runCli state [ "traces"; "pin"; typed ]
          Expect.stringContains
            out
            $"no trace whose id starts with {typed}"
            $"{typed} is refused by name"
      })


/// Replaying a recorded run with unchanged code gives back what the run answered, and a run that
/// failed fails again. An effect answered from the wrong log entry, or a builtin marked pure
/// that is not, shows up as an answer that differs.
let private testReplayGivesBackTheRecordedAnswer =
  cliTestWithFreshTraces
    "replaying a recorded run gives back the answer it recorded"
    (fun state ->
      task {
        let file =
          System.IO.Path.Combine(
            System.IO.Path.GetTempPath(),
            $"dark-replay-{System.Guid.NewGuid()}"
          )
        // A local origin that answers every request with something new, so a replay that
        // made the request again, or served the wrong answer, gives back a different body.
        let port =
          let probe =
            new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
          probe.Start()
          let port = (probe.LocalEndpoint :?> System.Net.IPEndPoint).Port
          probe.Stop()
          port
        let origin = new System.Net.HttpListener()
        origin.Prefixes.Add $"http://127.0.0.1:{port}/"
        origin.Start()
        let answering =
          task {
            try
              while origin.IsListening do
                let! ctx = origin.GetContextAsync()
                let body = UTF8.toBytes (string (System.Guid.NewGuid()))
                ctx.Response.ContentLength64 <- int64 body.Length
                do! ctx.Response.OutputStream.WriteAsync(body, 0, body.Length)
                ctx.Response.Close()
            with _ ->
              ()
          }
        // the guest HTTP guard refuses loopback; opened for these runs, as `http.loopback` does
        let state =
          let exe = executionState state
          InProcess
            { exe with
                host =
                  { exe.host with
                      guestHttp =
                        LibExecution.HostHttp.profileOf
                          LibExecution.HostHttp.devLoopbackConfig } }
        let url = $"http://127.0.0.1:{port}/fresh"
        let runs =
          [ "Stdlib.printLine(\"x\")"
            "Stdlib.DateTime.now()"
            "(Stdlib.Uuid.generate(), Stdlib.Uuid.generate())"
            "Stdlib.List.map(Stdlib.List.range(1, 20), fun _ -> Stdlib.Uuid.generate())"
            $"let _ = Stdlib.Cli.File.writeText(\"{file}\", Stdlib.display(Stdlib.Uuid.generate()))\nStdlib.Cli.File.readText(\"{file}\")"
            "Stdlib.Cli.Process.run(\"/usr/bin/date\", [ \"+%N\" ])"
            "Stdlib.Exec.await(Stdlib.Exec.spawn(fun () -> Stdlib.Uuid.generate()))"
            "Stdlib.List.map([ 1, 0 ], fun d -> 10 / d)"
            $"Stdlib.HttpClient.get(\"{url}\", []) |> Stdlib.Result.map(fun r -> Stdlib.Base16.encode(r.body))" ]
        let! _ =
          runCli
            state
            [ "permissions"
              "allow"
              $"file read+write {file}; process /usr/bin/date; http GET {url}" ]
        let printed = System.Collections.Generic.List<string>()
        try
          for code in runs do
            let! out = runCli state [ "eval"; code ]
            printed.Add out
        finally
          System.IO.File.Delete file
          origin.Stop()
          answering.Wait()
        let recorded, _ = Traces.list store 50L
        Expect.equal
          (List.length recorded)
          (List.length runs)
          "every run is recorded once"
        Expect.equal
          (recorded
           |> List.filter (fun run -> Option.isNone run.result)
           |> List.length)
          1
          "only the division by zero fails"
        let exeState = executionState state
        for run in recorded do
          let tracer =
            LibDB.Tracing.createViewTracer
              (Traces.viewLog store run.id)
              (System.Collections.Generic.Dictionary())
              (System.Collections.Generic.Dictionary())
              (System.Collections.Generic.Dictionary())
              []
              true
          let! replayed =
            Builtins.CliHost.Libs.Cli.replayRun
              exeState
              exeState.access
              PT.BranchId.Main
              run
              tracer
          // A replay that runs out of recorded answers serves the last one again. Every uuid
          // these runs made is distinct, so an answer that passes was not served that way.
          let uuids =
            let seen = System.Collections.Generic.List<System.Guid>()
            run.result
            |> Option.iter (fun answer ->
              answer
              |> RT.Dval.rewriteWith (fun dv ->
                match dv with
                | RT.DUuid id ->
                  seen.Add id
                  None
                | _ -> None)
              |> ignore<RT.Dval>)
            List.ofSeq seen
          Expect.equal
            (List.distinct uuids)
            uuids
            $"{run.entry}: every uuid it made is its own"
          match run.result, replayed with
          | Some(RT.DEnum(_, _, _, "Error", _) as answer), _ ->
            failtestf
              "the request itself failed: %A\n%s"
              answer
              (String.concat "\n" printed)
          | Some answer, Ok again -> Expect.equal again answer run.entry
          | None, Error(Builtins.CliHost.Libs.Cli.ReplayStop.Raised _) -> ()
          | answer, again ->
            failtestf "%s: recorded %A, replayed %A" run.entry answer again
      })


let private testTracesLargeTraceListSurvives =
  cliTestWithFreshTraces
    "traces list survives a 50-trace store; find still returns banner"
    (fun state ->
      task {
        // Not the multi-MB stress case, but enough to OOM or time out.
        //
        // A builtin call rather than `1L + 2L`, because `find` searches recorded fn-call args and
        // results and an operator on two builtin numerics no longer leaves one: it is answered
        // directly whether or not tracing is on, so that the number a program gives does not
        // depend on whether anything is watching.
        for _ in 1..50 do
          let! _ = runCli state [ "eval"; "Stdlib.String.length(\"abc\")" ]
          ()
        let! listOut = runCli state [ "traces"; "list"; "20" ]
        Expect.stringContains listOut "what ran" "list returns the run table"
        let! findOut = runCli state [ "traces"; "find"; "3" ]
        // 50 calls of `String.length "abc"` all record a result of 3.
        Expect.stringContains findOut "what ran" "find returns the run table"
      })

let private testUnreadableTraces =
  cliTestWithFreshTraces "unreadable traces do not hide readable runs" (fun state ->
    task {
      let record (label : string) =
        task {
          let! _ = runCli state [ "eval"; $"Stdlib.printLine(\"{label}\")" ]
          let! json = runCli state [ "traces"; "list"; "1"; "--json" ]
          return parseTraceID json
        }
      let! good = record "kept"
      let! broken = record "broken"
      let! unknown = record "unknown"
      let! old = record "old"
      let _ =
        Sql.executeTransactionSync
          store
          [ "UPDATE traces SET parent_id = 'bad-parent', parent_seq = 2,
                               branch_id = 'bad-branch' WHERE id = @id",
            [ [ "id", Sql.string good ] ]
            "UPDATE traces SET status = 'unknown' WHERE id = @id",
            [ [ "id", Sql.string unknown ] ]
            "UPDATE traces SET input_value = x'0600000000000000' WHERE id = @id",
            [ [ "id", Sql.string old ] ]
            "UPDATE traces SET result_value = x'01' WHERE id = @id",
            [ [ "id", Sql.string broken ] ] ]
      for args in
        [ [ "list"; "1" ]
          [ "list"; "--route"; "eval" ]
          [ "list"; "--fn"; "consoleWrite"; "1" ]
          [ "calls"; "Stdlib.printLine" ]
          [ "find"; "kept" ] ] do
        let! json, err, code =
          runCliStreams state ([ "traces" ] @ args @ [ "--json" ])
        Expect.equal code 0 json
        Expect.equal
          (Tests.CliDsl.plain err)
          "warning: skipped 3 unreadable traces"
          $"one warning for {args}"
        use _parsed = System.Text.Json.JsonDocument.Parse json
        Expect.stringContains json good $"readable run for {args}"
        Expect.isFalse
          (json.Contains old || json.Contains broken || json.Contains unknown)
          json
      let! shown = runCli state [ "traces"; "inspect"; good ]
      Expect.stringContains shown "consoleWrite" shown
      Expect.isFalse (shown.Contains "forked") shown

      let! panels =
        evalUnder
          (executionState state)
          """let state = Darklang.Cli.Tests.Workspace.workspaceState()
let ref =
  Darklang.Cli.Workspace.Reference
    { modules = ["Darklang", "Stdlib"], name = "printLine", kind = "fn" }
let rows = Darklang.Cli.Workspace.runsListRows(state, ref)
let page = Darklang.Cli.Workspace.runsListPage(ref, rows)
let section = Darklang.Cli.Workspace.BrowserSection.Traces
let (recent, notice) = Darklang.Cli.Workspace.browserRows(state.branchId, section)
let last = List.last(rows) |> Option.withDefault(("", None))
(List.length(page.traceRows), List.length(recent), notice, last == (notice, None))"""
      match panels with
      | RT.DTuple(RT.DInt64 1L, RT.DInt64 1L, [ RT.DString notice; RT.DBool true ]) ->
        Expect.stringContains notice "3 unreadable traces" "notice below both lists"
      | _ -> failtestf "only the readable trace should be selectable: %A" panels

      // Give the readable runs distinct timings on either side of the damaged rows.
      let! newest = record "newest"
      let! one, err, _ = runCliStreams state [ "traces"; "list"; "1"; "--json" ]
      Expect.equal err "" "skip nothing after the requested number of runs"
      Expect.equal (parseTraceID one) newest "newest readable trace"
      let _ =
        Sql.executeTransactionSync
          store
          [ "UPDATE trace_fns SET calls = @calls, total_us = @us, slowest_us = @max
             WHERE trace_id = @id",
            [ [ "id", Sql.string good
                "calls", Sql.int64 3L
                "us", Sql.int64 21000L
                "max", Sql.int64 11000L ]
              [ "id", Sql.string newest
                "calls", Sql.int64 1L
                "us", Sql.int64 7000L
                "max", Sql.int64 7000L ] ] ]
      let calls = [ "traces"; "calls"; "Stdlib.printLine" ]
      let! json, err, _ = runCliStreams state (calls @ [ "--json" ])
      Expect.equal
        (Tests.CliDsl.plain err)
        "warning: skipped 3 unreadable traces"
        "skipped runs"
      use doc = System.Text.Json.JsonDocument.Parse json
      let rows =
        doc.RootElement.EnumerateArray()
        |> Seq.map (fun row ->
          let time = row.GetProperty("inFn")
          row.GetProperty("trace").GetProperty("id").GetString(),
          time.GetProperty("calls").GetInt64(),
          time.GetProperty("totalUs").GetInt64(),
          time.GetProperty("slowestUs").GetInt64())
        |> Seq.toList
      Expect.equal
        rows
        [ newest, 1L, 7000L, 7000L; good, 3L, 21000L, 11000L ]
        "each readable run keeps its own timings"
      let! table = runCli state calls
      Expect.stringContains table "7.0 ms" table
      Expect.stringContains table "21 ms" table

      for id in [ old; broken; unknown ] do
        for verb in [ "inspect"; "show" ] do
          let! output, code = runCliWithExit state [ "traces"; verb; id ]
          Expect.equal code 1L output
          Expect.stringContains output $"cannot read trace {id}" output
        Expect.equal (Traces.idsStartingWith store id 1) [ id ] "row kept"

      let _ =
        Sql.executeTransactionSync
          store
          [ "UPDATE traces SET status = 'unknown' WHERE id = @id",
            [ [ "id", Sql.string newest ]; [ "id", Sql.string good ] ] ]
      let! out, err, code = runCliStreams state [ "traces"; "list" ]
      Expect.equal code 0 "the query succeeded"
      Expect.equal out "" "no readable traces"
      Expect.equal
        (Tests.CliDsl.plain err)
        "warning: skipped 5 unreadable traces"
        "avoid the empty-store hint"
    })

let private testRouteAndTail =
  cliTestWithFreshTraces "list and tail count unreadable runs by route" (fun state ->
    task {
      let record entry =
        let id = System.Guid.NewGuid()
        Traces.create
          store
          id
          PT.BranchId.Main
          entry
          "input"
          RT.DUnit
          None
          Traces.Done
          None
        string id
      let oldest = record "GET /Straße"
      let other = record "GET /other"
      let broken = record "GET /Straße"
      let _ =
        Sql.executeTransactionSync
          store
          [ "UPDATE traces SET result_value = x'01' WHERE id = @id",
            [ [ "id", Sql.string broken ] ] ]

      let listRoute route =
        runCliStreams state [ "traces"; "list"; "--route"; route; "1"; "--json" ]
      let! out, err, code = listRoute "other"
      Expect.equal code 0 err
      Expect.equal err "" "unrelated unreadable runs do not trigger warnings"
      Expect.equal (parseTraceID out) other "the matching route"
      let! out, err, code = listRoute "STRASSE"
      Expect.equal code 0 err
      Expect.equal
        (Tests.CliDsl.plain err)
        "warning: skipped 1 unreadable trace"
        err
      Expect.equal (parseTraceID out) oldest "the newest readable match"

      for filter, second in [ [], other; [ "--route"; "STRASSE" ], oldest ] do
        let! out, err, code = runCliStreams state ([ "traces"; "tail" ] @ filter)
        Expect.equal code 1 err
        Expect.stringContains err $"cannot read trace {broken}" err
        Expect.equal out "" "no fallback to an older run"

        let! out, err, code =
          runCliStreams state ([ "traces"; "tail"; "2" ] @ filter)
        Expect.equal code 0 err
        Expect.isFalse (err.Contains "unreadable") err
        Expect.stringContains out second "second matching run"

      let newest = record "GET /Straße"
      let! out, err, code = listRoute "STRASSE"
      Expect.equal code 0 err
      Expect.equal
        err
        ""
        "stop warning once the requested number of matches is found"
      Expect.equal (parseTraceID out) newest "the newest matching trace"

      let whole = record "GET /👍"
      let _ = record "GET /👍🏽"
      let! out, err, code = listRoute "👍"
      Expect.equal code 0 err
      Expect.equal (parseTraceID out) whole "match only whole characters"
      let! out, err, code =
        runCliStreams state [ "traces"; "tail"; "--route"; "👍" ]
      Expect.equal code 0 err
      Expect.stringContains out whole "list and tail match the same route"
    })

let private testTraceTimingOverlap =
  cliTestWithFreshTraces
    "timings prefer the name when a hash matches too"
    (fun state ->
      task {
        let record label =
          task {
            let! _ = runCli state [ "eval"; label ]
            let! json = runCli state [ "traces"; "list"; "1"; "--json" ]
            return parseTraceID json
          }
        let! older = record "123"
        let! newest = record "456"
        let _ =
          Sql.executeTransactionSync
            store
            [ "INSERT INTO trace_fns (trace_id, fn_name, fn_hash, calls)
             VALUES (@id, @name, @hash, @calls)",
              [ for id, name, hash, calls in
                  [ older, "Me.alias", "current", 3L
                    newest, "Me.alias", "current", 2L
                    newest, "Me.named", "old", 1L ] do
                  [ "id", Sql.string id
                    "name", Sql.string name
                    "hash", Sql.string hash
                    "calls", Sql.int64 calls ] ] ]
        let rows =
          Traces.wentThrough store "Me.named" "current" 2L
          |> fst
          |> List.map (fun (run, calls, _, _) -> string run.id, calls)
        Expect.equal rows [ newest, 1L; older, 3L ] "one slot per run"
      })

/// Insert a row through another connection while the reader skips a row.
let private testTraceReadSnapshot =
  cliTestWithFreshTraces "skipping a trace keeps one snapshot" (fun _ ->
    task {
      let record name =
        Traces.create
          store
          (System.Guid.NewGuid())
          PT.BranchId.Main
          name
          "input"
          RT.DUnit
          None
          Traces.Done
          None
      record "older"
      record "skip"
      record "unrelated"
      record "newest"
      let rows, skipped =
        Sql.chooseRows
          store
          "SELECT handler_desc FROM traces ORDER BY rowid DESC"
          []
          2L
          (fun row -> row.string "handler_desc" <> "unrelated")
          (fun row ->
            match row.string "handler_desc" with
            | "skip" ->
              record "arrived"
              None
            | name -> Some name)
      Expect.equal rows [ "newest"; "older" ] "no duplicate or missing runs"
      Expect.equal skipped 1L "only rows skipped before reaching the limit count"
      let entries n = Traces.list store n |> fst |> List.map _.entry
      Expect.equal (entries 0L) [] "zero runs requested"
      Expect.equal (entries 1L) [ "arrived" ] "a fresh read sees the insert"
    })

let private testDamagedEffectCannotBecomeATest =
  cliTestWithFreshTraces
    "test from-trace checks effects even with unreadable values"
    (fun state ->
      task {
        let check sql expected (unreadable, truncated) =
          task {
            // Each failure mode must refuse replay on its own.
            let! _ = runCli state [ "eval"; "Stdlib.printLine(\"kept\")" ]
            let! listJson = runCli state [ "traces"; "list"; "1"; "--json" ]
            let id = parseTraceID listJson
            let _ =
              Sql.executeTransactionSync store [ sql, [ [ "id", Sql.string id ] ] ]
            let! output, code =
              runCliWithExit
                state
                [ "test"; "from-trace"; id; "Tests.FromTrace.damagedEffect" ]
            Expect.equal code 1L output
            Expect.stringContains output expected output

            let! output, code = runCliWithExit state [ "traces"; "resume"; id ]
            Expect.equal code 1L output
            Expect.stringContains output "cannot resume an incomplete log" output

            let! text = runCli state [ "traces"; "inspect"; id ]
            Expect.stringContains text "incomplete" text
            Expect.isFalse
              (text.Contains "every call this trace made was pure")
              text
            let! json = runCli state [ "traces"; "inspect"; id; "--json" ]
            use doc = System.Text.Json.JsonDocument.Parse json
            let root = doc.RootElement
            Expect.equal
              (root.GetProperty("trace").GetProperty("status").GetString())
              "done"
              json
            Expect.equal
              (root.GetProperty("unreadableCalls").GetInt64())
              unreadable
              json
            Expect.equal (root.GetProperty("truncated").GetBoolean()) truncated json
          }
        let impure = "made impure calls (consoleWrite first)"
        do!
          check
            "UPDATE trace_fn_calls SET args = x'01' WHERE trace_id = @id"
            impure
            (1L, false)
        do! check "DELETE FROM trace_blobs WHERE trace_id = @id" impure (1L, false)
        let marker =
          "UPDATE trace_fn_calls SET ord = -1, fn_hash = 'trace truncated'"
        do! check (marker + " WHERE trace_id = @id") "incomplete log" (0L, true)
        do!
          check
            (marker + ", args = x'01' WHERE trace_id = @id")
            "incomplete log"
            (1L, true)
      })

let private testTracesViewToleratesCorruptedRow =
  cliTestWithFreshTraces
    "traces inspect <id> renders the rest of the log on a corrupted row"
    (fun state ->
      task {
        // An EFFECTFUL call, because only impure calls are recorded: with a pure eval this
        // trace has no rows at all, and the render assertion below passed on the echoed
        // input rather than on anything rendered.
        let! _ = runCli state [ "eval"; "Stdlib.printLine(\"kept\")" ]
        let! listJson = runCli state [ "traces"; "list"; "1"; "--json" ]
        let tid = parseTraceID listJson

        // Inject a corrupt fn_call row: bytes that aren't a valid
        // binary-serialized RT.Dval. The eval's own rows stay
        // valid; the bad one must be skipped, not abort the render.
        // The result goes where every result goes, the trace's blobs, so the row is read
        // and fails to decode rather than never being joined at all.
        let corruptBytes = [| 0x00uy; 0x01uy; 0x02uy |]
        let _ =
          Sql.executeTransactionSync
            store
            [ "INSERT INTO trace_blobs (trace_id, hash, bytes)
               VALUES (@traceId, 'corrupt-hash', @badResult)",
              [ [ "traceId", Sql.string tid; "badResult", Sql.bytes corruptBytes ] ]
              "INSERT INTO trace_fn_calls
                (trace_id, call_id, parent_call_id, kind, fn_hash,
                 lambda_expr_id, args, result, duration_ms)
               VALUES
                (@traceId, 'corrupt-test', NULL, 'fn', 'corrupt',
                 NULL, @badArgs, 'corrupt-hash', 0)",
              [ [ "traceId", Sql.string tid; "badArgs", Sql.bytes corruptBytes ] ] ]

        let! out = runCli state [ "traces"; "inspect"; tid ]
        Expect.isFalse
          (out.Contains "corrupt-test")
          "corrupt row dropped from the rendered log"
        // `->` is the row separator and appears nowhere else in this output; "Stdlib" was
        // satisfied by the `input` line whether or not a single row rendered.
        Expect.stringContains out "->" "non-corrupt rows still render"
        Expect.stringContains out "incomplete" "a partial log explains the omission"
        let! found, code =
          runCliWithExit state [ "traces"; "find"; "absent"; "--json" ]
        Expect.equal code 0L found
        Expect.equal found "[]" "search skips corrupt call values"

        // Only the consoleWrite arguments contain false.
        let _ =
          Sql.executeTransactionSync
            store
            [ "UPDATE trace_fn_calls SET result = 'missing' WHERE trace_id = @id",
              [ [ "id", Sql.string tid ] ] ]
        let! byArgument = runCli state [ "traces"; "find"; "false"; "--json" ]
        Expect.stringContains
          byArgument
          tid
          "a missing result preserves searchable arguments"
      })

/// A trace that hits the event cap must still be a walkable tree.
///
/// Events are recorded when a call *completes*, so they arrive innermost-first and the entry point
/// is last: a cap that stops at N keeps the deepest calls and drops their ancestors, leaving the
/// viewer nothing to walk down from. `addEvent` reserves a slot for every frame still on the stack,
/// which are exactly those ancestors.
let private testTracesTruncatedStillShowsRoot =
  testSequenced
  <| testTask "a truncated trace still renders its root" {
    do!
      withState (fun state ->
        task {
          let state =
            InProcess
              { executionState state with
                  traceCaps = { RT.Tracing.defaultCaps with maxEvents = 20 } }
          // Set here rather than relying on suite ordering, so this still means something alone.
          LibDB.Config.set store "trace.record" "on"
          try
            let! _ = runCli state [ "traces"; "delete"; "--all"; "--yes" ]
            // Comfortably over the cap of 20, and IMPURE: only impure calls are recorded, so a
            // pure map over forty elements would log nothing and cap nothing.
            let! evalOut =
              runCli
                state
                [ "eval"
                  "Stdlib.List.length(Stdlib.List.map(Stdlib.List.range(1, 40), fun x -> Stdlib.printLine(Stdlib.display(x))))" ]
            Expect.stringContains evalOut "40" "the eval itself succeeded"
            let! listJson = runCli state [ "traces"; "list"; "1"; "--json" ]
            let tid = parseTraceID listJson
            let! shown = runCli state [ "traces"; "inspect"; tid ]

            // The marker prints after the log and outside the display cap, so a run with more
            // calls than fit on a screen still says it was cut by the RECORDER.
            Expect.stringContains
              shown
              "trace truncated"
              "the marker says the trace was capped"
            Expect.stringContains
              shown
              "consoleWrite"
              "and the calls it did keep are still rendered"
          finally
            // Leaving detail on would hand full tracing to every later sequenced suite.
            LibDB.Config.set store "trace.record" "off"
        })
  }

// ─── Permission profiles ─────────────────────────────────────────────────

/// Exercise real CLI dispatch and persisted policies in a temporary host store.
let private testPermissionProfiles =
  cliTest
    "permission profiles preview, validate and apply through the host"
    (fun state ->
      task {
        let dir =
          System.IO.Path.Combine(
            System.IO.Path.GetTempPath(),
            $"dark-profile-{System.Guid.NewGuid()}"
          )
        System.IO.Directory.CreateDirectory dir |> ignore<System.IO.DirectoryInfo>
        let state = withPolicyDirectory dir state
        let paths = (executionState state).host.protectedPaths
        try
          // The harness state already manages policies, as the CLI's own control code does.
          let admin = state
          let guest =
            InProcess { executionState state with canManagePolicies = false }
          let initial =
            P.Policy.create
              [ P.Rule.All ]
              [ P.Rule.Effect LibExecution.Effects.Effect.Clock ]
          LibDB.PolicyStore.setInstancePolicy paths initial
          let root = System.IO.Path.Combine(dir, "project 'quoted'; all")
          let profileArgs name = [ "permissions"; "profile"; name; root ]

          let! listing = runCli admin [ "permissions"; "profile" ]
          for name in [ "default"; "read-only"; "local-dev" ] do
            Expect.stringContains listing name "the preset is listed"
            let args =
              if name = "default" then
                [ "permissions"; "profile"; name ]
              else
                profileArgs name
            let! preview = runCli admin args
            Expect.stringContains preview "Preview only" "no implicit approval"
            Expect.stringContains
              preview
              "including denies"
              "replacement is explicit"
            Expect.equal
              (LibDB.PolicyStore.instancePolicy paths)
              initial
              "preview preserves policy"

          for args in
            [ [ "--yes" ]
              [ "unknown"; "--yes" ]
              [ "default"; "extra"; "--yes" ]
              [ "default"; "--yess" ]
              [ "read-only"; "--yes" ]
              [ "local-dev"; "relative"; "--yes" ]
              [ "local-dev"; "~/project"; "--yes" ]
              [ "local-dev"; "*"; "--yes" ]
              [ "local-dev"; root; "extra"; "--yes" ] ] do
            let! output = runCli admin ([ "permissions"; "profile" ] @ args)
            Expect.isFalse
              (output.Contains "applied profile")
              "bad input cannot apply"
            Expect.isNonEmpty output "bad input gets a diagnostic"
            Expect.equal
              (LibDB.PolicyStore.instancePolicy paths)
              initial
              "bad input preserves policy"

          let allowed request =
            match request with
            | Ok request ->
              P.Policy.allows request (LibDB.PolicyStore.instancePolicy paths)
            | Error reason -> failtest reason
          let checkSharedLimits () =
            Expect.isFalse (allowed (P.Request.native "test")) "no native authority"
            Expect.isFalse
              (allowed (P.Request.processSpawn "/bin/echo" []))
              "no process authority"
            Expect.isFalse
              (allowed (P.Request.env P.AccessKind.Read "HOME"))
              "no env access"
            Expect.isTrue
              (allowed (P.Request.http "GET" "https://example.com/x"))
              "HTTPS GET"
            Expect.isFalse
              (allowed (P.Request.http "POST" "https://example.com/x"))
              "no POST"
            Expect.isFalse
              (allowed (P.Request.http "GET" "http://example.com/x"))
              "HTTPS only"
            Expect.isFalse
              (allowed (P.Request.http "GET" "https://example.com:8443/x"))
              "port 443 only"

          let! applied = runCli admin (profileArgs "read-only" @ [ "--yes" ])
          Expect.stringContains
            applied
            "applied profile read-only"
            "explicit application"
          Expect.isTrue
            (allowed (P.Request.file P.AccessKind.Read (root + "/input")))
            "quoted root is kept as one rule field"
          Expect.isFalse
            (allowed (P.Request.file P.AccessKind.Read (root + "-other/input")))
            "a sibling prefix is outside the root"
          Expect.isFalse
            (allowed (P.Request.file P.AccessKind.Write (root + "/output")))
            "no writes"
          Expect.isFalse
            (allowed (P.Request.httpServer "127.0.0.1" 9090))
            "no serving"
          checkSharedLimits ()

          let! _ = runCli admin (profileArgs "local-dev" @ [ "--yes" ])
          Expect.isTrue
            (allowed (P.Request.file P.AccessKind.Write (root + "/output")))
            "project writes"
          Expect.isFalse
            (allowed (P.Request.file P.AccessKind.Write "/outside-the-root/x"))
            "scoped writes"
          let scratch =
            System.IO.Path.Combine(System.IO.Path.GetTempPath(), "scratch")
          Expect.isTrue
            (allowed (P.Request.file P.AccessKind.Write scratch))
            "temp writes"
          Expect.isTrue
            (allowed (P.Request.file P.AccessKind.Read scratch))
            "temp reads"
          Expect.isTrue
            (allowed (P.Request.httpServer "127.0.0.1" 9090))
            "HTTP serving"
          Expect.isFalse
            (allowed (P.Request.httpServer "0.0.0.0" 9090))
            "local development does not expose every interface"
          checkSharedLimits ()

          let! _ = runCli admin [ "permissions"; "profile"; "default"; "--yes" ]
          let rules policy =
            let allow, deny = P.Policy.rules policy
            Set.ofList allow, Set.ofList deny
          Expect.equal
            (rules (LibDB.PolicyStore.instancePolicy paths))
            (rules P.Policy.defaultInstance)
            "default agrees with the host seed and replaces previous grants and denies"

          let beforeGuest = LibDB.PolicyStore.instancePolicy paths
          let! denied = runCliCatching guest (profileArgs "local-dev" @ [ "--yes" ])
          Expect.isError denied "guest callers cannot apply a profile"
          Expect.equal
            (LibDB.PolicyStore.instancePolicy paths)
            beforeGuest
            "host-only writer"
        finally
          System.IO.Directory.Delete(dir, true)
      })

/// Tracing costs more than anything else these tests do: it records every call's ARGUMENTS,
/// so an `eval` pays to write whatever it materialises, and a page of ops is 2000
/// records carrying hex-encoded blobs.
///
/// So it is on only for the tests that are ABOUT tracing, and each of those carries the
/// setting itself, in `cliTestWithFreshTraces`. Do not put it back as a test at the head of
/// this list: `--shard` partitions by test, so the toggle lands on one node and the tests it
/// enabled land on another.
///
/// Assert on counts and identifiers here, not on op bodies; anything needing real blobs
/// belongs in a suite that does not trace, like `MultiInstance`.
/// Not sequenced as a whole: the in-process cases sequence themselves (`cliTest`), and the
/// ones on instances run beside the rest of the suite.
let tests =
  testList
    "CliTraces"
    (Tests.CliSurface.tests
     @ Tests.CliScm.tests
     @ [ testMkdirRecursiveUnderPolicyAncestor ]
     @ [ // Trace store
         testRecordingSettings
         testReplayGivesBackTheRecordedAnswer
         testTracesIdPrefixIsPlainText
         testPsShowTakesAPid
         testTracesLargeTraceListSurvives
         testUnreadableTraces
         testRouteAndTail
         testTraceTimingOverlap
         testTraceReadSnapshot
         testDamagedEffectCannotBecomeATest
         testTracesViewToleratesCorruptedRow
         testTracesTruncatedStillShowsRoot
         testPermissionProfiles ])
