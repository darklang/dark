/// The reading half of the CLI: navigating the package tree, and looking at what is
/// in it.
///
/// Nothing here is about SCM. These are the commands a person runs before they
/// change anything -- `ls`, `view`, `tree`, `search`, `deps`, `hash` -- plus the
/// authoring verbs that pair with them (`fn`, `val`, `delete`, `restore`,
/// `deprecate`). Dark resolves names when the line RUNS, so a rename in `packages/`
/// leaves holes here that a green suite cannot see. Every command that takes a name
/// must resolve it the way `view` does.
module Tests.CliPackages

open System.Threading.Tasks

open Expecto

module RT = LibExecution.RuntimeTypes

open Tests.CliTestHarness
open Tests.CliDsl


/// An upgrade must restore each bundled operation with its original ID and kind.
let upgradeRestoresSeedOperationKinds =
  Tests.CliInstance.instanceTest
    "an upgrade restores bundled operations with their original kinds"
    (fun instance ->
      task {
#if DEBUG
        // Debug binaries do not contain the bundled seed used by this test.
        skiptest "Seed restoration needs a published build; run with --published."
#endif
        let dbPath = System.IO.Path.Combine(instance.dir, "data.db")
        // Start from the binary's bundled seed, rather than the copied test store.
        for suffix in [ ""; "-wal"; "-shm"; "-layer" ] do
          System.IO.File.Delete(dbPath + suffix)
        let! initial = Tests.CliInstance.runRaw instance [ "eval"; "1 + 1" ]
        let (code, output, error) = initial
        Expect.equal code 0 $"the private installation starts successfully: {error}"
        Expect.equal (output.Trim()) "2" "the seeded installation can evaluate code"
        let readOperations () =
          use conn =
            new Microsoft.Data.Sqlite.SqliteConnection($"Data Source={dbPath}")
          conn.Open()
          use command = conn.CreateCommand()
          command.CommandText <-
            "SELECT p.id, p.op_kind FROM package_ops p
             JOIN seed_ops s ON s.op_id = p.id"
          use reader = command.ExecuteReader()
          [ while reader.Read() do
              yield reader.GetString(0), reader.GetString(1) ]
          |> Map.ofList
        let original = readOperations ()
        Expect.isNonEmpty original "the installation contains bundled operations"
        let removed =
          original |> Map.toList |> Microsoft.FSharp.Collections.List.distinctBy snd
        for (_, kind) in removed do
          Expect.isFalse
            (System.String.IsNullOrWhiteSpace kind)
            "bundled operations have a kind"
        do
          use conn =
            new Microsoft.Data.Sqlite.SqliteConnection($"Data Source={dbPath}")
          conn.Open()
          for (id, _) in removed do
            use command = conn.CreateCommand()
            command.CommandText <- "DELETE FROM package_ops WHERE id = $id"
            command.Parameters.AddWithValue("$id", id) |> ignore
            Expect.equal
              (command.ExecuteNonQuery())
              1
              "remove one bundled operation of each kind"
          use stamp = conn.CreateCommand()
          stamp.CommandText <- "DELETE FROM store_stamp_v0"
          stamp.ExecuteNonQuery() |> ignore
        let remaining = readOperations ()
        for (id, _) in removed do
          Expect.isFalse
            (Map.containsKey id remaining)
            "the operation is absent before upgrading"
        let! (code, output, error) =
          Tests.CliInstance.runRaw instance [ "eval"; "1 + 1" ]
        Expect.equal code 0 $"the upgrade succeeds: {error}"
        Expect.equal (output.Trim()) "2" "evaluation works after the upgrade"
        let restored = readOperations ()
        for (id, kind) in removed do
          Expect.equal
            (Map.tryFind id restored)
            (Some kind)
            "restore the same operation ID and kind"
      })


/// Package tests follow production edits across owners, just like other callers.
let testsFollowEditsAcrossOwners =
  instanceTest "tests follow production edits across owners" (fun state ->
    task {
      do! start state
      do! fn state "Vendor.TestFollow.half" "(n: Int64) : Int64 = (n / 2)"
      do!
        run
          state
          [ "test"
            "add"
            "Tests.TestFollow.halfOf8"
            "Vendor.TestFollow.half(8) |> Stdlib.Test.equal(4)" ]
      do!
        shows
          state
          [ "test"; "run"; "--verbose"; "Tests.TestFollow" ]
          "PASS Tests.TestFollow.halfOf8"
          "the test starts against the current function"
      do! fn state "Vendor.TestFollow.half" "(n: Int64) : Int64 = (n / 3)"
      do!
        showsAll
          state
          [ "test"; "run"; "Tests.TestFollow" ]
          [ "FAIL Tests.TestFollow.halfOf8"; "expected 4, got 2" ]
          "the test follows the edited function across owners"
      do!
        exits
          state
          [ "test"; "run"; "Tests.TestFollow" ]
          1L
          "the changed result fails the command"
      do! discardAll state
    })

/// A run's random values come from its seed: a failure prints it, and --seed repeats them.
let failedRunsPrintTheirSeed =
  instanceTest
    "a failed run prints its seed, and --seed repeats its values"
    (fun state ->
      task {
        do! start state
        do!
          run
            state
            [ "test"
              "add"
              "Tests.Seeded.uuid"
              "Stdlib.Test.fail(Stdlib.display(Stdlib.Uuid.generate()))" ]
        let uuid (output : string) =
          let found =
            System.Text.RegularExpressions.Regex.Match(
              output,
              "[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}"
            )
          Expect.isTrue found.Success $"the failure shows a uuid: {output}"
          found.Value
        let! first =
          runCliPlain state [ "test"; "run"; "--seed"; "42"; "Tests.Seeded" ]
        Expect.stringContains
          first
          "Seed 42: rerun with --seed 42"
          "a failed run prints its seed"
        let! again =
          runCliPlain state [ "test"; "run"; "--seed=42"; "Tests.Seeded" ]
        Expect.equal (uuid again) (uuid first) "the same seed gives the same uuid"
        let! fresh = runCliPlain state [ "test"; "run"; "Tests.Seeded" ]
        Expect.notEqual
          (uuid fresh)
          (uuid first)
          "a run without --seed picks a new one"
        let seed =
          System.Text.RegularExpressions.Regex.Match(
            fresh,
            "Seed (\\d+): rerun with --seed \\1"
          )
        Expect.isTrue seed.Success $"the fresh run prints its seed too: {fresh}"
        let! repeated =
          runCliPlain
            state
            [ "test"; "run"; "--seed"; seed.Groups[1].Value; "Tests.Seeded" ]
        Expect.equal (uuid repeated) (uuid fresh) "its printed seed repeats it"
        do!
          exits
            state
            [ "test"; "run"; "--seed"; "x"; "Tests.Seeded" ]
            1L
            "--seed needs a number"
        do! discardAll state
      })

/// The cache key includes the test's hash, but not a list of what the test uses.
/// Propagation must therefore give it a new hash when a dependency changes,
/// however deep. An edit two calls away must rerun it, not reuse the old pass.
let cachedTestsRerunWhenWhatTheyUseChanges =
  instanceTest "a cached test reruns when anything it uses changes" (fun state ->
    task {
      do! start state
      let file =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-cache-test-{System.Guid.NewGuid():N}.dark"
        )
      System.IO.File.WriteAllText(
        file,
        "let inner(n: Int64): Int64 = (n + 1)\n\nlet outer(n: Int64): Int64 = Tests.CacheT.inner(n)\n\ntest outerOf1 =\n  Stdlib.Test.expect(Tests.CacheT.outer(1) == 2, \"expected 2, got 3\")\n"
        + ""
        + ""
        + ""
      )
      do! run state [ "import"; file; "Tests.CacheT" ]
      System.IO.File.Delete file

      do!
        shows
          state
          [ "view"; "Tests.CacheT.outerOf1"; "--raw" ]
          "test outerOf1 ="
          "a test needs no effect annotation to be cached"

      do!
        shows
          state
          [ "test"; "run"; "Tests.CacheT" ]
          "0 ran, 1 cached"
          "the import ran it; an unchanged test is answered from the cache"

      // Two calls away: the test names `outer`, and only `inner` changes.
      do! fn state "Tests.CacheT.inner" "(n: Int64) : Int64 = (n + 2)"
      do!
        showsAll
          state
          [ "test"; "run"; "Tests.CacheT" ]
          [ "FAIL Tests.CacheT.outerOf1"; "expected 2, got 3"; "1 ran, 0 cached" ]
          "a change to something the test reaches indirectly reruns it"
      do!
        shows
          state
          [ "view"; "Tests.CacheT.outer"; "--include-tests" ]
          "expected 2, got 3"
          "views still show the last failure"
      do!
        shows
          state
          [ "test"; "run"; "Tests.CacheT" ]
          "1 ran, 0 cached"
          "a failed result is shown but never reused"

      // And directly: `outer 1` is now `inner 0`, which is 2 again, so the
      // stored FAIL must not be handed back.
      do!
        fn
          state
          "Tests.CacheT.outer"
          "(n: Int64): Int64 = Tests.CacheT.inner(n - 1)"
      do!
        showsAll
          state
          [ "test"; "run"; "--verbose"; "Tests.CacheT" ]
          [ "PASS Tests.CacheT.outerOf1"; "0 ran, 1 cached" ]
          "a change to something the test calls directly reruns it, in the save"
      do! discardAll state
    })

/// `Test.equal` renders its values when they differ, so a failing one finishes outside the
/// runner. Its result is still the one views show, though it is never reused.
let failuresThatRenderShowInViews =
  instanceTest "a failure that rendered its values shows in views" (fun state ->
    task {
      do! start state
      let file =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-fail-view-{System.Guid.NewGuid():N}.dark"
        )
      System.IO.File.WriteAllText(
        file,
        "let two(): Int64 = 3\n\ntest twoIsTwo =\n  Stdlib.Test.equal(Tests.FailView.two(), 2)\n"
      )
      do! run state [ "import"; file; "Tests.FailView" ]
      System.IO.File.Delete file
      do!
        shows
          state
          [ "test"; "run"; "--force"; "Tests.FailView" ]
          "FAIL Tests.FailView.twoIsTwo"
          "the test fails"
      do!
        shows
          state
          [ "view"; "Tests.FailView.two"; "--include-tests" ]
          "expected 2, got 3"
          "views show the failure"
      do! discardAll state
    })

/// The same content hash can be visible on two branches, but the result was
/// judged under one branch's bindings. Never borrow that pass for another.
let cachedPassesStayOnTheirBranch =
  instanceTest "cached passes are scoped to the current branch" (fun state ->
    task {
      do! start state
      let file =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-cache-branch-{System.Guid.NewGuid():N}.dark"
        )
      System.IO.File.WriteAllText(file, "test passes = Stdlib.Test.pass()\n")
      do! run state [ "import"; file; "Tests.CacheBranch" ]
      System.IO.File.Delete file
      do! commit state "cacheable branch test"

      do!
        shows
          state
          [ "test"; "run"; "Tests.CacheBranch" ]
          "0 ran, 1 cached"
          "main reuses the pass its import left"
      do! switch state "cachebranch"
      do!
        shows
          state
          [ "test"; "run"; "Tests.CacheBranch" ]
          "1 ran, 0 cached"
          "the branch runs its own copy"
      do!
        shows
          state
          [ "test"; "run"; "Tests.CacheBranch" ]
          "0 ran, 1 cached"
          "the branch can reuse its own pass"
      do! onMain state
      do!
        shows
          state
          [ "test"; "run"; "Tests.CacheBranch" ]
          "0 ran, 1 cached"
          "main's pass remains"
      do! discardAll state
    })

/// `Stdlib.Test.equal` renders its values only when they differ, so a pass never reaches
/// that `Impure` call and is reused; a failure reaches it and runs again.
let passingEqualIsReused =
  instanceTest "a passing Test.equal is answered from the cache" (fun state ->
    task {
      do! start state
      let file =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-cache-equal-{System.Guid.NewGuid():N}.dark"
        )
      System.IO.File.WriteAllText(
        file,
        "test passes = Stdlib.Test.equal(1 + 1, 2)\n\ntest fails = Stdlib.Test.equal(1 + 1, 3)\n"
      )
      do! run state [ "import"; file; "Tests.CacheEqual" ]
      System.IO.File.Delete file

      do!
        shows
          state
          [ "test"; "run"; "Tests.CacheEqual" ]
          "1 ran, 1 cached"
          "the import ran both; the pass is reused, the failure runs again"
      do!
        shows
          state
          [ "test"; "run"; "Tests.CacheEqual" ]
          "1 ran, 1 cached"
          "the failure keeps running"
      do! discardAll state
    })

/// The line a `dark test run` ends with.
let private summaryOf (state : Target) (args : List<string>) : Task<string> =
  task {
    let! out = runCliPlain state args
    return
      out.Split('\n')
      |> Array.map (fun line -> line.TrimEnd())
      |> Array.tryFindBack (fun line ->
        System.Text.RegularExpressions.Regex.IsMatch(line, @"^\d+ tests?: "))
      |> Option.defaultWith (fun () -> failtest $"no summary line in: {out}")
  }

/// A run whose tests none could be cached: its summary has `counts` and says nothing of caching.
let private runsUncached
  (state : Target)
  (args : List<string>)
  (counts : string)
  (why : string)
  : Task<unit> =
  task {
    let! line = summaryOf state args
    Expect.stringContains line counts $"{why}, got: {line}"
    Expect.isFalse (line.Contains "cached") $"{why}: none can be cached, got: {line}"
  }

/// Effectful code is never reused, even when a particular run returns the same result twice.
/// A dynamic call the analysis can't follow is reused once a run of it finished inside the
/// runner, which stops at any `Impure` builtin.
let testsWithoutPurityProofAlwaysRun =
  instanceTest "test caching fails closed on effects" (fun state ->
    task {
      do! start state
      let file =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-cache-safety-{System.Guid.NewGuid():N}.dark"
        )
      System.IO.File.WriteAllText(
        file,
        "test randomKey =\n  (Stdlib.display(Stdlib.Uuid.generate())) |> Stdlib.String.length\n  |> Stdlib.Test.equal(36)\n\ntest dynamicCall =\n  (let fn = (+)\n   fn(1, 1)) |> Stdlib.Test.equal(2)\n\ntest renderedValue =\n  let text = Stdlib.inspect(1)\n  Stdlib.Test.equal(text, text)\n\ntest expectedError =\n  (1 / 0)\n  => raises \"Cannot divide by 0\"\n"
        + ""
        + ""
        + ""
        + ""
        + ""
        + ""
        + ""
        + ""
        + ""
        + ""
        + ""
      )
      do! run state [ "import"; file; "Tests.CacheSafety" ]
      System.IO.File.Delete file

      // only the effectful test needs a worker; the rendered one runs in the runner
      for _ in 1..2 do
        let! line = summaryOf state [ "test"; "run"; "Tests.CacheSafety" ]
        Expect.equal
          line
          "4 tests: 4 passed, 0 failed; 3 ran, 1 cached; 1 isolated"
          "the import ran them; effectful, rendered, and expected-error tests run again, the dynamic call is reused"
      do! discardAll state
    })

/// `Json.serialize` picks a type's `ToJson` impl when it runs, so the impl is not in the hash of a
/// test that serializes the type: adding one runs the test again.
let newImplsRerunPasses =
  instanceTest "a new impl a test's serialize can pick reruns the test" (fun state ->
    task {
      do! start state
      let importText (text : string) =
        task {
          let file =
            System.IO.Path.Combine(
              System.IO.Path.GetTempPath(),
              $"dark-impl-pick-{System.Guid.NewGuid():N}.dark"
            )
          System.IO.File.WriteAllText(file, text)
          do! run state [ "import"; file; "Tests.ImplPick" ]
          System.IO.File.Delete file
        }
      do!
        importText
          "type PickedTemp =\n  { pickedTempK: Float64 }\n\ntest written =\n  Stdlib.Json.serialize<PickedTemp>(PickedTemp { pickedTempK = 21.5 })\n  |> Stdlib.Test.equal(\"{\\\"pickedTempK\\\":21.5}\")\n"

      let! line = summaryOf state [ "test"; "run"; "Tests.ImplPick" ]
      Expect.equal
        line
        "1 test: 1 passed, 0 failed; 0 ran, 1 cached"
        "the import ran it; nothing changed, so its pass is reused"
      do!
        importText
          "impl Stdlib.Json.ToJson for PickedTemp =\n  let toJson(c: PickedTemp): Stdlib.AltJson.Json =\n    Stdlib.AltJson.Json.String(Stdlib.display(c.pickedTempK) + \"K\")\n"
      do!
        showsAll
          state
          [ "test"; "run"; "Tests.ImplPick" ]
          [ "FAIL Tests.ImplPick.written"; "0 passed, 1 failed" ]
          "serialize now picks the new impl, so the test runs again"
      do! discardAll state
    })

/// A test that only reads packages runs in a worker; its pass is reused while the store holds
/// the same, and it runs again once anything it could read moves. It reads through a fn value,
/// which the analysis follows to the fn the test named.
let storeReadingPassesFollowTheStore =
  instanceTest
    "a test that only reads packages is reused until the store moves"
    (fun state ->
      task {
        do! start state
        let file =
          System.IO.Path.Combine(
            System.IO.Path.GetTempPath(),
            $"dark-store-read-{System.Guid.NewGuid():N}.dark"
          )
        System.IO.File.WriteAllText(
          file,
          "test missingFnIsNone =\n  [ Darklang.LanguageTools.PackageManager.Function.get ]\n  |> Stdlib.List.map(fun get ->\n    get(\n      Darklang.LanguageTools.ProgramTypes.Hash.Hash(\n        \"0000000000000000000000000000000000000000000000000000000000000000\")))\n  |> Stdlib.Test.equal([ None ])\n"
        )
        do! run state [ "import"; file; "Tests.StoreRead" ]
        System.IO.File.Delete file

        let! _ = summaryOf state [ "test"; "run"; "Tests.StoreRead" ]
        let! line = summaryOf state [ "test"; "run"; "Tests.StoreRead" ]
        Expect.equal
          line
          "1 test: 1 passed, 0 failed; 0 ran, 1 cached"
          "the store is the same, so its pass is reused"
        do! fn state "Tests.StoreRead.other" "(n: Int64) : Int64 = n"
        do!
          shows
            state
            [ "view"
              "Darklang.LanguageTools.PackageManager.Function.get"
              "--include-tests" ]
            "✓ Tests.StoreRead.missingFnIsNone"
            "the last pass stays visible after the store changes"
        let! line = summaryOf state [ "test"; "run"; "Tests.StoreRead" ]
        Expect.equal
          line
          "1 test: 1 passed, 0 failed; 1 ran, 0 cached; 1 isolated"
          "an edit elsewhere moves the store, so it runs again"
        let! line = summaryOf state [ "test"; "run"; "Tests.StoreRead" ]
        Expect.equal
          line
          "1 test: 1 passed, 0 failed; 0 ran, 1 cached"
          "then its new pass is reused"
        do! discardAll state
      })

/// A setting can change without an op, so the store's version says nothing about it.
let settingReadingPassesAlwaysRun =
  instanceTest "a test that reads a setting is never reused" (fun state ->
    task {
      do! start state
      let file =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-setting-read-{System.Guid.NewGuid():N}.dark"
        )
      System.IO.File.WriteAllText(
        file,
        "test unsetIsNone =\n  Darklang.LanguageTools.LocalStore.configGet(\"no.such.setting\")\n  |> Stdlib.Test.equal(None)\n"
      )
      do! run state [ "import"; file; "Tests.SettingRead" ]
      System.IO.File.Delete file

      for _ in 1..2 do
        do!
          runsUncached
            state
            [ "test"; "run"; "Tests.SettingRead" ]
            "1 test: 1 passed, 0 failed"
            "nothing in its key would notice the setting change"
      do! discardAll state
    })

/// A fn the test reaches only as a value, called inside a lambda, is part of what its cached pass
/// depends on: changing it runs the test again.
let passesThroughFnValuesFollowTheirCode =
  instanceTest
    "a change to a fn called only through a lambda reruns the test"
    (fun state ->
      task {
        do! start state
        let file =
          System.IO.Path.Combine(
            System.IO.Path.GetTempPath(),
            $"dark-fn-value-{System.Guid.NewGuid():N}.dark"
          )
        System.IO.File.WriteAllText(
          file,
          "let inner(n: Int64): Int64 = n + 1\n\ntest viaLambda =\n  [ inner ]\n  |> Stdlib.List.map(fun f -> f(1))\n  |> Stdlib.Test.equal([ 2 ])\n"
        )
        do! run state [ "import"; file; "Tests.FnValue" ]
        System.IO.File.Delete file

        let! line = summaryOf state [ "test"; "run"; "Tests.FnValue" ]
        Expect.equal
          line
          "1 test: 1 passed, 0 failed; 0 ran, 1 cached"
          "the import ran it; nothing changed, so its pass is reused"
        do! fn state "Tests.FnValue.inner" "(n: Int64) : Int64 = (n + 2)"
        do!
          showsAll
            state
            [ "test"; "run"; "Tests.FnValue" ]
            [ "FAIL Tests.FnValue.viaLambda"
              "expected [2], got [3]"
              "0 passed, 1 failed" ]
            "the fn the lambda calls changed, so the test runs again"
        do! discardAll state
      })

let assertionFailureMessagesAlwaysRun =
  instanceTest
    "assertion failure messages are never cached across a type rename"
    (fun state ->
      task {
        do! start state
        let file =
          System.IO.Path.Combine(
            System.IO.Path.GetTempPath(),
            $"dark-assertion-cache-{System.Guid.NewGuid():N}.dark"
          )
        System.IO.File.WriteAllText(
          file,
          """type First = { cacheSafetyField: Int64 }
test equalMessage =
  match
    Stdlib.Test.equal(
      First { cacheSafetyField = 1 },
      First { cacheSafetyField = 2 })
  with
  | Pass -> Stdlib.Test.fail("expected an assertion failure")
  | Fail(messages) ->
    let text = Stdlib.String.join(messages, " ")
    Stdlib.Test.expect(Stdlib.String.contains(text, "First"), "type name changed")
test notEqualMessage =
  match
    Stdlib.Test.notEqual(
      First { cacheSafetyField = 1 },
      First { cacheSafetyField = 1 })
  with
  | Pass -> Stdlib.Test.fail("expected an assertion failure")
  | Fail(messages) ->
    let text = Stdlib.String.join(messages, " ")
    Stdlib.Test.expect(Stdlib.String.contains(text, "First"), "type name changed")
"""
        )
        do! run state [ "import"; file; "Tests.AssertionCache" ]
        System.IO.File.Delete file
        for _ in 1..2 do
          do!
            runsUncached
              state
              [ "test"; "run"; "Tests.AssertionCache" ]
              "2 passed, 0 failed"
              "a passing test can have inspected a failed assertion"
        do!
          run
            state
            [ "rename"
              "Tests.AssertionCache.First"
              "Tests.AssertionCache.Second" ]
        do!
          showsAll
            state
            [ "test"; "run"; "Tests.AssertionCache" ]
            [ "0 passed, 2 failed"; "type name changed" ]
            "the renamed type must change both assertion messages"
        do!
          exits
            state
            [ "test"; "run"; "Tests.AssertionCache" ]
            1L
            "the failures exit nonzero"
        do! discardAll state
      })

/// `Stdlib.Test.group` puts a test in a group: shown, filtered and counted by it.
let groupedTestsShowTheirGroup =
  instanceTest "a test in a group shows and filters by it" (fun state ->
    task {
      do! start state
      let file =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-group-{System.Guid.NewGuid():N}.dark"
        )
      System.IO.File.WriteAllText(
        file,
        """test empty = Stdlib.Test.group("parsing", Stdlib.Test.expect(true, "empty"))
test spaces = Stdlib.Test.group("parsing", Stdlib.Test.expect(false, "spaces"))
test plain = Stdlib.Test.expect(true, "plain")
"""
      )
      do! run state [ "import"; file; "Tests.Grouped" ]
      System.IO.File.Delete file
      do!
        showsAll
          state
          [ "test"; "run"; "--verbose"; "Tests.Grouped" ]
          [ "PASS Tests.Grouped › parsing › empty"
            "FAIL Tests.Grouped › parsing › spaces"
            "PASS Tests.Grouped.plain"
            "3 tests: 2 passed, 1 failed" ]
          "a grouped test shows its group"
      for filter in [ "Tests.Grouped.parsing"; "Tests.Grouped › parsing" ] do
        do!
          showsAll
            state
            [ "test"; "run"; "--verbose"; filter ]
            [ "PASS Tests.Grouped › parsing › empty"
              "2 tests: 1 passed, 1 failed" ]
            $"the filter {filter} picks the group"
      do!
        showsAll
          state
          [ "test"; "count"; "Tests.Grouped" ]
          [ "Tests.Grouped: 3 tests"; "› parsing               2 tests" ]
          "count rolls a group up"
      do! discardAll state
    })

/// Each row of a `Stdlib.Test.table` is its own test, in a group or not: run, counted
/// and filtered.
let tableRowsAreTests =
  instanceTest "each row of a table is its own test" (fun state ->
    task {
      do! start state
      let file =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-table-{System.Guid.NewGuid():N}.dark"
        )
      System.IO.File.WriteAllText(
        file,
        """test lengths =
  [ ("a", 1), ("ab", 2), ("abc", 4) ]
  |> Stdlib.Test.table(fun((s, n)) ->
    Stdlib.Test.expect(Stdlib.String.length(s) == n, "wrong length"))
test halves =
  [ 2, 0 ] |> Stdlib.Test.table(fun n -> Stdlib.Test.expect(4 / n == 2, "not half"))
"""
      )
      do! run state [ "import"; file; "Tests.Table" ]
      System.IO.File.Delete file
      do!
        showsAll
          state
          [ "test"; "run"; "--verbose"; "Tests.Table" ]
          [ "PASS Tests.Table.lengths › (\"a\", 1)"
            "FAIL Tests.Table.lengths › (\"abc\", 4)"
            "  Stdlib.Test.expect(Stdlib.String.length(s) == n, \"wrong length\")"
            "PASS Tests.Table.halves › (2)"
            "FAIL Tests.Table.halves › (0)"
            "error: Cannot divide by 0"
            "5 tests: 3 passed, 2 failed" ]
          "every row reports as its own test"
      for filter in
        [ "Tests.Table.lengths › (\"ab\", 2)"; "Tests.Table.lengths(\"ab\", 2)" ] do
        do!
          showsAll
            state
            [ "test"; "run"; "--verbose"; filter ]
            [ "PASS Tests.Table.lengths › (\"ab\", 2)"
              "1 test: 1 passed, 0 failed" ]
            $"the filter {filter} keeps that row"
      do!
        showsAll
          state
          [ "test"; "count"; "Tests.Table" ]
          [ "Tests.Table: 5 tests"; "› lengths  3 tests"; "› halves   2 tests" ]
          "count reads one test per row"
      let grouped =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-grouped-table-{System.Guid.NewGuid():N}.dark"
        )
      System.IO.File.WriteAllText(
        grouped,
        """test lengths =
  Stdlib.Test.group(
    "strings",
    [ ("a", 1), ("abc", 4) ]
    |> Stdlib.Test.table(fun((s, n)) ->
      Stdlib.Test.expect(Stdlib.String.length(s) == n, "wrong length")))
"""
      )
      do! run state [ "import"; grouped; "Tests.GroupedTable" ]
      System.IO.File.Delete grouped
      do!
        showsAll
          state
          [ "test"; "run"; "--verbose"; "Tests.GroupedTable" ]
          [ "PASS Tests.GroupedTable › strings › lengths › (\"a\", 1)"
            "FAIL Tests.GroupedTable › strings › lengths › (\"abc\", 4)"
            "  Stdlib.Test.expect(Stdlib.String.length(s) == n, \"wrong length\")"
            "2 tests: 1 passed, 1 failed" ]
          "a table in a group shows each row in the group"
      do!
        showsAll
          state
          [ "test"
            "run"
            "--verbose"
            "Tests.GroupedTable › strings › lengths › (\"a\", 1)" ]
          [ "PASS Tests.GroupedTable › strings › lengths › (\"a\", 1)"
            "1 test: 1 passed, 0 failed" ]
          "a filter with the group and arguments keeps that row"
      do!
        showsAll
          state
          [ "test"; "count"; "Tests.GroupedTable" ]
          [ "Tests.GroupedTable: 2 tests (all in Tests.GroupedTable.strings)"
            "› lengths  2 tests" ]
          "count reads one test per row in a group"
      do! discardAll state
    })

let cachedPassesRequireTheSameBuildAndJudge =
  instanceTest "cached passes from another build or judge rerun" (fun state ->
    task {
      do! start state
      do!
        run
          state
          [ "test"; "add"; "Tests.CacheIdentity.passes"; "Stdlib.Test.pass()" ]
      do!
        shows
          state
          [ "test"; "run"; "Tests.CacheIdentity" ]
          "0 ran, 1 cached"
          "`test add` ran it; same build and judge"
      let! key =
        runCliPlain state [ "eval"; "Darklang.Cli.Packages.Test.cacheRuntime()" ]
      let parts = key.Trim().Split(':')
      Expect.equal parts.Length 2 $"build and judge identities: {key}"
      Expect.equal parts[0].Length 64 "the runtime identity is a SHA-256 hash"
      Expect.isTrue (parts[0] |> Seq.forall System.Uri.IsHexDigit) "hex hash"
      let! again =
        runCliPlain state [ "eval"; "Darklang.Cli.Packages.Test.cacheRuntime()" ]
      Expect.equal again key "the build identity survives a new CLI process"
      // Keep a real stored pass, but associate it with another runtime or judge.
      for oldKey in [ "old-build:" + parts[1]; parts[0] + ":old-judge" ] do
        let sql =
          "UPDATE package_test_results "
          + $"SET runtime_hash = '{oldKey}' "
          + $"WHERE runtime_hash = '{key.Trim()}'"
        // Straight into the instance's store from F#: Dark has no SQL to do it with.
        match state with
        | Instance i ->
          let store = System.IO.Path.Combine(i.dir, "data.db")
          use opened = new Tests.CliInstance.Store(store)
          let conn = opened.Connection
          use cmd = conn.CreateCommand()
          cmd.CommandText <- sql
          let moved = cmd.ExecuteNonQuery()
          Expect.isGreaterThan
            moved
            0
            "move the stored pass to an older cache identity"
        | InProcess _ -> failtest "this test runs against an instance"
        do!
          shows
            state
            [ "test"; "run"; "Tests.CacheIdentity" ]
            "1 ran, 0 cached"
            "the old pass cannot be reused"
      do!
        fn
          state
          "Darklang.LanguageTools.PackageManager.Test.Worker.main"
          "(_args: List<String>) : Int64 = 17"
      do!
        shows
          state
          [ "test"; "run"; "--force"; "Tests.CacheIdentity" ]
          "1 passed"
          "the runner uses its worker's exact hash, even if the branch rebinds its name"
      do! discardAll state
    })

/// `test add` authors one test the way `fn` authors one function: a bare body or a whole
/// declaration, into the draft, and it refuses a name that disagrees with its target rather
/// than saving the test under the wrong one.
let testAddAuthorsATest =
  instanceTest "test add authors a test into the draft" (fun state ->
    task {
      do! start state
      do! fn state "Tests.AddT.double" "(n: Int64) : Int64 = (n + n)"
      do!
        shows
          state
          [ "test"
            "add"
            "Tests.AddT.doubles"
            "Tests.AddT.double(4) |> Stdlib.Test.equal(8)" ]
          "Created test Tests.AddT.doubles"
          "a bare body becomes `test doubles = ...`"
      do!
        showsAll
          state
          [ "test"; "run"; "--verbose"; "Tests.AddT" ]
          [ "PASS Tests.AddT.doubles"; "1 passed" ]
          "and it runs"
      do!
        shows
          state
          [ "test"; "run"; "Tests.AddT" ]
          "1 passed, 0 failed; 0 ran, 1 cached"
          "a passing Test.equal is reused"
      do!
        exits
          state
          [ "test"
            "add"
            "Tests.AddT.doubles"
            "test doubles :{} = Tests.AddT.double(4) |> Stdlib.Test.equal(8)" ]
          1L
          "a test cannot declare its own permission ceiling"
      do!
        exits
          state
          [ "test"
            "add"
            "Tests.AddT.doubles"
            "test doubles = Tests.AddT.double(4) |> Stdlib.Test.equal(8)" ]
          0L
          "a complete test declaration is accepted"
      do!
        lacks
          state
          [ "view"; "Tests.AddT.doubles"; "--raw" ]
          ":{}"
          "tests are displayed without independent permission rows"
      do!
        exits
          state
          [ "test"; "add"; "Tests.AddT.other"; "test doubles = Stdlib.Test.pass()" ]
          1L
          "a declaration named differently from its target is refused"
      do! exits state [ "test"; "add" ] 2L "and so is a bare `test add`"
      do! discardAll state
    })

let testRunUsesOneStartingStore =
  instanceTest
    "a test run shares its starting store but never its writes"
    (fun state ->
      task {
        do! start state
        do! run state [ "permissions"; "allow"; "native" ]
        let definition =
          """test startingStore =
  let before = Darklang.LanguageTools.LocalStore.configGet("test.baseline-witness")
  let _ = Darklang.LanguageTools.LocalStore.configSet("test.baseline-witness", "child")
  Stdlib.Test.expect(before == Stdlib.Option.Option.Some("before"), "starting store changed")
"""
        do! run state [ "test"; "add"; "Tests.Baseline.startingStore"; definition ]
        let! hashOutput =
          runCli state [ "hash"; "Tests.Baseline.startingStore"; "--full" ]
        let hash = hashOutput.Trim().Split(' ') |> Array.last
        let expression =
          $"""let hash = Darklang.LanguageTools.ProgramTypes.Hash.Hash("{hash}")
let branch = Darklang.SCM.Branch.mainBranchId
let _ = Darklang.LanguageTools.LocalStore.configSet("test.baseline-witness", "before")
let (first, second) = Darklang.LanguageTools.PackageManager.Test.withStoreSnapshot(branch, 0, fun run ->
  let first = Darklang.LanguageTools.PackageManager.Test.executeInRun(run, branch, hash)
  let _ = Darklang.LanguageTools.LocalStore.configSet("test.baseline-witness", "after")
  let second = Darklang.LanguageTools.PackageManager.Test.executeInRun(run, branch, hash)
  (first, second))
let later = Darklang.LanguageTools.PackageManager.Test.withStoreSnapshot(branch, 0, fun run ->
  Darklang.LanguageTools.PackageManager.Test.executeInRun(run, branch, hash))
let ended = Darklang.LanguageTools.PackageManager.Test.withStoreSnapshot(branch, 0, fun run -> run)
let rejected =
  match Darklang.LanguageTools.PackageManager.Test.executeInRun(ended, branch, hash) with
  | Ok(Fail(messages)) -> Stdlib.String.contains(Stdlib.String.join(messages, " "), "already ended")
  | _ -> false
rejected
&& first == Ok(Stdlib.Test.pass())
&& second == Ok(Stdlib.Test.pass())
&& later == Ok(Stdlib.Test.fail("starting store changed"))
&& Darklang.LanguageTools.LocalStore.configGet("test.baseline-witness") == Stdlib.Option.Option.Some("after")
"""
        do!
          evals
            state
            expression
            "true"
            "one frozen baseline per callback, private writes per test"
        do! discardAll state
      })

let isolatedTestDeclarations =
  instanceTest
    "package tests run in fresh stores by default and retain safe caching"
    (fun state ->
      task {
        do! start state
        let add name body =
          run state [ "test"; "add"; $"Tests.IsolatedDeclaration.{name}"; body ]
        do!
          add
            "writes"
            """test writes =
  let before = Darklang.LanguageTools.LocalStore.configGet("test.isolated-declaration-witness")
  let _ = Darklang.LanguageTools.LocalStore.configSet("test.isolated-declaration-witness", "child")
  Stdlib.Test.equal(before, Stdlib.Option.Option.None)
"""
        do!
          add
            "expected"
            """test expected =
  1 / 0 => raises "Cannot divide by 0"
"""
        do!
          add
            "fails"
            """test fails = Stdlib.Test.fail("isolated assertion detail")
"""
        do! add "pure" """test pure = Stdlib.Test.pass()"""
        do!
          shows
            state
            [ "view"; "Tests.IsolatedDeclaration.expected"; "--raw" ]
            "test expected"
            "isolation needs no extra syntax"
        // each `test add` ran its test, so the pure pass is already cached
        for counts in [ "3 ran, 1 cached"; "3 ran, 1 cached" ] do
          do!
            showsAll
              state
              [ "test"; "run"; "Tests.IsolatedDeclaration" ]
              [ "3 passed, 1 failed"; counts; "isolated assertion detail" ]
              "stateful tests rerun in fresh stores while pure passes may be cached"
        do!
          evals
            state
            "Darklang.LanguageTools.LocalStore.configGet(\"test.isolated-declaration-witness\") == Stdlib.Option.Option.None"
            "true"
            "the child's config did not leak into the parent"
        do! discardAll state
      })

/// Pause workers to check that tests run in parallel without exceeding the limit.
/// When one finishes, the next should start without waiting for the others.
let packageTestsRespectParallelLimit =
  ownStoreTest
    "package tests overlap within the requested worker limit"
    (fun state ->
      task {
        if LibExecution.HostPosix.isPosix then
          do! start state
          let instance =
            match state with
            | Instance i -> i
            | _ -> failtest "requires a disposable CLI instance"
          let source = System.IO.Path.Combine(instance.dir, "parallel.dark")
          // One more case than the widest run's refill, so a runner that refills more
          // than the freed slot has a case to start.
          System.IO.File.WriteAllText(
            source,
            [ 1..4 ]
            |> List.map (fun n ->
              $"""test case{n} =
  let before = Darklang.LanguageTools.LocalStore.configGet("test.parallel-witness")
  let _ = Darklang.LanguageTools.LocalStore.configSet("test.parallel-witness", "child")
  Stdlib.Test.expect(before == Stdlib.Option.Option.None, "another test changed my store")
"""         )
            |> String.concat "\n"
          )
          do! run state [ "import"; source; "Tests.Parallel" ]
          // The runner needs no grants on the saved instance, even to spawn work.
          do! run state [ "permissions"; "clear" ]
          let quote (value : string) = "'" + value.Replace("'", "'\"'\"'") + "'"
          for jobs in [ 1; 2 ] do
            let barriers =
              System.IO.Directory
                .CreateDirectory(
                  System.IO.Path.Combine(instance.dir, $"barriers-{jobs}")
                )
                .FullName
            let wrapper =
              System.IO.Path.Combine(instance.dir, $"worker-barrier-{jobs}")
            writeExecutableScript
              wrapper
              ("#!/bin/sh\nfor arg in \"$@\"; do\n"
               + "  if [ \"$arg\" = \"${HOME}/request.bin\" ]; then\n"
               + "    barrier="
               + quote barriers
               + "\n"
               + "    touch \"$barrier/started-$$\"\n"
               + "    while [ ! -f \"$barrier/release-$$\" ] && [ ! -f \"$barrier/release-all\" ]; do sleep 0.02; done\n"
               + "  fi\ndone\nexec "
               + quote (System.IO.Path.GetFullPath instance.cli)
               + " --cli-under-test "
               + quote wrapper
               + " \"$@\"\n")
            let started () = System.IO.Directory.GetFiles(barriers, "started-*")
            let waitFor count =
              task {
                let deadline = System.Diagnostics.Stopwatch.StartNew()
                while (started ()).Length < count
                      && deadline.Elapsed.TotalSeconds < 120.0 do
                  do! Task.Delay 20
                Expect.equal
                  (started ()).Length
                  count
                  "the expected workers reached the barrier"
              }
            let running =
              runCliWithStatus
                (Instance { instance with cli = wrapper })
                [ "test"
                  "run"
                  "--force"
                  "--jobs"
                  string jobs
                  "Tests.Parallel" ]
            let! barrierError =
              task {
                try
                  do! waitFor jobs
                  do! Task.Delay 200
                  Expect.equal
                    (started ()).Length
                    jobs
                    "no extra worker starts while all slots are occupied"
                  let first =
                    System.IO.Path
                      .GetFileName((started ())[0])
                      .Replace("started-", "release-")
                  System.IO.File.WriteAllText(
                    System.IO.Path.Combine(barriers, first),
                    ""
                  )
                  do! waitFor (jobs + 1)
                  do! Task.Delay 200
                  Expect.equal
                    (started ()).Length
                    (jobs + 1)
                    "only the freed slot is refilled"
                  return None
                with e ->
                  return Some e
              }
            // Always unblock and collect the CLI before the instance is disposed.
            System.IO.File.WriteAllText(
              System.IO.Path.Combine(barriers, "release-all"),
              ""
            )
            let! output, code = running
            match barrierError with
            | Some e -> return raise e
            | None -> ()
            Expect.equal code 0 $"parallel run succeeds: {output}"
            Expect.stringContains
              output
              "4 tests: 4 passed, 0 failed"
              "every declaration runs once"
            Expect.equal (started ()).Length 4 "one worker per test"
          // Ordinary eval still uses the saved deny-all policy. Grant only the
          // read needed for this final check, after all test workers have exited.
          do! run state [ "permissions"; "allow"; "package-read" ]
          do!
            evals
              state
              "Darklang.LanguageTools.LocalStore.configGet(\"test.parallel-witness\") == Stdlib.Option.Option.None"
              "true"
              "test writes did not reach the parent store"
      })

/// A `dark test run` on a store that is not a layer makes one snapshot of it, and every worker's
/// store, a writer's and a nested worker's too, is a layer over that one file: each launches once.
/// The run's own store is never linked to or marked a layer.
let testsShareOneSnapshot =
  ownStoreTest "package tests share one snapshot of a store of its own" (fun state ->
    task {
      if LibExecution.HostPosix.isPosix then
        do! start state
        let instance =
          match state with
          | Instance i -> i
          | _ -> failtest "requires a disposable CLI instance"
        let source = System.IO.Path.Combine(instance.dir, "readers.dark")
        System.IO.File.WriteAllText(
          source,
          [ 1..3 ]
          |> List.map (fun n ->
            $"""test reader{n} =
  Stdlib.Test.expect(Darklang.LanguageTools.LocalStore.configGet("test.reader-witness") == Stdlib.Option.Option.None, "unexpected config")
"""       )
          |> String.concat "\n"
          |> fun readers ->
              readers
              + """
let echo(value: String): String = value

test readerWithChild =
  match Stdlib.Test.Process.run(Stdlib.Test.Process.defaults(), echo, "hello") with
  | Error(message) -> Stdlib.Test.fail(message)
  | Ok(output) -> output.result |> Stdlib.Test.equal(Ok("hello"))

test writer =
  let _ = Darklang.LanguageTools.LocalStore.configSet("test.writer-witness", "written")
  Stdlib.Test.expect(Darklang.LanguageTools.LocalStore.configGet("test.writer-witness") == Stdlib.Option.Option.Some("written"), "write lost")
"""
        )
        do! run state [ "import"; source; "Tests.Readers" ]
        do! run state [ "permissions"; "clear" ]
        let quote (value : string) = "'" + value.Replace("'", "'\"'\"'") + "'"
        let launches =
          System.IO.Directory
            .CreateDirectory(System.IO.Path.Combine(instance.dir, "launches"))
            .FullName
        let own = System.IO.Path.Combine(instance.dir, "data.db")
        let wrapper = System.IO.Path.Combine(instance.dir, "worker-counter")
        writeExecutableScript
          wrapper
          ("#!/bin/sh\nfor arg in \"$@\"; do\n"
           + "  if [ \"$arg\" = \"${HOME}/request.bin\" ]; then\n"
           + "    stat -c %i "
           + quote own
           + " > "
           + quote launches
           + "/own\n"
           + "    store=\"${HOME}/.darklang/data.db\"\n"
           + "    if [ -e \"$store-layer\" ]; then stat -c %i \"$store\" > "
           + quote launches
           + "/layer-$$; fi\n"
           + "    touch "
           + quote launches
           + "/launched-$$\n"
           + "  fi\ndone\nexec "
           + quote (System.IO.Path.GetFullPath instance.cli)
           + " --cli-under-test "
           + quote wrapper
           + " \"$@\"\n")
        let! output, code =
          runCliWithStatus
            (Instance { instance with cli = wrapper })
            [ "test"; "run"; "--force"; "--verbose"; "Tests.Readers" ]
        Expect.equal code 0 $"the run succeeds: {output}"
        Expect.stringContains
          output
          "5 tests: 5 passed, 0 failed"
          "every test passes"
        let files pattern = System.IO.Directory.GetFiles(launches, pattern)
        Expect.equal
          (files "launched-*").Length
          6
          "one worker per test and one for the nested run"
        let inodes =
          files "layer-*"
          |> Array.map (fun f -> System.IO.File.ReadAllText(f).Trim())
        Expect.equal inodes.Length 6 "every worker's store is a layer"
        Expect.equal
          (Array.distinct inodes).Length
          1
          $"every layer links to one file: {inodes}"
        Expect.isFalse
          (System.IO.File.Exists(own + "-layer"))
          "the run's own store is not marked a layer"
        Expect.notEqual
          (System.IO.File
            .ReadAllText(System.IO.Path.Combine(launches, "own"))
            .Trim())
          inodes[0]
          "the layers link to a snapshot, not to the run's own store"
    })

let packageTestsRequireRun =
  instanceTest "test shows help, and test <names> is test run <names>" (fun state ->
    task {
      for args in [ [ "test" ]; [ "test"; "--help" ]; [ "test"; "run"; "--help" ] ] do
        let! output, code = runCliWithStatus state args
        Expect.equal code 0 "help succeeds"
        Expect.stringContains output "Usage: test run" "help names the run command"
        Expect.isFalse (output.Contains "Running:") "help starts no tests"
        Expect.isFalse (output.Contains " ran,") "help reports no test results"
      for args in
        [ [ "test"; "run"; "Tests.NoSuchTestForRunCommand" ]
          [ "test"; "Tests.NoSuchTestForRunCommand" ] ] do
        let! output, code = runCliWithStatus state args
        Expect.equal code 1 "a run with no matching tests fails"
        Expect.stringContains
          output
          "No package tests matched."
          "run reached discovery"
    })

let packageTestJobsRejectInvalidCounts =
  instanceTest "package tests reject invalid worker limits" (fun state ->
    task {
      for args in
        [ [ "--jobs" ]
          [ "--jobs"; "0" ]
          [ "--jobs"; "-1" ]
          [ "--jobs"; "no" ]
          [ "--jobs=0" ] ] do
        let! output, code = runCliWithStatus state ("test" :: "run" :: args)
        Expect.equal
          code
          (if args = [ "--jobs" ] then 2 else 1)
          "invalid limits fail the command"
        Expect.stringContains
          output
          (if args = [ "--jobs" ] then
             "`--jobs` needs a value"
           else
             "--jobs needs a positive whole number")
          "explain the valid input"
        Expect.isFalse
          (output.Contains "Running:")
          "no test starts with invalid options"
    })

/// A test the analysis proves free of effects runs in the runner's process; one with an
/// effect gets a worker. The summary counts the isolated ones.
let pureTestsRunInProcess =
  instanceTest
    "pure tests run in-process and effectful ones in a worker"
    (fun state ->
      task {
        do! start state
        let add name body =
          run state [ "test"; "add"; $"Tests.Routing.{name}"; body ]
        do!
          add
            "pure"
            "Stdlib.List.map([ 1, 2 ], fun x -> x + 1) |> Stdlib.Test.equal([ 2, 3 ])"
        do! add "raises" "1 / 0 => raises \"Cannot divide by 0\""
        do!
          add
            "clock"
            "Stdlib.Test.equal(Stdlib.DateTime.year(Stdlib.DateTime.now()) > 2000, true)"
        let! inProcess =
          summaryOf
            state
            [ "test"
              "run"
              "--force"
              "Tests.Routing.pure"
              "Tests.Routing.raises" ]
        Expect.equal
          inProcess
          "2 tests: 2 passed, 0 failed; 2 ran, 0 cached"
          "pure bodies and expected errors need no worker"
        let! withClock =
          summaryOf state [ "test"; "run"; "--force"; "Tests.Routing" ]
        Expect.equal
          withClock
          "3 tests: 3 passed, 0 failed; 3 ran, 0 cached; 1 isolated"
          "even the clock sends a test to a worker"
        do! discardAll state
      })

let isolatedTestsRejectUnsuccessfulWorkers =
  instanceTest
    "isolated tests reject worker failures and missing results"
    (fun state ->
      task {
        if LibExecution.HostPosix.isPosix then
          do! start state
          do! run state [ "permissions"; "allow"; "native" ]
          let instance =
            match state with
            | Instance i -> i
            | _ -> failtest "requires a disposable CLI instance"
          let file = System.IO.Path.Combine(instance.dir, "worker-tests.dark")
          // Every body asks the terminal or prints, so each runs in a worker rather
          // than in-process; the worker is what this test breaks.
          System.IO.File.WriteAllText(
            file,
            """test passes =
  Stdlib.Cli.Sys.isTerminal(0) |> Stdlib.Test.equal(false)
test fails =
  Stdlib.printLine("{\"Pass\":[]}")
  Stdlib.Test.fail("intentional isolation failure")
test expected =
  (if Stdlib.Cli.Sys.isTerminal(0) then 2 else 1) / 0 => raises "Cannot divide by 0"
"""
          )
          do! run state [ "import"; file; "Tests.WorkerExit" ]
          do!
            exits
              state
              [ "test"; "run"; "--force"; "Tests.WorkerExit.passes" ]
              0L
              "the test passes when its worker exits normally"
          let wrapper = System.IO.Path.Combine(instance.dir, "worker-exits-17")
          let witness = System.IO.Path.Combine(instance.dir, "worker-exits")
          let quote (value : string) = "'" + value.Replace("'", "'\"'\"'") + "'"
          writeExecutableScript
            wrapper
            ("#!/bin/sh\n"
             + quote (System.IO.Path.GetFullPath instance.cli)
             + " --cli-under-test "
             + quote wrapper
             + " \"$@\"\n"
             + "rc=$?\n"
             + "for arg in \"$@\"; do\n"
             + "  if [ \"$arg\" = \"${HOME}/request.bin\" ] && [ \"$rc\" -eq 0 ]; then\n"
             + "    echo 17 >> "
             + quote witness
             + "\n"
             + "    exit 17\n  fi\ndone\nexit \"$rc\"\n")
          let wrapped = Instance { instance with cli = wrapper }
          let! (output, code) =
            runCliWithStatus
              wrapped
              [ "test"; "run"; "--force"; "Tests.WorkerExit" ]
          Expect.equal code 1 "a worker failure must fail the CLI command"
          Expect.stringContains
            output
            "0 passed, 3 failed"
            "passing, failing, and expected-error bodies cannot hide the worker exit"
          Expect.stringContains
            output
            "Isolated test worker exited 17"
            "exit is diagnosed"
          Expect.stringContains
            output
            "intentional isolation failure"
            "assertion failure is preserved"
          Expect.equal
            (System.IO.File.ReadAllLines witness)
            [| "17"; "17"; "17" |]
            "all workers produced a result and then exited unsuccessfully"
          // A worker may exit before writing its result, even with exit code 0.
          // Dark must reject both cases and preserve the diagnostic output.
          for workerExit in [ 0; 23 ] do
            let wrapper =
              System.IO.Path.Combine(instance.dir, $"worker-no-result-{workerExit}")
            writeExecutableScript
              wrapper
              ("#!/bin/sh\nfor arg in \"$@\"; do\n"
               + "  if [ \"$arg\" = \"${HOME}/request.bin\" ]; then\n"
               + "    echo 'worker stdout'\n    echo 'worker stderr' >&2\n"
               + $"    exit {workerExit}\n  fi\ndone\n"
               + "exec "
               + quote (System.IO.Path.GetFullPath instance.cli)
               + " --cli-under-test "
               + quote wrapper
               + " \"$@\"\n")
            let wrapped = Instance { instance with cli = wrapper }
            for target in [ "passes"; "expected" ] do
              let! (output, code) =
                runCliWithStatus
                  wrapped
                  [ "test"; "run"; "--force"; "Tests.WorkerExit." + target ]
              Expect.equal code 1 "a missing result must fail the CLI command"
              for message in
                [ "0 passed, 1 failed"; "worker stdout"; "worker stderr" ] do
                Expect.stringContains output message "missing-result diagnostics"

      })


let testsUseInstancePolicy =
  instanceTest
    "tests use disposable allow-all without changing installation rules"
    (fun state ->
      task {
        do! start state
        let source =
          """let clock(): Bool =
  let _ = Stdlib.DateTime.now()
  true
test direct = Tests.PermissionUse.clock() |> Stdlib.Test.equal(true)
test isolated =
  match Stdlib.Test.Process.run(Stdlib.Test.Process.defaults(), Tests.PermissionUse.clock, ()) with
  | Error(message) -> Stdlib.Test.fail(message)
  | Ok(output) ->
    match output.result with
    | Ok(value) -> value |> Stdlib.Test.equal(true)
    | Error(message) -> Stdlib.Test.fail(message)
"""
        let sourceFile =
          System.IO.Path.Combine(
            System.IO.Path.GetTempPath(),
            $"dark-test-permissions-{System.Guid.NewGuid():N}.dark"
          )
        try
          System.IO.File.WriteAllText(sourceFile, source)
          do!
            exits
              state
              [ "import"; sourceFile; "Tests.PermissionUse" ]
              0L
              "author functions and their tests"
        finally
          System.IO.File.Delete sourceFile
        let selected =
          [ "test"
            "run"
            "--force"
            "Tests.PermissionUse.direct"
            "Tests.PermissionUse.isolated" ]
        do!
          shows
            state
            selected
            "2 passed, 0 failed"
            "ordinary and isolated tests inherit test grants without approvals"
        do! exits state selected 0L "test defaults allow both calls"
        do! run state [ "permissions"; "deny"; "clock" ]
        let! savedPolicy = runCliPlain state [ "permissions"; "list" ]
        do!
          shows
            state
            selected
            "2 passed, 0 failed"
            "test workers have their own disposable allow-all policy"
        let! afterTests = runCliPlain state [ "permissions"; "list" ]
        Expect.equal afterTests savedPolicy "tests do not rewrite saved rules"
        do!
          shows
            state
            [ "eval"; "Tests.PermissionUse.clock()" ]
            "explicitly denied"
            "ordinary eval still uses installation denies"
        do!
          exits
            state
            [ "eval"; "Tests.PermissionUse.clock()" ]
            1L
            "eval stays denied"
        do! discardAll state
      })

/// A process denial for an unapproved function gives the approve line for the exact argv, quoted
/// so a shell substitution in it stays literal.
let processDenialOffersAnyArguments =
  instanceTest "a process denial gives the exact approve line" (fun state ->
    task {
      do! start state
      let dir =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-proc-deny-{System.Guid.NewGuid():N}"
        )
      System.IO.Directory.CreateDirectory dir |> ignore
      let sourceFile = System.IO.Path.Combine(dir, "runner.dark")
      try
        System.IO.File.WriteAllText(
          sourceFile,
          "let go(): UInt8 =\n"
          + "  match Stdlib.Cli.Process.run(\"/bin/echo\", [ \"$(printf injected)\" ]) with\n"
          + "  | Ok(out) -> out.exitCode\n"
          + "  | Error(_) -> 1\n"
        )
        do!
          exits
            state
            [ "import"; sourceFile; "Tests.ProcDeny" ]
            0L
            "author the runner"
        let call = [ "eval"; "Tests.ProcDeny.go()" ]
        do!
          shows
            state
            call
            "approve --for Tests.ProcDeny.go 'process '\\''/bin/echo'\\'' '\\''$(printf injected)'\\'''"
            "the exact command quotes shell substitution literally"
      finally
        System.IO.Directory.Delete(dir, true)
      do! discardAll state
    })

/// An entry approval authorizes both opening a file and subsequent descriptor
/// reads. Another name for identical code receives no grant from that approval.
let approvedFunctionReadsAFile =
  instanceTest "an approved function reads a file it opens" (fun state ->
    task {
      do! start state
      let dir =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-fd-read-{System.Guid.NewGuid():N}"
        )
      System.IO.Directory.CreateDirectory dir |> ignore
      let file = System.IO.Path.Combine(dir, "a.txt")
      System.IO.File.WriteAllText(file, "read through an fd")
      let source =
        """let readIt(path: String): String =
  match Stdlib.Cli.File.readText(path) with
  | Ok(text) -> text
  | Error(_) -> "could not read"
let readToo(path: String): String =
  match Stdlib.Cli.File.readText(path) with
  | Ok(text) -> text
  | Error(_) -> "could not read"
"""
      let sourceFile = System.IO.Path.Combine(dir, "reader.dark")
      try
        System.IO.File.WriteAllText(sourceFile, source)
        do!
          exits
            state
            [ "import"; sourceFile; "Tests.FdRead" ]
            0L
            "author the readers"
        let call name = [ "eval"; $"Tests.FdRead.{name}(\"{file}\")" ]
        do!
          shows
            state
            (call "readIt")
            "`Tests.FdRead.readIt` has no remembered approval"
            "an unapproved function is denied"
        do!
          run
            state
            [ "permissions"
              "approve"
              "Tests.FdRead.readIt"
              $"file read {dir}"
              "--yes" ]
        do!
          shows
            state
            (call "readIt")
            "read through an fd"
            "the approved function opens and reads the file"
        do! exits state (call "readIt") 0L "the approved read succeeds"
        do!
          shows
            state
            (call "readToo")
            "`Tests.FdRead.readToo` has no remembered approval"
            "a function nobody approved is still denied"
        do! exits state (call "readToo") 1L "the unapproved read fails"
      finally
        System.IO.Directory.Delete(dir, true)
      do! discardAll state
    })

/// `run` takes a package function's name where it takes a script path: the arguments come in
/// as a `List<String>`, and the Int64 it returns is the exit code.
let runCallsAPackageFunctionByName =
  instanceTest "run calls a package function by name" (fun state ->
    task {
      do! start state
      let dir =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-run-fn-{System.Guid.NewGuid():N}"
        )
      System.IO.Directory.CreateDirectory dir |> ignore
      let source =
        """let main(args: List<String>): Int64 =
  match args with
  | [ "add", item ] ->
    Stdlib.printLine("added " + item)
    0
  | _ -> 2
let hello(): Unit = Stdlib.printLine("hello")
let sub(x: Int64, y: Int64): Int64 = x - y
"""
      let sourceFile = System.IO.Path.Combine(dir, "app.dark")
      try
        System.IO.File.WriteAllText(sourceFile, source)
        do!
          exits
            state
            [ "import"; sourceFile; "Tests.RunFn" ]
            0L
            "author the program"
        do!
          run
            state
            [ "permissions"; "approve"; "Tests.RunFn.main"; "stdout"; "--yes" ]
        do!
          run
            state
            [ "permissions"; "approve"; "Tests.RunFn.hello"; "stdout"; "--yes" ]
        do!
          shows
            state
            [ "run"; "Tests.RunFn.main"; "add"; "milk" ]
            "added milk"
            "the arguments reach the function"
        do!
          exits
            state
            [ "run"; "Tests.RunFn.main"; "remove" ]
            2L
            "its result is the exit code"
        do!
          shows
            state
            [ "run"; "Tests.RunFn.hello" ]
            "hello"
            "a function that takes nothing"
        do!
          shows
            state
            [ "run"; "Tests.RunFn.hello"; "x" ]
            "takes no arguments"
            "arguments to a function that takes none are refused"
        do!
          shows
            state
            [ "run"; "Tests.RunFn.nope" ]
            "No script file or function named Tests.RunFn.nope"
            "a name that is neither"
        do!
          shows
            state
            [ "run"; "Tests.RunFn.sub"; "1"; "2" ]
            "Tests.RunFn.sub takes (x: Int64, y: Int64); `run` passes the words as a List<String>.\n  hint: call it with: dark eval 'Tests.RunFn.sub(…)'"
            "other parameters are refused with the signature"
        do!
          exits
            state
            [ "run"; "Tests.RunFn.sub"; "1"; "2" ]
            1L
            "and the refusal fails"
      finally
        System.IO.Directory.Delete(dir, true)
      do! discardAll state
    })

/// The start of a Dark `eval` line with `branch`, `modules` and an item `page` in
/// <paramref name="modules"/>, as the workspace's side panel builds it.
let private pageIn (modules : List<string>) : string =
  let path = modules |> List.map (fun m -> $"\"{m}\"") |> String.concat ", "
  "let branch = Darklang.SCM.PackageOps.currentBranch() in "
  + $"let modules = [ {path} ] in "
  + "let page = Darklang.Cli.Workspace.ItemPage { branchId = branch, accountId = Stdlib.Option.Option.None, modules = modules, values = Stdlib.Dict.empty, width = 100 } in "

let private itemOf (name : string) (kind : string) : string =
  $"Darklang.Cli.Workspace.BodyItem {{ name = \"{name}\", kind = \"{kind}\", isModule = false, desc = \"\" }}"

/// A module lists its tests as items of their own, and a test's page shows its source and
/// result, and a function's page its tests. A test must not fall through to "value", look
/// itself up as a value and show "(not found)".
let workspaceShowsTests =
  instanceTest "the workspace lists tests and shows them on item pages" (fun state ->
    task {
      let floatTests = [ "Darklang"; "Stdlib"; "Float64"; "Tests" ]
      let testItem = itemOf "ceiling" "test"
      let fnItem = itemOf "ceiling" "fn"
      do!
        evals
          state
          ((pageIn floatTests)
           + "Stdlib.List.map(Darklang.Cli.Workspace.loadItems(branch, Darklang.Cli.Packages.moduleAt(modules)), fun it -> it.kind + \":\" + it.name)")
          "test:ceiling"
          "a module's tests are items of kind test"
      do!
        evals
          state
          ((pageIn floatTests)
           + $"Stdlib.String.join(Darklang.Cli.Workspace.inspectPageLines(page, {testItem}), \"\\n\")")
          "test ceiling ="
          "a test's page shows its source"
      do!
        evals
          state
          ((pageIn floatTests)
           + $"Darklang.Cli.Workspace.itemMeta(branch, {testItem}, Darklang.Cli.Packages.Query.searchExactMatch(branch, modules, \"ceiling\"))")
          "test ·"
          "and the meta line calls it a test"
      // The workspace runs as trusted CLI code. This eval-based test needs explicit access to the
      // policy metadata read by the item page.
      do! run state [ "permissions"; "allow"; "native" ]
      do!
        evals
          state
          ((pageIn [ "Darklang"; "Stdlib"; "Float64" ])
           + $"Darklang.Cli.Workspace.inspectPage(page, {fnItem}) "
           + "|> Stdlib.List.map(fun line -> line.links) |> Stdlib.List.flatten "
           + "|> Stdlib.List.filter(fun link -> link.target.kind == \"test\") "
           + "|> Stdlib.List.map(fun link -> Darklang.Cli.Workspace.refName(link.target))")
          "Darklang.Stdlib.Float64.Tests.ceiling"
          "a function's page links to the tests that call it"
    })


// ─── authoring ────────────────────────────────────────────────────────────

let authoringRoundTrips =
  instanceTest "what you author is what you read back" (fun state ->
    task {
      do! start state
      do! fn state "Tests.Round.answer" "() : Int64 = 42"
      do!
        shows
          state
          [ "view"; "Tests.Round.answer" ]
          "42"
          "view shows what was just authored"
      do! evals state "Tests.Round.answer()" "42" "and it runs"
      do! shows state [ "hash"; "Tests.Round.answer" ] "fn " "and it has a hash"
      do! discardAll state
    })

let valuesRoundTrip =
  instanceTest "a value round-trips too" (fun state ->
    task {
      do! start state
      do! value state "Tests.Round.eleven" "11"
      do! evals state "Tests.Round.eleven" "11" "the value is readable by name"
      do! discardAll state
    })

/// `delete` retires an item rather than unbinding the name: the log is append-only,
/// and something that called it yesterday still has to resolve. So the observable
/// effect is the deprecation badge, and `restore` takes it off again.
let deleteAndRestore =
  instanceTest "delete retires an item, restore brings it back" (fun state ->
    task {
      do! start state
      do! fn state "Tests.Retire.f" "() : Int64 = 50505"
      do! commit state "add f"
      do! evals state "Tests.Retire.f()" "50505" "it runs before the delete"

      do!
        showsAnyCase
          state
          [ "delete"; "Tests.Retire.f"; "-y" ]
          "deleted"
          "delete says what it did"
      do!
        showsAnyCase
          state
          [ "view"; "Tests.Retire.f" ]
          "deprecated"
          "the item is marked retired"
      do!
        evals
          state
          "Tests.Retire.f()"
          "50505"
          "and it still runs, because callers still resolve it"

      // A Deprecate binds no name, so a `status` that counts only bindings calls this clean while
      // the op sits in the draft, waiting to be swept into the next commit.
      do!
        lacks
          state
          [ "status" ]
          "clean"
          "an uncommitted deprecation is not a clean tree"
      do!
        shows
          state
          [ "status" ]
          "no changed names"
          "and status says what kind of op it is"

      do!
        showsAnyCase
          state
          [ "restore"; "Tests.Retire.f"; "-y" ]
          "undeprecated"
          "restore takes it back"
      do!
        lacksAnyCase
          state
          [ "view"; "Tests.Retire.f" ]
          "deprecated"
          "and the mark is gone"
      do! discardAll state
    })

let deleteRefusesWhatIsNotThere =
  instanceTest "delete refuses a name that holds nothing" (fun state ->
    task {
      do!
        refuses
          state
          [ "delete"; "Tests.Nope.nope"; "-y" ]
          "No item or module named Tests.Nope.nope was found."
          "deleted"
          "delete says what it looked for"
    })

let deprecateAndUndeprecate =
  instanceTest "deprecate marks an item, undeprecate clears it" (fun state ->
    task {
      do! start state
      do! fn state "Tests.Dep.old" "() : Int64 = 1"
      do! commit state "add old"

      do! deprecate state "Tests.Dep.old"
      do!
        showsAnyCase
          state
          [ "view"; "Tests.Dep.old" ]
          "deprecated"
          "the badge shows on the item"
      do! evals state "Tests.Dep.old()" "1" "a deprecated item still runs"

      do! run state [ "undeprecate"; "Tests.Dep.old" ]
      do!
        lacksAnyCase
          state
          [ "view"; "Tests.Dep.old" ]
          "deprecated"
          "and the badge goes away again"
      do! discardAll state
    })

/// A doc comment is not behaviour, so editing one leaves the item's hash alone -- which means the
/// edit cannot ride on an `AddFn` (ops are content-addressed, so that op IS the earlier one and
/// folds to nothing) and rides on an `UpdateDoc` instead.
let aDocOnlyEditKeepsTheVersionAndStillLands =
  instanceTest
    "editing only the docs changes the docs and nothing else"
    (fun state ->
      task {
        do! start state
        do! fn state "Tests.Docs.f" "() : Int64 = 7"
        do! fn state "Tests.Docs.caller" "(): Int64 = Tests.Docs.f() + 1"
        do! commit state "add f and its caller"

        let! before = runCliPlain state [ "hash"; "Tests.Docs.f" ]

        do! fn state "Tests.Docs.f" "/// Returns seven.\nlet f(): Int64 =\n  7"

        let! after = runCliPlain state [ "hash"; "Tests.Docs.f" ]
        Expect.equal
          after
          before
          $"the version did not move, got {after} from {before}"

        do!
          shows
            state
            [ "view"; "Tests.Docs.f" ]
            "Returns seven"
            "and the new text is what you read"
        do! shows state [ "ops" ] "UpdateDoc" "the op log says what happened"
        do! dirty state "an uncommitted doc edit is not a clean tree"
        do! evals state "Tests.Docs.caller()" "8" "its caller is untouched"

        do! commit state "document f"
        do!
          shows
            state
            [ "view"; "Tests.Docs.f" ]
            "Returns seven"
            "and it survives the commit"
        do! discardAll state
      })

/// The other half: a doc edit made on a branch is the branch's opinion until it merges.
let aBranchesDocEditStaysOnTheBranch =
  instanceTest
    "a doc edit on a branch is invisible to main until it merges"
    (fun state ->
      task {
        do! start state
        do! fn state "Tests.DocsBr.f" "() : Int64 = 3"
        do! fn state "Tests.DocsBr.f" "/// Main's wording.\nlet f(): Int64 =\n  3"
        do! commit state "add f, documented"

        do! switch state "docsbr"
        do!
          fn
            state
            "Tests.DocsBr.f"
            "/// The branch's wording.\nlet f(): Int64 =\n  3"
        do!
          shows
            state
            [ "view"; "Tests.DocsBr.f" ]
            "branch's wording"
            "the branch reads its own"
        do! commit state "reword"

        do! onMain state
        do!
          shows
            state
            [ "view"; "Tests.DocsBr.f" ]
            "Main's wording"
            "main still reads main's"
        do!
          lacks
            state
            [ "view"; "Tests.DocsBr.f" ]
            "branch's wording"
            "and not the branch's"

        do! merge state "docsbr"
        do!
          shows
            state
            [ "view"; "Tests.DocsBr.f" ]
            "branch's wording"
            "the merge brings it over"
        do! discardAll state
      })

/// The nested targets.
///
/// A record field's, an enum case's and a parameter's doc are all outside the identity hash, so an
/// edit to one alone leaves the item's version exactly where it was. `UpdateDoc` carries it; the
/// CLI must not answer "unchanged: nothing saved". Each is asserted separately because each reaches
/// a different part of the declaration.
let aFieldsDocEditLands =
  instanceTest "editing only a record field's doc saves it" (fun state ->
    task {
      do! start state
      do!
        run
          state
          [ "type"
            "Tests.FieldDocs.Coord"
            "{\n  /// how far along\n  alongwards: Int64\n}" ]
      do! commit state "add Coord"

      let! before = runCliPlain state [ "hash"; "Tests.FieldDocs.Coord" ]

      do!
        run
          state
          [ "type"
            "Tests.FieldDocs.Coord"
            "{\n  /// distance along the axis\n  alongwards: Int64\n}" ]

      let! after = runCliPlain state [ "hash"; "Tests.FieldDocs.Coord" ]
      Expect.equal
        after
        before
        $"the version did not move, got {after} from {before}"

      do!
        shows
          state
          [ "view"; "Tests.FieldDocs.Coord" ]
          "distance along the axis"
          "the field's new wording is what you read"
      do!
        shows
          state
          [ "ops" ]
          "UpdateDoc Tests.FieldDocs.Coord field"
          "and the op names the NAME and WHICH part of it"
      do! dirty state "an uncommitted field-doc edit is not a clean tree"
      do! commit state "reword the field"
      do!
        shows
          state
          [ "view"; "Tests.FieldDocs.Coord" ]
          "distance along the axis"
          "and it survives the commit"
      do! discardAll state
    })

let anEnumCasesDocEditLands =
  instanceTest "editing only an enum case's doc saves it" (fun state ->
    task {
      do! start state
      do!
        run
          state
          [ "type"
            "Tests.CaseDocs.Signal"
            "| /// stop here\n  Halting\n| /// carry on\n  Proceeding" ]
      do! commit state "add Signal"

      let! before = runCliPlain state [ "hash"; "Tests.CaseDocs.Signal" ]

      do!
        run
          state
          [ "type"
            "Tests.CaseDocs.Signal"
            "| /// come to a full stop\n  Halting\n| /// carry on\n  Proceeding" ]

      let! after = runCliPlain state [ "hash"; "Tests.CaseDocs.Signal" ]
      Expect.equal
        after
        before
        $"the version did not move, got {after} from {before}"

      do!
        shows
          state
          [ "view"; "Tests.CaseDocs.Signal" ]
          "come to a full stop"
          "the case's new wording is what you read"
      do!
        shows
          state
          [ "ops" ]
          "UpdateDoc Tests.CaseDocs.Signal case"
          "and the op names the NAME and WHICH case"
      do! discardAll state
    })

/// A parameter's doc, which is the one addressed by POSITION rather than by name: a parameter name
/// is not in the identity hash, so two functions differing only in their parameter names are one
/// item and a name would not identify anything.
let aParametersDocEditLands =
  instanceTest "editing only a parameter's doc saves it" (fun state ->
    task {
      do! start state
      do!
        fn
          state
          "Tests.ParamDocs.scale"
          "/// scales\nlet scale(/// the multiplier\n           factorly: Int64): Int64 =\n  factorly"
      do! commit state "add scale"

      let! before = runCliPlain state [ "hash"; "Tests.ParamDocs.scale" ]

      do!
        fn
          state
          "Tests.ParamDocs.scale"
          "/// scales\nlet scale(/// what to multiply by\n           factorly: Int64): Int64 =\n  factorly"

      let! after = runCliPlain state [ "hash"; "Tests.ParamDocs.scale" ]
      Expect.equal
        after
        before
        $"the version did not move, got {after} from {before}"

      do!
        shows
          state
          [ "view"; "Tests.ParamDocs.scale" ]
          "what to multiply by"
          "the parameter's new wording is what you read"
      do!
        shows
          state
          [ "ops" ]
          "parameter 1"
          "and the op names the parameter by position, since its name is not identity"
      do! discardAll state
    })


/// Two people writing different prose for one doc, neither having seen the other's.
///
/// `previous` is what makes this detectable: an incoming doc op that names a text this store never
/// held was not written on top of what we hold. The newer text still wins, so the store stays
/// usable, and the record is what keeps the loser's words findable instead of gone.
///
/// The op is authored here rather than synced because the sync gates cover the transport; what
/// needs asserting is the FOLD's answer, which is the same either way.
/// The reason docs are scoped to a NAME rather than to content.
///
/// Ten `ParseError` types in the stdlib are literally one item: same declaration, so one hash. What
/// `Int64.ParseError` means is not what `UInt64.ParseError` means, so one doc for the item cannot
/// be right. A doc edit at one name must not be visible at the other.
let twoNamesHoldingOneItemHaveTheirOwnDocs =
  instanceTest "two names holding one item document it separately" (fun state ->
    task {
      do! start state
      do! fn state "Tests.DocOne.f" "() : Int64 = 5301"
      do! fn state "Tests.DocTwo.f" "() : Int64 = 5301"
      do! commit state "one body, two names"

      // Same body, so ONE item: this is the premise, not an accident of the fixture.
      let! one = runCliPlain state [ "hash"; "Tests.DocOne.f" ]
      let! two = runCliPlain state [ "hash"; "Tests.DocTwo.f" ]
      Expect.equal two one $"the two names hold one item, got {one} and {two}"

      do!
        fn
          state
          "Tests.DocOne.f"
          "/// what the first name means\nlet f(): Int64 =\n  5301"

      do!
        shows
          state
          [ "view"; "Tests.DocOne.f" ]
          "what the first name means"
          "the name that was edited says the new thing"
      do!
        lacks
          state
          [ "view"; "Tests.DocTwo.f" ]
          "what the first name means"
          "and the other name holding the same item does not"

      do! commit state "document the first name"
      do!
        lacks
          state
          [ "view"; "Tests.DocTwo.f" ]
          "what the first name means"
          "still not, once committed"
      do! discardAll state
    })


/// A function's hash leaves out its parameter names, so these three names hold one stored body.
let eachNameShowsItsOwnParameterNames =
  instanceTest
    "names holding one fn each show their own parameter names"
    (fun state ->
      task {
        do! start state
        do!
          fn
            state
            "Tests.ParamsOne.add"
            "(earg1: Int64, earg2: Int64): Int64 = earg1 + earg2"
        do! fn state "Tests.ParamsTwo.add" "(a: Int64, b: Int64): Int64 = a + b"
        do! fn state "Tests.ParamsThree.add" "(x: Int64, y: Int64): Int64 = x + y"

        let! one = runCliPlain state [ "hash"; "Tests.ParamsOne.add" ]
        let! two = runCliPlain state [ "hash"; "Tests.ParamsTwo.add" ]
        Expect.equal two one $"the names hold one item, got {one} and {two}"

        do!
          shows
            state
            [ "view"; "Tests.ParamsTwo.add" ]
            "let add(a: Int64, b: Int64): Int64 =\n  a + b"
            "the second name shows a and b"
        do!
          shows
            state
            [ "view"; "Tests.ParamsThree.add" ]
            "let add(x: Int64, y: Int64): Int64 =\n  x + y"
            "the third shows x and y"
        do!
          shows
            state
            [ "view"; "Tests.ParamsOne.add" ]
            "let add(earg1: Int64, earg2: Int64): Int64 =\n  earg1 + earg2"
            "the first keeps its own"

        do! commit state "one body, three names"
        do!
          shows
            state
            [ "view"; "Tests.ParamsTwo.add" ]
            "a + b"
            "and the names survive the commit"
        do! discardAll state
      })

let aSecondNameForAFnSaysSo =
  instanceTest "saving a fn another name already holds says so" (fun state ->
    task {
      do! start state
      do! fn state "Tests.SameOne.f" "(a: Int64): Int64 = a * 5303"
      do!
        shows
          state
          [ "fn"; "Tests.SameTwo.g"; "(n: Int64): Int64 = n * 5303" ]
          "Created function Tests.SameTwo.g (same code as Tests.SameOne.f, stored once)"
          "the save names the other name"
      do! discardAll state
    })

/// The stored body is the first name's, binders included, so a later name's parameter name can
/// clash with one of them. Then that name keeps the declared names rather than read wrong.
let aParameterNameTheBodyBindsIsNotSubstituted =
  instanceTest
    "a parameter name that the body binds is not substituted"
    (fun state ->
      task {
        do! start state
        do! fn state "Tests.Capture.f" "(a: Int64): Int64 = let x = 5305 in a + x"
        do! fn state "Tests.Capture.g" "(x: Int64): Int64 = let y = 5305 in x + y"
        do!
          shows
            state
            [ "view"; "Tests.Capture.g" ]
            "let g(a: Int64): Int64"
            "x would be captured by the let, so g shows a"
        do! evals state "Tests.Capture.g(1)" "5306" "and it still runs"
        do! discardAll state
      })


let twoWordingsForOneDocRecordAConflict =
  instanceTest
    "a doc edit made against a text this store never had is a conflict"
    (fun state ->
      task {
        do! start state
        do!
          fn
            state
            "Tests.DocClash.f"
            "/// ours, written here\nlet f(): Int64 =\n  5101"
        do! commit state "add f, documented"

        // What a peer's op looks like on arrival: it names a predecessor nobody here ever wrote.
        let theirs =
          "Darklang.SCM.PackageOps.add(Darklang.SCM.Branches.current(), [Darklang.LanguageTools.ProgramTypes.PackageOp.UpdateDoc(Darklang.LanguageTools.ProgramTypes.PackageLocation.Fn(Darklang.LanguageTools.ProgramTypes.ItemLocation { owner = \"Tests\", modules = [\"DocClash\"], name = \"f\" }), Darklang.LanguageTools.ProgramTypes.DocPart.WholeItem, \"theirs, written somewhere else\", Stdlib.Option.Option.Some(Darklang.LanguageTools.ProgramTypes.hashOfText(\"a text this store never had\")), Stdlib.Option.Option.None)])"
          + ""
          + ""
          + ""
          + ""
          + ""
          + ""
          + ""

        do! run state [ "eval"; theirs ]

        do!
          shows
            state
            [ "view"; "Tests.DocClash.f" ]
            "theirs, written somewhere else"
            "the newer wording wins, so the store stays usable"
        do!
          showsAll
            state
            [ "conflicts" ]
            [ "Tests.DocClash.f"; "neither made from the other" ]
            "and the divergence is recorded rather than swallowed"

        // A doc divergence has no side to take -- both candidates are TEXT -- so `override` says so
        // instead of trying to bind a name to the hash of a sentence.
        // THIS conflict's id, not the first one listed: every CLI test shares one store, and the
        // doc tests above leave their own divergences in it.
        let! listed = runCliPlain state [ "conflicts" ]

        let id =
          listed.Split('\n')
          |> Array.filter (fun line -> line.Contains "Tests.DocClash.f")
          |> Array.tryHead
          |> Option.defaultWith (fun () ->
            Tests.failtestf
              "no conflict listed for Tests.DocClash.f, got: %s"
              listed)
          |> fun line -> line.Split('#') |> Array.item 1
          |> fun rest -> rest.Split(' ') |> Array.head

        // The review screen shows the two SENTENCES. A hash of a sentence tells a reader nothing
        // they can choose between, and choosing is the point of the screen.
        do!
          showsAll
            state
            [ "conflicts"; "show"; id ]
            [ "two wordings"
              "ours, written here"
              "theirs, written somewhere else" ]
            "both wordings are on the screen you choose from"

        // Taking a side SAYS the chosen wording: it authors the op, so the choice syncs and holds.
        do!
          shows
            state
            [ "conflicts"; "override"; id; "A" ]
            "now says"
            "override takes one of the two wordings"
        do!
          shows
            state
            [ "view"; "Tests.DocClash.f" ]
            "ours, written here"
            "and the name says what was chosen"

        // Settled, and ASSERTED settled: this test deliberately puts a divergence in a store every
        // other CLI test shares, so leaving one behind is leaving a landmine.
        do! lacks state [ "conflicts" ] id "and it is gone from the pending list"
        do! discardAll state
      })


/// Writing a declaration without a `///` does not wipe the doc that is there.
///
/// Content is shared: two functions with the same body are ONE item, and a doc is said about the
/// item. So omitting a doc comment cannot mean "nobody's words apply any more" -- it means this
/// author did not write any.
let authoringWithoutADocDoesNotClearOne =
  instanceTest
    "saving a declaration with no doc comment leaves the existing one alone"
    (fun state ->
      task {
        do! start state
        do!
          fn state "Tests.DocKeep.f" "/// what it is for\nlet f(): Int64 =\n  5201"
        do! commit state "add f, documented"

        do! fn state "Tests.DocKeep.f" "() : Int64 = 5201"
        do!
          shows
            state
            [ "view"; "Tests.DocKeep.f" ]
            "what it is for"
            "the doc survives a save that did not mention it"
        do! discardAll state
      })


/// Re-authoring the same source before committing, which is what an editor's save button does.
///
/// A rebind to the hash a name already holds folds to nothing -- no new `locations` row -- so the
/// draft ends with two namings and only the FIRST wrote anything. Collapse keeps one naming per
/// name at commit, and keeping the wrong one of those two deleted the only row: the commit
/// reported success and the function stopped existing.
let reAuthoringTheSameSourceSurvivesTheCommit =
  instanceTest
    "authoring the same source twice, then committing, keeps the name"
    (fun state ->
      task {
        do! start state
        do! fn state "Tests.Twice.f" "() : Int64 = 4901"
        do! fn state "Tests.Twice.f" "() : Int64 = 4901"
        do! commit state "add f, said twice"

        do!
          shows
            state
            [ "view"; "Tests.Twice.f" ]
            "4901"
            "the name still holds what was authored"
        do! evals state "Tests.Twice.f()" "4901" "and it still runs"
        do! discardAll state
      })

/// The other half of the same rule: when the hash really does move and move back inside one draft,
/// the LAST naming is the one that wrote the live row, and it is the one to keep.
let aVersionMovedAndMovedBackKeepsTheLastNaming =
  instanceTest
    "editing a function and putting it back, then committing, keeps the version put back"
    (fun state ->
      task {
        do! start state
        do! fn state "Tests.ThereAndBack.f" "() : Int64 = 4902"
        do! fn state "Tests.ThereAndBack.f" "() : Int64 = 4903"
        do! fn state "Tests.ThereAndBack.f" "() : Int64 = 4902"
        do! commit state "there and back"

        do!
          evals
            state
            "Tests.ThereAndBack.f()"
            "4902"
            "the name holds the version it was put back to"
        do! discardAll state
      })


let renameIsVisibleToEverythingThatReads =
  instanceTest
    "a renamed item is readable at its new name, by every reader"
    (fun state ->
      task {
        do! start state
        do! fn state "Tests.Ren.before" "() : Int64 = 3"
        do! commit state "add before"
        do! run state [ "rename"; "Tests.Ren.before"; "Tests.Ren.after" ]

        do!
          shows
            state
            [ "view"; "Tests.Ren.after" ]
            "3"
            "view finds it at the new name"
        do! shows state [ "hash"; "Tests.Ren.after" ] "fn " "hash does too"
        do! evals state "Tests.Ren.after()" "3" "and it runs there"
        do!
          shows
            state
            [ "view"; "Tests.Ren.before" ]
            "Not found"
            "the old name holds nothing"
        do! discardAll state
      })


let tests : List<Test> =
  [ testsFollowEditsAcrossOwners
    failedRunsPrintTheirSeed
    cachedTestsRerunWhenWhatTheyUseChanges
    failuresThatRenderShowInViews
    cachedPassesStayOnTheirBranch
    passingEqualIsReused
    testsWithoutPurityProofAlwaysRun
    newImplsRerunPasses
    storeReadingPassesFollowTheStore
    passesThroughFnValuesFollowTheirCode
    settingReadingPassesAlwaysRun
    assertionFailureMessagesAlwaysRun
    groupedTestsShowTheirGroup
    tableRowsAreTests
    cachedPassesRequireTheSameBuildAndJudge
    testAddAuthorsATest
    testRunUsesOneStartingStore
    isolatedTestDeclarations
    packageTestsRespectParallelLimit
    testsShareOneSnapshot
    packageTestsRequireRun
    packageTestJobsRejectInvalidCounts
    pureTestsRunInProcess
    isolatedTestsRejectUnsuccessfulWorkers
    testsUseInstancePolicy
    approvedFunctionReadsAFile
    processDenialOffersAnyArguments
    runCallsAPackageFunctionByName
    upgradeRestoresSeedOperationKinds
    workspaceShowsTests
    authoringRoundTrips
    valuesRoundTrip
    deleteAndRestore
    deleteRefusesWhatIsNotThere
    deprecateAndUndeprecate
    renameIsVisibleToEverythingThatReads
    aDocOnlyEditKeepsTheVersionAndStillLands
    aFieldsDocEditLands
    anEnumCasesDocEditLands
    aParametersDocEditLands
    aBranchesDocEditStaysOnTheBranch
    reAuthoringTheSameSourceSurvivesTheCommit
    aVersionMovedAndMovedBackKeepsTheLastNaming
    twoNamesHoldingOneItemHaveTheirOwnDocs
    eachNameShowsItsOwnParameterNames
    aSecondNameForAFnSaysSo
    aParameterNameTheBodyBindsIsNotSubstituted
    twoWordingsForOneDocRecordAConflict
    authoringWithoutADocDoesNotClearOne ]
