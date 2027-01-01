# Package tests

Tests are package items, alongside functions, types and values. Their bodies run through the existing interpreter. Dark code discovers tests, judges their results and reports what happened; F# handles storage, execution and process isolation.

This is a guide to the design and the main parts of the implementation. See [Unit tests](unittests.md) for commands, CI setup and the F# tests.

## From a declaration to a stored test

```text
test declaration -> WrittenTypes -> PT.PackageTest -> AddTest + SetName -> package store
```

We added `PT.PackageTest` to store the test's body, description and any expected
error.

A test is its own kind of package item. It can depend on functions, types and
values, but nothing can call a test as a function.

Most tests return `Stdlib.Test.Result.Pass` or `Fail`. A test using `=> raises`
passes when the body raises the expected error. If the body returns a value
instead, the test fails.

When a test also needs to check what its function printed, it can return
`check |> Test.withStdout("line\n")`. The runner compares the test's complete
stdout, including order and newlines, as well as the returned assertion.
Stderr is separate. Apply `withStdout` to the final result, after combining
assertions with `Test.all` if needed.

Tests use the existing package machinery: `AddTest` records immutable content,
and `SetName` binds a name to its hash. Tests are serialized, hashed, tracked,
propagated, searched and synced through the same mechanisms as other package
items.

## What lives in SQL

Test definitions and run results live in separate tables:

- `package_ops`: The existing package history table. Tests use AddTest for their definitions and SetName for their names.
- `package_tests`: Test definitions and descriptions, ready to read. This table can be rebuilt from `package_ops`.
- `package_test_results`: Results from local runs, used to show previous outcomes and reuse cached passes. Results are not versioned or synced.

Test bodies are stored as PT and converted into interpreter instructions when they run. For package functions, those instructions are generated and stored ahead of time.

## What happens when you run `dark test run`

`dark test` shows help. Use `dark test run` to execute tests, `dark test count` to
count them and `dark test add` to add one.

`dark test run` runs all tests, or you can filter them by module, group or test name. It skips
deprecated tests and starts them in name order, one per core and at most 16 at
once. Results are printed as tests finish. Use `--jobs <count>` to change the
limit, or `--jobs 1` to run serially. The command fails if any test
fails or none match. A run of a dozen tests or more lists the ten slowest
before the summary. The summary counts tests: how many there were, passed,
failed, ran and were cached, then how many ran isolated.

`dark test run --json` prints one JSON object at the end instead of a line per
test, for CI and agents:

```json
{"tests":[{"name":"Demo.Json.plain","status":"passed","messages":[],"cached":true},{"name":"Demo.Json.oops","status":"error","messages":["Cannot divide by 0"],"cached":false}],"passed":1,"failed":1,"ran":1,"cached":1,"seed":4457238}
```

`status` is `passed`, `failed`, or `error` for a test that could not be judged.
The exit code is the same as without `--json`.

A test runs in one of two places. If the analysis cache safety uses walks the
test and everything it calls, finds that walk complete, finds no effect at all
(not even the clock), and every builtin on the way is marked `Pure` (the tag that
also lets a builtin be previewed: same inputs, same outputs), the test runs
inside the runner's own process. It writes nothing, reads nothing another test
could change and asks for no permission, so it costs no process start and no
store copy. Every other test runs in a worker, as described below. An `Impure`
builtin counts as unknown, so a new builtin is isolated until someone marks it
`Pure`; `tests/builtin` checks that no effectful or hidden-state builtin is.

The worker is the separate process running the test. It loads the saved version
by hash. F# converts the body into instructions and runs them through the normal
Dark interpreter.

For callback counts and other observable effects, use ordinary output from the
callback. `Darklang.Cli.Output.capture` calls the function in the same process
and returns its value and printed output for the assertions.

The worker runs the test; Dark decides whether it passed. For an ordinary test,
it checks for `Pass` or `Fail`. For `=> raises`, it checks that the expected
error occurred.

Errors are returned as structured data so Dark can inspect their type and details.

## When `dark merge` runs them

Before it merges, `dark merge` runs the tests the branch touches: the tests it
changes, and every test that uses something it changes, directly or through other
code, read on the branch. They run as `dark test run` runs them, cached passes
included. A failing one refuses the merge, as a definite type error does;
`--allow-test-failures` merges anyway.

## Isolation and permissions

Before the first uncached test runs, `dark test run` takes one snapshot of the package
store: a new database file holding the rows of every table except the traces,
read in one transaction. It is about the size of the packages however large the
store has grown, since neither the traces nor the free pages they leave are
copied, and the store itself is only read. Each isolated test gets a fresh
process and separate directories for its home, temporary files and permission
policies. The snapshot is taken on first use, so a run where every test is
cached or in-process creates none.

Tests start from the same snapshot, so one test's changes don't affect another.
Each worker's store is a layer over the snapshot (see "Test stores are layers" in
`docs/internals.md`): a hard link to it, with the test's own writes kept in the
worker's WAL, so the snapshot is the run's only copy of the store. When the
runner's own store is a layer, as under `gates package-tests`, the workers' layers
are over it instead and the run takes no snapshot. Where a hard link can't be
made, a test starts on a private copy. The snapshot also records the run's branch
and disables automatic publishing.

The Dark runner passes an explicit run handle to each execution. Test support
owns that handle and its snapshot; neither is part of interpreter state.

The runner starts each worker as `dark --test-worker <hash> ...`, the worker
function's exact hash. The CLI runs it only if it is a bundled function; the
commands a test launches get the ordinary CLI. The worker is a normal
dependency of the runner, so its changes also invalidate cached results.
The worker reads the request and writes the result. Native support executes the
exact hash with inherited permissions and preserves runtime values and errors.
The host layer only manages file snapshots and supervised child processes; it
doesn't know the test protocol or how to configure a test store.

Some tests use `Stdlib.Test.Process.run` to start another process and check its
output or timeout behavior. That process gets a copy of the test's current
store, including any changes the test has already made. Changes made by the
child process stay in its own copy.

For example, our CLI rendering tests start a child process, capture what it
prints, and compare that output with the expected screen.

The worker reads its request and writes its result through separate files,
leaving stdout and stderr available for output. The host handles timeouts and
removes temporary data. POSIX process groups and Windows jobs let it stop the
worker's child processes too.

If the worker crashes, returns no result, or cleanup fails, the test fails—even
if its body returned `Pass`. Tests that expect an error still fail if the worker
crashes or cleanup fails.

Workers have two minutes to finish by default. The timer starts after the
snapshot is prepared.

Tests run with an allow-all instance policy, without changing the installation's
saved permissions. Package approvals still apply, along with any permission
limits declared by a function or inherited from its caller.

Tests get their own store and temporary directories, but this isn't a security
sandbox. They can still access files elsewhere or contact real servers when
permissions allow it. For example, a test with file-write permission could modify
a file outside its temporary directory.

## Time

A test in a worker runs on a virtual clock that starts at the real time. Sleeps,
timers and `Exec.awaitWithin` wait on it, and it moves only when nothing else can
run and no host operation is in flight: then it jumps to the next deadline. So a
test that sleeps for an hour finishes at once, and `DateTime.now` has moved by
exactly the hour. Real I/O still takes as long as it takes, and the clock stands
still meanwhile.

A test whose waits must take real time, such as one racing a timeout against a
real process, wraps its body in `Stdlib.Test.onRealClock`:

```fsharp
test timesOut =
  Stdlib.Test.onRealClock(fun () ->
    Stdlib.Cli.Process.runWithTimeout(5, "/bin/sh", [ "-c", "sleep 1" ]))
  |> Stdlib.Test.equal(Stdlib.Result.Result.Error("Process timed out"))
```

Only test bodies get the virtual clock. `dark run`, `eval`, `serve` and scripts
always use the real one.

## Random values

On the virtual clock, `Stdlib.Uuid.generate` and the `Random` functions
(`Int64.random`, `List.shuffle`, ...) draw from a seed. `dark test run` picks a
fresh one each run, and prints it when a test fails:

```text
Seed 4821337: rerun with --seed 4821337 for the same random values
```

`dark test run --seed 4821337` gives every test the same values again. Each test
mixes the seed with its own hash, so its values don't depend on which tests ran
before it. Process ids and everything the host stores (package items, store rows,
traces) stay random.

## Assertions and expected errors

`Stdlib.Test` provides helpers such as `expect`, `equal`, `notEqual` and `all`.
These produce `Pass` or `Fail` results. `all` combines several checks into one
test.

When an item of `all` fails, the runner prints its position and reads its source
from the stored body:

```text
FAIL Demo.Tests.split
  2: Stdlib.String.split("hello&&&&world", "&&&")
     |> Stdlib.Test.equal([ "hello", "world" ])
     expected ["hello", "world"], got ["hello", "&world"]
```

A nested `all` adds its positions after its own, as in `4 > 2:`. When the list
is built at run time, there is no source to show, so only the position is
printed.

`table(rows, check)` runs `check` on each row, and each row is its own test,
shown as a group named after the test, holding a test per row named by its
arguments. A failing row shows the check's source, and a row that raises fails
only itself:

```text
PASS Demo.Tests.lengths › ("a", 1)
FAIL Demo.Tests.lengths › ("abc", 4)
  Stdlib.String.length(s) |> Stdlib.Test.equal(n)
  expected 4, got 3
```

A filter written with the arguments, as in `dark test run 'lengths › ("a", 1)'`,
runs the table and reports only that row. The table runs and caches as a whole,
so a seeded rerun gives a row the same values.

## Groups

Modules group tests. Inside a module, a test can put itself in a group by
wrapping its body in `Stdlib.Test.group`:

```fsharp
test emptyInput = Stdlib.Test.group("parsing", Parser.parse("") |> Stdlib.Test.equal([]))
```

`dark test run` shows it as `Demo.Tests › parsing › emptyInput`. A filter can name
the group like a module, as `Demo.Tests.parsing` or `Demo.Tests › parsing`, and
`dark test count` counts a group as a row of its own, marked `› parsing`. The group is read from the
stored body, so a cached test keeps it.

## Running tests in the workspace

Focus the item page with `→` from an empty prompt. On a function you
wrote, `t` runs its dedicated tests and `T` runs all its affected tests.
Press `x` or click the affected tests heading to expand or collapse the
list. This leaves both shortcuts unchanged.

A dedicated test directly references just one application function. The
workspace ignores functions bundled with Dark and helpers in a `Tests`
module. Calling the same function twice still counts as one target.

For example, a test that calls both `Groups.discount` and `Receipt.render`
is shared, even if only one of them changed. **Other affected tests**
includes shared tests and tests that reach the function through callers.
On a test page, `t` runs that test. On a module page it runs every test in
the module and its submodules.

For functions that ship with Dark, `t` runs dedicated tests. For example,
the page for `List.all` lists `allStopsAtTheFirstFalse`. Many other tests
call `List.all` just to check their results. The workspace looks for direct
calls in the function's module and test suite.
Suites can live under the module (`Foo.Tests`) or mirror its path
(`Cli.Tests.Foo` for `Cli.Foo`). A test qualifies if its name starts with
the function name as a whole word or if it calls only that function from
the module.

In review, press `s` or click **view** beside the test count to see all
affected tests, failures first. Each case appears once, even if it covers
several changes. Press `T` here to run all affected tests in the review.
Open **Tests** on a module to see just its affected tests.

In the tree, a shared test shows its result on its own row. Function
badges reflect only dedicated tests. Select a function to see those tests
and open **Other affected tests** for shared and indirect tests. If there
are no dedicated tests, expand the affected test count. Both lists open
below the diff. Click the heading or select it and press `Enter` to
expand or collapse it.

With a function selected, `t` runs its dedicated tests and `T` runs all
its affected tests. With a module selected, either key runs the module's
affected tests. With a test selected, `t` runs that test.

Review shows the latest local results, including runs from item pages and
`dark test run`. Changing a test or one of its dependencies gives it a new
hash. If there’s no result for that version, review shows it as unrun.
Pressing `t` or `T` always runs the selected tests again.

The test count stays the same after a run. A table test can produce
several cases, so a group of 14 tests might show **14 tests · 1 of 16
cases failed**.

## Counting tests

`dark test count [module]` prints how many tests are under a module and in each
module below it, rolled up. A table over a list written out in place counts one
test per row, and shows as a group, `› lengths`. With `--for <item>`, it counts only the tests that
use that function, type or value, directly or through other code, from the same
dependents index as `dark deps --deep`.

In the F# suite, each Expecto `testCase` is a test and each `testList` a test
group.

`=> raises` checks that the runtime error message exactly matches the expected
text.

In the terminal output from `dark test run`, failed assertions are shown as `FAIL`
and unexpected runtime errors as `ERROR`, before the test's name.

## How caching works

The runner can reuse a previous passing result instead of executing the test.
A cached pass can only be reused when these still match:

- **Test hash:** identifies the test's content, including the dependency versions
  it references. Changing either changes the hash.
- **Runtime and result checker:** the build and the Dark code that decides
  whether the test passed.
- **Branch:** cached results are kept separate for each branch.
- **Result type:** the branch still uses the same `Stdlib.Test.Result` type that
  the cached result was checked against.

The last two are explicit because the test hash alone does not capture them.
The runtime hash includes the .NET version and hashes the executable and
its installed dependencies. It changes when those files change, including
uncommitted runtime edits. Rebuilding
identical files keeps the same key; no separate build ID is generated.

The hash changes when the code changes. But the same code can return a different
result if a file, database value or network response changes. That's why the
runner also checks whether the result is safe to reuse.

F# checks the test, the functions it calls and the values it uses. If it finds
effects, changing state or behavior that depends on the branch or cannot finish
the analysis, the test runs again. Tests with expected errors always rerun.

The workspace and `dark view --include-tests` show the latest result for this
build, including failures and runtime errors. A check mark means the test
passed last time. It can still run again.

The runner saves the reuse rule with the result. It can skip a passing test
only when the current analysis agrees with the saved rule. For example, a
test that only reads packages can reuse its pass while the store version
matches. After a store change, the pass stays visible and the test runs again.

Reusing a cached result avoids starting a process or copying the store.
`dark test run --force` runs tests even if their results are cached. CI uses this flag
to run all package tests.

## How this fits with the old tests and CI

The old execution tests have moved to package tests, and their runner has been
removed. Raw HTTP tests and backend integration tests still run in F#.

The old runner shared one process and database and could run independent tests
in parallel. Package tests do the same for every test proven pure,
and give the rest their own process and store. Isolation keeps tests from
affecting each other's store, but costs a process start and a store copy. CI
uses the NativeAOT CLI to make startup faster.

Package reloads include tests and their helpers. Some tests intentionally contain
type errors, so `dark typecheck` can report those errors. The CI audit checks the
same loaded packages but excludes declarations named only under modules from
`tests/` source directories. A declaration with a production name is still checked,
even if a test module also names it. Package tests run separately.

The old runner compared floats approximately and handled NaN and blob contents
specially. Those assertions needed rewriting when the tests moved to Dark.
