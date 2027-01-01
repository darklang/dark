/// Package tests: `test name = body`, run by `pmExecuteTest`.
///
/// These author real tests into the store and run them through the Dark wrapper
/// (`LanguageTools.PackageManager.Test.execute`), the same path `dark test run` takes.
module Tests.PackageTests

open Expecto

open System.Threading.Tasks

open Prelude

open Fumble
open LibDB.Sqlite

module PT = LibExecution.ProgramTypes
module RT = LibExecution.RuntimeTypes

open TestUtils.TestUtils


let private authorIn (m : string) (decls : string) : Task<List<PT.PackageOp>> =
  authorIntoMain $"module Darklang.{m}\n\n{decls}"

let private cleanup (m : string) : Task<unit> =
  execSqlP
    "DELETE FROM locations WHERE owner = 'Darklang' AND modules = @m"
    [ "m", Sql.string m ]
  |> Task.FromResult


let private evalOn
  (target : Tests.CliTestHarness.Target)
  (code : string)
  : Task<RT.ExecutionResult> =
  task {
    let state = Tests.CliTestHarness.executionState target
    let expr = parsePTExpr code
    return!
      LibExecution.Execution.executeExpr
        state
        (LibExecution.ProgramTypesToRuntimeTypes.Expr.toRT Map.empty 0 None expr)
  }

let private evalAsCli (code : string) : Task<RT.ExecutionResult> =
  Tests.CliTestHarness.withState (fun target -> evalOn target code)

/// How a test run came out, as a string an assertion can compare.
let private runHashOn
  (eval : string -> Task<RT.ExecutionResult>)
  (seed : int64)
  (h : string)
  : Task<string> =
  task {
    let code =
      $"Darklang.LanguageTools.PackageManager.Test.execute(Darklang.SCM.Branch.mainBranchId, {seed}, "
      + $"Darklang.LanguageTools.ProgramTypes.Hash.Hash(\"{h}\"))"
    match! eval code with
    | Ok(RT.DEnum(_, _, _, "Ok", [ RT.DEnum(_, _, _, "Pass", []) ])) -> return "pass"
    | Ok(RT.DEnum(_,
                  _,
                  _,
                  "Ok",
                  [ RT.DEnum(_, _, _, "Fail", [ RT.DList(_, RT.Items(ms)) ]) ])) ->
      let messages =
        ms
        |> List.map (function
          | RT.DString s -> s
          | other -> $"{other}")
      return "fail: " + String.concat "; " messages
    | Ok(RT.DEnum(_,
                  _,
                  _,
                  "Ok",
                  [ RT.DEnum(_,
                             _,
                             _,
                             "FailedChecks",
                             [ RT.DList(_, RT.Items(checks)) ]) ])) ->
      let messages =
        checks
        |> List.collect (function
          | RT.DTuple(RT.DInt64 position,
                      RT.DEnum(_, _, _, "Fail", [ RT.DList(_, RT.Items(ms)) ]),
                      []) ->
            ms
            |> List.map (function
              | RT.DString s -> $"{position}: {s}"
              | other -> $"{position}: {other}")
          | other -> [ $"{other}" ])
      return "fail: " + String.concat "; " messages
    | Ok(RT.DEnum(_, _, _, "Error", [ RT.DEnum(_, _, _, caseName, _) ])) ->
      return $"error: {caseName}"
    | Ok other -> return failtest $"unexpected result shape: {other}"
    | Error(rte, _) -> return failtest $"the Dark call raised: {rte}"
  }

let private runHashWithSeed = runHashOn evalAsCli

let private runHash = runHashWithSeed 0L

/// Run what <param name> is bound to NOW. Not the hash the authoring batch
/// returned: the WIP refresh after it re-resolves names and rehashes, and the
/// pre-refresh content is still stored under its old hash.
let private runWithSeed (seed : int64) (m : string) (name : string) : Task<string> =
  task {
    let bound = liveBoundHash { owner = "Darklang"; modules = [ m ]; name = name }
    match bound with
    | Some h -> return! runHashWithSeed seed h
    | None -> return failtest $"nothing is bound at {m}.{name}"
  }

let private run = runWithSeed 0L


let stdoutExpectations =
  testTask "a package test can compare its stdout and its returned assertion" {
    let m = "PackageTestStdout"
    do! cleanup m

    let! _ =
      authorIn
        m
        """test matching =
  Stdlib.printLine("first")
  Stdlib.printErrorLine("stderr")
  Stdlib.printLine("second")
  Stdlib.Test.pass() |> Stdlib.Test.withStdout("first\nsecond\n")

test wrongOrder =
  Stdlib.printLine("second")
  Stdlib.printLine("first")
  Stdlib.Test.pass() |> Stdlib.Test.withStdout("first\nsecond\n")

test silent =
  Stdlib.Test.pass() |> Stdlib.Test.withStdout("")

test failedAssertion =
  Stdlib.printLine("printed")
  Stdlib.Test.fail("the value was wrong") |> Stdlib.Test.withStdout("printed\n")
"""

    let! matching = run m "matching"
    Expect.equal matching "pass" "stdout is captured in order, without stderr"

    let! wrongOrder = run m "wrongOrder"
    Expect.stringContains wrongOrder "fail: expected stdout" "order is checked"

    let! silent = run m "silent"
    Expect.equal silent "pass" "a pure test can expect empty stdout"

    let! failedAssertion = run m "failedAssertion"
    Expect.equal
      failedAssertion
      "fail: the value was wrong"
      "the value check still runs"
    do! cleanup m
  }


let outcomes =
  testTask "a test passes, fails, or errors by what its body returns" {
    let m = "PackageTestOutcomes"
    do! cleanup m

    let! _ =
      authorIn
        m
        """let double(n: Int64): Int64 = (n + n)
test passes = Darklang.PackageTestOutcomes.double(4) |> Stdlib.Test.equal(8)
test fails = Darklang.PackageTestOutcomes.double(4) |> Stdlib.Test.equal(9)
test collects =
  Stdlib.Test.all([ Stdlib.Test.fail("a"), Stdlib.Test.fail("b") ])
test notAResult = 5
let printOnce(): Unit = Stdlib.printLine("test output")
test effectful =
  let _ = Darklang.PackageTestOutcomes.printOnce()
  Stdlib.Test.pass()
test raisesWhatItRaises =
  (1 / 0)
  => raises "Cannot divide by 0"
test injectsRuntimeError =
  Darklang.Language.Tests.raiseRuntimeError("injected")
  => raises "Uncaught exception: injected"
test raisesButReturned =
  1
  => raises "Cannot divide by 0"
test raisesSomethingElse =
  (1 / 0)
  => raises "another message"
let randomKey(): String = Stdlib.display(Stdlib.Uuid.generate())
test randomGranted =
  (Darklang.PackageTestOutcomes.randomKey())
  |> Stdlib.String.length
  |> Stdlib.Test.equal(36)
test randomInherited =
  (Stdlib.display(Stdlib.Uuid.generate()))
  |> Stdlib.String.length
  |> Stdlib.Test.equal(36)
"""

    let! passes = run m "passes"
    Expect.equal passes "pass" "an equal assertion passes"

    let! fails = run m "fails"
    Expect.equal fails "fail: expected 9, got 8" "the failure says why"

    let! collects = run m "collects"
    Expect.equal
      collects
      "fail: 1: a; 2: b"
      "`all` keeps every failure and its position"

    // The at-rest checker flags this at authoring time; the runner must not
    // take it for a pass if it gets stored anyway.
    let! notAResult = run m "notAResult"
    Expect.equal
      notAResult
      "error: UncaughtException"
      "a non-Test.Result body errors"

    // Tests intentionally allow effects in their disposable worker.
    let! effectful = run m "effectful"
    Expect.equal effectful "pass" "the helper inherits test grants"

    // Declaration-level `raises` catches the whole body: the exact message
    // passes, and a value or a different message fails saying which.
    let! raised = run m "raisesWhatItRaises"
    Expect.equal raised "pass" "the expected error passes"

    let! injected = run m "injectsRuntimeError"
    Expect.equal injected "pass" "a package test may inject an exact runtime error"
    let! outside =
      evalDarkExpr "Darklang.Language.Tests.raiseRuntimeError(\"outside\")"
    match outside with
    | Error(RT.RuntimeError.UncaughtException(message, _), _) ->
      Expect.equal
        message
        "Darklang.Language.Tests.raiseRuntimeError requires a running package test"
        "test capability does not escape to the caller after execution"
    | other -> failtest $"expected injection to be refused outside a test: {other}"

    let! returned = run m "raisesButReturned"
    Expect.equal
      returned
      "fail: expected the error `Cannot divide by 0`, got the value 1"
      "a value where an error was expected fails"

    let! other = run m "raisesSomethingElse"
    Expect.equal
      other
      "fail: expected the error `another message`, got `Cannot divide by 0`"
      "a different error fails, naming both"

    let! randomGranted = run m "randomGranted"
    Expect.equal
      randomGranted
      "pass"
      "the called function may use instance-granted Random"
    let! randomInherited = run m "randomInherited"
    Expect.equal randomInherited "pass" "an unannotated test inherits Random"
    do! cleanup m
  }


let unknownHash =
  testTask "running a hash that names no test is an error, not a pass" {
    let! result = runHash (String.replicate 64 "0")
    Expect.equal result "error: VariableNotFound" "missing test"
  }

let isolatedObservations =
  testTask "package test observations are local, ordered, and never cached" {
    let m = "PackageTestObservations"
    do! cleanup m
    let! _ =
      authorIn
        m
        """let observed(n: Int64): Int64 =
  Stdlib.printLine(Stdlib.display(n))
  n
test counts =
  let r = Darklang.Cli.Output.capture(Darklang.Cli.Output.Echo.Hidden, fun () ->
    let value = Darklang.PackageTestObservations.observed(7)
    Stdlib.printLine("again")
    value)
  r |> Stdlib.Test.equal((7, "7\nagain\n"))
test startsEmpty =
  Darklang.Cli.Output.capture(Darklang.Cli.Output.Echo.Hidden, fun () -> ())
  |> Stdlib.Test.equal(((), ""))
test callsStayOrdered =
  let ns = Stdlib.List.range(1, 200)
  let result = Darklang.Cli.Output.capture(Darklang.Cli.Output.Echo.Hidden, fun () ->
    Stdlib.List.map(ns, fun n -> Darklang.PackageTestObservations.observed(n)))
  let expected = Stdlib.String.join(Stdlib.List.map(ns, fun n -> Stdlib.display(n)), "\n")
  result |> Stdlib.Test.equal((ns, expected + "\n"))
test sharesWithChildren =
  let (_, output) = Darklang.Cli.Output.capture(Darklang.Cli.Output.Echo.Hidden, fun () ->
    Stdlib.Exec.parallelMap(Stdlib.List.range(1, 8), fun _ ->
      Stdlib.List.iter(Stdlib.List.range(1, 200), fun _ -> Stdlib.printLine("child"))))
  output |> Stdlib.Test.equal(Stdlib.String.repeat("child\n", 1600))
test stopsAfterError =
  Darklang.Cli.Output.capture(Darklang.Cli.Output.Echo.Hidden, fun () ->
    Stdlib.printLine("before the error")
    1 / 0)
  => raises "Cannot divide by 0"
test failsAfterObservation =
  let _ = Darklang.Cli.Output.capture(Darklang.Cli.Output.Echo.Hidden, fun () ->
    Stdlib.printLine("before the assertion"))
  Stdlib.Test.fail("deliberate")
"""
    let! counts = run m "counts"
    Expect.equal
      counts
      "pass"
      "helper output and returned values both reach the assertion"
    let! failed = run m "failsAfterObservation"
    Expect.equal failed "fail: deliberate" "a failed test still finishes normally"
    let! stopped = run m "stopsAfterError"
    Expect.equal stopped "pass" "a runtime error after an observation is handled"
    let! ordered = run m "callsStayOrdered"
    Expect.equal ordered "pass" "observable callbacks stay in evaluation order"
    let! children = run m "sharesWithChildren"
    Expect.equal
      children
      "pass"
      "explicit children share their test's output capture"

    // Execute several tests inside one caller state, so creating a new caller
    // for every test cannot mask output leaking between test executions.
    let countHash =
      liveBoundHash { owner = "Darklang"; modules = [ m ]; name = "counts" }
    let emptyHash =
      liveBoundHash { owner = "Darklang"; modules = [ m ]; name = "startsEmpty" }
    let errorHash =
      liveBoundHash { owner = "Darklang"; modules = [ m ]; name = "stopsAfterError" }
    let failHash =
      liveBoundHash
        { owner = "Darklang"; modules = [ m ]; name = "failsAfterObservation" }
    let execute h =
      "Darklang.LanguageTools.PackageManager.Test.execute(Darklang.SCM.Branch.mainBranchId, 0, "
      + $"Darklang.LanguageTools.ProgramTypes.Hash.Hash(\"{h}\"))"
    let check h = $"({execute h}) |> Stdlib.Test.equal(Ok(Stdlib.Test.pass()))"
    let countHash = Option.get countHash
    let emptyHash = Option.get emptyHash
    let errorHash = Option.get errorHash
    let failHash = Option.get failHash
    let failCheck =
      $"({execute failHash}) |> Stdlib.Test.equal(Ok(Stdlib.Test.fail(\"deliberate\")))"
    let code =
      $"Stdlib.Test.all([{check countHash}, {check emptyHash}, {check errorHash}, {check emptyHash}, {failCheck}, {check emptyHash}, {check countHash}])"
    let! repeated = evalAsCli code
    match repeated with
    | Ok(RT.DEnum(_, _, _, "Pass", [])) -> ()
    | other -> failtest $"test output leaked in a shared caller: {other}"

    // one state for all eight: `withState` points the process-wide policy directory at
    // a temp dir and deletes it after, so eight of them deleted each other's files mid-write
    let! concurrentResults =
      Tests.CliTestHarness.withState (fun target ->
        [| for _ in 1..8 ->
             Task.Run<string>(fun () -> runHashOn (evalOn target) 0L countHash) |]
        |> Task.WhenAll)
    for result in concurrentResults do
      Expect.equal result "pass" "concurrent executions have separate captures"

    let! safe =
      evalDarkExpr (
        "Darklang.LanguageTools.PackageManager.Test.cacheSafety(["
        + $"Darklang.LanguageTools.ProgramTypes.Hash.Hash(\"{countHash}\"), "
        + $"Darklang.LanguageTools.ProgramTypes.Hash.Hash(\"{emptyHash}\")])"
      )
    match safe with
    | Ok(RT.DList(_,
                  RT.Items([ RT.DEnum(_, _, _, "Never", [])
                             RT.DEnum(_, _, _, "Never", []) ]))) -> ()
    | other -> failtest $"output-capture calls must not reuse cached passes: {other}"
    do! cleanup m
  }


let seededRandom =
  testTask "a test's random values come from the run's seed, and host ids do not" {
    let m = "PackageTestSeeds"
    do! cleanup m

    let! _ =
      authorIn
        m
        """test random =
  let uuid = Stdlib.display(Stdlib.Uuid.generate())
  let n = Stdlib.display(Stdlib.Int64.random(0, 1000000000))
  let entropy = Stdlib.display(Builtin.syscallGetentropy(16))
  let shuffled =
    Stdlib.List.shuffle([ 1, 2, 3, 4, 5, 6, 7, 8 ])
    |> Stdlib.List.map(fun i -> Stdlib.display(i))
    |> Stdlib.String.join(",")
  Stdlib.Test.fail($"{uuid} {n} {shuffled} {entropy}")
test hostIds =
  let processId = Stdlib.display((Stdlib.Exec.spawn(fun () -> 1)).id)
  let branchId =
    match Darklang.SCM.Branch.create("seeded-ids", Darklang.SCM.Branch.mainBranchId) with
    | Some(branch) -> Stdlib.display(branch.id)
    | None -> "no branch"
  Stdlib.Test.fail($"{processId} {branchId}")
"""

    let! (first : string) = runWithSeed 42L m "random"
    let! again = runWithSeed 42L m "random"
    let! other = runWithSeed 43L m "random"
    Expect.equal again first "the same seed gives the same values"
    Expect.notEqual other first "another seed gives other values"
    // "fail: " then the uuid: its version digit is the 15th character
    Expect.equal first[6 + 14] '4' $"a seeded uuid is still v4: {first}"

    let! (ids : string) = runWithSeed 42L m "hostIds"
    let! idsAgain = runWithSeed 42L m "hostIds"
    Expect.notEqual idsAgain ids "process and store ids stay random under one seed"
    Expect.isFalse (ids.Contains "no branch") $"the test made a branch: {ids}"

    let! outside = evalDarkExpr "(Stdlib.Uuid.generate(), Stdlib.Uuid.generate())"
    let! outsideAgain =
      evalDarkExpr "(Stdlib.Uuid.generate(), Stdlib.Uuid.generate())"
    match outside, outsideAgain with
    | Ok(RT.DTuple(a, b, [])), Ok(RT.DTuple(c, _, [])) ->
      Expect.notEqual a b "outside a test, uuids are random"
      Expect.notEqual a c "and differ from run to run"
    | other -> failtest $"unexpected result: {other}"
    do! cleanup m
  }


// Authoring and WIP refresh mutate the shared package store, so these must not
// race other store-mutating backend tests.
let tests =
  testSequenced (
    testList
      "PackageTests"
      [ outcomes
        stdoutExpectations
        unknownHash
        isolatedObservations
        seededRandom ]
  )
