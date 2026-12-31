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
  testSequenced (testList "PackageTests" [ outcomes; unknownHash; seededRandom ])
