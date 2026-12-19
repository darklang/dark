/// The `dark test run` result cache (`package_test_results`).
module Tests.TestResultCache

open Expecto

open Prelude

module TestResults = LibDB.TestResults

let private store = TestUtils.TestUtils.store


let private key : TestResults.Key =
  { test = "test-hash"
    runtime = "runtime-hash:judge-hash"
    branch = "89282547-e4e6-4986-bcb6-db74bc6a8c0f"
    resultType = "result-type-hash" }


/// One read for a listing's tests answers each key in the order asked, with None where nothing
/// is stored, the same as asking for each one alone.
let manyMatchesOneAtATime =
  testTask "reading many results answers each key in order" {
    // a branch of its own, so no other test's results are among these
    let key = { key with branch = string (System.Guid.NewGuid()) }
    let other = { key with test = "other-test-hash" }
    TestResults.put store key "\"Passed\""
    TestResults.put store other "{\"Failed\":[[\"no\"]]}"
    let keys =
      [ other
        { key with test = "missing" }
        key
        { key with branch = string (System.Guid.NewGuid()) }
        other ]
    let many = TestResults.getMany store keys
    let single = keys |> List.map (TestResults.get store)
    Expect.equal many single "same answers as one read per key"
    Expect.equal
      many
      [ Some "{\"Failed\":[[\"no\"]]}"
        None
        Some "\"Passed\""
        None
        Some "{\"Failed\":[[\"no\"]]}" ]
      "in the order asked"
    TestResults.put store key "{\"Failed\":[[\"no\"]]}"
    Expect.equal
      (TestResults.get store key)
      (Some "{\"Failed\":[[\"no\"]]}")
      "storing under the same key replaces the outcome"
    let none = TestResults.getMany store []
    Expect.equal none [] "no keys, no results"
  }


let tests = testList "TestResultCache" [ manyMatchesOneAtATime ]
