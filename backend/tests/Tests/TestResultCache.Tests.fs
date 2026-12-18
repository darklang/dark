/// The `dark test run` result cache (`package_test_results`) is part of the store schema.
///
/// The table has the shape the test runner used to create from Dark.
module Tests.TestResultCache

open Expecto

open System.Threading.Tasks

open Prelude

open Microsoft.Data.Sqlite

module TestResults = LibDB.TestResults

let private store = TestUtils.TestUtils.store


/// Verbatim what `Cli.Packages.Test.ensureCache` ran before the table moved into the schema.
let private oldRunnerDdl =
  "CREATE TABLE IF NOT EXISTS package_test_results (
     test_hash TEXT NOT NULL,
     runtime_hash TEXT NOT NULL,
     branch_id TEXT NOT NULL,
     result_type_hash TEXT NOT NULL,
     outcome_json TEXT NOT NULL,
     PRIMARY KEY (test_hash, runtime_hash, branch_id, result_type_hash)
   )"

let private schemaSql () : string =
  System.IO.Directory.GetFiles(
    System.IO.Path.Combine(LibConfig.Dirs.migrationsDir, "schema"),
    "*.sql"
  )
  |> Array.sort
  |> Array.map System.IO.File.ReadAllText
  |> String.concat "\n"

let private exec (dbPath : string) (sql : string) : unit =
  use conn = new SqliteConnection($"Data Source={dbPath}")
  conn.Open()
  use cmd = conn.CreateCommand()
  cmd.CommandText <- sql
  cmd.ExecuteNonQuery() |> ignore<int>

let private shapeSql =
  "SELECT name, type, \"notnull\" AS \"notnull\", pk FROM pragma_table_info('package_test_results') ORDER BY cid"

/// Each column of the table as (name, type, notnull, pk position), in the store at <param dbPath>.
let private shapeOf (dbPath : string) : List<string * string * int64 * int64> =
  use conn = new SqliteConnection($"Data Source={dbPath};Mode=ReadOnly")
  conn.Open()
  use cmd = conn.CreateCommand()
  cmd.CommandText <- shapeSql
  use reader = cmd.ExecuteReader()
  [ while reader.Read() do
      yield
        reader.GetString 0, reader.GetString 1, reader.GetInt64 2, reader.GetInt64 3 ]

/// The same, in this process's store.
let private liveShape () : List<string * string * int64 * int64> =
  LibDB.Sqlite.Sql.query store shapeSql
  |> LibDB.Sqlite.Sql.executeRows (fun read ->
    read.string "name", read.string "type", read.int64 "notnull", read.int64 "pk")

let private withScratchDir (f : string -> Task<unit>) : Task<unit> =
  task {
    let dir =
      System.IO.Path.Combine(
        System.IO.Path.GetTempPath(),
        $"dark-test-result-cache-{System.Guid.NewGuid()}"
      )
    System.IO.Directory.CreateDirectory dir |> ignore<System.IO.DirectoryInfo>
    try
      do! f dir
    finally
      SqliteConnection.ClearAllPools()
      System.IO.Directory.Delete(dir, true)
  }

let private key : TestResults.Key =
  { test = "test-hash"
    runtime = "runtime-hash:judge-hash"
    branch = "89282547-e4e6-4986-bcb6-db74bc6a8c0f"
    resultType = "result-type-hash" }


/// The store this suite runs on was made by the same steps startup takes (tables, release steps,
/// indexes), so its table is the one a fresh store gets.
let schemaMatchesWhatTheRunnerCreated =
  testTask "the schema declares the table the test runner used to create" {
    do!
      withScratchDir (fun dir ->
        task {
          let old = System.IO.Path.Combine(dir, "old.db")
          exec old oldRunnerDdl
          let fresh = liveShape ()
          Expect.isNonEmpty fresh "a fresh store has the table"
          Expect.equal
            fresh
            (shapeOf old)
            "same columns, types, NOT NULLs and primary key as the runner's table"
          // every startup replays the schema's tables against the store it opens
          let schema = schemaSql ()
          LibDB.Releases.applySchemaTables store schema
          LibDB.Releases.applySchemaTables store schema
          let opKind =
            LibDB.Sqlite.Sql.query
              store
              "SELECT COUNT(*) AS n FROM pragma_table_info('package_ops') WHERE name = 'op_kind'"
            |> LibDB.Sqlite.Sql.executeRow (fun read -> read.int64 "n")
          Expect.equal opKind 1L "schema columns exist and tolerate replay"
          Expect.equal (liveShape ()) fresh "a replay leaves the table as it was"
        })
  }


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


let tests =
  testList
    "TestResultCache"
    [ // replays the schema against the store everything else is using
      testSequenced schemaMatchesWhatTheRunnerCreated
      manyMatchesOneAtATime ]
