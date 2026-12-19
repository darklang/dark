/// What a purge has to empty, checked against the schema rather than against a list someone remembered to
/// update.
///
/// `purge` empties `package_ops` so the store can be refilled from disk. Anything whose rows describe rows
/// in `package_ops` has to go at the same time, or it is left referring to a log that no longer contains
/// what it names. Two of those tables are canonical -- nothing rebuilds them -- so a stale row survives
/// every subsequent reload and can only be removed by hand.
///
/// This is checked statically, by reading the schema, because the honest dynamic test would call `purge ()`
/// and the suite shares one store: it would empty the store out from under every other test in the run.
/// The static form still catches the thing that actually goes wrong, which is a table being ADDED and the
/// purge list not being told.
///
/// A leak here is quiet: every reader joins through to `package_ops`, so the dead rows simply never
/// appear.
module Tests.Purge

open Expecto

open System.Threading.Tasks

open Prelude

open Fumble
open LibDB.Sqlite
open Microsoft.Data.Sqlite

module Purge = LibDB.Purge

open TestUtils.TestUtils


/// Every table in this store carrying a column named `op_id`.
///
/// The column name IS the coupling. A table that stores an op id is making a claim about the contents of
/// `package_ops`, and emptying the log without emptying it leaves that claim false.
let private tablesWithOpId () : Task<List<string>> =
  Sql.query
    store
    """
    SELECT m.name AS name
    FROM sqlite_master m
    JOIN pragma_table_info(m.name) p
    WHERE m.type = 'table' AND p.name = 'op_id'
    """
  |> Sql.executeRows (fun read -> read.string "name")
  |> Task.FromResult


let opIdTablesArePurged =
  testTask "every table holding an op_id is emptied by a purge" {
    let! withOpId = tablesWithOpId ()

    // If this is empty the query is wrong, not the schema, and the assertion below would pass vacuously.
    Expect.isNonEmpty withOpId "found tables carrying an op_id"

    let missed =
      withOpId |> List.filter (fun t -> not (List.contains t Purge.tables))
    let missedNames = String.concat ", " missed

    Expect.isEmpty
      missed
      $"every op_id table is in Purge.tables (missing: {missedNames}). \
        A table naming ops has to be emptied with them, or a purge leaves it pointing at a log that no \
        longer holds what it names. Add it to `Purge.tables`, or if it genuinely should outlive a reload, \
        say why in the NOT-here note there."
  }


let purgeTablesAllExist =
  testTask "every table a purge names exists in the schema" {
    // The other direction, and the reason it is worth asserting: `purge` filters its list by existence, so
    // a table renamed out from under it is silently skipped rather than failing. That is right for a store
    // mid-migration and wrong as a permanent state, because the rows it meant to delete stop being deleted
    // and nothing says so.
    let present =
      Sql.query store "SELECT name FROM sqlite_master WHERE type = 'table'"
      |> Sql.executeRows (fun read -> read.string "name")

    let ghosts = Purge.tables |> List.filter (fun t -> not (List.contains t present))
    let ghostNames = String.concat ", " ghosts

    Expect.isEmpty
      ghosts
      $"no table in Purge.tables is missing from the schema (ghosts: {ghostNames}). \
        `purge` skips tables that don't exist, so a renamed one stops being emptied silently."
  }


/// The OTHER coupling, and the one the test above cannot see: a table can name the log by content
/// hash rather than by `op_id`.
///
/// Two kinds, and they need opposite answers, so this cannot be automatic. A cache keyed on content
/// (`type_checked`, `package_blobs`) stays TRUE across a reload, because a hash is its content. A claim
/// about the log's STATE (`conflicts`) does not: replace the log and it describes something that
/// never happened to it.
///
/// So the guard is an allowlist. A new table with a hash column fails this until someone writes down which
/// kind it is. That is the whole point: without the forced answer a table simply sits outside the
/// purge, and nothing says so.
let private hashCoupledSurvivors =
  [ "commits" // canonical; a commit whose ops are gone is empty, not wrong
    "package_blobs" // content-addressed cache: hash IS the content
    "package_caps" // ditto, keyed on the item's hash
    // The `dark test run` result cache. A pass keyed on the test's hash, the runtime, the branch
    // and the result type's binding stays true across a reload.
    "package_test_results"
    // The reload's trait-call cache: what the checker answered for a body, keyed on the body's hash
    // and on everything else the answer depends on, so it stays true across a reload.
    "trait_call_resolutions"
    // A verdict names the version it judged, so it stays true of that version across a reload.
    "review_verdicts"
    "schema_state_v0" // describes the SCHEMA, not the log
    "trace_fn_calls" // observations of past runs; deliberately outlive their code
    // Same: a run is a trace, and `entry_hash` records which handler served a request as a
    // fact about that run. A run whose handler is gone is history, not a stale claim.
    "traces"
    // Same again: `fn_hash` is the version the run WENT THROUGH, which is what lets a resume
    // say which of its callees have been edited since. A hash the store no longer has is the
    // interesting case, not a broken one -- the resume reads it as "gone" and says nothing.
    "trace_fns"
    // A survivor because its hash names its OWN bytes, not anything in the log: no reload can
    // make a row describe something that did not happen. And it belongs to a trace, which
    // outlives its code like the rows above.
    "trace_blobs"
    "type_checked" ] // content-addressed cache: a clean result stays clean


let hashCoupledTablesAreClassified =
  testTask
    "every table naming the log by hash is either purged or a declared survivor" {
    let withHash =
      Sql.query
        store
        """
        SELECT DISTINCT m.name AS name
        FROM sqlite_master m
        JOIN pragma_table_info(m.name) p
        WHERE m.type = 'table' AND p.name LIKE '%hash%'
        """
      |> Sql.executeRows (fun read -> read.string "name")

    Expect.isNonEmpty withHash "found tables carrying a hash column"

    let unclassified =
      withHash
      |> List.filter (fun t ->
        not (List.contains t Purge.tables)
        && not (List.contains t hashCoupledSurvivors))

    let names = String.concat ", " unclassified

    Expect.isEmpty
      unclassified
      $"every hash-coupled table is classified (unclassified: {names}). \
        A table naming the log by content hash is either a cache that stays true across a reload, or a \
        claim about the log's state that does not. Put it in `Purge.tables` or in \
        `hashCoupledSurvivors` with a note saying which."
  }


let logStateProjectionsArePurged =
  testTask "conflicts are emptied by a purge" {
    // Named rather than derived, because what makes this different from `type_checked` is meaning,
    // not shape. Left behind, it describes a log that no longer exists: the store reports
    // "1 conflict to review" and then shows neither version, since the ops it names are gone.
    for t in [ "conflicts" ] do
      Expect.isTrue
        (List.contains t Purge.tables)
        $"`{t}` is in Purge.tables. It asserts something about the LOG (two versions competed), so \
          replacing the log makes it false, and it reads as actionable while being neither \
          reviewable nor resolvable."
  }


/// Every table the fold regenerates is purged. Derived from `Seed.projectionTables` rather than listed,
/// so it catches the next projection whatever its shape.
let foldProjectionsArePurged =
  testTask "every table the fold regenerates is in Purge.tables" {
    for t in LibDB.Seed.projectionTables do
      Expect.isTrue
        (List.contains t Purge.tables)
        $"`{t}` is a fold projection (Seed.projectionTables) and must be in Purge.tables: a projection \
          that outlives the log it was folded from is a stale claim."
  }


/// `Seed.export`'s source, which the two tests below assert against rather than running it: `export`
/// copies a whole store, and driving it here would need a second one.
let private seedSource () : string =
  System.IO.File.ReadAllText(
    System.IO.Path.Combine("..", "backend", "src", "LibDB", "Seed.fs")
  )


/// The seed is a fresh install's starting store, and these tables are one install's own
/// state: who it is and which branch it is on (`config_v0`), and what it argued with
/// itself about (`conflicts`). A seed built from a developer's store would otherwise ship
/// all of that to everyone. Reads the export's SQL rather than trusting a list, so a
/// per-install table added later is not silently left in.
let seedExportStripsPerInstallState =
  test "Seed.export strips every per-install table" {
    let source = seedSource ()
    for t in [ "config_v0"; "conflicts" ] do
      Expect.isTrue
        (source.Contains $"DELETE FROM {t};")
        $"`Seed.export` must strip `{t}`: it is one install's state, not the tree's"
  }


/// A seed is committed history. The builder's DRAFT is per-install state in the same way the tables
/// above are, and shipping it puts whatever they were part-way through on a stranger's first run as
/// "1 item changed" under a name nobody has heard of.
///
/// The guard `check-seed-carries-refs` is the other half, and it is the one a release build trips:
/// the F# suite leaves its own fixtures in main's draft, so without this strip whether a build
/// succeeds depends on what you last ran.
let seedExportStripsTheBuildersDraft =
  test "Seed.export strips uncommitted main ops" {
    // Whitespace-collapsed before matching: this pins WHAT the export deletes, and an assertion on
    // Seed.fs's literal indentation would break on a reformat that changes nothing.
    let source =
      System.Text.RegularExpressions.Regex.Replace(seedSource (), @"\s+", " ")

    Expect.isTrue
      (source.Contains "DELETE FROM package_ops WHERE commit_hash IS NULL")
      "`Seed.export` must strip main's uncommitted ops: a seed is committed history"
  }


/// Every table the schema DECLARES is a table the store HAS.
///
/// The schema is a directory now, read by concatenating `migrations/schema/*.sql` in filename
/// order. Two ways that can go wrong quietly: a file lands in the directory and the read path never
/// picks it up (a filter, a sort, a glob that missed it), or a file is read and its statements never
/// run. Either way the store is short a table and nothing says so until something queries it.
///
/// So: parse the CREATE TABLE names out of the files on disk and check the store has each one. The
/// store under test was built by this bootstrap, so agreement is the whole claim.
let everyDeclaredTableExists =
  testTask "every table the schema files declare exists in the store" {
    let dir = System.IO.Path.Combine(LibConfig.Dirs.migrationsDir, "schema")

    let declared =
      System.IO.Directory.GetFiles(dir, "*.sql")
      |> Array.toList
      |> List.sort
      |> List.collect (fun path ->
        System.Text.RegularExpressions.Regex.Matches(
          System.IO.File.ReadAllText path,
          @"CREATE TABLE IF NOT EXISTS\s+(\w+)"
        )
        |> Seq.map (fun m -> m.Groups[1].Value)
        |> List.ofSeq)

    Expect.isNonEmpty declared "the schema directory declares tables"

    let present =
      Sql.query store "SELECT name FROM sqlite_master WHERE type = 'table'"
      |> Sql.executeRows (fun read -> read.string "name")

    let missing = declared |> List.filter (fun t -> not (List.contains t present))

    Expect.isEmpty
      missing
      $"""every declared table exists (missing: {String.concat ", " missing}). \
        A table declared in `migrations/schema/` and absent from the store means the file it is in \
        never reached the bootstrap -- check the read in `LocalExec.Migrations.schemaSql` and the \
        glob in `Cli.fsproj`."""
  }

/// `Seed.exportFrom` against a store whose newest write is still in its WAL, the way a store in use
/// always is: the seed carries that write, and is one file, out of WAL mode.
let seedExportCarriesTheWalAndLeavesIt =
  testTask "Seed.exportFrom carries what is in the WAL and leaves WAL mode" {
    let dir =
      System.IO.Path.Combine(
        System.IO.Path.GetTempPath(),
        $"dark-seed-export-{System.Guid.NewGuid()}"
      )
    System.IO.Directory.CreateDirectory dir |> ignore<System.IO.DirectoryInfo>
    let source = System.IO.Path.Combine(dir, "source.db")
    let seed = System.IO.Path.Combine(dir, "seed.db")

    let scalar (conn : SqliteConnection) (sql : string) : string =
      use cmd = conn.CreateCommand()
      cmd.CommandText <- sql
      string (cmd.ExecuteScalar())

    try
      Expect.equal
        (Backup.toTestBaseline store.path source)
        (Ok())
        "a full-schema store to export"

      // held open and never checkpointed, so the insert stays in the WAL through the export
      use writer =
        new SqliteConnection($"Data Source={source};Mode=ReadWrite;Pooling=False")
      writer.Open()
      scalar writer "PRAGMA journal_mode=WAL" |> ignore<string>
      neverCheckpoint writer
      scalar
        writer
        "INSERT INTO commits (hash, branch_id, origin_ts)
         VALUES ('seed-export-wal-test', '00000000-0000-0000-0000-000000000001', '0')"
      |> ignore<string>
      // a commit with no ops is dropped from a seed (every reload leaves one), so give it one
      scalar
        writer
        "INSERT INTO package_ops (id, branch_id, authored_on, op_blob, origin_ts, commit_hash)
         VALUES ('seed-export-wal-test-op', '00000000-0000-0000-0000-000000000001',
                 '00000000-0000-0000-0000-000000000001', x'00', '0', 'seed-export-wal-test')"
      |> ignore<string>
      scalar
        writer
        "INSERT INTO commits (hash, branch_id, origin_ts)
         VALUES ('seed-export-empty', '00000000-0000-0000-0000-000000000001', '0')"
      |> ignore<string>

      Expect.isGreaterThan
        (System.IO.FileInfo(source + "-wal")).Length
        0L
        "the write is in the WAL before the export"

      LibDB.Seed.exportFrom source seed ""

      use read =
        new SqliteConnection($"Data Source={seed};Mode=ReadOnly;Pooling=False")
      read.Open()

      Expect.equal
        (scalar
          read
          "SELECT count(*) FROM commits WHERE hash = 'seed-export-wal-test'")
        "1"
        "the seed carries the write that was only in the WAL"
      Expect.equal
        (scalar read "SELECT count(*) FROM commits WHERE hash = 'seed-export-empty'")
        "0"
        "the seed drops a commit that holds no ops"
      Expect.equal
        (scalar read "PRAGMA journal_mode")
        "delete"
        "the seed is out of WAL mode"
      Expect.isFalse
        (System.IO.File.Exists(seed + "-wal"))
        "the seed is one file, with no WAL beside it"
    finally
      System.IO.Directory.Delete(dir, true)
  }


let tests =
  testList
    "Purge"
    [ opIdTablesArePurged
      purgeTablesAllExist
      hashCoupledTablesAreClassified
      logStateProjectionsArePurged
      foldProjectionsArePurged
      seedExportCarriesTheWalAndLeavesIt
      seedExportStripsPerInstallState
      seedExportStripsTheBuildersDraft
      everyDeclaredTableExists ]
