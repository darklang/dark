/// Package seed: extract and grow.
///
/// A seed is a copy of data.db with the projection tables emptied and none of its ops applied (it carries
/// the full schema, so it works directly as a data.db). Export copies data.db, strips derived data, VACUUMs;
/// grow folds the unapplied ops back into the projections and evaluates values. Grow runs on CLI startup,
/// and is a single lookup past the fold's mark when nothing is pending.
///
/// The op log (`package_ops`) is canonical; the package tables are regenerable projections folded from it.
/// `applyUnappliedOps` folds pending ops (`AppliedOps` is the append/fold seam); `rebuildProjections`
/// drops the projections, marks every op unapplied, and re-folds. So a schema change is safe (drop + re-fold,
/// never touching the log) and a synced peer's ops fold in like a local edit.
module LibDB.Seed

open System.Threading.Tasks

open Prelude
open LibExecution.ProgramTypes

open Microsoft.Data.Sqlite
open Fumble
open LibDB.Sqlite

module PT = LibExecution.ProgramTypes
module RT = LibExecution.RuntimeTypes
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module Execution = LibExecution.Execution
module BS = LibSerialization.Binary.Serialization


/// Whether this process has already said that the store holds ops it cannot read.
///
/// Said once per process, not once per fold: a single command folds more than once, and the note is
/// context for whatever the command was asked to do, not an event worth repeating before every answer.
let mutable private warnedAboutUnreadableOps = false


// ---------------------
// Export
// ---------------------

/// <fn export> from the store at <param sourcePath>, which is only read.
///
/// The copy goes through SQLite's backup API, never a file copy: the store runs in WAL mode, so
/// `data.db` alone can be missing what was last committed, and checkpointing it first is a write to
/// a store something else may have open.
let exportFrom (sourcePath : string) (outputPath : string) (cutAt : string) : unit =
  if System.IO.File.Exists outputPath then System.IO.File.Delete outputPath

  match StoreBackups.snapshotTo sourcePath outputPath with
  | Ok _ -> ()
  | Error e ->
    Exception.raiseInternal "Could not copy the store to cut a seed" [ "error", e ]

  let connStr =
    $"Data Source={outputPath};Mode=ReadWriteCreate;Cache=Private;Pooling=False"

  use conn = LibDB.Sqlite.openConnection (connStr)

  use pragmaCmd = conn.CreateCommand()
  pragmaCmd.CommandText <- "PRAGMA synchronous=NORMAL; PRAGMA busy_timeout=5000;"
  Telemetry.count "sql.seed"
  pragmaCmd.ExecuteNonQuery() |> ignore<int>

  use cleanCmd = conn.CreateCommand()
  cleanCmd.CommandText <-
    """
      DELETE FROM locations;
      DELETE FROM package_types;
      DELETE FROM package_values;
      DELETE FROM package_functions;
      DELETE FROM package_traits;
      DELETE FROM package_trait_impls;
      DELETE FROM package_tests;
      DELETE FROM package_secrets;
      DELETE FROM package_dependencies;
      DELETE FROM deprecations;
      DELETE FROM location_docs;

      -- The builder's BRANCHES are not canon. Otherwise every install grown from this seed opens with
      -- somebody else's half-finished work in `dark branches`.
      DELETE FROM package_ops WHERE branch_id <> '00000000-0000-0000-0000-000000000001';
      DELETE FROM commits WHERE branch_id <> '00000000-0000-0000-0000-000000000001';
      DELETE FROM branch_name_bases;
      -- All of them: main is not a row here, so there is nothing to preserve.
      DELETE FROM branches;
      DELETE FROM review_verdicts;

      -- A conflict is a finding about two versions of one name. Inheriting the builder's would be
      -- inheriting an argument you were not part of.
      DELETE FROM conflicts;

      -- Execution traces are dev telemetry, never part of a seed. They dominate a dev store by size
      -- (`trace_fn_calls` alone runs to hundreds of MB), so strip them and the seed is just canon.
      DELETE FROM trace_fn_calls;
      DELETE FROM trace_fns;
      DELETE FROM trace_loops;
      DELETE FROM trace_blobs;
      DELETE FROM trace_cli_invocations;
      DELETE FROM traces;

      -- ALL of it: `config_v0` is per-install by construction, and nothing in it is needed
      -- to boot (every key has a default).
      --
      -- A deny-list can't work: the keys are not all knowable in advance. Costs if shipped: a
      -- shared INSTANCE ID means two installs that cannot be told apart, and a CURRENT BRANCH
      -- dangles.
      DELETE FROM config_v0;

      -- The reload's trait-call cache is the builder's, keyed on the builder's build, and no
      -- install reloads packages from source.
      DELETE FROM trait_call_resolutions;

      -- What made the builder's own compiled builds, which are files on the builder's disk.
      DELETE FROM compiled_builds;

      -- The builder's DRAFT: a seed is committed history by definition
      -- (`check-seed-carries-refs` asserts it), and an uncommitted op is instance
      -- state like the rows above. Stripped HERE rather than left to the guard: the
      -- F# suite leaves fixtures in main's draft, so a release build would otherwise
      -- refuse or not depending on what ran last. The bindings need no separate
      -- delete; every projection went above.
      DELETE FROM package_ops WHERE commit_hash IS NULL;

      -- A commit whose ops are gone. Every package reload commits the tree as a new baseline and
      -- purges the old ops, so a builder's store piles up empty "package reload (baseline)"
      -- commits that a fresh install would otherwise list as its history.
      DELETE FROM commits
        WHERE NOT EXISTS (SELECT 1 FROM package_ops WHERE package_ops.commit_hash = commits.hash);
      UPDATE commits SET parent = ''
        WHERE parent <> '' AND parent NOT IN (SELECT hash FROM commits);
      """
    + AppliedOps.reset
  Telemetry.count "sql.seed"
  cleanCmd.ExecuteNonQuery() |> ignore<int>

  use stampCmd = conn.CreateCommand()
  stampCmd.CommandText <-
    """
      CREATE TABLE IF NOT EXISTS store_meta (key TEXT PRIMARY KEY, value TEXT NOT NULL);
      DELETE FROM store_meta;
      INSERT INTO store_meta (key, value) VALUES
        ('format', $format), ('op_tag', $opTag), ('schema', $schema), ('cut_at', $cutAt), ('kernel', $kernel), ('at', $at);
      """
  stampCmd.Parameters.AddWithValue(
    "$format",
    string LibSerialization.Binary.BaseFormat.CurrentVersion
  )
  |> ignore<SqliteParameter>
  stampCmd.Parameters.AddWithValue(
    "$opTag",
    string LibSerialization.Binary.Serializers.PT.PackageOp.highestTag
  )
  |> ignore<SqliteParameter>
  stampCmd.Parameters.AddWithValue("$schema", string Releases.schemaVersion)
  |> ignore<SqliteParameter>
  stampCmd.Parameters.AddWithValue("$cutAt", cutAt) |> ignore<SqliteParameter>
  stampCmd.Parameters.AddWithValue("$kernel", LibConfig.Config.buildHash)
  |> ignore<SqliteParameter>
  stampCmd.Parameters.AddWithValue(
    "$at",
    System.DateTime.UtcNow.ToString(
      "o",
      System.Globalization.CultureInfo.InvariantCulture
    )
  )
  |> ignore<SqliteParameter>
  Telemetry.count "sql.seed"
  stampCmd.ExecuteNonQuery() |> ignore<int>

  use vacuumCmd = conn.CreateCommand()
  vacuumCmd.CommandText <- "VACUUM;"
  Telemetry.count "sql.seed"
  vacuumCmd.ExecuteNonQuery() |> ignore<int>

  // a seed is shipped as one file, so it ends out of WAL mode; a store opens it back in WAL
  use journalCmd = conn.CreateCommand()
  journalCmd.CommandText <- "PRAGMA journal_mode=DELETE;"
  Telemetry.count "sql.seed"
  journalCmd.ExecuteNonQuery() |> ignore<int>

  conn.Close()


/// Export a seed database to the given output path: copy the full source DB, then strip everything
/// that belongs to the machine that built it rather than to the package set (see the DELETEs in
/// <fn exportFrom>). <param cutAt> is the git commit the store was loaded at, or "" when nobody
/// said; the seed's `store_meta` table records it with the op format and the build that cut it.
let export (store : Store) (outputPath : string) (cutAt : string) : unit =
  LibExecution.PackageRefs.validate ()
  exportFrom store.path outputPath cutAt


// ---------------------
// Grow
// ---------------------

/// The pending set: every op not yet folded, as raw (rowid, branch, id, blob) rows, in log order. The
/// fold's half is `foldRead`; `applyUnappliedOpsPass` is the two in sequence. Split so a test can put a
/// concurrent write between them, which is the case `foldRead`'s mark has to get right.
let readPending (store : Store) : List<int64 * PT.BranchId * System.Guid * byte[]> =
  // Read the raw rows WITHOUT deserializing in the reader: a malformed op_blob must not throw here
  // and brick the whole fold -- AND every fold after it, since the op stays unapplied.
  Sql.query
    store
    (AppliedOps.pending "p.rowid AS seq, p.branch_id, p.id, p.op_blob"
     + " ORDER BY seq")
  |> Sql.executeRows (fun read ->
    (read.int64 "seq",
     PT.BranchId.ParseUnsafe(read.string "branch_id"),
     read.uuid "id",
     read.bytes "op_blob"))

/// The tables a cold start fills from empty, each with the secondary indexes the fold itself reads
/// through, which have to stay.
let private filledByColdStart : List<string * List<string>> =
  [ "package_dependencies", []
    // Every name op looks up what its layer already binds at that name.
    "locations", [ "idx_locations_name"; "idx_locations_history" ]
    "package_functions", []
    "package_tests", [] ]

/// Drop the secondary indexes of each table in `filledByColdStart` that is empty, apart from the ones
/// the fold reads through, and return the SQL that builds them again. A cold start writes every row
/// these tables hold, and keeping their indexes up to date row by row costs more than building them
/// once from the finished tables. Unique indexes and keys stay: the inserts rely on them to skip
/// duplicates.
let private dropIndexesOfEmptyTables (conn : SqliteConnection) : List<string> =
  let perTable =
    filledByColdStart
    |> List.map (fun (table, kept) ->
      use cmd = conn.CreateCommand()
      let keptList = kept |> List.map (fun n -> $"'{n}'") |> String.concat ", "
      cmd.CommandText <-
        $"SELECT name, sql FROM sqlite_master
          WHERE type = 'index' AND tbl_name = '{table}'
            AND sql IS NOT NULL AND substr(sql, 1, 13) <> 'CREATE UNIQUE'
            AND name NOT IN ({keptList})
            AND NOT EXISTS (SELECT 1 FROM {table})"
      Telemetry.count "sql.seed"
      use reader = cmd.ExecuteReader()
      reader |> Sqlite.readRows (fun r -> (r.GetString 0, r.GetString 1)))
  let indexes = List.concat perTable
  for (name, _) in indexes do
    use drop = conn.CreateCommand()
    drop.CommandText <- $"DROP INDEX {name}"
    Telemetry.count "sql.seed"
    let _ = drop.ExecuteNonQuery()
    ()
  List.map snd indexes


/// What each row at <param rowids> says the fold needs: its stamp, whether it is still in the
/// draft, and what wrote it.
let private logRowsOf
  (conn : SqliteConnection)
  (rowids : List<int64>)
  : Map<int64, PackageOpPlayback.OpRow> =
  use cmd = conn.CreateCommand()
  let listed = rowids |> List.map string |> String.concat ", "
  cmd.CommandText <-
    $"SELECT rowid, origin_ts, commit_hash IS NULL, source FROM package_ops
      WHERE rowid IN ({listed})"
  Telemetry.count "sql.seed"
  use reader = cmd.ExecuteReader()
  reader
  |> Sqlite.readRows (fun r ->
    (r.GetInt64 0,
     ({ ts = (if r.IsDBNull 1 then None else Some(r.GetString 1))
        draft = r.GetInt64 2 <> 0L
        source = r.GetString 3 }
     : PackageOpPlayback.OpRow)))
  |> Map.ofList


/// How many ops `foldRead` deserializes and folds at a time. Measured on a cold start: 250 did the
/// least work and peaked lowest; 1,000 peaked about 18 MB higher, and below 150 the collections
/// between chunks start to cost more than they save.
let private foldChunkSize = 250

/// Fold the rows `readPending` returned, each into its own branch, and mark exactly those applied.
/// Returns the count folded.
///
/// The mark moves to the last row read, and the rows this build could not read stay behind it as
/// exceptions. Nothing else can be pending at or below that row: a row written since the read comes
/// after it in the log, and an author that moved the mark in between kept what it passed over.
let foldRead
  (store : Store)
  (rawOps : List<int64 * PT.BranchId * System.Guid * byte[]>)
  : int64 =
  if List.isEmpty rawOps then
    0L
  else

    // Deserialize per-op; SKIP + log any that fail rather than aborting, so one bad op cannot brick a
    // store. They stay unapplied, which is the truth -- nothing folded them -- and means a build
    // that CAN read them still will.
    //
    // A chunk at a time: a cold start folds every op in the store, and all of them deserialized at
    // once is most of its peak memory.
    let mutable skipped : List<int64> = []
    let mutable folded = 0L

    // Opened at the first op that deserializes, so a store holding only ops this build cannot
    // read never takes the write lock.
    let mutable conn : SqliteConnection = null
    let mutable tx : LibDB.Sqlite.Transaction = null
    let mutable droppedIndexes : List<string> = []
    let runRaw (conn : SqliteConnection) (sql : string) : unit =
      use cmd = conn.CreateCommand()
      cmd.CommandText <- sql
      Telemetry.count "sql.seed"
      let _ = cmd.ExecuteNonQuery()
      ()
    use _bulk =
      Telemetry.span "seed.applyOps.bulk" [ "ops", string (List.length rawOps) ]

    try
      for chunk in List.chunkBySize foldChunkSize rawOps do
        // What the last chunk left behind, collected before this one deserializes. Concurrent GC
        // is off (`Cli.fsproj`), so collections are rare during a fold and each chunk's syntax
        // trees were promoted and kept to the end of it: most of a cold start's peak memory.
        if folded > 0L then
          System.GC.Collect(1, System.GCCollectionMode.Forced, true)

        let unappliedOps =
          chunk
          |> List.choose (fun (seq, branch, opId, opBlob) ->
            BS.PT.PackageOp.tryDeserialize opId opBlob
            |> Option.map (fun op -> (seq, branch, opId, opBlob, op)))
        if List.length unappliedOps < List.length chunk then
          let read =
            unappliedOps |> List.map (fun (seq, _, _, _, _) -> seq) |> Set.ofList
          skipped <-
            (chunk
             |> List.map (fun (seq, _, _, _) -> seq)
             |> List.filter (fun seq -> not (Set.contains seq read)))
            @ skipped

        if not (List.isEmpty unappliedOps) then
          if isNull conn then
            // All ops + the mark in ONE transaction: for 9000+ ops that collapses ~20k WAL commits
            // into one.
            conn <- LibDB.Sqlite.connect store
            // synchronous=NORMAL, not OFF: OFF lets the writer skip syncing the change-counter
            // update, which poisons the page cache of a concurrent reader on another connection.
            //
            // 16 MB of page cache rather than SQLite's 2 MB: most of the fold's writes land in
            // indexes keyed on random hashes, and with the default nearly every one of them misses
            // the cache.
            runRaw
              conn
              "PRAGMA journal_mode=WAL; PRAGMA synchronous=NORMAL; PRAGMA busy_timeout=5000;
               PRAGMA cache_size=-16384;"
            tx <- new LibDB.Sqlite.Transaction(conn)
            // Before the first chunk folds, so the check sees the table as the fold found it.
            let dropped = dropIndexesOfEmptyTables conn
            droppedIndexes <- dropped

          // Read under the write lock, so it is what the row says now.
          let logRows =
            logRowsOf conn (unappliedOps |> List.map (fun (seq, _, _, _, _) -> seq))

          // Each run of consecutive ops on one branch folds into that branch, in log order.
          let runs =
            unappliedOps
            |> List.fold
              (fun
                   (acc : List<PT.BranchId * List<PackageOpPlayback.LoggedOp>>)
                   (seq, branch, opId, opBlob, op) ->
                let logged : PackageOpPlayback.LoggedOp =
                  { op = op
                    blob = opBlob
                    id = opId
                    row =
                      Map.tryFind seq logRows
                      |> Option.defaultValue PackageOpPlayback.OpRow.notInLog }
                match acc with
                | (b, ops) :: rest when b = branch -> (b, logged :: ops) :: rest
                | _ -> (branch, [ logged ]) :: acc)
              []
            |> List.rev
            |> List.map (fun (b, ops) -> (b, List.rev ops))
          let dependencies =
            runs
            |> List.map (fun (branch, ops) ->
              PackageOpPlayback.foldLoggedOnConnection store conn branch ops)
          PackageOpPlayback.writeDependencies conn (List.concat dependencies)
          folded <- folded + int64 (List.length unappliedOps)

      if not (isNull tx) then
        for sql in droppedIndexes do
          runRaw conn sql
        use mark = conn.CreateCommand()
        mark.CommandText <- AppliedOps.foldedThrough
        mark.Parameters.AddWithValue(
          "$last",
          rawOps
          |> List.maxBy (fun (seq, _, _, _) -> seq)
          |> (fun (seq, _, _, _) -> seq)
        )
        |> ignore<SqliteParameter>
        mark.Parameters.AddWithValue(
          "$skipped",
          "[" + (skipped |> List.map string |> String.concat ",") + "]"
        )
        |> ignore<SqliteParameter>
        Telemetry.count "sql.seed"
        let _ = mark.ExecuteNonQuery()
        tx.Commit()
    finally
      if not (isNull tx) then (tx :> System.IDisposable).Dispose()
      if not (isNull conn) then conn.Dispose()

    // ONE line, not one per op: these are re-examined on every startup.
    if not (List.isEmpty skipped) && not warnedAboutUnreadableOps then
      warnedAboutUnreadableOps <- true
      NonBlockingConsole.writeErrLine (
        $"note: {List.length skipped} op(s) in this store were written in a format this build cannot "
        + "read, and are being skipped. They are kept, not dropped, so a later build can apply them."
      )

    folded


/// One pass: fold everything currently unapplied.
let private applyUnappliedOpsPass (store : Store) : int64 =
  let pending = readPending store
  foldRead store pending

/// Fold every op that is unapplied. An op this build cannot read stays pending and is not counted.
let applyUnappliedOps (store : Store) : int64 = applyUnappliedOpsPass store


/// The regenerable projections: every table the op-fold writes. `deprecations` is one: it's folded
/// from `Deprecate`/`Undeprecate` ops (its `annotation_blob` reconstructs from the op), so it's
/// regenerable and `export` strips it like the others. NOT `package_blobs` (canonical content that
/// op-playback never writes), nor the op log / branch / commit / account state.
let projectionTables : List<string> =
  [ "package_functions"
    "package_types"
    "package_values"
    "package_traits"
    "package_trait_impls"
    "package_tests"
    "package_secrets"
    "locations"
    "package_dependencies"
    "deprecations"
    "location_docs" ]



/// Drop every projection table and re-fold the whole `package_ops` log to rebuild them.
///
/// The op log is canonical and untouched here; projections are a cache over it, so losing one costs only
/// the CPU to re-fold. That claim is what the storage model rests on, and `OpsProjections.Tests` asserts
/// the re-folded result is identical.
///
/// Triggered automatically by a SCHEMA CHANGE: `Migrations.fs` drops the same tables from this same list
/// and marks the log unapplied, and the next `growIfNeeded` re-folds and re-evaluates values.
///
/// No user-facing "rebuild" verb, deliberately. Re-folding cannot fix hashes that moved (those are IN the
/// ops) or a corrupt log (it IS the log), so a button mostly invites people to reach for it when something
/// else is wrong.
///
/// Returns the count of ops re-applied.
let rebuildProjections (store : Store) : int64 =
  // 1. clear the regenerable projection tables (single source of truth = projectionTables).
  for t in projectionTables do
    Sql.query store $"DELETE FROM {t}" |> Sql.executeStatement
  // 2. mark all ops unapplied so the fold reprocesses the whole log
  Sql.query store AppliedOps.reset |> Sql.executeStatement
  // 3. re-fold ops -> projections via the existing playback path
  let folded = applyUnappliedOps store
  // Nothing extra to reapply for resolutions: an `Override` decision is an op, so re-folding the log
  // rebuilds the `source = 'resolution'` rows in `locations` along with everything else.
  folded


/// Whether every stored item in the projections reads in this build. One that doesn't (a damaged
/// row, a layout that moved without a format bump) is derived data, so the caller rebuilds the
/// projections from the op log rather than failing on it later.
let projectionsRead (store : Store) : bool =
  let reads (table : string) (column : string) (read : string -> byte[] -> unit) =
    Sql.query
      store
      $"SELECT hash, {column} AS b FROM {table} WHERE {column} IS NOT NULL"
    |> Sql.executeRows (fun r -> r.string "hash", r.bytes "b")
    |> List.forall (fun (hash, bytes) ->
      try
        read hash bytes
        true
      with _ ->
        false)
  reads "package_types" "pt_def" (fun h b ->
    BS.PT.PackageType.deserialize h b |> ignore<PT.PackageType.PackageType>)
  && reads "package_types" "rt_def" (fun h b ->
    BS.RT.PackageType.deserialize h b |> ignore<RT.PackageType.PackageType>)
  && reads "package_values" "pt_def" (fun h b ->
    BS.PT.PackageValue.deserialize h b |> ignore<PT.PackageValue.PackageValue>)
  && reads "package_values" "rt_dval" (fun h b ->
    BS.RT.PackageValue.deserialize h b |> ignore<RT.PackageValue.PackageValue>)
  && reads "package_functions" "pt_def" (fun h b ->
    BS.PT.PackageFn.deserialize h b |> ignore<PT.PackageFn.PackageFn>)
  && reads "package_functions" "rt_instrs" (fun h b ->
    BS.RT.PackageFn.deserialize h b |> ignore<RT.PackageFn.PackageFn>)
  && reads "package_traits" "pt_def" (fun h b ->
    BS.PT.Trait.deserialize h b |> ignore<PT.Trait.Trait>)
  && reads "package_trait_impls" "pt_def" (fun h b ->
    BS.PT.TraitImpl.deserialize h b |> ignore<PT.TraitImpl.TraitImpl>)
  && reads "package_tests" "pt_def" (fun h b ->
    BS.PT.PackageTest.deserialize h b |> ignore<PT.PackageTest.PackageTest>)
  && reads "package_secrets" "pt_def" (fun h b ->
    BS.PT.PackageSecret.deserialize h b |> ignore<PT.PackageSecret.PackageSecret>)


/// Some ops in an older format that this build has no reader for. Nothing was changed.
exception OpsUnreadable of format : uint32 * ids : List<System.Guid> with
  override this.Message =
    let shown = this.ids |> List.truncate 5 |> List.map string |> String.concat ", "
    let more =
      if List.length this.ids > 5 then
        $" and {List.length this.ids - 5} more"
      else
        ""
    $"{List.length this.ids} ops can't be read to rewrite them in format {this.format}, so the store was left as it was: {shown}{more}"

/// <param rows> (id, blob) written in this build's format, or the ids of those it can't read.
let rewriteOps
  (rows : List<System.Guid * byte[]>)
  : Result<List<System.Guid * byte[]>, List<System.Guid>> =
  let read =
    rows
    |> List.map (fun (id, blob) ->
      id, LibSerialization.Binary.Serialization.PT.PackageOp.tryDeserialize id blob)
  match read |> List.filter (snd >> Option.isNone) |> List.map fst with
  | [] ->
    read
    |> List.choose (fun (id, op) ->
      op
      |> Option.map (fun op ->
        id, LibSerialization.Binary.Serialization.PT.PackageOp.serialize id op))
    |> Ok
  | unreadable -> Error unreadable

/// Bring a store last written in an older blob format up to this build's
/// (`BaseFormat.CurrentVersion`), so the runtime only ever reads the current one. Every op is
/// rewritten in the current layout and keeps its id and hashes, which come from the op, not its
/// bytes (the goldens in `Serialization.Binary.Tests` hold that). The projections are emptied for
/// `growIfNeeded` to re-fold, and traces, which are history rather than code, are dropped. All of
/// it, and the new format, commit as one transaction; if any op can't be read, nothing changes
/// (`OpsUnreadable`).
///
/// Runs on open, after the upgrade backup. Returns how many ops it rewrote.
let upgradeBlobFormat (store : Store) (log : string -> unit) : int =
  let current = LibSerialization.Binary.BaseFormat.CurrentVersion
  let header = System.BitConverter.GetBytes current
  let olderOps =
    Sql.query
      store
      "SELECT id, op_blob FROM package_ops WHERE substr(op_blob, 1, 4) <> @v"
    |> Sql.parameters [ "v", Sql.bytes header ]
    |> Sql.executeRows (fun read -> read.uuid "id", read.bytes "op_blob")
    |> List.filter (fun (_, blob) ->
      blob.Length >= 4
      && System.Buffers.Binary.BinaryPrimitives.ReadUInt32LittleEndian blob < current)
  let formatMoved =
    match Releases.storedFormat store with
    | Some stored -> stored < current
    | None -> not (List.isEmpty olderOps)
  if not formatMoved then
    Releases.recordWriter store
    0
  else
    match rewriteOps olderOps with
    | Error unreadable -> raise (OpsUnreadable(current, unreadable))
    | Ok rewritten ->
      let traces =
        Sql.query store "SELECT COUNT(*) AS n FROM traces"
        |> Sql.executeRow (fun r -> r.int "n")
      [ if not (List.isEmpty rewritten) then
          "UPDATE package_ops SET op_blob = @blob WHERE id = @id",
          rewritten
          |> List.map (fun (id, blob) ->
            [ "id", Sql.uuid id; "blob", Sql.bytes blob ])
        for t in projectionTables do
          $"DELETE FROM {t}", [ [] ]
        for t in
          [ "trace_fn_calls"
            "trace_loops"
            "trace_fns"
            "trace_blobs"
            "trace_cli_invocations"
            "traces" ] do
          $"DELETE FROM {t}", [ [] ]
        "DELETE FROM package_ops_unapplied", [ [] ]
        "UPDATE package_ops_applied_through SET seq = 0", [ [] ]
        for key, value in Releases.writerMeta do
          Releases.metaStatement key value ]
      |> Sql.executeTransactionSync store
      |> ignore<List<int>>
      log
        $"  upgrade: rewrote {List.length rewritten} ops in format {current}; dropped {traces} traces from the older format"
      List.length rewritten


/// Whether <fn growIfNeeded> has anything to do: an op still to apply. Asked before taking the
/// upgrade lock, so a start with nothing to grow takes none.
let needsGrowing (store : Store) : bool =
  let pending = AppliedOps.pending "1"
  Sql.query store $"SELECT EXISTS({pending}) AS needed"
  |> Sql.executeRow (fun read -> read.int64 "needed")
  |> fun n -> n > 0L


/// The grow step for CLI/test startup: apply unapplied ops. On a warm DB it's a single fast
/// lookup past the mark. Values are not evaluated here: each is evaluated when it is first read
/// (`Execution.packageValues`).
let growIfNeeded (store : Store) (log : string -> unit) : bool =
  use _span = Telemetry.span "seed.growIfNeeded" []
  let appliedCount =
    Telemetry.time "seed.applyOps" [] (fun () -> applyUnappliedOps store)
  // ABI type identities are PINNED: the committed package-ref-hashes.txt is authoritative, loaded by
  // PackageRefs on first access, and nothing here regenerates it. Regenerating on boot would let the
  // kernel's type identities float on whatever the local store happened to hash to. The generator is a
  // DEV tool (reload-packages / LocalExec fill), where regenerating produces a reviewable git diff,
  // which is what a re-pin should be.
  if appliedCount > 0L then
    log $"Growing package DB from ops ({appliedCount} ops to apply)..."
    Telemetry.event "seed.applyOps.count" [ ("count", string appliedCount) ]
    if not (LibDB.Sqlite.isLayer store.path) then
      Telemetry.time "seed.walCheckpoint" [] (fun () ->
        Sql.query store "PRAGMA wal_checkpoint(TRUNCATE);" |> Sql.executeStatement)
    log "Package DB ready"
    true
  else
    false
