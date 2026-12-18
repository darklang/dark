/// Shape changes to CANONICAL tables, on stores that already exist.
///
/// `migrations/schema/*.sql` declares the from-scratch shape, but `CREATE TABLE IF NOT EXISTS` no-ops
/// against a table that already exists, so a new column never reaches an existing store from those files.
///
/// In principle a PROJECTION needs no step, since dropping and re-folding it rebuilds the new shape. In
/// practice nothing on the shipped path does that: `rebuildProjections` is reachable only from LocalExec,
/// which is not shipped. So a projection whose shape changed needs a step here too, or, when the change
/// is too large to carry, a reset (`resetIfOlderShape`).
///
/// Dated schema files may add columns with ALTER TABLE ... ADD COLUMN. The schema
/// runner guards those statements with addColumnIfMissing before release steps
/// and indexes run. Release steps remain responsible for data migrations.
module LibDB.Releases

open Fumble
open LibDB.Sqlite

open Prelude


/// Does <param table> already have <param column>?
let private hasColumn (store : Store) (table : string) (column : string) : bool =
  // `pragma_table_info` is the queryable form of `PRAGMA table_info`, so this can be a normal SELECT.
  // Table name is interpolated because a pragma-table argument cannot be a bound parameter; it is a
  // literal in this file, never caller input.
  Sql.query store $"SELECT 1 AS n FROM pragma_table_info('{table}') WHERE name = @c"
  |> Sql.parameters [ "c", Sql.string column ]
  |> Sql.executeExists


let private tableExists (store : Store) (table : string) : bool =
  Sql.query
    store
    "SELECT 1 AS n FROM sqlite_master WHERE type = 'table' AND name = @t"
  |> Sql.parameters [ "t", Sql.string table ]
  |> Sql.executeExists


/// Create a table, or do nothing if it is already there (the FRESH store, where the schema just
/// declared it). The statement carries its own `IF NOT EXISTS`, so this is about the print.
let createTableIfMissing (store : Store) (table : string) (ddl : string) : unit =
  if not (tableExists store table) then
    System.Console.Error.WriteLine $"  release: adding {table}"
    Sql.query store ddl |> Sql.executeStatement


/// Add a column, or do nothing if it is already there (the FRESH store, where the schema just declared
/// it).
let addColumnIfMissing
  (store : Store)
  (table : string)
  (column : string)
  (declaration : string)
  : unit =
  if tableExists store table && not (hasColumn store table column) then
    System.Console.Error.WriteLine $"  release: adding {table}.{column}"
    Sql.query store $"ALTER TABLE {table} ADD COLUMN {column} {declaration}"
    |> Sql.executeStatement


/// The package and SCM tables of a store made before names, deprecations and docs were kept per
/// branch (`LibDB.Layers`). Their shape changed too much to carry across: such a store's packages are
/// reset, and the caller's top-up or reload refills them. Every other table -- config, policy,
/// traces -- is kept. `package_ops` is last, as the table the shape is recognised by.
let private beforeLayers : List<string> =
  [ "op_branches"
    "branches"
    "branch_name_bases"
    "commits"
    "conflicts"
    "locations"
    "deprecations"
    "location_docs"
    "package_types"
    "package_values"
    "package_functions"
    "package_tests"
    "package_secrets"
    "package_traits"
    "package_trait_impls"
    "package_dependencies"
    "seed_ops"
    "package_ops_applied_through"
    "package_ops_unapplied"
    "package_ops" ]

let private isOlderShape (store : Store) : bool =
  (tableExists store "package_ops"
   && not (
     hasColumn store "package_ops" "branch_id"
     && hasColumn store "package_ops" "op_kind"
     && hasColumn store "package_ops" "seq"
   ))
  || (tableExists store "locations" && not (hasColumn store "locations" "draft"))
  // Deprecations keyed on content alone, and their ops (tags 4 and 5) carry no name to key them by
  // now, so they cannot be carried across either.
  || (tableExists store "deprecations"
      && not (hasColumn store "deprecations" "owner"))

/// Reset the package tables of <param store> when they are an older shape than this build's,
/// so the schema can create them afresh. Returns the backup taken first, when it reset.
///
/// Runs BEFORE the schema: `CREATE TABLE IF NOT EXISTS` would leave the old shapes in place and the
/// first index on a new column would fail. The backup is always a fresh copy, taken here, and the
/// reset refuses without one. The drops are one transaction, so a reset that is interrupted leaves
/// the old store whole, and the next start backs it up and resets it again.
let resetIfOlderShape (store : Store) : Option<string> =
  if not (isOlderShape store) then
    None
  else
    match StoreBackups.beforeReset store.path with
    | Error reason ->
      Exception.raiseInternal
        $"this store's package tables are an older shape, and the backup taken before resetting it failed: {reason}"
        []
    | Ok backup ->
      System.Console.Error.WriteLine
        $"  release: this store's package tables are an older shape. Its packages, branches and commits are copied to {backup.path}, and its packages are refilled from this build."
      beforeLayers
      |> List.filter (tableExists store)
      |> List.map (fun t -> $"DROP TABLE {t}", [ [] ])
      |> Sql.executeTransactionSync store
      |> ignore<List<int>>
      Some backup.path


// ---------------------
// The steps
// ---------------------
//
// APPEND ONLY. A step's name is how a store remembers having run it, so renaming one re-runs it and
// reordering changes what "already applied" means. Changing what a step does reaches no store that
// already ran it: a new shape for an existing table is a new step. Removing one makes every store
// that ran it look newer than this build (`newerStore`).

type Step = { name : string; run : Store -> unit }

/// A step that raised, by name. It is not recorded, so the next start runs it again.
exception StepFailed of step : string * inner : exn


/// Fill in operation kinds for rows we can decode. Leave their saved bytes unchanged.
let populateOpKinds (store : Store) : unit =
  let rows =
    Sql.query store "SELECT id, op_blob FROM package_ops WHERE op_kind = 'unknown'"
    |> Sql.executeRows (fun r -> r.uuid "id", r.bytes "op_blob")
  let updates =
    rows
    |> List.choose (fun (id, blob) ->
      let kind =
        LibSerialization.Binary.Serialization.PT.PackageOp.kindOfBlob id blob
      if kind = "unknown" then
        None
      else
        Some [ "id", Sql.uuid id; "kind", Sql.string kind ])
  if not (List.isEmpty updates) then
    Sql.executeTransactionSync
      store
      [ "UPDATE package_ops SET op_kind = @kind WHERE id = @id", updates ]
    |> ignore<List<int>>

/// Rebuild `trace_cli_invocations` without the columns of removed run options (`warn_permissions`,
/// then `sandbox`). SQLite requires rebuilding the table because its row constraint names them.
let removeOldTraceOptionColumns (store : Store) : unit =
  if
    (hasColumn store) "trace_cli_invocations" "warn_permissions"
    || hasColumn store "trace_cli_invocations" "sandbox"
  then
    Sql.executeTransactionSync
      store
      [ """CREATE TABLE trace_cli_invocations_current (
  trace_id TEXT PRIMARY KEY,
  kind TEXT NOT NULL CHECK (kind IN ('eval', 'script')),
  source TEXT NOT NULL,
  filename TEXT,               -- scripts only
  args BLOB,                   -- scripts only, see ScriptOrEvalInput.encodeArgs
  allow_harmful INTEGER NOT NULL CHECK (allow_harmful IN (0, 1)),
  CHECK (
    (kind = 'eval' AND filename IS NULL AND args IS NULL)
    OR (kind = 'script' AND filename IS NOT NULL AND args IS NOT NULL))
)""",
        [ [] ]
        """INSERT INTO trace_cli_invocations_current
             (trace_id, kind, source, filename, args, allow_harmful)
           SELECT trace_id, kind, source, filename, args, allow_harmful
           FROM trace_cli_invocations""",
        [ [] ]
        "DROP TABLE trace_cli_invocations", [ [] ]
        "ALTER TABLE trace_cli_invocations_current RENAME TO trace_cli_invocations",
        [ [] ] ]
    |> ignore<List<int>>

let steps : List<Step> =
  [ { name = "remove-trace-warning-mode"; run = removeOldTraceOptionColumns }
    { name = "remove-trace-sandbox"; run = removeOldTraceOptionColumns } ]


let private alreadyRun (store : Store) : Set<string> =
  if not (tableExists store "system_migrations_v0") then
    Set.empty
  else
    Sql.query store "SELECT name FROM system_migrations_v0"
    |> Sql.executeRows (fun read -> read.string "name")
    |> Set.ofList


/// Replay the schema statements that `keep` selects, against an existing store.
///
/// Schema text is passed in because shipped binaries have no migrations directory.
/// CREATE and INSERT statements are idempotent; ADD COLUMN is guarded separately.
///
/// Split in three on purpose, because ORDER matters against an existing store:
///
///   1. tables   -- create tables and apply guarded ADD COLUMN declarations
///   2. steps    -- migrate existing data and support previously recorded releases
///   3. indexes  -- `CREATE INDEX IF NOT EXISTS`, which FAILS if it names a column step 2 just added
///
/// Doing it in one pass fails exactly there: the schema indexes `package_ops(op_kind)`, and on a
/// store predating that column the index cannot be created.
let private schemaStatements (schemaSql : string) =
  // Comments FIRST, then split. The schema's comments contain semicolons ("NULL = the branch's
  // draft."), so splitting first cuts statements in half and SQLite reports "incomplete input".
  // No `--` appears inside a string literal in that file, so truncating at one is safe here.
  let stripped =
    schemaSql.Split('\n')
    |> Array.map (fun line ->
      match line.IndexOf "--" with
      | -1 -> line
      | i -> line.Substring(0, i))
    |> String.concat "\n"

  stripped.Split(';')
  |> Array.map (fun st -> st.Trim())
  |> Array.filter (fun st -> st <> "")

let private runStatements
  (store : Store)
  (keep : string -> bool)
  (schemaSql : string)
  : unit =
  let statements =
    schemaStatements schemaSql
    |> Array.filter (fun st -> keep (st.ToUpperInvariant()))

  if not (Array.isEmpty statements) then
    use conn = LibDB.Sqlite.openConnection (LibDB.Sqlite.connString store)

    Telemetry.countBy "sql.schema" (int64 statements.Length)
    for st in statements do
      use cmd = conn.CreateCommand()
      cmd.CommandText <- st
      cmd.ExecuteNonQuery() |> ignore<int>

/// Step 1: tables, seeded rows, and guarded columns from the schema files.
let applySchemaTables (store : Store) (schemaSql : string) : unit =
  runStatements
    store
    (fun upper ->
      upper.StartsWith "CREATE TABLE" || upper.StartsWith "INSERT OR IGNORE")
    schemaSql
  // SQLite lacks ADD COLUMN IF NOT EXISTS. Guard the declarations in dated
  // files so both fresh stores and repeated startup use the same schema source.
  for statement in schemaStatements schemaSql do
    if
      statement.StartsWith("ALTER TABLE", System.StringComparison.OrdinalIgnoreCase)
    then
      let matched =
        System.Text.RegularExpressions.Regex.Match(
          statement,
          @"^ALTER\s+TABLE\s+([A-Za-z_][A-Za-z0-9_]*)\s+ADD\s+COLUMN\s+([A-Za-z_][A-Za-z0-9_]*)\s+(.+)$",
          System.Text.RegularExpressions.RegexOptions.IgnoreCase
          ||| System.Text.RegularExpressions.RegexOptions.Singleline
        )
      if not matched.Success then
        Exception.raiseInternal
          "Unsupported schema ALTER TABLE statement"
          [ "sql", statement ]
      addColumnIfMissing
        store
        matched.Groups[1].Value
        matched.Groups[2].Value
        matched.Groups[3].Value

/// Step 3: indexes, once every column they name exists. `UNIQUE` has to be matched separately:
/// `CREATE UNIQUE INDEX` does not start with "CREATE INDEX".
let applySchemaIndexes (store : Store) (schemaSql : string) : unit =
  runStatements
    store
    (fun upper ->
      upper.StartsWith "CREATE INDEX" || upper.StartsWith "CREATE UNIQUE INDEX")
    schemaSql


/// Step 2: run unrecorded data migrations and legacy column additions in order.
/// Schema declarations have already established the shape. Keep each step guarded
/// because a fresh store or an earlier startup may already have applied its changes.
let runPending (store : Store) : unit =
  // A step's name is its identity in `system_migrations_v0`, so two steps sharing one would run as
  // one and record as one, silently. Refused here, where every store passes on startup, because no
  // test constructs this list.
  let duplicates =
    steps
    |> List.countBy _.name
    |> List.filter (fun (_, n) -> n > 1)
    |> List.map fst

  if not (List.isEmpty duplicates) then
    Exception.raiseInternal
      "duplicate release step name(s)"
      [ "names", String.concat ", " duplicates ]

  let done_ = alreadyRun store

  for step in steps do
    if not (Set.contains step.name done_) then
      // Progress, not output. On a first run this is the first thing a language server
      // would send its editor, where stdout is the protocol channel.
      System.Console.Error.WriteLine $"Running release step: {step.name}"
      try
        step.run store
      with e ->
        raise (StepFailed(step.name, e))

      Sql.query
        store
        "INSERT INTO system_migrations_v0 (name, execution_date, sql)
         VALUES (@name, CURRENT_TIMESTAMP, @sql)
         ON CONFLICT(name) DO NOTHING"
      |> Sql.parameters
        [ "name", Sql.string step.name
          // The `sql` column wants the statement that ran; a code step has no single statement, so name
          // the step rather than leaving it empty.
          "sql", Sql.string $"(release step: {step.name})" ]
      |> Sql.executeStatement


  // A newer decoder can classify ops an older build stored as 'unknown'; reclassify them on
  // every start, including when every release step has already been recorded. Canonical bytes
  // stay unchanged.
  populateOpKinds store


// ---------------------
// Newer stores
// ---------------------

/// Record this build's op format in the store, so an older build can tell a newer one has written
/// to it. Seeds carry the same table (`Seed.exportFrom`).
let recordFormat (store : Store) : unit =
  Sql.query
    store
    "CREATE TABLE IF NOT EXISTS store_meta (key TEXT PRIMARY KEY, value TEXT NOT NULL);
     INSERT OR REPLACE INTO store_meta (key, value) VALUES ('format', @format)"
  |> Sql.parameters
    [ "format", Sql.string (string LibSerialization.Binary.BaseFormat.CurrentVersion) ]
  |> Sql.executeStatement

/// Why this build must not open the store, if a newer build has written to it: ops in a format
/// this build can't read, or release steps it doesn't know.
let newerStore (store : Store) : Option<string> =
  let ours = LibSerialization.Binary.BaseFormat.CurrentVersion
  let format =
    if not (tableExists store "store_meta") then
      None
    else
      Sql.query store "SELECT value FROM store_meta WHERE key = 'format'"
      |> Sql.executeRowOption (fun read -> read.string "value")
      |> Option.bind (fun v ->
        match System.UInt32.TryParse v with
        | true, n -> Some n
        | _ -> None)
  let known = steps |> List.map _.name |> Set.ofList
  let unknown = alreadyRun store |> Set.filter (fun n -> not (Set.contains n known))
  match format with
  | Some theirs when theirs > ours ->
    Some $"it holds ops in format {theirs}, and this dark reads up to format {ours}"
  | _ when not (Set.isEmpty unknown) ->
    let names = unknown |> Set.toList |> String.concat ", "
    Some $"it has had release steps this dark doesn't know: {names}"
  | _ -> None
