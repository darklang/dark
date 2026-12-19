/// Test instances whose store is a layer over the run's starting store that only the test's
/// process opens (`LibDB.Sqlite.Private`): how one is opened, and the check that its bindings
/// survive a re-fold. `Builtins.CliHost.Libs.Instances` runs commands in them.
module LibDB.TestInstances

open Microsoft.Data.Sqlite

open Prelude

/// The file <param store> starts from: a layer's shared file, which nothing writes.
let private baseOf (store : Store) : string =
  match store.layerOver with
  | Some image -> image
  | None ->
    let marker = store.path + "-layer"
    if System.IO.File.Exists marker then
      match System.IO.File.ReadAllText marker with
      | "" -> store.path
      | named -> System.IO.Path.GetFullPath named
    else
      store.path

let private run (conn : SqliteConnection) (sql : string) : unit =
  use cmd = conn.CreateCommand()
  cmd.CommandText <- sql
  cmd.ExecuteNonQuery() |> ignore<int>

let private strings (conn : SqliteConnection) (sql : string) : List<string> =
  use cmd = conn.CreateCommand()
  cmd.CommandText <- sql
  use reader = cmd.ExecuteReader()
  LibDB.Sqlite.readRows
    (fun r -> if r.IsDBNull 0 then "" else r.GetValue(0).ToString())
    reader

let private int64Of (conn : SqliteConnection) (sql : string) : int64 =
  use cmd = conn.CreateCommand()
  cmd.CommandText <- sql
  cmd.ExecuteScalar() |> unbox<int64>

/// A fresh instance at <param home>, starting as the store <param from> started.
///
/// Its config is cleared: it would otherwise inherit the run's branch and identity. The starter set
/// is answered no, so a test at a terminal isn't asked, and the daily backup is off: a test's
/// commands are not a day of work. Its traces are cleared too, since the starting store holds
/// other tests' runs.
let openAt (from : Store) (home : string) : Store =
  let store = Store.privateLayer home (baseOf from)
  let conn = LibDB.Sqlite.Private.connection store
  let traceTables =
    strings
      conn
      "SELECT name FROM sqlite_master WHERE type = 'table' AND name LIKE 'trace%'"
  run
    conn
    ("DELETE FROM config_v0;
      INSERT INTO config_v0 (key, value)
      VALUES ('permissions.starter', 'no'), ('backups.daily', 'off');"
     + (traceTables
        |> List.map (fun t -> $"DELETE FROM \"{t}\";")
        |> String.concat ""))
  System.IO.Directory.CreateDirectory store.runDir
  |> ignore<System.IO.DirectoryInfo>
  store


/// Names a store binds to a hash with no body, one line each.
let private dangling (conn : SqliteConnection) (schema : string) : List<string> =
  strings
    conn
    $"SELECT l.branch_id || ' ' || l.owner || '.' || CASE WHEN l.modules = '' THEN '' ELSE l.modules || '.' END
            || l.name || ' -> ' || l.item_type || ' ' || l.item_hash
     FROM {schema}.locations l
     WHERE l.live = 1 AND l.item_hash <> ''
       AND NOT EXISTS (SELECT 1 FROM {schema}.package_functions f WHERE l.item_type = 'fn' AND f.hash = l.item_hash)
       AND NOT EXISTS (SELECT 1 FROM {schema}.package_types t WHERE l.item_type = 'type' AND t.hash = l.item_hash)
       AND NOT EXISTS (SELECT 1 FROM {schema}.package_values v WHERE l.item_type = 'value' AND v.hash = l.item_hash)
       AND NOT EXISTS (SELECT 1 FROM {schema}.package_traits tr WHERE l.item_type = 'trait' AND tr.hash = l.item_hash)
       AND NOT EXISTS (SELECT 1 FROM {schema}.package_trait_impls i WHERE l.item_type = 'impl' AND i.hash = l.item_hash)
       AND NOT EXISTS (SELECT 1 FROM {schema}.package_tests t WHERE l.item_type = 'test' AND t.hash = l.item_hash)
       AND NOT EXISTS (SELECT 1 FROM {schema}.package_secrets s WHERE l.item_type = 'secret' AND s.hash = l.item_hash)"

/// Copy the rows <param select> reads on <param from> into <param table> on <param into>.
let private copyRows
  (from : SqliteConnection)
  (select : string)
  (into : SqliteConnection)
  (table : string)
  : unit =
  use read = from.CreateCommand()
  read.CommandText <- select
  use reader = read.ExecuteReader()
  use write = into.CreateCommand()
  let columns = List.init reader.FieldCount (fun i -> $"$c{i}")
  let values = String.concat ", " columns
  write.CommandText <- $"INSERT INTO \"{table}\" VALUES ({values})"
  let parameters =
    columns
    |> List.map (fun c -> write.Parameters.AddWithValue(c, System.DBNull.Value))
  while reader.Read() do
    parameters |> List.iteri (fun i p -> p.Value <- reader.GetValue i)
    write.ExecuteNonQuery() |> ignore<int>

/// A store that folds the log of the store on <param conn> again from what it started as: its base's projections
/// and the ops past the base's, with every other table as that store has it. When the base's
/// ops are no longer the start of the log, the whole log, from a copy of the store with its
/// projections emptied. Kept in a scratch home that the caller removes.
let private refolded
  (conn : SqliteConnection)
  (image : string)
  (changed : bool)
  : Store =
  let scratch = System.IO.Directory.CreateTempSubdirectory("dark-refold-").FullName
  if changed then
    let copy = System.IO.Path.Combine(scratch, "copy.db")
    run conn $"VACUUM main INTO '{copy}'"
    let refold = Store.privateLayer scratch copy
    let into = LibDB.Sqlite.Private.connection refold
    run
      into
      ((LibDB.Seed.projectionTables
        |> List.map (fun t -> $"DELETE FROM {t};")
        |> String.concat "")
       + "DELETE FROM package_ops_unapplied; UPDATE package_ops_applied_through SET seq = 0;")
    refold
  else
    let refold = Store.privateLayer scratch image
    let into = LibDB.Sqlite.Private.connection refold
    let skip =
      [ "package_ops"; "package_ops_unapplied"; "package_ops_applied_through" ]
      @ LibDB.Seed.projectionTables
    let others =
      strings conn "SELECT name FROM main.sqlite_master WHERE type = 'table'"
      |> List.filter (fun t ->
        not (List.contains t skip)
        && not (t.StartsWith "trace")
        && not (t.StartsWith "sqlite_stat"))
    use tx = new LibDB.Sqlite.Transaction(into)
    copyRows
      conn
      "SELECT * FROM main.package_ops
       WHERE seq > (SELECT coalesce(max(seq), 0) FROM base.package_ops)"
      into
      "package_ops"
    for t in others do
      let differs =
        int64Of
          conn
          $"SELECT EXISTS (SELECT * FROM main.\"{t}\" EXCEPT SELECT * FROM base.\"{t}\")
             OR EXISTS (SELECT * FROM base.\"{t}\" EXCEPT SELECT * FROM main.\"{t}\")"
      if differs <> 0L then
        run into $"DELETE FROM \"{t}\""
        copyRows conn $"SELECT * FROM main.\"{t}\"" into t
    tx.Commit()
    refold

/// Names <param store> binds to a hash with no body, as it is or after a re-fold of its log: the
/// live store can keep a body its log no longer carries, and the re-fold is what shows an op that
/// was lost.
let brokenBindings (store : Store) : Option<string> =
  let conn = LibDB.Sqlite.Private.connection store
  match dangling conn "main" with
  | _ :: _ as live ->
    Some("names bound to a hash with no body:\n" + String.concat "\n" live)
  | [] ->
    let image = baseOf store
    run conn $"ATTACH 'file:{image}?immutable=1' AS base"
    let after =
      try
        // an op's id is its content's hash, so the blobs need no compare
        let changed =
          int64Of
            conn
            "SELECT count(*) FROM base.package_ops b
             WHERE NOT EXISTS (SELECT 1 FROM main.package_ops p
               WHERE p.seq = b.seq AND p.id = b.id AND p.branch_id = b.branch_id
                 AND p.commit_hash IS b.commit_hash)"
          <> 0L
        let added =
          int64Of
            conn
            "SELECT count(*) FROM main.package_ops
             WHERE seq > (SELECT coalesce(max(seq), 0) FROM base.package_ops)"
        if not changed && added = 0L then
          // No op past the base's: a re-fold would apply none and leave the base's projections.
          Ok(dangling conn "base")
        else
          Error(refolded conn image changed)
      finally
        run conn "DETACH base"
    let after =
      match after with
      | Ok found -> found
      | Error refold ->
        try
          LibDB.Seed.growIfNeeded refold ignore<string> |> ignore<bool>
          dangling (LibDB.Sqlite.Private.connection refold) "main"
        finally
          LibDB.Sqlite.Private.release refold
          System.IO.Directory.Delete(refold.home, true)
    match after with
    | [] -> None
    | broken ->
      Some(
        "after a re-fold of the log, names bound to a hash with no body:\n"
        + String.concat "\n" broken
      )
