/// A batch of raw SQLite statements sharing one connection and one prepared-command
/// cache.
///
/// This is plumbing, not package logic: nothing here knows what a package op is. It
/// exists because the projection writes run tens of thousands of tiny statements during
/// a cold-start grow, and building a fresh `SqliteCommand` (re-parsing the SQL) for each
/// one is most of the cost. Commands are keyed by SQL text, so a caller that reuses the
/// same template pays the parse once per batch. Dynamically built SQL still caches fine
/// as long as the same call site produces the same text.
///
/// Callers hold the `Ctx` for the life of one outer transaction and dispose it after.
module LibDB.PreparedBatch

open System.Threading.Tasks
open Microsoft.Data.Sqlite

open Prelude


/// A statement prepared straight through SQLite, with where each of its parameter names binds.
type Raw =
  { stmt : SQLitePCL.sqlite3_stmt
    count : int
    indexes : System.Collections.Generic.Dictionary<string, int> }

/// One batch's open connection plus its cache of prepared statements, keyed by SQL text.
///
/// Callers fill a `SqliteCommand`'s parameters, but a single statement runs through SQLite
/// directly: a command's run looks every parameter up by name, converting it to UTF-8, and times
/// every step with a stopwatch, which for tens of thousands of one-row statements cost about as
/// much as the statements. A text holding several statements, or a parameter of a type bound
/// here by no rule, still runs through its command.
type Ctx =
  { conn : SqliteConnection
    cmds : System.Collections.Generic.Dictionary<string, SqliteCommand>
    raws : System.Collections.Generic.Dictionary<string, Option<Raw>> }

let newCtx (conn : SqliteConnection) : Ctx =
  { conn = conn
    cmds = System.Collections.Generic.Dictionary<string, SqliteCommand>()
    raws = System.Collections.Generic.Dictionary<string, Option<Raw>>() }

let disposeCtx (ctx : Ctx) : unit =
  for KeyValue(_, cmd) in ctx.cmds do
    cmd.Dispose()
  ctx.cmds.Clear()
  for KeyValue(_, raw) in ctx.raws do
    raw |> Option.iter (fun r -> r.stmt.Dispose())
  ctx.raws.Clear()


/// Get the command for this SQL, building it on first sight. It prepares itself the first time it
/// runs, which a statement that runs directly never does.
let command (ctx : Ctx) (sql : string) : SqliteCommand =
  match ctx.cmds.TryGetValue(sql) with
  | true, cmd -> cmd
  | false, _ ->
    let cmd = ctx.conn.CreateCommand()
    cmd.CommandText <- sql
    ctx.cmds[sql] <- cmd
    cmd

let private rawOf (ctx : Ctx) (sql : string) : Option<Raw> =
  match ctx.raws.TryGetValue(sql) with
  | true, raw -> raw
  | false, _ ->
    let db = ctx.conn.Handle
    let mutable stmt = null
    let mutable tail = null
    let rc = SQLitePCL.raw.sqlite3_prepare_v2 (db, sql, &stmt, &tail)
    SqliteException.ThrowExceptionForRC(rc, db)
    let raw =
      if System.String.IsNullOrWhiteSpace tail then
        Some
          { stmt = stmt
            count = SQLitePCL.raw.sqlite3_bind_parameter_count stmt
            indexes = System.Collections.Generic.Dictionary<string, int>() }
      else
        stmt.Dispose()
        None
    ctx.raws[sql] <- raw
    raw

/// Bind the command's parameters to <param raw>, as the command would have. False, binding
/// nothing more, at a value with no rule here.
let private bindFrom
  (db : SQLitePCL.sqlite3)
  (raw : Raw)
  (cmd : SqliteCommand)
  : bool =
  let stmt = raw.stmt
  let mutable ok = true
  let mutable bound = 0
  let mutable i = 0
  let ps = cmd.Parameters
  while ok && i < ps.Count do
    let param = ps[i]
    let index =
      match raw.indexes.TryGetValue param.ParameterName with
      | true, index -> index
      | false, _ ->
        let name = param.ParameterName
        let at (n : string) = SQLitePCL.raw.sqlite3_bind_parameter_index (stmt, n)
        // a name without its prefix matches any of them, as on a command
        let index =
          match at name with
          | 0 when name <> "" && not ("$@:".Contains name[0]) ->
            [ "$"; "@"; ":" ]
            |> List.map (fun prefix -> at (prefix + name))
            |> List.tryFind (fun i -> i > 0)
            |> Option.defaultValue 0
          | index -> index
        raw.indexes[name] <- index
        index
    if index > 0 then
      bound <- bound + 1
      let rc =
        match param.Value with
        | null -> SQLitePCL.raw.sqlite3_bind_null (stmt, index)
        | :? string as v -> SQLitePCL.raw.sqlite3_bind_text (stmt, index, v)
        | :? int64 as v -> SQLitePCL.raw.sqlite3_bind_int64 (stmt, index, v)
        | :? int as v -> SQLitePCL.raw.sqlite3_bind_int64 (stmt, index, int64 v)
        | :? bool as v ->
          SQLitePCL.raw.sqlite3_bind_int64 (stmt, index, (if v then 1L else 0L))
        | :? (byte[]) as v when v.Length = 0 ->
          SQLitePCL.raw.sqlite3_bind_zeroblob (stmt, index, 0)
        | :? (byte[]) as v ->
          SQLitePCL.raw.sqlite3_bind_blob (stmt, index, System.ReadOnlySpan v)
        | :? float as v -> SQLitePCL.raw.sqlite3_bind_double (stmt, index, v)
        | :? System.DBNull -> SQLitePCL.raw.sqlite3_bind_null (stmt, index)
        | _ ->
          ok <- false
          SQLitePCL.raw.SQLITE_OK
      if ok then SqliteException.ThrowExceptionForRC(rc, db)
    i <- i + 1
  if ok && bound < raw.count then
    // what the command says when a parameter has no value
    invalidOp $"Must add values for the parameters of: {cmd.CommandText}"
  ok

/// Step <param stmt> once, waiting out another writer's lock as a command does.
let private step (db : SQLitePCL.sqlite3) (stmt : SQLitePCL.sqlite3_stmt) : int =
  let mutable rc = SQLitePCL.raw.sqlite3_step stmt
  let mutable waited = 0
  while (rc = SQLitePCL.raw.SQLITE_BUSY || rc = SQLitePCL.raw.SQLITE_LOCKED)
        && waited < 30000 do
    SQLitePCL.raw.sqlite3_reset stmt |> ignore<int>
    System.Threading.Thread.Sleep 150
    waited <- waited + 150
    rc <- SQLitePCL.raw.sqlite3_step stmt
  if rc <> SQLitePCL.raw.SQLITE_ROW && rc <> SQLitePCL.raw.SQLITE_DONE then
    SqliteException.ThrowExceptionForRC(rc, db)
  rc

/// Run <param sql> with <param setParams>' parameters: <param direct> on the statement when it
/// can, else <param viaCommand> on the command.
let private run
  (ctx : Ctx)
  (sql : string)
  (setParams : SqliteCommand -> unit)
  (direct : SQLitePCL.sqlite3_stmt -> 'a)
  (viaCommand : SqliteCommand -> 'a)
  : 'a =
  Telemetry.count "sql.prepared"
  let cmd = command ctx sql
  cmd.Parameters.Clear()
  setParams cmd
  match rawOf ctx sql with
  | Some raw ->
    SQLitePCL.raw.sqlite3_clear_bindings raw.stmt |> ignore<int>
    if bindFrom ctx.conn.Handle raw cmd then
      try
        direct raw.stmt
      finally
        SQLitePCL.raw.sqlite3_reset raw.stmt |> ignore<int>
    else
      viaCommand cmd
  | None -> viaCommand cmd

let private columnValue (stmt : SQLitePCL.sqlite3_stmt) (i : int) : obj =
  match SQLitePCL.raw.sqlite3_column_type (stmt, i) with
  | t when t = SQLitePCL.raw.SQLITE_INTEGER ->
    box (SQLitePCL.raw.sqlite3_column_int64 (stmt, i))
  | t when t = SQLitePCL.raw.SQLITE_FLOAT ->
    box (SQLitePCL.raw.sqlite3_column_double (stmt, i))
  | t when t = SQLitePCL.raw.SQLITE_TEXT ->
    box (SQLitePCL.raw.sqlite3_column_text(stmt, i).utf8_to_string ())
  | t when t = SQLitePCL.raw.SQLITE_BLOB ->
    box (SQLitePCL.raw.sqlite3_column_blob(stmt, i).ToArray())
  | _ -> null

/// The first column of the first row, as `ExecuteScalar` gives it: null for no row or NULL.
let private scalar
  (ctx : Ctx)
  (sql : string)
  (setParams : SqliteCommand -> unit)
  : obj =
  run
    ctx
    sql
    setParams
    (fun stmt ->
      if step ctx.conn.Handle stmt = SQLitePCL.raw.SQLITE_ROW then
        columnValue stmt 0
      else
        null)
    (fun cmd -> cmd.ExecuteScalar())


/// Run a non-query statement and return how many rows it affected.
/// `setParams` populates the command's parameters, which are named with `$name`.
let execRows (ctx : Ctx) (sql : string) (setParams : SqliteCommand -> unit) : int =
  run
    ctx
    sql
    setParams
    (fun stmt ->
      while step ctx.conn.Handle stmt = SQLitePCL.raw.SQLITE_ROW do
        ()
      if SQLitePCL.raw.sqlite3_stmt_readonly stmt <> 0 then
        -1
      else
        SQLitePCL.raw.sqlite3_changes ctx.conn.Handle)
    (fun cmd -> cmd.ExecuteNonQuery())


/// Run a non-query statement, ignoring how many rows it affected.
let exec (ctx : Ctx) (sql : string) (setParams : SqliteCommand -> unit) : unit =
  let _ = execRows ctx sql setParams
  ()


/// Read one optional BLOB scalar. Raises if the column holds something else, since
/// that means the schema and the caller disagree rather than that the row is absent.
let bytesOption
  (ctx : Ctx)
  (sql : string)
  (setParams : SqliteCommand -> unit)
  : Option<byte[]> =
  match scalar ctx sql setParams with
  | :? (byte[]) as bytes -> Some bytes
  | null -> None
  | value when System.Convert.IsDBNull value -> None
  | value ->
    Exception.raiseInternal
      "Expected a BLOB from a prepared-batch scalar read"
      [ "actualType", value.GetType().FullName ]


/// Read one integer scalar, through the same prepared-statement cache. `0L` for no row.
let scalarInt
  (ctx : Ctx)
  (sql : string)
  (setParams : SqliteCommand -> unit)
  : int64 =
  match scalar ctx sql setParams with
  | :? int64 as n -> n
  | :? int as n -> int64 n
  | _ -> 0L

/// Read one optional TEXT scalar. `None` for no row or NULL; raises if the column holds
/// something else, for the same reason `bytesOption` does.
let textOption
  (ctx : Ctx)
  (sql : string)
  (setParams : SqliteCommand -> unit)
  : Option<string> =
  match scalar ctx sql setParams with
  | :? string as s -> Some s
  | null -> None
  | value when System.Convert.IsDBNull value -> None
  | value ->
    Exception.raiseInternal
      "Expected TEXT from a prepared-batch scalar read"
      [ "actualType", value.GetType().FullName ]

/// Read an optional (TEXT, nullable-TEXT) pair from the first row: `None` for no row,
/// and the second column maps NULL to None. Per call site: the SQL and its parameters.
let pairOption
  (ctx : Ctx)
  (sql : string)
  (setParams : SqliteCommand -> unit)
  : Option<string * Option<string>> =
  run
    ctx
    sql
    setParams
    (fun stmt ->
      if step ctx.conn.Handle stmt = SQLitePCL.raw.SQLITE_ROW then
        let text i = SQLitePCL.raw.sqlite3_column_text(stmt, i).utf8_to_string ()
        let second =
          if
            SQLitePCL.raw.sqlite3_column_type (stmt, 1) = SQLitePCL.raw.SQLITE_NULL
          then
            None
          else
            Some(text 1)
        Some(text 0, second)
      else
        None)
    (fun cmd ->
      use reader = cmd.ExecuteReader()
      if reader.Read() then
        let second = if reader.IsDBNull 1 then None else Some(reader.GetString 1)
        Some(reader.GetString 0, second)
      else
        None)


/// Run <param sql> once per row, binding <param columns> of the row to its parameters by position
/// (`?1`, `?2`, ...), as text, on the caller's connection and in its transaction.
///
/// Straight through SQLite rather than through a `SqliteCommand`: a command looks each parameter up
/// by name on every run, turning the name into UTF-8 each time, and for many small rows that costs
/// about as much as writing them. The caller must already hold the write lock (have written in this
/// transaction), since nothing here waits for it.
let insertRows
  (conn : SqliteConnection)
  (sql : string)
  (columns : 'row -> string[])
  (rows : List<'row>)
  : unit =
  if not (List.isEmpty rows) then
    let db = conn.Handle
    let check (rc : int) = SqliteException.ThrowExceptionForRC(rc, db)
    let rc, stmt = SQLitePCL.raw.sqlite3_prepare_v2 (db, sql)
    check rc
    use stmt = stmt
    Telemetry.countBy "sql.insertRows" (int64 rows.Length)
    for row in rows do
      columns row
      |> Array.iteri (fun i value ->
        check (SQLitePCL.raw.sqlite3_bind_text (stmt, i + 1, value)))
      check (SQLitePCL.raw.sqlite3_step stmt)
      check (SQLitePCL.raw.sqlite3_reset stmt)


/// Bind a parameter. Wraps `AddWithValue` so it always returns unit.
let inline p (cmd : SqliteCommand) (name : string) (value : obj) =
  cmd.Parameters.AddWithValue(name, value) |> ignore<SqliteParameter>


/// Bind a `Guid` as its canonical text representation. Without this, the
/// default Microsoft.Data.Sqlite type mapping is `BLOB(16)`, which does
/// not match the TEXT columns we store branch_id / location_id / etc. as,
/// so foreign-key checks fail with "constraint violated" even though
/// the parent row exists. (Fumble's `Sql.uuid` did this implicitly; we
/// replicate it.)
let inline pUuid (cmd : SqliteCommand) (name : string) (value : System.Guid) =
  p cmd name (string value)


/// Bind a `string option` as either the string or DBNull.
let inline pOpt (cmd : SqliteCommand) (name : string) (value : string option) =
  match value with
  | Some s -> p cmd name (box s)
  | None -> p cmd name (box System.DBNull.Value)


/// Bind the location key nearly every projection statement filters on: $owner, $modules
/// (dot-joined) and $name. Per call site, only the location varies.
let inline pLoc
  (cmd : SqliteCommand)
  (location : LibExecution.ProgramTypes.ItemLocation)
  =
  p cmd "$owner" location.owner
  p cmd "$modules" (String.concat "." location.modules)
  p cmd "$name" location.name


/// `pLoc` for any location, and $item_kind for what it is. A module's row is keyed on its own
/// path with an empty name, which no item has.
let pAt
  (cmd : SqliteCommand)
  (location : LibExecution.ProgramTypes.PackageLocation)
  =
  let m = LibExecution.ProgramTypes.PackageLocation.modulePath location
  let name =
    match LibExecution.ProgramTypes.PackageLocation.item location with
    | Some(_, item) -> item.name
    | None -> ""
  p cmd "$owner" m.owner
  p cmd "$modules" (String.concat "." m.modules)
  p cmd "$name" name
  p cmd "$item_kind" (LibExecution.ProgramTypes.PackageLocation.kindString location)
