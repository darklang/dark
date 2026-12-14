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


/// One batch's open connection plus its cache of prepared commands, keyed by SQL text.
type Ctx =
  { conn : SqliteConnection
    cmds : System.Collections.Generic.Dictionary<string, SqliteCommand> }

let newCtx (conn : SqliteConnection) : Ctx =
  { conn = conn
    cmds = System.Collections.Generic.Dictionary<string, SqliteCommand>() }

let disposeCtx (ctx : Ctx) : unit =
  for KeyValue(_, cmd) in ctx.cmds do
    cmd.Dispose()
  ctx.cmds.Clear()


/// Get the prepared command for this SQL, building and preparing it on first sight.
let command (ctx : Ctx) (sql : string) : SqliteCommand =
  Telemetry.count "sql.prepared"
  match ctx.cmds.TryGetValue(sql) with
  | true, cmd -> cmd
  | false, _ ->
    let cmd = ctx.conn.CreateCommand()
    cmd.CommandText <- sql
    cmd.Prepare()
    ctx.cmds[sql] <- cmd
    cmd


/// Run a non-query statement and return how many rows it affected.
/// `setParams` populates the command's parameters, which are named with `$name`.
let execRows (ctx : Ctx) (sql : string) (setParams : SqliteCommand -> unit) : int =
  let cmd = command ctx sql
  cmd.Parameters.Clear()
  setParams cmd
  cmd.ExecuteNonQuery()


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
  let cmd = command ctx sql
  cmd.Parameters.Clear()
  setParams cmd
  let value = cmd.ExecuteScalar()
  match value with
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
  let cmd = command ctx sql
  cmd.Parameters.Clear()
  setParams cmd
  let value = cmd.ExecuteScalar()
  match value with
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
  let cmd = command ctx sql
  cmd.Parameters.Clear()
  setParams cmd
  let value = cmd.ExecuteScalar()
  match value with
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
  let cmd = command ctx sql
  cmd.Parameters.Clear()
  setParams cmd
  use reader = cmd.ExecuteReader()
  let hasRow = reader.Read()
  if hasRow then
    let second = if reader.IsDBNull 1 then None else Some(reader.GetString 1)
    Some(reader.GetString 0, second)
  else
    None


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
