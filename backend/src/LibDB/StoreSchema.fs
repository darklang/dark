/// The store's tables, as `migrations/schema/*.sql` declares them.
///
/// The schema is replayed against an existing store: `CREATE ... IF NOT EXISTS` adds what the store
/// lacks and leaves the rest alone. Only a release step changes a table that is already there
/// (`LibDB.Releases`), so a store whose tables still differ from the schema is refused (`mismatch`).
module LibDB.StoreSchema

open Fumble
open LibDB.Sqlite

open Prelude


let private statements (schemaSql : string) : string[] =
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

let private isTable (st : string) =
  st.StartsWith("CREATE TABLE", System.StringComparison.OrdinalIgnoreCase)

let private run (store : Store) (statements : string[]) : unit =
  use conn = LibDB.Sqlite.connect store
  Telemetry.countBy "sql.schema" (int64 statements.Length)
  for st in statements do
    use cmd = conn.CreateCommand()
    cmd.CommandText <- st
    cmd.ExecuteNonQuery() |> ignore<int>


let private isIndex (st : string) =
  st.StartsWith("CREATE INDEX", System.StringComparison.OrdinalIgnoreCase)
  || st.StartsWith("CREATE UNIQUE INDEX", System.StringComparison.OrdinalIgnoreCase)

/// Create the tables, seeded rows and indexes the store lacks, in file order.
let apply (store : Store) (schemaSql : string) : unit =
  run store (statements schemaSql)

/// The tables and seeded rows the store lacks. Before the release steps, so every table a step
/// names exists.
let applyTables (store : Store) (schemaSql : string) : unit =
  run store (statements schemaSql |> Array.filter (isIndex >> not))

/// The indexes the store lacks. After the release steps, since one may name a column a step added.
let applyIndexes (store : Store) (schemaSql : string) : unit =
  run store (statements schemaSql |> Array.filter isIndex)


/// How the store's tables differ from the schema's, if they do. A table the store does not have yet
/// is no difference: `apply` adds it.
let mismatch (store : Store) (schemaSql : string) : Option<string> =
  use fresh = new Microsoft.Data.Sqlite.SqliteConnection("Data Source=:memory:")
  fresh.Open()
  for st in statements schemaSql |> Array.filter isTable do
    use cmd = fresh.CreateCommand()
    cmd.CommandText <- st
    cmd.ExecuteNonQuery() |> ignore<int>

  let freshNames (sql : string) (table : string) : List<string> =
    use cmd = fresh.CreateCommand()
    cmd.CommandText <- sql
    cmd.Parameters.AddWithValue("@t", table)
    |> ignore<Microsoft.Data.Sqlite.SqliteParameter>
    use r = cmd.ExecuteReader()
    [ while r.Read() do
        yield r.GetString 0 ]

  let tablesSql =
    "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE @t"
  let columnsSql = "SELECT name FROM pragma_table_info(@t)"

  freshNames tablesSql "sqlite_%"
  |> List.tryPick (fun table ->
    let want = freshNames columnsSql table |> Set.ofList
    let have =
      Sql.query store columnsSql
      |> Sql.parameters [ "t", Sql.string table ]
      |> Sql.executeRows (fun read -> read.string "name")
      |> Set.ofList
    if Set.isEmpty have then
      None
    else
      match
        Set.toList (Set.difference want have), Set.toList (Set.difference have want)
      with
      | [], [] -> None
      | missing :: _, _ -> Some $"the `{table}` table has no `{missing}` column"
      | [], extra :: _ ->
        Some $"the `{table}` table has a `{extra}` column this dark does not know")
