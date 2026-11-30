/// What made each build `dark compile` keeps (`compiled_builds`). The store keeps it as text it
/// never reads; `Darklang.Compiler.Builds` writes it and `dark compile -v` shows it.
module LibDB.CompiledBuilds

open Fumble
open LibDB.Sqlite

open Prelude

/// What made the build named <param name>, if it was recorded.
let get (name : string) : Option<string> =
  Sql.query "SELECT about FROM compiled_builds WHERE build_name = @name"
  |> Sql.parameters [ "name", Sql.string name ]
  |> Sql.executeRowOption (fun read -> read.string "about")

/// Record what made the build named <param name>, replacing what was there.
let put (name : string) (about : string) : unit =
  Sql.query
    "INSERT INTO compiled_builds (build_name, about) VALUES (@name, @about)
     ON CONFLICT(build_name) DO UPDATE SET about = excluded.about"
  |> Sql.parameters [ "name", Sql.string name; "about", Sql.string about ]
  |> Sql.executeStatement
