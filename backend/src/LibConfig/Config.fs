module LibConfig.Config

open ConfigDsl

/// The commit this CLI was built from, as 7 characters. A Release CLI embeds it (see
/// Cli.fsproj); a Debug build doesn't, so a commit doesn't recompile anything, and says "dev".
let buildHash : string =
  let embedded =
    try
      match System.Reflection.Assembly.GetEntryAssembly() with
      | null -> None
      | entry ->
        use stream = entry.GetManifestResourceStream("build-hash.txt")
        if isNull stream then
          None
        else
          use reader = new System.IO.StreamReader(stream)
          Some(reader.ReadToEnd().Trim())
    with _ ->
      None
  match embedded with
  | Some hash when hash <> "" -> hash
  | _ -> "dev"

// runDir is for runtime data (DB, logs, etc.) - separate from source code paths
let runDir = $"{StoreLocation.defaultDirectory ()}/"

let logDir = $"{runDir}logs/"

// `runDir` already ends in a separator, so no slash here. This path gets printed.
let dbPath = $"{runDir}data.db"
