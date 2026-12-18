module LibConfig.Config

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
