/// Parsers for environment variables
module LibConfig.ConfigDsl

let getEnv (name : string) : string option =
  let var = System.Environment.GetEnvironmentVariable name
  if var = null then None else Some var

let getEnvExn (name : string) : string =
  match getEnv name with
  | Some s -> s
  | None -> failwith $"Environment variable {name} not set"

let int (name : string) : int = getEnvExn name |> int
