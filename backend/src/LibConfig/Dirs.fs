/// The source tree's directories, and which of them a scoped file read may reach.
///
/// Was `LibCloud.Config` until the cloud world's last three modules left. It extends
/// `LibConfig.Config` (which owns runDir and logDir) with the paths under `backend/` that the
/// migration runner and the test harness read, and with the `Root` allowlist `File.fs` enforces.
[<RequireQualifiedAccess>]
module LibConfig.Dirs

open Prelude

module Config = LibConfig.Config

// -------------------------
// Root directories - see File.fs and Root type below
// -------------------------

let rec private gitRoot (dir : string) : string =
  if System.IO.Path.Exists(System.IO.Path.Combine(dir, ".git")) then
    dir
  else
    match System.IO.Path.GetDirectoryName dir with
    | null
    | "" -> System.Environment.CurrentDirectory
    | parent -> gitRoot parent

/// The checkout this runs in: the nearest directory up from the working one with a `.git`.
let sourceRootDir = $"{gitRoot System.Environment.CurrentDirectory}/"

let runDir = Config.runDir
let logDir = Config.logDir

let backendDir = $"{sourceRootDir}backend/"
let testdataDir = $"{backendDir}testfiles/data/"
let migrationsDir = $"{backendDir}migrations/"

// --------------------
// File security
// --------------------

type Root =
  | Testdata
  | Migrations
  | NoCheck

let dir (root : Root) : string =
  match root with
  | Testdata -> testdataDir
  | Migrations -> migrationsDir
  | NoCheck -> ""


// -------------------------
// Running the server
// -------------------------
