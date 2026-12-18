/// Package fns don't take new opaque Bool flags.
module Tests.BoolFlagSites

open Expecto
open Prelude

let private store = TestUtils.TestUtils.store

/// No call passes a bare `true`/`false` to a `Bool` parameter (`LibDB.BoolFlagSites`) unless
/// `backend/tests/bool-flag-sites.txt` lists it. A new one fails here: take a two-case enum
/// named for what the flag means instead. Calls taken away are only noted;
/// `scripts/run-local-exec bool-flag-sites --prune backend/tests/bool-flag-sites.txt` drops them.
let bareBoolCallsAreListed =
  testTask "bare true/false calls are all in backend/tests/bool-flag-sites.txt" {
    let path =
      System.IO.Path.Combine(
        LibConfig.Dirs.sourceRootDir,
        "backend/tests/bool-flag-sites.txt"
      )
    let names = LibDB.Raises.allFnNames store
    let found =
      LibDB.BoolFlagSites.find store names |> LibDB.RaiseSites.baselineLines
    let listed = System.IO.File.ReadAllLines path |> List.ofArray
    let diff = LibDB.RaiseSites.compareToBaseline found listed
    let prune =
      "scripts/run-local-exec bool-flag-sites --prune backend/tests/bool-flag-sites.txt"
    let shown (lines : List<string>) =
      lines |> List.map (fun line -> $"  {line}") |> String.concat "\n"
    if not (List.isEmpty diff.stale) then
      print
        $"note: listed bare true/false calls gone or fewer now; `{prune}` drops them:\n{shown diff.stale}"
    if not (List.isEmpty diff.added) then
      failtest
        $"new bare true/false calls; take a two-case enum named for what the flag means:\n{shown diff.added}"
  }

let tests = testList "boolFlagSites" [ bareBoolCallsAreListed ]
