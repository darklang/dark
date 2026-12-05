/// Messages on stderr take their `error:`, `warning:` and `hint:` from the helpers.
module Tests.MessageShape

open Expecto
open Prelude

open System.Text.RegularExpressions

let private root = LibConfig.Dirs.sourceRootDir

/// Every match of <param pattern> in the files under <param dir> with <param extension>, as
/// `path:line: text`. A pattern may span lines, so a call and its string on the next line count.
let private find
  (dir : string)
  (extension : string)
  (skip : string -> bool)
  (pattern : Regex)
  : List<string> =
  System.IO.Directory.GetFiles(
    System.IO.Path.Combine(root, dir),
    $"*{extension}",
    System.IO.SearchOption.AllDirectories
  )
  |> Array.map (fun path -> System.IO.Path.GetRelativePath(root, path))
  |> Array.filter (fun path -> not (skip path))
  |> Array.sort
  |> Array.collect (fun path ->
    let text = System.IO.File.ReadAllText(System.IO.Path.Combine(root, path))
    let lines = text.Split('\n')
    pattern.Matches text
    |> Seq.map (fun m ->
      let line = text.Substring(0, m.Index).Split('\n').Length
      let shown = lines[line - 1].Trim()
      $"  {path}:{line}: {shown}")
    |> Array.ofSeq)
  |> List.ofArray

let private failIfAny (what : string) (found : List<string>) =
  if not (List.isEmpty found) then
    failtest (what + ":\n" + String.concat "\n" found)

/// `cli/docs/` holds example scripts inside the docs text, and tests check what is printed.
let private notDarkCode (path : string) =
  path.StartsWith "packages/darklang/tests/"
  || path.StartsWith "packages/darklang/cli/docs/"

/// A Dark print handed a string that starts with its own `Error:`, `Warning:`, `Hint:` or
/// `Usage:`: `Stdlib.printError`, `printWarning`, `printHint` and `Stderr.usage` add it.
let darkPrints =
  test "Dark prints take their markers from the helpers" {
    Regex(
      """(printError|printWarning|printHint|printNote|printErrorLine|Stderr\.line|refuse\(\s*state,)\(?\s*\$?"{1,3}\s*(Error|Warning|Hint|Usage|Note|error|warning|hint|usage|note|Script error|Internal error)[: ]"""
    )
    |> find "packages/darklang" ".dark" notDarkCode
    |> failIfAny
      "these print their own marker; use Stdlib.printError, printWarning, printHint or Stderr.usage"
  }

/// A CLI string that spells `error:`, `warning:`, `hint:`, `usage:` or `note:` itself, at its start
/// or on a line of its own, outside the markers `Stdlib.Message` and `View` define.
let cliStrings =
  test "CLI strings take their markers from Stdlib.Message and View" {
    Regex("""("{1,3}|\\n)\s*(error|warning|hint|usage|note):""")
    |> find "packages/darklang/cli" ".dark" notDarkCode
    |> List.filter (fun line -> not (Regex.IsMatch(line, """: val \w+Marker = """)))
    |> failIfAny
      "these spell a marker; use the helpers or the markers in Stdlib.Message and View"
  }

/// F# that writes to stderr spells the same lower-case markers as the Dark helpers.
let fsharpPrints =
  test "F# stderr writes use the lower-case markers" {
    Regex(
      """(eprintfn|eprintf|Console\.Error\.WriteLine|Console\.Error\.Write|logError)\s*\(?\s*\$?"\s*(Error|Warning|Hint|Usage|Note|Script error|Internal error)[: ]"""
    )
    |> find "backend/src" ".fs" (fun _ -> false)
    |> failIfAny
      "these print a capitalised marker; write `error:`, `warning:` or `hint:`"
  }

let tests = testList "messageShape" [ darkPrints; cliStrings; fsharpPrints ]
