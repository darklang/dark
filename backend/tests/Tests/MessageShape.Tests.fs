/// CLI messages on stderr take their `error:`, `warning:` and `hint:` from the helpers.
module Tests.MessageShape

open Expecto
open Prelude

/// A print in `packages/darklang/cli` handed a string that starts with its own `Error:`,
/// `Warning:`, `Hint:` or `Usage:`: `printErr`, `printWarning`, `printHint` and
/// `Stderr.usage` (`cli/core.dark`) add the marker. `cli/docs/` is left out: its prints are
/// example scripts inside the docs text.
let noLiteralMarkers =
  test "CLI prints take their markers from the helpers" {
    let root =
      System.IO.Path.Combine(LibConfig.Dirs.sourceRootDir, "packages/darklang/cli")
    let docs = System.IO.Path.Combine(root, "docs")
    let marker =
      System.Text.RegularExpressions.Regex(
        """(printErr|printWarning|printHint|printErrorLine|Stderr\.line|Stderr\.note|refuse\(\s*state,)\(?\s*\$?"(Error|Warning|Hint|Usage|error|warning|hint|usage|Script error|Internal error)[: ]"""
      )
    let found =
      System.IO.Directory.GetFiles(
        root,
        "*.dark",
        System.IO.SearchOption.AllDirectories
      )
      |> Array.filter (fun path -> not (path.StartsWith docs))
      |> Array.sort
      |> Array.collect (fun path ->
        System.IO.File.ReadAllLines path
        |> Array.indexed
        |> Array.filter (fun (_, line) -> marker.IsMatch line)
        |> Array.map (fun (i, line) ->
          $"  {System.IO.Path.GetRelativePath(root, path)}:{i + 1}: {line.Trim()}"))
      |> List.ofArray
    if not (List.isEmpty found) then
      failtest (
        "these print their own marker; use printErr, printWarning, printHint or "
        + "Stderr.usage:\n"
        + String.concat "\n" found
      )
  }

let tests = testList "messageShape" [ noLiteralMarkers ]
