/// Tests the native terminal mechanisms that Dark cannot provide itself.
module Tests.Terminal

open Expecto
open TestUtils.TestUtils

module TerminalRestoreGuard = Builtins.Cli.Libs.Terminal.TerminalRestoreGuard
module TerminalText = Builtins.Cli.Libs.TerminalText
module Stdin = Builtins.Cli.Libs.Stdin
module HostPosix = LibExecution.HostPosix
module PT = LibExecution.ProgramTypes
module RT = LibExecution.RuntimeTypes


let private red = "\u001b[31m"
let private reset = "\u001b[0m"

let terminalTextTests =
  testList
    "TerminalText"
    [ testMany
        "styledWidth"
        TerminalText.styledWidth
        [ "", 0
          "abc", 3
          $"{red}abc{reset}", 3
          // a non-SGR escape is dropped whole, and so is a bare control character
          "before\u001b[2Jafter", 11
          "a\tb", 2
          "界", 2 ]
      test "clipToWidth keeps styling, drops other escapes, never splits a cluster" {
        Expect.equal
          (TerminalText.clipToWidth $"{red}abcdef" 3)
          $"{red}abc{reset}"
          "styling is retained and costs no columns"
        Expect.equal
          (TerminalText.clipToWidth "界界" 3)
          "界"
          "a double-width cluster that doesn't fit is dropped whole"
        Expect.equal
          (TerminalText.clipToWidth "abc" 0)
          ""
          "a zero width clips everything"
      }
      test
        "clipToWidthAnchored puts the cursor back after a character terminals disagree on" {
        // After `a` and a two-column icon, the next character starts at column 4
        // (one-based).
        Expect.equal
          (TerminalText.clipToWidthAnchored "a🗂b" 10)
          "a🗂\u001b[4Gb"
          "a jump after the icon, to the column the next character was laid out at"
        Expect.equal
          (TerminalText.clipToWidthAnchored "a ✓ b" 10)
          "a ✓\u001b[4G b"
          "a dingbat may have an emoji form, so it is anchored too"
        Expect.equal
          (TerminalText.clipToWidthAnchored "│ ─ · → 界 é" 20)
          "│ ─ · → 界 é"
          "text terminals agree on gets no jumps"
        Expect.equal
          (TerminalText.clipToWidthAnchored "ab🗂" 4)
          "ab🗂"
          "nothing follows the last column, so there is nothing to jump for"
        Expect.equal
          (TerminalText.clipToWidthAnchored $"{red}🗂\u001b[2Jx{reset}" 10)
          $"{red}🗂\u001b[3Gx{reset}"
          "the text's own escapes are dropped as clipToWidth drops them; only the jump is added"
      }
      test "clipToWidthAnchored clips and measures as clipToWidth does" {
        let rows = [ "abcdef"; $"{red}ab{reset}cdef"; "界界界"; "a🙂b🗂c" ]
        let widths = [ 0; 1; 2; 3; 5; 40 ]
        let cases = List.allPairs rows widths
        let withoutJumps (row, width) =
          let anchored = TerminalText.clipToWidthAnchored row width
          System.Text.RegularExpressions.Regex.Replace(
            anchored,
            @"\u001b\[[0-9]+G",
            ""
          )
        let expected (row, width) = TerminalText.clipToWidth row width
        Expect.equal
          (List.map withoutJumps cases)
          (List.map expected cases)
          "only cursor jumps may differ, including on styled rows"
      }
      test "clipToWidth closes styling the cut left open" {
        Expect.equal
          (TerminalText.clipToWidth $"\u001b[1mabc{reset}def" 3)
          $"\u001b[1mabc{reset}"
          "a reset past the cut is still there"
        Expect.equal
          (TerminalText.clipToWidth $"{red}ab{reset}cdef" 3)
          $"{red}ab{reset}c"
          "styling already closed before the cut needs no second reset"
        Expect.equal
          (TerminalText.clipToWidth $"{red}ab\u001b[mcdef" 3)
          $"{red}ab\u001b[mc"
          "the short reset counts too"
        Expect.equal
          (TerminalText.clipToWidth $"{red}abc" 5)
          $"{red}abc"
          "a row that fits is left as it is"
        Expect.equal
          (TerminalText.clipToWidth $"{red}a界" 2)
          $"{red}a{reset}"
          "a wide cluster that doesn't fit is a cut too"
      } ]

/// The LSP's `Content-Length` counts bytes. Every case reads a framed body and
/// then checks what is LEFT on the reader, because over-reading never breaks the
/// body you asked for: it eats the start of the next message.
let readExactlyBytesTests =
  let read (input : string) (length : int) =
    let reader = new System.IO.StringReader(input)
    let result = Stdin.readExactlyBytes reader System.Text.Encoding.UTF8 length
    (result, reader.ReadToEnd())

  testList
    "readExactlyBytes"
    [ test "ascii reads its length and no further" {
        Expect.equal (read "abcdeNEXT" 5) (Ok "abcde", "NEXT") ""
      }
      test "a multi-byte char counts as its bytes, so the next header survives" {
        // the shape that killed the server: a body with "café", then a header
        Expect.equal
          (read "// café\nContent-Length: 2" 9)
          (Ok "// café\n", "Content-Length: 2")
          ""
      }
      test "a surrogate pair is four bytes and is never split" {
        Expect.equal (read "a\U0001F600bNEXT" 6) (Ok "a\U0001F600b", "NEXT") ""
      }
      test "a long body of two-byte chars" {
        let body = System.String('é', 10000)
        Expect.equal (read (body + "NEXT") 20000) (Ok body, "NEXT") ""
      }
      test "zero bytes reads nothing" {
        Expect.equal (read "NEXT" 0) (Ok "", "NEXT") ""
      }
      test "input ending early is an error, not a short body" {
        Expect.isError (fst (read "ab" 5)) ""
      }
      test "a length ending inside a character is an error, not mangled text" {
        Expect.isError (fst (read "éNEXT" 1)) ""
      } ]


/// A key's case is its ConsoleKey name, so every name has to be a case of `Stdin.Key`, or
/// reading that key builds an enum value the type does not have.
let keyNamesAreKeyCases =
  test "every key a console can read is a case of Stdin.Key" {
    let cases =
      match
        LibDB.PackageManager.pt.getType (
          PT.FQTypeName.package (
            LibExecution.PackageRefs.Type.Stdlib.Cli.Stdin.key ()
          )
        )
      with
      | Some t ->
        match t.declaration.definition with
        | PT.TypeDeclaration.Enum cases ->
          cases |> NEList.toList |> List.map (fun c -> c.name) |> Set.ofList
        | other -> failtest $"Stdin.Key is not an enum: {other}"
      | None -> failtest "Stdin.Key is not in the package store"
    let caseOf (key : System.ConsoleKey) =
      match
        Stdin.keyReadToDval
          (System.ConsoleKeyInfo('\000', key, false, false, false))
          None
          1
      with
      | RT.DRecord(_, _, _, fields) ->
        match RT.RecordFields.tryFind "key" fields with
        | Some(RT.DEnum(_, _, _, name, [])) -> name
        | other -> failtest $"no key case in {other}"
      | other -> failtest $"not a KeyRead: {other}"
    let missing =
      System.Enum.GetValues<System.ConsoleKey>()
      |> Array.map caseOf
      |> Array.filter (fun name -> not (Set.contains name cases))
    Expect.isEmpty missing "every ConsoleKey reads as a Stdin.Key case"
    Expect.equal
      (caseOf (enum<System.ConsoleKey> 255))
      "None"
      "a key ConsoleKey does not name reads as None"
  }


let tests =
  testList
    "Terminal"
    [ test "terminal size sample is always positive" {
        let (width, height) = Builtins.Cli.Libs.Terminal.terminalSize ()
        Expect.isGreaterThan width 0L "terminal width should be positive"
        Expect.isGreaterThan height 0L "terminal height should be positive"
      }
      test "an SGR mouse report reads as a button and a zero-based cell" {
        let parse = Builtins.Cli.Libs.Stdin.parseSgrMouse
        let at button row column : Builtins.Cli.Libs.Stdin.MouseEvent option =
          Some
            { button = button
              row = row
              column = column
              shift = false
              alt = false
              ctrl = false }
        Expect.equal
          (parse "0;10;5" 'M')
          (at Builtins.Cli.Libs.Stdin.Left 4 9)
          "column;row, both from one"
        Expect.equal
          (parse "2;1;1" 'M')
          (at Builtins.Cli.Libs.Stdin.Right 0 0)
          "the third button"
        Expect.equal
          (parse "64;3;4" 'M')
          (at Builtins.Cli.Libs.Stdin.WheelUp 3 2)
          "the wheel, away"
        Expect.equal
          (parse "65;3;4" 'M')
          (at Builtins.Cli.Libs.Stdin.WheelDown 3 2)
          "the wheel, toward"
        Expect.equal
          (parse "20;7;2" 'M')
          (Some
            { button = Builtins.Cli.Libs.Stdin.Left
              row = 1
              column = 6
              shift = true
              alt = false
              ctrl = true })
          "shift and ctrl are bits beside the button"
        Expect.equal
          (parse "0;10;5" 'm')
          (at Builtins.Cli.Libs.Stdin.Release 4 9)
          "the left button coming up"
        Expect.equal
          (parse "32;12;5" 'M')
          (at Builtins.Cli.Libs.Stdin.Drag 4 11)
          "moving with the left button held"
        Expect.isNone (parse "2;10;5" 'm') "another button coming up is nothing"
        Expect.isNone (parse "35;10;5" 'M') "moving with no button held is nothing"
        Expect.isNone (parse "66;10;5" 'M') "the sideways wheel"
        Expect.isNone (parse "0;10" 'M') "two numbers are not a report"
        Expect.isNone (parse "0;x;5" 'M') "nor is text"
        Expect.isNone (parse "0;0;5" 'M') "cells count from one"
      }
      test "fallback restoration can be armed, replaced, and disarmed" {
        TerminalRestoreGuard.disarm ()
        let writes = ResizeArray<string>()

        try
          TerminalRestoreGuard.restoreWith writes.Add

          TerminalRestoreGuard.arm "restore-fullscreen"
          TerminalRestoreGuard.restoreWith writes.Add

          TerminalRestoreGuard.arm "restore-inline"
          TerminalRestoreGuard.restoreWith writes.Add

          TerminalRestoreGuard.disarm ()
          TerminalRestoreGuard.restoreWith writes.Add

          Expect.sequenceEqual
            writes
            [ "restore-fullscreen"; "restore-inline" ]
            "only the currently armed restoration sequence should be invoked"
        finally
          TerminalRestoreGuard.disarm ()
      }
      test "file descriptors can seek before a bounded read" {
        let path = System.IO.Path.GetTempFileName()

        try
          System.IO.File.WriteAllText(path, "one\ntwo\nthree\n")

          match HostPosix.openFile path HostPosix.O_RDONLY 0 with
          | Error(errno, message) ->
            failtestf "open failed with errno %d: %s" errno message
          | Ok fd ->
            try
              Expect.equal
                (HostPosix.fdSeek fd 8L HostPosix.SEEK_SET)
                (Ok 8L)
                "seek should return the new absolute byte offset"

              match HostPosix.fdRead fd 6 with
              | Error(errno, message) ->
                failtestf "read failed with errno %d: %s" errno message
              | Ok bytes ->
                Expect.equal
                  (System.Text.Encoding.UTF8.GetString bytes)
                  "three\n"
                  "the bounded read should start at the seeked offset"
            finally
              HostPosix.fdClose fd |> ignore
        finally
          System.IO.File.Delete path
      }
      terminalTextTests
      readExactlyBytesTests
      keyNamesAreKeyCases ]
