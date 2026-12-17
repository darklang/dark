module Builtins.Cli.Libs.Terminal

open System.Threading.Tasks

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts
open LibExecution.Effects

module VT = LibExecution.ValueType
module Dval = LibExecution.Dval


/// Read one terminal dimension, preferring an explicit environment override.
let private getDimension
  (envVar : string)
  (consoleFn : unit -> int)
  (fallback : int)
  : int64 =
  try
    match System.Environment.GetEnvironmentVariable envVar with
    | null ->
      let value = consoleFn ()
      if value > 0 then int64 value else int64 fallback
    | envValue ->
      match System.Int32.TryParse envValue with
      | true, value when value > 0 -> int64 value
      | _ -> int64 fallback
  with _ ->
    int64 fallback


/// Read the kernel's current terminal window size without a process spawn.
let private tryUnixTerminalSize () : (int64 * int64) option =
  [ 1; 0; 2 ] |> List.tryPick LibExecution.Host.terminalWindowSize


/// Return the current terminal size.
///
/// Prefer the Unix terminal API, then fall back to environment values,
/// `System.Console`, or 80×24.
let terminalSize () : int64 * int64 =
  match tryUnixTerminalSize () with
  | Some size -> size
  | None ->
    let width = getDimension "COLUMNS" (fun () -> System.Console.WindowWidth) 80
    let height = getDimension "LINES" (fun () -> System.Console.WindowHeight) 24
    (width, height)


/// A column count as the text helpers take it. Past Int32 is wider than any row, so it clips the
/// same as Int32's limit.
let private columns (maxWidth : int64) : int =
  int (
    System.Math.Clamp(
      maxWidth,
      int64 System.Int32.MinValue,
      int64 System.Int32.MaxValue
    )
  )


// The terminal probes declare no effect on purpose: they read the tty and its environment, and
// have to work under deny-all so the TUI can draw the permission prompt itself.
let fns () : List<BuiltInFn> =
  [ { name = fn "cliTerminalSize" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType = TTuple(TInt64, TInt64, [])
      description = "Sample terminal width and height together as (columns, rows)"
      fn =
        (function
        | _, _, _, [| DUnit |] ->
          let (width, height) = terminalSize ()
          DTuple(Dval.dint64 (int64 width), Dval.dint64 (int64 height), [])
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "cliTerminalIsatty" 0
      typeParams = []
      parameters =
        [ Param.make "fd" TInt64 "0 for stdin, 1 for stdout, 2 for stderr" ]
      returnType = TBool
      description =
        "isatty(3) for the standard descriptors: whether stdin (0), stdout (1) or stderr (2) is a "
        + "terminal. False for any other descriptor."
      fn =
        (function
        | _, _, _, [| DInt64 fd |] ->
          // .NET's redirection flags rather than an ioctl, so it works on macOS and Windows too.
          let answer =
            match fd with
            | 0L -> not System.Console.IsInputRedirected
            | 1L -> not System.Console.IsOutputRedirected
            | 2L -> not System.Console.IsErrorRedirected
            | _ -> false
          DBool answer
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "ioTerminalMode" 0
      typeParams = []
      parameters =
        [ Param.make "fd" TInt64 "The terminal's descriptor: 0, 1 or 2"
          Param.make
            "raw"
            TBool
            "Raw (true), or back to the mode the terminal started in (false)"
          Param.make
            "atExit"
            (TypeReference.option TBytes)
            "What to write to the terminal when this process ends, in place of what was given before: at most 512 bytes, and empty for nothing. None keeps it." ]
      returnType = TypeReference.result TUnit TInt64
      description =
        "Raw mode reads each key as it is typed: no echo, no line editing, Ctrl+C and Ctrl+S as "
        + "bytes rather than signals. Off goes back to the mode the terminal had when this "
        + "process first changed it. When the process ends, however it ends (an exit, a crash, "
        + "an INT or a TERM), the terminal gets <param atExit> and goes back to that mode too. "
        + "Error holds the errno."
      fn =
        (function
        | state, _, _, [| DInt64 fd; DBool raw; atExit |] ->
          let atExit =
            match atExit with
            | DEnum(_, _, _, "Some", [ DBytes bytes ]) ->
              // after what is already queued for the screen, which the old bytes still undo
              NonBlockingConsole.wait ()
              Some(LibExecution.Bytes.readBytes state bytes)
            | _ -> None
          let result =
            if fd < 0L || fd > int64 System.Int32.MaxValue then
              Error 9
            else
              LibExecution.Host.terminalMode (int fd) raw atExit
          match result with
          | Ok() -> Dval.resultOk KTUnit KTInt64 DUnit
          | Error errno ->
            Dval.resultError KTUnit KTInt64 (Dval.dint64 (int64 errno))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Stdin; Effect.Stdout ]
      deprecated = NotDeprecated }


    { name = fn "cliTerminalStyledWidth" 0
      typeParams = []
      parameters =
        [ Param.make "text" TString "One logical row, possibly carrying SGR styling" ]
      returnType = TInt64
      description = "Terminal columns occupied by text that may carry SGR styling"
      fn =
        (function
        | _, _, _, [| DString text |] ->
          text |> TerminalText.styledWidth |> int64 |> Dval.dint64
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "cliTerminalClipToWidth" 0
      typeParams = []
      parameters =
        [ Param.make "text" TString "One logical row, possibly carrying SGR styling"
          Param.make "maxWidth" TInt64 "Terminal columns to clip to" ]
      returnType = TString
      description =
        "Clip styled text to a column count, keeping SGR and dropping other escapes and control characters"
      fn =
        (function
        | _, _, _, [| DString text; DInt64 maxWidth |] ->
          DString(TerminalText.clipToWidth text (columns maxWidth))
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated } ]

let builtins () = LibExecution.Builtin.make [] (fns ())
