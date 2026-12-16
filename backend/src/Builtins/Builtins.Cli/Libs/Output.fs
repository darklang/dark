/// Standard libraries for printing and output
module Builtins.Cli.Libs.Output

open System.Threading.Tasks

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Effects

module Builtin = LibExecution.Builtin
open Builtin.Shortcuts

/// The process printing, so text that lands after its command returned can say whose it is.
let private writer () : Option<System.Guid> =
  LibExecution.Scheduler.Scheduler.CurrentProcess |> Option.map (fun p -> p.id)


let fns () : List<BuiltInFn> =
  [ { name = fn "printLine" 0
      typeParams = []
      parameters = [ Param.make "value" TString "The value to be printed." ]
      returnType = TUnit
      description =
        "Prints the given <param value> to the standard output, followed by a newline."
      fn =
        (function
        | state, _, _, [| DString str |] ->
          NonBlockingConsole.write
            (writer ())
            state.output
            NonBlockingConsole.Out
            (str + "\n")
          DUnit
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Stdout ]
      deprecated = NotDeprecated }


    { name = fn "printErrorLine" 0
      typeParams = []
      parameters = [ Param.make "value" TString "The value to be printed." ]
      returnType = TUnit
      description =
        "Prints the given <param value> to the standard error, followed by a newline. For "
        + "everything that is not the answer to what was asked: errors, refusals, warnings, "
        + "hints, progress, prompts. Ordered with stdout, so it never overtakes a line printed "
        + "before it."
      fn =
        (function
        | state, _, _, [| DString str |] ->
          NonBlockingConsole.write
            (writer ())
            state.output
            NonBlockingConsole.Err
            (str + "\n")
          DUnit
        | _ -> incorrectArgs ())
      previewable = Impure
      // Printing, like stdout: output to the person's own terminal, which the default policy
      // allows. A separate effect would put a log line behind a grant.
      callEffects = set [ Effect.Stdout ]
      deprecated = NotDeprecated }


    { name = fn "print" 0
      typeParams = []
      parameters = [ Param.make "value" TString "The value to be printed." ]
      returnType = TUnit
      description = "Prints the given <param value> to the standard output."
      fn =
        (function
        | state, _, _, [| DString str |] ->
          NonBlockingConsole.write
            (writer ())
            state.output
            NonBlockingConsole.Out
            str
          DUnit
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Stdout ]
      deprecated = NotDeprecated }


    { name = fn "stdoutWriteBytes" 0
      typeParams = []
      parameters = [ Param.make "bytes" TBytes "The bytes to write." ]
      returnType = TUnit
      description =
        "Writes <param bytes> to the standard output exactly as they are. Nothing is "
        + "removed from them, whether the output goes to a terminal, a pipe or a file."
      fn =
        (function
        | state, _, _, [| DBytes ref |] ->
          LibExecution.Bytes.withBytes state ref (fun bytes ->
            NonBlockingConsole.writeBytes (writer ()) state.output bytes
            DUnit)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Stdout ]
      deprecated = NotDeprecated }


    { name = fn "printError" 0
      typeParams = []
      parameters = [ Param.make "value" TString "The value to be printed." ]
      returnType = TUnit
      description =
        "Prints the given <param value> to the standard error, with no newline. For a question "
        + "whose answer is typed on the same line."
      fn =
        (function
        | state, _, _, [| DString str |] ->
          NonBlockingConsole.write
            (writer ())
            state.output
            NonBlockingConsole.Err
            str
          DUnit
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Stdout ]
      deprecated = NotDeprecated }


    { name = fn "stdoutCapture" 0
      typeParams = [ "a" ]
      parameters =
        [ Param.make "shown" TBool ""
          Param.makeWithArgs
            "f"
            (TFn(NEList.singleton TUnit, TVariable "a"))
            ""
            [ "unit" ] ]
      returnType = TTuple(TVariable "a", TString, [])
      description =
        "Runs <param f> and keeps what it and the processes it started wrote to either stream, "
        + "in the order it was written. Returns what <param f> returned and that text. With "
        + "<param shown>, the text is printed as well; without, it is only kept. Used to run a "
        + "command and show its output in-frame."
      fn =
        (function
        | state, vm, _, [| DBool shown; DApplicable f |] ->
          task {
            let capture = NonBlockingConsole.Capture(state.output.Late, shown)
            let captured =
              { state with
                  output = NonBlockingConsole.Captured(capture, state.output) }
            let! result =
              LibExecution.Execution.executeApplicable1
                captured
                vm.activeAccess
                f
                DUnit
            let (printed, _, _) = capture.Close()
            match result with
            | Ok value ->
              return DTuple(value, DString(String.normalizeOutside printed), [])
            | Error(error, stack) ->
              vm.nestedCallStack <- stack
              return raiseRTE error
          }
          |> LibExecution.Pending.ofTask
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "stdoutTakeLate" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType = TList(TTuple(TypeReference.option TUuid, TString, []))
      description =
        "Takes what processes wrote after the command that started them under "
        + "<fn stdoutCapture> had returned, with the process that wrote each piece, oldest first."
      fn =
        (function
        | state, _, _, [| DUnit |] ->
          state.output.Late.Take()
          |> List.map (fun (from, text) ->
            DTuple(
              LibExecution.Dval.option KTUuid (Option.map DUuid from),
              DString text,
              []
            ))
          |> LibExecution.Dval.list (
            KTTuple(
              ValueType.Known(
                KTCustomType(
                  LibExecution.Dval.optionType (),
                  [ ValueType.Known KTUuid ]
                )
              ),
              ValueType.Known KTString,
              []
            )
          )
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated } ]


let builtins () = LibExecution.Builtin.make [] (fns ())
