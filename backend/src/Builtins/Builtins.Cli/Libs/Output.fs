/// Standard libraries for printing and output
module Builtins.Cli.Libs.Output

open System.Threading.Tasks

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Effects

module Builtin = LibExecution.Builtin
module Dval = LibExecution.Dval
open Builtin.Shortcuts

/// The process printing, so text that lands after its command returned can say whose it is.
let private writer () : Option<System.Guid> =
  LibExecution.Scheduler.Scheduler.CurrentProcess |> Option.map (fun p -> p.id)


// One value for every write: printing is a hot path.
let private written = Dval.resultOk KTUnit KTInt64 DUnit

let fns () : List<BuiltInFn> =
  [ { name = fn "consoleWrite" 0
      typeParams = []
      parameters =
        [ Param.make "stream" TInt64 "1 for stdout, 2 for stderr"
          Param.make "bytes" TBytes "UTF-8 text to write"
          Param.make
            "asWritten"
            TBool
            "Keep every byte. Otherwise colour and style codes are dropped where they would not show: a pipe, a file, `TERM=dumb` (all of them) or `NO_COLOR` (colour only); `CLICOLOR_FORCE` keeps them." ]
      returnType = TypeReference.result TUnit TInt64
      description =
        "Writes <param bytes> to stdout (1) or stderr (2), or gives `Error 9` (EBADF) for any "
        + "other stream. Both streams go out in the order they were written, so an error never "
        + "overtakes output printed before it."
      fn =
        (function
        | state, _, _, [| DInt64 stream; DBytes ref; DBool asWritten |] ->
          let write stream =
            NonBlockingConsole.writeBytes
              (writer ())
              state.output
              stream
              (LibExecution.Bytes.readBytes state ref)
              asWritten
            written
          match stream with
          | 1L -> write NonBlockingConsole.Out
          | 2L -> write NonBlockingConsole.Err
          | _ -> Dval.resultError KTUnit KTInt64 (DInt64 9L)
        | _ -> incorrectArgs ())
      previewable = Impure
      // Output to the person's own terminal, which the default policy allows. Stderr too: a
      // separate effect would put a log line behind a grant.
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
