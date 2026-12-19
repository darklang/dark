/// Test instances that live in the test's own process: a store that is a private layer over the
/// run's starting store, and CLI commands run against it here rather than in a `dark` of their own.
/// Builtins only our own package tests call (`Darklang.Cli.Tests.Instance`).
module Builtins.CliHost.Libs.Instances

open System.Threading.Tasks

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts
open LibExecution.Effects

module Dval = LibExecution.Dval
module Pending = LibExecution.Pending
module Command = Builtins.CliHost.Command

/// The open instances, by home.
let private instances =
  System.Collections.Concurrent.ConcurrentDictionary<string, Store>()

/// A fresh instance at <param home> (`LibDB.TestInstances.openAt`), with an
/// instance policy of its own.
let private openAt (from : Store) (home : string) : unit =
  let store = LibDB.TestInstances.openAt from home
  Command.seedPolicy store |> ignore<List<string>>
  instances[home] <- store

let private find (home : string) : Store =
  match instances.TryGetValue home with
  | true, store -> store
  | false, _ -> Exception.raiseInternal "no instance open there" [ "home", home ]

/// Run one CLI command in <param store>, here: its exit code, stdout and stderr.
///
/// On a thread of its own, sized for the interpreter as the CLI's own is, with nothing of the
/// caller's flowing into it: the command runs a scheduler of its own, as a `dark` would.
let command
  (caller : ExecutionState)
  (store : Store)
  (args : List<string>)
  : Task<int * string * string> =
  let capture = NonBlockingConsole.Capture(caller.output.Late, false)
  let output = NonBlockingConsole.kept capture
  let say (line : string) =
    NonBlockingConsole.write None output NonBlockingConsole.Err (line + "\n")
  let execute () : int =
    match Command.boot false (Array.ofList args) with
    | Error lines ->
      List.iter say lines
      1
    | Ok boot ->
      match Command.branch store boot.branch with
      | Error lines ->
        List.iter say lines
        1
      | Ok(branchId, notes) ->
        List.iter say notes
        let environment =
          Map
            [ "HOME", store.home
              "USERPROFILE", store.home
              "XDG_CONFIG_HOME", System.IO.Path.Combine(store.home, "config")
              if boot.noColor then "NO_COLOR", "1" ]
        let host =
          Command.host store caller.host.cliUnderTest (fun _ _ -> ()) environment
        let pm = LibDB.PackageManager.rt store
        let result =
          LibExecution.HostEvents.runHere (fun () ->
            Command.execute
              store
              caller.builtins
              pm
              output
              host
              boot.trace
              (branchId
               |> Option.defaultValue LibExecution.ProgramTypes.BranchId.Main)
              boot.noSpread
              None
              boot.noScheduler
              boot.args)
        Command.exitCode store caller.builtins pm false say result
  let finished = TaskCompletionSource<int * string * string>()
  let thread =
    System.Threading.Thread(
      (fun () ->
        try
          let code = execute ()
          let _, out, err = capture.Close()
          finished.SetResult((code, out, err))
        with e ->
          finished.SetException e),
      LibExecution.HostEvents.threadStackBytes,
      IsBackground = true,
      Name = "dark-instance"
    )
  use _ = System.Threading.ExecutionContext.SuppressFlow()
  thread.Start()
  finished.Task


let private requirePackageTest (state : ExecutionState) : unit =
  if not state.test.isPackageTest then
    raiseRTE (
      RuntimeError.UncaughtException(
        "test instances need a running package test",
        []
      )
    )

let private outputType = TTuple(TUInt8, TString, [ TString ])

let testFns : List<BuiltInFn> =
  [ { name = fn "testInstanceOpen" 0
      typeParams = []
      parameters = [ Param.make "home" TString "the instance's home, which exists" ]
      returnType = TUnit
      description =
        "Opens a test instance at <param home>: its store is a layer only this process opens, "
        + "starting as the run's starting store."
      fn =
        (function
        | state, _, _, [| DString home |] ->
          requirePackageTest state
          openAt state.store home
          DUnit
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native; Effect.Raise ]
      deprecated = NotDeprecated }

    { name = fn "testInstanceCommand" 0
      typeParams = []
      parameters =
        [ Param.make "home" TString "an open instance's home"
          Param.make "args" (TList TString) "the command line, without `dark`" ]
      returnType = outputType
      description =
        "Runs one CLI command in the test instance at <param home>, in this process. "
        + "Returns its exit code, stdout and stderr."
      fn =
        (function
        | state, _, _, [| DString home; DList(_, Items args) |] ->
          requirePackageTest state
          let args =
            args
            |> List.map (function
              | DString s -> s
              | _ -> incorrectArgs ())
          task {
            let! code, out, err = command state (find home) args
            return DTuple(DUInt8(byte code), DString out, [ DString err ])
          }
          |> Pending.ofTask
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native; Effect.Raise ]
      deprecated = NotDeprecated }

    { name = fn "testInstanceBrokenBindings" 0
      typeParams = []
      parameters = [ Param.make "home" TString "an open instance's home" ]
      returnType = TypeReference.option TString
      description =
        "What is wrong with the bindings of the test instance at <param home>, as it is or "
        + "after a re-fold of its log: the names bound to a hash with no body."
      fn =
        (function
        | state, _, _, [| DString home |] ->
          requirePackageTest state
          match LibDB.TestInstances.brokenBindings (find home) with
          | Some message -> Dval.optionSome KTString (DString message)
          | None -> Dval.optionNone KTString
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native; Effect.Raise ]
      deprecated = NotDeprecated }

    { name = fn "testInstanceClose" 0
      typeParams = []
      parameters = [ Param.make "home" TString "an open instance's home" ]
      returnType = TUnit
      description = "Closes the test instance at <param home>. Its home stays."
      fn =
        (function
        | state, _, _, [| DString home |] ->
          requirePackageTest state
          match instances.TryRemove home with
          | true, store -> LibDB.Sqlite.Private.release store
          | false, _ -> ()
          DUnit
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.Native; Effect.Raise ]
      deprecated = NotDeprecated } ]

let testBuiltins () = LibExecution.Builtin.make [] testFns
