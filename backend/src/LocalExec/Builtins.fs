module LocalExec.Builtins

open System.Threading.Tasks

open Prelude

module RT = LibExecution.RuntimeTypes

let all () : RT.Builtins =
  LibExecution.Builtin.combine
    [ Builtins.Pure.Builtin.builtins ()
      Builtins.Http.Client.Builtin.builtins ()
      Builtins.Language.Builtin.builtins ()
      Builtins.Cli.Builtin.builtins ()
      Builtins.Matter.Builtin.builtins Builtins.Matter.Builtin.fromStore
      Builtins.Matter.Builtin.testBuiltins ()
      Builtins.CliHost.Builtin.builtins ()
      Builtins.CliHost.Builtin.testBuiltins ()
      Builtins.Http.Server.Builtin.builtins ()
      TestUtils.LibTest.builtins () ]
    []
