/// Persistence + state surface — package manager, traces.
module Builtins.Matter.Builtin

open Prelude
open LibExecution.RuntimeTypes

module Builtin = LibExecution.Builtin
module PT = LibExecution.ProgramTypes


let fnRenames : Builtin.FnRenames = []

/// The package manager a builtin answers from: the run's store's.
let fromStore (state : ExecutionState) : PT.PackageManager =
  LibDB.PackageManager.pt state.store

/// <param pmOf> gives the package manager each builtin answers from, for a run; `fromStore` but
/// in tests that add items of their own.
let builtins (pmOf : ExecutionState -> PT.PackageManager) : Builtins =
  Builtin.combine
    [ // PM (package manager: packages, branches, ops)
      Libs.PM.Packages.builtins pmOf
      Libs.PM.PackageTests.builtins pmOf
      Libs.PM.AtRestCheckGuard.builtins ()
      Libs.PM.PackageOps.builtins pmOf
      Libs.PM.ScmActions.builtins pmOf
      Libs.PM.Permissions.builtins ()
      Libs.PM.Store.builtins ()
      Libs.PM.Scm.builtins ()

      // Traces (reader surface)
      Libs.Traces.builtins ()
      Libs.Secrets.builtins () ]
    fnRenames


let testBuiltins () : Builtins = Libs.PM.PackageTests.testBuiltins ()
