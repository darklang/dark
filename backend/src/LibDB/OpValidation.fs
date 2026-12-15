/// Checks a batch of PackageOps must pass before anything is written.
///
/// These run against the ops themselves, and none of them write. They exist so an authoring
/// surface can refuse a batch and say why, while the paths that must converge
/// without asking anyone (sync's fold, historical replay) go on accepting
/// everything and resolving it by their own rules.
module LibDB.OpValidation

open Prelude
open LibExecution.ProgramTypes

module PT = LibExecution.ProgramTypes
open LibSerialization.Hashing


let reservedOwners : Set<string> = Set.ofList [ "Darklang" ]

/// Reject changes to package names under a reserved owner, such as `Darklang`.
/// A rename also updates its callers, so check their package locations too.
/// Calling a `Darklang` function is allowed; changing a `Darklang` declaration is not.
let reservedOwnerViolation ops =
  let bindings =
    ops
    |> List.collect PT.packageOpBindingEffects
    |> List.choose (function
      | PT.PackageOp.SetName(location, _, _)
      | PT.PackageOp.Unbind(PT.ItemAt location, _)
      | PT.PackageOp.Decision(_, location, _, PT.DecisionKind.Override _) ->
        Some location.owner
      | _ -> None)
  let references =
    ops
    |> List.collect PT.packageOpReferenceSnapshots
    |> List.map (fun snapshot -> snapshot.location.owner)
  bindings @ references
  |> List.tryFind (fun owner -> Set.contains owner reservedOwners)
  |> Option.map (fun owner ->
    $"cannot change a package name under the reserved owner \"{owner}\"; it is reserved for the bundled standard library")


/// Reject a fn, val or test outside `Darklang.Stdlib.Cli.Posix` that calls a kernel builtin
/// (`PT.FQFnName.isKernelCall`). Other code calls the Posix fns that wrap it.
let kernelCallViolation (ops : List<PT.PackageOp>) : Option<string> =
  let bodies =
    ops
    |> List.choose (function
      | PT.PackageOp.AddFn fn -> Some(PT.PackageFn fn.hash, fn.body)
      | PT.PackageOp.AddValue value -> Some(PT.PackageValue value.hash, value.body)
      | PT.PackageOp.AddTest test -> Some(PT.PackageTest test.hash, test.body)
      | _ -> None)
    |> Map.ofList
  let rec kernelCalls (expr : PT.Expr) : List<string> =
    let named =
      match expr with
      | PT.EFnName(_, { resolved = Ok { name = PT.FQFnName.Builtin b } }, _, _) ->
        [ b ]
      | PT.EPipe(_, _, parts) ->
        parts
        |> List.choose (function
          | PT.EPipeFnCall(_,
                           { resolved = Ok { name = PT.FQFnName.Builtin b } },
                           _,
                           _,
                           _) -> Some b
          | _ -> None)
      | _ -> []
    (named |> List.map _.name |> List.filter PT.FQFnName.isKernelCall)
    @ (LibExecution.ProgramTypesAst.subExprs expr |> List.collect kernelCalls)
  ops
  |> List.tryPick (function
    | PT.PackageOp.SetName(caller, target, _) when
      not (PT.FQFnName.mayCallKernel (caller.owner :: caller.modules))
      ->
      Map.tryFind target bodies
      |> Option.bind (kernelCalls >> List.tryHead)
      |> Option.map (fun callee ->
        let name =
          String.concat "." (caller.owner :: caller.modules @ [ caller.name ])
        $"{name} calls Builtin.{callee}, a kernel call; call the fns in Darklang.Stdlib.Cli.Posix that wrap it")
    | _ -> None)
