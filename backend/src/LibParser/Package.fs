/// Parse + lower package files. `parse` is the public entrypoint used by the
/// package loader (LocalExec).
module LibParser.Package

open Prelude
open LibExecution.ProgramTypes

module P = LibParser.Parser
module WT = WrittenTypes
module WT2PT = WrittenTypesToProgramTypes
module WTSourceFile = SourceFile
module PT = LibExecution.ProgramTypes
module RT = LibExecution.RuntimeTypes
module NR = NameResolver
module ItemLocation = LibDB.ItemLocation
module HashStabilization = LibDB.HashStabilization
open LibSerialization.Hashing


type private WTPackageModule =
  { fns : List<WT.PackageFn.PackageFn>
    types : List<WT.PackageType.PackageType>
    values : List<WT.PackageValue.PackageValue>
    traits : List<WT.PackageTrait.PackageTrait>
    impls : List<WT.PackageTraitImpl.PackageTraitImpl>
    tests : List<WT.PackageTest.PackageTest>
    secrets : List<WT.PackageSecret.PackageSecret> }


/// Lower a WT package module to PackageOps (WT2PT lowering + AddX/SetName op
/// generation).
let private wtModuleToOps
  (builtins : RT.Builtins)
  (pm : PT.PackageManager)
  (onMissing : NR.OnMissing)
  (modul : WTPackageModule)
  : List<PT.PackageOp> =
  let types =
    modul.types
    |> List.map (fun typ ->
      WT2PT.PackageType.toPT
        pm
        onMissing
        (WT2PT.PackageType.Name.toModules typ.name)
        typ)

  // Types in this file are not in `pm` yet. Give them real hashes in a
  // temporary overlay so functions, values, and tests can resolve same-file
  // types. The overlay does not save ops.
  let nameBasedHash = ItemLocation.placeholderHash
  let typeOps : List<PT.PackageOp> =
    [ for (wtType, ptType) in List.zip modul.types types do
        yield PT.PackageOp.AddType ptType
        let loc = WT2PT.PackageType.Name.toLocation wtType.name
        yield PT.PackageOp.SetName(loc, PT.PackageType(nameBasedHash loc), None) ]
  let pmWithTypes =
    if List.isEmpty typeOps then
      pm
    else
      typeOps
      |> HashStabilization.computeRealHashes
      |> LibDB.PackageManager.withExtraOps pm

  let fns =
    modul.fns
    |> List.map (fun fn ->
      WT2PT.PackageFn.toPT
        builtins
        pmWithTypes
        onMissing
        (WT2PT.PackageFn.Name.toModules fn.name)
        fn)

  let values =
    modul.values
    |> List.map (fun value ->
      WT2PT.PackageValue.toPT
        builtins
        pmWithTypes
        onMissing
        (WT2PT.PackageValue.Name.toModules value.name)
        value)

  let traits =
    modul.traits
    |> List.map (fun t ->
      WT2PT.Trait.toPT pm onMissing (t.name.owner :: t.name.modules) t)

  let impls =
    modul.impls
    |> List.map (fun i ->
      // Method targets resolve from the impl's own module: its member path.
      WT2PT.TraitImpl.toPT
        builtins
        pm
        onMissing
        (i.name.owner :: i.name.modules @ [ i.name.name ])
        i)
  let tests =
    modul.tests
    |> List.map (fun test ->
      let currentModule = WT2PT.PackageTest.Name.toModules test.name
      WT2PT.PackageTest.toPT builtins pmWithTypes onMissing currentModule test)

  // Emit the original type ops once. The temporary overlay used stabilized
  // copies; the final load pass replaces these SetName placeholders.
  let ops : List<PT.PackageOp> =
    [ yield! typeOps

      for (wtValue, ptValue) in List.zip modul.values values do
        yield PT.PackageOp.AddValue ptValue
        let loc = WT2PT.PackageValue.Name.toLocation wtValue.name
        yield PT.PackageOp.SetName(loc, PT.PackageValue(nameBasedHash loc), None)

      for (wtFn, ptFn) in List.zip modul.fns fns do
        yield PT.PackageOp.AddFn ptFn
        let loc = WT2PT.PackageFn.Name.toLocation wtFn.name
        yield PT.PackageOp.SetName(loc, PT.PackageFn(nameBasedHash loc), None)

      for (wtTrait, ptTrait) in List.zip modul.traits traits do
        yield PT.PackageOp.AddTrait ptTrait
        let loc = WT2PT.Trait.Name.toLocation wtTrait.name
        yield PT.PackageOp.SetName(loc, PT.PackageTrait(nameBasedHash loc), None)

      for (wtImpl, ptImpl) in List.zip modul.impls impls do
        yield PT.PackageOp.AddTraitImpl ptImpl
        let loc = WT2PT.TraitImpl.Name.toLocation wtImpl.name
        yield PT.PackageOp.SetName(loc, PT.PackageTraitImpl(nameBasedHash loc), None)

      for (wtTest, ptTest) in List.zip modul.tests tests do
        yield PT.PackageOp.AddTest ptTest
        let loc = WT2PT.PackageTest.Name.toLocation wtTest.name
        yield PT.PackageOp.SetName(loc, PT.PackageTest(nameBasedHash loc), None)

      for wtSecret in modul.secrets do
        yield PT.PackageOp.AddSecret(WT2PT.PackageSecret.toPT pm wtSecret)
        let loc = WT2PT.PackageSecret.Name.toLocation wtSecret.name
        yield PT.PackageOp.SetName(loc, PT.PackageSecret(nameBasedHash loc), None) ]

  ops

// --- classify package declarations from a parsed package file ---
//
// Package declarations must live under `module Owner...`; the path's first
// segment is the owner and the rest are modules. Items that cannot be package
// declarations become errors.

type private PkgItem =
  | PFn of WT.PackageFn.PackageFn
  | PType of WT.PackageType.PackageType
  | PValue of WT.PackageValue.PackageValue
  | PTrait of WT.PackageTrait.PackageTrait
  | PImpl of WT.PackageTraitImpl.PackageTraitImpl
  | PTest of WT.PackageTest.PackageTest
  | PSecret of WT.PackageSecret.PackageSecret
  | PErr of WT.Range * string

let private noOwner (kind : string) (name : string) : string =
  $"{kind} '{name}' is outside any 'module Owner.…' — package declarations must live inside an owner module"

let private packageItem (item : WTSourceFile.Item) : PkgItem =
  match item with
  | WTSourceFile.Fn(path, fn) ->
    match path with
    | owner :: modules -> PFn(WT.packageFn owner modules fn)
    | [] -> PErr(fn.range, noOwner "function" fn.name.name)
  | WTSourceFile.Type(path, t) ->
    match path with
    | owner :: modules -> PType(WT.packageType owner modules t)
    | [] -> PErr(t.range, noOwner "type" t.name.name)
  | WTSourceFile.Value(path, v) ->
    match path with
    | owner :: modules -> PValue(WT.packageValue owner modules v)
    | [] -> PErr(v.range, noOwner "value" v.name.name)
  | WTSourceFile.Trait(path, t) ->
    match path with
    | owner :: modules -> PTrait(WT.packageTrait owner modules t)
    | [] -> PErr(t.range, noOwner "trait" t.name.name)
  | WTSourceFile.Impl(memberPath, impl) ->
    match memberPath with
    | owner :: rest -> PImpl(WT.packageImpl owner rest impl)
    | [] -> PErr(impl.range, noOwner "impl" impl.trait_.typ.name)
  | WTSourceFile.Test(path, test) ->
    match path with
    | owner :: modules -> PTest(WT.packageTest owner modules test)
    | [] -> PErr(test.range, noOwner "test" test.name.name)
  | WTSourceFile.Secret(path, s) ->
    match path with
    | owner :: modules -> PSecret(WT.packageSecret owner modules s)
    | [] -> PErr(s.range, noOwner "secret" s.name.name)
  | WTSourceFile.Expr(_, e) ->
    PErr(WT.exprRange e, "expressions are not allowed in package files")
  | WTSourceFile.Assertion(_, t) ->
    PErr(t.range, "test assertions are not allowed in package files")

/// Lower a parsed package file to module-qualified package declarations, plus
/// errors for declarations a package file can't hold.
let private packageDecls
  (validated : Validation.ValidatedSourceFile)
  : WTPackageModule * List<WT.Range * string> =
  let sf = Validation.ValidatedSourceFile.toWrittenTypes validated
  let items = WTSourceFile.items sf |> List.map packageItem
  let fns =
    items
    |> List.choose (function
      | PFn f -> Some f
      | _ -> None)
  let types =
    items
    |> List.choose (function
      | PType t -> Some t
      | _ -> None)
  let values =
    items
    |> List.choose (function
      | PValue v -> Some v
      | _ -> None)
  let traits =
    items
    |> List.choose (function
      | PTrait t -> Some t
      | _ -> None)
  let impls =
    items
    |> List.choose (function
      | PImpl i -> Some i
      | _ -> None)
  let tests =
    items
    |> List.choose (function
      | PTest test -> Some test
      | _ -> None)
  let secrets =
    items
    |> List.choose (function
      | PSecret s -> Some s
      | _ -> None)
  let errors =
    items
    |> List.choose (function
      | PErr(r, msg) -> Some(r, msg)
      | _ -> None)
  ({ fns = fns
     types = types
     values = values
     traits = traits
     impls = impls
     tests = tests
     secrets = secrets },
   errors)

/// Parse + lower a package file: the nested module tree gives module-qualified
/// names. Returns `Error diagnostics` on parse failure.
let parse
  (builtins : RT.Builtins)
  (pm : PT.PackageManager)
  (onMissing : NR.OnMissing)
  (contents : string)
  : Result<List<PT.PackageOp>, List<string>> =
  match P.parseFor Validation.Package contents with
  | Error diagnostics -> Error(diagnostics |> List.map (P.renderDiagnostic contents))
  | Ok validated ->
    let (modul, packageErrors) = packageDecls validated
    match packageErrors with
    | [] ->
      let ops = wtModuleToOps builtins pm onMissing modul
      Ok ops
    | errors ->
      Error(
        errors
        |> List.map (fun (r, msg) ->
          $"error at {r.start.row + 1}:{r.start.column + 1}: {msg}")
      )


/// What <param ops> declares, in order. Each entry is a kind, such as "fn", and a full name,
/// such as "Owner.Module.name".
let declarations (ops : List<PT.PackageOp>) : List<string * string> =
  let declared
    (
      previous : PT.PackageOp,
      op : PT.PackageOp
    ) : Option<string * string> =
    let named kind loc = Some(kind, LibDB.ItemLocation.toFQN loc)
    match previous, op with
    | PT.PackageOp.AddType _, PT.PackageOp.SetName(loc, _, _) -> named "type" loc
    | PT.PackageOp.AddFn _, PT.PackageOp.SetName(loc, _, _) -> named "fn" loc
    | PT.PackageOp.AddValue _, PT.PackageOp.SetName(loc, _, _) -> named "val" loc
    | PT.PackageOp.AddTrait _, PT.PackageOp.SetName(loc, _, _) -> named "trait" loc
    | PT.PackageOp.AddTraitImpl _, PT.PackageOp.SetName(loc, _, _) ->
      named "impl" loc
    | PT.PackageOp.AddTest _, PT.PackageOp.SetName(loc, _, _) -> named "test" loc
    | PT.PackageOp.AddSecret _, PT.PackageOp.SetName(loc, _, _) -> named "secret" loc
    | _ -> None
  ops |> List.pairwise |> List.choose declared

/// The full names <param ops> declares more than once. The kinds don't matter: a name holds
/// one item, so a fn and a val with the same name are duplicates too. Stored as they are, one
/// declaration would silently replace the others.
let duplicateDeclarations (ops : List<PT.PackageOp>) : List<string> =
  declarations ops
  |> List.countBy snd
  |> List.filter (fun (_, count) -> count > 1)
  |> List.map fst
  |> List.sort

/// Each call in <param ops> to a fn or value that does not exist, as "Item calls Name". The
/// parser lowers such a call without complaint, since a local variable may stand behind the
/// name, so without this it surfaces only when the call runs.
let unresolvedCalls (ops : List<PT.PackageOp>) : List<string> =
  let named =
    ops
    |> List.choose (function
      | PT.PackageOp.SetName(loc, target, _) ->
        Some(target.hash, LibDB.ItemLocation.toFQN loc)
      | _ -> None)
    |> Map.ofList
  let unresolved (nr : PT.NameResolution<'a>) : List<string> =
    match nr.resolved with
    | Error _ -> [ String.concat "." nr.originalName ]
    | Ok _ -> []
  let rec missing (e : PT.Expr) : List<string> =
    let here =
      match e with
      | PT.EFnName(_, nr, _, _) -> unresolved nr
      | PT.EValue(_, nr) -> unresolved nr
      | PT.EPipe(_, _, parts) ->
        parts
        |> List.collect (function
          | PT.EPipeFnCall(_, nr, _, _, _) -> unresolved nr
          | _ -> [])
      | _ -> []
    here @ (LibExecution.ProgramTypesAst.subExprs e |> List.collect missing)
  ops
  |> List.collect (fun op ->
    let found hash body =
      missing body
      |> List.map (fun name ->
        let item = Map.tryFind hash named |> Option.defaultValue "an unnamed item"
        $"{item} calls {name}, which does not exist")
    match op with
    | PT.PackageOp.AddFn fn -> found fn.hash fn.body
    | PT.PackageOp.AddValue v -> found v.hash v.body
    // a test may call a missing name on purpose, to check the error a run gives
    | _ -> [])
  |> List.distinct
