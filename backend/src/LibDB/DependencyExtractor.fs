/// Extracts dependency references from AST expressions.
/// Used to track what functions/types/values reference what other functions/types/values.
module LibDB.DependencyExtractor

open Prelude
open LibExecution.ProgramTypes

module PT = LibExecution.ProgramTypes
module PackageItem = LibDB.PackageItem


/// A dep edge: referenced item's kind + hash + user-typed FQN. `location`
/// is `None` for builtins and unresolved names.
// Later, we might extend dependency-tracking to include Secrets and DBs
// that are referenced, as well as other things that can be referenced.
// And we may track the _purity_ of the dependencies in the same space.
type Dependency =
  { hash : Hash; itemKind : PT.ItemKind; location : Option<PT.ItemLocation> }

/// Extract package Hash from a NameResolution if it resolved to a Package.
/// The location stored on the NR rides along into the Dependency record.
let private extractFromNameResolution
  (nr : PT.NameResolution<'a>)
  (itemKind : PT.ItemKind)
  (getPackageHash : 'a -> Option<Hash>)
  : List<Dependency> =
  match nr.resolved with
  | Ok resolved ->
    match getPackageHash resolved.name with
    | Some hash ->
      [ { hash = hash; itemKind = itemKind; location = resolved.location } ]
    | None -> []
  | Error _ -> []


/// One node in the iterative dependency walk. Persisted declarations must not be
/// able to exhaust the process stack.
type private Work =
  | TypeRef of PT.TypeReference
  | Expr of PT.Expr
  | StringSegment of PT.StringSegment
  | MatchPattern of PT.MatchPattern
  | MatchCase of PT.MatchCase
  | PipeExpr of PT.PipeExpr

// Runs on every op of a reload: a Stack keeps deep ASTs off the call stack, no list cell per node.
let private extract (roots : List<Work>) : List<Dependency> =
  let work = System.Collections.Generic.Stack<Work>()
  let mutable dependencies : List<Dependency> = []

  let pushInOrder (items : List<Work>) : unit =
    items |> List.rev |> List.iter work.Push

  let pushTypesInOrder (types : List<PT.TypeReference>) : unit =
    types |> List.rev |> List.iter (TypeRef >> work.Push)

  let pushExprsInOrder (exprs : List<PT.Expr>) : unit =
    exprs |> List.rev |> List.iter (Expr >> work.Push)

  let addNameResolution
    (nr : PT.NameResolution<'a>)
    (itemKind : PT.ItemKind)
    (getPackageHash : 'a -> Option<Hash>)
    : unit =
    for dependency in extractFromNameResolution nr itemKind getPackageHash do
      dependencies <- dependency :: dependencies

  /// A chosen implementation is an ordinary fn edge; one deferred to a type param, or not yet
  /// known, names no fn of its own.
  let addChoice (choice : PT.FQFnName.ImplChoice) : unit =
    match choice with
    | PT.FQFnName.Chosen r ->
      dependencies <-
        { hash = r.name; itemKind = PT.ItemKind.Fn; location = r.location }
        :: dependencies
    | PT.FQFnName.FromTypeParam _
    | PT.FQFnName.Unknown -> ()

  pushInOrder roots

  while work.Count > 0 do
    match work.Pop() with
    | TypeRef typeRef ->
      match typeRef with
      | PT.TUnit
      | PT.TBool
      | PT.TInt8
      | PT.TUInt8
      | PT.TInt16
      | PT.TUInt16
      | PT.TInt32
      | PT.TUInt32
      | PT.TInt64
      | PT.TUInt64
      | PT.TInt128
      | PT.TUInt128
      | PT.TBigInt
      | PT.TFloat64
      | PT.TFloat32
      | PT.TDecimal
      | PT.TChar
      | PT.TString
      | PT.TUuid
      | PT.TDateTime
      | PT.TBytes
      | PT.TSecret
      | PT.TVariable _ -> ()

      | PT.TStream inner
      | PT.TList inner -> work.Push(TypeRef inner)

      | PT.TDict(key, value) ->
        work.Push(TypeRef key)
        work.Push(TypeRef value)

      | PT.TTuple(first, second, rest) ->
        pushTypesInOrder rest
        work.Push(TypeRef second)
        work.Push(TypeRef first)

      | PT.TCustomType(nr, typeArgs) ->
        addNameResolution nr PT.ItemKind.Type PackageItem.typePackageHash
        pushTypesInOrder typeArgs

      | PT.TFn(args, ret) ->
        work.Push(TypeRef ret)
        pushTypesInOrder (NEList.toList args)

    | StringSegment segment ->
      match segment with
      | PT.StringText _ -> ()
      | PT.StringInterpolation expr -> work.Push(Expr expr)

    | MatchPattern pattern ->
      // Patterns currently contain no package references; keep the walk iterative.
      match pattern with
      | PT.MPUnit _
      | PT.MPBool _
      | PT.MPInt8 _
      | PT.MPUInt8 _
      | PT.MPInt16 _
      | PT.MPUInt16 _
      | PT.MPInt32 _
      | PT.MPUInt32 _
      | PT.MPInt64 _
      | PT.MPInt64Suffixed _
      | PT.MPUInt64 _
      | PT.MPInt128 _
      | PT.MPUInt128 _
      | PT.MPBigInt _
      | PT.MPFloat64 _
      | PT.MPFloat64Suffixed _
      | PT.MPFloat32 _
      | PT.MPDecimal _
      | PT.MPChar _
      | PT.MPString _
      | PT.MPVariable _ -> ()

      | PT.MPList(_, patterns)
      | PT.MPEnum(_, _, patterns) ->
        patterns |> List.rev |> List.iter (MatchPattern >> work.Push)

      | PT.MPListCons(_, head, tail) ->
        work.Push(MatchPattern tail)
        work.Push(MatchPattern head)

      | PT.MPTuple(_, first, second, rest) ->
        rest |> List.rev |> List.iter (MatchPattern >> work.Push)
        work.Push(MatchPattern second)
        work.Push(MatchPattern first)

      | PT.MPOr(_, patterns) ->
        patterns
        |> NEList.toList
        |> List.rev
        |> List.iter (MatchPattern >> work.Push)

      | PT.MPAs(_, pattern, _) -> work.Push(MatchPattern pattern)

      | PT.MPRecord(_, fields) ->
        fields |> List.rev |> List.iter (snd >> MatchPattern >> work.Push)

    | MatchCase case ->
      work.Push(Expr case.rhs)
      case.whenCondition |> Option.iter (Expr >> work.Push)
      work.Push(MatchPattern case.pat)

    | PipeExpr pipeExpr ->
      match pipeExpr with
      | PT.EPipeLambda(_, _, body) -> work.Push(Expr body)

      | PT.EPipeInfix(_, _, body, implFn) ->
        addChoice implFn
        work.Push(Expr body)

      | PT.EPipeFnCall(_, nr, typeArgs, args, _) ->
        addNameResolution nr PT.ItemKind.Fn PackageItem.fnPackageHash
        pushExprsInOrder args
        pushTypesInOrder typeArgs

      | PT.EPipeEnum(_, nr, _, fields) ->
        addNameResolution nr PT.ItemKind.Type PackageItem.typePackageHash
        pushExprsInOrder fields

      | PT.EPipeVariable(_, _, args) -> pushExprsInOrder args

    | Expr expr ->
      match expr with
      | PT.EUnit _
      | PT.EBool _
      | PT.EInt8 _
      | PT.EUInt8 _
      | PT.EInt16 _
      | PT.EUInt16 _
      | PT.EInt32 _
      | PT.EUInt32 _
      | PT.EInt64 _
      | PT.EInt64Suffixed _
      | PT.EUInt64 _
      | PT.EInt128 _
      | PT.EUInt128 _
      | PT.EBigInt _
      | PT.EFloat64 _
      | PT.EFloat64Suffixed _
      | PT.EFloat32 _
      | PT.EDecimal _
      | PT.EChar _
      | PT.EVariable _
      | PT.EArg _
      | PT.ESelf _ -> ()

      | PT.EString(_, segments) ->
        segments |> List.rev |> List.iter (StringSegment >> work.Push)

      | PT.EUnwrap(_, operand) -> work.Push(Expr operand)

      | PT.EIf(_, condition, thenExpr, elseExpr) ->
        elseExpr |> Option.iter (Expr >> work.Push)
        work.Push(Expr thenExpr)
        work.Push(Expr condition)

      | PT.EPipe(_, lhs, parts) ->
        parts |> List.rev |> List.iter (PipeExpr >> work.Push)
        work.Push(Expr lhs)

      | PT.EMatch(_, arg, cases) ->
        cases |> List.rev |> List.iter (MatchCase >> work.Push)
        work.Push(Expr arg)

      | PT.ELet(_, _pattern, typ, value, body) ->
        work.Push(Expr body)
        work.Push(Expr value)
        typ |> Option.iter (TypeRef >> work.Push)

      | PT.EList(_, items) -> pushExprsInOrder items

      | PT.EDict(_, pairs) ->
        // Track dependencies in both dictionary keys and values.
        for key, value in List.rev pairs do
          work.Push(Expr value)
          work.Push(Expr key)

      | PT.ETuple(_, first, second, rest) ->
        pushExprsInOrder rest
        work.Push(Expr second)
        work.Push(Expr first)

      | PT.EApply(_, fnExpr, typeArgs, args) ->
        pushExprsInOrder (NEList.toList args)
        pushTypesInOrder typeArgs
        work.Push(Expr fnExpr)

      | PT.EFnName(_, nr, boundImpls, typeArgs) ->
        pushTypesInOrder typeArgs
        addNameResolution nr PT.ItemKind.Fn PackageItem.fnPackageHash
        // What this call worked out for the callee's bounds is a fn this item now depends on:
        // that edge is what offers a newer implementation through `propagate` rather than
        // letting it change under the call.
        for b in boundImpls do
          addChoice b.choice
        // `Show.show` depends on the trait: editing the trait repoints every
        // caller, which is what makes a changed method signature visible.
        match nr.resolved with
        | Ok { name = PT.FQFnName.TraitMethod { trait_ = traitHash
                                                method_ = _
                                                implFn = implFn }
               location = loc } ->
          dependencies <-
            { hash = traitHash; itemKind = PT.ItemKind.Trait; location = loc }
            :: dependencies
          // And on the implementation it was resolved to, which is an ordinary fn edge: that
          // is what makes a newer implementation an ordinary repoint, offered by `propagate`
          // and refusable by `pin`, rather than something that changes under the call.
          // Only a CHOSEN implementation is an edge. A call that defers to a type param names
          // no fn of its own; the edge for that one belongs to the CALLER, which recorded what
          // its type argument implied.
          addChoice implFn
        | _ -> ()

      | PT.ELambda(_, _, body) -> work.Push(Expr body)

      | PT.EInfix(_, _, lhs, rhs, implFn) ->
        // An operator that resolved to one of your implementations depends on it, exactly as a
        // written-out call does: that edge is how a newer implementation is offered to you.
        addChoice implFn
        work.Push(Expr rhs)
        work.Push(Expr lhs)

      | PT.ERecord(_, nr, typeArgs, fields) ->
        addNameResolution nr PT.ItemKind.Type PackageItem.typePackageHash
        fields |> List.map snd |> pushExprsInOrder
        pushTypesInOrder typeArgs

      | PT.ERecordFieldAccess(_, record, _) -> work.Push(Expr record)

      | PT.ERecordUpdate(_, record, updates) ->
        updates |> NEList.toList |> List.map snd |> pushExprsInOrder
        work.Push(Expr record)

      | PT.EEnum(_, nr, typeArgs, _, fields) ->
        addNameResolution nr PT.ItemKind.Type PackageItem.typePackageHash
        pushExprsInOrder fields
        pushTypesInOrder typeArgs

      | PT.EValue(_, nr) ->
        addNameResolution nr PT.ItemKind.Value PackageItem.valuePackageHash
        addNameResolution nr PT.ItemKind.Secret PackageItem.secretPackageHash

      | PT.EStatement(_, first, next) ->
        work.Push(Expr next)
        work.Push(Expr first)

  List.rev dependencies


/// A bound `'a: Show<X>` references the trait and its type args.
let private traitRefDeps (t : PT.TraitRef) : List<Dependency> =
  (extractFromNameResolution
    t.trait_
    PT.ItemKind.Trait
    (fun (PT.FQTraitName.Package h) -> Some h))
  @ extract (t.typeArgs |> List.map TypeRef)

let private boundDeps (bounds : List<PT.Bound>) : List<Dependency> =
  bounds |> List.collect (fun b -> traitRefDeps b.trait_)


/// Field-by-field equality for `distinct`: what F#'s structural equality decides, without its
/// generic dispatch on every field.
type private SameDependency() =
  interface System.Collections.Generic.IEqualityComparer<Dependency> with
    member _.Equals(a, b) =
      let (Hash x) = a.hash
      let (Hash y) = b.hash
      System.String.Equals(x, y)
      && a.itemKind.Equals b.itemKind
      && (match a.location, b.location with
          | None, None -> true
          | Some l, Some m ->
            System.String.Equals(l.name, m.name)
            && System.String.Equals(l.owner, m.owner)
            && l.modules.Length = m.modules.Length
            && List.forall2
              (fun (p : string) q -> System.String.Equals(p, q))
              l.modules
              m.modules
          | _ -> false)
    member _.GetHashCode d =
      let (Hash x) = d.hash
      match d.location with
      | Some l -> System.HashCode.Combine(x, l.name)
      | None -> x.GetHashCode()

/// <param deps> without repeats, first of each kept: `List.distinct`, which a cold start's fold ran
/// for every item it wrote, through structural hashing.
let private distinct (deps : List<Dependency>) : List<Dependency> =
  let seen = System.Collections.Generic.HashSet<Dependency>(SameDependency())
  deps |> List.filter seen.Add


/// Extract all references from a function definition
let extractFromFn (fn : PT.PackageFn.PackageFn) : List<Dependency> =
  // Deduplicate references
  extract (
    Expr fn.body
    :: (fn.parameters
        |> NEList.toList
        |> List.map (fun parameter -> TypeRef parameter.typ))
    @ [ TypeRef fn.returnType ]
  )
  @ boundDeps fn.bounds
  |> distinct


/// Extract all references from a value definition
let extractFromValue (value : PT.PackageValue.PackageValue) : List<Dependency> =
  extract (Expr value.body :: (value.typ |> Option.map TypeRef |> Option.toList))
  |> distinct


/// Everything a test's body refers to. Nothing can refer to a test, so a
/// test only ever depends on things; it is never a dependency itself.
let extractFromTest (test : PT.PackageTest.PackageTest) : List<Dependency> =
  extract [ Expr test.body ] |> distinct


/// Extract all references from a type definition
let extractFromType (typ : PT.PackageType.PackageType) : List<Dependency> =
  let roots =
    match typ.declaration.definition with
    | PT.TypeDeclaration.Alias typeRef -> [ TypeRef typeRef ]
    | PT.TypeDeclaration.Record fields ->
      fields |> NEList.toList |> List.map (fun field -> TypeRef field.typ)
    | PT.TypeDeclaration.Enum cases ->
      cases
      |> NEList.toList
      |> List.collect (fun case ->
        case.fields |> List.map (fun field -> TypeRef field.typ))

  extract roots @ boundDeps typ.declaration.bounds |> distinct


/// A trait references the types in its method signatures, its supertraits, and the
/// traits its methods' own type params are bounded by.
let extractFromTrait (t : PT.Trait.Trait) : List<Dependency> =
  let roots =
    t.methods
    |> NEList.toList
    |> List.collect (fun m ->
      (m.parameters |> NEList.toList |> List.map (fun p -> TypeRef p.typ))
      @ [ TypeRef m.returnType ])
  extract roots
  @ boundDeps t.bounds
  @ (t.methods |> NEList.toList |> List.collect (fun m -> boundDeps m.bounds))
  |> distinct


/// An impl references its trait (this edge is how a trait finds its impls), its self
/// type, its method fns and its bounds.
let extractFromImpl (i : PT.TraitImpl.TraitImpl) : List<Dependency> =
  traitRefDeps { trait_ = i.trait_; typeArgs = i.traitTypeArgs }
  @ extract [ TypeRef i.self ]
  @ (i.methods
     |> List.collect (fun (_, nr) ->
       extractFromNameResolution nr PT.ItemKind.Fn PackageItem.fnPackageHash))
  @ boundDeps i.bounds
  |> distinct
