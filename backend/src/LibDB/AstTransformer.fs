/// Transforms AST expressions by replacing UUID references during propagation.
module LibDB.AstTransformer

open Prelude
open LibExecution.ProgramTypes

module PT = LibExecution.ProgramTypes
module PackageItem = LibDB.PackageItem


/// Substitution map for AST rewrites during propagation / SCC stabilization.
///
/// `byLocation` is the authoritative path: when an NR carries a
/// `location`, that field — not its hash — identifies which referent
/// it names. Two unrelated items at different FQNs can share a
/// content hash, so a hash-only map would conflate them and silently
/// rewrite references that point elsewhere.
///
/// `byHash` is the fallback for NRs without a `location` (builtins,
/// resolutions written before location tracking, or test-factory data
/// that bypasses the resolver).
///
type HashMapping =
  {
    byLocation : Map<PT.ItemLocation, Hash>
    byHash : Map<Hash, Hash>
    referenceName :
      Option<Option<PT.Reference>
        -> Option<PT.ItemLocation>
        -> Option<PT.ItemLocation>>

    /// The implementation each trait-method call resolved to, by the node its name is at.
    ///
    /// Filled by the SAVE, from what the at-rest checker proved about the item
    /// (`resolveTraitCalls`), so a call goes on running the implementation it was written
    /// against. Empty everywhere else: propagation and SCC stabilization rewrite hashes, they do
    /// not re-resolve anything.
    resolvedImpls : Map<id, PT.FQFnName.ImplChoice>

    /// What the SAVE worked out for the bounds of the fn each call names, keyed by the call's
    /// name node. The other half of `resolvedImpls`: that one says what a call in a bounded fn's
    /// BODY defers to, this one says which implementation the CALLER's type argument implies.
    boundImpls : Map<id, List<PT.FQFnName.BoundImpl>>

    /// The type the SAVE worked out for each number written without a suffix, by its node,
    /// where that is not Int64 or Float64. `f(0)` is stored as `f(0u16)` was.
    literalTypes : Map<id, PT.TypeReference>
  }

let emptyMapping : HashMapping =
  { byLocation = Map.empty
    byHash = Map.empty
    referenceName = None
    resolvedImpls = Map.empty
    boundImpls = Map.empty
    literalTypes = Map.empty }


/// A bare integer as <param typ>, as an expression and as a pattern; None when it doesn't fit.
let private sizedInt
  (typ : PT.TypeReference)
  (id : id)
  (n : int64)
  : Option<PT.Expr * PT.MatchPattern> =
  let within (lo : int64) (hi : int64) = n >= lo && n <= hi
  match typ with
  | PT.TInt8 when within -128L 127L ->
    Some(PT.EInt8(id, int8 n), PT.MPInt8(id, int8 n))
  | PT.TUInt8 when within 0L 255L ->
    Some(PT.EUInt8(id, uint8 n), PT.MPUInt8(id, uint8 n))
  | PT.TInt16 when within -32768L 32767L ->
    Some(PT.EInt16(id, int16 n), PT.MPInt16(id, int16 n))
  | PT.TUInt16 when within 0L 65535L ->
    Some(PT.EUInt16(id, uint16 n), PT.MPUInt16(id, uint16 n))
  | PT.TInt32 when within -2147483648L 2147483647L ->
    Some(PT.EInt32(id, int32 n), PT.MPInt32(id, int32 n))
  | PT.TUInt32 when within 0L 4294967295L ->
    Some(PT.EUInt32(id, uint32 n), PT.MPUInt32(id, uint32 n))
  | PT.TUInt64 when n >= 0L ->
    Some(PT.EUInt64(id, uint64 n), PT.MPUInt64(id, uint64 n))
  | PT.TInt128 ->
    let v = System.Int128.op_Implicit n
    Some(PT.EInt128(id, v), PT.MPInt128(id, v))
  | PT.TUInt128 when n >= 0L ->
    let v = System.UInt128.op_Implicit (uint64 n)
    Some(PT.EUInt128(id, v), PT.MPUInt128(id, v))
  | PT.TBigInt ->
    let v = System.Numerics.BigInteger n
    Some(PT.EBigInt(id, v), PT.MPBigInt(id, v))
  | _ -> None

let rec private transformPattern
  (mapping : HashMapping)
  (pat : PT.MatchPattern)
  : PT.MatchPattern =
  let r = transformPattern mapping
  match pat with
  | PT.MPInt64(id, n) ->
    Map.tryFind id mapping.literalTypes
    |> Option.bind (fun t -> sizedInt t id n)
    |> Option.map snd
    |> Option.defaultValue pat
  | PT.MPFloat64(id, sign, whole, fraction) when
    Map.tryFind id mapping.literalTypes = Some PT.TFloat32
    ->
    PT.MPFloat32(id, sign, whole, fraction)
  | PT.MPList(id, pats) -> PT.MPList(id, List.map r pats)
  | PT.MPListCons(id, head, tail) -> PT.MPListCons(id, r head, r tail)
  | PT.MPTuple(id, first, second, rest) ->
    PT.MPTuple(id, r first, r second, List.map r rest)
  | PT.MPEnum(id, caseName, fields) -> PT.MPEnum(id, caseName, List.map r fields)
  | PT.MPOr(id, pats) -> PT.MPOr(id, NEList.map r pats)
  | PT.MPAs(id, inner, name) -> PT.MPAs(id, r inner, name)
  | PT.MPRecord(id, fields) ->
    PT.MPRecord(id, fields |> List.map (fun (name, p) -> (name, r p)))
  | _ -> pat

let internal replaceHash
  (mapping : HashMapping)
  (location : Option<PT.ItemLocation>)
  (hash : Hash)
  : Hash =
  match location with
  | Some loc ->
    // No byHash fallback — guards against cross-namespace hash collisions.
    Map.tryFind loc mapping.byLocation |> Option.defaultValue hash
  | None -> Map.tryFind hash mapping.byHash |> Option.defaultValue hash

let private transformNameResolution
  (mapping : HashMapping)
  (nr : PT.NameResolution<'a>)
  (transform : Hash -> 'a) // rebuild the value from a new Hash
  (getPackageId : 'a -> Option<Hash>) // extracts the Hash from a resolved name
  (kind : PT.ItemKind)
  : PT.NameResolution<'a> =
  match nr.resolved with
  | Ok resolved ->
    match getPackageId resolved.name with
    | Some hash ->
      let newHash = replaceHash mapping resolved.location hash
      let newLocation =
        match mapping.referenceName with
        | Some rename ->
          rename (Some(PT.Reference.fromHashAndKind (hash, kind))) resolved.location
        | None -> resolved.location
      if newHash = hash && newLocation = resolved.location then
        nr
      else
        { nr with
            resolved = Ok { name = transform newHash; location = newLocation } }
    | None ->
      mapping.referenceName
      |> Option.iter (fun visit ->
        visit None resolved.location |> ignore<Option<PT.ItemLocation>>)
      nr
  | Error _ ->
    mapping.referenceName
    |> Option.iter (fun visit -> visit None None |> ignore<Option<PT.ItemLocation>>)
    nr

/// A reference the save wrote, moved through a hash mapping like every other one.
let private movedRef
  (mapping : HashMapping)
  (r : PT.ResolvedName<PT.FQFnName.Package>)
  : PT.ResolvedName<PT.FQFnName.Package> =
  { r with
      name = replaceHash mapping r.location r.name
      location =
        match mapping.referenceName with
        | Some rename -> rename (Some(PT.PackageFn r.name)) r.location
        | None -> r.location }


/// The implementation the save chose for the trait-method call at this node, written onto its
/// name. Only a trait method carries one, and a node the save had no answer for is left alone: a
/// call whose self type is only known at run time stays a run-time lookup.
let private withResolvedImpl
  (mapping : HashMapping)
  (nodeId : id)
  (nr : PT.NameResolution<PT.FQFnName.FQFnName>)
  : PT.NameResolution<PT.FQFnName.FQFnName> =
  match Map.tryFind nodeId mapping.resolvedImpls, nr.resolved with
  | Some choice,
    Ok({ name = PT.FQFnName.TraitMethod { trait_ = traitHash
                                          method_ = methodName
                                          implFn = _ } } as r) ->
    { nr with
        resolved =
          Ok
            { r with
                name =
                  PT.FQFnName.TraitMethod
                    { trait_ = traitHash; method_ = methodName; implFn = choice } } }
  | _ -> nr


/// A recorded implementation moves like any other fn reference: it is usually a fn being saved
/// in the same batch, whose placeholder hash stabilizes here, and it carries a location so a
/// rename reaches it too. The other two states name no fn and pass through.
let private moveChoice
  (mapping : HashMapping)
  (choice : PT.FQFnName.ImplChoice)
  : PT.FQFnName.ImplChoice =
  match choice with
  | PT.FQFnName.Chosen r -> PT.FQFnName.Chosen(movedRef mapping r)
  | PT.FQFnName.FromTypeParam _
  | PT.FQFnName.Unknown -> choice


/// A fn name in an expression. A trait method names the trait, so its hash moves
/// with the trait's; a package fn moves through the fn mapping.
let private transformFnName
  (mapping : HashMapping)
  (nr : PT.NameResolution<PT.FQFnName.FQFnName>)
  : PT.NameResolution<PT.FQFnName.FQFnName> =
  match nr.resolved with
  | Ok { name = PT.FQFnName.TraitMethod { trait_ = traitHash
                                          method_ = methodName
                                          implFn = implFn }
         location = loc } ->
    let implFn = moveChoice mapping implFn
    let asTrait : PT.NameResolution<PT.FQTraitName.FQTraitName> =
      { originalName = nr.originalName
        resolved = Ok { name = PT.FQTraitName.Package traitHash; location = loc } }
    let moved =
      transformNameResolution
        mapping
        asTrait
        PT.FQTraitName.Package
        PackageItem.traitPackageHash
        PT.ItemKind.Trait
    match moved.resolved with
    | Ok { name = PT.FQTraitName.Package newHash; location = newLoc } ->
      { nr with
          resolved =
            Ok
              { name =
                  PT.FQFnName.TraitMethod
                    { trait_ = newHash; method_ = methodName; implFn = implFn }
                location = newLoc } }
    | Error _ -> nr
  | _ ->
    transformNameResolution
      mapping
      nr
      PT.FQFnName.Package
      PackageItem.fnPackageHash
      PT.ItemKind.Fn

let rec private transformTypeRef
  (mapping : HashMapping)
  (typeRef : PT.TypeReference)
  : PT.TypeReference =
  let r = transformTypeRef mapping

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
  | PT.TVariable _ -> typeRef

  | PT.TStream inner -> PT.TStream(r inner)

  | PT.TList inner -> PT.TList(r inner)
  | PT.TDict(key, value) -> PT.TDict(r key, r value)
  | PT.TTuple(first, second, rest) ->
    PT.TTuple(r first, r second, rest |> List.map r)

  | PT.TCustomType(nr, typeArgs) ->
    PT.TCustomType(
      transformNameResolution
        mapping
        nr
        PT.FQTypeName.Package
        PackageItem.typePackageHash
        PT.ItemKind.Type,
      typeArgs |> List.map r
    )

  | PT.TFn(args, ret) -> PT.TFn(args |> NEList.map r, r ret)

let rec private transformStringSegment
  (mapping : HashMapping)
  (segment : PT.StringSegment)
  : PT.StringSegment =
  match segment with
  | PT.StringText _ -> segment
  | PT.StringInterpolation expr -> PT.StringInterpolation(transformExpr mapping expr)

and private transformMatchCase
  (mapping : HashMapping)
  (case : PT.MatchCase)
  : PT.MatchCase =
  { pat = transformPattern mapping case.pat
    whenCondition = case.whenCondition |> Option.map (transformExpr mapping)
    rhs = transformExpr mapping case.rhs }

and private transformPipeExpr
  (mapping : HashMapping)
  (pipeExpr : PT.PipeExpr)
  : PT.PipeExpr =
  match pipeExpr with
  | PT.EPipeLambda(id, pats, body) ->
    PT.EPipeLambda(id, pats, transformExpr mapping body)

  | PT.EPipeInfix(id, infix, rhs, implFn) ->
    PT.EPipeInfix(
      id,
      infix,
      transformExpr mapping rhs,
      // The same as `EInfix`: the save's answer for this node, or the one already there, moved.
      (match Map.tryFind id mapping.resolvedImpls with
       | Some resolved -> resolved
       | None -> moveChoice mapping implFn)
    )

  | PT.EPipeFnCall(id, nr, typeArgs, args, boundImpls) ->
    PT.EPipeFnCall(
      id,
      // `withResolvedImpl` as well as the move: `xs |> Show.show` is a trait method call like
      // any other, and the save picked an implementation for it.
      transformFnName mapping nr |> withResolvedImpl mapping id,
      typeArgs |> List.map (transformTypeRef mapping),
      args |> List.map (transformExpr mapping),
      // And the same as `EFnName`: what this call owes the callee's bounds. Without this a
      // piped call into a bounded generic has nothing recorded and resolves at run time.
      (match Map.tryFind id mapping.boundImpls with
       | Some resolved -> resolved
       | None ->
         boundImpls
         |> List.map (fun (b : PT.FQFnName.BoundImpl) ->
           { b with choice = moveChoice mapping b.choice }))
    )

  | PT.EPipeEnum(id, nr, caseName, fields) ->
    PT.EPipeEnum(
      id,
      transformNameResolution
        mapping
        nr
        PT.FQTypeName.Package
        PackageItem.typePackageHash
        PT.ItemKind.Type,
      caseName,
      fields |> List.map (transformExpr mapping)
    )

  | PT.EPipeVariable(id, varName, args) ->
    PT.EPipeVariable(id, varName, args |> List.map (transformExpr mapping))

and private transformExpr (mapping : HashMapping) (expr : PT.Expr) : PT.Expr =
  match expr with
  | PT.EUnit _
  | PT.EBool _
  | PT.EInt8 _
  | PT.EUInt8 _
  | PT.EInt16 _
  | PT.EUInt16 _
  | PT.EInt32 _
  | PT.EUInt32 _
  | PT.EInt64Suffixed _
  | PT.EUInt64 _
  | PT.EInt128 _
  | PT.EUInt128 _
  | PT.EBigInt _
  | PT.EFloat64Suffixed _
  | PT.EFloat32 _
  | PT.EDecimal _
  | PT.EChar _
  | PT.EVariable _
  | PT.EArg _
  | PT.ESelf _ -> expr

  | PT.EInt64(id, n) ->
    Map.tryFind id mapping.literalTypes
    |> Option.bind (fun t -> sizedInt t id n)
    |> Option.map fst
    |> Option.defaultValue expr
  | PT.EFloat64(id, sign, whole, fraction) ->
    if Map.tryFind id mapping.literalTypes = Some PT.TFloat32 then
      PT.EFloat32(id, sign, whole, fraction)
    else
      expr

  | PT.EString(id, segments) ->
    PT.EString(id, segments |> List.map (transformStringSegment mapping))

  | PT.EIf(id, cond, thenExpr, elseExpr) ->
    PT.EIf(
      id,
      transformExpr mapping cond,
      transformExpr mapping thenExpr,
      elseExpr |> Option.map (transformExpr mapping)
    )

  | PT.EPipe(id, lhs, parts) ->
    PT.EPipe(
      id,
      transformExpr mapping lhs,
      parts |> List.map (transformPipeExpr mapping)
    )

  | PT.EMatch(id, arg, cases) ->
    PT.EMatch(
      id,
      transformExpr mapping arg,
      cases |> List.map (transformMatchCase mapping)
    )

  | PT.ELet(id, pat, typ, value, body) ->
    PT.ELet(
      id,
      pat,
      typ |> Option.map (transformTypeRef mapping),
      transformExpr mapping value,
      transformExpr mapping body
    )

  | PT.EList(id, items) -> PT.EList(id, items |> List.map (transformExpr mapping))

  | PT.EDict(id, pairs) ->
    PT.EDict(
      id,
      pairs
      |> List.map (fun (k, v) -> (transformExpr mapping k, transformExpr mapping v))
    )

  | PT.ETuple(id, first, second, rest) ->
    PT.ETuple(
      id,
      transformExpr mapping first,
      transformExpr mapping second,
      rest |> List.map (transformExpr mapping)
    )

  | PT.EApply(id, fnExpr, typeArgs, args) ->
    PT.EApply(
      id,
      transformExpr mapping fnExpr,
      typeArgs |> List.map (transformTypeRef mapping),
      args |> NEList.map (transformExpr mapping)
    )

  | PT.EFnName(id, nr, boundImpls, typeArgs) ->
    PT.EFnName(
      id,
      transformFnName mapping nr |> withResolvedImpl mapping id,
      (match Map.tryFind id mapping.boundImpls with
       | Some resolved -> resolved
       | None ->
         boundImpls
         |> List.map (fun (b : PT.FQFnName.BoundImpl) ->
           { b with choice = moveChoice mapping b.choice })),
      typeArgs |> List.map (transformTypeRef mapping)
    )

  | PT.ELambda(id, pats, body) -> PT.ELambda(id, pats, transformExpr mapping body)

  | PT.EInfix(id, infix, lhs, rhs, implFn) ->
    PT.EInfix(
      id,
      infix,
      transformExpr mapping lhs,
      transformExpr mapping rhs,
      // Either the save's answer for this node, or the one already there, moved like any
      // other reference.
      (match Map.tryFind id mapping.resolvedImpls with
       | Some resolved -> resolved
       | None -> moveChoice mapping implFn)
    )

  | PT.ERecord(id, nr, typeArgs, fields) ->
    PT.ERecord(
      id,
      transformNameResolution
        mapping
        nr
        PT.FQTypeName.Package
        PackageItem.typePackageHash
        PT.ItemKind.Type,
      typeArgs |> List.map (transformTypeRef mapping),
      fields |> List.map (fun (name, expr) -> (name, transformExpr mapping expr))
    )

  | PT.ERecordFieldAccess(id, record, fieldName) ->
    PT.ERecordFieldAccess(id, transformExpr mapping record, fieldName)

  | PT.ERecordUpdate(id, record, updates) ->
    PT.ERecordUpdate(
      id,
      transformExpr mapping record,
      updates |> NEList.map (fun (name, expr) -> (name, transformExpr mapping expr))
    )

  | PT.EEnum(id, nr, typeArgs, caseName, fields) ->
    PT.EEnum(
      id,
      transformNameResolution
        mapping
        nr
        PT.FQTypeName.Package
        PackageItem.typePackageHash
        PT.ItemKind.Type,
      typeArgs |> List.map (transformTypeRef mapping),
      caseName,
      fields |> List.map (transformExpr mapping)
    )

  | PT.EValue(id, nr) ->
    match nr.resolved with
    | Ok { name = PT.FQValueName.Secret _ } ->
      PT.EValue(
        id,
        transformNameResolution
          mapping
          nr
          PT.FQValueName.Secret
          PackageItem.secretPackageHash
          PT.ItemKind.Secret
      )
    | _ ->
      PT.EValue(
        id,
        transformNameResolution
          mapping
          nr
          PT.FQValueName.Package
          PackageItem.valuePackageHash
          PT.ItemKind.Value
      )

  | PT.EUnwrap(id, operand) -> PT.EUnwrap(id, transformExpr mapping operand)
  | PT.EStatement(id, first, next) ->
    PT.EStatement(id, transformExpr mapping first, transformExpr mapping next)

let private transformTraitRef
  (mapping : HashMapping)
  (t : PT.TraitRef)
  : PT.TraitRef =
  { trait_ =
      transformNameResolution
        mapping
        t.trait_
        PT.FQTraitName.Package
        PackageItem.traitPackageHash
        PT.ItemKind.Trait
    typeArgs = t.typeArgs |> List.map (transformTypeRef mapping) }

let private transformBound (mapping : HashMapping) (b : PT.Bound) : PT.Bound =
  { b with trait_ = transformTraitRef mapping b.trait_ }

let transformFn
  (mapping : HashMapping)
  (fn : PT.PackageFn.PackageFn)
  : PT.PackageFn.PackageFn =
  { fn with
      body = transformExpr mapping fn.body
      parameters =
        fn.parameters
        |> NEList.map (fun p -> { p with typ = transformTypeRef mapping p.typ })
      returnType = transformTypeRef mapping fn.returnType
      bounds = fn.bounds |> List.map (transformBound mapping) }

let transformValue
  (mapping : HashMapping)
  (value : PT.PackageValue.PackageValue)
  : PT.PackageValue.PackageValue =
  { value with
      body = transformExpr mapping value.body
      typ = value.typ |> Option.map (transformTypeRef mapping) }

let transformTest
  (mapping : HashMapping)
  (test : PT.PackageTest.PackageTest)
  : PT.PackageTest.PackageTest =
  { test with body = transformExpr mapping test.body }

/// An expression that is no package item's body, such as `dark eval`'s.
let transformBareExpr (mapping : HashMapping) (expr : PT.Expr) : PT.Expr =
  transformExpr mapping expr

/// Whether <param expr> holds a number written without a suffix, in an expression or a pattern:
/// one whose type only the at-rest checker can work out.
let rec hasBareNumber (expr : PT.Expr) : bool =
  let rec inPattern (pat : PT.MatchPattern) =
    match pat with
    | PT.MPInt64 _
    | PT.MPFloat64 _ -> true
    | PT.MPList(_, pats)
    | PT.MPEnum(_, _, pats) -> List.exists inPattern pats
    | PT.MPListCons(_, head, tail) -> inPattern head || inPattern tail
    | PT.MPTuple(_, first, second, rest) ->
      inPattern first || inPattern second || List.exists inPattern rest
    | PT.MPOr(_, pats) -> pats |> NEList.toList |> List.exists inPattern
    | PT.MPAs(_, inner, _) -> inPattern inner
    | PT.MPRecord(_, fields) -> fields |> List.exists (snd >> inPattern)
    | _ -> false
  match expr with
  | PT.EInt64 _
  | PT.EFloat64 _ -> true
  | PT.EMatch(_, _, cases) when cases |> List.exists (fun c -> inPattern c.pat) ->
    true
  | _ -> LibExecution.ProgramTypesAst.subExprs expr |> List.exists hasBareNumber

let private transformTypeDefinition
  (mapping : HashMapping)
  (def : PT.TypeDeclaration.Definition)
  : PT.TypeDeclaration.Definition =
  match def with
  | PT.TypeDeclaration.Alias typeRef ->
    PT.TypeDeclaration.Alias(transformTypeRef mapping typeRef)

  | PT.TypeDeclaration.Record fields ->
    PT.TypeDeclaration.Record(
      fields |> NEList.map (fun f -> { f with typ = transformTypeRef mapping f.typ })
    )

  | PT.TypeDeclaration.Enum cases ->
    PT.TypeDeclaration.Enum(
      cases
      |> NEList.map (fun c ->
        { c with
            fields =
              c.fields
              |> List.map (fun f -> { f with typ = transformTypeRef mapping f.typ }) })
    )

let transformType
  (mapping : HashMapping)
  (typ : PT.PackageType.PackageType)
  : PT.PackageType.PackageType =
  { typ with
      declaration =
        { typ.declaration with
            definition = transformTypeDefinition mapping typ.declaration.definition
            bounds = typ.declaration.bounds |> List.map (transformBound mapping) } }

let transformTrait (mapping : HashMapping) (t : PT.Trait.Trait) : PT.Trait.Trait =
  { t with
      bounds = t.bounds |> List.map (transformBound mapping)
      methods =
        t.methods
        |> NEList.map (fun m ->
          { m with
              parameters =
                m.parameters
                |> NEList.map (fun p ->
                  { p with typ = transformTypeRef mapping p.typ })
              returnType = transformTypeRef mapping m.returnType
              bounds = m.bounds |> List.map (transformBound mapping) }) }

let transformImpl
  (mapping : HashMapping)
  (i : PT.TraitImpl.TraitImpl)
  : PT.TraitImpl.TraitImpl =
  let traitRef =
    transformTraitRef mapping { trait_ = i.trait_; typeArgs = i.traitTypeArgs }
  { i with
      trait_ = traitRef.trait_
      traitTypeArgs = traitRef.typeArgs
      self = transformTypeRef mapping i.self
      bounds = i.bounds |> List.map (transformBound mapping)
      methods =
        i.methods |> List.map (fun (m, nr) -> (m, transformFnName mapping nr)) }
