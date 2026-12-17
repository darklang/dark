/// Conversion functions from WrittenTypes to ProgramTypes.
module LibParser.WrittenTypesToProgramTypes

open Prelude
open LibExecution.ProgramTypes

module WT = WrittenTypes
module PT = LibExecution.ProgramTypes
module RT = LibExecution.RuntimeTypes
type NRE = PT.NameResolutionError
module NR = NameResolver

type Context =
  { // Fully qualified path of the function currently being lowered, used to
    // recognize self-recursive calls.
    currentFnName : List<string> option
    // Function parameters by name, used to lower references to `EArg`.
    argMap : Map<string, int>
    // Local bindings from lets and patterns, used before global name resolution.
    localBindings : Set<string>
    // When set, where each lowered expression came from, by its new node id. Node ids are
    // minted here and carry no position, so this is the only way back to the source for a
    // finding about a node (the CLI uses it to give a type error before a run a line).
    // A mutable table on purpose: returning ranges from every lowering call would cost
    // every lowering, and almost none asks for them.
    sourceRanges : Option<System.Collections.Generic.Dictionary<id, WT.Range>> }

/// The builtin name sets that name resolution checks against.
///
/// It is the same set every time, and building `builtins.fns |> Map.keys |> Set` inline at each
/// resolution site rebuilds the whole builtin name set for every name in every expression of every
/// package fn loaded.
///
/// Keyed on the `Builtins` instance rather than held in a mutable, so tests building their own
/// builtin sets in parallel don't see each other's.
module private BuiltinNames =
  let private fnCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<RT.Builtins, Set<RT.FQFnName.Builtin>>()

  let private valueCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<RT.Builtins, Set<RT.FQValueName.Builtin>>()

  let fns (builtins : RT.Builtins) : Set<RT.FQFnName.Builtin> =
    fnCache.GetValue(builtins, (fun b -> b.fns.Keys |> Set.ofSeq))

  let values (builtins : RT.Builtins) : Set<RT.FQValueName.Builtin> =
    valueCache.GetValue(builtins, (fun b -> b.values.Keys |> Set.ofSeq))


let private bindLocalName (context : Context) (name : string) : Context =
  let currentFnName =
    match context.currentFnName with
    | Some qualifiedName ->
      match List.tryLast qualifiedName with
      | Some lastName when lastName = name -> None
      | _ -> context.currentFnName
    | None -> None
  { context with
      currentFnName = currentFnName
      argMap = Map.remove name context.argMap
      localBindings = Set.add name context.localBindings }

let private foldMapContext
  (f : 'ctx -> 'a -> 'ctx * 'b)
  (context : 'ctx)
  (items : List<'a>)
  : 'ctx * List<'b> =
  items
  |> List.fold
    (fun (ctx, acc) item ->
      let (newCtx, converted) = f ctx item
      (newCtx, converted :: acc))
    (context, [])
  |> fun (ctx, acc) -> (ctx, List.rev acc)

let private neListOrSingleton (fallback : 'a) (items : List<'a>) : NEList<'a> =
  match items with
  | h :: t -> NEList.ofList h t
  | [] -> NEList.singleton fallback

// `Module.Path.fn` becomes an unresolved name; name resolution runs later.
let private qualifiedFnName (q : WT.QualifiedFnIdentifier) : WT.Name =
  let parts = (q.modules |> List.map (fun (m, _) -> m.name)) @ [ q.fn.name ]
  match parts with
  | h :: t -> WT.Unresolved(NEList.ofList h t)
  | [] -> WT.Unresolved(NEList.singleton "_")

// `Module.Path.TypeName` becomes an unresolved name for record literals and type
// refs.
let private qualifiedTypeName (q : WT.QualifiedTypeIdentifier) : WT.Name =
  let parts = (q.modules |> List.map (fun (m, _) -> m.name)) @ [ q.typ.name ]
  match parts with
  | h :: t -> WT.Unresolved(NEList.ofList h t)
  | [] -> WT.Unresolved(NEList.singleton "_")

// Enum type names are a plain list. Empty means an unqualified case like `Ok`.
let private enumTypeName
  (q : WT.QualifiedTypeIdentifier)
  : WT.UnresolvedEnumTypeName =
  (q.modules |> List.map (fun (m, _) -> m.name)) @ [ q.typ.name ]
  |> List.filter (fun s -> s <> "")

// Option and Result constructors can be bare. Other enum constructors require
// `Type.Case` until expected-type inference is supported.
let private enumTypeNameForCase
  (q : WT.QualifiedTypeIdentifier)
  (caseName : string)
  : WT.UnresolvedEnumTypeName =
  match enumTypeName q, caseName with
  | [], ("Some" | "None") -> [ "Stdlib"; "Option"; "Option" ]
  | [], ("Ok" | "Error") -> [ "Stdlib"; "Result"; "Result" ]
  | names, _ -> names

module InfixFnName =
  let toPT (name : WT.InfixFnName) : PT.InfixFnName =
    match name with
    | WT.ArithmeticPlus -> PT.ArithmeticPlus
    | WT.ArithmeticMinus -> PT.ArithmeticMinus
    | WT.ArithmeticMultiply -> PT.ArithmeticMultiply
    | WT.ArithmeticDivide -> PT.ArithmeticDivide
    | WT.ArithmeticModulo -> PT.ArithmeticModulo
    | WT.ArithmeticPower -> PT.ArithmeticPower
    | WT.BitwiseAnd -> PT.BitwiseAnd
    | WT.BitwiseOr -> PT.BitwiseOr
    | WT.BitwiseXor -> PT.BitwiseXor
    | WT.ShiftLeft -> PT.ShiftLeft
    | WT.ShiftRight -> PT.ShiftRight
    | WT.ComparisonGreaterThan -> PT.ComparisonGreaterThan
    | WT.ComparisonGreaterThanOrEqual -> PT.ComparisonGreaterThanOrEqual
    | WT.ComparisonLessThan -> PT.ComparisonLessThan
    | WT.ComparisonLessThanOrEqual -> PT.ComparisonLessThanOrEqual
    | WT.ComparisonEquals -> PT.ComparisonEquals
    | WT.ComparisonNotEquals -> PT.ComparisonNotEquals

module TypeReference =
  let rec toPT
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (t : WT.TypeReference)
    : PT.TypeReference =
    let toPT = toPT pm onMissing currentModule
    match t with
    | WT.TUnit _ -> PT.TUnit
    | WT.TBool _ -> PT.TBool
    | WT.TInt8 _ -> PT.TInt8
    | WT.TUInt8 _ -> PT.TUInt8
    | WT.TInt16 _ -> PT.TInt16
    | WT.TUInt16 _ -> PT.TUInt16
    | WT.TInt32 _ -> PT.TInt32
    | WT.TUInt32 _ -> PT.TUInt32
    | WT.TInt64 _ -> PT.TInt64
    | WT.TUInt64 _ -> PT.TUInt64
    | WT.TInt128 _ -> PT.TInt128
    | WT.TUInt128 _ -> PT.TUInt128
    | WT.TBigInt _ -> PT.TBigInt
    | WT.TFloat64 _ -> PT.TFloat64
    | WT.TFloat32 _ -> PT.TFloat32
    | WT.TDecimal _ -> PT.TDecimal
    | WT.TChar _ -> PT.TChar
    | WT.TString _ -> PT.TString
    | WT.TDateTime _ -> PT.TDateTime
    | WT.TUuid _ -> PT.TUuid
    | WT.TBytes _ -> PT.TBytes
    | WT.TSecret _ -> PT.TSecret

    | WT.TList(_, _, _, inner, _) -> toPT inner |> PT.TList

    | WT.TDict(_, _, _, key, _, value, _) ->
      let key = toPT key
      let value = toPT value
      PT.TDict(key, value)

    | WT.TVariable(_, _, (_, name)) -> PT.TVariable name

    | WT.TTuple(_, first, _, second, rest, _, _) ->
      let firstType = toPT first
      let secondType = toPT second
      let otherTypes = List.map (fun (_, t) -> toPT t) rest
      PT.TTuple(firstType, secondType, otherTypes)

    | WT.TFn(_, args, ret) ->
      let argTypes = List.map (fun (t, _) -> toPT t) args
      let returnType = toPT ret
      let paramTypes = neListOrSingleton PT.TUnit argTypes
      PT.TFn(paramTypes, returnType)

    | WT.TCustom q ->
      // A few builtin types take a type arg and parse as a custom `Name<T>`,
      // but lower to a dedicated PT case (not a package type reference).
      match q.modules, q.typ.name, q.typeArgs with
      | [], "Stream", [ inner ] -> toPT inner |> PT.TStream
      | _ ->
        let resolved =
          NR.resolveTypeName pm onMissing currentModule (qualifiedTypeName q)
        let typeArgs = List.map toPT q.typeArgs
        PT.TCustomType(resolved, typeArgs)

module Bound =
  let toPT
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (b : WT.Bound)
    : PT.Bound =
    let resolved =
      NR.resolveTraitName pm onMissing currentModule (qualifiedTypeName b.trait_)
    let typeArgs =
      List.map (TypeReference.toPT pm onMissing currentModule) b.trait_.typeArgs
    { param = b.param; trait_ = { trait_ = resolved; typeArgs = typeArgs } }

  let listToPT pm onMissing currentModule (bs : List<WT.Bound>) : List<PT.Bound> =
    List.map (toPT pm onMissing currentModule) bs

module BinaryOperation =
  let toPT (binop : WT.BinaryOperation) : PT.BinaryOperation =
    match binop with
    | WT.BinOpAnd -> PT.BinOpAnd
    | WT.BinOpOr -> PT.BinOpOr

module Infix =
  let toPT (infix : WT.Infix) : PT.Infix =
    match infix with
    | WT.InfixFnCall(fn) -> PT.InfixFnCall(InfixFnName.toPT fn)
    | WT.BinOp binop -> PT.BinOp(BinaryOperation.toPT binop)

module LetPattern =
  let rec toPT (context : Context) (p : WT.LetPattern) : (Context * PT.LetPattern) =
    match p with
    | WT.LPVariable(_, varName) ->
      let newContext = bindLocalName context varName
      (newContext, PT.LPVariable(gid (), varName))
    | WT.LPWildcard _ -> (context, PT.LPWildcard(gid ()))
    | WT.LPTuple(_, first, _, second, rest, _, _) ->
      let (context1, first') = toPT context first
      let (context2, second') = toPT context1 second
      let (finalContext, theRest') =
        rest |> foldMapContext (fun ctx (_, pat) -> toPT ctx pat) context2
      (finalContext, PT.LPTuple(gid (), first', second', theRest'))
    | WT.LPUnit _ -> (context, PT.LPUnit(gid ()))

/// A pattern's own node id.
let matchPatternID (p : PT.MatchPattern) : id =
  match p with
  | PT.MPUnit id
  | PT.MPBool(id, _)
  | PT.MPInt8(id, _)
  | PT.MPUInt8(id, _)
  | PT.MPInt16(id, _)
  | PT.MPUInt16(id, _)
  | PT.MPInt32(id, _)
  | PT.MPUInt32(id, _)
  | PT.MPInt64(id, _)
  | PT.MPInt64Suffixed(id, _)
  | PT.MPUInt64(id, _)
  | PT.MPInt128(id, _)
  | PT.MPUInt128(id, _)
  | PT.MPBigInt(id, _)
  | PT.MPFloat64(id, _, _, _)
  | PT.MPFloat64Suffixed(id, _, _, _)
  | PT.MPFloat32(id, _, _, _)
  | PT.MPDecimal(id, _)
  | PT.MPChar(id, _)
  | PT.MPString(id, _)
  | PT.MPList(id, _)
  | PT.MPListCons(id, _, _)
  | PT.MPTuple(id, _, _, _)
  | PT.MPEnum(id, _, _)
  | PT.MPVariable(id, _)
  | PT.MPOr(id, _)
  | PT.MPAs(id, _, _)
  | PT.MPRecord(id, _) -> id

/// A pipe stage's own node id.
let pipeExprID (p : PT.PipeExpr) : id =
  match p with
  | PT.EPipeLambda(id, _, _)
  | PT.EPipeInfix(id, _, _, _)
  | PT.EPipeFnCall(id, _, _, _, _)
  | PT.EPipeEnum(id, _, _, _)
  | PT.EPipeVariable(id, _, _) -> id

/// Note where <param id> came from, when the caller is collecting that.
let private noteRange (context : Context) (id : id) (range : WT.Range) : unit =
  match context.sourceRanges with
  | Some ranges -> ranges[id] <- range
  | None -> ()

module MatchPattern =
  let rec toPT
    (context : Context)
    (p : WT.MatchPattern)
    : (Context * PT.MatchPattern) =
    match p with
    | WT.MPVariable(_, varName) ->
      let newContext = bindLocalName context varName
      (newContext, PT.MPVariable(gid (), varName))
    | WT.MPEnum(_, _, (_, caseName), fieldPats) ->
      let (finalContext, convertedPats) = fieldPats |> foldMapContext toPT context
      (finalContext, PT.MPEnum(gid (), caseName, convertedPats))
    | WT.MPInt64(_, (_, i), suffix) when suffix.start <> suffix.end_ ->
      (context, PT.MPInt64Suffixed(gid (), i))
    | WT.MPInt64(_, (_, i), _) -> (context, PT.MPInt64(gid (), i))
    | WT.MPUInt64(_, (_, i), _) -> (context, PT.MPUInt64(gid (), i))
    | WT.MPInt8(_, (_, i), _) -> (context, PT.MPInt8(gid (), i))
    | WT.MPUInt8(_, (_, i), _) -> (context, PT.MPUInt8(gid (), i))
    | WT.MPInt16(_, (_, i), _) -> (context, PT.MPInt16(gid (), i))
    | WT.MPUInt16(_, (_, i), _) -> (context, PT.MPUInt16(gid (), i))
    | WT.MPInt32(_, (_, i), _) -> (context, PT.MPInt32(gid (), i))
    | WT.MPUInt32(_, (_, i), _) -> (context, PT.MPUInt32(gid (), i))
    | WT.MPInt128(_, (_, i), _) -> (context, PT.MPInt128(gid (), i))
    | WT.MPUInt128(_, (_, i), _) -> (context, PT.MPUInt128(gid (), i))
    | WT.MPBigInt(_, (_, i)) -> (context, PT.MPBigInt(gid (), i))
    | WT.MPBool(_, b) -> (context, PT.MPBool(gid (), b))
    | WT.MPChar(_, contents, _, _) ->
      (context,
       PT.MPChar(
         gid (),
         // Normalize like strings so canonically equal chars match.
         (match contents with
          | Some(_, s) -> String.normalize s
          | None -> "")
       ))
    | WT.MPString(_, contents, _, _) ->
      (context,
       PT.MPString(
         gid (),
         (match contents with
          | Some(_, s) -> String.normalize s
          | None -> "")
       ))
    | WT.MPFloat64(_, neg, w, f) ->
      (context, PT.MPFloat64(gid (), (if neg then Negative else Positive), w, f))
    | WT.MPFloat64Suffixed(_, neg, w, f) ->
      (context,
       PT.MPFloat64Suffixed(gid (), (if neg then Negative else Positive), w, f))
    | WT.MPFloat32(_, neg, w, f) ->
      (context, PT.MPFloat32(gid (), (if neg then Negative else Positive), w, f))
    | WT.MPDecimal(_, d) -> (context, PT.MPDecimal(gid (), d))
    | WT.MPUnit _ -> (context, PT.MPUnit(gid ()))
    | WT.MPTuple(_, first, _, second, rest, _, _) ->
      let (context1, first') = toPT context first
      let (context2, second') = toPT context1 second
      let (finalContext, theRest') =
        rest |> foldMapContext (fun ctx (_, pat) -> toPT ctx pat) context2
      (finalContext, PT.MPTuple(gid (), first', second', theRest'))
    | WT.MPList(_, contents, _, _) ->
      let (finalContext, convertedPats) =
        contents |> foldMapContext (fun ctx (pat, _) -> toPT ctx pat) context
      (finalContext, PT.MPList(gid (), convertedPats))
    | WT.MPListCons(_, head, tail, _) ->
      let (context1, head') = toPT context head
      let (finalContext, tail') = toPT context1 tail
      (finalContext, PT.MPListCons(gid (), head', tail'))
    | WT.MPOr(_, pats) ->
      let (finalContext, convertedPats) = pats |> foldMapContext toPT context
      // Each alternative's own, for a comment above its `|`.
      List.iter2
        (fun p mp -> noteRange context (matchPatternID mp) (WT.mpRange p))
        pats
        convertedPats
      (finalContext,
       PT.MPOr(gid (), NEList.ofListUnsafe "MatchPattern.toPT" [] convertedPats))
    | WT.MPAs(_, inner, _, (_, name)) ->
      let (context1, inner') = toPT context inner
      (bindLocalName context1 name, PT.MPAs(gid (), inner', name))
    | WT.MPRecord(_, fields, _, _) ->
      let (finalContext, convertedFields) =
        fields
        |> foldMapContext
          (fun ctx (((_, name), _) as field) ->
            let (ctx, pat) = toPT ctx (WT.recordFieldPattern field)
            (ctx, (name, pat)))
          context
      (finalContext, PT.MPRecord(gid (), convertedFields))
    | WT.MPError _ ->
      // Parse-error holes cannot reach execution lowering. Callers reject
      // parses with diagnostics before this point.
      Exception.raiseInternal "parse-error hole (MPError) reached lowering" []

  /// The `Type.Case(…)` patterns in `p`, as (type path, case name). A pattern does
  /// not record its type, so the qualifier is only checked to name a type.
  let rec qualifiedCases (p : WT.MatchPattern) : List<List<string> * string> =
    match p with
    | WT.MPEnum(_, path, (_, caseName), fields) ->
      let here = if List.isEmpty path then [] else [ (path, caseName) ]
      here @ List.collect qualifiedCases fields
    | WT.MPTuple(_, first, _, second, rest, _, _) ->
      qualifiedCases first
      @ qualifiedCases second
      @ List.collect (snd >> qualifiedCases) rest
    | WT.MPList(_, contents, _, _) -> List.collect (fst >> qualifiedCases) contents
    | WT.MPListCons(_, head, tail, _) -> qualifiedCases head @ qualifiedCases tail
    | WT.MPOr(_, pats) -> List.collect qualifiedCases pats
    | WT.MPAs(_, inner, _, _) -> qualifiedCases inner
    | WT.MPRecord(_, fields, _, _) ->
      List.collect (WT.recordFieldPattern >> qualifiedCases) fields
    | _ -> []


module Expr =
  let resolveTypeName
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (names : List<string>)
    (caseName : string) // used for errors
    : PT.NameResolution<PT.FQTypeName.FQTypeName> =
    match names with
    | [] -> ({ originalName = [ caseName ]; resolved = Error NRE.InvalidName })
    | head :: tail ->
      let name = NEList.ofList head tail |> WT.Unresolved
      NR.resolveTypeName pm onMissing currentModule name

  /// `NR.resolveValueName` over the builtin values with `OnMissing.Allow` -- the
  /// policy at every expression lowering site, where a failed lookup falls back
  /// to another interpretation of the name rather than erroring.
  let private resolveValueAllow builtins pm currentModule name =
    NR.resolveValueName
      (BuiltinNames.values builtins)
      pm
      NR.OnMissing.Allow
      currentModule
      name

  /// `NR.resolveFnName` over the builtin fns with `OnMissing.Allow`; same
  /// fall-back policy as `resolveValueAllow`.
  let private resolveFnAllow builtins pm currentModule name =
    NR.resolveFnName
      (BuiltinNames.fns builtins)
      pm
      NR.OnMissing.Allow
      currentModule
      name

  let rec toPT
    (builtins : RT.Builtins)
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (context : Context)
    (e : WT.Expr)
    : PT.Expr =
    match context.sourceRanges with
    | None -> lowerExpr builtins pm onMissing currentModule context e
    | Some ranges ->
      let expr = lowerExpr builtins pm onMissing currentModule context e
      ranges[PT.Expr.toID expr] <- WT.exprRange e
      expr

  and private lowerExpr
    (builtins : RT.Builtins)
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (context : Context)
    (e : WT.Expr)
    : PT.Expr =
    let toPT ctx = toPT builtins pm onMissing currentModule ctx
    // TypeReference lowering under this call's pm/onMissing/currentModule.
    let typeRefToPT = TypeReference.toPT pm onMissing currentModule
    match e with
    | WT.EChar(_, contents, _, _) ->
      PT.EChar(
        gid (),
        // Normalize like strings so canonically equal chars compare equal.
        (match contents with
         | Some(_, s) -> String.normalize s
         | None -> "")
      )
    | WT.EInt64(_, (_, num), suffix) when suffix.start <> suffix.end_ ->
      PT.EInt64Suffixed(gid (), num)
    | WT.EInt64(_, (_, num), _) -> PT.EInt64(gid (), num)
    | WT.EUInt64(_, (_, num), _) -> PT.EUInt64(gid (), num)
    | WT.EInt8(_, (_, num), _) -> PT.EInt8(gid (), num)
    | WT.EUInt8(_, (_, num), _) -> PT.EUInt8(gid (), num)
    | WT.EInt16(_, (_, num), _) -> PT.EInt16(gid (), num)
    | WT.EUInt16(_, (_, num), _) -> PT.EUInt16(gid (), num)
    | WT.EInt32(_, (_, num), _) -> PT.EInt32(gid (), num)
    | WT.EUInt32(_, (_, num), _) -> PT.EUInt32(gid (), num)
    | WT.EInt128(_, (_, num), _) -> PT.EInt128(gid (), num)
    | WT.EUInt128(_, (_, num), _) -> PT.EUInt128(gid (), num)
    | WT.EBigInt(_, (_, num)) -> PT.EBigInt(gid (), num)
    | WT.EString(_, _, segments, _, _) ->
      let segments =
        List.map
          (stringSegmentToPT builtins pm onMissing currentModule context)
          segments
      PT.EString(gid (), segments)
    | WT.EFloat64(_, neg, whole, fraction) ->
      PT.EFloat64(gid (), (if neg then Negative else Positive), whole, fraction)
    | WT.EFloat64Suffixed(_, neg, whole, fraction) ->
      PT.EFloat64Suffixed(
        gid (),
        (if neg then Negative else Positive),
        whole,
        fraction
      )
    | WT.EFloat32(_, neg, whole, fraction) ->
      PT.EFloat32(gid (), (if neg then Negative else Positive), whole, fraction)
    | WT.EDecimal(_, d) -> PT.EDecimal(gid (), d)
    | WT.EBool(_, b) -> PT.EBool(gid (), b)
    | WT.EUnit _ -> PT.EUnit(gid ())
    | WT.EVariable(_, var) ->
      let id = gid ()
      // Function args and local bindings take precedence over package names.
      match Map.tryFind var context.argMap with
      | Some index -> PT.EArg(id, index)
      | None when Set.contains var context.localBindings -> PT.EVariable(id, var)
      | None ->
        // Bare names resolve value-first, then function, then local variable.
        let value =
          resolveValueAllow
            builtins
            pm
            currentModule
            (WT.Unresolved(NEList.singleton var))
        match value.resolved with
        | Ok _ -> PT.EValue(id, value)
        | Error _ ->
          let fnResult =
            resolveFnAllow
              builtins
              pm
              currentModule
              (WT.Unresolved(NEList.singleton var))
          match fnResult.resolved with
          | Ok _ -> PT.EFnName(id, fnResult, [], [])
          | Error _ -> PT.EVariable(id, var)
    | WT.ERecordFieldAccess(_, obj, (_, fieldname), _) ->
      let id = gid ()
      // When we have field access like `Module.fn`, try to resolve as qualified
      // function or value name first, since the parser treats dotted identifiers
      // as field access rather than qualified names.
      let rec extractPath (expr : WT.Expr) : Option<NEList<string>> =
        match expr with
        | WT.EVariable(_, name) -> Some(NEList.singleton name)
        | WT.ERecordFieldAccess(_, inner, (_, field), _) ->
          extractPath inner |> Option.map (fun path -> NEList.pushBack field path)
        | _ -> None

      match extractPath obj with
      | Some basePath ->
        // If the first path segment is local, this is field access, not a
        // package lookup.
        let firstPart = basePath.head
        if
          Set.contains firstPart context.localBindings
          || Map.containsKey firstPart context.argMap
        then
          let obj = toPT context obj
          PT.ERecordFieldAccess(id, obj, fieldname)
        else
          let fullPath = NEList.pushBack fieldname basePath
          // Qualified bare names resolve value-first, then function.
          let valueResult =
            resolveValueAllow builtins pm currentModule (WT.Unresolved fullPath)
          match valueResult.resolved with
          | Ok _ -> PT.EValue(id, valueResult)
          | Error _ ->
            let fnResult =
              resolveFnAllow builtins pm currentModule (WT.Unresolved fullPath)
            match fnResult.resolved with
            | Ok _ -> PT.EFnName(id, fnResult, [], [])
            | Error _ ->
              let obj = toPT context obj
              PT.ERecordFieldAccess(id, obj, fieldname)
      | None ->
        let obj = toPT context obj
        PT.ERecordFieldAccess(id, obj, fieldname)
    | WT.EApply(_, (WT.EFnName(_, q) as callee), typeArgs, args) ->
      let id = gid ()
      let name = qualifiedFnName q
      let processedTypeArgs = List.map typeRefToPT typeArgs
      // Every Darklang fn has at least one parameter, so a call always has at
      // least one arg. A type-args-only `f<T>` with no args is not a call: when
      // it names a fn it is that fn as a value, specialised to the type args
      // (below). Anything else gets the implicit unit arg.
      let processedArgs =
        match args with
        | [] -> (NEList.singleton (PT.EUnit(gid ())))
        | h :: t -> NEList.map (toPT context) (NEList.ofList h t)

      // Arguments and local bindings shadow package functions in calls, just
      // as they do for bare references. Only an unshadowed callee resolves as
      // self/package function first. The callee gets its own id, distinct from
      // the wrapping EApply's.
      match name with
      | WT.Unresolved { head = varName; tail = [] } ->
        match Map.tryFind varName context.argMap with
        | Some index ->
          PT.EApply(id, PT.EArg(gid (), index), processedTypeArgs, processedArgs)
        | None when Set.contains varName context.localBindings ->
          PT.EApply(
            id,
            PT.EVariable(gid (), varName),
            processedTypeArgs,
            processedArgs
          )
        | None ->
          let isSelfCall =
            match context.currentFnName with
            | Some currentFnName -> currentModule @ [ varName ] = currentFnName
            | None -> false
          if isSelfCall then
            PT.EApply(id, PT.ESelf(gid ()), processedTypeArgs, processedArgs)
          else
            // Applied names resolve function-first, then value, after lexical
            // bindings and self-recursion have had a chance to shadow them.
            let fnName = resolveFnAllow builtins pm currentModule name
            match fnName.resolved with
            | Ok _ when List.isEmpty args && not (List.isEmpty typeArgs) ->
              PT.EFnName(id, fnName, [], processedTypeArgs)
            | Ok _ ->
              PT.EApply(
                id,
                PT.EFnName(gid (), fnName, [], []),
                processedTypeArgs,
                processedArgs
              )
            | Error _ ->
              let valueName = resolveValueAllow builtins pm currentModule name
              let callee =
                match valueName.resolved with
                | Ok _ -> PT.EValue(gid (), valueName)
                | Error _ -> PT.EVariable(gid (), varName)
              PT.EApply(id, callee, processedTypeArgs, processedArgs)
      | _ ->
        // Qualified callees also resolve function-first. Fall back to the
        // value-first path when no function matches, preserving bare-reference
        // behavior while allowing `Mod.f x` to call the function even when a
        // same-named value exists.
        let fnNameResolved = resolveFnAllow builtins pm currentModule name
        match fnNameResolved.resolved with
        | Ok _ when List.isEmpty args && not (List.isEmpty typeArgs) ->
          PT.EFnName(id, fnNameResolved, [], processedTypeArgs)
        | Ok _ ->
          PT.EApply(
            id,
            PT.EFnName(gid (), fnNameResolved, [], []),
            processedTypeArgs,
            processedArgs
          )
        | Error _ ->
          // a fn calling itself by its full name, saved for the first time, is not in the
          // store yet: that is recursion, not a missing name
          let callsItselfByFullName =
            match name, context.currentFnName with
            | WT.Unresolved { head = head; tail = tail }, Some currentFnName ->
              head :: tail = currentFnName
            | _ -> false
          if callsItselfByFullName then
            PT.EApply(id, PT.ESelf(gid ()), processedTypeArgs, processedArgs)
          else
            let expr = toPT context callee
            PT.EApply(id, expr, processedTypeArgs, processedArgs)
    | WT.EApply(_, lhs, typeArgs, args) ->
      let id = gid ()
      let name = toPT context lhs
      let typeArgs = List.map typeRefToPT typeArgs
      let args =
        match args with
        | [] -> (NEList.singleton (PT.EUnit(gid ())))
        | h :: t -> NEList.map (toPT context) (NEList.ofList h t)
      PT.EApply(id, name, typeArgs, args)
    | WT.EFnName(_, q) ->
      let id = gid ()
      let name = qualifiedFnName q
      // A bare qualified name like `Mod.Subtract.foo` could be a package value or a
      // function. The parser uses a fn-name node so it can preserve module
      // ranges, but non-applied references still resolve value-first. Operator
      // `KnownBuiltin` names are always functions,
      // so skip the value lookup. Keep the failed resolution (don't discard it).
      let valueResolved =
        match name with
        | WT.Unresolved _ ->
          let v = resolveValueAllow builtins pm currentModule name
          Some v
        | WT.KnownBuiltin _ -> (None)
      match valueResolved with
      | Some value when
        (match value.resolved with
         | Ok _ -> true
         | Error _ -> false)
        ->
        PT.EValue(id, value)
      | _ ->
        let fnName = resolveFnAllow builtins pm currentModule name
        match fnName.resolved, valueResolved with
        | Ok _, _ -> PT.EFnName(id, fnName, [], [])
        // A bare qualified name that resolves to neither value nor fn returns
        // EValue(Error),
        // so DeferredResolver can later refresh forward references to values.
        // KnownBuiltin operator names stay EFnName.
        | Error _, Some value -> PT.EValue(id, value)
        | Error _, None -> PT.EFnName(id, fnName, [], [])
    | WT.ELambda(_, pats, body, _, _) ->
      let id = gid ()
      // Lambda params do not inherit function arg slots. The enclosing
      // function's args become ordinary locals so the lambda closes over them.
      let lambdaContext =
        { context with
            argMap = Map.empty
            localBindings =
              Set.union context.localBindings (context.argMap |> Map.keys |> Set) }
      // Blank (`___`) params parse as empty-name vars; drop them.
      let kept =
        pats
        |> List.filter (fun p ->
          match p with
          | WT.LPVariable(_, "") -> false
          | _ -> true)
      let (finalContext, ptPats) =
        kept |> foldMapContext LetPattern.toPT lambdaContext
      let body = toPT finalContext body
      let patsNel = neListOrSingleton (PT.LPUnit(gid ())) ptPats
      PT.ELambda(id, patsNel, body)
    | WT.ELet(_, pat, typ, rhs, body, _, _) ->
      let id = gid ()
      // A let binder is not in scope in its rhs. For a let-bound lambda, an
      // unresolved reference to the binding name therefore stays EVariable
      // (and becomes recursion at runtime), while a package fn/value resolves
      // normally so the runtime can report the ambiguity.
      //
      // The one inherited context that can pre-empt that distinction is ESelf:
      // when the nested binding has the enclosing package fn's name, resolve it
      // normally instead of treating it as an unconditional outer self-call.
      let rhsContext =
        match pat, rhs, context.currentFnName with
        | WT.LPVariable(_, name), WT.ELambda _, Some qualifiedName when
          List.tryLast qualifiedName = Some name
          ->
          { context with currentFnName = None }
        | _ -> context
      let typ = Option.map typeRefToPT typ
      let rhs = toPT rhsContext rhs
      let (newContext, ptPat) = LetPattern.toPT context pat
      let body = toPT newContext body
      PT.ELet(id, ptPat, typ, rhs, body)
    | WT.EUnwrap(_, operand, _) ->
      let id = gid ()
      let operand = toPT context operand
      PT.EUnwrap(id, operand)

    | WT.EIf(_, cond, thenExpr, elseExpr, _, _, _) ->
      let id = gid ()
      let cond = toPT context cond
      let thenExpr = toPT context thenExpr
      let elseExpr =
        match elseExpr with
        | Some value ->
          let newValue = toPT context value
          Some newValue
        | None -> None
      PT.EIf(id, cond, thenExpr, elseExpr)
    | WT.EList(_, contents, _, _) ->
      let id = gid ()
      let exprs = contents |> List.map fst |> List.map (toPT context)
      PT.EList(id, exprs)
    | WT.ETuple(_, first, _, second, rest, _, _) ->
      let id = gid ()
      let first = toPT context first
      let second = toPT context second
      let theRest = List.map (fun (_, e) -> toPT context e) rest
      PT.ETuple(id, first, second, theRest)
    | WT.EDict(_, contents, _, _, _) ->
      let id = gid ()
      let pairs =
        contents
        |> List.map (fun (_, k, _, v) ->
          let k = toPT context k
          let v = toPT context v
          (k, v))
      PT.EDict(id, pairs)
    | WT.ERecord(_, tn, fields, _, _) ->
      let id = gid ()
      let entries = fields |> List.map (fun (_, (_, name), v) -> (name, v))
      let typeName =
        NR.resolveTypeName pm onMissing currentModule (qualifiedTypeName tn)
      let flds =
        entries
        |> List.map (fun (fieldName, fieldExpr) ->
          let fieldExpr = toPT context fieldExpr
          (fieldName, fieldExpr))
      let typeArgs = List.map typeRefToPT tn.typeArgs
      PT.ERecord(id, typeName, typeArgs, flds)
    | WT.ERecordUpdate(_, record, updates, _, _, _) ->
      let id = gid ()
      let record = toPT context record
      let lowered = updates |> List.map (fun ((_, name), _, v) -> (name, v))
      let updatesPT =
        match lowered with
        | [] -> (NEList.singleton ("_", PT.EUnit(gid ())))
        | h :: t ->
          (h :: t)
          |> List.map (fun (name, e) ->
            let e = toPT context e
            (name, e))
          |> (NEList.ofListUnsafe "record update" [])
      PT.ERecordUpdate(id, record, updatesPT)
    | WT.EPipe(_, expr, pipeExprs) ->
      let id = gid ()
      let expr = toPT context expr
      let rest =
        pipeExprs
        |> List.map (fun (pipeRange, pipeExpr) ->
          let stage =
            pipeExprToPT builtins pm onMissing currentModule context pipeExpr
          // From the `|>`, which is where the stage's line starts.
          noteRange context (pipeExprID stage) pipeRange
          stage)
      PT.EPipe(id, expr, rest)
    // An unqualified uppercase name (`Red`, `X`) parses as a zero-field enum
    // with no type. Lower it to an EVariable so name resolution finds the case.
    | WT.EEnum(_, tn, (_, caseName), fields, _) when
      List.isEmpty (enumTypeNameForCase tn caseName) && List.isEmpty fields
      ->
      toPT context (WT.EVariable(WT.synthRange, caseName))
    | WT.EEnum(_, tn, (_, caseName), fields, _) ->
      let id = gid ()
      let typeName =
        resolveTypeName
          pm
          onMissing
          currentModule
          (enumTypeNameForCase tn caseName)
          caseName
      let exprs = List.map (toPT context) fields
      let typeArgs = List.map typeRefToPT tn.typeArgs
      PT.EEnum(id, typeName, typeArgs, caseName, exprs)
    | WT.EMatch(_, mexpr, cases, _, _) ->
      let id = gid ()
      let mexpr = toPT context mexpr
      let cases =
        List.map
          (fun (case : WT.MatchCase) ->
            let (patternContext, mp) = MatchPattern.toPT context case.pat
            noteRange context (matchPatternID mp) (WT.mpRange case.pat)
            // `| Result.Ok(x)`: the qualifier must name a type
            let (_ : List<PT.NameResolution<PT.FQTypeName.FQTypeName>>) =
              MatchPattern.qualifiedCases case.pat
              |> List.map (fun (path, caseName) ->
                resolveTypeName pm onMissing currentModule path caseName)
            let whenCondition =
              match case.whenCondition with
              | Some(_, whenExpr) ->
                let whenExpr = toPT patternContext whenExpr
                Some whenExpr
              | None -> None
            let expr = toPT patternContext case.rhs
            let result : PT.MatchCase =
              { pat = mp; whenCondition = whenCondition; rhs = expr }
            result)
          cases

      PT.EMatch(id, mexpr, cases)
    | WT.EInfix(_, (_, infixOp), arg1, arg2) ->
      let id = gid ()
      let arg1 = toPT context arg1
      let arg2 = toPT context arg2
      // Nothing to say yet: the parser has no types. The save resolves it.
      PT.EInfix(id, Infix.toPT infixOp, arg1, arg2, PT.FQFnName.Unknown)
    | WT.EStatement(_, first, next) ->
      let first = toPT context first
      let next = toPT context next
      PT.EStatement(gid (), first, next)
    | WT.EError _ ->
      Exception.raiseInternal
        "parse-error hole (EError) reached lowering"
        [ "hint", box "validate the WrittenTypes tree before lowering" ]

  and stringSegmentToPT
    (builtins : RT.Builtins)
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (context : Context)
    (segment : WT.StringSegment)
    : PT.StringSegment =
    match segment with
    // Normalize literal text to match string tokenization.
    | WT.StringText(_, text) -> (PT.StringText(String.normalize text))
    | WT.StringInterpolation(_, expr, _, _) ->
      let interpolated = toPT builtins pm onMissing currentModule context expr
      let conversion =
        resolveFnAllow
          builtins
          pm
          currentModule
          (WT.Unresolved(NEList.ofList "Darklang" [ "Stdlib"; "Display"; "display" ]))
      PT.StringInterpolation(
        PT.EApply(
          gid (),
          PT.EFnName(gid (), conversion, [], []),
          [],
          NEList.singleton interpolated
        )
      )

  and pipeExprToPT
    (builtins : RT.Builtins)
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (context : Context)
    (pipeExpr : WT.PipeExpr)
    : PT.PipeExpr =
    let toPT ctx = toPT builtins pm onMissing currentModule ctx

    match pipeExpr with
    | WT.EPipeVariableOrFnCall(_, name) ->
      let id = gid ()
      // Arguments and locals shadow package functions in pipe segments too.
      // Only an unshadowed bare name resolves function-first.
      if
        Map.containsKey name context.argMap
        || Set.contains name context.localBindings
      then
        PT.EPipeVariable(id, name, [])
      else
        let resolved =
          resolveFnAllow
            builtins
            pm
            currentModule
            (WT.Name.Unresolved(NEList.singleton name))
        match resolved.resolved with
        | Ok _ -> PT.EPipeFnCall(id, resolved, [], [], [])
        | Error _ -> PT.EPipeVariable(id, name, [])

    | WT.EPipeInfix(_, (_, op), right) ->
      // Nothing to say yet: the parser has no types. The save resolves it.
      PT.EPipeInfix(gid (), Infix.toPT op, toPT context right, PT.FQFnName.Unknown)

    | WT.EPipeLambda(_, pats, body, _, _) ->
      let id = gid ()
      // Lambda params do not inherit function arg slots. The enclosing
      // function's args become ordinary locals so the lambda closes over them.
      let lambdaContext =
        { context with
            argMap = Map.empty
            localBindings =
              Set.union context.localBindings (context.argMap |> Map.keys |> Set) }
      let kept =
        pats
        |> List.filter (fun p ->
          match p with
          | WT.LPVariable(_, "") -> false
          | _ -> true)
      let (finalContext, ptPats) =
        kept |> foldMapContext LetPattern.toPT lambdaContext
      let body = toPT finalContext body
      let patsNel = neListOrSingleton (PT.LPUnit(gid ())) ptPats
      PT.EPipeLambda(id, patsNel, body)

    | WT.EPipeFnCall(_, q, typeArgs, args) ->
      let id = gid ()
      let name = qualifiedFnName q
      match name, typeArgs with
      | WT.Unresolved { head = varName; tail = [] }, [] ->
        // A bare pipe segment with args might be a function call or a variable
        // application. Resolve function-first, then fall back to variable.
        let args = List.map (toPT context) args
        if
          Map.containsKey varName context.argMap
          || Set.contains varName context.localBindings
        then
          PT.EPipeVariable(id, varName, args)
        else
          let fnName = resolveFnAllow builtins pm currentModule name
          match fnName.resolved with
          | Ok _ -> PT.EPipeFnCall(id, fnName, [], args, [])
          | Error _ -> PT.EPipeVariable(id, varName, args)
      | _ ->
        // Missing names use Allow here, like other fn-name lowering. Package
        // loading can continue and unresolved names are handled later.
        let fnName = resolveFnAllow builtins pm currentModule name
        let typeArgs =
          List.map (TypeReference.toPT pm onMissing currentModule) typeArgs
        let args = List.map (toPT context) args
        // `[]`, as the parser's `EFnName` sites do: the checker has not run yet.
        PT.EPipeFnCall(id, fnName, typeArgs, args, [])

    | WT.EPipeEnum(_, tn, (_, caseName), fields, _) ->
      let id = gid ()
      let typeName =
        resolveTypeName
          pm
          onMissing
          currentModule
          (enumTypeNameForCase tn caseName)
          caseName
      let fields = List.map (toPT context) fields
      PT.EPipeEnum(id, typeName, caseName, fields)


module TypeDeclaration =
  module RecordField =
    let toPT
      (pm : PT.PackageManager)
      (onMissing : NR.OnMissing)
      (currentModule : List<string>)
      (f : WT.TypeDeclaration.RecordField)
      : PT.TypeDeclaration.RecordField =
      let typ = TypeReference.toPT pm onMissing currentModule f.typ
      { name = f.name; typ = typ; description = f.description }

  module EnumField =
    let toPT
      (pm : PT.PackageManager)
      (onMissing : NR.OnMissing)
      (currentModule : List<string>)
      (f : WT.TypeDeclaration.EnumField)
      : PT.TypeDeclaration.EnumField =
      let typ = TypeReference.toPT pm onMissing currentModule f.typ
      { typ = typ; label = f.label; description = f.description }

  module EnumCase =
    let toPT
      (pm : PT.PackageManager)
      (onMissing : NR.OnMissing)
      (currentModule : List<string>)
      (c : WT.TypeDeclaration.EnumCase)
      : PT.TypeDeclaration.EnumCase =
      let fields = List.map (EnumField.toPT pm onMissing currentModule) c.fields
      { name = c.name; fields = fields; description = c.description }

  module Definition =
    let toPT
      (pm : PT.PackageManager)
      (onMissing : NR.OnMissing)
      (currentModule : List<string>)
      (d : WT.TypeDeclaration.Definition)
      : PT.TypeDeclaration.Definition =
      match d with
      | WT.TypeDeclaration.Alias typ ->
        let typ = TypeReference.toPT pm onMissing currentModule typ
        PT.TypeDeclaration.Alias typ

      | WT.TypeDeclaration.Record fields ->
        let fields = NEList.map (RecordField.toPT pm onMissing currentModule) fields
        PT.TypeDeclaration.Record fields

      | WT.TypeDeclaration.Enum cases ->
        let cases = NEList.map (EnumCase.toPT pm onMissing currentModule) cases
        PT.TypeDeclaration.Enum cases


  let toPT
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (d : WT.TypeDeclaration.T)
    : PT.TypeDeclaration.T =
    let def = Definition.toPT pm onMissing currentModule d.definition
    let bounds = Bound.listToPT pm onMissing currentModule d.bounds
    { typeParams = d.typeParams; bounds = bounds; definition = def }


module PackageRefs = LibExecution.PackageRefs

// --- lower package declarations (types / values / fns) to ProgramTypes ---
//
// Each is stamped with a placeholder `Hash ""` here; the real content-addressed
// hash is computed downstream by stabilization (`LibDB.HashStabilization` / the
// `pmStabilizeHashes` builtin), not at lowering time. `Name.toLocation` /
// `toModules` derive the owner-qualified location the graft keys on.

module PackageType =
  module Name =
    let toLocation (name : WT.PackageType.Name) : PT.ItemLocation =
      { owner = name.owner; modules = name.modules; name = name.name }

    let toModules (name : WT.PackageType.Name) : List<string> =
      name.owner :: name.modules

  let toPT
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (pt : WT.PackageType.PackageType)
    : PT.PackageType.PackageType =
    let declaration = TypeDeclaration.toPT pm onMissing currentModule pt.declaration
    { hash = Hash ""; description = pt.description; declaration = declaration }

module Trait =
  module Name =
    let toLocation (name : WT.PackageTrait.Name) : PT.ItemLocation =
      { owner = name.owner; modules = name.modules; name = name.name }

  let toPT
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (t : WT.PackageTrait.PackageTrait)
    : PT.Trait.Trait =
    let bounds = Bound.listToPT pm onMissing currentModule t.bounds
    let methods =
      t.methods
      |> List.map (fun m ->
        let parameters =
          NEList.map
            (fun (p : WT.PackageFn.Parameter) ->
              let typ = TypeReference.toPT pm onMissing currentModule p.typ
              ({ name = p.name; typ = typ; description = p.description }
              : PT.PackageFn.Parameter))
            m.parameters
        let returnType = TypeReference.toPT pm onMissing currentModule m.returnType
        let methodBounds = Bound.listToPT pm onMissing currentModule m.bounds
        ({ name = m.name
           typeParams = m.typeParams
           bounds = methodBounds
           parameters = parameters
           returnType = returnType
           description = m.description }
        : PT.Trait.Method))
    { hash = PT.Hash ""
      typeParams = NEList.ofListWithDefault "a" t.typeParams
      bounds = bounds
      methods =
        NEList.ofListWithDefault
          ({ name = "_"
             typeParams = []
             bounds = []
             parameters =
               NEList.singleton { name = "_"; typ = PT.TUnit; description = "" }
             returnType = PT.TUnit
             description = "" }
          : PT.Trait.Method)
          methods
      description = t.description }


module TraitImpl =
  module Name =
    let toLocation (name : WT.PackageTraitImpl.Name) : PT.ItemLocation =
      { owner = name.owner; modules = name.modules; name = name.name }

  let toPT
    (builtins : RT.Builtins)
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (i : WT.PackageTraitImpl.PackageTraitImpl)
    : PT.TraitImpl.TraitImpl =
    let trait_ =
      NR.resolveTraitName pm onMissing currentModule (qualifiedTypeName i.trait_)
    let traitTypeArgs =
      List.map (TypeReference.toPT pm onMissing currentModule) i.trait_.typeArgs
    let self = TypeReference.toPT pm onMissing currentModule i.forType
    let bounds = Bound.listToPT pm onMissing currentModule i.bounds
    let methods =
      i.methods
      |> List.map (fun (name, target) ->
        let fn =
          NR.resolveFnName
            (BuiltinNames.fns builtins)
            pm
            onMissing
            currentModule
            target
        (name, fn))
    { hash = PT.Hash ""
      trait_ = trait_
      traitTypeArgs = traitTypeArgs
      self = self
      typeParams = i.typeParams
      bounds = bounds
      methods = methods
      description = i.description }


module PackageValue =
  module Name =
    let toLocation (name : WT.PackageValue.Name) : PT.ItemLocation =
      { owner = name.owner; modules = name.modules; name = name.name }

    let toModules (name : WT.PackageValue.Name) : List<string> =
      name.owner :: name.modules

  let rec toPT
    (builtins : RT.Builtins)
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (c : WT.PackageValue.PackageValue)
    : PT.PackageValue.PackageValue =
    toPTNoting builtins pm onMissing currentModule None c

  /// `toPT`, noting where each expression came from in <param sourceRanges>.
  and toPTNoting
    (builtins : RT.Builtins)
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (sourceRanges : Option<System.Collections.Generic.Dictionary<id, WT.Range>>)
    (c : WT.PackageValue.PackageValue)
    : PT.PackageValue.PackageValue =
    let context =
      { currentFnName = None
        argMap = Map.empty
        localBindings = Set.empty
        sourceRanges = sourceRanges }
    let typ = c.typ |> Option.map (TypeReference.toPT pm onMissing currentModule)
    let body = Expr.toPT builtins pm onMissing currentModule context c.body
    { hash = Hash ""; description = c.description; typ = typ; body = body }


module PackageSecret =
  module Name =
    let toLocation (name : WT.PackageSecret.Name) : PT.ItemLocation =
      { owner = name.owner; modules = name.modules; name = name.name }

  /// The key a secret's vault value is filed under: the one already saved at this name, so an
  /// edit keeps the value; else one made from the name, so loading the same file twice agrees.
  /// (Saving from the CLI mints a random one instead: see `writtenTypesToProgramTypes.dark`.)
  let keyFor (pm : PT.PackageManager) (loc : PT.ItemLocation) : System.Guid =
    match pm.findSecret loc |> Option.bind pm.getSecret with
    | Some existing -> existing.key
    | None ->
      let path = String.concat "." (loc.owner :: loc.modules @ [ loc.name ])
      let digest =
        System.Security.Cryptography.SHA256.HashData(
          System.Text.Encoding.UTF8.GetBytes("secret:" + path)
        )
      System.Guid(digest[0..15])

  let toPT
    (pm : PT.PackageManager)
    (secret : WT.PackageSecret.PackageSecret)
    : PT.PackageSecret.PackageSecret =
    { hash = Hash ""
      description = secret.description
      key = keyFor pm (Name.toLocation secret.name)
      kind = secret.kind }


module PackageTest =
  module Name =
    let toLocation (name : WT.PackageTest.Name) : PT.ItemLocation =
      { owner = name.owner; modules = name.modules; name = name.name }

    let toModules (name : WT.PackageTest.Name) : List<string> =
      name.owner :: name.modules

  let rec toPT
    (builtins : RT.Builtins)
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (test : WT.PackageTest.PackageTest)
    : PT.PackageTest.PackageTest =
    toPTNoting builtins pm onMissing currentModule None test

  /// `toPT`, noting where each expression came from in <param sourceRanges>.
  and toPTNoting
    (builtins : RT.Builtins)
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (sourceRanges : Option<System.Collections.Generic.Dictionary<id, WT.Range>>)
    (test : WT.PackageTest.PackageTest)
    : PT.PackageTest.PackageTest =
    let context =
      { currentFnName = None
        argMap = Map.empty
        localBindings = Set.empty
        sourceRanges = sourceRanges }
    let body = Expr.toPT builtins pm onMissing currentModule context test.body
    { hash = Hash ""
      description = test.description
      body = body
      expectedError =
        test.expectedError
        |> Option.map (function
          | WT.RuntimeError message -> PT.ExpectedError.RuntimeError message) }


module PackageFn =
  module Name =
    let toLocation (name : WT.PackageFn.Name) : PT.ItemLocation =
      { owner = name.owner; modules = name.modules; name = name.name }

    let toModules (name : WT.PackageFn.Name) : List<string> =
      name.owner :: name.modules

  module Parameter =
    let toPT
      (pm : PT.PackageManager)
      (onMissing : NR.OnMissing)
      (currentModule : List<string>)
      (p : WT.PackageFn.Parameter)
      : PT.PackageFn.Parameter =
      let typ = TypeReference.toPT pm onMissing currentModule p.typ
      { name = p.name; typ = typ; description = p.description }

  /// Collect TVariable names from a PT TypeReference.
  /// Used to discover implicit function type parameters from declared
  /// param/return types. For example, `let f (x: List<'a>) : Stream<'a> = ...`
  /// may not declare `<'a>` explicitly, but callers still need `'a` registered
  /// when inference cannot fill it in, such as with empty literals.
  let rec private collectTVars
    (acc : List<string>)
    (tr : PT.TypeReference)
    : List<string> =
    match tr with
    | PT.TVariable name when not (List.contains name acc) -> acc @ [ name ]
    | PT.TVariable _ -> acc
    | PT.TList inner
    | PT.TStream inner -> collectTVars acc inner
    | PT.TDict(key, value) -> collectTVars (collectTVars acc key) value
    | PT.TTuple(a, b, rest) ->
      let acc = collectTVars acc a
      let acc = collectTVars acc b
      rest |> List.fold collectTVars acc
    | PT.TCustomType(_, args) -> args |> List.fold collectTVars acc
    | PT.TFn(args, ret) ->
      let acc = NEList.toList args |> List.fold collectTVars acc
      collectTVars acc ret
    | _ -> acc

  /// <fn toPT>, and when <param sourceRanges> is given, where in the source each node of the
  /// body starts, so a finding inside the function can give a line (see `Context.sourceRanges`).
  let toPTWithRanges
    (builtins : RT.Builtins)
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (sourceRanges : Option<System.Collections.Generic.Dictionary<id, WT.Range>>)
    (fn : WT.PackageFn.PackageFn)
    : PT.PackageFn.PackageFn =
    let parameters =
      NEList.map (Parameter.toPT pm onMissing currentModule) fn.parameters
    let returnType = TypeReference.toPT pm onMissing currentModule fn.returnType
    let argMap =
      fn.parameters
      |> NEList.toList
      |> List.mapi (fun i param -> param.name, i)
      |> Map.ofList
    let context =
      { currentFnName = Some(currentModule @ [ fn.name.name ])
        argMap = argMap
        localBindings = Set.empty
        sourceRanges = sourceRanges }
    let body = Expr.toPT builtins pm onMissing currentModule context fn.body

    // Explicit typeParams stay first because callers pass positional type
    // args in that order. Discovered names append in first-seen order.
    let explicitTypeParams = fn.typeParams
    let implicitTypeParams =
      let fromParams =
        parameters
        |> NEList.toList
        |> List.fold (fun acc p -> collectTVars acc p.typ) []
      let withReturn = collectTVars fromParams returnType
      withReturn |> List.filter (fun n -> not (List.contains n explicitTypeParams))
    let allTypeParams = explicitTypeParams @ implicitTypeParams
    let bounds = Bound.listToPT pm onMissing currentModule fn.bounds

    { hash = Hash ""
      parameters = parameters
      returnType = returnType
      description = fn.description
      body = body
      typeParams = allTypeParams
      bounds = bounds }

  let toPT
    (builtins : RT.Builtins)
    (pm : PT.PackageManager)
    (onMissing : NR.OnMissing)
    (currentModule : List<string>)
    (fn : WT.PackageFn.PackageFn)
    : PT.PackageFn.PackageFn =
    toPTWithRanges builtins pm onMissing currentModule None fn
