/// Canonical serializers for content-addressable hashing.
///
/// Produces deterministic bytes by skipping identity-irrelevant fields
/// (AST node IDs, deprecated, originalName, and doc comments).
///
/// Doc comments are skipped on purpose: what an item says about itself is not what it does, so two
/// bodies differing only in their docs are one item and a typo fix in a widely-called function
/// repoints nobody. So a doc-only edit cannot travel as an `AddFn`, which would fold to the item
/// already there. It travels as an `UpdateDoc` op, naming the location, the part of the declaration
/// and the text it replaces; the authoring commands emit one when a save lands on the hash the name
/// already had (`Packages.updateDocsThatChanged`). The `Describe` op this used to name is retired.
/// Re-uses leaf serializers from the existing binary format.
module rec LibSerialization.Hashing.Canonical

open System.IO
open Prelude
open LibExecution.ProgramTypes
module PT = LibExecution.ProgramTypes

// Re-use leaf serializers from existing binary serializers
module Common = LibSerialization.Binary.Serializers.Common
module PTC = LibSerialization.Binary.Serializers.PT.Common
module ExprS = LibSerialization.Binary.Serializers.PT.Expr


/// Hash substitutions keyed by location (primary) or by old hash
/// (fallback for null-location NRs). Mirrors
/// `AstTransformer.HashMapping`. No byHash fallback when location is
/// set — guards against cross-namespace hash collisions.
type Substitution =
  { byLocation : Map<PT.ItemLocation, Hash>; byHash : Map<Hash, Hash> }

let emptySubstitution : Substitution = { byLocation = Map.empty; byHash = Map.empty }

type SccNames =
  { byLocation : Map<PT.ItemLocation, string>; byHash : Map<Hash, string> }

let emptySccNames : SccNames = { byLocation = Map.empty; byHash = Map.empty }


/// Controls how package references are written during hashing.
type HashRefMode =
  {
    /// Substitutions for already-processed items (their hashes are
    /// final). Location-keyed primary, hash-keyed fallback.
    subst : Substitution

    /// Items within the current SCC whose hashes can't be known yet
    /// (circular dependency); use FQN strings instead of hashes to
    /// break the circularity.
    sccNames : SccNames
  }

let Normal = { subst = emptySubstitution; sccNames = emptySccNames }

/// Resolve a Hash. Location-keyed lookup is authoritative; the
/// hash-keyed map is only consulted when the NR has no location.
let private resolveHash
  (mode : HashRefMode)
  (loc : Option<PT.ItemLocation>)
  (hash : Hash)
  : Hash =
  match loc with
  | Some l ->
    // No byHash fallback — guards against cross-namespace hash collisions.
    Map.tryFind l mode.subst.byLocation |> Option.defaultValue hash
  | None -> Map.tryFind hash mode.subst.byHash |> Option.defaultValue hash

let private isSccRef
  (mode : HashRefMode)
  (loc : Option<PT.ItemLocation>)
  (hash : Hash)
  : Option<string> =
  match loc with
  | Some l -> Map.tryFind l mode.sccNames.byLocation
  | None ->
    let resolved = resolveHash mode None hash
    Map.tryFind resolved mode.sccNames.byHash


// =====================
// Name resolution writers
// =====================

/// A resolved reference hashes by what it resolved TO; its originalName and
/// location are skipped (location is a substitution-lookup key, not content).
/// The value writer receives the NR's location so it can drive `resolveHash` /
/// `isSccRef`.
///
/// An UNRESOLVED reference has nothing but its name, so the name is written. Without
/// it, `f x = A.b x` and `g x = C.d x` are one content hash while neither resolves,
/// and the store is content-addressed: whichever is inserted first owns the hash, and
/// the second name is bound to the first body. Drafts are unresolved routinely (a
/// caller authored before its callee), so this is an everyday collision, not a corner.
let writeNameResolution
  (writeValue : BinaryWriter -> Option<PT.ItemLocation> -> 'a -> unit)
  (w : BinaryWriter)
  (nr : PT.NameResolution<'a>)
  =
  match nr.resolved with
  | Ok resolved ->
    w.Write(0uy)
    writeValue w resolved.location resolved.name
  | Error error ->
    w.Write(1uy)
    PTC.NameResolutionError.write w error
    w.Write(List.length nr.originalName)
    nr.originalName |> List.iter (fun segment -> w.Write(segment : string))


/// Write FQTypeName, resolving deps and checking SCC substitution
let writeFQTypeName
  (mode : HashRefMode)
  (w : BinaryWriter)
  (loc : Option<PT.ItemLocation>)
  (name : PT.FQTypeName.FQTypeName)
  =
  match name with
  | PT.FQTypeName.Package p ->
    match isSccRef mode loc p with
    | Some fqn ->
      w.Write(1uy) // SCC name-ref tag
      Common.String.write w fqn
    | None ->
      w.Write(0uy)
      PTC.FQTypeName.Package.write w (resolveHash mode loc p)


/// Write FQTraitName, resolving deps and checking SCC substitution. Its own tag space:
/// a trait is not a type, so a trait hash and a type hash never substitute for each other.
let writeFQTraitName
  (mode : HashRefMode)
  (w : BinaryWriter)
  (loc : Option<PT.ItemLocation>)
  (name : PT.FQTraitName.FQTraitName)
  =
  match name with
  | PT.FQTraitName.Package p ->
    match isSccRef mode loc p with
    | Some fqn ->
      w.Write(1uy) // SCC name-ref tag
      Common.String.write w fqn
    | None ->
      w.Write(0uy)
      PTC.FQTraitName.Package.write w (resolveHash mode loc p)


/// Which implementation a trait call resolved to, hashed because it is part of what the call
/// MEANS. A chosen one hashes as the fn reference it is, SCC name-ref and all; a deferral hashes
/// its type param, because the same source under a different param is a different call.
let writeImplChoice
  (mode : HashRefMode)
  (w : BinaryWriter)
  (implFn : PT.FQFnName.ImplChoice)
  : unit =
  match implFn with
  | PT.FQFnName.Unknown -> w.Write(0uy)
  | PT.FQFnName.FromTypeParam p ->
    w.Write(3uy)
    Common.String.write w p
  | PT.FQFnName.Chosen r ->
    match isSccRef mode r.location r.name with
    | Some fqn ->
      w.Write(2uy)
      Common.String.write w fqn
    | None ->
      w.Write(1uy)
      PTC.FQFnName.Package.write w (resolveHash mode r.location r.name)


/// Write FQFnName, resolving deps and checking SCC substitution
let writeFQFnName
  (mode : HashRefMode)
  (w : BinaryWriter)
  (loc : Option<PT.ItemLocation>)
  (name : PT.FQFnName.FQFnName)
  =
  match name with
  | PT.FQFnName.Builtin b ->
    w.Write(0uy)
    PTC.FQFnName.Builtin.write w b
  | PT.FQFnName.Package p ->
    match isSccRef mode loc p with
    | Some fqn ->
      w.Write(2uy) // SCC name-ref tag
      Common.String.write w fqn
    | None ->
      w.Write(1uy)
      PTC.FQFnName.Package.write w (resolveHash mode loc p)
  | PT.FQFnName.TraitMethod { trait_ = t; method_ = m; implFn = implFn } ->
    w.Write(3uy)
    writeFQTraitName mode w loc (PT.FQTraitName.Package t)
    Common.String.write w m
    // The chosen implementation is part of what this call MEANS, so it is hashed, and it is
    // hashed as the fn reference it is: an implementation inside this item's own SCC writes as
    // a name ref, like any other reference to something being saved in the same batch.
    writeImplChoice mode w implFn


/// Write FQValueName, resolving deps and checking SCC substitution
let writeFQValueName
  (mode : HashRefMode)
  (w : BinaryWriter)
  (loc : Option<PT.ItemLocation>)
  (name : PT.FQValueName.FQValueName)
  =
  match name with
  | PT.FQValueName.Builtin b ->
    w.Write(0uy)
    PTC.FQValueName.Builtin.write w b
  | PT.FQValueName.Package p ->
    match isSccRef mode loc p with
    | Some fqn ->
      w.Write(2uy) // SCC name-ref tag
      Common.String.write w fqn
    | None ->
      w.Write(1uy)
      PTC.FQValueName.Package.write w (resolveHash mode loc p)
  // A secret references nothing, so it is never in a cycle and always has its hash.
  | PT.FQValueName.Secret h ->
    w.Write(3uy)
    PTC.Hash.write w (resolveHash mode loc h)


// =====================
// Type reference writers
// =====================

let writeTypeReference
  (mode : HashRefMode)
  (w : BinaryWriter)
  (t : PT.TypeReference)
  : unit =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  match t with
  | PT.TInt64 -> w.Write 0uy
  | PT.TUInt64 -> w.Write 1uy
  | PT.TInt8 -> w.Write 2uy
  | PT.TUInt8 -> w.Write 3uy
  | PT.TInt16 -> w.Write 4uy
  | PT.TUInt16 -> w.Write 5uy
  | PT.TInt32 -> w.Write 6uy
  | PT.TUInt32 -> w.Write 7uy
  | PT.TInt128 -> w.Write 8uy
  | PT.TUInt128 -> w.Write 9uy
  | PT.TFloat64 -> w.Write 10uy
  | PT.TFloat32 -> w.Write 27uy
  | PT.TDecimal -> w.Write 28uy
  | PT.TBool -> w.Write 11uy
  | PT.TUnit -> w.Write 12uy
  | PT.TString -> w.Write 13uy
  | PT.TList inner ->
    w.Write 14uy
    writeTypeReference mode w inner
  | PT.TDict(key, value) ->
    w.Write 15uy
    writeTypeReference mode w key
    writeTypeReference mode w value
  // 16 was TDB, retired with user datastores
  | PT.TDateTime -> w.Write 17uy
  | PT.TChar -> w.Write 18uy
  | PT.TUuid -> w.Write 19uy
  | PT.TCustomType(typeName, typeArgs) ->
    w.Write 20uy
    writeNameResolution (writeFQTypeName mode) w typeName
    Common.List.write w (writeTypeReference mode) typeArgs
  | PT.TVariable name ->
    w.Write 21uy
    Common.String.write w name
  | PT.TFn(paramTypes, returnType) ->
    w.Write 22uy
    Common.NEList.write (writeTypeReference mode) w paramTypes
    writeTypeReference mode w returnType
  | PT.TTuple(first, second, rest) ->
    w.Write 23uy
    writeTypeReference mode w first
    writeTypeReference mode w second
    Common.List.write w (writeTypeReference mode) rest
  | PT.TBytes -> w.Write 24uy
  | PT.TStream inner ->
    w.Write 25uy
    writeTypeReference mode w inner
  | PT.TBigInt -> w.Write 26uy
  | PT.TSecret -> w.Write 29uy


// =====================
// Pattern writers
// =====================

let writeLetPattern (w : BinaryWriter) (pattern : PT.LetPattern) =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  match pattern with
  | PT.LPVariable(_id, name) ->
    w.Write 0uy
    Common.String.write w name
  | PT.LPUnit _id -> w.Write 1uy
  | PT.LPTuple(_id, first, second, rest) ->
    w.Write 2uy
    writeLetPattern w first
    writeLetPattern w second
    Common.List.write w writeLetPattern rest
  | PT.LPWildcard _id -> w.Write 3uy


let writeMatchPattern (w : BinaryWriter) (pattern : PT.MatchPattern) =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  match pattern with
  | PT.MPVariable(_id, name) ->
    w.Write 0uy
    Common.String.write w name
  | PT.MPEnum(_id, caseName, fieldPats) ->
    w.Write 1uy
    Common.String.write w caseName
    Common.List.write w writeMatchPattern fieldPats
  | PT.MPInt64(_id, value) ->
    w.Write 2uy
    w.Write value
  | PT.MPInt64Suffixed(_id, value) ->
    w.Write 26uy
    w.Write value
  | PT.MPUInt64(_id, value) ->
    w.Write 3uy
    w.Write value
  | PT.MPInt8(_id, value) ->
    w.Write 4uy
    w.Write value
  | PT.MPUInt8(_id, value) ->
    w.Write 5uy
    w.Write value
  | PT.MPInt16(_id, value) ->
    w.Write 6uy
    w.Write value
  | PT.MPUInt16(_id, value) ->
    w.Write 7uy
    w.Write value
  | PT.MPInt32(_id, value) ->
    w.Write 8uy
    w.Write value
  | PT.MPUInt32(_id, value) ->
    w.Write 9uy
    w.Write value
  | PT.MPInt128(_id, value) ->
    w.Write 10uy
    Common.String.write w (string value)
  | PT.MPUInt128(_id, value) ->
    w.Write 11uy
    Common.String.write w (string value)
  | PT.MPBool(_id, value) ->
    w.Write 12uy
    w.Write value
  | PT.MPChar(_id, value) ->
    w.Write 13uy
    Common.String.write w value
  | PT.MPString(_id, value) ->
    w.Write 14uy
    Common.String.write w value
  | PT.MPFloat64(_id, sign, whole, fractional) ->
    w.Write 15uy
    PTC.Sign.write w sign
    Common.String.write w whole
    Common.String.write w fractional
  | PT.MPFloat64Suffixed(_id, sign, whole, fractional) ->
    w.Write 27uy
    PTC.Sign.write w sign
    Common.String.write w whole
    Common.String.write w fractional
  | PT.MPFloat32(_id, sign, whole, fractional) ->
    w.Write 23uy
    PTC.Sign.write w sign
    Common.String.write w whole
    Common.String.write w fractional
  | PT.MPDecimal(_id, value) ->
    w.Write 24uy
    Common.Decimal.write w value
  | PT.MPUnit _id -> w.Write 16uy
  | PT.MPTuple(_id, first, second, rest) ->
    w.Write 17uy
    writeMatchPattern w first
    writeMatchPattern w second
    Common.List.write w writeMatchPattern rest
  | PT.MPList(_id, patterns) ->
    w.Write 18uy
    Common.List.write w writeMatchPattern patterns
  | PT.MPListCons(_id, head, tail) ->
    w.Write 19uy
    writeMatchPattern w head
    writeMatchPattern w tail
  | PT.MPOr(_id, patterns) ->
    w.Write 20uy
    Common.NEList.write writeMatchPattern w patterns
  | PT.MPBigInt(_id, value) ->
    w.Write 21uy
    Common.String.write w (string value)
  | PT.MPAs(_id, pattern, name) ->
    w.Write 22uy
    writeMatchPattern w pattern
    Common.String.write w name
  | PT.MPRecord(_id, fields) ->
    w.Write 25uy
    Common.List.write
      w
      (fun w (name, pattern) ->
        Common.String.write w name
        writeMatchPattern w pattern)
      fields


// =====================
// Expression writers
// =====================

let writeStringSegment
  (mode : HashRefMode)
  (w : BinaryWriter)
  (segment : PT.StringSegment)
  =
  match segment with
  | PT.StringText text ->
    w.Write 0uy
    Common.String.write w text
  | PT.StringInterpolation expr ->
    w.Write 1uy
    writeExpr mode w expr


let writeMatchCase (mode : HashRefMode) (w : BinaryWriter) (case : PT.MatchCase) =
  writeMatchPattern w case.pat
  Common.Option.write w (writeExpr mode) case.whenCondition
  writeExpr mode w case.rhs


let writePipeExpr (mode : HashRefMode) (w : BinaryWriter) (pipeExpr : PT.PipeExpr) =
  match pipeExpr with
  | PT.EPipeVariable(_id, name, args) ->
    w.Write 0uy
    Common.String.write w name
    Common.List.write w (writeExpr mode) args
  | PT.EPipeLambda(_id, pats, body) ->
    w.Write 1uy
    Common.NEList.write writeLetPattern w pats
    writeExpr mode w body
  | PT.EPipeInfix(_id, infix, expr, implFn) ->
    w.Write 2uy
    ExprS.Infix.write w infix
    writeExpr mode w expr
    writeImplChoice mode w implFn
  | PT.EPipeFnCall(_id, fnName, typeArgs, args, boundImpls) ->
    w.Write 3uy
    writeNameResolution (writeFQFnName mode) w fnName
    Common.List.write w (writeTypeReference mode) typeArgs
    Common.List.write w (writeExpr mode) args
    // As `EFnName`, including writing nothing when there are none, so a piped call that owes
    // no bounds keeps the hash it had.
    if not (List.isEmpty boundImpls) then
      w.Write(0xB1uy)
      Common.List.write
        w
        (fun w (b : PT.FQFnName.BoundImpl) ->
          Common.String.write w b.param
          writeFQTraitName mode w None (PT.FQTraitName.Package b.trait_)
          Common.String.write w b.method_
          writeImplChoice mode w b.choice)
        boundImpls
  | PT.EPipeEnum(_id, typeName, caseName, fields) ->
    w.Write 4uy
    writeNameResolution (writeFQTypeName mode) w typeName
    Common.String.write w caseName
    Common.List.write w (writeExpr mode) fields


let writeExpr (mode : HashRefMode) (w : BinaryWriter) (expr : PT.Expr) =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  match expr with
  | PT.EInt64(_id, value) ->
    w.Write 0uy
    w.Write value
  | PT.EInt64Suffixed(_id, value) ->
    w.Write 40uy
    w.Write value
  | PT.EUInt64(_id, value) ->
    w.Write 1uy
    w.Write value
  | PT.EInt8(_id, value) ->
    w.Write 2uy
    w.Write value
  | PT.EUInt8(_id, value) ->
    w.Write 3uy
    w.Write value
  | PT.EInt16(_id, value) ->
    w.Write 4uy
    w.Write value
  | PT.EUInt16(_id, value) ->
    w.Write 5uy
    w.Write value
  | PT.EInt32(_id, value) ->
    w.Write 6uy
    w.Write value
  | PT.EUInt32(_id, value) ->
    w.Write 7uy
    w.Write value
  | PT.EInt128(_id, value) ->
    w.Write 8uy
    Common.String.write w (string value)
  | PT.EUInt128(_id, value) ->
    w.Write 9uy
    Common.String.write w (string value)
  | PT.EBool(_id, value) ->
    w.Write 10uy
    w.Write value
  | PT.EString(_id, segments) ->
    w.Write 11uy
    Common.List.write w (writeStringSegment mode) segments
  | PT.EChar(_id, value) ->
    w.Write 12uy
    Common.String.write w value
  | PT.EFloat64(_id, sign, whole, fractional) ->
    w.Write 13uy
    PTC.Sign.write w sign
    Common.String.write w whole
    Common.String.write w fractional
  | PT.EFloat64Suffixed(_id, sign, whole, fractional) ->
    w.Write 41uy
    PTC.Sign.write w sign
    Common.String.write w whole
    Common.String.write w fractional
  | PT.EFloat32(_id, sign, whole, fractional) ->
    w.Write 37uy
    PTC.Sign.write w sign
    Common.String.write w whole
    Common.String.write w fractional
  | PT.EDecimal(_id, value) ->
    w.Write 38uy
    Common.Decimal.write w value
  | PT.EUnit _id -> w.Write 14uy
  | PT.EValue(_id, nameRes) ->
    w.Write 15uy
    writeNameResolution (writeFQValueName mode) w nameRes
  | PT.ELet(_id, pattern, None, rhs, body) ->
    w.Write 16uy
    writeLetPattern w pattern
    writeExpr mode w rhs
    writeExpr mode w body
  | PT.ELet(_id, pattern, Some typ, rhs, body) ->
    w.Write 39uy
    writeLetPattern w pattern
    writeTypeReference mode w typ
    writeExpr mode w rhs
    writeExpr mode w body
  | PT.EIf(_id, cond, thenExpr, elseExpr) ->
    w.Write 17uy
    writeExpr mode w cond
    writeExpr mode w thenExpr
    Common.Option.write w (writeExpr mode) elseExpr
  | PT.ELambda(_id, pats, body) ->
    w.Write 18uy
    Common.NEList.write writeLetPattern w pats
    writeExpr mode w body
  | PT.ERecordFieldAccess(_id, expr, field) ->
    w.Write 19uy
    writeExpr mode w expr
    Common.String.write w field
  | PT.EVariable(_id, name) ->
    w.Write 20uy
    Common.String.write w name
  | PT.EApply(_id, fn, typeArgs, args) ->
    w.Write 21uy
    writeExpr mode w fn
    Common.List.write w (writeTypeReference mode) typeArgs
    Common.NEList.write (writeExpr mode) w args
  | PT.EList(_id, exprs) ->
    w.Write 22uy
    Common.List.write w (writeExpr mode) exprs
  | PT.ERecord(_id, typeName, typeArgs, fields) ->
    w.Write 23uy
    writeNameResolution (writeFQTypeName mode) w typeName
    Common.List.write w (writeTypeReference mode) typeArgs
    Common.List.write
      w
      (fun w (name, expr) ->
        Common.String.write w name
        writeExpr mode w expr)
      fields
  | PT.ERecordUpdate(_id, record, updates) ->
    w.Write 24uy
    writeExpr mode w record
    Common.NEList.write
      (fun w (name, expr) ->
        Common.String.write w name
        writeExpr mode w expr)
      w
      updates
  | PT.EPipe(_id, expr, pipes) ->
    w.Write 25uy
    writeExpr mode w expr
    Common.List.write w (writePipeExpr mode) pipes
  | PT.EEnum(_id, typeName, typeArgs, caseName, fields) ->
    w.Write 26uy
    writeNameResolution (writeFQTypeName mode) w typeName
    Common.List.write w (writeTypeReference mode) typeArgs
    Common.String.write w caseName
    Common.List.write w (writeExpr mode) fields
  | PT.EMatch(_id, expr, cases) ->
    w.Write 27uy
    writeExpr mode w expr
    Common.List.write w (writeMatchCase mode) cases
  | PT.ETuple(_id, first, second, rest) ->
    w.Write 28uy
    writeExpr mode w first
    writeExpr mode w second
    Common.List.write w (writeExpr mode) rest
  | PT.EInfix(_id, op, left, right, implFn) ->
    w.Write 29uy
    ExprS.Infix.write w op
    writeExpr mode w left
    writeExpr mode w right
    // The implementation the save chose for this operator is part of what it means, and it is
    // hashed as the fn reference it is, SCC name-ref and all.
    writeImplChoice mode w implFn
  | PT.EDict(_id, pairs) ->
    w.Write 30uy
    Common.List.write
      w
      (fun w (key, value) ->
        writeExpr mode w key
        writeExpr mode w value)
      pairs
  | PT.EFnName(_id, nameRes, boundImpls, typeArgs) ->
    w.Write 31uy
    writeNameResolution (writeFQFnName mode) w nameRes
    // What the call worked out for the callee's bounds is part of what the call means, for the
    // same reason the implementation on a trait method call is. Written only when there are any,
    // so an unbounded call keeps the hash it had.
    if not (List.isEmpty boundImpls) then
      w.Write(0xB1uy)
      Common.List.write
        w
        (fun w (b : PT.FQFnName.BoundImpl) ->
          Common.String.write w b.param
          writeFQTraitName mode w None (PT.FQTraitName.Package b.trait_)
          Common.String.write w b.method_
          writeImplChoice mode w b.choice)
        boundImpls
    // The type args of an uncalled `f<T>`, likewise written only when there are any.
    if not (List.isEmpty typeArgs) then
      w.Write(0xB2uy)
      Common.List.write w (writeTypeReference mode) typeArgs
  | PT.EUnwrap(_id, operand) ->
    w.Write 36uy
    writeExpr mode w operand
  | PT.EStatement(_id, first, next) ->
    w.Write 32uy
    writeExpr mode w first
    writeExpr mode w next
  | PT.ESelf _id -> w.Write 33uy
  | PT.EArg(_id, index) ->
    w.Write 34uy
    w.Write index
  | PT.EBigInt(_id, value) ->
    w.Write 35uy
    Common.String.write w (string value)


// =====================
// Type declaration writers
// =====================

let writeParameter
  (mode : HashRefMode)
  (w : BinaryWriter)
  (p : PT.PackageFn.Parameter)
  =
  // The parameter NAME is not hashed: a body references parameters by position (the parser lowers a
  // parameter use to `EArg index`), so the name is cosmetic and a rename leaves the function's meaning
  // unchanged. Only the type is part of the content hash.
  writeTypeReference mode w p.typ

let writeRecordField
  (mode : HashRefMode)
  (w : BinaryWriter)
  (f : PT.TypeDeclaration.RecordField)
  =
  Common.String.write w f.name
  writeTypeReference mode w f.typ

let writeEnumField
  (mode : HashRefMode)
  (w : BinaryWriter)
  (f : PT.TypeDeclaration.EnumField)
  =
  writeTypeReference mode w f.typ
  Common.Option.write w Common.String.write f.label

let writeEnumCase
  (mode : HashRefMode)
  (w : BinaryWriter)
  (c : PT.TypeDeclaration.EnumCase)
  =
  Common.String.write w c.name
  Common.List.write w (writeEnumField mode) c.fields

/// Bounds are a contract on the caller and part of the content hash.
let writeBounds (mode : HashRefMode) (w : BinaryWriter) (bounds : List<PT.Bound>) =
  Common.List.write
    w
    (fun w (b : PT.Bound) ->
      Common.String.write w b.param
      writeNameResolution (writeFQTraitName mode) w b.trait_.trait_
      Common.List.write w (writeTypeReference mode) b.trait_.typeArgs)
    bounds

let writeTypeDeclaration
  (mode : HashRefMode)
  (w : BinaryWriter)
  (d : PT.TypeDeclaration.T)
  =
  Common.List.write w Common.String.write d.typeParams
  match d.definition with
  | PT.TypeDeclaration.Alias typeRef ->
    w.Write(0uy)
    writeTypeReference mode w typeRef
  | PT.TypeDeclaration.Record fields ->
    w.Write(1uy)
    Common.NEList.write (writeRecordField mode) w fields
  | PT.TypeDeclaration.Enum cases ->
    w.Write(2uy)
    Common.NEList.write (writeEnumCase mode) w cases
  writeBounds mode w d.bounds


// =====================
// Top-level item writers (used by both compute*Hash and SCC batch hashing)
// =====================

/// Write a PackageType's hash-relevant content: its declaration.
let writeType
  (mode : HashRefMode)
  (w : BinaryWriter)
  (t : PT.PackageType.PackageType)
  =
  w.Write(0uy) // tag: type
  writeTypeDeclaration mode w t.declaration

/// Write a PackageFn's hash-relevant content: everything a caller can observe, and nothing else.
let writeFn (mode : HashRefMode) (w : BinaryWriter) (fn : PT.PackageFn.PackageFn) =
  w.Write(1uy) // tag: fn
  writeExpr mode w fn.body
  Common.List.write w Common.String.write fn.typeParams
  Common.NEList.write (writeParameter mode) w fn.parameters
  writeTypeReference mode w fn.returnType
  writeBounds mode w fn.bounds

/// Write a PackageValue's hash-relevant content: its body, then its declared type if it has one.
let writeValue
  (mode : HashRefMode)
  (w : BinaryWriter)
  (v : PT.PackageValue.PackageValue)
  =
  w.Write(2uy) // tag: value
  writeExpr mode w v.body
  // nothing at all when there's no annotation, so unannotated values keep their hashes
  match v.typ with
  | Some typ -> writeTypeReference mode w typ
  | None -> ()

/// Write a Trait's hash-relevant content: its params, supertraits and method
/// signatures (descriptions excluded). Its own tag, so a trait and a
/// record type of the same shape never share a hash.
let writeTrait (mode : HashRefMode) (w : BinaryWriter) (t : PT.Trait.Trait) =
  w.Write(3uy) // tag: trait
  Common.NEList.write Common.String.write w t.typeParams
  Common.NEList.write
    (fun w (m : PT.Trait.Method) ->
      Common.String.write w m.name
      Common.List.write w Common.String.write m.typeParams
      writeBounds mode w m.bounds
      Common.NEList.write (writeParameter mode) w m.parameters
      writeTypeReference mode w m.returnType)
    w
    t.methods
  writeBounds mode w t.bounds

/// Write an Impl's hash-relevant content: which trait, at what, with which fns.
let writeImpl (mode : HashRefMode) (w : BinaryWriter) (i : PT.TraitImpl.TraitImpl) =
  w.Write(4uy) // tag: impl
  writeNameResolution (writeFQTraitName mode) w i.trait_
  Common.List.write w (writeTypeReference mode) i.traitTypeArgs
  writeTypeReference mode w i.self
  Common.List.write w Common.String.write i.typeParams
  Common.List.write
    w
    (fun w (m : string, nr : PT.NameResolution<PT.FQFnName.FQFnName>) ->
      Common.String.write w m
      writeNameResolution (writeFQFnName mode) w nr)
    i.methods
  writeBounds mode w i.bounds
/// The body and expected error determine a test's identity.
/// The name and description are metadata.
let writeTest
  (mode : HashRefMode)
  (w : BinaryWriter)
  (test : PT.PackageTest.PackageTest)
  =
  w.Write(5uy) // tag: test
  writeExpr mode w test.body
  match test.expectedError with
  | None -> w.Write(0uy)
  | Some(PT.ExpectedError.RuntimeError message) ->
    w.Write(1uy)
    Common.String.write w message

/// A secret's key is its identity, and its kind says what its value is; its description is
/// prose.
let writeSecret (w : BinaryWriter) (secret : PT.PackageSecret.PackageSecret) =
  w.Write(6uy) // tag: secret
  Common.Guid.write w secret.key
  match secret.kind with
  | LibExecution.HostSecrets.Text -> ()
  | LibExecution.HostSecrets.Bytes -> w.Write(1uy)
  | LibExecution.HostSecrets.Json -> w.Write(2uy)
