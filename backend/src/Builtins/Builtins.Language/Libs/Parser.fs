module Builtins.Language.Libs.Parser

open System.Text

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts

module VT = LibExecution.ValueType
module Dval = LibExecution.Dval
module PackageRefs = LibExecution.PackageRefs.Type.LanguageTools.Parser
module NR = LibExecution.RuntimeTypes.NameResolution

module Tok = LibParser.Tokenizer
module Lex = LibParser.Lexer
module P = LibParser.Parser
module WT = LibParser.WrittenTypes
module WTRefs = LibExecution.PackageRefs.Type.LanguageTools.WrittenTypes
module WT2PT = LibParser.WrittenTypesToProgramTypes
module PT = LibExecution.ProgramTypes
module PT2RT = LibExecution.ProgramTypesToRuntimeTypes
module PT2DT = LibExecution.ProgramTypesToDarkTypes
module StdlibRefs = LibExecution.PackageRefs.Type.Stdlib
module Exe = LibExecution.Execution


let pointTypeName () = FQTypeName.fqPackage (PackageRefs.point ())
let rangeTypeName () = FQTypeName.fqPackage (PackageRefs.range ())
let diagnosticTypeName () = FQTypeName.fqPackage (PackageRefs.diagnostic ())
let signTypeName () =
  FQTypeName.fqPackage (LibExecution.PackageRefs.Type.LanguageTools.sign ())

/// Converts the range-complete `WrittenTypes` tree the parser produces into the
/// Dark `WrittenTypes.ParsedFile` Dval that the semantic-token highlighter / LSP
/// consume.
module WrittenTypesToDarkTypes =
  let private tn (r : unit -> string) : FQTypeName.FQTypeName =
    FQTypeName.fqPackage (r ())

  let private pointToDT (p : Tok.Pos) : Dval =
    DRecord(
      pointTypeName (),
      pointTypeName (),
      [],
      // `Point` is `{ row: Int64, column: Int64 }` in WrittenTypes
      RecordFields.ofList
        [ "row", Dval.dint64 (int64 p.row); "column", Dval.dint64 (int64 p.column) ]
    )

  let private rangeToDT (r : Tok.TokenRange) : Dval =
    DRecord(
      rangeTypeName (),
      rangeTypeName (),
      [],
      RecordFields.ofList [ "start", pointToDT r.start; "end_", pointToDT r.end_ ]
    )

  // The recurring WrittenTypes "range + string" shape (a name, case label, key, …).
  let private rangedString (r : Tok.TokenRange) (s : string) : Dval =
    DTuple(rangeToDT r, DString s, [])

  let private binaryOperationToDT (b : WT.BinaryOperation) : Dval =
    let t = tn WTRefs.binaryOperation
    let case =
      match b with
      | WT.BinOpAnd -> "BinOpAnd"
      | WT.BinOpOr -> "BinOpOr"
    DEnum(t, t, [], case, [])

  let private infixFnNameToDT (n : WT.InfixFnName) : Dval =
    let t = tn WTRefs.infixFnName
    let case =
      match n with
      | WT.ArithmeticPlus -> "ArithmeticPlus"
      | WT.ArithmeticMinus -> "ArithmeticMinus"
      | WT.ArithmeticMultiply -> "ArithmeticMultiply"
      | WT.ArithmeticDivide -> "ArithmeticDivide"
      | WT.ArithmeticModulo -> "ArithmeticModulo"
      | WT.ArithmeticPower -> "ArithmeticPower"
      | WT.BitwiseAnd -> "BitwiseAnd"
      | WT.BitwiseOr -> "BitwiseOr"
      | WT.BitwiseXor -> "BitwiseXor"
      | WT.ShiftLeft -> "ShiftLeft"
      | WT.ShiftRight -> "ShiftRight"
      | WT.ComparisonGreaterThan -> "ComparisonGreaterThan"
      | WT.ComparisonGreaterThanOrEqual -> "ComparisonGreaterThanOrEqual"
      | WT.ComparisonLessThan -> "ComparisonLessThan"
      | WT.ComparisonLessThanOrEqual -> "ComparisonLessThanOrEqual"
      | WT.ComparisonEquals -> "ComparisonEquals"
      | WT.ComparisonNotEquals -> "ComparisonNotEquals"
    DEnum(t, t, [], case, [])

  let private infixToDT (i : WT.Infix) : Dval =
    let t = tn WTRefs.infix
    match i with
    | WT.InfixFnCall n -> DEnum(t, t, [], "InfixFnCall", [ infixFnNameToDT n ])
    | WT.BinOp b -> DEnum(t, t, [], "BinOp", [ binaryOperationToDT b ])

  let rec private letPatternToDT (p : WT.LetPattern) : Dval =
    let t = tn WTRefs.letPattern
    match p with
    | WT.LPUnit r -> DEnum(t, t, [], "LPUnit", [ rangeToDT r ])
    | WT.LPVariable(r, name) ->
      DEnum(t, t, [], "LPVariable", [ rangeToDT r; DString name ])
    | WT.LPWildcard r -> DEnum(t, t, [], "LPWildcard", [ rangeToDT r ])
    | WT.LPTuple(r, first, comma, second, rest, openP, closeP) ->
      let restVT =
        VT.tuple
          (VT.customType (rangeTypeName ()) [])
          (VT.customType (tn WTRefs.letPattern) [])
          []
      let restDval =
        DList(
          restVT,
          Items(
            rest
            |> List.map (fun (cr, p) -> DTuple(rangeToDT cr, letPatternToDT p, []))
          )
        )
      DEnum(
        t,
        t,
        [],
        "LPTuple",
        [ rangeToDT r
          letPatternToDT first
          rangeToDT comma
          letPatternToDT second
          restDval
          rangeToDT openP
          rangeToDT closeP ]
      )

  let private identifierToDT (refFn : unit -> string) (i : WT.Identifier) : Dval =
    let t = tn refFn
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList [ "range", rangeToDT i.range; "name", DString i.name ]
    )

  // The `modules` path of a qualified name: each module segment paired with the range
  // of its trailing `.`. Shared by the qualified fn/type identifier converters.
  let private modulesToDT (modules : List<WT.Identifier * Tok.TokenRange>) : Dval =
    let modVT =
      VT.tuple
        (VT.customType (tn WTRefs.moduleIdentifier) [])
        (VT.customType (rangeTypeName ()) [])
        []
    DList(
      modVT,
      Items(
        modules
        |> List.map (fun (m, dotR) ->
          DTuple(identifierToDT WTRefs.moduleIdentifier m, rangeToDT dotR, []))
      )
    )

  let rec qualifiedTypeIdentifierToDT (q : WT.QualifiedTypeIdentifier) : Dval =
    DRecord(
      tn WTRefs.qualifiedTypeIdentifier,
      tn WTRefs.qualifiedTypeIdentifier,
      [],
      RecordFields.ofList
        [ "range", rangeToDT q.range
          "modules", modulesToDT q.modules
          "typ", identifierToDT WTRefs.typeIdentifier q.typ
          "typeArgs",
          DList(
            VT.customType (tn WTRefs.typeReference) [],
            Items(List.map typeReferenceToDT q.typeArgs)
          ) ]
    )

  and typeReferenceToDT (t : WT.TypeReference) : Dval =
    let trTN = tn WTRefs.typeReference
    let bTN = tn WTRefs.typeReferenceBuiltin
    let builtin (case : string) (fields : List<Dval>) =
      DEnum(trTN, trTN, [], "Builtin", [ DEnum(bTN, bTN, [], case, fields) ])
    match t with
    | WT.TUnit r -> builtin "TUnit" [ rangeToDT r ]
    | WT.TBool r -> builtin "TBool" [ rangeToDT r ]
    | WT.TInt8 r -> builtin "TInt8" [ rangeToDT r ]
    | WT.TUInt8 r -> builtin "TUInt8" [ rangeToDT r ]
    | WT.TInt16 r -> builtin "TInt16" [ rangeToDT r ]
    | WT.TUInt16 r -> builtin "TUInt16" [ rangeToDT r ]
    | WT.TInt32 r -> builtin "TInt32" [ rangeToDT r ]
    | WT.TUInt32 r -> builtin "TUInt32" [ rangeToDT r ]
    | WT.TInt64 r -> builtin "TInt64" [ rangeToDT r ]
    | WT.TUInt64 r -> builtin "TUInt64" [ rangeToDT r ]
    | WT.TInt128 r -> builtin "TInt128" [ rangeToDT r ]
    | WT.TUInt128 r -> builtin "TUInt128" [ rangeToDT r ]
    | WT.TBigInt r -> builtin "TBigInt" [ rangeToDT r ]
    | WT.TFloat64 r -> builtin "TFloat64" [ rangeToDT r ]
    | WT.TFloat32 r -> builtin "TFloat32" [ rangeToDT r ]
    | WT.TDecimal r -> builtin "TDecimal" [ rangeToDT r ]
    | WT.TChar r -> builtin "TChar" [ rangeToDT r ]
    | WT.TString r -> builtin "TString" [ rangeToDT r ]
    | WT.TDateTime r -> builtin "TDateTime" [ rangeToDT r ]
    | WT.TUuid r -> builtin "TUuid" [ rangeToDT r ]
    | WT.TBytes r -> builtin "TBytes" [ rangeToDT r ]
    | WT.TSecret r -> builtin "TSecret" [ rangeToDT r ]
    | WT.TList(r, kw, openB, inner, closeB) ->
      builtin
        "TList"
        [ rangeToDT r
          rangeToDT kw
          rangeToDT openB
          typeReferenceToDT inner
          rangeToDT closeB ]
    | WT.TDict(r, kw, openB, key, comma, value, closeB) ->
      builtin
        "TDict"
        [ rangeToDT r
          rangeToDT kw
          rangeToDT openB
          typeReferenceToDT key
          rangeToDT comma
          typeReferenceToDT value
          rangeToDT closeB ]
    | WT.TVariable(r, tick, (nameR, nm)) ->
      builtin "TVariable" [ rangeToDT r; rangeToDT tick; rangedString nameR nm ]
    | WT.TTuple(r, first, star1, second, rest, openP, closeP) ->
      let restVT =
        VT.tuple
          (VT.customType (rangeTypeName ()) [])
          (VT.customType (tn WTRefs.typeReference) [])
          []
      let restDval =
        DList(
          restVT,
          Items(
            rest
            |> List.map (fun (sr, t) ->
              DTuple(rangeToDT sr, typeReferenceToDT t, []))
          )
        )
      builtin
        "TTuple"
        [ rangeToDT r
          typeReferenceToDT first
          rangeToDT star1
          typeReferenceToDT second
          restDval
          rangeToDT openP
          rangeToDT closeP ]
    | WT.TFn(r, args, ret) ->
      let argsVT =
        VT.tuple
          (VT.customType (tn WTRefs.typeReference) [])
          (VT.customType (rangeTypeName ()) [])
          []
      let argsDval =
        DList(
          argsVT,
          Items(
            args
            |> List.map (fun (t, arrowR) ->
              DTuple(typeReferenceToDT t, rangeToDT arrowR, []))
          )
        )
      builtin "TFn" [ rangeToDT r; argsDval; typeReferenceToDT ret ]
    | WT.TCustom q ->
      DEnum(trTN, trTN, [], "QualifiedName", [ qualifiedTypeIdentifierToDT q ])

  // Just the name — a fn call's type args live on the surrounding call node (`EApply`
  // and `EPipeFnCall` each carry their own `typeArgs`), not on the identifier.
  and qualifiedFnIdentifierToDT (q : WT.QualifiedFnIdentifier) : Dval =
    DRecord(
      tn WTRefs.qualifiedFnIdentifier,
      tn WTRefs.qualifiedFnIdentifier,
      [],
      RecordFields.ofList
        [ "range", rangeToDT q.range
          "modules", modulesToDT q.modules
          "fn", identifierToDT WTRefs.fnIdentifier q.fn ]
    )

  let private fnParamToDT (p : WT.FnParam) : Dval =
    let pt = tn WTRefs.fnParameter
    match p with
    | WT.FPUnit r ->
      let ut = tn WTRefs.fnUnitParameter
      DEnum(
        pt,
        pt,
        [],
        "Unit",
        [ DRecord(ut, ut, [], RecordFields.ofList [ "range", rangeToDT r ]) ]
      )
    | WT.FPNormal(r, name, typ, lp, colon, rp, description) ->
      let nt = tn WTRefs.fnNormalParameter
      let normal =
        DRecord(
          nt,
          nt,
          [],
          RecordFields.ofList
            [ "range", rangeToDT r
              "name", identifierToDT WTRefs.variableIdentifier name
              "typ", typeReferenceToDT typ
              "description", DString description
              "symbolLeftParen", rangeToDT lp
              "symbolColon", rangeToDT colon
              "symbolRightParen", rangeToDT rp ]
        )
      DEnum(pt, pt, [], "Normal", [ normal ])

  let rec matchPatternToDT (p : WT.MatchPattern) : Dval =
    let t = tn WTRefs.matchPattern
    let rangeKT = KTCustomType(rangeTypeName (), [])
    let mpListVT = VT.customType (tn WTRefs.matchPattern) []
    match p with
    | WT.MPVariable(r, name) ->
      DEnum(t, t, [], "MPVariable", [ rangeToDT r; DString name ])
    | WT.MPBigInt(r, (ipR, v)) ->
      DEnum(
        t,
        t,
        [],
        "MPBigInt",
        [ rangeToDT r; DTuple(rangeToDT ipR, DBigInt(DarkBigInt.ofBigInt v), []) ]
      )
    | WT.MPInt64(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "MPInt64",
        [ rangeToDT r; DTuple(rangeToDT ipR, DInt64 v, []); rangeToDT sufR ]
      )
    | WT.MPInt32(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "MPInt32",
        [ rangeToDT r; DTuple(rangeToDT ipR, DInt32 v, []); rangeToDT sufR ]
      )
    | WT.MPInt8(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "MPInt8",
        [ rangeToDT r; DTuple(rangeToDT ipR, DInt8 v, []); rangeToDT sufR ]
      )
    | WT.MPUInt8(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "MPUInt8",
        [ rangeToDT r; DTuple(rangeToDT ipR, DUInt8 v, []); rangeToDT sufR ]
      )
    | WT.MPInt16(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "MPInt16",
        [ rangeToDT r; DTuple(rangeToDT ipR, DInt16 v, []); rangeToDT sufR ]
      )
    | WT.MPUInt16(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "MPUInt16",
        [ rangeToDT r; DTuple(rangeToDT ipR, DUInt16 v, []); rangeToDT sufR ]
      )
    | WT.MPUInt32(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "MPUInt32",
        [ rangeToDT r; DTuple(rangeToDT ipR, DUInt32 v, []); rangeToDT sufR ]
      )
    | WT.MPUInt64(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "MPUInt64",
        [ rangeToDT r; DTuple(rangeToDT ipR, DUInt64 v, []); rangeToDT sufR ]
      )
    | WT.MPInt128(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "MPInt128",
        [ rangeToDT r; DTuple(rangeToDT ipR, DInt128 v, []); rangeToDT sufR ]
      )
    | WT.MPUInt128(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "MPUInt128",
        [ rangeToDT r; DTuple(rangeToDT ipR, DUInt128 v, []); rangeToDT sufR ]
      )
    | WT.MPFloat64(r, neg, whole, frac) ->
      let st = signTypeName ()
      let signDval = DEnum(st, st, [], (if neg then "Negative" else "Positive"), [])
      DEnum(
        t,
        t,
        [],
        "MPFloat64",
        [ rangeToDT r; signDval; DString whole; DString frac ]
      )
    | WT.MPFloat64Suffixed(r, neg, whole, frac) ->
      let st = signTypeName ()
      let signDval = DEnum(st, st, [], (if neg then "Negative" else "Positive"), [])
      DEnum(
        t,
        t,
        [],
        "MPFloat64Suffixed",
        [ rangeToDT r; signDval; DString whole; DString frac ]
      )
    | WT.MPFloat32(r, neg, whole, frac) ->
      let st = signTypeName ()
      let signDval = DEnum(st, st, [], (if neg then "Negative" else "Positive"), [])
      DEnum(
        t,
        t,
        [],
        "MPFloat32",
        [ rangeToDT r; signDval; DString whole; DString frac ]
      )
    | WT.MPDecimal(r, d) -> DEnum(t, t, [], "MPDecimal", [ rangeToDT r; DDecimal d ])
    | WT.MPBool(r, b) -> DEnum(t, t, [], "MPBool", [ rangeToDT r; DBool b ])
    | WT.MPUnit r -> DEnum(t, t, [], "MPUnit", [ rangeToDT r ])
    | WT.MPString(r, contents, openQ, closeQ) ->
      let contentsKT = KTTuple(VT.customType (rangeTypeName ()) [], VT.string, [])
      let contentsDval =
        match contents with
        | Some(cr, cs) -> Dval.optionSome contentsKT (rangedString cr cs)
        | None -> Dval.optionNone contentsKT
      DEnum(
        t,
        t,
        [],
        "MPString",
        [ rangeToDT r; contentsDval; rangeToDT openQ; rangeToDT closeQ ]
      )
    | WT.MPChar(r, contents, openQ, closeQ) ->
      let contentsKT = KTTuple(VT.customType (rangeTypeName ()) [], VT.string, [])
      let contentsDval =
        match contents with
        | Some(cr, cs) -> Dval.optionSome contentsKT (rangedString cr cs)
        | None -> Dval.optionNone contentsKT
      DEnum(
        t,
        t,
        [],
        "MPChar",
        [ rangeToDT r; contentsDval; rangeToDT openQ; rangeToDT closeQ ]
      )
    | WT.MPEnum(r, _, (caseNameR, caseName), fieldPats) ->
      DEnum(
        t,
        t,
        [],
        "MPEnum",
        [ rangeToDT r
          rangedString caseNameR caseName
          DList(mpListVT, Items(List.map matchPatternToDT fieldPats)) ]
      )
    | WT.MPTuple(r, first, comma, second, rest, openP, closeP) ->
      let restVT = VT.tuple (VT.customType (rangeTypeName ()) []) mpListVT []
      let restDval =
        DList(
          restVT,
          Items(
            rest
            |> List.map (fun (cr, p) -> DTuple(rangeToDT cr, matchPatternToDT p, []))
          )
        )
      DEnum(
        t,
        t,
        [],
        "MPTuple",
        [ rangeToDT r
          matchPatternToDT first
          rangeToDT comma
          matchPatternToDT second
          restDval
          rangeToDT openP
          rangeToDT closeP ]
      )
    | WT.MPList(r, contents, openB, closeB) ->
      let elemVT = VT.tuple mpListVT VT.unknownTODO []
      let contentsDval =
        DList(
          elemVT,
          Items(
            contents
            |> List.map (fun (p, sep) ->
              let sepDval =
                match sep with
                | Some sr -> Dval.optionSome rangeKT (rangeToDT sr)
                | None -> Dval.optionNone rangeKT
              DTuple(matchPatternToDT p, sepDval, []))
          )
        )
      DEnum(
        t,
        t,
        [],
        "MPList",
        [ rangeToDT r; contentsDval; rangeToDT openB; rangeToDT closeB ]
      )
    | WT.MPListCons(r, head, tail, consR) ->
      DEnum(
        t,
        t,
        [],
        "MPListCons",
        [ rangeToDT r
          matchPatternToDT head
          matchPatternToDT tail
          rangeToDT consR ]
      )
    | WT.MPOr(r, pats) ->
      DEnum(
        t,
        t,
        [],
        "MPOr",
        [ rangeToDT r; DList(mpListVT, Items(List.map matchPatternToDT pats)) ]
      )
    | WT.MPAs(r, inner, asR, (nameR, name)) ->
      DEnum(
        t,
        t,
        [],
        "MPAs",
        [ rangeToDT r
          matchPatternToDT inner
          rangeToDT asR
          rangedString nameR name ]
      )
    | WT.MPRecord(r, fields, openB, closeB) ->
      let rangeVT = VT.customType (rangeTypeName ()) []
      let valueKT = KTTuple(rangeVT, mpListVT, [])
      let fieldsDval =
        DList(
          VT.tuple (VT.tuple rangeVT VT.string []) VT.unknownTODO [],
          Items(
            fields
            |> List.map (fun ((nameR, name), value) ->
              let valueDval =
                match value with
                | Some(eqR, p) ->
                  Dval.optionSome
                    valueKT
                    (DTuple(rangeToDT eqR, matchPatternToDT p, []))
                | None -> Dval.optionNone valueKT
              DTuple(rangedString nameR name, valueDval, []))
          )
        )
      DEnum(
        t,
        t,
        [],
        "MPRecord",
        [ rangeToDT r; fieldsDval; rangeToDT openB; rangeToDT closeB ]
      )
    | WT.MPError r -> DEnum(t, t, [], "MPError", [ rangeToDT r ])

  let rec exprToDT (e : WT.Expr) : Dval =
    let t = tn WTRefs.expr
    match e with
    | WT.EBool(r, b) -> DEnum(t, t, [], "EBool", [ rangeToDT r; DBool b ])
    | WT.EBigInt(r, (ipR, v)) ->
      DEnum(
        t,
        t,
        [],
        "EBigInt",
        [ rangeToDT r; DTuple(rangeToDT ipR, DBigInt(DarkBigInt.ofBigInt v), []) ]
      )
    | WT.EInt64(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "EInt64",
        [ rangeToDT r; DTuple(rangeToDT ipR, DInt64 v, []); rangeToDT sufR ]
      )
    | WT.EInt8(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "EInt8",
        [ rangeToDT r; DTuple(rangeToDT ipR, DInt8 v, []); rangeToDT sufR ]
      )
    | WT.EUInt8(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "EUInt8",
        [ rangeToDT r; DTuple(rangeToDT ipR, DUInt8 v, []); rangeToDT sufR ]
      )
    | WT.EInt16(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "EInt16",
        [ rangeToDT r; DTuple(rangeToDT ipR, DInt16 v, []); rangeToDT sufR ]
      )
    | WT.EUInt16(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "EUInt16",
        [ rangeToDT r; DTuple(rangeToDT ipR, DUInt16 v, []); rangeToDT sufR ]
      )
    | WT.EInt32(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "EInt32",
        [ rangeToDT r; DTuple(rangeToDT ipR, DInt32 v, []); rangeToDT sufR ]
      )
    | WT.EUInt32(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "EUInt32",
        [ rangeToDT r; DTuple(rangeToDT ipR, DUInt32 v, []); rangeToDT sufR ]
      )
    | WT.EUInt64(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "EUInt64",
        [ rangeToDT r; DTuple(rangeToDT ipR, DUInt64 v, []); rangeToDT sufR ]
      )
    | WT.EInt128(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "EInt128",
        [ rangeToDT r; DTuple(rangeToDT ipR, DInt128 v, []); rangeToDT sufR ]
      )
    | WT.EUInt128(r, (ipR, v), sufR) ->
      DEnum(
        t,
        t,
        [],
        "EUInt128",
        [ rangeToDT r; DTuple(rangeToDT ipR, DUInt128 v, []); rangeToDT sufR ]
      )
    | WT.EFloat64(r, neg, whole, frac) ->
      let st = signTypeName ()
      let signDval = DEnum(st, st, [], (if neg then "Negative" else "Positive"), [])
      DEnum(
        t,
        t,
        [],
        "EFloat64",
        [ rangeToDT r; signDval; DString whole; DString frac ]
      )
    | WT.EFloat64Suffixed(r, neg, whole, frac) ->
      let st = signTypeName ()
      let signDval = DEnum(st, st, [], (if neg then "Negative" else "Positive"), [])
      DEnum(
        t,
        t,
        [],
        "EFloat64Suffixed",
        [ rangeToDT r; signDval; DString whole; DString frac ]
      )
    | WT.EFloat32(r, neg, whole, frac) ->
      let st = signTypeName ()
      let signDval = DEnum(st, st, [], (if neg then "Negative" else "Positive"), [])
      DEnum(
        t,
        t,
        [],
        "EFloat32",
        [ rangeToDT r; signDval; DString whole; DString frac ]
      )
    | WT.EDecimal(r, d) -> DEnum(t, t, [], "EDecimal", [ rangeToDT r; DDecimal d ])
    | WT.EChar(r, contents, openQ, closeQ) ->
      let contentsKT = KTTuple(VT.customType (rangeTypeName ()) [], VT.string, [])
      let contentsDval =
        match contents with
        | Some(cr, cs) -> Dval.optionSome contentsKT (rangedString cr cs)
        | None -> Dval.optionNone contentsKT
      DEnum(
        t,
        t,
        [],
        "EChar",
        [ rangeToDT r; contentsDval; rangeToDT openQ; rangeToDT closeQ ]
      )
    | WT.EVariable(r, name) ->
      DEnum(t, t, [], "EVariable", [ rangeToDT r; DString name ])
    | WT.EInfix(r, (opR, op), l, rt) ->
      DEnum(
        t,
        t,
        [],
        "EInfix",
        [ rangeToDT r
          DTuple(rangeToDT opR, infixToDT op, [])
          exprToDT l
          exprToDT rt ]
      )
    | WT.ELet(r, pat, typ, value, body, kwLet, symEq) ->
      DEnum(
        t,
        t,
        [],
        "ELet",
        [ rangeToDT r
          letPatternToDT pat
          Dval.option
            (KTCustomType(tn WTRefs.typeReference, []))
            (typ |> Option.map typeReferenceToDT)
          exprToDT value
          exprToDT body
          rangeToDT kwLet
          rangeToDT symEq ]
      )
    | WT.EUnit r -> DEnum(t, t, [], "EUnit", [ rangeToDT r ])
    | WT.ERecordFieldAccess(r, e, (fR, field), dot) ->
      DEnum(
        t,
        t,
        [],
        "ERecordFieldAccess",
        [ rangeToDT r; exprToDT e; rangedString fR field; rangeToDT dot ]
      )
    | WT.EIf(r, cond, thenE, elseE, kwIf, kwThen, kwElse) ->
      DEnum(
        t,
        t,
        [],
        "EIf",
        [ rangeToDT r
          exprToDT cond
          exprToDT thenE
          optionExprToDT elseE
          rangeToDT kwIf
          rangeToDT kwThen
          optionRangeToDT kwElse ]
      )
    | WT.EList(r, contents, openB, closeB) ->
      let elemVT = VT.tuple (VT.customType (tn WTRefs.expr) []) VT.unknownTODO []
      let contentsDval =
        DList(
          elemVT,
          Items(
            contents
            |> List.map (fun (e, sep) -> DTuple(exprToDT e, optionRangeToDT sep, []))
          )
        )
      DEnum(
        t,
        t,
        [],
        "EList",
        [ rangeToDT r; contentsDval; rangeToDT openB; rangeToDT closeB ]
      )
    | WT.ETuple(r, first, comma, second, rest, openP, closeP) ->
      let restVT =
        VT.tuple
          (VT.customType (rangeTypeName ()) [])
          (VT.customType (tn WTRefs.expr) [])
          []
      let restDval =
        DList(
          restVT,
          Items(
            rest |> List.map (fun (cr, e) -> DTuple(rangeToDT cr, exprToDT e, []))
          )
        )
      DEnum(
        t,
        t,
        [],
        "ETuple",
        [ rangeToDT r
          exprToDT first
          rangeToDT comma
          exprToDT second
          restDval
          rangeToDT openP
          rangeToDT closeP ]
      )
    | WT.ELambda(r, pats, body, kwFun, arrow) ->
      DEnum(
        t,
        t,
        [],
        "ELambda",
        [ rangeToDT r
          DList(
            VT.customType (tn WTRefs.letPattern) [],
            Items(List.map letPatternToDT pats)
          )
          exprToDT body
          rangeToDT kwFun
          rangeToDT arrow ]
      )
    | WT.ERecord(r, typeName, fields, openB, closeB) ->
      let fieldVT =
        VT.tuple
          (VT.customType (rangeTypeName ()) [])
          VT.unknownTODO
          [ VT.unknownTODO ]
      let fieldsDval =
        DList(
          fieldVT,
          Items(
            fields
            |> List.map (fun (fr, (nr, fname), value) ->
              DTuple(rangeToDT fr, rangedString nr fname, [ exprToDT value ]))
          )
        )
      DEnum(
        t,
        t,
        [],
        "ERecord",
        [ rangeToDT r
          qualifiedTypeIdentifierToDT typeName
          fieldsDval
          rangeToDT openB
          rangeToDT closeB ]
      )
    | WT.EDict(r, contents, keywordDict, openB, closeB) ->
      let entryVT =
        VT.tuple
          (VT.customType (rangeTypeName ()) [])
          VT.unknownTODO
          [ VT.customType (rangeTypeName ()) []; VT.unknownTODO ]
      let contentsDval =
        DList(
          entryVT,
          Items(
            contents
            |> List.map (fun (er, key, colonR, value) ->
              DTuple(
                rangeToDT er,
                exprToDT key,
                [ rangeToDT colonR; exprToDT value ]
              ))
          )
        )
      DEnum(
        t,
        t,
        [],
        "EDict",
        [ rangeToDT r
          contentsDval
          rangeToDT keywordDict
          rangeToDT openB
          rangeToDT closeB ]
      )
    | WT.ERecordUpdate(r, record, updates, openB, closeB, kwWith) ->
      let updVT =
        VT.tuple
          (VT.tuple (VT.customType (rangeTypeName ()) []) VT.string [])
          (VT.customType (rangeTypeName ()) [])
          [ VT.customType (tn WTRefs.expr) [] ]
      let updatesDval =
        DList(
          updVT,
          Items(
            updates
            |> List.map (fun ((nr, fname), eqR, value) ->
              DTuple(rangedString nr fname, rangeToDT eqR, [ exprToDT value ]))
          )
        )
      DEnum(
        t,
        t,
        [],
        "ERecordUpdate",
        [ rangeToDT r
          exprToDT record
          updatesDval
          rangeToDT openB
          rangeToDT closeB
          rangeToDT kwWith ]
      )
    | WT.EEnum(r, typeName, (caseNameR, caseName), fields, symbolDot) ->
      DEnum(
        t,
        t,
        [],
        "EEnum",
        [ rangeToDT r
          qualifiedTypeIdentifierToDT typeName
          rangedString caseNameR caseName
          DList(VT.customType (tn WTRefs.expr) [], Items(List.map exprToDT fields))
          rangeToDT symbolDot ]
      )
    | WT.EMatch(r, expr, cases, kwMatch, kwWith) ->
      DEnum(
        t,
        t,
        [],
        "EMatch",
        [ rangeToDT r
          exprToDT expr
          DList(
            VT.customType (tn WTRefs.matchCase) [],
            Items(List.map matchCaseToDT cases)
          )
          rangeToDT kwMatch
          rangeToDT kwWith ]
      )
    | WT.EPipe(r, expr, pipeExprs) ->
      let pipeExprVT =
        VT.tuple
          (VT.customType (rangeTypeName ()) [])
          (VT.customType (tn WTRefs.pipeExpr) [])
          []
      let pipeExprsDval =
        DList(
          pipeExprVT,
          Items(
            pipeExprs
            |> List.map (fun (pr, pe) -> DTuple(rangeToDT pr, pipeExprToDT pe, []))
          )
        )
      DEnum(t, t, [], "EPipe", [ rangeToDT r; exprToDT expr; pipeExprsDval ])
    | WT.EUnwrap(r, operand, question) ->
      DEnum(
        t,
        t,
        [],
        "EUnwrap",
        [ rangeToDT r; exprToDT operand; rangeToDT question ]
      )
    | WT.EStatement(r, first, next) ->
      DEnum(t, t, [], "EStatement", [ rangeToDT r; exprToDT first; exprToDT next ])
    | WT.EFnName(r, q) ->
      DEnum(t, t, [], "EFnName", [ rangeToDT r; qualifiedFnIdentifierToDT q ])
    | WT.EApply(r, lhs, typeArgs, args) ->
      // Args as written. A type-args-only `f<T>` has none: the lowering makes it the fn as
      // a value, specialised to the type args, or seeds the unit arg when it is no fn.
      let argsDval = args |> List.map exprToDT
      DEnum(
        t,
        t,
        [],
        "EApply",
        [ rangeToDT r
          exprToDT lhs
          DList(
            VT.customType (tn WTRefs.typeReference) [],
            Items(List.map typeReferenceToDT typeArgs)
          )
          DList(VT.customType (tn WTRefs.expr) [], Items(argsDval)) ]
      )
    | WT.EString(r, dollar, contents, openQ, closeQ) ->
      let dollarDval = optionRangeToDT dollar
      DEnum(
        t,
        t,
        [],
        "EString",
        [ rangeToDT r
          dollarDval
          DList(
            VT.customType (tn WTRefs.stringSegment) [],
            Items(List.map stringSegmentToDT contents)
          )
          rangeToDT openQ
          rangeToDT closeQ ]
      )
    | WT.EError r -> DEnum(t, t, [], "EError", [ rangeToDT r ])

  and stringSegmentToDT (s : WT.StringSegment) : Dval =
    let t = tn WTRefs.stringSegment
    match s with
    | WT.StringText(r, text) ->
      DEnum(t, t, [], "StringText", [ rangeToDT r; DString text ])
    | WT.StringInterpolation(r, e, ob, cb) ->
      DEnum(
        t,
        t,
        [],
        "StringInterpolation",
        [ rangeToDT r; exprToDT e; rangeToDT ob; rangeToDT cb ]
      )

  and optionRangeToDT (o : Option<Tok.TokenRange>) : Dval =
    let kt = KTCustomType(rangeTypeName (), [])
    match o with
    | Some r -> Dval.optionSome kt (rangeToDT r)
    | None -> Dval.optionNone kt

  and optionExprToDT (o : Option<WT.Expr>) : Dval =
    let kt = KTCustomType(tn WTRefs.expr, [])
    match o with
    | Some e -> Dval.optionSome kt (exprToDT e)
    | None -> Dval.optionNone kt

  and pipeExprToDT (pe : WT.PipeExpr) : Dval =
    let t = tn WTRefs.pipeExpr
    let exprListVT = VT.customType (tn WTRefs.expr) []
    match pe with
    | WT.EPipeFnCall(r, q, typeArgs, args) ->
      let typeRefVT = VT.customType (tn WTRefs.typeReference) []
      DEnum(
        t,
        t,
        [],
        "EPipeFnCall",
        [ rangeToDT r
          qualifiedFnIdentifierToDT q
          DList(typeRefVT, Items(List.map typeReferenceToDT typeArgs))
          DList(exprListVT, Items(List.map exprToDT args)) ]
      )
    | WT.EPipeVariableOrFnCall(r, name) ->
      DEnum(t, t, [], "EPipeVariableOrFnCall", [ rangeToDT r; DString name ])
    | WT.EPipeInfix(r, (opR, op), right) ->
      DEnum(
        t,
        t,
        [],
        "EPipeInfix",
        [ rangeToDT r; DTuple(rangeToDT opR, infixToDT op, []); exprToDT right ]
      )
    | WT.EPipeLambda(r, pats, body, kf, ar) ->
      DEnum(
        t,
        t,
        [],
        "EPipeLambda",
        [ rangeToDT r
          DList(
            VT.customType (tn WTRefs.letPattern) [],
            Items(List.map letPatternToDT pats)
          )
          exprToDT body
          rangeToDT kf
          rangeToDT ar ]
      )
    | WT.EPipeEnum(r, tname, (caseNameR, caseName), fields, dot) ->
      DEnum(
        t,
        t,
        [],
        "EPipeEnum",
        [ rangeToDT r
          qualifiedTypeIdentifierToDT tname
          rangedString caseNameR caseName
          DList(exprListVT, Items(List.map exprToDT fields))
          rangeToDT dot ]
      )

  and matchCaseToDT (c : WT.MatchCase) : Dval =
    let t = tn WTRefs.matchCase
    // pat: (Range * MatchPattern * Range) = (| range, pattern, -> range)
    let patDval =
      DTuple(
        rangeToDT c.barRange,
        matchPatternToDT c.pat,
        [ rangeToDT c.arrowRange ]
      )
    let whenKT =
      KTTuple(
        VT.customType (rangeTypeName ()) [],
        VT.customType (tn WTRefs.expr) [],
        []
      )
    let whenDval =
      match c.whenCondition with
      | Some(wr, g) -> Dval.optionSome whenKT (DTuple(rangeToDT wr, exprToDT g, []))
      | None -> Dval.optionNone whenKT
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "pat", patDval; "whenCondition", whenDval; "rhs", exprToDT c.rhs ]
    )

  // A list of names with their source ranges, `List<(Range * String)>` in the
  // WT shape: `<'a, 'b>` type params and the `:{Http, …}` effect row.
  let private rangedNamesVT () : ValueType =
    VT.tuple (VT.customType (rangeTypeName ()) []) VT.string []

  let private rangedNamesToDT (names : List<string * Tok.TokenRange>) : Dval =
    DList(
      rangedNamesVT (),
      Items(names |> List.map (fun (name, r) -> rangedString r name))
    )

  let private boundToDT (b : WT.TypeParamBound) : Dval =
    let t = tn WTRefs.typeParamBound
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "range", rangeToDT b.range
          "param", DString b.param
          "trait_", qualifiedTypeIdentifierToDT b.trait_
          "symbolColon", rangeToDT b.symbolColon ]
    )

  let private boundsToDT (bs : List<WT.TypeParamBound>) : Dval =
    DList(VT.customType (tn WTRefs.typeParamBound) [], Items(List.map boundToDT bs))

  let private fnDeclToDT (f : WT.FnDecl) : Dval =
    let t = tn WTRefs.fnDeclaration
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "range", rangeToDT f.range
          "name", identifierToDT WTRefs.fnIdentifier f.name
          "typeParams", rangedNamesToDT f.typeParams
          "bounds", boundsToDT f.bounds
          "parameters",
          DList(
            VT.customType (tn WTRefs.fnParameter) [],
            Items(List.map fnParamToDT f.parameters)
          )
          "effects",
          f.effects
          |> Option.map (List.map (fun id -> id.name, id.range) >> rangedNamesToDT)
          |> Dval.option (KTList(rangedNamesVT ()))
          "returnType", typeReferenceToDT f.returnType
          "body", exprToDT f.body
          "description", DString f.description
          "keywordLet", rangeToDT f.keywordLet
          "symbolColon", rangeToDT f.symbolColon
          "symbolEquals", rangeToDT f.symbolEquals ]
    )

  let private traitMethodToDT (m : WT.TraitMethodDecl) : Dval =
    let t = tn WTRefs.traitMethod
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "range", rangeToDT m.range
          "name", identifierToDT WTRefs.fnIdentifier m.name
          "typeParams", rangedNamesToDT m.typeParams
          "bounds", boundsToDT m.bounds
          "parameters",
          DList(
            VT.customType (tn WTRefs.fnParameter) [],
            Items(List.map fnParamToDT m.parameters)
          )
          "effects",
          m.effects
          |> Option.map (List.map (fun id -> id.name, id.range) >> rangedNamesToDT)
          |> Dval.option (KTList(rangedNamesVT ()))
          "returnType", typeReferenceToDT m.returnType
          "description", DString m.description
          "keywordLet", rangeToDT m.keywordLet
          "symbolColon", rangeToDT m.symbolColon ]
    )

  let private traitDeclToDT (tr : WT.TraitDecl) : Dval =
    let t = tn WTRefs.traitDeclaration
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "range", rangeToDT tr.range
          "name", identifierToDT WTRefs.typeIdentifier tr.name
          "typeParams", rangedNamesToDT tr.typeParams
          "bounds", boundsToDT tr.bounds
          "methods",
          DList(
            VT.customType (tn WTRefs.traitMethod) [],
            Items(List.map traitMethodToDT tr.methods)
          )
          "description", DString tr.description
          "keywordTrait", rangeToDT tr.keywordTrait
          "symbolEquals", rangeToDT tr.symbolEquals ]
    )

  let private valueDeclToDT (v : WT.ValueDecl) : Dval =
    let t = tn WTRefs.valueDeclaration
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "range", rangeToDT v.range
          "name", identifierToDT WTRefs.valueIdentifier v.name
          "typ",
          v.typ
          |> Option.map typeReferenceToDT
          |> Dval.option (KTCustomType(tn WTRefs.typeReference, []))
          "body", exprToDT v.body
          "description", DString v.description
          "keywordVal", rangeToDT v.keywordVal
          "symbolEquals", rangeToDT v.symbolEquals ]
    )

  let private implDeclToDT (impl : WT.ImplDecl) : Dval =
    let t = tn WTRefs.implDeclaration
    let memberT = tn WTRefs.implMember
    let members =
      impl.members
      |> List.map (fun m ->
        match m with
        | WT.IMethod fn -> DEnum(memberT, memberT, [], "Method", [ fnDeclToDT fn ])
        | WT.IAlias a -> DEnum(memberT, memberT, [], "Alias", [ valueDeclToDT a ]))
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "range", rangeToDT impl.range
          "typeParams", rangedNamesToDT impl.typeParams
          "bounds", boundsToDT impl.bounds
          "trait_", qualifiedTypeIdentifierToDT impl.trait_
          "forType", typeReferenceToDT impl.forType
          "members", DList(VT.customType memberT [], Items(members))
          "description", DString impl.description
          "keywordImpl", rangeToDT impl.keywordImpl
          "keywordFor", rangeToDT impl.keywordFor
          "symbolEquals", rangeToDT impl.symbolEquals ]
    )

  let private testDeclToDT (test : WT.TestDecl) : Dval =
    let t = tn WTRefs.testDeclaration
    let errorType = tn WTRefs.testExpectedError
    let errorToDT (expected : WT.ExpectedError) : Dval =
      match expected with
      | WT.RuntimeError message ->
        DEnum(errorType, errorType, [], "RuntimeError", [ DString message ])
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "range", rangeToDT test.range
          "name", identifierToDT WTRefs.valueIdentifier test.name
          "body", exprToDT test.body
          "expectedError",
          (let contentsKT =
            KTTuple(
              VT.customType (rangeTypeName ()) [],
              VT.customType errorType [],
              []
            )
           match test.expectedError with
           | Some(range, expected) ->
             Dval.optionSome
               contentsKT
               (DTuple(rangeToDT range, errorToDT expected, []))
           | None -> Dval.optionNone contentsKT)
          "description", DString test.description
          "keywordTest", rangeToDT test.keywordTest
          "errorKindRange",
          (let rangeKT = KTCustomType(rangeTypeName (), [])
           match test.errorKindRange with
           | Some range -> Dval.optionSome rangeKT (rangeToDT range)
           | None -> Dval.optionNone rangeKT)
          "symbolOutcome",
          (let rangeKT = KTCustomType(rangeTypeName (), [])
           match test.symbolOutcome with
           | Some range -> Dval.optionSome rangeKT (rangeToDT range)
           | None -> Dval.optionNone rangeKT)
          "symbolEquals", rangeToDT test.symbolEquals ]
    )

  let private secretDeclToDT (secret : WT.SecretDecl) : Dval =
    let t = tn WTRefs.secretDeclaration
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "range", rangeToDT secret.range
          "name", identifierToDT WTRefs.valueIdentifier secret.name
          "kind",
          (match secret.kind with
           | Some k ->
             Dval.optionSome
               (KTCustomType(tn WTRefs.typeIdentifier, []))
               (identifierToDT WTRefs.typeIdentifier k)
           | None -> Dval.optionNone (KTCustomType(tn WTRefs.typeIdentifier, [])))
          "description", DString secret.description
          "keywordSecret", rangeToDT secret.keywordSecret ]
    )

  let private recordFieldToDT (f : WT.RecordFieldSyntax) : Dval =
    let t = tn WTRefs.typeDeclRecordField
    let (nr, nm) = f.name
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "range", rangeToDT f.range
          "name", rangedString nr nm
          "typ", typeReferenceToDT f.typ
          "description", DString f.description
          "symbolColon", rangeToDT f.symbolColon ]
    )

  let private enumFieldToDT (f : WT.EnumFieldSyntax) : Dval =
    let t = tn WTRefs.typeDeclEnumField
    let labelKT = KTTuple(VT.customType (rangeTypeName ()) [], VT.string, [])
    let labelDval =
      match f.label with
      | Some(lr, ln) -> Dval.optionSome labelKT (rangedString lr ln)
      | None -> Dval.optionNone labelKT
    let colonDval = optionRangeToDT f.symbolColon
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "range", rangeToDT f.range
          "typ", typeReferenceToDT f.typ
          "label", labelDval
          "description", DString f.description
          "symbolColon", colonDval ]
    )

  let private enumCaseToDT (c : WT.EnumCaseSyntax) : Dval =
    let t = tn WTRefs.typeDeclEnumCase
    let (nr, nm) = c.name
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "range", rangeToDT c.range
          "name", rangedString nr nm
          "fields",
          DList(
            VT.customType (tn WTRefs.typeDeclEnumField) [],
            Items(List.map enumFieldToDT c.fields)
          )
          "description", DString c.description ]
    )

  let private definitionToDT (d : WT.TypeDefinition) : Dval =
    let t = tn WTRefs.typeDeclDefinition
    match d with
    | WT.TDAlias tr -> DEnum(t, t, [], "Alias", [ typeReferenceToDT tr ])
    | WT.TDRecord fields ->
      let elemVT =
        VT.tuple (VT.customType (tn WTRefs.typeDeclRecordField) []) VT.unknownTODO []
      let fieldsDval =
        DList(
          elemVT,
          Items(
            fields
            |> List.map (fun (f, sep) ->
              DTuple(recordFieldToDT f, optionRangeToDT sep, []))
          )
        )
      DEnum(t, t, [], "Record", [ fieldsDval ])
    | WT.TDEnum cases ->
      let elemVT =
        VT.tuple
          (VT.customType (rangeTypeName ()) [])
          (VT.customType (tn WTRefs.typeDeclEnumCase) [])
          []
      let casesDval =
        DList(
          elemVT,
          Items(
            cases
            |> List.map (fun (br, c) -> DTuple(rangeToDT br, enumCaseToDT c, []))
          )
        )
      DEnum(t, t, [], "Enum", [ casesDval ])

  let private typeDeclToDT (td : WT.TypeDecl) : Dval =
    let t = tn WTRefs.typeDeclaration
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "range", rangeToDT td.range
          "name", identifierToDT WTRefs.typeIdentifier td.name
          "typeParams", rangedNamesToDT td.typeParams
          "bounds", boundsToDT td.bounds
          "definition", definitionToDT td.definition
          "description", DString td.description
          "keywordType", rangeToDT td.keywordType
          "symbolEquals", rangeToDT td.symbolEquals ]
    )

  // A module's declarations serialize as `ModuleDeclaration.Declaration` (nested
  // modules become `SubModule`); mutually recursive with `moduleDeclToDT`.
  let rec private moduleDeclToDT (path : List<string>) (m : WT.ModuleDecl) : Dval =
    let t = tn WTRefs.moduleDeclaration
    let (nameRange, nameStr) = m.name
    let innerPath = path @ WT.moduleNameParts m
    DRecord(
      t,
      t,
      [],
      RecordFields.ofList
        [ "range", rangeToDT m.range
          "name", rangedString nameRange nameStr
          "declarations",
          DList(
            VT.customType (tn WTRefs.moduleDeclarationDeclaration) [],
            Items(m.declarations |> List.collect (moduleItemsToDT innerPath))
          )
          "keywordModule", rangeToDT m.keywordModule ]
    )

  /// One WT declaration becomes zero or more module-declaration Dvals.
  ///
  /// `collect` rather than `map` because a test assertion carries two expressions and the Dark type holds one
  /// declaration per entry, so it expands to two.
  ///
  /// Every case is handled, including the test-mode ones. They are not test-only in practice: a
  /// `module Darklang.X` header wraps the rest of the file into a DModule, which is the shape of every
  /// package file on disk, and a test assertion is spelled `actual = expected`, indistinguishable from
  /// an assignment until post-parse validation. So a typo of that shape in an ordinary file reaches
  /// here. Whole-document callers (the LSP, the highlighter) hit both; the authoring editor does not,
  /// because it strips the module line first.
  and private moduleItemsToDT
    (path : List<string>)
    (d : WT.Declaration)
    : List<Dval> =
    let t = tn WTRefs.moduleDeclarationDeclaration
    let expr (e : WT.Expr) = DEnum(t, t, [], "Expr", [ exprToDT e ])
    match d with
    | WT.DFunction f -> [ DEnum(t, t, [], "Function", [ fnDeclToDT f ]) ]
    | WT.DValue v -> [ DEnum(t, t, [], "Value", [ valueDeclToDT v ]) ]
    | WT.DType td -> [ DEnum(t, t, [], "Type", [ typeDeclToDT td ]) ]
    | WT.DTrait tr -> [ DEnum(t, t, [], "Trait", [ traitDeclToDT tr ]) ]
    | WT.DImpl impl -> [ DEnum(t, t, [], "Impl", [ implDeclToDT impl ]) ]
    | WT.DModule m -> [ DEnum(t, t, [], "SubModule", [ moduleDeclToDT path m ]) ]
    | WT.DExpr e -> [ expr e ]
    | WT.DTest test -> [ DEnum(t, t, [], "Test", [ testDeclToDT test ]) ]
    | WT.DSecret s -> [ DEnum(t, t, [], "Secret", [ secretDeclToDT s ]) ]
    // Both sides of the assertion, so the highlighter still colours the whole line.
    | WT.DAssertion t ->
      match t.expected with
      | WT.TEExpr e -> [ expr t.actual; expr e ]
      | WT.TEError _ -> [ expr t.actual ]

  /// A declaration the `SourceFileDeclaration` DT has a case for, or None.
  ///
  /// `DExpr` / `DAssertion` have no case; returning None DROPS them rather
  /// than raising: this feeds the highlighter and LSP, which are best-effort -- an
  /// uncoloured span beats an internal exception.
  let private sourceFileDeclarationToDT (d : WT.Declaration) : Option<Dval> =
    let t = tn WTRefs.sourceFileDeclaration
    match d with
    | WT.DFunction f -> Some(DEnum(t, t, [], "Function", [ fnDeclToDT f ]))
    | WT.DValue v -> Some(DEnum(t, t, [], "Value", [ valueDeclToDT v ]))
    | WT.DModule m -> Some(DEnum(t, t, [], "Module", [ moduleDeclToDT [] m ]))
    | WT.DType td -> Some(DEnum(t, t, [], "Type", [ typeDeclToDT td ]))
    | WT.DTrait tr -> Some(DEnum(t, t, [], "Trait", [ traitDeclToDT tr ]))
    | WT.DImpl impl -> Some(DEnum(t, t, [], "Impl", [ implDeclToDT impl ]))
    | WT.DTest test -> Some(DEnum(t, t, [], "Test", [ testDeclToDT test ]))
    | WT.DSecret s -> Some(DEnum(t, t, [], "Secret", [ secretDeclToDT s ]))
    | WT.DExpr _
    | WT.DAssertion _ -> None

  let parsedFileToDT (pf : WT.ParsedFile) : Dval =
    match pf with
    | WT.SourceFile sf ->
      // Three WT.Declaration cases have no `SourceFileDeclaration` case; route each
      // to the nearest thing the Dark type holds instead of raising (why they reach
      // here: see `moduleItemsToDT`):
      //   DExpr   -> exprsToEval
      //   DAssertion -> both sides as exprs
      let asExprs (d : WT.Declaration) : List<WT.Expr> =
        match d with
        | WT.DExpr e -> [ e ]
        | WT.DAssertion t ->
          match t.expected with
          | WT.TEExpr e -> [ t.actual; e ]
          | WT.TEError _ -> [ t.actual ]
        | _ -> []
      let keptDeclarations =
        sf.declarations
        |> List.choose (fun d ->
          match d with
          | WT.DExpr _
          | WT.DAssertion _ -> None
          | d -> Some d)
      let liftedExprs = sf.declarations |> List.collect asExprs
      let sf =
        { sf with
            declarations = keptDeclarations
            exprsToEval = sf.exprsToEval @ liftedExprs }
      let sfRecord =
        DRecord(
          tn WTRefs.sourceFile,
          tn WTRefs.sourceFile,
          [],
          RecordFields.ofList
            [ "range", rangeToDT sf.range
              "declarations",
              DList(
                VT.customType (tn WTRefs.sourceFileDeclaration) [],
                Items(List.choose sourceFileDeclarationToDT sf.declarations)
              )
              "exprsToEval",
              DList(
                VT.customType (tn WTRefs.expr) [],
                Items(List.map exprToDT sf.exprsToEval)
              ) ]
        )
      let pfT = tn WTRefs.parsedFile
      DEnum(pfT, pfT, [], "SourceFile", [ sfRecord ])

  // the new parser's syntax diagnostics as a `List<LanguageTools.Parser.Diagnostic>`
  let diagnosticsToDT (diagnostics : List<P.Diagnostic>) : Dval =
    let diagnosticT = diagnosticTypeName ()
    let relatedVT = VT.tuple (VT.customType (rangeTypeName ()) []) VT.string []
    let hintToDT (hint : Option<string>) =
      match hint with
      | Some h -> Dval.optionSome KTString (DString h)
      | None -> Dval.optionNone KTString
    let toDT (d : P.Diagnostic) =
      DRecord(
        diagnosticT,
        diagnosticT,
        [],
        RecordFields.ofList
          [ "range", rangeToDT d.range
            "code", DString d.code
            "message", DString d.message
            "related",
            DList(
              relatedVT,
              Items(d.related |> List.map (fun (r, s) -> rangedString r s))
            )
            "hint", hintToDT d.hint ]
      )
    DList(VT.customType diagnosticT [], Items(List.map toDT diagnostics))

// Impure though it performs nothing: the answer is this binary's parser, which changes between
// releases. It becomes Pure once parsers are versioned.
let fns () : List<BuiltInFn> =
  [ { name = fn "parse" 0
      typeParams = []
      parameters =
        [ Param.make
            "kind"
            (TCustomType(NR.ok (FQTypeName.fqPackage (PackageRefs.fileKind ())), []))
            ""
          Param.make "sourceCode" TString "" ]
      returnType =
        TTuple(
          TCustomType(
            NR.ok (
              FQTypeName.fqPackage (LibExecution.PackageRefs.Type.Stdlib.option ())
            ),
            [ TCustomType(NR.ok (FQTypeName.fqPackage (WTRefs.parsedFile ())), []) ]
          ),
          TList(TCustomType(NR.ok (diagnosticTypeName ()), [])),
          []
        )
      description =
        "Parses Darklang source and returns its diagnostics, "
        + "along with a syntax tree when available. If <param kind> is Script or "
        + "Package, the tree may include incomplete nodes after an error. "
        + "PackagePartialSave keeps only declarations that pass syntax and package checks."
      fn =
        let pfKT = KTCustomType(FQTypeName.fqPackage (WTRefs.parsedFile ()), [])
        let toDT (r : P.ParseResult) =
          let tree =
            match r.parsed with
            | Some pf ->
              Dval.optionSome pfKT (WrittenTypesToDarkTypes.parsedFileToDT pf)
            | None -> Dval.optionNone pfKT
          (DTuple(tree, WrittenTypesToDarkTypes.diagnosticsToDT r.diagnostics, []))
        (function
        | _, _, _, [| DEnum(_, _, [], "Script", []); DString sourceCode |] ->
          toDT (P.parseScript sourceCode)
        | _, _, _, [| DEnum(_, _, [], "UserScript", []); DString sourceCode |] ->
          toDT (P.parseScriptWith P.UserCode sourceCode)
        | _, _, _, [| DEnum(_, _, [], "UserPackage", []); DString sourceCode |] ->
          toDT (P.parsePackageWith P.UserCode sourceCode)
        | _, _, _, [| DEnum(_, _, [], "Package", []); DString sourceCode |] ->
          toDT (P.parsePackage sourceCode)
        | _,
          _,
          _,
          [| DEnum(_, _, [], "PackagePartialSave", []); DString sourceCode |] ->
          toDT (P.parsePackagePartialSave sourceCode)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated } ]


let values () : List<BuiltInValue> =
  [ { name = value "parserKeywords" 0
      typ = TList TString
      description =
        "The words the parser reserves, each a name in backticks (`match`) or where only a name can go. "
        + "The lexer's own list, so the pretty printer and docs can't drift from it."
      deprecated = NotDeprecated
      body =
        DList(
          VT.string,
          Items(Lex.keywords |> List.map (fun (word, _) -> DString word))
        ) } ]


let builtins () = LibExecution.Builtin.make (values ()) (fns ())
