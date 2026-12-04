module rec LibExecution.RuntimeTypesToDarkTypes

open Prelude

open RuntimeTypes

module VT = ValueType
module D = DvalDecoder
module C2DT = LibExecution.CommonToDarkTypes

/// `Dval.dint64` is shadowed by the local `module Dval` below, so it can't be
/// called unqualified in this file. This is the unshadowed encoder for the
/// native-`int` → `Int64` conversions (small counts/indices/arities).
let private dintOfInt (i : int) : Dval = RuntimeTypes.Dval.dint64 (int64 i)



module Hash =
  let typeName () =
    FQTypeName.fqPackage (PackageRefs.Type.LanguageTools.RuntimeTypes.hash ())
  let knownType () = KTCustomType(typeName (), [])

  let toDT (RuntimeTypes.Hash h) : Dval =
    DEnum(typeName (), typeName (), [], "Hash", [ DString h ])

  let fromDT (d : Dval) : RuntimeTypes.Hash =
    match d with
    | DEnum(_, _, [], "Hash", [ DString h ]) -> RuntimeTypes.Hash h
    | _ -> Exception.raiseInternal "Invalid RT Hash" []

let hashTypeName () = Hash.typeName ()

module FQTypeName =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.RuntimeTypes.FQTypeName.fqTypeName ()
    )
  let knownType () = KTCustomType(typeName (), [])

  module Package =
    let typeName () =
      FQTypeName.fqPackage (
        PackageRefs.Type.LanguageTools.RuntimeTypes.FQTypeName.package ()
      )

    let toDT (Hash h : FQTypeName.Package) : Dval =
      DEnum(hashTypeName (), hashTypeName (), [], "Hash", [ DString h ])

    let fromDT (d : Dval) : FQTypeName.Package =
      match d with
      | DEnum(_, _, [], "Hash", [ DString h ]) -> Hash h
      | _ -> Exception.raiseInternal "Invalid FQTypeName.Package" []


  let toDT (u : FQTypeName.FQTypeName) : Dval =
    let (caseName, fields) =
      match u with
      | FQTypeName.Package u -> "Package", [ Package.toDT u ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : FQTypeName.FQTypeName =
    match d with
    | DEnum(_, _, [], "Package", [ u ]) -> FQTypeName.Package(Package.fromDT u)
    | _ -> Exception.raiseInternal "Invalid FQTypeName" []


module FQTraitName =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.RuntimeTypes.FQTraitName.fqTraitName ()
    )
  let knownType () = KTCustomType(typeName (), [])

  module Package =
    let toDT (Hash h : FQTraitName.Package) : Dval =
      DEnum(hashTypeName (), hashTypeName (), [], "Hash", [ DString h ])

    let fromDT (d : Dval) : FQTraitName.Package =
      match d with
      | DEnum(_, _, [], "Hash", [ DString h ]) -> Hash h
      | _ -> Exception.raiseInternal "Invalid FQTraitName.Package" []

  let toDT (u : FQTraitName.FQTraitName) : Dval =
    let (caseName, fields) =
      match u with
      | FQTraitName.Package u -> "Package", [ Package.toDT u ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : FQTraitName.FQTraitName =
    match d with
    | DEnum(_, _, [], "Package", [ u ]) -> FQTraitName.Package(Package.fromDT u)
    | _ -> Exception.raiseInternal "Invalid FQTraitName" []


module FQValueName =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.RuntimeTypes.FQValueName.fqValueName ()
    )
  let knownType () = KTCustomType(typeName (), [])

  module Builtin =
    let toDT (u : FQValueName.Builtin) : Dval =
      let fields = [ "name", DString u.name; "version", DInt32 u.version ]
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.FQValueName.builtin ()
        )
      DRecord(typeName, typeName, [], RecordFields.ofList fields)

    let fromDT (d : Dval) : FQValueName.Builtin =
      match d with
      | DRecord(_, _, _, fields) ->
        { name = C2DT.nameField fields; version = C2DT.versionField fields }
      | _ -> Exception.raiseInternal "Invalid FQValueName.Builtin" []

  module Package =
    let toDT (Hash h : FQValueName.Package) : Dval =
      DEnum(hashTypeName (), hashTypeName (), [], "Hash", [ DString h ])

    let fromDT (d : Dval) : FQValueName.Package =
      match d with
      | DEnum(_, _, [], "Hash", [ DString h ]) -> Hash h
      | _ -> Exception.raiseInternal "Invalid FQValueName.Package" []

  let toDT (u : FQValueName.FQValueName) : Dval =
    let (caseName, fields) =
      match u with
      | FQValueName.Builtin u -> "Builtin", [ Builtin.toDT u ]
      | FQValueName.Package u -> "Package", [ Package.toDT u ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : FQValueName.FQValueName =
    match d with
    | DEnum(_, _, [], "Builtin", [ u ]) -> FQValueName.Builtin(Builtin.fromDT u)
    | DEnum(_, _, [], "Package", [ u ]) -> FQValueName.Package(Package.fromDT u)
    | _ -> Exception.raiseInternal "Invalid FQValueName" []


module FQFnName =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.RuntimeTypes.FQFnName.fqFnName ()
    )
  let knownType () = KTCustomType(typeName (), [])

  module Builtin =
    let typeName () =
      FQTypeName.fqPackage (
        PackageRefs.Type.LanguageTools.RuntimeTypes.FQFnName.builtin ()
      )

    let toDT (u : FQFnName.Builtin) : Dval =
      let fields = [ "name", DString u.name; "version", DInt32 u.version ]
      DRecord(typeName (), typeName (), [], RecordFields.ofList fields)

    let fromDT (d : Dval) : FQFnName.Builtin =
      match d with
      | DRecord(_, _, _, fields) ->
        { name = C2DT.nameField fields; version = C2DT.versionField fields }
      | _ -> Exception.raiseInternal "Invalid FQFnName.Builtin" []

  module Package =
    let toDT (Hash h : FQFnName.Package) : Dval =
      DEnum(hashTypeName (), hashTypeName (), [], "Hash", [ DString h ])

    let fromDT (d : Dval) : FQFnName.Package =
      match d with
      | DEnum(_, _, [], "Hash", [ DString h ]) -> Hash h
      | _ -> Exception.raiseInternal "Invalid FQFnName.Package" []

  module ImplChoice =
    let typeName () =
      FQTypeName.fqPackage (
        PackageRefs.Type.LanguageTools.RuntimeTypes.FQFnName.implChoice ()
      )

    let toDT (c : FQFnName.ImplChoice) : Dval =
      let (caseName, fields) =
        match c with
        | FQFnName.Chosen h -> "Chosen", [ Package.toDT h ]
        | FQFnName.FromTypeParam p -> "FromTypeParam", [ DString p ]
        | FQFnName.Unknown -> "Unknown", []
      DEnum(typeName (), typeName (), [], caseName, fields)

    let fromDT (d : Dval) : FQFnName.ImplChoice =
      match d with
      | DEnum(_, _, [], "Chosen", [ h ]) -> FQFnName.Chosen(Package.fromDT h)
      | DEnum(_, _, [], "FromTypeParam", [ DString p ]) -> FQFnName.FromTypeParam p
      | DEnum(_, _, [], "Unknown", []) -> FQFnName.Unknown
      | _ -> Exception.raiseInternal "Invalid FQFnName.ImplChoice" []

  module TraitMethod =
    let typeName () =
      FQTypeName.fqPackage (
        PackageRefs.Type.LanguageTools.RuntimeTypes.FQFnName.traitMethod ()
      )

    let toDT (u : FQFnName.TraitMethod) : Dval =
      let fields =
        [ "trait_", FQTraitName.Package.toDT u.trait_
          "method_", DString u.method_
          "implFn", ImplChoice.toDT u.implFn ]
      DRecord(typeName (), typeName (), [], RecordFields.ofList fields)

    let fromDT (d : Dval) : FQFnName.TraitMethod =
      match d with
      | DRecord(_, _, _, fields) ->
        { trait_ =
            FQTraitName.Package.fromDT (
              RecordFields.tryFind "trait_" fields |> Option.get
            )
          method_ =
            match RecordFields.tryFind "method_" fields with
            | Some(DString m) -> m
            | _ -> Exception.raiseInternal "Invalid TraitMethod.method_" []
          implFn =
            ImplChoice.fromDT (RecordFields.tryFind "implFn" fields |> Option.get) }
      | _ -> Exception.raiseInternal "Invalid FQFnName.TraitMethod" []


  let toDT (u : FQFnName.FQFnName) : Dval =
    let (caseName, fields) =
      match u with
      | FQFnName.Builtin u -> "Builtin", [ Builtin.toDT u ]
      | FQFnName.Package u -> "Package", [ Package.toDT u ]
      | FQFnName.TraitMethod tm -> "TraitMethod", [ TraitMethod.toDT tm ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : FQFnName.FQFnName =
    match d with
    | DEnum(_, _, [], "Builtin", [ u ]) -> FQFnName.Builtin(Builtin.fromDT u)
    | DEnum(_, _, [], "Package", [ u ]) -> FQFnName.Package(Package.fromDT u)
    | DEnum(_, _, [], "TraitMethod", [ tm ]) ->
      FQFnName.TraitMethod(TraitMethod.fromDT tm)
    | _ -> Exception.raiseInternal "Invalid FQFnName" []



module ExecutionPoint =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.RuntimeTypes.executionPoint ()
    )

  let knownType () = KTCustomType(typeName (), [])

  let rec toDT (point : RuntimeTypes.ExecutionPoint) : Dval =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    let caseName, fields =
      match point with
      | RuntimeTypes.Source -> "Source", []
      | RuntimeTypes.Function name -> "Function", [ FQFnName.toDT name ]
      | RuntimeTypes.Lambda(parent, expressionId, writtenIn) ->
        "Lambda",
        [ toDT parent
          DUInt64 expressionId
          writtenIn |> C2DT.Option.toDT toDT (knownType ()) ]
    DEnum(typeName (), typeName (), [], caseName, fields)


module NameResolutionError =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.RuntimeTypes.nameResolutionError ()
    )

  let toDT (nre : NameResolutionError) : Dval =
    let (caseName, fields) =
      match nre with
      | NotFound -> "NotFound", []
      | InvalidName -> "InvalidName", []

    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : NameResolutionError =
    match d with
    | DEnum(_, _, [], "NotFound", []) -> NotFound
    | DEnum(_, _, [], "InvalidName", []) -> InvalidName
    | _ -> Exception.raiseInternal "Invalid NameResolutionError" []


module NameResolution =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.RuntimeTypes.nameResolution ()
    )

  let toDT
    (nameValueType : KnownType)
    (f : 'p -> Dval)
    (nr : NameResolution<'p>)
    : Dval =
    let originalName = DList(VT.string, Items(List.map DString nr.originalName))
    let resolved =
      C2DT.Result.toDT
        nameValueType
        (KTCustomType(NameResolutionError.typeName (), []))
        nr.resolved
        f
        NameResolutionError.toDT
    DRecord(
      typeName (),
      typeName (),
      [],
      RecordFields.ofList [ "originalName", originalName; "resolved", resolved ]
    )

  let fromDT (f : Dval -> 'a) (d : Dval) : NameResolution<'a> =
    match d with
    | DRecord(_, _, _, fields) ->
      let originalName = fields |> D.field "originalName" |> D.list D.string
      let resolved =
        C2DT.Result.fromDT
          f
          (fields |> D.field "resolved")
          NameResolutionError.fromDT
      { originalName = originalName; resolved = resolved }
    | _ -> Exception.raiseInternal "Invalid NameResolution" []


module TypeReference =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.RuntimeTypes.typeReference ()
    )
  let knownType () = KTCustomType(typeName (), [])

  let rec toDT (t : TypeReference) : Dval =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    let (caseName, fields) =
      match t with
      | TVariable name -> "TVariable", [ DString name ]

      | TUnit -> "TUnit", []
      | TBool -> "TBool", []
      | TInt8 -> "TInt8", []
      | TUInt8 -> "TUInt8", []
      | TInt16 -> "TInt16", []
      | TUInt16 -> "TUInt16", []
      | TInt32 -> "TInt32", []
      | TUInt32 -> "TUInt32", []
      | TInt64 -> "TInt64", []
      | TUInt64 -> "TUInt64", []
      | TInt128 -> "TInt128", []
      | TUInt128 -> "TUInt128", []
      | TBigInt -> "TBigInt", []
      | TFloat64 -> "TFloat64", []
      | TFloat32 -> "TFloat32", []
      | TDecimal -> "TDecimal", []
      | TChar -> "TChar", []
      | TString -> "TString", []
      | TDateTime -> "TDateTime", []
      | TUuid -> "TUuid", []
      | TBytes -> "TBytes", []
      | TStream inner -> "TStream", [ toDT inner ]

      | TList inner -> "TList", [ toDT inner ]

      | TTuple(first, second, theRest) ->
        "TTuple",
        [ toDT first
          toDT second
          DList(VT.known (knownType ()), Items(List.map toDT theRest)) ]

      | TDict(key, value) -> "TDict", [ toDT key; toDT value ]
      | TSet inner -> "TSet", [ toDT inner ]

      | TCustomType(typeName, typeArgs) ->
        "TCustomType",
        [ NameResolution.toDT (FQTypeName.knownType ()) FQTypeName.toDT typeName
          DList(VT.known (knownType ()), Items(List.map toDT typeArgs)) ]

      | TFn(args, ret) ->
        let args = args |> NEList.toList |> List.map toDT |> Dval.list (knownType ())
        "TFn", [ args; toDT ret ]


    DEnum(typeName (), typeName (), [], caseName, fields)

  let rec fromDT (d : Dval) : TypeReference =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match d with
    | DEnum(_, _, [], "TVariable", [ DString name ]) -> TVariable(name)

    | DEnum(_, _, [], "TUnit", []) -> TUnit
    | DEnum(_, _, [], "TBool", []) -> TBool
    | DEnum(_, _, [], "TInt8", []) -> TInt8
    | DEnum(_, _, [], "TUInt8", []) -> TUInt8
    | DEnum(_, _, [], "TInt16", []) -> TInt16
    | DEnum(_, _, [], "TUInt16", []) -> TUInt16
    | DEnum(_, _, [], "TInt32", []) -> TInt32
    | DEnum(_, _, [], "TUInt32", []) -> TUInt32
    | DEnum(_, _, [], "TInt64", []) -> TInt64
    | DEnum(_, _, [], "TUInt64", []) -> TUInt64
    | DEnum(_, _, [], "TInt128", []) -> TInt128
    | DEnum(_, _, [], "TUInt128", []) -> TUInt128
    | DEnum(_, _, [], "TBigInt", []) -> TBigInt
    | DEnum(_, _, [], "TFloat64", []) -> TFloat64
    | DEnum(_, _, [], "TFloat32", []) -> TFloat32
    | DEnum(_, _, [], "TDecimal", []) -> TDecimal
    | DEnum(_, _, [], "TChar", []) -> TChar
    | DEnum(_, _, [], "TString", []) -> TString
    | DEnum(_, _, [], "TDateTime", []) -> TDateTime
    | DEnum(_, _, [], "TUuid", []) -> TUuid
    | DEnum(_, _, [], "TBytes", []) -> TBytes
    | DEnum(_, _, [], "TStream", [ inner ]) -> TStream(fromDT inner)

    | DEnum(_, _, [], "TTuple", [ first; second; DList(_vtTODO, Items(theRest)) ]) ->
      TTuple(fromDT first, fromDT second, List.map fromDT theRest)

    | DEnum(_, _, [], "TList", [ inner ]) -> TList(fromDT inner)

    | DEnum(_, _, [], "TDict", [ key; value ]) -> TDict(fromDT key, fromDT value)
    | DEnum(_, _, [], "TSet", [ inner ]) -> TSet(fromDT inner)

    | DEnum(_, _, [], "TCustomType", [ typeName; DList(_vtTODO, Items(typeArgs)) ]) ->
      TCustomType(
        NameResolution.fromDT FQTypeName.fromDT typeName,
        List.map fromDT typeArgs
      )

    | DEnum(_, _, [], "TFn", [ DList(_vtTODO, Items(firstArg :: otherArgs)); ret ]) ->
      TFn(NEList.ofList (fromDT firstArg) (List.map fromDT otherArgs), fromDT ret)

    | _ -> Exception.raiseInternal "Invalid TypeReference" [ "typeRef", d ]



module ImplCandidate =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.RuntimeTypes.implCandidate ()
    )
  let knownType () = KTCustomType(typeName (), [])

  let toDT (c : ImplCandidate) : Dval =
    let methods =
      c.methods
      |> Map.toList
      |> List.map (fun (name, h) -> (name, Hash.toDT h))
      |> LibExecution.Dval.stringDict (Hash.knownType ())
    DRecord(
      typeName (),
      typeName (),
      [],
      RecordFields.ofList
        [ "trait_", FQTraitName.Package.toDT c.trait_
          "self", TypeReference.toDT c.self
          "methods", methods
          "source", Hash.toDT c.source
          "stamp", DString c.stamp ]
    )


module LetPattern =
  let typeName () =
    FQTypeName.fqPackage (PackageRefs.Type.LanguageTools.RuntimeTypes.letPattern ())
  let knownType () = KTCustomType(typeName (), [])

  let rec toDT (p : LetPattern) : Dval =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    let (caseName, fields) =
      match p with
      | LPVariable(reg, name) -> "LPVariable", [ DInt32 reg; DString name ]
      | LPWildcard -> "LPWildcard", []
      | LPUnit -> "LPUnit", []
      | LPTuple(first, second, theRest) ->
        "LPTuple",
        [ toDT first
          toDT second
          DList(VT.known (knownType ()), Items(List.map toDT theRest)) ]

    DEnum(typeName (), typeName (), [], caseName, fields)

  let rec fromDT (d : Dval) : LetPattern =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match d with
    | DEnum(_, _, [], "LPVariable", [ DInt32 reg; DString name ]) ->
      LPVariable(reg, name)
    | DEnum(_, _, [], "LPWildcard", []) -> LPWildcard
    | DEnum(_, _, [], "LPUnit", []) -> LPUnit
    | DEnum(_, _, [], "LPTuple", [ first; second; DList(_vtTODO, Items(theRest)) ]) ->
      LPTuple(fromDT first, fromDT second, List.map fromDT theRest)
    | _ -> Exception.raiseInternal "Invalid LetPattern" []


module MatchPattern =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.RuntimeTypes.matchPattern ()
    )
  let knownType () = KTCustomType(typeName (), [])

  let rec toDT (p : MatchPattern) : Dval =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    let (caseName, fields) =
      match p with
      | MPVariable(reg) -> "MPVariable", [ DInt32 reg ]

      | MPUnit -> "MPUnit", []
      | MPBool b -> "MPBool", [ DBool b ]
      | MPInt8 i -> "MPInt8", [ DInt8 i ]
      | MPUInt8 i -> "MPUInt8", [ DUInt8 i ]
      | MPInt16 i -> "MPInt16", [ DInt16 i ]
      | MPUInt16 i -> "MPUInt16", [ DUInt16 i ]
      | MPInt32 i -> "MPInt32", [ DInt32 i ]
      | MPUInt32 i -> "MPUInt32", [ DUInt32 i ]
      | MPInt64 i -> "MPInt64", [ DInt64 i ]
      | MPUInt64 i -> "MPUInt64", [ DUInt64 i ]
      | MPInt128 i -> "MPInt128", [ DInt128 i ]
      | MPUInt128 i -> "MPUInt128", [ DUInt128 i ]
      | MPBigInt i -> "MPBigInt", [ Dval.bigInt i ]
      | MPFloat64 f -> "MPFloat64", [ DFloat64 f ]
      | MPFloat32 f -> "MPFloat32", [ DFloat32 f ]
      | MPDecimal f -> "MPDecimal", [ DDecimal f ]
      | MPChar c -> "MPChar", [ DString c ]
      | MPString s -> "MPString", [ DString s ]

      | MPTuple(first, second, theRest) ->
        "MPTuple",
        [ toDT first
          toDT second
          DList(VT.known (knownType ()), Items(List.map toDT theRest)) ]

      | MPList inner ->
        "MPList", [ DList(VT.known (knownType ()), Items(List.map toDT inner)) ]
      | MPListCons(head, tail) -> "MPListCons", [ toDT head; toDT tail ]

      | MPEnum(caseName, fieldPats) ->
        "MPEnum",
        [ DString caseName
          DList(VT.known (knownType ()), Items(List.map toDT fieldPats)) ]

      | MPOr patterns ->
        let patterns = patterns |> NEList.toList |> List.map toDT
        "MPOr", [ DList(VT.known (knownType ()), Items(patterns)) ]

      | MPAs(pattern, reg) -> "MPAs", [ toDT pattern; DInt32 reg ]

      | MPRecord fields ->
        let fields =
          fields
          |> List.map (fun (name, pattern) -> DTuple(DString name, toDT pattern, []))
        "MPRecord",
        [ DList(VT.tuple VT.string (VT.known (knownType ())) [], Items(fields)) ]

    DEnum(typeName (), typeName (), [], caseName, fields)

  let rec fromDT (d : Dval) : MatchPattern =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match d with
    | DEnum(_, _, [], "MPVariable", [ DInt32 reg ]) -> MPVariable(reg)

    | DEnum(_, _, [], "MPUnit", []) -> MPUnit
    | DEnum(_, _, [], "MPBool", [ DBool b ]) -> MPBool b
    | DEnum(_, _, [], "MPInt8", [ DInt8 i ]) -> MPInt8 i
    | DEnum(_, _, [], "MPUInt8", [ DUInt8 i ]) -> MPUInt8 i
    | DEnum(_, _, [], "MPInt16", [ DInt16 i ]) -> MPInt16 i
    | DEnum(_, _, [], "MPUInt16", [ DUInt16 i ]) -> MPUInt16 i
    | DEnum(_, _, [], "MPInt32", [ DInt32 i ]) -> MPInt32 i
    | DEnum(_, _, [], "MPUInt32", [ DUInt32 i ]) -> MPUInt32 i
    | DEnum(_, _, [], "MPInt64", [ DInt64 i ]) -> MPInt64 i
    | DEnum(_, _, [], "MPUInt64", [ DUInt64 i ]) -> MPUInt64 i
    | DEnum(_, _, [], "MPInt128", [ DInt128 i ]) -> MPInt128 i
    | DEnum(_, _, [], "MPUInt128", [ DUInt128 i ]) -> MPUInt128(i)
    | DEnum(_, _, [], "MPBigInt", [ (DBigInt _) as v ]) -> MPBigInt(Dval.asBigInt v)
    | DEnum(_, _, [], "MPFloat64", [ DFloat64 f ]) -> MPFloat64 f
    | DEnum(_, _, [], "MPFloat32", [ DFloat32 f ]) -> MPFloat32 f
    | DEnum(_, _, [], "MPDecimal", [ DDecimal f ]) -> MPDecimal f
    | DEnum(_, _, [], "MPChar", [ DString c ]) -> MPChar c
    | DEnum(_, _, [], "MPString", [ DString s ]) -> MPString s

    | DEnum(_, _, [], "MPTuple", [ first; second; DList(_vtTODO, Items(theRest)) ]) ->
      MPTuple(fromDT first, fromDT second, List.map fromDT theRest)

    | DEnum(_, _, [], "MPList", [ DList(_vtTODO, Items(inner)) ]) ->
      MPList(List.map fromDT inner)
    | DEnum(_, _, [], "MPListCons", [ head; tail ]) ->
      MPListCons(fromDT head, fromDT tail)

    | DEnum(_,
            _,
            [],
            "MPEnum",
            [ DString caseName; DList(_vtTODO, Items(fieldPats)) ]) ->
      MPEnum(caseName, List.map fromDT fieldPats)

    | DEnum(_, _, [], "MPOr", [ DList(_vtTODO, Items(patterns)) ]) ->
      let patterns = patterns |> List.map fromDT
      MPOr(NEList.ofList patterns.Head patterns.Tail)

    | DEnum(_, _, [], "MPAs", [ pattern; DInt32 reg ]) -> MPAs(fromDT pattern, reg)

    | DEnum(_, _, [], "MPRecord", [ DList(_vtTODO, Items(fields)) ]) ->
      let fields =
        fields
        |> List.map (fun field ->
          match field with
          | DTuple(DString name, pattern, []) -> (name, fromDT pattern)
          | _ -> Exception.raiseInternal "Invalid MPRecord field" [])
      MPRecord fields

    | _ -> Exception.raiseInternal "Invalid MatchPattern" []


module KnownType =
  let typeName () =
    FQTypeName.fqPackage (PackageRefs.Type.LanguageTools.RuntimeTypes.knownType ())

  let toDT (kt : KnownType) : Dval =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    let (caseName, fields) =
      match kt with
      | KTUnit -> "KTUnit", []
      | KTBool -> "KTBool", []
      | KTInt8 -> "KTInt8", []
      | KTUInt8 -> "KTUInt8", []
      | KTInt16 -> "KTInt16", []
      | KTUInt16 -> "KTUInt16", []
      | KTInt32 -> "KTInt32", []
      | KTUInt32 -> "KTUInt32", []
      | KTInt64 -> "KTInt64", []
      | KTUInt64 -> "KTUInt64", []
      | KTInt128 -> "KTInt128", []
      | KTUInt128 -> "KTUInt128", []
      | KTBigInt -> "KTBigInt", []
      | KTFloat64 -> "KTFloat64", []
      | KTFloat32 -> "KTFloat32", []
      | KTDecimal -> "KTDecimal", []
      | KTChar -> "KTChar", []
      | KTString -> "KTString", []
      | KTUuid -> "KTUuid", []
      | KTDateTime -> "KTDateTime", []
      | KTBytes -> "KTBytes", []
      | KTStream inner -> "KTStream", [ ValueType.toDT inner ]

      | KTTuple(first, second, theRest) ->
        "KTTuple",
        [ ValueType.toDT first
          ValueType.toDT second
          DList(
            VT.known (ValueType.knownType ()),
            Items(List.map ValueType.toDT theRest)
          ) ]
      | KTList inner -> "KTList", [ ValueType.toDT inner ]
      | KTDict(key, value) -> "KTDict", [ ValueType.toDT key; ValueType.toDT value ]
      | KTSet inner -> "KTSet", [ ValueType.toDT inner ]

      | KTCustomType(typeName, typeArgs) ->
        "KTCustomType",
        [ FQTypeName.toDT typeName
          DList(
            VT.known (ValueType.knownType ()),
            Items(List.map ValueType.toDT typeArgs)
          ) ]

      | KTFn(args, ret) ->
        let args =
          args
          |> NEList.toList
          |> List.map ValueType.toDT
          |> Dval.list (ValueType.knownType ())
        "KTFn", [ args; ValueType.toDT ret ]

    DEnum(typeName (), typeName (), [], caseName, fields)


  let fromDT (d : Dval) : KnownType =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match d with
    | DEnum(_, _, [], "KTUnit", []) -> KTUnit
    | DEnum(_, _, [], "KTBool", []) -> KTBool
    | DEnum(_, _, [], "KTInt8", []) -> KTInt8
    | DEnum(_, _, [], "KTUInt8", []) -> KTUInt8
    | DEnum(_, _, [], "KTInt16", []) -> KTInt16
    | DEnum(_, _, [], "KTUInt16", []) -> KTUInt16
    | DEnum(_, _, [], "KTInt32", []) -> KTInt32
    | DEnum(_, _, [], "KTUInt32", []) -> KTUInt32
    | DEnum(_, _, [], "KTInt64", []) -> KTInt64
    | DEnum(_, _, [], "KTUInt64", []) -> KTUInt64
    | DEnum(_, _, [], "KTInt128", []) -> KTInt128
    | DEnum(_, _, [], "KTUInt128", []) -> KTUInt128
    | DEnum(_, _, [], "KTBigInt", []) -> KTBigInt
    | DEnum(_, _, [], "KTFloat64", []) -> KTFloat64
    | DEnum(_, _, [], "KTFloat32", []) -> KTFloat32
    | DEnum(_, _, [], "KTDecimal", []) -> KTDecimal
    | DEnum(_, _, [], "KTChar", []) -> KTChar
    | DEnum(_, _, [], "KTString", []) -> KTString
    | DEnum(_, _, [], "KTUuid", []) -> KTUuid
    | DEnum(_, _, [], "KTDateTime", []) -> KTDateTime
    | DEnum(_, _, [], "KTBytes", []) -> KTBytes
    | DEnum(_, _, [], "KTStream", [ inner ]) -> KTStream(ValueType.fromDT inner)

    | DEnum(_, _, [], "KTTuple", [ first; second; DList(_vtTODO, Items(theRest)) ]) ->
      KTTuple(
        ValueType.fromDT first,
        ValueType.fromDT second,
        List.map ValueType.fromDT theRest
      )
    | DEnum(_, _, [], "KTList", [ inner ]) -> KTList(ValueType.fromDT inner)
    | DEnum(_, _, [], "KTDict", [ key; value ]) ->
      KTDict(ValueType.fromDT key, ValueType.fromDT value)
    | DEnum(_, _, [], "KTSet", [ inner ]) -> KTSet(ValueType.fromDT inner)

    | DEnum(_, _, [], "KTCustomType", [ typeName; DList(_vtTODO, Items(typeArgs)) ]) ->
      KTCustomType(FQTypeName.fromDT typeName, List.map ValueType.fromDT typeArgs)

    | DEnum(_, _, [], "KTFn", [ DList(_vtTODO, Items(firstArg :: otherArgs)); ret ]) ->
      KTFn(
        NEList.ofList
          (ValueType.fromDT firstArg)
          (List.map ValueType.fromDT otherArgs),
        ValueType.fromDT ret
      )
    | _ -> Exception.raiseInternal "Invalid KnownType" []


module ValueType =
  let typeName () =
    FQTypeName.fqPackage (PackageRefs.Type.LanguageTools.RuntimeTypes.valueType ())
  let knownType () = KTCustomType(typeName (), [])

  let toDT (vt : ValueType) : Dval =
    let (caseName, fields) =
      match vt with
      | ValueType.Unknown -> "Unknown", []
      | ValueType.Known kt ->
        let kt = KnownType.toDT kt
        "Known", [ kt ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : ValueType =
    match d with
    | DEnum(_, _, [], "Unknown", []) -> ValueType.Unknown
    | DEnum(_, _, [], "Known", [ kt ]) -> ValueType.Known(KnownType.fromDT kt)
    | _ -> Exception.raiseInternal "Invalid ValueType" []


module ApplicableNamedFn =
  let toDT (namedFn : ApplicableNamedFn) : Dval =
    let typeName =
      FQTypeName.fqPackage (
        PackageRefs.Type.LanguageTools.RuntimeTypes.applicableNamedFn ()
      )

    let fields =
      [ "name", FQFnName.toDT namedFn.name
        "typeArgs",
        DList(
          VT.known (TypeReference.knownType ()),
          Items(List.map TypeReference.toDT namedFn.typeArgs)
        )
        "argsSoFar",
        DList(
          VT.known (Dval.knownType ()),
          Items(List.map Dval.toDT namedFn.argsSoFar)
        ) ]

    DRecord(typeName, typeName, [], RecordFields.ofList fields)

  let fromDT (d : Dval) : ApplicableNamedFn =
    match d with
    | DRecord(_, _, _, fields) ->
      { name = FQFnName.fromDT (fields |> D.field "name")
        typeSymbolTable = TST.empty // TODO
        typeArgs = fields |> D.field "typeArgs" |> D.list TypeReference.fromDT
        // Access is runtime-only; Dark values do not carry captured access.
        approvalName = None
        access = Some(Permissions.Access.denyAll)
        // Not carried through Dark values: a decoded applicable is code, and the bounds its
        // caller resolved belong to the call rather than to the value.
        boundImpls = []
        argsSoFar = fields |> D.field "argsSoFar" |> D.list Dval.fromDT }
    | _ -> Exception.raiseInternal "Invalid ApplicableNamedFn" []


module ApplicableLambda =
  let toDT (lambda : ApplicableLambda) : Dval =
    let typeName =
      FQTypeName.fqPackage (
        PackageRefs.Type.LanguageTools.RuntimeTypes.applicableLambda ()
      )

    let fields =
      [ ("exprId", DUInt64 lambda.exprId)
        ("closedRegisters",
         DList(
           VT.tuple VT.int32 (VT.known (Dval.knownType ())) [],
           Items(
             lambda.closedRegisters
             |> Captures.toList
             |> List.map (fun (reg, dv) -> DTuple(DInt32 reg, Dval.toDT dv, []))
           )
         ))
        ("typeSymbolTable",
         Dval.stringDictFromMap
           (ValueType.knownType ())
           (TST.map ValueType.toDT lambda.typeSymbolTable)) ]

    DRecord(typeName, typeName, [], RecordFields.ofList fields)


  let fromDT (d : Dval) : ApplicableLambda =
    match d with
    | DRecord(_, _, _, fields) ->
      { exprId = fields |> D.field "exprId" |> D.uInt64
        impl = NoCode
        closedRegisters =
          fields
          |> D.field "closedRegisters"
          |> D.list (D.tuple2 D.int32 Dval.fromDT)
          |> Captures.ofList
        typeSymbolTable =
          fields
          |> D.field "typeSymbolTable"
          |> D.dict ValueType.fromDT
          |> Map.toList
          |> TST.ofList
        access = Permissions.Access.start Permissions.Policy.denyAll
        expectedReturn = ValueNone
        writtenIn = ValueNone }
    | _ -> Exception.raiseInternal "Invalid ApplicableLambda" []


module Applicable =
  let toDT (applicable : Applicable) : Dval =
    let typeName =
      FQTypeName.fqPackage (
        PackageRefs.Type.LanguageTools.RuntimeTypes.applicable ()
      )

    let (caseName, fields) =
      match applicable with
      | AppNamedFn namedFn -> "AppNamedFn", [ ApplicableNamedFn.toDT namedFn ]
      | AppLambda lambda -> "AppLambda", [ ApplicableLambda.toDT lambda ]

    DEnum(typeName, typeName, [], caseName, fields)


  let fromDT (d : Dval) : Applicable =
    match d with
    | DEnum(_, _, [], "AppNamedFn", [ namedFn ]) ->
      AppNamedFn(ApplicableNamedFn.fromDT namedFn)
    | DEnum(_, _, [], "AppLambda", [ lambda ]) ->
      AppLambda(ApplicableLambda.fromDT lambda)
    | _ -> Exception.raiseInternal "Invalid Applicable" []



module Dval =
  let typeName () =
    FQTypeName.fqPackage (PackageRefs.Type.LanguageTools.RuntimeTypes.dval ())
  let knownType () = KTCustomType(typeName (), [])

  /// Build the DStreamStub DEnum for a stream of the given impl. Streams
  /// can't round-trip through the dark-type bridge (the live pull fn
  /// doesn't survive serialization), so reflection and the trace-storage
  /// boundary substitute this stub. [StreamImpl.elemType] walks
  /// transform nodes (Mapped/Filtered/Take/Concat) to report the
  /// emitted element type.
  let streamStubDT (impl : StreamImpl) : Dval =
    let tn = typeName ()
    DEnum(tn, tn, [], "DStreamStub", [ ValueType.toDT (StreamImpl.elemType impl) ])

  let rec toDT (dv : Dval) : Dval =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    let tn = typeName ()
    let mk caseName fields = DEnum(tn, tn, [], caseName, fields)
    match dv with
    | DUnit -> mk "DUnit" []
    | DBool b -> mk "DBool" [ DBool b ]
    | DInt8 i -> mk "DInt8" [ DInt8 i ]
    | DUInt8 i -> mk "DUInt8" [ DUInt8 i ]
    | DInt16 i -> mk "DInt16" [ DInt16 i ]
    | DUInt16 i -> mk "DUInt16" [ DUInt16 i ]
    | DInt32 i -> mk "DInt32" [ DInt32 i ]
    | DUInt32 i -> mk "DUInt32" [ DUInt32 i ]
    | DInt64 i -> mk "DInt64" [ DInt64 i ]
    | DUInt64 i -> mk "DUInt64" [ DUInt64 i ]
    | DInt128 i -> mk "DInt128" [ DInt128 i ]
    | DUInt128 i -> mk "DUInt128" [ DUInt128 i ]
    | DBigInt i -> mk "DBigInt" [ DBigInt i ]
    | DFloat64 f -> mk "DFloat64" [ DFloat64 f ]
    | DFloat32 f -> mk "DFloat32" [ DFloat32 f ]
    | DDecimal f -> mk "DDecimal" [ DDecimal f ]
    | DChar c -> mk "DChar" [ DChar c ]
    | DStr s -> mk "DString" [ DStr s ]
    | DUuid u -> mk "DUuid" [ DUuid u ]
    | DDateTime d -> mk "DDateTime" [ DDateTime d ]

    | DTuple(first, second, theRest) ->
      mk
        "DTuple"
        [ toDT first
          toDT second
          DList(VT.known (knownType ()), Items(List.map toDT theRest)) ]

    | DList(vt, Items(items)) ->
      mk
        "DList"
        [ ValueType.toDT vt
          DList(VT.known (knownType ()), Items(List.map toDT items)) ]

    | DDict(kt, vt, entries) ->
      mk
        "DDict"
        [ ValueType.toDT kt
          ValueType.toDT vt
          DDict(
            VT.known (knownType ()),
            VT.known (knownType ()),
            entries
            |> DictMap.toList
            |> List.map (fun (k, v) -> toDT k, toDT v)
            |> DictMap.ofList
          ) ]

    | DSet(et, elements) ->
      mk
        "DSet"
        [ ValueType.toDT et
          DSet(
            VT.known (knownType ()),
            elements
            |> DictMap.keys
            |> List.map (fun e -> toDT e, DUnit)
            |> DictMap.ofList
          ) ]

    | DRecord(sourceTypeName, runtimeTypeName, typeArgs, fields) ->
      mk
        "DRecord"
        [ FQTypeName.toDT sourceTypeName
          FQTypeName.toDT runtimeTypeName
          DList(
            VT.known (ValueType.knownType ()),
            Items(List.map ValueType.toDT typeArgs)
          )
          Dval.stringDict
            (knownType ())
            (RecordFields.toList (RecordFields.map toDT fields)) ]

    | DEnum(sourceTypeName, runtimeTypeName, typeArgs, caseName, fields) ->
      mk
        "DEnum"
        [ FQTypeName.toDT sourceTypeName
          FQTypeName.toDT runtimeTypeName
          DList(
            VT.known (ValueType.knownType ()),
            Items(List.map ValueType.toDT typeArgs)
          )
          DString caseName
          DList(VT.known (knownType ()), Items(List.map toDT fields)) ]

    | DApplicable applicable -> mk "DApplicable" [ Applicable.toDT applicable ]

    // Carry the opaque value itself. Reflection neither reveals storage nor
    // requires fetching or saving bytes, and fromDT preserves the live value.
    | DBytes _ as bytes -> mk "DBytes" [ bytes ]

    // Streams render as a stub tag for LSP/reflection only — they
    // can't round-trip (no live pull fn on the other side), so `fromDT`
    // raises on DStreamStub.
    | DStream impl -> streamStubDT impl
    // A frame's argument, recorded while the read was in flight and shown after it landed.
    | DPromise p when p.Task.IsCompletedSuccessfully -> toDT p.Task.Result
    | DPromise _ ->
      Exception.raiseInternal
        "a read still in flight reached toDT; it should have been forced"
        []


  let fromDT (d : Dval) : Dval =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match d with
    | DEnum(_, _, [], "DUnit", []) -> DUnit
    | DEnum(_, _, [], "DBool", [ DBool b ]) -> DBool b
    | DEnum(_, _, [], "DInt8", [ DInt8 i ]) -> DInt8 i
    | DEnum(_, _, [], "DUInt8", [ DUInt8 i ]) -> DUInt8 i
    | DEnum(_, _, [], "DInt16", [ DInt16 i ]) -> DInt16 i
    | DEnum(_, _, [], "DUInt16", [ DUInt16 i ]) -> DUInt16 i
    | DEnum(_, _, [], "DInt32", [ DInt32 i ]) -> DInt32 i
    | DEnum(_, _, [], "DUInt32", [ DUInt32 i ]) -> DUInt32 i
    | DEnum(_, _, [], "DInt64", [ DInt64 i ]) -> DInt64 i
    | DEnum(_, _, [], "DUInt64", [ DUInt64 i ]) -> DUInt64 i
    | DEnum(_, _, [], "DInt128", [ DInt128 i ]) -> DInt128 i
    | DEnum(_, _, [], "DUInt128", [ DUInt128 i ]) -> DUInt128 i
    // Both forms of BigInt (small and big) are stored under the one "DBigInt" name.
    // Rebuild it with Dval.bigInt so the value always comes back in the right form.
    | DEnum(_, _, [], "DBigInt", [ (DBigInt _) as v ]) ->
      RuntimeTypes.Dval.bigInt (RuntimeTypes.Dval.asBigInt v)
    | DEnum(_, _, [], "DFloat64", [ DFloat64 f ]) -> DFloat64 f
    | DEnum(_, _, [], "DFloat32", [ DFloat32 f ]) -> DFloat32 f
    | DEnum(_, _, [], "DDecimal", [ DDecimal f ]) -> DDecimal f
    | DEnum(_, _, [], "DChar", [ DChar c ]) -> DChar c
    | DEnum(_, _, [], "DString", [ DString s ]) -> DString s
    | DEnum(_, _, [], "DDateTime", [ DDateTime d ]) -> DDateTime d
    | DEnum(_, _, [], "DUuid", [ DUuid u ]) -> DUuid u

    | DEnum(_, _, [], "DTuple", [ first; second; DList(_vtTODO, Items(theRest)) ]) ->
      DTuple(fromDT first, fromDT second, List.map fromDT theRest)

    | DEnum(_, _, [], "DList", [ vt; DList(_vtTODO, Items(l)) ]) ->
      DList(ValueType.fromDT vt, Items(List.map fromDT l))

    | DEnum(_, _, [], "DDict", [ kt; vt; DDict(_ktTODO, _vtTODO, map) ]) ->
      DDict(
        ValueType.fromDT kt,
        ValueType.fromDT vt,
        map
        |> DictMap.toList
        |> List.map (fun (k, v) -> fromDT k, fromDT v)
        |> DictMap.ofList
      )

    | DEnum(_, _, [], "DSet", [ et; DSet(_etTODO, elements) ]) ->
      DSet(
        ValueType.fromDT et,
        elements
        |> DictMap.keys
        |> List.map (fun e -> fromDT e, DUnit)
        |> DictMap.ofList
      )

    | DEnum(_,
            _,
            [],
            "DRecord",
            [ sourceTypeName; runtimeTypeName; typeArgs; entries ]) ->
      DRecord(
        FQTypeName.fromDT sourceTypeName,
        FQTypeName.fromDT runtimeTypeName,
        typeArgs |> D.list ValueType.fromDT,
        entries |> D.dict fromDT |> Map.toList |> RecordFields.ofList
      )

    | DEnum(_,
            _,
            [],
            "DEnum",
            [ sourceTypeName; runtimeTypeName; typeArgs; caseName; fields ]) ->
      DEnum(
        FQTypeName.fromDT sourceTypeName,
        FQTypeName.fromDT runtimeTypeName,
        typeArgs |> D.list ValueType.fromDT,
        D.string caseName,
        fields |> D.list fromDT
      )

    | DEnum(_, _, [], "DApplicable", [ applicable ]) ->
      DApplicable(Applicable.fromDT applicable)

    | DEnum(_, _, [], "DBytes", [ DBytes _ as bytes ]) -> bytes

    | DEnum(_, _, [], "DStreamStub", [ _elemType ]) ->
      Exception.raiseInternal
        "Cannot rebuild a DStream from DStreamStub — streams don't round-trip through the dark-type bridge"
        []

    | _ -> Exception.raiseInternal "Invalid Dval" []




// One-way: nothing constructs instructions Dark-side yet.
module StringSegment =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.RuntimeTypes.stringSegment ()
    )
  let knownType () = KTCustomType(typeName (), [])

  let toDT (s : StringSegment) : Dval =
    let (caseName, fields) =
      match s with
      | Text t -> "Text", [ DString t ]
      | Interpolated r -> "Interpolated", [ DInt32 r ]
    DEnum(typeName (), typeName (), [], caseName, fields)


module Instruction =
  let typeName () =
    FQTypeName.fqPackage (PackageRefs.Type.LanguageTools.RuntimeTypes.instruction ())
  let knownType () = KTCustomType(typeName (), [])

  let private reg (r : Register) : Dval = DInt32 r
  let private regs (rs : List<Register>) : Dval = Dval.list KTInt32 (List.map reg rs)

  let private namedRegs (prs : List<string * Register>) : Dval =
    prs
    |> List.map (fun (n, r) -> DTuple(DString n, reg r, []))
    |> Dval.list (KTTuple(VT.string, VT.int32, []))

  let private regPairs (prs : List<Register * Register>) : Dval =
    prs
    |> List.map (fun (k, v) -> DTuple(reg k, reg v, []))
    |> Dval.list (KTTuple(VT.int32, VT.int32, []))

  let private typeArgs (ts : List<TypeReference>) : Dval =
    ts |> List.map TypeReference.toDT |> Dval.list (TypeReference.knownType ())

  let instructionsTypeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.RuntimeTypes.instructions ()
    )

  let lambdaImplTypeName () =
    FQTypeName.fqPackage (PackageRefs.Type.LanguageTools.RuntimeTypes.lambdaImpl ())

  // Mutually recursive: an instruction can create a lambda, whose body is more instructions.
  let rec toDT (i : Instruction) : Dval =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    let (caseName, fields) =
      match i with
      | LoadVal(r, v) -> "LoadVal", [ reg r; Dval.toDT v ]
      | CopyVal(t, s) -> "CopyVal", [ reg t; reg s ]
      | Or(t, o, skip) ->
        "Or", [ reg t; reg o; skip |> Option.map DInt32 |> Dval.option KTInt32 ]
      | And(t, o, skip) ->
        "And", [ reg t; reg o; skip |> Option.map DInt32 |> Dval.option KTInt32 ]
      | CreateString(t, segs) ->
        "CreateString",
        [ reg t
          segs
          |> List.map StringSegment.toDT
          |> Dval.list (StringSegment.knownType ()) ]
      | CheckLetPatternAndExtractVars(v, p) ->
        "CheckLetPatternAndExtractVars", [ reg v; LetPattern.toDT p ]
      | JumpByIfFalse(n, c) -> "JumpByIfFalse", [ DInt32 n; reg c ]
      | Unwrap(target, source, returns) ->
        "Unwrap",
        [ reg target
          reg source
          returns
          |> Option.map FQTypeName.toDT
          |> Dval.option (FQTypeName.knownType ()) ]
      | JumpBy n -> "JumpBy", [ DInt32 n ]
      | CheckMatchPatternAndExtractVars(v, p, fail) ->
        "CheckMatchPatternAndExtractVars",
        [ reg v; MatchPattern.toDT p; DInt32 fail ]
      | MatchUnmatched v -> "MatchUnmatched", [ reg v ]
      | CreateTuple(t, a, b, rest) ->
        "CreateTuple", [ reg t; reg a; reg b; regs rest ]
      | CreateList(t, items) -> "CreateList", [ reg t; regs items ]
      | CreateDict(t, entries) -> "CreateDict", [ reg t; regPairs entries ]
      | CreateSet(t, items) -> "CreateSet", [ reg t; regs items ]
      | CreateRecord(t, name, targs, fields) ->
        "CreateRecord",
        [ reg t; FQTypeName.toDT name; typeArgs targs; namedRegs fields ]
      | CloneRecordWithUpdates(t, orig, updates) ->
        "CloneRecordWithUpdates", [ reg t; reg orig; namedRegs updates ]
      | GetRecordField(t, r, name) ->
        "GetRecordField", [ reg t; reg r; DString name ]
      | CreateEnum(t, name, targs, case, fields) ->
        "CreateEnum",
        [ reg t; FQTypeName.toDT name; typeArgs targs; DString case; regs fields ]
      | LoadValue(t, name) -> "LoadValue", [ reg t; FQValueName.toDT name ]
      | CreateLambda(t, l) -> "CreateLambda", [ reg t; lambdaImplToDT l ]
      | Apply(t, fnReg, targs, args) ->
        "Apply", [ reg t; reg fnReg; typeArgs targs; regs (NEList.toList args) ]
      | RaiseNRE(names, err) ->
        "RaiseNRE",
        [ names |> List.map DString |> Dval.list KTString
          NameResolutionError.toDT err ]
      | VarNotFound(t, name) -> "VarNotFound", [ reg t; DString name ]
      | CheckIfFirstExprIsUnit(exprId, r) ->
        "CheckIfFirstExprIsUnit", [ DUInt64 exprId; reg r ]
      | TraceExpr(exprId, r) -> "TraceExpr", [ DUInt64 exprId; reg r ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  and instructionsToDT (i : Instructions) : Dval =
    DRecord(
      instructionsTypeName (),
      instructionsTypeName (),
      [],
      RecordFields.ofList
        [ "registerCount", DInt32 i.registerCount
          "instructions", i.instructions |> List.map toDT |> Dval.list (knownType ())
          "resultIn", DInt32 i.resultIn ]
    )

  and lambdaImplToDT (l : LambdaImpl) : Dval =
    DRecord(
      lambdaImplTypeName (),
      lambdaImplTypeName (),
      [],
      RecordFields.ofList
        [ "exprId", DUInt64 l.exprId
          "patterns",
          l.patterns
          |> List.map LetPattern.toDT
          |> Dval.list (LetPattern.knownType ())
          "registersToCloseOver",
          l.registersToCloseOver
          |> List.map (fun (a, b) -> DTuple(DInt32 a, DInt32 b, []))
          |> Dval.list (KTTuple(VT.int32, VT.int32, []))
          "selfRegister", l.selfRegister |> Option.map DInt32 |> Dval.option KTInt32
          "instructions", instructionsToDT l.instructions ]
    )


/// Thin aliases so callers say `Instructions.toDT`. The functions live on `Instruction` because the
/// three types are mutually recursive and F# modules can't be.
module Instructions =
  let typeName () = Instruction.instructionsTypeName ()
  let knownType () = KTCustomType(typeName (), [])
  let toDT (i : Instructions) : Dval = Instruction.instructionsToDT i

module LambdaImpl =
  let typeName () = Instruction.lambdaImplTypeName ()
  let knownType () = KTCustomType(typeName (), [])
  let toDT (l : LambdaImpl) : Dval = Instruction.lambdaImplToDT l


module RuntimeError =
  module Bools =
    let toDT (e : RuntimeError.Bools.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Bools.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Bools.AndOnlySupportsBooleans(gotLeft, gotRight) ->
          "AndOnlySupportsBooleans",
          [ ValueType.toDT gotLeft; ValueType.toDT gotRight ]
        | RuntimeError.Bools.OrOnlySupportsBooleans(gotRight, gotLeft) ->
          "OrOnlySupportsBooleans",
          [ ValueType.toDT gotRight; ValueType.toDT gotLeft ]
        | RuntimeError.Bools.ConditionRequiresBool(actualValueType, actualValue) ->
          "ConditionRequiresBool",
          [ ValueType.toDT actualValueType; Dval.toDT actualValue ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Bools.Error =
      match d with
      | DEnum(_, _, [], "AndOnlySupportsBooleans", [ gotLeft; gotRight ]) ->
        RuntimeError.Bools.AndOnlySupportsBooleans(
          ValueType.fromDT gotLeft,
          ValueType.fromDT gotRight
        )
      | DEnum(_, _, [], "OrOnlySupportsBooleans", [ gotRight; gotLeft ]) ->
        RuntimeError.Bools.OrOnlySupportsBooleans(
          ValueType.fromDT gotRight,
          ValueType.fromDT gotLeft
        )
      | DEnum(_, _, [], "ConditionRequiresBool", [ actualValueType; actualValue ]) ->
        RuntimeError.Bools.ConditionRequiresBool(
          ValueType.fromDT actualValueType,
          Dval.fromDT actualValue
        )
      | _ -> Exception.raiseInternal "Invalid Bools.Error" []

  module BigInts =
    module OutOfRangeKind =
      let toDT (k : RuntimeError.BigInts.OutOfRangeKind) : Dval =
        let typeName =
          FQTypeName.fqPackage (
            PackageRefs
              .Type
              .LanguageTools
              .RuntimeTypes
              .RuntimeError
              .BigInts
              .outOfRangeKind ()
          )

        let (caseName, fields) =
          match k with
          | RuntimeError.BigInts.FloatHasNoInteger -> "FloatHasNoInteger", []
          | RuntimeError.BigInts.FloatOutsideInt64(min, max) ->
            "FloatOutsideInt64", [ DInt64 min; DInt64 max ]
          | RuntimeError.BigInts.ShiftCount max -> "ShiftCount", [ DInt64 max ]
          | RuntimeError.BigInts.Exponent max -> "Exponent", [ DInt64 max ]
          | RuntimeError.BigInts.RepeatCount max -> "RepeatCount", [ DInt64 max ]
          | RuntimeError.BigInts.DateTimeSeconds -> "DateTimeSeconds", []
          | RuntimeError.BigInts.DateTimeMilliseconds -> "DateTimeMilliseconds", []
          | RuntimeError.BigInts.DateTimeTicks -> "DateTimeTicks", []
          | RuntimeError.BigInts.Port(min, max) -> "Port", [ DInt64 min; DInt64 max ]
          | RuntimeError.BigInts.NegativeMaxBodyBytes -> "NegativeMaxBodyBytes", []
          | RuntimeError.BigInts.Int64ToInt32(min, max) ->
            "Int64ToInt32", [ DInt64 min; DInt64 max ]
          | RuntimeError.BigInts.BigIntToInt64(min, max) ->
            "BigIntToInt64", [ DInt64 min; DInt64 max ]
          | RuntimeError.BigInts.BigIntToInt32(min, max) ->
            "BigIntToInt32", [ DInt64 min; DInt64 max ]

        DEnum(typeName, typeName, [], caseName, fields)

      let fromDT (d : Dval) : RuntimeError.BigInts.OutOfRangeKind =
        match d with
        | DEnum(_, _, [], "FloatHasNoInteger", []) ->
          RuntimeError.BigInts.FloatHasNoInteger
        | DEnum(_, _, [], "FloatOutsideInt64", [ DInt64 min; DInt64 max ]) ->
          RuntimeError.BigInts.FloatOutsideInt64(min, max)
        | DEnum(_, _, [], "ShiftCount", [ DInt64 max ]) ->
          RuntimeError.BigInts.ShiftCount max
        | DEnum(_, _, [], "Exponent", [ DInt64 max ]) ->
          RuntimeError.BigInts.Exponent max
        | DEnum(_, _, [], "RepeatCount", [ DInt64 max ]) ->
          RuntimeError.BigInts.RepeatCount max
        | DEnum(_, _, [], "DateTimeSeconds", []) ->
          RuntimeError.BigInts.DateTimeSeconds
        | DEnum(_, _, [], "DateTimeMilliseconds", []) ->
          RuntimeError.BigInts.DateTimeMilliseconds
        | DEnum(_, _, [], "DateTimeTicks", []) -> RuntimeError.BigInts.DateTimeTicks
        | DEnum(_, _, [], "Port", [ DInt64 min; DInt64 max ]) ->
          RuntimeError.BigInts.Port(min, max)
        | DEnum(_, _, [], "NegativeMaxBodyBytes", []) ->
          RuntimeError.BigInts.NegativeMaxBodyBytes
        | DEnum(_, _, [], "Int64ToInt32", [ DInt64 min; DInt64 max ]) ->
          RuntimeError.BigInts.Int64ToInt32(min, max)
        | DEnum(_, _, [], "BigIntToInt64", [ DInt64 min; DInt64 max ]) ->
          RuntimeError.BigInts.BigIntToInt64(min, max)
        | DEnum(_, _, [], "BigIntToInt32", [ DInt64 min; DInt64 max ]) ->
          RuntimeError.BigInts.BigIntToInt32(min, max)
        | _ -> Exception.raiseInternal "Invalid BigInts.OutOfRangeKind" []

    let toDT (e : RuntimeError.BigInts.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.BigInts.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.BigInts.DivideByZeroError -> "DivideByZeroError", []
        | RuntimeError.BigInts.OutOfRange(kind, value) ->
          "OutOfRange", [ OutOfRangeKind.toDT kind; Dval.toDT value ]
        | RuntimeError.BigInts.NegativeExponent -> "NegativeExponent", []
        | RuntimeError.BigInts.NegativeModulus -> "NegativeModulus", []
        | RuntimeError.BigInts.ZeroModulus -> "ZeroModulus", []

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.BigInts.Error =
      match d with
      | DEnum(_, _, [], "DivideByZeroError", []) ->
        RuntimeError.BigInts.DivideByZeroError
      | DEnum(_, _, [], "OutOfRange", [ kind; value ]) ->
        RuntimeError.BigInts.OutOfRange(
          OutOfRangeKind.fromDT kind,
          Dval.fromDT value
        )
      | DEnum(_, _, [], "NegativeExponent", []) ->
        RuntimeError.BigInts.NegativeExponent
      | DEnum(_, _, [], "NegativeModulus", []) ->
        RuntimeError.BigInts.NegativeModulus
      | DEnum(_, _, [], "ZeroModulus", []) -> RuntimeError.BigInts.ZeroModulus
      | _ -> Exception.raiseInternal "Invalid BigInts.Error" []

  module Strings =
    let toDT (e : RuntimeError.Strings.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Strings.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Strings.NonStringInInterpolation(vt, dv) ->
          "NonStringInInterpolation", [ ValueType.toDT vt; Dval.toDT dv ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Strings.Error =
      match d with
      | DEnum(_, _, [], "NonStringInInterpolation", [ vt; dv ]) ->
        RuntimeError.Strings.NonStringInInterpolation(
          ValueType.fromDT vt,
          Dval.fromDT dv
        )
      | _ -> Exception.raiseInternal "Invalid Strings.Error" []

  module Lists =
    let toDT (e : RuntimeError.Lists.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Lists.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Lists.TriedToAddMismatchedData(index,
                                                      expectedType,
                                                      actualType,
                                                      actualValue) ->
          "TriedToAddMismatchedData",
          [ DInt32 index
            ValueType.toDT expectedType
            ValueType.toDT actualType
            Dval.toDT actualValue ]
        | RuntimeError.Lists.CannotSort value -> "CannotSort", [ Dval.toDT value ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Lists.Error =
      match d with
      | DEnum(_,
              _,
              [],
              "TriedToAddMismatchedData",
              [ index; expectedType; actualType; actualValue ]) ->
        RuntimeError.Lists.TriedToAddMismatchedData(
          D.int32 index,
          ValueType.fromDT expectedType,
          ValueType.fromDT actualType,
          Dval.fromDT actualValue
        )
      | DEnum(_, _, [], "CannotSort", [ value ]) ->
        RuntimeError.Lists.CannotSort(Dval.fromDT value)
      | _ -> Exception.raiseInternal "Invalid Lists.Error" []

  module Dicts =
    let toDT (e : RuntimeError.Dicts.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Dicts.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Dicts.TriedToAddMismatchedData(key,
                                                      expectedType,
                                                      actualType,
                                                      actualValue) ->
          "TriedToAddMismatchedData",
          [ Dval.toDT key
            ValueType.toDT expectedType
            ValueType.toDT actualType
            Dval.toDT actualValue ]
        | RuntimeError.Dicts.UnsupportedKeyType(keyType, key) ->
          "UnsupportedKeyType", [ ValueType.toDT keyType; Dval.toDT key ]
        | RuntimeError.Dicts.NaNKey key -> "NaNKey", [ Dval.toDT key ]
        | RuntimeError.Dicts.MismatchedKeyType(expectedType, actualType, actualKey) ->
          "MismatchedKeyType",
          [ ValueType.toDT expectedType
            ValueType.toDT actualType
            Dval.toDT actualKey ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Dicts.Error =
      match d with
      | DEnum(_,
              _,
              [],
              "TriedToAddMismatchedData",
              [ key; expectedType; actualType; actualValue ]) ->
        RuntimeError.Dicts.TriedToAddMismatchedData(
          Dval.fromDT key,
          ValueType.fromDT expectedType,
          ValueType.fromDT actualType,
          Dval.fromDT actualValue
        )
      | DEnum(_, _, [], "UnsupportedKeyType", [ keyType; key ]) ->
        RuntimeError.Dicts.UnsupportedKeyType(
          ValueType.fromDT keyType,
          Dval.fromDT key
        )
      | DEnum(_, _, [], "NaNKey", [ key ]) ->
        RuntimeError.Dicts.NaNKey(Dval.fromDT key)
      | DEnum(_, _, [], "MismatchedKeyType", [ expectedType; actualType; actualKey ]) ->
        RuntimeError.Dicts.MismatchedKeyType(
          ValueType.fromDT expectedType,
          ValueType.fromDT actualType,
          Dval.fromDT actualKey
        )
      | _ -> Exception.raiseInternal "Invalid Dicts.Error" []

  module Sets =
    let toDT (e : RuntimeError.Sets.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Sets.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Sets.TriedToAddMismatchedData(expectedType,
                                                     actualType,
                                                     actualValue) ->
          "TriedToAddMismatchedData",
          [ ValueType.toDT expectedType
            ValueType.toDT actualType
            Dval.toDT actualValue ]
        | RuntimeError.Sets.UnsupportedElementType(elementType, value) ->
          "UnsupportedElementType", [ ValueType.toDT elementType; Dval.toDT value ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Sets.Error =
      match d with
      | DEnum(_,
              _,
              [],
              "TriedToAddMismatchedData",
              [ expectedType; actualType; actualValue ]) ->
        RuntimeError.Sets.TriedToAddMismatchedData(
          ValueType.fromDT expectedType,
          ValueType.fromDT actualType,
          Dval.fromDT actualValue
        )
      | DEnum(_, _, [], "UnsupportedElementType", [ elementType; value ]) ->
        RuntimeError.Sets.UnsupportedElementType(
          ValueType.fromDT elementType,
          Dval.fromDT value
        )
      | _ -> Exception.raiseInternal "Invalid Sets.Error" []

  module Lets =
    let toDT (e : RuntimeError.Lets.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Lets.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Lets.PatternDoesNotMatch(dval, pat) ->
          "PatternDoesNotMatch", [ Dval.toDT dval; LetPattern.toDT pat ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Lets.Error =
      match d with
      | DEnum(_, _, [], "PatternDoesNotMatch", [ dval; pat ]) ->
        RuntimeError.Lets.PatternDoesNotMatch(
          Dval.fromDT dval,
          LetPattern.fromDT pat
        )
      | _ -> Exception.raiseInternal "Invalid Lets.Error" []

  module Matches =
    let toDT (e : RuntimeError.Matches.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Matches.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Matches.MatchUnmatched unmatchedValue ->
          "MatchUnmatched", [ Dval.toDT unmatchedValue ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Matches.Error =
      match d with
      | DEnum(_, _, [], "MatchUnmatched", [ unmatchedValue ]) ->
        RuntimeError.Matches.MatchUnmatched(Dval.fromDT unmatchedValue)
      | _ -> Exception.raiseInternal "Invalid Matches.Error" []

  module Records =
    let toDT (e : RuntimeError.Records.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Records.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Records.CreationTypeNotRecord name ->
          "CreationTypeNotRecord", [ FQTypeName.toDT name ]
        | RuntimeError.Records.CreationEmptyKey -> "CreationEmptyKey", []
        | RuntimeError.Records.CreationMissingField fieldName ->
          "CreationMissingField", [ DString fieldName ]
        | RuntimeError.Records.CreationDuplicateField fieldName ->
          "CreationDuplicateField", [ DString fieldName ]
        | RuntimeError.Records.CreationFieldNotExpected fieldName ->
          "CreationFieldNotExpected", [ DString fieldName ]
        | RuntimeError.Records.CreationFieldOfWrongType(fieldName,
                                                        declaredType,
                                                        expectedType,
                                                        actualType,
                                                        actual) ->
          "CreationFieldOfWrongType",
          [ DString fieldName
            declaredType
            |> C2DT.Option.toDT
              TypeReference.toDT
              (KTCustomType(TypeReference.typeName (), []))
            ValueType.toDT expectedType
            ValueType.toDT actualType
            Dval.toDT actual ]

        | RuntimeError.Records.UpdateNotRecord actualType ->
          "UpdateNotRecord", [ ValueType.toDT actualType ]
        | RuntimeError.Records.UpdateEmptyKey -> "UpdateEmptyKey", []
        | RuntimeError.Records.UpdateDuplicateField fieldName ->
          "UpdateDuplicateField", [ DString fieldName ]
        | RuntimeError.Records.UpdateFieldNotExpected fieldName ->
          "UpdateFieldNotExpected", [ DString fieldName ]
        | RuntimeError.Records.UpdateFieldOfWrongType(fieldName,
                                                      declaredType,
                                                      expectedType,
                                                      actualType,
                                                      actual) ->
          "UpdateFieldOfWrongType",
          [ DString fieldName
            declaredType
            |> C2DT.Option.toDT
              TypeReference.toDT
              (KTCustomType(TypeReference.typeName (), []))
            ValueType.toDT expectedType
            ValueType.toDT actualType
            Dval.toDT actual ]

        | RuntimeError.Records.FieldAccessEmptyFieldName ->
          "FieldAccessEmptyFieldName", []
        | RuntimeError.Records.FieldAccessFieldNotFound fieldName ->
          "FieldAccessFieldNotFound", [ DString fieldName ]
        | RuntimeError.Records.FieldAccessNotRecord actualType ->
          "FieldAccessNotRecord", [ ValueType.toDT actualType ]
        | RuntimeError.Records.FieldAccessTupleIndexOutOfRange(fieldName, length) ->
          "FieldAccessTupleIndexOutOfRange", [ DString fieldName; dintOfInt length ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Records.Error =
      match d with
      | DEnum(_, _, [], "CreationTypeNotRecord", [ name ]) ->
        RuntimeError.Records.CreationTypeNotRecord(FQTypeName.fromDT name)
      | DEnum(_, _, [], "CreationEmptyKey", []) ->
        RuntimeError.Records.CreationEmptyKey
      | DEnum(_, _, [], "CreationMissingField", [ fieldName ]) ->
        RuntimeError.Records.CreationMissingField(D.string fieldName)
      | DEnum(_, _, [], "CreationDuplicateField", [ fieldName ]) ->
        RuntimeError.Records.CreationDuplicateField(D.string fieldName)
      | DEnum(_, _, [], "CreationFieldNotExpected", [ fieldName ]) ->
        RuntimeError.Records.CreationFieldNotExpected(D.string fieldName)
      | DEnum(_,
              _,
              [],
              "CreationFieldOfWrongType",
              [ fieldName; declaredType; expectedType; actualType; actual ]) ->
        RuntimeError.Records.CreationFieldOfWrongType(
          D.string fieldName,
          C2DT.Option.fromDT TypeReference.fromDT declaredType,
          ValueType.fromDT expectedType,
          ValueType.fromDT actualType,
          Dval.fromDT actual
        )

      | DEnum(_, _, [], "UpdateNotRecord", [ actualType ]) ->
        RuntimeError.Records.UpdateNotRecord(ValueType.fromDT actualType)
      | DEnum(_, _, [], "UpdateEmptyKey", []) -> RuntimeError.Records.UpdateEmptyKey
      | DEnum(_, _, [], "UpdateDuplicateField", [ fieldName ]) ->
        RuntimeError.Records.UpdateDuplicateField(D.string fieldName)
      | DEnum(_, _, [], "UpdateFieldNotExpected", [ fieldName ]) ->
        RuntimeError.Records.UpdateFieldNotExpected(D.string fieldName)
      | DEnum(_,
              _,
              [],
              "UpdateFieldOfWrongType",
              [ fieldName; declaredType; expectedType; actualType; actual ]) ->
        RuntimeError.Records.UpdateFieldOfWrongType(
          D.string fieldName,
          C2DT.Option.fromDT TypeReference.fromDT declaredType,
          ValueType.fromDT expectedType,
          ValueType.fromDT actualType,
          Dval.fromDT actual
        )

      | DEnum(_, _, [], "FieldAccessEmptyFieldName", []) ->
        RuntimeError.Records.FieldAccessEmptyFieldName
      | DEnum(_, _, [], "FieldAccessFieldNotFound", [ fieldName ]) ->
        RuntimeError.Records.FieldAccessFieldNotFound(D.string fieldName)
      | DEnum(_, _, [], "FieldAccessNotRecord", [ actualType ]) ->
        RuntimeError.Records.FieldAccessNotRecord(ValueType.fromDT actualType)
      | DEnum(_, _, [], "FieldAccessTupleIndexOutOfRange", [ fieldName; length ]) ->
        RuntimeError.Records.FieldAccessTupleIndexOutOfRange(
          D.string fieldName,
          D.int length
        )
      | _ -> Exception.raiseInternal "Invalid Records.Error" []

  module Enums =
    let toDT (e : RuntimeError.Enums.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Enums.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Enums.ConstructionWrongNumberOfFields(typeName,
                                                             caseName,
                                                             expectedFieldCount,
                                                             actualFieldCount) ->
          "ConstructionWrongNumberOfFields",
          [ FQTypeName.toDT typeName
            DString caseName
            dintOfInt expectedFieldCount
            dintOfInt actualFieldCount ]
        | RuntimeError.Enums.ConstructionCaseNotFound(typeName, caseName) ->
          "ConstructionCaseNotFound", [ FQTypeName.toDT typeName; DString caseName ]
        | RuntimeError.Enums.ConstructionFieldOfWrongType(caseName,
                                                          fieldIndex,
                                                          declaredType,
                                                          expectedType,
                                                          actualType,
                                                          actualValue) ->
          "ConstructionFieldOfWrongType",
          [ DString caseName
            dintOfInt fieldIndex
            declaredType
            |> C2DT.Option.toDT
              TypeReference.toDT
              (KTCustomType(TypeReference.typeName (), []))
            ValueType.toDT expectedType
            ValueType.toDT actualType
            Dval.toDT actualValue ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Enums.Error =
      match d with
      | DEnum(_,
              _,
              [],
              "ConstructionWrongNumberOfFields",
              [ typeName; caseName; expectedFieldCount; actualFieldCount ]) ->
        RuntimeError.Enums.ConstructionWrongNumberOfFields(
          FQTypeName.fromDT typeName,
          D.string caseName,
          D.int expectedFieldCount,
          D.int actualFieldCount
        )
      | DEnum(_, _, [], "ConstructionCaseNotFound", [ typeName; caseName ]) ->
        RuntimeError.Enums.ConstructionCaseNotFound(
          FQTypeName.fromDT typeName,
          D.string caseName
        )
      | DEnum(_,
              _,
              [],
              "ConstructionFieldOfWrongType",
              [ caseName
                fieldIndex
                declaredType
                expectedType
                actualType
                actualValue ]) ->
        RuntimeError.Enums.ConstructionFieldOfWrongType(
          D.string caseName,
          D.int fieldIndex,
          C2DT.Option.fromDT TypeReference.fromDT declaredType,
          ValueType.fromDT expectedType,
          ValueType.fromDT actualType,
          Dval.fromDT actualValue
        )
      | _ -> Exception.raiseInternal "Invalid Enums.Error" []

  module Applications =
    let toDT (e : RuntimeError.Applications.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Applications.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Applications.ExpectedApplicableButNot(actualTyp, actualValue) ->
          "ExpectedApplicableButNot",
          [ ValueType.toDT actualTyp; Dval.toDT actualValue ]

        | RuntimeError.Applications.WrongNumberOfTypeArgsForFn(fn, expected, actual) ->
          "WrongNumberOfTypeArgsForFn",
          [ FQFnName.toDT fn; dintOfInt expected; dintOfInt actual ]
        | RuntimeError.Applications.CannotApplyTypeArgsMoreThanOnce ->
          "CannotApplyTypeArgsMoreThanOnce", []
        | RuntimeError.Applications.TooManyArgsForFn(fn, expected, actual) ->
          "TooManyArgsForFn",
          [ FQFnName.toDT fn; dintOfInt expected; dintOfInt actual ]
        | RuntimeError.Applications.TooFewArgsForFn(fn, expected, actual) ->
          "TooFewArgsForFn",
          [ FQFnName.toDT fn; dintOfInt expected; dintOfInt actual ]
        | RuntimeError.Applications.FnParameterNotExpectedType(fnName,
                                                               paramIndex,
                                                               paramName,
                                                               declaredType,
                                                               expectedType,
                                                               actualType,
                                                               actualValue) ->
          "FnParameterNotExpectedType",
          [ FQFnName.toDT fnName
            dintOfInt paramIndex
            DString paramName
            declaredType
            |> C2DT.Option.toDT
              TypeReference.toDT
              (KTCustomType(TypeReference.typeName (), []))
            ValueType.toDT expectedType
            ValueType.toDT actualType
            Dval.toDT actualValue ]
        | RuntimeError.Applications.FnResultNotExpectedType(fnName,
                                                            declaredType,
                                                            expectedType,
                                                            actualType,
                                                            actualValue) ->
          "FnResultNotExpectedType",
          [ FQFnName.toDT fnName
            declaredType
            |> C2DT.Option.toDT
              TypeReference.toDT
              (KTCustomType(TypeReference.typeName (), []))
            ValueType.toDT expectedType
            ValueType.toDT actualType
            Dval.toDT actualValue ]

        | RuntimeError.Applications.LambdaResultNotExpectedType(fnName,
                                                                paramIndex,
                                                                paramName,
                                                                declaredType,
                                                                expectedType,
                                                                actualType,
                                                                actualValue) ->
          "LambdaResultNotExpectedType",
          [ FQFnName.toDT fnName
            dintOfInt paramIndex
            DString paramName
            declaredType
            |> C2DT.Option.toDT
              TypeReference.toDT
              (KTCustomType(TypeReference.typeName (), []))
            ValueType.toDT expectedType
            ValueType.toDT actualType
            Dval.toDT actualValue ]

        | RuntimeError.Applications.CannotApplyTypeArgsToLambda ->
          "CannotApplyTypeArgsToLambda", []

        | RuntimeError.Applications.TooManyArgsForLambda(lambdaExprId,
                                                         expected,
                                                         actual) ->
          "TooManyArgsForLambda",
          [ DUInt64 lambdaExprId; dintOfInt expected; dintOfInt actual ]

        | RuntimeError.Applications.TooFewArgsForLambda(lambdaExprId,
                                                        expected,
                                                        actual) ->
          "TooFewArgsForLambda",
          [ DUInt64 lambdaExprId; dintOfInt expected; dintOfInt actual ]

        | RuntimeError.Applications.LambdaNotAvailable lambdaExprId ->
          "LambdaNotAvailable", [ DUInt64 lambdaExprId ]

        | RuntimeError.Applications.EffectWhereOnlyComputing fn ->
          "EffectWhereOnlyComputing", [ FQFnName.toDT fn ]


      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Applications.Error =
      match d with
      | DEnum(_, _, [], "ExpectedApplicableButNot", [ actualTyp; actualValue ]) ->
        RuntimeError.Applications.ExpectedApplicableButNot(
          ValueType.fromDT actualTyp,
          Dval.fromDT actualValue
        )

      | DEnum(_, _, [], "WrongNumberOfTypeArgsForFn", [ fn; expected; actual ]) ->
        RuntimeError.Applications.WrongNumberOfTypeArgsForFn(
          FQFnName.fromDT fn,
          D.int expected,
          D.int actual
        )
      | DEnum(_, _, [], "CannotApplyTypeArgsMoreThanOnce", []) ->
        RuntimeError.Applications.CannotApplyTypeArgsMoreThanOnce
      | DEnum(_, _, [], "TooManyArgsForFn", [ fn; expected; actual ]) ->
        RuntimeError.Applications.TooManyArgsForFn(
          FQFnName.fromDT fn,
          D.int expected,
          D.int actual
        )
      | DEnum(_, _, [], "TooFewArgsForFn", [ fn; expected; actual ]) ->
        RuntimeError.Applications.TooFewArgsForFn(
          FQFnName.fromDT fn,
          D.int expected,
          D.int actual
        )
      | DEnum(_,
              _,
              [],
              "FnParameterNotExpectedType",
              [ fnName
                paramIndex
                paramName
                declaredType
                expectedType
                actualType
                actualValue ]) ->
        RuntimeError.Applications.FnParameterNotExpectedType(
          FQFnName.fromDT fnName,
          D.int paramIndex,
          D.string paramName,
          C2DT.Option.fromDT TypeReference.fromDT declaredType,
          ValueType.fromDT expectedType,
          ValueType.fromDT actualType,
          Dval.fromDT actualValue
        )
      | DEnum(_,
              _,
              [],
              "FnResultNotExpectedType",
              [ fnName; declaredType; expectedType; actualType; actualValue ]) ->
        RuntimeError.Applications.FnResultNotExpectedType(
          FQFnName.fromDT fnName,
          C2DT.Option.fromDT TypeReference.fromDT declaredType,
          ValueType.fromDT expectedType,
          ValueType.fromDT actualType,
          Dval.fromDT actualValue
        )

      | DEnum(_,
              _,
              [],
              "LambdaResultNotExpectedType",
              [ fnName
                paramIndex
                paramName
                declaredType
                expectedType
                actualType
                actualValue ]) ->
        RuntimeError.Applications.LambdaResultNotExpectedType(
          FQFnName.fromDT fnName,
          D.int paramIndex,
          D.string paramName,
          C2DT.Option.fromDT TypeReference.fromDT declaredType,
          ValueType.fromDT expectedType,
          ValueType.fromDT actualType,
          Dval.fromDT actualValue
        )

      | DEnum(_, _, [], "CannotApplyTypeArgsToLambda", []) ->
        RuntimeError.Applications.CannotApplyTypeArgsToLambda

      | DEnum(_, _, [], "TooManyArgsForLambda", [ lambdaExprId; expected; actual ]) ->
        RuntimeError.Applications.TooManyArgsForLambda(
          D.uInt64 lambdaExprId,
          D.int expected,
          D.int actual
        )

      | DEnum(_, _, [], "TooFewArgsForLambda", [ lambdaExprId; expected; actual ]) ->
        RuntimeError.Applications.TooFewArgsForLambda(
          D.uInt64 lambdaExprId,
          D.int expected,
          D.int actual
        )

      | DEnum(_, _, [], "LambdaNotAvailable", [ lambdaExprId ]) ->
        RuntimeError.Applications.LambdaNotAvailable(D.uInt64 lambdaExprId)

      | DEnum(_, _, [], "EffectWhereOnlyComputing", [ fn ]) ->
        RuntimeError.Applications.EffectWhereOnlyComputing(FQFnName.fromDT fn)

      | _ -> Exception.raiseInternal "Invalid Applications.Error" []


  module Statements =
    let toDT (e : RuntimeError.Statements.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Statements.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Statements.FirstExpressionMustBeUnit(exprId,
                                                            expectedType,
                                                            actualType,
                                                            actualValue) ->
          "FirstExpressionMustBeUnit",
          [ DUInt64 exprId
            ValueType.toDT expectedType
            ValueType.toDT actualType
            Dval.toDT actualValue ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Statements.Error =
      match d with
      | DEnum(_,
              _,
              [],
              "FirstExpressionMustBeUnit",
              [ exprId; expectedType; actualType; actualValue ]) ->
        RuntimeError.Statements.FirstExpressionMustBeUnit(
          D.uInt64 exprId,
          ValueType.fromDT expectedType,
          ValueType.fromDT actualType,
          Dval.fromDT actualValue
        )
      | _ -> Exception.raiseInternal "Invalid Statements.Error" []


  module Unwraps =
    let toDT (e : RuntimeError.Unwraps.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Unwraps.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Unwraps.GotNone -> "GotNone", []
        | RuntimeError.Unwraps.GotError err -> "GotError", [ Dval.toDT err ]
        | RuntimeError.Unwraps.NonOptionOrResult actual ->
          "NonOptionOrResult", [ Dval.toDT actual ]
        | RuntimeError.Unwraps.UnwrapContainerMismatch actual ->
          "UnwrapContainerMismatch", [ Dval.toDT actual ]
        | RuntimeError.Unwraps.UnwrapOperandNotContainer actual ->
          "UnwrapOperandNotContainer", [ Dval.toDT actual ]
        | RuntimeError.Unwraps.MultipleArgs args ->
          "MultipleArgs",
          [ DList(VT.known (Dval.knownType ()), Items(List.map Dval.toDT args)) ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Unwraps.Error =
      match d with
      | DEnum(_, _, [], "GotNone", []) -> RuntimeError.Unwraps.GotNone
      | DEnum(_, _, [], "GotError", [ err ]) ->
        RuntimeError.Unwraps.GotError(Dval.fromDT err)
      | DEnum(_, _, [], "NonOptionOrResult", [ actual ]) ->
        RuntimeError.Unwraps.NonOptionOrResult(Dval.fromDT actual)
      | DEnum(_, _, [], "UnwrapContainerMismatch", [ actual ]) ->
        RuntimeError.Unwraps.UnwrapContainerMismatch(Dval.fromDT actual)
      | DEnum(_, _, [], "UnwrapOperandNotContainer", [ actual ]) ->
        RuntimeError.Unwraps.UnwrapOperandNotContainer(Dval.fromDT actual)
      | DEnum(_, _, [], "MultipleArgs", [ args ]) ->
        args |> D.list Dval.fromDT |> RuntimeError.Unwraps.MultipleArgs
      | _ -> Exception.raiseInternal "Invalid Unwraps.Error" []

  module Jsons =
    let toDT (e : RuntimeError.Jsons.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Jsons.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Jsons.UnsupportedType actual ->
          "UnsupportedType", [ TypeReference.toDT actual ]
        | RuntimeError.Jsons.CannotSerializeValue(actualValue) ->
          "CannotSerializeValue", [ Dval.toDT actualValue ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Jsons.Error =
      match d with
      | DEnum(_, _, [], "UnsupportedType", [ actual ]) ->
        RuntimeError.Jsons.UnsupportedType(TypeReference.fromDT actual)
      | DEnum(_, _, [], "CannotSerializeValue", [ actualValue ]) ->
        RuntimeError.Jsons.CannotSerializeValue(Dval.fromDT actualValue)
      | _ -> Exception.raiseInternal "Invalid Jsons.Error" []

  module Traits =
    let toDT (e : RuntimeError.Traits.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.Traits.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.Traits.MissingImpl(trait_, self) ->
          "MissingImpl", [ FQTraitName.toDT trait_; ValueType.toDT self ]
        | RuntimeError.Traits.DispatchAmbiguous(trait_, self, candidates) ->
          "DispatchAmbiguous",
          [ FQTraitName.toDT trait_
            ValueType.toDT self
            DList(VT.known (Hash.knownType ()), Items(List.map Hash.toDT candidates)) ]
        | RuntimeError.Traits.MethodAmbiguous(method_, self, traits) ->
          "MethodAmbiguous",
          [ DString method_
            ValueType.toDT self
            DList(
              VT.known (FQTraitName.knownType ()),
              Items(List.map FQTraitName.toDT traits)
            ) ]
        | RuntimeError.Traits.SelfTypeUnknown(trait_, method_) ->
          "SelfTypeUnknown", [ FQTraitName.toDT trait_; DString method_ ]
        | RuntimeError.Traits.NoSuchMethod(trait_, method_) ->
          "NoSuchMethod", [ FQTraitName.toDT trait_; DString method_ ]
        | RuntimeError.Traits.TraitNotFound trait_ ->
          "TraitNotFound", [ FQTraitName.toDT trait_ ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.Traits.Error =
      match d with
      | DEnum(_, _, [], "MissingImpl", [ trait_; self ]) ->
        RuntimeError.Traits.MissingImpl(
          FQTraitName.fromDT trait_,
          ValueType.fromDT self
        )
      | DEnum(_, _, [], "DispatchAmbiguous", [ trait_; self; candidates ]) ->
        RuntimeError.Traits.DispatchAmbiguous(
          FQTraitName.fromDT trait_,
          ValueType.fromDT self,
          D.list Hash.fromDT candidates
        )
      | DEnum(_, _, [], "MethodAmbiguous", [ method_; self; traits ]) ->
        RuntimeError.Traits.MethodAmbiguous(
          D.string method_,
          ValueType.fromDT self,
          D.list FQTraitName.fromDT traits
        )
      | DEnum(_, _, [], "SelfTypeUnknown", [ trait_; method_ ]) ->
        RuntimeError.Traits.SelfTypeUnknown(
          FQTraitName.fromDT trait_,
          D.string method_
        )
      | DEnum(_, _, [], "NoSuchMethod", [ trait_; method_ ]) ->
        RuntimeError.Traits.NoSuchMethod(FQTraitName.fromDT trait_, D.string method_)
      | DEnum(_, _, [], "TraitNotFound", [ trait_ ]) ->
        RuntimeError.Traits.TraitNotFound(FQTraitName.fromDT trait_)
      | _ -> Exception.raiseInternal "Invalid Traits.Error" []

  module CLIs =
    let toDT (e : RuntimeError.CLIs.Error) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.CLIs.error ()
        )

      let (caseName, fields) =
        match e with
        | RuntimeError.CLIs.NoExpressionsToExecute -> "NoExpressionsToExecute", []
        | RuntimeError.CLIs.NonIntReturned actualReturned ->
          "NonIntReturned", [ Dval.toDT actualReturned ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.CLIs.Error =
      match d with
      | DEnum(_, _, [], "NoExpressionsToExecute", []) ->
        RuntimeError.CLIs.NoExpressionsToExecute
      | DEnum(_, _, [], "NonIntReturned", [ actualReturned ]) ->
        RuntimeError.CLIs.NonIntReturned(Dval.fromDT actualReturned)
      | _ -> Exception.raiseInternal "Invalid CLIs.Error" []

  module TrustedCommands =
    let toDT (a : RuntimeError.TrustedCommands.Action) : Dval =
      let typeName =
        FQTypeName.fqPackage (
          PackageRefs
            .Type
            .LanguageTools
            .RuntimeTypes
            .RuntimeError
            .TrustedCommands
            .action ()
        )

      let (caseName, fields) =
        match a with
        | RuntimeError.TrustedCommands.RunApprovals -> "RunApprovals", []
        | RuntimeError.TrustedCommands.EvalApprovals -> "EvalApprovals", []
        | RuntimeError.TrustedCommands.PolicyChanges -> "PolicyChanges", []
        | RuntimeError.TrustedCommands.StoreBackups -> "StoreBackups", []
        | RuntimeError.TrustedCommands.PersonOnlySetting key ->
          "PersonOnlySetting", [ DString key ]

      DEnum(typeName, typeName, [], caseName, fields)

    let fromDT (d : Dval) : RuntimeError.TrustedCommands.Action =
      match d with
      | DEnum(_, _, [], "RunApprovals", []) ->
        RuntimeError.TrustedCommands.RunApprovals
      | DEnum(_, _, [], "EvalApprovals", []) ->
        RuntimeError.TrustedCommands.EvalApprovals
      | DEnum(_, _, [], "PolicyChanges", []) ->
        RuntimeError.TrustedCommands.PolicyChanges
      | DEnum(_, _, [], "StoreBackups", []) ->
        RuntimeError.TrustedCommands.StoreBackups
      | DEnum(_, _, [], "PersonOnlySetting", [ DString key ]) ->
        RuntimeError.TrustedCommands.PersonOnlySetting key
      | _ -> Exception.raiseInternal "Invalid TrustedCommands.Action" []


  let toDT (e : RuntimeError.Error) : Dval =
    let typeName =
      FQTypeName.fqPackage (
        PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.error ()
      )

    let (caseName, fields) =
      match e with
      | RuntimeError.Bool e -> "Bool", [ Bools.toDT e ]
      | RuntimeError.BigInt e -> "BigInt", [ BigInts.toDT e ]
      | RuntimeError.DecimalOutOfRange -> "DecimalOutOfRange", []
      | RuntimeError.String e -> "String", [ Strings.toDT e ]
      | RuntimeError.List e -> "List", [ Lists.toDT e ]
      | RuntimeError.Dict e -> "Dict", [ Dicts.toDT e ]
      | RuntimeError.Set e -> "Set", [ Sets.toDT e ]
      | RuntimeError.Let e -> "Let", [ Lets.toDT e ]
      | RuntimeError.VariableNotFound attemptedVarName ->
        "VariableNotFound", [ DString attemptedVarName ]
      | RuntimeError.EqualityCheckOnIncompatibleTypes(left, right) ->
        "EqualityCheckOnIncompatibleTypes",
        [ ValueType.toDT left; ValueType.toDT right ]
      | RuntimeError.NumericOperationOnIncompatibleTypes(left, right) ->
        "NumericOperationOnIncompatibleTypes",
        [ ValueType.toDT left; ValueType.toDT right ]
      | RuntimeError.IfConditionNotBool(actualValue, actualValueType) ->
        "IfConditionNotBool",
        [ Dval.toDT actualValue; ValueType.toDT actualValueType ]
      | RuntimeError.Match e -> "Match", [ Matches.toDT e ]
      | RuntimeError.ParseTimeNameResolution(names, e) ->
        "ParseTimeNameResolution",
        [ DList(VT.string, Items(names |> List.map DString))
          NameResolutionError.toDT e ]
      | RuntimeError.TypeNotFound name -> "TypeNotFound", [ FQTypeName.toDT name ]
      | RuntimeError.ValueNotFound name -> "ValueNotFound", [ FQValueName.toDT name ]
      | RuntimeError.FnNotFound name -> "FnNotFound", [ FQFnName.toDT name ]
      | RuntimeError.DeprecatedItemHalted target ->
        "DeprecatedItemHalted", [ Hash.toDT target ]
      | RuntimeError.WrongNumberOfTypeArgsForType(fn, expected, actual) ->
        "WrongNumberOfTypeArgsForType",
        [ FQTypeName.toDT fn; dintOfInt expected; dintOfInt actual ]
      | RuntimeError.Record e -> "Record", [ Records.toDT e ]
      | RuntimeError.Enum e -> "Enum", [ Enums.toDT e ]
      | RuntimeError.Apply e -> "Apply", [ Applications.toDT e ]
      | RuntimeError.Statement e -> "Statement", [ Statements.toDT e ]
      | RuntimeError.Unwrap e -> "Unwrap", [ Unwraps.toDT e ]
      | RuntimeError.Json e -> "Json", [ Jsons.toDT e ]
      | RuntimeError.Trait e -> "Trait", [ Traits.toDT e ]
      | RuntimeError.CLI e -> "CLI", [ CLIs.toDT e ]
      | RuntimeError.TrustedCommandOnly action ->
        "TrustedCommandOnly", [ TrustedCommands.toDT action ]
      | RuntimeError.UncaughtException(msg, metadata) ->
        "UncaughtException",
        [ DString msg
          DList(
            VT.tuple VT.string (VT.known (Dval.knownType ())) [],
            Items(
              metadata |> List.map (fun (k, v) -> DTuple(DString k, Dval.toDT v, []))
            )
          ) ]
      | RuntimeError.Condition message -> "Condition", [ DString message ]

    DEnum(typeName, typeName, [], caseName, fields)

  let fromDT (d : Dval) : RuntimeError.Error =
    match d with
    | DEnum(_, _, [], "Bool", [ e ]) -> RuntimeError.Bool(Bools.fromDT e)
    | DEnum(_, _, [], "BigInt", [ e ]) -> RuntimeError.BigInt(BigInts.fromDT e)
    | DEnum(_, _, [], "DecimalOutOfRange", []) -> RuntimeError.DecimalOutOfRange
    | DEnum(_, _, [], "String", [ e ]) -> RuntimeError.String(Strings.fromDT e)
    | DEnum(_, _, [], "List", [ e ]) -> RuntimeError.List(Lists.fromDT e)
    | DEnum(_, _, [], "Dict", [ e ]) -> RuntimeError.Dict(Dicts.fromDT e)
    | DEnum(_, _, [], "Set", [ e ]) -> RuntimeError.Set(Sets.fromDT e)
    | DEnum(_, _, [], "Let", [ e ]) -> RuntimeError.Let(Lets.fromDT e)
    | DEnum(_, _, [], "VariableNotFound", [ DString attemptedVarName ]) ->
      RuntimeError.VariableNotFound attemptedVarName
    | DEnum(_, _, [], "EqualityCheckOnIncompatibleTypes", [ left; right ]) ->
      RuntimeError.EqualityCheckOnIncompatibleTypes(
        ValueType.fromDT left,
        ValueType.fromDT right
      )
    | DEnum(_, _, [], "NumericOperationOnIncompatibleTypes", [ left; right ]) ->
      RuntimeError.NumericOperationOnIncompatibleTypes(
        ValueType.fromDT left,
        ValueType.fromDT right
      )
    | DEnum(_, _, [], "IfConditionNotBool", [ actualValue; actualValueType ]) ->
      RuntimeError.IfConditionNotBool(
        Dval.fromDT actualValue,
        ValueType.fromDT actualValueType
      )
    | DEnum(_, _, [], "Match", [ e ]) -> RuntimeError.Match(Matches.fromDT e)
    | DEnum(_, _, [], "ParseTimeNameResolution", [ names; e ]) ->
      let namesList =
        match names with
        | DList(_, Items(items)) ->
          items
          |> List.map (fun d ->
            match d with
            | DString s -> s
            | _ ->
              Exception.raiseInternal "Invalid name in ParseTimeNameResolution" [])
        | _ -> Exception.raiseInternal "Invalid names in ParseTimeNameResolution" []
      RuntimeError.ParseTimeNameResolution(namesList, NameResolutionError.fromDT e)
    | DEnum(_, _, [], "TypeNotFound", [ name ]) ->
      RuntimeError.TypeNotFound(FQTypeName.fromDT name)
    | DEnum(_, _, [], "ValueNotFound", [ name ]) ->
      RuntimeError.ValueNotFound(FQValueName.fromDT name)
    | DEnum(_, _, [], "FnNotFound", [ name ]) ->
      RuntimeError.FnNotFound(FQFnName.fromDT name)
    | DEnum(_, _, [], "DeprecatedItemHalted", [ target ]) ->
      RuntimeError.DeprecatedItemHalted(Hash.fromDT target)
    | DEnum(_, _, [], "WrongNumberOfTypeArgsForType", [ fn; expected; actual ]) ->
      RuntimeError.WrongNumberOfTypeArgsForType(
        FQTypeName.fromDT fn,
        D.int expected,
        D.int actual
      )
    | DEnum(_, _, [], "Record", [ e ]) -> RuntimeError.Record(Records.fromDT e)
    | DEnum(_, _, [], "Enum", [ e ]) -> RuntimeError.Enum(Enums.fromDT e)
    | DEnum(_, _, [], "Apply", [ e ]) -> RuntimeError.Apply(Applications.fromDT e)
    | DEnum(_, _, [], "Statement", [ e ]) ->
      RuntimeError.Statement(Statements.fromDT e)
    | DEnum(_, _, [], "Unwrap", [ e ]) -> RuntimeError.Unwrap(Unwraps.fromDT e)
    | DEnum(_, _, [], "Json", [ e ]) -> RuntimeError.Json(Jsons.fromDT e)
    | DEnum(_, _, [], "Trait", [ e ]) -> RuntimeError.Trait(Traits.fromDT e)
    | DEnum(_, _, [], "CLI", [ e ]) -> RuntimeError.CLI(CLIs.fromDT e)
    | DEnum(_, _, [], "TrustedCommandOnly", [ action ]) ->
      RuntimeError.TrustedCommandOnly(TrustedCommands.fromDT action)
    | DEnum(_, _, [], "UncaughtException", [ DString msg; DList(_, Items(metadata)) ]) ->
      RuntimeError.UncaughtException(
        msg,
        metadata
        |> List.map (fun d ->
          match d with
          | DTuple(DString k, v, []) -> (k, Dval.fromDT v)
          | _ -> Exception.raiseInternal "Invalid metadata" [])
      )
    | DEnum(_, _, [], "Condition", [ DString message ]) ->
      RuntimeError.Condition message
    | _ -> Exception.raiseInternal "Invalid RuntimeError.Error" [ "d", d ]
