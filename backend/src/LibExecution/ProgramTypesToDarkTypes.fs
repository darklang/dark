module LibExecution.ProgramTypesToDarkTypes

open Prelude

open RuntimeTypes

module PT = ProgramTypes
module VT = ValueType
module D = LibExecution.DvalDecoder
module C2DT = LibExecution.CommonToDarkTypes

/// Check stack space during AST conversion so deep input raises a catchable error.
let private ensureSufficientExecutionStack () : unit =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()


module Sign =
  let typeName = Dval.memoTypeName PackageRefs.Type.LanguageTools.sign

  let toDT (s : Sign) : Dval =
    let (caseName, fields) =
      match s with
      | Positive -> "Positive", []
      | Negative -> "Negative", []
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : Sign =
    match d with
    | DEnum(_, _, [], "Positive", []) -> Positive
    | DEnum(_, _, [], "Negative", []) -> Negative
    | _ -> Exception.raiseInternal "Invalid sign" []


module Hash =
  let typeName = Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.hash

  let knownType () = KTCustomType(typeName (), [])

  let toDT (PT.Hash h) : Dval =
    DEnum(typeName (), typeName (), [], "Hash", [ DString h ])

  let fromDT (d : Dval) : PT.Hash =
    match d with
    | DEnum(_, _, [], "Hash", [ DString h ]) -> PT.Hash h
    | _ -> Exception.raiseInternal "Invalid Hash" []


module ItemLocation =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.itemLocation
  let knownType () = KTCustomType(typeName (), [])

  let toDT (loc : PT.ItemLocation) : Dval =
    let fields =
      RecordFields.ofList
        [ "owner", DString loc.owner
          "modules", DList(VT.string, Items(List.map DString loc.modules))
          "name", DString loc.name ]
    DRecord(typeName (), typeName (), [], fields)

  let fromDT (d : Dval) : PT.ItemLocation =
    match d with
    | DRecord(_, _, _, fields) ->
      { owner = C2DT.ownerField fields
        modules = C2DT.modulesField fields
        name = C2DT.nameField fields }
    | _ -> Exception.raiseInternal "Invalid ItemLocation" []


module ModulePath =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.modulePath
  let knownType () = KTCustomType(typeName (), [])

  let toDT (m : PT.ModulePath) : Dval =
    let fields =
      RecordFields.ofList
        [ "owner", DString m.owner
          "modules", DList(VT.string, Items(List.map DString m.modules)) ]
    DRecord(typeName (), typeName (), [], fields)

  let fromDT (d : Dval) : PT.ModulePath =
    match d with
    | DRecord(_, _, _, fields) ->
      { owner = C2DT.ownerField fields; modules = C2DT.modulesField fields }
    | _ -> Exception.raiseInternal "Invalid ModulePath" []


module PackageLocation =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.packageLocation
  let knownType () = KTCustomType(typeName (), [])

  let toDT (l : PT.PackageLocation) : Dval =
    let (caseName, fields) =
      match l with
      | PT.PackageLocation.Module m -> "Module", [ ModulePath.toDT m ]
      | PT.PackageLocation.Fn i -> "Fn", [ ItemLocation.toDT i ]
      | PT.PackageLocation.Type i -> "Type", [ ItemLocation.toDT i ]
      | PT.PackageLocation.Value i -> "Value", [ ItemLocation.toDT i ]
      | PT.PackageLocation.Trait i -> "Trait", [ ItemLocation.toDT i ]
      | PT.PackageLocation.TraitImpl i -> "TraitImpl", [ ItemLocation.toDT i ]
      | PT.PackageLocation.Test i -> "Test", [ ItemLocation.toDT i ]
      | PT.PackageLocation.Secret i -> "Secret", [ ItemLocation.toDT i ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.PackageLocation =
    match d with
    | DEnum(_, _, [], "Module", [ m ]) ->
      PT.PackageLocation.Module(ModulePath.fromDT m)
    | DEnum(_, _, [], "Fn", [ i ]) -> PT.PackageLocation.Fn(ItemLocation.fromDT i)
    | DEnum(_, _, [], "Type", [ i ]) ->
      PT.PackageLocation.Type(ItemLocation.fromDT i)
    | DEnum(_, _, [], "Value", [ i ]) ->
      PT.PackageLocation.Value(ItemLocation.fromDT i)
    | DEnum(_, _, [], "Trait", [ i ]) ->
      PT.PackageLocation.Trait(ItemLocation.fromDT i)
    | DEnum(_, _, [], "TraitImpl", [ i ]) ->
      PT.PackageLocation.TraitImpl(ItemLocation.fromDT i)
    | DEnum(_, _, [], "Test", [ i ]) ->
      PT.PackageLocation.Test(ItemLocation.fromDT i)
    | DEnum(_, _, [], "Secret", [ i ]) ->
      PT.PackageLocation.Secret(ItemLocation.fromDT i)
    | _ -> Exception.raiseInternal "Invalid PackageLocation" []


module ResolvedName =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.resolvedName
  let knownType (nameValueType : KnownType) : KnownType =
    KTCustomType(typeName (), [ VT.known nameValueType ])

  let toDT
    (nameValueType : KnownType)
    (f : 'p -> Dval)
    (r : PT.ResolvedName<'p>)
    : Dval =
    let name = f r.name
    let location =
      C2DT.Option.toDT ItemLocation.toDT (ItemLocation.knownType ()) r.location
    DRecord(
      typeName (),
      typeName (),
      [ VT.known nameValueType ],
      (RecordFields.ofList [ "name", name; "location", location ])
    )

  let fromDT (f : Dval -> 'a) (d : Dval) : PT.ResolvedName<'a> =
    match d with
    | DRecord(_, _, _, fields) ->
      let name = fields |> D.field "name" |> f
      let location =
        fields |> D.field "location" |> C2DT.Option.fromDT ItemLocation.fromDT
      { name = name; location = location }
    | _ -> Exception.raiseInternal "Invalid ResolvedName" []


module FQTypeName =
  let typeName =
    Dval.memoTypeName
      PackageRefs.Type.LanguageTools.ProgramTypes.FQTypeName.fqTypeName
  let knownType () = KTCustomType(typeName (), [])

  module Package =
    let typeName =
      Dval.memoTypeName
        PackageRefs.Type.LanguageTools.ProgramTypes.FQTypeName.package

    let toDT (u : PT.FQTypeName.Package) : Dval = Hash.toDT u

    let fromDT (d : Dval) : PT.FQTypeName.Package = Hash.fromDT d


  let toDT (u : PT.FQTypeName.FQTypeName) : Dval =
    let (caseName, fields) =
      match u with
      | PT.FQTypeName.Package u -> "Package", [ Package.toDT u ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.FQTypeName.FQTypeName =
    match d with
    | DEnum(_, _, [], "Package", [ u ]) -> PT.FQTypeName.Package(Package.fromDT u)
    | _ -> Exception.raiseInternal "Invalid FQTypeName" []


module FQTraitName =
  let typeName =
    Dval.memoTypeName
      PackageRefs.Type.LanguageTools.ProgramTypes.FQTraitName.fqTraitName
  let knownType () = KTCustomType(typeName (), [])

  module Package =
    let toDT (u : PT.FQTraitName.Package) : Dval = Hash.toDT u
    let fromDT (d : Dval) : PT.FQTraitName.Package = Hash.fromDT d

  let toDT (u : PT.FQTraitName.FQTraitName) : Dval =
    let (caseName, fields) =
      match u with
      | PT.FQTraitName.Package u -> "Package", [ Package.toDT u ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.FQTraitName.FQTraitName =
    match d with
    | DEnum(_, _, [], "Package", [ u ]) -> PT.FQTraitName.Package(Package.fromDT u)
    | _ -> Exception.raiseInternal "Invalid FQTraitName" []


module FQFnName =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.FQFnName.fqFnName
  let knownType () = KTCustomType(typeName (), [])

  module Builtin =
    let typeName =
      Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.FQFnName.builtin

    let toDT (u : PT.FQFnName.Builtin) : Dval =
      let fields =
        RecordFields.ofList [ "name", DString u.name; "version", DInt32 u.version ]
      DRecord(typeName (), typeName (), [], fields)

    let fromDT (d : Dval) : PT.FQFnName.Builtin =
      match d with
      | DRecord(_, _, _, fields) ->
        { name = C2DT.nameField fields; version = C2DT.versionField fields }
      | _ -> Exception.raiseInternal "Invalid FQFnName.Builtin" []

  module Package =
    let toDT (u : PT.FQFnName.Package) : Dval = Hash.toDT u

    let fromDT (d : Dval) : PT.FQFnName.Package = Hash.fromDT d

  module ImplChoice =
    let typeName =
      Dval.memoTypeName
        PackageRefs.Type.LanguageTools.ProgramTypes.FQFnName.implChoice
    let knownType () = KTCustomType(typeName (), [])

    let toDT (c : PT.FQFnName.ImplChoice) : Dval =
      let (caseName, fields) =
        match c with
        | PT.FQFnName.Chosen r ->
          "Chosen", [ ResolvedName.toDT (Hash.knownType ()) Package.toDT r ]
        | PT.FQFnName.FromTypeParam p -> "FromTypeParam", [ DString p ]
        | PT.FQFnName.Unknown -> "Unknown", []
      DEnum(typeName (), typeName (), [], caseName, fields)

    let fromDT (d : Dval) : PT.FQFnName.ImplChoice =
      match d with
      | DEnum(_, _, [], "Chosen", [ r ]) ->
        PT.FQFnName.Chosen(ResolvedName.fromDT Package.fromDT r)
      | DEnum(_, _, [], "FromTypeParam", [ DString p ]) ->
        PT.FQFnName.FromTypeParam p
      | DEnum(_, _, [], "Unknown", []) -> PT.FQFnName.Unknown
      | _ -> Exception.raiseInternal "Invalid FQFnName.ImplChoice" []

  module BoundImpl =
    let typeName =
      Dval.memoTypeName
        PackageRefs.Type.LanguageTools.ProgramTypes.FQFnName.boundImpl
    let knownType () = KTCustomType(typeName (), [])

    let toDT (b : PT.FQFnName.BoundImpl) : Dval =
      DRecord(
        typeName (),
        typeName (),
        [],
        RecordFields.ofList
          [ "param", DString b.param
            "trait_", FQTraitName.Package.toDT b.trait_
            "method_", DString b.method_
            "choice", ImplChoice.toDT b.choice ]
      )

    let fromDT (d : Dval) : PT.FQFnName.BoundImpl =
      match d with
      | DRecord(_, _, _, fields) ->
        { param =
            match RecordFields.tryFind "param" fields with
            | Some(DString p) -> p
            | _ -> Exception.raiseInternal "Invalid BoundImpl.param" []
          trait_ =
            FQTraitName.Package.fromDT (
              RecordFields.tryFind "trait_" fields |> Option.get
            )
          method_ =
            match RecordFields.tryFind "method_" fields with
            | Some(DString m) -> m
            | _ -> Exception.raiseInternal "Invalid BoundImpl.method_" []
          choice =
            ImplChoice.fromDT (RecordFields.tryFind "choice" fields |> Option.get) }
      | _ -> Exception.raiseInternal "Invalid FQFnName.BoundImpl" []

  module TraitMethod =
    let typeName =
      Dval.memoTypeName
        PackageRefs.Type.LanguageTools.ProgramTypes.FQFnName.traitMethod

    let toDT (u : PT.FQFnName.TraitMethod) : Dval =
      let fields =
        RecordFields.ofList
          [ "trait_", FQTraitName.Package.toDT u.trait_
            "method_", DString u.method_
            "implFn", ImplChoice.toDT u.implFn ]
      DRecord(typeName (), typeName (), [], fields)

    let fromDT (d : Dval) : PT.FQFnName.TraitMethod =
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


  let toDT (u : PT.FQFnName.FQFnName) : Dval =
    let (caseName, fields) =
      match u with
      | PT.FQFnName.Builtin u -> "Builtin", [ Builtin.toDT u ]
      | PT.FQFnName.Package u -> "Package", [ Package.toDT u ]
      | PT.FQFnName.TraitMethod tm -> "TraitMethod", [ TraitMethod.toDT tm ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.FQFnName.FQFnName =
    match d with
    | DEnum(_, _, [], "Builtin", [ u ]) -> PT.FQFnName.Builtin(Builtin.fromDT u)
    | DEnum(_, _, [], "Package", [ u ]) -> PT.FQFnName.Package(Package.fromDT u)
    | DEnum(_, _, [], "TraitMethod", [ tm ]) ->
      PT.FQFnName.TraitMethod(TraitMethod.fromDT tm)
    | _ -> Exception.raiseInternal "Invalid FQFnName" []


module FQValueName =
  let typeName =
    Dval.memoTypeName
      PackageRefs.Type.LanguageTools.ProgramTypes.FQValueName.fqValueName
  let knownType () = KTCustomType(typeName (), [])

  module Builtin =
    let typeName =
      Dval.memoTypeName
        PackageRefs.Type.LanguageTools.ProgramTypes.FQValueName.builtin
    let toDT (u : PT.FQValueName.Builtin) : Dval =
      let fields =
        RecordFields.ofList [ "name", DString u.name; "version", DInt32 u.version ]
      DRecord(typeName (), typeName (), [], fields)

    let fromDT (d : Dval) : PT.FQValueName.Builtin =
      match d with
      | DRecord(_, _, _, fields) ->
        { name = C2DT.nameField fields; version = C2DT.versionField fields }
      | _ -> Exception.raiseInternal "Invalid FQValueName.Builtin" []

  module Package =
    let toDT (u : PT.FQValueName.Package) : Dval = Hash.toDT u

    let fromDT (d : Dval) : PT.FQValueName.Package = Hash.fromDT d

  let toDT (u : PT.FQValueName.FQValueName) : Dval =
    let (caseName, fields) =
      match u with
      | PT.FQValueName.Builtin u -> "Builtin", [ Builtin.toDT u ]
      | PT.FQValueName.Package u -> "Package", [ Package.toDT u ]
      | PT.FQValueName.Secret u -> "Secret", [ Package.toDT u ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.FQValueName.FQValueName =
    match d with
    | DEnum(_, _, [], "Builtin", [ u ]) -> PT.FQValueName.Builtin(Builtin.fromDT u)

    | DEnum(_, _, [], "Package", [ u ]) -> PT.FQValueName.Package(Package.fromDT u)

    | DEnum(_, _, [], "Secret", [ u ]) -> PT.FQValueName.Secret(Package.fromDT u)

    | _ -> Exception.raiseInternal "Invalid FQValueName" []


module NameResolutionError =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.nameResolutionError

  let knownType () = KTCustomType(typeName (), [])

  let toDT (e : PT.NameResolutionError) : Dval =
    let (caseName, fields) =
      match e with
      | PT.NameResolutionError.NotFound -> "NotFound", []
      | PT.NameResolutionError.InvalidName -> "InvalidName", []
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.NameResolutionError =
    match d with
    | DEnum(_, _, [], "NotFound", []) -> PT.NameResolutionError.NotFound
    | DEnum(_, _, [], "InvalidName", []) -> PT.NameResolutionError.InvalidName
    | _ -> Exception.raiseInternal "Invalid NameResolutionError" []



module NameResolution =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.nameResolution

  let toDT
    (nameValueType : KnownType)
    (f : 'p -> Dval)
    (nr : PT.NameResolution<'p>)
    : Dval =
    let originalName = DList(VT.string, Items(List.map Dval.string nr.originalName))
    let resolved =
      C2DT.Result.toDT
        (ResolvedName.knownType nameValueType)
        (NameResolutionError.knownType ())
        nr.resolved
        (ResolvedName.toDT nameValueType f)
        NameResolutionError.toDT
    DRecord(
      typeName (),
      typeName (),
      [ VT.known nameValueType ],
      (RecordFields.ofList [ "originalName", originalName; "resolved", resolved ])
    )

  let fromDT (f : Dval -> 'a) (d : Dval) : PT.NameResolution<'a> =
    match d with
    | DRecord(_, _, _, fields) ->
      let originalName = fields |> D.field "originalName" |> D.list D.string
      let resolved =
        C2DT.Result.fromDT
          (ResolvedName.fromDT f)
          (fields |> D.field "resolved")
          NameResolutionError.fromDT
      { originalName = originalName; resolved = resolved }
    | _ -> Exception.raiseInternal "Invalid NameResolution" []


module TypeReference =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.typeReference
  let knownType () = KTCustomType(typeName (), [])

  let rec toDT (t : PT.TypeReference) : Dval =
    ensureSufficientExecutionStack ()
    let (caseName, fields) =
      match t with
      | PT.TVariable name -> "TVariable", [ DString name ]

      | PT.TUnit -> "TUnit", []
      | PT.TBool -> "TBool", []
      | PT.TInt8 -> "TInt8", []
      | PT.TUInt8 -> "TUInt8", []
      | PT.TInt16 -> "TInt16", []
      | PT.TUInt16 -> "TUInt16", []
      | PT.TInt32 -> "TInt32", []
      | PT.TUInt32 -> "TUInt32", []
      | PT.TInt64 -> "TInt64", []
      | PT.TUInt64 -> "TUInt64", []
      | PT.TInt128 -> "TInt128", []
      | PT.TUInt128 -> "TUInt128", []
      | PT.TBigInt -> "TBigInt", []
      | PT.TFloat64 -> "TFloat64", []
      | PT.TFloat32 -> "TFloat32", []
      | PT.TDecimal -> "TDecimal", []
      | PT.TChar -> "TChar", []
      | PT.TString -> "TString", []
      | PT.TDateTime -> "TDateTime", []
      | PT.TUuid -> "TUuid", []
      | PT.TBytes -> "TBytes", []
      | PT.TStream inner -> "TStream", [ toDT inner ]
      | PT.TSecret -> "TSecret", []

      | PT.TList inner -> "TList", [ toDT inner ]

      | PT.TTuple(first, second, theRest) ->
        "TTuple",
        [ toDT first
          toDT second
          DList(VT.known (knownType ()), Items(List.map toDT theRest)) ]

      | PT.TDict(key, value) -> "TDict", [ toDT key; toDT value ]

      | PT.TCustomType(typeName, typeArgs) ->
        "TCustomType",
        [ NameResolution.toDT (FQTypeName.knownType ()) FQTypeName.toDT typeName
          DList(VT.known (knownType ()), Items(List.map toDT typeArgs)) ]

      | PT.TFn(args, ret) ->
        "TFn",
        [ DList(
            VT.known (knownType ()),
            Items(args |> NEList.toList |> List.map toDT)
          )
          toDT ret ]

    DEnum(typeName (), typeName (), [], caseName, fields)

  let rec fromDT (d : Dval) : PT.TypeReference =
    ensureSufficientExecutionStack ()
    match d with
    | DEnum(_, _, [], "TVariable", [ DString name ]) -> PT.TVariable(name)

    | DEnum(_, _, [], "TUnit", []) -> PT.TUnit
    | DEnum(_, _, [], "TBool", []) -> PT.TBool
    | DEnum(_, _, [], "TInt64", []) -> PT.TInt64
    | DEnum(_, _, [], "TUInt64", []) -> PT.TUInt64
    | DEnum(_, _, [], "TInt8", []) -> PT.TInt8
    | DEnum(_, _, [], "TUInt8", []) -> PT.TUInt8
    | DEnum(_, _, [], "TInt16", []) -> PT.TInt16
    | DEnum(_, _, [], "TUInt16", []) -> PT.TUInt16
    | DEnum(_, _, [], "TInt32", []) -> PT.TInt32
    | DEnum(_, _, [], "TUInt32", []) -> PT.TUInt32
    | DEnum(_, _, [], "TInt128", []) -> PT.TInt128
    | DEnum(_, _, [], "TUInt128", []) -> PT.TUInt128
    | DEnum(_, _, [], "TBigInt", []) -> PT.TBigInt
    | DEnum(_, _, [], "TFloat64", []) -> PT.TFloat64
    | DEnum(_, _, [], "TFloat32", []) -> PT.TFloat32
    | DEnum(_, _, [], "TDecimal", []) -> PT.TDecimal
    | DEnum(_, _, [], "TChar", []) -> PT.TChar
    | DEnum(_, _, [], "TString", []) -> PT.TString
    | DEnum(_, _, [], "TDateTime", []) -> PT.TDateTime
    | DEnum(_, _, [], "TUuid", []) -> PT.TUuid
    | DEnum(_, _, [], "TBytes", []) -> PT.TBytes
    | DEnum(_, _, [], "TStream", [ inner ]) -> PT.TStream(fromDT inner)
    | DEnum(_, _, [], "TSecret", []) -> PT.TSecret

    | DEnum(_, _, [], "TList", [ inner ]) -> PT.TList(fromDT inner)

    | DEnum(_, _, [], "TTuple", [ first; second; DList(_vtTODO, Items(theRest)) ]) ->
      PT.TTuple(fromDT first, fromDT second, List.map fromDT theRest)

    | DEnum(_, _, [], "TDict", [ key; value ]) -> PT.TDict(fromDT key, fromDT value)

    | DEnum(_, _, [], "TCustomType", [ typeName; DList(_vtTODO, Items(typeArgs)) ]) ->
      PT.TCustomType(
        NameResolution.fromDT FQTypeName.fromDT typeName,
        List.map fromDT typeArgs
      )

    | DEnum(_, _, [], "TFn", [ DList(_vtTODO, Items(head :: tail)); ret ]) ->
      PT.TFn(NEList.ofList head tail |> NEList.map fromDT, fromDT ret)
    | _ -> Exception.raiseInternal "Invalid TypeReference" []


module LetPattern =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.letPattern
  let knownType () = KTCustomType(typeName (), [])

  let rec toDT (p : PT.LetPattern) : Dval =
    ensureSufficientExecutionStack ()
    let (caseName, fields) =
      match p with
      | PT.LPVariable(id, name) -> "LPVariable", [ DUInt64 id; DString name ]
      | PT.LPWildcard id -> "LPWildcard", [ DUInt64 id ]
      | PT.LPUnit id -> "LPUnit", [ DUInt64 id ]
      | PT.LPTuple(id, first, second, theRest) ->
        "LPTuple",
        [ DUInt64 id
          toDT first
          toDT second
          DList(VT.known (knownType ()), Items(List.map toDT theRest)) ]

    DEnum(typeName (), typeName (), [], caseName, fields)


  let rec fromDT (d : Dval) : PT.LetPattern =
    ensureSufficientExecutionStack ()
    match d with
    | DEnum(_, _, [], "LPVariable", [ DUInt64 id; DString name ]) ->
      PT.LPVariable(id, name)
    | DEnum(_, _, [], "LPWildcard", [ DUInt64 id ]) -> PT.LPWildcard(id)
    | DEnum(_, _, [], "LPUnit", [ DUInt64 id ]) -> PT.LPUnit(id)
    | DEnum(_,
            _,
            [],
            "LPTuple",
            [ DUInt64 id; first; second; DList(_vtTODO, Items(theRest)) ]) ->
      PT.LPTuple(id, fromDT first, fromDT second, List.map fromDT theRest)
    | _ -> Exception.raiseInternal "Invalid LetPattern" []


module MatchPattern =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.matchPattern
  let knownType () = KTCustomType(typeName (), [])

  let rec toDT (p : PT.MatchPattern) : Dval =
    ensureSufficientExecutionStack ()
    let (caseName, fields) =
      match p with
      | PT.MPVariable(id, name) -> "MPVariable", [ DUInt64 id; DString name ]

      | PT.MPUnit id -> "MPUnit", [ DUInt64 id ]
      | PT.MPBool(id, b) -> "MPBool", [ DUInt64 id; DBool b ]
      | PT.MPInt64(id, i) -> "MPInt64", [ DUInt64 id; DInt64 i ]
      | PT.MPInt64Suffixed(id, i) -> "MPInt64Suffixed", [ DUInt64 id; DInt64 i ]
      | PT.MPUInt64(id, i) -> "MPUInt64", [ DUInt64 id; DUInt64 i ]
      | PT.MPInt8(id, i) -> "MPInt8", [ DUInt64 id; DInt8 i ]
      | PT.MPUInt8(id, i) -> "MPUInt8", [ DUInt64 id; DUInt8 i ]
      | PT.MPInt16(id, i) -> "MPInt16", [ DUInt64 id; DInt16 i ]
      | PT.MPUInt16(id, i) -> "MPUInt16", [ DUInt64 id; DUInt16 i ]
      | PT.MPInt32(id, i) -> "MPInt32", [ DUInt64 id; DInt32 i ]
      | PT.MPUInt32(id, i) -> "MPUInt32", [ DUInt64 id; DUInt32 i ]
      | PT.MPInt128(id, i) -> "MPInt128", [ DUInt64 id; DInt128 i ]
      | PT.MPUInt128(id, i) -> "MPUInt128", [ DUInt64 id; DUInt128 i ]
      | PT.MPBigInt(id, i) -> "MPBigInt", [ DUInt64 id; Dval.bigInt i ]
      | PT.MPFloat64(id, sign, whole, remainder) ->

        "MPFloat64", [ DUInt64 id; Sign.toDT sign; DString whole; DString remainder ]
      | PT.MPFloat64Suffixed(id, sign, whole, remainder) ->
        "MPFloat64Suffixed",
        [ DUInt64 id; Sign.toDT sign; DString whole; DString remainder ]
      | PT.MPFloat32(id, sign, whole, remainder) ->
        "MPFloat32", [ DUInt64 id; Sign.toDT sign; DString whole; DString remainder ]
      | PT.MPDecimal(id, d) -> "MPDecimal", [ DUInt64 id; DDecimal d ]
      | PT.MPChar(id, c) -> "MPChar", [ DUInt64 id; DString c ]
      | PT.MPString(id, s) -> "MPString", [ DUInt64 id; DString s ]

      | PT.MPList(id, inner) ->
        "MPList",
        [ DUInt64 id; DList(VT.known (knownType ()), Items(List.map toDT inner)) ]
      | PT.MPListCons(id, head, tail) ->
        "MPListCons", [ DUInt64 id; toDT head; toDT tail ]
      | PT.MPTuple(id, first, second, theRest) ->
        "MPTuple",
        [ DUInt64 id
          toDT first
          toDT second
          DList(VT.known (knownType ()), Items(List.map toDT theRest)) ]
      | PT.MPEnum(id, caseName, fieldPats) ->
        "MPEnum",
        [ DUInt64 id
          DString caseName
          DList(VT.known (knownType ()), Items(List.map toDT fieldPats)) ]

      | PT.MPOr(id, patterns) ->
        let patterns = patterns |> NEList.toList |> List.map toDT
        "MPOr", [ DUInt64 id; DList(VT.known (knownType ()), Items(patterns)) ]

      | PT.MPAs(id, pattern, name) ->
        "MPAs", [ DUInt64 id; toDT pattern; DString name ]

      | PT.MPRecord(id, fields) ->
        let fields =
          fields
          |> List.map (fun (name, pattern) -> DTuple(DString name, toDT pattern, []))
        "MPRecord",
        [ DUInt64 id
          DList(VT.tuple VT.string (VT.known (knownType ())) [], Items(fields)) ]

    DEnum(typeName (), typeName (), [], caseName, fields)

  let rec fromDT (d : Dval) : PT.MatchPattern =
    ensureSufficientExecutionStack ()
    match d with
    | DEnum(_, _, [], "MPVariable", [ DUInt64 id; DString name ]) ->
      PT.MPVariable(id, name)

    | DEnum(_, _, [], "MPUnit", [ DUInt64 id ]) -> PT.MPUnit(id)
    | DEnum(_, _, [], "MPBool", [ DUInt64 id; DBool b ]) -> PT.MPBool(id, b)
    | DEnum(_, _, [], "MPInt64", [ DUInt64 id; DInt64 i ]) -> PT.MPInt64(id, i)
    | DEnum(_, _, [], "MPInt64Suffixed", [ DUInt64 id; DInt64 i ]) ->
      PT.MPInt64Suffixed(id, i)
    | DEnum(_, _, [], "MPUInt64", [ DUInt64 id; DUInt64 i ]) -> PT.MPUInt64(id, i)
    | DEnum(_, _, [], "MPInt8", [ DUInt64 id; DInt8 i ]) -> PT.MPInt8(id, i)
    | DEnum(_, _, [], "MPUInt8", [ DUInt64 id; DUInt8 i ]) -> PT.MPUInt8(id, i)
    | DEnum(_, _, [], "MPInt16", [ DUInt64 id; DInt16 i ]) -> PT.MPInt16(id, i)
    | DEnum(_, _, [], "MPUInt16", [ DUInt64 id; DUInt16 i ]) -> PT.MPUInt16(id, i)
    | DEnum(_, _, [], "MPInt32", [ DUInt64 id; DInt32 i ]) -> PT.MPInt32(id, i)
    | DEnum(_, _, [], "MPUInt32", [ DUInt64 id; DUInt32 i ]) -> PT.MPUInt32(id, i)
    | DEnum(_, _, [], "MPInt128", [ DUInt64 id; DInt128 i ]) -> PT.MPInt128(id, i)
    | DEnum(_, _, [], "MPUInt128", [ DUInt64 id; DUInt128 i ]) -> PT.MPUInt128(id, i)
    | DEnum(_, _, [], "MPBigInt", [ DUInt64 id; (DBigInt _) as intVal ]) ->
      PT.MPBigInt(id, Dval.asBigInt intVal)
    | DEnum(_,
            _,
            [],
            "MPFloat64",
            [ DUInt64 id; sign; DString whole; DString remainder ]) ->
      PT.MPFloat64(id, Sign.fromDT sign, whole, remainder)
    | DEnum(_,
            _,
            [],
            "MPFloat64Suffixed",
            [ DUInt64 id; sign; DString whole; DString remainder ]) ->
      PT.MPFloat64Suffixed(id, Sign.fromDT sign, whole, remainder)
    | DEnum(_,
            _,
            [],
            "MPFloat32",
            [ DUInt64 id; sign; DString whole; DString remainder ]) ->
      PT.MPFloat32(id, Sign.fromDT sign, whole, remainder)
    | DEnum(_, _, [], "MPDecimal", [ DUInt64 id; DDecimal d ]) -> PT.MPDecimal(id, d)
    | DEnum(_, _, [], "MPChar", [ DUInt64 id; DString c ]) -> PT.MPChar(id, c)
    | DEnum(_, _, [], "MPString", [ DUInt64 id; DString s ]) -> PT.MPString(id, s)

    | DEnum(_, _, [], "MPList", [ DUInt64 id; DList(_vtTODO, Items(inner)) ]) ->
      PT.MPList(id, List.map fromDT inner)
    | DEnum(_, _, [], "MPListCons", [ DUInt64 id; head; tail ]) ->
      PT.MPListCons(id, fromDT head, fromDT tail)
    | DEnum(_,
            _,
            [],
            "MPTuple",
            [ DUInt64 id; first; second; DList(_vtTODO, Items(theRest)) ]) ->
      PT.MPTuple(id, fromDT first, fromDT second, List.map fromDT theRest)
    | DEnum(_,
            _,
            [],
            "MPEnum",
            [ DUInt64 id; DString caseName; DList(_vtTODO, Items(fieldPats)) ]) ->
      PT.MPEnum(id, caseName, List.map fromDT fieldPats)

    | DEnum(_, _, [], "MPOr", [ DUInt64 id; DList(_vtTODO, Items(patterns)) ]) ->
      let patterns =
        patterns
        |> List.map fromDT
        |> NEList.ofListUnsafe
          "PT2DT.MatchPattern.fromDT expected at least one pattern in MPOr"
          []
      PT.MPOr(id, patterns)

    | DEnum(_, _, [], "MPAs", [ DUInt64 id; pattern; DString name ]) ->
      PT.MPAs(id, fromDT pattern, name)

    | DEnum(_, _, [], "MPRecord", [ DUInt64 id; DList(_vtTODO, Items(fields)) ]) ->
      let fields =
        fields
        |> List.map (fun field ->
          match field with
          | DTuple(DString name, pattern, []) -> (name, fromDT pattern)
          | _ -> Exception.raiseInternal "Invalid MPRecord field" [])
      PT.MPRecord(id, fields)

    | _ -> Exception.raiseInternal "Invalid MatchPattern" []


module BinaryOperation =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.binaryOperation

  let toDT (b : PT.BinaryOperation) : Dval =
    let (caseName, fields) =
      match b with
      | PT.BinOpAnd -> "BinOpAnd", []
      | PT.BinOpOr -> "BinOpOr", []
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.BinaryOperation =
    match d with
    | DEnum(_, _, [], "BinOpAnd", []) -> PT.BinOpAnd
    | DEnum(_, _, [], "BinOpOr", []) -> PT.BinOpOr
    | _ -> Exception.raiseInternal "Invalid BinaryOperation" []


module InfixFnName =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.infixFnName

  let toDT (i : PT.InfixFnName) : Dval =
    let (caseName, fields) =
      match i with
      | PT.ArithmeticPlus -> "ArithmeticPlus", []
      | PT.ArithmeticMinus -> "ArithmeticMinus", []
      | PT.ArithmeticMultiply -> "ArithmeticMultiply", []
      | PT.ArithmeticDivide -> "ArithmeticDivide", []
      | PT.ArithmeticModulo -> "ArithmeticModulo", []
      | PT.ArithmeticPower -> "ArithmeticPower", []
      | PT.BitwiseAnd -> "BitwiseAnd", []
      | PT.BitwiseOr -> "BitwiseOr", []
      | PT.BitwiseXor -> "BitwiseXor", []
      | PT.ShiftLeft -> "ShiftLeft", []
      | PT.ShiftRight -> "ShiftRight", []
      | PT.ComparisonGreaterThan -> "ComparisonGreaterThan", []
      | PT.ComparisonGreaterThanOrEqual -> "ComparisonGreaterThanOrEqual", []
      | PT.ComparisonLessThan -> "ComparisonLessThan", []
      | PT.ComparisonLessThanOrEqual -> "ComparisonLessThanOrEqual", []
      | PT.ComparisonEquals -> "ComparisonEquals", []
      | PT.ComparisonNotEquals -> "ComparisonNotEquals", []
      | PT.StringConcat -> "StringConcat", []

    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.InfixFnName =
    match d with
    | DEnum(_, _, [], "ArithmeticPlus", []) -> PT.ArithmeticPlus
    | DEnum(_, _, [], "ArithmeticMinus", []) -> PT.ArithmeticMinus
    | DEnum(_, _, [], "ArithmeticMultiply", []) -> PT.ArithmeticMultiply
    | DEnum(_, _, [], "ArithmeticDivide", []) -> PT.ArithmeticDivide
    | DEnum(_, _, [], "ArithmeticModulo", []) -> PT.ArithmeticModulo
    | DEnum(_, _, [], "ArithmeticPower", []) -> PT.ArithmeticPower
    | DEnum(_, _, [], "BitwiseAnd", []) -> PT.BitwiseAnd
    | DEnum(_, _, [], "BitwiseOr", []) -> PT.BitwiseOr
    | DEnum(_, _, [], "BitwiseXor", []) -> PT.BitwiseXor
    | DEnum(_, _, [], "ShiftLeft", []) -> PT.ShiftLeft
    | DEnum(_, _, [], "ShiftRight", []) -> PT.ShiftRight
    | DEnum(_, _, [], "ComparisonGreaterThan", []) -> PT.ComparisonGreaterThan
    | DEnum(_, _, [], "ComparisonGreaterThanOrEqual", []) ->
      PT.ComparisonGreaterThanOrEqual
    | DEnum(_, _, [], "ComparisonLessThan", []) -> PT.ComparisonLessThan
    | DEnum(_, _, [], "ComparisonLessThanOrEqual", []) ->
      PT.ComparisonLessThanOrEqual
    | DEnum(_, _, [], "ComparisonEquals", []) -> PT.ComparisonEquals
    | DEnum(_, _, [], "ComparisonNotEquals", []) -> PT.ComparisonNotEquals
    | DEnum(_, _, [], "StringConcat", []) -> PT.StringConcat
    | _ -> Exception.raiseInternal "Invalid InfixFnName" []


module Infix =
  let typeName = Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.infix

  let toDT (i : PT.Infix) : Dval =
    let (caseName, fields) =
      match i with
      | PT.InfixFnCall infixFnName -> "InfixFnCall", [ InfixFnName.toDT infixFnName ]
      | PT.BinOp binOp -> "BinOp", [ BinaryOperation.toDT binOp ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.Infix =
    match d with
    | DEnum(_, _, [], "InfixFnCall", [ infixFnName ]) ->
      PT.InfixFnCall(InfixFnName.fromDT infixFnName)
    | DEnum(_, _, [], "BinOp", [ binOp ]) -> PT.BinOp(BinaryOperation.fromDT binOp)
    | _ -> Exception.raiseInternal "Invalid Infix" []


module Operator =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.operator

  let fromDT (d : Dval) : PT.Operator =
    match d with
    | DEnum(_, _, [], "OpInfix", [ name ]) -> PT.OpInfix(InfixFnName.fromDT name)
    | DEnum(_, _, [], "OpNegate", []) -> PT.OpNegate
    | DEnum(_, _, [], "OpBitwiseNot", []) -> PT.OpBitwiseNot
    | _ -> Exception.raiseInternal "Invalid Operator" []


module StringSegment =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.stringSegment
  let knownType () = KTCustomType(typeName (), [])

  let toDT (exprToDT : PT.Expr -> Dval) (s : PT.StringSegment) : Dval =
    let (caseName, fields) =
      match s with
      | PT.StringText text -> "StringText", [ DString text ]
      | PT.StringInterpolation expr -> "StringInterpolation", [ exprToDT expr ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (exprFromDT : Dval -> PT.Expr) (d : Dval) : PT.StringSegment =
    match d with
    | DEnum(_, _, [], "StringText", [ DString text ]) -> PT.StringText text
    | DEnum(_, _, [], "StringInterpolation", [ expr ]) ->
      PT.StringInterpolation(exprFromDT expr)
    | _ -> Exception.raiseInternal "Invalid StringSegment" []


module PipeExpr =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.pipeExpr
  let knownType () = KTCustomType(typeName (), [])

  let toDT
    (exprKT : KnownType)
    (exprToDT : PT.Expr -> Dval)
    (s : PT.PipeExpr)
    : Dval =
    let (caseName, fields) =
      match s with
      | PT.EPipeVariable(id, varName, exprs) ->
        "EPipeVariable",
        [ DUInt64 id
          DString varName
          DList(VT.known exprKT, Items(List.map exprToDT exprs)) ]

      | PT.EPipeLambda(id, args, body) ->
        let variables =
          args
          |> NEList.toList
          |> List.map LetPattern.toDT
          |> Dval.list (LetPattern.knownType ())
        "EPipeLambda", [ DUInt64 id; variables; exprToDT body ]

      | PT.EPipeInfix(id, infix, expr, implFn) ->
        "EPipeInfix",
        [ DUInt64 id
          Infix.toDT infix
          exprToDT expr
          FQFnName.ImplChoice.toDT implFn ]

      | PT.EPipeFnCall(id, fnName, typeArgs, args, boundImpls) ->
        "EPipeFnCall",
        [ DUInt64 id
          NameResolution.toDT (FQFnName.knownType ()) FQFnName.toDT fnName
          DList(
            VT.known (TypeReference.knownType ()),
            Items(List.map TypeReference.toDT typeArgs)
          )
          DList(VT.known exprKT, Items(List.map exprToDT args))
          DList(
            VT.known (FQFnName.BoundImpl.knownType ()),
            Items(List.map FQFnName.BoundImpl.toDT boundImpls)
          ) ]

      | PT.EPipeEnum(id, typeName, caseName, fields) ->
        "EPipeEnum",
        [ DUInt64 id
          NameResolution.toDT (FQTypeName.knownType ()) FQTypeName.toDT typeName
          DString caseName
          DList(VT.known exprKT, Items(List.map exprToDT fields)) ]

    DEnum(typeName (), typeName (), [], caseName, fields)


  let fromDT (exprFromDT : Dval -> PT.Expr) (d : Dval) : PT.PipeExpr =
    match d with
    | DEnum(_,
            _,
            [],
            "EPipeVariable",
            [ DUInt64 id; DString varName; DList(_vtTODO, Items(args)) ]) ->
      PT.EPipeVariable(id, varName, args |> List.map exprFromDT)

    | DEnum(_, _, [], "EPipeLambda", [ DUInt64 id; variables; body ]) ->
      let variables =
        match variables with
        | DList(_vtTODO, Items(pats)) ->
          pats
          |> List.map LetPattern.fromDT
          |> NEList.ofListUnsafe
            "PT2DT.PipeExpr.fromDT expected at least one bound variable in EPipeLambda"
            []
        | _ -> Exception.raiseInternal "Invalid variables" []

      PT.EPipeLambda(id, variables, exprFromDT body)

    | DEnum(_, _, [], "EPipeInfix", [ DUInt64 id; infix; expr; implFn ]) ->
      PT.EPipeInfix(
        id,
        Infix.fromDT infix,
        exprFromDT expr,
        FQFnName.ImplChoice.fromDT implFn
      )

    | DEnum(_,
            _,
            [],
            "EPipeFnCall",
            [ DUInt64 id
              fnName
              DList(_vtTODO1, Items(typeArgs))
              DList(_vtTODO2, Items(args))
              DList(_, Items(boundImpls)) ]) ->
      PT.EPipeFnCall(
        id,
        NameResolution.fromDT FQFnName.fromDT fnName,
        List.map TypeReference.fromDT typeArgs,
        List.map exprFromDT args,
        List.map FQFnName.BoundImpl.fromDT boundImpls
      )

    | DEnum(_,
            _,
            [],
            "EPipeEnum",
            [ DUInt64 id; typeName; DString caseName; DList(_vtTODO, Items(fields)) ]) ->
      PT.EPipeEnum(
        id,
        NameResolution.fromDT FQTypeName.fromDT typeName,
        caseName,
        List.map exprFromDT fields
      )

    | _ -> Exception.raiseInternal "Invalid PipeExpr" []


module Expr =
  let typeName = Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.expr
  let knownType () = KTCustomType(typeName (), [])

  let rec toDT (e : PT.Expr) : Dval =
    ensureSufficientExecutionStack ()
    let (caseName, fields) =
      match e with
      | PT.EUnit id -> "EUnit", [ DUInt64 id ]

      // simple data
      | PT.EBool(id, b) -> "EBool", [ DUInt64 id; DBool b ]
      | PT.EInt64(id, i) -> "EInt64", [ DUInt64 id; DInt64 i ]
      | PT.EInt64Suffixed(id, i) -> "EInt64Suffixed", [ DUInt64 id; DInt64 i ]
      | PT.EUInt64(id, i) -> "EUInt64", [ DUInt64 id; DUInt64 i ]
      | PT.EInt8(id, i) -> "EInt8", [ DUInt64 id; DInt8 i ]
      | PT.EUInt8(id, i) -> "EUInt8", [ DUInt64 id; DUInt8 i ]
      | PT.EInt16(id, i) -> "EInt16", [ DUInt64 id; DInt16 i ]
      | PT.EUInt16(id, i) -> "EUInt16", [ DUInt64 id; DUInt16 i ]
      | PT.EInt32(id, i) -> "EInt32", [ DUInt64 id; DInt32 i ]
      | PT.EUInt32(id, i) -> "EUInt32", [ DUInt64 id; DUInt32 i ]
      | PT.EInt128(id, i) -> "EInt128", [ DUInt64 id; DInt128 i ]
      | PT.EUInt128(id, i) -> "EUInt128", [ DUInt64 id; DUInt128 i ]
      | PT.EBigInt(id, i) -> "EBigInt", [ DUInt64 id; Dval.bigInt i ]
      | PT.EFloat64(id, sign, whole, remainder) ->
        "EFloat64", [ DUInt64 id; Sign.toDT sign; DString whole; DString remainder ]
      | PT.EFloat64Suffixed(id, sign, whole, remainder) ->
        "EFloat64Suffixed",
        [ DUInt64 id; Sign.toDT sign; DString whole; DString remainder ]
      | PT.EFloat32(id, sign, whole, remainder) ->
        "EFloat32", [ DUInt64 id; Sign.toDT sign; DString whole; DString remainder ]
      | PT.EDecimal(id, d) -> "EDecimal", [ DUInt64 id; DDecimal d ]

      | PT.EChar(id, c) -> "EChar", [ DUInt64 id; DString c ]
      | PT.EString(id, segments) ->
        "EString",
        [ DUInt64 id
          DList(
            VT.known (StringSegment.knownType ()),
            Items(List.map (StringSegment.toDT toDT) segments)
          ) ]

      // structures of data
      | PT.EList(id, items) ->
        "EList",
        [ DUInt64 id; DList(VT.known (knownType ()), Items(List.map toDT items)) ]

      | PT.EDict(id, pairs) ->
        "EDict",
        [ DUInt64 id
          DList(
            VT.tuple (VT.known (knownType ())) (VT.known (knownType ())) [],
            Items(pairs |> List.map (fun (k, v) -> DTuple(toDT k, toDT v, [])))
          ) ]

      | PT.ETuple(id, first, second, theRest) ->
        "ETuple",
        [ DUInt64 id
          toDT first
          toDT second
          DList(VT.known (knownType ()), Items(List.map toDT theRest)) ]

      | PT.ERecord(id, typeName, typeArgs, fields) ->
        let fields =
          DList(
            VT.tuple VT.string (VT.known (knownType ())) [],
            Items(
              fields
              |> List.map (fun (name, expr) -> DTuple(DString name, toDT expr, []))
            )
          )

        "ERecord",
        [ DUInt64 id
          NameResolution.toDT (FQTypeName.knownType ()) FQTypeName.toDT typeName
          DList(
            VT.known (TypeReference.knownType ()),
            Items(List.map TypeReference.toDT typeArgs)
          )
          fields ]

      | PT.EEnum(id, typeName, typeArgs, caseName, fields) ->
        "EEnum",
        [ DUInt64 id
          NameResolution.toDT (FQTypeName.knownType ()) FQTypeName.toDT typeName
          DList(
            VT.known (TypeReference.knownType ()),
            Items(List.map TypeReference.toDT typeArgs)
          )
          DString caseName
          DList(VT.known (knownType ()), Items(List.map toDT fields)) ]

      // declaring and accessing variables
      | PT.ELet(id, lp, typ, expr, body) ->
        "ELet",
        [ DUInt64 id
          LetPattern.toDT lp
          C2DT.Option.toDT TypeReference.toDT (TypeReference.knownType ()) typ
          toDT expr
          toDT body ]

      | PT.ERecordFieldAccess(id, expr, fieldName) ->
        "ERecordFieldAccess", [ DUInt64 id; toDT expr; DString fieldName ]

      | PT.EVariable(id, varName) -> "EVariable", [ DUInt64 id; DString varName ]

      | PT.EArg(id, index) -> "EArg", [ DUInt64 id; Dval.dint64 (int64 index) ]

      // control flow
      | PT.EIf(id, cond, thenExpr, elseExpr) ->
        "EIf",
        [ DUInt64 id
          toDT cond
          toDT thenExpr
          elseExpr |> Option.map toDT |> Dval.option (knownType ()) ]

      | PT.EMatch(id, arg, cases) ->
        let matchCaseTypeName =
          FQTypeName.fqPackage (
            PackageRefs.Type.LanguageTools.ProgramTypes.matchCase ()
          )
        let cases =
          cases
          |> List.map (fun case ->

            let pattern = MatchPattern.toDT case.pat
            let whenCondition =
              case.whenCondition |> Option.map toDT |> Dval.option (knownType ())
            let expr = toDT case.rhs
            DRecord(
              matchCaseTypeName,
              matchCaseTypeName,
              [],
              RecordFields.ofList
                [ ("pat", pattern)
                  ("whenCondition", whenCondition)
                  ("rhs", expr) ]
            ))
          |> Dval.list (KTCustomType(matchCaseTypeName, []))

        "EMatch", [ DUInt64 id; toDT arg; cases ]

      | PT.EPipe(id, expr, pipeExprs) ->
        "EPipe",
        [ DUInt64 id
          toDT expr
          DList(
            VT.known (PipeExpr.knownType ()),
            Items(List.map (PipeExpr.toDT (knownType ()) toDT) pipeExprs)
          ) ]


      // function calls
      | PT.EInfix(id, infix, lhs, rhs, implFn) ->
        "EInfix",
        [ DUInt64 id
          Infix.toDT infix
          toDT lhs
          toDT rhs
          FQFnName.ImplChoice.toDT implFn ]

      | PT.ELambda(id, pats, body) ->
        let variables =
          DList(
            VT.known (LetPattern.knownType ()),
            Items(pats |> NEList.toList |> List.map LetPattern.toDT)
          )
        "ELambda", [ DUInt64 id; variables; toDT body ]

      | PT.EValue(id, name) ->
        "EValue",
        [ DUInt64 id
          NameResolution.toDT (FQValueName.knownType ()) FQValueName.toDT name ]

      | PT.EApply(id, name, typeArgs, args) ->
        "EApply",
        [ DUInt64 id
          toDT name
          DList(
            VT.known (TypeReference.knownType ()),
            Items(List.map TypeReference.toDT typeArgs)
          )
          DList(
            VT.known (knownType ()),
            Items(args |> NEList.toList |> List.map toDT)
          ) ]

      | PT.EFnName(id, name, boundImpls, typeArgs) ->
        "EFnName",
        [ DUInt64 id
          NameResolution.toDT (FQFnName.knownType ()) FQFnName.toDT name
          DList(
            VT.known (FQFnName.BoundImpl.knownType ()),
            Items(List.map FQFnName.BoundImpl.toDT boundImpls)
          )
          DList(
            VT.known (TypeReference.knownType ()),
            Items(List.map TypeReference.toDT typeArgs)
          ) ]

      | PT.ERecordUpdate(id, record, updates) ->
        let updates =
          DList(
            VT.tuple VT.string (VT.known (knownType ())) [],
            Items(
              updates
              |> NEList.toList
              |> List.map (fun (name, expr) -> DTuple(DString name, toDT expr, []))
            )
          )

        "ERecordUpdate", [ DUInt64 id; toDT record; updates ]

      | PT.EUnwrap(id, operand) -> "EUnwrap", [ DUInt64 id; toDT operand ]

      | PT.EStatement(id, expr, next) ->
        "EStatement", [ DUInt64 id; toDT expr; toDT next ]

      | PT.ESelf id -> "ESelf", [ DUInt64 id ]

    DEnum(typeName (), typeName (), [], caseName, fields)


  let rec fromDT (d : Dval) : PT.Expr =
    ensureSufficientExecutionStack ()
    match d with
    | DEnum(_, _, [], "EUnit", [ DUInt64 id ]) -> PT.EUnit(id)

    // simple data
    | DEnum(_, _, [], "EBool", [ DUInt64 id; DBool b ]) -> PT.EBool(id, b)
    | DEnum(_, _, [], "EInt64", [ DUInt64 id; DInt64 i ]) -> PT.EInt64(id, i)
    | DEnum(_, _, [], "EInt64Suffixed", [ DUInt64 id; DInt64 i ]) ->
      PT.EInt64Suffixed(id, i)
    | DEnum(_, _, [], "EUInt64", [ DUInt64 id; DUInt64 i ]) -> PT.EUInt64(id, i)
    | DEnum(_, _, [], "EInt8", [ DUInt64 id; DInt8 i ]) -> PT.EInt8(id, i)
    | DEnum(_, _, [], "EUInt8", [ DUInt64 id; DUInt8 i ]) -> PT.EUInt8(id, i)
    | DEnum(_, _, [], "EInt16", [ DUInt64 id; DInt16 i ]) -> PT.EInt16(id, i)
    | DEnum(_, _, [], "EUInt16", [ DUInt64 id; DUInt16 i ]) -> PT.EUInt16(id, i)
    | DEnum(_, _, [], "EInt32", [ DUInt64 id; DInt32 i ]) -> PT.EInt32(id, i)
    | DEnum(_, _, [], "EUInt32", [ DUInt64 id; DUInt32 i ]) -> PT.EUInt32(id, i)
    | DEnum(_, _, [], "EInt128", [ DUInt64 id; DInt128 i ]) -> PT.EInt128(id, i)
    | DEnum(_, _, [], "EUInt128", [ DUInt64 id; DUInt128 i ]) -> PT.EUInt128(id, i)
    | DEnum(_, _, [], "EBigInt", [ DUInt64 id; (DBigInt _) as intVal ]) ->
      PT.EBigInt(id, Dval.asBigInt intVal)
    | DEnum(_,
            _,
            [],
            "EFloat64",
            [ DUInt64 id; sign; DString whole; DString remainder ]) ->
      PT.EFloat64(id, Sign.fromDT sign, whole, remainder)
    | DEnum(_,
            _,
            [],
            "EFloat64Suffixed",
            [ DUInt64 id; sign; DString whole; DString remainder ]) ->
      PT.EFloat64Suffixed(id, Sign.fromDT sign, whole, remainder)
    | DEnum(_,
            _,
            [],
            "EFloat32",
            [ DUInt64 id; sign; DString whole; DString remainder ]) ->
      PT.EFloat32(id, Sign.fromDT sign, whole, remainder)
    | DEnum(_, _, [], "EDecimal", [ DUInt64 id; DDecimal d ]) -> PT.EDecimal(id, d)
    | DEnum(_, _, [], "EChar", [ DUInt64 id; DString c ]) -> PT.EChar(id, c)
    | DEnum(_, _, [], "EString", [ DUInt64 id; DList(_vtTODO, Items(segments)) ]) ->
      PT.EString(id, List.map (StringSegment.fromDT fromDT) segments)


    // structures of data
    | DEnum(_, _, [], "EList", [ DUInt64 id; DList(_vtTODO, Items(inner)) ]) ->
      PT.EList(id, List.map fromDT inner)
    | DEnum(_, _, [], "EDict", [ DUInt64 id; DList(_vtTODO, Items(pairsList)) ]) ->
      let pairs =
        pairsList
        |> List.collect (fun pair ->
          match pair with
          | DTuple(k, v, _) -> [ (fromDT k, fromDT v) ]
          | _ -> [])
      PT.EDict(id, pairs)


    | DEnum(_,
            _,
            [],
            "ETuple",
            [ DUInt64 id; first; second; DList(_vtTODO, Items(theRest)) ]) ->
      PT.ETuple(id, fromDT first, fromDT second, List.map fromDT theRest)

    | DEnum(_,
            _,
            [],
            "ERecord",
            [ DUInt64 id
              typeName
              DList(_vtTODOTypeArgs, Items(typeArgs))
              DList(_vtTODO, Items(fieldsList)) ]) ->
      let typeArgs = List.map TypeReference.fromDT typeArgs
      let fields =
        fieldsList
        |> List.collect (fun field ->
          match field with
          | DTuple(DString name, expr, _) -> [ (name, fromDT expr) ]
          | _ -> [])
      PT.ERecord(
        id,
        NameResolution.fromDT FQTypeName.fromDT typeName,
        typeArgs,
        fields
      )


    | DEnum(_,
            _,
            [],
            "EEnum",
            [ DUInt64 id
              typeName
              DList(_vtTODOTypeArgs, Items(typeArgs))
              DString caseName
              DList(_vtTODO, Items(fields)) ]) ->
      let typeArgs = List.map TypeReference.fromDT typeArgs

      PT.EEnum(
        id,
        NameResolution.fromDT FQTypeName.fromDT typeName,
        typeArgs,
        caseName,
        List.map fromDT fields
      )

    // declaring and accessing variables
    | DEnum(_, _, [], "ELet", [ DUInt64 id; lp; typ; expr; body ]) ->
      PT.ELet(
        id,
        LetPattern.fromDT lp,
        C2DT.Option.fromDT TypeReference.fromDT typ,
        fromDT expr,
        fromDT body
      )

    | DEnum(_, _, [], "ERecordFieldAccess", [ DUInt64 id; expr; DString fieldName ]) ->
      PT.ERecordFieldAccess(id, fromDT expr, fieldName)

    | DEnum(_, _, [], "EVariable", [ DUInt64 id; DString varName ]) ->
      PT.EVariable(id, varName)

    | DEnum(_, _, [], "EArg", [ DUInt64 id; index ]) -> PT.EArg(id, D.int index)

    // control flow
    | DEnum(_, _, [], "EIf", [ DUInt64 id; cond; thenExpr; elseExpr ]) ->
      let elseExpr = C2DT.Option.fromDT fromDT elseExpr
      PT.EIf(id, fromDT cond, fromDT thenExpr, elseExpr)

    | DEnum(_, _, [], "EMatch", [ DUInt64 id; arg; DList(_vtTODO, Items(cases)) ]) ->
      let (cases : List<PT.MatchCase>) =
        cases
        |> List.collect (fun case ->
          match case with
          | DRecord(_, _, _, fields) ->
            let whenCondition =
              match RecordFields.tryFind "whenCondition" fields with
              | Some dval -> C2DT.Option.fromDT fromDT dval
              | None -> None
            match
              RecordFields.tryFind "pat" fields, RecordFields.tryFind "rhs" fields
            with
            | Some pat, Some rhs ->
              [ { pat = MatchPattern.fromDT pat
                  whenCondition = whenCondition
                  rhs = fromDT rhs } ]
            | _ -> []
          | _ -> [])
      PT.EMatch(id, fromDT arg, cases)

    | DEnum(_, _, [], "EPipe", [ DUInt64 id; expr; DList(_vtTODO, Items(pipeExprs)) ]) ->
      PT.EPipe(id, fromDT expr, List.map (PipeExpr.fromDT fromDT) pipeExprs)

    // function calls
    | DEnum(_, _, [], "EInfix", [ DUInt64 id; infix; lhs; rhs; implFn ]) ->
      PT.EInfix(
        id,
        Infix.fromDT infix,
        fromDT lhs,
        fromDT rhs,
        FQFnName.ImplChoice.fromDT implFn
      )

    | DEnum(_, _, [], "ELambda", [ DUInt64 id; DList(_vtTODO, Items(pats)); body ]) ->
      let pats =
        pats
        |> List.map LetPattern.fromDT
        |> NEList.ofListUnsafe
          "PT2DT.Expr.fromDT expected at least one bound variable in ELambda"
          []
      PT.ELambda(id, pats, fromDT body)


    | DEnum(_,
            _,
            [],
            "EApply",
            [ DUInt64 id
              name
              DList(_vtTODO1, Items(typeArgs))
              DList(_vtTODO2, Items(args)) ]) ->
      PT.EApply(
        id,
        fromDT name,
        List.map TypeReference.fromDT typeArgs,
        args |> NEList.ofListUnsafe "EApply" [] |> NEList.map fromDT
      )

    | DEnum(_,
            _,
            [],
            "EFnName",
            [ DUInt64 id
              name
              DList(_, Items(boundImpls))
              DList(_, Items(typeArgs)) ]) ->
      PT.EFnName(
        id,
        NameResolution.fromDT FQFnName.fromDT name,
        List.map FQFnName.BoundImpl.fromDT boundImpls,
        List.map TypeReference.fromDT typeArgs
      )

    | DEnum(_,
            _,
            [],
            "ERecordUpdate",
            [ DUInt64 id; record; DList(_vtTODO, Items(head :: tail)) ]) ->
      let updates =
        NEList.ofList head tail
        |> NEList.map (fun update ->
          match update with
          | DTuple(DString name, expr, _) -> (name, fromDT expr)
          | _ ->
            Exception.raiseInternal "Invalid record update" [ "update", update ])
      PT.ERecordUpdate(id, fromDT record, updates)

    | DEnum(_, _, [], "EUnwrap", [ DUInt64 id; operand ]) ->
      PT.EUnwrap(id, fromDT operand)

    | DEnum(_, _, [], "EStatement", [ DUInt64 id; expr; next ]) ->
      PT.EStatement(id, fromDT expr, fromDT next)

    | DEnum(_, _, [], "EValue", [ DUInt64 id; name ]) ->
      PT.EValue(id, NameResolution.fromDT FQValueName.fromDT name)

    | DEnum(_, _, [], "ESelf", [ DUInt64 id ]) -> PT.ESelf(id)

    | e -> Exception.raiseInternal "Invalid Expr" [ "e", e ]



module Deprecation =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.deprecation
  let knownType () = KTCustomType(typeName (), [])

  let toDT
    (innerType : KnownType)
    (inner : 'a -> Dval)
    (d : PT.Deprecation<'a>)
    : Dval =
    let (caseName, fields) =
      match d with
      | PT.Deprecation.NotDeprecated -> "NotDeprecated", []
      | PT.Deprecation.RenamedTo replacement -> "RenamedTo", [ inner replacement ]
      | PT.Deprecation.ReplacedBy replacement -> "ReplacedBy", [ inner replacement ]
      | PT.Deprecation.DeprecatedBecause reason ->
        "DeprecatedBecause", [ DString reason ]
    DEnum(typeName (), typeName (), [ VT.known innerType ], caseName, fields)

  let fromDT (inner : Dval -> 'a) (d : Dval) : PT.Deprecation<'a> =
    match d with
    | DEnum(_, _, _typeArgsDEnumTODO, "NotDeprecated", []) ->
      PT.Deprecation.NotDeprecated
    | DEnum(_, _, _typeArgsDEnumTODO, "RenamedTo", [ replacement ]) ->
      PT.Deprecation.RenamedTo(inner replacement)
    | DEnum(_, _, _typeArgsDEnumTODO, "ReplacedBy", [ replacement ]) ->
      PT.Deprecation.ReplacedBy(inner replacement)
    | DEnum(_, _, _typeArgsDEnumTODO, "DeprecatedBecause", [ DString reason ]) ->
      PT.Deprecation.DeprecatedBecause(reason)
    | _ -> Exception.raiseInternal "Invalid Deprecation" []


module TraitRef =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.traitRef
  let knownType () = KTCustomType(typeName (), [])

  let toDT (t : PT.TraitRef) : Dval =
    DRecord(
      typeName (),
      typeName (),
      [],
      RecordFields.ofList
        [ "trait_",
          NameResolution.toDT (FQTraitName.knownType ()) FQTraitName.toDT t.trait_
          "typeArgs",
          DList(
            VT.known (TypeReference.knownType ()),
            Items(List.map TypeReference.toDT t.typeArgs)
          ) ]
    )

  let fromDT (d : Dval) : PT.TraitRef =
    match d with
    | DRecord(_, _, _, fields) ->
      { trait_ =
          fields |> D.field "trait_" |> NameResolution.fromDT FQTraitName.fromDT
        typeArgs = fields |> D.field "typeArgs" |> D.list TypeReference.fromDT }
    | _ -> Exception.raiseInternal "Invalid TraitRef" []

module Bound =
  let typeName = Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.bound
  let knownType () = KTCustomType(typeName (), [])

  let toDT (b : PT.Bound) : Dval =
    DRecord(
      typeName (),
      typeName (),
      [],
      (RecordFields.ofList
        [ "param", DString b.param; "trait_", TraitRef.toDT b.trait_ ])
    )

  let fromDT (d : Dval) : PT.Bound =
    match d with
    | DRecord(_, _, _, fields) ->
      { param = fields |> D.field "param" |> D.string
        trait_ = fields |> D.field "trait_" |> TraitRef.fromDT }
    | _ -> Exception.raiseInternal "Invalid Bound" []

  let listToDT (bs : List<PT.Bound>) : Dval =
    DList(VT.known (knownType ()), Items(List.map toDT bs))


module TypeDeclaration =
  let typeName =
    Dval.memoTypeName
      PackageRefs.Type.LanguageTools.ProgramTypes.TypeDeclaration.typeDeclaration

  module RecordField =
    let typeName =
      Dval.memoTypeName
        PackageRefs.Type.LanguageTools.ProgramTypes.TypeDeclaration.recordField
    let knownType () = KTCustomType(typeName (), [])

    let toDT (rf : PT.TypeDeclaration.RecordField) : Dval =
      let fields =
        RecordFields.ofList
          [ "name", DString rf.name
            "typ", TypeReference.toDT rf.typ
            "description", DString rf.description ]
      DRecord(typeName (), typeName (), [], fields)

    let fromDT (d : Dval) : PT.TypeDeclaration.RecordField =
      match d with
      | DRecord(_, _, _, fields) ->
        { name = fields |> D.field "name" |> D.string
          typ = fields |> D.field "typ" |> TypeReference.fromDT
          description = fields |> D.field "description" |> D.string }
      | _ -> Exception.raiseInternal "Invalid RecordField" []

  module EnumField =
    let typeName =
      Dval.memoTypeName
        PackageRefs.Type.LanguageTools.ProgramTypes.TypeDeclaration.enumField
    let knownType () = KTCustomType(typeName (), [])

    let toDT (ef : PT.TypeDeclaration.EnumField) : Dval =
      let fields =
        RecordFields.ofList
          [ "typ", TypeReference.toDT ef.typ
            "label", ef.label |> Option.map DString |> Dval.option KTString
            "description", DString ef.description ]
      DRecord(typeName (), typeName (), [], fields)

    let fromDT (d : Dval) : PT.TypeDeclaration.EnumField =
      match d with
      | DRecord(_, _, _, fields) ->
        { typ = fields |> D.field "typ" |> TypeReference.fromDT
          label =
            match RecordFields.tryFind "label" fields with
            | Some dval ->
              match C2DT.Option.fromDT (fun d -> d) dval with
              | Some(DString s) -> Some s
              | Some _ -> Exception.raiseInternal "Expected label to be a string" []
              | None -> None
            | None -> None
          description = fields |> D.field "description" |> D.string }
      | _ -> Exception.raiseInternal "Invalid EnumField" []


  module EnumCase =
    let typeName =
      Dval.memoTypeName
        PackageRefs.Type.LanguageTools.ProgramTypes.TypeDeclaration.enumCase
    let knownType () = KTCustomType(typeName (), [])

    let toDT (ec : PT.TypeDeclaration.EnumCase) : Dval =
      let fields =
        RecordFields.ofList
          [ "name", DString ec.name
            "fields",
            (DList(
              VT.known (EnumField.knownType ()),
              Items(List.map EnumField.toDT ec.fields)
            ))
            "description", DString ec.description ]
      DRecord(typeName (), typeName (), [], fields)

    let fromDT (d : Dval) : PT.TypeDeclaration.EnumCase =
      match d with
      | DRecord(_, _, _, fields) ->
        { name = fields |> D.field "name" |> D.string
          fields = fields |> D.field "fields" |> D.list EnumField.fromDT
          description = fields |> D.field "description" |> D.string }

      | _ -> Exception.raiseInternal "Invalid EnumCase" []


  module Definition =
    let typeName =
      Dval.memoTypeName
        PackageRefs.Type.LanguageTools.ProgramTypes.TypeDeclaration.definition

    let toDT (d : PT.TypeDeclaration.Definition) : Dval =
      let (caseName, fields) =
        match d with
        | PT.TypeDeclaration.Alias typeRef -> "Alias", [ TypeReference.toDT typeRef ]

        | PT.TypeDeclaration.Record fields ->
          "Record",
          [ DList(
              VT.known (RecordField.knownType ()),
              Items(fields |> NEList.toList |> List.map RecordField.toDT)
            ) ]

        | PT.TypeDeclaration.Enum cases ->
          "Enum",
          [ DList(
              VT.known (EnumCase.knownType ()),
              Items(cases |> NEList.toList |> List.map EnumCase.toDT)
            ) ]
      DEnum(typeName (), typeName (), [], caseName, fields)

    let fromDT (d : Dval) : PT.TypeDeclaration.Definition =
      match d with
      | DEnum(_, _, [], "Alias", [ typeRef ]) ->
        PT.TypeDeclaration.Alias(TypeReference.fromDT typeRef)

      | DEnum(_,
              _,
              [],
              "Record",
              [ DList(_vtTODO, Items(firstField :: additionalFields)) ]) ->
        PT.TypeDeclaration.Record(
          NEList.ofList firstField additionalFields |> NEList.map RecordField.fromDT
        )

      | DEnum(_,
              _,
              [],
              "Enum",
              [ DList(_vtTODO, Items(firstCase :: additionalCases)) ]) ->
        PT.TypeDeclaration.Enum(
          NEList.ofList firstCase additionalCases |> NEList.map EnumCase.fromDT
        )

      | _ -> Exception.raiseInternal "Invalid TypeDeclaration.Definition" []


  let toDT (td : PT.TypeDeclaration.T) : Dval =
    let fields =
      RecordFields.ofList
        [ "typeParams", DList(VT.string, Items(List.map DString td.typeParams))
          "bounds", Bound.listToDT td.bounds
          "definition", Definition.toDT td.definition ]
    DRecord(typeName (), typeName (), [], fields)

  let fromDT (d : Dval) : PT.TypeDeclaration.T =
    match d with
    | DRecord(_, _, _, fields) ->
      { typeParams = fields |> D.field "typeParams" |> D.list D.string
        bounds = fields |> D.field "bounds" |> D.list Bound.fromDT
        definition = fields |> D.field "definition" |> Definition.fromDT }
    | _ -> Exception.raiseInternal "Invalid TypeDeclaration" []


// -- Package stuff -- //

module PackageType =
  let typeName =
    Dval.memoTypeName
      PackageRefs.Type.LanguageTools.ProgramTypes.PackageType.packageType

  let toDT (p : PT.PackageType.PackageType) : Dval =
    let fields =
      RecordFields.ofList
        [ "hash", Hash.toDT p.hash
          "declaration", TypeDeclaration.toDT p.declaration
          "description", DString p.description ]
    DRecord(typeName (), typeName (), [], fields)


  let fromDT (d : Dval) : PT.PackageType.PackageType =
    match d with
    | DRecord(_, _, _, fields) ->
      { hash = fields |> D.field "hash" |> Hash.fromDT
        declaration = fields |> D.field "declaration" |> TypeDeclaration.fromDT
        description = fields |> D.field "description" |> D.string }
    | _ -> Exception.raiseInternal "Invalid PackageType" []


module PackageValue =
  let typeName =
    Dval.memoTypeName
      PackageRefs.Type.LanguageTools.ProgramTypes.PackageValue.packageValue

  let toDT (p : PT.PackageValue.PackageValue) : Dval =
    let fields =
      RecordFields.ofList
        [ "hash", Hash.toDT p.hash
          "body", Expr.toDT p.body
          "description", DString p.description
          "typ",
          p.typ
          |> Option.map TypeReference.toDT
          |> Dval.option (TypeReference.knownType ()) ]
    DRecord(typeName (), typeName (), [], fields)

  let fromDT (d : Dval) : PT.PackageValue.PackageValue =
    match d with
    | DRecord(_, _, _, fields) ->
      { hash = fields |> D.field "hash" |> Hash.fromDT
        body = fields |> D.field "body" |> Expr.fromDT
        description = fields |> D.field "description" |> D.string
        typ = fields |> D.field "typ" |> C2DT.Option.fromDT TypeReference.fromDT }
    | _ -> Exception.raiseInternal "Invalid PackageValue" []


module PackageFn =
  module Parameter =
    let typeName () =
      FQTypeName.fqPackage (
        PackageRefs.Type.LanguageTools.ProgramTypes.PackageFn.parameter ()
      )

    let knownType () = KTCustomType(typeName (), [])

    let toDT (p : PT.PackageFn.Parameter) : Dval =
      let fields =
        [ "name", DString p.name
          "typ", TypeReference.toDT p.typ
          "description", DString p.description ]
      DRecord(typeName (), typeName (), [], RecordFields.ofList fields)


    let fromDT (d : Dval) : PT.PackageFn.Parameter =
      match d with
      | DRecord(_, _, _, fields) ->
        { name = fields |> D.field "name" |> D.string
          typ = fields |> D.field "typ" |> TypeReference.fromDT
          description = fields |> D.field "description" |> D.string }
      | _ -> Exception.raiseInternal "Invalid PackageFn.Parameter" []


  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.ProgramTypes.PackageFn.packageFn ()
    )

  let toDT (p : PT.PackageFn.PackageFn) : Dval =
    let fields =
      [ ("hash", Hash.toDT p.hash)
        ("body", Expr.toDT p.body)
        ("typeParams", DList(VT.string, Items(List.map DString p.typeParams)))
        ("parameters",
         DList(
           VT.known (Parameter.knownType ()),
           Items(p.parameters |> NEList.toList |> List.map Parameter.toDT)
         ))
        ("returnType", TypeReference.toDT p.returnType)
        ("description", DString p.description)
        ("bounds", Bound.listToDT p.bounds) ]

    DRecord(typeName (), typeName (), [], RecordFields.ofList fields)


  let fromDT (d : Dval) : PT.PackageFn.PackageFn =
    match d with
    | DRecord(_, _, _, fields) ->
      { hash = fields |> D.field "hash" |> Hash.fromDT
        body = fields |> D.field "body" |> Expr.fromDT
        typeParams = fields |> D.field "typeParams" |> D.list D.string
        parameters =
          fields
          |> D.field "parameters"
          |> D.list Parameter.fromDT
          |> NEList.ofListUnsafe "PackageFn.fromDT" []
        returnType = fields |> D.field "returnType" |> TypeReference.fromDT
        description = fields |> D.field "description" |> D.string
        bounds = fields |> D.field "bounds" |> D.list Bound.fromDT }
    | _ -> Exception.raiseInternal "Invalid PackageFn" []


module PackageTest =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.ProgramTypes.PackageTest.packageTest ()
    )

  module ExpectedError =
    let typeName () =
      FQTypeName.fqPackage (
        PackageRefs.Type.LanguageTools.ProgramTypes.PackageTest.expectedError ()
      )

    let knownType () = KTCustomType(typeName (), [])

    let toDT (expected : PT.ExpectedError) : Dval =
      let caseName, message =
        match expected with
        | PT.ExpectedError.RuntimeError message -> "RuntimeError", message
      DEnum(typeName (), typeName (), [], caseName, [ DString message ])

    let fromDT (d : Dval) : PT.ExpectedError =
      match d with
      | DEnum(_, _, [], "RuntimeError", [ DString message ]) ->
        PT.ExpectedError.RuntimeError message
      | _ -> Exception.raiseInternal "Invalid test expected error" []

  let toDT (test : PT.PackageTest.PackageTest) : Dval =
    let fields =
      [ "hash", Hash.toDT test.hash
        "body", Expr.toDT test.body
        "description", DString test.description
        "expectedError",
        test.expectedError
        |> Option.map ExpectedError.toDT
        |> Dval.option (ExpectedError.knownType ()) ]
    DRecord(typeName (), typeName (), [], RecordFields.ofList fields)

  let fromDT (d : Dval) : PT.PackageTest.PackageTest =
    match d with
    | DRecord(_, _, _, fields) ->
      { hash = fields |> D.field "hash" |> Hash.fromDT
        body = fields |> D.field "body" |> Expr.fromDT
        description = fields |> D.field "description" |> D.string
        expectedError =
          fields
          |> D.field "expectedError"
          |> C2DT.Option.fromDT ExpectedError.fromDT }
    | _ -> Exception.raiseInternal "Invalid PackageTest" []


module PackageSecret =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.ProgramTypes.PackageSecret.packageSecret ()
    )

  module Kind =
    let typeName () =
      FQTypeName.fqPackage (
        PackageRefs.Type.LanguageTools.ProgramTypes.PackageSecret.kind ()
      )

    let toDT (k : LibExecution.HostSecrets.Kind) : Dval =
      let case =
        match k with
        | LibExecution.HostSecrets.Text -> "Text"
        | LibExecution.HostSecrets.Bytes -> "Bytes"
        | LibExecution.HostSecrets.Json -> "Json"
      DEnum(typeName (), typeName (), [], case, [])

    let fromDT (d : Dval) : LibExecution.HostSecrets.Kind =
      match d with
      | DEnum(_, _, [], "Text", []) -> LibExecution.HostSecrets.Text
      | DEnum(_, _, [], "Bytes", []) -> LibExecution.HostSecrets.Bytes
      | DEnum(_, _, [], "Json", []) -> LibExecution.HostSecrets.Json
      | _ -> Exception.raiseInternal "Invalid PackageSecret.Kind" []

  let toDT (s : PT.PackageSecret.PackageSecret) : Dval =
    let fields =
      [ "hash", Hash.toDT s.hash
        "description", DString s.description
        "key", DUuid s.key
        "kind", Kind.toDT s.kind ]
    DRecord(typeName (), typeName (), [], RecordFields.ofList fields)

  let fromDT (d : Dval) : PT.PackageSecret.PackageSecret =
    match d with
    | DRecord(_, _, _, fields) ->
      { hash = fields |> D.field "hash" |> Hash.fromDT
        description = fields |> D.field "description" |> D.string
        key = fields |> D.field "key" |> D.uuid
        kind = fields |> D.field "kind" |> Kind.fromDT }
    | _ -> Exception.raiseInternal "Invalid PackageSecret" []



module Trait =
  module Method =
    let typeName =
      Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.Trait.method_
    let knownType () = KTCustomType(typeName (), [])

    let toDT (m : PT.Trait.Method) : Dval =
      let fields =
        [ "name", DString m.name
          "typeParams", DList(VT.string, Items(List.map DString m.typeParams))
          "bounds", Bound.listToDT m.bounds
          "parameters",
          DList(
            VT.known (PackageFn.Parameter.knownType ()),
            Items(m.parameters |> NEList.toList |> List.map PackageFn.Parameter.toDT)
          )
          "returnType", TypeReference.toDT m.returnType
          "description", DString m.description ]
      DRecord(typeName (), typeName (), [], RecordFields.ofList fields)

    let fromDT (d : Dval) : PT.Trait.Method =
      match d with
      | DRecord(_, _, _, fields) ->
        { name = fields |> D.field "name" |> D.string
          typeParams = fields |> D.field "typeParams" |> D.list D.string
          bounds = fields |> D.field "bounds" |> D.list Bound.fromDT
          parameters =
            fields
            |> D.field "parameters"
            |> D.list PackageFn.Parameter.fromDT
            |> NEList.ofListUnsafe "Trait.Method.fromDT" []
          returnType = fields |> D.field "returnType" |> TypeReference.fromDT
          description = fields |> D.field "description" |> D.string }
      | _ -> Exception.raiseInternal "Invalid Trait.Method" []

  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.Trait.trait_
  let knownType () = KTCustomType(typeName (), [])

  let toDT (t : PT.Trait.Trait) : Dval =
    let fields =
      RecordFields.ofList
        [ "hash", Hash.toDT t.hash
          "typeParams",
          DList(VT.string, Items(t.typeParams |> NEList.toList |> List.map DString))
          "bounds", Bound.listToDT t.bounds
          "methods",
          (DList(
            VT.known (Method.knownType ()),
            Items(t.methods |> NEList.toList |> List.map Method.toDT)
          ))
          "description", DString t.description ]
    DRecord(typeName (), typeName (), [], fields)

  let fromDT (d : Dval) : PT.Trait.Trait =
    match d with
    | DRecord(_, _, _, fields) ->
      { hash = fields |> D.field "hash" |> Hash.fromDT
        typeParams =
          fields
          |> D.field "typeParams"
          |> D.list D.string
          |> NEList.ofListUnsafe "Trait.fromDT" []
        bounds = fields |> D.field "bounds" |> D.list Bound.fromDT
        methods =
          fields
          |> D.field "methods"
          |> D.list Method.fromDT
          |> NEList.ofListUnsafe "Trait.fromDT" []
        description = fields |> D.field "description" |> D.string }
    | _ -> Exception.raiseInternal "Invalid Trait" []


module TraitImpl =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.TraitImpl.traitImpl
  let knownType () = KTCustomType(typeName (), [])

  let toDT (i : PT.TraitImpl.TraitImpl) : Dval =
    let fields =
      RecordFields.ofList
        [ "hash", Hash.toDT i.hash
          "trait_",
          NameResolution.toDT (FQTraitName.knownType ()) FQTraitName.toDT i.trait_
          "traitTypeArgs",
          (DList(
            VT.known (TypeReference.knownType ()),
            Items(List.map TypeReference.toDT i.traitTypeArgs)
          ))
          "self", TypeReference.toDT i.self
          "typeParams", DList(VT.string, Items(List.map DString i.typeParams))
          "bounds", Bound.listToDT i.bounds
          "methods",
          (DList(
            VT.known (
              KTTuple(
                VT.string,
                VT.known (
                  KTCustomType(
                    NameResolution.typeName (),
                    [ VT.known (FQFnName.knownType ()) ]
                  )
                ),
                []
              )
            ),
            Items(
              i.methods
              |> List.map (fun (m, nr) ->
                DTuple(
                  DString m,
                  NameResolution.toDT (FQFnName.knownType ()) FQFnName.toDT nr,
                  []
                ))
            )
          ))
          "description", DString i.description ]
    DRecord(typeName (), typeName (), [], fields)

  let fromDT (d : Dval) : PT.TraitImpl.TraitImpl =
    match d with
    | DRecord(_, _, _, fields) ->
      { hash = fields |> D.field "hash" |> Hash.fromDT
        trait_ =
          fields |> D.field "trait_" |> NameResolution.fromDT FQTraitName.fromDT
        traitTypeArgs =
          fields |> D.field "traitTypeArgs" |> D.list TypeReference.fromDT
        self = fields |> D.field "self" |> TypeReference.fromDT
        typeParams = fields |> D.field "typeParams" |> D.list D.string
        bounds = fields |> D.field "bounds" |> D.list Bound.fromDT
        methods =
          fields
          |> D.field "methods"
          |> D.list (fun d ->
            match d with
            | DTuple(DString m, nr, []) ->
              (m, NameResolution.fromDT FQFnName.fromDT nr)
            | _ -> Exception.raiseInternal "Invalid Impl method" [])
        description = fields |> D.field "description" |> D.string }
    | _ -> Exception.raiseInternal "Invalid Impl" []


module ItemKind =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.itemKind
  let knownType () = KTCustomType(typeName (), [])

  let toDT (k : PT.ItemKind) : Dval =
    let (caseName, fields) =
      match k with
      | PT.ItemKind.Fn -> "Fn", []
      | PT.ItemKind.Type -> "Type", []
      | PT.ItemKind.Value -> "Value", []
      | PT.ItemKind.Trait -> "Trait", []
      | PT.ItemKind.TraitImpl -> "TraitImpl", []
      | PT.ItemKind.Test -> "Test", []
      | PT.ItemKind.Secret -> "Secret", []
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.ItemKind =
    match d with
    | DEnum(_, _, [], "Fn", []) -> PT.ItemKind.Fn
    | DEnum(_, _, [], "Type", []) -> PT.ItemKind.Type
    | DEnum(_, _, [], "Value", []) -> PT.ItemKind.Value
    | DEnum(_, _, [], "Trait", []) -> PT.ItemKind.Trait
    | DEnum(_, _, [], "TraitImpl", []) -> PT.ItemKind.TraitImpl
    | DEnum(_, _, [], "Test", []) -> PT.ItemKind.Test
    | DEnum(_, _, [], "Secret", []) -> PT.ItemKind.Secret
    | _ -> Exception.raiseInternal "Invalid ItemKind" []


module Reference =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.reference
  let knownType () = KTCustomType(typeName (), [])

  let toDT (r : PT.Reference) : Dval =
    let (caseName, fields) =
      match r with
      | PT.PackageType h -> "PackageType", [ Hash.toDT h ]
      | PT.PackageValue h -> "PackageValue", [ Hash.toDT h ]
      | PT.PackageFn h -> "PackageFn", [ Hash.toDT h ]
      | PT.PackageTrait h -> "PackageTrait", [ Hash.toDT h ]
      | PT.PackageTraitImpl h -> "PackageTraitImpl", [ Hash.toDT h ]
      | PT.PackageTest h -> "PackageTest", [ Hash.toDT h ]
      | PT.PackageSecret h -> "PackageSecret", [ Hash.toDT h ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.Reference =
    match d with
    | DEnum(_, _, [], "PackageType", [ h ]) -> PT.PackageType(Hash.fromDT h)
    | DEnum(_, _, [], "PackageValue", [ h ]) -> PT.PackageValue(Hash.fromDT h)
    | DEnum(_, _, [], "PackageFn", [ h ]) -> PT.PackageFn(Hash.fromDT h)
    | DEnum(_, _, [], "PackageTrait", [ h ]) -> PT.PackageTrait(Hash.fromDT h)
    | DEnum(_, _, [], "PackageTraitImpl", [ h ]) ->
      PT.PackageTraitImpl(Hash.fromDT h)
    | DEnum(_, _, [], "PackageTest", [ h ]) -> PT.PackageTest(Hash.fromDT h)
    | DEnum(_, _, [], "PackageSecret", [ h ]) -> PT.PackageSecret(Hash.fromDT h)
    | _ -> Exception.raiseInternal "Invalid Reference" []


module DocPart =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.docPart
  let knownType () = KTCustomType(typeName (), [])

  let toDT (p : PT.DocPart) : Dval =
    let (caseName, fields) =
      match p with
      | PT.WholeItem -> "WholeItem", []
      | PT.RecordField name -> "RecordField", [ DString name ]
      | PT.EnumCase name -> "EnumCase", [ DString name ]
      | PT.Parameter index -> "Parameter", [ DInt64(int64 index) ]
      | PT.ParameterName index -> "ParameterName", [ DInt64(int64 index) ]
      | PT.TestTraceId -> "TestTraceId", []
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.DocPart =
    // A parameter position, so a value that does not fit an int is not a large index, it is a
    // corrupt op. 0 is as wrong as anything else and does not crash the fold.
    let position index =
      if index >= 0L && index <= int64 System.Int32.MaxValue then int index else 0

    match d with
    | DEnum(_, _, [], "WholeItem", []) -> PT.WholeItem
    | DEnum(_, _, [], "RecordField", [ DString name ]) -> PT.RecordField name
    | DEnum(_, _, [], "EnumCase", [ DString name ]) -> PT.EnumCase name
    | DEnum(_, _, [], "Parameter", [ DInt64 index ]) -> PT.Parameter(position index)
    | DEnum(_, _, [], "ParameterName", [ DInt64 index ]) ->
      PT.ParameterName(position index)
    | DEnum(_, _, [], "TestTraceId", []) -> PT.TestTraceId
    | _ -> Exception.raiseInternal "Invalid DocPart" []


module DeprecationKind =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.deprecationKind
  let knownType () = KTCustomType(typeName (), [])

  let toDT (k : PT.DeprecationKind) : Dval =
    let (caseName, fields) =
      match k with
      | PT.WithReplacement ref -> "WithReplacement", [ Reference.toDT ref ]
      | PT.Harmful -> "Harmful", []
      | PT.Deprecated -> "Deprecated", []
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.DeprecationKind =
    match d with
    | DEnum(_, _, [], "WithReplacement", [ ref ]) ->
      PT.WithReplacement(Reference.fromDT ref)
    | DEnum(_, _, [], "Harmful", []) -> PT.Harmful
    | DEnum(_, _, [], "Deprecated", []) -> PT.Deprecated
    | _ -> Exception.raiseInternal "Invalid DeprecationKind" []


module PropagateRepoint =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.propagateRepoint
  let knownType () = KTCustomType(typeName (), [])

  let toDT (r : PT.PropagateRepoint) : Dval =
    let fields =
      RecordFields.ofList
        [ "location", ItemLocation.toDT r.location
          "fromRef", Reference.toDT r.fromRef
          "toRef", Reference.toDT r.toRef ]
    DRecord(typeName (), typeName (), [], fields)

  let fromDT (d : Dval) : PT.PropagateRepoint =
    match d with
    | DRecord(_, _, _, fields) ->
      { location = fields |> D.field "location" |> ItemLocation.fromDT
        fromRef = fields |> D.field "fromRef" |> Reference.fromDT
        toRef = fields |> D.field "toRef" |> Reference.fromDT }
    | _ -> Exception.raiseInternal "Invalid PropagateRepoint" []


module LocatedItem =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.locatedItem
  let knownType (entityKT : KnownType) =
    KTCustomType(typeName (), [ VT.known entityKT ])

  let toDT
    (entityKT : KnownType)
    (entityToDT : 'T -> Dval)
    (i : PT.LocatedItem<'T>)
    : Dval =
    let fields =
      RecordFields.ofList
        [ "entity", entityToDT i.entity; "location", ItemLocation.toDT i.location ]
    DRecord(typeName (), typeName (), [ VT.known entityKT ], fields)

  let fromDT (entityFromDT : Dval -> 'T) (d : Dval) : PT.LocatedItem<'T> =
    match d with
    | DRecord(_, _, _, fields) ->
      { entity = fields |> D.field "entity" |> entityFromDT
        location = fields |> D.field "location" |> ItemLocation.fromDT }
    | _ -> Exception.raiseInternal "Invalid LocatedItem" []


module Search =
  module EntityType =
    let typeName =
      Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.Search.entityType

    let toDT (et : PT.Search.EntityType) : Dval =
      let (caseName, fields) =
        match et with
        | PT.Search.EntityType.Type -> "Type", []
        | PT.Search.EntityType.Module -> "Module", []
        | PT.Search.EntityType.Fn -> "Fn", []
        | PT.Search.EntityType.Value -> "Value", []
        | PT.Search.EntityType.Trait -> "Trait", []
        | PT.Search.EntityType.TraitImpl -> "TraitImpl", []
        | PT.Search.EntityType.Test -> "Test", []
        | PT.Search.EntityType.Secret -> "Secret", []
      DEnum(typeName (), typeName (), [], caseName, fields)

    let fromDT (d : Dval) : PT.Search.EntityType =
      match d with
      | DEnum(_, _, [], "Type", []) -> PT.Search.EntityType.Type
      | DEnum(_, _, [], "Module", []) -> PT.Search.EntityType.Module
      | DEnum(_, _, [], "Fn", []) -> PT.Search.EntityType.Fn
      | DEnum(_, _, [], "Value", []) -> PT.Search.EntityType.Value
      | DEnum(_, _, [], "Trait", []) -> PT.Search.EntityType.Trait
      | DEnum(_, _, [], "TraitImpl", []) -> PT.Search.EntityType.TraitImpl
      | DEnum(_, _, [], "Test", []) -> PT.Search.EntityType.Test
      | DEnum(_, _, [], "Secret", []) -> PT.Search.EntityType.Secret
      | _ -> Exception.raiseInternal "Invalid EntityType" []


  module SearchDepth =
    let typeName =
      Dval.memoTypeName
        PackageRefs.Type.LanguageTools.ProgramTypes.Search.searchDepth

    let toDT (sd : PT.Search.SearchDepth) : Dval =
      let (caseName, fields) =
        match sd with
        | PT.Search.SearchDepth.OnlyDirectDescendants -> "OnlyDirectDescendants", []
        | PT.Search.SearchDepth.AllDescendants -> "AllDescendants", []
      DEnum(typeName (), typeName (), [], caseName, fields)

    let fromDT (d : Dval) : PT.Search.SearchDepth =
      match d with
      | DEnum(_, _, [], "OnlyDirectDescendants", []) ->
        PT.Search.SearchDepth.OnlyDirectDescendants
      | DEnum(_, _, [], "AllDescendants", []) -> PT.Search.SearchDepth.AllDescendants
      | _ -> Exception.raiseInternal "Invalid SearchDepth" []

  module SearchQuery =
    let typeName =
      Dval.memoTypeName
        PackageRefs.Type.LanguageTools.ProgramTypes.Search.searchQuery

    let toDT (sq : PT.Search.SearchQuery) : Dval =
      let fields =
        RecordFields.ofList
          [ "currentModule",
            DList(VT.string, Items(List.map DString sq.currentModule))
            "text", DString sq.text
            "searchDepth", SearchDepth.toDT sq.searchDepth
            "entityTypes",
            (DList(
              VT.known (KTCustomType(EntityType.typeName (), [])),
              Items(sq.entityTypes |> List.map EntityType.toDT)
            ))
            "exactMatch", DBool sq.exactMatch ]
      DRecord(typeName (), typeName (), [], fields)

    let fromDT (d : Dval) : PT.Search.SearchQuery =
      match d with
      | DRecord(_, _, _, fields) ->
        { PT.Search.currentModule =
            fields |> D.field "currentModule" |> D.list D.string
          PT.Search.text = fields |> D.field "text" |> D.string
          PT.Search.searchDepth =
            fields |> D.field "searchDepth" |> SearchDepth.fromDT
          PT.Search.entityTypes =
            fields |> D.field "entityTypes" |> D.list EntityType.fromDT
          PT.Search.exactMatch = fields |> D.field "exactMatch" |> D.bool }
      | _ -> Exception.raiseInternal "Invalid SearchQuery" []

  module SearchResults =
    let typeName =
      Dval.memoTypeName
        PackageRefs.Type.LanguageTools.ProgramTypes.Search.searchResults

    let toDT (sr : PT.Search.SearchResults) : Dval =
      let typeKT = KTCustomType(PackageType.typeName (), [])
      let valueKT = KTCustomType(PackageValue.typeName (), [])
      let fnKT = KTCustomType(PackageFn.typeName (), [])
      let testKT = KTCustomType(PackageTest.typeName (), [])
      let secretKT = KTCustomType(PackageSecret.typeName (), [])
      let fields =
        RecordFields.ofList
          [ "submodules",
            (sr.submodules
             |> List.map (fun modules ->
               modules |> List.map (fun m -> DString m) |> Dval.list KTString)
             |> Dval.list (KTList VT.string))
            "types",
            (sr.types
             |> List.map (LocatedItem.toDT typeKT PackageType.toDT)
             |> Dval.list (LocatedItem.knownType typeKT))
            "values",
            (sr.values
             |> List.map (LocatedItem.toDT valueKT PackageValue.toDT)
             |> Dval.list (LocatedItem.knownType valueKT))
            "fns",
            (sr.fns
             |> List.map (LocatedItem.toDT fnKT PackageFn.toDT)
             |> Dval.list (LocatedItem.knownType fnKT))
            "traits",
            (sr.traits
             |> List.map (LocatedItem.toDT (Trait.knownType ()) Trait.toDT)
             |> Dval.list (LocatedItem.knownType (Trait.knownType ())))
            "impls",
            (sr.impls
             |> List.map (LocatedItem.toDT (TraitImpl.knownType ()) TraitImpl.toDT)
             |> Dval.list (LocatedItem.knownType (TraitImpl.knownType ())))
            "tests",
            (sr.tests
             |> List.map (LocatedItem.toDT testKT PackageTest.toDT)
             |> Dval.list (LocatedItem.knownType testKT))
            "secrets",
            (sr.secrets
             |> List.map (LocatedItem.toDT secretKT PackageSecret.toDT)
             |> Dval.list (LocatedItem.knownType secretKT)) ]
      DRecord(typeName (), typeName (), [], fields)

    let fromDT (d : Dval) : PT.Search.SearchResults =
      match d with
      | DRecord(_, _, _, fields) ->
        { submodules = fields |> D.field "submodules" |> D.list (D.list D.string)
          types =
            fields
            |> D.field "types"
            |> D.list (LocatedItem.fromDT PackageType.fromDT)
          values =
            fields
            |> D.field "values"
            |> D.list (LocatedItem.fromDT PackageValue.fromDT)
          fns =
            fields |> D.field "fns" |> D.list (LocatedItem.fromDT PackageFn.fromDT)
          traits =
            fields |> D.field "traits" |> D.list (LocatedItem.fromDT Trait.fromDT)
          impls =
            fields |> D.field "impls" |> D.list (LocatedItem.fromDT TraitImpl.fromDT)
          tests =
            fields
            |> D.field "tests"
            |> D.list (LocatedItem.fromDT PackageTest.fromDT)
          secrets =
            fields
            |> D.field "secrets"
            |> D.list (LocatedItem.fromDT PackageSecret.fromDT) }
      | _ -> Exception.raiseInternal "Invalid SearchResults" []


module ReferenceNamesSnapshot =
  let typeName =
    Dval.memoTypeName
      PackageRefs.Type.LanguageTools.ProgramTypes.referenceNamesSnapshot
  let knownType () = KTCustomType(typeName (), [])

  let namesToDT (names : List<PT.Reference * Option<PT.ItemLocation>>) : Dval =
    names
    |> List.map (fun (reference, location) ->
      DTuple(
        Reference.toDT reference,
        Dval.option
          (ItemLocation.knownType ())
          (Option.map ItemLocation.toDT location),
        []
      ))
    |> Dval.list (
      KTTuple(
        VT.known (Reference.knownType ()),
        VT.known (
          KTCustomType(Dval.optionType (), [ VT.known (ItemLocation.knownType ()) ])
        ),
        []
      )
    )

  let namesFromDT (value : Dval) =
    match value with
    | DList(_, Items(names)) ->
      names
      |> List.map (function
        | DTuple(reference, DEnum(_, _, _, "Some", [ location ]), []) ->
          Reference.fromDT reference, Some(ItemLocation.fromDT location)
        | DTuple(reference, DEnum(_, _, _, "None", []), []) ->
          Reference.fromDT reference, None
        | value ->
          Exception.raiseInternal "Invalid reference name" [ "value", value ])
    | _ -> Exception.raiseInternal "Invalid reference names" [ "value", value ]

  let toDT (snapshot : PT.ReferenceNamesSnapshot) : Dval =
    let name = typeName ()
    DRecord(
      name,
      name,
      [],
      RecordFields.ofList
        [ "location", ItemLocation.toDT snapshot.location
          "target", Reference.toDT snapshot.target
          "names", namesToDT snapshot.names
          "restating", Dval.option KTString (Option.map DString snapshot.restating) ]
    )

  let fromDT (value : Dval) : PT.ReferenceNamesSnapshot =
    match value with
    | DRecord(_, _, _, fields) ->
      { location =
          ItemLocation.fromDT (
            (RecordFields.tryFind "location" fields |> Option.get)
          )
        target =
          Reference.fromDT ((RecordFields.tryFind "target" fields |> Option.get))
        names = namesFromDT ((RecordFields.tryFind "names" fields |> Option.get))
        restating =
          match (RecordFields.tryFind "restating" fields |> Option.get) with
          | DEnum(_, _, _, "Some", [ DString stamp ]) -> Some stamp
          | DEnum(_, _, _, "None", []) -> None
          | value ->
            Exception.raiseInternal "Invalid reference stamp" [ "value", value ] }
    | _ -> Exception.raiseInternal "Invalid reference snapshot" [ "value", value ]


module DecisionKind =
  let typeName () =
    FQTypeName.fqPackage (
      PackageRefs.Type.LanguageTools.ProgramTypes.decisionKind ()
    )
  let knownType () = KTCustomType(typeName (), [])

  let toDT (k : PT.DecisionKind) : Dval =
    let (caseName, fields) =
      match k with
      | PT.DecisionKind.Override target -> "Override", [ Reference.toDT target ]
      | PT.DecisionKind.Restore(revision, target, names) ->
        "Restore",
        [ DUuid revision
          Reference.toDT target
          ReferenceNamesSnapshot.namesToDT names ]
      | PT.DecisionKind.Ack findingId -> "Ack", [ DString findingId ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.DecisionKind =
    match d with
    | DEnum(_, _, [], "Override", [ target ]) ->
      PT.DecisionKind.Override(Reference.fromDT target)
    | DEnum(_, _, [], "Restore", [ DUuid revision; target; names ]) ->
      PT.DecisionKind.Restore(
        revision,
        Reference.fromDT target,
        ReferenceNamesSnapshot.namesFromDT names
      )
    | DEnum(_, _, [], "Ack", [ DString findingId ]) -> PT.DecisionKind.Ack findingId
    | _ -> Exception.raiseInternal "Invalid DecisionKind" []



module PackageOp =
  let typeName =
    Dval.memoTypeName PackageRefs.Type.LanguageTools.ProgramTypes.packageOp

  /// Encodes SetName/Unbind's `previous`. A `Hash`, not a bare string: the Dark
  /// side declares `Option<Hash>` and `Hash` is a single-case wrapper there, so
  /// handing it a DString typechecks nowhere and throws the first time anything
  /// unwraps it.
  let private previousToDT (previous : Option<PT.Hash>) : Dval =
    previous |> Option.map Hash.toDT |> Dval.option (Hash.knownType ())

  /// Decodes SetName/Unbind's `previous`; anything but `Some h` reads as None.
  let private previousFromDT (d : Dval) : Option<PT.Hash> =
    match d with
    | DEnum(_, _, _, "Some", [ h ]) -> Some(Hash.fromDT h)
    | _ -> None

  /// Encodes the `restating` stamp carried by `UpdateDoc`, `Deprecate` and `Undeprecate`.
  let private stampToDT (stamp : Option<string>) : Dval =
    stamp |> Option.map DString |> Dval.option KTString

  /// Decodes a `restating` stamp; anything but `Some s` reads as None.
  let private stampFromDT (d : Dval) : Option<string> =
    match d with
    | DEnum(_, _, _, "Some", [ DString s ]) -> Some s
    | _ -> None

  let toDT (op : PT.PackageOp) : Dval =
    let (caseName, fields) =
      match op with
      | PT.PackageOp.AddType t -> "AddType", [ PackageType.toDT t ]
      | PT.PackageOp.AddValue v -> "AddValue", [ PackageValue.toDT v ]
      | PT.PackageOp.AddFn f -> "AddFn", [ PackageFn.toDT f ]
      | PT.PackageOp.AddTrait t -> "AddTrait", [ Trait.toDT t ]
      | PT.PackageOp.AddTraitImpl i -> "AddTraitImpl", [ TraitImpl.toDT i ]
      | PT.PackageOp.AddTest test -> "AddTest", [ PackageTest.toDT test ]
      | PT.PackageOp.AddSecret s -> "AddSecret", [ PackageSecret.toDT s ]
      | PT.PackageOp.SetName(loc, target, previous) ->
        "SetName",
        [ ItemLocation.toDT loc; Reference.toDT target; previousToDT previous ]
      | PT.PackageOp.Unbind(loc, previous) ->
        "Unbind", [ PackageLocation.toDT loc; previousToDT previous ]
      | PT.PackageOp.Deprecate(location, target, kind, message, restating) ->
        "Deprecate",
        [ PackageLocation.toDT location
          previousToDT target
          DeprecationKind.toDT kind
          DString message
          stampToDT restating ]
      | PT.PackageOp.Undeprecate(location, target, restating) ->
        "Undeprecate",
        [ PackageLocation.toDT location; previousToDT target; stampToDT restating ]
      | PT.PackageOp.Rename(oldLocation, newLocation, target, references, stamp) ->
        "Rename",
        [ ItemLocation.toDT oldLocation
          ItemLocation.toDT newLocation
          Reference.toDT target
          references
          |> List.map ReferenceNamesSnapshot.toDT
          |> Dval.list (ReferenceNamesSnapshot.knownType ())
          DString stamp ]
      | PT.PackageOp.SetReferenceNames(location, target, names, restating) ->
        "SetReferenceNames",
        [ ItemLocation.toDT location
          Reference.toDT target
          ReferenceNamesSnapshot.namesToDT names
          stampToDT restating ]
      | PT.PackageOp.UpdateDoc(location, part, text, previous, restating) ->
        "UpdateDoc",
        [ PackageLocation.toDT location
          DocPart.toDT part
          DString text
          previousToDT previous
          stampToDT restating ]
      | PT.PackageOp.Decision(id, location, reason, kind) ->
        "Decision",
        [ DString id
          ItemLocation.toDT location
          DString reason
          DecisionKind.toDT kind ]
    DEnum(typeName (), typeName (), [], caseName, fields)

  let fromDT (d : Dval) : PT.PackageOp option =
    match d with
    | DEnum(_, _, [], "AddType", [ t ]) ->
      Some(PT.PackageOp.AddType(PackageType.fromDT t))
    | DEnum(_, _, [], "AddValue", [ v ]) ->
      Some(PT.PackageOp.AddValue(PackageValue.fromDT v))
    | DEnum(_, _, [], "AddFn", [ f ]) -> Some(PT.PackageOp.AddFn(PackageFn.fromDT f))
    | DEnum(_, _, [], "AddTrait", [ t ]) ->
      Some(PT.PackageOp.AddTrait(Trait.fromDT t))
    | DEnum(_, _, [], "AddTraitImpl", [ i ]) ->
      Some(PT.PackageOp.AddTraitImpl(TraitImpl.fromDT i))
    | DEnum(_, _, [], "AddTest", [ test ]) ->
      Some(PT.PackageOp.AddTest(PackageTest.fromDT test))
    | DEnum(_, _, [], "AddSecret", [ s ]) ->
      Some(PT.PackageOp.AddSecret(PackageSecret.fromDT s))
    | DEnum(_, _, [], "SetName", [ loc; target; previous ]) ->
      let previous = previousFromDT previous
      Some(
        PT.PackageOp.SetName(
          ItemLocation.fromDT loc,
          Reference.fromDT target,
          previous
        )
      )
    | DEnum(_, _, [], "Unbind", [ loc; previous ]) ->
      Some(PT.PackageOp.Unbind(PackageLocation.fromDT loc, previousFromDT previous))
    | DEnum(_,
            _,
            [],
            "Deprecate",
            [ location; target; kind; DString message; restating ]) ->
      Some(
        PT.PackageOp.Deprecate(
          PackageLocation.fromDT location,
          previousFromDT target,
          DeprecationKind.fromDT kind,
          message,
          stampFromDT restating
        )
      )
    | DEnum(_, _, [], "Undeprecate", [ location; target; restating ]) ->
      Some(
        PT.PackageOp.Undeprecate(
          PackageLocation.fromDT location,
          previousFromDT target,
          stampFromDT restating
        )
      )
    | DEnum(_,
            _,
            [],
            "Rename",
            [ oldLocation
              newLocation
              target
              DList(_, Items(references))
              DString stamp ]) ->
      Some(
        PT.PackageOp.Rename(
          ItemLocation.fromDT oldLocation,
          ItemLocation.fromDT newLocation,
          Reference.fromDT target,
          references |> List.map ReferenceNamesSnapshot.fromDT,
          stamp
        )
      )
    | DEnum(_,
            _,
            [],
            "SetReferenceNames",
            [ location; target; (DList(_, _) as names); restating ]) ->
      Some(
        PT.PackageOp.SetReferenceNames(
          ItemLocation.fromDT location,
          Reference.fromDT target,
          ReferenceNamesSnapshot.namesFromDT names,
          stampFromDT restating
        )
      )
    | DEnum(_,
            _,
            [],
            "UpdateDoc",
            [ location; part; DString text; previous; restating ]) ->
      let restating = stampFromDT restating
      Some(
        PT.PackageOp.UpdateDoc(
          PackageLocation.fromDT location,
          DocPart.fromDT part,
          text,
          previousFromDT previous,
          restating
        )
      )
    | DEnum(_, _, [], "Decision", [ DString id; location; DString reason; kind ]) ->
      Some(
        PT.PackageOp.Decision(
          id,
          ItemLocation.fromDT location,
          reason,
          DecisionKind.fromDT kind
        )
      )
    | _ -> None


// No Branch or Commit converters here, and not because either concept is gone: `dark commit` and the
// `commits` table are both live, and branches are everywhere. Both are SCM STATE rather than program
// structure -- a branch is a set of tagged ops that name resolution answers for with an id, and a
// commit marks ops. Nothing in ProgramTypes refers to either, so there is nothing to convert.
