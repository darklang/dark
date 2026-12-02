module Builtins.Language.Libs.LanguageTools

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts

module VT = LibExecution.ValueType
module Dval = LibExecution.Dval
module PackageRefs = LibExecution.PackageRefs
module RT2DT = LibExecution.RuntimeTypesToDarkTypes
module PermissionsDT = LibExecution.PermissionsToDarkTypes
module EffectsDT = LibExecution.EffectsToDarkTypes
module NR = LibExecution.RuntimeTypes.NameResolution


let builtinValue () =
  FQTypeName.fqPackage (PackageRefs.Type.LanguageTools.builtinValue ())

let builtinFnParam () =
  FQTypeName.fqPackage (PackageRefs.Type.LanguageTools.builtinFnParam ())
let builtinFn () = FQTypeName.fqPackage (PackageRefs.Type.LanguageTools.builtinFn ())

let builtinFnPurity () =
  FQTypeName.fqPackage (PackageRefs.Type.LanguageTools.builtinFnPurity ())

let purityToDT (p : Previewable) : Dval =
  let typeName = builtinFnPurity ()
  let caseName =
    match p with
    | Pure -> "Pure"
    | Impure -> "Impure"
  DEnum(typeName, typeName, [], caseName, [])

// The type checker is written in Dark, but builtin types and signatures live in F#.
// These helpers convert that metadata into Dark records the checker can read.
// Both the "get all builtins" and "get one builtin" APIs use them. The checker
// uses the latter to avoid converting every builtin when it only needs a few.
let private builtinValueToDT (name : FQValueName.Builtin) (data : BuiltInValue) =
  let fields =
    [ "name", RT2DT.FQValueName.Builtin.toDT name
      "description", DString data.description
      "type", RT2DT.TypeReference.toDT data.typ ]
  DRecord(builtinValue (), builtinValue (), [], RecordFields.ofList fields)

let private builtinFnToDT (name : FQFnName.Builtin) (data : BuiltInFn) =
  let parameters =
    data.parameters
    |> List.map (fun p ->
      let fields =
        [ "name", DString p.name; "type", RT2DT.TypeReference.toDT p.typ ]
      DRecord(builtinFnParam (), builtinFnParam (), [], RecordFields.ofList fields))
    |> Dval.list (KTCustomType(builtinFnParam (), []))
  let fields =
    [ "name", RT2DT.FQFnName.Builtin.toDT name
      "description", DString data.description
      "typeParams", data.typeParams |> List.map DString |> Dval.list KTString
      "parameters", parameters
      "returnType", RT2DT.TypeReference.toDT data.returnType
      "purity", purityToDT data.previewable
      "effects",
      data.callEffects
      |> Set.toList
      |> List.map EffectsDT.Effect.toDT
      |> Dval.list (EffectsDT.Effect.knownType ()) ]
  DRecord(builtinFn (), builtinFn (), [], RecordFields.ofList fields)

// Impure though they perform nothing: the builtin table is this binary's, so another release
// answers differently.
let fns () : List<BuiltInFn> =
  [ { name = fn "permissionNormalizeHttpRule" 0
      typeParams = []
      parameters =
        [ Param.make
            "rule"
            (TCustomType(NR.ok (PermissionsDT.HttpRule.typeName ()), []))
            "" ]
      returnType =
        TypeReference.option (
          TCustomType(NR.ok (PermissionsDT.HttpRule.typeName ()), [])
        )
      description = "Normalize an HTTP rule using the runtime request URI rules."
      fn =
        (function
        | _, _, _, [| value |] ->
          let normalized =
            PermissionsDT.HttpRule.fromDT value
            |> LibExecution.Permissions.HttpRule.normalize
            |> Result.toOption
            |> Option.map PermissionsDT.HttpRule.toDT
          (Dval.option
            (KTCustomType(PermissionsDT.HttpRule.typeName (), []))
            normalized)
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "getAllBuiltinValues" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType = TCustomType(NR.ok (builtinValue ()), []) |> TList
      description =
        "Returns a list of the Builtin values (usually not to be accessed directly)."
      fn =
        (function
        | exeState, _, _, [| DUnit |] ->
          let vals =
            exeState.values.builtIn
            |> Seq.map (fun (KeyValue(k, v)) -> k, v)
            |> List.ofSeq
            |> List.sortBy fst
            |> List.map (fun (name, data) -> builtinValueToDT name data)

          DList(VT.customType (builtinValue ()) [], Items(vals))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "getAllBuiltinFns" 0
      typeParams = []
      parameters = [ Param.make "unit" TUnit "" ]
      returnType = TCustomType(NR.ok (builtinFn ()), []) |> TList
      description =
        "Returns a list of the Builtin functions (usually not to be accessed directly)."
      fn =
        (function
        | exeState, _, _, [| DUnit |] ->
          let fns =
            exeState.fns.builtIn
            |> Seq.map (fun (KeyValue(k, v)) -> k, v)
            |> List.ofSeq
            |> List.sortBy fst
            |> List.map (fun (name, data) -> builtinFnToDT name data)

          DList(VT.customType (builtinFn ()) [], Items(fns))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "getBuiltinFn" 0
      typeParams = []
      parameters = [ Param.make "name" TString ""; Param.make "version" TInt32 "" ]
      returnType = TCustomType(NR.ok (builtinFn ()), []) |> TypeReference.option
      description = "Returns metadata for one builtin function, if it exists."
      fn =
        (function
        | exeState, _, _, [| DString name; DInt32 version |] ->
          let name : FQFnName.Builtin = { name = name; version = version }
          let value =
            match exeState.fns.builtIn.TryGetValue name with
            | true, data -> Some(builtinFnToDT name data)
            | false, _ -> None
          value |> Dval.option (KTCustomType(builtinFn (), []))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated } ]


let builtins () = LibExecution.Builtin.make [] (fns ())
