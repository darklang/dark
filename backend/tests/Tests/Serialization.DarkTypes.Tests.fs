module Tests.DarkTypesSerialization

open Expecto

open Prelude

open TestUtils.TestUtils
open Microsoft.FSharp.Reflection

module File = LibConfig.File
module Config = LibConfig.Dirs

module PT = LibExecution.ProgramTypes
module RT = LibExecution.RuntimeTypes

module PT2DT = LibExecution.ProgramTypesToDarkTypes
module RT2DT = LibExecution.RuntimeTypesToDarkTypes
module PackageRefs = LibExecution.PackageRefs
module NR = LibExecution.RuntimeTypes.NameResolution


module V = SerializationTestValues


module RoundtripTests =
  // for each type/value:
  // perform internal -> DT -> internal -> DT -> internal
  // most of the time, it should end up being the same as the source.
  // if there are known exceptions, break down individual mappings as separate tests

  let types : RT.Types = RT.Types.ofPackage pmRT.getType

  let testRoundtrip
    (testName : string)
    (typeName : RT.FQTypeName.FQTypeName)
    (original : 'a)
    (toDT : 'a -> RT.Dval)
    (fromDT : RT.Dval -> 'a)
    (customExpect : Option<'a -> 'a -> string -> unit>)
    =
    testTask testName {
      let firstDT = toDT original

      let typeChecked =
        LibExecution.TypeChecker.unify
          types
          RT.TST.empty
          (RT.TCustomType(NR.ok typeName, []))
          firstDT

      let msg =
        match typeChecked with
        | Error e -> string e
        | Ok _ -> $"typechecking succeeded"

      Expect.isOk typeChecked msg

      let roundtripped = fromDT firstDT

      let msg = $"{testName} does not roundtrip successfully"

      return
        match customExpect with
        | None -> Expect.equal roundtripped original msg
        | Some customExpect -> customExpect roundtripped original msg
    }


  let testRoundtripList
    (testName : string)
    (typeName : RT.FQTypeName.FQTypeName)
    (original : List<'a>)
    (toDT : 'a -> RT.Dval)
    (fromDT : RT.Dval -> 'a)
    (customExpect : Option<'a -> 'a -> string -> unit>)
    =
    testList
      testName
      (List.mapWithIndex
        (fun i t ->
          testRoundtrip $"{testName}[{i}]" typeName t toDT fromDT customExpect)
        original)


  module ProgramTypes =
    let pkg hash = RT.FQTypeName.fqPackage hash

    let tests =
      [ testRoundtrip
          "PT.Hash"
          (pkg (PackageRefs.Type.LanguageTools.ProgramTypes.hash ()))
          V.hashPT
          PT2DT.Hash.toDT
          PT2DT.Hash.fromDT
          None

        // `fromDT` returns an option (a Dval that is not a PackageOp is not a crash, it is a `None`),
        // so it is unwrapped here rather than given its own helper. Every `Decision` kind and a
        // `SetName` carrying a predecessor cross this boundary whenever
        // Dark reads the log, and the `| _ -> None` on `previous` accepts a mis-typed one silently,
        // so each shape has to be asserted rather than inferred from its neighbours.
        testRoundtripList
          "PT.PackageOp"
          (pkg (PackageRefs.Type.LanguageTools.ProgramTypes.packageOp ()))
          V.ProgramTypes.packageOps
          PT2DT.PackageOp.toDT
          (fun dv ->
            match PT2DT.PackageOp.fromDT dv with
            | Some op -> op
            | None ->
              Exception.raiseInternal "PackageOp.fromDT rejected its own toDT" [])
          None

        testRoundtripList
          "PT.ItemLocation"
          (pkg (PackageRefs.Type.LanguageTools.ProgramTypes.itemLocation ()))
          V.ProgramTypes.packageLocations
          PT2DT.ItemLocation.toDT
          PT2DT.ItemLocation.fromDT
          None

        testRoundtripList
          "PT.PackageLocation"
          (pkg (PackageRefs.Type.LanguageTools.ProgramTypes.packageLocation ()))
          V.ProgramTypes.pointers
          PT2DT.PackageLocation.toDT
          PT2DT.PackageLocation.fromDT
          None

        testRoundtripList
          "PT.PackageType"
          (pkg (
            PackageRefs.Type.LanguageTools.ProgramTypes.PackageType.packageType ()
          ))
          V.ProgramTypes.packageTypes
          PT2DT.PackageType.toDT
          PT2DT.PackageType.fromDT
          None

        testRoundtripList
          "PT.PackageValue"
          (pkg (
            PackageRefs.Type.LanguageTools.ProgramTypes.PackageValue.packageValue ()
          ))
          V.ProgramTypes.packageValues
          PT2DT.PackageValue.toDT
          PT2DT.PackageValue.fromDT
          None

        testRoundtripList
          "PT.PackageFn"
          (pkg (PackageRefs.Type.LanguageTools.ProgramTypes.PackageFn.packageFn ()))
          V.ProgramTypes.packageFns
          PT2DT.PackageFn.toDT
          PT2DT.PackageFn.fromDT
          None ]

  module RuntimeTypes =
    let pkg hash = RT.FQTypeName.fqPackage hash

    let tests =
      [ testRoundtripList
          "RT.FQTypeName"
          (pkg (PackageRefs.Type.LanguageTools.RuntimeTypes.FQTypeName.fqTypeName ()))
          V.RuntimeTypes.fqTypeNames
          RT2DT.FQTypeName.toDT
          RT2DT.FQTypeName.fromDT
          None

        testRoundtripList
          "RT.FQValueName"
          (pkg (
            PackageRefs.Type.LanguageTools.RuntimeTypes.FQValueName.fqValueName ()
          ))
          V.RuntimeTypes.fqValueNames
          RT2DT.FQValueName.toDT
          RT2DT.FQValueName.fromDT
          None

        testRoundtripList
          "RT.FQFnName"
          (pkg (PackageRefs.Type.LanguageTools.RuntimeTypes.FQFnName.fqFnName ()))
          V.RuntimeTypes.fqFnNames
          RT2DT.FQFnName.toDT
          RT2DT.FQFnName.fromDT
          None

        testRoundtripList
          "RT.TypeReference"
          (pkg (PackageRefs.Type.LanguageTools.RuntimeTypes.typeReference ()))
          V.RuntimeTypes.typeReferences
          RT2DT.TypeReference.toDT
          RT2DT.TypeReference.fromDT
          None

        testRoundtripList
          "RT.ValueType"
          (pkg (PackageRefs.Type.LanguageTools.RuntimeTypes.valueType ()))
          V.RuntimeTypes.valueTypes
          RT2DT.ValueType.toDT
          RT2DT.ValueType.fromDT
          None

        testRoundtripList
          "RT.Dval"
          (pkg (PackageRefs.Type.LanguageTools.RuntimeTypes.dval ()))
          // only the runtime makes a secret's handle
          (V.RuntimeTypes.dvals ()
           |> List.filter (function
             | RT.DSecret _ -> false
             | _ -> true))
          RT2DT.Dval.toDT
          RT2DT.Dval.fromDT
          (Some Expect.RT.equalDval)

        testRoundtripList
          "RT.RuntimeError"
          (pkg (PackageRefs.Type.LanguageTools.RuntimeTypes.RuntimeError.error ()))
          V.RuntimeTypes.runtimeErrors
          RT2DT.RuntimeError.toDT
          RT2DT.RuntimeError.fromDT
          None

        // The list above is only worth something if it keeps up with the type, nested
        // errors included.
        test "RT.RuntimeError values cover every case" {
          let isNested (t : System.Type) = FSharpType.IsUnion t && t.Name = "Error"
          let rteType = typeof<RT.RuntimeError.Error>
          let nameOf (e : RT.RuntimeError.Error) =
            let (case, fields) = FSharpValue.GetUnionFields(e, rteType)
            match case.GetFields() with
            | [| f |] when isNested f.PropertyType ->
              let (inner, _) = FSharpValue.GetUnionFields(fields[0], f.PropertyType)
              $"{case.Name}.{inner.Name}"
            | _ -> case.Name
          let all =
            FSharpType.GetUnionCases rteType
            |> Array.collect (fun c ->
              match c.GetFields() with
              | [| f |] when isNested f.PropertyType ->
                FSharpType.GetUnionCases f.PropertyType
                |> Array.map (fun inner -> $"{c.Name}.{inner.Name}")
              | _ -> [| c.Name |])
            |> Set.ofArray
          let covered = V.RuntimeTypes.runtimeErrors |> List.map nameOf |> Set.ofList
          Expect.isEmpty
            (Set.difference all covered)
            "RuntimeError cases with no value in SerializationTestValues"
        }

        // streams and promises never reach storage
        test "RT.Dval values cover every case" {
          let dvalType = typeof<RT.Dval>
          let nameOf (dv : RT.Dval) =
            let (case, _) = FSharpValue.GetUnionFields(dv, dvalType)
            case.Name
          let all =
            FSharpType.GetUnionCases dvalType
            |> Array.map (fun c -> c.Name)
            |> Set.ofArray
            |> Set.remove "DStream"
            |> Set.remove "DPromise"
          let covered = V.RuntimeTypes.dvals () |> List.map nameOf |> Set.ofList
          Expect.equal
            (Set.difference all covered)
            Set.empty
            "Dval cases with no value in sampleDvals"
        } ]


/// Exercise stored-AST conversion on a small stack. Tests built from Dark values
/// skip this conversion and cannot check its stack guard.
module DeepProgramTypes =
  let private nested (wrap : 'a -> 'a) (leaf : 'a) : 'a =
    [ 1..20_000 ] |> List.fold (fun value _ -> wrap value) leaf

  let private refusesToOverflow
    (name : string)
    (input : unit -> 'a)
    (convert : 'a -> RT.Dval)
    =
    test name {
      let value = input ()
      let mutable thrown = None
      let thread =
        System.Threading.Thread(
          (fun () ->
            try
              convert value |> ignore<RT.Dval>
            with ex ->
              thrown <- Some ex),
          256 * 1024
        )
      thread.Start()
      thread.Join()

      match thrown with
      | Some(:? System.InsufficientExecutionStackException) -> ()
      | Some ex ->
        failtest $"expected the stack check to fail, got {ex.GetType().Name}"
      | None -> failtest "expected the stack check to fail"
    }

  let tests =
    testList
      "deep outbound PT conversion"
      [ refusesToOverflow
          "type references"
          (fun () -> nested PT.TList PT.TBigInt)
          PT2DT.TypeReference.toDT
        refusesToOverflow
          "expressions"
          (fun () -> nested (fun e -> PT.EList(0UL, [ e ])) (PT.EUnit 1UL))
          PT2DT.Expr.toDT
        refusesToOverflow
          "let patterns"
          (fun () ->
            nested (fun p -> PT.LPTuple(0UL, p, PT.LPUnit 1UL, [])) (PT.LPUnit 1UL))
          PT2DT.LetPattern.toDT
        refusesToOverflow
          "match patterns"
          (fun () -> nested (fun p -> PT.MPList(0UL, [ p ])) (PT.MPUnit 1UL))
          PT2DT.MatchPattern.toDT ]


let tests =
  testList
    "DarkTypes Serialization"
    [ testList
        "roundtrip PTs between internal types and dark types"
        RoundtripTests.ProgramTypes.tests

      testList
        "roundtrip RTs between internal types and dark types"
        RoundtripTests.RuntimeTypes.tests

      DeepProgramTypes.tests ]
