module LibSerialization.Binary.Serializers.PT.TypeReference

open System.IO
open Prelude

open LibExecution.ProgramTypes

open LibSerialization.Binary.Serializers.Common
open LibSerialization.Binary.Serializers.PT.Common


let rec write (w : BinaryWriter) (t : TypeReference) : unit =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  match t with
  | TInt64 -> w.Write 0uy
  | TUInt64 -> w.Write 1uy
  | TInt8 -> w.Write 2uy
  | TUInt8 -> w.Write 3uy
  | TInt16 -> w.Write 4uy
  | TUInt16 -> w.Write 5uy
  | TInt32 -> w.Write 6uy
  | TUInt32 -> w.Write 7uy
  | TInt128 -> w.Write 8uy
  | TUInt128 -> w.Write 9uy
  | TFloat64 -> w.Write 10uy
  | TFloat32 -> w.Write 27uy
  | TDecimal -> w.Write 28uy
  | TBool -> w.Write 11uy
  | TUnit -> w.Write 12uy
  | TString -> w.Write 13uy
  | TList inner ->
    w.Write 14uy
    write w inner
  | TDict(key, value) ->
    w.Write 15uy
    write w key
    write w value
  // 16 was TDB, retired with user datastores
  | TDateTime -> w.Write 17uy
  | TChar -> w.Write 18uy
  | TUuid -> w.Write 19uy
  | TCustomType(typeName, typeArgs) ->
    w.Write 20uy
    NameResolution.write FQTypeName.write w typeName
    List.write w write typeArgs
  | TVariable name ->
    w.Write 21uy
    String.write w name
  | TFn(paramTypes, returnType) ->
    w.Write 22uy
    NEList.write write w paramTypes
    write w returnType
  | TTuple(first, second, rest) ->
    w.Write 23uy
    write w first
    write w second
    List.write w write rest
  | TBytes -> w.Write 24uy
  | TStream inner ->
    w.Write 25uy
    write w inner
  | TBigInt -> w.Write 26uy
  | TSet inner ->
    w.Write 29uy
    write w inner

let rec read (r : BinaryReader) : TypeReference =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  match r.ReadByte() with
  | 0uy -> TInt64
  | 1uy -> TUInt64
  | 2uy -> TInt8
  | 3uy -> TUInt8
  | 4uy -> TInt16
  | 5uy -> TUInt16
  | 6uy -> TInt32
  | 7uy -> TUInt32
  | 8uy -> TInt128
  | 9uy -> TUInt128
  | 10uy -> TFloat64
  | 27uy -> TFloat32
  | 28uy -> TDecimal
  | 11uy -> TBool
  | 12uy -> TUnit
  | 13uy -> TString
  | 14uy -> TList(read r)
  | 15uy ->
    let key = read r
    let value = read r
    TDict(key, value)
  | 17uy -> TDateTime
  | 18uy -> TChar
  | 19uy -> TUuid
  | 20uy ->
    let typeName = NameResolution.read FQTypeName.read r
    let typeArgs = List.read r read
    TCustomType(typeName, typeArgs)
  | 21uy ->
    let name = String.read r
    TVariable name
  | 22uy ->
    let paramTypes = NEList.read read r
    let returnType = read r
    TFn(paramTypes, returnType)
  | 23uy ->
    let first = read r
    let second = read r
    let rest = List.read r read
    TTuple(first, second, rest)
  | 24uy -> TBytes
  | 25uy -> TStream(read r)
  | 26uy -> TBigInt
  | 29uy -> TSet(read r)
  | b -> raiseFormatError $"Invalid TypeReference tag: {b}"


module TraitRef =
  let write (w : BinaryWriter) (t : TraitRef) : unit =
    NameResolution.write FQTraitName.write w t.trait_
    List.write w write t.typeArgs

  let read (r : BinaryReader) : TraitRef =
    let trait_ = NameResolution.read FQTraitName.read r
    let typeArgs = List.read r read
    { trait_ = trait_; typeArgs = typeArgs }

module Bound =
  let write (w : BinaryWriter) (b : Bound) : unit =
    String.write w b.param
    TraitRef.write w b.trait_

  let read (r : BinaryReader) : Bound =
    let param = String.read r
    let trait_ = TraitRef.read r
    { param = param; trait_ = trait_ }

  let readList (r : BinaryReader) : List<Bound> = List.read r read
