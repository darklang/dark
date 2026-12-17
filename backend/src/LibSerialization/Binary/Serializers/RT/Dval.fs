module LibSerialization.Binary.Serializers.RT.Dval

open System
open System.IO
open Prelude

open LibExecution.RuntimeTypes

open LibSerialization.Binary.Serializers.Common
open LibSerialization.Binary.Serializers.RT.Common


// Forward declarations for mutual recursion
let rec writeDval : BinaryWriter -> Dval -> unit = fun w dval -> writeDvalImpl w dval

and writeValueType : BinaryWriter -> ValueType -> unit =
  fun w vt -> writeValueTypeImpl w vt

and writeApplicable : BinaryWriter -> Applicable -> unit =
  fun w app -> writeApplicableImpl w app

and writeValueTypeImpl (w : BinaryWriter) (vt : ValueType) =
  match vt with
  | ValueType.Unknown -> w.Write 0uy
  | ValueType.Known kt ->
    w.Write 1uy
    writeKnownType w kt

and writeKnownType (w : BinaryWriter) (kt : KnownType) =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  match kt with
  | KTUnit -> w.Write 0uy
  | KTBool -> w.Write 1uy
  | KTInt8 -> w.Write 2uy
  | KTUInt8 -> w.Write 3uy
  | KTInt16 -> w.Write 4uy
  | KTUInt16 -> w.Write 5uy
  | KTInt32 -> w.Write 6uy
  | KTUInt32 -> w.Write 7uy
  | KTInt64 -> w.Write 8uy
  | KTUInt64 -> w.Write 9uy
  | KTInt128 -> w.Write 10uy
  | KTUInt128 -> w.Write 11uy
  | KTFloat64 -> w.Write 12uy
  | KTFloat32 -> w.Write 26uy
  | KTDecimal -> w.Write 27uy
  | KTChar -> w.Write 13uy
  | KTString -> w.Write 14uy
  | KTUuid -> w.Write 15uy
  | KTDateTime -> w.Write 16uy
  | KTList vt ->
    w.Write 17uy
    writeValueType w vt
  | KTTuple(first, second, rest) ->
    w.Write 18uy
    writeValueType w first
    writeValueType w second
    List.write w writeValueType rest
  | KTFn(args, ret) ->
    w.Write 19uy
    NEList.write writeValueType w args
    writeValueType w ret
  // 20 was KTDB, retired with user datastores
  | KTCustomType(fqTypeName, typeArgs) ->
    w.Write 21uy
    FQTypeName.write w fqTypeName
    List.write w writeValueType typeArgs
  | KTDict(keyType, valueType) ->
    w.Write 22uy
    writeValueType w keyType
    writeValueType w valueType
  | KTBytes -> w.Write 23uy
  | KTStream vt ->
    w.Write 24uy
    writeValueType w vt
  | KTBigInt -> w.Write 25uy
  | KTSecret -> w.Write 28uy

and writeApplicableImpl (w : BinaryWriter) (app : Applicable) =
  match app with
  | AppLambda lambda ->
    w.Write 0uy
    writeApplicableLambda w lambda
  | AppNamedFn namedFn ->
    w.Write 1uy
    writeApplicableNamedFn w namedFn

and writeApplicableLambda (w : BinaryWriter) (lambda : ApplicableLambda) =
  w.Write lambda.exprId
  // Written as the list it used to be, so the bytes are unchanged; pinned by the
  // "a closure's captured values keep their wire format" test.
  List.write
    w
    (fun w ((reg : int), dval) ->
      w.Write reg
      writeDval w dval)
    (Captures.toList lambda.closedRegisters)
  writeTypeSymbolTable w lambda.typeSymbolTable

and writeApplicableNamedFn (w : BinaryWriter) (namedFn : ApplicableNamedFn) =
  FQFnName.write w namedFn.name
  writeTypeSymbolTable w namedFn.typeSymbolTable
  List.write w TypeReference.write namedFn.typeArgs
  List.write w writeDval namedFn.argsSoFar
  // What the CALL worked out for the callee's bounds. This is code, not a captured value, and
  // it is the whole point of recording it: a bounded call's implementation has to survive into
  // the stored instructions or the frame has nothing to read and the call asks the store again.
  List.write
    w
    (fun w (struct (param, traitHash, method_, choice)) ->
      String.write w param
      Hash.write w traitHash
      String.write w method_
      match choice with
      | FQFnName.Unknown -> w.Write 0uy
      | FQFnName.Chosen h ->
        w.Write 1uy
        Hash.write w h
      | FQFnName.FromTypeParam p ->
        w.Write 2uy
        String.write w p)
    namedFn.boundImpls
  // Serialize only whether access was captured, never the access itself.
  // Compiled code references stay uncaptured and inherit the caller's access;
  // persisted captured values decode as deny-all.
  w.Write namedFn.access.IsSome
  Option.write w String.write namedFn.approvalName

and writeTypeSymbolTable (w : BinaryWriter) (tst : TypeSymbolTable) =
  // Via a Map so the wire format is unchanged by the table's in-memory representation. This runs when
  // a package item is written, not per call, so the conversion is free where it matters.
  Map.write String.write writeValueType w (TST.toList tst |> Map.ofList)

and writeDvalImpl (w : BinaryWriter) (dval : Dval) =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  match dval with
  | DUnit -> w.Write 0uy
  | DBool value ->
    w.Write 1uy
    w.Write value
  | DInt8 value ->
    w.Write 2uy
    w.Write value
  | DUInt8 value ->
    w.Write 3uy
    w.Write value
  | DInt16 value ->
    w.Write 4uy
    w.Write value
  | DUInt16 value ->
    w.Write 5uy
    w.Write value
  | DInt32 value ->
    w.Write 6uy
    w.Write value
  | DUInt32 value ->
    w.Write 7uy
    w.Write value
  | DInt64 value ->
    w.Write 8uy
    w.Write value
  | DUInt64 value ->
    w.Write 9uy
    w.Write value
  | DInt128 value ->
    w.Write 10uy
    String.write w (string value)
  | DUInt128 value ->
    w.Write 11uy
    String.write w (string value)
  | DFloat64 value ->
    w.Write 12uy
    Float.write w value
  | DFloat32 value ->
    w.Write 26uy
    Float32.write w value
  | DDecimal value ->
    w.Write 27uy
    Decimal.write w value
  | DChar value ->
    w.Write 13uy
    String.write w value
  | DStr value ->
    w.Write 14uy
    String.write w value.Value
  | DUuid value ->
    w.Write 15uy
    Guid.write w value
  | DDateTime value ->
    w.Write 16uy
    DarkDateTime.write w value
  | DList(valueType, Items(items)) ->
    w.Write 17uy
    writeValueType w valueType
    List.write w writeDval items
  | DTuple(first, second, rest) ->
    w.Write 18uy
    writeDval w first
    writeDval w second
    List.write w writeDval rest
  | DDict(keyType, valueType, entries) ->
    w.Write 19uy
    writeValueType w keyType
    writeValueType w valueType
    // A count, then each entry in ascending key order.
    Varint.write w (DictMap.count entries)
    entries
    |> DictMap.iter (fun k v ->
      writeDval w k
      writeDval w v)
  | DRecord(sourceTypeName, runtimeTypeName, typeArgs, fields) ->
    w.Write 20uy
    FQTypeName.write w sourceTypeName
    FQTypeName.write w runtimeTypeName
    List.write w writeValueType typeArgs
    Varint.write w fields.Count
    for struct (name, value) in fields.Entries do
      String.write w name
      writeDval w value
  | DEnum(sourceTypeName, runtimeTypeName, typeArgs, caseName, fields) ->
    w.Write 21uy
    FQTypeName.write w sourceTypeName
    FQTypeName.write w runtimeTypeName
    List.write w writeValueType typeArgs
    String.write w caseName
    List.write w writeDval fields
  | DApplicable applicable ->
    w.Write 22uy
    writeApplicable w applicable
  // 23 was DDB, retired with user datastores
  | DBytes(Persistent(hash, length)) ->
    w.Write 24uy
    String.write w hash
    w.Write length
  | DBytes(Ephemeral eph) ->
    // The binary format only writes saved (persistent) Bytes. Unsaved bytes
    // live inline on the DBytes and have no address once serialized, so
    // callers must promote to Persistent first.
    raiseFormatError
      $"Cannot serialize unsaved Bytes {eph.id}; promote to Persistent first"
  | DStream _ ->
    // Streams are not persistable by design — lifetime is bounded by
    // the VM that produced them. Caller should drain to Bytes first.
    raiseFormatError "Cannot serialize DStream — drain to a Bytes first"
  // A read that has landed is its value. A trace is written once the run is over, by when
  // every read it made has landed, and a closure handed to a builtin (`Exec.spawn`) can be
  // logged holding one.
  | DPromise p when p.Task.IsCompletedSuccessfully -> writeDvalImpl w p.Task.Result
  | DPromise _ -> raiseFormatError "Cannot serialize a read still in flight"
  // Serialized as the decimal value (via DarkBigInt), so the wire format doesn't
  // depend on the Finite/Infinite representation.
  | DBigInt value ->
    w.Write 25uy
    String.write w (string (DarkBigInt.toBigInt value))
  // The handle, as a trace or a value's result keeps it. It holds no value to write.
  | DSecret s ->
    w.Write 30uy
    let (Hash h) = s.hash
    String.write w h
    Guid.write w s.key
    String.write w s.name
    w.Write(
      match s.kind with
      | LibExecution.HostSecrets.Text -> 0uy
      | LibExecution.HostSecrets.Bytes -> 1uy
      | LibExecution.HostSecrets.Json -> 2uy
    )

/// Read a value in the current format.
let rec readDval : BinaryReader -> Dval = fun r -> readDvalImpl r

and readValueType : BinaryReader -> ValueType = fun r -> readValueTypeImpl r

and readApplicable : BinaryReader -> Applicable = fun r -> readApplicableImpl r

and readValueTypeImpl (r : BinaryReader) : ValueType =
  match r.ReadByte() with
  | 0uy -> ValueType.Unknown
  | 1uy -> ValueType.Known(readKnownType r)
  | b -> raiseFormatError $"Invalid ValueType tag: {b}"

and readKnownType (r : BinaryReader) : KnownType =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  match r.ReadByte() with
  | 0uy -> KTUnit
  | 1uy -> KTBool
  | 2uy -> KTInt8
  | 3uy -> KTUInt8
  | 4uy -> KTInt16
  | 5uy -> KTUInt16
  | 6uy -> KTInt32
  | 7uy -> KTUInt32
  | 8uy -> KTInt64
  | 9uy -> KTUInt64
  | 10uy -> KTInt128
  | 11uy -> KTUInt128
  | 12uy -> KTFloat64
  | 26uy -> KTFloat32
  | 27uy -> KTDecimal
  | 13uy -> KTChar
  | 14uy -> KTString
  | 15uy -> KTUuid
  | 16uy -> KTDateTime
  | 17uy -> KTList(readValueType r)
  | 18uy ->
    let first = readValueType r
    let second = readValueType r
    let rest = List.read r readValueType
    KTTuple(first, second, rest)
  | 19uy ->
    let args = NEList.read readValueType r
    let ret = readValueType r
    KTFn(args, ret)
  | 21uy ->
    let fqTypeName = FQTypeName.read r
    let typeArgs = List.read r readValueType
    KTCustomType(fqTypeName, typeArgs)
  | 22uy ->
    let keyType = readValueType r
    let valueType = readValueType r
    KTDict(keyType, valueType)
  | 23uy -> KTBytes
  | 24uy -> KTStream(readValueType r)
  | 25uy -> KTBigInt
  | 28uy -> KTSecret
  | b -> raiseFormatError $"Invalid KnownType tag: {b}"

and readApplicableImpl (r : BinaryReader) : Applicable =
  match r.ReadByte() with
  | 0uy -> AppLambda(readApplicableLambda r)
  | 1uy -> AppNamedFn(readApplicableNamedFn r)
  | b -> raiseFormatError $"Invalid Applicable tag: {b}"

and readApplicableLambda (r : BinaryReader) : ApplicableLambda =
  let exprId = r.ReadUInt64()
  let closedRegisters =
    List.read r (fun r ->
      let reg = r.ReadInt32()
      let dval = readDval r
      (reg, dval))
  let typeSymbolTable = readTypeSymbolTable r
  { exprId = exprId
    impl = NoCode
    closedRegisters = Captures.ofList closedRegisters
    typeSymbolTable = typeSymbolTable
    access =
      LibExecution.Permissions.Access.start LibExecution.Permissions.Policy.denyAll
    expectedReturn = ValueNone
    writtenIn = ValueNone }

and readApplicableNamedFn (r : BinaryReader) : ApplicableNamedFn =
  let name = FQFnName.read r
  let typeSymbolTable = readTypeSymbolTable r
  let typeArgs = List.read r TypeReference.read
  let argsSoFar = List.read r readDval
  let boundImpls =
    List.read r (fun r ->
      let param = String.read r
      let traitHash = Hash.read r
      let method_ = String.read r
      let choice =
        match r.ReadByte() with
        | 0uy -> FQFnName.Unknown
        | 1uy -> FQFnName.Chosen(Hash.read r)
        | 2uy -> FQFnName.FromTypeParam(String.read r)
        | b -> raiseFormatError $"Invalid ImplChoice tag: {b}"
      struct (param, traitHash, method_, choice))
  let wasCaptured = r.ReadBoolean()
  let approvalName = Option.read r String.read
  { name = name
    approvalName = approvalName
    typeSymbolTable = typeSymbolTable
    typeArgs = typeArgs
    boundImpls = boundImpls
    // Captured values decode as deny-all; code constants inherit the caller.
    access =
      if wasCaptured then Some LibExecution.Permissions.Access.denyAll else None
    argsSoFar = argsSoFar }

and readTypeSymbolTable (r : BinaryReader) : TypeSymbolTable =
  Map.read String.read readValueType r |> Map.toList |> TST.ofList

and readDvalImpl (r : BinaryReader) : Dval =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  match r.ReadByte() with
  | 0uy -> DUnit
  | 1uy -> DBool(r.ReadBoolean())
  | 2uy -> Dval.dint8 (r.ReadSByte())
  | 3uy -> Dval.duint8 (r.ReadByte())
  | 4uy -> DInt16(r.ReadInt16())
  | 5uy -> DUInt16(r.ReadUInt16())
  | 6uy -> DInt32(r.ReadInt32())
  | 7uy -> DUInt32(r.ReadUInt32())
  | 8uy -> DInt64(r.ReadInt64())
  | 9uy -> DUInt64(r.ReadUInt64())
  | 10uy -> DInt128(System.Int128.Parse(String.read r))
  | 11uy -> DUInt128(System.UInt128.Parse(String.read r))
  | 12uy -> DFloat64(Float.read r)
  | 26uy -> DFloat32(Float32.read r)
  | 27uy -> DDecimal(Decimal.read r)
  | 13uy -> Dval.dchar (String.read r)
  | 14uy -> DString(String.read r)
  | 15uy -> DUuid(Guid.read r)
  | 16uy -> DDateTime(DarkDateTime.read r)
  | 17uy ->
    let valueType = readValueType r
    let items = List.read r readDval
    DList(valueType, Items(items))
  | 18uy ->
    let first = readDval r
    let second = readDval r
    let rest = List.read r readDval
    DTuple(first, second, rest)
  | 19uy ->
    let keyType = readValueType r
    let valueType = readValueType r
    let count = Varint.read r
    let entries =
      [ for _ in 1..count ->
          let k = readDval r
          if not (LibExecution.RuntimeTypes.Dval.isUsableDictKey k) then
            raiseFormatError "Dict key that cannot be a key"
          let v = readDval r
          (k, v) ]
    DDict(keyType, valueType, DictMap.ofList entries)
  | 20uy ->
    let sourceTypeName = FQTypeName.read r
    let runtimeTypeName = FQTypeName.read r
    let typeArgs = List.read r readValueType
    let count = Varint.read r
    let fields =
      [| for _ in 1..count -> struct (String.read r, readDval r) |]
      |> RecordFields.ofArray
    DRecord(sourceTypeName, runtimeTypeName, typeArgs, fields)
  | 21uy ->
    let sourceTypeName = FQTypeName.read r
    let runtimeTypeName = FQTypeName.read r
    let typeArgs = List.read r readValueType
    let caseName = String.read r
    let fields = List.read r readDval
    DEnum(sourceTypeName, runtimeTypeName, typeArgs, caseName, fields)
  | 22uy -> DApplicable(readApplicable r)
  | 24uy ->
    let hash = String.read r
    let length = r.ReadInt64()
    DBytes(Persistent(hash, length))
  | 25uy -> Dval.bigInt (System.Numerics.BigInteger.Parse(String.read r))
  | 30uy ->
    let hash = Hash(String.read r)
    let key = Guid.read r
    let name = String.read r
    let kind =
      match r.ReadByte() with
      | 1uy -> LibExecution.HostSecrets.Bytes
      | 2uy -> LibExecution.HostSecrets.Json
      | _ -> LibExecution.HostSecrets.Text
    DSecret { hash = hash; key = key; name = name; kind = kind }
  | b -> raiseFormatError $"Invalid Dval tag: {b}"


// Group the leaf readers and writers
module ValueType =
  let write = writeValueType
  let read = readValueType

module Applicable =
  let write = writeApplicable
  let read = readApplicable

// Main exports
let write = writeDval
let read (r : BinaryReader) : Dval = readDval r
