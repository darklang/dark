/// Direct conversions between fixed-width integers.
module Builtins.Pure.Libs.FixedWidthInt

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts

module Dval = LibExecution.Dval

/// A Dark integer and its corresponding native representation.
type private IntegerType<'a> =
  { name : string; knownType : KnownType; read : Dval -> 'a; write : 'a -> Dval }


let private signed8 =
  { name = "Int8"
    knownType = KTInt8
    read =
      (function
      | DInt8 value -> value
      | _ -> incorrectArgs ())
    write = DInt8 }


let private unsigned8 =
  { name = "UInt8"
    knownType = KTUInt8
    read =
      (function
      | DUInt8 value -> value
      | _ -> incorrectArgs ())
    write = DUInt8 }


let private signed16 =
  { name = "Int16"
    knownType = KTInt16
    read =
      (function
      | DInt16 value -> value
      | _ -> incorrectArgs ())
    write = DInt16 }


let private unsigned16 =
  { name = "UInt16"
    knownType = KTUInt16
    read =
      (function
      | DUInt16 value -> value
      | _ -> incorrectArgs ())
    write = DUInt16 }


let private signed32 =
  { name = "Int32"
    knownType = KTInt32
    read =
      (function
      | DInt32 value -> value
      | _ -> incorrectArgs ())
    write = DInt32 }


let private unsigned32 =
  { name = "UInt32"
    knownType = KTUInt32
    read =
      (function
      | DUInt32 value -> value
      | _ -> incorrectArgs ())
    write = DUInt32 }


let private signed64 =
  { name = "Int64"
    knownType = KTInt64
    read =
      (function
      | DInt64 value -> value
      | _ -> incorrectArgs ())
    write = DInt64 }


let private unsigned64 =
  { name = "UInt64"
    knownType = KTUInt64
    read =
      (function
      | DUInt64 value -> value
      | _ -> incorrectArgs ())
    write = DUInt64 }


let private signed128 =
  { name = "Int128"
    knownType = KTInt128
    read =
      (function
      | DInt128 value -> value
      | _ -> incorrectArgs ())
    write = DInt128 }


let private unsigned128 =
  { name = "UInt128"
    knownType = KTUInt128
    read =
      (function
      | DUInt128 value -> value
      | _ -> incorrectArgs ())
    write = DUInt128 }


/// Each pair has a monomorphic builtin with a native representation on both sides.
let private conversion source target returnType suffix convert : BuiltInFn =
  { name = fn ($"{target.name.ToLowerInvariant()}From{source.name}") 0
    typeParams = []
    parameters =
      [ Param.make "value" (TypeReference.fromKnownType source.knownType) "" ]
    returnType = returnType
    description = $"Converts <type {source.name}> to <type {target.name}>.{suffix}"
    fn =
      (function
      | struct (_, _, _, [| value |]) -> convert (source.read value)
      | _ -> incorrectArgs ())
    previewable = Pure
    callEffects = Set.empty
    deprecated = NotDeprecated }


/// Every source value fits the destination.
let private widen source target cast =
  conversion
    source
    target
    (TypeReference.fromKnownType target.knownType)
    ""
    (fun value -> target.write (cast value))


/// Check the destination bounds before applying the native cast.
let private checkedCast source target withinRange cast =
  conversion
    source
    target
    (TypeReference.option (TypeReference.fromKnownType target.knownType))
    " Returns {{None}} if the value is outside the target range."
    (fun value ->
      if withinRange value then
        Dval.optionSome target.knownType (target.write (cast value))
      else
        Dval.optionNone target.knownType)


let inline private inRange lower upper value = value >= lower && value <= upper


/// The six existing widenings to Int64 remain registered by Int64.fs.
let private fns () : List<BuiltInFn> =
  [ checkedCast
      unsigned8
      signed8
      (fun value -> value <= System.Byte.CreateTruncating System.SByte.MaxValue)
      System.SByte.CreateTruncating

    checkedCast
      signed16
      signed8
      (inRange
        (System.Int16.CreateTruncating System.SByte.MinValue)
        (System.Int16.CreateTruncating System.SByte.MaxValue))
      System.SByte.CreateTruncating

    checkedCast
      unsigned16
      signed8
      (fun value -> value <= System.UInt16.CreateTruncating System.SByte.MaxValue)
      System.SByte.CreateTruncating

    checkedCast
      signed32
      signed8
      (inRange
        (System.Int32.CreateTruncating System.SByte.MinValue)
        (System.Int32.CreateTruncating System.SByte.MaxValue))
      System.SByte.CreateTruncating

    checkedCast
      unsigned32
      signed8
      (fun value -> value <= System.UInt32.CreateTruncating System.SByte.MaxValue)
      System.SByte.CreateTruncating

    checkedCast
      signed64
      signed8
      (inRange
        (System.Int64.CreateTruncating System.SByte.MinValue)
        (System.Int64.CreateTruncating System.SByte.MaxValue))
      System.SByte.CreateTruncating

    checkedCast
      unsigned64
      signed8
      (fun value -> value <= System.UInt64.CreateTruncating System.SByte.MaxValue)
      System.SByte.CreateTruncating

    checkedCast
      signed128
      signed8
      (inRange
        (System.Int128.CreateTruncating System.SByte.MinValue)
        (System.Int128.CreateTruncating System.SByte.MaxValue))
      System.SByte.CreateTruncating

    checkedCast
      unsigned128
      signed8
      (fun value -> value <= System.UInt128.CreateTruncating System.SByte.MaxValue)
      System.SByte.CreateTruncating

    checkedCast
      signed8
      unsigned8
      (fun value -> value >= 0y)
      System.Byte.CreateTruncating

    checkedCast
      signed16
      unsigned8
      (fun value ->
        value >= 0s && value <= System.Int16.CreateTruncating System.Byte.MaxValue)
      System.Byte.CreateTruncating

    checkedCast
      unsigned16
      unsigned8
      (fun value -> value <= System.UInt16.CreateTruncating System.Byte.MaxValue)
      System.Byte.CreateTruncating

    checkedCast
      signed32
      unsigned8
      (fun value ->
        value >= 0 && value <= System.Int32.CreateTruncating System.Byte.MaxValue)
      System.Byte.CreateTruncating

    checkedCast
      unsigned32
      unsigned8
      (fun value -> value <= System.UInt32.CreateTruncating System.Byte.MaxValue)
      System.Byte.CreateTruncating

    checkedCast
      signed64
      unsigned8
      (fun value ->
        value >= 0L && value <= System.Int64.CreateTruncating System.Byte.MaxValue)
      System.Byte.CreateTruncating

    checkedCast
      unsigned64
      unsigned8
      (fun value -> value <= System.UInt64.CreateTruncating System.Byte.MaxValue)
      System.Byte.CreateTruncating

    checkedCast
      signed128
      unsigned8
      (fun value ->
        value >= System.Int128.Zero
        && value <= System.Int128.CreateTruncating System.Byte.MaxValue)
      System.Byte.CreateTruncating

    checkedCast
      unsigned128
      unsigned8
      (fun value -> value <= System.UInt128.CreateTruncating System.Byte.MaxValue)
      System.Byte.CreateTruncating

    widen signed8 signed16 System.Int16.CreateTruncating

    widen unsigned8 signed16 System.Int16.CreateTruncating

    checkedCast
      unsigned16
      signed16
      (fun value -> value <= System.UInt16.CreateTruncating System.Int16.MaxValue)
      System.Int16.CreateTruncating

    checkedCast
      signed32
      signed16
      (inRange
        (System.Int32.CreateTruncating System.Int16.MinValue)
        (System.Int32.CreateTruncating System.Int16.MaxValue))
      System.Int16.CreateTruncating

    checkedCast
      unsigned32
      signed16
      (fun value -> value <= System.UInt32.CreateTruncating System.Int16.MaxValue)
      System.Int16.CreateTruncating

    checkedCast
      signed64
      signed16
      (inRange
        (System.Int64.CreateTruncating System.Int16.MinValue)
        (System.Int64.CreateTruncating System.Int16.MaxValue))
      System.Int16.CreateTruncating

    checkedCast
      unsigned64
      signed16
      (fun value -> value <= System.UInt64.CreateTruncating System.Int16.MaxValue)
      System.Int16.CreateTruncating

    checkedCast
      signed128
      signed16
      (inRange
        (System.Int128.CreateTruncating System.Int16.MinValue)
        (System.Int128.CreateTruncating System.Int16.MaxValue))
      System.Int16.CreateTruncating

    checkedCast
      unsigned128
      signed16
      (fun value -> value <= System.UInt128.CreateTruncating System.Int16.MaxValue)
      System.Int16.CreateTruncating

    checkedCast
      signed8
      unsigned16
      (fun value -> value >= 0y)
      System.UInt16.CreateTruncating

    widen unsigned8 unsigned16 System.UInt16.CreateTruncating

    checkedCast
      signed16
      unsigned16
      (fun value -> value >= 0s)
      System.UInt16.CreateTruncating

    checkedCast
      signed32
      unsigned16
      (fun value ->
        value >= 0 && value <= System.Int32.CreateTruncating System.UInt16.MaxValue)
      System.UInt16.CreateTruncating

    checkedCast
      unsigned32
      unsigned16
      (fun value -> value <= System.UInt32.CreateTruncating System.UInt16.MaxValue)
      System.UInt16.CreateTruncating

    checkedCast
      signed64
      unsigned16
      (fun value ->
        value >= 0L && value <= System.Int64.CreateTruncating System.UInt16.MaxValue)
      System.UInt16.CreateTruncating

    checkedCast
      unsigned64
      unsigned16
      (fun value -> value <= System.UInt64.CreateTruncating System.UInt16.MaxValue)
      System.UInt16.CreateTruncating

    checkedCast
      signed128
      unsigned16
      (fun value ->
        value >= System.Int128.Zero
        && value <= System.Int128.CreateTruncating System.UInt16.MaxValue)
      System.UInt16.CreateTruncating

    checkedCast
      unsigned128
      unsigned16
      (fun value -> value <= System.UInt128.CreateTruncating System.UInt16.MaxValue)
      System.UInt16.CreateTruncating

    widen signed8 signed32 System.Int32.CreateTruncating

    widen unsigned8 signed32 System.Int32.CreateTruncating

    widen signed16 signed32 System.Int32.CreateTruncating

    widen unsigned16 signed32 System.Int32.CreateTruncating

    checkedCast
      unsigned32
      signed32
      (fun value -> value <= System.UInt32.CreateTruncating System.Int32.MaxValue)
      System.Int32.CreateTruncating

    checkedCast
      signed64
      signed32
      (inRange
        (System.Int64.CreateTruncating System.Int32.MinValue)
        (System.Int64.CreateTruncating System.Int32.MaxValue))
      System.Int32.CreateTruncating

    checkedCast
      unsigned64
      signed32
      (fun value -> value <= System.UInt64.CreateTruncating System.Int32.MaxValue)
      System.Int32.CreateTruncating

    checkedCast
      signed128
      signed32
      (inRange
        (System.Int128.CreateTruncating System.Int32.MinValue)
        (System.Int128.CreateTruncating System.Int32.MaxValue))
      System.Int32.CreateTruncating

    checkedCast
      unsigned128
      signed32
      (fun value -> value <= System.UInt128.CreateTruncating System.Int32.MaxValue)
      System.Int32.CreateTruncating

    checkedCast
      signed8
      unsigned32
      (fun value -> value >= 0y)
      System.UInt32.CreateTruncating

    widen unsigned8 unsigned32 System.UInt32.CreateTruncating

    checkedCast
      signed16
      unsigned32
      (fun value -> value >= 0s)
      System.UInt32.CreateTruncating

    widen unsigned16 unsigned32 System.UInt32.CreateTruncating

    checkedCast
      signed32
      unsigned32
      (fun value -> value >= 0)
      System.UInt32.CreateTruncating

    checkedCast
      signed64
      unsigned32
      (fun value ->
        value >= 0L && value <= System.Int64.CreateTruncating System.UInt32.MaxValue)
      System.UInt32.CreateTruncating

    checkedCast
      unsigned64
      unsigned32
      (fun value -> value <= System.UInt64.CreateTruncating System.UInt32.MaxValue)
      System.UInt32.CreateTruncating

    checkedCast
      signed128
      unsigned32
      (fun value ->
        value >= System.Int128.Zero
        && value <= System.Int128.CreateTruncating System.UInt32.MaxValue)
      System.UInt32.CreateTruncating

    checkedCast
      unsigned128
      unsigned32
      (fun value -> value <= System.UInt128.CreateTruncating System.UInt32.MaxValue)
      System.UInt32.CreateTruncating

    checkedCast
      unsigned64
      signed64
      (fun value -> value <= System.UInt64.CreateTruncating System.Int64.MaxValue)
      System.Int64.CreateTruncating

    checkedCast
      signed128
      signed64
      (inRange
        (System.Int128.CreateTruncating System.Int64.MinValue)
        (System.Int128.CreateTruncating System.Int64.MaxValue))
      System.Int64.CreateTruncating

    checkedCast
      unsigned128
      signed64
      (fun value -> value <= System.UInt128.CreateTruncating System.Int64.MaxValue)
      System.Int64.CreateTruncating

    checkedCast
      signed8
      unsigned64
      (fun value -> value >= 0y)
      System.UInt64.CreateTruncating

    widen unsigned8 unsigned64 System.UInt64.CreateTruncating

    checkedCast
      signed16
      unsigned64
      (fun value -> value >= 0s)
      System.UInt64.CreateTruncating

    widen unsigned16 unsigned64 System.UInt64.CreateTruncating

    checkedCast
      signed32
      unsigned64
      (fun value -> value >= 0)
      System.UInt64.CreateTruncating

    widen unsigned32 unsigned64 System.UInt64.CreateTruncating

    checkedCast
      signed64
      unsigned64
      (fun value -> value >= 0L)
      System.UInt64.CreateTruncating

    checkedCast
      signed128
      unsigned64
      (fun value ->
        value >= System.Int128.Zero
        && value <= System.Int128.CreateTruncating System.UInt64.MaxValue)
      System.UInt64.CreateTruncating

    checkedCast
      unsigned128
      unsigned64
      (fun value -> value <= System.UInt128.CreateTruncating System.UInt64.MaxValue)
      System.UInt64.CreateTruncating

    widen signed8 signed128 System.Int128.CreateTruncating

    widen unsigned8 signed128 System.Int128.CreateTruncating

    widen signed16 signed128 System.Int128.CreateTruncating

    widen unsigned16 signed128 System.Int128.CreateTruncating

    widen signed32 signed128 System.Int128.CreateTruncating

    widen unsigned32 signed128 System.Int128.CreateTruncating

    widen signed64 signed128 System.Int128.CreateTruncating

    widen unsigned64 signed128 System.Int128.CreateTruncating

    checkedCast
      unsigned128
      signed128
      (fun value -> value <= System.UInt128.CreateTruncating System.Int128.MaxValue)
      System.Int128.CreateTruncating

    widen unsigned8 unsigned128 System.UInt128.CreateTruncating

    widen unsigned16 unsigned128 System.UInt128.CreateTruncating

    widen unsigned32 unsigned128 System.UInt128.CreateTruncating

    widen unsigned64 unsigned128 System.UInt128.CreateTruncating

    checkedCast
      signed8
      unsigned128
      (fun value -> value >= 0y)
      System.UInt128.CreateTruncating

    checkedCast
      signed16
      unsigned128
      (fun value -> value >= 0s)
      System.UInt128.CreateTruncating

    checkedCast
      signed32
      unsigned128
      (fun value -> value >= 0)
      System.UInt128.CreateTruncating

    checkedCast
      signed64
      unsigned128
      (fun value -> value >= 0L)
      System.UInt128.CreateTruncating

    checkedCast
      signed128
      unsigned128
      (fun value -> value >= System.Int128.Zero)
      System.UInt128.CreateTruncating ]


let builtins () = LibExecution.Builtin.make [] (fns ())
