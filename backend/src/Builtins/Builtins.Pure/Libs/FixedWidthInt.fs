/// Word operations and formatting for Dark fixed-width integers.
module Builtins.Pure.Libs.FixedWidthInt

open System
open System.Globalization

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts

module Dval = LibExecution.Dval


let private primitive name parameters returnType description convert : BuiltInFn =
  { name = name
    typeParams = []
    parameters = parameters
    returnType = returnType
    description = description
    fn = (fun (struct (_, _, _, args)) -> convert args)
    previewable = Pure
    callEffects = Set.empty
    deprecated = NotDeprecated }


let private unary name parameterType returnType description convert =
  primitive
    name
    [ Param.make "value" parameterType "" ]
    returnType
    description
    convert


let private words =
  [ Param.make "low" TUInt64 "The low 64 bits"
    Param.make "high" TUInt64 "The high 64 bits" ]


let private lowWord (bits : UInt128) : uint64 = UInt64.CreateTruncating bits
let private highWord (bits : UInt128) : uint64 = lowWord (bits >>> 64)


let private fns () : List<BuiltInFn> =
  [ unary (fn "uint64ToString" 0) TUInt64 TString "Stringify a UInt64." (function
      | [| DUInt64 value |] -> DString(value.ToString CultureInfo.InvariantCulture)
      | _ -> incorrectArgs ())

    unary (fn "int128ToString" 0) TInt128 TString "Stringify an Int128." (function
      | [| DInt128 value |] -> DString(value.ToString CultureInfo.InvariantCulture)
      | _ -> incorrectArgs ())

    unary (fn "uint128ToString" 0) TUInt128 TString "Stringify a UInt128." (function
      | [| DUInt128 value |] -> DString(value.ToString CultureInfo.InvariantCulture)
      | _ -> incorrectArgs ())

    unary (fn "int8ToInt64" 0) TInt8 TInt64 "Widens an Int8 to an Int64." (function
      | [| DInt8 value |] -> Dval.dint64 (int64 value)
      | _ -> incorrectArgs ())

    unary (fn "uint8ToInt64" 0) TUInt8 TInt64 "Widens a UInt8 to an Int64." (function
      | [| DUInt8 value |] -> Dval.dint64 (int64 value)
      | _ -> incorrectArgs ())

    unary (fn "int16ToInt64" 0) TInt16 TInt64 "Widens an Int16 to an Int64." (function
      | [| DInt16 value |] -> Dval.dint64 (int64 value)
      | _ -> incorrectArgs ())

    unary
      (fn "uint16ToInt64" 0)
      TUInt16
      TInt64
      "Widens a UInt16 to an Int64."
      (function
       | [| DUInt16 value |] -> Dval.dint64 (int64 value)
       | _ -> incorrectArgs ())

    unary (fn "int32ToInt64" 0) TInt32 TInt64 "Widens an Int32 to an Int64." (function
      | [| DInt32 value |] -> Dval.dint64 (int64 value)
      | _ -> incorrectArgs ())

    unary
      (fn "uint32ToInt64" 0)
      TUInt32
      TInt64
      "Widens a UInt32 to an Int64."
      (function
       | [| DUInt32 value |] -> Dval.dint64 (int64 value)
       | _ -> incorrectArgs ())

    unary
      (fn "int64ToInt8" 0)
      TInt64
      TInt8
      "Reads the low bits of an Int64 as an Int8."
      (function
       | [| DInt64 value |] -> Dval.int8 (SByte.CreateTruncating value)
       | _ -> incorrectArgs ())

    unary
      (fn "int64ToUInt8" 0)
      TInt64
      TUInt8
      "Reads the low bits of an Int64 as a UInt8."
      (function
       | [| DInt64 value |] -> Dval.uint8 (Byte.CreateTruncating value)
       | _ -> incorrectArgs ())

    unary
      (fn "int64ToInt16" 0)
      TInt64
      TInt16
      "Reads the low bits of an Int64 as an Int16."
      (function
       | [| DInt64 value |] -> DInt16(Int16.CreateTruncating value)
       | _ -> incorrectArgs ())

    unary
      (fn "int64ToUInt16" 0)
      TInt64
      TUInt16
      "Reads the low bits of an Int64 as a UInt16."
      (function
       | [| DInt64 value |] -> DUInt16(UInt16.CreateTruncating value)
       | _ -> incorrectArgs ())

    unary
      (fn "int64ToInt32" 0)
      TInt64
      TInt32
      "Reads the low bits of an Int64 as an Int32."
      (function
       | [| DInt64 value |] -> DInt32(Int32.CreateTruncating value)
       | _ -> incorrectArgs ())

    unary
      (fn "int64ToUInt32" 0)
      TInt64
      TUInt32
      "Reads the low bits of an Int64 as a UInt32."
      (function
       | [| DInt64 value |] -> DUInt32(UInt32.CreateTruncating value)
       | _ -> incorrectArgs ())

    unary
      (fn "int64ToUInt64Bits" 0)
      TInt64
      TUInt64
      "Interprets an Int64's bits as a UInt64."
      (function
       | [| DInt64 value |] -> DUInt64(UInt64.CreateTruncating value)
       | _ -> incorrectArgs ())

    unary
      (fn "uint64ToInt64Bits" 0)
      TUInt64
      TInt64
      "Interprets a UInt64's bits as an Int64."
      (function
       | [| DUInt64 value |] -> Dval.dint64 (Int64.CreateTruncating value)
       | _ -> incorrectArgs ())

    unary
      (fn "int128Low" 0)
      TInt128
      TUInt64
      "Returns the low 64 bits of an Int128."
      (function
       | [| DInt128 value |] -> DUInt64(UInt64.CreateTruncating value)
       | _ -> incorrectArgs ())

    unary
      (fn "int128High" 0)
      TInt128
      TUInt64
      "Returns the high 64 bits of an Int128."
      (function
       | [| DInt128 value |] -> DUInt64(highWord (UInt128.CreateTruncating value))
       | _ -> incorrectArgs ())

    primitive
      (fn "int128FromWords" 0)
      words
      TInt128
      "Constructs an Int128 from its two 64-bit words."
      (function
       | [| DUInt64 low; DUInt64 high |] -> DInt128(Int128(high, low))
       | _ -> incorrectArgs ())

    unary
      (fn "uint128Low" 0)
      TUInt128
      TUInt64
      "Returns the low 64 bits of a UInt128."
      (function
       | [| DUInt128 value |] -> DUInt64(lowWord value)
       | _ -> incorrectArgs ())

    unary
      (fn "uint128High" 0)
      TUInt128
      TUInt64
      "Returns the high 64 bits of a UInt128."
      (function
       | [| DUInt128 value |] -> DUInt64(highWord value)
       | _ -> incorrectArgs ())

    primitive
      (fn "uint128FromWords" 0)
      words
      TUInt128
      "Constructs a UInt128 from its two 64-bit words."
      (function
       | [| DUInt64 low; DUInt64 high |] -> DUInt128(UInt128(high, low))
       | _ -> incorrectArgs ()) ]


let builtins () = LibExecution.Builtin.make [] (fns ())
