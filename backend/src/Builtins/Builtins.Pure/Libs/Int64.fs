module Builtins.Pure.Libs.Int64

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts

module VT = LibExecution.ValueType
module Dval = LibExecution.Dval
module RTE = RuntimeError


let fns () : List<BuiltInFn> =
  [ { name = fn "int64ToFloat64" 0
      typeParams = []
      parameters = [ Param.make "a" TInt64 "" ]
      returnType = TFloat64
      description = "Converts an <type Int64> to a <type Float64>"
      fn =
        (function
        | _, _, _, [| DInt64 a |] -> (DFloat64(float a))
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "int64ToString" 0
      typeParams = []
      parameters = [ Param.make "int" TInt64 "" ]
      returnType = TString
      description = "Stringify <param int>"
      fn =
        (function
        | _, _, _, [| DInt64 int |] -> (DString(Dval.int64ToString int))
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "int64FromInt8" 0
      typeParams = []
      parameters = [ Param.make "a" TInt8 "" ]
      returnType = TInt64
      description = "Converts an <type Int8> to an <type Int64>"
      fn =
        (function
        | _, _, _, [| DInt8 a |] -> DInt64(int64 a)
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "int64FromUInt8" 0
      typeParams = []
      parameters = [ Param.make "a" TUInt8 "" ]
      returnType = TInt64
      description = "Converts a <type UInt8> to an <type Int64>"
      fn =
        (function
        | _, _, _, [| DUInt8 a |] -> DInt64(int64 a)
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "int64FromInt16" 0
      typeParams = []
      parameters = [ Param.make "a" TInt16 "" ]
      returnType = TInt64
      description = "Converts an <type Int16> to an <type Int64>"
      fn =
        (function
        | _, _, _, [| DInt16 a |] -> DInt64(int64 a)
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "int64FromUInt16" 0
      typeParams = []
      parameters = [ Param.make "a" TUInt16 "" ]
      returnType = TInt64
      description = "Converts a <type UInt16> to an <type Int64>"
      fn =
        (function
        | _, _, _, [| DUInt16 a |] -> DInt64(int64 a)
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "int64FromInt32" 0
      typeParams = []
      parameters = [ Param.make "a" TInt32 "" ]
      returnType = TInt64
      description = "Converts an <type Int32> to an <type Int64>"
      fn =
        (function
        | _, _, _, [| DInt32 a |] -> DInt64(int64 a)
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "int64FromUInt32" 0
      typeParams = []
      parameters = [ Param.make "a" TUInt32 "" ]
      returnType = TInt64
      description = "Converts a <type UInt32> to an <type Int64>"
      fn =
        (function
        | _, _, _, [| DUInt32 a |] -> DInt64(int64 a)
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated } ]


let builtins () = LibExecution.Builtin.make [] (fns ())
