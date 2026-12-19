module Builtins.Pure.Libs.DateTime

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts
module Dval = LibExecution.Dval


let fns () : List<BuiltInFn> =
  [ { name = fn "dateTimeFromMicroseconds" 0
      typeParams = []
      parameters =
        [ Param.make "microseconds" TInt64 "Microseconds since the Unix epoch" ]
      returnType = TDateTime
      description = "The DateTime <param microseconds> after 1970-01-01T00:00:00Z"
      fn =
        (function
        | _, _, _, [| DInt64 micros |] -> DDateTime micros
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated }


    { name = fn "dateTimeAdd" 0
      typeParams = []
      parameters =
        [ Param.make "date" TDateTime ""
          Param.make "count" TInt64 "How many units to move by"
          Param.make "unit" TInt64 "Microseconds per unit" ]
      returnType = TDateTime
      description =
        "<param date> moved by <param count> units of <param unit> microseconds each"
      fn =
        (function
        | _, _, _, [| DDateTime micros; DInt64 count; DInt64 unit |] ->
          let total = bigint micros + bigint count * bigint unit
          if
            total < bigint System.Int64.MinValue
            || total > bigint System.Int64.MaxValue
          then
            outOfRange RuntimeError.BigInts.DateTime (DInt64 count)
          else
            DDateTime(int64 total)
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = set [ LibExecution.Effects.Effect.Raise ]
      deprecated = NotDeprecated }


    { name = fn "dateTimeToMicroseconds" 0
      typeParams = []
      parameters = [ Param.make "date" TDateTime "" ]
      returnType = TInt64
      description =
        "Microseconds since the Unix epoch; the inverse of <fn dateTimeFromMicroseconds>"
      fn =
        (function
        | _, _, _, [| DDateTime micros |] -> Dval.dint64 micros
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated } ]

let builtins () = LibExecution.Builtin.make [] (fns ())
