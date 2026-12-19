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
