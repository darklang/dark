module Builtins.Pure.Builtin

open LibExecution.RuntimeTypes

module Builtin = LibExecution.Builtin

let fnRenames : Builtin.FnRenames = []

let builtins () : Builtins =
  Builtin.combine
    [ Libs.NoModule.builtins ()

      Libs.Bool.builtins ()

      Libs.Int64.builtins ()
      Libs.FixedWidthInt.builtins ()
      Libs.BigInt.builtins ()

      Libs.Float64.builtins ()
      Libs.Float32.builtins ()
      Libs.Decimal.builtins ()

      Libs.Math.builtins ()

      Libs.Bytes.builtins ()
      Libs.Stream.builtins ()

      Libs.Char.builtins ()
      Libs.String.builtins ()
      Libs.Regex.builtins ()

      Libs.List.builtins ()
      Libs.Dict.builtins ()

      Libs.DateTime.builtins ()
      Libs.Uuid.builtins ()

      Libs.Base64.builtins ()
      Libs.Compression.builtins ()
      Libs.Base16.builtins ()
      Libs.Utf8.builtins ()

      Libs.Json.builtins ()

      Libs.Crypto.builtins ()
      Libs.X509.builtins () ]
    fnRenames
