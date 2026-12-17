/// Decoding compressed bytes.
module Builtins.Pure.Libs.Compression

open System.IO
open System.IO.Compression

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts

module Dval = LibExecution.Dval
module Bytes = LibExecution.Bytes
module PackageRefs = LibExecution.PackageRefs
module NR = LibExecution.RuntimeTypes.NameResolution

let private gzipErrorType () =
  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.compressionGzipError ())

/// The most a decoded body may be, as the HTTP client buffers at most this much.
let private limit = 100L * 1024L * 1024L

/// <param data> inflated, or the case of `Stdlib.Compression.GzipError` saying why not.
let private gunzip (data : byte[]) : Result<byte[], string> =
  if data.Length < 18 || data[0] <> 0x1fuy || data[1] <> 0x8buy then
    Error "NotGzip"
  else
    try
      use input = new MemoryStream(data)
      use gzip = new GZipStream(input, CompressionMode.Decompress)
      use output = new MemoryStream()
      let buffer = Array.zeroCreate<byte> 81920
      // the trailer's length, which a stream cut short does not end with
      let length = System.BitConverter.ToUInt32(data, data.Length - 4)
      let rec copy () =
        let n = gzip.Read(buffer, 0, buffer.Length)
        if n = 0 then
          if uint32 output.Length = length then
            Ok(output.ToArray())
          else
            Error "Corrupt"
        elif output.Length + int64 n > limit then
          Error "TooLarge"
        else
          output.Write(buffer, 0, n)
          copy ()
      copy ()
    with
    | :? InvalidDataException
    | :? EndOfStreamException -> Error "Corrupt"


let fns () : List<BuiltInFn> =
  [ { name = fn "gzipDecode" 0
      typeParams = []
      parameters = [ Param.make "data" TBytes "A gzip stream (RFC 1952)" ]
      returnType =
        TypeReference.result TBytes (TCustomType(NR.ok (gzipErrorType ()), []))
      description =
        "Decodes the gzip stream <param data>, or says why it is not one: "
        + "{{NotGzip}}, {{Corrupt}}, or {{TooLarge}} past 100 MB decoded"
      fn =
        let errorKT = KTCustomType(gzipErrorType (), [])
        (function
        | state, _, _, [| DBytes ref |] ->
          Bytes.withBytes state ref (fun data ->
            match gunzip data with
            | Ok bytes -> Dval.resultOk KTBytes errorKT (Bytes.newEphemeral bytes)
            | Error case ->
              let typ = gzipErrorType ()
              Dval.resultError KTBytes errorKT (DEnum(typ, typ, [], case, [])))
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated } ]


let builtins () = LibExecution.Builtin.make [] (fns ())
