/// <summary>
/// Builtin functions for cryptography
///
/// Digests, picked by `Stdlib.Crypto.DigestAlgorithm`. HMAC is Dark over the digest.
/// </summary>
module Builtins.Pure.Libs.Crypto

open System.Security.Cryptography

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts

module VT = LibExecution.ValueType
module Dval = LibExecution.Dval
module Bytes = LibExecution.Bytes
module PackageRefs = LibExecution.PackageRefs

/// `Stdlib.Crypto.DigestAlgorithm`, which picks the hash for `cryptoDigest`. The case
/// names are matched as strings.
let private digestAlgorithmType () =
  TCustomType(
    { originalName = []
      resolved =
        Ok(FQTypeName.fqPackage (PackageRefs.Type.Stdlib.cryptoDigestAlgorithm ())) },
    []
  )


let fns () : List<BuiltInFn> =
  [ { name = fn "cryptoDigest" 0
      typeParams = []
      parameters =
        [ Param.make "algorithm" (digestAlgorithmType ()) ""
          Param.make "data" TBytes "" ]
      returnType = TBytes
      description = "Computes the <param algorithm> digest of the given <param data>"
      fn =
        (function
        | state, _, _, [| DEnum(_, _, [], algorithm, []); DBytes ref |] ->
          let hash (data : byte[]) : byte[] =
            let span = System.ReadOnlySpan data
            match algorithm with
            | "Md5" -> MD5.HashData span
            | "Sha1" -> SHA1.HashData span
            | "Sha256" -> SHA256.HashData span
            | "Sha384" -> SHA384.HashData span
            | _ -> incorrectArgs ()
          Bytes.withBytes state ref (fun data -> (Bytes.newEphemeral (hash data)))
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated } ]

let builtins () = LibExecution.Builtin.make [] (fns ())
