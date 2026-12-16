module LibSerialization.Binary.Serializers.PT.PackageSecret

open System.IO
open Prelude

open LibExecution.ProgramTypes

open LibSerialization.Binary.Serializers.Common
open LibSerialization.Binary.Serializers.PT.Common

let write (w : BinaryWriter) (secret : PackageSecret.PackageSecret) : unit =
  Hash.write w secret.hash
  String.write w secret.description
  Guid.write w secret.key

let read (r : BinaryReader) : PackageSecret.PackageSecret =
  { hash = Hash.read r; description = String.read r; key = Guid.read r }
