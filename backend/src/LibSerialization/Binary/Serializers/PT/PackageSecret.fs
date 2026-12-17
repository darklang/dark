module LibSerialization.Binary.Serializers.PT.PackageSecret

open System.IO
open Prelude

open LibExecution.ProgramTypes

open LibSerialization.Binary.Serializers.Common
open LibSerialization.Binary.Serializers.PT.Common

let private kindByte (kind : LibExecution.HostSecrets.Kind) : byte =
  match kind with
  | LibExecution.HostSecrets.Text -> 0uy
  | LibExecution.HostSecrets.Bytes -> 1uy
  | LibExecution.HostSecrets.Json -> 2uy

let private kindOfByte (b : byte) : LibExecution.HostSecrets.Kind =
  match b with
  | 0uy -> LibExecution.HostSecrets.Text
  | 1uy -> LibExecution.HostSecrets.Bytes
  | 2uy -> LibExecution.HostSecrets.Json
  | _ -> raiseFormatError $"Invalid secret kind: {b}"

let write (w : BinaryWriter) (secret : PackageSecret.PackageSecret) : unit =
  Hash.write w secret.hash
  String.write w secret.description
  Guid.write w secret.key
  w.Write(kindByte secret.kind)

let read (r : BinaryReader) : PackageSecret.PackageSecret =
  let hash = Hash.read r
  let description = String.read r
  let key = Guid.read r
  { hash = hash
    description = description
    key = key
    kind = kindOfByte (r.ReadByte()) }
