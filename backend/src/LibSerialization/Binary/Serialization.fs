/// Custom binary serialization for Dark values
module LibSerialization.Binary.Serialization

open System
open System.IO
open System.Threading.Tasks
open Prelude

module RT = LibExecution.RuntimeTypes
module PT = LibExecution.ProgramTypes

open LibSerialization.Binary.BaseFormat
open LibSerialization.Binary.Serializers.Common
open LibSerialization.Binary.Serializers


// Stringifying the id is deferred to the error path: `string id` on a generic 'ID can route
// through F#'s reflection-based ToString for union types (e.g. `type Hash = Hash of
// string`), which is broken under AOT trimming.
let wrap (idF : unit -> string) (f : unit -> 'a) : 'a =
  try
    f ()
  with e ->
    let id =
      try
        idF ()
      with idEx ->
        $"<id stringification failed: {idEx.GetType().Name}>"

    Exception.InternalException(
      "error serializing/deserializing with custom binary format",
      [ "id", id ],
      e
    )
    |> raise


/// Create an optimized serializer function with embedded error handling
/// Takes any type of ID and converts to string only when needed
let makeSerializer<'T, 'ID>
  (writer : BinaryWriter -> 'T -> unit)
  : 'ID -> 'T -> byte[] =
  fun id value ->
    wrap (fun () -> string id) (fun () ->
      // One pass into this thread's reused stream: the header with a zero length, the payload,
      // then the length patched in. The one array made is the blob itself.
      Scratch.WithStream(fun stream w ->
        Header.write w { Version = CurrentVersion; DataLength = 0u }
        writer w value
        w.Flush()

        let buffer = stream.GetBuffer()
        System.Buffers.Binary.BinaryPrimitives.WriteUInt32LittleEndian(
          System.Span<byte>(buffer, 4, 4),
          uint32 (stream.Length - 8L)
        )
        stream.ToArray()))


/// Version-dispatched deserializer: the reader receives the blob's format version, so a type whose
/// on-disk layout has changed can branch (`match version with 1u -> readV1 r | 2u -> readV2 r`). Keep
/// every historical readVN alongside one current writer; that is what lets a new binary decode an OLD
/// blob.
///
/// Readers do dispatch on it now. On the RT side it reaches the let-pattern reader, whose layout
/// changed in v11. An RT blob is a projection, but nothing on the shipped path re-folds one when
/// the format moves (see `LibDB/Releases.fs`), so an old `rt_instrs` row is read by a new binary
/// and the version has to be honoured there too.
let makeDeserializerV<'T, 'ID>
  (reader : uint32 -> BinaryReader -> 'T)
  : 'ID -> byte[] -> 'T =
  fun id data ->
    wrap (fun () -> string id) (fun () ->
      use stream = new MemoryStream(data)
      use r = new BinaryReader(stream)

      let header = Header.read r

      // Validate remaining data length
      let remainingBytes = data.Length - 8 // header is 8 bytes (2 x uint32)
      if uint32 remainingBytes <> header.DataLength then
        Validation.validateDataLength header.DataLength (uint32 remainingBytes)

      reader header.Version r)


/// Deserializer for a type with one on-disk layout: the reader never sees the blob's version.
/// Everything else uses this; `makeDeserializerV` is for a type that needs to decode two.
let makeDeserializer<'T, 'ID> (reader : BinaryReader -> 'T) : 'ID -> byte[] -> 'T =
  makeDeserializerV (fun _version r -> reader r)



module PT =
  module Hash =
    let serialize id value =
      makeSerializer
        LibSerialization.Binary.Serializers.PT.Common.Hash.write
        id
        value

    let deserialize id data =
      makeDeserializer
        LibSerialization.Binary.Serializers.PT.Common.Hash.read
        id
        data

  module ItemLocation =
    let serialize id value =
      makeSerializer
        LibSerialization.Binary.Serializers.PT.Common.ItemLocation.write
        id
        value

    let deserialize id data =
      makeDeserializer
        LibSerialization.Binary.Serializers.PT.Common.ItemLocation.read
        id
        data

  module PackageLocation =
    let serialize id value =
      makeSerializer
        LibSerialization.Binary.Serializers.PT.Common.PackageLocation.write
        id
        value

    let deserialize id data =
      makeDeserializer
        LibSerialization.Binary.Serializers.PT.Common.PackageLocation.read
        id
        data

  module PackageType =
    let serialize id value = makeSerializer PT.PackageType.write id value
    let deserialize id data = makeDeserializer PT.PackageType.read id data

  module PackageValue =
    let serialize id value = makeSerializer PT.PackageValue.write id value
    let deserialize id data = makeDeserializer PT.PackageValue.read id data

  module PackageFn =
    let serialize id value = makeSerializer PT.PackageFn.write id value
    let deserialize id data = makeDeserializer PT.PackageFn.read id data

  module Trait =
    let serialize id value = makeSerializer PT.Trait.write id value
    let deserialize id data = makeDeserializer PT.Trait.read id data

  module TraitImpl =
    let serialize id value = makeSerializer PT.Trait.TraitImpl.write id value
    let deserialize id data = makeDeserializer PT.Trait.TraitImpl.read id data

  module PackageTest =
    let serialize id value = makeSerializer PT.PackageTest.write id value
    let deserialize id data = makeDeserializer PT.PackageTest.read id data

  module PackageSecret =
    let serialize id value = makeSerializer PT.PackageSecret.write id value
    let deserialize id data = makeDeserializer PT.PackageSecret.read id data

  module PackageOp =
    let serialize id value = makeSerializer PT.PackageOp.write id value
    let deserialize id data = makeDeserializer PT.PackageOp.read id data

    /// What the item's own `serialize` gives for an `Add*` op's item, cut out of the op's blob
    /// rather than written again. An `Add*` blob is the header, one tag byte, and then the item
    /// exactly as the item's writer writes it, so the item's blob is a new header over the rest.
    ///
    /// Only a valid current-format Add blob can be sliced. The caller must also
    /// write the item again if it changed after reading (e.g. an empty hash filled in).
    let itemBlob (opBlob : byte[]) : Option<byte[]> =
      if opBlob.Length < 9 then
        None
      else
        let header = System.ReadOnlySpan<byte>(opBlob, 0, 8)
        let version =
          System.Buffers.Binary.BinaryPrimitives.ReadUInt32LittleEndian header
        let length =
          System.Buffers.Binary.BinaryPrimitives.ReadUInt32LittleEndian(
            header.Slice 4
          )
        let isAdd =
          match opBlob[8] with
          | 0uy
          | 1uy
          | 2uy
          | 15uy
          | 16uy
          | 17uy
          | 22uy -> true
          | _ -> false
        if
          version <> CurrentVersion
          || length <> uint32 (opBlob.Length - 8)
          || not isAdd
        then
          None
        else
          let item = Array.zeroCreate<byte> (opBlob.Length - 1)
          System.Buffers.Binary.BinaryPrimitives.WriteUInt32LittleEndian(
            System.Span<byte>(item, 0, 4),
            CurrentVersion
          )
          System.Buffers.Binary.BinaryPrimitives.WriteUInt32LittleEndian(
            System.Span<byte>(item, 4, 4),
            uint32 (opBlob.Length - 9)
          )
          System.Buffer.BlockCopy(opBlob, 9, item, 8, opBlob.Length - 9)
          Some item

    /// The operation kind stored in the database so queries can filter without decoding it.
    let kind (op : PT.PackageOp) : string =
      match op with
      | PT.PackageOp.AddType _ -> "add-type"
      | PT.PackageOp.AddValue _ -> "add-value"
      | PT.PackageOp.AddFn _ -> "add-fn"
      | PT.PackageOp.AddTrait _ -> "add-trait"
      | PT.PackageOp.AddTraitImpl _ -> "add-impl"
      | PT.PackageOp.AddTest _ -> "add-test"
      | PT.PackageOp.AddSecret _ -> "add-secret"
      | PT.PackageOp.SetName _ -> "set-name"
      | PT.PackageOp.Unbind _ -> "unbind"
      | PT.PackageOp.Deprecate _ -> "deprecate"
      | PT.PackageOp.Undeprecate _ -> "undeprecate"
      | PT.PackageOp.Rename _ -> "rename"
      | PT.PackageOp.SetReferenceNames _ -> "reference-names"
      | PT.PackageOp.UpdateDoc _ -> "update-doc"
      | PT.PackageOp.Decision _ -> "decision"

    /// The op, or None when THIS BUILD cannot read it. Nearly every reader wants this
    /// one rather than `deserialize`: a synced store's own log legitimately holds ops
    /// a peer authored on a newer format -- stored and left unapplied so a later
    /// build can apply them -- so local readers meet unreadable ops routinely.
    ///
    /// One decoder returns an Option, every reader tolerates, and no writer deletes
    /// what it could not decode: a rewrite deletes only the ids it read as ops.
    let tryDeserialize (id : System.Guid) (data : byte[]) : Option<PT.PackageOp> =
      try
        Some(deserialize id data)
      with _ ->
        None

    /// Unknown incoming formats remain stored and can be classified by a later build.
    let kindOfBlob id data =
      tryDeserialize id data |> Option.map kind |> Option.defaultValue "unknown"

module RT =
  module PackageType =
    let serialize id value = makeSerializer RT.PackageType.write id value
    let deserialize id data = makeDeserializer RT.PackageType.read id data

  module Dval =
    let serialize id value = makeSerializer RT.Dval.write id value
    let deserialize id data = makeDeserializer RT.Dval.read id data

  module Instructions =
    let serialize id value = makeSerializer RT.Instructions.write id value
    let deserialize id data = makeDeserializerV RT.Instructions.read id data

  module PackageValue =
    let serialize id value = makeSerializer RT.PackageValue.write id value
    let deserialize id data = makeDeserializer RT.PackageValue.read id data

  module PackageFn =
    let serialize id value = makeSerializer RT.PackageFn.write id value
    let deserialize id data = makeDeserializerV RT.PackageFn.read id data

    /// The symbol table, which travels in its own column rather than in the instruction blob.
    let serializeDebugSymbols id value =
      makeSerializer RT.PackageFn.DebugSymbols.write id value

    let deserializeDebugSymbols id data =
      makeDeserializer RT.PackageFn.DebugSymbols.read id data

  module ValueType =
    let serialize (vt : LibExecution.RuntimeTypes.ValueType) : byte[] =
      Scratch.WithStream(fun stream w ->
        RT.ValueType.write w vt
        w.Flush()
        stream.ToArray())

    let deserialize (data : byte[]) : LibExecution.RuntimeTypes.ValueType =
      use stream = new MemoryStream(data)
      use r = new BinaryReader(stream)
      RT.ValueType.read r
