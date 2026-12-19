module LibSerialization.Binary.Serializers.PT.PackageOp

open System
open System.IO
open Prelude

open LibExecution.ProgramTypes

open LibSerialization.Binary.Serializers.Common
open LibSerialization.Binary.Serializers.PT.Common


// -- Reference --

module Reference =
  let write (w : BinaryWriter) (r : Reference) : unit =
    match r with
    | PackageType h ->
      w.Write(0uy)
      Hash.write w h
    | PackageValue h ->
      w.Write(1uy)
      Hash.write w h
    | PackageFn h ->
      w.Write(2uy)
      Hash.write w h
    | PackageTrait h ->
      w.Write(3uy)
      Hash.write w h
    | PackageTraitImpl h ->
      w.Write(4uy)
      Hash.write w h
    | PackageSecret h ->
      w.Write(6uy)
      Hash.write w h
    | PackageTest h ->
      w.Write(5uy)
      Hash.write w h

  let read (r : BinaryReader) : Reference =
    match r.ReadByte() with
    | 0uy -> PackageType(Hash.read r)
    | 1uy -> PackageValue(Hash.read r)
    | 2uy -> PackageFn(Hash.read r)
    | 3uy -> PackageTrait(Hash.read r)
    | 4uy -> PackageTraitImpl(Hash.read r)
    | 5uy -> PackageTest(Hash.read r)
    | 6uy -> PackageSecret(Hash.read r)
    | b -> raiseFormatError $"Invalid Reference tag: {b}"


// -- DeprecationKind --

module DeprecationKind =
  let write (w : BinaryWriter) (k : DeprecationKind) : unit =
    match k with
    | WithReplacement ref ->
      w.Write(0uy)
      Reference.write w ref
    | Harmful -> w.Write(1uy)
    | Deprecated -> w.Write(2uy)

  let read (r : BinaryReader) : DeprecationKind =
    match r.ReadByte() with
    | 0uy -> WithReplacement(Reference.read r)
    | 1uy -> Harmful
    | 2uy -> Deprecated
    | b -> raiseFormatError $"Invalid DeprecationKind tag: {b}"


// -- DecisionKind --

module DecisionKind =
  let write (w : BinaryWriter) (k : DecisionKind) : unit =
    match k with
    | Override target ->
      w.Write(0uy)
      Reference.write w target
    | Restore(revision, target, names) ->
      w.Write(2uy)
      Guid.write w revision
      Reference.write w target
      List.write
        w
        (fun w (reference, location) ->
          Reference.write w reference
          match location with
          | None -> w.Write(0uy)
          | Some location ->
            w.Write(1uy)
            ItemLocation.write w location)
        names
    | Ack findingId ->
      w.Write(1uy)
      String.write w findingId

  let read (r : BinaryReader) : DecisionKind =
    match r.ReadByte() with
    | 0uy -> Override(Reference.read r)
    | 1uy -> Ack(String.read r)
    | 2uy ->
      let revision = Guid.read r
      let target = Reference.read r
      let names =
        List.read r (fun r ->
          let reference = Reference.read r
          let location =
            match r.ReadByte() with
            | 0uy -> None
            | 1uy -> Some(ItemLocation.read r)
            | b -> raiseFormatError $"Invalid reference location tag: {b}"
          reference, location)
      Restore(revision, target, names)
    | b -> raiseFormatError $"Invalid DecisionKind tag: {b}"



// -- DocPart --

module DocPart =
  let write (w : BinaryWriter) (part : DocPart) : unit =
    match part with
    | DocPart.WholeItem -> w.Write(0uy)
    | DocPart.RecordField name ->
      w.Write(1uy)
      String.write w name
    | DocPart.EnumCase name ->
      w.Write(2uy)
      String.write w name
    | DocPart.Parameter index ->
      w.Write(3uy)
      w.Write(index)
    | DocPart.ParameterName index ->
      w.Write(4uy)
      w.Write(index)

  let read (r : BinaryReader) : DocPart =
    match r.ReadByte() with
    | 0uy -> DocPart.WholeItem
    | 1uy -> DocPart.RecordField(String.read r)
    | 2uy -> DocPart.EnumCase(String.read r)
    | 3uy -> DocPart.Parameter(r.ReadInt32())
    | 4uy -> DocPart.ParameterName(r.ReadInt32())
    | b -> raiseFormatError $"Invalid DocPart tag: {b}"


// -- PackageOp --

let private writeSnapshot (w : BinaryWriter) (snapshot : ReferenceNamesSnapshot) =
  let { location = location; target = target; names = names; restating = restating } =
    snapshot
  ItemLocation.write w location
  Reference.write w target
  w.Write(List.length names)
  for (reference, location) in names do
    Reference.write w reference
    match location with
    | None -> w.Write(0uy)
    | Some loc ->
      w.Write(1uy)
      ItemLocation.write w loc
  match restating with
  | None -> w.Write(0uy)
  | Some stamp ->
    w.Write(1uy)
    String.write w stamp

let private readSnapshot (r : BinaryReader) : ReferenceNamesSnapshot =
  let location = ItemLocation.read r
  let target = Reference.read r
  let count = r.ReadInt32()
  if count < 0 then raiseFormatError "Invalid reference names count"
  let names =
    List.init count (fun _ ->
      let reference = Reference.read r
      let location =
        match r.ReadByte() with
        | 0uy -> None
        | 1uy -> Some(ItemLocation.read r)
        | b -> raiseFormatError $"Invalid reference location tag: {b}"
      reference, location)
  let restating =
    match r.ReadByte() with
    | 0uy -> None
    | 1uy -> Some(String.read r)
    | b -> raiseFormatError $"Invalid reference names restating tag: {b}"
  { location = location; target = target; names = names; restating = restating }



/// The highest tag `write` uses. A new op kind takes the next tag and moves this up; stores record
/// it (`store_meta.op_tag`), so an older dark refuses a store holding kinds it can't read.
let highestTag : byte = 22uy

let write (w : BinaryWriter) (op : PackageOp) : unit =
  match op with
  | PackageOp.AddType typ ->
    w.Write(0uy)
    LibSerialization.Binary.Serializers.PT.PackageType.write w typ
  | PackageOp.AddValue value ->
    w.Write(1uy)
    LibSerialization.Binary.Serializers.PT.PackageValue.write w value
  | PackageOp.AddFn fn ->
    w.Write(2uy)
    LibSerialization.Binary.Serializers.PT.PackageFn.write w fn
  | PackageOp.AddTrait t ->
    w.Write(15uy)
    LibSerialization.Binary.Serializers.PT.Trait.write w t
  | PackageOp.AddTraitImpl i ->
    w.Write(16uy)
    LibSerialization.Binary.Serializers.PT.Trait.TraitImpl.write w i
  | PackageOp.AddTest test ->
    // New op kinds never recycle retired tags; 15 and 16 are traits'.
    w.Write(17uy)
    LibSerialization.Binary.Serializers.PT.PackageTest.write w test
  | PackageOp.AddSecret secret ->
    w.Write(22uy)
    LibSerialization.Binary.Serializers.PT.PackageSecret.write w secret
  | PackageOp.SetName(location, target, previous) ->
    w.Write(3uy)
    ItemLocation.write w location
    Reference.write w target
    // A presence byte, not a sentinel hash: "no predecessor known" and "replaced the empty hash" are
    // different facts and only one of them is representable as a string.
    match previous with
    | None -> w.Write(0uy)
    | Some(Hash h) ->
      w.Write(1uy)
      String.write w h
  | PackageOp.Unbind(location, previous) ->
    w.Write(12uy)
    PackageLocation.write w location
    match previous with
    | None -> w.Write(0uy)
    | Some(Hash h) ->
      w.Write(1uy)
      String.write w h
  // 20 and 21, not 4 and 5: those carried no location, from when a deprecation keyed on content.
  | PackageOp.Deprecate(location, target, kind, message, restating) ->
    w.Write(20uy)
    PackageLocation.write w location
    Option.write w Hash.write target
    DeprecationKind.write w kind
    String.write w message
    Option.write w String.write restating
  | PackageOp.Undeprecate(location, target, restating) ->
    w.Write(21uy)
    PackageLocation.write w location
    Option.write w Hash.write target
    Option.write w String.write restating
  | PackageOp.Rename(oldLocation, newLocation, target, references, stamp) ->
    w.Write(19uy)
    ItemLocation.write w oldLocation
    ItemLocation.write w newLocation
    Reference.write w target
    w.Write(List.length references)
    for reference in references do
      w.Write(18uy)
      writeSnapshot w reference
    String.write w stamp
  | PackageOp.SetReferenceNames(location, target, names, restating) ->
    w.Write(18uy)
    writeSnapshot
      w
      { location = location; target = target; names = names; restating = restating }
  | PackageOp.UpdateDoc(location, part, text, previous, restating) ->
    w.Write(14uy)
    PackageLocation.write w location
    DocPart.write w part
    String.write w text
    (match previous with
     | None -> w.Write(0uy)
     | Some(Hash h) ->
       w.Write(1uy)
       String.write w h)
    match restating with
    | None -> w.Write(0uy)
    | Some stamp ->
      w.Write(1uy)
      String.write w stamp
  // 11, not one of the retired 6-10 (nor 13, which was `Describe` before docs learned to name a
  // predecessor). A retired tag is never recycled: an old blob would then decode as a DIFFERENT op
  // rather than failing, and silently decoding as something else is the worst thing a format can
  // do. Cheap to avoid -- tags are arbitrary and there is no shortage of them.
  | PackageOp.Decision(id, location, reason, kind) ->
    w.Write(11uy)
    String.write w id
    ItemLocation.write w location
    String.write w reason
    DecisionKind.write w kind

let read (r : BinaryReader) : PackageOp =
  match r.ReadByte() with
  | 0uy ->
    let typ = LibSerialization.Binary.Serializers.PT.PackageType.read r
    PackageOp.AddType typ
  | 1uy ->
    let value = LibSerialization.Binary.Serializers.PT.PackageValue.read r
    PackageOp.AddValue value
  | 2uy ->
    let fn = LibSerialization.Binary.Serializers.PT.PackageFn.read r
    PackageOp.AddFn fn
  | 15uy -> PackageOp.AddTrait(LibSerialization.Binary.Serializers.PT.Trait.read r)
  | 16uy ->
    PackageOp.AddTraitImpl(
      LibSerialization.Binary.Serializers.PT.Trait.TraitImpl.read r
    )
  | 17uy ->
    let test = LibSerialization.Binary.Serializers.PT.PackageTest.read r
    PackageOp.AddTest test
  | 22uy ->
    PackageOp.AddSecret(LibSerialization.Binary.Serializers.PT.PackageSecret.read r)
  | 3uy ->
    let location = ItemLocation.read r
    let target = Reference.read r
    let previous =
      match r.ReadByte() with
      | 0uy -> None
      | 1uy -> Some(Hash(String.read r))
      | b -> raiseFormatError $"Invalid SetName previous tag: {b}"
    PackageOp.SetName(location, target, previous)
  | 12uy ->
    let location = PackageLocation.read r
    let previous =
      match r.ReadByte() with
      | 0uy -> None
      | 1uy -> Some(Hash(String.read r))
      | b -> raiseFormatError $"Invalid Unbind previous tag: {b}"
    PackageOp.Unbind(location, previous)
  | 20uy ->
    let location = PackageLocation.read r
    let target = Option.read r Hash.read
    let kind = DeprecationKind.read r
    let message = String.read r
    PackageOp.Deprecate(location, target, kind, message, Option.read r String.read)
  | 21uy ->
    let location = PackageLocation.read r
    let target = Option.read r Hash.read
    PackageOp.Undeprecate(location, target, Option.read r String.read)
  | 19uy ->
    let oldLocation = ItemLocation.read r
    let newLocation = ItemLocation.read r
    let target = Reference.read r
    let count = r.ReadInt32()
    if count < 0 then raiseFormatError "Invalid rename reference count"
    let references =
      List.init count (fun _ ->
        if r.ReadByte() <> 18uy then
          raiseFormatError "A rename may contain only reference-name snapshots"
        readSnapshot r)
    PackageOp.Rename(oldLocation, newLocation, target, references, String.read r)
  | 18uy ->
    let snapshot = readSnapshot r
    PackageOp.SetReferenceNames(
      snapshot.location,
      snapshot.target,
      snapshot.names,
      snapshot.restating
    )
  | 14uy ->
    let location = PackageLocation.read r
    let part = DocPart.read r
    let text = String.read r
    let previous =
      match r.ReadByte() with
      | 0uy -> None
      | 1uy -> Some(Hash(String.read r))
      | b -> raiseFormatError $"Invalid UpdateDoc previous tag: {b}"
    let restating =
      match r.ReadByte() with
      | 0uy -> None
      | 1uy -> Some(String.read r)
      | b -> raiseFormatError $"Invalid UpdateDoc restating tag: {b}"
    PackageOp.UpdateDoc(location, part, text, previous, restating)
  | 11uy ->
    let id = String.read r
    let location = ItemLocation.read r
    let reason = String.read r
    let kind = DecisionKind.read r
    PackageOp.Decision(id, location, reason, kind)
  | b -> raiseFormatError $"Invalid PackageOp tag: {b}"


let serialize (id : uuid) (op : PackageOp) : byte array =
  Scratch.WithStream(fun memoryStream binaryWriter ->
    Guid.write binaryWriter id
    write binaryWriter op
    memoryStream.ToArray())

let deserialize (id : uuid) (bytes : byte array) : PackageOp =
  use memoryStream = new MemoryStream(bytes)
  use binaryReader = new BinaryReader(memoryStream)
  let readId = Guid.read binaryReader
  if readId <> id then
    raiseFormatError $"PackageOp id mismatch: expected {id}, got {readId}"
  read binaryReader
