module LibSerialization.Binary.Serializers.PT.Common

open System
open System.IO
open Prelude

open LibExecution.ProgramTypes

open LibSerialization.Binary.Serializers.Common


module Hash =
  /// Raw bytes, not hex text.
  ///
  /// A hash is 32 bytes of entropy; as 64 hex characters plus a length prefix it costs 65 to carry 32.
  /// Hashes are the single largest category in the op log, so halving them is a large win that
  /// changes nothing about what is stored.
  ///
  /// Tagged rather than a bare fixed 32: a `Hash` is a string as far as the type is concerned, and one
  /// that is not 32 bytes of hex (a test fixture, a truncated value) must round-trip rather than
  /// silently corrupt the rest of the stream.
  let write (w : BinaryWriter) (Hash h : Hash) =
    let raw = Scratch.Bytes 32
    let isHex =
      h.Length = 64
      && (let (status, _, _) =
            System.Convert.FromHexString(h.AsSpan(), System.Span<byte>(raw, 0, 32))
          status = System.Buffers.OperationStatus.Done)

    if isHex then
      w.Write 1uy
      w.Write(raw, 0, 32)
    else
      w.Write 0uy
      String.write w h

  let read (r : BinaryReader) : Hash =
    match r.ReadByte() with
    | 1uy ->
      let raw = Scratch.Bytes 32
      let got = Scratch.ReadInto(r, raw, 32)
      Hash(System.Convert.ToHexStringLower(System.ReadOnlySpan<byte>(raw, 0, got)))
    | _ -> Hash(String.read r)


module ItemLocation =
  let write (w : BinaryWriter) (loc : ItemLocation) : unit =
    String.write w loc.owner
    List.write w String.write loc.modules
    String.write w loc.name

  let read (r : BinaryReader) : ItemLocation =
    let owner = String.read r
    let modules = List.read r String.read
    let name = String.read r
    { owner = owner; modules = modules; name = name }


module ModulePath =
  let write (w : BinaryWriter) (m : ModulePath) : unit =
    String.write w m.owner
    List.write w String.write m.modules

  let read (r : BinaryReader) : ModulePath =
    let owner = String.read r
    let modules = List.read r String.read
    { owner = owner; modules = modules }


module PackageLocation =
  let write (w : BinaryWriter) (l : PackageLocation) : unit =
    let item (tag : byte) (i : ItemLocation) =
      w.Write(tag)
      ItemLocation.write w i
    match l with
    | PackageLocation.Module m ->
      w.Write(0uy)
      ModulePath.write w m
    | PackageLocation.Fn i -> item 1uy i
    | PackageLocation.Type i -> item 2uy i
    | PackageLocation.Value i -> item 3uy i
    | PackageLocation.Trait i -> item 4uy i
    | PackageLocation.TraitImpl i -> item 5uy i
    | PackageLocation.Test i -> item 6uy i
    | PackageLocation.Secret i -> item 7uy i

  let read (r : BinaryReader) : PackageLocation =
    match r.ReadByte() with
    | 0uy -> PackageLocation.Module(ModulePath.read r)
    | 1uy -> PackageLocation.Fn(ItemLocation.read r)
    | 2uy -> PackageLocation.Type(ItemLocation.read r)
    | 3uy -> PackageLocation.Value(ItemLocation.read r)
    | 4uy -> PackageLocation.Trait(ItemLocation.read r)
    | 5uy -> PackageLocation.TraitImpl(ItemLocation.read r)
    | 6uy -> PackageLocation.Test(ItemLocation.read r)
    | 7uy -> PackageLocation.Secret(ItemLocation.read r)
    | b -> raiseFormatError $"Invalid PackageLocation tag: {b}"


module Sign =
  let write (w : BinaryWriter) (sign : Sign) =
    match sign with
    | Positive -> w.Write 0uy
    | Negative -> w.Write 1uy

  let read (r : BinaryReader) : Sign =
    match r.ReadByte() with
    | 0uy -> Positive
    | 1uy -> Negative
    | b -> raiseFormatError $"Invalid Sign tag: {b}"


module NameResolutionError =
  let write (w : BinaryWriter) (error : NameResolutionError) =
    match error with
    | NotFound -> w.Write(0uy)
    | InvalidName -> w.Write(1uy)

  let read (r : BinaryReader) : NameResolutionError =
    match r.ReadByte() with
    | 0uy -> NotFound
    | 1uy -> InvalidName
    | b -> raiseFormatError $"Invalid NameResolutionError tag: {b}"


module NameResolution =
  let write
    (writeValue : BinaryWriter -> 'a -> unit)
    (w : BinaryWriter)
    (nr : NameResolution<'a>)
    =
    List.write w String.write nr.originalName
    match nr.resolved with
    | Ok resolved ->
      w.Write(0uy)
      writeValue w resolved.name
      match resolved.location with
      | None -> w.Write(0uy)
      | Some loc ->
        w.Write(1uy)
        ItemLocation.write w loc
    | Error error ->
      w.Write(1uy)
      NameResolutionError.write w error

  let read (readValue : BinaryReader -> 'a) (r : BinaryReader) : NameResolution<'a> =
    let originalName = List.read r String.read
    let resolved =
      match r.ReadByte() with
      | 0uy ->
        let name = readValue r
        let location =
          match r.ReadByte() with
          | 0uy -> None
          | 1uy -> Some(ItemLocation.read r)
          | b -> raiseFormatError $"Invalid NameResolution location tag: {b}"
        Ok { name = name; location = location }
      | 1uy -> Error(NameResolutionError.read r)
      | b -> raiseFormatError $"Invalid NameResolution tag: {b}"
    { originalName = originalName; resolved = resolved }


module FQTypeName =
  module Package =
    let write (w : BinaryWriter) (p : FQTypeName.Package) = Hash.write w p

    let read (r : BinaryReader) : FQTypeName.Package = Hash.read r


  let write (w : BinaryWriter) (name : FQTypeName.FQTypeName) =
    match name with
    | FQTypeName.Package p ->
      w.Write(0uy)
      Package.write w p

  let read (r : BinaryReader) : FQTypeName.FQTypeName =
    match r.ReadByte() with
    | 0uy -> FQTypeName.Package(Package.read r)
    | b -> raiseFormatError $"Invalid FQTypeName tag: {b}"


module FQTraitName =
  module Package =
    let write (w : BinaryWriter) (p : FQTraitName.Package) = Hash.write w p
    let read (r : BinaryReader) : FQTraitName.Package = Hash.read r

  let write (w : BinaryWriter) (name : FQTraitName.FQTraitName) =
    match name with
    | FQTraitName.Package p ->
      w.Write(0uy)
      Package.write w p

  let read (r : BinaryReader) : FQTraitName.FQTraitName =
    match r.ReadByte() with
    | 0uy -> FQTraitName.Package(Package.read r)
    | b -> raiseFormatError $"Invalid FQTraitName tag: {b}"


module FQValueName =
  module Builtin =
    let write (w : BinaryWriter) (b : FQValueName.Builtin) =
      String.write w b.name
      w.Write(b.version : int)

    let read (r : BinaryReader) : FQValueName.Builtin =
      let name = String.read r
      let version = r.ReadInt32()
      { name = name; version = version }

  module Package =
    let write (w : BinaryWriter) (p : FQValueName.Package) = Hash.write w p

    let read (r : BinaryReader) : FQValueName.Package = Hash.read r


  let write (w : BinaryWriter) (n : FQValueName.FQValueName) =
    match n with
    | FQValueName.Builtin builtin ->
      w.Write(0uy)
      Builtin.write w builtin
    | FQValueName.Package p ->
      w.Write(1uy)
      Package.write w p
    | FQValueName.Secret h ->
      w.Write(2uy)
      Hash.write w h

  let read (r : BinaryReader) : FQValueName.FQValueName =
    match r.ReadByte() with
    | 0uy -> FQValueName.Builtin(Builtin.read r)
    | 1uy -> FQValueName.Package(Package.read r)
    | 2uy -> FQValueName.Secret(Hash.read r)
    | b -> raiseFormatError $"Invalid FQValueName tag: {b}"


module FQFnName =
  module Builtin =
    let write (w : BinaryWriter) (b : FQFnName.Builtin) =
      String.write w b.name
      w.Write(b.version : int)

    let read (r : BinaryReader) : FQFnName.Builtin =
      let name = String.read r
      let version = r.ReadInt32()
      { name = name; version = version }

  module Package =
    let write (w : BinaryWriter) (p : FQFnName.Package) = Hash.write w p

    let read (r : BinaryReader) : FQFnName.Package = Hash.read r


  /// Which implementation a trait call resolved to, and how much of that the save could say.
  module ImplChoice =
    let write (w : BinaryWriter) (c : FQFnName.ImplChoice) : unit =
      match c with
      | FQFnName.Unknown -> w.Write(0uy)
      | FQFnName.Chosen r ->
        w.Write(1uy)
        Package.write w r.name
        Option.write w ItemLocation.write r.location
      | FQFnName.FromTypeParam p ->
        w.Write(2uy)
        String.write w p

    let read (r : BinaryReader) : FQFnName.ImplChoice =
      match r.ReadByte() with
      | 0uy -> FQFnName.Unknown
      | 1uy ->
        let name = Package.read r
        let location = Option.read r ItemLocation.read
        FQFnName.Chosen { name = name; location = location }
      | 2uy -> FQFnName.FromTypeParam(String.read r)
      | b -> raiseFormatError $"Invalid ImplChoice tag: {b}"

  let write (w : BinaryWriter) (n : FQFnName.FQFnName) =
    match n with
    | FQFnName.Builtin b ->
      w.Write(0uy)
      Builtin.write w b
    | FQFnName.Package p ->
      w.Write(1uy)
      Package.write w p
    | FQFnName.TraitMethod { trait_ = t; method_ = m; implFn = implFn } ->
      w.Write(2uy)
      FQTraitName.Package.write w t
      String.write w m
      ImplChoice.write w implFn

  let read (r : BinaryReader) : FQFnName.FQFnName =
    match r.ReadByte() with
    | 0uy -> FQFnName.Builtin(Builtin.read r)
    | 1uy -> FQFnName.Package(Package.read r)
    | 2uy ->
      let t = FQTraitName.Package.read r
      let m = String.read r
      let implFn = ImplChoice.read r
      FQFnName.TraitMethod { trait_ = t; method_ = m; implFn = implFn }
    | b -> raiseFormatError $"Invalid FQFnName tag: {b}"


module Deprecation =
  let write
    (w : BinaryWriter)
    (writeNameFn : BinaryWriter -> 'name -> unit)
    (d : Deprecation<'name>)
    : unit =
    match d with
    | NotDeprecated -> w.Write(0uy)
    | RenamedTo name ->
      w.Write(1uy)
      writeNameFn w name
    | ReplacedBy name ->
      w.Write(2uy)
      writeNameFn w name
    | DeprecatedBecause reason ->
      w.Write(3uy)
      String.write w reason

  let read
    (r : BinaryReader)
    (readNameFn : BinaryReader -> 'name)
    : Deprecation<'name> =
    match r.ReadByte() with
    | 0uy -> NotDeprecated
    | 1uy -> RenamedTo(readNameFn r)
    | 2uy -> ReplacedBy(readNameFn r)
    | 3uy -> DeprecatedBecause(String.read r)
    | b -> raiseFormatError $"Invalid Deprecation tag: {b}"
