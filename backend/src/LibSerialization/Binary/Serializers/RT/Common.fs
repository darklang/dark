module LibSerialization.Binary.Serializers.RT.Common

open System
open System.IO
open Prelude

open LibExecution.RuntimeTypes

open LibSerialization.Binary.Serializers.Common

module Hash =
  let write (w : BinaryWriter) (Hash h : Hash) = String.write w h
  // Interned: runtime code compares hashes all the time (call caches, type names), and equal
  // strings that are one object compare without reading their characters.
  let read (r : BinaryReader) : Hash = Hash(System.String.Intern(String.read r))


module NameResolutionError =
  let rec write (w : BinaryWriter) (error : NameResolutionError) =
    match error with
    | NotFound -> w.Write 0uy
    | InvalidName -> w.Write 1uy

  and read (r : BinaryReader) : NameResolutionError =
    match r.ReadByte() with
    | 0uy -> NotFound
    | 1uy -> InvalidName
    | b -> raiseFormatError $"Invalid NameResolutionError tag: {b}"


module NameResolution =
  let write
    (writeInner : BinaryWriter -> 'inner -> unit)
    (w : BinaryWriter)
    (nr : NameResolution<'inner>)
    : unit =
    List.write w String.write nr.originalName
    match nr.resolved with
    | Ok name ->
      w.Write 0uy
      writeInner w name
    | Error error ->
      w.Write 1uy
      NameResolutionError.write w error

  let read
    (readInner : BinaryReader -> 'inner)
    (r : BinaryReader)
    : NameResolution<'inner> =
    let originalName = List.read r String.read
    let resolved =
      match r.ReadByte() with
      | 0uy -> Ok(readInner r)
      | 1uy ->
        let error = NameResolutionError.read r
        Error(error)
      | b -> raiseFormatError $"Invalid NameResolution tag: {b}"
    { originalName = originalName; resolved = resolved }


module FQTypeName =
  let write (w : BinaryWriter) (n : FQTypeName.FQTypeName) : unit =
    match n with
    | FQTypeName.Package h -> Hash.write w h

  let read (r : BinaryReader) : FQTypeName.FQTypeName =
    let h = Hash.read r
    FQTypeName.Package h


module FQTraitName =
  let write (w : BinaryWriter) (n : FQTraitName.FQTraitName) : unit =
    match n with
    | FQTraitName.Package h -> Hash.write w h

  let read (r : BinaryReader) : FQTraitName.FQTraitName =
    let h = Hash.read r
    FQTraitName.Package h


module FQFnName =
  let write (w : BinaryWriter) (n : FQFnName.FQFnName) : unit =
    match n with
    | FQFnName.Builtin b ->
      w.Write 0uy
      String.write w b.name
      w.Write b.version
    | FQFnName.Package h ->
      w.Write 1uy
      Hash.write w h
    | FQFnName.TraitMethod { trait_ = t; method_ = m; implFn = implFn } ->
      w.Write 2uy
      Hash.write w t
      String.write w m
      match implFn with
      | FQFnName.Unknown -> w.Write 0uy
      | FQFnName.Chosen h ->
        w.Write 1uy
        Hash.write w h
      | FQFnName.FromTypeParam p ->
        w.Write 2uy
        String.write w p

  let read (r : BinaryReader) : FQFnName.FQFnName =
    match r.ReadByte() with
    | 0uy ->
      let name = String.read r
      let version = r.ReadInt32()
      FQFnName.Builtin { name = name; version = version }
    | 1uy ->
      let h = Hash.read r
      FQFnName.Package h
    | 2uy ->
      let t = Hash.read r
      let m = String.read r
      let implFn =
        match r.ReadByte() with
        | 0uy -> FQFnName.Unknown
        | 1uy -> FQFnName.Chosen(Hash.read r)
        | 2uy -> FQFnName.FromTypeParam(String.read r)
        | b -> raiseFormatError $"Invalid ImplChoice tag: {b}"
      FQFnName.TraitMethod { trait_ = t; method_ = m; implFn = implFn }
    | b -> raiseFormatError $"Invalid FQFnName tag: {b}"


module FQValueName =
  let write (w : BinaryWriter) (n : FQValueName.FQValueName) : unit =
    match n with
    | FQValueName.Builtin builtin ->
      w.Write 0uy
      String.write w builtin.name
      w.Write builtin.version
    | FQValueName.Package h ->
      w.Write 1uy
      Hash.write w h
    | FQValueName.Secret h ->
      w.Write 2uy
      Hash.write w h

  let read (r : BinaryReader) : FQValueName.FQValueName =
    match r.ReadByte() with
    | 0uy ->
      let name = String.read r
      let version = r.ReadInt32()
      FQValueName.Builtin { name = name; version = version }
    | 1uy ->
      let h = Hash.read r
      FQValueName.Package h
    | 2uy -> FQValueName.Secret(Hash.read r)
    | b -> raiseFormatError $"Invalid FQValueName tag: {b}"


module Sign =
  let write (w : BinaryWriter) (sign : Sign) : unit =
    match sign with
    | Positive -> w.Write 0uy
    | Negative -> w.Write 1uy

  let read (r : BinaryReader) : Sign =
    match r.ReadByte() with
    | 0uy -> Positive
    | 1uy -> Negative
    | b -> raiseFormatError $"Invalid Sign tag: {b}"
