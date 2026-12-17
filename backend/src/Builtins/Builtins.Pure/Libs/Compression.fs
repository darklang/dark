/// Decoding gzip (RFC 1952), a chunk at a time.
///
/// The decoder's state is a plain `Stdlib.Compression.GzipState`: the input not decoded yet, the
/// bit buffer, the last 32 KB of output a back-reference may reach, and the running CRC-32 and
/// length the trailer is checked against. A chunk decodes as many whole DEFLATE blocks as it can,
/// and the rest waits in `pending` for the next. Inflate follows zlib's contrib/puff.
module Builtins.Pure.Libs.Compression

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Builtin.Shortcuts

module VT = LibExecution.ValueType
module Dval = LibExecution.Dval
module Bytes = LibExecution.Bytes
module PackageRefs = LibExecution.PackageRefs
module NR = LibExecution.RuntimeTypes.NameResolution

let private errorType () =
  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.compressionGzipError ())
let private stateType () =
  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.compressionGzipState ())
let private stageType () =
  FQTypeName.fqPackage (PackageRefs.Type.Stdlib.compressionGzipStage ())

/// The most one chunk may decode to.
let private limit = 100 * 1024 * 1024

let private windowSize = 32768

type private Stage =
  | Header
  | Blocks
  | Trailer
  | Done

type private State =
  { stage : Stage
    pending : byte[]
    bits : uint32
    bitCount : int
    window : byte[]
    crc : uint32
    size : uint32 }

/// Why decoding stopped: the input ran out mid-way, or it can't be gzip.
exception private NeedMore
exception private Bad of string

let private crcTable =
  Array.init 256 (fun n ->
    let rec go (c : uint32) k =
      if k = 0 then c
      elif c &&& 1u = 1u then go (0xEDB88320u ^^^ (c >>> 1)) (k - 1)
      else go (c >>> 1) (k - 1)
    go (uint32 n) 8)

let private crcOf
  (crc : uint32)
  (data : byte[])
  (start : int)
  (count : int)
  : uint32 =
  let mutable c = ~~~crc
  for i in start .. start + count - 1 do
    c <- crcTable[int ((c ^^^ uint32 data[i]) &&& 0xFFu)] ^^^ (c >>> 8)
  ~~~c

/// A canonical Huffman code: how many codes of each length, and the symbols in code order.
type private Huffman = { counts : int[]; symbols : int[] }

let private huffman (lengths : int[]) : Huffman =
  let counts = Array.zeroCreate 16
  for l in lengths do
    counts[l] <- counts[l] + 1
  let offs = Array.zeroCreate 16
  for len in 1..14 do
    offs[len + 1] <- offs[len] + counts[len]
  let symbols = Array.zeroCreate lengths.Length
  lengths
  |> Array.iteri (fun symbol l ->
    if l <> 0 then
      symbols[offs[l]] <- symbol
      offs[l] <- offs[l] + 1)
  counts[0] <- 0
  { counts = counts; symbols = symbols }

let private lengthBase =
  [| 3
     4
     5
     6
     7
     8
     9
     10
     11
     13
     15
     17
     19
     23
     27
     31
     35
     43
     51
     59
     67
     83
     99
     115
     131
     163
     195
     227
     258 |]
let private lengthExtra =
  [| 0
     0
     0
     0
     0
     0
     0
     0
     1
     1
     1
     1
     2
     2
     2
     2
     3
     3
     3
     3
     4
     4
     4
     4
     5
     5
     5
     5
     0 |]
let private distBase =
  [| 1
     2
     3
     4
     5
     7
     9
     13
     17
     25
     33
     49
     65
     97
     129
     193
     257
     385
     513
     769
     1025
     1537
     2049
     3073
     4097
     6145
     8193
     12289
     16385
     24577 |]
let private distExtra =
  [| 0
     0
     0
     0
     1
     1
     2
     2
     3
     3
     4
     4
     5
     5
     6
     6
     7
     7
     8
     8
     9
     9
     10
     10
     11
     11
     12
     12
     13
     13 |]

let private fixedLengths =
  huffman (
    Array.init 288 (fun i ->
      if i < 144 then 8
      elif i < 256 then 9
      elif i < 280 then 7
      else 8)
  )
let private fixedDistances = huffman (Array.create 30 5)

/// One chunk's decoding. Its fields change as it reads, and only within this one call: the
/// state it starts from and the one it answers are plain values.
type private Inflater(input : byte[], bits : uint32, bitCount : int, window : byte[])
  =
  let out = ResizeArray<byte>(window.Length + input.Length * 4)
  do out.AddRange window
  let mutable pos = 0
  let mutable bitBuf = bits
  let mutable bitCnt = bitCount

  member _.Pos = pos
  member _.BitBuf = bitBuf
  member _.BitCnt = bitCnt
  member _.Out = out

  member _.Rewind(p : int, b : uint32, c : int, length : int) =
    pos <- p
    bitBuf <- b
    bitCnt <- c
    out.RemoveRange(length, out.Count - length)

  member _.Bits(need : int) : int =
    while bitCnt < need do
      if pos >= input.Length then raise NeedMore
      bitBuf <- bitBuf ||| (uint32 input[pos] <<< bitCnt)
      pos <- pos + 1
      bitCnt <- bitCnt + 8
    let value = int (bitBuf &&& ((1u <<< need) - 1u))
    bitBuf <- if need = 32 then 0u else bitBuf >>> need
    bitCnt <- bitCnt - need
    value

  member this.Decode(h : Huffman) : int =
    let mutable code = 0
    let mutable first = 0
    let mutable index = 0
    let mutable result = -1
    let mutable len = 1
    while result < 0 do
      if len > 15 then raise (Bad "a Huffman code is too long")
      code <- code ||| this.Bits 1
      let count = h.counts[len]
      if code - count < first then
        result <- h.symbols[index + (code - first)]
      else
        index <- index + count
        first <- (first + count) <<< 1
        code <- code <<< 1
        len <- len + 1
    result

  member _.Stored() =
    bitBuf <- 0u
    bitCnt <- 0
    if pos + 4 > input.Length then raise NeedMore
    let len = int input[pos] ||| (int input[pos + 1] <<< 8)
    let nlen = int input[pos + 2] ||| (int input[pos + 3] <<< 8)
    if len <> (~~~nlen &&& 0xFFFF) then
      raise (Bad "a stored block's length is wrong")
    if pos + 4 + len > input.Length then raise NeedMore
    out.AddRange(System.ArraySegment(input, pos + 4, len))
    pos <- pos + 4 + len

  member this.Codes(lengths : Huffman, distances : Huffman) =
    let mutable symbol = this.Decode lengths
    while symbol <> 256 do
      if symbol < 256 then
        out.Add(byte symbol)
      else
        let s = symbol - 257
        if s >= 29 then raise (Bad "a length code is out of range")
        let length = lengthBase[s] + this.Bits lengthExtra[s]
        let d = this.Decode distances
        if d >= 30 then raise (Bad "a distance code is out of range")
        let distance = distBase[d] + this.Bits distExtra[d]
        if distance > out.Count then
          raise (Bad "a distance reaches before the start")
        let from = out.Count - distance
        for i in 0 .. length - 1 do
          out.Add out[from + i]
      if out.Count - window.Length > limit then raise (Bad "TooLarge")
      symbol <- this.Decode lengths

  member this.Dynamic() =
    let nlen = this.Bits 5 + 257
    let ndist = this.Bits 5 + 1
    let ncode = this.Bits 4 + 4
    if nlen > 286 || ndist > 30 then raise (Bad "too many codes")
    let order =
      [| 16; 17; 18; 0; 8; 7; 9; 6; 10; 5; 11; 4; 12; 3; 13; 2; 14; 1; 15 |]
    let codeLengths = Array.zeroCreate 19
    for i in 0 .. ncode - 1 do
      codeLengths[order[i]] <- this.Bits 3
    let lencode = huffman codeLengths
    let lengths = Array.zeroCreate (nlen + ndist)
    let mutable i = 0
    while i < nlen + ndist do
      let symbol = this.Decode lencode
      if symbol < 16 then
        lengths[i] <- symbol
        i <- i + 1
      else
        let (value, repeat) =
          match symbol with
          | 16 ->
            if i = 0 then raise (Bad "a repeat with nothing before it")
            (lengths[i - 1], 3 + this.Bits 2)
          | 17 -> (0, 3 + this.Bits 3)
          | _ -> (0, 11 + this.Bits 7)
        if i + repeat > nlen + ndist then raise (Bad "too many lengths")
        for _ in 1..repeat do
          lengths[i] <- value
          i <- i + 1
    if lengths[256] = 0 then raise (Bad "no end-of-block code")
    this.Codes(huffman lengths[0 .. nlen - 1], huffman lengths[nlen..])

  /// One block; true when it was the last.
  member this.Block() : bool =
    let last = this.Bits 1 = 1
    match this.Bits 2 with
    | 0 -> this.Stored()
    | 1 -> this.Codes(fixedLengths, fixedDistances)
    | 2 -> this.Dynamic()
    | _ -> raise (Bad "a block type is invalid")
    last

/// The length of a complete gzip header at the start of <param data>, or None while it is still
/// arriving.
let private headerLength (data : byte[]) : Result<Option<int>, string> =
  let at i = if i < data.Length then Some data[i] else None
  match at 0, at 1 with
  | Some a, _ when a <> 0x1fuy -> Error "NotGzip"
  | _, Some b when b <> 0x8buy -> Error "NotGzip"
  | _ when data.Length < 10 -> Ok None
  | _ when data[2] <> 8uy -> Error "Corrupt"
  | _ ->
    let flags = int data[3]
    let afterZero start =
      match System.Array.IndexOf(data, 0uy, min start data.Length) with
      | -1 -> None
      | i -> Some(i + 1)
    let extra (p : Option<int>) =
      match p with
      | Some p when flags &&& 4 <> 0 ->
        if p + 2 > data.Length then
          None
        else
          Some(p + 2 + int data[p] + (int data[p + 1] <<< 8))
      | p -> p
    let name p = if flags &&& 8 <> 0 then Option.bind afterZero p else p
    let comment p = if flags &&& 16 <> 0 then Option.bind afterZero p else p
    let hcrc p = if flags &&& 2 <> 0 then Option.map ((+) 2) p else p
    match Some 10 |> extra |> name |> comment |> hcrc with
    | Some p when p <= data.Length -> Ok(Some p)
    | _ -> Ok None

let private decodeMore
  (state : State)
  (input : byte[])
  : Result<State * byte[], string> =
  let header =
    match state.stage with
    | Header ->
      headerLength input
      |> Result.map (Option.map (fun n -> { state with stage = Blocks }, n))
    | _ -> Ok(Some(state, 0))
  match header with
  | Error e -> Error e
  | Ok None -> Ok({ state with pending = input }, [||])
  | Ok(Some(state, skip)) ->
    let input = input[skip..]
    let inflater = Inflater(input, state.bits, state.bitCount, state.window)
    let rec blocks (stage : Stage) : Result<Stage, string> =
      match stage with
      | Blocks ->
        let p, b, c, n =
          inflater.Pos, inflater.BitBuf, inflater.BitCnt, inflater.Out.Count
        try
          if inflater.Block() then blocks Trailer else blocks Blocks
        with
        | NeedMore ->
          inflater.Rewind(p, b, c, n)
          Ok Blocks
        | Bad "TooLarge" -> Error "TooLarge"
        | Bad _ -> Error "Corrupt"
      | other -> Ok other
    match blocks state.stage with
    | Error e -> Error e
    | Ok stage ->
      let out = inflater.Out.ToArray()
      let produced = out[state.window.Length ..]
      let crc = crcOf state.crc produced 0 produced.Length
      let size = state.size + uint32 produced.Length
      let window =
        if out.Length > windowSize then out[out.Length - windowSize ..] else out
      let rest = input[inflater.Pos ..]
      let next =
        { stage = stage
          pending = rest
          bits = inflater.BitBuf
          bitCount = inflater.BitCnt
          window = window
          crc = crc
          size = size }
      match stage with
      | Trailer when rest.Length >= 8 ->
        let word i =
          uint32 rest[i]
          ||| (uint32 rest[i + 1] <<< 8)
          ||| (uint32 rest[i + 2] <<< 16)
          ||| (uint32 rest[i + 3] <<< 24)
        if word 0 <> crc || word 4 <> size then
          Error "Corrupt"
        else
          Ok(
            { next with
                stage = Done
                pending = [||]
                bits = 0u
                bitCount = 0
                window = [||] },
            produced
          )
      | _ -> Ok(next, produced)


/// <param state> after <param chunk>, and what it decoded to. Bytes after the stream's end are
/// left alone.
let private decodeChunk
  (state : State)
  (chunk : byte[])
  : Result<State * byte[], string> =
  match state.stage with
  | Done -> Ok(state, [||])
  | _ -> decodeMore state (Array.append state.pending chunk)

let private stageOf (dv : Dval) : Stage =
  match dv with
  | DEnum(_, _, _, "Header", []) -> Header
  | DEnum(_, _, _, "Blocks", []) -> Blocks
  | DEnum(_, _, _, "Trailer", []) -> Trailer
  | DEnum(_, _, _, "Done", []) -> Done
  | _ -> incorrectArgs ()

let private stageToDval (stage : Stage) : Dval =
  let typ = stageType ()
  let case =
    match stage with
    | Header -> "Header"
    | Blocks -> "Blocks"
    | Trailer -> "Trailer"
    | Done -> "Done"
  DEnum(typ, typ, [], case, [])

let private stateOf (es : ExecutionState) (dv : Dval) : State =
  match dv with
  | DRecord(_, _, _, fields) ->
    let field name =
      match RecordFields.tryFind name fields with
      | Some v -> v
      | None -> incorrectArgs ()
    let bytes name =
      match field name with
      | DBytes ref -> Bytes.readBytes es ref
      | _ -> incorrectArgs ()
    let number name =
      match field name with
      | DInt64 n -> n
      | _ -> incorrectArgs ()
    { stage = stageOf (field "stage")
      pending = bytes "pending"
      bits = uint32 (number "bits")
      bitCount = int (number "bitCount")
      window = bytes "window"
      crc = uint32 (number "crc")
      size = uint32 (number "size") }
  | _ -> incorrectArgs ()

let private stateToDval (state : State) : Dval =
  let typ = stateType ()
  DRecord(
    typ,
    typ,
    [],
    RecordFields.ofList
      [ ("stage", stageToDval state.stage)
        ("pending", Bytes.newEphemeral state.pending)
        ("bits", DInt64(int64 state.bits))
        ("bitCount", DInt64(int64 state.bitCount))
        ("window", Bytes.newEphemeral state.window)
        ("crc", DInt64(int64 state.crc))
        ("size", DInt64(int64 state.size)) ]
  )


let fns () : List<BuiltInFn> =
  [ { name = fn "gzipDecodeChunk" 0
      typeParams = []
      parameters =
        [ Param.make
            "state"
            (TCustomType(NR.ok (stateType ()), []))
            "Where decoding stands: `Stdlib.Compression.Gzip.start` before the first chunk"
          Param.make "chunk" TBytes "The next bytes of the gzip stream" ]
      returnType =
        TypeReference.result
          (TTuple(TCustomType(NR.ok (stateType ()), []), TBytes, []))
          (TCustomType(NR.ok (errorType ()), []))
      description =
        "Decodes <param chunk>, the next part of a gzip stream (RFC 1952), from <param state>: "
        + "the state after it, and the bytes it decoded to. The stream is whole once the "
        + "state's stage is {{Done}}. An Error says why it is not gzip: {{NotGzip}}, "
        + "{{Corrupt}}, or {{TooLarge}} when one chunk decodes to more than 100 MB."
      fn =
        let okKT =
          KTTuple(ValueType.Known(KTCustomType(stateType (), [])), VT.bytes, [])
        let errorKT = KTCustomType(errorType (), [])
        (function
        | es, _, _, [| state; DBytes ref |] ->
          match decodeChunk (stateOf es state) (Bytes.readBytes es ref) with
          | Ok(next, out) ->
            DTuple(stateToDval next, Bytes.newEphemeral out, [])
            |> Dval.resultOk okKT errorKT
          | Error case ->
            let typ = errorType ()
            Dval.resultError okKT errorKT (DEnum(typ, typ, [], case, []))
        | _ -> incorrectArgs ())
      previewable = Pure
      callEffects = Set.empty
      deprecated = NotDeprecated } ]


let builtins () = LibExecution.Builtin.make [] (fns ())
