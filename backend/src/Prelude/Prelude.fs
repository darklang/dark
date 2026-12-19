module Prelude

open System.Threading.Tasks

// ----------------------
// Fix a few functions everywhere
// ----------------------

// Ensure a type is always used
[<RequiresExplicitTypeArgumentsAttribute>]
let ignore<'a> (a : 'a) : unit = ignore<'a> a

[<CompilerMessageAttribute("failwith is banned, use Exception.raise* instead",
                           0,
                           IsError = true,
                           IsHidden = true)>]
let failwith = failwith

[<CompilerMessageAttribute("printf is banned, use Prelude.printInline instead",
                           0,
                           IsError = true,
                           IsHidden = true)>]
let printf = printf

[<CompilerMessageAttribute("printfn is banned, use Prelude.print instead",
                           0,
                           IsError = true,
                           IsHidden = true)>]
let printfn = printfn


// ----------------------
// Null
// ----------------------
// https://stackoverflow.com/a/11696947/104021
let inline isNull (x : ^T when ^T : not struct) = obj.ReferenceEquals(x, null)

// ----------------------
// Shared Types
// ----------------------
// Some fundamental types that we want to use everywhere.

type NEList<'a> = NEList.NEList<'a>
type Metadata = Exception.Metadata

type HashSet<'a> = System.Collections.Generic.HashSet<'a>

type uuid = System.Guid


type tlid = uint64
type id = uint64

let id (x : int) : id = uint64 x

// since we hide F#'s default 'id' fn just above
let identity a = a


// ----------------------
// Debugging
// ----------------------

let debuG (msg : string) (a : 'a) : unit =
  // Don't deadlock when debugging
  NonBlockingConsole.writeLine $"DEBUG: {msg} ({a})"

let debug (msg : string) (a : 'a) : 'a =
  debuG msg a
  a

// Print the value of s, alongside with length and the bytes in the string
let debugString (msg : string) (s : string) : string =
  let bytes = s |> System.Text.Encoding.UTF8.GetBytes |> System.BitConverter.ToString
  NonBlockingConsole.writeLine $"DEBUG: {msg} ('{s}': (len {s.Length}, {bytes})"
  s

let debuGByteArray (msg : string) (a : byte array) : unit =
  let bytes = a |> System.BitConverter.ToString
  NonBlockingConsole.writeLine $"DEBUG: {msg} (len {a.Length}, {bytes}"


let debugByteArray (msg : string) (a : byte array) : byte array =
  debuGByteArray msg a
  a

let debuGList (msg : string) (list : List<'a>) : unit =
  if list = [] then
    NonBlockingConsole.writeLine $"DEBUG: {msg} (len 0, [])"
  else

    [ $"DEBUG: {msg} (len {List.length list}, [" ]
    @ List.map (fun item -> $"  {item}") list
    @ [ $"])" ]
    |> String.concat "\n"
    |> NonBlockingConsole.writeLine

let debugList (msg : string) (list : List<'a>) : List<'a> =
  debuGList msg list
  list

let debuGSet (msg : string) (set : Set<'a>) : unit =
  if set = Set.empty then
    NonBlockingConsole.writeLine $"DEBUG: {msg} (len 0, {{}})"
  else
    [ $"DEBUG: {msg} (len {Set.count set}, {{" ]
    @ (set |> Set.toList |> List.map (fun item -> $"  {item}"))
    @ [ $"}})" ]
    |> String.concat "\n"
    |> NonBlockingConsole.writeLine

let debugSet (msg : string) (set : Set<'a>) : Set<'a> =
  debuGSet msg set
  set

let debuGArray (msg : string) (array : 'a[]) : unit =
  if array.Length = 0 then
    NonBlockingConsole.writeLine $"DEBUG: {msg} (len 0, [])"
  else
    [ $"DEBUG: {msg} (len {array.Length}, [" ]
    @ (array |> Array.toList |> List.map (fun item -> $"  {item}"))
    @ [ $"])" ]
    |> String.concat "\n"
    |> NonBlockingConsole.writeLine

let debugArray (msg : string) (array : 'a[]) : 'a[] =
  debuGArray msg array
  array

let debuGMap (msg : string) (map : Map<'k, 'v>) : unit =
  if map = Map.empty then
    NonBlockingConsole.writeLine $"DEBUG: {msg} (len 0, [])"
  else
    [ $"DEBUG: {msg} (len {Map.count map}, [" ]
    @ (Map.toList map |> List.map (fun (k, v) -> $"  ({k}, {v})"))
    @ [ $"])" ]
    |> String.concat "\n"
    |> NonBlockingConsole.writeLine

let debugMap (msg : string) (map : Map<'k, 'v>) : Map<'k, 'v> =
  debuGMap msg map
  map


let debugBy (msg : string) (f : 'a -> 'b) (v : 'a) : 'a =
  NonBlockingConsole.writeLine $"DEBUG: {msg} {f v}"
  v

let printInline (string : string) : unit = NonBlockingConsole.writeInline string

let print (string : string) : unit = NonBlockingConsole.writeLine string

/// For everything that is not the answer to what was asked: diagnostics, warnings, progress.
let printErr (string : string) : unit = NonBlockingConsole.writeErrLine string

let printTime (string : string) : unit =
  let now = System.DateTime.UtcNow.ToString("mm:ss.ff")
  print $"{now} {string}"

// Print the value of `a`. Note that since this is wrapped in a task, it must
// resolve the task before it can print, which could lead to different ordering
// of operations.
let debugTask (msg : string) (a : Task<'a>) : Task<'a> =
  task {
    let! a = a
    NonBlockingConsole.writeLine $"DEBUG: {msg} ({a})"
    return a
  }

let printMetadata (prefix : string) (metadata : Exception.Metadata) =
  try
    // Use %O (calls .ToString()) rather than %A (F# reflection-based pretty-printer).
    // %A drives StructuredPrintfImpl through FSharpValue.GetUnionFields, which fails
    // under AOT trimming when the union case type's metadata has been stripped.
    // Even %O can fail under AOT if the type's auto-generated ToString uses
    // reflection (F# unions/records do by default) — wrap in try/catch so the
    // diagnostic itself never crashes when the value's type isn't AOT-clean.
    List.iter
      (fun (k, v) ->
        let valueStr =
          try
            sprintf "%O" v
          with e ->
            sprintf
              "<%s.ToString failed: %s>"
              (if isNull v then "null" else v.GetType().Name)
              e.Message
        printErr (sprintf "%s:  %s: %s" prefix k valueStr))
      metadata
  with _ ->
    ()

let rec printException'
  (prefix : string)
  (count : int)
  (metadata : Exception.Metadata)
  (e : exn)
  : unit =
  printErr $"{prefix}: {e.Message}"
  printMetadata prefix metadata
  printMetadata prefix (Exception.toMetadata e)
  printErr $"{prefix}: exceptionType: {e.GetType()}"
  printErr $"{prefix}: {e.StackTrace}"
  if not (isNull e.InnerException) then
    printException' $"prefex.inner[{count}]" (count + 1) [] e.InnerException

let printException
  (prefix : string)
  (metadata : Exception.Metadata)
  (e : exn)
  : unit =
  printException' prefix 0 metadata e


// ----------------------
// Assertions
// ----------------------
// Asserts are problematic because they don't run in prod, and if they did they
// wouldn't be caught by the webserver

let assert_ (msg : string) (metadata : Exception.Metadata) (cond : bool) : unit =
  if cond then
    ()
  else
    Exception.raiseInternal $"Assertion failure: {msg}" metadata

let assertEq (msg : string) (expected : 'a) (actual : 'a) : unit =
  if expected <> actual then
    Exception.raiseInternal
      $"Assertion equality failure: {msg}"
      [ "expected", expected :> obj; "actual", actual :> obj ]

let assertIn (msg : string) (expected : List<'a>) (actual : 'a) : unit =
  if not (List.contains actual expected) then
    Exception.raiseInternal
      $"Assertion equality failure: {msg}"
      [ "expected", expected :> obj; "actual", actual :> obj ]


let assertFn (msg : string) (fn : 'a -> bool) (arg : 'a) : unit =
  if not (fn arg) then
    Exception.raiseInternal $"Function failure: {msg}" [ "arg", arg :> obj ]

let assertFn2 (msg : string) (fn : 'a -> 'b -> bool) (arg1 : 'a) (arg2 : 'b) : unit =
  if not (fn arg1 arg2) then
    Exception.raiseInternal
      $"Function failure: {msg}"
      [ "arg1", arg1 :> obj; "arg2", arg2 :> obj ]

let assertRe (msg : string) (pattern : string) (input : string) : unit =
  let m = System.Text.RegularExpressions.Regex.Match(input, pattern)
  if m.Success then
    ()
  else
    Exception.raiseInternal
      $"Assertion regex failure: {msg}"
      [ "input", input; "pattern", pattern ]

// ----------------------
// Standard conversion functions
// ----------------------
// There are multiple ways to convert things in dotnet. Let's have a consistent set we use.
// We use an explicit sign for Floats, instead of making it implicit in the
// first digit, because otherwise we lose the sign on 0, and can't represent
// things like -0.5
type Sign =
  | Positive
  | Negative

// Given a float, read it correctly into two ints: whole number and fraction
let readFloat (f : float) : (Sign * string * string) =
  let sign =
    // (0.0 = -0.0) is true in .Net, so it can be quite tough to figure out the sign
    if string f = "-0" then Negative
    else if f >= 0.0 then Positive
    else Negative
  let asStr = f.ToString("G53").Split "."
  let whole =
    match sign with
    | Negative -> String.dropLeft 1 asStr[0]
    | Positive -> asStr[0]
  let fraction = if asStr.Length = 1 then "0" else asStr[1]
  sign, whole, fraction


let private makeFloatWith
  (parse : string -> 'f)
  (sign : Sign)
  (whole : string)
  (fraction : string)
  : 'f =
  try
    if whole <> "" then assert_ "non-zero string" [] (whole[0] <> '-')
    if whole <> "0" then assertRe $"makefloat" "[1-9][0-9]*" whole
    let sign =
      match sign with
      | Positive -> ""
      | Negative -> "-"
    parse $"{sign}{whole}.{fraction}"
  with e ->
    Exception.raiseInternal
      $"makeFloat failed"
      [ "sign", sign; "whole", whole; "fraction", fraction; "inner", e ]

let makeFloat (sign : Sign) (whole : string) (fraction : string) : float =
  makeFloatWith System.Double.Parse sign whole fraction

/// Parses the decimal straight to binary32, never through a double, so the
/// literal rounds once.
let makeFloat32 (sign : Sign) (whole : string) (fraction : string) : float32 =
  makeFloatWith
    (fun s ->
      System.Single.Parse(s, System.Globalization.CultureInfo.InvariantCulture))
    sign
    whole
    fraction


/// A finite float as text: the shortest digits that parse back to the same float, laid out the way
/// the compiler's `Float64.toString` lays them out so the two agree byte for byte. Fixed notation for
/// decimal exponents -4 through 15, otherwise `d.ddde+X` with no zero padding (`1e-5`, `1e+16`). The
/// upper bound is where a double stops being able to hold every integer, so fixed notation never pads
/// with digits the value doesn't have. Whole numbers in fixed notation get a `.0`; nothing else does.
/// NaN and the infinities are the caller's, as each site spells them differently.
/// Dark's notation for a shortest round-trip string. "R" is shortest round-trip on .NET
/// Core 3+, for double and single alike, but in .NET's own notation ("1E+17", "1E-05",
/// "123456789012345"), so take it apart into digits and a decimal exponent first.
let private roundTripToDarkNotation (r : string) : string =
  let negative = r.StartsWith '-'
  let r = if negative then r.Substring 1 else r
  let mantissa, exp10 =
    match r.IndexOf 'E' with
    | -1 -> r, 0
    | i -> r.Substring(0, i), int (r.Substring(i + 1))
  let intPart, fracPart =
    match mantissa.IndexOf '.' with
    | -1 -> mantissa, ""
    | i -> mantissa.Substring(0, i), mantissa.Substring(i + 1)
  let allDigits = intPart + fracPart
  let digits = allDigits.TrimStart('0').TrimEnd('0')
  let sign = if negative then "-" else ""
  if digits = "" then
    sign + "0.0"
  else
    let leadingZeros = allDigits.Length - allDigits.TrimStart('0').Length
    // Decimal exponent of the leading digit: `123.45` is 2, `0.0001` is -4.
    let e = intPart.Length - 1 - leadingZeros + exp10
    if e < -4 || e >= 16 then
      let rest = if digits.Length = 1 then "" else "." + digits.Substring 1
      let expSign = if e < 0 then "-" else "+"
      $"{sign}{digits.Substring(0, 1)}{rest}e{expSign}{abs e}"
    else
      let point = e + 1
      if point <= 0 then
        sign + "0." + String.replicate -point "0" + digits
      else if point >= digits.Length then
        sign + digits + String.replicate (point - digits.Length) "0" + ".0"
      else
        sign + digits.Substring(0, point) + "." + digits.Substring point

let floatToShortestString (f : float) : string =
  roundTripToDarkNotation (
    f.ToString("R", System.Globalization.CultureInfo.InvariantCulture)
  )

/// The shortest decimal that reads back to the same binary32, in Dark's notation.
let float32ToShortestString (f : float32) : string =
  roundTripToDarkNotation (
    f.ToString("R", System.Globalization.CultureInfo.InvariantCulture)
  )





type NodaTime.Instant with

  static member UnixEpoch = NodaTime.Instant.FromUnixTimeSeconds 0

  static member now() : NodaTime.Instant =
    NodaTime.SystemClock.Instance.GetCurrentInstant()

  // Convert to an LocalDateTime with an implicit Utc timezone
  member this.toUtcLocalTimeZone() : NodaTime.LocalDateTime =
    let utc = NodaTime.DateTimeZone.Utc
    NodaTime.ZonedDateTime(this, utc).LocalDateTime

  member this.toIsoString() : string =
    let dt = this.ToDateTimeUtc()

    if dt.Millisecond <> 0 then
      dt.ToString("yyyy-MM-ddTHH:mm:ss.fffZ")
    else
      dt.ToString("s", System.Globalization.CultureInfo.InvariantCulture) + "Z"

  // Returns a new datetime with truncated
  member this.truncate() : NodaTime.Instant =
    // get it to zero milliseconds
    let dt = this.ToDateTimeUtc()
    let dt = dt.AddTicks(-dt.Ticks % System.TimeSpan.TicksPerSecond)
    NodaTime.Instant.FromDateTimeUtc dt


  static member ofIsoString(str : string) : NodaTime.Instant =
    let formats = [| "yyyy-MM-ddTHH:mm:ssZ"; "yyyy-MM-ddTHH:mm:ss.fffZ" |]

    let dt =
      System.DateTime.ParseExact(
        str,
        formats,
        System.Globalization.CultureInfo.InvariantCulture,
        // without these, .NET reads the `Z` and converts to the machine's local time
        System.Globalization.DateTimeStyles.AdjustToUniversal
        ||| System.Globalization.DateTimeStyles.AssumeUniversal
      )

    let utcDateTime = System.DateTime(dt.Ticks, System.DateTimeKind.Utc)
    NodaTime.Instant.FromDateTimeUtc utcDateTime
  static member ofUtcInstant
    (
      year,
      month,
      day,
      hour,
      minute,
      second : int
    ) : NodaTime.Instant =
    let local = NodaTime.LocalDateTime(year, month, day, hour, minute, second)
    NodaTime
      .ZonedDateTime(local, NodaTime.DateTimeZone.Utc, NodaTime.Offset.Zero)
      .ToInstant()

  static member parse(str : string) : NodaTime.Instant =
    // Parse using standard. Assume always UTC
    let dt = System.DateTime.Parse(str)
    let utcDateTime = System.DateTime(dt.Ticks, System.DateTimeKind.Utc)
    NodaTime.Instant.FromDateTimeUtc utcDateTime



// ----------------------
// Random numbers
// ----------------------

// .NET's System.Random is a PRNG, and it is relatively easy to work out the random
// seed. Better to use a True random number generator.
type RNG = System.Security.Cryptography.RandomNumberGenerator

let gid () : uint64 =
  try
    // From the OS generator behind `Guid.NewGuid`, not `RNG`: on Linux `RNG` is OpenSSL, and
    // its first call loads libssl and libcrypto and reads openssl.cnf, which every `dark eval`
    // paid for at startup. A v4 guid fixes six of its bits, at different places in each half, so the
    // halves XORed are 64 random bits.
    let bytes = System.Guid.NewGuid().ToByteArray()
    let rand64 =
      System.BitConverter.ToUInt64(bytes, 0)
      ^^^ System.BitConverter.ToUInt64(bytes, 8)
    // Below bit 61: Dark reads an id with bit 61 set as one carrying a source position
    // (`LanguageTools.WrittenTypesToProgramTypes.gidAt`), and these carry none.
    let mask =
      0b0001_1111_1111_1111_1111_1111_1111_1111_0011_1111_1111_1111_1111_1111_1111_1111UL
    rand64 &&& mask
  with e ->
    Exception.raiseInternal $"gid failed" [ "message", e.Message; "inner", e ]

let guuid () : uuid = System.Guid.NewGuid()

let randomString (length : int) : string =
  let result =
    Array.init length (fun _ -> char (RNG.GetInt32(int32 'A', int32 'Z')))
    |> System.String

  assertEq "randomString length is correct" result.Length length
  result


module NumericLiteralQ =
  let FromZero () = System.Int128.Zero
  let FromOne () = System.Int128.One
  let FromInt32 (i : int) = System.Int128.Parse(string i)
  let FromInt64 (i : int64) = System.Int128.Parse(string i)
  let FromString (s : string) = System.Int128.Parse(s)

module NumericLiteralZ =
  let FromZero () = System.UInt128.Zero
  let FromOne () = System.UInt128.One
  let FromInt32 (i : int) = System.UInt128.Parse(string i)
  let FromInt64 (i : int64) = System.UInt128.Parse(string i)
  let FromString (s : string) = System.UInt128.Parse(s)


/// The package store an execution reads and writes: a value, not a global, so one process can
/// hold several. What a module keeps about its store (connections, caches) lives in a
/// `Store.Slot`.
[<ReferenceEquality>]
type Store =
  {
    /// The HOME this store belongs to.
    home : string
    /// `<home>/.darklang/`, ending in a separator: the store, its logs, policy and process table.
    runDir : string
    /// The SQLite file.
    path : string
    /// A layer over this file that only this process opens (`LibDB.Sqlite.Private`): a test
    /// instance's store, which costs no copy of the file it starts as.
    layerOver : Option<string>
    slots : System.Collections.Concurrent.ConcurrentDictionary<obj, Lazy<obj>>
  }
/// Steps that bring a persisted file from each older format to the next, so its reader only reads
/// the current one (docs/upgrades.md).
module FormatSteps =
  /// <param bytes> brought up to <param current>, one step at a time. Bytes already current, or in a
  /// format with no step from it, come back as they are, for the reader to accept or refuse.
  let rec upgrade
    (versionOf : byte[] -> Option<int>)
    (current : int)
    (steps : Map<int, byte[] -> byte[]>)
    (bytes : byte[])
    : byte[] =
    match versionOf bytes with
    | Some v when v < current ->
      match Map.tryFind v steps with
      | Some step -> upgrade versionOf current steps (step bytes)
      | None -> bytes
    | _ -> bytes
