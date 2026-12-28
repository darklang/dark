/// The core types and functions used by the Dark language's runtime.
///
/// This format is lossy, relative to the ProgramTypes; use IDs to refer back.
module LibExecution.RuntimeTypes

open Prelude

// Aliases for the .NET mutable collection types used across the runtime
// state. We can't `open System.Collections.Generic` because it shadows
// F#'s native `list` with `System.Collections.Generic.List`.
type Dictionary<'k, 'v> = System.Collections.Generic.Dictionary<'k, 'v>
type ConcurrentDictionary<'k, 'v> =
  System.Collections.Concurrent.ConcurrentDictionary<'k, 'v>
type HashSet<'a> = System.Collections.Generic.HashSet<'a>
type Stack<'a> = System.Collections.Generic.Stack<'a>


/// A hash code for a content hash's hex string, from its first 16 characters.
///
/// The string is already uniformly random, so those 64 bits are as good a hash code as all of it.
/// `String.GetHashCode` runs Marvin over the whole 128 bytes, and the interpreter looks a hash up
/// in several caches on every package call: for a recursive function that was about a seventh of
/// its time. Shorter strings, which are not content hashes, fall back to the ordinary hash.
let contentHashCode (s : string) : int =
  if isNull s || s.Length < 16 then
    if isNull s then 0 else s.GetHashCode()
  else
    let words =
      System.Runtime.InteropServices.MemoryMarshal.Cast<char, uint64>(
        System.MemoryExtensions.AsSpan(s, 0, 16)
      )
    // A multiply per word mixes them; `HashCode.Combine` costs several times as much, once per
    // lookup.
    let k = 0x9E3779B97F4A7C15UL
    let h = ((((words[0] * k) ^^^ words[1]) * k ^^^ words[2]) * k ^^^ words[3]) * k
    int (h >>> 32)

/// Folds `name` into `h` four characters at a time, then one at a time for the rest.
let rec private foldNameWords (name : string) (i : int) (h : uint64) : uint64 =
  if i + 4 <= name.Length then
    let word =
      System.Runtime.InteropServices.MemoryMarshal.Read<uint64>(
        System.Runtime.InteropServices.MemoryMarshal.AsBytes(
          System.MemoryExtensions.AsSpan(name, i, 4)
        )
      )
    foldNameWords name (i + 4) ((h ^^^ word) * 0x9E3779B97F4A7C15UL)
  elif i < name.Length then
    foldNameWords name (i + 1) ((h ^^^ uint64 name[i]) * 0x9E3779B97F4A7C15UL)
  else
    h

/// A hash code for a builtin's name and version, over the whole name.
///
/// The interpreter looks a builtin up by name and version several times per call (its table, the
/// operator table, how its arguments are forced, the forwarder cache), and the generated hash code
/// ran `String.GetHashCode`, which is Marvin, over the name each time. Names are short, so one
/// multiply per four characters is enough. Unlike `contentHashCode` it reads every character:
/// `int64ToInt8` and `int64ToUInt8` differ only in the middle.
let builtinNameHashCode (name : string) (version : int) : int =
  if isNull name then
    version
  else
    let h = foldNameWords name 0 (uint64 (uint32 version) * 0x9E3779B97F4A7C15UL)
    int h ^^^ int (h >>> 32)

/// Structural hash of a package item's content (shape, not name/location).
///
/// Equality and ordering are the string's, ordinal, as the generated ones were; only the hash code
/// differs (`contentHashCode`).
[<CustomEquality; CustomComparison>]
type Hash =
  | Hash of string
  // F#'s default ToString() on unions uses reflection (StructuredPrintfImpl),
  // which fails under AOT trimming. Provide an explicit override so callers
  // like `string (h : Hash)` don't go through that path.
  override this.ToString() = let (Hash s) = this in s

  override this.GetHashCode() = let (Hash s) = this in contentHashCode s

  override this.Equals(other : obj) =
    match other with
    | :? Hash as h -> (this :> System.IEquatable<Hash>).Equals h
    | _ -> false

  interface System.IEquatable<Hash> with
    member this.Equals(Hash other) =
      let (Hash s) = this
      System.String.Equals(s, other)

  interface System.IComparable<Hash> with
    member this.CompareTo(Hash other) =
      let (Hash s) = this
      System.String.CompareOrdinal(s, other)

  interface System.IComparable with
    member this.CompareTo(other : obj) =
      match other with
      | :? Hash as h -> (this :> System.IComparable<Hash>).CompareTo h
      | _ -> invalidArg "other" "not a Hash"

module Hash =
  let empty : Hash = Hash ""
  let toHexString (Hash h) : string = h

let builtinNamePattern = @"^(__|[a-z])[a-z0-9A-Z_]\w*$"
let valueNamePattern = @"^[a-z][a-z0-9A-Z_']*$"

// Every builtin is named through these when the builtins table is built, on every start, and a
// regex match per name was a large part of that. So each pattern has a plain check in front of it
// that accepts the ASCII names builtins have, and can only say yes where the pattern would.
// Anything it does not accept goes to the regex, which still decides and still raises.

let private isAsciiWord (c : char) : bool =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '_'

let rec private allFrom (i : int) (ok : char -> bool) (s : string) : bool =
  i >= s.Length || (ok s[i] && allFrom (i + 1) ok s)

/// `builtinNamePattern` for the ASCII names it accepts; false is "ask the regex", not "no".
let private surelyBuiltinName (s : string) : bool =
  let lowerFirst = s.Length >= 2 && s[0] >= 'a' && s[0] <= 'z'
  let underscored = s.Length >= 3 && s[0] = '_' && s[1] = '_'
  (lowerFirst || underscored) && allFrom 1 isAsciiWord s

/// `valueNamePattern` for the names it accepts; false is "ask the regex", not "no".
let private surelyValueName (s : string) : bool =
  s.Length >= 1
  && s[0] >= 'a'
  && s[0] <= 'z'
  && allFrom 1 (fun c -> isAsciiWord c || c = '\'') s

let assertBuiltin
  (name : string)
  (version : int)
  (nameValidator : string -> unit)
  : unit =
  nameValidator name
  assert_ "version can't be negative" [ "version", version ] (version >= 0)


/// Fully-Qualified Type Name
///
/// Used to reference a type defined in a Package
module FQTypeName =
  /// The hash of a type in the package manager
  type Package = Hash

  type FQTypeName = Package of Package

  let package (h : string) : Package = Hash h

  let fqPackage (h : string) : FQTypeName = Package(Hash h)

/// A trait, by content hash; mirrors `PT.FQTraitName`.
module FQTraitName =
  type Package = Hash

  type FQTraitName = Package of Package

  let package (h : string) : Package = Hash h
  let fqPackage (h : string) : FQTraitName = Package(Hash h)



/// A Fully-Qualified Value Name
///
/// Used to reference a value defined by the runtime or in a Package
module FQValueName =
  /// A value built into the runtime
  type Builtin = { name : string; version : int }

  /// The hash of a value in the package manager
  type Package = Hash

  type FQValueName =
    | Builtin of Builtin
    | Package of Package
    /// A secret, read as its handle (`DSecret`).
    | Secret of Hash

  let assertValueName (name : string) : unit =
    if not (surelyValueName name) then
      assertRe "Value name must match" valueNamePattern name

  let builtin (name : string) (version : int) : Builtin =
    assertBuiltin name version assertValueName
    { name = name; version = version }

  let package (h : string) : Package = Hash h

  let fqPackage (h : string) : FQValueName = Package(Hash h)


/// Which secret a `DSecret` is: the vault key its value is filed under, the name it was read
/// by and what its value is. Never the value.
type SecretRef =
  { hash : Hash; key : System.Guid; name : string; kind : HostSecrets.Kind }


/// A Fully-Qualified Function Name
///
/// Used to reference a function defined by the runtime or in a Package
module FQFnName =
  /// A function built into the runtime
  ///
  /// Equality and ordering are the generated ones: the name, ordinal, then the version. Only the
  /// hash code differs (`builtinNameHashCode`).
  [<CustomEquality; CustomComparison>]
  type Builtin =
    { name : string
      version : int }

    override this.GetHashCode() = builtinNameHashCode this.name this.version

    override this.Equals(other : obj) =
      match other with
      | :? Builtin as b -> (this :> System.IEquatable<Builtin>).Equals b
      | _ -> false

    interface System.IEquatable<Builtin> with
      member this.Equals(other : Builtin) =
        this.version = other.version && System.String.Equals(this.name, other.name)

    interface System.IComparable<Builtin> with
      member this.CompareTo(other : Builtin) =
        let byName = System.String.CompareOrdinal(this.name, other.name)
        if byName <> 0 then byName
        elif this.version < other.version then -1
        elif this.version > other.version then 1
        else 0

    interface System.IComparable with
      member this.CompareTo(other : obj) =
        match other with
        | :? Builtin as b -> (this :> System.IComparable<Builtin>).CompareTo b
        | _ -> invalidArg "other" "not a Builtin"

  type Package = Hash

  /// How much of a trait call's implementation is decided, the runtime's half of
  /// `PT.FQFnName.ImplChoice`.
  type ImplChoice =
    /// That fn runs. No lookup, and no implementation stored later can change it.
    | Chosen of Package
    /// The implementation comes from this type parameter of the fn the call sits in, and the
    /// CALLER put it in the frame (`CallFrame.boundImpls`). Read from there rather than asked
    /// of the store, so a saved program answers the same way whatever the store holds now.
    | FromTypeParam of string
    /// Nothing recorded, so resolve at the call: explicit type args, then the self argument's
    /// ValueType head, then the caller's TypeSymbolTable binding for the self param. This is
    /// the only path that asks the store, and saved code does not take it.
    | Unknown

  type TraitMethod =
    { trait_ : FQTraitName.Package; method_ : string; implFn : ImplChoice }

  type FQFnName =
    | Builtin of Builtin
    | Package of Package
    | TraitMethod of TraitMethod

  let assertBuiltinFnName (name : string) : unit =
    if not (surelyBuiltinName name) then
      assertRe "Fn name must match" builtinNamePattern name

  let builtin (name : string) (version : int) : Builtin =
    assertBuiltin name version assertBuiltinFnName
    { name = name; version = version }

  let package (h : string) : Package = Hash h

  let fqBuiltin (name : string) (version : int) : FQFnName =
    Builtin { name = name; version = version }

  let fqPackage (h : string) : FQFnName = Package(Hash h)



/// TODO include "ParseTime" in name (requires a lot of boring work in many files)
type NameResolutionError =
  | NotFound
  | InvalidName

type NameResolution<'a> =
  { originalName : List<string>; resolved : Result<'a, NameResolutionError> }

module NameResolution =
  let ok (value : 'a) : NameResolution<'a> =
    { originalName = []; resolved = Ok value }

/// Which contract `DvalOrdering.compare` is answering under.
type private DvalComparisonMode =
  | ForDictKey
  | ForSort


/// A KnownType represents the type of a dval.
///
/// Many KnownTypes (such as lists and records) have nested types. Often, these
/// nested types are unknown (such as the contents of an empty list, or the
/// `Result.Error` type for `Ok 5`). As such, KnownTypes always nest ValueTypes
/// (an optional form of KnownType).
type KnownType =
  | KTUnit
  | KTBool
  | KTInt8
  | KTUInt8
  | KTInt16
  | KTUInt16
  | KTInt32
  | KTUInt32
  | KTInt64
  | KTUInt64
  | KTInt128
  | KTUInt128
  // arbitrary-precision integer, written `1z`
  | KTBigInt
  | KTFloat64
  | KTFloat32
  | KTDecimal
  | KTChar
  | KTString
  | KTUuid
  | KTDateTime

  /// Immutable byte sequence.
  | KTBytes

  /// Lazy value sequence parameterised over element type.
  | KTStream of ValueType

  /// A secret's handle.
  | KTSecret

  /// `let empty =    []` // KTList Unknown
  /// `let intList = [1]` // KTList (ValueType.Known KTInt64)
  | KTList of ValueType

  /// Intuitively, since `Dval`s generate `KnownType`s, you would think that we can
  /// use `KnownType`s in a `KTTuple`.
  ///
  /// However, we sometimes construct a KTTuple to repesent the type of a Tuple
  /// which doesn't exist. For example, in `List.zip [] []`, we create the result
  /// from the types of the two lists, which themselves might be (and likely are)
  /// `Unknown`.
  | KTTuple of ValueType * ValueType * List<ValueType>

  /// let f = (fun x -> x)        // KTFn([Unknown], Unknown)
  /// let intF = (fun (x: BigInt) -> x) // KTFn([Known KTBigInt], Unknown)
  ///
  /// Note that we could theoretically know some return types by analyzing the
  /// code or type signatures of functions. We don't do this yet as it's
  /// complicated. When we do decide to do this, some incorrect programs may stop
  /// functioning (see example). Our goal is for correctly typed functions to
  /// stay working so this might be ok.
  ///
  /// For example:
  ///   let z1 = (fun x -> 5)
  ///   let z2 = (fun x -> "str")
  /// `[z1, z2]` is allowed now but might not be allowed later
  | KTFn of args : NEList<ValueType> * ret : ValueType

  /// let n = None          // type args: [Unknown]
  /// let s = Some(5)       // type args: [Known KTInt64]
  /// let o = Ok (5)        // type args: [Known KTInt64, Unknown]
  /// let e = Error ("str") // type args: [Unknown, Known KTString]
  | KTCustomType of FQTypeName.FQTypeName * typeArgs : List<ValueType>

  | KTDict of key : ValueType * value : ValueType

/// Represents the actual type of a Dval
///
/// "Unknown" represents the concept of "bottom" in
///   type system / data flow analysis / lattices
and [<RequireQualifiedAccess>] ValueType =
  | Unknown
  | Known of KnownType




/// The payload of a `BigInt` (`DBigInt`).
/// Int64-range values are `Finite`; larger values are `Infinite`.
/// Use `DarkBigInt.ofBigInt` to preserve that invariant.
///
/// Because this is a DU, small BigInts still carry space for the bigint case plus a
/// tag, not just the Int64 value.
[<Struct; RequireQualifiedAccess>]
type DarkBigInt =
  | Finite of finite : int64
  | Infinite of infinite : bigint

module DarkBigInt =
  let private int64Min = bigint System.Int64.MinValue
  let private int64Max = bigint System.Int64.MaxValue

  /// Smart constructor enforcing the invariant: a value fitting Int64 becomes
  /// `Finite`, only overflow becomes `Infinite`.
  let ofBigInt (b : bigint) : DarkBigInt =
    if b >= int64Min && b <= int64Max then
      DarkBigInt.Finite(int64 b)
    else
      DarkBigInt.Infinite b

  let toBigInt (di : DarkBigInt) : bigint =
    match di with
    | DarkBigInt.Finite i -> bigint i
    | DarkBigInt.Infinite b -> b

  /// Checked narrowing to Int64: `Some` only when the value fits. An `Infinite`
  /// is by invariant always outside Int64 range, so it is always `None`.
  let toInt64 (di : DarkBigInt) : int64 option =
    match di with
    | DarkBigInt.Finite i -> Some i
    | DarkBigInt.Infinite _ -> None

  /// Checked narrowing to a native `int` (Int32): `Some` only when the value
  /// fits `[Int32.MinValue, Int32.MaxValue]`.
  let toInt32 (di : DarkBigInt) : int option =
    match di with
    | DarkBigInt.Finite i when
      i >= int64 System.Int32.MinValue && i <= int64 System.Int32.MaxValue
      ->
      Some(int i)
    | _ -> None

  /// Its decimal digits, without allocating a `BigInteger` for a value that fits an int64.
  let toString (di : DarkBigInt) : string =
    match di with
    | DarkBigInt.Finite n -> string n
    | DarkBigInt.Infinite b -> string b

  let isZero (di : DarkBigInt) : bool =
    match di with
    | DarkBigInt.Finite i -> i = 0L
    | DarkBigInt.Infinite _ -> false // 0 is always Finite, so an Infinite is never zero

  /// Compare by numeric value (NOT by case tag — an Infinite is always outside
  /// Int64 range, so tag order would be wrong).
  /// Both operands out of Int64 range, or one of each. Split out so the Finite/Finite path below
  /// doesn't have a local function or a tuple in it, either of which is an allocation per call.
  let private compareViaBigInt (a : DarkBigInt) (b : DarkBigInt) : int =
    let bx = toBigInt a
    let by = toBigInt b
    if bx < by then -1
    elif bx > by then 1
    else 0

  let compare (a : DarkBigInt) (b : DarkBigInt) : int =
    // Nested matches rather than `match a, b with`. The tuple form reads better and allocates the
    // pair: `DarkBigInt` is a struct carrying a bigint's worth of space, so the pair is about 64 bytes,
    // on a function that runs once per comparison in a script.
    match a with
    | DarkBigInt.Finite x ->
      match b with
      | DarkBigInt.Finite y ->
        if x < y then -1
        elif x > y then 1
        else 0
      | DarkBigInt.Infinite _ -> compareViaBigInt a b
    | DarkBigInt.Infinite _ -> compareViaBigInt a b

  // Arithmetic: int64 fast path on Finite/Finite, promoting to bigint only on
  // overflow; bigint otherwise. Results normalize through `ofBigInt`.
  let add (a : DarkBigInt) (b : DarkBigInt) : DarkBigInt =
    match a with
    | DarkBigInt.Finite x ->
      match b with
      | DarkBigInt.Finite y ->
        try
          DarkBigInt.Finite(Checked.(+) x y)
        with :? System.OverflowException ->
          ofBigInt (bigint x + bigint y)
      | DarkBigInt.Infinite _ -> ofBigInt (toBigInt a + toBigInt b)
    | DarkBigInt.Infinite _ -> ofBigInt (toBigInt a + toBigInt b)

  let subtract (a : DarkBigInt) (b : DarkBigInt) : DarkBigInt =
    match a with
    | DarkBigInt.Finite x ->
      match b with
      | DarkBigInt.Finite y ->
        try
          DarkBigInt.Finite(Checked.(-) x y)
        with :? System.OverflowException ->
          ofBigInt (bigint x - bigint y)
      | DarkBigInt.Infinite _ -> ofBigInt (toBigInt a - toBigInt b)
    | DarkBigInt.Infinite _ -> ofBigInt (toBigInt a - toBigInt b)

  let multiply (a : DarkBigInt) (b : DarkBigInt) : DarkBigInt =
    match a with
    | DarkBigInt.Finite x ->
      match b with
      | DarkBigInt.Finite y ->
        try
          DarkBigInt.Finite(Checked.(*) x y)
        with :? System.OverflowException ->
          ofBigInt (bigint x * bigint y)
      | DarkBigInt.Infinite _ -> ofBigInt (toBigInt a * toBigInt b)
    | DarkBigInt.Infinite _ -> ofBigInt (toBigInt a * toBigInt b)

  /// Integer division; caller must ensure the divisor is non-zero.
  let divide (a : DarkBigInt) (b : DarkBigInt) : DarkBigInt =
    match a with
    // Int64 division overflows only on MinValue / -1; promote that case.
    | DarkBigInt.Finite x ->
      match b with
      | DarkBigInt.Finite y ->
        try
          DarkBigInt.Finite(x / y)
        with :? System.OverflowException ->
          ofBigInt (bigint x / bigint y)
      | DarkBigInt.Infinite _ -> ofBigInt (toBigInt a / toBigInt b)
    | DarkBigInt.Infinite _ -> ofBigInt (toBigInt a / toBigInt b)

  let negate (a : DarkBigInt) : DarkBigInt =
    match a with
    | DarkBigInt.Finite x ->
      if x = System.Int64.MinValue then
        ofBigInt (-(bigint x))
      else
        DarkBigInt.Finite(-x)
    | DarkBigInt.Infinite b -> ofBigInt (-b)


type TypeReference =
  | TUnit
  | TBool
  | TInt8
  | TUInt8
  | TInt16
  | TUInt16
  | TInt32
  | TUInt32
  | TInt64
  | TUInt64
  | TInt128
  | TUInt128
  // arbitrary-precision integer, written `1z`
  | TBigInt
  | TFloat64
  | TFloat32
  | TDecimal
  | TChar
  | TString
  | TUuid
  | TDateTime
  | TBytes
  | TStream of TypeReference
  | TSecret
  | TTuple of TypeReference * TypeReference * List<TypeReference>
  | TList of TypeReference
  | TDict of key : TypeReference * value : TypeReference
  | TFn of NEList<TypeReference> * TypeReference
  | TCustomType of
    NameResolution<FQTypeName.FQTypeName> *
    typeArgs : List<TypeReference>
  | TVariable of string


  member this.isFn() : bool =
    match this with
    | TFn _ -> true
    | _ -> false

  member this.isConcrete() : bool =
    let rec isConcrete (t : TypeReference) : bool =
      System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
      match t with
      | TUnit
      | TBool
      | TInt8
      | TUInt8
      | TInt16
      | TUInt16
      | TInt32
      | TUInt32
      | TInt64
      | TUInt64
      | TInt128
      | TUInt128
      | TBigInt
      | TFloat64
      | TFloat32
      | TDecimal
      | TChar
      | TString
      | TUuid
      | TDateTime
      | TBytes
      | TSecret -> true

      | TStream t -> isConcrete t

      | TTuple(t1, t2, ts) ->
        isConcrete t1 && isConcrete t2 && List.forall isConcrete ts
      | TList t -> isConcrete t
      | TDict(k, v) -> isConcrete k && isConcrete v

      | TCustomType(_, ts) -> List.forall isConcrete ts

      | TFn(ts, t) -> NEList.forall isConcrete ts && isConcrete t

      | TVariable _ -> false

    isConcrete this


/// A trait named from a bound; mirrors `PT.TraitRef`.
type TraitRef =
  { trait_ : NameResolution<FQTraitName.FQTraitName>
    typeArgs : List<TypeReference> }

/// `'a: Show` on a fn; mirrors `PT.Bound`. The interpreter checks these at fn entry,
/// once the type param is bound to a Known type, by looking the impl up.
type Bound = { param : string; trait_ : TraitRef }


/// The type arguments in scope: a mapping from type-variable name to the concrete type bound to it.
///
/// Within the execution of `let serialize<'a> (x : 'a) : string = ...` called as `serialize<int> 1`,
/// this holds `{ "a" => TInt64 }`.
///
/// Represented as two inline slots plus an overflow map, because it is nearly always one or two
/// entries and an `FSharpMap` charges three heap objects for a single-entry map -- enough, at this
/// call frequency, to dominate the interpreter's allocation.
///
/// Invariants, which every operation below depends on:
/// - `Count` is the *total* number of entries, inline and overflow together.
/// - Inline slots fill from 0 and stay packed: slot 0 is live when `Count >= 1`, slot 1 when
///   `Count >= 2`. `remove` slides entries down to preserve this.
/// - `Overflow` holds only entries past the first two, and is `Map.empty` (a singleton, so free)
///   whenever `Count <= 2`. In practice it has never been observed non-empty.
/// - A name appears in at most one place across the slots and the overflow.
/// - Order is not part of the value. `ToList` returns slots first, but equality and hashing are
///   order-independent, so callers must not depend on it.
///
/// Equality is by content rather than field-by-field, since two tables with the same pairs can be
/// built different ways, and a `Dval` can carry one inside `DApplicable`.
[<Struct; NoComparison; CustomEquality>]
type TypeSymbolTable =
  {
    /// Total entries, inline and overflow together
    Count : int
    Var0 : string
    Bound0 : ValueType
    Var1 : string
    Bound1 : ValueType
    Overflow : Map<string, ValueType>
  }

  member this.TryFind(name : string) : ValueType voption =
    if this.Count > 0 && TypeSymbolTable.SameName(this.Var0, name) then
      ValueSome this.Bound0
    elif this.Count > 1 && TypeSymbolTable.SameName(this.Var1, name) then
      ValueSome this.Bound1
    elif this.Count > 2 then
      Lookup.tryFindV name this.Overflow
    else
      ValueNone

  /// Type variable names are short and mostly differ in their first letter, so that is looked at
  /// before the full comparison.
  static member inline private SameName(a : string, b : string) : bool =
    System.Object.ReferenceEquals(a, b)
    || (a.Length = b.Length && (a.Length = 0 || a[0] = b[0]) && a = b)

  member this.ToList() : List<string * ValueType> =
    match this.Count with
    | 0 -> []
    | 1 -> [ (this.Var0, this.Bound0) ]
    | 2 -> [ (this.Var0, this.Bound0); (this.Var1, this.Bound1) ]
    | _ ->
      (this.Var0, this.Bound0)
      :: (this.Var1, this.Bound1)
      :: Map.toList this.Overflow

  override this.Equals(o : obj) : bool =
    match o with
    | :? TypeSymbolTable as other ->
      if this.Count <> other.Count then
        false
      else
        this.ToList()
        |> List.forall (fun (k, v) ->
          match other.TryFind k with
          | ValueSome v' -> v = v'
          | ValueNone -> false)
    | _ -> false

  override this.GetHashCode() : int =
    // Order-independent, so two tables with the same pairs hash alike however they were built.
    this.ToList() |> List.fold (fun acc (k, v) -> acc ^^^ (hash k * 31 + hash v)) 0


/// Operations on `TypeSymbolTable`. All of these are allocation-free at two entries or fewer.
module TST =
  let empty : TypeSymbolTable =
    { Count = 0
      Var0 = Unchecked.defaultof<string>
      Bound0 = Unchecked.defaultof<ValueType>
      Var1 = Unchecked.defaultof<string>
      Bound1 = Unchecked.defaultof<ValueType>
      Overflow = Map.empty }

  let inline isEmpty (t : TypeSymbolTable) : bool = t.Count = 0
  let inline count (t : TypeSymbolTable) : int = t.Count
  let inline tryFind (name : string) (t : TypeSymbolTable) : ValueType voption =
    t.TryFind name
  let inline containsKey (name : string) (t : TypeSymbolTable) : bool =
    (t.TryFind name).IsSome
  let inline toList (t : TypeSymbolTable) : List<string * ValueType> = t.ToList()

  let add (name : string) (vt : ValueType) (t : TypeSymbolTable) : TypeSymbolTable =
    if t.Count > 0 && t.Var0 = name then
      { t with Bound0 = vt }
    elif t.Count > 1 && t.Var1 = name then
      { t with Bound1 = vt }
    elif t.Count > 2 && Map.containsKey name t.Overflow then
      { t with Overflow = Map.add name vt t.Overflow }
    elif t.Count = 0 then
      { t with Count = 1; Var0 = name; Bound0 = vt }
    elif t.Count = 1 then
      { t with Count = 2; Var1 = name; Bound1 = vt }
    else
      { t with Count = t.Count + 1; Overflow = Map.add name vt t.Overflow }

  let remove (name : string) (t : TypeSymbolTable) : TypeSymbolTable =
    if t.Count > 0 && t.Var0 = name then
      // Slide the second entry down so the invariant "slots fill from 0" holds.
      if t.Count = 1 then
        empty
      elif t.Count = 2 then
        { t with Count = 1; Var0 = t.Var1; Bound0 = t.Bound1 }
      else
        match Map.toList t.Overflow with
        | (k, v) :: _ ->
          { t with
              Var0 = t.Var1
              Bound0 = t.Bound1
              Var1 = k
              Bound1 = v
              Overflow = Map.remove k t.Overflow
              Count = t.Count - 1 }
        | [] -> { t with Count = 1; Var0 = t.Var1; Bound0 = t.Bound1 }
    elif t.Count > 1 && t.Var1 = name then
      if t.Count = 2 then
        { t with Count = 1; Var1 = Unchecked.defaultof<string> }
      else
        match Map.toList t.Overflow with
        | (k, v) :: _ ->
          { t with
              Var1 = k
              Bound1 = v
              Overflow = Map.remove k t.Overflow
              Count = t.Count - 1 }
        | [] -> { t with Count = 1; Var1 = Unchecked.defaultof<string> }
    elif t.Count > 2 && Map.containsKey name t.Overflow then
      { t with Overflow = Map.remove name t.Overflow; Count = t.Count - 1 }
    else
      t

  /// `Map.remove` rebuilds the search path even when the key isn't there, and the names stripped from
  /// a table are a function's own type variables, which the caller usually hasn't bound. Checking
  /// first allocates nothing.
  let removeIfPresent (name : string) (t : TypeSymbolTable) : TypeSymbolTable =
    if containsKey name t then remove name t else t

  let ofList (pairs : List<string * ValueType>) : TypeSymbolTable =
    pairs |> List.fold (fun acc (k, v) -> add k v acc) empty

  let fold
    (f : 'st -> string -> ValueType -> 'st)
    (state : 'st)
    (t : TypeSymbolTable)
    : 'st =
    let mutable acc = state
    if t.Count > 0 then acc <- f acc t.Var0 t.Bound0
    if t.Count > 1 then acc <- f acc t.Var1 t.Bound1
    if t.Count > 2 then acc <- Map.fold f acc t.Overflow
    acc

  let map (f : ValueType -> 'a) (t : TypeSymbolTable) : Map<string, 'a> =
    t.ToList() |> List.map (fun (k, v) -> (k, f v)) |> Map.ofList

  /// Right wins on conflict, and an entry that's already there with an equal value is left alone, so
  /// a merge that changes nothing returns the left table untouched.
  let mergeFavoringRight
    (l : TypeSymbolTable)
    (r : TypeSymbolTable)
    : TypeSymbolTable =
    if r.Count = 0 then
      l
    elif l.Count = 0 then
      r
    else
      fold
        (fun acc k v ->
          match acc.TryFind k with
          | ValueSome existing when existing = v -> acc
          | _ -> add k v acc)
        l
        r



// ------------
// Instructions ("bytecode")
// ------------
[<Measure>]
type register

type Register = int

/// The LHS pattern in
/// - a `let` binding (in `let x = 1`, the `x`)
/// - a lambda (in `fn (x, y) -> x + y`, the `(x, y)`
type LetPattern =
  /// `let x = 1`
  | LPVariable of extractTo : Register * name : string

  /// `let _ = 1`
  | LPWildcard

  /// `let (x, y) = (1, 2)`
  | LPTuple of first : LetPattern * second : LetPattern * theRest : List<LetPattern>

  /// `let () = ()`
  | LPUnit


type MatchPattern =
  | MPUnit
  | MPBool of bool
  | MPInt8 of int8
  | MPUInt8 of uint8
  | MPInt16 of int16
  | MPUInt16 of uint16
  | MPInt32 of int32
  | MPUInt32 of uint32
  | MPInt64 of int64
  | MPUInt64 of uint64
  | MPInt128 of System.Int128
  | MPUInt128 of System.UInt128
  | MPBigInt of bigint
  | MPFloat64 of float
  | MPFloat32 of float32
  | MPDecimal of decimal
  | MPChar of string
  | MPString of string
  | MPList of List<MatchPattern>
  | MPListCons of head : MatchPattern * tail : MatchPattern
  | MPTuple of
    first : MatchPattern *
    second : MatchPattern *
    theRest : List<MatchPattern>
  | MPEnum of caseName : string * fields : List<MatchPattern>
  | MPVariable of Register
  | MPOr of NEList<MatchPattern>
  | MPAs of MatchPattern * Register
  | MPRecord of fields : List<string * MatchPattern>


type StringSegment =
  | Text of string
  | Interpolated of Register


/// In-process blob whose bytes live directly on the Dval.
///
/// This deliberately avoids any current-scope or external ephemeral-blob
/// store lookup: if the Dval is reachable, the bytes are reachable; when
/// the Dval is collected, the bytes can be collected too.
///
/// `id` is only for runtime inspection. Two in-memory values are equal when
/// their bytes are, compared directly unless both already have a hash. The
/// SHA-256 content hash, the key persistent bytes use, is computed the first
/// time hashing, ordering or saving needs it, and reused on promotion.
/// `Bytes.newEphemeral` takes ownership of the array; callers must not mutate it.
///
/// The value is `buffer[offset .. offset + count - 1]`. A slice made by
/// `Bytes.sliceEphemeral` shares its parent's `buffer` instead of copying it, so
/// reading a big value in pieces does not copy the rest of it at every step.
///
/// `buffer` can still be mutated if a caller keeps or receives the
/// array, and a hand-built record can reuse an `id`. Both are by
/// convention — not reachable from Dark, only from future internal code.
[<CustomEquality; NoComparison>]
type EphemeralBytes =
  {
    id : uuid
    /// The backing array, shared with every slice of it. It can be longer than
    /// the value; read the value through [Span] or [ToArray].
    buffer : byte[]
    offset : int
    count : int
    /// Null until [ContentHash] first computes it. A plain field rather than a
    /// `Lazy`, so bytes that are never compared allocate nothing for it. Two
    /// threads asking at once both compute the same string, which is harmless.
    mutable hash : string
  }

  /// Whether this value shares a larger array, which only a slice does.
  member this.IsView : bool = this.offset <> 0 || this.count <> this.buffer.Length

  /// The bytes, without copying.
  member this.Span : System.ReadOnlySpan<byte> =
    System.ReadOnlySpan<byte>(this.buffer, this.offset, this.count)

  /// The bytes as an array of exactly [count] bytes: the buffer itself, or a new
  /// copy when this is a view. Treat it as read-only. A view copies on every
  /// call, so use [Span] where a span will do.
  member this.ToArray() : byte[] =
    if this.IsView then this.Span.ToArray() else this.buffer

  /// SHA-256 of the bytes as lowercase hex, the same key `package_blobs` uses.
  member this.ContentHash : string =
    if isNull this.hash then
      this.hash <-
        System.Convert.ToHexStringLower(
          System.Security.Cryptography.SHA256.HashData this.Span
        )
    this.hash

  /// Whether the hash has been computed yet. For tests.
  member this.IsHashed : bool = not (isNull this.hash)

  override this.Equals(o : obj) : bool =
    match o with
    | :? EphemeralBytes as other ->
      obj.ReferenceEquals(this, other)
      || (this.count = other.count
          && (if this.IsHashed && other.IsHashed then
                this.hash = other.hash
              else
                System.MemoryExtensions.SequenceEqual(this.Span, other.Span)))
    | _ -> false
  override this.GetHashCode() : int =
    hash this.ContentHash * 31 + hash (int64 this.count)

/// Where the bytes of a DBytes live. Ephemeral refs carry their bytes
/// inline ([EphemeralBytes]); persistent refs hold a content hash and
/// resolve via the package manager's `blobs` lookup against
/// `package_blobs`. An ephemeral slice shares its parent's array (see
/// [EphemeralBytes]); slicing a persistent ref still reads it and copies.
[<CustomEquality; NoComparison>]
type BytesRef =
  | Ephemeral of EphemeralBytes
  | Persistent of hash : string * length : int64

  member this.ContentHash : string =
    match this with
    | Ephemeral e -> e.ContentHash
    | Persistent(h, _) -> h

  member this.Length : int64 =
    match this with
    | Ephemeral e -> int64 e.count
    | Persistent(_, length) -> length

  // Two BytesRefs are equal when they hold the same bytes, whether ephemeral or
  // persistent. Two in-memory values compare their bytes; otherwise we compare
  // hashes, so nothing is loaded from the store.
  // This relies on the bytes never changing. Persistent bytes can't change.
  // Ephemeral bytes could, if some F# code wrote to the array; nothing stops
  // that yet.
  override this.Equals(o : obj) : bool =
    match o with
    | :? BytesRef as other ->
      match this, other with
      | Ephemeral a, Ephemeral b -> a.Equals b
      | _ -> this.Length = other.Length && this.ContentHash = other.ContentHash
    | _ -> false

  override this.GetHashCode() : int = hash this.ContentHash * 31 + hash this.Length


/// Where a frame is executing: the entry, a function, or a lambda inside one. Declared before
/// `Dval` because a `Promise` records the point it was made at.
type ExecutionPoint =
  /// User is executing some "arbitrary" expression, passed in by a user.
  /// This should only be at the `entrypoint` of a CallStack.
  ///
  /// Executing some top-level handler,
  /// such as a saved Script, an HTTP handler, or a Cron.
  | Source

  // Executing some function
  | Function of FQFnName.FQFnName

  /// Executing some lambda. `parent` is the fn that called it. `writtenIn` is the fn
  /// the lambda was written in, shown in call stacks. `writtenIn` is `None` if we
  /// don't know, for example for a lambda loaded from storage.
  | Lambda of
    parent : ExecutionPoint *
    lambdaExprId : id *
    writtenIn : Option<ExecutionPoint>


type Instruction =
  // == Simple register operations ==
  /// Push a value into a register
  | LoadVal of loadTo : Register * Dval

  | CopyVal of copyTo : Register * copyFrom : Register

  /// One side of `a || b`. Each side gets one, so `b` only runs when `a` is false:
  /// `Or(createTo, a, Some n)` comes right after `a`, and if `a` is true it skips the
  /// `n` instructions that compute `b` and check it. `Or(createTo, b, None)` checks `b`.
  /// Either way `createTo` gets the operand, which has to be a Bool.
  | Or of createTo : Register * operand : Register * skipRhs : Option<int>

  /// One side of `a && b`, as `Or` above, skipping `b` when `a` is false.
  | And of createTo : Register * operand : Register * skipRhs : Option<int>

  // == Working with Basic Types ==
  | CreateString of createTo : Register * segments : List<StringSegment>

  // == Working with Variables ==
  /// Extract values in a Register to 0 or more registers, per the pattern.
  /// (e.g. `let (x, y) = (1, 2)`)
  ///
  /// Errors if the pattern doesn't match the value.
  | CheckLetPatternAndExtractVars of valueReg : Register * pat : LetPattern


  // == Flow Control ==

  // -- Jumps --
  /// Go `n` instructions forward, if the value in the register is `false`
  | JumpByIfFalse of instrsToJump : int * conditionReg : Register

  /// Go `n` instructions forward, unconditionally
  | JumpBy of instrsToJump : int

  /// Extract the value from Ok/Some, or return Error/None from the current call.
  /// When `returns` specifies Option or Result, reject operands of the other
  /// type, even on success.
  | Unwrap of
    extractTo : Register *
    valueReg : Register *
    returns : Option<FQTypeName.FQTypeName>


  // -- Match --
  /// Check if the value in the noted register the noted pattern,
  /// and extract values to registers per the nested patterns.
  | CheckMatchPatternAndExtractVars of
    /// what we're matching against
    valueReg : Register *
    pat : MatchPattern *
    /// jump over the current `match` expr's instructions if it doesn't match
    /// (to the next case, or to the "unmatched" instruction)
    failJump : int

  /// Could not find matching case in a match expression
  | MatchUnmatched of valueReg : Register


  // == Working with Collections ==
  | CreateTuple of
    createTo : Register *
    first : Register *
    second : Register *
    theRest : List<Register>

  /// Create a list, and type-check to ensure the items are of a consistent type
  | CreateList of createTo : Register * itemsToAdd : List<Register>

  | CreateDict of createTo : Register * entries : List<Register * Register>


  // == Working with Custom Data ==
  // -- Records --
  | CreateRecord of
    createTo : Register *
    typeName : FQTypeName.FQTypeName *
    typeArgs : List<TypeReference> *
    fields : List<string * Register>

  | CloneRecordWithUpdates of
    createTo : Register *
    originalRecordReg : Register *
    updates : List<string * Register>

  | GetRecordField of
    targetReg : Register *
    recordReg : Register *
    fieldName : string

  // -- Enums --
  | CreateEnum of
    createTo : Register *
    typeName : FQTypeName.FQTypeName *
    typeArgs : List<TypeReference> *
    caseName : string *
    fields : List<Register>


  | LoadValue of createTo : Register * FQValueName.FQValueName

  // == Working with things that Apply ==

  | CreateLambda of createTo : Register * lambda : LambdaImpl

  /// Apply some args (and maybe type args) to something
  /// (a named function, or lambda, etc)
  | Apply of
    createTo : Register *
    thingToApply : Register *
    typeArgs : List<TypeReference> *
    args : NEList<Register>

  // == Errors ==
  | RaiseNRE of List<string> * NameResolutionError

  | VarNotFound of targetRegIfDB : Register * name : string

  /// The statement `exprId` left its value in `valueReg`; anything but Unit is an error that
  /// names the statement, so whatever has the source can say where it is.
  | CheckIfFirstExprIsUnit of exprId : id * valueReg : Register

  /// Live values: hand the value now in `valueReg` to the tracer as the result of the source
  /// expression `exprId` (an `EApply`), when the tracer wants expression results. Emitted after
  /// every call, then taken out by `DebugSymbols.split` into the symbol table before anything
  /// runs; the interpreter never sees one.
  | TraceExpr of exprId : id * valueReg : Register

and Instructions =
  {
    /// How many registers are used in evaluating these instructions
    registerCount : int

    /// The instructions themselves
    instructions : List<Instruction>

    /// The register that will hold the result of the instructions
    resultIn : Register
  }


/// Which source expression each instruction produced the value of.
///
/// The second thing `PT2RT` makes, beside the instructions. The instructions are what the
/// interpreter RUNS; this is what maps them back to the code a person wrote, and nothing that
/// only runs code ever needs to load it.
///
/// Keyed by instruction index: "after the instruction at this index, the register named here
/// holds the value of the expression named here". That is exactly what a trace needs to put
/// `// = 140` beside a line, and it is the same table anything else pointing at source would
/// want -- a runtime error saying which expression rather than which instruction, a future
/// step-debugger.
///
/// Its own artifact rather than instructions in the stream, so the instructions stay
/// instructions and nothing carries a symbol table through a run that nobody is watching.
and DebugSymbols =
  {
    /// instruction index -> (the expression, the register its value is in)
    exprAt : Map<int, struct (id * Register)>

    /// The same, per lambda, keyed by the lambda's expression id.
    ///
    /// A lambda's body is its own instruction list run in its own frame with its own program
    /// counter, so its indices are its own and the enclosing table cannot hold them. Kept here
    /// rather than on the lambda so the whole tree is ONE artifact in one column, and the
    /// instruction blob carries none of it.
    lambdas : Map<id, Map<int, struct (id * Register)>>
  }


/// A record's fields, sorted by name (`String.CompareOrdinal`) with no name twice. A
/// record's fields are few and fixed by its type, so a sorted array is all it needs: reading
/// one searches in place and allocates nothing, building one fills one array, and an update
/// copies it once. Equality, hashing, ordering and serialization read the fields in name
/// order. A struct, so it adds nothing to the `DRecord` that holds it.
and [<Struct; CustomEquality; NoComparison>] RecordFields =
  /// Never written to once the record is built.
  val Entries : (struct (string * Dval))[]
  /// `entries` must already be sorted by name with no name twice, which nothing checks, so
  /// it is kept inside LibExecution. `RecordFields.ofList` and `ofArray` take any order.
  internal new(entries) = { Entries = entries }

  member this.Count = this.Entries.Length

  member this.TryGetValue(name : string, value : byref<Dval>) : bool =
    let i = RecordFields.indexOf this.Entries name
    if i >= 0 then
      let struct (_, v) = this.Entries[i]
      value <- v
      true
    else
      false

  /// The index of `name` in `entries`, or the bitwise complement of where it would go.
  static member indexOf
    (entries : (struct (string * Dval))[])
    (name : string)
    : int =
    let mutable lo = 0
    let mutable hi = entries.Length - 1
    let mutable found = -1
    while found < 0 && lo <= hi do
      let mid = lo + ((hi - lo) >>> 1)
      let struct (n, _) = entries[mid]
      let c = System.String.CompareOrdinal(n, name)
      if c = 0 then found <- mid
      elif c < 0 then lo <- mid + 1
      else hi <- mid - 1
    if found >= 0 then found else ~~~lo

  override this.Equals(other : obj) : bool =
    match other with
    | :? RecordFields as other ->
      let a = this.Entries
      let b = other.Entries
      a.Length = b.Length
      && Array.forall2
        (fun (struct (an : string, av : Dval)) (struct (bn, bv)) ->
          an = bn && av = bv)
        a
        b
    | _ -> false

  override this.GetHashCode() : int =
    this.Entries
    |> Array.fold (fun acc (struct (n, v)) -> (acc * 31 + hash n) * 31 + hash v) 17

/// How a dict key is ordered and hashed (`DictMap`). Both are structural and run
/// inside the runtime, so they cannot call the interpreter or wait on anything. Nothing a
/// type says about equality can reach here.
and DictKey private () =
  static member caseTag(dv : Dval) : int =
    match dv with
    | DUnit -> 0
    | DBool _ -> 1
    | DInt8 _ -> 2
    | DUInt8 _ -> 3
    | DInt16 _ -> 4
    | DUInt16 _ -> 5
    | DInt32 _ -> 6
    | DUInt32 _ -> 7
    | DInt64 _ -> 8
    | DUInt64 _ -> 9
    | DInt128 _ -> 10
    | DUInt128 _ -> 11
    | DBigInt _ -> 12
    | DFloat64 _ -> 13
    | DChar _ -> 14
    | DStr _ -> 15
    | DDateTime _ -> 16
    | DUuid _ -> 17
    | DList _ -> 18
    | DTuple _ -> 19
    | DDict _ -> 20
    | DRecord _ -> 21
    | DEnum _ -> 22
    // 23 was DDB, retired with user datastores; later tags keep their numbers
    | DBytes _ -> 24
    | DApplicable _ -> 25
    | DStream _ -> 26
    | DPromise _ -> 27
    | DFloat32 _ -> 28
    | DDecimal _ -> 29
    | DSecret _ -> 30

  static member compare (a : Dval) (b : Dval) : int =
    DvalOrdering.compareForDictKey a b

  static member hash(dv : Dval) : int =
    let tag = DictKey.caseTag dv
    let combine (h : int) : int = tag * 31 + h
    match dv with
    | DUnit -> combine 0
    | DBool x -> combine (hash x)
    | DInt8 x -> combine (hash x)
    | DUInt8 x -> combine (hash x)
    | DInt16 x -> combine (hash x)
    | DUInt16 x -> combine (hash x)
    | DInt32 x -> combine (hash x)
    | DUInt32 x -> combine (hash x)
    | DInt64 x -> combine (hash x)
    | DUInt64 x -> combine (hash x)
    | DInt128 x -> combine (hash x)
    | DUInt128 x -> combine (hash x)
    | DBigInt x -> combine (hash (DarkBigInt.toBigInt x))
    | DFloat64 x -> combine (hash x)
    | DFloat32 x -> combine (hash x)
    | DDecimal x -> combine (hash x)
    | DChar x -> combine (hash x)
    | DStr x -> combine (hash x.Value)
    | DDateTime x -> combine (hash x)
    | DUuid x -> combine (hash x)
    | DList(_, xs) ->
      combine (DvalList.fold (fun acc x -> acc * 31 + DictKey.hash x) 17 xs)
    | DTuple(x1, x2, xs) -> combine (DictKey.hashList (x1 :: x2 :: xs))
    | DDict(_, _, xs) ->
      xs.Entries
      |> Array.fold
        (fun acc (struct (k, v)) -> acc * 31 + DictKey.hash k * 31 + DictKey.hash v)
        17
      |> combine
    | DRecord(_, tn, _, fields) ->
      fields.Entries
      |> Array.fold
        (fun acc (struct (k, v)) -> acc * 31 + hash k * 31 + DictKey.hash v)
        (hash tn)
      |> combine
    | DEnum(_, tn, _, caseName, fields) ->
      combine ((hash tn * 31 + hash caseName) * 31 + DictKey.hashList fields)
    | DBytes x -> combine (x.GetHashCode())
    | DSecret x -> combine (hash x.key)
    | DApplicable _
    | DStream _
    | DPromise _ ->
      Exception.raiseInternal
        "A lambda, stream or promise reached a Dict key hash; it should have been \
         rejected when the dict was built"
        []

  static member private hashList(xs : List<Dval>) : int =
    List.fold (fun acc x -> acc * 31 + DictKey.hash x) 17 xs

and DvalComparisonException(left : Dval, right : Dval) =
  inherit System.Exception()
  member _.Left = left
  member _.Right = right

/// A sort reached a value that has no order: Bytes, a function or a stream.
and DvalUnsortableException(value : Dval) =
  inherit System.Exception()
  member _.Value = value

and DvalOrdering private () =
  static member private compare
    (mode : DvalComparisonMode)
    (a : Dval)
    (b : Dval)
    : int =
    match a, b with
    | DUnit, DUnit -> 0
    | DBool x, DBool y -> compare x y
    | DInt8 x, DInt8 y -> compare x y
    | DUInt8 x, DUInt8 y -> compare x y
    | DInt16 x, DInt16 y -> compare x y
    | DUInt16 x, DUInt16 y -> compare x y
    | DInt32 x, DInt32 y -> compare x y
    | DUInt32 x, DUInt32 y -> compare x y
    | DInt64 x, DInt64 y -> compare x y
    | DUInt64 x, DUInt64 y -> compare x y
    | DInt128 x, DInt128 y -> compare x y
    | DUInt128 x, DUInt128 y -> compare x y
    | DBigInt x, DBigInt y -> DarkBigInt.compare x y
    | DFloat64 x, DFloat64 y -> compare x y
    | DFloat32 x, DFloat32 y -> compare x y
    | DDecimal x, DDecimal y -> compare x y
    | DChar x, DChar y -> String.compareByCodepoint x y
    | DStr x, DStr y -> String.compareByCodepoint x.Value y.Value
    | DDateTime x, DDateTime y -> compare x y
    | DUuid x, DUuid y -> compare x y

    // Check stack space before recursing into compound values, as in Dval.equals,
    // so deep comparisons raise a catchable exception.
    | DList(_, x), DList(_, y) ->
      System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
      DvalOrdering.compareItems mode x y
    | DTuple(x1, x2, xs), DTuple(y1, y2, ys) ->
      System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
      DvalOrdering.compareList mode (x1 :: x2 :: xs) (y1 :: y2 :: ys)

    | DDict(_, _, x), DDict(_, _, y) ->
      System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
      DvalOrdering.compareEntries
        mode
        (x.Entries |> Array.map (fun (struct (k, v)) -> (k, v)) |> List.ofArray)
        (y.Entries |> Array.map (fun (struct (k, v)) -> (k, v)) |> List.ofArray)

    | DRecord(_, x, _, xFields), DRecord(_, y, _, yFields) ->
      System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
      let c = compare x y
      if c <> 0 then
        c
      else
        let entries (fields : RecordFields) =
          fields.Entries
          |> Array.map (fun (struct (k, v)) -> DStr(DarkString k), v)
          |> List.ofArray
        DvalOrdering.compareEntries mode (entries xFields) (entries yFields)

    | DEnum(_, xType, _, xCase, xFields), DEnum(_, yType, _, yCase, yFields) ->
      System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
      let c = compare xType yType
      if c <> 0 then
        c
      else
        let c = compare xCase yCase
        if c <> 0 then c else DvalOrdering.compareList mode xFields yFields

    // Bytes cannot be sorted. The only order available without loading saved
    // bytes from the store is length, then content hash, which is stable but
    // means nothing, so `List.sort` refuses rather than hand that out as an
    // answer; Go, Java, JS and C# also leave byte arrays unordered. Dict keys
    // still need some total order, and use that one.
    | DBytes x, DBytes y ->
      match mode with
      | DvalComparisonMode.ForSort -> raise (DvalUnsortableException a)
      | DvalComparisonMode.ForDictKey ->
        let c = compare x.Length y.Length
        if c <> 0 then c else compare x.ContentHash y.ContentHash

    // Secrets have no order either; a dict key orders them by which secret they are.
    | DSecret x, DSecret y ->
      match mode with
      | DvalComparisonMode.ForSort -> raise (DvalUnsortableException a)
      | DvalComparisonMode.ForDictKey -> compare x.key y.key

    | _ -> DvalOrdering.incompatible mode a b

  static member private incompatible
    (mode : DvalComparisonMode)
    (a : Dval)
    (b : Dval)
    : int =
    match mode with
    | DvalComparisonMode.ForSort ->
      match a, b with
      | (DApplicable _ | DStream _ | DPromise _), _ ->
        raise (DvalUnsortableException a)
      | _, (DApplicable _ | DStream _ | DPromise _) ->
        raise (DvalUnsortableException b)
      | _ -> raise (DvalComparisonException(a, b))
    | DvalComparisonMode.ForDictKey ->
      match a, b with
      | DApplicable _, _
      | _, DApplicable _
      | DStream _, _
      | _, DStream _
      | DPromise _, _
      | _, DPromise _ ->
        Exception.raiseInternal
          "A lambda, stream or promise reached a Dict key comparison; it should have \
           been rejected when the dict was built"
          []
      | _ -> compare (DictKey.caseTag a) (DictKey.caseTag b)

  static member private compareList
    (mode : DvalComparisonMode)
    (a : List<Dval>)
    (b : List<Dval>)
    : int =
    match a, b with
    | [], [] -> 0
    | [], _ -> -1
    | _, [] -> 1
    | x :: xs, y :: ys ->
      let c = DvalOrdering.compare mode x y
      if c <> 0 then c else DvalOrdering.compareList mode xs ys

  static member private compareItems
    (mode : DvalComparisonMode)
    (a : DvalList)
    (b : DvalList)
    : int =
    DvalList.compareWith (DvalOrdering.compare mode) a b

  static member private compareEntries
    (mode : DvalComparisonMode)
    (a : List<Dval * Dval>)
    (b : List<Dval * Dval>)
    : int =
    match a, b with
    | [], [] -> 0
    | [], _ -> -1
    | _, [] -> 1
    | (xk, xv) :: xs, (yk, yv) :: ys ->
      let c = DvalOrdering.compare mode xk yk
      if c <> 0 then
        c
      else
        let c = DvalOrdering.compare mode xv yv
        if c <> 0 then c else DvalOrdering.compareEntries mode xs ys

  static member compareForSort (a : Dval) (b : Dval) : int =
    DvalOrdering.compare DvalComparisonMode.ForSort a b

  static member compareForDictKey (a : Dval) (b : Dval) : int =
    DvalOrdering.compare DvalComparisonMode.ForDictKey a b


/// A dict's entries, in key order (`DvalOrdering.compareForDictKey`).
///
/// Two shapes with one meaning. Most dicts are small, and for those a sorted array costs
/// less per insert than a balanced tree: one copy of the array, against a new node per
/// level. Lookups search it in place and allocate nothing. Past `DictMap.smallLimit`
/// entries the copy costs more than the path, so the entries move to a tree, built in one
/// pass from the array. Nothing outside `module DictMap` should care which shape a dict
/// is in: equality, hashing, ordering and serialization all read the entries in key
/// order, which is the same in both.
and [<CustomEquality; NoComparison>] DictMap =
  /// Sorted by key, no two keys equal, at most `DictMap.smallLimit` entries. Never
  /// mutated once built.
  | Small of entries : (struct (Dval * Dval))[]
  /// More than `DictMap.smallLimit` entries when it was made, though removing can leave
  /// fewer. `null` is the empty tree.
  | Large of root : DictTree

  /// The entries in key order. The `Small` array itself, so do not write to it.
  member this.Entries : (struct (Dval * Dval))[] =
    match this with
    | Small entries -> entries
    | Large root ->
      let result = Array.zeroCreate (DictTree.count root)
      DictTree.fill result 0 root |> ignore<int>
      result

  override this.Equals(other : obj) : bool =
    match other with
    | :? DictMap as other ->
      let a = this.Entries
      let b = other.Entries
      a.Length = b.Length
      && Array.forall2
        (fun (struct (ak, av)) (struct (bk, bv)) ->
          DvalOrdering.compareForDictKey ak bk = 0 && av = bv)
        a
        b
    | _ -> false

  override this.GetHashCode() : int =
    this.Entries
    |> Array.fold
      (fun acc (struct (k, v)) -> (acc * 31 + DictKey.hash k) * 31 + hash v)
      17


/// A `DictMap.Large` dict's tree: balanced (AVL), keys compared with
/// `DvalOrdering.compareForDictKey`, never mutated. Laid out as F#'s own `Map` lays out
/// its tree, so a leaf is this class and an inner node is `DictTreeNode`, which keeps
/// the leaves, half the nodes, small. `null` is the empty tree.
and [<AllowNullLiteral>] DictTree(key : Dval, value : Dval, height : int) =
  member _.Key = key
  member _.Value = value
  member _.Height = height

  static member count(t : DictTree) : int =
    match t with
    | null -> 0
    | :? DictTreeNode as n -> DictTree.count n.Left + 1 + DictTree.count n.Right
    | _ -> 1

  /// Writes the entries into `into` in key order from index `at`; returns the next index.
  static member fill
    (into : (struct (Dval * Dval))[])
    (at : int)
    (t : DictTree)
    : int =
    match t with
    | null -> at
    | :? DictTreeNode as n ->
      let at = DictTree.fill into at n.Left
      into[at] <- struct (n.Key, n.Value)
      DictTree.fill into (at + 1) n.Right
    | _ ->
      into[at] <- struct (t.Key, t.Value)
      at + 1

and [<Sealed; AllowNullLiteral>] DictTreeNode
  (key : Dval, value : Dval, left : DictTree, right : DictTree, height : int) =
  inherit DictTree(key, value, height)
  member _.Left = left
  member _.Right = right


/// Lambdas are a bit special:
/// they have to close over variables, and have their own set of instructions, not embedded in the main set
///
/// Note to self: trying to remove typeSymbolTable here
/// causes all sorts of scoping issues. Beware.
and LambdaImpl =
  {
    // -- Things we know as soon as we create the lambda --
    // maybe we need the TL ID as well?
    // CLEANUP maybe incldue word 'source' or something in this field name?
    exprId : id

    /// How should the arguments be deconstructed? One or more: a list rather than an `NEList`,
    /// because every call binds them as a list.
    patterns : List<LetPattern>

    /// When the lambda is defined,
    /// we need to "close over" any symbols 'above' that are referenced.
    ///
    /// e.g. in
    /// ```fsharp
    /// let a = 1
    /// let incr = fn x -> x + a
    /// incr 2
    /// ```
    /// , the lambda `fn x -> x + a` closes over `a`,
    /// which we record as `[(1, 2)]`
    /// (copy from register '1' above into register '2' in this CF)
    ///
    /// PT2RT has the duty of creating and passing in (PT2RT-only)
    /// symtable for the evaluation of the expr on the RHS
    registersToCloseOver : List<Register * Register>

    /// For a self-recursive nested function, the register in this frame that holds
    /// the function value itself, so the body can call itself by name. Unlike
    /// closed-over registers (captured by value when the lambda is created), this is
    /// filled at call time with the lambda value - which doesn't exist yet at
    /// creation. `None` for ordinary, non-recursive lambdas.
    selfRegister : Option<Register>

    instructions : Instructions
  }


and ApplicableNamedFn =
  {
    name : FQFnName.FQFnName

    /// Resolved entry-point name. Hash-only references cannot claim named grants.
    approvalName : Option<string>

    typeSymbolTable : TypeSymbolTable

    // CLEANUP maybe this could be List<ValueType>?
    typeArgs : List<TypeReference>

    /// Runtime authorization context captured by this first-class function
    /// value. Compiled references start uncaptured (`None`); `LoadVal` attaches
    /// the evaluating frame's access before the value can escape. Access
    /// controls the effects the function may perform. Serialization stores only
    /// whether access was captured; decoded captured values use deny-all.
    access : Option<Permissions.Access>

    argsSoFar : List<Dval>

    /// What the CALLER worked out for each of this fn's bounds: for type param `p` owing trait
    /// `t`, the implementation the caller's type argument implies. Filled in when the item was
    /// saved, carried into the frame when this is applied, and read by a call in the body whose
    /// implementation `FromTypeParam`s to `p`. Empty for everything that has no bounds, which is
    /// nearly every call.
    boundImpls :
      List<struct (string * FQTypeName.Package * string * FQFnName.ImplChoice)>
  }

/// A lambda's instructions, left out of equality and hashing: comparing two lambdas must not
/// walk the code they run.
and [<Struct; CustomEquality; NoComparison>] LambdaCode =
  | HasCode of impl : LambdaImpl
  | NoCode

  override _.Equals(other : obj) = other :? LambdaCode
  override _.GetHashCode() = 0

and ApplicableLambda =
  {
    /// The lambda's ID, corresponding to the PT.Expr. `==` on lambdas compares this alone.
    exprId : id

    /// The instructions it runs. Not serialized, so a lambda read back from storage has
    /// none, and applying it is `LambdaNotAvailable`.
    impl : LambdaCode

    /// We _could_ have this be List<Register * Register>
    /// , but we run some risk of the register's value changing
    /// between the time we create the lambda and the time we apply it.
    /// (even though, at time of writing, this seems impossible.)
    ///
    /// An array of struct pairs, not a list of pairs: one allocation per lambda rather than two
    /// per captured value, and every lambda a program creates builds one. `Captures` converts for
    /// the few cold places that want a list.
    closedRegisters : (struct (Register * Dval))[]

    /// A cache/copy of the type symbol table[1] when the lambda was created.
    ///
    /// [1] the `name: String -> Type` lookup of resolved generics
    /// for e.g. `Option<'a>`
    typeSymbolTable : TypeSymbolTable

    /// Runtime access captured with the closure. It is deliberately not
    /// serialized; decoded closures receive deny-all access.
    access : Permissions.Access

    /// What this lambda should return, according to the fn it was passed to. Set when
    /// the lambda is passed to a fn, and checked each time the lambda returns. Not
    /// saved when the lambda is serialized, so a loaded lambda is not checked.
    expectedReturn : LambdaReturnExpectation voption

    /// The fn this lambda was written in, shown in call stacks. Not saved when the
    /// lambda is serialized, so a loaded lambda has `ValueNone`.
    writtenIn : ExecutionPoint voption
  }

/// What a lambda should return, according to the fn it was passed to. For example,
/// a lambda passed to `List.filter` should return `Bool`.
///
/// The check only applies while that fn is running (`runId` and `frameId` say which
/// call). If the fn returns the lambda or stores it, it can later be called with
/// other types, so we stop checking it.
///
/// A lambda passed from one fn to another gets a check for each, linked through
/// `outer`. All of them are checked, and the error names the outermost fn, which is
/// the one the person actually called.
and LambdaReturnExpectation =
  {
    fnName : FQFnName.FQFnName
    paramIndex : int
    paramName : string
    returnType : TypeReference
    /// Updated after each passing check. When `List.fold` starts from `Dict { }`, its
    /// `'b` is a dict of unknown types; once the first result says what they are, we
    /// keep that, so later checks don't have to work it out again.
    mutable typeSymbolTable : TypeSymbolTable
    runId : int64
    frameId : uuid
    /// The depth of that call's frame, so whether it is still running is one lookup in
    /// `VMState.stackAt`
    frameDepth : int
    outer : LambdaReturnExpectation voption
  }


/// Any thing that can be applied,
/// along with anything needed within their application closure
and Applicable =
  | AppLambda of ApplicableLambda
  | AppNamedFn of ApplicableNamedFn




/// A node of a list's tree (`Rrb`). A `Branch` at shift `s` holds nodes at shift `s - 5`; a
/// `Leaf` is at shift 0. A branch's `sizes` is empty when every child but the last is full
/// (`1 <<< s` values), so the child that holds an index is found by shifting; otherwise
/// `sizes[i]` is what children `0..i` hold.
and [<RequireQualifiedAccess; NoEquality; NoComparison>] RrbNode =
  | Leaf of items : Dval[]
  | Branch of children : RrbNode[] * sizes : int[]

/// `prefix` holds the first `prefixCount` values, in full leaves (at most 31) that were added at
/// the front and not yet put in the tree; `root` holds the next `treeCount`; `tail` the rest, at
/// most 32.
and [<NoEquality; NoComparison>] RrbVec =
  { prefix : List<Dval[]>
    prefixCount : int
    root : RrbNode
    shift : int
    treeCount : int
    tail : Dval[] }

  member this.Count = this.prefixCount + this.treeCount + this.tail.Length

/// A persistent vector of values: a relaxed radix balanced tree (RRB, as in Clojure's
/// core.rrb-vector and Scala) of 32-wide nodes, with the last values in a tail array so adding
/// one at the back rarely touches the tree. Reading, setting and adding at either end are
/// O(log32 n); concatenation and slicing are O(log n). Never changed once built: each array is
/// filled while its node is made, before anything else can see it. Leaves are read only here,
/// so a leaf of another kind (bytes, ints) would change this type alone.
and Rrb private () =
  static let emptyVec : RrbVec =
    { prefix = []
      prefixCount = 0
      root = RrbNode.Leaf [||]
      shift = 0
      treeCount = 0
      tail = [||] }

  static member Bits = 5
  static member Width = 32
  // How many nodes beyond the fewest that could hold them a concatenation leaves on a level.
  static member private Extra = 2

  static member empty : RrbVec = emptyVec

  static member private size (shift : int) (node : RrbNode) : int =
    match node with
    | RrbNode.Leaf items -> items.Length
    | RrbNode.Branch(children, sizes) ->
      if sizes.Length > 0 then
        sizes[sizes.Length - 1]
      else
        let last = children.Length - 1
        (last <<< shift) + Rrb.size (shift - 5) children[last]

  static member private slots(node : RrbNode) : int =
    match node with
    | RrbNode.Leaf items -> items.Length
    | RrbNode.Branch(children, _) -> children.Length

  static member private children(node : RrbNode) : RrbNode[] =
    match node with
    | RrbNode.Branch(children, _) -> children
    | RrbNode.Leaf _ ->
      Exception.raiseInternal "Rrb: a leaf where a branch belongs" []

  static member private leafItems(node : RrbNode) : Dval[] =
    match node with
    | RrbNode.Leaf items -> items
    | RrbNode.Branch _ ->
      Exception.raiseInternal "Rrb: a branch where a leaf belongs" []

  static member private allButLastFull
    (childShift : int)
    (children : RrbNode[])
    (i : int)
    : bool =
    i >= children.Length - 1
    || (Rrb.size childShift children[i] = (1 <<< (childShift + 5))
        && Rrb.allButLastFull childShift children (i + 1))

  static member private fillSizes
    (childShift : int)
    (children : RrbNode[])
    (sizes : int[])
    (i : int)
    (total : int)
    : unit =
    if i < children.Length then
      let total = total + Rrb.size childShift children[i]
      sizes[i] <- total
      Rrb.fillSizes childShift children sizes (i + 1) total

  /// What children `0..i` of a branch at `shift` hold, for each `i`.
  static member private cumulative
    (shift : int)
    (children : RrbNode[])
    (sizes : int[])
    : int[] =
    if sizes.Length > 0 then
      sizes
    else
      let last = children.Length - 1
      Array.init children.Length (fun i ->
        if i < last then
          (i + 1) <<< shift
        else
          (last <<< shift) + Rrb.size (shift - 5) children[last])

  /// A branch at `shift` over `children`, with sizes only if it needs them.
  static member private branch (shift : int) (children : RrbNode[]) : RrbNode =
    if Rrb.allButLastFull (shift - 5) children 0 then
      RrbNode.Branch(children, Array.empty)
    else
      let sizes = Array.zeroCreate children.Length
      Rrb.fillSizes (shift - 5) children sizes 0 0
      RrbNode.Branch(children, sizes)

  static member private relaxedSlot (sizes : int[]) (i : int) (slot : int) : int =
    if sizes[slot] <= i then Rrb.relaxedSlot sizes i (slot + 1) else slot

  /// The child of a branch at `shift` that holds index `i`. Shifting gives it in a balanced
  /// branch, and a lower bound in a relaxed one, whose children hold at most as much.
  static member private slotOf (shift : int) (sizes : int[]) (i : int) : int =
    if sizes.Length = 0 then i >>> shift else Rrb.relaxedSlot sizes i (i >>> shift)

  /// How many values come before child `slot` of a branch at `shift`.
  static member private before (shift : int) (sizes : int[]) (slot : int) : int =
    if slot = 0 then 0
    elif sizes.Length = 0 then slot <<< shift
    else sizes[slot - 1]


  static member private chunkIn
    (node : RrbNode)
    (shift : int)
    (i : int)
    : struct (Dval[] * int) =
    match node with
    | RrbNode.Leaf items -> struct (items, i)
    | RrbNode.Branch(children, sizes) ->
      let slot = Rrb.slotOf shift sizes i
      Rrb.chunkIn children[slot] (shift - 5) (i - Rrb.before shift sizes slot)

  /// The array that holds index `i`, and where `i` is in it. The values after it in the array
  /// are the ones after it in the vector.
  static member chunkAt (i : int) (v : RrbVec) : struct (Dval[] * int) =
    if i < v.prefixCount then
      struct (List.item (i >>> 5) v.prefix, i &&& 31)
    else
      let i = i - v.prefixCount
      if i >= v.treeCount then
        struct (v.tail, i - v.treeCount)
      else
        Rrb.chunkIn v.root v.shift i

  static member get (i : int) (v : RrbVec) : Dval =
    let struct (chunk, at) = Rrb.chunkAt i v
    chunk[at]

  /// Copies `count` values, from index `from` on, into `dest` at `at`.
  static member copyTo
    (v : RrbVec)
    (from : int)
    (dest : Dval[])
    (at : int)
    (count : int)
    : unit =
    if count > 0 then
      let struct (chunk, offset) = Rrb.chunkAt from v
      let n = min count (chunk.Length - offset)
      System.Array.Copy(chunk, offset, dest, at, n)
      Rrb.copyTo v (from + n) dest (at + n) (count - n)

  static member private foldChunk<'s>
    (f : 's -> Dval -> 's)
    (state : 's)
    (chunk : Dval[])
    (i : int)
    : 's =
    if i < chunk.Length then
      Rrb.foldChunk f (f state chunk[i]) chunk (i + 1)
    else
      state

  /// Folds `f` over the values from index `from` on.
  static member foldFrom<'s>
    (f : 's -> Dval -> 's)
    (state : 's)
    (from : int)
    (v : RrbVec)
    : 's =
    if from >= v.Count then
      state
    else
      let struct (chunk, offset) = Rrb.chunkAt from v
      Rrb.foldFrom
        f
        (Rrb.foldChunk f state chunk offset)
        (from + chunk.Length - offset)
        v

  static member private existsChunk
    (f : Dval -> bool)
    (chunk : Dval[])
    (i : int)
    : bool =
    i < chunk.Length && (f chunk[i] || Rrb.existsChunk f chunk (i + 1))

  /// Whether `f` holds for any value from index `from` on.
  static member existsFrom (f : Dval -> bool) (from : int) (v : RrbVec) : bool =
    from < v.Count
    && (let struct (chunk, offset) = Rrb.chunkAt from v
        Rrb.existsChunk f chunk offset
        || Rrb.existsFrom f (from + chunk.Length - offset) v)


  static member private levels
    (nodes : RrbNode[])
    (shift : int)
    : struct (RrbNode * int) =
    if nodes.Length = 1 then
      struct (nodes[0], shift)
    else
      let parents =
        Array.init ((nodes.Length + 31) / 32) (fun i ->
          RrbNode.Branch(
            Array.sub nodes (i * 32) (min 32 (nodes.Length - i * 32)),
            Array.empty
          ))
      Rrb.levels parents (shift + 5)

  /// The values in `values`, which is copied.
  static member ofArray(values : Dval[]) : RrbVec =
    let n = values.Length
    if n = 0 then
      emptyVec
    else
      let tailLength = (n - 1) % 32 + 1
      let treeCount = n - tailLength
      let tail = Array.sub values treeCount tailLength
      if treeCount = 0 then
        { emptyVec with tail = tail }
      else
        let leaves =
          Array.init (treeCount / 32) (fun i ->
            RrbNode.Leaf(Array.sub values (i * 32) 32))
        let struct (root, shift) = Rrb.levels leaves 0
        { emptyVec with
            root = root
            shift = shift
            treeCount = treeCount
            tail = tail }


  /// The values in `chunks`, each of `Width` but the last, which is not empty. Built leaf by
  /// leaf, so a long list never needs one array of all its values (which would be a
  /// large-object-heap allocation).
  static member internal ofChunks(chunks : Dval[][]) : RrbVec =
    if chunks.Length = 0 then
      emptyVec
    else
      let tail = chunks[chunks.Length - 1]
      if chunks.Length = 1 then
        { emptyVec with tail = tail }
      else
        let leaves = Array.init (chunks.Length - 1) (fun i -> RrbNode.Leaf chunks[i])
        let struct (root, shift) = Rrb.levels leaves 0
        { emptyVec with
            root = root
            shift = shift
            treeCount = (chunks.Length - 1) * 32
            tail = tail }

  static member internal emptyChunks(count : int) : Dval[][] =
    Array.init ((count + 31) / 32) (fun c ->
      Array.zeroCreate (min 32 (count - c * 32)))

  /// `f 0 .. f (count - 1)`.
  static member init (count : int) (f : int -> Dval) : RrbVec =
    Rrb.ofChunks (
      Array.init ((count + 31) / 32) (fun c ->
        Array.init (min 32 (count - c * 32)) (fun j -> f (c * 32 + j)))
    )

  static member private fillFrom
    (chunks : Dval[][])
    (i : int)
    (step : int)
    (items : List<Dval>)
    : unit =
    match items with
    | [] -> ()
    | item :: rest ->
      chunks[i >>> 5][i &&& 31] <- item
      Rrb.fillFrom chunks (i + step) step rest

  /// `items`, which holds `count` values.
  static member ofList (count : int) (items : List<Dval>) : RrbVec =
    let chunks = Rrb.emptyChunks count
    Rrb.fillFrom chunks 0 1 items
    Rrb.ofChunks chunks

  /// `reversed`, which holds `count` values back to front, the right way round.
  static member ofRevList (count : int) (reversed : List<Dval>) : RrbVec =
    let chunks = Rrb.emptyChunks count
    Rrb.fillFrom chunks (count - 1) -1 reversed
    Rrb.ofChunks chunks

  static member private path (shift : int) (node : RrbNode) : RrbNode =
    if shift = 0 then
      node
    else
      RrbNode.Branch([| Rrb.path (shift - 5) node |], Array.empty)

  static member private tryPushLeaf
    (node : RrbNode)
    (shift : int)
    (leaf : RrbNode)
    : RrbNode voption =
    match node with
    | RrbNode.Leaf _ -> ValueNone
    | RrbNode.Branch(children, _) ->
      let last = children.Length - 1
      let below =
        if shift = 5 then
          ValueNone
        else
          Rrb.tryPushLeaf children[last] (shift - 5) leaf
      match below with
      | ValueSome child ->
        let copy = Array.copy children
        copy[last] <- child
        ValueSome(Rrb.branch shift copy)
      | ValueNone ->
        if children.Length < 32 then
          ValueSome(
            Rrb.branch shift (Array.append children [| Rrb.path (shift - 5) leaf |])
          )
        else
          ValueNone

  /// The tree `root` at `shift`, holding `count` values, with `leaf` after them.
  static member private pushLeaf
    (root : RrbNode)
    (shift : int)
    (count : int)
    (leaf : RrbNode)
    : struct (RrbNode * int) =
    if count = 0 then
      struct (leaf, 0)
    else
      match Rrb.tryPushLeaf root shift leaf with
      | ValueSome root -> struct (root, shift)
      | ValueNone ->
        struct (Rrb.branch (shift + 5) [| root; Rrb.path shift leaf |], shift + 5)

  /// `v` with `values[from..]` after its values.
  static member appendFrom (v : RrbVec) (values : Dval[]) (from : int) : RrbVec =
    if from >= values.Length then
      v
    elif v.tail.Length = 32 then
      let struct (root, shift) =
        Rrb.pushLeaf v.root v.shift v.treeCount (RrbNode.Leaf v.tail)
      Rrb.appendFrom
        { v with
            root = root
            shift = shift
            treeCount = v.treeCount + 32
            tail = [||] }
        values
        from
    else
      let n = min (32 - v.tail.Length) (values.Length - from)
      let tail = Array.zeroCreate (v.tail.Length + n)
      System.Array.Copy(v.tail, tail, v.tail.Length)
      System.Array.Copy(values, from, tail, v.tail.Length, n)
      Rrb.appendFrom { v with tail = tail } values (from + n)

  static member push (value : Dval) (v : RrbVec) : RrbVec =
    if v.tail.Length < 32 then
      let tail = Array.zeroCreate (v.tail.Length + 1)
      System.Array.Copy(v.tail, tail, v.tail.Length)
      tail[v.tail.Length] <- value
      { v with tail = tail }
    else
      let struct (root, shift) =
        Rrb.pushLeaf v.root v.shift v.treeCount (RrbNode.Leaf v.tail)
      { v with
          root = root
          shift = shift
          treeCount = v.treeCount + 32
          tail = [| value |] }

  /// A branch's cumulative sizes once `added` values are in front of its first child, and,
  /// when `inserted`, a new first child holds them.
  static member private sizesAfterPrepend
    (shift : int)
    (children : RrbNode[])
    (sizes : int[])
    (added : int)
    (inserted : bool)
    : int[] =
    let old = Rrb.cumulative shift children sizes
    if inserted then
      Array.init (old.Length + 1) (fun i ->
        if i = 0 then added else old[i - 1] + added)
    else
      Array.map (fun s -> s + added) old

  /// `node`, a branch at `shift`, with `sub`, a node at `subShift < shift` holding `added`
  /// values, in front of its values, if there is room on its left edge.
  static member private tryPrepend
    (node : RrbNode)
    (shift : int)
    (sub : RrbNode)
    (subShift : int)
    (added : int)
    : RrbNode voption =
    match node with
    | RrbNode.Leaf _ -> ValueNone
    | RrbNode.Branch(children, sizes) ->
      let below =
        if shift - 5 = subShift then
          ValueNone
        else
          Rrb.tryPrepend children[0] (shift - 5) sub subShift added
      match below with
      | ValueSome child ->
        let copy = Array.copy children
        copy[0] <- child
        ValueSome(
          RrbNode.Branch(
            copy,
            Rrb.sizesAfterPrepend shift children sizes added false
          )
        )
      | ValueNone ->
        if children.Length < 32 then
          ValueSome(
            RrbNode.Branch(
              Array.append [| Rrb.path (shift - 5 - subShift) sub |] children,
              Rrb.sizesAfterPrepend shift children sizes added true
            )
          )
        else
          ValueNone

  /// The tree of `v` (no prefix) with `sub`, a node at `subShift` holding `added` values, in front.
  static member private prependNode
    (sub : RrbNode)
    (subShift : int)
    (added : int)
    (v : RrbVec)
    : RrbVec =
    let struct (root, shift) =
      match Rrb.tryPrepend v.root v.shift sub subShift added with
      | ValueSome root -> struct (root, v.shift)
      | ValueNone ->
        struct (RrbNode.Branch(
                  [| Rrb.path (v.shift - subShift) sub; v.root |],
                  [| added; added + v.treeCount |]
                ),
                v.shift + 5)
    { v with root = root; shift = shift; treeCount = v.treeCount + added }

  /// The tree with `prefix` put into it.
  static member private plain(v : RrbVec) : RrbVec =
    if v.prefixCount = 0 then
      v
    else
      let leaves = v.prefix |> List.map RrbNode.Leaf |> Array.ofList
      let struct (root, shift) = Rrb.levels leaves 0
      let rest = { v with prefix = []; prefixCount = 0 }
      if rest.treeCount > 0 && rest.shift > shift then
        Rrb.prependNode root shift v.prefixCount rest
      else
        Rrb.concat
          { emptyVec with root = root; shift = shift; treeCount = v.prefixCount }
          rest

  /// `values`, then `v`'s values; `values` is not changed afterwards. A full leaf waits in the
  /// prefix, and 31 of them go into the tree together, so a list built at the front copies the
  /// tree's left edge once per 1,024 values rather than per leaf.
  static member prependArray (values : Dval[]) (v : RrbVec) : RrbVec =
    if values.Length = 0 then
      v
    elif v.Count = 0 then
      Rrb.ofArray values
    elif values.Length = 32 then
      let v =
        { v with prefix = values :: v.prefix; prefixCount = v.prefixCount + 32 }
      if v.prefixCount = 32 * 32 then Rrb.plain v else v
    else
      let v = Rrb.plain v
      if v.treeCount = 0 then
        Rrb.appendFrom (Rrb.ofArray values) v.tail 0
      else
        Rrb.prependNode (RrbNode.Leaf(Array.copy values)) 0 values.Length v


  static member private setIn
    (node : RrbNode)
    (shift : int)
    (i : int)
    (value : Dval)
    : RrbNode =
    match node with
    | RrbNode.Leaf items ->
      let copy = Array.copy items
      copy[i] <- value
      RrbNode.Leaf copy
    | RrbNode.Branch(children, sizes) ->
      let slot = Rrb.slotOf shift sizes i
      let copy = Array.copy children
      copy[slot] <-
        Rrb.setIn children[slot] (shift - 5) (i - Rrb.before shift sizes slot) value
      RrbNode.Branch(copy, sizes)

  static member set (i : int) (value : Dval) (v : RrbVec) : RrbVec =
    let v = Rrb.plain v
    if i >= v.treeCount then
      let tail = Array.copy v.tail
      tail[i - v.treeCount] <- value
      { v with tail = tail }
    else
      { v with root = Rrb.setIn v.root v.shift i value }


  // Concatenation, after Bagwell and Rompf's "RRB-Trees" and L'orange's thesis. Where the two
  // trees meet, the nodes on each level are redistributed only if there are more than `Extra`
  // beyond the fewest that could hold them, which keeps lookups to a few extra steps a level.

  /// Spreads the slots of node `i` over the nodes after it: the new counts, one node fewer, or
  /// none if the nodes after it had no room.
  static member private spread
    (counts : int[])
    (copy : int[])
    (j : int)
    (remaining : int)
    : int[] voption =
    if remaining = 0 then
      ValueSome(
        Array.append
          (Array.sub copy 0 j)
          (Array.sub counts (j + 1) (counts.Length - j - 1))
      )
    elif j + 1 >= counts.Length then
      ValueNone
    else
      let filled = min (remaining + counts[j + 1]) 32
      copy[j] <- filled
      Rrb.spread counts copy (j + 1) (remaining + counts[j + 1] - filled)

  static member private squeeze (counts : int[]) (optimal : int) (i : int) : int[] =
    if counts.Length <= optimal + Rrb.Extra || i >= counts.Length then
      counts
    elif counts[i] >= 32 - Rrb.Extra / 2 then
      Rrb.squeeze counts optimal (i + 1)
    else
      match Rrb.spread counts (Array.copy counts) i counts[i] with
      | ValueSome fewer -> Rrb.squeeze fewer optimal i
      | ValueNone -> counts

  /// Fills `dest[at..]` with slots of `all`, from node `j`, slot `o`; answers where it stopped.
  static member private gather<'s>
    (arrayOf : RrbNode -> 's[])
    (all : RrbNode[])
    (dest : 's[])
    (at : int)
    (j : int)
    (o : int)
    : struct (int * int) =
    if at = dest.Length then
      struct (j, o)
    else
      let src = arrayOf all[j]
      let n = min (dest.Length - at) (src.Length - o)
      System.Array.Copy(src, o, dest, at, n)
      if o + n = src.Length then
        Rrb.gather arrayOf all dest (at + n) (j + 1) 0
      else
        Rrb.gather arrayOf all dest (at + n) j (o + n)

  /// `all`, nodes at `shift`, redistributed to `counts`. A node that keeps its slots is kept.
  static member private execute
    (all : RrbNode[])
    (counts : int[])
    (shift : int)
    (result : RrbNode[])
    (k : int)
    (j : int)
    (o : int)
    : unit =
    if k < counts.Length then
      if o = 0 && Rrb.slots all[j] = counts[k] then
        result[k] <- all[j]
        Rrb.execute all counts shift result (k + 1) (j + 1) 0
      elif shift = 0 then
        let items = Array.zeroCreate counts[k]
        let struct (j, o) = Rrb.gather Rrb.leafItems all items 0 j o
        result[k] <- RrbNode.Leaf items
        Rrb.execute all counts shift result (k + 1) j o
      else
        let nodes = Array.zeroCreate counts[k]
        let struct (j, o) = Rrb.gather Rrb.children all nodes 0 j o
        result[k] <- Rrb.branch shift nodes
        Rrb.execute all counts shift result (k + 1) j o

  /// `left`, `mid`'s children and `right`, all nodes at `shift - 5`, under a node at
  /// `shift + 5`.
  static member private rebalance
    (left : RrbNode[])
    (mid : RrbNode)
    (right : RrbNode[])
    (shift : int)
    : RrbNode =
    let all = Array.concat [ left; Rrb.children mid; right ]
    let counts = Array.map Rrb.slots all
    let optimal = (Array.sum counts + 31) / 32
    let counts = Rrb.squeeze counts optimal 0
    let nodes =
      if counts.Length = all.Length then
        all
      else
        let result = Array.zeroCreate counts.Length
        Rrb.execute all counts (shift - 5) result 0 0 0
        result
    if nodes.Length <= 32 then
      RrbNode.Branch([| Rrb.branch shift nodes |], Array.empty)
    else
      Rrb.branch
        (shift + 5)
        [| Rrb.branch shift (Array.sub nodes 0 32)
           Rrb.branch shift (Array.sub nodes 32 (nodes.Length - 32)) |]

  /// `left` at `sl` then `right` at `sr`, under a node at `max sl sr + 5`.
  static member private concatIn
    (left : RrbNode)
    (sl : int)
    (right : RrbNode)
    (sr : int)
    : RrbNode =
    if sl > sr then
      let lc = Rrb.children left
      let mid = Rrb.concatIn lc[lc.Length - 1] (sl - 5) right sr
      Rrb.rebalance (Array.sub lc 0 (lc.Length - 1)) mid [||] sl
    elif sl < sr then
      let rc = Rrb.children right
      let mid = Rrb.concatIn left sl rc[0] (sr - 5)
      Rrb.rebalance [||] mid (Array.sub rc 1 (rc.Length - 1)) sr
    elif sl = 0 then
      Rrb.branch 5 [| left; right |]
    else
      let lc = Rrb.children left
      let rc = Rrb.children right
      let mid = Rrb.concatIn lc[lc.Length - 1] (sl - 5) rc[0] (sr - 5)
      Rrb.rebalance
        (Array.sub lc 0 (lc.Length - 1))
        mid
        (Array.sub rc 1 (rc.Length - 1))
        sl

  /// Drops single-child branches from the top of a tree.
  static member private trim
    (node : RrbNode)
    (shift : int)
    : struct (RrbNode * int) =
    match node with
    | RrbNode.Branch([| only |], _) -> Rrb.trim only (shift - 5)
    | _ -> struct (node, shift)

  static member concat (a : RrbVec) (b : RrbVec) : RrbVec =
    let a = Rrb.plain a
    let b = Rrb.plain b
    if a.Count = 0 then
      b
    elif b.Count = 0 then
      a
    elif b.treeCount = 0 then
      Rrb.appendFrom a b.tail 0
    else
      let struct (left, sl) =
        if a.tail.Length = 0 then
          struct (a.root, a.shift)
        else
          Rrb.pushLeaf a.root a.shift a.treeCount (RrbNode.Leaf a.tail)
      let struct (root, shift) =
        Rrb.trim (Rrb.concatIn left sl b.root b.shift) (max sl b.shift + 5)
      { emptyVec with
          root = root
          shift = shift
          treeCount = a.Count + b.treeCount
          tail = b.tail }


  /// `node` without its first `k` values, `0 <= k < size`.
  static member private dropIn (node : RrbNode) (shift : int) (k : int) : RrbNode =
    if k = 0 then
      node
    else
      match node with
      | RrbNode.Leaf items -> RrbNode.Leaf(Array.sub items k (items.Length - k))
      | RrbNode.Branch(children, sizes) ->
        let slot = Rrb.slotOf shift sizes k
        let kept = Array.sub children slot (children.Length - slot)
        kept[0] <-
          Rrb.dropIn children[slot] (shift - 5) (k - Rrb.before shift sizes slot)
        Rrb.branch shift kept

  /// The first `k` values of `node`, `0 < k <= size`.
  static member private takeIn (node : RrbNode) (shift : int) (k : int) : RrbNode =
    match node with
    | RrbNode.Leaf items ->
      if k = items.Length then node else RrbNode.Leaf(Array.sub items 0 k)
    | RrbNode.Branch(children, sizes) ->
      let slot = Rrb.slotOf shift sizes (k - 1)
      let last =
        Rrb.takeIn children[slot] (shift - 5) (k - Rrb.before shift sizes slot)
      if slot = children.Length - 1 && obj.ReferenceEquals(last, children[slot]) then
        node
      else
        let kept = Array.sub children 0 (slot + 1)
        kept[slot] <- last
        Rrb.branch shift kept

  /// Without the first `k` values.
  static member drop (k : int) (v : RrbVec) : RrbVec =
    let v = if k <= 0 then v else Rrb.plain v
    if k <= 0 then
      v
    elif k >= v.Count then
      emptyVec
    elif k >= v.treeCount then
      { emptyVec with tail = Array.sub v.tail (k - v.treeCount) (v.Count - k) }
    else
      let struct (root, shift) = Rrb.trim (Rrb.dropIn v.root v.shift k) v.shift
      { v with root = root; shift = shift; treeCount = v.treeCount - k }

  /// The first `k` values.
  static member take (k : int) (v : RrbVec) : RrbVec =
    let v = if k >= v.Count then v else Rrb.plain v
    if k >= v.Count then
      v
    elif k <= 0 then
      emptyVec
    elif k >= v.treeCount then
      { v with tail = Array.sub v.tail 0 (k - v.treeCount) }
    else
      let struct (root, shift) = Rrb.trim (Rrb.takeIn v.root v.shift k) v.shift
      { v with root = root; shift = shift; treeCount = k; tail = [||] }


  /// What is wrong with `v`'s structure, if anything: for tests.
  static member problems(v : RrbVec) : List<string> =
    let rec check (node : RrbNode) (shift : int) : List<string> =
      match node with
      | RrbNode.Leaf items ->
        [ if shift <> 0 then "a leaf above shift 0"
          if items.Length = 0 || items.Length > 32 then $"a leaf of {items.Length}" ]
      | RrbNode.Branch(children, sizes) ->
        let childShift = shift - 5
        let own =
          [ if shift = 0 then "a branch at shift 0"
            if children.Length = 0 || children.Length > 32 then
              $"a branch of {children.Length}"
            if sizes.Length = 0 then
              if not (Rrb.allButLastFull childShift children 0) then
                "a balanced branch with a child that is not full"
            else
              let expected = Array.zeroCreate children.Length
              Rrb.fillSizes childShift children expected 0 0
              if expected <> sizes then "wrong sizes" ]
        own
        @ (children |> Array.toList |> List.collect (fun c -> check c childShift))
    [ if v.prefixCount <> 32 * List.length v.prefix || List.length v.prefix > 31 then
        yield "a wrong prefix"
      if v.prefix |> List.exists (fun leaf -> leaf.Length <> 32) then
        yield "a prefix leaf that is not full"
      if v.tail.Length > 32 then yield "a tail over the width"
      if v.treeCount = 0 && v.shift <> 0 then yield "an empty tree above shift 0"
      if v.treeCount > 0 then
        if Rrb.size v.shift v.root <> v.treeCount then yield "wrong treeCount"
        yield! check v.root v.shift ]


/// A Dark list's values. The first few, at most `32`, are an F# list, so prepend and
/// `[h, ...rest]` cost what they did when every list was one; the rest are an RRB vector from
/// index `start` on, so `getAt`, `append`, concatenation and slicing are O(log n). Lists with the
/// same values are equal and hash alike, however they were built. Never changed once built.
and [<Struct; CustomEquality; NoComparison>] DvalList =
  private
    { count : int
      front : List<Dval>
      back : RrbVec
      start : int }

  member internal this.FrontCount = this.count - (this.back.Count - this.start)

  static member empty : DvalList =
    { count = 0; front = []; back = Rrb.empty; start = 0 }

  static member ofList(items : List<Dval>) : DvalList =
    DvalList.ofListN (List.length items) items

  /// `items`, which the caller knows has `count` values.
  static member ofListN (count : int) (items : List<Dval>) : DvalList =
    if count <= 32 then
      { count = count; front = items; back = Rrb.empty; start = 0 }
    else
      { count = count; front = []; back = Rrb.ofList count items; start = 0 }

  /// The values in `items`, which is copied.
  static member ofArray(items : Dval[]) : DvalList =
    { count = items.Length; front = []; back = Rrb.ofArray items; start = 0 }

  /// The values in `reversed`, the right way round.
  static member ofRevList(reversed : List<Dval>) : DvalList =
    let count = List.length reversed
    if count <= 32 then
      { count = count; front = List.rev reversed; back = Rrb.empty; start = 0 }
    else
      { count = count; front = []; back = Rrb.ofRevList count reversed; start = 0 }

  /// `f 0 .. f (count - 1)`.
  static member init (count : int) (f : int -> Dval) : DvalList =
    { count = count; front = []; back = Rrb.init count f; start = 0 }

  static member toList(list : DvalList) : List<Dval> =
    if list.FrontCount = list.count then
      list.front
    else
      List.append list.front (List.ofArray (DvalList.backArray list))

  static member toArray(list : DvalList) : Dval[] =
    let items = Array.zeroCreate list.count
    list.front |> List.iteri (fun i item -> items[i] <- item)
    let frontCount = list.FrontCount
    Rrb.copyTo list.back list.start items frontCount (list.count - frontCount)
    items

  static member private backArray(list : DvalList) : Dval[] =
    let items = Array.zeroCreate (list.count - list.FrontCount)
    Rrb.copyTo list.back list.start items 0 items.Length
    items

  /// The values as one vector, front and all.
  static member private toVec(list : DvalList) : RrbVec =
    Rrb.prependArray (Array.ofList list.front) (Rrb.drop list.start list.back)

  static member fold<'s> (f : 's -> Dval -> 's) (state : 's) (list : DvalList) : 's =
    Rrb.foldFrom f (List.fold f state list.front) list.start list.back

  static member exists (f : Dval -> bool) (list : DvalList) : bool =
    List.exists f list.front || Rrb.existsFrom f list.start list.back

  static member length(list : DvalList) : int = list.count

  static member isEmpty(list : DvalList) : bool = list.count = 0

  static member cons (value : Dval) (list : DvalList) : DvalList =
    if list.FrontCount < 32 then
      { list with count = list.count + 1; front = value :: list.front }
    else
      DvalList.consFlushing value list

  // Apart from `cons` so its rare path does not weigh on the common one.
  [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
  static member private consFlushing (value : Dval) (list : DvalList) : DvalList =
    { count = list.count + 1
      front = [ value ]
      back = DvalList.toVec list
      start = 0 }

  /// The first value of a list that is not empty.
  static member head(list : DvalList) : Dval =
    match list.front with
    | head :: _ -> head
    | [] -> DvalList.headFromBack list

  [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
  static member private headFromBack(list : DvalList) : Dval =
    Rrb.get list.start list.back

  /// All but the first value of a list that is not empty. Taking from the tree moves `start` on
  /// one, so the rest shares the tree and a walk with `head` and `tail` allocates nothing a value.
  static member tail(list : DvalList) : DvalList =
    match list.front with
    | _ :: rest -> { list with count = list.count - 1; front = rest }
    | [] -> { list with count = list.count - 1; start = list.start + 1 }

  static member uncons(list : DvalList) : struct (Dval * DvalList) voption =
    if list.count = 0 then
      ValueNone
    else
      ValueSome(struct (DvalList.head list, DvalList.tail list))

  static member append (first : DvalList) (second : DvalList) : DvalList =
    let count = first.count + second.count
    if second.count = 0 then
      first
    elif first.count = 0 then
      second
    elif first.FrontCount = first.count && first.count + second.FrontCount <= 32 then
      { second with count = count; front = List.append first.front second.front }
    elif second.FrontCount = second.count then
      { first with
          count = count
          back = Rrb.appendFrom first.back (Array.ofList second.front) 0 }
    else
      { count = count
        front = first.front
        back = Rrb.concat (Rrb.drop first.start first.back) (DvalList.toVec second)
        start = 0 }

  static member snoc (list : DvalList) (value : Dval) : DvalList =
    { list with count = list.count + 1; back = Rrb.push value list.back }

  static member rev(list : DvalList) : DvalList =
    if list.count <= 32 then
      { list with
          front = DvalList.fold (fun acc item -> item :: acc) [] list
          back = Rrb.empty
          start = 0 }
    else
      let chunks = Rrb.emptyChunks list.count
      list
      |> DvalList.fold
        (fun i item ->
          chunks[i >>> 5][i &&& 31] <- item
          i - 1)
        (list.count - 1)
      |> ignore<int>
      { count = list.count; front = []; back = Rrb.ofChunks chunks; start = 0 }

  /// The value at `index`, `0 <= index < length`.
  static member item (index : int) (list : DvalList) : Dval =
    let frontCount = list.FrontCount
    if index < frontCount then
      List.item index list.front
    else
      Rrb.get (list.start + index - frontCount) list.back

  /// Without the first `n` values.
  static member drop (n : int) (list : DvalList) : DvalList =
    let frontCount = list.FrontCount
    if n <= 0 then
      list
    elif n >= list.count then
      DvalList.empty
    elif n <= frontCount then
      { list with count = list.count - n; front = List.skip n list.front }
    else
      { list with
          count = list.count - n
          front = []
          start = list.start + n - frontCount }

  /// The first `n` values.
  static member take (n : int) (list : DvalList) : DvalList =
    let frontCount = list.FrontCount
    if n >= list.count then
      list
    elif n <= 0 then
      DvalList.empty
    elif n <= frontCount then
      { count = n; front = List.truncate n list.front; back = Rrb.empty; start = 0 }
    else
      { list with
          count = n
          back = Rrb.take (list.start + n - frontCount) list.back }

  /// With the value at `index`, `0 <= index < length`, replaced by `value`.
  static member set (index : int) (value : Dval) (list : DvalList) : DvalList =
    let frontCount = list.FrontCount
    if index < frontCount then
      { list with front = List.updateAt index value list.front }
    else
      { list with back = Rrb.set (list.start + index - frontCount) value list.back }

  /// The value at `i`, from where the value before it was read: the rest of the front, or the
  /// tree's array that held it and the place after it. A walk that reads every value this way
  /// makes nothing, where `tail` copies the rest of a leaf to the front.
  static member private step
    (list : DvalList)
    (front : List<Dval>)
    (chunk : Dval[])
    (at : int)
    (i : int)
    : struct (Dval * List<Dval> * Dval[] * int) =
    match front with
    | value :: rest -> struct (value, rest, chunk, at)
    | [] ->
      if not (isNull chunk) && at < chunk.Length then
        struct (chunk[at], [], chunk, at + 1)
      else
        let struct (chunk, at) =
          Rrb.chunkAt (list.start + i - list.FrontCount) list.back
        struct (chunk[at], [], chunk, at + 1)

  /// Whether `f` holds for each pair of values at the same index, the lists being as long.
  static member forall2
    (f : Dval -> Dval -> bool)
    (a : DvalList)
    (b : DvalList)
    : bool =
    a.count = b.count
    && DvalList.walk2
      (OptimizedClosures.FSharpFunc<_, _, _>.Adapt f)
      a
      a.front
      null
      0
      b
      b.front
      null
      0
      0

  static member private walk2
    (f : OptimizedClosures.FSharpFunc<Dval, Dval, bool>)
    (a : DvalList)
    (aFront : List<Dval>)
    (aChunk : Dval[])
    (aAt : int)
    (b : DvalList)
    (bFront : List<Dval>)
    (bChunk : Dval[])
    (bAt : int)
    (i : int)
    : bool =
    if i = a.count then
      true
    else
      let struct (x, aFront, aChunk, aAt) = DvalList.step a aFront aChunk aAt i
      let struct (y, bFront, bChunk, bAt) = DvalList.step b bFront bChunk bAt i
      f.Invoke(x, y)
      && DvalList.walk2 f a aFront aChunk aAt b bFront bChunk bAt (i + 1)

  /// Compares the values pairwise with `compare` until two differ; a list that runs out first
  /// is the smaller.
  static member compareWith
    (compare : Dval -> Dval -> int)
    (a : DvalList)
    (b : DvalList)
    : int =
    DvalList.compareFrom
      (OptimizedClosures.FSharpFunc<_, _, _>.Adapt compare)
      a
      a.front
      null
      0
      b
      b.front
      null
      0
      0

  static member private compareFrom
    (compare : OptimizedClosures.FSharpFunc<Dval, Dval, int>)
    (a : DvalList)
    (aFront : List<Dval>)
    (aChunk : Dval[])
    (aAt : int)
    (b : DvalList)
    (bFront : List<Dval>)
    (bChunk : Dval[])
    (bAt : int)
    (i : int)
    : int =
    if i = a.count then
      (if i = b.count then 0 else -1)
    elif i = b.count then
      1
    else
      let struct (x, aFront, aChunk, aAt) = DvalList.step a aFront aChunk aAt i
      let struct (y, bFront, bChunk, bAt) = DvalList.step b bFront bChunk bAt i
      let c = compare.Invoke(x, y)
      if c <> 0 then
        c
      else
        DvalList.compareFrom compare a aFront aChunk aAt b bFront bChunk bAt (i + 1)

  /// The first value `f` holds for.
  static member tryFind (f : Dval -> bool) (list : DvalList) : Dval voption =
    DvalList.findFrom f list list.front null 0 0

  static member private findFrom
    (f : Dval -> bool)
    (list : DvalList)
    (front : List<Dval>)
    (chunk : Dval[])
    (at : int)
    (i : int)
    : Dval voption =
    if i = list.count then
      ValueNone
    else
      let struct (x, front, chunk, at) = DvalList.step list front chunk at i
      if f x then ValueSome x else DvalList.findFrom f list front chunk at (i + 1)

  /// Hashes the length and up to the first 18 values, as F# does a list.
  static member private hashWith (hashOf : Dval -> int) (list : DvalList) : int =
    DvalList.fold
      (fun (struct (acc, seen)) item ->
        if seen >= 18 then
          struct (acc, seen)
        else
          struct (acc * 31 + hashOf item, seen + 1))
      (struct (list.count, 0))
      list
    |> fun (struct (acc, _)) -> acc

  override this.Equals(other : obj) : bool =
    match other with
    | :? DvalList as other -> DvalList.forall2 (fun a b -> a.Equals b) this other
    | _ -> false

  override this.GetHashCode() : int =
    DvalList.hashWith (fun item -> item.GetHashCode()) this

  interface System.Collections.IStructuralEquatable with
    member this.Equals
      (
        other : obj,
        comparer : System.Collections.IEqualityComparer
      ) =
      match other with
      | :? DvalList as other ->
        DvalList.forall2 (fun a b -> comparer.Equals(a, b)) this other
      | _ -> false

    member this.GetHashCode(comparer : System.Collections.IEqualityComparer) =
      DvalList.hashWith comparer.GetHashCode this

/// What a long `DarkString` works out once and keeps: its character count, 0 until something
/// has asked, and for a string joined by `+`, its text.
and [<Sealed; AllowNullLiteral>] EgcCountCell(joined : StringJoin) =
  // Each is written after construction, at most once in effect: two threads racing write the
  // same value. A cache like that is a write after construction, which only a mutable field
  // takes.
  [<DefaultValue>]
  val mutable Count : int

  /// The two halves (a `StringJoin`) until something reads the text, then the text, so the
  /// halves can go. Null for a string that was never joined.
  let mutable joined : obj = box joined

  new() = EgcCountCell(null)

  member _.Joined : obj = joined
  member _.Settle(text : string) : unit = joined <- text

/// The halves of a string joined by `DarkString.append`, and how many UTF-16 units they hold.
and [<Sealed; AllowNullLiteral>] StringJoin
  (left : DarkString, right : DarkString, units : int) =
  member _.Left = left
  member _.Right = right
  member _.Units = units

/// A Dark `String`: its text, and its length in characters (extended grapheme clusters) once
/// something has asked, so `String.length` in a loop doesn't recount the text each time. Short
/// strings have no cell: counting one costs about as much as reading a cell, and most strings
/// are short. Equal when the text is.
///
/// A long string made by `+` keeps its two halves and builds its text the first time something
/// reads it, so a string grown by `+` in a loop costs each piece once rather than the whole text
/// every time. The text is the same either way.
and [<Struct; CustomEquality; NoComparison>] DarkString =
  /// Null for a joined string, whose text is in its cell.
  val private text : string
  val private cell : EgcCountCell

  new(value : string) =
    { text = value; cell = if value.Length > 32 then EgcCountCell() else null }

  private new(text : string, cell : EgcCountCell) = { text = text; cell = cell }

  member this.Value : string =
    if isNull this.text then DarkString.textOf this.cell else this.text

  member this.EgcCount : int =
    match this.cell with
    | null -> String.lengthInEgcs this.Value
    | cell ->
      if cell.Count = 0 then cell.Count <- String.lengthInEgcs this.Value
      cell.Count

  /// UTF-16 units: of the text, or for a joined string not yet read, of its halves.
  member private this.Units : int =
    if isNull this.text then
      match this.cell.Joined with
      | :? StringJoin as join -> join.Units
      | joined -> (joined :?> string).Length
    else
      this.text.Length

  /// From this many UTF-16 units, `append` joins rather than copies.
  static member private JoinFrom = 256

  /// `a` then `b`, normalized: `String.append`'s text.
  static member append (a : DarkString) (b : DarkString) : DarkString =
    let units = a.Units + b.Units
    if units >= DarkString.JoinFrom then
      DarkString(null, EgcCountCell(StringJoin(a, b, units)))
    else
      DarkString(String.append a.Value b.Value)

  /// A joined string's text. Every piece is NFC, so normalizing only around each join gives
  /// what normalizing after every `+` does.
  static member private textOf(cell : EgcCountCell) : string =
    match cell.Joined with
    | :? StringJoin as join ->
      // A stack rather than recursion: a string grown by `+` in a loop is joined as deep as
      // the loop ran.
      let pending = System.Collections.Generic.Stack<DarkString>()
      let pieces = ResizeArray<string>()
      pending.Push join.Right
      pending.Push join.Left
      while pending.Count > 0 do
        let s = pending.Pop()
        if isNull s.text then
          match s.cell.Joined with
          | :? StringJoin as inner ->
            pending.Push inner.Right
            pending.Push inner.Left
          | joined -> pieces.Add(joined :?> string)
        else
          pieces.Add s.text
      let text = String.concatNormalized (pieces.ToArray())
      cell.Settle text
      text
    | joined -> joined :?> string

  override this.Equals(other : obj) : bool =
    match other with
    | :? DarkString as other -> this.Value = other.Value
    | _ -> false

  override this.GetHashCode() : int = this.Value.GetHashCode()

  override this.ToString() : string = this.Value


// We use NoComparison here to avoid accidentally using structural comparison
and [<NoComparison>] Dval =
  | DUnit

  // Simple types
  | DBool of bool

  | DInt8 of int8
  | DUInt8 of uint8
  | DInt16 of int16
  | DUInt16 of uint16
  | DInt32 of int32
  | DUInt32 of uint32
  | DInt64 of int64
  | DUInt64 of uint64
  | DInt128 of System.Int128
  | DUInt128 of System.UInt128
  // `BigInt`: arbitrary precision, with the Finite/Infinite split
  // contained in `DarkBigInt`.
  | DBigInt of DarkBigInt

  | DFloat64 of double
  | DFloat32 of float32
  | DDecimal of decimal

  | DChar of string // TextElements (extended grapheme clusters) are provided as strings
  // Most code matches and builds this with `DString s`, a plain string (see `(|DString|_|)`).
  | DStr of DarkString

  | DDateTime of DarkDateTime.T
  | DUuid of System.Guid

  // Compound types
  | DList of ValueType * DvalList
  | DTuple of first : Dval * second : Dval * theRest : List<Dval>
  | DDict of keyType : ValueType * valueType : ValueType * entries : DictMap

  // -- custom types --
  | DRecord of
    sourceTypeName : FQTypeName.FQTypeName *
    runtimeTypeName : FQTypeName.FQTypeName *
    // CLEANUP
    // Do we need to split this into sourceTypeArgs and runtimeTypeArgs?
    // What are we even using the source stuff for? error-reporting?
    // Could source stuff be erased in PT2RT, if we dealt with alias-resolution there?
    typeArgs : List<ValueType> *
    fields : RecordFields

  | DEnum of
    sourceTypeName : FQTypeName.FQTypeName *
    runtimeTypeName : FQTypeName.FQTypeName *
    typeArgs : List<ValueType> *
    caseName : string *
    fields : List<Dval>

  | DApplicable of Applicable

  /// Byte sequence, immutable by convention. Ephemeral blobs carry their
  /// bytes inline (lifetime is GC); `Bytes.readBytes` returns the array to
  /// in-engine consumers, which treat it as read-only. Persistent blobs
  /// hold a content hash and resolve via `package_blobs`. See [BytesRef].
  | DBytes of BytesRef

  /// Lazy, non-persistable sequence. A value: reading it never changes it, so every holder
  /// sees the same elements (`Stream.next` answers the first and the rest).
  | DStream of StreamImpl

  /// A read in flight, or a value with one inside it (`Pending`). Handed back instead of
  /// parking when a read builtin has to wait, and waited for only where its value is needed;
  /// a value that is not one holds none at any depth. `docs/processes.md`, "Reads are
  /// concurrent".
  | DPromise of Promise

  /// A secret's handle: which secret, and where its value may go. Never the value, which
  /// only the vault and the builtins that send or sign with it ever hold. Only the runtime
  /// makes one, from a secret's declaration.
  | DSecret of SecretRef


/// A read in flight (`DPromise`): its task, and where it was called from, for the error at the
/// force point and for `ps`. A class, so it compares by reference. `Shell`, for a value with
/// reads inside, is that value as built (null for a plain read), which a pattern or a field
/// access can look at without waiting.
///
/// Made from a task alone, it is a builtin's wait (`Pending.ofTask`): no call is named yet, and
/// the interpreter takes it where the builtin returns.
and Promise
  (
    task : System.Threading.Tasks.Task<Dval>,
    fn : FQFnName.FQFnName,
    site : ExecutionPoint,
    shell : Dval
  ) =
  new(task, fn, site) = Promise(task, fn, site, Unchecked.defaultof<Dval>)
  new(task) =
    Promise(
      task,
      Unchecked.defaultof<FQFnName.FQFnName>,
      Unchecked.defaultof<ExecutionPoint>,
      Unchecked.defaultof<Dval>
    )
  member _.Task = task
  member _.Fn = fn
  member _.Site = site
  member _.Shell = shell
  member _.HasShell = not (obj.ReferenceEquals(shell, null))
  member _.IsWait = obj.ReferenceEquals(fn, null)


/// A stream: where its elements come from, and `map` over one. Every node is immutable; pulling
/// one answers the element and a new node for the rest (`Stream.pull`). The other transforms
/// (`Stdlib.Stream.filter`, ...) are Dark producers over other streams.
///
/// A node that runs Dark code (`Unfold`, `Mapped`) holds the callable itself: the pull hands it
/// back to the builtin pulling, which applies it as a frame of the pulling process
/// (`Interpreter.requestApply`). Those re-run for each holder that pulls.
///
/// IO is read once: `FromIO` reads through [StreamCell]s, each read the first time anyone
/// needs it and kept, so two holders of one IO stream see the same elements.
///
/// Equality is by reference (`Dval.equals`); the custom `Equals` keeps `NoEquality` from
/// spreading to Dval.
and [<CustomEquality; NoComparison>] StreamImpl =
  | FromIO of cell : StreamCell * elemType : ValueType
  /// A producer written in Dark: the step takes the state and answers
  /// `Some (element, nextState)` or `None`. `streamClose` runs the release on the state.
  | Unfold of
    step : Applicable *
    state : Dval *
    elemType : ValueType *
    release : Option<Applicable>
  | Mapped of src : StreamImpl * fn : Applicable * elemType : ValueType

  override this.Equals(_other : obj) : bool = false
  override this.GetHashCode() : int = 0

/// One read of an IO source. `read` runs at most once, the first time a holder needs it, and
/// every holder gets the same answer (a failed read fails the same way for each).
and [<NoEquality; NoComparison>] StreamCell =
  { source : StreamSource; read : Lazy<System.Threading.Tasks.Task<StreamRead>> }

and [<NoEquality; NoComparison>] StreamRead =
  | Item of Dval * StreamCell
  | Ended

/// An IO source's release: run once, at its end, on `Stream.close`, or when the GC finds no
/// cell left that could read it. Cells not read yet when it is released read as the end.
and StreamSource(disposer : (unit -> unit) option) =
  let mutable released = 0
  member _.Released = released = 1
  member _.Release() : unit =
    if System.Threading.Interlocked.Exchange(&released, 1) = 0 then
      match disposer with
      | Some d ->
        try
          d ()
        with _ ->
          ()
      | None -> ()
  override this.Finalize() = this.Release()





and ThreadID = uuid



/// A list's values as an F# list, for code that walks or builds one: `DList(vt, Items xs)` matches
/// any list, binding its values, and `DList(vt, Items xs)` builds one. Both copy all but the
/// shortest lists, so hot paths use `DvalList` directly.
let (|Items|) (list : DvalList) : List<Dval> = DvalList.toList list

/// See `(|Items|)`.
let Items (items : List<Dval>) : DvalList = DvalList.ofList items

/// A string's text: `DString s` matches any string, binding its text, and `DString s` builds
/// one. `DStr` is the case itself, for code that wants the cached length or matches every case.
[<return : Struct>]
let inline (|DString|_|) (dv : Dval) : string voption =
  match dv with
  | DStr s -> ValueSome s.Value
  | _ -> ValueNone

/// See `(|DString|_|)`.
let DString (s : string) : Dval = DStr(DarkString s)


/// A lambda's captured values (`ApplicableLambda.closedRegisters`) as a list, for the cold
/// places that build or read them that way: conversion to Dark values, tests.
module Captures =
  let ofList (captures : List<Register * Dval>) : (struct (Register * Dval))[] =
    captures |> List.map (fun (r, v) -> struct (r, v)) |> Array.ofList

  let toList (captures : (struct (Register * Dval))[]) : List<Register * Dval> =
    captures |> Array.map (fun (struct (r, v)) -> (r, v)) |> List.ofArray


module StreamImpl =
  /// The element type this stream emits.
  let elemType (impl : StreamImpl) : ValueType =
    match impl with
    | FromIO(_, t)
    | Unfold(_, _, t, _)
    | Mapped(_, _, t) -> t


/// The algorithms of `DictTree`, after F#'s `MapTree`: the same rebalancing, so the
/// same height bound.
module private DictTreeOps =
  let compareKeys (a : Dval) (b : Dval) : int = DvalOrdering.compareForDictKey a b

  let height (t : DictTree) : int =
    match t with
    | null -> 0
    | t -> t.Height

  let make (l : DictTree) (k : Dval) (v : Dval) (r : DictTree) : DictTree =
    let h = max (height l) (height r)
    if h = 0 then DictTree(k, v, 1) else DictTreeNode(k, v, l, r, h + 1)

  /// Only called on a side at least two taller than the other, so never on a leaf.
  let asNode (t : DictTree) : DictTreeNode = t :?> DictTreeNode

  let rebalance (t1 : DictTree) (k : Dval) (v : Dval) (t2 : DictTree) : DictTree =
    let t1h = height t1
    let t2h = height t2
    if t2h > t1h + 2 then
      let t2' = asNode t2
      if height t2'.Left > t1h + 1 then
        let t2l = asNode t2'.Left
        make
          (make t1 k v t2l.Left)
          t2l.Key
          t2l.Value
          (make t2l.Right t2'.Key t2'.Value t2'.Right)
      else
        make (make t1 k v t2'.Left) t2'.Key t2'.Value t2'.Right
    elif t1h > t2h + 2 then
      let t1' = asNode t1
      if height t1'.Right > t2h + 1 then
        let t1r = asNode t1'.Right
        make
          (make t1'.Left t1'.Key t1'.Value t1r.Left)
          t1r.Key
          t1r.Value
          (make t1r.Right k v t2)
      else
        make t1'.Left t1'.Key t1'.Value (make t1'.Right k v t2)
    else
      make t1 k v t2

  let rec add (k : Dval) (v : Dval) (t : DictTree) : DictTree =
    match t with
    | null -> DictTree(k, v, 1)
    | :? DictTreeNode as n ->
      let c = compareKeys k n.Key
      if c < 0 then rebalance (add k v n.Left) n.Key n.Value n.Right
      elif c = 0 then DictTreeNode(k, v, n.Left, n.Right, n.Height)
      else rebalance n.Left n.Key n.Value (add k v n.Right)
    | leaf ->
      let c = compareKeys k leaf.Key
      if c < 0 then DictTreeNode(k, v, null, leaf, 2)
      elif c = 0 then DictTree(k, v, 1)
      else DictTreeNode(k, v, leaf, null, 2)

  let rec tryFind (k : Dval) (t : DictTree) : Option<Dval> =
    match t with
    | null -> None
    | t ->
      let c = compareKeys k t.Key
      if c = 0 then
        Some t.Value
      else
        match t with
        | :? DictTreeNode as n -> tryFind k (if c < 0 then n.Left else n.Right)
        | _ -> None

  /// The leftmost entry, and the tree without it.
  let rec spliceOutMin (t : DictTree) : struct (Dval * Dval * DictTree) =
    match t with
    | :? DictTreeNode as n ->
      match n.Left with
      | null -> struct (n.Key, n.Value, n.Right)
      | left ->
        let struct (k, v, left') = spliceOutMin left
        struct (k, v, make left' n.Key n.Value n.Right)
    | leaf -> struct (leaf.Key, leaf.Value, null)

  let rec remove (k : Dval) (t : DictTree) : DictTree =
    match t with
    | null -> null
    | :? DictTreeNode as n ->
      let c = compareKeys k n.Key
      if c < 0 then
        rebalance (remove k n.Left) n.Key n.Value n.Right
      elif c = 0 then
        match n.Left with
        | null -> n.Right
        | left ->
          match n.Right with
          | null -> left
          | right ->
            let struct (sk, sv, right') = spliceOutMin right
            make left sk sv right'
      else
        rebalance n.Left n.Key n.Value (remove k n.Right)
    | leaf -> if compareKeys k leaf.Key = 0 then null else leaf

  /// A balanced tree of `entries[lo..hi]`, which are sorted: one node per entry and
  /// nothing else, where inserting them one at a time would copy a path each.
  let rec ofSorted
    (entries : (struct (Dval * Dval))[])
    (lo : int)
    (hi : int)
    : DictTree =
    if lo > hi then
      null
    else
      let mid = lo + ((hi - lo) >>> 1)
      let struct (k, v) = entries[mid]
      make (ofSorted entries lo (mid - 1)) k v (ofSorted entries (mid + 1) hi)

  let rec fold
    (f : 'acc -> Dval -> Dval -> 'acc)
    (acc : 'acc)
    (t : DictTree)
    : 'acc =
    match t with
    | null -> acc
    | :? DictTreeNode as n -> fold f (f (fold f acc n.Left) n.Key n.Value) n.Right
    | leaf -> f acc leaf.Key leaf.Value

  let rec foldBack
    (f : Dval -> Dval -> 'acc -> 'acc)
    (t : DictTree)
    (acc : 'acc)
    : 'acc =
    match t with
    | null -> acc
    | :? DictTreeNode as n ->
      foldBack f n.Left (f n.Key n.Value (foldBack f n.Right acc))
    | leaf -> f leaf.Key leaf.Value acc

  let rec forall (f : Dval -> Dval -> bool) (t : DictTree) : bool =
    match t with
    | null -> true
    | :? DictTreeNode as n -> forall f n.Left && f n.Key n.Value && forall f n.Right
    | leaf -> f leaf.Key leaf.Value

  /// The same shape with each value changed, in key order.
  let rec map (f : Dval -> Dval) (t : DictTree) : DictTree =
    match t with
    | null -> null
    | :? DictTreeNode as n ->
      let left = map f n.Left
      let value = f n.Value
      DictTreeNode(n.Key, value, left, map f n.Right, n.Height)
    | leaf -> DictTree(leaf.Key, f leaf.Value, 1)


/// Every read and write of a dict's entries goes through here, so the two shapes of
/// `DictMap` stay invisible to everything else. Keys are compared with
/// `DvalOrdering.compareForDictKey`; checking a key is usable is the caller's job.
module DictMap =
  /// The most entries a `Small` dict holds. An insert copies the whole array, 16 bytes
  /// an entry, where the tree copies one node per level, so the array wins while it is
  /// short. Measured by building dicts of 4 to 256 entries one insert at a time, AOT,
  /// with limits of 8, 16, 24 and 32: 24 allocated the least or within 2% of the least
  /// at every size.
  [<Literal>]
  let smallLimit = 24

  let empty : DictMap = Small [||]

  /// Entries already sorted with no two keys equal, in whichever shape fits.
  let private ofSorted (entries : (struct (Dval * Dval))[]) : DictMap =
    if entries.Length <= smallLimit then
      Small entries
    else
      Large(DictTreeOps.ofSorted entries 0 (entries.Length - 1))

  /// The index of `key` in `entries`, or the bitwise complement of where it would go.
  let private search (entries : (struct (Dval * Dval))[]) (key : Dval) : int =
    let mutable lo = 0
    let mutable hi = entries.Length - 1
    let mutable found = -1
    while found < 0 && lo <= hi do
      let mid = lo + ((hi - lo) >>> 1)
      let struct (k, _) = entries[mid]
      let c = DictTreeOps.compareKeys k key
      if c = 0 then found <- mid
      elif c < 0 then lo <- mid + 1
      else hi <- mid - 1
    if found >= 0 then found else ~~~lo

  /// O(n) for a `Large` dict.
  let count (d : DictMap) : int =
    match d with
    | Small entries -> entries.Length
    | Large root -> DictTree.count root

  let tryFind (key : Dval) (d : DictMap) : Option<Dval> =
    match d with
    | Small entries ->
      let i = search entries key
      if i >= 0 then
        let struct (_, v) = entries[i]
        Some v
      else
        None
    | Large root -> DictTreeOps.tryFind key root

  let containsKey (key : Dval) (d : DictMap) : bool =
    match d with
    | Small entries -> search entries key >= 0
    | Large root -> Option.isSome (DictTreeOps.tryFind key root)

  /// Replaces the value if `key` is already there, as `Map.add` does.
  let add (key : Dval) (value : Dval) (d : DictMap) : DictMap =
    match d with
    | Small entries ->
      let i = search entries key
      if i >= 0 then
        let copy = Array.copy entries
        copy[i] <- struct (key, value)
        Small copy
      else
        let at = ~~~i
        let copy = Array.zeroCreate (entries.Length + 1)
        Array.blit entries 0 copy 0 at
        copy[at] <- struct (key, value)
        Array.blit entries at copy (at + 1) (entries.Length - at)
        ofSorted copy
    | Large root -> Large(DictTreeOps.add key value root)

  let remove (key : Dval) (d : DictMap) : DictMap =
    match d with
    | Small entries ->
      let i = search entries key
      if i < 0 then
        d
      else
        let copy = Array.zeroCreate (entries.Length - 1)
        Array.blit entries 0 copy 0 i
        Array.blit entries (i + 1) copy i (entries.Length - i - 1)
        Small copy
    | Large root -> Large(DictTreeOps.remove key root)

  /// Both dicts' entries; where a key is in both, `right`'s value. A few entries
  /// going into a big tree are added one at a time, which copies a path each;
  /// otherwise the two sorted runs are merged into one array in a single pass.
  let union (left : DictMap) (right : DictMap) : DictMap =
    let leftCount = count left
    let rightCount = count right
    if rightCount = 0 then
      left
    elif leftCount = 0 then
      right
    elif leftCount > smallLimit && rightCount * 8 <= leftCount then
      let mutable acc = left
      for struct (k, v) in right.Entries do
        acc <- add k v acc
      acc
    else
      let a = left.Entries
      let b = right.Entries
      let merged = Array.zeroCreate (a.Length + b.Length)
      let mutable i = 0
      let mutable j = 0
      let mutable n = 0
      while i < a.Length || j < b.Length do
        let c =
          if i = a.Length then
            1
          elif j = b.Length then
            -1
          else
            let struct (ak, _) = a[i]
            let struct (bk, _) = b[j]
            DictTreeOps.compareKeys ak bk
        if c < 0 then
          merged[n] <- a[i]
          i <- i + 1
        else
          merged[n] <- b[j]
          j <- j + 1
          if c = 0 then i <- i + 1
        n <- n + 1
      ofSorted (if n = merged.Length then merged else Array.sub merged 0 n)

  /// Of each run of equal keys in `sorted`, the last; in place, so the caller hands over
  /// an array it will not use again.
  let private lastOfEachKey
    (sorted : (struct (Dval * Dval))[])
    : (struct (Dval * Dval))[] =
    let mutable kept = 0
    for i in 0 .. sorted.Length - 1 do
      let struct (key, _) = sorted[i]
      let isLastOfRun =
        i = sorted.Length - 1
        || (let struct (next, _) = sorted[i + 1] in
            DictTreeOps.compareKeys key next <> 0)
      if isLastOfRun then
        sorted[kept] <- sorted[i]
        kept <- kept + 1
    if kept = sorted.Length then sorted else Array.sub sorted 0 kept

  /// From entries in any order. A key given twice keeps the LAST value, as repeated
  /// `add`s would.
  let ofList (entries : List<Dval * Dval>) : DictMap =
    let arr = entries |> List.map (fun (k, v) -> struct (k, v)) |> Array.ofList
    let keyAt i =
      let struct (k, _) = arr[i]
      k
    // Both sorts are stable (of two equal keys the later stays later), so the last of
    // each run of equal keys is the one to keep. Past `smallLimit`: built in one pass if
    // the entries are already in key order, as a decoded dict's are, and otherwise sorted
    // by key and then position first. Up to it: an insertion sort, which allocates nothing.
    if arr.Length > smallLimit then
      let mutable sorted = true
      let mutable i = 1
      while sorted && i < arr.Length do
        sorted <- DictTreeOps.compareKeys (keyAt (i - 1)) (keyAt i) < 0
        i <- i + 1
      if sorted then
        ofSorted arr
      else
        let order = Array.init arr.Length (fun i -> i)
        System.Array.Sort(
          order,
          System.Comparison(fun a b ->
            let c = DictTreeOps.compareKeys (keyAt a) (keyAt b)
            if c <> 0 then c else compare a b)
        )
        order |> Array.map (fun i -> arr[i]) |> lastOfEachKey |> ofSorted
    else
      for i in 1 .. arr.Length - 1 do
        let item = arr[i]
        let struct (key, _) = item
        let mutable j = i - 1
        while j >= 0
              && (let struct (k, _) = arr[j] in DictTreeOps.compareKeys k key > 0) do
          arr[j + 1] <- arr[j]
          j <- j - 1
        arr[j + 1] <- item
      Small(lastOfEachKey arr)

  let fold (f : 'acc -> Dval -> Dval -> 'acc) (state : 'acc) (d : DictMap) : 'acc =
    match d with
    | Small entries ->
      Array.fold (fun acc (struct (k, v)) -> f acc k v) state entries
    | Large root -> DictTreeOps.fold f state root

  let foldBack
    (f : Dval -> Dval -> 'acc -> 'acc)
    (d : DictMap)
    (state : 'acc)
    : 'acc =
    match d with
    | Small entries ->
      Array.foldBack (fun (struct (k, v)) acc -> f k v acc) entries state
    | Large root -> DictTreeOps.foldBack f root state

  let iter (f : Dval -> Dval -> unit) (d : DictMap) : unit =
    fold (fun () k v -> f k v) () d

  let forall (f : Dval -> Dval -> bool) (d : DictMap) : bool =
    match d with
    | Small entries -> Array.forall (fun (struct (k, v)) -> f k v) entries
    | Large root -> DictTreeOps.forall f root

  let exists (f : Dval -> Dval -> bool) (d : DictMap) : bool =
    not (forall (fun k v -> not (f k v)) d)

  /// The values changed, the keys kept.
  let map (f : Dval -> Dval) (d : DictMap) : DictMap =
    match d with
    | Small entries ->
      Small(Array.map (fun (struct (k, v)) -> struct (k, f v)) entries)
    | Large root -> Large(DictTreeOps.map f root)

  let toList (d : DictMap) : List<Dval * Dval> =
    foldBack (fun k v acc -> (k, v) :: acc) d []

  let keys (d : DictMap) : List<Dval> = foldBack (fun k _ acc -> k :: acc) d []

  let values (d : DictMap) : List<Dval> = foldBack (fun _ v acc -> v :: acc) d []


/// Building and reading a record's fields (`RecordFields`), keeping them sorted by name.
module RecordFields =
  let empty : RecordFields = RecordFields [||]

  /// Moves `entries[i]` in among `entries[0..i-1]`, which are sorted by name, so that
  /// `entries[0..i]` are. If its name is already there, returns false and moves nothing.
  /// An insertion sort one step at a time: a record's fields are few, and arrive in
  /// source order, which is usually close to sorted already.
  let insertSorted (entries : (struct (string * Dval))[]) (i : int) : bool =
    let item = entries[i]
    let struct (name, _) = item
    let mutable at = i
    let mutable duplicate = false
    let mutable searching = true
    while searching && at > 0 do
      let struct (n, _) = entries[at - 1]
      let c = System.String.CompareOrdinal(n, name)
      if c > 0 then
        at <- at - 1
      else
        duplicate <- c = 0
        searching <- false
    if not duplicate && at < i then
      Array.blit entries at entries (at + 1) (i - at)
      entries[at] <- item
    not duplicate

  /// From fields in any order, sorting `entries` in place, so the caller hands over an array it
  /// will not use again. A name given twice keeps the LAST value, as repeated `Map.add`s would.
  let ofArray (entries : (struct (string * Dval))[]) : RecordFields =
    let nameAt (i : int) : string =
      let struct (n, _) = entries[i]
      n
    // A stable insertion sort: of two equal names the later stays later.
    for i in 1 .. entries.Length - 1 do
      let item = entries[i]
      let struct (name, _) = item
      let mutable j = i - 1
      while j >= 0 && System.String.CompareOrdinal(nameAt j, name) > 0 do
        entries[j + 1] <- entries[j]
        j <- j - 1
      entries[j + 1] <- item
    let mutable kept = 0
    for i in 0 .. entries.Length - 1 do
      if i = entries.Length - 1 || nameAt i <> nameAt (i + 1) then
        entries[kept] <- entries[i]
        kept <- kept + 1
    RecordFields(if kept = entries.Length then entries else Array.sub entries 0 kept)

  let ofList (fields : List<string * Dval>) : RecordFields =
    fields |> List.map (fun (n, v) -> struct (n, v)) |> Array.ofList |> ofArray

  let count (fields : RecordFields) : int = fields.Entries.Length

  let tryFind (name : string) (fields : RecordFields) : Option<Dval> =
    let i = RecordFields.indexOf fields.Entries name
    if i >= 0 then
      let struct (_, v) = fields.Entries[i]
      Some v
    else
      None

  /// `value` written into `entries` in place if `name` is there; otherwise a new array
  /// with it inserted.
  let set
    (name : string)
    (value : Dval)
    (entries : (struct (string * Dval))[])
    : (struct (string * Dval))[] =
    let i = RecordFields.indexOf entries name
    if i >= 0 then
      entries[i] <- struct (name, value)
      entries
    else
      let at = ~~~i
      let copy = Array.zeroCreate (entries.Length + 1)
      Array.blit entries 0 copy 0 at
      copy[at] <- struct (name, value)
      Array.blit entries at copy (at + 1) (entries.Length - at)
      copy

  /// Replaces the value if `name` is already there, as `Map.add` does.
  let add (name : string) (value : Dval) (fields : RecordFields) : RecordFields =
    RecordFields(set name value (Array.copy fields.Entries))

  let fold
    (f : 'acc -> string -> Dval -> 'acc)
    (state : 'acc)
    (fields : RecordFields)
    =
    Array.fold (fun acc (struct (n, v)) -> f acc n v) state fields.Entries

  let iter (f : string -> Dval -> unit) (fields : RecordFields) : unit =
    Array.iter (fun (struct (n, v)) -> f n v) fields.Entries

  let forall (f : Dval -> bool) (fields : RecordFields) : bool =
    Array.forall (fun (struct (_, v)) -> f v) fields.Entries

  let exists (f : Dval -> bool) (fields : RecordFields) : bool =
    Array.exists (fun (struct (_, v)) -> f v) fields.Entries

  /// The values changed, the names kept.
  let map (f : Dval -> Dval) (fields : RecordFields) : RecordFields =
    RecordFields(
      fields.Entries |> Array.map (fun (struct (n, v)) -> struct (n, f v))
    )

  let toList (fields : RecordFields) : List<string * Dval> =
    Array.foldBack (fun (struct (n, v)) acc -> (n, v) :: acc) fields.Entries []

  let values (fields : RecordFields) : List<Dval> =
    Array.foldBack (fun (struct (_, v)) acc -> v :: acc) fields.Entries []


/// Parse a field name as a 1-based tuple index; reject "0", "01" and non-digits.
let tupleIndexOfFieldName (fieldName : string) : Option<int> =
  if
    fieldName.Length > 0
    && fieldName.Length <= 9
    && fieldName[0] <> '0'
    && Seq.forall (fun c -> c >= '0' && c <= '9') fieldName
  then
    Some(int fieldName)
  else
    None


module RuntimeError =
  module TypeChecking =
    type TypeCheckPathPart =
      | ListType

      | DictKeyType
      | DictValueType

      | TupleLength of expected : int * actual : int
      | TupleAtIndex of int

      | TypeArgLength of
        typeName : FQTypeName.FQTypeName *
        expected : int *
        actual : int
      | TypeArg of
        typeName : FQTypeName.FQTypeName *
        typeArgIndex : int *
        typeArgCount : int


    type ReverseTypeCheckPath = List<TypeCheckPathPart>


  module Bools =
    type Error =
      | AndOnlySupportsBooleans of gotLeft : ValueType * gotRight : ValueType
      | OrOnlySupportsBooleans of gotRight : ValueType * gotLeft : ValueType
      | ConditionRequiresBool of actualValueType : ValueType * actualValue : Dval

  module BigInts =
    /// What was out of range. Dark words the message.
    type OutOfRangeKind =
      | FloatHasNoInteger
      | FloatOutsideInt64 of min : int64 * max : int64
      | ShiftCount of max : int64
      | Exponent of max : int64
      | RepeatCount of max : int64
      | DateTime
      | Port of min : int64 * max : int64
      | NegativeMaxBodyBytes
      | Int64ToInt32 of min : int64 * max : int64
      | BigIntToInt64 of min : int64 * max : int64
      | BigIntToInt32 of min : int64 * max : int64

    type Error =
      | DivideByZeroError
      | OutOfRange of kind : OutOfRangeKind * value : Dval
      | NegativeExponent
      | ZeroModulus

  module Strings =
    type Error = NonStringInInterpolation of vt : ValueType * dv : Dval


  module Lists =
    type Error =
      | TriedToAddMismatchedData of
        index : int64 *
        expectedType : ValueType *
        actualType : ValueType *
        actualValue : Dval
      /// A sort met a value with no order: Bytes, a function or a stream.
      | CannotSort of value : Dval

  module Dicts =
    type Error =
      | TriedToAddMismatchedData of
        key : Dval *
        expectedType : ValueType *
        actualType : ValueType *
        actualValue : Dval

      | UnsupportedKeyType of keyType : ValueType * key : Dval

      /// A key that is or holds a NaN. NaN is not equal to itself, so no lookup
      /// could find it.
      | NaNKey of key : Dval

      | MismatchedKeyType of
        expectedType : ValueType *
        actualType : ValueType *
        actualKey : Dval


  module Lets =
    type Error =
      /// Could not decompose `{someFn dval}` with pattern `{someFn pat}` in `let` expression
      | PatternDoesNotMatch of dval : Dval * pat : LetPattern

  module Matches =
    type Error =
      /// Could not find matching case for the given value
      | MatchUnmatched of unmatchedValue : Dval

  module Enums =
    type Error =
      | ConstructionWrongNumberOfFields of
        typeName : FQTypeName.FQTypeName *
        caseName : string *
        expectedFieldCount : int *
        actualFieldCount : int

      | ConstructionCaseNotFound of
        typeName : FQTypeName.FQTypeName *
        caseName : string

      // `declaredType` is the field's type as written in the type declaration,
      // or None where the constructor is builtin and nothing was written. It
      // supplies names only; `expectedType` remains the authority on shape. See
      // the note on `FnParameterNotExpectedType` for why both are needed.
      | ConstructionFieldOfWrongType of
        caseName : string *
        fieldIndex : int *
        declaredType : Option<TypeReference> *
        expectedType : ValueType *
        actualType : ValueType *
        actualValue : Dval


  module Records =
    // CLEANUP _maybe_ "Record must have at least one field" (Q: for defs, or instances?)
    // I'm not totally convinced, though - `type WIP = {}` seems useful.
    // Later note -- this^ should be in some separate error tree for _dev-time_ errors

    type Error =
      // -- Creation --
      | CreationTypeNotRecord of name : FQTypeName.FQTypeName
      | CreationEmptyKey // I'm not quite sure how this can be reached(?)
      | CreationMissingField of fieldName : string
      | CreationDuplicateField of fieldName : string
      | CreationFieldNotExpected of fieldName : string
      // `declaredType` is the field's type as written in the type declaration,
      // or None where the constructor is builtin and nothing was written. It
      // supplies names only; `expectedType` remains the authority on shape. See
      // the note on `FnParameterNotExpectedType` for why both are needed.
      | CreationFieldOfWrongType of
        fieldName : string *
        declaredType : Option<TypeReference> *
        expectedType : ValueType *
        actualType : ValueType *
        actualValue : Dval

      // -- Update --
      | UpdateNotRecord of actualType : ValueType
      | UpdateEmptyKey
      | UpdateDuplicateField of fieldName : string
      | UpdateFieldNotExpected of fieldName : string
      // `declaredType` is the field's type as written in the type declaration,
      // or None where the constructor is builtin and nothing was written. It
      // supplies names only; `expectedType` remains the authority on shape. See
      // the note on `FnParameterNotExpectedType` for why both are needed.
      | UpdateFieldOfWrongType of
        fieldName : string *
        declaredType : Option<TypeReference> *
        expectedType : ValueType *
        actualType : ValueType *
        actualValue : Dval

      // -- Field Access --
      | FieldAccessEmptyFieldName
      | FieldAccessFieldNotFound of fieldName : string
      | FieldAccessNotRecord of actualType : ValueType
      /// Invalid or out-of-range tuple index, such as `t.0` or `t.x`.
      | FieldAccessTupleIndexOutOfRange of fieldName : string * tupleLength : int


  /// Errors that occur when trying to apply a function or lambda
  module Applications =
    type Error =
      | ExpectedApplicableButNot of actualTyp : ValueType * actualValue : Dval

      // specific to fns
      | WrongNumberOfTypeArgsForFn of
        fn : FQFnName.FQFnName *
        expected : int *
        actual : int

      | CannotApplyTypeArgsMoreThanOnce

      | TooManyArgsForFn of fn : FQFnName.FQFnName * expected : int * actual : int

      /// Dark has no partial application, so a call must give every argument. A
      /// function waiting for more is written as a lambda.
      | TooFewArgsForFn of fn : FQFnName.FQFnName * expected : int * actual : int

      // `declaredType` is the type reference as written at the declaration, or
      // None where there was nothing written (a raise site with no declaration
      // behind it). `expectedType` stays the authority on shape, because it has
      // been through the type symbol table and so has concrete types where the
      // declaration had variables; `declaredType` supplies only names.
      //
      // Both are needed because a `ValueType` carries content hashes, and one
      // hash can be bound to several names: `Stdlib.BigInt`, `Stdlib.Float64` and
      // `Stdlib.Uuid` all declare `ParseError` as `| BadFormat`, which makes them
      // one type with three names. Choosing between those from the hash alone is
      // a guess, and it guessed wrong often enough to report a `BigInt.parse`
      // failure as a `Uuid.ParseError`. Names are display metadata and never
      // reach the hash, so carrying them costs content addressing nothing.
      | FnParameterNotExpectedType of
        fnName : FQFnName.FQFnName *
        paramIndex : int *
        paramName : string *
        declaredType : Option<TypeReference> *
        expectedType : ValueType *
        actualType : ValueType *
        actualValue : Dval

      | FnResultNotExpectedType of
        fnName : FQFnName.FQFnName *
        declaredType : Option<TypeReference> *
        expectedType : ValueType *
        actualType : ValueType *
        actualValue : Dval

      /// A lambda passed to a fn returned the wrong type. For example, a lambda passed
      /// to `List.filter` returned `2L` instead of a `Bool`.
      | LambdaResultNotExpectedType of
        fnName : FQFnName.FQFnName *
        paramIndex : int *
        paramName : string *
        declaredType : Option<TypeReference> *
        expectedType : ValueType *
        actualType : ValueType *
        actualValue : Dval

      // specific to lambdas
      | CannotApplyTypeArgsToLambda
      | TooManyArgsForLambda of lambdaExprId : id * expected : int * actual : int
      | TooFewArgsForLambda of lambdaExprId : id * expected : int * actual : int
      /// A lambda's instructions are not serialized, so one read back from
      /// storage has nothing to call.
      | LambdaNotAvailable of lambdaExprId : id

      /// A builtin with effects, called where only computing may happen: in a chunk of a spread
      /// list op, or in a function of a read in flight (`Stdlib.__whenReady`), which runs when the
      /// read lands, after the program has moved on.
      | EffectWhereOnlyComputing of fn : FQFnName.FQFnName

  module Statements =
    type Error =
      | FirstExpressionMustBeUnit of
        exprId : id *
        expectedType : ValueType *
        actualType : ValueType *
        actualValue : Dval


  module Unwraps =
    type Error =
      | GotNone
      | GotError of err : Dval
      | NonOptionOrResult of actual : Dval
      | MultipleArgs of args : List<Dval>
      /// `?` received an Option but the function or lambda returns Result, or vice versa.
      | UnwrapContainerMismatch of actual : Dval
      /// `?` received a value that is neither Option nor Result.
      /// Separate from Builtin.unwrap's error so the message identifies `?`.
      | UnwrapOperandNotContainer of actual : Dval

  module Jsons =
    type Error =
      | UnsupportedType of TypeReference
      | CannotSerializeValue of Dval

  module Traits =
    type Error =
      /// No value of type `Trait<self>` is visible on this branch. Raised at fn
      /// entry for a bound, or at the method call when the bound was not declared.
      | MissingImpl of trait_ : FQTraitName.FQTraitName * self : ValueType
      /// More than one impl value for `Trait<self>` is visible; resolve with
      /// `dark constraints` (deprecate one, or pin).
      | DispatchAmbiguous of
        trait_ : FQTraitName.FQTraitName *
        self : ValueType *
        candidates : List<Hash>
      /// `x.m` where `x` has no field `m` and more than one visible trait has a
      /// method `m` with an impl for `x`'s type.
      | MethodAmbiguous of
        method_ : string *
        self : ValueType *
        traits : List<FQTraitName.FQTraitName>
      /// The self type could not be determined: no explicit type args, no binding
      /// in the caller's type table, and the self argument's type is Unknown (or
      /// the method has no self-typed argument).
      | SelfTypeUnknown of trait_ : FQTraitName.FQTraitName * method_ : string
      /// The trait has no method of that name. Only reachable through a hand-built
      /// `TraitMethod`.
      | NoSuchMethod of trait_ : FQTraitName.FQTraitName * method_ : string
      /// The trait itself is not in the package manager.
      | TraitNotFound of trait_ : FQTraitName.FQTraitName

  module CLIs =
    type Error =
      | NoExpressionsToExecute
      | NonIntReturned of actuallyReturned : Dval

  /// What only the CLI itself may do, never code it runs (`canManagePolicies` off).
  module TrustedCommands =
    type Action =
      /// `dark permissions`.
      | PolicyChanges
      /// `dark backups`.
      | StoreBackups
      /// `dark secrets`.
      | Secrets
      /// `dark config set` of a key in `LibDB.Config.personOnly`.
      | PersonOnlySetting of key : string



  /// RuntimeError is the major way of representing errors that occur at runtime.
  /// Most are focused on user errors, such as trying to put an Int64 in a list of Bools.
  /// Some cases represent internal failures, not at the fault of a user.
  ///
  /// These are not to be confused with Results, which should be used
  /// in functions to represent _expected_ cases of failure.
  ///
  /// See `docs/errors.md` for more discussion.
  type Error =
    | Bool of Bools.Error
    | BigInt of BigInts.Error
    /// A Decimal result too large for its 96 bits
    | DecimalOutOfRange
    | String of Strings.Error

    | List of Lists.Error
    | Dict of Dicts.Error

    | Let of Lets.Error
    | VariableNotFound of attemptedVarName : string

    | EqualityCheckOnIncompatibleTypes of left : ValueType * right : ValueType
    | NumericOperationOnIncompatibleTypes of left : ValueType * right : ValueType

    | Match of Matches.Error

    | ParseTimeNameResolution of originalName : List<string> * NameResolutionError

    | TypeNotFound of name : FQTypeName.FQTypeName
    | FnNotFound of name : FQFnName.FQFnName
    | ValueNotFound of name : FQValueName.FQValueName
    /// A value's body failed the first time the value was read.
    | ValueFailed of name : FQValueName.FQValueName * error : Error

    /// Raised when calling a package fn whose hash is currently marked
    /// `Harmful` by a `Deprecate` op. Overridable via `ExecutionState.allowHarmful`
    /// (e.g. `run --allow-harmful`, `eval --allow-harmful`).
    | DeprecatedItemHalted of target : FQFnName.Package

    | Enum of Enums.Error
    | Record of Records.Error

    | Apply of Applications.Error

    /// More than `limit` calls wait to return at once, almost always a recursion with no way out.
    | CallsTooDeep of limit : int64

    | Unwrap of Unwraps.Error

    | Json of Jsons.Error

    | Trait of Traits.Error


    // stuff that isn't _quite _ "core", and maybe should belong elsewhere
    // , once RTEs are (somehow) more extensible

    | CLI of CLIs.Error

    | Statement of Statements.Error

    /// Code asked for something only the trusted CLI command may do.
    | TrustedCommandOnly of action : TrustedCommands.Action


    /// A host operation the active policies refuse: what was asked, how and by which policy it
    /// was refused, and what would allow it. Dark says it.
    | PermissionDenied of
      resource : string *
      reason : Permissions.PolicyDenial *
      layer : Permissions.Layer *
      suggestion : Permissions.Suggestion

    /// Sometimes, very-unexpected things happen. This is a catch-all for those.
    | UncaughtException of msg : string * metadata : List<string * Dval>
    /// Something the person running the program can resolve once told, carrying the sentence that
    /// tells them: an approval names a version the store no longer holds, the policy file cannot be
    /// trusted. Raised as `Exception.StoreConditionException` and turned into this at the boundary,
    /// so it prints as itself rather than as an uncaught exception or an internal error.
    | Condition of message : string


exception RuntimeErrorException of rte : RuntimeError.Error


let raiseRTE (rte : RuntimeError.Error) : 'a = raise (RuntimeErrorException rte)



/// Not: in reverse order
type CallStack = List<ExecutionPoint>

module CallStack =
  let entrypoint (cs : CallStack) : Option<ExecutionPoint> = List.last cs

  let last (cs : CallStack) : Option<ExecutionPoint> = List.head cs


/// Details of a policy denial kept for the CLI's allow-and-retry prompt:
/// the denying layer, attempted resource, and suggested allow rule when one
/// exists.
type PermissionDenialRecord =
  {
    layer : Permissions.Layer
    resource : string
    suggestion : Option<string>
    /// For a process denial, the rule allowing that program with any arguments.
    anyArgsRule : Option<string>
  }

/// Internally in the runtime, we allow throwing RuntimeErrorExceptions. At the
/// boundary, typically in Execution.fs, we will catch the exception, and return
/// this type.
type ExecutionResult = Result<Dval, RuntimeError.Error * CallStack>

/// IncorrectArgs should never happen, as all functions are type-checked before
/// calling. If it does happen, it means that the type parameters in the Fn structure
/// do not match the args expected in the Builtin function definition.
let incorrectArgs () = Exception.raiseInternal "IncorrectArgs" []




// Used to mark whether a function/type has been deprecated, and if so,
// details about possible replacements/alternatives, and reasoning
type Deprecation<'name> =
  | NotDeprecated

  // The exact same thing is available under a new, preferred name
  | RenamedTo of 'name

  /// This has been deprecated and has a replacement we can suggest
  | ReplacedBy of 'name

  /// This has been deprecated and not replaced, provide a message for the user
  | DeprecatedBecause of reason : string


module TypeDeclaration =
  type RecordField = { name : string; typ : TypeReference }

  type EnumCase = { name : string; fields : List<TypeReference> }

  type Definition =
    | Alias of TypeReference
    | Record of NEList<RecordField>
    | Enum of NEList<EnumCase>

  type T = { typeParams : List<string>; definition : Definition }



/// One shared `ValueType.Known` wrapper per scalar type.
///
/// The `KT*` cases are nullary, so F# already shares those; it is the `Known` around them that would
/// otherwise be rebuilt. Two places convert to a ValueType on every call -- `Dval.toValueType` from a value, and
/// `TypeReference.toVT` from a declaration -- and between them they run several times per argument
/// per function call. They now hand back the same objects, which also means the identity check at
/// the top of `ValueType.merge` fires between a value's type and its declared type.
module KnownVT =
  let unit : ValueType = ValueType.Known KTUnit
  let bool : ValueType = ValueType.Known KTBool
  let int8 : ValueType = ValueType.Known KTInt8
  let uint8 : ValueType = ValueType.Known KTUInt8
  let int16 : ValueType = ValueType.Known KTInt16
  let uint16 : ValueType = ValueType.Known KTUInt16
  let int32 : ValueType = ValueType.Known KTInt32
  let uint32 : ValueType = ValueType.Known KTUInt32
  let int64 : ValueType = ValueType.Known KTInt64
  let uint64 : ValueType = ValueType.Known KTUInt64
  let int128 : ValueType = ValueType.Known KTInt128
  let uint128 : ValueType = ValueType.Known KTUInt128
  let bigInt : ValueType = ValueType.Known KTBigInt
  let float : ValueType = ValueType.Known KTFloat64
  let float32 : ValueType = ValueType.Known KTFloat32
  let decimal : ValueType = ValueType.Known KTDecimal
  let char : ValueType = ValueType.Known KTChar
  let string : ValueType = ValueType.Known KTString
  let dateTime : ValueType = ValueType.Known KTDateTime
  let uuid : ValueType = ValueType.Known KTUuid
  let bytes : ValueType = ValueType.Known KTBytes


// Functions for working with Dark runtime values
module Dval =
  // Interned scalars. A Dval is immutable and compared structurally, so nothing can tell a shared
  // instance from a fresh one, and the values a program actually computes cluster hard at the small
  // end: loop counters, indices, lengths, flags.
  //
  // `DBigInt` is the expensive one: `DarkBigInt` is a struct DU whose `Infinite` case carries a `bigint`,
  // so a `DBigInt` object is 56 bytes whether the number needs them or not. `DBool` is only 24 bytes,
  // but there are exactly two in the universe, so caching them is free.
  //
  // The tables are built once at startup and never written after.
  let dTrue : Dval = DBool true
  let dFalse : Dval = DBool false
  let inline bool (b : bool) : Dval = if b then dTrue else dFalse

  [<Literal>]
  let private smallLo = -128L

  [<Literal>]
  let private smallHi = 1023L

  let private smallBigInts : Dval[] =
    Array.init (int (smallHi - smallLo) + 1) (fun i ->
      DBigInt(DarkBigInt.Finite(int64 i + smallLo)))

  let private smallInt64s : Dval[] =
    Array.init (int (smallHi - smallLo) + 1) (fun i -> DInt64(int64 i + smallLo))

  /// `DBigInt`, sharing one instance for the small values.
  let dbigint (di : DarkBigInt) : Dval =
    match di with
    | DarkBigInt.Finite i when i >= smallLo && i <= smallHi ->
      smallBigInts[int (i - smallLo)]
    | _ -> DBigInt di

  /// `DInt64`, sharing one instance for the small values.
  let dint64 (i : int64) : Dval =
    if i >= smallLo && i <= smallHi then
      smallInt64s[int (i - smallLo)]
    else
      DInt64 i

  let private int8s : Dval[] = Array.init 256 (fun i -> DInt8(int8 (i - 128)))
  let private uint8s : Dval[] = Array.init 256 (fun i -> DUInt8(uint8 i))
  let private asciiChars : Dval[] = Array.init 128 (fun i -> DChar(string (char i)))

  /// `DInt8`, one instance per value.
  let dint8 (i : int8) : Dval = int8s[int i + 128]

  /// `DUInt8`, one instance per value.
  let duint8 (b : uint8) : Dval = uint8s[int b]

  /// `DChar`, sharing one instance for each ASCII character.
  let dchar (c : string) : Dval =
    if c.Length = 1 && c[0] < char 128 then asciiChars[int c[0]] else DChar c

  /// Constructs a `BigInt` Dval from a bigint, normalizing through `DarkBigInt`.
  let bigInt (b : bigint) : Dval = dbigint (DarkBigInt.ofBigInt b)

  /// The numeric value of a `BigInt` Dval as a bigint.
  let asBigInt (dv : Dval) : bigint =
    match dv with
    | DBigInt i -> DarkBigInt.toBigInt i
    | _ -> Exception.raiseInternal "asBigInt called on a non-BigInt Dval" []


  // `ValueType.Known KTBool` and friends are constants, but the `Known` wrapper was
  // allocated fresh on every call. `toValueType` runs at least twice per argument per
  // function call -- once for inference, once for the parameter type check -- so these were
  // among the most frequently allocated objects in the interpreter. Nullary DU cases like
  // `KTBool` are already singletons; only the wrapper was being rebuilt.
  let private vtUnit = KnownVT.unit
  let private vtBool = KnownVT.bool
  let private vtInt8 = KnownVT.int8
  let private vtUInt8 = KnownVT.uint8
  let private vtInt16 = KnownVT.int16
  let private vtUInt16 = KnownVT.uint16
  let private vtInt32 = KnownVT.int32
  let private vtUInt32 = KnownVT.uint32
  let private vtInt64 = KnownVT.int64
  let private vtUInt64 = KnownVT.uint64
  let private vtInt128 = KnownVT.int128
  let private vtUInt128 = KnownVT.uint128
  let private vtBigInt = KnownVT.bigInt
  let private vtFloat64 = KnownVT.float
  let private vtFloat32 = KnownVT.float32
  let private vtDecimal = KnownVT.decimal
  let private vtChar = KnownVT.char
  let private vtString = KnownVT.string
  let private vtDateTime = KnownVT.dateTime
  let private vtUuid = KnownVT.uuid

  // The scalar cases above hand back a shared wrapper. The container cases cannot, because their
  // ValueType depends on the element type: `Known(KTList t)` is two objects, and `toValueType` runs
  // at least three times per package call (argument inference, the parameter check, the return
  // check).
  //
  // Memoized on the element type's *identity*, not its structure. That's what makes the lookup cheap,
  // and it's enough: a list carries one `ValueType` object for its whole life, and the scalar element
  // types are the shared wrappers above, so the same instance comes back round every time.
  //
  // `ConditionalWeakTable` rather than a dictionary so a ValueType built from user data doesn't pin
  // itself for the life of the process, and because it's thread-safe -- tests run VMs in parallel.
  type private Cache<'k, 'v when 'k : not struct and 'v : not struct> =
    System.Runtime.CompilerServices.ConditionalWeakTable<'k, 'v>

  let private listVTs = Cache<ValueType, ValueType>()

  let private dictVTs = Cache<ValueType, Cache<ValueType, ValueType>>()

  let private customVTs = Cache<FQTypeName.FQTypeName, ValueType>()

  /// A lambda's type by its arity: a fn of that many unknown parameters.
  let private lambdaVT (arity : int) : ValueType =
    KTFn(
      { head = ValueType.Unknown
        tail = List.replicate (arity - 1) ValueType.Unknown },
      ValueType.Unknown
    )
    |> ValueType.Known

  // built once: a lambda is checked against a parameter type each time it's passed
  let private lambdaVTs : ValueType[] = Array.init 8 (fun i -> lambdaVT (i + 1))

  let rec toValueType (dv : Dval) : ValueType =
    match dv with
    | DUnit -> vtUnit

    | DBool _ -> vtBool

    | DInt8 _ -> vtInt8
    | DUInt8 _ -> vtUInt8
    | DInt16 _ -> vtInt16
    | DUInt16 _ -> vtUInt16
    | DInt32 _ -> vtInt32
    | DUInt32 _ -> vtUInt32
    | DInt64 _ -> vtInt64
    | DUInt64 _ -> vtUInt64
    | DInt128 _ -> vtInt128
    | DUInt128 _ -> vtUInt128
    | DBigInt _ -> vtBigInt
    | DFloat64 _ -> vtFloat64
    | DFloat32 _ -> vtFloat32
    | DDecimal _ -> vtDecimal
    | DChar _ -> vtChar
    | DStr _ -> vtString
    | DDateTime _ -> vtDateTime
    | DUuid _ -> vtUuid

    | DList(t, _) ->
      match Lookup.tryFindV t listVTs with
      | ValueSome hit -> hit
      | ValueNone ->
        let vt = ValueType.Known(KTList t)
        listVTs.AddOrUpdate(t, vt)
        vt

    | DDict(kt, vt, _) ->
      let byValue =
        match Lookup.tryFindV kt dictVTs with
        | ValueSome byValue -> byValue
        | ValueNone ->
          let byValue = Cache<ValueType, ValueType>()
          dictVTs.AddOrUpdate(kt, byValue)
          byValue
      match Lookup.tryFindV vt byValue with
      | ValueSome hit -> hit
      | ValueNone ->
        let result = ValueType.Known(KTDict(kt, vt))
        byValue.AddOrUpdate(vt, result)
        result
    | DTuple(first, second, theRest) ->
      System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
      ValueType.Known(
        KTTuple(toValueType first, toValueType second, List.map toValueType theRest)
      )

    // Only the un-parameterised case is memoized: with type args the key would have to be the whole
    // (name, args) shape, and structural hashing of that costs more than the two objects it saves.
    | DRecord(_, typeName, typeArgs, _) ->
      if List.isEmpty typeArgs then
        match Lookup.tryFindV typeName customVTs with
        | ValueSome hit -> hit
        | ValueNone ->
          let vt = KTCustomType(typeName, []) |> ValueType.Known
          customVTs.AddOrUpdate(typeName, vt)
          vt
      else
        KTCustomType(typeName, typeArgs) |> ValueType.Known

    | DEnum(_, typeName, typeArgs, _, _) ->
      if List.isEmpty typeArgs then
        match Lookup.tryFindV typeName customVTs with
        | ValueSome hit -> hit
        | ValueNone ->
          let vt = KTCustomType(typeName, []) |> ValueType.Known
          customVTs.AddOrUpdate(typeName, vt)
          vt
      else
        KTCustomType(typeName, typeArgs) |> ValueType.Known

    | DApplicable applicable ->
      match applicable with
      | AppLambda lambda ->
        match lambda.impl with
        | HasCode impl ->
          match impl.patterns with
          | [] -> ValueType.Unknown
          | patterns ->
            let arity = List.length patterns
            if arity <= lambdaVTs.Length then
              lambdaVTs[arity - 1]
            else
              lambdaVT arity
        // a lambda read back from storage has no code, so no arity either
        | NoCode -> ValueType.Unknown

      // its arity is in the fn's signature, which isn't reachable from here
      | AppNamedFn _named -> ValueType.Unknown

    | DBytes _ -> ValueType.Known KTBytes

    | DStream impl -> ValueType.Known(KTStream(StreamImpl.elemType impl))

    | DSecret _ -> ValueType.Known KTSecret

    // Not known until the read lands: `Promise<t>` unifies with `t` by being unknown, which is
    // the only way the runtime checker ever meets one (a package fn returning a read it did not
    // inspect; every argument and every stored value is forced first).
    | DPromise _ -> ValueType.Unknown

  /// Whether `toValueType dv` is `vt`, without building it: for a tuple, or a record or enum with
  /// type arguments, that is a new `ValueType` every time.
  let rec hasValueType (vt : ValueType) (dv : Dval) : bool =
    match dv with
    | DTuple(first, second, theRest) ->
      System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
      match vt with
      | ValueType.Known(KTTuple(vFirst, vSecond, vRest)) ->
        hasValueType vFirst first
        && hasValueType vSecond second
        && hasValueTypes vRest theRest
      | _ -> false
    | DRecord(_, typeName, typeArgs, _)
    | DEnum(_, typeName, typeArgs, _, _) ->
      match vt with
      | ValueType.Known(KTCustomType(name, args)) ->
        name = typeName && args = typeArgs
      | _ -> false
    | DList(elem, _) ->
      match vt with
      | ValueType.Known(KTList vElem) -> vElem = elem
      | _ -> false
    | DDict(key, value, _) ->
      match vt with
      | ValueType.Known(KTDict(vKey, vValue)) -> vKey = key && vValue = value
      | _ -> false
    | DBytes _ ->
      match vt with
      | ValueType.Known KTBytes -> true
      | _ -> false
    | _ ->
      // A primitive's type is one shared object, and so usually is what it's checked against.
      let t = toValueType dv
      System.Object.ReferenceEquals(t, vt) || t = vt

  and private hasValueTypes (vts : List<ValueType>) (dvs : List<Dval>) : bool =
    match vts with
    | [] -> List.isEmpty dvs
    | vt :: vtRest ->
      match dvs with
      | dv :: dvRest -> hasValueType vt dv && hasValueTypes vtRest dvRest
      | [] -> false


  /// A key must mean what `==` means. Bytes compare by content, so they are keys;
  /// the reflected `Dval` holds Bytes and is itself a key type. See docs/bytes.md.
  /// A NaN is not equal to itself, so it is not a key, nor is a value holding one.
  let rec isUsableDictKey (dv : Dval) : bool =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match dv with
    | DApplicable _
    | DStream _
    | DPromise _ -> false

    | DFloat64 f -> not (System.Double.IsNaN f)
    | DFloat32 f -> not (System.Single.IsNaN f)

    | DList(_, items) -> not (DvalList.exists (isUsableDictKey >> not) items)
    | DTuple(a, b, rest) ->
      isUsableDictKey a && isUsableDictKey b && List.forall isUsableDictKey rest
    | DDict(_, _, entries) ->
      entries |> DictMap.forall (fun k v -> isUsableDictKey k && isUsableDictKey v)
    | DRecord(_, _, _, fields) -> fields |> RecordFields.forall isUsableDictKey
    | DEnum(_, _, _, _, fields) -> List.forall isUsableDictKey fields

    | DUnit
    | DBool _
    | DInt8 _
    | DUInt8 _
    | DInt16 _
    | DUInt16 _
    | DInt32 _
    | DUInt32 _
    | DInt64 _
    | DUInt64 _
    | DInt128 _
    | DUInt128 _
    | DBigInt _
    | DDecimal _
    | DChar _
    | DStr _
    | DDateTime _
    | DUuid _
    | DBytes _
    | DSecret _ -> true

  /// Whether <param dv> is or holds a NaN, looking where a key comparison would.
  let rec private holdsNaN (dv : Dval) : bool =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match dv with
    | DFloat64 f -> System.Double.IsNaN f
    | DFloat32 f -> System.Single.IsNaN f
    | DList(_, items) -> DvalList.exists holdsNaN items
    | DTuple(a, b, rest) -> holdsNaN a || holdsNaN b || List.exists holdsNaN rest
    | DDict(_, _, entries) ->
      entries |> DictMap.exists (fun k v -> holdsNaN k || holdsNaN v)
    | DRecord(_, _, _, fields) -> fields |> RecordFields.exists holdsNaN
    | DEnum(_, _, _, _, fields) -> List.exists holdsNaN fields
    | _ -> false

  let assertUsableDictKey (key : Dval) : unit =
    if not (isUsableDictKey key) then
      let error =
        if holdsNaN key then
          RuntimeError.Dicts.NaNKey key
        else
          RuntimeError.Dicts.UnsupportedKeyType(toValueType key, key)
      RuntimeError.Error.Dict error |> raiseRTE


  /// Generic Dval-rewriting walker. At each node, asks `f`:
  ///   - `Some dv'` → substitute, do not recurse further into the original
  ///   - `None`     → recurse into containers and rebuild
  ///
  /// Recurses into DList/DTuple/DDict/DRecord/DEnum and into
  /// DApplicable closures (closed registers + a receiver call's bound receiver).
  /// The closure recursion is required for persistence boundaries —
  /// a lambda capturing an ephemeral blob or a stream must have its
  /// environment rewritten alongside the rest of the value graph.
  ///
  /// Callers that only want to rewrite specific leaf shapes return
  /// `None` everywhere else; the walker handles the structural
  /// recursion and container rebuilds.
  ///
  /// Preserves structural sharing: when `f` returns `None` for every
  /// reachable leaf, every container returns its original reference
  /// (compared with `obj.ReferenceEquals`) rather than reconstructing.
  /// Map containers in particular avoid the O(N log N) `Map.ofList`
  /// rebuild path.
  ///
  /// Dict keys whose type is a known scalar (a String or Int64 key, say) are
  /// not passed to `f`: such a key holds nothing to rewrite, and every caller
  /// rewrites only Bytes, streams or functions.
  let rewriteWith (f : Dval -> Dval option) (dv : Dval) : Dval =
    let inline same (a : obj) (b : obj) = obj.ReferenceEquals(a, b)

    let rec go (dv : Dval) : Dval =
      System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
      let substituted = f dv
      match substituted with
      | Some dv' -> dv'
      | None ->
        match dv with
        // A read that has landed is its value, rewritten like any other. One still in
        // flight has nothing to rewrite yet.
        | DPromise p when p.Task.IsCompletedSuccessfully -> go p.Task.Result
        | DUnit
        | DBool _
        | DInt8 _
        | DUInt8 _
        | DInt16 _
        | DUInt16 _
        | DInt32 _
        | DUInt32 _
        | DInt64 _
        | DUInt64 _
        | DInt128 _
        | DUInt128 _
        | DBigInt _
        | DFloat64 _
        | DFloat32 _
        | DDecimal _
        | DChar _
        | DStr _
        | DDateTime _
        | DUuid _
        | DStream _
        | DPromise _
        | DBytes _
        | DSecret _ -> dv

        | DList(vt, items) ->
          let items = DvalList.toList items
          let items' = walkItems items
          (if same items' items then dv else DList(vt, Items(items')))

        | DTuple(a, b, rest) ->
          let a' = go a
          let b' = go b
          let rest' = walkItems rest
          if same a' a && same b' b && same rest' rest then
            dv
          else
            DTuple(a', b', rest')

        | DDict(kt, vt, entries) ->
          let entries' = walkDictEntries kt entries
          (if same entries' entries then dv else DDict(kt, vt, entries'))

        | DRecord(src, rt, typeArgs, fields) ->
          let entries = walkFields fields.Entries
          if same entries fields.Entries then
            dv
          else
            DRecord(src, rt, typeArgs, RecordFields entries)

        | DEnum(src, rt, typeArgs, caseName, fields) ->
          let fields' = walkItems fields
          if same fields' fields then
            dv
          else
            DEnum(src, rt, typeArgs, caseName, fields')

        | DApplicable(AppLambda lambda) ->
          let cr' = walkRegisters lambda.closedRegisters
          if same cr' lambda.closedRegisters then
            dv
          else
            DApplicable(AppLambda { lambda with closedRegisters = cr' })

        | DApplicable(AppNamedFn namedFn) ->
          let args' = walkItems namedFn.argsSoFar
          if same args' namedFn.argsSoFar then
            dv
          else
            DApplicable(AppNamedFn { namedFn with argsSoFar = args' })

    /// Walk a `List<Dval>` element by element; return the original list
    /// reference if every child walked to itself, else build a new list
    /// with the walked results.
    and walkItems (xs : List<Dval>) : List<Dval> =
      match xs with
      | [] -> xs
      | _ ->
        let arr = List.toArray xs
        let mutable changed = false
        for i in 0 .. arr.Length - 1 do
          let y = go arr[i]
          if not (same y arr[i]) then
            changed <- true
            arr[i] <- y
        (if changed then List.ofArray arr else xs)

    /// Walk a `List<Register * Dval>` (lambda closed registers); only
    /// the Dval can change.
    and walkRegisters
      (rs : (struct (Register * Dval))[])
      : (struct (Register * Dval))[] =
      if rs.Length = 0 then
        rs
      else
        // Copied only once something changes, so an unchanged closure keeps its own array.
        let mutable copy : (struct (Register * Dval))[] = null
        for i in 0 .. rs.Length - 1 do
          let struct (r, v) = rs[i]
          let v' = go v
          if not (same v' v) then
            if isNull copy then copy <- Array.copy rs
            copy[i] <- struct (r, v')
        (if isNull copy then rs else copy)

    /// Walk a record's fields; the original array when nothing changes, otherwise a
    /// copy with the changed values replaced.
    and walkFields
      (entries : (struct (string * Dval))[])
      : (struct (string * Dval))[] =
      let mutable copy : (struct (string * Dval))[] = null
      for i in 0 .. entries.Length - 1 do
        let struct (n, v) = entries[i]
        let v' = go v
        if not (same v' v) then
          if isNull copy then copy <- Array.copy entries
          copy[i] <- struct (n, v')
      (if isNull copy then entries else copy)

    and walkDictEntries (kt : ValueType) (m : DictMap) : DictMap =
      let scalarKeys =
        match kt with
        | ValueType.Unknown -> false
        | ValueType.Known known ->
          match known with
          | KTUnit
          | KTBool
          | KTInt8
          | KTUInt8
          | KTInt16
          | KTUInt16
          | KTInt32
          | KTUInt32
          | KTInt64
          | KTUInt64
          | KTInt128
          | KTUInt128
          | KTBigInt
          | KTFloat64
          | KTFloat32
          | KTDecimal
          | KTChar
          | KTString
          | KTUuid
          | KTDateTime -> true
          | _ -> false
      // Copied only once something changes, so an unchanged dict keeps its own entries.
      let entries = m.Entries
      let mutable copy : (struct (Dval * Dval))[] = null
      for i in 0 .. entries.Length - 1 do
        let struct (k, v) = entries[i]
        let k' = if scalarKeys then (k) else go k
        let v' = go v
        if not (same k' k && same v' v) then
          if isNull copy then copy <- Array.copy entries
          copy[i] <- struct (k', v')
      // A rewritten key (ephemeral Bytes promoted to persistent) equals the key it
      // replaces, so the order holds; rebuilding keeps the new key object either way.
      if isNull copy then
        m
      else
        copy
        |> Array.map (fun (struct (k, v)) -> (k, v))
        |> List.ofArray
        |> DictMap.ofList

    go dv



// ------------
// Package-Space
// ------------
module PackageType =
  type PackageType = { hash : Hash; declaration : TypeDeclaration.T }

module PackageValue =
  /// `isInert` is `Dval.isInertData body`, worked out once when the value is made, so a read
  /// need not walk the body to find out. Make one with `Dval.packageValue`, which sets it.
  type PackageValue = { hash : Hash; body : Dval; isInert : bool }

module PackageFn =
  type Parameter = { name : string; typ : TypeReference }

  type PackageFn =
    {
      hash : Hash
      typeParams : List<string>
      parameters : NEList<Parameter>
      returnType : TypeReference

      /// `'a: Show + Compare`; see `ProgramTypes.PackageFn.bounds`. Checked at entry.
      bounds : List<Bound>

      // CLEANUP consider renaming - just `instructions` maybe?
      body : Instructions

      /// Which instruction produced which expression's value. Stored in its own column, and
      /// LAZY, because running the code never needs it and reading the code always does. Forced
      /// only where a value is actually being collected, so an ordinary run does not pay to
      /// deserialize a table nothing will read.
      symbols : Lazy<DebugSymbols>
    }


/// Pulling the symbol table out of the instruction stream.
///
/// The compiler emits a `TraceExpr` after every call and every infix, carrying the expression id
/// and the register its value landed in. That is the mapping a reader needs, in the one place it
/// does not belong: welded into the code, carried by every run whether or not anything is
/// watching.
///
/// This is the single seam where it comes out, and every path that turns an expression into
/// something runnable goes through it. The instructions go one way, the table the other, and the
/// indices in the table are indices into the list AFTER the opcodes are removed, so the
/// interpreter looks up by program counter with no arithmetic.
///
/// After this runs, no `TraceExpr` survives: it is a marker the compiler leaves for this
/// function to collect, not an instruction anything executes.
module DebugSymbols =
  let empty : DebugSymbols = { exprAt = Map.empty; lambdas = Map.empty }

  /// The empty table, as one shared value.
  ///
  /// Shared on purpose. `Lazy` has no structural equality, so two `lazy` expressions computing
  /// the same thing are never equal to each other, and a record holding one compares by
  /// identity. Everything that means "no symbols here" uses this, so those records compare
  /// equal -- which is what a serialization roundtrip test asks.
  let emptyLazy : Lazy<DebugSymbols> = lazy empty

  /// Take the markers out of one instruction list, and say what they said.
  ///
  /// Removing instructions moves every instruction after them, and jumps are RELATIVE, so every
  /// jump that spans a removed marker has to be rewritten or it lands somewhere else. That is
  /// the whole of the difficulty here, and getting it wrong breaks arithmetic rather than
  /// tracing: `1 + 2` compiles to a jump over nothing in particular.
  ///
  /// `onLambda` rewrites each `CreateLambda`, threading `lambdas` through in order.
  let private stripFrom
    (instrs : List<Instruction>)
    (lambdas : 'lambdas)
    (onLambda : 'lambdas -> Instruction -> struct (Instruction * 'lambdas))
    : struct (List<Instruction> * Map<int, struct (id * Register)> * 'lambdas) =
    let originals = List.toArray instrs

    // originalIndex -> index in the list being built, or -1 for a marker that is going away.
    // One extra slot: a jump may target one past the end, which is how a block ends.
    let newIndex =
      let indices, keptCount =
        originals
        |> Array.mapFold
          (fun next instr ->
            match instr with
            | TraceExpr _ -> -1, next
            | _ -> next, next + 1)
          0
      Array.append indices [| keptCount |]

    /// A relative jump from <param at>, rewritten for the list being built.
    let rejump (at : int) (offset : int) : int =
      // REWRITE THE INDEX THAT ACTUALLY RUNS NEXT, which is `at + offset + 1`, not
      // `at + offset`. The interpreter sets `counter <- counter + jumpBy` and the loop then
      // advances `counter <- counter + 1`, so a jump names the instruction BEFORE its landing
      // point. Rewriting the wrong one of those two is almost invisible: both differences are
      // taken against `newIndex[at]`, so the `+1` cancels for every jump whose landing point is
      // not immediately preceded by a removed marker -- which is the overwhelming majority, and
      // is why a 12,000-test suite passed over it. When the instruction before the landing point
      // IS a removed marker, the forward scan below starts one position early, steps over that
      // marker, and the jump overshoots its target by exactly one instruction.
      let landing = max 0 (min (at + offset + 1) originals.Length)
      // A jump that lands ON a removed marker lands on what follows it instead; scanning
      // forward is what "what follows it" means.
      let rec firstKept (t : int) : int =
        if t < originals.Length && newIndex[t] = -1 then firstKept (t + 1) else t
      newIndex[firstKept landing] - newIndex[at] - 1

    let struct (keptReversed, table, lambdas) =
      originals
      |> Array.indexed
      |> Array.fold
        (fun (struct (kept, table, lambdas)) (i, instr) ->
          let keep instr = struct (instr :: kept, table, lambdas)
          match instr with
          // The value of the instruction BEFORE it, which is the call that produced it.
          | TraceExpr(exprId, reg) ->
            if i > 0 && newIndex[i - 1] >= 0 then
              struct (kept,
                      Map.add newIndex[i - 1] (struct (exprId, reg)) table,
                      lambdas)
            else
              struct (kept, table, lambdas)

          | JumpBy offset -> keep (JumpBy(rejump i offset))
          | Or(createTo, operand, Some offset) ->
            keep (Or(createTo, operand, Some(rejump i offset)))
          | And(createTo, operand, Some offset) ->
            keep (And(createTo, operand, Some(rejump i offset)))
          | JumpByIfFalse(offset, condReg) ->
            keep (JumpByIfFalse(rejump i offset, condReg))
          | CheckMatchPatternAndExtractVars(valueReg, pat, failJump) ->
            keep (CheckMatchPatternAndExtractVars(valueReg, pat, rejump i failJump))

          | CreateLambda _ ->
            let struct (rewritten, lambdas) = onLambda lambdas instr
            struct (rewritten :: kept, table, lambdas)

          | instr -> keep instr)
        (struct ([], Map.empty, lambdas))

    struct (List.rev keptReversed, table, lambdas)


  let split
    (instrs : List<Instruction>)
    : struct (List<Instruction> * DebugSymbols) =
    let rec go lambdas (instrs : List<Instruction>) =
      System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
      stripFrom instrs lambdas (fun lambdas instr ->
        match instr with
        | CreateLambda(createTo, lambda) ->
          // A lambda's body is its OWN instruction list, run in its own frame with its own
          // program counter. Missing this is missing every value inside a loop, which is most
          // of what anyone opens a trace for.
          let struct (inner, innerTable, lambdas) =
            go lambdas lambda.instructions.instructions
          struct (CreateLambda(
                    createTo,
                    { lambda with
                        instructions =
                          { lambda.instructions with instructions = inner } }
                  ),
                  Map.add lambda.exprId innerTable lambdas)
        | other -> struct (other, lambdas))

    let struct (kept, table, lambdas) = go Map.empty instrs
    struct (kept, { exprAt = table; lambdas = lambdas })


/// A trait as the runtime needs it: which argument of each method is the self
/// one, and the method's shape for receiver calls. Mirrors `PT.Trait.Trait`.
module Trait =
  type Method =
    { name : string
      typeParams : List<string>
      parameters : NEList<PackageFn.Parameter>
      returnType : TypeReference }

  type Trait =
    { hash : Hash
      typeParams : NEList<string>
      bounds : List<Bound>
      methods : NEList<Method> }


/// One impl of a trait, as dispatch sees it: the type it is for and the fn behind
/// each method. Read straight off the stored `Impl` item, so dispatch never loads
/// anything but the method's fn.
type ImplCandidate =
  {
    /// The trait
    trait_ : FQTraitName.Package
    /// What the impl is for: `Point`, `List<'a>`, `Int64`. Matched by head against
    /// the self value's type at dispatch.
    self : TypeReference
    /// method name -> the fn that implements it
    methods : Map<string, FQFnName.Package>
    /// The impl item the candidate is, for messages
    source : Hash
    /// When the op that introduced this impl was written, as an `origin_ts` string. Two impls of
    /// one trait for one type are ordered by it: the newer one runs. Empty when the impl came from
    /// somewhere other than the op log (a script's own impls, an in-memory package manager), and
    /// then it cannot win, so a call that finds only unstamped rivals still errors.
    stamp : string
  }


/// A hash code for a self type from its outermost case alone.
let private selfTypeHashCode (k : KnownType) : int =
  match k with
  | KTCustomType(FQTypeName.Package(Hash h), _) -> contentHashCode h
  | KTList _ -> 1
  | KTDict _ -> 2
  | KTTuple _ -> 3
  | KTFn _ -> 4
  | KTStream _ -> 5
  | _ -> k.GetHashCode()

module ImplSelectionMemo =
  /// Compares the keys (branch, trait, method, self type) directly. The default comparer of a
  /// struct tuple of reference types reaches each part's own comparer through a runtime lookup,
  /// and hashes the self type all the way down, on every trait method call and every entry to a
  /// bounded fn.
  ///
  /// The hash reads only the self type's outermost case, so `List<Int64>` and `List<String>`
  /// share a bucket and `Equals` tells them apart.
  let private comparer =
    { new System.Collections.Generic.IEqualityComparer<struct (Branching.BranchId *
      Hash *
      string *
      KnownType)> with
        member _.Equals(a, b) =
          let struct (Branching.Id b1, Hash h1, m1, k1) = a
          let struct (Branching.Id b2, Hash h2, m2, k2) = b
          System.String.Equals(h1, h2)
          && System.String.Equals(m1, m2)
          && b1.Equals b2
          && (obj.ReferenceEquals(k1, k2) || k1.Equals k2)

        member _.GetHashCode(key) =
          let struct (Branching.Id b, Hash h, m, k) = key
          contentHashCode h
          ^^^ (m.Length * 31)
          ^^^ (selfTypeHashCode k * 1021)
          ^^^ b.GetHashCode() }

  let create
    ()
    : ConcurrentDictionary<struct (Branching.BranchId * Hash * string * KnownType), struct (int *
      FQFnName.Package)>
    =
    ConcurrentDictionary(comparer)


/// Functionality written in Dark stored and managed outside of user space
///
/// Note: it may be tempting to think these shouldn't return Options,
/// but if/when Package items may live (for some time) only on local systems,
/// there's a chance some code will be committed, referencing something
/// not yet in the Cloud PM.
/// (though, we'll likely demand deps. in the PM before committing something upstream...)
type PackageManager =
  {
    getType : FQTypeName.Package -> Option<PackageType.PackageType>
    getValue : FQValueName.Package -> Option<PackageValue.PackageValue>
    getFn : FQFnName.Package -> Option<PackageFn.PackageFn>
    getTrait : FQTraitName.Package -> Option<Trait.Trait>

    /// A secret's handle, from its declaration and the name it is bound to.
    getSecret : Hash -> Option<SecretRef>

    /// A value with no result yet: its name, for messages, and its body. `None` once it has
    /// one, and when there is no such value. A value is evaluated when it is first read
    /// (`Execution.packageValues`).
    getUnevaluatedValue : FQValueName.Package -> Option<string * Instructions>

    /// Keep a value's first result, with the interpreter steps evaluating it took, and give it
    /// back as every later read gets it.
    keepValue : FQValueName.Package -> Dval -> int64 -> PackageValue.PackageValue

    /// Content-addressed blob bytes by SHA-256 hash. Returns [None]
    /// for missing hashes.
    getBytes : string -> Option<byte[]>

    /// Insert bytes into `package_blobs` keyed by SHA-256 hash. Uses
    /// INSERT OR IGNORE — same hash = same content (content-addressing
    /// invariant), so a second insert is a cheap no-op.
    persistBytes : string -> byte[] -> unit

    /// Whether the branch can see an execution block for this function hash.
    /// The store-backed implementation caches blocks per branch for synchronous calls.
    isHarmful : Branching.BranchId -> FQFnName.Package -> bool

    /// Every impl of a trait visible on a branch. Branch-scoped, unlike the
    /// content-addressed lookups above: which impls exist is a question about
    /// NAMES (what is bound where), and a trait method call dispatches against
    /// what the caller's branch can see.
    implCandidates : Branching.BranchId -> FQTraitName.Package -> List<ImplCandidate>

    /// Every visible impl, of any trait, that has a method of this name. For
    /// receiver calls: `p.show` where `p` has no field `show`.
    implCandidatesByMethod : Branching.BranchId -> string -> List<ImplCandidate>

    /// The impl picked for (branch, trait, method, self type), remembered with the
    /// `implGeneration` it was picked under so the next call with that self type
    /// skips selection. Per package manager, never shared between two: a script's
    /// side-loaded impls must not answer for another script.
    implSelectionMemo :
      ConcurrentDictionary<struct (Branching.BranchId * Hash * string * KnownType), struct (int *
      FQFnName.Package)>
    /// Moves whenever what a name binds may have changed (every fold, for the
    /// store-backed manager), which is when a remembered selection is stale.
    implGeneration : unit -> int
  }

  static member empty =
    { getType = (fun _ -> None)
      getFn = (fun _ -> None)
      getValue = (fun _ -> None)
      getTrait = (fun _ -> None)
      getSecret = (fun _ -> None)
      getUnevaluatedValue = (fun _ -> None)
      keepValue =
        (fun _ _ _ -> Exception.raiseInternal "no store to keep a value in" [])
      getBytes = (fun _ -> None)
      persistBytes = (fun _ _ -> ())
      isHarmful = (fun _ _ -> false)
      implCandidates = (fun _ _ -> [])
      implCandidatesByMethod = (fun _ _ -> [])
      implSelectionMemo = ImplSelectionMemo.create ()
      implGeneration = (fun () -> 0) }

  /// Side-load impls that exist only in this process (a script's own `impl`
  /// blocks), ahead of whatever the store answers. One impl offered from both
  /// sides (the CLI grafts the branch's ops, and the branch's package manager
  /// serves them too) counts once: a candidate is its source hash.
  static member withExtraImpls
    (candidates : List<ImplCandidate>)
    (pm : PackageManager)
    : PackageManager =
    if List.isEmpty candidates then
      pm
    else
      { pm with
          implSelectionMemo = ImplSelectionMemo.create ()
          implCandidates =
            fun branchId trait_ ->
              let stored = pm.implCandidates branchId trait_
              let extra = candidates |> List.filter (fun c -> c.trait_ = trait_)
              extra @ stored |> List.distinctBy (fun c -> c.source)
          implCandidatesByMethod =
            fun branchId methodName ->
              let stored = pm.implCandidatesByMethod branchId methodName
              let extra =
                candidates
                |> List.filter (fun c -> Map.containsKey methodName c.methods)
              extra @ stored |> List.distinctBy (fun c -> c.source) }

  /// Allows you to side-load a few 'extras' in-memory, along
  /// the normal fetching functionality. (Mostly helpful for tests)
  static member withExtras
    (types : List<PackageType.PackageType>)
    (values : List<PackageValue.PackageValue>)
    (fns : List<PackageFn.PackageFn>)
    (traits : List<Trait.Trait>)
    (pm : PackageManager)
    : PackageManager =
    // These are the items a script defines itself, so for a script this is the lookup for every call
    // it makes to its own functions -- `depth`, `fib`, whatever it declared.
    //
    // Holding the `Option` in a `Dictionary` means a hit returns the same object and allocates
    // nothing. `Map.tryFind` would allocate a `Some` and then a second one to return it, on top of
    // walking a balanced tree with the generic comparer.
    let optionMap (items : List<'v>) (hashOf : 'v -> Hash) =
      let d = Dictionary<Hash, Option<'v>>()
      items |> List.iter (fun item -> d[hashOf item] <- Some item)
      d

    let typeMap = optionMap types _.hash
    let valueMap = optionMap values _.hash
    let fnMap = optionMap fns _.hash
    let traitMap = optionMap traits _.hash

    { getType =
        fun id ->
          match Lookup.tryFindV id typeMap with
          | ValueSome hit -> hit
          | ValueNone -> pm.getType id
      getValue =
        fun id ->
          match Lookup.tryFindV id valueMap with
          | ValueSome hit -> hit
          | ValueNone -> pm.getValue id
      getFn =
        fun id ->
          match Lookup.tryFindV id fnMap with
          | ValueSome hit -> hit
          | ValueNone -> pm.getFn id
      getTrait =
        fun id ->
          match Lookup.tryFindV id traitMap with
          | ValueSome hit -> hit
          | ValueNone -> pm.getTrait id
      getSecret = pm.getSecret
      getUnevaluatedValue = pm.getUnevaluatedValue
      keepValue = pm.keepValue
      getBytes = pm.getBytes
      persistBytes = pm.persistBytes
      isHarmful = pm.isHarmful
      implCandidates = pm.implCandidates
      implCandidatesByMethod = pm.implCandidatesByMethod
      implSelectionMemo = ImplSelectionMemo.create ()
      implGeneration = pm.implGeneration }


// ------------
// ------------
// Builtins, Execution State, Package Manager
// A bunch of tangled things we need to `and` together
// ------------

/// Whether a builtin always answers the same way, for a reader who wants to know.
///
/// Mostly a LABEL. It decides three narrow things: whether an effect-free call is logged, whether
/// a package test running inside the runner may make the call (an `Impure` one sends it to a
/// worker), and whether a test's cached pass may be reused (everything it reaches is `Pure`).
/// Everything else is `callEffects`, a set that is empty for a pure call -- the permission gate,
/// the call-graph analysis, the pure-builtin fast path, and whether a view answers a call from
/// the log or performs it. `callEffects` composes and this does not, so where the two could
/// disagree, `callEffects` is the one that is true.
type Previewable =
  /// The same inputs always yield the same outputs. e.g. `DateTime.addSeconds`
  | Pure

  /// May answer differently each time, or touch the world. e.g. `DateTime.now`, `File.write`
  | Impure


module Tracing =
  /// Fired when a builtin call, or a package fn frame, completes. `ord` is the call's ordinal
  /// among the process's effectful builtin calls, handed out by `nextEffect` when the call was
  /// made, and -1 for anything else (a pure builtin, a package fn). It is what a replay keys on.
  /// What a recorded call carries besides its arguments and its result.
  ///
  /// A struct, and passed by value: this is on the path of every builtin call, so a record here
  /// would be an allocation per call for two numbers.
  [<Struct>]
  type CallMeta =
    {
      /// The call's place in its process's log of effectful calls, taken when the call was made
      /// so a read that lands late keeps its position. -1 for a call with no effects.
      ord : int64
      /// Wall clock for the call, in milliseconds. For a read in flight this is measured at the
      /// landing, so it is the real round trip rather than the time to hand back a promise.
      durationMs : int64
    }

  type StoreFnResult = FQFnName.FQFnName -> CallMeta -> NEList<Dval> -> Dval -> unit

  /// A frame was entered: its id, its parent's, where it is, and what it was given.
  ///
  /// The parent is what makes these a TREE rather than a bag. `ExecutionPoint.Lambda` carries
  /// the lambda's own expression id, so sibling frames sharing a parent and a lambda id are the
  /// passes of one loop, in the order the interpreter ran them -- which is what a reader is
  /// choosing between when they pick a pass.
  ///
  /// The arguments are here because this is the only place they exist as a unit. By the time
  /// the body runs they are registers, and which register holds which parameter is a question
  /// for the debug symbols rather than something the interpreter carries around.
  type StoreFrameEntry = uuid -> uuid -> ExecutionPoint -> List<Dval> -> unit


  /// What a replay does with the effectful call about to be made.
  ///
  /// The two `Perform` cases both do the call for real; they differ in what happens after.
  /// `PerformOnce` is for a call the log deliberately has no answer for (a read whose result
  /// was redacted out of it), and the rest of the log is still good. `PerformOnwards` is the
  /// end of the log, and it is also what a run that is not replaying at all answers.
  ///
  /// `Diverged` is a call the log has an answer for, made by a program that no longer makes
  /// it: a different builtin, or the same one with different arguments. The old run's effect
  /// happened in the world, so neither serving it nor performing this one is right; the
  /// resume stops, and the message says what the log holds and what was asked.
  ///
  /// `PerformWith` is a race the log says how it came out (`Exec.awaitWithin`, `Exec.select`):
  /// the call is made for real on these arguments, which leave it only that outcome.
  type ReplayStep =
    | Serve of Dval
    | PerformOnce
    | PerformOnwards
    | PerformWith of Dval[]
    | Diverged of message : string

  /// How much a host lets its runs record, worked out once at startup and handed to every
  /// tracer it makes (`LibDB.Tracing`). 0 on any of them is no cap.
  type Caps =
    {
      /// Events one trace keeps; past it they are counted, not kept.
      maxEvents : int
      /// Traces the store keeps (`trace.keep`).
      keep : int64
      /// Bytes the store's traces may hold (`trace.maxMb`).
      maxBytes : int64
      /// `--trace` / `--no-trace` for this run. None asks the store's `trace.record` when a run
      /// starts, so an open session follows `traces record on|off`.
      record : Option<bool>
    }

  let defaultCaps : Caps =
    { maxEvents = 10_000
      keep = 200L
      maxBytes = 256L * 1024L * 1024L
      record = None }

  /// Set of callbacks used to trace the interpreter, and other context needed to run code
  type Tracing =
    {
      storeFnResult : StoreFnResult
      storeFrameEntry : StoreFrameEntry
      /// Live values: the result of the source expression with this id, in the frame that was
      /// running, as it was computed (`TraceExpr`). Gated on `collectExprValues`.
      ///
      /// The frame is part of the key because an expression id alone is not unique within a
      /// run: a loop body writes the same id once per pass, and keying on the id alone means
      /// the last pass wins and the other hundred and ninety-nine are lost.
      storeExprResult : id -> uuid -> Dval -> unit
      /// Collect every expression's value as it is computed, for VIEWING a run: this is what
      /// puts `// = 140` beside a line. One flat stream keyed by source expression id, at every
      /// depth, because `PT2RT` emits `TraceExpr` in every function body it compiles.
      ///
      /// Collecting values needs the VALUE a call produced, not a record of the call, so the
      /// interpreter still takes every shortcut it would take on an ordinary run.
      collectExprValues : bool
      /// Build the frame tree as the run goes: which frames existed, what each ran, and which
      /// frame made it. Costs the fast paths nothing: a lambda application and a package call
      /// both push a real frame either way, and the only frames a shortcut skips are elided
      /// operator wrappers, which no reader wants a frame for.
      ///
      /// True for both of the tracers that exist -- recording and viewing -- and false only when
      /// nobody is watching, which is why the interpreter can test this one field at a frame
      /// push rather than asking which kind of watching it is.
      collectFrames : bool
      /// Record every effectful builtin call (the classic rule: a call with non-empty
      /// `callEffects`), with its ordinal.
      traceEffects : bool
      /// The ordinal for an effectful builtin call about to be made, per process: the first is 0.
      /// Assigned at the call, not at completion, so a read that lands late keeps its place.
      nextEffect : unit -> int64
      /// Which package functions this run touched, by hash, taken at the frame push.
      ///
      /// Names only, no arguments and no results, so it costs a hash-set add per call and a
      /// few hundred bytes per run. It is what answers "which runs went through this function"
      /// at the shipped recording level, where a package call is otherwise not recorded at all.
      noteFunction : Hash -> unit
      /// A package function's frame was pushed, then popped: what lets a recorded run say how
      /// long it spent in each function. Every frame push calls `enterFunction` instead of
      /// `noteFunction`, and every pop calls `leaveFunction`. A call answered without a frame (a
      /// forwarder to a builtin) is `noteFunction` alone, and has no time of its own.
      enterFunction : Hash -> unit
      leaveFunction : Hash -> unit
      /// Replay: what to do with the effectful call about to be made at this ordinal, given
      /// the builtin's name and its arguments, so a call the log did not record there is not
      /// handed another call's answer.
      replayEffect : int64 -> string -> Dval[] -> ReplayStep
      /// When the run being resumed was recorded, so a file read can be compared against it.
      /// None when nothing is resuming.
      resumeRecordedAt : Option<System.DateTime>
      /// VIEWING a run rather than resuming it, which is classic's Preview: an effectful call
      /// is answered by its name and arguments from the log, and one the log cannot answer is
      /// NOT performed -- the run stops there instead. `None` when this is an ordinary run.
      ///
      /// Two keys for two jobs. A resume keys on `(process, ordinal)`, which keeps order and
      /// tells two identical calls apart; a view keys on `(name, arguments)`, which survives
      /// an edit that adds a call in the middle -- every call you did not touch still matches.
      /// `ValueNone` means the log cannot answer it, and the view stops there. A `Serve`
      /// hands back what was recorded; `PerformOnce` is for the handful of calls that must be
      /// made again rather than served -- a spawn, whose recorded result is a handle to a
      /// process that no longer exists, and an environment read, whose result was never stored.
      /// Those perform under the view's own tracer, so a spawned child is viewed too.
      ///
      /// The arguments arrive as the array the interpreter already has, so an ordinary run
      /// pays one null test here and allocates nothing.
      viewEffect : Option<string -> Dval[] -> ReplayStep voption>
      /// The same trace, seen from another process. A recorder keeps one call stack per
      /// process and stamps every event with the process id and a sequence number across
      /// the whole trace, so two processes stepping on two threads write one log whose
      /// interleaving can be read back. The scheduler calls this at spawn; the hooks it
      /// returns are the process's own. `noTracing` answers itself.
      forProcess : System.Guid -> Tracing
      /// Hooks for a spread chunk of this process (`Spread`), recording apart until the chunk
      /// is taken. A chunk's only effects are store reads, so frames, functions and those reach
      /// them. A tracer that keeps any sets its own: `noTracing`'s keeps nothing.
      forChunk : unit -> ChunkTrace
    }

  /// What a spread chunk records, and `take`, which adds it to the spreading process's trace as
  /// if that process had run it there: given where its frame ids come from and the frame that
  /// spread. A chunk that is not taken is dropped. `mayRead` is false where a chunk's read could
  /// not be logged as serially: a resume, whose log answers by the spreading process's ordinals.
  and ChunkTrace =
    { tracing : Tracing; take : (unit -> uuid) -> uuid -> unit; mayRead : bool }


// -- The VM --
type Registers = Dval array

module Registers =
  /// `registers[i] <- value` without the check .NET makes on a store into an array of a class
  /// that has subclasses (every `Dval` case is one): that the array is not really of a subclass.
  /// A register file is always a `Dval[]`. The bounds check stays.
  let inline set (registers : Registers) (i : int) (value : Dval) : unit =
    if uint32 i >= uint32 registers.Length then
      raise (System.IndexOutOfRangeException())
    let start =
      &System.Runtime.InteropServices.MemoryMarshal.GetArrayDataReference(registers)
    System.Runtime.CompilerServices.Unsafe.Add(&start, i) <- value

/// An operator call the interpreter answers from the registers, without the call machinery: a
/// `LoadVal` of an operator `FastOps` knows, then the `Apply` of it. Found in a function's or a
/// lambda's instructions when its `InstrData` is built (`Interpreter.quicken`), and never stored.
[<Sealed; AllowNullLiteral>]
type QuickOp(isTrait : bool, tag : int, args : NEList<Register>, dst : Register) =
  /// A trait method (`a + b`), as against a builtin called by name (`==`).
  member _.IsTrait = isTrait
  /// The operator's tag in `FastOps.traitTag` or `FastOps.byName`.
  member _.Tag = tag
  /// The `Apply`'s argument registers.
  member _.Args = args
  /// The second argument's register, for an operator with two; -1 otherwise.
  member val Second =
    match args.tail with
    | [ r ] -> r
    | _ -> -1
  /// The `Apply`'s result register.
  member _.Dst = dst

/// The operator calls of one instruction array, at the index of each one's `LoadVal` (empty when
/// there are none), and the package-ref generation their trait tags were read under.
[<Sealed; AllowNullLiteral>]
type QuickOps(generation : int, ops : QuickOp[]) =
  member _.Generation = generation
  member _.Ops = ops

  /// For instructions that run once, as a root's do: there is nothing to gain from looking.
  static member val None = QuickOps(-1, Array.empty)

/// A plain pure builtin called by name, at its `Apply`'s index: the value its `LoadVal` loads, the
/// `BuiltInFn` it names and the builtin table that was found in (`Interpreter.directCalls`).
/// `obj` because `BuiltInFn` and its table are declared after this.
[<Sealed; AllowNullLiteral>]
type DirectCall(callee : obj, builtin : obj, builtins : obj) =
  /// Must still be in the `Apply`'s register.
  member _.Callee = callee
  member _.Builtin = builtin
  member _.Builtins = builtins

/// What `packagePolicy` last answered for a package fn, and the closure and name it was asked with.
type PackagePolicyMemo =
  { owner : obj; name : Option<string>; policy : Option<Permissions.Policy> }

type InstrData =
  {
    instructions : Instruction array

    /// The register that the result of the block will be in
    resultReg : Register

    /// Which instruction produced which expression's value, for whatever is watching. Lazy,
    /// and forced only when something is collecting values.
    symbols : Lazy<DebugSymbols>

    /// The operator calls in `instructions` (`Interpreter.quickOpsFor`).
    quick : QuickOps

    /// The plain pure builtins `instructions` call by name (`Interpreter.directCalls`); empty
    /// when there are none.
    directCalls : DirectCall[]
  }

/// One activation of a function, lambda or the root script.
///
/// Every field is mutable because frames are pooled: a popped frame goes back into
/// `VMState.framePool` with its register array attached and is reinitialised, field by field, by
/// the next push of the same register count. Nothing outside the VM ever holds a `CallFrame`; a
/// child holds its parent, and is popped first. A VM runs on one thread, so no field here is ever
/// written while another reader could see it.
type CallFrame =
  {
    mutable id : uuid

    /// How many frames are below this one: 0 for the root. It is also this frame's index in
    /// `VMState.stackAt` while it runs.
    mutable depth : int

    /// (Parent * where to put result in parent * pc of parent to return to)
    ///
    /// A struct option of a struct tuple: the root frame aside, one of these is built for every function
    /// call in the program, and the reference-typed form was two allocations each time.
    mutable parent : voption<struct (CallFrame * Register * int)>

    mutable executionPoint : ExecutionPoint

    /// Immutable runtime permissions active in this frame.
    mutable access : Permissions.Access

    /// The instructions this frame runs, resolved once when the frame is pushed.
    ///
    /// A reference to the single shared `InstrData` for the fn or lambda, not a copy: the caches in
    /// `ExecutionState` and `VMState` still hold one each, and every frame running the same function
    /// points at it. Holding it here keeps the interpreter loop from binding a cache lookup with `let!`
    /// on every iteration.
    mutable instrData : InstrData

    /// Scratch space for the arguments of a builtin called from this frame.
    ///
    /// Builtins take a `Dval[]`, and a fresh one per call is the largest allocation a call-heavy
    /// program makes. This is that array, reused.
    ///
    /// Per *frame* rather than per VM, which is what makes it safe without any rent/return
    /// bookkeeping. A builtin that runs Dark code does so in a new frame -- a package call pushes
    /// one, and the builtins that invoke a lambda directly build a whole new VM -- so a nested call
    /// can never be handed the same array. And a frame runs one instruction at a time, so two
    /// builtin calls from the same frame are never live at once, including when the first suspends.
    ///
    /// One buffer per arity, indexed by it, since a builtin's pattern match tests the array's length.
    /// A frame used to call builtins of one arity almost exclusively, so a single buffer nearly always
    /// hit. Eliding thin wrappers moved their builtin calls into the calling frame, which calls every
    /// arity, and one buffer then thrashes.
    ///
    /// The array must stay intact until after `traceBuiltinResult`, which reads the arguments once
    /// the body has returned. It does, for the same reason: nothing else in this frame runs in
    /// between.
    mutable argBufs : Dval[][]

    /// The declared return type, for the check that runs when this frame returns.
    ///
    /// Resolved at push time for the same reason as `instrData`: otherwise every frame return re-fetches
    /// the function purely to read one field, and binds it, which costs a continuation closure per return.
    /// `ValueNone` for the root frame and for lambdas, neither of which declares one.
    mutable expectedReturnType : TypeReference voption

    /// For a lambda frame: what the lambda should return, according to the fn it was
    /// passed to. `ValueNone` if there's nothing to check, or that fn already returned.
    mutable expectedLambdaReturn : LambdaReturnExpectation voption

    /// What instruction index we are currently 'at'
    mutable programCounter : int

    mutable typeSymbolTable : TypeSymbolTable

    /// The implementations this frame's bounds resolved to, from the applicable that pushed it.
    /// A list rather than a map: it has one entry per bound, so nearly always none and never
    /// more than a handful, and a linear scan beats allocating a map per call.
    mutable boundImpls :
      List<struct (string * FQTypeName.Package * string * FQFnName.Package)>

    mutable registers : Registers

    /// Set on a frame a builtin asked for (`Interpreter.requestApply`): when the frame returns,
    /// its result goes to this rather than into the parent's register, and what this answers, or
    /// asks for next, is what reaches the parent. Null for every ordinary frame. Two plain fields
    /// rather than a record, so a chain of a thousand applications allocates nothing for them.
    mutable continuation : Dval -> Dval
    /// With `continuation`: what to do with the builtin's final result once the chain ends (the
    /// trace record, if any). Null when nothing.
    mutable finish : Dval -> unit
    /// With `continuation`: the access the builtin was applied under, which its continuation
    /// runs under again, and so its next request. The callable's body runs builtins of its
    /// own, each of which moves `vm.activeAccess`, so what is there when the frame returns is
    /// the callable's last builtin's and not the one that asked.
    mutable requestAccess : Permissions.Access
    /// With `continuation`: the lambda the request pushed this frame for. When the frame returns
    /// and the continuation asks for the same lambda again, the frame runs it again in place
    /// (`Interpreter.tryRunAgain`). `ValueNone` for every other frame.
    mutable appliedLambda : AppliedLambda voption
  }

/// A lambda a builtin's apply request pushed a frame for, with what binding its arguments again
/// takes. Immutable: the frame swaps the whole thing, never a part of it.
and AppliedLambda =
  { lambda : ApplicableLambda
    patterns : List<LetPattern>
    selfRegister : Register option }

/// Synchronous regions of the Apply path that the allocation counters attribute to.
module ApplyStage =
  let names : string[] =
    [| "pkg.tstShadow"
       "pkg.infer"
       "pkg.typeCheckArgs"
       "pkg.frame"
       "bi.tstShadow"
       "bi.args"
       "lambda.frame"
       "applyArgs"
       "pkg.typeCheckRun"
       "bi.typeCheckRun"
       "bi.checkResult"
       "frame.returnTypeCheck"
       "frame.pop"
       "pkg.fetch"
       "bi.fnLookup"
       "lambda.registers"
       "lambda.tst"
       "lambda.execPoint"
       "pkg.fetchOnly"
       "pkg.frameTst"
       "apply.total"
       "lambda.total"
       "bi.total"
       "bi.argList" |]

  [<Literal>]
  let PkgTstShadow = 0
  [<Literal>]
  let PkgInfer = 1
  [<Literal>]
  let PkgTypeCheckArgs = 2
  [<Literal>]
  let PkgFrame = 3
  [<Literal>]
  let BiTstShadow = 4
  [<Literal>]
  let BiArgs = 5
  [<Literal>]
  let LambdaFrame = 6
  [<Literal>]
  let ApplyArgs = 7
  [<Literal>]
  let PkgTypeCheckRun = 8
  [<Literal>]
  let BiTypeCheckRun = 9
  [<Literal>]
  let BiCheckResult = 10
  [<Literal>]
  let FrameReturnTypeCheck = 11
  [<Literal>]
  let FramePop = 12
  [<Literal>]
  let PkgFetch = 13
  [<Literal>]
  let BiFnLookup = 14
  [<Literal>]
  let LambdaRegisters = 15
  [<Literal>]
  let LambdaTst = 16
  [<Literal>]
  let LambdaExecPoint = 17
  [<Literal>]
  let PkgFetchOnly = 18
  [<Literal>]
  let PkgFrameTst = 19
  // Coarse brackets around a whole Apply, a whole lambda application and a whole builtin call.
  //
  // These NEST, into each other and into the fine-grained stages: a builtin that runs Dark code
  // contains the applies that code makes. So they cannot be summed, and cannot be compared against
  // the process total. They answer one question -- "is anything large hiding between the
  // fine-grained stages" -- and nothing else.
  [<Literal>]
  let ApplyTotal = 20
  [<Literal>]
  let LambdaTotal = 21
  [<Literal>]
  let BiTotal = 22
  [<Literal>]
  let BiArgList = 23


/// Stable index and display name per `Instruction` case, used by the per-opcode allocation counters on
/// `InterpreterStats`. The DU's compiler-generated `Tag` isn't accessible from here, so the mapping is
/// written out; `names` and `index` must stay in the same order.
module Opcode =
  let names : string[] =
    [| "LoadVal"
       "CopyVal"
       "Or"
       "And"
       "CreateString"
       "CheckLetPatternAndExtractVars"
       "JumpByIfFalse"
       "JumpBy"
       "CheckMatchPatternAndExtractVars"
       "MatchUnmatched"
       "CreateTuple"
       "CreateList"
       "CreateDict"
       "CreateRecord"
       "CloneRecordWithUpdates"
       "GetRecordField"
       "CreateEnum"
       "LoadValue"
       "CreateLambda"
       "Apply"
       "RaiseNRE"
       "VarNotFound"
       "CheckIfFirstExprIsUnit"
       "Unwrap" |]

  let index (i : Instruction) : int =
    match i with
    | LoadVal _ -> 0
    | CopyVal _ -> 1
    | Or _ -> 2
    | And _ -> 3
    | CreateString _ -> 4
    | CheckLetPatternAndExtractVars _ -> 5
    | JumpByIfFalse _ -> 6
    | JumpBy _ -> 7
    | CheckMatchPatternAndExtractVars _ -> 8
    | MatchUnmatched _ -> 9
    | CreateTuple _ -> 10
    | CreateList _ -> 11
    | CreateDict _ -> 12
    | CreateRecord _ -> 13
    | CloneRecordWithUpdates _ -> 14
    | GetRecordField _ -> 15
    | CreateEnum _ -> 16
    | LoadValue _ -> 17
    | CreateLambda _ -> 18
    | Apply _ -> 19
    | RaiseNRE _ -> 20
    | VarNotFound _ -> 21
    | CheckIfFirstExprIsUnit _ -> 22
    | Unwrap _ -> 23
    | TraceExpr _ -> 24


/// Every `InterpreterStats` created while telemetry is on, so the process can total them at exit. A VM is
/// created per `executeFunction` and the stats hang off the VM, so there is otherwise no way to ask "how
/// many instructions did that command run?": the object is gone by the time anyone could look.
///
/// Instrumentation only: the bag stays empty and nothing is enabled when telemetry is off.
module InterpreterStatsSink =
  let all = System.Collections.Concurrent.ConcurrentBag<obj>()

  /// Nothing ever removes from the bag, and a VM is created per `executeFunction`, so a long-lived
  /// process with telemetry on (`serve`, or a long interactive session) would accumulate one entry per
  /// call forever. A one-shot CLI command creates a handful, so a cap costs nothing there and bounds the
  /// leak everywhere else. Past the cap we stop recording rather than evicting: the exit dump wants the
  /// run's first VMs, not its last.
  let maxRetained = 10_000

  let mutable private retained = 0

  /// VMs are made on every worker thread at once, so the count is taken atomically.
  let add (s : obj) : unit =
    if System.Threading.Interlocked.Increment &retained <= maxRetained then
      all.Add s


/// Lightweight interpreter performance counters.
/// Incremented during execution, read by the host: `dark profile` and the exit telemetry.
/// Per-builtin timing uses a dictionary keyed by name; overhead is ~1 Stopwatch
/// call per builtin invocation, only when detailedTiming is true.
type InterpreterStats =
  {
    /// When false, all counting is skipped (zero overhead in hot loop)
    mutable enabled : bool
    mutable instructionCount : int64
    mutable builtinCallCount : int64
    mutable packageCallCount : int64
    mutable framePushCount : int64
    mutable packageFnLoadCount : int64
    /// Trait method calls that picked an impl (not answered by the operator table);
    /// `traitDispatchMissCount` of them ran selection rather than a remembered one.
    mutable traitDispatchCount : int64
    mutable traitDispatchMissCount : int64

    /// When true, per-builtin cumulative timing is collected (requires enabled)
    mutable detailedTiming : bool
    /// Cumulative microseconds per builtin name
    builtinTiming : Dictionary<string, int64>
    /// Call count per builtin name
    builtinCounts : Dictionary<string, int64>
    /// Cumulative microseconds per package fn hash
    packageFnTiming : Dictionary<string, int64>
    /// Call count per package fn hash
    packageFnCounts : Dictionary<string, int64>

    /// Bytes allocated while executing each opcode, indexed by the `Instruction` DU tag, plus how many of
    /// each ran. Neither instruction count nor call count predicts wall time well, because the interpreter
    /// is allocation-bound; this says *which* opcodes produce the garbage.
    ///
    /// A `GC.GetAllocatedBytesForCurrentThread()` is ~4 ns against a ~6.7 us instruction, so unlike a
    /// Stopwatch read (~1.27 us on an HPET host) this is affordable per instruction.
    allocByOpcode : int64[]
    countByOpcode : int64[]


    /// Total register slots allocated across every frame pushed. Each frame gets its own
    /// `Array.zeroCreate registerCount`, so this times 8 bytes is the register-file share of Apply's
    /// allocation -- the leading suspect for its ~5.6 KB per call.
    mutable registersAllocated : int64

    /// Bytes allocated inside builtin bodies (`fn.fn`), separated from the interpreter machinery around
    /// them. The per-opcode counter can't answer this: Apply's arm awaits, so its delta spans nested
    /// execution and over-counts (it reports more than the process allocates in total).
    mutable builtinBodyAlloc : int64

    /// Bytes allocated per builtin name. Unlike `builtinTiming` this doesn't need `detailedTiming`: an
    /// allocation read is ~4 ns where a Stopwatch read is ~1.27 us on an HPET host, so it's affordable
    /// on every call.
    builtinAlloc : Dictionary<string, int64>

    /// Calls per builtin name, so the allocation above can be read per call rather than in aggregate.
    /// Like `builtinAlloc` and unlike `builtinCounts`, this doesn't need `detailedTiming`.
    builtinCallsByName : Dictionary<string, int64>

    /// Bytes allocated in named *synchronous* regions of the Apply path, indexed by `ApplyStage`.
    ///
    /// Only synchronous regions: a bracket spanning an `await` measures the nested execution that resumes
    /// inside it, not the region. That artifact made both the per-opcode Apply counter and the
    /// builtin-body counter over-report (the former claimed more bytes than the process allocated in
    /// total; the latter attributed 97% to the root script-runner builtin, which encloses everything).
    allocByStage : int64[]

    /// How many times each stage's bracket ran, alongside the bytes.
    ///
    /// Without this the only denominator is the total call count, and dividing by it assumes the
    /// cost is spread evenly. Cold-path stages break that badly: a stage that costs kilobytes on a
    /// few dozen cold calls and nothing on tens of thousands of warm ones reads as a small
    /// per-call cost, and work aimed at it measures flat.
    countByStage : int64[]

    /// Type-symbol-table size at each frame push, summed and maxed. The TST is an immutable F# Map that a
    /// frame inherits from its parent, so if bindings accumulate down the call stack every merge on it is
    /// O(k) in a growing k -- which would make Apply's cost superlinear in depth rather than constant.
    mutable tstSizeSum : int64
    mutable tstSizeMax : int64

    /// Made for one VM by [ForOneVM], [ForChunk] or [ForProcess]: not shared, and not in the
    /// sink, so only the one who made it reads it. A VM holding one is not pooled for another
    /// process to reuse, as that process would count into a set nobody reads.
    ownedByOneVM : bool

    /// For a spawned process's set ([ForProcess]), the spawner's, which it is handed to when the
    /// process finishes.
    joinInto : InterpreterStats voption

    /// The sets of processes this one spawned that have finished and are not yet added in. A
    /// process pushes its set here as it finishes, on its own thread; the spawner adds them on
    /// its own thread ([JoinFinished]).
    finishedProcesses :
      System.Collections.Concurrent.ConcurrentStack<InterpreterStats>
  }

  static member private fresh
    (
      enabled : bool,
      ownedByOneVM : bool,
      joinInto : InterpreterStats voption
    ) =
    { enabled = enabled
      ownedByOneVM = ownedByOneVM
      joinInto = joinInto
      finishedProcesses = System.Collections.Concurrent.ConcurrentStack()
      instructionCount = 0L
      builtinCallCount = 0L
      packageCallCount = 0L
      framePushCount = 0L
      packageFnLoadCount = 0L
      traitDispatchCount = 0L
      traitDispatchMissCount = 0L
      // Off even when counting is on: per-call timing costs a `Stopwatch.GetTimestamp()` each way, which
      // on some hosts is dearer than the call it is timing. `dark profile` turns it on for its run
      // (`Profiler.start`).
      detailedTiming = false
      builtinTiming = Dictionary()
      builtinCounts = Dictionary()
      packageFnTiming = Dictionary()
      packageFnCounts = Dictionary()
      allocByOpcode = Array.zeroCreate 32
      countByOpcode = Array.zeroCreate 32
      registersAllocated = 0L
      builtinBodyAlloc = 0L
      builtinAlloc = Dictionary()
      builtinCallsByName = Dictionary()
      allocByStage = Array.zeroCreate 32
      countByStage = Array.zeroCreate 32
      tstSizeSum = 0L
      tstSizeMax = 0L }

  /// The one instance every VM shares. Off unless `dark profile` turned it on (`Profiler.start`),
  /// which then reads every VM's counts from this one set.
  ///
  /// Every write to these counters is behind `if vm.stats.enabled`, so with it off nothing
  /// ever touches them -- and a fresh set is thirteen `Dictionary`s and seven arrays. That is
  /// invisible while a process builds one VM, and it is not: `executeApplicable` builds one per
  /// lambda application, so a `List.map` over a long list built one per element.
  static member val Shared = InterpreterStats.fresh (false, false, ValueNone)

  static member create() =
    if Telemetry.isEnabled () && not InterpreterStats.Shared.enabled then
      let s = InterpreterStats.fresh (true, false, ValueNone)
      InterpreterStatsSink.add (box s)
      s
    else
      InterpreterStats.Shared

  /// A counting set for one VM, read by whoever made it. For a host or test that wants the
  /// counts of one run and nothing else running at the same time.
  static member ForOneVM() = InterpreterStats.fresh (true, true, ValueNone)

  /// The set for a spread chunk (`LibExecution.Spread`) started by a VM counting into [parent].
  ///
  /// A chunk runs on another worker thread, at the same time as its siblings. Counting into the
  /// spreader's set from all of them at once lost increments (`x <- x + 1` on one field from
  /// several threads) and could corrupt its dictionaries, so a chunk counts into a set of its
  /// own and the spreader adds it to [parent] when it collects the chunk ([AddChunk]), on the
  /// spreader's thread. None when [parent] is not counting: the chunk then takes the set any VM
  /// gets, and can run on a pooled VM.
  static member ForChunk(parent : InterpreterStats) : Option<InterpreterStats> =
    if parent.enabled then
      let s = InterpreterStats.fresh (true, true, ValueNone)
      s.detailedTiming <- parent.detailedTiming
      Some s
    else
      None

  /// The set for a process `Exec.spawn` starts from a VM counting into [parent].
  ///
  /// The process runs on another worker, at the same time as its spawner, so like a chunk it
  /// counts into a set of its own. Unlike a chunk it has no one place it is collected: it may be
  /// awaited, selected, awaited by someone else, or never. So as it finishes it pushes its set
  /// onto [parent]'s [finishedProcesses], and the spawner adds what is there on its own thread
  /// when it next awaits or selects, when it reads its counts, and when it finishes itself. None
  /// when [parent] is not counting.
  static member ForProcess(parent : InterpreterStats) : Option<InterpreterStats> =
    if parent.enabled then
      let s = InterpreterStats.fresh (true, true, ValueSome parent)
      s.detailedTiming <- parent.detailedTiming
      Some s
    else
      None

  /// Add a collected chunk's counts ([ForChunk]) to these. Only once the chunk has finished, and
  /// only from the thread that owns this set.
  member this.AddChunk(chunk : InterpreterStats) : unit =
    let addInto
      (into : Dictionary<string, int64>)
      (from : Dictionary<string, int64>)
      =
      for kv in from do
        let mutable prev = 0L
        into.TryGetValue(kv.Key, &prev) |> ignore<bool>
        into[kv.Key] <- prev + kv.Value
    let addArray (into : int64[]) (from : int64[]) =
      for i in 0 .. (min into.Length from.Length) - 1 do
        into[i] <- into[i] + from[i]
    if chunk.ownedByOneVM && not (obj.ReferenceEquals(this, chunk)) then
      this.instructionCount <- this.instructionCount + chunk.instructionCount
      this.builtinCallCount <- this.builtinCallCount + chunk.builtinCallCount
      this.packageCallCount <- this.packageCallCount + chunk.packageCallCount
      this.framePushCount <- this.framePushCount + chunk.framePushCount
      this.packageFnLoadCount <- this.packageFnLoadCount + chunk.packageFnLoadCount
      this.traitDispatchCount <- this.traitDispatchCount + chunk.traitDispatchCount
      this.traitDispatchMissCount <-
        this.traitDispatchMissCount + chunk.traitDispatchMissCount
      addInto this.builtinTiming chunk.builtinTiming
      addInto this.builtinCounts chunk.builtinCounts
      addInto this.packageFnTiming chunk.packageFnTiming
      addInto this.packageFnCounts chunk.packageFnCounts
      addArray this.allocByOpcode chunk.allocByOpcode
      addArray this.countByOpcode chunk.countByOpcode
      this.registersAllocated <- this.registersAllocated + chunk.registersAllocated
      this.builtinBodyAlloc <- this.builtinBodyAlloc + chunk.builtinBodyAlloc
      addInto this.builtinAlloc chunk.builtinAlloc
      addInto this.builtinCallsByName chunk.builtinCallsByName
      addArray this.allocByStage chunk.allocByStage
      addArray this.countByStage chunk.countByStage
      this.tstSizeSum <- this.tstSizeSum + chunk.tstSizeSum
      this.tstSizeMax <- max this.tstSizeMax chunk.tstSizeMax

  /// Take off what applying a spread chunk's builtin counted, `entry` (`Spread`): a serial run
  /// does not run it, so with it off a spread counts what a serial run counts.
  member this.TakeOffChunkEntry
    (
      entry : List<Instruction>,
      builtinName : string
    ) : unit =
    if this.enabled then
      this.instructionCount <- this.instructionCount - int64 (List.length entry)
      this.builtinCallCount <- this.builtinCallCount - 1L
      for i in entry do
        let tag = Opcode.index i
        if tag >= 0 && tag < this.countByOpcode.Length then
          this.countByOpcode[tag] <- this.countByOpcode[tag] - 1L
      match this.builtinCallsByName.TryGetValue builtinName with
      | true, calls -> this.builtinCallsByName[builtinName] <- calls - 1L
      | false, _ -> ()

  /// Add in the sets of finished spawned processes ([ForProcess]). Only from the thread that owns
  /// this set. Each set is popped once, so each is added once, by whoever pops it.
  member this.JoinFinished() : unit =
    let rec addAll () =
      match this.finishedProcesses.TryPop() with
      | true, child ->
        this.AddChunk child
        addAll ()
      | false, _ -> ()
    if not this.finishedProcesses.IsEmpty then addAll ()

  /// What a spawned process does with its set as it finishes, on its own thread: add in its own
  /// finished children, then hand the whole to its spawner ([ForProcess]).
  member this.Finished() : unit =
    this.JoinFinished()
    match this.joinInto with
    | ValueSome into -> into.finishedProcesses.Push this
    | ValueNone -> ()

  member this.reset() =
    this.instructionCount <- 0L
    this.builtinCallCount <- 0L
    this.packageCallCount <- 0L
    this.framePushCount <- 0L
    this.packageFnLoadCount <- 0L
    this.traitDispatchCount <- 0L
    this.traitDispatchMissCount <- 0L
    this.builtinTiming.Clear()
    this.builtinCounts.Clear()
    this.packageFnTiming.Clear()
    this.packageFnCounts.Clear()
    this.registersAllocated <- 0L
    this.builtinBodyAlloc <- 0L
    this.builtinAlloc.Clear()
    this.builtinCallsByName.Clear()
    this.tstSizeSum <- 0L
    this.tstSizeMax <- 0L
    System.Array.Clear(this.allocByStage, 0, this.allocByStage.Length)
    System.Array.Clear(this.countByStage, 0, this.countByStage.Length)
    System.Array.Clear(this.allocByOpcode, 0, this.allocByOpcode.Length)
    System.Array.Clear(this.countByOpcode, 0, this.countByOpcode.Length)

  member private this.addTiming
    (timingDict : Dictionary<string, int64>)
    (countDict : Dictionary<string, int64>)
    (name : string)
    (elapsedTicks : int64)
    =
    // Raw ticks, not microseconds: the report (`Cli/Profile.fs`) converts once, so the hot path has
    // no division in it.
    match timingDict.TryGetValue(name) with
    | true, v -> timingDict[name] <- v + elapsedTicks
    | false, _ -> timingDict[name] <- elapsedTicks
    match countDict.TryGetValue(name) with
    | true, v -> countDict[name] <- v + 1L
    | false, _ -> countDict[name] <- 1L

  member this.recordBuiltin(name : string, elapsedTicks : int64) =
    this.addTiming this.builtinTiming this.builtinCounts name elapsedTicks

  member this.recordPackageFn(hash : string, elapsedTicks : int64) =
    this.addTiming this.packageFnTiming this.packageFnCounts hash elapsedTicks

/// Source of `VMState.runId`. Global, so atomic, but taken once per VM run rather than per frame.
module VMRuns =
  let private last = ref 0L
  let next () : int64 = System.Threading.Interlocked.Increment(&last.contents)

/// The mutable state of one execution.
///
/// One VM belongs to one execution on one thread, which is what makes the mutable fields and the
/// scratch buffers below safe without synchronisation. Anything shared across executions lives in
/// `ExecutionState` instead, and is either immutable or a `ConditionalWeakTable`.
type VMState =
  {
    threadID : uuid

    /// The frame running now. Its parent chain is the call stack; after the run it is the root.
    mutable currentFrame : CallFrame

    /// The access the builtin currently being invoked runs under: the applying
    /// frame's, narrowed by whatever the applicable captured when it escaped
    /// the frame that created it. `Apply` sets it before every builtin call
    /// and `PermissionCheck` reads it instead of the frame, so a captured
    /// builtin reference is bounded exactly like a captured lambda or package
    /// fn. One builtin is in flight per VM at a time (a builtin that calls
    /// back into Dark does so in a fresh VM), so a single slot suffices.
    mutable activeAccess : Permissions.Access

    // The inst data for each fn/lambda/etc. is stored here, so that
    // it doesn't have to be copied into each CallFrame.
    // A struct tuple: reference-tupled, this was allocated on every lambda application, which
    // is where `reuseFor` sets it.
    mutable rootInstrData : struct (Option<tlid> * InstrData)

    /// The root frame of a pooled VM, kept so `reuseFor` can re-point it rather than build another.
    mutable pooledRootFrame : CallFrame voption
    /// Per-VM memoization of a lambda's InstrData, with the impl it was derived from. A pooled VM
    /// outlives a reload, and a new version of a fn keeps its lambdas' expression ids, so an entry
    /// is only good for the impl it was built from. Starts over past `Interpreter.lambdaMemoMax`.
    lambdaInstrDataCache : Dictionary<id, struct (LambdaImpl * InstrData)>

    /// Each lambda's symbol table, by the lambda's expression id.
    ///
    /// A lambda's table belongs to the function that DEFINED it, but its frame is pushed from
    /// whatever is applying it -- `List.map`'s frame, not yours. So the tables are collected
    /// here as functions are entered, and a lambda frame looks up its own. Expression ids are
    /// unique, so there is nothing to collide.
    ///
    /// Only filled when something is collecting values; empty on an ordinary run.
    lambdaSymbols : Dictionary<id, Map<int, struct (id * Register)>>

    /// Memoized `ExecutionPoint`s for lambda frames, keyed on the lambda's expression id and holding
    /// the calling frame's execution point they derive from. See the note at the use site in
    /// `applyInstruction`. Starts over past `Interpreter.lambdaMemoMax`.
    lambdaEpCache : Dictionary<id, struct (ExecutionPoint * ExecutionPoint)>

    /// Performance counters — incremented during execution
    stats : InterpreterStats

    /// Set by the instruction that wants to push a frame, read by the loop that pushes it.
    mutable frameToPush : CallFrame voption

    /// The frame at each depth of the current stack: `stackAt[d]` is the frame at depth `d`,
    /// for `d` up to `currentFrame.depth`. Slots above that are leftovers and never read. It
    /// lets the lambda return checks ask "is this frame still running?" in one lookup.
    /// Grows as needed.
    mutable stackAt : CallFrame[]

    /// Source of frame ids. Per-VM rather than global because a VM's interpreter loop is single-threaded,
    /// so this needs no synchronization -- and a process-global counter would need it: tests run VMs in
    /// parallel, and a non-atomic shared increment hands two frames the same id, which the tracer and
    /// the callback checks (`isLive`) then cannot tell apart.
    mutable frameIdCounter : int64

    /// A new number each time a VM is created or reused. Frame ids start over when a VM
    /// is reused, so a frame id alone can point at the wrong frame. Pairing it with this
    /// tells `LambdaReturnExpectation` whether the frame it saved is still the same one.
    mutable runId : int64

    /// Instructions this VM may still run before the scheduler takes the thread back.
    ///
    /// `Interpreter.runFrames` counts it down and stops at zero, which it reports as
    /// `FrameBudget`; `Scheduler.Step` refills it before every slice. Negative means unlimited,
    /// which is what a VM nobody schedules runs with (`execute`, and the VM the HTTP server's
    /// handler path builds for a callable of its own).
    mutable budget : int64

    /// Reads this VM's calls handed back as promises that have not landed yet, for `ps`.
    mutable inflight : int

    /// Every read this VM's calls handed back as a promise, landed or not, for the end of the
    /// run: a run does not end until its reads have, and a read nobody looked at that failed
    /// fails the run there. Null until the first one.
    mutable pendingReads : ResizeArray<Promise>

    /// A builtin body asking for a callable to be applied on its behalf, in this VM, as a frame
    /// of its own (`Interpreter.requestApply`): the callable, its first argument and any second,
    /// and what to call with the result. Read and cleared by the interpreter right after the
    /// body returns, which then pushes the frame instead of using the body's result. Null
    /// `pendingNext` means no request. Four slots rather than a record, so a chain of a thousand
    /// applications allocates nothing for them; one builtin is in flight per VM at a time.
    mutable pendingNext : Dval -> Dval
    mutable pendingApplicable : Applicable
    mutable pendingArg : Dval
    mutable pendingSecond : Dval voption
    /// For a request made after the builtin's body had already waited (a stream pulling from
    /// the network, then applying its transform): what records the chain's final result in the
    /// trace, left here by the body's completion for the landing site to pick up. Null when
    /// nothing records.
    mutable pendingFinish : Dval -> unit

    /// A builtin body naming a host operation for the interpreter to perform on its behalf
    /// (`Interpreter.requestHost`): the operation, and what to do with its outcome. The body
    /// returns a placeholder; the interpreter performs the operation through the checked host
    /// boundary, under the body's access, and continues with `pendingHostNext`. Null
    /// `pendingHostOp` means no request. Read and cleared right after the body returns (or
    /// lands, or a continuation answers).
    mutable pendingHostOp : HostTypes.Operation
    mutable pendingHostNext : Result<HostTypes.Response, HostTypes.Failure> -> Dval
    /// The host operation this VM is waiting on right now, for `ps`. Null when none. Written by
    /// the interpreter around the wait and read best-effort from other threads.
    mutable hostInflight : HostTypes.Operation

    /// The value the root frame returned, set when it pops.
    /// Frames from a lambda this VM's builtins applied in a borrowed VM, for the error path only.
    ///
    /// `executeApplicable` runs the lambda in its own VM, so those frames are not reachable from
    /// this one's parent chain, and an error inside `List.map`'s lambda would otherwise report a
    /// call stack that stops at the caller. Set immediately before raising and read by
    /// `callStackFromVM`; empty every other moment.
    mutable nestedCallStack : CallStack

    mutable finalResult : Dval voption

    /// When each frame was pushed, so a package fn can be timed on the way out.
    ///
    /// Lives on the VM, not on `InterpreterStats`, and that is load-bearing. Frame ids come from
    /// `nextFrameId`, which counts *per VM*, so two VMs both emit 1, 2, 3... With telemetry off --
    /// the default -- every VM shares one `InterpreterStats`, so keying this off it meant a lambda
    /// applied by a builtin (which runs on a pooled VM) collided with the calling VM's ids: one
    /// overwrote the other, the return path's `Remove` dropped the survivor, and the profile
    /// silently under-reported functions called from inside a `map`/`filter`/`fold` lambda.
    framePushTimestamps : Dictionary<uuid, int64>

    /// How many calls of each package fn are under way, so a recursive fn's time is taken only
    /// at its outermost call. Like `framePushTimestamps`, only while `dark profile` times calls.
    openPackageFns : Dictionary<Hash, int>

    /// Scratch space for the bindings a match pattern produces, reused across every `match` the VM
    /// evaluates. Returning a `List<Register * Dval>` instead costs a tuple and a cons per bound
    /// variable on every pattern *tried*, including every one that fails.
    ///
    /// A buffer rather than writing straight into the registers, because a pattern can fail halfway:
    /// the caller applies these only once the whole pattern has matched, and an or-pattern's failed
    /// alternative truncates back to where it started.
    matchBindings : ResizeArray<struct (Register * Dval)>

    /// Popped frames, with their register files still attached, bucketed by register count and handed
    /// back out to the next push of that size. A frame and its registers are what pushing a call costs,
    /// and nothing holds either past the pop: a lambda copies the values it closes over, a receiver
    /// call copies its receiver, the tracer is handed lists, and only a child,
    /// popped first, links to a frame. Per-VM, so single-threaded and needing no synchronization.
    framePool : ResizeArray<Stack<CallFrame>>
  }

  static member create(instrs : Option<tlid> * Instructions) : VMState =
    VMState.createWithStats (instrs, InterpreterStats.create ())

  /// [create], counting into [stats] rather than the set [InterpreterStats.create] picks.
  static member createWithStats
    (
      instrs : Option<tlid> * Instructions,
      stats : InterpreterStats
    ) : VMState =
    let tlid, instrs = instrs

    let rootCallFrameID = System.Guid.NewGuid()

    let struct (rootInstrs, rootSymbols) = DebugSymbols.split instrs.instructions

    let rootInstrData : InstrData =
      { instructions = List.toArray rootInstrs
        resultReg = instrs.resultIn
        symbols = lazy rootSymbols
        quick = QuickOps.None
        directCalls = Array.empty }

    let rootCallFrame : CallFrame =
      { id = rootCallFrameID
        depth = 0
        executionPoint = Source
        access = Permissions.Access.denyAll
        instrData = rootInstrData
        expectedReturnType = ValueNone
        expectedLambdaReturn = ValueNone
        boundImpls = []
        programCounter = 0
        registers = Array.zeroCreate instrs.registerCount
        argBufs = Array.empty
        typeSymbolTable = TST.empty
        parent = ValueNone
        continuation = Unchecked.defaultof<_>
        finish = Unchecked.defaultof<_>
        requestAccess = Unchecked.defaultof<_>
        appliedLambda = ValueNone }

    { threadID = System.Guid.NewGuid()
      currentFrame = rootCallFrame
      activeAccess = rootCallFrame.access
      rootInstrData = struct (tlid, rootInstrData)
      pooledRootFrame = ValueNone
      lambdaInstrDataCache = Dictionary()
      lambdaSymbols = Dictionary()
      lambdaEpCache = Dictionary()
      stats = stats
      frameToPush = ValueNone
      stackAt = Array.create 64 rootCallFrame
      frameIdCounter = 0L
      runId = VMRuns.next ()
      budget = -1L
      inflight = 0
      pendingReads = null
      pendingNext = Unchecked.defaultof<_>
      pendingFinish = Unchecked.defaultof<_>
      pendingHostOp = Unchecked.defaultof<_>
      pendingHostNext = Unchecked.defaultof<_>
      hostInflight = Unchecked.defaultof<_>
      pendingApplicable = Unchecked.defaultof<_>
      pendingArg = DUnit
      pendingSecond = ValueNone
      nestedCallStack = []
      finalResult = ValueNone
      matchBindings = ResizeArray()
      framePushTimestamps = Dictionary()
      openPackageFns = Dictionary()
      framePool = ResizeArray() }

  /// Re-point a finished VM at a new tiny program, instead of building another one.
  ///
  /// `executeApplicable` and `executeFunction` each build a two- or three-instruction program and run
  /// it. Constructing a `VMState` for that is two GUIDs, five dictionaries, a `ResizeArray` and a
  /// stats block: invisible once per call, and very much not invisible once per element of a
  /// `List.map`, which is one per element.
  ///
  /// Only valid on a VM whose frames have all popped, which is what returning it to the pool means.
  /// The per-VM lambda caches are deliberately kept: they are keyed by expression id, so reuse warms
  /// them across applications instead of discarding them every time.
  static member reuseFor
    (
      vm : VMState,
      tlid : Option<tlid>,
      instrData : InstrData,
      registerCount : int
    ) : VMState =
    // Keep the id when the frame is kept. `Guid.NewGuid()` draws from the cryptographic RNG, which
    // is why `nextFrameId` exists for pushes; this runs once per lambda application, so it is the
    // same trap. Frame identity is internal to a VM -- the callback checks and the tracer's per-frame
    // maps key on it and it never leaves -- and the previous application's
    // frames are gone, so reusing the id collides with nothing.
    let rootCallFrameID =
      match vm.pooledRootFrame with
      | ValueSome frame -> frame.id
      | ValueNone -> System.Guid.NewGuid()

    // The frame itself is reused where there is one to reuse, and so are its registers when they
    // are big enough. Every field of a `CallFrame` is mutable, and the frame is only reachable from
    // this VM, which is out of the pool for as long as this call runs.
    let rootCallFrame =
      match vm.pooledRootFrame with
      | ValueSome(frame : CallFrame) ->
        frame.id <- rootCallFrameID
        frame.depth <- 0
        frame.executionPoint <- Source
        frame.instrData <- instrData
        frame.expectedReturnType <- ValueNone
        frame.expectedLambdaReturn <- ValueNone
        frame.boundImpls <- []
        frame.appliedLambda <- ValueNone
        frame.programCounter <- 0
        frame.typeSymbolTable <- TST.empty
        frame.parent <- ValueNone
        frame.access <- Permissions.Access.denyAll
        frame.continuation <- Unchecked.defaultof<_>
        frame.finish <- Unchecked.defaultof<_>
        if frame.registers.Length < registerCount then
          frame.registers <- Array.zeroCreate registerCount
        else
          System.Array.Clear(frame.registers, 0, registerCount)
        frame
      | ValueNone ->
        { id = rootCallFrameID
          depth = 0
          executionPoint = Source
          instrData = instrData
          expectedReturnType = ValueNone
          expectedLambdaReturn = ValueNone
          boundImpls = []
          programCounter = 0
          access = Permissions.Access.denyAll
          registers = Array.zeroCreate registerCount
          argBufs = Array.empty
          typeSymbolTable = TST.empty
          parent = ValueNone
          continuation = Unchecked.defaultof<_>
          finish = Unchecked.defaultof<_>
          requestAccess = Unchecked.defaultof<_>
          appliedLambda = ValueNone }

    vm.pooledRootFrame <- ValueSome rootCallFrame
    vm.currentFrame <- rootCallFrame
    vm.stackAt[0] <- rootCallFrame
    vm.activeAccess <- rootCallFrame.access
    vm.rootInstrData <- struct (tlid, instrData)
    vm.frameToPush <- ValueNone
    vm.frameIdCounter <- 0L
    vm.runId <- VMRuns.next ()
    vm.budget <- -1L
    vm.inflight <- 0
    vm.pendingReads <- null
    vm.pendingNext <- Unchecked.defaultof<_>
    vm.pendingApplicable <- Unchecked.defaultof<_>
    vm.pendingArg <- DUnit
    vm.pendingSecond <- ValueNone
    vm.pendingFinish <- Unchecked.defaultof<_>
    vm.pendingHostOp <- Unchecked.defaultof<_>
    vm.pendingHostNext <- Unchecked.defaultof<_>
    vm.hostInflight <- Unchecked.defaultof<_>
    vm.nestedCallStack <- []
    vm.finalResult <- ValueNone
    vm.matchBindings.Clear()
    vm.framePushTimestamps.Clear()
    vm.openPackageFns.Clear()
    // `framePool` is deliberately *not* cleared. It holds frames that have already been returned,
    // keyed by register count, for the next push to reuse -- so clearing it here threw away the
    // pool on every application and made each one allocate its lambda's frame afresh.
    vm


  static member createWithoutTLID(instrs : Instructions) : VMState =
    VMState.create (None, instrs)



// -- Spreading (`LibExecution.Spread`) --

type SpreadCount =
  | Spreads = 0
  | Fallbacks = 1
  | PredictedPure = 2
  | PredictedImpure = 3
  | PredictedUnknown = 4
  | PredictionFailures = 5
  | Chunks = 6
  /// The probe said spread, but not two chunks could start (no free worker or slot).
  | NoChunks = 7

/// What spreading did in one run, for the `spread` telemetry event and tests. Counted from every
/// process of the run at once, so atomically.
type SpreadCounts() =
  let counts : int64[] = Array.zeroCreate 8
  member _.Add(which : SpreadCount) : unit =
    System.Threading.Interlocked.Increment(&counts[int which]) |> ignore<int64>
  member _.Get(which : SpreadCount) : int64 =
    System.Threading.Interlocked.Read(&counts[int which])

/// What a process may do besides compute (`Interpreter.spreadRefuses`).
[<RequireQualifiedAccess>]
type ComputeOnly =
  /// Anything: an ordinary process.
  | No
  /// Compute, and read the package store: a spread chunk. `snapshot` is the store's version as
  /// of the first read any chunk of the spread makes, which the spread checks again before it
  /// takes a chunk, so every chunk it takes read one store (`Spread`).
  | WithStoreReads of snapshot : Lazy<int64>
  /// Compute and nothing else: a chunk that cannot check the store.
  | Yes
  /// Compute, and make the reads that are handed back in flight (an HTTP GET): a function of a
  /// read that lands off the program's order (`Spread.whenLanded`), so the redirect a GET's
  /// response asks for is followed there. A read may land in any order; nothing else may.
  | AndReadsInFlight

  /// Anything but `No`.
  member this.Limits : bool =
    match this with
    | No -> false
    | WithStoreReads _
    | Yes
    | AndReadsInFlight -> true

/// How list ops decide to spread. Set once per run by the host (`exec.spread*`).
type SpreadSettings =
  {
    /// `exec.spread`, `dark --no-spread`.
    on : bool
    /// Interpreted instructions the rest of a list must be projected to take before it is worth
    /// spreading. 0 spreads anything with two elements left, which tests use.
    crossover : int64
    /// The least an element must cost, in instructions, before an op spreads. Not applied at
    /// crossover 0.
    minPerElement : int64
    /// The least work, in instructions, worth a chunk of its own.
    minChunk : int64
    /// Chunks per idle worker, so one slow chunk does not leave the other cores waiting.
    chunksPerWorker : int
    /// Spread only onto workers with nothing on them. Off in tests that need every map to
    /// spread whatever else the box is doing.
    idleOnly : bool
    /// Skip a callable known to reach an effect (`Spread.predict`) rather than try it.
    predict : bool
    counts : SpreadCounts
  }

  /// The shipped settings, from the grid in `scripts/perf/workloads/probes/spread.dark`
  /// (`docs/perf/history.md`): forced spreading lost at about 420 instructions of work and first
  /// won at about 1,700; a 3-instruction body never paid and a 26-instruction one did; a chunk
  /// costs 3.3 to 5 KB to start.
  static member defaults() : SpreadSettings =
    { on = true
      crossover = 10_000L
      minPerElement = 20L
      minChunk = 2_000L
      chunksPerWorker = 2
      idleOnly = true
      predict = false
      counts = SpreadCounts() }

/// The scheduler's host settings (`exec.*`), set once per run by the host (`Cli.fs`).
type ExecSettings =
  {
    /// How many worker schedulers a group starts: one per core unless the host says otherwise
    /// (`exec.workers`).
    workers : int
    /// Per-process caps, expert settings (`exec.maxInstructions`, `exec.maxBytes`); 0 is no cap.
    /// A process over either is finished with a plain reason before its next slice, the way a
    /// cancel ends it, so a runaway loop or an allocation storm cannot take the box; `ps` shows
    /// what each has used.
    maxInstructions : int64
    maxBytes : int64
    /// How often the store is polled for a change (`PRAGMA data_version`) while a process waits
    /// on `StoreChanged` (`exec.storePollMs`): the ceiling on how long a saved edit takes to
    /// REACH a live view, which is about half of how long it takes to repaint one (the other half
    /// is the reload, which drops every name cache and so pays for a cold render).
    ///
    /// A poll is cheap, so this is not a cost decision, and the timer only runs while something
    /// is actually watching. A save lands as several ops, but `StorePoll` settles for one quiet
    /// tick, so a save arrives once however many ops it took, and the interval decides only how
    /// soon you hear about it.
    storePollMs : int
    /// Test-only: called by `Subscribe` with the waiting process and the one it waits on, after
    /// the `ExecDone` watcher is registered and before the check for a process already over, so
    /// a test can finish the awaited process in exactly that gap.
    betweenWatchAndCheck : System.Guid -> System.Guid -> unit
  }

  static member defaults() : ExecSettings =
    { workers = max 1 System.Environment.ProcessorCount
      maxInstructions = 0L
      maxBytes = 0L
      storePollMs = 25
      betweenWatchAndCheck = fun _ _ -> () }

/// A callable a spread fell back from: a lambda by its expression, a named fn by its name.
[<Struct>]
type SpreadCallable =
  | SpreadLambda of exprId : int64
  | SpreadNamed of name : FQFnName.FQFnName


// -- Builtins --
type BuiltInParam =
  {
    name : string
    typ : TypeReference
    blockArgs : List<string>
    description : string
    /// The body only moves the values this parameter's type variables stand for, never looks
    /// at them (`Param.moved`), so a read in flight can stand in for one. A body that does look
    /// (`unwrap`, at the case) looks through the shell and waits itself for what it cannot see.
    /// Only meaningful on a type of `'a`, `List<'a>` or `Dict<'a>`; `Builtin.Tests` holds every
    /// declaration to that.
    moves : bool
    /// A declaration can refine the parameter type error emitted before its body runs.
    onTypeMismatch : (RuntimeError.Error -> RuntimeError.Error) voption
  }

  static member make
    (name : string)
    (typ : TypeReference)
    (description : string)
    : BuiltInParam =
    assert_ "make called on TFn" [ "name", name ] (not (typ.isFn ()))
    { name = name
      typ = typ
      description = description
      blockArgs = []
      moves = false
      onTypeMismatch = ValueNone }

  /// `make`, for a parameter whose `'a` values the body only moves: stores, returns, counts or
  /// hands to a callback, but never compares, hashes, sorts, prints or serializes without
  /// waiting for them first.
  static member moved
    (name : string)
    (typ : TypeReference)
    (description : string)
    : BuiltInParam =
    { BuiltInParam.make name typ description with moves = true }

  static member makeWithArgs
    (name : string)
    (typ : TypeReference)
    (description : string)
    (blockArgs : List<string>)
    : BuiltInParam =
    assert_ "makeWithArgs not called on TFn" [ "name", name ] (typ.isFn ())
    { name = name
      typ = typ
      description = description
      blockArgs = blockArgs
      moves = false
      onTypeMismatch = ValueNone }


type BuiltInValue =
  { name : FQValueName.Builtin
    typ : TypeReference
    description : string
    deprecated : Deprecation<FQValueName.FQValueName>
    body : Dval }

/// A built-in standard library function
///
/// (Generally shouldn't be accessed directly,
/// except by a single stdlib Package fn that wraps it)
type BuiltInFn =
  {
    name : FQFnName.Builtin
    typeParams : List<string>
    parameters : List<BuiltInParam>
    returnType : TypeReference
    description : string
    previewable : Previewable
    deprecated : Deprecation<FQFnName.FQFnName>
    /// Conservative effects of invoking this builtin. Scoped host effects
    /// construct an exact `Permissions.Request` in their body.
    callEffects : Set<Effects.Effect>
    fn : BuiltInFnSig
  }

/// Cached data needed to call a package function: its instructions and the
/// restrictions applied when entering its frame.
and PackageFnCallData =
  {
    instrData : InstrData

    /// `packagePolicy`'s last answer here: safe, as one closure answers from a fixed snapshot.
    mutable policy : PackagePolicyMemo

    /// The parameters that take a callback, as (index, name, what the callback should
    /// return). Empty for most fns.
    fnParams : (struct (int * string * TypeReference))[]

    /// What entering the fn needs on every call -- its free type variables, its parameters as a
    /// list, the execution point its frames run under -- worked out once with the rest of this, so
    /// a call looks the fn up once rather than once for each.
    freeTVars : Set<string>
    paramList : List<PackageFn.Parameter>
    executionPoint : ExecutionPoint

    /// The parameters and return type with their aliases replaced by what they name, for the
    /// checks on every call: a value carries the aliased type's name, so this lets them match it
    /// directly. A failed check reports the types as written.
    checkedParams : List<PackageFn.Parameter>
    checkedReturnType : TypeReference

    /// The builtin this fn is a bare forwarder for (`Interpreter.thinWrapperOf`), resolved
    /// against the table of the execution state whose cache holds this, which every state
    /// sharing that cache also has. A call to a forwarder runs the builtin with no frame.
    thinWrapper : BuiltInFn voption

    /// Whether that builtin is one `invokeBuiltin` needs to check nothing for before running it
    /// (`Interpreter.isPlainPure`), so a call to the forwarder can go straight to the body.
    plainPure : bool

    /// That builtin's `FastOps` tag, if it is an operator.
    fastOpTag : int voption

    /// No callback parameter, no bounds and not a forwarder: what `Interpreter.tryCallKnown`
    /// needs of the fn itself.
    plainEntry : bool

    /// Whether the fn is a harmful deprecation on this branch, as of this package generation:
    /// what `isHarmful` answers until a fold moves the generation on (`Interpreter.isHarmfulHere`).
    harmful : struct (Branching.BranchId * int * bool)

    /// The fn itself, so a call that finds this needs no fetch. It is content-addressed: the
    /// hash this is cached under always names this fn.
    fn : PackageFn.PackageFn
  }

and BuiltInFnSig =
  // (exeState * vmState * typeArgs * fnArgs) -> result
  //
  // Arguments arrive as an *array*. An `FSharpList` costs a cons per argument on every builtin call,
  // which in call-heavy code is the single largest source of allocation; an array is one allocation,
  // and unlike a list it can be a reused buffer -- which is what `CallFrame.argBufs` hands over.
  //
  // A *struct* tuple, because a reference tuple is another heap object per call. The price is that
  // every implementation's pattern has to say `struct (...)`.
  (struct (ExecutionState * VMState * List<TypeReference> * Dval[])) -> Dval


/// Functionally written in F# and shipped with the executable
/// Both are `Dictionary` rather than `Map`. The set is fixed once the process starts and is looked up
/// on every builtin call, and an F# `Map` charges twice for that: a tree node per entry per rebuild
/// (and `combine` rebuilds at every nesting level, so each builtin lands in a balanced tree several
/// times), plus an O(log n) walk of generic structural comparisons on every lookup.
and Builtins =
  { values : Dictionary<FQValueName.Builtin, BuiltInValue>
    fns : Dictionary<FQFnName.Builtin, BuiltInFn> }





/// What `Impure` builtins did in a package test running inside the runner's process.
and ImpureInRunner =
  | NoImpure
  /// Only ones that answer the same in the runner as in a worker ran
  /// (`Interpreter.sameInRunner`). The test finishes here, but its pass is not reused.
  | SameInRunner
  /// Any other stopped the test before the call.
  | StoppedAtImpure

// Used for testing
and TestContext =
  {
    /// Set only while executing a package test, including its nested calls.
    isPackageTest : bool
    /// Package tests receive a fresh context. Observation builtins use atomic
    /// access so explicitly spawned children may safely share their test's count.
    mutable sideEffectCount : int
    /// Set for a package test running inside the runner's own process. An `Impure` builtin
    /// call stops it before the call is made, and the test runs again in a worker.
    inRunner : bool
    /// How far `Impure` calls got in such a test.
    mutable impureInRunner : ImpureInRunner

    mutable exceptionReports : List<string * string * Metadata>
    postTestExecutionHook : TestContext -> unit
  }


and ExceptionReporter = ExecutionState -> VMState -> Metadata -> exn -> unit

and Notifier = ExecutionState -> VMState -> string -> Metadata -> unit

/// All state set when starting an execution; non-changing
/// (as opposed to the VMState, which changes as the execution progresses)
/// What can be known about a callable, before it runs, for a list op deciding whether to spread
/// it: would anything it reaches take an effect ordinal (`Interpreter.spreadRefuses`)? Only a
/// prediction. A spread chunk refuses such a call whatever was predicted, so a wrong `Pure`
/// costs one wasted spread and never a reordered effect.
and [<RequireQualifiedAccess>] Purity =
  /// Nothing it can reach takes an ordinal.
  | Pure
  /// Something it can reach does. Not necessarily on every path: a body that prints only on
  /// an error is `Impure` too.
  | Impure
  /// The analysis could not tell: a callable it cannot see the target of, a trait call decided
  /// at run time, code it could not load.
  | Unknown

and ExecutionState =
  { // -- Set consistently across a runtime --
    tracing : Tracing.Tracing
    /// What a tracer made under this state may keep.
    traceCaps : Tracing.Caps
    test : TestContext

    /// Memoization of what a package-fn call needs (`PackageFnCallData`).
    /// Shared across VMs, so a callback's VM finds what its caller's already worked out.
    packageFnCallCache :
      System.Collections.Concurrent.ConcurrentDictionary<FQFnName.Package, PackageFnCallData>

    /// Called to report exceptions
    reportException : ExceptionReporter

    /// Called to notify that something of interest (that isn't an exception)
    /// has happened.
    ///
    /// Useful for tracking behaviour we want to deprecate, understanding what
    /// users are doing, etc.
    notify : Notifier

    // -- Set per-execution --
    /// The complete builtin set used to create this state; `fns.builtIn` and
    /// `values.builtIn` are interpreter-facing views.
    builtins : Builtins

    types : Types
    traits : Traits
    fns : Functions
    values : Values

    /// Permission context for this execution, including instance and run rules.
    access : Permissions.Access

    /// What the run was granted beside the policy: the bind `serve --port` names. A state the
    /// run builds later from the instance policy, such as the one a server's request handler
    /// runs under, gets these too.
    runGrants : Permissions.Policy

    /// Host handles belong to this execution, never a process-global guest table.
    descriptorSession : Lazy<HostDescriptors.Session>

    /// What the host decided at startup: the guest HTTP client, the worker executable, the rundir.
    host : Host.Config

    /// The package store this execution reads and writes.
    store : Store

    /// The clock this execution reads and sleeps on. Real, except in tests.
    clock : HostClock.Clock

    /// Where `Uuid.generate` and `Random.*` draw from. Real, except in tests.
    random : HostRandom.Random

    /// Resolve an entry's exact name and version to its approval. `None`
    /// means a bundled or script-local helper that inherits invocation access.
    packagePolicy : Option<string> -> FQFnName.Package -> Option<Permissions.Policy>

    /// Host-only permission to modify stored policies. Guest executions never
    /// receive it.
    canManagePolicies : bool

    /// True for a bundled Darklang function trusted to call first-party-only
    /// builtins. Defaults to false.
    isBundledPackageFn : FQFnName.Package -> bool

    /// Denials raised under this state, in occurrence order. Hosts give each
    /// guest run a fresh list to distinguish policy denials from other errors.
    deniedRequests : ResizeArray<PermissionDenialRecord>

    /// Run an applicable to completion on a borrowed VM, as a builtin applying a
    /// callback does. Filled in by `Execution.createState`, which is where that
    /// machinery lives (it comes after the interpreter in compile order). The
    /// interpreter itself uses it for one thing: a receiver call `p.show` on a
    /// one-argument method, which is a full call rather than one waiting for more arguments.
    callApplicable :
      ExecutionState
        -> Permissions.Access
        -> Applicable
        -> NEList<Dval>
        -> System.Threading.Tasks.Task<ExecutionResult>

    /// Content-addressed persistent blob store (`package_blobs`).
    /// Ephemeral blobs carry their bytes inline and need no store;
    /// promotion (see `Bytes.promote`) writes them here.
    ///
    /// `pm-sweep-blobs` drops rows no `package_values.rt_dval` points at. Traces keep their
    /// own copy of the blobs they hold (`trace_blobs`), so they never point here.
    blobs : BytesStore

    /// Escape hatch for `Harmful`-marked fns: when true, the interpreter
    /// still sees `fns.isHarmful` return true, but proceeds anyway (and
    /// can still `notify` for observability). Tests, sandboxes, security
    /// research set this; `run --allow-harmful` / `eval --allow-harmful`
    /// toggle it for one-offs.
    allowHarmful : bool

    /// A process running part of a list op spread across cores (`List.map` and its siblings
    /// deciding for themselves). Such a process may not make a call `Interpreter.spreadRefuses`:
    /// the call is refused before it does anything, the process fails, and the spreader runs
    /// that part again serially in the original process, where the effect happens in its proper
    /// order. Also stops a spread inside a spread.
    computeOnly : ComputeOnly

    spread : SpreadSettings

    exec : ExecSettings

    /// Whether a package fn is pure in the sense of `Purity`, over everything it can reach.
    /// Supplied by the host, which can read the store (`LibDB.PackagePermissions.purity`);
    /// `Unknown` for everything by default, which is always safe.
    fnPurity : FQFnName.Package -> Purity

    /// The account this run is attributed to (the developer behind a
    /// commit / script run / handler invocation). `None` means
    /// unattributed — outer-CLI bootstrapping, tests, anonymous
    /// builtin invocations all leave this empty. The trace insert
    /// reads it; commit ops carry the same id separately.
    accountID : Option<System.Guid>

    /// The branch this run resolves names against. An ID, not a name.
    ///
    /// It rides on the state rather than being read from process globals down in the stack, so that a
    /// run against a branch you aren't sitting on is expressible, and so the pretty printers -- which
    /// turn hashes back into names -- can answer for the branch that produced the value instead of
    /// always answering for main. A branch-authored type printed against main has no name and renders
    /// as its hash.
    branchId : Branching.BranchId

    /// Where this run prints: the console, or a capture kept for whoever started it (a workspace
    /// pane). Processes it spawns inherit it with the rest of the state.
    output : NonBlockingConsole.Output
  }


/// Made with `Types.ofPackage`, which gives each one its own caches: tests mint their own package
/// managers and reuse type names across different declarations, so a cache keyed on the name alone
/// is only right per `Types`.
and Types =
  {
    package : FQTypeName.Package -> Option<PackageType.PackageType>
    /// Declarations already looked up (`Types.find`).
    declarations :
      ConcurrentDictionary<FQTypeName.FQTypeName, Option<TypeDeclaration.T>>
    /// Types already resolved (`TypeChecker.resolveType`).
    resolved :
      ConcurrentDictionary<FQTypeName.FQTypeName, FQTypeName.FQTypeName *
      List<string * ValueType> *
      TypeDeclaration.Definition>
  }

/// Trait lookup by hash. Its one field is named unlike `Types.package` so that a
/// `{ package = … }` record literal keeps inferring `Types`.
and Traits = { trait_ : FQTraitName.Package -> Option<Trait.Trait> }

and Values =
  {
    builtIn : Dictionary<FQValueName.Builtin, BuiltInValue>
    package : FQValueName.Package -> Option<PackageValue.PackageValue>
    /// A secret's handle, by the secret's hash.
    secret : Hash -> Option<SecretRef>
  }

/// Byte storage access wired onto the ExecutionState. `get` resolves a
/// content-addressed hash to bytes (or None if the hash is missing);
/// `persist` writes bytes to `package_blobs` via INSERT OR IGNORE.
/// Needed inside builtins that manipulate blobs — eg.
/// `Base16.encode : Bytes -> String` has to dereference its arg.
and BytesStore =
  { get : string -> Option<byte[]>; persist : string -> byte[] -> unit }

and Functions =
  {
    builtIn : Dictionary<FQFnName.Builtin, BuiltInFn>
    package : FQFnName.Package -> Option<PackageFn.PackageFn>
    /// `PackageManager.isHarmful` checked with the calling state's branch.
    isHarmful : Branching.BranchId -> FQFnName.Package -> bool
    /// `PackageManager.implCandidates`; the interpreter passes the state's branch.
    implCandidates : Branching.BranchId -> FQTraitName.Package -> List<ImplCandidate>
    implCandidatesByMethod : Branching.BranchId -> string -> List<ImplCandidate>
    /// `PackageManager.implSelectionMemo` and `implGeneration`.
    implSelectionMemo :
      ConcurrentDictionary<struct (Branching.BranchId * Hash * string * KnownType), struct (int *
      FQFnName.Package)>
    implGeneration : unit -> int
  }



module Types =
  let ofPackage
    (package : FQTypeName.Package -> Option<PackageType.PackageType>)
    : Types =
    { package = package
      declarations = ConcurrentDictionary()
      resolved = ConcurrentDictionary() }

  let empty = ofPackage (fun _ -> None)

  /// Caching the whole `Option` means a hit allocates nothing. Concurrent, and it has to be: the
  /// test suite runs its cases in parallel against one `Types`.
  let find
    (types : Types)
    (name : FQTypeName.FQTypeName)
    : Option<TypeDeclaration.T> =
    let cache = types.declarations

    match Lookup.tryFindV name cache with
    | ValueSome hit -> hit
    | ValueNone ->
      match name with
      | FQTypeName.Package pkg ->
        let decl = types.package pkg |> Option.map _.declaration
        // A miss isn't cached: a type absent now could be present later, and this cache has no
        // way to hear about it. Same rule as the package manager's own cache.
        if Option.isSome decl then cache[name] <- decl
        decl

  /// Swap concrete types for type parameters. A part with nothing to swap is returned as
  /// is rather than rebuilt.
  let rec substitute
    (typeParams : List<string>)
    (typeArguments : List<TypeReference>)
    (typ : TypeReference)
    : TypeReference =
    let inline same (a : 'a) (b : 'a) = obj.ReferenceEquals(a, b)
    match typ with
    | TUnit
    | TBool
    | TInt8
    | TUInt8
    | TInt16
    | TUInt16
    | TInt32
    | TUInt32
    | TInt64
    | TUInt64
    | TInt128
    | TUInt128
    | TBigInt
    | TFloat64
    | TFloat32
    | TDecimal
    | TChar
    | TString
    | TUuid
    | TDateTime
    | TBytes
    | TSecret -> typ

    | TStream t ->
      let t' = substituteIn typeParams typeArguments t
      if same t t' then typ else TStream t'
    | TTuple(t1, t2, rest) ->
      let t1' = substituteIn typeParams typeArguments t1
      let t2' = substituteIn typeParams typeArguments t2
      let rest' = substituteAll typeParams typeArguments rest
      if same t1 t1' && same t2 t2' && same rest rest' then
        typ
      else
        TTuple(t1', t2', rest')
    | TList t ->
      let t' = substituteIn typeParams typeArguments t
      if same t t' then typ else TList t'
    | TDict(k, v) ->
      let k' = substituteIn typeParams typeArguments k
      let v' = substituteIn typeParams typeArguments v
      if same k k' && same v v' then typ else TDict(k', v')

    | TCustomType(name, args) ->
      let args' = substituteAll typeParams typeArguments args
      if same args args' then typ else TCustomType(name, args')

    | TFn(args, ret) ->
      let head' = substituteIn typeParams typeArguments args.head
      let tail' = substituteAll typeParams typeArguments args.tail
      let ret' = substituteIn typeParams typeArguments ret
      if same args.head head' && same args.tail tail' && same ret ret' then
        typ
      else
        TFn({ head = head'; tail = tail' }, ret')

    | TVariable v ->
      if typeParams.Length = typeArguments.Length then
        match List.tryFindIndex (fun p -> p = v) typeParams with
        | Some i -> List.item i typeArguments
        | None ->
          Exception.raiseInternal "No type argument found for type parameter" []
      else
        Exception.raiseInternal
          $"typeParams and typeArguments have different lengths"
          [ "typeParams", typeParams; "typeArguments", typeArguments ]

  // Check each recursive descent; an outer check cannot protect a deep type.
  and private substituteIn
    (typeParams : List<string>)
    (typeArguments : List<TypeReference>)
    (typ : TypeReference)
    : TypeReference =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    substitute typeParams typeArguments typ

  and private substituteAll
    (typeParams : List<string>)
    (typeArguments : List<TypeReference>)
    (types : List<TypeReference>)
    : List<TypeReference> =
    match types with
    | [] -> types
    | t :: rest ->
      let t' = substituteIn typeParams typeArguments t
      let rest' = substituteAll typeParams typeArguments rest
      if obj.ReferenceEquals(t, t') && obj.ReferenceEquals(rest, rest') then
        types
      else
        t' :: rest'


module TypeReference =
  let result (t1 : TypeReference) (t2 : TypeReference) : TypeReference =
    TCustomType(
      { originalName = []
        resolved = Ok(FQTypeName.fqPackage (PackageRefs.Type.Stdlib.result ())) },
      [ t1; t2 ]
    )

  let option (t : TypeReference) : TypeReference =
    TCustomType(
      { originalName = []
        resolved = Ok(FQTypeName.fqPackage (PackageRefs.Type.Stdlib.option ())) },
      [ t ]
    )

  // Key by object identity: signatures reuse references, and structural hashing
  // of deeply nested types can exhaust the native stack.
  // Scope resolutions to their package manager, just like the declaration cache.
  type private AliasCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<TypeReference, TypeReference>

  let private aliasCaches =
    System.Runtime.CompilerServices.ConditionalWeakTable<Types, AliasCache>()

  let private newAliasCache =
    System.Runtime.CompilerServices.ConditionalWeakTable<Types, AliasCache>
      .CreateValueCallback(fun _ -> AliasCache())

  let tryResolvedAlias
    (types : Types)
    (typ : TypeReference)
    : TypeReference voption =
    match Lookup.tryFindV types aliasCaches with
    | ValueSome cache -> Lookup.tryFindV typ cache
    | ValueNone -> ValueNone

  let rec unwrapAlias (types : Types) (typ : TypeReference) : TypeReference =
    match typ with
    | TCustomType({ resolved = Ok outerTypeName }, outerTypeArgs) ->
      match tryResolvedAlias types typ with
      | ValueSome resolved -> resolved
      | ValueNone ->
        match Types.find types outerTypeName with
        | Some declaration ->
          let resolved =
            match declaration.definition with
            | TypeDeclaration.Alias target ->
              System
                .Runtime
                .CompilerServices
                .RuntimeHelpers
                .EnsureSufficientExecutionStack()
              let target =
                Types.substitute declaration.typeParams outerTypeArgs target
              unwrapAlias types target
            | _ -> typ
          // Do not cache a chain with a missing declaration; it may arrive later.
          // Cache a resolved record or enum as itself.
          let complete =
            match declaration.definition, resolved with
            | TypeDeclaration.Alias _, TCustomType _ ->
              tryResolvedAlias types resolved |> ValueOption.isSome
            | _ -> true
          if complete then
            aliasCaches.GetValue(types, newAliasCache).AddOrUpdate(typ, resolved)
          resolved
        | None -> typ
    | _ -> typ


  /// A declared `TypeReference` as a `ValueType`.
  ///
  /// Each recursion passes `types` and `tst` explicitly: a `let r = toVT types tst` alias is a
  /// closure over both, built on entry to every call including the scalar ones that never use it.
  ///
  /// Every scalar case comes from `KnownVT`, the same object `Dval.toValueType` returns, so
  /// comparing a value's type against its declared type can settle on reference equality.
  let rec toVT
    (types : Types)
    (tst : TypeSymbolTable)
    (typeRef : TypeReference)
    : ValueType =
    match typeRef with
    | TUnit -> KnownVT.unit
    | TBool -> KnownVT.bool
    | TInt8 -> KnownVT.int8
    | TUInt8 -> KnownVT.uint8
    | TInt16 -> KnownVT.int16
    | TUInt16 -> KnownVT.uint16
    | TInt32 -> KnownVT.int32
    | TUInt32 -> KnownVT.uint32
    | TInt64 -> KnownVT.int64
    | TUInt64 -> KnownVT.uint64
    | TInt128 -> KnownVT.int128
    | TUInt128 -> KnownVT.uint128
    | TBigInt -> KnownVT.bigInt
    | TFloat64 -> KnownVT.float
    | TFloat32 -> KnownVT.float32
    | TDecimal -> KnownVT.decimal
    | TChar -> KnownVT.char
    | TString -> KnownVT.string
    | TUuid -> KnownVT.uuid
    | TDateTime -> KnownVT.dateTime
    | TBytes -> KnownVT.bytes
    | TSecret -> ValueType.Known KTSecret

    | TVariable name ->
      match TST.tryFind name tst with
      | ValueSome vt -> vt
      | ValueNone -> ValueType.Unknown

    | TCustomType({ originalName = names; resolved = Error nre }, _) ->
      raiseRTE (RuntimeError.ParseTimeNameResolution(names, nre))

    // Only these can be an alias, or hold something that has to be resolved.
    | TStream _
    | TTuple _
    | TList _
    | TDict _
    | TCustomType _
    | TFn _ -> toVTComposite types tst typeRef

  /// `toVT` over a list. Recursion rather than `List.map`, whose closure would be built even for
  /// the empty list most callers pass.
  and toVTs
    (types : Types)
    (tst : TypeSymbolTable)
    (typeRefs : List<TypeReference>)
    : List<ValueType> =
    match typeRefs with
    | [] -> []
    | t :: rest -> toVT types tst t :: toVTs types tst rest

  and private toVTComposite
    (types : Types)
    (tst : TypeSymbolTable)
    (typeRef : TypeReference)
    : ValueType =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match unwrapAlias types typeRef with
    | TStream inner -> ValueType.Known(KTStream(toVT types tst inner))

    | TTuple(first, second, theRest) ->
      KTTuple(toVT types tst first, toVT types tst second, toVTs types tst theRest)
      |> ValueType.Known

    | TList inner -> ValueType.Known(KTList(toVT types tst inner))

    | TDict(key, value) ->
      ValueType.Known(KTDict(toVT types tst key, toVT types tst value))

    | TCustomType({ resolved = Ok typeName }, typeArgs) ->
      KTCustomType(typeName, toVTs types tst typeArgs) |> ValueType.Known

    | TCustomType({ originalName = names; resolved = Error nre }, _) ->
      raiseRTE (RuntimeError.ParseTimeNameResolution(names, nre))

    | TFn(args, result) ->
      KTFn(NEList.map (toVT types tst) args, toVT types tst result)
      |> ValueType.Known

    // An alias can unwrap to any of the scalar cases handled above.
    | unwrapped -> toVT types tst unwrapped


  /// Convert a KnownType back to a TypeReference
  let rec fromKnownType (kt : KnownType) : TypeReference =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    let fromVT (vt : ValueType) : TypeReference =
      match vt with
      | ValueType.Unknown -> TVariable "_"
      | ValueType.Known kt -> fromKnownType kt

    match kt with
    | KTUnit -> TUnit
    | KTBool -> TBool
    | KTInt8 -> TInt8
    | KTUInt8 -> TUInt8
    | KTInt16 -> TInt16
    | KTUInt16 -> TUInt16
    | KTInt32 -> TInt32
    | KTUInt32 -> TUInt32
    | KTInt64 -> TInt64
    | KTUInt64 -> TUInt64
    | KTInt128 -> TInt128
    | KTUInt128 -> TUInt128
    | KTBigInt -> TBigInt
    | KTFloat64 -> TFloat64
    | KTFloat32 -> TFloat32
    | KTDecimal -> TDecimal
    | KTChar -> TChar
    | KTString -> TString
    | KTUuid -> TUuid
    | KTDateTime -> TDateTime
    | KTBytes -> TBytes
    | KTSecret -> TSecret
    | KTStream inner -> TStream(fromVT inner)
    | KTList inner -> TList(fromVT inner)
    | KTDict(key, value) -> TDict(fromVT key, fromVT value)
    | KTTuple(first, second, rest) ->
      TTuple(fromVT first, fromVT second, List.map fromVT rest)
    | KTCustomType(typeName, typeArgs) ->
      TCustomType(NameResolution.ok typeName, List.map fromVT typeArgs)
    | KTFn(args, ret) -> TFn(NEList.map fromVT args, fromVT ret)


  /// Resolve type variables in a TypeReference using the TypeSymbolTable.
  /// If a variable is not found or resolves to Unknown, it is kept as TVariable.
  let rec resolveTypeVariables
    (tst : TypeSymbolTable)
    (typ : TypeReference)
    : TypeReference =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    let r = resolveTypeVariables tst
    match typ with
    | TUnit
    | TBool
    | TInt8
    | TUInt8
    | TInt16
    | TUInt16
    | TInt32
    | TUInt32
    | TInt64
    | TUInt64
    | TInt128
    | TUInt128
    | TBigInt
    | TFloat64
    | TFloat32
    | TDecimal
    | TChar
    | TString
    | TUuid
    | TDateTime
    | TBytes
    | TSecret -> typ

    | TVariable name ->
      match TST.tryFind name tst |> ValueOption.toOption with
      | Some(ValueType.Known kt) -> fromKnownType kt
      | Some ValueType.Unknown
      | None -> typ // Keep as TVariable if not resolved

    | TList inner -> TList(r inner)
    | TStream inner -> TStream(r inner)
    | TDict(key, value) -> TDict(r key, r value)
    | TTuple(first, second, rest) -> TTuple(r first, r second, List.map r rest)
    | TCustomType(typeName, typeArgs) -> TCustomType(typeName, List.map r typeArgs)
    | TFn(args, ret) -> TFn(NEList.map r args, r ret)



let consoleReporter : ExceptionReporter =
  fun _state _vm (metadata : Metadata) (exn : exn) ->
    printException "runtime-error" metadata exn

let consoleNotifier : Notifier =
  fun _state _vm msg tags ->
    printErr $"A notification happened in the runtime:\n  {msg}\n  {tags}\n\n"
