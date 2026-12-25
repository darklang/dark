/// The types that the user sees
module LibExecution.ProgramTypes

open Prelude


type NameValidator<'name> = 'name -> unit
type NamePrinter<'name> = 'name -> string

let fnNamePattern = @"^[a-z][a-z0-9A-Z_']*$"
let builtinNamePattern = @"^(__|[a-z])[a-z0-9A-Z_]\w*$"
let valueNamePattern = @"^[a-z][a-z0-9A-Z_']*$"

let assertBuiltin
  (name : string)
  (version : int)
  (nameValidator : string -> unit)
  : unit =
  nameValidator name
  assert_ "version can't be negative" [ "version", version ] (version >= 0)



/// Structural hash of a package item's content (shape, not name/location).
type Hash =
  | Hash of string
  // Explicit ToString — F# unions' default override goes through
  // StructuredPrintfImpl reflection, which is broken under AOT trimming.
  override this.ToString() = let (Hash s) = this in s

module Hash =
  let empty : Hash = Hash ""
  let toHexString (Hash h) : string = h

// Branch identity lives in `Branching` because `RuntimeTypes` needs it too and compiles first. This
// abbreviation is what lets everything keep saying `PT.BranchId`.
type BranchId = Branching.BranchId


/// A name as written: dotted segments, before anything says what it names. One path can name a
/// module and an item at once.
type NamePath = List<string>

/// A module, by its owner and the modules below it. An owner is the module path with no modules.
type ModulePath = { owner : string; modules : List<string> }

/// Where an item is named: owner, modules, and the name itself.
type ItemLocation = { owner : string; modules : List<string>; name : string }

/// A thing in the package tree, and what kind of thing it is.
[<RequireQualifiedAccess>]
type PackageLocation =
  | Module of ModulePath
  | Fn of ItemLocation
  | Type of ItemLocation
  | Value of ItemLocation
  | Trait of ItemLocation
  | TraitImpl of ItemLocation
  | Test of ItemLocation
  | Secret of ItemLocation


/// A resolved name, and the package location that resolved it where there is one: the
/// matched fully-qualified location after `namesToTry` expansion. `None` for builtins.
/// Carried next to the hash so dep-edge inserts, propagation rewrites and SCC hash
/// substitution do not each have to look it up again.
type ResolvedName<'a> = { name : 'a; location : Option<ItemLocation> }


/// Fully-Qualified Type Name
///
/// Used to reference a type defined in a Package or by a User
module FQTypeName =
  type Package = Hash

  type FQTypeName = Package of Package

  let package (h : string) : Package = Hash h

  let fqPackage (h : string) : FQTypeName = Package(Hash h)


/// A Fully-Qualified Trait Name. A trait is its own item kind (`Trait.Trait`),
/// content-addressed like the others.
module FQTraitName =
  type Package = Hash

  type FQTraitName = Package of Package


/// A Fully-Qualified Value Name
///
/// Used to reference a value defined by the runtime, in a Package, or by a User
module FQValueName =
  /// A value built into the runtime
  type Builtin = { name : string; version : int }

  /// The hash of a value in the package manager
  type Package = Hash

  type FQValueName =
    | Builtin of Builtin
    | Package of Package
    /// A secret (`PackageSecret`), named in code like a value. It evaluates to a handle,
    /// never to the secret's value.
    | Secret of Hash


  let assertValueName (name : string) : unit =
    assertRe "Value name must match" valueNamePattern name

  let builtIn (name : string) (version : int) : Builtin =
    assertBuiltin name version assertValueName
    { name = name; version = version }

  let fqBuiltIn (name : string) (version : int) : FQValueName =
    Builtin(builtIn name version)

  let package (h : string) : Package = Hash h

  let fqPackage (h : string) : FQValueName = Package(Hash h)




/// A Fully-Qualified Function Name
///
/// Used to reference a function defined by the runtime, in a Package, or by a User
module FQFnName =
  /// A function built into the runtime
  type Builtin = { name : string; version : int }

  /// The hash of a function in the package manager
  type Package = Hash

  /// How much of a trait call's implementation the save was able to say. Three states, not
  /// two: a call that is waiting for its caller's type argument is not the same thing as one
  /// nobody could work out, and an `Option` said both with the same value.
  type ImplChoice =
    /// The save picked it, and stored code goes on running it: an implementation that arrives
    /// later does not change this call, it arrives as an ordinary update through propagation.
    ///
    /// It carries its location like every other reference, so a rename moves it and the
    /// dependency edge it produces reads like any other. The fn, not the `TraitImpl` item:
    /// that is what runs and what traces record, so editing the implementation's OTHER method
    /// leaves this call alone.
    | Chosen of ResolvedName<Package>
    /// The self type is this type parameter of the item the call sits in, so the
    /// implementation is whatever the caller's type argument implies. Inside
    /// `let display<'a: Show> (v: 'a) = Show.show v` the answer is `FromTypeParam "a"`: the
    /// call is complete apart from a hole, and the hole has a name. The caller records what
    /// its type argument implies (`PackageFn.boundResolutions`), so nothing is looked up in
    /// the store at run time.
    | FromTypeParam of string
    /// Nothing to say. Only two shapes reach it: code that is parsed and run without being
    /// saved (a script, `dark eval`, a test file), where parse time and run time are the same
    /// moment, and an item saved by something that did not run the resolution pass.
    | Unknown

  /// A trait method, named by the trait and the method: `Show.show`.
  type TraitMethod =
    { trait_ : FQTraitName.Package; method_ : string; implFn : ImplChoice }


  /// What a CALL worked out for one of the callee's bounds: for the callee's type param
  /// `param` owing `trait_`, the implementation this call's type argument implies.
  ///
  /// This is the other half of `FromTypeParam`. The callee's body says "my implementation comes
  /// from 'a"; the caller says "at this call, 'a's implementation is that one". Between them
  /// nothing about a saved call is decided when it runs. `impl` is itself an `ImplChoice` because
  /// a generic calling a generic passes its own deferral along.
  type BoundImpl =
    {
      param : string
      trait_ : FQTraitName.Package
      /// Why one `BoundImpl` per method and not per trait: the callee's body may call any of
      /// them, and the answer has to be a fn rather than an impl item, since naming the item
      /// would mean reading it at run time to find the method's fn.
      method_ : string
      choice : ImplChoice
    }

  type FQFnName =
    | Builtin of Builtin
    | Package of Package
    | TraitMethod of TraitMethod

  let assertFnName (name : string) : unit =
    assertRe $"Fn name must match" fnNamePattern name

  let builtIn (name : string) (version : int) : Builtin =
    assertBuiltin name version assertFnName
    { name = name; version = version }

  let fqBuiltIn (name : string) (version : int) : FQFnName =
    Builtin(builtIn name version)

  let package (h : string) : Package = Hash h

  let fqPackage (h : string) : FQFnName = Package(Hash h)


// In ProgramTypes, names (FnNames, TypeNames, ValueNames) have already been
// resolved. The user wrote them in WrittenTypes, and the WrittenTypesToProgramTypes
// pass looked them up and specified them exactly in ProgramTypes.
//
// However, sometimes the name/fn/type/value could not be found, which means the
// user specified a name that doesn't exist (it shouldn't be for any other reason -
// things like "the internet was down" should error differently).
//
// When there is an error, we still want to keep the rest of the expression around,
// as ProgramTypes's job is to keep the program as it was written by the user. We
// also have a goal of running invalid programs as much as possible. As such, an
// incorrectly specified name shouldn't cause a compile-time/parse-time error, nor
// should it lose information that was specified by the user.
//
// As a result, we model those cases as a Result type, where the Ok case is the
// resolved name, and the Error case models the text name of the type and some error
// information.

type NameResolutionError =
  | NotFound
  | InvalidName

/// `originalName` is the user-typed name (a list of qualifiers).
/// `resolved` is the resolved name (or the resolution error). The Ok
///   payload bundles the resolved name with its package location so
///   "location without resolution" is unrepresentable.
type NameResolution<'a> =
  { originalName : List<string>
    resolved : Result<ResolvedName<'a>, NameResolutionError> }

module NameResolution =
  let ok (value : 'a) : NameResolution<'a> =
    { originalName = []; resolved = Ok { name = value; location = None } }


type LetPattern =
  /// `let x = 1`
  | LPVariable of id * name : string

  /// `let _ = 1`
  | LPWildcard of id

  // /// let (x) = 1
  //| LPParens of inner : LetPattern

  /// `let (x, _) = (1, 2)`
  | LPTuple of
    id *
    first : LetPattern *
    second : LetPattern *
    theRest : List<LetPattern>

  /// `let () = ()`
  | LPUnit of id

module LetPattern =
  let rec symbolsUsed (pattern : LetPattern) : Set<string> =
    match pattern with
    | LPVariable(_, name) -> Set.singleton name
    | LPWildcard _ -> Set.empty
    | LPTuple(_, first, second, rest) ->
      Set.unionMany
        [ symbolsUsed first
          symbolsUsed second
          rest |> List.map symbolsUsed |> Set.unionMany ]
    | LPUnit _ -> Set.empty

  let toID (pattern : LetPattern) : id =
    match pattern with
    | LPVariable(id, _)
    | LPWildcard id
    | LPTuple(id, _, _, _)
    | LPUnit id -> id


/// Used for pattern matching in a match statement
type MatchPattern =
  | MPUnit of id

  | MPBool of id * bool

  | MPInt8 of id * int8
  | MPUInt8 of id * uint8
  | MPInt16 of id * int16
  | MPUInt16 of id * uint16
  | MPInt32 of id * int32
  | MPUInt32 of id * uint32
  | MPInt64 of id * int64
  /// `5s64`. A bare `5` is `MPInt64`, which takes its type from the matched value.
  | MPInt64Suffixed of id * int64
  | MPUInt64 of id * uint64
  | MPInt128 of id * System.Int128
  | MPUInt128 of id * System.UInt128
  | MPBigInt of id * bigint

  | MPFloat64 of id * Sign * string * string
  /// `1.5f64`. A bare `1.5` is `MPFloat64`.
  | MPFloat64Suffixed of id * Sign * string * string
  | MPFloat32 of id * Sign * string * string

  /// The decimal itself; it carries the written scale, so `1.10m` stays 1.10.
  | MPDecimal of id * decimal

  | MPChar of id * string
  | MPString of id * string

  | MPList of id * List<MatchPattern>
  | MPListCons of id * head : MatchPattern * tail : MatchPattern
  | MPTuple of id * MatchPattern * MatchPattern * List<MatchPattern>

  | MPEnum of id * caseName : string * fieldPats : List<MatchPattern>

  | MPVariable of id * string

  | MPOr of id * NEList<MatchPattern>

  /// `pattern as name`: matches what `pattern` matches and also binds the whole value
  | MPAs of id * pattern : MatchPattern * name : string

  /// `{ name = p, … }`: matches a record whose named fields match their patterns.
  /// Fields left out are ignored; `{ name }` arrives as `name = name`.
  | MPRecord of id * fields : List<string * MatchPattern>

type BinaryOperation =
  | BinOpAnd
  | BinOpOr

type InfixFnName =
  | ArithmeticPlus
  | ArithmeticMinus
  | ArithmeticMultiply
  | ArithmeticDivide
  | ArithmeticModulo
  | ArithmeticPower
  | BitwiseAnd
  | BitwiseOr
  | BitwiseXor
  | ShiftLeft
  | ShiftRight
  | ComparisonGreaterThan
  | ComparisonGreaterThanOrEqual
  | ComparisonLessThan
  | ComparisonLessThanOrEqual
  | ComparisonEquals
  | ComparisonNotEquals
  | StringConcat

type Infix =
  | InfixFnCall of InfixFnName
  | BinOp of BinaryOperation

/// An operator that can be a trait method: any infix one, unary minus, or `~`.
type Operator =
  | OpInfix of InfixFnName
  | OpNegate
  | OpBitwiseNot

/// Darklang's available types
/// - `Int64`
/// - `List<T>`
/// - user-defined enums
/// - etc.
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
  | TBigInt

  | TFloat64
  | TFloat32
  | TDecimal

  | TChar
  | TString

  | TUuid
  | TDateTime

  /// Immutable byte sequence. At runtime, represented as a reference
  /// to bytes held either in-process (ephemeral) or in the
  /// content-addressed `package_blobs` table (persistent).
  | TBytes

  /// Lazy, non-persistable sequence of values of the given element type.
  /// A value: reading it does not change it.
  | TStream of TypeReference

  /// A secret's handle (`PackageSecret`): which secret, never its value.
  | TSecret

  | TList of TypeReference
  | TTuple of TypeReference * TypeReference * List<TypeReference>
  | TDict of key : TypeReference * value : TypeReference

  /// A type defined by a standard library module or a package
  /// e.g. `Result<Int64, String>` is represented as `TCustomType("Result", [TInt64, TString])`
  /// `typeArgs` is the list of type arguments, if any
  | TCustomType of
    NameResolution<FQTypeName.FQTypeName> *
    typeArgs : List<TypeReference>

  | TFn of arguments : NEList<TypeReference> * ret : TypeReference

  /// A named variable, eg `a` in `List<a>`, matches anything
  | TVariable of string



/// Expressions - the main part of the language.
type Expr =
  // -- Simple exprs --
  | EUnit of id
  | EBool of id * bool

  | EInt8 of id * int8
  | EUInt8 of id * uint8
  | EInt16 of id * int16
  | EUInt16 of id * uint16
  | EInt32 of id * int32
  | EUInt32 of id * uint32
  | EInt64 of id * int64
  /// `5s64`, which stays an Int64. A bare `5` is `EInt64`, and takes its type from where it
  /// stands when saved.
  | EInt64Suffixed of id * int64
  | EUInt64 of id * uint64
  | EInt128 of id * System.Int128
  | EUInt128 of id * System.UInt128
  | EBigInt of id * bigint

  // Allow the user to have arbitrarily big numbers, even if they don't make sense as
  // floats. The float is split as we want to preserve what the user entered.
  // Strings are used as numbers lose the leading zeros (eg 7.00007)
  | EFloat64 of id * Sign * whole : string * part : string

  /// `1.5f64`, which stays a Float64. A bare `1.5` is `EFloat64`.
  | EFloat64Suffixed of id * Sign * whole : string * part : string

  /// Single precision, written with an `f` suffix (`1.5f`). Same shape as
  /// `EFloat64`, so what the user typed is kept.
  | EFloat32 of id * Sign * whole : string * part : string

  /// A decimal literal, `19.99m`. The value carries its written scale.
  | EDecimal of id * decimal

  /// A character is an Extended Grapheme Cluster (hence why we use a string). This
  /// is equivalent to one screen-visible "character" in Unicode.
  | EChar of id * string
  | EString of id * List<StringSegment>


  // -- Flow control --
  /// For a `Result<A,B>` or an `Option<A>`,
  /// - if the value is `Result.OK` or `Option.Some`, return the contained value
  /// - otherwise, return failure from the nearest fn/lambda.
  | EUnwrap of id * Expr

  /// `if cond then thenExpr else elseExpr`
  | EIf of id * cond : Expr * thenExpr : Expr * elseExpr : Option<Expr>

  /// `(1 + 2) |> fnName |> (+) 3`
  | EPipe of id * lhs : Expr * parts : List<PipeExpr>

  /// Supports `match` expressions
  /// ```fsharp
  /// match x + 2 with // arg
  /// | pattern -> expr // cases[0]
  /// | pattern -> expr
  /// | ...
  /// ```
  // cases is a list to represent when a user starts typing but doesn't complete it
  | EMatch of id * arg : Expr * cases : List<MatchCase>

  // <summary>
  // Composed of binding pattern, the expression to create bindings for,
  // and the expression that follows, where the bound values are available
  // </summary>
  //
  // <code>
  // let str = expr1
  // expr2
  // </code>
  //
  // `let x: UInt8 = 0` keeps its annotation, which the at-rest checker reads.
  | ELet of id * LetPattern * typ : Option<TypeReference> * Expr * Expr

  // Reference some local variable by name
  //
  // i.e. after a `let binding = value`, any use of `binding`
  | EVariable of id * string

  // Reference a function argument by its position index
  //
  // i.e. in `let fn (x: Int64) (y: String) = ...`,
  // references to `x` become `EArg(id, 0)` and `y` becomes `EArg(id, 1)`
  | EArg of id * index : int


  // -- Basic structures --
  | EList of id * List<Expr>
  | EDict of id * List<Expr * Expr>
  | ETuple of id * Expr * Expr * List<Expr>

  // -- "Applying" args to things, such as fns and lambdas --
  /// This is a function call, the first expression is the value of the function.
  /// - `expr (args[0])`
  /// - `expr (args[0]) (args[1])`
  /// - `expr<typeArg[0]> (args[0])`
  | EApply of id * expr : Expr * typeArgs : List<TypeReference> * args : NEList<Expr>

  /// Reference a function name, _usually_ so we can _apply_ it with args
  /// A fn by name, and what this call worked out for the fn's bounds: `display 56L` records
  /// that `display`'s `'a: Display` is `Display for Int64` here. Empty for everything
  /// unbounded, which is nearly every call.
  ///
  /// `typeArgs` are for a reference that names its type arguments but is not called:
  /// `let h = Stdlib.List.map<Int64, Int64>` is a fn value specialised to them, checked and
  /// applied when it is called. A call keeps its type args on the `EApply`, so they are
  /// empty here for every call.
  | EFnName of
    id *
    NameResolution<FQFnName.FQFnName> *
    boundImpls : List<FQFnName.BoundImpl> *
    typeArgs : List<TypeReference>

  // Composed of a parameters * the expression itself
  // The id in the varname list is the analysis id, used to get a livevalue
  // from the analysis engine
  | ELambda of id * pats : NEList<LetPattern> * body : Expr

  /// Calls upon an infix function
  /// `a + b`. `implFn` is the same thing `TraitMethod` carries: the fn the impl chosen when
  /// this was SAVED names for the operator's method, so `+` on a type of yours goes on
  /// meaning what it meant. `Unknown` for the operators that are not trait methods (`&&`,
  /// `||`, `==`, `!=`) and for an operand type only known at run time.
  | EInfix of id * Infix * lhs : Expr * rhs : Expr * implFn : FQFnName.ImplChoice


  // -- References to custom types and data --

  /// Construct a record
  /// `SomeRecord { field1: value; field2: value }`
  | ERecord of
    id *
    typeName : NameResolution<FQTypeName.FQTypeName> *
    typeArgs : List<TypeReference> *
    // User is allowed type `Name {}` even if that's an error
    fields : List<string * Expr>

  /// Access a field of some record (e.g. `someExpr.fieldName`)
  | ERecordFieldAccess of id * record : Expr * fieldName : string

  /// Clone a record, and update some of its values
  /// `{ r with key = value }`
  | ERecordUpdate of id * record : Expr * updates : NEList<string * Expr>


  // Enums include `Some`, `None`, `Error`, `Ok`, as well
  // as user-defined enums.
  //
  /// Given an Enum type of:
  ///   `type MyEnum = A | B of int | C of int * (label: string) | D of MyEnum`
  /// , this is the expression
  ///   `C (1, "title")`
  /// represented as
  ///   `EEnum(Some UserType.MyEnum, "C", [EInt64(1), EString("title")]`
  | EEnum of
    id *
    typeName : NameResolution<FQTypeName.FQTypeName> *
    typeArgs : List<TypeReference> *
    caseName : string *
    fields : List<Expr>

  | EValue of id * NameResolution<FQValueName.FQValueName>

  | EStatement of id * first : Expr * next : Expr

  | ESelf of id

and MatchCase = { pat : MatchPattern; whenCondition : Option<Expr>; rhs : Expr }

and StringSegment =
  | StringText of string
  | StringInterpolation of Expr

and PipeExpr =
  /// `1 |> fun x -> x + 1`
  | EPipeLambda of id * pats : NEList<LetPattern> * body : Expr

  /// `1 |> (+) 1`
  | EPipeInfix of id * Infix * Expr * implFn : FQFnName.ImplChoice

  /// `1 |> Json.serialize<Int64>`
  ///
  /// `boundImpls` for the same reason `EFnName` carries one: a piped call into a bounded
  /// generic owes the callee an implementation per bound, and without somewhere to record it
  /// the callee resolves at run time and a later implementation wins.
  | EPipeFnCall of
    id *
    NameResolution<FQFnName.FQFnName> *
    typeArgs : List<TypeReference> *
    args : List<Expr> *
    boundImpls : List<FQFnName.BoundImpl>

  /// `1 |> Option.Some`
  | EPipeEnum of
    id *
    typeName : NameResolution<FQTypeName.FQTypeName> *
    caseName : string *
    fields : List<Expr>

  /// ```fsharp
  /// let myLambda = fun x -> x + 1
  /// 1 |> myLambda
  /// ```
  | EPipeVariable of id * varContainingPipeable : string * args : List<Expr>


module InfixFnName =
  /// The builtin each infix operator lowers to. Lowering and static checking
  /// share this table.
  let toBuiltinName (name : InfixFnName) : string =
    match name with
    | ArithmeticPlus -> "add"
    | ArithmeticMinus -> "subtract"
    | ArithmeticMultiply -> "multiply"
    | ArithmeticDivide -> "divide"
    | ArithmeticModulo -> "modulo"
    | ArithmeticPower -> "power"
    | BitwiseAnd -> "bitwiseAnd"
    | BitwiseOr -> "bitwiseOr"
    | BitwiseXor -> "bitwiseXor"
    | ShiftLeft -> "shiftLeft"
    | ShiftRight -> "shiftRight"
    | ComparisonGreaterThan -> "greaterThan"
    | ComparisonGreaterThanOrEqual -> "greaterThanOrEqualTo"
    | ComparisonLessThan -> "lessThan"
    | ComparisonLessThanOrEqual -> "lessThanOrEqualTo"
    | StringConcat -> "stringAppend"
    | ComparisonEquals -> "equals"
    | ComparisonNotEquals -> "notEquals"

  // Keep in step with the type; `toBuiltinName` is the exhaustive mapping.
  let private all : List<InfixFnName> =
    [ ArithmeticPlus
      ArithmeticMinus
      ArithmeticMultiply
      ArithmeticDivide
      ArithmeticModulo
      ArithmeticPower
      BitwiseAnd
      BitwiseOr
      BitwiseXor
      ShiftLeft
      ShiftRight
      ComparisonGreaterThan
      ComparisonGreaterThanOrEqual
      ComparisonLessThan
      ComparisonLessThanOrEqual
      StringConcat
      ComparisonEquals
      ComparisonNotEquals ]

  /// The unary `!` builtin the parser lowers boolean NOT to.
  let boolNotBuiltinName = "boolNot"


module Expr =
  let toID (expr : Expr) : id =
    match expr with
    | EUnit id
    | EBool(id, _)
    | EInt8(id, _)
    | EUInt8(id, _)
    | EInt16(id, _)
    | EUInt16(id, _)
    | EInt32(id, _)
    | EUInt32(id, _)
    | EInt64(id, _)
    | EInt64Suffixed(id, _)
    | EUInt64(id, _)
    | EInt128(id, _)
    | EUInt128(id, _)
    | EBigInt(id, _)
    | EChar(id, _)
    | EString(id, _)
    | EFloat64(id, _, _, _)
    | EFloat64Suffixed(id, _, _, _)
    | EFloat32(id, _, _, _)
    | EDecimal(id, _)
    | EValue(id, _)
    | ELet(id, _, _, _, _)
    | EUnwrap(id, _)
    | EIf(id, _, _, _)
    | EInfix(id, _, _, _, _)
    | ELambda(id, _, _)
    | EFnName(id, _, _, _)
    | EVariable(id, _)
    | EArg(id, _)
    | EApply(id, _, _, _)
    | EList(id, _)
    | EDict(id, _)
    | ETuple(id, _, _, _)
    | EPipe(id, _, _)
    | ERecord(id, _, _, _)
    | ERecordUpdate(id, _, _)
    | ERecordFieldAccess(id, _, _)
    | EEnum(id, _, _, _, _)
    | EMatch(id, _, _)
    | EStatement(id, _, _) -> id
    | ESelf id -> id



/// A trait, referenced from a bound or an impl: the trait item plus any type args
/// for its non-self params (`'a: Convert<Int64>`).
type TraitRef =
  { trait_ : NameResolution<FQTraitName.FQTraitName>
    typeArgs : List<TypeReference> }

/// `'a: Show` on a fn or type declaration. Lives on the binder that introduced the
/// type param, which is also what the runtime's TypeSymbolTable is keyed on;
/// `TVariable` itself stays a bare name.
type Bound = { param : string; trait_ : TraitRef }


/// A type defined by a package
module TypeDeclaration =
  type RecordField = { name : string; typ : TypeReference; description : string }

  type EnumField =
    { typ : TypeReference; label : Option<string>; description : string }

  type EnumCase = { name : string; fields : List<EnumField>; description : string }

  /// The right-hand-side of the declaration: eg List<'a>
  type Definition =
    /// `type MyAlias = Int64`
    | Alias of TypeReference

    /// `type MyRecord = { a : int; b : string }`
    | Record of NEList<RecordField>

    /// `type MyEnum = A | B of int | C of int * (label: string)`
    | Enum of NEList<EnumCase>

  /// Combined the RHS definition, with the list of type parameters. Eg type
  /// MyType<'a> = List<'a>
  type T =
    {
      typeParams : List<string>
      /// `type Set<'a: Compare> = ...`. Stored from the start so the format does not
      /// move twice; the checker reads it (the runtime does not, for types).
      bounds : List<Bound>
      definition : Definition
    }



/// Used to mark whether a function/type has been deprecated, and if so,
/// details about possible replacements/alternatives, and reasoning
///
/// Our use of this is sort of minimal currently.
/// I'm not sure if it's still an appropriate model going forward.
type Deprecation<'name> =
  | NotDeprecated

  // The exact same thing is available under a new, preferred name
  | RenamedTo of 'name

  /// This has been deprecated and has a replacement we can suggest
  | ReplacedBy of 'name

  /// This has been deprecated and not replaced, provide a message for the user
  | DeprecatedBecause of string


// --
// Package things
// --

module PackageType =
  type PackageType =
    { hash : FQTypeName.Package
      declaration : TypeDeclaration.T
      description : string }


module PackageValue =
  type PackageValue =
    { hash : FQValueName.Package
      description : string
      typ : Option<TypeReference>
      body : Expr }


module PackageFn =
  type Parameter = { name : string; typ : TypeReference; description : string }

  type PackageFn =
    {
      hash : FQFnName.Package
      body : Expr
      typeParams : List<string>
      parameters : NEList<Parameter>
      returnType : TypeReference
      description : string


      /// `'a: Show + Compare` on the declaration's type params. Part of the content
      /// hash: a bound is a contract on the caller. Checked eagerly at fn entry by
      /// the interpreter (like every other declared parameter type) and statically
      /// by the at-rest checker.
      bounds : List<Bound>
    }


/// A trait: a set of fn signatures over one open type. Its own item kind, stored
/// and named like a type, referenced from bounds (`'a: Show`), impls and
/// `TraitMethod` names.
module Trait =
  /// One method's signature. No body: the implementations have those.
  type Method =
    {
      name : string
      typeParams : List<string>
      /// `let convert<'b: Show> (v: 'a) : 'b`: what the method's OWN type params owe, on top
      /// of the trait's bound on the self type. Discharged where the method is called, like a
      /// fn's bounds, since a method has no body of its own to check them in.
      bounds : List<Bound>
      parameters : NEList<PackageFn.Parameter>
      returnType : TypeReference
      description : string
    }

  type Trait =
    {
      hash : FQTraitName.Package
      /// The first is the self type; the rest are the trait's other params
      /// (`Convert<'a, 'b>`).
      typeParams : NEList<string>
      /// `trait Sorted<'a: Compare> = ...`: supertraits, as bounds on the params.
      bounds : List<Bound>
      methods : NEList<Method>
      description : string
    }


/// An impl: how one type does a trait. Its own item kind, named at
/// `<module>[.<Type>].<Trait>` (the type segment is dropped when the module is
/// already named for the type), with its method fns as ordinary fns beneath it.
module TraitImpl =
  type TraitImpl =
    {
      hash : Hash
      trait_ : NameResolution<FQTraitName.FQTraitName>
      /// The trait's non-self type args, when it has any
      traitTypeArgs : List<TypeReference>
      /// What the impl is for: `Point`, `Int64`, `List<'a>`
      self : TypeReference
      /// `impl<'a: Show> Show for List<'a>`: the impl's own params and their bounds
      typeParams : List<string>
      bounds : List<Bound>
      /// method name -> the fn that implements it, in the order the block declared them.
      /// A name resolution like `EFnName`'s, so propagation can follow the fn. The order
      /// is part of the content hash, so two parsers must agree on it.
      methods : List<string * NameResolution<FQFnName.FQFnName>>
      description : string
    }


/// A test is executable package content, but it is not a callable package function.
/// Ordinarily its body must evaluate to `Stdlib.Test.Result`. When
/// an expected error is present the body may have any type: execution passes
/// only when evaluating it raises the specified error. Keeping
/// tests distinct prevents production code from depending on them while still
/// allowing the compiler and VM to share the ordinary expression pipeline.
type ExpectedError = RuntimeError of string

module PackageTest =
  type PackageTest =
    { hash : Hash
      body : Expr
      description : string
      expectedError : Option<ExpectedError> }


/// A secret: a name, and what its value is (text, bytes or JSON). The value is never here; each
/// machine keeps its own in its vault, filed under `key`, which edits and renames keep, so a
/// value outlives both.
module PackageSecret =
  type PackageSecret =
    { hash : Hash
      description : string
      key : System.Guid
      kind : LibExecution.HostSecrets.Kind }


/// Operations on packages: the canonical, append-only unit of change.
type PackageOp =
  // Content operations - add definitions
  | AddType of typ : PackageType.PackageType
  | AddValue of value : PackageValue.PackageValue
  | AddFn of fn : PackageFn.PackageFn
  | AddTrait of trait_ : Trait.Trait
  | AddTraitImpl of impl : TraitImpl.TraitImpl
  | AddTest of test : PackageTest.PackageTest
  | AddSecret of secret : PackageSecret.PackageSecret

  // Location operations - bind a name to a piece of content.
  // Content is identified by a Reference (hash + kind); the location is a
  // branch-scoped FQ path.
  /// `previous` is the hash this binding REPLACED at that location, or None when the location was empty.
  ///
  /// It lets two machines tell an ordinary edit from an independent creation, which otherwise look
  /// identical: one local binding, one incoming, no shared base. A SetName naming the other side's hash
  /// descends from it, so taking it is collaborating; NEITHER side naming anything means both invented the
  /// name, which is a real conflict.
  ///
  /// Filled in where the store is known -- authoring, propagation, a rename -- and None from the parsers,
  /// which read source files and have no store to ask. So None means "no predecessor known", and the
  /// detector only concludes anything from BOTH sides being None.
  | SetName of location : ItemLocation * target : Reference * previous : Option<Hash>

  /// A name stops existing. The fold unlists whatever is live at the location and nothing else: the
  /// content stays reachable by hash for anything that still references it, and a caller that does is
  /// what `constraints` is for. `previous` is the hash it unbound, for the same reason `SetName`
  /// carries one: a merge wants to know what was replaced.
  ///
  /// Not a `Deprecate`: a deprecated name still resolves. Only an item has a binding to remove: a
  /// module is there while something is in it.
  | Unbind of location : PackageLocation * previous : Option<Hash>

  // Deprecation: author-initiated annotation on a NAME, and the content it held when said. A
  // module is a name too, and holds no content, so its `target` is None.
  //
  // Keyed on the location, like `UpdateDoc`, because content is shared: `Probe.v = 5` is the same
  // item as every other `= 5` in the store, and deprecating the probe must not deprecate those.
  // `target` is what the name held, so a later rebind to new content is not deprecated by it.
  //
  // Future: implicit deprecations as Constraints.
  //
  // Some SCM events raise an implicit deprecation signal — e.g. a
  // propagation leaves an item with no inbound refs, or a newly-bound fn
  // shadows an existing one with an identical signature. Surface these as
  // Constraints alongside merge and propagation conflicts, routed through
  // the same `status` / `review` / LSP flow the other conflict types use.
  //
  // Auto-resolution defaults to "ignore": the item stays live, no op is
  // emitted, the signal is informational. The Constraint stays visible to
  // the author, who can then pick from:
  //   (a) commit the auto-ignore ("reviewed, intentional") — records the
  //       acknowledgement so the signal doesn't re-fire on every future op,
  //   (b) emit an explicit resolution: a Deprecate op (usually Deprecated
  //       with a message, or WithReplacement pointing at the new item), a
  //       SetName rebinding, or an Unbind.
  //
  // The point is a prompt-for-committed-resolution loop that parallels
  // merge-conflict resolution — system surfaces what it noticed, author
  // commits their intent, op log carries both.
  //
  // `restating` is empty except on the restatement path, and is never read. Same hole as
  // `UpdateDoc.restating`, one axis over: deprecation is a STATE, and `Deprecate` and
  // `Undeprecate` are each other's inverse, so saying a thing again after the inverse produces
  // the op that said it the first time and folds to nothing. `Inserts.restateOrDrop` stamps it, via `PT.restating`, and only when what the op says is
  // not what currently stands.
  | Deprecate of
    location : PackageLocation *
    target : Option<Hash> *
    kind : DeprecationKind *
    message : string *
    restating : Option<string>

  /// Clear any prior deprecation of <param target> at <param location>.
  ///
  /// `restating` matters MORE here than on `Deprecate`: this op carries only its target, so
  /// without a stamp there is exactly one possible `Undeprecate` per item for all time.
  ///
  /// Merging into main doesn't check permissions, so a branch's `Undeprecate` can silently
  /// un-Harmful an item.
  | Undeprecate of
    location : PackageLocation *
    target : Option<Hash> *
    restating : Option<string>

  /// What the thing at a NAME says about itself, or one named part of it.
  ///
  /// Scoped to a location, not to content, and that is the whole point: content is shared. Ten
  /// names hold `type ParseError = | BadFormat | OutOfRange`, and what `Int64.ParseError` means is
  /// not what `UInt64.ParseError` means. A doc comment is written beside a NAME.
  ///
  /// The declaration's own `///` still travels in the item, and is what a lookup BY HASH shows and
  /// what a name with nothing of its own falls back to. This op is how a name says something else.
  ///
  /// Prose is not behaviour, so it is not in the identity hash (see `Canonical`) and needs an op of
  /// its own: an `AddFn` differing only in its docs IS the earlier `AddFn`, and folds to nothing.
  ///
  /// `previous` is the hash of the text being replaced, None when there was nothing there. Same
  /// role as `SetName.previous`: it tells an edit made on top of what this store holds from one
  /// made against a text it never had, so the second is a recorded conflict rather than a silent
  /// overwrite.
  ///
  /// `restating` is empty except on one path and is never read. Ops are content-addressed, so
  /// putting a doc back to what it said before produces the op that already exists -- the hole
  /// `Decision.id` fills for a name. `Inserts.restateOrDrop` stamps it.
  ///
  /// TODO: this wants to become a package VALUE of a broadly-known type, roughly
  /// `{ text: String, about: PackageThing }`, so that examples, deprecation notes and a third
  /// party's annotations of code they do not own are all one mechanism.
  | UpdateDoc of
    location : PackageLocation *
    part : DocPart *
    text : string *
    previous : Option<Hash> *
    restating : Option<string>

  /// Save which name each package reference uses in this declaration.
  /// For example, `double` and `twice` can point to the same function hash.
  /// Renaming `double` should update calls to `double`, leaving calls to `twice` alone.
  /// The hash cannot tell those names apart, so we save the names here.
  /// We collect references as we walk the declaration's AST and read this list
  /// back in the same order. `double() + double()` needs two entries, one per call.
  | SetReferenceNames of
    location : ItemLocation *
    target : Reference *
    names : List<Reference * Option<ItemLocation>> *
    restating : Option<string>

  /// Rename an item and update the names its callers use, all in one operation.
  /// `references` includes saved names for the callers and the item being moved.
  | Rename of
    oldLocation : ItemLocation *
    newLocation : ItemLocation *
    target : Reference *
    references : List<ReferenceNamesSnapshot> *
    stamp : string

  /// A human's judgment about a NAME, recorded so that it travels.
  ///
  /// One op rather than two because overriding a binding and acking a finding are the same class of act:
  /// someone decided something about a location, and the decision has to hold on every machine rather
  /// than only the one they typed it on. They differ in what they DO, which is `kind`, so no case carries
  /// a field it cannot honour. Both write a status into `conflicts`; only `Override` also binds a name.
  ///
  /// `id` is what makes each decision a DISTINCT op, and idempotence is the CALLER's choice of what to
  /// put in it. Ops are content-addressed, so a decision that re-states an earlier one byte for byte IS
  /// that earlier op and folds nothing. A conflict override uses the conflict id, because resolving #7
  /// the same way twice is one decision stated twice. The fold never LOOKS UP by `id`: it is
  /// provenance and uniqueness.
  ///
  /// `reason` is the author's words, carried and never interpreted.
  | Decision of
    id : string *
    location : ItemLocation *
    reason : string *
    kind : DecisionKind


// There is deliberately no op for a propagation or its undo. "These changes belong together" is
// what a COMMIT says, and "this version lost" is what a recorded conflict says; a cascade is just
// the `AddFn`/`SetName` pairs it produced.

//   | MoveItem of item: uuid * from : Location * to_: Location
//   // we can punt this for now, I think
//   //| MoveModule of from: Location * to_: Location // hmm what about the _timing_ of this?
//   // maybe this isn't supported, and we instead need _many_ moveItem


// prob belongs in LibMatter
// type BranchMergeConflict =
//   | TypeIntroducedButNotReferenced of FQTypeName.Package
//   | ...IntroducedButNotReferenced of ...


/// Keep the reference names for one declaration at a particular package location.
/// `target` says which content hash these names belong to.
/// Keep one entry per package reference, in AST traversal order, so we can match
/// each saved name back to its reference.
and ReferenceNamesSnapshot =
  { location : ItemLocation
    target : Reference
    names : List<Reference * Option<ItemLocation>>
    restating : Option<string> }

/// The kind of package item (function, type, value, trait, impl, or test)
and ItemKind =
  | Fn
  | Type
  | Value
  | Trait
  | TraitImpl
  | Test
  | Secret

  /// Convert from database string representation
  static member fromString(s : string) : ItemKind =
    match s with
    | "fn" -> Fn
    | "type" -> Type
    | "value" -> Value
    | "trait" -> Trait
    | "impl" -> TraitImpl
    | "test" -> Test
    | "secret" -> Secret
    | _ -> Exception.raiseInternal $"Unknown item kind: {s}" []

  /// Convert to database string representation
  member this.toString() : string =
    match this with
    | Fn -> "fn"
    | Type -> "type"
    | Value -> "value"
    | Trait -> "trait"
    | TraitImpl -> "impl"
    | Test -> "test"
    | Secret -> "secret"


/// A reference to a specific package item by content hash.
/// Collapses the pervasive (Hash * ItemKind) pairs into one shape, and leaves
/// room for future kinds (RefBuiltin, RefExternal, ...).
and Reference =
  | PackageType of Hash
  | PackageValue of Hash
  | PackageFn of Hash
  | PackageTrait of Hash
  | PackageTraitImpl of Hash
  | PackageTest of Hash
  | PackageSecret of Hash

  /// Extract the ItemKind (display helper).
  member this.kind : ItemKind =
    match this with
    | PackageType _ -> ItemKind.Type
    | PackageValue _ -> ItemKind.Value
    | PackageFn _ -> ItemKind.Fn
    | PackageTrait _ -> ItemKind.Trait
    | PackageTraitImpl _ -> ItemKind.TraitImpl
    | PackageTest _ -> ItemKind.Test
    | PackageSecret _ -> ItemKind.Secret

  /// Extract the content Hash.
  member this.hash : Hash =
    match this with
    | PackageType h
    | PackageValue h
    | PackageFn h
    | PackageTrait h
    | PackageTraitImpl h
    | PackageTest h
    | PackageSecret h -> h

  /// Build a Reference from a hash + item kind (common SQL-boundary need).
  static member fromHashAndKind(h : Hash, k : ItemKind) : Reference =
    match k with
    | ItemKind.Type -> PackageType h
    | ItemKind.Value -> PackageValue h
    | ItemKind.Fn -> PackageFn h
    | ItemKind.Trait -> PackageTrait h
    | ItemKind.TraitImpl -> PackageTraitImpl h
    | ItemKind.Test -> PackageTest h
    | ItemKind.Secret -> PackageSecret h


/// WHICH piece of prose an `UpdateDoc` sets: the declaration's own, or one named part of it.
///
/// One op with a part, not four ops: everything downstream is identical per case, and only the
/// reach into the declaration differs (`LibDB.Docs`).
///
/// The nested parts are the point. A doc on a field, a case or a parameter is outside the identity
/// hash too, so before these there was no op that could carry an edit to one.
and DocPart =
  | WholeItem
  | RecordField of fieldName : string
  | EnumCase of caseName : string

  /// By POSITION, not name: a parameter's name is not in the identity hash (a body references
  /// parameters by position), so a name would not survive the version it was written against.
  /// Field and case names ARE hashed, hence the split.
  | Parameter of parameterIndex : int

  /// A parameter's NAME, which is no more in the identity hash than its doc: two names holding
  /// one body each show the parameter names they were written with.
  | ParameterName of parameterIndex : int

  /// The trace a test was generated from. Tests with different names can share a body.
  | TestTraceId


/// What a `Decision` DID. The shared part of a decision (who, where, why) lives on the op; this is the
/// part that varies, so that a decision which binds a name and one which only closes a finding cannot be
/// confused for each other.
and DecisionKind =
  /// Bind this name to THIS version, the one the fold did not pick. Its own case rather than another
  /// `SetName` because ops are content-addressed: re-authoring the losing SetName produces the op that
  /// already exists, which INSERT-OR-IGNOREs and folds nothing. Binds with source='resolution', so
  /// `discard` will not wipe it, and closes the conflict as `overridden`.
  | Override of target : Reference

  /// Used by `dark undo` to bring back an earlier edit.
  /// Restore both the declaration's content and the names its references used.
  /// `revision` records which edit we returned to, so the next undo can go further back.
  | Restore of
    revision : System.Guid *
    target : Reference *
    names : List<Reference * Option<ItemLocation>>

  /// A standing finding has been seen and accepted. Closes it as `acked`. Binds nothing: an ack changes
  /// what you are asked about, never what a name resolves to.
  | Ack of findingId : string

/// What a Deprecate op tells callers to do with a package item.
and DeprecationKind =
  /// A different item (different hash) should be used instead.
  | WithReplacement of replacement : Reference

  /// Actively dangerous (security, correctness, data loss).
  /// Runtime halts on invocation by default; `--allow-harmful` overrides.
  /// Nothing currently prevents a Type from being marked Harmful, which
  /// seems silly — maybe address somehow, probably ignore. (A value can
  /// legitimately be Harmful if it holds a secret accidentally.)
  | Harmful

  /// The item remains callable and has no named replacement.
  | Deprecated


// A single repoint: what propagation moved, reported back to the caller so it can say so.
// NOT an op -- the actual state change is the accompanying SetName.
// `fromRef`/`toRef` carry both the hash and the item kind.
and PropagateRepoint =
  { location : ItemLocation; fromRef : Reference; toRef : Reference }


module ModulePath =
  let toNamePath (m : ModulePath) : NamePath = m.owner :: m.modules

  let ofNamePath (path : NamePath) : Option<ModulePath> =
    match path with
    | owner :: modules -> Some({ owner = owner; modules = modules } : ModulePath)
    | [] -> None

  /// The module an item is in.
  let ofItem (l : ItemLocation) : ModulePath =
    { owner = l.owner; modules = l.modules }


module ItemLocation =
  /// The item a path would name: its last segment, in the module before it. None for a bare owner.
  let ofNamePath (path : NamePath) : Option<ItemLocation> =
    match List.rev path with
    | name :: rest ->
      match List.rev rest with
      | owner :: modules -> Some { owner = owner; modules = modules; name = name }
      | [] -> None
    | [] -> None


module PackageLocation =
  let ofItem (kind : ItemKind) (l : ItemLocation) : PackageLocation =
    match kind with
    | ItemKind.Fn -> PackageLocation.Fn l
    | ItemKind.Type -> PackageLocation.Type l
    | ItemKind.Value -> PackageLocation.Value l
    | ItemKind.Trait -> PackageLocation.Trait l
    | ItemKind.TraitImpl -> PackageLocation.TraitImpl l
    | ItemKind.Test -> PackageLocation.Test l
    | ItemKind.Secret -> PackageLocation.Secret l

  /// The item's kind and location; None for a module.
  let item (l : PackageLocation) : Option<ItemKind * ItemLocation> =
    match l with
    | PackageLocation.Module _ -> None
    | PackageLocation.Fn l -> Some(ItemKind.Fn, l)
    | PackageLocation.Type l -> Some(ItemKind.Type, l)
    | PackageLocation.Value l -> Some(ItemKind.Value, l)
    | PackageLocation.Trait l -> Some(ItemKind.Trait, l)
    | PackageLocation.TraitImpl l -> Some(ItemKind.TraitImpl, l)
    | PackageLocation.Test l -> Some(ItemKind.Test, l)
    | PackageLocation.Secret l -> Some(ItemKind.Secret, l)

  /// The module a location is in: itself for a module, the module holding it for an item.
  let modulePath (l : PackageLocation) : ModulePath =
    match l with
    | PackageLocation.Module m -> m
    | PackageLocation.Fn i
    | PackageLocation.Type i
    | PackageLocation.Value i
    | PackageLocation.Trait i
    | PackageLocation.TraitImpl i
    | PackageLocation.Test i
    | PackageLocation.Secret i -> ModulePath.ofItem i

  /// The kind as the store spells it: `module`, or `ItemKind.toString`.
  let kindString (l : PackageLocation) : string =
    match item l with
    | Some(kind, _) -> kind.toString ()
    | None -> "module"

  /// The full path, owner first.
  let toNamePath (l : PackageLocation) : NamePath =
    match l with
    | PackageLocation.Module m -> ModulePath.toNamePath m
    | PackageLocation.Fn i
    | PackageLocation.Type i
    | PackageLocation.Value i
    | PackageLocation.Trait i
    | PackageLocation.TraitImpl i
    | PackageLocation.Test i
    | PackageLocation.Secret i -> i.owner :: i.modules @ [ i.name ]


/// The item a location names, whatever its kind; no match for a module.
let (|ItemAt|_|) (l : PackageLocation) : Option<ItemLocation> =
  PackageLocation.item l |> Option.map snd


/// A `Rename` removes the old name with `Unbind` and adds the new name with `SetName`.
/// A `Restore` uses `SetName` to put the earlier version back at its name.
/// Other operations stay as they are.
/// LibDB.ReferenceNames reads the original operation to update reference names.
/// If two renames change different calls in the same declaration, it keeps both changes.
let packageOpBindingEffects (op : PackageOp) : List<PackageOp> =
  match op with
  | PackageOp.Rename(oldLocation, newLocation, target, _, _) ->
    [ PackageOp.Unbind(
        PackageLocation.ofItem target.kind oldLocation,
        Some target.hash
      )
      PackageOp.SetName(newLocation, target, None) ]
  | PackageOp.Decision(_, location, _, DecisionKind.Restore(_, target, _)) ->
    [ PackageOp.SetName(location, target, None) ]
  | _ -> [ op ]

/// `Rename`, `Restore`, and `SetReferenceNames` all carry saved reference names.
/// Return them as snapshots so validation can check that the references match
/// the declaration. LibDB.ReferenceNames handles applying the name changes.
let packageOpReferenceSnapshots (op : PackageOp) : List<ReferenceNamesSnapshot> =
  match op with
  | PackageOp.Rename(_, _, _, snapshots, _) -> snapshots
  | PackageOp.SetReferenceNames(location, target, names, restating) ->
    [ { location = location; target = target; names = names; restating = restating } ]
  | PackageOp.Decision(_, location, _, DecisionKind.Restore(_, target, names)) ->
    [ { location = location; target = target; names = names; restating = None } ]
  | _ -> []

/// The content an `Add*` op stores.
let declaredReference (op : PackageOp) : Option<Reference> =
  match op with
  | PackageOp.AddType item -> Some(PackageType item.hash)
  | PackageOp.AddFn item -> Some(PackageFn item.hash)
  | PackageOp.AddValue item -> Some(PackageValue item.hash)
  | PackageOp.AddTrait item -> Some(PackageTrait item.hash)
  | PackageOp.AddTraitImpl item -> Some(PackageTraitImpl item.hash)
  | PackageOp.AddTest item -> Some(PackageTest item.hash)
  | PackageOp.AddSecret item -> Some(PackageSecret item.hash)
  | _ -> None

/// Saving a function produces an `AddFn` followed by a `SetName`.
/// The `AddFn` holds the declaration; the `SetName` binds its package name.
/// Recognize that pair for any declaration kind and return its location and reference.
let tryDeclarationBinding (declaration : PackageOp, binding : PackageOp) =
  match binding, declaredReference declaration with
  | PackageOp.SetName(location, reference, _), Some expected when
    expected.kind = reference.kind
    ->
    Some(location, reference)
  | _ -> None

/// A package entity paired with its location
/// The op that says a binding AGAIN, or `None` for an op that is not a binding.
///
/// Ops are content-addressed, so `SetName(name -> H)` for a name that once held H IS the op that
/// bound it the first time: it dedupes, and when it does land it carries that op's stamp and loses
/// to anything bound since. A revert is unsayable as a `SetName`. `Decision`/`Override` can say it,
/// because it carries an id -- the reason it exists on the conflict path too. The id carries the
/// stamp, because 611 -> 622 -> 611 -> 622 is four decisions and the fourth must not dedupe into
/// the second.
///
/// Here rather than beside a writer, because main authoring and a branch's must say it identically
/// or a restatement syncs as a different op than the one that was made.
///
/// A doc restatement is the same shape one level down -- putting a doc back to text it held before
/// produces the op that set it then -- and is said by stamping the op's own `restating` field,
/// since prose is about CONTENT and there is no location for a `Decision` to answer about.
let restating (ts : string) (op : PackageOp) : Option<PackageOp> =
  match op with
  | PackageOp.SetName(location, target, _) ->
    let (Hash h) = target.hash
    let where =
      String.concat "." (location.owner :: (location.modules @ [ location.name ]))
    Some(
      PackageOp.Decision(
        $"restate:{where}:{h}:{ts}",
        location,
        "bound this name to a version it held before",
        DecisionKind.Override target
      )
    )
  | PackageOp.SetReferenceNames(location, target, names, _) ->
    Some(PackageOp.SetReferenceNames(location, target, names, Some ts))
  | PackageOp.UpdateDoc(location, part, text, previous, _) ->
    Some(PackageOp.UpdateDoc(location, part, text, previous, Some ts))
  // Deprecation is the same shape again, with the inverse spelled out as its own op rather than
  // implied by a later binding: deprecate, undeprecate, deprecate the same way is three decisions
  // and the third must not dedupe into the first.
  | PackageOp.Deprecate(location, target, kind, message, _) ->
    Some(PackageOp.Deprecate(location, target, kind, message, Some ts))
  | PackageOp.Undeprecate(location, target, _) ->
    Some(PackageOp.Undeprecate(location, target, Some ts))
  | _ -> None


type LocatedItem<'T> = { entity : 'T; location : ItemLocation }

module Search =
  /// The type of entity to search for
  type EntityType =
    | Type
    | Module
    | Fn
    | Value
    | Trait
    | TraitImpl
    | Test
    | Secret

  /// How deep to search in the module hierarchy
  type SearchDepth =
    | OnlyDirectDescendants
    | AllDescendants

  /// Query parameters for searching packages
  type SearchQuery =
    {
      /// i.e. "Darklang.Stdlib"
      currentModule : List<string>

      /// i.e. "List" or "map"
      text : string

      searchDepth : SearchDepth

      /// empty list implies 'any'
      entityTypes : List<EntityType>

      /// if true, require exact matches for names and modules instead of fuzzy matching
      exactMatch : bool
    }

  /// Results from a package search
  type SearchResults =
    { submodules : List<List<string>> // [ [ "List"]; ["String"; "List"] ]
      types : List<LocatedItem<PackageType.PackageType>>
      values : List<LocatedItem<PackageValue.PackageValue>>
      fns : List<LocatedItem<PackageFn.PackageFn>>
      traits : List<LocatedItem<Trait.Trait>>
      impls : List<LocatedItem<TraitImpl.TraitImpl>>
      tests : List<LocatedItem<PackageTest.PackageTest>>
      secrets : List<LocatedItem<PackageSecret.PackageSecret>> }

/// Functionality written in Dark stored and managed outside of user space
///
/// Note: It may be tempting to think the `getX` fns shouldn't return Options,
/// but there's a chance of Local <-> Cloud not being fully in sync,
/// for whatever reasons.
type PackageManager =
  {
    findType : ItemLocation -> Option<FQTypeName.Package>
    findValue : ItemLocation -> Option<FQValueName.Package>
    findFn : ItemLocation -> Option<FQFnName.Package>
    findTrait : ItemLocation -> Option<FQTraitName.Package>
    findTraitImpl : ItemLocation -> Option<Hash>
    findTest : ItemLocation -> Option<Hash>
    findSecret : ItemLocation -> Option<Hash>

    search : Search.SearchQuery -> Search.SearchResults

    getType : FQTypeName.Package -> Option<PackageType.PackageType>
    getValue : FQValueName.Package -> Option<PackageValue.PackageValue>
    getFn : FQFnName.Package -> Option<PackageFn.PackageFn>
    getTrait : FQTraitName.Package -> Option<Trait.Trait>
    getTraitImpl : Hash -> Option<TraitImpl.TraitImpl>
    getTest : Hash -> Option<PackageTest.PackageTest>
    getSecret : Hash -> Option<PackageSecret.PackageSecret>

    // Reverse lookups — returns ALL locations for a hash
    getTypeLocations : FQTypeName.Package -> List<ItemLocation>
    getValueLocations : FQValueName.Package -> List<ItemLocation>
    getFnLocations : FQFnName.Package -> List<ItemLocation>
    getTraitLocations : FQTraitName.Package -> List<ItemLocation>
    getTraitImplLocations : Hash -> List<ItemLocation>
    getTestLocations : Hash -> List<ItemLocation>
    getSecretLocations : Hash -> List<ItemLocation>

    /// Every impl of a trait this manager holds. Not filtered for liveness; the RT
    /// conversion checks each impl's location still binds it.
    impls : FQTraitName.Package -> List<TraitImpl.TraitImpl>

    /// Every impl, of any trait, that has a method of this name. For receiver
    /// calls (`p.show`).
    implsWithMethod : string -> List<TraitImpl.TraitImpl>

    /// The last segment of every trait name this manager can answer for. A gate
    /// in front of `findTrait`: the name resolver tries every qualified fn name as
    /// `Trait.method` first, and this says in one cached set whether any trait is
    /// called that, instead of one location query per scope.
    traitNames : unit -> HashSet<string>
  }


  static member empty =
    { findType = fun _ -> None
      findFn = fun _ -> None
      findValue = fun _ -> None
      findTrait = fun _ -> None
      findTraitImpl = fun _ -> None
      findTest = fun _ -> None
      findSecret = fun _ -> None

      search =
        fun _ ->
          { submodules = []
            types = []
            values = []
            fns = []
            traits = []
            impls = []
            tests = []
            secrets = [] }

      getType = fun _ -> None
      getFn = fun _ -> None
      getValue = fun _ -> None
      getTrait = fun _ -> None
      getTraitImpl = fun _ -> None
      getTest = fun _ -> None
      getSecret = fun _ -> None

      getTypeLocations = fun _ -> []
      getValueLocations = fun _ -> []
      getFnLocations = fun _ -> []
      getTraitLocations = fun _ -> []
      getTraitImplLocations = fun _ -> []

      impls = fun _ -> []
      implsWithMethod = fun _ -> []
      traitNames = fun () -> (HashSet())
      getTestLocations = fun _ -> []
      getSecretLocations = fun _ -> [] }


  /// A layer's `traitNames`: its own names over the layer below's. The union is
  /// kept while the set below is the same object (the store's is cached until a
  /// fold), so a resolution pass pays for it once, not once per name. The sets
  /// are never written after they are handed out.
  static member unionTraitNames
    (own : HashSet<string>)
    (below : unit -> HashSet<string>)
    : unit -> HashSet<string> =
    let mutable last : Option<HashSet<string> * HashSet<string>> = None
    fun () ->
      let belowNames = below ()
      match last with
      | Some(b, u) when obj.ReferenceEquals(b, belowNames) -> u
      | _ ->
        let u =
          if own.Count = 0 then
            belowNames
          else
            let u = HashSet<string>(belowNames)
            u.UnionWith own
            u
        last <- Some(belowNames, u)
        u

  /// Allows you to side-load a few 'extras' in-memory, along
  /// the normal fetching functionality. (Mostly helpful for tests)
  static member withExtras
    (types : List<PackageType.PackageType * ItemLocation>)
    (values : List<PackageValue.PackageValue * ItemLocation>)
    (fns : List<PackageFn.PackageFn * ItemLocation>)
    (traits : List<Trait.Trait * ItemLocation>)
    (impls : List<TraitImpl.TraitImpl * ItemLocation>)
    (pm : PackageManager)
    : PackageManager =

    let locationToHash
      (items : List<'item * ItemLocation>)
      (hashOf : 'item -> Hash)
      =
      items |> List.map (fun (i, loc) -> loc, hashOf i) |> Map.ofList
    let hashToLocations
      (items : List<'item * ItemLocation>)
      (hashOf : 'item -> Hash)
      =
      items
      |> List.fold
        (fun acc (i, loc) ->
          let existing = Map.tryFind (hashOf i) acc |> Option.defaultValue []
          Map.add (hashOf i) (existing @ [ loc ]) acc)
        Map.empty
    let hashToItem (items : List<'item * ItemLocation>) (hashOf : 'item -> Hash) =
      items |> List.map (fun (i, _) -> hashOf i, i) |> Map.ofList

    let typeLocationToHash =
      locationToHash types (fun (t : PackageType.PackageType) -> t.hash)
    let typeHashToLocations =
      hashToLocations types (fun (t : PackageType.PackageType) -> t.hash)
    let typeHashToType =
      hashToItem types (fun (t : PackageType.PackageType) -> t.hash)

    let valueLocationToHash =
      locationToHash values (fun (v : PackageValue.PackageValue) -> v.hash)
    let valueHashToLocations =
      hashToLocations values (fun (v : PackageValue.PackageValue) -> v.hash)
    let valueHashToValue =
      hashToItem values (fun (v : PackageValue.PackageValue) -> v.hash)

    let fnLocationToHash =
      locationToHash fns (fun (f : PackageFn.PackageFn) -> f.hash)
    let fnHashToLocations =
      hashToLocations fns (fun (f : PackageFn.PackageFn) -> f.hash)
    let fnHashToFn = hashToItem fns (fun (f : PackageFn.PackageFn) -> f.hash)

    let traitLocationToHash = locationToHash traits (fun (t : Trait.Trait) -> t.hash)
    let traitHashToLocations =
      hashToLocations traits (fun (t : Trait.Trait) -> t.hash)
    let traitHashToTrait = hashToItem traits (fun (t : Trait.Trait) -> t.hash)

    let implLocationToHash =
      locationToHash impls (fun (i : TraitImpl.TraitImpl) -> i.hash)
    let implHashToLocations =
      hashToLocations impls (fun (i : TraitImpl.TraitImpl) -> i.hash)
    let implHashToImpl = hashToItem impls (fun (i : TraitImpl.TraitImpl) -> i.hash)

    let ownTraitNames =
      HashSet<string>(traits |> List.map (fun (_, loc) -> loc.name))
    let traitNames = PackageManager.unionTraitNames ownTraitNames pm.traitNames

    let find (own : Map<ItemLocation, Hash>) (below : ItemLocation -> Option<Hash>) =
      fun location ->
        match Map.tryFind location own with
        | Some hash -> (Some hash)
        | None -> below location
    let get (own : Map<Hash, 'item>) (below : Hash -> Option<'item>) =
      fun hash ->
        match Map.tryFind hash own with
        | Some item -> (Some item)
        | None -> below hash
    let locations
      (own : Map<Hash, List<ItemLocation>>)
      (below : Hash -> List<ItemLocation>)
      =
      fun hash ->
        let local = Map.tryFind hash own |> Option.defaultValue []
        let fallback = below hash
        local @ fallback

    { findType = find typeLocationToHash pm.findType
      findValue = find valueLocationToHash pm.findValue
      findFn = find fnLocationToHash pm.findFn
      findTrait = find traitLocationToHash pm.findTrait
      findTraitImpl = find implLocationToHash pm.findTraitImpl
      traitNames = traitNames

      findTest = pm.findTest
      findSecret = pm.findSecret

      search = fun query -> pm.search query

      getType = get typeHashToType pm.getType
      getValue = get valueHashToValue pm.getValue
      getFn = get fnHashToFn pm.getFn
      getTrait = get traitHashToTrait pm.getTrait
      getTraitImpl = get implHashToImpl pm.getTraitImpl
      getTest = pm.getTest
      getSecret = pm.getSecret

      getTypeLocations = locations typeHashToLocations pm.getTypeLocations
      getValueLocations = locations valueHashToLocations pm.getValueLocations
      getFnLocations = locations fnHashToLocations pm.getFnLocations
      getTraitLocations = locations traitHashToLocations pm.getTraitLocations
      getTraitImplLocations = locations implHashToLocations pm.getTraitImplLocations

      impls =
        fun traitHash ->
          let below = pm.impls traitHash
          let own =
            impls
            |> List.map fst
            |> List.filter (fun i ->
              match i.trait_.resolved with
              | Ok { name = FQTraitName.Package t } -> t = traitHash
              | _ -> false)
          own @ below
      implsWithMethod =
        fun methodName ->
          let below = pm.implsWithMethod methodName
          let own =
            impls
            |> List.map fst
            |> List.filter (fun i ->
              i.methods |> List.exists (fun (m, _) -> m = methodName))
          own @ below

      getTestLocations = pm.getTestLocations
      getSecretLocations = pm.getSecretLocations }
