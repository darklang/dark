/// Validates a parsed WrittenTypes tree before it is lowered to ProgramTypes.
/// Parsing is shared by scripts, packages, and tests, and may produce recovery
/// nodes after syntax errors. This module applies the rules for each file mode
/// and checks structural invariants, such as unique binders and compatible
/// or-pattern bindings, that lowering relies on. It does not resolve names,
/// check types, or evaluate expressions.
module LibParser.Validation

open Prelude

module WT = WrittenTypes

type Mode =
  | Script
  | Package
  | Test

type IssueCode =
  | DuplicateBinder
  | UppercaseLocal
  | OrBindingMismatch
  | EmptyOrPattern
  | RecoveryHole
  | EmptyLambda
  | EmptyMatch
  | AnonymousRecord
  | EmptyRecordUpdate
  | UnwrapRequiresFunction
  | PackageExpression
  | TestAssertion
  | TestMode
  | ImplMethods
  | BuiltinTypeName

module IssueCode =
  let toString (code : IssueCode) : string =
    match code with
    | DuplicateBinder -> "VALIDATION-DUPLICATE-BINDER"
    | UppercaseLocal -> "VALIDATION-UPPERCASE-LOCAL"
    | OrBindingMismatch -> "VALIDATION-OR-BINDINGS"
    | EmptyOrPattern -> "VALIDATION-OR-PATTERN"
    | RecoveryHole -> "VALIDATION-RECOVERY-HOLE"
    | EmptyLambda -> "VALIDATION-LAMBDA"
    | EmptyMatch -> "VALIDATION-MATCH"
    | AnonymousRecord -> "VALIDATION-ANONYMOUS-RECORD"
    | UnwrapRequiresFunction -> "VALIDATION-UNWRAP-CONTEXT"
    | EmptyRecordUpdate -> "VALIDATION-RECORD-UPDATE"
    | PackageExpression -> "VALIDATION-PACKAGE-EXPR"
    | TestAssertion -> "VALIDATION-TEST-ASSERTION"
    | TestMode -> "VALIDATION-TEST-MODE"
    | ImplMethods -> "VALIDATION-IMPL-METHODS"
    | BuiltinTypeName -> "VALIDATION-BUILTIN-TYPE-NAME"

type Issue =
  { range : WT.Range
    code : IssueCode
    message : string
    related : List<WT.Range * string>
    hint : Option<string> }

/// A source file that passed both structural and file-purpose validation.
/// The case is private so production parsing paths cannot create one without
/// calling `validate`.
type ValidatedSourceFile = private ValidatedSourceFile of Mode * WT.SourceFile

module ValidatedSourceFile =
  let mode (ValidatedSourceFile(mode, _)) : Mode = mode

  let toWrittenTypes (ValidatedSourceFile(_, sourceFile)) : WT.SourceFile =
    sourceFile

let private detailedIssue
  (range : WT.Range)
  (code : IssueCode)
  (message : string)
  (related : List<WT.Range * string>)
  (hint : Option<string>)
  : Issue =
  { range = range; code = code; message = message; related = related; hint = hint }

let private issue range code message = detailedIssue range code message [] None

let private isIgnoredName (name : string) = name = "" || name.StartsWith "_"

// Keep pending siblings on the heap and collect in reverse visitation order.
let private letBindings (pattern : WT.LetPattern) : List<string * WT.Range> =
  let rec loop pending bindings =
    match pending with
    | [] -> List.rev bindings
    | current :: remaining ->
      match current with
      | WT.LPVariable(range, name) -> loop remaining ((name, range) :: bindings)
      | WT.LPTuple(_, first, _, second, rest, _, _) ->
        loop (first :: second :: (List.map snd rest @ remaining)) bindings
      | WT.LPUnit _
      | WT.LPWildcard _ -> loop remaining bindings
  loop [ pattern ] []

let private matchBindings (pattern : WT.MatchPattern) : List<string * WT.Range> =
  let rec loop pending bindings =
    match pending with
    | [] -> List.rev bindings
    | current :: remaining ->
      match current with
      | WT.MPVariable(range, name) -> loop remaining ((name, range) :: bindings)
      | WT.MPList(_, contents, _, _) ->
        loop (List.map fst contents @ remaining) bindings
      | WT.MPListCons(_, head, tail, _) -> loop (head :: tail :: remaining) bindings
      | WT.MPTuple(_, first, _, second, rest, _, _) ->
        loop (first :: second :: (List.map snd rest @ remaining)) bindings
      | WT.MPEnum(_, _, _, fields) -> loop (fields @ remaining) bindings
      | WT.MPRecord(_, fields, _, _) ->
        loop (List.map WT.recordFieldPattern fields @ remaining) bindings
      // An or-pattern contributes the first alternative's logical binding set.
      | WT.MPOr(_, first :: _) -> loop (first :: remaining) bindings
      // the name comes after the pattern it names, in source order
      | WT.MPAs(_, inner, _, (nameRange, name)) ->
        loop (inner :: WT.MPVariable(nameRange, name) :: remaining) bindings
      | WT.MPOr(_, [])
      | WT.MPUnit _
      | WT.MPBool _
      | WT.MPBigInt _
      | WT.MPInt64 _
      | WT.MPInt8 _
      | WT.MPUInt8 _
      | WT.MPInt16 _
      | WT.MPUInt16 _
      | WT.MPInt32 _
      | WT.MPUInt32 _
      | WT.MPUInt64 _
      | WT.MPInt128 _
      | WT.MPUInt128 _
      | WT.MPFloat64 _
      | WT.MPFloat64Suffixed _
      | WT.MPFloat32 _
      | WT.MPDecimal _
      | WT.MPChar _
      | WT.MPString _
      | WT.MPError _ -> loop remaining bindings

  loop [ pattern ] []

let private usableBindingNames (pattern : WT.MatchPattern) : Set<string> =
  pattern
  |> matchBindings
  |> List.map fst
  |> List.filter (isIgnoredName >> not)
  |> Set.ofList

let private duplicateIssues (bindings : List<string * WT.Range>) : List<Issue> =
  bindings
  |> List.filter (fst >> isIgnoredName >> not)
  |> List.groupBy fst
  |> Map.values
  |> List.collect (function
    | (name, firstRange) :: (_ :: _ as duplicates) ->
      duplicates
      |> List.map (fun (_, duplicateRange) ->
        detailedIssue
          duplicateRange
          DuplicateBinder
          $"Duplicate binding '{name}' in the same pattern"
          [ (firstRange, $"'{name}' was first bound here") ]
          (Some "use a different name or '_' for a value you do not need"))
    | _ -> [])

// uppercase names are types, modules and enum cases
let private uppercaseIssues (bindings : List<string * WT.Range>) : List<Issue> =
  bindings
  |> List.filter (fun (name, _) -> name <> "" && System.Char.IsUpper name[0])
  |> List.map (fun (name, range) ->
    let suggestion =
      if Seq.forall (fun c -> not (System.Char.IsLower c)) name then
        name.ToLowerInvariant()
      else
        string (System.Char.ToLowerInvariant name[0]) + name.Substring 1
    detailedIssue
      range
      UppercaseLocal
      $"local names start with a lowercase letter: {name}"
      []
      (Some $"use `{suggestion}`"))

let private bindingIssues (bindings : List<string * WT.Range>) : List<Issue> =
  duplicateIssues bindings @ uppercaseIssues bindings

let rec private patternBindingIssues (pattern : WT.MatchPattern) : List<Issue> =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  match pattern with
  | WT.MPOr(_, alternatives) -> alternatives |> List.collect patternBindingIssues
  | other -> bindingIssues (matchBindings other)

let rec private structuralPatternIssues (pattern : WT.MatchPattern) : List<Issue> =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  let recurse = structuralPatternIssues
  match pattern with
  | WT.MPOr(range, []) ->
    [ issue range EmptyOrPattern "An or-pattern must have at least one alternative" ]
  | WT.MPOr(_, (first :: rest as alternatives)) ->
    let nested = alternatives |> List.collect recurse
    let firstNames = usableBindingNames first
    let unequal =
      rest
      |> List.choose (fun alternative ->
        if usableBindingNames alternative = firstNames then
          None
        else
          Some(
            detailedIssue
              (WT.mpRange alternative)
              OrBindingMismatch
              "Every branch of an or-pattern must bind the same names"
              [ (WT.mpRange first, "the first branch binds a different set") ]
              None
          ))
    nested @ unequal
  | WT.MPError range ->
    [ issue range RecoveryHole "A recovered pattern cannot be lowered" ]
  | WT.MPList(_, contents, _, _) -> contents |> List.collect (fst >> recurse)
  | WT.MPListCons(_, head, tail, _) -> recurse head @ recurse tail
  | WT.MPTuple(_, first, _, second, rest, _, _) ->
    recurse first @ recurse second @ (rest |> List.collect (snd >> recurse))
  | WT.MPEnum(_, _, _, fields) -> fields |> List.collect recurse
  | WT.MPAs(_, inner, _, _) -> recurse inner
  | WT.MPRecord(_, fields, _, _) ->
    fields |> List.collect (WT.recordFieldPattern >> recurse)
  | WT.MPUnit _
  | WT.MPVariable _
  | WT.MPBool _
  | WT.MPBigInt _
  | WT.MPInt64 _
  | WT.MPInt8 _
  | WT.MPUInt8 _
  | WT.MPInt16 _
  | WT.MPUInt16 _
  | WT.MPInt32 _
  | WT.MPUInt32 _
  | WT.MPUInt64 _
  | WT.MPInt128 _
  | WT.MPUInt128 _
  | WT.MPFloat64 _
  | WT.MPFloat64Suffixed _
  | WT.MPFloat32 _
  | WT.MPDecimal _
  | WT.MPChar _
  | WT.MPString _ -> []

let private patternIssues (pattern : WT.MatchPattern) : List<Issue> =
  patternBindingIssues pattern @ structuralPatternIssues pattern

let rec private exprIssues (insideFunction : bool) (expr : WT.Expr) : List<Issue> =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  let recurse = exprIssues insideFunction
  match expr with
  | WT.EError range ->
    [ issue range RecoveryHole "A recovered expression cannot be lowered" ]
  | WT.ELambda(range, patterns, body, _, _) ->
    let required =
      if List.isEmpty patterns then
        [ issue range EmptyLambda "A lambda must have at least one parameter" ]
      else
        []
    required
    @ bindingIssues (patterns |> List.collect letBindings)
    @ exprIssues true body
  | WT.ELet(_, pattern, _, value, body, _, _) ->
    bindingIssues (letBindings pattern) @ recurse value @ recurse body
  | WT.EMatch(range, value, cases, _, _) ->
    let required =
      if List.isEmpty cases then
        [ issue range EmptyMatch "A match must have at least one case" ]
      else
        []
    required
    @ recurse value
    @ (cases
       |> List.collect (fun case ->
         patternIssues case.pat
         @ (case.whenCondition
            |> Option.map (snd >> recurse)
            |> Option.defaultValue [])
         @ recurse case.rhs))
  | WT.ERecord(range, typeName, fields, _, _) ->
    let named =
      if typeName.typ.name = "" then
        [ issue range AnonymousRecord "Anonymous records are not supported" ]
      else
        []
    named @ (fields |> List.collect (fun (_, _, value) -> recurse value))
  | WT.ERecordUpdate(range, record, updates, _, _, _) ->
    let required =
      if List.isEmpty updates then
        [ issue
            range
            EmptyRecordUpdate
            "A record update must contain at least one 'field = value'" ]
      else
        []
    required
    @ recurse record
    @ (updates |> List.collect (fun (_, _, value) -> recurse value))
  | WT.EString(_, _, segments, _, _) ->
    segments
    |> List.collect (function
      | WT.StringText _ -> []
      | WT.StringInterpolation(_, value, _, _) -> recurse value)
  | WT.EInfix(_, _, left, right)
  | WT.EStatement(_, left, right) -> recurse left @ recurse right
  | WT.EApply(_, callee, _, args) -> recurse callee @ (args |> List.collect recurse)
  | WT.EList(_, contents, _, _) -> contents |> List.collect (fst >> recurse)
  | WT.ETuple(_, first, _, second, rest, _, _) ->
    recurse first @ recurse second @ (rest |> List.collect (snd >> recurse))
  | WT.EIf(_, condition, thenExpr, elseExpr, _, _, _) ->
    recurse condition
    @ recurse thenExpr
    @ (elseExpr |> Option.map recurse |> Option.defaultValue [])
  | WT.EUnwrap(range, operand, _) ->
    let contextIssues =
      if insideFunction then
        []
      else
        [ issue
            range
            UnwrapRequiresFunction
            "Postfix ? requires an enclosing function or lambda" ]
    contextIssues @ recurse operand
  | WT.ERecordFieldAccess(_, record, _, _) -> recurse record
  | WT.EDict(_, entries, _, _, _) ->
    entries |> List.collect (fun (_, key, _, value) -> recurse key @ recurse value)
  | WT.EEnum(_, _, _, fields, _) -> fields |> List.collect recurse
  | WT.EPipe(_, first, parts) ->
    let pipeIssues part =
      match part with
      | WT.EPipeLambda(range, patterns, body, _, _) ->
        let required =
          if List.isEmpty patterns then
            [ issue range EmptyLambda "A lambda must have at least one parameter" ]
          else
            []
        required
        @ bindingIssues (patterns |> List.collect letBindings)
        @ exprIssues true body
      | WT.EPipeFnCall(_, _, _, args) -> args |> List.collect recurse
      | WT.EPipeEnum(_, _, _, fields, _) -> fields |> List.collect recurse
      | WT.EPipeVariableOrFnCall _ -> []
      | WT.EPipeInfix(_, _, right) -> recurse right
    recurse first @ (parts |> List.collect (snd >> pipeIssues))
  | WT.EUnit _
  | WT.EBool _
  | WT.EBigInt _
  | WT.EInt64 _
  | WT.EInt8 _
  | WT.EUInt8 _
  | WT.EInt16 _
  | WT.EUInt16 _
  | WT.EInt32 _
  | WT.EUInt32 _
  | WT.EUInt64 _
  | WT.EInt128 _
  | WT.EUInt128 _
  | WT.EFloat64 _
  | WT.EFloat64Suffixed _
  | WT.EFloat32 _
  | WT.EDecimal _
  | WT.EChar _
  | WT.EVariable _
  | WT.EFnName _ -> []

/// Type names the parser always reads as the built-in type.
let private builtinTypeNames : List<string> =
  (WT.primTypes @ WT.primTypeAliases |> List.map fst) @ [ "List"; "Dict" ]

let rec private declarationStructureIssues
  (declaration : WT.Declaration)
  : List<Issue> =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  match declaration with
  | WT.DFunction fn ->
    bindingIssues (
      fn.parameters
      |> List.choose (function
        | WT.FPNormal(_, name, _, _, _, _, _) -> Some(name.name, name.range)
        | WT.FPUnit _ -> None)
    )
    @ exprIssues true fn.body
  | WT.DValue value -> exprIssues false value.body
  | WT.DTest test -> exprIssues false test.body
  | WT.DSecret _ -> []
  // A written `Unit`, `String`, ... always means the built-in type, so a type of
  // the same name could never be referred to.
  | WT.DType t when List.contains t.name.name builtinTypeNames ->
    [ detailedIssue
        t.name.range
        BuiltinTypeName
        $"`{t.name.name}` is a built-in type, so it can't also name a type of your own"
        []
        (Some "pick another name") ]
  | WT.DType _ -> []
  | WT.DTrait t ->
    // Duplicate method names would collapse to one record field.
    duplicateIssues (t.methods |> List.map (fun m -> (m.name.name, m.name.range)))
  | WT.DImpl impl ->
    // Whether the methods match the trait's needs the trait's declaration, which
    // only the checker has; here: no duplicates, and each method is a valid fn.
    (duplicateIssues (
      impl.members
      |> List.map (fun m ->
        match m with
        | WT.IMethod fn -> (fn.name.name, fn.name.range)
        | WT.IAlias a -> (a.name.name, a.name.range))
     )
     |> List.map (fun i -> { i with code = ImplMethods }))
    @ (impl.members
       |> List.collect (fun m ->
         match m with
         | WT.IMethod fn -> declarationStructureIssues (WT.DFunction fn)
         | WT.IAlias _ -> []))
  | WT.DModule modul -> modul.declarations |> List.collect declarationStructureIssues
  | WT.DExpr expr -> exprIssues false expr
  | WT.DAssertion test ->
    let expectedIssues =
      match test.expected with
      | WT.TEExpr expr -> exprIssues false expr
      | WT.TEError _ -> []
    exprIssues false test.actual @ expectedIssues

/// Check mode-independent invariants required by WrittenTypes lowering.
let validateStructure (sourceFile : WT.SourceFile) : List<Issue> =
  (sourceFile.declarations |> List.collect declarationStructureIssues)
  @ (sourceFile.exprsToEval |> List.collect (exprIssues false))

let rec private declarationPurposeIssues
  (mode : Mode)
  (declaration : WT.Declaration)
  : List<Issue> =
  System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
  match declaration with
  | WT.DFunction _
  | WT.DValue _
  | WT.DType _
  | WT.DTrait _
  | WT.DImpl _
  | WT.DSecret _ -> []
  | WT.DTest test ->
    match mode with
    // `dark run` skips a script's tests; `dark test run` runs them.
    | Package
    | Script -> []
    | Test ->
      [ issue
          test.range
          TestMode
          "Named package tests are only allowed in package files" ]
  // WrittenTypes does not distinguish a file module header (`module A.B`),
  // which may be empty, from a block module (`module X =`), which may not. The
  // parser validates the block form while it still has that syntax detail.
  | WT.DModule modul ->
    modul.declarations |> List.collect (declarationPurposeIssues mode)
  | WT.DExpr expr ->
    match mode with
    | Package ->
      [ issue
          (WT.exprRange expr)
          PackageExpression
          "Expressions are not allowed in package files" ]
    | Test ->
      [ issue
          (WT.exprRange expr)
          TestAssertion
          "Test expressions must use 'actual = expected'" ]
    | Script -> []
  | WT.DAssertion test ->
    match mode with
    | Test -> []
    | _ ->
      [ issue test.range TestMode "Test assertions are only allowed in test files" ]

/// Check only the rules that depend on whether the source is a script, package,
/// or test file.
let validatePurpose (mode : Mode) (sourceFile : WT.SourceFile) : List<Issue> =
  let declarationIssues =
    sourceFile.declarations |> List.collect (declarationPurposeIssues mode)
  let trailingExpressionIssues =
    sourceFile.exprsToEval
    |> List.collect (fun expr ->
      match mode with
      | Package ->
        [ issue
            (WT.exprRange expr)
            PackageExpression
            "Expressions are not allowed in package files" ]
      | Test ->
        [ issue
            (WT.exprRange expr)
            TestAssertion
            "Test expressions must use 'actual = expected'" ]
      | Script -> [])
  declarationIssues @ trailingExpressionIssues

/// Check a single parsed item against the package rules.
let validatePackageItem (declaration : WT.Declaration) : List<Issue> =
  declarationStructureIssues declaration
  @ declarationPurposeIssues Package declaration

/// Validate every pre-lowering rule and return an opaque wrapper on success.
let validate
  (mode : Mode)
  (sourceFile : WT.SourceFile)
  : Result<ValidatedSourceFile, NEList<Issue>> =
  match validateStructure sourceFile @ validatePurpose mode sourceFile with
  | [] -> Ok(ValidatedSourceFile(mode, sourceFile))
  | first :: rest -> Error(NEList.ofList first rest)
