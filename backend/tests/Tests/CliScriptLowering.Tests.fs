/// Tests for how a CLI script's own declarations are lowered and identified.
///
/// `dark run` / `dark eval` parse a script, lower its declarations to PT, and
/// graft them into the package manager keyed by content hash. Two declarations
/// that hash the same collapse into one, and calls to either reach whichever
/// survived, so the hashes these tests assert on are what decides whether a
/// script's functions call each other correctly.
module Tests.CliScriptLowering

open Expecto
open System.Threading.Tasks

open Prelude

module RT = LibExecution.RuntimeTypes
module PT = LibExecution.ProgramTypes
module Cli = Builtins.CliHost.Libs.Cli
module CliScript = Builtins.CliHost.Utils.CliScript

open TestUtils.TestUtils


let private scriptInput code args =
  LibDB.Traces.RunScript(
    "test.dark",
    code,
    args,
    LibDB.Traces.ScriptOptions.defaults
  )


let private parse (code : string) : CliScript.PTCliScriptModule =
  let state = executionStateFor pmPT false
  match
    Cli.parseCliSource
      LibParser.Parser.LibraryOrTooling
      state
      "Tests"
      "script"
      [ "args" ]
      code
  with
  | Ok m -> m
  | Error diags -> failtest $"Parse failed: %A{diags}"

let private hashes (items : List<PT.Hash>) : List<string> =
  items |> List.map (fun (PT.Hash h) -> h)

/// The hash a function's first parameter is typed against, for checking that a
/// declaration is wired to the type it names.
let private firstParamTypeHash (fn : PT.PackageFn.PackageFn) : string =
  match fn.parameters.head.typ with
  | PT.TCustomType({ resolved = Ok { name = PT.FQTypeName.Package(PT.Hash h) } }, _) ->
    h
  | other -> failtest $"Expected a resolved package type, got %A{other}"


/// A parameter type declared in the same script is unresolved on the first
/// lowering pass, and an unresolved reference serialises without its name. So
/// these two functions are byte-identical at that point, and hashing them there
/// gives one hash for both: the graft keeps one function and `takesA` starts
/// calling `takesB`'s body. Hashing after resolution is what keeps them apart.
let private testUnresolvedRefsDoNotCollide =
  testTask "declarations differing only in an unresolved ref stay distinct" {
    let (m : CliScript.PTCliScriptModule) =
      parse
        "type TA = { a: String }\n\
         type TB = { b: Int64 }\n\
         let takesA (r: TA) : Int64 = 7\n\
         let takesB (r: TB) : Int64 = 7\n\
         0"

    Expect.hasLength m.types 2 "both types lowered"
    Expect.hasLength m.fns 2 "both fns lowered"

    let fnHashes = m.fns |> List.map (fun f -> f.hash) |> hashes
    Expect.isTrue
      (List.distinct fnHashes |> List.length = 2)
      "the two fns have distinct hashes"

    // Each fn is typed against the type it actually named.
    let typeHashes = m.types |> List.map (fun t -> t.hash) |> hashes |> Set.ofList
    let paramHashes = m.fns |> List.map firstParamTypeHash |> Set.ofList
    Expect.equal paramHashes typeHashes "each fn points at a different script type"
  }

/// The other direction. Declarations that really are identical SHOULD share a
/// hash: content addressing means a name is not part of what a thing is, so
/// writing the same function twice under two names defines it once.
let private testIdenticalDeclarationsShareAHash =
  testTask "structurally identical declarations share one hash" {
    let (m : CliScript.PTCliScriptModule) =
      parse
        "let alpha (x: Int64) : Int64 = x + 1\n\
         let beta (x: Int64) : Int64 = x + 1\n\
         0"

    Expect.hasLength m.fns 2 "both fns lowered"
    let fnHashes = m.fns |> List.map (fun f -> f.hash) |> hashes
    Expect.isTrue
      (List.distinct fnHashes |> List.length = 1)
      "identical fns collapse to one hash"
  }

/// Hashing after resolution means the reference graph can contain cycles, so the
/// hashes have to be computed per strongly-connected component rather than in
/// plain dependency order.
let private testMutuallyRecursiveDeclarations =
  testTask "mutually recursive fns hash as a batch" {
    let (m : CliScript.PTCliScriptModule) =
      parse
        "let isEven (n: Int64) : Bool = if n == 0 then true else isOdd (n - 1)\n\
         let isOdd (n: Int64) : Bool = if n == 0 then false else isEven (n - 1)\n\
         0"

    Expect.hasLength m.fns 2 "both fns lowered"
    let fnHashes = m.fns |> List.map (fun f -> f.hash) |> hashes
    Expect.isTrue
      (List.distinct fnHashes |> List.length = 2)
      "the two fns have distinct hashes"
    Expect.isFalse
      (fnHashes |> List.contains "")
      "neither fn kept the empty placeholder"
  }

/// Content addressing has to reach across the script/package boundary too: a
/// script type with the same shape as a package type IS that type. Identifying
/// script declarations by location instead of content would have cost this.
let private testScriptTypeUnifiesWithPackageType =
  testTask "a script type matching a package type shares its hash" {
    let (m : CliScript.PTCliScriptModule) = parse "type MyErr = | BadFormat\n0"
    let (reference : CliScript.PTCliScriptModule) =
      parse
        "let f (e: Darklang.Stdlib.BigInt.ParseError) : Int64 = 1\n\
         0"

    match m.types, reference.fns with
    | [ scriptType ], [ fn ] ->
      let (PT.Hash scriptHash) = scriptType.hash
      Expect.equal
        scriptHash
        (firstParamTypeHash fn)
        "script-declared type hashes to the package type it duplicates"
    | _ -> failtest "expected one script type and one reference fn"
  }


/// A runtime error carries content hashes and is rendered by the CLI after the
/// executor that raised it is gone, so the pretty-printer turns a hash back into
/// a name by asking the package manager where that hash is bound. A script's
/// declarations are never in the store, so lowering registers them in
/// `EphemeralPackages`, which `PackageManager.pt` consults ahead of the store;
/// otherwise each such name prints as a 64-character hash.
///
/// This asserts the lookup, not the rendered
/// string: the string needs CLI dispatch, which `tests/cli/evalAndRun.dark` drives.
let private testDeclarationsAreNameableAfterLowering =
  testTask "lowered declarations can be resolved back to their names" {
    let (m : CliScript.PTCliScriptModule) =
      parse "type Celsius = { degrees: Int64 }\n0"

    match m.types with
    | [ celsius ] ->
      let locations = (LibDB.PackageManager.pt store).getTypeLocations celsius.hash
      let names = locations |> List.map (fun (l : PT.ItemLocation) -> l.name)
      Expect.contains names "Celsius" "the script's type is reachable by hash"
    | _ -> failtest "expected exactly one script type"
  }


/// The registry is a fallback, never an override.
///
/// Hashes are content addressed, so a script's private name for some shape is
/// also a name for every stored declaration of that shape. `pickLocation` breaks
/// ties by shortest path, and a script's path is one segment, so consulting the
/// registry first would let `type MyErr = | BadFormat` in a throwaway script
/// rename `Stdlib.BigInt.ParseError` for the rest of the process.
let private testRegistryDoesNotDisplaceStoredNames =
  testTask "a script's name does not displace the store's" {
    let (m : CliScript.PTCliScriptModule) = parse "type MyErr = | BadFormat\n0"

    match m.types with
    | [ myErr ] ->
      let locations = (LibDB.PackageManager.pt store).getTypeLocations myErr.hash
      let names = locations |> List.map (fun (l : PT.ItemLocation) -> l.name)
      // Same shape as the stdlib `ParseError`s, so the store names this hash.
      Expect.contains names "ParseError" "the stored name is still there"
      Expect.isFalse
        (List.contains "MyErr" names)
        "the script's name does not join the stored ones"
    | _ -> failtest "expected exactly one script type"
  }


/// Each script expression is awaited as it runs. Awaiting only the last one drops an
/// earlier failure silently.
let private testMiddleStatementErrorStopsTheScript =
  testTask "an error in a middle statement ends the script" {
    let code =
      "let boom(xs: List<Int64>): Unit =\n  match xs with\n  | [] -> ()\nboom([ 1, 2 ])\n0\n"
      + ""
      + ""
      + ""
      + ""

    let mod' = parse code
    let state = executionStateFor pmPT false
    // `execute` takes no branch here: the execution state already carries it.
    let! result = Cli.execute state mod' (scriptInput code [])

    match result with
    | Ok dval -> failtest $"expected the failure to surface, got %A{dval}"
    | Error _ -> ()
  }


/// Script and eval lowering both produce a list of top-level expressions. Every
/// expression before the last must be Unit, just as in a function's body.
let private testTopLevelSequencing =
  [ "script", false; "eval", true ]
  |> List.map (fun (mode, isEval) ->
    let run code =
      task {
        let state = executionStateFor pmPT false
        let parsed =
          (if isEval then
             Cli.parseCliSource
               LibParser.Parser.LibraryOrTooling
               state
               ""
               ""
               []
               code
           else
             Cli.parseCliSource
               LibParser.Parser.LibraryOrTooling
               state
               "Tests"
               "sequence"
               [ "args" ]
               code)
        let mod' =
          match parsed with
          | Ok mod' -> mod'
          | Error diags -> failtest $"Parse failed: %A{diags}"
        let source =
          if isEval then
            LibDB.Traces.EvalExpression(code, false)
          else
            scriptInput code []
        let! result = Cli.execute state mod' source
        return result, state.test.sideEffectCount
      }

    let rejects label code expectedEffects =
      testTask label {
        let! result, effects = run code
        match result with
        | Error(RT.RuntimeError.Statement(RT.RuntimeError.Statements.FirstExpressionMustBeUnit(exprId,
                                                                                               _,
                                                                                               _,
                                                                                               _)) as error,
                _) ->
          Expect.notEqual exprId 0UL "the error names the statement"
          Expect.equal
            error
            (RT.RuntimeError.Statement(
              RT.RuntimeError.Statements.FirstExpressionMustBeUnit(
                exprId,
                LibExecution.ValueType.unit,
                LibExecution.ValueType.int64,
                RT.DInt64 1L
              )
            ))
            "a non-Unit intermediate uses the ordinary statement error"
        | Error(other, _) -> failtest $"expected a statement error, got %A{other}"
        | Ok value -> failtest $"expected a statement error, got %A{value}"
        Expect.equal effects expectedEffects "nothing after the error executes"
      }

    let accepts label code expected =
      testTask label {
        let! result, _ = run code
        Expect.equal
          result
          (Ok expected)
          "the final expression determines the result"
      }

    testList
      mode
      [ rejects "newline sequence rejects a non-Unit intermediate" "1\n\"done\"" 0
        rejects
          "a non-Unit middle expression stops later effects"
          "Builtin.testIncrementSideEffectCounter()\n1\nBuiltin.testIncrementSideEffectCounter(\"done\")"
          1
        accepts "Unit intermediate" "()\n\"done\"" (RT.DString "done")
        accepts "explicit discard" "let _ = 1\n\"done\"" (RT.DString "done")
        accepts "non-Unit final expression" "1" (RT.DInt64 1L)
        accepts "Unit final expression" "()\n()" RT.DUnit ])
  |> testList "top-level sequencing"


/// Script values use the same interpreter as expressions, and are initialized once.
let private scriptValueExecution =
  let accepts name code expected expectedEffects =
    testTask name {
      let state = executionStateFor pmPT false
      let script = parse code
      let! result = Cli.execute state script (scriptInput code [])
      Expect.equal result (Ok expected) "computed values reach their callers"
      Expect.equal state.test.sideEffectCount expectedEffects "initializers run once"
    }

  testList
    "script value execution"
    [ accepts "arithmetic" "val n = 1 + 2\nn + 1" (RT.DInt64 4L) 0
      accepts
        "lambda and value alias"
        "val inc = fun x -> x + 1\nval alias = inc\nalias(2)"
        (RT.DInt64 3L)
        0
      accepts
        "interpolation"
        "val text = $\"hello {\"world\"}\"\ntext"
        (RT.DString "hello world")
        0
      accepts
        "forward dependency through a function is evaluated once"
        "val first = later()\nlet later(): Int64 = second\nval second = Builtin.testIncrementSideEffectCounter(2)\nfirst + second"
        (RT.DInt64 4L)
        1
      accepts
        "submodule values"
        "module Local =\n  val n = 1 + 2\nLocal.n + 1"
        (RT.DInt64 4L)
        0
      accepts
        "unused values are initialized"
        "val unused = Builtin.testIncrementSideEffectCounter(2)\n0"
        (RT.DInt64 0L)
        1
      testTask "a failed initializer stops later effects" {
        let code =
          "val bad = 1 / 0\nval later = Builtin.testIncrementSideEffectCounter(2)\nBuiltin.testIncrementSideEffectCounter(3)"
        let state = executionStateFor pmPT false
        let script = parse code
        let! result = Cli.execute state script (scriptInput code [])
        Expect.isError result "the initializer's error reaches the caller"
        Expect.equal state.test.sideEffectCount 0 "execution stops at the error"
      }
      testTask "cyclic initializers fail without substituting Unit" {
        let code = "val first = second\nval second = first\nfirst"
        let state = executionStateFor pmPT false
        let script = parse code
        let! result = Cli.execute state script (scriptInput code [])
        match result with
        | Error(RT.RuntimeError.ValueNotFound _, _) -> ()
        | other -> failtest $"Expected an unavailable cyclic value, got %A{other}"
      }
      testTask "initializers are pure, whatever the script may do" {
        // The test state allows every effect, so only the value's own ceiling can refuse.
        let code = "val now = Builtin.syscallClockGettime(0)\nnow"
        let state = executionStateFor pmPT false
        let script = parse code
        let! result = Cli.execute state script (scriptInput code [])
        Expect.isError result "a value initializer cannot perform an effect"
        Expect.isTrue
          (state.deniedRequests
           |> Seq.exists (fun denial ->
             denial.layer = LibExecution.Permissions.Layer.Value "now"))
          "the failure comes from the value's ceiling, naming it"
      } ]

let private testScriptArgumentsAreInvocationSpecific =
  testTask "a parsed script receives each invocation's arguments" {
    let (script : CliScript.PTCliScriptModule) = parse "args"
    let state = executionStateFor pmPT false
    for args in [ []; [ "two"; ""; "a b"; "é" ] ] do
      let! result = Cli.execute state script (scriptInput "args" args)
      Expect.equal
        result
        (Ok(LibExecution.Dval.list RT.KTString (List.map RT.DString args)))
        "the same script receives the arguments supplied to this invocation"
  }


let private testScriptInputNamesAreReserved =
  testTask "scripts reserve root args but allow qualified and local bindings" {
    let state = executionStateFor pmPT false
    for code in [ "val args = 42\n0"; "let args(): Int64 = 42\n0" ] do
      let parsed = Cli.parseCliScript state "Tests" "script" code
      match parsed with
      | Error [ (diagnostic : LibParser.Parser.Diagnostic) ] ->
        Expect.equal diagnostic.code "SCRIPT-RESERVED-NAME" "a targeted diagnostic"
      | other -> failtest $"Expected a reserved-name error, got %A{other}"

    for code in
      [ "let count(args: List<String>): Int64 = 0\ncount(args)"
        "let count(): Int64 =\n  let args = 42\n  args\ncount()"
        "trait ReadArgs<'a> =\n  let args(v: 'a): Int64\nimpl ReadArgs for Int64 =\n  let args(v: Int64): Int64 = v\n0" ] do
      let parsed = Cli.parseCliScript state "Tests" "script" code
      Expect.isOk parsed "parameters, local bindings and impl methods remain legal"

    for code in
      [ "module Nested =\n  let args(): Int64 = 42\nNested.args()"
        "module Nested =\n  val args = 42\nif args == [\"input\"] then Nested.args else 0" ] do
      let script = parse code
      let! result = Cli.execute state script (scriptInput code [ "input" ])
      Expect.equal
        result
        (Ok(LibExecution.RuntimeTypes.DInt64 42L))
        "qualified args declarations coexist with script input"

    for code in [ "val args = 42\nargs"; "let args(): Int64 = 42\nargs()" ] do
      let parsed = Cli.parseCliExpr state code
      Expect.isOk parsed "eval may declare values and functions named args"
  }


let private testCallToALaterNestedFnIsNamed =
  test "a script names a call to a function nested below it, before running" {
    let state = executionStateFor pmPT false
    let code =
      "let limit = 0\n"
      + "let isEven(n: Int64): Bool = if n <= limit then true else isOdd(n - 1)\n"
      + "let isOdd(n: Int64): Bool = if n <= 0 then false else isEven(n - 1)\n"
      + "isEven(4)"
    let parsed = Cli.parseCliScript state "Tests" "script" code
    match parsed with
    | Error [ (diagnostic : LibParser.Parser.Diagnostic) ] ->
      Expect.equal
        diagnostic.code
        "SCRIPT-NESTED-FORWARD-CALL"
        "a targeted diagnostic"
      Expect.equal diagnostic.range.start.row 1 "at the call, on isEven's line"
      Expect.equal
        diagnostic.hint
        (Some
          "write `val limit = ...` if it is a constant, or move the `let` below the functions and pass the value in")
        "naming the fix"
    | other -> failtest $"Expected one diagnostic, got %A{other}"

    let earlierOnly =
      "let limit = 2\n"
      + "let double(x: Int64): Int64 = x * limit\n"
      + "let quadruple(x: Int64): Int64 = double(double(x))\n"
      + "quadruple(3)"
    let parsed = Cli.parseCliScript state "Tests" "script" earlierOnly
    Expect.isOk parsed "a nested function may call the ones above it"
  }

/// `dark run` checks a script's types before running it only when one of its bare numbers could
/// be something other than an Int64 or a Float64.
let private testWhichScriptsMeetOtherNumbers =
  let meets code = Cli.meetsOtherNumbers (executionStateFor pmPT false) (parse code)
  testList
    "which scripts can meet a number type other than Int64"
    [ test "plain scripts can't" {
        Expect.isFalse
          (meets "let n = 3\nStdlib.printLine($\"n = {n}\")")
          "a number in an interpolation"
        Expect.isFalse
          (meets "Stdlib.printLine(Stdlib.display(Stdlib.List.length([ 1, 2 ]) + 1))")
          "numbers passed to Int64 and generic fns"
      }
      test "a callee's or a suffix's UInt8 can" {
        Expect.isTrue
          (meets "let f(): Float64 = Stdlib.UInt8.toFloat64(300)\nf()")
          "a callee's UInt8 parameter"
        Expect.isTrue (meets "let n = 3\n$\"{n + 1u8}\"") "a suffixed number"
      } ]

let tests =
  testList
    "CliScriptLowering"
    [ testScriptInputNamesAreReserved
      testCallToALaterNestedFnIsNamed
      testScriptArgumentsAreInvocationSpecific
      scriptValueExecution
      testUnresolvedRefsDoNotCollide
      testIdenticalDeclarationsShareAHash
      testMutuallyRecursiveDeclarations
      testScriptTypeUnifiesWithPackageType
      testDeclarationsAreNameableAfterLowering
      testRegistryDoesNotDisplaceStoredNames
      testMiddleStatementErrorStopsTheScript
      testTopLevelSequencing
      testWhichScriptsMeetOtherNumbers ]
