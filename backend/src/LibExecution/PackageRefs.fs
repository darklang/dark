/// All Darklang code exists in package space, referenced by a hash of the content.
/// In many places throughout our F# codebase, we reference these package items.
///
/// e.g. in order to return an `Option` from a Builtin, we need to know the hash of
/// the `Option` package type when constructing the `DEnum` value.
///
/// Hashes are loaded lazily from `package-ref-hashes.txt` on first access. The file lives in
/// the source tree alongside this file, and in the CLI binary as an embedded resource. The CLI
/// embeds it, not this library, so a reload, which rewrites the file, recompiles only the CLI.
///
/// NOT tracked in git: an MSBuild target creates an empty one if missing (fresh clone,
/// or CI before reload-packages), and `reload-packages` fills it. Two branches that both
/// touch packages produce conflicting hashes, and a rebase on GitHub cannot regenerate
/// the file, so tracking it means a manual pull-reload-commit on every such branch.
///
/// The consequence to know: these hashes are what THIS build reloaded, derived from the
/// package sources in this commit. A store that has drifted from them does not agree, and
/// nothing here detects that.
///
/// All bindings are `unit -> string` functions (via partial application of `p`) so
/// that module initialization does not trigger file loading. This allows code that
/// depends on this module (e.g. migrations) to load without the hash file being
/// populated yet. Call sites use `PackageRefs.Type.Stdlib.option ()`.
module LibExecution.PackageRefs

open Prelude

let private parseLines (lines : string seq) =
  lines
  |> Seq.choose (fun line ->
    let line = line.Trim()
    if line = "" then
      None
    else
      match line.Split('|') with
      | [| fqn; hash |] -> Some(fqn, hash)
      | _ -> None)
  |> Map.ofSeq

/// A read failure is REPORTED, not swallowed into an empty map.
///
/// An empty map is not a benign default: every kernel package lookup then fails much
/// later with a bare `Function <64 hex> couldn't be found`, which reads like a build
/// problem and sends you looking in the wrong place. Say what went wrong, where it
/// went wrong.
let private warnOnce =
  System.Collections.Concurrent.ConcurrentDictionary<string, bool>()

let private warn (msg : string) : unit =
  if warnOnce.TryAdd(msg, true) then
    System.Console.Error.WriteLine $"warning: {msg}"

let private loadHashes () : Map<string, string> =
  let sourceTreePath =
    System.IO.Path.Combine(__SOURCE_DIRECTORY__, "package-ref-hashes.txt")
    |> System.IO.Path.GetFullPath
  let fromSourceTree () : Option<Map<string, string>> =
    if System.IO.File.Exists(sourceTreePath) then
      let content = System.IO.File.ReadAllLines(sourceTreePath)
      if content.Length = 0 then
        warn
          $"package-ref-hashes.txt is empty ({sourceTreePath}). \
            Kernel package lookups will fail; run `scripts/build/reload-packages` to regenerate it."
        Some Map.empty
      else
        Some(content |> parseLines)
    else
      None
  let embedded () : Option<Map<string, string>> =
    let entry = System.Reflection.Assembly.GetEntryAssembly()
    use stream =
      if isNull entry then
        null
      else
        entry.GetManifestResourceStream("package-ref-hashes.txt")
    if stream <> null then
      use reader = new System.IO.StreamReader(stream)
      Some(reader.ReadToEnd().Split('\n') |> parseLines)
    else
      None
  try
    // A release binary reads the copy it was built with. The source path is baked in at
    // compile time, so where a checkout sits at that path (our dev containers), reading it
    // first gave an older binary the newest build's hashes and `Function ... couldn't be found`.
    // A debug build reads the source tree first: a reload rewrites the file without rebuilding.
#if DEBUG
    let found = fromSourceTree () |> Option.orElseWith embedded
#else
    let found = embedded () |> Option.orElseWith fromSourceTree
#endif
    match found with
    | Some hashes -> hashes
    | None ->
      warn
        "package-ref-hashes.txt not found in the source tree or as an embedded resource. \
         Kernel package lookups will fail."
      Map.empty
  with
  | :? Exception.InternalException -> reraise ()
  | e ->
    warn
      $"package-ref-hashes.txt could not be read ({e.Message}). Kernel package lookups will fail."
    Map.empty

/// The pins that are NOT allowed to move quietly.
///
/// Ordinary pins move all the time: something below them changes, `reload-packages` rewrites the line, the
/// diff is the review. These are different in kind -- they are depended on by essentially every package, so
/// their identity moving means something changed underneath the whole tree, or hashing itself is wrong.
/// The regenerator refuses to rewrite one without `reload-packages --repin-hardened`.
///
/// Keep this list SHORT: a pin is hardened because moving it is alarming, not because it is important.
/// Harden too many and the override flag becomes routine.
let hardened : Set<string> =
  Set.ofList
    [ "type/Stdlib.Option.Option"
      "type/Stdlib.Result.Result"
      "type/LanguageTools.ProgramTypes.ItemLocation" ]

// Each of these three refers only to builtins and its own type parameters, so its hash moves only if its own
// declaration changes or hashing itself does.
//
// Deliberately NOT hardened: `fn/Cli.executeCliCommand`. It moves whenever the CLI changes, and hardening
// a pin that moves routinely just teaches everyone the override flag.
//
// Deliberately NOT hardened either: `type/LanguageTools.ProgramTypes.PackageOp`. It reaches every expression
// form through `AddFn`, so adding a field to any AST case moves it. That is routine, and `ItemLocation`,
// which it contains, still trips on the alarming kind of move.

/// The hashes and the generation they belong to. The generation is bumped whenever the hashes
/// are replaced. Each ref closure caches its resolved hash against the generation it resolved
/// under, so a reload invalidates every cached ref without tracking them.
[<NoComparison; NoEquality>]
type private HashState = { generation : int; hashes : Map<string, string> }

/// Loaded on first access, can be replaced after the hash file is regenerated (e.g. during
/// reload-packages in CI). One reference, so a reader never pairs a new generation with an
/// old map: checker workers resolve refs concurrently.
let mutable private hashState : HashState option = None

/// Replaces the hashes, one generation past whatever is current.
let private publish (hashes : Map<string, string>) : unit =
  let rec go () =
    let prev = System.Threading.Volatile.Read(&hashState)
    let generation =
      match prev with
      | Some s -> s.generation + 1
      | None -> 1
    let next = Some { generation = generation; hashes = hashes }
    let seen = System.Threading.Interlocked.CompareExchange(&hashState, next, prev)
    if not (obj.ReferenceEquals(seen, prev)) then go ()
  go ()

let private getState () : HashState =
  match System.Threading.Volatile.Read(&hashState) with
  | Some s -> s
  | None ->
    let first = Some { generation = 1; hashes = loadHashes () }
    // A concurrent first load or `setHashes` may have published already; theirs wins.
    match System.Threading.Interlocked.CompareExchange(&hashState, first, None) with
    | Some s -> s
    | None -> first.Value

let private getHashes () : Map<string, string> = (getState ()).hashes

/// Every hash the runtime resolves by name. Read by tooling that has to treat an F#-side call as
/// a root: nothing in `packages/` names these, so a reachability walk over package bodies alone
/// reports them, and everything only they reach, as dead.
let allHashes () : Set<string> = getHashes () |> Map.values |> Set.ofSeq

/// Every ref the runtime resolves, by name, with its hash.
let named () : Map<string, string> = getHashes ()

let currentGeneration () : int = (getState ()).generation

/// Force-reload hashes from disk. Call after PackageRefsGenerator writes
/// the hash file so that subsequent PackageRefs calls get real values.
let reloadHashes () : unit = publish (loadHashes ())

/// Set hashes directly from a map (for installed CLIs where the
/// source tree isn't available to write/read the hashes file).
let setHashes (hashes : Map<string, string>) : unit = publish hashes


/// A closure resolving `fqn` against the hash file. Resolution is cached once per hash
/// generation: the answer cannot change while the generation is stable, and resolving per
/// call costs a Map walk -- these sit under Option and Result construction, so they run
/// constantly. Returns "" if the hash file is empty (CI before reload-packages).
let private makeRef (fqn : string) : unit -> string =
  // Publish the generation and hash together: checker workers resolve refs concurrently.
  // Separate writes let a reader see the new generation with an empty or stale hash.
  let mutable cached = (-1, "")

  fun () ->
    let gen = currentGeneration ()
    let (cachedGen, cachedHash) = System.Threading.Volatile.Read(&cached)
    if gen = cachedGen then
      cachedHash
    else
      let h = getHashes ()
      match Map.tryFind fqn h with
      | Some hash ->
        System.Threading.Volatile.Write(&cached, (gen, hash))
        hash
      | None ->
        if Map.isEmpty h then
          "" // Hash file not yet populated (CI before reload-packages)
        else
          // A non-empty file missing this ref is stale: a ref was added, or an older
          // binary regenerated it in place (`growIfNeeded` rewrites it).
          Exception.raiseInternal
            $"PackageRefs: {fqn} hash not found. The hash file is stale; run `scripts/dev/build backend/global.json` to regenerate it."
            [ "fqn", fqn ]

/// Every ref FQN declared below. Written only while this module initializes, which runs once
/// on one thread, so it never changes after the first read.
let mutable private declared : Set<string> = Set.empty

let private declare (kind : string) (modules : string list) (name : string) =
  // Concatenated rather than interpolated: a triple-quoted interpolation goes through F#'s format
  // parser, and every ref is declared during startup.
  let fqn = kind + "/" + String.concat "." modules + "." + name
  declared <- Set.add fqn declared
  makeRef fqn

/// The FQN (`<kind>/<modules>.<name>`) of every ref this runtime declares. Used by
/// PackageRefsGenerator.
let declaredNames () : Set<string> = declared


module Type =
  let private p modules name : (unit -> string) = declare "type" modules name

  module Stdlib =
    let private p addl = p ("Stdlib" :: addl)

    let result = p [ "Result" ] "Result"
    let option = p [ "Option" ] "Option"
    let test = p [ "Test" ] "Result"

    let bigIntParseError = p [ "BigInt" ] "ParseError"
    let floatParseError = p [ "Float64" ] "ParseError"
    let cryptoDigestAlgorithm = p [ "Crypto" ] "DigestAlgorithm"
    let compressionGzipError = p [ "Compression" ] "GzipError"
    let compressionGzipState = p [ "Compression"; "Gzip" ] "State"
    let compressionGzipStage = p [ "Compression"; "Gzip" ] "Stage"
    let uuidParseError = p [ "Uuid" ] "ParseError"
    let dateTimeParseError = p [ "DateTime" ] "ParseError"

    module Http =
      let request = p [ "Http" ] "Request"
      let response = p [ "Http" ] "Response"
      let status = p [ "Http" ] "Status"

    module Net =
      let port = p [ "Net" ] "Port"

    module Secret =
      let piece = p [ "Secret" ] "Piece"
      let use_ = p [ "Secret" ] "Use"
      let useError = p [ "Secret" ] "UseError"
      let signed = p [ "Secret" ] "Signed"

    module Math =
      let outOfRange = p [ "Math" ] "OutOfRange"
      let overflow = p [ "Math" ] "Overflow"
      let divisionError = p [ "Math" ] "DivisionError"

    module HttpClient =
      let private p addl = p ("HttpClient" :: addl)
      let badHeader = p [] "BadHeader"
      let badUrlDetails = p [] "BadUrlDetails"
      let networkTarget = p [] "NetworkTarget"
      let networkFailure = p [] "NetworkFailure"
      let requestError = p [] "RequestError"
      let response = p [] "Response"
      let secretPart = p [] "SecretPart"
      let hop = p [] "Hop"
      let sent = p [] "Sent"

    module Json =
      let options = p [ "Json"; "Options" ] "Options"

      module ParseError =
        let private p addl = p ("Json" :: "ParseError" :: addl)

        module JsonPath =
          let part = p [ "JsonPath"; "Part" ] "Part"
        let parseError = p [] "ParseError"

    module Regex =
      let private p addl = p ("Regex" :: addl)
      let regexError = p [] "RegexError"
      let match_ = p [] "Match"
      let capture = p [] "Capture"
      let range = p [] "Range"

    module AltJson =
      let private p addl = p ("AltJson" :: addl)
      let json = p [] "Json"

    module Cli =
      let private p addl = p ("Cli" :: addl)

      module Posix =
        let private p addl = p ("Posix" :: addl)
        let pid = p [] "Pid"
        let exitCode = p [] "ExitCode"

    /// The scheduler's event contract (`docs/processes.md`).
    module Host =
      let private p addl = p ("Host" :: addl)
      let eventSpec = p [] "EventSpec"
      let rawEvent = p [] "RawEvent"

    /// What `Stdlib.Exec.spawn` hands back.
    module Exec =
      let private p addl = p ("Exec" :: addl)
      let handle = p [] "Handle"

  module LanguageTools =
    let private p addl = p ("LanguageTools" :: addl)
    let sign = p [] "Sign"
    module Formatter =
      let private p addl = p ("Formatter" :: addl)
      let file = p [] "File"
      let declaration = p [] "Declaration"
      let item = p [] "Item"
      let rawComment = p [] "RawComment"
      let localFn = p [] "LocalFn"
      let implMember = p [] "ImplMember"
    let builtinValue = p [] "BuiltinValue"
    let builtinFnParam = p [] "BuiltinFunctionParameter"
    let builtinFn = p [] "BuiltinFunction"
    let builtinFnPurity = p [] "BuiltinFunctionPurity"

    /// This instance's store: its backups (`LanguageTools.LocalStore.backups`).
    module LocalStore =
      let private p addl = p ("LocalStore" :: addl)
      let backup = p [] "Backup"
      let backupAction = p [] "BackupAction"

    /// The process table (`dark ps`).
    module Exec =
      let private p addl = p ("Exec" :: addl)
      let entry = p [] "Entry"
      let parkedOn = p [] "ParkedOn"
      let status = p [] "Status"
      let summary = p [] "Summary"
      let detail = p [] "Detail"
      let machineProcess = p [] "MachineProcess"

    /// The structured runtime policy — the F#/Dark wire form.
    module Permissions =
      let private p addl = p ("Permissions" :: addl)
      let scope = p [] "Scope"
      let hostRule = p [] "HostRule"
      let httpRule = p [] "HttpRule"
      let httpPath = p [] "HttpPath"
      let processRule = p [] "ProcessRule"
      let secretTarget = p [] "SecretTarget"
      let effect = p [] "Effect"
      let rule = p [] "Rule"
      let policy = p [] "Policy"
      let approvalFailure = p [] "ApprovalFailure"
      let approvalReviewReason = p [] "ApprovalReviewReason"
      let approvalTarget = p [] "ApprovalTarget"
      let approval = p [] "Approval"

    module Parser =
      let private p addl = p ("Parser" :: addl)
      let point = p [] "Point"
      let range = p [] "Range"
      let diagnostic = p [] "Diagnostic"
      let fileKind = p [] "FileKind"

    /// Package-type refs for the Dark `LanguageTools.WrittenTypes` — the
    /// range-complete syntax tree consumed by the semantic highlighter / LSP.
    /// The parser's F# `LibParser.WrittenTypes` is converted 1:1 into these Dark
    /// values (Dvals) by `WrittenTypesToDarkTypes` in `Builtins.Language/Libs/Parser.fs`.
    module WrittenTypes =
      let private p addl = p ("WrittenTypes" :: addl)
      let parsedFile = p [] "ParsedFile"
      let sourceFile = p [ "SourceFile" ] "SourceFile"
      let sourceFileDeclaration = p [ "SourceFile" ] "SourceFileDeclaration"
      let typeReference = p [ "TypeReference" ] "TypeReference"
      let expr = p [] "Expr"
      let matchPattern = p [] "MatchPattern"
      let matchCase = p [] "MatchCase"
      let pipeExpr = p [] "PipeExpr"
      let letPattern = p [] "LetPattern"
      let stringSegment = p [] "StringSegment"
      let infix = p [] "Infix"
      let infixFnName = p [] "InfixFnName"
      let binaryOperation = p [] "BinaryOperation"
      let moduleIdentifier = p [] "ModuleIdentifier"
      let variableIdentifier = p [] "VariableIdentifier"
      let fnIdentifier = p [] "FnIdentifier"
      let qualifiedFnIdentifier = p [] "QualifiedFnIdentifier"
      let typeIdentifier = p [] "TypeIdentifier"
      let qualifiedTypeIdentifier = p [] "QualifiedTypeIdentifier"
      let valueIdentifier = p [] "ValueIdentifier"
      let typeReferenceBuiltin = p [ "TypeReference" ] "Builtin"
      let typeParamBound = p [] "TypeParamBound"
      let fnDeclaration = p [ "FnDeclaration" ] "FnDeclaration"
      let fnParameter = p [ "FnDeclaration" ] "Parameter"
      let fnNormalParameter = p [ "FnDeclaration" ] "NormalParameter"
      let fnUnitParameter = p [ "FnDeclaration" ] "UnitParameter"
      let valueDeclaration = p [ "ValueDeclaration" ] "ValueDeclaration"
      let testDeclaration = p [ "TestDeclaration" ] "TestDeclaration"
      let testExpectedError = p [ "TestDeclaration" ] "ExpectedError"
      let secretDeclaration = p [ "SecretDeclaration" ] "SecretDeclaration"
      let moduleDeclaration = p [ "ModuleDeclaration" ] "ModuleDeclaration"
      let moduleDeclarationDeclaration = p [ "ModuleDeclaration" ] "Declaration"
      let typeDeclaration = p [ "TypeDeclaration" ] "TypeDeclaration"
      let traitDeclaration = p [ "TraitDeclaration" ] "TraitDeclaration"
      let traitMethod = p [ "TraitDeclaration" ] "Method"
      let implDeclaration = p [ "ImplDeclaration" ] "ImplDeclaration"
      let implMember = p [ "ImplDeclaration" ] "Member"
      let typeDeclDefinition = p [ "TypeDeclaration" ] "Definition"
      let typeDeclRecordField = p [ "TypeDeclaration" ] "RecordField"
      let typeDeclEnumField = p [ "TypeDeclaration" ] "EnumField"
      let typeDeclEnumCase = p [ "TypeDeclaration" ] "EnumCase"

    module RuntimeTypes =
      let private p addl = p ("RuntimeTypes" :: addl)
      let hash = p [] "Hash"
      let implCandidate = p [] "ImplCandidate"

      module FQTypeName =
        let private p addl = p ("FQTypeName" :: addl)
        let package = p [] "Package"
        let fqTypeName = p [] "FQTypeName"

      module FQTraitName =
        let private p addl = p ("FQTraitName" :: addl)
        let fqTraitName = p [] "FQTraitName"

      module FQValueName =
        let private p addl = p ("FQValueName" :: addl)
        let builtin = p [] "Builtin"
        let fqValueName = p [] "FQValueName"

      module FQFnName =
        let private p addl = p ("FQFnName" :: addl)
        let builtin = p [] "Builtin"
        let traitMethod = p [] "TraitMethod"
        let implChoice = p [] "ImplChoice"
        let fqFnName = p [] "FQFnName"

      let nameResolutionError = p [] "NameResolutionError"
      let nameResolution = p [] "NameResolution"
      let executionPoint = p [] "ExecutionPoint"
      let typeReference = p [] "TypeReference"
      let letPattern = p [] "LetPattern"
      let matchPattern = p [] "MatchPattern"
      let dval = p [] "Dval"
      let knownType = p [] "KnownType"
      let valueType = p [] "ValueType"
      let stringSegment = p [] "StringSegment"
      let instruction = p [] "Instruction"
      let instructions = p [] "Instructions"
      let lambdaImpl = p [] "LambdaImpl"
      let applicableNamedFn = p [] "ApplicableNamedFn"
      let applicableLambda = p [] "ApplicableLambda"
      let applicable = p [] "Applicable"

      module RuntimeError =
        let private p addl = p ("RuntimeError" :: addl)

        module Bools =
          let error = p [ "Bools" ] "Error"
        module BigInts =
          let error = p [ "BigInts" ] "Error"
          let outOfRangeKind = p [ "BigInts" ] "OutOfRangeKind"
        module Strings =
          let error = p [ "Strings" ] "Error"
        module Lists =
          let private p addl = p ("Lists" :: addl)
          let error = p [] "Error"
        module Dicts =
          let error = p [ "Dicts" ] "Error"
        module Lets =
          let error = p [ "Lets" ] "Error"
        module Matches =
          let error = p [ "Matches" ] "Error"
        module Enums =
          let error = p [ "Enums" ] "Error"
        module Records =
          let error = p [ "Records" ] "Error"
        module Applications =
          let error = p [ "Applications" ] "Error"
        module Statements =
          let error = p [ "Statements" ] "Error"
        module Unwraps =
          let error = p [ "Unwraps" ] "Error"
        module Jsons =
          let error = p [ "Jsons" ] "Error"
        module Traits =
          let error = p [ "Traits" ] "Error"
        module CLIs =
          let error = p [ "CLIs" ] "Error"
        module TrustedCommands =
          let action = p [ "TrustedCommands" ] "Action"
        module Denials =
          let reason = p [ "Denials" ] "Reason"
          let layer = p [ "Denials" ] "Layer"
          let suggestion = p [ "Denials" ] "Suggestion"

        let error = p [] "Error"

    module ProgramTypes =
      let private p addl = p ("ProgramTypes" :: addl)
      let hash = p [] "Hash"
      let nameResolutionError = p [] "NameResolutionError"
      let resolvedName = p [] "ResolvedName"
      let nameResolution = p [] "NameResolution"

      module FQTypeName =
        let private p addl = p ("FQTypeName" :: addl)
        let package = p [] "Package"
        let fqTypeName = p [] "FQTypeName"

      module FQTraitName =
        let private p addl = p ("FQTraitName" :: addl)
        let fqTraitName = p [] "FQTraitName"

      module FQValueName =
        let private p addl = p ("FQValueName" :: addl)
        let builtin = p [] "Builtin"
        let fqValueName = p [] "FQValueName"

      module FQFnName =
        let private p addl = p ("FQFnName" :: addl)
        let builtin = p [] "Builtin"
        let traitMethod = p [] "TraitMethod"
        let implChoice = p [] "ImplChoice"
        let boundImpl = p [] "BoundImpl"
        let fqFnName = p [] "FQFnName"

      let typeReference = p [] "TypeReference"
      let traitRef = p [] "TraitRef"
      let bound = p [] "Bound"
      let letPattern = p [] "LetPattern"
      let matchPattern = p [] "MatchPattern"
      let matchCase = p [] "MatchCase"
      let stringSegment = p [] "StringSegment"
      let binaryOperation = p [] "BinaryOperation"
      let infixFnName = p [] "InfixFnName"
      let infix = p [] "Infix"
      let operator = p [] "Operator"
      let pipeExpr = p [] "PipeExpr"
      let expr = p [] "Expr"
      let deprecation = p [] "Deprecation"
      let itemLocation = p [] "ItemLocation"
      let modulePath = p [] "ModulePath"
      let packageLocation = p [] "PackageLocation"
      let locatedItem = p [] "LocatedItem"

      module TypeDeclaration =
        let private p addl = p ("TypeDeclaration" :: addl)
        let recordField = p [] "RecordField"
        let enumField = p [] "EnumField"
        let enumCase = p [] "EnumCase"
        let definition = p [] "Definition"
        let typeDeclaration = p [] "TypeDeclaration"

      module PackageType =
        let private p addl = p ("PackageType" :: addl)
        let packageType = p [] "PackageType"

      module Trait =
        let private p addl = p ("Trait" :: addl)
        let method_ = p [] "Method"
        let trait_ = p [] "Trait"

      module TraitImpl =
        let private p addl = p ("TraitImpl" :: addl)
        let traitImpl = p [] "TraitImpl"

      module PackageValue =
        let private p addl = p ("PackageValue" :: addl)
        let packageValue = p [] "PackageValue"

      module PackageFn =
        let private p addl = p ("PackageFn" :: addl)
        let parameter = p [] "Parameter"
        let packageFn = p [] "PackageFn"

      module PackageTest =
        let private p addl = p ("PackageTest" :: addl)
        let packageTest = p [] "PackageTest"
        let expectedError = p [] "ExpectedError"

      module PackageSecret =
        let private p addl = p ("PackageSecret" :: addl)
        let packageSecret = p [] "PackageSecret"
        let kind = p [] "Kind"

      module Search =
        let private p addl = p ("Search" :: addl)
        let entityType = p [] "EntityType"
        let searchDepth = p [] "SearchDepth"
        let searchQuery = p [] "SearchQuery"
        let searchResults = p [] "SearchResults"

      let referenceNamesSnapshot = p [] "ReferenceNamesSnapshot"
      let packageOp = p [] "PackageOp"
      let itemKind = p [] "ItemKind"
      let reference = p [] "Reference"
      let docPart = p [] "DocPart"
      let deprecationKind = p [] "DeprecationKind"
      let decisionKind = p [] "DecisionKind"
      let propagateRepoint = p [] "PropagateRepoint"

    module AtRestTypeChecker =
      let private p addl = p ("AtRestTypeChecker" :: addl)
      let checkFailure = p [] "CheckFailure"

    module PackageManager =
      let unresolvedTraitCall = p [ "PackageManager" ] "UnresolvedTraitCall"

      module Test =
        let private p addl = p ("PackageManager" :: "Test" :: addl)
        let resultKey = p [] "ResultKey"
        let placement = p [] "Placement"

  module Tracing =
    /// A trace IS a run: the row `dark traces list/show/resume/fork` works on.
    let trace = p [ "Tracing" ] "Trace"
    let status = p [ "Tracing" ] "Status"
    let inputVar = p [ "Tracing" ] "InputVar"
    let fnCall = p [ "Tracing" ] "FnCall"
    let traceData = p [ "Tracing" ] "TraceData"
    /// What `tracesQuery` is asked, and what it answers with.
    let traceQuery = p [ "Tracing" ] "TraceQuery"
    let traceAnswer = p [ "Tracing" ] "TraceAnswer"
    /// Which runs `tracesDelete` deletes.
    let traceSelection = p [ "Tracing" ] "TraceSelection"
    let replayStop = p [ "Tracing" ] "ReplayStop"
    let scriptOrEvalInput = p [ "Tracing" ] "ScriptOrEvalInput"
    let scriptOptions = p [ "Tracing" ] "ScriptOptions"

  module Cli =
    let executionError = p [ "Cli"; "ExecutionError" ] "ExecutionError"
    let unhandled = p [ "Cli"; "ExecutionError" ] "Unhandled"
    let permissionDenied = p [ "Cli"; "ExecutionError" ] "PermissionDenied"

  module SCM =
    let storeHealth = p [ "SCM"; "StoreHealth" ] "Counts"
    /// What `scmDeps` is asked, and what it answers with.
    let depQuery = p [ "SCM"; "Deps" ] "DepQuery"
    let depEdge = p [ "SCM"; "Deps" ] "DepEdge"
    /// Why `pmDependents`, `pmNamedReferences` or `pmDependencyReview` could not answer.
    let readError = p [ "SCM"; "Deps" ] "ReadError"
    /// What `scmBindings` is asked, and what it answers with.
    let bindingFilter = p [ "SCM"; "Bindings" ] "BindingFilter"
    let bindingRow = p [ "SCM"; "Bindings" ] "BindingRow"
    /// What `scmBranches` is asked, and what it answers with.
    let branchFilter = p [ "SCM"; "Branches" ] "BranchFilter"
    let branchInfo = p [ "SCM"; "Branches" ] "BranchInfo"
    let nameBase = p [ "SCM"; "Conflicts" ] "NameBase"

    /// What `scmCommits` is asked, and what it answers with.
    let commitFilter = p [ "SCM"; "Commits" ] "CommitFilter"
    let commitPage = p [ "SCM"; "Commits" ] "CommitPage"
    let commit = p [ "SCM"; "Commits" ] "Commit"

    /// What `scmConflicts` is asked, and what it answers with.
    let conflictFilter = p [ "SCM"; "Conflicts" ] "ConflictFilter"
    let conflictRow = p [ "SCM"; "Conflicts" ] "ConflictRow"

    /// What `scmOps` is asked, and what it answers with.
    let opFilter = p [ "SCM"; "PackageOps" ] "OpFilter"
    let opPage = p [ "SCM"; "PackageOps" ] "OpPage"
    let opRow = p [ "SCM"; "PackageOps" ] "OpRow"

    /// The SCM actions (`scmCommit`, `scmBranch`, `scmMerge`, `scmDiscard`, `scmResolve`): what
    /// they are asked and what they answer.
    let refusal = p [ "SCM"; "Actions" ] "Refusal"
    let failure = p [ "SCM"; "Actions" ] "Failure"
    let commitRequest = p [ "SCM"; "Actions" ] "CommitRequest"
    let committed = p [ "SCM"; "Actions" ] "Committed"
    let branchAction = p [ "SCM"; "Actions" ] "BranchAction"
    let branchDone = p [ "SCM"; "Actions" ] "BranchDone"
    let mergeAction = p [ "SCM"; "Actions" ] "MergeAction"
    let reconciled = p [ "SCM"; "Actions" ] "Reconciled"
    let discardWhat = p [ "SCM"; "Actions" ] "DiscardWhat"
    let resolution = p [ "SCM"; "Actions" ] "Resolution"
    let detectRequest = p [ "SCM"; "Actions" ] "DetectRequest"

    /// A conflict as Dark holds it, which `scmMerge` and `scmDetect` answer with.
    let conflict = p [ "SCM"; "Conflicts" ] "Conflict"
    let candidate = p [ "SCM"; "Conflicts" ] "Candidate"


/// Traits are their own item kind.
module Trait =
  let private p modules name : (unit -> string) = declare "trait" modules name

  module Stdlib =
    let private p addl = p ("Stdlib" :: addl)

    /// The traits the operators lower to (`NumericTraits.fs`, `FastOps.traitTag`).
    module Traits =
      let add = p [] "Add"
      let subtract = p [] "Subtract"
      let multiply = p [] "Multiply"
      let divide = p [] "Divide"
      let modulo = p [] "Modulo"
      let power = p [] "Power"
      let negate = p [] "Negate"
      let compare = p [] "Compare"
      let bitwiseAnd = p [] "BitwiseAnd"
      let bitwiseOr = p [] "BitwiseOr"
      let bitwiseXor = p [] "BitwiseXor"
      let bitwiseNot = p [] "BitwiseNot"
      let shiftLeft = p [] "ShiftLeft"
      let shiftRight = p [] "ShiftRight"

    /// String interpolation's `Display`, and the `Inspect` the value printer consults.
    let display = p [] "Display"
    let inspect = p [] "Inspect"

    /// What `Json.serialize` and `Json.parse` ask a type of its own.
    module Json =
      let toJson = p [ "Json" ] "ToJson"
      let fromJson = p [ "Json" ] "FromJson"


module Fn =
  let private p modules name : (unit -> string) = declare "fn" modules name

  module Stdlib =
    let private p addl = p ("Stdlib" :: addl)

    let inspect = p [] "inspect"

    module HttpServer =
      let handle = p [ "HttpServer"; "Middleware" ] "__handle"
      let standardHeaders = p [ "HttpServer"; "Middleware" ] "standardHeaders"

  module LanguageTools =
    let private p addl = p ("LanguageTools" :: addl)
    module LanguageServer =
      /// The language server in a browser tab, one message at a time.
      module Tab =
        let start = p [ "LanguageServer"; "Tab" ] "start"
        let step = p [ "LanguageServer"; "Tab" ] "step"

    module AtRestTypeChecker =
      let checkPackageOps = p [ "AtRestTypeChecker" ] "checkPackageOps"
      let checkPackageOpsOn = p [ "AtRestTypeChecker" ] "checkPackageOpsOn"

    module Parser =
      let private p addl = p ("Parser" :: addl)
      let parsePTExpr = p [ "Parse" ] "parsePTExpr"
      let parsePTExprInContext = p [ "Parse" ] "parsePTExprInContext"
      let parsePTSourceFileWithOps = p [ "Parse" ] "parsePTSourceFileWithOps"
      let parseErrorToString = p [ "Parse"; "ParseError" ] "toString"

      module CliScript =
        let private p addl = p ("CliScript" :: addl)
        let parseForCli = p [] "parseForCli"

  module PrettyPrinter =
    let private p addl = p ("PrettyPrinter" :: addl)
    module RuntimeTypes =
      let private p addl = p ("RuntimeTypes" :: addl)
      let dval = p [] "dval"
      let fnName = p [] "fnName"
      let callStack = p [] "callStack"

      module Dval =
        let private p addl = p ("Dval" :: addl)
        let valueTypeName = p [] "valueTypeName"

      module RuntimeError =
        let private p addl = p ("RuntimeError" :: addl)
        let toString = p [] "toString"
        let toErrorMessage = p [] "toErrorMessage"

    module ProgramTypes =
      let private p addl = p ("ProgramTypes" :: addl)
      let sourceFileAtWidth = p [] "sourceFileAtWidth"

  module Cli =
    let executeCliCommand = p [ "Cli" ] "executeCliCommand"
    module Startup =
      let keptEdits = p [ "Cli"; "Startup" ] "keptEdits"
      let uncaughtError = p [ "Cli"; "Startup" ] "uncaughtError"
    module Profile =
      let summary = p [ "Cli"; "Profile" ] "summary"

  module Internal =
    let private p addl = p ("Internal" :: addl)
    module Test =
      let private p addl = p ("Test" :: addl)
      let parseSingleTestFromFile = p [] "parseSingleTestFromFile"


/// Missing or empty entries among the refs declared by this runtime.
let missingNames (hashes : Map<string, string>) : List<string> =
  declared
  |> Set.toList
  |> List.filter (fun fqn ->
    match Map.tryFind fqn hashes with
    | Some hash -> System.String.IsNullOrWhiteSpace hash
    | None -> true)

/// Refuse to export a seed with refs that cannot support this runtime.
let validate () : unit =
  let missing = missingNames (getHashes ())
  if not (List.isEmpty missing) then
    Exception.raiseInternal
      ("PackageRefs: missing hashes: "
       + String.concat ", " missing
       + ". Run `scripts/dev/build backend/global.json` before exporting a seed.")
      [ "missing", missing ]
