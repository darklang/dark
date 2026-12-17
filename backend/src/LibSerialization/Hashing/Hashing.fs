/// Content-addressable hashing for package items.
///
/// Computes SHA-256 hashes of canonical serialized forms, with SCC-aware
/// batch hashing for mutually-recursive definitions (Tarjan's algorithm).
///
/// The hash is MEANING-STABLE: bound-variable names don't affect it, so two functions identical up to a
/// rename share one content hash. A parameter use is positional (`EArg index`) and
/// `Canonical.writeParameter` doesn't hash the parameter name; let/lambda/match binders are renamed to a
/// canonical `$0`,`$1`,... in a fixed structural traversal before hashing. Free variables, ids, types and
/// qualified refs are left untouched.
namespace LibSerialization.Hashing

open System.IO
open System.Security.Cryptography
open Prelude
open LibExecution.ProgramTypes
module PT = LibExecution.ProgramTypes

module Common = LibSerialization.Binary.Serializers.Common
module PTC = LibSerialization.Binary.Serializers.PT.Common


[<AutoOpen>]
module Hashing =

  type HashRefMode = Canonical.HashRefMode
  let Normal = Canonical.Normal


  // =====================
  // Hash computation helpers
  // =====================

  let private fromSHA256Bytes (bytes : byte array) : Hash =
    Hash(System.Convert.ToHexStringLower(bytes))

  /// Serialize to bytes using a writer function, then SHA-256 hash to Hash. The bytes are hashed
  /// where they were written, in this thread's reused stream.
  let private hashWithWriter (writerFn : BinaryWriter -> unit) : Hash =
    Common.Scratch.WithStream(fun ms w ->
      writerFn w
      w.Flush()
      let digest = Common.Scratch.Bytes 32
      SHA256.HashData(
        System.ReadOnlySpan<byte>(ms.GetBuffer(), 0, int ms.Length),
        System.Span<byte>(digest, 0, 32)
      )
      |> ignore<int>
      Hash(
        System.Convert.ToHexStringLower(System.ReadOnlySpan<byte>(digest, 0, 32))
      ))

  /// The hash of PROSE, which is said about content rather than being content.
  ///
  /// `UpdateDoc.previous` names the text it replaces, and has to say WHICH without carrying it.
  /// Not `hashWithWriter`: that is over a canonical serialization, this is over the bytes of a
  /// string. Same shape (SHA-256, lowercase hex) so the two are alike in a column.
  let hashText (text : string) : Hash =
    text |> UTF8.toBytes |> SHA256.HashData |> fromSHA256Bytes


  // ---------------------
  // Alpha-normalization: this IS how a fn/value hashes (see the module doc).
  // ---------------------

  // The variables a pattern BINDS, left-to-right (deduped within an or-pattern, whose alternatives bind
  // the same names).

  let rec private letPatternVars (p : PT.LetPattern) : List<string> =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match p with
    | PT.LPVariable(_, name) -> [ name ]
    | PT.LPUnit _ -> []
    | PT.LPWildcard _ -> []
    | PT.LPTuple(_, first, second, rest) ->
      letPatternVars first @ letPatternVars second @ List.collect letPatternVars rest

  let rec private matchPatternVars (p : PT.MatchPattern) : List<string> =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match p with
    | PT.MPVariable(_, name) -> [ name ]
    | PT.MPEnum(_, _, fields) -> List.collect matchPatternVars fields
    | PT.MPTuple(_, first, second, rest) ->
      matchPatternVars first
      @ matchPatternVars second
      @ List.collect matchPatternVars rest
    | PT.MPList(_, pats) -> List.collect matchPatternVars pats
    | PT.MPListCons(_, head, tail) -> matchPatternVars head @ matchPatternVars tail
    // an or-pattern's alternatives bind the SAME variables: collect them once (first occurrence order)
    | PT.MPOr(_, pats) ->
      pats |> NEList.toList |> List.collect matchPatternVars |> List.distinct
    | PT.MPAs(_, pat, name) -> matchPatternVars pat @ [ name ]
    | PT.MPRecord(_, fields) -> List.collect (snd >> matchPatternVars) fields
    | _ -> [] // literal patterns bind nothing


  // Rewrite a pattern's bound-variable names per a name -> canonical map.

  let rec private renameLetPattern
    (m : Map<string, string>)
    (p : PT.LetPattern)
    : PT.LetPattern =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match p with
    | PT.LPVariable(id, name) ->
      PT.LPVariable(id, Map.tryFind name m |> Option.defaultValue name)
    | PT.LPUnit _ -> p
    | PT.LPWildcard _ -> p
    | PT.LPTuple(id, first, second, rest) ->
      PT.LPTuple(
        id,
        renameLetPattern m first,
        renameLetPattern m second,
        List.map (renameLetPattern m) rest
      )

  let rec private renameMatchPattern
    (m : Map<string, string>)
    (p : PT.MatchPattern)
    : PT.MatchPattern =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match p with
    | PT.MPVariable(id, name) ->
      PT.MPVariable(id, Map.tryFind name m |> Option.defaultValue name)
    | PT.MPEnum(id, caseName, fields) ->
      PT.MPEnum(id, caseName, List.map (renameMatchPattern m) fields)
    | PT.MPTuple(id, first, second, rest) ->
      PT.MPTuple(
        id,
        renameMatchPattern m first,
        renameMatchPattern m second,
        List.map (renameMatchPattern m) rest
      )
    | PT.MPList(id, pats) -> PT.MPList(id, List.map (renameMatchPattern m) pats)
    | PT.MPListCons(id, head, tail) ->
      PT.MPListCons(id, renameMatchPattern m head, renameMatchPattern m tail)
    | PT.MPOr(id, pats) -> PT.MPOr(id, NEList.map (renameMatchPattern m) pats)
    | PT.MPAs(id, pat, name) ->
      PT.MPAs(
        id,
        renameMatchPattern m pat,
        Map.tryFind name m |> Option.defaultValue name
      )
    | PT.MPRecord(id, fields) ->
      PT.MPRecord(
        id,
        List.map (fun (name, pat) -> (name, renameMatchPattern m pat)) fields
      )
    | _ -> p // literal patterns have no names


  // The core: rewrite an expr so every bound variable is a canonical `$n` name.

  // The counter is threaded as a `ref` mutated in a FIXED structural traversal order, so two
  // alpha-equivalent trees (identical structure, different names) get identical `$n` assignments.
  // A ref on purpose: handing the counter back with every result allocated 0.8 MB more hashing a
  // 3,000-fn script.

  let private mergeEnv
    (env : Map<string, string>)
    (m : Map<string, string>)
    : Map<string, string> =
    // inner bindings shadow outer ones
    Map.fold (fun acc k v -> Map.add k v acc) env m

  let private bind (counter : int ref) (vars : List<string>) : Map<string, string> =
    vars
    |> List.map (fun v ->
      let n = counter.Value
      counter.Value <- n + 1
      (v, "$" + string n))
    |> Map.ofList

  let private lookup (env : Map<string, string>) (name : string) : string =
    // a bound variable -> its canonical name; a free variable (not locally bound) -> unchanged
    Map.tryFind name env |> Option.defaultValue name

  let rec private norm
    (c : int ref)
    (env : Map<string, string>)
    (e : PT.Expr)
    : PT.Expr =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    let r = norm c env // recurse with the same scope (non-binding children)
    match e with
    // uses of variables: the whole point
    | PT.EVariable(id, name) -> PT.EVariable(id, lookup env name)

    // binders
    | PT.ELet(id, pat, typ, rhs, body) ->
      let rhs = norm c env rhs // `let` is non-recursive: the rhs is in the OUTER scope
      let m = bind c (letPatternVars pat)
      PT.ELet(id, renameLetPattern m pat, typ, rhs, norm c (mergeEnv env m) body)
    | PT.ELambda(id, pats, body) ->
      let m = bind c (pats |> NEList.toList |> List.collect letPatternVars)
      PT.ELambda(
        id,
        NEList.map (renameLetPattern m) pats,
        norm c (mergeEnv env m) body
      )
    | PT.EMatch(id, scrutinee, cases) ->
      let scrutinee = norm c env scrutinee
      let cases =
        cases
        |> List.map (fun case ->
          let m = bind c (matchPatternVars case.pat)
          let env = mergeEnv env m
          let normalized : PT.MatchCase =
            { pat = renameMatchPattern m case.pat
              whenCondition = Option.map (norm c env) case.whenCondition
              rhs = norm c env case.rhs }
          normalized)
      PT.EMatch(id, scrutinee, cases)

    // structural recursion (no new bindings): every child that is an Expr is normalized
    | PT.EString(id, segments) ->
      PT.EString(id, List.map (normStringSegment c env) segments)
    | PT.EIf(id, cond, thenExpr, elseExpr) ->
      PT.EIf(id, r cond, r thenExpr, Option.map r elseExpr)
    | PT.ERecordFieldAccess(id, expr, field) ->
      PT.ERecordFieldAccess(id, r expr, field)
    | PT.EApply(id, fn, typeArgs, args) ->
      PT.EApply(id, r fn, typeArgs, NEList.map r args)
    | PT.EList(id, exprs) -> PT.EList(id, List.map r exprs)
    | PT.ERecord(id, typeName, typeArgs, fields) ->
      PT.ERecord(id, typeName, typeArgs, List.map (fun (n, ex) -> (n, r ex)) fields)
    | PT.ERecordUpdate(id, record, updates) ->
      PT.ERecordUpdate(id, r record, NEList.map (fun (n, ex) -> (n, r ex)) updates)
    | PT.EEnum(id, typeName, typeArgs, caseName, fields) ->
      PT.EEnum(id, typeName, typeArgs, caseName, List.map r fields)
    | PT.ETuple(id, first, second, rest) ->
      PT.ETuple(id, r first, r second, List.map r rest)
    | PT.EInfix(id, op, left, right, implFn) ->
      PT.EInfix(id, op, r left, r right, implFn)
    | PT.EDict(id, pairs) -> PT.EDict(id, List.map (fun (k, ex) -> (k, r ex)) pairs)
    | PT.EUnwrap(id, operand) -> PT.EUnwrap(id, r operand)
    | PT.EStatement(id, first, next) -> PT.EStatement(id, r first, r next)
    | PT.EPipe(id, expr, pipes) ->
      PT.EPipe(id, r expr, List.map (normPipe c env) pipes)

    // leaves / no Expr children / no bound names: unchanged
    | PT.EBigInt _
    | PT.EInt64 _
    | PT.EInt64Suffixed _
    | PT.EUInt64 _
    | PT.EInt8 _
    | PT.EUInt8 _
    | PT.EInt16 _
    | PT.EUInt16 _
    | PT.EInt32 _
    | PT.EUInt32 _
    | PT.EInt128 _
    | PT.EUInt128 _
    | PT.EBool _
    | PT.EChar _
    | PT.EFloat64 _
    | PT.EFloat64Suffixed _
    | PT.EFloat32 _
    | PT.EDecimal _
    | PT.EUnit _
    | PT.EValue _
    | PT.EFnName _
    | PT.ESelf _
    | PT.EArg _ -> e

  and private normStringSegment
    (c : int ref)
    (env : Map<string, string>)
    (seg : PT.StringSegment)
    : PT.StringSegment =
    match seg with
    | PT.StringText _ -> seg
    | PT.StringInterpolation expr -> PT.StringInterpolation(norm c env expr)

  and private normPipe
    (c : int ref)
    (env : Map<string, string>)
    (p : PT.PipeExpr)
    : PT.PipeExpr =
    match p with
    // a pipe into a variable is a USE: normalize the name like EVariable
    | PT.EPipeVariable(id, name, args) ->
      PT.EPipeVariable(id, lookup env name, List.map (norm c env) args)
    | PT.EPipeLambda(id, pats, body) ->
      let m = bind c (pats |> NEList.toList |> List.collect letPatternVars)
      PT.EPipeLambda(
        id,
        NEList.map (renameLetPattern m) pats,
        norm c (mergeEnv env m) body
      )
    | PT.EPipeInfix(id, op, expr, implFn) ->
      PT.EPipeInfix(id, op, norm c env expr, implFn)
    | PT.EPipeFnCall(id, fnName, typeArgs, args, boundImpls) ->
      PT.EPipeFnCall(id, fnName, typeArgs, List.map (norm c env) args, boundImpls)
    | PT.EPipeEnum(id, typeName, caseName, fields) ->
      PT.EPipeEnum(id, typeName, caseName, List.map (norm c env) fields)


  // The entry points computeFnHash/computeValueHash use. Public so the normalization is testable.

  /// Alpha-normalize a standalone expression: its `let`/lambda/match binders become canonical.
  let normalizeExpr (e : PT.Expr) : PT.Expr = norm (ref 0) Map.empty e

  /// Every name a `let`, lambda or match case in <param e> binds.
  let rec boundNames (e : PT.Expr) : Set<string> =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    let lambdaVars pats = pats |> NEList.toList |> List.collect letPatternVars
    let own =
      match e with
      | PT.ELet(_, pat, _, _, _) -> letPatternVars pat
      | PT.ELambda(_, pats, _) -> lambdaVars pats
      | PT.EMatch(_, _, cases) ->
        cases |> List.collect (fun c -> matchPatternVars c.pat)
      | PT.EPipe(_, _, parts) ->
        parts
        |> List.collect (function
          | PT.EPipeLambda(_, pats, _) -> lambdaVars pats
          | _ -> [])
      | _ -> []

    LibExecution.ProgramTypesAst.subExprs e
    |> List.map boundNames
    |> Set.unionMany
    |> Set.union (Set.ofList own)

  /// Alpha-normalize a value: its body's binders become canonical.
  let normalizeValue
    (v : PT.PackageValue.PackageValue)
    : PT.PackageValue.PackageValue =
    { v with body = normalizeExpr v.body }

  /// Alpha-normalize a function: normalize the body's binders. Parameters need no handling -- a
  /// parameter reference is already positional and the name isn't hashed.
  let normalizeFn (f : PT.PackageFn.PackageFn) : PT.PackageFn.PackageFn =
    { f with body = normalizeExpr f.body }

  /// Alpha-normalize a test body exactly like other top-level expressions.
  let normalizeTest
    (test : PT.PackageTest.PackageTest)
    : PT.PackageTest.PackageTest =
    { test with body = normalizeExpr test.body }



  // =====================
  // Hash computation functions
  // =====================

  /// Hash a PackageType (skip id, description, deprecated)
  let computeTypeHash (mode : HashRefMode) (t : PT.PackageType.PackageType) : Hash =
    hashWithWriter (fun w -> Canonical.writeType mode w t)


  /// Hash a PackageFn (skip id, deprecated, param descriptions). Alpha-normalized first, so
  /// `fn add x y = x + y` and `fn add a b = a + b` hash identically. The doc comment IS included;
  /// see `Canonical`'s module doc for why.
  let computeFnHash (mode : HashRefMode) (fn : PT.PackageFn.PackageFn) : Hash =
    hashWithWriter (fun w -> Canonical.writeFn mode w (normalizeFn fn))


  /// Hash a PackageValue (skip id, description, deprecated)
  let computeValueHash
    (mode : HashRefMode)
    (v : PT.PackageValue.PackageValue)
    : Hash =
    hashWithWriter (fun w -> Canonical.writeValue mode w (normalizeValue v))

  let computeTraitHash (mode : HashRefMode) (t : PT.Trait.Trait) : Hash =
    hashWithWriter (fun w -> Canonical.writeTrait mode w t)

  let computeImplHash (mode : HashRefMode) (i : PT.TraitImpl.TraitImpl) : Hash =
    hashWithWriter (fun w -> Canonical.writeImpl mode w i)


  /// Hash a PackageTest. Names and prose are deliberately excluded so rename
  /// and documentation edits preserve an otherwise valid cached result.
  let computeTestHash
    (mode : HashRefMode)
    (test : PT.PackageTest.PackageTest)
    : Hash =
    hashWithWriter (fun w -> Canonical.writeTest mode w (normalizeTest test))


  /// Hash a PackageSecret: its key and kind, not its description.
  let computeSecretHash (secret : PT.PackageSecret.PackageSecret) : Hash =
    hashWithWriter (fun w -> Canonical.writeSecret w secret)


  /// The id of the `Add*` op that adds content <param hash> of kind <param tag> (0 fn, 1 type,
  /// 2 value, 3 trait, 4 impl, 5 test). Computable from the hash alone, which is what lets a branch bundle find the Add for a
  /// name it binds without decoding every op in the log.
  let contentOpHash (tag : byte) (Hash h : Hash) : Hash =
    hashWithWriter (fun w ->
      w.Write(tag)
      w.Write(h))

  /// Hash a PackageOp: its identity in the log.
  ///
  /// An `Add*` op is identified by the CONTENT it adds, not by its serialization. The serialized item
  /// carries the parser's node ids, which are ephemeral (`gid()`, minted per parse), so hashing the
  /// serialization gives the same fn a new op id on every parse: two reloads of an unchanged tree then
  /// agree on no Add op at all, every binary upgrade grows every store by the whole tree, and two
  /// machines authoring the same fn make two ops. The content hash already skips the ids (see
  /// `computeFnHash`), and after stabilization it is exactly what the item's `SetName` names.
  /// `scripts/testing/gates reload-is-reproducible` is the assertion.
  ///
  /// An item with no hash yet (pre-stabilization input) falls back to the serialization: giving every
  /// unstabilized op one id would dedup them against each other. Every other op kind is identified by
  /// its serialization, which for them carries no ephemeral ids.
  let computeOpHash (op : PT.PackageOp) : Hash =
    match op with
    | PT.PackageOp.AddFn f when f.hash <> Hash "" -> contentOpHash 0uy f.hash
    | PT.PackageOp.AddType t when t.hash <> Hash "" -> contentOpHash 1uy t.hash
    | PT.PackageOp.AddValue v when v.hash <> Hash "" -> contentOpHash 2uy v.hash
    | PT.PackageOp.AddTrait t when t.hash <> Hash "" -> contentOpHash 3uy t.hash
    | PT.PackageOp.AddTraitImpl i when i.hash <> Hash "" -> contentOpHash 4uy i.hash
    | PT.PackageOp.AddTest t when t.hash <> Hash "" -> contentOpHash 5uy t.hash
    | PT.PackageOp.AddSecret s when s.hash <> Hash "" -> contentOpHash 6uy s.hash
    | _ ->
      hashWithWriter (fun w ->
        LibSerialization.Binary.Serializers.PT.PackageOp.write w op)


  /// An op's row id in `package_ops`: its content hash, truncated to the 16 bytes a uuid column holds.
  ///
  /// The ONE definition: every path that mints or looks up an op id -- authoring, the fold, branch
  /// tagging -- must compute it identically, or the same op ends up with two ids.
  ///
  /// The truncation is what makes the id fit a uuid column, and the only place a collision could be
  /// introduced. Widening it means widening the column and every table that references an op id.
  let computeOpRowId (op : PT.PackageOp) : System.Guid =
    let (Hash h) = computeOpHash op
    System.Guid(System.Convert.FromHexString(h)[0..15])


  // =====================
  // Tarjan's SCC algorithm
  // =====================

  /// Where Tarjan's walk has got to: each step returns a new one.
  type private TarjanState<'id when 'id : comparison> =
    { nextIndex : int
      stack : List<'id>
      indices : Map<'id, int>
      lowlinks : Map<'id, int>
      onStack : Set<'id>
      result : List<NEList<'id>> }

  /// Find all strongly-connected components in a dependency graph.
  /// Returns list of SCCs, each an NEList of node IDs.
  let findSCCs
    (nodes : List<'id>)
    (edges : 'id -> List<'id>)
    : List<NEList<'id>> when 'id : equality and 'id : comparison =

    let nodeSet = Set.ofList nodes

    let lowerLowlink (v : 'id) (candidate : int) (st : TarjanState<'id>) =
      { st with
          lowlinks =
            Map.add v (min (Map.findUnsafe v st.lowlinks) candidate) st.lowlinks }

    // Pops the stack down to and including `v`: the SCC rooted at `v`.
    let rec popComponent
      (v : 'id)
      (stack : List<'id>)
      (onStack : Set<'id>)
      (scc : List<'id>)
      : List<'id> * Set<'id> * List<'id> =
      match stack with
      | w :: rest ->
        let onStack = Set.remove w onStack
        if w = v then
          (rest, onStack, w :: scc)
        else
          popComponent v rest onStack (w :: scc)
      | [] -> ([], onStack, scc)

    let rec strongConnect (st : TarjanState<'id>) (v : 'id) : TarjanState<'id> =
      System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
      let st =
        { st with
            indices = Map.add v st.nextIndex st.indices
            lowlinks = Map.add v st.nextIndex st.lowlinks
            nextIndex = st.nextIndex + 1
            stack = v :: st.stack
            onStack = Set.add v st.onStack }

      let st =
        edges v
        |> List.fold
          (fun st w ->
            if not (Set.contains w nodeSet) then
              st
            elif not (Map.containsKey w st.indices) then
              let st = strongConnect st w
              lowerLowlink v (Map.findUnsafe w st.lowlinks) st
            elif Set.contains w st.onStack then
              lowerLowlink v (Map.findUnsafe w st.indices) st
            else
              st)
          st

      if Map.findUnsafe v st.lowlinks = Map.findUnsafe v st.indices then
        let (stack, onStack, scc) = popComponent v st.stack st.onStack []
        let result =
          match scc with
          | head :: tail ->
            let scc : NEList<'id> = { head = head; tail = tail }
            scc :: st.result
          | [] -> st.result
        { st with stack = stack; onStack = onStack; result = result }
      else
        st

    let start : TarjanState<'id> =
      { nextIndex = 0
        stack = []
        indices = Map.empty
        lowlinks = Map.empty
        onStack = Set.empty
        result = [] }

    let final =
      nodes
      |> List.fold
        (fun st node ->
          if Map.containsKey node st.indices then st else strongConnect st node)
        start

    final.result |> List.rev


  // =====================
  // SCC batch hashing
  // =====================

  type private ItemInfo =
    | TypeItem of
      PT.PackageType.PackageType *
      string *
      Hash *
      Option<PT.ItemLocation>
    | FnItem of PT.PackageFn.PackageFn * string * Hash * Option<PT.ItemLocation>
    | ValueItem of
      PT.PackageValue.PackageValue *
      string *
      Hash *
      Option<PT.ItemLocation>
    | TraitItem of PT.Trait.Trait * string * Hash * Option<PT.ItemLocation>
    | ImplItem of PT.TraitImpl.TraitImpl * string * Hash * Option<PT.ItemLocation>

  let private getItemFQN (item : ItemInfo) : string =
    match item with
    | TypeItem(_, fqn, _, _) -> fqn
    | FnItem(_, fqn, _, _) -> fqn
    | ValueItem(_, fqn, _, _) -> fqn
    | TraitItem(_, fqn, _, _) -> fqn
    | ImplItem(_, fqn, _, _) -> fqn

  let private getItemOldHash (item : ItemInfo) : Hash =
    match item with
    | TypeItem(_, _, h, _) -> h
    | FnItem(_, _, h, _) -> h
    | ValueItem(_, _, h, _) -> h
    | TraitItem(_, _, h, _) -> h
    | ImplItem(_, _, h, _) -> h

  let private getItemLocation (item : ItemInfo) : Option<PT.ItemLocation> =
    match item with
    | TypeItem(_, _, _, loc) -> loc
    | FnItem(_, _, _, loc) -> loc
    | ValueItem(_, _, _, loc) -> loc
    | TraitItem(_, _, _, loc) -> loc
    | ImplItem(_, _, _, loc) -> loc

  let private computeItemHash (mode : HashRefMode) (item : ItemInfo) : Hash =
    match item with
    | TypeItem(t, _, _, _) -> computeTypeHash mode t
    | FnItem(fn, _, _, _) -> computeFnHash mode fn
    | ValueItem(v, _, _, _) -> computeValueHash mode v
    | TraitItem(t, _, _, _) -> computeTraitHash mode t
    | ImplItem(i, _, _, _) -> computeImplHash mode i

  let private serializeItemBytes
    (mode : Canonical.HashRefMode)
    (item : ItemInfo)
    : byte array =
    Common.Scratch.WithStream(fun ms w ->
      // Alpha-normalize fns/values so the batch (SCC) hash, like the single-item hash, ignores
      // bound-variable names. Types have no binders, so they pass through unchanged.
      match item with
      | TypeItem(t, _, _, _) -> Canonical.writeType mode w t
      | FnItem(fn, _, _, _) -> Canonical.writeFn mode w (normalizeFn fn)
      | ValueItem(v, _, _, _) -> Canonical.writeValue mode w (normalizeValue v)
      | TraitItem(t, _, _, _) -> Canonical.writeTrait mode w t
      | ImplItem(i, _, _, _) -> Canonical.writeImpl mode w i
      w.Flush()
      ms.ToArray())


  /// Given a set of package items (keyed by FQN) and their dependencies, compute hashes, handling SCCs
  /// via batch hashing with name-ref substitution.
  ///
  /// Keyed by FQN rather than Hash, because several items can share one Hash (e.g. type aliases with
  /// unresolved refs on first parse). Each item tuple is `(item, oldHash, location)`; location is `None`
  /// only for test fixtures, production callers (HashStabilization) always pass `Some`.
  ///
  /// `seed` injects out-of-batch substitutions, e.g. propagation passes
  /// `(sourceLocation -> newSourceHash)` and `(oldSourceHash -> newSourceHash)`. As each in-batch item is
  /// hashed the seed grows with its substitution, so subsequent SCCs see it via either lookup path.
  let computeHashesWithSCCs
    (seed : Canonical.Substitution)
    (types : Map<string, PT.PackageType.PackageType * Hash * Option<PT.ItemLocation>>)
    (fns : Map<string, PT.PackageFn.PackageFn * Hash * Option<PT.ItemLocation>>)
    (values :
      Map<string, PT.PackageValue.PackageValue * Hash * Option<PT.ItemLocation>>)
    (traits : Map<string, PT.Trait.Trait * Hash * Option<PT.ItemLocation>>)
    (impls : Map<string, PT.TraitImpl.TraitImpl * Hash * Option<PT.ItemLocation>>)
    (getDeps : string -> List<string>)
    : Map<string, Hash> =

    // Build unified item map (keyed by FQN)
    let items =
      Map.fold
        (fun acc fqn (t, oldHash, loc) ->
          Map.add fqn (TypeItem(t, fqn, oldHash, loc)) acc)
        Map.empty
        types
      |> Map.fold (fun acc fqn (fn, oldHash, loc) ->
        Map.add fqn (FnItem(fn, fqn, oldHash, loc)) acc)
      <| fns
      |> Map.fold (fun acc fqn (v, oldHash, loc) ->
        Map.add fqn (ValueItem(v, fqn, oldHash, loc)) acc)
      <| values
      |> Map.fold (fun acc fqn (t, oldHash, loc) ->
        Map.add fqn (TraitItem(t, fqn, oldHash, loc)) acc)
      <| traits
      |> Map.fold (fun acc fqn (i, oldHash, loc) ->
        Map.add fqn (ImplItem(i, fqn, oldHash, loc)) acc)
      <| impls

    let allIds = items |> Map.keys |> Seq.toList

    // Detect SCCs (operating on FQN strings as node IDs)
    let sccs = findSCCs allIds getDeps

    // Record an item's hash: in the FQN -> finalHash result map, and in both substitution maps
    // so later SCCs see the new hash via either lookup path.
    let record
      (struct (hashMap : Map<string, Hash>, subst : Canonical.Substitution))
      (fqn : string)
      (item : ItemInfo)
      (newHash : Hash)
      : struct (Map<string, Hash> * Canonical.Substitution) =
      let oldHash = getItemOldHash item
      let byHash' = Map.add oldHash newHash subst.byHash
      let byLocation' =
        match getItemLocation item with
        | Some loc -> Map.add loc newHash subst.byLocation
        | None -> subst.byLocation
      let subst : Canonical.Substitution =
        { byLocation = byLocation'; byHash = byHash' }
      struct (Map.add fqn newHash hashMap, subst)

    // The seed grows as each SCC is hashed; later SCCs see all prior new hashes.
    let hashScc
      (struct (_, subst) as acc : struct (Map<string, Hash> * Canonical.Substitution))
      (scc : NEList<string>)
      : struct (Map<string, Hash> * Canonical.Substitution) =
      let sccIds = scc.head :: scc.tail

      // A size-1 SCC without a self-loop is a true singleton: hash normally.
      // A size-1 SCC WITH a self-loop (e.g. recursive type Expr referencing itself)
      // must use SccNameRef mode, otherwise the hash depends on the previous
      // iteration's hash and never converges.
      let hasSelfLoop =
        List.length sccIds = 1 && getDeps scc.head |> List.contains scc.head

      if List.length sccIds = 1 && not hasSelfLoop then
        // Single-item SCC without self-reference: hash with finalized deps
        let fqn = scc.head
        let item = Map.findUnsafe fqn items

        let mode : Canonical.HashRefMode =
          { subst = subst; sccNames = Canonical.emptySccNames }

        record acc fqn item (computeItemHash mode item)
      else
        // Multi-item SCC: batch hash with FQN substitution + finalized deps.
        // Location-keyed cycle refs avoid same-hash collisions inside the SCC;
        // hash-keyed lookup remains only for null-location refs.
        let sccNameMap : Canonical.SccNames =
          sccIds
          |> List.fold
            (fun (names : Canonical.SccNames) fqn ->
              let item = Map.findUnsafe fqn items
              let byLocation =
                match getItemLocation item with
                | Some loc -> Map.add loc fqn names.byLocation
                | None -> names.byLocation
              let names : Canonical.SccNames =
                { byLocation = byLocation
                  byHash = Map.add (getItemOldHash item) fqn names.byHash }
              names)
            Canonical.emptySccNames

        let mode : Canonical.HashRefMode = { subst = subst; sccNames = sccNameMap }

        // Sort by FQN for determinism
        let sortedItems =
          sccIds
          |> List.map (fun fqn -> (fqn, Map.findUnsafe fqn items))
          |> List.sortBy (fun (_, item) -> getItemFQN item)

        // Concatenate canonical bytes of all items in the SCC
        let groupBytes =
          sortedItems
          |> List.map (fun (_, item) -> serializeItemBytes mode item)
          |> Array.concat

        let groupHash = SHA256.HashData(groupBytes) |> fromSHA256Bytes

        // Each item's hash = hash(groupHash + FQN)
        sortedItems
        |> List.fold
          (fun acc (fqn, item) ->
            let itemFQN = getItemFQN item
            let itemHash =
              hashWithWriter (fun w ->
                PTC.Hash.write w groupHash
                Common.String.write w itemFQN)
            record acc fqn item itemHash)
          acc

    let struct (hashMap, _) = sccs |> List.fold hashScc (struct (Map.empty, seed))
    hashMap
