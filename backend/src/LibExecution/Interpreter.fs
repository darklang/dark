/// Interprets Dark instructions resulting in (tasks of) Dvals
module LibExecution.Interpreter

open System.Threading
open System.Threading.Tasks

open Prelude
open RuntimeTypes
module RTE = RuntimeError
module VT = ValueType


/// The free type-vars of a function's signature -- its "implicit" type parameters -- computed once per
/// function rather than per call.
///
/// Used to shadow inherited TST bindings of the same name when entering the fn's frame. Without
/// shadowing, an outer fn's `'a := KTString` would leak into a nested fn's param of type `value: 'a` and
/// force the nested arg to be a String even when the nested fn's own `'a` was meant to be something else.
///
/// Safe to memoise: it's a pure function of the signature, and a signature can't change under a running
/// process, since package fns are content-addressed and builtins are compiled in. Most functions have no
/// free type-vars at all, and `Set.empty` is a singleton, so the usual answer costs nothing.
///
/// Keyed by name/hash rather than held on the fn record because `BuiltInFn` and `PackageFn` are defined
/// well below here and shared with code that has no interest in this.
module private FreeTVars =
  /// Keyed by name, and so relying on a builtin's *signature* being determined by its name whatever
  /// execution state built it. That holds: `Builtins.Http.Client.builtins` is the only builtin set
  /// taking a construction parameter, and its `Configuration` reaches only the bodies, never
  /// `parameters`, `returnType` or `typeParams`.
  ///
  /// Worth stating because the same shape, keyed the same way, was a real bug once: the wrapper cache
  /// held a resolved `BuiltInFn` and handed one execution state's HTTP configuration to another's
  /// callers. A name-keyed cache of anything the *body* decides is wrong; of what the signature
  /// decides, right.
  let private builtins =
    System.Collections.Concurrent.ConcurrentDictionary<FQFnName.Builtin, Set<string>>()

  let private packages =
    System.Collections.Concurrent.ConcurrentDictionary<Hash, Set<string>>()

  let rec private collect (acc : Set<string>) (tr : TypeReference) : Set<string> =
    match tr with
    | TVariable name -> Set.add name acc
    | TList inner
    | TStream inner -> collect acc inner
    | TDict(key, value) -> collect (collect acc key) value
    | TTuple(a, b, rest) ->
      let acc = collect acc a
      let acc = collect acc b
      rest |> List.fold collect acc
    | TCustomType(_, args) -> args |> List.fold collect acc
    | TFn(args, ret) ->
      let acc = NEList.toList args |> List.fold collect acc
      collect acc ret
    | _ -> acc

  /// Whether <param tr> mentions a type variable: `collect` without building the set, or a
  /// closure for the lists in it.
  let rec private mentions (tr : TypeReference) : bool =
    match tr with
    | TVariable _ -> true
    | TList inner
    | TStream inner -> mentions inner
    | TDict(key, value) -> mentions key || mentions value
    | TTuple(a, b, rest) -> mentions a || mentions b || mentionsAny rest
    | TCustomType(_, args) -> mentionsAny args
    | TFn(args, ret) -> mentions args.head || mentionsAny args.tail || mentions ret
    | _ -> false

  and private mentionsAny (trs : List<TypeReference>) : bool =
    match trs with
    | [] -> false
    | t :: rest -> mentions t || mentionsAny rest

  let rec private anyParamMentions (ps : List<BuiltInParam>) : bool =
    match ps with
    | [] -> false
    | p :: rest -> mentions p.typ || anyParamMentions rest

  /// Whether `ofBuiltin` would be non-empty, without its lookup. Most builtins have no type
  /// variables, and the walk over their signature is cheaper than hashing the name.
  let builtinHasAny (fn : BuiltInFn) : bool =
    anyParamMentions fn.parameters || mentions fn.returnType

  /// Whether a package fn's return type has a type variable in it.
  let returnHasAny (fn : PackageFn.PackageFn) : bool = mentions fn.returnType

  // `TryGetValue(key, &out)` rather than `match d.TryGetValue key with | true, v ->`. The tuple form
  // reads better but allocates a `Tuple<bool, 'v>` on every lookup, hit or miss -- measured at 35 bytes
  // a call, which on a per-call cache lookup is more than the thing being cached.
  let ofBuiltin (fn : BuiltInFn) : Set<string> =
    let mutable cached = Unchecked.defaultof<Set<string>>
    if builtins.TryGetValue(fn.name, &cached) then
      cached
    else
      let v =
        fn.parameters
        |> List.fold (fun acc (p : BuiltInParam) -> collect acc p.typ) Set.empty
        |> fun acc -> collect acc fn.returnType
      builtins[fn.name] <- v
      v

  /// Same idea for the frame's `ExecutionPoint`. It's two allocations -- the `FQFnName.Package` and the
  /// `Function` around it -- built identically on every call to the same function.
  let private packageEntryPoints =
    System.Collections.Concurrent.ConcurrentDictionary<Hash, ExecutionPoint>()

  let packageExecutionPoint (hash : Hash) : ExecutionPoint =
    let mutable cached = Unchecked.defaultof<ExecutionPoint>
    if packageEntryPoints.TryGetValue(hash, &cached) then
      cached
    else
      let v = Function(FQFnName.Package hash)
      packageEntryPoints[hash] <- v
      v

  /// The parameter list, as a list. `NEList.toList` conses the head onto the tail on every call, and
  /// a package fn's parameters can't change under a running process: it's content-addressed.
  let private packageParams =
    System.Collections.Concurrent.ConcurrentDictionary<Hash, List<PackageFn.Parameter>>()

  let paramsOfPackage (fn : PackageFn.PackageFn) : List<PackageFn.Parameter> =
    let mutable cached = Unchecked.defaultof<List<PackageFn.Parameter>>
    if packageParams.TryGetValue(fn.hash, &cached) then
      cached
    else
      let v = NEList.toList fn.parameters
      packageParams[fn.hash] <- v
      v

  let ofPackage (fn : PackageFn.PackageFn) : Set<string> =
    let mutable cached = Unchecked.defaultof<Set<string>>
    if packages.TryGetValue(fn.hash, &cached) then
      cached
    else
      let v =
        fn.parameters
        |> NEList.toList
        |> List.fold
          (fun acc (p : PackageFn.Parameter) -> collect acc p.typ)
          Set.empty
        |> fun acc -> collect acc fn.returnType
      packages[fn.hash] <- v
      v


/// Read a list of registers into their Dvals in a single pass.
///
/// Don't simplify this back to `regs |> NEList.toList |> List.map (fun r -> registers[r])`: that runs on
/// every Apply and allocates the intermediate list, the mapped result and a closure over `registers`.
/// Top-level rather than local so `registers` is a parameter and nothing is captured.
let rec private readRegs
  (registers : Registers)
  (regs : List<Register>)
  : List<Dval> =
  match regs with
  | [] -> []
  | r :: rest -> registers[r] :: readRegs registers rest

/// A call's arguments, without materialising them into a list.
///
/// Materialising costs a cons per argument per call, and the package path does not need it: its uses
/// are two lockstep walks and a copy into the callee's registers, all of which can read the caller's
/// register file directly.
///
/// The head is held separately from the tail rather than as one list, because the `Apply` instruction
/// carries its argument registers as an `NEList`, and `head :: tail` would be exactly the allocation
/// this exists to avoid.
///
/// `Prior` covers a receiver call's bound receiver (`a.add(b)` binds `a` first) without a second code
/// path: the walks consume already-applied arguments first, then the registers. Tracing, receiver
/// calls and the builtin ABI still want a real list, and `toList` builds one for them.
[<Struct>]
type private ArgSeq =
  {
    /// Arguments from earlier partial applications. Almost always empty.
    Prior : List<Dval>
    Regs : Registers
    /// The `NEList` head, until it has been consumed.
    Head : Register voption
    Tail : List<Register>
  }

module private ArgSeq =
  let inline ofNE (registers : Registers) (regs : NEList<Register>) : ArgSeq =
    { Prior = []; Regs = registers; Head = ValueSome regs.head; Tail = regs.tail }

  let inline withPrior (prior : List<Dval>) (a : ArgSeq) : ArgSeq =
    { a with Prior = prior }

  let inline count (a : ArgSeq) : int =
    List.length a.Prior + (if a.Head.IsSome then 1 else 0) + List.length a.Tail

  let inline isEmpty (a : ArgSeq) : bool =
    List.isEmpty a.Prior && a.Head.IsNone && List.isEmpty a.Tail

  /// The next argument and the rest. Allocation-free: structs all the way down.
  let inline uncons (a : ArgSeq) : struct (Dval * ArgSeq) voption =
    match a.Prior with
    | x :: rest -> ValueSome(struct (x, { a with Prior = rest }))
    | [] ->
      match a.Head with
      | ValueSome r -> ValueSome(struct (a.Regs[r], { a with Head = ValueNone }))
      | ValueNone ->
        match a.Tail with
        | r :: rest -> ValueSome(struct (a.Regs[r], { a with Tail = rest }))
        | [] -> ValueNone

  /// Only for the paths that genuinely need a list: tracing, receiver calls, and builtins.
  let toList (a : ArgSeq) : List<Dval> =
    let fromRegs =
      match a.Head with
      | ValueSome r -> a.Regs[r] :: readRegs a.Regs a.Tail
      | ValueNone -> readRegs a.Regs a.Tail
    match a.Prior with
    | [] -> fromRegs
    | prior -> prior @ fromRegs

  /// The arguments as an array, which is what a builtin takes, filled into the calling frame's
  /// scratch buffer for that arity. `count` is known up front, so there's no intermediate.
  /// See the note on `CallFrame.argBufs` for why a per-frame buffer needs no rent/return discipline.
  let toArrayFor (frame : CallFrame) (a : ArgSeq) : Dval[] =
    let n = count a
    if frame.argBufs.Length <= n then
      let grown : Dval[][] = Array.zeroCreate (n + 1)
      System.Array.Copy(frame.argBufs, grown, frame.argBufs.Length)
      frame.argBufs <- grown
    let arr =
      match frame.argBufs[n] with
      | null ->
        let fresh = Array.zeroCreate n
        frame.argBufs[n] <- fresh
        fresh
      | existing -> existing
    let mutable i = 0
    let mutable rest = a
    while i < n do
      match uncons rest with
      | ValueSome(struct (dv, tail)) ->
        Registers.set arr i dv
        rest <- tail
        i <- i + 1
      | ValueNone -> i <- n
    arr

  /// Copy positionally into a callee's register file, starting at 0.
  let rec private fillFrom (dest : Registers) (i : int) (a : ArgSeq) : unit =
    match uncons a with
    | ValueNone -> ()
    | ValueSome(struct (v, rest)) ->
      Registers.set dest i v
      fillFrom dest (i + 1) rest

  let fill (dest : Registers) (a : ArgSeq) : unit = fillFrom dest 0 a


/// True iff the ValueType has no Unknown anywhere in its tree.
/// Empty-literal lists like `[]` are typed `Known (KTList Unknown)`;
/// binding a TVariable to that kind of half-Unknown shape would lock
/// in an over-tight constraint that downstream callers (which pass
/// concretely-typed values) would fail. We only infer from
/// fully-known shapes for that reason.
let rec private isFullyKnown (vt : ValueType) : bool =
  match vt with
  | ValueType.Unknown -> false
  | ValueType.Known kt ->
    match kt with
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
    | KTDateTime
    | KTBytes
    | KTSecret -> true
    | KTList inner
    | KTStream inner -> isFullyKnown inner
    | KTDict(key, value) -> isFullyKnown key && isFullyKnown value
    | KTTuple(a, b, rest) ->
      isFullyKnown a && isFullyKnown b && List.forall isFullyKnown rest
    | KTCustomType(_, args) -> List.forall isFullyKnown args
    | KTFn(args, ret) ->
      NEList.toList args |> List.forall isFullyKnown && isFullyKnown ret


/// Walk a TypeReference and a ValueType in lockstep, collecting
/// `TVariable name -> VT` bindings. Used at function-call sites to
/// infer type-variable values from actual arguments — so a wrapper
/// of the shape `let f (x: List<'a>) : Stream<'a> = ...` works when
/// called as `f [1L; 2L]` without the caller passing explicit type
/// args. Inference is conservative:
///   - TVariable binds only when the corresponding ValueType is
///     fully Known (no Unknown anywhere). Half-Unknown shapes
///     (e.g. `Known (KTList Unknown)` from an empty literal `[]`)
///     would lock in an over-tight constraint for downstream calls.
///   - Pre-existing bindings in `acc` win — explicit type args from
///     the call site stay authoritative.
///   - On any shape mismatch (different head, mismatched arity), we
///     return `acc` unchanged and let typeCheckParams report the
///     real error.
/// Matches on `tr` and then on `vt`, rather than on the pair, and walks argument lists in lockstep
/// rather than zipping them. `Tuple<TypeReference, ValueType>` was the most-allocated type in the
/// interpreter's allocation-tick profile, and this function is where they came from: it runs per argument
/// per call and recurses through the type structure.
let rec private inferTVarsFromArg
  (acc : TypeSymbolTable)
  (tr : TypeReference)
  (vt : ValueType)
  : TypeSymbolTable =
  match tr with
  | TVariable name ->
    if isFullyKnown vt && not (TST.containsKey name acc) then
      TST.add name vt acc
    else
      acc

  | TList tr' ->
    match vt with
    | ValueType.Known(KTList vt') -> inferTVarsFromArg acc tr' vt'
    | _ -> acc
  | TStream tr' ->
    match vt with
    | ValueType.Known(KTStream vt') -> inferTVarsFromArg acc tr' vt'
    | _ -> acc
  | TDict(keyT, valueT) ->
    match vt with
    | ValueType.Known(KTDict(keyV, valueV)) ->
      inferTVarsFromArg (inferTVarsFromArg acc keyT keyV) valueT valueV
    | _ -> acc

  | TTuple(a, b, rest) ->
    match vt with
    | ValueType.Known(KTTuple(a', b', rest')) ->
      let acc = inferTVarsFromArg acc a a'
      let acc = inferTVarsFromArg acc b b'
      inferTVarsFromArgs acc rest rest'
    | _ -> acc

  | TCustomType({ resolved = Ok _ }, typeArgs) ->
    match vt with
    | ValueType.Known(KTCustomType(_, vtArgs)) ->
      inferTVarsFromArgs acc typeArgs vtArgs
    | _ -> acc

  | _ -> acc

/// Lockstep over matched-arity type argument lists. Arity mismatch returns `acc` untouched, as the
/// zip-based version did -- `typeCheckParams` reports the real error.
and private inferTVarsFromArgs
  (acc : TypeSymbolTable)
  (trs : List<TypeReference>)
  (vts : List<ValueType>)
  : TypeSymbolTable =
  if List.length trs <> List.length vts then
    acc
  else
    let rec go acc (trs : List<TypeReference>) (vts : List<ValueType>) =
      match trs with
      | [] -> acc
      | tr :: trRest ->
        match vts with
        | [] -> acc
        | vt :: vtRest -> go (inferTVarsFromArg acc tr vt) trRest vtRest
    go acc trs vts


/// As `inferTVarsFromArg`, against the argument itself rather than its ValueType.
///
/// `Dval.toValueType` on a container builds `Known(KTList t)` -- two allocations -- and inference's next
/// move is to take it apart again to get at `t`. Scalars are cached singletons and cost nothing, so only
/// the shapes that already carry their element type are worth special-casing. Binding a type variable
/// needs the whole ValueType, so that still falls through.
///
/// Same trick as `TypeChecker.unifyDval`, on the other walk over the same arguments.
let rec private inferTVarsFromDval
  (acc : TypeSymbolTable)
  (tr : TypeReference)
  (dv : Dval)
  : TypeSymbolTable =
  match tr with
  | TList tr' ->
    match dv with
    | DList(vt', _) -> inferTVarsFromArg acc tr' vt'
    | _ -> inferTVarsFromArg acc tr (Dval.toValueType dv)
  | TDict(keyT, valueT) ->
    match dv with
    | DDict(keyV, valueV, _) ->
      inferTVarsFromArg (inferTVarsFromArg acc keyT keyV) valueT valueV
    | _ -> inferTVarsFromArg acc tr (Dval.toValueType dv)
  | TCustomType({ resolved = Ok _ }, typeArgs) ->
    match dv with
    | DEnum(_, _, vtArgs, _, _)
    | DRecord(_, _, vtArgs, _) -> inferTVarsFromArgs acc typeArgs vtArgs
    | _ -> inferTVarsFromArg acc tr (Dval.toValueType dv)
  | TTuple(a, b, rest) ->
    match dv with
    | DTuple(a', b', rest') when List.length rest = List.length rest' ->
      let acc = inferTVarsFromDval (inferTVarsFromDval acc a a') b b'
      List.fold2 inferTVarsFromDval acc rest rest'
    | _ -> inferTVarsFromArg acc tr (Dval.toValueType dv)
  | _ -> inferTVarsFromArg acc tr (Dval.toValueType dv)


/// Whether matching `pat` against `dv` must wait for a read: one sits where the pattern looks
/// at a value, not where it binds a name. Shells are looked through.
let rec private letNeedsValue (pat : LetPattern) (dv : Dval) : bool =
  match pat with
  | LPVariable _
  | LPWildcard -> false
  | _ ->
    match dv with
    | DPromise p when not p.HasShell -> true
    | _ ->
      match pat, Pending.peek dv with
      | LPTuple(a, b, rest), DTuple(x, y, zs) ->
        letNeedsValue a x
        || letNeedsValue b y
        || (List.length rest = List.length zs && List.exists2 letNeedsValue rest zs)
      | _ -> false

/// `letNeedsValue`, for a match pattern. A shape that does not fit just fails to match.
let rec private matchNeedsValue (pat : MatchPattern) (dv : Dval) : bool =
  match pat with
  | MPVariable _ -> false
  | MPOr ps -> ps |> NEList.toList |> List.exists (fun p -> matchNeedsValue p dv)
  | MPAs(p, _) -> matchNeedsValue p dv
  | _ ->
    match dv with
    | DPromise p when not p.HasShell -> true
    | _ ->
      let rec pairs (ps : List<MatchPattern>) (vs : List<Dval>) =
        match ps, vs with
        | p :: pRest, v :: vRest -> matchNeedsValue p v || pairs pRest vRest
        | _ -> false
      match pat, Pending.peek dv with
      | MPList ps, DList(_, items) ->
        let rec pairsIn (ps : List<MatchPattern>) (vs : DvalList) =
          match ps with
          | [] -> false
          | p :: pRest ->
            match DvalList.uncons vs with
            | ValueSome(struct (v, vRest)) ->
              matchNeedsValue p v || pairsIn pRest vRest
            | ValueNone -> false
        pairsIn ps items
      | MPListCons(h, t), DList(vt, l) ->
        match DvalList.uncons l with
        | ValueSome(struct (x, rest)) ->
          matchNeedsValue h x || matchNeedsValue t (DList(vt, rest))
        | ValueNone -> false
      | MPTuple(a, b, rest), DTuple(x, y, zs) ->
        pairs (a :: b :: rest) (x :: y :: zs)
      | MPEnum(case, fields), DEnum(_, _, _, actual, fs) when case = actual ->
        pairs fields fs
      | MPRecord fields, DRecord(_, _, _, actual) ->
        fields
        |> List.exists (fun (name, p) ->
          let mutable v = Unchecked.defaultof<Dval>
          actual.TryGetValue(name, &v) && matchNeedsValue p v)
      | _ -> false


/// Bind a let pattern's variables into `registers`, returning whether it matched.
///
/// Assigns as it walks rather than collecting `(Register * Dval)` pairs to assign afterwards, which
/// cost a tuple and a cons per bound variable plus the returned pair. A let is not a match: a pattern
/// that fails is fatal, and the frame raises rather than carrying on, so the partial writes a failed
/// walk leaves behind are never read.
let rec private assignLetPattern
  (registers : Registers)
  (pat : LetPattern)
  (dv : Dval)
  : bool =
  match pat with
  | LPVariable(extractTo, _) ->
    Registers.set registers extractTo dv
    true
  | LPWildcard -> true
  | LPUnit ->
    match dv with
    | DUnit -> true
    | _ -> false
  | LPTuple(first, second, theRest) ->
    match Pending.peek dv with
    | DTuple(firstVal, secondVal, theRestVal) ->
      assignLetPattern registers first firstVal
      && assignLetPattern registers second secondVal
      && assignLetPatterns registers theRest theRestVal
    | _ -> false

and private assignLetPatterns
  (registers : Registers)
  (pats : List<LetPattern>)
  (dvs : List<Dval>)
  : bool =
  // Nested, not `match pats, dvs with`, which allocates the pair. Every tuple destructure reaches
  // here, including the pairs that make up nearly all of them: `assignLetPattern` handles the first
  // two elements itself and calls this with the rest, which for a pair is two empty lists -- so the
  // allocation happened on the way to answering `true` about nothing.
  match pats with
  | [] -> List.isEmpty dvs
  | pat :: patRest ->
    match dvs with
    | dv :: dvRest ->
      assignLetPattern registers pat dv && assignLetPatterns registers patRest dvRest
    | [] -> false


/// Try a match pattern against a value, appending any bindings it makes to `buf`.
///
/// Returns whether it matched. The bindings go in a caller-supplied buffer, reused for the life of
/// the VM, rather than a returned `List<Register * Dval>`: returning one costs a tuple and a cons
/// per bound variable on every pattern *tried*, not just on the one that matches.
///
/// The caller writes the registers only once the whole pattern has matched, so a pattern that fails
/// partway leaves the frame untouched. An or-pattern's failed alternative truncates the buffer back
/// to where that alternative started.
let rec private checkMatchPatternList
  (buf : ResizeArray<struct (Register * Dval)>)
  (pats : List<MatchPattern>)
  (items : List<Dval>)
  : bool =
  match pats with
  | [] -> List.isEmpty items
  | pat :: otherPats ->
    match items with
    | [] -> false
    | item :: otherItems ->
      checkAndExtractMatchPattern buf pat item
      && checkMatchPatternList buf otherPats otherItems

/// `checkMatchPatternList` over a Dark list's values, taken one at a time from the front.
and private checkMatchPatternItems
  (buf : ResizeArray<struct (Register * Dval)>)
  (pats : List<MatchPattern>)
  (items : DvalList)
  : bool =
  match pats with
  | [] -> DvalList.isEmpty items
  | pat :: otherPats ->
    match DvalList.uncons items with
    | ValueNone -> false
    | ValueSome(struct (item, otherItems)) ->
      checkAndExtractMatchPattern buf pat item
      && checkMatchPatternItems buf otherPats otherItems

/// Nested matches throughout, not `match pat, dv with`. The tuple form reads better and allocates the
/// pair on every pattern tried; this runs once per arm of every `match` a script evaluates.
and checkAndExtractMatchPattern
  (buf : ResizeArray<struct (Register * Dval)>)
  (pat : MatchPattern)
  (dv : Dval)
  : bool =
  match pat with
  | MPVariable reg ->
    buf.Add(struct (reg, dv))
    true
  | MPUnit ->
    match dv with
    | DUnit -> true
    | _ -> false
  | MPBool l ->
    match dv with
    | DBool r -> l = r
    | _ -> false
  | MPInt8 l ->
    match dv with
    | DInt8 r -> l = r
    | _ -> false
  | MPUInt8 l ->
    match dv with
    | DUInt8 r -> l = r
    | _ -> false
  | MPInt16 l ->
    match dv with
    | DInt16 r -> l = r
    | _ -> false
  | MPUInt16 l ->
    match dv with
    | DUInt16 r -> l = r
    | _ -> false
  | MPInt32 l ->
    match dv with
    | DInt32 r -> l = r
    | _ -> false
  | MPUInt32 l ->
    match dv with
    | DUInt32 r -> l = r
    | _ -> false
  | MPInt64 l ->
    match dv with
    | DInt64 r -> l = r
    | _ -> false
  | MPUInt64 l ->
    match dv with
    | DUInt64 r -> l = r
    | _ -> false
  | MPInt128 l ->
    match dv with
    | DInt128 r -> l = r
    | _ -> false
  | MPUInt128 l ->
    match dv with
    | DUInt128 r -> l = r
    | _ -> false
  | MPBigInt l ->
    match dv with
    | DBigInt r -> l = DarkBigInt.toBigInt r
    | _ -> false
  | MPFloat64 l ->
    match dv with
    | DFloat64 r -> l = r
    | _ -> false
  | MPFloat32 l ->
    match dv with
    | DFloat32 r -> l = r
    | _ -> false
  // decimal's `=` ignores scale, so `1.1m` matches 1.10m, the same answer as `==`
  | MPDecimal l ->
    match dv with
    | DDecimal r -> l = r
    | _ -> false
  | MPChar l ->
    match dv with
    | DChar r -> l = r
    | _ -> false
  | MPString l ->
    match dv with
    | DString r -> l = r
    | _ -> false

  // Structural patterns look through a shell; `matchNeedsValue` has checked it is enough.
  | MPList pats ->
    match Pending.peek dv with
    | DList(_, items) ->
      // Lengths first: a list pattern needs exactly as many values as it has patterns, and a
      // pattern is short where a list can be long.
      List.length pats = DvalList.length items
      && checkMatchPatternItems buf pats items
    | _ -> false

  | MPListCons(head, tail) ->
    match Pending.peek dv with
    | DList(vt, l) ->
      if DvalList.isEmpty l then
        false
      else
        // Only wrap the tail if the list itself is a promise; a plain list never contains
        // one. Wrapping checks every item in the tail, so doing it on every match made
        // walking a list with `x :: rest` quadratic.
        let tailList = DList(vt, DvalList.tail l)
        checkAndExtractMatchPattern buf head (DvalList.head l)
        && checkAndExtractMatchPattern
          buf
          tail
          (if Pending.isPromise dv then Pending.wrap tailList else tailList)
    | _ -> false

  | MPTuple(first, second, theRest) ->
    match Pending.peek dv with
    | DTuple(firstVal, secondVal, theRestVal) ->
      checkAndExtractMatchPattern buf first firstVal
      && checkAndExtractMatchPattern buf second secondVal
      && checkMatchPatternList buf theRest theRestVal
    | _ -> false

  | MPEnum(caseName, fields) ->
    match Pending.peek dv with
    | DEnum(_, _, _, caseNameActual, fieldsActual) when caseName = caseNameActual ->
      checkMatchPatternList buf fields fieldsActual
    | _ -> false

  // Only the fields the pattern names; a field the record lacks fails the match.
  | MPRecord fields ->
    match Pending.peek dv with
    | DRecord(_, _, _, actual) ->
      let rec all (fields : List<string * MatchPattern>) =
        match fields with
        | [] -> true
        | (name, pat) :: rest ->
          let mutable v = Unchecked.defaultof<Dval>
          actual.TryGetValue(name, &v)
          && checkAndExtractMatchPattern buf pat v
          && all rest
      all fields
    | _ -> false

  | MPOr patterns ->
    // A walk rather than `List.map |> List.tryFind |> Option.defaultValue`, which built a list of
    // outcomes, a closure for each stage and an option, to answer a question the first hit settles.
    // Each failed alternative rolls the buffer back to where it started.
    let rec firstMatch (ps : List<MatchPattern>) =
      match ps with
      | [] -> false
      | p :: rest ->
        let mark = buf.Count
        if checkAndExtractMatchPattern buf p dv then
          true
        else
          buf.RemoveRange(mark, buf.Count - mark)
          firstMatch rest
    firstMatch (NEList.toList patterns)

  | MPAs(pattern, reg) ->
    if checkAndExtractMatchPattern buf pattern dv then
      buf.Add(struct (reg, dv))
      true
    else
      false


/// `checkAndExtractMatchPattern` for an enum case with no fields or one named field (`None`,
/// `Some x`), written straight to the registers: 1 matched, 0 did not, -1 for anything else.
let private matchSimpleCase
  (registers : Dval array)
  (pat : MatchPattern)
  (dv : Dval)
  : int =
  match pat with
  | MPEnum(caseName, fieldPats) ->
    match dv with
    | DEnum(_, _, _, actualCase, fields) ->
      if not (System.String.Equals(caseName, actualCase)) then
        0
      else
        match fieldPats with
        | [] -> if List.isEmpty fields then 1 else 0
        | [ MPVariable reg ] ->
          match fields with
          | [ field ] ->
            Registers.set registers reg field
            1
          | _ -> 0
        | _ -> -1
    | _ -> -1
  | _ -> -1


/// Record bytes allocated in a synchronous region of the Apply path. `before` must come from a
/// `GC.GetAllocatedBytesForCurrentThread()` taken in the same synchronous stretch -- see the note on
/// `InterpreterStats.allocByStage` for why spanning an await would measure the wrong thing.
let inline private recordStage (vm : VMState) (stage : int) (before : int64) : unit =
  if vm.stats.enabled then
    let d = System.GC.GetAllocatedBytesForCurrentThread() - before
    vm.stats.countByStage[stage] <- vm.stats.countByStage[stage] + 1L
    if d > 0L then vm.stats.allocByStage[stage] <- vm.stats.allocByStage[stage] + d

/// Frame identity is internal to a VM: the callback checks (`isLive`) and `framePushTimestamps` key on it,
/// and the tracer's `storeFrameEntry` ignores the argument entirely. It never reaches storage or the wire.
///
/// "Internal to a VM" is the whole invariant: ids repeat across VMs, so anything keyed on one has to
/// live on the VM. `framePushTimestamps` used to sit on `InterpreterStats`, which every VM shares
/// when telemetry is off, so a pooled lambda VM's ids collided with its caller's and the per-fn
/// profile silently lost entries.
///
/// So it doesn't need to be random. `Guid.NewGuid()` draws from the cryptographic RNG, and a frame push
/// happens tens of thousands of times in a single command.
///
/// The counter lives on the VM, not in this module. A VM's interpreter loop is single-threaded so a
/// per-VM counter needs no synchronization, whereas a process-global `let mutable` does: tests run VMs in
/// parallel, and a non-atomic shared increment handed two frames the same id. Caught by
/// `Interpreter.Fns.Package.Recursion.addUpTo 30000`.
/// A frame with a register file of exactly this size, reused from the pool if one is free.
///
/// A frame and its registers are what pushing a call costs. Nothing holds either past the pop -- a
/// lambda copies the values it closes over, a receiver call copies its receiver, the tracer is
/// handed lists, and only a child, popped first, links to a frame -- so a popped frame
/// can be handed straight back out with every field overwritten.
///
/// The registers of a pooled frame are already cleared; `returnFrame` does it on the way in.
let inline private takeFrame
  (vm : VMState)
  (registerCount : int)
  (id : uuid)
  (parent : voption<struct (CallFrame * Register * int)>)
  (executionPoint : ExecutionPoint)
  // Permission context inherited or narrowed for this frame.
  (access : Permissions.Access)
  (instrData : InstrData)
  (expectedReturnType : TypeReference voption)
  (expectedLambdaReturn : LambdaReturnExpectation voption)
  (typeSymbolTable : TypeSymbolTable)
  /// What the caller worked out for the callee's bounds; `[]` for everything unbounded.
  (boundImpls :
    List<struct (string * FQTypeName.Package * string * FQFnName.Package)>)
  : CallFrame =
  let pool = vm.framePool
  let free = if registerCount < pool.Count then pool[registerCount] else null
  let depth =
    match parent with
    | ValueSome(struct (p, _, _)) -> p.depth + 1
    | ValueNone -> 0
  if not (isNull free) && free.Count > 0 then
    let f = free.Pop()
    f.id <- id
    f.depth <- depth
    f.parent <- parent
    f.executionPoint <- executionPoint
    f.access <- access
    f.instrData <- instrData
    f.expectedReturnType <- expectedReturnType
    f.expectedLambdaReturn <- expectedLambdaReturn
    f.programCounter <- 0
    f.typeSymbolTable <- typeSymbolTable
    f.continuation <- Unchecked.defaultof<_>
    f.finish <- Unchecked.defaultof<_>
    f.boundImpls <- boundImpls
    if f.appliedLambda.IsSome then f.appliedLambda <- ValueNone
    f
  else
    { id = id
      depth = depth
      parent = parent
      executionPoint = executionPoint
      access = access
      instrData = instrData
      expectedReturnType = expectedReturnType
      expectedLambdaReturn = expectedLambdaReturn
      programCounter = 0
      typeSymbolTable = typeSymbolTable
      boundImpls = boundImpls
      registers = Array.zeroCreate registerCount
      argBufs = Array.empty
      continuation = Unchecked.defaultof<_>
      finish = Unchecked.defaultof<_>
      requestAccess = Unchecked.defaultof<_>
      appliedLambda = ValueNone }

/// Hand a popped frame back. Registers are cleared here rather than at reuse, so a pooled frame that
/// never gets reused isn't holding a call's worth of Dvals alive.
let inline private returnFrame (vm : VMState) (frame : CallFrame) : unit =
  let count = frame.registers.Length
  // A loop for the usual few: storing nulls needs no write barrier, and the bulk clear's setup
  // costs more than that.
  if count <= 16 then
    let r = frame.registers
    for i in 0 .. count - 1 do
      r[i] <- Unchecked.defaultof<_>
  else
    System.Array.Clear(frame.registers, 0, count)
  frame.typeSymbolTable <- TST.empty
  frame.expectedLambdaReturn <- ValueNone
  frame.parent <- ValueNone
  if frame.appliedLambda.IsSome then frame.appliedLambda <- ValueNone
  let pool = vm.framePool
  while pool.Count <= count do
    pool.Add null
  let mutable free = pool[count]
  if isNull free then
    free <- Stack()
    pool[count] <- free
  free.Push frame

let inline private nextFrameId (vm : VMState) : uuid =
  vm.frameIdCounter <- vm.frameIdCounter + 1L
  let n = vm.frameIdCounter
  System.Guid(
    int (n &&& 0xFFFFFFFFL),
    int16 ((n >>> 32) &&& 0xFFFFL),
    0s,
    0uy,
    0uy,
    0uy,
    0uy,
    0uy,
    0uy,
    0uy,
    0uy
  )

/// The id the next frame pushed on `vm` would get: for frames a spread chunk recorded, renumbered
/// as if they had been pushed here (`Spread`).
let takeFrameId (vm : VMState) : uuid = nextFrameId vm

/// The `frameId` of a check that applies for the whole of its run rather than while one frame
/// lives: a check a spread chunk inherits (`checksInChunk`). No frame has it: pushed frames count
/// up from 1 and root frames are random.
let private wholeRun = System.Guid.Empty

/// Whether the frame <param id>, pushed at <param depth>, is still on the stack. One
/// lookup in `VMState.stackAt`, so the check costs the same however deep the stack is.
let private onStackAt (vm : VMState) (depth : int) (id : uuid) : bool =
  depth <= vm.currentFrame.depth
  && depth < vm.stackAt.Length
  && vm.stackAt[depth].id.Equals id

/// Whether the fn that set up this check is still running. Once it returns, its
/// types no longer apply, so a lambda kept and called later is not checked.
let inline private isLive (vm : VMState) (x : LambdaReturnExpectation) : bool =
  x.runId = vm.runId
  && (x.frameId.Equals wholeRun || onStackAt vm x.frameDepth x.frameId)

/// Drops the checks whose fn has already returned, and gives back the rest.
let rec private liveExpectation
  (vm : VMState)
  (e : LambdaReturnExpectation voption)
  : LambdaReturnExpectation voption =
  match e with
  | ValueSome x -> if isLive vm x then e else liveExpectation vm x.outer
  | ValueNone -> ValueNone

/// Whether the lambda is already being checked for this same fn and parameter. This
/// happens when a fn calls itself and passes its callback along. Without it, each
/// level would add another copy of the same check.
let private alreadyExpects
  (vm : VMState)
  (fnName : FQFnName.FQFnName)
  (paramIndex : int)
  (e : LambdaReturnExpectation voption)
  : bool =
  let mutable link = e
  let mutable found = false
  while not found && link.IsSome do
    let x = link.Value
    found <- x.paramIndex = paramIndex && x.fnName = fnName && isLive vm x
    link <- x.outer
  found

/// The checks <param l> is under here (`expectLambdaReturns`), innermost first.
let private liveChecks
  (vm : VMState)
  (l : ApplicableLambda)
  : List<LambdaReturnExpectation> =
  let mutable link = l.expectedReturn
  let mutable live = []
  while link.IsSome do
    let x = link.Value
    if isLive vm x then live <- x :: live
    link <- x.outer
  List.rev live

/// The lambdas <param l> captured, in register order. A wrapper like `Dict.map`'s
/// `fun((k, v)) -> (k, fn(k, v))` holds the callback whose checks apply when it calls it.
let private capturedLambdas (l : ApplicableLambda) : List<ApplicableLambda> =
  l.closedRegisters
  |> Array.toList
  |> List.choose (fun (struct (_, dv)) ->
    match dv with
    | DApplicable(AppLambda inner) -> Some inner
    | _ -> None)

/// The checks `app` is under here, for a spread chunk that applies it on a VM of its own
/// (`Spread`): its own, innermost first, then those of the lambdas it captured, depth first. A
/// check belongs to the frame of the fn that set it up, on this VM, so in a chunk it would not
/// apply, and a result of the wrong type would get through the chunk to fail later as something
/// else. The chunk takes copies (`checksInChunk`).
let checksForChunk
  (vm : VMState)
  (app : Applicable)
  : List<LambdaReturnExpectation> =
  let rec checksOf (l : ApplicableLambda) =
    liveChecks vm l @ List.collect checksOf (capturedLambdas l)
  match app with
  | AppNamedFn _ -> []
  | AppLambda l -> checksOf l

/// `app`, and the lambdas it captured, under copies of their `checksForChunk` that apply for the
/// whole of run `runId`, the chunk's own VM, and the copies, in the order of `checksForChunk`.
/// Copies, so each chunk learns into its own (`typeSymbolTable`), and what it learned is read
/// once it has finished (`learnFromChunk`).
let checksInChunk
  (vm : VMState)
  (runId : int64)
  (app : Applicable)
  : struct (Applicable * List<LambdaReturnExpectation>) =
  let rec copiesOf (e : LambdaReturnExpectation voption) =
    match e with
    | ValueSome x -> x :: copiesOf x.outer
    | ValueNone -> []
  let rec inChunk
    (l : ApplicableLambda)
    : ApplicableLambda * List<LambdaReturnExpectation> =
    let own = liveChecks vm l
    let chain =
      List.foldBack
        (fun (x : LambdaReturnExpectation) outer ->
          ValueSome { x with runId = runId; frameId = wholeRun; outer = outer })
        own
        ValueNone
    let (registers, inner) =
      l.closedRegisters
      |> Array.mapFold
        (fun soFar (struct (r, dv) as captured) ->
          match dv with
          | DApplicable(AppLambda captured') ->
            match inChunk captured' with
            | (_, []) -> (captured, soFar)
            | (copy, copies) ->
              (struct (r, DApplicable(AppLambda copy)), soFar @ copies)
          | _ -> (captured, soFar))
        []
    let copies = copiesOf chain @ inner
    if List.isEmpty copies then
      (l, [])
    else
      ({ l with
          expectedReturn = if List.isEmpty own then l.expectedReturn else chain
          closedRegisters = registers },
       copies)
  match app with
  | AppLambda l ->
    let (copy, copies) = inChunk l
    struct (AppLambda copy, copies)
  | AppNamedFn _ -> struct (app, [])

/// What one chunk's copy of a check learned (`learned`, from `atSpawn`), on top of what the
/// chunks before it taught the check (`sofar`). `ValueNone` when it learned something else for
/// a type they had already settled: serially, an element of this chunk would have been checked
/// against theirs.
let private learnedOnTop
  (atSpawn : TypeSymbolTable)
  (sofar : TypeSymbolTable)
  (learned : TypeSymbolTable)
  : TypeSymbolTable voption =
  learned.ToList()
  |> List.fold
    (fun (acc : TypeSymbolTable voption) (name, vt) ->
      match acc with
      | ValueNone -> ValueNone
      | ValueSome acc ->
        let before = TST.tryFind name atSpawn
        if before = ValueSome vt then
          ValueSome acc
        else
          match TST.tryFind name acc with
          | ValueSome known when known = vt -> ValueSome acc
          | known when known = before -> ValueSome(TST.add name vt acc)
          | _ -> ValueNone)
    (ValueSome sofar)

/// After a chunk finished, in input order: take what its copies of `checks` learned
/// (`checksInChunk`) into `checks`, as its elements would have taught them serially, so the next
/// chunk, a serial rest, and any later call under the same checks see what serially they would.
/// `atSpawn` is what each check knew when the chunks started.
///
/// A check learns a type from the first result that settles it, and a chunk starts from what
/// the check knew at the spread, not from what the chunks before it taught it. So a chunk that
/// settled a type differently from those before it passed where serially an element of it
/// raises. Then nothing is taken, the answer is `false`, and the chunk runs again here, from
/// its first element, under exactly what serially it would have been checked against.
let learnFromChunk
  (atSpawn : List<TypeSymbolTable>)
  (checks : List<LambdaReturnExpectation>)
  (copies : List<LambdaReturnExpectation>)
  : bool =
  match copies with
  | [] -> true
  | _ ->
    let merged =
      List.map3
        (fun t0 (x : LambdaReturnExpectation) (c : LambdaReturnExpectation) ->
          learnedOnTop t0 x.typeSymbolTable c.typeSymbolTable)
        atSpawn
        checks
        copies
    if merged |> List.forall (fun m -> m.IsSome) then
      List.iter2
        (fun (x : LambdaReturnExpectation) (m : TypeSymbolTable voption) ->
          x.typeSymbolTable <- m.Value)
        checks
        merged
      true
    else
      false

/// When a lambda is passed to a fn, remember what that fn says the lambda should
/// return, so we can check the lambda's result each time it is called.
///
/// For example, `List.filter` says its callback returns `Bool`, so a lambda passed
/// to it that returns `2L` raises an error naming `List.filter`.
///
/// A lambda passed through several fns keeps a check for each one (`outer`). The
/// checks last until `frameId` returns. A return type like `'b` that isn't known yet
/// would accept anything, so we skip it.
let private expectLambdaReturns
  (vm : VMState)
  (fnName : FQFnName.FQFnName)
  (fnParams : (struct (int * string * TypeReference))[])
  (args : Dval[])
  (tst : TypeSymbolTable)
  (frameId : uuid)
  (frameDepth : int)
  : unit =
  // A callback that takes too many arguments needs no check here: in
  // `List.filter(xs, fun x y -> true)`, filter passes one argument and the call
  // raises TooFewArgsForLambda.
  for k in 0 .. fnParams.Length - 1 do
    let struct (i, name, ret) = fnParams[k]
    let unbound =
      match ret with
      | TVariable v -> not (TST.containsKey v tst)
      | _ -> false
    if not unbound && i < args.Length then
      match args[i] with
      | DApplicable(AppLambda l) when
        not (alreadyExpects vm fnName i l.expectedReturn)
        ->
        let e : LambdaReturnExpectation =
          { fnName = fnName
            paramIndex = i
            paramName = name
            returnType = ret
            typeSymbolTable = tst
            runId = vm.runId
            frameId = frameId
            frameDepth = frameDepth
            outer = liveExpectation vm l.expectedReturn }
        args[i] <- DApplicable(AppLambda { l with expectedReturn = ValueSome e })
      | _ -> ()

/// Whether a builtin takes a callback.
let rec private hasFnParam (ps : List<BuiltInParam>) : bool =
  match ps with
  | [] -> false
  | p :: rest ->
    match p.typ with
    | TFn _ -> true
    | _ -> hasFnParam rest

/// `Map.remove` rebuilds nodes along the search path even when the key isn't there.
///
/// The type symbol table averages 1.23 entries (measured), and the names stripped from it are a function's
/// own type variables, which are usually *not* bound by the caller -- so most of these removes were
/// allocating a new tree to produce the same contents. `Map.containsKey` is a lookup and allocates nothing.
let inline private removeIfPresent
  (name : string)
  (m : TypeSymbolTable)
  : TypeSymbolTable =
  TST.removeIfPresent name m


/// Infer type-variable bindings from a builtin's arguments, walking parameters and arguments in
/// lockstep.
///
/// Top-level and taking the arguments as a parameter, not a local closing over them. As a local it
/// captured the argument array, which F# cannot lambda-lift, so it allocated a closure on every
/// builtin call -- enough to dominate the profile, and it appeared the moment this stopped taking
/// the arguments as an argument.
let rec private inferBiParams
  (acc : TypeSymbolTable)
  (ps : List<BuiltInParam>)
  (args : Dval[])
  (idx : int)
  : TypeSymbolTable =
  match ps with
  | [] -> acc
  | p :: pRest ->
    if idx >= args.Length then
      acc
    else
      inferBiParams (inferTVarsFromDval acc p.typ args[idx]) pRest args (idx + 1)


/// Check as many arguments as can be answered without awaiting, returning where it stopped.
///
/// `TypeChecker.tryUnify` answers the ordinary cases outright, so this walks the parameter and
/// argument lists together for as long as that keeps working, and hands the remainder to the
/// computation-expression version. Getting all the way through, which is the usual case, allocates
/// nothing: top-level so nothing is captured, and a struct tuple so the return isn't an allocation.
let rec private checkBiParams
  (types : Types)
  (i : int)
  (ps : List<BuiltInParam>)
  (args : Dval[])
  (argIdx : int)
  (tst : TypeSymbolTable)
  : struct (int * List<BuiltInParam> * int * TypeSymbolTable) =
  match ps with
  | [] -> struct (i, ps, argIdx, tst)
  | p :: pRest ->
    if argIdx >= args.Length then
      struct (i, ps, argIdx, tst)
    elif TypeChecker.argFitsWithNothingToBind tst p.typ args[argIdx] then
      checkBiParams types (i + 1) pRest args (argIdx + 1) tst
    else
      match TypeChecker.tryUnifyWithAliases types tst p.typ args[argIdx] with
      | ValueSome updatedTst ->
        checkBiParams types (i + 1) pRest args (argIdx + 1) updatedTst
      | ValueNone -> struct (i, ps, argIdx, tst)

/// As [checkBiParams], for package fns.
let rec private checkPkgParams
  (types : Types)
  (i : int)
  (ps : List<PackageFn.Parameter>)
  (args : ArgSeq)
  (tst : TypeSymbolTable)
  : struct (int * List<PackageFn.Parameter> * ArgSeq * TypeSymbolTable) =
  match ps with
  | [] -> struct (i, ps, args, tst)
  | p :: pRest ->
    match ArgSeq.uncons args with
    | ValueNone -> struct (i, ps, args, tst)
    | ValueSome(struct (a, aRest)) ->
      // The common case by its case alone: no unify, and nothing to bind.
      if TypeChecker.argFitsWithNothingToBind tst p.typ a then
        checkPkgParams types (i + 1) pRest aRest tst
      else
        match TypeChecker.tryUnifyWithAliases types tst p.typ a with
        | ValueSome updatedTst -> checkPkgParams types (i + 1) pRest aRest updatedTst
        | ValueNone -> struct (i, ps, args, tst)


/// The values in <param regs>, in order. A top-level function rather than `List.map` with a
/// lambda, which allocates a closure over the register file on every enum construction.
let rec private valuesOfRegisters
  (registers : Dval array)
  (regs : List<Register>)
  : List<Dval> =
  match regs with
  | [] -> []
  | reg :: rest -> registers[reg] :: valuesOfRegisters registers rest


/// A record's fields from its registers, in source order, as `DvalCreator.record` and
/// `recordUpdate` take them.
let private recordFieldsOfRegisters
  (registers : Dval array)
  (fields : List<string * Register>)
  : (struct (string * Dval))[] =
  let entries = Array.zeroCreate (List.length fields)
  let mutable i = 0
  for (name, reg) in fields do
    entries[i] <- struct (name, registers[reg])
    i <- i + 1
  entries

/// What a lambda closes over: each child register paired with the value now in its parent
/// register. Filled in place rather than with `List.map` and a lambda, which allocates a closure
/// over the register file, and a pair and a list cell per capture, on every lambda the program
/// creates.
let rec private fillCaptured
  (registers : Dval array)
  (captured : (struct (Register * Dval))[])
  (i : int)
  (regs : List<Register * Register>)
  : unit =
  match regs with
  | [] -> ()
  | (parentReg, childReg) :: rest ->
    captured[i] <- struct (childReg, registers[parentReg])
    fillCaptured registers captured (i + 1) rest

let private closedOver
  (registers : Dval array)
  (regs : List<Register * Register>)
  : (struct (Register * Dval))[] =
  match regs with
  | [] -> Array.empty
  | _ ->
    // A top-level helper rather than a local `rec`: a local one closes over these two and is
    // itself an allocation per lambda.
    let captured = Array.zeroCreate (List.length regs)
    fillCaptured registers captured 0 regs
    captured


let inline private allocNow (vm : VMState) : int64 =
  if vm.stats.enabled then System.GC.GetAllocatedBytesForCurrentThread() else 0L


let private assignRegisters
  (r : Dval array)
  (assignments : (struct (Register * Dval))[])
  : unit =
  for i in 0 .. assignments.Length - 1 do
    let struct (reg, value) = assignments[i]
    Registers.set r reg value

/// A read landed badly: raise its failure at the force point, the read and its call site
/// below the stack. For a container, the read inside it that failed.
let private raiseReadFailure (vm : VMState) (p : Promise) (t : Task<Dval>) : 'a =
  match Pending.readFailure p t with
  | Pending.ReadFailed(read, failure) ->
    vm.nestedCallStack <- [ read.Site; Function read.Fn ]
    match failure with
    | RuntimeErrorException(rte) -> raiseRTE rte
    | ex -> raise ex
  | ex -> raise ex

/// A frame's arguments as a view records them: a landed read as its value. One in flight
/// stays a promise, which the view renders once it lands.
let private landedForTrace (args : List<Dval>) : List<Dval> =
  if List.exists Pending.isPromise args then
    List.map Pending.settled args
  else
    args

/// Bind one of a lambda's parameters to its argument.
let inline private bindLambdaParam
  (r : Dval array)
  (pat : LetPattern)
  (arg : Dval)
  : unit =
  // One name bound to one register is the overwhelmingly common shape, so it skips the walk.
  match pat with
  | LPVariable(extractTo, _) -> Registers.set r extractTo arg
  | _ ->
    let arg =
      match arg with
      // Every path pushing a lambda frame parks on these first (`argForcingFor`,
      // `landThenRequest`); one here is a path that skipped it.
      | DPromise _ when letNeedsValue pat arg ->
        Exception.raiseInternal
          "a lambda's pattern was handed a read in flight that nothing waited for"
          []
      | _ -> arg
    if not (assignLetPattern r pat arg) then
      RTE.Let(RTE.Lets.PatternDoesNotMatch(arg, pat)) |> raiseRTE

/// Bind a lambda's parameters to its arguments, in lockstep.
///
/// The `List.zip |> List.iter` this replaces built a pair per parameter and two closures per call.
let rec private bindLambdaParams
  (vm : VMState)
  (r : Dval array)
  (pats : List<LetPattern>)
  (args : ArgSeq)
  : unit =
  match pats with
  | [] -> ()
  | pat :: patRest ->
    match ArgSeq.uncons args with
    | ValueNone -> ()
    | ValueSome(struct (arg, argRest)) ->
      bindLambdaParam r pat arg
      bindLambdaParams vm r patRest argRest

/// `bindLambdaParams`, from <param args> starting at <param i>.
let rec private bindLambdaParamsFrom
  (vm : VMState)
  (r : Dval array)
  (pats : List<LetPattern>)
  (args : Dval[])
  (i : int)
  : unit =
  match pats with
  | pat :: patRest when i < args.Length ->
    bindLambdaParam r pat args[i]
    bindLambdaParamsFrom vm r patRest args (i + 1)
  | _ -> ()


/// Whether a lambda's pattern must wait for any of `args` (`letNeedsValue`).
let rec private lambdaArgsNeedWait (pats : List<LetPattern>) (args : List<Dval>) =
  match pats, args with
  | pat :: patRest, arg :: argRest ->
    letNeedsValue pat arg || lambdaArgsNeedWait patRest argRest
  | _ -> false


/// The parts of an `Apply` that the call paths below all need.
///
/// Bundled so their call sites aren't a column of eight positional arguments, twice. A struct record, so
/// passing it around costs nothing; each function unpacks what it uses at the top rather than reading
/// through `ctx.` everywhere.
[<Struct>]
type private ApplyContext =
  {
    applicable : ApplicableNamedFn
    typeArgs : List<TypeReference>
    args : ArgSeq
    tst : TypeSymbolTable
    /// The access this call runs under: the applying frame's, narrowed by the
    /// applicable's capture. Computed once in `applyInstruction`.
    access : Permissions.Access
    /// Register in the calling frame that the result goes in.
    putResultIn : Register
    /// Where to resume the calling frame once this call returns.
    returnPc : int
    /// The call is the calling frame's own fn, in tail position, with nothing watching frames
    /// (`runsInPlace`): it runs in the calling frame rather than a new one. Only an
    /// `Apply` of a package fn sets it.
    inPlace : bool
  }


/// Explicit type args, resolved against the OUTER symbol table so the wrapper-pass-through pattern works:
/// a wrapper body calling `Builtin.x<'a>` needs `'a` resolved against the wrapper's table, not the
/// post-shadow one.
let private resolveTypeArgs
  (exeState : ExecutionState)
  (name : FQFnName.FQFnName)
  (typeParamCount : int)
  (ctx : ApplyContext)
  : List<ValueType> =
  match ctx.typeArgs with
  | [] -> []
  | typeArgs ->
    // Separate lets, not `let a, b = (x, y)`: the tuple form allocates.
    let typeArgCount = List.length typeArgs
    if typeArgCount <> typeParamCount then
      RTE.Applications.WrongNumberOfTypeArgsForFn(name, typeParamCount, typeArgCount)
      |> RTE.Apply
      |> raiseRTE
    TypeReference.toVTs exeState.types ctx.tst typeArgs



/// The classic rule: an effectful call (`ord >= 0`) is recorded when effects are traced.
let inline private recordsCall (tracing : Tracing.Tracing) (ord : int64) : bool =
  ord >= 0L && tracing.traceEffects


/// Builtins that WAIT on work done elsewhere. Their parameter is a process handle, whose type
/// this module cannot resolve, so they are named. One missing from here is intercepted, which
/// stops a preview visibly rather than letting anything perform.
let private awaitsElsewhere : Set<string> =
  set [ "execAwait"; "execAwaitWithin"; "execSelect" ]

/// The awaits whose answer is a race: whether the wait ran out, and which process finished
/// first. Those are logged, so a replay comes out of the race the way the run did.
let private races : Set<string> = set [ "execAwaitWithin"; "execSelect" ]

/// Whether this builtin's call is logged, and so intercepted on a resume or a preview.
///
/// A builtin that declares an effect always is. One that is `Impure` with no declared effect is
/// too: that is a real state (a host fact, a terminal probe, a stream pull) whose answer the run
/// saw once and a look at it must not ask for again.
///
/// Unless it only ORCHESTRATES. Applying a callable or awaiting a process performs nothing itself,
/// and the callee's own calls are logged, so interception there would serve `List.map`'s result
/// instead of running the lambda (losing every per-iteration value) or stop a preview at an await.
/// An orchestrator that declares an effect of its own is still intercepted, and so is a race.
let private isLogged (fn : BuiltInFn) : bool =
  if Effects.performsAny fn.callEffects then
    true
  else
    fn.previewable = Impure
    && (Set.contains fn.name.name races
        || not (
          Set.contains fn.name.name awaitsElsewhere
          || List.exists (fun (p : BuiltInParam) -> p.typ.isFn ()) fn.parameters
        ))


/// The builtin behind `Stdlib.__whenReady`: a function applied to a value once it is one, in a
/// process that may only compute (`Spread.whenLanded`). Given a read in flight, its call is a read
/// too (`callReadsOnly`), so it is not waited for where it is made.
let whenReadyBuiltin : string = "runtimeWhenReady"

/// The builtins some of whose calls are reads, decided by their arguments (`callReadsOnly`).
let private readsByArgs (fn : BuiltInFn) : bool =
  Effects.readsByMethod fn.name.name || fn.name.name = whenReadyBuiltin

/// Whether this call is a read (`docs/processes.md`, "Reads are concurrent"): every call of a
/// builtin whose effects are all reads, a call of the HTTP client's buffered builtin that is a
/// GET or HEAD with no body (`Effects.readsByMethod`), or a `whenReady` over a read in flight.
/// Its arguments are read here because `Effects` sits below the runtime's values.
///
/// Decided by the shape of the arguments alone, never by whether a read has landed yet: the
/// answer is asked again after the body's first wait, and has to be the same then.
let private callReadsOnly (fn : BuiltInFn) (args : Dval[]) : bool =
  Effects.readsOnly fn.callEffects
  || (readsByArgs fn
      && args.Length = List.length fn.parameters
      && (if fn.name.name = whenReadyBuiltin then
            match args[0] with
            | DPromise _ -> true
            | _ -> false
          else
            // A hop that is a GET or HEAD with no body.
            match args[0] with
            | DRecord(_, _, _, fields) ->
              (match RecordFields.tryFind "method" fields with
               | Some(DString method) when Effects.isReadMethod method ->
                 (match RecordFields.tryFind "body" fields with
                  | Some(DBytes(Ephemeral e)) -> e.count = 0
                  | Some(DBytes(Persistent(_, length))) -> length = 0L
                  | _ -> false)
               | _ -> false)
            | _ -> false))

/// A read of the package store and nothing else. A spread chunk may make it: the spread checks
/// that the store did not change under its chunks (`Spread`), so a chunk reads what a serial run
/// would. Files, the environment and HTTP have no such check, so their reads stay refused.
let readsStoreOnly (fn : BuiltInFn) : bool =
  Set.contains Effects.Effect.PackageRead fn.callEffects
  && Set.forall
    (fun e -> e = Effects.Effect.PackageRead || e = Effects.Effect.Raise)
    fn.callEffects

/// Logged calls whose answer is fixed for the life of the process, so a chunk may make them
/// whenever it likes: the host's builtin tables, and a sort that may apply a person's `Compare`
/// (whose own calls are refused or allowed on their own).
let private fixedForProcess : Set<string> =
  set [ "getBuiltinFn"; "getAllBuiltinFns"; "getAllBuiltinValues"; "listSort" ]

/// `Impure`, but they change nothing and answer a test the same in the runner's process as in a
/// worker: the name readers (a rename changes their answer) and the parser.
let private sameInRunner : Set<string> =
  set [ "toRepr"; "inspectImpl"; "pmLocations"; "parse" ]

/// What a spread chunk may not call (`ExecutionState.computeOnly`), and so what makes a callable
/// impure for a list op deciding whether to spread it: anything that takes an effect ordinal but a
/// store read, and the three awaits. Those are not logged but are order-sensitive all the same:
/// an answer is TAKEN once its row has gone (`Scheduler.TakeResult`), so two elements awaiting
/// one handle would swap which of them finds it gone.
///
/// One rule for both the refusal and the prediction (`Spread`, `LibDB.PackagePermissions.purity`),
/// so the two cannot disagree. Not `callEffects`: that is about permission, this is about order.
let spreadRefuses (fn : BuiltInFn) : bool =
  (isLogged fn && not (readsStoreOnly fn))
  || Set.contains fn.name.name awaitsElsewhere

/// Whether a process that may only compute refuses this call. A store read is made only in a
/// chunk that can check the store, and only when the policy already allows it: a chunk asks
/// nothing and records no denial, so the serial run does that, once.
let private refusedComputing
  (exeState : ExecutionState)
  (vm : VMState)
  (fn : BuiltInFn)
  (args : Dval[])
  : bool =
  match exeState.computeOnly with
  | ComputeOnly.No -> false
  | ComputeOnly.Yes -> spreadRefuses fn || readsStoreOnly fn
  | ComputeOnly.AndReadsInFlight ->
    (spreadRefuses fn || readsStoreOnly fn)
    && not (readsByArgs fn && callReadsOnly fn args)
  | ComputeOnly.WithStoreReads snapshot ->
    (spreadRefuses fn && not (Set.contains fn.name.name fixedForProcess))
    || (readsStoreOnly fn
        && not (
          PermissionCheck.allowsBuiltinEffects vm fn.callEffects fn.name.name
          && (snapshot.Force() |> ignore<int64>
              true)
        ))


/// A builtin for which every check `invokeBuiltin` makes before the body is known to pass: no
/// effects (nothing to permit), not `Impure` (nothing to stop in a test runner), nothing a spread
/// child refuses, and so nothing logged (no effect ordinal, nothing a view or a replay answers).
/// Also no explicit type params and no callback, so a call needs no callback check, and any type
/// variable it has is its own, bound from its arguments (`List.getAt`'s `'a`). Most of the standard
/// library, `String.length` and the like. Worked out once per forwarder
/// (`PackageFnCallData.plainPure`).
let private isPlainPure (fn : BuiltInFn) : bool =
  List.isEmpty fn.typeParams
  && not (hasFnParam fn.parameters)
  && not (Effects.performsAny fn.callEffects)
  && fn.previewable <> Impure
  && not (spreadRefuses fn)


/// Record a builtin's result in the trace, and hand it back.
let private traceBuiltinResult
  (exeState : ExecutionState)
  (fn : BuiltInFn)
  (ord : int64)
  (traceSw : int64)
  (allArgs : Dval[])
  (result : Dval)
  : Dval =
  if recordsCall exeState.tracing ord then
    let fnName = FQFnName.Builtin fn.name
    let args = NEList.ofListUnsafe "" [] (List.ofArray allArgs)
    let elapsedMs (from : int64) : int64 =
      if from = 0L then
        0L
      else
        let ms =
          (System.Diagnostics.Stopwatch.GetTimestamp() - from) * 1000L
          / System.Diagnostics.Stopwatch.Frequency
        if ms < 0L then 0L else ms
    match result with
    // A builtin that combined reads in flight into one (`List.map` over a read) has no value
    // yet; the trace gets it when it lands, on whatever thread lands it. The hooks are locked.
    // The clock is read at the landing too, so the duration is the round trip and not the
    // microsecond it took to hand back a promise -- which is the whole point for an HTTP call.
    | DPromise p ->
      p.Task.ContinueWith(
        (fun (t : Task<Dval>) ->
          if t.IsCompletedSuccessfully then
            exeState.tracing.storeFnResult
              fnName
              { ord = ord; durationMs = elapsedMs traceSw }
              args
              t.Result), // landed
        TaskContinuationOptions.ExecuteSynchronously
      )
      |> ignore<Task>
    | _ ->
      exeState.tracing.storeFnResult
        fnName
        { ord = ord; durationMs = elapsedMs traceSw }
        args
        result
  result


/// Whether a builtin body just asked for an apply.
let inline private requested (vm : VMState) : bool =
  not (obj.ReferenceEquals(vm.pendingNext, null))

/// Whether a builtin body (or one of its continuations) just named a host operation.
let inline private hostRequested (vm : VMState) : bool =
  not (obj.ReferenceEquals(vm.pendingHostOp, null))

/// For a builtin body: name a host operation and say what to do with its outcome, and return
/// what this returns (a placeholder). The interpreter performs the operation through the
/// checked host boundary (`PermissionCheck.performHostWithAccess`) under the body's access,
/// from the loop rather than from inside the body: every host effect crosses that one line,
/// `ps` can say which operation a process waits on, and the body is a value again. `next` may
/// name another operation, or ask for an apply (`requestApply`); it is driven the same way.
/// Except in a read: a read names its operation as its first move, and its `next` answers a
/// value (`performRequested`).
let requestHost
  (vm : VMState)
  (op : HostTypes.Operation)
  (next : Result<HostTypes.Response, HostTypes.Failure> -> Dval)
  : Dval =
  // Only one is ever pending, since the interpreter takes it as soon as the body returns. Another
  // still here is a request nobody took, which would be performed for the wrong builtin.
  if not (obj.ReferenceEquals(vm.pendingHostOp, null)) then
    Exception.raiseInternal
      "a host operation was named while another was still pending"
      [ "pending", vm.pendingHostOp; "named", op ]
  vm.pendingHostOp <- op
  vm.pendingHostNext <- next
  DUnit

/// Perform the host operation a body or continuation named, and drive its continuation: a
/// further operation is performed in turn; the answer is what the body would have returned.
/// `out` is the placeholder when a request is pending, and is handed back untouched otherwise.
///
/// `owns` says the process waits for this call. A read's does not: its wait is handed back as a
/// promise and the process runs on, so once the operation has had to wait, nothing about it is
/// written to the VM or read off it. What the VM holds then belongs to whatever the process is
/// running now. So a read's continuation answers a value and never names another operation,
/// which no read does.
let rec private performRequested
  (exeState : ExecutionState)
  (vm : VMState)
  (owns : bool)
  (out : Dval)
  : Dval =
  if hostRequested vm then
    let op = vm.pendingHostOp
    let next = vm.pendingHostNext
    vm.pendingHostOp <- Unchecked.defaultof<_>
    vm.pendingHostNext <- Unchecked.defaultof<_>
    let performed =
      PermissionCheck.performHostWithAccess exeState vm vm.activeAccess op
    if performed.IsCompletedSuccessfully then
      performRequested exeState vm owns (next performed.Result)
    elif owns then
      vm.hostInflight <- op
      task {
        // Cleared on the way out however it goes. A denied or rejected operation faults
        // `performed`, and a VM that goes on claiming to be inside a host call mislabels every
        // later park in `ps`.
        let! outcome =
          task {
            try
              return! performed
            finally
              vm.hostInflight <- Unchecked.defaultof<_>
          }
        return! Pending.toTask (performRequested exeState vm owns (next outcome))
      }
      |> Pending.ofTask
    else
      task {
        let! outcome = performed
        return! Pending.toTask (next outcome)
      }
      |> Pending.ofTask
  else
    out


/// `retry ()` once `t` has landed, well or not. The process parks on it meanwhile, and `retry`
/// starts over: what has landed by then is taken as a value, and a failure raises there.
let private afterLanding (t : Task) (retry : unit -> Dval) : Dval =
  task {
    do!
      t.ContinueWith(
        (fun (_ : Task) -> ()),
        TaskContinuationOptions.ExecuteSynchronously
      )
    return! Pending.toTask (retry ())
  }
  |> Pending.ofTask

/// `k` with `dv` once it is a value, for a builtin's continuation: a read in flight is waited
/// for (the interpreter parks the process on the wait and drives on when it lands), and waited
/// for again if what lands is a read too; a failed one raises here, naming the read below the
/// stack. The interpreter loop's own wait is `Promises.settle`. A continuation that only
/// carries a result along (`List.map`) does not need this and keeps the read in flight.
let rec withValue (vm : VMState) (dv : Dval) (k : Dval -> Dval) : Dval =
  match dv with
  | DPromise p ->
    let t = p.Task
    if t.IsCompletedSuccessfully then withValue vm t.Result k
    elif t.IsCompleted then raiseReadFailure vm p t
    else afterLanding t (fun () -> withValue vm dv k)
  | v -> k v


/// A builtin call's stats, once its body has produced a value: its count by name, what it
/// allocated, and its time.
let private countBuiltin
  (vm : VMState)
  (fn : BuiltInFn)
  (sw : int64)
  (bodyAllocBefore : int64)
  : unit =
  if vm.stats.enabled then
    let n = fn.name.name
    let mutable calls = 0L
    vm.stats.builtinCallsByName.TryGetValue(n, &calls) |> ignore<bool>
    vm.stats.builtinCallsByName[n] <- calls + 1L
    let d = System.GC.GetAllocatedBytesForCurrentThread() - bodyAllocBefore
    if d > 0L then
      vm.stats.builtinBodyAlloc <- vm.stats.builtinBodyAlloc + d
      let mutable prev = 0L
      vm.stats.builtinAlloc.TryGetValue(n, &prev) |> ignore<bool>
      vm.stats.builtinAlloc[n] <- prev + d
  // `sw = 0L` means the bracket never opened: timing was off when this call started and was turned
  // on while it ran (`Profiler.start`). Subtracting from zero would record the raw tick count as a
  // duration.
  if vm.stats.enabled && vm.stats.detailedTiming && sw <> 0L then
    let elapsed = Profiler.now () - sw
    vm.stats.recordBuiltin (fn.name.name, elapsed)


/// Stats, the result type-check and the trace, once a builtin's body has produced a value. Runs
/// whether or not the body had to wait.
let private finishBuiltin
  (exeState : ExecutionState)
  (vm : VMState)
  (fn : BuiltInFn)
  (tst : TypeSymbolTable)
  (allArgs : Dval[])
  (ord : int64)
  (traceSw : int64)
  (sw : int64)
  (bodyAllocBefore : int64)
  (result : Dval)
  : Dval =
  countBuiltin vm fn sw bodyAllocBefore
  let biResAlloc = allocNow vm
  match
    if TypeChecker.argFitsWithNothingToBind tst fn.returnType result then
      ValueSome tst
    else
      TypeChecker.tryUnifyWithAliases exeState.types tst fn.returnType result
  with
  | ValueSome _ ->
    recordStage vm ApplyStage.BiCheckResult biResAlloc
    (traceBuiltinResult exeState fn ord traceSw allArgs result)
  | ValueNone ->
    // Closed here rather than after the await: a bracket spanning a bind measures whatever nested
    // execution resumes inside it, not this region. The async answer isn't counted, which is the
    // right call -- it's rare, and counting it wrong is worse than not counting it.
    recordStage vm ApplyStage.BiCheckResult biResAlloc
    match
      TypeChecker.checkFnResult
        exeState.types
        (FQFnName.Builtin fn.name)
        tst
        fn.returnType
        result
    with
    | Ok _ -> ()
    | Error rte -> raiseRTE rte
    traceBuiltinResult exeState fn ord traceSw allArgs result


/// What a resume does at a logged call beyond handing the result back (`docs/processes.md`,
/// "Executions"): an effect the log cannot stand in for stops the resume naming the step; the
/// output of a logged print is echoed dimmed so the person sees what the old run said; a logged
/// file read whose file has changed since warns. Decided per effect kind in the replay analysis.
module ReplayPolicy =
  /// Builtins whose logged result is a handle or a stream the old process owned: nothing here
  /// can reproduce them, so a resume stops at them rather than skipping.
  let unreproducible : Set<string> =
    set
      [ "cliSpawnProcess"
        "cliProcessIO"
        "cliTerminateProcess"
        "runtimeChildStart"
        "runtimeChildWait"
        "runtimeChildKill"
        "runtimeChildClose"
        "httpOpen"
        "httpOpenWithSecrets"
        "runtimeChildStartWithSecrets" ]

  /// The step a resume was refused at, for the host that ran it: the run's row and log are
  /// left as they were, rather than ending as failed with the replayed prefix stored over the
  /// log. Taken (and cleared) once by the host.
  let mutable private refusedAt : Option<int64> = None

  let takeRefusal () : Option<int64> =
    let r = refusedAt
    refusedAt <- None
    r

  let private warned = System.Collections.Generic.HashSet<string>()

  /// Stop the resume at this step, leaving the run as it was, the same way a handle it
  /// cannot reproduce does.
  let refuse (ord : int64) (message : string) : 'a =
    refusedAt <- Some ord
    RuntimeError.UncaughtException($"cannot resume past step {ord}: {message}", [])
    |> raiseRTE

  /// The old run's output, told apart from the new run's: dimmed on a terminal, marked where
  /// dimming would be lost.
  let private dim (redirected : bool) (s : string) : string =
    if redirected then $"[replayed] {s}" else $"\u001b[2m{s}\u001b[0m"

  /// Run before a logged call's result is handed back. Raises to stop the resume.
  let beforeServing
    (state : ExecutionState)
    (output : NonBlockingConsole.Output)
    (recordedAt : Option<System.DateTime>)
    (fn : BuiltInFn)
    (ord : int64)
    (args : Dval[])
    : unit =
    // The runtime's own kernel-backed builtins carry `Native` too, so the effect is no test of
    // reproducibility; the names are. A user-level FFI builtin, when one exists, goes in the set.
    let name = fn.name.name
    if Set.contains name unreproducible then
      refusedAt <- Some ord
      RuntimeError.UncaughtException(
        $"cannot resume past step {ord}: `{name}` gave the old run something this one "
        + "cannot have again (a process or a stream); the run is left as it was",
        []
      )
      |> raiseRTE
    if Set.contains Effects.Effect.Stdout fn.callEffects then
      // The logged output, dimmed: the world saw it once; the person resuming sees where the
      // run had got to.
      // Back to the stream it went to.
      match args with
      | [| DInt64 stream; DBytes ref; _ |] ->
        let s = System.Text.Encoding.UTF8.GetString(Bytes.readBytes state ref)
        let s = if s.EndsWith '\n' then s.Substring(0, s.Length - 1) else s
        let stream, redirected =
          if stream = 2L then
            NonBlockingConsole.Err, System.Console.IsErrorRedirected
          else
            NonBlockingConsole.Out, System.Console.IsOutputRedirected
        NonBlockingConsole.write None output stream (dim redirected s + "\n")
      | _ -> ()
    if Set.contains Effects.Effect.FileRead fn.callEffects then
      match recordedAt with
      | Some since ->
        for a in args do
          match a with
          | DString path when Host.fileChangedSince path since && warned.Add path ->
            System.Console.Error.WriteLine(
              $"warning: resume: step {ord} read {path}, which has changed since this run was "
              + "recorded; the run continues on what it read then"
            )
          | _ -> ()
      | None -> ()


/// What to do with the final result of a builtin's apply chain made at this call: count it and
/// record it in the trace, as `finishBuiltin` would have, since the builtin's own return handed
/// back only a placeholder. Null when nothing counts or records, so a plain chain allocates
/// nothing for it. Set on the VM (`pendingFinish`) by `invokeBuiltin`; whoever begins the chain
/// takes it off.
let private finishFor
  (exeState : ExecutionState)
  (vm : VMState)
  (fn : BuiltInFn)
  (ord : int64)
  (traceSw : int64)
  (sw : int64)
  (bodyAllocBefore : int64)
  (allArgs : Dval[])
  : Dval -> unit =
  if recordsCall exeState.tracing ord then
    let args = Array.copy allArgs
    fun dv ->
      countBuiltin vm fn sw bodyAllocBefore
      traceBuiltinResult exeState fn ord traceSw args dv |> ignore<Dval>
  elif vm.stats.enabled then
    fun _ -> countBuiltin vm fn sw bodyAllocBefore
  else
    Unchecked.defaultof<_>


/// `callReadsOnly` for a call still in its context. The list is only built for the builtins
/// whose arguments decide it.
let private contextReadsOnly (fn : BuiltInFn) (ctx : ApplyContext) : bool =
  Effects.readsOnly fn.callEffects
  || (readsByArgs fn
      && callReadsOnly
        fn
        (List.toArray (ctx.applicable.argsSoFar @ ArgSeq.toList ctx.args)))


/// Everything from "we have the arguments and a checked symbol table" to "we have a checked result".
///
/// Shared by the synchronous path and the fallback below it, so there is one copy of the permission gate,
/// the stats bracket, the result check and the trace.
///
/// `plainPure` says `isPlainPure fn` is already known to hold, so the checks it answers are
/// skipped rather than asked: they would all pass.
let private invokeBuiltin
  (exeState : ExecutionState)
  (vm : VMState)
  (fn : BuiltInFn)
  (tst : TypeSymbolTable)
  (typeArgs : List<TypeReference>)
  (allArgs : Dval[])
  (plainPure : bool)
  : Dval =
  // Resolve type variables in typeArgs before passing to builtin.
  // When a package function like Stdlib.Json.parse<Int64> calls
  // Builtin.jsonParse<'a>, the 'a needs to resolve to Int64.
  let resolvedTypeArgs =
    match typeArgs with
    | [] -> []
    | _ -> typeArgs |> List.map (TypeReference.resolveTypeVariables tst)
  let sw =
    if vm.stats.enabled then
      vm.stats.builtinCallCount <- vm.stats.builtinCallCount + 1L
      if vm.stats.detailedTiming then Profiler.now () else 0L
    else
      0L
  if not plainPure then
    // A spread child computes, and reads the store if it is a chunk that can. Anything else that
    // would take an effect ordinal stops it here, before the permission check (so no denial is
    // recorded) and before the call; the spreader sees the failure and runs this part again in
    // the original process, in order.
    if refusedComputing exeState vm fn allArgs then
      RTE.Applications.EffectWhereOnlyComputing(FQFnName.Builtin fn.name)
      |> RTE.Apply
      |> raiseRTE
    // A package test inside the runner's process computes and nothing else, like a spread child:
    // an `Impure` call could read or change the runner's own state. It stops here, before the
    // call, and the runner runs the test again in a worker (`PackageTests.executeInProcessTest`).
    if exeState.test.inRunner && fn.previewable = Impure then
      if Set.contains fn.name.name sameInRunner then
        if exeState.test.impureInRunner = NoImpure then
          exeState.test.impureInRunner <- SameInRunner
      else
        exeState.test.impureInRunner <- StoppedAtImpure
        RTE.UncaughtException(
          $"`{fn.name.name}` is Impure, so this test runs again in a worker",
          []
        )
        |> raiseRTE
    if Effects.performsAny fn.callEffects then
      PermissionCheck.requireBuiltinEffects exeState vm fn.callEffects fn.name.name

  let bodyAllocBefore =
    if vm.stats.enabled then System.GC.GetAllocatedBytesForCurrentThread() else 0L

  // An effectful call's place in the process's log, taken now rather than when it completes, so
  // a read that lands late keeps it. -1 for a pure call, or when nothing records.
  let recording = exeState.tracing.traceEffects

  let ord =
    if not plainPure && recording && isLogged fn then
      exeState.tracing.nextEffect ()
    else
      -1L

  // Wall clock for the log, and only for a call that will actually be recorded. At the shipped
  // the effectful calls, about one in a hundred of a real program's builtin calls,
  // so an ordinary call pays a comparison rather than a clock read.
  let traceSw =
    if recordsCall exeState.tracing ord then
      System.Diagnostics.Stopwatch.GetTimestamp()
    else
      0L

  // Replay: the log has this call's result, so the effect is not performed. The permission
  // check above still ran; a replay has no more rights than the run it replays.
  //
  // A PREVIEW is the other one: viewing a run rather than resuming it. An effectful call is
  // answered by its name and arguments, and one the log cannot answer is not performed at all
  // -- looking at code must never touch the world. Classic called this Preview and returned
  // `DIncomplete` for the miss; we have no such value, so the run stops and the view says which
  // call stopped it.
  let viewed =
    match exeState.tracing.viewEffect with
    | Some lookup when not plainPure && isLogged fn ->
      match lookup fn.name.name allArgs with
      | ValueSome step -> ValueSome step
      | ValueNone ->
        RTE.UncaughtException(
          $"{fn.name.name} was not called with these arguments in this run, so there is no "
          + "recorded value for it. Looking at code never performs an effect; run it to record "
          + "one.",
          []
        )
        |> raiseRTE
    | _ -> ValueNone

  let fromView = ValueOption.isSome viewed

  let replayed =
    match viewed with
    | ValueSome p -> p
    | ValueNone ->
      if ord >= 0L then
        exeState.tracing.replayEffect ord fn.name.name allArgs
      else
        Tracing.ReplayStep.PerformOnwards

  match replayed with
  | Tracing.ReplayStep.Diverged message -> ReplayPolicy.refuse ord message
  | Tracing.ReplayStep.Serve result ->
    // Not for a view: the echo of a logged print, the refusal at an unreproducible handle
    // and the stale-file warning are all about a RESUME, where the person is taking a run
    // forward. Looking at code should be silent and should never refuse.
    if not fromView then
      ReplayPolicy.beforeServing
        exeState
        exeState.output
        exeState.tracing.resumeRecordedAt
        fn
        ord
        allArgs
    finishBuiltin exeState vm fn tst allArgs ord traceSw sw bodyAllocBefore result
  // `PerformOnce`: the log deliberately has no answer for this one (a read whose result was
  // redacted out of it), so it is performed for real and the replay goes on. `PerformOnwards`:
  // the log ran out, and this process is live from here.
  | Tracing.ReplayStep.PerformOnce
  | Tracing.ReplayStep.PerformOnwards
  | Tracing.ReplayStep.PerformWith _ ->

    let bodyArgs =
      match replayed with
      | Tracing.ReplayStep.PerformWith args -> args
      | _ -> allArgs
    let body = fn.fn (struct (exeState, vm, resolvedTypeArgs, bodyArgs))
    // A body that named a host operation: performed here, its continuation driven; what comes
    // back is the body's real result, waited for like any other.
    let body =
      if hostRequested vm then
        performRequested exeState vm (not (callReadsOnly fn allArgs)) body
      else
        body

    match body with
    // A chunk's read that has to wait would be a read in flight, which belongs to the spreading
    // process: the chunk stops, and the serial run makes the read there.
    | Pending.Wait _ when exeState.computeOnly.Limits && readsStoreOnly fn ->
      RTE.Applications.EffectWhereOnlyComputing(FQFnName.Builtin fn.name)
      |> RTE.Apply
      |> raiseRTE
    | Pending.Wait t ->
      let owns = not (callReadsOnly fn allArgs)
      // `allArgs` is the frame's reused argument buffer. A read handed back as a promise lets the
      // frame run on and refill it before this completes, so the trace would record the wrong
      // arguments; copy when they will be recorded.
      let allArgs = if recording then Array.copy allArgs else allArgs
      // A read's wait may have been handed back as a promise that lands on another thread while
      // the VM runs on, mid-way through some other builtin. So once it has waited it looks at
      // nothing on the VM: a request there is that builtin's, not this one's (`performRequested`).
      task {
        let! result = t
        let! result = Pending.toTask result
        // A host operation named after the body's first wait (a request read, then a file):
        // performed now, and its continuation's answer is the result.
        let! result =
          if owns && hostRequested vm then
            Pending.toTask (performRequested exeState vm true result)
          else
            Task.FromResult result
        if owns && requested vm then
          // A request after the body's first wait (a stream that pulled from the network, then
          // has its transform to apply). The call site has moved on; the landing site, where
          // this result would have gone into the register, pushes the frame instead
          // (`landBuiltin`), and what records the chain's result waits for it on the VM.
          vm.pendingFinish <-
            finishFor exeState vm fn ord traceSw sw bodyAllocBefore allArgs
          return result
        else
          return
            finishBuiltin
              exeState
              vm
              fn
              tst
              allArgs
              ord
              traceSw
              sw
              bodyAllocBefore
              result
      }
      |> Pending.ofTask
    // The body asked for an apply (`requestApply`): this is its placeholder, not its result.
    // The result is checked where it is made and reaches the trace through the continuation.
    | result when requested vm ->
      vm.pendingFinish <-
        finishFor exeState vm fn ord traceSw sw bodyAllocBefore allArgs
      result
    | result ->
      finishBuiltin exeState vm fn tst allArgs ord traceSw sw bodyAllocBefore result


let private completeBuiltin
  (exeState : ExecutionState)
  (vm : VMState)
  (ctx : ApplyContext)
  (fn : BuiltInFn)
  (allArgs : Dval[])
  (argCount : int)
  (paramCount : int)
  (tst : TypeSymbolTable)
  : Dval =
  if argCount > paramCount then
    RTE.Applications.TooManyArgsForFn(ctx.applicable.name, paramCount, argCount)
    |> RTE.Apply
    |> raiseRTE
  elif argCount < paramCount then
    RTE.Applications.TooFewArgsForFn(ctx.applicable.name, paramCount, argCount)
    |> RTE.Apply
    |> raiseRTE
  else
    // Some stdlib fns, like `List.filter`, just call a builtin, so we skip the Dark fn
    // and call the builtin directly. That skip also skips the code that sets up the
    // callback check, so we do it here instead. Without this, a bad callback would only
    // be caught when tracing is on, since tracing turns the skip off.
    match ctx.applicable.name with
    | FQFnName.Package hash when hasFnParam fn.parameters ->
      let mutable callData = Unchecked.defaultof<PackageFnCallData>
      if exeState.packageFnCallCache.TryGetValue(hash, &callData) then
        let fnParams = callData.fnParams
        if fnParams.Length > 0 then
          expectLambdaReturns
            vm
            ctx.applicable.name
            fnParams
            allArgs
            tst
            vm.currentFrame.id
            vm.currentFrame.depth
    | _ -> ()
    invokeBuiltin exeState vm fn tst ctx.typeArgs allArgs false


/// The result of a `FastOps` operator, or `ValueNone` to take the ordinary path.
///
/// Always taken when the shape allows it.
///
/// A view does not stop it: a view collects the VALUE each expression produced, and the fast path
/// leaves that value in the destination register exactly as the long way round does, so the symbol
/// table finds the same thing either way.
let private tryFastOp (fn : BuiltInFn) (ctx : ApplyContext) : Dval voption =
  if not (List.isEmpty ctx.applicable.argsSoFar) then
    ValueNone
  else
    let mutable tag = 0
    if not (FastOps.byName.TryGetValue(fn.name, &tag)) then
      ValueNone
    else
      // Nested rather than `match a, b with`, which allocates the pair. Writing it the obvious way
      // in `tryFastOpDirect` measurably regressed the gate.
      match ArgSeq.uncons ctx.args with
      | ValueSome(struct (only, rest)) when ArgSeq.isEmpty rest ->
        FastOps.eval1 tag only
      | ValueSome(struct (DInt64 a, rest)) ->
        match ArgSeq.uncons rest with
        | ValueSome(struct (DInt64 b, tail)) when ArgSeq.isEmpty tail ->
          FastOps.eval64 tag a b
        | _ -> ValueNone
      | ValueSome(struct (DBigInt a, rest)) ->
        match ArgSeq.uncons rest with
        | ValueSome(struct (DBigInt b, tail)) when ArgSeq.isEmpty tail ->
          FastOps.eval tag a b
        | _ -> ValueNone
      | ValueSome(struct (DStr a, rest)) ->
        match ArgSeq.uncons rest with
        | ValueSome(struct (DStr b, tail)) when ArgSeq.isEmpty tail ->
          FastOps.evalStr tag a b
        | ValueSome(struct (DInt64 n, tail)) when ArgSeq.isEmpty tail ->
          FastOps.evalStrInt tag a.Value n
        | _ -> ValueNone
      | ValueSome(struct (DList(vt1, l1), rest)) ->
        match ArgSeq.uncons rest with
        | ValueSome(struct (DList(vt2, l2), tail)) when ArgSeq.isEmpty tail ->
          FastOps.evalList tag vt1 l1 vt2 l2
        | ValueSome(struct (value, tail)) when
          ArgSeq.isEmpty tail && tag = FastOps.listPrepend
          ->
          FastOps.evalListPrepend vt1 l1 value
        | _ -> ValueNone
      | ValueSome(struct (DDict(kt, vt, o), rest)) ->
        match ArgSeq.uncons rest with
        | ValueSome(struct (k, tail)) ->
          if ArgSeq.isEmpty tail then
            FastOps.evalDictGet tag o k
          else
            match ArgSeq.uncons tail with
            | ValueSome(struct (v, rest3)) when ArgSeq.isEmpty rest3 ->
              FastOps.evalDictSet tag kt vt o k v
            | _ -> ValueNone
        | _ -> ValueNone
      | _ -> ValueNone


let rec private anyPromiseInRegs (registers : Dval array) (regs : List<Register>) =
  match regs with
  | [] -> false
  | r :: rest -> Pending.isPromise registers[r] || anyPromiseInRegs registers rest

/// Whether any of these registers holds a read in flight.
let private anyPromiseIn (registers : Dval array) (regs : NEList<Register>) : bool =
  Pending.isPromise registers[regs.head] || anyPromiseInRegs registers regs.tail

/// Builtin argument `i` as the body gets it without a wait, or `ValueNone`: a closure for a
/// function parameter through its shell (applied, never looked inside); for a parameter
/// declared `Param.moved`, a bare `'a` as it is and a `List<'a>` or `Dict<'a>` through its
/// shell; any non-promise as it is.
let private withoutWaiting (fn : BuiltInFn) (i : int) (dv : Dval) : Dval voption =
  match dv with
  | DPromise p ->
    match List.tryItem i fn.parameters with
    | Some { typ = TFn _ } when p.HasShell -> ValueSome p.Shell
    | Some { moves = true; typ = TVariable _ } -> ValueSome dv
    | Some { moves = true; typ = TList(TVariable _) }
    | Some { moves = true; typ = TDict(_, TVariable _) } when p.HasShell ->
      ValueSome p.Shell
    | _ -> ValueNone
  | _ -> ValueSome dv

/// Whether a builtin call's arguments, applied earlier or now, include a read in flight.
let private argsHoldPromise (ctx : ApplyContext) : bool =
  let rec inSeq (a : ArgSeq) =
    match ArgSeq.uncons a with
    | ValueNone -> false
    | ValueSome(struct (dv, rest)) -> Pending.isPromise dv || inSeq rest
  List.exists Pending.isPromise ctx.applicable.argsSoFar || inSeq ctx.args

/// `xs` as `asIs` says, with each read it answers `ValueNone` for (by position from `i`) taken
/// as its value: the list, or null and the first read still in flight, for the caller to wait
/// for and try again. A failed read raises, naming the read.
let rec private landWhere
  (vm : VMState)
  (asIs : int -> Dval -> Dval voption)
  (i : int)
  (acc : List<Dval>)
  (xs : List<Dval>)
  : struct (List<Dval> * Task) =
  match xs with
  | [] -> struct (List.rev acc, null)
  | x :: rest ->
    match asIs i x, x with
    | ValueSome v, _ -> landWhere vm asIs (i + 1) (v :: acc) rest
    | ValueNone, DPromise p ->
      let t = p.Task
      if t.IsCompletedSuccessfully then landWhere vm asIs i acc (t.Result :: rest)
      elif t.IsCompleted then raiseReadFailure vm p t
      else struct ([], t)
    | ValueNone, _ -> landWhere vm asIs (i + 1) (x :: acc) rest


/// A builtin operator, by its `FastOps.byName` tag, on the caller's registers.
let private fastBuiltinOp
  (registers : Dval array)
  (tag : int)
  (argRegs : NEList<Register>)
  : Dval voption =
  match argRegs.tail with
  | [] -> FastOps.eval1 tag registers[argRegs.head]

  | [ secondReg ] ->
    // Nested, not `match a, b with`, which allocates the pair -- on every two-argument `Apply`,
    // operator or not. The pair alone was worth several percent of both the gate and a view build.
    match registers[argRegs.head] with
    | DInt64 x ->
      match registers[secondReg] with
      | DInt64 y -> FastOps.eval64 tag x y
      | _ -> ValueNone
    | DBigInt x ->
      match registers[secondReg] with
      | DBigInt y -> FastOps.eval tag x y
      | _ -> ValueNone
    | DStr x ->
      match registers[secondReg] with
      | DStr y -> FastOps.evalStr tag x y
      | DInt64 n -> FastOps.evalStrInt tag x.Value n
      | _ -> ValueNone
    | DList(vt1, l1) as a ->
      match registers[secondReg] with
      | DList(vt2, l2) as b ->
        if tag = FastOps.listConcat then
          FastOps.evalList tag vt1 l1 vt2 l2
        else
          FastOps.evalEquals tag a b
      // `contains` and `prepend` take a list and a bare value, so they are the entries whose second
      // operand is not constrained by the first's shape.
      | other ->
        if tag = FastOps.listPrepend then
          FastOps.evalListPrepend vt1 l1 other
        else
          FastOps.evalListContains tag l1 other
    | DDict(_, _, o) as a ->
      if tag = FastOps.dictGet then FastOps.evalDictGet tag o registers[secondReg]
      elif Pending.isPromise registers[secondReg] then ValueNone
      else FastOps.evalEquals tag a registers[secondReg]
    // `==` and `!=` on two scalars of one type, where the builtin's check that the two types
    // match cannot fail. Each of these cases has a field, so it is its own .NET class.
    | DBool _
    | DInt8 _
    | DUInt8 _
    | DInt16 _
    | DUInt16 _
    | DInt32 _
    | DUInt32 _
    | DUInt64 _
    | DInt128 _
    | DUInt128 _
    | DFloat64 _
    | DFloat32 _
    | DDecimal _
    | DChar _
    | DDateTime _
    | DUuid _ as a when
      (tag = FastOps.equals || tag = FastOps.notEquals)
      && obj.ReferenceEquals(a.GetType(), registers[secondReg].GetType())
      ->
      ValueSome(
        Dval.bool (Dval.equals a registers[secondReg] = (tag = FastOps.equals))
      )
    // `==` and `!=` on an enum, a tuple or a record, as in `x == None`. Not when the other side is
    // a read in flight, which the builtin waits for.
    | DEnum _
    | DTuple _
    | DRecord _ as a when not (Pending.isPromise registers[secondReg]) ->
      FastOps.evalEquals tag a registers[secondReg]
    | _ -> ValueNone

  | [ secondReg; thirdReg ] ->
    match registers[argRegs.head] with
    | DDict(kt, vt, o) ->
      FastOps.evalDictSet tag kt vt o registers[secondReg] registers[thirdReg]
    | _ -> ValueNone

  | _ -> ValueNone


/// A trait operator (`a + b`, `-x`), by its `FastOps.quickTraitTag` tag, on two values of one
/// builtin type: the impl the dispatch would pick computes the same thing (for a number, the same
/// `NumOps` entry). A `BigInt` pair takes the `BigInt` table; the rest take `evalNumeric`, which
/// declines whatever the impl would raise on.
let private fastTraitOp
  (registers : Dval array)
  (tag : int)
  (argRegs : NEList<Register>)
  : Dval voption =
  match argRegs.tail with
  | [ secondReg ] ->
    // Nested, not `match a, b with`: the pair is an allocation per operator.
    match registers[argRegs.head] with
    | DBigInt x ->
      match registers[secondReg] with
      | DBigInt y -> FastOps.eval tag x y
      | _ -> ValueNone
    | a -> FastOps.evalNumeric tag a registers[secondReg]
  // `-x`, `~x` and `Display.display`
  | [] ->
    if tag = FastOps.display then
      FastOps.evalDisplay registers[argRegs.head]
    else
      FastOps.evalUnary tag registers[argRegs.head]
  | _ -> ValueNone


/// The builtin's tag in the operator table, if it has one.
let private fastOpTagOf (b : FQFnName.Builtin) : int voption =
  let mutable tag = 0
  if FastOps.byName.TryGetValue(b, &tag) then ValueSome tag else ValueNone


/// The operator table, dispatched straight off the caller's registers for a known builtin name.
///
/// Split out from `tryFastOpDirect` so the elided-wrapper path can reach it too. That path used to
/// build an `ApplyContext` and an `ArgSeq` first and then let `tryFastOp` unpick them again, and it
/// is the path nearly every operator arrives on, because Dark code calls `Stdlib.x` rather than
/// `Builtin.x`.
let private tryFastOpOn
  (registers : Dval array)
  (b : FQFnName.Builtin)
  (argRegs : NEList<Register>)
  : Dval voption =
  match fastOpTagOf b with
  | ValueSome tag -> fastBuiltinOp registers tag argRegs
  | ValueNone -> ValueNone


/// The same operators as `tryFastOp`, reached straight from `Apply` before an `ApplyContext` exists.
///
/// `tryFastOp` covers the ones that arrive through an elided package wrapper and have already had a
/// context built; this covers the ones compiled as a direct builtin call, which is what `a + b` is.
let private tryFastOpDirect
  (registers : Dval array)
  (applicable : ApplicableNamedFn)
  (typeArgs : List<TypeReference>)
  (argRegs : NEList<Register>)
  : Dval voption =
  if not (List.isEmpty typeArgs) || not (List.isEmpty applicable.argsSoFar) then
    ValueNone
  else
    match applicable.name with
    | FQFnName.Builtin b -> tryFastOpOn registers b argRegs
    | FQFnName.TraitMethod { trait_ = Hash traitHash
                             method_ = methodName
                             implFn = _ } ->
      // `quickTraitTag`, not `traitTag`, so `/`, `%` and `**` are answered here too: whether to
      // answer is all this decides.
      match FastOps.quickTraitTag traitHash methodName with
      | ValueSome tag -> fastTraitOp registers tag argRegs
      | ValueNone -> ValueNone
    | _ -> ValueNone


/// The argument checks `checkBiParams` could not settle, from parameter `i` on.
let rec private checkBiParamsRest
  (exeState : ExecutionState)
  (vm : VMState)
  (name : FQFnName.FQFnName)
  (args : Dval[])
  (tst : TypeSymbolTable)
  (i : int)
  (ps : List<BuiltInParam>)
  (idx : int)
  : TypeSymbolTable =
  match ps with
  | p :: rest when idx < args.Length ->
    match
      TypeChecker.checkFnParam exeState.types name tst i p.name p.typ args[idx]
    with
    | Ok tst -> checkBiParamsRest exeState vm name args tst (i + 1) rest (idx + 1)
    | Error rte ->
      match name, rte with
      | FQFnName.Builtin { name = ("equals" | "notEquals"); version = 0 },
        RTE.Apply(RTE.Applications.FnParameterNotExpectedType(_,
                                                              _,
                                                              _,
                                                              _,
                                                              expected,
                                                              actual,
                                                              _)) ->
        // The shared type variable was inferred from the other operand.
        let left, right = if i = 0 then (actual, expected) else (expected, actual)
        raiseRTE (RTE.EqualityCheckOnIncompatibleTypes(left, right))
      | _ -> raiseRTE rte
  | _ -> tst

/// The argument checks `checkPkgParams` could not settle, from parameter `i` on.
let rec private checkPkgParamsRest
  (exeState : ExecutionState)
  (vm : VMState)
  (name : FQFnName.FQFnName)
  (tst : TypeSymbolTable)
  (i : int)
  (ps : List<PackageFn.Parameter>)
  (args : List<Dval>)
  : TypeSymbolTable =
  match ps, args with
  | p :: pRest, a :: aRest ->
    match TypeChecker.checkFnParam exeState.types name tst i p.name p.typ a with
    | Ok tst -> checkPkgParamsRest exeState vm name tst (i + 1) pRest aRest
    | Error rte -> raiseRTE rte
  | _ -> tst


/// Run a builtin call whose explicit type args `callBuiltin` has resolved.
let rec private callBuiltinResolved
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (ctx : ApplyContext)
  (fn : BuiltInFn)
  (resolvedTypeArgsVT : List<ValueType>)
  : Dval =
  if argsHoldPromise ctx then
    callBuiltinForcingArgs exeState vm currentFrame ctx fn resolvedTypeArgsVT
  else
    callBuiltinResolvedValues exeState vm currentFrame ctx fn resolvedTypeArgsVT

/// `callBuiltinResolved` once every argument is as the body gets it.
and private callBuiltinResolvedValues
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (ctx : ApplyContext)
  (fn : BuiltInFn)
  (resolvedTypeArgsVT : List<ValueType>)
  : Dval =
  match tryFastOp fn ctx with
  | ValueSome result ->
    // Counted, so `builtinCalls` still says how many builtin calls the program made.
    if vm.stats.enabled then
      vm.stats.builtinCallCount <- vm.stats.builtinCallCount + 1L
    result
  | ValueNone ->
    callBuiltinResolvedSlow exeState vm currentFrame ctx fn resolvedTypeArgsVT

/// A builtin handed a read in flight (from a builtin's callback, or a receiver call's bound
/// receiver): waited for here, in program order, as `withoutWaiting` says.
and private callBuiltinForcingArgs
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (ctx : ApplyContext)
  (fn : BuiltInFn)
  (resolvedTypeArgsVT : List<ValueType>)
  : Dval =
  let again () =
    callBuiltinForcingArgs exeState vm currentFrame ctx fn resolvedTypeArgsVT
  let struct (soFar, waitSoFar) =
    landWhere vm (withoutWaiting fn) 0 [] ctx.applicable.argsSoFar
  if not (isNull waitSoFar) then
    afterLanding waitSoFar again
  else
    let args = ArgSeq.toList { ctx.args with Prior = [] }
    let struct (args, wait) =
      landWhere vm (withoutWaiting fn) (List.length soFar) [] args
    if not (isNull wait) then
      afterLanding wait again
    else
      let ctx =
        { ctx with
            applicable = { ctx.applicable with argsSoFar = soFar }
            args =
              { Prior = args; Regs = ctx.args.Regs; Head = ValueNone; Tail = [] } }
      callBuiltinResolvedValues exeState vm currentFrame ctx fn resolvedTypeArgsVT
      // What went in through a shell may come back out in the result, as deep as its type says.
      |> Pending.andThen (
        Pending.wrapAlong (TypeChecker.DvalCreator.recheck vm.threadID) fn.returnType
      )

and private callBuiltinResolvedSlow
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (ctx : ApplyContext)
  (fn : BuiltInFn)
  (resolvedTypeArgsVT : List<ValueType>)
  : Dval =
  let applicable = ctx.applicable
  // Builtins take a `List<Dval>`, so this is the one path that still materialises one.
  let biArgListAlloc = allocNow vm
  let newArgDvals = ArgSeq.toArrayFor currentFrame ctx.args
  recordStage vm ApplyStage.BiArgList biArgListAlloc

  let mutable tst = ctx.tst

  // Step 2: shadow this fn's free type-vars from the inherited TST. Mirrors the package-fn path;
  // without shadowing, an outer fn's `'a := X` would silently constrain a builtin's unrelated `'a`
  // (e.g. `==` with `'a` polluted to a tuple type from a parent List<(...)> context).
  let biShadowAlloc = allocNow vm
  let fnFreeTVars =
    if FreeTVars.builtinHasAny fn then FreeTVars.ofBuiltin fn else Set.empty
  // Only used to strip names from `tst`, so with nothing in `tst` there's nothing to strip and not even
  // the memo lookup is worth doing.
  let implicitTypeParams : Set<string> =
    if TST.isEmpty tst then Set.empty else fnFreeTVars
  if not (Set.isEmpty implicitTypeParams) then
    tst <- implicitTypeParams |> Set.fold (fun m name -> removeIfPresent name m) tst

  // Step 3: bind the (already-resolved) explicit type args. If the caller omitted type args, leave the
  // typeParams unbound for inference to fill in.
  let explicitlyBound =
    if List.isEmpty resolvedTypeArgsVT then
      TST.empty
    else
      List.zip fn.typeParams resolvedTypeArgsVT |> TST.ofList
  // Guarded, as the package path already guards it: with no explicit type args there is nothing to
  // merge, and that is nearly every call.
  if not (TST.isEmpty explicitlyBound) then
    tst <- TST.mergeFavoringRight tst explicitlyBound
  recordStage vm ApplyStage.BiTstShadow biShadowAlloc

  let biArgsAlloc = allocNow vm
  let allArgs =
    match applicable.argsSoFar with
    | [] -> newArgDvals
    | prev -> Array.append (List.toArray prev) newArgDvals
  recordStage vm ApplyStage.BiArgs biArgsAlloc

  let paramCount = List.length fn.parameters
  let argCount = Array.length allArgs

  // Step 4: infer type-variable bindings from arg ValueTypes for any TVariables in the param types not
  // bound by explicit type args. Same rule as the package-fn path. Nothing to infer for a fn with no
  // free type-vars, which most builtins are, and skipping saves a `Dval.toValueType` per argument.
  if argCount > 0 && not (Set.isEmpty fnFreeTVars) then
    // Lockstep: projecting the param types into their own list and zipping it against the args
    // allocates two lists and a pair per argument.
    let inferredBound = inferBiParams explicitlyBound fn.parameters allArgs 0
    if not (TST.isEmpty inferredBound) then
      tst <- TST.mergeFavoringRight tst inferredBound

  // Step 5: type-check the new arguments against the corresponding parameters. Walk them in lockstep
  // rather than building an indexed triple list and zipping it against the args. `already` is the count
  // already applied, so the first parameter checked keeps its original index.
  let biTcRunAlloc = allocNow vm
  let already = List.length applicable.argsSoFar
  let struct (biNextI, biRestPs, biRestArgIdx, biTst) =
    checkBiParams
      exeState.types
      already
      (List.skip already fn.parameters)
      newArgDvals
      0
      tst
  tst <- biTst
  recordStage vm ApplyStage.BiTypeCheckRun biTcRunAlloc

  // What the quick check left: parameters whose check needs the type store.
  let tst =
    if List.isEmpty biRestPs || biRestArgIdx >= newArgDvals.Length then
      tst
    else
      checkBiParamsRest
        exeState
        vm
        applicable.name
        newArgDvals
        tst
        biNextI
        biRestPs
        biRestArgIdx
  completeBuiltin exeState vm ctx fn allArgs argCount paramCount tst



/// Run a builtin call, resolving its explicit type args first.
let private callBuiltin
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (ctx : ApplyContext)
  (fn : BuiltInFn)
  : Dval =
  resolveTypeArgs exeState ctx.applicable.name (List.length fn.typeParams) ctx
  |> callBuiltinResolved exeState vm currentFrame ctx fn



/// What a package-fn call produces: a frame to run, or a result already in hand.
[<Struct>]
type private PackageOutcome =
  | PushFrame of frame : CallFrame
  /// A thin wrapper ran its builtin directly, with no frame. See `thinWrapperOf`.
  | Completed of result : Dval


/// Answers by hash, which content-addressing makes permanent.
///
/// The *name* is cached, not the resolved `BuiltInFn`. Caching the resolved one assumed the builtin
/// table is fixed for the process, and it is not: `Builtins.Http.Client.builtins` takes a
/// `Configuration`, so two execution states can hold two different `BuiltInFn` values under one name
/// -- one of which blocks localhost, private ranges and non-http schemes, and one of which does not.
/// A process-wide cache of the resolved fn hands whichever was seen first to everyone afterwards.
/// The resolved one is kept per execution state instead, on the fn's `PackageFnCallData`, against
/// the table that state is actually using.
let private thinWrapperCache =
  System.Collections.Concurrent.ConcurrentDictionary<Hash, FQFnName.Builtin voption>()

/// Structural type equality that ignores the name a type was written as, and what the type
/// variables are called.
///
/// `TCustomType` carries the source name beside the resolved hash, and the two sides of a forwarder
/// spell the same type differently: a builtin's `TypeReference.option varA` has no original name,
/// where the Dark signature wrapping it says `Option<'a>`. Comparing whole `TypeReference`s rejected
/// every forwarder whose signature mentions a custom type, `Dict.get` among them.
///
/// Type variables match when they pair up the same way everywhere: `Dict<'k, 'v>` around a builtin's
/// `Dict<'k, 'a>` is the same signature, `('a, 'a)` around `('a, 'b)` is not. `vars` is the pairing
/// so far, kept one-to-one.
let rec private sameType
  (vars : Map<string, string>)
  (a : TypeReference)
  (b : TypeReference)
  : Option<Map<string, string>> =
  match a, b with
  | TVariable x, TVariable y ->
    match Map.tryFind x vars with
    | Some paired -> if paired = y then Some vars else None
    | None ->
      if Map.exists (fun _ v -> v = y) vars then None else Some(Map.add x y vars)
  | TCustomType(aName, aArgs), TCustomType(bName, bArgs) ->
    if aName.resolved = bName.resolved then sameTypes vars aArgs bArgs else None
  | TStream x, TStream y
  | TList x, TList y -> sameType vars x y
  | TDict(aKey, aValue), TDict(bKey, bValue) ->
    sameTypes vars [ aKey; aValue ] [ bKey; bValue ]
  | TTuple(a1, a2, aRest), TTuple(b1, b2, bRest) ->
    sameTypes vars (a1 :: a2 :: aRest) (b1 :: b2 :: bRest)
  | TFn(aArgs, aRet), TFn(bArgs, bRet) ->
    sameTypes vars (aRet :: NEList.toList aArgs) (bRet :: NEList.toList bArgs)
  // Primitives, where the case itself is the whole of the type.
  | _ -> if a = b then Some vars else None

and private sameTypes
  (vars : Map<string, string>)
  (a : List<TypeReference>)
  (b : List<TypeReference>)
  : Option<Map<string, string>> =
  if List.length a <> List.length b then
    None
  else
    List.fold2
      (fun acc x y -> Option.bind (fun vars -> sameType vars x y) acc)
      (Some vars)
      a
      b


let private detectThinWrapper
  (exeState : ExecutionState)
  (fn : PackageFn.PackageFn)
  : FQFnName.Builtin voption =
  // The builtin's own type params are left to inference, which is what running the wrapper's body
  // would have done: that body applies the builtin with no explicit type args, which the match below
  // insists on.
  // Never a builtin with effects. Eliding `Stdlib.HttpClient.request`, a bare forwarder like any
  // other, changed what `request "put" "file:///etc/passwd"` does: the testfiles asserting an
  // unsupported-protocol error instead saw a real request attempted. An effectful builtin is
  // checked under the access of the frame applying it, and the wrapper's frame (its package
  // invocation restrictions) is part of that; a pure one is never checked at all. Pure builtins are
  // the whole of the win here anyway -- `Dict.get`, `Option`, `Tuple2` -- so this costs nothing
  // worth having.
  let sameSignature (bi : BuiltInFn) =
    not (Effects.performsAny bi.callEffects)
    && Option.isSome (
      sameTypes
        Map.empty
        (fn.returnType
         :: List.map
           (fun (p : PackageFn.Parameter) -> p.typ)
           (NEList.toList fn.parameters))
        (bi.returnType :: List.map (fun (p : BuiltInParam) -> p.typ) bi.parameters)
    )

  match fn.body.instructions with
  | [ LoadVal(loadTo, DApplicable(AppNamedFn named))
      Apply(createTo, thingToApply, [], args) ] when
    loadTo = thingToApply
    && createTo = fn.body.resultIn
    && List.isEmpty named.argsSoFar
    && List.isEmpty named.typeArgs
    // The arguments must be the parameters, all of them, in order.
    && NEList.toList args = [ 0 .. NEList.length fn.parameters - 1 ]
    ->
    match named.name with
    | FQFnName.Builtin b ->
      match exeState.fns.builtIn.TryGetValue b with
      | true, bi when sameSignature bi -> ValueSome b
      | _ -> ValueNone
    | _ -> ValueNone
  | _ -> ValueNone

/// The builtin a package fn is a bare forwarder for, if it is one.
///
/// Most of the stdlib is `let f a b = Builtin.g a b`, which compiles to exactly two instructions: load
/// the builtin, apply it to the parameters in order. Calling such a fn the ordinary way pushes a frame
/// to run those two instructions, and that frame costs several times what the builtin inside it does.
/// Much of the stdlib is this shape, so much of any Dark program's call traffic is too.
///
/// Only forwarders whose signature is *identical* to the builtin's qualify. A wrapper that narrows
/// `List<'a>` to `List<TraceSummary>` is doing real work: its param types decide what is accepted, and
/// its return type is what `checkFrameReturnType` applies to the result. With the signatures equal,
/// running the builtin directly checks the same things against the same types.
let private thinWrapperOf
  (exeState : ExecutionState)
  (fn : PackageFn.PackageFn)
  : BuiltInFn voption =
  // Explicit byref, not `match ... with | true, v`, which allocates the tuple. Runs once per fn and
  // execution state, when its call data is built.
  let mutable cached = ValueNone
  let name =
    if thinWrapperCache.TryGetValue(fn.hash, &cached) then
      cached
    else
      let found = detectThinWrapper exeState fn
      thinWrapperCache[fn.hash] <- found
      found

  match name with
  | ValueNone -> ValueNone
  | ValueSome b ->
    // Against this execution state's table, never a remembered `BuiltInFn`.
    let mutable bi = Unchecked.defaultof<BuiltInFn>
    if exeState.fns.builtIn.TryGetValue(b, &bi) then ValueSome bi else ValueNone


/// If this parameter takes a callback, returns its index, its name and what the
/// callback should return. Otherwise `None`.
let private callbackParam
  (i : int)
  (name : string)
  (typ : TypeReference)
  : (struct (int * string * TypeReference)) option =
  match typ with
  | TFn(_, ret) -> Some(struct (i, name, ret))
  | _ -> None

/// The operator calls in <param instrs>, at the index of each one's `LoadVal`: a `LoadVal` of an
/// operator `FastOps` knows, straight followed by the `Apply` that calls it. That pair is what
/// `PT2RT` emits for `a + b`, and the `Apply` answers it with `tryFastOpDirect` before anything
/// else, so the drain can do the same from the registers and step past both
/// ("quickening": CPython rewrites its instructions this way when it loads them).
let private quicken (generation : int) (instrs : Instruction array) : QuickOps =
  let quickAt (i : int) : QuickOp =
    if i + 1 >= instrs.Length then
      null
    else
      match instrs[i], instrs[i + 1] with
      | LoadVal(fnReg, DApplicable(AppNamedFn fn)), Apply(dst, callee, [], args) when
        callee = fnReg
        && fn.access.IsNone
        && List.isEmpty fn.argsSoFar
        && List.isEmpty fn.typeArgs
        ->
        match fn.name with
        | FQFnName.TraitMethod { trait_ = Hash traitHash; method_ = methodName } ->
          match FastOps.quickTraitTag traitHash methodName with
          | ValueSome tag -> QuickOp(true, tag, args, dst)
          | ValueNone -> null
        | FQFnName.Builtin b ->
          match FastOps.byName.TryGetValue b with
          | true, tag -> QuickOp(false, tag, args, dst)
          | false, _ -> null
        | FQFnName.Package _ -> null
      | _ -> null
  let ops = Array.init instrs.Length quickAt
  QuickOps(generation, (if Array.forall isNull ops then Array.empty else ops))


/// The operator calls of a frame's instructions. Worked out when the function's or lambda's
/// `InstrData` was built, and worked out again, uncached, if the package refs have reloaded
/// since: the trait hashes, and so the tags, move with the stdlib.
let private quickOpsFor (instrData : InstrData) : QuickOp[] =
  let known = instrData.quick
  if known.Ops.Length = 0 then
    known.Ops
  else
    let generation = PackageRefs.currentGeneration ()
    if known.Generation = generation then
      known.Ops
    else
      (quicken generation instrData.instructions).Ops


/// The plain pure builtins (`isPlainPure`) <param instrs> call by name with nothing bound before
/// (`tryCallDirect`'s conditions), each at its `Apply`'s index, as `tryCallPlainBuiltin` would
/// find it in <param builtins>. Empty when there are none.
let private directCalls
  (builtins : Dictionary<FQFnName.Builtin, BuiltInFn>)
  (instrs : Instruction array)
  : DirectCall[] =
  let callAt (i : int) : DirectCall =
    if i = 0 then
      null
    else
      match instrs[i - 1], instrs[i] with
      | LoadVal(fnReg,
                (DApplicable(AppNamedFn({ name = FQFnName.Builtin b } as fn)) as loaded)),
        Apply(_, callee, [], args) when
        callee = fnReg
        && fn.access.IsNone
        && List.isEmpty fn.argsSoFar
        && List.isEmpty fn.typeArgs
        && List.isEmpty fn.boundImpls
        && TST.isEmpty fn.typeSymbolTable
        ->
        match Lookup.tryFindV b builtins with
        | ValueSome bi when
          NEList.length args = List.length bi.parameters && isPlainPure bi
          ->
          DirectCall(loaded, bi, builtins)
        | _ -> null
      | _ -> null
  let calls = Array.init instrs.Length callAt
  if Array.forall isNull calls then Array.empty else calls


/// <param t> with each alias in it, at any depth, replaced by what it names. `seen` stops an
/// alias whose target mentions itself, as a recursive type's field can.
let rec private withoutAliases
  (types : Types)
  (seen : Set<FQTypeName.FQTypeName>)
  (t : TypeReference)
  : TypeReference =
  let inner = withoutAliases types seen
  match t with
  | TCustomType({ resolved = Ok name } as written, args) when
    not (Set.contains name seen)
    ->
    match Types.find types name |> Option.map _.definition with
    | Some(TypeDeclaration.Alias _) ->
      withoutAliases types (Set.add name seen) (TypeReference.unwrapAlias types t)
    | _ -> TCustomType(written, List.map inner args)
  | TCustomType(written, args) -> TCustomType(written, List.map inner args)
  | TTuple(a, b, rest) -> TTuple(inner a, inner b, List.map inner rest)
  | TList item -> TList(inner item)
  | TDict(k, v) -> TDict(inner k, inner v)
  | TStream item -> TStream(inner item)
  | TFn(args, ret) -> TFn(NEList.map inner args, inner ret)
  | other -> other


/// Cached data needed to enter a package function. Built once per function to
/// avoid rebuilding its instructions and permission layers on every call.
let private packageFnCallData
  (exeState : ExecutionState)
  (fn : PackageFn.PackageFn)
  : PackageFnCallData =
  let mutable cached = Unchecked.defaultof<PackageFnCallData>
  if exeState.packageFnCallCache.TryGetValue(fn.hash, &cached) then
    cached
  else
    let instructions = List.toArray fn.body.instructions
    let thinWrapper = thinWrapperOf exeState fn
    let paramList = FreeTVars.paramsOfPackage fn
    // The parameters that take a callback. A named type, like `Check`, may be an
    // alias of a function type.
    let fnParams =
      fn.parameters
      |> NEList.toList
      |> List.indexed
      |> List.choose (fun (i, p) ->
        let typ =
          match p.typ with
          | TCustomType _ -> TypeReference.unwrapAlias exeState.types p.typ
          | t -> t
        callbackParam i p.name typ)
      |> Array.ofList
    let d : PackageFnCallData =
      { instrData =
          { instructions = instructions
            resultReg = fn.body.resultIn
            // A package function's frame carries the table that maps its instructions back to
            // the expressions they came from.
            symbols = fn.symbols
            quick = quicken (PackageRefs.currentGeneration ()) instructions
            directCalls = directCalls exeState.fns.builtIn instructions }
        policy = { owner = null; name = None; policy = None }
        freeTVars = FreeTVars.ofPackage fn
        paramList = paramList
        executionPoint = FreeTVars.packageExecutionPoint fn.hash
        checkedParams =
          paramList
          |> List.map (fun p ->
            { p with typ = withoutAliases exeState.types Set.empty p.typ })
        checkedReturnType = withoutAliases exeState.types Set.empty fn.returnType
        fnParams = fnParams
        thinWrapper = thinWrapper
        plainPure =
          match thinWrapper with
          | ValueSome biFn -> isPlainPure biFn
          | ValueNone -> false
        fastOpTag =
          match thinWrapper with
          | ValueSome biFn -> fastOpTagOf biFn.name
          | ValueNone -> ValueNone
        plainEntry =
          Array.isEmpty fnParams && thinWrapper.IsNone && List.isEmpty fn.bounds
        harmful =
          // The generation first, so a fold during the lookup leaves this stale, not wrong.
          let generation = exeState.fns.implGeneration ()
          struct (exeState.branchId,
                  generation,
                  exeState.fns.isHarmful exeState.branchId fn.hash)
        fn = fn }
    exeState.packageFnCallCache[fn.hash] <- d
    d


/// `isHarmful` for a fn called before: the answer worked out with its call data, while the branch
/// and the package generation are the ones it was worked out for.
let private isHarmfulHere
  (exeState : ExecutionState)
  (callData : PackageFnCallData)
  (pkg : FQFnName.Package)
  : bool =
  let struct (branch, generation, harmful) = callData.harmful
  if
    // By value: a state for the same branch can hold its own copy of the id.
    branch.Guid.Equals exeState.branchId.Guid
    && generation = exeState.fns.implGeneration ()
  then
    harmful
  else
    exeState.fns.isHarmful exeState.branchId pkg


/// The first non-bundled function establishes an invocation's approval.
/// Its helpers inherit that access; entering another function never adds grants.
let private packageEntryAccess
  (exeState : ExecutionState)
  (callData : PackageFnCallData)
  (named : ApplicableNamedFn)
  (hash : Hash)
  (applying : Permissions.Access)
  : Permissions.Access =
  let memo = callData.policy
  let policy =
    if
      System.Object.ReferenceEquals(memo.owner, exeState.packagePolicy)
      && (match memo.name, named.approvalName with
          | Some a, Some b -> System.String.Equals(a, b)
          | None, None -> true
          | _ -> false)
    then
      memo.policy
    else
      let policy = exeState.packagePolicy named.approvalName hash
      callData.policy <-
        { owner = box exeState.packagePolicy
          name = named.approvalName
          policy = policy }
      policy
  match policy with
  | None -> applying
  | Some policy ->
    let label = named.approvalName |> Option.defaultValue (string hash)
    Permissions.Access.enter label policy applying

/// The symbol table a package fn's frame starts with: the caller's, with the fn's own free type-vars
/// shadowed first, so the inner fn's `'a` is local to this call and not the outer's.
let private calleeTst
  (currentFrame : CallFrame)
  (implicitTypeParams : Set<string>)
  (newlyBound : TypeSymbolTable)
  : TypeSymbolTable =
  if Set.isEmpty implicitTypeParams && TST.isEmpty newlyBound then
    currentFrame.typeSymbolTable
  else
    let stripped =
      if Set.isEmpty implicitTypeParams then
        currentFrame.typeSymbolTable
      else
        implicitTypeParams
        |> Set.fold
          (fun m name -> removeIfPresent name m)
          currentFrame.typeSymbolTable
    TST.mergeFavoringRight stripped newlyBound

/// What the caller recorded for a fn's bounds, with any entry that defers to the CALLER's own type
/// param resolved against the caller's frame. That is what threads a bound through a generic that
/// calls another generic.
///
/// Almost every call in a program is into an unbounded fn, and the early-out keeps those exactly as
/// they were: the closure below captures the frame, so it is allocated per call, and `List.choose`
/// on an empty list would pay for it to do nothing.
let private calleeBoundImpls
  (currentFrame : CallFrame)
  (ctx : ApplyContext)
  : List<struct (string * FQTypeName.Package * string * FQFnName.Package)> =
  if List.isEmpty ctx.applicable.boundImpls then
    []
  else
    ctx.applicable.boundImpls
    |> List.choose (fun struct (param, trait_, method_, choice) ->
      match choice with
      | FQFnName.Chosen impl -> Some(struct (param, trait_, method_, impl))
      | FQFnName.FromTypeParam outer ->
        currentFrame.boundImpls
        |> List.tryPick (fun struct (op, ot, om, oimpl) ->
          if op = outer && ot = trait_ && om = method_ then
            Some(struct (param, trait_, method_, oimpl))
          else
            None)
      | FQFnName.Unknown -> None)

/// Mark the callbacks a package fn's frame was given with what they should return.
let private expectCallbackReturns
  (vm : VMState)
  (ctx : ApplyContext)
  (callData : PackageFnCallData)
  (frame : CallFrame)
  : unit =
  let fnParams = callData.fnParams
  if fnParams.Length > 0 then
    let fnName =
      match callData.executionPoint with
      | Function n -> n
      | _ -> ctx.applicable.name
    expectLambdaReturns
      vm
      fnName
      fnParams
      frame.registers
      frame.typeSymbolTable
      frame.id
      frame.depth

/// Whether the result of the `Apply` at <param i> - 1, in register <param cur>, is what the frame
/// returns: only copies of it and forward jumps come after, and they end with it in
/// <param resultReg>.
let rec private tailFrom
  (instrs : Instruction array)
  (i : int)
  (cur : Register)
  (resultReg : Register)
  : bool =
  if i >= instrs.Length then
    cur = resultReg
  else
    match instrs[i] with
    | CopyVal(copyTo, copyFrom) when copyFrom = cur ->
      tailFrom instrs (i + 1) copyTo resultReg
    | JumpBy n when n >= 0 -> tailFrom instrs (i + n + 1) cur resultReg
    | _ -> false

/// Tell the tracer of a call that runs again in <param frame> (the current one) rather than in a
/// frame of its own, as the push would have: under a new id, so each call is a frame of its own
/// to the tracer.
let private noteRunInPlace
  (exeState : ExecutionState)
  (vm : VMState)
  (frame : CallFrame)
  (args : List<Dval>)
  : unit =
  match frame.parent with
  | ValueSome(struct (parent, _, _)) ->
    frame.id <- nextFrameId vm
    exeState.tracing.storeFrameEntry frame.id parent.id frame.executionPoint args
  | ValueNone -> ()

/// Whether a call from <param frame> to its own fn or lambda, writing <param putResultIn>, can run
/// in the frame itself. The call has to be the frame's last act. A view (collecting values) and
/// detailed timing see a frame per call as before; a recording is told of each call as a push
/// would tell it (`noteRunInPlace`). A frame a builtin asked for has a continuation waiting on
/// its result, and a lambda's frame with a return check has one for each level, so neither does.
///
/// Deep recursion that is not a tail call still pushes a frame per level.
let inline private runsInPlace
  (exeState : ExecutionState)
  (vm : VMState)
  (frame : CallFrame)
  (putResultIn : Register)
  : bool =
  // The position first: a call of its own fn that is not the frame's last act, as each call in
  // `fib(n - 1) + fib(n - 2)` is, fails it at the next instruction.
  tailFrom
    frame.instrData.instructions
    (frame.programCounter + 1)
    putResultIn
    frame.instrData.resultReg
  && obj.ReferenceEquals(frame.continuation, null)
  && frame.parent.IsSome
  && frame.expectedLambdaReturn.IsNone
  && not exeState.tracing.collectExprValues
  && not (vm.stats.enabled && vm.stats.detailedTiming)

/// <param frame>'s registers, access, symbol table and bounds, set for running its own fn again
/// with <param allArgs> (`refillForTailCall`).
let private refill
  (exeState : ExecutionState)
  (vm : VMState)
  (frame : CallFrame)
  (fn : PackageFn.PackageFn)
  (access : Permissions.Access)
  (tst : TypeSymbolTable)
  (boundImpls :
    List<struct (string * FQTypeName.Package * string * FQFnName.Package)>)
  (allArgs : ArgSeq)
  : unit =
  if vm.stats.enabled then
    vm.stats.packageCallCount <- vm.stats.packageCallCount + 1L
    vm.stats.framePushCount <- vm.stats.framePushCount + 1L
  // The arguments are read from the registers about to be cleared, so out first, into the frame's
  // scratch buffer, which is then cleared so it holds nothing alive.
  let args = ArgSeq.toArrayFor frame allArgs
  if exeState.tracing.collectFrames then
    noteRunInPlace exeState vm frame (landedForTrace (List.ofArray args))
  if exeState.tracing.traceEffects then exeState.tracing.noteFunction fn.hash
  let regs = frame.registers
  // A loop, not a bulk copy: there are only a few, and the bulk copy's setup costs more.
  for i in 0 .. args.Length - 1 do
    Registers.set regs i args[i]
  System.Span<Dval>(regs).Slice(args.Length).Clear()
  System.Span<Dval>(args).Clear()
  frame.access <- access
  frame.typeSymbolTable <- tst
  frame.boundImpls <- boundImpls

/// A self tail call (`ApplyContext.inPlace`), run in the calling frame: it takes the call's
/// arguments, access, symbol table and bounds, and starts over. Its id, parent and place in
/// parent stay, so its result goes where the first call's would, and a callback check tied to
/// its id stays live. The return check, made once when the loop ends, is the one every level would
/// have made: the same fn, and a return type with no type variable for a level's table to change.
let private refillForTailCall
  (exeState : ExecutionState)
  (vm : VMState)
  (frame : CallFrame)
  (ctx : ApplyContext)
  (fn : PackageFn.PackageFn)
  (callData : PackageFnCallData)
  (implicitTypeParams : Set<string>)
  (newlyBound : TypeSymbolTable)
  (allArgs : ArgSeq)
  : PackageOutcome =
  refill
    exeState
    vm
    frame
    fn
    (packageEntryAccess exeState callData ctx.applicable fn.hash ctx.access)
    (calleeTst frame implicitTypeParams newlyBound)
    (calleeBoundImpls frame ctx)
    allArgs
  expectCallbackReturns vm ctx callData frame
  // The run loop sets the counter back to the start.
  PushFrame frame

/// The frame a call of <param callData>'s fn runs in, from the current frame: what every package
/// call that pushes a frame builds. The caller puts the arguments in its registers; the tracer is
/// handed <param traceArgs>, which only matter when it collects frames.
let private packageFrame
  (exeState : ExecutionState)
  (vm : VMState)
  (callData : PackageFnCallData)
  (access : Permissions.Access)
  (tst : TypeSymbolTable)
  (boundImpls :
    List<struct (string * FQTypeName.Package * string * FQFnName.Package)>)
  (putResultIn : Register)
  (returnPc : int)
  (traceArgs : List<Dval>)
  : CallFrame =
  let fn = callData.fn
  if vm.stats.enabled then
    let n = int64 (TST.count tst)
    vm.stats.tstSizeSum <- vm.stats.tstSizeSum + n
    if n > vm.stats.tstSizeMax then vm.stats.tstSizeMax <- n
  let newFrameId = nextFrameId vm
  // A lambda defined in this function is applied from somewhere else's frame, so its table
  // has to be somewhere both can reach. Entering the function is when it becomes known.
  if
    exeState.tracing.collectExprValues && not (Map.isEmpty fn.symbols.Value.lambdas)
  then
    for KeyValue(lambdaId, table) in fn.symbols.Value.lambdas do
      vm.lambdaSymbols[lambdaId] <- table
  if vm.stats.enabled then
    vm.stats.packageCallCount <- vm.stats.packageCallCount + 1L
    vm.stats.framePushCount <- vm.stats.framePushCount + 1L
    vm.stats.registersAllocated <-
      vm.stats.registersAllocated + int64 fn.body.registerCount
    if vm.stats.detailedTiming then
      vm.framePushTimestamps[newFrameId] <- Profiler.now ()
      let mutable open' = 0
      vm.openPackageFns.TryGetValue(fn.hash, &open') |> ignore<bool>
      vm.openPackageFns[fn.hash] <- open' + 1
  if exeState.tracing.collectFrames then
    exeState.tracing.storeFrameEntry
      newFrameId
      vm.currentFrame.id
      callData.executionPoint
      traceArgs
  // Names and time only, and only when something is recording: this is what lets `traces
  // calls <fn>` find the runs that went through a function, and say how long each spent in it,
  // where the call itself is not recorded. `popFrame` is the other half.
  if exeState.tracing.traceEffects then exeState.tracing.enterFunction fn.hash
  let frame =
    takeFrame
      vm
      fn.body.registerCount
      newFrameId
      (ValueSome(struct (vm.currentFrame, putResultIn, returnPc)))
      callData.executionPoint
      access
      callData.instrData
      (ValueSome callData.checkedReturnType)
      ValueNone
      tst
      boundImpls
  frame


/// Too many arguments for a package fn, too few, or exactly right -- in which case build the frame to
/// run it in.
///
/// Top-level rather than a local function, for the same reason as `completeBuiltin`: as a closure over
/// the values it needs, it was an allocation on every package call.
let private completePackage
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (ctx : ApplyContext)
  (fn : PackageFn.PackageFn)
  (callData : PackageFnCallData)
  (implicitTypeParams : Set<string>)
  (newlyBound : TypeSymbolTable)
  (allArgs : ArgSeq)
  (argCount : int)
  (paramCount : int)
  : PackageOutcome =
  let applicable = ctx.applicable
  if argCount > paramCount then
    RTE.Applications.TooManyArgsForFn(applicable.name, paramCount, argCount)
    |> RTE.Apply
    |> raiseRTE
  elif argCount < paramCount then
    RTE.Applications.TooFewArgsForFn(applicable.name, paramCount, argCount)
    |> RTE.Apply
    |> raiseRTE
  elif ctx.inPlace then
    refillForTailCall
      exeState
      vm
      currentFrame
      ctx
      fn
      callData
      implicitTypeParams
      newlyBound
      allArgs
  else
    let frameTstAlloc = allocNow vm
    let frameTst = calleeTst currentFrame implicitTypeParams newlyBound
    recordStage vm ApplyStage.PkgFrameTst frameTstAlloc
    let pkgFrameAlloc = allocNow vm
    let access =
      packageEntryAccess exeState callData ctx.applicable fn.hash ctx.access
    let frame =
      packageFrame
        exeState
        vm
        callData
        access
        frameTst
        (calleeBoundImpls currentFrame ctx)
        ctx.putResultIn
        ctx.returnPc
        (if exeState.tracing.collectFrames then
           landedForTrace (ArgSeq.toList allArgs)
         else
           [])
    ArgSeq.fill frame.registers allArgs
    expectCallbackReturns vm ctx callData frame
    recordStage vm ApplyStage.PkgFrame pkgFrameAlloc
    PushFrame frame


/// The method name a satisfied bound is remembered under in `implSelectionMemo`. No trait
/// method is called "", so it cannot collide with a dispatch entry, and it shares that memo's
/// lifetime and its `implGeneration` invalidation exactly.
[<Literal>]
let private boundMemoMethod = ""

/// Whether every bound on a fn is already known to hold for these type args, under the current
/// generation, so entry can skip proving them again. Proving one scans every candidate of the
/// trait, which on a bounded generic like `Stdlib.display` was most of the cost of each call.
/// False means "prove them": a miss, a stale entry, or a bound not yet seen.
let rec private boundsRemembered
  (exeState : ExecutionState)
  (generation : int)
  (bounds : List<Bound>)
  (tst : TypeSymbolTable)
  : bool =
  match bounds with
  | [] -> true
  | b :: rest ->
    // Nested rather than `match a, b with`: that pair is allocated on every call.
    let held =
      match b.trait_.trait_.resolved with
      | Ok(FQTraitName.Package traitHash) ->
        match TST.tryFind b.param tst with
        | ValueSome(ValueType.Known self) ->
          let mutable hit = Unchecked.defaultof<struct (int * FQFnName.Package)>
          exeState.fns.implSelectionMemo.TryGetValue(
            struct (exeState.branchId, traitHash, boundMemoMethod, self),
            &hit
          )
          && (let struct (g, _) = hit in g = generation)
        | _ -> true
      | _ -> true
    held && boundsRemembered exeState generation rest tst

/// `'a: Show` on a fn, checked when the fn is entered with every argument in
/// hand: each bound whose type param is bound to a Known type must have an impl
/// visible on this branch. Checked at the boundary, like the parameter types, so
/// `display 5` fails at that call and not somewhere inside `display`. A param
/// still Unknown here (an empty list) is left for the method call to sort out.
let private checkBoundsAtEntry
  (exeState : ExecutionState)
  (fn : PackageFn.PackageFn)
  (tst : TypeSymbolTable)
  : unit =
  fn.bounds
  |> List.iter (fun b ->
    match b.trait_.trait_.resolved, TST.tryFind b.param tst with
    | Ok(FQTraitName.Package traitHash), ValueSome(ValueType.Known self) ->
      // Read before the candidates, as dispatch does, so a fold in between cannot stamp a
      // stale answer with the new generation.
      let generation = exeState.fns.implGeneration ()
      let candidates = exeState.fns.implCandidates exeState.branchId traitHash
      match Traits.select candidates self with
      | Traits.Selected c ->
        exeState.fns.implSelectionMemo[struct (exeState.branchId,
                                               traitHash,
                                               boundMemoMethod,
                                               self)] <-
          struct (generation, c.source)
        ()
      | Traits.NoImpl ->
        RTE.Trait(
          RTE.Traits.MissingImpl(
            FQTraitName.Package traitHash,
            ValueType.Known self
          )
        )
        |> raiseRTE
      | Traits.Ambiguous cs ->
        RTE.Trait(
          RTE.Traits.DispatchAmbiguous(
            FQTraitName.Package traitHash,
            ValueType.Known self,
            cs |> List.map (fun c -> c.source)
          )
        )
        |> raiseRTE
    | _ -> ())

/// Everything after the explicit type args are resolved. See `callPackage`.
let private callPackageViaFrame
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (ctx : ApplyContext)
  (fn : PackageFn.PackageFn)
  (callData : PackageFnCallData)
  (resolvedExplicitTypeArgsVT : List<ValueType>)
  : PackageOutcome =
  let applicable = ctx.applicable
  let newArgDvals = ctx.args
  let mutable tst = ctx.tst

  // Step 2: shadow this fn's free type-vars in the inherited TST. Each fn's TVariables are scoped to
  // that fn; without shadowing, an outer fn's `'a := X` would silently constrain a nested fn's
  // unrelated `'a`.
  let pkgShadowAlloc = allocNow vm
  // Used to strip names from `tst` here and from the parent's table when building `frameTst` below.
  // Both empty means both strips are no-ops, so don't compute it.
  let fnFreeTVars = callData.freeTVars
  let implicitTypeParams : Set<string> =
    if TST.isEmpty tst && TST.isEmpty currentFrame.typeSymbolTable then
      Set.empty
    else
      fnFreeTVars
  if not (Set.isEmpty implicitTypeParams) then
    tst <- implicitTypeParams |> Set.fold (fun m name -> removeIfPresent name m) tst

  // Step 3: bind the (already-resolved) explicit type args into the freshly-shadowed tst. Explicit args
  // win over inferred bindings filled in below. If the caller omitted type args, leave the typeParams
  // unbound for inference.
  let explicitlyBound =
    if List.isEmpty resolvedExplicitTypeArgsVT then
      TST.empty
    else
      List.zip fn.typeParams resolvedExplicitTypeArgsVT |> TST.ofList
  if not (TST.isEmpty explicitlyBound) then
    tst <- TST.mergeFavoringRight tst explicitlyBound
  recordStage vm ApplyStage.PkgTstShadow pkgShadowAlloc

  // Pre-compute allArgs so inference runs BEFORE typeCheckParams. Otherwise the type check runs against
  // a TST that doesn't yet know `'a := whatever`.
  let allArgs = ArgSeq.withPrior applicable.argsSoFar newArgDvals

  let paramCount = NEList.length fn.parameters
  let argCount = ArgSeq.count allArgs

  // Step 4: infer type-variable bindings from arg ValueTypes for any TVariables in the param types not
  // bound by explicit type args. Lets wrappers of the shape
  //   let f (x: List<'a>) : Stream<'a> = Builtin.fromList<'a> x
  // work without callers passing explicit type args. See [inferTVarsFromArg] for the unification rules.
  let pkgInferAlloc = allocNow vm
  let newlyBound =
    // A fn with no free type-vars has nothing to infer, and this is the majority of them. Skipping the
    // walk skips a `Dval.toValueType` per argument, which builds a ValueType tree only to throw away.
    if argCount = 0 || Set.isEmpty fnFreeTVars then
      explicitlyBound
    else
      // Lockstep walk, no projected list and no zip pairs.
      let rec inferPkg acc (ps : List<PackageFn.Parameter>) (args : ArgSeq) =
        match ps with
        | [] -> acc
        | p :: pRest ->
          match ArgSeq.uncons args with
          | ValueNone -> acc
          | ValueSome(struct (a, aRest)) ->
            inferPkg (inferTVarsFromDval acc p.typ a) pRest aRest
      inferPkg explicitlyBound callData.paramList allArgs
  if not (TST.isEmpty newlyBound) then
    tst <- TST.mergeFavoringRight tst newlyBound
  recordStage vm ApplyStage.PkgInfer pkgInferAlloc


  // Step 5: type-check params against the fully-resolved tst. Lockstep walk, no indexed-triple list and
  // no zip.
  let pkgTcAlloc = allocNow vm
  let alreadyApplied = List.length applicable.argsSoFar
  let pkgParams = callData.checkedParams |> List.skip alreadyApplied
  recordStage vm ApplyStage.PkgTypeCheckArgs pkgTcAlloc

  let pkgTcRunAlloc = allocNow vm
  let struct (pkgNextI, pkgRestPs, pkgRestArgs, pkgTst) =
    checkPkgParams exeState.types alreadyApplied pkgParams newArgDvals tst
  tst <- pkgTst
  recordStage vm ApplyStage.PkgTypeCheckRun pkgTcRunAlloc

  // What the quick check left: parameters whose check needs the type store. Checked against the
  // written types, so a failure names what the fn declared.
  let tst =
    if List.isEmpty pkgRestPs || ArgSeq.isEmpty pkgRestArgs then
      tst
    else
      checkPkgParamsRest
        exeState
        vm
        applicable.name
        tst
        pkgNextI
        (List.skip pkgNextI callData.paramList)
        (ArgSeq.toList pkgRestArgs)

  // A bounded fn: the bounds are part of the declared parameter types, checked here at entry like
  // the parameter types just above, unless every one was already proved for these type args.
  if
    not (List.isEmpty fn.bounds)
    && argCount >= paramCount
    && not (boundsRemembered exeState (exeState.fns.implGeneration ()) fn.bounds tst)
  then
    checkBoundsAtEntry exeState fn tst

  completePackage
    exeState
    vm
    currentFrame
    ctx
    fn
    callData
    implicitTypeParams
    newlyBound
    allArgs
    argCount
    paramCount


/// Run a package-fn call whose explicit type args are resolved.
let private callPackageResolved
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (ctx : ApplyContext)
  (callData : PackageFnCallData)
  (resolvedExplicitTypeArgsVT : List<ValueType>)
  : PackageOutcome =
  let fn = callData.fn
  // A bare forwarder to a builtin of the same signature runs that builtin here, instead of pushing a
  // frame whose whole job is to run the two instructions that would.
  match callData.thinWrapper with
  // `collectExprValues`: not while something is watching. Eliding a forwarder skips its frame,
  // and the frame is how a reader knows a lambda was passed to `List.map` rather than to
  // `List.fold`. The same guard is on the early elision above.
  | ValueSome biFn when
    List.isEmpty ctx.applicable.argsSoFar
    && List.isEmpty resolvedExplicitTypeArgsVT
    && ArgSeq.count ctx.args = NEList.length fn.parameters
    && not exeState.tracing.collectExprValues
    // A read in flight goes through the frame, which parks on it.
    && not (argsHoldPromise ctx)
    ->
    // Counted as a package call, since one happened. `framePushCount` is deliberately not bumped:
    // the gap between the two counters is what elision saves.
    if vm.stats.enabled then
      vm.stats.packageCallCount <- vm.stats.packageCallCount + 1L
    // The run still WENT THROUGH this function, so the index that answers "which functions did
    // this trace run" has to say so. Skipping a frame is an optimisation; disappearing from the
    // trace is a lie, and it took `List.map` out of every recorded trace the moment eliding
    // started working.
    if exeState.tracing.traceEffects then exeState.tracing.noteFunction fn.hash
    // Entering the wrapper, frame or not: its invocation grants and restrictions
    // apply to the builtin it forwards to, and to any callback that builtin
    // applies. This also caches the call data, which is what lets the early
    // elision in the `Apply` handler do the same without fetching the fn.
    let entryAccess =
      packageEntryAccess exeState callData ctx.applicable fn.hash ctx.access
    // The elided builtin reads `vm.activeAccess`, and nothing else on this
    // path writes it.
    vm.activeAccess <- entryAccess
    callBuiltinResolved
      exeState
      vm
      currentFrame
      { ctx with access = entryAccess }
      biFn
      []
    |> Completed
  | _ ->
    callPackageViaFrame
      exeState
      vm
      currentFrame
      ctx
      fn
      callData
      resolvedExplicitTypeArgsVT


/// Run a package-fn call, resolving its explicit type args first.
let private callPackageWith
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (ctx : ApplyContext)
  (callData : PackageFnCallData)
  : PackageOutcome =
  let fn = callData.fn
  resolveTypeArgs exeState ctx.applicable.name (List.length fn.typeParams) ctx
  |> callPackageResolved exeState vm currentFrame ctx callData

/// `callPackageWith` for a fn just fetched.
let private callPackage
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (ctx : ApplyContext)
  (fn : PackageFn.PackageFn)
  : PackageOutcome =
  callPackageWith exeState vm currentFrame ctx (packageFnCallData exeState fn)




/// Detects the compiled direct-call pattern `LoadVal; Apply`.
/// Direct calls use the current frame's access; function values that escape
/// capture it so they remain authorized when called later.
let inline private consumedByNextApply
  (instructions : Instruction array)
  (pc : int)
  (reg : Register)
  : bool =
  pc + 1 < instructions.Length
  && (match instructions[pc + 1] with
      | Apply(_, thingToCallReg, _, _) -> thingToCallReg = reg
      | _ -> false)


/// Reads in flight, handed back as promises (`docs/processes.md`, "Reads are concurrent").
///
/// A builtin call that is a read (`callReadsOnly`) and whose result is not ready
/// when it returns, gives the calling frame a `DPromise` instead of parking the process. The
/// process runs on; the first instruction that inspects, stores or passes the value forces it, and
/// so does the end of the run. Writes are never deferred, so they keep program order.
module Promises =
  /// At most this many reads in flight per OS process; past it a read is awaited in program order,
  /// so a map over a hundred thousand urls does not open a hundred thousand sockets.
  /// A fixed bound, not a setting: past it the program is already saturating whatever it reads
  /// from, and a knob nobody would know how to set is not a knob.
  let maxInflight = 256

  let mutable private inflight = 0

  /// A promise for `call`, which has not finished, if there is room for one more. `ValueNone`
  /// says await it in program order instead.
  let tryMake
    (vm : VMState)
    (frame : CallFrame)
    (fn : FQFnName.FQFnName)
    (task : Task<Dval>)
    : Dval voption =
    if Interlocked.Increment &inflight > maxInflight then
      Interlocked.Decrement &inflight |> ignore<int>
      ValueNone
    else
      Interlocked.Increment &vm.inflight |> ignore<int>
      task.ContinueWith(
        (fun (_ : Task<Dval>) ->
          Interlocked.Decrement &inflight |> ignore<int>
          Interlocked.Decrement &vm.inflight |> ignore<int>),
        TaskContinuationOptions.ExecuteSynchronously
      )
      |> ignore<Task>
      let p = Promise(task, fn, frame.executionPoint)
      if isNull vm.pendingReads then vm.pendingReads <- ResizeArray()
      vm.pendingReads.Add p
      ValueSome(DPromise p)

  /// The first read of the run that has not landed well: still in flight, or failed. Landed
  /// reads are forgotten on the way, so the list only ever holds what is still owed.
  let outstanding (vm : VMState) : voption<Promise> =
    if isNull vm.pendingReads then
      ValueNone
    else
      vm.pendingReads.RemoveAll(fun p -> p.Task.IsCompletedSuccessfully)
      |> ignore<int>
      if vm.pendingReads.Count = 0 then ValueNone else ValueSome vm.pendingReads[0]

  /// Settle the promise in `reg`: a landed one is replaced by its value, so the instruction reads
  /// a plain value on its next try, and null comes back; one still in flight comes back as its
  /// task, for the caller to park on; a failed one raises here, at the force point, with the read
  /// and where it was called from added below the stack.
  let settle
    (vm : VMState)
    (registers : Dval[])
    (reg : Register)
    (p : Promise)
    : Task<Dval> =
    let t = p.Task
    if t.IsCompletedSuccessfully then
      Registers.set registers reg t.Result
      null
    elif t.IsCompleted then
      raiseReadFailure vm p t
    else
      t


/// Ask the interpreter to apply `applicable` to `args` in this VM, as a frame of its own, and to
/// hand the result to `next`; `next` answers the builtin's result or asks again. For a builtin
/// that takes a callable (`List.map`, `List.filter`, ...): the lambda then runs where `ps` can
/// see it, the budget can preempt it and a read in it can park the process, rather than on a
/// VM of its own through `Execution.executeApplicable`. Call it and return
/// what it returns; the value it hands back is a placeholder the interpreter never uses.
let requestApply
  (vm : VMState)
  (applicable : Applicable)
  (arg : Dval)
  (second : Dval voption)
  (next : Dval -> Dval)
  : Dval =
  vm.pendingApplicable <- applicable
  vm.pendingArg <- arg
  vm.pendingSecond <- second
  vm.pendingNext <- next
  DUnit

/// Apply `lambda` to `args` once the reads its patterns look at have landed: a request made
/// after the wait, under `access`, which `drive` begins. The process parks on the wait.
let private landThenRequest
  (vm : VMState)
  (pats : List<LetPattern>)
  (lambda : ApplicableLambda)
  (access : Permissions.Access)
  (args : List<Dval>)
  (next : Dval -> Dval)
  : Dval =
  let asIs i dv =
    match List.tryItem i pats with
    | Some pat when letNeedsValue pat dv -> ValueNone
    | _ -> ValueSome dv
  let rec tryLand () =
    let struct (landed, wait) = landWhere vm asIs 0 [] args
    if not (isNull wait) then
      afterLanding wait tryLand
    else
      vm.activeAccess <- access
      match landed with
      | [ first ] -> requestApply vm (AppLambda lambda) first ValueNone next
      | [ first; second ] ->
        requestApply vm (AppLambda lambda) first (ValueSome second) next
      | _ ->
        Exception.raiseInternal
          "a callable was requested with no arguments or more than two"
          []
  tryLand ()



/// What an `Apply` still needs, after everything that could be done synchronously has been.
/// A reference union: its cases without data are shared singletons, so the common answers
/// allocate nothing, and returning one copies a pointer rather than a struct of every case's fields.
type private ApplyOutcome =
  /// Finished. Nothing to await.
  | ApplyDone
  /// A builtin that had to wait. Its result goes in this register.
  | AwaitBuiltin of bCall : Task<Dval> * bReg : Register
  /// An operand is a read still in flight. Park on it, write its value into this register, and
  /// run the same instruction again.
  | AwaitForce of fTask : Task<Dval> * fReg : Register
  /// An operand was a read that has landed: its value is in the register now. Run the same
  /// instruction again.
  | ApplyRetry
  /// A builtin's apply request is mid-chain and its continuation is waiting on something. When
  /// `cTask` completes, `drive` it on: the value goes to the register at `cReg` (and the frame's
  /// counter to `cPc`), or a further frame is pushed.
  | AwaitContinuation of
    cTask : Task<Dval> *
    cReg : Register *
    cPc : int *
    cNext : (Dval -> Dval) *
    cFinish : (Dval -> unit)

  /// Spelled out rather than compared with `=`: a `Task` doesn't support equality, so neither does this.
  member this.IsDone =
    match this with
    | ApplyDone -> true
    | _ -> false


// == Trait dispatch ==
//
// `Show.show x` names a method, not a body. Finding the body is a lookup by the SELF type
// (explicit type arg, then the self argument's runtime type, then the caller's own bound
// through its type symbol table), then `Traits.select` over the branch's impls of the
// trait. The method's fn hash comes straight off the candidate: an impl is a record of
// named fns, indexed once, never evaluated here.

/// Which of a trait method's parameters is typed with the trait's self param, if any.
let private traitSelfArgIndex
  (trait_ : Trait.Trait)
  (methodName : string)
  : Option<int> =
  let selfParam = trait_.typeParams.head
  trait_.methods
  |> NEList.toList
  |> List.tryPick (fun m ->
    if m.name = methodName then
      m.parameters
      |> NEList.toList
      |> List.tryFindIndex (fun p ->
        match p.typ with
        | TVariable v -> v = selfParam
        | _ -> false)
    else
      None)

/// Which argument of a trait method is the self one, by (trait, method). A trait
/// is its content hash, so this never goes stale; filled by `resolveTraitMethod`,
/// read by the apply fast path.
let private traitSelfIndexMemo
  : System.Collections.Concurrent.ConcurrentDictionary<struct (Hash * string), int> =
  System.Collections.Concurrent.ConcurrentDictionary(
    { new System.Collections.Generic.IEqualityComparer<struct (Hash * string)> with
        member _.Equals(struct (Hash h1, m1), struct (Hash h2, m2)) =
          System.String.Equals(h1, h2) && System.String.Equals(m1, m2)
        member _.GetHashCode(struct (Hash h, m)) = contentHashCode h ^^^ m.Length }
  )

/// The fn hash that implements `traitHash.methodName` for this call, or the RTE
/// saying why none could be picked. A selection made here is remembered on the
/// package manager (`implSelectionMemo`) for the apply fast path.
let private resolveTraitMethod
  (exeState : ExecutionState)
  (currentFrame : CallFrame)
  (traitHash : FQTypeName.Package)
  (methodName : string)
  (typeArgs : List<TypeReference>)
  (tst : TypeSymbolTable)
  (args : List<Dval>)
  : FQFnName.Package =
  let traitName = FQTraitName.Package traitHash
  let decl = exeState.traits.trait_ traitHash
  let decl =
    match decl with
    | Some t -> t
    | None -> RTE.Trait(RTE.Traits.TraitNotFound traitName) |> raiseRTE

  // 1. explicit type args
  let explicitSelf =
    match typeArgs with
    | t :: _ ->
      let vt = TypeReference.toVT exeState.types tst t
      match vt with
      | ValueType.Known kt -> Some kt
      | ValueType.Unknown -> None
    | [] -> None

  // 2. the self-positioned argument
  let argSelf =
    match explicitSelf with
    | Some _ -> explicitSelf
    | None ->
      match traitSelfArgIndex decl methodName with
      | Some i ->
        traitSelfIndexMemo[struct (traitHash, methodName)] <- i
        if i < List.length args then
          match Dval.toValueType (List.item i args) with
          | ValueType.Known kt -> Some kt
          | ValueType.Unknown -> None
        else
          None
      | None -> None

  // 3. the caller's bound on this trait, through its type symbol table
  let boundSelf =
    match argSelf with
    | Some _ -> argSelf
    | None ->
      match currentFrame.executionPoint with
      | Function(FQFnName.Package callerHash) ->
        match exeState.fns.package callerHash with
        | Some caller ->
          caller.bounds
          |> List.tryPick (fun b ->
            match b.trait_.trait_.resolved with
            | Ok(FQTraitName.Package t) when t = traitHash ->
              match TST.tryFind b.param tst with
              | ValueSome(ValueType.Known kt) -> Some kt
              | _ -> None
            | _ -> None)
        | None -> None
      | _ -> None

  let self =
    match boundSelf with
    | Some kt -> kt
    | None ->
      RTE.Trait(RTE.Traits.SelfTypeUnknown(traitName, methodName)) |> raiseRTE

  // Read before the candidates, so a fold in between cannot stamp a stale
  // selection with the new generation.
  let generation = exeState.fns.implGeneration ()
  let candidates = exeState.fns.implCandidates exeState.branchId traitHash
  match Traits.select candidates self with
  | Traits.Selected c ->
    match Map.tryFind methodName c.methods with
    | Some fnHash ->
      exeState.fns.implSelectionMemo[struct (exeState.branchId,
                                             traitHash,
                                             methodName,
                                             self)] <- struct (generation, fnHash)
      fnHash
    | None -> RTE.Trait(RTE.Traits.NoSuchMethod(traitName, methodName)) |> raiseRTE
  | Traits.NoImpl when
    methodName = "display" && traitHash = Hash(PackageRefs.Trait.Stdlib.display ())
    ->
    // A string interpolation of a type with no Display shows it as `inspect` does. The
    // at-rest check refuses any other call of `display` on such a type.
    Hash(PackageRefs.Fn.Stdlib.inspect ())
  | Traits.NoImpl ->
    RTE.Trait(RTE.Traits.MissingImpl(traitName, ValueType.Known self)) |> raiseRTE
  | Traits.Ambiguous cs ->
    RTE.Trait(
      RTE.Traits.DispatchAmbiguous(
        traitName,
        ValueType.Known self,
        cs |> List.map (fun c -> c.source)
      )
    )
    |> raiseRTE

/// The implementation to call, from the three states the save can record.
///
/// `Chosen` is the ordinary case and the cheap one. `FromTypeParam` reads the frame the CALLER
/// filled (`CallFrame.boundImpls`), so a call inside a bounded generic runs what its caller's
/// type argument implied rather than whatever the store holds now. `ValueNone` means nothing was
/// recorded and the call has to be resolved here, which is the only path that asks the store.
let inline private recordedImpl
  (currentFrame : CallFrame)
  (tm : FQFnName.TraitMethod)
  : FQFnName.Package voption =
  match tm.implFn with
  | FQFnName.Chosen implFn -> ValueSome implFn
  | FQFnName.FromTypeParam param ->
    let rec find
      (entries :
        List<struct (string * FQTypeName.Package * string * FQFnName.Package)>)
      =
      match entries with
      | [] -> ValueNone
      | struct (p, t, m, impl) :: rest ->
        if p = param && t = tm.trait_ && m = tm.method_ then
          ValueSome impl
        else
          find rest
    find currentFrame.boundImpls
  | FQFnName.Unknown -> ValueNone

/// The access a trait implementation runs with. One the save chose belongs to the calling code;
/// one the caller chose, by a type argument or the value it passed, runs like its callback would.
let private implAccess
  (tm : FQFnName.TraitMethod)
  (access : Permissions.Access)
  : Permissions.Access =
  match tm.implFn with
  | FQFnName.Chosen _ -> access
  | FQFnName.FromTypeParam _
  | FQFnName.Unknown -> Permissions.Access.forCallersCode access

/// The symbol table a named fn value runs under. One that escaped as a value (it has `access`)
/// took its maker's table with it, so its `'a` is the maker's, not that of whoever calls it.
let inline private namedFnTst
  (frameTst : TypeSymbolTable)
  (named : ApplicableNamedFn)
  : TypeSymbolTable =
  if named.access.IsSome then named.typeSymbolTable else frameTst


/// Whether a cached execution point says the lambda was written where this one was.
/// It always does, unless one of them was loaded from storage and doesn't know.
let private sameWrittenIn
  (cached : ExecutionPoint)
  (writtenIn : ExecutionPoint voption)
  : bool =
  match cached with
  | Lambda(_, _, Some w) ->
    (match writtenIn with
     | ValueSome w' -> System.Object.ReferenceEquals(w, w') || w = w'
     | ValueNone -> false)
  | Lambda(_, _, None) -> writtenIn.IsNone
  | _ -> false

/// How many lambdas a VM's per-lambda memos hold before they start over. Code evaluated per
/// request makes new lambdas forever, and a pooled VM, which lives as long as its thread, would
/// keep every one.
[<Literal>]
let lambdaMemoMax = 1024

/// The instructions a lambda's frame runs. Same shared InstrData the per-VM cache holds; this is a
/// reference to it, not a copy.
let private lambdaInstrDataFor
  (exeState : ExecutionState)
  (vm : VMState)
  (exprId : id)
  (foundLambda : LambdaImpl)
  : InstrData =
  // `TryGetValue` rather than `Map.tryFind`, which allocates a `Some` on every hit.
  let mutable hit = Unchecked.defaultof<struct (LambdaImpl * InstrData)>
  let found = vm.lambdaInstrDataCache.TryGetValue(exprId, &hit)
  let struct (builtFrom, cachedData) = hit
  // An entry from another impl with this id is an older version of the same fn (an edit keeps
  // expression ids), so it would run the old body.
  if found && obj.ReferenceEquals(builtFrom, foundLambda) then
    cachedData
  else
    let instructions = List.toArray foundLambda.instructions.instructions
    let d : InstrData =
      { instructions = instructions
        resultReg = foundLambda.instructions.resultIn
        // The lambda's OWN table. Its body is its own instruction list with its own program
        // counter, so the enclosing function's indices do not reach it, and without this
        // every value inside a loop is lost.
        //
        // From the VM rather than from the current frame: the frame applying a lambda is
        // whatever was passed it (`List.map`'s), not the one that defined it.
        symbols =
          lazy
            { exprAt =
                match vm.lambdaSymbols.TryGetValue exprId with
                | true, table -> table
                | false, _ -> Map.empty
              lambdas = Map.empty }
        quick = quicken (PackageRefs.currentGeneration ()) instructions
        directCalls = directCalls exeState.fns.builtIn instructions }
    if vm.lambdaInstrDataCache.Count >= lambdaMemoMax then
      vm.lambdaInstrDataCache.Clear()
    vm.lambdaInstrDataCache[exprId] <- struct (foundLambda, d)
    d

/// Push the frame for applying `appLambda` to `allArgs` (a full application, checked by the
/// caller), from `currentFrame`, with `access` (the applying frame's, narrowed by the lambda's
/// capture). What the `Apply` instruction does for a lambda, and what a builtin's apply request
/// does for one (`beginRequest`). Inlined: it is the whole cost of a lambda call.
let inline private pushLambdaFrame
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (putResultIn : Register)
  (appLambda : ApplicableLambda)
  (foundLambda : LambdaImpl)
  (exprId : id)
  (allArgs : ArgSeq)
  (access : Permissions.Access)
  : CallFrame =
  let lambdaFrameAlloc = allocNow vm
  // Hoisted out of the record expression so each piece can be bracketed separately: as one
  // expression, `lambda.frame` reports a single total with no way to attribute it.
  let lambdaTstAlloc = allocNow vm
  let lambdaTst = appLambda.typeSymbolTable
  recordStage vm ApplyStage.LambdaTst lambdaTstAlloc

  let lambdaEpAlloc = allocNow vm
  let parentEp = currentFrame.executionPoint
  // The `ExecutionPoint` a lambda body runs under is a pure function of (calling frame's
  // execution point, lambda's expression id), and both repeat: a lambda in a loop is called
  // from the same function over and over. Rebuilding it per call is nearly everything a lambda
  // application allocates, so it is memoized.
  //
  // Keyed on the expression id, holding the parent it was derived from. A single last-value slot
  // is not enough: `List.map` alternates between its own recursion and the caller's lambda, so
  // two expression ids interleave and a one-entry cache misses every time. A memo that thrashes
  // looks like a memo that does not help -- check the hit rate, not just the total.
  //
  // The cached point also says where the lambda was written (`sameWrittenIn`).
  let lambdaEp =
    let mutable hit = Unchecked.defaultof<struct (ExecutionPoint * ExecutionPoint)>
    if
      vm.lambdaEpCache.TryGetValue(exprId, &hit)
      && (let struct (cachedParent, cachedEp) = hit
          System.Object.ReferenceEquals(cachedParent, parentEp)
          && sameWrittenIn cachedEp appLambda.writtenIn)
    then
      let struct (_, ep) = hit
      ep
    else
      let writtenIn =
        match appLambda.writtenIn with
        | ValueSome w -> Some w
        | ValueNone -> None
      let ep = Lambda(parentEp, exprId, writtenIn)
      if vm.lambdaEpCache.Count >= lambdaMemoMax then vm.lambdaEpCache.Clear()
      vm.lambdaEpCache[exprId] <- struct (parentEp, ep)
      ep
  recordStage vm ApplyStage.LambdaExecPoint lambdaEpAlloc

  // Resolved here so the loop never has to look it up.
  let lambdaInstrData = lambdaInstrDataFor exeState vm exprId foundLambda

  let newFrame =
    takeFrame
      vm
      foundLambda.instructions.registerCount
      (nextFrameId vm)
      (ValueSome(
        struct (vm.currentFrame, putResultIn, currentFrame.programCounter + 1)
      ))
      lambdaEp
      access
      lambdaInstrData
      ValueNone
      (liveExpectation vm appLambda.expectedReturn)
      lambdaTst
      // A lambda body is part of the item that wrote it, so a trait call in it defers to
      // the same type params the enclosing frame resolved.
      currentFrame.boundImpls

  let lambdaRegsAlloc = allocNow vm
  if vm.stats.enabled then
    vm.stats.registersAllocated <-
      vm.stats.registersAllocated + int64 foundLambda.instructions.registerCount
  let r = newFrame.registers

  // extract and copy over the args
  bindLambdaParams vm r foundLambda.patterns allArgs

  // copy over closed registers
  assignRegisters r appLambda.closedRegisters

  // Put the lambda itself in the self register so the body can call itself.
  match foundLambda.selfRegister with
  | Some selfReg -> r[selfReg] <- DApplicable(AppLambda appLambda)
  | None -> ()
  recordStage vm ApplyStage.LambdaRegisters lambdaRegsAlloc

  recordStage vm ApplyStage.LambdaFrame lambdaFrameAlloc
  if vm.stats.enabled then vm.stats.framePushCount <- vm.stats.framePushCount + 1L
  if exeState.tracing.collectFrames then
    exeState.tracing.storeFrameEntry
      newFrame.id
      vm.currentFrame.id
      newFrame.executionPoint
      (landedForTrace (ArgSeq.toList allArgs))
  vm.frameToPush <- ValueSome newFrame
  newFrame


/// How many calls may wait to return at once. Frames live on the heap, so without a limit a
/// recursion with no way out eats memory until the machine gives (~600 B a frame). Tail calls
/// reuse their frame and never count.
let maxCallDepth = 1_000_000

/// Record <param frame> in `VMState.stackAt` at its depth, as it becomes the current frame.
/// `stackAt` never grows past `maxCallDepth`, so the limit costs nothing on the usual path.
let inline private noteOnStack (vm : VMState) (frame : CallFrame) : unit =
  let d = frame.depth
  if d >= vm.stackAt.Length then
    if d >= maxCallDepth then raiseRTE (RTE.CallsTooDeep(int64 maxCallDepth))
    let grown =
      Array.create (min maxCallDepth (max (d + 1) (vm.stackAt.Length * 2))) frame
    System.Array.Copy(vm.stackAt, grown, vm.stackAt.Length)
    vm.stackAt <- grown
  vm.stackAt[d] <- frame

/// Make a freshly built frame the current one.
let inline private pushFrame (vm : VMState) (frame : CallFrame) : unit =
  noteOnStack vm frame
  vm.currentFrame <- frame

/// The package fn `pkg`, or the runtime error that there is none.
let private packageFn
  (exeState : ExecutionState)
  (pkg : FQFnName.Package)
  : PackageFn.PackageFn =
  match exeState.fns.package pkg with
  | Some fn -> fn
  | None -> RTE.FnNotFound(FQFnName.Package pkg) |> raiseRTE

/// The builtin `b`, or the runtime error that there is none.
let private builtinFn
  (exeState : ExecutionState)
  (b : FQFnName.Builtin)
  : BuiltInFn =
  // `TryGetValue` rather than `Map.find`, which allocates a `Some` on every hit. F#'s Map
  // implements IDictionary, so the byref overload is available here too.
  let mutable found = Unchecked.defaultof<BuiltInFn>
  if exeState.fns.builtIn.TryGetValue(b, &found) then
    found
  else
    RTE.FnNotFound(FQFnName.Builtin b) |> raiseRTE

/// Whether <param args> fit <param ps> one for one with nothing to bind (`argsFitParams`, for a
/// list).
let rec private argListFitsParams
  (tst : TypeSymbolTable)
  (ps : List<PackageFn.Parameter>)
  (args : List<Dval>)
  : bool =
  match ps, args with
  | [], [] -> true
  | p :: pRest, a :: aRest ->
    TypeChecker.argFitsWithNothingToBind tst p.typ a
    && argListFitsParams tst pRest aRest
  | _ -> false

/// The type variables <param args> bind (`inferPkgRegs`, for a list).
let rec private inferPkgArgList
  (acc : TypeSymbolTable)
  (ps : List<PackageFn.Parameter>)
  (args : List<Dval>)
  : TypeSymbolTable =
  match ps, args with
  | p :: pRest, a :: aRest ->
    inferPkgArgList (inferTVarsFromDval acc p.typ a) pRest aRest
  | _ -> acc

/// A builtin's request (`List.map(xs, f)`) to apply a package fn already called once, with
/// nothing to it but its arguments, on the terms `tryCallKnown` has for a call from the run loop:
/// its frame is built straight from <param args>. `ValueNone`, with nothing done, for anything
/// else, which takes the general path.
let private tryRequestKnown
  (exeState : ExecutionState)
  (vm : VMState)
  (caller : CallFrame)
  (reg : Register)
  (pcAfter : int)
  (named : ApplicableNamedFn)
  (pkg : FQFnName.Package)
  (access : Permissions.Access)
  (args : List<Dval>)
  : CallFrame voption =
  let mutable callData = Unchecked.defaultof<PackageFnCallData>
  if
    vm.stats.enabled
    || exeState.tracing.collectExprValues
    || not (List.isEmpty named.argsSoFar)
    || not (List.isEmpty named.typeArgs)
    || not (TST.isEmpty named.typeSymbolTable)
    || List.exists Pending.isPromise args
    || not (exeState.packageFnCallCache.TryGetValue(pkg, &callData))
  then
    ValueNone
  else
    let bound =
      if not callData.plainEntry || Set.isEmpty callData.freeTVars then
        TST.empty
      else
        inferPkgArgList TST.empty callData.paramList args
    if
      not callData.plainEntry
      || not (argListFitsParams bound callData.checkedParams args)
      || (isHarmfulHere exeState callData pkg && not exeState.allowHarmful)
    then
      ValueNone
    else
      let tst =
        if Set.isEmpty callData.freeTVars then caller.typeSymbolTable
        elif TST.isEmpty caller.typeSymbolTable then bound
        else calleeTst caller callData.freeTVars bound
      let frame =
        packageFrame
          exeState
          vm
          callData
          (packageEntryAccess exeState callData named pkg access)
          tst
          []
          reg
          pcAfter
          (if exeState.tracing.collectFrames then landedForTrace args else [])
      let r = frame.registers
      let mutable i = 0
      for a in args do
        Registers.set r i a
        i <- i + 1
      ValueSome frame


/// Start a builtin's apply request (`requestApply`): push the callable's frame from `caller`,
/// with the request's `next` to receive its result and `finish` for the chain's end, and answer
/// as the `Apply` instruction would. A builtin or
/// package function passed as the callable is called through the ordinary paths and its result
/// driven straight on. Mutually recursive with `drive`: a continuation may ask again.
let rec private beginRequest
  (exeState : ExecutionState)
  (vm : VMState)
  (caller : CallFrame)
  (reg : Register)
  (pcAfter : int)
  (finish : Dval -> unit)
  (direct : bool)
  : ApplyOutcome =
  // Take the request off the VM before anything below could make another.
  let applicable = vm.pendingApplicable
  let arg = vm.pendingArg
  let second = vm.pendingSecond
  let next = vm.pendingNext
  vm.pendingNext <- Unchecked.defaultof<_>
  vm.pendingApplicable <- Unchecked.defaultof<_>
  vm.pendingArg <- DUnit
  vm.pendingSecond <- ValueNone
  let prior =
    match second with
    | ValueSome second -> [ arg; second ]
    | ValueNone -> [ arg ]
  // The builtin was applied under `vm.activeAccess`; the callable narrows that by what it
  // captured, exactly as `Apply` narrows the frame's.
  let applying = vm.activeAccess
  match applicable with
  | AppLambda appLambda ->
    let exprId = appLambda.exprId
    let foundLambda =
      match appLambda.impl with
      | HasCode impl -> impl
      | NoCode -> RTE.Applications.LambdaNotAvailable exprId |> RTE.Apply |> raiseRTE
    let allArgs =
      ArgSeq.withPrior
        prior
        { Prior = []; Regs = caller.registers; Head = ValueNone; Tail = [] }
    let argCount = ArgSeq.count allArgs
    let paramCount = List.length foundLambda.patterns
    let access = applying |> Permissions.Access.constrainBy appLambda.access
    if argCount > paramCount then
      RTE.Applications.TooManyArgsForLambda(exprId, paramCount, argCount)
      |> RTE.Apply
      |> raiseRTE
    elif argCount < paramCount then
      RTE.Applications.TooFewArgsForLambda(exprId, paramCount, argCount)
      |> RTE.Apply
      |> raiseRTE
    elif lambdaArgsNeedWait foundLambda.patterns prior then
      // `fun (a, b) -> ...` handed a read in flight (a fold's accumulator).
      let again =
        landThenRequest vm foundLambda.patterns appLambda applying prior next
      drive exeState vm caller reg pcAfter next finish again direct
    else
      // `pushLambdaFrame` reads the caller's counter for the return point; the request may come
      // mid-chain, from a `returnFromFrame`, where the counter already sits past the `Apply`.
      let savedPc = caller.programCounter
      caller.programCounter <- pcAfter - 1
      let frame =
        pushLambdaFrame
          exeState
          vm
          caller
          reg
          appLambda
          foundLambda
          exprId
          allArgs
          access
      caller.programCounter <- savedPc
      frame.continuation <- next
      frame.finish <- finish
      frame.requestAccess <- applying
      frame.appliedLambda <-
        ValueSome
          { lambda = appLambda
            patterns = foundLambda.patterns
            selfRegister = foundLambda.selfRegister }
      // From an `Apply` in the run loop, the frame waits in `frameToPush` for the `Apply` to
      // finish; from a frame return or a resumed wait, the loop is between frames and it goes on
      // right away.
      if direct then
        vm.frameToPush <- ValueNone
        pushFrame vm frame
      ApplyDone
  | AppNamedFn named ->
    let tst = namedFnTst caller.typeSymbolTable named
    let access =
      match named.access with
      | Some captured -> applying |> Permissions.Access.constrainBy captured
      | None -> applying
    let access =
      match named.name with
      | FQFnName.TraitMethod tm -> implAccess tm access
      | _ -> access
    let quick =
      match named.name with
      | FQFnName.Package pkg ->
        tryRequestKnown exeState vm caller reg pcAfter named pkg access prior
      | _ -> ValueNone
    match quick with
    | ValueSome frame ->
      frame.continuation <- next
      frame.finish <- finish
      frame.requestAccess <- applying
      if direct then pushFrame vm frame else vm.frameToPush <- ValueSome frame
      ApplyDone
    | ValueNone ->
      // The arguments ride as the applicable's own (`argsSoFar`), with no register arguments: the
      // call paths rebuild their argument sequence from those two, so a list handed in as the
      // sequence's prior would be dropped.
      let named = { named with argsSoFar = named.argsSoFar @ prior }
      // A trait method is resolved to the fn its impl names, and called as that fn. The type args
      // named the TRAIT's params; the impl fn infers its own. Waited for in place, like the fn
      // fetch below.
      let named =
        match named.name with
        | FQFnName.TraitMethod tm ->
          let implFn =
            match recordedImpl caller tm with
            | ValueSome implFn -> implFn
            | ValueNone ->
              let resolving =
                resolveTraitMethod
                  exeState
                  caller
                  tm.trait_
                  tm.method_
                  named.typeArgs
                  tst
                  named.argsSoFar
              resolving
          { named with name = FQFnName.Package implFn; typeArgs = [] }
        | _ -> named
      let ctx : ApplyContext =
        { applicable = named
          typeArgs = named.typeArgs
          args = { Prior = []; Regs = caller.registers; Head = ValueNone; Tail = [] }
          tst = tst
          access = access
          putResultIn = reg
          returnPc = pcAfter
          inPlace = false }
      match named.name with
      | FQFnName.Builtin builtin ->
        let fn = builtinFn exeState builtin
        vm.activeAccess <- access
        let call = callBuiltin exeState vm caller ctx fn
        // The callee may itself have asked for an apply; `drive` sees that first.
        drive
          exeState
          vm
          caller
          reg
          pcAfter
          next
          finish
          (Pending.andThen next call)
          direct
      | FQFnName.Package pkg ->
        let call = callPackage exeState vm caller ctx (packageFn exeState pkg)
        match call with
        | PushFrame frame ->
          frame.continuation <- next
          frame.finish <- finish
          frame.requestAccess <- applying
          if direct then pushFrame vm frame else vm.frameToPush <- ValueSome frame
          ApplyDone
        | Completed dv ->
          drive
            exeState
            vm
            caller
            reg
            pcAfter
            next
            finish
            (Pending.andThen next dv)
            direct
      | FQFnName.TraitMethod _ ->
        Exception.raiseInternal "trait method left unresolved by beginRequest" []

/// Drive a continuation's answer: a further request pushes the next frame; a value ends the
/// chain, into the register at `reg` with the frame's counter moved past the `Apply`; a wait is
/// handed back for the loop to park on, and driven again when it lands.
and private drive
  (exeState : ExecutionState)
  (vm : VMState)
  (caller : CallFrame)
  (reg : Register)
  (pcAfter : int)
  (next : Dval -> Dval)
  (finish : Dval -> unit)
  (out : Dval)
  (direct : bool)
  : ApplyOutcome =
  // A continuation that named a host operation: performed, and what its continuation answers
  // is driven in its place (rare: the ordinary answer is a value or an apply request).
  let out = if hostRequested vm then performRequested exeState vm true out else out
  match out with
  | Pending.Wait t -> AwaitContinuation(t, reg, pcAfter, next, finish)
  | _ when requested vm -> beginRequest exeState vm caller reg pcAfter finish direct
  | dv ->
    // A builtin that applied a callable answers here, out of `wrapAlong`'s sight; a list it
    // built from elements holding reads (`filter`) is held as a promise like any other.
    let dv = Pending.built (TypeChecker.DvalCreator.recheck vm.threadID) dv
    if not (obj.ReferenceEquals(finish, null)) then finish dv
    Registers.set caller.registers reg dv
    caller.programCounter <- pcAfter
    ApplyDone


/// The chain-end hook `invokeBuiltin` left on the VM, cleared so it is used once.
let inline private takeFinish (vm : VMState) : Dval -> unit =
  let finish = vm.pendingFinish
  vm.pendingFinish <- Unchecked.defaultof<_>
  finish


/// A builtin's awaited result has landed: into its register, and the counter past the `Apply`.
/// Unless the body asked for an apply after its wait (`invokeBuiltin`): then the value is a
/// placeholder, the callable's frame goes on the stack instead, and the counter stays until
/// the chain ends. The outcome is `ApplyDone`, or a chain waiting again.
let private landBuiltin
  (exeState : ExecutionState)
  (vm : VMState)
  (frame : CallFrame)
  (reg : Register)
  (dv : Dval)
  : ApplyOutcome =
  if requested vm then
    beginRequest
      exeState
      vm
      frame
      reg
      (frame.programCounter + 1)
      (takeFinish vm)
      true
  else
    Registers.set frame.registers reg dv
    frame.programCounter <- frame.programCounter + 1
    ApplyDone


/// Whether a lambda's call of itself (a nested fn's, through its self register) can run in the
/// calling frame: the frame is running this lambda's body, the call is its last act, and neither
/// level has a return check (`runsInPlace`). The execution-point test comes first, since it is the
/// cheap one and nearly every lambda call fails it.
let private lambdaRunsInPlace
  (exeState : ExecutionState)
  (vm : VMState)
  (frame : CallFrame)
  (putResultIn : Register)
  (appLambda : ApplicableLambda)
  (foundLambda : LambdaImpl)
  : bool =
  (match frame.executionPoint with
   | Lambda(_, id, _) -> id = appLambda.exprId
   | _ -> false)
  && runsInPlace exeState vm frame putResultIn
  && (liveExpectation vm appLambda.expectedReturn).IsNone
  && frame.registers.Length = foundLambda.instructions.registerCount
  && obj.ReferenceEquals(
    lambdaInstrDataFor exeState vm appLambda.exprId foundLambda,
    frame.instrData
  )

/// A lambda's self tail call, run in the calling frame, as `refillForTailCall` does for a package
/// fn: the registers are bound as `pushLambdaFrame` binds a new frame's, and the frame starts over.
/// It keeps its execution point, rather than one a level deeper per call.
let private refillLambdaForTailCall
  (exeState : ExecutionState)
  (vm : VMState)
  (frame : CallFrame)
  (appLambda : ApplicableLambda)
  (foundLambda : LambdaImpl)
  (allArgs : ArgSeq)
  (access : Permissions.Access)
  : unit =
  // What `pushLambdaFrame` would give the new frame, with this one as its caller.
  let tst = appLambda.typeSymbolTable
  // Out first, as in `refillForTailCall`: the arguments are in the registers about to be cleared.
  let args = ArgSeq.toArrayFor frame allArgs
  if exeState.tracing.collectFrames then
    noteRunInPlace exeState vm frame (landedForTrace (List.ofArray args))
  let r = frame.registers
  System.Array.Clear(r, 0, r.Length)
  bindLambdaParamsFrom vm r foundLambda.patterns args 0
  System.Array.Clear(args, 0, args.Length)
  assignRegisters r appLambda.closedRegisters
  match foundLambda.selfRegister with
  | Some selfReg -> r[selfReg] <- DApplicable(AppLambda appLambda)
  | None -> ()
  frame.access <- access
  frame.typeSymbolTable <- tst
  if vm.stats.enabled then vm.stats.framePushCount <- vm.stats.framePushCount + 1L
  // The run loop sets the counter back to the start.
  vm.frameToPush <- ValueSome frame

/// `Apply` of a lambda.
///
/// This and the four after it are the arms of `applyInstructionForced`, one per kind of callee.
/// Each is its own function so that one keeps a small stack frame: .NET clears every reference slot
/// of a frame on entry, and the arms inlined made a 2.7 KB frame, cleared on every `Apply`.
let private applyLambda
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (putResultIn : Register)
  (typeArgs : List<TypeReference>)
  (newArgRegs : NEList<Register>)
  (appLambda : ApplicableLambda)
  (access : Permissions.Access)
  : ApplyOutcome =
  let lambdaTotalAlloc = allocNow vm
  let exprId = appLambda.exprId
  let foundLambda =
    match appLambda.impl with
    | HasCode impl -> impl
    | NoCode -> RTE.Applications.LambdaNotAvailable exprId |> RTE.Apply |> raiseRTE

  let allArgs = ArgSeq.ofNE registers newArgRegs

  let argCount = ArgSeq.count allArgs
  let paramCount = List.length foundLambda.patterns

  if typeArgs <> [] then
    RTE.Applications.CannotApplyTypeArgsToLambda |> RTE.Apply |> raiseRTE

  if argCount = paramCount then
    if
      lambdaRunsInPlace exeState vm currentFrame putResultIn appLambda foundLambda
    then
      refillLambdaForTailCall
        exeState
        vm
        currentFrame
        appLambda
        foundLambda
        allArgs
        access
    else
      pushLambdaFrame
        exeState
        vm
        currentFrame
        putResultIn
        appLambda
        foundLambda
        exprId
        allArgs
        access
      |> ignore<CallFrame>

  else if argCount > paramCount then
    RTE.Applications.TooManyArgsForLambda(exprId, paramCount, argCount)
    |> RTE.Apply
    |> raiseRTE
  else
    RTE.Applications.TooFewArgsForLambda(exprId, paramCount, argCount)
    |> RTE.Apply
    |> raiseRTE

  recordStage vm ApplyStage.LambdaTotal lambdaTotalAlloc
  ApplyDone


/// A package call's outcome at an `Apply`: its value into the register, or its frame to push.
/// A forwarder whose builtin had to wait parks the process on it.
let private landPackage
  (vm : VMState)
  (registers : Dval array)
  (putResultIn : Register)
  (outcome : PackageOutcome)
  : ApplyOutcome =
  match outcome with
  | Completed(Pending.Wait t) -> AwaitBuiltin(t, putResultIn)
  | Completed dv ->
    Registers.set registers putResultIn dv
    ApplyDone
  | PushFrame frame ->
    vm.frameToPush <- ValueSome frame
    ApplyDone


/// Call the fn a trait method's impl names, exactly as a direct call would: that fn is what runs
/// and what traces record.
let private callImpl
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (ctx : ApplyContext)
  (tm : FQFnName.TraitMethod)
  (implFn : FQFnName.Package)
  : PackageOutcome =
  let implCtx =
    { ctx with
        // The type args named the TRAIT's params (the self type first); the impl fn
        // has its own, inferred from the arguments.
        typeArgs = []
        access = implAccess tm ctx.access
        applicable =
          { ctx.applicable with name = FQFnName.Package implFn; typeArgs = [] } }
  callPackage exeState vm currentFrame implCtx (packageFn exeState implFn)


/// `Apply` of a trait method whose implementation the save recorded.
let private applyRecordedImpl
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (putResultIn : Register)
  (ctx : ApplyContext)
  (tm : FQFnName.TraitMethod)
  : ApplyOutcome =
  callImpl exeState vm currentFrame ctx tm (recordedImpl currentFrame tm).Value
  |> landPackage vm registers putResultIn


/// `Apply` of a trait method dispatched at run time.
let private applyTraitMethod
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (putResultIn : Register)
  (typeArgs : List<TypeReference>)
  (newArgRegs : NEList<Register>)
  (applicable : ApplicableNamedFn)
  (tst : TypeSymbolTable)
  (ctx : ApplyContext)
  (tm : FQFnName.TraitMethod)
  : ApplyOutcome =
  let traitHash = tm.trait_
  let methodName = tm.method_
  // A mixed-type operator says so up front ("Cannot perform numeric operation on
  // Int64 and Float64") rather than dispatching on the left operand and failing inside
  // the impl's parameter check. Matching builtin numeric pairs never reach here, so
  // the check costs a dispatch only. `quickTraitTag`, so `/`, `%` and `**` say it too.
  let (Hash traitHashStr) = traitHash
  (match FastOps.quickTraitTag traitHashStr methodName with
   | ValueSome _ when List.isEmpty applicable.argsSoFar ->
     match newArgRegs.tail with
     | [ secondReg ] ->
       let left = Dval.toValueType registers[newArgRegs.head]
       let right = Dval.toValueType registers[secondReg]
       // Heads, not whole types: selection matches on the head, so `xs < []` (a
       // `List<Int64>` against a `List<Unknown>`) is a pair an implementation for `List<'a>`
       // can take, and comparing the types whole called it a mismatch.
       match left, right with
       | ValueType.Known l, ValueType.Known r when
         Traits.headOfKnownType l <> Traits.headOfKnownType r
         ->
         RTE.NumericOperationOnIncompatibleTypes(left, right) |> raiseRTE
       | _ -> ()
     | _ -> ()
   | _ -> ())
  // A self type seen before skips the pick: the selection is remembered on
  // the package manager under the generation it was made in, and the self
  // argument's position under the trait (content-addressed, so for good).
  let remembered =
    if not (List.isEmpty typeArgs) then
      ValueNone
    else
      let mutable selfIndex = 0
      if
        not (
          traitSelfIndexMemo.TryGetValue(struct (traitHash, methodName), &selfIndex)
        )
      then
        ValueNone
      else
        let soFar = List.length applicable.argsSoFar
        let selfArg =
          if selfIndex < soFar then
            ValueSome(List.item selfIndex applicable.argsSoFar)
          else
            // No `NEList.toList`: the self arg is nearly always the first.
            let j = selfIndex - soFar
            if j = 0 then
              ValueSome registers[newArgRegs.head]
            elif j - 1 < List.length newArgRegs.tail then
              ValueSome registers[List.item (j - 1) newArgRegs.tail]
            else
              ValueNone
        match selfArg with
        | ValueNone -> ValueNone
        | ValueSome dv ->
          match Dval.toValueType dv with
          | ValueType.Unknown -> ValueNone
          | ValueType.Known self ->
            let mutable hit = Unchecked.defaultof<struct (int * FQFnName.Package)>
            if
              exeState.fns.implSelectionMemo.TryGetValue(
                struct (exeState.branchId, traitHash, methodName, self),
                &hit
              )
            then
              let struct (generation, implFn) = hit
              if generation = exeState.fns.implGeneration () then
                ValueSome implFn
              else
                ValueNone
            else
              ValueNone
  if vm.stats.enabled then
    vm.stats.traitDispatchCount <- vm.stats.traitDispatchCount + 1L
    if remembered.IsNone then
      vm.stats.traitDispatchMissCount <- vm.stats.traitDispatchMissCount + 1L
  let implFn =
    match remembered with
    | ValueSome implFn -> implFn
    | ValueNone ->
      let allArgs =
        applicable.argsSoFar
        @ (newArgRegs |> NEList.toList |> List.map (fun r -> registers[r]))
      resolveTraitMethod
        exeState
        currentFrame
        traitHash
        methodName
        typeArgs
        tst
        allArgs
  callImpl exeState vm currentFrame ctx tm implFn
  |> landPackage vm registers putResultIn


/// `Apply` of a builtin.
let private applyBuiltin
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (putResultIn : Register)
  (access : Permissions.Access)
  (ctx : ApplyContext)
  (builtin : FQFnName.Builtin)
  : ApplyOutcome =
  let biTotalAlloc = allocNow vm
  let biLookupAlloc = allocNow vm
  let fn = builtinFn exeState builtin
  recordStage vm ApplyStage.BiFnLookup biLookupAlloc
  // Builtins push no frame; their permission checks read this instead.
  vm.activeAccess <- access
  let call = callBuiltin exeState vm currentFrame ctx fn
  let outcome =
    if requested vm then
      // The builtin asked for a callable to be applied: its frame goes on this stack, and
      // the builtin's real result comes through the continuation.
      beginRequest
        exeState
        vm
        currentFrame
        putResultIn
        (currentFrame.programCounter + 1)
        (takeFinish vm)
        false
    else
      match call with
      | Pending.Wait t ->
        // A read that has to wait becomes a promise and the frame runs on; anything else
        // parks the process here, in program order.
        if contextReadsOnly fn ctx then
          match Promises.tryMake vm currentFrame (FQFnName.Builtin fn.name) t with
          | ValueSome promise ->
            Registers.set registers putResultIn promise
            ApplyDone
          | ValueNone -> AwaitBuiltin(t, putResultIn)
        else
          AwaitBuiltin(t, putResultIn)
      | dv ->
        Registers.set registers putResultIn dv
        ApplyDone
  recordStage vm ApplyStage.BiTotal biTotalAlloc
  outcome


/// A forwarder's call to a plain pure builtin (`isPlainPure`), with exactly its arguments, none of
/// them a read in flight and nothing applied before: the arguments, read into the frame's buffer,
/// and the symbol table after checking them against the builtin's parameters. That is all
/// `callBuiltinResolvedSlow` would do before `invokeBuiltin` for such a builtin: its type variables
/// are bound from these arguments alone, as that path binds them once it has shadowed the
/// caller's, and there is no callback to check.
///
/// `ValueNone` when a check needs the type store; the call then takes the ordinary path, which
/// reads and checks the arguments again from the start.
let private plainPureCallArgs
  (types : Types)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (newArgRegs : NEList<Register>)
  (tst : TypeSymbolTable)
  (fn : BuiltInFn)
  : struct (Dval[] * TypeSymbolTable) voption =
  let args = ArgSeq.toArrayFor currentFrame (ArgSeq.ofNE registers newArgRegs)
  let tst =
    if FreeTVars.builtinHasAny fn then
      inferBiParams TST.empty fn.parameters args 0
    else
      tst
  let struct (_, unchecked, _, checkedTst) =
    checkBiParams types 0 fn.parameters args 0 tst
  if List.isEmpty unchecked then
    ValueSome(struct (args, checkedTst))
  else
    ValueNone


/// Whether each argument in the registers fits its parameter with nothing to bind, and there is
/// one argument per parameter.
let rec private argsFitParams
  (tst : TypeSymbolTable)
  (ps : List<PackageFn.Parameter>)
  (registers : Dval array)
  (reg : Register)
  (rest : List<Register>)
  : bool =
  match ps with
  | [] -> false
  | p :: pRest ->
    TypeChecker.argFitsWithNothingToBind tst p.typ registers[reg]
    && (match rest with
        | [] -> List.isEmpty pRest
        | r :: rRest -> argsFitParams tst pRest registers r rRest)

/// The type variables a package fn's arguments in the registers bind, as `callPackageViaFrame`
/// infers them.
let rec private inferPkgRegs
  (acc : TypeSymbolTable)
  (ps : List<PackageFn.Parameter>)
  (registers : Dval array)
  (reg : Register)
  (rest : List<Register>)
  : TypeSymbolTable =
  match ps with
  | [] -> acc
  | p :: pRest ->
    let acc = inferTVarsFromDval acc p.typ registers[reg]
    match rest with
    | [] -> acc
    | r :: rRest -> inferPkgRegs acc pRest registers r rRest


/// A call from the run loop of a package fn already called once, with nothing to it but its
/// arguments: no type args, nothing applied or captured before, no bounds, no callback to check,
/// not a forwarder, and each argument fitting its parameter by its case once its type variables
/// are inferred. Its frame is built straight from the registers and pushed, or for a self tail
/// call the calling frame is refilled. `false`, with nothing done, for anything else, which takes
/// the general path.
let private tryCallKnown
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (putResultIn : Register)
  (named : ApplicableNamedFn)
  (pkg : FQFnName.Package)
  (newArgRegs : NEList<Register>)
  : bool =
  let mutable callData = Unchecked.defaultof<PackageFnCallData>
  if
    vm.stats.enabled
    || exeState.tracing.collectExprValues
    || not (exeState.packageFnCallCache.TryGetValue(pkg, &callData))
  then
    false
  else
    let fn = callData.fn
    let bound =
      if not callData.plainEntry || Set.isEmpty callData.freeTVars then
        TST.empty
      else
        inferPkgRegs
          TST.empty
          callData.paramList
          registers
          newArgRegs.head
          newArgRegs.tail
    if
      not callData.plainEntry
      || not (
        argsFitParams
          bound
          callData.checkedParams
          registers
          newArgRegs.head
          newArgRegs.tail
      )
      || (isHarmfulHere exeState callData pkg && not exeState.allowHarmful)
    then
      false
    else
      let access = packageEntryAccess exeState callData named pkg currentFrame.access
      let generic = not (Set.isEmpty callData.freeTVars)
      let tst =
        if not generic then currentFrame.typeSymbolTable
        elif TST.isEmpty currentFrame.typeSymbolTable then bound
        else calleeTst currentFrame callData.freeTVars bound
      if
        obj.ReferenceEquals(callData.instrData, currentFrame.instrData)
        && not (generic && FreeTVars.returnHasAny fn)
        && runsInPlace exeState vm currentFrame putResultIn
      then
        refill
          exeState
          vm
          currentFrame
          fn
          access
          tst
          []
          (ArgSeq.ofNE registers newArgRegs)
        vm.frameToPush <- ValueSome currentFrame
      else
        let frame =
          packageFrame
            exeState
            vm
            callData
            access
            tst
            []
            putResultIn
            (currentFrame.programCounter + 1)
            (if exeState.tracing.collectFrames then
               landedForTrace (
                 registers[newArgRegs.head] :: readRegs registers newArgRegs.tail
               )
             else
               [])
        let r = frame.registers
        Registers.set r 0 registers[newArgRegs.head]
        let mutable i = 1
        for reg in newArgRegs.tail do
          Registers.set r i registers[reg]
          i <- i + 1
        vm.frameToPush <- ValueSome frame
      true


/// A call from the run loop of a plain pure builtin (`isPlainPure`) with exactly its arguments,
/// none of them a read in flight: the arguments are checked and the body runs, as the general
/// path would end up doing, without its context. `ValueNone`, with nothing done, for anything
/// else, which takes the general path.
let private callPlainBuiltin
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (putResultIn : Register)
  (fn : BuiltInFn)
  (newArgRegs : NEList<Register>)
  : ApplyOutcome voption =
  if vm.stats.enabled || anyPromiseIn registers newArgRegs then
    ValueNone
  else
    match
      plainPureCallArgs
        exeState.types
        currentFrame
        registers
        newArgRegs
        currentFrame.typeSymbolTable
        fn
    with
    | ValueNone -> ValueNone
    | ValueSome(struct (args, checkedTst)) ->
      vm.activeAccess <- currentFrame.access
      match invokeBuiltin exeState vm fn checkedTst [] args true with
      | _ when requested vm ->
        ValueSome(
          beginRequest
            exeState
            vm
            currentFrame
            putResultIn
            (currentFrame.programCounter + 1)
            (takeFinish vm)
            false
        )
      | Pending.Wait t -> ValueSome(AwaitBuiltin(t, putResultIn))
      | dv ->
        Registers.set registers putResultIn dv
        ValueSome ApplyDone

/// `callPlainBuiltin` of the builtin named <param b>, if it is plain pure and given all its
/// arguments.
let private tryCallPlainBuiltin
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (putResultIn : Register)
  (b : FQFnName.Builtin)
  (newArgRegs : NEList<Register>)
  : ApplyOutcome voption =
  match Lookup.tryFindV b exeState.fns.builtIn with
  | ValueSome fn when
    NEList.length newArgRegs = List.length fn.parameters && isPlainPure fn
    ->
    callPlainBuiltin exeState vm currentFrame registers putResultIn fn newArgRegs
  | _ -> ValueNone


/// An `Apply` of a named fn with nothing captured, applied or bound before: a known package fn
/// (`tryCallKnown`) or a plain pure builtin (`tryCallPlainBuiltin`). `ValueNone` for anything else.
let inline private tryCallDirect
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (putResultIn : Register)
  (named : ApplicableNamedFn)
  (newArgRegs : NEList<Register>)
  : ApplyOutcome voption =
  if
    named.access.IsSome
    || not (List.isEmpty named.argsSoFar)
    || not (List.isEmpty named.typeArgs)
    || not (List.isEmpty named.boundImpls)
    || not (TST.isEmpty named.typeSymbolTable)
  then
    ValueNone
  else
    match named.name with
    | FQFnName.Package pkg when
      tryCallKnown
        exeState
        vm
        currentFrame
        registers
        putResultIn
        named
        pkg
        newArgRegs
      ->
      ValueSome ApplyDone
    | FQFnName.Builtin b ->
      tryCallPlainBuiltin exeState vm currentFrame registers putResultIn b newArgRegs
    | _ -> ValueNone


/// A call of a fn already called once. When every argument fits its parameter by its case alone,
/// and there is nothing to infer, bind or check besides, the frame is built straight away: where
/// `callPackageWith` would arrive, without its steps.
let private callPackageKnown
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (newArgRegs : NEList<Register>)
  (ctx : ApplyContext)
  (callData : PackageFnCallData)
  : PackageOutcome =
  let fn = callData.fn
  if
    not vm.stats.enabled
    && List.isEmpty ctx.typeArgs
    && List.isEmpty ctx.applicable.argsSoFar
    && List.isEmpty ctx.applicable.boundImpls
    && List.isEmpty fn.bounds
    && Set.isEmpty callData.freeTVars
    && callData.thinWrapper.IsNone
    && argsFitParams
      TST.empty
      callData.checkedParams
      registers
      newArgRegs.head
      newArgRegs.tail
  then
    let n = NEList.length fn.parameters
    completePackage
      exeState
      vm
      currentFrame
      ctx
      fn
      callData
      Set.empty
      TST.empty
      ctx.args
      n
      n
  elif List.isEmpty ctx.typeArgs && callData.thinWrapper.IsNone then
    // Where `callPackageWith` arrives when there are no type args to resolve and no builtin
    // to hand the call to: a generic fn, or arguments that need the unifier.
    callPackageViaFrame exeState vm currentFrame ctx fn callData []
  else
    callPackageWith exeState vm currentFrame ctx callData


/// `Apply` of a package fn.
let private applyPackageFn
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (putResultIn : Register)
  (typeArgs : List<TypeReference>)
  (newArgRegs : NEList<Register>)
  (applicable : ApplicableNamedFn)
  (access : Permissions.Access)
  (tst : TypeSymbolTable)
  (ctx : ApplyContext)
  (pkg : FQFnName.Package)
  : ApplyOutcome =
  let mutable callData = Unchecked.defaultof<PackageFnCallData>
  let known = exeState.packageFnCallCache.TryGetValue(pkg, &callData)
  // Harmful-deprecation runtime halt.
  // Checked before even fetching the fn so the error is surfaced
  // whether or not the fn definition is still available.
  let isHarmful =
    if known then
      isHarmfulHere exeState callData pkg
    else
      exeState.fns.isHarmful exeState.branchId pkg
  if isHarmful && not exeState.allowHarmful then
    RTE.DeprecatedItemHalted pkg |> raiseRTE
  // A forwarder whose builtin is already known needs neither the fn nor the package call
  // path: the fetch, `resolveTypeArgs`, `callPackage` and `callPackageResolved` all exist to
  // reach the same `callBuiltinResolved` this reaches directly. The first call to any given fn
  // still goes the long way -- that is what detects it and fills the cache.
  //
  // Same guards as the elision in `callPackageResolved`: no explicit type args, nothing
  // applied already, every parameter supplied. Signature equality is what put the fn in the
  // cache, so the builtin's parameter count is the package fn's.
  // Only with the wrapper's call data in hand: its invocation grants and
  // restrictions are applied below, and they live on the call data the first
  // (long-way) call cached. Without it, go the long way, which caches it.
  // Not while something is watching. Eliding a forwarder skips its frame, and a frame is
  // how a reader knows a lambda was passed to `List.map` rather than to `List.fold`: the
  // name of a loop comes from the function it is a loop OF.
  //
  // Worth stating because this elision only started firing when the value-hook opcode
  // came out of the instruction stream. A thin wrapper is recognised as exactly
  // `[LoadVal; Apply]`, and the marker made every stdlib forwarder three instructions,
  // so none of them ever matched. Taking it out turned the optimisation on for the whole
  // standard library.
  //
  // Looked up once, above, for both the wrapper and the call below: a fn that has been called
  // before needs neither the fetch nor another look in this cache.
  let earlyWrapper =
    if
      List.isEmpty typeArgs
      && List.isEmpty applicable.argsSoFar
      && not exeState.tracing.collectExprValues
    then
      if known then
        match callData.thinWrapper with
        | ValueSome biFn -> ValueSome(struct (biFn, callData))
        | _ -> ValueNone
      else
        ValueNone
    else
      ValueNone

  match earlyWrapper with
  // Not with a read in flight: the wrapper's frame parks on it properly.
  | ValueSome(struct (biFn, callData)) when
    NEList.length newArgRegs = List.length biFn.parameters
    && not (anyPromiseIn registers newArgRegs)
    ->
    // Counted, since a package call happened. The late elision in `callPackageResolved` does
    // the same; this path was added afterwards and missed it, so `packageCalls` under-reported
    // every forwarder that reached the cache.
    if vm.stats.enabled then
      vm.stats.packageCallCount <- vm.stats.packageCallCount + 1L
    // Went through it, so the trace index says so. See the same line in the late elision.
    if exeState.tracing.traceEffects then exeState.tracing.noteFunction pkg

    // The operator table, before the context exists. `callBuiltinResolved` checks the same
    // table, but only after an `ApplyContext` and an `ArgSeq` have been built for it to unpick,
    // and nearly every `Stdlib.x` call in Dark arrives down this path.
    let opTag = callData.fastOpTag
    let early =
      match opTag with
      | ValueSome tag -> fastBuiltinOp registers tag newArgRegs
      | ValueNone -> ValueNone

    match early with
    | ValueSome result ->
      if vm.stats.enabled then
        vm.stats.builtinCallCount <- vm.stats.builtinCallCount + 1L
      Registers.set registers putResultIn result
      ApplyDone

    | ValueNone ->

      // Entering the wrapper without a frame: its invocation grants and
      // restrictions still apply (see `packageEntryAccess`).
      let entryAccess = packageEntryAccess exeState callData applicable pkg access

      // The builtin pushes no frame; its effect check and callbacks read
      // `vm.activeAccess`, so the elided entry must update it explicitly.
      vm.activeAccess <- entryAccess

      // A plain pure builtin with its arguments checked here goes straight to its body. Not
      // while counting stats, which count the stages of the ordinary path.
      let plainPureArgs =
        if callData.plainPure && opTag.IsNone && not vm.stats.enabled then
          plainPureCallArgs exeState.types currentFrame registers newArgRegs tst biFn
        else
          ValueNone
      let call =
        match plainPureArgs with
        | ValueSome(struct (args, checkedTst)) ->
          invokeBuiltin exeState vm biFn checkedTst [] args true
        | ValueNone ->
          let ctx : ApplyContext =
            { applicable = applicable
              typeArgs = typeArgs
              args = ArgSeq.ofNE registers newArgRegs
              tst = tst
              access = entryAccess
              putResultIn = putResultIn
              returnPc = currentFrame.programCounter + 1
              inPlace = false }
          if opTag.IsSome then
            callBuiltinResolved exeState vm currentFrame ctx biFn []
          else
            // Where `callBuiltinResolved` would end up, without asking again: nothing was
            // applied before and no argument is a read in flight (both checked above), and
            // there is no operator to try.
            callBuiltinResolvedSlow exeState vm currentFrame ctx biFn []

      if requested vm then
        beginRequest
          exeState
          vm
          currentFrame
          putResultIn
          (currentFrame.programCounter + 1)
          (takeFinish vm)
          false
      else
        match call with
        | Pending.Wait t -> AwaitBuiltin(t, putResultIn)
        | dv ->
          Registers.set registers putResultIn dv
          ApplyDone
  | _ ->

    let pkgFetchAlloc = allocNow vm
    let call =
      if known then
        // A call of the frame's own fn as its last act runs in this frame (`refillForTailCall`):
        // a loop written as a self tail call holds one frame, not one per turn.
        let ctx =
          if
            obj.ReferenceEquals(callData.instrData, currentFrame.instrData)
            && not (FreeTVars.returnHasAny callData.fn)
            && runsInPlace exeState vm currentFrame putResultIn
          then
            { ctx with inPlace = true }
          else
            ctx
        callPackageKnown exeState vm currentFrame registers newArgRegs ctx callData
      else
        // The first call: fetch it.
        let fetchOnlyAlloc = allocNow vm
        let fn = packageFn exeState pkg
        recordStage vm ApplyStage.PkgFetchOnly fetchOnlyAlloc
        callPackage exeState vm currentFrame ctx fn
    recordStage vm ApplyStage.PkgFetch pkgFetchAlloc
    match call with
    | Completed _ when requested vm ->
      // The elided builtin behind this wrapper asked for an apply.
      beginRequest
        exeState
        vm
        currentFrame
        putResultIn
        (currentFrame.programCounter + 1)
        (takeFinish vm)
        false
    | _ -> landPackage vm registers putResultIn call


/// One `Apply` instruction. Returns what, if anything, still has to be waited for: a builtin that
/// really waits, or a read still in flight.
let private applyInstructionForced
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (putResultIn : Register)
  (thingToCallReg : Register)
  (typeArgs : List<TypeReference>)
  (newArgRegs : NEList<Register>)
  : ApplyOutcome =
  let mutable outcome = ApplyDone
  let applyTotalAlloc = allocNow vm

  let applicable =
    let thingToCall = registers[thingToCallReg]
    // A closure holding reads is called through its shell, without waiting for them.
    match Pending.peek thingToCall with
    | DApplicable applicable -> applicable
    | _ ->
      RTE.Applications.ExpectedApplicableButNot(
        Dval.toValueType thingToCall,
        thingToCall
      )
      |> RTE.Apply
      |> raiseRTE

  // The access this call runs under, for all three kinds of callee: the
  // applying frame's, narrowed by whatever the value captured when it escaped
  // the frame that created it. A reference that never escaped (`access =
  // None`, loaded straight into this `Apply`) is the frame's own. The
  // intersection is a no-op by reference when the capture is this frame's.
  let access =
    match applicable with
    | AppLambda appLambda ->
      currentFrame.access |> Permissions.Access.constrainBy appLambda.access
    | AppNamedFn namedFn ->
      match namedFn.access with
      | Some captured ->
        currentFrame.access |> Permissions.Access.constrainBy captured
      | None -> currentFrame.access

  // Deliberately not read into a list here. The package path walks the caller's registers directly,
  // and only the lambda and builtin paths below materialise one.
  let applyArgsAlloc = allocNow vm
  recordStage vm ApplyStage.ApplyArgs applyArgsAlloc

  match applicable with
  | AppLambda appLambda ->
    outcome <-
      applyLambda
        exeState
        vm
        currentFrame
        registers
        putResultIn
        typeArgs
        newArgRegs
        appLambda
        access
  | AppNamedFn applicable ->
    // The symbol table the call starts from. `callBuiltin` and `callPackage` take it from here and
    // do the rest: shadowing, inference, checking, invocation.
    let tst = namedFnTst currentFrame.typeSymbolTable applicable

    let typeArgs =
      match applicable.typeArgs with
      | [] -> typeArgs
      | oldTypeArgs ->
        match typeArgs with
        | [] -> oldTypeArgs
        | _ ->
          RTE.Applications.CannotApplyTypeArgsMoreThanOnce |> RTE.Apply |> raiseRTE

    // A `FastOps` operator called directly, taken before any of the call machinery: no `ApplyContext`,
    // no builtin-table lookup, no `ArgSeq`. `tryFastOp` further down catches the same operators
    // arriving through an elided package wrapper -- `Stdlib.List.length` never reaches here.
    // An operator would take a read in flight as a value.
    match
      if anyPromiseIn registers newArgRegs then
        ValueNone
      else
        tryFastOpDirect registers applicable typeArgs newArgRegs
    with
    | ValueSome result ->
      if vm.stats.enabled then
        vm.stats.builtinCallCount <- vm.stats.builtinCallCount + 1L
      Registers.set registers putResultIn result
    | ValueNone ->

      let ctx : ApplyContext =
        { applicable = applicable
          typeArgs = typeArgs
          args = ArgSeq.ofNE registers newArgRegs
          tst = tst
          access = access
          putResultIn = putResultIn
          returnPc = currentFrame.programCounter + 1
          inPlace = false }

      match applicable.name with
      // The save chose an implementation and stored the fn it named, so there is nothing to
      // pick: call it exactly as a direct call would. This is the ordinary case for a call
      // whose self type was known when it was written, which is nearly all of them.
      | FQFnName.TraitMethod tm when (recordedImpl currentFrame tm).IsSome ->
        outcome <-
          applyRecordedImpl exeState vm currentFrame registers putResultIn ctx tm
      | FQFnName.TraitMethod tm ->
        outcome <-
          applyTraitMethod
            exeState
            vm
            currentFrame
            registers
            putResultIn
            typeArgs
            newArgRegs
            applicable
            tst
            ctx
            tm
      | FQFnName.Builtin builtin ->
        outcome <-
          applyBuiltin
            exeState
            vm
            currentFrame
            registers
            putResultIn
            access
            ctx
            builtin
      | FQFnName.Package pkg ->
        outcome <-
          applyPackageFn
            exeState
            vm
            currentFrame
            registers
            putResultIn
            typeArgs
            newArgRegs
            applicable
            access
            tst
            ctx
            pkg

  recordStage vm ApplyStage.ApplyTotal applyTotalAlloc
  outcome


/// The promise among an `Apply`'s operands, settled: `ApplyDone` when there is none.
let inline private forceOperand
  (vm : VMState)
  (registers : Dval array)
  (reg : Register)
  : ApplyOutcome =
  match registers[reg] with
  | DPromise p ->
    match Promises.settle vm registers reg p with
    | null -> ApplyRetry
    | t -> AwaitForce(t, reg)
  | _ -> ApplyDone


/// Which of an `Apply`'s arguments must land before the call. Calling a Dark function or a
/// lambda is not a use of what it is given; the callee itself always lands.
[<Struct>]
type private ArgForcing =
  /// None: a package function, or a lambda that only binds names.
  | ForceNone
  /// All: a trait method dispatches on its self argument's type.
  | ForceAll
  /// As `withoutWaiting` says.
  | ForceBuiltin of builtin : BuiltInFn
  /// The ones its patterns look at (`fun (a, b) -> ...`), if the call runs it.
  | ForceLambda of lambda : LambdaImpl

let inline private argForcingFor
  (exeState : ExecutionState)
  (callee : Dval)
  : ArgForcing =
  // A callee that is not found raises in `applyInstructionForced`, with its own message.
  match callee with
  | DApplicable(AppNamedFn named) ->
    match named.name with
    | FQFnName.Package _ -> ForceNone
    | FQFnName.TraitMethod _ -> ForceAll
    | FQFnName.Builtin b ->
      let mutable found = Unchecked.defaultof<BuiltInFn>
      if exeState.fns.builtIn.TryGetValue(b, &found) then
        ForceBuiltin found
      else
        ForceAll
  | DApplicable(AppLambda l) ->
    match l.impl with
    | HasCode impl -> ForceLambda impl
    | NoCode -> ForceNone
  | _ -> ForceNone

/// Whether argument `i` of this `Apply` (`soFar` applied before it) must land first.
let private argMustLand
  (forcing : ArgForcing)
  (soFar : int)
  (argCount : int)
  (i : int)
  (dv : Dval)
  : bool =
  match dv with
  | DPromise _ ->
    match forcing with
    | ForceNone -> false
    | ForceAll -> true
    | ForceBuiltin fn -> (withoutWaiting fn (soFar + i) dv).IsNone
    | ForceLambda lambda ->
      // Only a call that runs the lambda binds its patterns.
      soFar + argCount >= List.length lambda.patterns
      && (match List.tryItem (soFar + i) lambda.patterns with
          | Some pat -> letNeedsValue pat dv
          | None -> false)
  | _ -> false


/// One `Apply`: the callee lands (unless it is a closure holding reads), then the arguments
/// `argMustLand` says. One type test per operand when nothing is in flight. Inlined.
let inline private applyInstruction
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (putResultIn : Register)
  (thingToCallReg : Register)
  (typeArgs : List<TypeReference>)
  (newArgRegs : NEList<Register>)
  : ApplyOutcome =
  let mutable forcing =
    match registers[thingToCallReg] with
    | DPromise p when p.HasShell -> ApplyDone
    | _ -> forceOperand vm registers thingToCallReg
  if forcing.IsDone && anyPromiseIn registers newArgRegs then
    let callee = Pending.peek registers[thingToCallReg]
    let kind = argForcingFor exeState callee
    let soFar =
      match callee with
      | DApplicable(AppNamedFn n) -> List.length n.argsSoFar
      | _ -> 0
    let argCount = NEList.length newArgRegs
    let mutable i = 0
    let mutable rest = NEList.toList newArgRegs
    while forcing.IsDone && not (List.isEmpty rest) do
      match rest with
      | reg :: tail ->
        if argMustLand kind soFar argCount i registers[reg] then
          forcing <- forceOperand vm registers reg
        i <- i + 1
        rest <- tail
      | [] -> ()
  if not forcing.IsDone then
    forcing
  else
    applyInstructionForced
      exeState
      vm
      currentFrame
      registers
      putResultIn
      thingToCallReg
      typeArgs
      newArgRegs


/// Field-less enum values already built, by type name and case, shared because they cannot differ:
/// values are immutable and type names are content hashes. Only a construction that succeeded is
/// kept, so the checks it made stand for every later use.
let private fieldlessEnums =
  System.Collections.Concurrent.ConcurrentDictionary<struct (FQTypeName.FQTypeName *
  string), Dval>()

/// Build a record, an enum or an updated record into its register.
let private buildValue
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (inst : Instruction)
  : unit =
  let tst = currentFrame.typeSymbolTable

  match inst with
  | CreateRecord(recordReg, sourceTypeName, typeArgs, fields) ->
    let typeArgs = TypeReference.toVTs exeState.types tst typeArgs
    let fields = recordFieldsOfRegisters registers fields
    TypeChecker.DvalCreator.record
      exeState.types
      vm.threadID
      tst
      sourceTypeName
      typeArgs
      fields
    |> Registers.set registers recordReg

  | CreateEnum(enumReg, typeName, typeArgs, caseName, fields) ->
    // A case with no fields and no type arguments is the same value every time it is built, so the
    // first one built is handed out from then on: `None`, a `Result` role, a field-less variant of
    // any enum.
    let mutable kept = Unchecked.defaultof<Dval>
    if
      List.isEmpty fields
      && List.isEmpty typeArgs
      && fieldlessEnums.TryGetValue(struct (typeName, caseName), &kept)
    then
      Registers.set registers enumReg kept
    else
      let typeArgs = TypeReference.toVTs exeState.types tst typeArgs
      let fields = valuesOfRegisters registers fields
      let newEnum =
        TypeChecker.DvalCreator.enum
          exeState.types
          vm.threadID
          tst
          typeName
          typeArgs
          caseName
          fields
      match newEnum with
      // With no fields, the frame's type symbol table is folded in and never consulted, so the
      // result depends only on the type and the case, generic ones like `None` included.
      | DEnum(_, _, _, _, []) when List.isEmpty fields ->
        fieldlessEnums.TryAdd(struct (typeName, caseName), newEnum) |> ignore<bool>
      | _ -> ()
      Registers.set registers enumReg newEnum

  | CloneRecordWithUpdates(targetReg, originalRecordReg, fieldUpdates) ->
    match Pending.peek registers[originalRecordReg] with
    | DRecord(sourceTypeName, resolvedTypeName, typeArgs, originalFields) ->
      let fieldUpdates = recordFieldsOfRegisters registers fieldUpdates
      TypeChecker.DvalCreator.recordUpdate
        exeState.types
        vm.threadID
        tst
        sourceTypeName
        resolvedTypeName
        typeArgs
        originalFields
        fieldUpdates
      |> Registers.set registers targetReg
    | dv ->
      Dval.toValueType dv |> RTE.Records.UpdateNotRecord |> RTE.Record |> raiseRTE

  | _ ->
    Exception.raiseInternal
      "buildValue given an opcode it does not handle"
      [ "opcode", Opcode.index inst ]


/// A stored package value as the frame loading it gets it.
///
/// Stored package values must not leak the seeder's authority. When one is loaded, attach this
/// frame's access recursively to every callable inside it, so later calls use the loader's
/// permissions. An inert value has no callable to attach it to, and the copy would equal the
/// original, so it is handed over as it is stored.
let private packageValueFor
  (currentFrame : CallFrame)
  (v : PackageValue.PackageValue)
  : Dval =
  if v.isInert then v.body else Dval.captureValueAccess currentFrame.access v.body

/// The value a `LoadValue` loads.
let private loadValue
  (exeState : ExecutionState)
  (currentFrame : CallFrame)
  (name : FQValueName.FQValueName)
  : Dval =
  match name with
  | FQValueName.Builtin builtin ->
    let mutable v = Unchecked.defaultof<BuiltInValue>
    if exeState.values.builtIn.TryGetValue(builtin, &v) then
      Dval.captureValueAccess currentFrame.access v.body
    else
      raiseRTE (RTE.ValueNotFound name)
  | FQValueName.Package pkg ->
    match exeState.values.package pkg with
    | Some v -> packageValueFor currentFrame v
    | None -> raiseRTE (RTE.ValueNotFound name)
  | FQValueName.Secret hash ->
    match exeState.values.secret hash with
    | Some s -> DSecret s
    | None -> raiseRTE (RTE.ValueNotFound name)


/// An operator call answered as its `Apply` would answer it in `tryFastOpDirect`: true when it
/// was, with the result in the `Apply`'s register. False changes nothing, and the `LoadVal` and
/// the `Apply` then run as usual.
let private tryQuickOp (registers : Dval array) (op : QuickOp) : bool =
  // Two `Int64`s, the common case, go straight to `NumOps`, which is where the general path ends
  // up. Anything it declines takes the general path.
  let int64s =
    if op.IsTrait && op.Second >= 0 then
      match registers[op.Args.head] with
      | DInt64 x ->
        match registers[op.Second] with
        | DInt64 y ->
          NumOps.int64Op ValueSome (fun _ -> ValueNone) ValueNone op.Tag x y
        | _ -> ValueNone
      | _ -> ValueNone
    else
      ValueNone
  match int64s with
  | ValueSome v ->
    Registers.set registers op.Dst v
    true
  | ValueNone ->
    if anyPromiseIn registers op.Args then
      false
    else
      let result =
        // `/`, `%` and `**` come only from `quickTraitTag`, and only `NumOps` answers them.
        if op.IsTrait && op.Tag >= FastOps.divide then
          match op.Args.tail with
          | [ secondReg ] ->
            FastOps.evalNumbers op.Tag registers[op.Args.head] registers[secondReg]
          | _ -> ValueNone
        elif op.IsTrait then
          fastTraitOp registers op.Tag op.Args
        else
          fastBuiltinOp registers op.Tag op.Args
      match result with
      | ValueSome v ->
        Registers.set registers op.Dst v
        true
      | ValueNone -> false


/// Why the synchronous run of a frame's instructions stopped.
/// A reference union: its cases without data are shared singletons, so the common answers
/// allocate nothing, and returning one copies a pointer rather than a struct of every case's fields.
type private FrameStep =
  /// The root frame's block ended. The caller returns its result.
  | FrameBlockEnded
  /// A builtin that had to wait. Its result goes in this register.
  | FrameAwaitBuiltin of fbCall : Task<Dval> * fbReg : Register
  /// An operand of the instruction under the counter is a read still in flight. Wait for it, write
  /// its value into this register, and run the instruction; the counter does not move.
  | FrameAwaitForce of ffTask : Task<Dval> * ffReg : Register
  /// The run is over but a read it never looked at is still in flight: wait for it, then end
  /// the block again. The wait never faults; the failure is raised at the return.
  | FrameAwaitReads of frTask : Task<Dval>
  /// A builtin's apply chain is waiting on its continuation. When it lands, `drive` it on.
  | FrameAwaitContinuation of
    fcTask : Task<Dval> *
    fcReg : Register *
    fcPc : int *
    fcNext : (Dval -> Dval) *
    fcFinish : (Dval -> unit)
  /// The counter is sitting on a field access the drain could not answer: a receiver call.
  | FrameRareOpcode
  /// The VM's instruction budget ran out. Nothing is half-done: the counter sits on the instruction
  /// that has not run, and the frame resumes exactly there once the scheduler refills the budget.
  | FrameBudget

  member this.IsBlockEnded =
    match this with
    | FrameBlockEnded -> true
    | _ -> false


/// The value the instruction at <param at> produced, for whatever is watching.
///
/// Reported when the next instruction starts, after a return into the frame, and when the block
/// ends, since the last instruction has no next one. A register that holds nothing is an
/// instruction that has not finished (the counter can sit after a jump or a preemption), and is
/// not reported.
let private noteFinishedValue
  (exeState : ExecutionState)
  (vm : VMState)
  (registers : Dval array)
  (instrData : InstrData)
  (at : int)
  : unit =
  if exeState.tracing.collectExprValues && at >= 0 then
    match Map.tryFind at instrData.symbols.Value.exprAt with
    | Some(struct (exprId, reg)) ->
      let v = registers[reg]
      if not (isNull (box v)) then
        exeState.tracing.storeExprResult exprId vm.currentFrame.id v
    | None -> ()


/// The full check of a frame's result against its declared return type, for when the quick one
/// could not tell.
let private frameReturnTypeCheckFull
  (exeState : ExecutionState)
  (tst : TypeSymbolTable)
  (expectedReturnType : TypeReference)
  (resultOfFrame : Dval)
  (fnName : FQFnName.FQFnName)
  : unit =
  match TypeChecker.unify exeState.types tst expectedReturnType resultOfFrame with
  | Ok _ -> ()
  | Error _path ->
    let expectedVT = TypeReference.toVT exeState.types tst expectedReturnType
    // A package fn's frame checks against its return type with the aliases resolved; the error
    // names the type as written.
    let declared =
      match fnName with
      | FQFnName.Package hash ->
        match exeState.packageFnCallCache.TryGetValue hash with
        | true, callData -> callData.fn.returnType
        | _ -> expectedReturnType
      | _ -> expectedReturnType
    RuntimeError.Applications.FnResultNotExpectedType(
      fnName,
      Some declared,
      expectedVT,
      Dval.toValueType resultOfFrame,
      resultOfFrame
    )
    |> RuntimeError.Apply
    |> raiseRTE


/// A quick check of the lambda's result against every fn it was passed to. `true`
/// means it passed. `false` means we couldn't tell quickly, so the slower
/// `lambdaReturnTypeCheckFull` decides.
let rec private lambdaLinksPass
  (exeState : ExecutionState)
  (vm : VMState)
  (e : LambdaReturnExpectation voption)
  (resultOfFrame : Dval)
  : bool =
  match e with
  | ValueNone -> true
  | ValueSome x ->
    let passes =
      // Asked first: it needs neither the live check (a check that no longer applies passes
      // anyway) nor a unify, and a callback returning a number or a `Bool` is the common case.
      TypeChecker.fitsWithNothingToBind x.typeSymbolTable x.returnType resultOfFrame
      || not (isLive vm x)
      || (match
            TypeChecker.tryUnifyWithAliases
              exeState.types
              x.typeSymbolTable
              x.returnType
              resultOfFrame
          with
          | ValueSome tst ->
            x.typeSymbolTable <- tst
            true
          | ValueNone -> false)
    passes && lambdaLinksPass exeState vm x.outer resultOfFrame

/// The full check of a lambda's result against every fn it was passed to. If it fails,
/// the error names the outermost fn, the one the person called. The type it shows may
/// come from a stricter fn further in.
let private lambdaReturnTypeCheckFull
  (exeState : ExecutionState)
  (vm : VMState)
  (e : LambdaReturnExpectation)
  (resultOfFrame : Dval)
  : unit =
  let mutable link = ValueSome e
  let mutable outermost = e
  let mutable broken = ValueNone
  while link.IsSome do
    let x = link.Value
    if isLive vm x then
      outermost <- x
      match
        (TypeChecker.unify
          exeState.types
          x.typeSymbolTable
          x.returnType
          resultOfFrame)
      with
      | Ok tst -> x.typeSymbolTable <- tst
      | Error _path -> broken <- ValueSome x
    link <- x.outer
  match broken with
  | ValueNone -> ()
  | ValueSome b ->
    let expectedVT =
      (TypeReference.toVT exeState.types b.typeSymbolTable b.returnType)
    RuntimeError.Applications.LambdaResultNotExpectedType(
      outermost.fnName,
      outermost.paramIndex,
      outermost.paramName,
      Some b.returnType,
      expectedVT,
      Dval.toValueType resultOfFrame,
      resultOfFrame
    )
    |> RuntimeError.Apply
    |> raiseRTE


/// Type-check what a frame is returning: a function frame against its declared return type, a
/// lambda frame against the parameter it was passed to, if any.
let private checkFrameReturnType
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (resultOfFrame : Dval)
  : unit =
  let retTcAlloc = allocNow vm
  match currentFrame.executionPoint with
  | Source -> ()
  | Lambda _ ->
    match currentFrame.expectedLambdaReturn with
    | ValueNone -> ()
    | ValueSome e ->
      if
        lambdaLinksPass exeState vm currentFrame.expectedLambdaReturn resultOfFrame
      then
        recordStage vm ApplyStage.FrameReturnTypeCheck retTcAlloc
        ()
      else
        recordStage vm ApplyStage.FrameReturnTypeCheck retTcAlloc
        lambdaReturnTypeCheckFull exeState vm e resultOfFrame
  | Function fnName ->
    // Recorded when the frame was pushed. Builtins never get a frame, so a Function frame always
    // carries one; the fallback keeps the match total rather than asserting.
    let expectedReturnType =
      match currentFrame.expectedReturnType with
      | ValueSome t -> t
      | ValueNone ->
        match fnName with
        | FQFnName.Builtin builtin -> exeState.fns.builtIn[builtin].returnType
        | FQFnName.Package _
        | FQFnName.TraitMethod _ -> RTE.FnNotFound fnName |> raiseRTE

    let tst = currentFrame.typeSymbolTable
    // Every frame return checks its result, so the same sync-first treatment as the argument checks
    // applies: skip the bind when the answer needs no type lookup.
    if TypeChecker.argFitsWithNothingToBind tst expectedReturnType resultOfFrame then
      recordStage vm ApplyStage.FrameReturnTypeCheck retTcAlloc
      ()
    else
      match
        TypeChecker.tryUnifyWithAliases
          exeState.types
          tst
          expectedReturnType
          resultOfFrame
      with
      | ValueSome _ ->
        recordStage vm ApplyStage.FrameReturnTypeCheck retTcAlloc
        ()
      | ValueNone ->
        recordStage vm ApplyStage.FrameReturnTypeCheck retTcAlloc
        frameReturnTypeCheckFull exeState tst expectedReturnType resultOfFrame fnName


/// Hand a finished frame's result to its parent, or record it as the whole run's result: the pop,
/// the trace records, the parent's register and program counter. The caller runs
/// `checkFrameReturnType` first where there is a parent.
let inline private popFrame
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (resultOfFrame : Dval)
  // What the frame's continuation already answered, if `returnFromFrame` ran it before the pop.
  (earlyOut : Dval voption)
  : ApplyOutcome =
  match currentFrame.parent with
  | ValueSome(parentFrame, regOfParentToPutResultInto, pcOfParent) ->
    // Every package fn frame has a parent, so this is the one place its pop is seen.
    if exeState.tracing.traceEffects then
      match currentFrame.executionPoint with
      | Function(FQFnName.Package hash) -> exeState.tracing.leaveFunction hash
      | _ -> ()

    // Record per-package-fn timing on frame return
    if vm.stats.enabled && vm.stats.detailedTiming then
      match vm.framePushTimestamps.TryGetValue(currentFrame.id) with
      | true, pushTs ->
        let elapsed = Profiler.now () - pushTs
        match currentFrame.executionPoint with
        | Function(FQFnName.Package(Hash h as hash)) ->
          // A recursive fn's time counts once, at its outermost call; the calls inside it are
          // already in that time.
          let mutable open' = 1
          vm.openPackageFns.TryGetValue(hash, &open') |> ignore<bool>
          if open' <= 1 then
            vm.openPackageFns.Remove(hash) |> ignore<bool>
            vm.stats.recordPackageFn (h, elapsed)
          else
            vm.openPackageFns[hash] <- open' - 1
            vm.stats.recordPackageFn (h, 0L)
        | _ -> ()
        vm.framePushTimestamps.Remove(currentFrame.id) |> ignore<bool>
      | false, _ -> ()

    let framePopAlloc = allocNow vm
    vm.currentFrame <- parentFrame

    let next = currentFrame.continuation
    if not (obj.ReferenceEquals(next, null)) then
      // A frame a builtin asked for: its result goes to the builtin's continuation, and what
      // that answers, or asks for next, is what reaches the parent. The frame is handed back
      // first, since the continuation may push the next one.
      let finish = currentFrame.finish
      // The continuation is the builtin's, so it runs under the builtin's access again.
      vm.activeAccess <- currentFrame.requestAccess
      currentFrame.continuation <- Unchecked.defaultof<_>
      currentFrame.finish <- Unchecked.defaultof<_>
      returnFrame vm currentFrame
      recordStage vm ApplyStage.FramePop framePopAlloc
      drive
        exeState
        vm
        parentFrame
        regOfParentToPutResultInto
        pcOfParent
        next
        finish
        (match earlyOut with
         | ValueSome out -> out
         | ValueNone -> next resultOfFrame)
        true
    else
      Registers.set parentFrame.registers regOfParentToPutResultInto resultOfFrame
      parentFrame.programCounter <- pcOfParent
      // Last, after everything above that still reads the popped frame. `resultOfFrame` came out
      // of its registers before the pop and is now in the parent's.
      returnFrame vm currentFrame
      recordStage vm ApplyStage.FramePop framePopAlloc
      ApplyDone
  | ValueNone ->
    vm.finalResult <- ValueSome resultOfFrame
    ApplyDone


/// The drain's one way to park on a read still in flight: settle the promise, remember which
/// register held it, and ask for the instruction to be run again -- now if the read had already
/// landed, or once it lands.
///
/// `inline`, with the drain's three locals passed by reference, because that is what keeps them
/// LOCALS. A plain function taking them would need a closure over the drain's frame, and the
/// drain runs on every instruction of every program. Twenty-two opcodes did this by hand, three
/// lines each, inside a `| DPromise p ->` arm.
let inline private parkOnRead
  (vm : VMState)
  (registers : Dval array)
  (reg : Register)
  (p : Promise)
  (retry : bool byref)
  (force : Task<Dval> byref)
  (forceReg : int byref)
  : unit =
  retry <- true
  force <- Promises.settle vm registers reg p
  forceReg <- reg


/// Return from a frame that has no continuation waiting on it: the check of its result, then the
/// pop into its parent, which is the current frame after.
let private returnToParent
  (exeState : ExecutionState)
  (vm : VMState)
  (frame : CallFrame)
  (result : Dval)
  : unit =
  match frame.parent with
  | ValueSome(struct (parent, reg, pc)) when not vm.stats.enabled ->
    // A function's result that fits its declared type by its case is the check passing; anything
    // else, and every lambda's result, takes the full check.
    match frame.expectedReturnType with
    | ValueSome t when
      TypeChecker.argFitsWithNothingToBind frame.typeSymbolTable t result
      ->
      ()
    | _ -> checkFrameReturnType exeState vm frame result
    if exeState.tracing.traceEffects then
      match frame.executionPoint with
      | Function(FQFnName.Package hash) -> exeState.tracing.leaveFunction hash
      | _ -> ()
    vm.currentFrame <- parent
    Registers.set parent.registers reg result
    parent.programCounter <- pc
    returnFrame vm frame
  | _ ->
    checkFrameReturnType exeState vm frame result
    popFrame exeState vm frame result ValueNone |> ignore<ApplyOutcome>


let private bindOneAgain (r : Dval array) (pat : LetPattern) (arg : Dval) : bool =
  match pat with
  | LPVariable(reg, _) ->
    Registers.set r reg arg
    true
  | _ -> assignLetPattern r pat arg

/// Bind the arguments of a repeated request into a frame's cleared registers, as
/// `bindLambdaParams` does for a new frame. `false` on the wrong count or a pattern that does not
/// match, so the ordinary path can raise the error.
let private bindAgain
  (r : Dval array)
  (pats : List<LetPattern>)
  (arg : Dval)
  (second : Dval voption)
  : bool =
  match pats with
  | [ pat ] -> second.IsNone && bindOneAgain r pat arg
  | [ pat; pat2 ] ->
    match second with
    | ValueSome second -> bindOneAgain r pat arg && bindOneAgain r pat2 second
    | ValueNone -> false
  | _ -> false

/// The frame of a lambda a builtin asked for has returned, its continuation has answered `out`, and
/// that answer is a request for the same lambda again (`List.fold`'s next element). Bind the new
/// arguments and run the frame from the top, rather than popping it and pushing one just like it:
/// no frame table insert or remove, no pool, no lambda lookups and no live check of its
/// expectation, which is the parent's and so still applies.
///
/// `false`, with nothing changed that the ordinary path does not set again, for anything else:
/// another lambda, a read in flight, a pattern that does not match, or a view collecting values,
/// which then sees a frame per element as before.
let private tryRunAgain
  (exeState : ExecutionState)
  (vm : VMState)
  (frame : CallFrame)
  (out : Dval)
  : bool =
  match frame.appliedLambda with
  | ValueNone -> false
  | ValueSome applied ->
    if
      exeState.tracing.collectExprValues || hostRequested vm || not (requested vm)
    then
      false
    else
      match vm.pendingApplicable with
      | AppLambda requestedLambda when
        obj.ReferenceEquals(requestedLambda, applied.lambda)
        ->
        let arg = vm.pendingArg
        let second = vm.pendingSecond
        if
          (match arg with
           | DPromise _ -> true
           | _ -> false)
          || (match second with
              | ValueSome(DPromise _) -> true
              | _ -> false)
          || Pending.isWait out
        then
          false
        else
          let r = frame.registers
          System.Array.Clear(r, 0, r.Length)
          if not (bindAgain r applied.patterns arg second) then
            System.Array.Clear(r, 0, r.Length)
            false
          else
            assignRegisters r applied.lambda.closedRegisters
            match applied.selfRegister with
            | Some selfReg -> r[selfReg] <- DApplicable(AppLambda applied.lambda)
            | None -> ()
            if exeState.tracing.collectFrames then
              noteRunInPlace
                exeState
                vm
                frame
                (match second with
                 | ValueSome s -> [ arg; s ]
                 | ValueNone -> [ arg ])
            frame.continuation <- vm.pendingNext
            frame.programCounter <- 0
            vm.pendingNext <- Unchecked.defaultof<_>
            vm.pendingApplicable <- Unchecked.defaultof<_>
            vm.pendingArg <- DUnit
            vm.pendingSecond <- ValueNone
            if vm.stats.enabled then
              vm.stats.framePushCount <- vm.stats.framePushCount + 1L
            true
      | _ -> false


/// `popFrame`, unless the frame can run again in place (`tryRunAgain`).
let private returnFromFrame
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (resultOfFrame : Dval)
  : ApplyOutcome =
  // A frame a builtin asked for a lambda in: its continuation runs first, before the pop, so that
  // if it asks for the same lambda again this frame can run it again (`tryRunAgain`). It runs as
  // it would after the pop: under the builtin's access, with the parent current, so an error it
  // raises names the stack without this frame. Detailed timing wants a push per call, so it
  // keeps the old order.
  let earlyOut =
    match currentFrame.appliedLambda with
    | ValueSome _ when not (vm.stats.enabled && vm.stats.detailedTiming) ->
      vm.activeAccess <- currentFrame.requestAccess
      match currentFrame.parent with
      | ValueSome(parent, _, _) -> vm.currentFrame <- parent
      | ValueNone -> ()
      let out = currentFrame.continuation resultOfFrame
      // The continuation may have run other frames at this depth; put this one back
      noteOnStack vm currentFrame
      vm.currentFrame <- currentFrame
      ValueSome out
    | _ -> ValueNone
  if
    (match earlyOut with
     | ValueSome out -> tryRunAgain exeState vm currentFrame out
     | ValueNone -> false)
  then
    ApplyDone
  else
    popFrame exeState vm currentFrame resultOfFrame earlyOut


/// Run the VM's frames, from the current one, until something needs the caller: a wait, a receiver
/// call, the budget, or the end of the root frame's block. Calls and returns switch frames here,
/// a return to a builtin's continuation included, so none of them leaves this loop.
let private runFrames (exeState : ExecutionState) (vm : VMState) : FrameStep =
  // No local `raiseRTE` alias: F# doesn't lift it out of the loop below, so it becomes a closure
  // over the VM, allocated on every call.
  let mutable currentFrame = vm.currentFrame
  let mutable registers = currentFrame.registers
  let mutable instrData = currentFrame.instrData
  let mutable counter = currentFrame.programCounter
  let mutable running = true
  let mutable going = true
  let mutable step = FrameBlockEnded
  // Set only if an `Apply` below has to wait for something. A struct, so carrying it costs nothing.
  let mutable pending = ApplyDone

  // The scheduler's instruction budget, counted down in a local and written back on the way out. One
  // decrement and one compare per instruction (the BEAM's reductions); `vm.budget` is negative for a
  // VM nobody schedules, and a negative never reaches zero. Zero stops the loop with the counter on
  // the instruction that has not run, and it reports `FrameBudget`.
  let mutable budget = vm.budget

  // Read once rather than per instruction. A builtin can turn the counters on (`Instrumentation`),
  // so they are read again after every `Apply` and `LoadValue`, the instructions that run code.
  let mutable statsOn = vm.stats.enabled
  let collecting = exeState.tracing.collectExprValues

  // Every turn of a frame costs one unit of budget, not only its instructions: entering it here,
  // and entering it again by a call or a return. A lambda with an empty body (`fun x -> x`) runs
  // none, so `List.map` applying it over a long list pushed and returned a frame per element
  // without the budget moving, and the process could be neither preempted nor cancelled until the
  // list was done. Charged before anything else, so a frame stopped on it re-enters exactly as it was.
  if budget > 0L then budget <- budget - 1L
  if budget = 0L then
    step <- FrameBudget
    going <- false

  // An operand that is a read still in flight (`DPromise`): the instruction is not run, the
  // promise is settled (`Promises.settle`), and the instruction is tried again, now (`retry` with
  // no `force`) or once the read lands (`force` is its task; the loop stops with the counter on
  // this instruction). Plain locals, never captured by a closure, so they cost nothing.
  let mutable retry = false
  let mutable force : Task<Dval> = null
  let mutable forceReg = 0

  // The operator calls this loop answers itself (`quicken`). None while something is collecting
  // values: the pair's `LoadVal` would not report the operator it loaded. Looked up again only
  // when a call or a return moves to other instructions.
  let mutable quick = if collecting then Array.empty else quickOpsFor instrData

  while going do
    while running && budget <> 0L && counter < instrData.instructions.Length do
      budget <- budget - 1L

      // The value the PREVIOUS instruction produced.
      //
      // Here because every way of getting to the next instruction passes through here: finishing
      // one inline, returning from a call that pushed a frame, resuming after the budget ran out.
      // Hooking the advance instead would mean hooking each of them.
      //
      // A jump arrives here too, and the instruction it jumped over never ran, so its register
      // holds nothing; `noteValue` checks for that rather than this needing to know.
      if counter > 0 && collecting then
        noteFinishedValue exeState vm registers instrData (counter - 1)

      let inst = instrData.instructions[counter]

      match inst with
      // Records, enums and record updates are built here; only an operand still in flight stops the
      // drain.
      | CreateRecord _
      | CloneRecordWithUpdates _
      | CreateEnum _ ->
        if statsOn then vm.stats.instructionCount <- vm.stats.instructionCount + 1L

        let allocBefore =
          if statsOn then System.GC.GetAllocatedBytesForCurrentThread() else 0L

        // Fields are stored as they are (`DvalCreator`); only an update's starting record is
        // looked at, through its shell if it has one.
        (match inst with
         | CloneRecordWithUpdates(_, original, _) ->
           match registers[original] with
           | DPromise p when not p.HasShell ->
             parkOnRead vm registers original p &retry &force &forceReg
           | _ -> ()
         | _ -> ())

        // A landed operand runs the instruction again at once; one still in flight stops the
        // drain with the counter on it.
        let landedRetry = retry && isNull force
        let handled =
          if retry then
            if not (isNull force) then
              pending <- AwaitForce(force, forceReg)
              running <- false
            retry <- false
            force <- null
            false
          else
            buildValue exeState vm currentFrame registers inst
            true

        if statsOn then
          let tag = Opcode.index inst
          if tag >= 0 && tag < vm.stats.allocByOpcode.Length then
            let delta = System.GC.GetAllocatedBytesForCurrentThread() - allocBefore
            if delta > 0L then
              vm.stats.allocByOpcode[tag] <- vm.stats.allocByOpcode[tag] + delta
            vm.stats.countByOpcode[tag] <- vm.stats.countByOpcode[tag] + 1L

        if handled then counter <- counter + 1
        elif not landedRetry then running <- false

      | LoadValue(createTo, name) ->
        if statsOn then vm.stats.instructionCount <- vm.stats.instructionCount + 1L
        Registers.set registers createTo (loadValue exeState currentFrame name)
        statsOn <- vm.stats.enabled
        counter <- counter + 1

      // An operator call: this `LoadVal` and the `Apply` after it, answered from the registers.
      // Only when the budget would have run the `Apply` too, so preemption falls where it did, and
      // counted as the two instructions and one builtin call they are.
      | LoadVal _ when
        quick.Length > 0
        && not (isNull quick[counter])
        && budget <> 0L
        && tryQuickOp registers quick[counter]
        ->
        budget <- budget - 1L
        if statsOn then
          vm.stats.instructionCount <- vm.stats.instructionCount + 2L
          vm.stats.builtinCallCount <- vm.stats.builtinCallCount + 1L
          for at in counter .. counter + 1 do
            let tag = Opcode.index instrData.instructions[at]
            if tag >= 0 && tag < vm.stats.countByOpcode.Length then
              vm.stats.countByOpcode[tag] <- vm.stats.countByOpcode[tag] + 1L
        counter <- counter + 2

      // A field that exists is read here; a miss (no such field, or not a record) leaves
      // the drain so `runRareOpcode` can try it as a receiver call (`p.show`), which
      // needs the impl index and may await.
      | GetRecordField(targetReg, recordReg, fieldName) ->
        if statsOn then vm.stats.instructionCount <- vm.stats.instructionCount + 1L
        if fieldName = "" then
          RTE.Records.FieldAccessEmptyFieldName |> RTE.Record |> raiseRTE
        let handled =
          // Through a shell: the field is there whether or not its neighbours have landed.
          match Pending.peek registers[recordReg] with
          | DRecord(_, _, _, fields) ->
            let mutable value = Unchecked.defaultof<Dval>
            if fields.TryGetValue(fieldName, &value) then
              Registers.set registers targetReg value
              true
            else
              false
          // Tuple indices are stored as field names. An index in range is answered here; a name
          // that is not an index (`t.show`) leaves the drain, since an impl's self type can be a
          // tuple and that is a receiver call.
          | DTuple(first, second, rest) ->
            match tupleIndexOfFieldName fieldName with
            | Some 1 ->
              Registers.set registers targetReg first
              true
            | Some 2 ->
              Registers.set registers targetReg second
              true
            | Some n when n <= 2 + List.length rest ->
              Registers.set registers targetReg (List.item (n - 3) rest)
              true
            | _ -> false
          // A field access on a read still in flight settles it first: the field belongs to the
          // value, and the value has not landed.
          | DPromise p ->
            parkOnRead vm registers recordReg p &retry &force &forceReg
            false
          | _ ->
            // No such field in the shell: maybe a receiver call (`p.show`), which wants the value.
            match registers[recordReg] with
            | DPromise p ->
              parkOnRead vm registers recordReg p &retry &force &forceReg
              false
            | _ -> false
        if handled then
          counter <- counter + 1
        elif retry then
          // Landed: the value is in the register and the instruction runs again on the next turn.
          // Not yet: stop with the counter on it.
          if not (isNull force) then
            pending <- AwaitForce(force, forceReg)
            running <- false
          retry <- false
          force <- null
        else
          running <- false

      // `Apply` runs here too; only a genuine wait stops the drain.
      | Apply(putResultIn, thingToCallReg, typeArgs, newArgRegs) ->
        if statsOn then vm.stats.instructionCount <- vm.stats.instructionCount + 1L
        let allocBefore =
          if statsOn then System.GC.GetAllocatedBytesForCurrentThread() else 0L

        // The frame this pushes records `currentFrame.programCounter + 1` as where to resume the
        // caller, and this loop tracks the counter in a local, so the field has to be caught up first
        // or the callee returns to the wrong instruction.
        currentFrame.programCounter <- counter

        let calls = instrData.directCalls
        let call = if calls.Length > 0 then calls[counter] else null
        let direct =
          match registers[thingToCallReg] with
          // The builtin `directCalls` found for this `Apply`, still in the register its `LoadVal`
          // filled, and in this state's table.
          | callee when
            not (isNull call)
            && obj.ReferenceEquals(callee, call.Callee)
            && obj.ReferenceEquals(call.Builtins, exeState.fns.builtIn)
            ->
            callPlainBuiltin
              exeState
              vm
              currentFrame
              registers
              putResultIn
              (call.Builtin :?> BuiltInFn)
              newArgRegs
          | DApplicable(AppNamedFn named) when List.isEmpty typeArgs ->
            tryCallDirect
              exeState
              vm
              currentFrame
              registers
              putResultIn
              named
              newArgRegs
          | _ -> ValueNone
        pending <-
          match direct with
          | ValueSome outcome -> outcome
          | ValueNone ->
            applyInstruction
              exeState
              vm
              currentFrame
              registers
              putResultIn
              thingToCallReg
              typeArgs
              newArgRegs
        statsOn <- vm.stats.enabled

        if statsOn then
          let tag = Opcode.index inst
          if tag >= 0 && tag < vm.stats.allocByOpcode.Length then
            let delta = System.GC.GetAllocatedBytesForCurrentThread() - allocBefore
            if delta > 0L then
              vm.stats.allocByOpcode[tag] <- vm.stats.allocByOpcode[tag] + delta
            vm.stats.countByOpcode[tag] <- vm.stats.countByOpcode[tag] + 1L

        match pending with
        // Nothing to wait for. Step past it, and stop only if it pushed a frame for the outer loop.
        | ApplyDone ->
          counter <- counter + 1
          match vm.frameToPush with
          // A self tail call, refilled in place (`refillForTailCall`): start over here rather than
          // leave the drain to be entered again on the same frame.
          | ValueSome frame when obj.ReferenceEquals(frame, currentFrame) ->
            vm.frameToPush <- ValueNone
            counter <- 0
          | ValueSome _ -> running <- false
          | ValueNone -> ()
        // An operand was a read that landed; its value is in the register now. Same instruction
        // again.
        | ApplyRetry -> pending <- ApplyDone
        // Hand the wait back to the caller, with the counter still on this instruction. The caller
        // steps past it once the result is in its register (a force: the caller runs it again).
        | _ -> running <- false
      | _ ->
        if statsOn then vm.stats.instructionCount <- vm.stats.instructionCount + 1L

        let allocBefore =
          if statsOn then System.GC.GetAllocatedBytesForCurrentThread() else 0L

        match inst with
        | LoadVal(reg, value) ->
          // `LoadVal` loads compiled references to named functions without an
          // access value. If the next instruction calls that reference, the
          // new frame supplies the current access. If the reference escapes as
          // a value, capture the current access here so a later call stays
          // authorized. Already-captured values are left unchanged. A reference
          // with type args (`Stdlib.List.map<'a, 'b>`) captures this frame's type
          // symbols too, so its `'a` means the same wherever it is called.
          Registers.set
            registers
            reg
            (match value with
             | DApplicable(AppNamedFn fn) when
               fn.access.IsNone
               && not (consumedByNextApply instrData.instructions counter reg)
               ->
               DApplicable(
                 AppNamedFn
                   { fn with
                       access = Some currentFrame.access
                       typeSymbolTable =
                         if List.isEmpty fn.typeArgs then
                           fn.typeSymbolTable
                         else
                           currentFrame.typeSymbolTable }
               )
             | _ -> value)
        | CopyVal(copyTo, copyFrom) ->
          Registers.set registers copyTo (registers[copyFrom])
        // `skipRhs` is set on the left side's check. If that one raises, the right side
        // hasn't run, so the error gives its type as unknown.
        | Or(createTo, operand, skipRhs) ->
          match registers[operand] with
          | DBool true as b ->
            Registers.set registers createTo b
            match skipRhs with
            | Some skip -> counter <- counter + skip
            | None -> ()
          | DBool false as b -> Registers.set registers createTo b
          | DPromise p -> parkOnRead vm registers operand p &retry &force &forceReg
          | v ->
            let err =
              match skipRhs with
              | Some _ ->
                RTE.Bools.OrOnlySupportsBooleans(Dval.toValueType v, VT.unknown)
              | None -> RTE.Bools.OrOnlySupportsBooleans(VT.bool, Dval.toValueType v)
            raiseRTE (RTE.Bool err)
        | And(createTo, operand, skipRhs) ->
          match registers[operand] with
          | DBool false as b ->
            Registers.set registers createTo b
            match skipRhs with
            | Some skip -> counter <- counter + skip
            | None -> ()
          | DBool true as b -> Registers.set registers createTo b
          | DPromise p -> parkOnRead vm registers operand p &retry &force &forceReg
          | v ->
            let err =
              match skipRhs with
              | Some _ ->
                RTE.Bools.AndOnlySupportsBooleans(Dval.toValueType v, VT.unknown)
              | None ->
                RTE.Bools.AndOnlySupportsBooleans(VT.bool, Dval.toValueType v)
            raiseRTE (RTE.Bool err)


        // == Working with Variables ==
        | CheckLetPatternAndExtractVars(valueReg, pat) ->
          let dv = registers[valueReg]
          // Fast path for the common single-variable let binding. It copies the value without
          // looking at it, so `let pages = ...` keeps a read in flight; every other pattern
          // inspects the value and forces it.
          match pat with
          | LPVariable(extractTo, _) -> Registers.set registers extractTo dv
          | _ ->
            match dv with
            | DPromise p when letNeedsValue pat dv ->
              parkOnRead vm registers valueReg p &retry &force &forceReg
            | _ ->
              match pat with
              | LPUnit ->
                match dv with
                | DUnit -> ()
                | _ -> raiseRTE (RTE.Let(RTE.Lets.PatternDoesNotMatch(dv, pat)))
              | _ ->
                if not (assignLetPattern registers pat dv) then
                  raiseRTE (RTE.Let(RTE.Lets.PatternDoesNotMatch(dv, pat)))


        // The first field is unused. The instruction keeps its shape: it carries an opcode
        // and is in the content hash, so narrowing it would renumber a format for no gain.
        | VarNotFound(_targetRegIfDB, varName) ->
          raiseRTE (RTE.VariableNotFound varName)



        // == Working with Basic Types ==
        | CreateString(targetReg, segments) ->
          let pieces = ResizeArray<string>()

          // A loop, not `List.iter` with a lambda: the lambda would capture the force locals
          // above and turn them into heap cells.
          let mutable rest = segments
          while not retry && not (List.isEmpty rest) do
            match rest with
            | seg :: tail ->
              (match seg with
               | Text s -> pieces.Add s
               | Interpolated reg ->
                 match registers[reg] with
                 | DString s -> pieces.Add s
                 | DPromise p ->
                   parkOnRead vm registers reg p &retry &force &forceReg
                 | dv ->
                   let vt = Dval.toValueType dv
                   raiseRTE (
                     RTE.String(RTE.Strings.Error.NonStringInInterpolation(vt, dv))
                   ))
              rest <- tail
            | [] -> ()

          // Normalized as `+` and `String.join` are, so equal text compares equal however built.
          if not retry then
            Registers.set
              registers
              targetReg
              (DString(String.concatNormalized (pieces.ToArray())))


        // == Flow Control ==
        // -- Jumps --
        | JumpBy jumpBy -> counter <- counter + jumpBy
        | JumpByIfFalse(jumpBy, condReg) ->
          match registers[condReg] with
          | DBool false -> counter <- counter + jumpBy
          | DBool true -> ()
          | DPromise p -> parkOnRead vm registers condReg p &retry &force &forceReg
          | dv ->
            raiseRTE (
              RTE.Bool(RTE.Bools.ConditionRequiresBool(Dval.toValueType dv, dv))
            )

        // Extract Ok/Some. For Error/None, set this call's return value and skip
        // its remaining instructions. Normal return-type checks still apply.
        // Keep counter updates outside local functions: capturing it would allocate
        // on every run of this instruction loop, even when no `?` is executed.
        | Unwrap(target, source, returns) ->
          let value = registers[source]
          // `?` asks what the value IS, so a read still in flight is settled first. Without this
          // `(readSomething ())?` answers "not an Option or Result" about a promise, which is the
          // shape of every other value-inspecting opcode here (`docs/processes.md`, reads in
          // flight).
          match value with
          | DPromise p -> parkOnRead vm registers source p &retry &force &forceReg
          | _ ->

            let failure =
              match value with
              | DEnum(_, typeName, _, caseName, fields) ->
                let isResult =
                  typeName = FQTypeName.fqPackage (PackageRefs.Type.Stdlib.result ())
                let isOption =
                  typeName = FQTypeName.fqPackage (PackageRefs.Type.Stdlib.option ())
                // Checked on success too, so a mismatch fails whatever the value.
                match returns with
                | Some expected when (isResult || isOption) && expected <> typeName ->
                  raiseRTE (RTE.Unwrap(RTE.Unwraps.UnwrapContainerMismatch value))
                | _ -> ()
                match caseName, fields with
                | "Ok", [ inner ] when isResult ->
                  Registers.set registers target inner
                  ValueNone
                | "Some", [ inner ] when isOption ->
                  Registers.set registers target inner
                  ValueNone
                // The frame may return a different success type, so the operand's
                // success type must not travel with the failure.
                | "Error", [ error ] when isResult ->
                  ValueSome(
                    DEnum(
                      typeName,
                      typeName,
                      [ ValueType.Unknown; Dval.toValueType error ],
                      "Error",
                      [ error ]
                    )
                  )
                | "None", [] when isOption ->
                  ValueSome(
                    DEnum(typeName, typeName, [ ValueType.Unknown ], "None", [])
                  )
                | _ ->
                  raiseRTE (RTE.Unwrap(RTE.Unwraps.UnwrapOperandNotContainer value))
              | _ ->
                raiseRTE (RTE.Unwrap(RTE.Unwraps.UnwrapOperandNotContainer value))
            match failure with
            | ValueSome failure ->
              Registers.set registers instrData.resultReg failure
              counter <- instrData.instructions.Length
            | ValueNone -> ()

        // -- Match --
        | CheckMatchPatternAndExtractVars(valueReg, pat, failJump) ->
          // Fast path for common single-variable match
          match pat with
          | MPVariable reg -> Registers.set registers reg (registers[valueReg])
          | _ ->
            match matchSimpleCase registers pat registers[valueReg] with
            | 1 -> ()
            | 0 -> counter <- counter + failJump
            | _ ->
              match registers[valueReg] with
              | DPromise p when matchNeedsValue pat registers[valueReg] ->
                parkOnRead vm registers valueReg p &retry &force &forceReg
              | _ ->
                let buf = vm.matchBindings
                buf.Clear()
                if checkAndExtractMatchPattern buf pat registers[valueReg] then
                  // Written only now that the whole pattern has matched, so a pattern that failed
                  // partway leaves the frame untouched. An index loop, not `for x in buf`, which
                  // boxes the enumerator.
                  for i in 0 .. buf.Count - 1 do
                    let struct (reg, value) = buf[i]
                    Registers.set registers reg value
                else
                  counter <- counter + failJump
        | MatchUnmatched(valueReg) ->
          match registers[valueReg] with
          | DPromise p -> parkOnRead vm registers valueReg p &retry &force &forceReg
          | unmatchedValue ->
            raiseRTE (RTE.Match(RTE.Matches.MatchUnmatched unmatchedValue))


        // == Working with Collections ==
        | CreateList(listReg, itemsToAddRegs) ->
          // Items are stored as they are; holding a read makes the list a promise.
          let itemsToAdd = readRegs registers itemsToAddRegs
          Registers.set
            registers
            listReg
            (TypeChecker.DvalCreator.list vm.threadID VT.unknown itemsToAdd)
        | CreateDict(dictReg, entries) ->
          let mutable rest = entries
          while not retry && not (List.isEmpty rest) do
            match rest with
            | (keyReg, _) :: tail ->
              // A key is hashed, so it lands; values are stored as they are.
              (match registers[keyReg] with
               | DPromise p ->
                 parkOnRead vm registers keyReg p &retry &force &forceReg
               | _ -> ())
              rest <- tail
            | [] -> ()
          if not retry then
            let regs = registers
            let entries =
              entries
              |> List.map (fun (keyReg, valueReg) -> (regs[keyReg], regs[valueReg]))
            Registers.set
              registers
              dictReg
              (TypeChecker.DvalCreator.dict vm.threadID VT.unknown VT.unknown entries)
        | CreateTuple(tupleReg, firstReg, secondReg, theRestRegs) ->
          // Parts are stored as they are; holding a read makes the tuple a promise.
          let first = registers[firstReg]
          let second = registers[secondReg]
          let theRest = readRegs registers theRestRegs
          Registers.set
            registers
            tupleReg
            (Pending.wrap (DTuple(first, second, theRest)))


        // == Working with Custom Data ==
        // -- Enums --
        | CreateLambda(lambdaReg, impl) ->
          // Captures are taken as they are; the body waits where it looks.
          // The fn this lambda is written in, for call stacks. If it's written inside
          // another lambda, use the fn that lambda was written in.
          let writtenIn =
            match currentFrame.executionPoint with
            | Lambda(_, _, Some outer) -> ValueSome outer
            | Lambda(_, _, None) -> ValueNone
            | ep -> ValueSome ep

          Registers.set
            registers
            lambdaReg
            ({ exprId = impl.exprId
               impl = HasCode impl
               closedRegisters = closedOver registers impl.registersToCloseOver
               typeSymbolTable = currentFrame.typeSymbolTable
               access = currentFrame.access
               expectedReturn = ValueNone
               writtenIn = writtenIn }
             |> AppLambda
             |> DApplicable
             |> Pending.wrap)



        // == Working with things that Apply (fns, lambdas) ==
        // `add (increment 1L) (3L)` and store results in `putResultIn`
        | RaiseNRE(names, nre) -> raiseRTE (RTE.ParseTimeNameResolution(names, nre))

        // A compiler marker, not an instruction. `RT.DebugSymbols.split` collects every one of
        // these into the symbol table and removes it, on every path that turns an expression into
        // something runnable, so one reaching here means a path skipped the split.
        | TraceExpr(exprId, _) ->
          Exception.raiseInternal
            "TraceExpr reached the interpreter: some path built instructions without splitting out the symbol table"
            [ "exprId", exprId ]

        // CLEANUP: consider renaming this to something like "RequireExprToReturnUnit"
        | CheckIfFirstExprIsUnit(exprId, reg) ->
          match registers[reg] with
          | DUnit -> ()
          | DPromise p -> parkOnRead vm registers reg p &retry &force &forceReg
          | dval ->
            RTE.Statements.FirstExpressionMustBeUnit(
              exprId,
              ValueType.Known KTUnit,
              Dval.toValueType dval,
              dval
            )
            |> RuntimeError.Statement
            |> raiseRTE
        // Unreachable: these six were filtered out above, but the match must be exhaustive.
        | CreateRecord _
        | CloneRecordWithUpdates _
        | CreateEnum _
        | LoadValue _
        | GetRecordField _
        | Apply _ -> ()

        if retry then
          // The operand was a read in flight. Landed: the value is in the register, and the
          // instruction runs again on the next turn. Not yet: stop with the counter on it. The
          // flags are reset here, on the rare path, rather than on every instruction.
          if not (isNull force) then
            pending <- AwaitForce(force, forceReg)
            running <- false
          retry <- false
          force <- null
        else
          if statsOn then
            let tag = Opcode.index inst
            if tag >= 0 && tag < vm.stats.allocByOpcode.Length then
              let delta = System.GC.GetAllocatedBytesForCurrentThread() - allocBefore
              if delta > 0L then
                vm.stats.allocByOpcode[tag] <- vm.stats.allocByOpcode[tag] + delta
              vm.stats.countByOpcode[tag] <- vm.stats.countByOpcode[tag] + 1L

          counter <- counter + 1


    // A call pushed a frame: run it. Its parent link already says where to come back to.
    match vm.frameToPush with
    | ValueSome frame ->
      vm.frameToPush <- ValueNone
      currentFrame.programCounter <- counter
      noteOnStack vm frame
      vm.currentFrame <- frame
      currentFrame <- frame
      registers <- frame.registers
      counter <- frame.programCounter
      if not (obj.ReferenceEquals(frame.instrData, instrData)) then
        instrData <- frame.instrData
        quick <- if collecting then Array.empty else quickOpsFor instrData
      running <- true
      if budget > 0L then budget <- budget - 1L
      if budget = 0L then
        step <- FrameBudget
        going <- false
    | ValueNone ->
      match pending with
      | AwaitBuiltin(call, reg) ->
        step <- FrameAwaitBuiltin(call, reg)
        going <- false
      | AwaitForce(task, reg) ->
        step <- FrameAwaitForce(task, reg)
        going <- false
      | AwaitContinuation(ply, reg, pc, next, finish) ->
        step <- FrameAwaitContinuation(ply, reg, pc, next, finish)
        going <- false
      | ApplyRetry
      | ApplyDone ->
        if counter >= instrData.instructions.Length then
          // The last instruction of a block. Every other value is reported by the next
          // iteration, and for this one there is none.
          if counter > 0 && collecting then
            noteFinishedValue exeState vm registers instrData (counter - 1)
          if
            currentFrame.parent.IsSome
            && obj.ReferenceEquals(currentFrame.continuation, null)
          then
            returnToParent exeState vm currentFrame registers[instrData.resultReg]
            currentFrame <- vm.currentFrame
            registers <- currentFrame.registers
            counter <- currentFrame.programCounter
            if not (obj.ReferenceEquals(currentFrame.instrData, instrData)) then
              instrData <- currentFrame.instrData
              quick <- if collecting then Array.empty else quickOpsFor instrData
            if budget > 0L then budget <- budget - 1L
            if budget = 0L then
              step <- FrameBudget
              going <- false
          elif currentFrame.parent.IsSome then
            // A frame a builtin asked for: its result goes to the builtin's continuation here,
            // which runs the next element in this frame or the next frame, without leaving the
            // loop. The counter and budget are written back first, as the loop's exit would.
            currentFrame.programCounter <- counter
            vm.budget <- budget
            let result = registers[instrData.resultReg]
            checkFrameReturnType exeState vm currentFrame result
            let outcome = returnFromFrame exeState vm currentFrame result
            budget <- vm.budget
            statsOn <- vm.stats.enabled
            currentFrame <- vm.currentFrame
            registers <- currentFrame.registers
            counter <- currentFrame.programCounter
            if not (obj.ReferenceEquals(currentFrame.instrData, instrData)) then
              instrData <- currentFrame.instrData
              quick <- if collecting then Array.empty else quickOpsFor instrData
            match outcome with
            | AwaitContinuation(ply, reg, pc, next, finish) ->
              step <- FrameAwaitContinuation(ply, reg, pc, next, finish)
              going <- false
            | _ ->
              if budget > 0L then budget <- budget - 1L
              if budget = 0L then
                step <- FrameBudget
                going <- false
          else
            step <- FrameBlockEnded
            going <- false
        else
          // Budget first: a loop that stopped with the budget at zero stopped for that reason,
          // whatever instruction it happens to be sitting on. If that instruction is a rare
          // opcode, the next slice stops on it again with budget to spare and reports it then.
          step <- if budget = 0L then FrameBudget else FrameRareOpcode
          going <- false

  currentFrame.programCounter <- counter
  vm.budget <- budget
  step




/// The trait a receiver call's pick is remembered under in `implSelectionMemo`: none, since the
/// call names only a method. No trait hashes to "", so it cannot collide with a dispatch entry,
/// and it shares that memo's `implGeneration` invalidation exactly.
let private receiverMemoTrait = Hash ""

/// The fn `self.methodName` calls, or `None` if no trait gives `self` that method. A pick made
/// under the current generation is remembered, so a receiver call seen before skips scanning every
/// candidate for the method.
let private receiverImpl
  (exeState : ExecutionState)
  (methodName : string)
  (self : KnownType)
  : Option<FQFnName.Package> =
  // Read before the candidates, as dispatch does, so a fold in between cannot stamp a stale
  // pick with the new generation.
  let generation = exeState.fns.implGeneration ()
  let mutable hit = Unchecked.defaultof<struct (int * FQFnName.Package)>
  if
    exeState.fns.implSelectionMemo.TryGetValue(
      struct (exeState.branchId, receiverMemoTrait, methodName, self),
      &hit
    )
    && (let struct (g, _) = hit in g = generation)
  then
    let struct (_, fnHash) = hit
    (Some fnHash)
  else
    let candidates = exeState.fns.implCandidatesByMethod exeState.branchId methodName
    // Two TRAITS that both declare this method is an ambiguity, and it is settled here
    // rather than by `select`. `select` breaks a tie by the stamp of the op that added the
    // implementation, which is the right answer for rivals of ONE trait (they share a
    // signature, so the pick is invisible) and the wrong one across two: `p.describe`
    // would silently mean whichever trait was written later. The at-rest checker's
    // `receiverCall` accepts a call only when exactly one trait matches; an ambiguous one
    // it reports as a field-access error, so this is the only place the ambiguity is named.
    let applicable = Traits.applicable candidates self
    let traits = applicable |> List.map (fun c -> c.trait_) |> List.distinct
    match traits with
    | _ :: _ :: _ ->
      RTE.Trait(
        RTE.Traits.MethodAmbiguous(
          methodName,
          ValueType.Known self,
          traits |> List.map FQTraitName.Package
        )
      )
      |> raiseRTE
    | _ ->

      match Traits.select candidates self with
      | Traits.NoImpl -> None
      | Traits.Selected c ->
        match Map.tryFind methodName c.methods with
        | Some fnHash ->
          exeState.fns.implSelectionMemo[struct (exeState.branchId,
                                                 receiverMemoTrait,
                                                 methodName,
                                                 self)] <-
            struct (generation, fnHash)
          Some fnHash
        | None -> None
      | Traits.Ambiguous cs ->
        RTE.Trait(
          RTE.Traits.MethodAmbiguous(
            methodName,
            ValueType.Known self,
            cs |> List.map (fun c -> FQTraitName.Package c.trait_)
          )
        )
        |> raiseRTE


/// The four opcodes that can still need the package store: CreateRecord, CloneRecordWithUpdates,
/// CreateEnum and LoadValue.
///
/// Its own `task` so the interpreter loop's state machine stays statically compilable: six binds
/// nested two matches deep inside the loop stopped F#'s resumable code reducing it (FS3511), which
/// downgrades the whole loop to the dynamic implementation.
/// `p.show` where `p` has no field `show`: a receiver call. Exactly one visible
/// impl (of any trait) with a method of that name for `p`'s type gives the
/// method's fn with `p` as its first argument: the RESULT when that is the only
/// argument (`p.show` is the whole call), else the method with `p` bound, called
/// with the rest (`a.add(b)`). None means the field access was simply wrong; several is
/// an ambiguity the caller resolves by naming the trait (`Show.show p`).
let private receiverMethod
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (receiver : Dval)
  (methodName : string)
  : Task<Option<Dval>> =
  match Dval.toValueType receiver with
  | ValueType.Unknown -> Task.FromResult None
  | ValueType.Known self ->
    match receiverImpl exeState methodName self with
    | None -> Task.FromResult None
    | Some fnHash ->
      // Chosen by the receiver's type, so by whoever made the value.
      let access = Permissions.Access.forCallersCode currentFrame.access
      let applicable =
        AppNamedFn
          { name = FQFnName.Package fnHash
            typeSymbolTable = TST.empty
            typeArgs = []
            approvalName = None
            access = Some access
            argsSoFar = []
            boundImpls = [] }
      match exeState.fns.package fnHash with
      | Some fn when NEList.length fn.parameters = 1 ->
        task {
          match!
            exeState.callApplicable
              exeState
              access
              applicable
              (NEList.singleton receiver)
          with
          | Ok result -> return Some result
          | Error(rte, nested) ->
            vm.nestedCallStack <- nested
            return raiseRTE rte
        }
      | _ ->
        Task.FromResult(
          Some(
            DApplicable(
              AppNamedFn
                { name = FQFnName.Package fnHash
                  typeSymbolTable = TST.empty
                  typeArgs = []
                  approvalName = None
                  access = Some access
                  argsSoFar = [ receiver ]
                  boundImpls = [] }
            )
          )
        )

let private runRareOpcode
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  (registers : Dval array)
  (inst : Instruction)
  : Task =
  match inst with
  | GetRecordField(targetReg, recordReg, fieldName) ->
    let receiver = registers[recordReg]
    task {
      match! receiverMethod exeState vm currentFrame receiver fieldName with
      | Some applicable -> Registers.set registers targetReg applicable
      | None ->
        match receiver with
        | DRecord _ ->
          RTE.Records.FieldAccessFieldNotFound fieldName |> RTE.Record |> raiseRTE
        | DTuple(_, _, rest) ->
          RTE.Records.FieldAccessTupleIndexOutOfRange(
            fieldName,
            2 + List.length rest
          )
          |> RTE.Record
          |> raiseRTE
        | dv ->
          RTE.Records.FieldAccessNotRecord(Dval.toValueType dv)
          |> RTE.Record
          |> raiseRTE
    }
  // `runFrames` only reports `FrameRareOpcode` for a field access the drain could not answer.
  | _ ->
    Exception.raiseInternal
      "an opcode the drain runs reached the rare path"
      [ "opcode", Opcode.index inst ]



/// Run the rare opcode under the frame's counter. It can wait (a receiver call runs the method),
/// so it is a task; it writes the VM as it completes, on whatever thread completes it, and the
/// loop does not look at the VM until it is done.
let private runRareStep
  (exeState : ExecutionState)
  (vm : VMState)
  (currentFrame : CallFrame)
  : System.Threading.Tasks.Task<unit> =
  task {
    let registers = currentFrame.registers
    let instrData = currentFrame.instrData
    if vm.stats.enabled then
      vm.stats.instructionCount <- vm.stats.instructionCount + 1L

    let inst = instrData.instructions[currentFrame.programCounter]
    let allocBefore =
      if vm.stats.enabled then System.GC.GetAllocatedBytesForCurrentThread() else 0L

    do! runRareOpcode exeState vm currentFrame registers inst

    if vm.stats.enabled then
      let tag = Opcode.index inst
      if tag >= 0 && tag < vm.stats.allocByOpcode.Length then
        // Clamped at zero: these arms await, and this counter is per-thread, so a resume on another
        // thread makes the odd delta meaningless rather than merely noisy.
        let delta = System.GC.GetAllocatedBytesForCurrentThread() - allocBefore
        if delta > 0L then
          vm.stats.allocByOpcode[tag] <- vm.stats.allocByOpcode[tag] + delta
        vm.stats.countByOpcode[tag] <- vm.stats.countByOpcode[tag] + 1L

    currentFrame.programCounter <- currentFrame.programCounter + 1
  }


/// Why one slice stopped. The scheduler's whole view of the interpreter, and the unscheduled
/// driver's too: there is one loop (`executeSync`), and this is what it hands back.
type StepOutcome =
  /// The run finished with this value.
  | StepDone of Dval
  /// The budget ran out with work left. Step again when it is this process's turn.
  | StepBudget
  /// Something has to be waited for. When `wait` completes, run `resume` on the stepping thread,
  /// then step again, or wait for what it answers, when what landed has to wait again. `wait` is
  /// a builtin's or package call's result (the ordinary case: `resume` writes it into the frame's
  /// register), or one of the rare opcodes and the deferred return-type check, which advance the
  /// VM themselves as they complete (`resume` is then a no-op). Either way nothing else touches
  /// the VM until `wait` is done and `resume` has run.
  | StepAwait of
    wait : System.Threading.Tasks.Task *
    resume : (unit -> StepOutcome voption)


/// A step the loop could not finish synchronously, as what to wait for and what to do when it
/// lands. The loop parks here; whoever drives it (the scheduler, or `driveToEnd` for an
/// unscheduled run) waits and calls `resume` on its own thread.
///
/// The frame is the VM's current one, read here rather than handed in: a continuation that
/// waits from a frame's return belongs to the parent, which is current once the frame has
/// popped, and the frame the loop was stepping is back in the pool by then.
let rec private awaitOf
  (exeState : ExecutionState)
  (vm : VMState)
  (step : FrameStep)
  : StepOutcome =
  let frame = vm.currentFrame
  // A chain that waits again from its resume (a continuation that waits twice in a row) is
  // parked on again.
  let waitAgain (outcome : ApplyOutcome) : StepOutcome voption =
    match outcome with
    | AwaitContinuation(t, reg, pc, next, finish) ->
      ValueSome(
        awaitOf exeState vm (FrameAwaitContinuation(t, reg, pc, next, finish))
      )
    | _ -> ValueNone
  match step with
  | FrameAwaitBuiltin(running, reg) ->
    StepAwait(
      running,
      // A request made after the wait starts a chain (`landBuiltin`).
      fun () -> waitAgain (landBuiltin exeState vm frame reg running.Result) // landed
    )
  | FrameAwaitContinuation(running, reg, pc, next, finish) ->
    // Parked on a builtin's continuation (a callable it asked for has returned, and what the
    // builtin does with that waits). Driven on when it lands.
    StepAwait(
      running,
      fun () ->
        waitAgain (drive exeState vm frame reg pc next finish running.Result true) // landed
    )
  | FrameAwaitForce(task, reg) ->
    // Parked on the read. The wait never faults: a read that failed stays a promise in the
    // register, and the instruction's next try raises it through `Promises.settle`, at the force
    // point and naming the read.
    let landed =
      task.ContinueWith(
        (fun (_ : Task<Dval>) -> ()),
        TaskContinuationOptions.ExecuteSynchronously
      )
    StepAwait(
      landed,
      fun () ->
        if task.IsCompletedSuccessfully then
          Registers.set frame.registers reg task.Result
        ValueNone
    )
  | FrameAwaitReads task ->
    let landed =
      task.ContinueWith(
        (fun (_ : Task<Dval>) -> ()),
        TaskContinuationOptions.ExecuteSynchronously
      )
    StepAwait(landed, (fun () -> ValueNone))
  | FrameRareOpcode ->
    // Writes the VM as it completes, on whatever thread completes it; the process is parked
    // meanwhile and nobody looks at the VM until `wait` is done.
    StepAwait(runRareStep exeState vm frame, (fun () -> ValueNone))
  | FrameBudget -> StepBudget
  | FrameBlockEnded ->
    Exception.raiseInternal "a finished block is not a wait" [ "vm", vm.threadID ]


/// The interpreter loop: run `vm` until it finishes, has to wait, or exhausts `vm.budget`. The
/// scheduler's step, and what an unscheduled run drives to the end (`driveToEnd`).
///
/// A `task` that completes synchronously still allocates the `Task` it returns: one allocation
/// per entry, which is nothing for a script and a great deal for a builtin applying a lambda
/// per element, and nearly every such lambda is arithmetic, a comparison or a push that never
/// waits. So the loop has no builder: it runs until something has to be waited for and hands
/// that back as a `StepOutcome`. The scheduler parks on it; `driveToEnd` awaits it in place
/// and calls back in.
///
/// `vm.budget` is the caller's: set it before every slice. The root frame's access must already
/// be seeded (`seedRootAccess`), which `executeUnder` does for an unscheduled run.
let executeSync (exeState : ExecutionState) (vm : VMState) : StepOutcome =
  let mutable bail = ValueNone

  while ValueOption.isNone bail && vm.finalResult.IsNone do
    let step = runFrames exeState vm
    // Where the run stopped, which is not where it started when it made calls.
    let currentFrame = vm.currentFrame
    let registers = currentFrame.registers
    let instrData = currentFrame.instrData

    match step with
    | FrameBlockEnded -> ()
    | FrameBudget -> bail <- ValueSome StepBudget
    // Rare by construction, and running one can await, so it is handed over rather than tried.
    | FrameRareOpcode -> bail <- ValueSome(awaitOf exeState vm step)
    | FrameAwaitBuiltin(call, reg) ->
      if call.IsCompletedSuccessfully then
        match landBuiltin exeState vm currentFrame reg call.Result with
        | AwaitContinuation(t2, reg2, pc2, next2, finish2) ->
          bail <-
            ValueSome(
              awaitOf
                exeState
                vm
                (FrameAwaitContinuation(t2, reg2, pc2, next2, finish2))
            )
        | _ -> ()
      else
        bail <- ValueSome(awaitOf exeState vm step)
    | FrameAwaitForce(task, reg) ->
      // Landed between the check and here: the value goes in and the instruction runs again.
      if task.IsCompletedSuccessfully then
        Registers.set registers reg task.Result
      else
        bail <- ValueSome(awaitOf exeState vm step)
    | FrameAwaitReads _ -> bail <- ValueSome(awaitOf exeState vm step)
    | FrameAwaitContinuation(t, reg, pc, next, finish) ->
      if t.IsCompletedSuccessfully then
        match drive exeState vm currentFrame reg pc next finish t.Result true with
        | AwaitContinuation(t2, reg2, pc2, next2, finish2) ->
          bail <-
            ValueSome(
              awaitOf
                exeState
                vm
                (FrameAwaitContinuation(t2, reg2, pc2, next2, finish2))
            )
        | _ -> ()
      else
        bail <- ValueSome(awaitOf exeState vm step)

    if ValueOption.isNone bail && step.IsBlockEnded then
      let resultOfFrame = registers[instrData.resultReg]

      // The end of the run forces a read still in flight: nothing leaves as a promise. The
      // frame stays; once the read lands the block ends again, with a value this time.
      match resultOfFrame with
      | DPromise p ->
        match Promises.settle vm registers instrData.resultReg p with
        | null ->
          returnFromFrame exeState vm currentFrame registers[instrData.resultReg]
          |> ignore<ApplyOutcome>
        | task ->
          bail <-
            ValueSome(
              awaitOf exeState vm (FrameAwaitForce(task, instrData.resultReg))
            )
      | _ ->
        // A run does not end until every read it made has, and a read nobody looked at
        // that failed fails the run here, naming the read (the rule a JS unhandled
        // rejection follows). The frame stays while one is still in flight.
        match Promises.outstanding vm with
        | ValueSome p when not p.Task.IsCompleted ->
          bail <- ValueSome(awaitOf exeState vm (FrameAwaitReads p.Task))
        | ValueSome p -> raiseReadFailure vm p p.Task
        | ValueNone ->
          returnFromFrame exeState vm currentFrame resultOfFrame
          |> ignore<ApplyOutcome>

  match bail with
  | ValueSome outcome -> outcome
  | ValueNone ->
    match vm.finalResult with
    | ValueSome dv -> StepDone dv
    | ValueNone -> Exception.raiseInternal "No finalResult found" []


/// An unscheduled run (a test's `execute`, the LSP, a host that runs a function itself): the
/// same loop the scheduler steps, driven to the end here. Nothing preempts it: its budget is
/// negative, so `StepBudget` never comes.
///
/// No `task { }`: under the mono interpreter (the browser's non-AOT build) its state machine
/// blocks on `Task.InternalWait` when it resumes, which is fatal on the browser's one thread
/// ("Cannot wait on monitors on this runtime"). So a wait that has landed is consumed in place,
/// and one that hasn't gets a continuation; nothing here waits.
///
/// The continuation runs in the `ExecutionContext` the run waited in, as it would after an
/// `await`. `UnsafeOnCompleted` alone runs it in whatever context the thread that ended the wait
/// has, which for a wait ended on the pool is none: the run woke up with no `Scheduler.Current`.
/// The package test runner runs like this, inside `withStoreSnapshot`; woken so, its next
/// `Exec.select` asked the process-wide scheduler about tests spawned in the CLI's, and said "no
/// process has this handle". Only under load, when a wait was still out when it was asked.
/// `Capture` reads the context rather than copying it, and the callback is made once per run,
/// so a wait allocates nothing more than it did.
let private driveToEnd
  (exeState : ExecutionState)
  (vm : VMState)
  (first : StepOutcome)
  : Task<Dval> =
  let finished = TaskCompletionSource<Dval>()
  // What a `task` does with a throw: a cancellation cancels, anything else faults.
  let fail (e : exn) =
    match e with
    | :? System.OperationCanceledException as oce ->
      finished.TrySetCanceled oce.CancellationToken |> ignore<bool>
    | _ -> finished.TrySetException e |> ignore<bool>
  // One wait is outstanding at a time, so one continuation serves every suspension of the run,
  // rather than a closure per suspension.
  let pendingWait = ref Unchecked.defaultof<Task>
  let pendingResume = ref (fun () -> ValueNone)
  let pendingContext = ref (null : System.Threading.ExecutionContext)
  let landed = ref Unchecked.defaultof<System.Action>
  let stepOn (resumed : StepOutcome voption) : StepOutcome =
    match resumed with
    | ValueSome outcome -> outcome
    | ValueNone -> executeSync exeState vm
  let rec run (from : StepOutcome) : unit =
    try
      let mutable outcome = from
      let mutable stop = false
      while not stop do
        match outcome with
        | StepDone dv ->
          finished.TrySetResult dv |> ignore<bool>
          stop <- true
        | StepBudget ->
          Exception.raiseInternal
            "budget bail outside the scheduler"
            [ "vm", vm.threadID ]
        | StepAwait(wait, resume) when wait.IsCompleted ->
          // Rethrows a fault as itself, as `do!` did, rather than wrapped.
          wait.GetAwaiter().GetResult() // landed
          outcome <- stepOn (resume ())
        | StepAwait(wait, resume) ->
          stop <- true
          pendingWait.Value <- wait
          pendingResume.Value <- resume
          pendingContext.Value <- System.Threading.ExecutionContext.Capture()
          // The registration `await` itself makes, without the state machine around it.
          wait.GetAwaiter().UnsafeOnCompleted landed.Value
    with e ->
      fail e
  let carryOn () =
    let wait = pendingWait.Value
    let resume = pendingResume.Value
    try
      wait.GetAwaiter().GetResult() // landed
      run (stepOn (resume ()))
    with e ->
      fail e
  let carryOnIn = System.Threading.ContextCallback(fun _ -> carryOn ())
  landed.Value <-
    System.Action(fun () ->
      match pendingContext.Value with
      | null -> carryOn ()
      | context -> System.Threading.ExecutionContext.Run(context, carryOnIn, null))
  run first
  finished.Task


/// Seed the root frame with the access the run starts under: what `executeUnder` does before
/// running, and `Scheduler.Spawn` before stepping.
let seedRootAccess (access : Permissions.Access) (vm : VMState) : unit =
  vm.currentFrame.access <- access
  vm.activeAccess <- access


/// Run `vm` with its root frame under `access`.
///
/// Which access seeds the root frame is the whole of the callback question. A
/// borrowed VM applying a callback for a builtin has no parent frame of its
/// own, so unless the *invoking* frame's access is handed across here, the
/// callback starts from the run's base access and the invoking function's
/// restrictions never reach it. Direct and builtin-mediated calls must obey
/// the same restrictions.
/// Builtin callers pass their current `vm.activeAccess`; host-initiated runs
/// pass the state's own access through `execute`.
///
/// A run that had to wait answers that wait (`Pending.ofTask`).
let executeUnder
  (exeState : ExecutionState)
  (access : Permissions.Access)
  (vm : VMState)
  : Dval =
  seedRootAccess access vm
  match executeSync exeState vm with
  | StepDone dv -> dv
  | bailed -> Pending.ofTask (driveToEnd exeState vm bailed)

/// Host-initiated: a run that begins from the state's own access.
let execute (exeState : ExecutionState) (vm : VMState) : Dval =
  executeUnder exeState exeState.access vm
