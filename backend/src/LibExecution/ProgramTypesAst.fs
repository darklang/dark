module LibExecution.ProgramTypesAst

open Prelude
open ProgramTypes

/// Return an expression's direct children in source order, including children
/// inside pipes, match guards and cases, and string interpolations. Recursive
/// walkers can process the returned list to visit the full tree.
let rec subExprs (expr : Expr) : List<Expr> =
  match expr with
  | EUnit _
  | EBool _
  | EInt8 _
  | EUInt8 _
  | EInt16 _
  | EUInt16 _
  | EInt32 _
  | EUInt32 _
  | EInt64 _
  | EInt64Suffixed _
  | EUInt64 _
  | EInt128 _
  | EUInt128 _
  | EBigInt _
  | EFloat64 _
  | EFloat64Suffixed _
  | EFloat32 _
  | EDecimal _
  | EChar _
  | EVariable _
  | EArg _
  | ESelf _
  | EValue _
  | EFnName _ -> []

  | EString(_, segments) ->
    segments
    |> List.choose (fun s ->
      match s with
      | StringText _ -> None
      | StringInterpolation e -> Some e)

  | EUnwrap(_, operand) -> [ operand ]
  | EIf(_, cond, thenExpr, elseExpr) -> cond :: thenExpr :: Option.toList elseExpr
  | EMatch(_, arg, cases) ->
    arg
    :: (cases |> List.collect (fun c -> Option.toList c.whenCondition @ [ c.rhs ]))
  | EPipe(_, lhs, parts) -> lhs :: List.collect pipeSubExprs parts
  | ELet(_, _, _, value, body) -> [ value; body ]
  | EStatement(_, first, next) -> [ first; next ]

  | EList(_, items) -> items
  // Keys are expressions too. Visiting only the values hid a call made in a
  // key from the permission analysis, which then reported the fn complete and
  // effect-free.
  | EDict(_, pairs) -> pairs |> List.collect (fun (key, value) -> [ key; value ])
  | ESet(_, items) -> items
  | ETuple(_, first, second, rest) -> first :: second :: rest
  | EEnum(_, _, _, _, fields) -> fields
  | ERecord(_, _, _, fields) -> List.map snd fields
  | ERecordFieldAccess(_, record, _) -> [ record ]
  | ERecordUpdate(_, record, updates) ->
    record :: (updates |> NEList.toList |> List.map snd)

  | EInfix(_, _, lhs, rhs, _) -> [ lhs; rhs ]
  | ELambda(_, _, body) -> [ body ]
  | EApply(_, fnExpr, _, args) -> fnExpr :: NEList.toList args

/// The expressions nested directly in one part of a pipeline.
and pipeSubExprs (pe : PipeExpr) : List<Expr> =
  match pe with
  | EPipeLambda(_, _, body) -> [ body ]
  | EPipeInfix(_, _, rhs, _) -> [ rhs ]
  | EPipeFnCall(_, _, _, args, _) -> args
  | EPipeEnum(_, _, _, fields) -> fields
  | EPipeVariable(_, _, args) -> args


let rec symbolsUsedInExpr (expr : Expr) : Set<string> =
  let r = symbolsUsedInExpr

  match expr with
  // simple values
  | EUnit _
  | EBool _
  | EInt8 _
  | EUInt8 _
  | EInt16 _
  | EUInt16 _
  | EInt32 _
  | EUInt32 _
  | EInt64 _
  | EInt64Suffixed _
  | EUInt64 _
  | EInt128 _
  | EUInt128 _
  | EBigInt _
  | EFloat64 _
  | EFloat64Suffixed _
  | EFloat32 _
  | EDecimal _
  | EChar _ -> Set.empty

  | EString(_, segments) ->
    segments
    |> List.map (fun s ->
      match s with
      | StringText _ -> Set.empty
      | StringInterpolation e -> r e)
    |> Set.unionMany

  // simple structures
  | ETuple(_, first, second, theRest) ->
    [ r first; r second; theRest |> List.map r |> Set.unionMany ] |> Set.unionMany

  | EList(_, exprs) -> exprs |> List.map r |> Set.unionMany

  | EDict(_, pairs) ->
    pairs |> List.map (fun (k, v) -> Set.union (r k) (r v)) |> Set.unionMany

  | ESet(_, items) -> items |> List.map r |> Set.unionMany


  // variables
  | EVariable(_, var) -> Set.singleton var
  | EArg(_, _) -> Set.empty

  | ELet(_, _, _, rhs, next) -> Set.union (r rhs) (r next)


  // flow control
  | EIf(_, condExpr, ifExpr, elseExprMaybe) ->
    match elseExprMaybe with
    | None -> Set.union (r condExpr) (r ifExpr)
    | Some elseExpr -> Set.unionMany [ r condExpr; r ifExpr; r elseExpr ]

  | EMatch(_, target, cases) ->
    let targetVars = r target
    let whenVars =
      cases
      |> List.map (fun c ->
        match c.whenCondition with
        | None -> Set.empty
        | Some w -> r w)
      |> Set.unionMany
    let rhsVars = cases |> List.map _.rhs |> List.map r |> Set.unionMany
    Set.unionMany [ targetVars; whenVars; rhsVars ]

  | EPipe(_, expr, parts) ->
    Set.union
      (r expr)
      (parts |> List.map (fun p -> symbolsUsedInPipeExpr p) |> Set.unionMany)


  // custom data
  | EEnum(_, _, _, _, fields) -> fields |> List.map r |> Set.unionMany

  | ERecord(_, _, _, fields) ->
    fields |> List.map (fun (_, e) -> r e) |> Set.unionMany

  | ERecordFieldAccess(_, expr, _) -> r expr

  | ERecordUpdate(_, expr, updates) ->
    Set.union
      (r expr)
      (updates |> NEList.toList |> List.map (fun (_, e) -> r e) |> Set.unionMany)

  | EValue(_, _) -> Set.empty

  // things that can be applied
  | EInfix(_, _, left, right, _) -> Set.union (r left) (r right)
  | EFnName(_, _, _, _) -> Set.empty
  | ELambda(_, _, body) -> r body
  | EApply(_, thingToApply, _, args) ->
    Set.unionMany
      [ r thingToApply; args |> NEList.toList |> List.map r |> Set.unionMany ]

  | EUnwrap(_, operand) -> r operand
  | EStatement(_, expr, next) -> Set.union (r expr) (r next)
  | ESelf _ -> Set.empty

and symbolsUsedInPipeExpr (pipeExpr : PipeExpr) : Set<string> =
  let r = symbolsUsedInExpr

  match pipeExpr with
  | EPipeLambda(_, _, body) -> r body
  | EPipeInfix(_, _, expr, _) -> r expr
  | EPipeFnCall(_, _, _, args, _) -> args |> List.map r |> Set.unionMany
  | EPipeEnum(_, _, _, fields) -> fields |> List.map r |> Set.unionMany
  | EPipeVariable(_, varName, args) ->
    args |> List.map r |> Set.unionMany |> Set.add varName


/// Finds unqualified names in an expr that resolved to package fns or values.
/// Used to reject nested fn names that would be ambiguous with a package item.
let rec unqualifiedResolvedNamesInExpr (expr : Expr) : Set<string> =
  let r = unqualifiedResolvedNamesInExpr

  match expr with
  // simple values
  | EUnit _
  | EBool _
  | EInt8 _
  | EUInt8 _
  | EInt16 _
  | EUInt16 _
  | EInt32 _
  | EUInt32 _
  | EInt64 _
  | EInt64Suffixed _
  | EUInt64 _
  | EInt128 _
  | EUInt128 _
  | EBigInt _
  | EFloat64 _
  | EFloat64Suffixed _
  | EFloat32 _
  | EDecimal _
  | EChar _ -> Set.empty

  | EString(_, segments) ->
    segments
    |> List.map (fun s ->
      match s with
      | StringText _ -> Set.empty
      | StringInterpolation e -> r e)
    |> Set.unionMany

  // simple structures
  | ETuple(_, first, second, theRest) ->
    [ r first; r second; theRest |> List.map r |> Set.unionMany ] |> Set.unionMany

  | EList(_, exprs) -> exprs |> List.map r |> Set.unionMany

  | EDict(_, pairs) ->
    pairs |> List.map (fun (k, v) -> Set.union (r k) (r v)) |> Set.unionMany

  | ESet(_, items) -> items |> List.map r |> Set.unionMany


  // variables
  | EVariable _ -> Set.empty
  | EArg _ -> Set.empty

  | ELet(_, _, _, rhs, next) -> Set.union (r rhs) (r next)


  // flow control
  | EIf(_, condExpr, ifExpr, elseExprMaybe) ->
    match elseExprMaybe with
    | None -> Set.union (r condExpr) (r ifExpr)
    | Some elseExpr -> Set.unionMany [ r condExpr; r ifExpr; r elseExpr ]

  | EMatch(_, target, cases) ->
    let targetNames = r target
    let whenNames =
      cases
      |> List.map (fun c ->
        match c.whenCondition with
        | None -> Set.empty
        | Some w -> r w)
      |> Set.unionMany
    let rhsNames = cases |> List.map _.rhs |> List.map r |> Set.unionMany
    Set.unionMany [ targetNames; whenNames; rhsNames ]

  | EPipe(_, expr, parts) ->
    Set.union
      (r expr)
      (parts |> List.map unqualifiedResolvedNamesInPipeExpr |> Set.unionMany)


  // custom data
  | EEnum(_, _, _, _, fields) -> fields |> List.map r |> Set.unionMany

  | ERecord(_, _, _, fields) ->
    fields |> List.map (fun (_, e) -> r e) |> Set.unionMany

  | ERecordFieldAccess(_, expr, _) -> r expr

  | ERecordUpdate(_, expr, updates) ->
    Set.union
      (r expr)
      (updates |> NEList.toList |> List.map (fun (_, e) -> r e) |> Set.unionMany)

  // the references we're collecting
  | EValue(_, { originalName = [ name ]; resolved = Ok _ }) -> Set.singleton name
  | EValue _ -> Set.empty
  | EFnName(_, { originalName = [ name ]; resolved = Ok _ }, _, _) ->
    Set.singleton name
  | EFnName _ -> Set.empty

  // things that can be applied
  | EInfix(_, _, left, right, _) -> Set.union (r left) (r right)
  | ELambda(_, _, body) -> r body
  | EApply(_, thingToApply, _, args) ->
    Set.unionMany
      [ r thingToApply; args |> NEList.toList |> List.map r |> Set.unionMany ]

  | EUnwrap(_, operand) -> r operand
  | EStatement(_, expr, next) -> Set.union (r expr) (r next)
  | ESelf _ -> Set.empty

and unqualifiedResolvedNamesInPipeExpr (pipeExpr : PipeExpr) : Set<string> =
  let r = unqualifiedResolvedNamesInExpr

  match pipeExpr with
  | EPipeLambda(_, _, body) -> r body
  | EPipeInfix(_, _, expr, _) -> r expr
  | EPipeFnCall(_, { originalName = [ name ]; resolved = Ok _ }, _, args, _) ->
    Set.add name (args |> List.map r |> Set.unionMany)
  | EPipeFnCall(_, _, _, args, _) -> args |> List.map r |> Set.unionMany
  | EPipeEnum(_, _, _, fields) -> fields |> List.map r |> Set.unionMany
  | EPipeVariable(_, _, args) -> args |> List.map r |> Set.unionMany
