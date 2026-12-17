/// Check access that can be determined before running. Do not run user code to find
/// out which permissions it needs.
module LibDB.PermissionReview

open Prelude
module PT = LibExecution.ProgramTypes
module RT = LibExecution.RuntimeTypes
module P = LibExecution.Permissions

/// A known operation and the named entry whose approval will apply to it.
type KnownRequest = { request : P.Request; entry : Option<Option<string> * RT.Hash> }

let atRoot request : KnownRequest = { request = request; entry = None }

[<RequireQualifiedAccess>]
type private Known =
  | Unknown
  | Text of string
  | Number of int64
  | Bool of bool
  | Unit
  /// A value not known here, holding these secrets.
  | Secrets of List<RT.SecretRef>

/// Follow only unconditional calls and branches whose conditions are literals.
/// Unknown branches, callbacks and deferred bodies are left to runtime checks.
/// A secret is followed into what holds it, to the sink it reaches: signing, a child's env, or
/// a request to a known url.
let preflight
  (load : PackagePermissions.LoadFn)
  (secret : RT.Hash -> Option<RT.SecretRef>)
  (policyFor : Option<string> -> RT.Hash -> Option<P.Policy>)
  (expressions : List<PT.Expr>)
  : List<KnownRequest> =
  let requests = ResizeArray<KnownRequest>()
  let mutable budget = 2000
  let add entry =
    function
    | Ok request -> requests.Add { request = request; entry = entry }
    | Error _ -> ()
  let builtin entry name args =
    match name, args with
    | "runtimeEnvironmentGet", [ Known.Text name ] ->
      add entry (P.Request.env P.AccessKind.Read name)
    | "runtimeEnvironmentGetAll", _ -> add entry (Ok P.Request.envList)
    | ("httpClientRequest" | "httpClientStream" | "httpClientRequestWithSecrets" | "httpClientStreamWithSecrets"),
      Known.Text method :: Known.Text url :: rest ->
      add entry (P.Request.http method url)
      match
        List.tryLast rest, System.Uri.TryCreate(url, System.UriKind.Absolute)
      with
      | Some(Known.Secrets secrets), (true, uri) ->
        secrets
        |> List.iter (fun s ->
          add
            entry
            (Ok(P.Request.secret s.name (Some(P.SecretTarget.Host uri.Host)))))
      | _ -> ()
    | "secretHmac", Known.Secrets secrets :: _ ->
      secrets |> List.iter (fun s -> add entry (Ok(P.Request.secret s.name None)))
    | "runtimeChildStartWithSecrets",
      [ Known.Text program; _; _; Known.Secrets secrets ] ->
      secrets
      |> List.iter (fun s ->
        add
          entry
          (Ok(P.Request.secret s.name (Some(P.SecretTarget.Program program)))))
    | "runtimeAuthorizeReadPath", Known.Text path :: _
    | "syscallStatAt", Known.Text path :: _
    | "syscallChdir", Known.Text path :: _
    | "syscallReadlinkAt", Known.Text path :: _ ->
      add entry (P.Request.file P.AccessKind.Read path)
    | ("syscallMkdir" | "syscallUnlinkAt" | "syscallChmod"), Known.Text path :: _ ->
      add entry (P.Request.file P.AccessKind.Write path)
    | "syscallOpen", Known.Text path :: Known.Number flags :: _ ->
      if
        flags >= int64 System.Int32.MinValue && flags <= int64 System.Int32.MaxValue
      then
        let reads, writes = LibExecution.HostPosix.openAccess (int flags)
        if reads then add entry (P.Request.file P.AccessKind.Read path)
        if writes then add entry (P.Request.file P.AccessKind.Write path)
    | _ -> ()
    Known.Unknown, true
  let rec walk entry stack env args expr : Known * bool =
    budget <- budget - 1
    if budget < 0 then
      Known.Unknown, false
    else
      match expr with
      | PT.EString(_, segments) when
        segments
        |> List.forall (function
          | PT.StringText _ -> true
          | _ -> false)
        ->
        Known.Text(
          String.concat
            ""
            (segments
             |> List.choose (function
               | PT.StringText s -> Some s
               | _ -> None))
        ),
        true
      | PT.EValue(_, { resolved = Ok { name = PT.FQValueName.Secret(PT.Hash h) } }) ->
        match secret (RT.Hash h) with
        | Some s -> Known.Secrets [ s ], true
        | None -> Known.Unknown, true
      | PT.EInt64(_, n)
      | PT.EInt64Suffixed(_, n) -> Known.Number n, true
      | PT.EBool(_, b) -> Known.Bool b, true
      | PT.EUnit _ -> Known.Unit, true
      | PT.EArg(_, index) ->
        List.tryItem index args |> Option.defaultValue Known.Unknown, true
      | PT.EVariable(_, name) ->
        Map.tryFind name env |> Option.defaultValue Known.Unknown, true
      | PT.ELet(_, pattern, _, value, body) ->
        let value, continues = walk entry stack env args value
        if not continues then
          Known.Unknown, false
        else
          let env =
            match pattern with
            | PT.LPVariable(_, name) -> Map.add name value env
            | _ -> env
          walk entry stack env args body
      | PT.EStatement(_, first, next) ->
        let _, continues = walk entry stack env args first
        if continues then walk entry stack env args next else Known.Unknown, false
      | PT.EIf(_, condition, yes, no) ->
        let condition, continues = walk entry stack env args condition
        match condition, continues with
        | Known.Bool true, true -> walk entry stack env args yes
        | Known.Bool false, true ->
          match no with
          | Some no -> walk entry stack env args no
          | None -> Known.Unit, true
        | _ -> Known.Unknown, false
      | PT.EApply(_, PT.EFnName(_, nr, _, _), _, arguments) ->
        let values = walkMany entry stack env args (NEList.toList arguments)
        if values |> List.exists (fun (_, continues) -> not continues) then
          Known.Unknown, false
        else
          let values = List.map fst values
          match nr.resolved with
          | Ok { name = PT.FQFnName.Builtin b } -> builtin entry b.name values
          | Ok { name = PT.FQFnName.Package hash; location = location } when
            not (Set.contains hash stack)
            ->
            match load hash with
            | Some fn ->
              let bindings =
                fn.parameters
                |> NEList.toList
                |> List.mapi (fun index parameter ->
                  parameter.name,
                  List.tryItem index values |> Option.defaultValue Known.Unknown)
                |> Map.ofList
              let name =
                location
                |> Option.map (fun loc ->
                  String.concat "." (loc.owner :: loc.modules @ [ loc.name ]))
              let runtimeHash =
                LibExecution.ProgramTypesToRuntimeTypes.Hash.toRT hash
              let entry =
                match entry, policyFor name runtimeHash with
                | None, Some _ -> Some(name, runtimeHash)
                | _ -> entry
              walk entry (Set.add hash stack) bindings values fn.body
            | None -> Known.Unknown, false
          | _ -> Known.Unknown, false
      | PT.EApply(_, callee, _, arguments) ->
        let _, continues = walk entry stack env args callee
        if continues then
          let _ = walkMany entry stack env args (NEList.toList arguments)
          ()
        Known.Unknown, false
      | PT.EPipe(_, first, _) ->
        let _ = walk entry stack env args first
        Known.Unknown, false
      | PT.EInfix(_, PT.BinOp _, left, _, _) ->
        let _ = walk entry stack env args left
        Known.Unknown, false
      | PT.ELambda _
      | PT.EFnName _ -> Known.Unknown, true
      | PT.EMatch(_, subject, _)
      | PT.EUnwrap(_, subject) ->
        let _ = walk entry stack env args subject
        Known.Unknown, false
      | _ ->
        let values =
          walkMany entry stack env args (LibExecution.ProgramTypesAst.subExprs expr)
        let held =
          values
          |> List.collect (function
            | Known.Secrets s, _ -> s
            | _ -> [])
          |> List.distinctBy (fun s -> s.key)
        (if List.isEmpty held then Known.Unknown else Known.Secrets held),
        List.forall snd values
  and walkMany entry stack env args expressions =
    match expressions with
    | [] -> []
    | first :: rest ->
      let value, continues = walk entry stack env args first
      if not continues then
        [ value, false ]
      else
        let remaining = walkMany entry stack env args rest
        (value, true) :: remaining
  walkMany None Set.empty Map.empty [] expressions |> ignore<List<Known * bool>>
  requests |> Seq.distinct |> List.ofSeq

/// Configure one immutable entry: its remembered approval, and a denial before anything runs
/// when access known up front is not allowed.
let configure
  (guest : RT.ExecutionState)
  (name : string)
  (hash : string)
  (script : bool)
  (knownRequests : List<KnownRequest>)
  : RT.ExecutionState =
  let fingerprint = lazy (PolicyStore.builtinFingerprint guest.fns.builtIn)
  let key = guest.accountID, name
  let saved =
    match
      Map.tryFind key (PolicyStore.current guest.host.protectedPaths).approvals
    with
    | Some approval when
      approval.hash = hash && approval.fingerprint = fingerprint.Value
      ->
      approval.policy
    | _ -> P.Policy.denyAll
  let baseAccess =
    if script then
      P.Access.grantRun saved guest.access
    else
      P.Access.enter name saved guest.access
  let describe request =
    match P.Request.effect request with
    | LibExecution.Effects.Effect.Native ->
      "native (unrestricted host access; Dark cannot limit its resources)"
    | _ ->
      P.Request.suggestRule request
      |> P.Suggestion.rule
      |> Option.defaultValue (LibExecution.Effects.name (P.Request.effect request))
  let context item =
    match item.entry with
    | None -> baseAccess
    | Some(name, hash) ->
      match guest.packagePolicy name hash with
      | None -> baseAccess
      | Some policy ->
        P.Access.enter (Option.defaultValue (string hash) name) policy baseAccess
  let denied =
    knownRequests
    |> List.tryFind (fun item -> not (P.Access.allows item.request (context item)))
  match denied with
  | Some item ->
    let denial = P.Access.decide item.request (context item) |> Option.get
    LibExecution.PermissionCheck.raiseDenial
      guest
      (describe item.request + $" (before running {name})")
      denial.reason
      denial.layer
      (P.Request.suggestRule item.request)
  | None -> { guest with access = baseAccess }
