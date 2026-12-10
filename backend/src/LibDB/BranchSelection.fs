/// Which branch a PROCESS runs on: `--branch` (this command), then the stored `current_branch`
/// (this machine). The flag is what lets several agents work on several branches at once without
/// fighting over one config key.
///
/// Out of `Cli.main` so the order is a function with a test, rather than a match expression only a real
/// process could exercise. What to PRINT about the outcome stays in `Cli.main`; this says what happened.
module LibDB.BranchSelection

open System.Threading.Tasks
open Prelude

module PT = LibExecution.ProgramTypes

type Tier =
  | Flag
  | Stored
  | Default

/// A ref that the flag could not turn into a branch, with the reason: these are refused,
/// not created, because a branch minted under a peer's uuid would read as success.
type Refusal =
  | AmbiguousPrefix of string
  | UnknownId of PT.BranchId

type Selection =
  {
    /// None is main.
    branchId : Option<PT.BranchId>
    tier : Tier
    /// The flag and env tiers CREATE a name they don't know; this names it when they did.
    created : Option<string>
    /// A stored branch that is archived or merged degrades to main; this names it. The config is reset
    /// to main when this is set, so it is said once.
    goneStored : Option<string>
  }

let private none =
  { branchId = None; tier = Default; created = None; goneStored = None }

/// Make <branchId> the stored tier: the branch the next command starts on. The id is what counts;
/// the name sits beside it for anyone reading the store, and for saying which branch went when it
/// has gone. Names are not unique, so storing only the name would let a peer's same-named branch
/// move you onto theirs.
let remember (branchId : PT.BranchId) : unit =
  let name =
    if branchId.IsMain then
      (Some PT.BranchId.MainName)
    else
      Branches.nameOf branchId
  let label =
    match name with
    | Some n when n <> "" -> n
    | _ -> string branchId
  Config.set "current_branch" (string branchId)
  Config.set "current_branch_name" label

/// The stored tier as it stands now.
let stored () : PT.BranchId =
  Config.get "current_branch"
  |> Option.bind PT.BranchId.Parse
  |> Option.defaultValue PT.BranchId.Main

/// Point the stored tier back at main. Said once: left in place, every command from here on would
/// repeat that the branch is gone.
let private resetStoredToMain () : unit = remember PT.BranchId.Main

/// The flag: a name, a full id, or an unambiguous id prefix. `main` is spelled as the
/// absence of a branch. Only a name nobody has is created.
let private resolveName
  (name : string)
  : Result<Option<PT.BranchId> * Option<string>, Refusal> =
  if name = PT.BranchId.MainName then
    Ok(None, None)
  else
    match Branches.lookupRef name with
    | Branches.Found id -> Ok(Some id, None)
    | Branches.Ambiguous prefix -> Error(AmbiguousPrefix prefix)
    | Branches.UnknownId id -> Error(UnknownId id)
    | Branches.NoSuchName name ->
      let (id, created) = Branches.resolveOrCreate name PT.BranchId.Main
      Ok(Some id, (if created then Some name else None))

/// The stored tier: text, so it can be an id, a name, or something a previous build wrote. Resolves
/// without creating, and degrades to main rather than failing, saying which branch is gone.
let private fromStored () : Selection =
  match Config.get "current_branch" with
  | Some stored when stored <> "" ->
    match PT.BranchId.Parse stored with
    | Some id when id = PT.BranchId.Main -> { none with tier = Stored }
    | Some id ->
      let live = Branches.isLive id
      if live then
        { none with branchId = Some id; tier = Stored }
      else
        match Branches.liveIdForName stored with
        | Some id -> { none with branchId = Some id; tier = Stored }
        | None ->
          let label = Config.get "current_branch_name"
          let label =
            match label with
            | Some n when n <> "" -> n
            | _ -> stored
          resetStoredToMain ()
          { none with tier = Stored; goneStored = Some label }
    | None ->
      match Branches.liveIdForName stored with
      | Some id -> { none with branchId = Some id; tier = Stored }
      | None ->
        resetStoredToMain ()
        { none with tier = Stored; goneStored = Some stored }
  | _ -> none

/// The one order. `flag` is `--branch`'s value, if given.
let select (flag : Option<string>) : Result<Selection, Refusal> =
  match flag with
  | Some name ->
    match resolveName name with
    | Ok(id, created) ->
      Ok { none with branchId = id; tier = Flag; created = created }
    | Error r -> Error r
  | None -> Ok(fromStored ())
