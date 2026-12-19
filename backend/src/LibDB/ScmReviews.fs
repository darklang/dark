/// `review_verdicts`: what reviewers said about a branch's items, per item version. The store keeps
/// the words; what a verdict means is `SCM.Reviews`' business.
module LibDB.ScmReviews

open Prelude

open Fumble
open LibDB.Sqlite


type Verdict =
  { name : string
    hash : string
    reviewer : string
    verdict : string
    note : string }


/// Every verdict on <param branchId>, oldest first.
let forBranch (store : Store) (branchId : uuid) : List<Verdict> =
  Sql.query
    store
    "SELECT item_name, item_hash, reviewer, verdict, note FROM review_verdicts
     WHERE branch_id = @branch ORDER BY created_at, rowid"
  |> Sql.parameters [ "branch", Sql.string (string branchId) ]
  |> Sql.executeRows (fun read ->
    { name = read.string "item_name"
      hash = read.string "item_hash"
      reviewer = read.string "reviewer"
      verdict = read.string "verdict"
      note = read.string "note" })


/// Record <param v> on <param branchId>, replacing that reviewer's verdict on that version; an empty
/// verdict takes it back.
let set (store : Store) (branchId : uuid) (v : Verdict) : unit =
  let ps =
    [ "branch", Sql.string (string branchId)
      "name", Sql.string v.name
      "hash", Sql.string v.hash
      "reviewer", Sql.string v.reviewer
      "verdict", Sql.string v.verdict
      "note", Sql.string v.note ]
  let sql =
    if v.verdict = "" then
      "DELETE FROM review_verdicts
       WHERE branch_id = @branch AND item_name = @name AND item_hash = @hash
         AND reviewer = @reviewer"
    else
      "INSERT INTO review_verdicts (branch_id, item_name, item_hash, reviewer, verdict, note)
       VALUES (@branch, @name, @hash, @reviewer, @verdict, @note)
       ON CONFLICT(branch_id, item_name, item_hash, reviewer)
       DO UPDATE SET verdict = excluded.verdict, note = excluded.note,
         created_at = strftime('%Y-%m-%d %H:%M:%f', 'now')"
  Sql.query store sql |> Sql.parameters ps |> Sql.executeStatement
