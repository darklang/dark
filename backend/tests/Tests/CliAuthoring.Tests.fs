/// Authoring, and what it does when you get it wrong.
///
/// The happy path has tests elsewhere. This file is the sad half, which is where the CLI's answers
/// matter most: a save that reports success and stores nothing, or a refusal that half-happened, is
/// worse than a plain error, and a fall-through arm answers plausibly instead of refusing.
///
/// Every claim is a pair: what it SAYS, and what the store holds afterwards. A refusal that leaves
/// the item deleted anyway is still a bug, however clear the message was.
module Tests.CliAuthoring

open System.Threading.Tasks

open Expecto
open Prelude

module PT = LibExecution.ProgramTypes
module RT = LibExecution.RuntimeTypes
module TraitCalls = Builtins.Matter.Libs.PM.TraitCalls

open Tests.CliTestHarness
open Tests.CliDsl

let private store = TestUtils.TestUtils.store


/// A type authored, then used by a function authored after it. The interesting half is the second
/// save: the type has to be resolvable by NAME from a declaration written separately, which is a
/// different path from the one a whole file takes.
let aTypeIsUsableByAFunctionAuthoredAfterIt =
  instanceTest
    "a type authored on its own is usable by a function authored after it"
    (fun state ->
      task {
        do! start state
        do!
          run state [ "type"; "Tests.Auth.Pair"; "{ left: Int64\n  right: Int64 }" ]
        do!
          fn
            state
            "Tests.Auth.mk"
            "let mk(): Tests.Auth.Pair =\n  Tests.Auth.Pair { left = 7401, right = 7402 }"

        do!
          evals
            state
            "(Tests.Auth.mk()).left"
            "7401"
            "the function resolves the type it was written against"
        do! commit state "auth pair"
        do!
          evals
            state
            "(Tests.Auth.mk()).right"
            "7402"
            "and still does once committed"
        do! discardAll state
      })

/// A parse error changes NOTHING. The refusal is easy; the part worth pinning is that the draft is
/// exactly as it was, because a partial save is unrecoverable by anything the CLI offers.
let aParseErrorChangesNothing =
  instanceTest "a parse error saves nothing and exits nonzero" (fun state ->
    task {
      do! start state
      do! fn state "Tests.Auth.solid" "() : Int64 = 7403"
      do! commit state "auth solid"

      do!
        refuses
          state
          [ "fn"; "Tests.Auth.solid"; "() : Int64 = ((" ]
          "error at "
          "Updated"
          "a body that does not parse is refused"

      do!
        exits
          state
          [ "fn"; "Tests.Auth.broken"; "() : Int64 = ((" ]
          1L
          "and exits nonzero"

      do!
        evals
          state
          "Tests.Auth.solid()"
          "7403"
          "the item it failed to replace is untouched"
      do!
        notFound
          state
          "Tests.Auth.broken()"
          "and the one it failed to create does not exist"
      do! clean state "a refused save leaves no draft behind"
    })

/// A declaration whose own name disagrees with the name you gave the command. Both names are in the
/// message, because either one could be the typo and the message is the only thing that says which
/// is which.
let aNameThatDisagreesWithTheDeclarationIsRefused =
  instanceTest
    "a declaration whose name disagrees with the target is refused, naming both"
    (fun state ->
      task {
        do! start state
        do!
          showsAll
            state
            [ "fn"; "Tests.Auth.alpha"; "let beta(): Int64 =\n  7404" ]
            [ "beta"; "alpha" ]
            "the refusal names the declaration and the target"

        do! notFound state "Tests.Auth.alpha()" "and neither name was bound"
        do!
          notFound state "Tests.Auth.beta()" "including the one in the declaration"
        do! clean state "a refused save leaves no draft behind"
      })

/// A name needs no module: `Owner.name` is saved, shown, run and committed like any other, and
/// resolves from beside it unqualified and from another owner's module by its two-part name.
let anOwnerLevelNameNeedsNoModule =
  instanceTest "an Owner.name with no module is a name like any other" (fun state ->
    task {
      do! start state
      do! fn state "Tests.ownerDouble" "(x: Int64): Int64 = x * 2"
      do! value state "Tests.ownerSeed" "7406"
      do!
        shows state [ "view"; "Tests.ownerDouble" ] "x * 2" "view shows its source"
      do!
        evals
          state
          "Tests.ownerDouble(Tests.ownerSeed)"
          "14812"
          "it is callable by its two-part name"
      do! commit state "owner-level"

      do! fn state "Tests.ownerSibling" "(): Int64 = ownerDouble(3)"
      do! fn state "Elsewhere.Mod.useIt" "(): Int64 = Tests.ownerDouble(1)"
      do! commit state "owner-level callers"
      do! evals state "Tests.ownerSibling()" "6" "a sibling reaches it unqualified"
      do!
        evals state "Elsewhere.Mod.useIt()" "2" "another module reaches it by name"
      do!
        showsAll
          state
          [ "ls"; "Tests" ]
          [ "ownerDouble"; "ownerSeed"; "ownerSibling" ]
          "its owner lists it"
      do!
        shows
          state
          [ "deps"; "Tests.ownerDouble" ]
          "Elsewhere.Mod"
          "and its dependents are found"
      do! clean state "both commits took everything"
    })

/// A conflict on an owner-level name is found by that name, as the listing prints it.
let anOwnerLevelConflictIsFoundByName =
  instanceTest "a conflict on an Owner.name is found by its name" (fun state ->
    task {
      do! start state
      do! fn state "Tests.ownerClash" "(): Int64 = 1"
      do! commit state "base"
      do! switch state "owner-clash"
      do! fn state "Tests.ownerClash" "(): Int64 = 2"
      do! commit state "branch side"
      do! onMain state
      do! fn state "Tests.ownerClash" "(): Int64 = 3"
      do! commit state "main side"
      do! switch state "owner-clash"
      do! rebase state "owner-clash"
      do!
        shows
          state
          [ "conflicts"; "show"; "Tests.ownerClash" ]
          "two live versions"
          "the conflict is found by its two-part name"
    })

let branchPropagationIgnoresMainDraftCallers =
  instanceTest "branch propagation ignores main draft callers" (fun state ->
    task {
      do! start state
      do! fn state "Tests.MainDraftCaller.foo" "(): Int64 = 86301"
      do!
        fn
          state
          "Tests.MainDraftCaller.caller"
          "(): Int64 = Tests.MainDraftCaller.foo()"
      do! commit state "committed caller"
      do!
        fn
          state
          "Tests.MainDraftCaller.caller"
          "(): Int64 = Tests.MainDraftCaller.foo() + 7"
      do! switch state "main-draft-caller"
      do! fn state "Tests.MainDraftCaller.foo" "(): Int64 = 86302"
      do!
        evals
          state
          "Tests.MainDraftCaller.caller()"
          "86302"
          "the branch updates the committed body"
      do! onMain state
      do!
        evals
          state
          "Tests.MainDraftCaller.caller()"
          "86308"
          "main's draft stays on main"
      do! discardAll state
    })

let failedAliasValuesLeaveNoReferenceMetadata =
  instanceTest
    "failed alias values leave no reference metadata in the draft"
    (fun state ->
      task {
        do! start state
        let scenario name =
          task {
            do! fn state $"Tests.{name}.fail" "(): Int64 = 1 / 0"
            do! fn state $"Tests.{name}.alias" "(): Int64 = 1 / 0"
            do! commit state "failing alias fixture"
            do!
              exits
                state
                [ "val"; $"Tests.{name}.first"; $"Tests.{name}.fail()" ]
                1L
                "the first save fails"
            do! clean state "the first failed save leaves no draft"
            do!
              exits
                state
                [ "val"; $"Tests.{name}.second"; $"Tests.{name}.alias()" ]
                1L
                "the alias save fails"
            do! clean state "failed saves also remove their reference metadata"
          }
        do! scenario "FailedMetadataMain"
        do! switch state "failed-reference-metadata"
        do! scenario "FailedMetadataBranch"
        do! onMain state
      })

/// Runs `f` against the instance's own store, straight from F#: Dark has no SQL to do it with.
let private withStore
  (target : Target)
  (f : Microsoft.Data.Sqlite.SqliteCommand -> 'a)
  : 'a =
  match target with
  | Instance i ->
    let store = System.IO.Path.Combine(i.dir, "data.db")
    use opened = new Tests.CliInstance.Store(store)
    let conn = opened.Connection
    use cmd = conn.CreateCommand()
    f cmd
  | InProcess _ -> failtest "this test runs against an instance"

let authoringFollowsStoredCommits =
  instanceTest
    "authoring stamps follow stored commits on main and branches"
    (fun state ->
      task {
        do! start state
        withStore state (fun cmd ->
          cmd.CommandText <-
            "INSERT INTO commits (hash, branch_id, message, origin_ts) "
            + "VALUES ('clock-regression-future', '00000000-0000-0000-0000-000000000001', "
            + "'future clock', '2099-01-01T00:00:00.000Z')"
          Expect.equal
            (cmd.ExecuteNonQuery())
            1
            "the future commit fixture is stored")
        let stamp sql =
          withStore state (fun cmd ->
            cmd.CommandText <- sql
            match cmd.ExecuteScalar() with
            | :? string as ts -> ts
            | _ -> "missing")
        do! fn state "Tests.ClockRegression.main" "(): Int64 = 781563"
        let mainStamp =
          "SELECT p.origin_ts AS ts FROM package_ops p JOIN locations l ON l.op_id = p.id "
          + "WHERE l.owner = 'Tests' AND l.modules = 'ClockRegression' "
          + "AND l.name = 'main' AND l.live = 1"
        Expect.stringStarts
          (stamp mainStamp)
          "2099-"
          "a main edit sorts after the stored commit"
        do! switch state "clock-regression"
        do! fn state "Tests.ClockRegression.branch" "(): Int64 = 781564"
        let branchStamp =
          "SELECT MIN(p.origin_ts) AS ts FROM package_ops p "
          + "JOIN branches b ON b.id = p.branch_id WHERE b.name = 'clock-regression'"
        Expect.stringStarts
          (stamp branchStamp)
          "2099-"
          "a branch edit sorts after the stored commit"
      })

let branchDiscardRestoresReferenceNames =
  instanceTest
    "branch named discard restores an alias-only caller edit"
    (fun state ->
      task {
        do! start state
        do! fn state "Tests.DiscardReference.original" "(): Int64 = 582761"
        do! fn state "Tests.DiscardReference.alias" "(): Int64 = 582761"
        do!
          fn
            state
            "Tests.DiscardReference.caller"
            "(): Int64 = Tests.DiscardReference.original()"
        do! commit state "alias discard baseline"
        do! switch state "discard-reference-names"
        do!
          fn
            state
            "Tests.DiscardReference.caller"
            "(): Int64 = Tests.DiscardReference.alias()"
        do!
          shows
            state
            [ "view"; "Tests.DiscardReference.caller"; "--raw" ]
            "alias()"
            "the edit changes the reference name"
        do! run state [ "discard"; "Tests.DiscardReference.caller"; "-y" ]
        do!
          shows
            state
            [ "view"; "Tests.DiscardReference.caller"; "--raw" ]
            "original()"
            "discard restores the committed name"
        do! fn state "Tests.DiscardReference.alias" "(): Int64 = 582762"
        do!
          evals
            state
            "Tests.DiscardReference.caller()"
            "582761"
            "the discarded alias no longer controls propagation"
        do! fn state "Tests.DiscardReference.original" "(): Int64 = 582763"
        do!
          evals
            state
            "Tests.DiscardReference.caller()"
            "582763"
            "the original dependency still propagates"
        do! discardAll state
        do! onMain state
      })

/// `delete` with a live caller. The refusal names how many, and `--ignore-dependents` is the
/// documented way past it -- which retires the name without breaking the caller, because the caller
/// references content and content does not go anywhere.
let deleteRefusesWhileSomethingStillCallsIt =
  instanceTest
    "delete refuses while something still calls it, and --ignore-dependents proceeds"
    (fun state ->
      task {
        do! start state
        do! fn state "Tests.Auth.leaf" "() : Int64 = 7407"
        do! fn state "Tests.Auth.caller" "(): Int64 = Tests.Auth.leaf()"
        do! commit state "auth delete fixture"

        do!
          refuses
            state
            [ "delete"; "Tests.Auth.leaf"; "-y" ]
            "live dependent"
            "Deleted"
            "delete refuses while a caller still references it"

        do! evals state "Tests.Auth.caller()" "7407" "and the caller still runs"

        do!
          shows
            state
            [ "delete"; "Tests.Auth.leaf"; "--ignore-dependents"; "-y" ]
            "Deleted"
            "--ignore-dependents is the documented way past it"

        // The caller keeps working: it references CONTENT, and retiring a name does not remove the
        // body the name pointed at.
        do!
          evals
            state
            "Tests.Auth.caller()"
            "7407"
            "the caller is unaffected: it references content, not the name"
        do! discardAll state
      })

/// Re-running an authoring command with the same source saves nothing and SAYS nothing was saved.
/// Reporting it as an update is how a dropped edit hides: "Updated" is what you would see whether
/// the store took your change or ignored it.
let authoringIdenticalSourceReportsUnchanged =
  instanceTest
    "authoring the same source twice reports that nothing was saved"
    (fun state ->
      task {
        do! start state
        do! fn state "Tests.Auth.stable" "() : Int64 = 7414"
        do! commit state "auth stable"

        do!
          shows
            state
            [ "fn"; "Tests.Auth.stable"; "() : Int64 = 7414" ]
            "unchanged"
            "an identical re-author says nothing was saved"
        do!
          lacks
            state
            [ "fn"; "Tests.Auth.stable"; "() : Int64 = 7414" ]
            "Updated"
            "and does not claim an update"

        // The VERSION not moving is the claim. The draft is not empty afterwards: re-authoring
        // produces a `SetName` naming the hash the name already holds, which is a real op that
        // folds to nothing. Committing that keeps the name -- see
        // `reAuthoringTheSameSourceSurvivesTheCommit`, which is where it used to lose it.
        let! before = runCliPlain state [ "hash"; "Tests.Auth.stable" ]
        do! fn state "Tests.Auth.stable" "() : Int64 = 7414"
        let! after = runCliPlain state [ "hash"; "Tests.Auth.stable" ]
        Expect.equal
          after
          before
          $"the version did not move, got {after} from {before}"
        do! discardAll state
      })


/// Traits from the shell, end to end: `trait` and `impl` author items, a second
/// implementation of the same trait for the same type is a standing finding and an
/// error at the call, deprecating one resolves both, and rename/delete know the two
/// kinds. One test rather than five because each step needs the store the previous one
/// left, and every CLI test shares one store.
let traitsAreAuthoredListedAndDisambiguated =
  instanceTest
    "trait and impl author items; two implementations are a finding until one is deprecated"
    (fun state ->
      task {
        do! start state
        do! run state [ "type"; "Tests.Tr.Point"; "{ x: Int64\n  y: Int64 }" ]
        do!
          shows
            state
            [ "trait"
              "Tests.Tr.Describe"
              "<'a> =\n  let describe(v: 'a): String\n  let short(v: 'a): String" ]
            "Created trait Tests.Tr.Describe"
            "trait authors a trait item"
        do!
          shows
            state
            [ "impl"
              "Tests.Tr"
              "Describe for Point =\n  let describe(p: Point): String = \"alpha\"\n  let short(p: Point): String = \"t\"" ]
            "Created implementation Tests.Tr.Point.Describe"
            "impl authors an implementation at <module>.<Type>.<Trait>"
        do!
          evals
            state
            "Tests.Tr.Describe.describe(Tests.Tr.Point { x = 1, y = 2 })"
            "alpha"
            "the implementation dispatches"
        do!
          shows
            state
            [ "impls"; "Tests.Tr.Describe" ]
            "Tests.Tr.Point.Describe"
            "impls lists it"
        do!
          shows
            state
            [ "impls"; "Tests.Tr.Describe"; "--json" ]
            "\"status\":\"active\""
            "impls --json says what a call would see for each implementation"

        // The method fns are authored by the same batch as the implementation that names them,
        // so the name resolver cannot see them yet. Left unbound, the at-rest check reported
        // `UnresolvedFunctionName` on every correct implementation anyone wrote at the CLI.
        do! run state [ "type"; "Tests.Tr.Other"; "{ n: Int64 }" ]
        do!
          lacks
            state
            [ "impl"
              "Tests.Tr"
              "Describe for Other =\n  let describe(o: Other): String = \"other\"\n  let short(o: Other): String = \"o\"" ]
            "Unresolved"
            "a correct implementation authored at the CLI reports nothing"
        do!
          evals
            state
            "Tests.Tr.Describe.describe(Tests.Tr.Other { n = 1 })"
            "other"
            "and it dispatches"

        // A saved caller stores the implementation it resolved to, so it keeps running that
        // one however the store moves afterwards. This is the whole point of recording it, and the
        // rival below is what would otherwise change it underneath.
        do!
          run
            state
            [ "fn"
              "Tests.Tr.callsIt"
              "(): String = Tests.Tr.Describe.describe(Tests.Tr.Point { x = 1, y = 2 })" ]
        do!
          evals
            state
            "Tests.Tr.callsIt()"
            "alpha"
            "the saved caller runs what it resolved to"
        do!
          shows
            state
            [ "deps"; "uses"; "Tests.Tr.callsIt" ]
            "Tests.Tr.Point.Describe.describe"
            "and depends on that implementation's fn, like any other call"

        // A rival, from another module, for the same type.
        do!
          run
            state
            [ "impl"
              "Tests.TrOther"
              "Tests.Tr.Describe for Tests.Tr.Point =\n  let describe(p: Tests.Tr.Point): String = \"beta\"\n  let short(p: Tests.Tr.Point): String = \"o\"" ]
        do!
          evals
            state
            "Tests.Tr.callsIt()"
            "alpha"
            "the saved caller is untouched by an implementation written after it"
        // The call does not stop: the rival was written later, so it is the one that runs.
        do!
          evals
            state
            "Tests.Tr.Describe.describe(Tests.Tr.Point { x = 1, y = 2 })"
            "beta"
            "the newer implementation runs"
        do!
          shows
            state
            [ "constraints"; "--kind"; "rival-implementations" ]
            "Tests.TrOther.Point.Describe"
            "and constraints records the pair"
        do!
          shows
            state
            [ "constraints"; "--kind"; "rival-implementations" ]
            "Calls run Tests.TrOther.Point.Describe, the later of the two"
            "naming the one that runs"

        // Editing the implementation's OTHER method leaves this caller alone. This is why the
        // call records the method's fn rather than the implementation item: an unrelated edit to
        // the same implementation is not a change to what this call does.
        do!
          run
            state
            [ "impl"
              "Tests.Tr"
              "Describe for Point =\n  let describe(p: Point): String = \"alpha\"\n  let short(p: Point): String = \"edited\"" ]
        do!
          evals
            state
            "Tests.Tr.callsIt()"
            "alpha"
            "an edit to another method of the implementation does not reach this call"

        // Editing the selected method updates its callers automatically.
        do!
          run
            state
            [ "impl"
              "Tests.Tr"
              "Describe for Point =\n  let describe(p: Point): String = \"gamma\"\n  let short(p: Point): String = \"t\"" ]
        do!
          evals
            state
            "Tests.Tr.callsIt()"
            "gamma"
            "editing the method updates the caller"

        // Deprecating the one that RUNS leaves the other, which then runs.
        do! run state [ "deprecate"; "impl"; "Tests.TrOther.Point.Describe"; "-y" ]
        do!
          evals
            state
            "Tests.Tr.Describe.describe(Tests.Tr.Point { x = 1, y = 2 })"
            // The surviving implementation was edited above, so a fresh call runs its current
            // version, which saved callers have followed automatically too.
            "gamma"
            "the surviving implementation dispatches again"
        do!
          lacks
            state
            [ "constraints"; "--kind"; "rival-implementations" ]
            "Tests.TrOther.Point.Describe"
            "and the finding is gone"

        // The two kinds are ordinary items to rename and delete.
        do!
          shows
            state
            [ "rename"; "Tests.Tr.Describe"; "Tests.Tr.Show" ]
            "renamed Tests.Tr.Describe -> Tests.Tr.Show"
            "rename finds a trait"
        do!
          shows
            state
            [ "delete"; "Tests.Tr.Point.Describe"; "-y" ]
            "dropped Tests.Tr.Point.Describe from your draft"
            "delete infers the impl kind"
        do! discardAll state
      })


/// A rival implementation cannot reach a call inside a BOUNDED generic either. The callee's body
/// records that its implementation comes from `'a` and the CALL records what `'a` implied, so
/// neither is decided again when it runs.
///
/// Its own names throughout, and its own trait: CLI tests share one store, so a test that authored
/// a third implementation for another test's type would change what that test's later steps see.
/// `gates trait-choice-survives-rival` covers the same property against a built CLI; this is the
/// copy that runs in the F# suite, and therefore in CI.
/// The same property for a PIPED call into a bounded generic, saved on its own. A save whose only
/// bounded call is piped has no operator and names no trait, so whether it reaches the checker at
/// all rests on seeing that its piped callee is bounded; it did not, and the call recorded nothing.
let aRivalCannotReachAPipedBoundedCall =
  instanceTest
    "a newer implementation does not reach a piped call into a bounded generic"
    (fun state ->
      task {
        do! start state
        do! run state [ "type"; "Tests.PipeBnd.Tok"; "{ pipeBndWidth: Int64 }" ]
        do!
          run
            state
            [ "impl"
              "Tests.PipeBnd"
              "Stdlib.Display for Tok = let display(t: Tok): String = \"first\"" ]
        do!
          run
            state
            [ "fn"
              "Tests.PipeBnd.piped"
              "(t: Tok): String = t |> Stdlib.display" ]
        do!
          evals
            state
            "Tests.PipeBnd.piped(Tests.PipeBnd.Tok { pipeBndWidth = 1 })"
            "first"
            "the piped call runs what its argument's type implied"

        do!
          run
            state
            [ "impl"
              "Tests.PipeBndRival"
              "Stdlib.Display for Tests.PipeBnd.Tok = let display(t: Tests.PipeBnd.Tok): String = \"rival\"" ]
        do!
          evals
            state
            "Tests.PipeBnd.piped(Tests.PipeBnd.Tok { pipeBndWidth = 1 })"
            "first"
            "and the saved piped call is untouched by it"
        do!
          evals
            state
            "Stdlib.display(Tests.PipeBnd.Tok { pipeBndWidth = 1 })"
            "rival"
            "while a fresh call takes the newer one, so the rival really is the winner"
      })

/// `-t` and `~t` are operators like `+`, and a saved one keeps the implementation it was written
/// against. They were stored as their builtins and dispatched from the store on every run, so the
/// checker's answer for them was worked out and then dropped, and a rival changed them underneath.
let aRivalCannotReachAUnaryOperator =
  instanceTest
    "a newer implementation does not reach a saved unary operator"
    (fun state ->
      task {
        do! start state
        do! run state [ "type"; "Tests.Unary.Tok"; "{ unaryN: Int64 }" ]
        do!
          run
            state
            [ "impl"
              "Tests.Unary"
              "Negate for Tok = let negate(t: Tok): Tok = Tok { unaryN = 1 }" ]
        do!
          run
            state
            [ "impl"
              "Tests.Unary"
              "BitwiseNot for Tok = let bitwiseNot(t: Tok): Tok = Tok { unaryN = 1 }" ]
        do! run state [ "fn"; "Tests.Unary.neg"; "(t: Tok) : Tok = -t" ]
        do! run state [ "fn"; "Tests.Unary.flip"; "(t: Tok) : Tok = ~t" ]
        do!
          shows
            state
            [ "view"; "Tests.Unary.neg" ]
            "Negate.negate(t)"
            "the saved `-t` names the trait method it runs, not a hash"

        do!
          run
            state
            [ "impl"
              "Tests.UnaryRival"
              "Negate for Tests.Unary.Tok = let negate(t: Tests.Unary.Tok): Tests.Unary.Tok = Tests.Unary.Tok { unaryN = 2 }" ]
        do!
          run
            state
            [ "impl"
              "Tests.UnaryRival"
              "BitwiseNot for Tests.Unary.Tok = let bitwiseNot(t: Tests.Unary.Tok): Tests.Unary.Tok = Tests.Unary.Tok { unaryN = 2 }" ]
        do!
          evals
            state
            "(Tests.Unary.neg(Tests.Unary.Tok { unaryN = 0 })).unaryN"
            "1"
            "the saved `-t` is untouched by an implementation written after it"
        do!
          evals
            state
            "(Tests.Unary.flip(Tests.Unary.Tok { unaryN = 0 })).unaryN"
            "1"
            "and so is the saved `~t`"
        do!
          evals
            state
            "(-(Tests.Unary.Tok { unaryN = 0 })).unaryN"
            "2"
            "while a fresh `-` takes the newer one, so the rival really is the winner"
      })

/// Only bundled implementations can name builtins. The user-facing syntax
/// for the same operations continues to dispatch through the library.
let builtinAccess =
  instanceTest "builtin references are private to bundled code" (fun state ->
    task {
      do! start state
      do!
        shows
          state
          [ "view"; "Darklang.Stdlib.Int16.Negate.negate" ]
          "Builtin.negate(a)"
          "the Negate implementation calls the builtin"
      do! fn state "Tests.ByName.pow" "() : Int64 = 41"
      for body in
        [ "Builtin.power(2, 3)"
          "2 |> Builtin.power(3)"
          "let pow = Builtin.power in pow(2, 3)"
          "Builtin.listLength([1])" ] do
        do!
          refuses
            state
            [ "fn"; "Tests.ByName.pow"; $"() : Int64 = {body}" ]
            "reserved for bundled code"
            "Updated"
            "the invalid edit is refused"
        do! evals state "Tests.ByName.pow()" "41" "the original body survives"
        do! exits state [ "eval"; body ] 1L "eval rejects the same reference"
      do! evals state "2 ** 3" "8" "the power operator still works"
      do! evals state "!false" "true" "prefix syntax can still lower to a builtin"
      do! evals state "-(5s16)" "-5s16" "negation still dispatches"
    })

let aRivalCannotReachABoundedCall =
  instanceTest
    "a newer implementation does not reach a call inside a bounded generic"
    (fun state ->
      task {
        do! start state
        do! run state [ "type"; "Tests.Bnd.Pt"; "{ n: Int64 }" ]
        do!
          run state [ "trait"; "Tests.Bnd.Named"; "<'a> = let name(v: 'a): String" ]
        do!
          run
            state
            [ "impl"
              "Tests.Bnd"
              "Named for Pt = let name(p: Pt): String = \"first\"" ]

        // `dark fn` wants the type params adjacent to the name and `import` takes a path rather
        // than inline source, so the bounded generic goes in through a file, as `CliScm.Tests`
        // does for the same reason.
        let file =
          System.IO.Path.Combine(
            System.IO.Path.GetTempPath(),
            "dark-bounded-rival.dark"
          )
        System.IO.File.WriteAllText(
          file,
          "let nameIt<'a: Tests.Bnd.Named>(v: 'a): String =\n  Tests.Bnd.Named.name(v)\n\nlet callsBounded(): String =\n  Tests.Bnd.nameIt(Tests.Bnd.Pt { n = 1 })\n"
          + ""
          + ""
          + ""
        )
        do! run state [ "import"; file; "Tests.Bnd" ]
        do!
          evals
            state
            "Tests.Bnd.callsBounded()"
            "first"
            "the bounded call runs what its caller's type argument implied"

        // A newer implementation, for the same trait and the same type.
        do!
          run
            state
            [ "impl"
              "Tests.BndRival"
              "Tests.Bnd.Named for Tests.Bnd.Pt = let name(p: Tests.Bnd.Pt): String = \"rival\"" ]
        do!
          evals
            state
            "Tests.Bnd.callsBounded()"
            "first"
            "and the saved bounded call is untouched by it"
        do!
          evals
            state
            "Tests.Bnd.Named.name(Tests.Bnd.Pt { n = 1 })"
            "rival"
            "while a fresh call takes the newer one, so the rival really is the winner"
      })


/// A refusal that writes the thing anyway. `impl` naming a trait that does not exist, or naming a
/// TYPE or a FUNCTION where the trait goes, printed "There is no trait called X" in red and then
/// "Created implementation", exit 0. A bound naming a non-trait did the same, even after
/// explaining that the thing it named is a type. The draft was left holding an implementation of
/// nothing, which `commit` then refused with a list of names nobody had meant to write.
let aRefusedImplementationOrBoundSavesNothing =
  instanceTest
    "an implementation or a bound naming no trait is refused, exits 1, and saves nothing"
    (fun state ->
      task {
        do! start state
        do! run state [ "type"; "Tests.Rfz.Pt"; "{ rfzField: Int64 }" ]
        do! fn state "Tests.Rfz.describe" "(i: Int64) : String = \"d\""

        let refusedImpls =
          [ "Nope", "Nope for Int64 = let nope(p: Int64): String = \"x\""
            "Tests.Rfz.Pt",
            "Tests.Rfz.Pt for Int64 = let pt(p: Int64): String = \"x\""
            "Tests.Rfz.describe",
            "Tests.Rfz.describe for Int64 = let describe(p: Int64): String = \"x\"" ]

        for (named, source) in refusedImpls do
          do!
            refuses
              state
              [ "impl"; "Tests.RfzBad"; source ]
              $"There is no trait called {named}"
              "Created"
              $"impl naming {named}"
          do!
            exits
              state
              [ "impl"; "Tests.RfzBad"; source ]
              1L
              $"impl naming {named} is a failed command"

        do!
          lacks
            state
            [ "ls"; "Tests.RfzBad.Int64" ]
            "implementation of trait"
            "and none of the three was written"

        do!
          refuses
            state
            [ "fn"
              "Tests.RfzBnd.ghost"
              "<'a: Tests.Nope.Trait> (v: 'a) : String = \"x\"" ]
            "There is no trait called Tests.Nope.Trait"
            "Created"
            "a bound on a trait that does not exist"
        do!
          refuses
            state
            [ "fn"
              "Tests.RfzBnd.onAType"
              "<'a: Tests.Rfz.Pt> (v: 'a) : String = \"x\"" ]
            "Tests.Rfz.Pt is a type"
            "Created"
            "a bound naming a type says so"
        do!
          exits
            state
            [ "fn"
              "Tests.RfzBnd.onAType"
              "<'a: Tests.Rfz.Pt> (v: 'a) : String = \"x\"" ]
            1L
            "and is a failed command"
        do!
          lacks
            state
            [ "ls"; "Tests.RfzBnd" ]
            "ghost"
            "neither bounded fn was written"

        // The control, so the assertions above are not passing on an `impl` that refuses
        // everything: a real trait, the same command, written.
        do!
          run state [ "trait"; "Tests.Rfz.Show"; "<'a> = let show(v: 'a): String" ]
        do!
          shows
            state
            [ "impl"
              "Tests.RfzOk"
              "Tests.Rfz.Show for Int64 = let show(p: Int64): String = \"ok\"" ]
            "Created implementation"
            "an implementation of a trait that exists is still written"
      })


/// A commit took a function whose bound names a trait that does not exist: the unresolved-names
/// check read a function's body and signature and not its bounds. `fn` refuses such a bound now,
/// so this goes in through `import`, which is the other way an item arrives.
let commitRefusesABoundThatNamesNothing =
  instanceTest "commit refuses a bound on a trait that does not exist" (fun state ->
    task {
      do! start state
      let file =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          $"dark-ghost-bound-{System.Guid.NewGuid()}.dark"
        )
      System.IO.File.WriteAllText(
        file,
        "let ghost<'a: Tests.NoSuch.Trait>(v: 'a): String = \"x\"\n"
      )
      do! run state [ "import"; file; "Tests.GhostBnd" ]
      do!
        showsAll
          state
          [ "commit"; "ghost"; "-y" ]
          [ "don't resolve"; "Tests.NoSuch.Trait" ]
          "the commit is refused and names the bound's trait"
      do!
        lacks
          state
          [ "log" ]
          "ghost"
          "and nothing was committed (the message would be in the log)"
    })


/// An implementation that does not match its trait saved with a check mark and failed at the
/// first call, naming the method fn and never the trait. `ImplMethodSet` and
/// `ImplMethodSignature` were declared and never produced. Now the save says which, the commit
/// refuses it, and a corrected implementation goes through.
let aMismatchedImplementationIsReportedAtSave =
  instanceTest
    "an implementation that does not match its trait is reported at save and refused at commit"
    (fun state ->
      task {
        do! start state
        do!
          run state [ "trait"; "Tests.Mism.Show"; "<'a> = let show(v: 'a): String" ]

        let impl (body : string) =
          [ "impl"; "Tests.MismBad"; $"Tests.Mism.Show for Int64 = {body}" ]

        do!
          showsAll
            state
            (impl "let wrong(p: Int64): String = \"x\"")
            [ "[ImplMethodSet]"; "does not provide `show`" ]
            "a method the trait does not declare, and one it does left out"
        do!
          showsAll
            state
            (impl "let show(p: Int64): Int64 = 1")
            [ "[ImplMethodSignature]"
              "the return type differs"
              "expected (Int64) -> String, got (Int64) -> Int64" ]
            "the wrong return type, at the implementation's type"
        do!
          showsAll
            state
            (impl "let show(p: String): String = p")
            [ "[ImplMethodSignature]"; "got (String) -> String" ]
            "the wrong parameter type"
        do!
          showsAll
            state
            [ "commit"; "mismatched"; "-y" ]
            [ "cannot commit"; "Tests.MismBad.Int64.Show" ]
            "commit refuses the draft and names the implementation"

        do!
          lacks
            state
            (impl "let show(p: Int64): String = \"ok\"")
            "type error"
            "a matching implementation reports nothing"
        do! shows state [ "commit"; "matched"; "-y" ] "committed " "and commits"
        do! evals state "Tests.Mism.Show.show(5)" "ok" "and dispatches"
      })


/// A failed module save must not end on a check mark.
///
/// `import` printed `✓ Defined N declarations` as its LAST line, underneath the reasons the save was
/// broken, where a single-item save through `core.dark` has always printed `!` and put the reason
/// after it. Anybody who reads the last line of a failed save read success.
let aFailedModuleSaveDoesNotEndOnATick =
  instanceTest "a failed module save says `!` and not a check mark" (fun state ->
    task {
      do! start state

      let source =
        "type Tick = { n: Int64 }\n\nimpl Compare for Tick =\n  let compare(a: Tick, b: Tick): Int64 = 0\n"
        + ""
        + ""

      let path =
        System.IO.Path.Combine(
          System.IO.Path.GetTempPath(),
          "tick-under-errors.dark"
        )

      System.IO.File.WriteAllText(path, source)

      try
        let! out = runCliPlain state [ "import"; path; "/Tests.TickBad" ]

        Expect.stringContains
          out
          "Type check failed"
          $"the save explains itself, got: {out}"
        Expect.stringContains
          out
          "! Defined"
          $"and the count line carries `!`, got: {out}"
        Expect.isFalse
          (out.Contains "✓")
          $"a failed save must not print a check mark anywhere, got: {out}"
      finally
        try
          System.IO.File.Delete path
        with _ ->
          ()

      // The good path still ticks, so the fix is not "never tick".
      let goodSource =
        "type TickOk = { n: Int64 }\n\nimpl Add for TickOk =\n  let add(a: TickOk, b: TickOk): TickOk = TickOk { n = a.n + b.n }\n"
        + ""
        + ""

      let goodPath =
        System.IO.Path.Combine(System.IO.Path.GetTempPath(), "tick-clean.dark")

      System.IO.File.WriteAllText(goodPath, goodSource)

      try
        let! out = runCliPlain state [ "import"; goodPath; "/Tests.TickGood" ]
        Expect.stringContains
          out
          "✓ Defined"
          $"a clean save still ticks, got: {out}"
      finally
        try
          System.IO.File.Delete goodPath
        with _ ->
          ()
    })


/// Every example in the authoring help pages and the agent guide RUNS.
///
/// Each of these used to be refused as printed: bare names with no owner, the
/// reserved `Darklang` owner, and `./scripts/run-cli`, which nobody who installed the CLI has.
/// An example nobody executed is how that happened, so this executes them: every `dark ...` line
/// in a page, and every `<<'EOF'` block with its body on stdin, in order, in a fresh store, and
/// fails on a nonzero exit or anything that reads as a refusal.
module private HelpExamples =
  /// Split one shell line into arguments: whitespace, '...' verbatim, "..." with \" and \\.
  let words (line : string) : List<string> =
    let out = ResizeArray<string>()
    let cur = System.Text.StringBuilder()
    let mutable quote = ' '
    let mutable started = false
    let mutable i = 0
    while i < line.Length do
      let c = line[i]
      if quote = '\'' then
        if c = '\'' then
          quote <- ' '
        else
          cur.Append c |> ignore<System.Text.StringBuilder>
      elif quote = '"' then
        if
          c = '\\'
          && i + 1 < line.Length
          && (line[i + 1] = '"' || line[i + 1] = '\\')
        then
          i <- i + 1
          cur.Append line[i] |> ignore<System.Text.StringBuilder>
        elif c = '"' then
          quote <- ' '
        else
          cur.Append c |> ignore<System.Text.StringBuilder>
      elif c = '\'' || c = '"' then
        quote <- c
        started <- true
      elif System.Char.IsWhiteSpace c then
        if started || cur.Length > 0 then out.Add(cur.ToString())
        cur.Clear() |> ignore<System.Text.StringBuilder>
        started <- false
      else
        cur.Append c |> ignore<System.Text.StringBuilder>
      i <- i + 1
    if started || cur.Length > 0 then out.Add(cur.ToString())
    List.ofSeq out

  /// The runnable examples in a page, as (args, stdin). `heredocsOnly` is for the agent guide,
  /// which writes commands without `dark` and uses `dark <cmd>` lines as placeholders.
  let examples
    (page : string)
    (heredocsOnly : bool)
    : List<List<string> * Option<string>> =
    let lines = page.Replace("\r", "").Split('\n')
    let found = ResizeArray()
    let mutable i = 0
    while i < lines.Length do
      let line = lines[i].Trim()
      let heredoc = line.EndsWith "<<'EOF'"
      let command =
        if heredocsOnly then
          if heredoc then
            Some(if line.StartsWith "dark " then line.Substring 5 else line)
          else
            None
        elif line.StartsWith "dark " then
          Some(line.Substring 5)
        else
          None
      match command with
      | Some command when heredoc ->
        let indent = lines[i].Length - lines[i].TrimStart().Length
        let body = ResizeArray<string>()
        i <- i + 1
        while i < lines.Length && lines[i].Trim() <> "EOF" do
          let l = lines[i]
          body.Add(if l.Length >= indent then l.Substring indent else l.TrimStart())
          i <- i + 1
        let args = words (command.Substring(0, command.Length - "<<'EOF'".Length))
        found.Add((args, Some(String.concat "\n" body + "\n")))
      | Some command -> found.Add((words command, None))
      | None -> ()
      i <- i + 1
    List.ofSeq found

  let refusal =
    System.Text.RegularExpressions.Regex(
      "Encountered a Runtime Error|couldn't be found|Parse error|Invalid location|"
      + "not found|Not found|type error|Unresolved|Error:|error:|error at |reserved owner|Could not save"
    )

  /// The examples of several pages, run in page order on one instance, so a later page may use
  /// what an earlier one saved.
  let runPages
    (name : string)
    (pages : List<List<string>>)
    (heredocsOnly : bool)
    (floor : int)
    =
    instanceTest $"""every example in `dark {name}` runs as written""" (fun state ->
      task {
        let i =
          match state with
          | Instance i -> i
          | _ -> Tests.failtestf "%s" "an instance test was handed something else"
        let found = ResizeArray()
        for page in pages do
          let! (_, text, _) = Tests.CliInstance.runRaw i page
          found.AddRange(examples (plain text) heredocsOnly)
        let found = List.ofSeq found
        // A count of what was RUN, so a page whose examples stopped parsing cannot pass by
        // running none of them.
        Expect.isGreaterThanOrEqual
          (List.length found)
          floor
          $"examples found in the page, got: {found}"
        for (args, input) in found do
          let! (code, out, err) = Tests.CliInstance.runRawWithInput i args input
          let shown = plain (out + err)
          let printed = $"""dark {String.concat " " args}"""
          Expect.equal code 0 $"{printed} exited {code}: {shown}"
          Expect.isFalse
            (refusal.IsMatch shown)
            $"{printed} printed a refusal: {shown}"
      })

  let runPage (page : List<string>) (heredocsOnly : bool) (floor : int) =
    runPages (String.concat " " page) [ page ] heredocsOnly floor

let helpExamplesRun : List<Test> =
  [ HelpExamples.runPage [ "fn"; "--help" ] false 6
    HelpExamples.runPage [ "type"; "--help" ] false 6
    HelpExamples.runPage [ "val"; "--help" ] false 6
    HelpExamples.runPage [ "trait"; "--help" ] false 3
    HelpExamples.runPage [ "impl"; "--help" ] false 12
    HelpExamples.runPage [ "import"; "--help" ] false 2
    // The main page and every part, so an example that moves between them stays covered.
    HelpExamples.runPages
      "docs for-ai <part>"
      ([ []
         [ "packages" ]
         [ "tests" ]
         [ "permissions" ]
         [ "traces" ]
         [ "scm" ]
         [ "syntax" ] ]
       |> List.map (fun part -> [ "docs"; "for-ai" ] @ part))
      true
      6 ]


/// A save that REPLACES an implementation must not resolve its own calls to the one it replaces.
///
/// An implementation is named by its module, the head name of its self type and its trait, so
/// `impl Tag for B.Box` in module `M` lands on the name `impl Tag for A.Box` held, and replaces it.
/// Save-time resolution runs before the batch is stored and read implementations by name, so it
/// still saw the old one: `h` below was resolved to it, propagation moved that name to the new
/// implementation's fn, and `h` raised a parameter mismatch at run time.
///
/// The other half is what must not break, and it fails as a `MissingImpl` at save rather than at
/// run time: a call to an implementation the batch does not replace, including one the batch
/// re-saves unchanged, still sees it.
let aReplacedImplementationIsNotChosen =
  instanceTest
    "a save does not resolve its calls to an implementation it replaces"
    (fun state ->
      task {
        do! start state
        let modul (name : string) (source : string) =
          let file =
            System.IO.Path.Combine(
              System.IO.Path.GetTempPath(),
              $"dark-{name}.dark"
            )
          System.IO.File.WriteAllText(file, source)
          [ "import"; file; name ]

        do! run state (modul "Tests.ReplA" "type Box = { replA: Int64 }\n")
        do! run state (modul "Tests.ReplB" "type Box = { replB: Int64 }\n")
        do!
          run
            state
            (modul "Tests.ReplT" "trait Tag<'a> =\n  let replTag(v: 'a): String\n")
        let aImpl =
          "impl Tests.ReplT.Tag for Tests.ReplA.Box =\n  let replTag(b: Tests.ReplA.Box): String = \"a\"\n"
        do! run state (modul "Tests.ReplM" aImpl)

        do!
          lacks
            state
            (modul
              "Tests.ReplO"
              ("type Mark = { replM: Int64 }\n\nimpl Tests.ReplT.Tag for Mark =\n  let replTag(m: Mark): String = \"mark\"\n\nlet usesExisting(): String = Tests.ReplT.Tag.replTag(Tests.ReplA.Box { replA = 1 })\n"
               + ""
               + ""))
            "MissingImpl"
            "a batch binding an unrelated implementation still sees the existing one"
        do! evals state "Tests.ReplO.usesExisting()" "a" "and the call runs it"

        do!
          lacks
            state
            (modul
              "Tests.ReplM"
              (aImpl
               + "\nlet sameAgain(): String = Tests.ReplT.Tag.replTag(Tests.ReplA.Box { replA = 2 })\n"))
            "MissingImpl"
            "re-saving an implementation unchanged does not count as replacing it"

        do!
          shows
            state
            (modul
              "Tests.ReplM"
              ("impl Tests.ReplT.Tag for Tests.ReplB.Box =\n  let replTag(b: Tests.ReplB.Box): String = \"b\"\n\nlet h(x: Tests.ReplA.Box): String = Tests.ReplT.Tag.replTag(x)\n\nlet g(x: Tests.ReplB.Box): String = Tests.ReplT.Tag.replTag(x)\n"
               + ""
               + ""))
            "MissingImpl"
            "the save says the A.Box call has nothing left to run"
        do!
          evals
            state
            "Tests.ReplM.g(Tests.ReplB.Box { replB = 1 })"
            "b"
            "the call the new implementation applies to runs it"
        do!
          evals
            state
            "Tests.ReplM.h(Tests.ReplA.Box { replA = 1 })"
            "has no implementation"
            "and the other was not resolved to the implementation the save replaced"
      })

let interpolationRecordsItsImpl =
  instanceTest "an interpolation records its Display implementation" (fun state ->
    task {
      do! start state
      do! run state [ "type"; "Tests.Interp.Point"; "{ n: Int64 }" ]
      do!
        run
          state
          [ "impl"
            "Tests.Interp"
            "Stdlib.Display for Point = let display(p: Point): String = \"first\"" ]
      do!
        run
          state
          [ "fn"
            "Tests.Interp.saved"
            "(): String = $\"value: {Tests.Interp.Point { n = 1 }}\"" ]
      do!
        evals
          state
          "Tests.Interp.saved()"
          "value: first"
          "the saved interpolation runs"
      do!
        shows
          state
          [ "deps"; "uses"; "Tests.Interp.saved" ]
          "Tests.Interp.Point.Display.display"
          "the conversion is a saved dependency"
      do!
        run
          state
          [ "impl"
            "Tests.InterpRival"
            "Stdlib.Display for Tests.Interp.Point = let display(p: Tests.Interp.Point): String = \"rival\"" ]
      do!
        evals
          state
          "Tests.Interp.saved()"
          "value: first"
          "a newer implementation cannot change the saved interpolation"
      do!
        evals
          state
          "$\"value: {Tests.Interp.Point { n = 1 }}\""
          "value: rival"
          "a fresh interpolation sees the new implementation"
    })

/// Failed saves show their errors; incomplete saves still warn about trait calls.
let failedSavesDoNotWarnAboutUnresolvedTraitCalls =
  instanceTest
    "failed saves omit trait-call warnings, but incomplete saves keep them"
    (fun state ->
      task {
        do! start state
        let path = System.IO.Path.GetTempFileName()
        let unresolved =
          String.concat
            "\n"
            [ "let pending(n: Int64): Int64 = Tests.TraitWarningMissing.call(n) + 1"
              "let method(n: Int64): String = Stdlib.Display.display(Tests.TraitWarningMissing.call(n))"
              "let bounded(n: Int64): String = Stdlib.display(Tests.TraitWarningMissing.call(n))"
              "let pipedMethod(n: Int64): String = Tests.TraitWarningMissing.call(n) |> Stdlib.Display.display"
              "let pipedBounded(n: Int64): String = Tests.TraitWarningMissing.call(n) |> Stdlib.display"
              "let resolved(n: Int64): Int64 = n + 1" ]
        let save (name : string) (source : string) =
          task {
            System.IO.File.WriteAllText(path, source)
            return! runCliPlain state [ "import"; path; "/Tests." + name ]
          }
        let warning = "warning: could not choose implementations for these calls:"
        try
          let! incomplete = save "TraitWarningIncomplete" unresolved
          Expect.stringContains
            incomplete
            warning
            $"an incomplete save still warns: {incomplete}"
          Expect.stringContains
            incomplete
            "Tests.TraitWarningIncomplete.pending: operator `+`"
            $"the warning identifies the unresolved call: {incomplete}"
          for name, call in
            [ "method", "Stdlib.Display.display"
              "bounded", "Stdlib.display"
              "pipedMethod", "Stdlib.Display.display"
              "pipedBounded", "Stdlib.display" ] do
            Expect.stringContains
              incomplete
              $"Tests.TraitWarningIncomplete.{name}: `{call}`"
              $"the warning identifies the call in {name}: {incomplete}"
          Expect.isFalse
            (incomplete.Contains "Tests.TraitWarningIncomplete.resolved:")
            $"resolved calls do not warn: {incomplete}"
          Expect.stringContains
            incomplete
            "fix that, or annotate the types these calls use, then save again."
            $"the warning explains what to try: {incomplete}"
          Expect.stringContains
            incomplete
            "newest matching implementation at runtime"
            $"the warning explains the runtime behavior: {incomplete}"

          let! typeError =
            save
              "TraitWarningTypeError"
              ("let bad(n: Int64): Int64 = n + \"x\"\n" + unresolved)
          Expect.stringContains
            typeError
            "Type check failed"
            $"the type error is reported: {typeError}"
          Expect.isFalse
            (typeError.Contains warning)
            $"the failed check has no trait-call warning: {typeError}"

          let! valueError =
            save
              "TraitWarningValueError"
              "val broken = Tests.TraitWarningMissing.call(1) + 1"
          Expect.stringContains
            valueError
            "Not saved: Tests.TraitWarningValueError.broken:"
            $"the failed value is reported: {valueError}"
          Expect.isFalse
            (valueError.Contains warning)
            $"the failed save has no trait-call warning: {valueError}"

          // Putting a list in a string, like `$"{xs}"`, is fine, so it gets no warning.
          let! listInterpolation =
            save
              "TraitWarningInterpolation"
              "let show(xs: List<Int64>): String = $\"items: {xs}\""
          Expect.isFalse
            (listInterpolation.Contains warning)
            $"interpolating a type with no Display does not warn: {listInterpolation}"
        finally
          System.IO.File.Delete path
      })

/// A trait call's location names the trait, so its method must be added back.
let unresolvedTraitCallNamesWithoutOriginalText =
  cliTest
    "unresolved trait calls keep their method name without original text"
    (fun target ->
      task {
        let pm = TestUtils.TestUtils.pmPT
        let parsed =
          LibParser.Package.parse
            (TestUtils.TestUtils.localBuiltIns pm)
            pm
            LibParser.NameResolver.OnMissing.Allow
            """module Tests.TraitWarningFallback
let pending(n: Int64): String =
  Stdlib.Display.display(Tests.TraitWarningMissing.call(n))
"""
        let ops =
          match parsed with
          | Ok ops -> LibDB.HashStabilization.computeRealHashes ops
          | Error errors -> failtest $"could not parse trait call: {errors}"

        for keepLocation, expected in
          [ true, "Darklang.Stdlib.Display.display"; false, "display" ] do
          let withoutOriginalText =
            ops
            |> List.map (function
              | PT.PackageOp.AddFn fn ->
                match fn.body with
                | PT.EApply(id,
                            PT.EFnName(callId, nr, bounds, selfType),
                            types,
                            args) ->
                  let nr =
                    { nr with
                        originalName = []
                        resolved =
                          nr.resolved
                          |> Result.map (fun name ->
                            if keepLocation then
                              name
                            else
                              { name with location = None }) }
                  let body =
                    PT.EApply(
                      id,
                      PT.EFnName(callId, nr, bounds, selfType),
                      types,
                      args
                    )
                  PT.PackageOp.AddFn { fn with body = body }
                | _ -> failtest "expected a direct trait call"
              | op -> op)
          let! _, unresolved, _ =
            TraitCalls.resolveTraitCalls
              (executionState target)
              PT.BranchId.Main
              pm
              None
              withoutOriginalText
          Expect.equal
            (unresolved
             |> List.map (fun (name, calls) ->
               name,
               calls
               |> List.map (function
                 | TraitCalls.Function(_, name) -> name
                 | TraitCalls.Operator _ -> failtest "expected a named trait call")))
            [ "Tests.TraitWarningFallback.pending", [ expected ] ]
            "the fallback identifies the method even without the original text"
      })

/// Equal bodies share resolution work, but each call keeps its source identity.
let unresolvedTraitCallsKeepTheirSourceLocations =
  instanceTest
    "unresolved trait calls keep each name and source location"
    (fun state ->
      task {
        do! start state
        let path = System.IO.Path.GetTempFileName()
        let save name lines =
          task {
            System.IO.File.WriteAllText(path, String.concat "\n" lines)
            return! runCliPlain state [ "import"; path; "/Tests." + name ]
          }
        try
          let! helpers =
            save
              "TraitCallHelpers"
              [ "let first<'a: Stdlib.Display>(x: 'a): String ="
                "  Stdlib.Display.display(x)"
                "let second<'a: Stdlib.Display>(x: 'a): String ="
                "  Stdlib.Display.display(x)" ]
          Expect.isFalse
            (helpers.Contains "warning: could not choose implementations")
            $"valid generic deferrals do not warn: {helpers}"

          let! output =
            save
              "TraitCallSites"
              [ "let usingFirst(n: Int64): String ="
                "  Tests.TraitCallHelpers.first(Tests.MissingTraitCall.call(n))"
                "let usingSecond(n: Int64): String ="
                "  Tests.TraitCallHelpers.second(Tests.MissingTraitCall.call(n))"
                "let repeated(n: Int64): Int64 ="
                "  let first = Tests.MissingTraitCall.call(n) + 1"
                "  first + 2" ]
          for expected in
            [ "usingFirst: `Tests.TraitCallHelpers.first` (line 2, column 3)"
              "usingSecond: `Tests.TraitCallHelpers.second` (line 4, column 3)"
              "repeated: operator `+` (line 6, column 15), operator `+` (line 7, column 3)" ] do
            Expect.stringContains
              output
              expected
              $"each call has its own source: {output}"
          Expect.isFalse
            (output.Contains "usingSecond: `Tests.TraitCallHelpers.first`")
            $"a shared body cannot borrow another declaration's spelling: {output}"

          let definition =
            "(n: Int64): String = "
            + "Stdlib.Display.display(Tests.MissingTraitCall.call(n))"
          let! shortForm =
            runCliPlain
              state
              [ "fn"; "/Tests.TraitCallSites.shortForm"; definition ]
          let column = definition.IndexOf("Stdlib.Display.display") + 1
          Expect.stringContains
            shortForm
            $"shortForm: `Stdlib.Display.display` (line 1, column {column})"
            $"the position excludes the short-form parser prefix: {shortForm}"
        finally
          System.IO.File.Delete path
      })

let tests : List<Test> =
  [ aTypeIsUsableByAFunctionAuthoredAfterIt
    interpolationRecordsItsImpl
    traitsAreAuthoredListedAndDisambiguated
    aParseErrorChangesNothing
    aNameThatDisagreesWithTheDeclarationIsRefused
    anOwnerLevelNameNeedsNoModule
    anOwnerLevelConflictIsFoundByName
    deleteRefusesWhileSomethingStillCallsIt
    branchPropagationIgnoresMainDraftCallers
    failedAliasValuesLeaveNoReferenceMetadata
    authoringFollowsStoredCommits
    branchDiscardRestoresReferenceNames
    authoringIdenticalSourceReportsUnchanged
    aRivalCannotReachABoundedCall
    aRivalCannotReachAUnaryOperator
    builtinAccess
    aRivalCannotReachAPipedBoundedCall
    aRefusedImplementationOrBoundSavesNothing
    commitRefusesABoundThatNamesNothing
    aMismatchedImplementationIsReportedAtSave
    aFailedModuleSaveDoesNotEndOnATick
    failedSavesDoNotWarnAboutUnresolvedTraitCalls
    unresolvedTraitCallNamesWithoutOriginalText
    unresolvedTraitCallsKeepTheirSourceLocations
    aReplacedImplementationIsNotChosen ]
  @ helpExamplesRun
