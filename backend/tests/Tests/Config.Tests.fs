/// `LibDB.Config` is the mutable, per-install local key/value store (`config_v0`): the current
/// branch, the scheduler knobs, the tracing knobs. Deliberately NOT content-addressed.
///
/// These cover the get/set/upsert contract the boot-time settings read relies on.
module Tests.Config

open System.Threading.Tasks

open Expecto
open Prelude

open TestUtils.TestUtils

module Config = LibDB.Config
module RT = LibExecution.RuntimeTypes

let tests =
  testList
    "LibDB.Config"
    [ testTask "set then get round-trips" {
        Config.set store "test.config.k1" "hello"
        let v = Config.get store "test.config.k1"
        Expect.equal v (Some "hello") "get returns the value that was set"
      }

      testTask "an unset key resolves to None" {
        let v = Config.get store "test.config.definitely-absent-xyz"
        Expect.equal v None "absent key -> None"
      }

      testTask "set is an upsert (a second set overwrites)" {
        Config.set store "test.config.k2" "a"
        Config.set store "test.config.k2" "b"
        let v = Config.get store "test.config.k2"
        Expect.equal v (Some "b") "the later value wins"
      }

      testTask "unset forgets a key, and an unset key is not an empty one" {
        Config.set store "test.config.k3" ""
        let empty = Config.get store "test.config.k3"
        Expect.equal empty (Some "") "set to empty is Some empty"
        Config.unset store "test.config.k3"
        let gone = Config.get store "test.config.k3"
        Expect.equal gone None "unset is None"
        Config.unset store "test.config.k3"
      }

      test "checkUnset refuses only what has no default to go back to" {
        Expect.isOk
          (Config.checkUnset "trace.record")
          "a setting goes back to its default"
        Expect.isOk (Config.checkUnset "live.show") "so do Dark's own keys"
        Expect.isOk (Config.checkUnset "test.anything") "and test keys"
        Expect.isError (Config.checkUnset "instance.id") "the id is made once"
        Expect.isError
          (Config.checkUnset "current_branch")
          "the branch moves with switch"
        Expect.isError (Config.checkUnset "trace.recrod") "a typo is not a key"
      }

      test "check refuses a key nothing reads, and the keys only the runtime writes" {
        let check = Config.check (fun _ -> true)
        Expect.isError (check "trace.recrod" "on") "a typo is not a key"
        Expect.isError
          (check "current_branch" "x")
          "the branch moves with selectBranch"
        Expect.isError (check "current_branch_name" "x") "and so does its name"
        Expect.isError (check "instance.id" "x") "the id is made once"
        Expect.isOk (check "test.anything" "x") "test keys are free"
        Expect.isOk (check "live.show" "Some.View") "Dark's own keys take any value"
      }

      test "check takes only what the boot reads back" {
        let check = Config.check (fun name -> name = "Darklang.Known.fn")
        Expect.isError
          (check "exec.storePollMs" "5")
          "the boot ignores a poll under 10 ms"
        Expect.isOk (check "exec.storePollMs" "10") "10 ms will do"
        Expect.isError (check "exec.workers" "-1") "no negative counts"
        Expect.isError
          (check "exec.workers" "99999999999")
          "workers is read as an Int32"
        Expect.isOk (check "trace.maxMb" "99999999999") "the caps are Int64"
        Expect.isError
          (check "exec.spreadCrossover" "-1")
          "spreading is turned off by exec.spread, not a negative crossover"
        Expect.isOk (check "exec.spread" "off") "on or off"
        Expect.isError (check "trace.record" "yes") "on or off"
        Expect.isOk
          (check "exec.policy" "Darklang.Known.fn")
          "a policy the boot finds"
        Expect.isError
          (check "exec.policy" "Zzz.Nope.nope")
          "and not one it does not"
        Expect.isError (check "exec.policy" "") "empty is unset, not set"
        Expect.isOk (check "test.anything" "") "a test key may hold empty"
        Expect.isError (check "instance.name" "  ") "a name is not blank"
        Expect.isOk (check "instance.name" "laptop") "a name"
        Expect.isOk (check "ai.agent" "codex") "an agent the tour runs"
        Expect.isError (check "ai.agent" "gpt") "and not one it does not"
      }

      testTask "instance.id is made once, and kept" {
        Config.ensureInstance store
        let first = Config.get store "instance.id"
        Config.ensureInstance store
        let second = Config.get store "instance.id"
        Expect.isSome first "an id is made"
        Expect.equal second first "and never changes"
      }

      // a `config set` after start reaches the next run: it reads the store through the host
      testTask "a run takes the per-run settings its host reads now" {
        let state = executionStateFor pmPT false
        let state =
          { state with traceCaps = { state.traceCaps with record = Some true } }
        let reading (settings : Map<string, string>) =
          { state with
              host = { state.host with settings = Some(fun () -> settings) } }
        let set =
          LibDB.RunSettings.refreshed (
            reading (
              Map
                [ "exec.maxInstructions", "500"
                  "exec.spread", "off"
                  "trace.keep", "7" ]
            )
          )
        Expect.equal set.exec.maxInstructions 500L "the cap"
        Expect.isFalse set.spread.on "spread off"
        Expect.equal set.traceCaps.keep 7L "traces kept"
        Expect.equal set.traceCaps.record (Some true) "the flag stays"
        let unset =
          LibDB.RunSettings.refreshed { set with host = (reading Map.empty).host }
        Expect.equal unset.exec.maxInstructions 0L "back to none"
        Expect.isTrue unset.spread.on "back on"
        Expect.equal
          unset.traceCaps.keep
          RT.Tracing.defaultCaps.keep
          "back to the default"
        let noReader = LibDB.RunSettings.refreshed { set with host = state.host }
        Expect.equal
          noReader.exec.maxInstructions
          500L
          "no reader keeps the state's own"
      } ]
