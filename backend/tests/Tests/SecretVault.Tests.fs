/// Secrets: the per-machine vault, and the ways a value could get out that must not let it.
module Tests.SecretVault

open Expecto
open Prelude

open LibExecution.RuntimeTypes

module SecretVault = LibExecution.HostSecrets
module SecretUse = LibExecution.SecretUse
module HostSecurity = LibExecution.HostSecurity
module Permission = LibExecution.Permissions
module Dval = LibExecution.Dval

let private bytes (s : string) = System.Text.Encoding.UTF8.GetBytes s

let private key = System.Guid.Parse "6f9619ff-8b86-d011-b42d-00c04fc964ff"

let private setAll (values : List<string>) : SecretVault.Vault * List<int64> =
  values
  |> List.fold
    (fun (vault, numbers) value ->
      let vault, n =
        SecretVault.set key "Me.Mail.key" SecretVault.Text (bytes value) 0L vault
      vault, numbers @ [ n ])
    (SecretVault.empty, [])

let private secret : SecretRef =
  { hash = Hash "h"; key = key; name = "Me.Mail.key"; kind = SecretVault.Text }

let private vaultWith (value : string) =
  lazy
    (Ok(
      fst (
        SecretVault.set
          key
          "Me.Mail.key"
          SecretVault.Text
          (bytes value)
          0L
          SecretVault.empty
      )
    ))

let private noCheck _ _ = ()
let private notDeleted _ = false

let private host h = Some(Permission.SecretTarget.Host h)

let private render value target pieces =
  SecretUse.render notDeleted noCheck (vaultWith value) target pieces

let private text value target pieces =
  render value target pieces
  |> Result.bind (fun (b, uses) -> SecretUse.asText uses b)

let vault =
  testList
    "vault"
    [ test "versions count up, and the two newest are kept" {
        let vault, numbers = setAll [ "a"; "b"; "c" ]
        Expect.equal numbers [ 1L; 2L; 3L ] "each set is the next version"
        let kept =
          Map.tryFind key vault
          |> Option.map (fun e -> e.versions)
          |> Option.defaultValue []
          |> List.map (fun (v : SecretVault.Version) -> v.number, v.value)
        Expect.equal
          kept
          [ (3L, bytes "c"); (2L, bytes "b") ]
          "newest first, two kept"
      }

      test "removing the newest version makes the one before current" {
        let vault, _ = setAll [ "a"; "b" ]
        let vault, had = SecretVault.drop key (Some 2L) vault
        Expect.isTrue had "there was a v2"
        Expect.equal
          (SecretVault.current key vault |> Option.map (fun v -> v.number))
          (Some 1L)
          "v1 is current"
        let _, again = SecretVault.drop key (Some 2L) vault
        Expect.isFalse again "v2 is gone"
        let vault, all = SecretVault.drop key None vault
        Expect.isTrue all "every version dropped"
        Expect.isTrue (Map.isEmpty vault) "nothing left"
      }

      test "the file format round-trips, sealed" {
        let vault, _ = setAll [ "a"; "b" ]
        let vault, _ =
          SecretVault.set
            (System.Guid.NewGuid())
            "Me.Other"
            SecretVault.Json
            (bytes "{}")
            5L
            vault
        let machineKey = SecretVault.newKey ()
        let sealedBytes = SecretVault.seal machineKey vault
        Expect.equal
          (SecretVault.unseal machineKey sealedBytes)
          vault
          "read back as written"
        let text = System.Text.Encoding.Latin1.GetString sealedBytes
        Expect.isFalse (text.Contains "Me.Mail.key") "no name in the clear"
        Expect.throws
          (fun () ->
            SecretVault.unseal (SecretVault.newKey ()) sealedBytes
            |> ignore<SecretVault.Vault>)
          "another machine's key can't open it"
      }

      test "a value set before a merge moves to the declaration kept" {
        let vault, _ = setAll [ "a" ]
        let other = System.Guid.NewGuid()
        let vault, moved = SecretVault.refile key other "Me.Mail.key2" vault
        Expect.isTrue moved "moved"
        Expect.equal
          (Map.tryFind other vault |> Option.map (fun e -> e.name))
          (Some "Me.Mail.key2")
          "under the new key and name"
      }

      test "peek shows the last four of a text, a fingerprint of bytes and JSON" {
        Expect.equal
          (SecretVault.peek SecretVault.Text (bytes "ghp_abcdef1234"))
          "…1234"
          "text"
        Expect.equal
          (SecretVault.peek SecretVault.Text (bytes "abcd"))
          "••••"
          "short"
        Expect.stringStarts
          (SecretVault.peek SecretVault.Bytes [| 1uy; 2uy |])
          "2 bytes, sha256 "
          "bytes"
        Expect.stringStarts
          (SecretVault.peek SecretVault.Json (bytes "{\"type\":1,\"key\":2}"))
          "{type, key} sha256 "
          "JSON keys"
      }

      test "set checks a value is its kind" {
        Expect.equal
          (SecretVault.parseInput SecretVault.Bytes (bytes "0a0b"))
          (Ok [| 10uy; 11uy |])
          "hex"
        Expect.equal
          (SecretVault.parseInput SecretVault.Bytes (bytes "AQI="))
          (Ok [| 1uy; 2uy |])
          "base64"
        Expect.isError
          (SecretVault.parseInput SecretVault.Bytes (bytes "not!bytes"))
          "neither"
        Expect.isError
          (SecretVault.parseInput SecretVault.Json (bytes "{"))
          "bad JSON"
      }

      test "a missing file is empty and a damaged one is an error" {
        let dir =
          System.IO.Path.Combine(
            System.IO.Path.GetTempPath(),
            $"secret-vault-{System.Guid.NewGuid()}"
          )
        System.IO.Directory.CreateDirectory dir |> ignore<System.IO.DirectoryInfo>
        try
          let paths = HostSecurity.ProtectedPaths.forInstance dir None
          Expect.equal
            (SecretVault.read paths)
            (Ok SecretVault.empty)
            "missing is empty"
          SecretVault.note
            paths
            [ { at = 1L
                key = key
                version = 2L
                event = "header"
                target = "a.example" } ]
          Expect.equal
            (SecretVault.logFor paths key |> List.map (fun e -> e.event, e.target))
            [ ("header", "a.example") ]
            "a use is logged, with where"
          System.IO.File.WriteAllBytes(
            System.IO.Path.Combine(dir, SecretVault.fileName),
            bytes "not a vault"
          )
          Expect.isError (SecretVault.read paths) "damaged is an error, never empty"
        finally
          System.IO.Directory.Delete(dir, true)
      } ]

let sinks =
  testList
    "sinks"
    [ test "pieces render with the value, base64 included" {
        Expect.equal
          (text
            "hunter2"
            (host "api.mailgun.net")
            [ SecretUse.Plain "Basic "
              SecretUse.Base64 [ SecretUse.Plain "me:"; SecretUse.Value secret ] ])
          (Ok("Basic " + System.Convert.ToBase64String(bytes "me:hunter2")))
          "basic auth"
      }

      test
        "a value that would split a header is refused, by version, without the value" {
        let result =
          text "a\r\nX-Evil: 1" (host "api.mailgun.net") [ SecretUse.Value secret ]
        Expect.equal
          result
          (Error(SecretUse.BadValue(secret, 1L, "a line break")))
          "refused"
      }

      test "a JSON secret sends one field" {
        let json = "{\"client\":{\"email\":\"a@b.c\",\"n\":2}}"
        Expect.equal
          (text
            json
            (host "x.example")
            [ SecretUse.Field(secret, [ "client"; "email" ]) ])
          (Ok "a@b.c")
          "a string's text"
        Expect.equal
          (text
            json
            (host "x.example")
            [ SecretUse.Field(secret, [ "client"; "n" ]) ])
          (Ok "2")
          "anything else as JSON"
        Expect.equal
          (text json (host "x.example") [ SecretUse.Field(secret, [ "nope" ]) ])
          (Error(SecretUse.BadValue(secret, 1L, "no field nope")))
          "a missing field names the path, not the value"
      }

      test "an unset secret is NotSet" {
        Expect.equal
          (SecretUse.render
            notDeleted
            noCheck
            (lazy (Ok SecretVault.empty))
            (host "api.mailgun.net")
            [ SecretUse.Value secret ])
          (Error(SecretUse.NotSet secret))
          "not set"
      }

      test "a deleted secret is Deleted, whatever the vault holds" {
        Expect.equal
          (SecretUse.render
            (fun _ -> true)
            noCheck
            (vaultWith "v")
            (host "api.mailgun.net")
            [ SecretUse.Value secret ])
          (Error(SecretUse.Deleted secret))
          "deleted"
      }

      test "the grant is checked for each use, with the target" {
        let checks =
          System.Collections.Generic.List<string * Option<Permission.SecretTarget>>()
        let check (s : SecretRef) target = checks.Add((s.name, target))
        let _ =
          SecretUse.render
            notDeleted
            check
            (vaultWith "v")
            (host "api.mailgun.net")
            [ SecretUse.Value secret ]
        Expect.equal
          (List.ofSeq checks)
          [ ("Me.Mail.key", host "api.mailgun.net") ]
          "checked once"
      }

      test "a use error never holds the value" {
        let dv =
          SecretUse.useErrorToDT (SecretUse.BadValue(secret, 1L, "a line break"))
        Expect.isFalse
          ((Dval.toDebugString dv).Contains "hunter")
          "only the name, version and problem"
      }

      test "scrub takes values out of what a host echoes back" {
        let echoed =
          DString "GET https://api.mailgun.net/?key=hunter2%2B failed: hunter2+"
        Expect.equal
          (SecretUse.scrub [ "hunter2+" ] echoed)
          (DString "GET https://api.mailgun.net/?key=<secret> failed: <secret>")
          "as written and URL-encoded"
      }

      test "a response body that echoes a value comes back without it" {
        let body =
          Array.concat
            [ [| 0uy; 255uy |]
              bytes "{\"auth\":\"Bearer hunter2+\",\"q\":\"hunter2%2B\"}" ]
        let scrubbed = SecretUse.scrubBytes [ "hunter2+" ] body
        Expect.equal
          scrubbed
          (Array.concat
            [ [| 0uy; 255uy |]
              bytes "{\"auth\":\"Bearer <secret>\",\"q\":\"<secret>\"}" ])
          "as written and URL-encoded, other bytes kept"
        let clean = bytes "nothing here"
        Expect.isTrue
          (obj.ReferenceEquals(SecretUse.scrubBytes [ "hunter2+" ] clean, clean))
          "a body without one is left as it is"
      }

      testTask "a streamed body is scrubbed, a value split across reads included" {
        let reads = [ "xx hun"; "ter2"; "+ yy hunter2"; "+" ] |> List.map bytes
        let nextChunk =
          let source = System.Collections.Generic.Queue<byte[]>(reads)
          fun (_ : int) ->
            System.Threading.Tasks.ValueTask<Option<byte[]>>(
              if source.Count = 0 then None else Some(source.Dequeue())
            )
        let values = [ "hunter2+" ]
        let stream =
          LibExecution.Stream.newBytesThrough
            (SecretUse.scrubBytes values)
            (SecretUse.longest values - 1)
            nextChunk
            None
        let rec drain (dv : Dval) (acc : List<byte[]>) =
          task {
            match! LibExecution.Stream.readNext dv with
            | Some(DBytes(Ephemeral e), rest) ->
              return! drain rest (acc @ [ e.ToArray() ])
            | Some _ -> return Exception.raiseInternal "a chunk that is not bytes" []
            | None -> return acc
          }
        let! chunks = drain stream []
        let whole = System.Text.Encoding.UTF8.GetString(Array.concat chunks)
        Expect.equal
          whole
          "xx <secret> yy <secret>"
          "every value, wherever the reads split it"
      }

      test "what a child prints is scrubbed of the values in its env" {
        let printed = bytes "GH_TOKEN=hunter2+\nok\n"
        Expect.equal
          (System.Text.Encoding.UTF8.GetString(
            SecretUse.scrubBytes [ "hunter2+" ] printed
          ))
          "GH_TOKEN=<secret>\nok\n"
          "the value is gone, the rest is kept"
      } ]

let dvals =
  testList
    "DSecret"
    [ test "prints as its name" {
        Expect.equal
          (Dval.toDebugString (DSecret secret))
          "secret Me.Mail.key"
          "name only"
      }

      test "equal by key, whatever else it carries" {
        Expect.isTrue
          (Dval.equals
            (DSecret secret)
            (DSecret { secret with name = "Me.Mail.old" }))
          "a rename is the same secret"
        Expect.isFalse
          (Dval.equals
            (DSecret secret)
            (DSecret { secret with key = System.Guid.NewGuid() }))
          "another key is another secret"
      } ]

let tests = testList "Secrets" [ vault; sinks; dvals ]
