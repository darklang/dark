/// The per-machine secret vault: its file format, versions and reads.
module Tests.SecretVault

open Expecto
open Prelude

module SecretVault = LibExecution.HostSecrets
module HostSecurity = LibExecution.HostSecurity

let private bytes (s : string) = System.Text.Encoding.UTF8.GetBytes s

let private setAll (values : List<string>) : SecretVault.Vault * List<int64> =
  values
  |> List.fold
    (fun (vault, numbers) value ->
      let vault, n =
        SecretVault.set "Me.Mail.key" [ "api.mailgun.net" ] (bytes value) 0L vault
      vault, numbers @ [ n ])
    (SecretVault.empty, [])

let tests =
  testList
    "SecretVault"
    [ test "versions count up, and the two newest are kept" {
        let vault, numbers = setAll [ "a"; "b"; "c" ]
        Expect.equal numbers [ 1L; 2L; 3L ] "each set is the next version"
        let kept =
          Map.tryFind "Me.Mail.key" vault
          |> Option.defaultValue []
          |> List.map (fun (v : SecretVault.Version) -> v.number, v.value)
        Expect.equal
          kept
          [ (3L, bytes "c"); (2L, bytes "b") ]
          "newest first, two kept"
      }

      test "the file format round-trips" {
        let vault, _ = setAll [ "a"; "b" ]
        let vault, _ = SecretVault.set "Me.Sign.key" [] (bytes "s") 5L vault
        Expect.equal
          (SecretVault.fromBytes (SecretVault.toBytes vault))
          vault
          "read back as written"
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
          System.IO.File.WriteAllBytes(
            System.IO.Path.Combine(dir, SecretVault.fileName),
            bytes "not a vault"
          )
          Expect.isError (SecretVault.read paths) "damaged is an error, never empty"
        finally
          System.IO.Directory.Delete(dir, true)
      } ]
