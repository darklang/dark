/// Where a run's random values come from: the OS, or a seeded generator for tests.
///
/// Only the values Dark code asks for (`Random.*`, and `Uuid.generate` over it) come from here. The host's
/// own ids (store rows, package items, traces, processes) never do: they outlive a run.
module LibExecution.HostRandom

type Generator(seed : int) =
  let rng = System.Random(seed)

  member _.Fill(bytes : byte[]) : unit = lock rng (fun () -> rng.NextBytes bytes)

type Random =
  | Real
  | Seeded of Generator

/// A generator for a test run's seed, mixed with what tells this test apart, so each test's
/// values depend only on the seed and the test, not on what else ran first.
let seeded (seed : int64) (test : string) : Random =
  let digest =
    System.Security.Cryptography.SHA256.HashData(
      System.Text.Encoding.UTF8.GetBytes $"{seed}:{test}"
    )
  Seeded(Generator(System.BitConverter.ToInt32(digest, 0)))

let fill (random : Random) (bytes : byte[]) : unit =
  match random with
  | Real ->
    System.Security.Cryptography.RandomNumberGenerator.Fill(System.Span bytes)
  | Seeded s -> s.Fill bytes
