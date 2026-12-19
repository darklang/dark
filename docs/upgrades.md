# Upgrades

From the stable release on, a new dark opens what any earlier stable dark wrote. Your code (ops, commits, branches, drafts), its hashes, your settings, your policy and your secrets survive every upgrade, even one that skips releases. Projections, caches, compiled builds and traces may be rebuilt or dropped.

Nothing from before the stable release carries across. Those stores are refused, and you start fresh.

## What happens on open

The first time a new build opens a store:

1. It refuses a store a pre-stable dark made, and one a newer dark has written to: a higher `store_meta.schema`, `format` or `op_tag` than its own. Either way it changes nothing.
2. It copies the store to `~/.darklang/backups/data.db.before-upgrade-…`.
3. It adds any new tables. Then it runs every release step the store hasn't run, in order, once, recording each in `store_meta.schema`, with the build and time in `store_upgrades`, in the step's own transaction. Then it adds any new indexes.
4. If the store's ops are in an older blob format (`store_meta.format`), it rewrites each op in the current one. Ids and hashes stay, because they come from the op, not its bytes. The projections re-fold from the log, and traces are dropped.
5. It rebuilds the projections from the ops if any stored item doesn't read in this build. It checks that the store's tables now match the schema, tops the store up with this build's packages, and stamps it. The next open does none of this.

The policy file and the secrets file each carry their own format number. On startup, a policy file in an older format this build reads (`PolicyStore.readOlder`) is rewritten in the current one, and the old file is kept beside it. A secrets file is read through its `upgrades` steps, and the first write in the new format keeps the old file beside it, as `secrets.bin.v<N>`.

## What is persisted, and its version

| Format | Version | Where it changes |
|---|---|---|
| store schema | `LibDB.Releases.schemaVersion` | `backend/migrations/schema/00-initial-schema.sql`, `LibDB/Releases.fs` |
| blob (ops, items, values) | `BaseFormat.CurrentVersion` | `LibSerialization/Binary` |
| op kinds | `PackageOp.highestTag` | `LibSerialization/Binary/Serializers/PT/PackageOp.fs` |
| policy file | `PolicyStore.formatVersion` | `LibDB/PolicyStore.fs` |
| secrets file | `HostSecrets.formatVersion` | `LibExecution/Host/HostSecrets.fs` |

Settings, traces and anything else in the store go with the store schema. Store schema 1 and blob format 1 are the stable cut. The policy and secrets formats keep their numbers, since a pre-stable file of either still reads.

`backend/testfiles/persisted-formats.txt` records each version with a fingerprint of what this build writes. `Persisted formats` in the F# suite fails when what is written changes and the version doesn't, or when a version moves with no way up from the one before. The failure says what to add, and writes `persisted-formats.actual` to copy over once it's added.

## How each kind of change ships

**A new table or index.** Add it to `00-initial-schema.sql`. It reaches existing stores on open, since every statement is `IF NOT EXISTS`, but it still moves the store schema: append a step that does nothing.

**Any other store change** (a column, a backfill, a setting renamed). Append a step to `LibDB.Releases.steps` with the next number, and make the same change in `00-initial-schema.sql` for new stores. A step is frozen once released: a later fix is a new step.

**A language or AST change.** If the op layout moves, bump `BaseFormat.CurrentVersion`. Keep a reader for the old layout, and accept it in `validateVersion`; only the upgrade on open reads it (step 4). Keep the old corpus folder too. A new op kind takes the next tag and moves `PackageOp.highestTag` up to it. A store records the highest tag of any dark that wrote to it (`store_meta.op_tag`), and an older dark refuses a store whose tag is above its own, as it does a newer schema. Nothing old changes, and no store is rewritten. Hashes don't move: `package-ops.golden` pins every op's bytes and hashes, and the canonical hash bytes are frozen.

**A builtin added.** Nothing to do. Stored code names builtins; it doesn't hold a list of them.

**A builtin removed.** Deprecate it first (`RenamedTo` or a message). Removing one that released package code calls needs a release step that repoints those calls.

**A Stdlib rename or removal.** Deprecate it, never delete it. A call holds its callee's hash, so a caller saved before the rename still calls the same code, and the item stays resolvable by hash.

**A policy or secrets format change.** Bump its `formatVersion`. For the policy file, teach `PolicyStore.readOlder` the old format; for the secrets file, add a step from the old version to `HostSecrets.upgrades`, which takes the file's bytes and returns them in the next format.

## Tests

- `Binary Serialization / stored blobs` reads the blobs earlier builds wrote (`backend/testfiles/serialization-corpus`, a `v<N>` folder per version), and checks that the current format writes the same bytes.
- `Binary Serialization / every op keeps its bytes and its hashes` is the hash freeze. `package-ops.readable.txt` beside the golden, and a `.txt` beside each stored-code corpus file, show the same values decoded, so a meant change reads as a plain diff.
- `Persisted formats` covers the version lock, the policy and secrets files (`serialization-corpus/files`), step numbering, and callers that survive a rename.
- The `upgrade-from-release` gate has the newest stable release (`backend/testfiles/stable-releases.txt`) make a store with code, a branch, a draft, a trace, a setting and a policy rule. This build then opens it and must keep all of it, and it must refuse a store at a newer schema or format. Until the first stable release is listed, the gate checks that a pre-stable release's store is refused untouched. `gates upgrade-from-release --all-stable` runs it from every listed release.

When a stable release is published, add its tag to `stable-releases.txt`.

Before tagging a stable release, check it against real stores, locally (they're private, so never in CI): `scripts/testing/check-real-stores <copy of a data.db>...`, with `CLI=` set to the candidate's binary. It reads only a copy of each store, and checks that every op decodes at its hash and every stored item reads, before and after the candidate opens it.
