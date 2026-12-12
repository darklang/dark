#!/usr/bin/env bash
. ./scripts/devcontainer/_assert-in-container "$0" "$@"
. ./scripts/devcontainer/_lower-priority "$0" "$@"

# Builds the `darklang` CLI exe(s) for specified or default runtime(s).
#
# Usage:
#   ./scripts/build/build-release-cli-exes.sh                    # Build for current container runtime
#   ./scripts/build/build-release-cli-exes.sh --runtimes=all     # Build for all supported runtimes
#   ./scripts/build/build-release-cli-exes.sh --runtimes=linux-x64,osx-arm64  # Build for specific runtimes
#   ./scripts/build/build-release-cli-exes.sh --mode=aot         # NativeAOT publish (see below)
#   ./scripts/build/build-release-cli-exes.sh --seed=path/to.db  # Use a pre-exported seed
#   ./scripts/build/build-release-cli-exes.sh --darkc-dir=DIR    # Embed the compiler (see below)
#   ./scripts/build/build-release-cli-exes.sh --rebuild          # Publish even if clis/ has this build
#   ./scripts/build/build-release-cli-exes.sh --reuse-libraries  # Compile only Cli (see below)
#
# Supported runtimes: linux-x64, linux-musl-x64, linux-arm64, linux-musl-arm64, linux-arm, osx-x64,
# osx-arm64
#
# Publish modes:
#   r2r    ReadyToRun + single-file + trimmed. The explicit fast path.
#   aot    NativeAOT for every requested runtime. Errors out if any requested
#          runtime can't be AOT-built from this host (see the guards below).
#   auto   AOT where it's possible, R2R where it isn't. The DEFAULT, and what the
#          release matrix uses: windows falls back without the caller
#          having to know why.
#
# NativeAOT runs ilc and then the *platform* linker, so a build host can only
# produce binaries for its own OS family. Cross-architecture within a family
# (an arm64 mac targeting osx-x64) is allowed and left to ilc to accept or
# reject; cross-OS is refused up front, because the failure is otherwise a
# confusing link error several minutes in.
#
# The compiler: only GitHub release builds pass --darkc-dir. Each Linux x64 or arm64 runtime
# then embeds DIR/darkc-linux-<x86_64|aarch64> (`scripts/compiler/build-static` builds one), and
# osx-arm64 embeds DIR/darkc-macos-arm64 (`scripts/compiler/build-macos`); a missing one is an
# error. Other runtimes embed none. Without --darkc-dir, a build for this machine's own runtime
# embeds the pinned darkc `scripts/compiler/build` leaves in rundir/compiler/, when it is there.
#
# A runtime whose binary in clis/ was built from this exact input is not built again:
# same tree (uncommitted and untracked files included), commit, seed, sqlite archive,
# package-ref hashes, mode, gzip and toolchain. Each binary has a `.key` beside it listing
# those, and when it matches, the seed export and the publish are both skipped. --rebuild
# builds anyway, and --reuse-libraries always does, since the libraries it links aren't in
# the key.

set -euo pipefail

# shellcheck source=scripts/perf/_common
. ./scripts/perf/_common  # release_tree_hash

# Parse arguments
RUNTIMES_ARG=""
GZIP_OUTPUT=false
# `auto`, not `r2r`: R2R is not the artifact we ship, and a binary nobody runs is one every
# measurement and every gate then describes instead of the real thing. AOT costs about 40 seconds
# more on the one-runtime default. `auto` rather than `aot` because
# `aot` errors out on a runtime this host cannot AOT-build, and `--runtimes=all` on Linux contains
# several; auto falls back per runtime, which is what the release matrix already does.
# `--mode=r2r` is the explicit fast path.
MODE="auto"
SEED_PATH=""
DARKC_DIR=""
DRY_RUN=false
REBUILD=false
REUSE_LIBRARIES=false

for arg in "$@"; do
  case $arg in
    --dry-run)
      # Print the per-runtime publish plan and stop. Cheap way to check mode
      # selection, and what the guards would say, without a publish.
      DRY_RUN=true
      ;;
    --rebuild)
      REBUILD=true
      ;;
    --runtimes=*)
      RUNTIMES_ARG="${arg#*=}"
      ;;
    --gzip)
      GZIP_OUTPUT=true
      ;;
    --mode=*)
      MODE="${arg#*=}"
      ;;
    --aot)
      # Alias for --mode=aot. Kept because the notes and muscle memory use it.
      MODE="aot"
      ;;
    --seed=*)
      # Use an already-exported seed instead of exporting one here. CI exports
      # once in a dedicated job and hands the same bytes to every build job:
      # the export isn't safe against concurrent use of the store, and doing it
      # N times is N chances to embed a corrupt seed.
      SEED_PATH="${arg#*=}"
      ;;
    --darkc-dir=*)
      DARKC_DIR="${arg#*=}"
      ;;
    --reuse-libraries)
      # Compile only Cli, against the Release libraries an earlier build in this tree left
      # in backend/Build/out. Without it the publish compiles every library again, because
      # its global properties (the runtime, PublishAot) differ from a plain build's, and
      # gets the same bytes. CI's build jobs use it; the release jobs don't, since nothing
      # here checks that those libraries are this checkout's.
      REUSE_LIBRARIES=true
      ;;
    *)
      echo "Unknown argument: $arg"
      exit 1
      ;;
  esac
done

case "$MODE" in
  r2r|aot|auto) ;;
  *)
    echo "Unknown --mode=$MODE (expected r2r, aot or auto)"
    exit 1
    ;;
esac

sha=$(git rev-parse HEAD | cut -c 1-10)
release="alpha-$sha"

# All supported runtimes.
ALL_RUNTIMES="linux-x64 linux-musl-x64 linux-arm64 linux-musl-arm64 linux-arm osx-x64 osx-arm64"

# Which runtimes we can NativeAOT at all.
#
# Windows is not a supported runtime at all any more, AOT or R2R: the CLI's
# filesystem layer is posix-only by its own documentation, build-sqlite.sh
# produces no Windows archives, and a win-* binary could therefore start and
# then fail to open a store. See later/backend/src/LibExecution/Host/
# HostProcess.fs.windows-job for what putting it back involves.
#
# linux-arm (armv7) is absent here but IS still built, as R2R. .NET 10's 32-bit ARM NativeAOT runtime
# needs glibc symbols that only appeared in ~2.34, well above the floor we
# target, so it can't be linked here at all. That's a runtime requirement
# rather than a toolchain gap, so it isn't going to be fixed by better
# cross-compile flags. armv7 keeps the R2R build.
#
# The musl runtimes ARE supported, but only from a musl host: cross-compiling to
# musl from glibc is the part that fights you. CI builds both in one x64 Alpine
# job, linux-musl-arm64 cross-linked against an Alpine aarch64 sysroot.
AOT_CAPABLE_RUNTIMES="linux-x64 linux-musl-x64 linux-arm64 linux-musl-arm64 osx-x64 osx-arm64"

# OS family of a runtime identifier, for the cross-OS guard.
rid_os_family() {
  case "$1" in
    linux-*) echo "linux" ;;
    osx-*)   echo "osx" ;;
    *)       echo "" ;;
  esac
}

case "$(uname -s)" in
  Linux)  HOST_OS_FAMILY="linux" ;;
  Darwin) HOST_OS_FAMILY="osx" ;;
  *)
    echo "Unsupported build host: $(uname -s)"
    exit 1
    ;;
esac

# Can this host NativeAOT this runtime? Capability plus same-OS-family.
can_aot() {
  local rid="$1"
  case " $AOT_CAPABLE_RUNTIMES " in
    *" $rid "*) ;;
    *) return 1 ;;
  esac
  [[ "$(rid_os_family "$rid")" == "$HOST_OS_FAMILY" ]]
}

# Cross-architecture AOT needs an explicit linker toolchain. NativeAOT drives
# the final link through a C compiler, and the default gcc cannot cross-target
# at all: ilc passes `--target=<triple>` and gcc rejects it outright. clang takes
# --target, so a cross RID gets clang plus a sysroot.
#
# Same-arch builds are left alone: they link with the default toolchain, which
# is what the validated linux-x64 path already uses.
#
# The sysroot paths are what the cross packages in Dockerfile.build-base install.
# A build host without those packages fails at link, which is the guard below.
cross_triple_for_runtime() {
  local rid="$1" host_arch
  host_arch=$(uname -m)
  case "$rid" in
    linux-arm64) [[ "$host_arch" == "aarch64" ]] || echo "aarch64-linux-gnu" ;;
    linux-musl-arm64) [[ "$host_arch" == "aarch64" ]] || echo "aarch64-linux-musl" ;;
    linux-arm)   [[ "$host_arch" == "armv7l" ]] || echo "arm-linux-gnueabihf" ;;
    *)           echo "" ;;
  esac
}

# The mode to actually publish a given runtime with.
mode_for_runtime() {
  local rid="$1"
  case "$MODE" in
    r2r) echo "r2r" ;;
    aot) echo "aot" ;;
    auto)
      if can_aot "$rid"; then echo "aot"; else echo "r2r"; fi
      ;;
  esac
}

# Determine which runtimes to build
if [[ -z "$RUNTIMES_ARG" ]]; then
  # Default: detect current container runtime
  machine_arch=$(uname -m)
  case "$machine_arch" in
    x86_64)  runtimes="linux-x64" ;;
    aarch64) runtimes="linux-arm64" ;;
    *)
      echo "Unsupported machine architecture: $machine_arch"
      exit 1
      ;;
  esac
  echo "Building for detected runtime: $runtimes"
elif [[ "$RUNTIMES_ARG" == "all" ]]; then
  runtimes="$ALL_RUNTIMES"
  echo "Building for all supported runtimes"
  GZIP_OUTPUT=true  # Always gzip when building all
else
  # Parse comma-separated list
  runtimes="${RUNTIMES_ARG//,/ }"
  echo "Building for specified runtimes: $runtimes"
fi

# Guard: --mode=aot is a promise that every requested runtime gets AOT. If one
# of them can't, say so now and name the reason, rather than failing at link
# time ten minutes in. --mode=auto makes no such promise and skips this.
if [[ "$MODE" == "aot" ]]; then
  refused=""
  for rt in $runtimes; do
    if ! can_aot "$rt"; then
      case " $AOT_CAPABLE_RUNTIMES " in
        *" $rt "*)
          refused+="  $rt: needs a $(rid_os_family "$rt") build host (this one is $HOST_OS_FAMILY)"$'\n'
          ;;
        *)
          refused+="  $rt: not AOT-capable (no sqlite archive, no <NativeLibrary> in Cli.fsproj)"$'\n'
          ;;
      esac
    fi
  done
  if [[ -n "$refused" ]]; then
    echo "--mode=aot requested, but these runtimes can't be AOT-built here:"
    printf '%s' "$refused"
    echo "Use --mode=auto to fall back to R2R for these, or build them on the right host."
    exit 1
  fi
fi

# Report the plan before spending anything on it. --dry-run stops here, which
# is enough to check the mode selection without a publish.
echo "Publish plan:"
for rt in $runtimes; do
  echo "  $rt -> $(mode_for_runtime "$rt")"
done
if [[ "$DRY_RUN" == "true" ]]; then
  exit 0
fi

sha256_of() {
  if [[ ! -f "$1" ]]; then
    echo "none"
  elif command -v sha256sum >/dev/null; then
    sha256sum "$1" | cut -d' ' -f1
  else
    shasum -a 256 "$1" | cut -d' ' -f1
  fi
}

# The darkc `scripts/compiler/build` made for the pinned commit, if it is here.
pinned=$(sed -n 's/^val pinnedCommit = "\([0-9a-f]*\)"$/\1/p' packages/darklang/compiler/darkc.dark)
PINNED_DARKC=""
if [[ -n "$pinned" && -x "rundir/compiler/${pinned:0:9}/darkc" ]]; then
  PINNED_DARKC="$PWD/rundir/compiler/${pinned:0:9}/darkc"
fi
case "$(uname -m)" in
  x86_64)  HOST_RUNTIME="linux-x64" ;;
  aarch64) HOST_RUNTIME="linux-arm64" ;;
  *)       HOST_RUNTIME="" ;;
esac

# The darkc a runtime embeds: from --darkc-dir, else the pinned one for this machine's runtime.
darkc_for() {
  if [[ -z "$DARKC_DIR" ]]; then
    if [[ -n "$PINNED_DARKC" && "$1" == "$HOST_RUNTIME" ]]; then echo "$PINNED_DARKC"; fi
    return 0
  fi
  case "$1" in
    linux-x64|linux-musl-x64) echo "$DARKC_DIR/darkc-linux-x86_64" ;;
    linux-arm64|linux-musl-arm64) echo "$DARKC_DIR/darkc-linux-aarch64" ;;
    osx-arm64) echo "$DARKC_DIR/darkc-macos-arm64" ;;
  esac
}

# Everything that goes into one runtime's binary, one `name value` per line. The tree
# covers the source, the package locks and global.json; the rest are inputs git ignores, or
# that come from the build host.
#
# The seed is named by its bytes when it's passed in. One exported here is named by the
# tree instead: it is this checkout's packages, and two exports of one tree still differ
# in their bytes, because every package reload adds a commit row stamped with the time.
TREE_HASH="$(release_tree_hash)"
if [[ -n "$SEED_PATH" ]]; then
  SEED_KEY="$(sha256_of "$SEED_PATH")"
else
  SEED_KEY="exported from the tree"
fi
build_key() {
  local rt="$1" rt_mode="$2" triple linker
  triple="$(cross_triple_for_runtime "$rt")"
  if [[ -n "$triple" ]]; then linker="$(clang --version 2>/dev/null | head -1)"; else linker="$(cc --version 2>/dev/null | head -1)"; fi
  echo "tree $TREE_HASH"
  echo "commit $(git rev-parse HEAD)"
  echo "seed $SEED_KEY"
  echo "package-ref-hashes $(sha256_of backend/src/LibExecution/package-ref-hashes.txt)"
  echo "sqlite $(sha256_of "backend/src/Cli/lib/libe_sqlite3-$rt.a")"
  echo "runtime $rt"
  echo "darkc $(sha256_of "$(darkc_for "$rt")")"
  echo "mode $rt_mode"
  echo "gzip $GZIP_OUTPUT"
  echo "host $(uname -sm)"
  echo "dotnet $(cd backend && dotnet --version)"
  echo "linker ${linker:-unknown}"
}

# The file a runtime's build ends up as.
output_for_runtime() {
  local out="clis/darklang-$release-$1"
  if [[ $1 == win-* ]]; then out="$out.exe"; fi
  if [[ "$GZIP_OUTPUT" == "true" ]]; then out="$out.gz"; fi
  echo "$out"
}

for rt in $runtimes; do
  darkc="$(darkc_for "$rt")"
  if [[ -n "$darkc" && ! -f "$darkc" ]]; then
    builder=build-static
    [[ "$rt" == osx-* ]] && builder=build-macos
    echo "--darkc-dir=$DARKC_DIR has no $(basename "$darkc") for $rt. scripts/compiler/$builder builds it."
    exit 1
  fi
done

# Leave out each runtime already built from this exact input, before the seed export, the
# SQLite archives and the publish, which are what take the time.
if [[ "$REBUILD" != "true" && "$REUSE_LIBRARIES" != "true" ]]; then
  pending=""
  for rt in $runtimes; do
    output="$(output_for_runtime "$rt")"
    key_file="clis/darklang-$release-$rt.key"
    if [[ -f "$output" && -f "$key_file" ]] \
      && [[ "$(cat "$key_file")" == "$(build_key "$rt" "$(mode_for_runtime "$rt")")" ]]; then
      echo "Skipping $rt: $output is already built from this exact input ($key_file). --rebuild to publish anyway."
      # Newest again, so tools that pick the newest binary, or compare its age to the source, see it.
      touch "$output"
    else
      pending+="${pending:+ }$rt"
    fi
  done
  runtimes="$pending"
  if [[ -z "$runtimes" ]]; then
    echo "Nothing to build."
    exit 0
  fi
fi

mkdir -p clis

# Export a seed (smaller DB) and use it as the embedded data.db for smaller exes.
# The seed has full schema but no derived data — the grow step rebuilds on first run.
# We intentionally ship the slim seed (not a pre-projected DB) so every user
# has the same boot path and the ops are present for rewind/inspection.
#
# With --seed, we take someone else's export as-is. That's how the release
# matrix gets identical embedded bytes across every artifact, and how a build
# host with no LocalExec (a macOS runner) participates at all.
if [[ -n "$SEED_PATH" ]]; then
  if [[ ! -f "$SEED_PATH" ]]; then
    echo "--seed=$SEED_PATH does not exist"
    exit 1
  fi
  echo "Using pre-exported seed: $SEED_PATH"
  mkdir -p rundir
  # cp refuses to copy a file onto itself.
  if [[ ! "$SEED_PATH" -ef rundir/seed.db ]]; then
    cp "$SEED_PATH" rundir/seed.db
  fi
else
  # Refresh LocalExec and packages before exporting this checkout's seed.
  scripts/build/_dotnet-wrapper build --configuration Debug src/LocalExec/LocalExec.fsproj
  scripts/build/run-migrations
  scripts/build/reload-packages
  echo "Exporting seed for embedding..."
  sqlite3 rundir/data.db "PRAGMA wal_checkpoint(TRUNCATE);" || true
  scripts/run-local-exec export-seed rundir/seed.db
fi
echo "Embedded seed ready ($(du -h rundir/seed.db | cut -f1))"

# AOT-published CLIs statically link libe_sqlite3 (DirectPInvoke binding in
# Cli.fsproj), so the per-RID archives must exist before `dotnet publish`.
# JIT publish dynamically loads the .so from the NuGet, so this step is a
# no-op for the R2R runtimes.
sqlite_runtimes=""
for rt in $runtimes; do
  if [[ "$(mode_for_runtime "$rt")" == "aot" ]]; then
    sqlite_runtimes+="${sqlite_runtimes:+,}$rt"
  fi
done
if [[ -n "$sqlite_runtimes" ]]; then
  ./scripts/build/build-sqlite.sh --runtimes="$sqlite_runtimes"
fi

# Build function
build_for_runtime() {
  local rt="$1"
  local rt_mode
  rt_mode="$(mode_for_runtime "$rt")"

  target="clis/darklang-$release-$rt"
  # Gone until the new binary is in place, so a publish that fails leaves no key for the old one.
  rm -f "$target.key"
  echo "Building for runtime: $rt (mode: $rt_mode)"

  local reuse_args=()
  if [[ "$REUSE_LIBRARIES" == "true" ]]; then
    reuse_args=(/p:BuildProjectReferences=false)
  fi

  local darkc darkc_args=()
  darkc="$(darkc_for "$rt")"
  if [[ -n "$darkc" ]]; then
    mkdir -p rundir/compiler
    dotnet fsi scripts/build/compress-seed.fsx "$darkc" "rundir/compiler/darkc-$rt.br"
    darkc_args=("/p:DarkcBr=$PWD/rundir/compiler/darkc-$rt.br")
    echo "  embedding $darkc"
  fi

  if [[ "$rt_mode" == "aot" ]]; then
    # The archive has to be there before ilc, not discovered missing by the
    # linker. build-sqlite.sh above should have produced it; this catches a
    # stale cache restoring a partial lib/ directory, which is the realistic
    # way to get here.
    if [[ ! -f "backend/src/Cli/lib/libe_sqlite3-$rt.a" ]]; then
      echo "Missing backend/src/Cli/lib/libe_sqlite3-$rt.a, needed to AOT-link $rt."
      echo "Run: ./scripts/build/build-sqlite.sh --runtimes=$rt"
      exit 1
    fi

    # Cross-arch targets need clang and a sysroot; same-arch uses the default
    # toolchain. See cross_triple_for_runtime above for why.
    # Expanded below as ${cross_args[@]+...}: under `set -u`, bash 3.2 (macOS)
    # treats an empty array's expansion as unbound and aborts. Same-arch
    # targets leave this empty, so every macOS build hit it.
    local cross_args=() triple
    triple="$(cross_triple_for_runtime "$rt")"
    if [[ -n "$triple" ]]; then
      if [[ ! -d "/usr/$triple" ]]; then
        echo "Cross-linking $rt needs a sysroot at /usr/$triple, which isn't here."
        echo "Build in the release image (Dockerfile.build-base), which installs it."
        exit 1
      fi
      echo "  cross-linking via clang, sysroot /usr/$triple"
      # LinkerFlavor=lld matters as much as the sysroot: the default is the
      # host's ld.bfd, which fails with "unrecognised emulation mode" because
      # an x86_64 bfd can't emit for another architecture. lld cross-links
      # natively.
      # ObjCopyName is the third piece. After linking, ilc strips the binary
      # with objcopy, and the host x86_64 objcopy can't read an aarch64 file
      # ("Unable to recognise the format of the input file"). The cross
      # binutils ship a target-prefixed one; Alpine has none, and llvm-objcopy
      # reads every architecture.
      local objcopy="$triple-objcopy"
      command -v "$objcopy" > /dev/null || objcopy=llvm-objcopy
      cross_args=(
        /p:CppCompilerAndLinker=clang
        "/p:SysRoot=/usr/$triple"
        /p:LinkerFlavor=lld
        "/p:ObjCopyName=$objcopy"
      )
    fi

    # The musl runtimes link fully static, OpenSSL included, so the same binary runs
    # on Alpine, on glibc distros and in a `FROM scratch` container.
    # Without this, it needs musl's loader (which a glibc system doesn't have),
    # and .NET dlopens the system's libssl/libcrypto on first TLS use.
    #
    # Only here, because only musl links statically in a supported way: glibc's
    # NSS and iconv dlopen behind your back, and macOS has no static libSystem.
    # StaticOpenSslLinking compiles .NET's OpenSSL shim from source at publish
    # time, so the build host needs cmake, openssl-dev and openssl-libs-static
    # (the Alpine CI job installs them).
    #
    # What still comes from the system at runtime: CA certificates, from
    # /etc/ssl (Alpine's OpenSSL is built with that OPENSSLDIR). The host's
    # openssl.cnf is NOT read unless OPENSSL_CONF names one: it was written for
    # the host's OpenSSL, and Fedora's aborts ours. See StaticOpenSsl in Cli.fs.
    #
    # That shim is built by cmake, which knows nothing of the cross flags above and
    # would build it for the host. A cross build hands cmake a toolchain file, which
    # cmake reads from the environment, so the shim is compiled for the target
    # against the sysroot's OpenSSL.
    local static_args=() shim_env=()
    if [[ "$rt" == linux-musl-* ]]; then
      echo "  linking statically, OpenSSL included"
      static_args=(
        /p:StaticExecutable=true
        /p:StaticOpenSslLinking=true
      )
      if [[ -n "$triple" ]]; then
        shim_env=(
          "CMAKE_TOOLCHAIN_FILE=$PWD/scripts/build/cross-openssl-shim.cmake"
          "DARK_CROSS_TRIPLE=$triple"
          "DARK_CROSS_SYSROOT=/usr/$triple"
        )
      fi
    fi

    # AOT mode: native compilation, no PublishReadyToRun, no PublishSingleFile
    # (AOT already produces a single native binary).
    env ${shim_env[@]+"${shim_env[@]}"} ./scripts/build/_dotnet-wrapper publish \
      -c Release \
      src/Cli/Cli.fsproj \
      /p:DebugType=None \
      /p:DebugSymbols=false \
      /p:PublishAot=true \
      ${cross_args[@]+"${cross_args[@]}"} \
      ${static_args[@]+"${static_args[@]}"} \
      ${reuse_args[@]+"${reuse_args[@]}"} \
      ${darkc_args[@]+"${darkc_args[@]}"} \
      --self-contained true \
      --runtime "$rt"
  else
    ./scripts/build/_dotnet-wrapper publish \
      -c Release \
      src/Cli/Cli.fsproj \
      /p:DebugType=None \
      /p:DebugSymbols=false \
      /p:PublishSingleFile=true \
      /p:PublishTrimmed=true \
      /p:PublishReadyToRun=true \
      ${reuse_args[@]+"${reuse_args[@]}"} \
      ${darkc_args[@]+"${darkc_args[@]}"} \
      --self-contained true \
      --runtime "$rt"
  fi

  # Where the publish landed. Directory.Build.props computes DarkBuildDir
  # from its own location, but it's overridable, and a caller that overrides
  # it would otherwise watch this move fail on a path that no longer exists.
  local build_dir="${DarkBuildDir:-backend/Build}"
  local publish_dir="$build_dir/out/Cli/Release/net11.0/$rt/publish"

  echo "Moving to $target"

  if [[ $rt == win-* ]]; then
    mv -f "$publish_dir/Cli.exe" "$target.exe"
    if [[ "$GZIP_OUTPUT" == "true" ]]; then
      gzip -f "$target.exe"
    fi
  else
    mv -f "$publish_dir/Cli" "$target"
    if [[ "$GZIP_OUTPUT" == "true" ]]; then
      gzip -f "$target"
    fi
  fi

  # Which mode produced it, beside it. AOT and R2R differ by about 5x in startup and by an
  # unknown amount in allocation, so a number taken against one says nothing about the other --
  # and nothing in the binary's name says which it is. `scripts/perf/_common` reads this and
  # refuses to compare a budget against a binary from the other mode.
  echo "$rt_mode" > "$target.mode"

  # Taken now rather than before the build: the reload may have rewritten
  # package-ref-hashes.txt and build-sqlite.sh may have made the archive.
  if [[ "$REUSE_LIBRARIES" != "true" ]]; then
    build_key "$rt" "$rt_mode" > "$target.key"
  fi
}

# Build for each runtime
for rt in $runtimes; do
  build_for_runtime "$rt"
done

echo ""
echo "Build complete. Output in clis/"
ls -la clis/
