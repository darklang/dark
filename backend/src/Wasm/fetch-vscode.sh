#!/usr/bin/env bash
# Put VS Code's web build beside the published site, for code.html. From the repo root, after
# build.sh (which wipes the site). The build is pinned by commit and checked by its sha256; the
# download is cached in rundir/vscode-web/.
set -euo pipefail

COMMIT=b0a88f1ae0e77a6c2f8c67a67ff4f514ab307a97 # 1.151.0
SHA256=d9a99f63e952da40eacd88f34f0ed98edf18a56931924fceed2d341ce72602c2
URL="https://vscode.download.prss.microsoft.com/dbazure/download/stable/$COMMIT/vscode-web.tar.gz"

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../../.." && pwd)"
cd "$ROOT"
CACHE="rundir/vscode-web/$COMMIT.tar.gz"
SITE="rundir/wasm-repl/wwwroot"
[[ -d "$SITE" ]] || { echo "no $SITE; run backend/src/Wasm/build.sh first" >&2; exit 1; }

if [[ ! -f "$CACHE" ]]; then
  mkdir -p "$(dirname "$CACHE")"
  curl -fsSL -o "$CACHE.part" "$URL"
  mv "$CACHE.part" "$CACHE"
fi
echo "$SHA256  $CACHE" | sha256sum -c --quiet

rm -rf "$SITE/vscode"
mkdir -p "$SITE/vscode"
tar xzf "$CACHE" -C "$SITE/vscode" --strip-components=1
# The browser extension is the desktop one (vscode-extension/), run from its browser build.
(cd vscode-extension && npm ci --no-audit --no-fund --loglevel=error > /dev/null && npm run --silent build > /dev/null)
rm -rf "$SITE/extension"
mkdir -p "$SITE/extension/out"
cp -R vscode-extension/{package.json,language-configuration.json,syntaxes,themes,static} "$SITE/extension/"
cp vscode-extension/out/browser.js "$SITE/extension/out/"

echo "VS Code for the Web is in $SITE/vscode ($(du -sh "$SITE/vscode" | cut -f1)); open code.html"
