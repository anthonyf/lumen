#!/bin/sh
# Build the browser examples into build/web/.
# CLYSM is a checkout of https://github.com/cxxxr/clysm (default: ../clysm).
set -e
cd "$(dirname "$0")/.."
CLYSM=${CLYSM:-../clysm}
if [ ! -x "$CLYSM/bin/clysm" ]; then
  echo "No Clysm at $CLYSM. Set CLYSM to your checkout of it." >&2
  exit 1
fi
out=build/web
mkdir -p "$out/host/web"
# Clysm's one-file-per-system cache can fail with "package LUMEN/WEB not found"
# when nothing has changed since the last build. Compile file by file instead.
export CLYSM_SYSTEM_FASLS=0
"$CLYSM/bin/clysm" build --asd "$PWD/lumen.asd" --system lumen/web-examples \
  --shake --eval '(lumen/examples::main)' -o "$PWD/$out/lumen.wasm"
cp "$CLYSM/host/common.mjs" "$CLYSM/host/jsffi.mjs" "$out/host/"
cp "$CLYSM/host/web/clysm.mjs" "$out/host/web/"
cp web/index.html "$out/"
echo "Built $out. Try: python3 -m http.server -d $out"
