#!/bin/sh
# Build the browser emulator into a directory (default: build/web/chip8).
# A relative directory is taken from lumen's directory.
# CLYSM is a checkout of https://github.com/cxxxr/clysm (default: ../clysm).
set -e
cd "$(dirname "$0")/.."
CLYSM=${CLYSM:-../clysm}
if [ ! -x "$CLYSM/bin/clysm" ]; then
  echo "No Clysm at $CLYSM. Set CLYSM to your checkout of it." >&2
  exit 1
fi
out=${1:-build/web/chip8}
mkdir -p "$out/host/web" "$out/roms"
out=$(cd "$out" && pwd)                 # Clysm needs the whole path
# See tools/build-web.sh for why these are set.
export CLYSM_SYSTEM_FASLS=0
export XDG_CACHE_HOME="$PWD/build/cache/chip8"
# Without flock (macOS), Clysm's launcher waits for a build slot by starting
# itself again, for ever. Saying that we hold the slot skips the wait.
command -v flock > /dev/null 2>&1 || export CLYSM_SLOTS_HELD=compile
"$CLYSM/bin/clysm" build --asd "$PWD/lumen.asd" --asd "$PWD/chip8/chip8.asd" \
  --system chip8/web --shake --eval '(chip8/web:main)' -o "$out/chip8.wasm"
# The same with the XO-Lisp compiler, for the page that has a program
# written in it. It is a module of its own, so that a page that only plays
# has no compiler to fetch.
"$CLYSM/bin/clysm" build --asd "$PWD/lumen.asd" --asd "$PWD/chip8/chip8.asd" \
  --system chip8/web-editor --shake --eval '(chip8/web-editor:main)' \
  -o "$out/editor.wasm"
cp "$CLYSM/host/common.mjs" "$CLYSM/host/jsffi.mjs" "$out/host/"
cp "$CLYSM/host/web/clysm.mjs" "$out/host/web/"
cp chip8/web/index.html chip8/web/play.html chip8/web/edit.html \
   chip8/web/xo-lisp-mode.js "$out/"
# The page's editor, which is someone else's: see its README.
mkdir -p "$out/vendor/codemirror"
cp chip8/web/vendor/codemirror/*.js chip8/web/vendor/codemirror/*.css \
   chip8/web/vendor/codemirror/LICENSE "$out/vendor/codemirror/"
# The example programs, for the page to show as they are written.
mkdir -p "$out/examples"
cp chip8/examples/*.lisp "$out/examples/"
mkdir -p "$out/shots"
cp chip8/web/shots/*.png "$out/shots/"
cp chip8/roms/*.ch8 "$out/roms/"
mkdir -p "$out/roms/xo-chip"
cp chip8/roms/xo-chip/*.ch8 chip8/roms/xo-chip/programs.json "$out/roms/xo-chip/"
echo "Built $out."
