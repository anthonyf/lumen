#!/bin/sh
# Check that the XO-Lisp compiler, compiled by Clysm to WebAssembly, makes
# the same ROMs of the example programs as it does in SBCL, and finds the
# same things wrong with some texts, in the same places. From anywhere:
#
#     CLYSM=/path/to/clysm chip8/tools/check-clysm.sh
#
# CLYSM is a checkout of https://github.com/cxxxr/clysm (default: ../clysm).
set -e
cd "$(dirname "$0")/../.."
CLYSM=${CLYSM:-../clysm}
if [ ! -x "$CLYSM/bin/clysm" ]; then
  echo "No Clysm at $CLYSM. Set CLYSM to your checkout of it." >&2
  exit 1
fi
work=build/check-clysm
mkdir -p "$work"
form="(xo-lisp/digest:digest-examples"
for example in chip8/examples/*.lisp; do
  form="$form \"$PWD/$example\""
done
form="$form)"
sbcl --noinform --non-interactive --load setup.lisp \
  --eval '(asdf:load-system "chip8/lisp")' \
  --load chip8/tools/examples-digest.lisp --eval "$form" \
  --eval '(xo-lisp/digest:digest-problems)' \
  | grep '^digest ' > "$work/sbcl.txt"
# See tools/build-web.sh for why these are set.
export CLYSM_SYSTEM_FASLS=0
export XDG_CACHE_HOME="$PWD/build/cache/chip8"
command -v flock > /dev/null 2>&1 || export CLYSM_SLOTS_HELD=compile
"$CLYSM/bin/clysm" build --asd "$PWD/lumen.asd" --asd "$PWD/chip8/chip8.asd" \
  --system chip8/lisp --eval "$form" --eval '(xo-lisp/digest:digest-problems)' \
  -o "$PWD/$work/compiler.wasm" \
  "$PWD/chip8/tools/examples-digest.lisp" > "$work/build.txt" 2>&1 \
  || { cat "$work/build.txt" >&2; exit 1; }
"$CLYSM/bin/clysm" exec "$PWD/$work/compiler.wasm" | grep '^digest ' > "$work/clysm.txt"
if [ ! -s "$work/sbcl.txt" ]; then
  echo "SBCL compiled nothing." >&2
  exit 1
fi
if grep -q ' stopped: ' "$work/sbcl.txt"; then
  echo "An example doesn't compile:" >&2
  grep ' stopped: ' "$work/sbcl.txt" >&2
  exit 1
fi
if ! diff "$work/sbcl.txt" "$work/clysm.txt"; then
  echo "The compiler in Clysm and in SBCL differ, as above (< SBCL, > Clysm)." >&2
  exit 1
fi
echo "The same in Clysm as in SBCL: $(wc -l < "$work/sbcl.txt" | tr -d ' ') lines."
