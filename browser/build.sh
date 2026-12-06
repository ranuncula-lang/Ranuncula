#!/bin/sh
# Build the browser version (wasm_of_ocaml). The output folder is the argument (default _build/browser-dist).
#   rana.js        ES module. Its default export has the functions of the contract with the playground
#   rana_web.js    loader JS of wasm_of_ocaml (read by rana.js)
#   code-*.wasm    the body of Rana
#   regex.wasm     the standard regular expression extension
# Requirements: OCaml 4.14, dune, js_of_ocaml, wasm_of_ocaml-compiler (6.5), zarith, binaryen (wasm-opt etc.)
set -eu
cd "$(dirname "$0")/.."
OUT=${1:-_build/browser-dist}
V=browser/vendor/zarith_stubs_js

dune build --profile browser browser/rana_web.bc
rm -rf "$OUT"
mkdir -p "$OUT"
wasm_of_ocaml compile --effects=disabled --no-sourcemap -o "$OUT/rana_web.js" \
  "$V/runtime_wasm.js" "$V/runtime.wat" _build/default/browser/rana_web.bc

# put the wasm next to the JS (flatten the files attached to releases)
mv "$OUT"/rana_web.assets/*.wasm "$OUT"/
rmdir "$OUT/rana_web.assets"

# Rewrite two places in the loader JS. Stop here if the generated code changes shape
#  1. its own URL: globalThis.__rana_loader_src decided by rana.js, instead of the <script> currentScript
#  2. where the wasm is: the same place, instead of rana_web.assets
L="$OUT/rana_web.js"
for pat in 'globalThis?.document?.currentScript?.src' '"src":"rana_web.assets"'; do
  n=$(grep -o -F "$pat" "$L" | wc -l)
  if [ "$n" != 1 ]; then echo "build.sh: $L has $n occurrences of \"$pat\" (expected 1)" >&2; exit 1; fi
done
sed -i 's|globalThis?\.document?\.currentScript?\.src|globalThis.__rana_loader_src|; s|"src":"rana_web\.assets"|"src":"."|' "$L"

cp browser/rana.js "$OUT/rana.js"
cp stdext/regex.wasm "$OUT/regex.wasm"
ls -l "$OUT"
