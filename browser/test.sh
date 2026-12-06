#!/bin/sh
# Run the browser build's tests on Node.js (22 or later). Run browser/build.sh first.
#   1. tests/cases (through run, check and test of rana.js; browser/test/run_tests.mjs)
#   2. random reference values (tests/random_test.ml) and grapheme splitting (tests/grapheme_test.ml) compiled to wasm
#   3. large inputs (browser/test/large.mjs; stack use must not grow with input size)
#   (also tokenize, exit codes, and the diagnostics contract (codes and language; 0.27, D65))
#   4. the appendix sample (examples/sample) prints 245
set -eu
cd "$(dirname "$0")/.."
DIST=${1:-_build/browser-dist}
V=browser/vendor/zarith_stubs_js
T=_build/browser-test

node browser/test/run_tests.mjs "$DIST" tests/cases
node browser/test/large.mjs "$DIST"
node browser/test/tokenize.mjs "$DIST"
node browser/test/exit_codes.mjs "$DIST"
node browser/test/diagnostics.mjs "$DIST"

dune build --profile browser browser/test/random_test_web.bc browser/test/grapheme_test_web.bc
rm -rf "$T"
mkdir -p "$T"
for t in random_test_web grapheme_test_web; do
  wasm_of_ocaml compile --effects=disabled --no-sourcemap -o "$T/$t.js" "$V/runtime_wasm.js" "$V/runtime.wat" "_build/default/browser/test/$t.bc"
done
node "$T/random_test_web.js"
(cd tests && node "../$T/grapheme_test_web.js")

node browser/test/sample.mjs "$DIST" examples/sample
