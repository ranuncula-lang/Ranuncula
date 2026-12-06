#!/bin/sh
# ブラウザ版の試験を Node.js (22 以降) で動かす。先に browser/build.sh を実行しておく。
#   1. tests/cases (rana.js の run、check、test を通す。browser/test/run_tests.mjs)
#   2. 乱数の参照値 (tests/random_test.ml) と書記素の分割 (tests/grapheme_test.ml) を wasm にして動かす
#   3. 大きな入力 (browser/test/large.mjs。入力の大きさに比例してスタックを使わないこと)
#   (ほかに tokenize、終了コード、診断の取り決め (番号と言語。0.27、D65))
#   4. 付録のサンプル (examples/sample) が 245 を出すこと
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
