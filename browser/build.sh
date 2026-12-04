#!/bin/sh
# ブラウザ版 (wasm_of_ocaml) を作る。出力先は引数 (既定は _build/browser-dist)。
#   rana.js        ES モジュール。default export が playground との取り決めの関数を持つ
#   rana_web.js    wasm_of_ocaml の読み込み用の JS (rana.js が読む)
#   code-*.wasm    Rana の本体
#   regex.wasm     正規表現の標準の拡張
# 必要なもの: OCaml 4.14、dune、js_of_ocaml、wasm_of_ocaml-compiler (6.5)、zarith、binaryen (wasm-opt など)
set -eu
cd "$(dirname "$0")/.."
OUT=${1:-_build/browser-dist}
V=browser/vendor/zarith_stubs_js

dune build --profile browser browser/rana_web.bc
rm -rf "$OUT"
mkdir -p "$OUT"
wasm_of_ocaml compile --effects=disabled --no-sourcemap -o "$OUT/rana_web.js" \
  "$V/runtime_wasm.js" "$V/runtime.wat" _build/default/browser/rana_web.bc

# wasm を JS と同じ場所に置く (リリースに添付するファイルを平らにする)
mv "$OUT"/rana_web.assets/*.wasm "$OUT"/
rmdir "$OUT/rana_web.assets"

# 読み込み用の JS を2か所書き換える。生成されたものの形が変わったら、ここで止める
#  1. 自分の URL: <script> の currentScript ではなく、rana.js が決める globalThis.__rana_loader_src
#  2. wasm の置き場所: rana_web.assets ではなく、同じ場所
L="$OUT/rana_web.js"
for pat in 'globalThis?.document?.currentScript?.src' '"src":"rana_web.assets"'; do
  n=$(grep -o -F "$pat" "$L" | wc -l)
  if [ "$n" != 1 ]; then echo "build.sh: $L の \"$pat\" が $n 個あります (1 個のはず)" >&2; exit 1; fi
done
sed -i 's|globalThis?\.document?\.currentScript?\.src|globalThis.__rana_loader_src|; s|"src":"rana_web\.assets"|"src":"."|' "$L"

cp browser/rana.js "$OUT/rana.js"
cp stdext/regex.wasm "$OUT/regex.wasm"
ls -l "$OUT"
