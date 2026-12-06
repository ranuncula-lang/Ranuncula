# zarith_stubs_js (wasm_of_ocaml 用の部分)

ブラウザ版の多倍長整数 (zarith の `Z`) の実装。wasm_of_ocaml のための、JS の BigInt の上に書いた
zarith のプリミティブです。

- 取り込み元: https://github.com/ocaml-wasm/zarith_stubs_js (ブランチ `wasm-latest`)
- 固定したコミット: `8899ff37667e57910f8db3f26b2de223389eb7a0` (2025-05-09)
- 取り込んだファイル: `runtime.wat`、`runtime_wasm.js`、`LICENSE.md` (MIT)
- 変更: `runtime_wasm.js` の `wasm_z_cdiv` と `wasm_z_fdiv` を BigInt だけで書き直した (0.23.0。取り込み元は JS にない
  `ml_z_div` と `ml_z_add` を要求していて、`Z.cdiv` と `Z.fdiv` を使うと wasm_of_ocaml のリンクで `missing dependency` になる)

zarith 1.14 のプリミティブのうち、`fits_*_unsigned` と `to_{int32,int64,nativeint}_unsigned` の 6 個はありません。
Rana はこれらを使いません (`src/xoshiro.ml` は符号付きの変換で書いています)。

更新するときは、同じリポジトリの別のコミットから3つのファイルを置き換え、このファイルのコミットを書き換えます。

```bash
git -C zarith_stubs_js show <コミット>:runtime.wat > runtime.wat
```
