# zarith_stubs_js (the part used by wasm_of_ocaml)

The browser version's arbitrary-precision integers (zarith's `Z`): zarith primitives for wasm_of_ocaml,
written on top of JS BigInt.

- Upstream: https://github.com/ocaml-wasm/zarith_stubs_js (branch `wasm-latest`)
- Pinned commit: `8899ff37667e57910f8db3f26b2de223389eb7a0` (2025-05-09)
- Imported files: `runtime.wat`, `runtime_wasm.js`, `LICENSE.md` (MIT)
- Change: `wasm_z_cdiv` and `wasm_z_fdiv` in `runtime_wasm.js` were rewritten with BigInt only (0.23.0. Upstream requires
  `ml_z_div` and `ml_z_add`, which do not exist in JS, so using `Z.cdiv` or `Z.fdiv` fails to link in wasm_of_ocaml with `missing dependency`)

Of the zarith 1.14 primitives, the 6 primitives `fits_*_unsigned` and `to_{int32,int64,nativeint}_unsigned` are missing.
Rana does not use them (`src/xoshiro.ml` uses the signed conversions).

To update, replace the three files with those from another commit of the same repository, and update the commit in this file.

```bash
git -C zarith_stubs_js show <commit>:runtime.wat > runtime.wat
```
