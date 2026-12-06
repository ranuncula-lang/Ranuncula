(* wasm の拡張のモジュールを読み込んで関数を呼ぶ: ブラウザ版 (JS の WebAssembly API)

   同期の WebAssembly.Module と WebAssembly.Instance を使う (Worker の中では大きさの制限がない)。
   import を持つモジュール (WASI など) は読み込みの段階でエラーにする。
   import を持たないモジュールは、ネイティブ版と同じく呼ぶたびにインスタンスを作り直し、
   _initialize があれば呼ぶ (仕様「拡張」)。
   位置と長さの計算は、31 ビットの int を避けて JS の側で行う。 *)
open Js_of_ocaml

(* shared: Io で宣言した関数が使い続けるインスタンスを入れておく JS のオブジェクト ({ inst: null }) *)
type t = { modl : Js.Unsafe.any; shared : Js.Unsafe.any; imports : (string * string) list; exports : string list }
type outcome = Done of string | Trap of string | Exit of int

let u8_of_string s = Typed_array.Bytes.to_uint8Array (Bytes.unsafe_of_string s)
let string_of_u8 a = Typed_array.String.of_uint8Array a

(* [0, Module, imports, exports] か [1, 説明] を返す *)
let js_load : Js.Unsafe.any =
  Js.Unsafe.js_expr
    {|(function (bytes) {
  try {
    const m = new WebAssembly.Module(bytes);
    const imports = WebAssembly.Module.imports(m).map((d) => [d.module, d.name]);
    const exports = WebAssembly.Module.exports(m).filter((d) => d.kind === "function").map((d) => d.name);
    return [0, m, imports, exports];
  } catch (e) {
    return [1, String((e && e.message) || e)];
  }
})|}

(* [0, 結果のバイト列] か [1, 説明] を返す *)
let js_call : Js.Unsafe.any =
  Js.Unsafe.js_expr
    {|(function (m, fname, args, io, shared) {
  try {
    // Io で宣言した関数はインスタンスを使い続け、Io なしの関数は呼ぶたびに新しく作る (0.26、C-2)
    let ex;
    if (io && shared.inst) ex = shared.inst;
    else {
      ex = new WebAssembly.Instance(m, {}).exports;
      if (typeof ex._initialize === "function") ex._initialize();
      if (io) shared.inst = ex;
    }
    const p = ex.alloc(args.length) >>> 0;
    new Uint8Array(ex.memory.buffer).set(args, p);
    const r = ex[fname](p, args.length) >>> 0;
    const buf = ex.memory.buffer;
    if (r + 8 > buf.byteLength) return [1, "the result location is outside the memory"];
    const dv = new DataView(buf);
    const pos = dv.getUint32(r, true), len = dv.getUint32(r + 4, true);
    if (pos + len > buf.byteLength) return [1, "the result bytes are outside the memory"];
    const out = new Uint8Array(buf, pos, len).slice();
    // dealloc を公開していれば、引数と結果の場所を返す (0.26、D-3)
    if (typeof ex.dealloc === "function") { ex.dealloc(p, args.length); ex.dealloc(pos, len); }
    return [0, out];
  } catch (e) {
    return [1, String((e && e.message) || e)];
  }
})|}

let load bytes =
  let r = Js.Unsafe.fun_call js_load [| Js.Unsafe.inject (u8_of_string bytes) |] in
  if Js.float_of_number (Js.Unsafe.get r 0) = 1.0 then Error (Js.to_string (Js.Unsafe.get r 1))
  else
    let strs a = Array.to_list (Js.to_array a) in
    let imports = List.map (fun p -> (Js.to_string (Js.Unsafe.get p 0), Js.to_string (Js.Unsafe.get p 1))) (strs (Js.Unsafe.get r 2)) in
    let exports = List.map Js.to_string (strs (Js.Unsafe.get r 3)) in
    match imports with
    | (mn, n) :: _ -> Error (Printf.sprintf "the browser version cannot use modules with imports such as WASI (import: %s.%s)" mn n)
    | [] -> Ok { modl = Js.Unsafe.get r 1; shared = Js.Unsafe.obj [| ("inst", Js.Unsafe.inject Js.null) |]; imports; exports }

let imports m = m.imports
let exports m = m.exports

let call m ~io fname args =
  let r = Js.Unsafe.fun_call js_call [| m.modl; Js.Unsafe.inject (Js.string fname); Js.Unsafe.inject (u8_of_string args); Js.Unsafe.inject (Js.bool io); m.shared |] in
  if Js.float_of_number (Js.Unsafe.get r 0) = 1.0 then Trap (Js.to_string (Js.Unsafe.get r 1)) else Done (string_of_u8 (Js.Unsafe.get r 1))

let set_wasi _ ~args:_ ~env:_ = ()

type abi = Abi of int | Abi_missing | Abi_trap of string

(* [0, 版]、[1] (公開していない)、[2, 説明] を返す。版を読むためだけのインスタンスを作る (_initialize は呼ばない) *)
let js_abi : Js.Unsafe.any =
  Js.Unsafe.js_expr
    {|(function (m) {
  try {
    const ex = new WebAssembly.Instance(m, {}).exports;
    const f = ex.ranuncula_abi_version;
    if (typeof f !== "function" || f.length !== 0) return [1];
    const v = f();
    if (typeof v !== "number") return [1];
    return [0, v];
  } catch (e) {
    return [2, String((e && e.message) || e)];
  }
})|}

let abi_version m =
  let r = Js.Unsafe.fun_call js_abi [| m.modl |] in
  match int_of_float (Js.float_of_number (Js.Unsafe.get r 0)) with
  | 0 -> Abi (int_of_float (Js.float_of_number (Js.Unsafe.get r 1)))
  | 1 -> Abi_missing
  | _ -> Abi_trap (Js.to_string (Js.Unsafe.get r 1))
