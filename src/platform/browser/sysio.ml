(* 入出力のうち環境に依存するもの: ブラウザ版 (playground との取り決め)

   - io.now は Date.now、io.monotonic は performance.now、io.seed は crypto.getRandomValues
   - ファイル、フォルダ、別のプログラムの起動は使えない (err (io-error ...))。io.exists?・io.file?・io.dir? は false、io.env は none *)
open Js_of_ocaml

type error = Not_found | Denied | Other of string

let now_ms () = Js.float_of_number (Js.Unsafe.fun_call (Js.Unsafe.js_expr "(function () { return Date.now(); })") [||])

let monotonic_ns () =
  let ms = Js.float_of_number (Js.Unsafe.fun_call (Js.Unsafe.js_expr "(function () { return performance.now(); })") [||]) in
  Int64.of_float (ms *. 1e6)

let random_bytes n =
  let r =
    Js.Unsafe.fun_call
      (Js.Unsafe.js_expr
         "(function (n) { const c = globalThis.crypto; if (!c || !c.getRandomValues) return null; return c.getRandomValues(new Uint8Array(n)); })")
      [| Js.Unsafe.inject n |]
  in
  Js.Opt.to_option (Js.Opt.map r Typed_array.String.of_uint8Array)

let getenv _ = None
let environment () = []
let unsupported what = Error (Other (what ^ (": not available in the browser version")))
let read_file path = unsupported path
let write_file path _ = unsupported path
let list_dir path = unsupported path
let exists _ = false
let is_file _ = false
let is_dir _ = false
let real_path path = unsupported path
let is_link _ = false
let current_dir () = "/"
let remove_file path = unsupported path
let make_dir path = unsupported path
let run_program prog _ _ = unsupported prog

let provided : (string, string) Hashtbl.t = Hashtbl.create 4
let provide name bytes = Hashtbl.replace provided name bytes

let read_module path = match Hashtbl.find_opt provided path with Some b -> Ok b | None -> Error (path ^ (": the browser version cannot read files"))

let stdext_regex () =
  match Hashtbl.find_opt provided "#stdext/regex" with Some b -> b | None -> failwith "the standard extension regex (regex.wasm) is not loaded"

(* JS のヒープの使用量: Node は process.memoryUsage().heapUsed、Chrome は performance.memory.usedJSHeapSize。
   どちらもない環境では測れない *)
let heap_kb () =
  let kb =
    Js.float_of_number @@ Js.Unsafe.fun_call
      (Js.Unsafe.js_expr
         {|(function () {
  const p = globalThis.process;
  if (p && p.memoryUsage) return Math.floor(p.memoryUsage().heapUsed / 1024);
  const m = globalThis.performance && globalThis.performance.memory;
  if (m && m.usedJSHeapSize) return Math.floor(m.usedJSHeapSize / 1024);
  return -1;
})|})
      [||]
  in
  if kb < 0.0 then None else Some (if kb > float_of_int max_int then max_int else int_of_float kb)

(* 1 回の確かめは評価の 65536 歩ごと。8 回続けて超えたら失敗にする *)
let over_limit_checks = 8

let glob_supported = false
