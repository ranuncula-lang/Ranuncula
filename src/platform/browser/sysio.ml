(* Environment-dependent parts of I/O: browser build (the contract with the playground)

   - io.now is Date.now, io.monotonic is performance.now, io.seed is crypto.getRandomValues
   - files, folders and starting other programs are unavailable (err (io-error ...)). io.exists?, io.file? and io.dir? are false, io.env is none *)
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

(* JS heap usage: Node uses process.memoryUsage().heapUsed, Chrome performance.memory.usedJSHeapSize.
   Cannot be measured where neither exists *)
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

(* one check every 65536 evaluation steps. Fails after exceeding 8 times in a row *)
let over_limit_checks = 8

let glob_supported = false
