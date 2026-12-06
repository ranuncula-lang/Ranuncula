(* Load wasm modules and call functions: native build (a thin wrapper over wasmhost) *)

external load_raw : string -> (nativeint, string) result = "rana_wasm_load"
external imports_raw : nativeint -> string = "rana_wasm_imports"
external exports_raw : nativeint -> string = "rana_wasm_exports"
external set_wasi_raw : nativeint -> string -> string -> unit = "rana_wasm_set_wasi"
external abi_raw : nativeint -> int * int * string = "rana_wasm_abi_version"
external call_raw : nativeint -> string -> string -> bool -> int * string = "rana_wasm_call"

type t = { handle : nativeint; imports : (string * string) list; exports : string list }

let lines s = if s = "" then [] else String.split_on_char '\n' s

let load bytes =
  match load_raw bytes with
  | Error e -> Error e
  | Ok h ->
      let imports =
        List.map (fun l -> match String.index_opt l '\t' with Some k -> (String.sub l 0 k, String.sub l (k + 1) (String.length l - k - 1)) | None -> (l, "")) (lines (imports_raw h))
      in
      Ok { handle = h; imports; exports = lines (exports_raw h) }

let imports m = m.imports
let exports m = m.exports

type outcome = Done of string | Trap of string | Exit of int

let call m ~io fname args =
  match call_raw m.handle fname args io with
  | 0, s -> Done s
  | 2, s -> Exit (int_of_string s)
  | _, s -> Trap s

(* arguments (including argv[0]) and environment variables ("name=value") passed to WASI. Call before the first call *)
let set_wasi m ~args ~env = set_wasi_raw m.handle (String.concat "\000" args) (String.concat "\000" env)

type abi = Abi of int | Abi_missing | Abi_trap of string

let abi_version m = match abi_raw m.handle with 0, v, _ -> Abi v | 1, _, _ -> Abi_missing | _, _, e -> Abi_trap e
