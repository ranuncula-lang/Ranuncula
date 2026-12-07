(** Load wasm extension modules and call functions (reference "Extensions").
    Natively runs on wasmtime; in the browser build on the JS WebAssembly API. *)

type t

(** load module bytes. In the browser build, modules with imports are rejected here *)
val load : string -> (t, string) result

(** list of imports (module name, name) *)
val imports : t -> (string * string) list

(** names of exported functions *)
val exports : t -> string list

type outcome = Done of string | Trap of string | Exit of int

(** Call a function. Arguments and result are bytes in the form of reference "Passing format". io marks a call of a function declared with Io (0.26, C-2):
    functions declared with Io keep using one instance per module; functions without Io use a new instance on every call *)
val call : t -> io:bool -> string -> string -> outcome

type abi = Abi of int | Abi_missing | Abi_trap of string

(** version of the passing format (the result of ranuncula_abi_version : () -> i32; D55).
    Abi_missing if the function is not exported or its type is not () -> i32. Called on an instance used only to read the version *)
val abi_version : t -> abi

(** arguments (including argv[0]) and environment variables ("name=value") passed to WASI. Call before the first call *)
val set_wasi : t -> args:string list -> env:string list -> unit
