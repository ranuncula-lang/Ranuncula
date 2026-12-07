(** Environment-dependent parts of I/O (reference "Io and input/output").
    Standard input/output is replaced through Prims' out_fn etc., so it is not here. *)

type error =
  | Not_found  (** file-not-found *)
  | Denied  (** permission-denied *)
  | Other of string  (** io-error (description) *)

(** milliseconds since 1970-01-01 (io.now) *)
val now_ms : unit -> float

(** monotonic clock (nanoseconds; io.monotonic) *)
val monotonic_ns : unit -> int64

(** random bytes from the OS (io.seed). None if unavailable *)
val random_bytes : int -> string option

(** environment variables (io.env) and their list ("name=value") *)
val getenv : string -> string option
val environment : unit -> string list

(** files and folders. Names from list_dir are not sorted *)
val read_file : string -> (string, error) result
val write_file : string -> string -> (unit, error) result
val list_dir : string -> (string list, error) result
val exists : string -> bool

(** whether the path is a regular file / a folder (D51, N57). Symbolic links are followed. false if nothing is at the path.
    Devices, named pipes and the like are neither *)
val is_file : string -> bool
val is_dir : string -> bool

(** whether it is a symbolic link (not followed; so that ** of io.glob does not enter linked folders) *)
val is_link : string -> bool

(** absolute path of the folder the implementation was started in (io.current-dir). "/" in the browser build *)
val current_dir : unit -> string

(* whether io.glob is available (false in the browser build, which has no file system; io.glob returns err (io-error ...)) *)
val glob_supported : bool

(** absolute path with symbolic links followed and . and .. removed (io.real-path) *)
val real_path : string -> (string, error) result

(** remove one file (not folders). Create one folder (intermediate folders are not created; succeeds if a folder of that name exists) *)
val remove_file : string -> (unit, error) result
val make_dir : string -> (unit, error) result

(** start another program and wait for it to finish (io.run). Exit code, standard output, standard error *)
val run_program : string -> string list -> string -> (int * string * string, error) result

(** read the module file of #extern (bytes) *)
val read_module : string -> (string, string) result

(** bytes of the module of the standard extension regex *)
val stdext_regex : unit -> string

(** memory in use (KB). None if it cannot be measured *)
val heap_kb : unit -> int option

(** Provide bytes for a name instead of a file. Used in the browser build for #extern modules
    (read_module) and the standard extension regex ("#stdext/regex"). Does nothing natively *)
val provide : string -> string -> unit

(** how many consecutive times memory in use may exceed the limit before "out of memory".
    1 natively. The browser build's heap_kb includes garbage not yet collected, so
    to wait for collection it fails only when exceeded several times in a row *)
val over_limit_checks : int
