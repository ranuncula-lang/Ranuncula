(* turn OCaml Unix signal numbers into OS numbers (sys_stubs.c) *)
external os_signal_number : int -> int = "rana_os_signal_number"

(* Environment-dependent parts of I/O: native build (Unix) *)

type error = Not_found | Denied | Other of string

external monotonic_ns : unit -> int64 = "rana_monotonic_ns"

let now_ms () = Unix.gettimeofday () *. 1000.0

let random_bytes n = try Some (In_channel.with_open_bin "/dev/urandom" (fun ic -> really_input_string ic n)) with _ -> None

let getenv = Sys.getenv_opt
let environment () = Array.to_list (Unix.environment ())

let unix_error path = function
  | Unix.ENOENT | Unix.ENOTDIR -> Not_found
  | Unix.EACCES | Unix.EPERM | Unix.EROFS -> Denied
  | e -> Other (path ^ ": " ^ Unix.error_message e)

let list_dir path =
  if Sys.file_exists path && not (Sys.is_directory path) then Error (Other (path ^ (": not a folder")))
  else
    match Sys.readdir path with
    | a -> Ok (Array.to_list a)
    | exception Sys_error _ -> (
        match Unix.opendir path with
        | d -> Unix.closedir d; Error (Other (path ^ (": cannot read")))
        | exception Unix.Unix_error (e, _, _) -> Error (unix_error path e))

let read_file path =
  match In_channel.with_open_bin path In_channel.input_all with
  | s -> Ok s
  | exception Sys_error _ -> (
      match Unix.close (Unix.openfile path [ Unix.O_RDONLY ] 0) with
      | () -> Error (Other (path ^ (": cannot read")))
      | exception Unix.Unix_error (e, _, _) -> Error (unix_error path e))

let write_file path content =
  match Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 with
  | fd ->
      Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
          let b = Bytes.unsafe_of_string content in
          let rec go o = if o < Bytes.length b then go (o + Unix.write fd b o (Bytes.length b - o)) in
          go 0);
      Ok ()
  | exception Unix.Unix_error (e, _, _) -> Error (unix_error path e)

let exists = Sys.file_exists
let stat_kind path = match Unix.stat path with s -> Some s.Unix.st_kind | exception Unix.Unix_error _ -> None
let is_dir path = stat_kind path = Some Unix.S_DIR
let is_file path = stat_kind path = Some Unix.S_REG
let is_link path = match Unix.lstat path with s -> s.Unix.st_kind = Unix.S_LNK | exception Unix.Unix_error _ -> false
let current_dir () = Sys.getcwd ()
let real_path path = match Unix.realpath path with p -> Ok p | exception Unix.Unix_error (e, _, _) -> Error (unix_error path e)

let remove_file path =
  if Sys.file_exists path && Sys.is_directory path then Error (Other (path ^ (": is a folder (io.remove-file only removes files)")))
  else match Unix.unlink path with () -> Ok () | exception Unix.Unix_error (e, _, _) -> Error (unix_error path e)

let make_dir path =
  match Unix.mkdir path 0o755 with
  | () -> Ok ()
  | exception Unix.Unix_error (Unix.EEXIST, _, _) ->
      if Sys.is_directory path then Ok () else Error (Other (path ^ (": a file with the same name exists")))
  | exception Unix.Unix_error (e, _, _) -> Error (unix_error path e)

(* input and output go through temporary files *)
let run_program prog args input =
  let tin = Filename.temp_file "rana" ".in" and tout = Filename.temp_file "rana" ".out" and terr = Filename.temp_file "rana" ".err" in
  Out_channel.with_open_bin tin (fun oc -> output_string oc input);
  let cleanup () = List.iter (fun f -> try Sys.remove f with _ -> ()) [ tin; tout; terr ] in
  Fun.protect ~finally:cleanup (fun () ->
      let fi = Unix.openfile tin [ Unix.O_RDONLY ] 0 in
      let fo = Unix.openfile tout [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
      let fe = Unix.openfile terr [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
      flush stdout;
      let started = try Ok (Unix.create_process prog (Array.of_list (prog :: args)) fi fo fe) with Unix.Unix_error (e, _, _) -> Error e in
      List.iter Unix.close [ fi; fo; fe ];
      match started with
      | Error e -> Error (unix_error prog e)
      | Ok pid ->
          let _, st = Unix.waitpid [] pid in
          (* when ended by a signal, 128 plus the signal number (OS number) (0.26, D-2) *)
          let code = match st with Unix.WEXITED c -> c | Unix.WSIGNALED s | Unix.WSTOPPED s -> 128 + os_signal_number s in
          let rd f = In_channel.with_open_bin f In_channel.input_all in
          Ok (code, rd tout, rd terr))

let read_module path = match In_channel.with_open_bin path In_channel.input_all with s -> Ok s | exception Sys_error e -> Error e

let stdext_regex () = Stdext_regex.data

let heap_kb () = Some ((Gc.quick_stat ()).Gc.heap_words / 1024 * (Sys.word_size / 8))
let provide _ _ = ()
let over_limit_checks = 1

let glob_supported = true
