(* Command line of Rana, the reference implementation

     rana [run|check|test] [--max-memory SIZE] [FILE [ARG...] | -e SOURCE [ARG...] | -- ARG...]

   With FILE, only that file is read (its #project is ignored with a warning; N56), and the file's folder is the project folder.
   Without it, the current folder is read as the project folder (reference "Sources to read").
   Everything after FILE (or -e SOURCE, or --) is passed to the program as arguments seen by io.args.
   SIZE has the form 512M or 2G, or none for no limit. It can also be set with the environment variable RANA_MAX_MEMORY,
   which is read only by the subcommands that evaluate and only when --max-memory is not given *)
open Ranuncula

let usage () =
  "usage: "
  ^ "rana [run|check|test] [--max-memory SIZE] [FILE [ARG...] | -e SOURCE [ARG...] | -- ARG...]\n\
    \       rana fmt [--check] [FILE...]\n\
    \       rana repl\n\
    \       rana doc [--prelude] [--with-private] [FILE...]\n\
    \       rana lsp\n\
    \       rana --version"

(* exit codes (reference "Io and input/output", D49): 2 for errors of the check stage, 3 for runtime failures *)
let exit_code_of = function Errors.Runtime -> 3 | _ -> 2

let () =
  Driver.setup_memory ();
  let memory_from_env () = try Driver.memory_from_env () with Errors.Error (_, m, _) -> Tools.cli_error m in
  let args = List.tl (Array.to_list Sys.argv) in
  (* tool commands (outside the reference): fmt, repl, doc, lsp *)
  (match args with
  | [ "--version" ] -> print_endline (Printf.sprintf "rana %s (%s)" Driver.version Driver.language_label); exit 0
  | "fmt" :: r -> Tools.fmt r
  | "repl" :: r -> memory_from_env (); Tools.repl r
  | "doc" :: r -> Tools.doc r
  | "lsp" :: r -> Lsp.main r
  | _ -> ());
  let mode, args =
    match args with
    | "run" :: r -> (Driver.Run, r)
    | "check" :: r -> (Driver.Check, r)
    | "test" :: r -> (Driver.Test, r)
    | r -> (Driver.Run, r)
  in
  (* options for rana itself (written before FILE and -e) *)
  let given = ref false in
  let rec opts = function
    | ("-h" | "--help") :: _ -> print_endline (usage ()); exit 0
    | "--max-memory" :: v :: r -> (
        match Driver.parse_size v with
        | Some n -> Runtime.max_memory := n; given := true; opts r
        | None -> Tools.cli_error (Driver.max_memory_msg "--max-memory" (Errors.safe v)))
    | r -> r
  in
  (* target to run: FILE, -e SOURCE, or the current folder if neither. Everything after it is arguments for the program *)
  let rest = opts args in
  (* RANA_MAX_MEMORY is checked only where the limit applies: subcommands that evaluate (run, test and -e with every
     subcommand; `rana check` of files does not evaluate and uses no limit) and only when --max-memory does not override
     it (N123, N124). The tool commands fmt, lsp and doc ignore it *)
  let evaluates = match rest with "-e" :: _ -> true | _ -> mode <> Driver.Check in
  if evaluates && not !given then memory_from_env ();
  let target, prog_args =
    match rest with
    (* N101: with every subcommand, -e SOURCE is one REPL input *)
    | "-e" :: e :: r -> Prims.program_args := r; if mode = Driver.Test then Tools.test_once e else Tools.eval_once e
    | "--" :: r -> (`Dir, r)
    | [] -> (`Dir, [])
    | f :: _ when String.length f > 0 && f.[0] = '-' && f <> "-" -> Tools.cli_error ~usage:(usage ()) (Msg.p "E0801" "unknown option: %s" f)
    | f :: r when Sys.file_exists f && Sys.is_directory f -> (`Folder f, r)
    | f :: r -> (`File f, r)
  in
  Prims.program_args := prog_args;
  let show_warnings () = List.iter prerr_endline !Driver.warnings in
  let fail k msg pos = show_warnings (); prerr_endline (Errors.render k msg pos); exit (exit_code_of k) in
  match
    let sources =
      match target with
      | `Dir -> Driver.current_dir_sources ()
      | `Folder d -> Extern.base_dir := d; Driver.project_sources d
      | `File f -> (
          (* the project folder is the folder of the given file (the base for #extern paths; reference "Sources to read") *)
          Extern.base_dir := Filename.dirname f;
          match In_channel.with_open_bin f In_channel.input_all with
          | s -> [ (f, s) ]
          | exception Sys_error m -> Tools.cli_error (Msg.p "E0803" "cannot read the file: %s" m))
    in
    if sources = [] then Tools.cli_error ~usage:(usage ()) (Msg.p "E0804" "no .rncl files to load");
    match target with
    | `Dir | `Folder _ -> Driver.run_sources ~mode sources
    (* when a file is given, read only that file and ignore its #project with a warning (N56) *)
    | `File _ -> Driver.run_sources ~mode ~single:true sources
  with
  | out ->
      show_warnings ();
      if not !Driver.io_ran then print_endline out;
      flush stdout;
      (* D57: 3 for a runtime failure while evaluating tests, 1 if a test failed *)
      if mode = Driver.Test && !Driver.test_runtime_failed then exit 3;
      if mode = Driver.Test && !Driver.test_failed then exit 1
  | exception Prims.Exit_code c -> flush stdout; show_warnings (); exit c
  | exception Errors.Error (k, msg, pos) -> flush stdout; fail k msg pos
  | exception (Stack_overflow | Out_of_memory) -> flush stdout; fail Errors.Runtime (Msg.p "R0001" "out of memory") None
