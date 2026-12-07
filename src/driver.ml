(* take sources, type check and run them, and return the result string *)

type mode = Run | Check | Test

(* whether a test failed in Test mode *)
let test_failed = ref false

(* whether a runtime failure happened while evaluating tests in Test mode (D57: exit code 3) *)
let test_runtime_failed = ref false

(* warnings from the last run_source (formatted for display, in order), with position and text *)
let warnings : string list ref = ref []
let warning_list : (Errors.pos * Msg.t) list ref = ref []

(* results of the last Test: name, success, failure description (used by the browser build) *)
let test_results : (string * bool * string) list ref = ref []

(* Spec "Running tests": evaluate, in written order, every user-written top-level definition whose type is the prelude's Test.
   Constructors defined automatically by #sum are excluded. The last expression is not evaluated *)
let run_tests codes =
  Runtime.load_globals codes;
  let test_decl =
    match !Checker.prelude_tenv with
    | Some tenv -> (match Checker.SMap.find_opt "Test" tenv with Some (Types.D d) -> Some d | _ -> None)
    | None -> None
  in
  let is_test (s : Checker.scheme) =
    s.cons = []
    && match (Types.prune s.sty, test_decl) with Types.TCon (d, []), Some td -> d == td | _ -> false
  in
  let tests = List.filter (fun (_, _, s, gen) -> (not gen) && is_test s) (List.rev !Checker.user_defs) in
  test_failed := false;
  test_runtime_failed := false;
  let results =
    List.map
      (fun (name, slot, _, _) ->
        match test_decl with
        | None -> (name, false, ("the Test type is missing"))
        | Some td -> (
            match Printer.select !Runtime.globals.(slot) td with
            | 0, _ -> (name, true, "")
            | _, [ reason ] ->
                let r = match Runtime.force reason with Runtime.VText s -> s | _ -> "?" in
                (name, false, r)
            | _ -> (name, false, "")
            | exception Errors.Error (k, msg, pos) -> test_runtime_failed := true; (name, false, Errors.render k msg pos)
            | exception (Stack_overflow | Out_of_memory) -> test_runtime_failed := true; (name, false, Errors.render Errors.Runtime (Msg.p "R0001" "out of memory") None)))
      tests
  in
  test_results := results;
  if List.exists (fun (_, ok, _) -> not ok) results then test_failed := true;
  let lines =
    List.map (fun (name, ok, m) -> if ok then "ok   " ^ name else if m = "" then "FAIL " ^ name else "FAIL " ^ name ^ ": " ^ m) results
  in
  let passed = List.length (List.filter (fun l -> String.length l >= 2 && String.sub l 0 2 = "ok") lines) in
  String.concat "\n" (lines @ [ Printf.sprintf ";; tests: %d, passed: %d" (List.length lines) passed ])

(* the version shared by Ranuncula and Rana (Major.Patch.Fix; reference "Versioning") *)
let version = "0.1.0"

(* Major.Patch of the running Rana; the #project spec item is compared with it *)
let version_mp = match String.split_on_char '.' version with a :: b :: _ -> a ^ "." ^ b | _ -> version

(* label of the language version, for display (rana --version, REPL, browser build) *)
let language_label = "Ranuncula " ^ version_mp ^ " Beta"

let nesting_limit_msg () =
  (Msg.p "E0601" "implementation limit: the expression is nested too deeply to check (split deeply nested parentheses, long #pipe / #pipef / #then / #io chains, or #case with many arms)")

(* whether what ran was an Io main.main (then the value is not printed) *)
let io_ran = ref false

(* read the #project entries (reference "#project") *)
let project_entry (p : Parser.project) =
  List.find_map (fun (n, v, _) -> match (n, v) with "entry", Parser.PText e -> Some e | _ -> None) p.pitems

let project_warnings (p : Parser.project) =
  List.filter_map
    (fun (n, v, pos) ->
      match (n, v) with
      | "spec", Parser.PText v ->
          (* the spec item is Major.Patch of a Ranuncula version, compared with the running Rana's Major.Patch.
             Before 1.0 both Major and Patch are compared; from 1.0 only Major *)
          let parse s = match String.split_on_char '.' s with [ a; b ] -> (match (int_of_string_opt a, int_of_string_opt b) with Some a, Some b when a >= 0 && b >= 0 -> Some (a, b) | _ -> None) | _ -> None in
          let differs =
            match (parse v, parse version_mp) with
            | Some (vm, vp), Some (sm, sp) -> if sm >= 1 then vm <> sm else (vm, vp) <> (sm, sp)
            | _ -> true
          in
          if differs then
            (* a value not of the form Major.Patch gets a hint about how to write it (N59) *)
            let hint = if parse v = None then Printf.sprintf " (write the version as \"%s\")" version_mp else "" in
            Some (pos, Msg.p "W0010" "the `#project` spec \"%s\" differs from the version %s of the running Rana%s" v version_mp hint)
          else None
      | _ -> None)
    p.pitems

(* sources: list of (file name, content). Each source consists only of #ns and #project (reference "Sources and root").
   project_files: names of files whose #project is read. #project in other sources is ignored with a warning *)
let ignored_project_msg () = (Msg.p "W0011" "the `#project` in this source is ignored (write `#project` in proj.rncl or main.rncl)")

(* when a file is given as the target to run (N56): read only that file and ignore the #project in it *)
let file_project_msg () = (Msg.p "W0012" "the `#project` in the source is ignored (in single-source mode only that source is read)")

let run_sources ?(mode = Run) ?(project_files = [ "proj.rncl"; "main.rncl" ]) ?(ignored_msg = ignored_project_msg) ?(single = false) (sources : (string * string) list) =
  Printer.name_cache := [];
  io_ran := false;
  (* parsing -> desugaring -> type checking *)
  Desugar.reset ();
  let prelude =
    Desugar.expand_program (Parser.parse ~internal:true (Errors.make_source "prelude.rncl" Prelude_src.text))
  in
  warnings := [];
  let extra = ref [] in
  let result =
    Fun.protect
      ~finally:(fun () ->
        warning_list := List.rev (!Checker.warnings @ !extra);
        warnings := List.map (fun (p, m) -> Errors.render Errors.Warning m (Some p)) !warning_list)
      (fun () ->
        (* Parsing, desugaring and type checking use stack in proportion to expression nesting. On overflow, report it as an implementation limit
           (not proportional to the number of bindings or list elements; only nesting depth matters) *)
        try
        Checker.check_prelude prelude;
        let single = single && List.length sources = 1 in
        let parsed = List.map (fun (n, t) -> (n, Parser.parse_source_full ~single (Errors.make_source n t))) sources in
        let projects =
          List.concat_map
            (fun (n, (_, ps)) ->
              if List.mem n project_files then ps
              else (
                List.iter (fun (p : Parser.project) -> extra := (p.ppos, ignored_msg ()) :: !extra) ps;
                []))
            parsed
        in
        (match projects with
        | _ :: b :: _ -> raise (Errors.Error (Errors.Syntax, (Msg.p "E0602" "there are two `#project`s (write it in only one of proj.rncl or main.rncl)"), Some b.ppos))
        | _ -> ());
        List.iter (fun p -> extra := project_warnings p @ !extra) projects;
        let entry = match projects with [ p ] -> Option.value ~default:"main.main" (project_entry p) | _ -> "main.main" in
        let nss = List.concat_map (fun (_, (nss, _)) -> nss) parsed in
        let xns = Desugar.expand_sources nss in
        Checker.check_sources ~need_main:(mode <> Test) ~entry xns
        with Stack_overflow -> raise (Errors.Error (Errors.Syntax, nesting_limit_msg (), None)))
  in
  match mode with
  | Check ->
      let lines = List.rev_map (fun (n, d) -> n ^ " : " ^ d) !Checker.report in
      let main = match result.main_ty with Some t -> [ (";; type of main.main: ") ^ Types.show_type t ] | None -> [] in
      String.concat "\n" (lines @ main)
  | Test -> !Runtime.eval_start (); run_tests result.all_codes
  | Run -> (
      Runtime.load_globals result.all_codes;
      !Runtime.eval_start ();
      let is_io = match result.main_ty with Some t -> (match Types.prune t with Types.TCon (d, _) -> d == Checker.d_io | _ -> false) | None -> false in
      try
        match (result.show_code, result.main_code, result.main_ty) with
        | _, Some code, Some _ when is_io ->
            (* if main.main has type Io, perform its I/O (reference "Entry point") *)
            io_ran := true;
            ignore (Io_exec.run { Runtime.st = Runtime.Delayed (code, Runtime.Nil) });
            ""
        | Some code, _, _ -> (
            (* types with a show instance are printed in the same format as show (reference "Printing values") *)
            match Runtime.force { Runtime.st = Runtime.Delayed (code, Runtime.Nil) } with
            | Runtime.VText s -> s
            | _ -> "<?>")
        | None, Some code, Some t -> Printer.show { Runtime.st = Runtime.Delayed (code, Runtime.Nil) } t
        | _ -> ""
      with
      | Stack_overflow -> Errors.runtime_err (Msg.p "R0002" "out of memory (the value to display is nested too deeply)")
      | Out_of_memory -> Runtime.out_of_memory ())

let run_source ?mode name text = run_sources ?mode ~single:true [ (name, text) ]

(* ---- sources to read (reference "Sources to read") ---- *)
let read_file f = In_channel.with_open_bin f In_channel.input_all
let is_rncl f = Filename.check_suffix f ".rncl"
let hidden f = f <> "" && f.[0] = '_'

let direct_rncl dir =
  Sys.readdir dir |> Array.to_list
  |> List.filter (fun f -> is_rncl f && (not (hidden f)) && not (Sys.is_directory (Filename.concat dir f)))
  |> List.sort compare
  |> List.map (Filename.concat dir)

let rec recursive_rncl dir =
  Sys.readdir dir |> Array.to_list |> List.sort compare
  |> List.concat_map (fun f ->
         let p = Filename.concat dir f in
         if hidden f then []
         else if Sys.is_directory p then recursive_rncl p
         else if is_rncl f then [ p ]
         else [])

let project_error msg = raise (Errors.Error (Errors.Syntax, msg, None))

(* find the #project in dir and return the paths of the files to read, relative to dir *)
let project_files dir =
  let at f = if dir = "." then f else Filename.concat dir f in
  let exists f = Sys.file_exists (at f) && not (Sys.is_directory (at f)) in
  let projects f =
    if exists f then
      try snd (Parser.parse_source_full (Errors.make_source f (read_file (at f)))) with Errors.Error _ -> []
    else []
  in
  let pp = projects "proj.rncl" and pm = projects "main.rncl" in
  if pp <> [] && pm <> [] then project_error (Msg.p "E0603" "both proj.rncl and main.rncl contain `#project`");
  let proj = match pp @ pm with p :: _ -> Some p | [] -> None in
  let sources = Option.bind proj (fun p -> List.find_map (fun (n, v, _) -> if n = "sources" then Some v else None) p.Parser.pitems) in
  let listed =
    match sources with
    | None -> direct_rncl dir
    | Some v ->
        let items = match v with Parser.PText s -> [ s ] | Parser.PList l -> l in
        List.concat_map
          (fun s ->
            let rel = String.concat Filename.dir_sep (String.split_on_char '/' s) in
            if Filename.basename s = "**" then
              let d = at (Filename.dirname rel) in
              if not (Sys.file_exists d && Sys.is_directory d) then project_error (Msg.p "E0604" "`#project` sources: the folder `%s` does not exist" s);
              recursive_rncl d
            else
              let p = at rel in
              if not (Sys.file_exists p) then project_error (Msg.p "E0605" "`#project` sources: `%s` does not exist" s)
              else if Sys.is_directory p then direct_rncl p
              else if not (is_rncl p) then project_error (Msg.p "E0606" "`#project` sources: `%s` is not a .rncl file" s)
              else [ p ])
          items
  in
  let always = List.filter exists [ "proj.rncl"; "main.rncl" ] |> List.map at in
  (* read the same file only once *)
  let norm p = let p = if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p in String.concat "/" (List.filter (fun s -> s <> "." && s <> "") (String.split_on_char '/' p)) in
  let seen = Hashtbl.create 16 in
  List.filter (fun p -> let k = norm p in if Hashtbl.mem seen k then false else (Hashtbl.add seen k (); true)) (always @ listed)

(* sources of the project folder dir. Names are relative to dir (proj.rncl and main.rncl keep their names) *)
let project_sources dir =
  let strip p =
    let pre = if dir = "." then "" else dir ^ Filename.dir_sep in
    if pre <> "" && String.length p > String.length pre && String.sub p 0 (String.length pre) = pre then
      String.sub p (String.length pre) (String.length p - String.length pre)
    else p
  in
  List.map (fun p -> (strip p, read_file p)) (project_files dir)

let current_dir_sources () = project_sources "."

(* memory limit (reference "Recursion depth"). Default is half of physical memory. Change with RANA_MAX_MEMORY or --max-memory *)
let parse_size s =
  let s = String.trim s in
  let n = String.length s in
  if n = 0 then None
  else
    let mult, body =
      match Char.uppercase_ascii s.[n - 1] with
      | 'K' -> (1024, String.sub s 0 (n - 1))
      | 'M' -> (1024 * 1024, String.sub s 0 (n - 1))
      | 'G' -> (1024 * 1024 * 1024, String.sub s 0 (n - 1))
      | _ -> (1, s)
    in
    Option.map (fun v -> v * mult) (int_of_string_opt body)

let default_max_memory () =
  let from_meminfo =
    try
      In_channel.with_open_bin "/proc/meminfo" (fun ic ->
          let rec go () =
            match In_channel.input_line ic with
            | Some l when String.length l > 9 && String.sub l 0 9 = "MemTotal:" ->
                Scanf.sscanf (String.sub l 9 (String.length l - 9)) " %d" (fun kb -> Some (kb * 1024 / 2))
            | Some _ -> go ()
            | None -> None
          in
          go ())
    with _ -> None
  in
  match Sys.getenv_opt "RANA_MAX_MEMORY" with
  | Some s -> (match parse_size s with Some v -> v | None -> 0)
  (* 4 GiB does not fit in a 31-bit int (browser build), so use max_int there *)
  | None -> Option.value ~default:(if Sys.int_size > 33 then 4 * 1024 * 1024 * 1024 else max_int) from_meminfo

let setup_memory () =
  Runtime.max_memory := default_max_memory ();
  Gc.set { (Gc.get ()) with Gc.minor_heap_size = 4 * 1024 * 1024; Gc.space_overhead = 200 }
