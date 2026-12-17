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
                (* the reason is text of the program: control characters are escaped (S5) *)
                (name, false, Errors.safe ~keep_tab:false r)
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
let version = "0.11.0"

(* Major.Patch of the running Rana; the #project spec item is compared with it *)
let version_mp = match String.split_on_char '.' version with a :: b :: _ -> a ^ "." ^ b | _ -> version

(* label of the language version, for display (rana --version, REPL, browser build) *)
let language_label = "Ranuncula " ^ version_mp ^ " Beta"

let nesting_limit_msg () =
  (Msg.p "E0601" "implementation limit: the expression is nested too deeply to check (split deeply nested parentheses, long `|>` chains or `do` blocks, or `case` with many arms)")

(* whether what ran was an Io main.main (then the value is not printed) *)
let io_ran = ref false

(* read the project { } entries (spec "project { }") *)
type project = { entries : (string * Errors.pos * string * Errors.pos * (string * Errors.pos) list option) list; ppos : Errors.pos }

let project_entry (p : project) =
  List.find_map (fun (n, _, v, vp, _) -> if n = "entry" then Some (v, vp) else None) p.entries

(* the folders of `libs` (A60), with the position of each string *)
let project_libs (p : project) =
  List.concat_map (fun (n, _, _, _, l) -> if n = "libs" then Option.value l ~default:[] else []) p.entries

let check_project (p : project) =
  let seen = Hashtbl.create 4 in
  List.iter
    (fun (n, kp, v, vp, lst) ->
      if n <> "entry" && n <> "spec" && n <> "libs" then raise (Errors.Error (Errors.Syntax, Msg.p "E0614" "unknown item `%s` in `project { }` (the items are `entry`, `spec` and `libs`)" n, Some kp));
      if Hashtbl.mem seen n then raise (Errors.Error (Errors.Syntax, Msg.p "E0608" "`%s` is written twice in `project { }`" n, Some kp));
      Hashtbl.add seen n ();
      let upper = v <> "" && v.[0] >= 'A' && v.[0] <= 'Z' in
      if n = "entry" && not (upper && String.contains v '.' && lst = None) then
        raise (Errors.Error (Errors.Syntax, Msg.p "E0609" "`entry` is the full name of a definition, such as `Main.main`", Some vp));
      if n = "libs" && lst = None then
        raise (Errors.Error (Errors.Syntax, Msg.p "E0617" "`libs` is a list of folders, such as `libs: [\"../geo-lib\"]`", Some vp));
      if n = "spec" then (
        let ok = lst = None && match String.split_on_char '.' v with [ _; _ ] | [ _; _; _ ] as l -> List.for_all (fun x -> x <> "" && String.for_all (fun c -> c >= '0' && c <= '9') x) l | _ -> false in
        if not ok then raise (Errors.Error (Errors.Syntax, Msg.p "E0610" "`spec` is a version such as `0.11` or `0.11.1`", Some vp))))
    p.entries

let project_warnings (p : project) =
  List.filter_map
    (fun (n, _, v, pos, _) ->
      if n <> "spec" then None
      else
        (* compare the first two numbers (from 1.0, the first one) with the running Rana *)
        let nums s = List.map int_of_string_opt (String.split_on_char '.' s) in
        let differs =
          match (nums v, nums version) with
          | Some vm :: Some vp :: _, Some sm :: Some sp :: _ -> if sm >= 1 then vm <> sm else (vm, vp) <> (sm, sp)
          | _ -> true
        in
        if differs then Some (pos, Msg.p "W0010" "the project spec %s differs from the version %s of the running Rana" v version_mp) else None)
    p.entries

(* ---- sources to read (reference "Sources to read") ---- *)
let read_file f = In_channel.with_open_bin f In_channel.input_all
let is_rncl f = Filename.check_suffix f ".rncl"
let hidden f = f <> "" && f.[0] = '_'

let direct_rncl dir =
  Sys.readdir dir |> Array.to_list
  |> List.filter (fun f -> is_rncl f && (not (hidden f)) && not (Sys.is_directory (Filename.concat dir f)))
  |> List.sort compare
  |> List.map (Filename.concat dir)

(* the files read from the folders of `libs` by the last run_sources: (name used in positions, path). The LSP server and
   `rana doc` use it (A60) *)
let lib_files : (string * string) list ref = ref []

(* how a file of a library is read (the LSP server reads the text of open editors) *)
let read_lib_file : (string -> string) ref = ref read_file

(* the folder of the program, which `libs` paths start from (the folder of the file with `project { }`) *)
let base_dir () = !Extern.base_dir

let duplicate_ns_msg n = Msg.p "E0611" "the namespace `%s` is written in two files (write each namespace `Name: { }` in one file)" n

(* sources: list of (file name, content). With several sources, each holds only `ns` and `project` (spec "Files and namespaces") *)
let run_sources_once ?(mode = Run) ?(single = false) (sources : (string * string) list) =
  Printer.name_cache := [];
  io_ran := false;
  Desugar.reset ();
  Syntax.reset_types ();
  let prelude_items = Syntax.parse ~internal:true (Errors.make_source "prelude.rncl" Prelude_src.text) in
  warnings := [];
  Errors.related := [];
  let extra = ref [] in
  let result =
    Fun.protect
      ~finally:(fun () ->
        warning_list := List.rev (!Checker.warnings @ List.rev !Desugar.warnings @ !extra);
        warnings := List.map (fun (p, m) -> Errors.render Errors.Warning m (Some p)) !warning_list)
      (fun () ->
        try
          let prelude = Desugar.lower_prelude prelude_items in
          Checker.check_prelude prelude;
          Desugar.warnings := [];
          ignore single;
          let toks = List.map (fun (n, t) -> Lexer.tokenize (Errors.make_source n t)) sources in
          List.iter Syntax.collect_types toks;
          let parsed = List.map (fun t -> Syntax.parse_source t) toks in
          (* A60: the folders of `libs`. Their files are read, and the type names they define are known before the
             program is parsed again *)
          lib_files := [];
          let libs =
            List.concat_map
              (List.concat_map (function Syntax.IProject (entries, ppos) -> (try project_libs { entries; ppos } with _ -> []) | _ -> []))
              parsed
          in
          let lib_sources =
            let seen = Hashtbl.create 4 in
            List.map
              (fun (path, (pos : Errors.pos)) ->
                let dir = if Filename.is_relative path then Filename.concat (base_dir ()) path else path in
                let exists = try Sys.file_exists dir && Sys.is_directory dir with _ -> false in
                if not exists then raise (Errors.Error (Errors.Syntax, Msg.p "E0618" "the library folder `%s` does not exist (paths in `libs` start from the folder of the file with `project { }`)" (Errors.safe path), Some pos));
                (* the same folder written in two ways is the same library (N131) *)
                let key = match Sysio.real_path dir with Ok p -> p | Error _ -> dir in
                if Hashtbl.mem seen key then raise (Errors.Error (Errors.Syntax, Msg.p "E0619" "the library folder `%s` is written twice in `libs`" (Errors.safe path), Some pos));
                Hashtbl.add seen key ();
                let files = try direct_rncl dir with Sys_error _ -> [] in
                let srcs = List.map (fun f -> (f, try !read_lib_file f with Sys_error m -> raise (Errors.Error (Errors.Syntax, Msg.p "E0803" "cannot read the file: %s" m, Some pos)))) files in
                lib_files := !lib_files @ List.map (fun (f, _) -> (f, f)) srcs;
                (path, srcs))
              libs
          in
          let lib_toks = List.map (fun (path, srcs) -> (path, List.map (fun (n, t) -> Lexer.tokenize (Errors.make_source n t)) srcs)) lib_sources in
          List.iter (fun (_, ts) -> List.iter Syntax.collect_types ts) lib_toks;
          let parsed = if lib_toks = [] then parsed else List.map (fun t -> Syntax.parse_source t) toks in
          (* a library file holds only namespace bindings; the libraries of a library are not read (A60) *)
          let lib_nss =
            List.concat_map
              (fun (path, ts) ->
                List.concat_map
                  (fun t ->
                    List.map
                      (function
                        | Syntax.INs (name, p, items) -> (name, p, items, path)
                        | Syntax.INsAlias (name, p, target, _) ->
                            raise
                              (Errors.Error
                                 ( Errors.Syntax,
                                   Msg.p "E0623" "the alias `%s: %s,` directly in a file of the library `%s` would be a binding of `Main`; write it inside a namespace of the library, such as `Lib: { %s: %s, },`" name (Errors.safe target) (Errors.safe path) name (Errors.safe target),
                                   Some p ))
                        | it ->
                            raise
                              (Errors.Error
                                 ( Errors.Syntax,
                                   Msg.p "E0620" "a file of the library `%s` can only have namespace bindings `Name: { },` directly inside it (no `project { }` and no bindings of `Main`)" (Errors.safe path),
                                   Some (Syntax.item_pos it) )))
                      (Syntax.parse_source t))
                  ts)
              lib_toks
          in
          let projects = ref [] and nss = ref [] in
          (* bindings outside `ns` are the namespace Main; only one file may have them (spec "Files", N92) *)
          let loose_file = ref None and loose_main = ref None in
          List.iter2
            (fun (fname, _) items ->
              let loose = ref [] in
              List.iter
                (function
                  | Syntax.IProject (entries, ppos) -> projects := { entries; ppos } :: !projects
                  | Syntax.INs (name, p, items) -> nss := (name, p, items) :: !nss
                  | it -> loose := it :: !loose)
                items;
              if !loose <> [] then begin
                let p = Syntax.item_pos (List.hd (List.rev !loose)) in
                (match !loose_file with
                | Some (other, op) ->
                    (* the first binding of the other file is the related position (N115) *)
                    Errors.related := [ (op, Msg.note "E0615" "the bindings outside a namespace of the other file begin here") ];
                    raise
                      (Errors.Error
                         ( Errors.Syntax,
                           Msg.p "E0615" "bindings outside a namespace are written in two files, `%s` and `%s` (only one file of a program can have them; wrap the bindings of the other file in `Name: { },`)" other fname,
                           Some p ))
                | None -> loose_file := Some (fname, p));
                let items = List.rev !loose in
                nss := ("Main", { p with off = 0 }, items) :: !nss;
                loose_main := Some (fname, items, p)
              end)
            sources parsed;
          let nss = List.rev !nss in
          (* A60: a namespace of a library is at the top level; one bound twice (by the program or another library) is an error *)
          let lib_seen = Hashtbl.create 16 in
          List.iter (fun (n, _, _) -> Hashtbl.replace lib_seen n None) nss;
          List.iter
            (fun (n, p, _, path) ->
              match Hashtbl.find_opt lib_seen n with
              | Some None -> raise (Errors.Error (Errors.Syntax, Msg.p "E0621" "the namespace `%s` of the library `%s` is also bound by the program" n (Errors.safe path), Some p))
              | Some (Some other) when other <> path ->
                  raise (Errors.Error (Errors.Syntax, Msg.p "E0622" "the namespace `%s` is bound by two libraries, `%s` and `%s`" n (Errors.safe other) (Errors.safe path), Some p))
              | _ -> Hashtbl.replace lib_seen n (Some path))
            lib_nss;
          let nss = nss @ List.map (fun (n, p, items, _) -> (n, p, items)) lib_nss in
          (* bindings outside a namespace and an explicit `Main: { }` both bind Main (spec "Files", N105):
             reported at the explicit Main, wherever the loose bindings are *)
          (match !loose_main with
          | Some (lf, loose_items, lp) -> (
              match List.find_opt (fun (n, _, items) -> n = "Main" && items != loose_items) nss with
              | Some (_, p, _) ->
                  (* the first binding outside a namespace is the related position (N113) *)
                  Errors.related := [ (lp, Msg.note "E0616" "the bindings outside a namespace begin here") ];
                  raise
                    (Errors.Error
                       ( Errors.Syntax,
                         Msg.p "E0616" "`Main: { }` binds the namespace `Main`, which already holds the bindings outside a namespace in `%s` (move those bindings into `Main: { }`, or use another name)" lf,
                         Some p ))
              | None -> ())
          | None -> ());
          let seen = Hashtbl.create 16 in
          List.iter
            (fun (n, (p : Errors.pos), _) ->
              match Hashtbl.find_opt seen n with
              | Some (q : Errors.pos) when q.src == p.src ->
                  raise (Errors.Error (Errors.Syntax, Msg.p "E0613" "the namespace `%s` is written twice in this file (bindings outside a namespace are the namespace `Main`)" n, Some p))
              | Some _ -> raise (Errors.Error (Errors.Syntax, duplicate_ns_msg n, Some p))
              | None -> Hashtbl.add seen n p)
            nss;
          let project =
            match List.rev !projects with
            | [] -> None
            | [ p ] -> Some p
            | _ :: b :: _ -> raise (Errors.Error (Errors.Syntax, Msg.p "E0602" "there are two `project { }`s (a program has at most one)", Some b.ppos))
          in
          Option.iter (fun p -> check_project p; extra := project_warnings p @ !extra) project;
          let entry = Option.bind project project_entry in
          let xns = Desugar.lower_program nss in
          Checker.check_sources ~need_main:(mode = Run) ?entry xns
        with Stack_overflow -> raise (Errors.Error (Errors.Syntax, nesting_limit_msg (), None)))
  in
  (* RANA_DUMP_IR=text: print to standard error the intermediate code of the global definitions whose name contains text
     (a debugging aid; see docs/implementation.md) *)
  (match Sys.getenv_opt "RANA_DUMP_IR" with
  | Some filter ->
      let name g = match Hashtbl.find_opt Checker.slot_names g with Some n -> n | None -> "g" ^ string_of_int g in
      let has s sub = let n = String.length sub in let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in go 0 in
      Array.iteri
        (fun g c -> let n = name g in if has n filter then prerr_endline (n ^ " = " ^ Runtime.show_code ~name c))
        result.all_codes
  | None -> ());
  match mode with
  | Check ->
      let lines = List.rev_map (fun (n, d) -> n ^ ": " ^ d) !Checker.report in
      String.concat "\n" lines
  | Test -> !Runtime.eval_start (); run_tests result.all_codes
  | Run -> (
      Runtime.load_globals result.all_codes;
      !Runtime.eval_start ();
      let is_io = match result.main_ty with Some t -> (match Types.prune t with Types.TCon (d, _) -> d == Checker.d_eff | _ -> false) | None -> false in
      try
        match (result.inspect_code, result.main_code, result.main_ty) with
        | _, Some code, Some _ when is_io ->
            (* an Io entry performs its I/O (spec "The entry value") *)
            io_ran := true;
            ignore (Io_exec.run { Runtime.st = Runtime.Delayed (code, Runtime.Nil) });
            ""
        | Some code, _, _ -> (
            match Runtime.force { Runtime.st = Runtime.Delayed (code, Runtime.Nil) } with
            | Runtime.VText s -> s
            | _ -> "<?>")
        | _ -> ""
      with
      | Stack_overflow -> Errors.runtime_err (Msg.p "R0002" "out of memory (the value to display is nested too deeply)")
      | Out_of_memory -> Runtime.out_of_memory ())

(* S4: a binding read as a type annotation, because its right side starts with a type name, that fails (no value binding
   after it, or not a correct type) gets the hint "wrap the right side in parentheses" only when the program checks with
   the right side in parentheses. The hint is a note at the binding added to the original error, which keeps its code
   (N121). Returns the position of the binding and the note for the error with code at p *)
(* the note of the hint, kept under the code of the error it is added to (N116, N121) *)
let s4_note code name rhs =
  match code with
  | "E0296" -> Msg.note "E0296" "`%s: %s` is read as a type annotation, because its right side starts with a type name; if it is meant as a value, wrap the right side in parentheses: `%s: (%s)`" name rhs name rhs
  | "E0451" -> Msg.note "E0451" "`%s: %s` is read as a type annotation, because its right side starts with a type name; if it is meant as a value, wrap the right side in parentheses: `%s: (%s)`" name rhs name rhs
  | "E0407" -> Msg.note "E0407" "`%s: %s` is read as a type annotation, because its right side starts with a type name; if it is meant as a value, wrap the right side in parentheses: `%s: (%s)`" name rhs name rhs
  | "E0262" -> Msg.note "E0262" "`%s: %s` is read as a type annotation, because its right side starts with a type name; if it is meant as a value, wrap the right side in parentheses: `%s: (%s)`" name rhs name rhs
  | "E0408" -> Msg.note "E0408" "`%s: %s` is read as a type annotation, because its right side starts with a type name; if it is meant as a value, wrap the right side in parentheses: `%s: (%s)`" name rhs name rhs
  | _ -> Msg.note "E0409" "`%s: %s` is read as a type annotation, because its right side starts with a type name; if it is meant as a value, wrap the right side in parentheses: `%s: (%s)`" name rhs name rhs

(* whether the last error of run_sources got the hint of S4 as a note *)
let s4_hinted = ref false

let s4_hint ~single sources ~code (p : Errors.pos) =
  match List.assoc_opt p.src.name sources with
  | None -> None
  | Some text -> (
      match Lexer.tokenize (Errors.make_source p.src.name text) with
      | exception Errors.Error _ -> None
      | toks -> (
          let toks = Array.of_list toks in
          let n = Array.length toks in
          let tok i = if i < n then toks.(i).Lexer.tok else Lexer.Eof in
          let item_start i = i = 0 || (match tok (i - 1) with Lexer.Comma | Lexer.Sym "{" -> true | _ -> false) in
          (* the binding `name: Type ...` that starts at or before p *)
          let rec find i best =
            if i >= n || toks.(i).pos.off > p.off then best
            else
              let best =
                match (tok i, tok (i + 1), tok (i + 2)) with
                | Lexer.Name v, Lexer.Sym ":", Lexer.Name h when item_start i && Syntax.is_lower_start v && Syntax.is_upper_name h -> Some i
                | _ -> best
              in
              find (i + 1) best
          in
          match find 0 None with
          | None -> None
          | Some i -> (
              let opens = [ "("; "["; "{"; "%{"; "#record("; "#copy("; "#re(" ] and closes = [ ")"; "]"; "}" ] in
              let rec stop j depth =
                if j >= n then None
                else
                  match tok j with
                  | Lexer.Sym o when List.mem o opens -> stop (j + 1) (depth + 1)
                  | Lexer.Sym c when List.mem c closes -> if depth = 0 then None else stop (j + 1) (depth - 1)
                  | Lexer.Kw "where" when depth = 0 -> None
                  | (Lexer.Comma | Lexer.Kw "deprecated") when depth = 0 -> Some j
                  | Lexer.Eof -> None
                  | _ -> stop (j + 1) depth
              in
              match stop (i + 2) 0 with
              | None -> None
              | Some j ->
                  let a = toks.(i + 2).pos.off and z = toks.(j).pos.off in
                  if p.off > z then None
                  else
                    let rhs = String.sub text a (z - a) in
                    let fixed = String.sub text 0 a ^ "(" ^ rhs ^ ")" ^ String.sub text z (String.length text - z) in
                    let sources' = List.map (fun (nm, t) -> if nm = p.src.name then (nm, fixed) else (nm, t)) sources in
                    let ok = match run_sources_once ~mode:Check ~single sources' with _ -> true | exception _ -> false in
                    if not ok then None
                    else
                      let name = match tok i with Lexer.Name v -> v | _ -> "" in
                      let rhs = String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (fun c -> if Lexer.is_space c then ' ' else c) rhs))) in
                      let rhs = if String.length rhs > 40 then String.sub rhs 0 37 ^ "..." else rhs in
                      Some (toks.(i).pos, s4_note code name rhs))))

(* the errors that a right side read as a type annotation by mistake can cause (S4) *)
let s4_codes = [ "E0296"; "E0451"; "E0407"; "E0262"; "E0408"; "E0409" ]

let run_sources ?(mode = Run) ?(single = false) sources =
  s4_hinted := false;
  try run_sources_once ~mode ~single sources
  with Errors.Error (_, m, Some p) as e when List.mem m.code s4_codes -> (
    let saved = (!warning_list, !warnings, !Errors.related, !Checker.recording) in
    Checker.recording := false;
    let hint = try s4_hint ~single sources ~code:m.code p with _ -> None in
    let w, ws, rel, recd = saved in
    warning_list := w;
    warnings := ws;
    Errors.related := rel;
    Checker.recording := recd;
    (match hint with Some (bp, note) -> Errors.related := rel @ [ (bp, note) ]; s4_hinted := true | None -> ());
    raise e)

let run_source ?mode name text = run_sources ?mode ~single:true [ (name, text) ]

(* ---- sources to read (reference "Sources to read") ---- *)

(* the files of a project folder: the direct .rncl files, except those starting with `_` (spec "Files to read") *)
let project_sources dir =
  List.map (fun p -> (Filename.basename p, read_file p)) (direct_rncl dir)

let current_dir_sources () = project_sources "."

(* memory limit (reference "Recursion depth"). Default is half of physical memory. Change with RANA_MAX_MEMORY or --max-memory *)
(* S6, N118: a positive decimal integer, optionally followed by one of the units K, M and G (uppercase only), or `none`
   (no limit, Some 0). Signs, spaces, `_`, hexadecimal, lowercase units, values that do not fit in an int and values below
   1K (0 included) are None *)
let parse_size s =
  let n = String.length s in
  if s = "none" then Some 0 (* no limit (N118) *)
  else if n = 0 then None
  else
    let mult, digits =
      match s.[n - 1] with
      | 'K' -> (1024, String.sub s 0 (n - 1))
      | 'M' -> (1024 * 1024, String.sub s 0 (n - 1))
      | 'G' -> (1024 * 1024 * 1024, String.sub s 0 (n - 1))
      | _ -> (1, s)
    in
    if digits = "" || not (String.for_all (fun c -> c >= '0' && c <= '9') digits) then None
    else
      (* the value without overflow: stop as soon as it exceeds max_int / mult *)
      let limit = max_int / mult in
      let rec go i v = if i = String.length digits then Some v else
          let d = Char.code digits.[i] - 48 in
          if v > (limit - d) / 10 then None else go (i + 1) ((v * 10) + d)
      in
      match go 0 0 with Some v when v * mult >= 1024 -> Some (v * mult) | _ -> None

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
  (* 4 GiB does not fit in a 31-bit int (browser build), so use max_int there *)
  Option.value ~default:(if Sys.int_size > 33 then 4 * 1024 * 1024 * 1024 else max_int) from_meminfo

let max_memory_msg what v =
  Msg.p "E0802" "invalid value for %s: %s (write a whole number of at least 1K with the unit K, M or G, such as 512M, or `none` for no limit)" what v

(* the default limit. RANA_MAX_MEMORY is read by memory_from_env, only where the limit applies (N123) *)
let setup_memory () =
  Runtime.max_memory := default_max_memory ();
  Gc.set { (Gc.get ()) with Gc.minor_heap_size = 4 * 1024 * 1024; Gc.space_overhead = 200 }

(* the limit from RANA_MAX_MEMORY, if it is set. Called only by the subcommands that evaluate (run, test, repl, -e) and
   only when --max-memory is not given (N123, N124). An invalid value is the error E0802 (N118), raised as a syntax error
   without a position *)
let memory_from_env () =
  match Sys.getenv_opt "RANA_MAX_MEMORY" with
  | Some s -> (
      match parse_size s with
      | Some v -> Runtime.max_memory := v
      | None -> raise (Errors.Error (Errors.Syntax, max_memory_msg "RANA_MAX_MEMORY" (Errors.safe s), None)))
  | None -> ()
