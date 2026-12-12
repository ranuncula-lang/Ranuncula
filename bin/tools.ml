(* tool commands (outside the reference): rana fmt, rana repl, rana doc *)

open Ranuncula

let read_file f = In_channel.with_open_bin f In_channel.input_all

(* command-line errors: print "error [E0801]: ..." and exit with code 2 *)
let cli_error ?usage (m : Msg.t) =
  prerr_endline (Printf.sprintf "%s [%s]: %s" ("error") m.code m.text);
  Option.iter prerr_endline usage;
  exit 2

(* a syntax check of one source (the types of this source decide how right sides are read) *)
let parse_check name text =
  let src = Errors.make_source name text in
  let toks = Lexer.tokenize src in
  Syntax.reset_types ();
  Syntax.collect_types toks;
  ignore (Syntax.parse_source toks)

(* rana fmt [--check] [FILE...]
   With FILE, rewrite that file. Without it, format standard input to standard output.
   --check does not rewrite; it prints the names of files that need formatting and exits with code 1.
   Sources with syntax errors are not formatted (exit code 2) *)
let fmt args =
  let check = List.mem "--check" args in
  let files = List.filter (fun a -> a <> "--check") args in
  (match List.find_opt (fun a -> String.length a > 0 && a.[0] = '-') files with
  | Some a -> cli_error ~usage:"usage: rana fmt [--check] [FILE...]" (Msg.p "E0801" "unknown option: %s" a)
  | None -> ());
  let format name text =
    match parse_check name text with
    | () -> Fmt.format text
    | exception Errors.Error (k, msg, pos) -> prerr_endline (Errors.render k msg pos); exit 2
  in
  let need = ref false in
  if files = [] then begin
    let text = In_channel.input_all stdin in
    let out = format "<stdin>" text in
    if check then (if out <> text then (need := true; print_endline "<stdin>")) else print_string out
  end
  else
    List.iter
      (fun f ->
        let text = try read_file f with Sys_error m -> cli_error (Msg.p "E0803" "cannot read the file: %s" m) in
        let out = format f text in
        if out <> text then
          if check then (need := true; print_endline f)
          else Out_channel.with_open_bin f (fun oc -> output_string oc out))
      files;
  exit (if !need then 1 else 0)

(* ---- rana repl ----
   Each input is read as a single source (loose bindings are the namespace Main).
   - An input of definitions (bindings, type definitions, namespaces) is remembered for later inputs. The `,` after the last
     definition may be left out (the REPL adds it).
     Redefining a name drops the previous input that defined it
   - Anything else is an expression (a `,` after it may be left out). It becomes the entry `Main.repl-input`, is evaluated and
     printed with inspect (run if its type is Io)
   - Several lines are read as one input while a bracket or a string is open.
     An input that starts with a continuation word (`|`, `|>`, `>>`, `where`, `derive`, `deprecated`) continues the previous input,
     which is read again with it
   - :type expr prints the type, :defs the remembered definitions, :reset drops them, :quit (or end of input) quits *)

let entry_name = "repl-input"

(* depth of unclosed brackets (not counting inside strings and comments). max_int if a string is not closed *)
let open_depth text =
  let n = String.length text in
  let d = ref 0 and i = ref 0 and in_str = ref false in
  while !i < n do
    let c = text.[!i] in
    (if !in_str then (if c = '\\' then incr i else if c = '"' then in_str := false)
     else if c = '"' then in_str := true
     else if c = ';' then (while !i < n && text.[!i] <> '\n' do incr i done)
     else if c = '(' || c = '[' || c = '{' then incr d
     else if c = ')' || c = ']' || c = '}' then decr d);
    incr i
  done;
  if !in_str then max_int else !d

(* the input with `,` after its last item (the REPL accepts an input without it) *)
let with_comma input =
  let t = String.trim input in
  let ends_comma = t <> "" && t.[String.length t - 1] = ',' in
  if ends_comma then input else input ^ ","

(* an expression input without its final `,` *)
let without_comma input =
  let t = String.trim input in
  if t <> "" && t.[String.length t - 1] = ',' then String.sub t 0 (String.length t - 1) else input

(* names defined by the input (None if it is not a sequence of definitions) *)
let defined_names input =
  let input = with_comma input in
  match parse_check "<input>" input with
  | exception Errors.Error _ -> None
  | () -> (
      let src = Errors.make_source "<input>" input in
      match Syntax.parse src with
      | exception Errors.Error _ -> None
      | items ->
          let names =
            List.map
              (function
                | Syntax.IValue (n, _, _, _) | Syntax.IAnn (n, _, _, _, _) | Syntax.IImpl (n, _, _, _) -> Some [ n ]
                | Syntax.IType d -> Some (d.tname :: List.map (fun (c : Syntax.ctor) -> c.cname) d.tctors)
                | Syntax.IEffect d -> Some (d.ename :: List.map (fun (o, _, _) -> o) d.eops)
                | Syntax.IAlias (n, _, _, _, _) | Syntax.INs (n, _, _) | Syntax.INsAlias (n, _, _, _) -> Some [ n ]
                | Syntax.IDestr _ -> Some []
                | Syntax.IProject _ | Syntax.IExpr _ -> None)
              items
          in
          if items = [] || List.mem None names then None else Some (List.sort_uniq compare (List.concat_map Option.get names)))

(* one REPL session: eval takes one input and returns whether it succeeded (raises Exit for :quit) *)
let last_error_kind : Errors.kind option ref = ref None
let once = ref false (* rana -e: Io.exit ends rana with its code *)

let session () =
  let defs : (string list * string) list ref = ref [] in
  let shown = Hashtbl.create 16 in
  let program body =
    String.concat "\n" (List.map snd !defs)
    ^
    match body with
    | `Defs -> "\n"
    | `Type e -> Printf.sprintf "\n%s: (\n%s\n),\n" entry_name (without_comma e)
    | `Run e -> Printf.sprintf "\nproject { entry: Main.%s, },\n%s: (\n%s\n),\n" entry_name entry_name (without_comma e)
  in
  let warn () = List.iter (fun w -> if not (Hashtbl.mem shown w) then (Hashtbl.replace shown w (); prerr_endline w)) !Driver.warnings in
  let run mode src =
    match Driver.run_sources ~mode ~single:true [ ("<repl>", src) ] with
    | out -> warn (); Ok out
    | exception Prims.Exit_code c -> warn (); Driver.io_ran := false; if !once then (flush stdout; exit c); Ok (Printf.sprintf "[exit %d]" c)
    | exception Errors.Error (k, msg, pos) -> warn (); last_error_kind := Some k; Error (Errors.render k msg pos)
    | exception (Stack_overflow | Out_of_memory) -> last_error_kind := Some Errors.Runtime; Error (Errors.render Errors.Runtime (Msg.p "R0001" "out of memory") None)
  in
  let eval input =
    let t = String.trim input in
    if t = "" then true
    else if t = ":quit" || t = ":q" then raise Exit
    else if t = ":defs" then (List.iter (fun (_, d) -> print_endline d) !defs; true)
    else if t = ":reset" then (defs := []; print_endline ";; definitions cleared"; true)
    else if t = ":help" then (print_endline ";; expr: evaluate and print (run it if Io) / name: expr: define / :type expr / :defs / :reset / :quit"; true)
    else if String.length t > 6 && String.sub t 0 6 = ":type " then (
      match run Driver.Check (program (`Type (String.sub t 6 (String.length t - 6)))) with
      | Ok out ->
          let key = "Main." ^ entry_name ^ ": " in
          let k = String.length key in
          let line = List.find_opt (fun l -> String.length l > k && String.sub l 0 k = key) (String.split_on_char '\n' out) in
          print_endline (match line with Some l -> String.sub l k (String.length l - k) | None -> out);
          true
      | Error e -> prerr_endline e; false)
    else
      match defined_names input with
      | Some names -> (
          let old = !defs in
          defs := List.filter (fun (ns, _) -> not (List.exists (fun n -> List.mem n names) ns)) old @ [ (names, with_comma input) ];
          match run Driver.Check (program `Defs) with
          | Ok _ -> print_endline (";; " ^ String.concat " " names); true
          | Error e -> defs := old; prerr_endline e; false)
      | None -> (
          Driver.io_ran := false;
          match run Driver.Run (program (`Run input)) with
          | Ok out -> (if not !Driver.io_ran then print_endline out else flush stdout); true
          | Error e -> prerr_endline e; false)
  in
  eval

(* rana -e SOURCE: the same as one REPL input (an expression is evaluated and shown, bindings are defined; N92) *)
let eval_once src =
  once := true;
  match (session ()) src with
  | true -> exit 0
  | false -> exit (match !last_error_kind with Some Errors.Runtime -> 3 | _ -> 2)
  | exception Exit -> exit 0

(* rana test -e SOURCE (N106, N111): the input is read as one source and its Test bindings are run and reported
   as by rana test. Expressions in it are not evaluated: they are left out with the warning W0016. An input
   without Test bindings reports `;; tests: 0` and ends with 0 *)
let test_once src =
  once := true;
  let input = with_comma src ^ "\n" in
  let source = Errors.make_source "<repl>" input in
  let exprs = match Syntax.parse ~exprs:true source with
    | items ->
        let starts = List.map (fun it -> ((Syntax.item_pos it).Errors.off, it)) items in
        let rec go = function
          | (off, Syntax.IExpr _) :: rest ->
              let stop = match rest with (o, _) :: _ -> o | [] -> String.length input in
              (off, stop) :: go rest
          | _ :: rest -> go rest
          | [] -> []
        in
        go starts
    | exception Errors.Error (k, msg, pos) -> prerr_endline (Errors.render k msg pos); exit 2
  in
  let b = Bytes.of_string input in
  List.iter (fun (a, z) -> for k = a to z - 1 do if Bytes.get b k <> '\n' then Bytes.set b k ' ' done) exprs;
  List.iter
    (fun (a, _) ->
      prerr_endline
        (Errors.render Errors.Warning
           (Msg.p "W0016" "`rana test -e` runs only the `Test` bindings of its input; this expression is not evaluated")
           (Some { Errors.src = source; off = a })))
    exprs;
  match Driver.run_sources ~mode:Driver.Test ~single:true [ ("<repl>", Bytes.to_string b) ] with
  | out ->
      List.iter prerr_endline !Driver.warnings;
      print_endline out;
      if !Driver.test_runtime_failed then exit 3;
      if !Driver.test_failed then exit 1;
      exit 0
  | exception Prims.Exit_code c -> flush stdout; exit c
  | exception Errors.Error (k, msg, pos) ->
      List.iter prerr_endline !Driver.warnings;
      prerr_endline (Errors.render k msg pos);
      exit (match k with Errors.Runtime -> 3 | _ -> 2)
  | exception (Stack_overflow | Out_of_memory) ->
      prerr_endline (Errors.render Errors.Runtime (Msg.p "R0001" "out of memory") None);
      exit 3

let repl _args =
  Prims.program_args := [];
  let eval = session () in
  print_endline (Printf.sprintf ";; Rana %s (%s) REPL. :help for help, :quit to exit" Driver.version Driver.language_label);
  let last = ref "" in
  (* a line indented deeper than column 1 continues the previous input (A44) *)
  let continues line = String.length line > 0 && line.[0] = ' ' in
  let rec loop buf =
    print_string (if buf = "" then "rana> " else "....> ");
    flush stdout;
    match In_channel.input_line stdin with
    | None -> if buf <> "" then (try ignore (eval buf) with Exit -> ())
    | Some line ->
        let text = if buf = "" then line else buf ^ "\n" ^ line in
        if open_depth text > 0 then loop text
        else begin
          let text = if buf = "" && continues line && !last <> "" then !last ^ "\n" ^ text else text in
          if String.trim text <> "" && String.trim text <> ":defs" then last := text;
          match eval text with _ -> loop "" | exception Exit -> ()
        end
  in
  loop "";
  exit 0

(* ---- rana doc ----
   Print the `;;;` comments written on the lines right before a definition, with its name and type, as Markdown.
     rana doc [FILE...]   definitions in the files (without files, the sources of the current folder)
     rana doc --prelude   prelude names (except internal names starting with `#`)
   Private names starting with `_` are left out (--with-private includes them); definitions without `;;;` are included.
   Types are shown as by rana check *)

(* the `;;;` lines right before the line of offset off (only when off is the first token of its line, or follows `type` or `alias`) *)
let doc_above text off =
  let line_start = match String.rindex_from_opt text (max 0 (off - 1)) '\n' with Some k when off > 0 -> k + 1 | _ -> 0 in
  let before = String.sub text line_start (off - line_start) in
  if not (List.mem (String.trim before) [ ""; "type"; "alias" ]) then []
  else
    let rec go stop acc =
      if stop <= 0 then acc
      else
        let a = match String.rindex_from_opt text (stop - 2) '\n' with Some k when stop >= 2 -> k + 1 | _ -> 0 in
        let l = String.trim (String.sub text a (max 0 (stop - 1 - a))) in
        if String.length l >= 3 && String.sub l 0 3 = ";;;" then
          let body = String.sub l 3 (String.length l - 3) in
          let body = if String.length body > 0 && body.[0] = ' ' then String.sub body 1 (String.length body - 1) else body in
          go a (body :: acc)
        else acc
    in
    go line_start []

(* list of (namespaces, name, position, constructor names if a type). Loose bindings are in Main *)
let item_defs ~loose items =
  let out = ref [] in
  let add path n (p : Errors.pos) ty = out := (path, n, p.off, ty) :: !out in
  let rec go path = function
    | Syntax.IValue (n, p, _, _) | Syntax.IAnn (n, p, _, _, _) | Syntax.IImpl (n, p, _, _) -> add path n p None
    | Syntax.IType d -> add path d.tname d.tpos (Some (List.map (fun (c : Syntax.ctor) -> c.cname) d.tctors))
    | Syntax.IAlias (n, p, _, _, _) -> add path n p (Some [])
    | Syntax.INs (n, _, items) -> List.iter (go (path @ String.split_on_char '.' n)) items
    | _ -> ()
  in
  List.iter (function Syntax.INs _ as i -> go [] i | i -> go loose i) items;
  List.rev !out

let doc args =
  let prelude = List.mem "--prelude" args and priv = List.mem "--with-private" args in
  let files = List.filter (fun a -> a <> "--prelude" && a <> "--with-private") args in
  (match List.find_opt (fun a -> String.length a > 0 && a.[0] = '-') files with
  | Some a -> cli_error ~usage:"usage: rana doc [--prelude] [--with-private] [FILE...]" (Msg.p "E0801" "unknown option: %s" a)
  | None -> ());
  let fail k msg pos = prerr_endline (Errors.render k msg pos); exit 2 in
  let sources =
    if prelude then [ ("prelude.rncl", Prelude_src.text) ]
    else if files = [] then (try Driver.current_dir_sources () with Errors.Error (k, m, p) -> fail k m p)
    else List.map (fun f -> (f, try read_file f with Sys_error m -> cli_error (Msg.p "E0803" "cannot read the file: %s" m))) files
  in
  (* types: check and collect the same output as rana check *)
  let check program = ignore (Driver.run_sources ~mode:Driver.Check ~single:(List.length program = 1) program); List.rev !Checker.report in
  let report =
    if prelude then (try ignore (check [ ("<doc>", "main: 0,\n") ]); [] with Errors.Error (k, m, p) -> fail k m p)
    else match check sources with r -> r | exception Errors.Error (k, m, p) -> fail k m p
  in
  let types full =
    if prelude then Option.to_list (Checker.prelude_type full)
    else List.filter_map (fun (n, t) -> if n = full then Some t else None) report
  in
  let b = Buffer.create 4096 in
  let pr fmt = Printf.bprintf b fmt in
  let single = List.length sources = 1 in
  List.iter
    (fun (name, text) ->
      let defs =
        try
          let items = Syntax.parse ~internal:prelude (Errors.make_source name text) in
          item_defs ~loose:(if prelude then [] else if single then [ "Main" ] else []) items
        with Errors.Error (k, m, p) -> fail k m p
      in
      pr "# %s\n" (if prelude then "Prelude" else name);
      let seen = Hashtbl.create 64 and cur_ns = ref None in
      List.iter
        (fun (path, n, off, ctor_names) ->
          let full = String.concat "." (path @ [ n ]) in
          let hidden = n.[0] = '#' || ((not priv) && n.[0] = '_') in
          let docs = doc_above text off in
          match Hashtbl.find_opt seen full with
          | Some r -> if !r = [] then r := docs
          | None when hidden -> ()
          | None ->
              let r = ref docs in
              Hashtbl.replace seen full r;
              if path <> [] && !cur_ns <> Some path then (cur_ns := Some path; pr "\n## Namespace `%s`\n" (String.concat "." path));
              (* the description is filled in later (it may be written before either the annotation or the definition) *)
              pr "\n### `%s`\n\n```\n" n;
              let show full = match types full with [] -> pr "%s\n" full | ts -> List.iter (fun t -> pr "%s: %s\n" full t) ts in
              (match ctor_names with
              | Some cs -> pr "%s: Type\n" full; List.iter (fun c -> show (String.concat "." (path @ [ c ]))) cs
              | None -> show full);
              pr "```\n\x00%s\x00" full)
        defs;
      (* fill in the descriptions *)
      let s = Buffer.contents b in
      Buffer.clear b;
      let parts = String.split_on_char '\x00' s in
      List.iteri
        (fun i p ->
          if i mod 2 = 0 then Buffer.add_string b p
          else match Hashtbl.find_opt seen p with Some { contents = _ :: _ as d } -> Buffer.add_string b ("\n" ^ String.concat "\n" d ^ "\n") | _ -> ())
        parts;
      (* the built-in functions (implemented in OCaml, so they have no source here): names and types by namespace *)
      if prelude then begin
        let builtins =
          List.filter
            (fun (n, _) -> n <> "" && n.[0] <> '#' && (not (Hashtbl.mem seen n)) && not (String.contains n '#'))
            (List.map (fun (n, (t, _, _)) -> (n, t)) (Prims.table @ !Prims.extra))
        in
        let ns n = match String.rindex_opt n '.' with Some k -> String.sub n 0 k | None -> "" in
        let builtins = List.stable_sort (fun (a, _) (b, _) -> compare (ns a, a) (ns b, b)) (List.sort_uniq compare builtins) in
        pr "\n# Built-in functions\n\nImplemented inside Rana. Their types are shown as declared.\n";
        let cur = ref None in
        List.iter
          (fun (n, t) ->
            if !cur <> Some (ns n) then (cur := Some (ns n); pr "\n## %s\n\n" (if ns n = "" then "Without a namespace" else "Namespace `" ^ ns n ^ "`"));
            pr "- `%s: %s`\n" n t)
          builtins
      end;
      print_string (Buffer.contents b);
      Buffer.clear b)
    sources;
  exit 0
