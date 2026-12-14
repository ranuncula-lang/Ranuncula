(* tool commands (outside the reference): rana fmt, rana repl, rana doc *)

open Ranuncula

let read_file f = In_channel.with_open_bin f In_channel.input_all

(* command-line errors: print "error [E0801]: ..." and exit with code 2 *)
let cli_error ?usage (m : Msg.t) =
  prerr_endline (Printf.sprintf "%s [%s]: %s" ("error") m.code (Errors.safe ~keep_tab:false m.text));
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
    (* B2: nesting too deep for the parser or the formatter is E0601, as in rana check *)
    match parse_check name text; Fmt.format text with
    | out -> out
    | exception Errors.Error (k, msg, pos) -> prerr_endline (Errors.render k msg pos); exit 2
    | exception Stack_overflow -> prerr_endline (Errors.render Errors.Syntax (Driver.nesting_limit_msg ()) None); exit 2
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
   - Several lines are read as one input only while a bracket, a string or an interpolation `\(` is open (S2). A line of
     only spaces does nothing, and an earlier input is never run again
   - An input is parsed on its own before it is wrapped, so it cannot close or break the wrapping (A3); diagnostics point
     into the text the user wrote
   - :type expr prints the type, :defs the remembered definitions, :reset drops them, :quit (or end of input) quits *)

let entry_name = "repl-input"

(* depth of unclosed brackets (not counting inside strings and comments). max_int if a string is not closed *)
(* whether the input is still open: a bracket, a string or an interpolation `\(` in a string is not closed (S2, D2).
   A closing bracket without a match is left to the parser (it is a syntax error) *)
let scan_brackets text =
  let n = String.length text in
  (* frames: `P` a bracket, `S` a string, `I` an interpolation inside a string, each with its offset *)
  let stack = ref [] and i = ref 0 and unmatched = ref None in
  while !i < n do
    let c = text.[!i] in
    (match !stack with
    | (`S, _) :: rest ->
        if c = '\\' && !i + 1 < n && text.[!i + 1] = '(' then (stack := (`I, !i) :: !stack; incr i)
        else if c = '\\' then incr i
        else if c = '"' then stack := rest
    | st -> (
        match c with
        | '"' -> stack := (`S, !i) :: st
        | ';' -> while !i + 1 < n && text.[!i + 1] <> '\n' do incr i done
        | '(' | '[' | '{' -> stack := (`P, !i) :: st
        | ')' | ']' | '}' -> (
            match st with ((`P | `I), _) :: rest -> stack := rest | _ -> if !unmatched = None then unmatched := Some !i)
        | _ -> ()));
    incr i
  done;
  ((match !stack with (_, off) :: _ -> Some off | [] -> None), !unmatched)

(* the offset of the innermost bracket, string or interpolation left open *)
let open_at text = fst (scan_brackets text)
let input_open text = open_at text <> None

(* the last token of the input that is not the end (None if the input cannot be read into tokens) *)
let last_token input =
  match Lexer.tokenize (Errors.make_source "<repl>" input) with
  | toks -> List.fold_left (fun acc (t : Lexer.token) -> if t.tok = Lexer.Eof then acc else Some t) None toks
  | exception Errors.Error _ -> None

(* the input with `,` after its last item (the REPL accepts an input without it). The `,` goes on a new line,
   so that a comment at the end of the input does not hide it *)
let with_comma input =
  match last_token input with
  | Some { tok = Lexer.Comma; _ } -> input
  | Some _ -> input ^ "\n,"
  | None -> if String.trim input = "" then input else input ^ "\n,"

(* an expression input without its final `,` *)
let without_comma input =
  match last_token input with Some { tok = Lexer.Comma; pos; _ } -> String.sub input 0 pos.off | _ -> input

(* what an input is, read on its own before anything is wrapped around it (A3):
   definitions (with the names they define), one expression, or a syntax error in the input *)
let classify input =
  let at off = Some { Errors.src = Errors.make_source "<repl>" input; off } in
  match scan_brackets input with
  | _, Some off -> `Error (Errors.Syntax, Msg.p "E0809" "this `%c` closes no bracket" input.[off], at off)
  | Some off, None ->
      `Error
        ( Errors.Syntax,
          Msg.p "E0808" "the input ends before this bracket, string or `\\(` is closed",
          at off )
  | None, None ->
  let text = with_comma input in
  let src = Errors.make_source "<repl>" text in
  match
    let toks = Lexer.tokenize src in
    Syntax.reset_types ();
    Syntax.collect_types toks;
    Syntax.parse_source ~exprs:true toks
  with
  | exception Errors.Error (k, m, p) ->
      (* a position in the `,` added after the input is the end of the input *)
      let n = ref (String.length input) in
      while !n > 0 && Lexer.is_space input.[!n - 1] do decr n done;
      let n = !n in
      let p = Option.map (fun (q : Errors.pos) -> if q.src.name = "<repl>" && q.off >= n then { Errors.src = Errors.make_source "<repl>" input; off = n } else q) p in
      `Error (k, m, p)
  | [ Syntax.IExpr _ ] -> `Expr
  | items -> (
      let names =
        List.map
          (function
            | Syntax.IValue (n, _, _, _) | Syntax.IAnn (n, _, _, _, _) | Syntax.IImpl (n, _, _, _) -> Ok [ n ]
            | Syntax.IType d -> Ok (d.tname :: List.map (fun (c : Syntax.ctor) -> c.cname) d.tctors)
            | Syntax.IEffect d -> Ok (d.ename :: List.map (fun (o, _, _) -> o) d.eops)
            | Syntax.IAlias (n, _, _, _, _) | Syntax.INs (n, _, _) | Syntax.INsAlias (n, _, _, _) -> Ok [ n ]
            | Syntax.IDestr _ -> Ok []
            | (Syntax.IProject _ | Syntax.IExpr _) as it -> Error (Syntax.item_pos it))
          items
      in
      match List.find_map (function Error p -> Some p | Ok _ -> None) names with
      | Some p ->
          `Error
            ( Errors.Syntax,
              Msg.p "E0806" "an input is either one expression or a sequence of definitions (`project { }` and expressions among definitions are not accepted)",
              Some p )
      | None -> if items = [] then `Empty else `Defs (List.sort_uniq compare (List.concat_map (function Ok l -> l | Error _ -> []) names)))

(* names defined by the input (None if it is not a sequence of definitions) *)
let defined_names input = match classify input with `Defs names -> Some names | _ -> None

(* one REPL session: eval takes one input and returns whether it succeeded (raises Exit for :quit) *)
let last_error_kind : Errors.kind option ref = ref None
let once = ref false (* rana -e: Io.exit ends rana with its code *)

let session () =
  let defs : (string list * string) list ref = ref [] in
  let shown = Hashtbl.create 16 in
  (* the program for an input, and the parts of it that the user wrote (offset, text; the newest first) *)
  let program body =
    let b = Buffer.create 256 and segs = ref [] in
    let user t = segs := (Buffer.length b, t) :: !segs; Buffer.add_string b t in
    List.iter (fun (_, d) -> user d; Buffer.add_char b '\n') !defs;
    (match body with
    | `Defs -> ()
    | `Type e -> Buffer.add_string b (entry_name ^ ": (\n"); user (without_comma e); Buffer.add_string b "\n),\n"
    | `Run e ->
        Buffer.add_string b (Printf.sprintf "project { entry: Main.%s, },\n%s: (\n" entry_name entry_name);
        user (without_comma e);
        Buffer.add_string b "\n),\n");
    (Buffer.contents b, !segs)
  in
  (* a position in the program, as a position in the input the user wrote. A position in the text added around the input
     is the start of the newest input *)
  let remap segs (p : Errors.pos) =
    if p.src.name <> "<repl>" then Some p
    else
      let at (st, t) off = { Errors.src = Errors.make_source "<repl>" t; off = off - st } in
      match List.find_opt (fun (st, t) -> p.off >= st && p.off <= st + String.length t) segs with
      | Some seg -> Some (at seg p.off)
      | None -> (
          match segs with
          | (st, t) :: _ ->
              let k = ref 0 in
              while !k < String.length t && Lexer.is_space t.[!k] do incr k done;
              Some (at (st, t) (st + !k))
          | [] -> None)
  in
  let warn segs =
    List.iter
      (fun (p, m) ->
        let w = Errors.render Errors.Warning m (remap segs p) in
        if not (Hashtbl.mem shown w) then (Hashtbl.replace shown w (); prerr_endline w))
      !Driver.warning_list
  in
  let run mode (src, segs) =
    match Driver.run_sources ~mode ~single:true [ ("<repl>", src) ] with
    | out -> warn segs; Ok out
    | exception Prims.Exit_code c -> warn segs; Driver.io_ran := false; if !once then (flush stdout; exit c); Ok (Printf.sprintf "[exit %d]" c)
    | exception Errors.Error (k, msg, pos) ->
        warn segs;
        last_error_kind := Some k;
        Errors.related := List.filter_map (fun (q, n) -> Option.map (fun q -> (q, n)) (remap segs q)) !Errors.related;
        Error (Errors.render k msg (Option.bind pos (remap segs)))
    | exception (Stack_overflow | Out_of_memory) -> last_error_kind := Some Errors.Runtime; Error (Errors.render Errors.Runtime (Msg.p "R0001" "out of memory") None)
  in
  let syntax_error (k, m, p) = last_error_kind := Some k; Errors.related := []; prerr_endline (Errors.render k m p); false in
  let eval input =
    let t = String.trim input in
    if t = "" then true
    else if t = ":quit" || t = ":q" then raise Exit
    else if t = ":defs" then (List.iter (fun (_, d) -> print_endline d) !defs; true)
    else if t = ":reset" then (defs := []; print_endline ";; definitions cleared"; true)
    else if t = ":help" then (print_endline ";; expr: evaluate and print (run it if Io) / name: expr: define / :type expr / :defs / :reset / :quit"; true)
    else if String.length t > 6 && String.sub t 0 6 = ":type " then (
      let e = String.sub t 6 (String.length t - 6) in
      match classify e with
      | `Error err -> syntax_error err
      | `Defs _ | `Empty ->
          syntax_error (Errors.Syntax, Msg.p "E0807" "`:type` takes one expression", None)
      | `Expr -> (
          match run Driver.Check (program (`Type e)) with
          | Ok out ->
              let key = "Main." ^ entry_name ^ ": " in
              let k = String.length key in
              let line = List.find_opt (fun l -> String.length l > k && String.sub l 0 k = key) (String.split_on_char '\n' out) in
              print_endline (match line with Some l -> String.sub l k (String.length l - k) | None -> out);
              true
          | Error e -> prerr_endline e; false))
    else
      match classify input with
      | `Error ((_, m, _) as err) when List.mem m.Msg.code Driver.s4_codes -> (
          (* checked with the definitions, so that the hint of S4 (wrap the right side in parentheses) can be given *)
          let old = !defs in
          defs := old @ [ ([], with_comma input) ];
          let r = run Driver.Check (program `Defs) in
          defs := old;
          match r with Error e when !Driver.s4_hinted -> prerr_endline e; false | _ -> syntax_error err)
      | `Error err -> syntax_error err
      | `Empty -> true
      | `Defs names -> (
          let old = !defs in
          defs := List.filter (fun (ns, _) -> not (List.exists (fun n -> List.mem n names) ns)) old @ [ (names, with_comma input) ];
          match run Driver.Check (program `Defs) with
          | Ok _ -> print_endline (";; " ^ String.concat " " names); true
          | Error e -> defs := old; prerr_endline e; false)
      | `Expr -> (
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
  let rec loop buf =
    print_string (if buf = "" then "rana> " else "....> ");
    flush stdout;
    match In_channel.input_line stdin with
    | None -> if buf <> "" then (try ignore (eval buf) with Exit -> ())
    | Some line ->
        if buf = "" && String.trim line = "" then loop ""
        else
          let text = if buf = "" then line else buf ^ "\n" ^ line in
          if input_open text then loop text else (match eval text with _ -> loop "" | exception Exit -> ())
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
  (* `libs` paths start from the folder of the program (A60) *)
  (match files with f :: _ when not prelude -> Extern.base_dir := Filename.dirname f | _ -> ());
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
  (* the files of the libraries are documented after the program's own files (A60) *)
  let lib_sources = if prelude then [] else List.map (fun (n, p) -> (n, try read_file p with Sys_error _ -> "")) !Driver.lib_files in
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
              let show ?(ctor = false) full =
                (* a constructor with the name of its type: its `Type` line is already printed *)
                let ts = List.filter (fun t -> not (ctor && t = "Type")) (types full) in
                match ts with [] -> pr "%s\n" full | ts -> List.iter (fun t -> pr "%s: %s\n" full t) ts
              in
              (match ctor_names with
              | Some cs -> pr "%s: Type\n" full; List.iter (fun c -> show ~ctor:true (String.concat "." (path @ [ c ]))) cs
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
    (sources @ lib_sources);
  exit 0
