(* rana fmt: source formatter (a tool; it does not change the meaning of a program)

   The tokens and the line breaks of the source are kept; only the spaces between tokens and the indentation change.
   Rules:
   - One space between tokens on a line. No space right after an opening bracket (`(` `[` `{` `%{` `#record(` `#copy(` `#re(`),
     right before a closing bracket, right after `\`, `@` and `..`, and before `:` and `,`. One space after `:` and `,`.
     A `,` stays where it was written (reference 0.2 "Tools").
   - At most one blank line is kept. Blank lines at the start and at the end of the file are removed.
   - Indentation. Directly in a file, a namespace or a `{ }` (where a line break separates bindings), a line starts at the indent of
     the block; a line that continues the previous one (it starts with `where`, `derive`, `deprecated`, `|>`, `>>` or `|`) is indented
     2 more than the line it continues. Inside `( )`, `#record( )`, `#copy( )` and `#re( )` a line is indented 2 more than the line
     with the opening bracket. Inside `[ ]` and `%{ }`, when the first element is on the line of the opening bracket, the
     following lines are aligned with the first element (parallel elements); otherwise they are indented 2 more.
     A line that starts with a closing bracket gets the indent of the line with the opening bracket.
   - A comment on its own line gets the indent of the next line of code. The spaces before a trailing comment are kept.
   - String literals (with their `{ }` interpolations) are kept as written. A leading BOM and `#!` line are kept.
   - Columns are counted per grapheme cluster; a cluster containing an East_Asian_Width W or F character counts as 2. *)

(* display width per grapheme cluster *)
let width s =
  if String.for_all (fun c -> Char.code c < 0x80) s then String.length s
  else
    let cps = Grapheme.decode s in
    List.fold_left
      (fun acc (a, b) ->
        let wide = ref false in
        Array.iter (fun (cp, off) -> if off >= a && off < b && Grapheme.in_ranges Unicode_data.east_asian_wide cp then wide := true) cps;
        acc + if !wide then 2 else 1)
      0 (Grapheme.clusters s)

type kind = Word | Open | Close | Comma | Colon | Glue (* `\` and `@`: no space after *) | Str | Comment

(* a token, the number of line breaks before it and the number of spaces before it on its line *)
type tk = { k : kind; s : string; nl : int; sp : int }

let continues s = List.mem s [ "where"; "derive"; "deprecated"; "|>"; ">>"; "|" ]

let scan text start =
  let n = String.length text in
  let src = Errors.make_source "fmt" text in
  let toks = ref [] in
  let i = ref start and nl = ref 0 and sp = ref 0 in
  let push k s = toks := { k; s; nl = !nl; sp = !sp } :: !toks; nl := 0; sp := 0 in
  let word_end j = let k = ref j in while !k < n && not (Lexer.is_delim text !k) do incr k done; !k in
  while !i < n do
    let c = text.[!i] in
    if c = '\n' then (incr nl; sp := 0; incr i)
    else if c = ' ' || c = '\t' || c = '\r' then (incr sp; incr i)
    else if c = ';' then begin
      let e = match String.index_from_opt text !i '\n' with Some k -> k | None -> n in
      let s = String.sub text !i (e - !i) in
      let k = ref (String.length s) in
      while !k > 0 && (s.[!k - 1] = ' ' || s.[!k - 1] = '\t' || s.[!k - 1] = '\r') do decr k done;
      push Comment (String.sub s 0 !k);
      i := e
    end
    else if c = '"' then begin
      let e, _ = Lexer.read_string ~internal:false src !i in
      push Str (String.sub text !i (e - !i));
      i := e
    end
    else if c = '(' || c = '[' || c = '{' then (push Open (String.make 1 c); incr i)
    else if c = ')' || c = ']' || c = '}' then (push Close (String.make 1 c); incr i)
    else if c = ',' then (push Comma ","; incr i)
    else if c = ':' then (push Colon ":"; incr i)
    else if c = '\\' || c = '@' then (push Glue (String.make 1 c); incr i)
    else begin
      let e = word_end !i in
      let w = String.sub text !i (e - !i) in
      if (w = "%" && e < n && text.[e] = '{') || ((w = "#record" || w = "#copy" || w = "#re") && e < n && text.[e] = '(') then (
        push Open (w ^ String.make 1 text.[e]);
        i := e + 1)
      else (push Word w; i := e)
    end
  done;
  Array.of_list (List.rev !toks)

(* a bracket that is open: the indent of its line, whether line breaks separate bindings in it, the column of its first element
   (for `[ ]` and `%{ }`) and the indent of the current statement (for blocks) *)
type frame = { ind : int; block : bool; mutable align : int option; mutable stmt : int; opener : string }

let format text =
  let start = Lexer.start_offset text in
  let toks = scan text start in
  let n = Array.length toks in
  let b = Buffer.create (String.length text + 64) in
  Buffer.add_string b (String.sub text 0 start);
  let col = ref 0 and line_ind = ref 0 in
  let put s =
    Buffer.add_string b s;
    match String.rindex_opt s '\n' with
    | Some k -> col := width (String.sub s (k + 1) (String.length s - k - 1))
    | None -> col := !col + width s
  in
  let stack = ref [ { ind = 0; block = true; align = None; stmt = 0; opener = "" } ] in
  let top () = List.hd !stack in
  (* the indent of a line of the bracket that starts with an ordinary token *)
  let inner f = if f.block then (if f.opener = "" then 0 else f.ind + 2) else match f.align with Some c -> c | None -> f.ind + 2 in
  (* the indent of a line starting with the token t *)
  let indent_of t =
    let f = top () in
    if t.k = Close then f.ind else if f.block && t.k = Word && continues t.s then f.stmt + 2 else inner f
  in
  let space p t =
    if t.k = Comment then String.make (max 1 t.sp) ' '
    else if p.k = Open || p.k = Glue then ""
    else if t.k = Close || t.k = Comma || t.k = Colon then ""
    else if p.k = Word && (p.s = ".." || (p.s = "~" && t.sp = 0)) then ""
    else " "
  in
  let shebang = Lexer.shebang_end text <> None in
  for idx = 0 to n - 1 do
    let t = toks.(idx) in
    if idx = 0 || t.nl > 0 then begin
      let ind =
        if t.k = Comment then
          (* a comment on its own line: the indent of the next line of code *)
          let rec next j = if j >= n then None else if toks.(j).k = Comment then next (j + 1) else Some toks.(j) in
          match next (idx + 1) with Some c when c.k <> Close -> indent_of c | _ -> inner (top ())
        else begin
          let ind = indent_of t in
          let f = top () in
          if f.block && t.k <> Close && not (t.k = Word && continues t.s) then f.stmt <- ind;
          ind
        end
      in
      if idx > 0 || shebang then Buffer.add_string b (String.make (max 1 (min t.nl 2)) '\n');
      Buffer.add_string b (String.make ind ' ');
      col := ind;
      line_ind := ind
    end
    else put (space toks.(idx - 1) t);
    put t.s;
    match t.k with
    | Open ->
        let block = t.s = "{" in
        let align =
          if (t.s = "[" || t.s = "%{") && idx + 1 < n && toks.(idx + 1).nl = 0 && toks.(idx + 1).k <> Comment && toks.(idx + 1).k <> Close then Some !col
          else None
        in
        stack := { ind = !line_ind; block; align; stmt = !line_ind + 2; opener = t.s } :: !stack
    | Close -> (match !stack with _ :: (_ :: _ as r) -> stack := r | _ -> ())
    | _ -> ()
  done;
  if n > 0 then Buffer.add_char b '\n';
  Buffer.contents b
