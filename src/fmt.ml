(* rana fmt: source formatter (a tool; it does not change the meaning of a program)

   The tokens and the line breaks of the source are kept (no line break is added or removed, except blank lines); only the
   spaces between tokens and the indentation change. A source with a syntax error, such as a missing `,`, is not formatted.
   Rules (specification 0.10 "Tools"):
   - One space between tokens on a line. No space right after an opening bracket (`(` `[` `%{` `#record(` `#copy(` `#re(`),
     right before a closing bracket, right after `\`, `@` and the `!` of a strict field, and before `:`, `,` and the `.` that ends the parameters of a
     lambda. One space after `:`, `,` and that `.` (`\x. body`). A `{ }` of a block has one space inside (`{ a: 1, + a 1, }`);
     the `{ }` of an effect row has none (`Eff {Io (Fail Error)} a`). After `..` a space is kept only if one was written.
   - At most one blank line is kept. Blank lines at the start and at the end of the file are removed.
   - Indentation is only for the eye and goes 2 per level (A48). In a block (the file, `{ }`, `do { }`, a namespace,
     `project { }`, `effect { }`) a line that starts an item is indented 2 more than the line with the `{` (0 directly in the
     file); a line that continues an item is indented 2 more than that. Inside `( )`, `#record( )`, `#copy( )`, `#re( )` and an
     effect row a line is indented 2 more than the line with the opening bracket. Inside `[ ]` and `%{ }`, when the first
     element is on the line of the opening bracket, the following lines are aligned with it; otherwise they are indented 2 more.
     A line that starts with a closing bracket gets the indent of the line with the opening bracket.
   - A comment on its own line gets the indent of the next line of code. The spaces before a trailing comment are kept.
   - String literals (with their `\( )` interpolations) are kept as written. A leading BOM and `#!` line are kept.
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

type kind = Word | Open | Close | Comma | Colon | Glue (* `\`, `@` and `!`: no space after *) | LamDot (* `.` after lambda parameters *) | Str | Comment

(* a token, the number of line breaks before it, the number of spaces before it on its line and its column in the source (code points) *)
type tk = { k : kind; s : string; nl : int; sp : int; c : int }

let scan text start =
  let n = String.length text in
  let src = Errors.make_source "fmt" text in
  let toks = ref [] in
  let i = ref start and nl = ref 0 and sp = ref 0 in
  let line_start = ref (let k = ref start in while !k > 0 && text.[!k - 1] <> '\n' do decr k done; !k) in
  (* C6: the column is counted on from the last token of the same line, so a long line costs linear time *)
  let col_pos = ref (-1) and col_val = ref 0 in
  let column j =
    if !col_pos < !line_start || !col_pos > j then (col_pos := !line_start; col_val := 0);
    for k = !col_pos to j - 1 do if Char.code text.[k] land 0xC0 <> 0x80 then incr col_val done;
    col_pos := j;
    !col_val
  in
  (* lambda parameters: the depth of brackets where a `\` was seen, until its `.` *)
  let depth = ref 0 and lam = ref None in
  let push_at j k s = toks := { k; s; nl = !nl; sp = !sp; c = column j } :: !toks; nl := 0; sp := 0 in
  let push k s = push_at !i k s in
  let word_end j = let k = ref j in while !k < n && not (Lexer.is_delim text !k) do incr k done; !k in
  while !i < n do
    let c = text.[!i] in
    if c = '\n' then (incr nl; sp := 0; incr i; line_start := !i)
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
    else if c = '(' || c = '[' || c = '{' then (push Open (String.make 1 c); incr depth; incr i)
    else if c = ')' || c = ']' || c = '}' then (push Close (String.make 1 c); decr depth; incr i)
    else if c = ',' then (push Comma ","; incr i)
    else if c = ':' then (push Colon ":"; incr i)
    else if c = '\\' || c = '@' then ((if c = '\\' then lam := Some !depth); push Glue (String.make 1 c); incr i)
    else begin
      let e = word_end !i in
      let w = String.sub text !i (e - !i) in
      if w = "!" then (push Glue w; i := e) (* the mark of a strict field (A62): `!(List Num)` *)
      else if (w = "%" && e < n && text.[e] = '{') || ((w = "#record" || w = "#copy" || w = "#re") && e < n && text.[e] = '(') then (
        push Open (w ^ String.make 1 text.[e]);
        incr depth;
        i := e + 1)
      else
        match (!lam, String.index_opt w '.') with
        | Some d, Some k when d = !depth ->
            (* the `.` that ends the parameters of a lambda; the rest of the word is the start of the body *)
            if k > 0 then push Word (String.sub w 0 k);
            push_at (!i + k) LamDot ".";
            lam := None;
            i := !i + k + 1
        | _ -> push Word w; i := e
    end
  done;
  Array.of_list (List.rev !toks)

(* a bracket that is open: the indent of its line, its kind, the column of its first element (for `[ ]` and `%{ }`), and for
   blocks whether the next token starts an item and the indent of items *)
type fkind = Block | Row | Br
type frame = { ind : int; kind : fkind; mutable align : int option; items : int; mutable at_item : bool }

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
  let stack = ref [ { ind = 0; kind = Block; align = None; items = 0; at_item = true } ] in
  let top () = List.hd !stack in
  (* the indent of a line starting with the token t *)
  let indent_of t =
    let f = top () in
    if t.k = Close then f.ind
    else
      match f.kind with
      | Block -> if f.at_item then f.items else f.items + 2
      | Row -> f.ind + 2
      | Br -> (match f.align with Some c -> c | None -> f.ind + 2)
  in
  let space p t =
    let f = top () in
    if t.k = Comment then String.make (max 1 t.sp) ' '
    else if p.k = Open && t.k = Close then ""
    else if p.k = Open then (if p.s = "{" && f.kind = Block then " " else "")
    else if p.k = Glue then ""
    else if t.k = Close then (if t.s = "}" && f.kind = Block then " " else "")
    else if t.k = Comma || t.k = Colon || t.k = LamDot then ""
    else if p.k = Word && ((p.s = ".." || p.s = "~") && t.sp = 0) then ""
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
          match next (idx + 1) with Some c -> indent_of c | None -> indent_of t
        else indent_of t
      in
      if idx > 0 || shebang then Buffer.add_string b (String.make (max 1 (min t.nl 2)) '\n');
      Buffer.add_string b (String.make ind ' ');
      col := ind;
      line_ind := ind
    end
    else put (space toks.(idx - 1) t);
    put t.s;
    let f = top () in
    (match t.k with
    | Comment -> ()
    | Comma -> if f.kind = Block then f.at_item <- true
    | Close -> ()
    | _ -> if f.kind = Block then f.at_item <- false);
    match t.k with
    | Open ->
        let row = t.s = "{" && idx > 0 && (let p = toks.(idx - 1) in p.k = Word && (p.s = "Eff" || (String.length p.s > 4 && String.sub p.s (String.length p.s - 4) 4 = ".Eff"))) in
        let kind = if row then Row else if t.s = "{" then Block else Br in
        let align =
          if (t.s = "[" || t.s = "%{") && idx + 1 < n && toks.(idx + 1).nl = 0 && toks.(idx + 1).k <> Comment && toks.(idx + 1).k <> Close then Some !col
          else None
        in
        stack := { ind = !line_ind; kind; align; items = !line_ind + 2; at_item = true } :: !stack
    | Close -> (match !stack with _ :: (_ :: _ as r) -> stack := r | _ -> ())
    | _ -> ()
  done;
  if n > 0 then Buffer.add_char b '\n';
  Buffer.contents b
