(* rana fmt: source formatter (a tool; it does not affect the meaning defined by the reference)

   Rules:
   - One space between tokens. No space right after `(` or right before `)`.
   - Line breaks of the original source are kept (at most one blank line). After a line break, the indent is the indent of the line that opened the bracket + 2.
     A closing `)` at the start of a line is aligned with the indent of the line that opened the bracket.
   - Sugars with parallel elements (#case arms, #pipe #pipef #then #io stages, #list #array #set elements,
     #map pairs, #new #copy fields, #sum constructors) put one element per line when there are 2 or more,
     and align the 2nd and later elements with the column of the first. With break = false no line breaks are added (only aligned at the original breaks).
     The elements of #bytes never get added line breaks: the original breaks are kept and aligned as with break = false.
   - Column widths are counted per grapheme cluster; a cluster containing an East_Asian_Width W or F character counts as 2.
   - All comments are kept, including the number of spaces before a trailing comment. A leading BOM and `#!` line are kept as is.
   The token sequence and the `#name(` form of sugars are unchanged, so the syntax tree does not change. *)

type node = Atom of string | Comment of string | Group of string * item list * int
(* nl: number of line breaks before this item, sp: number of spaces before it on the same line (used for trailing comments) *)
and item = { nl : int; sp : int; node : node }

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

(* ---- reading ---- *)
type tk = TAtom of string | TOpen of string | TClose | TComment of string

let scan text start =
  let n = String.length text in
  let src = Errors.make_source "fmt" text in
  let toks = ref [] in
  let i = ref start and nl = ref 0 and sp = ref 0 in
  let push t = toks := (t, !nl, !sp) :: !toks; nl := 0; sp := 0 in
  let word_end j = let k = ref j in while !k < n && not (Lexer.is_delim text !k) do incr k done; !k in
  while !i < n do
    let c = text.[!i] in
    if c = '\n' then (incr nl; sp := 0; incr i)
    else if c = ' ' || c = '\t' || c = '\r' then (incr sp; incr i)
    else if c = ';' then begin
      let e = Lexer.skip_comment src !i in
      let s = String.sub text !i (e - !i) in
      let k = ref (String.length s) in
      while !k > 0 && (s.[!k - 1] = ' ' || s.[!k - 1] = '\t' || s.[!k - 1] = '\r') do decr k done;
      push (TComment (String.sub s 0 !k));
      i := e
    end
    else if c = '#' then begin
      if !i + 1 < n && text.[!i + 1] = '(' then (push (TOpen "#"); i := !i + 2)
      else if !i + 1 < n && not (Lexer.is_delim text (!i + 1)) then begin
        let e = word_end (!i + 1) in
        let w = String.sub text !i (e - !i) in
        if e < n && text.[e] = '(' then (push (TOpen w); i := e + 1) else (push (TAtom w); i := e)
      end
      else (push (TAtom "#"); incr i)
    end
    else if c = '(' then (push (TOpen ""); incr i)
    else if c = ')' then (push TClose; incr i)
    else if Lexer.is_sym c then (push (TAtom (String.make 1 c)); incr i)
    else if c = '"' then begin
      let e, _ = Lexer.read_string src !i in
      push (TAtom (String.sub text !i (e - !i)));
      i := e
    end
    else begin
      let e = word_end !i in
      push (TAtom (String.sub text !i (e - !i)));
      i := e
    end
  done;
  (Array.of_list (List.rev !toks), !nl)

(* Turn the token sequence into a tree. The last value is the number of line breaks before the closing `)` (at top level, the trailing line breaks) *)
let build toks =
  let pos = ref 0 in
  let rec items () =
    let acc = ref [] in
    let close_nl = ref 0 and fin = ref false in
    while (not !fin) && !pos < Array.length toks do
      let t, nl, sp = toks.(!pos) in
      incr pos;
      match t with
      | TClose -> close_nl := nl; fin := true
      | TAtom s -> acc := { nl; sp; node = Atom s } :: !acc
      | TComment s -> acc := { nl; sp; node = Comment s } :: !acc
      | TOpen p ->
          let its, cn = items () in
          acc := { nl; sp; node = Group (p, its, cn) } :: !acc
    done;
    (List.rev !acc, !close_nl)
  in
  fst (items ())

(* ---- parallel elements ---- *)
let is_comment it = match it.node with Comment _ -> true | _ -> false

(* Number of non-comment items placed before the parallel elements (None for a sugar without parallel elements) *)
let head_count prefix items =
  match prefix with
  | "#case" | "#new" | "#copy" -> Some 1
  | "#pipe" | "#pipef" | "#then" | "#io" | "#list" | "#array" | "#set" | "#bytes" | "#map" -> Some 0
  | "#sum" ->
      (* up to the trailing brackets (constructors) *)
      let code = List.filter (fun it -> not (is_comment it)) items in
      let rec trailing = function
        | { node = Group ("", _, _); _ } :: r -> 1 + trailing r
        | _ -> 0
      in
      Some (List.length code - trailing (List.rev code))
  | _ -> None

(* ---- writing ---- *)
let format ?(break = true) text =
  let start = Lexer.start_offset text in
  let toks, _ = scan text start in
  let tree = build toks in
  let b = Buffer.create (String.length text + 64) in
  let col = ref 0 and line_ind = ref 0 in
  let put s =
    Buffer.add_string b s;
    match String.rindex_opt s '\n' with
    | Some k -> col := width (String.sub s (k + 1) (String.length s - k - 1))
    | None -> col := !col + width s
  in
  let newline n ind =
    for _ = 1 to max 1 (min n 2) do Buffer.add_char b '\n' done;
    Buffer.add_string b (String.make ind ' ');
    col := ind;
    line_ind := ind
  in
  let preamble = String.sub text 0 start in
  Buffer.add_string b preamble;
  let after_comment = ref false in
  (* first: the item right after the bracket (or at the start of the file) *)
  let sep it ~first ~ind =
    if it.nl > 0 || !after_comment then newline it.nl ind
    else if not first then put (if is_comment it then String.make (max 1 it.sp) ' ' else " ")
  in
  let rec node = function
    | Atom s -> put s; after_comment := false
    | Comment s -> put s; after_comment := true
    | Group (prefix, items, close_nl) ->
        let open_ind = !line_ind in
        put (prefix ^ "(");
        after_comment := false;
        let ci = open_ind + 2 in
        (match head_count prefix items with
        | Some h ->
            let n_el = List.length (List.filter (fun it -> not (is_comment it)) items) - h in
            (* #bytes elements keep their original line breaks (0.28); no breaks are added *)
            let brk = break && n_el >= 2 && prefix <> "#bytes" in
            let seen = ref 0 and ec = ref (-1) and first = ref true in
            List.iter
              (fun it ->
                let in_el = !seen >= h in
                if not in_el then sep it ~first:!first ~ind:ci
                else if !ec < 0 then begin
                  (* the first element (or a comment before the elements). With break, no line break is added and original breaks are removed *)
                  if !after_comment then newline 1 ci
                  else if it.nl > 0 && not brk then newline it.nl ci
                  else if not !first then put (if is_comment it then String.make (max 1 it.sp) ' ' else " ");
                  if not (is_comment it) then ec := !col
                end
                else if !after_comment || (is_comment it && it.nl > 0) then newline it.nl !ec
                else if is_comment it then put (String.make (max 1 it.sp) ' ')
                else if brk || it.nl > 0 then newline it.nl !ec
                else put " ";
                node it.node;
                if not (is_comment it) then incr seen;
                first := false)
              items;
            if !after_comment || ((not brk) && close_nl > 0) then newline close_nl open_ind
        | None ->
            List.iteri (fun k it -> sep it ~first:(k = 0) ~ind:ci; node it.node) items;
            if !after_comment || close_nl > 0 then newline close_nl open_ind);
        put ")";
        after_comment := false
  in
  (* Top level. Before the first item: if there is a #! line, keep the line breaks after it (at most one blank line); otherwise nothing *)
  let shebang = Lexer.shebang_end text <> None in
  List.iteri
    (fun k it ->
      if k > 0 then sep it ~first:false ~ind:0 else if shebang then newline it.nl 0;
      node it.node)
    tree;
  if Buffer.length b > 0 then Buffer.add_char b '\n';
  Buffer.contents b
