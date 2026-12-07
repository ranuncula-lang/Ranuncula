(* Splitting into tokens for highlighting (tokenize in the browser version)

   Tokens are split the same way as in Lexer, but it does not stop at errors and splits up to the end of the source
   (an unclosed string runs to the end; a word that is not a number form is a number).
   Positions are in bytes (from, to). Kinds:
   comment, doc-comment, string, escape, number, type, sugar, positional, wildcard, private, identifier, symbol *)

let is_upper c = c >= 'A' && c <= 'Z'

(* names in the type world: `->` and names whose last `.`-separated part starts with an ASCII capital letter *)
let is_type_name w =
  w = "->"
  ||
  let last = match String.rindex_opt w '.' with Some k -> String.sub w (k + 1) (String.length w - k - 1) | None -> w in
  last <> "" && is_upper last.[0]

let word_kind w =
  let c = w.[0] in
  if Lexer.is_digit c || ((c = '~' || c = '-') && String.length w > 1 && Lexer.is_digit w.[1]) then "number"
  else if c = '%' then "positional"
  else if w = "_" then "wildcard"
  else if c = '_' then "private"
  else if is_type_name w then "type"
  else "identifier"

(* end of the comment starting at the `;` at position i (end of line; same as Lexer.skip_comment) *)
let comment_end t i = match String.index_from_opt t i '\n' with Some k -> k | None -> String.length t

let tokenize t =
  let n = String.length t in
  let toks = ref [] in
  let push a b k = if b > a then toks := (a, b, k) :: !toks in
  let word_end i = let j = ref i in while !j < n && not (Lexer.is_delim t !j) do incr j done; !j in
  (* skip a leading BOM (not a token) *)
  let i = ref (Lexer.start_offset t) in
  (match Lexer.shebang_end t with Some (a, e) -> push a e "comment" | None -> ());
  (* in the string right after #fmt(, split out the names of {name} *)
  let fmt_next = ref false in
  while !i < n do
    let fmt = !fmt_next in
    if not (t.[!i] = '(' || Lexer.is_space t.[!i]) then fmt_next := false;
    let c = t.[!i] in
    if Lexer.is_space c then incr i
    else if Lexer.unicode_space_at t !i <> None then i := !i + Uchar.utf_decode_length (String.get_utf_8_uchar t !i)
    else if c = ';' then begin
      (* a comment starting with `;;;` is a doc-comment (picked up by rana doc; a tool convention that does not affect the meaning defined by the reference) *)
      let e = comment_end t !i in
      push !i e (if !i + 2 < n && t.[!i + 1] = ';' && t.[!i + 2] = ';' then "doc-comment" else "comment");
      i := e
    end
    else if c = '#' then begin
      (* #name( and #( are sugars. Up to before `(` is sugar *)
      let e = if !i + 1 < n && not (Lexer.is_delim t (!i + 1)) then word_end (!i + 1) else !i + 1 in
      if e < n && t.[e] = '(' then push !i e "sugar" else push !i (!i + 1) "symbol";
      if e < n && t.[e] = '(' && String.sub t !i (e - !i) = "#fmt" then fmt_next := true;
      i := (if e < n && t.[e] = '(' then e else !i + 1)
    end
    else if Lexer.is_sym c then (push !i (!i + 1) "symbol"; incr i)
    else if c = '"' then begin
      (* strings: escapes are escape, everything else string *)
      let start = ref !i in
      let j = ref (!i + 1) and fin = ref false in
      while (not !fin) && !j < n do
        match t.[!j] with
        | '"' -> incr j; fin := true
        | '\\' ->
            push !start !j "string";
            let e =
              if !j + 1 < n && t.[!j + 1] = 'u' && !j + 2 < n && t.[!j + 2] = '{' then
                match String.index_from_opt t (!j + 3) '}' with Some k when k - (!j + 3) <= 6 -> k + 1 | _ -> !j + 2
              else min n (!j + 2)
            in
            push !j e "escape";
            start := e;
            j := e
        | ('{' | '}') when fmt && !j + 1 < n && t.[!j + 1] = t.[!j] ->
            (* {{ and }} are the characters { and } *)
            push !start !j "string";
            push !j (!j + 2) "escape";
            start := !j + 2;
            j := !j + 2
        | '{' when fmt ->
            (* {name}: { and } are sugar, the name gets the kind of names *)
            push !start !j "string";
            push !j (!j + 1) "sugar";
            let k = ref (!j + 1) in
            while !k < n && not (Lexer.is_delim t !k || t.[!k] = '{' || t.[!k] = '}') do incr k done;
            if !k > !j + 1 then push (!j + 1) !k (word_kind (String.sub t (!j + 1) (!k - !j - 1)));
            if !k < n && t.[!k] = '}' then (push !k (!k + 1) "sugar"; incr k);
            start := !k;
            j := !k
        | _ -> incr j
      done;
      push !start !j "string";
      i := !j
    end
    else begin
      let e = word_end !i in
      push !i e (word_kind (String.sub t !i (e - !i)));
      i := e
    end
  done;
  List.rev !toks

(* end of the token starting at off (used for diagnostic ranges). Inside a token or on whitespace, just that character *)
let token_end t off =
  let n = String.length t in
  if off >= n then n
  else
    match List.find_opt (fun (a, _, _) -> a = off) (tokenize t) with
    | Some (_, b, _) -> b
    | None -> off + max 1 (Uchar.utf_decode_length (String.get_utf_8_uchar t off))
