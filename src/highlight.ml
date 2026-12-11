(* Splitting into tokens for highlighting (tokenize in the browser version, the REPL and the LSP)

   Tokens are split the same way as in Lexer, but it does not stop at errors and splits up to the end of the source
   (an unclosed string runs to the end; a word that is not a number form is a number).
   Positions are in bytes (from, to). Kinds:
   comment, doc-comment, string, escape, interpolation, number, keyword, type, sugar, wildcard, private, identifier, symbol *)

let is_upper c = c >= 'A' && c <= 'Z'

(* names in the type world: `->` and names whose last `.`-separated part starts with an ASCII capital letter *)
let is_type_name w =
  w = "->"
  ||
  let last = match String.rindex_opt w '.' with Some k -> String.sub w (k + 1) (String.length w - k - 1) | None -> w in
  last <> "" && is_upper last.[0]

let word_kind w =
  let c = w.[0] in
  if Lexer.is_digit c || (c = '-' && String.length w > 1 && Lexer.is_digit w.[1]) then "number"
  else if List.mem w Lexer.keywords then "keyword"
  else if w = "->" || w = "<-" || w = "|" || w = ".." || w = "..=" || w = "." then "symbol"
  else if w = "_" then "wildcard"
  else if c = '_' then "private"
  else if is_type_name w then "type"
  else "identifier"

(* end of the comment starting at the `;` at position i (end of line) *)
let comment_end t i = match String.index_from_opt t i '\n' with Some k -> k | None -> String.length t

let tokenize t =
  let n = String.length t in
  let toks = ref [] in
  let push a b k = if b > a then toks := (a, b, k) :: !toks in
  let word_end i = let j = ref i in while !j < n && not (Lexer.is_delim t !j) do incr j done; !j in
  (* a word split as Lexer does: `..`, `..=`, the `.` of a lambda (`\x.`, `\x.body`) and `1..5` *)
  let rec words w off =
    let len = String.length w in
    let digit c = Lexer.is_digit c in
    let upper_start s = s <> "" && (is_upper s.[0] || (String.length s > 1 && s.[0] = '_' && is_upper s.[1])) in
    let split k = words (String.sub w 0 k) off; words (String.sub w k (len - k)) (off + k) in
    if len = 0 then ()
    else if w = "." || w = ".." || w = "..=" then push off (off + len) "symbol"
    else if len > 3 && String.sub w 0 3 = "..=" then (push off (off + 3) "symbol"; words (String.sub w 3 (len - 3)) (off + 3))
    else if len > 2 && String.sub w 0 2 = ".." then (push off (off + 2) "symbol"; words (String.sub w 2 (len - 2)) (off + 2))
    else if (digit w.[0] || (w.[0] = '-' && len > 1 && digit w.[1])) && (match String.index_opt w '.' with Some k -> k + 1 < len && w.[k + 1] = '.' | None -> false) then
      split (String.index w '.')
    else if w.[len - 1] = '.' && len > 1 && w.[0] <> '#' && not (digit w.[0] || w.[0] = '-') then (
      words (String.sub w 0 (len - 1)) off; push (off + len - 1) (off + len) "symbol")
    else if w.[0] = '.' then (push off (off + 1) "symbol"; words (String.sub w 1 (len - 1)) (off + 1))
    else if (not (digit w.[0])) && w.[0] <> '-' && w.[0] <> '#' && String.contains w '.' && not (upper_start w) then split (String.index w '.')
    else push off (off + len) (word_kind w)
  in
  (* code from i; with interp, stop at the `)` that closes an interpolation `\(` (depth 0) and return its offset *)
  let rec code i ~interp =
    let i = ref i and depth = ref 0 and stop = ref None in
    while !stop = None && !i < n do
      let c = t.[!i] in
      if Lexer.is_space c then incr i
      else if c = ',' then (push !i (!i + 1) "symbol"; incr i)
      else if Lexer.unicode_space_at t !i <> None then i := !i + Uchar.utf_decode_length (String.get_utf_8_uchar t !i)
      else if c = ';' then begin
        (* a comment starting with `;;;` is a doc-comment (picked up by rana doc and the LSP) *)
        let e = comment_end t !i in
        push !i e (if !i + 2 < n && t.[!i + 1] = ';' && t.[!i + 2] = ';' then "doc-comment" else "comment");
        i := e
      end
      else if c = '"' then i := string !i
      else if c = ')' && interp && !depth = 0 then stop := Some !i
      else if c = '{' || c = '(' || c = '[' then (push !i (!i + 1) "symbol"; incr depth; incr i)
      else if c = '}' || c = ')' || c = ']' then (push !i (!i + 1) "symbol"; decr depth; incr i)
      else if String.contains ":\\@" c then (push !i (!i + 1) "symbol"; incr i)
      else begin
        let e = word_end !i in
        let e = if e = !i then !i + 1 else e in
        let w = String.sub t !i (e - !i) in
        if w = "%" && e < n && t.[e] = '{' then (push !i (e + 1) "sugar"; incr depth; i := e + 1)
        else if (w = "#record" || w = "#copy" || w = "#re") && e < n && t.[e] = '(' then (push !i (e + 1) "sugar"; incr depth; i := e + 1)
        else (words w !i; i := e)
      end
    done;
    match !stop with Some k -> k | None -> n
  (* a string starting at the double quote at position i; returns the position after it *)
  and string i =
    let start = ref i in
    let rec go j =
      if j >= n then (push !start n "string"; n)
      else
        match t.[j] with
        | '"' -> push !start (j + 1) "string"; j + 1
        | '\\' when j + 1 < n && t.[j + 1] = '(' ->
            push !start j "string";
            push j (j + 2) "interpolation";
            let close = code (j + 2) ~interp:true in
            if close < n then (push close (close + 1) "interpolation"; start := close + 1; go (close + 1)) else n
        | '\\' ->
            push !start j "string";
            let e =
              if j + 2 < n && t.[j + 1] = 'u' && t.[j + 2] = '{' then
                (match String.index_from_opt t (j + 3) '}' with Some k -> k + 1 | None -> min n (j + 2))
              else min n (j + 2)
            in
            push j e "escape";
            start := e;
            go e
        | _ -> go (j + 1)
    in
    go (i + 1)
  in
  let i = Lexer.start_offset t in
  (match Lexer.shebang_end t with Some (a, e) -> push a e "comment" | None -> ());
  ignore (code i ~interp:false);
  List.rev !toks

(* end of the token starting at off (used for diagnostic ranges). Inside a token or on whitespace, just that character *)
let token_end t off =
  let n = String.length t in
  if off >= n then n
  else
    match List.find_opt (fun (a, _, _) -> a = off) (tokenize t) with
    | Some (_, b, _) -> b
    | None -> off + max 1 (Uchar.utf_decode_length (String.get_utf_8_uchar t off))
