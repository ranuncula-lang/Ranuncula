(* Lexical analysis (Ranuncula 0.11, "Lexical rules" and "Separating items" (A48))

   - `;` starts a comment up to the end of the line.
   - Whitespace is a space, a tab and a line break (LF or CRLF). Line breaks and indentation have no meaning.
   - Blocks are { } (values, namespaces, do, project, effect) and the file itself. `,` directly inside a block ends an item
     (a Comma token). Inside ( ) [ ] %{ } #record( #copy( #re( `,` is an error; inside the `{ }` of an effect row the parser
     reports it.
   - Strings may contain interpolations \( expression ): the code inside is lexed up to the matching `)` (Interp parts). *)
open Errors

type tok =
  | Name of string (* lowercase, uppercase, symbol and full names; `_` alone *)
  | Kw of string (* reserved words *)
  | Sym of string (* \ . -> <- | .. ..= @ : , ( ) { } [ ] %{ #record( #copy( #re( *)
  | Num of Rat.t
  | Float of float
  | Str of string
  | Interp of part list
  | Comma (* `,` that ends an item of a block *)
  | Eof

and part = PText of string | PCode of token list * int (* tokens of the code and the offset of `\(` *)

and token = { tok : tok; pos : pos; line_start : bool (* first token on its physical line *); stop : int (* offset after the token *) }

let keywords = [ "type"; "alias"; "case"; "if"; "where"; "has"; "derive"; "deprecated"; "do"; "project"; "extern"; "effect"; "handle"; "resume" ]

(* List.mem would compare with the polymorphic compare; a string match is much faster for every word of the source *)
let is_keyword = function
  | "type" | "alias" | "case" | "if" | "where" | "has" | "derive" | "deprecated" | "do" | "project" | "extern" | "effect" | "handle" | "resume" -> true
  | _ -> false

let () = assert (List.for_all is_keyword keywords)

let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r'
let is_digit c = c >= '0' && c <= '9'

let unicode_space_at t i =
  let d = String.get_utf_8_uchar t i in
  let cp = Uchar.to_int (Uchar.utf_decode_uchar d) in
  if Uchar.utf_decode_is_valid d
     && (cp = 0x0B || cp = 0x0C || cp = 0x85 || cp = 0xA0 || cp = 0x1680
        || (cp >= 0x2000 && cp <= 0x200A)
        || cp = 0x2028 || cp = 0x2029 || cp = 0x202F || cp = 0x205F || cp = 0x3000)
  then Some cp
  else None

(* ---- invisible characters (reference "Invisible characters") ---- *)
let is_invisible cp = Grapheme.in_ranges Unicode_data.invisible cp
let is_tag cp = cp >= 0xE0020 && cp <= 0xE007E

(* Position and code point of a disallowed invisible character inside a word such as an identifier (from position a up to b).
   Only parts of emoji sequences are allowed: U+200D between emoji, U+FE0F right after Extended_Pictographic, and the tag sequence after U+1F3F4 *)
let rec printable_ascii t i b = i >= b || (let c = Char.code (String.unsafe_get t i) in c > 0x20 && c < 0x7F && printable_ascii t (i + 1) b)

let invisible_in t a b =
  (* fast path: printable ASCII has no invisible characters (Unicode_data.invisible starts with U+0000-U+0020 and U+007F) *)
  if printable_ascii t a b then None else
  let cps = ref [] in
  let i = ref a in
  while !i < b do
    let d = String.get_utf_8_uchar t !i in
    cps := (!i, Uchar.to_int (Uchar.utf_decode_uchar d)) :: !cps;
    i := !i + Uchar.utf_decode_length d
  done;
  let cps = Array.of_list (List.rev !cps) in
  let n = Array.length cps in
  let cp k = if k >= 0 && k < n then snd cps.(k) else -1 in
  let allowed k =
    match cp k with
    | 0x200D ->
        (* the previous character is an emoji (optionally followed by U+FE0F or a skin tone modifier) and the next is an emoji *)
        let p = cp (k - 1) in
        let p = if p = 0xFE0F || (p >= 0x1F3FB && p <= 0x1F3FF) then cp (k - 2) else p in
        p >= 0 && Grapheme.is_ext_pict p && cp (k + 1) >= 0 && Grapheme.is_ext_pict (cp (k + 1))
    | 0xFE0F -> cp (k - 1) >= 0 && Grapheme.is_ext_pict (cp (k - 1)) (* 0.26 (B-3): only right after Extended_Pictographic *)
    | c when is_tag c || c = 0xE007F ->
        (* inside a tag sequence that follows U+1F3F4 *)
        let j = ref (k - 1) in
        while !j >= 0 && is_tag (cp !j) do decr j done;
        cp !j = 0x1F3F4
    | _ -> false
  in
  let rec go k = if k >= n then None else if is_invisible (cp k) && not (allowed k) then Some cps.(k) else go (k + 1) in
  go 0

let check_invisible src a b =
  match invisible_in src.text a b with
  | Some (off, cp) -> syntax_err { src; off } (Msg.p "E0101" "the invisible character U+%04X cannot be used in an identifier" cp)
  | None -> ()

(* length of a BOM (EF BB BF) at the start of the source (reference "Source encoding", N45). Positions count the BOM *)
let bom_length t = if String.length t >= 3 && String.sub t 0 3 = "\xEF\xBB\xBF" then 3 else 0

(* A `#!` line at the start of the source (after the BOM) is a comment (D50). The position to start reading and the end of that line *)
let shebang_end t =
  let b = bom_length t in
  if String.length t >= b + 2 && t.[b] = '#' && t.[b + 1] = '!' then
    Some (b, match String.index_from_opt t b '\n' with Some k -> k | None -> String.length t)
  else None

let start_offset t = match shebang_end t with Some (_, e) -> e | None -> bom_length t


let first_invalid_utf8 t =
  let n = String.length t in
  let rec go i =
    if i >= n then None
    else
      let d = String.get_utf_8_uchar t i in
      if Uchar.utf_decode_is_valid d then go (i + Uchar.utf_decode_length d) else Some i
  in
  if String.is_valid_utf_8 t then None else go 0


let is_delim t i =
  let c = t.[i] in
  match c with
  | ' ' | '\t' | '\n' | '\r' | '(' | ')' | '[' | ']' | '{' | '}' | '"' | ';' | ',' | ':' | '\\' | '@' -> true
  | _ -> is_space c || ((Char.code c >= 0x80 || c = '\x0B' || c = '\x0C') && unicode_space_at t i <> None)

(* comments found while lexing: (start offset, end offset). Used by rana fmt and the doc tools *)
let comments : (int * int) list ref = ref []

let removed_sugars =
  [ ("#ns", "Name: { }"); ("#sum", "type"); ("#case", "case"); ("#list", "[ ]"); ("#array", "Array.of [ ]"); ("#map", "%{ }");
    ("#set", "Set.of [ ]"); ("#bytes", "Bytes.of [ ]"); ("#fmt", "\"... \\(x) ...\""); ("#pipe", "|>"); ("#pipef", "|>");
    ("#then", "do { }"); ("#io", "do { }"); ("#as", "Alias: Full.Name"); ("#new", "#record( )"); ("#derive", "a `derive` line");
    ("#deprecated", "a `deprecated` line"); ("#extern", "extern"); ("#project", "project { }") ]

let closes = function Sym (")" | "]" | "}") -> true | _ -> false

(* Lex from offset start. With interp = true, stop at the `)` that closes the interpolation `\(` and return its offset *)
let rec lex ?(internal = false) ~interp src start =
  let t = src.text in
  let n = String.length t in
  let toks = ref [] in
  (* bracket stack: blocks, where `,` ends an item, and brackets, where `,` is an error *)
  let stack : [ `Block | `Br ] list ref = ref [ (if interp then `Br else `Block) ] in
  let line_has_tok = ref false in
  let push tok off stop =
    toks := { tok; pos = { src; off }; line_start = not !line_has_tok; stop } :: !toks;
    line_has_tok := true
  in
  let open_ brace = stack := (if brace then `Block else `Br) :: !stack in
  let close () = match !stack with _ :: (_ :: _ as r) -> stack := r | _ -> () in
  let i = ref start in
  let finished = ref None in
  let rec word_tokens w off =
    let pos = { src; off } in
    let len = String.length w in
    let upper_start s = s <> "" && ((s.[0] >= 'A' && s.[0] <= 'Z') || (String.length s > 1 && s.[0] = '_' && s.[1] >= 'A' && s.[1] <= 'Z')) in
    if w = "->" || w = "<-" || w = "|" || w = ".." || w = "..=" || w = "." then push (Sym w) off (off + len)
    else if len > 3 && String.sub w 0 3 = "..=" then (push (Sym "..=") off (off + 3); word_tokens (String.sub w 3 (len - 3)) (off + 3))
    else if len > 2 && String.sub w 0 2 = ".." then (push (Sym "..") off (off + 2); word_tokens (String.sub w 2 (len - 2)) (off + 2))
    else if (is_digit w.[0] || (w.[0] = '-' && len > 1 && is_digit w.[1])) && (match String.index_opt w '.' with Some k -> k + 1 < len && w.[k + 1] = '.' | None -> false) then begin
      (* 1..5 is 1, .., 5 *)
      let k = String.index w '.' in
      word_tokens (String.sub w 0 k) off;
      word_tokens (String.sub w k (len - k)) (off + k)
    end
    else if w.[len - 1] = '.' && len > 1 && w.[0] <> '#' && not (is_digit w.[0] || w.[0] = '-') then (
      (* `\x y. body`: a `.` right after the last parameter ends the parameters *)
      word_tokens (String.sub w 0 (len - 1)) off; push (Sym ".") (off + len - 1) (off + len))
    else if w.[0] = '.' then (push (Sym ".") off (off + 1); word_tokens (String.sub w 1 (len - 1)) (off + 1))
    else if w.[0] = '!' && (len = 1 || not (String.contains "+-*/=<>!&|^%~?." w.[1])) then (
      (* `!` before the type of a constructor field (A62); `!=` and other symbol names stay names *)
      push (Sym "!") off (off + 1);
      if len > 1 then word_tokens (String.sub w 1 (len - 1)) (off + 1))
    else if (not (is_digit w.[0])) && w.[0] <> '-' && w.[0] <> '#' && String.contains w '.' && not (upper_start w) then begin
      (* `\x.body`: a lowercase name followed by `.` *)
      let k = String.index w '.' in
      word_tokens (String.sub w 0 k) off;
      word_tokens (String.sub w k (len - k)) (off + k)
    end
    else if len > 1 && w.[0] = '~' then (push (Name "~") off (off + 1); word_tokens (String.sub w 1 (len - 1)) (off + 1))
    else if is_digit w.[0] && (match String.split_on_char '.' w with [ _; _; _ ] as l -> List.for_all (fun x -> x <> "" && String.for_all is_digit x) l | _ -> false) then
      (* the version form 0.8.1: only the value of `spec` in project { } (checked by the parser) *)
      push (Name w) off (off + len)
    else if is_digit w.[0] || (w.[0] = '-' && len > 1 && is_digit w.[1]) then begin
      match Numlit.parse_full w with
      | Ok (Numlit.Num q) -> push (Num q) off (off + len)
      | Ok (Numlit.Float f) -> push (Float f) off (off + len)
      | Error Numlit.Zero_denominator -> syntax_err pos (Msg.p "E0106" "number literal `%s`: the denominator of the fraction is 0" w)
      | Error Numlit.Too_big ->
          syntax_err pos
            (Msg.p "E0107" "implementation limit: the exponent of the number literal `%s` is too large (the exponent of a Num literal must be at most %d in absolute value)" w Numlit.max_exponent)
      | Error Numlit.Bad -> syntax_err pos (Msg.p "E0108" "malformed number literal `%s`" w)
    end
    else if is_keyword w then push (Kw w) off (off + len)
    else begin
      check_invisible src off (off + len);
      if w = ">>" then
        syntax_err pos (Msg.p "E0127" "`>>` is not part of Ranuncula 0.11: write `|>` or a lambda (`f >> g` is `\\x. x |> f |> g`)");
      if w.[0] = '%' && not internal then
        syntax_err pos (Msg.p "E0114" "`%s`: positional references `%%n` are not part of Ranuncula 0.11 (name the parameters)" w);
      if w.[0] = '#' && not internal then begin
        match List.assoc_opt w removed_sugars with
        | Some repl -> syntax_err pos (Msg.p "E0110" "`%s` is not part of Ranuncula 0.11 (use %s)" w repl)
        | None -> syntax_err pos (Msg.p "E0111" "`%s`: `#` can only start `#record(`, `#copy(` and `#re(`" w)
      end;
      if String.contains w '.' && w.[0] <> '#' && List.exists (fun s -> s = "") (String.split_on_char '.' w) then
        syntax_err pos (Msg.p "E0112" "malformed full name `%s` (write names joined by single `.`)" w);
      push (Name w) off (off + len)
    end
  in
  while !finished = None && !i < n do
    let c = t.[!i] in
    if c = '\n' then begin
      line_has_tok := false;
      incr i
    end
    else if c = '\r' && not (!i + 1 < n && t.[!i + 1] = '\n') then
      syntax_err { src; off = !i } (Msg.p "E0120" "a carriage return (U+000D) must be followed by a line feed (whitespace is only space, tab and line break)")
    else if is_space c then incr i
    else if c = ',' then begin
      (match !stack with
      | `Block :: _ -> push Comma !i (!i + 1)
      | _ ->
          syntax_err { src; off = !i }
            (Msg.p "E0117" "`,` cannot be used inside brackets (separate elements with spaces, and wrap applications in parentheses)"));
      incr i
    end
    else if unicode_space_at t !i <> None then begin
      let cp = Option.get (unicode_space_at t !i) in
      syntax_err { src; off = !i }
        (Msg.p "E0105" "U+%04X cannot be used as whitespace (whitespace is only space, tab and line break)" cp)
    end
    else if c = ';' then begin
      let e = match String.index_from_opt t !i '\n' with Some k -> k | None -> n in
      if not interp then comments := (!i, e) :: !comments;
      i := e
    end
    else if c = '"' then begin
      let j, tok = read_string ~internal src !i in
      push tok !i j;
      i := j
    end
    else if c = '(' || c = '[' then (push (Sym (String.make 1 c)) !i (!i + 1); open_ false; incr i)
    else if c = '{' then (push (Sym "{") !i (!i + 1); open_ true; incr i)
    else if c = ')' && interp && List.length !stack = 1 then finished := Some !i
    else if c = ')' || c = ']' || c = '}' then (push (Sym (String.make 1 c)) !i (!i + 1); close (); incr i)
    else if c = ':' || c = '\\' || c = '@' then (push (Sym (String.make 1 c)) !i (!i + 1); incr i)
    else begin
      let j = ref !i in
      while !j < n && not (is_delim t !j) do incr j done;
      let w = String.sub t !i (!j - !i) in
      if w = "%" && !j < n && t.[!j] = '{' then (push (Sym "%{") !i (!j + 1); open_ false; i := !j + 1)
      else if (w = "#record" || w = "#copy" || w = "#re") && !j < n && t.[!j] = '(' then (
        push (Sym (w ^ "(")) !i (!j + 1); open_ false; i := !j + 1)
      else (word_tokens w !i; i := !j)
    end
  done;
  if interp && !finished = None then syntax_err { src; off = start - 2 } (Msg.p "E0122" "unclosed `\\(` in a string (write a literal `\\(` as `\\\\(`)");
  if interp && !toks = [] then syntax_err { src; off = start - 2 } (Msg.p "E0121" "`\\()` in a string is empty (write an expression inside)");
  let stop = match !finished with Some k -> k | None -> n in
  push Eof stop stop;
  (List.rev !toks, stop)

(* string literals with escapes and interpolations *)
and read_string ~internal src start =
  let t = src.text in
  let n = String.length t in
  let b = Buffer.create 16 in
  let parts = ref [] in
  let flush () = if Buffer.length b > 0 then parts := PText (Buffer.contents b) :: !parts; Buffer.clear b in
  let rec go i =
    if i >= n then syntax_err { src; off = start } (Msg.p "E0102" "unterminated string literal");
    match t.[i] with
    | '"' -> i + 1
    | '\\' when i + 1 < n && t.[i + 1] = '(' ->
        flush ();
        let toks, close =
          try lex ~internal ~interp:true src (i + 2)
          with Error (_, { Msg.code = "E0102"; _ }, _) ->
            (* a string inside the interpolation ran to the end: the `\(` is not closed *)
            syntax_err { src; off = i } (Msg.p "E0122" "unclosed `\\(` in a string (write a literal `\\(` as `\\\\(`)")
        in
        parts := PCode (toks, i) :: !parts;
        go (close + 1)
    | '\\' ->
        let bad () = syntax_err { src; off = i } (Msg.p "E0103" "invalid escape sequence (allowed: \\n \\t \\r \\\" \\\\ \\u{XXXX}, and \\( for an interpolation)") in
        if i + 1 >= n then bad ();
        (match t.[i + 1] with
        | 'n' -> Buffer.add_char b '\n'; go (i + 2)
        | 't' -> Buffer.add_char b '\t'; go (i + 2)
        | 'r' -> Buffer.add_char b '\r'; go (i + 2)
        | '"' -> Buffer.add_char b '"'; go (i + 2)
        | '\\' -> Buffer.add_char b '\\'; go (i + 2)
        | 'u' when i + 2 < n && t.[i + 2] = '{' -> (
            match String.index_from_opt t (i + 3) '}' with
            | Some k when k - (i + 3) >= 1 && k - (i + 3) <= 6 -> (
                match int_of_string_opt ("0x" ^ String.sub t (i + 3) (k - i - 3)) with
                | Some cp when Uchar.is_valid cp ->
                    Buffer.add_utf_8_uchar b (Uchar.of_int cp);
                    go (k + 1)
                | _ -> bad ())
            | _ -> bad ())
        | _ -> bad ())
    (* a line break in the source is one LF in the value, also when the source uses CRLF (S1) *)
    | '\r' when i + 1 < n && t.[i + 1] = '\n' -> Buffer.add_char b '\n'; go (i + 2)
    | '\r' ->
        syntax_err { src; off = i }
          (Msg.p "E0120" "a carriage return (U+000D) must be followed by a line feed (whitespace is only space, tab and line break)")
    | c -> Buffer.add_char b c; go (i + 1)
  in
  let j = go (start + 1) in
  flush ();
  let parts = List.rev !parts in
  if List.for_all (function PText _ -> true | PCode _ -> false) parts then
    (j, Str (String.concat "" (List.map (function PText s -> s | PCode _ -> "") parts)))
  else (j, Interp parts)

let tokenize ?(internal = false) src =
  let t = src.text in
  (match first_invalid_utf8 t with
  | Some i -> syntax_err { src; off = i } (Msg.p "E0104" "the source is not valid UTF-8 (byte 0x%02X)" (Char.code t.[i]))
  | None -> ());
  comments := [];
  let toks, _ = lex ~internal ~interp:false src (start_offset t) in
  toks

(* text of a token, for messages *)
let tok_text = function
  | Name s | Kw s | Sym s -> s
  | Num q -> Num.to_text q
  | Float f -> Printf.sprintf "%g" f
  | Str _ | Interp _ -> "string"
  | Comma -> ","
  | Eof -> "end of input"
