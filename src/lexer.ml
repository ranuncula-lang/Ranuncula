(* 字句解析 (仕様「字句規則」) *)
open Errors

type tok = Sym of char | Name of string | Num of Rat.t | Float of float | Str of string | Eof
type token = { tok : tok; pos : pos }

let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r'
let is_sym c = String.contains "\\:,()#" c
let is_digit c = c >= '0' && c <= '9'

(* 4つ以外の Unicode の空白文字 (White_Space) がこの位置から始まるか。始まるならそのコードポイント *)
let unicode_space_at t i =
  let d = String.get_utf_8_uchar t i in
  let cp = Uchar.to_int (Uchar.utf_decode_uchar d) in
  if Uchar.utf_decode_is_valid d
     && (cp = 0x0B || cp = 0x0C || cp = 0x85 || cp = 0xA0 || cp = 0x1680
        || (cp >= 0x2000 && cp <= 0x200A)
        || cp = 0x2028 || cp = 0x2029 || cp = 0x202F || cp = 0x205F || cp = 0x3000)
  then Some cp
  else None

let is_delim t i =
  let c = t.[i] in
  is_space c || is_sym c || c = '"' || c = ';'
  || unicode_space_at t i <> None

(* ---- 見えない文字 (仕様「見えない文字」) ---- *)
let is_invisible cp = Grapheme.in_ranges Unicode_data.invisible cp
let is_tag cp = cp >= 0xE0020 && cp <= 0xE007E

(* 識別子などの語 (位置 a から b の前まで) の中で、使えない見えない文字の位置とコードポイント。
   使えるのは絵文字の列の部品だけ: 絵文字の間の U+200D、Extended_Pictographic の直後の U+FE0F、U+1F3F4 に続くタグ列 *)
let invisible_in t a b =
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
        (* 直前が絵文字 (後ろに U+FE0F か肌の色の修飾が続いてもよい) で、直後が絵文字 *)
        let p = cp (k - 1) in
        let p = if p = 0xFE0F || (p >= 0x1F3FB && p <= 0x1F3FF) then cp (k - 2) else p in
        p >= 0 && Grapheme.is_ext_pict p && cp (k + 1) >= 0 && Grapheme.is_ext_pict (cp (k + 1))
    | 0xFE0F -> cp (k - 1) >= 0 && Grapheme.is_ext_pict (cp (k - 1)) (* 0.26 (B-3): Extended_Pictographic の直後だけ *)
    | c when is_tag c || c = 0xE007F ->
        (* U+1F3F4 の直後から続くタグ列の中 *)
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

(* ソースの先頭の BOM (EF BB BF) の長さ (仕様「ソースの文字コード」、N45)。位置は BOM を含めて数える *)
let bom_length t = if String.length t >= 3 && String.sub t 0 3 = "\xEF\xBB\xBF" then 3 else 0

(* ソースの先頭 (BOM の後) の `#!` の行はコメント (D50)。読み始める位置と、その行の終わり *)
let shebang_end t =
  let b = bom_length t in
  if String.length t >= b + 2 && t.[b] = '#' && t.[b + 1] = '!' then
    Some (b, match String.index_from_opt t b '\n' with Some k -> k | None -> String.length t)
  else None

let start_offset t = match shebang_end t with Some (_, e) -> e | None -> bom_length t

(* %n: % の後ろに 0 で始まらない10進数 *)
let valid_pct w =
  String.length w >= 2 && w.[1] >= '1' && w.[1] <= '9'
  && String.for_all is_digit (String.sub w 1 (String.length w - 1))

let read_string src start =
  let t = src.text in
  let n = String.length t in
  let b = Buffer.create 16 in
  let rec go i =
    if i >= n then syntax_err { src; off = start } (Msg.p "E0102" "unterminated string literal");
    match t.[i] with
    | '"' -> (i + 1, Buffer.contents b)
    | '\\' ->
        let bad () = syntax_err { src; off = i } (Msg.p "E0103" "invalid escape sequence (allowed: \\n \\t \\r \\\" \\\\ \\u{XXXX})") in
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
    | c -> Buffer.add_char b c; go (i + 1)
  in
  go (start + 1)

(* コメント (仕様「コメント」、D60): 文字列の外の `;` から行末まで。行末の改行は含めない *)
let skip_comment src i =
  let t = src.text in
  match String.index_from_opt t i '\n' with Some k -> k | None -> String.length t

(* internal: プレリュード用。`#` の直後に名前が続き、その後ろが `(` でなければ、内部名 `#名前` を1つの識別子とする *)
(* 最初の UTF-8 として正しくないバイトの位置 (仕様「ソースの文字コード」) *)
let first_invalid_utf8 t =
  let n = String.length t in
  let rec go i =
    if i >= n then None
    else
      let d = String.get_utf_8_uchar t i in
      if Uchar.utf_decode_is_valid d then go (i + Uchar.utf_decode_length d) else Some i
  in
  if String.is_valid_utf_8 t then None else go 0

let tokenize ?(internal = false) src =
  let t = src.text in
  let n = String.length t in
  (* UTF-8 として正しくないソースは、コメントや文字列リテラルの中も含めてエラー (N43、0.18.0) *)
  (match first_invalid_utf8 t with
  | Some i -> syntax_err { src; off = i } (Msg.p "E0104" "the source is not valid UTF-8 (byte 0x%02X)" (Char.code t.[i]))
  | None -> ());
  let toks = ref [] in
  let push tok off = toks := { tok; pos = { src; off } } :: !toks in
  let i = ref (start_offset t) in
  while !i < n do
    let c = t.[!i] in
    if is_space c then incr i
    else if unicode_space_at t !i <> None then begin
      let cp = Option.get (unicode_space_at t !i) in
      syntax_err { src; off = !i }
        (Msg.p "E0105" "U+%04X cannot be used as whitespace (whitespace is only space, tab, line feed and carriage return)" cp)
    end
    else if c = ';' then i := skip_comment src !i
    else if internal && c = '#' && !i + 1 < n && not (is_delim t (!i + 1)) && (
        let j = ref (!i + 1) in
        while !j < n && not (is_delim t !j) do incr j done;
        not (!j < n && t.[!j] = '(')) then begin
      let j = ref (!i + 1) in
      while !j < n && not (is_delim t !j) do incr j done;
      push (Name (String.sub t !i (!j - !i))) !i;
      i := !j
    end
    else if is_sym c then (push (Sym c) !i; incr i)
    else if c = '"' then (
      let j, s = read_string src !i in
      push (Str s) !i;
      i := j)
    else begin
      let j = ref !i in
      while !j < n && not (is_delim t !j) do incr j done;
      let w = String.sub t !i (!j - !i) in
      let pos = { src; off = !i } in
      (* 数字 (または - や ~ に続く数字) で始まるトークンは、数値リテラルの規則を優先する (N46) *)
      if is_digit c || ((c = '~' || c = '-') && String.length w > 1 && is_digit w.[1]) then begin
        match Numlit.parse_full w with
        | Ok (Numlit.Num q) -> push (Num q) !i
        | Ok (Numlit.Float f) -> push (Float f) !i
        | Error Numlit.Zero_denominator -> syntax_err pos (Msg.p "E0106" "number literal `%s`: the denominator of the fraction is 0" w)
        | Error Numlit.Too_big ->
            syntax_err pos
              (Msg.p "E0107" "implementation limit: the exponent of the number literal `%s` is too large (the exponent of a Num literal must be at most %d in absolute value)" w Numlit.max_exponent)
        | Error Numlit.Bad -> syntax_err pos (Msg.p "E0108" "malformed number literal `%s`" w)
      end
      else if (check_invisible src !i !j; w.[0] = '%' && not (valid_pct w)) then
        syntax_err pos (Msg.p "E0109" "`%s`: a token starting with `%%` must have the form `%%n` (a decimal number without a leading 0)" w)
      else push (Name w) !i;
      i := !j
    end
  done;
  push Eof n;
  List.rev !toks
