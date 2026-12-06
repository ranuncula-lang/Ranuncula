(* rana fmt: ソースの整形 (道具。仕様の意味には関わらない)

   規則:
   - トークンの間の空白は 1 つにする。`(` の直後と `)` の直前には空白を置かない。
   - 改行は元のソースのものを保つ (空行は 1 つまで)。改行した後の字下げは、括弧を開いた行の字下げ + 2。
     括弧を閉じる `)` が行の先頭にあれば、括弧を開いた行の字下げに揃える。
   - 並列の要素を持つ構文糖 (#case のアーム、#pipe #pipef #then #io の段、#list #array #set の要素、
     #map の組、#new #copy のフィールド、#sum のコンストラクタ) は、要素が 2 つ以上なら 1 要素ずつ改行し、
     2 つ目以降を最初の要素の列に揃える。break = false なら改行を足さない (元の改行の位置で揃える)。
   - 列の幅は書記素クラスタごとに数え、East_Asian_Width が W か F の文字を含むものを 2 とする。
   - コメントはすべて保つ。行末のコメントの前の空白の数も保つ。先頭の BOM と `#!` の行はそのまま。
   トークンの並びと構文糖の `#名前(` の形は変えないので、構文木は変わらない。 *)

type node = Atom of string | Comment of string | Group of string * item list * int
(* nl: この項目の前の改行の数、sp: 同じ行のときの前の空白の数 (行末のコメントに使う) *)
and item = { nl : int; sp : int; node : node }

(* 書記素クラスタごとの表示の幅 *)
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

(* ---- 読み取り ---- *)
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

(* トークンの並びを木にする。最後の値は、閉じる `)` の前の改行の数 (トップレベルでは末尾の改行) *)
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

(* ---- 並列の要素 ---- *)
let is_comment it = match it.node with Comment _ -> true | _ -> false

(* 並列の要素の前に置く、コメントでない項目の数 (並列の要素を持たない構文糖なら None) *)
let head_count prefix items =
  match prefix with
  | "#case" | "#new" | "#copy" -> Some 1
  | "#pipe" | "#pipef" | "#then" | "#io" | "#list" | "#array" | "#set" | "#bytes" | "#map" -> Some 0
  | "#sum" ->
      (* 末尾に続く括弧 (コンストラクタ) の前まで *)
      let code = List.filter (fun it -> not (is_comment it)) items in
      let rec trailing = function
        | { node = Group ("", _, _); _ } :: r -> 1 + trailing r
        | _ -> 0
      in
      Some (List.length code - trailing (List.rev code))
  | _ -> None

(* ---- 書き出し ---- *)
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
  (* first: 括弧の直後 (またはファイルの先頭) の項目 *)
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
            let brk = break && n_el >= 2 in
            let seen = ref 0 and ec = ref (-1) and first = ref true in
            List.iter
              (fun it ->
                let in_el = !seen >= h in
                if not in_el then sep it ~first:!first ~ind:ci
                else if !ec < 0 then begin
                  (* 最初の要素 (または要素の前のコメント)。break なら改行を足さず、元の改行も詰める *)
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
  (* トップレベル。最初の項目の前は、#! の行があればその後ろの改行を保ち (空行は 1 つまで)、なければ何も置かない *)
  let shebang = Lexer.shebang_end text <> None in
  List.iteri
    (fun k it ->
      if k > 0 then sep it ~first:false ~ind:0 else if shebang then newline it.nl 0;
      node it.node)
    tree;
  if Buffer.length b > 0 then Buffer.add_char b '\n';
  Buffer.contents b
