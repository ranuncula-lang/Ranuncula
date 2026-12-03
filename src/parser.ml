(* 構文解析 (仕様「文法」)

     expr    = binding , expr | apply
     binding = \ type... | name : expr
     apply   = atom atom...
     atom    = name | number | string | ( expr )

   `,` は「まだ `,` を受け取っていない束縛のうち一番内側のもの」が受け取る。
   束縛の右辺を先に再帰下降で解析すると、この規則がそのまま実現できる。 *)
open Errors
open Lexer

type num = NInt of int64 | NFloat of float

type expr =
  | Var of string * pos
  | Num of num * pos
  | Str of string * pos
  | App of expr * expr list * pos
  | Lam of expr list * expr * pos
  | Bind of string * expr * expr * pos
  (* atom の位置の糖構文 #名前( ... ) と #( ... )。型検査の前に展開する。
     各要素の bool は「括弧の中身が2つ以上の atom からなる関数適用」かどうか (#pipe の段の判定に使う) *)
  | Sugar of string option * (expr * bool) list * pos
  (* 束縛の位置の糖構文 #sum(型の名前 : [\ Type... ,] (名前 atom の並び) ...) , 本体 *)
  | SumDef of sum_def * expr * pos

and sum_def = {
  sname : string;
  sname_pos : pos;
  sparams : expr list option; (* \ の後ろの atom の並び *)
  sctors : (string * pos * expr list) list;
}

let pos_of = function
  | Var (_, p) | Num (_, p) | Str (_, p) | App (_, _, p) | Lam (_, _, p) | Bind (_, _, _, p) | Sugar (_, _, p)
  | SumDef (_, _, p) ->
      p

(* 式の先頭トークンが名前ならその名前 (括弧は読み飛ばす) *)
let rec first_name = function
  | Var (n, _) -> Some n
  | App (f, _, _) -> first_name f
  | Bind (n, _, _, _) -> Some n
  | _ -> None

let tok_text = function
  | Sym c -> String.make 1 c
  | Name s -> s
  | Int i -> Int64.to_string i
  | Float f -> string_of_float f
  | Str s -> "\"" ^ s ^ "\""
  | Eof -> "終端"

let parse_tokens toks =
  let toks = Array.of_list toks in
  let i = ref 0 in
  let peek k = toks.(min (!i + k) (Array.length toks - 1)) in
  let next () = let t = toks.(!i) in incr i; t in
  let is_sym t c = t.tok = Sym c in
  let atom_start t =
    match t.tok with Name _ | Int _ | Float _ | Str _ | Sym '(' | Sym '#' -> true | _ -> false
  in
  (* 直前に終わった parse_apply が2つ以上の atom を読んだか *)
  let last_multi = ref false in
  let expect_close (opening : token) what =
    let c = next () in
    if is_sym c ',' then syntax_err c.pos "`,` の左に束縛以外の式があります";
    if c.tok = Eof then syntax_err opening.pos (Printf.sprintf "%s の `(` に対応する `)` がありません" what);
    if not (is_sym c ')') then syntax_err c.pos "`)` が必要です"
  in
  (* # の後ろ: 名前と ( が空白なしで続くこと *)
  let sugar_head (t : token) =
    let adjacent (a : token) (b : token) len = b.pos.off = a.pos.off + len in
    match ((peek 0).tok, (peek 1).tok) with
    | Name n, Sym '(' when adjacent t (peek 0) 1 && adjacent (peek 0) (peek 1) (String.length n) ->
        ignore (next ());
        ignore (next ());
        Some n
    | Sym '(', _ when adjacent t (peek 0) 1 -> ignore (next ()); None
    | _ -> syntax_err t.pos "`#` の直後に、空白を置かずに糖構文の名前と `(` を書いてください (例: `#list(1 2)`)"
  in
  let is_sum_start () =
    is_sym (peek 0) '#' && (peek 1).tok = Name "sum" && is_sym (peek 2) '('
    && (peek 1).pos.off = (peek 0).pos.off + 1 && (peek 2).pos.off = (peek 1).pos.off + 3
  in
  let rec parse_expr () =
    let t = peek 0 in
    match t.tok with
    | Sym '\\' ->
        ignore (next ());
        let types = ref [] in
        while not (is_sym (peek 0) ',') do
          if (peek 0).tok = Eof then syntax_err t.pos "`\\` に対応する `,` がありません";
          types := parse_atom () :: !types
        done;
        if !types = [] then syntax_err t.pos "`\\` の後ろに引数の型が1つもありません";
        ignore (next ());
        let body = parse_expr () in
        Lam (List.rev !types, body, t.pos)
    | Name name when is_sym (peek 1) ':' ->
        if name = "_" then syntax_err t.pos "`_` は予約された記号なので、定義の名前にできません";
        if name.[0] = '%' then syntax_err t.pos (Printf.sprintf "`%s` は位置による参照なので、定義の名前にできません" name);
        ignore (next ());
        ignore (next ());
        let rhs = parse_expr () in
        let c = peek 0 in
        if not (is_sym c ',') then syntax_err c.pos (Printf.sprintf "束縛 `%s :` に対応する `,` がありません" name);
        ignore (next ());
        let body = parse_expr () in
        Bind (name, rhs, body, t.pos)
    | Sym '#' when is_sum_start () ->
        ignore (next ());
        ignore (sugar_head t);
        let def = parse_sum t in
        let c = peek 0 in
        if not (is_sym c ',') then syntax_err c.pos "`#sum( ... )` の後ろに `,` が必要です";
        ignore (next ());
        let body = parse_expr () in
        SumDef (def, body, t.pos)
    | _ -> parse_apply ()
  (* #sum の括弧の中: 型の名前 : [\ atom... ,] (名前 atom の並び) ... *)
  and parse_sum (t : token) =
    let nt = next () in
    let sname = match nt.tok with Name n -> n | _ -> syntax_err nt.pos "`#sum` の括弧の中は `型の名前 : ...` で始めてください" in
    let c = next () in
    if not (is_sym c ':') then syntax_err c.pos "`#sum` の型の名前の後ろに `:` が必要です";
    let sparams =
      if is_sym (peek 0) '\\' then begin
        ignore (next ());
        let ps = ref [] in
        while not (is_sym (peek 0) ',') do
          if (peek 0).tok = Eof then syntax_err t.pos "`\\` に対応する `,` がありません";
          ps := parse_atom () :: !ps
        done;
        ignore (next ());
        Some (List.rev !ps)
      end
      else None
    in
    let ctors = ref [] in
    while not (is_sym (peek 0) ')') do
      let o = next () in
      if o.tok = Eof then syntax_err t.pos "`#sum` の `(` に対応する `)` がありません";
      if not (is_sym o '(') then syntax_err o.pos "コンストラクタは `(名前 型...)` の形で書いてください";
      let n = next () in
      let cname = match n.tok with Name x -> x | _ -> syntax_err n.pos "コンストラクタの名前が必要です" in
      let fields = ref [] in
      while not (is_sym (peek 0) ')') do
        if (peek 0).tok = Eof then syntax_err o.pos "コンストラクタの `(` に対応する `)` がありません";
        fields := parse_atom () :: !fields
      done;
      ignore (next ());
      ctors := (cname, n.pos, List.rev !fields) :: !ctors
    done;
    ignore (next ());
    { sname; sname_pos = nt.pos; sparams; sctors = List.rev !ctors }
  and parse_apply () =
    let head = parse_atom () in
    let args = ref [] in
    while atom_start (peek 0) do
      (match (peek 0).tok with
      | Name _ when is_sym (peek 1) ':' -> syntax_err (peek 0).pos "関数適用の途中に束縛 `名前 :` は置けません"
      | _ -> ());
      args := parse_atom () :: !args
    done;
    last_multi := !args <> [];
    if !args = [] then head else App (head, List.rev !args, pos_of head)
  and parse_atom () = fst (parse_atom_flag ())
  (* atom と、それが「括弧の中身が2つ以上の atom からなる関数適用」かどうか *)
  and parse_atom_flag () =
    let t = next () in
    match t.tok with
    | Name n -> (Var (n, t.pos), false)
    | Int v -> (Num (NInt v, t.pos), false)
    | Float v -> (Num (NFloat v, t.pos), false)
    | Str s -> (Str (s, t.pos), false)
    | Sym '(' ->
        last_multi := false;
        let e = parse_expr () in
        let multi = (match e with App _ -> !last_multi | _ -> false) in
        expect_close t "括弧";
        (e, multi)
    | Sym '#' ->
        let name = sugar_head t in
        if name = Some "sum" then syntax_err t.pos "`#sum` は束縛の位置 (`#sum( ... ) , 式`) にだけ置けます";
        let items = ref [] in
        while not (is_sym (peek 0) ')') do
          if (peek 0).tok = Eof then syntax_err t.pos "糖構文の `(` に対応する `)` がありません";
          items := parse_atom_flag () :: !items
        done;
        ignore (next ());
        (Sugar (name, List.rev !items, t.pos), false)
    | Eof -> syntax_err t.pos "式が途中で終わっています"
    | tk -> syntax_err t.pos (Printf.sprintf "ここに `%s` は置けません (式が必要です)" (tok_text tk))
  in
  let e = parse_expr () in
  let t = peek 0 in
  if is_sym t ',' then syntax_err t.pos "`,` の左に束縛以外の式があります";
  if t.tok <> Eof then syntax_err t.pos (Printf.sprintf "予期しないトークン `%s` です" (tok_text t.tok));
  e

let parse src = parse_tokens (tokenize src)
