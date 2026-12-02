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
  | Sugar of string option * expr list * pos (* #名前( ... ) と #( ... )。型検査の前に展開する *)

let pos_of = function
  | Var (_, p) | Num (_, p) | Str (_, p) | App (_, _, p) | Lam (_, _, p) | Bind (_, _, _, p) | Sugar (_, _, p) -> p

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
        ignore (next ());
        ignore (next ());
        let rhs = parse_expr () in
        let c = peek 0 in
        if not (is_sym c ',') then syntax_err c.pos (Printf.sprintf "束縛 `%s :` に対応する `,` がありません" name);
        ignore (next ());
        let body = parse_expr () in
        Bind (name, rhs, body, t.pos)
    | _ -> parse_apply ()
  and parse_apply () =
    let head = parse_atom () in
    let args = ref [] in
    while atom_start (peek 0) do
      (match (peek 0).tok with
      | Name _ when is_sym (peek 1) ':' -> syntax_err (peek 0).pos "関数適用の途中に束縛 `名前 :` は置けません"
      | _ -> ());
      args := parse_atom () :: !args
    done;
    if !args = [] then head else App (head, List.rev !args, pos_of head)
  and parse_atom () =
    let t = next () in
    match t.tok with
    | Name n -> Var (n, t.pos)
    | Int v -> Num (NInt v, t.pos)
    | Float v -> Num (NFloat v, t.pos)
    | Str s -> Str (s, t.pos)
    | Sym '(' ->
        let e = parse_expr () in
        let c = next () in
        if is_sym c ',' then syntax_err c.pos "`,` の左に束縛以外の式があります";
        if not (is_sym c ')') then syntax_err c.pos "`)` が必要です";
        e
    | Sym '#' ->
        (* #、名前、( の間に空白を置いてはならない *)
        let adjacent (a : token) (b : token) len = b.pos.off = a.pos.off + len in
        let name, opening =
          match ((peek 0).tok, (peek 1).tok) with
          | Name n, Sym '(' when adjacent t (peek 0) 1 && adjacent (peek 0) (peek 1) (String.length n) ->
              ignore (next ());
              (Some n, next ())
          | Sym '(', _ when adjacent t (peek 0) 1 -> (None, next ())
          | _ -> syntax_err t.pos "`#` の直後に、空白を置かずに糖構文の名前と `(` を書いてください (例: `#list(1 2)`)"
        in
        ignore opening;
        let items = ref [] in
        while not (is_sym (peek 0) ')') do
          if (peek 0).tok = Eof then syntax_err t.pos "糖構文の `(` に対応する `)` がありません";
          items := parse_atom () :: !items
        done;
        ignore (next ());
        Sugar (name, List.rev !items, t.pos)
    | Eof -> syntax_err t.pos "式が途中で終わっています"
    | tk -> syntax_err t.pos (Printf.sprintf "ここに `%s` は置けません (式が必要です)" (tok_text tk))
  in
  let e = parse_expr () in
  let t = peek 0 in
  if is_sym t ',' then syntax_err t.pos "`,` の左に束縛以外の式があります";
  if t.tok <> Eof then syntax_err t.pos (Printf.sprintf "予期しないトークン `%s` です" (tok_text t.tok));
  e

let parse src = parse_tokens (tokenize src)
