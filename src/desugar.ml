(* 糖構文の展開 (仕様「糖構文」)

   構文解析の後、型検査の前に、構文木を通常の構文へ書き換える。
   内側から順に展開し、展開で作った部分には糖構文の位置を付ける。 *)
open Errors
open Parser

(* ASCII の小文字の英字で始まる名前 (名前付きの引数、#sum のコンストラクタ) *)
let starts_lower n = n <> "" && n.[0] >= 'a' && n.[0] <= 'z'
let starts_upper n = n <> "" && n.[0] >= 'A' && n.[0] <= 'Z'

(* 展開で挿入する名前は、利用者の束縛に影響されず初期環境を指す (仕様「展開の段階」)。
   `#` は識別子に含まれないので、利用者がこの名前を定義することはできない *)
let prelude name pos = Var ("#prelude." ^ name, pos)

(* #sum で定義した型の右辺と、そのコンストラクタの名前 (値の表示に使う) *)
let sum_ctors : (expr * string list) list ref = ref []

(* #sum が自動で定義したコンストラクタの定義の右辺 (テストの収集から除く) *)
let generated : expr list ref = ref []

let list_of pos items =
  (* 各 cons には要素の位置を付ける (型エラーをその要素の位置で報告するため) *)
  List.fold_right (fun x acc -> App (prelude "cons" (pos_of x), [ x; acc ], pos_of x)) items (prelude "nil" pos)

let rec expand e =
  match e with
  | Var _ | Num _ | Str _ -> e
  | App (f, args, p) -> App (expand f, List.map expand args, p)
  | Bind (n, rhs, body, p) -> Bind (n, expand rhs, expand body, p)
  | Lam (types, body, p) -> expand_lambda types body p
  | SumDef (_, _, p) -> syntax_err p "`#sum` はトップレベルにだけ置けます"
  | Sugar (None, _, p) -> syntax_err p "名前のない `#( ... )` はここでは使えません (`\\` の後ろの名前付きの引数でのみ使えます)"
  | Sugar (Some ("pipe" | "pipef" as name), items, p) -> (
      (* 段の種類は、展開する前の形で判定する (仕様「#pipe と #pipef」) *)
      let first = name = "pipef" in
      let stage prev (st, inserting) =
        match st with
        | App (f, args, sp) when inserting ->
            (* 括弧の中身が2つ以上の atom からなる関数適用: 前の結果を挿入する *)
            let f = expand f and args = List.map expand args in
            if first then App (f, prev :: args, sp) else App (f, args @ [ prev ], sp)
        | _ -> App (expand st, [ prev ], pos_of st) (* それ以外: 段を関数として適用する *)
      in
      match items with
      | [] -> syntax_err p (Printf.sprintf "`#%s` には初期値が必要です" name)
      | (init, _) :: stages -> List.fold_left stage (expand init) stages)
  | Sugar (Some name, items, p) -> (
      let items = List.map (fun (x, _) -> expand x) items in
      match name with
      | "list" -> list_of p items
      | "array" -> App (prelude "array.of-list" p, [ list_of p items ], p)
      | _ -> syntax_err p (Printf.sprintf "糖構文 `#%s` はありません (使えるのは #list #array #pipe #pipef #sum)" name))

(* \ の後ろの #(名前 型...) は、名前付きの引数1つ *)
and expand_lambda types body p =
  let named = ref [] in
  let types =
    List.mapi
      (fun i t ->
        match t with
        | Sugar (None, (Var (n, np), _) :: rest, sp) when starts_lower n && rest <> [] ->
            named := (n, np, i + 1) :: !named;
            let ty =
              match List.map (fun (x, _) -> expand x) rest with
              | [ x ] -> x
              | f :: args -> App (f, args, sp)
              | [] -> assert false
            in
            ty
        | Sugar (None, [ (Var (n, np), _) ], _) when starts_lower n ->
            syntax_err np (Printf.sprintf "名前付きの引数 `%s` に型がありません (推論に任せる場合は `#(%s _)`)" n n)
        | Sugar (None, (Var (n, np), _) :: _, _) ->
            syntax_err np (Printf.sprintf "名前付きの引数の名前 `%s` は、ASCII の小文字の英字で始めてください" n)
        | Sugar (None, _, sp) -> syntax_err sp "名前付きの引数は `#(名前 型)` の形で書いてください"
        | t -> expand t)
      types
  in
  let body =
    List.fold_left (fun acc (n, np, k) -> Bind (n, Var ("%" ^ string_of_int k, np), acc, np)) (expand body) !named
  in
  Lam (types, body, p)

(* #sum の展開 (仕様「#sum: 直和型の定義」) *)
let expand_sum (d : sum_def) body p =
  if not (starts_upper d.sname) then syntax_err d.sname_pos "`#sum` の型の名前は大文字で始めてください";
  if d.sctors = [] then syntax_err p "`#sum` にはコンストラクタが1つ以上必要です";
  let seen = Hashtbl.create 8 in
  List.iter
    (fun (c, cp, _) ->
      if not (starts_lower c) then
        syntax_err cp (Printf.sprintf "コンストラクタの名前 `%s` は、ASCII の小文字の英字で始めてください" c);
      if Hashtbl.mem seen c then syntax_err cp (Printf.sprintf "コンストラクタの名前 `%s` が重複しています" c);
      Hashtbl.replace seen c ())
    d.sctors;
  (* 1. 型の定義 *)
  let fields_of (_, cp, fs) = if fs = [] then Var ("Fields", cp) else App (Var ("Fields", cp), fs, cp) in
  let sum = App (Var ("Sum", p), List.map fields_of d.sctors, p) in
  let rhs = match d.sparams with Some ps -> Lam (ps, sum, p) | None -> sum in
  sum_ctors := (rhs, List.map (fun (c, _, _) -> c) d.sctors) :: !sum_ctors;
  (* 2. コンストラクタの型注釈と定義。型の引数を指す %k は互いに異なる型変数に置き換える *)
  let nparams = match d.sparams with Some ps -> List.length ps | None -> 0 in
  let tvar k = if k <= 26 then String.make 1 (Char.chr (96 + k)) else "t" ^ string_of_int k in
  let rec subst e =
    match e with
    | Var (n, vp) when String.length n > 1 && n.[0] = '%' -> (
        match int_of_string_opt (String.sub n 1 (String.length n - 1)) with
        | Some k when k >= 1 && k <= nparams -> Var (tvar k, vp)
        | _ -> e)
    | App (f, args, ap) -> App (subst f, List.map subst args, ap)
    | e -> e
  in
  let self_ty cp =
    if nparams = 0 then Var (d.sname, cp)
    else App (Var (d.sname, cp), List.init nparams (fun k -> Var (tvar (k + 1), cp)), cp)
  in
  let m = List.length d.sctors in
  let holes k pos = List.init k (fun _ -> Var ("_", pos)) in
  let defs =
    List.mapi
      (fun i (c, cp, fs) ->
        let n = List.length fs in
        let ann = if n = 0 then self_ty cp else App (Var ("->", cp), List.map subst fs @ [ self_ty cp ], cp) in
        (* 値を受け取る部分の名前は、利用者が書けない #f1 ... とする *)
        let fname j = "#f" ^ string_of_int j in
        let arms = Lam (holes m cp, (let arm = Var ("%" ^ string_of_int (i + 1), cp) in
                                     if n = 0 then arm else App (arm, List.init n (fun j -> Var (fname (j + 1), cp)), cp)), cp) in
        let def =
          if n = 0 then arms
          else
            Lam (holes n cp,
                 List.fold_right (fun j acc -> Bind (fname j, Var ("%" ^ string_of_int j, cp), acc, cp))
                   (List.init n (fun j -> j + 1)) arms, cp)
        in
        generated := def :: !generated;
        (c, cp, ann, def))
      d.sctors
  in
  let rest = List.fold_right (fun (c, cp, ann, def) acc -> Bind (c, ann, Bind (c, def, acc, cp), cp)) defs body in
  Bind (d.sname, rhs, rest, d.sname_pos)

(* プログラム全体: トップレベルの束縛の並びでだけ #sum を展開する *)
let rec expand_program e =
  match e with
  | Bind (n, rhs, body, p) -> Bind (n, expand rhs, expand_program body, p)
  | SumDef (d, body, p) ->
      (* フィールドの型も先に展開する (糖構文は内側から) *)
      let d =
        { d with
          sparams = Option.map (List.map expand) d.sparams;
          sctors = List.map (fun (c, cp, fs) -> (c, cp, List.map expand fs)) d.sctors }
      in
      expand_sum d (expand_program body) p
  | e -> expand e
