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

(* #sum で定義した型の右辺と、そのコンストラクタの表示名 (値の表示に使う) *)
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
  | SumDef (_, _, p) -> syntax_err p "`#sum` は名前空間の直下にだけ置けます"
  | DeriveDef (_, _, p) -> syntax_err p "`#derive` は名前空間の直下にだけ置けます"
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
        | Sugar (None, (Var (n, np), _) :: _, _) when String.contains n '.' ->
            syntax_err np (Printf.sprintf "名前付きの引数の名前 `%s` に `.` は使えません" n)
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

(* #sum で定義した型の情報 (#derive が使う)。キーは root からの完全な名前 (プレリュードの型は名前だけ) *)
type sum_info = {
  si_full : string; (* 型の完全な名前 *)
  si_path : string list option; (* 定義した名前空間 (None はプレリュード) *)
  si_nparams : int;
  si_ctors : (string * expr list) list; (* コンストラクタの表示名とフィールドの型 *)
}

let sum_table : (string, sum_info) Hashtbl.t = Hashtbl.create 16

(* #derive で作った実装の右辺と、その型の情報 (孤児の判定と警告に使う) *)
let derived : (expr * sum_info) list ref = ref []

let reset () =
  sum_ctors := [];
  generated := [];
  derived := [];
  Hashtbl.reset sum_table

let full_name path n = match path with None | Some [] -> n | Some ps -> String.concat "." (ps @ [ n ])
let tvar k = if k <= 26 then String.make 1 (Char.chr (96 + k)) else "t" ^ string_of_int k
let holes k pos = List.init k (fun _ -> Var ("_", pos))
let pct k pos = Var ("%" ^ string_of_int k, pos)

let check_sum (d : sum_def) p =
  if not (starts_upper d.sname) then syntax_err d.sname_pos "`#sum` の型の名前は大文字で始めてください";
  if d.sctors = [] then syntax_err p "`#sum` にはコンストラクタが1つ以上必要です";
  let seen = Hashtbl.create 8 in
  List.iter
    (fun (c, cp, _) ->
      if not (starts_lower c) then
        syntax_err cp (Printf.sprintf "コンストラクタの名前 `%s` は、ASCII の小文字の英字で始めてください" c);
      if String.contains c '.' then syntax_err cp (Printf.sprintf "コンストラクタの名前 `%s` に `.` は使えません" c);
      if Hashtbl.mem seen c then syntax_err cp (Printf.sprintf "コンストラクタの名前 `%s` が重複しています" c);
      Hashtbl.replace seen c ())
    d.sctors

let register_sum ~path (d : sum_def) =
  let key = full_name path d.sname in
  Hashtbl.replace sum_table key
    { si_full = key; si_path = path;
      si_nparams = (match d.sparams with Some ps -> List.length ps | None -> 0);
      si_ctors = List.map (fun (c, _, fs) -> (full_name path c, fs)) d.sctors }

(* #sum の展開 (仕様「#sum: 直和型の定義」)。束縛 (名前, 右辺, 位置) の並びを返す *)
let expand_sum ~path (d : sum_def) p =
  check_sum d p;
  (* 1. 型の定義 *)
  let fields_of (_, cp, fs) = if fs = [] then Var ("Fields", cp) else App (Var ("Fields", cp), fs, cp) in
  let sum = App (Var ("Sum", p), List.map fields_of d.sctors, p) in
  let rhs = match d.sparams with Some ps -> Lam (ps, sum, p) | None -> sum in
  sum_ctors := (rhs, List.map (fun (c, _, _) -> full_name path c) d.sctors) :: !sum_ctors;
  (* 2. コンストラクタの型注釈と定義。型の引数を指す %k は互いに異なる型変数に置き換える *)
  let nparams = match d.sparams with Some ps -> List.length ps | None -> 0 in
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
  let ctor_binds =
    List.concat
      (List.mapi
         (fun i (c, cp, fs) ->
           let n = List.length fs in
           let ann = if n = 0 then self_ty cp else App (Var ("->", cp), List.map subst fs @ [ self_ty cp ], cp) in
           (* 値を受け取る部分の名前は、利用者が書けない #f1 ... とする *)
           let fname j = "#f" ^ string_of_int j in
           let arm = pct (i + 1) cp in
           let arms = Lam (holes m cp, (if n = 0 then arm else App (arm, List.init n (fun j -> Var (fname (j + 1), cp)), cp)), cp) in
           let def =
             if n = 0 then arms
             else
               Lam (holes n cp,
                    List.fold_right (fun j acc -> Bind (fname j, pct j cp, acc, cp)) (List.init n (fun j -> j + 1)) arms,
                    cp)
           in
           generated := def :: !generated;
           [ (c, ann, cp); (c, def, cp) ])
         d.sctors)
  in
  (d.sname, rhs, d.sname_pos) :: ctor_binds

(* #derive の型の名前を引く: 内側の名前空間から外側へ、最後にプレリュード。. を含む名前は root からの完全な名前 *)
let lookup_sum ~path (name, pos) =
  let try_key k = Hashtbl.find_opt sum_table k in
  let found =
    if String.contains name '.' then try_key name
    else
      let rec walk = function
        | [] -> None
        | ps -> (match try_key (String.concat "." (ps @ [ name ])) with Some i -> Some i | None -> walk (List.rev (List.tl (List.rev ps))))
      in
      match walk (Option.value path ~default:[]) with Some i -> Some i | None -> try_key name
  in
  match found with
  | Some i -> i
  | None -> syntax_err pos (Printf.sprintf "`#derive` の型 `%s` は、`#sum` で定義した型ではありません" name)

(* #derive の展開 (仕様「#derive: 実装の自動生成」)。プレリュードの = と show への実装の追加を返す *)
let expand_derive ~path (d : derive_def) p =
  let info = lookup_sum ~path (d.dtype, d.dtype_pos) in
  let v n = prelude n p in
  let str x = Str (x, p) in
  let app f args = App (f, args, p) in
  let plus a b = app (v "+") [ a; b ] in
  let self_ty () =
    let t = Var (info.si_full, p) in
    if info.si_nparams = 0 then t else App (t, List.init info.si_nparams (fun k -> Var (tvar (k + 1), p)), p)
  in
  (* フィールドに関数型を含む型は作れない (別名を通したものは型検査で見つかる) *)
  let rec has_fn = function
    | Var ("->", _) -> true
    | App (f, args, _) -> has_fn f || List.exists has_fn args
    | _ -> false
  in
  let ctors = info.si_ctors in
  let m = List.length ctors in
  let one (name, np) =
    if List.exists (fun (_, fs) -> List.exists has_fn fs) ctors then
      syntax_err np (Printf.sprintf "フィールドに関数型を含む型 `%s` には `%s` を作れません" info.si_full name);
    match name with
    | "show" ->
        let ann = App (Var ("->", p), [ Var ("a", p); Var ("Text", p) ], p) in
        let arm (c, fs) =
          let n = List.length fs in
          if n = 0 then str c
          else
            let parts = List.init n (fun j -> app (v "#show-field") [ app (v "show") [ pct (j + 1) p ] ]) in
            let body = List.fold_left (fun acc x -> plus acc (plus (str " ") x)) (str c) parts in
            Lam (holes n p, body, p)
        in
        let def = Lam ([ self_ty () ], app (pct 1 p) (List.map arm ctors), p) in
        derived := (def, info) :: !derived;
        [ ("#prelude.show", ann, np); ("#prelude.show", def, np) ]
    | "=" ->
        let ann = App (Var ("->", p), [ Var ("a", p); Var ("a", p); Var ("Bool", p) ], p) in
        (* x の場合分けの i 番目のアーム: y を場合分けし、同じコンストラクタならフィールドを前から順に比べる *)
        let arm i (_, fs) =
          let n = List.length fs in
          let xf j = Var ("#x" ^ string_of_int j, p) in
          let y_arms =
            List.mapi
              (fun j (_, gs) ->
                let k = List.length gs in
                if j <> i then (if k = 0 then v "false" else Lam (holes k p, v "false", p))
                else if k = 0 then v "true"
                else
                  let eqs = List.init k (fun q -> app (v "=") [ xf (q + 1); pct (q + 1) p ]) in
                  let rec conj = function [ e ] -> e | e :: rest -> app (v "and") [ e; conj rest ] | [] -> v "true" in
                  Lam (holes k p, conj eqs, p))
              ctors
          in
          let compare_y = app (Var ("#y", p)) y_arms in
          if n = 0 then compare_y
          else
            Lam (holes n p,
                 List.fold_right (fun j acc -> Bind ("#x" ^ string_of_int j, pct j p, acc, p)) (List.init n (fun j -> j + 1)) compare_y,
                 p)
        in
        let body = app (Var ("#xv", p)) (List.mapi arm ctors) in
        let def =
          Lam ([ self_ty (); self_ty () ], Bind ("#xv", pct 1 p, Bind ("#y", pct 2 p, body, p), p), p)
        in
        ignore m;
        derived := (def, info) :: !derived;
        [ ("#prelude.=", ann, np); ("#prelude.=", def, np) ]
    | other -> syntax_err np (Printf.sprintf "`#derive` で作れるのは `=` と `show` だけです (`%s` は作れません)" other)
  in
  List.concat_map one d.dnames

let rec binds_to_expr binds body =
  match binds with [] -> body | (n, rhs, p) :: rest -> Bind (n, rhs, binds_to_expr rest body, p)

(* プレリュード: 束縛の並び (式) のまま、#sum と #derive を順に展開する *)
let rec expand_program e =
  match e with
  | Bind (n, rhs, body, p) -> Bind (n, expand rhs, expand_program body, p)
  | SumDef (d, body, p) ->
      let d = expand_sum_fields d in
      register_sum ~path:None d;
      binds_to_expr (expand_sum ~path:None d p) (expand_program body)
  | DeriveDef (d, body, p) -> binds_to_expr (expand_derive ~path:None d p) (expand_program body)
  | e -> expand e

(* フィールドの型も先に展開する (糖構文は内側から) *)
and expand_sum_fields (d : sum_def) =
  { d with
    sparams = Option.map (List.map expand) d.sparams;
    sctors = List.map (fun (c, cp, fs) -> (c, cp, List.map expand fs)) d.sctors }

(* 名前空間 (展開後): 束縛の並びと入れ子の名前空間 *)
type xitem = XBind of string * expr * pos | XNs of xns
and xns = { xname : string; xpath : string list; xpos : pos; xitems : xitem list }

(* ソースの名前空間を展開する。#derive は型を後から探すので、先にすべての #sum を登録する *)
let expand_sources (nss : ns_def list) : xns list =
  let rec register path (ns : ns_def) =
    let path = path @ [ ns.nsname ] in
    List.iter
      (function
        | ISum (d, _) -> register_sum ~path:(Some path) (expand_sum_fields d)
        | INs n -> register path n
        | _ -> ())
      ns.items
  in
  List.iter (register []) nss;
  let rec go path (ns : ns_def) =
    if not (starts_lower ns.nsname) || String.contains ns.nsname '.' then
      syntax_err ns.nspos
        (Printf.sprintf "名前空間の名前 `%s` は、ASCII の小文字の英字で始め、`.` を含まない名前にしてください" ns.nsname);
    let path = path @ [ ns.nsname ] in
    let items =
      List.concat_map
        (function
          | IBind (n, rhs, p) -> [ XBind (n, expand rhs, p) ]
          | ISum (d, p) -> List.map (fun (n, r, bp) -> XBind (n, r, bp)) (expand_sum ~path:(Some path) (expand_sum_fields d) p)
          | IDerive (d, p) -> List.map (fun (n, r, bp) -> XBind (n, r, bp)) (expand_derive ~path:(Some path) d p)
          | INs n -> [ XNs (go path n) ])
        ns.items
    in
    { xname = ns.nsname; xpath = path; xpos = ns.nspos; xitems = items }
  in
  List.map (go []) nss
