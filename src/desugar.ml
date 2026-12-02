(* 糖構文の展開 (仕様「糖構文」)

   構文解析の後、型検査の前に、構文木を通常の構文へ書き換える。
   内側から順に展開し、展開で作った部分には糖構文の位置を付ける。 *)
open Errors
open Parser

let is_value_name n = n <> "" && not (n.[0] >= 'A' && n.[0] <= 'Z') && n <> "->"

(* 展開で挿入する名前は、利用者の束縛に影響されずプレリュードを指す (仕様「展開の段階」)。
   `#` は識別子に含まれないので、利用者がこの名前を定義することはできない *)
let prelude name pos = Var ("#prelude." ^ name, pos)

let list_of pos items =
  (* 各 cons には要素の位置を付ける (型エラーをその要素の位置で報告するため) *)
  List.fold_right (fun x acc -> App (prelude "cons" (pos_of x), [ x; acc ], pos_of x)) items (prelude "nil" pos)

let rec expand e =
  match e with
  | Var _ | Num _ | Str _ -> e
  | App (f, args, p) -> App (expand f, List.map expand args, p)
  | Bind (n, rhs, body, p) -> Bind (n, expand rhs, expand body, p)
  | Lam (types, body, p) -> expand_lambda types body p
  | Sugar (None, _, p) -> syntax_err p "名前のない `#( ... )` はここでは使えません (`\\` の後ろの名前付きの引数でのみ使えます)"
  | Sugar (Some ("pipe" | "pipef" as name), items, p) -> (
      (* 段の種類は、展開する前の形で判定する (仕様「#pipe と #pipef」) *)
      let first = name = "pipef" in
      let stage prev st =
        match st with
        | App (f, args, sp) ->
            let f = expand f and args = List.map expand args in
            if first then App (f, prev :: args, sp) else App (f, args @ [ prev ], sp)
        | Var _ | Lam _ | Sugar _ -> App (expand st, [ prev ], pos_of st)
        | _ -> syntax_err (pos_of st) "パイプの段には、名前、`(関数 引数...)`、`(\\ ...)`、または糖構文を書いてください"
      in
      match items with
      | [] -> syntax_err p (Printf.sprintf "`#%s` には初期値が必要です" name)
      | init :: stages -> List.fold_left stage (expand init) stages)
  | Sugar (Some name, items, p) -> (
      let items = List.map expand items in
      match name with
      | "list" -> list_of p items
      | "array" -> App (prelude "array.of-list" p, [ list_of p items ], p)
      | _ -> syntax_err p (Printf.sprintf "糖構文 `#%s` はありません (使えるのは #list #array #pipe #pipef)" name))

(* \ の後ろの #(名前 型...) は、名前付きの引数1つ *)
and expand_lambda types body p =
  let named = ref [] in
  let types =
    List.mapi
      (fun i t ->
        match t with
        | Sugar (None, Var (n, np) :: rest, sp) when is_value_name n && rest <> [] ->
            named := (n, np, i + 1) :: !named;
            let ty = match List.map expand rest with [ x ] -> x | f :: args -> App (f, args, sp) | [] -> assert false in
            ty
        | Sugar (None, Var (n, np) :: [], _) when is_value_name n ->
            syntax_err np (Printf.sprintf "名前付きの引数 `%s` に型がありません (推論に任せる場合は `#(%s _)`)" n n)
        | Sugar (None, _, sp) -> syntax_err sp "名前付きの引数は `#(名前 型)` の形で、名前は小文字で始めてください"
        | t -> expand t)
      types
  in
  let body =
    List.fold_left
      (fun acc (n, np, k) -> Bind (n, Var ("%" ^ string_of_int k, np), acc, np))
      (expand body) !named
  in
  Lam (types, body, p)
