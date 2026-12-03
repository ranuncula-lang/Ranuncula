(* 型の表現と単一化

   直和型は名前付きの型 (TCon) として持ち、関数型と単一化するときだけ
   Scott 符号化の形 (-> arm1 arm2 ... r) に1段展開する。r は展開ごとに新しい型変数。 *)

let generic = max_int (* 一般化済みの型変数のレベル *)

type ty =
  | TVar of tvar
  | TRigid of rigid (* 注釈の型変数を検査中に固定したもの (skolem) *)
  | TCon of decl * ty list
  | TFun of ty * ty
  | TParam of int (* 型の定義の中の %n (0 始まり) *)

and tvar = { vid : int; mutable link : ty option; mutable level : int; hint : string option }
and rigid = { rid : int; rname : string }
and decl = {
  dname : string;
  arity : int;
  is_sum : bool;
  mutable ctors : ty list list;
  mutable cnames : string list; (* #sum で付けたコンストラクタの名前 (なければ空) *)
}

type tdef = D of decl | Alias of int * ty

exception Unify_fail

let counter = ref 0
let fresh_tvar ?hint level = incr counter; { vid = !counter; link = None; level; hint }
let new_var ?hint level = TVar (fresh_tvar ?hint level)
let new_rigid name = incr counter; { rid = !counter; rname = name }

let rec prune t = match t with TVar { link = Some t'; _ } -> prune t' | _ -> t
let fun_chain ps r = List.fold_right (fun p acc -> TFun (p, acc)) ps r

let rec subst_params t args =
  match prune t with
  | TParam i -> List.nth args i
  | TCon (d, a) -> TCon (d, List.map (fun x -> subst_params x args) a)
  | TFun (a, b) -> TFun (subst_params a args, subst_params b args)
  | t -> t

let unfold d args level =
  let r = new_var ~hint:"r" level in
  let arms = List.map (fun fields -> fun_chain (List.map (fun f -> subst_params f args) fields) r) d.ctors in
  fun_chain arms r

(* ---- 巻き戻しできる単一化 ---- *)
let trail : (unit -> unit) list ref = ref []
let trail_len = ref 0
let unfold_level = ref 0 (* 展開で作る型変数のレベル *)

let push_undo f = trail := f :: !trail; incr trail_len
let mark () = !trail_len

let rollback m =
  while !trail_len > m do
    match !trail with
    | f :: rest -> f (); trail := rest; decr trail_len
    | [] -> trail_len := 0
  done

let clear_trail () = trail := []; trail_len := 0

let rec occurs_adjust v t =
  match prune t with
  | TVar u ->
      if u == v then raise Unify_fail;
      if u.level > v.level then begin
        let old = u.level in
        push_undo (fun () -> u.level <- old);
        u.level <- v.level
      end
  | TFun (a, b) -> occurs_adjust v a; occurs_adjust v b
  | TCon (_, args) -> List.iter (occurs_adjust v) args
  | _ -> ()

let bind v t =
  occurs_adjust v t;
  push_undo (fun () -> v.link <- None);
  v.link <- Some t

let rec unify a b =
  let a = prune a and b = prune b in
  match (a, b) with
  | TVar x, TVar y when x == y -> ()
  | TVar x, _ -> bind x b
  | _, TVar y -> bind y a
  | TFun (a1, b1), TFun (a2, b2) -> unify a1 a2; unify b1 b2
  | TCon (d1, x), TCon (d2, y) -> if d1 != d2 then raise Unify_fail; List.iter2 unify x y
  | TCon (d, args), TFun _ when d.is_sum -> unify (unfold d args !unfold_level) b
  | TFun _, TCon (d, args) when d.is_sum -> unify a (unfold d args !unfold_level)
  | TRigid r1, TRigid r2 when r1 == r2 -> ()
  | _ -> raise Unify_fail

(* 値 (actual) を、その型が expected の位置に置く (関数への引数など)。
   仕様「値の定義の検査」: 関数型の値は、直和型の型注釈と照らし合わせた場合にだけ直和型の値として扱う。
   したがって、直和型の位置に関数型の値を置くことはできない。逆 (関数型の位置に直和型の値) は
   直和型を1段展開して照らし合わせる (r は新しい型変数)。関数の引数の位置では向きが逆になる。 *)
let rec unify_flow expected actual =
  match (prune expected, prune actual) with
  | TCon (d, _), TFun _ when d.is_sum -> raise Unify_fail
  | TFun (a1, b1), TFun (a2, b2) -> unify_flow a2 a1; unify_flow b1 b2
  | TCon (d1, x), TCon (d2, y) when d1 == d2 -> List.iter2 unify_flow x y
  | e, a -> unify e a

(* 注釈 (expected) と定義の型 (actual) の照合 (仕様「値の定義の検査」)。
   注釈の中で直和型と照らし合わせる位置 (最上位、返り値、型の引数の中) では、
   直和型を展開した返り値の型 r を剛性型変数にする。引数の位置は使う側なので unify_flow で照らし合わせる。 *)
let rec unify_check expected actual =
  match (prune expected, prune actual) with
  | TFun (a1, b1), TFun (a2, b2) -> unify_flow a2 a1; unify_check b1 b2
  | TCon (d, args), (TFun _ as a) when d.is_sum ->
      let r = TRigid (new_rigid "r") in
      let arms = List.map (fun fields -> fun_chain (List.map (fun f -> subst_params f args) fields) r) d.ctors in
      unify_check (fun_chain arms r) a
  | TCon (d1, x), TCon (d2, y) when d1 == d2 -> List.iter2 unify_check x y
  | e, a -> unify e a

(* ---- 走査 ---- *)
let free_vars t =
  let acc = ref [] in
  let rec go t =
    match prune t with
    | TVar v -> if not (List.memq v !acc) then acc := v :: !acc
    | TFun (a, b) -> go a; go b
    | TCon (_, args) -> List.iter go args
    | _ -> ()
  in
  go t;
  List.rev !acc

let rigids t =
  let acc = ref [] in
  let rec go t =
    match prune t with
    | TRigid r -> if not (List.memq r !acc) then acc := r :: !acc
    | TFun (a, b) -> go a; go b
    | TCon (_, args) -> List.iter go args
    | _ -> ()
  in
  go t;
  !acc

(* f t が Some なら置き換える。構造を再帰的にコピーする *)
let rec copy_type f t =
  let t = prune t in
  match f t with
  | Some r -> r
  | None -> (
      match t with
      | TFun (a, b) -> TFun (copy_type f a, copy_type f b)
      | TCon (d, args) -> TCon (d, List.map (copy_type f) args)
      | t -> t)

let generalize t level = List.iter (fun v -> if v.level > level then v.level <- generic) (free_vars t)
let lower_levels t level = List.iter (fun v -> if v.level > level then v.level <- level) (free_vars t)

(* 型変数の名前の付け替えを除いて等しいか *)
let alpha_eq a b =
  let m = ref [] in
  let rec go a b =
    match (prune a, prune b) with
    | TVar x, TVar y -> (
        match List.assq_opt x !m with
        | Some y' -> y' == y
        | None -> if List.exists (fun (_, y') -> y' == y) !m then false else (m := (x, y) :: !m; true))
    | TFun (a1, b1), TFun (a2, b2) -> go a1 a2 && go b1 b2
    | TCon (d1, x), TCon (d2, y) -> d1 == d2 && List.for_all2 go x y
    | TRigid r1, TRigid r2 -> r1 == r2
    | _ -> false
  in
  go a b

let rec same_type a b =
  match (prune a, prune b) with
  | TVar x, TVar y -> x == y
  | TFun (a1, b1), TFun (a2, b2) -> same_type a1 a2 && same_type b1 b2
  | TCon (d1, x), TCon (d2, y) -> d1 == d2 && List.for_all2 same_type x y
  | TRigid r1, TRigid r2 -> r1 == r2
  | _ -> false

(* ---- 表示 (Ranuncula の構文で) ---- *)
let letter k = String.make 1 (Char.chr (97 + (k mod 26))) ^ if k >= 26 then string_of_int (k / 26) else ""

let show_type ?(names = Hashtbl.create 8) t =
  let name_of v =
    match Hashtbl.find_opt names v.vid with
    | Some s -> s
    | None ->
        let used = Hashtbl.fold (fun _ s acc -> s :: acc) names [] in
        let ok h = String.length h > 0 && h.[0] >= 'a' && h.[0] <= 'z' && not (List.mem h used) in
        let cand =
          match v.hint with
          | Some h when ok h -> h
          | _ ->
              let k = ref 0 in
              while List.mem (letter !k) used do incr k done;
              letter !k
        in
        Hashtbl.replace names v.vid cand;
        cand
  in
  let rec go t nested =
    match prune t with
    | TVar v -> name_of v
    | TRigid r -> r.rname
    | TParam i -> "%" ^ string_of_int (i + 1)
    | TCon (d, []) -> d.dname
    | TCon (d, args) ->
        let s = d.dname ^ " " ^ String.concat " " (List.map (fun a -> go a true) args) in
        if nested then "(" ^ s ^ ")" else s
    | TFun _ as t ->
        let rec parts t = match prune t with TFun (a, b) -> go a true :: parts b | t -> [ go t true ] in
        let s = "-> " ^ String.concat " " (parts t) in
        if nested then "(" ^ s ^ ")" else s
  in
  go t false
