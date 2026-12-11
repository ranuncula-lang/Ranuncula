(* Type representation and unification

   Sum types are held as named types (TCon); only when unified with a function type are they
   unfolded one level into the Scott-encoded form (-> arm1 arm2 ... r). r is a fresh type variable per unfolding. *)

let generic = max_int (* level of generalized type variables *)

type ty =
  | TVar of tvar
  | TRigid of rigid (* a type variable of an annotation fixed during checking (skolem) *)
  | TCon of decl * ty list
  | TFun of ty * ty
  | TParam of int (* %n inside a type definition (0-based) *)
  | TApp of ty * ty (* application of a type variable to a type: `_m a` (A18-2). Once the head is a type name, it becomes TCon *)
  | TEmpty (* the empty effect row {} (A43) *)
  | TExt of ty * ty (* an effect row: one effect (TCon of an effect declaration) and the rest of the row (TEmpty, TExt or a variable) *)

and tvar = { vid : int; mutable link : ty option; mutable level : int; hint : string option }
and rigid = { rid : int; rname : string }
and decl = {
  dname : string;
  arity : int;
  is_sum : bool;
  mutable ctors : ty list list;
  mutable cnames : string list; (* constructor names given by #sum (empty if none) *)
  mutable dns : string list option; (* namespace of the definition (None for built-ins and the prelude) *)
}

type tdef = D of decl | Alias of int * ty

exception Unify_fail

let counter = ref 0
let fresh_tvar ?hint level = incr counter; { vid = !counter; link = None; level; hint }
let new_var ?hint level = TVar (fresh_tvar ?hint level)
let new_rigid name = incr counter; { rid = !counter; rname = name }

let rec prune t =
  match t with
  | TVar { link = Some t'; _ } -> prune t'
  | TApp (f, x) -> (match prune f with TCon (d, args) -> TCon (d, args @ [ x ]) | f' -> if f' == f then t else TApp (f', x))
  | _ -> t
let fun_chain ps r = List.fold_right (fun p acc -> TFun (p, acc)) ps r

let rec subst_params t args =
  match prune t with
  | TParam i -> List.nth args i
  | TCon (d, a) -> TCon (d, List.map (fun x -> subst_params x args) a)
  | TFun (a, b) -> TFun (subst_params a args, subst_params b args)
  | TApp (f, x) -> TApp (subst_params f args, subst_params x args)
  | TExt (l, r) -> TExt (subst_params l args, subst_params r args)
  | t -> t

let unfold d args level =
  let r = new_var ~hint:"r" level in
  let arms = List.map (fun fields -> fun_chain (List.map (fun f -> subst_params f args) fields) r) d.ctors in
  fun_chain arms r

(* ---- unification that can be rolled back ---- *)
let trail : (unit -> unit) list ref = ref []
let trail_len = ref 0
let unfold_level = ref 0 (* level of type variables created by unfolding *)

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
  | TFun (a, b) | TApp (a, b) | TExt (a, b) -> occurs_adjust v a; occurs_adjust v b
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
  | TCon (d1, x), TCon (d2, y) -> if d1 != d2 || List.compare_lengths x y <> 0 then raise Unify_fail; List.iter2 unify x y
  | TRigid r1, TRigid r2 when r1 == r2 -> ()
  | TApp (f1, x1), TApp (f2, x2) -> unify f1 f2; unify x1 x2
  | TApp (f, x), TCon (d, args) | TCon (d, args), TApp (f, x) -> (
      match List.rev args with
      | last :: rest -> unify f (TCon (d, List.rev rest)); unify x last
      | [] -> raise Unify_fail)
  | TEmpty, TEmpty -> ()
  | TExt (l, r), other | other, TExt (l, r) -> unify_ext l r other
  | _ -> raise Unify_fail

(* rows (A43): the order of effects does not matter. Find the effect of l in the other row (extending its tail variable if needed) *)
and unify_ext l r other =
  let d = match prune l with TCon (d, _) -> d | _ -> raise Unify_fail in
  let tail = row_tail r in
  let l2, rest2 = rewrite d other in
  (match tail with TVar v when v.link <> None -> raise Unify_fail | _ -> ());
  unify l l2;
  unify r rest2

and rewrite d row =
  match prune row with
  | TExt (l, rest) -> (
      match prune l with
      | TCon (d2, _) when d2 == d -> (l, rest)
      | _ -> let lf, rest' = rewrite d rest in (lf, TExt (l, rest')))
  | TVar v ->
      let lf = TCon (d, List.init d.arity (fun _ -> new_var v.level)) in
      let beta = new_var ~hint:"r" v.level in
      bind v (TExt (lf, beta));
      (lf, beta)
  | _ -> raise Unify_fail

and row_tail r = match prune r with TExt (_, rest) -> row_tail rest | t -> t

(* the effects of a row and its tail *)
let rec row_items r = match prune r with TExt (l, rest) -> let ls, t = row_items rest in (l :: ls, t) | t -> ([], t)

(* Place a value (actual) at a position whose type is expected (such as an argument to a function).
   Spec "Checking value definitions": a function-typed value is treated as a sum-type value only when checked against a sum-type annotation.
   Therefore a function-typed value cannot be placed at a sum-type position. The reverse (a sum-type value at a function-type position)
   is checked by unfolding the sum type one level (r is a fresh type variable). The direction is reversed at function argument positions. *)
let rec unify_flow expected actual =
  match (prune expected, prune actual) with
  | TCon (d, _), TFun _ when d.is_sum -> raise Unify_fail
  | TFun (a1, b1), TFun (a2, b2) -> unify_flow a2 a1; unify_flow b1 b2
  | TCon (d1, x), TCon (d2, y) when d1 == d2 && List.compare_lengths x y = 0 -> List.iter2 unify_flow x y
  | e, a -> unify e a

(* Match an annotation (expected) against the type of a definition (actual) (reference "Checking value definitions").
   At positions of the annotation that are checked against a sum type (top level, return value, inside type arguments),
   the return type r of the unfolded sum type becomes a rigid type variable. Argument positions are the using side, so unify_flow is used. *)
let rec unify_check expected actual =
  match (prune expected, prune actual) with
  | TFun (a1, b1), TFun (a2, b2) -> unify_flow a2 a1; unify_check b1 b2
  | TCon (d, args), (TFun _ as a) when d.is_sum ->
      let r = TRigid (new_rigid "r") in
      let arms = List.map (fun fields -> fun_chain (List.map (fun f -> subst_params f args) fields) r) d.ctors in
      unify_check (fun_chain arms r) a
  | TCon (d1, x), TCon (d2, y) when d1 == d2 && List.compare_lengths x y = 0 -> List.iter2 unify_check x y
  | e, a -> unify e a

(* ---- traversal ---- *)
let free_vars t =
  let acc = ref [] in
  let rec go t =
    match prune t with
    | TVar v -> if not (List.memq v !acc) then acc := v :: !acc
    | TFun (a, b) | TApp (a, b) | TExt (a, b) -> go a; go b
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
    | TFun (a, b) | TApp (a, b) | TExt (a, b) -> go a; go b
    | TCon (_, args) -> List.iter go args
    | _ -> ()
  in
  go t;
  !acc

(* replace where f t is Some. Copies the structure recursively *)
let rec copy_type f t =
  let t = prune t in
  match f t with
  | Some r -> r
  | None -> (
      match t with
      | TFun (a, b) -> TFun (copy_type f a, copy_type f b)
      | TCon (d, args) -> TCon (d, List.map (copy_type f) args)
      | TApp (a, b) -> (match copy_type f a with TCon (d, args) -> TCon (d, args @ [ copy_type f b ]) | a' -> TApp (a', copy_type f b))
      | TExt (a, b) -> TExt (copy_type f a, copy_type f b)
      | t -> t)

let generalize t level = List.iter (fun v -> if v.level > level then v.level <- generic) (free_vars t)
let lower_levels t level = List.iter (fun v -> if v.level > level then v.level <- level) (free_vars t)

(* equal up to renaming of type variables *)
let alpha_eq a b =
  let m = ref [] in
  let rec go a b =
    match (prune a, prune b) with
    | TVar x, TVar y -> (
        match List.assq_opt x !m with
        | Some y' -> y' == y
        | None -> if List.exists (fun (_, y') -> y' == y) !m then false else (m := (x, y) :: !m; true))
    | TFun (a1, b1), TFun (a2, b2) | TApp (a1, b1), TApp (a2, b2) | TExt (a1, b1), TExt (a2, b2) -> go a1 a2 && go b1 b2
    | TCon (d1, x), TCon (d2, y) -> d1 == d2 && List.compare_lengths x y = 0 && List.for_all2 go x y
    | TRigid r1, TRigid r2 -> r1 == r2
    | TEmpty, TEmpty -> true
    | _ -> false
  in
  go a b

let rec same_type a b =
  match (prune a, prune b) with
  | TVar x, TVar y -> x == y
  | TFun (a1, b1), TFun (a2, b2) | TApp (a1, b1), TApp (a2, b2) | TExt (a1, b1), TExt (a2, b2) -> same_type a1 a2 && same_type b1 b2
  | TCon (d1, x), TCon (d2, y) -> d1 == d2 && List.compare_lengths x y = 0 && List.for_all2 same_type x y
  | TRigid r1, TRigid r2 -> r1 == r2
  | TEmpty, TEmpty -> true
  | _ -> false

(* ---- printing (in Ranuncula syntax) ---- *)
let letter k = String.make 1 (Char.chr (97 + (k mod 26))) ^ if k >= 26 then string_of_int (k / 26) else ""

let show_type ?(names = Hashtbl.create 8) t =
  let name_of v =
    match Hashtbl.find_opt names v.vid with
    | Some s -> s
    | None ->
        let used = Hashtbl.fold (fun _ s acc -> s :: acc) names [] in
        let ok h = String.length h > 0 && ((h.[0] >= 'a' && h.[0] <= 'z') || h.[0] = '_') && not (List.mem h used) in
        let cand =
          let hint = Option.map (fun h -> String.concat "" (String.split_on_char '#' h)) v.hint in
          match hint with
          | Some h when ok h -> h
          | _ ->
              let k = ref 0 in
              while List.mem (letter !k) used do incr k done;
              letter !k
        in
        Hashtbl.replace names v.vid cand;
        cand
  in
  (* prec: 0 top, 1 left of `->`, 2 argument of a type application *)
  let rec go t prec =
    match prune t with
    | TVar v -> name_of v
    | TRigid r -> r.rname
    | TParam i -> "%" ^ string_of_int (i + 1)
    | TCon (d, []) -> d.dname
    | TCon ({ dname = "Eff"; dns = None; _ }, [ row; a ]) ->
        let r = match prune row with (TEmpty | TExt _) as r -> go r 2 | t -> "{.." ^ go t 2 ^ "}" in
        let s = "Eff " ^ r ^ " " ^ go a 2 in
        if prec >= 2 then "(" ^ s ^ ")" else s
    | TCon (d, args) ->
        let s = d.dname ^ " " ^ String.concat " " (List.map (fun a -> go a 2) args) in
        if prec >= 2 then "(" ^ s ^ ")" else s
    | TApp (f, x) ->
        let s = go f 1 ^ " " ^ go x 2 in
        if prec >= 2 then "(" ^ s ^ ")" else s
    | TFun (a, b) ->
        let s = go a 1 ^ " -> " ^ go b 0 in
        if prec >= 1 then "(" ^ s ^ ")" else s
    | (TEmpty | TExt _) as r ->
        let ls, tail = row_items r in
        (* separated by spaces, applied effects in parentheses (A51); Io first, the rest in the order of their names (N96) *)
        let items = List.map (fun l -> go l 2) ls in
        let key s = if s <> "" && s.[0] = '(' then String.sub s 1 (String.length s - 1) else s in
        let items = List.sort (fun x y -> compare (key x) (key y)) items in
        let items = List.filter (( = ) "Io") items @ List.filter (( <> ) "Io") items in
        let tail = match prune tail with TEmpty -> [] | t -> [ ".." ^ go t 2 ] in
        let effs = String.concat " " items in
        "{" ^ (match tail with [] -> effs | [ t ] -> if effs = "" then t else effs ^ " " ^ t | _ -> effs) ^ "}"
  in
  go t 0
