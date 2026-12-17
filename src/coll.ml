(* Built-ins of Map and Set (reference "Map", "Set")

   The content is a weight-balanced tree (Adams' method; delta 3, ratio 2) held in OCaml (Runtime.tree).
   Keys are compared by calling, through the evaluator, the `compare` implementation (a Ranuncula function) passed by the prelude wrapper.
   Keys are evaluated to weak head normal form when put into the tree (N48). Values stay lazy (thunks).
   Set uses the same tree with unit as the value.

   Functions that need to compare are named #map.* / #set.* and take compare as the first argument.
   The prelude's map.* / set.* wrap them and pass the compare implementation (N47: only functions that compare require compare). *)
open Runtime
open Prims

let size = function Tip -> 0 | Bin (s, _, _, _, _) -> s
let node k v l r = Bin (1 + size l + size r, k, v, l, r)
let delta = 3
let ratio = 2

let single_l k v l = function Bin (_, k2, v2, t2, t3) -> node k2 v2 (node k v l t2) t3 | r -> node k v l r
let double_l k v l = function
  | Bin (_, k2, v2, Bin (_, k3, v3, t2, t3), t4) -> node k3 v3 (node k v l t2) (node k2 v2 t3 t4)
  | r -> single_l k v l r
let single_r k v r = function Bin (_, k2, v2, t1, t2) -> node k2 v2 t1 (node k v t2 r) | l -> node k v l r
let double_r k v r = function
  | Bin (_, k2, v2, t1, Bin (_, k3, v3, t2, t3)) -> node k3 v3 (node k2 v2 t1 t2) (node k v t3 r)
  | l -> single_r k v r l

let balance k v l r =
  let sl = size l and sr = size r in
  if sl + sr <= 1 then node k v l r
  else if sr > delta * sl then
    match r with
    | Bin (_, _, _, rl, rr) -> if size rl < ratio * size rr then single_l k v l r else double_l k v l r
    | Tip -> node k v l r
  else if sl > delta * sr then
    match l with
    | Bin (_, _, _, ll, lr) -> if size lr < ratio * size ll then single_r k v r l else double_r k v r l
    | Tip -> node k v l r
  else node k v l r

(* call the compare implementation f and turn Order into -1 / 0 / 1 *)
let order_arms = [ ready (VHit (0, [])); ready (VHit (1, [])); ready (VHit (2, [])) ]
let ord_slow fv a b =
  let r = apply fv [ a; b ] in
  match select_fast r with
  | Some (k, _) -> k - 1
  | None -> (
      match apply r order_arms with
      | VHit (k, _) -> k - 1
      | _ -> Errors.internal "compare did not return an Order")

(* If the compare implementation is "a function passing both arguments as is to a strict built-in" (the prelude's Num and Text instances),
   call that built-in without the evaluator. The result is the same as calling through the evaluator *)
let direct_prim fv =
  match fv with
  | VClo (2, App (f, [ Ref (0, 0); Ref (0, 1) ]), _, []) -> (
      let pv = match f with Lit l -> Some l.v | Global s -> (match !globals.(s).st with Done v -> Some v | _ -> None) | _ -> None in
      match pv with Some (VPrim (p, [])) when p.parity = 2 && p.pstrict = [ 0; 1 ] -> Some p | _ -> None)
  | _ -> None

let ord f a b =
  let fv = force f in
  match direct_prim fv with
  | Some p -> (
      ignore (force a);
      ignore (force b);
      match select_fast (p.pfn [ a; b ]) with Some (k, _) -> k - 1 | None -> ord_slow fv a b)
  | None -> ord_slow fv a b

(* read Bool, Maybe and Pair values *)
let to_bool v = match apply v [ ready (VHit (0, [])); ready (VHit (1, [])) ] with VHit (0, _) -> true | _ -> false
let some_arm = ready (prim ~strict:false "<some>" 1 (fun l -> VHit (1, l)))
let to_maybe v = match apply v [ ready (VHit (0, [])); some_arm ] with VHit (1, [ x ]) -> Some x | _ -> None
let pair_arm = ready (prim ~strict:false "<pair>" 2 (fun l -> VHit (0, l)))
let to_pair th = match apply (force th) [ pair_arm ] with VHit (0, [ a; b ]) -> (a, b) | _ -> Errors.internal "not a Pair"

(* an unevaluated thunk of the expression applying f to the arguments *)
let app_codes = Array.init 8 (fun n -> App (Ref (0, 0), List.init n (fun i -> Ref (0, i + 1))))
let lazy_app f args =
  let n = List.length args in
  { st = Delayed (app_codes.(n), Fr (Array.of_list (f :: args), Nil)) }

(* evaluate a key to weak head normal form (N48) *)
let whnf k = ignore (force k); k

(* Accumulation of fold (N53): at each step, evaluate the intermediate value (the result of f) to weak head normal form.
   The initial value a is not evaluated (it is evaluated when f uses it). step x acc is the thunk of the next intermediate value *)
let strict_fold step a xs = VTail (List.fold_left (fun acc x -> whnf (step x acc)) a xs)

(* combine new old: the value when the key already exists *)
let rec insert c combine k v = function
  | Tip -> Bin (1, k, v, Tip, Tip)
  | Bin (s, kx, vx, l, r) ->
      let o = ord c k kx in
      if o < 0 then balance kx vx (insert c combine k v l) r
      else if o > 0 then balance kx vx l (insert c combine k v r)
      else Bin (s, k, combine v vx, l, r)

let rec min_kv k v = function Tip -> (k, v) | Bin (_, k2, v2, l, _) -> min_kv k2 v2 l
let rec max_kv k v = function Tip -> (k, v) | Bin (_, k2, v2, _, r) -> max_kv k2 v2 r
let rec delete_min = function Tip -> Tip | Bin (_, _, _, Tip, r) -> r | Bin (_, k, v, l, r) -> balance k v (delete_min l) r
let rec delete_max = function Tip -> Tip | Bin (_, _, _, l, Tip) -> l | Bin (_, k, v, l, r) -> balance k v l (delete_max r)

let glue l r =
  match (l, r) with
  | Tip, _ -> r
  | _, Tip -> l
  | Bin (sl, lk, lv, _, lr), Bin (sr, rk, rv, rl, _) ->
      if sl > sr then let km, vm = max_kv lk lv lr in balance km vm (delete_max l) r
      else let km, vm = min_kv rk rv rl in balance km vm l (delete_min r)

let rec remove c k = function
  | Tip -> Tip
  | Bin (_, kx, vx, l, r) ->
      let o = ord c k kx in
      if o < 0 then balance kx vx (remove c k l) r else if o > 0 then balance kx vx l (remove c k r) else glue l r

let rec find c k = function
  | Tip -> None
  | Bin (_, kx, vx, l, r) -> let o = ord c k kx in if o < 0 then find c k l else if o > 0 then find c k r else Some vx

(* (key, value) list in ascending order. Walk from right to left, pushing to the front (recursion depth is the tree height) *)
let to_list t =
  let rec go acc = function Tip -> acc | Bin (_, k, v, l, r) -> go ((k, v) :: go acc r) l in
  go [] t

(* build a balanced tree from an array of (key, value) in ascending order (linear in n) *)
let of_sorted a =
  let rec build lo hi = if lo >= hi then Tip else
      let m = (lo + hi) / 2 in
      let k, v = a.(m) in
      node k v (build lo m) (build (m + 1) hi)
  in
  build 0 (Array.length a)

let tree th = match force th with VTree t -> t | _ -> Errors.internal "not a Map / Set"
let tv t = VTree t
let unit_th = ready unit_v

(* merge two ascending lists (Set union, intersection, difference) *)
let merge c keep_a keep_b keep_both a b =
  let out = ref [] in
  let rec go a b =
    match (a, b) with
    | [], [] -> ()
    | x :: ra, [] -> if keep_a then out := x :: !out; go ra []
    | [], y :: rb -> if keep_b then out := y :: !out; go [] rb
    | ((ka, _) as x) :: ra, ((kb, _) as y) :: rb ->
        let o = ord c ka kb in
        if o < 0 then ((if keep_a then out := x :: !out); go ra b)
        else if o > 0 then ((if keep_b then out := y :: !out); go a rb)
        else ((if keep_both then out := x :: !out); go ra rb)
  in
  go a b;
  of_sorted (Array.of_list (List.rev !out))


(* name: (type, number of arguments, implementation, positions of arguments not evaluated) *)
let table : (string * (string * int * (thunk list -> value) * int list)) list =
  [
    ("Map.empty", ("Map k v", 0, (fun _ -> tv Tip), []));
    ("Map.singleton", ("k -> v -> Map k v", 2, (fun l -> tv (Bin (1, arg l 0, arg l 1, Tip, Tip))), [ 1 ]));
    ( "#Map.insert-with",
      ( "(k -> k -> Order) -> (v -> v -> v) -> k -> v -> Map k v -> Map k v", 5,
        (fun l -> let f = arg l 1 in tv (insert (arg l 0) (fun nv ov -> lazy_app f [ nv; ov ]) (arg l 2) (arg l 3) (tree (arg l 4)))),
        [ 1; 3 ] ) );
    ( "#Map.insert",
      ("(k -> k -> Order) -> k -> v -> Map k v -> Map k v", 4, (fun l -> tv (insert (arg l 0) (fun nv _ -> nv) (arg l 1) (arg l 2) (tree (arg l 3)))), [ 2 ]) );
    ("#Map.remove", ("(k -> k -> Order) -> k -> Map k v -> Map k v", 3, (fun l -> tv (remove (arg l 0) (arg l 1) (tree (arg l 2)))), []));
    ( "#Map.update",
      ( "(k -> k -> Order) -> (Maybe v -> Maybe v) -> k -> Map k v -> Map k v", 4,
        (fun l ->
          let c = arg l 0 and k = arg l 2 and t = tree (arg l 3) in
          let cur = match find c k t with Some v -> some_v v | None -> none_v in
          match to_maybe (apply (force (arg l 1)) [ ready cur ]) with
          | Some v -> tv (insert c (fun nv _ -> nv) k v t)
          | None -> tv (remove c k t)),
        [ 1 ] ) );
    ( "#Map.get",
      ("(k -> k -> Order) -> k -> Map k v -> Maybe v", 3, (fun l -> match find (arg l 0) (arg l 1) (tree (arg l 2)) with Some v -> some_v v | None -> none_v), []) );
    ("#Map.has?", ("(k -> k -> Order) -> k -> Map k v -> Bool", 3, (fun l -> boolean (find (arg l 0) (arg l 1) (tree (arg l 2)) <> None)), []));
    ("#Map.size", ("Map k v -> Num", 1, (fun l -> VInt (Z.of_int (size (tree (arg l 0))))), []));
    ("Map.to-pairs", ("Map k v -> List (Pair k v)", 1, (fun l -> list_of_thunks (List.map (fun (k, v) -> ready (pair_v k v)) (to_list (tree (arg l 0))))), []));
    ("Map.keys", ("Map k v -> List k", 1, (fun l -> list_of_thunks (List.map fst (to_list (tree (arg l 0))))), []));
    ("#Map.values", ("Map k v -> List v", 1, (fun l -> list_of_thunks (List.map snd (to_list (tree (arg l 0))))), []));
    ( "#Map.map",
      ( "(v -> w) -> Map k v -> Map k w", 2,
        (fun l -> let f = arg l 0 in
          let rec go = function Tip -> Tip | Bin (s, k, v, a, b) -> Bin (s, k, lazy_app f [ v ], go a, go b) in
          tv (go (tree (arg l 1)))),
        [ 0 ] ) );
    (* Map.map-with-key (A68): the keys stay, so the tree keeps its shape *)
    ( "#Map.map-with-key",
      ( "(k -> v -> w) -> Map k v -> Map k w", 2,
        (fun l -> let f = arg l 0 in
          let rec go = function Tip -> Tip | Bin (s, k, v, a, b) -> Bin (s, k, lazy_app f [ k; v ], go a, go b) in
          tv (go (tree (arg l 1)))),
        [ 0 ] ) );
    ( "#Map.filter-with-key",
      ( "(k -> v -> Bool) -> Map k v -> Map k v", 2,
        (fun l -> let p = force (arg l 0) in
          tv (of_sorted (Array.of_list (List.filter (fun (k, v) -> to_bool (apply p [ k; v ])) (to_list (tree (arg l 1))))))),
        [] ) );
    (* filter @(Map k): keeps the keys whose values satisfy the predicate (A59) *)
    ( "#Map.filter",
      ( "(v -> Bool) -> Map k v -> Map k v", 2,
        (fun l -> let p = force (arg l 0) in
          tv (of_sorted (Array.of_list (List.filter (fun (_, v) -> to_bool (apply p [ v ])) (to_list (tree (arg l 1))))))),
        [] ) );
    ( "#Map.from-list-with",
      ( "(k -> k -> Order) -> (v -> v -> v) -> List (Pair k v) -> Map k v", 3,
        (fun l -> let c = arg l 0 and f = arg l 1 in
          tv (List.fold_left (fun t p -> let k, v = to_pair p in insert c (fun nv ov -> lazy_app f [ nv; ov ]) (whnf k) v t) Tip (list_items (arg l 2)))),
        [ 1 ] ) );
    ( "#Map.from-list",
      ( "(k -> k -> Order) -> List (Pair k v) -> Map k v", 2,
        (fun l -> let c = arg l 0 in
          tv (List.fold_left (fun t p -> let k, v = to_pair p in insert c (fun nv _ -> nv) (whnf k) v t) Tip (list_items (arg l 1)))),
        [] ) );
    ( "#Map.union-with",
      ( "(k -> k -> Order) -> (v -> v -> v) -> Map k v -> Map k v -> Map k v", 4,
        (fun l -> let c = arg l 0 and f = arg l 1 in
          tv (List.fold_left (fun t (k, v) -> insert c (fun bv av -> lazy_app f [ av; bv ]) k v t) (tree (arg l 2)) (to_list (tree (arg l 3))))),
        [ 1 ] ) );
    (* Set *)
    ("Set.empty", ("Set a", 0, (fun _ -> tv Tip), []));
    ("Set.singleton", ("a -> Set a", 1, (fun l -> tv (Bin (1, arg l 0, unit_th, Tip, Tip))), []));
    ( "#Set.from-list",
      ( "(a -> a -> Order) -> List a -> Set a", 2,
        (fun l -> let c = arg l 0 in tv (List.fold_left (fun t x -> insert c (fun _ ov -> ov) (whnf x) unit_th t) Tip (list_items (arg l 1)))),
        [] ) );
    ("#Set.insert", ("(a -> a -> Order) -> a -> Set a -> Set a", 3, (fun l -> tv (insert (arg l 0) (fun _ ov -> ov) (arg l 1) unit_th (tree (arg l 2)))), []));
    ("#Set.remove", ("(a -> a -> Order) -> a -> Set a -> Set a", 3, (fun l -> tv (remove (arg l 0) (arg l 1) (tree (arg l 2)))), []));
    ("#Set.has?", ("(a -> a -> Order) -> a -> Set a -> Bool", 3, (fun l -> boolean (find (arg l 0) (arg l 1) (tree (arg l 2)) <> None)), []));
    ("#Set.size", ("Set a -> Num", 1, (fun l -> VInt (Z.of_int (size (tree (arg l 0))))), []));
    ("#Set.to-list", ("Set a -> List a", 1, (fun l -> list_of_thunks (List.map fst (to_list (tree (arg l 0))))), []));
    ( "#Set.union",
      ("(a -> a -> Order) -> Set a -> Set a -> Set a", 3, (fun l -> tv (merge (arg l 0) true true true (to_list (tree (arg l 1))) (to_list (tree (arg l 2))))), []) );
    ( "#Set.intersection",
      ("(a -> a -> Order) -> Set a -> Set a -> Set a", 3, (fun l -> tv (merge (arg l 0) false false true (to_list (tree (arg l 1))) (to_list (tree (arg l 2))))), []) );
    ( "#Set.difference",
      ("(a -> a -> Order) -> Set a -> Set a -> Set a", 3, (fun l -> tv (merge (arg l 0) true false false (to_list (tree (arg l 1))) (to_list (tree (arg l 2))))), []) );
    ( "#Set.subset?",
      ( "(a -> a -> Order) -> Set a -> Set a -> Bool", 3,
        (fun l -> let c = arg l 0 and a = tree (arg l 1) and b = tree (arg l 2) in
          boolean (size a <= size b && List.for_all (fun (k, _) -> find c k b <> None) (to_list a))),
        [] ) );
    (* filter @Set: the order of the kept elements does not change, so no comparison is needed *)
    ( "#Set.filter",
      ( "(a -> Bool) -> Set a -> Set a", 2,
        (fun l -> let p = force (arg l 0) in
          tv (of_sorted (Array.of_list (List.filter (fun (k, _) -> to_bool (apply p [ k ])) (to_list (tree (arg l 1))))))),
        [] ) );
    ( "#Set.fold",
      ( "(b -> a -> b) -> b -> Set a -> b", 3,
        (fun l -> let f = arg l 0 in strict_fold (fun (k, _) acc -> lazy_app f [ acc; k ]) (arg l 1) (to_list (tree (arg l 2)))),
        [ 0; 1 ] ) );
  ]

(* ---- commonly used list.* functions (D46) ----
   New lists are built lazily: the rest is an unevaluated thunk calling the same built-in
   (so it combines with the infinite lists of list.iterate). Functions that look at every element loop in OCaml *)
let self_ref : (string, value) Hashtbl.t = Hashtbl.create 8
let self name = ready (Hashtbl.find self_ref name)

(* non-integer values are handled as is (list.range 1/2 2 is 1/2 3/2). Integers stay in Z *)
let range_fn l =
  let a = arg l 0 and b = arg l 1 in
  if num_cmp a b > 0 then nil_v else cons_v a (lazy_app (self "List.range") [ ready (num_add a (ready (VInt Z.one))); b ])

(* the numbers from a while below b (`[a .. b]`, A34): the elements of list.range a b that are below b *)
let range_until_fn l =
  let a = arg l 0 and b = arg l 1 in
  if num_cmp a b >= 0 then nil_v else cons_v a (lazy_app (self "#List.range-until") [ ready (num_add a (ready (VInt Z.one))); b ])

let map_fn l =
  let f = arg l 0 in
  match uncons (arg l 1) with None -> nil_v | Some (h, t) -> cons_v (lazy_app f [ h ]) (lazy_app (self "#List.map") [ f; t ])

let filter_fn l =
  let p = arg l 0 in
  let pv = force p in
  let rec go th =
    match uncons th with
    | None -> nil_v
    | Some (h, t) -> if to_bool (apply pv [ h ]) then cons_v h (lazy_app (self "#List.filter") [ p; t ]) else go t
  in
  go (arg l 1)

let unique_fn l =
  let c = arg l 0 in
  let rec go seen th =
    match uncons th with
    | None -> nil_v
    | Some (h, t) ->
        if find c h seen <> None then go seen t
        else
          let seen = insert c (fun _ ov -> ov) h unit_th seen in
          cons_v h (lazy_app (self "#List.unique") [ c; ready (VTree seen); t ])
  in
  go (tree (arg l 1)) (arg l 2)

let list_length th =
  let rec go th n = match uncons th with None -> n | Some (_, t) -> go t (n + 1) in
  go th 0

(* #List.back-info m xs: the length of xs and its last m elements (list patterns with elements after `..`; A22) *)
let back_info l =
  let m = Z.to_int (int (arg l 0)) in
  let q = Queue.create () in
  let rec go th n =
    match uncons th with
    | None -> n
    | Some (h, t) ->
        Queue.push h q;
        if Queue.length q > m then ignore (Queue.pop q);
        go t (n + 1)
  in
  let n = go (arg l 1) 0 in
  pair_v (ready (VInt (Z.of_int n))) (ready (list_of_thunks (List.of_seq (Queue.to_seq q))))

let list_table : (string * (string * int * (thunk list -> value) * int list)) list =
  [
    ("List.range", ("Num -> Num -> List Num", 2, range_fn, []));
    ("#List.range-until", ("Num -> Num -> List Num", 2, range_until_fn, []));
    ("#List.map", ("(a -> b) -> List a -> List b", 2, map_fn, [ 0 ]));
    ("#List.filter", ("(a -> Bool) -> List a -> List a", 2, filter_fn, []));
    ("#List.unique", ("(a -> a -> Order) -> Set a -> List a -> List a", 3, unique_fn, []));
    ("#List.back-info", ("Num -> List a -> Pair Num (List a)", 2, back_info, []));
    ("#List.length", ("List a -> Num", 1, (fun l -> VInt (Z.of_int (list_length (arg l 0)))), []));
    ( "#List.reverse",
      ( "List a -> List a", 1,
        (fun l -> let rec go th acc = match uncons th with None -> acc | Some (h, t) -> go t (cons_v h (ready acc)) in go (arg l 0) nil_v),
        [] ) );
    ( "#List.fold",
      ( "(b -> a -> b) -> b -> List a -> b", 3,
        (fun l -> let f = arg l 0 in
          (* at each step, evaluate the intermediate value to weak head normal form (N53) *)
          let rec go th acc = match uncons th with None -> acc | Some (h, t) -> go t (whnf (lazy_app f [ acc; h ])) in
          VTail (go (arg l 2) (arg l 1))),
        [ 0; 1 ] ) );
    ( "List.sort-by",
      ( "(a -> a -> Order) -> List a -> List a", 2,
        (fun l -> let c = arg l 0 in list_of_thunks (List.stable_sort (fun a b -> ord c a b) (list_items (arg l 1)))),
        [] ) );
    (* the element whose compare result is o (gt for maximum, lt for minimum). The earlier one if equal *)
    ( "#List.best",
      ( "(a -> a -> Order) -> Num -> List a -> Maybe a", 3,
        (fun l -> let c = arg l 0 and o = Z.to_int (int (arg l 1)) in
          match list_items (arg l 2) with
          | [] -> none_v
          | x :: r -> some_v (List.fold_left (fun best y -> if ord c y best = o then y else best) x r)),
        [] ) );
  ]

let table = table @ list_table

let () =
  List.iter (fun (n, (_, k, f, lz)) ->
      Hashtbl.replace self_ref n (VPrim ({ pname = n; parity = k; pstrict = List.filter (fun i -> not (List.mem i lz)) (List.init k Fun.id); pfn = f }, [])))
    list_table

let () =
  Prims.extra := List.map (fun (n, (t, k, f, _)) -> (n, (t, k, f))) table @ !Prims.extra;
  Prims.lazy_args := List.map (fun (n, (_, _, _, lz)) -> (n, lz)) table @ !Prims.lazy_args

let init () = ()
