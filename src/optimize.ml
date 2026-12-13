(* Simplification of the intermediate code (Runtime.code) before evaluation

   Expansion of `case`, patterns and `do` produces many `let`s (Bind) that only rename a variable, or whose value is used
   once right away (the scrutinee of a `case` on a Bool, for example). Each Bind allocates a frame and a thunk at run time.
   This pass removes them without changing the meaning:

   - A Bind whose right side is a variable, a global or a constant is replaced by that right side at every use.
   - A Bind whose variable is not used is dropped (evaluation is lazy, so the right side was never evaluated).
   - A Bind whose variable is used exactly once, not inside a lambda, has its right side moved to that use. Under call-by-need
     the right side was evaluated at most once either way; a use inside a lambda could be evaluated many times, so it is kept.

   Variables are de Bruijn pairs Ref (h, i): h frames outward, slot i. Lam, Bind and BindN open a frame (the right side of a
   Bind is inside its own frame, so it can refer to itself); Enter starts from an empty environment. A Bind whose right side
   refers to itself is kept. Code that contains Guard (which looks at the frame it runs in) or an unresolved Hole is left as
   it is. *)

open Runtime

exception Keep
exception Unused of code

(* the code of a resolved hole, or Keep *)
let hole_code h = match h.target with Some t -> t | None -> raise Keep

(* number of uses of slot 0 of the frame k levels out, and whether one of them is inside a lambda *)
let rec uses k c (acc : int ref) (in_lam : bool ref) lam =
  match c with
  | Ref (h, _) -> if h = k then (incr acc; if lam then in_lam := true)
  | Lit _ | Global _ | Enter _ -> ()
  | Lam (_, b) -> uses (k + 1) b acc in_lam true
  | Bind (r, b) -> uses (k + 1) r acc in_lam lam; uses (k + 1) b acc in_lam lam
  | BindN (rs, b) -> List.iter (fun r -> uses (k + 1) r acc in_lam lam) rs; uses (k + 1) b acc in_lam lam
  | App (f, args) -> uses k f acc in_lam lam; List.iter (fun a -> uses k a acc in_lam lam) args
  | Hole h -> uses k (hole_code h) acc in_lam lam
  | Guard _ -> raise Keep

(* add d to the frame numbers h >= cut (references that point outside the code) *)
let rec shift d cut c =
  match c with
  | Ref (h, i) -> if h >= cut then Ref (h + d, i) else c
  | Lit _ | Global _ | Enter _ -> c
  | Lam (n, b) -> Lam (n, shift d (cut + 1) b)
  | Bind (r, b) -> Bind (shift d (cut + 1) r, shift d (cut + 1) b)
  | BindN (rs, b) -> BindN (List.map (shift d (cut + 1)) rs, shift d (cut + 1) b)
  | App (f, args) -> App (shift d cut f, List.map (shift d cut) args)
  | Hole h -> shift d cut (hole_code h)
  | Guard _ -> raise Keep

(* remove the frame k levels out: its slot 0 becomes repl (code valid outside that frame), deeper frames move in by one *)
let rec remove k repl c =
  match c with
  | Ref (h, i) -> if h = k then shift k 0 repl else if h > k then Ref (h - 1, i) else c
  | Lit _ | Global _ | Enter _ -> c
  | Lam (n, b) -> Lam (n, remove (k + 1) repl b)
  | Bind (r, b) -> Bind (remove (k + 1) repl r, remove (k + 1) repl b)
  | BindN (rs, b) -> BindN (List.map (remove (k + 1) repl) rs, remove (k + 1) repl b)
  | App (f, args) -> App (remove k repl f, List.map (remove k repl) args)
  | Hole h -> remove k repl (hole_code h)
  | Guard _ -> raise Keep

let atomic = function Ref _ | Global _ | Lit _ -> true | _ -> false

(* simplify from the leaves up *)
let rec simplify c =
  match c with
  | Ref _ | Lit _ | Global _ -> c
  | Lam (n, b) -> Lam (n, simplify b)
  | Enter b -> Enter (simplify b)
  | BindN ([ r ], b) -> simplify (Bind (r, b)) (* one binding: the same frame as Bind *)
  | BindN (rs, b) -> BindN (List.map simplify rs, simplify b)
  | App (f, args) -> (
      match (simplify f, List.map simplify args) with
      | App (g, a0), args -> App (g, a0 @ args) (* (f a) b is f a b *)
      | f, args -> App (f, args))
  | Hole h -> ( match h.target with Some t -> simplify t | None -> c)
  | Guard (s, b) -> Guard (s, simplify b)
  | Bind (r, b) -> (
      let r = simplify r and b = simplify b in
      try
        let n = ref 0 and in_lam = ref false in
        uses 0 b n in_lam false;
        (* not used: the right side is never evaluated (also when it refers to itself) *)
        if !n = 0 then raise_notrace (Unused (remove 0 (Lit { v = VInt Z.zero; th = None }) b));
        let n_self = ref 0 and lam_self = ref false in
        uses 0 r n_self lam_self false;
        if !n_self > 0 then raise Keep;
        (* the right side as code outside the frame (it does not refer to slot 0) *)
        let outer = shift (-1) 1 r in
        if atomic r || !n = 0 || (!n = 1 && not !in_lam) then simplify_once (remove 0 outer b) else Bind (r, b)
      with
      | Keep -> Bind (r, b)
      | Unused b' -> b')

(* after an inlining the head of an application may have become an application again *)
and simplify_once c = match c with App (App (g, a0), args) -> App (g, a0 @ args) | _ -> c

(* Very large or deeply nested code (generated for long lists or `|>` chains) is left as it is: the pass is not
   tail-recursive and counts uses once per binding *)
let small c =
  let budget = ref 20000 in
  let rec go d c =
    decr budget;
    if !budget < 0 || d > 500 then raise Exit;
    match c with
    | Ref _ | Lit _ | Global _ -> ()
    | Lam (_, b) | Enter b | Guard (_, b) -> go (d + 1) b
    | Bind (r, b) -> go (d + 1) r; go (d + 1) b
    | BindN (rs, b) -> List.iter (go (d + 1)) rs; go (d + 1) b
    | App (f, args) -> go (d + 1) f; List.iter (go (d + 1)) args
    | Hole h -> Option.iter (go (d + 1)) h.target
  in
  try go 0 c; true with Exit -> false

let code c = if Sys.getenv_opt "RANA_NO_OPT" = None && small c then (try simplify c with Keep | Stack_overflow -> c) else c
