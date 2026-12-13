(* Intermediate representation and the lazy (call-by-need) evaluator

   Variables are referred to not by name but by "which frame outward, which slot" (Ref).
   A frame is the arguments of a lambda, a `:` binding, or the dictionary arguments of a top-level definition.
   All arguments are passed as thunks; a value computed once is stored in the thunk and shared.

   The evaluator pushes "what to do next" (continuation frames) onto its own array instead of the OCaml stack.
   When the array is full, it is copied into an array of the next Fibonacci size.
   So the depth of non-tail recursion is limited only by available memory (reference "Recursion depth").

   Tail positions (reference "Tail position"):
   - Function application moves to evaluating the body without pushing a frame.
   - Evaluating a thunk pushes an update frame that stores the value afterwards. If the frame just below
     is an update frame, the new thunk becomes a forward (Ind) to that thunk instead of pushing.
     A thunk evaluated in tail position has the same value as the outer thunk, so the meaning does not change.
     This makes chains of evaluating the arm chosen by `#case` or by case analysis on a sum-type value run in constant memory. *)

type code =
  | Lit of lit
  | Ref of int * int
  | Global of int
  | Lam of int * code
  | Enter of code (* a top-level definition without dictionary arguments: push an empty frame *)
  | Bind of code * code
  | BindN of code list * code (* a group of bindings that see each other (a { } block, A1) *)
  | App of code * code list
  | Hole of hole (* a hole filled later with the result of type-directed instance selection *)
  | Guard of int * code (* body of a non-function binding with dictionary arguments (0.26, B-1): marks the binding/dictionary pair as being evaluated *)

and lit = { v : value; mutable th : thunk option }
and hole = { mutable target : code option }

and value =
  (* Num (exact rational; D61): VInt if the denominator is 1, otherwise VRat (reduced, denominator 2 or more) *)
  | VInt of Z.t
  | VRat of Rat.t
  | VFloat of float
  | VText of string
  | VBytes of string (* Bytes (D64): an immutable sequence of bytes 0-255 *)
  | VArray of thunk array
  | VClo of int * code * env * thunk list
  | VPrim of prim * thunk list
  | VIo of io
  | VHit of int * thunk list (* for display: the chosen arm *)
  | VDummy of int (* for display: argument of a trial call *)
  | VTail of thunk (* result of a built-in: continue by evaluating this thunk in tail position *)
  | VTree of tree (* content of Map and Set (Coll's weight-balanced tree). Set does not use the values *)

(* node of a weight-balanced tree: size, key (evaluated to weak head normal form), value, left, right *)
and tree = Tip | Bin of int * thunk * thunk * tree * tree

(* A computation of type Eff (A43; reference "Io and input/output"). Prims.run_eff performs it.
   IoAct is an operation of the effect Io: it holds "what to do" as an action, so new kinds of operations (such as calling
   external functions) can be added in the same form as the built-in I/O. IoOp is an operation of another effect.
   IoHandle runs a computation under a handler; IoResume continues a computation stopped at an operation (resume) *)
and io =
  | IoPure of thunk
  | IoThen of thunk * thunk
  | IoAll of thunk
  | IoAct of action * thunk list
  | IoOp of string * thunk list
  | IoHandle of thunk * handler
  | IoResume of resumption * thunk

(* afails: the action returns a Result value; Err e becomes the operation Fail.fail e (A43-2) *)
and action = { aname : string; arun : thunk list -> value; afails : bool; astdio : bool (* a built-in standard input/output operation (Test.run-io; A1) *) }

(* arms of a handler: operation name, arm function (taking the arguments and resume), whether its value is wrapped in pure *)
and handler = { hops : (string * thunk * bool) list; hpure : (thunk * bool) option }

(* frames of a running computation (top first) *)
and kframe =
  | KThen of thunk (* function that receives the result *)
  | KAll of thunk list * thunk list (* remaining computations and collected results (reversed) *)
  | KHandle of handler

(* the frames from an operation up to (and including) its handler; usable once *)
and resumption = { kframes : kframe list; mutable used : bool }

(* pstrict: positions of arguments evaluated to weak head normal form before the call *)
and prim = { pname : string; parity : int; pstrict : int list; pfn : thunk list -> value }
and thunk = { mutable st : tstate }
and tstate = Delayed of code * env | Evaluating | Ind of thunk | Done of value
and env = Nil | Fr of thunk array * env

let globals : thunk array ref = ref [||]
let ready v = { st = Done v }
let lit v = Lit { v; th = None }

let target h = match h.target with Some c -> c | None -> Errors.internal "unresolved implementation"

let rec lookup env h =
  match env with
  | Fr (vals, p) -> if h = 0 then vals else lookup p (h - 1)
  | Nil -> Errors.internal "no frame"

let rec split n l = if n = 0 then ([], l) else match l with x :: r -> let a, b = split (n - 1) r in (x :: a, b) | [] -> ([], [])

let not_fn () = Errors.runtime_err (Msg.p "R0005" "tried to apply arguments to a value that is not a function")
let loop_err () = Errors.runtime_err (Msg.p "R0004" "the value requires its own result to be computed (infinite loop)")

(* ---- memory limit (reference "Recursion depth": a limit the user can change; 0 means no limit) ---- *)
let max_memory = ref 0

(* the limit in KB (so the 31-bit-int browser build can represent limits over 1GB). 0 uses max_memory (bytes) *)
let max_memory_kb = ref 0
let out_of_memory () = Errors.runtime_err (Msg.p "R0001" "out of memory")

let over_count = ref 0

(* C1: a value of about `bytes` bytes (a Z.t) that is about to be made at once. Fails with R0001 before the allocation when it
   alone exceeds the memory limit *)
let check_alloc (bytes : Z.t) =
  let limit_kb = if !max_memory_kb > 0 then !max_memory_kb else !max_memory / 1024 in
  if limit_kb > 0 && Z.gt bytes (Z.mul (Z.of_int limit_kb) (Z.of_int 1024)) then out_of_memory ()

let () = Num.size_check := check_alloc

(* called right before evaluation starts (after type checking). The browser build takes its memory baseline here *)
let eval_start : (unit -> unit) ref = ref (fun () -> ())

(* Estimate (KB) for environments where usage cannot be measured (such as a browser Worker; Sysio.heap_kb is None).
   Estimated from the depth of the evaluation stack (set after the continuation stack is defined) *)
let estimate_kb : (unit -> int) ref = ref (fun () -> 0)

let check_memory () =
  let limit_kb = if !max_memory_kb > 0 then !max_memory_kb else !max_memory / 1024 in
  if limit_kb > 0 then begin
    (* fail after exceeding Sysio.over_limit_checks times in a row (once natively) *)
    let kb = match Sysio.heap_kb () with Some kb -> kb | None -> !estimate_kb () in
    match kb with
    | kb when kb > limit_kb ->
        incr over_count;
        if !over_count >= Sysio.over_limit_checks then (over_count := 0; out_of_memory ())
    | _ -> over_count := 0
  end

(* ---- continuation stack ---- *)
type frame =
  | KNone
  | KUpdate of thunk * code * env (* store the thunk's value. Holds code and env to restore it on failure *)
  | KApply of thunk list (* apply the remaining arguments to the value *)
  | KArgs of code list * env (* apply arguments not yet made into thunks (see app_codes) *)
  | KPrim of prim * thunk list * int (* evaluating the i-th argument of a built-in *)
  | KGuard of int * thunk array (* binding/dictionary pair being evaluated; unmarked when the value is known *)

let stk = ref (Array.make 1597 KNone)
let fib_prev = ref 987
let sp = ref 0
let base = ref 0

(* 512 bytes per frame (close to the JS heap growth measured for deep recursion in Node.js) *)
let () = estimate_kb := fun () -> !sp / 2

(* copy into an array of the next Fibonacci size *)
let grow () =
  let n = Array.length !stk in
  let m = n + !fib_prev in
  fib_prev := n;
  check_memory ();
  let a = try Array.make m KNone with Out_of_memory | Invalid_argument _ -> out_of_memory () in
  Array.blit !stk 0 a 0 n;
  stk := a

let push f =
  if !sp >= Array.length !stk then grow ();
  Array.unsafe_set !stk !sp f;
  incr sp

let steps = ref 0

(* ret does not clear the frames it pops (a write into the large stack array costs a write barrier each time).
   The popped frames above sp are cleared here every 65536 steps, so they keep values alive only for a short while.
   Frames above sp up to the highest one used are all filled, and the rest are KNone, so clearing stops at the first KNone *)
let clear_popped () =
  let a = !stk in
  let n = Array.length a in
  let rec go k = if k < n then match Array.unsafe_get a k with KNone -> () | _ -> Array.unsafe_set a k KNone; go (k + 1) in
  go !sp

let periodic () = clear_popped (); check_memory ()

(* built-ins that loop for a long time without the evaluator (list.* etc.) also check memory usage at the same interval *)
let tick () =
  incr steps;
  if !steps land 0xFFFF = 0 then periodic ()

let rec is_ready th = match th.st with Done _ -> true | Ind t -> is_ready t | _ -> false

let dummy_thunk = ready (VInt Z.zero)

(* build a Num value (VInt if the denominator is 1) *)
let num_v (q : Rat.t) = if Z.equal q.den Z.one then VInt q.num else VRat q

let delay c env =
  match c with
  | Ref (h, i) -> (lookup env h).(i)
  | Global s -> !globals.(s)
  | Lit l -> (match l.th with Some t -> t | None -> let t = ready l.v in l.th <- Some t; t)
  | Lam (n, body) -> ready (VClo (n, body, env, []))
  | _ -> { st = Delayed (c, env) }

(* the argument thunks of an application. The list is as long as the arguments written in one application, so plain recursion
   (no reversal, unlike the tail-recursive List.map this library uses) is safe *)
let rec delay_args args env = match args with [] -> [] | a :: r -> let t = delay a env in t :: delay_args r env

(* The position of the first strict argument at or after i that is not yet evaluated (for primk).
   ps (a built-in's pstrict) is in ascending order, so it is walked together with the arguments *)
let rec next_strict i j ps l =
  match ps with
  | [] -> None
  | k :: r -> (
      match l with
      | [] -> None
      | th :: l' -> if k > j then next_strict i (j + 1) ps l' else if j >= i && not (is_ready th) then Some j else next_strict i (j + 1) r l')

(* binding/dictionary pairs being evaluated (0.26, B-1). The same thunk (physically) is treated as the same dictionary *)
let guards : (int * thunk array) list ref = ref []
let same_dicts a b = Array.length a = Array.length b && Array.for_all2 ( == ) a b
let remove_guard slot vals =
  let rec rm = function [] -> [] | ((s, v) as g) :: r -> if s = slot && v == vals then r else g :: rm r in
  guards := rm !guards

(* The frame of a call with n parameters: the arguments already held, then new ones up to n. Also returns the arguments left over *)
let frame_of n have args =
  let a = Array.make n dummy_thunk in
  let rec fill i l = match l with x :: r when i < n -> Array.unsafe_set a i x; fill (i + 1) r | _ -> (i, l) in
  let i, _ = fill 0 have in
  let _, rest = fill i args in
  (a, rest)

let rec ev c env =
  incr steps;
  if !steps land 0xFFFF = 0 then periodic ();
  match c with
  | Lit l -> ret l.v
  | Ref (h, i) -> fth (lookup env h).(i)
  | Global s -> fth !globals.(s)
  | Lam (n, body) -> ret (VClo (n, body, env, []))
  | Enter body -> ev body (Fr ([||], Nil))
  | Bind (rhs, body) ->
      let vals = [| dummy_thunk |] in
      let fr = Fr (vals, env) in
      (* If the right side is a name or constant, share that thunk (a new thunk would keep the outer environment alive
         while unevaluated and hold on to old values; e.g. bindings inserted by #case). Only Ref (0, _) pointing to itself stays lazy *)
      vals.(0) <- (match rhs with Ref (0, _) -> { st = Delayed (rhs, fr) } | _ -> delay rhs fr);
      ev body fr
  | BindN (rhss, body) ->
      let vals = Array.make (List.length rhss) dummy_thunk in
      let fr = Fr (vals, env) in
      List.iteri (fun j rhs -> vals.(j) <- (match rhs with Ref (0, _) -> { st = Delayed (rhs, fr) } | _ -> delay rhs fr)) rhss;
      ev body fr
  | App (f, args) -> (
      match f with
      | Global s -> (
          match !globals.(s).st with
          | Done fv ->
              (* arguments beyond the function's arity are applied to its result: keep them as code (see app_codes) *)
              let m = match fv with VClo (n, _, _, have) -> n - List.length have | VPrim (p, have) -> p.parity - List.length have | _ -> max_int in
              let rec take i l = match l with a :: r when i < m -> delay a env :: take (i + 1) r | _ -> (match l with [] -> () | _ -> push (KArgs (l, env))); [] in
              app fv (take 0 args)
          | _ -> push (KArgs (args, env)); ev f env)
      | _ -> push (KArgs (args, env)); ev f env)
  | Hole h -> ev (target h) env
  | Guard (slot, body) ->
      let vals = match env with Fr (v, _) -> v | Nil -> [||] in
      if List.exists (fun (s, v) -> s = slot && same_dicts v vals) !guards then loop_err ();
      guards := (slot, vals) :: !guards;
      push (KGuard (slot, vals));
      ev body env

(* evaluate a thunk in tail position *)
and fth th =
  match th.st with
  | Done v -> ret v
  | Ind t -> fth t
  | Evaluating -> loop_err ()
  | Delayed (c, e) ->
      (if !sp > !base then
         match Array.unsafe_get !stk (!sp - 1) with
         | KUpdate (t0, _, _) -> th.st <- Ind t0
         | _ -> push (KUpdate (th, c, e)); th.st <- Evaluating
       else (push (KUpdate (th, c, e)); th.st <- Evaluating));
      ev c e

and ret v =
  if !sp = !base then v
  else begin
    decr sp;
    let f = Array.unsafe_get !stk !sp in
    match f with
    | KUpdate (t, _, _) -> t.st <- Done v; ret v
    | KApply args -> app v args
    | KArgs (cs, e) -> app_codes v cs e
    | KPrim (p, args, i) -> primk p args (i + 1)
    | KGuard (slot, vals) -> remove_guard slot vals; ret v
    | KNone -> Errors.internal "empty continuation"
  end

and app f args =
  match args with
  | [] -> ret f
  | _ -> (
      match f with
      | VClo (n, body, cenv, have) ->
          let nh = List.length have and na = List.length args in
          if nh + na < n then ret (VClo (n, body, cenv, have @ args))
          else
            let vals, rest = frame_of n have args in
            (match rest with [] -> () | _ -> push (KApply rest));
            ev body (Fr (vals, cenv))
      | VPrim (p, have) ->
          let nh = List.length have and na = List.length args in
          if nh + na < p.parity then ret (VPrim (p, have @ args))
          else if nh + na = p.parity then primk p (match have with [] -> args | _ -> have @ args) 0
          else
            let now, rest = split (p.parity - nh) args in
            push (KApply rest);
            primk p (have @ now) 0
      | _ -> not_fn ())

(* Apply a value to arguments given as code in environment e. If the value is a sum-type value in the form constructors build
   and is given exactly one argument per arm, evaluate the chosen arm directly: the other arms never become thunks.
   This is the same as making every argument a thunk and applying (the chosen arm's thunk would be used only here) *)
and app_codes v cs e =
  match v with
  | VClo (n, Ref (0, k), _, []) when List.compare_length_with cs n = 0 -> ev (List.nth cs k) e
  | VClo (n, App (Ref (0, k), fargs), cenv, []) when List.compare_length_with cs n = 0 && List.for_all (function Ref (h, _) -> h >= 1 | _ -> false) fargs ->
      let fields = List.map (function Ref (h, i) -> (lookup cenv (h - 1)).(i) | _ -> assert false) fargs in
      (match fields with [] -> () | _ -> push (KApply fields));
      ev (List.nth cs k) e
  | _ -> app v (delay_args cs e)

(* built-ins: evaluate strict arguments in order from the i-th, then call.
   pstrict is in ascending order, so it is walked together with the arguments *)
and primk p args i =
  match next_strict i 0 p.pstrict args with
  | Some j -> push (KPrim (p, args, j)); fth (List.nth args j)
  | None -> (match p.pfn args with VTail th -> fth th | v -> ret v)

(* Call the evaluator from OCaml. The current stack position is the bottom; return the value when it gets back there.
   On failure, restore the thunks that were being evaluated *)
let run_from f =
  let saved = !base in
  base := !sp;
  match f () with
  | v -> base := saved; v
  | exception e ->
      for k = !sp - 1 downto !base do
        (match Array.unsafe_get !stk k with
         | KUpdate (t, c, en) -> t.st <- Delayed (c, en)
         | KGuard (slot, vals) -> remove_guard slot vals
         | _ -> ())
      done;
      sp := !base;
      clear_popped ();
      base := saved;
      let e = match e with Out_of_memory -> (try out_of_memory () with e' -> e') | e -> e in
      raise e

let rec force t =
  match t.st with
  | Done v -> v
  | Ind t' -> (match t'.st with Done v -> t.st <- Done v; v | _ -> force t')
  | _ -> run_from (fun () -> fth t)

let apply f args = match args with [] -> f | _ -> run_from (fun () -> app f args)
let eval c env = run_from (fun () -> ev c env)

(* shrink the stack back after evaluation *)
let reset_stack () =
  guards := [];
  stk := Array.make 1597 KNone;
  fib_prev := 987;
  sp := 0;
  base := 0

(* release global values and the stack after a run (for the browser build, which runs again in the same process) *)
let release () =
  reset_stack ();
  globals := [||]

let load_globals codes =
  reset_stack ();
  globals := Array.map (fun c -> { st = Delayed (c, Nil) }) codes

(* Text of code for debugging (RANA_DUMP_IR; see Driver). `r1.0` is slot 0 of the frame 1 out, `g12` is global slot 12 *)
let rec show_code ?(name = fun g -> "g" ^ string_of_int g) c =
  let sc = show_code ~name in
  match c with
  | Lit { v = VInt z; _ } -> Z.to_string z
  | Lit { v = VText t; _ } -> Printf.sprintf "%S" t
  | Lit { v = VPrim (p, _); _ } -> "#" ^ p.pname
  | Lit _ -> "<lit>"
  | Ref (h, i) -> Printf.sprintf "r%d.%d" h i
  | Global g -> name g
  | Lam (n, b) -> Printf.sprintf "(\\%d. %s)" n (sc b)
  | Enter b -> Printf.sprintf "(enter %s)" (sc b)
  | Bind (r, b) -> Printf.sprintf "(let %s in %s)" (sc r) (sc b)
  | BindN (rs, b) -> Printf.sprintf "(letrec [%s] in %s)" (String.concat "; " (List.map sc rs)) (sc b)
  | App (f, args) -> Printf.sprintf "(%s)" (String.concat " " (List.map sc (f :: args)))
  | Hole { target = Some t } -> sc t
  | Hole { target = None } -> "<hole>"
  | Guard (slot, b) -> Printf.sprintf "(guard %d %s)" slot (sc b)

(* Read the arm of a sum-type value (Scott encoding) without calling the evaluator. If the value has the form constructors build
   (\ arms... , armk fields...), return the chosen arm's index and the field thunks.
   For any other form, None (the caller applies the value to arms to find out).
   This gives the same result as evaluating the value's body *)
let select_fast v =
  match v with
  | VClo (_, Ref (0, k), _, []) -> Some (k, [])
  | VClo (_, App (Ref (0, k), args), cenv, []) -> (
      try
        Some
          ( k,
            List.map
              (function Ref (h, i) when h >= 1 -> (lookup cenv (h - 1)).(i) | _ -> raise Exit)
              args )
      with Exit -> None)
  | _ -> None
