(* Lowering the surface syntax (Syntax) to the core syntax (Core)

   - Expressions: interpolation, list and map literals, lambdas with named and pattern parameters, { } blocks (LetRec),
     do (a chain of `then`), case, #record / #copy (kept as Sugar for the name resolution stage), #re, `@`.
   - Namespaces: type definitions become a core type (Sum / alias), constructors, accessors in the namespace of the type's name,
     and derived implementations. Bindings become annotations, definitions, declarations (annotations with holes) and implementations.
   Names inserted by expansion point to the prelude (#prelude.X) or to a full name from the root (#root.A.B.x). *)
open Errors
module S = Syntax
open Core

let prelude name pos = Var ("#prelude." ^ name, pos)
let rooted name pos = Var ("#root." ^ name, pos)

(* information on types defined with `type`. The key is the full name from root (prelude types use just the name) *)
type sum_info = {
  si_full : string;
  si_path : string list option; (* namespace of the definition (None for the prelude) *)
  si_nparams : int;
  si_ctors : (string * expr list * string list option) list; (* full name, field types, field names *)
}

type xitem =
  | XType of string * expr * pos (* core type: Sum (Fields ...) or an alias, with Lam (Type...) for parameters *)
  | XAnn of string * expr * pos * (string * pos * (string * pos) list) list (* annotation without holes, where-constraints *)
  | XDef of string * expr * pos
  | XDecl of string * expr * pos (* annotation with holes: a name with per-type implementations *)
  | XImpl of string * expr * expr * pos * sum_info option (* name @Type: rhs (the info is set for derived implementations) *)
  | XNs of xns
  | XDeprecated of string * pos * string
  | XEffect of string * int * pos (* effect declaration: name, number of type parameters *)

and xns = { xname : string; xpath : string list; xpos : pos; xitems : xitem list }

(* right sides of core types and display names of their constructors (used for printing values) *)
let sum_ctors : (expr * string list) list ref = ref []

(* right sides of constructors and accessors defined automatically (excluded from test collection) *)
let generated : expr list ref = ref []

let warnings : (pos * Msg.t) list ref = ref []

(* full names of accessors not created (fields not shared; used for hints in errors) *)
let uncommon_fields : string list ref = ref []

(* full names of user namespaces (targets of namespace aliases) *)
let user_namespaces : string list ref = ref []

let sum_table : (string, sum_info) Hashtbl.t = Hashtbl.create 16

(* right side of the compare implementation made by `derive <` (dropped if a field type has no compare) *)
let derived_compare : expr list ref = ref []

(* extern declarations: index -> (type, module file, function name, full name, position) *)
let externs : (int * (expr * string * string * string * pos)) list ref = ref []

(* operations of effects (A43): full name of the operation -> number of arguments; full name of the effect -> its operations *)
let op_keys : (string, int) Hashtbl.t = Hashtbl.create 16
let effect_ops : (string, string list) Hashtbl.t = Hashtbl.create 8

let initial_namespaces =
  [ "Num"; "Float"; "Text"; "Bytes"; "Array"; "List"; "Map"; "Set"; "Maybe"; "Result"; "Math"; "Io"; "Path"; "Random"; "Regex"; "Debug"; "Test";
    "Run"; "Pair"; "Rana" ]

let reset () =
  externs := []; sum_ctors := []; generated := []; derived_compare := []; warnings := []; uncommon_fields := []; user_namespaces := [];
  Hashtbl.reset sum_table; Hashtbl.reset op_keys; Hashtbl.reset effect_ops

let counter = ref 0
let fresh base = incr counter; Printf.sprintf "#%s%d" base !counter
let full_name path n = match path with None | Some [] -> n | Some ps -> String.concat "." (ps @ [ n ])
let holes k pos = List.init k (fun _ -> Var ("_", pos))
let pct k pos = Var ("%" ^ string_of_int k, pos)
let ref_name path n pos = match path with None -> prelude n pos | Some ps -> rooted (String.concat "." (ps @ [ n ])) pos
let tvar k = if k <= 26 then String.make 1 (Char.chr (96 + k)) else "t" ^ string_of_int k

(* ---- lists ---- *)
let list_chunk = 64

let list_of pos items =
  let conses pos items = List.fold_right (fun x acc -> App (prelude "Cons" (pos_of x), [ x; acc ], pos_of x)) items (prelude "Nil" pos) in
  if List.compare_length_with items list_chunk <= 0 then conses pos items
  else begin
    (* long lists: join chunks with #list.concat so the nesting depth stays logarithmic *)
    let rec groups acc cur k = function
      | [] -> List.rev (if cur = [] then acc else List.rev cur :: acc)
      | x :: r -> if k = list_chunk then groups (List.rev cur :: acc) [ x ] 1 r else groups acc (x :: cur) (k + 1) r
    in
    let first g = pos_of (List.hd g) in
    let rec up = function
      | [ e ] -> e
      | es -> up (List.map (fun g -> App (prelude "#List.concat" (first g), [ conses (first g) g ], first g)) (groups [] [] 0 es))
    in
    up (List.map (fun g -> conses (first g) g) (groups [] [] 0 items))
  end

(* ---- namespace aliases (A14-3): alias -> replacement prefix ---- *)
let apply_alias al name =
  match String.index_opt name '.' with
  | Some k when k > 0 -> (
      let first = String.sub name 0 k in
      match List.assoc_opt first al with Some repl -> repl ^ String.sub name k (String.length name - k) | None -> name)
  | _ -> ( match List.assoc_opt name al with Some repl -> repl | None -> name)

(* the names of core types (0.1: no namespace can define them again); they cannot name a namespace or an alias (S3, N117) *)
let core_type_names = [ "Type"; "Num"; "Float"; "Text"; "Bytes"; "Array"; "Io"; "Eff" ]

let alias_target target pos =
  if List.mem target !user_namespaces then "#root." ^ target
  else if List.mem target initial_namespaces then "#prelude." ^ target
  else syntax_err pos (Msg.p "E0302" "the target of the namespace alias, `%s`, is not a namespace (write its full name from the root)" target)

let aliases_of items =
  let seen = Hashtbl.create 4 in
  List.filter_map
    (function
      | S.INsAlias (a, ap, target, tp) ->
          if Hashtbl.mem seen a then syntax_err ap (Msg.p "E0344" "the alias `%s` is defined twice in the same place" a);
          Hashtbl.replace seen a ();
          if List.mem a core_type_names then
            raise (Errors.Error (Errors.Type_err, Msg.p "E0508" "`%s` is a core type of the language and cannot be the name of a namespace" a, Some ap));
          if List.mem a !user_namespaces || List.mem a initial_namespaces then
            warnings := (ap, Msg.p "W0006" "the alias `%s` hides the namespace with the same name (`%s.x` refers to names through the alias)" a a) :: !warnings;
          Some (a, alias_target target tp)
      | _ -> None)
    items

(* ---- types ---- *)
let rec lower_ty al params t =
  match t with
  | S.TName (n, p) -> Var (apply_alias al n, p)
  | S.TVar (v, p) -> (
      let rec idx k = function [] -> None | x :: r -> if x = v then Some k else idx (k + 1) r in
      match idx 1 params with Some k -> pct k p | None -> Var (v, p))
  | S.TApp (h, args, p) -> App (lower_ty al params h, List.map (lower_ty al params) args, p)
  | S.TArrow (a, b, p) -> App (Var ("->", p), [ lower_ty al params a; lower_ty al params b ], p)
  | S.TRow (effs, tail, p) ->
      let tail = match tail with Some (v, vp) -> lower_ty al params (S.TVar (v, vp)) | None -> Var ("#closed", p) in
      App (Var ("#row", p), List.map (lower_ty al params) effs @ [ tail ], p)
  | S.THas (names, p) -> App (Var ("#has", p), List.map (fun (n, np) -> Var (apply_alias al n, np)) names, p)

let rec has_hole = function
  | S.TVar (v, _) -> String.length v > 1 && v.[0] = '_'
  | S.TName _ -> false
  | S.TApp (h, args, _) -> has_hole h || List.exists has_hole args
  | S.TArrow (a, b, _) -> has_hole a || has_hole b
  | S.TRow (effs, _, _) -> List.exists has_hole effs
  | S.THas _ -> false

(* ---- literals ---- *)
let num_text = function NNum q -> Rat.to_string q | NFloat f -> Printf.sprintf "%h" f

let literal_key = function
  | S.ENum (NNum q, _) -> Some ("i" ^ Rat.to_string q, Num.to_text q)
  | S.ENum (NFloat f, _) when not (Float.is_nan f) -> Some ("f" ^ num_text (NFloat f), Prims.float_show f)
  | S.EStr (t, _) -> Some ("s" ^ t, Prims.quote_text t)
  | _ -> None

(* ---- patterns ---- *)
let rec lower_pat al = function
  | S.PWild p -> PWild p
  | S.PVar (n, p) -> PVar (n, p)
  | S.PNum (q, p) -> PLit (Num (q, p))
  | S.PStr (x, p) -> PLit (Str (x, p))
  | S.PCon (c, p, args) ->
      PCon (apply_alias al c, p, List.map (function S.APat q -> APat (lower_pat al q) | S.AField (f, fp, q) -> AField (f, fp, Option.map (lower_pat al) q)) args)
  | S.PList (front, rest, back, p) -> PList (List.map (lower_pat al) front, rest, List.map (lower_pat al) back, p)

let rec pat_vars = function
  | S.PVar (n, p) -> [ (n, p) ]
  | S.PCon (_, _, args) ->
      List.concat_map (function S.APat q -> pat_vars q | S.AField (f, fp, None) -> [ (f, fp) ] | S.AField (_, _, Some q) -> pat_vars q) args
  | S.PList (f, r, b, _) -> List.concat_map pat_vars f @ (match r with Some (n, p) when n <> "_" -> [ (n, p) ] | _ -> []) @ List.concat_map pat_vars b
  | _ -> []

(* ---- expressions ---- *)
(* inside an arm of `handle` that can use `resume` *)
let in_arm = ref false

let rec lower al e =
  let lo = lower al in
  match e with
  | S.EVar (n, p) -> Var (apply_alias al n, p)
  | S.ENum (q, p) -> Num (q, p)
  | S.EStr (x, p) -> Str (x, p)
  | S.EParen (e, _) -> lo e
  | S.EInterp (parts, p) -> (
      let piece = function
        | S.IText x -> Str (x, p)
        | S.ICode ([], last, cp) -> App (prelude "display" cp, [ lo last ], cp)
        | S.ICode (items, last, cp) -> App (prelude "display" cp, [ lower_block al items last cp ], cp)
      in
      match List.map piece parts with
      | [] -> Str ("", p)
      | first :: rest -> List.fold_left (fun acc x -> App (prelude "#Text.concat" p, [ acc; x ], p)) first rest)
  | S.EApp (f, args, p) -> App (lo f, List.map lo args, p)
  | S.ELam (params, body, p) -> lower_lambda al params body p
  | S.EBlock ([], last, p) ->
      warnings := (p, Msg.p "W0014" "this `{ }` has no bindings, so it is the same as `( )` (write `( )`)") :: !warnings;
      lo last
  | S.EBlock (items, last, p) -> lower_block al items last p
  | S.ECase (v, arms, p) ->
      Case
        ( lo v,
          List.map (fun (a : S.arm) -> { pats = List.map (lower_pat al) a.apats; guard = Option.map lo a.guard; body = lo a.abody; arm_pos = a.apos }) arms,
          p )
  | S.EDo (stmts, p) -> lower_do al stmts p
  | S.EList (items, p) -> list_of p (List.map lo items)
  | S.EMap (items, p) ->
      if List.length items mod 2 = 1 then
        syntax_err p
          (Msg.p "E0365" "`%%{ }` has an odd number of elements (write keys and values alternately; wrap an application in parentheses)");
      let seen = Hashtbl.create 8 in
      let rec pairs = function
        | k :: v :: rest ->
            (match literal_key k with
            | Some (key, shown) ->
                if Hashtbl.mem seen key then
                  syntax_err (S.pos_of k) (Msg.p "E0304" "the key %s appears twice in `%%{ }` (literal keys with the same value are not allowed)" shown);
                Hashtbl.replace seen key ()
            | None -> ());
            App (prelude "Pair" (S.pos_of k), [ lo k; lo v ], S.pos_of k) :: pairs rest
        | _ -> []
      in
      App (prelude "Map.of" p, [ list_of p (pairs items) ], p)
  | S.ERecord (c, cp, fields, p) ->
      Sugar ("record", (Var (apply_alias al c, cp), false) :: List.map (fun (f, fp, e) -> (App (Var (f, fp), [ lo e ], fp), true)) fields, p)
  | S.ECopy (c, cp, v, fields, p) ->
      Sugar
        ("copy", (Var (apply_alias al c, cp), false) :: (lo v, false) :: List.map (fun (f, fp, e) -> (App (Var (f, fp), [ lo e ], fp), true)) fields, p)
  | S.ERe (x, xp, p) -> (
      match Extern.regex_error x with
      | Some m -> syntax_err xp (Msg.p "E0323" "invalid regular expression (InvalidRegex): %s" m)
      | None -> App (prelude "#Regex.checked" p, [ Str (x, xp) ], p))
  | S.EAt (e, ty, p) -> At (lo e, lower_ty al [] ty, p)
  | S.ERange (a, b, incl, p) -> App (prelude (if incl then "List.range" else "List.range-until") p, [ lo a; lo b ], p)
  | S.EResume (v, p) ->
      if not !in_arm then syntax_err p (Msg.p "E0380" "`resume` can only be used in an arm of `handle` for an operation");
      App (Var ("#resume", p), [ lo v ], p)
  | S.EHandle (c, arms, p) ->
      let seen = Hashtbl.create 4 in
      let arms =
        List.map
          (fun (a : S.harm) ->
            let op = if a.hop = "pure" then "pure" else apply_alias al a.hop in
            if Hashtbl.mem seen op then syntax_err a.hpos (Msg.p "E0381" "`%s` has two arms in the same `handle`" a.hop);
            Hashtbl.replace seen op ();
            let params = List.map (function S.PVar (n, np) -> S.QName (n, np) | S.PWild wp -> S.QWild wp | q -> S.QPat q) a.hpats in
            let is_pure = a.hop = "pure" in
            if is_pure && List.length params <> 1 then syntax_err a.hpos (Msg.p "E0382" "the `pure` arm of `handle` takes exactly one pattern (`| pure x -> body`)");
            if (not is_pure) && count_resume a.hbody >= 2 then
              warnings := (a.hpos, Msg.p "W0015" "`resume` is used twice in this arm (a resumption can be used once; the second use is a runtime error)") :: !warnings;
            let saved = !in_arm in
            in_arm := not is_pure;
            let fn =
              Fun.protect ~finally:(fun () -> in_arm := saved) (fun () ->
                  lower_lambda al (if is_pure then params else params @ [ S.QName ("#resume", a.hop_pos) ]) a.hbody a.hpos)
            in
            { hop = op; hop_pos = a.hop_pos; hfn = fn })
          arms
      in
      Handle (lo c, arms, p)
  | S.EExtern (_, _, p) ->
      syntax_err p (Msg.p "E0346" "`extern` can only be the whole right side of a binding directly inside a namespace (with a type annotation)")

(* the number of `resume` an arm surely runs (N97): branches of `case` count as their maximum; lambdas and inner `handle`
   arms are not counted *)
and count_resume (e : S.expr) =
  let c = count_resume in
  let sum l = List.fold_left (fun acc x -> acc + c x) 0 l in
  let item_sum items = List.fold_left (fun acc it -> acc + match it with S.IValue (_, _, e, _) | S.IDestr (_, e, _) | S.IExpr e -> c e | _ -> 0) 0 items in
  match e with
  | S.EResume (v, _) -> 1 + c v
  | S.ECase (sc, arms, _) ->
      c sc + List.fold_left (fun acc (a : S.arm) -> max acc ((match a.guard with Some g -> c g | None -> 0) + c a.abody)) 0 arms
  | S.EHandle (comp, _, _) -> c comp
  | S.ELam _ -> 0
  | S.EApp (f, args, _) -> c f + sum args
  | S.EBlock (items, last, _) -> item_sum items + c last
  | S.EDo (stmts, _) ->
      List.fold_left (fun acc st -> acc + match st with S.SBind (_, _, e) | S.SLet (_, _, e) | S.SDestr (_, e, _) | S.SExpr e -> c e | S.SAnn _ -> 0) 0 stmts
  | S.EParen (e, _) | S.EAt (e, _, _) -> c e
  | S.EList (l, _) | S.EMap (l, _) -> sum l
  | S.ERecord (_, _, fs, _) -> sum (List.map (fun (_, _, e) -> e) fs)
  | S.ECopy (_, _, v, fs, _) -> c v + sum (List.map (fun (_, _, e) -> e) fs)
  | S.EInterp (parts, _) -> List.fold_left (fun acc p -> acc + match p with S.ICode (items, e, _) -> item_sum items + c e | S.IText _ -> 0) 0 parts
  | S.ERange (a, b, _, _) -> c a + c b
  | S.EVar _ | S.ENum _ | S.EStr _ | S.ERe _ | S.EExtern _ -> 0

and lower_lambda al params body p =
  let types, binds =
    List.split
      (List.mapi
         (fun i q ->
           let k = i + 1 in
           match q with
           | S.QName (n, np) -> (Var ("_", np), Some (fun acc -> Bind (n, pct k np, acc, np)))
           | S.QWild wp -> (Var ("_", wp), None)
           | S.QTyped (n, np, ty) -> (lower_ty al [] ty, if n = "_" then None else Some (fun acc -> Bind (n, pct k np, acc, np)))
           | S.QPat pat ->
               let pp = S.pat_pos pat in
               (Var ("_", pp), Some (fun acc -> Destr (lower_pat al pat, pct k pp, acc, pp))))
         params)
  in
  (* check duplicate parameter names *)
  let seen = Hashtbl.create 8 in
  List.iter
    (fun q ->
      let names = match q with S.QName (n, np) | S.QTyped (n, np, _) -> if n = "_" then [] else [ (n, np) ] | S.QPat pat -> pat_vars pat | S.QWild _ -> [] in
      List.iter
        (fun (n, np) ->
          if Hashtbl.mem seen n then syntax_err np (Msg.p "E0347" "the parameter `%s` appears twice" n);
          Hashtbl.replace seen n ())
        names)
    params;
  let body = List.fold_right (fun b acc -> match b with Some f -> f acc | None -> acc) binds (lower al body) in
  Lam (types, body, p)

(* { } (A1): an unordered group of bindings and the last expression *)
and lower_block al items last p =
  let al = aliases_of items @ al in
  let anns = Hashtbl.create 8 and defs = ref [] in
  let seen = Hashtbl.create 8 in
  let def n np rhs =
    if Hashtbl.mem seen n then syntax_err np (Msg.p "E0348" "`%s` is bound twice in the same `{ }` (make an inner `{ }` to hide a name)" n);
    Hashtbl.replace seen n ();
    defs := (n, np, rhs) :: !defs
  in
  List.iter
    (function
      | S.IValue (n, np, e, dep) ->
          (match dep with Some (_, dp) -> syntax_err dp (Msg.p "E0349" "`deprecated` can only follow bindings directly inside a namespace") | None -> ());
          def n np (lower al e)
      | S.IAnn (n, np, ty, cons, _) ->
          if Hashtbl.mem anns n then syntax_err np (Msg.p "E0350" "`%s` has two type annotations" n);
          if has_hole ty then syntax_err np (Msg.p "E0351" "names with per-type implementations (annotations with holes) can only be declared directly inside a namespace");
          if cons <> [] then (let _, cp, _ = List.hd cons in syntax_err cp (Msg.p "E0352" "`where` constraints can only be written on annotations directly inside a namespace"));
          Hashtbl.replace anns n (np, lower_ty al [] ty)
      | S.IDestr (pat, e, dp) ->
          let tmp = fresh "d" in
          def tmp dp (lower al e);
          let core = lower_pat al pat in
          List.iter (fun (v, vp) -> def v vp (Destr (core, Var (tmp, dp), Var (v, vp), dp))) (pat_vars pat)
      | S.IExpr e ->
          let ep = S.pos_of e in
          warnings := (ep, Msg.p "W0013" "this item has no name and is not evaluated (to run steps in order, use `do { }`)") :: !warnings;
          def (fresh "u") ep (lower al e)
      | S.INsAlias _ -> ()
      | S.IImpl (_, ip, _, _) -> syntax_err ip (Msg.p "E0353" "per-type implementations can only be written directly inside a namespace")
      | S.IType d -> syntax_err d.tpos (Msg.p "E0354" "type definitions can only be written directly inside a namespace (not inside `{ }`)")
      | S.IEffect d -> syntax_err d.epos (Msg.p "E0383" "effect declarations can only be written directly inside a namespace (not inside `{ }`)")
      | S.IAlias (_, ap, _, _, _) -> syntax_err ap (Msg.p "E0354" "type definitions can only be written directly inside a namespace (not inside `{ }`)")
      | S.INs (_, np, _) -> syntax_err np (Msg.p "E0355" "a namespace can only be bound directly inside a file or a namespace (not inside `{ }` or `do { }`)")
      | S.IProject (_, pp) -> syntax_err pp (Msg.p "E0356" "`project { }` can only be written directly inside a file"))
    items;
  Hashtbl.iter
    (fun n (np, _) -> if not (Hashtbl.mem seen n) then syntax_err np (Msg.p "E0357" "the type annotation of `%s` has no definition" n))
    anns;
  let entries = List.rev_map (fun (n, np, rhs) -> (n, np, Option.map snd (Hashtbl.find_opt anns n), rhs)) !defs in
  let body = lower al last in
  if entries = [] then body else LetRec (entries, body, p)

(* do (A18): x <- e; rest is `then (\x -> rest) e` *)
and lower_do al stmts p =
  (* type annotations in do (A40) apply to the next binding of the same name *)
  let anns = Hashtbl.create 4 in
  let annotate x xp e =
    match Hashtbl.find_opt anns x with
    | Some ty -> Hashtbl.remove anns x; App (Lam ([ ty ], pct 1 xp, xp), [ e ], xp)
    | None -> e
  in
  let rec go = function
    | [] -> syntax_err p (Msg.p "E0358" "`do { }` is empty")
    | [ S.SExpr e ] ->
        Hashtbl.iter (fun x (_ : expr) -> syntax_err p (Msg.p "E0357" "the type annotation of `%s` has no definition" x)) anns;
        lower al e
    | [ (S.SBind (_, sp, _) | S.SLet (_, sp, _) | S.SDestr (_, _, sp) | S.SAnn (_, sp, _)) ] ->
        syntax_err sp (Msg.p "E0359" "the last item of `do { }` must be an expression, not a binding")
    | S.SAnn (x, xp, ty) :: rest ->
        if Hashtbl.mem anns x then syntax_err xp (Msg.p "E0350" "`%s` has two type annotations" x);
        Hashtbl.replace anns x (lower_ty al [] ty);
        go rest
    | S.SBind (x, xp, e) :: rest ->
        let ty = Hashtbl.find_opt anns x in
        Hashtbl.remove anns x;
        let k = Lam ([ Option.value ty ~default:(Var ("_", xp)) ], (if x = "_" then go rest else Bind (x, pct 1 xp, go rest, xp)), xp) in
        (* `<-` on a Result inside an Eff do is a Fail operation (A43-8): decided by the checker *)
        App (prelude "then" xp, [ k; App (Var ("#dobind", xp), [ lower al e ], xp) ], xp)
    | S.SLet (x, xp, e) :: rest ->
        let tmp = fresh "t" in
        let e = annotate x xp (lower al e) in
        Bind (tmp, e, Bind (x, Var (tmp, xp), go rest, xp), xp)
    | S.SDestr (pat, e, dp) :: rest ->
        let tmp = fresh "t" in
        Bind (tmp, lower al e, Destr (lower_pat al pat, Var (tmp, dp), go rest, dp), dp)
    | S.SExpr e :: rest ->
        let ep = S.pos_of e in
        App (prelude "then" ep, [ Lam ([ Var ("_", ep) ], go rest, ep); lower al e ], ep)
  in
  go stmts

(* ---- type definitions (A11, A17) ---- *)
let rec same_ast a b =
  match (a, b) with
  | Var (x, _), Var (y, _) -> x = y
  | App (f, xs, _), App (g, ys, _) -> same_ast f g && List.length xs = List.length ys && List.for_all2 same_ast xs ys
  | _ -> false

(* derived implementations (`derive` lines): name, implementation type, right side *)
let derive_impls (info : sum_info) self_ty (name, np) p =
  let v n = prelude n p in
  let str x = Str (x, p) in
  let app f args = App (f, args, p) in
  let concat a b = app (v "#Text.concat") [ a; b ] in
  let rec has_fn = function Var ("->", _) -> true | App (f, args, _) -> has_fn f || List.exists has_fn args | _ -> false in
  let ctors = info.si_ctors in
  let short c = match String.rindex_opt c '.' with Some k -> String.sub c (k + 1) (String.length c - k - 1) | None -> c in
  if List.exists (fun (_, fs, _) -> List.exists has_fn fs) ctors then
    syntax_err np (Msg.p "E0342" "the type `%s` has a field of function type, so `%s` cannot be derived for it" info.si_full name);
  (* the i-th arm of a two-value comparison *)
  let two_arms per_pair =
    let arm i (_, fs, _) =
      let n = List.length fs in
      let xf j = Var ("#x" ^ string_of_int j, p) in
      let y_arms =
        List.mapi (fun j (_, gs, _) -> let k = List.length gs in per_pair i j k (List.init k (fun q -> (xf (q + 1), pct (q + 1) p)))) ctors
      in
      let compare_y = app (Var ("#y", p)) y_arms in
      if n = 0 then compare_y
      else Lam (holes n p, List.fold_right (fun j acc -> Bind ("#x" ^ string_of_int j, pct j p, acc, p)) (List.init n (fun j -> j + 1)) compare_y, p)
    in
    Lam ([ self_ty; self_ty ], Bind ("#xv", pct 1 p, Bind ("#y", pct 2 p, app (Var ("#xv", p)) (List.mapi arm ctors), p), p), p)
  in
  let const k c = if k = 0 then c else Lam (holes k p, c, p) in
  match name with
  | "inspect" ->
      let field j = app (v "#inspect-field") [ app (v "inspect") [ pct (j + 1) p ] ] in
      let arm (c, fs, names) =
        let n = List.length fs in
        (* the constructors of the prelude by their names, the others by their full names from the root (reference "inspect and display") *)
        let c = if info.si_path = None then short c else c in
        if n = 0 then str c
        else
          match names with
          | Some names when info.si_path <> None ->
              (* constructors with named fields: #record(C (f value) ...); those of the prelude keep the positional form (N138) *)
              let parts = List.mapi (fun j f -> concat (str (" (" ^ f ^ " ")) (concat (app (v "inspect") [ pct (j + 1) p ]) (str ")"))) names in
              Lam (holes n p, concat (List.fold_left concat (str ("#record(" ^ c)) parts) (str ")"), p)
          | _ -> Lam (holes n p, List.fold_left (fun acc x -> concat acc (concat (str " ") x)) (str c) (List.init n field), p)
      in
      [ ("inspect", Lam ([ self_ty ], app (pct 1 p) (List.map arm ctors), p)) ]
  | "=" ->
      let def =
        two_arms (fun i j k fields ->
            if j <> i then const k (v "False")
            else if k = 0 then v "True"
            else
              let rec conj = function [ e ] -> e | e :: rest -> app (v "and") [ e; conj rest ] | [] -> v "True" in
              Lam (holes k p, conj (List.map (fun (x, y) -> app (v "=") [ x; y ]) fields), p))
      in
      [ ("=", def) ]
  | "<" ->
      let gen fname lt gt eq chain =
        two_arms (fun i j k fields ->
            if j < i then const k gt
            else if j > i then const k lt
            else if k = 0 then eq
            else Lam (holes k p, List.fold_right (fun (x, y) acc -> app (v chain) [ app (v fname) [ x; y ]; acc ]) fields eq, p))
      in
      let some x = app (v "Some") [ x ] in
      let cdef = gen "compare" (v "Lt") (v "Gt") (v "Eq") "#c-then" in
      derived_compare := cdef :: !derived_compare;
      [ ("partial-compare", gen "partial-compare" (some (v "Lt")) (some (v "Gt")) (some (v "Eq")) "#pc-then"); ("compare", cdef) ]
  | "display" -> [ ("display", Lam ([ self_ty ], app (v "inspect") [ pct 1 p ], p)) ]
  | other -> syntax_err np (Msg.p "E0343" "`derive` can only create `=`, `inspect`, `display` and `<` (not `%s`)" other)

(* expand a type definition. Returns the items for the namespace and the accessor items for the namespace of the type's name *)
let expand_type ~al ~path (d : S.tdef) =
  let p = d.tpos in
  let params = List.map fst d.tparams in
  let seen = Hashtbl.create 8 in
  List.iter
    (fun (c : S.ctor) ->
      if Hashtbl.mem seen c.cname then syntax_err c.cpos (Msg.p "E0340" "duplicate constructor name `%s`" c.cname);
      Hashtbl.replace seen c.cname ())
    d.tctors;
  let pseen = Hashtbl.create 4 in
  List.iter
    (fun (v, vp) ->
      if Hashtbl.mem pseen v then syntax_err vp (Msg.p "E0360" "the type parameter `%s` appears twice" v);
      Hashtbl.replace pseen v ())
    d.tparams;
  let ctors =
    List.map
      (fun (c : S.ctor) ->
        let named = List.for_all (function S.FNamed _ -> true | S.FPos _ -> false) c.cfields in
        let any_named = List.exists (function S.FNamed _ -> true | S.FPos _ -> false) c.cfields in
        if any_named && not named then syntax_err c.cpos (Msg.p "E0335" "named and unnamed fields cannot be mixed in the constructor `%s`" c.cname);
        let fseen = Hashtbl.create 8 in
        let fs = List.map (function S.FPos t -> lower_ty al params t | S.FNamed (_, _, t) -> lower_ty al params t) c.cfields in
        let names =
          if any_named then
            Some
              (List.map
                 (function
                   | S.FNamed (f, fp, _) ->
                       if Hashtbl.mem fseen f then syntax_err fp (Msg.p "E0334" "duplicate field name `%s`" f);
                       Hashtbl.replace fseen f ();
                       f
                   | S.FPos _ -> assert false)
                 c.cfields)
          else None
        in
        (c.cname, c.cpos, fs, names, c.cstrict))
      d.tctors
  in
  let nparams = List.length params in
  let key = full_name path d.tname in
  let info =
    { si_full = key; si_path = path; si_nparams = nparams; si_ctors = List.map (fun (c, _, fs, names, _) -> (full_name path c, fs, names)) ctors }
  in
  Hashtbl.replace sum_table key info;
  (* 1. the core type *)
  let fields_of (_, cp, fs, _, _) = if fs = [] then Var ("Fields", cp) else App (Var ("Fields", cp), fs, cp) in
  let sum = App (Var ("Sum", p), List.map fields_of ctors, p) in
  let rhs = if nparams = 0 then sum else Lam (List.map (fun (_, vp) -> Var ("Type", vp)) d.tparams, sum, p) in
  sum_ctors := (rhs, List.map (fun (c, _, _, _, _) -> c) ctors) :: !sum_ctors;
  (* 2. constructors: annotation and definition. %k becomes a type variable *)
  let rec subst e =
    match e with
    | Var (n, vp) when String.length n > 1 && n.[0] = '%' -> (
        match Numlit.saturating_nat (String.sub n 1 (String.length n - 1)) with Some k when k >= 1 && k <= nparams -> Var (tvar k, vp) | _ -> e)
    | App (f, args, ap) -> App (subst f, List.map subst args, ap)
    | e -> e
  in
  let self_ty cp =
    let t = ref_name path d.tname cp in
    if nparams = 0 then t else App (t, List.init nparams (fun k -> Var (tvar (k + 1), cp)), cp)
  in
  let m = List.length ctors in
  let ctor_items =
    List.concat
      (List.mapi
         (fun i (c, cp, fs, _, strict) ->
           let n = List.length fs in
           let ann = List.fold_right (fun f acc -> App (Var ("->", cp), [ subst f; acc ], cp)) fs (self_ty cp) in
           let fname j = "#f" ^ string_of_int j in
           let arm = pct (i + 1) cp in
           let arms = Lam (holes m cp, (if n = 0 then arm else App (arm, List.init n (fun j -> Var (fname (j + 1), cp)), cp)), cp) in
           (* strict fields (A62): when the value of the constructor is evaluated, its `!` fields are evaluated first (to their
              outer form, as `strict`). A partial application evaluates nothing until every argument is there *)
           let arms = List.fold_right (fun (j, b) acc -> if b then App (Var ("#strict", cp), [ Var (fname j, cp); acc ], cp) else acc) (List.mapi (fun j b -> (j + 1, b)) strict) arms in
           let def =
             if n = 0 then arms
             else Lam (holes n cp, List.fold_right (fun j acc -> Bind (fname j, pct j cp, acc, cp)) (List.init n (fun j -> j + 1)) arms, cp)
           in
           generated := def :: !generated;
           [ XAnn (c, ann, cp, []); XDef (c, def, cp) ])
         ctors)
  in
  (* 3. accessors (A17-1): only for fields every constructor has with the same type *)
  let all_named = List.filter_map (fun (_, _, fs, names, _) -> Option.map (fun ns -> List.combine ns fs) names) ctors in
  (* in the order the fields first appear, so that rana check lists the accessors in the order of their declarations *)
  let field_names =
    List.fold_left (fun acc f -> if List.mem f acc then acc else acc @ [ f ]) []
      (List.concat_map (fun (_, _, _, names, _) -> Option.value names ~default:[]) ctors)
  in
  let common f =
    List.length all_named = m
    && match List.assoc_opt f (List.hd all_named) with
       | Some t0 -> List.for_all (fun fl -> match List.assoc_opt f fl with Some t -> same_ast t t0 | None -> false) all_named
       | None -> false
  in
  List.iter (fun f -> if not (common f) then uncommon_fields := full_name path (d.tname ^ "." ^ f) :: !uncommon_fields) field_names;
  let accessor f =
    let t0 = List.assoc f (List.hd all_named) in
    let ann = App (Var ("->", p), [ self_ty p; subst t0 ], p) in
    let arms =
      List.map
        (fun (c, cp, _, names, _) ->
          let names = Option.get names in
          let pat = PCon ("#" ^ (match path with None -> "prelude." ^ c | Some ps -> "root." ^ String.concat "." (ps @ [ c ])), cp,
                          List.map (fun nm -> APat (if nm = f then PVar ("#x", cp) else PWild cp)) names) in
          { pats = [ pat ]; guard = None; body = Var ("#x", cp); arm_pos = cp })
        ctors
    in
    let def = Lam ([ Var ("_", p) ], Case (pct 1 p, arms, p), p) in
    generated := def :: !generated;
    [ XAnn (f, ann, p, []); XDef (f, def, p) ]
  in
  let accessors = List.concat_map accessor (List.filter common field_names) in
  (* 4. derived implementations *)
  let impl_ty = self_ty p in
  let impls =
    List.concat_map
      (fun (n, np) -> List.map (fun (name, def) -> XImpl (name, impl_ty, def, np, Some info)) (derive_impls info (self_ty p) (n, np) p))
      d.tderive
  in
  let dep = match d.tdep with Some (desc, dp) -> [ XDeprecated (d.tname, dp, desc) ] | None -> [] in
  ((XType (d.tname, rhs, p) :: ctor_items) @ impls @ dep, accessors)

(* ---- namespaces ---- *)
let rec collect_namespaces path items =
  List.iter
    (function
      | S.INs (n, _, sub) -> user_namespaces := String.concat "." (path @ [ n ]) :: !user_namespaces; collect_namespaces (path @ [ n ]) sub
      | S.IType d -> user_namespaces := String.concat "." (path @ [ d.tname ]) :: !user_namespaces
      | S.IEffect d -> user_namespaces := String.concat "." (path @ [ d.ename ]) :: !user_namespaces
      | _ -> ())
    items

(* items of a namespace (or of the prelude when path = None) *)
let rec lower_items ~al ~path items =
  let al = aliases_of items @ al in
  let path_l = Option.value path ~default:[] in
  let anns = Hashtbl.create 8 in
  List.iter (function S.IAnn (n, _, ty, _, _) -> Hashtbl.replace anns n ty | _ -> ()) items;
  (* namespaces made from type names, merged with `ns X { }` of the same name *)
  let type_ns = Hashtbl.create 4 in
  (* the names of type_ns in the order of their declarations, so that rana check lists them in that order *)
  let type_ns_order = ref [] in
  let out = ref [] in
  let emit x = out := x :: !out in
  List.iter
    (function
      | S.IType d ->
          let own, accs = expand_type ~al ~path d in
          List.iter emit own;
          if not (Hashtbl.mem type_ns d.tname) then type_ns_order := d.tname :: !type_ns_order;
          Hashtbl.replace type_ns d.tname (d.tpos, accs)
      | S.IEffect d ->
          if Hashtbl.mem type_ns d.ename then syntax_err d.epos (Msg.p "E0384" "`%s` is defined twice in the same place" d.ename);
          emit (XEffect (d.ename, List.length d.eparams, d.epos));
          let p = d.epos in
          let label =
            let h = Var (d.ename, p) in
            if d.eparams = [] then h else App (h, List.map (fun (v, vp) -> Var (v, vp)) d.eparams, p)
          in
          let seen = Hashtbl.create 4 in
          let ops =
            List.concat_map
              (fun (op, op_pos, ty) ->
                if Hashtbl.mem seen op then syntax_err op_pos (Msg.p "E0385" "the operation `%s` is declared twice" op);
                Hashtbl.replace seen op ();
                (* op: A1 -> ... -> An -> R  becomes  A1 -> ... -> An -> Eff {E params ..r} R *)
                let rec split = function S.TArrow (a, b, _) -> let args, r = split b in (a :: args, r) | t -> ([], t) in
                let args, res = split ty in
                let row = App (Var ("#row", op_pos), [ label; Var ("r#", op_pos) ], op_pos) in
                let eff = App (Var ("Eff", op_pos), [ row; lower_ty al [] res ], op_pos) in
                let full = List.fold_right (fun a acc -> App (Var ("->", op_pos), [ lower_ty al [] a; acc ], op_pos)) args eff in
                let key = String.concat "." (path_l @ [ d.ename; op ]) in
                Hashtbl.replace op_keys key (List.length args);
                let ekey = String.concat "." (path_l @ [ d.ename ]) in
                Hashtbl.replace effect_ops ekey (key :: Option.value (Hashtbl.find_opt effect_ops ekey) ~default:[]);
                let perform = Var (Printf.sprintf "#perform:%d:%s" (List.length args) key, op_pos) in
                [ XAnn (op, full, op_pos, []); XDef (op, perform, op_pos) ])
              d.eops
          in
          type_ns_order := d.ename :: !type_ns_order;
          Hashtbl.replace type_ns d.ename (d.epos, ops)
      | _ -> ())
    items;
  let ns_seen = Hashtbl.create 4 in
  List.iter
    (function
      | S.IType _ | S.INsAlias _ | S.IEffect _ -> ()
      | S.IAlias (n, p, params, ty, dep) ->
          let body = lower_ty al (List.map fst params) ty in
          emit (XType (n, (if params = [] then body else Lam (List.map (fun (_, vp) -> Var ("Type", vp)) params, body, p)), p));
          Option.iter (fun (desc, dp) -> emit (XDeprecated (n, dp, desc))) dep
      | S.IValue (n, p, S.EExtern (file, fn, ep), dep) ->
          let ty =
            match Hashtbl.find_opt anns n with
            | Some ty -> lower_ty al [] ty
            | None -> syntax_err ep (Msg.p "E0361" "`%s`: an `extern` binding needs a type annotation `%s: Type`" n n)
          in
          let k = List.length !externs in
          externs := (k, (ty, file, fn, String.concat "." (path_l @ [ n ]), ep)) :: !externs;
          emit (XDef (n, Var ("#extern:" ^ string_of_int k, ep), p));
          Option.iter (fun (desc, dp) -> emit (XDeprecated (n, dp, desc))) dep
      | S.IValue (n, p, e, dep) ->
          emit (XDef (n, lower al e, p));
          Option.iter (fun (desc, dp) -> emit (XDeprecated (n, dp, desc))) dep
      | S.IAnn (n, p, ty, cons, dep) ->
          if has_hole ty then begin
            if cons <> [] then (let _, cp, _ = List.hd cons in syntax_err cp (Msg.p "E0362" "a declaration with holes cannot have `where` constraints"));
            emit (XDecl (n, lower_ty al [] ty, p))
          end
          else emit (XAnn (n, lower_ty al [] ty, p, cons));
          Option.iter (fun (desc, dp) -> emit (XDeprecated (n, dp, desc))) dep
      | S.IImpl (n, p, ty, e) -> emit (XImpl ((if String.contains n '.' then apply_alias al n else n), lower_ty al [] ty, lower al e, p, None))
      | S.IDestr (pat, e, dp) ->
          let tmp = fresh "d" in
          emit (XDef (tmp, lower al e, dp));
          let core = lower_pat al pat in
          List.iter (fun (v, vp) -> emit (XDef (v, Destr (core, Var (tmp, dp), Var (v, vp), dp), vp))) (pat_vars pat)
      | S.INs (n, p, sub) ->
          if Hashtbl.mem ns_seen n then syntax_err p (Msg.p "E0363" "there are two namespaces named `%s` in the same place" n);
          Hashtbl.replace ns_seen n ();
          let sub_path = path_l @ [ n ] in
          let inner = lower_items ~al ~path:(Some sub_path) sub in
          let accs = match Hashtbl.find_opt type_ns n with Some (_, a) -> Hashtbl.remove type_ns n; a | None -> [] in
          (* names made from the type definition and names in `ns X { }` must not clash (A14-2) *)
          List.iter
            (function
              | XAnn (a, _, _, _) ->
                  List.iter
                    (function
                      | XDef (b, _, bp) | XDecl (b, _, bp) | XAnn (b, _, bp, _) when a = b ->
                          type_err bp (Msg.p "E0364" "`%s` clashes with the accessor `%s.%s` made from the type definition" b n a)
                      | _ -> ())
                    inner
              | _ -> ())
            accs;
          emit (XNs { xname = n; xpath = sub_path; xpos = p; xitems = accs @ inner })
      | S.IExpr e -> syntax_err (S.pos_of e) (Msg.p "E0290" "expected a binding `name: value` (an expression cannot stand alone here)")
      | S.IProject (_, pp) -> syntax_err pp (Msg.p "E0356" "`project { }` can only be written directly inside a file"))
    items;
  List.iter
    (fun n ->
      match Hashtbl.find_opt type_ns n with
      | Some (p, accs) when accs <> [] -> Hashtbl.remove type_ns n; emit (XNs { xname = n; xpath = path_l @ [ n ]; xpos = p; xitems = accs })
      | _ -> ())
    (List.rev !type_ns_order);
  List.rev !out

(* the prelude: a flat list of items (accessor namespaces become dotted names) *)
let lower_prelude items =
  let rec flatten prefix = function
    | XNs x -> List.concat_map (flatten (prefix ^ x.xname ^ ".")) x.xitems
    | XAnn (n, t, p, c) -> [ XAnn (prefix ^ n, t, p, c) ]
    | XDef (n, e, p) -> [ XDef (prefix ^ n, e, p) ]
    | XDecl (n, t, p) -> [ XDecl (prefix ^ n, t, p) ]
    | XImpl (n, t, e, p, d) -> [ XImpl (prefix ^ n, t, e, p, d) ]
    | x -> [ x ]
  in
  (* keep the written order: each type definition is lowered where it stands *)
  let rec chunks acc cur = function
    | [] -> List.rev (if cur = [] then acc else List.rev cur :: acc)
    | ((S.IType _ | S.IEffect _) as t) :: rest -> chunks ([ t ] :: (if cur = [] then acc else List.rev cur :: acc)) [] rest
    | x :: rest -> chunks acc (x :: cur) rest
  in
  List.concat_map (fun c -> List.concat_map (flatten "") (lower_items ~al:[] ~path:None c)) (chunks [] [] items)

(* user sources: namespaces *)
let lower_program (nss : (string * pos * S.item list) list) =
  List.iter (fun (n, _, items) -> user_namespaces := n :: !user_namespaces; collect_namespaces [ n ] items) nss;
  List.map (fun (n, p, items) -> { xname = n; xpath = [ n ]; xpos = p; xitems = lower_items ~al:[] ~path:(Some [ n ]) items }) nss
