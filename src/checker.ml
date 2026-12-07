(* Type checking and translation to the intermediate representation

   - Hindley-Milner type inference (generalization by levels)
   - Sum types are named types, unfolded one level when unified with a function type (types.ml)
   - Type-directed instance selection: an annotation plus its specialized definitions form a "group";
     each occurrence of a name is recorded as a hole (ph) and resolved at the end of the definition.
     Those left with type variables become dictionary arguments of the top-level definition (dictionary passing). *)
open Types
open Errors
module A = Parser
module R = Runtime

let d_num = { dname = "Num"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_float = { dname = "Float"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_text = { dname = "Text"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_type = { dname = "Type"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_array = { dname = "Array"; arity = 1; is_sum = false; ctors = []; cnames = []; dns = None }
let d_io = { dname = "Io"; arity = 1; is_sum = false; ctors = []; cnames = []; dns = None }
let d_regex = { dname = "Regex"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_bytes = { dname = "Bytes"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_seed = { dname = "Seed"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
(* Map and Set are built-in types (the content is Coll's tree; the reference does not expose its form) *)
let d_map = { dname = "Map"; arity = 2; is_sum = false; ctors = []; cnames = []; dns = None }
let d_set = { dname = "Set"; arity = 1; is_sum = false; ctors = []; cnames = []; dns = None }
let max_depth = 64

type scheme = { sty : ty; mutable cons : (group * ty) list }

and group = {
  gname : string; (* display name (full name from root) *)
  gscheme : scheme;
  mutable insts : instance list;
  gparent : group option; (* for a name m.N that adds orphan instances, the instance group of the original name *)
  gns : string list option; (* namespace of the declaration (None for the initial environment) *)
}

and instance = {
  igroup : group;
  iderived : bool; (* instance made by #derive (uses = and show as whole groups in its body) *)
  islot : int;
  mutable ischeme : scheme; (* constraints are filled in after resolution *)
  mutable skolems : rigid list;
  mutable gens : tvar list;
  mutable ipending : ph list;
  mutable ibody : R.code;
  mutable state : [ `Pending | `Solving | `Done ];
  mutable self_refs : ph list;
}

and ph = {
  hole : R.hole;
  pgroup : group option; (* None is a reference to itself *)
  pty : ty;
  hops : int;
  ppos : pos;
  depth : int;
  mutable is_self : bool;
}

type frame =
  | FDicts
  | FLam of ty list
  | FSLam of ty list (* a \ inserted by sugar expansion (not counted for the user's %n) *)
  | FBind of bind_frame

and bind_frame = { bname : string; bpos : pos; mutable mono : ty option; mutable bscheme : scheme option }

type gdef = { name : string; slot : int; gsch : scheme; is_lambda : bool }

type entry =
  | GDef of gdef
  | GSelf of self_mono (* itself during its definition (monomorphic recursion) *)
  | GGroup of group
  | GTent of tent (* an annotated definition being checked. Whether it is an instance or a polymorphic function is decided after checking *)
  | GAnn of scheme (* annotated names are referenced only by the annotated type *)
  | GPending (* a definition of a name without annotation, not yet inferred *)

and self_mono = { stype : ty; mutable refs : ph list }
and tent = { tgroup : group; mutable occ : ph list }

module SMap = Map.Make (String)

type varmap = { vlevel : int; mutable vars : (string * ty) list; mutable order : ty list }

(* namespaces (reference "Namespaces"). root has npath = [] *)
type nsenv = {
  npath : string list;
  nparent : nsenv option;
  ndefs : (string, entry) Hashtbl.t; (* value names *)
  ntypes : (string, tentry) Hashtbl.t; (* type names *)
  nchildren : (string, nsenv) Hashtbl.t;
}

(* types of a namespace: aliases are expanded on use (checking for cycles) *)
and tentry = TDone of tdef | TAlias of alias_def

and alias_def = { an : int; abody : A.expr; ans : nsenv; mutable astate : [ `Todo | `Doing | `Done of tdef ] }

(* ---- state ---- *)
let pending_apps_reset_hook = ref (fun () -> ())
let pending_apps_reset () = !pending_apps_reset_hook ()
let level = ref 0
let scope : frame list ref = ref [] (* head is the innermost *)
let pending : ph list ref = ref []
let globals : (string, entry) Hashtbl.t = Hashtbl.create 64 (* prelude names *)

let new_ns path parent =
  { npath = path; nparent = parent; ndefs = Hashtbl.create 16; ntypes = Hashtbl.create 8; nchildren = Hashtbl.create 8 }

let root = ref (new_ns [] None)

(* namespace being checked (None for the prelude) *)
let cur_ns : nsenv option ref = ref None

(* type definitions inside expressions *)
let local_types : tdef SMap.t ref = ref SMap.empty

let full_name path n = String.concat "." (path @ [ n ])
let is_prefix pre l = let rec go a b = match (a, b) with [], _ -> true | x :: a, y :: b when x = y -> go a b | _ -> false in go pre l

let base_tenv =
  List.fold_left (fun m d -> SMap.add d.dname (D d) m) SMap.empty [ d_num; d_float; d_text; d_bytes; d_type; d_array; d_io; d_regex; d_seed; d_map; d_set ]

let tenv = ref base_tenv
let codes : R.code option array ref = ref [||]
let ncodes = ref 0
let printable : gdef list ref = ref [] (* for display: top-level definitions without dictionary arguments. Later definitions first *)
let report : (string * string) list ref = ref [] (* for the check command *)
let in_prelude = ref true
let warnings : (pos * Msg.t) list ref = ref [] (* warnings (reference "Diagnostics") *)

(* type variable names within one top-level definition (reference "Scope of type variables"). Annotation type variables go here too *)
let def_vm = ref { vlevel = 1; vars = []; order = [] }

(* prelude definitions. Names inserted by sugars look these up (reference "Expansion stages") *)
let prelude_globals : (string, entry) Hashtbl.t option ref = ref None
let prelude_prefix = "#prelude."

(* type environment of the prelude (to look up the Test type) *)
let prelude_tenv : tdef SMap.t option ref = ref None

(* user-written top-level definitions (in written order): name, slot, type, whether #sum defined it automatically *)
let user_defs : (string * int * scheme * bool) list ref = ref [] (* later definitions first *)

let warn pos msg = if not !in_prelude then warnings := (pos, msg) :: !warnings

(* ---- records for tools (rana lsp). Collected for user sources only while recording is true ---- *)
type ref_target =
  | TLocal of pos (* binding inside an expression (position of its definition) *)
  | TGlobal of string (* namespace name (full name) *)
  | TPrelude of string (* initial-environment name *)

let recording = ref false
let rec_refs : (pos * string * ref_target * ty) list ref = ref [] (* name references: position, written name, target, type *)
let rec_locals : (pos * string * ty) list ref = ref [] (* bindings inside expressions: position, name, type *)
let rec_defs : (string * pos) list ref = ref [] (* definitions of namespace names: full name, position *)
let record_ref pos name target t = if !recording && not !in_prelude then rec_refs := (pos, name, target, t) :: !rec_refs

(* from namespace ns outward (stopping before root). Returns the namespace found and the value *)
let rec lookup_chain_ns get ns name =
  match get ns name with
  | Some e -> Some (ns, e)
  | None -> (match ns.nparent with Some p -> lookup_chain_ns get p name | None -> None)

let lookup_chain get ns name = Option.map snd (lookup_chain_ns get ns name)

let root_prefix = "#root."
let has_prefix pre s = String.length s > String.length pre && String.sub s 0 (String.length pre) = pre
let drop_prefix pre s = String.sub s (String.length pre) (String.length s - String.length pre)

(* walk child namespaces from start; the last part is the defined name (only when walking one or more levels) *)
let descend get start segs =
  let rec go ns = function
    | s :: (_ :: _ as rest) when Hashtbl.mem ns.nchildren s -> go (Hashtbl.find ns.nchildren s) rest
    | [ n ] when ns != start -> Option.map (fun e -> (ns, e)) (get ns n)
    | _ -> None
  in
  go start segs

(* Look up a name (reference "Name lookup"). Bindings inside expressions are looked up first by the caller.
   A name containing . is looked up from the current namespace outward, walking the namespaces inside (including full names from root).
   A name starting with #root. is walked from root. Returns the namespace found, the value, and whether a dotted name was used *)
(* look up the first part of a dotted name as a namespace name from the current namespace outward (to root) (reference "Name lookup") *)
let rec ns_owner (cur : nsenv) first =
  if Hashtbl.mem cur.nchildren first then Some cur
  else match cur.nparent with Some p -> ns_owner p first | None -> None

(* deprecated names (reference "#deprecated"): (namespace path, name) -> description *)
let deprecated : (string list * string, string) Hashtbl.t = Hashtbl.create 8

(* warn if a deprecated name is referenced from outside its namespace *)
let warn_deprecated pos (cur : nsenv) (found : nsenv) name =
  let last = match String.rindex_opt name '.' with Some k -> String.sub name (k + 1) (String.length name - k - 1) | None -> name in
  match Hashtbl.find_opt deprecated (found.npath, last) with
  | Some desc when not (is_prefix found.npath cur.npath) ->
      warnings := (pos, Msg.p "W0001" "%s is deprecated. %s" (full_name found.npath last) desc) :: !warnings
  | _ -> ()

let rec lookup_name ?pos get (cur : nsenv) name =
  let r = lookup_name_raw get cur name in
  (match (r, pos) with Some (f, _, _), Some p -> warn_deprecated p cur f name | _ -> ());
  r

and lookup_name_raw get (cur : nsenv) name =
  if has_prefix root_prefix name then
    Option.map (fun (ns, e) -> (ns, e, true)) (descend get !root (String.split_on_char '.' (drop_prefix root_prefix name)))
  else if String.contains name '.' then
    let segs = String.split_on_char '.' name in
    match ns_owner cur (List.hd segs) with
    | Some owner -> Option.map (fun (f, e) -> (f, e, true)) (descend get owner segs)
    | None -> None
  else
    match lookup_chain_ns get cur name with
    | Some (ns, e) when ns != !root -> Some (ns, e, false)
    | _ -> None

(* whether a private name (starting with _) is referenced from outside its namespace (reference "Private names") *)
let private_violation (found : nsenv) qualified name =
  let last = match String.rindex_opt name '.' with Some k -> String.sub name (k + 1) (String.length name - k - 1) | None -> name in
  qualified && last <> "" && last.[0] = '_'
  && match !cur_ns with Some cur -> not (is_prefix found.npath cur.npath) | None -> false

(* namespaces of the initial environment (reference "Namespaces of the initial environment") *)
let initial_namespaces = Desugar.initial_namespaces

let prelude_value name =
  match !prelude_globals with Some t -> Hashtbl.find_opt t name | None -> Hashtbl.find_opt globals name

(* if a user namespace hides an initial-environment namespace (int etc.), the initial environment's int.x is not visible *)
let hidden_initial name =
  match (String.index_opt name '.', !cur_ns) with
  | Some k, Some cur -> ns_owner cur (String.sub name 0 k) <> None
  | _ -> false

(* value names: namespaces from inside out -> dotted names -> initial environment. Also returns the namespace found and whether a dotted name was used *)
let resolve_value_full ?pos name =
  match !cur_ns with
  | None -> Option.map (fun e -> (e, None)) (Hashtbl.find_opt globals name)
  | Some ns -> (
      match lookup_name ?pos (fun ns n -> Hashtbl.find_opt ns.ndefs n) ns name with
      | Some (f, e, q) -> Some (e, Some (f, q))
      | None ->
          if has_prefix root_prefix name || hidden_initial name then None
          else Option.map (fun e -> (e, None)) (prelude_value name))

let resolve_value name = Option.map fst (resolve_value_full name)

(* instance group (for a name that adds orphan instances, those of the original group not of the same type) *)
let rec all_insts g =
  match g.gparent with
  | None -> g.insts
  | Some p ->
      g.insts @ List.filter (fun i -> not (List.exists (fun o -> alpha_eq o.ischeme.sty i.ischeme.sty) g.insts)) (all_insts p)

(* warning when a name with instances is hidden by a new binding that does not inherit the group (reference "Type-directed instance selection") *)
let warn_hides_entry name pos = function
  | Some (GGroup g) when all_insts g <> [] ->
      warn pos
        (Msg.p "W0002" "the new binding of `%s` hides `%s`, a name with implementations (the implementations of the original name are unchanged)" name name)
  | _ -> ()

let warn_hides name pos = warn_hides_entry name pos (resolve_value name)

let reset () =
  level := 0; scope := []; pending := []; Hashtbl.reset globals; tenv := base_tenv;
  root := new_ns [] None; cur_ns := None; local_types := SMap.empty;
  codes := [||]; ncodes := 0; printable := []; report := []; in_prelude := true; clear_trail ();
  warnings := []; Hashtbl.reset deprecated; prelude_globals := None; prelude_tenv := None; user_defs := []

let set_level l = level := l; unfold_level := l
let depth () = List.length !scope - 1 (* distance to the dictionary frame (the outermost) *)

let is_type_name n =
  let upper c = c >= 'A' && c <= 'Z' in
  n = "->" || (String.length n > 0 && upper n.[0])
  || (String.contains n '.' && (let k = String.rindex n '.' in k + 1 < String.length n && upper n.[k + 1]))

let is_annotation name rhs =
  (not (is_type_name name)) && match A.first_name rhs with Some h -> is_type_name h | None -> false

(* `%` followed only by digits starting with 0 (`%0`, `%01`) is an error (reference "Positional references") *)
let pct_invalid n =
  let l = String.length n in
  l > 1 && n.[0] = '%' && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub n 1 (l - 1)) && n.[1] = '0'

let pct_index n =
  let l = String.length n in
  if l > 1 && n.[0] = '%' && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub n 1 (l - 1)) then
    (if n.[1] = '0' then None else Numlit.saturating_nat (String.sub n 1 (l - 1)))
  else None

let check_pct name pos =
  if pct_invalid name then
    type_err pos (Msg.p "E0401" "`%s`: `%%` must be followed by a decimal number without a leading 0" name)

let unify_at a b pos what =
  try unify a b
  with Unify_fail ->
    let names = Hashtbl.create 8 in
    let sa = show_type ~names a in
    let sb = show_type ~names b in
    type_err pos (Msg.p "E0402" "%s: `%s` and `%s` do not match" what sa sb)

(* place a value at a position of type expected (a function argument) *)
let flow_at expected actual pos what =
  try unify_flow expected actual
  with Unify_fail ->
    let names = Hashtbl.create 8 in
    let se = show_type ~names expected in
    let sa = show_type ~names actual in
    let hint =
      match (prune expected, prune actual) with
      | TCon (d, _), TFun _ when d.is_sum ->
          (" (a function value becomes a sum type value only when checked against a sum type annotation)")
      | TFun _, TCon (d, _) when d.is_sum ->
          (" (sum types and function types are different; a sum type value can be matched only at the head of a function application)")
      | _ -> ""
    in
    type_err pos (Msg.p "E0403" "%s: where `%s` is expected, a value of type `%s` cannot be used%s" what se sa hint)

let check_at expected actual pos what =
  try unify_check expected actual
  with Unify_fail ->
    let names = Hashtbl.create 8 in
    let se = show_type ~names expected in
    let sa = show_type ~names actual in
    let rec returns_sum t = match prune t with TFun (_, b) -> returns_sum b | TCon (d, _) -> d.is_sum | _ -> false in
    let hint =
      if returns_sum expected then (" (a sum type value definition must return the result type r of the arm call as is)") else ""
    in
    type_err pos (Msg.p "E0404" "%s: the annotation `%s` and the definition `%s` do not match%s" what se sa hint)

let new_slot () =
  if !ncodes >= Array.length !codes then codes := Array.append !codes (Array.make (max 16 !ncodes) None);
  incr ncodes;
  !ncodes - 1

let new_ph ?(depth_ = 0) group t pos hops =
  { hole = { R.target = None }; pgroup = group; pty = t; hops; ppos = pos; depth = depth_; is_self = false }

let add_ph group t pos =
  let p = new_ph (Some group) t pos (depth ()) in
  pending := p :: !pending;
  p

let begin_def () =
  scope := [ FDicts ]; set_level 1; pending := []; pending_apps_reset ();
  def_vm := { vlevel = 1; vars = []; order = [] }
let end_def () = clear_trail (); scope := []; set_level 0; pending := []

let instantiate lvl sch =
  let mapping = ref [] in
  let f t =
    match t with
    | TVar v when v.level = generic -> (
        match List.assq_opt v !mapping with
        | Some n -> Some n
        | None -> let n = new_var ?hint:v.hint lvl in mapping := (v, n) :: !mapping; Some n)
    | _ -> None
  in
  let ty = copy_type f sch.sty in
  let cons = List.map (fun (g, ct) -> (g, copy_type f ct)) sch.cons in
  (ty, cons, List.rev !mapping)

let replace_rigids pairs t =
  copy_type (function TRigid r -> (match List.assq_opt r pairs with Some v -> Some (TVar v) | None -> None) | _ -> None) t

(* ---- type expressions ---- *)
let vm_get vm name =
  if name = "_" then (let v = new_var vm.vlevel in vm.order <- vm.order @ [ v ]; v)
  else
    match List.assoc_opt name vm.vars with
    | Some v -> v
    | None ->
        let v = new_var ~hint:name vm.vlevel in
        vm.vars <- (name, v) :: vm.vars;
        vm.order <- vm.order @ [ v ];
        v

let rec resolve_type name pos : tdef option =
  let prelude_types () = match !prelude_tenv with Some t -> t | None -> !tenv in
  if has_prefix prelude_prefix name then SMap.find_opt (drop_prefix prelude_prefix name) (prelude_types ())
  else
  match SMap.find_opt name !local_types with
  | Some d -> Some d
  | None -> (
      match !cur_ns with
      | None -> SMap.find_opt name !tenv
      | Some ns -> (
          let get ns n = Hashtbl.find_opt ns.ntypes n in
          match lookup_name ~pos get ns name with
          | Some (_, TDone d, _) -> Some d
          | Some (_, TAlias a, _) -> Some (force_alias name a pos)
          | None -> if has_prefix root_prefix name then None else SMap.find_opt name !tenv))

(* expand aliases. Aliases containing each other are an error (reference "Type definitions") *)
and force_alias name a pos =
  match a.astate with
  | `Done d -> d
  | `Doing -> type_err pos (Msg.p "E0405" "the alias `%s` contains itself; define recursive types with `Sum`" name)
  | `Todo ->
      a.astate <- `Doing;
      let saved = !cur_ns in
      cur_ns := Some a.ans;
      let t = (try conv_type_hook a.an a.abody with e -> cur_ns := saved; raise e) in
      cur_ns := saved;
      let d = Alias (a.an, t) in
      a.astate <- `Done d;
      d

and conv_type_hook n body = !conv_type_ref n body
and conv_type_ref : (int -> A.expr -> ty) ref = ref (fun _ _ -> assert false)

let type_app name args pos =
  match resolve_type name pos with
  | None -> type_err pos (Msg.p "E0406" "the type `%s` is not defined" name)
  | Some (D d) ->
      if d.arity <> List.length args then
        type_err pos (Msg.p "E0407" "the type `%s` takes %d arguments (%d given)" name d.arity (List.length args));
      TCon (d, args)
  | Some (Alias (n, tmpl)) ->
      if n <> List.length args then
        type_err pos (Msg.p "E0407" "the type `%s` takes %d arguments (%d given)" name n (List.length args));
      subst_params tmpl args

let rec conv_type ?nparams (vm : varmap option) e =
  match e with
  | A.Var (name, pos) -> (
      check_pct name pos;
      match pct_index name with
      | Some k -> (
          match nparams with
          | None -> type_err pos (Msg.p "E0408" "`%%n` in a type list is not supported during 0.x (it can only be used inside a type definition)")
          | Some n ->
              if k < 1 || k > n then type_err pos (Msg.p "E0409" "there is no argument for `%s`" name);
              TParam (k - 1))
      | None ->
          if name = "Sum" || name = "Fields" then type_err pos (Msg.p "E0410" "`%s` can only be used on the right-hand side of a type definition" name);
          if name = "->" then type_err pos (Msg.p "E0411" "`->` needs argument types and a return type");
          if is_type_name name then type_app name [] pos
          else (
            match vm with
            | None -> type_err pos (Msg.p "E0412" "the type variable `%s` cannot be used here" name)
            | Some vm -> vm_get vm name))
  | A.App (A.Var (name, _), args, pos) when name = "->" ->
      if List.length args < 2 then type_err pos (Msg.p "E0411" "`->` needs argument types and a return type");
      let ts = List.map (conv_type ?nparams vm) args in
      let rev = List.rev ts in
      fun_chain (List.rev (List.tl rev)) (List.hd rev)
  | A.App (A.Var (name, _), _, pos) when name = "Sum" || name = "Fields" ->
      type_err pos (Msg.p "E0410" "`%s` can only be used on the right-hand side of a type definition" name)
  | A.App (A.Var (name, _), args, pos) when is_type_name name ->
      type_app name (List.map (conv_type ?nparams vm) args) pos
  | e -> type_err (A.pos_of e) (Msg.p "E0413" "invalid type expression")

let () = conv_type_ref := fun n body -> conv_type ~nparams:n None body

(* ---- #extern (reference "Extensions") ---- *)
let extern_cache : (int, ty * R.code) Hashtbl.t = Hashtbl.create 4
let reset_externs () = Coll.init (); Hashtbl.reset extern_cache; Hashtbl.reset Extern.modules

(* turn a passable type (Num, Bytes, Float, Text, types defined with #sum) into a passing-format type *)
let xty_of pos t =
  let seen = ref [] in
  let rec go depth t =
    if depth > 200 then type_err pos (Msg.p "E0431" "`#extern`: the type is nested too deeply");
    match prune t with
    | TCon (d, []) when d == d_num -> Extern.XNum
    | TCon (d, []) when d == d_float -> Extern.XFloat
    | TCon (d, []) when d == d_text -> Extern.XText
    | TCon (d, []) when d == d_bytes -> Extern.XBytes
    | TCon (d, args) as t when d.is_sum -> (
        let key = show_type t in
        match List.assoc_opt key !seen with
        | Some s -> Extern.XSum s
        | None ->
            let s = { Extern.sname = key; sctors = [||] } in
            seen := (key, s) :: !seen;
            s.sctors <- Array.of_list (List.map (List.map (fun f -> go (depth + 1) (subst_params f args))) d.ctors);
            Extern.XSum s)
    | t ->
        type_err pos
          (Msg.p "E0432" "`#extern`: only Num, Bytes, Float, Text and types defined with #sum can be passed (`%s` cannot)" (show_type t))
  in
  go 0 t

let infer_extern k pos =
  match Hashtbl.find_opt extern_cache k with
  | Some r -> r
  | None ->
      let ty_e, file, fname, full, epos = List.assoc k !Desugar.externs in
      let vm = { vlevel = 1; vars = []; order = [] } in
      let t = conv_type (Some vm) ty_e in
      if vm.order <> [] then type_err epos (Msg.p "E0433" "`#extern`: the type must be concrete (no type variables)");
      let rec peel t = match prune t with TFun (a, b) -> let ps, r = peel b in (a :: ps, r) | r -> ([], r) in
      let params, ret = peel t in
      let io, ret = match prune ret with TCon (d, [ r ]) when d == d_io -> (true, r) | r -> (false, r) in
      (* the only non-function type is Io a (called with empty bytes as the argument when run) *)
      if params = [] && not io then type_err epos (Msg.p "E0434" "`#extern`: the type must be a function type or a non-function `Io a`");
      let xs = List.map (xty_of epos) params and xr = xty_of epos ret in
      let path = if Filename.is_relative file then Filename.concat !Extern.base_dir file else file in
      let m = match Extern.load_module ~shown:file path with Ok m -> m | Error (e : Msg.t) -> type_err epos { e with text = "`#extern`: " ^ e.text } in
      (match List.filter (fun (mn, _) -> mn <> "wasi_snapshot_preview1") (Wasm.imports m) with
      | (mn, n) :: _ ->
          type_err epos (Msg.p "E0435" "`#extern`: the module `%s` imports `%s.%s`, which cannot be provided (only WASI 0.1 imports are provided)" file mn n)
      | [] -> ());
      if Wasm.imports m <> [] && not io then
        type_err epos
          (Msg.p "E0436" "`#extern`: the module `%s` has imports, so `%s` must be declared with an Io return type" file full);
      List.iter
        (fun f -> if not (List.mem f (Wasm.exports m)) then type_err epos (Msg.p "E0437" "`#extern`: the module `%s` does not export the function `%s`" file f))
        [ fname; "alloc" ];
      let r = (t, R.lit (Extern.extern_value m full fname xs xr ~io)) in
      ignore pos;
      Hashtbl.replace extern_cache k r;
      r

let annotation_scheme e =
  let vm = { vlevel = generic; vars = []; order = [] } in
  let t = conv_type (Some vm) e in
  { sty = t; cons = [] }

(* type names of the language core (reference "Types", 0.26 A-4): defining them in any namespace is an error *)
let reserved_types = [ "Type"; "Num"; "Float"; "Text"; "Bytes"; "Array"; "Io"; "->"; "Sum"; "Fields" ]

(* warn for definitions hiding prelude and standard library names (0.26 A-4). Adding an instance to a name with instances (show etc.)
   is not hiding, so it is excluded *)
let hides_prelude_value n =
  n <> "" && n.[0] <> '#'
  && match !prelude_globals with Some t -> (match Hashtbl.find_opt t n with Some (GGroup _) | None -> false | Some _ -> true) | None -> false

let hides_prelude_type n =
  match !prelude_tenv with Some t -> SMap.mem n t && not (List.mem n reserved_types) | None -> false

let hide_type_msg n = Msg.p "W0003" "the type `%s` hides the type `%s` of the initial environment (the name refers to this definition)" n n
let hide_value_msg n = Msg.p "W0004" "the name `%s` hides the name `%s` of the initial environment (the name refers to this definition)" n n

let define_type ?(local = false) name rhs =
  let add name d =
    if local then local_types := SMap.add name d !local_types
    else match !cur_ns with
      | Some ns -> Hashtbl.replace ns.ntypes name (TDone d)
      | None -> tenv := SMap.add name d !tenv
  in
  if List.mem name reserved_types then
    type_err (A.pos_of rhs) (Msg.p "E0415" "`%s` is a core type of the language and cannot be defined" name);
  let n, body =
    match rhs with
    | A.Lam (params, body, _) ->
        List.iter
          (function A.Var ("Type", _) -> () | p -> type_err (A.pos_of p) (Msg.p "E0416" "only `Type` is supported as a parameter of a type definition"))
          params;
        (List.length params, body)
    | _ -> (0, rhs)
  in
  let head = match body with A.App (f, _, _) -> f | b -> b in
  (match head with
  | A.Var ("Sum", _) ->
      let d = { dname = name; arity = n; is_sum = true; ctors = []; cnames = []; dns = None } in
      add name (D d); (* register first for recursive references *)
      let ctors = match body with A.App (_, args, _) -> args | _ -> [] in
      if ctors = [] then type_err (A.pos_of body) (Msg.p "E0417" "`Sum` needs at least one `(Fields ...)`");
      d.cnames <- (match List.assq_opt rhs !Desugar.sum_ctors with Some ns -> ns | None -> []);
      d.ctors <-
        List.map
          (function
            | A.Var ("Fields", _) -> []
            | A.App (A.Var ("Fields", _), fs, _) -> List.map (conv_type ~nparams:n None) fs
            | c -> type_err (A.pos_of c) (Msg.p "E0418" "write the arguments of `Sum` as `(Fields ...)`"))
          ctors
  | _ ->
      let rec mentions = function
        | A.Var (v, _) -> v = name
        | A.App (f, args, _) -> mentions f || List.exists mentions args
        | _ -> false
      in
      if mentions body then
        type_err (A.pos_of body)
          (Msg.p "E0405" "the alias `%s` contains itself; define recursive types with `Sum`" name);
      add name (Alias (n, conv_type ~nparams:n None body)));
  if not !in_prelude then report := (name, ("Type")) :: !report

let prim_type name sig_ =
  let src = make_source (Printf.sprintf "<builtin %s>" name) sig_ in
  (* type names in built-in types refer to the initial environment's types, unaffected by user type definitions *)
  let saved_ns = !cur_ns and saved_local = !local_types in
  cur_ns := None;
  local_types := SMap.empty;
  let sch = (try annotation_scheme (A.parse src) with e -> cur_ns := saved_ns; local_types := saved_local; raise e) in
  cur_ns := saved_ns;
  local_types := saved_local;
  let t, _, _ = instantiate !level sch in
  t

(* ---- inference ---- *)
(* application. If the head's type is unknown, defer deciding between case analysis and a function call (reference "Value representation") *)
type app = { mutable head : ty; mutable args : (ty * pos) list; result : ty; alevel : int; apos : pos }

let pending_apps : app list ref = ref []
let () = pending_apps_reset_hook := fun () -> pending_apps := []

(* pass arguments one by one as long as the head's type is known. true if all were passed *)
let rec try_app app =
  match app.args with
  | [] ->
      unify_at app.result app.head app.apos ("the result type of the function application does not match");
      true
  | (ta, pos) :: rest -> (
      let step p r =
        flow_at p ta pos ("the argument type does not match");
        app.head <- r;
        app.args <- rest;
        try_app app
      in
      match prune app.head with
      | TVar _ -> false
      | TFun (p, r) -> step p r
      | TCon (d, targs) when d.is_sum -> (
          (* case analysis: unfold the sum type one level. r is a fresh type variable per unfolding *)
          match unfold d targs app.alevel with TFun (p, r) -> step p r | _ -> assert false)
      | t -> type_err pos (Msg.p "E0420" "applying arguments to a value that is not a function (type `%s`)" (show_type t)))

(* end of inferring a definition: an undecided head is a function type *)
let resolve_apps () =
  let rec loop () =
    let blocked = List.filter (fun a -> not (try_app a)) !pending_apps in
    pending_apps := blocked;
    match blocked with
    | [] -> ()
    | a :: _ ->
        (match (prune a.head, a.args) with
        | (TVar _ as h), (_, pos) :: _ ->
            let p = new_var a.alevel and r = new_var a.alevel in
            unify_at h (TFun (p, r)) pos ("not a function")
        | _ -> ());
        loop ()
  in
  loop ()

let is_general inst_vars =
  let rs = List.map (fun (_, v) -> prune v) inst_vars in
  List.for_all (function TVar _ -> true | _ -> false) rs
  && List.length (List.sort_uniq compare (List.map (function TVar v -> v.vid | _ -> 0) rs)) = List.length rs

let rigidify_var t = match prune t with TVar v -> let r = new_rigid (Option.value v.hint ~default:"a") in v.link <- Some (TRigid r); r | _ -> assert false

let rec infer e =
  match e with
  | A.Var (name, pos) -> infer_var name pos
  | A.Num (A.NNum q, _) -> (TCon (d_num, []), R.lit (R.num_v q))
  | A.Num (A.NFloat f, _) -> (TCon (d_float, []), R.lit (R.VFloat f))
  | A.Str (s, _) -> (TCon (d_text, []), R.lit (R.VText s))
  | A.App (f, args, _) ->
      (* reference "Rules of arithmetic": warn when a non-integer number literal is the exponent of ^ (the exponent is truncated) *)
      (match (f, args) with
      | A.Var ("^", fp), [ _; A.Num (A.NNum q, qp) ]
        when (not (Num.is_int q)) && (not (locally_bound "^"))
             && (match (resolve_value "^", prelude_value "^") with Some a, Some b -> a == b | _ -> false) ->
          ignore fp;
          warn qp (Msg.p "W0007" "the exponent %s of `^` is not an integer (it is truncated to %s; use math.pow for approximate powers)" (Num.to_text q) (Z.to_string (Num.trunc q)))
      | _ -> ());
      let tf, cf = infer f in
      let targs = List.map (fun a -> let ta, ca = infer a in ((ta, A.pos_of a), ca)) args in
      let app = { head = tf; args = List.map fst targs; result = new_var !level; alevel = !level; apos = A.pos_of f } in
      if not (try_app app) then pending_apps := app :: !pending_apps;
      (app.result, R.App (cf, List.map snd targs))
  | A.Lam (types, body, _) ->
      let ps = List.map (conv_type (Some !def_vm)) types in
      scope := FLam ps :: !scope;
      let tb, cb = infer body in
      scope := List.tl !scope;
      (fun_chain ps tb, R.Lam (List.length ps, cb))
  | A.SLam (n, body, pos) ->
      let ps = List.init n (fun _ -> new_var !level) in
      ignore pos;
      scope := FSLam ps :: !scope;
      let tb, cb = infer body in
      scope := List.tl !scope;
      (fun_chain ps tb, R.Lam (n, cb))
  | A.Bind (name, rhs, body, pos) -> infer_bind name rhs body pos
  | A.Sugar (_, _, pos) | A.SumDef (_, _, pos) | A.DeriveDef (_, _, pos) | A.Case (_, _, pos) | A.Destr (_, _, _, pos)
  | A.AsBind (_, _, _, _, pos) ->
      Errors.internal_at pos "unexpanded sugar"

and infer_var name pos =
  check_pct name pos;
  if name = "_" then type_err pos (Msg.p "E0441" "`_` is a reserved symbol and cannot be used as a value");
  let plen = String.length prelude_prefix in
  if String.length name > plen && String.sub name 0 plen = prelude_prefix then
    infer_prelude_name (String.sub name plen (String.length name - plen)) pos
  else if has_prefix "#extern:" name then infer_extern (int_of_string (drop_prefix "#extern:" name)) pos
  else if has_prefix "#s" name && pct_index ("%" ^ drop_prefix "#s" name) <> None then begin
    (* arguments of a \ inserted by expansion *)
    let k = Option.get (pct_index ("%" ^ drop_prefix "#s" name)) in
    let rec find i = function
      | FSLam ts :: _ -> (List.nth ts (k - 1), R.Ref (i, k - 1))
      | _ :: rest -> find (i + 1) rest
      | [] -> Errors.internal_at pos "reference to an inserted argument"
    in
    find 0 !scope
  end
  else
  match pct_index name with
  | Some k ->
      let rec find i = function
        | FLam ts :: _ ->
            if k < 1 || k > List.length ts then
              type_err pos (Msg.p "E0442" "there is no argument for `%s` (there are %d arguments)" name (List.length ts));
            (List.nth ts (k - 1), R.Ref (i, k - 1))
        | _ :: rest -> find (i + 1) rest
        | [] -> type_err pos (Msg.p "E0443" "`%s` cannot be used outside a lambda" name)
      in
      find 0 !scope
  | None -> (
      if is_type_name name then
        type_err pos (Msg.p "E0444" "using the type name `%s` as a value is not supported during 0.x" name);
      let rec find_local i = function
        | FBind b :: _ when b.bname = name ->
            let t =
              match (b.bscheme, b.mono) with
              | Some s, _ -> let t, _, _ = instantiate !level s in t
              | None, Some m -> m
              | None, None -> assert false
            in
            record_ref pos name (TLocal b.bpos) t;
            Some (t, R.Ref (i, 0))
        | _ :: rest -> find_local (i + 1) rest
        | [] -> None
      in
      match find_local 0 !scope with
      | Some r -> r
      | None -> (
          match resolve_value_full ~pos name with
          | Some (_, Some (f, q)) when private_violation f q name ->
              let shown = if has_prefix root_prefix name then drop_prefix root_prefix name else name in
              type_err pos (Msg.p "E0445" "`%s` is a private name (it starts with `_`) and cannot be referenced from outside the namespace `%s`" shown (String.concat "." f.npath))
          | r ->
              let t, c = infer_entry ~user:true (Option.map fst r) name pos in
              (if !recording then
                 let last = match String.rindex_opt name '.' with Some k -> String.sub name (k + 1) (String.length name - k - 1) | None -> name in
                 match r with
                 | Some (_, Some (f, _)) -> record_ref pos name (TGlobal (full_name f.npath last)) t
                 | _ -> record_ref pos name (TPrelude name) t);
              (t, c)))

(* names inserted by sugars: look up the initial environment's definitions *)
and infer_prelude_name name pos = infer_entry (prelude_value name) name pos

and infer_entry ?(user = false) entry name pos =
          match entry with
          | Some GPending -> Errors.internal_at pos (Printf.sprintf "`%s` is not inferred yet" name)
          | Some (GAnn sch) ->
              let t, _, _ = instantiate !level sch in
              (t, R.lit (R.VInt Z.zero))
          | Some (GDef g) ->
              let t, cons, _ = instantiate !level g.gsch in
              if cons = [] then (t, R.Global g.slot)
              else
                let phs = List.map (fun (gr, ct) -> R.Hole (add_ph gr ct pos).hole) cons in
                (t, R.App (R.Global g.slot, phs))
          | Some (GSelf s) ->
              let p = new_ph None s.stype pos (depth ()) in
              s.refs <- p :: s.refs;
              (s.stype, R.Hole p.hole)
          | Some (GGroup g) ->
              let t, _, _ = instantiate !level g.gscheme in
              (t, R.Hole (add_ph g t pos).hole)
          | Some (GTent tn) ->
              let t, _, _ = instantiate !level tn.tgroup.gscheme in
              let p = add_ph tn.tgroup t pos in
              tn.occ <- p :: tn.occ;
              (t, R.Hole p.hole)
          | None -> (
              (* built-ins of an initial-environment namespace hidden by a user namespace (int etc.) are not visible *)
              let hidden = user && hidden_initial name in
              match (if hidden then None else Prims.find name) with
              | Some (sig_, _, _) -> (prim_type name sig_, R.lit (Prims.value name))
              | None ->
                  let key = if has_prefix root_prefix name then drop_prefix root_prefix name else name in
                  let suffix x = x = key || (String.length x > String.length key && String.sub x (String.length x - String.length key - 1) (String.length key + 1) = "." ^ key) in
                  if user && List.exists suffix !Desugar.uncommon_fields then
                    type_err pos
                      (Msg.p "E0446" "there is no accessor `%s` (it is not created because the field is not shared by all constructors; use `#case`)" name)
                  else type_err pos (Msg.p "E0447" "the name `%s` is not defined" key))

(* ---- bindings inside expressions (local) ---- *)
and locally_bound name = List.exists (function FBind b -> b.bname = name | _ -> false) !scope

and infer_bind name rhs body pos =
  if is_type_name name then begin
    let old = !local_types in
    define_type ~local:true name rhs;
    let r = infer body in
    local_types := old;
    r
  end
  else if is_annotation name rhs then begin
    let ann_t = conv_type (Some !def_vm) rhs in
    match body with
    | A.Bind (n2, rhs2, body2, pos2) when n2 = name && not (is_annotation n2 rhs2) ->
        local_def name rhs2 body2 pos2 (Some ann_t)
    | _ -> type_err pos (Msg.p "E0448" "the type annotation `%s` is not immediately followed by a definition of the same name" name)
  end
  else local_def name rhs body pos None

and local_def name rhs body pos ann =
  if (not !in_prelude) && String.contains name '.' && not (name <> "" && name.[0] = '#') then
    type_err pos (Msg.p "E0449" "the binding name `%s` must not contain `.`" name);
  if not (locally_bound name) then warn_hides name pos;
  let outer = !level in
  set_level (outer + 1);
  let mono = match ann with Some a -> a | None -> new_var !level in
  let fr = { bname = name; bpos = pos; mono = Some mono; bscheme = None } in
  scope := FBind fr :: !scope;
  if !recording && not !in_prelude then rec_locals := (pos, name, mono) :: !rec_locals;
  let t, crhs = infer rhs in
  set_level outer;
  (* bindings inside expressions are not generalized (reference "Types of bindings in expressions"). Outer type variables are shared as is *)
  (match ann with
  | Some _ ->
      check_at mono t (A.pos_of rhs) (Printf.sprintf "the type of the definition of `%s` does not match its annotation" name)
  | None -> unify_at mono t (A.pos_of rhs) (Printf.sprintf "the types of the recursive uses of `%s` do not match" name));
  let tb, cb =
    match (ann, body) with
    | Some _, A.Bind (n2, rhs2, body2, pos2) when n2 = name && not (is_annotation n2 rhs2) ->
        local_def name rhs2 body2 pos2 ann
    | _ -> infer body
  in
  scope := List.tl !scope;
  (tb, R.Bind (crhs, cb))

(* ---- instance selection (constraint resolution) ---- *)
let group_of p = match p.pgroup with Some g -> g | None -> assert false

let candidates g t =
  List.filter
    (fun inst ->
      let m = mark () in
      let ok =
        try
          let it, _, _ = instantiate !level { sty = inst.ischeme.sty; cons = [] } in
          unify it t;
          true
        with Unify_fail -> false
      in
      rollback m;
      ok)
    (all_insts g)

(* whether some instance unifies with the required type t (rigid type variables count as type variables) *)
let unifiable_any g t =
  let m = mark () in
  let ok =
    List.exists
      (fun inst ->
        let m2 = mark () in
        let r =
          try
            let rs = ref [] in
            let t' =
              copy_type
                (function
                  | TRigid r -> (
                      match List.assq_opt r !rs with
                      | Some v -> Some v
                      | None -> let v = new_var !level in rs := (r, v) :: !rs; Some v)
                  | _ -> None)
                t
            in
            let it, _, _ = instantiate !level { sty = inst.ischeme.sty; cons = [] } in
            unify it t';
            true
          with Unify_fail -> false
        in
        rollback m2;
        r)
      (all_insts g)
  in
  rollback m;
  ok

(* instances of which the required type t is a specialization (t's type variables are fixed while matching) *)
let matching g t =
  List.filter
    (fun inst ->
      let m = mark () in
      let ok =
        try
          let fixed = List.map (fun v -> (v, TRigid (new_rigid "t"))) (free_vars t) in
          let t' = copy_type (function TVar v -> List.assq_opt v fixed | _ -> None) t in
          let it, _, _ = instantiate !level { sty = inst.ischeme.sty; cons = [] } in
          unify it t';
          true
        with Unify_fail -> false
      in
      rollback m;
      ok)
    (all_insts g)

let self_code slot k hops =
  if k = 0 then R.Global slot else R.App (R.Global slot, List.init k (fun i -> R.Ref (hops, i)))

(* body taking k dictionary arguments. For a non-function binding (a value), mark the binding/dictionary pair as being evaluated (0.26, B-1) *)
let wrap_body ?slot k body =
  if k = 0 then R.Enter body
  else match (body, slot) with
    | R.Lam _, _ | _, None -> R.Lam (k, body)
    | _, Some s -> R.Lam (k, R.Guard (s, body))

let rigid_deferable sks t =
  List.exists (fun r -> List.memq r sks) (rigids t) && free_vars t = []

let rec commit p inst owner =
  if inst.state = `Pending then finalize_instance inst;
  let gname = (group_of p).gname in
  if inst.state = `Solving && not (match owner with Some o -> o == inst | None -> false) then begin
    (* instances using each other (mutually recursive types etc.): resolve with the dictionary arguments found in the previous round, until a fixed point *)
    let it, cons, _ = instantiate !level inst.ischeme in
    unify it p.pty;
    let subs = List.map (fun (g, ct) -> new_ph ~depth_:(p.depth + 1) (Some g) ct p.ppos p.hops) cons in
    p.hole.target <-
      Some (if subs = [] then R.Global inst.islot else R.App (R.Global inst.islot, List.map (fun s -> R.Hole s.hole) subs));
    subs
  end
  else if inst.state = `Solving then begin
    let it, _, mapping = instantiate !level { sty = inst.ischeme.sty; cons = [] } in
    unify it p.pty;
    List.iter2
      (fun g sk ->
        match List.assq_opt g mapping with
        | Some v when (match prune v with TRigid r -> r != sk | _ -> true) ->
            type_err p.ppos (Msg.p "E0461" "inside an implementation of `%s`, it cannot call itself at a different type (polymorphic recursion; see the reference section on polymorphic recursion)" gname)
        | _ -> ())
      inst.gens inst.skolems;
    inst.self_refs <- p :: inst.self_refs;
    []
  end
  else begin
    let it, cons, _ = instantiate !level inst.ischeme in
    unify it p.pty;
    let subs = List.map (fun (g, ct) -> new_ph ~depth_:(p.depth + 1) (Some g) ct p.ppos p.hops) cons in
    List.iter
      (fun s ->
        if s.depth > max_depth then
          type_err p.ppos
            (Msg.p "E0462" "resolving the implementation of `%s` does not terminate (the type required by the implementation is not smaller than the original type)"
               (group_of s).gname))
      subs;
    p.hole.target <-
      Some (if subs = [] then R.Global inst.islot else R.App (R.Global inst.islot, List.map (fun s -> R.Hole s.hole) subs));
    subs
  end

(* resolve constraints. Returns the constraints turned into dictionary arguments [(group, ty)] *)
(* whether instance o uses itself at the same type (rigid type variables unchanged) *)
and self_match o t =
  let m = mark () in
  let ok =
    try
      let it, _, mapping = instantiate !level { sty = o.ischeme.sty; cons = [] } in
      unify it t;
      List.for_all2
        (fun g sk -> match List.assq_opt g mapping with Some v -> (match prune v with TRigid r -> r == sk | _ -> false) | None -> true)
        o.gens o.skolems
    with Unify_fail -> false
  in
  rollback m;
  ok

(* Resolve constraints (reference "Type-directed instance selection").
   If the type is concrete, choose an instance; if type variables remain, turn it into a dictionary argument. Returns the list [(group, ty)] *)
and solve phs deferable owner =
  let deferred = ref [] in
  let rec process p =
    let g = group_of p in
    let t = p.pty in
    let ty () = show_type t in
    match owner with
    | Some o when List.memq o (all_insts g) && self_match o t ->
        (* use at the same type inside the instance body: a recursive call to that instance itself *)
        ignore (commit p o owner)
    | _ ->
        (* if the head of the required type (the type for the annotation's type variable) is a type variable, keep it polymorphic by dictionary passing *)
        let var_headed =
          let m = mark () in
          let a, _, mapping = instantiate !level g.gscheme in
          let r =
            try
              unify a t;
              List.exists (fun (_, v) -> match prune v with TVar _ | TRigid _ -> true | _ -> false) mapping
            with Unify_fail -> true
          in
          rollback m;
          r
        in
        if var_headed then begin
          (* even a use received through a dictionary is an error if the required type unifies with no instance type (reference "Instance selection") *)
          if not (unifiable_any g t) then
            type_err p.ppos (Msg.p "E0463" "no implementation of `%s` matches the type `%s` (it matches none of the implementation types)" g.gname (ty ()));
          if deferable t then begin
            let rec find i = function
              | (g', t') :: rest -> if g' == g && same_type t' t then i else find (i + 1) rest
              | [] -> deferred := !deferred @ [ (g, t) ]; i
            in
            p.hole.target <- Some (R.Ref (p.hops, find 0 !deferred))
          end
          else type_err p.ppos (Msg.p "E0464" "`%s`: type variables remain in the type `%s`, so no implementation can be selected" g.gname (ty ()))
        end
        else begin
          (* if the head is a type name or ->, choose right away even with type variables left (context reduction).
             The required type must be a specialization of the instance type *)
          match matching g t with
          | [ inst ] -> List.iter process (commit p inst owner)
          | [] ->
              if candidates g t <> [] then
                type_err p.ppos
                  (Msg.p "E0465" "`%s`: the type `%s` is not an instance of any implementation type, so no implementation can be selected" g.gname (ty ()))
              else type_err p.ppos (Msg.p "E0466" "`%s` has no implementation for the type `%s`" g.gname (ty ()))
          | cs ->
              type_err p.ppos
                (Msg.p "E0467" "`%s`: the type `%s` matches %d implementations, and one cannot be chosen" g.gname (ty ()) (List.length cs))
        end
  in
  List.iter process (List.filter (fun p -> (not p.is_self) && p.hole.target = None) (List.rev phs));
  !deferred

and finalize_instance inst =
  if inst.state = `Pending then begin
    inst.state <- `Solving;
    let deferred = solve inst.ipending (rigid_deferable inst.skolems) (Some inst) in
    let pairs = List.combine inst.skolems inst.gens in
    inst.ischeme.cons <- List.map (fun (g, t) -> (g, replace_rigids pairs t)) deferred;
    let k = List.length deferred in
    !codes.(inst.islot) <- Some (wrap_body ~slot:inst.islot k inst.ibody);
    List.iter (fun p -> p.hole.target <- Some (self_code inst.islot k p.hops)) inst.self_refs;
    inst.state <- `Done
  end

(* ---- top-level definitions ---- *)
let scheme_text s =
  let names = Hashtbl.create 8 in
  let t = show_type ~names s.sty in
  if s.cons = [] then t
  else
    t ^ ("   ;; required implementations: ")
    ^ String.concat ", " (List.map (fun (g, ct) -> g.gname ^ " : " ^ show_type ~names ct) s.cons)

(* types of prelude names (for rana doc) *)
let prelude_type name =
  match !prelude_globals with
  | None -> None
  | Some h -> (
      match Hashtbl.find_opt h name with
      | Some (GDef g) -> Some (scheme_text g.gsch)
      | Some (GGroup g) -> Some (scheme_text g.gscheme)
      | Some (GAnn sc) -> Some (scheme_text sc)
      | _ -> None)

let register g rhs =
  if not !in_prelude then user_defs := (g.name, g.slot, g.gsch, List.memq rhs !Desugar.generated) :: !user_defs;
  if g.gsch.cons = [] then printable := g :: !printable;
  if not !in_prelude then report := (g.name, scheme_text g.gsch) :: !report

let is_lam = function A.Lam _ -> true | _ -> false

let process_plain name rhs =
  warn_hides name (A.pos_of rhs);
  let slot = new_slot () in
  begin_def ();
  let ent = { stype = new_var 1; refs = [] } in
  Hashtbl.replace globals name (GSelf ent);
  let t, code = infer rhs in
  resolve_apps ();
  unify_at ent.stype t (A.pos_of rhs)
    (Printf.sprintf "the types of the recursive uses of `%s` do not match (a recursive function that takes a sum type value needs a type annotation)" name);
  let deferred = solve !pending (fun t -> List.exists (fun v -> v.level > 0) (free_vars t)) None in
  generalize t 0;
  List.iter
    (fun (g, ct) ->
      if List.exists (fun v -> v.level <> generic) (free_vars ct) then
        type_err (A.pos_of rhs) (Msg.p "E0468" "`%s`: the type `%s` is ambiguous, so no implementation can be selected" g.gname (show_type ct)))
    deferred;
  let k = List.length deferred in
  List.iter (fun p -> p.hole.target <- Some (self_code slot k p.hops)) ent.refs;
  end_def ();
  !codes.(slot) <- Some (wrap_body ~slot k code);
  let g = { name; slot; gsch = { sty = t; cons = deferred }; is_lambda = is_lam rhs } in
  Hashtbl.replace globals name (GDef g);
  register g rhs

let strip_prelude name =
  let pl = String.length prelude_prefix in
  if String.length name > pl && String.sub name 0 pl = prelude_prefix then String.sub name pl (String.length name - pl)
  else name
(* ==== sugars of the name resolution stage: #case, destructuring bindings, #new, #copy (reference "Expansion stages") ==== *)

(* constructor information (from #sum definitions; no type checking needed) *)
type ctor_info = {
  c_full : string; (* name only for the prelude, full name from root for users *)
  c_short : string; (* name for display (the last part) *)
  c_type : Desugar.sum_info;
  c_index : int;
  c_arity : int;
  c_fields : string list option;
}

let ctor_tbl : (string, ctor_info) Hashtbl.t = Hashtbl.create 32

let build_ctor_tbl () =
  Hashtbl.reset ctor_tbl;
  Hashtbl.iter
    (fun _ (info : Desugar.sum_info) ->
      List.iteri
        (fun i (c, fs, names) ->
          let short = match String.rindex_opt c '.' with Some k -> String.sub c (k + 1) (String.length c - k - 1) | None -> c in
          Hashtbl.replace ctor_tbl c
            { c_full = c; c_short = short; c_type = info; c_index = i; c_arity = List.length fs; c_fields = names })
        info.si_ctors)
    Desugar.sum_table

(* whether a value name is defined (expansion does not use value types, so only presence is checked) *)
let ns_names : (string list * string, unit) Hashtbl.t = Hashtbl.create 64

(* look up name as a constructor, ignoring bindings inside expressions *)
let lookup_ctor ?pos name : ctor_info option =
  if has_prefix prelude_prefix name then Hashtbl.find_opt ctor_tbl (drop_prefix prelude_prefix name)
  else
    match !cur_ns with
    | None -> Hashtbl.find_opt ctor_tbl name
    | Some ns -> (
        let get ns n = if Hashtbl.mem ns_names (ns.npath, n) then Some () else None in
        match lookup_name ?pos get ns name with
        | Some (f, (), _) -> (
            match Hashtbl.find_opt ctor_tbl (full_name f.npath (match String.rindex_opt name '.' with Some k -> String.sub name (k + 1) (String.length name - k - 1) | None -> name)) with
            | Some c when c.c_type.si_path <> None -> Some c
            | _ -> None)
        | None ->
            if has_prefix root_prefix name || hidden_initial name then None
            else
              match Hashtbl.find_opt ctor_tbl name with Some c when c.c_type.si_path = None -> Some c | _ -> None)

(* a name pointing to the constructor, unaffected by user bindings *)
let ctor_ref c pos = A.Var ((if c.c_type.si_path = None then prelude_prefix else root_prefix) ^ c.c_full, pos)
let type_ref (info : Desugar.sum_info) pos =
  let t = A.Var ((if info.si_path = None then prelude_prefix else root_prefix) ^ info.si_full, pos) in
  if info.si_nparams = 0 then t else A.App (t, List.init info.si_nparams (fun _ -> A.Var ("_", pos)), pos)

let fresh_counter = ref 0
let fresh base = incr fresh_counter; Printf.sprintf "#%s%d" base !fresh_counter

(* patterns *)
type pat = PWild | PVar of string * pos | PLit of A.expr | PCon of ctor_info * pat list

let rec pat_text ?(top = true) = function
  | PWild | PVar _ -> "_"
  | PLit (A.Num (A.NNum q, _)) -> Num.to_text q
  | PLit (A.Num (A.NFloat f, _)) -> Prims.float_show f
  | PLit (A.Str (s, _)) -> "\"" ^ s ^ "\""
  | PLit _ -> "?"
  | PCon (c, []) -> c.c_short
  | PCon (c, ps) ->
      let t = String.concat " " (c.c_short :: List.map (pat_text ~top:false) ps) in
      if top then t else "(" ^ t ^ ")"

let ctor_arity_err c n pos =
  type_err pos
    (Msg.p "E0481" "the constructor `%s` has %d fields (the pattern has %d)" c.c_short c.c_arity n)

(* patterns at field positions *)
let rec conv_field_pat locals e =
  match e with
  | A.Var ("_", _) -> PWild
  | A.Var (n, p) | A.App (A.Var (n, p), [], _) -> (
      match if List.mem n locals then None else lookup_ctor ~pos:p n with
      | Some c -> if c.c_arity <> 0 then ctor_arity_err c 0 p else PCon (c, [])
      | None ->
          if List.mem n locals && lookup_ctor n <> None then
            type_err p (Msg.p "E0482" "`%s` in the pattern is a constructor name hidden by a local binding, so it cannot be used as a variable either" n);
          if String.contains n '.' || not (n <> "" && ((n.[0] >= 'a' && n.[0] <= 'z') || n.[0] = '_' || n.[0] = '#')) then
            type_err p (Msg.p "E0483" "`%s` in the pattern is not a constructor" n);
          PVar (n, p))
  | A.Num _ | A.Str _ -> PLit e
  | A.App (A.Var (n, p), args, _) -> conv_ctor_pat locals n p args
  | e -> type_err (A.pos_of e) (Msg.p "E0484" "invalid pattern (allowed: `_`, variables, literals, `(constructor pattern...)`)")

and conv_ctor_pat locals n p args =
  match if List.mem n locals then None else lookup_ctor ~pos:p n with
  | Some c -> (
      match (args, c.c_fields) with
      | A.App (A.Var (f0, _), _, _) :: _, Some fs when List.mem f0 fs ->
          (* named field patterns (reference "Named field patterns") *)
          let given =
            List.map
              (function
                | A.App (A.Var (f, fp), sub, _) when List.mem f fs ->
                    let pt =
                      match sub with
                      | [] ->
                          (* (w) binds a variable with the same name as the field. Error if w is visible as a constructor *)
                          if (not (List.mem f locals)) && lookup_ctor f <> None then
                            type_err fp
                              (Msg.p "E0485" "`(%s)`: `%s` is a constructor name, so the short form cannot be used; write `(%s other-name)`" f f f);
                          PVar (f, fp)
                      | [ x ] -> conv_field_pat locals x
                      | x :: _ -> type_err (A.pos_of x) (Msg.p "E0486" "write only one pattern for the field `%s`" f)
                    in
                    (f, fp, pt)
                | A.App (A.Var (f, fp), _, _) when not (List.mem f fs) && not (String.contains f '.') && lookup_ctor f = None ->
                    type_err fp (Msg.p "E0487" "the constructor `%s` has no field `%s`" c.c_short f)
                | e ->
                    type_err (A.pos_of e)
                      (Msg.p "E0488" "named and positional fields cannot be mixed in a pattern for the constructor `%s`" c.c_short))
              args
          in
          let seen = Hashtbl.create 8 in
          List.iter
            (fun (f, fp, _) ->
              if Hashtbl.mem seen f then type_err fp (Msg.p "E0489" "the field `%s` appears twice in the pattern" f);
              Hashtbl.replace seen f ())
            given;
          PCon (c, List.map (fun f -> match List.find_opt (fun (g, _, _) -> g = f) given with Some (_, _, pt) -> pt | None -> PWild) fs)
      | _ ->
          if List.length args <> c.c_arity then ctor_arity_err c (List.length args) p;
          PCon (c, List.map (conv_field_pat locals) args))
  | None ->
      if List.mem n locals then
        type_err p (Msg.p "E0490" "`%s` in the pattern is hidden by a local binding, so it cannot be used as a constructor" n);
      type_err p (Msg.p "E0491" "`%s` in the pattern is not a constructor defined with `#sum`" n)

(* top-level patterns (#case arms) *)
let conv_top_pat locals pats =
  match pats with
  | [ A.Var ("_", _) ] -> PWild
  | [ (A.Num _ | A.Str _) as e ] -> PLit e
  | [ A.Var (n, p) ] -> (
      match if List.mem n locals then None else lookup_ctor ~pos:p n with
      | Some c -> if c.c_arity <> 0 then ctor_arity_err c 0 p else PCon (c, [])
      | None ->
          if List.mem n locals then
            type_err p (Msg.p "E0490" "`%s` in the pattern is hidden by a local binding, so it cannot be used as a constructor" n);
          type_err p
            (Msg.p "E0492" "a top-level pattern cannot be just the variable `%s` (this guards against misspelled constructor names; refer to the value itself by the name of the scrutinee)" n))
  | A.Var (n, p) :: args -> conv_ctor_pat locals n p args
  | e :: _ -> type_err (A.pos_of e) (Msg.p "E0493" "invalid pattern")
  | [] -> assert false

let rec pat_vars = function
  | PVar (n, p) -> [ (n, p) ]
  | PCon (_, ps) -> List.concat_map pat_vars ps
  | _ -> []

let check_dup_vars pat =
  let seen = Hashtbl.create 8 in
  List.iter
    (fun (n, p) ->
      if Hashtbl.mem seen n then type_err p (Msg.p "E0494" "the variable `%s` is used twice in one arm" n);
      Hashtbl.replace seen n ())
    (pat_vars pat)

(* ---- missing and unreachable arms (by pattern matrices) ---- *)
let same_ctor_type pos (cs : ctor_info list) =
  match cs with
  | c :: rest ->
      List.iter
        (fun d ->
          if d.c_type.si_full <> c.c_type.si_full then
            type_err pos
              (Msg.p "E0495" "constructors of different types, `%s` and `%s`, appear in the same position" c.c_short d.c_short))
        rest
  | [] -> ()

let lit_eq a b =
  match (a, b) with
  | A.Num (A.NNum x, _), A.Num (A.NNum y, _) -> Rat.equal x y
  | A.Num (A.NFloat x, _), A.Num (A.NFloat y, _) -> x = y
  | A.Str (x, _), A.Str (y, _) -> x = y
  | _ -> false

let wild_like = function PWild | PVar _ -> true | _ -> false

let specialize_ctor c rows =
  List.filter_map
    (function
      | PCon (d, ps) :: rest -> if d.c_index = c.c_index && d.c_type.si_full = c.c_type.si_full then Some (ps @ rest) else None
      | p :: rest when wild_like p -> Some (List.init c.c_arity (fun _ -> PWild) @ rest)
      | _ :: _ -> None
      | [] -> None)
    rows

let specialize_lit l rows =
  List.filter_map
    (function PLit m :: rest -> if lit_eq l m then Some rest else None | p :: rest when wild_like p -> Some rest | _ -> None)
    rows

let default_rows rows = List.filter_map (function p :: rest when wild_like p -> Some rest | _ -> None) rows

let head_ctors pos rows =
  let cs = List.filter_map (function PCon (c, _) :: _ -> Some c | _ -> None) rows in
  let has_lit = List.exists (function PLit _ :: _ -> true | _ -> false) rows in
  if cs <> [] && has_lit then type_err pos (Msg.p "E0496" "constructors and literals are mixed in the same position");
  same_ctor_type pos cs;
  cs

let all_ctors_of (c : ctor_info) =
  List.filter_map (fun (n, _, _) -> Hashtbl.find_opt ctor_tbl n) c.c_type.si_ctors

(* whether row q matches a value that no row in rows matches (reference "Missing and unreachable arms") *)
let rec useful pos rows q =
  match q with
  | [] -> rows = []
  | PCon (c, ps) :: rest -> useful pos (specialize_ctor c rows) (ps @ rest)
  | PLit l :: rest -> useful pos (specialize_lit l rows) rest
  | _ :: rest -> (
      let cs = head_ctors pos rows in
      match cs with
      | c :: _ ->
          let all = all_ctors_of c in
          let complete = List.for_all (fun a -> List.exists (fun d -> d.c_index = a.c_index) cs) all in
          if complete then
            List.exists (fun a -> useful pos (specialize_ctor a rows) (List.init a.c_arity (fun _ -> PWild) @ rest)) all
          else useful pos (default_rows rows) rest
      | [] -> useful pos (default_rows rows) rest)

(* an example value that no row in rows matches (a list of n positions) *)
let rec missing pos rows n =
  if n = 0 then (if rows = [] then Some [] else None)
  else
    let cs = head_ctors pos rows in
    match cs with
    | c :: _ ->
        let all = all_ctors_of c in
        let complete = List.for_all (fun a -> List.exists (fun d -> d.c_index = a.c_index) cs) all in
        if complete then
          List.fold_left
            (fun acc a ->
              match acc with
              | Some _ -> acc
              | None -> (
                  match missing pos (specialize_ctor a rows) (a.c_arity + n - 1) with
                  | Some w ->
                      let rec split k l = if k = 0 then ([], l) else match l with x :: r -> let a, b = split (k - 1) r in (x :: a, b) | [] -> ([], []) in
                      let args, rest = split a.c_arity w in
                      Some (PCon (a, args) :: rest)
                  | None -> None))
            None all
        else (
          match missing pos (default_rows rows) (n - 1) with
          | Some w ->
              let absent = List.find (fun a -> not (List.exists (fun d -> d.c_index = a.c_index) cs)) all in
              Some (PCon (absent, List.init absent.c_arity (fun _ -> PWild)) :: w)
          | None -> None)
    | [] -> (match missing pos (default_rows rows) (n - 1) with Some w -> Some (PWild :: w) | None -> None)

(* ---- expansion ---- *)

(* an expression matching the value of name scrut against pat, evaluating success on a match and fail (a name) otherwise *)
let rec match_code scrut pat success fail pos =
  match pat with
  | PWild -> success
  | PVar (n, p) -> A.Bind (n, A.Var (scrut, p), success, p)
  | PLit l ->
      A.App (A.App (A.Var ("#prelude.=", pos), [ A.Var (scrut, pos); l ], pos), [ success; A.Var (fail, pos) ], pos)
  | PCon (c, ps) ->
      let all = all_ctors_of c in
      let arms =
        List.map
          (fun a ->
            if a.c_index <> c.c_index then (if a.c_arity = 0 then A.Var (fail, pos) else A.SLam (a.c_arity, A.Var (fail, pos), pos))
            else if a.c_arity = 0 then success
            else
              let names = List.map (fun _ -> fresh "m") ps in
              let inner = List.fold_right2 (fun nm p acc -> match_code nm p acc fail pos) names ps success in
              let body = List.fold_right (fun (k, nm) acc -> A.Bind (nm, A.Var ("#s" ^ string_of_int k, pos), acc, pos)) (List.mapi (fun i nm -> (i + 1, nm)) names) inner in
              A.SLam (a.c_arity, body, pos))
          all
      in
      A.App (A.Var (scrut, pos), arms, pos)

(* type of the top-level constructor (annotation for the value being analyzed) *)
let first_ctor = function PCon (c, _) -> Some c | _ -> None

(* bind the analyzed value v to a name and annotate it *)
let bind_scrut v (c : ctor_info option) body_of pos =
  let x = fresh "c" in
  let body = body_of x in
  match c with
  | Some c -> A.Bind (x, type_ref c.c_type pos, A.Bind (x, v, body, pos), pos)
  | None -> A.Bind (x, v, body, pos)

let rec nexp locals e =
  match e with
  | A.Var _ | A.Num _ | A.Str _ -> e
  | A.App (f, args, p) -> A.App (nexp locals f, List.map (nexp locals) args, p)
  | A.Lam (ts, body, p) -> A.Lam (ts, nexp locals body, p)
  | A.SLam (n, body, p) -> A.SLam (n, nexp locals body, p)
  | A.Bind (n, rhs, body, p) ->
      if is_type_name n || is_annotation n rhs then A.Bind (n, rhs, nexp locals body, p)
      else let l = n :: locals in A.Bind (n, nexp l rhs, nexp l body, p)
  | A.Case (v, arms, p) -> expand_case locals (nexp locals v) arms p
  | A.Destr (pats, rhs, body, p) -> expand_destr locals pats (nexp locals rhs) body p
  | A.Sugar (Some "new", items, p) -> expand_new locals items p
  | A.Sugar (Some "copy", items, p) -> expand_copy locals items p
  | e -> e

and expand_case locals v arms p =
  let pats =
    List.map
      (fun (a : A.case_arm) ->
        let pt = conv_top_pat locals a.pat in
        check_dup_vars pt;
        (pt, a))
      arms
  in
  (* missing and unreachable arms *)
  let rows = ref [] in
  List.iter
    (fun (pt, (a : A.case_arm)) ->
      if not (useful p (List.rev !rows) [ pt ]) then warn a.arm_pos (Msg.p "W0008" "this arm is unreachable (an earlier arm always matches first)");
      rows := [ pt ] :: !rows)
    pats;
  (match missing p (List.rev !rows) 1 with
  | Some [ w ] -> type_err p (Msg.p "E0497" "`#case` does not handle the case `%s`" (pat_text w))
  | Some _ -> type_err p (Msg.p "E0498" "`#case` does not handle all cases")
  | None -> ());
  let ctor = List.find_map (fun (pt, _) -> first_ctor pt) pats in
  bind_scrut v ctor
    (fun x ->
      let fails = List.map (fun _ -> fresh "f") pats in
      let last = List.nth fails (List.length fails - 1) in
      (* the last failure is never evaluated since nothing is missing *)
      let rec build = function
        | [] -> assert false
        | [ ((pt, (a : A.case_arm)), f) ] ->
            let body = nexp (List.map fst (pat_vars pt) @ locals) a.body in
            match_code x pt body f a.arm_pos
        | ((pt, (a : A.case_arm)), f) :: (next :: _ as rest) ->
            let body = nexp (List.map fst (pat_vars pt) @ locals) a.body in
            ignore next;
            A.Bind (f, build rest, match_code x pt body f a.arm_pos, a.arm_pos)
      in
      A.Bind (last, A.Var (last, p), build (List.combine pats fails), p))
    p

and expand_destr locals pats rhs body p =
  let pt =
    match pats with
    | A.Var (n, np) :: args -> conv_ctor_pat locals n np args
    | e :: _ -> type_err (A.pos_of e) (Msg.p "E0499" "write the left side of a destructuring binding as `(constructor pattern...)`")
    | [] -> type_err p (Msg.p "E0499" "write the left side of a destructuring binding as `(constructor pattern...)`")
  in
  check_dup_vars pt;
  let rec irrefutable = function
    | PLit l -> type_err (A.pos_of l) (Msg.p "E0500" "a destructuring pattern cannot contain literals (use `#case` when the value might not match)")
    | PCon (c, ps) ->
        if List.length c.c_type.si_ctors <> 1 then
          type_err p
            (Msg.p "E0501" "the type of the constructor `%s` in the destructuring pattern has %d constructors (only irrefutable patterns are allowed; use `#case`)"
               c.c_short (List.length c.c_type.si_ctors));
        List.iter irrefutable ps
    | _ -> ()
  in
  irrefutable pt;
  let vars = pat_vars pt in
  bind_scrut rhs (first_ctor pt)
    (fun x ->
      (* extract each variable only once, when used *)
      let rec only n = function
        | PVar (m, mp) -> if m = n then PVar (m, mp) else PWild
        | PCon (c, ps) -> PCon (c, List.map (only n) ps)
        | q -> q
      in
      let body = nexp (List.map fst vars @ locals) body in
      List.fold_right
        (fun (n, np) acc ->
          let f = fresh "f" in
          let tmp = fresh "v" in
          let extract = A.Bind (f, A.Var (f, np), match_code x (only n pt) (A.Var (n, np)) f np, np) in
          (* extracting by the variable's name: go through an internal name first so it does not clash with the same name outside the body *)
          A.Bind (tmp, extract, A.Bind (n, A.Var (tmp, np), acc, np), np))
        vars body)
    p

and field_items what locals items =
  List.map
    (function
      | A.App (A.Var (f, fp), args, ap), _ ->
          let e = match args with [ x ] -> x | x :: rest -> A.App (x, rest, ap) | [] -> assert false in
          (f, fp, nexp locals e)
      | e, _ -> type_err (A.pos_of e) (Msg.p "E0511" "write the fields of `#%s` as `(field expression)`" what))
    items

and named_ctor what locals = function
  | (A.Var (n, np), _) -> (
      match if List.mem n locals then None else lookup_ctor ~pos:np n with
      | Some c -> (
          match c.c_fields with
          | Some names -> (c, names, np)
          | None ->
              type_err np (Msg.p "E0512" "`#%s` can only be used with constructors that have named fields (the fields of `%s` have no names)" what c.c_short))
      | None -> type_err np (Msg.p "E0513" "`#%s`: `%s` is not a constructor defined with `#sum`" what n))
  | (e, _) -> type_err (A.pos_of e) (Msg.p "E0514" "`#%s` must start with a constructor name" what)

and check_fields what c names fields =
  let seen = Hashtbl.create 8 in
  List.iter
    (fun (f, fp, _) ->
      if not (List.mem f names) then type_err fp (Msg.p "E0487" "the constructor `%s` has no field `%s`" c.c_short f);
      if Hashtbl.mem seen f then type_err fp (Msg.p "E0515" "`#%s`: the field `%s` is given twice" what f);
      Hashtbl.replace seen f ())
    fields

and expand_new locals items p =
  match items with
  | [] -> type_err p (Msg.p "E0516" "`#new` needs a constructor name")
  | first :: rest ->
      let c, names, np = named_ctor "new" locals first in
      let fields = field_items "new" locals rest in
      check_fields "new" c names fields;
      let args =
        List.map
          (fun f ->
            match List.find_opt (fun (g, _, _) -> g = f) fields with
            | Some (_, _, e) -> e
            | None -> type_err p (Msg.p "E0517" "`#new`: the constructor `%s` is missing the field `%s`" c.c_short f))
          names
      in
      if args = [] then ctor_ref c np else A.App (ctor_ref c np, args, p)

and expand_copy locals items p =
  match items with
  | first :: (v, _) :: rest ->
      let c, names, _ = named_ctor "copy" locals first in
      let fields = field_items "copy" locals rest in
      check_fields "copy" c names fields;
      List.iter
        (fun (f, fp, _) ->
          if List.mem (full_name (Option.value c.c_type.si_path ~default:[]) (c.c_short ^ "." ^ f)) !Desugar.uncommon_fields
             || List.mem (c.c_full ^ "." ^ f) !Desugar.uncommon_fields
          then
            type_err fp
              (Msg.p "E0518" "the field `%s` is not shared by all constructors of the type (there is no accessor `%s.%s`), so `#copy` cannot change it" f c.c_short f))
        fields;
      let v = nexp locals v in
      let all = all_ctors_of c in
      bind_scrut v (Some c)
        (fun x ->
          let arms =
            List.map
              (fun a ->
                let anames = Option.value a.c_fields ~default:[] in
                let args =
                  List.mapi
                    (fun i f -> match List.find_opt (fun (g, _, _) -> g = f) fields with Some (_, _, e) -> e | None -> A.Var ("#s" ^ string_of_int (i + 1), p))
                    anames
                in
                if a.c_arity = 0 then ctor_ref a p else A.SLam (a.c_arity, A.App (ctor_ref a p, args, p), p))
              all
          in
          A.App (A.Var (x, p), arms, p))
        p
  | _ -> type_err p (Msg.p "E0519" "write `#copy` as `#copy(constructor value (field expression)...)`")
(* ==== telling declarations from instances (reference "Declarations and instances"): decided only by written types ==== *)

(* list of (generalized) type variables (no duplicates, in order of appearance) *)
let gen_vars t =
  let seen = ref [] in
  let rec go t =
    match prune t with
    | TVar v when v.level = generic -> if not (List.memq v !seen) then seen := v :: !seen
    | TFun (a, b) -> go a; go b
    | TCon (_, args) -> List.iter go args
    | _ -> ()
  in
  go t;
  List.rev !seen

let has_vars (s : scheme) = gen_vars s.sty <> []
let is_concrete t = match prune t with TCon _ | TFun _ -> true | _ -> false

(* whether type s is a specialization of declared type d: `Strict (strictly more specific), `Equal (same type), `No *)
let specialization (d : scheme) (s : scheme) =
  let m = mark () in
  let r =
    try
      let dt, _, mapping = instantiate 1 d in
      let fixed = List.map (fun v -> (v, TRigid (new_rigid "t"))) (gen_vars s.sty) in
      let st = copy_type (function TVar v -> List.assq_opt v fixed | _ -> None) s.sty in
      unify dt st;
      let vs = List.map (fun (_, v) -> prune v) mapping in
      if List.exists is_concrete vs then `Strict
      else
        let rs = List.filter_map (function TRigid r -> Some r.rid | _ -> None) vs in
        if List.length rs = List.length vs && List.length (List.sort_uniq compare rs) = List.length rs then `Equal else `No
    with Unify_fail -> `No
  in
  rollback m;
  r

(* matching from the lambda's type. If the instance type is determined, return it (type variables generalized) *)
let lambda_match (d : scheme) rhs =
  match rhs with
  | A.Lam (ws, _, _) -> (
      let m = mark () in
      let result =
        try
          let dt, _, mapping = instantiate 1 d in
          let rec params t k = if k = 0 then [] else match prune t with TFun (a, b) -> a :: params b (k - 1) | _ -> [] in
          let ps = params dt (List.length ws) in
          let named = ref [] in
          let rec conv w =
            match w with
            | A.Var ("_", _) -> new_var 1
            | A.Var (n, pos) when not (is_type_name n) ->
                check_pct n pos;
                if pct_index n <> None then type_err pos (Msg.p "E0414" "`%%n` in a type list is not supported during 0.x");
                (match List.assoc_opt n !named with Some r -> TRigid r | None -> let r = new_rigid n in named := (n, r) :: !named; TRigid r)
            | A.Var (n, pos) when n = "->" -> type_err pos (Msg.p "E0411" "`->` needs argument types and a return type")
            | A.Var (n, pos) -> type_app n [] pos
            | A.App (A.Var ("->", _), args, pos) ->
                if List.length args < 2 then type_err pos (Msg.p "E0411" "`->` needs argument types and a return type");
                let ts = List.map conv args in
                let rev = List.rev ts in
                fun_chain (List.rev (List.tl rev)) (List.hd rev)
            | A.App (A.Var (n, _), args, pos) when is_type_name n -> type_app n (List.map conv args) pos
            | e -> type_err (A.pos_of e) (Msg.p "E0413" "invalid type expression")
          in
          List.iteri (fun i p -> unify p (conv (List.nth ws i))) ps;
          let vs = List.map (fun (_, v) -> prune v) mapping in
          let determined = List.for_all (fun v -> match v with TVar _ -> false | _ -> true) vs in
          if determined && List.exists is_concrete vs then begin
            (* instance type: type variables written by name and _ inside the type become type variables of the instance type *)
            let tbl = ref [] in
            let gen key hint =
              match List.assoc_opt key !tbl with
              | Some v -> Some (TVar v)
              | None -> let v = fresh_tvar ?hint generic in tbl := (key, v) :: !tbl; Some (TVar v)
            in
            Some
              (copy_type
                 (function TRigid r -> gen r.rid (Some r.rname) | TVar v -> gen (-v.vid) v.hint | _ -> None)
                 dt)
          end
          else None
        with Unify_fail -> None
      in
      rollback m;
      result)
  | _ -> None

(* classify a definition: from declared type d and the definition's annotation (if any), decide the instance type. None for a name definition *)
let classify_def (d : scheme) (ann : scheme option) rhs =
  match ann with
  | Some a -> (
      match specialization d a with
      | `Strict -> Some (copy_type (fun _ -> None) a.sty)
      | `Equal -> lambda_match d rhs
      | `No -> None)
  | None -> lambda_match d rhs

let new_instance group itype slot derived =
  { igroup = group; iderived = derived; islot = slot; ischeme = { sty = itype; cons = [] }; skolems = [];
    gens = gen_vars itype; ipending = []; ibody = R.lit (R.VInt Z.zero); state = `Done; self_refs = [] }

(* check an instance body. The instance type's variables are fixed (rigid) throughout the body (reference "Scope of type variables") *)
let infer_instance inst rhs what =
  begin_def ();
  let rig = List.map (fun g -> (g, new_rigid (Option.value g.hint ~default:"a"))) inst.gens in
  List.iter (fun (g, r) -> match g.hint with Some h -> !def_vm.vars <- (h, TRigid r) :: !def_vm.vars | None -> ()) rig;
  let inst_t = copy_type (function TVar v -> Option.map (fun r -> TRigid r) (List.assq_opt v rig) | _ -> None) inst.ischeme.sty in
  let t, code = infer rhs in
  check_at inst_t t (A.pos_of rhs) what;
  resolve_apps ();
  inst.skolems <- List.map snd rig;
  inst.ipending <- !pending;
  inst.ibody <- code;
  inst.state <- `Pending;
  inst.self_refs <- [];
  end_def ()

(* an annotated name definition (polymorphic function). Annotation type variables are fixed throughout the body. Put the definition in slot and return the gdef *)
(* poly_rec: treat references to itself as a name with the annotated type, with fresh type variables per reference (polymorphic recursion,
   using the dictionary arguments found in the previous round). false means monomorphic recursion *)
let infer_poly ?(poly_rec = false) name gname (ann : scheme) rhs slot set_entry =
  begin_def ();
  let dummy = { gname = name; gscheme = ann; insts = []; gparent = None; gns = None } in
  let tn = { tgroup = dummy; occ = [] } in
  if not poly_rec then set_entry (GTent tn);
  let _, _, mapping = instantiate !level ann in
  let rig = List.map (fun (g, _) -> (g, new_rigid (Option.value g.hint ~default:"a"))) mapping in
  List.iter (fun (g, r) -> match g.hint with Some h -> !def_vm.vars <- (h, TRigid r) :: !def_vm.vars | None -> ()) rig;
  let inst_t =
    copy_type (function TVar v when v.level = generic -> Option.map (fun r -> TRigid r) (List.assq_opt v rig) | _ -> None) ann.sty
  in
  let t, code = infer rhs in
  check_at inst_t t (A.pos_of rhs) (Printf.sprintf "the type of the definition of `%s` does not match its annotation" name);
  resolve_apps ();
  (* references to itself are monomorphic recursion *)
  List.iter
    (fun p ->
      pending := List.filter (fun q -> q != p) !pending;
      p.is_self <- true;
      unify_at p.pty inst_t p.ppos (Printf.sprintf "the types of the recursive uses of `%s` do not match" name))
    tn.occ;
  let sks = List.map snd rig in
  let deferred = solve !pending (rigid_deferable sks) None in
  let pairs = List.map (fun (g, r) -> (r, g)) rig in
  let cons = List.map (fun (g, ct) -> (g, replace_rigids pairs ct)) deferred in
  let k = List.length deferred in
  List.iter (fun p -> p.hole.target <- Some (self_code slot k p.hops)) tn.occ;
  end_def ();
  !codes.(slot) <- Some (wrap_body ~slot k code);
  let g = { name = gname; slot; gsch = { sty = ann.sty; cons }; is_lambda = is_lam rhs } in
  set_entry (GDef g);
  g

(* overlapping instances (reference "Coherence") *)
let overlap_check name target itype pos =
  List.iter
    (fun o ->
      if alpha_eq o.ischeme.sty itype then
        type_err pos (Msg.p "E0469" "`%s` has two implementations for the type `%s` (see the reference section on coherence)" name (show_type itype));
      let m = mark () in
      let overlap =
        try
          let a, _, _ = instantiate 1 { sty = o.ischeme.sty; cons = [] } in
          let b, _, _ = instantiate 1 { sty = itype; cons = [] } in
          unify a b; true
        with Unify_fail -> false
      in
      rollback m;
      if overlap then
        type_err pos
          (Msg.p "E0470" "`%s`: the implementation `%s` overlaps with the implementation `%s` (see the reference section on coherence)" name (show_type itype)
             (show_type o.ischeme.sty)))
    target

let rec spine e acc = match e with A.Bind (n, rhs, body, pos) -> spine body ((n, rhs, pos) :: acc) | e -> (List.rev acc, e)

(* ==== prelude: check the binding sequence in order ==== *)

(* register a prelude instance and check it right away *)
let prelude_instances group defs =
  let insts =
    List.map
      (fun (rhs, pos, itype, derived) ->
        let inst = new_instance group itype (new_slot ()) derived in
        overlap_check group.gname group.insts itype pos;
        group.insts <- group.insts @ [ inst ];
        (inst, rhs))
      defs
  in
  Hashtbl.replace globals group.gname (GGroup group);
  List.iter (fun (inst, rhs) -> infer_instance inst rhs (Printf.sprintf "the type of the implementation of `%s` does not match" group.gname)) insts;
  set_level 1;
  List.iter (fun (inst, _) -> finalize_instance inst) insts;
  set_level 0

let check_prelude prelude =
  reset ();
  reset_externs ();
  build_ctor_tbl ();
  let items, _ = spine prelude [] in
  let items = Array.of_list (List.map (fun (n, rhs, pos) -> (strip_prelude n, rhs, pos)) items) in
  let n = Array.length items in
  let i = ref 0 in
  let decl_of name = match Hashtbl.find_opt globals name with Some (GGroup g) -> Some g | _ -> None in
  while !i < n do
    let name, rhs, pos = items.(!i) in
    if is_type_name name then (define_type name rhs; incr i)
    else begin
      (* an annotation and the following definitions of the same name *)
      let ann = if is_annotation name rhs then Some (annotation_scheme rhs) else None in
      let j = ref (!i + 1) and run = ref [] in
      if ann = None then (run := [ (rhs, pos) ]; j := !i + 1)
      else
        while !j < n && (let n2, r2, _ = items.(!j) in n2 = name && not (is_annotation n2 r2)) do
          let _, r2, p2 = items.(!j) in
          run := !run @ [ (r2, p2) ];
          incr j
        done;
      i := !j;
      let run = List.map (fun (r, p) -> (nexp [] r, p, List.exists (fun (e, _) -> e == r) !Desugar.derived)) !run in
      let ann_rhs = rhs in
      match (ann, run, decl_of name) with
      | Some a, [], prev ->
          (* declaration *)
          if not (has_vars a) then type_err pos (Msg.p "E0471" "the declaration of a name with implementations needs type variables");
          (match prev with Some g when alpha_eq g.gscheme.sty a.sty -> type_err pos (Msg.p "E0472" "`%s` is already declared" name) | _ -> ());
          Hashtbl.replace globals name (GGroup { gname = name; gscheme = a; insts = []; gparent = None; gns = None })
      | _, _, Some g ->
          let cls = List.map (fun (r, p, orig) -> (r, p, orig, classify_def g.gscheme ann r)) run in
          if List.for_all (fun (_, _, _, c) -> c <> None) cls then
            prelude_instances g (List.map (fun (r, p, d, c) -> (r, p, Option.get c, d)) cls)
          else type_err pos (Msg.p "E0473" "the prelude definition of `%s` is not an implementation" name)
      | Some a, _, None when has_vars a ->
          let cls = List.map (fun (r, p, d) -> (r, p, d, lambda_match a r)) run in
          if List.for_all (fun (_, _, _, c) -> c <> None) cls then begin
            let g = { gname = name; gscheme = a; insts = []; gparent = None; gns = None } in
            prelude_instances g (List.map (fun (r, p, d, c) -> (r, p, Option.get c, d)) cls)
          end
          else if List.for_all (fun (_, _, _, c) -> c = None) cls then begin
            match run with
            | [ (r, _, _) ] ->
                let slot = new_slot () in
                let g = infer_poly name name a r slot (fun e -> Hashtbl.replace globals name e) in
                register g r
            | _ -> type_err pos (Msg.p "E0452" "`%s` is defined twice" name)
          end
          else type_err pos (Msg.p "E0474" "only some of the definitions of `%s` are implementations" name)
      | Some a, [ (r, _, _) ], None ->
          let slot = new_slot () in
          let g = infer_poly name name a r slot (fun e -> Hashtbl.replace globals name e) in
          ignore ann_rhs;
          register g r
      | None, [ (r, _, _) ], None -> process_plain name r
      | _ -> type_err pos (Msg.p "E0452" "`%s` is defined twice" name)
    end
  done;
  in_prelude := false;
  prelude_globals := Some (Hashtbl.copy globals);
  prelude_tenv := Some !tenv;
  user_defs := [];
  report := []

(* ==== user programs: namespaces (reference "Bindings and scope", "Namespaces", "Programs") ==== *)

type plain = {
  pl_name : string;
  pl_rhs : A.expr;
  pl_pos : pos;
  pl_ns : nsenv;
  pl_slot : int;
  pl_id : int;
  pl_gen : bool; (* defined automatically by #sum *)
  mutable pl_def : gdef option;
}

type poly = {
  po_name : string;
  po_ann : scheme;
  po_rhs : A.expr;
  po_ns : nsenv;
  po_slot : int;
  po_gen : bool;
  mutable po_def : gdef option;
}

type inst_item = { ii_rhs : A.expr; ii_ns : nsenv; ii_inst : instance; ii_name : string }

type item = IPlain of plain | IPoly of poly | IInst of inst_item | IDecl of group

(* names referenced in an expression (not bound inside it) *)
let rec free_names bound e acc =
  match e with
  | A.Var (n, _) ->
      if List.mem n bound || n = "_" || pct_index n <> None || is_type_name n then acc
      else if has_prefix root_prefix n then n :: acc
      else if n <> "" && n.[0] = '#' then acc
      else n :: acc
  | A.App (f, args, _) -> List.fold_left (fun acc a -> free_names bound a acc) (free_names bound f acc) args
  | A.Lam (_, body, _) | A.SLam (_, body, _) -> free_names bound body acc
  | A.Bind (n, rhs, body, _) ->
      if is_type_name n then free_names bound body acc
      else
        let bound = n :: bound in
        let acc = if is_annotation n rhs then acc else free_names bound rhs acc in
        free_names bound body acc
  | _ -> acc

(* Tarjan's strongly connected components. Returned dependencies first *)
let sccs (nodes : int list) (succ : int -> int list) =
  let index = Hashtbl.create 64 and low = Hashtbl.create 64 and on_stack = Hashtbl.create 64 in
  let stack = ref [] and counter = ref 0 and out = ref [] in
  let rec visit v =
    Hashtbl.replace index v !counter;
    Hashtbl.replace low v !counter;
    incr counter;
    stack := v :: !stack;
    Hashtbl.replace on_stack v true;
    List.iter
      (fun w ->
        if not (Hashtbl.mem index w) then (visit w; Hashtbl.replace low v (min (Hashtbl.find low v) (Hashtbl.find low w)))
        else if Hashtbl.find_opt on_stack w = Some true then
          Hashtbl.replace low v (min (Hashtbl.find low v) (Hashtbl.find index w)))
      (succ v);
    if Hashtbl.find low v = Hashtbl.find index v then begin
      let rec pop acc =
        match !stack with
        | w :: rest ->
            stack := rest;
            Hashtbl.replace on_stack w false;
            if w = v then w :: acc else pop (w :: acc)
        | [] -> acc
      in
      out := pop [] :: !out
    end
  in
  List.iter (fun v -> if not (Hashtbl.mem index v) then visit v) nodes;
  List.rev !out

(* namespace defining the head name of a type (None for built-ins and the prelude) *)
let head_ns t = match prune t with TCon (d, _) -> d.dns | _ -> None

let cons_text s =
  let names = Hashtbl.create 8 in
  ignore (show_type ~names s.sty);
  String.concat ", " (List.map (fun (g, ct) -> g.gname ^ " : " ^ show_type ~names ct) s.cons)

type result = {
  main_ty : ty option;
  main_code : R.code option;
  show_code : R.code option; (* code turning main.main into a string with show (when there is a show instance) *)
  all_codes : R.code array;
}

let check_sources ?(need_main = true) ?(entry = "main.main") (nss : Desugar.xns list) =
  in_prelude := false;
  let cond_rhs = ref [] and conditional = ref [] in
  warnings := !Desugar.warnings @ !warnings;
  build_ctor_tbl ();
  Hashtbl.reset ns_names;
  (* ---- tree of namespaces ---- *)
  let ns_list = ref [] in
  let rec build parent (x : Desugar.xns) =
    if Hashtbl.mem parent.nchildren x.xname then
      type_err x.xpos (Msg.p "E0454" "there are two namespaces named `%s`" (String.concat "." x.xpath));
    let ns = new_ns x.xpath (Some parent) in
    Hashtbl.add parent.nchildren x.xname ns;
    ns_list := (ns, x) :: !ns_list;
    List.iter (function Desugar.XNs c -> build ns c | _ -> ()) x.xitems
  in
  List.iter (build !root) nss;
  let ns_list = List.rev !ns_list in
  List.iter
    (fun (x : Desugar.xns) ->
      if List.mem x.xname initial_namespaces then
        warn x.xpos
          (Msg.p "W0005" "the namespace `%s` hides the namespace `%s` of the initial environment (`%s.x` refers to names in this namespace)" x.xname x.xname x.xname))
    nss;
  let binds (x : Desugar.xns) = List.filter_map (function Desugar.XBind (n, r, p) -> Some (n, r, p) | _ -> None) x.xitems in
  if !recording then
    List.iter (fun (ns, x) -> List.iter (fun (n, _, p) -> rec_defs := (full_name ns.npath n, p) :: !rec_defs) (binds x)) ns_list;
  (* ---- type definitions: register all first so they can refer to each other ---- *)
  let sums = ref [] in
  List.iter
    (fun (ns, x) ->
      List.iter
        (fun (n, rhs, pos) ->
          if is_type_name n then begin
            if List.mem n reserved_types then
              type_err pos (Msg.p "E0415" "`%s` is a core type of the language and cannot be defined" n);
            if hides_prelude_type n then warn pos (hide_type_msg n);
            if Hashtbl.mem ns.ntypes n then type_err pos (Msg.p "E0419" "the type `%s` is defined twice in the same namespace" n);
            let k, body =
              match rhs with
              | A.Lam (ps, b, _) ->
                  List.iter
                    (function A.Var ("Type", _) -> () | p -> type_err (A.pos_of p) (Msg.p "E0416" "only `Type` is supported as a parameter of a type definition"))
                    ps;
                  (List.length ps, b)
              | _ -> (0, rhs)
            in
            match (match body with A.App (f, _, _) -> f | b -> b) with
            | A.Var ("Sum", _) ->
                let d =
                  { dname = full_name ns.npath n; arity = k; is_sum = true; ctors = [];
                    cnames = (match List.assq_opt rhs !Desugar.sum_ctors with Some c -> c | None -> []);
                    dns = Some ns.npath }
                in
                Hashtbl.add ns.ntypes n (TDone (D d));
                sums := (ns, d, k, body) :: !sums
            | _ -> Hashtbl.add ns.ntypes n (TAlias { an = k; abody = body; ans = ns; astate = `Todo })
          end
          else if not (n <> "" && n.[0] = '#') then begin
            if hides_prelude_value n && not (Hashtbl.mem ns_names (ns.npath, n)) then warn pos (hide_value_msg n);
            Hashtbl.replace ns_names (ns.npath, n) ()
          end)
        (binds x))
    ns_list;
  (* ---- #deprecated: error unless it is a definition, type or constructor directly in the same namespace ---- *)
  List.iter
    (fun (ns, (x : Desugar.xns)) ->
      List.iter
        (function
          | Desugar.XDeprecated (n, pos, desc) ->
              if not (Hashtbl.mem ns.ntypes n || Hashtbl.mem ns_names (ns.npath, n)) then
                type_err pos (Msg.p "E0455" "`#deprecated`: the namespace `%s` has no `%s` directly inside it" (String.concat "." ns.npath) n);
              if Hashtbl.mem deprecated (ns.npath, n) then
                type_err pos (Msg.p "E0456" "`#deprecated`: `%s` is marked `#deprecated` twice" n);
              Hashtbl.replace deprecated (ns.npath, n) desc
          | _ -> ())
        x.xitems)
    ns_list;
  List.iter
    (fun (ns, d, k, body) ->
      cur_ns := Some ns;
      let ctors = match body with A.App (_, args, _) -> args | _ -> [] in
      if ctors = [] then type_err (A.pos_of body) (Msg.p "E0417" "`Sum` needs at least one `(Fields ...)`");
      d.ctors <-
        List.map
          (function
            | A.Var ("Fields", _) -> []
            | A.App (A.Var ("Fields", _), fs, _) -> List.map (conv_type ~nparams:k None) fs
            | c -> type_err (A.pos_of c) (Msg.p "E0418" "write the arguments of `Sum` as `(Fields ...)`"))
          ctors)
    (List.rev !sums);
  List.iter
    (fun (ns, _) ->
      cur_ns := Some ns;
      Hashtbl.iter (fun n t -> match t with TAlias a -> ignore (force_alias n a (A.pos_of a.abody)) | TDone _ -> ()) ns.ntypes)
    ns_list;
  (* ---- stage A: expand the sugars of the name resolution stage and classify declarations, instances and name definitions by written types only ---- *)
  let next_id = ref 0 in
  let user_insts = ref [] in
  (* declarations of name in the outer scope (outer namespaces and the initial environment) *)
  let rec outer_entry (ns : nsenv) name =
    match ns.nparent with
    | Some p when p != !root -> (
        match Hashtbl.find_opt p.ndefs name with Some e -> Some e | None -> outer_entry p name)
    | _ -> prelude_value name
  in
  let base_group g = match g.gparent with Some p -> p | None -> g in
  let ns_items =
    List.map
      (fun (ns, x) ->
        cur_ns := Some ns;
        List.iter
          (fun (n, _, pos) ->
            if (not (is_type_name n)) && String.contains n '.' && not (n <> "" && n.[0] = '#') then
              type_err pos (Msg.p "E0450" "the definition name `%s` must not contain `.` (`.` only separates namespaces in full names)" n))
          (binds x);
        let bs =
          List.filter_map
            (fun (n, rhs, pos) ->
              if is_type_name n then None
              else
                let gen = List.memq rhs !Desugar.generated in
                let derived = List.exists (fun (e, _) -> e == rhs) !Desugar.derived in
                let derived_info = Option.map snd (List.find_opt (fun (e, _) -> e == rhs) !Desugar.derived) in
                let ann = if is_annotation n rhs then Some (annotation_scheme rhs) else None in
                let is_cond = List.memq rhs !Desugar.derived_compare in
                let rhs = if ann = None then nexp [] rhs else rhs in
                if is_cond then cond_rhs := rhs :: !cond_rhs;
                Some (n, rhs, pos, ann, gen, derived, derived_info))
            (binds x)
        in
        (* group per name: an annotation and the following definitions (up to the next annotation of the same name) *)
        (* positions of bindings per name (indexes into bs, in order). Build a table so large inputs stay n log n *)
        let arr = Array.of_list bs in
        let len = Array.length arr in
        let name_of k = let m, _, _, _, _, _, _ = arr.(k) in m in
        let idx : (string, int list) Hashtbl.t = Hashtbl.create (max 16 len) in
        for k = len - 1 downto 0 do
          let n = name_of k in
          Hashtbl.replace idx n (k :: Option.value (Hashtbl.find_opt idx n) ~default:[])
        done;
        let first_off n = let _, _, (p : pos), _, _, _, _ = arr.(List.hd (Hashtbl.find idx n)) in p.off in
        let names = Hashtbl.fold (fun n _ acc -> (first_off n, n) :: acc) idx [] in
        let names = List.map snd (List.sort compare names) in
        (* an annotation applies to the definitions of the same name right after it (reference "Definitions and type annotations").
           an annotation not followed by definitions is a declaration only if the next binding of the same name is an annotation, or there is none *)
        let segments n =
          let consumed = Hashtbl.create 8 in
          let out = ref [] in
          let rec walk = function
            | [] -> ()
            | k :: rest ->
                (if not (Hashtbl.mem consumed k) then
                   match arr.(k) with
                   | _, _, pos, Some a, _, _, _ ->
                       let defs = ref [] and j = ref (k + 1) in
                       while !j < len && (match arr.(!j) with m, _, _, None, _, _, _ -> m = n | _ -> false) do
                         let _, rhs, p2, _, gen, der, di = arr.(!j) in
                         defs := (rhs, p2, gen, der, di) :: !defs;
                         Hashtbl.replace consumed !j ();
                         incr j
                       done;
                       let defs = List.rev !defs in
                       if defs = [] then begin
                         match rest with
                         | q :: _ when (match arr.(q) with _, _, _, None, _, _, _ -> true | _ -> false) ->
                             type_err pos
                               (Msg.p "E0451" "the type annotation `%s` is not immediately followed by a definition of `%s` (the next binding is `%s`)" (strip_prelude n)
                                  (strip_prelude n) (strip_prelude (name_of (k + 1))))
                         | _ -> ()
                       end;
                       out := (Some (a, pos), defs) :: !out
                   | _, rhs, pos, None, gen, der, di -> out := (None, [ (rhs, pos, gen, der, di) ]) :: !out);
                walk rest
          in
          walk (Hashtbl.find idx n);
          List.rev !out
        in
        let defined = Hashtbl.create 16 in
        let define name pos =
          if Hashtbl.mem defined name then
            type_err pos (Msg.p "E0453" "in the namespace `%s`, `%s` is defined twice" (String.concat "." ns.npath) name);
          Hashtbl.replace defined name ()
        in
        let out = ref [] in
        let add_instance real g rhs pos itype derived_info =
          (* type T: the type for the declaration's type variable (e.g. Color for \ Color of show : -> a Text) *)
          let ts =
            let m = mark () in
            let a, _, mapping = instantiate 1 g.gscheme in
            let b, _, _ = instantiate 1 { sty = itype; cons = [] } in
            (try unify a b with Unify_fail -> ());
            let ts = List.map (fun (_, v) -> copy_type (fun _ -> None) v) mapping in
            rollback m;
            ts
          in
          let orphan =
            not ((match g.gns with Some dn -> is_prefix dn ns.npath | None -> false)
                 || List.exists (fun t -> match head_ns t with Some tn -> is_prefix tn ns.npath | None -> false) ts)
          in
          let target =
            if not orphan then g
            else begin
              (match derived_info with
              | Some (info : Desugar.sum_info) ->
                  warn pos
                    (Msg.p "W0009" "write `#derive` in the namespace that defines the type `%s` (here it becomes an orphan implementation and is not selected automatically)"
                       info.si_full)
              | None -> ());
              match Hashtbl.find_opt ns.ndefs real with
              | Some (GGroup v) when (match v.gparent with Some p -> p == g | None -> false) -> v
              | _ ->
                  define real pos;
                  let v = { gname = full_name ns.npath real; gscheme = g.gscheme; insts = []; gparent = Some g; gns = Some ns.npath } in
                  Hashtbl.replace ns.ndefs real (GGroup v);
                  v
            end
          in
          overlap_check real (if orphan then target.insts else all_insts target) itype pos;
          if orphan then
            List.iter (fun o -> if not (alpha_eq o.ischeme.sty itype) then overlap_check real [ o ] itype pos) (all_insts g);
          let inst = new_instance target itype (new_slot ()) (derived_info <> None) in
          if List.memq rhs !cond_rhs then conditional := (inst, target) :: !conditional;
          target.insts <- target.insts @ [ inst ];
          user_insts := inst :: !user_insts;
          out := IInst { ii_rhs = rhs; ii_ns = ns; ii_inst = inst; ii_name = real } :: !out
        in
        let name_def real ann rhs pos gen =
          define real pos;
          (match outer_entry ns real with Some e -> warn_hides_entry real pos (Some e) | None -> ());
          match ann with
          | Some a ->
              Hashtbl.replace ns.ndefs real (GAnn a);
              out := IPoly { po_name = real; po_ann = a; po_rhs = rhs; po_ns = ns; po_slot = new_slot (); po_gen = gen; po_def = None } :: !out
          | None ->
              Hashtbl.replace ns.ndefs real GPending;
              incr next_id;
              out :=
                IPlain { pl_name = real; pl_rhs = rhs; pl_pos = pos; pl_ns = ns; pl_slot = new_slot (); pl_id = !next_id; pl_gen = gen; pl_def = None }
                :: !out
        in
        List.iter
          (fun n ->
            let real = strip_prelude n in
            let segs = segments n in
            (* 1. declarations: annotations not followed by definitions *)
            List.iter
              (function
                | Some (a, pos), [] ->
                    if real <> n then Errors.internal_at pos "#prelude declaration";
                    if not (has_vars a) then
                      type_err pos (Msg.p "E0475" "the declaration of `%s`, a name with implementations, needs type variables (a type annotation not followed by a definition is a declaration)" real);
                    define real pos;
                    (match outer_entry ns real with
                    | Some (GGroup g) when alpha_eq (base_group g).gscheme.sty a.sty ->
                        type_err pos (Msg.p "E0476" "`%s`, a name with implementations, is already declared with the same type" real)
                    | e -> warn_hides_entry real pos e);
                    let g = { gname = full_name ns.npath real; gscheme = a; insts = []; gparent = None; gns = Some ns.npath } in
                    Hashtbl.replace ns.ndefs real (GGroup g);
                    out := IDecl g :: !out
                | _ -> ())
              segs;
            let own_decl () =
              match Hashtbl.find_opt ns.ndefs real with Some (GGroup g) when g.gparent = None -> Some g | _ -> None
            in
            let decl pos =
              if real <> n then (
                match prelude_value real with
                | Some (GGroup g) -> Some g
                | _ -> type_err pos (Msg.p "E0477" "`%s` is not a name with implementations" real))
              else
                match own_decl () with
                | Some g -> Some g
                | None -> (match outer_entry ns real with Some (GGroup g) -> Some (base_group g) | _ -> None)
            in
            List.iter
              (fun (head, defs) ->
                if defs <> [] then begin
                  let ann = Option.map fst head in
                  let defs = List.map (fun (rhs, pos, gen, _, di) -> (rhs, pos, gen, di)) defs in
                  let hpos = match head with Some (_, p) -> p | None -> (match defs with (_, p, _, _) :: _ -> p | [] -> assert false) in
                  match decl hpos with
                  | Some g ->
                      (* 3. classifying instances *)
                      List.iter
                        (fun (rhs, pos, gen, di) ->
                          match classify_def g.gscheme ann rhs with
                          | Some itype -> add_instance real g rhs pos itype di
                          | None ->
                              if real <> n then
                                type_err pos (Msg.p "E0478" "the definition created by `#derive` is not an implementation of `%s`" real);
                              if own_decl () <> None then
                                type_err pos
                                  (Msg.p "E0479" "in the namespace `%s`, `%s` is defined twice (`%s` is declared, and this definition is not an implementation)"
                                     (String.concat "." ns.npath) real real);
                              name_def real ann rhs pos gen)
                        defs
                  | None -> (
                      match ann with
                      | Some a when has_vars a ->
                          (* 2. declarations by an annotation/definition pair *)
                          let cls = List.map (fun (rhs, pos, gen, di) -> (rhs, pos, gen, di, lambda_match a rhs)) defs in
                          if List.for_all (fun (_, _, _, _, c) -> c <> None) cls then begin
                            define real (snd (Option.get head));
                            (match outer_entry ns real with e -> warn_hides_entry real (snd (Option.get head)) e);
                            let g = { gname = full_name ns.npath real; gscheme = a; insts = []; gparent = None; gns = Some ns.npath } in
                            Hashtbl.replace ns.ndefs real (GGroup g);
                            out := IDecl g :: !out;
                            List.iter (fun (rhs, pos, _, di, c) -> add_instance real g rhs pos (Option.get c) di) cls
                          end
                          else if List.exists (fun (_, _, _, _, c) -> c <> None) cls then
                            type_err (snd (Option.get head))
                              (Msg.p "E0480" "only some of the definitions after the annotation of `%s` are implementations (either all or none of them must be implementations)" real)
                          else List.iter (fun (rhs, pos, gen, _) -> name_def real ann rhs pos gen) defs
                      | _ -> List.iter (fun (rhs, pos, gen, _) -> name_def real ann rhs pos gen) defs)
                end)
              segs)
          names;
        (ns, List.rev !out))
      ns_list
  in
  let all_items = List.concat_map snd ns_items in
  let plains = List.filter_map (function IPlain p -> Some p | _ -> None) all_items in
  let polys = List.filter_map (function IPoly p -> Some p | _ -> None) all_items in
  (* compare of #derive(T <): kept only if every concrete field type has a compare instance (reference "#derive") *)
  (match prelude_value "compare" with
  | Some (GGroup cg) ->
      let field_ok ft =
        match prune ft with
        | TVar _ -> true
        | _ ->
            let m = mark () in
            let a, _, _ = instantiate 1 cg.gscheme in
            let ok = (match prune a with TFun (p, _) -> (try unify p ft; matching cg a <> [] with Unify_fail -> false) | _ -> false) in
            rollback m;
            ok
      in
      let rec loop () =
        let changed = ref false in
        List.iter
          (fun (inst, target) ->
            if List.memq inst target.insts then
              let fields =
                match prune inst.ischeme.sty with
                | TFun (t, _) -> (
                    match prune t with
                    | TCon (d, args) -> List.concat_map (List.map (fun f -> subst_params f args)) d.ctors
                    | _ -> [])
                | _ -> []
              in
              if not (List.for_all field_ok fields) then begin
                target.insts <- List.filter (fun i -> i != inst) target.insts;
                user_insts := List.filter (fun i -> i != inst) !user_insts;
                changed := true
              end)
          !conditional;
        if !changed then loop ()
      in
      loop ()
  | _ -> ());
  let all_items = List.filter (function IInst i -> List.memq i.ii_inst i.ii_inst.igroup.insts | _ -> true) all_items in
  let ns_items =
    List.map (fun (ns, items) -> (ns, List.filter (function IInst i -> List.memq i.ii_inst i.ii_inst.igroup.insts | _ -> true) items)) ns_items
  in
  let insts = List.filter_map (function IInst i -> Some i | _ -> None) all_items in
  (* strongly connected components of definitions without annotation (dependencies first) *)
  let plain_tbl : (string list * string, plain) Hashtbl.t = Hashtbl.create 64 in
  List.iter (fun p -> Hashtbl.replace plain_tbl (p.pl_ns.npath, p.pl_name) p) plains;
  let by_id = Hashtbl.create 64 in
  List.iter (fun p -> Hashtbl.replace by_id p.pl_id p) plains;
  let succ id =
    let p = Hashtbl.find by_id id in
    let get ns n = if Hashtbl.mem ns_names (ns.npath, n) then Some (Hashtbl.find_opt plain_tbl (ns.npath, n)) else None in
    List.filter_map
      (fun n -> match lookup_name get p.pl_ns n with Some (_, Some q, _) -> Some q.pl_id | _ -> None)
      (free_names [] p.pl_rhs [])
  in
  let plain_sccs = List.map (List.map (Hashtbl.find by_id)) (sccs (List.map (fun p -> p.pl_id) plains) succ) in
  (* ---- infer groups of definitions without annotation ---- *)
  let process_plains (group : plain list) =
    begin_def ();
    let ents = List.map (fun p -> (p, { stype = new_var 1; refs = [] })) group in
    List.iter (fun (p, e) -> Hashtbl.replace p.pl_ns.ndefs p.pl_name (GSelf e)) ents;
    let results =
      List.map
        (fun (p, e) ->
          cur_ns := Some p.pl_ns;
          let t, code = infer p.pl_rhs in
          (p, e, t, code))
        ents
    in
    resolve_apps ();
    List.iter
      (fun (p, e, t, _) ->
        unify_at e.stype t (A.pos_of p.pl_rhs)
          (Printf.sprintf "the types of the recursive uses of `%s` do not match (a recursive function that takes a sum type value needs a type annotation)" p.pl_name))
      results;
    let deferred = solve !pending (fun t -> List.exists (fun v -> v.level > 0) (free_vars t)) None in
    List.iter (fun (_, _, t, _) -> generalize t 0) results;
    List.iter
      (fun (g, ct) ->
        if List.exists (fun v -> v.level <> generic) (free_vars ct) then
          type_err (List.hd group).pl_pos
            (Msg.p "E0468" "`%s`: the type `%s` is ambiguous, so no implementation can be selected" g.gname (show_type ct)))
      deferred;
    let k = List.length deferred in
    List.iter
      (fun (p, e, t, code) ->
        List.iter (fun ph -> ph.hole.target <- Some (self_code p.pl_slot k ph.hops)) e.refs;
        !codes.(p.pl_slot) <- Some (wrap_body ~slot:p.pl_slot k code);
        let g = { name = full_name p.pl_ns.npath p.pl_name; slot = p.pl_slot; gsch = { sty = t; cons = deferred }; is_lambda = is_lam p.pl_rhs } in
        p.pl_def <- Some g;
        Hashtbl.replace p.pl_ns.ndefs p.pl_name (GDef g))
      results;
    end_def ()
  in
  (* ---- stage C: checking including instance selection. Repeat until the dictionary arguments stop changing ---- *)
  let signature () =
    List.map (fun p -> match p.pl_def with Some g -> cons_text g.gsch | None -> "") plains
    @ List.map (fun p -> match p.po_def with Some g -> cons_text g.gsch | None -> "") polys
    @ List.map (fun i -> cons_text i.ischeme) !user_insts
  in
  let rec iterate k prev =
    List.iter process_plains plain_sccs;
    List.iter
      (fun p ->
        cur_ns := Some p.po_ns;
        let g =
          infer_poly ~poly_rec:true p.po_name (full_name p.po_ns.npath p.po_name) p.po_ann p.po_rhs p.po_slot (fun e ->
              Hashtbl.replace p.po_ns.ndefs p.po_name e)
        in
        p.po_def <- Some g)
      polys;
    List.iter
      (fun i ->
        cur_ns := Some i.ii_ns;
        infer_instance i.ii_inst i.ii_rhs (Printf.sprintf "the type of the implementation of `%s` does not match" i.ii_name))
      insts;
    set_level 1;
    List.iter finalize_instance (List.rev !user_insts);
    set_level 0;
    let sg = signature () in
    if sg <> prev && k < 30 then iterate (k + 1) sg
  in
  iterate 0 [];
  (* ---- records: collecting tests, check output, printing values ---- *)
  user_defs := [];
  report := [];
  (* ns_items are in the same order as ns_list *)
  List.iter2
    (fun (ns, items) (_, x) ->
      List.iter
        (fun (n, _, _) -> if is_type_name n then report := (full_name ns.npath n, ("Type")) :: !report)
        (List.filter (fun (n, _, _) -> is_type_name n) (binds x));
      List.iter
        (function
          | IPlain { pl_def = Some g; pl_gen = gen; _ } | IPoly { po_def = Some g; po_gen = gen; _ } ->
              user_defs := (g.name, g.slot, g.gsch, gen) :: !user_defs;
              if g.gsch.cons = [] then printable := g :: !printable;
              report := (g.name, scheme_text g.gsch) :: !report
          | IInst i -> report := (i.ii_inst.igroup.gname, scheme_text i.ii_inst.ischeme ^ ("   ;; implementation")) :: !report
          | IDecl g -> report := (g.gname, scheme_text g.gscheme ^ ("   ;; declaration")) :: !report
          | _ -> ())
        items)
    ns_items ns_list;
  (* remove duplicate warnings *)
  warnings := List.sort_uniq compare !warnings;
  (* ---- entry point main.main ---- *)
  let main =
    let parts = String.split_on_char '.' entry in
    let rec go ns = function
      | [ x ] -> (match Hashtbl.find_opt ns.ndefs x with Some (GDef g) -> Some g | _ -> None)
      | x :: r -> (match Hashtbl.find_opt ns.nchildren x with Some ns -> go ns r | None -> None)
      | [] -> None
    in
    go !root parts
  in
  let main_ty, main_code, show_code =
    match main with
    | None ->
        if need_main then
          raise
            (Error
               ( Type_err,
                 (if entry = "main.main" then (Msg.p "E0457" "the entry point `main.main` (`main` in the namespace `main`) is missing")
                  else Msg.p "E0458" "the entry point `%s` is missing" entry),
                 None ));
        (None, None, None)
    | Some g ->
        if g.gsch.cons <> [] then
          raise
            (Error
               ( Type_err,
                 Msg.p "E0459" "type variables remain in the entry point `%s`, so implementations cannot be selected (required: %s)" entry (cons_text g.gsch),
                 None ));
        let t, _, _ = instantiate 0 g.gsch in
        (* if there is a show instance, print in that format *)
        let show_code =
          let saved = !warnings in
          try
            begin_def ();
            cur_ns := Some !root;
            let pos = { src = Errors.make_source "<main>" ""; off = 0 } in
            let _, code = infer (A.App (A.Var ("#prelude.show", pos), [ A.Var ("#root." ^ entry, pos) ], pos)) in
            resolve_apps ();
            ignore (solve !pending (fun _ -> false) None);
            end_def ();
            Some (R.Enter code)
          with Error _ -> end_def (); warnings := saved; None
        in
        (Some t, Some (R.Global g.slot), show_code)
  in
  cur_ns := None;
  let codes = Array.init !ncodes (fun k -> match !codes.(k) with Some c -> c | None -> R.Enter (R.lit (R.VInt Z.zero))) in
  { main_ty; main_code; show_code; all_codes = codes }
