(* Type checking and translation to the intermediate representation

   - Hindley-Milner type inference (generalization by levels)
   - Sum types are named types, unfolded one level when unified with a function type (types.ml)
   - Type-directed instance selection: an annotation plus its specialized definitions form a "group";
     each occurrence of a name is recorded as a hole (ph) and resolved at the end of the definition.
     Those left with type variables become dictionary arguments of the top-level definition (dictionary passing). *)
open Types
open Errors
module A = Core
module R = Runtime

let d_num = { dname = "Num"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_float = { dname = "Float"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_text = { dname = "Text"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_type = { dname = "Type"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_array = { dname = "Array"; arity = 1; is_sum = false; ctors = []; cnames = []; dns = None }
(* Eff row a (A43): a computation; Io is an effect (d_io_eff), and the type Io a is an alias of Eff {Io} a *)
let d_eff = { dname = "Eff"; arity = 2; is_sum = false; ctors = []; cnames = []; dns = None }
let d_io_eff = { dname = "Io"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let effect_decls : decl list ref = ref [ d_io_eff ]
let is_effect d = List.memq d !effect_decls
let io_row () = TExt (TCon (d_io_eff, []), TEmpty)
let is_eff_type t = match prune t with TCon (d, _) -> d == d_eff | _ -> false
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
  iderived : bool; (* instance made by #derive (uses = and inspect as whole groups in its body) *)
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
  mutable packing : (string * ty) option; (* the (has ...) type and the type of the value packed here (A61) *)
}

type frame =
  | FDicts
  | FLam of ty list
  | FSLam of ty list (* a \ inserted by sugar expansion *)
  | FBind of bind_frame
  | FGroup of bind_frame array (* a { } block: bindings that see each other *)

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
let scope_len = ref 0 (* List.length !scope, kept so that depth () is O(1) (C5) *)
let push_frame f = scope := f :: !scope; incr scope_len
let pop_frame () = match !scope with _ :: rest -> scope := rest; decr scope_len | [] -> ()

(* C5: how many frames of scope bind each name, so that a name no local binds (a global such as `Io.println`) is not
   looked up through every frame. Kept by push_bind_frame and pop_bind_frame *)
let local_count : (string, int) Hashtbl.t = Hashtbl.create 64
let frame_names = function FBind b -> [ b.bname ] | FGroup frs -> Array.to_list (Array.map (fun b -> b.bname) frs) | _ -> []
let push_bind_frame f =
  List.iter (fun n -> Hashtbl.replace local_count n (1 + Option.value (Hashtbl.find_opt local_count n) ~default:0)) (frame_names f);
  push_frame f
let pop_bind_frame () =
  match !scope with
  | f :: rest ->
      List.iter
        (fun n -> match Hashtbl.find_opt local_count n with Some c when c > 1 -> Hashtbl.replace local_count n (c - 1) | _ -> Hashtbl.remove local_count n)
        (frame_names f);
      scope := rest; decr scope_len
  | [] -> ()
let reset_scope l = scope := l; scope_len := List.length l; Hashtbl.reset local_count; List.iter (fun f -> List.iter (fun n -> Hashtbl.replace local_count n (1 + Option.value (Hashtbl.find_opt local_count n) ~default:0)) (frame_names f)) l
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
  SMap.add "Io" (Alias (1, TCon (d_eff, [ io_row (); TParam 0 ])))
    (List.fold_left (fun m d -> SMap.add d.dname (D d) m) SMap.empty [ d_num; d_float; d_text; d_bytes; d_type; d_array; d_eff; d_regex; d_seed; d_map; d_set ])

let tenv = ref base_tenv
let codes : R.code option array ref = ref [||]
let ncodes = ref 0

(* names of the global slots, for RANA_DUMP_IR (Driver) *)
let slot_names : (int, string) Hashtbl.t = Hashtbl.create 256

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
  (match (r, pos) with
  | Some (f, _, q), Some p ->
      warn_deprecated p cur f name;
      let last = match String.rindex_opt name '.' with Some k -> String.sub name (k + 1) (String.length name - k - 1) | None -> name in
      (* a private name (starting with _) from outside its namespace (A25, A37) *)
      if q && last <> "" && last.[0] = '_' && not (is_prefix f.npath cur.npath) then
        type_err p
          (Msg.p "E0445" "`%s` is a private name (it starts with `_`) and cannot be referenced from outside the namespace `%s`"
             (if has_prefix root_prefix name then drop_prefix root_prefix name else name)
             (String.concat "." f.npath))
  | _ -> ());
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
  level := 0; reset_scope []; pending := []; Hashtbl.reset globals; tenv := base_tenv;
  root := new_ns [] None; cur_ns := None; local_types := SMap.empty;
  codes := [||]; ncodes := 0; Hashtbl.reset slot_names; printable := []; report := []; in_prelude := true; clear_trail ();
  warnings := []; Hashtbl.reset deprecated; prelude_globals := None; prelude_tenv := None; user_defs := []

let set_level l = level := l; unfold_level := l
let depth () = !scope_len - 1 (* distance to the dictionary frame (the outermost) *)

let is_type_name n =
  let upper c = c >= 'A' && c <= 'Z' in
  let upper_at k = k < String.length n && (upper n.[k] || (n.[k] = '_' && k + 1 < String.length n && upper n.[k + 1])) in
  n = "->" || upper_at 0
  || (String.contains n '.' && (let k = String.rindex n '.' in upper_at (k + 1)))

let is_annotation _name rhs = A.is_ann rhs

(* type variables of a declaration that are holes (_a, _m) *)
let is_hole_var (v : tvar) = match v.hint with Some h -> String.length h > 1 && h.[0] = '_' | None -> false
let hole_name (v : tvar) = Option.value v.hint ~default:"_a"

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

(* the edit distance of two strings (insertions, deletions, substitutions, and swaps of neighbours) *)
let edit_distance a b =
  let la = String.length a and lb = String.length b in
  let d = Array.make_matrix (la + 1) (lb + 1) 0 in
  for i = 0 to la do d.(i).(0) <- i done;
  for j = 0 to lb do d.(0).(j) <- j done;
  for i = 1 to la do
    for j = 1 to lb do
      let c = if a.[i - 1] = b.[j - 1] then 0 else 1 in
      d.(i).(j) <- min (min (d.(i - 1).(j) + 1) (d.(i).(j - 1) + 1)) (d.(i - 1).(j - 1) + c);
      if i > 1 && j > 1 && a.[i - 1] = b.[j - 2] && a.[i - 2] = b.[j - 1] then d.(i).(j) <- min d.(i).(j) (d.(i - 2).(j - 2) + 1)
    done
  done;
  d.(la).(lb)

(* a defined name close to the undefined name n (for E0553): names of the prelude, the built-ins and the program,
   with their namespaces, and the names of the current namespace and its parents without them *)
let similar_name n =
  let cands = Hashtbl.create 256 in
  let add c = if c <> "" && c.[0] <> '#' && not (String.contains c '#') && c <> n then Hashtbl.replace cands c () in
  Hashtbl.iter (fun k _ -> add k) globals;
  List.iter (fun (k, _) -> add k) (Prims.table @ !Prims.extra);
  let rec walk (ns : nsenv) =
    Hashtbl.iter (fun k _ -> if k <> "" && k.[0] <> '_' then add (String.concat "." (ns.npath @ [ k ]))) ns.ndefs;
    Hashtbl.iter (fun _ c -> walk c) ns.nchildren
  in
  walk !root;
  let rec up = function Some (ns : nsenv) -> Hashtbl.iter (fun k _ -> add k) ns.ndefs; up ns.nparent | None -> () in
  up !cur_ns;
  let last = match String.rindex_opt n '.' with Some k -> String.sub n (k + 1) (String.length n - k - 1) | None -> n in
  let limit = if String.length last <= 4 then 1 else 2 in
  let word c = c <> "" && match c.[0] with 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false in
  let ns_of c = match String.rindex_opt c '.' with Some k -> String.sub c 0 k | None -> "" in
  (* a dotted name whose namespace exists is compared only with the names of that namespace *)
  let same_ns = Hashtbl.fold (fun c () acc -> acc || (ns_of n <> "" && ns_of c = ns_of n)) cands false in
  let starts c = String.length c > String.length n && String.sub c 0 (String.length n) = n in
  if String.length n < 3 || not (word n) then None
  else
  Hashtbl.fold
    (fun c () best ->
      if abs (String.length c - String.length n) > limit || (not (word c)) || hidden_initial c || (same_ns && ns_of c <> ns_of n) then best
      else
        let d = edit_distance n c in
        (* among equally close names, one that only adds to what was written (`eq` -> `eq?`) comes first *)
        let key = (d, not (starts c), c) in
        if d > limit then best else match best with Some (bk, _) when bk <= key -> best | _ -> Some (key, c))
    cands None
  |> Option.map snd

(* what to write instead of words from other languages that are not names in Rana (for E0546) *)
(* names removed or renamed in 0.10 (A59) and 0.11 (A68), and what to write instead (E0562) *)
let removed_name n =
  let use x = Some (Printf.sprintf "use `%s`" x) in
  let ops = [ ("add", "+"); ("sub", "-"); ("mul", "*"); ("div", "/"); ("mod", "mod"); ("pow", "^"); ("neg", "~");
              ("eq?", "="); ("lt?", "<"); ("gt?", ">"); ("le?", "<="); ("ge?", ">=") ] in
  let ns, base = match String.rindex_opt n '.' with Some i -> (String.sub n 0 i, String.sub n (i + 1) (String.length n - i - 1)) | None -> ("", n) in
  match n with
  | "List.filter" | "Array.filter" | "Set.filter" -> use "filter"
  | "Map.filter" -> Some "use `filter`, which keeps the pairs whose values satisfy the predicate, or `Map.filter-with-key`"
  | "List.length" | "Array.length" | "Text.length" | "Set.size" | "Map.size" | "Bytes.length" -> use "length"
  | "Array.to-list" | "Set.to-list" -> use "to-list"
  | "Map.values" -> Some "use `to-list`, which gives the values in the order of the keys"
  | "Text.chars" -> use "Text.graphemes"
  | "List.concat-map" -> Some "use `then`, or `flatten (map f xs)`"
  | "Array.concat-map" -> Some "use `flatten (map f xs)`"
  | "List.concat" | "Array.concat" | "Maybe.flatten" | "Result.flatten" -> use "flatten"
  | "List.append" | "Array.append" | "Text.concat" | "Bytes.concat" -> use "cat"
  | "List.empty?" | "Array.empty?" | "Text.empty?" -> use "empty?"
  | "List.reverse" | "Array.reverse" | "Text.reverse" -> use "reverse"
  | "List.of" -> Some "a list is already a list: use it as it is"
  | "Maybe.get-or" | "Result.get-or" -> use "get-or"
  | "Io.all" -> use "collect"
  | "Io.seed" -> Some "random numbers are the effect `Random`: use `Random.with-io` or `Random.with-seed`"
  | "Num.to-text" | "Float.to-text" -> use "display"
  | "inf" -> use "Float.inf"
  | "-inf" -> use "~ Float.inf"
  | "nan" -> use "Float.nan"
  | "List.has?" | "Array.has?" | "Set.has?" -> use (ns ^ ".contains?")
  | "Map.has?" -> use "Map.contains-key?"
  | "List.map-index" | "Array.map-index" -> use (ns ^ ".map-with-index")
  | "Map.to-list" -> use "Map.to-pairs"
  | "Pair.fst" -> use "Pair.first"
  | "Pair.snd" -> use "Pair.second"
  | "Bytes.to-list" -> use "Bytes.to-nums"
  | _ when (ns = "Num" || ns = "Float") && List.mem_assoc base ops -> use (List.assoc base ops)
  (* the comparisons, also by their names before 0.16 (`Num.eq`) *)
  | _ when (ns = "Num" || ns = "Float" || ns = "Text") && List.mem base [ "eq?"; "lt?"; "gt?"; "le?"; "ge?"; "eq"; "lt"; "gt"; "le"; "ge" ] ->
      use (List.assoc (if base.[String.length base - 1] = '?' then base else base ^ "?") ops)
  | _ -> None

let foreign_hint = function
  | "let" | "var" | "val" | "const" -> Some "to bind a name, use a block: `{ x: 1, + x x, }`"
  | "fn" | "fun" | "func" | "function" | "lambda" | "def" -> Some "write a function as `\\x. body`"
  | "return" -> Some "the value of a function is its body; there is no `return`"
  | "then" | "else" -> Some "to choose between two values, write `case condition | True -> a | False -> b`"
  | "true" | "false" -> Some "the values of Bool are `True` and `False`"
  | "null" | "nil" | "none" | "undefined" -> Some "an optional value is a `Maybe`: `Some x` or `None`"
  | "print" | "println" | "puts" | "printf" -> Some "print with `Io.print`, in an entry of type `Eff {Io} a`"
  | _ -> None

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

let new_slot ?name () =
  Option.iter (fun n -> Hashtbl.replace slot_names !ncodes n) name;
  if !ncodes >= Array.length !codes then codes := Array.append !codes (Array.make (max 16 !ncodes) None);
  incr ncodes;
  !ncodes - 1

let new_ph ?(depth_ = 0) group t pos hops =
  { hole = { R.target = None }; pgroup = group; pty = t; hops; ppos = pos; depth = depth_; is_self = false; packing = None }

let add_ph group t pos =
  let p = new_ph (Some group) t pos (depth ()) in
  pending := p :: !pending;
  p

let begin_def () =
  reset_scope [ FDicts ]; set_level 1; pending := []; pending_apps_reset ();
  def_vm := { vlevel = 1; vars = []; order = [] }
let end_def () = clear_trail (); reset_scope []; set_level 0; pending := []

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

(* A43-7: a computation with fewer effects can be used where more are allowed. When a name is used, the closed rows of
   Eff types at its positive positions (results) get a fresh tail *)
let open_rows t =
  let rec go pos t =
    match prune t with
    | TFun (a, b) -> TFun (go (not pos) a, go pos b)
    | TCon (d, [ row; a ]) when d == d_eff -> TCon (d, [ (if pos then open_row row else row); go pos a ])
    | t -> t
  and open_row r = match prune r with TExt (l, rest) -> TExt (l, open_row rest) | TEmpty -> new_var ~hint:"r" !level | t -> t in
  go true t

(* the inverse of open_rows at generalization: a row tail that occurs once, where open_rows opens it, is closed,
   so inferred types read `Eff {Io (Fail Error)} Num` (A43-6). Uses reopen it *)
let close_rows (ts : ty list) =
  let count = Hashtbl.create 16 in
  (* C4: a node reached a second time (shared) makes every variable under it occur more than once; each node is
     visited at most twice *)
  let seen = PH.create 16 and many_seen = PH.create 16 in
  let rec many t =
    match prune t with
    | TVar v -> Hashtbl.replace count v.vid 2
    | t when composite t && PH.mem many_seen t -> ()
    | t -> (
        if composite t then PH.add many_seen t ();
        match t with TCon (_, args) -> List.iter many args | TFun (a, b) | TApp (a, b) | TExt (a, b) -> many a; many b | _ -> ())
  in
  let rec cnt t =
    match prune t with
    | TVar v -> Hashtbl.replace count v.vid (1 + Option.value (Hashtbl.find_opt count v.vid) ~default:0)
    | t when composite t && PH.mem seen t -> many t
    | t -> (
        if composite t then PH.add seen t ();
        match t with
        | TCon (_, args) -> List.iter cnt args
        | TFun (a, b) | TApp (a, b) | TExt (a, b) -> cnt a; cnt b
        | _ -> ())
  in
  List.iter cnt ts;
  let rec go pos t =
    match prune t with
    | TFun (a, b) -> go (not pos) a; go pos b
    | TCon (d, [ row; a ]) when d == d_eff ->
        (if pos then
           let rec tail r = match prune r with TExt (_, rest) -> tail rest | t -> t in
           match tail row with
           | TVar v when v.level > 0 && v.level <> generic && Hashtbl.find_opt count v.vid = Some 1 -> v.link <- Some TEmpty
           | _ -> ());
        go pos a
    | _ -> ()
  in
  List.iter (go true) ts

let replace_rigids pairs t =
  copy_type (function TRigid r -> (match List.assq_opt r pairs with Some v -> Some (TVar v) | None -> None) | _ -> None) t

(* ---- type expressions ---- *)
let vm_get vm name =
  if name = "_" then (let v = new_var vm.vlevel in vm.order <- v :: vm.order; v)
  else
    match List.assoc_opt name vm.vars with
    | Some v -> v
    | None ->
        let v = new_var ~hint:name vm.vlevel in
        vm.vars <- (name, v) :: vm.vars;
        vm.order <- v :: vm.order;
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

(* edit distance, for "did you mean" hints *)
let distance a b =
  let la = String.length a and lb = String.length b in
  let d = Array.make_matrix (la + 1) (lb + 1) 0 in
  for i = 0 to la do d.(i).(0) <- i done;
  for j = 0 to lb do d.(0).(j) <- j done;
  for i = 1 to la do
    for j = 1 to lb do
      let c = if a.[i - 1] = b.[j - 1] then 0 else 1 in
      d.(i).(j) <- min (min (d.(i - 1).(j) + 1) (d.(i).(j - 1) + 1)) (d.(i - 1).(j - 1) + c)
    done
  done;
  d.(la).(lb)

(* type names visible from the current namespace (for hints) *)
let visible_type_names () =
  let acc = ref (List.map fst (SMap.bindings (match !prelude_tenv with Some t -> t | None -> !tenv))) in
  let rec walk (ns : nsenv) =
    Hashtbl.iter (fun n _ -> acc := n :: !acc) ns.ntypes;
    match ns.nparent with Some p -> walk p | None -> ()
  in
  (match !cur_ns with Some ns -> walk ns | None -> ());
  List.filter (fun n -> n <> "" && n.[0] <> '#') !acc

let closest_type name =
  let short = match String.rindex_opt name '.' with Some k -> String.sub name (k + 1) (String.length name - k - 1) | None -> name in
  let best =
    List.fold_left
      (fun acc n -> let d = distance (String.lowercase_ascii short) (String.lowercase_ascii n) in match acc with Some (_, bd) when bd <= d -> acc | _ -> Some (n, d))
      None (visible_type_names ())
  in
  match best with Some (n, d) when d <= max 1 (String.length short / 3) && n <> short -> Printf.sprintf " (did you mean `%s`?)" n | _ -> ""

let type_app ?(partial = false) name args pos =
  match resolve_type name pos with
  | None ->
      let shown = if has_prefix root_prefix name then drop_prefix root_prefix name else name in
      type_err pos (Msg.p "E0406" "the type `%s` is not defined%s" shown (closest_type name))
  | Some (D d) ->
      let n = List.length args in
      if is_effect d then
        type_err pos (Msg.p "E0532" "`%s` is an effect, not a type (write it in the effect row of `Eff`, like `Eff {%s} a`)" d.dname d.dname);
      if d.arity <> n && not (partial && n < d.arity) then
        type_err pos (Msg.p "E0407" "the type `%s` takes %d arguments (%d given)" d.dname d.arity n);
      (if d == d_eff then
         match args with
         | r :: _ -> (match prune r with TExt _ | TEmpty | TVar _ | TRigid _ -> () | _ -> type_err pos (Msg.p "E0533" "the first argument of `Eff` is an effect row, like `{Io}` or `{(Fail e) ..r}`"))
         | [] -> ());
      TCon (d, args)
  | Some (Alias (n, tmpl)) ->
      if n <> List.length args then
        type_err pos (Msg.p "E0407" "the type `%s` takes %d arguments (%d given)" name n (List.length args));
      subst_params tmpl args

(* partial: the outermost type may lack arguments (the type after `@` for a hole like _m) *)
let gen_vars_of t =
  let seen = ref [] in
  let rec go t =
    match prune t with
    | TVar v when v.level = generic -> if not (List.memq v !seen) then seen := v :: !seen
    | TFun (a, b) -> go a; go b
    | TCon (_, args) -> List.iter go args
    | TApp (f, x) -> go f; go x
    | _ -> ()
  in
  go t;
  List.rev !seen

(* ---- (has name...) (A61) ----
   A type `(has n1 n2 ...)` is a type constant (a decl of arity 0) per set of names; the same set is the same type.
   A value of it is an array: the value itself, then the implementation of each name for its type (in the order of the
   groups below). For each name, an implementation for the type calls the implementation in the array *)
let has_info : (decl * group list) list ref = ref []

(* implementations added to groups by (has ...) types; removed when a new program is checked *)
let has_added : (group * instance) list ref = ref []

let is_has_decl d = List.exists (fun (d', _) -> d' == d) !has_info
let has_groups d = List.assq d !has_info

(* whether a (has ...) type occurs in t *)
let has_inside t =
  !has_info <> []
  &&
  let seen = PH.create 16 in
  let rec go t =
    match prune t with
    | TCon (d, []) -> is_has_decl d
    | t when composite t && PH.mem seen t -> false
    | t -> (
        if composite t then PH.add seen t ();
        match t with
        | TFun (a, b) | TApp (a, b) | TExt (a, b) -> go a || go b
        | TCon (_, args) -> List.exists go args
        | _ -> false)
  in
  go t

let reset_has () =
  List.iter (fun (g, i) -> g.insts <- List.filter (fun j -> j != i) g.insts) !has_added;
  has_added := [];
  has_info := []

(* the argument position k (of n) where the hole of g's declaration is the whole argument, when the hole occurs exactly
   there and nowhere else (not in the result). Only such names can be listed in (has ...) *)
let has_position (g : group) =
  match List.filter is_hole_var (gen_vars_of g.gscheme.sty) with
  | [ h ] ->
      let rec params t = match prune t with TFun (a, b) -> let ps, r = params b in (a :: ps, r) | r -> ([], r) in
      let ps, r = params g.gscheme.sty in
      let occurs t = List.memq h (free_vars t) in
      let direct = List.filter_map (fun (i, p) -> match prune p with TVar v when v == h -> Some i | _ -> None) (List.mapi (fun i p -> (i, p)) ps) in
      (match direct with
      | [ k ] when (not (occurs r)) && List.for_all (fun (i, p) -> i = k || not (occurs p)) (List.mapi (fun i p -> (i, p)) ps) -> Some (h, k, List.length ps)
      | _ -> None)
  | _ -> None

let has_pack_prim n = R.VPrim ({ R.pname = "#has-pack"; parity = n; pstrict = []; pfn = (fun ts -> R.VArray (Array.of_list ts)) }, [])

let has_get_prim i =
  R.VPrim
    ( { R.pname = "#has-get"; parity = 1; pstrict = [ 0 ];
        pfn = (function [ t ] -> (match R.force t with R.VArray a -> R.VTail a.(i) | _ -> Errors.internal "(has ...) value") | _ -> Errors.internal "(has ...) value") },
      [] )

(* a value of (has A) made from a value of (has B) where A's names are among B's: positions of A's names in B's array *)
let has_narrow_prim idx =
  R.VPrim
    ( { R.pname = "#has-narrow"; parity = 1; pstrict = [ 0 ];
        pfn = (function [ t ] -> (match R.force t with R.VArray a -> R.VArray (Array.of_list (a.(0) :: List.map (fun j -> a.(j)) idx)) | _ -> Errors.internal "(has ...) value") | _ -> Errors.internal "(has ...) value") },
      [] )

let has_type (named : (group * string * pos) list) pos =
  let gs = List.sort_uniq (fun (a : group) b -> compare a.gname b.gname) (List.map (fun (g, _, _) -> g) named) in
  ignore pos;
  match List.find_opt (fun (_, gs') -> List.length gs' = List.length gs && List.for_all2 ( == ) gs gs') !has_info with
  | Some (d, _) -> TCon (d, [])
  | None ->
      let d = { dname = "(has " ^ String.concat " " (List.map (fun (g : group) -> g.gname) gs) ^ ")"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None } in
      has_info := (d, gs) :: !has_info;
      let self = TCon (d, []) in
      List.iteri
        (fun i (g : group) ->
          match has_position g with
          | None -> ()
          | Some (h, k, n) ->
              let itype = copy_type (function TVar v when v == h -> Some self | _ -> None) g.gscheme.sty in
              let slot = new_slot ~name:(g.gname ^ " @" ^ d.dname) () in
              let args = List.init n (fun j -> if j = k then R.App (R.lit (has_get_prim 0), [ R.Ref (0, k) ]) else R.Ref (0, j)) in
              !codes.(slot) <- Some (R.Enter (R.Lam (n, R.App (R.App (R.lit (has_get_prim (i + 1)), [ R.Ref (0, k) ]), args))));
              let inst =
                { igroup = g; iderived = false; islot = slot; ischeme = { sty = itype; cons = [] }; skolems = []; gens = gen_vars_of itype;
                  ipending = []; ibody = R.lit (R.VInt Z.zero); state = `Done; self_refs = [] }
              in
              g.insts <- g.insts @ [ inst ];
              has_added := (g, inst) :: !has_added)
        gs;
      self

(* the names of (has ...): each must have per-type implementations, with the hole once as an argument and not in the result *)
let has_names (items : A.expr list) =
  let seen = Hashtbl.create 4 in
  List.map
    (fun it ->
      let n, np = match it with A.Var (n, np) -> (n, np) | e -> type_err (A.pos_of e) (Msg.p "E0555" "write names after `has`, such as `(has inspect display)`") in
      let shown = if has_prefix root_prefix n then drop_prefix root_prefix n else if has_prefix prelude_prefix n then drop_prefix prelude_prefix n else n in
      let g =
        match (if !cur_ns = None then Hashtbl.find_opt globals n else resolve_value n) with
        | Some (GGroup g) -> (match g.gparent with Some p -> p | None -> g)
        | _ -> type_err np (Msg.p "E0556" "`(has %s)`: `%s` is not a name with per-type implementations" shown shown)
      in
      if Hashtbl.mem seen g.gname then type_err np (Msg.p "E0557" "`%s` is written twice in `(has ...)`" shown);
      Hashtbl.add seen g.gname ();
      if List.compare_length_with (List.filter is_hole_var (gen_vars_of g.gscheme.sty)) 1 > 0 then
        type_err np (Msg.p "E0567" "`%s` cannot be listed in `(has ...)`: its declaration `%s` has two or more kinds of holes (A58)" shown (show_type g.gscheme.sty));
      if has_position g = None then
        type_err np
          (Msg.p "E0558" "`%s` cannot be listed in `(has ...)`: the hole of its declaration `%s` must be one whole argument, and must not be in the result or another argument"
             shown (show_type g.gscheme.sty));
      (g, shown, np))
    items

let rec conv_type ?nparams ?(partial = false) (vm : varmap option) e =
  match e with
  | A.App (A.Var ("#ann", _), [ t ], _) -> conv_type ?nparams ~partial vm t
  | A.Var (name, pos) -> (
      match pct_index name with
      | Some k -> (
          match nparams with
          | None -> type_err pos (Msg.p "E0430" "a type parameter cannot be used here")
          | Some n ->
              if k < 1 || k > n then type_err pos (Msg.p "E0409" "there is no argument for `%s`" name);
              TParam (k - 1))
      | None ->
          if name = "Sum" || name = "Fields" then type_err pos (Msg.p "E0438" "`%s` is not a type that can be written" name);
          if name = "->" then type_err pos (Msg.p "E0411" "`->` needs an argument type and a return type");
          if is_type_name name then type_app ~partial name [] pos
          else (
            match vm with
            | None -> type_err pos (Msg.p "E0412" "the type variable `%s` cannot be used here" name)
            | Some vm -> vm_get vm name))
  | A.App (A.Var ("#has", _), items, pos) -> has_type (has_names items) pos
  | A.App (A.Var ("#row", _), items, pos) ->
      (* an effect row (A43): effects and the tail (Var "#closed" or a type variable) *)
      let rev = List.rev items in
      let tail = match List.hd rev with A.Var ("#closed", _) -> TEmpty | t -> conv_type ?nparams vm t in
      let labels =
        List.map
          (fun item ->
            let name, args, ip = match item with A.Var (n, p) -> (n, [], p) | A.App (A.Var (n, p), a, _) -> (n, a, p) | e -> type_err (A.pos_of e) (Msg.p "E0534" "write an effect name in an effect row") in
            let d =
              match resolve_type name ip with
              | Some (D d) when is_effect d -> d
              | Some (Alias _) when name = "Io" || name = "#prelude.Io" -> d_io_eff
              | Some _ -> type_err ip (Msg.p "E0535" "`%s` is a type, not an effect (an effect row holds effects such as `Io` and `Fail e`)" name)
              | None -> type_err ip (Msg.p "E0536" "the effect `%s` is not defined" name)
            in
            if List.length args <> d.arity then type_err ip (Msg.p "E0537" "the effect `%s` takes %d arguments (%d given)" name d.arity (List.length args));
            TCon (d, List.map (conv_type ?nparams vm) args))
          (List.rev (List.tl rev))
      in
      let rec dup = function
        | TCon (d, _) :: rest -> if List.exists (function TCon (d2, _) -> d2 == d | _ -> false) rest then Some d else dup rest
        | _ -> None
      in
      (match dup labels with Some d -> type_err pos (Msg.p "E0538" "the effect `%s` appears twice in an effect row" d.dname) | None -> ());
      List.fold_right (fun l acc -> TExt (l, acc)) labels tail
  | A.App (A.Var (name, _), args, pos) when name = "->" ->
      if List.length args < 2 then type_err pos (Msg.p "E0411" "`->` needs an argument type and a return type");
      let ts = List.map (conv_type ?nparams vm) args in
      let rev = List.rev ts in
      fun_chain (List.rev (List.tl rev)) (List.hd rev)
  | A.App (A.Var (name, _), _, pos) when name = "Sum" || name = "Fields" ->
      type_err pos (Msg.p "E0438" "`%s` is not a type that can be written" name)
  | A.App (A.Var (name, _), args, pos) when is_type_name name ->
      type_app ~partial name (List.map (conv_type ?nparams vm) args) pos
  | A.App (A.Var (name, vp), args, _) when pct_index name = None -> (
      (* a type variable applied to types: _m a (A18-2) *)
      match vm with
      | None -> type_err vp (Msg.p "E0412" "the type variable `%s` cannot be used here" name)
      | Some vm' -> List.fold_left (fun f a -> TApp (f, conv_type ?nparams vm a)) (vm_get vm' name) args)
  | e -> type_err (A.pos_of e) (Msg.p "E0413" "invalid type expression")

let () = conv_type_ref := fun n body -> conv_type ~nparams:n None body

(* ---- #extern (reference "Extensions") ---- *)
let extern_cache : (int, ty * R.code) Hashtbl.t = Hashtbl.create 4
let reset_externs () = Coll.init (); Hashtbl.reset extern_cache; Hashtbl.reset Extern.modules

(* turn a passable type (Num, Bytes, Float, Text, types defined with #sum) into a passing-format type *)
let xty_of pos t =
  let seen = ref [] in
  let rec go depth t =
    if depth > 200 then type_err pos (Msg.p "E0431" "`extern`: the type is nested too deeply");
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
          (Msg.p "E0432" "`extern`: only Num, Bytes, Float, Text and types defined with `type` can be passed (`%s` cannot)" (show_type t))
  in
  go 0 t

let infer_extern k pos =
  match Hashtbl.find_opt extern_cache k with
  | Some r -> r
  | None ->
      let ty_e, file, fname, full, epos = List.assoc k !Desugar.externs in
      let vm = { vlevel = 1; vars = []; order = [] } in
      let t = conv_type (Some vm) ty_e in
      if vm.order <> [] then type_err epos (Msg.p "E0433" "`extern`: the type must be concrete (no type variables)");
      let rec peel t = match prune t with TFun (a, b) -> let ps, r = peel b in (a :: ps, r) | r -> ([], r) in
      let params, ret = peel t in
      let io, ret =
        match prune ret with
        | TCon (d, [ row; r ]) when d == d_eff -> (
            match row_items row with
            | [ l ], tail when (match prune l with TCon (e, _) -> e == d_io_eff | _ -> false) && prune tail = TEmpty -> (true, r)
            | _ -> type_err epos (Msg.p "E0539" "`extern`: a function with effects is declared with the type `Eff {Io} a`"))
        | r -> (false, r)
      in
      (* the only non-function type is Io a (called with empty bytes as the argument when run) *)
      if params = [] && not io then type_err epos (Msg.p "E0434" "`extern`: the type must be a function type or a non-function `Io a`");
      let xs = List.map (xty_of epos) params and xr = xty_of epos ret in
      let path = if Filename.is_relative file then Filename.concat !Extern.base_dir file else file in
      let m = match Extern.load_module ~shown:file path with Ok m -> m | Error (e : Msg.t) -> type_err epos { e with text = "`extern`: " ^ e.text } in
      (match List.filter (fun (mn, _) -> mn <> "wasi_snapshot_preview1") (Wasm.imports m) with
      | (mn, n) :: _ ->
          type_err epos (Msg.p "E0435" "`extern`: the module `%s` imports `%s.%s`, which cannot be provided (only WASI 0.1 imports are provided)" file mn n)
      | [] -> ());
      if Wasm.imports m <> [] && not io then
        type_err epos
          (Msg.p "E0436" "`extern`: the module `%s` has imports, so `%s` must be declared with an Io return type" file full);
      List.iter
        (fun f -> if not (List.mem f (Wasm.exports m)) then type_err epos (Msg.p "E0437" "`extern`: the module `%s` does not export the function `%s`" file f))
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

(* warn for definitions hiding prelude and standard library names (0.26 A-4). Adding an instance to a name with instances (inspect etc.)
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

let define_effect name k pos =
  if List.mem name reserved_types then type_err pos (Msg.p "E0415" "`%s` is a core type of the language and cannot be defined" name);
  let d = { dname = name; arity = k; is_sum = false; ctors = []; cnames = []; dns = None } in
  effect_decls := d :: !effect_decls;
  match !cur_ns with Some ns -> Hashtbl.replace ns.ntypes name (TDone (D d)) | None -> tenv := SMap.add name (D d) !tenv

let prim_type name sig_ =
  let src = make_source (Printf.sprintf "<builtin %s>" name) sig_ in
  (* type names in built-in types refer to the initial environment's types, unaffected by user type definitions *)
  let saved_ns = !cur_ns and saved_local = !local_types in
  cur_ns := None;
  local_types := SMap.empty;
  let sch = (try annotation_scheme (Desugar.lower_ty [] [] (Syntax.parse_type_text src)) with e -> cur_ns := saved_ns; local_types := saved_local; raise e) in
  cur_ns := saved_ns;
  local_types := saved_local;
  let t, _, _ = instantiate !level sch in
  t

(* ---- inference ---- *)
(* application. If the head's type is unknown, defer deciding between case analysis and a function call (reference "Value representation") *)
type app = {
  mutable head : ty;
  mutable args : (ty * pos) list;
  result : ty;
  alevel : int;
  apos : pos;
  internal : bool;
  fname : string option; (* the name at the head, for messages *)
  nargs : int; (* the number of arguments written *)
  arg_vars : (int * string) list; (* arguments that are names, by offset, for messages *)
}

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
      | TCon (d, targs) when d.is_sum && app.internal -> (
          (* case analysis: unfold the sum type one level. r is a fresh type variable per unfolding *)
          match unfold d targs app.alevel with TFun (p, r) -> step p r | _ -> assert false)
      | t -> (
          let taken = app.nargs - List.length app.args in
          match app.fname with
          | Some f when taken > 0 ->
              type_err pos
                (Msg.p "E0547" "`%s` takes %d argument%s, but %d are given (its value with %d is `%s`, not a function)" f taken
                   (if taken = 1 then "" else "s") app.nargs taken (show_type t))
          | _ -> (
              let is_op n = n <> "" && n <> "|>" && String.for_all (fun c -> String.contains "+-*/=<>!&|^%~" c) n in
              match List.assoc_opt pos.off app.arg_vars with
              | Some op when is_op op ->
                  type_err pos (Msg.p "E0550" "`%s` is written before its arguments: `%s a b`, not `a %s b`" op op op)
              | _ -> (
                  let get = match t with TCon (d, _) when d.dns = None -> (match d.dname with "List" | "Array" -> Some (d.dname ^ ".get i x") | "Map" -> Some "Map.get key m" | _ -> None) | _ -> None in
                  match get with
                  | Some g -> type_err pos (Msg.p "E0551" "a value of type `%s` is not a function (to get an element, write `%s`)" (show_type t) g)
                  | None -> type_err pos (Msg.p "E0420" "applying arguments to a value that is not a function (type `%s`)" (show_type t))))))

(* non-function values that refer to themselves (A1): checked once the types of a definition are known *)
let self_checks : (pos * string * A.expr) list ref = ref []

(* `<-` on a Result in do, decided at the end of the definition: result type, error, value, hole, code, position *)
let dobinds : (ty * ty * ty * R.hole * R.code * pos) list ref = ref []
let dobind_hook = ref (fun () -> ())

(* A61: places where a value meets a type written in an annotation with (has ...): the type of the value, the type of the
   place, the hole for the code, the code of the value, the position, the depth of frames there, and whether the value is
   the right side of `<-` (`#dobind`). Decided after the definition is inferred: a value is wrapped where a (has ...) type
   meets another type *)
let coercions : (ty * ty * R.hole * R.code * pos * int * bool) list ref = ref []
let coerce_sites_ref : (A.expr -> A.expr) ref = ref Fun.id
let coerce_hook = ref (fun () -> ())

let prelude_decl name =
  let tenv_ = match !prelude_tenv with Some t -> t | None -> !tenv in
  match SMap.find_opt name tenv_ with Some (D d) -> Some d | _ -> None
let check_self_refs_hook = ref (fun () -> ())

(* end of inferring a definition: an undecided head is a function type *)
let rec resolve_apps () =
  resolve_apps_loop ();
  if !dobinds <> [] then (!dobind_hook (); resolve_apps_loop ());
  if !coercions <> [] then (!coerce_hook (); resolve_apps_loop ());
  !check_self_refs_hook ()

and resolve_apps_loop () =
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

(* names referenced in an expression (not bound inside it) *)
let rec free_names bound e acc =
  match e with
  | A.Var (n, _) ->
      if List.mem n bound || n = "_" || n = "#coerce" || pct_index n <> None || has_prefix prelude_prefix n || has_prefix "#extern:" n then acc
      else n :: acc
  | A.App (f, args, _) -> List.fold_left (fun acc a -> free_names bound a acc) (free_names bound f acc) args
  | A.Lam (_, body, _) | A.SLam (_, body, _) -> free_names bound body acc
  | A.Bind (n, rhs, body, _) ->
      let bound = n :: bound in
      free_names bound body (free_names bound rhs acc)
  | A.LetRec (entries, body, _) ->
      let bound = List.map (fun (n, _, _, _) -> n) entries @ bound in
      List.fold_left (fun acc (_, _, _, rhs) -> free_names bound rhs acc) (free_names bound body acc) entries
  | A.At (e, _, _) -> free_names bound e acc
  | A.Sugar (_, items, _) -> List.fold_left (fun acc (x, field) -> match (x, field) with A.App (_, args, _), true -> List.fold_left (fun acc a -> free_names bound a acc) acc args | x, _ -> free_names bound x acc) acc items
  | A.Case (v, arms, _) ->
      List.fold_left
        (fun acc (a : A.arm) ->
          let vs = List.concat_map A.pat_var_names a.pats @ bound in
          let acc = match a.guard with Some g -> free_names vs g acc | None -> acc in
          free_names vs a.body acc)
        (free_names bound v acc) arms
  | A.Destr (pat, rhs, body, _) -> free_names (A.pat_var_names pat @ bound) body (free_names bound rhs acc)
  | _ -> acc

(* Tarjan's strongly connected components. Returned dependencies first *)
(* A35: a binding may refer to itself (or to a group referring to each other) only when its right side starts with `\`,
   or is a constructor application or a list literal (the reference is then inside the arguments). Judged by the written form *)
let self_ref_ok rhs =
  let ctor_name n =
    let n = if has_prefix prelude_prefix n then drop_prefix prelude_prefix n else if has_prefix root_prefix n then drop_prefix root_prefix n else n in
    let last = match String.rindex_opt n '.' with Some k -> String.sub n (k + 1) (String.length n - k - 1) | None -> n in
    last <> "" && ((last.[0] >= 'A' && last.[0] <= 'Z') || (String.length last > 1 && last.[0] = '_' && last.[1] >= 'A' && last.[1] <= 'Z'))
  in
  match rhs with
  | A.Lam _ | A.SLam _ -> true
  (* a name bound by destructuring is judged by the right side of the destructuring *)
  | A.App (A.Var (n, _), _, _) when ctor_name n || n = prelude_prefix ^ "#List.concat" -> true
  | _ -> List.exists (has_prefix "#d") (free_names [] rhs [])

let self_ref_error pos name =
  if String.length name > 0 && name.[0] = '#' then
    type_err pos
      (Msg.p "E0531" "the right side of this destructuring refers to the names it binds, directly or through other bindings (only a right side starting with `\\`, a constructor application or a list literal can refer to itself)")
  else
    type_err pos
      (Msg.p "E0530" "`%s` refers to itself, directly or through other bindings, but its right side does not start with `\\`, a constructor application or a list literal" name)

let check_self_refs () =
  List.iter (fun (pos, name, rhs) -> if not (self_ref_ok rhs) then self_ref_error pos name) (List.rev !self_checks);
  self_checks := []

let () = check_self_refs_hook := check_self_refs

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

let rec infer e =
  match e with
  | A.Var (name, pos) -> infer_var name pos
  | A.Num (A.NNum q, _) -> (TCon (d_num, []), R.lit (R.num_v q))
  | A.Num (A.NFloat f, _) -> (TCon (d_float, []), R.lit (R.VFloat f))
  | A.Str (s, _) -> (TCon (d_text, []), R.lit (R.VText s))
  | A.App (A.Var ("#dobind", _), [ x ], _) -> infer_dobind x
  | A.App (A.Var ("#coerce", _), [ x ], pos) ->
      let x, is_bind = match x with A.App (A.Var ("#dobind", _), [ y ], _) -> (y, true) | x -> (x, false) in
      let tx, cx = infer x in
      let u = new_var !level in
      let h = { R.target = None } in
      coercions := (tx, u, h, cx, pos, depth (), is_bind) :: !coercions;
      (u, R.Hole h)
  | A.App (f, args, _) ->
      (* reference "Rules of arithmetic": warn when a non-integer number literal is the exponent of ^ (the exponent is truncated) *)
      (match (f, args) with
      | A.Var ("^", fp), [ _; A.Num (A.NNum q, qp) ]
        when (not (Num.is_int q)) && (not (locally_bound "^"))
             && (match (resolve_value "^", prelude_value "^") with Some a, Some b -> a == b | _ -> false) ->
          ignore fp;
          warn qp (Msg.p "W0007" "the exponent %s of `^` is not an integer (it is truncated to %s; use `Math.pow` for approximate powers)" (Num.to_text q) (Z.to_string (Num.trunc q)))
      | _ -> ());
      let tf, cf = infer f in
      (* A61: an argument at a parameter whose written type has (has ...) is a place that wraps values *)
      let params =
        if !has_info = [] then []
        else
          let rec split t = match prune t with TFun (a, b) -> a :: split b | _ -> [] in
          split tf
      in
      let targs =
        List.mapi
          (fun i a ->
            let a = match List.nth_opt params i with Some pt when has_inside pt -> !coerce_sites_ref a | _ -> a in
            let ta, ca = infer a in
            ((ta, A.pos_of a), ca))
          args
      in
      let internal = match f with A.Var (n, _) -> n <> "" && (n.[0] = '#' || n.[0] = '%') && not (has_prefix prelude_prefix n) && not (has_prefix root_prefix n) | _ -> false in
      let fname = match f with A.Var (n, _) when not internal -> Some (if has_prefix root_prefix n then drop_prefix root_prefix n else if has_prefix prelude_prefix n then drop_prefix prelude_prefix n else n) | _ -> None in
      let app = { head = tf; args = List.map fst targs; result = new_var !level; alevel = !level; apos = A.pos_of f; internal; fname; nargs = List.length args;
                  arg_vars = List.filter_map (function A.Var (n, vp) -> Some (vp.off, n) | _ -> None) args } in
      (* a list literal [a b ...] is Cons a (Cons b ...) with the head at the element (Desugar.list_of) *)
      let list_literal =
        match (f, args, targs) with
        | A.Var (n, fp), [ x; _ ], [ ((tx, _), _); ((trest, _), _) ] when n = prelude_prefix ^ "Cons" && fp.off = (A.pos_of x).off -> Some (tx, trest)
        | _ -> None
      in
      (match try_app app with
      | true -> ()
      | false -> pending_apps := app :: !pending_apps
      | exception (Errors.Error (Errors.Type_err, { Msg.code = "E0403"; _ }, Some epos) as e) when list_literal <> None ->
          let tx, trest = Option.get list_literal in
          let names = Hashtbl.create 8 in
          let elem = match prune trest with TCon (_, [ e ]) -> e | t -> t in
          (* a function next to a sum type value: E0403 has the hint for that *)
          (match (prune elem, prune tx) with
          | TFun _, TCon (d, _) | TCon (d, _), TFun _ when d.is_sum -> raise e
          | _ -> ());
          let se = show_type ~names elem in
          let sx = show_type ~names tx in
          type_err epos (Msg.p "E0548" "the elements of a list must have the same type: this element has the type `%s`, but the one before it has the type `%s`" se sx));
      (app.result, R.App (cf, List.map snd targs))
  | A.Lam (types, body, _) ->
      let ps = List.map (conv_type (Some !def_vm)) types in
      push_frame (FLam ps);
      let tb, cb = infer body in
      pop_frame ();
      (fun_chain ps tb, R.Lam (List.length ps, cb))
  | A.SLam (n, body, pos) ->
      let ps = List.init n (fun _ -> new_var !level) in
      ignore pos;
      push_frame (FSLam ps);
      let tb, cb = infer body in
      pop_frame ();
      (fun_chain ps tb, R.Lam (n, cb))
  | A.Bind (name, rhs, body, pos) -> local_def name rhs body pos None
  | A.LetRec (entries, body, pos) -> infer_letrec entries body pos
  | A.At (e, ty, pos) -> infer_at e ty pos
  | A.Handle (c, arms, pos) -> infer_handle c arms pos
  | A.Sugar (_, _, pos) | A.Case (_, _, pos) | A.Destr (_, _, _, pos) -> Errors.internal_at pos "unexpanded sugar"

and infer_var name pos =
  check_pct name pos;
  if has_prefix "#perform:" name then begin
    (* an operation of an effect: a function of n arguments building the operation (its type comes from the annotation) *)
    match String.split_on_char ':' name with
    | [ _; n; key ] ->
        let n = int_of_string n in
        let t = fun_chain (List.init n (fun _ -> new_var !level)) (new_var !level) in
        (t, R.lit (Prims.perform_value key n))
    | _ -> Errors.internal_at pos "perform"
  end else begin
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
      let rec find_local i = function
        | FBind b :: _ when b.bname = name ->
            let t =
              match (b.bscheme, b.mono) with
              | Some s, _ -> let t, _, _ = instantiate !level s in open_rows t
              | None, Some m -> m
              | None, None -> assert false
            in
            record_ref pos name (TLocal b.bpos) t;
            Some (t, R.Ref (i, 0))
        | FGroup frs :: rest -> (
            let rec idx j = if j >= Array.length frs then None else if frs.(j).bname = name then Some j else idx (j + 1) in
            match idx 0 with
            | Some j ->
                let t = Option.get frs.(j).mono in
                record_ref pos name (TLocal frs.(j).bpos) t;
                Some (t, R.Ref (i, j))
            | None -> find_local (i + 1) rest)
        | _ :: rest -> find_local (i + 1) rest
        | [] -> None
      in
      match if Hashtbl.mem local_count name then find_local 0 !scope else None with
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
  end

(* names inserted by sugars: look up the initial environment's definitions *)
and infer_prelude_name name pos = infer_entry (prelude_value name) name pos

and infer_entry ?(user = false) entry name pos =
          match entry with
          | Some GPending -> Errors.internal_at pos (Printf.sprintf "`%s` is not inferred yet" name)
          | Some (GAnn sch) ->
              let t, _, _ = instantiate !level sch in
              (open_rows t, R.lit (R.VInt Z.zero))
          | Some (GDef g) ->
              let t, cons, _ = instantiate !level g.gsch in
              let t = open_rows t in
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
              | Some (sig_, _, _) -> (open_rows (prim_type name sig_), R.lit (Prims.value name))
              | None ->
                  let key = if has_prefix root_prefix name then drop_prefix root_prefix name else name in
                  let suffix x = x = key || (String.length x > String.length key && String.sub x (String.length x - String.length key - 1) (String.length key + 1) = "." ^ key) in
                  if user && List.exists suffix !Desugar.uncommon_fields then
                    type_err pos
                      (Msg.p "E0446" "there is no accessor `%s` (it is not created because the field is not shared by all constructors; use `case`)" name)
                  else
                    let shown = if has_prefix prelude_prefix key then drop_prefix prelude_prefix key else key in
                    match if user then removed_name shown else None with
                    | Some r -> type_err pos (Msg.p "E0562" "`%s` is not part of Ranuncula 0.11 (%s)" shown r)
                    | None ->
                    match if user then foreign_hint shown else None with
                    | Some hint -> type_err pos (Msg.p "E0546" "the name `%s` is not defined (%s)" shown hint)
                    | None -> (
                        match if user then similar_name shown else None with
                        | Some s -> type_err pos (Msg.p "E0553" "the name `%s` is not defined (did you mean `%s`?)" shown s)
                        | None -> type_err pos (Msg.p "E0447" "the name `%s` is not defined" shown)))

(* `x <- e` in do: a Result in an Eff do is a Fail operation (A43-8). Decided when the definition's types are known *)
and infer_dobind x =
  let tx, cx = infer x in
  match prune tx with
  | TCon (d, [ err; a ]) when (match prelude_decl "Result" with Some r -> r == d | None -> false) ->
      let out = new_var !level in
      let h = { R.target = None } in
      dobinds := (out, err, a, h, cx, A.pos_of x) :: !dobinds;
      (out, R.Hole h)
  | _ -> (tx, cx)

(* handle c | E.op pats -> body ... (A43-4, A43-9, A43-10) *)
and infer_handle c arms _pos =
  let tc, cc = infer c in
  let op_arms = List.filter (fun (a : A.harm) -> a.hop <> "pure") arms in
  let pure_arm = List.find_opt (fun (a : A.harm) -> a.hop = "pure") arms in
  (* resolve each operation: its key, effect, argument types and result type *)
  let resolved =
    List.map
      (fun (a : A.harm) ->
        let not_op () = type_err a.hop_pos (Msg.p "E0543" "`%s` is not an operation of an effect" a.hop) in
        let scheme_type = function GAnn s | GDef { gsch = s; _ } -> let t, _, _ = instantiate !level s in t | _ -> not_op () in
        let key, t =
          match resolve_value_full ~pos:a.hop_pos a.hop with
          | Some (e, Some (f, _)) ->
              let last = match String.rindex_opt a.hop '.' with Some k -> String.sub a.hop (k + 1) (String.length a.hop - k - 1) | None -> a.hop in
              let key = full_name f.npath last in
              if not (Hashtbl.mem Desugar.op_keys key) then not_op ();
              (key, scheme_type e)
          | Some (e, None) ->
              let key = if has_prefix prelude_prefix a.hop then drop_prefix prelude_prefix a.hop else a.hop in
              if not (Hashtbl.mem Desugar.op_keys key) then not_op ();
              (key, scheme_type e)
          | None -> (
              (* an Io operation: a built-in action *)
              let key = if has_prefix prelude_prefix a.hop then drop_prefix prelude_prefix a.hop else a.hop in
              match Prims.find key with
              | Some (sig_, _, _) when List.mem key Prims.io_action_names && not (hidden_initial key) -> (key, prim_type key sig_)
              | _ -> not_op ())
        in
        let is_io_op = (not (Hashtbl.mem Desugar.op_keys key)) && List.mem key Prims.io_action_names in
        let ekey = String.sub key 0 (String.rindex key '.') in
        let rec peel t = match prune t with TFun (x, y) -> let ps, r = peel y in (x :: ps, r) | r -> ([], r) in
        let args, res = peel t in
        match prune res with
        | TCon (d, [ row; r ]) when d == d_eff -> (
            let mine l = match prune l with TCon (e, _) -> if is_io_op then e == d_io_eff else e.dname = ekey | _ -> false in
            match List.filter mine (fst (row_items row)) with
            | l :: _ -> (
                match prune l with
                | TCon (e, eargs) ->
                    (* type variables of the operation that are not parameters of the effect are fixed per call: rigid here *)
                    let keep = List.concat_map free_vars eargs in
                    let rig = ref [] in
                    let f t =
                      match t with
                      | TVar v when not (List.memq v keep) -> (
                          match List.assq_opt v !rig with
                          | Some r -> Some r
                          | None -> let r = TRigid (new_rigid (Option.value v.hint ~default:"a")) in rig := (v, r) :: !rig; Some r)
                      | _ -> None
                    in
                    (a, key, e, eargs, List.map (copy_type f) args, copy_type f r)
                | _ -> Errors.internal_at a.hop_pos "operation label")
            | [] -> Errors.internal_at a.hop_pos "operation row")
        | _ -> type_err a.hop_pos (Msg.p "E0543" "`%s` is not an operation of an effect" a.hop))
      op_arms
  in
  (* the effects handled: the same effect in several arms has the same arguments *)
  let effects = ref [] in
  List.iter
    (fun (a, _, e, eargs, _, _) ->
      match List.assq_opt e !effects with
      | Some args0 -> List.iter2 (fun x y -> unify_at x y a.A.hop_pos "the arms of `handle` use the effect with different types") args0 eargs
      | None -> effects := (e, eargs) :: !effects)
    resolved;
  let effects = List.rev !effects in
  let rho = new_var ~hint:"r" !level in
  let all_handled e =
    (* Io has many operations: handling some of them never removes Io *)
    e != d_io_eff &&
    let ekey = match List.find_opt (fun (_, _, e', _, _, _) -> e' == e) resolved with Some (_, k, _, _, _, _) -> String.sub k 0 (String.rindex k '.') | None -> "" in
    let ops = Option.value (Hashtbl.find_opt Desugar.effect_ops ekey) ~default:[] in
    List.for_all (fun k -> List.exists (fun (_, k', _, _, _, _) -> k' = k) resolved) ops
  in
  let in_row = List.fold_right (fun (e, args) acc -> TExt (TCon (e, args), acc)) effects rho in
  let out_row = List.fold_right (fun (e, args) acc -> if all_handled e then acc else TExt (TCon (e, args), acc)) effects rho in
  let a = new_var !level and b = new_var !level in
  unify_at (TCon (d_eff, [ in_row; a ])) tc (A.pos_of c) "the value given to `handle` is not a computation with the effects of its arms";
  if pure_arm = None then unify b a;
  let out = TCon (d_eff, [ out_row; b ]) in
  (* an arm: its lambda with the given parameter types. A body that is not Eff is wrapped in pure *)
  let arm_code (fn : A.expr) ps =
    match fn with
    | A.Lam (_, body, _) ->
        push_frame (FLam ps);
        let tb, cb = infer body in
        pop_frame ();
        let wrap =
          if is_eff_type tb then (unify_at out tb (A.pos_of body) "the arm of `handle` has a different type from the result of `handle`"; false)
          else (unify_at b tb (A.pos_of body) "the arm of `handle` has a different type from the result of `handle`"; true)
        in
        (R.Lam (List.length ps, cb), wrap)
    | _ -> Errors.internal_at (A.pos_of fn) "handle arm"
  in
  let op_codes =
    List.map
      (fun ((arm : A.harm), key, _, _, args, r) ->
        let fn_params = match arm.hfn with A.Lam (ts, _, _) -> List.length ts | _ -> 0 in
        if fn_params - 1 <> List.length args then
          type_err arm.hop_pos (Msg.p "E0544" "the operation `%s` takes %d arguments, but the arm has %d patterns" arm.hop (List.length args) (fn_params - 1));
        let code, wrap = arm_code arm.hfn (args @ [ TFun (r, out) ]) in
        (key, code, wrap))
      resolved
  in
  let pure_code = Option.map (fun (arm : A.harm) -> arm_code arm.hfn [ a ]) pure_arm in
  (out, Prims.handle_code cc op_codes pure_code)

(* ---- bindings inside expressions (local) ---- *)
and locally_bound name = Hashtbl.mem local_count name

(* the entry of a name for `@` (A8): not a local binding *)
and group_entry name pos =
  if locally_bound name then None
  else if has_prefix prelude_prefix name then prelude_value (drop_prefix prelude_prefix name)
  else Option.map fst (resolve_value_full ~pos name)

(* name @Type: fix the hole of the name's declaration to Type *)
and infer_at e ty pos =
  (* `name @T1 @T2` is At (At (name, T1), T2): the types are written for all the holes, or none (A58) *)
  let rec chain e acc = match e with A.At (e', t, _) -> chain e' (t :: acc) | _ -> (e, acc) in
  let e, tys = chain e [ ty ] in
  match e with
  | A.Var (name, vp) -> (
      let g, occ =
        match group_entry name vp with
        | Some (GGroup g) -> (g, None)
        | Some (GTent tn) -> (tn.tgroup, Some tn)
        | _ -> type_err pos (Msg.p "E0422" "`@` can only follow a name with per-type implementations (`%s` is not one)" name)
      in
      let t, _, mapping = instantiate !level g.gscheme in
      (match List.filter is_hole_var (gen_vars_of g.gscheme.sty) with
      | [] -> type_err pos (Msg.p "E0422" "`@` can only follow a name with per-type implementations (`%s` is not one)" name)
      | hs ->
          if List.compare_lengths hs tys <> 0 then
            type_err pos
              (Msg.p "E0564" "`%s` has %d kinds of holes, so write a type after `@` for each of them, or none (`%s %s`)" name (List.length hs) name
                 (String.concat " " (List.mapi (fun i _ -> Printf.sprintf "@T%d" (i + 1)) hs)));
          List.iter2
            (fun h ty ->
              let at = conv_at_type ty in
              unify_at (List.assq h mapping) at pos (Printf.sprintf "the type after `@` does not fit the declaration of `%s`" name))
            hs tys);
      let p = add_ph g t vp in
      (match occ with Some tn -> tn.occ <- p :: tn.occ | None -> ());
      (t, R.Hole p.hole))
  | _ -> type_err pos (Msg.p "E0423" "`@` must follow a name")

(* the type after `@` (in a use or an implementation). A type variable is not allowed as the head *)
and conv_at_type ty =
  (match ty with
  | A.Var (n, p) | A.App (A.Var (n, p), _, _) when not (is_type_name n) ->
      type_err p (Msg.p "E0424" "`@` takes a type, not the type variable `%s`" n)
  | _ -> ());
  conv_type ~partial:true (Some !def_vm) ty

(* a { } block (A1): bindings see each other regardless of order; they are not generalized *)
and infer_letrec entries body pos =
  ignore pos;
  List.iter (fun (n, p, _, _) -> if not (locally_bound n) then warn_hides n p) entries;
  let outer = !level in
  set_level (outer + 1);
  let frs =
    Array.of_list
      (List.map
         (fun (n, p, ann, _) ->
           let mono = match ann with Some a -> conv_type (Some !def_vm) a | None -> new_var !level in
           if !recording && not !in_prelude && n <> "" && n.[0] <> '#' then rec_locals := (p, n, mono) :: !rec_locals;
           { bname = n; bpos = p; mono = Some mono; bscheme = None })
         entries)
  in
  push_bind_frame (FGroup frs);
  let codes =
    List.mapi
      (fun j (n, _, ann, rhs) ->
        let t, c = infer rhs in
        let mono = Option.get frs.(j).mono in
        (match ann with
        | Some _ -> check_at mono t (A.pos_of rhs) (Printf.sprintf "the type of the definition of `%s` does not match its annotation" n)
        | None -> unify_at mono t (A.pos_of rhs) (Printf.sprintf "the types of the uses of `%s` do not match" n));
        c)
      entries
  in
  set_level outer;
  (* bindings on a cycle of references must be functions *)
  let names = List.map (fun (n, _, _, _) -> n) entries in
  let arr = Array.of_list entries in
  let succ j =
    let _, _, _, rhs = arr.(j) in
    let fv = free_names [] rhs [] in
    List.filter_map (fun n -> let rec idx k = function [] -> None | x :: r -> if x = n then Some k else idx (k + 1) r in idx 0 names) fv
  in
  List.iter
    (fun comp ->
      let cyclic = match comp with [ j ] -> List.mem j (succ j) | _ -> true in
      if cyclic then List.iter (fun j -> let n, p, _, rhs = arr.(j) in self_checks := (p, n, rhs) :: !self_checks) comp)
    (sccs (List.init (Array.length arr) Fun.id) succ);
  let tb, cb = infer body in
  pop_bind_frame ();
  (tb, R.BindN (codes, cb))

and local_def name rhs body pos ann =
  if (not !in_prelude) && String.contains name '.' && not (name <> "" && name.[0] = '#') then
    type_err pos (Msg.p "E0449" "the binding name `%s` must not contain `.`" name);
  if not (locally_bound name) then warn_hides name pos;
  let outer = !level in
  set_level (outer + 1);
  let mono = match ann with Some a -> a | None -> new_var !level in
  let fr = { bname = name; bpos = pos; mono = Some mono; bscheme = None } in
  push_bind_frame (FBind fr);
  if !recording && not !in_prelude && name <> "" && name.[0] <> '#' then rec_locals := (pos, name, mono) :: !rec_locals;
  let t, crhs = infer rhs in
  set_level outer;
  unify_at mono t (A.pos_of rhs) (Printf.sprintf "the types of the uses of `%s` do not match" name);
  let tb, cb = infer body in
  pop_bind_frame ();
  (tb, R.Bind (crhs, cb))

(* A43-8: decide each `x <- e` on a Result: a Fail operation in an Eff do (Fail.from-result e), otherwise the Result itself *)
let process_dobinds () =
  let l = List.rev !dobinds in
  dobinds := [];
  List.iter
    (fun (out, err, a, (h : R.hole), cx, pos) ->
      let result = match prelude_decl "Result" with Some d -> d | None -> Errors.internal "Result" in
      (* undecided monad: an Eff do (the spec's `add-texts` is `Eff {Fail Error} Num`) *)
      (let rec head t = match prune t with TApp (f, _) -> head f | t -> t in
       match head out with
       | TVar _ -> unify_at out (TCon (d_eff, [ new_var !level; a ])) pos "the lines of `do` have different types"
       | _ -> ());
      if is_eff_type out then begin
        let tf, cf = infer (A.Var (prelude_prefix ^ "Fail.from-result", pos)) in
        unify_at tf (TFun (TCon (result, [ err; a ]), out)) pos "`<-` on a Result in an Eff `do`: the failure type differs from the other `Fail` of the `do`";
        h.target <- Some (R.App (cf, [ cx ]))
      end
      else begin
        unify_at out (TCon (result, [ err; a ])) pos "the lines of `do` have different types";
        h.target <- Some cx
      end)
    l

let () = dobind_hook := process_dobinds

(* A61: the code that turns a value of type t (code c) into one of type u, where u may contain (has ...) types.
   dep is the depth of frames at the place (for dictionary arguments of the implementations) *)
let coerce_mismatch u t pos =
  flow_at u t pos "the value does not fit the type written in the annotation"

let rec coerce t u c pos dep =
  let t = prune t and u = prune u in
  match (t, u) with
  | _ when not (has_inside u) -> coerce_mismatch u t pos; c
  | TVar _, _ -> coerce_mismatch u t pos; c
  | _ when same_type t u -> c
  | TCon (d1, []), TCon (d2, []) when is_has_decl d1 && is_has_decl d2 ->
      (* (has A) from (has B): the names of A must be among those of B *)
      let gs1 = has_groups d1 and gs2 = has_groups d2 in
      let idx =
        List.map
          (fun g ->
            let rec find i = function x :: r -> if x == g then i else find (i + 1) r | [] -> -1 in
            let i = find 1 gs1 in
            if i < 0 then type_err pos (Msg.p "E0559" "a value of the type `%s` cannot be used as `%s`: it has no `%s`" d1.dname d2.dname g.gname);
            i)
          gs2
      in
      R.App (R.lit (has_narrow_prim idx), [ c ])
  | _, TCon (d, []) when is_has_decl d ->
      (* wrap the value with the implementations of the names for its type (an error if one is missing) *)
      let impls =
        List.map
          (fun (g : group) ->
            let gt, _, mapping = instantiate !level g.gscheme in
            (match List.find_opt (fun (v, _) -> is_hole_var v) mapping with Some (_, hv) -> unify hv t | None -> ());
            let p = new_ph (Some g) gt pos dep in
            p.packing <- Some (d.dname, t);
            pending := p :: !pending;
            R.Hole p.hole)
          (has_groups d)
      in
      R.App (R.lit (has_pack_prim (List.length impls + 1)), c :: impls)
  | TCon (d1, _), TCon (d2, _) when d1 == d2 -> (
      let decl n = match prelude_decl n with Some d -> d == d1 | None -> false in
      let via ?ty helper =
        let g = match prelude_value helper with Some (GDef g) -> g | _ -> Errors.internal ("missing " ^ helper) in
        let ht = match ty with Some t -> t | None -> let ht, _, _ = instantiate !level g.gsch in ht in
        let rec split t = match prune t with TFun (a, b) -> let ps, r = split b in (a :: ps, r) | r -> ([], r) in
        let ps, r = split ht in
        let fs = List.filteri (fun i _ -> i < List.length ps - 1) ps and tv = List.nth ps (List.length ps - 1) in
        coerce_mismatch tv t pos;
        coerce_mismatch r u pos;
        let fcodes =
          List.map (fun f -> match prune f with TFun (a, b) -> R.Lam (1, coerce a b (R.Ref (0, 0)) pos (dep + 1)) | _ -> Errors.internal "coerce") fs
        in
        R.App (R.Global g.slot, fcodes @ [ c ])
      in
      if decl "List" then via "#has-list"
      else if decl "Maybe" then via "#has-maybe"
      else if decl "Result" then via "#has-result"
      else if decl "Pair" then via "#has-pair"
      else if d1 == d_array then via "#has-array"
      else if d1 == d_map then via "#has-map"
      else if d1 == d_eff then (
        match (t, u) with
        | TCon (_, [ trow; _ ]), TCon (_, [ urow; _ ]) ->
            let fail = prelude_decl "Fail" in
            let fail_of r = List.find_map (fun l -> match prune l with TCon (fd, [ x ]) when Some fd = fail -> Some x | _ -> None) (fst (row_items r)) in
            let t_open = match prune (snd (row_items trow)) with TVar _ -> true | _ -> false in
            (match fail_of urow with
            | Some x when has_inside x && (fail_of trow <> None || t_open) ->
                (* (e -> f) -> (a -> b) -> Eff {(Fail e) ..r} a -> Eff {(Fail f) ..r} b: the handler of the failures of
                   the computation fails again outside it *)
                let fd = Option.get fail in
                let v () = new_var !level in
                let e = v () and f = v () and a = v () and b = v () and r = v () in
                let ty = fun_chain [ TFun (e, f); TFun (a, b); TCon (d_eff, [ TExt (TCon (fd, [ e ]), r); a ]) ] (TCon (d_eff, [ TExt (TCon (fd, [ f ]), r); b ])) in
                via ~ty "#has-eff"
            | _ -> via "#has-eff-map")
        | _ -> coerce_mismatch u t pos; c)
      else (coerce_mismatch u t pos; c))
  | _ -> coerce_mismatch u t pos; c

let process_coercions () =
  let l = List.rev !coercions in
  coercions := [];
  List.iter
    (fun (t, u, (h : R.hole), c, pos, dep, is_bind) ->
      let result = prelude_decl "Result" in
      let t, c =
        match prune t with
        | TCon (d, [ err; a ]) when is_bind && Some d = result ->
            (* `x <- e` with e a Result: in an Eff `do` a Fail operation (A43-8), decided by the type of the place *)
            let rec head t = match prune t with TApp (f, _) -> head f | t -> t in
            (match head u with TVar _ -> unify_at u (TCon (d_eff, [ new_var !level; new_var !level ])) pos "the lines of `do` have different types" | _ -> ());
            if is_eff_type u then begin
              let g = match prelude_value "Fail.from-result" with Some (GDef g) -> g | _ -> Errors.internal "Fail.from-result" in
              let ft, _, _ = instantiate !level g.gsch in
              let out = new_var !level in
              unify_at ft (TFun (TCon (d, [ err; a ]), out)) pos "`<-` on a Result in an Eff `do`";
              (open_rows out, R.App (R.Global g.slot, [ c ]))
            end
            else (t, c)
        | _ -> (t, c)
      in
      h.target <- Some (coerce t u c pos dep))
    l

let () = coerce_hook := process_coercions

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

(* the name as written by the user: the last part of a full name *)
let short_group_name n =
  match String.rindex_opt n '.' with Some k when k + 1 < String.length n -> String.sub n (k + 1) (String.length n - k - 1) | _ -> n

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
    let subs = List.map (fun (g, ct) -> let q = new_ph ~depth_:(p.depth + 1) (Some g) ct p.ppos p.hops in q.packing <- p.packing; q) cons in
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
    let subs = List.map (fun (g, ct) -> let q = new_ph ~depth_:(p.depth + 1) (Some g) ct p.ppos p.hops in q.packing <- p.packing; q) cons in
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
    (* the type at the hole of the declaration (`a` of `inspect: _a -> Text`), when there is exactly one *)
    let hole_ty () =
      let m = mark () in
      let a, _, mapping = instantiate !level g.gscheme in
      let r =
        try
          unify a t;
          match List.filter (fun (v, _) -> is_hole_var v) mapping with
          | [ (_, h) ] -> ((match prune h with TCon (d, _) when d == d_eff -> `Eff | TFun _ -> `Fun | _ -> `Other), show_type h)
          | _ -> (`Other, ty ())
        with Unify_fail -> (`Other, ty ())
      in
      rollback m;
      r
    in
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
              (* with holes in the declaration, only the holes choose the implementation (A8, A18) *)
              let mapping = match List.filter (fun (g, _) -> is_hole_var g) mapping with [] -> mapping | hs -> hs in
              List.exists (fun (_, v) -> match prune v with TVar _ | TRigid _ -> true | _ -> false) mapping
            with Unify_fail -> true
          in
          rollback m;
          r
        in
        let holes = List.filter is_hole_var (gen_vars_of g.gscheme.sty) in
        if var_headed && List.compare_length_with holes 1 > 0 then
          (* a name with two or more kinds of holes cannot stay as a constraint: every hole is decided here (A58) *)
          type_err p.ppos
            (Msg.p "E0565" "`%s`: the types of its holes are not all decided here (the type is `%s`); write them with `@`, such as `%s %s`, or write the type of the argument (`(x Num)` in the parameters of the lambda)" g.gname (ty ())
               (short_group_name g.gname) (String.concat " " (List.mapi (fun i _ -> Printf.sprintf "@T%d" (i + 1)) holes)))
        else if var_headed then begin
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
              else (
                match hole_ty () with
                | _, h when p.packing <> None ->
                    let hs, vt = Option.get p.packing in
                    let vts = show_type vt in
                    if vts = h then type_err p.ppos (Msg.p "E0560" "`%s` has no implementation of `%s`, so it cannot be packed as `%s`" h g.gname hs)
                    else
                      type_err p.ppos
                        (Msg.p "E0561" "`%s` has no implementation of `%s`, which `%s` needs to be packed as `%s`" h g.gname vts hs)
                | `Eff, h ->
                    type_err p.ppos
                      (Msg.p "E0552" "`%s` has no implementation for the type `%s` (an `Eff` value is a computation, not its result: take its result with `<-` in a `do`)" g.gname h)
                | `Fun, h when g.gname = "inspect" || g.gname = "display" ->
                    type_err p.ppos (Msg.p "E0554" "`%s` has no implementation for the function type `%s` (is an argument missing?)" g.gname h)
                | _, "Text" when g.gname = "+" ->
                    type_err p.ppos (Msg.p "E0568" "`+` adds only numbers (A68-27): join texts with `cat`")
                | _, "Text" when g.gname = "List.sum" || g.gname = "Array.sum" ->
                    type_err p.ppos (Msg.p "E0569" "`%s` has no implementation for the type `Text`: join texts with `Text.join \"\"`" g.gname)
                | _, h -> type_err p.ppos (Msg.p "E0466" "`%s` has no implementation for the type `%s`" g.gname h))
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
    ^ String.concat ", " (List.map (fun (g, ct) -> g.gname ^ ": " ^ show_type ~names ct) s.cons)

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
  let slot = new_slot ~name () in
  begin_def ();
  let ent = { stype = new_var 1; refs = [] } in
  Hashtbl.replace globals name (GSelf ent);
  let t, code = infer rhs in
  resolve_apps ();
  unify_at ent.stype t (A.pos_of rhs)
    (Printf.sprintf "the types of the recursive uses of `%s` do not match (a recursive function that takes a sum type value needs a type annotation)" name);
  let deferred = solve !pending (fun t -> List.exists (fun v -> v.level > 0) (free_vars t)) None in
  close_rows (t :: List.map snd deferred);
  generalize t 0;
  List.iter
    (fun (g, ct) ->
      if List.exists (fun v -> v.level <> generic) (free_vars ct) then
        type_err (A.pos_of rhs) (Msg.p "E0468" "`%s`: the type `%s` is ambiguous, so no implementation can be selected (write `%s @Type` to choose one)" g.gname (show_type ct) (short_group_name g.gname)))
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
(* ==== sugars of the name resolution stage: case, destructuring, #record, #copy ==== *)

(* constructor information (from type definitions; no type checking needed) *)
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
          Hashtbl.replace ctor_tbl c { c_full = c; c_short = short; c_type = info; c_index = i; c_arity = List.length fs; c_fields = names })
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
            else match Hashtbl.find_opt ctor_tbl name with Some c when c.c_type.si_path = None -> Some c | _ -> None)

(* a name pointing to the constructor, unaffected by user bindings *)
let ctor_ref c pos = A.Var ((if c.c_type.si_path = None then prelude_prefix else root_prefix) ^ c.c_full, pos)
let type_ref (info : Desugar.sum_info) pos =
  let t = A.Var ((if info.si_path = None then prelude_prefix else root_prefix) ^ info.si_full, pos) in
  if info.si_nparams = 0 then t else A.App (t, List.init info.si_nparams (fun _ -> A.Var ("_", pos)), pos)

let fresh_counter = ref 0
let fresh base = incr fresh_counter; Printf.sprintf "#%s%d" base !fresh_counter

(* patterns. PView matches the value computed from the scrutinee (back-mode list patterns, A22) *)
type pat = PWild | PVar of string * pos | PLit of A.expr | PCon of ctor_info * pat list | PView of (string -> A.expr) * pat

let rec pat_text ?(top = true) = function
  | PWild | PVar _ | PView _ -> "_"
  | PLit (A.Num (A.NNum q, _)) -> Num.to_text q
  | PLit (A.Num (A.NFloat f, _)) -> Prims.float_show f
  | PLit (A.Str (s, _)) -> Prims.quote_text s
  | PLit _ -> "?"
  | PCon (c, []) -> if c.c_short = "Nil" && c.c_type.si_path = None then "[]" else c.c_short
  | PCon (c, ps) ->
      let t = String.concat " " (c.c_short :: List.map (pat_text ~top:false) ps) in
      if top then t else "(" ^ t ^ ")"

let ctor_arity_err c n pos =
  type_err pos (Msg.p "E0481" "the constructor `%s` has %d fields (the pattern has %d)" c.c_short c.c_arity n)

let prelude_ctor n = match Hashtbl.find_opt ctor_tbl n with Some c -> c | None -> Errors.internal (n ^ " is missing")

(* the largest number of elements after `..` among the back-mode list patterns of one case *)
let back_max = ref 0
let back_name = ref ""

let rec conv_pat locals (p : A.pat) =
  match p with
  | A.PWild _ -> PWild
  | A.PVar (n, vp) ->
      if lookup_ctor n <> None && not (List.mem n locals) then ();
      PVar (n, vp)
  | A.PLit e -> PLit e
  | A.PCon (n, np, args) -> conv_ctor_pat locals n np args
  | A.PList (front, rest, [], _) ->
      let tail = match rest with None -> PCon (prelude_ctor "Nil", []) | Some ("_", _) -> PWild | Some (r, rp) -> PVar (r, rp) in
      List.fold_right (fun x acc -> PCon (prelude_ctor "Cons", [ conv_pat locals x; acc ])) front tail
  | A.PList (front, rest, back, lp) ->
      let m = List.length back in
      if m > !back_max then back_max := m;
      let bi = !back_name in
      let front_pat = conv_pat locals (A.PList (front, (match rest with Some r -> Some r | None -> Some ("_", lp)), [], lp)) in
      let back_pat = conv_pat locals (A.PList (back, None, [], lp)) in
      let view scrut =
        A.App (A.Var (prelude_prefix ^ "#List.back-split", lp), [ A.Num (A.NNum (Rat.of_bigint (Z.of_int m)), lp); A.Var (bi, lp); A.Var (scrut, lp) ], lp)
      in
      PView (view, PCon (prelude_ctor "Some", [ PCon (prelude_ctor "Pair", [ front_pat; back_pat ]) ]))

and conv_ctor_pat locals n p args =
  match if List.mem n locals then None else lookup_ctor ~pos:p n with
  | Some c -> (
      let named = List.exists (function A.AField (_, _, Some _) -> true | _ -> false) args in
      match c.c_fields with
      | Some fs when args <> [] && List.for_all (function A.AField _ -> true | A.APat _ -> false) args ->
          (* named field patterns (A23) *)
          let seen = Hashtbl.create 8 in
          let given =
            List.map
              (function
                | A.AField (f, fp, sub) ->
                    if not (List.mem f fs) then type_err fp (Msg.p "E0487" "the constructor `%s` has no field `%s`" c.c_short f);
                    if Hashtbl.mem seen f then type_err fp (Msg.p "E0489" "the field `%s` appears twice in the pattern" f);
                    Hashtbl.replace seen f ();
                    (f, match sub with None -> PVar (f, fp) | Some q -> conv_pat locals q)
                | A.APat _ -> assert false)
              args
          in
          PCon (c, List.map (fun f -> match List.assoc_opt f given with Some pt -> pt | None -> PWild) fs)
      | Some _ when named || List.exists (function A.AField _ -> true | _ -> false) args ->
          type_err p (Msg.p "E0488" "named and positional fields cannot be mixed in a pattern for the constructor `%s`" c.c_short)
      | _ ->
          if named then type_err p (Msg.p "E0503" "the constructor `%s` has no named fields" c.c_short);
          let ps = List.map (function A.APat q -> conv_pat locals q | A.AField (f, fp, _) -> PVar (f, fp)) args in
          if List.length ps <> c.c_arity then ctor_arity_err c (List.length ps) p;
          PCon (c, ps))
  | None ->
      let shown = if has_prefix root_prefix n then drop_prefix root_prefix n else n in
      type_err p (Msg.p "E0491" "`%s` in the pattern is not a constructor" shown)

let rec pat_vars = function
  | PVar (n, p) -> [ (n, p) ]
  | PCon (_, ps) -> List.concat_map pat_vars ps
  | PView (_, q) -> pat_vars q
  | _ -> []

let check_dup_vars pat =
  let seen = Hashtbl.create 8 in
  List.iter
    (fun (n, p) ->
      if Hashtbl.mem seen n then type_err p (Msg.p "E0494" "the variable `%s` is used twice in one pattern" n);
      Hashtbl.replace seen n ())
    (pat_vars pat)

(* ---- missing and unreachable arms (by pattern matrices) ---- *)
let same_ctor_type pos (cs : ctor_info list) =
  match cs with
  | c :: rest ->
      List.iter
        (fun d ->
          if d.c_type.si_full <> c.c_type.si_full then
            type_err pos (Msg.p "E0495" "constructors of different types, `%s` and `%s`, appear in the same position" c.c_short d.c_short))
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
      | _ -> None)
    rows

let specialize_lit l rows =
  List.filter_map (function PLit m :: rest -> if lit_eq l m then Some rest else None | p :: rest when wild_like p -> Some rest | _ -> None) rows

let default_rows rows = List.filter_map (function p :: rest when wild_like p -> Some rest | _ -> None) rows

let head_ctors pos rows =
  let cs = List.filter_map (function PCon (c, _) :: _ -> Some c | _ -> None) rows in
  let has_lit = List.exists (function PLit _ :: _ -> true | _ -> false) rows in
  if cs <> [] && has_lit then type_err pos (Msg.p "E0496" "constructors and literals are mixed in the same position");
  same_ctor_type pos cs;
  cs

let all_ctors_of (c : ctor_info) = List.filter_map (fun (n, _, _) -> Hashtbl.find_opt ctor_tbl n) c.c_type.si_ctors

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
          if complete then List.exists (fun a -> useful pos (specialize_ctor a rows) (List.init a.c_arity (fun _ -> PWild) @ rest)) all
          else useful pos (default_rows rows) rest
      | [] -> useful pos (default_rows rows) rest)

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

(* the part of a pattern used for the missing/unreachable analysis. A view with only variables in its elements covers
   lists of at least k + m elements; any other view covers nothing (None) *)
let rec cover = function
  | PView (_, PCon (_, [ PCon (_, [ front; back ]) ])) ->
      let rec elems acc = function
        | PCon (c, [ h; t ]) when c.c_short = "Cons" -> elems (h :: acc) t
        | t -> (List.rev acc, t)
      in
      let fs, _ = elems [] front and bs, _ = elems [] back in
      if List.for_all wild_like (fs @ bs) then
        Some (List.fold_right (fun _ acc -> PCon (prelude_ctor "Cons", [ PWild; acc ])) (fs @ bs) PWild)
      else None
  | PView _ -> None
  | PCon (c, ps) ->
      let cs = List.map cover ps in
      if List.for_all Option.is_some cs then Some (PCon (c, List.map Option.get cs)) else None
  | p -> Some p

(* ---- expansion ---- *)

(* an expression matching the value of name scrut against pat, evaluating success on a match and fail (a name) otherwise *)
let rec match_code scrut pat success fail pos =
  match pat with
  | PWild -> success
  | PVar (n, p) -> A.Bind (n, A.Var (scrut, p), success, p)
  | PLit l ->
      let q = fresh "q" in
      A.Bind (q, A.App (A.Var ("#prelude.=", pos), [ A.Var (scrut, pos); l ], pos), A.App (A.Var (q, pos), [ success; A.Var (fail, pos) ], pos), pos)
  | PView (view, q) ->
      let tmp = fresh "w" in
      A.Bind (tmp, view scrut, match_code tmp q success fail pos, pos)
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
              (* a field matched against a constructor pattern is annotated with that constructor's type, as the scrutinee
                 is (bind_scrut); otherwise its type would be inferred from the application to the arms, as a function *)
              let bind (k, nm, sub) acc =
                let v = A.Var ("#s" ^ string_of_int k, pos) in
                match sub with
                | PCon (sc, _) -> A.LetRec ([ (nm, pos, Some (type_ref sc.c_type pos), v) ], acc, pos)
                | _ -> A.Bind (nm, v, acc, pos)
              in
              let body = List.fold_right bind (List.mapi (fun i (nm, sub) -> (i + 1, nm, sub)) (List.combine names ps)) inner in
              A.SLam (a.c_arity, body, pos))
          all
      in
      A.App (A.Var (scrut, pos), arms, pos)

let first_ctor = function PCon (c, _) -> Some c | PView _ -> Some (prelude_ctor "Cons") | _ -> None

(* bind the analyzed value v to a name and annotate it with the type of its constructors *)
let bind_scrut v (c : ctor_info option) body_of pos =
  let x = fresh "c" in
  let body = body_of x in
  match c with
  | Some c -> A.LetRec ([ (x, pos, Some (type_ref c.c_type pos), v) ], body, pos)
  | None -> A.Bind (x, v, body, pos)

let bool_type pos = A.Var (prelude_prefix ^ "Bool", pos)

(* A61: mark the places of a right side checked against an annotation with (has ...): the value of a lambda body, of a
   block, of a `case` arm, the elements of list and map literals, and the lines of `do` (the right sides of `<-` and the
   last line). A marked value is wrapped when its type is not the (has ...) type of the place *)
let coerce_sites e =
  let pre n = prelude_prefix ^ n in
  let wrap e = A.App (A.Var ("#coerce", A.pos_of e), [ e ], A.pos_of e) in
  let rec go e =
    match e with
    | A.Lam (ts, b, p) -> A.Lam (ts, go b, p)
    | A.SLam (n, b, p) -> A.SLam (n, go b, p)
    | A.Bind (n, r, b, p) -> A.Bind (n, r, go b, p)
    | A.LetRec (es, b, p) -> A.LetRec (es, go b, p)
    | A.Destr (pt, r, b, p) -> A.Destr (pt, r, go b, p)
    | A.Case (v, arms, p) -> A.Case (v, List.map (fun (a : A.arm) -> { a with body = go a.body }) arms, p)
    | A.App (A.Var (n, fp), [ (A.Lam _ as k); m ], p) when n = pre "then" -> A.App (A.Var (n, fp), [ go k; wrap m ], p)
    | A.App (A.Var (n, fp), [ x; _ ], _) when n = pre "Cons" && fp.off = (A.pos_of x).off -> list e
    | A.App (A.Var (n, _), [ _ ], _) when n = pre "#List.concat" -> list e
    | A.App (A.Var (n, fp), [ l ], p) when n = pre "Map.of" -> A.App (A.Var (n, fp), [ list l ], p)
    | A.Var (n, _) when n = pre "Nil" -> e
    | e -> wrap e
  and list e =
    match e with
    | A.App (A.Var (n, fp), [ x; rest ], p) when n = pre "Cons" ->
        (* an element is a place of its own (also a list literal inside it, whose elements are places too) *)
        let x = match go x with A.App (A.Var ("#coerce", _), _, _) as w -> w | x' -> wrap x' in
        A.App (A.Var (n, fp), [ x; list rest ], p)
    | A.App (A.Var (n, fp), [ l ], p) when n = pre "#List.concat" -> A.App (A.Var (n, fp), [ chunks l ], p)
    | e -> e
  and chunks e =
    match e with
    | A.App (A.Var (n, fp), [ x; rest ], p) when n = pre "Cons" -> A.App (A.Var (n, fp), [ list x; chunks rest ], p)
    | e -> e
  in
  go e

let () = coerce_sites_ref := coerce_sites

(* whether a type expression contains (has ...) *)
let rec has_in_type_expr = function
  | A.App (A.Var ("#has", _), _, _) -> true
  | A.App (f, args, _) -> has_in_type_expr f || List.exists has_in_type_expr args
  | _ -> false

let rec nexp locals e =
  match e with
  | A.Var _ | A.Num _ | A.Str _ -> e
  | A.App ((A.Lam ([ ty ], A.Var ("%1", _), _) as f), [ x ], p) when has_in_type_expr ty ->
      (* an annotation inside `do` (A40) with (has ...) *)
      A.App (nexp locals f, [ nexp locals (coerce_sites x) ], p)
  | A.App (f, args, p) -> A.App (nexp locals f, List.map (nexp locals) args, p)
  | A.Lam (ts, body, p) -> A.Lam (ts, nexp locals body, p)
  | A.SLam (n, body, p) -> A.SLam (n, nexp locals body, p)
  | A.Bind (n, rhs, body, p) -> let l = n :: locals in A.Bind (n, nexp l rhs, nexp l body, p)
  | A.LetRec (entries, body, p) ->
      let l = List.map (fun (n, _, _, _) -> n) entries @ locals in
      A.LetRec
        ( List.map (fun (n, np, a, rhs) -> (n, np, a, nexp l (match a with Some t when has_in_type_expr t -> coerce_sites rhs | _ -> rhs))) entries,
          nexp l body, p )
  | A.At (x, t, p) -> A.At (nexp locals x, t, p)
  | A.Case (v, arms, p) -> expand_case locals (nexp locals v) arms p
  | A.Destr (pat, rhs, body, p) -> expand_destr locals pat (nexp locals rhs) body p
  | A.Handle (c, arms, p) -> A.Handle (nexp locals c, List.map (fun (a : A.harm) -> { a with hfn = nexp locals a.hfn }) arms, p)
  | A.Sugar ("record", items, p) -> expand_new locals items p
  | A.Sugar ("copy", items, p) -> expand_copy locals items p
  | A.Sugar (_, _, p) -> Errors.internal_at p "unknown sugar"

and expand_case locals v (arms : A.arm list) p =
  let saved_max = !back_max and saved_name = !back_name in
  back_max := 0;
  back_name := fresh "bi";
  let bi = !back_name in
  let conv =
    List.map
      (fun (a : A.arm) ->
        let alts = List.map (conv_pat locals) a.pats in
        List.iter check_dup_vars alts;
        let names pt = List.sort compare (List.map fst (pat_vars pt)) in
        (match alts with
        | first :: rest ->
            List.iter
              (fun q ->
                if names q <> names first then
                  type_err a.arm_pos (Msg.p "E0502" "both sides of `|` in a pattern must bind the same names (%s and %s)"
                       (String.concat " " (names first)) (String.concat " " (names q))))
              rest
        | [] -> ());
        (alts, a))
      arms
  in
  let m = !back_max in
  back_max := saved_max;
  back_name := saved_name;
  (* missing and unreachable arms. Arms with a guard do not cover anything *)
  let rows = ref [] in
  List.iter
    (fun (alts, (a : A.arm)) ->
      List.iter
        (fun pt ->
          match cover pt with
          | Some c ->
              if not (useful p (List.rev !rows) [ c ]) then warn a.arm_pos (Msg.p "W0008" "this arm is unreachable (an earlier arm always matches first)");
              if a.guard = None then rows := [ c ] :: !rows
          | None -> ())
        alts)
    conv;
  (match missing p (List.rev !rows) 1 with
  | Some [ PWild ] -> type_err p (Msg.p "E0549" "`case` does not handle every value: add a last arm `| _ -> ...` for the values not listed")
  | Some [ w ] -> type_err p (Msg.p "E0497" "`case` does not handle the case `%s`" (pat_text w))
  | Some _ -> type_err p (Msg.p "E0498" "`case` does not handle all cases")
  | None -> ());
  let ctor = List.find_map (fun (alts, _) -> List.find_map first_ctor alts) conv in
  bind_scrut v ctor
    (fun x ->
      let fails = List.map (fun _ -> fresh "f") conv in
      let last = List.nth fails (List.length fails - 1) in
      (* the code of one arm: alternatives tried in order, each going on to the arm's body (through a shared function for |) *)
      let arm_code (alts, (a : A.arm)) f =
        let vars = List.sort_uniq compare (List.map fst (pat_vars (List.hd alts))) in
        let inner_locals = vars @ locals in
        let body = nexp inner_locals a.body in
        let guarded call =
          match a.guard with
          | None -> call
          | Some g ->
              let gn = fresh "g" in
              A.LetRec ([ (gn, a.arm_pos, Some (bool_type a.arm_pos), nexp inner_locals g) ], A.App (A.Var (gn, a.arm_pos), [ call; A.Var (f, a.arm_pos) ], a.arm_pos), a.arm_pos)
        in
        match alts with
        | [ pt ] -> match_code x pt (guarded body) f a.arm_pos
        | _ ->
            let an = fresh "a" in
            let nv = List.length vars in
            let fn =
              if nv = 0 then body
              else A.Lam (List.map (fun _ -> A.Var ("_", a.arm_pos)) vars,
                          List.fold_right (fun (k, v) acc -> A.Bind (v, A.Var ("%" ^ string_of_int k, a.arm_pos), acc, a.arm_pos)) (List.mapi (fun i v -> (i + 1, v)) vars) body,
                          a.arm_pos)
            in
            let call = if nv = 0 then A.Var (an, a.arm_pos) else A.App (A.Var (an, a.arm_pos), List.map (fun v -> A.Var (v, a.arm_pos)) vars, a.arm_pos) in
            let rec chain = function
              | [] -> assert false
              | [ pt ] -> match_code x pt (guarded call) f a.arm_pos
              | pt :: rest ->
                  let fa = fresh "f" in
                  A.Bind (fa, chain rest, match_code x pt (guarded call) fa a.arm_pos, a.arm_pos)
            in
            A.Bind (an, fn, chain alts, a.arm_pos)
      in
      let rec build = function
        | [] -> assert false
        | [ (arm, f) ] -> arm_code arm f
        | (arm, f) :: rest -> A.Bind (f, build rest, arm_code arm f, (snd arm).A.arm_pos)
      in
      (* Every arm a single pattern without a guard, a constructor with only variables in it or a variable alone:
         one application of the value to its arms (the general form below tries arms in order and so matches the value
         again for each arm tried) *)
      let simple_arm = function
        | [ pt ], (a : A.arm) when a.guard = None -> (
            match pt with PCon (_, ps) -> List.for_all wild_like ps | q -> wild_like q)
        | _ -> false
      in
      let direct =
        match ctor with
        | Some c when m = 0 && List.for_all simple_arm conv ->
            let all = all_ctors_of c in
            let choice a = List.find_opt (function [ PCon (d, _) ], _ -> d.c_index = a.c_index | [ q ], _ -> wild_like q | _ -> false) conv in
            let chosen = List.map choice all in
            (* an arm no constructor reaches (unreachable, W0008) is left to the general form, which still checks its body *)
            if List.exists Option.is_none chosen || not (List.for_all (fun arm -> List.exists (function Some a -> a == arm | None -> false) chosen) conv) then None
            else
              (* an arm with a variable pattern that several constructors reach is shared through one binding *)
              let shared = ref [] in
              let arms =
                List.map2
                  (fun (a : ctor_info) ch ->
                    let pt, (arm : A.arm) = match ch with Some ([ pt ], arm) -> (pt, arm) | _ -> assert false in
                    let vars = List.map fst (pat_vars pt) in
                    let body () = nexp (vars @ locals) arm.body in
                    let ap = arm.arm_pos in
                    let lam b = if a.c_arity = 0 then b else A.SLam (a.c_arity, b, ap) in
                    match pt with
                    | PCon (_, ps) ->
                        lam
                          (List.fold_right
                             (fun (k, q) acc -> match q with PVar (n, np) -> A.Bind (n, A.Var ("#s" ^ string_of_int k, np), acc, np) | _ -> acc)
                             (List.mapi (fun i q -> (i + 1, q)) ps) (body ()))
                    | q ->
                        let name =
                          match List.find_opt (fun (a', _, _) -> a' == arm) !shared with
                          | Some (_, n, _) -> n
                          | None ->
                              let n = fresh "f" in
                              let b = match q with PVar (v, vp) -> A.Bind (v, A.Var (x, vp), body (), vp) | _ -> body () in
                              shared := (arm, n, b) :: !shared;
                              n
                        in
                        lam (A.Var (name, ap)))
                  all chosen
              in
              Some (List.fold_left (fun acc (_, n, b) -> A.Bind (n, b, acc, p)) (A.App (A.Var (x, p), arms, p)) !shared)
        | _ -> None
      in
      match direct with
      | Some code -> code
      | None ->
      let code = A.Bind (last, A.Var (last, p), build (List.combine conv fails), p) in
      if m > 0 then A.Bind (bi, A.App (A.Var (prelude_prefix ^ "#List.back-info", p), [ A.Num (A.NNum (Rat.of_bigint (Z.of_int m)), p); A.Var (x, p) ], p), code, p)
      else code)
    p

and expand_destr locals pat rhs body p =
  let pt = conv_pat locals pat in
  check_dup_vars pt;
  let rec irrefutable = function
    | PLit l -> type_err (A.pos_of l) (Msg.p "E0500" "a destructuring pattern cannot contain literals (use `case` when the value might not match)")
    | PView _ -> type_err p (Msg.p "E0504" "a list pattern can fail to match, so it cannot destructure (use `case`)")
    | PCon (c, ps) ->
        if List.length c.c_type.si_ctors <> 1 then
          type_err p
            (Msg.p "E0501" "the type of the constructor `%s` has %d constructors, so the pattern can fail to match (use `case`)" c.c_short
               (List.length c.c_type.si_ctors));
        List.iter irrefutable ps
    | _ -> ()
  in
  irrefutable pt;
  let vars = pat_vars pt in
  bind_scrut rhs (first_ctor pt)
    (fun x ->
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
          A.Bind (tmp, extract, A.Bind (n, A.Var (tmp, np), acc, np), np))
        vars body)
    p

and field_items what locals items =
  List.map
    (function
      | A.App (A.Var (f, fp), [ e ], _), true -> (f, fp, nexp locals e)
      | e, _ -> type_err (A.pos_of e) (Msg.p "E0511" "write the fields of `#%s(` as `(field expression)`" what))
    items

and named_ctor what locals = function
  | A.Var (n, np), _ -> (
      match if List.mem n locals then None else lookup_ctor ~pos:np n with
      | Some c -> (
          match c.c_fields with
          | Some names -> (c, names, np)
          | None -> type_err np (Msg.p "E0512" "`#%s(` can only be used with constructors that have named fields (the fields of `%s` have no names)" what c.c_short))
      | None -> type_err np (Msg.p "E0513" "`#%s(`: `%s` is not a constructor" what n))
  | e, _ -> type_err (A.pos_of e) (Msg.p "E0514" "`#%s(` must start with a constructor name" what)

and check_fields what c names fields =
  let seen = Hashtbl.create 8 in
  List.iter
    (fun (f, fp, _) ->
      if not (List.mem f names) then type_err fp (Msg.p "E0487" "the constructor `%s` has no field `%s`" c.c_short f);
      if Hashtbl.mem seen f then type_err fp (Msg.p "E0515" "`#%s(`: the field `%s` is given twice" what f);
      Hashtbl.replace seen f ())
    fields

and expand_new locals items p =
  match items with
  | [] -> type_err p (Msg.p "E0516" "`#record(` needs a constructor name")
  | first :: rest ->
      let c, names, np = named_ctor "record" locals first in
      let fields = field_items "record" locals rest in
      check_fields "record" c names fields;
      let args =
        List.map
          (fun f ->
            match List.find_opt (fun (g, _, _) -> g = f) fields with
            | Some (_, _, e) -> e
            | None -> type_err p (Msg.p "E0517" "`#record(`: the constructor `%s` is missing the field `%s`" c.c_short f))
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
          let tname = c.c_type.si_full in
          if List.mem (tname ^ "." ^ f) !Desugar.uncommon_fields then
            type_err fp
              (Msg.p "E0518" "the field `%s` is not shared by all constructors of the type (there is no accessor `%s.%s`), so `#copy(` cannot change it" f
                 (match String.rindex_opt tname '.' with Some k -> String.sub tname (k + 1) (String.length tname - k - 1) | None -> tname) f))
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
                  List.mapi (fun i f -> match List.find_opt (fun (g, _, _) -> g = f) fields with Some (_, _, e) -> e | None -> A.Var ("#s" ^ string_of_int (i + 1), p)) anames
                in
                if a.c_arity = 0 then ctor_ref a p else A.SLam (a.c_arity, A.App (ctor_ref a p, args, p), p))
              all
          in
          A.App (A.Var (x, p), arms, p))
        p
  | _ -> type_err p (Msg.p "E0519" "write `#copy(` as `#copy(Constructor value (field expression)...)`")
(* ==== telling declarations from instances (reference "Declarations and instances"): decided only by written types ==== *)

(* list of (generalized) type variables (no duplicates, in order of appearance) *)
let gen_vars t =
  let seen = ref [] in
  let rec go t =
    match prune t with
    | TVar v when v.level = generic -> if not (List.memq v !seen) then seen := v :: !seen
    | TFun (a, b) -> go a; go b
    | TCon (_, args) -> List.iter go args
    | TApp (f, x) -> go f; go x
    | _ -> ()
  in
  go t;
  List.rev !seen

let has_vars (s : scheme) = gen_vars s.sty <> []
let is_concrete t = match prune t with TCon _ | TFun _ -> true | _ -> false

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
(* constraints of an annotation (A8-6): `where a has inspect =`. Every implementation the body needs through a type variable
   of the annotation must be declared *)
let check_constraints name declared deferred pos =
  let resolve n np =
    match (if !cur_ns = None then Hashtbl.find_opt globals n else resolve_value n) with
    | Some (GGroup g) -> (match g.gparent with Some p -> p | None -> g)
    | _ -> type_err np (Msg.p "E0426" "`where ... has %s`: `%s` is not a name with per-type implementations" n n)
  in
  let decl =
    List.concat_map
      (fun (v, _, names) ->
        List.map
          (fun (n, np) ->
            let g = resolve n np in
            if List.compare_length_with (List.filter is_hole_var (gen_vars_of g.gscheme.sty)) 1 > 0 then
              type_err np (Msg.p "E0566" "`where ... has %s`: `%s` has two or more kinds of holes, so it cannot be a constraint (A58)" n n);
            (v, g))
          names)
      declared
  in
  List.iter
    (fun ((g : group), ct) ->
      let m = mark () in
      let hole =
        try
          let a, _, mapping = instantiate !level g.gscheme in
          unify a ct;
          List.find_map (fun (v, t) -> if is_hole_var v then Some (prune t) else None) mapping
        with Unify_fail -> None
      in
      rollback m;
      let var = match hole with Some (TRigid r) -> Some r.rname | Some (TApp (TRigid r, _)) -> Some r.rname | _ -> None in
      let short = match String.rindex_opt g.gname '.' with Some k -> String.sub g.gname (k + 1) (String.length g.gname - k - 1) | None -> g.gname in
      match var with
      | Some v when List.exists (fun (v', g') -> v' = v && g' == g) decl -> ()
      | Some v ->
          type_err pos
            (Msg.p "E0425" "`%s` uses `%s` for the type variable `%s`, so its annotation needs `where %s has %s`" name short v v short)
      | None -> ())
    deferred

let infer_poly ?(poly_rec = false) ?(declared = []) name gname (ann : scheme) rhs slot set_entry =
  (* `where a has convert` with a name of two or more kinds of holes is an error before the body is checked (A58) *)
  List.iter
    (fun (_, _, names) ->
      List.iter
        (fun (n, np) ->
          match (if !cur_ns = None then Hashtbl.find_opt globals n else resolve_value n) with
          | Some (GGroup g) when List.compare_length_with (List.filter is_hole_var (gen_vars_of g.gscheme.sty)) 1 > 0 ->
              type_err np (Msg.p "E0566" "`where ... has %s`: `%s` has two or more kinds of holes, so it cannot be a constraint (A58)" n n)
          | _ -> ())
        names)
    declared;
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
  check_constraints name declared deferred (A.pos_of rhs);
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


(* ==== prelude: check the binding sequence in order ==== *)

(* register a prelude instance and check it right away *)
let prelude_instances group defs =
  let insts =
    List.map
      (fun (rhs, pos, itype, derived) ->
        let inst = new_instance group itype (new_slot ~name:(group.gname ^ " @" ^ show_type itype) ()) derived in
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

(* a declaration with holes (A8). Two or more kinds of holes are allowed (A58) *)
let declaration_scheme ty pos =
  let a = annotation_scheme ty in
  let hs = List.filter is_hole_var (gen_vars a.sty) in
  (match hs with
  | [] -> type_err pos (Msg.p "E0471" "a declaration of a name with per-type implementations needs a hole like `_a`")
  | _ -> ());
  a

(* the type of an implementation `name @T`: the declaration with its hole replaced by T *)
let impl_type (g : group) ty pos =
  let vm = { vlevel = generic; vars = []; order = [] } in
  (* `name @T1 @T2`: one type per kind of hole, in the order the holes first appear in the declaration (A58) *)
  let tys = match ty with A.App (A.Var ("#ats", _), tys, _) -> tys | _ -> [ ty ] in
  List.iter
    (fun ty ->
      match ty with
      | A.Var (n, p) | A.App (A.Var (n, p), _, _) when not (is_type_name n) -> type_err p (Msg.p "E0424" "`@` takes a type, not the type variable `%s`" n)
      | _ -> ())
    tys;
  let ts = List.map (conv_type ~partial:true (Some vm)) tys in
  match List.filter is_hole_var (gen_vars g.gscheme.sty) with
  | [] -> type_err pos (Msg.p "E0422" "`@` can only follow a name with per-type implementations (`%s` is not one)" g.gname)
  | hs ->
      if List.compare_lengths hs ts <> 0 then
        type_err pos
          (Msg.p "E0563" "the declaration of `%s` has %d kinds of holes, so its implementation is written with %d types after `@` (`%s %s: ...`)" g.gname
             (List.length hs) (List.length hs) (short_group_name g.gname) (String.concat " " (List.mapi (fun i _ -> Printf.sprintf "@T%d" (i + 1)) hs)));
      List.iter2
        (fun h t ->
          let m = mark () in
          (* the kind must fit: _m takes arguments only if T lacks them *)
          let _, _, mapping = instantiate 1 g.gscheme in
          let ok = (try unify (List.assq h mapping) (copy_type (function TVar v when v.level = generic -> Some (new_var 1) | _ -> None) t); true with Unify_fail | Not_found -> false) in
          rollback m;
          if not ok then type_err pos (Msg.p "E0428" "the type `%s` does not fit the hole of `%s`" (show_type t) g.gname))
        hs ts;
      copy_type (function TVar v -> (match List.assq_opt v (List.combine hs ts) with Some t -> Some t | None -> None) | _ -> None) g.gscheme.sty

let check_prelude (items : Desugar.xitem list) =
  effect_decls := [ d_io_eff ];
  reset ();
  self_checks := [];
  reset_externs ();
  build_ctor_tbl ();
  let anns = Hashtbl.create 64 in
  (* derived implementations written before the declaration of their name wait for it *)
  let waiting = Hashtbl.create 8 in
  let rec item = function
      | Desugar.XType (n, rhs, _) -> define_type n rhs
      | Desugar.XDecl (n, ty, pos) ->
          let a = declaration_scheme ty pos in
          Hashtbl.replace globals n (GGroup { gname = n; gscheme = a; insts = []; gparent = None; gns = None });
          let w = List.rev (Hashtbl.find_all waiting n) in
          while Hashtbl.mem waiting n do Hashtbl.remove waiting n done;
          List.iter item w
      | Desugar.XAnn (n, ty, _, cons) -> Hashtbl.replace anns n (annotation_scheme ty, cons)
      | Desugar.XDef (n, rhs, _) -> (
          let rhs = nexp [] rhs in
          match Hashtbl.find_opt anns n with
          | Some (a, cons) ->
              let slot = new_slot ~name:n () in
              let g = infer_poly ~declared:cons n n a rhs slot (fun e -> Hashtbl.replace globals n e) in
              register g rhs
          | None -> process_plain n rhs)
      | Desugar.XImpl (n, ty, rhs, pos, derived) as x -> (
          match Hashtbl.find_opt globals n with
          | Some (GGroup g) -> prelude_instances g [ (nexp [] rhs, pos, impl_type g ty pos, derived <> None) ]
          | None when derived <> None -> Hashtbl.add waiting n x
          | _ -> type_err pos (Msg.p "E0477" "`%s` is not a name with per-type implementations (declare it with a hole, like `%s: _a -> Text`)" n n))
      | Desugar.XEffect (n, k, pos) -> define_effect n k pos
      | Desugar.XNs _ | Desugar.XDeprecated _ -> ()
  in
  List.iter item items;
  if Hashtbl.length waiting > 0 then Errors.internal ("a derived implementation has no declaration in the prelude: " ^ String.concat " " (List.of_seq (Hashtbl.to_seq_keys waiting)));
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
  po_cons : (string * pos * (string * pos) list) list;
  po_rhs : A.expr;
  po_ns : nsenv;
  po_slot : int;
  po_gen : bool;
  mutable po_def : gdef option;
}

type inst_item = { ii_rhs : A.expr; ii_ns : nsenv; ii_inst : instance; ii_name : string }

type item = IPlain of plain | IPoly of poly | IInst of inst_item | IDecl of group

(* namespace defining the head name of a type (None for built-ins and the prelude) *)
let head_ns t = match prune t with TCon (d, _) -> d.dns | _ -> None

let cons_text s =
  let names = Hashtbl.create 8 in
  ignore (show_type ~names s.sty);
  String.concat ", " (List.map (fun (g, ct) -> g.gname ^ ": " ^ show_type ~names ct) s.cons)

type result = {
  main_ty : ty option;
  main_code : R.code option;
  inspect_code : R.code option; (* code turning main.main into a string with inspect (when there is an inspect instance) *)
  all_codes : R.code array;
}

let check_sources ?(need_main = true) ?(entry : (string * pos) option) (nss : Desugar.xns list) =
  in_prelude := false;
  reset_has ();
  let cond_rhs = ref [] and conditional = ref [] in
  build_ctor_tbl ();
  Hashtbl.reset ns_names;
  (* ---- tree of namespaces ---- *)
  let ns_list = ref [] in
  let rec build parent (x : Desugar.xns) =
    (* the names of core types cannot name a namespace either (S3) *)
    if List.mem x.xname Desugar.core_type_names then
      type_err x.xpos (Msg.p "E0508" "`%s` is a core type of the language and cannot be the name of a namespace" x.xname);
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
  let value_names (x : Desugar.xns) =
    List.filter_map (function Desugar.XDef (n, _, p) | Desugar.XDecl (n, _, p) -> Some (n, p) | _ -> None) x.xitems
  in
  if !recording then
    List.iter (fun (ns, x) -> List.iter (fun (n, p) -> if n.[0] <> '#' then rec_defs := (full_name ns.npath n, p) :: !rec_defs) (value_names x)) ns_list;
  (* ---- type definitions: register all first so they can refer to each other ---- *)
  let sums = ref [] in
  List.iter
    (fun (ns, (x : Desugar.xns)) ->
      List.iter
        (function
          | Desugar.XType (n, rhs, pos) -> (
              if List.mem n reserved_types then type_err pos (Msg.p "E0415" "`%s` is a core type of the language and cannot be defined" n);
              if hides_prelude_type n then warn pos (hide_type_msg n);
              if Hashtbl.mem ns.ntypes n then type_err pos (Msg.p "E0419" "the type `%s` is defined twice in the same namespace" n);
              if !recording then rec_defs := (full_name ns.npath n, pos) :: !rec_defs;
              let k, body = match rhs with A.Lam (ps, b, _) -> (List.length ps, b) | _ -> (0, rhs) in
              match (match body with A.App (f, _, _) -> f | b -> b) with
              | A.Var ("Sum", _) ->
                  let d =
                    { dname = full_name ns.npath n; arity = k; is_sum = true; ctors = [];
                      cnames = (match List.assq_opt rhs !Desugar.sum_ctors with Some c -> List.map (fun c -> match String.rindex_opt c '.' with Some i -> String.sub c (i + 1) (String.length c - i - 1) | None -> c) c | None -> []);
                      dns = Some ns.npath }
                  in
                  Hashtbl.add ns.ntypes n (TDone (D d));
                  sums := (ns, d, k, body) :: !sums
              | _ -> Hashtbl.add ns.ntypes n (TAlias { an = k; abody = body; ans = ns; astate = `Todo }))
          | Desugar.XEffect (n, k, pos) ->
              if List.mem n reserved_types then type_err pos (Msg.p "E0415" "`%s` is a core type of the language and cannot be defined" n);
              if Hashtbl.mem ns.ntypes n then type_err pos (Msg.p "E0419" "the type `%s` is defined twice in the same namespace" n);
              if !recording then rec_defs := (full_name ns.npath n, pos) :: !rec_defs;
              let d = { dname = full_name ns.npath n; arity = k; is_sum = false; ctors = []; cnames = []; dns = Some ns.npath } in
              effect_decls := d :: !effect_decls;
              Hashtbl.add ns.ntypes n (TDone (D d))
          | _ -> ())
        x.xitems;
      List.iter
        (fun (n, pos) ->
          if hides_prelude_value n && not (Hashtbl.mem ns_names (ns.npath, n)) then warn pos (hide_value_msg n);
          Hashtbl.replace ns_names (ns.npath, n) ())
        (value_names x))
    ns_list;
  (* ---- deprecated lines (A21) ---- *)
  List.iter
    (fun (ns, (x : Desugar.xns)) ->
      List.iter
        (function
          | Desugar.XDeprecated (n, pos, desc) ->
              if Hashtbl.mem deprecated (ns.npath, n) then type_err pos (Msg.p "E0456" "`%s` is marked `deprecated` twice" n);
              Hashtbl.replace deprecated (ns.npath, n) desc
          | _ -> ())
        x.xitems)
    ns_list;
  (* declarations with holes are registered before the fields of types are read: a field can be `(has name)` (A61) *)
  let rec outer_entry (ns : nsenv) name =
    match ns.nparent with
    | Some p when p != !root -> (match Hashtbl.find_opt p.ndefs name with Some e -> Some e | None -> outer_entry p name)
    | _ -> prelude_value name
  in
  let base_group g = match g.gparent with Some p -> p | None -> g in
  (* declarations first, in every namespace, so implementations anywhere can find them *)
  List.iter
    (fun (ns, (x : Desugar.xns)) ->
      cur_ns := Some ns;
      List.iter
        (function
          | Desugar.XDecl (n, ty, pos) ->
              if Hashtbl.mem ns.ndefs n then type_err pos (Msg.p "E0507" "in the namespace `%s`, `%s` is declared twice" (String.concat "." ns.npath) n);
              let a = declaration_scheme ty pos in
              (match outer_entry ns n with
              | Some (GGroup g) when alpha_eq (base_group g).gscheme.sty a.sty ->
                  type_err pos (Msg.p "E0476" "`%s`, a name with implementations, is already declared with the same type" n)
              | e -> warn_hides_entry n pos e);
              Hashtbl.replace ns.ndefs n (GGroup { gname = full_name ns.npath n; gscheme = a; insts = []; gparent = None; gns = Some ns.npath })
          | _ -> ())
        x.xitems)
    ns_list;
  List.iter
    (fun (ns, d, k, body) ->
      cur_ns := Some ns;
      let ctors = match body with A.App (_, args, _) -> args | _ -> [] in
      d.ctors <-
        List.map
          (function
            | A.Var ("Fields", _) -> []
            | A.App (A.Var ("Fields", _), fs, _) -> List.map (conv_type ~nparams:k None) fs
            | c -> type_err (A.pos_of c) (Msg.p "E0439" "invalid constructor"))
          ctors)
    (List.rev !sums);
  List.iter
    (fun (ns, _) ->
      cur_ns := Some ns;
      Hashtbl.iter (fun n t -> match t with TAlias a -> ignore (force_alias n a (A.pos_of a.abody)) | TDone _ -> ()) ns.ntypes)
    ns_list;
  (* ---- stage A: declarations, implementations, annotated and plain definitions ---- *)
  let next_id = ref 0 in
  let user_insts = ref [] in
  let ns_items =
    List.map
      (fun (ns, (x : Desugar.xns)) ->
        cur_ns := Some ns;
        let out = ref [] in
        let anns = Hashtbl.create 8 and defs = Hashtbl.create 8 in
        List.iter
          (function
            | Desugar.XAnn (n, ty, pos, cons) ->
                if Hashtbl.mem anns n then type_err pos (Msg.p "E0440" "`%s` has two type annotations" n);
                Hashtbl.replace anns n (annotation_scheme ty, pos, cons)
            | Desugar.XDef (n, rhs, pos) ->
                (match Hashtbl.find_opt ns.ndefs n with
                | Some (GGroup _) ->
                    type_err pos (Msg.p "E0505" "`%s` is declared with a hole, so write its implementations as `%s @Type: ...`" n n)
                | _ -> ());
                if Hashtbl.mem defs n then type_err pos (Msg.p "E0453" "in the namespace `%s`, `%s` is defined twice" (String.concat "." ns.npath) n);
                Hashtbl.replace defs n (rhs, pos)
            | _ -> ())
          x.xitems;
        Hashtbl.iter
          (fun n (_, pos, _) ->
            if not (Hashtbl.mem defs n) then
              type_err pos
                (Msg.p "E0451" "`%s` has a type annotation but no binding of its value (write the value as another binding `%s: ...`; a hole like `_a` in the type declares per-type implementations)" n n))
          anns;
        let add_instance n g rhs pos itype derived_info =
          (* orphan implementations are errors (A8-5) *)
          let ts =
            let m = mark () in
            let a, _, mapping = instantiate 1 g.gscheme in
            let b, _, _ = instantiate 1 { sty = itype; cons = [] } in
            (try unify a b with Unify_fail -> ());
            (* in the order the holes first appear in the declaration (A58) *)
            let hs = List.filter is_hole_var (gen_vars g.gscheme.sty) in
            let ts = List.filter_map (fun h -> Option.map (copy_type (fun _ -> None)) (List.assq_opt h mapping)) hs in
            rollback m;
            ts
          in
          let orphan =
            not ((match g.gns with Some dn -> is_prefix dn ns.npath | None -> false)
                 || List.exists (fun t -> match head_ns t with Some tn -> is_prefix tn ns.npath | None -> false) ts)
          in
          if orphan then
            type_err pos
              (Msg.p "E0506" "orphan implementation: `%s @%s` must be written in the namespace that defines `%s`, or in the one that declares `%s` (or inside them)"
                 n
                 (String.concat " @" (List.map (fun t -> let s = show_type t in if String.contains s ' ' && s.[0] <> '(' && s.[0] <> '[' then "(" ^ s ^ ")" else s) ts))
                 (String.concat "` or `" (List.map show_type ts)) n);
          overlap_check n (all_insts g) itype pos;
          let inst = new_instance g itype (new_slot ~name:(n ^ " @" ^ show_type itype) ()) (derived_info <> None) in
          if List.memq rhs !cond_rhs then conditional := (inst, g) :: !conditional;
          g.insts <- g.insts @ [ inst ];
          user_insts := inst :: !user_insts;
          out := IInst { ii_rhs = rhs; ii_ns = ns; ii_inst = inst; ii_name = n } :: !out
        in
        List.iter
          (function
            | Desugar.XDecl (n, _, _) -> (match Hashtbl.find_opt ns.ndefs n with Some (GGroup g) -> out := IDecl g :: !out | _ -> ())
            | Desugar.XImpl (n, ty, rhs, pos, derived_info) when String.contains n '.' && not (has_prefix prelude_prefix n) ->
                (* a full name on the left (A71): the name declared in another namespace (or the initial environment) *)
                let shown = if has_prefix root_prefix n then drop_prefix root_prefix n else n in
                let g =
                  match resolve_value_full ~pos n with
                  | Some (_, Some (f, q)) when private_violation f q n ->
                      type_err pos (Msg.p "E0445" "`%s` is a private name (it starts with `_`) and cannot be referenced from outside the namespace `%s`" shown (String.concat "." f.npath))
                  | Some (GGroup g, _) -> base_group g
                  | Some _ ->
                      let last = match String.rindex_opt shown '.' with Some k -> String.sub shown (k + 1) (String.length shown - k - 1) | None -> shown in
                      type_err pos (Msg.p "E0477" "`%s` is not a name with per-type implementations (declare it with a hole, like `%s: _a -> Text`)" shown last)
                  | None -> type_err pos (Msg.p "E0447" "the name `%s` is not defined" shown)
                in
                let is_cond = List.memq rhs !Desugar.derived_compare in
                let rhs = nexp [] rhs in
                if is_cond then cond_rhs := rhs :: !cond_rhs;
                add_instance shown g rhs pos (impl_type g ty pos) derived_info
            | Desugar.XImpl (n, ty, rhs, pos, derived_info) ->
                let g =
                  match Hashtbl.find_opt ns.ndefs n with
                  | Some (GGroup g) -> base_group g
                  | _ -> (
                      match outer_entry ns n with
                      | Some (GGroup g) -> base_group g
                      | _ ->
                          type_err pos
                            (Msg.p "E0477" "`%s` is not a name with per-type implementations (declare it with a hole, like `%s: _a -> Text`)" n n))
                in
                let is_cond = List.memq rhs !Desugar.derived_compare in
                let rhs = nexp [] rhs in
                if is_cond then cond_rhs := rhs :: !cond_rhs;
                add_instance n g rhs pos (impl_type g ty pos) derived_info
            | Desugar.XDef (n, rhs, pos) -> (
                let gen = List.memq rhs !Desugar.generated in
                let rhs' =
                  match Hashtbl.find_opt anns n with
                  | Some (a, _, _) when has_inside a.sty -> nexp [] (coerce_sites rhs)
                  | _ -> nexp [] rhs
                in
                (match outer_entry ns n with Some e when n.[0] <> '#' -> warn_hides_entry n pos (Some e) | _ -> ());
                match Hashtbl.find_opt anns n with
                | Some (a, _, cons) ->
                    Hashtbl.replace ns.ndefs n (GAnn a);
                    out := IPoly { po_name = n; po_ann = a; po_cons = cons; po_rhs = rhs'; po_ns = ns; po_slot = new_slot ~name:(String.concat "." (ns.npath @ [ n ])) (); po_gen = gen; po_def = None } :: !out
                | None ->
                    Hashtbl.replace ns.ndefs n GPending;
                    incr next_id;
                    out := IPlain { pl_name = n; pl_rhs = rhs'; pl_pos = pos; pl_ns = ns; pl_slot = new_slot ~name:(String.concat "." (ns.npath @ [ n ])) (); pl_id = !next_id; pl_gen = gen; pl_def = None } :: !out)
            | _ -> ())
          x.xitems;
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
    close_rows (List.map (fun (_, _, t, _) -> t) results @ List.map snd deferred);
    List.iter (fun (_, _, t, _) -> generalize t 0) results;
    List.iter
      (fun (g, ct) ->
        if List.exists (fun v -> v.level <> generic) (free_vars ct) then
          type_err (List.hd group).pl_pos
            (Msg.p "E0468" "`%s`: the type `%s` is ambiguous, so no implementation can be selected (write `%s @Type` to choose one)" g.gname (show_type ct) (short_group_name g.gname)))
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
  (* compared between rounds; a fingerprint rather than the printed types, which can be exponentially long (C4) *)
  let signature () =
    let one s =
      let st = new_sig_state () in
      let r = type_sig st s.sty in
      let cs = List.map (fun (g, ct) -> g.gname ^ ":" ^ string_of_int (type_sig st ct)) s.cons in
      Buffer.contents st.sbuf ^ "|" ^ string_of_int r ^ "|" ^ String.concat "," cs
    in
    List.map (fun p -> match p.pl_def with Some g -> one g.gsch | None -> "") plains
    @ List.map (fun p -> match p.po_def with Some g -> one g.gsch | None -> "") polys
    @ List.map (fun i -> one i.ischeme) !user_insts
  in
  let rec iterate k prev =
    List.iter process_plains plain_sccs;
    List.iter
      (fun p ->
        cur_ns := Some p.po_ns;
        let g =
          infer_poly ~poly_rec:true ~declared:p.po_cons p.po_name (full_name p.po_ns.npath p.po_name) p.po_ann p.po_rhs p.po_slot (fun e ->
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
  (* ---- non-function values on a cycle of references (A1) ---- *)
  let nodes = Hashtbl.create 64 in
  let node_list = ref [] in
  List.iter
    (function
      | IPlain p -> (match p.pl_def with Some g -> Hashtbl.replace nodes (p.pl_ns.npath, p.pl_name) (p.pl_ns, p.pl_rhs, p.pl_pos, g) | None -> ())
      | IPoly p -> (match p.po_def with Some g -> Hashtbl.replace nodes (p.po_ns.npath, p.po_name) (p.po_ns, p.po_rhs, A.pos_of p.po_rhs, g) | None -> ())
      | _ -> ())
    all_items;
  Hashtbl.iter (fun k _ -> node_list := k :: !node_list) nodes;
  let keys = Array.of_list !node_list in
  let index = Hashtbl.create 64 in
  Array.iteri (fun i k -> Hashtbl.replace index k i) keys;
  let succ i =
    let ns, rhs, _, _ = Hashtbl.find nodes keys.(i) in
    let get ns n = if Hashtbl.mem nodes (ns.npath, n) then Some () else None in
    List.filter_map
      (fun n -> match lookup_name get ns n with Some (f, (), _) -> Hashtbl.find_opt index (f.npath, (match String.rindex_opt n '.' with Some k -> String.sub n (k + 1) (String.length n - k - 1) | None -> n)) | None -> None)
      (free_names [] rhs [])
  in
  List.iter
    (fun comp ->
      let cyclic = match comp with [ j ] -> List.mem j (succ j) | _ -> true in
      if cyclic then
        List.iter
          (fun j ->
            let _, rhs, pos, _ = Hashtbl.find nodes keys.(j) in
            if not (self_ref_ok rhs) then self_ref_error pos (snd keys.(j)))
          comp)
    (sccs (List.init (Array.length keys) Fun.id) succ);
  (* ---- records: collecting tests, check output, printing values ---- *)
  user_defs := [];
  report := [];
  (* ns_items are in the same order as ns_list *)
  List.iter2
    (fun (ns, items) (_, x) ->
      List.iter (function Desugar.XType (n, _, _) -> report := (full_name ns.npath n, "Type") :: !report | _ -> ()) x.Desugar.xitems;
      List.iter
        (function
          | IPlain { pl_def = Some g; pl_gen = gen; _ } | IPoly { po_def = Some g; po_gen = gen; _ } when not (String.contains g.name '#') ->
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
  (* ---- the entry (A20-1): `Io a` is run; otherwise a type with `inspect` is printed ---- *)
  let main =
    match entry with
    | None -> None
    | Some (entry, epos) ->
        let parts = String.split_on_char '.' entry in
        let rec go ns = function
          | [ x ] -> (match Hashtbl.find_opt ns.ndefs x with Some (GDef g) -> Some g | _ -> None)
          | x :: r -> (match Hashtbl.find_opt ns.nchildren x with Some ns -> go ns r | None -> None)
          | [] -> None
        in
        match go !root parts with
        | Some g -> Some (entry, epos, g)
        | None -> type_err epos (Msg.p "E0458" "the entry `%s` is not defined (write the full name, like `Main.main`)" entry)
  in
  let main_ty, main_code, inspect_code =
    match main with
    | None ->
        if need_main then
          raise (Error (Type_err, Msg.p "E0457" "there is no entry to run (write `project { entry: Main.main, },`)", None));
        (None, None, None)
    | Some (entry, epos, g) ->
        if g.gsch.cons <> [] then
          type_err epos
            (Msg.p "E0459" "type variables remain in the entry `%s`, so implementations cannot be selected (required: %s)" entry (cons_text g.gsch));
        let t, _, _ = instantiate 0 g.gsch in
        (* the definition of the entry, where errors about its effects point (not at `entry:` in project { }) *)
        let dpos =
          match List.find_opt (fun p -> match p.pl_def with Some g' -> g' == g | None -> false) plains with
          | Some p -> p.pl_pos
          | None -> (
              match List.find_opt (fun p -> match p.po_def with Some g' -> g' == g | None -> false) polys with
              | Some p -> A.pos_of p.po_rhs
              | None -> epos)
        in
        (* an Eff entry: effects other than Io must be handled (A43-13) *)
        let is_io =
          match prune t with
          | TCon (d, [ row; _ ]) when d == d_eff ->
              let labels, tail = row_items row in
              (match prune tail with TVar _ -> (try unify tail TEmpty with Unify_fail -> ()) | _ -> ());
              (match List.find_opt (fun l -> match prune l with TCon (e, _) -> e != d_io_eff | _ -> true) labels with
              | Some l ->
                  type_err dpos
                    (Msg.p "E0540" "the entry `%s` can raise the effect `%s`, which is not handled (handle it with `handle`, such as `Fail.catch`)" entry (show_type l))
              | None -> ());
              (match prune tail with TEmpty -> () | _ -> type_err dpos (Msg.p "E0541" "the effects of the entry `%s` are not known (write its type, like `%s: Io Unit`)" entry entry));
              true
          | _ -> false
        in
        let inspect_code =
          if is_io then None
          else
            let saved = !warnings in
            try
              begin_def ();
              cur_ns := Some !root;
              let pos = { src = Errors.make_source "<main>" ""; off = 0 } in
              let _, code = infer (A.App (A.Var ("#prelude.inspect", pos), [ A.Var ("#root." ^ entry, pos) ], pos)) in
              resolve_apps ();
              ignore (solve !pending (fun _ -> false) None);
              end_def ();
              Some (Optimize.code (R.Enter code))
            with Error _ -> end_def (); warnings := saved; None
        in
        (* N102: a type that is not decided (E0460) and a decided type without `inspect` (E0545) have different codes *)
        let rec undecided t =
          match prune t with
          | TVar _ -> true
          | TCon (_, args) -> List.exists undecided args
          | TApp (a, b) | TFun (a, b) | TExt (a, b) -> undecided a || undecided b
          | _ -> false
        in
        if (not is_io) && inspect_code = None then begin
          match prune t with
          | TFun _ -> type_err epos (Msg.p "E0545" "the entry `%s` has the type `%s`, which is neither `Eff {Io} a` nor a type with `inspect`" entry (show_type t))
          | _ when undecided t ->
              type_err epos
                (Msg.p "E0460" "the type `%s` of the entry `%s` is not decided, so it cannot be printed (write a type annotation or `@`)" (show_type t) entry)
          | _ -> type_err epos (Msg.p "E0545" "the entry `%s` has the type `%s`, which is neither `Eff {Io} a` nor a type with `inspect`" entry (show_type t))
        end;
        (Some t, Some (R.Global g.slot), inspect_code)
  in
  cur_ns := None;
  let codes = Array.init !ncodes (fun k -> match !codes.(k) with Some c -> Optimize.code c | None -> R.Enter (R.lit (R.VInt Z.zero))) in
  { main_ty; main_code; inspect_code; all_codes = codes }
