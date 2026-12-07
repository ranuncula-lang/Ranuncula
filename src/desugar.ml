(* Sugar expansion (reference "Syntactic sugar")

   Syntax stage: right after parsing, rewrite the syntax tree into plain syntax.
   #list #array #pipe #pipef #then #( ) #ns #sum #derive and replacing #as aliases are done here.
   Sugars of the name resolution stage (#case #new #copy and destructuring bindings) are kept; the type checker expands them while resolving names.
   Expansion goes from the inside out, and parts made by expansion get the position of the sugar. *)
open Errors
open Parser

(* names starting with an ASCII lowercase letter (named arguments, #sum constructors and fields, #as aliases) *)
let starts_lower n = n <> "" && n.[0] >= 'a' && n.[0] <= 'z'
let starts_upper n = n <> "" && n.[0] >= 'A' && n.[0] <= 'Z'

(* Names inserted by expansion point to the initial environment, unaffected by user bindings (reference "Expansion stages").
   `#` is not part of identifiers, so users cannot define these names *)
let prelude name pos = Var ("#prelude." ^ name, pos)

(* full name from root (no relative lookup) *)
let rooted name pos = Var ("#root." ^ name, pos)

(* right side of types defined with #sum and display names of their constructors (used for printing values) *)
let sum_ctors : (expr * string list) list ref = ref []

(* right sides of constructors and accessors defined automatically by #sum (excluded from test collection) *)
let generated : expr list ref = ref []

(* warnings of the syntax stage *)
let warnings : (pos * Msg.t) list ref = ref []

(* full names of accessors not created (fields not shared; used for hints in errors) *)
let uncommon_fields : string list ref = ref []

(* full names of user namespaces (used to check the target of #as) *)
let user_namespaces : string list ref = ref []

let initial_namespaces = [ "num"; "float"; "text"; "bytes"; "array"; "list"; "map"; "set"; "maybe"; "result"; "math"; "io"; "path"; "random"; "regex"; "debug"; "test"; "run"; "pair" ]

let list_chunk = 64

let list_of pos items =
  (* each cons gets the element's position (to report type errors at that element) *)
  let conses pos items = List.fold_right (fun x acc -> App (prelude "cons" (pos_of x), [ x; acc ], pos_of x)) items (prelude "nil" pos) in
  if List.compare_length_with items list_chunk <= 0 then conses pos items
  else begin
    (* Long lists: nesting cons makes the depth proportional to the number of elements, which exhausts the stack in checking and translation.
       Build runs of list_chunk conses and repeatedly join list_chunk of them with the internal #list.concat
       (the nesting depth is list_chunk × log n / log list_chunk; the value equals the cons chain) *)
    let rec groups acc cur k = function
      | [] -> List.rev (if cur = [] then acc else List.rev cur :: acc)
      | x :: r -> if k = list_chunk then groups (List.rev cur :: acc) [ x ] 1 r else groups acc (x :: cur) (k + 1) r
    in
    let first g = pos_of (List.hd g) in
    let rec up = function
      | [ e ] -> e
      | es -> up (List.map (fun g -> App (prelude "#list.concat" (first g), [ conses (first g) g ], first g)) (groups [] [] 0 es))
    in
    up (List.map (fun g -> conses (first g) g) (groups [] [] 0 items))
  end

(* ---- #as aliases ---- *)
(* alias table: alias -> replacement (#root.namespace or #prelude.namespace) *)
let alias_target target pos =
  if String.contains target '.' && String.length target > 0 && target.[0] = '#' then
    syntax_err pos (Msg.p "E0301" "invalid namespace name in `#as`");
  if List.mem target !user_namespaces then "#root." ^ target
  else if List.mem target initial_namespaces then "#prelude." ^ target
  else syntax_err pos (Msg.p "E0302" "the target of `#as`, `%s`, is not a namespace (write the full name from the root)" target)

let check_alias_name alias pos =
  if not (starts_lower alias) || String.contains alias '.' then
    syntax_err pos (Msg.p "E0303" "the alias `%s` must start with a lowercase ASCII letter and must not contain `.`" alias);
  let roots = List.filter (fun n -> not (String.contains n '.')) !user_namespaces in
  if List.mem alias roots || List.mem alias initial_namespaces then
    warnings := (pos, Msg.p "W0006" "the alias `%s` hides the namespace with the same name (`%s.x` refers to names through the alias)" alias alias) :: !warnings

(* replace a name starting with an alias with the name in the original namespace *)
let apply_alias al name =
  match String.index_opt name '.' with
  | Some k when k > 0 -> (
      let first = String.sub name 0 k in
      match List.assoc_opt first al with Some repl -> repl ^ String.sub name k (String.length name - k) | None -> name)
  | _ -> name

(* ---- #map (reference "#map: map literals"): map.from-list #list((pair k v)...) ---- *)
let num_text = function NNum q -> Rat.to_string q | NFloat f -> Printf.sprintf "%h" f

(* key for detecting literals of the same value, and its display (1 and 0x1, "a" and "\u{61}" are the same) *)
let literal_key = function
  | Num (NNum q, _) -> Some ("i" ^ Rat.to_string q, Num.to_text q)
  | Num (NFloat f, _) when not (Float.is_nan f) -> Some ("f" ^ num_text (NFloat f), Prims.float_show f)
  | Str (t, _) -> Some ("s" ^ t, Prims.quote_text t)
  | _ -> None

let expand_map ex items p =
  let seen = Hashtbl.create 8 in
  let pairs =
    List.map
      (fun (item, multi) ->
        match item with
        | App (k, [ v ], ip) when multi ->
            (* keys that are literals of the same value are an error (1 and 0x1, "a" and "\u{61}" are the same) *)
            (match literal_key k with
            | Some (key, shown) ->
                if Hashtbl.mem seen key then
                  syntax_err (pos_of k) (Msg.p "E0304" "the key %s appears twice in `#map` (literal keys with the same value are not allowed)" shown);
                Hashtbl.replace seen key ()
            | None -> ());
            App (prelude "pair" ip, [ ex k; ex v ], ip)
        | App (_, _ :: _ :: _, ip) when multi ->
            syntax_err ip (Msg.p "E0305" "each `#map` entry must contain exactly two atoms, a key and a value")
        | e -> syntax_err (pos_of e) (Msg.p "E0306" "write each `#map` entry as two atoms in parentheses, like `(key value)`"))
      items
  in
  App (prelude "map.from-list" p, [ list_of p pairs ], p)

(* ---- #set (reference "#set: set literals"): set.from-list #list(e...) ---- *)
let expand_set ex items p =
  let seen = Hashtbl.create 8 in
  List.iter
    (fun (e, _) ->
      match literal_key e with
      | Some (key, shown) ->
          if Hashtbl.mem seen key then
            syntax_err (pos_of e) (Msg.p "E0307" "the element %s appears twice in `#set` (literal elements with the same value are not allowed)" shown);
          Hashtbl.replace seen key ()
      | None -> ())
    items;
  App (prelude "set.from-list" p, [ list_of p (List.map (fun (x, _) -> ex x) items) ], p)

(* ---- #fmt (reference "#fmt: string interpolation") ----
   `{` and `}` are judged by the characters written in the source (the escape \u{7B} is an ordinary character), so
   the string literal is re-read from the source. Errors are reported at positions inside the string *)
type fmt_part = FText of string * pos | FName of string * pos

let fmt_parts (sp : pos) =
  let t = sp.src.text in
  let n = String.length t in
  let at off = { sp with off } in
  let parts = ref [] and buf = Buffer.create 16 and buf_start = ref (sp.off + 1) in
  let flush () =
    if Buffer.length buf > 0 then parts := FText (Buffer.contents buf, at !buf_start) :: !parts;
    Buffer.clear buf
  in
  let is_name_char c = not (Lexer.is_space c || Lexer.is_sym c || c = '"' || c = '{' || c = '}') in
  let rec go i =
    if i >= n then syntax_err sp (Msg.p "E0102" "unterminated string literal")
    else
      match t.[i] with
      | '"' -> flush (); i
      | '\\' ->
          (* escapes are interpreted as in ordinary string literals (already validated by the lexer) *)
          if Buffer.length buf = 0 then buf_start := i;
          (match t.[i + 1] with
          | 'n' -> Buffer.add_char buf '\n'; go (i + 2)
          | 't' -> Buffer.add_char buf '\t'; go (i + 2)
          | '"' -> Buffer.add_char buf '"'; go (i + 2)
          | '\\' -> Buffer.add_char buf '\\'; go (i + 2)
          | _ ->
              let k = String.index_from t (i + 3) '}' in
              Buffer.add_utf_8_uchar buf (Uchar.of_int (int_of_string ("0x" ^ String.sub t (i + 3) (k - i - 3))));
              go (k + 1))
      | '{' when i + 1 < n && t.[i + 1] = '{' -> if Buffer.length buf = 0 then buf_start := i; Buffer.add_char buf '{'; go (i + 2)
      | '}' when i + 1 < n && t.[i + 1] = '}' -> if Buffer.length buf = 0 then buf_start := i; Buffer.add_char buf '}'; go (i + 2)
      | '}' -> syntax_err (at i) (Msg.p "E0308" "the `}` in `#fmt` has no matching `{` (write a literal `}` as `}}`)")
      | '{' ->
          flush ();
          let j = ref (i + 1) in
          while !j < n && is_name_char t.[!j] && t.[!j] <> ';' do incr j done;
          let name = String.sub t (i + 1) (!j - i - 1) in
          let close_or_err () =
            if !j >= n || t.[!j] = '"' then syntax_err (at i) (Msg.p "E0309" "unclosed `{` in `#fmt`")
            else if t.[!j] <> '}' then
              syntax_err (at !j) (Msg.p "E0310" "`{ }` in `#fmt` can contain only a single name (no function application or spaces)")
          in
          if name = "" then (
            if !j < n && t.[!j] = '}' then syntax_err (at i) (Msg.p "E0311" "no name inside `{ }` in `#fmt`");
            if !j >= n || t.[!j] = '"' then syntax_err (at i) (Msg.p "E0309" "unclosed `{` in `#fmt`");
            syntax_err (at i) (Msg.p "E0312" "no name after `{` in `#fmt`"));
          close_or_err ();
          let np = at (i + 1) in
          let c = name.[0] in
          if Lexer.is_digit c || ((c = '~' || c = '-') && String.length name > 1 && Lexer.is_digit name.[1]) then
            syntax_err np (Msg.p "E0313" "a literal cannot appear inside `{ }` in `#fmt` (write a name)");
          Lexer.check_invisible sp.src (i + 1) !j;
          if c = '%' && not (Lexer.valid_pct name) then
            syntax_err np (Msg.p "E0109" "`%s`: a token starting with `%%` must have the form `%%n` (a decimal number without a leading 0)" name);
          if name = "_" then syntax_err np (Msg.p "E0314" "`_` cannot appear inside `{ }` in `#fmt` (write a name)");
          if starts_upper name then syntax_err np (Msg.p "E0315" "a type name cannot appear inside `{ }` in `#fmt` (write a value name)");
          parts := FName (name, np) :: !parts;
          buf_start := !j + 1;
          go (!j + 1)
      | _ -> if Buffer.length buf = 0 then buf_start := i; Buffer.add_char buf t.[i]; go (i + 1)
  in
  ignore (go (sp.off + 1));
  List.rev !parts

let expand_fmt items p =
  match items with
  | [ (Str (_, sp), _) ] -> (
      let parts = fmt_parts sp in
      let piece = function
        | FText (x, xp) -> Str (x, xp)
        | FName (n, np) -> App (prelude "display" np, [ Var (n, np) ], np)
      in
      (* join the string parts and display name from the left with text.concat *)
      match parts with
      | [] -> Str ("", sp)
      | [ FText (x, _) ] -> Str (x, sp)
      | first :: rest -> List.fold_left (fun acc x -> App (prelude "text.concat" p, [ acc; piece x ], p)) (piece first) rest)
  | _ -> syntax_err p (Msg.p "E0316" "`#fmt` takes exactly one string literal")

let rec expand ?(al = []) e =
  let ex = expand ~al in
  match e with
  | Var (n, p) -> Var (apply_alias al n, p)
  | Num _ | Str _ -> e
  | App (f, args, p) -> App (ex f, List.map ex args, p)
  | Bind (n, rhs, body, p) -> Bind (n, ex rhs, ex body, p)
  | Lam (types, body, p) -> expand_lambda ~al types body p
  | SLam (n, body, p) -> SLam (n, ex body, p)
  | SumDef (_, _, p) -> syntax_err p (Msg.p "E0317" "`#sum` can only appear directly inside a namespace")
  | DeriveDef (_, _, p) -> syntax_err p (Msg.p "E0318" "`#derive` can only appear directly inside a namespace")
  | AsBind (target, tp, alias, body, _) ->
      check_alias_name alias tp;
      let repl = alias_target target tp in
      expand ~al:((alias, repl) :: al) body
  | Case (v, arms, p) -> Case (ex v, List.map (fun a -> { a with pat = List.map ex a.pat; body = ex a.body }) arms, p)
  | Destr (pat, rhs, body, p) -> Destr (List.map ex pat, ex rhs, ex body, p)
  | Sugar (None, _, p) -> syntax_err p (Msg.p "E0319" "an unnamed `#( ... )` cannot be used here (it is only for named arguments after `\\`)")
  | Sugar (Some ("pipe" | "pipef" as name), items, p) -> (
      (* the kind of a stage is decided by its form before expansion (reference "#pipe and #pipef") *)
      let first = name = "pipef" in
      let stage prev (st, inserting) =
        match st with
        | App (f, args, sp) when inserting ->
            (* an application of 2 or more atoms in brackets: insert the previous result *)
            let f = ex f and args = List.map ex args in
            if first then App (f, prev :: args, sp) else App (f, args @ [ prev ], sp)
        | _ -> App (ex st, [ prev ], pos_of st) (* otherwise: apply the stage as a function *)
      in
      match items with
      | [] -> syntax_err p (Msg.p "E0320" "`#%s` needs an initial value" name)
      | (init, _) :: stages -> List.fold_left stage (ex init) stages)
  | Sugar (Some "then", items, p) -> (
      (* reference "#then": join the stages from the left with result.then *)
      match List.map (fun (x, _) -> ex x) items with
      | [] -> syntax_err p (Msg.p "E0321" "`#then` needs a first value")
      | r :: stages -> List.fold_left (fun acc st -> App (prelude "result.then" (pos_of st), [ acc; st ], pos_of st)) r stages)
  | Sugar (Some "io", items, p) -> (
      (* reference "#io": join the stages from the left with io.then *)
      match List.map (fun (x, _) -> ex x) items with
      | [] -> syntax_err p (Msg.p "E0322" "`#io` needs a first value")
      | r :: stages -> List.fold_left (fun acc st -> App (prelude "io.then" (pos_of st), [ acc; st ], pos_of st)) r stages)
  | Sugar (Some "re", items, p) -> (
      (* reference "#re": checked at the syntax stage with the standard extension's compile *)
      match items with
      | [ (Str (pat, sp), _) ] -> (
          match Extern.regex_error pat with
          | Some m -> syntax_err sp (Msg.p "E0323" "invalid regular expression (invalid-regex): %s" m)
          | None -> App (prelude "#regex.checked" p, [ Str (pat, sp) ], p))
      | _ -> syntax_err p (Msg.p "E0324" "`#re` takes exactly one string literal"))
  | Sugar (Some "map", items, p) -> expand_map ex items p
  | Sugar (Some "set", items, p) -> expand_set ex items p
  | Sugar (Some "bytes", items, p) ->
      (* reference "#bytes" (D64): elements are integer literals from 0 to 255. Expands to bytes.of-list #list(n...) *)
      List.iter
        (fun (e, _) ->
          match e with
          | Num (NNum q, _) when Num.is_int q && Z.sign q.num >= 0 && Z.leq q.num (Z.of_int 255) -> ()
          | Num (NNum q, np) -> syntax_err np (Msg.p "E0325" "the `#bytes` element %s is not an integer from 0 to 255" (Num.to_text q))
          | e -> syntax_err (pos_of e) (Msg.p "E0326" "`#bytes` elements must be integer literals from 0 to 255"))
        items;
      App (prelude "bytes.of-list" p, [ list_of p (List.map fst items) ], p)
  | Sugar (Some "fmt", items, p) -> expand_fmt items p
  | Sugar (Some ("new" | "copy" as name), items, p) ->
      (* expanded at the name resolution stage *)
      Sugar (Some name, List.map (fun (x, b) -> (ex x, b)) items, p)
  | Sugar (Some name, items, p) -> (
      let items = List.map (fun (x, _) -> ex x) items in
      match name with
      | "list" -> list_of p items
      | "array" -> App (prelude "array.of-list" p, [ list_of p items ], p)
      | _ ->
          syntax_err p
            (Msg.p "E0327" "there is no sugar `#%s` (available: #list #array #map #set #bytes #pipe #pipef #then #io #re #fmt #case #new #copy)" name))

(* #(name types...) after \ is one named argument *)
and expand_lambda ~al types body p =
  let named = ref [] in
  let types =
    List.mapi
      (fun i t ->
        match t with
        | Sugar (None, (Var (n, np), _) :: _, _) when String.contains n '.' ->
            syntax_err np (Msg.p "E0328" "the named argument `%s` must not contain `.`" n)
        | Sugar (None, (Var (n, np), _) :: rest, sp) when starts_lower n && rest <> [] ->
            named := (n, np, i + 1) :: !named;
            let ty =
              match List.map (fun (x, _) -> expand ~al x) rest with
              | [ x ] -> x
              | f :: args -> App (f, args, sp)
              | [] -> assert false
            in
            ty
        | Sugar (None, [ (Var (n, np), _) ], _) when starts_lower n ->
            syntax_err np (Msg.p "E0329" "the named argument `%s` has no type (write `#(%s _)` to let it be inferred)" n n)
        | Sugar (None, (Var (n, np), _) :: _, _) ->
            syntax_err np (Msg.p "E0330" "the named argument `%s` must start with a lowercase ASCII letter" n)
        | Sugar (None, _, sp) -> syntax_err sp (Msg.p "E0331" "write a named argument as `#(name Type)`")
        | t -> expand ~al t)
      types
  in
  let body =
    List.fold_left (fun acc (n, np, k) -> Bind (n, Var ("%" ^ string_of_int k, np), acc, np)) (expand ~al body) !named
  in
  Lam (types, body, p)

(* ---- #sum ---- *)

(* information on types defined with #sum. The key is the full name from root (prelude types use just the name) *)
type sum_info = {
  si_full : string; (* full name of the type *)
  si_path : string list option; (* namespace of the definition (None for the prelude) *)
  si_nparams : int;
  si_ctors : (string * expr list * string list option) list; (* display name, field types, field names *)
}

let sum_table : (string, sum_info) Hashtbl.t = Hashtbl.create 16

(* right sides of instances made by #derive and their type information (used for orphan checks and warnings) *)
let derived : (expr * sum_info) list ref = ref []

(* right side of the compare instance made by #derive(T <) (not made if a field type has no compare) *)
let derived_compare : expr list ref = ref []

(* #extern declarations: index -> (type expression, module file, function name, name, position). The value is looked up by the name #extern:index *)
let externs : (int * (expr * string * string * string * pos)) list ref = ref []

let reset () =
  externs := [];
  sum_ctors := [];
  generated := [];
  derived := [];
  derived_compare := [];
  warnings := [];
  uncommon_fields := [];
  user_namespaces := [];
  Hashtbl.reset sum_table

let full_name path n = match path with None | Some [] -> n | Some ps -> String.concat "." (ps @ [ n ])
let tvar k = if k <= 26 then String.make 1 (Char.chr (96 + k)) else "t" ^ string_of_int k
let holes k pos = List.init k (fun _ -> Var ("_", pos))
let pct k pos = Var ("%" ^ string_of_int k, pos)

(* names by which expanded code refers to types and constructors (unaffected by user bindings) *)
let ref_name path n pos = match path with None -> prelude n pos | Some ps -> rooted (String.concat "." (ps @ [ n ])) pos

(* constructor fields: named (name types...) or types only *)
let split_fields (c, cp, fs) =
  let named =
    List.map
      (function
        | App (Var (n, np), ts, ap) when starts_lower n ->
            let ty = match ts with [ t ] -> t | f :: args -> App (f, args, ap) | [] -> assert false in
            Some (n, np, ty)
        | Var (n, np) when starts_lower n ->
            syntax_err np (Msg.p "E0332" "the named field `%s` has no type" n)
        | _ -> None)
      fs
  in
  if List.for_all (fun x -> x <> None) named && named <> [] then begin
    let names = List.map (function Some (n, _, _) -> n | None -> assert false) named in
    let seen = Hashtbl.create 8 in
    List.iter
      (function
        | Some (n, np, _) ->
            if String.contains n '.' then syntax_err np (Msg.p "E0333" "the field name `%s` must not contain `.`" n);
            if Hashtbl.mem seen n then syntax_err np (Msg.p "E0334" "duplicate field name `%s`" n);
            Hashtbl.replace seen n ()
        | None -> ())
      named;
    (c, cp, List.map (function Some (_, _, t) -> t | None -> assert false) named, Some names)
  end
  else if List.exists (fun x -> x <> None) named then
    syntax_err cp (Msg.p "E0335" "named and unnamed fields cannot be mixed in the constructor `%s`" c)
  else (c, cp, fs, None)

let check_sum (d : sum_def) p =
  if not (starts_upper d.sname) then syntax_err d.sname_pos (Msg.p "E0336" "the type name in `#sum` must start with an uppercase letter");
  if d.sctors = [] then syntax_err p (Msg.p "E0337" "`#sum` needs at least one constructor");
  let seen = Hashtbl.create 8 in
  List.iter
    (fun (c, cp, _) ->
      (* internal names starting with `#` can only be written in the prelude (Map's constructor; users cannot split it with #case) *)
      if not (starts_lower c || (String.length c > 1 && c.[0] = '#')) then
        syntax_err cp (Msg.p "E0338" "the constructor name `%s` must start with a lowercase ASCII letter" c);
      if String.contains c '.' then syntax_err cp (Msg.p "E0339" "the constructor name `%s` must not contain `.`" c);
      if Hashtbl.mem seen c then syntax_err cp (Msg.p "E0340" "duplicate constructor name `%s`" c);
      Hashtbl.replace seen c ())
    d.sctors

let register_sum ~path (d : sum_def) =
  let key = full_name path d.sname in
  Hashtbl.replace sum_table key
    { si_full = key; si_path = path;
      si_nparams = (match d.sparams with Some ps -> List.length ps | None -> 0);
      si_ctors = List.map (fun c -> let n, _, fs, names = split_fields c in (full_name path n, fs, names)) d.sctors }

(* whether they are the same written type (positions are ignored) *)
let rec same_ast a b =
  match (a, b) with
  | Var (x, _), Var (y, _) -> x = y
  | App (f, xs, _), App (g, ys, _) -> same_ast f g && List.length xs = List.length ys && List.for_all2 same_ast xs ys
  | _ -> false

(* Expansion of #sum (reference "#sum: defining sum types").
   Returns the list of bindings (name, right side, position) and the namespaces for accessors (constructor name, bindings) *)
let expand_sum ~path (d : sum_def) p =
  check_sum d p;
  let ctors = List.map split_fields d.sctors in
  (* 1. the type definition *)
  let fields_of (_, cp, fs, _) = if fs = [] then Var ("Fields", cp) else App (Var ("Fields", cp), fs, cp) in
  let sum = App (Var ("Sum", p), List.map fields_of ctors, p) in
  let rhs = match d.sparams with Some ps -> Lam (ps, sum, p) | None -> sum in
  sum_ctors := (rhs, List.map (fun (c, _, _, _) -> full_name path c) ctors) :: !sum_ctors;
  (* 2. type annotations and definitions of constructors. Each %k referring to a type argument is replaced with a distinct type variable *)
  let nparams = match d.sparams with Some ps -> List.length ps | None -> 0 in
  let rec subst e =
    match e with
    | Var (n, vp) when String.length n > 1 && n.[0] = '%' -> (
        match Numlit.saturating_nat (String.sub n 1 (String.length n - 1)) with
        | Some k when k >= 1 && k <= nparams -> Var (tvar k, vp)
        | _ -> e)
    | App (f, args, ap) -> App (subst f, List.map subst args, ap)
    | e -> e
  in
  let self_ty cp =
    let t = ref_name path d.sname cp in
    if nparams = 0 then t else App (t, List.init nparams (fun k -> Var (tvar (k + 1), cp)), cp)
  in
  let m = List.length ctors in
  let ctor_binds =
    List.concat
      (List.mapi
         (fun i (c, cp, fs, _) ->
           let n = List.length fs in
           let ann = if n = 0 then self_ty cp else App (Var ("->", cp), List.map subst fs @ [ self_ty cp ], cp) in
           (* the parts receiving values are named #f1 ..., which users cannot write *)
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
         ctors)
  in
  (* 3. accessors: made only if every constructor has a field of that name with the same type *)
  let all_named = List.filter_map (fun (_, _, fs, names) -> Option.map (fun ns -> List.combine ns fs) names) ctors in
  let field_names =
    List.sort_uniq compare (List.concat_map (fun (_, _, _, names) -> Option.value names ~default:[]) ctors)
  in
  let common f =
    List.length all_named = m
    && (match List.assoc_opt f (List.hd all_named) with
       | Some t0 -> List.for_all (fun fl -> match List.assoc_opt f fl with Some t -> same_ast t t0 | None -> false) all_named
       | None -> false)
  in
  let accessor f =
    let t0 = List.assoc f (List.hd all_named) in
    let ann = App (Var ("->", p), [ self_ty p; subst t0 ], p) in
    let arms =
      List.map
        (fun (c, cp, fs, names) ->
          let names = Option.get names in
          let pat = ref_name path c cp :: List.map (fun nm -> if nm = f then Var ("#x", cp) else Var ("_", cp)) names in
          ignore fs;
          { pat; body = Var ("#x", cp); arm_pos = cp })
        ctors
    in
    let def = Lam ([ Var ("_", p) ], Case (pct 1 p, arms, p), p) in
    generated := def :: !generated;
    [ (f, ann, p); (f, def, p) ]
  in
  let accessor_ns =
    List.filter_map
      (fun (c, _, _, names) ->
        match names with
        | None -> None
        | Some names ->
            List.iter
              (fun f -> if not (common f) then uncommon_fields := full_name path (c ^ "." ^ f) :: !uncommon_fields)
              names;
            Some (c, List.concat_map accessor (List.filter common field_names)))
      ctors
  in
  ((d.sname, rhs, d.sname_pos) :: ctor_binds, accessor_ns)

(* look up the type name of #derive: from inner namespaces outward, then the prelude. Dotted names are full names from root *)
let lookup_sum ~path (name, pos) =
  let name = if String.length name > 6 && String.sub name 0 6 = "#root." then String.sub name 6 (String.length name - 6) else name in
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
  | None -> syntax_err pos (Msg.p "E0341" "the type `%s` in `#derive` is not defined with `#sum`" name)

(* Expansion of #derive (reference "#derive: deriving instances"). Returns instances added to the prelude's = and show *)
let expand_derive ~al ~path (d : derive_def) p =
  let info = lookup_sum ~path (apply_alias al d.dtype, d.dtype_pos) in
  let v n = prelude n p in
  let str x = Str (x, p) in
  let app f args = App (f, args, p) in
  let plus a b = app (v "+") [ a; b ] in
  let self_ty () =
    let t = match info.si_path with None -> prelude info.si_full p | Some _ -> rooted info.si_full p in
    if info.si_nparams = 0 then t else App (t, List.init info.si_nparams (fun k -> Var (tvar (k + 1), p)), p)
  in
  (* types containing function types in fields cannot be derived (those through aliases are found by type checking) *)
  let rec has_fn = function
    | Var ("->", _) -> true
    | App (f, args, _) -> has_fn f || List.exists has_fn args
    | _ -> false
  in
  let ctors = info.si_ctors in
  let one (name, np) =
    if List.exists (fun (_, fs, _) -> List.exists has_fn fs) ctors then
      syntax_err np (Msg.p "E0342" "the type `%s` has a field of function type, so `%s` cannot be derived for it" info.si_full name);
    match name with
    | "show" ->
        let ann = App (Var ("->", p), [ Var ("a", p); Var ("Text", p) ], p) in
        let field j = app (v "#show-field") [ app (v "show") [ pct (j + 1) p ] ] in
        let arm (c, fs, names) =
          let n = List.length fs in
          if n = 0 then str c
          else
            match names with
            | Some names ->
                (* constructors with named fields use the #new form *)
                let parts = List.mapi (fun j f -> plus (str (" (" ^ f ^ " ")) (plus (field j) (str ")"))) names in
                let body = List.fold_left plus (str ("#new(" ^ c)) parts in
                Lam (holes n p, plus body (str ")"), p)
            | None ->
                let parts = List.init n field in
                let body = List.fold_left (fun acc x -> plus acc (plus (str " ") x)) (str c) parts in
                Lam (holes n p, body, p)
        in
        let def = Lam ([ self_ty () ], app (pct 1 p) (List.map arm ctors), p) in
        derived := (def, info) :: !derived;
        [ ("#prelude.show", ann, np); ("#prelude.show", def, np) ]
    | "=" ->
        let ann = App (Var ("->", p), [ Var ("a", p); Var ("a", p); Var ("Bool", p) ], p) in
        (* the i-th arm of the case analysis on x: analyze y, and if the constructor is the same, compare fields from first to last *)
        let arm i (_, fs, _) =
          let n = List.length fs in
          let xf j = Var ("#x" ^ string_of_int j, p) in
          let y_arms =
            List.mapi
              (fun j (_, gs, _) ->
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
        derived := (def, info) :: !derived;
        [ ("#prelude.=", ann, np); ("#prelude.=", def, np) ]
    | "<" ->
        (* order: compare constructors in definition order; if the same, compare fields from first to last (lexicographic) *)
        let gen fname ret lt gt eq chain =
          let ann = App (Var ("->", p), [ Var ("a", p); Var ("a", p); ret ], p) in
          let arm i (_, fs, _) =
            let n = List.length fs in
            let xf j = Var ("#x" ^ string_of_int j, p) in
            let y_arms =
              List.mapi
                (fun j (_, gs, _) ->
                  let k = List.length gs in
                  let const c = if k = 0 then c else Lam (holes k p, c, p) in
                  if j < i then const gt
                  else if j > i then const lt
                  else if k = 0 then eq
                  else
                    let cmps = List.init k (fun q -> app (v fname) [ xf (q + 1); pct (q + 1) p ]) in
                    Lam (holes k p, List.fold_right (fun c acc -> app (v chain) [ c; acc ]) cmps eq, p))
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
          let def = Lam ([ self_ty (); self_ty () ], Bind ("#xv", pct 1 p, Bind ("#y", pct 2 p, body, p), p), p) in
          derived := (def, info) :: !derived;
          (def, [ ("#prelude." ^ fname, ann, np); ("#prelude." ^ fname, def, np) ])
        in
        let some x = app (v "some") [ x ] in
        let maybe_order = App (prelude "Maybe" p, [ prelude "Order" p ], p) in
        let _, pc = gen "partial-compare" maybe_order (some (v "lt")) (some (v "gt")) (some (v "eq")) "#pc-then" in
        let cdef, c = gen "compare" (prelude "Order" p) (v "lt") (v "gt") (v "eq") "#c-then" in
        (* compare is made only if every concrete field type has a compare instance (decided by type checking) *)
        derived_compare := cdef :: !derived_compare;
        pc @ c
    | "display" ->
        (* return the same string as show (reference "display"; requires a show instance) *)
        let ann = App (Var ("->", p), [ Var ("a", p); Var ("Text", p) ], p) in
        let def = Lam ([ self_ty () ], app (v "show") [ pct 1 p ], p) in
        derived := (def, info) :: !derived;
        [ ("#prelude.display", ann, np); ("#prelude.display", def, np) ]
    | other -> syntax_err np (Msg.p "E0343" "`#derive` can only create `=`, `show`, `display` and `<` (not `%s`)" other)
  in
  List.concat_map one d.dnames

let rec binds_to_expr binds body =
  match binds with [] -> body | (n, rhs, p) :: rest -> Bind (n, rhs, binds_to_expr rest body, p)

(* expand field types first too (sugars from the inside out) *)
let expand_sum_fields ?(al = []) (d : sum_def) =
  { d with
    sparams = Option.map (List.map (expand ~al)) d.sparams;
    sctors = List.map (fun (c, cp, fs) -> (c, cp, List.map (expand ~al) fs)) d.sctors }

(* prelude: expand #sum and #derive in order, keeping the binding sequence (an expression) *)
let rec expand_program e =
  match e with
  | Bind (n, rhs, body, p) -> Bind (n, expand rhs, expand_program body, p)
  | SumDef (d, body, p) ->
      let d = expand_sum_fields d in
      register_sum ~path:None d;
      (* accessors are placed as names `c.f` in the namespace of the constructor name (run, pair, etc.) *)
      let binds, accs = expand_sum ~path:None d p in
      let accs = List.concat_map (fun (c, abinds) -> List.map (fun (f, r, bp) -> (c ^ "." ^ f, r, bp)) abinds) accs in
      binds_to_expr (binds @ accs) (expand_program body)
  | DeriveDef (d, body, p) -> binds_to_expr (expand_derive ~al:[] ~path:None d p) (expand_program body)
  | e -> expand e

(* namespaces (after expansion): binding sequences and nested namespaces *)
type xitem = XBind of string * expr * pos | XNs of xns | XDeprecated of string * pos * string
and xns = { xname : string; xpath : string list; xpos : pos; xitems : xitem list }

(* expand the namespaces of the source. #derive looks types up later, so register every #sum first *)
let expand_sources (nss : ns_def list) : xns list =
  (* namespace names and aliases per namespace *)
  let rec collect path (ns : ns_def) =
    let path = path @ [ ns.nsname ] in
    user_namespaces := String.concat "." path :: !user_namespaces;
    List.iter
      (function
        | ISum (d, _) ->
            List.iter
              (fun c -> match split_fields c with n, _, _, Some _ -> user_namespaces := String.concat "." (path @ [ n ]) :: !user_namespaces | _ -> ())
              d.sctors
        | INs n -> collect path n
        | _ -> ())
      ns.items
  in
  List.iter (collect []) nss;
  let ns_aliases (ns : ns_def) =
    let seen = Hashtbl.create 4 in
    List.filter_map
      (function
        | IAs (target, tp, alias, ap) ->
            check_alias_name alias ap;
            if Hashtbl.mem seen alias then
              syntax_err ap (Msg.p "E0344" "the alias `%s` is defined twice in the same namespace" alias);
            Hashtbl.replace seen alias ();
            Some (alias, alias_target target tp)
        | _ -> None)
      ns.items
  in
  let rec register al path (ns : ns_def) =
    let path = path @ [ ns.nsname ] in
    let al = ns_aliases ns @ al in
    List.iter
      (function
        | ISum (d, _) -> register_sum ~path:(Some path) (expand_sum_fields ~al d)
        | INs n -> register al path n
        | _ -> ())
      ns.items
  in
  List.iter (register [] []) nss;
  let rec go al path (ns : ns_def) =
    if not (starts_lower ns.nsname) || String.contains ns.nsname '.' then
      syntax_err ns.nspos
        (Msg.p "E0345" "the namespace name `%s` must start with a lowercase ASCII letter and must not contain `.`" ns.nsname);
    let path = path @ [ ns.nsname ] in
    let al = ns_aliases ns @ al in
    let items =
      List.concat_map
        (function
          | IBind (n, rhs, p) -> [ XBind (n, expand ~al rhs, p) ]
          | ISum (d, p) ->
              let binds, accs = expand_sum ~path:(Some path) (expand_sum_fields ~al d) p in
              List.map (fun (n, r, bp) -> XBind (n, r, bp)) binds
              @ List.map
                  (fun (c, abinds) ->
                    XNs { xname = c; xpath = path @ [ c ]; xpos = p; xitems = List.map (fun (n, r, bp) -> XBind (n, r, bp)) abinds })
                  accs
          | IDerive (d, p) -> List.map (fun (n, r, bp) -> XBind (n, r, bp)) (expand_derive ~al ~path:(Some path) d p)
          | IAs _ -> []
          | IDeprecated (n, p, d) -> [ XDeprecated (n, p, d) ]
          | IExtern (n, ty, file, fn, p) ->
              let k = List.length !externs in
              externs := (k, (expand ~al ty, file, fn, String.concat "." (path @ [ n ]), p)) :: !externs;
              [ XBind (n, Var ("#extern:" ^ string_of_int k, p), p) ]
          | INs n -> [ XNs (go al path n) ])
        ns.items
    in
    { xname = ns.nsname; xpath = path; xpos = ns.nspos; xitems = items }
  in
  List.map (go [] []) nss
