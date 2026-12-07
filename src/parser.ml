(* parsing (reference "Grammar")

     expr    = binding , expr | apply
     binding = \ type... | name : expr
     apply   = atom atom...
     atom    = name | number | string | ( expr )

   `,` is taken by "the innermost binding that has not yet taken a `,`".
   Parsing the right side of a binding first by recursive descent implements this rule directly. *)
open Errors
open Lexer

type num = NNum of Rat.t | NFloat of float

type expr =
  | Var of string * pos
  | Num of num * pos
  | Str of string * pos
  | App of expr * expr list * pos
  | Lam of expr list * expr * pos
  | Bind of string * expr * expr * pos
  (* atom-position sugars #name( ... ) and #( ... ). Expanded before type checking.
     The bool of each element says whether "the bracket content is an application of 2 or more atoms" (used to classify #pipe stages) *)
  | Sugar of string option * (expr * bool) list * pos
  (* binding-position sugar #sum(TypeName : [\ Type... ,] (name atoms...) ...) , body *)
  | SumDef of sum_def * expr * pos
  (* binding-position sugar #derive(TypeName instance-names...) , body *)
  | DeriveDef of derive_def * expr * pos
  (* #case(value (pattern , body)...). Expanded at the name resolution stage *)
  | Case of expr * case_arm list * pos
  (* destructuring binding (pattern) : right side , body *)
  | Destr of expr list * expr * expr * pos
  (* #as(namespace alias) , body *)
  | AsBind of string * pos * string * expr * pos
  (* a \ inserted by expansion (not counted for the user's %n). Arguments are referred to as #s1 #s2 ... *)
  | SLam of int * expr * pos

and case_arm = { pat : expr list; body : expr; arm_pos : pos }

and derive_def = { dtype : string; dtype_pos : pos; dnames : (string * pos) list }

and sum_def = {
  sname : string;
  sname_pos : pos;
  sparams : expr list option; (* atoms after \ *)
  sctors : (string * pos * expr list) list;
}

let pos_of = function
  | Var (_, p) | Num (_, p) | Str (_, p) | App (_, _, p) | Lam (_, _, p) | Bind (_, _, _, p) | Sugar (_, _, p)
  | SumDef (_, _, p) | DeriveDef (_, _, p) | Case (_, _, p) | Destr (_, _, _, p) | AsBind (_, _, _, _, p) | SLam (_, _, p) ->
      p

(* namespace #ns(name item , item , ...) *)
type ns_item =
  | IBind of string * expr * pos (* name : right side *)
  | ISum of sum_def * pos
  | IDerive of derive_def * pos
  | IAs of string * pos * string * pos (* #as(namespace alias) *)
  | IDeprecated of string * pos * string (* #deprecated(name "description") *)
  | IExtern of string * expr * string * string * pos (* #extern(name (type) "module file" "function name") *)
  | INs of ns_def

and ns_def = { nsname : string; nspos : pos; items : ns_item list }

(* value of #project((key value) ...): a string or a #list of strings *)
type pvalue = PText of string | PList of string list
type project = { pitems : (string * pvalue * pos) list; ppos : pos }

(* if the first token of the expression is a name, that name (brackets are skipped) *)
let rec first_name = function
  | Var (n, _) -> Some n
  | App (f, _, _) -> first_name f
  | Bind (n, _, _, _) -> Some n
  | _ -> None

let tok_text = function
  | Sym c -> String.make 1 c
  | Name s -> s
  | Num q -> Num.to_text q
  | Float f -> string_of_float f
  | Str s -> "\"" ^ s ^ "\""
  | Eof -> ("end of input")

let parse_tokens toks =
  let toks = Array.of_list toks in
  let i = ref 0 in
  let peek k = toks.(min (!i + k) (Array.length toks - 1)) in
  let next () = let t = toks.(!i) in incr i; t in
  let is_sym t c = t.tok = Sym c in
  let atom_start t =
    match t.tok with Name _ | Num _ | Float _ | Str _ | Sym '(' | Sym '#' -> true | _ -> false
  in
  (* whether the parse_apply that just finished read 2 or more atoms *)
  let last_multi = ref false in
  let expect_close (opening : token) what =
    let c = next () in
    if is_sym c ',' then syntax_err c.pos (Msg.p "E0201" "an expression that is not a binding appears to the left of `,`");
    if c.tok = Eof then syntax_err opening.pos (Msg.p "E0202" "the `(` of the %s has no matching `)`" what);
    if not (is_sym c ')') then syntax_err c.pos (Msg.p "E0203" "`)` expected")
  in
  (* after #: a name and ( must follow without spaces *)
  let sugar_head (t : token) =
    let adjacent (a : token) (b : token) len = b.pos.off = a.pos.off + len in
    match ((peek 0).tok, (peek 1).tok) with
    | Name n, Sym '(' when adjacent t (peek 0) 1 && adjacent (peek 0) (peek 1) (String.length n) ->
        ignore (next ());
        ignore (next ());
        Some n
    | Sym '(', _ when adjacent t (peek 0) 1 -> ignore (next ()); None
    | _ -> syntax_err t.pos (Msg.p "E0204" "write the sugar name and `(` right after `#` without spaces (e.g. `#list(1 2)`)")
  in
  (* the name of a binding-position sugar #name( *)
  let bsugar_at k =
    match ((peek k).tok, (peek (k + 1)).tok, (peek (k + 2)).tok) with
    | Sym '#', Name n, Sym '(' when List.mem n [ "sum"; "derive"; "ns"; "as"; "deprecated"; "extern"; "project" ]
                                    && (peek (k + 1)).pos.off = (peek k).pos.off + 1
                                    && (peek (k + 2)).pos.off = (peek (k + 1)).pos.off + String.length n ->
        Some n
    | _ -> None
  in
  let is_sum_start () = bsugar_at 0 = Some "sum" in
  let rec parse_expr () =
    let t = peek 0 in
    match t.tok with
    | Sym '\\' ->
        ignore (next ());
        let types = ref [] in
        while not (is_sym (peek 0) ',') do
          if (peek 0).tok = Eof then syntax_err t.pos (Msg.p "E0205" "the `\\` has no matching `,`");
          types := parse_atom () :: !types
        done;
        if !types = [] then syntax_err t.pos (Msg.p "E0206" "no argument types after `\\`");
        ignore (next ());
        let body = parse_expr () in
        Lam (List.rev !types, body, t.pos)
    | Name name when is_sym (peek 1) ':' ->
        if name = "_" then syntax_err t.pos (Msg.p "E0207" "`_` is a reserved symbol and cannot be the name of a definition");
        if name.[0] = '%' then syntax_err t.pos (Msg.p "E0208" "`%s` is a positional reference and cannot be the name of a definition" name);
        ignore (next ());
        ignore (next ());
        let rhs = parse_expr () in
        let c = peek 0 in
        if not (is_sym c ',') then syntax_err c.pos (Msg.p "E0209" "the binding `%s :` has no matching `,`" name);
        ignore (next ());
        let body = parse_expr () in
        Bind (name, rhs, body, t.pos)
    | Sym '#' when bsugar_at 0 = Some "derive" ->
        ignore (next ());
        ignore (sugar_head t);
        let def = parse_derive t in
        let c = peek 0 in
        if not (is_sym c ',') then syntax_err c.pos (Msg.p "E0210" "`,` expected after `#derive( ... )`");
        ignore (next ());
        let body = parse_expr () in
        DeriveDef (def, body, t.pos)
    | Sym '#' when bsugar_at 0 = Some "ns" -> syntax_err t.pos (Msg.p "E0211" "`#ns` can only appear at the top of a source or directly inside another `#ns`")
    | Sym '#' when bsugar_at 0 = Some "deprecated" -> syntax_err t.pos (Msg.p "E0212" "`#deprecated` can only appear directly inside a namespace")
    | Sym '#' when bsugar_at 0 = Some "extern" -> syntax_err t.pos (Msg.p "E0213" "`#extern` can only appear directly inside a namespace")
    | Sym '#' when bsugar_at 0 = Some "project" -> syntax_err t.pos (Msg.p "E0214" "`#project` can only appear at the top of a source")
    | Sym '#' when bsugar_at 0 = Some "as" ->
        ignore (next ());
        ignore (sugar_head t);
        let target, tp, alias = parse_as t in
        let c = peek 0 in
        if not (is_sym c ',') then syntax_err c.pos (Msg.p "E0215" "`,` expected after `#as( ... )`");
        ignore (next ());
        let body = parse_expr () in
        AsBind (target, tp, alias, body, t.pos)
    | Sym '(' when destr_ahead () ->
        let pat = parse_pattern_paren () in
        ignore (next ()); (* : *)
        let rhs = parse_expr () in
        let c = peek 0 in
        if not (is_sym c ',') then syntax_err c.pos (Msg.p "E0216" "the destructuring binding `( ... ) :` has no matching `,`");
        ignore (next ());
        let body = parse_expr () in
        Destr (pat, rhs, body, t.pos)
    | Sym '#' when is_sum_start () ->
        ignore (next ());
        ignore (sugar_head t);
        let def = parse_sum t in
        let c = peek 0 in
        if not (is_sym c ',') then syntax_err c.pos (Msg.p "E0217" "`,` expected after `#sum( ... )`");
        ignore (next ());
        let body = parse_expr () in
        SumDef (def, body, t.pos)
    | _ -> parse_apply ()
  (* inside the brackets of #sum: TypeName : [\ atom... ,] (name atoms...) ... *)
  and parse_sum (t : token) =
    let nt = next () in
    let sname = match nt.tok with Name n -> n | _ -> syntax_err nt.pos (Msg.p "E0218" "the inside of `#sum` must start with `TypeName : ...`") in
    let c = next () in
    if not (is_sym c ':') then syntax_err c.pos (Msg.p "E0219" "`:` expected after the type name in `#sum`");
    let sparams =
      if is_sym (peek 0) '\\' then begin
        ignore (next ());
        let ps = ref [] in
        while not (is_sym (peek 0) ',') do
          if (peek 0).tok = Eof then syntax_err t.pos (Msg.p "E0205" "the `\\` has no matching `,`");
          ps := parse_atom () :: !ps
        done;
        ignore (next ());
        Some (List.rev !ps)
      end
      else None
    in
    let ctors = ref [] in
    while not (is_sym (peek 0) ')') do
      let o = next () in
      if o.tok = Eof then syntax_err t.pos (Msg.p "E0220" "the `(` of `#sum` has no matching `)`");
      if not (is_sym o '(') then syntax_err o.pos (Msg.p "E0221" "write a constructor as `(name Type...)`");
      let n = next () in
      let cname = match n.tok with Name x -> x | _ -> syntax_err n.pos (Msg.p "E0222" "constructor name expected") in
      let fields = ref [] in
      while not (is_sym (peek 0) ')') do
        if (peek 0).tok = Eof then syntax_err o.pos (Msg.p "E0223" "the `(` of the constructor has no matching `)`");
        fields := parse_atom () :: !fields
      done;
      ignore (next ());
      ctors := (cname, n.pos, List.rev !fields) :: !ctors
    done;
    ignore (next ());
    { sname; sname_pos = nt.pos; sparams; sctors = List.rev !ctors }
  (* inside the brackets of #derive: TypeName instance-names... (atoms) *)
  and parse_derive (t : token) =
    let items = ref [] in
    while not (is_sym (peek 0) ')') do
      if (peek 0).tok = Eof then syntax_err t.pos (Msg.p "E0224" "the `(` of `#derive` has no matching `)`");
      let a = next () in
      match a.tok with
      | Name n -> items := (n, a.pos) :: !items
      | _ -> syntax_err a.pos (Msg.p "E0225" "inside `#derive`, list a type name followed by names with implementations")
    done;
    ignore (next ());
    match List.rev !items with
    | (ty, tp) :: names -> { dtype = ty; dtype_pos = tp; dnames = names }
    | [] -> syntax_err t.pos (Msg.p "E0226" "`#derive` needs a type name")
  (* inside the brackets of #ns (after #ns() *)
  and parse_ns (t : token) =
    let nt = next () in
    let nsname =
      match nt.tok with Name n -> n | _ -> syntax_err nt.pos (Msg.p "E0227" "the inside of `#ns` must start with the namespace name")
    in
    { nsname; nspos = nt.pos; items = parse_items ~top:false t }
  (* content of a namespace. With top, the whole source in single-source mode (up to the end of the source; 0.26, A-3) *)
  and parse_items ~top (t : token) =
    let items = ref [] in
    let rec item () =
      let s = peek 0 in
      (match (s.tok, bsugar_at 0) with
      | _, Some "ns" when not top -> ignore (next ()); ignore (sugar_head s); items := INs (parse_ns s) :: !items
      | _, Some "sum" -> ignore (next ()); ignore (sugar_head s); items := ISum (parse_sum s, s.pos) :: !items
      | _, Some "derive" -> ignore (next ()); ignore (sugar_head s); items := IDerive (parse_derive s, s.pos) :: !items
      | _, Some "as" ->
          ignore (next ());
          ignore (sugar_head s);
          let target, tp, alias = parse_as s in
          items := IAs (target, tp, alias, s.pos) :: !items
      | _, Some "deprecated" ->
          ignore (next ());
          ignore (sugar_head s);
          let a = next () in
          let b = next () in
          let c = next () in
          (match (a.tok, b.tok) with
          | Name n, Str d when is_sym c ')' -> items := IDeprecated (n, a.pos, d) :: !items
          | _ -> syntax_err s.pos (Msg.p "E0228" "write `#deprecated` as `#deprecated(name \"description\")`"))
      | _, Some "extern" ->
          ignore (next ());
          ignore (sugar_head s);
          let form () = syntax_err s.pos (Msg.p "E0229" "write `#extern` as `#extern(name (Type) \"module file\" \"function name\")`") in
          let a = next () in
          let name = match a.tok with Name n -> n | _ -> form () in
          if (peek 0).tok = Eof || is_sym (peek 0) ')' then form ();
          let ty = parse_atom () in
          let f = next () in
          let g = next () in
          let c = next () in
          (match (f.tok, g.tok) with
          | Str file, Str fn when is_sym c ')' -> items := IExtern (name, ty, file, fn, a.pos) :: !items
          | _ -> form ())
      | _, Some ("ns" | "project") when top ->
          syntax_err s.pos (Msg.p "E0230" "a source written as a bare sequence of bindings cannot contain `#ns` or `#project` (bare bindings and `#ns` / `#project` cannot be mixed in one source)")
      | _, Some "project" -> syntax_err s.pos (Msg.p "E0214" "`#project` can only appear at the top of a source")
      | Sym '(', _ when destr_ahead () -> syntax_err s.pos (Msg.p "E0231" "a destructuring binding cannot appear directly inside a namespace (define each name with an accessor function instead)")
      | Name name, _ when is_sym (peek 1) ':' ->
          if name = "_" then syntax_err s.pos (Msg.p "E0207" "`_` is a reserved symbol and cannot be the name of a definition");
          if name.[0] = '%' then syntax_err s.pos (Msg.p "E0208" "`%s` is a positional reference and cannot be the name of a definition" name);
          ignore (next ());
          ignore (next ());
          let rhs = parse_expr () in
          items := IBind (name, rhs, s.pos) :: !items
      | Sym '\\', _ -> syntax_err s.pos (Msg.p "E0232" "a `\\` binding cannot appear directly inside a namespace")
      | Sym ')', _ when not top -> syntax_err s.pos (Msg.p "E0233" "no binding after `,` inside the namespace")
      | Eof, _ when top -> syntax_err s.pos (Msg.p "E0234" "no binding after `,`")
      | Eof, _ -> syntax_err t.pos (Msg.p "E0235" "the `(` of `#ns` has no matching `)`")
      | _ -> syntax_err s.pos (Msg.p "E0236" "a namespace can only contain definitions, type annotations, type definitions, `#sum`, `#derive`, `#as`, `#deprecated`, `#extern` and `#ns` (no trailing expression)"));
      let c = next () in
      if is_sym c ',' then (if not (top && (peek 0).tok = Eof) then item ())
      else if top then (if c.tok <> Eof then syntax_err c.pos (Msg.p "E0237" "`,` or the end of the source expected after a binding"))
      else if not (is_sym c ')') then syntax_err c.pos (Msg.p "E0238" "`,` or `)` expected after a binding inside a namespace")
    in
    if (not top) && is_sym (peek 0) ')' then ignore (next ()) else item ();
    List.rev !items
  (* #as(namespace alias) *)
  and parse_as (t : token) =
    let a = next () in
    let b = next () in
    let c = next () in
    match (a.tok, b.tok) with
    | Name target, Name alias when is_sym c ')' -> (target, a.pos, alias)
    | _ -> syntax_err t.pos (Msg.p "E0239" "write `#as` as `#as(namespace alias)`")
  (* if the ) matching the ( at the current position is followed by :, it is a destructuring binding *)
  and destr_ahead () =
    let rec go k depth =
      let tk = peek k in
      match tk.tok with
      | Eof -> false
      | Sym '(' -> go (k + 1) (depth + 1)
      | Sym ')' -> if depth = 1 then is_sym (peek (k + 1)) ':' else go (k + 1) (depth - 1)
      | _ -> go (k + 1) depth
    in
    go 0 0
  (* ( pattern atoms ) *)
  and parse_pattern_paren () =
    let o = next () in
    let atoms = ref [] in
    while not (is_sym (peek 0) ')') do
      if (peek 0).tok = Eof then syntax_err o.pos (Msg.p "E0240" "the `(` has no matching `)`");
      atoms := parse_pat_atom () :: !atoms
    done;
    ignore (next ());
    List.rev !atoms
  (* A pattern atom. A bracketed sequence becomes an application; a bracket holding a single name (e.g. `(w)`)
     is kept as an application with no arguments (to distinguish it from the shorthand for named field patterns) *)
  and parse_pat_atom () =
    if is_sym (peek 0) '(' then begin
      let o = peek 0 in
      match parse_pattern_paren () with
      | [ (Var _ as v) ] -> App (v, [], o.pos)
      | [ x ] -> x
      | f :: args -> App (f, args, o.pos)
      | [] -> syntax_err o.pos (Msg.p "E0241" "empty parentheses cannot be used as a pattern")
    end
    else parse_atom ()
  (* inside the brackets of #case (after #case() *)
  and parse_case (t : token) =
    let v = parse_atom () in
    let arms = ref [] in
    while not (is_sym (peek 0) ')') do
      let o = next () in
      if o.tok = Eof then syntax_err t.pos (Msg.p "E0242" "the `(` of `#case` has no matching `)`");
      if not (is_sym o '(') then syntax_err o.pos (Msg.p "E0243" "write a `#case` arm as `(pattern , body)`");
      let pat = ref [] in
      while not (is_sym (peek 0) ',') do
        if (peek 0).tok = Eof || is_sym (peek 0) ')' then
          syntax_err o.pos (Msg.p "E0244" "write a `#case` arm as `(pattern , body)` (the `,` is missing)");
        pat := parse_pat_atom () :: !pat
      done;
      ignore (next ());
      let body = parse_expr () in
      let c = next () in
      if not (is_sym c ')') then syntax_err c.pos (Msg.p "E0245" "`)` expected at the end of the `#case` arm");
      arms := { pat = List.rev !pat; body; arm_pos = o.pos } :: !arms
    done;
    ignore (next ());
    if !arms = [] then syntax_err t.pos (Msg.p "E0246" "`#case` needs at least one arm");
    Case (v, List.rev !arms, t.pos)
  and parse_apply () =
    let head = parse_atom () in
    let args = ref [] in
    while atom_start (peek 0) do
      (match (peek 0).tok with
      | Name _ when is_sym (peek 1) ':' -> syntax_err (peek 0).pos (Msg.p "E0247" "a binding `name :` cannot appear in the middle of a function application")
      | _ -> ());
      args := parse_atom () :: !args
    done;
    last_multi := !args <> [];
    if !args = [] then head else App (head, List.rev !args, pos_of head)
  and parse_atom () = fst (parse_atom_flag ())
  (* an atom, and whether it is "an application of 2 or more atoms in brackets" *)
  and parse_atom_flag () =
    let t = next () in
    match t.tok with
    | Name n -> (Var (n, t.pos), false)
    | Num v -> (Num (NNum v, t.pos), false)
    | Float v -> (Num (NFloat v, t.pos), false)
    | Str s -> (Str (s, t.pos), false)
    | Sym '(' ->
        last_multi := false;
        let e = parse_expr () in
        let multi = (match e with App _ -> !last_multi | _ -> false) in
        expect_close t ("parentheses");
        (e, multi)
    | Sym '#' ->
        let name = sugar_head t in
        (match name with
        | Some ("sum" | "derive" | "ns" | "as" | "deprecated" | "extern" | "project" as n) ->
            syntax_err t.pos (Msg.p "E0248" "`#%s` can only appear where a binding is expected" n)
        | _ -> ());
        if name = Some "case" then (parse_case t, false) else
        let items = ref [] in
        while not (is_sym (peek 0) ')') do
          if (peek 0).tok = Eof then syntax_err t.pos (Msg.p "E0249" "the `(` of the sugar has no matching `)`");
          items := parse_atom_flag () :: !items
        done;
        ignore (next ());
        (Sugar (name, List.rev !items, t.pos), false)
    | Eof -> syntax_err t.pos (Msg.p "E0250" "unexpected end of expression")
    | tk -> syntax_err t.pos (Msg.p "E0251" "`%s` is not allowed here (an expression is expected)" (tok_text tk))
  in
  let expr_program () =
    let e = parse_expr () in
    let t = peek 0 in
    if is_sym t ',' then syntax_err t.pos (Msg.p "E0201" "an expression that is not a binding appears to the left of `,`");
    if t.tok <> Eof then syntax_err t.pos (Msg.p "E0252" "unexpected token `%s`" (tok_text t.tok));
    `Expr e
  in
  (* inside the brackets of #project((key value) ...) (after #project(). Values are literals only *)
  let parse_project (t : token) =
    let items = ref [] in
    let str () = match (next ()) with { tok = Str s; _ } -> s | k -> syntax_err k.pos (Msg.p "E0253" "a `#project` value must be a string or a `#list` of strings") in
    while not (is_sym (peek 0) ')') do
      let o = next () in
      if not (is_sym o '(') then syntax_err o.pos (Msg.p "E0254" "write the inside of `#project` as a sequence of `(item value)`");
      let nt = next () in
      let name = match nt.tok with Name n -> n | _ -> syntax_err nt.pos (Msg.p "E0255" "the `#project` item has no name") in
      if not (List.mem name [ "spec"; "sources"; "entry" ]) then
        syntax_err nt.pos (Msg.p "E0256" "`#project` has no item `%s` (allowed: spec sources entry)" name);
      if List.exists (fun (n, _, _) -> n = name) !items then syntax_err nt.pos (Msg.p "E0257" "the `#project` item `%s` is duplicated" name);
      let v =
        match (peek 0).tok with
        | Str _ -> PText (str ())
        | Sym '#' ->
            let h = next () in
            if sugar_head h <> Some "list" then syntax_err h.pos (Msg.p "E0253" "a `#project` value must be a string or a `#list` of strings");
            let l = ref [] in
            while not (is_sym (peek 0) ')') do l := str () :: !l done;
            ignore (next ());
            PList (List.rev !l)
        | _ -> syntax_err (peek 0).pos (Msg.p "E0253" "a `#project` value must be a string or a `#list` of strings")
      in
      let c = next () in
      if not (is_sym c ')') then syntax_err c.pos (Msg.p "E0258" "write a `#project` item as `(item value)`");
      items := (name, v, nt.pos) :: !items
    done;
    ignore (next ());
    { pitems = List.rev !items; ppos = t.pos }
  in
  (* source: #ns(...) and #project(...) separated by , (reference "Grammar") *)
  let source ~single () =
    let binding_start =
      match ((peek 0).tok, bsugar_at 0) with
      | Name _, _ -> is_sym (peek 1) ':'
      | _, Some ("sum" | "derive" | "as" | "deprecated" | "extern") -> true
      | _ -> false
    in
    if single && binding_start then begin
      (* single-source mode (0.26, A-3): treat the binding sequence as wrapped in #ns(main ...) *)
      let t = peek 0 in
      let items = parse_items ~top:true t in
      `Source ([ { nsname = "main"; nspos = t.pos; items } ], [])
    end
    else
    let nss = ref [] and projs = ref [] in
    let rec one () =
      let s = peek 0 in
      (match bsugar_at 0 with
      | Some "ns" ->
          ignore (next ());
          ignore (sugar_head s);
          nss := parse_ns s :: !nss
      | Some "project" ->
          ignore (next ());
          ignore (sugar_head s);
          projs := parse_project s :: !projs
      | _ ->
          let hint = match s.tok with Name _ when is_sym (peek 1) ':' -> (" (bindings not wrapped in `#ns` are allowed only in single-source mode)") | _ -> "" in
          syntax_err s.pos (Msg.p "E0259" "only `#ns( ... )` and `#project( ... )` can appear at the top of a source%s" hint));
      let c = next () in
      if is_sym c ',' then one ()
      else if c.tok <> Eof then syntax_err c.pos (Msg.p "E0260" "`,` or the end of the source expected after `#ns( ... )`")
    in
    if (peek 0).tok = Eof then syntax_err (peek 0).pos (Msg.p "E0261" "a source needs at least one `#ns( ... )` or `#project( ... )`");
    one ();
    `Source (List.rev !nss, List.rev !projs)
  in
  (expr_program, source)

let parse ?(internal = false) src =
  let toks = tokenize ~internal src in
  match (fst (parse_tokens toks)) () with `Expr e -> e | _ -> assert false

let parse_source_full ?(single = false) src =
  let toks = tokenize src in
  match (snd (parse_tokens toks)) ~single () with `Source r -> r | _ -> assert false

let parse_source ?single src = fst (parse_source_full ?single src)
