(* Surface syntax of Ranuncula 0.11 and its parser

   The parser works on the token list of Lexer. Every item of a block (the file, a namespace `Name: { }`, `{ }`, `do { }`,
   `project { }` and `effect Name { }`) ends with a Comma token (A48); line breaks and indentation have no meaning.
   The right side of a binding is classified as a type annotation or a value by the rules of "Classifying the right side" (A13-2);
   for rule 4 the parser needs the set of defined type names, which a pre-pass collects from all sources (type_names). *)
open Errors
open Lexer

type num = NNum of Rat.t | NFloat of float

type ty =
  | TName of string * pos (* uppercase name, possibly a full name *)
  | TVar of string * pos (* lowercase type variable, or a hole _a *)
  | TApp of ty * ty list * pos
  | TArrow of ty * ty * pos
  | TRow of ty list * (string * pos) option * pos (* effect row {(E1 a) E2 ..r} (A43, A51) *)
  | THas of (string * pos) list * pos (* (has name...) (A61) *)

type pat =
  | PWild of pos
  | PVar of string * pos
  | PNum of num * pos
  | PStr of string * pos
  | PCon of string * pos * parg list
  | PList of pat list * (string * pos) option * pat list * pos (* front, `..rest`, back *)

and parg = APat of pat | AField of string * pos * pat option

type expr =
  | EVar of string * pos
  | ENum of num * pos
  | EStr of string * pos
  | EInterp of ipart list * pos
  | EApp of expr * expr list * pos
  | ELam of param list * expr * pos
  | EBlock of item list * expr * pos
  | ECase of expr * arm list * pos
  | EDo of stmt list * pos
  | EList of expr list * pos
  | EMap of expr list * pos
  | ERecord of string * pos * (string * pos * expr) list * pos
  | ECopy of string * pos * expr * (string * pos * expr) list * pos
  | ERe of string * pos * pos
  | EAt of expr * ty * pos (* use-site type for a hole: parse @Num *)
  | EExtern of string * string * pos
  | EParen of expr * pos
  | ERange of expr * expr * bool * pos (* [a .. b] (false) and [a ..= b] (true) *)
  | EHandle of expr * harm list * pos
  | EResume of expr * pos

and ipart = IText of string | ICode of item list * expr * pos
and param = QName of string * pos | QWild of pos | QTyped of string * pos * ty | QPat of pat
and arm = { apats : pat list; guard : expr option; abody : expr; apos : pos }
and harm = { hop : string; hop_pos : pos; hpats : pat list; hbody : expr; hpos : pos } (* `| Eff.op pats -> body`; hop = "pure" for `| pure x -> body` *)

and stmt =
  | SBind of string * pos * expr (* x <- e *)
  | SLet of string * pos * expr (* x: e *)
  | SAnn of string * pos * ty (* x: Type *)
  | SDestr of pat * expr * pos
  | SExpr of expr

and item =
  | IValue of string * pos * expr * deprec
  | IAnn of string * pos * ty * (string * pos * (string * pos) list) list * deprec (* type, where-constraints *)
  | IImpl of string * pos * ty * expr
  | IDestr of pat * expr * pos
  | IType of tdef
  | IAlias of string * pos * (string * pos) list * ty * deprec
  | INs of string * pos * item list
  | INsAlias of string * pos * string * pos
  | IProject of (string * pos * string * pos * (string * pos) list option) list * pos
    (* key, value text, and for a list value (`libs: ["a" "b"]`, A60) its strings *)
  | IExpr of expr
  | IEffect of edef

and deprec = (string * pos) option

and tdef = {
  tname : string;
  tpos : pos;
  tparams : (string * pos) list;
  tctors : ctor list;
  tderive : (string * pos) list;
  tdep : deprec;
}

and edef = { ename : string; epos : pos; eparams : (string * pos) list; eops : (string * pos * ty) list }

and ctor = { cname : string; cpos : pos; cfields : field list; cstrict : bool list (* the fields marked with `!` (A62) *) }
and field = FPos of ty | FNamed of string * pos * ty

let pos_of = function
  | EVar (_, p) | ENum (_, p) | EStr (_, p) | EInterp (_, p) | EApp (_, _, p) | ELam (_, _, p) | EBlock (_, _, p) | ECase (_, _, p)
  | EDo (_, p) | EList (_, p) | EMap (_, p) | ERecord (_, _, _, p) | ECopy (_, _, _, _, p) | ERe (_, _, p) | EAt (_, _, p)
  | EExtern (_, _, p) | EParen (_, p) | ERange (_, _, _, p) | EHandle (_, _, p) | EResume (_, p) ->
      p

let item_pos = function
  | IValue (_, p, _, _) | IAnn (_, p, _, _, _) | IImpl (_, p, _, _) | IDestr (_, _, p) | INs (_, p, _) | INsAlias (_, p, _, _) | IProject (_, p) | IAlias (_, p, _, _, _) -> p
  | IType t -> t.tpos
  | IEffect e -> e.epos
  | IExpr e -> pos_of e

let ty_pos = function TName (_, p) | TVar (_, p) | TApp (_, _, p) | TArrow (_, _, p) | TRow (_, _, p) | THas (_, p) -> p

let pat_pos = function PWild p | PVar (_, p) | PNum (_, p) | PStr (_, p) | PCon (_, p, _) | PList (_, _, _, p) -> p

let is_upper_name n =
  let last = match String.rindex_opt n '.' with Some k -> String.sub n (k + 1) (String.length n - k - 1) | None -> n in
  last <> "" && ((last.[0] >= 'A' && last.[0] <= 'Z') || (String.length last > 1 && last.[0] = '_' && last.[1] >= 'A' && last.[1] <= 'Z'))

(* lowercase names start with a-z, `_` (not followed by an uppercase letter) or a non-ASCII character (N93) *)
let is_lower_start n =
  n <> ""
  && ((n.[0] >= 'a' && n.[0] <= 'z') || Char.code n.[0] >= 0x80
     || (n.[0] = '_' && not (String.length n > 1 && n.[1] >= 'A' && n.[1] <= 'Z')))

(* type names of the language core, the built-ins and the prelude (classification rule 4) *)
let builtin_types =
  [ "Num"; "Float"; "Text"; "Bytes"; "Array"; "Io"; "Regex"; "Seed"; "Map"; "Set"; "Type"; "Bool"; "Maybe"; "Result"; "List"; "Order";
    "Unit"; "Error"; "Run"; "Pair"; "Test"; "Eff" ]

(* short names of the types defined in the program (filled by collect_types before parsing) *)
let type_names : (string, unit) Hashtbl.t = Hashtbl.create 32

let collect_types toks =
  let rec go = function
    | { tok = Kw ("type" | "alias" | "effect"); _ } :: { tok = Name n; _ } :: rest -> Hashtbl.replace type_names n (); go rest
    | { tok = Interp parts; _ } :: rest ->
        List.iter (function PCode (ts, _) -> go ts | PText _ -> ()) parts;
        go rest
    | _ :: rest -> go rest
    | [] -> ()
  in
  go toks

let reset_types () = Hashtbl.reset type_names; List.iter (fun n -> Hashtbl.replace type_names n ()) builtin_types

let is_type_head n =
  is_upper_name n
  && (let last = match String.rindex_opt n '.' with Some k -> String.sub n (k + 1) (String.length n - k - 1) | None -> n in
      Hashtbl.mem type_names last)

(* ---- parser state ---- *)
type st = { toks : token array; mutable i : int; internal : bool; mutable nest : int (* depth of unparenthesized case arms *) }

let peek s = s.toks.(s.i)
let peek_at s k = if s.i + k < Array.length s.toks then s.toks.(s.i + k) else s.toks.(Array.length s.toks - 1)
let advance s = if s.i < Array.length s.toks - 1 then s.i <- s.i + 1
let next s = let t = peek s in advance s; t

let expected s what =
  let t = peek s in
  match t.tok with
  | Kw "if" when what = "an expression" ->
      syntax_err t.pos
        (Msg.p "E0126" "`if` only starts the guard of a `case` arm (`| p if condition -> e`); to choose between two values, write `case condition | True -> a | False -> b`")
  | _ -> syntax_err t.pos (Msg.p "E0262" "expected %s, but found `%s`" what (tok_text t.tok))

let expect_sym s c what = match (peek s).tok with Sym x when x = c -> next s | _ -> expected s what

(* the end of the token before the current one (where a missing `,` belongs) *)
let prev_stop s = if s.i = 0 then (peek s).pos else { (peek s).pos with off = s.toks.(s.i - 1).stop }

(* every item of a block ends with `,` (A48) *)
let expect_comma s =
  let t = peek s in
  match t.tok with
  | Comma -> advance s
  | Sym "}" | Eof -> syntax_err (prev_stop s) (Msg.p "E0119" "expected `,` here (every item of a block, including the last one, ends with `,`)")
  | _ when t.line_start -> syntax_err (prev_stop s) (Msg.p "E0119" "expected `,` here (every item of a block, including the last one, ends with `,`)")
  | _ -> syntax_err t.pos (Msg.p "E0123" "expected `,` or the rest of the item, but found `%s` (every item of a block ends with `,`)" (tok_text t.tok))

(* A missing `,` usually makes the next item part of the previous one, and the error shows up later. When an error occurs in
   an item and a line inside the item starts like a new item (`name:`, `name <-`, `type`, ...), report the missing `,` at the
   end of the line before it (A48: the line breaks are a hint) *)
let comma_hint s start (epos : pos) =
  let n = Array.length s.toks in
  let starts_item j =
    j + 1 < n
    && match (s.toks.(j).tok, s.toks.(j + 1).tok) with
       | Name _, Sym (":" | "<-" | "@") | Kw ("type" | "alias" | "effect" | "project"), _ -> true
       | _ -> false
  in
  (* only lines at the level of the item (not inside its brackets, which have their own items) *)
  let rec go j depth =
    if j >= n || s.toks.(j).pos.off > epos.off || s.toks.(j).tok = Eof then None
    else
      match s.toks.(j).tok with
      | Sym ("(" | "[" | "{" | "%{" | "#record(" | "#copy(" | "#re(") -> go (j + 1) (depth + 1)
      | Sym (")" | "]" | "}") -> go (j + 1) (depth - 1)
      | _ ->
          if depth = 0 && s.toks.(j).line_start && starts_item j && s.toks.(j).pos.src == epos.src then Some { epos with off = s.toks.(j - 1).stop }
          else go (j + 1) depth
  in
  go (start + 1) 0

let with_comma_hint s f =
  let start = s.i in
  try f ()
  with Errors.Error (Errors.Syntax, m, Some epos) as ex when m.Msg.code <> "E0119" -> (
    match comma_hint s start epos with
    | Some pos -> syntax_err pos (Msg.p "E0119" "expected `,` here (every item of a block, including the last one, ends with `,`)")
    | None -> raise ex)

let no_extra_comma s =
  match (peek s).tok with
  | Comma -> syntax_err (peek s).pos (Msg.p "E0124" "this `,` ends no item (write `,` once after each item)")
  | _ -> ()

(* index of the token closing the bracket opened at index k *)
let matching s k =
  let n = Array.length s.toks in
  let rec go j depth =
    if j >= n then None
    else
      match s.toks.(j).tok with
      | Sym ("(" | "[" | "{" | "%{" | "#record(" | "#copy(" | "#re(") -> go (j + 1) (depth + 1)
      | Sym (")" | "]" | "}") -> if depth = 1 then Some j else go (j + 1) (depth - 1)
      | Eof -> None
      | _ -> go (j + 1) depth
  in
  go k 0

(* end (exclusive) of the right side starting at index k: the first line break, closing bracket or end at depth 0 *)
let rhs_end s k =
  let n = Array.length s.toks in
  let rec go j depth =
    if j >= n then j
    else
      match s.toks.(j).tok with
      | Sym ("(" | "[" | "{" | "%{" | "#record(" | "#copy(" | "#re(") -> go (j + 1) (depth + 1)
      | Sym (")" | "]" | "}") -> if depth = 0 then j else go (j + 1) (depth - 1)
      | Comma | Eof when depth = 0 -> j
      | Kw "deprecated" when depth = 0 -> j
      | _ -> go (j + 1) depth
  in
  go k 0

let with_nest s n f = let saved = s.nest in s.nest <- n; let r = (try f () with e -> s.nest <- saved; raise e) in s.nest <- saved; r

(* ---- types ---- *)
let rec parse_type s =
  let l = parse_tapp s in
  match (peek s).tok with
  | Sym "->" -> let p = (next s).pos in TArrow (l, parse_type s, p)
  | _ -> l

and parse_tapp s =
  let head = parse_tatom s in
  let args = ref [] in
  while tatom_start s do args := parse_tatom s :: !args done;
  if !args = [] then head else TApp (head, List.rev !args, ty_pos head)

and tatom_start s = match (peek s).tok with Name n -> n <> "|>" | Sym ("(" | "{") -> true | _ -> false

and parse_tatom s =
  let t = peek s in
  match t.tok with
  | Name n when is_upper_name n -> advance s; TName (n, t.pos)
  | Name n when is_lower_start n -> advance s; TVar (n, t.pos)
  | Sym "(" when (peek_at s 1).tok = Kw "has" ->
      (* (has name...) (A61): the names are those with per-type implementations, separated by spaces *)
      advance s;
      advance s;
      let names = ref [] in
      let rec go () =
        match peek s with
        | { tok = Name n; pos; _ } when n <> "|>" -> advance s; names := (n, pos) :: !names; go ()
        | _ -> ()
      in
      go ();
      if !names = [] then syntax_err (peek s).pos (Msg.p "E0389" "write the names after `has`, such as `(has inspect)`");
      ignore (expect_sym s ")" "`)` after the names of `(has ...)`");
      THas (List.rev !names, t.pos)
  | Sym "(" ->
      advance s;
      let ty = with_nest s 0 (fun () -> parse_type s) in
      ignore (expect_sym s ")" "`)`");
      ty
  | Sym "{" ->
      (* an effect row (A51): {Io (Fail Error)}, {(Fail e) ..r}, {..r}, {} *)
      advance s;
      let effs = ref [] and tail = ref None in
      let rec go () =
        match (peek s).tok with
        | Sym "}" -> advance s
        | Comma -> syntax_err (peek s).pos (Msg.p "E0386" "`,` cannot be used in an effect row (separate the effects with spaces, and wrap applied effects in parentheses: `{Io (Fail Error)}`)")
        | Sym ".." -> (
            let dt = next s in
            if !tail <> None then syntax_err dt.pos (Msg.p "E0370" "an effect row can have only one `..`");
            match peek s with
            | { tok = Name v; pos; _ } when is_lower_start v -> advance s; tail := Some (v, pos); go ()
            | _ -> syntax_err dt.pos (Msg.p "E0371" "write a type variable after `..` in an effect row"))
        | _ ->
            if !tail <> None then syntax_err (peek s).pos (Msg.p "E0372" "`..r` must be the last part of an effect row");
            effs := with_nest s 0 (fun () -> parse_tatom s) :: !effs;
            go ()
      in
      go ();
      TRow (List.rev !effs, !tail, t.pos)
  | Num _ | Float _ | Str _ | Interp _ ->
      syntax_err t.pos
        (Msg.p "E0263" "a literal cannot appear in a type (if this is a value, wrap the whole right side in parentheses, like `p: (Point 0 0)`)")
  | _ -> expected s "a type"

(* ---- patterns ---- *)
let rec parse_pat s =
  let t = peek s in
  match t.tok with
  | Name n when is_upper_name n ->
      advance s;
      let args = ref [] in
      while pat_start s do args := parse_parg s :: !args done;
      PCon (n, t.pos, List.rev !args)
  | _ -> parse_patom s

and pat_start s = match (peek s).tok with Name n -> n <> "|>" | Num _ | Float _ | Str _ | Sym ("(" | "[") -> true | _ -> false

and parse_parg s =
  match ((peek s).tok, (peek_at s 1).tok) with
  | Sym "(", Name f when is_lower_start f && f <> "_" ->
      let p = (peek_at s 1).pos in
      advance s; advance s;
      let sub = if (peek s).tok = Sym ")" then None else Some (parse_pat s) in
      ignore (expect_sym s ")" "`)`");
      AField (f, p, sub)
  | _ -> APat (parse_patom s)

and parse_patom s =
  let t = peek s in
  match t.tok with
  | Name "_" -> advance s; PWild t.pos
  | Name n when is_upper_name n -> advance s; PCon (n, t.pos, [])
  | Name n when is_lower_start n ->
      advance s;
      if String.contains n '.' then syntax_err t.pos (Msg.p "E0264" "`%s` in a pattern must not contain `.`" n);
      PVar (n, t.pos)
  | Num q -> advance s; PNum (NNum q, t.pos)
  | Float f -> advance s; PNum (NFloat f, t.pos)
  | Str x -> advance s; PStr (x, t.pos)
  | Interp _ -> syntax_err t.pos (Msg.p "E0265" "a string with `\\( )` cannot be a pattern")
  | Sym "(" ->
      advance s;
      let p = parse_pat s in
      ignore (expect_sym s ")" "`)`");
      p
  | Sym "[" ->
      advance s;
      let front = ref [] and rest = ref None and back = ref [] in
      let rec go () =
        match (peek s).tok with
        | Sym "]" -> advance s
        | Sym ".." ->
            let dp = (next s).pos in
            if !rest <> None then syntax_err dp (Msg.p "E0266" "a list pattern can contain `..` only once");
            (match (peek s).tok with
            | Name n when is_lower_start n -> let r = next s in rest := Some (n, r.pos)
            | _ -> syntax_err dp (Msg.p "E0267" "write a name or `_` after `..`"));
            go ()
        | _ ->
            let p = parse_patom s in
            if !rest = None then front := p :: !front else back := p :: !back;
            go ()
      in
      go ();
      PList (List.rev !front, !rest, List.rev !back, t.pos)
  | Name n -> syntax_err t.pos (Msg.p "E0268" "`%s` cannot be used in a pattern" n)
  | _ -> expected s "a pattern"

(* ---- expressions ---- *)
let prefix_start s = match (peek s).tok with Sym "\\" | Kw ("case" | "do" | "extern" | "handle") -> true | _ -> false

let atom_start s =
  match (peek s).tok with
  | Name n -> n <> "|>"
  | Num _ | Float _ | Str _ | Interp _ -> true
  | Sym ("(" | "[" | "{" | "%{" | "#record(" | "#copy(" | "#re(") -> true
  | _ -> false

let rec parse_expr s = parse_pipe s

and parse_pipe s =
  let l = ref (parse_app s) in
  let rec loop () =
    match (peek s).tok with
    | Name "|>" ->
        let t = next s in
        let r = parse_app s in
        l := EApp (EVar ("|>", t.pos), [ !l; r ], t.pos);
        loop ()
    | _ -> ()
  in
  loop ();
  !l

and parse_app s =
  if prefix_start s then parse_prefix s
  else begin
    let head =
      match (peek s).tok with
      | Name ("|>" as n) -> let t = next s in EVar (n, t.pos)
      | Kw "resume" ->
          let t = next s in
          if not (atom_start s) then syntax_err t.pos (Msg.p "E0374" "write the value to resume with after `resume` (`resume v`)");
          EResume (parse_atom s, t.pos)
      | _ -> if atom_start s then parse_atom s else expected s "an expression"
    in
    let head = ref head and args = ref [] in
    let rec loop () =
      if atom_start s then (args := parse_atom s :: !args; loop ())
      else
        match (peek s).tok with
        | Sym "@" ->
            let at = next s in
            let ty = parse_tatom s in
            (match !args with
            | a :: rest -> args := EAt (a, ty, at.pos) :: rest
            | [] -> head := EAt (!head, ty, at.pos));
            loop ()
        | _ -> if prefix_start s then args := parse_prefix s :: !args
    in
    loop ();
    if !args = [] then !head else EApp (!head, List.rev !args, pos_of !head)
  end

and parse_prefix s =
  let t = peek s in
  match t.tok with
  | Sym "\\" ->
      advance s;
      let params = ref [] in
      let rec go () =
        match (peek s).tok with
        | Sym "." -> advance s
        | Sym "->" -> syntax_err (peek s).pos (Msg.p "E0373" "write `.` after the parameters of a lambda (`\\x y. body`); `->` is used in types and `case` arms")
        | Name "_" -> let p = next s in params := QWild p.pos :: !params; go ()
        | Name n when is_lower_start n && not (String.contains n '.') -> let p = next s in params := QName (n, p.pos) :: !params; go ()
        | Sym "(" -> (
            match ((peek_at s 1).tok, (peek_at s 2).tok) with
            | Name n, tok2 when is_lower_start n && tok2 <> Sym ")" && not (String.contains n '.') ->
                advance s;
                let np = (next s).pos in
                let ty = with_nest s 0 (fun () -> parse_type s) in
                ignore (expect_sym s ")" "`)`");
                params := (if n = "_" then QTyped ("_", np, ty) else QTyped (n, np, ty)) :: !params;
                go ()
            | _ ->
                let p = with_nest s 0 (fun () -> parse_patom s) in
                params := QPat p :: !params;
                go ())
        | Name n when is_upper_name n ->
            syntax_err (peek s).pos (Msg.p "E0269" "a lambda parameter cannot be the constructor `%s` (destructure with `\\(%s ...)`)" n n)
        | _ -> expected s "a parameter or `.`"
      in
      go ();
      if !params = [] then syntax_err t.pos (Msg.p "E0270" "a lambda needs at least one parameter");
      let body = parse_expr s in
      ELam (List.rev !params, body, t.pos)
  | Kw "case" ->
      advance s;
      let scrut = with_nest s 0 (fun () -> parse_expr s) in
      let my_nest = s.nest in
      let arms = ref [] in
      let rec go () =
        let tk = peek s in
        match tk.tok with
        | Sym "|" ->
            advance s;
            let pats = ref [ parse_pat s ] in
            while (peek s).tok = Sym "|" do advance s; pats := parse_pat s :: !pats done;
            let guard = match (peek s).tok with Kw "if" -> advance s; Some (with_nest s 0 (fun () -> parse_expr s)) | _ -> None in
            ignore (expect_sym s "->" "`->` after the pattern");
            let body = with_nest s (my_nest + 1) (fun () -> parse_expr s) in
            arms := { apats = List.rev !pats; guard; abody = body; apos = tk.pos } :: !arms;
            go ()
        | _ -> ()
      in
      go ();
      if !arms = [] then syntax_err t.pos (Msg.p "E0271" "`case` needs at least one arm `| pattern -> expression`");
      ECase (scrut, List.rev !arms, t.pos)
  | Kw "do" ->
      advance s;
      ignore (expect_sym s "{" "`{` after `do`");
      let stmts = with_nest s 0 (fun () -> parse_lines s (fun () -> parse_stmt s)) in
      if stmts = [] then syntax_err t.pos (Msg.p "E0272" "`do { }` is empty");
      EDo (stmts, t.pos)
  | Kw "handle" ->
      advance s;
      let comp = with_nest s 0 (fun () -> parse_expr s) in
      let my_nest = s.nest in
      let arms = ref [] in
      let rec go () =
        let tk = peek s in
        match tk.tok with
        | Sym "|" ->
            advance s;
            let op, op_pos =
              match peek s with
              | { tok = Name n; pos; _ } when n = "pure" || (String.contains n '.' && not (is_upper_name n)) -> advance s; (n, pos)
              | t2 -> syntax_err t2.pos (Msg.p "E0375" "an arm of `handle` starts with an operation `Effect.op` or `pure`")
            in
            let pats = ref [] in
            while pat_start s do pats := parse_patom s :: !pats done;
            ignore (expect_sym s "->" "`->` after the patterns");
            let body = with_nest s (my_nest + 1) (fun () -> parse_expr s) in
            arms := { hop = op; hop_pos = op_pos; hpats = List.rev !pats; hbody = body; hpos = tk.pos } :: !arms;
            go ()
        | _ -> ()
      in
      go ();
      if !arms = [] then syntax_err t.pos (Msg.p "E0376" "`handle` needs at least one arm `| Effect.op patterns -> expression`");
      EHandle (comp, List.rev !arms, t.pos)
  | Kw "extern" -> (
      advance s;
      match ((next s).tok, (next s).tok) with
      | Str file, Str fn -> EExtern (file, fn, t.pos)
      | _ -> syntax_err t.pos (Msg.p "E0273" "write `extern \"module.wasm\" \"function\"`"))
  | _ -> expected s "an expression"

(* items of a { } or do { } until the closing `}` (consumed); each ends with `,` *)
and parse_lines : 'a. st -> (unit -> 'a) -> 'a list =
 fun s one ->
  let out = ref [] in
  let rec go () =
    no_extra_comma s;
    match (peek s).tok with
    | Sym "}" -> advance s
    | Eof -> expected s "`}`"
    | _ ->
        out := with_comma_hint s (fun () -> let x = one () in expect_comma s; x) :: !out;
        go ()
  in
  go ();
  List.rev !out

and parse_stmt s =
  match ((peek s).tok, (peek_at s 1).tok) with
  | Name n, Sym "<-" when is_lower_start n ->
      let t = next s in
      advance s;
      SBind (n, t.pos, parse_expr s)
  | Name n, Sym ":" when is_lower_start n -> (
      let t = next s in
      advance s;
      match classify s s.i with
      | `Ann -> SAnn (n, t.pos, parse_type s)
      | `Value -> SLet (n, t.pos, parse_expr s))
  | Sym "(", _ when destr_ahead s ->
      let t = peek s in
      let p = parse_patom s in
      ignore (expect_sym s ":" "`:`");
      SDestr (p, parse_expr s, t.pos)
  | Name n, Sym ":" when is_upper_name n ->
      syntax_err (peek s).pos (Msg.p "E0355" "a namespace can only be bound directly inside a file or a namespace (not inside `{ }` or `do { }`)")
  | _ -> SExpr (parse_expr s)

and destr_ahead s = match matching s s.i with Some j -> j + 1 < Array.length s.toks && s.toks.(j + 1).tok = Sym ":" | None -> false

and parse_atom s =
  let t = peek s in
  match t.tok with
  | Name n when n <> "" && n.[0] >= '0' && n.[0] <= '9' ->
      syntax_err t.pos (Msg.p "E0115" "`%s`: the version form can only be the value of `spec` in `project { }`" n)
  | Name n -> advance s; EVar (n, t.pos)
  | Num q -> advance s; ENum (NNum q, t.pos)
  | Float f -> advance s; ENum (NFloat f, t.pos)
  | Str x -> advance s; EStr (x, t.pos)
  | Interp parts ->
      advance s;
      EInterp
        (List.map
           (function
             | PText x -> IText x
             | PCode (toks, off) ->
                 (* \( expression ) (A52) *)
                 let sub = { toks = Array.of_list toks; i = 0; internal = s.internal; nest = 0 } in
                 let p = { t.pos with off } in
                 let e = parse_expr sub in
                 if (peek sub).tok <> Eof then expected sub "`)` (an interpolation `\\( )` holds one expression)";
                 ICode ([], e, p))
           parts,
         t.pos)
  | Sym "(" ->
      advance s;
      if (peek s).tok = Sym ")" then syntax_err t.pos (Msg.p "E0274" "`()` is not a value (the unit value is `Unit`)");
      let e = with_nest s 0 (fun () -> parse_expr s) in
      (match (peek s).tok with
      | Sym ")" -> advance s
      | tok ->
          let line, _ = Errors.linecol (peek s).pos in
          syntax_err t.pos (Msg.p "E0125" "this `(` is not closed: expected `)`, but found `%s` on line %d" (tok_text tok) line));
      EParen (e, t.pos)
  | Sym "[" ->
      advance s;
      let items = with_nest s 0 (fun () -> elems s "]") in
      (match items with [ (ERange _ as r) ] -> r | _ -> EList (items, t.pos))
  | Sym "%{" ->
      advance s;
      let items = with_nest s 0 (fun () -> elems s "}") in
      EMap (items, t.pos)
  | Sym "{" ->
      advance s;
      with_nest s 0 (fun () ->
          let items, last = parse_block_body s t.pos in
          EBlock (items, last, t.pos))
  | Sym "#record(" ->
      advance s;
      with_nest s 0 (fun () ->
          let c = ctor_name s "#record(" in
          let fields = field_list s in
          ERecord (fst c, snd c, fields, t.pos))
  | Sym "#copy(" ->
      advance s;
      with_nest s 0 (fun () ->
          let c = ctor_name s "#copy(" in
          if not (atom_start s) then expected s "the value to copy";
          let v = parse_atom s in
          let fields = field_list s in
          ECopy (fst c, snd c, v, fields, t.pos))
  | Sym "#re(" -> (
      advance s;
      match (next s) with
      | { tok = Str x; pos; _ } -> ignore (expect_sym s ")" "`)`"); ERe (x, pos, t.pos)
      | _ -> syntax_err t.pos (Msg.p "E0275" "`#re( )` takes exactly one string literal without `\\( )`"))
  | _ -> expected s "an expression"

and elems s close =
  let out = ref [] in
  let rec go () =
    match (peek s).tok with
    | Sym c when c = close -> advance s
    | Sym (".." | "..=" as r) when close = "]" -> (
        let rt = next s in
        match !out with
        | [ a ] ->
            if not (atom_start s) then syntax_err rt.pos (Msg.p "E0377" "a range needs its end: `[a .. b]` or `[a ..= b]`");
            let b = parse_atom s in
            if (peek s).tok <> Sym "]" then syntax_err (peek s).pos (Msg.p "E0378" "a range `[a .. b]` has exactly two ends");
            advance s;
            out := [ ERange (a, b, r = "..=", rt.pos) ];
            raise Exit
        | _ -> syntax_err rt.pos (Msg.p "E0378" "a range `[a .. b]` has exactly two ends"))
    | _ ->
        if prefix_start s then out := parse_prefix s :: !out
        else if atom_start s then out := parse_atom s :: !out
        else expected s (Printf.sprintf "an element or `%s`" close);
        go ()
  in
  (try go () with Exit -> ());
  List.rev !out

and ctor_name s what =
  match peek s with
  | { tok = Name n; pos; _ } when is_upper_name n -> advance s; (n, pos)
  | t -> syntax_err t.pos (Msg.p "E0276" "`%s` must start with a constructor name" what)

and field_list s =
  let out = ref [] in
  let rec go () =
    match (peek s).tok with
    | Sym ")" -> advance s
    | Sym "(" -> (
        advance s;
        match peek s with
        | { tok = Name f; pos; _ } when is_lower_start f ->
            advance s;
            let e = parse_expr s in
            ignore (expect_sym s ")" "`)`");
            out := (f, pos, e) :: !out;
            go ()
        | t -> syntax_err t.pos (Msg.p "E0277" "write a field as `(name expression)`"))
    | _ -> expected s "`(field expression)` or `)`"
  in
  go ();
  List.rev !out

(* bindings and the last expression of a { } (the `}` is consumed) *)
and parse_block_body s p =
  let lines = parse_lines s (fun () -> parse_item s ~block:true) in
  match List.rev lines with
  | [] -> syntax_err p (Msg.p "E0278" "`{ }` is empty (it needs an expression as its last item)")
  | IExpr e :: rest -> (List.rev rest, e)
  | _ :: _ -> syntax_err p (Msg.p "E0279" "the last item of `{ }` must be an expression, not a binding")

(* ---- bindings ---- *)
and deprecation s =
  match (peek s).tok with
  | Kw "deprecated" -> (
      let t = next s in
      let r = match (next s).tok with Str d -> Some (d, t.pos) | _ -> syntax_err t.pos (Msg.p "E0280" "write `deprecated \"description\"`") in
      if (peek s).tok = Kw "deprecated" then syntax_err (peek s).pos (Msg.p "E0293" "`deprecated` is written twice");
      r)
  | _ -> None

and classify s k =
  (* k: index of the first token of the right side *)
  let e = rhs_end s k in
  if e = k then syntax_err s.toks.(k).pos (Msg.p "E0281" "the right side of the binding is empty");
  match s.toks.(k).tok with
  | Sym "\\" | Kw ("case" | "do" | "extern" | "handle") | Sym "{" -> `Value
  | Sym "(" when matching s k = Some (e - 1) && (k + 1 >= Array.length s.toks || s.toks.(k + 1).tok <> Kw "has") -> `Value
  | Sym "(" when k + 1 < Array.length s.toks && s.toks.(k + 1).tok = Kw "has" -> `Ann
  | _ ->
      let rec arrow j depth =
        if j >= e then false
        else
          match s.toks.(j).tok with
          | Sym ("(" | "[" | "{" | "%{" | "#record(" | "#copy(" | "#re(") -> arrow (j + 1) (depth + 1)
          | Sym (")" | "]" | "}") -> arrow (j + 1) (depth - 1)
          | (Sym "->" | Kw "where") when depth = 0 -> true
          | _ -> arrow (j + 1) depth
      in
      if arrow k 0 then `Ann
      else match s.toks.(k).tok with Name n when is_type_head n -> `Ann | _ -> `Value

and binding_name s (t : token) n =
  if is_upper_name n && not (String.contains n '.' && s.internal) then
    syntax_err t.pos (Msg.p "E0282" "`%s`: a binding name must not start with an uppercase letter (types are defined with `type`)" n);
  if String.contains n '.' && not s.internal then
    syntax_err t.pos (Msg.p "E0283" "the binding name `%s` must not contain `.` (a full name can be written only on the left of an implementation, `%s @Type: ...`)" n n)

and parse_where s =
  let out = ref [] in
  while (peek s).tok = Kw "where" do
    advance s;
    let rec clause () =
      match ((peek s).tok, (peek_at s 1).tok) with
      | Name v, Kw "has" when is_lower_start v ->
          let vt = next s in
          advance s;
          let names = ref [] in
          let rec names_loop () =
            match ((peek s).tok, (peek_at s 1).tok) with
            | Name _, Kw "has" -> ()
            | Name n, _ -> let nt = next s in names := (n, nt.pos) :: !names; names_loop ()
            | _ -> ()
          in
          names_loop ();
          if !names = [] then syntax_err vt.pos (Msg.p "E0284" "write the names after `has`");
          out := (v, vt.pos, List.rev !names) :: !out;
          clause ()
      | _ -> ()
    in
    let before = List.length !out in
    clause ();
    if List.length !out = before then expected s "`type-variable has name...` after `where`"
  done;
  List.rev !out

and parse_item ?(block = false) s =
  if (peek s).tok = Kw "deprecated" then
    syntax_err (peek s).pos (Msg.p "E0295" "an item cannot start with `deprecated` (write `deprecated \"...\"` before the `,` of a binding or a type definition)");
  let t = peek s in
  match (t.tok, (peek_at s 1).tok) with
  | Name "ns", Name n when is_upper_name n ->
      syntax_err t.pos (Msg.p "E0299" "`ns` is not part of Ranuncula 0.11 (bind a namespace with `%s: { ... },`)" n)
  | Name name, Sym ":" when is_upper_name name && not (String.contains name '.') -> (
      (* a namespace `Name: { ... }` or an alias of a namespace `Name: Full.Name` (A50) *)
      advance s;
      advance s;
      match peek s with
      | { tok = Sym "{"; _ } ->
          advance s;
          let items = with_nest s 0 (fun () -> parse_lines s (fun () -> parse_item s)) in
          INs (name, t.pos, items)
      | { tok = Name target; pos; _ } when is_upper_name target && (match (peek_at s 1).tok with Comma | Sym "}" | Eof -> true | _ -> false) ->
          advance s;
          INsAlias (name, t.pos, target, pos)
      | t2 ->
          syntax_err t2.pos
            (Msg.p "E0388" "`%s: ...`: a name starting with an uppercase letter binds a namespace (`%s: { ... }`) or an alias of a namespace (`%s: Full.Name`); types are defined with `type`" name name name))
  | Kw "project", _ ->
      advance s;
      ignore (expect_sym s "{" "`{` after `project`");
      let entries =
        parse_lines s (fun () ->
            match ((peek s).tok, (peek_at s 1).tok) with
            | Name key, Sym ":" ->
                let kt = next s in
                advance s;
                let vt = next s in
                (match vt.tok with
                | Sym "[" ->
                    (* a list of strings (A60) *)
                    let rec strs acc =
                      match next s with
                      | { tok = Str str; pos; _ } -> strs ((str, pos) :: acc)
                      | { tok = Sym "]"; _ } -> List.rev acc
                      | t -> syntax_err t.pos (Msg.p "E0287" "invalid value in `project { }`")
                    in
                    let l = strs [] in
                    (key, kt.pos, "", vt.pos, Some l)
                | Name _ | Num _ | Float _ ->
                    let text = String.sub vt.pos.src.text vt.pos.off (vt.stop - vt.pos.off) in
                    (key, kt.pos, text, vt.pos, None)
                | _ -> syntax_err vt.pos (Msg.p "E0287" "invalid value in `project { }`"))
            | _ -> expected s "`key: value` in `project { }`")
      in
      IProject (entries, t.pos)
  | Kw "type", _ -> IType (parse_typedef s)
  | Kw "effect", _ ->
      advance s;
      let nt = next s in
      let name =
        match nt.tok with
        | Name n when is_upper_name n && not (String.contains n '.') -> n
        | _ -> syntax_err nt.pos (Msg.p "E0379" "an effect name starts with an uppercase letter and has no `.`")
      in
      let params = ref [] in
      while (match (peek s).tok with Name v -> is_lower_start v | _ -> false) do
        let v = next s in
        params := ((match v.tok with Name v -> v | _ -> ""), v.pos) :: !params
      done;
      ignore (expect_sym s "{" "`{` after the effect name");
      let ops =
        parse_lines s (fun () ->
            match ((peek s).tok, (peek_at s 1).tok) with
            | Name op, Sym ":" when is_lower_start op && not (String.contains op '.') ->
                let ot = next s in
                advance s;
                (op, ot.pos, parse_type s)
            | _ -> expected s "an operation `name: type` in `effect { }`")
      in
      IEffect { ename = name; epos = nt.pos; eparams = List.rev !params; eops = ops }
  | Kw "alias", _ ->
      advance s;
      let nt = next s in
      let name = match nt.tok with Name n when is_upper_name n -> n | _ -> syntax_err nt.pos (Msg.p "E0288" "a type name starts with an uppercase letter") in
      let params = ref [] in
      while (match (peek s).tok with Name v -> is_lower_start v | _ -> false) do
        let v = next s in
        params := ((match v.tok with Name v -> v | _ -> ""), v.pos) :: !params
      done;
      ignore (expect_sym s ":" "`:`");
      let ty = parse_type s in
      IAlias (name, nt.pos, List.rev !params, ty, deprecation s)
  | Name n, Sym "@" ->
      advance s;
      (* the left side of an implementation can be a full name (A71): `Geo.area @Hex:` *)
      if is_upper_name n then
        syntax_err t.pos (Msg.p "E0282" "`%s`: a binding name must not start with an uppercase letter (types are defined with `type`)" n);
      advance s;
      let ty = parse_tatom s in
      (* `name @T1 @T2: ...`: an implementation of a declaration with two or more kinds of holes (A58) *)
      let rec more acc = match (peek s).tok with Sym "@" -> advance s; more (parse_tatom s :: acc) | _ -> List.rev acc in
      let ty = match more [] with [] -> ty | rest -> TApp (TName ("#ats", t.pos), ty :: rest, t.pos) in
      ignore (expect_sym s ":" "`:` after the implementation's type");
      IImpl (n, t.pos, ty, parse_expr s)
  | Name n, Sym ":" -> (
      advance s;
      binding_name s t n;
      advance s;
      match classify s s.i with
      | `Ann ->
          let ty = parse_type s in
          (match (peek s).tok with
          | Num _ | Float _ | Str _ | Interp _ | Sym ("[" | "%{" | "#record(" | "#copy(" | "#re(" | "\\") ->
              let head = match ty with TName (h, _) | TApp (TName (h, _), _, _) -> h | _ -> "" in
              syntax_err (peek s).pos
                (Msg.p "E0296" "`%s: %s ...` is read as a type annotation, because its right side starts with the type name `%s`, and a type cannot contain what follows" n head head)
          | _ -> ());
          let cons = parse_where s in
          IAnn (n, t.pos, ty, cons, deprecation s)
      | `Value ->
          let e = parse_expr s in
          IValue (n, t.pos, e, deprecation s))
  | Sym "(", _ when destr_ahead s ->
      let p = parse_patom s in
      ignore (expect_sym s ":" "`:`");
      IDestr (p, parse_expr s, t.pos)
  | _ ->
      if not block then
        (match t.tok with
        | Name n when is_upper_name n -> syntax_err t.pos (Msg.p "E0289" "expected a binding; `%s` starts with an uppercase letter (types are defined with `type`)" n)
        | Kw k when (peek_at s 1).tok = Sym ":" -> syntax_err t.pos (Msg.p "E0297" "`%s` is a reserved word and cannot be a name" k)
        | _ -> syntax_err t.pos (Msg.p "E0290" "expected a binding `name: value` (an expression cannot stand alone here)"));
      IExpr (parse_expr s)

and parse_typedef s =
  advance s;
  let nt = next s in
  let name =
    match nt.tok with
    | Name n when is_upper_name n && not (String.contains n '.') -> n
    | _ -> syntax_err nt.pos (Msg.p "E0288" "a type name starts with an uppercase letter")
  in
  let params = ref [] in
  while (match (peek s).tok with Name v -> is_lower_start v | _ -> false) do
    let v = next s in
    params := ((match v.tok with Name v -> v | _ -> ""), v.pos) :: !params
  done;
  ignore (expect_sym s ":" "`:` after the type name");
  let ctor () =
    (match (peek s).tok with
    | Sym "|" -> advance s
    | _ -> syntax_err (peek s).pos (Msg.p "E0298" "write `|` before every constructor of a type, also the first one (`type %s: | %s ...`)" name (tok_text (peek s).tok)));
    let ct = next s in
    match ct.tok with
    | Name c when is_upper_name c && not (String.contains c '.') ->
        let fields = ref [] and strict = ref [] in
        let bang () = match (peek s).tok with Sym "!" -> advance s; true | _ -> false in
        let rec go () =
          match ((peek s).tok, (peek_at s 1).tok) with
          | Sym "(", Name f when is_lower_start f && (peek_at s 2).tok <> Sym ")" && (match (peek_at s 2).tok with Sym "->" -> false | _ -> true) ->
              advance s;
              let ft = next s in
              let b = bang () in
              (* `(name !Type)`: after `!` comes a type atom, like a positional field *)
              let ty = if b then parse_tatom s else parse_type s in
              (match (peek s).tok with
              | Sym ")" -> ()
              | _ when b -> syntax_err (peek s).pos (Msg.p "E0392" "after `!` comes one type; wrap an applied type in parentheses: `(%s !(List Num))`" f)
              | _ -> ());
              ignore (expect_sym s ")" "`)`");
              fields := FNamed (f, ft.pos, ty) :: !fields;
              strict := b :: !strict;
              go ()
          | Sym "!", _ ->
              let bt = next s in
              if not (tatom_start s) then syntax_err bt.pos (Msg.p "E0391" "write a type after `!` (`!Num`, `!(List Num)`)");
              fields := FPos (parse_tatom s) :: !fields;
              strict := true :: !strict;
              go ()
          | _ -> if tatom_start s then (fields := FPos (parse_tatom s) :: !fields; strict := false :: !strict; go ())
        in
        go ();
        { cname = c; cpos = ct.pos; cfields = List.rev !fields; cstrict = List.rev !strict }
    | _ -> syntax_err ct.pos (Msg.p "E0291" "a constructor name starts with an uppercase letter")
  in
  let ctors = ref [ ctor () ] in
  while (peek s).tok = Sym "|" do ctors := ctor () :: !ctors done;
  let derive = ref [] and dep = ref None in
  let rec tail () =
    match (peek s).tok with
    | Kw "derive" ->
        let dt = next s in
        let before = List.length !derive in
        while (match (peek s).tok with Name _ -> true | _ -> false) do
          let x = next s in
          derive := ((match x.tok with Name n -> n | _ -> ""), x.pos) :: !derive
        done;
        if List.length !derive = before then syntax_err dt.pos (Msg.p "E0292" "write the names to derive after `derive`");
        tail ()
    | Kw "deprecated" ->
        if !dep <> None then syntax_err (peek s).pos (Msg.p "E0293" "`deprecated` is written twice");
        dep := deprecation s;
        tail ()
    | _ -> ()
  in
  tail ();
  { tname = name; tpos = nt.pos; tparams = List.rev !params; tctors = List.rev !ctors; tderive = List.rev !derive; tdep = !dep }

(* a whole source: items, each ending with `,`. With ~exprs, an expression item is read as IExpr instead of
   being the error E0290 (rana test -e; N111) *)
(* `!` marks a strict field (A62) and can only be written in the constructors of `type`: the definitions from `type` to
   its `,` are where the parser reads it, and a `!` anywhere else is an error here, before other syntax errors *)
let check_bangs toks =
  let depth = ref 0 and in_type = ref None in
  List.iter
    (fun (t : token) ->
      match t.tok with
      | Kw "type" when !in_type = None -> in_type := Some !depth
      | Sym ("(" | "[" | "{" | "%{" | "#record(" | "#copy(" | "#re(") -> incr depth
      | Sym (")" | "]" | "}") -> decr depth; (match !in_type with Some d when !depth < d -> in_type := None | _ -> ())
      | Sym "," -> (match !in_type with Some d when d = !depth -> in_type := None | _ -> ())
      | Sym "!" when !in_type = None ->
          syntax_err t.pos (Msg.p "E0390" "`!` marks a strict field and can only be written before the type of a field of a constructor in `type` (`type Point: | Point !Num !Num,`)")
      | _ -> ())
    toks

let parse_source ?(internal = false) ?(exprs = false) toks =
  check_bangs toks;
  let s = { toks = Array.of_list toks; i = 0; internal; nest = 0 } in
  let items = ref [] in
  let rec go () =
    no_extra_comma s;
    match (peek s).tok with
    | Eof -> ()
    | Sym "}" -> syntax_err (peek s).pos (Msg.p "E0294" "this `}` has no matching `{`")
    | _ ->
        items :=
          with_comma_hint s (fun () ->
              let x = parse_item s ~block:exprs in
              (match (peek s).tok with
              | Sym "}" -> syntax_err (peek s).pos (Msg.p "E0294" "this `}` has no matching `{`")
              | _ -> expect_comma s);
              x)
          :: !items;
        go ()
  in
  go ();
  List.rev !items

let parse ?(internal = false) ?(exprs = false) src = parse_source ~internal ~exprs (tokenize ~internal src)

(* a type alone (built-in signatures) *)
let parse_type_text src =
  let s = { toks = Array.of_list (tokenize ~internal:true src); i = 0; internal = true; nest = 0 } in
  let ty = parse_type s in
  if (peek s).tok <> Eof then expected s "the end of the type";
  ty
