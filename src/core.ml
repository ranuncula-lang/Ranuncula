(* The core syntax that the type checker reads. Desugar lowers the surface syntax (Syntax) into it.

   Type expressions are written as core expressions too: Var "Num", App (Var "List", [a]), App (Var "->", [a; b]),
   type variables Var "a", holes Var "_a" and App (Var "_m", [a]). A type annotation used as the right side of a binding
   is wrapped as App (Var "#ann", [type]). An effect row is App (Var "#row", [effect...; tail]) where the tail is
   Var "#closed" for a closed row or a type variable. *)
open Errors

type num = Syntax.num = NNum of Rat.t | NFloat of float

type expr =
  | Var of string * pos
  | Num of num * pos
  | Str of string * pos
  | App of expr * expr list * pos
  | Lam of expr list * expr * pos (* parameter types; parameters are referred to as %1 %2 ... *)
  | Bind of string * expr * expr * pos (* a binding visible in its own right side and in the body *)
  | SLam of int * expr * pos (* a \ inserted by expansion; arguments are #s1 #s2 ... *)
  | Sugar of string * (expr * bool) list * pos (* "record" and "copy", expanded at the name resolution stage *)
  | Case of expr * arm list * pos
  | Destr of pat * expr * expr * pos (* destructuring: the value of the pattern's variables, in the body *)
  | LetRec of (string * pos * expr option * expr) list * expr * pos (* unordered group: name, annotation type, right side *)
  | At of expr * expr * pos (* name @Type *)
  | Handle of expr * harm list * pos (* handle c | E.op pats -> body ...: each arm is a lambda taking the operation's arguments and `#resume` *)

and harm = { hop : string; hop_pos : pos; hfn : expr (* for hop = "pure": a lambda of one parameter *) }

and pat =
  | PWild of pos
  | PVar of string * pos
  | PLit of expr
  | PCon of string * pos * parg list
  | PList of pat list * (string * pos) option * pat list * pos

and parg = APat of pat | AField of string * pos * pat option
and arm = { pats : pat list (* alternatives *); guard : expr option; body : expr; arm_pos : pos }

let pos_of = function
  | Var (_, p) | Num (_, p) | Str (_, p) | App (_, _, p) | Lam (_, _, p) | Bind (_, _, _, p) | SLam (_, _, p) | Sugar (_, _, p)
  | Case (_, _, p) | Destr (_, _, _, p) | LetRec (_, _, p) | At (_, _, p) | Handle (_, _, p) ->
      p

let pat_pos = function PWild p | PVar (_, p) | PCon (_, p, _) | PList (_, _, _, p) -> p | PLit e -> pos_of e

let ann t = App (Var ("#ann", pos_of t), [ t ], pos_of t)
let is_ann = function App (Var ("#ann", _), [ _ ], _) -> true | _ -> false
let ann_body = function App (Var ("#ann", _), [ t ], _) -> t | t -> t

let rec pat_var_names = function
  | PVar (n, _) -> [ n ]
  | PCon (_, _, args) ->
      List.concat_map (function APat q -> pat_var_names q | AField (f, _, None) -> [ f ] | AField (_, _, Some q) -> pat_var_names q) args
  | PList (f, r, b, _) -> List.concat_map pat_var_names f @ (match r with Some (n, _) -> [ n ] | None -> []) @ List.concat_map pat_var_names b
  | _ -> []
