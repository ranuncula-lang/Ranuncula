(* 型検査と中間表現への変換

   - Hindley-Milner 型推論 (レベルによる一般化)
   - 直和型は名前付きの型として扱い、関数型との単一化で1段展開する (types.ml)
   - 型による実装の選択: 注釈 + 具体化した定義の並びを「グループ」として持ち、
     名前の各出現を穴 (ph) として記録し、定義の終わりに解決する。
     解決できず型変数が残るものは、トップレベル定義の辞書引数に回す (辞書渡し)。 *)
open Types
open Errors
module A = Parser
module R = Runtime

let d_int = { dname = "Int"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_float = { dname = "Float"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_text = { dname = "Text"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_type = { dname = "Type"; arity = 0; is_sum = false; ctors = []; cnames = []; dns = None }
let d_array = { dname = "Array"; arity = 1; is_sum = false; ctors = []; cnames = []; dns = None }
let max_depth = 64

type scheme = { sty : ty; mutable cons : (group * ty) list }

and group = {
  gname : string; (* 表示名 (root からの完全な名前) *)
  gscheme : scheme;
  mutable insts : instance list;
  gparent : group option; (* 孤児の実装を足した名前 m.N の、元の名前の実装の集まり *)
  gns : string list option; (* 宣言した名前空間 (None は初期環境) *)
}

and instance = {
  igroup : group;
  iderived : bool; (* #derive が作った実装 (本体の中で = と show を集まり全体として使う) *)
  islot : int;
  mutable ischeme : scheme; (* 制約は解決後に入る *)
  mutable skolems : rigid list;
  mutable gens : tvar list;
  mutable ipending : ph list;
  mutable ibody : R.code;
  mutable state : [ `Pending | `Solving | `Done ];
  mutable self_refs : ph list;
}

and ph = {
  hole : R.hole;
  pgroup : group option; (* None は自分自身への参照 *)
  pty : ty;
  hops : int;
  ppos : pos;
  depth : int;
  mutable is_self : bool;
}

type frame =
  | FDicts
  | FLam of ty list
  | FBind of bind_frame

and bind_frame = { bname : string; mutable mono : ty option; mutable bscheme : scheme option }

type gdef = { name : string; slot : int; gsch : scheme; is_lambda : bool }

type entry =
  | GDef of gdef
  | GSelf of self_mono (* 定義中の自分自身 (単相の再帰) *)
  | GGroup of group
  | GTent of tent (* 注釈付きの定義を検査中。実装か多相関数かは検査後に決まる *)
  | GAnn of scheme (* 分類の段階: 注釈付きの名前は注釈の型だけで参照する *)

and self_mono = { stype : ty; mutable refs : ph list }
and tent = { tgroup : group; mutable occ : ph list }

module SMap = Map.Make (String)

type varmap = { vlevel : int; mutable vars : (string * ty) list; mutable order : ty list }

(* 名前空間 (仕様「名前空間」)。root は npath = [] *)
type nsenv = {
  npath : string list;
  nparent : nsenv option;
  ndefs : (string, entry) Hashtbl.t; (* 値の名前 *)
  ntypes : (string, tentry) Hashtbl.t; (* 型の名前 *)
  nchildren : (string, nsenv) Hashtbl.t;
}

(* 名前空間の型: 別名は使うときに (循環を調べながら) 変換する *)
and tentry = TDone of tdef | TAlias of alias_def

and alias_def = { an : int; abody : A.expr; ans : nsenv; mutable astate : [ `Todo | `Doing | `Done of tdef ] }

(* ---- 状態 ---- *)
let pending_apps_reset_hook = ref (fun () -> ())
let pending_apps_reset () = !pending_apps_reset_hook ()
let level = ref 0
let scope : frame list ref = ref [] (* 先頭が一番内側 *)
let pending : ph list ref = ref []
let globals : (string, entry) Hashtbl.t = Hashtbl.create 64 (* プレリュードの名前 *)

let new_ns path parent =
  { npath = path; nparent = parent; ndefs = Hashtbl.create 16; ntypes = Hashtbl.create 8; nchildren = Hashtbl.create 8 }

let root = ref (new_ns [] None)

(* 検査中の名前空間 (None はプレリュード) *)
let cur_ns : nsenv option ref = ref None

(* 式の中の型の定義 *)
let local_types : tdef SMap.t ref = ref SMap.empty

let full_name path n = String.concat "." (path @ [ n ])
let is_prefix pre l = let rec go a b = match (a, b) with [], _ -> true | x :: a, y :: b when x = y -> go a b | _ -> false in go pre l

let base_tenv =
  List.fold_left (fun m d -> SMap.add d.dname (D d) m) SMap.empty [ d_int; d_float; d_text; d_type; d_array ]

let tenv = ref base_tenv
let codes : R.code option array ref = ref [||]
let ncodes = ref 0
let printable : gdef list ref = ref [] (* 表示用: 辞書引数のないトップレベル定義 *)
let report : (string * string) list ref = ref [] (* check コマンド用 *)
let in_prelude = ref true
let warnings : (pos * string) list ref = ref [] (* 警告 (仕様「診断」) *)

(* 1つのトップレベル定義の中の型変数の名前 (仕様「型変数の範囲」)。注釈の型変数もここに入る *)
let def_vm = ref { vlevel = 1; vars = []; order = [] }

(* プレリュードの定義。糖構文が挿入する名前はここを引く (仕様「展開の段階」) *)
let prelude_globals : (string, entry) Hashtbl.t option ref = ref None
let prelude_prefix = "#prelude."

(* プレリュードの型の環境 (テストの Test 型を引く) *)
let prelude_tenv : tdef SMap.t option ref = ref None

(* 利用者が書いたトップレベルの定義 (書かれた順): 名前、スロット、型、#sum が自動で定義したものか *)
let user_defs : (string * int * scheme * bool) list ref = ref []

let warn pos msg = if not !in_prelude then warnings := (pos, msg) :: !warnings

(* 名前空間 ns から外側へ (root の手前まで) *)
let rec lookup_chain get ns name =
  match get ns name with
  | Some e -> Some e
  | None -> (match ns.nparent with Some p -> lookup_chain get p name | None -> None)

(* root からの完全な名前 a.b.x: 名前空間の名前を前から辿り、残りを定義の名前とする *)
let lookup_qualified get name =
  if not (String.contains name '.') then None
  else
    let segs = String.split_on_char '.' name in
    let rec go ns = function
      | s :: (_ :: _ as rest) when Hashtbl.mem ns.nchildren s -> (
          match go (Hashtbl.find ns.nchildren s) rest with
          | Some e -> Some e
          | None -> if ns == !root then None else get ns (String.concat "." (s :: rest)))
      | segs -> if ns == !root then None else get ns (String.concat "." segs)
    in
    go !root segs

(* 初期環境の名前空間 (仕様「初期環境の名前空間」) *)
let initial_namespaces = [ "int"; "float"; "text"; "array"; "test"; "result" ]

let prelude_value name =
  match !prelude_globals with Some t -> Hashtbl.find_opt t name | None -> Hashtbl.find_opt globals name

(* 値の名前: 式の中の束縛 (呼び出し側で先に探す) → 名前空間を内側から → 完全な名前 → 初期環境 *)
let resolve_value name =
  match !cur_ns with
  | None -> Hashtbl.find_opt globals name
  | Some ns -> (
      let get ns n = Hashtbl.find_opt ns.ndefs n in
      match lookup_chain get ns name with
      | Some e -> Some e
      | None -> (
          match lookup_qualified get name with
          | Some e -> Some e
          | None ->
              (* 利用者の名前空間が初期環境の名前空間 (int など) を隠していれば、初期環境の int.x は見えない *)
              let first = match String.index_opt name '.' with Some k -> String.sub name 0 k | None -> "" in
              if first <> "" && Hashtbl.mem !root.nchildren first then None else prelude_value name))

(* 実装の集まり (孤児の実装を足した名前では、元の集まりのうち同じ型でないもの) *)
let rec all_insts g =
  match g.gparent with
  | None -> g.insts
  | Some p ->
      g.insts @ List.filter (fun i -> not (List.exists (fun o -> alpha_eq o.ischeme.sty i.ischeme.sty) g.insts)) (all_insts p)

(* 実装を持つ名前を、実装の集まりを引き継がない新しい束縛で隠す場合の警告 (仕様「型による実装の選択」) *)
let warn_hides_entry name pos = function
  | Some (GGroup g) when all_insts g <> [] ->
      warn pos
        (Printf.sprintf "`%s` の新しい束縛が、実装を持つ名前 `%s` を隠します (元の名前の実装の集まりは変わりません)" name name)
  | _ -> ()

let warn_hides name pos = warn_hides_entry name pos (resolve_value name)

let reset () =
  level := 0; scope := []; pending := []; Hashtbl.reset globals; tenv := base_tenv;
  root := new_ns [] None; cur_ns := None; local_types := SMap.empty;
  codes := [||]; ncodes := 0; printable := []; report := []; in_prelude := true; clear_trail ();
  warnings := []; prelude_globals := None; prelude_tenv := None; user_defs := []

let set_level l = level := l; unfold_level := l
let depth () = List.length !scope - 1 (* 辞書フレーム (一番外側) までの距離 *)

let is_type_name n =
  let upper c = c >= 'A' && c <= 'Z' in
  n = "->" || (String.length n > 0 && upper n.[0])
  || (String.contains n '.' && (let k = String.rindex n '.' in k + 1 < String.length n && upper n.[k + 1]))

let is_annotation name rhs =
  (not (is_type_name name)) && match A.first_name rhs with Some h -> is_type_name h | None -> false

(* `%` の後ろが数字だけで、0 で始まるもの (`%0`, `%01`) はエラー (仕様「位置による参照」) *)
let pct_invalid n =
  let l = String.length n in
  l > 1 && n.[0] = '%' && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub n 1 (l - 1)) && n.[1] = '0'

let pct_index n =
  let l = String.length n in
  if l > 1 && n.[0] = '%' && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub n 1 (l - 1)) then
    (if n.[1] = '0' then None else int_of_string_opt (String.sub n 1 (l - 1)))
  else None

let check_pct name pos =
  if pct_invalid name then
    type_err pos (Printf.sprintf "`%s`: `%%` の後ろは 0 で始まらない10進数で書いてください" name)

let unify_at a b pos what =
  try unify a b
  with Unify_fail ->
    let names = Hashtbl.create 8 in
    let sa = show_type ~names a in
    let sb = show_type ~names b in
    type_err pos (Printf.sprintf "%s: `%s` と `%s` が一致しません" what sa sb)

(* 値を型 expected の位置に置く (関数の引数) *)
let flow_at expected actual pos what =
  try unify_flow expected actual
  with Unify_fail ->
    let names = Hashtbl.create 8 in
    let se = show_type ~names expected in
    let sa = show_type ~names actual in
    let hint =
      match (prune expected, prune actual) with
      | TCon (d, _), TFun _ when d.is_sum ->
          " (関数型の値は、直和型の型注釈と照らし合わせた場合にだけ直和型の値になります)"
      | TFun _, TCon (d, _) when d.is_sum ->
          " (直和型と関数型は別の型です。直和型の値を場合分けできるのは、関数適用の先頭に置いた場合だけです)"
      | _ -> ""
    in
    type_err pos (Printf.sprintf "%s: `%s` の位置に `%s` の値は置けません%s" what se sa hint)

let check_at expected actual pos what =
  try unify_check expected actual
  with Unify_fail ->
    let names = Hashtbl.create 8 in
    let se = show_type ~names expected in
    let sa = show_type ~names actual in
    let rec returns_sum t = match prune t with TFun (_, b) -> returns_sum b | TCon (d, _) -> d.is_sum | _ -> false in
    let hint =
      if returns_sum expected then " (直和型の値の定義では、アームを呼んだ結果の型 r をそのまま返す必要があります)" else ""
    in
    type_err pos (Printf.sprintf "%s: 注釈 `%s` と定義 `%s` が一致しません%s" what se sa hint)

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

(* ---- 型の式 ---- *)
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
  match SMap.find_opt name !local_types with
  | Some d -> Some d
  | None -> (
      match !cur_ns with
      | None -> SMap.find_opt name !tenv
      | Some ns -> (
          let get ns n = Option.map (fun t -> (ns, t)) (Hashtbl.find_opt ns.ntypes n) in
          let found = match lookup_chain get ns name with Some x -> Some x | None -> lookup_qualified get name in
          match found with
          | Some (_, TDone d) -> Some d
          | Some (_, TAlias a) -> Some (force_alias name a pos)
          | None -> SMap.find_opt name !tenv))

(* 別名を変換する。別名どうしが互いを含む場合はエラー (仕様「型の定義」) *)
and force_alias name a pos =
  match a.astate with
  | `Done d -> d
  | `Doing -> type_err pos (Printf.sprintf "別名 `%s` が自分自身を含んでいます。再帰する型は `Sum` で定義してください" name)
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
  | None -> type_err pos (Printf.sprintf "型 `%s` は定義されていません" name)
  | Some (D d) ->
      if d.arity <> List.length args then
        type_err pos (Printf.sprintf "型 `%s` には引数が %d 個必要です (%d 個あります)" name d.arity (List.length args));
      TCon (d, args)
  | Some (Alias (n, tmpl)) ->
      if n <> List.length args then
        type_err pos (Printf.sprintf "型 `%s` には引数が %d 個必要です (%d 個あります)" name n (List.length args));
      subst_params tmpl args

let rec conv_type ?nparams (vm : varmap option) e =
  match e with
  | A.Var (name, pos) -> (
      check_pct name pos;
      match pct_index name with
      | Some k -> (
          match nparams with
          | None -> type_err pos "型の並びの中の `%n` は 0.x の間は扱いません (型の定義の中でのみ使えます)"
          | Some n ->
              if k < 1 || k > n then type_err pos (Printf.sprintf "`%s` に対応する引数がありません" name);
              TParam (k - 1))
      | None ->
          if name = "Sum" || name = "Fields" then type_err pos (Printf.sprintf "`%s` は型の定義の右辺でのみ使えます" name);
          if name = "->" then type_err pos "`->` には引数の型と返り値の型が必要です";
          if is_type_name name then type_app name [] pos
          else (
            match vm with
            | None -> type_err pos (Printf.sprintf "ここでは型変数 `%s` は使えません" name)
            | Some vm -> vm_get vm name))
  | A.App (A.Var (name, _), args, pos) when name = "->" ->
      if List.length args < 2 then type_err pos "`->` には引数の型と返り値の型が必要です";
      let ts = List.map (conv_type ?nparams vm) args in
      let rev = List.rev ts in
      fun_chain (List.rev (List.tl rev)) (List.hd rev)
  | A.App (A.Var (name, _), _, pos) when name = "Sum" || name = "Fields" ->
      type_err pos (Printf.sprintf "`%s` は型の定義の右辺でのみ使えます" name)
  | A.App (A.Var (name, _), args, pos) when is_type_name name ->
      type_app name (List.map (conv_type ?nparams vm) args) pos
  | e -> type_err (A.pos_of e) "型の式として正しくありません"

let () = conv_type_ref := fun n body -> conv_type ~nparams:n None body

let annotation_scheme e =
  let vm = { vlevel = generic; vars = []; order = [] } in
  let t = conv_type (Some vm) e in
  { sty = t; cons = [] }

let reserved_types = [ "Type"; "Int"; "Float"; "Text"; "Array"; "->"; "Sum"; "Fields" ]

let define_type ?(local = false) name rhs =
  let add name d =
    if local then local_types := SMap.add name d !local_types
    else match !cur_ns with
      | Some ns -> Hashtbl.replace ns.ntypes name (TDone d)
      | None -> tenv := SMap.add name d !tenv
  in
  if List.mem name reserved_types then
    type_err (A.pos_of rhs) (Printf.sprintf "初期環境の型の名前 `%s` は定義し直せません" name);
  let n, body =
    match rhs with
    | A.Lam (params, body, _) ->
        List.iter
          (function A.Var ("Type", _) -> () | p -> type_err (A.pos_of p) "型の定義の引数は `Type` のみ対応しています")
          params;
        (List.length params, body)
    | _ -> (0, rhs)
  in
  let head = match body with A.App (f, _, _) -> f | b -> b in
  (match head with
  | A.Var ("Sum", _) ->
      let d = { dname = name; arity = n; is_sum = true; ctors = []; cnames = []; dns = None } in
      add name (D d); (* 再帰的な参照のため先に登録する *)
      let ctors = match body with A.App (_, args, _) -> args | _ -> [] in
      if ctors = [] then type_err (A.pos_of body) "`Sum` には `(Fields ...)` が1つ以上必要です";
      d.cnames <- (match List.assq_opt rhs !Desugar.sum_ctors with Some ns -> ns | None -> []);
      d.ctors <-
        List.map
          (function
            | A.Var ("Fields", _) -> []
            | A.App (A.Var ("Fields", _), fs, _) -> List.map (conv_type ~nparams:n None) fs
            | c -> type_err (A.pos_of c) "`Sum` の引数は `(Fields ...)` で書いてください")
          ctors
  | _ ->
      let rec mentions = function
        | A.Var (v, _) -> v = name
        | A.App (f, args, _) -> mentions f || List.exists mentions args
        | _ -> false
      in
      if mentions body then
        type_err (A.pos_of body)
          (Printf.sprintf "別名 `%s` が自分自身を含んでいます。再帰する型は `Sum` で定義してください" name);
      add name (Alias (n, conv_type ~nparams:n None body)));
  if not !in_prelude then report := (name, "型") :: !report

let prim_type name sig_ =
  let src = make_source (Printf.sprintf "<組み込み %s>" name) sig_ in
  let sch = annotation_scheme (A.parse src) in
  let t, _, _ = instantiate !level sch in
  t

(* ---- 推論 ---- *)
(* 関数適用。先頭の型が未定なら、場合分けか関数呼び出しかの判断を保留する (仕様「値の表現」) *)
type app = { mutable head : ty; mutable args : (ty * pos) list; result : ty; alevel : int; apos : pos }

let pending_apps : app list ref = ref []
let () = pending_apps_reset_hook := fun () -> pending_apps := []

(* 先頭の型が決まっている限り引数を1つずつ渡す。最後まで渡せたら true *)
let rec try_app app =
  match app.args with
  | [] ->
      unify_at app.result app.head app.apos "関数適用の結果の型が合いません";
      true
  | (ta, pos) :: rest -> (
      let step p r =
        flow_at p ta pos "引数の型が合いません";
        app.head <- r;
        app.args <- rest;
        try_app app
      in
      match prune app.head with
      | TVar _ -> false
      | TFun (p, r) -> step p r
      | TCon (d, targs) when d.is_sum -> (
          (* 場合分け: 直和型を1段展開する。r は展開ごとに新しい型変数 *)
          match unfold d targs app.alevel with TFun (p, r) -> step p r | _ -> assert false)
      | t -> type_err pos (Printf.sprintf "関数ではない値 (型 `%s`) に引数を適用しています" (show_type t)))

(* 定義の推論の終わり: 決まらない先頭は関数型とする *)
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
            unify_at h (TFun (p, r)) pos "関数ではありません"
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
  | A.Num (A.NInt i, _) -> (TCon (d_int, []), R.lit (R.VInt i))
  | A.Num (A.NBig s, pos) -> type_err pos (Printf.sprintf "整数リテラル `%s` は Int の範囲 (64bit) に収まりません" s)
  | A.Num (A.NFloat f, _) -> (TCon (d_float, []), R.lit (R.VFloat f))
  | A.Str (s, _) -> (TCon (d_text, []), R.lit (R.VText s))
  | A.App (f, args, _) ->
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
  | A.Bind (name, rhs, body, pos) -> infer_bind name rhs body pos
  | A.Sugar (_, _, pos) | A.SumDef (_, _, pos) | A.DeriveDef (_, _, pos) -> type_err pos "内部エラー: 展開されていない糖構文"

and infer_var name pos =
  check_pct name pos;
  if name = "_" then type_err pos "`_` は予約された記号なので、値として使えません";
  let plen = String.length prelude_prefix in
  if String.length name > plen && String.sub name 0 plen = prelude_prefix then
    infer_prelude_name (String.sub name plen (String.length name - plen)) pos
  else
  match pct_index name with
  | Some k ->
      let rec find i = function
        | FLam ts :: _ ->
            if k < 1 || k > List.length ts then
              type_err pos (Printf.sprintf "`%s` に対応する引数がありません (引数は %d 個)" name (List.length ts));
            (List.nth ts (k - 1), R.Ref (i, k - 1))
        | _ :: rest -> find (i + 1) rest
        | [] -> type_err pos (Printf.sprintf "`%s` はラムダの外では使えません" name)
      in
      find 0 !scope
  | None -> (
      if is_type_name name then
        type_err pos (Printf.sprintf "型の名前 `%s` を値として使うことは 0.x の間は扱いません" name);
      let rec find_local i = function
        | FBind b :: _ when b.bname = name ->
            let t =
              match (b.bscheme, b.mono) with
              | Some s, _ -> let t, _, _ = instantiate !level s in t
              | None, Some m -> m
              | None, None -> assert false
            in
            Some (t, R.Ref (i, 0))
        | _ :: rest -> find_local (i + 1) rest
        | [] -> None
      in
      match find_local 0 !scope with
      | Some r -> r
      | None -> infer_entry ~user:true (resolve_value name) name pos)

(* 糖構文が挿入した名前: 初期環境の定義を引く *)
and infer_prelude_name name pos = infer_entry (prelude_value name) name pos

and infer_entry ?(user = false) entry name pos =
          match entry with
          | Some (GAnn sch) ->
              let t, _, _ = instantiate !level sch in
              (t, R.lit (R.VInt 0L))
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
              (* 利用者の名前空間が隠した初期環境の名前空間 (int など) の組み込みは見えない *)
              let hidden =
                user && !cur_ns <> None
                && match String.index_opt name '.' with
                   | Some k -> Hashtbl.mem !root.nchildren (String.sub name 0 k)
                   | None -> false
              in
              match (if hidden then None else Prims.find name) with
              | Some (sig_, _, _) -> (prim_type name sig_, R.lit (Prims.value name))
              | None -> type_err pos (Printf.sprintf "名前 `%s` は定義されていません" name))

(* ---- 式の中の束縛 (ローカル) ---- *)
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
    (match resolve_value name with
    | Some (GGroup g) when (not (locally_bound name)) && alpha_eq (annotation_scheme rhs).sty g.gscheme.sty ->
        type_err pos
          (Printf.sprintf "式の中で、実装を持つ名前 `%s` に同じ型の注釈を付け直して実装を追加することはできません" name)
    | _ -> ());
    let ann_t = conv_type (Some !def_vm) rhs in
    match body with
    | A.Bind (n2, rhs2, body2, pos2) when n2 = name && not (is_annotation n2 rhs2) ->
        local_def name rhs2 body2 pos2 (Some ann_t)
    | _ -> type_err pos (Printf.sprintf "型注釈 `%s` の直後に同じ名前の定義がありません" name)
  end
  else local_def name rhs body pos None

and local_def name rhs body pos ann =
  if (not !in_prelude) && String.contains name '.' && not (name <> "" && name.[0] = '#') then
    type_err pos (Printf.sprintf "束縛の名前 `%s` に `.` は使えません" name);
  if not (locally_bound name) then warn_hides name pos;
  let outer = !level in
  set_level (outer + 1);
  let mono = match ann with Some a -> a | None -> new_var !level in
  let fr = { bname = name; mono = Some mono; bscheme = None } in
  scope := FBind fr :: !scope;
  let t, crhs = infer rhs in
  set_level outer;
  (* 式の中の束縛は一般化しない (仕様「式の中の束縛の型」)。外側の型変数はそのまま共有する *)
  (match ann with
  | Some _ ->
      check_at mono t (A.pos_of rhs) (Printf.sprintf "`%s` の定義の型が注釈と一致しません" name)
  | None -> unify_at mono t (A.pos_of rhs) (Printf.sprintf "`%s` の再帰的な使い方の型が一致しません" name));
  let tb, cb =
    match (ann, body) with
    | Some _, A.Bind (n2, rhs2, body2, pos2) when n2 = name && not (is_annotation n2 rhs2) ->
        local_def name rhs2 body2 pos2 ann
    | _ -> infer body
  in
  scope := List.tl !scope;
  (tb, R.Bind (crhs, cb))

(* ---- 実装の選択 (制約の解決) ---- *)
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

(* 必要な型 t が、実装の型を具体化した形になっている実装 (t の型変数は固定して照合する) *)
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

let wrap_body k body = if k > 0 then R.Lam (k, body) else R.Enter body

let rigid_deferable sks t =
  List.exists (fun r -> List.memq r sks) (rigids t) && free_vars t = []

let rec commit p inst owner =
  if inst.state = `Pending then finalize_instance inst;
  let gname = (group_of p).gname in
  if inst.state = `Solving && not (match owner with Some o -> o == inst | None -> false) then begin
    (* 互いに使う実装 (相互再帰の型など): 前の繰り返しで分かった辞書引数で解決し、不動点まで繰り返す *)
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
            type_err p.ppos (Printf.sprintf "`%s` の実装の中で、自分自身を別の型で呼ぶこと (多相再帰) はできません (仕様「多相再帰」)" gname)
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
            (Printf.sprintf "`%s` の実装の解決が終わりません (実装が必要とする型が元の型より小さくなっていません)"
               (group_of s).gname))
      subs;
    p.hole.target <-
      Some (if subs = [] then R.Global inst.islot else R.App (R.Global inst.islot, List.map (fun s -> R.Hole s.hole) subs));
    subs
  end

(* 制約を解決する。辞書引数に回した制約の並び [(group, ty)] を返す *)
(* 実装 o の中で、o 自身を同じ型 (固定した型変数がそのまま) で使っているか *)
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

(* 制約を解決する (仕様「型による実装の選択」)。
   型が具体的なら実装を選び、型変数が残れば辞書引数に回す。辞書引数の並び [(group, ty)] を返す *)
and solve phs deferable owner =
  let deferred = ref [] in
  let rec process p =
    let g = group_of p in
    let t = p.pty in
    let ty () = show_type t in
    match owner with
    | Some o when List.memq o (all_insts g) && self_match o t ->
        (* 実装の本体の中での同じ型の使用: その実装自身への再帰呼び出し *)
        ignore (commit p o owner)
    | _ ->
        (* 必要な型 (注釈の型変数に当てはまる型) の先頭が型変数なら、辞書渡しで多相のままにする *)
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
          if deferable t then begin
            let rec find i = function
              | (g', t') :: rest -> if g' == g && same_type t' t then i else find (i + 1) rest
              | [] -> deferred := !deferred @ [ (g, t) ]; i
            in
            p.hole.target <- Some (R.Ref (p.hops, find 0 !deferred))
          end
          else type_err p.ppos (Printf.sprintf "`%s` の型 `%s` に型変数が残っており、実装を選べません" g.gname (ty ()))
        end
        else begin
          (* 先頭が型の名前か -> なら、型変数が残っていてもその場で選ぶ (文脈の簡約)。
             必要な型は、実装の型を具体化した形でなければならない *)
          match matching g t with
          | [ inst ] -> List.iter process (commit p inst owner)
          | [] ->
              if candidates g t <> [] then
                type_err p.ppos
                  (Printf.sprintf "`%s` の型 `%s` は、どの実装の型を具体化した形にもなっていないので、実装を選べません" g.gname (ty ()))
              else type_err p.ppos (Printf.sprintf "`%s` の型 `%s` に対する実装がありません" g.gname (ty ()))
          | cs ->
              type_err p.ppos
                (Printf.sprintf "`%s` の型 `%s` に合う実装が %d 個あり、1つに選べません" g.gname (ty ()) (List.length cs))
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
    !codes.(inst.islot) <- Some (wrap_body k inst.ibody);
    List.iter (fun p -> p.hole.target <- Some (self_code inst.islot k p.hops)) inst.self_refs;
    inst.state <- `Done
  end

(* ---- トップレベルの定義 ---- *)
let scheme_text s =
  let names = Hashtbl.create 8 in
  let t = show_type ~names s.sty in
  if s.cons = [] then t
  else
    t ^ "   ;; 必要な実装: "
    ^ String.concat ", " (List.map (fun (g, ct) -> g.gname ^ " : " ^ show_type ~names ct) s.cons)

let register g rhs =
  if not !in_prelude then user_defs := !user_defs @ [ (g.name, g.slot, g.gsch, List.memq rhs !Desugar.generated) ];
  if g.gsch.cons = [] then printable := !printable @ [ g ];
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
    (Printf.sprintf "`%s` の再帰的な使い方の型が一致しません (直和型の値を受け取る再帰関数には型注釈が必要です)" name);
  let deferred = solve !pending (fun t -> List.exists (fun v -> v.level > 0) (free_vars t)) None in
  generalize t 0;
  List.iter
    (fun (g, ct) ->
      if List.exists (fun v -> v.level <> generic) (free_vars ct) then
        type_err (A.pos_of rhs) (Printf.sprintf "`%s` の型 `%s` が決まらず、実装を選べません" g.gname (show_type ct)))
    deferred;
  let k = List.length deferred in
  List.iter (fun p -> p.hole.target <- Some (self_code slot k p.hops)) ent.refs;
  end_def ();
  !codes.(slot) <- Some (wrap_body k code);
  let g = { name; slot; gsch = { sty = t; cons = deferred }; is_lambda = is_lam rhs } in
  Hashtbl.replace globals name (GDef g);
  register g rhs

let strip_prelude name =
  let pl = String.length prelude_prefix in
  if String.length name > pl && String.sub name 0 pl = prelude_prefix then String.sub name pl (String.length name - pl)
  else name

let process_run name ann run =
  let name = strip_prelude name in
  let first_pos = snd (List.hd run) in
  let group =
    match Hashtbl.find_opt globals name with
    | Some (GGroup g) when alpha_eq g.gscheme.sty ann.sty ->
        (* 同じ型の注釈: 実装の集まりを引き継いだ新しい束縛 (前の束縛は書き換えない) *)
        g (* 0.9.0: 実装の集まりは名前に付き、追加は同じ集まりに入る *)
    | _ ->
        warn_hides name first_pos;
        { gname = name; gscheme = ann; insts = [] ; gparent = None; gns = None }
  in
  let new_insts = ref [] in
  List.iter
    (fun (rhs, pos) ->
      let slot = new_slot () in
      begin_def ();
      let tn = { tgroup = group; occ = [] } in
      Hashtbl.replace globals name (GTent tn);
      (* 分類の手順 (仕様「注釈付きの定義の分類」): 注釈の型変数を固定せず、ラムダの中の名前とも共有せずに推論する *)
      let inst_t, _, mapping = instantiate !level ann in
      let t, code = infer rhs in
      check_at inst_t t (A.pos_of rhs) (Printf.sprintf "`%s` の定義の型が注釈と一致しません" name);
      resolve_apps ();
      let concretized =
        List.exists (fun (_, v) -> match prune v with TCon _ | TFun _ -> true | _ -> false) mapping
      in
      if (not (is_general mapping)) && not concretized then begin
        let names = Hashtbl.create 8 in
        let sa = show_type ~names ann.sty in
        let st = show_type ~names inst_t in
        type_err (A.pos_of rhs)
          (Printf.sprintf "`%s` の定義は、注釈 `%s` の型変数を同じ型だと主張しています (定義の型 `%s`)" name sa st)
      end;
      if is_general mapping then begin
        if group.insts <> [] then
          warn pos
            (Printf.sprintf "`%s` の多相の定義が、それまでの実装 %d 個をすべて置き換えます" name
               (List.length group.insts));
        (* 多相関数: 注釈の型変数を本体全体と共有し、固定の型 (剛性型変数) として検査し直す (仕様「型変数の範囲」) *)
        begin_def ();
        let tn = { tgroup = group; occ = [] } in
        Hashtbl.replace globals name (GTent tn);
        let rig = List.map (fun (g, _) -> (g, new_rigid (Option.value g.hint ~default:"a"))) mapping in
        List.iter (fun (g, r) -> match g.hint with Some h -> !def_vm.vars <- (h, TRigid r) :: !def_vm.vars | None -> ()) rig;
        let inst_t =
          copy_type (function TVar v when v.level = generic -> Option.map (fun r -> TRigid r) (List.assq_opt v rig) | _ -> None) ann.sty
        in
        let t, code = infer rhs in
        check_at inst_t t (A.pos_of rhs) (Printf.sprintf "`%s` の定義の型が注釈と一致しません" name);
        resolve_apps ();
        (* 自分への参照は単相の再帰 *)
        List.iter
          (fun p ->
            pending := List.filter (fun q -> q != p) !pending;
            p.is_self <- true;
            unify_at p.pty inst_t p.ppos (Printf.sprintf "`%s` の再帰的な使い方の型が一致しません" name))
          tn.occ;
        let sks = List.map snd rig in
        let deferred = solve !pending (rigid_deferable sks) None in
        let pairs = List.map (fun (g, r) -> (r, g)) rig in
        let cons = List.map (fun (g, ct) -> (g, replace_rigids pairs ct)) deferred in
        let k = List.length deferred in
        List.iter (fun p -> p.hole.target <- Some (self_code slot k p.hops)) tn.occ;
        end_def ();
        !codes.(slot) <- Some (wrap_body k code);
        let g = { name; slot; gsch = { sty = ann.sty; cons }; is_lambda = is_lam rhs } in
        Hashtbl.replace globals name (GDef g);
        register g rhs
      end
      else begin
        (* 型を具体化した定義: 実装として登録する *)
        let pairs =
          List.filter_map
            (fun v ->
              if v.level > 0 then begin
                let r = new_rigid (Option.value v.hint ~default:"a") in
                v.link <- Some (TRigid r);
                Some (r, fresh_tvar ?hint:v.hint generic)
              end
              else None)
            (free_vars inst_t)
        in
        let itype = replace_rigids pairs inst_t in
        let ipending = !pending in
        end_def ();
        let inst =
          { igroup = group; iderived = List.exists (fun (e, _) -> e == rhs) !Desugar.derived; islot = slot; ischeme = { sty = itype; cons = [] }; skolems = List.map fst pairs;
            gens = List.map snd pairs; ipending; ibody = code; state = `Pending; self_refs = [] }
        in
        if List.exists (fun o -> alpha_eq o.ischeme.sty itype) group.insts then
          warn pos (Printf.sprintf "`%s` の型 `%s` の実装を置き換えます" name (show_type itype));
        let rest = List.filter (fun o -> not (alpha_eq o.ischeme.sty itype)) group.insts in
        List.iter
          (fun o ->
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
                (Printf.sprintf "`%s` の実装 `%s` は、既存の実装 `%s` と重なり合っています (仕様「型による実装の選択」)" name
                   (show_type itype) (show_type o.ischeme.sty)))
          rest;
        group.insts <- rest @ [ inst ];
        new_insts := !new_insts @ [ inst ];
        Hashtbl.replace globals name (GGroup group)
      end)
    run;
  set_level 1;
  List.iter finalize_instance !new_insts;
  set_level 0;
  if not !in_prelude then
    List.iter (fun i -> report := (name, scheme_text i.ischeme ^ "   ;; 実装") :: !report) !new_insts

let rec spine e acc = match e with A.Bind (n, rhs, body, pos) -> spine body ((n, rhs, pos) :: acc) | e -> (List.rev acc, e)

(* ==== プレリュード: 束縛の並びを順に検査する ==== *)
let check_prelude prelude =
  reset ();
  let items, _ = spine prelude [] in
  let items = Array.of_list items in
  let n = Array.length items in
  let i = ref 0 in
  while !i < n do
    let name, rhs, pos = items.(!i) in
    if is_type_name name then (define_type name rhs; incr i)
    else if is_annotation name rhs then begin
      let sch = annotation_scheme rhs in
      let j = ref (!i + 1) and run = ref [] in
      while
        !j < n
        &&
        let n2, r2, _ = items.(!j) in
        strip_prelude n2 = strip_prelude name && not (is_annotation n2 r2)
      do
        let _, r2, p2 = items.(!j) in
        run := !run @ [ (r2, p2) ];
        incr j
      done;
      if !run = [] then type_err pos (Printf.sprintf "型注釈 `%s` の直後に同じ名前の定義がありません" name);
      process_run name sch !run;
      i := !j
    end
    else (process_plain name rhs; incr i)
  done;
  in_prelude := false;
  prelude_globals := Some (Hashtbl.copy globals);
  prelude_tenv := Some !tenv;
  user_defs := [];
  report := []

(* ==== 利用者のプログラム: 名前空間 (仕様「束縛とスコープ」「名前空間」「プログラム」) ==== *)

type plain = {
  pl_name : string;
  pl_rhs : A.expr;
  pl_pos : pos;
  pl_ns : nsenv;
  pl_slot : int;
  pl_id : int;
  mutable pl_def : gdef option;
}

type rdef = {
  rd_rhs : A.expr;
  rd_pos : pos;
  rd_slot : int;
  mutable rd_class : [ `Poly | `Inst of ty ];
  mutable rd_inst : instance option;
  mutable rd_def : gdef option;
  rd_derived : Desugar.sum_info option;
}

type run = {
  ru_name : string; (* #prelude.名前 は初期環境の名前への実装の追加 (#derive) *)
  ru_ann : scheme;
  ru_pos : pos;
  ru_defs : rdef list;
  ru_ns : nsenv;
  mutable ru_add : group option; (* 実装の追加なら、その名前の集まり *)
}

type item = IPlain of plain | IRun of run

let item_name = function IPlain p -> p.pl_name | IRun r -> r.ru_name

(* 式の中で参照している (式の中で束縛されていない) 名前 *)
let rec free_names bound e acc =
  match e with
  | A.Var (n, _) ->
      if List.mem n bound || n = "_" || pct_index n <> None || is_type_name n || (n <> "" && n.[0] = '#') then acc
      else n :: acc
  | A.App (f, args, _) -> List.fold_left (fun acc a -> free_names bound a acc) (free_names bound f acc) args
  | A.Lam (_, body, _) -> free_names bound body acc
  | A.Bind (n, rhs, body, _) ->
      if is_type_name n then free_names bound body acc
      else
        let bound = n :: bound in
        let acc = if is_annotation n rhs then acc else free_names bound rhs acc in
        free_names bound body acc
  | _ -> acc

(* Tarjan の強連結成分分解。依存先から順に返す *)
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

(* 外側 (外側の名前空間と初期環境) で見える名前 *)
let resolve_outer ns name =
  let get ns n = Hashtbl.find_opt ns.ndefs n in
  match ns.nparent with
  | Some p when p != !root -> (match lookup_chain get p name with Some e -> Some e | None -> prelude_value name)
  | _ -> prelude_value name

(* 型の先頭の名前を定義した名前空間 (None は組み込みとプレリュード) *)
let head_ns t = match prune t with TCon (d, _) -> d.dns | _ -> None

let overlap_check name target itype pos =
  List.iter
    (fun o ->
      if alpha_eq o.ischeme.sty itype then
        type_err pos (Printf.sprintf "`%s` の型 `%s` の実装が2つあります (仕様「一貫性」)" name (show_type itype));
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
          (Printf.sprintf "`%s` の実装 `%s` は、実装 `%s` と重なり合っています (仕様「一貫性」)" name (show_type itype)
             (show_type o.ischeme.sty)))
    target

let cons_text s =
  let names = Hashtbl.create 8 in
  ignore (show_type ~names s.sty);
  String.concat ", " (List.map (fun (g, ct) -> g.gname ^ " : " ^ show_type ~names ct) s.cons)

type result = {
  main_ty : ty option;
  main_code : R.code option;
  show_code : R.code option; (* main.main を show で文字列にするコード (show の実装がある場合) *)
  all_codes : R.code array;
}

let check_sources ?(need_main = true) (nss : Desugar.xns list) =
  in_prelude := false;
  (* ---- 名前空間の木 ---- *)
  let ns_list = ref [] in
  let rec build parent (x : Desugar.xns) =
    if Hashtbl.mem parent.nchildren x.xname then
      type_err x.xpos (Printf.sprintf "同じ名前の名前空間 `%s` が2つあります" (String.concat "." x.xpath));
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
          (Printf.sprintf "名前空間 `%s` は、初期環境の名前空間 `%s` を隠します (`%s.x` はこの名前空間の名前を指します)" x.xname x.xname x.xname))
    nss;
  let binds (x : Desugar.xns) = List.filter_map (function Desugar.XBind (n, r, p) -> Some (n, r, p) | _ -> None) x.xitems in
  (* ---- 型の定義: 先にすべて登録して、互いに参照できるようにする ---- *)
  let sums = ref [] in
  List.iter
    (fun (ns, x) ->
      List.iter
        (fun (n, rhs, pos) ->
          if is_type_name n then begin
            if List.mem n reserved_types then
              type_err pos (Printf.sprintf "初期環境の型の名前 `%s` は定義し直せません" n);
            if Hashtbl.mem ns.ntypes n then type_err pos (Printf.sprintf "型 `%s` が同じ名前空間で2回定義されています" n);
            let k, body =
              match rhs with
              | A.Lam (ps, b, _) ->
                  List.iter
                    (function A.Var ("Type", _) -> () | p -> type_err (A.pos_of p) "型の定義の引数は `Type` のみ対応しています")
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
          end)
        (binds x))
    ns_list;
  List.iter
    (fun (ns, d, k, body) ->
      cur_ns := Some ns;
      let ctors = match body with A.App (_, args, _) -> args | _ -> [] in
      if ctors = [] then type_err (A.pos_of body) "`Sum` には `(Fields ...)` が1つ以上必要です";
      d.ctors <-
        List.map
          (function
            | A.Var ("Fields", _) -> []
            | A.App (A.Var ("Fields", _), fs, _) -> List.map (conv_type ~nparams:k None) fs
            | c -> type_err (A.pos_of c) "`Sum` の引数は `(Fields ...)` で書いてください")
          ctors)
    (List.rev !sums);
  List.iter
    (fun (ns, _) ->
      cur_ns := Some ns;
      Hashtbl.iter (fun n t -> match t with TAlias a -> ignore (force_alias n a (A.pos_of a.abody)) | TDone _ -> ()) ns.ntypes)
    ns_list;
  (* ---- 値の定義: 注釈と定義の並び (run) と、注釈のない定義 ---- *)
  let next_id = ref 0 in
  let items_of (ns, x) =
    List.iter
      (fun (n, _, pos) ->
        if String.contains n '.' && not (n <> "" && n.[0] = '#') then
          type_err pos (Printf.sprintf "定義の名前 `%s` に `.` は使えません (`.` は完全な名前で名前空間を区切るときだけに使います)" n))
      (binds x);
    let bs = Array.of_list (List.filter (fun (n, _, _) -> not (is_type_name n)) (binds x)) in
    let n = Array.length bs in
    let out = ref [] in
    let i = ref 0 in
    while !i < n do
      let name, rhs, pos = bs.(!i) in
      if is_annotation name rhs then begin
        cur_ns := Some ns;
        let ann = annotation_scheme rhs in
        let j = ref (!i + 1) and defs = ref [] in
        while !j < n && (let n2, r2, _ = bs.(!j) in n2 = name && not (is_annotation n2 r2)) do
          let _, r2, p2 = bs.(!j) in
          defs :=
            !defs
            @ [ { rd_rhs = r2; rd_pos = p2; rd_slot = new_slot (); rd_class = `Poly; rd_inst = None; rd_def = None;
                  rd_derived = Option.map snd (List.find_opt (fun (e, _) -> e == r2) !Desugar.derived) } ];
          incr j
        done;
        if !defs = [] then type_err pos (Printf.sprintf "型注釈 `%s` の直後に同じ名前の定義がありません" name);
        out := IRun { ru_name = name; ru_ann = ann; ru_pos = pos; ru_defs = !defs; ru_ns = ns; ru_add = None } :: !out;
        i := !j
      end
      else begin
        incr next_id;
        out :=
          IPlain { pl_name = name; pl_rhs = rhs; pl_pos = pos; pl_ns = ns; pl_slot = new_slot (); pl_id = !next_id; pl_def = None }
          :: !out;
        incr i
      end
    done;
    List.rev !out
  in
  let ns_items = List.map (fun (ns, x) -> (ns, items_of (ns, x))) ns_list in
  let all_items = List.concat_map snd ns_items in
  let plains = List.filter_map (function IPlain p -> Some p | _ -> None) all_items in
  let runs = List.filter_map (function IRun r -> Some r | _ -> None) all_items in
  (* 依存関係のための仮の表: 名前空間ごとの名前 -> 項目 *)
  let item_tbl : (string list * string, item) Hashtbl.t = Hashtbl.create 64 in
  List.iter
    (fun it ->
      let ns = match it with IPlain p -> p.pl_ns | IRun r -> r.ru_ns in
      let key = (ns.npath, item_name it) in
      if not (Hashtbl.mem item_tbl key) then Hashtbl.add item_tbl key it)
    all_items;
  let resolve_item ns name =
    let get ns n = Hashtbl.find_opt item_tbl (ns.npath, n) in
    match lookup_chain get ns name with Some it -> Some it | None -> lookup_qualified get name
  in
  (* 分類の段階のための仮の名前: 注釈付きの名前は注釈の型だけで参照する *)
  List.iter
    (fun r -> if not (Hashtbl.mem r.ru_ns.ndefs r.ru_name) then Hashtbl.replace r.ru_ns.ndefs r.ru_name (GAnn r.ru_ann))
    runs;
  (* 注釈のない定義の強連結成分 (依存先から順) *)
  let by_id = Hashtbl.create 64 in
  List.iter (fun p -> Hashtbl.replace by_id p.pl_id p) plains;
  let succ id =
    let p = Hashtbl.find by_id id in
    List.filter_map
      (fun n -> match resolve_item p.pl_ns n with Some (IPlain q) -> Some q.pl_id | _ -> None)
      (free_names [] p.pl_rhs [])
  in
  let plain_sccs = List.map (List.map (Hashtbl.find by_id)) (sccs (List.map (fun p -> p.pl_id) plains) succ) in
  (* ---- 注釈のない定義のまとまりを推論する ---- *)
  let process_plains ~solving (group : plain list) =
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
          (Printf.sprintf "`%s` の再帰的な使い方の型が一致しません (直和型の値を受け取る再帰関数には型注釈が必要です)" p.pl_name))
      results;
    let deferred = if solving then solve !pending (fun t -> List.exists (fun v -> v.level > 0) (free_vars t)) None else [] in
    List.iter (fun (_, _, t, _) -> generalize t 0) results;
    List.iter
      (fun (g, ct) ->
        if List.exists (fun v -> v.level <> generic) (free_vars ct) then
          type_err (List.hd group).pl_pos
            (Printf.sprintf "`%s` の型 `%s` が決まらず、実装を選べません" g.gname (show_type ct)))
      deferred;
    let k = List.length deferred in
    List.iter
      (fun (p, e, t, code) ->
        List.iter (fun ph -> ph.hole.target <- Some (self_code p.pl_slot k ph.hops)) e.refs;
        !codes.(p.pl_slot) <- Some (wrap_body k code);
        let g = { name = full_name p.pl_ns.npath p.pl_name; slot = p.pl_slot; gsch = { sty = t; cons = deferred }; is_lambda = is_lam p.pl_rhs } in
        p.pl_def <- Some g;
        Hashtbl.replace p.pl_ns.ndefs p.pl_name (GDef g))
      results;
    end_def ()
  in
  (* ---- 段階 A: 分類 ---- *)
  List.iter (process_plains ~solving:false) plain_sccs;
  List.iter
    (fun r ->
      List.iter
        (fun d ->
          begin_def ();
          cur_ns := Some r.ru_ns;
          let inst_t, _, mapping = instantiate !level r.ru_ann in
          let t, _ = infer d.rd_rhs in
          check_at inst_t t (A.pos_of d.rd_rhs) (Printf.sprintf "`%s` の定義の型が注釈と一致しません" (strip_prelude r.ru_name));
          resolve_apps ();
          let concretized = List.exists (fun (_, v) -> match prune v with TCon _ | TFun _ -> true | _ -> false) mapping in
          if is_general mapping then d.rd_class <- `Poly
          else if concretized then begin
            let pairs =
              List.filter_map
                (fun v -> if v.level > 0 then Some (v, fresh_tvar ?hint:v.hint generic) else None)
                (free_vars inst_t)
            in
            d.rd_class <- `Inst (copy_type (function TVar v -> Option.map (fun g -> TVar g) (List.assq_opt v pairs) | _ -> None) inst_t)
          end
          else begin
            let names = Hashtbl.create 8 in
            let sa = show_type ~names r.ru_ann.sty in
            let st = show_type ~names inst_t in
            type_err (A.pos_of d.rd_rhs)
              (Printf.sprintf "`%s` の定義は、注釈 `%s` の型変数を同じ型だと主張しています (定義の型 `%s`)" r.ru_name sa st)
          end;
          end_def ())
        r.ru_defs)
    runs;
  (* ---- 段階 B: 名前の定義と実装の登録 ---- *)
  List.iter (fun (ns, _) -> Hashtbl.reset ns.ndefs) ns_list;
  let user_insts = ref [] in
  List.iter
    (fun (ns, items) ->
      cur_ns := Some ns;
      let defined = Hashtbl.create 16 in
      let define name pos =
        if Hashtbl.mem defined name then
          type_err pos (Printf.sprintf "名前空間 `%s` の中で `%s` が2回定義されています" (String.concat "." ns.npath) name);
        Hashtbl.replace defined name ()
      in
      let add_instance r d g =
        let itype = match d.rd_class with `Inst t -> t | `Poly -> assert false in
        let real = strip_prelude r.ru_name in
        (* 型 T: 注釈の型変数に当てはまる型 (例: show : -> a Text の \ Color なら Color) *)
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
            (match d.rd_derived with
            | Some info ->
                warn d.rd_pos
                  (Printf.sprintf "`#derive` の実装は、型 `%s` を定義した名前空間に書いてください (ここでは孤児の実装になり、自動では選ばれません)"
                     info.Desugar.si_full)
            | None -> ());
            match Hashtbl.find_opt ns.ndefs real with
            | Some (GGroup v) when (match v.gparent with Some p -> p == g | None -> false) -> v
            | _ ->
                define real d.rd_pos;
                let v = { gname = full_name ns.npath real; gscheme = g.gscheme; insts = []; gparent = Some g; gns = Some ns.npath } in
                Hashtbl.replace ns.ndefs real (GGroup v);
                v
          end
        in
        overlap_check real (if orphan then target.insts else all_insts target) itype d.rd_pos;
        if orphan then
          List.iter
            (fun o ->
              if not (alpha_eq o.ischeme.sty itype) then overlap_check real [ o ] itype d.rd_pos)
            (all_insts g);
        let inst =
          { igroup = target; iderived = d.rd_derived <> None; islot = d.rd_slot; ischeme = { sty = itype; cons = [] }; skolems = []; gens = [];
            ipending = []; ibody = R.lit (R.VInt 0L); state = `Done; self_refs = [] }
        in
        target.insts <- target.insts @ [ inst ];
        d.rd_inst <- Some inst;
        user_insts := inst :: !user_insts
      in
      List.iter
        (function
          | IPlain p ->
              define p.pl_name p.pl_pos;
              warn_hides_entry p.pl_name p.pl_pos (resolve_outer ns p.pl_name)
          | IRun r ->
              let real = strip_prelude r.ru_name in
              let existing =
                if real <> r.ru_name then prelude_value real
                else match Hashtbl.find_opt ns.ndefs real with Some e -> Some e | None -> resolve_outer ns real
              in
              let add_to =
                match existing with
                | Some (GGroup g)
                  when alpha_eq g.gscheme.sty r.ru_ann.sty
                       && (real <> r.ru_name || g.gparent = None)
                       && List.for_all (fun d -> match d.rd_class with `Inst _ -> true | `Poly -> false) r.ru_defs ->
                    Some g
                | _ -> None
              in
              match add_to with
              | Some g ->
                  (* 実装の追加: 名前の定義ではない *)
                  r.ru_add <- Some g;
                  List.iter
                    (fun d ->
                      match d.rd_class with
                      | `Inst _ -> add_instance r d g
                      | `Poly ->
                          type_err d.rd_pos
                            (Printf.sprintf "実装を持つ名前 `%s` への実装の追加には、型を具体化した定義が必要です" real))
                    r.ru_defs
              | None ->
                  if real <> r.ru_name then type_err r.ru_pos (Printf.sprintf "`%s` は実装を持つ名前ではありません" real);
                  define real r.ru_pos;
                  warn_hides_entry real r.ru_pos (resolve_outer ns real);
                  (match r.ru_defs with
                  | { rd_class = `Poly; _ } :: rest ->
                      List.iter (fun d -> define real d.rd_pos) rest;
                      Hashtbl.replace ns.ndefs real (GAnn r.ru_ann)
                  | _ ->
                      let g = { gname = full_name ns.npath real; gscheme = r.ru_ann; insts = []; gparent = None; gns = Some ns.npath } in
                      Hashtbl.replace ns.ndefs real (GGroup g);
                      r.ru_add <- Some g;
                      List.iter
                        (fun d -> match d.rd_class with `Inst _ -> add_instance r d g | `Poly -> define real d.rd_pos)
                        r.ru_defs))
        items)
    ns_items;
  (* ---- 段階 C: 実装の選択を含む検査。辞書引数が変わらなくなるまで繰り返す ---- *)
  let signature () =
    List.map (fun p -> match p.pl_def with Some g -> cons_text g.gsch | None -> "") plains
    @ List.concat_map (fun r -> List.map (fun d -> match d.rd_def with Some g -> cons_text g.gsch | None -> "") r.ru_defs) runs
    @ List.map (fun i -> cons_text i.ischeme) !user_insts
  in
  let process_poly r d =
    begin_def ();
    cur_ns := Some r.ru_ns;
    let dummy = { gname = r.ru_name; gscheme = r.ru_ann; insts = []; gparent = None; gns = None } in
    let tn = { tgroup = dummy; occ = [] } in
    Hashtbl.replace r.ru_ns.ndefs r.ru_name (GTent tn);
    let _, _, mapping = instantiate !level r.ru_ann in
    let rig = List.map (fun (g, _) -> (g, new_rigid (Option.value g.hint ~default:"a"))) mapping in
    List.iter (fun (g, rr) -> match g.hint with Some h -> !def_vm.vars <- (h, TRigid rr) :: !def_vm.vars | None -> ()) rig;
    let inst_t =
      copy_type (function TVar v when v.level = generic -> Option.map (fun rr -> TRigid rr) (List.assq_opt v rig) | _ -> None) r.ru_ann.sty
    in
    let t, code = infer d.rd_rhs in
    check_at inst_t t (A.pos_of d.rd_rhs) (Printf.sprintf "`%s` の定義の型が注釈と一致しません" r.ru_name);
    resolve_apps ();
    List.iter
      (fun p ->
        pending := List.filter (fun q -> q != p) !pending;
        p.is_self <- true;
        unify_at p.pty inst_t p.ppos (Printf.sprintf "`%s` の再帰的な使い方の型が一致しません" r.ru_name))
      tn.occ;
    let sks = List.map snd rig in
    let deferred = solve !pending (rigid_deferable sks) None in
    let pairs = List.map (fun (g, rr) -> (rr, g)) rig in
    let cons = List.map (fun (g, ct) -> (g, replace_rigids pairs ct)) deferred in
    let k = List.length deferred in
    List.iter (fun p -> p.hole.target <- Some (self_code d.rd_slot k p.hops)) tn.occ;
    end_def ();
    !codes.(d.rd_slot) <- Some (wrap_body k code);
    let g = { name = full_name r.ru_ns.npath r.ru_name; slot = d.rd_slot; gsch = { sty = r.ru_ann.sty; cons }; is_lambda = is_lam d.rd_rhs } in
    d.rd_def <- Some g;
    Hashtbl.replace r.ru_ns.ndefs r.ru_name (GDef g)
  in
  let reinfer_inst r d inst =
    begin_def ();
    cur_ns := Some r.ru_ns;
    let inst_t, _, _ = instantiate !level r.ru_ann in
    let t, code = infer d.rd_rhs in
    check_at inst_t t (A.pos_of d.rd_rhs) (Printf.sprintf "`%s` の定義の型が注釈と一致しません" (strip_prelude r.ru_name));
    resolve_apps ();
    let pairs =
      List.filter_map
        (fun v ->
          if v.level > 0 then begin
            let rr = new_rigid (Option.value v.hint ~default:"a") in
            v.link <- Some (TRigid rr);
            Some (rr, fresh_tvar ?hint:v.hint generic)
          end
          else None)
        (free_vars inst_t)
    in
    let old_gens = inst.gens and old_cons = inst.ischeme.cons in
    let new_gens = List.map snd pairs in
    let carried =
      if List.length old_gens = List.length new_gens then
        let m = List.combine old_gens new_gens in
        List.map (fun (g, ct) -> (g, copy_type (function TVar v -> Option.map (fun n -> TVar n) (List.assq_opt v m) | _ -> None) ct)) old_cons
      else []
    in
    inst.ischeme <- { sty = replace_rigids pairs inst_t; cons = carried };
    inst.skolems <- List.map fst pairs;
    inst.gens <- new_gens;
    inst.ipending <- !pending;
    inst.ibody <- code;
    inst.state <- `Pending;
    inst.self_refs <- [];
    end_def ()
  in
  let rec iterate k prev =
    List.iter (process_plains ~solving:true) plain_sccs;
    List.iter
      (fun r ->
        List.iter
          (fun d -> match (d.rd_class, d.rd_inst) with `Poly, _ -> process_poly r d | `Inst _, Some inst -> reinfer_inst r d inst | _ -> ())
          r.ru_defs)
      runs;
    set_level 1;
    List.iter finalize_instance (List.rev !user_insts);
    set_level 0;
    let sg = signature () in
    if sg <> prev && k < 30 then iterate (k + 1) sg
  in
  iterate 0 [];
  (* ---- 記録: テストの収集、check の表示、値の表示 ---- *)
  user_defs := [];
  report := [];
  List.iter
    (fun (ns, items) ->
      List.iter
        (fun (n, _, _) -> if is_type_name n then report := (full_name ns.npath n, "型") :: !report)
        (List.filter (fun (n, _, _) -> is_type_name n) (binds (List.assq ns ns_list)));
      List.iter
        (function
          | IPlain p -> (
              match p.pl_def with
              | Some g ->
                  user_defs := !user_defs @ [ (g.name, g.slot, g.gsch, List.memq p.pl_rhs !Desugar.generated) ];
                  if g.gsch.cons = [] then printable := !printable @ [ g ];
                  report := (g.name, scheme_text g.gsch) :: !report
              | None -> ())
          | IRun r ->
              List.iter
                (fun d ->
                  match (d.rd_def, d.rd_inst) with
                  | Some g, _ ->
                      user_defs := !user_defs @ [ (g.name, g.slot, g.gsch, List.memq d.rd_rhs !Desugar.generated) ];
                      if g.gsch.cons = [] then printable := !printable @ [ g ];
                      report := (g.name, scheme_text g.gsch) :: !report
                  | None, Some i -> report := (i.igroup.gname, scheme_text i.ischeme ^ "   ;; 実装") :: !report
                  | _ -> ())
                r.ru_defs)
        items)
    ns_items;
  (* 警告の重複を除く *)
  warnings := List.sort_uniq compare !warnings;
  (* ---- エントリポイント main.main ---- *)
  let main =
    match Hashtbl.find_opt !root.nchildren "main" with
    | Some ns -> (match Hashtbl.find_opt ns.ndefs "main" with Some (GDef g) -> Some g | _ -> None)
    | None -> None
  in
  let main_ty, main_code, show_code =
    match main with
    | None ->
        if need_main then
          raise (Error (Type_err, "エントリポイント `main.main` (名前空間 `main` の中の `main`) がありません", None));
        (None, None, None)
    | Some g ->
        if g.gsch.cons <> [] then
          raise
            (Error
               ( Type_err,
                 Printf.sprintf "エントリポイント `main.main` で型変数が残り、実装を選べません (必要な実装: %s)" (cons_text g.gsch),
                 None ));
        let t, _, _ = instantiate 0 g.gsch in
        (* show の実装があれば、その形式で表示する *)
        let show_code =
          let saved = !warnings in
          try
            begin_def ();
            cur_ns := Some !root;
            let pos = { src = Errors.make_source "<main>" ""; off = 0 } in
            let _, code = infer (A.App (A.Var ("#prelude.show", pos), [ A.Var ("main.main", pos) ], pos)) in
            resolve_apps ();
            ignore (solve !pending (fun _ -> false) None);
            end_def ();
            Some (R.Enter code)
          with Error _ -> end_def (); warnings := saved; None
        in
        (Some t, Some (R.Global g.slot), show_code)
  in
  cur_ns := None;
  let codes = Array.init !ncodes (fun k -> match !codes.(k) with Some c -> c | None -> R.Enter (R.lit (R.VInt 0L))) in
  { main_ty; main_code; show_code; all_codes = codes }
