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

let d_int = { dname = "Int"; arity = 0; is_sum = false; ctors = []; cnames = [] }
let d_float = { dname = "Float"; arity = 0; is_sum = false; ctors = []; cnames = [] }
let d_text = { dname = "Text"; arity = 0; is_sum = false; ctors = []; cnames = [] }
let d_type = { dname = "Type"; arity = 0; is_sum = false; ctors = []; cnames = [] }
let d_array = { dname = "Array"; arity = 1; is_sum = false; ctors = []; cnames = [] }
let max_depth = 64

type scheme = { sty : ty; mutable cons : (group * ty) list }
and group = { gname : string; gscheme : scheme; mutable insts : instance list }

and instance = {
  igroup : group;
  islot : int;
  ischeme : scheme; (* 制約は解決後に入る *)
  skolems : rigid list;
  gens : tvar list;
  ipending : ph list;
  ibody : R.code;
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

and self_mono = { stype : ty; mutable refs : ph list }
and tent = { tgroup : group; mutable occ : ph list }

module SMap = Map.Make (String)

type varmap = { vlevel : int; mutable vars : (string * ty) list; mutable order : ty list }

(* ---- 状態 ---- *)
let level = ref 0
let scope : frame list ref = ref [] (* 先頭が一番内側 *)
let pending : ph list ref = ref []
let globals : (string, entry) Hashtbl.t = Hashtbl.create 64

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

(* 実装を持つ名前を、実装の集まりを引き継がない新しい束縛で隠す場合の警告 (仕様「型による実装の選択」) *)
let warn_hides name pos =
  match Hashtbl.find_opt globals name with
  | Some (GGroup g) when g.insts <> [] ->
      warn pos
        (Printf.sprintf "`%s` の新しい束縛が、実装を持つ名前 `%s` を隠します (実装 %d 個は引き継がれません)" name name
           (List.length g.insts))
  | _ -> ()

let reset () =
  level := 0; scope := []; pending := []; Hashtbl.reset globals; tenv := base_tenv;
  codes := [||]; ncodes := 0; printable := []; report := []; in_prelude := true; clear_trail ();
  warnings := []; prelude_globals := None; prelude_tenv := None; user_defs := []

let set_level l = level := l; unfold_level := l
let depth () = List.length !scope - 1 (* 辞書フレーム (一番外側) までの距離 *)

let is_type_name n = n = "->" || (String.length n > 0 && n.[0] >= 'A' && n.[0] <= 'Z')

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
  scope := [ FDicts ]; set_level 1; pending := [];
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

let type_app name args pos =
  match SMap.find_opt name !tenv with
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

let annotation_scheme e =
  let vm = { vlevel = generic; vars = []; order = [] } in
  let t = conv_type (Some vm) e in
  { sty = t; cons = [] }

let reserved_types = [ "Type"; "Int"; "Float"; "Text"; "Array"; "->"; "Sum"; "Fields" ]

let define_type name rhs =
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
      let d = { dname = name; arity = n; is_sum = true; ctors = []; cnames = [] } in
      tenv := SMap.add name (D d) !tenv; (* 再帰的な参照のため先に登録する *)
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
      tenv := SMap.add name (Alias (n, conv_type ~nparams:n None body)) !tenv);
  if not !in_prelude then report := (name, "型") :: !report

let prim_type name sig_ =
  let src = make_source (Printf.sprintf "<組み込み %s>" name) sig_ in
  let sch = annotation_scheme (A.parse src) in
  let t, _, _ = instantiate !level sch in
  t

(* ---- 推論 ---- *)
let expect_fun t pos =
  let t = prune t in
  let t = match t with TCon (d, args) when d.is_sum -> unfold d args !level | t -> t in
  match t with
  | TFun (a, b) -> (a, b)
  | TVar _ ->
      let a = new_var !level and b = new_var !level in
      unify_at t (TFun (a, b)) pos "関数ではありません";
      (a, b)
  | t -> type_err pos (Printf.sprintf "関数ではない値 (型 `%s`) に引数を適用しています" (show_type t))

let is_general inst_vars =
  let rs = List.map (fun (_, v) -> prune v) inst_vars in
  List.for_all (function TVar _ -> true | _ -> false) rs
  && List.length (List.sort_uniq compare (List.map (function TVar v -> v.vid | _ -> 0) rs)) = List.length rs

let rigidify_var t = match prune t with TVar v -> let r = new_rigid (Option.value v.hint ~default:"a") in v.link <- Some (TRigid r); r | _ -> assert false

let rec infer e =
  match e with
  | A.Var (name, pos) -> infer_var name pos
  | A.Num (A.NInt i, _) -> (TCon (d_int, []), R.lit (R.VInt i))
  | A.Num (A.NFloat f, _) -> (TCon (d_float, []), R.lit (R.VFloat f))
  | A.Str (s, _) -> (TCon (d_text, []), R.lit (R.VText s))
  | A.App (f, args, _) ->
      let tf, cf = infer f in
      let tf = ref tf in
      let cs =
        List.map
          (fun a ->
            let ta, ca = infer a in
            let p, r = expect_fun !tf (A.pos_of a) in
            flow_at p ta (A.pos_of a) "引数の型が合いません";
            tf := r;
            ca)
          args
      in
      (!tf, R.App (cf, cs))
  | A.Lam (types, body, _) ->
      let ps = List.map (conv_type (Some !def_vm)) types in
      scope := FLam ps :: !scope;
      let tb, cb = infer body in
      scope := List.tl !scope;
      (fun_chain ps tb, R.Lam (List.length ps, cb))
  | A.Bind (name, rhs, body, pos) -> infer_bind name rhs body pos
  | A.Sugar (_, _, pos) | A.SumDef (_, _, pos) -> type_err pos "内部エラー: 展開されていない糖構文"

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
      | None -> infer_global globals name pos)

(* 糖構文が挿入した名前: プレリュードの定義を引く *)
and infer_prelude_name name pos =
  match !prelude_globals with
  | Some tbl -> infer_global tbl name pos
  | None -> infer_global globals name pos

and infer_global tbl name pos =
          match Hashtbl.find_opt tbl name with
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
              match Prims.find name with
              | Some (sig_, _, _) -> (prim_type name sig_, R.lit (Prims.value name))
              | None -> type_err pos (Printf.sprintf "名前 `%s` は定義されていません" name))

(* ---- 式の中の束縛 (ローカル) ---- *)
and locally_bound name = List.exists (function FBind b -> b.bname = name | _ -> false) !scope

and infer_bind name rhs body pos =
  if is_type_name name then begin
    let old = !tenv in
    define_type name rhs;
    let r = infer body in
    tenv := old;
    r
  end
  else if is_annotation name rhs then begin
    (match Hashtbl.find_opt globals name with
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
    g.insts

let self_code slot k hops =
  if k = 0 then R.Global slot else R.App (R.Global slot, List.init k (fun i -> R.Ref (hops, i)))

let wrap_body k body = if k > 0 then R.Lam (k, body) else R.Enter body

let rigid_deferable sks t =
  List.exists (fun r -> List.memq r sks) (rigids t) && free_vars t = []

let rec commit p inst owner =
  if inst.state = `Pending then finalize_instance inst;
  let gname = (group_of p).gname in
  if inst.state = `Solving then begin
    if not (match owner with Some o -> o == inst | None -> false) then
      type_err p.ppos (Printf.sprintf "`%s` の実装の解決が循環しています" gname);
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
    let own_name = match owner with Some o -> o.igroup == g && p.depth = 0 | None -> false in
    if own_name && (match owner with Some o -> self_match o t | None -> false) then
      ignore (commit p (Option.get owner) owner)
    else if own_name && free_vars t = [] && rigids t = [] then
      type_err p.ppos
        (Printf.sprintf "実装の本体の中では、`%s` を別の具体的な型 `%s` で使えません (同じ型か、実装の型変数を含む型に限ります)"
           g.gname (ty ()))
    else if free_vars t = [] && rigids t = [] then begin
      match candidates g t with
      | [ inst ] -> List.iter process (commit p inst owner)
      | [] -> type_err p.ppos (Printf.sprintf "`%s` の型 `%s` に対する実装がありません" g.gname (ty ()))
      | cs ->
          type_err p.ppos
            (Printf.sprintf "`%s` の型 `%s` に合う実装が %d 個あり、1つに選べません" g.gname (ty ()) (List.length cs))
    end
    else
      match owner with
      | Some o when List.memq o g.insts && self_match o t -> ignore (commit p o owner)
      | _ ->
          if deferable t then begin
            let rec find i = function
              | (g', t') :: rest -> if g' == g && same_type t' t then i else find (i + 1) rest
              | [] -> deferred := !deferred @ [ (g, t) ]; i
            in
            p.hole.target <- Some (R.Ref (p.hops, find 0 !deferred))
          end
          else
            type_err p.ppos
              (Printf.sprintf "`%s` の型 `%s` に型変数が残っており、実装を選べません" g.gname (ty ()))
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

let process_run name ann run =
  let first_pos = snd (List.hd run) in
  let group =
    match Hashtbl.find_opt globals name with
    | Some (GGroup g) when alpha_eq g.gscheme.sty ann.sty ->
        (* 同じ型の注釈: 実装の集まりを引き継いだ新しい束縛 (前の束縛は書き換えない) *)
        { gname = name; gscheme = g.gscheme; insts = g.insts }
    | _ ->
        warn_hides name first_pos;
        { gname = name; gscheme = ann; insts = [] }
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
          { igroup = group; islot = slot; ischeme = { sty = itype; cons = [] }; skolems = List.map fst pairs;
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

let check_program prelude user =
  reset ();
  let pre, _ = spine prelude [] in
  let usr, final = spine user [] in
  let items = Array.of_list (List.map (fun x -> (x, true)) pre @ List.map (fun x -> (x, false)) usr) in
  let n = Array.length items in
  let i = ref 0 in
  while !i < n do
    let (name, rhs, pos), pre = items.(!i) in
    if (not pre) && !prelude_globals = None then begin
      prelude_globals := Some (Hashtbl.copy globals);
      prelude_tenv := Some !tenv
    end;
    in_prelude := pre;
    if is_type_name name then (define_type name rhs; incr i)
    else if is_annotation name rhs then begin
      let sch = annotation_scheme rhs in
      let j = ref (!i + 1) and run = ref [] in
      while
        !j < n
        &&
        let (n2, r2, _), _ = items.(!j) in
        n2 = name && not (is_annotation n2 r2)
      do
        let (_, r2, p2), _ = items.(!j) in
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
  if !prelude_globals = None then begin
    prelude_globals := Some (Hashtbl.copy globals);
    prelude_tenv := Some !tenv
  end;
  begin_def ();
  let t, code = infer final in
  ignore (solve !pending (fun _ -> false) None);
  end_def ();
  let codes = Array.init !ncodes (fun k -> match !codes.(k) with Some c -> c | None -> R.Enter (R.lit (R.VInt 0L))) in
  (t, R.Enter code, codes)
