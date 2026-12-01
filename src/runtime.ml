(* 中間表現と遅延評価 (call-by-need) の評価器

   変数は名前ではなく「何枠外側のフレームの何番目か」(Ref) で参照する。
   フレームはラムダの引数、`:` の束縛、トップレベル定義の辞書引数のいずれか。
   引数はすべてサンクとして渡し、一度計算した値はサンクに保存して共有する。
   末尾位置の適用は OCaml の末尾呼び出しになるので、スタックを消費しない。 *)

type code =
  | Lit of lit
  | Ref of int * int
  | Global of int
  | Lam of int * code
  | Enter of code (* 辞書引数のないトップレベル定義: 空のフレームを積む *)
  | Bind of code * code
  | App of code * code list
  | Hole of hole (* 型による実装の選択の結果が後から入る穴 *)

and lit = { v : value; mutable th : thunk option }
and hole = { mutable target : code option }

and value =
  | VInt of int64
  | VFloat of float
  | VText of string
  | VArray of thunk array
  | VClo of int * code * env * thunk list
  | VPrim of prim * thunk list
  | VHit of int * thunk list (* 表示用: 選ばれたアーム *)
  | VDummy of int (* 表示用: 試し呼びの引数 *)

and prim = { pname : string; parity : int; pfn : thunk list -> value }
and thunk = { mutable st : tstate }
and tstate = Delayed of code * env | Evaluating | Done of value
and env = Nil | Fr of thunk array * env

let globals : thunk array ref = ref [||]
let ready v = { st = Done v }
let lit v = Lit { v; th = None }

let target h = match h.target with Some c -> c | None -> Errors.runtime_err "内部エラー: 未解決の実装"

let rec lookup env h =
  match env with
  | Fr (vals, p) -> if h = 0 then vals else lookup p (h - 1)
  | Nil -> Errors.runtime_err "内部エラー: フレームがありません"

let rec split n l = if n = 0 then ([], l) else match l with x :: r -> let a, b = split (n - 1) r in (x :: a, b) | [] -> ([], [])

let not_fn () = Errors.runtime_err "関数ではない値に引数を適用しようとしました"

let rec force t =
  match t.st with
  | Done v -> v
  | Evaluating -> Errors.runtime_err "値の計算が自分自身の結果を必要としています (無限ループ)"
  | Delayed (c, e) -> (
      t.st <- Evaluating;
      match eval c e with
      | v -> t.st <- Done v; v
      | exception ex -> t.st <- Delayed (c, e); raise ex)

and delay c env =
  match c with
  | Ref (h, i) -> (lookup env h).(i)
  | Global s -> !globals.(s)
  | Lit l -> (match l.th with Some t -> t | None -> let t = ready l.v in l.th <- Some t; t)
  | Hole h -> delay (target h) env
  | _ -> { st = Delayed (c, env) }

and eval c env =
  match c with
  | Lit l -> l.v
  | Ref (h, i) -> force (lookup env h).(i)
  | Global s -> force !globals.(s)
  | Lam (n, body) -> VClo (n, body, env, [])
  | Enter body -> eval body (Fr ([||], Nil))
  | Bind (rhs, body) ->
      let vals = [| ready (VInt 0L) |] in
      let fr = Fr (vals, env) in
      vals.(0) <- { st = Delayed (rhs, fr) };
      eval body fr
  | App (f, args) ->
      let fv = eval f env in
      apply fv (List.map (fun a -> delay a env) args)
  | Hole h -> eval (target h) env

and apply f args =
  match args with
  | [] -> f
  | _ -> (
      match f with
      | VClo (n, body, cenv, have) ->
          let need = n - List.length have in
          if List.length args < need then VClo (n, body, cenv, have @ args)
          else
            let now, rest = split need args in
            let fr = Fr (Array.of_list (have @ now), cenv) in
            if rest = [] then eval body fr else apply (eval body fr) rest
      | VPrim (p, have) ->
          let need = p.parity - List.length have in
          if List.length args < need then VPrim (p, have @ args)
          else
            let now, rest = split need args in
            apply (p.pfn (have @ now)) rest
      | _ -> not_fn ())

let load_globals codes = globals := Array.map (fun c -> { st = Delayed (c, Nil) }) codes
