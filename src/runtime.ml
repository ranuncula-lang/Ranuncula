(* 中間表現と遅延評価 (call-by-need) の評価器

   変数は名前ではなく「何枠外側のフレームの何番目か」(Ref) で参照する。
   フレームはラムダの引数、`:` の束縛、トップレベル定義の辞書引数のいずれか。
   引数はすべてサンクとして渡し、一度計算した値はサンクに保存して共有する。

   評価器は「この後に何をするか」(継続のフレーム) を OCaml のスタックではなく自前の配列に積む。
   配列が足りなくなったら、フィボナッチ数列の次の大きさの配列に写して伸ばす。
   そのため、末尾でない再帰の深さは使えるメモリだけで決まる (仕様「再帰の深さ」)。

   末尾の位置 (仕様「末尾の位置」):
   - 関数適用はフレームを積まずに本体の評価へ移る。
   - サンクの評価は、計算後に値を保存する更新フレームを積む。積む直前のフレームが
     更新フレームなら、新しいサンクを直前のサンクへの転送 (Ind) にして積まない。
     末尾で評価されるサンクの値は外側のサンクの値と同じなので、意味は変わらない。
     これで、`#case` や、直和型の値を先頭に置いた場合分けが選んだアームの評価の連鎖が一定の記憶で動く。 *)

type code =
  | Lit of lit
  | Ref of int * int
  | Global of int
  | Lam of int * code
  | Enter of code (* 辞書引数のないトップレベル定義: 空のフレームを積む *)
  | Bind of code * code
  | App of code * code list
  | Hole of hole (* 型による実装の選択の結果が後から入る穴 *)
  | Guard of int * code (* 辞書引数を持つ関数でない束縛の本体 (0.26、B-1): 束縛と辞書の組に評価中の印を付ける *)

and lit = { v : value; mutable th : thunk option }
and hole = { mutable target : code option }

and value =
  (* Num (正確な有理数。D61): 分母が 1 なら VInt、それ以外は VRat (約分済み、分母は 2 以上) *)
  | VInt of Z.t
  | VRat of Rat.t
  | VFloat of float
  | VText of string
  | VBytes of string (* Bytes (D64): 0〜255 のバイトの不変の並び *)
  | VArray of thunk array
  | VClo of int * code * env * thunk list
  | VPrim of prim * thunk list
  | VIo of io
  | VHit of int * thunk list (* 表示用: 選ばれたアーム *)
  | VDummy of int (* 表示用: 試し呼びの引数 *)
  | VTail of thunk (* 組み込み関数の結果: このサンクを末尾の位置で評価して続ける *)
  | VTree of tree (* Map と Set の中身 (Coll の重み平衡木)。Set の値は使わない *)

(* 重み平衡木の節: 大きさ、キー (弱頭部正規形まで評価済み)、値、左、右 *)
and tree = Tip | Bin of int * thunk * thunk * tree * tree

(* 入出力の説明 (仕様「Io と入出力」)。実行は Io_exec が行う。
   IoAct は「何をするか」を action として持つので、組み込みの入出力と同じ形で
   新しい種類の処理 (外部の関数の呼び出しなど) を足せる *)
and io =
  | IoPure of thunk
  | IoThen of thunk * thunk
  | IoAll of thunk
  | IoAct of action * thunk list

and action = { aname : string; arun : thunk list -> value }

(* pstrict: 呼ぶ前に弱頭部正規形まで評価しておく引数の位置 *)
and prim = { pname : string; parity : int; pstrict : int list; pfn : thunk list -> value }
and thunk = { mutable st : tstate }
and tstate = Delayed of code * env | Evaluating | Ind of thunk | Done of value
and env = Nil | Fr of thunk array * env

let globals : thunk array ref = ref [||]
let ready v = { st = Done v }
let lit v = Lit { v; th = None }

let target h = match h.target with Some c -> c | None -> Errors.internal "unresolved implementation"

let rec lookup env h =
  match env with
  | Fr (vals, p) -> if h = 0 then vals else lookup p (h - 1)
  | Nil -> Errors.internal "no frame"

let rec split n l = if n = 0 then ([], l) else match l with x :: r -> let a, b = split (n - 1) r in (x :: a, b) | [] -> ([], [])

let not_fn () = Errors.runtime_err (Msg.p "R0005" "tried to apply arguments to a value that is not a function")
let loop_err () = Errors.runtime_err (Msg.p "R0004" "the value requires its own result to be computed (infinite loop)")

(* ---- メモリの上限 (仕様「再帰の深さ」: 利用者が変えられる上限。0 は上限なし) ---- *)
let max_memory = ref 0

(* 上限を KB で持つ (31 ビットの int のブラウザ版でも 1GB を超える上限を表せるように)。0 は max_memory (バイト) を使う *)
let max_memory_kb = ref 0
let out_of_memory () = Errors.runtime_err (Msg.p "R0001" "out of memory")

let over_count = ref 0

(* 評価を始める直前に呼ぶ (型検査の後)。ブラウザ版は、ここでメモリの使用量の基準を取る *)
let eval_start : (unit -> unit) ref = ref (fun () -> ())

(* 使っている量を測れない環境 (ブラウザの Worker など。Sysio.heap_kb が None) での見積もり (KB)。
   評価のスタックの深さから見積もる (継続のスタックの定義の後で設定する) *)
let estimate_kb : (unit -> int) ref = ref (fun () -> 0)

let check_memory () =
  let limit_kb = if !max_memory_kb > 0 then !max_memory_kb else !max_memory / 1024 in
  if limit_kb > 0 then begin
    (* Sysio.over_limit_checks 回続けて超えたら失敗にする (ネイティブ版は 1 回) *)
    let kb = match Sysio.heap_kb () with Some kb -> kb | None -> !estimate_kb () in
    match kb with
    | kb when kb > limit_kb ->
        incr over_count;
        if !over_count >= Sysio.over_limit_checks then (over_count := 0; out_of_memory ())
    | _ -> over_count := 0
  end

(* ---- 継続のスタック ---- *)
type frame =
  | KNone
  | KUpdate of thunk * code * env (* サンクの値を保存する。失敗したら元に戻すために code と env を持つ *)
  | KApply of thunk list (* 値に残りの引数を適用する *)
  | KPrim of prim * thunk list * int (* 組み込み関数の i 番目の引数を評価中 *)
  | KGuard of int * thunk array (* 評価中の束縛と辞書の組。値が決まったら印を外す *)

let stk = ref (Array.make 1597 KNone)
let fib_prev = ref 987
let sp = ref 0
let base = ref 0

(* 1 段あたり 512 バイト (Node.js で、深い再帰の JS のヒープの増え方を測った値に近いもの) *)
let () = estimate_kb := fun () -> !sp / 2

(* フィボナッチ数列の次の大きさの配列に写す *)
let grow () =
  let n = Array.length !stk in
  let m = n + !fib_prev in
  fib_prev := n;
  check_memory ();
  let a = try Array.make m KNone with Out_of_memory | Invalid_argument _ -> out_of_memory () in
  Array.blit !stk 0 a 0 n;
  stk := a

let push f =
  if !sp >= Array.length !stk then grow ();
  Array.unsafe_set !stk !sp f;
  incr sp

let steps = ref 0

(* 評価器を通らずに長く回る組み込み関数 (list.* など) も、同じ間隔でメモリの使用量を確かめる *)
let tick () =
  incr steps;
  if !steps land 0xFFFF = 0 then check_memory ()

let rec is_ready th = match th.st with Done _ -> true | Ind t -> is_ready t | _ -> false

let dummy_thunk = ready (VInt Z.zero)

(* Num の値を作る (分母が 1 なら VInt) *)
let num_v (q : Rat.t) = if Z.equal q.den Z.one then VInt q.num else VRat q

let delay c env =
  match c with
  | Ref (h, i) -> (lookup env h).(i)
  | Global s -> !globals.(s)
  | Lit l -> (match l.th with Some t -> t | None -> let t = ready l.v in l.th <- Some t; t)
  | Lam (n, body) -> ready (VClo (n, body, env, []))
  | _ -> { st = Delayed (c, env) }

(* 評価中の「束縛と辞書の組」(0.26、B-1)。辞書は同じサンク (物理的に同じもの) を同じ辞書とみなす *)
let guards : (int * thunk array) list ref = ref []
let same_dicts a b = Array.length a = Array.length b && Array.for_all2 ( == ) a b
let remove_guard slot vals =
  let rec rm = function [] -> [] | ((s, v) as g) :: r -> if s = slot && v == vals then r else g :: rm r in
  guards := rm !guards

let rec ev c env =
  incr steps;
  if !steps land 0xFFFF = 0 then check_memory ();
  match c with
  | Lit l -> ret l.v
  | Ref (h, i) -> fth (lookup env h).(i)
  | Global s -> fth !globals.(s)
  | Lam (n, body) -> ret (VClo (n, body, env, []))
  | Enter body -> ev body (Fr ([||], Nil))
  | Bind (rhs, body) ->
      let vals = [| dummy_thunk |] in
      let fr = Fr (vals, env) in
      (* 右辺が名前や定数なら、そのサンクを共有する (新しいサンクを作ると、評価されないまま外側の環境を
         持ち続け、古い値を手放せなくなる。#case が挿入する束縛など)。自分自身を指す Ref (0, _) だけは遅延のまま *)
      vals.(0) <- (match rhs with Ref (0, _) -> { st = Delayed (rhs, fr) } | _ -> delay rhs fr);
      ev body fr
  | App (f, args) ->
      let ths = List.map (fun a -> delay a env) args in
      (match f with
      | Global s -> (match !globals.(s).st with Done fv -> app fv ths | _ -> push (KApply ths); ev f env)
      | _ -> push (KApply ths); ev f env)
  | Hole h -> ev (target h) env
  | Guard (slot, body) ->
      let vals = match env with Fr (v, _) -> v | Nil -> [||] in
      if List.exists (fun (s, v) -> s = slot && same_dicts v vals) !guards then loop_err ();
      guards := (slot, vals) :: !guards;
      push (KGuard (slot, vals));
      ev body env

(* サンクを末尾の位置で評価する *)
and fth th =
  match th.st with
  | Done v -> ret v
  | Ind t -> fth t
  | Evaluating -> loop_err ()
  | Delayed (c, e) ->
      (if !sp > !base then
         match Array.unsafe_get !stk (!sp - 1) with
         | KUpdate (t0, _, _) -> th.st <- Ind t0
         | _ -> push (KUpdate (th, c, e)); th.st <- Evaluating
       else (push (KUpdate (th, c, e)); th.st <- Evaluating));
      ev c e

and ret v =
  if !sp = !base then v
  else begin
    decr sp;
    let f = Array.unsafe_get !stk !sp in
    Array.unsafe_set !stk !sp KNone;
    match f with
    | KUpdate (t, _, _) -> t.st <- Done v; ret v
    | KApply args -> app v args
    | KPrim (p, args, i) -> primk p args (i + 1)
    | KGuard (slot, vals) -> remove_guard slot vals; ret v
    | KNone -> Errors.internal "empty continuation"
  end

and app f args =
  match args with
  | [] -> ret f
  | _ -> (
      match f with
      | VClo (n, body, cenv, have) ->
          let nh = List.length have and na = List.length args in
          if nh + na < n then ret (VClo (n, body, cenv, have @ args))
          else if nh + na = n then ev body (Fr (Array.of_list (have @ args), cenv))
          else
            let now, rest = split (n - nh) args in
            push (KApply rest);
            ev body (Fr (Array.of_list (have @ now), cenv))
      | VPrim (p, have) ->
          let nh = List.length have and na = List.length args in
          if nh + na < p.parity then ret (VPrim (p, have @ args))
          else if nh + na = p.parity then primk p (have @ args) 0
          else
            let now, rest = split (p.parity - nh) args in
            push (KApply rest);
            primk p (have @ now) 0
      | _ -> not_fn ())

(* 組み込み関数: 正格な引数を i 番目から順に評価してから呼ぶ *)
and primk p args i =
  let rec next = function
    | [] -> None
    | j :: r -> if j >= i && not (is_ready (List.nth args j)) then Some j else next r
  in
  match next p.pstrict with
  | Some j -> push (KPrim (p, args, j)); fth (List.nth args j)
  | None -> (match p.pfn args with VTail th -> fth th | v -> ret v)

(* OCaml の側から評価器を呼ぶ。スタックの今の位置を底として、そこまで戻ったら値を返す。
   失敗したら、評価中だったサンクを元に戻す *)
let run_from f =
  let saved = !base in
  base := !sp;
  match f () with
  | v -> base := saved; v
  | exception e ->
      for k = !sp - 1 downto !base do
        (match Array.unsafe_get !stk k with
         | KUpdate (t, c, en) -> t.st <- Delayed (c, en)
         | KGuard (slot, vals) -> remove_guard slot vals
         | _ -> ());
        Array.unsafe_set !stk k KNone
      done;
      sp := !base;
      base := saved;
      let e = match e with Out_of_memory -> (try out_of_memory () with e' -> e') | e -> e in
      raise e

let rec force t =
  match t.st with
  | Done v -> v
  | Ind t' -> (match t'.st with Done v -> t.st <- Done v; v | _ -> force t')
  | _ -> run_from (fun () -> fth t)

let apply f args = match args with [] -> f | _ -> run_from (fun () -> app f args)
let eval c env = run_from (fun () -> ev c env)

(* 評価が終わった後のスタックを小さく戻す *)
let reset_stack () =
  guards := [];
  stk := Array.make 1597 KNone;
  fib_prev := 987;
  sp := 0;
  base := 0

(* 実行が終わった後、大域の値とスタックを手放す (同じプロセスで次の実行をするブラウザ版のため) *)
let release () =
  reset_stack ();
  globals := [||]

let load_globals codes =
  reset_stack ();
  globals := Array.map (fun c -> { st = Delayed (c, Nil) }) codes

(* 直和型の値 (Scott 符号化) のアームを、評価器を呼ばずに読む。コンストラクタが作る値の形
   (\ アーム... , アームk フィールド...) なら、選ばれたアームの番号とフィールドのサンクを返す。
   それ以外の形の値なら None (呼び出し側は値をアームに適用して調べる)。
   この読み方は、値の本体を評価した場合と同じ結果になる *)
let select_fast v =
  match v with
  | VClo (_, Ref (0, k), _, []) -> Some (k, [])
  | VClo (_, App (Ref (0, k), args), cenv, []) -> (
      try
        Some
          ( k,
            List.map
              (function Ref (h, i) when h >= 1 -> (lookup cenv (h - 1)).(i) | _ -> raise Exit)
              args )
      with Exit -> None)
  | _ -> None
