(* 乱数の生成器 (仕様「乱数」): xoshiro256** と、種から状態を作る SplitMix64。
   どの処理系でも同じ種から同じ並びが出るよう、仕様の手順どおりに計算する。
   状態は 4 つの 64 ビットの値。Seed の値としては、これを 32 バイトの文字列にして持つ *)

type state = int64 array (* 長さ 4 *)

let rotl x k = Int64.logor (Int64.shift_left x k) (Int64.shift_right_logical x (64 - k))

(* SplitMix64: 状態を進めて 64 ビットの値を1つ返す *)
let splitmix64 (x : int64 ref) =
  x := Int64.add !x 0x9e3779b97f4a7c15L;
  let z = !x in
  let z = Int64.mul (Int64.logxor z (Int64.shift_right_logical z 30)) 0xbf58476d1ce4e5b9L in
  let z = Int64.mul (Int64.logxor z (Int64.shift_right_logical z 27)) 0x94d049bb133111ebL in
  Int64.logxor z (Int64.shift_right_logical z 31)

(* 64 ビットの符号なしの値と Z の変換。Z.to_int64_unsigned と Z.of_int64_unsigned は
   ブラウザ版の多倍長整数 (zarith_stubs_js) にないので、符号付きの変換で書く *)
let two64 = Z.shift_left Z.one 64
let two63 = Z.shift_left Z.one 63
let u64_of_z r = Z.to_int64 (if Z.geq r two63 then Z.sub r two64 else r) (* 0 <= r < 2^64 *)
let z_of_u64 x = if Int64.compare x 0L >= 0 then Z.of_int64 x else Z.add (Z.of_int64 x) two64

(* random.seed-of n: n を 2^64 で割った余りを SplitMix64 に与えて、状態の4つの値を順に作る *)
let seed_of (n : Z.t) : state =
  let r = Z.erem n two64 in
  let x = ref (u64_of_z r) in
  Array.init 4 (fun _ -> splitmix64 x)

(* xoshiro256**: 次の値と次の状態 (状態は書き換えずに新しく作る) *)
let next (s : state) : int64 * state =
  let s = Array.copy s in
  let result = Int64.mul (rotl (Int64.mul s.(1) 5L) 7) 9L in
  let t = Int64.shift_left s.(1) 17 in
  s.(2) <- Int64.logxor s.(2) s.(0);
  s.(3) <- Int64.logxor s.(3) s.(1);
  s.(1) <- Int64.logxor s.(1) s.(2);
  s.(0) <- Int64.logxor s.(0) s.(3);
  s.(2) <- Int64.logxor s.(2) t;
  s.(3) <- rotl s.(3) 45;
  (result, s)


(* random.int lo hi: 仕様「乱数」の手順 (64 ビットの値を k 個並べ、棄却する) *)
let int lo hi s =
  let lo, hi = if Z.gt lo hi then (hi, lo) else (lo, hi) in
  let n = Z.succ (Z.sub hi lo) in
  let k = (Z.numbits n + 63) / 64 in
  let total = Z.shift_left Z.one (64 * k) in
  let limit = Z.sub total (Z.rem total n) in
  let rec draw s =
    let rec take i x s = if i = 0 then (x, s) else let v, s = next s in take (i - 1) (Z.logor (Z.shift_left x 64) (z_of_u64 v)) s in
    let x, s = take k Z.zero s in
    if Z.lt x limit then (Z.add lo (Z.rem x n), s) else draw s
  in
  draw s

(* random.float: 上位 53 ビットを 2^53 で割る *)
let float s =
  let v, s = next s in
  (Int64.to_float (Int64.shift_right_logical v 11) /. 9007199254740992.0, s)

let to_bytes (s : state) =
  let b = Bytes.create 32 in
  Array.iteri (fun i v -> Bytes.set_int64_le b (8 * i) v) s;
  Bytes.unsafe_to_string b

let of_bytes str : state = Array.init 4 (fun i -> String.get_int64_le str (8 * i))

(* io.seed: OS の乱数から状態を作る。すべて 0 の状態は使えないので避ける *)
let from_os () : state =
  let s =
    match Sysio.random_bytes 32 with
    | Some b -> of_bytes b
    | None -> seed_of (Z.of_float (Sysio.now_ms () *. 1e3))
  in
  if Array.for_all (fun v -> v = 0L) s then seed_of Z.zero else s
