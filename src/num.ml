(* Num (正確な有理数。仕様「演算の規則」、D61) の計算。値の持ち方は Runtime の
   VInt (分母が 1 のもの。Z.t) と VRat (分母が 2 以上のもの。Rat.t、約分済み) の2つ。
   整数どうしの計算は Z のまま行い (整数の速い道)、どちらかが分数のときだけ Rat (src/rat.ml) を使う。
   この模組は値の持ち方を知らない純粋な関数だけを持つ *)

(* 分母が 1 なら整数 *)
let is_int (q : Rat.t) = Z.equal q.den Z.one

(* 切り捨て (0 の方向) の整数。回数、個数、指数などに使う *)
let trunc (q : Rat.t) = Z.div q.num q.den

(* 床と天井 *)
let floor (q : Rat.t) = Z.fdiv q.num q.den
let ceil (q : Rat.t) = Z.cdiv q.num q.den

(* 最も近い整数 (ちょうど中間なら偶数側 / 0 から遠い側) *)
let round_gen ~even (q : Rat.t) =
  if is_int q then q.num
  else
    let f = floor q in
    let c = Rat.compare (Rat.sub q (Rat.of_bigint f)) (Rat.make Z.one (Z.of_int 2)) in
    if c < 0 then f
    else if c > 0 then Z.succ f
    else if even then (if Z.is_even f then f else Z.succ f)
    else if Rat.sign q > 0 then Z.succ f
    else f

let round_even = round_gen ~even:true
let round_away = round_gen ~even:false

(* ユークリッド除算 (b ≠ 0): a = b * q + r、0 <= r < |b|、q は整数 *)
let ediv (a : Rat.t) (b : Rat.t) =
  let q = Z.mul (Z.of_int (Rat.sign b)) (floor (Rat.div a (Rat.abs b))) in
  (q, Rat.sub a (Rat.mul b (Rat.of_bigint q)))

(* 累乗の指数の上限 (結果が大きくなりすぎるものは out_of_memory を呼ぶ側に任せる) *)
let pow_big = Z.shift_left Z.one 40

(* b の e 乗 (e は整数。負なら逆数。0 の負の乗は 0)。too_big は結果を持てないときに呼ぶ *)
let pow ~too_big (b : Rat.t) (e : Z.t) =
  if Z.sign e = 0 then Rat.one
  else if Rat.sign b = 0 then (if Z.sign e > 0 then Rat.zero else Rat.zero)
  else if Rat.equal b Rat.one then Rat.one
  else if Rat.equal b Rat.minus_one then (if Z.is_even e then Rat.one else Rat.minus_one)
  else if Z.gt (Z.abs e) pow_big || not (Z.fits_int e) then too_big ()
  else
    let k = abs (Z.to_int e) in
    let r = Rat.make (Z.pow b.num k) (Z.pow b.den k) in
    if Z.sign e > 0 then r else Rat.inv r

(* 分母の素因数が 2 と 5 だけなら、10 進数で何桁で終わるか *)
let decimal_digits (d : Z.t) =
  let rec strip d p k = if Z.equal (Z.rem d (Z.of_int p)) Z.zero then strip (Z.div d (Z.of_int p)) p (k + 1) else (d, k) in
  let d, twos = strip d 2 0 in
  let d, fives = strip d 5 0 in
  if Z.equal d Z.one then Some (max twos fives) else None

(* show の形 (仕様「show の形式」): 整数、正確な小数、分数。負の数は - で始める *)
let to_text (q : Rat.t) =
  if is_int q then Z.to_string q.num
  else
    match decimal_digits q.den with
    | Some k ->
        let neg = Rat.sign q < 0 in
        let scaled = Z.div (Z.mul (Z.abs q.num) (Z.pow (Z.of_int 10) k)) q.den in
        let ds = Z.to_string scaled in
        let ds = if String.length ds <= k then String.make (k - String.length ds + 1) '0' ^ ds else ds in
        let ip = String.sub ds 0 (String.length ds - k) and fp = String.sub ds (String.length ds - k) k in
        (if neg then "-" else "") ^ ip ^ "." ^ fp
    | None -> Z.to_string q.num ^ "/" ^ Z.to_string q.den

(* 小数点以下 n 桁の 10 進数 (正確な値を最も近い桁に丸める。ちょうど中間なら偶数側。0 なら - を付けない) *)
let to_fixed n (q : Rat.t) =
  let scaled = round_even (Rat.mul q (Rat.of_bigint (Z.pow (Z.of_int 10) n))) in
  let neg = Z.sign scaled < 0 in
  let ds = Z.to_string (Z.abs scaled) in
  let ds = if String.length ds <= n then String.make (n - String.length ds + 1) '0' ^ ds else ds in
  let ip = String.sub ds 0 (String.length ds - n) and fp = String.sub ds (String.length ds - n) n in
  (if neg then "-" else "") ^ ip ^ if n > 0 then "." ^ fp else ""

(* 最も近い Float (ちょうど中間なら偶数側)。範囲を超えれば無限大 *)
let min_normal = Rat.make Z.one (Z.shift_left Z.one 1022)

let to_float (q : Rat.t) =
  if is_int q then Z.to_float q.num
  else if Rat.compare (Rat.abs q) min_normal < 0 then
    (* 非正規化数の範囲: 2^-1074 の倍数に一度だけ丸める (53 ビットに丸めてから ldexp すると二重に丸まる) *)
    let n = round_even (Rat.mul q (Rat.of_bigint (Z.shift_left Z.one 1074))) in
    Float.copy_sign (Float.ldexp (Z.to_float n) (-1074)) (float_of_int (Rat.sign q))
  else
    (* 分子と分母の桁を揃え、53 ビットより多くの商を整数で求めてから丸める *)
    let neg = Rat.sign q < 0 in
    let a = Z.abs q.num and b = q.den in
    let shift = 64 - (Z.numbits a - Z.numbits b) in
    let a', b' = if shift >= 0 then (Z.shift_left a shift, b) else (a, Z.shift_left b (-shift)) in
    let quo, rem = Z.div_rem a' b' in
    (* 余りがあれば、最下位に 1 を立てて (sticky)、Z.to_float の丸めに任せる *)
    let quo = if Z.sign rem <> 0 then Z.logor (Z.shift_left quo 1) Z.one else Z.shift_left quo 1 in
    let f = Float.ldexp (Z.to_float quo) (-shift - 1) in
    if neg then -.f else f

(* Float の有限の値を正確に (nan と無限大は 0) *)
let of_float f = if Float.is_finite f then Rat.of_float f else Rat.zero
