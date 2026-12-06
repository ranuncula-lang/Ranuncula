(* 正確な有理数の最小限の実装 (Num の分数の部分。D61)。
   zarith の Q を使わないのは、ブラウザ版 (wasm_of_ocaml と zarith_stubs_js) で Q を引き込むと
   置き換えのない部品が要って作れないため。値は常に約分し、分母は正 *)
type t = { num : Z.t; den : Z.t }

let zero = { num = Z.zero; den = Z.one }
let one = { num = Z.one; den = Z.one }
let minus_one = { num = Z.minus_one; den = Z.one }
let of_bigint z = { num = z; den = Z.one }

(* 分子と分母から (d は 0 でないこと) *)
let make n d =
  let n, d = if Z.sign d < 0 then (Z.neg n, Z.neg d) else (n, d) in
  if Z.equal d Z.one then { num = n; den = d }
  else
    let g = Z.gcd n d in
    if Z.equal g Z.one then { num = n; den = d } else { num = Z.divexact n g; den = Z.divexact d g }

let sign q = Z.sign q.num
let neg q = { q with num = Z.neg q.num }
let abs q = { q with num = Z.abs q.num }
let inv q = make q.den q.num
let equal a b = Z.equal a.num b.num && Z.equal a.den b.den
let compare a b = if Z.equal a.den b.den then Z.compare a.num b.num else Z.compare (Z.mul a.num b.den) (Z.mul b.num a.den)
let add a b = if Z.equal a.den b.den then make (Z.add a.num b.num) a.den else make (Z.add (Z.mul a.num b.den) (Z.mul b.num a.den)) (Z.mul a.den b.den)
let sub a b = add a (neg b)
let mul a b = make (Z.mul a.num b.num) (Z.mul a.den b.den)
let div a b = make (Z.mul a.num b.den) (Z.mul a.den b.num)
let to_string q = if Z.equal q.den Z.one then Z.to_string q.num else Z.to_string q.num ^ "/" ^ Z.to_string q.den

(* 有限の Float の正確な値 *)
let of_float f =
  if f = 0.0 then zero
  else
    let m, e = Float.frexp f in
    (* f = m * 2^e、0.5 <= |m| < 1。m * 2^53 は整数 *)
    let n = Z.of_float (Float.ldexp m 53) and e = e - 53 in
    if e >= 0 then of_bigint (Z.shift_left n e) else make n (Z.shift_left Z.one (-e))
