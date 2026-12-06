(* Minimal exact rationals (the fraction part of Num; D61).
   zarith's Q is not used because pulling Q into the browser build (wasm_of_ocaml and zarith_stubs_js)
   needs parts that have no replacement, so it cannot be built. Values are always reduced and the denominator is positive *)
type t = { num : Z.t; den : Z.t }

let zero = { num = Z.zero; den = Z.one }
let one = { num = Z.one; den = Z.one }
let minus_one = { num = Z.minus_one; den = Z.one }
let of_bigint z = { num = z; den = Z.one }

(* from a numerator and denominator (d must not be 0) *)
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

(* exact value of a finite Float *)
let of_float f =
  if f = 0.0 then zero
  else
    let m, e = Float.frexp f in
    (* f = m * 2^e, 0.5 <= |m| < 1. m * 2^53 is an integer *)
    let n = Z.of_float (Float.ldexp m 53) and e = e - 53 in
    if e >= 0 then of_bigint (Z.shift_left n e) else make n (Z.shift_left Z.one (-e))
