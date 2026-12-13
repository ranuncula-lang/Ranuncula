(* Arithmetic on Num (exact rationals; reference "Rules of arithmetic", D61). The value is held in Runtime as either
   VInt (denominator 1; Z.t) or VRat (denominator 2 or more; Rat.t, reduced).
   Integer-only computations stay in Z (the fast integer path); Rat (src/rat.ml) is used only when either side is a fraction.
   This module only has pure functions that do not know the value representation *)

(* an integer if the denominator is 1 *)
let is_int (q : Rat.t) = Z.equal q.den Z.one

(* integer truncated toward 0. Used for counts, sizes, exponents, etc. *)
let trunc (q : Rat.t) = Z.div q.num q.den

(* floor and ceiling *)
let floor (q : Rat.t) = Z.fdiv q.num q.den
let ceil (q : Rat.t) = Z.cdiv q.num q.den

(* nearest integer (ties to even / ties away from 0) *)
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

(* Euclidean division (b ≠ 0): a = b * q + r, 0 <= r < |b|, q an integer *)
let ediv (a : Rat.t) (b : Rat.t) =
  let q = Z.mul (Z.of_int (Rat.sign b)) (floor (Rat.div a (Rat.abs b))) in
  (q, Rat.sub a (Rat.mul b (Rat.of_bigint q)))

(* upper bound of a power's exponent (results that get too large are left to the caller's out_of_memory) *)
let pow_big = Z.shift_left Z.one 40

(* the largest result of a power in bits (GMP's mpz holds at most about 2^37 bits) *)
let pow_bits_max = Z.shift_left Z.one 36

(* set by Runtime: fails with R0001 when a value of the given number of bytes exceeds the memory limit (C1) *)
let size_check : (Z.t -> unit) ref = ref (fun _ -> ())
let check_size b = !size_check b

(* b to the power e (e an integer; negative gives the reciprocal; 0 to a negative power is 0). too_big is called when the result cannot be held *)
let pow ~too_big (b : Rat.t) (e : Z.t) =
  if Z.sign e = 0 then Rat.one
  else if Rat.sign b = 0 then (if Z.sign e > 0 then Rat.zero else Rat.zero)
  else if Rat.equal b Rat.one then Rat.one
  else if Rat.equal b Rat.minus_one then (if Z.is_even e then Rat.one else Rat.minus_one)
  else if Z.gt (Z.abs e) pow_big || not (Z.fits_int e) then too_big ()
  else
    let k = abs (Z.to_int e) in
    (* B1: GMP cannot hold more than about 2^37 bits; check the size before Z.pow *)
    let bits z = Z.mul (Z.of_int (Z.numbits z)) (Z.of_int k) in
    let total = Z.add (bits b.num) (bits b.den) in
    if Z.gt total pow_bits_max then too_big ()
    else (
      check_size (Z.div total (Z.of_int 8));
      let r = Rat.make (Z.pow b.num k) (Z.pow b.den k) in
      if Z.sign e > 0 then r else Rat.inv r)

(* if the denominator's prime factors are only 2 and 5, the number of decimal digits it ends after *)
let decimal_digits (d : Z.t) =
  let rec strip d p k = if Z.equal (Z.rem d (Z.of_int p)) Z.zero then strip (Z.div d (Z.of_int p)) p (k + 1) else (d, k) in
  let d, twos = strip d 2 0 in
  let d, fives = strip d 5 0 in
  if Z.equal d Z.one then Some (max twos fives) else None

(* inspect form (reference "inspect format"): integer, exact decimal, or fraction. Negative numbers start with - *)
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

(* decimal with n fractional digits (exact value rounded to the nearest digit, ties to even; no - for 0) *)
let to_fixed n (q : Rat.t) =
  let scaled = round_even (Rat.mul q (Rat.of_bigint (Z.pow (Z.of_int 10) n))) in
  let neg = Z.sign scaled < 0 in
  let ds = Z.to_string (Z.abs scaled) in
  let ds = if String.length ds <= n then String.make (n - String.length ds + 1) '0' ^ ds else ds in
  let ip = String.sub ds 0 (String.length ds - n) and fp = String.sub ds (String.length ds - n) n in
  (if neg then "-" else "") ^ ip ^ if n > 0 then "." ^ fp else ""

(* nearest Float (ties to even). Infinity if out of range *)
let min_normal = Rat.make Z.one (Z.shift_left Z.one 1022)

let to_float (q : Rat.t) =
  if is_int q then Z.to_float q.num
  else if Rat.compare (Rat.abs q) min_normal < 0 then
    (* subnormal range: round once to a multiple of 2^-1074 (rounding to 53 bits then ldexp would round twice) *)
    let n = round_even (Rat.mul q (Rat.of_bigint (Z.shift_left Z.one 1074))) in
    Float.copy_sign (Float.ldexp (Z.to_float n) (-1074)) (float_of_int (Rat.sign q))
  else
    (* align the digits of numerator and denominator, compute an integer quotient of more than 53 bits, then round *)
    let neg = Rat.sign q < 0 in
    let a = Z.abs q.num and b = q.den in
    let shift = 64 - (Z.numbits a - Z.numbits b) in
    let a', b' = if shift >= 0 then (Z.shift_left a shift, b) else (a, Z.shift_left b (-shift)) in
    let quo, rem = Z.div_rem a' b' in
    (* if there is a remainder, set the lowest bit (sticky) and leave rounding to Z.to_float *)
    let quo = if Z.sign rem <> 0 then Z.logor (Z.shift_left quo 1) Z.one else Z.shift_left quo 1 in
    let f = Float.ldexp (Z.to_float quo) (-shift - 1) in
    if neg then -.f else f

(* the exact value of a finite Float (nan and infinity give 0) *)
let of_float f = if Float.is_finite f then Rat.of_float f else Rat.zero
