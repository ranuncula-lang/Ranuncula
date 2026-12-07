(* Forms of numeric literals (reference "Numeric literals", D61). Shared by the lexer and text.to-num

   - Decimal: a digit sequence. Decimal-point form: digits . digits
   - Exponent notation: a decimal integer or decimal-point form followed by e, an optional -, and digits
   - Hexadecimal: 0x followed by hex digits. Binary: 0b followed by 0s and 1s
   - Fraction: decimal integer / decimal integer (Zero_denominator if the denominator is 0)
   - Inside a digit sequence, one _ may be placed between two digits
   - A leading ~ or - makes it negative (D45)
   - Trailing f: a Float from a decimal integer, decimal-point form or exponent notation (not allowed on hex, binary or fractions)
   Without f the value is a Num (exact rational; never rounded) *)

type t = Num of Rat.t | Float of float

type error =
  | Bad (* not a numeric literal *)
  | Zero_denominator (* the denominator of a fraction is 0 *)
  | Too_big (* the exponent is too large to hold as a Num (implementation limit) *)

(* Upper bound of the absolute exponent in Num exponent notation (implementation limit) *)
let max_exponent = 1_000_000

(* From position i, read one or more is_d digits with single _ allowed between them. Returns the position after and the digits without _ *)
let group is_d s i =
  let n = String.length s in
  let b = Buffer.create 16 in
  let rec go j =
    if j < n && is_d s.[j] then (Buffer.add_char b s.[j]; go (j + 1))
    else if j < n && s.[j] = '_' && j + 1 < n && is_d s.[j + 1] then go (j + 1)
    else j
  in
  if i < n && is_d s.[i] then let j = go i in Some (j, Buffer.contents b) else None

let is_dec c = c >= '0' && c <= '9'
let is_hex c = is_dec c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
let is_bin c = c = '0' || c = '1'

let pow10 n = Z.pow (Z.of_int 10) n

let parse_full s : (t, error) result =
  let n = String.length s in
  let neg = n > 0 && (s.[0] = '~' || s.[0] = '-') in
  let i = if neg then 1 else 0 in
  let sign_q q = if neg then Rat.neg q else q in
  let sign_f f = if neg then -.f else f in
  let prefixed is_d base =
    match group is_d s (i + 2) with
    | Some (j, ds) when j = n -> Ok (Num (sign_q (Rat.of_bigint (Z.of_string_base base ds))))
    | _ -> Error Bad
  in
  if n >= i + 2 && s.[i] = '0' && s.[i + 1] = 'x' then prefixed is_hex 16
  else if n >= i + 2 && s.[i] = '0' && s.[i + 1] = 'b' then prefixed is_bin 2
  else
    match group is_dec s i with
    | None -> Error Bad
    | Some (j, int_part) when j < n && s.[j] = '/' -> (
        (* fraction *)
        match group is_dec s (j + 1) with
        | Some (k, den) when k = n ->
            let d = Z.of_string den in
            if Z.sign d = 0 then Error Zero_denominator else Ok (Num (sign_q (Rat.make (Z.of_string int_part) d)))
        | _ -> Error Bad)
    | Some (j, int_part) -> (
        let frac, j =
          if j < n && s.[j] = '.' then
            match group is_dec s (j + 1) with Some (k, f) -> (Some f, k) | None -> (Some "", -1)
          else (None, j)
        in
        if j < 0 || frac = Some "" then Error Bad
        else
          let exp, j =
            if j < n && s.[j] = 'e' then
              let k = if j + 1 < n && s.[j + 1] = '-' then j + 2 else j + 1 in
              match group is_dec s k with
              | Some (m, e) -> (Some ((if k = j + 2 then "-" else "") ^ e), m)
              | None -> (None, -1)
            else (None, j)
          in
          let is_float = j = n - 1 && j >= 0 && s.[j] = 'f' in
          if j <> n && not is_float then Error Bad
          else if is_float then
            let txt =
              int_part ^ (match frac with Some f -> "." ^ f | None -> "") ^ match exp with Some e -> "e" ^ e | None -> ""
            in
            (* strtod rounds correctly even for very large exponents (overflow gives infinity, underflow gives 0) *)
            match float_of_string_opt txt with Some f -> Ok (Float (sign_f f)) | None -> Error Bad
          else
            (* Num: build the exact value from the mantissa digits, the number of fractional digits and the exponent *)
            let f = match frac with Some f -> f | None -> "" in
            let mant = Z.of_string (int_part ^ f) in
            let e = match exp with Some e -> Z.of_string e | None -> Z.zero in
            let e = Z.sub e (Z.of_int (String.length f)) in
            if Z.sign mant = 0 then Ok (Num Rat.zero)
            else if Z.gt (Z.abs e) (Z.of_int max_exponent) then Error Too_big
            else
              let e = Z.to_int e in
              Ok (Num (sign_q (if e >= 0 then Rat.of_bigint (Z.mul mant (pow10 e)) else Rat.make mant (pow10 (-e))))))

let parse s = match parse_full s with Ok v -> Some v | Error _ -> None

(* Turn a decimal digit sequence into an int. Values that do not fit become max_int (used only for range checks,
   such as the n of %n. Gives the same result even though int is 63 bits natively and 31 bits in the browser
   build) *)
let saturating_nat s =
  if s = "" || not (String.for_all (fun c -> c >= '0' && c <= '9') s) then None
  else
    Some
      (String.fold_left
         (fun acc c -> let d = Char.code c - 48 in if acc > (max_int - d) / 10 then max_int else (acc * 10) + d)
         0 s)
