(* 数値リテラルの形 (仕様「数値リテラル」、D61)。字句解析と text.to-num が共有する

   - 10 進数: 数字の並び。小数の形は 数字の並び . 数字の並び
   - 指数表記: 10 進数の整数か小数の形の後ろに e、必要なら -、数字の並び
   - 16 進数: 0x の後ろに 16 進数の数字の並び。2 進数: 0b の後ろに 0 と 1 の並び
   - 分数: 10 進数の整数の形 / 10 進数の整数の形 (分母が 0 なら Zero_denominator)
   - 数字の並びの中では、数字と数字の間に _ を1つ置ける
   - 全体の前に ~ か - を置くと負の数 (D45)
   - 末尾の f: 10 進数の整数の形、小数の形、指数表記の Float (16 進数、2 進数、分数には付けられない)
   f のないものは Num (正確な有理数。丸めない) *)

type t = Num of Rat.t | Float of float

type error =
  | Bad (* 数値リテラルの形でない *)
  | Zero_denominator (* 分数の分母が 0 *)
  | Too_big (* 指数が大きすぎて Num の値を持てない (処理系の限界) *)

(* Num の指数表記で扱える指数の絶対値の上限 (処理系の限界) *)
let max_exponent = 1_000_000

(* 位置 i から、is_d の数字を1つ以上、間に _ を1つずつ置ける並びを読む。読んだ後の位置と、_ を除いた数字 *)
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
        (* 分数 *)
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
            (* 指数がとても大きい場合も strtod が正しく丸める (溢れは無限大、小さすぎれば 0) *)
            match float_of_string_opt txt with Some f -> Ok (Float (sign_f f)) | None -> Error Bad
          else
            (* Num: 仮数の数字の並びと、小数点以下の桁数と指数から、正確な値を作る *)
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

(* 10 進数の数字の並びを int にする。int に収まらない値は max_int にする (%n の n など、
   範囲を調べるためだけに使う値。int の幅がネイティブ版 63 ビット、ブラウザ版 31 ビットと
   違っても、同じ結果になるようにする) *)
let saturating_nat s =
  if s = "" || not (String.for_all (fun c -> c >= '0' && c <= '9') s) then None
  else
    Some
      (String.fold_left
         (fun acc c -> let d = Char.code c - 48 in if acc > (max_int - d) / 10 then max_int else (acc * 10) + d)
         0 s)
