(* 数値リテラルの形 (仕様「数値リテラル」)。字句解析と text.to-int / text.to-float が共有する

   - 10 進数: 数字の並び。小数の形は 数字の並び . 数字の並び
   - 指数表記: 10 進数の整数か小数の形の後ろに e、必要なら -、数字の並び
   - 16 進数: 0x の後ろに 16 進数の数字の並び。2 進数: 0b の後ろに 0 と 1 の並び
   - 数字の並びの中では、数字と数字の間に _ を1つ置ける
   - 全体の前に ~ か - を置くと負の数 (D45) *)

type t = Int of Z.t | Float of float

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

let parse s =
  let n = String.length s in
  let neg = n > 0 && (s.[0] = '~' || s.[0] = '-') in
  let i = if neg then 1 else 0 in
  let sign_z z = if neg then Z.neg z else z in
  let sign_f f = if neg then -.f else f in
  let prefixed is_d base =
    match group is_d s (i + 2) with
    | Some (j, ds) when j = n -> Some (Int (sign_z (Z.of_string_base base ds)))
    | _ -> None
  in
  if n >= i + 2 && s.[i] = '0' && s.[i + 1] = 'x' then prefixed is_hex 16
  else if n >= i + 2 && s.[i] = '0' && s.[i + 1] = 'b' then prefixed is_bin 2
  else
    match group is_dec s i with
    | None -> None
    | Some (j, int_part) -> (
        let frac, j =
          if j < n && s.[j] = '.' then
            match group is_dec s (j + 1) with Some (k, f) -> (Some f, k) | None -> (Some "", -1)
          else (None, j)
        in
        if j < 0 || frac = Some "" then None
        else
          let exp, j =
            if j < n && s.[j] = 'e' then
              let k = if j + 1 < n && s.[j + 1] = '-' then j + 2 else j + 1 in
              match group is_dec s k with
              | Some (m, e) -> (Some ((if k = j + 2 then "-" else "") ^ e), m)
              | None -> (None, -1)
            else (None, j)
          in
          if j <> n then None
          else
            match (frac, exp) with
            | None, None -> Some (Int (sign_z (Z.of_string int_part)))
            | _ ->
                let txt =
                  int_part
                  ^ (match frac with Some f -> "." ^ f | None -> "")
                  ^ match exp with Some e -> "e" ^ e | None -> ""
                in
                (* 指数がとても大きい場合も strtod が正しく丸める (溢れは無限大、小さすぎれば 0) *)
                Option.map (fun f -> Float (sign_f f)) (float_of_string_opt txt))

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
