(* text.* の組み込み関数の本体 (仕様「組み込み関数の一覧」の文字列、D46)

   位置と長さは書記素の単位で数える。一致はコードポイントの並びとして探す
   (UTF-8 では、コードポイントの並びの一致とバイト列の一致は同じ)。 *)

let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r'

(* s の位置 from 以降で、needle が始まる最初のバイト位置 *)
let find_from s needle from =
  let n = String.length s and m = String.length needle in
  let rec at i j = j >= m || (String.unsafe_get s (i + j) = String.unsafe_get needle j && at i (j + 1)) in
  let rec go i = if i + m > n then None else if at i 0 then Some i else go (i + 1) in
  if m = 0 then Some from else go from

(* 重ならない一致で分ける (needle は空でない) *)
let split_on needle s =
  let m = String.length needle in
  let rec go from acc =
    match find_from s needle from with
    | Some i -> go (i + m) (String.sub s from (i - from) :: acc)
    | None -> List.rev (String.sub s from (String.length s - from) :: acc)
  in
  go 0 []

let graphemes s = List.map (fun (a, b) -> String.sub s a (b - a)) (Grapheme.clusters s)

let split sep s = if s = "" then [ "" ] else if sep = "" then graphemes s else split_on sep s

(* \n と \r\n で分ける。最後の改行の後ろが空なら、その空の行は含めない *)
let lines s =
  let parts = split_on "\n" s in
  let n = List.length parts in
  let parts =
    List.mapi
      (fun i p ->
        let l = String.length p in
        if i < n - 1 && l > 0 && p.[l - 1] = '\r' then String.sub p 0 (l - 1) else p)
      parts
  in
  match List.rev parts with "" :: rest -> List.rev rest | _ -> parts

let words s =
  let out = ref [] and b = Buffer.create 16 in
  let flush () = if Buffer.length b > 0 then (out := Buffer.contents b :: !out; Buffer.clear b) in
  String.iter (fun c -> if is_space c then flush () else Buffer.add_char b c) s;
  flush ();
  List.rev !out

let trim_start s =
  let n = String.length s in
  let i = ref 0 in
  while !i < n && is_space s.[!i] do incr i done;
  String.sub s !i (n - !i)

let trim_end s =
  let j = ref (String.length s) in
  while !j > 0 && is_space s.[!j - 1] do decr j done;
  String.sub s 0 !j

let trim s = trim_end (trim_start s)

(* [元; 先] の組を昇順に並べた表で、二分探索する *)
let lookup (tbl : int array) cp =
  let rec go lo hi =
    if lo >= hi then cp
    else
      let m = (lo + hi) / 2 in
      let k = tbl.(2 * m) in
      if k = cp then tbl.((2 * m) + 1) else if k < cp then go (m + 1) hi else go lo m
  in
  go 0 (Array.length tbl / 2)

let map_cps tbl s =
  let b = Buffer.create (String.length s) in
  Array.iter (fun (cp, _) -> Buffer.add_utf_8_uchar b (Uchar.of_int (lookup tbl cp))) (Grapheme.decode s);
  Buffer.contents b

let upper = map_cps Unicode_data.upper_map
let lower = map_cps Unicode_data.lower_map

let starts_with p s = String.length p <= String.length s && String.sub s 0 (String.length p) = p
let ends_with p s =
  let n = String.length s and m = String.length p in
  m <= n && String.sub s (n - m) m = p
let contains p s = find_from s p 0 <> None

(* 書記素の境目で始まる最初の一致の位置 (書記素の単位) *)
let index_of p s =
  if p = "" then Some 0
  else begin
    let starts = Array.of_list (List.map fst (Grapheme.clusters s)) in
    let idx = Hashtbl.create (Array.length starts) in
    Array.iteri (fun i b -> Hashtbl.replace idx b i) starts;
    let rec go from =
      match find_from s p from with
      | None -> None
      | Some i -> (match Hashtbl.find_opt idx i with Some g -> Some g | None -> go (i + 1))
    in
    go 0
  end

let replace from to_ s = if from = "" then s else String.concat to_ (split_on from s)

let repeat n s =
  if n <= 0 then ""
  else begin
    let b = Buffer.create (String.length s * n) in
    for _ = 1 to n do Buffer.add_string b s done;
    Buffer.contents b
  end

let reverse s = String.concat "" (List.rev (graphemes s))

(* 長さ w になるまで、fill を繰り返した w - 長さ 個の書記素 (最後の繰り返しは途中で切る) *)
let padding w fill s =
  let len = Grapheme.length s in
  if len >= w || fill = "" then None
  else begin
    let gs = Array.of_list (graphemes fill) in
    let k = Array.length gs in
    let b = Buffer.create 16 in
    for i = 0 to w - len - 1 do Buffer.add_string b gs.(i mod k) done;
    Some (Buffer.contents b)
  end

let pad_start w fill s = match padding w fill s with Some p -> p ^ s | None -> s
let pad_end w fill s = match padding w fill s with Some p -> s ^ p | None -> s
