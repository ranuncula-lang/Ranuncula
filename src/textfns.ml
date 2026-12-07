(* Bodies of the text.* built-ins (strings in reference "List of built-in functions", D46)

   Positions and lengths are counted in graphemes. Functions that search strings (starts-with?, ends-with?, contains?, index-of,
   replace, split) count a match only if both ends are on grapheme boundaries (N51).
   Matches are searched as bytes, and whether both ends are boundaries is checked against the target's boundary table. *)

let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r'

(* the first byte position at or after from in s where needle starts *)
let find_from s needle from =
  let n = String.length s and m = String.length needle in
  let rec at i j = j >= m || (String.unsafe_get s (i + j) = String.unsafe_get needle j && at i (j + 1)) in
  let rec go i = if i + m > n then None else if at i 0 then Some i else go (i + 1) in
  if m = 0 then Some from else go from

(* split at non-overlapping matches (needle is not empty) *)
let split_on needle s =
  let m = String.length needle in
  let rec go from acc =
    match find_from s needle from with
    | Some i -> go (i + m) (String.sub s from (i - from) :: acc)
    | None -> List.rev (String.sub s from (String.length s - from) :: acc)
  in
  go 0 []

let graphemes s = List.map (fun (a, b) -> String.sub s a (b - a)) (Grapheme.clusters s)

(* Grapheme boundary table: bounds.(i) says whether byte position i is a grapheme boundary (start and end are boundaries).
   index.(i) is the number of graphemes before boundary i *)
let boundaries s =
  let n = String.length s in
  let bounds = Array.make (n + 1) false and index = Array.make (n + 1) 0 in
  bounds.(0) <- true;
  List.iteri (fun k (a, b) -> bounds.(a) <- true; index.(a) <- k; bounds.(b) <- true; index.(b) <- k + 1) (Grapheme.clusters s);
  (bounds, index)

(* byte position of the first match at or after from whose ends are both boundaries (needle is not empty) *)
let find_bounded bounds s needle from =
  let m = String.length needle in
  let rec go from =
    match find_from s needle from with
    | Some i when bounds.(i) && bounds.(i + m) -> Some i
    | Some i -> go (i + 1)
    | None -> None
  in
  go from

(* split at non-overlapping matches whose ends are both boundaries (needle is not empty) *)
let split_bounded needle s =
  let bounds, _ = boundaries s in
  let m = String.length needle in
  let rec go from acc =
    match find_bounded bounds s needle from with
    | Some i -> go (i + m) (String.sub s from (i - from) :: acc)
    | None -> List.rev (String.sub s from (String.length s - from) :: acc)
  in
  go 0 []

let split sep s = if s = "" then [ "" ] else if sep = "" then graphemes s else split_bounded sep s

(* split at \n and \r\n. If the part after the last line break is empty, that empty line is not included *)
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

(* binary search in a table of [from; to] pairs sorted ascending *)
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

let starts_with p s =
  let m = String.length p in
  m <= String.length s && String.sub s 0 m = p && (m = 0 || (fst (boundaries s)).(m))

let ends_with p s =
  let n = String.length s and m = String.length p in
  m <= n && String.sub s (n - m) m = p && (m = 0 || (fst (boundaries s)).(n - m))

let contains p s = p = "" || (find_from s p 0 <> None && find_bounded (fst (boundaries s)) s p 0 <> None)

(* position (in graphemes) of the first match whose ends are both boundaries *)
let index_of p s =
  if p = "" then Some 0
  else
    match find_from s p 0 with
    | None -> None
    | Some _ ->
        let bounds, index = boundaries s in
        Option.map (fun i -> index.(i)) (find_bounded bounds s p 0)

let replace from to_ s = if from = "" then s else String.concat to_ (split_bounded from s)

let repeat n s =
  if n <= 0 then ""
  else begin
    let b = Buffer.create (String.length s * n) in
    for _ = 1 to n do Buffer.add_string b s done;
    Buffer.contents b
  end

let reverse s = String.concat "" (List.rev (graphemes s))

(* w - length graphemes repeating fill until the length is w (the last repetition is cut) *)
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
