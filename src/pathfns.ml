(* path.* の本体 (仕様「パス」、D51)。パスを文字列のまま扱う純粋な関数で、ファイルシステムは見ない。
   区切りは `/`、`/` で始まるパスが絶対パス。部分は区切りで分けた空でない文字列。
   `.` の部分はないものとして扱い、`..` は打ち消さずに残す (N61) *)

let absolute p = String.length p > 0 && p.[0] = '/'
let parts p = List.filter (fun x -> x <> "" && x <> ".") (String.split_on_char '/' p)

let rec last = function [ x ] -> x | _ :: r -> last r | [] -> raise Not_found
let rec init = function [ _ ] | [] -> [] | x :: r -> x :: init r

let join a b =
  if absolute b || a = "" then b
  else if a.[String.length a - 1] = '/' then a ^ b
  else a ^ "/" ^ b

let split p = (if absolute p then [ "/" ] else []) @ parts p
let join_all l = List.fold_left join "" l

(* 部分の並びからパスを作る *)
let build abs ps = (if abs then "/" else "") ^ String.concat "/" ps

let parent p =
  match parts p with
  | [] -> None
  | [ _ ] -> if absolute p then Some "/" else None
  | ps -> Some (build (absolute p) (init ps))

let name p = match parts p with [] -> None | ps -> (match last ps with ".." -> None | n -> Some n)

(* 名前の最後の `.` より後ろ。`.` が名前の先頭にしかないか、名前の最後にある場合はない *)
let ext_of n = match String.rindex_opt n '.' with Some k when k > 0 && k < String.length n - 1 -> Some (String.sub n (k + 1) (String.length n - k - 1)) | _ -> None
let extension p = Option.bind (name p) ext_of
let stem_of n = match ext_of n with Some e -> String.sub n 0 (String.length n - String.length e - 1) | None -> n
let stem p = Option.map stem_of (name p)

let with_name n p = match name p with None -> p | Some _ -> (match parent p with Some q -> join q n | None -> n)
let with_stem s p = match name p with None -> p | Some n -> with_name (match ext_of n with Some e -> s ^ "." ^ e | None -> s) p
(* e が `.` で始まる場合は、先頭の `.` を1つ取り除いてから使う (N62) *)
let with_extension e p =
  let e = if String.length e > 0 && e.[0] = '.' then String.sub e 1 (String.length e - 1) else e in
  match name p with None -> p | Some n -> with_name (if e = "" then stem_of n else stem_of n ^ "." ^ e) p

(* 文字列の上だけで整える: 重なった区切り、`.`、`..` (直前の部分と打ち消す)、末尾の区切り *)
let normal_parts p =
  let abs = absolute p in
  let st =
    List.fold_left
      (fun st x ->
        match x with
        | "." -> st
        | ".." -> (match st with y :: r when y <> ".." -> r | _ -> if abs then st else ".." :: st)
        | x -> x :: st)
      [] (parts p)
  in
  (abs, List.rev st)

let normalize p = match normal_parts p with true, ps -> build true ps | false, [] -> "." | false, ps -> build false ps

let relative_to base p =
  let ab, bs = normal_parts base and ap, ps = normal_parts p in
  if ab <> ap then None
  else
    let rec strip a b = match (a, b) with [], rest -> Some rest | x :: a, y :: b when x = y -> strip a b | _ -> None in
    match strip bs ps with Some [] -> Some "." | Some rest -> Some (String.concat "/" rest) | None -> None

let under base p = relative_to base p <> None

(* ---- io.glob (仕様「Io と入出力」) ----
   `*` は区切りを含まない任意の文字の並び、区切りに挟まれた `**` と先頭の `**` は 0 個以上のフォルダの並び、
   末尾の `**` は 0 個以上の部分の並び (ファイルも含む。N64) に合う。
   `*` と `**` は `.` で始まる名前に合わない。パターンの部分が `.` で始まる場合だけ合う (N63)。
   ファイルシステムを読む関数を受け取る (list_dir: 名前の一覧、is_dir: フォルダか、is_link: シンボリックリンクか) *)

(* 1 つの部分の中の `*` の合わせ方 *)
let seg_match pat s =
  (String.length s = 0 || s.[0] <> '.' || (String.length pat > 0 && pat.[0] = '.'))
  &&
  let n = String.length pat and m = String.length s in
  let rec go i j =
    if i = n then j = m
    else if pat.[i] = '*' then go (i + 1) j || (j < m && go i (j + 1))
    else j < m && pat.[i] = s.[j] && go (i + 1) (j + 1)
  in
  go 0 0

let has_star s = String.contains s '*'

(* 結果はパターンと同じ形のパス (相対パスのパターンなら相対パス) を、コードポイントの辞書順 (UTF-8 のバイト順) に並べたもの。
   名前が UTF-8 として正しくない項目は含めない。固定の部分 (`*` を含まない先頭の部分) のフォルダが読めなければ Error *)
let glob ~list_dir ~is_dir ~is_link ~exists pattern =
  let abs = absolute pattern in
  let rec fixed acc = function s :: r when not (has_star s) -> fixed (s :: acc) r | rest -> (List.rev acc, rest) in
  let fixed_segs, rest = fixed [] (parts pattern) in
  let base = build abs fixed_segs in
  let fs dir = if dir = "" then "." else dir in
  if rest = [] then Ok (if base <> "" && exists base then [ base ] else [])
  else
    match list_dir (fs base) with
    | Error e -> Error (fs base, e)
    | Ok _ ->
        let results = Hashtbl.create 16 in
        let names dir = match list_dir (fs dir) with Ok l -> List.filter String.is_valid_utf_8 l | Error _ -> [] in
        (* dir の中で segs に合うものを足す (dir は結果の形のパス。読めないフォルダは飛ばす) *)
        let rec walk dir segs =
          match segs with
          | [] -> if dir <> "" then Hashtbl.replace results dir ()
          | [ "**" ] ->
              (* 末尾の **: dir 自身と、その下のすべてのファイルとフォルダ (. で始まる名前を除く) *)
              if dir <> "" then Hashtbl.replace results dir ();
              List.iter
                (fun n ->
                  if n.[0] <> '.' then
                    let p = join dir n in
                    if is_dir p && not (is_link p) then walk p segs else Hashtbl.replace results p ())
                (names dir)
          | "**" :: r ->
              walk dir r;
              (* シンボリックリンクのフォルダには入らない (循環を避けるため) *)
              List.iter (fun n -> let p = join dir n in if n.[0] <> '.' && is_dir p && not (is_link p) then walk p segs) (names dir)
          | s :: r when has_star s ->
              List.iter
                (fun n -> if seg_match s n then let p = join dir n in if r = [] then walk p [] else if is_dir p then walk p r)
                (names dir)
          | s :: r -> let p = join dir s in if r = [] then (if exists p then walk p []) else if is_dir p then walk p r
        in
        walk base rest;
        Ok (List.sort compare (Hashtbl.fold (fun k () acc -> k :: acc) results []))
