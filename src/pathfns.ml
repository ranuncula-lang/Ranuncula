(* Bodies of path.* (reference "Paths", D51). Pure functions that treat paths as strings; they do not look at the file system.
   The separator is `/`; a path starting with `/` is absolute. Parts are the non-empty strings between separators.
   `.` parts are treated as absent; `..` is kept, not cancelled (N61) *)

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

(* build a path from a list of parts *)
let build abs ps = (if abs then "/" else "") ^ String.concat "/" ps

let parent p =
  match parts p with
  | [] -> None
  | [ _ ] -> if absolute p then Some "/" else None
  | ps -> Some (build (absolute p) (init ps))

let name p = match parts p with [] -> None | ps -> (match last ps with ".." -> None | n -> Some n)

(* the part after the last `.` of the name. None if `.` is only at the start of the name or at its end *)
let ext_of n = match String.rindex_opt n '.' with Some k when k > 0 && k < String.length n - 1 -> Some (String.sub n (k + 1) (String.length n - k - 1)) | _ -> None
let extension p = Option.bind (name p) ext_of
let stem_of n = match ext_of n with Some e -> String.sub n 0 (String.length n - String.length e - 1) | None -> n
let stem p = Option.map stem_of (name p)

let with_name n p = match name p with None -> p | Some _ -> (match parent p with Some q -> join q n | None -> n)
let with_stem s p = match name p with None -> p | Some n -> with_name (match ext_of n with Some e -> s ^ "." ^ e | None -> s) p
(* if e starts with `.`, remove one leading `.` before use (N62) *)
let with_extension e p =
  let e = if String.length e > 0 && e.[0] = '.' then String.sub e 1 (String.length e - 1) else e in
  match name p with None -> p | Some n -> with_name (if e = "" then stem_of n else stem_of n ^ "." ^ e) p

(* normalize on the string only: repeated separators, `.`, `..` (cancels the preceding part), trailing separator *)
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

(* ---- io.glob (reference "Io and input/output") ----
   `*` matches any sequence of characters without a separator; `**` between separators or at the start matches zero or more folders;
   a trailing `**` matches zero or more parts (files included; N64).
   `*` and `**` do not match names starting with `.`. Such names match only when the pattern part starts with `.` (N63).
   Takes functions that read the file system (list_dir: list of names, is_dir: is a folder, is_link: is a symbolic link) *)

(* matching `*` within one part *)
let seg_match pat s =
  (String.length s = 0 || s.[0] <> '.' || (String.length pat > 0 && pat.[0] = '.'))
  &&
  (* C3: the usual greedy match that returns to the last `*` only, O(length of pat * length of s) at worst *)
  let n = String.length pat and m = String.length s in
  let i = ref 0 and j = ref 0 and star = ref (-1) and mark = ref 0 and result = ref None in
  while !result = None do
    if !j < m && !i < n && pat.[!i] <> '*' && pat.[!i] = s.[!j] then (incr i; incr j)
    else if !i < n && pat.[!i] = '*' then (star := !i; mark := !j; incr i)
    else if !j < m && !star >= 0 then (i := !star + 1; incr mark; j := !mark)
    else if !j < m then result := Some false
    else (
      while !i < n && pat.[!i] = '*' do incr i done;
      result := Some (!i = n))
  done;
  !result = Some true

let has_star s = String.contains s '*'

(* The result is paths of the same form as the pattern (relative if the pattern is relative), sorted by code point (UTF-8 byte order).
   Entries whose names are not valid UTF-8 are left out. Error if the folder of the fixed part (leading parts without `*`) cannot be read *)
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
        (* add what matches segs inside dir (dir is a path in result form; unreadable folders are skipped) *)
        (* C3: a folder is visited once for each rest of the pattern (several `**` reach it in many ways) *)
        let seen = Hashtbl.create 64 in
        let rec walk dir segs =
          if not (Hashtbl.mem seen (dir, List.length segs)) then begin
          Hashtbl.replace seen (dir, List.length segs) ();
          match segs with
          | [] -> if dir <> "" then Hashtbl.replace results dir ()
          | [ "**" ] ->
              (* trailing **: dir itself and every file and folder below it (except names starting with .) *)
              if dir <> "" then Hashtbl.replace results dir ();
              List.iter
                (fun n ->
                  if n.[0] <> '.' then
                    let p = join dir n in
                    if is_dir p && not (is_link p) then walk p segs else Hashtbl.replace results p ())
                (names dir)
          | "**" :: r ->
              walk dir r;
              (* do not enter symbolic links to folders (to avoid cycles) *)
              List.iter (fun n -> let p = join dir n in if n.[0] <> '.' && is_dir p && not (is_link p) then walk p segs) (names dir)
          | s :: r when has_star s ->
              List.iter
                (fun n -> if seg_match s n then let p = join dir n in if r = [] then walk p [] else if is_dir p then walk p r)
                (names dir)
          | s :: r -> let p = join dir s in if r = [] then (if exists p then walk p []) else if is_dir p then walk p r
          end
        in
        walk base rest;
        Ok (List.sort compare (Hashtbl.fold (fun k () acc -> k :: acc) results []))
