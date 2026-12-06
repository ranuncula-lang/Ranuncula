(* エラーとソース位置 *)

type source = { name : string; text : string; line_starts : int array }

let make_source name text =
  let starts = ref [ 0 ] in
  String.iteri (fun i c -> if c = '\n' then starts := (i + 1) :: !starts) text;
  { name; text; line_starts = Array.of_list (List.rev !starts) }

type pos = { src : source; off : int }

type kind = Syntax | Type_err | Runtime | Warning

(* 文面は番号付き (Msg.t。0.27、D65) *)
exception Error of kind * Msg.t * pos option

let syntax_err pos (msg : Msg.t) = raise (Error (Syntax, msg, Some pos))
let type_err pos (msg : Msg.t) = raise (Error (Type_err, msg, Some pos))
let runtime_err (msg : Msg.t) = raise (Error (Runtime, msg, None))

(* 処理系の誤り (起きないはずのこと)。説明は英語だけ *)
let internal detail = runtime_err (Msg.p "R0999" "internal error: %s" detail)
let internal_at pos detail = raise (Error (Type_err, Msg.p "E0999" "internal error (checking): %s" detail, Some pos))

let kind_text = function
  | Syntax -> ("syntax error")
  | Type_err -> ("type error")
  | Runtime -> ("runtime error")
  | Warning -> ("warning")

(* 行番号 (1 始まり) と、その行の先頭バイト位置 *)
let line_of src off =
  let a = src.line_starts in
  let lo = ref 0 and hi = ref (Array.length a - 1) in
  while !lo < !hi do
    let mid = (!lo + !hi + 1) / 2 in
    if a.(mid) <= off then lo := mid else hi := mid - 1
  done;
  (!lo + 1, a.(!lo))

(* 列は UTF-8 のコードポイント数で数える *)
let codepoints s from upto =
  let n = ref 0 in
  for i = from to upto - 1 do
    if Char.code s.[i] land 0xC0 <> 0x80 then incr n
  done;
  !n

let linecol p =
  let ln, start = line_of p.src p.off in
  (ln, codepoints p.src.text start p.off + 1)

let line_text src ln =
  let start = src.line_starts.(ln - 1) in
  let stop = match String.index_from_opt src.text start '\n' with Some j -> j | None -> String.length src.text in
  String.sub src.text start (stop - start)

(* UTF-8 として正しくない部分を U+FFFD に置き換える。置き換えの単位は、
   String.get_utf_8_uchar の「正しくない部分の最長の並び」(Unicode の推奨する方法) *)
let utf8_lossy s =
  if String.is_valid_utf_8 s then s
  else begin
    let b = Buffer.create (String.length s) in
    let rec go i =
      if i < String.length s then begin
        let d = String.get_utf_8_uchar s i in
        Buffer.add_utf_8_uchar b (Uchar.utf_decode_uchar d);
        go (i + Uchar.utf_decode_length d)
      end
    in
    go 0; Buffer.contents b
  end

(* 種類と番号: 「型エラー [E0402]」の形 *)
let head kind (m : Msg.t) = Printf.sprintf "%s [%s]" (kind_text kind) m.code

let render kind (m : Msg.t) pos =
  match pos with
  | None -> Printf.sprintf "%s: %s" (head kind m) m.text
  | Some p ->
      let ln, col = linecol p in
      Printf.sprintf "%s:%d:%d: %s: %s\n  %s\n  %s^" p.src.name ln col (head kind m) m.text
        (utf8_lossy (line_text p.src ln)) (String.make (col - 1) ' ')
