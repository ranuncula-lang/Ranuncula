(* errors and source positions *)

type source = { name : string; text : string; line_starts : int array }

let make_source name text =
  let starts = ref [ 0 ] in
  String.iteri (fun i c -> if c = '\n' then starts := (i + 1) :: !starts) text;
  { name; text; line_starts = Array.of_list (List.rev !starts) }

type pos = { src : source; off : int }

type kind = Syntax | Type_err | Runtime | Warning

(* messages carry a code (Msg.t; 0.27, D65) *)
exception Error of kind * Msg.t * pos option

(* positions related to the error being raised, each with a note (N113). Shown after the error by render, as
   relatedInformation by the LSP server and as related by the browser version. Driver.run_sources clears it *)
let related : (pos * string) list ref = ref []

let syntax_err pos (msg : Msg.t) = raise (Error (Syntax, msg, Some pos))
let type_err pos (msg : Msg.t) = raise (Error (Type_err, msg, Some pos))
let runtime_err (msg : Msg.t) = raise (Error (Runtime, msg, None))

(* implementation bugs (things that should not happen). The description is English only *)
let internal detail = runtime_err (Msg.p "R0999" "internal error: %s" detail)
let internal_at pos detail = raise (Error (Type_err, Msg.p "E0999" "internal error (checking): %s" detail, Some pos))

let kind_text = function
  | Syntax -> ("syntax error")
  | Type_err -> ("type error")
  | Runtime -> ("runtime error")
  | Warning -> ("warning")

(* line number (1-based) and the byte offset of the start of that line *)
let line_of src off =
  let a = src.line_starts in
  let lo = ref 0 and hi = ref (Array.length a - 1) in
  while !lo < !hi do
    let mid = (!lo + !hi + 1) / 2 in
    if a.(mid) <= off then lo := mid else hi := mid - 1
  done;
  (!lo + 1, a.(!lo))

(* columns are counted in UTF-8 code points *)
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

(* Replace invalid UTF-8 with U+FFFD. The unit of replacement is String.get_utf_8_uchar's
   "maximal subpart of an ill-formed sequence" (the practice recommended by Unicode) *)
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

(* text from the user (source lines, names, string values, explanations) made safe for a terminal (S5): control characters
   (C0 except tab, DEL and C1) are written as in inspect (`\n`, `\u{1B}`). Invalid UTF-8 becomes U+FFFD *)
let safe ?(keep_tab = true) s =
  let s = utf8_lossy s in
  let needs = ref false in
  String.iteri
    (fun i c ->
      let k = Char.code c in
      if (k < 0x20 && not (keep_tab && c = '\t')) || k = 0x7F || (k = 0xC2 && i + 1 < String.length s && Char.code s.[i + 1] < 0xA0) then needs := true)
    s;
  if not !needs then s
  else begin
    let b = Buffer.create (String.length s + 8) in
    let n = String.length s in
    let rec go i =
      if i < n then begin
        let c = s.[i] in
        let k = Char.code c in
        if c = '\t' && keep_tab then (Buffer.add_char b c; go (i + 1))
        else if c = '\n' then (Buffer.add_string b "\\n"; go (i + 1))
        else if c = '\t' then (Buffer.add_string b "\\t"; go (i + 1))
        else if k < 0x20 || k = 0x7F then (Buffer.add_string b (Printf.sprintf "\\u{%X}" k); go (i + 1))
        else if k = 0xC2 && i + 1 < n && Char.code s.[i + 1] < 0xA0 then (Buffer.add_string b (Printf.sprintf "\\u{%X}" (Char.code s.[i + 1])); go (i + 2))
        else (Buffer.add_char b c; go (i + 1))
      end
    in
    go 0;
    Buffer.contents b
  end

(* a source line for a diagnostic, and the spaces before the caret under column col (tabs are kept, so the caret lines up) *)
let quoted_line src ln col =
  let line = line_text src ln in
  let n = String.length line in
  (* the byte offset of column col (columns count code points) *)
  let rec skip i = if i < n && Char.code line.[i] land 0xC0 = 0x80 then skip (i + 1) else i in
  let rec byte_at i c = if c <= 1 || i >= n then i else byte_at (skip (i + 1)) (c - 1) in
  let k = byte_at 0 col in
  let pre = safe (String.sub line 0 k) in
  let pad = Buffer.create (String.length pre) in
  String.iter (fun c -> if c = '\t' then Buffer.add_char pad '\t' else if Char.code c land 0xC0 <> 0x80 then Buffer.add_char pad ' ') pre;
  (safe line, Buffer.contents pad)

(* kind and code: the form "type error [E0402]" *)
let head kind (m : Msg.t) = Printf.sprintf "%s [%s]" (kind_text kind) m.code

let render kind (m : Msg.t) pos =
  let text = safe ~keep_tab:false m.text in
  match pos with
  | None -> Printf.sprintf "%s: %s" (head kind m) text
  | Some p ->
      let ln, col = linecol p in
      let line, pad = quoted_line p.src ln col in
      Printf.sprintf "%s:%d:%d: %s: %s\n  %s\n  %s^" (safe p.src.name) ln col (head kind m) text line pad
      ^
      if kind = Warning then ""
      else
        String.concat ""
          (List.map
             (fun (q, note) ->
               let ln, col = linecol q in
               let line, pad = quoted_line q.src ln col in
               Printf.sprintf "\n%s:%d:%d: note: %s\n  %s\n  %s^" (safe q.src.name) ln col (safe ~keep_tab:false note) line pad)
             !related)
