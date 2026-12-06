(* 診断と実行時の失敗の文面 (0.27、D65)。
   文面には番号 (E: 検査のエラー、W: 警告、R: 実行時の失敗) を付け、英語 (標準) と日本語を選べる。
   日本語の文面は、使う場所に Printf の書式として書く (型の検査のため)。英語の文面は src/msg/messages.tsv から
   tools/gen_messages.py が作る src/msg/msg_table.ml にあり、実行時に Scanf.format_from_string で同じ型の書式にする *)

type lang = En | Ja

let lang = ref En

(* "en" か "ja" (大文字と小文字は区別しない)。それ以外なら false *)
let set_lang s =
  match String.lowercase_ascii (String.trim s) with
  | "en" -> lang := En; true
  | "ja" -> lang := Ja; true
  | _ -> false

let lang_code () = match !lang with En -> "en" | Ja -> "ja"

(* 番号付きの文面 *)
type t = { code : string; text : string }

let by_code = lazy (let h = Hashtbl.create 512 in Array.iter (fun (c, e) -> Hashtbl.replace h c e) Msg_table.coded; h)
let by_ja = lazy (let h = Hashtbl.create 128 in Array.iter (fun (j, e) -> Hashtbl.replace h j e) Msg_table.parts; h)

let tr tbl key (fmt : ('a, 'b, 'c, 'd, 'e, 'f) format6) : ('a, 'b, 'c, 'd, 'e, 'f) format6 =
  match !lang with
  | Ja -> fmt
  | En -> (
      match Hashtbl.find_opt (Lazy.force tbl) key with
      | Some e -> (try Scanf.format_from_string e fmt with Scanf.Scan_failure _ | Failure _ -> fmt)
      | None -> fmt)

(* 番号 code の文面。fmt は日本語の書式 *)
let p code fmt = Printf.ksprintf (fun text -> { code; text }) (tr by_code code fmt)

(* 番号のない部分の文面 (説明の補足、表示の語など) *)
let sprintf fmt = Printf.sprintf (tr by_ja (string_of_format fmt) fmt)
let s str = match !lang with Ja -> str | En -> (match Hashtbl.find_opt (Lazy.force by_ja) str with Some e -> e | None -> str)
let fmt f = tr by_ja (string_of_format f) f
