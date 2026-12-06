(* 診断と実行時の失敗の文面 (0.27、D65。0.27.1 で英語だけにした)。
   文面には番号 (E: 検査のエラー、W: 警告、R: 実行時の失敗) を付ける。番号と文面の一覧は src/msg/messages.tsv で、
   tools/gen_messages.py がソースの Msg.p "番号" "文面" と表が一致するかを確かめ、docs/errors.md を作る *)

(* 番号付きの文面 *)
type t = { code : string; text : string }

(* 番号 code の文面。fmt は Printf の書式 *)
let p code fmt = Printf.ksprintf (fun text -> { code; text }) fmt
