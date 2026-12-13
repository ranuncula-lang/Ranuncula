(* Texts of diagnostics and runtime failures (0.27, D65; English only since 0.27.1).
   Each text has a code (E: check error, W: warning, R: runtime failure). The list of codes and texts is src/msg/messages.tsv;
   tools/gen_messages.py checks that the Msg.p "code" "text" calls in the source match the table and generates docs/errors.md *)

(* a text with its code *)
type t = { code : string; text : string }

(* the text of code. fmt is a Printf format *)
let p code fmt = Printf.ksprintf (fun text -> { code; text }) fmt

(* the note of a related position of the diagnostic code (N116). Notes have no code of their own: messages.tsv lists them
   as `code.note` next to their diagnostic *)
let note (_code : string) fmt = Printf.sprintf fmt
