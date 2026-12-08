(* tool commands (outside the reference): rana fmt, rana repl, rana doc *)

let read_file f = In_channel.with_open_bin f In_channel.input_all

(* command-line errors: print "error [E0801]: ..." and exit with code 2 *)
let cli_error ?usage (m : Msg.t) =
  prerr_endline (Printf.sprintf "%s [%s]: %s" ("error") m.code m.text);
  Option.iter prerr_endline usage;
  exit 2

let fmt _ = cli_error (Msg.p "E0899" "not yet")
let repl _ = cli_error (Msg.p "E0899" "not yet")
let doc _ = cli_error (Msg.p "E0899" "not yet")
