(* embed a file's content as an OCaml string: ocaml tools/embed.ml FILE > out.ml *)
let () = Printf.printf "let data = %S\n" (In_channel.with_open_bin Sys.argv.(1) In_channel.input_all)
