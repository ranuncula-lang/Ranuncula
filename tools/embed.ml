(* ファイルの中身を OCaml の文字列として埋め込む: ocaml tools/embed.ml FILE > out.ml *)
let () = Printf.printf "let data = %S\n" (In_channel.with_open_bin Sys.argv.(1) In_channel.input_all)
