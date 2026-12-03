(* 標準実装 Rana のコマンドライン

     rana [run|check|test]             カレントディレクトリの .rncl をすべて読み込む
     rana [run|check|test] FILE...     指定したファイルだけを読み込む
     rana [run|check|test] -e SOURCE   ソースを直接与える *)
open Ranuncula

let usage = "使い方: rana [run|check|test] [FILE... | -e SOURCE]"

let () =
  Driver.ensure_big_stack ();
  let args = List.tl (Array.to_list Sys.argv) in
  let mode, args =
    match args with
    | "run" :: r -> (Driver.Run, r)
    | "check" :: r -> (Driver.Check, r)
    | "test" :: r -> (Driver.Test, r)
    | r -> (Driver.Run, r)
  in
  if List.exists (fun a -> a = "-h" || a = "--help") args then (print_endline usage; exit 0);
  let sources =
    match args with
    | [ "-e"; e ] -> [ ("<-e>", e) ]
    | [] -> Driver.current_dir_sources ()
    | files -> List.map (fun f -> (f, In_channel.with_open_bin f In_channel.input_all)) files
  in
  if sources = [] then (prerr_endline "読み込む .rncl ファイルがありません"; prerr_endline usage; exit 2);
  let show_warnings () = List.iter prerr_endline !Driver.warnings in
  match Driver.run_sources ~mode sources with
  | out ->
      show_warnings ();
      print_endline out;
      if mode = Driver.Test && !Driver.test_failed then exit 1
  | exception Errors.Error (k, msg, pos) ->
      show_warnings ();
      prerr_endline (Errors.render k msg pos);
      exit 1
