(* 標準実装 Rana のコマンドライン: rana [run|check|test] FILE  /  rana [run|check|test] -e 'EXPR' *)
open Ranuncula

let usage = "使い方: rana [run|check|test] FILE | rana [run|check|test] -e EXPR"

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
  let name, text =
    match args with
    | [ "-e"; e ] -> ("<-e>", e)
    | [ f ] when f <> "-h" && f <> "--help" -> (f, In_channel.with_open_bin f In_channel.input_all)
    | _ -> prerr_endline usage; exit 2
  in
  let show_warnings () = List.iter prerr_endline !Driver.warnings in
  match Driver.run_source ~mode name text with
  | out ->
      show_warnings ();
      print_endline out;
      if mode = Driver.Test && !Driver.test_failed then exit 1
  | exception Errors.Error (k, msg, pos) ->
      show_warnings ();
      prerr_endline (Errors.render k msg pos);
      exit 1
