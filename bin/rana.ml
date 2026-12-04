(* 標準実装 Rana のコマンドライン

     rana [run|check|test] [--max-memory SIZE] [FILE... | -e SOURCE] [-- ARG...]

   FILE を指定しなければ、カレントディレクトリをプロジェクトのフォルダとして読み込む
   (仕様「読み込むソース」)。-- の後ろは、プログラムが io.args で受け取る引数。
   SIZE は 512M や 2G の形 (0 は上限なし)。環境変数 RANA_MAX_MEMORY でも指定できる。 *)
open Ranuncula

let usage = "使い方: rana [run|check|test] [--max-memory SIZE] [FILE... | -e SOURCE] [-- ARG...]"

let () =
  Driver.setup_memory ();
  let args = List.tl (Array.to_list Sys.argv) in
  let mode, args =
    match args with
    | "run" :: r -> (Driver.Run, r)
    | "check" :: r -> (Driver.Check, r)
    | "test" :: r -> (Driver.Test, r)
    | r -> (Driver.Run, r)
  in
  let rec split acc = function "--" :: r -> (List.rev acc, r) | x :: r -> split (x :: acc) r | [] -> (List.rev acc, []) in
  let args, prog_args = split [] args in
  Prims.program_args := prog_args;
  if List.exists (fun a -> a = "-h" || a = "--help") args then (print_endline usage; exit 0);
  let rec opts = function
    | "--max-memory" :: v :: r -> (
        match Driver.parse_size v with
        | Some n -> Runtime.max_memory := n; opts r
        | None -> prerr_endline ("--max-memory の値が正しくありません: " ^ v); exit 2)
    | r -> r
  in
  let args = opts args in
  let show_warnings () = List.iter prerr_endline !Driver.warnings in
  let fail k msg pos = show_warnings (); prerr_endline (Errors.render k msg pos); exit 1 in
  match
    let sources =
      match args with
      | [ "-e"; e ] -> [ ("<-e>", e) ]
      | [] -> Driver.current_dir_sources ()
      | files -> List.map (fun f -> (f, In_channel.with_open_bin f In_channel.input_all)) files
    in
    if sources = [] then (prerr_endline "読み込む .rncl ファイルがありません"; prerr_endline usage; exit 2);
    let project_files = match args with [] -> [ "proj.rncl"; "main.rncl" ] | _ -> List.filter (fun f -> List.mem (Filename.basename f) [ "proj.rncl"; "main.rncl" ]) (List.map fst sources) in
    Driver.run_sources ~mode ~project_files sources
  with
  | out ->
      show_warnings ();
      if not !Driver.io_ran then print_endline out;
      flush stdout;
      if mode = Driver.Test && !Driver.test_failed then exit 1
  | exception Prims.Exit_code c -> flush stdout; show_warnings (); exit c
  | exception Errors.Error (k, msg, pos) -> flush stdout; fail k msg pos
