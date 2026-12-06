(* 標準実装 Rana のコマンドライン

     rana [run|check|test] [--max-memory SIZE] [FILE [ARG...] | -e SOURCE [ARG...] | -- ARG...]

   FILE を指定すれば、そのファイルだけを読み (中の #project は無視して警告する。N56)、そのファイルがあるフォルダをプロジェクトのフォルダとする。
   指定しなければ、起動したフォルダをプロジェクトのフォルダとして読み込む (仕様「読み込むソース」)。
   FILE (または -e SOURCE、--) より後ろは、すべてプログラムが io.args で受け取る引数。
   SIZE は 512M や 2G の形 (0 は上限なし)。環境変数 RANA_MAX_MEMORY でも指定できる *)
open Ranuncula

let usage () =
  "usage: "
  ^ "rana [run|check|test] [--max-memory SIZE] [FILE [ARG...] | -e SOURCE [ARG...] | -- ARG...]\n\
    \       rana fmt [--check] [--no-break] [FILE...]\n\
    \       rana repl\n\
    \       rana doc [--prelude] [--with-private] [FILE...]\n\
    \       rana lsp"

(* 終了コード (仕様「Io と入出力」、D49): 検査の段階のエラーは 2、実行時の失敗は 3 *)
let exit_code_of = function Errors.Runtime -> 3 | _ -> 2

let () =
  Driver.setup_memory ();
  let args = List.tl (Array.to_list Sys.argv) in
  (* 道具のコマンド (仕様の外): fmt、repl、doc、lsp *)
  (match args with
  | "fmt" :: r -> Tools.fmt r
  | "repl" :: r -> Tools.repl r
  | "doc" :: r -> Tools.doc r
  | "lsp" :: r -> Lsp.main r
  | _ -> ());
  let mode, args =
    match args with
    | "run" :: r -> (Driver.Run, r)
    | "check" :: r -> (Driver.Check, r)
    | "test" :: r -> (Driver.Test, r)
    | r -> (Driver.Run, r)
  in
  (* rana 自身への指定 (FILE と -e の前に書く) *)
  let rec opts = function
    | ("-h" | "--help") :: _ -> print_endline (usage ()); exit 0
    | "--max-memory" :: v :: r -> (
        match Driver.parse_size v with
        | Some n -> Runtime.max_memory := n; opts r
        | None -> Tools.cli_error (Msg.p "E0802" "invalid value for --max-memory: %s" v))
    | r -> r
  in
  (* 起動の対象: FILE、-e SOURCE、どちらもなければ起動したフォルダ。その後ろは、すべてプログラムへの引数 *)
  let target, prog_args =
    match opts args with
    | "-e" :: e :: r -> (`Source e, r)
    | "--" :: r -> (`Dir, r)
    | [] -> (`Dir, [])
    | f :: _ when String.length f > 0 && f.[0] = '-' && f <> "-" -> Tools.cli_error ~usage:(usage ()) (Msg.p "E0801" "unknown option: %s" f)
    | f :: r -> (`File f, r)
  in
  Prims.program_args := prog_args;
  let show_warnings () = List.iter prerr_endline !Driver.warnings in
  let fail k msg pos = show_warnings (); prerr_endline (Errors.render k msg pos); exit (exit_code_of k) in
  match
    let sources =
      match target with
      | `Source e -> [ ("<-e>", e) ]
      | `Dir -> Driver.current_dir_sources ()
      | `File f -> (
          (* プロジェクトのフォルダは、指定したファイルがあるフォルダ (#extern のパスの基準。仕様「読み込むソース」) *)
          Extern.base_dir := Filename.dirname f;
          match In_channel.with_open_bin f In_channel.input_all with
          | s -> [ (f, s) ]
          | exception Sys_error m -> Tools.cli_error (Msg.p "E0803" "cannot read the file: %s" m))
    in
    if sources = [] then Tools.cli_error ~usage:(usage ()) (Msg.p "E0804" "no .rncl files to load");
    match target with
    | `Dir -> Driver.run_sources ~mode sources
    (* ファイルを指定した場合は、そのファイルだけを読み、その中の #project は無視して警告する (N56) *)
    | `File _ -> Driver.run_sources ~mode ~project_files:[] ~ignored_msg:Driver.file_project_msg ~single:true sources
    | `Source _ -> Driver.run_sources ~mode ~project_files:[] ~ignored_msg:Driver.file_project_msg ~single:true sources
  with
  | out ->
      show_warnings ();
      if not !Driver.io_ran then print_endline out;
      flush stdout;
      (* D57: テストの評価の途中の実行時の失敗は 3、失敗したテストがあれば 1 *)
      if mode = Driver.Test && !Driver.test_runtime_failed then exit 3;
      if mode = Driver.Test && !Driver.test_failed then exit 1
  | exception Prims.Exit_code c -> flush stdout; show_warnings (); exit c
  | exception Errors.Error (k, msg, pos) -> flush stdout; fail k msg pos
  | exception (Stack_overflow | Out_of_memory) -> flush stdout; fail Errors.Runtime (Msg.p "R0001" "out of memory") None
