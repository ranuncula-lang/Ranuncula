(* コマンドラインの試験 (D49 終了コード・プロジェクトのフォルダ・io.args、D50 #! の行)。
   dune は tests のフォルダで動かす。rana は ../bin/rana.exe *)
let rana = Filename.concat (Sys.getcwd ()) "../bin/rana.exe"
let fails = ref 0
let total = ref 0
let read f = In_channel.with_open_bin f In_channel.input_all
let tmp = Filename.get_temp_dir_name ()

(* cmd を sh で動かし、(終了コード, 標準出力) を返す *)
let sh cmd =
  let out = Filename.temp_file "rana_cli" ".out" in
  let code = Sys.command (Printf.sprintf "%s > %s 2>/dev/null" cmd (Filename.quote out)) in
  let s = read out in
  Sys.remove out;
  (code, String.trim s)

let check name cmd want_code want_out =
  incr total;
  let code, out = sh cmd in
  let ok = code = want_code && (want_out = None || Some out = want_out) in
  if not ok then incr fails;
  Printf.printf "%s %s (終了コード %d、出力 %s)\n" (if ok then "ok  " else "FAIL") name code out

let src s = Filename.quote s
let r args = Printf.sprintf "%s %s" (Filename.quote rana) args

let () =
  (* 終了コード: 正常 0、検査の段階のエラー 2、実行時の失敗 3、io.exit n は n (0〜255 の外は 1) *)
  check "正常に終わる" (r ("-e " ^ src "#ns(main main : 1)")) 0 (Some "1");
  check "構文エラーは 2" (r ("-e " ^ src "#ns(main main : (1)")) 2 None;
  check "型エラーは 2" (r ("-e " ^ src "#ns(main main : + 1 \"a\")")) 2 None;
  check "#case の漏れは 2" (r ("-e " ^ src "#ns(main main : #case(some 1 (none , 0)))")) 2 None;
  check "実行時の失敗 (自分自身の結果が要る値) は 3" (r ("-e " ^ src "#ns(main x : + x 1 , main : x)")) 3 None;
  check "メモリが足りないのは 3" (r ("--max-memory 64M -e " ^ src "#ns(main main : list.length (list.reverse (list.range 1 100000000)))")) 3 None;
  check "io.exit 5 は 5" (r ("-e " ^ src "#ns(main main : io.exit 5)")) 5 None;
  check "io.exit 300 は 1" (r ("-e " ^ src "#ns(main main : io.exit 300)")) 1 None;
  (* io.args: ファイルより後ろが、渡された順にプログラムへの引数になる。rana への指定とファイルの名前は含まない *)
  check "io.args はファイルより後ろ" (r "run --max-memory 1G cli/args.rncl a \"b c\" --x -- --max-memory") 0
    (Some "#list(\"a\" \"b c\" \"--x\" \"--\" \"--max-memory\")");
  check "io.args (引数なし)" (r "cli/args.rncl") 0 (Some "#list()");
  check "io.args (-e)" (r ("-e " ^ src "#ns(main main : #io(io.args (\\ _ , io.println (show %1))))" ^ " 1 2")) 0 (Some "#list(\"1\" \"2\")");
  (* プロジェクトのフォルダ: #extern のパスは、指定したファイルがあるフォルダが基準。io.read-file は起動したフォルダが基準 *)
  check "#extern はファイルのフォルダが基準、io.read-file は起動したフォルダが基準" (r "run cli/sub/ext.rncl") 0
    (Some "#list(\"a\" \"ok \\\"hello\\\"\")");
  check "別のフォルダから起動" ("cd cli && " ^ r "run sub/ext.rncl") 0 (Some "#list(\"a\" \"err (file-not-found \\\"cli/data.txt\\\")\")");
  (* #! の行: 実行できるファイルとして直接動かす (PATH に rana を置く) *)
  let bin = Filename.concat tmp (Printf.sprintf "rana_cli_bin_%d" (Unix.getpid ())) in
  (try Unix.mkdir bin 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  let link = Filename.concat bin "rana" in
  (try Sys.remove link with Sys_error _ -> ());
  Unix.symlink rana link;
  let script = Filename.concat bin "shebang.rncl" in
  Out_channel.with_open_bin script (fun oc -> output_string oc (read "cli/shebang.rncl"));
  Unix.chmod script 0o755;
  check "#! の行のあるファイルを直接実行する" (Printf.sprintf "PATH=%s:$PATH %s x y" (Filename.quote bin) (Filename.quote script)) 0
    (Some "shebang\n#list(\"x\" \"y\")");
  check "#! の行のあるファイルを rana run で実行する" (r "run cli/shebang.rncl") 0 (Some "shebang\n#list()");
  check "先頭以外の #! は構文エラー" (r ("-e " ^ src "\n#!x\n#ns(main main : 1)")) 2 None;
  Sys.remove script;
  Sys.remove link;
  Unix.rmdir bin;
  Printf.printf "%d/%d passed\n" (!total - !fails) !total;
  if !fails > 0 then exit 1
