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

(* 標準エラー出力に want_err を含むことも確かめる *)
let check_err name cmd want_code want_out want_err =
  incr total;
  let errf = Filename.temp_file "rana_cli" ".err" in
  let outf = Filename.temp_file "rana_cli" ".out" in
  let code = Sys.command (Printf.sprintf "%s > %s 2>%s" cmd (Filename.quote outf) (Filename.quote errf)) in
  let out = String.trim (read outf) in
  Sys.remove outf;
  let err = read errf in
  Sys.remove errf;
  let has s sub = let n = String.length sub in let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in go 0 in
  let ok = code = want_code && out = want_out && has err want_err in
  if not ok then incr fails;
  Printf.printf "%s %s (終了コード %d、出力 %s、標準エラー %s)\n" (if ok then "ok  " else "FAIL") name code out (String.trim err)

let src s = Filename.quote s
let r args = Printf.sprintf "%s %s" (Filename.quote rana) args

let () =
  (* 終了コード: 正常 0、検査の段階のエラー 2、実行時の失敗 3、io.exit n は n (0〜255 の外は 1) *)
  check "正常に終わる" (r ("-e " ^ src "#ns(main main : 1)")) 0 (Some "1");
  check "構文エラーは 2" (r ("-e " ^ src "#ns(main main : (1)")) 2 None;
  check "型エラーは 2" (r ("-e " ^ src "#ns(main main : + 1 \"a\")")) 2 None;
  check "#case の漏れは 2" (r ("-e " ^ src "#ns(main main : #case(some 1 (none , 0)))")) 2 None;
  check "実行時の失敗 (自分自身の結果が要る値) は 3" (r ("-e " ^ src "#ns(main x : + x 1 , main : x)")) 3 None;
  check "B-1: 辞書の引数を持つ束縛の自己参照は 3" (r ("-e " ^ src "e : - e e , main : io.println (show (num.add e 1))")) 3 None;
  check "メモリが足りないのは 3" (r ("--max-memory 64M -e " ^ src "#ns(main main : list.length (list.reverse (list.range 1 100000000)))")) 3 None;
  check "io.exit 5 は 5" (r ("-e " ^ src "#ns(main main : io.exit 5)")) 5 None;
  (* 0.27 で決定 (N81): コマンドラインに書いたソース (-e) と REPL の入力も、単独のソースのモード *)
  check "N81: -e の束縛の並び" (r ("-e " ^ src "x : 20 , main : + x 1")) 0 (Some "21");
  check "N81: -e で束縛の並びと #ns を混ぜるのはエラー" (r ("-e " ^ src "x : 1 , #ns(a y : 2)")) 2 None;
  check "N81: REPL の束縛の並び" (Printf.sprintf "printf '%%s\\n' 'x : 20 , y : 1' '+ x y' | %s repl 2>&1 | tail -n +2" (Filename.quote rana)) 0
    (Some "rana> ;; x y\nrana> 21\nrana>");
  check "io.exit 300 は 1" (r ("-e " ^ src "#ns(main main : io.exit 300)")) 1 None;
  (* rana test の終了コード (D57): すべて成功 (テストがない場合を含む) 0、失敗 1、検査のエラー 2、評価の途中の実行時の失敗 3 *)
  check "test: すべて成功は 0" (r ("test -e " ^ src "#ns(main t : test.eq \"a\" 1 1 , main : 0)")) 0 None;
  check "test: テストがないのは 0" (r ("test -e " ^ src "#ns(main main : 0)")) 0 None;
  check "test: 失敗したテストがあれば 1" (r ("test -e " ^ src "#ns(main t : test.eq \"b\" 1 2 , u : test.eq \"a\" 1 1 , main : 0)")) 1 None;
  check "test: 検査のエラーは 2" (r ("test -e " ^ src "#ns(main t : test.eq \"c\" 1 \"a\" , main : 0)")) 2 None;
  check "test: 評価の途中の実行時の失敗は 3" (r ("test -e " ^ src "#ns(main x : + x 1 , t : test.eq \"d\" x 1 , main : 0)")) 3 None;
  check "test: 失敗と実行時の失敗の両方は 3" (r ("test -e " ^ src "#ns(main x : + x 1 , a : test.eq \"b\" 1 2 , t : test.eq \"d\" x 1 , main : 0)")) 3 None;
  (* N56: 指定したファイルだけを読む。その中の #project は無視して警告する (同じフォルダの他の .rncl も読まない) *)
  check_err "N56: ファイルを指定すると #project は無視して警告" (r "run cli/n56/main.rncl") 0 "1"
    "[W0012]";
  (* N67: 起動したフォルダの名前が UTF-8 として正しくなければ、io.current-dir は正しくないバイトを U+FFFD にする *)
  let bad = Filename.concat tmp (Printf.sprintf "rana_cli_x\xff_%d" (Unix.getpid ())) in
  (try Unix.mkdir bad 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  check "N67: io.current-dir の正しくないバイトは U+FFFD" (Printf.sprintf "cd %s && %s -e %s | sed 's|.*/||'" (Filename.quote bad) (Filename.quote rana)
    (src "#ns(main main : #io((io.current-dir) (\\ _ , io.println %1)))")) 0
    (Some (Printf.sprintf "rana_cli_x\xef\xbf\xbd_%d" (Unix.getpid ())));
  Unix.rmdir bad;
  (* N68 (0.23 で決定): 失敗したテストと実行時の失敗の両方があれば 3 (上の「両方は 3」の試験)。残りのテストも評価して報告する *)
  check "N68: 実行時の失敗の後のテストも評価する" (r ("test -e " ^ src "#ns(main x : + x 1 , t : test.eq \"d\" x 1 , u : test.eq \"a\" 1 1 , main : 0) ") ^ " | grep -c '^ok   main.u'") 0 (Some "1");
  (* rana fmt (道具): --check は整形が要れば 1、要らなければ 0、構文エラーは 2。標準入力から標準出力へ *)
  check "fmt: 整形済みなら --check は 0" (r "fmt --check fmt/basic.expected") 0 None;
  check "fmt: 整形が要れば --check は 1" (r "fmt --check fmt/basic.rncl") 1 (Some "fmt/basic.rncl");
  check "fmt: 構文エラーは 2" ("echo '#ns(main main : (1)' | " ^ r "fmt") 2 None;
  check "fmt: 標準入力を整形する" ("echo '#ns(main main : #list(1 2))' | " ^ r "fmt") 0 (Some "#ns(main main : #list(1\n                      2))");
  check "fmt: --no-break" ("echo '#ns(main main : #list(1 2))' | " ^ r "fmt --no-break") 0 (Some "#ns(main main : #list(1 2))");
  (* 0.27 (D65): 文面の言語。標準は英語、RANA_LANG=ja か --lang ja で日本語 (--lang が優先)。番号は言語によらない *)
  let bad = src "main : nothing" in
  check_err "D65: 標準は英語" (r ("-e " ^ bad)) 2 "" "type error [E0447]: the name `nothing` is not defined";
  check_err "D65: RANA_LANG=ja" ("RANA_LANG=ja " ^ r ("-e " ^ bad)) 2 "" "型エラー [E0447]: 名前 `nothing` は定義されていません";
  check_err "D65: --lang ja" (r ("--lang ja -e " ^ bad)) 2 "" "型エラー [E0447]";
  check_err "D65: --lang が RANA_LANG より優先" ("RANA_LANG=ja " ^ r ("--lang en -e " ^ bad)) 2 "" "type error [E0447]";
  check_err "D65: run の後ろの --lang" (r ("run --lang ja -e " ^ bad)) 2 "" "型エラー [E0447]";
  check_err "D65: 実行時の失敗" (r ("--lang ja -e " ^ src "x : + x 1 , main : x")) 3 "" "実行時エラー [R0004]";
  check_err "D65: --lang の値の誤り" (r "--lang fr -e 1") 2 "" "error [E0805]: the value of --lang must be en or ja: fr";
  check_err "D65: 知らない指定" (r "--lang ja --nope") 2 "" "エラー [E0801]: 知らない指定です: --nope";
  check_err "D65: fmt の --lang" ("echo '#ns(main main : (1)' | " ^ r "fmt --lang ja") 2 "" "構文エラー [E0";
  check "D65: repl の --lang" (Printf.sprintf "printf '%%s\n' 'g 1' | %s repl --lang ja 2>&1 | tail -n +2" (Filename.quote rana)) 0
    (Some "rana> <repl>:3:1: 型エラー [E0447]: 名前 `g` は定義されていません\n  g 1\n  ^\nrana>");
  check "D65: test の失敗の理由" (r ("test --lang ja -e " ^ src "t : test.eq \"a\" 1 2 , main : 0")) 1 (Some "FAIL main.t: a: 実際 1, 期待 2\n;; 1 個中 0 個成功");
  (* rana repl (道具): 定義を覚えて後で使う、複数の行の入力、:type、Io の実行 *)
  (* 0.23 (D61、D64、D62): REPL で分数、f の Float、#bytes、debug.trace *)
  check "repl: Num と Bytes" (Printf.sprintf "printf '%%s\\n' '/ 1 3' '0.5f' '#bytes(1 2)' ':type #bytes()' 'debug.trace \"t\" 1' | %s repl 2>&1 | tail -n +2" (Filename.quote rana)) 0
    (Some "rana> 1/3\nrana> 0.5f\nrana> #bytes(1 2)\nrana> Bytes\nrana> t\n1\nrana>");
  check "repl" (Printf.sprintf "printf '%%s\\n' 'f : \\ Num ,' '  + %%1 1' 'f 41' ':type f' '#list(1 (f 2)' ' 3)' 'io.println \"hi\"' 'f : \\ Num , * %%1 10' 'f 4' 'g 1' 'io.exit 3' | %s repl 2>&1 | tail -n +2" (Filename.quote rana)) 0
    (Some "rana> ....> ;; f\nrana> 42\nrana> -> Num Num\nrana> ....> #list(1 3 3)\nrana> hi\nrana> ;; f\nrana> 40\nrana> <repl>:4:1: type error [E0447]: the name `g` is not defined\n  g 1\n  ^\nrana> [exit 3]\nrana>");
  (* rana doc (道具): ;;; の説明と名前と型を Markdown で出す。プレリュードも *)
  check "doc (--lang ja)" (r "doc --lang ja cli/doc/geo.rncl") 0 (Some (String.trim (read "cli/doc/geo.md")));
  check "doc --prelude" (r "doc --prelude | grep -c '^### '") 0 None;
  check "doc --prelude の型" (r "doc --prelude | grep -A3 '^### `result.then`' | tail -1") 0
    (Some "result.then : -> (Result a e) (-> a (Result b e)) (Result b e)");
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
