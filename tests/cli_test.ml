(* Command-line tests (D49 exit codes, project folder, io.args; D50 #! lines).
   dune runs in the tests folder. rana is ../bin/rana.exe *)
let rana = Filename.concat (Sys.getcwd ()) "../bin/rana.exe"
let fails = ref 0
let total = ref 0
let read f = In_channel.with_open_bin f In_channel.input_all
let tmp = Filename.get_temp_dir_name ()

(* run cmd with sh and return (exit code, standard output) *)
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
  Printf.printf "%s %s (exit code %d, output %s)\n" (if ok then "ok  " else "FAIL") name code out

(* also check that standard error contains want_err *)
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
  Printf.printf "%s %s (exit code %d, output %s, stderr %s)\n" (if ok then "ok  " else "FAIL") name code out (String.trim err)

let src s = Filename.quote s
let r args = Printf.sprintf "%s %s" (Filename.quote rana) args

let () =
  (* exit codes: 0 for success, 2 for errors of the check stage, 3 for runtime failures, n for io.exit n (1 outside 0-255) *)
  check "--version" (r "--version") 0 (Some "rana 0.1.0 (Ranuncula 0.1 Beta)");
  check "normal exit" (r ("-e " ^ src "#ns(main main : 1)")) 0 (Some "1");
  check "syntax error is 2" (r ("-e " ^ src "#ns(main main : (1)")) 2 None;
  check "type error is 2" (r ("-e " ^ src "#ns(main main : + 1 \"a\")")) 2 None;
  check "missing #case arm is 2" (r ("-e " ^ src "#ns(main main : #case(some 1 (none , 0)))")) 2 None;
  check "runtime failure (value needing its own result) is 3" (r ("-e " ^ src "#ns(main x : + x 1 , main : x)")) 3 None;
  check "B-1: self-reference of a binding with dictionary arguments is 3" (r ("-e " ^ src "e : - e e , main : io.println (show (num.add e 1))")) 3 None;
  check "out of memory is 3" (r ("--max-memory 64M -e " ^ src "#ns(main main : list.length (list.reverse (list.range 1 100000000)))")) 3 None;
  check "io.exit 5 is 5" (r ("-e " ^ src "#ns(main main : io.exit 5)")) 5 None;
  (* decided in 0.27 (N81): sources given on the command line (-e) and REPL input are also in single-source mode *)
  check "N81: binding sequence with -e" (r ("-e " ^ src "x : 20 , main : + x 1")) 0 (Some "21");
  check "N81: mixing a binding sequence and #ns with -e is an error" (r ("-e " ^ src "x : 1 , #ns(a y : 2)")) 2 None;
  check "N81: binding sequence in the REPL" (Printf.sprintf "printf '%%s\\n' 'x : 20 , y : 1' '+ x y' | %s repl 2>&1 | tail -n +2" (Filename.quote rana)) 0
    (Some "rana> ;; x y\nrana> 21\nrana>");
  check "io.exit 300 is 1" (r ("-e " ^ src "#ns(main main : io.exit 300)")) 1 None;
  (* exit codes of rana test (D57): 0 if all succeed (including no tests), 1 on failure, 2 for check errors, 3 for a runtime failure during evaluation *)
  check "test: all succeed is 0" (r ("test -e " ^ src "#ns(main t : test.eq \"a\" 1 1 , main : 0)")) 0 None;
  check "test: no tests is 0" (r ("test -e " ^ src "#ns(main main : 0)")) 0 None;
  check "test: a failed test is 1" (r ("test -e " ^ src "#ns(main t : test.eq \"b\" 1 2 , u : test.eq \"a\" 1 1 , main : 0)")) 1 None;
  check "test: check error is 2" (r ("test -e " ^ src "#ns(main t : test.eq \"c\" 1 \"a\" , main : 0)")) 2 None;
  check "test: runtime failure during evaluation is 3" (r ("test -e " ^ src "#ns(main x : + x 1 , t : test.eq \"d\" x 1 , main : 0)")) 3 None;
  check "test: both a failure and a runtime failure is 3" (r ("test -e " ^ src "#ns(main x : + x 1 , a : test.eq \"b\" 1 2 , t : test.eq \"d\" x 1 , main : 0)")) 3 None;
  (* N56: only the given file is read. Its #project is ignored with a warning (other .rncl files in the same folder are not read) *)
  check_err "N56: with a file given, #project is ignored with a warning" (r "run cli/n56/main.rncl") 0 "1"
    "[W0012]";
  (* N67: if the name of the current folder is not valid UTF-8, io.current-dir turns the invalid bytes into U+FFFD *)
  let bad = Filename.concat tmp (Printf.sprintf "rana_cli_x\xff_%d" (Unix.getpid ())) in
  (try Unix.mkdir bad 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  check "N67: invalid bytes of io.current-dir become U+FFFD" (Printf.sprintf "cd %s && %s -e %s | sed 's|.*/||'" (Filename.quote bad) (Filename.quote rana)
    (src "#ns(main main : #io((io.current-dir) (\\ _ , io.println %1)))")) 0
    (Some (Printf.sprintf "rana_cli_x\xef\xbf\xbd_%d" (Unix.getpid ())));
  Unix.rmdir bad;
  (* N68 (decided in 0.23): 3 if there are both a failed test and a runtime failure (the "both" test above). The remaining tests are still evaluated and reported *)
  check "N68: tests after a runtime failure are evaluated" (r ("test -e " ^ src "#ns(main x : + x 1 , t : test.eq \"d\" x 1 , u : test.eq \"a\" 1 1 , main : 0) ") ^ " | grep -c '^ok   main.u'") 0 (Some "1");
  (* rana fmt (tool): --check gives 1 if formatting is needed, 0 if not, 2 for syntax errors. Standard input to standard output *)
  check "fmt: --check is 0 when already formatted" (r "fmt --check fmt/basic.expected") 0 None;
  check "fmt: --check is 1 when formatting is needed" (r "fmt --check fmt/basic.rncl") 1 (Some "fmt/basic.rncl");
  check "fmt: syntax error is 2" ("echo '#ns(main main : (1)' | " ^ r "fmt") 2 None;
  check "fmt: formats standard input" ("echo '#ns(main main : #list(1 2))' | " ^ r "fmt") 0 (Some "#ns(main main : #list(1\n                      2))");
  check "fmt: --no-break" ("echo '#ns(main main : #list(1 2))' | " ^ r "fmt --no-break") 0 (Some "#ns(main main : #list(1 2))");
  (* 0.27.1 (D65): texts are English only. RANA_LANG is ignored and --lang is an unknown option *)
  let bad = src "main : nothing" in
  check_err "D65: texts are English" (r ("-e " ^ bad)) 2 "" "type error [E0447]: the name `nothing` is not defined";
  check_err "D65: RANA_LANG is ignored" ("RANA_LANG=ja " ^ r ("-e " ^ bad)) 2 "" "type error [E0447]: the name `nothing` is not defined";
  check_err "D65: --lang is an unknown option" (r ("--lang ja -e " ^ bad)) 2 "" "error [E0801]: unknown option: --lang";
  check_err "D65: runtime failure" (r ("-e " ^ src "x : + x 1 , main : x")) 3 "" "runtime error [R0004]";
  check_err "D65: syntax error in fmt" ("echo '#ns(main main : (1)' | " ^ r "fmt") 2 "" "syntax error [E0";
  check "D65: failure reason of test" (r ("test -e " ^ src "t : test.eq \"a\" 1 2 , main : 0")) 1 (Some "FAIL main.t: a: actual 1, expected 2\n;; tests: 1, passed: 0");
  (* rana repl (tool): remembering definitions for later, multi-line input, :type, running Io *)
  (* 0.23 (D61, D64, D62): fractions, Float with f, #bytes and debug.trace in the REPL *)
  check "repl: Num and Bytes" (Printf.sprintf "printf '%%s\\n' '/ 1 3' '0.5f' '#bytes(1 2)' ':type #bytes()' 'debug.trace \"t\" 1' | %s repl 2>&1 | tail -n +2" (Filename.quote rana)) 0
    (Some "rana> 1/3\nrana> 0.5f\nrana> #bytes(1 2)\nrana> Bytes\nrana> t\n1\nrana>");
  check "repl" (Printf.sprintf "printf '%%s\\n' 'f : \\ Num ,' '  + %%1 1' 'f 41' ':type f' '#list(1 (f 2)' ' 3)' 'io.println \"hi\"' 'f : \\ Num , * %%1 10' 'f 4' 'g 1' 'io.exit 3' | %s repl 2>&1 | tail -n +2" (Filename.quote rana)) 0
    (Some "rana> ....> ;; f\nrana> 42\nrana> -> Num Num\nrana> ....> #list(1 3 3)\nrana> hi\nrana> ;; f\nrana> 40\nrana> <repl>:4:1: type error [E0447]: the name `g` is not defined\n  g 1\n  ^\nrana> [exit 3]\nrana>");
  (* rana doc (tool): prints ;;; docs, names and types as Markdown. Also for the prelude *)
  check "doc" (r "doc cli/doc/geo.rncl") 0 (Some (String.trim (read "cli/doc/geo.md")));
  check "doc --prelude" (r "doc --prelude | grep -c '^### '") 0 None;
  check "doc --prelude types" (r "doc --prelude | grep -A3 '^### `result.then`' | tail -1") 0
    (Some "result.then : -> (Result a e) (-> a (Result b e)) (Result b e)");
  (* io.args: everything after the file becomes the program's arguments in order. Options for rana and the file name are not included *)
  check "io.args is what follows the file" (r "run --max-memory 1G cli/args.rncl a \"b c\" --x -- --max-memory") 0
    (Some "#list(\"a\" \"b c\" \"--x\" \"--\" \"--max-memory\")");
  check "io.args (no arguments)" (r "cli/args.rncl") 0 (Some "#list()");
  check "io.args (-e)" (r ("-e " ^ src "#ns(main main : #io(io.args (\\ _ , io.println (show %1))))" ^ " 1 2")) 0 (Some "#list(\"1\" \"2\")");
  (* project folder: #extern paths are relative to the given file's folder; io.read-file is relative to the current folder *)
  check "#extern relative to the file's folder, io.read-file relative to the current folder" (r "run cli/sub/ext.rncl") 0
    (Some "#list(\"a\" \"ok \\\"hello\\\"\")");
  check "started from another folder" ("cd cli && " ^ r "run sub/ext.rncl") 0 (Some "#list(\"a\" \"err (file-not-found \\\"cli/data.txt\\\")\")");
  (* #! lines: run directly as an executable file (with rana on PATH) *)
  let bin = Filename.concat tmp (Printf.sprintf "rana_cli_bin_%d" (Unix.getpid ())) in
  (try Unix.mkdir bin 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  let link = Filename.concat bin "rana" in
  (try Sys.remove link with Sys_error _ -> ());
  Unix.symlink rana link;
  let script = Filename.concat bin "shebang.rncl" in
  Out_channel.with_open_bin script (fun oc -> output_string oc (read "cli/shebang.rncl"));
  Unix.chmod script 0o755;
  check "run a file with a #! line directly" (Printf.sprintf "PATH=%s:$PATH %s x y" (Filename.quote bin) (Filename.quote script)) 0
    (Some "shebang\n#list(\"x\" \"y\")");
  check "run a file with a #! line with rana run" (r "run cli/shebang.rncl") 0 (Some "shebang\n#list()");
  check "#! not at the start is a syntax error" (r ("-e " ^ src "\n#!x\n#ns(main main : 1)")) 2 None;
  Sys.remove script;
  Sys.remove link;
  Unix.rmdir bin;
  Printf.printf "%d/%d passed\n" (!total - !fails) !total;
  if !fails > 0 then exit 1
