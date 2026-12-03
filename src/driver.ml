(* ソースを受け取り、型検査・実行して結果の文字列を返す *)

type mode = Run | Check | Test

(* Test モードで失敗したテストがあったか *)
let test_failed = ref false

(* 直前の run_source で出た警告 (表示用に整形済み、出た順) *)
let warnings : string list ref = ref []

(* 仕様「テストの実行」: 利用者が書いたトップレベルの定義のうち、型がプレリュードの Test のものを
   書かれた順にすべて評価する。#sum が自動で定義したコンストラクタは除く。最後の式は評価しない *)
let run_tests codes =
  Runtime.load_globals codes;
  let test_decl =
    match !Checker.prelude_tenv with
    | Some tenv -> (match Checker.SMap.find_opt "Test" tenv with Some (Types.D d) -> Some d | _ -> None)
    | None -> None
  in
  let is_test (s : Checker.scheme) =
    s.cons = []
    && match (Types.prune s.sty, test_decl) with Types.TCon (d, []), Some td -> d == td | _ -> false
  in
  let tests = List.filter (fun (_, _, s, gen) -> (not gen) && is_test s) !Checker.user_defs in
  test_failed := false;
  let lines =
    List.map
      (fun (name, slot, _, _) ->
        match test_decl with
        | None -> "FAIL " ^ name ^ ": Test 型がありません"
        | Some td -> (
            match Printer.select !Runtime.globals.(slot) td with
            | 0, _ -> "ok   " ^ name
            | _, [ reason ] ->
                test_failed := true;
                let r = match Runtime.force reason with Runtime.VText s -> s | _ -> "?" in
                "FAIL " ^ name ^ ": " ^ r
            | _ -> test_failed := true; "FAIL " ^ name
            | exception Errors.Error (k, msg, pos) ->
                test_failed := true;
                "FAIL " ^ name ^ ": " ^ Errors.render k msg pos
            | exception Stack_overflow ->
                test_failed := true;
                "FAIL " ^ name ^ ": 再帰が深すぎます"))
      tests
  in
  let passed = List.length (List.filter (fun l -> String.length l >= 2 && String.sub l 0 2 = "ok") lines) in
  String.concat "\n" (lines @ [ Printf.sprintf ";; %d 個中 %d 個成功" (List.length lines) passed ])

let run_source ?(mode = Run) name text =
  Printer.name_cache := [];
  (* 構文解析 -> 糖構文の展開 -> 型検査 *)
  Desugar.sum_ctors := [];
  Desugar.generated := [];
  let load n t = Desugar.expand_program (Parser.parse (Errors.make_source n t)) in
  let prelude = load "prelude.rncl" Prelude_src.text in
  let user = load name text in
  warnings := [];
  let t, main, codes =
    Fun.protect
      ~finally:(fun () ->
        warnings := List.rev_map (fun (p, m) -> Errors.render Errors.Warning m (Some p)) !Checker.warnings)
      (fun () -> Checker.check_program prelude user)
  in
  match mode with
  | Check ->
      let lines = List.rev_map (fun (n, d) -> n ^ " : " ^ d) !Checker.report in
      String.concat "\n" (lines @ [ ";; 最後の式の型: " ^ Types.show_type t ])
  | Test -> run_tests codes
  | Run -> (
      Runtime.load_globals codes;
      try Printer.show { Runtime.st = Runtime.Delayed (main, Runtime.Nil) } t
      with Stack_overflow -> Errors.runtime_err "再帰が深すぎます (スタックの上限に達しました)")

(* 遅延評価は深い再帰を使うため、スタックの上限を外して自分自身を起動し直す。
   OCaml 4.14 はマイナー GC のたびにスタック全体を走査するので、深い再帰で
   GC が二乗の時間になる。マイナーヒープを大きくして GC の回数を減らす。 *)
let ensure_big_stack () =
  if Sys.getenv_opt "RNCL_STACK" = None && Sys.os_type = "Unix" then begin
    Unix.putenv "RNCL_STACK" "1";
    let exe = Sys.executable_name in
    let script = "ulimit -s unlimited 2>/dev/null || ulimit -s 4194304 2>/dev/null; exec \"$0\" \"$@\"" in
    try Unix.execv "/bin/sh" (Array.append [| "/bin/sh"; "-c"; script; exe |] (Array.sub Sys.argv 1 (Array.length Sys.argv - 1)))
    with Unix.Unix_error _ -> ()
  end;
  Gc.set { (Gc.get ()) with Gc.minor_heap_size = 32 * 1024 * 1024 }
