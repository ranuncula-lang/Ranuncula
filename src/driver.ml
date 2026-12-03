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

(* sources: (ファイル名, 内容) の並び。各ソースは #ns だけからなる (仕様「ソースと root」) *)
let run_sources ?(mode = Run) (sources : (string * string) list) =
  Printer.name_cache := [];
  (* 構文解析 -> 構文糖の展開 -> 型検査 *)
  Desugar.reset ();
  let prelude =
    Desugar.expand_program (Parser.parse ~internal:true (Errors.make_source "prelude.rncl" Prelude_src.text))
  in
  warnings := [];
  let result =
    Fun.protect
      ~finally:(fun () ->
        warnings := List.rev_map (fun (p, m) -> Errors.render Errors.Warning m (Some p)) !Checker.warnings)
      (fun () ->
        Checker.check_prelude prelude;
        let nss = List.concat_map (fun (n, t) -> Parser.parse_source (Errors.make_source n t)) sources in
        let xns = Desugar.expand_sources nss in
        Checker.check_sources ~need_main:(mode <> Test) xns)
  in
  match mode with
  | Check ->
      let lines = List.rev_map (fun (n, d) -> n ^ " : " ^ d) !Checker.report in
      let main = match result.main_ty with Some t -> [ ";; main.main の型: " ^ Types.show_type t ] | None -> [] in
      String.concat "\n" (lines @ main)
  | Test -> run_tests result.all_codes
  | Run -> (
      Runtime.load_globals result.all_codes;
      try
        match (result.show_code, result.main_code, result.main_ty) with
        | Some code, _, _ -> (
            (* show の実装を持つ型は show と同じ形式で表示する (仕様「値の表示」) *)
            match Runtime.force { Runtime.st = Runtime.Delayed (code, Runtime.Nil) } with
            | Runtime.VText s -> s
            | _ -> "<?>")
        | None, Some code, Some t -> Printer.show { Runtime.st = Runtime.Delayed (code, Runtime.Nil) } t
        | _ -> ""
      with Stack_overflow -> Errors.runtime_err "再帰が深すぎます (スタックの上限に達しました)")

let run_source ?mode name text = run_sources ?mode [ (name, text) ]

(* 標準実装 Rana が読み込むソース: カレントディレクトリの .rncl (下のフォルダは探さず、_ で始まるものは読まない) *)
let current_dir_sources () =
  Sys.readdir "."
  |> Array.to_list
  |> List.filter (fun f -> Filename.check_suffix f ".rncl" && f <> "" && f.[0] <> '_' && not (Sys.is_directory f))
  |> List.sort compare
  |> List.map (fun f -> (f, In_channel.with_open_bin f In_channel.input_all))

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
