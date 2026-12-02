(* ソースを受け取り、型検査・実行して結果の文字列を返す *)

type mode = Run | Check

(* 直前の run_source で出た警告 (表示用に整形済み、出た順) *)
let warnings : string list ref = ref []

let run_source ?(mode = Run) name text =
  Printer.name_cache := [];
  (* 構文解析 -> 糖構文の展開 -> 型検査 *)
  let load n t = Desugar.expand (Parser.parse (Errors.make_source n t)) in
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
