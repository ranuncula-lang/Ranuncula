(* tests/cases/*.rncl を実行し、先頭行の `;; expect:` / `;; error:` と照合する。
   `;; error:` と `;; warning:` には、番号 (E0402 など。0.27、D65) か、文面に含まれる文字列を書く。
   文面は `;; lang: ja` の試験だけ日本語、ほかは英語 (標準) *)
open Ranuncula

let starts_with p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p

let contains sub s =
  let n = String.length sub and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  go 0

(* path がディレクトリなら、その中の .rncl (_ で始まるものを除く) をすべてソースとして読み込む。
   期待する結果は main.rncl の先頭に書く *)
let run_case path =
  let read f = In_channel.with_open_bin f In_channel.input_all in
  let text0 = read (if Sys.is_directory path then Filename.concat path "main.rncl" else path) in
  Msg.lang := (if List.mem ";; lang: ja" (String.split_on_char '\n' text0) then Msg.Ja else Msg.En);
  let sources, text =
    if Sys.is_directory path then
      (* ディレクトリはプロジェクトのフォルダとして読む (仕様「読み込むソース」) *)
      let srcs = try Driver.project_sources path with Errors.Error (k, m, p) -> [ ("#error", m.code ^ "\n" ^ Errors.render k m p) ] in
      (srcs, text0)
    else
      let t = read path in
      ([ (Filename.basename path, t) ], t)
  in
  (* #extern のモジュールのファイルは、プロジェクトのフォルダ (1つのファイルなら cases) からの相対パス *)
  Extern.base_dir := (if Sys.is_directory path then path else Filename.dirname path);
  (* 指示の行は `;; ` か `;;; ` で始める (どちらもコメント。`;;; ` は `;; ` と同じに読む)。
     `;; expect: ` と `;; error: ` の行は、ふつうは先頭行に書く。1 行目にコードが要る試験 (1 行目の列など) では、
     2 行目以降に書いてよい (最初に見つかったものを使う) *)
  (* 先頭の BOM (いくつあっても) は指示を読むときだけ除く (N45 の試験のため) *)
  let rec strip_bom t = if starts_with "\xEF\xBB\xBF" t then strip_bom (String.sub t 3 (String.length t - 3)) else t in
  let lines = List.map (fun l -> if starts_with ";;; " l then String.sub l 1 (String.length l - 1) else l) (String.split_on_char '\n' (strip_bom text)) in
  let first =
    match List.find_opt (fun l -> starts_with ";; expect: " l || starts_with ";; error: " l) lines with Some l -> l | None -> List.hd lines
  in
  (* ;; mode: test はテスト用のコマンドとして実行する *)
  let mode = if List.mem ";; mode: test" lines then Driver.Test else Driver.Run in
  (* ;; out: の行を並べたものが、複数行の期待する出力 *)
  let outs =
    List.filter_map
      (fun l -> if starts_with ";; out: " l then Some (String.sub l 8 (String.length l - 8)) else None)
      lines
  in
  (* ;; stdin: の行を並べたものを標準入力として与える。Io の出力は集めて結果とする *)
  (* ;; stdin-esc: は、OCaml の文字列のエスケープ (\xff など) を書ける ;; stdin: (UTF-8 として正しくない入力のため) *)
  let stdin_lines =
    List.filter_map
      (fun l ->
        if starts_with ";; stdin: " l then Some (String.sub l 10 (String.length l - 10))
        else if starts_with ";; stdin-esc: " l then Some (Scanf.unescaped (String.sub l 14 (String.length l - 14)))
        else None)
      lines
  in
  (* ;; stdin-noeol は、最後の行の後ろに改行を付けない *)
  let noeol = List.mem ";; stdin-noeol" lines in
  Prims.set_input (String.concat "\n" stdin_lines ^ if stdin_lines = [] || noeol then "" else "\n");
  (* ;; args: の行は、プログラムの引数 (空白で区切る。OCaml の文字列のエスケープ \xff などを書ける) *)
  Prims.program_args :=
    List.concat_map
      (fun l -> if starts_with ";; args: " l then List.filter (( <> ) "") (String.split_on_char ' ' (Scanf.unescaped (String.sub l 9 (String.length l - 9)))) else [])
      lines;
  let buf = Buffer.create 64 in
  Prims.out_fn := Buffer.add_string buf;
  Prims.err_fn := (fun s -> Buffer.add_string buf ("[stderr] " ^ s));
  let io_out () =
    let s = Buffer.contents buf in
    if String.length s > 0 && s.[String.length s - 1] = '\n' then String.sub s 0 (String.length s - 1) else s
  in
  let result =
    match sources with
    | [ ("#error", e) ] -> (match String.index_opt e '\n' with Some i -> Error (String.sub e 0 i, String.sub e (i + 1) (String.length e - i - 1)) | None -> Error ("", e))
    | _ -> (
        match Driver.run_sources ~mode ~single:(not (Sys.is_directory path)) sources with
        | out -> Ok (if !Driver.io_ran then io_out () else out)
        | exception Prims.Exit_code c -> Ok (let o = io_out () in (if o = "" then "" else o ^ "\n") ^ Printf.sprintf "[exit %d]" c)
        | exception Errors.Error (k, msg, pos) -> Error (msg.code, Errors.render k msg pos))
  in
  let show = function Ok s -> "出力 " ^ s | Error (_, e) -> "エラー " ^ e in
  (* 番号 (E0402 など) なら番号を、そうでなければ文面に含まれるかを比べる *)
  let is_code w = String.length w = 5 && String.contains "EWR" w.[0] && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub w 1 4) in
  let matches want (code, text) = if is_code want then want = code else contains want text in
  (* ;; warning: で始まる行は、その文字列を含む警告が出ることを求める *)
  let want_warnings =
    List.filter_map
      (fun l -> if starts_with ";; warning: " l then Some (String.sub l 12 (String.length l - 12)) else None)
      lines
  in
  let warns = !Driver.warnings in
  let warn_pairs = List.map2 (fun (_, (m : Msg.t)) w -> (m.code, w)) !Driver.warning_list warns in
  let missing = List.filter (fun w -> not (List.exists (matches w) warn_pairs)) want_warnings in
  let no_warning = List.exists (fun l -> l = ";; no-warning") lines in
  if no_warning && warns <> [] then (false, "警告が出ないはずが出ました: " ^ String.concat " / " warns)
  else if missing <> [] then
    (false, Printf.sprintf "警告 %s が出ていません (出た警告: %s)" (String.concat ", " missing) (String.concat " / " warns))
  else if outs <> [] then
    let want = String.concat "\n" outs in
    (result = Ok want, Printf.sprintf "期待\n%s\n実際\n%s" want (show result))
  else if starts_with ";; expect: " first then
    let want = String.sub first 11 (String.length first - 11) in
    (result = Ok want, Printf.sprintf "期待 %s / 実際 %s" want (show result))
  else if starts_with ";; error: " first then
    let want = String.sub first 10 (String.length first - 10) in
    ((match result with Error e -> matches want e | Ok _ -> false), Printf.sprintf "期待するエラー %s / 実際 %s" want (show result))
  else (false, "先頭行に ;; expect: か ;; error: (または ;; out: の行) がありません")

let () =
  Driver.setup_memory ();
  (* UTF-8 として正しくない名前と値 (v17_io_*_invalid_utf8 のため)。Rana のプログラムからは作れないので、ここで用意する *)
  Unix.putenv "RANA_TEST_BAD_UTF8" "a\xffb";
  let bad = "bad_utf8_dir" in
  (try Unix.mkdir bad 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  close_out (open_out (Filename.concat bad "x\xff.txt"));
  (* 名前が正しい UTF-8 で、たどった先の名前が正しくないシンボリックリンク (N60 の io.real-path の試験) *)
  (try Unix.unlink "bad_utf8_link" with Unix.Unix_error _ -> ());
  Unix.symlink (Filename.concat bad "x\xff.txt") "bad_utf8_link";
  (* glob_fixture 自身を指すシンボリックリンク (N65 の io.glob の試験) *)
  (try Unix.unlink "cases/glob_fixture/loop" with Unix.Unix_error _ -> ());
  Unix.symlink "." "cases/glob_fixture/loop";
  (* . で始まるフォルダ (N63。dune は . で始まるフォルダを写さないので、ここで作る) *)
  (try Unix.mkdir "cases/glob_fixture/.hdir" 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  Out_channel.with_open_bin "cases/glob_fixture/.hdir/x.txt" (fun oc -> output_string oc "x\n");
  let dir = "cases" in
  let files = Sys.readdir dir |> Array.to_list |> List.filter (fun f -> Filename.check_suffix f ".rncl" || Sys.file_exists (Filename.concat (Filename.concat dir f) "main.rncl")) |> List.sort compare in
  let failed = ref 0 in
  List.iter
    (fun f ->
      let ok, msg = run_case (Filename.concat dir f) in
      if ok then Printf.printf "ok   %s\n" f
      else (incr failed; Printf.printf "FAIL %s\n     %s\n" f msg))
    files;
  Printf.printf "%d/%d passed\n" (List.length files - !failed) (List.length files);
  if !failed > 0 then exit 1
