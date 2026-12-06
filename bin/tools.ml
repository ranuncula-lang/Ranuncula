(* 道具のコマンド (仕様の外): rana fmt、rana repl、rana doc *)
open Ranuncula

let read_file f = In_channel.with_open_bin f In_channel.input_all

(* コマンドラインの誤り: 「error [E0801]: ...」を出して終了コード 2 *)
let cli_error ?usage (m : Msg.t) =
  prerr_endline (Printf.sprintf "%s [%s]: %s" (Msg.s "エラー") m.code m.text);
  Option.iter prerr_endline usage;
  exit 2

let set_lang v = if not (Msg.set_lang v) then cli_error (Msg.p "E0805" "--lang の値は en か ja です: %s" v)

(* 道具の引数から --lang v を取り除き、言語を決める *)
let rec lang_args = function "--lang" :: v :: r -> set_lang v; lang_args r | a :: r -> a :: lang_args r | [] -> []

(* rana fmt [--check] [--no-break] [FILE...]
   FILE を指定すれば、そのファイルを書き換える。指定しなければ標準入力を整形して標準出力に出す。
   --check は書き換えず、整形が要るファイルの名前を出して終了コード 1 にする。
   --no-break は、並列の要素の改行を足さない。構文エラーのあるソースは整形せず、終了コード 2 *)
let fmt args =
  let check = List.mem "--check" args and break = not (List.mem "--no-break" args) in
  let files = List.filter (fun a -> a <> "--check" && a <> "--no-break") args in
  (match List.find_opt (fun a -> String.length a > 0 && a.[0] = '-') files with
  | Some a -> cli_error ~usage:(Msg.s "使い方: " ^ "rana fmt [--lang en|ja] [--check] [--no-break] [FILE...]") (Msg.p "E0801" "知らない指定です: %s" a)
  | None -> ());
  let format name text =
    match ignore (Parser.parse_source ~single:true (Errors.make_source name text)) with
    | () -> Fmt.format ~break text
    | exception Errors.Error (k, msg, pos) -> prerr_endline (Errors.render k msg pos); exit 2
  in
  let need = ref false in
  if files = [] then begin
    let text = In_channel.input_all stdin in
    let out = format "<stdin>" text in
    if check then (if out <> text then (need := true; print_endline "<stdin>")) else print_string out
  end
  else
    List.iter
      (fun f ->
        let text = try read_file f with Sys_error m -> cli_error (Msg.p "E0803" "ファイルを読めません: %s" m) in
        let out = format f text in
        if out <> text then
          if check then (need := true; print_endline f)
          else Out_channel.with_open_bin f (fun oc -> output_string oc out))
      files;
  exit (if !need then 1 else 0)

(* ---- rana repl ----
   入力を #ns(main ...) に包んで評価し、結果を表示する。
   - 定義 (`名前 : 式`、#sum など束縛の位置の構文糖。`,` で区切って複数書ける) は覚えて、後の入力で使える。
     同じ名前を定義し直すと、前の定義 (を含む入力) を捨てる
   - それ以外は式として main.main にして評価する。型が Io なら実行する
   - 括弧と文字列が閉じるまで (と、行が `,` で終わるとき)、複数の行を 1 つの入力として読む
   - :type 式 で型を表示、:defs で覚えている定義、:reset で定義を捨てる、:quit (または入力の終わり) で終わる *)

(* 括弧が閉じていない深さ (文字列とコメントの中は数えない)。文字列が閉じていなければ max_int *)
let open_depth text =
  let n = String.length text in
  let d = ref 0 and i = ref 0 and in_str = ref false in
  while !i < n do
    let c = text.[!i] in
    (if !in_str then (if c = '\\' then incr i else if c = '"' then in_str := false)
     else if c = '"' then in_str := true
     else if c = ';' then (while !i < n && text.[!i] <> '\n' do incr i done)
     else if c = '(' then incr d
     else if c = ')' then decr d);
    incr i
  done;
  if !in_str then max_int else !d

(* 入力が定義する名前 (定義として読めなければ None) *)
let defined_names input =
  match Parser.parse_source (Errors.make_source (Msg.s "<入力>") ("#ns(main\n" ^ input ^ "\n)")) with
  | exception Errors.Error _ -> None
  | [ ns ] ->
      (* 名前空間の直下の束縛の名前と、#sum の型とコンストラクタの名前 *)
      let names =
        List.concat_map
          (function
            | Parser.IBind (n, _, _) | Parser.IExtern (n, _, _, _, _) -> [ n ]
            | Parser.ISum (d, _) -> d.sname :: List.map (fun (c, _, _) -> c) d.sctors
            | Parser.INs d -> [ d.nsname ]
            | _ -> [])
          ns.Parser.items
      in
      if names = [] then None else Some (List.sort_uniq compare names)
  | _ -> None

let repl _args =
  let defs : (string list * string) list ref = ref [] in
  let shown = Hashtbl.create 16 in
  let program body = "#ns(main\n" ^ String.concat " ,\n" (List.map snd !defs @ [ body ]) ^ "\n)" in
  let warn () = List.iter (fun w -> if not (Hashtbl.mem shown w) then (Hashtbl.replace shown w (); prerr_endline w)) !Driver.warnings in
  let run mode src =
    Prims.program_args := [];
    match Driver.run_sources ~mode ~project_files:[] ~single:true [ ("<repl>", src) ] with
    | out -> warn (); Ok out
    | exception Prims.Exit_code c -> warn (); Driver.io_ran := false; Ok (Printf.sprintf "[exit %d]" c)
    | exception Errors.Error (k, msg, pos) -> warn (); Error (Errors.render k msg pos)
    | exception (Stack_overflow | Out_of_memory) -> Error (Errors.render Errors.Runtime (Msg.p "R0001" "メモリが足りません") None)
  in
  let eval input =
    let t = String.trim input in
    if t = "" then ()
    else if t = ":quit" || t = ":q" then raise Exit
    else if t = ":defs" then List.iter (fun (_, d) -> print_endline d) !defs
    else if t = ":reset" then (defs := []; print_endline (Msg.s ";; 定義を捨てました"))
    else if t = ":help" then
      print_endline (Msg.s ";; 式: 評価して表示 (Io なら実行) / 名前 : 式: 定義 / :type 式 / :defs / :reset / :quit")
    else if String.length t > 6 && String.sub t 0 6 = ":type " then (
      match run Driver.Check (program ("main : " ^ String.sub t 6 (String.length t - 6))) with
      | Ok out ->
          let line = List.find_opt (fun l -> String.length l > 12 && String.sub l 0 12 = "main.main : ") (String.split_on_char '\n' out) in
          print_endline (match line with Some l -> String.sub l 12 (String.length l - 12) | None -> out)
      | Error e -> prerr_endline e)
    else
      match defined_names input with
      | Some names -> (
          let kept = List.filter (fun (ns, _) -> not (List.exists (fun n -> List.mem n names) ns)) !defs in
          let old = !defs in
          defs := kept @ [ (names, input) ];
          match run Driver.Check (program "main : unit") with
          | Ok _ -> print_endline (";; " ^ String.concat " " names)
          | Error e -> defs := old; prerr_endline e)
      | None -> (
          Driver.io_ran := false;
          match run Driver.Run (program ("main :\n" ^ input)) with
          | Ok out -> if not !Driver.io_ran then print_endline out else flush stdout
          | Error e -> prerr_endline e)
  in
  print_endline (Msg.sprintf ";; Rana %s (%s) の REPL。:help で使い方、:quit で終わる" Driver.version Driver.spec_label);
  let rec loop buf =
    print_string (if buf = "" then "rana> " else "....> ");
    flush stdout;
    match In_channel.input_line stdin with
    | None -> if buf <> "" then (try eval buf with Exit -> ())
    | Some line ->
        let text = if buf = "" then line else buf ^ "\n" ^ line in
        (* 括弧か文字列が閉じていないか、`,` で終わっていれば (束縛の本体がまだ) 続きを読む *)
        let t = String.trim text in
        if open_depth text > 0 || (t <> "" && t.[String.length t - 1] = ',') then loop text
        else (match eval text with () -> loop "" | exception Exit -> ())
  in
  loop "";
  exit 0

(* ---- rana doc ----
   定義の直前の行に続けて書いた `;;;` のコメントを、名前と型と一緒に Markdown で出す。
     rana doc [FILE...]   ファイル (指定しなければ起動したフォルダのソース) の名前空間の定義
     rana doc --prelude   プレリュードの名前 (`#` で始まる内部名を除く)
   `_` で始まる外に見せない名前と、`;;;` のない定義も出す (--with-private で外に見せない名前も出す)。
   型は rana check と同じ表示 (宣言と実装は行を分ける) *)

(* 位置 off の行の直前に続く `;;;` の行 (off が行の最初のトークンのときだけ) *)
let doc_above text off =
  let line_start = match String.rindex_from_opt text (max 0 (off - 1)) '\n' with Some k when off > 0 -> k + 1 | _ -> 0 in
  let before = String.sub text line_start (off - line_start) in
  if String.trim before <> "" then []
  else
    let rec go stop acc =
      if stop <= 0 then acc
      else
        let a = match String.rindex_from_opt text (stop - 2) '\n' with Some k when stop >= 2 -> k + 1 | _ -> 0 in
        let l = String.trim (String.sub text a (max 0 (stop - 1 - a))) in
        if String.length l >= 3 && String.sub l 0 3 = ";;;" then
          let body = String.sub l 3 (String.length l - 3) in
          let body = if String.length body > 0 && body.[0] = ' ' then String.sub body 1 (String.length body - 1) else body in
          go a (body :: acc)
        else acc
    in
    go line_start []

(* (名前空間の並び, 名前, 位置, 型ならコンストラクタの名前) の並び *)
let ctors (sd : Parser.sum_def) = List.map (fun (c, _, _) -> c) sd.sctors

let source_defs text =
  let src = Errors.make_source "doc" text in
  let out = ref [] in
  let add path n off ty = out := (path, n, off, ty) :: !out in
  let rec ns path (d : Parser.ns_def) =
    let path = path @ [ d.nsname ] in
    List.iter
      (function
        | Parser.IBind (n, _, p) -> add path n p.Errors.off None
        | Parser.IExtern (n, _, _, _, p) -> add path n p.Errors.off None
        | Parser.ISum (sd, p) -> add path sd.sname p.Errors.off (Some (ctors sd))
        | Parser.INs d -> ns path d
        | _ -> ())
      d.items
  in
  List.iter (ns []) (Parser.parse_source ~single:true src);
  List.rev !out

let prelude_defs text =
  let out = ref [] in
  let rec go = function
    | Parser.Bind (n, _, body, p) -> out := ([], n, p.Errors.off, None) :: !out; go body
    | Parser.SumDef (sd, body, p) -> out := ([], sd.sname, p.Errors.off, Some (ctors sd)) :: !out; go body
    | Parser.DeriveDef (_, body, _) | Parser.AsBind (_, _, _, body, _) -> go body
    | _ -> ()
  in
  go (Parser.parse ~internal:true (Errors.make_source "prelude.rncl" text));
  List.rev !out

let doc args =
  let prelude = List.mem "--prelude" args and priv = List.mem "--with-private" args in
  let files = List.filter (fun a -> a <> "--prelude" && a <> "--with-private") args in
  let fail k msg pos = prerr_endline (Errors.render k msg pos); exit 2 in
  let sources =
    if prelude then [ ("prelude.rncl", Prelude_src.text) ]
    else if files = [] then (try Driver.current_dir_sources () with Errors.Error (k, m, p) -> fail k m p)
    else List.map (fun f -> (f, try read_file f with Sys_error m -> cli_error (Msg.p "E0803" "ファイルを読めません: %s" m))) files
  in
  (* 型: 検査して、rana check と同じ表示を集める *)
  let program = if prelude then [ ("<doc>", "#ns(main main : 0)") ] else sources in
  let check program = ignore (Driver.run_sources ~mode:Driver.Check ~project_files:[] ~single:(files <> []) program); List.rev !Checker.report in
  let report =
    match check program with
    | r -> r
    | exception Errors.Error (k, m, p) -> (
        (* ライブラリのように main.main のないソースは、空の main.main を足して検査する *)
        match check (program @ [ ("<doc>", "#ns(main main : 0)") ]) with
        | r -> List.filter (fun (n, _) -> n <> "main.main") r
        | exception Errors.Error _ -> fail k m p)
  in
  let types full =
    if prelude then Option.to_list (Checker.prelude_type full)
    else List.filter_map (fun (n, t) -> if n = full then Some t else None) report
  in
  let b = Buffer.create 4096 in
  let pr fmt = Printf.bprintf b fmt in
  List.iter
    (fun (name, text) ->
      let defs = try if prelude then prelude_defs text else source_defs text with Errors.Error (k, m, p) -> fail k m p in
      pr "# %s\n" (if prelude then (Msg.s "プレリュード") else name);
      let seen = Hashtbl.create 64 and cur_ns = ref None in
      List.iter
        (fun (path, n, off, ctor_names) ->
          let full = String.concat "." (path @ [ n ]) in
          let hidden = n.[0] = '#' || ((not priv) && n.[0] = '_') in
          let docs = doc_above text off in
          match Hashtbl.find_opt seen full with
          | Some r -> if !r = [] then r := docs
          | None when hidden -> ()
          | None ->
              let r = ref docs in
              Hashtbl.replace seen full r;
              if (not prelude) && !cur_ns <> Some path then (cur_ns := Some path; pr (Msg.fmt "\n## 名前空間 `%s`\n") (String.concat "." path));
              (* 説明は後で入れる (宣言と実装のどちらの前に書いてもよい) *)
              pr "\n### `%s`\n\n```\n" n;
              let show full = match types full with [] -> pr "%s\n" full | ts -> List.iter (fun t -> pr "%s : %s\n" full t) ts in
              (match ctor_names with
              | Some cs -> pr (Msg.fmt "%s : 型\n") full; List.iter (fun c -> show (String.concat "." (path @ [ c ]))) cs
              | None -> show full);
              pr "```\n\x00%s\x00" full)
        defs;
      (* 説明を埋める *)
      let s = Buffer.contents b in
      Buffer.clear b;
      let parts = String.split_on_char '\x00' s in
      List.iteri
        (fun i p ->
          if i mod 2 = 0 then Buffer.add_string b p
          else match Hashtbl.find_opt seen p with Some { contents = (_ :: _ as d) } -> Buffer.add_string b ("\n" ^ String.concat "\n" d ^ "\n") | _ -> ())
        parts;
      print_string (Buffer.contents b);
      Buffer.clear b)
    sources;
  exit 0
