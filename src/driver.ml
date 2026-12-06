(* ソースを受け取り、型検査・実行して結果の文字列を返す *)

type mode = Run | Check | Test

(* Test モードで失敗したテストがあったか *)
let test_failed = ref false

(* Test モードで、テストの評価の途中で実行時の失敗が起きたか (D57: 終了コード 3) *)
let test_runtime_failed = ref false

(* 直前の run_source で出た警告 (表示用に整形済み、出た順) と、位置と文 *)
let warnings : string list ref = ref []
let warning_list : (Errors.pos * Msg.t) list ref = ref []

(* 直前の Test の結果: 名前、成功したか、失敗の説明 (ブラウザ版で使う) *)
let test_results : (string * bool * string) list ref = ref []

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
  let tests = List.filter (fun (_, _, s, gen) -> (not gen) && is_test s) (List.rev !Checker.user_defs) in
  test_failed := false;
  test_runtime_failed := false;
  let results =
    List.map
      (fun (name, slot, _, _) ->
        match test_decl with
        | None -> (name, false, ("the Test type is missing"))
        | Some td -> (
            match Printer.select !Runtime.globals.(slot) td with
            | 0, _ -> (name, true, "")
            | _, [ reason ] ->
                let r = match Runtime.force reason with Runtime.VText s -> s | _ -> "?" in
                (name, false, r)
            | _ -> (name, false, "")
            | exception Errors.Error (k, msg, pos) -> test_runtime_failed := true; (name, false, Errors.render k msg pos)
            | exception (Stack_overflow | Out_of_memory) -> test_runtime_failed := true; (name, false, Errors.render Errors.Runtime (Msg.p "R0001" "out of memory") None)))
      tests
  in
  test_results := results;
  if List.exists (fun (_, ok, _) -> not ok) results then test_failed := true;
  let lines =
    List.map (fun (name, ok, m) -> if ok then "ok   " ^ name else if m = "" then "FAIL " ^ name else "FAIL " ^ name ^ ": " ^ m) results
  in
  let passed = List.length (List.filter (fun l -> String.length l >= 2 && String.sub l 0 2 = "ok") lines) in
  String.concat "\n" (lines @ [ Printf.sprintf ";; tests: %d, passed: %d" (List.length lines) passed ])

(* 処理系が対象とする仕様の版 *)
let spec_version = "0.27"

(* Rana の版と、対象とする仕様の版の表示 (ブラウザ版でも公開する) *)
let version = "0.27.1"
let spec_label = "Draft 0.27"

let nesting_limit_msg () =
  (Msg.p "E0601" "implementation limit: the expression is nested too deeply to check (split deeply nested parentheses, long #pipe / #pipef / #then / #io chains, or #case with many arms)")

(* 実行したのが Io の main.main だったか (そのときは値を表示しない) *)
let io_ran = ref false

(* #project の項目を読む (仕様「#project」) *)
let project_entry (p : Parser.project) =
  List.find_map (fun (n, v, _) -> match (n, v) with "entry", Parser.PText e -> Some e | _ -> None) p.pitems

let project_warnings (p : Parser.project) =
  List.filter_map
    (fun (n, v, pos) ->
      match (n, v) with
      | "spec", Parser.PText v ->
          (* 仕様の版は Major.Patch (D47)。1.0 より前は Major と Patch の両方を、1.0 以降は Major だけを比べる *)
          let parse s = match String.split_on_char '.' s with [ a; b ] -> (match (int_of_string_opt a, int_of_string_opt b) with Some a, Some b when a >= 0 && b >= 0 -> Some (a, b) | _ -> None) | _ -> None in
          let differs =
            match (parse v, parse spec_version) with
            | Some (vm, vp), Some (sm, sp) -> if sm >= 1 then vm <> sm else (vm, vp) <> (sm, sp)
            | _ -> true
          in
          if differs then
            (* Major.Patch の形でない値には、書き方の案内を添える (N59) *)
            let hint = if parse v = None then Printf.sprintf " (write the spec version as \"%s\")" spec_version else "" in
            Some (pos, Msg.p "W0010" "the `#project` spec \"%s\" differs from the spec version %s that Rana implements%s" v spec_version hint)
          else None
      | _ -> None)
    p.pitems

(* sources: (ファイル名, 内容) の並び。各ソースは #ns と #project だけからなる (仕様「ソースと root」)。
   project_files: #project を読むファイルの名前。それ以外のソースの #project は無視して警告する *)
let ignored_project_msg () = (Msg.p "W0011" "the `#project` in this source is ignored (write `#project` in proj.rncl or main.rncl)")

(* 起動の対象としてファイルを指定した場合 (N56): そのファイルだけを読み、その中の #project は無視する *)
let file_project_msg () = (Msg.p "W0012" "the `#project` in the source is ignored (in single-source mode only that source is read)")

let run_sources ?(mode = Run) ?(project_files = [ "proj.rncl"; "main.rncl" ]) ?(ignored_msg = ignored_project_msg) ?(single = false) (sources : (string * string) list) =
  Printer.name_cache := [];
  io_ran := false;
  (* 構文解析 -> 構文糖の展開 -> 型検査 *)
  Desugar.reset ();
  let prelude =
    Desugar.expand_program (Parser.parse ~internal:true (Errors.make_source "prelude.rncl" Prelude_src.text))
  in
  warnings := [];
  let extra = ref [] in
  let result =
    Fun.protect
      ~finally:(fun () ->
        warning_list := List.rev (!Checker.warnings @ !extra);
        warnings := List.map (fun (p, m) -> Errors.render Errors.Warning m (Some p)) !warning_list)
      (fun () ->
        (* 構文解析・展開・型検査は式の入れ子に比例してスタックを使う。溢れたら処理系の限界として報告する
           (束縛やリストの要素の数には比例しない。入れ子の深さだけが効く) *)
        try
        Checker.check_prelude prelude;
        let single = single && List.length sources = 1 in
        let parsed = List.map (fun (n, t) -> (n, Parser.parse_source_full ~single (Errors.make_source n t))) sources in
        let projects =
          List.concat_map
            (fun (n, (_, ps)) ->
              if List.mem n project_files then ps
              else (
                List.iter (fun (p : Parser.project) -> extra := (p.ppos, ignored_msg ()) :: !extra) ps;
                []))
            parsed
        in
        (match projects with
        | _ :: b :: _ -> raise (Errors.Error (Errors.Syntax, (Msg.p "E0602" "there are two `#project`s (write it in only one of proj.rncl or main.rncl)"), Some b.ppos))
        | _ -> ());
        List.iter (fun p -> extra := project_warnings p @ !extra) projects;
        let entry = match projects with [ p ] -> Option.value ~default:"main.main" (project_entry p) | _ -> "main.main" in
        let nss = List.concat_map (fun (_, (nss, _)) -> nss) parsed in
        let xns = Desugar.expand_sources nss in
        Checker.check_sources ~need_main:(mode <> Test) ~entry xns
        with Stack_overflow -> raise (Errors.Error (Errors.Syntax, nesting_limit_msg (), None)))
  in
  match mode with
  | Check ->
      let lines = List.rev_map (fun (n, d) -> n ^ " : " ^ d) !Checker.report in
      let main = match result.main_ty with Some t -> [ (";; type of main.main: ") ^ Types.show_type t ] | None -> [] in
      String.concat "\n" (lines @ main)
  | Test -> !Runtime.eval_start (); run_tests result.all_codes
  | Run -> (
      Runtime.load_globals result.all_codes;
      !Runtime.eval_start ();
      let is_io = match result.main_ty with Some t -> (match Types.prune t with Types.TCon (d, _) -> d == Checker.d_io | _ -> false) | None -> false in
      try
        match (result.show_code, result.main_code, result.main_ty) with
        | _, Some code, Some _ when is_io ->
            (* main.main の型が Io なら、その入出力を実行する (仕様「エントリポイント」) *)
            io_ran := true;
            ignore (Io_exec.run { Runtime.st = Runtime.Delayed (code, Runtime.Nil) });
            ""
        | Some code, _, _ -> (
            (* show の実装を持つ型は show と同じ形式で表示する (仕様「値の表示」) *)
            match Runtime.force { Runtime.st = Runtime.Delayed (code, Runtime.Nil) } with
            | Runtime.VText s -> s
            | _ -> "<?>")
        | None, Some code, Some t -> Printer.show { Runtime.st = Runtime.Delayed (code, Runtime.Nil) } t
        | _ -> ""
      with
      | Stack_overflow -> Errors.runtime_err (Msg.p "R0002" "out of memory (the value to display is nested too deeply)")
      | Out_of_memory -> Runtime.out_of_memory ())

let run_source ?mode name text = run_sources ?mode ~single:true [ (name, text) ]

(* ---- 読み込むソース (仕様「読み込むソース」) ---- *)
let read_file f = In_channel.with_open_bin f In_channel.input_all
let is_rncl f = Filename.check_suffix f ".rncl"
let hidden f = f <> "" && f.[0] = '_'

let direct_rncl dir =
  Sys.readdir dir |> Array.to_list
  |> List.filter (fun f -> is_rncl f && (not (hidden f)) && not (Sys.is_directory (Filename.concat dir f)))
  |> List.sort compare
  |> List.map (Filename.concat dir)

let rec recursive_rncl dir =
  Sys.readdir dir |> Array.to_list |> List.sort compare
  |> List.concat_map (fun f ->
         let p = Filename.concat dir f in
         if hidden f then []
         else if Sys.is_directory p then recursive_rncl p
         else if is_rncl f then [ p ]
         else [])

let project_error msg = raise (Errors.Error (Errors.Syntax, msg, None))

(* dir の #project を探し、読むファイルのパスを返す。パスは dir からの相対パス *)
let project_files dir =
  let at f = if dir = "." then f else Filename.concat dir f in
  let exists f = Sys.file_exists (at f) && not (Sys.is_directory (at f)) in
  let projects f =
    if exists f then
      try snd (Parser.parse_source_full (Errors.make_source f (read_file (at f)))) with Errors.Error _ -> []
    else []
  in
  let pp = projects "proj.rncl" and pm = projects "main.rncl" in
  if pp <> [] && pm <> [] then project_error (Msg.p "E0603" "both proj.rncl and main.rncl contain `#project`");
  let proj = match pp @ pm with p :: _ -> Some p | [] -> None in
  let sources = Option.bind proj (fun p -> List.find_map (fun (n, v, _) -> if n = "sources" then Some v else None) p.Parser.pitems) in
  let listed =
    match sources with
    | None -> direct_rncl dir
    | Some v ->
        let items = match v with Parser.PText s -> [ s ] | Parser.PList l -> l in
        List.concat_map
          (fun s ->
            let rel = String.concat Filename.dir_sep (String.split_on_char '/' s) in
            if Filename.basename s = "**" then
              let d = at (Filename.dirname rel) in
              if not (Sys.file_exists d && Sys.is_directory d) then project_error (Msg.p "E0604" "`#project` sources: the folder `%s` does not exist" s);
              recursive_rncl d
            else
              let p = at rel in
              if not (Sys.file_exists p) then project_error (Msg.p "E0605" "`#project` sources: `%s` does not exist" s)
              else if Sys.is_directory p then direct_rncl p
              else if not (is_rncl p) then project_error (Msg.p "E0606" "`#project` sources: `%s` is not a .rncl file" s)
              else [ p ])
          items
  in
  let always = List.filter exists [ "proj.rncl"; "main.rncl" ] |> List.map at in
  (* 同じファイルは1回だけ読む *)
  let norm p = let p = if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p in String.concat "/" (List.filter (fun s -> s <> "." && s <> "") (String.split_on_char '/' p)) in
  let seen = Hashtbl.create 16 in
  List.filter (fun p -> let k = norm p in if Hashtbl.mem seen k then false else (Hashtbl.add seen k (); true)) (always @ listed)

(* プロジェクトのフォルダ dir のソース。名前は dir からの相対パス (proj.rncl と main.rncl はそのままの名前) *)
let project_sources dir =
  let strip p =
    let pre = if dir = "." then "" else dir ^ Filename.dir_sep in
    if pre <> "" && String.length p > String.length pre && String.sub p 0 (String.length pre) = pre then
      String.sub p (String.length pre) (String.length p - String.length pre)
    else p
  in
  List.map (fun p -> (strip p, read_file p)) (project_files dir)

let current_dir_sources () = project_sources "."

(* 使うメモリの上限 (仕様「再帰の深さ」)。既定は物理メモリの半分。RANA_MAX_MEMORY か --max-memory で変える *)
let parse_size s =
  let s = String.trim s in
  let n = String.length s in
  if n = 0 then None
  else
    let mult, body =
      match Char.uppercase_ascii s.[n - 1] with
      | 'K' -> (1024, String.sub s 0 (n - 1))
      | 'M' -> (1024 * 1024, String.sub s 0 (n - 1))
      | 'G' -> (1024 * 1024 * 1024, String.sub s 0 (n - 1))
      | _ -> (1, s)
    in
    Option.map (fun v -> v * mult) (int_of_string_opt body)

let default_max_memory () =
  let from_meminfo =
    try
      In_channel.with_open_bin "/proc/meminfo" (fun ic ->
          let rec go () =
            match In_channel.input_line ic with
            | Some l when String.length l > 9 && String.sub l 0 9 = "MemTotal:" ->
                Scanf.sscanf (String.sub l 9 (String.length l - 9)) " %d" (fun kb -> Some (kb * 1024 / 2))
            | Some _ -> go ()
            | None -> None
          in
          go ())
    with _ -> None
  in
  match Sys.getenv_opt "RANA_MAX_MEMORY" with
  | Some s -> (match parse_size s with Some v -> v | None -> 0)
  (* 4 GiB は 31 ビットの int (ブラウザ版) に収まらないので、そこでは max_int にする *)
  | None -> Option.value ~default:(if Sys.int_size > 33 then 4 * 1024 * 1024 * 1024 else max_int) from_meminfo

let setup_memory () =
  Runtime.max_memory := default_max_memory ();
  Gc.set { (Gc.get ()) with Gc.minor_heap_size = 4 * 1024 * 1024; Gc.space_overhead = 200 }
