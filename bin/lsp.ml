(* rana lsp: 標準入出力で話す Language Server Protocol のサーバー (道具。仕様の外)

   機能: 診断 (番号は diagnostic の code)、hover (型と ;;; の説明)、定義への移動、補完、整形 (rana fmt と同じ)。
   - 開いたファイルが、近くのフォルダ (そのファイルのフォルダから上へ、proj.rncl か main.rncl のある最初のフォルダ) の
     プロジェクトの読むソースに入っていれば、プロジェクトのソースをすべて検査する。そうでなければ単独のソースのモード。
   - 開いている文書は、保存していない内容を使う。
   - 入力が続く間は検査しない (最後の変更から delay 秒、次の入力がなければ検査する)。
   位置は UTF-16 のコード単位 (LSP の既定)。文字列はすべて英語 (Rana の本体と同じ) *)
open Ranuncula

(* ---- 送受信 (Content-Length の枠) ---- *)
let inbuf = Buffer.create 65536
let in_eof = ref false

let fill timeout =
  (* timeout 秒まで待って、読めるだけ読む。読めたら true *)
  match Unix.select [ Unix.stdin ] [] [] timeout with
  | [], _, _ -> false
  | _ ->
      let chunk = Bytes.create 65536 in
      let n = try Unix.read Unix.stdin chunk 0 65536 with Unix.Unix_error (Unix.EINTR, _, _) -> -1 in
      if n = 0 then (in_eof := true; false) else (if n > 0 then Buffer.add_subbytes inbuf chunk 0 n; n > 0)
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> false

(* バッファに 1 つの完全なメッセージがあれば取り出す *)
let take_message () =
  let s = Buffer.contents inbuf in
  let rec find_sep i = if i + 3 >= String.length s then None else if String.sub s i 4 = "\r\n\r\n" then Some i else find_sep (i + 1) in
  match find_sep 0 with
  | None -> None
  | Some h ->
      let headers = String.split_on_char '\n' (String.sub s 0 h) in
      let len =
        List.find_map
          (fun l ->
            match String.index_opt l ':' with
            | Some k when String.lowercase_ascii (String.trim (String.sub l 0 k)) = "content-length" ->
                int_of_string_opt (String.trim (String.sub l (k + 1) (String.length l - k - 1)))
            | _ -> None)
          headers
      in
      let len = Option.value len ~default:0 in
      if String.length s < h + 4 + len then None
      else begin
        let body = String.sub s (h + 4) len in
        Buffer.clear inbuf;
        Buffer.add_string inbuf (String.sub s (h + 4 + len) (String.length s - h - 4 - len));
        Some body
      end

let send v =
  let body = Json.to_string v in
  print_string (Printf.sprintf "Content-Length: %d\r\n\r\n%s" (String.length body) body);
  flush stdout

let respond id result = send (Json.Assoc [ ("jsonrpc", Json.String "2.0"); ("id", id); ("result", result) ])

let respond_error id code msg =
  send (Json.Assoc [ ("jsonrpc", Json.String "2.0"); ("id", id); ("error", Json.Assoc [ ("code", Json.Int code); ("message", Json.String msg) ]) ])

let notify meth params = send (Json.Assoc [ ("jsonrpc", Json.String "2.0"); ("method", Json.String meth); ("params", params) ])

(* ---- URI とパス ---- *)
let uri_to_path uri =
  let s = if String.length uri >= 7 && String.sub uri 0 7 = "file://" then String.sub uri 7 (String.length uri - 7) else uri in
  let b = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < String.length s do
    (if s.[!i] = '%' && !i + 2 < String.length s then
       match int_of_string_opt ("0x" ^ String.sub s (!i + 1) 2) with
       | Some c -> Buffer.add_char b (Char.chr c); i := !i + 2
       | None -> Buffer.add_char b '%'
     else Buffer.add_char b s.[!i]);
    incr i
  done;
  Buffer.contents b

let path_to_uri p =
  let b = Buffer.create (String.length p + 8) in
  Buffer.add_string b "file://";
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '/' | '-' | '_' | '.' | '~' -> Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    p;
  Buffer.contents b

(* パスを絶対パスにし、. と .. を取り除く *)
let normalize p =
  let p = if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p in
  let parts = List.fold_left (fun acc s -> match s with "" | "." -> acc | ".." -> (match acc with _ :: r -> r | [] -> []) | s -> s :: acc) [] (String.split_on_char '/' p) in
  "/" ^ String.concat "/" (List.rev parts)

(* ---- 位置 (バイト位置と、行と UTF-16 の列) ---- *)
let position_of text off =
  let off = max 0 (min off (String.length text)) in
  let line = ref 0 and start = ref 0 in
  String.iteri (fun i c -> if i < off && c = '\n' then (incr line; start := i + 1)) text;
  let col = ref 0 and i = ref !start in
  while !i < off do
    let d = String.get_utf_8_uchar text !i in
    let u = Uchar.to_int (Uchar.utf_decode_uchar d) in
    col := !col + (if u >= 0x10000 then 2 else 1);
    i := !i + max 1 (Uchar.utf_decode_length d)
  done;
  Json.Assoc [ ("line", Json.Int !line); ("character", Json.Int !col) ]

let offset_of text line character =
  let n = String.length text in
  let i = ref 0 and l = ref 0 in
  while !l < line && !i < n do
    if text.[!i] = '\n' then incr l;
    incr i
  done;
  let col = ref 0 in
  while !col < character && !i < n && text.[!i] <> '\n' do
    let d = String.get_utf_8_uchar text !i in
    let u = Uchar.to_int (Uchar.utf_decode_uchar d) in
    col := !col + (if u >= 0x10000 then 2 else 1);
    i := !i + max 1 (Uchar.utf_decode_length d)
  done;
  !i

(* off を含む名前のトークン (区切りでない文字の並び) の範囲 *)
let token_at text off =
  let n = String.length text in
  let delim i = Lexer.is_delim text i in
  if n = 0 then None
  else
    let off = min off n in
    let a = ref off in
    while !a > 0 && not (delim (!a - 1)) do decr a done;
    let b = ref off in
    while !b < n && not (delim !b) do incr b done;
    if !a = !b then None else Some (!a, !b)

let range text a b = Json.Assoc [ ("start", position_of text a); ("end", position_of text b) ]

let token_range text off =
  let e = match token_at text off with Some (_, e) when e > off -> e | _ -> min (String.length text) (off + 1) in
  range text off e

(* ---- 文書と検査の結果 ---- *)
type target = Local of string * int (* パス、位置 *) | Global of string | Prelude
let docs : (string, string) Hashtbl.t = Hashtbl.create 8 (* 開いている文書: パス -> 内容 *)
let dirty : (string, unit) Hashtbl.t = Hashtbl.create 8 (* 検査を待つ文書 *)

type unit_info = {
  files : (string * string * string) list; (* ソースの名前、パス、内容 *)
  refs : (string * int * string * target * Types.ty) list; (* パス、位置、書いた名前、指す先、型 *)
  locals : (string * int * string * Types.ty) list; (* パス、位置、名前、型 *)
  defs : (string * string * int) list; (* 完全な名前、パス、位置 *)
  report : (string * string) list; (* 完全な名前、型 *)
}

(* パス -> そのファイルを含む検査の単位の、最後に検査できた結果 *)
let units : (string, unit_info) Hashtbl.t = Hashtbl.create 8

(* 前回の診断を出したパス (消すため) *)
let published : (string, string list) Hashtbl.t = Hashtbl.create 8

let read_text path = match Hashtbl.find_opt docs path with Some t -> t | None -> try Driver.read_file path with Sys_error _ -> ""

(* ファイルのフォルダから上へ、proj.rncl か main.rncl のある最初のフォルダ *)
let find_project path =
  let rec up d =
    if Sys.file_exists (Filename.concat d "proj.rncl") || Sys.file_exists (Filename.concat d "main.rncl") then Some d
    else
      let p = Filename.dirname d in
      if p = d then None else up p
  in
  up (Filename.dirname path)

(* 検査の単位: (プロジェクトのフォルダか None, ソースの名前とパス) *)
let unit_of path =
  match find_project path with
  | Some dir -> (
      match Driver.project_files dir with
      | files when List.mem path (List.map normalize files) ->
          let rel p = let pre = dir ^ "/" in if String.length p > String.length pre && String.sub p 0 (String.length pre) = pre then String.sub p (String.length pre) (String.length p - String.length pre) else p in
          Ok (Some dir, List.map (fun f -> let f = normalize f in (rel f, f)) files)
      | _ -> Ok (None, [ (Filename.basename path, path) ])
      | exception Errors.Error (k, m, p) -> Error (k, m, p))
  | None -> Ok (None, [ (Filename.basename path, path) ])

let severity = function Errors.Warning -> 2 | _ -> 1

let diagnostic text kind (m : Msg.t) off =
  Json.Assoc
    [
      ("range", token_range text off);
      ("severity", Json.Int (severity kind));
      ("code", Json.String m.code);
      ("source", Json.String "rana");
      ("message", Json.String (Errors.kind_text kind ^ ": " ^ m.text));
    ]

let check_time = ref 0.0

(* path を含む単位を検査し、診断を出し、結果を覚える *)
let check path =
  let t0 = Unix.gettimeofday () in
  let diags : (string, Json.t list) Hashtbl.t = Hashtbl.create 4 in
  let add p d = Hashtbl.replace diags p (d :: Option.value (Hashtbl.find_opt diags p) ~default:[]) in
  let targets =
    match unit_of path with
    | Error (k, m, _) ->
        add path (diagnostic (read_text path) k m 0);
        [ path ]
    | Ok (dir, files) ->
        let files = List.map (fun (n, p) -> (n, p, read_text p)) files in
        let by_name n = List.find_map (fun (n', p, t) -> if n' = n then Some (p, t) else None) files in
        Extern.base_dir := (match dir with Some d -> d | None -> Filename.dirname path);
        Checker.recording := true;
        Checker.rec_refs := [];
        Checker.rec_locals := [];
        Checker.rec_defs := [];
        let sources = List.map (fun (n, _, t) -> (n, t)) files in
        let outcome =
          match
            match dir with
            | Some _ -> Driver.run_sources ~mode:Driver.Check sources
            | None -> Driver.run_sources ~mode:Driver.Check ~project_files:[] ~ignored_msg:Driver.file_project_msg ~single:true sources
          with
          | _ -> `Ok
          | exception Errors.Error (k, m, pos) -> `Err (k, m, pos)
          | exception Prims.Exit_code _ -> `Ok
          | exception (Stack_overflow | Out_of_memory) -> `Err (Errors.Runtime, Msg.p "R0001" "out of memory", None)
          | exception e -> `Err (Errors.Runtime, Msg.p "R0999" "internal error: %s" (Printexc.to_string e), None)
        in
        Checker.recording := false;
        let place (pos : Errors.pos) = Option.map (fun (p, t) -> (p, t, pos.off)) (by_name pos.src.name) in
        List.iter
          (fun (pos, m) -> match place pos with Some (p, t, off) -> add p (diagnostic t Errors.Warning m off) | None -> ())
          !Driver.warning_list;
        (match outcome with
        | `Ok -> ()
        | `Err (k, m, pos) -> (
            match Option.bind pos place with
            | Some (p, t, off) -> add p (diagnostic t k m off)
            | None -> add path (diagnostic (read_text path) k m 0)));
        (* 名前の記録 (構文エラーで何も読めなければ、前の結果を残す) *)
        let parsed = !Checker.rec_defs <> [] || !Checker.rec_refs <> [] in
        if parsed then begin
          let tr (pos : Errors.pos) = Option.map (fun (p, _, off) -> (p, off)) (place pos) in
          let info =
            {
              files;
              refs =
                List.filter_map
                  (fun (pos, n, tg, t) ->
                    let tg = match tg with Checker.TLocal lp -> Option.map (fun (p, o) -> Local (p, o)) (tr lp) | Checker.TGlobal f -> Some (Global f) | Checker.TPrelude _ -> Some Prelude in
                    match (tr pos, tg) with Some (p, off), Some tg -> Some (p, off, n, tg, t) | _ -> None)
                  !Checker.rec_refs;
              locals = List.filter_map (fun (pos, n, t) -> Option.map (fun (p, off) -> (p, off, n, t)) (tr pos)) !Checker.rec_locals;
              defs = List.rev (List.filter_map (fun (n, pos) -> Option.map (fun (p, off) -> (n, p, off)) (tr pos)) !Checker.rec_defs);
              report = List.rev !Checker.report;
            }
          in
          List.iter (fun (_, p, _) -> Hashtbl.replace units p info) files
        end;
        List.map (fun (_, p, _) -> p) files
  in
  (* 単位のすべてのファイルに出す (診断のないファイルは空にする)。前回出して今回は単位に入らないファイルも空にする *)
  let old = Option.value (Hashtbl.find_opt published path) ~default:[] in
  List.iter (fun p -> if not (List.mem p targets) then notify "textDocument/publishDiagnostics" (Json.Assoc [ ("uri", Json.String (path_to_uri p)); ("diagnostics", Json.List []) ])) old;
  Hashtbl.replace published path targets;
  List.iter
    (fun p ->
      let ds = List.rev (Option.value (Hashtbl.find_opt diags p) ~default:[]) in
      notify "textDocument/publishDiagnostics" (Json.Assoc [ ("uri", Json.String (path_to_uri p)); ("diagnostics", Json.List ds) ]))
    targets;
  check_time := Unix.gettimeofday () -. t0;
  if Sys.getenv_opt "RANA_LSP_LOG" <> None then Printf.eprintf "rana lsp: checked %s in %.0f ms\n%!" path (!check_time *. 1000.)
  ;
  if Sys.getenv_opt "RANA_LSP_LOG" = Some "2" then
    match Hashtbl.find_opt units path with
    | Some u -> List.iter (fun (p, o, n, _, _) -> Printf.eprintf "  ref %s:%d %s\n%!" (Filename.basename p) o n) u.refs
    | None -> ()

let check_dirty () =
  let ps = Hashtbl.fold (fun p () acc -> p :: acc) dirty [] in
  Hashtbl.reset dirty;
  List.iter check (List.sort compare ps)

(* ---- 初期環境の名前 ---- *)
let prelude_index =
  lazy
    (let docs = Hashtbl.create 256 in
     List.iter
       (fun (_, n, off, _) -> if not (Hashtbl.mem docs n) then Hashtbl.replace docs n (Tools.doc_above Prelude_src.text off))
       (Tools.prelude_defs Prelude_src.text);
     docs)

let prelude_names () =
  let h = Hashtbl.create 512 in
  (match !Checker.prelude_globals with
  | Some g -> Hashtbl.iter (fun n _ -> Hashtbl.replace h n ()) g
  | None -> Hashtbl.iter (fun n _ -> Hashtbl.replace h n ()) Checker.globals);
  List.iter (fun (n, _) -> Hashtbl.replace h n ()) (Prims.table @ !Prims.extra);
  Hashtbl.fold (fun n () acc -> if n = "" || n.[0] = '#' || n.[0] = '_' then acc else n :: acc) h [] |> List.sort compare

let prelude_type name =
  match Checker.prelude_type name with
  | Some t -> Some t
  | None -> (match Prims.find name with Some (sig_, _, _) -> Some (Types.show_type (Checker.prim_type name sig_)) | None -> None)

(* 式の中の束縛の、表示する名前。構文糖の展開で付けた名前 (# で始まる) は、ソースのその位置のトークンにする *)
let local_name p o n =
  if n = "" || n.[0] <> '#' then Some n
  else
    let t = read_text p in
    match token_at t o with
    | Some (a, b) when a = o && t.[a] <> '#' && t.[a] <> '%' -> Some (String.sub t a (b - a))
    | _ -> None

(* ---- hover と定義 ---- *)
type found = FLocal of string * int * string * Types.ty | FGlobal of string | FPrelude of string

(* 構文糖の展開で付けた名前 (#root. と #prelude. で始まる、書いた名前を言い換えたものは除く) *)
let generated n =
  let pre p = String.length n > String.length p && String.sub n 0 (String.length p) = p in
  n <> "" && n.[0] = '#' && not (pre "#root." || pre "#prelude.")

(* off のトークンが指すもの。同じ位置に構文糖の展開で入った参照もあるので、
   1. 書いた名前がトークンと同じ参照、2. その位置の式の中の束縛、3. その位置の名前空間の名前の定義、
   4. 展開で付けたのでない名前の参照 (#as の別名を通した名前など) の順に探す *)
let lookup path off =
  let text = read_text path in
  match (Hashtbl.find_opt units path, token_at text off) with
  | Some u, Some (a, b) -> (
      let tok = String.sub text a (b - a) in
      let here = List.filter (fun (p, o, _, _, _) -> p = path && o = a) u.refs in
      let of_ref (_, _, n, tg, t) =
        match tg with Local (lp, lo) -> FLocal (n, lo, lp, t) | Global full -> FGlobal full | Prelude -> FPrelude n
      in
      match List.find_opt (fun (_, _, n, _, _) -> n = tok) here with
      | Some r -> Some (u, of_ref r)
      | None -> (
          match List.find_opt (fun (p, o, n, _) -> p = path && o = a && local_name p o n = Some tok) u.locals with
          | Some (p, o, n, t) -> Some (u, FLocal (n, o, p, t))
          | None -> (
              match List.find_opt (fun (_, p, o) -> p = path && o = a) u.defs with
              | Some (full, _, _) -> Some (u, FGlobal full)
              | None -> (
                  match List.find_opt (fun (_, _, n, _, _) -> not (generated n)) here with
                  | Some r -> Some (u, of_ref r)
                  | None -> None))))
  | _ -> None

let code_block lines = "```rana\n" ^ String.concat "\n" lines ^ "\n```"

let hover path off =
  match lookup path off with
  | None -> Json.Null
  | Some (u, f) ->
      let sig_, docs =
        match f with
        | FLocal (n, o, p, t) -> ([ Option.value (local_name p o n) ~default:n ^ " : " ^ Types.show_type t ], [])
        | FGlobal full ->
            let ts = List.filter_map (fun (n, t) -> if n = full then Some (full ^ " : " ^ t) else None) u.report in
            let docs =
              match List.find_opt (fun (n, _, _) -> n = full) u.defs with
              | Some (_, p, o) -> Tools.doc_above (read_text p) o
              | None -> []
            in
            ((if ts = [] then [ full ] else ts), docs)
        | FPrelude n ->
            let t = match prelude_type n with Some t -> n ^ " : " ^ t | None -> n in
            ([ t ], Option.value (Hashtbl.find_opt (Lazy.force prelude_index) n) ~default:[])
      in
      let value = code_block sig_ ^ if docs = [] then "" else "\n\n" ^ String.concat "\n" docs in
      Json.Assoc [ ("contents", Json.Assoc [ ("kind", Json.String "markdown"); ("value", Json.String value) ]) ]

let location p off = let t = read_text p in Json.Assoc [ ("uri", Json.String (path_to_uri p)); ("range", token_range t off) ]

let definition path off =
  match lookup path off with
  | Some (_, FLocal (_, o, p, _)) -> location p o
  | Some (u, FGlobal full) -> (match List.find_opt (fun (n, _, _) -> n = full) u.defs with Some (_, p, o) -> location p o | None -> Json.Null)
  | Some (_, FPrelude _) | None -> Json.Null

(* ---- 補完 ---- *)

(* ソースの #as(名前空間 別名) の組 (別名, 名前空間) *)
let aliases text =
  let out = ref [] and i = ref 0 in
  let n = String.length text in
  while !i + 4 <= n do
    if String.sub text !i 4 = "#as(" then begin
      let j = match String.index_from_opt text !i ')' with Some j -> j | None -> n in
      (match List.filter (fun w -> w <> "") (String.split_on_char ' ' (String.map (fun c -> if c = '\n' || c = '\t' || c = '\r' then ' ' else c) (String.sub text (!i + 4) (j - !i - 4)))) with
      | [ target; alias ] -> out := (alias, target) :: !out
      | _ -> ());
      i := j
    end
    else incr i
  done;
  !out
let kind_function = 3 and kind_variable = 6 and kind_module = 9

let completion path off =
  let text = read_text path in
  (* 打っている途中の名前: 区切りの後ろからカーソルまで *)
  let a = ref (min off (String.length text)) in
  while !a > 0 && not (Lexer.is_delim text (!a - 1)) do decr a done;
  let prefix = String.sub text !a (min off (String.length text) - !a) in
  let edit_range = range text !a (min off (String.length text)) in
  let item ?detail ~kind label =
    Json.Assoc
      ([ ("label", Json.String label); ("kind", Json.Int kind); ("textEdit", Json.Assoc [ ("range", edit_range); ("newText", Json.String label) ]) ]
      @ match detail with Some d -> [ ("detail", Json.String d) ] | None -> [])
  in
  let u = Hashtbl.find_opt units path in
  let report_type full = match u with Some u -> List.find_map (fun (n, t) -> if n = full then Some t else None) u.report | None -> None in
  let user_defs = match u with Some u -> List.filter (fun (n, _, _) -> n <> "" && n.[0] <> '#') u.defs | None -> [] in
  (* カーソルを含むトップレベルの定義 (同じファイルで、位置がカーソルより前の最後の定義) *)
  let enclosing = List.fold_left (fun acc (n, p, o) -> if p = path && o <= off then (match acc with Some (_, o') when o' > o -> acc | _ -> Some (n, o)) else acc) None user_defs in
  let cur_path = match enclosing with Some (n, _) -> (match List.rev (String.split_on_char '.' n) with _ :: r -> List.rev r | [] -> []) | None -> [ "main" ] in
  let seen = Hashtbl.create 256 in
  let items = ref [] in
  let add ?detail ~kind label = if not (Hashtbl.mem seen label) then (Hashtbl.replace seen label (); items := item ?detail ~kind label :: !items) in
  let initial = prelude_names () in
  let is_lam t = String.length t >= 2 && String.sub t 0 2 = "->" in
  let kind_of t = match t with Some t when is_lam t -> kind_function | _ -> kind_variable in
  (match String.rindex_opt prefix '.' with
  | Some k ->
      (* 名前空間の中の名前: 完全な名前か、今の名前空間から見た名前 *)
      let q = String.sub prefix 0 (k + 1) in
      let starts s = String.length s > String.length q && String.sub s 0 (String.length q) = q in
      List.iter (fun n -> if starts n then let t = prelude_type n in add ?detail:t ~kind:(kind_of t) n) initial;
      (* #as の別名: 別名. を名前空間の完全な名前に置き換えて探し、別名の形で出す *)
      let first = match String.index_opt q '.' with Some k -> String.sub q 0 k | None -> q in
      List.iter
        (fun (alias, target) ->
          if alias = first then begin
            let tq = target ^ String.sub q (String.length alias) (String.length q - String.length alias) in
            let swap n = alias ^ String.sub n (String.length target) (String.length n - String.length target) in
            let tstarts s = String.length s > String.length tq && String.sub s 0 (String.length tq) = tq in
            List.iter (fun n -> if tstarts n then let t = prelude_type n in add ?detail:t ~kind:(kind_of t) (swap n)) initial;
            List.iter (fun (full, _, _) -> if tstarts full then let t = report_type full in add ?detail:t ~kind:(kind_of t) (swap full)) user_defs
          end)
        (aliases text);
      List.iter
        (fun (full, _, _) ->
          let segs = String.split_on_char '.' full in
          (* 今の名前空間とその外側からの相対の名前も候補にする *)
          let rec rels l = match l with [] -> [] | _ :: r -> String.concat "." l :: rels r in
          List.iter (fun r -> if starts r then let t = report_type full in add ?detail:t ~kind:(kind_of t) r) (rels segs))
        user_defs
  | None ->
      (match u with
      | Some u ->
          let start = match enclosing with Some (_, o) -> o | None -> 0 in
          List.iter
            (fun (p, o, n, t) ->
              if p = path && o >= start && o < off then
                match local_name p o n with Some n -> add ~detail:(Types.show_type t) ~kind:kind_variable n | None -> ())
            u.locals
      | None -> ());
      List.iter
        (fun (full, _, _) ->
          let segs = String.split_on_char '.' full in
          let rec drop pre l = match (pre, l) with x :: pr, y :: r when x = y -> drop pr r | _ -> l in
          (* 今の名前空間かその外側の名前は短い名前で、ほかは最初の名前空間の名前で *)
          let ns = match List.rev segs with _ :: r -> List.rev r | [] -> [] in
          let rec is_prefix a b = match (a, b) with [], _ -> true | x :: a, y :: b when x = y -> is_prefix a b | _ -> false in
          if is_prefix ns cur_path then (let t = report_type full in add ?detail:t ~kind:(kind_of t) (List.nth segs (List.length segs - 1)))
          else match drop cur_path segs with first :: _ :: _ -> add ~kind:kind_module first | _ -> ())
        user_defs;
      List.iter
        (fun n ->
          match String.index_opt n '.' with
          | Some k -> add ~kind:kind_module (String.sub n 0 k)
          | None -> let t = prelude_type n in add ?detail:t ~kind:(kind_of t) n)
        initial);
  Json.Assoc [ ("isIncomplete", Json.Bool false); ("items", Json.List (List.rev !items)) ]

(* ---- 整形 ---- *)
let formatting path =
  let text = read_text path in
  match Parser.parse_source ~single:true (Errors.make_source path text) with
  | exception Errors.Error _ -> Json.Null
  | _ ->
      let out = Fmt.format text in
      if out = text then Json.List []
      else
        Json.List [ Json.Assoc [ ("range", range text 0 (String.length text)); ("newText", Json.String out) ] ]

(* ---- メッセージの処理 ---- *)
let delay = ref 0.3
let shutdown = ref false

let text_doc_path params = uri_to_path (Option.value (Json.to_string_opt (Json.path params [ "textDocument"; "uri" ])) ~default:"") |> normalize

let pos_of params =
  let path = text_doc_path params in
  let l = Option.value (Json.to_int_opt (Json.path params [ "position"; "line" ])) ~default:0 in
  let c = Option.value (Json.to_int_opt (Json.path params [ "position"; "character" ])) ~default:0 in
  (path, offset_of (read_text path) l c)

let capabilities () =
  Json.Assoc
    [
      ( "capabilities",
        Json.Assoc
          [
            ("positionEncoding", Json.String "utf-16");
            ("textDocumentSync", Json.Assoc [ ("openClose", Json.Bool true); ("change", Json.Int 1); ("save", Json.Bool true) ]);
            ("hoverProvider", Json.Bool true);
            ("definitionProvider", Json.Bool true);
            ("completionProvider", Json.Assoc [ ("triggerCharacters", Json.List [ Json.String "." ]) ]);
            ("documentFormattingProvider", Json.Bool true);
          ] );
      ("serverInfo", Json.Assoc [ ("name", Json.String "rana"); ("version", Json.String Driver.version) ]);
    ]

let handle msg =
  let id = Json.member "id" msg and meth = Option.value (Json.to_string_opt (Json.member "method" msg)) ~default:"" in
  let params = Json.member "params" msg in
  let is_request = id <> Json.Null in
  match meth with
  | "initialize" -> respond id (capabilities ())
  | "initialized" -> ()
  | "shutdown" -> shutdown := true; respond id Json.Null
  | "exit" -> exit (if !shutdown then 0 else 1)
  | "textDocument/didOpen" ->
      let p = text_doc_path params in
      Hashtbl.replace docs p (Option.value (Json.to_string_opt (Json.path params [ "textDocument"; "text" ])) ~default:"");
      (* 開いたときはすぐに検査する *)
      Hashtbl.remove dirty p;
      check p
  | "textDocument/didChange" -> (
      let p = text_doc_path params in
      match Json.member "contentChanges" params with
      | Json.List changes -> (
          match List.rev changes with
          | last :: _ -> (match Json.to_string_opt (Json.member "text" last) with Some t -> Hashtbl.replace docs p t; Hashtbl.replace dirty p () | None -> ())
          | [] -> ())
      | _ -> ())
  | "textDocument/didSave" -> let p = text_doc_path params in Hashtbl.replace dirty p ()
  | "textDocument/didClose" ->
      let p = text_doc_path params in
      Hashtbl.remove docs p;
      Hashtbl.remove dirty p
  | "textDocument/hover" -> check_dirty (); let p, off = pos_of params in respond id (hover p off)
  | "textDocument/definition" -> check_dirty (); let p, off = pos_of params in respond id (definition p off)
  | "textDocument/completion" -> let p, off = pos_of params in respond id (completion p off)
  | "textDocument/formatting" -> let p = text_doc_path params in respond id (formatting p)
  | _ -> if is_request then respond_error id (-32601) ("method not found: " ^ meth)

let main args =
  (match args with
  | "--delay" :: v :: _ -> (match float_of_string_opt v with Some d -> delay := d | None -> ())
  | _ -> ());
  let rec loop () =
    (match take_message () with
    | Some body -> (
        match Json.parse body with
        | msg -> (try handle msg with Stack_overflow | Not_found | Invalid_argument _ | Failure _ as e -> if Json.member "id" msg <> Json.Null then respond_error (Json.member "id" msg) (-32603) (Printexc.to_string e))
        | exception Json.Parse_error m -> respond_error Json.Null (-32700) ("parse error: " ^ m))
    | None ->
        if !in_eof then exit (if !shutdown then 0 else 1);
        (* 検査を待つ文書があれば、delay 秒だけ次の入力を待つ。来なければ検査する *)
        if Hashtbl.length dirty > 0 then (if not (fill !delay) && not !in_eof then check_dirty ()) else ignore (fill (-1.0)));
    loop ()
  in
  loop ()
