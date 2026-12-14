(* rana lsp: a Language Server Protocol server over standard input/output (a tool; outside the reference)

   Features: diagnostics (the code is the diagnostic's code), hover (type and ;;; docs), go to definition, completion, formatting (same as rana fmt).
   - If the folder of the opened file holds two or more sources that `rana <folder>` reads (the direct .rncl files whose names do not
     start with `_`) and the file is one of them, every source of the folder is checked as one program. Otherwise single-source mode.
   - Open documents use their unsaved content.
   - No checking while input keeps coming (check when no input arrives for delay seconds after the last change).
   Positions are UTF-8 code units if the client offers utf-8 in positionEncodings, otherwise UTF-16 code units (the LSP default). All strings are English (as in Rana itself) *)
open Ranuncula

(* ---- sending and receiving (Content-Length framing) ----
   C7: the input is kept in one byte buffer with a start and a stop; a message is taken by moving the start, and the
   search for the end of the headers resumes where it stopped, so receiving is linear in the size of the input *)
let buf = ref (Bytes.create 65536)
let bstart = ref 0 and bstop = ref 0 and scanned = ref 0
let in_eof = ref false

let append chunk n =
  if !bstop + n > Bytes.length !buf then begin
    let live = !bstop - !bstart in
    let nb = if live + n <= Bytes.length !buf / 2 then !buf else Bytes.create (max 65536 (2 * (live + n))) in
    Bytes.blit !buf !bstart nb 0 live;
    scanned := max 0 (!scanned - !bstart);
    bstart := 0;
    bstop := live;
    buf := nb
  end;
  Bytes.blit chunk 0 !buf !bstop n;
  bstop := !bstop + n

let fill timeout =
  (* wait up to timeout seconds and read what is available. true if something was read *)
  match Unix.select [ Unix.stdin ] [] [] timeout with
  | [], _, _ -> false
  | _ ->
      let chunk = Bytes.create 65536 in
      let n = try Unix.read Unix.stdin chunk 0 65536 with Unix.Unix_error (Unix.EINTR, _, _) -> -1 in
      if n = 0 then (in_eof := true; false) else (if n > 0 then append chunk n; n > 0)
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> false

(* take one message from the buffer if one is complete: `Body text, or `Bad reason for headers without a valid
   Content-Length (B3; the headers are dropped) *)
let take_message () =
  let b = !buf in
  let rec find_sep i =
    if i + 3 >= !bstop then None
    else if Bytes.get b i = '\r' && Bytes.get b (i + 1) = '\n' && Bytes.get b (i + 2) = '\r' && Bytes.get b (i + 3) = '\n' then Some i
    else find_sep (i + 1)
  in
  match find_sep (max !bstart !scanned) with
  | None ->
      scanned := max !bstart (!bstop - 3);
      None
  | Some h -> (
      scanned := h;
      let headers = String.split_on_char '\n' (Bytes.sub_string b !bstart (h - !bstart)) in
      let len =
        List.find_map
          (fun l ->
            match String.index_opt l ':' with
            | Some k when String.lowercase_ascii (String.trim (String.sub l 0 k)) = "content-length" ->
                let v = String.trim (String.sub l (k + 1) (String.length l - k - 1)) in
                Some (if v <> "" && String.for_all (fun c -> c >= '0' && c <= '9') v then int_of_string_opt v else None)
            | _ -> None)
          headers
      in
      match len with
      | None | Some None ->
          bstart := h + 4;
          scanned := !bstart;
          Some (`Bad "missing or invalid Content-Length")
      | Some (Some len) ->
          if !bstop - (h + 4) < len then None
          else begin
            let body = Bytes.sub_string b (h + 4) len in
            bstart := h + 4 + len;
            scanned := !bstart;
            Some (`Body body)
          end)

let send v =
  let body = Json.to_string v in
  print_string (Printf.sprintf "Content-Length: %d\r\n\r\n%s" (String.length body) body);
  flush stdout

let respond id result = send (Json.Assoc [ ("jsonrpc", Json.String "2.0"); ("id", id); ("result", result) ])

let respond_error id code msg =
  send (Json.Assoc [ ("jsonrpc", Json.String "2.0"); ("id", id); ("error", Json.Assoc [ ("code", Json.Int code); ("message", Json.String msg) ]) ])

let notify meth params = send (Json.Assoc [ ("jsonrpc", Json.String "2.0"); ("method", Json.String meth); ("params", params) ])

(* ---- URIs and paths ---- *)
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

(* make the path absolute and remove . and .. *)
let normalize p =
  let p = if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p in
  let parts = List.fold_left (fun acc s -> match s with "" | "." -> acc | ".." -> (match acc with _ :: r -> r | [] -> []) | s -> s :: acc) [] (String.split_on_char '/' p) in
  "/" ^ String.concat "/" (List.rev parts)

(* ---- positions (byte offsets, and lines with columns in the negotiated encoding) ---- *)

(* the position encoding negotiated at initialize: true for utf-8 (columns count bytes), false for utf-16 (the LSP default) *)
let utf8 = ref false

(* width of the character starting at byte i, in the negotiated column unit *)
let col_width u len = if !utf8 then len else if u >= 0x10000 then 2 else 1

let position_of text off =
  let off = max 0 (min off (String.length text)) in
  let line = ref 0 and start = ref 0 in
  String.iteri (fun i c -> if i < off && c = '\n' then (incr line; start := i + 1)) text;
  let col = ref 0 and i = ref !start in
  while !i < off do
    let d = String.get_utf_8_uchar text !i in
    let u = Uchar.to_int (Uchar.utf_decode_uchar d) and len = max 1 (Uchar.utf_decode_length d) in
    col := !col + col_width u len;
    i := !i + len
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
    let u = Uchar.to_int (Uchar.utf_decode_uchar d) and len = max 1 (Uchar.utf_decode_length d) in
    col := !col + col_width u len;
    i := !i + len
  done;
  !i

(* range of the name token (a run of non-delimiter characters) containing off *)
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

(* ---- documents and check results ---- *)
type target = Local of string * int (* path, offset *) | Global of string | Prelude
let docs : (string, string) Hashtbl.t = Hashtbl.create 8 (* open documents: path -> content *)
let dirty : (string, unit) Hashtbl.t = Hashtbl.create 8 (* documents waiting to be checked *)

type unit_info = {
  files : (string * string * string) list; (* source name, path, content *)
  refs : (string * int * string * target * Types.ty) list; (* path, offset, written name, target, type *)
  locals : (string * int * string * Types.ty) list; (* path, offset, name, type *)
  defs : (string * string * int) list; (* full name, path, offset *)
  report : (string * string) list; (* full name, type *)
}

(* path -> the last successful check result of the unit containing that file *)
let units : (string, unit_info) Hashtbl.t = Hashtbl.create 8

(* paths that got diagnostics last time (to clear them) *)
let published : (string, string list) Hashtbl.t = Hashtbl.create 8

let read_text path = match Hashtbl.find_opt docs path with Some t -> t | None -> try Driver.read_file path with Sys_error _ -> ""

(* check unit: (program folder or None, source names and paths) *)
let unit_of path =
  let dir = Filename.dirname path in
  match Driver.direct_rncl dir with
  | files when List.length files >= 2 && List.mem path (List.map normalize files) ->
      Ok (Some dir, List.map (fun f -> let f = normalize f in (Filename.basename f, f)) files)
  | _ -> Ok (None, [ (Filename.basename path, path) ])
  | exception Sys_error _ -> Ok (None, [ (Filename.basename path, path) ])

let severity = function Errors.Warning -> 2 | _ -> 1

let diagnostic text kind (m : Msg.t) off =
  Json.Assoc
    [
      ("range", token_range text off);
      ("severity", Json.Int (severity kind));
      ("code", Json.String m.code);
      ("source", Json.String "rana");
      ("message", Json.String (Errors.kind_text kind ^ ": " ^ Errors.safe ~keep_tab:false m.text));
    ]

let check_time = ref 0.0

(* check the unit containing path, publish diagnostics, and remember the result *)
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
        let all_files = ref files in
        let by_name n = List.find_map (fun (n', p, t) -> if n' = n then Some (p, t) else None) !all_files in
        Extern.base_dir := (match dir with Some d -> d | None -> Filename.dirname path);
        Driver.read_lib_file := (fun f -> match Hashtbl.find_opt docs (normalize f) with Some t -> t | None -> Driver.read_file f);
        Checker.recording := true;
        Checker.rec_refs := [];
        Checker.rec_locals := [];
        Checker.rec_defs := [];
        let sources = List.map (fun (n, _, t) -> (n, t)) files in
        let outcome =
          match
            match dir with
            | Some _ -> Driver.run_sources ~mode:Driver.Check sources
            | None -> Driver.run_sources ~mode:Driver.Check ~single:true sources
          with
          | _ -> `Ok
          | exception Errors.Error (k, m, pos) -> `Err (k, m, pos)
          | exception Prims.Exit_code _ -> `Ok
          | exception (Stack_overflow | Out_of_memory) -> `Err (Errors.Runtime, Msg.p "R0001" "out of memory", None)
          | exception e -> `Err (Errors.Runtime, Msg.p "R0999" "internal error: %s" (Printexc.to_string e), None)
        in
        Checker.recording := false;
        (* the files of the folders of `libs` are part of the unit: their diagnostics and names are reported too (A60) *)
        all_files :=
          files
          @ List.filter_map
              (fun (n, p) -> let p = normalize p in if List.exists (fun (_, q, _) -> q = p) files then None else Some (n, p, read_text p))
              !Driver.lib_files;
        let files = !all_files in
        let place (pos : Errors.pos) = Option.map (fun (p, t) -> (p, t, pos.off)) (by_name pos.src.name) in
        List.iter
          (fun (pos, m) -> match place pos with Some (p, t, off) -> add p (diagnostic t Errors.Warning m off) | None -> ())
          !Driver.warning_list;
        (match outcome with
        | `Ok -> ()
        | `Err (k, m, pos) -> (
            (* related positions of the error (N113) as relatedInformation *)
            let with_related d =
              match (d, !Errors.related) with
              | Json.Assoc fields, (_ :: _ as rel) ->
                  let infos =
                    List.filter_map
                      (fun (q, note) ->
                        Option.map
                          (fun (qp, qt, qoff) ->
                            Json.Assoc
                              [
                                ("location", Json.Assoc [ ("uri", Json.String (path_to_uri qp)); ("range", token_range qt qoff) ]);
                                ("message", Json.String (Errors.safe ~keep_tab:false note));
                              ])
                          (place q))
                      rel
                  in
                  Json.Assoc (fields @ [ ("relatedInformation", Json.List infos) ])
              | d, _ -> d
            in
            match Option.bind pos place with
            | Some (p, t, off) -> add p (with_related (diagnostic t k m off))
            | None -> add path (diagnostic (read_text path) k m 0)));
        (* name records (if nothing could be read because of a syntax error, keep the previous result) *)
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
              report =
                (let now = List.rev !Checker.report in
                 (* a check that stopped at an error has types only for the definitions checked before it; keep the previous types of the others *)
                 match (outcome, Hashtbl.find_opt units path) with
                 | `Err _, Some old -> now @ List.filter (fun (n, _) -> not (List.mem_assoc n now)) old.report
                 | _ -> now);
            }
          in
          List.iter (fun (_, p, _) -> Hashtbl.replace units p info) files
        end;
        List.map (fun (_, p, _) -> p) files
  in
  (* publish to every file of the unit (empty for files without diagnostics). Also clear files published last time that are no longer in the unit *)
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

(* ---- initial-environment names ---- *)
let prelude_index =
  lazy
    (let docs = Hashtbl.create 256 in
     List.iter
       (fun (_, n, off, _) -> if not (Hashtbl.mem docs n) then Hashtbl.replace docs n (Tools.doc_above Prelude_src.text off))
       (Tools.item_defs ~loose:[] (Syntax.parse ~internal:true (Errors.make_source "prelude.rncl" Prelude_src.text)));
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

(* display name of a binding inside an expression. Names given by sugar expansion (starting with #) become the token at that position in the source *)
let local_name p o n =
  if n = "" || n.[0] <> '#' then Some n
  else
    let t = read_text p in
    match token_at t o with
    | Some (a, b) when a = o && t.[a] <> '#' && t.[a] <> '%' -> Some (String.sub t a (b - a))
    | _ -> None

(* ---- hover and definition ---- *)
type found = FLocal of string * int * string * Types.ty | FGlobal of string | FPrelude of string

(* names given by sugar expansion (except those starting with #root. and #prelude., which restate a written name) *)
let generated n =
  let pre p = String.length n > String.length p && String.sub n 0 (String.length p) = p in
  n <> "" && n.[0] = '#' && not (pre "#root." || pre "#prelude.")

(* what the token at off refers to. References inserted by sugar expansion can share the position, so look in this order:
   1. a reference whose written name equals the token, 2. a binding inside an expression at that position, 3. a namespace name defined at that position,
   4. a reference to a name not given by expansion (such as a name through a namespace alias) *)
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
        | FLocal (n, o, p, t) -> ([ Option.value (local_name p o n) ~default:n ^ ": " ^ Types.show_type t ], [])
        | FGlobal full ->
            let ts = List.filter_map (fun (n, t) -> if n = full then Some (full ^ ": " ^ t) else None) u.report in
            let docs =
              match List.find_opt (fun (n, _, _) -> n = full) u.defs with
              | Some (_, p, o) -> Tools.doc_above (read_text p) o
              | None -> []
            in
            ((if ts = [] then [ full ] else ts), docs)
        | FPrelude n ->
            let t = match prelude_type n with Some t -> n ^ ": " ^ t | None -> n in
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

(* ---- completion ---- *)

(* pairs (alias, namespace) of namespace aliases `Alias: Full.Name,` in the source (A50). The text is cut at `,`, `{`, `}` and
   line breaks, comments are dropped, and each piece of the form `Upper: Upper.Name` is an alias *)
let aliases text =
  let is_upper_full s =
    s <> "" && List.for_all (fun w -> w <> "" && w.[0] >= 'A' && w.[0] <= 'Z' && String.for_all (fun c -> c = '-' || c = '_' || c = '?' || c = '!' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')) w) (String.split_on_char '.' s)
  in
  let drop_comment l = match String.index_opt l ';' with Some k -> String.sub l 0 k | None -> l in
  List.concat_map
    (fun l ->
      List.filter_map
        (fun piece ->
          match String.index_opt piece ':' with
          | Some k ->
              let a = String.trim (String.sub piece 0 k) and t = String.trim (String.sub piece (k + 1) (String.length piece - k - 1)) in
              if is_upper_full a && (not (String.contains a '.')) && is_upper_full t then Some (a, t) else None
          | None -> None)
        (String.split_on_char ',' (String.map (fun c -> if c = '{' || c = '}' || c = '\t' || c = '\r' then ',' else c) (drop_comment l))))
    (String.split_on_char '\n' text)

let kind_function = 3 and kind_variable = 6 and kind_module = 9

let completion path off =
  let text = read_text path in
  (* the name being typed: from after the delimiter to the cursor *)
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
  (* the top-level definition containing the cursor (the last definition in the same file positioned before the cursor) *)
  let enclosing = List.fold_left (fun acc (n, p, o) -> if p = path && o <= off then (match acc with Some (_, o') when o' > o -> acc | _ -> Some (n, o)) else acc) None user_defs in
  let cur_path = match enclosing with Some (n, _) -> (match List.rev (String.split_on_char '.' n) with _ :: r -> List.rev r | [] -> []) | None -> [ "main" ] in
  let seen = Hashtbl.create 256 in
  let items = ref [] in
  let add ?detail ~kind label = if not (Hashtbl.mem seen label) then (Hashtbl.replace seen label (); items := item ?detail ~kind label :: !items) in
  (* private names of the prelude (the last part starts with `_`) are not visible from programs *)
  let last n = match String.rindex_opt n '.' with Some k -> String.sub n (k + 1) (String.length n - k - 1) | None -> n in
  let initial = List.filter (fun n -> let l = last n in l = "" || l.[0] <> '_') (prelude_names ()) in
  let is_lam t = String.length t >= 2 && String.sub t 0 2 = "->" in
  let kind_of t = match t with Some t when is_lam t -> kind_function | _ -> kind_variable in
  (match String.rindex_opt prefix '.' with
  | Some k ->
      (* names inside namespaces: the full name or the name as seen from the current namespace *)
      let q = String.sub prefix 0 (k + 1) in
      let starts s = String.length s > String.length q && String.sub s 0 (String.length q) = q in
      List.iter (fun n -> if starts n then let t = prelude_type n in add ?detail:t ~kind:(kind_of t) n) initial;
      (* namespace aliases: search with alias. replaced by the namespace's full name, and show results in the alias form *)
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
          (* names relative to the current namespace and its outer namespaces are candidates too *)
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
          (* names of the current namespace or its outer ones by short name, others by the name of the first namespace *)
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

(* ---- formatting ---- *)
let formatting path =
  let text = read_text path in
  match Tools.parse_check path text with
  | exception Errors.Error _ -> Json.Null
  | _ ->
      let out = Fmt.format text in
      if out = text then Json.List []
      else
        Json.List [ Json.Assoc [ ("range", range text 0 (String.length text)); ("newText", Json.String out) ] ]

(* ---- code actions ---- *)

(* quickfix for E0119 (a missing `,`, A48): insert `,` where the diagnostic starts. The parser puts that position right after
   the item, before the line break that the next item starts on *)
let code_actions params =
  let uri = Json.path params [ "textDocument"; "uri" ] in
  let diags = match Json.path params [ "context"; "diagnostics" ] with Json.List l -> l | _ -> [] in
  Json.List
    (List.filter_map
       (fun d ->
         if Json.member "code" d <> Json.String "E0119" then None
         else
           let start = Json.path d [ "range"; "start" ] in
           let edit = Json.Assoc [ ("range", Json.Assoc [ ("start", start); ("end", start) ]); ("newText", Json.String ",") ] in
           let key = Option.value (Json.to_string_opt uri) ~default:"" in
           Some
             (Json.Assoc
                [
                  ("title", Json.String "Insert `,`");
                  ("kind", Json.String "quickfix");
                  ("diagnostics", Json.List [ d ]);
                  ("isPreferred", Json.Bool true);
                  ("edit", Json.Assoc [ ("changes", Json.Assoc [ (key, Json.List [ edit ]) ]) ]);
                ]))
       diags)

(* ---- message handling ---- *)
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
            ("positionEncoding", Json.String (if !utf8 then "utf-8" else "utf-16"));
            ("textDocumentSync", Json.Assoc [ ("openClose", Json.Bool true); ("change", Json.Int 1); ("save", Json.Bool true) ]);
            ("hoverProvider", Json.Bool true);
            ("definitionProvider", Json.Bool true);
            ("completionProvider", Json.Assoc [ ("triggerCharacters", Json.List [ Json.String "." ]) ]);
            ("documentFormattingProvider", Json.Bool true);
            ("codeActionProvider", Json.Assoc [ ("codeActionKinds", Json.List [ Json.String "quickfix" ]) ]);
          ] );
      ("serverInfo", Json.Assoc [ ("name", Json.String "rana"); ("version", Json.String Driver.version) ]);
    ]

let handle msg =
  let id = Json.member "id" msg and meth = Option.value (Json.to_string_opt (Json.member "method" msg)) ~default:"" in
  let params = Json.member "params" msg in
  let is_request = id <> Json.Null in
  match meth with
  | "initialize" ->
      (* positionEncoding: utf-8 if the client offers it, otherwise utf-16 (the LSP default) *)
      let offered = match Json.path params [ "capabilities"; "general"; "positionEncodings" ] with Json.List l -> List.filter_map Json.to_string_opt l | _ -> [] in
      utf8 := List.mem "utf-8" offered;
      respond id (capabilities ())
  | "initialized" -> ()
  | "shutdown" -> shutdown := true; respond id Json.Null
  | "exit" -> exit (if !shutdown then 0 else 1)
  | "textDocument/didOpen" ->
      let p = text_doc_path params in
      Hashtbl.replace docs p (Option.value (Json.to_string_opt (Json.path params [ "textDocument"; "text" ])) ~default:"");
      (* check right away when opened *)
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
  | "textDocument/completion" -> check_dirty (); let p, off = pos_of params in respond id (completion p off)
  | "textDocument/formatting" -> let p = text_doc_path params in respond id (formatting p)
  | "textDocument/codeAction" -> respond id (code_actions params)
  | _ -> if is_request then respond_error id (-32601) ("method not found: " ^ meth)

let main args =
  (match args with
  | "--delay" :: v :: _ -> (match float_of_string_opt v with Some d -> delay := d | None -> ())
  | _ -> ());
  let rec loop () =
    (match take_message () with
    | Some (`Bad m) -> respond_error Json.Null (-32700) ("parse error: " ^ m)
    | Some (`Body body) -> (
        (* B3: no message stops the server. A body that cannot be read is -32700, a failure while handling it -32603 *)
        match Json.parse body with
        | msg -> (
            try handle msg with
            | Exit -> raise Exit
            | e -> (
                let id = try Json.member "id" msg with _ -> Json.Null in
                try if id <> Json.Null then respond_error id (-32603) (Printexc.to_string e) with _ -> ()))
        | exception Json.Parse_error m -> respond_error Json.Null (-32700) ("parse error: " ^ m)
        | exception (Stack_overflow | Out_of_memory) -> respond_error Json.Null (-32700) "parse error: nested too deeply"
        | exception e -> respond_error Json.Null (-32700) ("parse error: " ^ Printexc.to_string e))
    | None ->
        if !in_eof then exit (if !shutdown then 0 else 1);
        (* if documents are waiting to be checked, wait delay seconds for further input. If none comes, check *)
        if Hashtbl.length dirty > 0 then (if not (fill !delay) && not !in_eof then check_dirty ()) else ignore (fill (-1.0)));
    loop ()
  in
  loop ()
