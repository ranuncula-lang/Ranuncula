(* Tests of rana lsp: send requests over standard input/output and check responses and notifications
   (initialization, diagnostics, hover, go to definition, completion, formatting, exit) *)
let rana = "../bin/rana.exe"
let fails = ref 0
let total = ref 0

let report name ok detail =
  incr total;
  if not ok then incr fails;
  Printf.printf "%s %s%s\n%!" (if ok then "ok  " else "FAIL") name (if ok then "" else " (" ^ detail ^ ")")

(* create the test files in a temporary folder *)
let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "rana_lsp_test_%d" (Unix.getpid ()))

let write rel text =
  let p = Filename.concat dir rel in
  let rec mk d = if not (Sys.file_exists d) then (mk (Filename.dirname d); Sys.mkdir d 0o755) in
  mk (Filename.dirname p);
  Out_channel.with_open_bin p (fun oc -> output_string oc text);
  p

let main_src =
  "#ns(main\n\
  \  #as(geo g) ,\n\
  \  ;;; the entry point\n\
  \  main : #case((some (g.area (g.sq 3))) (some n , + n (helper 1)) (none , 0)) ,\n\
  \  helper : \\ Num ,\n\
  \    total : + %1 1 ,\n\
  \    * total 2\n\
   )\n"

let geo_src = "#ns(geo\n  ;;; a square\n  sq : \\ Num , %1 ,\n  ;;; area of a square\n  area : \\ Num , * %1 %1\n)\n"

(* ---- sending and receiving ---- *)
(* a server process; start_server starts a new session (the tests use several, one per position encoding) *)
let to_srv = ref stdout and from_srv = ref stdin

let start_server () =
  let r1, w1 = Unix.pipe () and r2, w2 = Unix.pipe () in
  let _ = Unix.create_process rana [| rana; "lsp"; "--delay"; "0" |] r1 w2 Unix.stderr in
  Unix.close r1; Unix.close w2;
  to_srv := Unix.out_channel_of_descr w1;
  from_srv := Unix.in_channel_of_descr r2

let send v =
  let body = Json.to_string v in
  output_string !to_srv (Printf.sprintf "Content-Length: %d\r\n\r\n%s" (String.length body) body);
  flush !to_srv

let recv () =
  let rec headers len =
    let l = String.trim (input_line !from_srv) in
    if l = "" then len
    else match String.split_on_char ':' l with [ k; v ] when String.lowercase_ascii k = "content-length" -> headers (int_of_string (String.trim v)) | _ -> headers len
  in
  let n = headers 0 in
  Json.parse (really_input_string !from_srv n)

let notes : Json.t list ref = ref []

let request id meth params =
  send (Json.Assoc [ ("jsonrpc", Json.String "2.0"); ("id", Json.Int id); ("method", Json.String meth); ("params", params) ]);
  let rec wait () = let m = recv () in if Json.member "id" m = Json.Int id then m else (notes := m :: !notes; wait ()) in
  wait ()

let notify meth params = send (Json.Assoc [ ("jsonrpc", Json.String "2.0"); ("method", Json.String meth); ("params", params) ])

(* wait for the diagnostics notification for uri *)
let diagnostics_for uri =
  let is_for m = Json.member "method" m = Json.String "textDocument/publishDiagnostics" && Json.path m [ "params"; "uri" ] = Json.String uri in
  let rec wait () =
    match List.find_opt is_for (List.rev !notes) with
    | Some m -> notes := List.filter (fun x -> x != m) !notes; (match Json.path m [ "params"; "diagnostics" ] with Json.List l -> l | _ -> [])
    | None -> notes := recv () :: !notes; wait ()
  in
  wait ()

let uri p = "file://" ^ p
let doc u = Json.Assoc [ ("uri", Json.String u) ]
let at u l c = Json.Assoc [ ("textDocument", doc u); ("position", Json.Assoc [ ("line", Json.Int l); ("character", Json.Int c) ]) ]
let open_doc u text = notify "textDocument/didOpen" (Json.Assoc [ ("textDocument", Json.Assoc [ ("uri", Json.String u); ("languageId", Json.String "rana"); ("version", Json.Int 1); ("text", Json.String text) ]) ])
let change u v text = notify "textDocument/didChange" (Json.Assoc [ ("textDocument", Json.Assoc [ ("uri", Json.String u); ("version", Json.Int v) ]); ("contentChanges", Json.List [ Json.Assoc [ ("text", Json.String text) ] ]) ])
let result m = Json.member "result" m
let str v = Option.value (Json.to_string_opt v) ~default:""
let hover_text m = str (Json.path m [ "result"; "contents"; "value" ])
let contains s sub = let n = String.length sub in let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in go 0
let def_at m = (str (Json.path m [ "result"; "uri" ]), Json.to_int_opt (Json.path m [ "result"; "range"; "start"; "line" ]), Json.to_int_opt (Json.path m [ "result"; "range"; "start"; "character" ]))
let labels m = match Json.path m [ "result"; "items" ] with Json.List l -> List.map (fun i -> (str (Json.member "label" i), str (Json.member "detail" i))) l | _ -> []

(* ---- positions in lines with emoji, full-width characters and characters outside the BMP ---- *)

(* line 0 a comment, line 1-3 definitions, line 4 main. 😀 and 𝒳 are outside the BMP (4 bytes, 2 UTF-16 units), 全 and 角 are full-width (3 bytes, 1 unit) *)
let uni_src body = ";; 😀 全角 𝒳\na😀 : 1 ,\n全角 : \"😀𝒳\" ,\nf : \\ Num , 全 : %1 , 𝒳 : 全 , + 𝒳 a😀 ,\nmain : + (f (text.length 全角)) " ^ body ^ "\n"

(* a new session that offers offered as positionEncodings; c (utf-8 column, utf-16 column) picks the column for the negotiated encoding *)
let unicode_session ~id offered =
  start_server ();
  let enc = if List.mem "utf-8" offered then "utf-8" else "utf-16" in
  let c (b8, b16) = if enc = "utf-8" then b8 else b16 in
  let name s = Printf.sprintf "%s (%s)" s enc in
  let caps = Json.Assoc [ ("general", Json.Assoc [ ("positionEncodings", Json.List (List.map (fun e -> Json.String e) offered)) ]) ] in
  let r = request id "initialize" (Json.Assoc [ ("capabilities", caps) ]) in
  report (name "initialize: positionEncoding") (Json.path r [ "result"; "capabilities"; "positionEncoding" ] = Json.String enc) (Json.to_string r);
  notify "initialized" (Json.Assoc []);
  let u = uri (write (Printf.sprintf "uni_%s/u.rncl" enc) (uni_src "0")) in
  open_doc u (uni_src "0");
  report (name "unicode: no diagnostics") (diagnostics_for u = []) "";
  (* hover on a😀 in line 3 (after 全, 𝒳 and %1) *)
  let h = hover_text (request (id + 1) "textDocument/hover" (at u 3 (c (43, 35)))) in
  report (name "unicode: hover after non-ASCII characters") (contains h "a😀 : Num") h;
  (* the use of 𝒳 in line 3 goes to its binding in the same line *)
  let rd = def_at (request (id + 2) "textDocument/definition" (at u 3 (c (38, 32)))) in
  report (name "unicode: definition in the same line") (rd = (u, Some 3, Some (c (23, 21)))) "";
  let rd = def_at (request (id + 3) "textDocument/definition" (at u 4 25)) in
  report (name "unicode: definition of a full-width name") (rd = (u, Some 2, Some 0)) "";
  (* diagnostic: nothing in line 4 *)
  change u 2 (uni_src "nothing");
  let d = diagnostics_for u in
  let range_is d (l1, c1) (l2, c2) =
    Json.path d [ "range"; "start" ] = Json.Assoc [ ("line", Json.Int l1); ("character", Json.Int c1) ]
    && Json.path d [ "range"; "end" ] = Json.Assoc [ ("line", Json.Int l2); ("character", Json.Int c2) ]
  in
  report (name "unicode: diagnostic range") (List.exists (fun d -> range_is d (4, c (34, 30)) (4, c (41, 37))) d) (Json.to_string (Json.List d));
  (* completion: the cursor right after a😀 at the end of the line; the edit replaces a😀 *)
  let typing = String.concat "\n" (List.filteri (fun i _ -> i < 4) (String.split_on_char '\n' (uni_src ""))) ^ "\nmain : + (text.length 全角) a😀" in
  change u 3 typing;
  let m = request (id + 4) "textDocument/completion" (at u 4 (c (35, 29))) in
  let items = match Json.path m [ "result"; "items" ] with Json.List l -> l | _ -> [] in
  let it = List.find_opt (fun i -> str (Json.member "label" i) = "a😀") items in
  report (name "unicode: completion and its edit range")
    (match it with Some i -> range_is (Json.member "textEdit" i) (4, c (30, 26)) (4, c (35, 29)) | None -> false)
    (Json.to_string m);
  (* formatting: the edit covers the whole document; the last line has no line break *)
  let ugly = "main  :  (text.length  \"全角😀\")" in
  change u 4 ugly;
  let r = request (id + 5) "textDocument/formatting" (Json.Assoc [ ("textDocument", doc u) ]) in
  report (name "unicode: formatting range and text")
    (match result r with
    | Json.List [ e ] -> range_is e (0, 0) (0, c (36, 30)) && str (Json.member "newText" e) = "main : (text.length \"全角😀\")\n"
    | _ -> false)
    (Json.to_string r);
  ignore (request (id + 6) "shutdown" Json.Null);
  notify "exit" Json.Null;
  ignore (Unix.wait ())

let () =
  start_server ();
  let main_p = write "proj/main.rncl" main_src and geo_p = write "proj/geo.rncl" geo_src in
  let single_p = write "single/a.rncl" "x : 1 ,\nmain : + x 1\n" in
  let mu = uri main_p and gu = uri geo_p and su = uri single_p in
  (* initialization *)
  let r = request 1 "initialize" (Json.Assoc [ ("capabilities", Json.Assoc []) ]) in
  let caps = Json.path r [ "result"; "capabilities" ] in
  report "initialize: has hover, definition, completion and formatting"
    (List.for_all (fun k -> Json.member k caps <> Json.Null) [ "hoverProvider"; "definitionProvider"; "completionProvider"; "documentFormattingProvider" ])
    (Json.to_string r);
  report "initialize: positionEncoding is utf-16 when the client offers none" (Json.path caps [ "positionEncoding" ] = Json.String "utf-16") (Json.to_string r);
  report "initialize: serverInfo name" (Json.path r [ "result"; "serverInfo"; "name" ] = Json.String "rana") (Json.to_string r);
  notify "initialized" (Json.Assoc []);
  (* diagnostics: opening a project file checks every file of the project *)
  open_doc mu main_src;
  let dm = diagnostics_for mu and dg = diagnostics_for gu in
  report "diagnostics: project without errors" (dm = [] && dg = []) (Json.to_string (Json.List (dm @ dg)));
  (* unsaved changes are checked too. The code is in code *)
  let before_body = String.sub main_src 0 (String.index main_src '*') in
  change mu 2 (before_body ^ "* total nothing\n)\n");
  let d = diagnostics_for mu in
  let code_of d = str (Json.member "code" d) in
  report "diagnostics: error in unsaved change has code E0447" (List.exists (fun d -> code_of d = "E0447") d) (Json.to_string (Json.List d));
  report "diagnostics: position (nothing on line 7)"
    (List.exists (fun d -> Json.path d [ "range"; "start"; "line" ] = Json.Int 6 && Json.path d [ "range"; "start"; "character" ] = Json.Int 12) d)
    (Json.to_string (Json.List d));
  ignore (diagnostics_for gu);
  change mu 3 main_src;
  report "diagnostics: cleared after the fix" (diagnostics_for mu = []) "";
  ignore (diagnostics_for gu);
  (* warnings carry codes too. Single-source mode *)
  open_doc su "not : \\ Bool , %1 ,\nmain : not true\n";
  let d = diagnostics_for su in
  report "diagnostics: warning W0004 in a single source (severity 2)"
    (List.exists (fun d -> code_of d = "W0004" && Json.member "severity" d = Json.Int 2) d)
    (Json.to_string (Json.List d));
  (* hover *)
  let h = hover_text (request 2 "textDocument/hover" (at mu 3 27)) in
  report "hover: type and docs of a name through an #as alias" (contains h "geo.area : -> Num Num" && contains h "area of a square") h;
  let h = hover_text (request 3 "textDocument/hover" (at mu 6 6)) in
  report "hover: type of a binding inside an expression" (contains h "total : Num") h;
  let h = hover_text (request 4 "textDocument/hover" (at mu 3 52)) in
  report "hover: pattern variable" (contains h "n : Num") h;
  let h = hover_text (request 5 "textDocument/hover" (at mu 3 2)) in
  report "hover: type and ;;; docs of a defined name" (contains h "main.main : Num" && contains h "the entry point") h;
  let h = hover_text (request 6 "textDocument/hover" (at mu 3 50)) in
  report "hover: initial-environment name" (contains h "+ : -> a a a") h;
  (* go to definition *)
  let rd = def_at (request 7 "textDocument/definition" (at mu 3 33)) in
  report "definition: namespace name in another file (through an #as alias)" (rd = (gu, Some 2, Some 2)) "";
  let rd = def_at (request 8 "textDocument/definition" (at mu 3 58)) in
  report "definition: name in the same namespace" (rd = (mu, Some 4, Some 2)) "";
  let rd = def_at (request 9 "textDocument/definition" (at mu 6 6)) in
  report "definition: binding inside an expression" (rd = (mu, Some 5, Some 4)) "";
  let rd = def_at (request 10 "textDocument/definition" (at mu 3 52)) in
  report "definition: pattern variable" (rd = (mu, Some 3, Some 46)) "";
  report "definition: null for an initial-environment name" (result (request 11 "textDocument/definition" (at mu 3 50)) = Json.Null) "";
  (* completion *)
  let typing = before_body ^ "list.ma\n)\n" in
  change mu 4 typing;
  let ls = labels (request 12 "textDocument/completion" (at mu 6 11)) in
  report "completion: list. lists list.* with types" (List.mem ("list.map", "-> (-> a b) (List a) (List b)") ls && List.for_all (fun (l, _) -> String.length l > 5 && String.sub l 0 5 = "list.") ls) (String.concat " " (List.map fst ls));
  let ls = labels (request 13 "textDocument/completion" (at mu 6 4)) in
  report "completion: names visible at the position (local bindings, same namespace, initial environment, namespaces)"
    (List.mem_assoc "total" ls && List.mem_assoc "helper" ls && List.mem_assoc "list" ls && List.mem_assoc "geo" ls && List.mem ("not", "-> Bool Bool") ls)
    (String.concat " " (List.map fst ls));
  let ls = labels (request 14 "textDocument/completion" (at mu 3 24)) in
  report "completion: #as alias g." (List.mem ("g.area", "-> Num Num") ls && List.mem_assoc "g.sq" ls) (String.concat " " (List.map fst ls));
  change mu 5 main_src;
  (* formatting *)
  let ugly = "x  :   1 ,\nmain :  (+ x  1)\n" in
  change su 2 ugly;
  let r = request 15 "textDocument/formatting" (Json.Assoc [ ("textDocument", doc su); ("options", Json.Assoc [ ("tabSize", Json.Int 2); ("insertSpaces", Json.Bool true) ]) ]) in
  let edits = match result r with Json.List l -> l | _ -> [] in
  report "formatting: same result as rana fmt"
    (match edits with [ e ] -> str (Json.member "newText" e) = "x : 1 ,\nmain : (+ x 1)\n" | _ -> false)
    (Json.to_string r);
  report "formatting: null on a syntax error" (change su 3 "main : (1"; result (request 16 "textDocument/formatting" (Json.Assoc [ ("textDocument", doc su) ])) = Json.Null) "";
  (* project detection: a folder with main.rncl (without #project) is a project of the .rncl files directly in it.
     A file not among the files the project loads is checked alone in single-source mode *)
  let sub = uri (write "proj/sub/x.rncl" "main : + y 1 ,\ny : 2\n") in
  open_doc sub "main : + y 1 ,\ny : 2\n";
  report "project: a file in a subfolder is not loaded by the project, so it is a single source" (diagnostics_for sub = []) "";
  let h = hover_text (request 30 "textDocument/hover" (at sub 0 9)) in
  report "project: hover in that single source" (contains h "main.y : Num") h;
  let pa = write "proj2/a.rncl" "#ns(main\n  main : 1\n)\n" in
  let _ = write "proj2/proj.rncl" "#project((sources \"a.rncl\"))\n" in
  let pb = write "proj2/b.rncl" "main : + z 1 ,\nz : 2\n" in
  open_doc (uri pb) "main : + z 1 ,\nz : 2\n";
  report "project: a file not listed in #project sources is a single source" (diagnostics_for (uri pb) = []) "";
  open_doc (uri pa) "#ns(main\n  main : 1\n)\n";
  report "project: a listed file is checked in project mode (single-source bindings there are an error)"
    (diagnostics_for (uri pa) = [] && (change (uri pa) 2 "main : 1\n"; diagnostics_for (uri pa) <> []))
    "";
  (* unknown requests are errors; exit *)
  report "unknown request gives -32601" (Json.path (request 17 "foo/bar" Json.Null) [ "error"; "code" ] = Json.Int (-32601)) "";
  report "shutdown" (result (request 18 "shutdown" Json.Null) = Json.Null) "";
  notify "exit" Json.Null;
  let _, st = Unix.wait () in
  report "exit gives exit code 0" (st = Unix.WEXITED 0) "";
  unicode_session ~id:100 [ "utf-8"; "utf-16" ];
  unicode_session ~id:200 [ "utf-16" ];
  Printf.printf "lsp: %d/%d passed\n" (!total - !fails) !total;
  if !fails > 0 then exit 1
