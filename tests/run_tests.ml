(* Run tests/cases/*.rncl and compare with the `;; expect:` / `;; error:` on the first line.
   `;; error:` and `;; warning:` take a code (such as E0402; 0.27, D65) or a string contained in the text.
   Texts are English only (0.27.1) *)
open Ranuncula

let starts_with p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p

let contains sub s =
  let n = String.length sub and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  go 0

(* If path is a directory, every .rncl in it (except those starting with _) is read as a source.
   The expected result is written at the top of main.rncl *)
let run_case path =
  let read f = In_channel.with_open_bin f In_channel.input_all in
  let text0 = read (if Sys.is_directory path then Filename.concat path "main.rncl" else path) in
  let sources, text =
    if Sys.is_directory path then
      (* a directory is read as a project folder (reference "Sources to read") *)
      let srcs = try Driver.project_sources path with Errors.Error (k, m, p) -> [ ("#error", m.code ^ "\n" ^ Errors.render k m p) ] in
      (srcs, text0)
    else
      let t = read path in
      ([ (Filename.basename path, t) ], t)
  in
  (* #extern module files are relative to the project folder (cases for a single file) *)
  Extern.base_dir := (if Sys.is_directory path then path else Filename.dirname path);
  (* directive lines start with `;; ` or `;;; ` (both are comments; `;;; ` is read like `;; `).
     `;; expect: ` and `;; error: ` lines are normally on the first line. Tests that need code on line 1 (columns on line 1, etc.)
     may put them on later lines (the first one found is used) *)
  (* leading BOMs (any number) are removed only when reading directives (for the N45 tests) *)
  let rec strip_bom t = if starts_with "\xEF\xBB\xBF" t then strip_bom (String.sub t 3 (String.length t - 3)) else t in
  let lines = List.map (fun l -> if starts_with ";;; " l then String.sub l 1 (String.length l - 1) else l) (String.split_on_char '\n' (strip_bom text)) in
  let first =
    match List.find_opt (fun l -> starts_with ";; expect: " l || starts_with ";; error: " l) lines with Some l -> l | None -> List.hd lines
  in
  (* ;; mode: test runs as the test command, ;; mode: check as the check command *)
  let mode = if List.mem ";; mode: test" lines then Driver.Test else if List.mem ";; mode: check" lines then Driver.Check else Driver.Run in
  (* the ;; out: lines together are the expected multi-line output *)
  let outs =
    List.filter_map
      (fun l -> if starts_with ";; out: " l then Some (String.sub l 8 (String.length l - 8)) else None)
      lines
  in
  (* the ;; stdin: lines together are given as standard input. Io output is collected as the result *)
  (* ;; stdin-esc: is ;; stdin: allowing OCaml string escapes (\xff etc.; for input that is not valid UTF-8) *)
  let stdin_lines =
    List.filter_map
      (fun l ->
        if starts_with ";; stdin: " l then Some (String.sub l 10 (String.length l - 10))
        else if starts_with ";; stdin-esc: " l then Some (Scanf.unescaped (String.sub l 14 (String.length l - 14)))
        else None)
      lines
  in
  (* ;; stdin-noeol adds no line break after the last line *)
  let noeol = List.mem ";; stdin-noeol" lines in
  Prims.set_input (String.concat "\n" stdin_lines ^ if stdin_lines = [] || noeol then "" else "\n");
  (* ;; args: lines are program arguments (space-separated; OCaml string escapes such as \xff allowed) *)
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
  let show = function Ok s -> "output " ^ s | Error (_, e) -> "error " ^ e in
  (* compare the code if it is a code (such as E0402); otherwise check that the text contains it *)
  let is_code w = String.length w = 5 && String.contains "EWR" w.[0] && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub w 1 4) in
  let matches want (code, text) = if is_code want then want = code else contains want text in
  (* a line starting with ;; warning: requires a warning containing that string *)
  let want_warnings =
    List.filter_map
      (fun l -> if starts_with ";; warning: " l then Some (String.sub l 12 (String.length l - 12)) else None)
      lines
  in
  let warns = !Driver.warnings in
  let warn_pairs = List.map2 (fun (_, (m : Msg.t)) w -> (m.code, w)) !Driver.warning_list warns in
  let missing = List.filter (fun w -> not (List.exists (matches w) warn_pairs)) want_warnings in
  let no_warning = List.exists (fun l -> l = ";; no-warning") lines in
  if no_warning && warns <> [] then (false, "expected no warnings but got: " ^ String.concat " / " warns)
  else if missing <> [] then
    (false, Printf.sprintf "warning %s was not reported (reported: %s)" (String.concat ", " missing) (String.concat " / " warns))
  else if outs <> [] then
    let want = String.concat "\n" outs in
    (result = Ok want, Printf.sprintf "expected\n%s\nactual\n%s" want (show result))
  else if starts_with ";; expect: " first then
    let want = String.sub first 11 (String.length first - 11) in
    (result = Ok want, Printf.sprintf "expected %s / actual %s" want (show result))
  else if starts_with ";; error: " first then
    let want = String.sub first 10 (String.length first - 10) in
    (* `;; note: text` lines: the rendered error also contains these notes (N121) *)
    let notes = List.filter_map (fun l -> if starts_with ";; note: " l then Some (": note: " ^ String.sub l 9 (String.length l - 9)) else None) lines in
    let has e sub = let n = String.length sub in let rec go i = i + n <= String.length e && (String.sub e i n = sub || go (i + 1)) in go 0 in
    ( (match result with Error e -> matches want e && List.for_all (has (snd e)) notes | Ok _ -> false),
      Printf.sprintf "expected error %s%s / actual %s" want (String.concat "" (List.map (fun n -> " and" ^ n) notes)) (show result) )
  else (false, "no ;; expect: or ;; error: (or ;; out: lines) on the first line")

let () =
  Driver.setup_memory ();
  (* names and values that are not valid UTF-8 (for v17_io_*_invalid_utf8). Rana programs cannot create them, so they are prepared here *)
  Unix.putenv "RANA_TEST_BAD_UTF8" "a\xffb";
  let bad = "bad_utf8_dir" in
  (try Unix.mkdir bad 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  close_out (open_out (Filename.concat bad "x\xff.txt"));
  (* a symbolic link with a valid UTF-8 name whose target name is invalid (for the N60 io.real-path test) *)
  (try Unix.unlink "bad_utf8_link" with Unix.Unix_error _ -> ());
  Unix.symlink (Filename.concat bad "x\xff.txt") "bad_utf8_link";
  (* a symbolic link pointing to glob_fixture itself (for the N65 io.glob test) *)
  (try Unix.unlink "cases/glob_fixture/loop" with Unix.Unix_error _ -> ());
  Unix.symlink "." "cases/glob_fixture/loop";
  (* a folder starting with . (N63; dune does not copy such folders, so it is created here) *)
  (try Unix.mkdir "cases/glob_fixture/.hdir" 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  Out_channel.with_open_bin "cases/glob_fixture/.hdir/x.txt" (fun oc -> output_string oc "x\n");
  let dir = "cases" in
  let files = Sys.readdir dir |> Array.to_list |> List.filter (fun f -> Filename.check_suffix f ".rncl" || Sys.file_exists (Filename.concat (Filename.concat dir f) "main.rncl")) |> List.sort compare in
  (* an optional argument keeps only the cases whose names start with it *)
  let files = if Array.length Sys.argv > 1 then List.filter (fun f -> starts_with Sys.argv.(1) f) files else files in
  let failed = ref 0 in
  List.iter
    (fun f ->
      let ok, msg = run_case (Filename.concat dir f) in
      if ok then Printf.printf "ok   %s\n" f
      else (incr failed; Printf.printf "FAIL %s\n     %s\n" f msg))
    files;
  Printf.printf "%d/%d passed\n" (List.length files - !failed) (List.length files);
  if !failed > 0 then exit 1
