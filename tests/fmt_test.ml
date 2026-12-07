(* Tests of rana fmt:
   1. formatting tests/fmt/*.rncl gives the .expected (default) and .nobreak (--no-break) files of the same name
   2. for every test source, example and the prelude, formatting keeps the syntax tree and formatting twice gives the same result (idempotent) *)
open Ranuncula

let read f = In_channel.with_open_bin f In_channel.input_all
let fails = ref 0
let total = ref 0
let report ok name msg = incr total; if not ok then (incr fails; Printf.printf "FAIL %s: %s\n" name msg)

(* compare syntax trees. Positions (pos) differ per source, so pairs pointing to each source's source are considered equal *)
let same_tree sa a sb b =
  let is_pos src v = Obj.is_block v && Obj.tag v = 0 && Obj.size v = 2 && Obj.field v 0 == Obj.repr src in
  let rec eq a b =
    if Obj.is_int a || Obj.is_int b then a == b
    else if is_pos sa a && is_pos sb b then true
    else
      let t = Obj.tag a in
      if t <> Obj.tag b then false
      else if t >= Obj.no_scan_tag then compare a b = 0
      else Obj.size a = Obj.size b && (let ok = ref true in for i = 0 to Obj.size a - 1 do if !ok && not (eq (Obj.field a i) (Obj.field b i)) then ok := false done; !ok)
  in
  eq (Obj.repr a) (Obj.repr b)

(* as rana fmt does, also read single-source mode (a binding sequence not wrapped in #ns) *)
let parse internal name text =
  let src = Errors.make_source name text in
  if internal then (src, Obj.repr (Parser.parse ~internal:true src)) else (src, Obj.repr (Parser.parse_source_full ~single:true src))

let skipped = ref 0

let check_source ?(internal = false) name text =
  match parse internal name text with
  | exception Errors.Error _ -> incr skipped (* tests of syntax errors are not formatted *)
  | sa, a ->
      List.iter
        (fun break ->
          let tag = name ^ if break then "" else " (--no-break)" in
          let out = Fmt.format ~break text in
          (match parse internal name out with
          | sb, b -> report (same_tree sa a sb b) tag "the syntax tree changed"
          | exception Errors.Error (k, m, p) -> report false tag ("the formatted result cannot be parsed: " ^ Errors.render k m p));
          report (Fmt.format ~break out = out) tag "not idempotent")
        [ true; false ]

let () =
  (* 0. check the comparison: different syntax trees are judged different *)
  List.iter
    (fun (a, b) ->
      let sa, ta = parse false "a" a and sb, tb = parse false "b" b in
      report (not (same_tree sa ta sb tb)) (a ^ " / " ^ b) "different syntax trees were judged the same")
    [ ("#ns(main main : 1)", "#ns(main main : 2)"); ("#ns(main main : f x y)", "#ns(main main : f (x y))");
      ("#ns(main main : #list(1 2))", "#ns(main main : #array(1 2))") ];
  (* 1. expected results *)
  let dir = "fmt" in
  Sys.readdir dir |> Array.to_list |> List.filter (fun f -> Filename.check_suffix f ".rncl") |> List.sort compare
  |> List.iter (fun f ->
         let base = Filename.concat dir (Filename.chop_suffix f ".rncl") in
         let text = read (base ^ ".rncl") in
         List.iter
           (fun (break, ext) ->
             if Sys.file_exists (base ^ ext) then begin
               let want = read (base ^ ext) and got = Fmt.format ~break text in
               report (got = want) (f ^ ext) (Printf.sprintf "\nexpected\n%sactual\n%s" want got)
             end)
           [ (true, ".expected"); (false, ".nobreak") ]);
  (* 2. syntax trees and idempotence *)
  let rncl d = try Sys.readdir d |> Array.to_list |> List.filter (fun f -> Filename.check_suffix f ".rncl") |> List.map (Filename.concat d) with Sys_error _ -> [] in
  let cases = rncl "cases" in
  let dirs = Sys.readdir "cases" |> Array.to_list |> List.map (Filename.concat "cases") |> List.filter Sys.is_directory in
  let files = cases @ List.concat_map rncl dirs @ rncl "fmt" @ rncl "../examples" @ rncl "../examples/sample" in
  List.iter (fun f -> check_source f (read f)) (List.sort compare files);
  check_source ~internal:true "prelude.rncl" Prelude_src.text;
  (* 3. code examples of the reference (docs/reference.typ). Fragments that cannot be parsed (parts of expressions etc.) are only counted *)
  let spec = String.split_on_char '\n' (read "../docs/reference.typ") in
  let blocks = ref [] and cur = ref None in
  List.iter
    (fun l ->
      if String.length l >= 3 && String.sub l 0 3 = "```" then
        match !cur with None -> cur := Some [] | Some ls -> blocks := String.concat "\n" (List.rev ls) :: !blocks; cur := None
      else match !cur with Some ls -> cur := Some (l :: ls) | None -> ())
    spec;
  let before = !skipped in
  List.iteri (fun i b -> check_source (Printf.sprintf "reference.typ example %d" (i + 1)) (b ^ "\n")) (List.rev !blocks);
  Printf.printf "fmt: %d reference examples (%d unparsable fragments skipped)\n" (List.length !blocks) (!skipped - before);
  Printf.printf "fmt: %d/%d passed (%d sources)\n" (!total - !fails) !total (List.length files + 1);
  if !fails > 0 then exit 1
