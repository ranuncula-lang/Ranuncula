(* rana fmt の試験:
   1. tests/fmt/*.rncl を整形した結果が、同じ名前の .expected (既定) と .nobreak (--no-break) に一致する
   2. 試験のソース、例、プレリュードのすべてで、整形しても構文木が変わらず、2 回整形しても同じ (冪等) *)
open Ranuncula

let read f = In_channel.with_open_bin f In_channel.input_all
let fails = ref 0
let total = ref 0
let report ok name msg = incr total; if not ok then (incr fails; Printf.printf "FAIL %s: %s\n" name msg)

(* 構文木を比べる。位置 (pos) はソースごとに違うので、そのソースの source を指す 2 つ組は等しいとみなす *)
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

(* rana fmt と同じく、単独のソースのモード (#ns で包まない束縛の並び) も読む *)
let parse internal name text =
  let src = Errors.make_source name text in
  if internal then (src, Obj.repr (Parser.parse ~internal:true src)) else (src, Obj.repr (Parser.parse_source_full ~single:true src))

let skipped = ref 0

let check_source ?(internal = false) name text =
  match parse internal name text with
  | exception Errors.Error _ -> incr skipped (* 構文エラーの試験は整形の対象にならない *)
  | sa, a ->
      List.iter
        (fun break ->
          let tag = name ^ if break then "" else " (--no-break)" in
          let out = Fmt.format ~break text in
          (match parse internal name out with
          | sb, b -> report (same_tree sa a sb b) tag "構文木が変わりました"
          | exception Errors.Error (k, m, p) -> report false tag ("整形の結果が読めません: " ^ Errors.render k m p));
          report (Fmt.format ~break out = out) tag "冪等ではありません")
        [ true; false ]

let () =
  (* 0. 比べ方の確かめ: 違う構文木は違うと判定する *)
  List.iter
    (fun (a, b) ->
      let sa, ta = parse false "a" a and sb, tb = parse false "b" b in
      report (not (same_tree sa ta sb tb)) (a ^ " / " ^ b) "違う構文木を同じと判定しました")
    [ ("#ns(main main : 1)", "#ns(main main : 2)"); ("#ns(main main : f x y)", "#ns(main main : f (x y))");
      ("#ns(main main : #list(1 2))", "#ns(main main : #array(1 2))") ];
  (* 1. 期待する結果 *)
  let dir = "fmt" in
  Sys.readdir dir |> Array.to_list |> List.filter (fun f -> Filename.check_suffix f ".rncl") |> List.sort compare
  |> List.iter (fun f ->
         let base = Filename.concat dir (Filename.chop_suffix f ".rncl") in
         let text = read (base ^ ".rncl") in
         List.iter
           (fun (break, ext) ->
             if Sys.file_exists (base ^ ext) then begin
               let want = read (base ^ ext) and got = Fmt.format ~break text in
               report (got = want) (f ^ ext) (Printf.sprintf "\n期待\n%s実際\n%s" want got)
             end)
           [ (true, ".expected"); (false, ".nobreak") ]);
  (* 2. 構文木と冪等 *)
  let rncl d = try Sys.readdir d |> Array.to_list |> List.filter (fun f -> Filename.check_suffix f ".rncl") |> List.map (Filename.concat d) with Sys_error _ -> [] in
  let cases = rncl "cases" in
  let dirs = Sys.readdir "cases" |> Array.to_list |> List.map (Filename.concat "cases") |> List.filter Sys.is_directory in
  let files = cases @ List.concat_map rncl dirs @ rncl "fmt" @ rncl "../examples" @ rncl "../examples/sample" in
  List.iter (fun f -> check_source f (read f)) (List.sort compare files);
  check_source ~internal:true "prelude.rncl" Prelude_src.text;
  (* 3. 仕様 (docs/spec.typ) のコードの例。読めない断片 (式の一部など) は数えるだけ *)
  let spec = String.split_on_char '\n' (read "../docs/spec.typ") in
  let blocks = ref [] and cur = ref None in
  List.iter
    (fun l ->
      if String.length l >= 3 && String.sub l 0 3 = "```" then
        match !cur with None -> cur := Some [] | Some ls -> blocks := String.concat "\n" (List.rev ls) :: !blocks; cur := None
      else match !cur with Some ls -> cur := Some (l :: ls) | None -> ())
    spec;
  let before = !skipped in
  List.iteri (fun i b -> check_source (Printf.sprintf "spec.typ の例 %d" (i + 1)) (b ^ "\n")) (List.rev !blocks);
  Printf.printf "fmt: 仕様の例 %d 個 (読めない断片 %d 個は対象外)\n" (List.length !blocks) (!skipped - before);
  Printf.printf "fmt: %d/%d passed (ソース %d 個)\n" (!total - !fails) !total (List.length files + 1);
  if !fails > 0 then exit 1
