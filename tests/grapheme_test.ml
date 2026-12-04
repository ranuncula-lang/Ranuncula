(* D21: Unicode 18.0 の公式の試験データ GraphemeBreakTest.txt の全件で、書記素の分割を確かめる。
   各行は「÷ 0020 × 0308 ÷」の形で、÷ は分割する位置、× は分割しない位置を表す。 *)
open Ranuncula

let utf8 cps =
  let b = Buffer.create 16 in
  List.iter (fun cp -> Buffer.add_utf_8_uchar b (Uchar.of_int cp)) cps;
  Buffer.contents b

let () =
  let lines = In_channel.with_open_bin "unicode/GraphemeBreakTest.txt" In_channel.input_all |> String.split_on_char '\n' in
  let total = ref 0 and failed = ref 0 in
  List.iteri
    (fun ln line ->
      let body = match String.index_opt line '#' with Some i -> String.sub line 0 i | None -> line in
      let toks = String.split_on_char ' ' (String.trim body) |> List.filter (( <> ) "") in
      if toks <> [] then begin
        incr total;
        (* 期待するクラスタ: ÷ で区切ったコードポイントの並び *)
        let rec go toks cur acc =
          match toks with
          | [] -> List.rev (if cur = [] then acc else List.rev cur :: acc)
          | "÷" :: r -> go r [] (if cur = [] then acc else List.rev cur :: acc)
          | "×" :: r -> go r cur acc
          | h :: r -> go r (int_of_string ("0x" ^ h) :: cur) acc
        in
        let want = List.map utf8 (go toks [] []) in
        let s = String.concat "" want in
        let got = List.map (fun (a, b) -> String.sub s a (b - a)) (Grapheme.clusters s) in
        if got <> want then begin
          incr failed;
          if !failed <= 20 then Printf.printf "FAIL %d行目: %s\n" (ln + 1) (String.trim line)
        end
      end)
    lines;
  Printf.printf "GraphemeBreakTest: %d/%d passed\n" (!total - !failed) !total;
  if !failed > 0 then exit 1
