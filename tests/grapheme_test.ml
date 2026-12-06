(* D21: check grapheme splitting against every case of the official Unicode 18.0 test data GraphemeBreakTest.txt.
   Each line has the form "÷ 0020 × 0308 ÷", where ÷ marks a break and × marks no break. *)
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
        (* expected clusters: code point sequences separated by ÷ *)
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
          if !failed <= 20 then Printf.printf "FAIL line %d: %s\n" (ln + 1) (String.trim line)
        end
      end)
    lines;
  Printf.printf "GraphemeBreakTest: %d/%d passed\n" (!total - !failed) !total;
  if !failed > 0 then exit 1
