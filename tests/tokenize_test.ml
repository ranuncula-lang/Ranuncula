(* tokenize (src/highlight.ml) を tests/tokenize_cases.txt と照合する。ブラウザ版は browser/test/tokenize.mjs *)
open Ranuncula

(* <BOM> を U+FEFF に置き換える *)
let rec unbom s =
  match String.index_opt s '<' with
  | Some k when k + 5 <= String.length s && String.sub s k 5 = "<BOM>" ->
      String.sub s 0 k ^ "\xEF\xBB\xBF" ^ unbom (String.sub s (k + 5) (String.length s - k - 5))
  | _ -> s

let () =
  let lines = String.split_on_char '\n' (In_channel.with_open_bin "tokenize_cases.txt" In_channel.input_all) in
  let fails = ref 0 and total = ref 0 in
  let rec go = function
    | name :: src :: rest when String.length name > 3 && String.sub name 0 3 = "== " ->
        let want, rest =
          let rec take acc = function
            | l :: r when l <> "" && not (String.length l > 3 && String.sub l 0 3 = "== ") -> take (l :: acc) r
            | r -> (List.rev acc, r)
          in
          take [] rest
        in
        let src = unbom src in
        let got = List.map (fun (a, b, k) -> k ^ "\t" ^ String.sub src a (b - a)) (Highlight.tokenize src) in
        incr total;
        if got = want then Printf.printf "ok   %s\n" name
        else begin
          incr fails;
          Printf.printf "FAIL %s\n  期待 %s\n  実際 %s\n" name (String.concat " | " want) (String.concat " | " got)
        end;
        go rest
    | _ :: rest -> go rest
    | [] -> ()
  in
  go lines;
  Printf.printf "tokenize: %d/%d passed\n" (!total - !fails) !total;
  if !fails > 0 then exit 1
