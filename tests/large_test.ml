(* 大きな入力の試験: 入力の大きさに比例してスタックを使わないこと (tokenize、構文解析、展開、型検査)。
   ブラウザ版の同じ試験は browser/test/large.mjs *)
open Ranuncula

let fails = ref 0

let report name ok detail =
  if ok then Printf.printf "ok   %s (%s)\n%!" name detail
  else begin
    incr fails;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

let time f =
  let t = Unix.gettimeofday () in
  let r = f () in
  (r, Printf.sprintf "%.0fms" ((Unix.gettimeofday () -. t) *. 1000.))

let run ?(mode = Driver.Run) name src =
  match time (fun () -> Driver.run_sources ~mode [ ("main.rncl", src) ]) with
  | out, t -> (Ok out, t)
  | exception Errors.Error (_, msg, _) -> (Error (msg : Msg.t).text, name)

let lines n f = String.concat "" (List.init n f)

let () =
  (* 1. playground の報告の形: 1 行に束縛 1 つとコメント。10 万行 *)
  let n = 100_000 in
  let src = "#ns(main\n" ^ lines n (fun i -> Printf.sprintf "  f%d : \\ _ , + %%1 1 , ;; 注釈 😀\n" i) ^ "  main : f0 1\n)\n" in
  let toks, t = time (fun () -> Highlight.tokenize src) in
  report "tokenize 10 万行" (List.length toks = (10 * n) + 8) (Printf.sprintf "%d トークン、%s" (List.length toks) t);
  (match run ~mode:Driver.Check "check" src with
  | Ok out, t -> report "check 10 万行" (String.ends_with ~suffix:": Num" out) t
  | Error m, _ -> report "check 10 万行" false m);
  (match run "run" src with Ok out, t -> report "run 10 万行" (out = "2") t | Error m, _ -> report "run 10 万行" false m);
  (* 2. 10 万要素の #list と #array *)
  let xs = String.concat " " (List.init n string_of_int) in
  let src =
    Printf.sprintf
      "#ns(main\n  xs : #list(%s) ,\n  ys : #array(%s) ,\n  sum : \\ #(l (List Num)) #(k Num) , strict k (#case(l (nil , k) (cons x r , sum r (+ k x)))) ,\n  main : #list((sum xs 0) (array.length ys))\n)\n"
      xs xs
  in
  (match run "list" src with
  | Ok out, t -> report "#list と #array の 10 万要素" (out = "#list(4999950000 100000)") (out ^ "、" ^ t)
  | Error m, _ -> report "#list と #array の 10 万要素" false m);
  (* 3. 2 万個の名前空間 *)
  let src = "#ns(main\n" ^ lines 20_000 (fun i -> Printf.sprintf "  #ns(n%d v : %d) ,\n" i i) ^ "  main : n19999.v\n)\n" in
  (match run "ns" src with Ok out, t -> report "名前空間 2 万個" (out = "19999") t | Error m, _ -> report "名前空間 2 万個" false m);
  (* 4. 10 万文字の文字列リテラル *)
  let src = "#ns(main\n  main : text.length \"" ^ String.concat "" (List.init n (fun _ -> "あ")) ^ "\"\n)\n" in
  (match run "str" src with Ok out, t -> report "10 万文字の文字列" (out = "100000") t | Error m, _ -> report "10 万文字の文字列" false m);
  (* 5. 入れ子の深さは処理系の限界: スタックが溢れたら診断にする (落ちない) *)
  let src = "#ns(main\n  inc : \\ #(x Num) , + x 1 ,\n  main : #pipe(0 " ^ String.concat " " (List.init n (fun _ -> "inc")) ^ ")\n)\n" in
  (match run ~mode:Driver.Check "pipe" src with
  | Error m, _ -> report "長さ 10 万の #pipe は限界の診断" (m = (Driver.nesting_limit_msg ()).text) m
  | Ok _, _ -> report "長さ 10 万の #pipe は限界の診断" true "検査できた");
  let src = "#ns(main\n  main : " ^ String.concat "" (List.init n (fun _ -> "(+ 1 ")) ^ "0" ^ String.make n ')' ^ "\n)\n" in
  (match run ~mode:Driver.Check "paren" src with
  | Error m, _ -> report "入れ子 10 万段の括弧は限界の診断" (m = (Driver.nesting_limit_msg ()).text) m
  | Ok _, _ -> report "入れ子 10 万段の括弧は限界の診断" true "検査できた");
  (* 6. 100 万要素のリスト (D46): list.* はリストの長さに比例してスタックを使わない。
        list.iterate と list.take で作る無限のリストも動く *)
  let m = 1_000_000 in
  List.iter
    (fun (name, e, want) ->
      let src = Printf.sprintf "#ns(main\n  xs : list.range 1 %d ,\n  main : %s\n)\n" m e in
      match run name src with
      | Ok out, t -> report ("100 万要素の " ^ name) (out = want) (out ^ "、" ^ t)
      | Error msg, _ -> report ("100 万要素の " ^ name) false msg)
    [
      ("list.length", "list.length xs", "1000000");
      ("list.map", "list.length (list.map (\\ Num , + %1 1) xs)", "1000000");
      ("list.fold", "list.fold (\\ Num Num , + %1 %2) 0 xs", "500000500000");
      ("list.sum", "list.sum xs", "500000500000");
      ("list.reverse", "list.length (list.reverse xs)", "1000000");
      ("list.sort", "list.head (list.sort (list.reverse xs))", "some 1");
      ("list.fold-right", "list.length (list.fold-right (\\ Num (List Num) , cons %1 %2) nil xs)", "1000000");
      ("list.iterate と list.take", "list.sum (list.take 1000000 (list.iterate (\\ Num , + %1 1) 1))", "500000500000");
    ];
  if !fails > 0 then (Printf.printf "大きな入力: %d 件失敗\n" !fails; exit 1) else print_endline "大きな入力: すべて成功"
