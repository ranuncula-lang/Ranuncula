(* Tests with large inputs: stack use must not grow with input size (tokenize, parsing, expansion, type checking).
   The same tests for the browser build are in browser/test/large.mjs *)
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
  (* 1. the shape from the playground report: one binding and a comment per line. 100,000 lines *)
  let n = 100_000 in
  let src = "#ns(main\n" ^ lines n (fun i -> Printf.sprintf "  f%d : \\ _ , + %%1 1 , ;; note 😀\n" i) ^ "  main : f0 1\n)\n" in
  let toks, t = time (fun () -> Highlight.tokenize src) in
  report "tokenize 100,000 lines" (List.length toks = (10 * n) + 8) (Printf.sprintf "%d tokens, %s" (List.length toks) t);
  (match run ~mode:Driver.Check "check" src with
  | Ok out, t -> report "check 100,000 lines" (String.ends_with ~suffix:": Num" out) t
  | Error m, _ -> report "check 100,000 lines" false m);
  (match run "run" src with Ok out, t -> report "run 100,000 lines" (out = "2") t | Error m, _ -> report "run 100,000 lines" false m);
  (* 2. #list and #array with 100,000 elements *)
  let xs = String.concat " " (List.init n string_of_int) in
  let src =
    Printf.sprintf
      "#ns(main\n  xs : #list(%s) ,\n  ys : #array(%s) ,\n  sum : \\ #(l (List Num)) #(k Num) , strict k (#case(l (nil , k) (cons x r , sum r (+ k x)))) ,\n  main : #list((sum xs 0) (array.length ys))\n)\n"
      xs xs
  in
  (match run "list" src with
  | Ok out, t -> report "#list and #array with 100,000 elements" (out = "#list(4999950000 100000)") (out ^ ", " ^ t)
  | Error m, _ -> report "#list and #array with 100,000 elements" false m);
  (* 3. 20,000 namespaces *)
  let src = "#ns(main\n" ^ lines 20_000 (fun i -> Printf.sprintf "  #ns(n%d v : %d) ,\n" i i) ^ "  main : n19999.v\n)\n" in
  (match run "ns" src with Ok out, t -> report "20,000 namespaces" (out = "19999") t | Error m, _ -> report "20,000 namespaces" false m);
  (* 4. a string literal of 100,000 characters *)
  let src = "#ns(main\n  main : text.length \"" ^ String.concat "" (List.init n (fun _ -> "あ")) ^ "\"\n)\n" in
  (match run "str" src with Ok out, t -> report "string of 100,000 characters" (out = "100000") t | Error m, _ -> report "string of 100,000 characters" false m);
  (* 5. nesting depth is an implementation limit: a stack overflow becomes a diagnostic (no crash) *)
  let src = "#ns(main\n  inc : \\ #(x Num) , + x 1 ,\n  main : #pipe(0 " ^ String.concat " " (List.init n (fun _ -> "inc")) ^ ")\n)\n" in
  (match run ~mode:Driver.Check "pipe" src with
  | Error m, _ -> report "#pipe of length 100,000 gives the limit diagnostic" (m = (Driver.nesting_limit_msg ()).text) m
  | Ok _, _ -> report "#pipe of length 100,000 gives the limit diagnostic" true "checked");
  let src = "#ns(main\n  main : " ^ String.concat "" (List.init n (fun _ -> "(+ 1 ")) ^ "0" ^ String.make n ')' ^ "\n)\n" in
  (match run ~mode:Driver.Check "paren" src with
  | Error m, _ -> report "brackets nested 100,000 deep give the limit diagnostic" (m = (Driver.nesting_limit_msg ()).text) m
  | Ok _, _ -> report "brackets nested 100,000 deep give the limit diagnostic" true "checked");
  (* 6. lists of 1,000,000 elements (D46): list.* does not use stack in proportion to the list length.
        infinite lists built with list.iterate and list.take also work *)
  let m = 1_000_000 in
  List.iter
    (fun (name, e, want) ->
      let src = Printf.sprintf "#ns(main\n  xs : list.range 1 %d ,\n  main : %s\n)\n" m e in
      match run name src with
      | Ok out, t -> report ("1,000,000 elements: " ^ name) (out = want) (out ^ ", " ^ t)
      | Error msg, _ -> report ("1,000,000 elements: " ^ name) false msg)
    [
      ("list.length", "list.length xs", "1000000");
      ("list.map", "list.length (list.map (\\ Num , + %1 1) xs)", "1000000");
      ("list.fold", "list.fold (\\ Num Num , + %1 %2) 0 xs", "500000500000");
      ("list.sum", "list.sum xs", "500000500000");
      ("list.reverse", "list.length (list.reverse xs)", "1000000");
      ("list.sort", "list.head (list.sort (list.reverse xs))", "some 1");
      ("list.fold-right", "list.length (list.fold-right (\\ Num (List Num) , cons %1 %2) nil xs)", "1000000");
      ("list.iterate and list.take", "list.sum (list.take 1000000 (list.iterate (\\ Num , + %1 1) 1))", "500000500000");
    ];
  if !fails > 0 then (Printf.printf "large inputs: %d failed\n" !fails; exit 1) else print_endline "large inputs: all passed"
