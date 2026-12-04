(* 乱数の生成器を、公開されている参照の値と比べる (仕様「乱数」)

   - xoshiro256**: 状態 {1, 2, 3, 4} から、参照の実装
     (https://prng.di.unimi.it/xoshiro256starstar.c) が出す最初の 10 個
   - SplitMix64: 種 0 の最初の値 0xe220a8397b1dcdaf (https://prng.di.unimi.it/splitmix64.c)
   - 種から状態を作る手順: random.seed-of 0 で作った状態に xoshiro256++ の出力関数を当てた値が、
     Rust の rand 0.10 の Xoshiro256PlusPlus::seed_from_u64(0) (同じ SplitMix64 の手順) の
     テストの値と一致すること *)
open Ranuncula

let fails = ref 0

let check name got expected =
  if got <> expected then begin
    incr fails;
    Printf.printf "NG %s: %s (期待 %s)\n" name (Printf.sprintf "%Lu" got) (Printf.sprintf "%Lu" expected)
  end

let u = Int64.of_string (* "0u..." で 64 ビット符号なしとして読む *)

let () =
  let star = List.map (fun s -> u ("0u" ^ s))
      [ "11520"; "0"; "1509978240"; "1215971899390074240"; "1216172134540287360"; "607988272756665600";
        "16172922978634559625"; "8476171486693032832"; "10595114339597558777"; "2904607092377533576" ] in
  let s = ref [| 1L; 2L; 3L; 4L |] in
  List.iteri (fun i e -> let v, s' = Xoshiro.next !s in s := s'; check (Printf.sprintf "xoshiro256** %d" i) v e) star;
  (* SplitMix64 *)
  let x = ref 0L in
  check "splitmix64 0" (Xoshiro.splitmix64 x) (u "0xe220a8397b1dcdaf");
  (* seed-of 0 + xoshiro256++ *)
  let plus = List.map (fun s -> u ("0u" ^ s))
      [ "5987356902031041503"; "7051070477665621255"; "6633766593972829180"; "211316841551650330";
        "9136120204379184874"; "379361710973160858"; "15813423377499357806"; "15596884590815070553";
        "5439680534584881407"; "1369371744833522710" ] in
  let st = Xoshiro.seed_of Z.zero in
  List.iteri
    (fun i e ->
      let r = Int64.add (Xoshiro.rotl (Int64.add st.(0) st.(3)) 23) st.(0) in
      let _, s' = Xoshiro.next st in
      Array.blit s' 0 st 0 4;
      check (Printf.sprintf "seed-of 0 / xoshiro256++ %d" i) r e)
    plus;
  (* 2^64 で割った余り: ~1 と 2^64 - 1 は同じ種 *)
  if Xoshiro.seed_of Z.minus_one <> Xoshiro.seed_of (Z.pred (Z.shift_left Z.one 64)) then (incr fails; print_endline "NG seed-of mod 2^64");
  if !fails = 0 then print_endline "random: 22/22 一致" else exit 1
