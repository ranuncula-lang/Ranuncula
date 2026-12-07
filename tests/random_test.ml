(* Compare the random number generator with published reference values (reference "Random numbers")

   - xoshiro256**: from state {1, 2, 3, 4}, the first 10 values output by the reference implementation
     (https://prng.di.unimi.it/xoshiro256starstar.c)
   - SplitMix64: the first value for seed 0 is 0xe220a8397b1dcdaf (https://prng.di.unimi.it/splitmix64.c)
   - building the state from a seed: applying the xoshiro256++ output function to the state made by random.seed-of 0
     matches the test values of Xoshiro256PlusPlus::seed_from_u64(0) in Rust's rand 0.10
     (which uses the same SplitMix64 procedure) *)
open Ranuncula

let fails = ref 0

let check name got expected =
  if got <> expected then begin
    incr fails;
    Printf.printf "NG %s: %s (expected %s)\n" name (Printf.sprintf "%Lu" got) (Printf.sprintf "%Lu" expected)
  end

let u = Int64.of_string (* "0u..." reads it as unsigned 64-bit *)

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
  (* modulo 2^64: ~1 and 2^64 - 1 are the same seed *)
  if Xoshiro.seed_of Z.minus_one <> Xoshiro.seed_of (Z.pred (Z.shift_left Z.one 64)) then (incr fails; print_endline "NG seed-of mod 2^64");
  if !fails = 0 then print_endline "random: 22/22 match" else exit 1
