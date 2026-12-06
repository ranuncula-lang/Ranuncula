(* List functions that do not use stack in proportion to the input size.

   In OCaml 4.14, List.map, List.append (@), List.concat etc. are not tail-recursive,
   so long lists (tokens or bindings of large sources) exhaust the stack.
   The browser build (wasm) has a small stack and overflowed on sources of a few thousand lines.
   The core (ranuncula) opens this module with -open and so replaces List and @ with these *)

module List = struct
  include Stdlib.List

  let map f l = rev (rev_map f l)

  let mapi f l =
    let rec go i acc = function [] -> rev acc | x :: r -> go (i + 1) (f i x :: acc) r in
    go 0 [] l

  let map2 f a b = rev (rev_map2 f a b)
  let append a b = match b with [] -> a | _ -> rev_append (rev a) b
  let concat ls = rev (fold_left (fun acc l -> rev_append l acc) [] ls)
  let flatten = concat
  let fold_right f l init = fold_left (fun acc x -> f x acc) init (rev l)

  let split l =
    let a, b = fold_left (fun (a, b) (x, y) -> (x :: a, y :: b)) ([], []) l in
    (rev a, rev b)

  let combine a b = rev (rev_map2 (fun x y -> (x, y)) a b)
  let remove_assoc k l = let rec go acc = function [] -> rev acc | (a, _) :: r when Stdlib.compare a k = 0 -> rev_append acc r | x :: r -> go (x :: acc) r in go [] l
  let remove_assq k l = let rec go acc = function [] -> rev acc | (a, _) :: r when a == k -> rev_append acc r | x :: r -> go (x :: acc) r in go [] l
end

let ( @ ) = List.append
