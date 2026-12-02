(* 処理系の private API (組み込み関数)

   型は Ranuncula の型の式で書き、使われた時点の型の環境で解釈する
   (Bool や Maybe はプレリュードで定義される)。
   直和型の値は Scott 符号化なので、OCaml 側でもアームを選ぶ関数として作る。 *)
open Runtime

let prim pname parity pfn = VPrim ({ pname; parity; pfn }, [])
let arg l i = List.nth l i

let true_v = prim "true" 2 (fun l -> force (arg l 0))
let false_v = prim "false" 2 (fun l -> force (arg l 1))
let none_v = prim "none" 2 (fun l -> force (arg l 0))
let some_v th = prim "some" 2 (fun l -> apply (force (arg l 1)) [ th ])
let ok_v th = prim "ok" 2 (fun l -> apply (force (arg l 0)) [ th ])
let err_v th = prim "err" 2 (fun l -> apply (force (arg l 1)) [ th ])
let boolean b = if b then true_v else false_v

let int th = match force th with VInt i -> i | _ -> Errors.runtime_err "内部エラー: Int ではありません"
let flt th = match force th with VFloat f -> f | _ -> Errors.runtime_err "内部エラー: Float ではありません"
let txt th = match force th with VText s -> s | _ -> Errors.runtime_err "内部エラー: Text ではありません"
let arr th = match force th with VArray a -> a | _ -> Errors.runtime_err "内部エラー: Array ではありません"

(* ---- Int (64bit、溢れは折り返し) ---- *)
let euclid a b =
  if b = 0L then (0L, 0L)
  else
    let r = Int64.rem a b in
    let r = if Int64.compare r 0L < 0 then (if Int64.compare b 0L > 0 then Int64.add r b else Int64.sub r b) else r in
    (Int64.div (Int64.sub a r) b, r)

let rec int_pow a e =
  if Int64.compare e 0L < 0 then 0L
  else if e = 0L then 1L
  else
    let h = int_pow a (Int64.shift_right_logical e 1) in
    let h2 = Int64.mul h h in
    if Int64.logand e 1L = 1L then Int64.mul h2 a else h2

let int_text i =
  if i = Int64.min_int then "~9223372036854775808"
  else if Int64.compare i 0L < 0 then "~" ^ Int64.to_string (Int64.neg i)
  else Int64.to_string i

let float_to_int x =
  if Float.is_nan x then 0L
  else if x >= 9.223372036854775807e18 then Int64.max_int
  else if x <= -9.223372036854775808e18 then Int64.min_int
  else Int64.of_float x

(* ---- Float ---- *)
let float_div a b =
  if b = 0.0 then
    if a = 0.0 || Float.is_nan a then Float.nan else Float.copy_sign Float.infinity a *. Float.copy_sign 1.0 b
  else a /. b

let float_mod a b =
  if b = 0.0 || Float.is_nan a || Float.is_nan b || Float.abs a = Float.infinity then Float.nan
  else
    let m = Float.abs b in
    a -. (m *. Float.floor (a /. m))

(* 読み戻すと同じ値になる最短の表記 *)
let roundtrip_fmt fmt x =
  let rec go p = let s = fmt p x in if p >= 17 || float_of_string s = x then s else go (p + 1) in
  go 0

let float_repr x =
  let ax = Float.abs x in
  if ax = 0.0 || (ax >= 1e-4 && ax < 1e16) then
    let s = roundtrip_fmt (fun p x -> Printf.sprintf "%.*f" p x) x in
    if String.contains s '.' then s else s ^ ".0"
  else roundtrip_fmt (fun p x -> Printf.sprintf "%.*e" p x) x |> fun s ->
    (* 1.0e+16 -> 1e+16 *)
    match String.index_opt s 'e' with
    | Some k ->
        let m = String.sub s 0 k and e = String.sub s k (String.length s - k) in
        let m = if String.contains m '.' then
            let m = ref m in
            while String.length !m > 0 && !m.[String.length !m - 1] = '0' do m := String.sub !m 0 (String.length !m - 1) done;
            if !m.[String.length !m - 1] = '.' then String.sub !m 0 (String.length !m - 1) else !m
          else m in
        m ^ e
    | None -> s

let float_text x =
  if Float.is_nan x then "nan"
  else if x = Float.infinity then "inf"
  else if x = Float.neg_infinity then "~inf"
  else if Float.sign_bit x then "~" ^ float_repr (Float.neg x)
  else float_repr x

let utf8_length s =
  let n = ref 0 in
  String.iter (fun c -> if Char.code c land 0xC0 <> 0x80 then incr n) s;
  !n

(* Scott 符号化のリストの要素 (サンク) を順に取り出す *)
let list_items th =
  let nil_arm = ready (VHit (0, [])) in
  let cons_arm = ready (prim "<cons>" 2 (fun l -> VHit (1, l))) in
  let rec go th acc =
    match apply (force th) [ nil_arm; cons_arm ] with
    | VHit (1, [ h; t ]) -> go t (h :: acc)
    | _ -> List.rev acc
  in
  go th []

let bin f = fun l -> f (arg l 0) (arg l 1)
let ii f = bin (fun a b -> VInt (f (int a) (int b)))
let ff f = bin (fun a b -> VFloat (f (flt a) (flt b)))
let cmp conv f = bin (fun a b -> boolean (f (conv a) (conv b)))

(* 名前: (型, 引数の数, 実装)。引数の数 0 は定数 (実装は引数を見ない) *)
let table : (string * (string * int * (thunk list -> value))) list =
  [
    ("int.add", ("-> Int Int Int", 2, ii Int64.add));
    ("int.sub", ("-> Int Int Int", 2, ii Int64.sub));
    ("int.mul", ("-> Int Int Int", 2, ii Int64.mul));
    ( "int.div",
      ( "-> Int Int (Result Int Text)", 2,
        bin (fun a b ->
            let b = int b in
            if b = 0L then err_v (ready (VText "division by zero"))
            else ok_v (ready (VInt (fst (euclid (int a) b))))) ) );
    ( "int.mod",
      ( "-> Int Int (Result Int Text)", 2,
        bin (fun a b ->
            let b = int b in
            if b = 0L then err_v (ready (VText "division by zero"))
            else ok_v (ready (VInt (snd (euclid (int a) b))))) ) );
    ("int.pow", ("-> Int Int Int", 2, ii int_pow));
    ("int.neg", ("-> Int Int", 1, fun l -> VInt (Int64.neg (int (arg l 0)))));
    ("int.eq", ("-> Int Int Bool", 2, cmp int (fun a b -> Int64.equal a b)));
    ("int.lt", ("-> Int Int Bool", 2, cmp int (fun a b -> Int64.compare a b < 0)));
    ("int.gt", ("-> Int Int Bool", 2, cmp int (fun a b -> Int64.compare a b > 0)));
    ("int.le", ("-> Int Int Bool", 2, cmp int (fun a b -> Int64.compare a b <= 0)));
    ("int.ge", ("-> Int Int Bool", 2, cmp int (fun a b -> Int64.compare a b >= 0)));
    ("int.to-text", ("-> Int Text", 1, fun l -> VText (int_text (int (arg l 0)))));
    ("int.to-float", ("-> Int Float", 1, fun l -> VFloat (Int64.to_float (int (arg l 0)))));
    ("float.add", ("-> Float Float Float", 2, ff ( +. )));
    ("float.sub", ("-> Float Float Float", 2, ff ( -. )));
    ("float.mul", ("-> Float Float Float", 2, ff ( *. )));
    ("float.div", ("-> Float Float Float", 2, ff float_div));
    ("float.mod", ("-> Float Float Float", 2, ff float_mod));
    ("float.pow", ("-> Float Float Float", 2, ff Float.pow));
    ("float.neg", ("-> Float Float", 1, fun l -> VFloat (Float.neg (flt (arg l 0)))));
    ("float.eq", ("-> Float Float Bool", 2, cmp flt (fun a b -> a = b)));
    ("float.lt", ("-> Float Float Bool", 2, cmp flt (fun a b -> a < b)));
    ("float.gt", ("-> Float Float Bool", 2, cmp flt (fun a b -> a > b)));
    ("float.le", ("-> Float Float Bool", 2, cmp flt (fun a b -> a <= b)));
    ("float.ge", ("-> Float Float Bool", 2, cmp flt (fun a b -> a >= b)));
    ("float.to-text", ("-> Float Text", 1, fun l -> VText (float_text (flt (arg l 0)))));
    ("float.to-int", ("-> Float Int", 1, fun l -> VInt (float_to_int (flt (arg l 0)))));
    ("float.nan", ("Float", 0, fun _ -> VFloat Float.nan));
    ("float.inf", ("Float", 0, fun _ -> VFloat Float.infinity));
    ("text.concat", ("-> Text Text Text", 2, bin (fun a b -> VText (txt a ^ txt b))));
    ("text.length", ("-> Text Int", 1, fun l -> VInt (Int64.of_int (utf8_length (txt (arg l 0))))));
    (* UTF-8 のバイト順はコードポイント順と一致する *)
    ("text.eq", ("-> Text Text Bool", 2, cmp txt String.equal));
    ("text.lt", ("-> Text Text Bool", 2, cmp txt (fun a b -> String.compare a b < 0)));
    ("text.gt", ("-> Text Text Bool", 2, cmp txt (fun a b -> String.compare a b > 0)));
    ("text.le", ("-> Text Text Bool", 2, cmp txt (fun a b -> String.compare a b <= 0)));
    ("text.ge", ("-> Text Text Bool", 2, cmp txt (fun a b -> String.compare a b >= 0)));
    ("array.empty", ("Array a", 0, fun _ -> VArray [||]));
    ("array.push", ("-> (Array a) a (Array a)", 2, bin (fun a x -> VArray (Array.append (arr a) [| x |]))));
    ( "array.get",
      ( "-> (Array a) Int (Maybe a)", 2,
        bin (fun a i ->
            let a = arr a and i = int i in
            if Int64.compare i 0L >= 0 && Int64.compare i (Int64.of_int (Array.length a)) < 0 then
              some_v a.(Int64.to_int i)
            else none_v) ) );
    ( "array.set",
      ( "-> (Array a) Int a (Array a)", 3,
        fun l ->
          let a = arr (arg l 0) and i = int (arg l 1) in
          let a = Array.copy a in
          if Int64.compare i 0L >= 0 && Int64.compare i (Int64.of_int (Array.length a)) < 0 then
            a.(Int64.to_int i) <- arg l 2;
          VArray a ) );
    ("array.of-list", ("-> (List a) (Array a)", 1, fun l -> VArray (Array.of_list (list_items (arg l 0)))));
    ("array.length", ("-> (Array a) Int", 1, fun l -> VInt (Int64.of_int (Array.length (arr (arg l 0))))));
  ]

let find name = List.assoc_opt name table

let value name =
  match find name with
  | Some (_, 0, f) -> f []
  | Some (_, n, f) -> prim name n f
  | None -> raise Not_found
