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
let nil_v = prim "nil" 2 (fun l -> force (arg l 0))
let cons_v h t = prim "cons" 2 (fun l -> apply (force (arg l 1)) [ h; t ])
(* Order の値 (lt eq gt の順のアームを受け取る) *)
let order_v k = prim (match k with 0 -> "lt" | 1 -> "eq" | _ -> "gt") 3 (fun l -> force (arg l k))

(* IEEE 754 の totalOrder (仕様「float.total-compare」) *)
let total_key x = let k = Int64.bits_of_float x in if Int64.compare k 0L < 0 then Int64.logxor k Int64.max_int else k

(* 最も近い整数に丸め、ちょうど中間は偶数へ (roundTiesToEven) *)
let round_even x =
  if Float.is_integer x || Float.is_nan x || Float.is_integer (x *. 0.0 +. 0.0) = false then x
  else
    let f = Float.floor x in
    let d = x -. f in
    let r = if d < 0.5 then f else if d > 0.5 then f +. 1.0 else if Float.rem f 2.0 = 0.0 then f else f +. 1.0 in
    if r = 0.0 then Float.copy_sign 0.0 x else r

let round_away x =
  if Float.is_integer x || Float.is_nan x || Float.is_integer (x *. 0.0 +. 0.0) = false then x
  else let r = Float.round x in if r = 0.0 then Float.copy_sign 0.0 x else r

let rec list_of_thunks = function [] -> nil_v | h :: t -> cons_v h (ready (list_of_thunks t))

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

(* 仕様「演算の規則」: a - |b| * floor(a / |b|) を IEEE 754 の演算で順に計算する *)
let float_mod a b =
  let m = Float.abs b in
  a -. (m *. Float.floor (a /. m))

(* 有限で 0 以上の値を、小数リテラルの形 (元の値に戻せる最短の桁数) で書く。指数表記は使わない *)
let float_repr x =
  if x = 0.0 then "0.0"
  else begin
    (* 最短の仮数を %.*e で求める: d.ddd e±XX *)
    let rec shortest p =
      let s = Printf.sprintf "%.*e" p x in
      if p >= 16 || float_of_string s = x then s else shortest (p + 1)
    in
    let s = shortest 0 in
    let k = String.index s 'e' in
    let mant = String.sub s 0 k and exp = int_of_string (String.sub s (k + 1) (String.length s - k - 1)) in
    let digits = String.concat "" (String.split_on_char '.' mant) in
    (* 末尾の 0 を除く (先頭の1桁は残す) *)
    let digits =
      let n = ref (String.length digits) in
      while !n > 1 && digits.[!n - 1] = '0' do decr n done;
      String.sub digits 0 !n
    in
    let len = String.length digits in
    let point = exp + 1 (* 小数点より前の桁数 *) in
    if point <= 0 then "0." ^ String.make (- point) '0' ^ digits
    else if point >= len then digits ^ String.make (point - len) '0' ^ ".0"
    else String.sub digits 0 point ^ "." ^ String.sub digits point (len - point)
  end

let float_text x =
  if Float.is_nan x then "nan"
  else if x = Float.infinity then "inf"
  else if x = Float.neg_infinity then "~inf"
  else if Float.sign_bit x then "~" ^ float_repr (Float.neg x)
  else float_repr x

let _utf8_length s =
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

(* 整数の形 ~?[0-9]+ と、小数の形 ~?[0-9]+.[0-9]+ (前後の空白は受け付けない) *)
let parse_number ~allow_float s =
  let n = String.length s in
  let i = if n > 0 && s.[0] = '~' then 1 else 0 in
  let is_d c = c >= '0' && c <= '9' in
  let rec digits j = if j < n && is_d s.[j] then digits (j + 1) else j in
  let j = digits i in
  if j = i then None
  else if j = n then
    let body = String.sub s i (n - i) in
    Some (`Int ((if i = 1 then "-" else "") ^ body))
  else if allow_float && s.[j] = '.' then
    let k = digits (j + 1) in
    if k = j + 1 || k <> n then None else Some (`Float (String.sub s i (n - i), i = 1))
  else None

let invalid_number () = err_v (ready (VText "invalid number"))

let text_to_int th =
  match parse_number ~allow_float:false (txt th) with
  | Some (`Int s) -> (match Int64.of_string_opt s with Some v -> ok_v (ready (VInt v)) | None -> invalid_number ())
  | _ -> invalid_number ()

let text_to_float th =
  match parse_number ~allow_float:true (txt th) with
  | Some (`Int s) -> (
      (* 整数の形: 先頭の - を含めてそのまま小数として読む *)
      match float_of_string_opt (s ^ ".0") with Some v -> ok_v (ready (VFloat v)) | None -> invalid_number ())
  | Some (`Float (body, neg)) -> (
      match float_of_string_opt body with
      | Some v -> ok_v (ready (VFloat (if neg then -.v else v)))
      | None -> invalid_number ())
  | None -> invalid_number ()

(* show の形式 (仕様「show の形式」) の補助 *)
let quote_text s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | c when Char.code c < 0x20 || Char.code c = 0x7F -> Buffer.add_string b (Printf.sprintf "\\u{%X}" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

(* 仕様「show の形式」の括弧の規則: show の結果を式として読んだとき、最上位が2つ以上の atom からなる
   関数適用なら括弧で囲む。最上位の atom の数を数える (文字列と括弧の中は1つの atom) *)
let show_field s =
  let n = String.length s in
  let atoms = ref 0 and i = ref 0 in
  while !i < n do
    if s.[!i] = ' ' then incr i
    else begin
      incr atoms;
      (* 1つの atom を読み飛ばす *)
      let depth = ref 0 and fin = ref false in
      while (not !fin) && !i < n do
        let c = s.[!i] in
        if c = '"' then begin
          incr i;
          while !i < n && s.[!i] <> '"' do if s.[!i] = '\\' then i := !i + 2 else incr i done;
          incr i
        end
        else if c = '(' then (incr depth; incr i)
        else if c = ')' then (decr depth; incr i)
        else if c = ' ' && !depth = 0 then fin := true
        else incr i
      done
    end
  done;
  if !atoms >= 2 then "(" ^ s ^ ")" else s

let in_range i n = Int64.compare i 0L >= 0 && Int64.compare i (Int64.of_int n) < 0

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
    ("int.div", ("-> Int Int Int", 2, ii (fun a b -> fst (euclid a b))));
    ("int.mod", ("-> Int Int Int", 2, ii (fun a b -> snd (euclid a b))));
    ( "int.checked-div",
      ( "-> Int Int (Result Int Text)", 2,
        bin (fun a b ->
            let b = int b in
            if b = 0L then err_v (ready (VText "division by zero")) else ok_v (ready (VInt (fst (euclid (int a) b))))) ) );
    ( "int.checked-mod",
      ( "-> Int Int (Result Int Text)", 2,
        bin (fun a b ->
            let b = int b in
            if b = 0L then err_v (ready (VText "division by zero")) else ok_v (ready (VInt (snd (euclid (int a) b))))) ) );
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
    ("text.length", ("-> Text Int", 1, fun l -> VInt (Int64.of_int (Grapheme.length (txt (arg l 0))))));
    ( "text.get",
      ( "-> Int Text (Maybe Text)", 2,
        bin (fun i t ->
            let i = int i and t = txt t in
            if Int64.compare i 0L < 0 || Int64.compare i (Int64.of_int max_int) > 0 then none_v
            else match Grapheme.nth t (Int64.to_int i) with Some g -> some_v (ready (VText g)) | None -> none_v) ) );
    ( "text.slice",
      ( "-> Int Int Text (Maybe Text)", 3,
        fun l ->
          let a = int (arg l 0) and b = int (arg l 1) and t = txt (arg l 2) in
          let fits x = Int64.compare x 0L >= 0 && Int64.compare x (Int64.of_int max_int) <= 0 in
          if not (fits a && fits b) then none_v
          else
            match Grapheme.slice t (Int64.to_int a) (Int64.to_int b) with
            | Some s -> some_v (ready (VText s))
            | None -> none_v ) );
    ( "text.code-points",
      ( "-> Text (List Int)", 1,
        fun l -> list_of_thunks (List.map (fun c -> ready (VInt (Int64.of_int c))) (Grapheme.code_points (txt (arg l 0)))) ) );
    ("text.to-int", ("-> Text (Result Int Text)", 1, fun l -> text_to_int (arg l 0)));
    ("text.to-float", ("-> Text (Result Float Text)", 1, fun l -> text_to_float (arg l 0)));
    ("text.eq", ("-> Text Text Bool", 2, cmp txt String.equal));
    ("text.lt", ("-> Text Text Bool", 2, cmp txt (fun a b -> String.compare a b < 0)));
    ("text.gt", ("-> Text Text Bool", 2, cmp txt (fun a b -> String.compare a b > 0)));
    ("text.le", ("-> Text Text Bool", 2, cmp txt (fun a b -> String.compare a b <= 0)));
    ("text.ge", ("-> Text Text Bool", 2, cmp txt (fun a b -> String.compare a b >= 0)));
    ("array.empty", ("Array a", 0, fun _ -> VArray [||]));
    ("array.push", ("-> a (Array a) (Array a)", 2, bin (fun x a -> VArray (Array.append (arr a) [| x |]))));
    ( "array.get",
      ( "-> Int (Array a) (Maybe a)", 2,
        bin (fun i a ->
            let i = int i and a = arr a in
            if in_range i (Array.length a) then some_v a.(Int64.to_int i) else none_v) ) );
    ( "array.set",
      ( "-> Int a (Array a) (Maybe (Array a))", 3,
        fun l ->
          let i = int (arg l 0) and a = arr (arg l 2) in
          if in_range i (Array.length a) then begin
            let a = Array.copy a in
            a.(Int64.to_int i) <- arg l 1;
            some_v (ready (VArray a))
          end
          else none_v ) );
    ( "float.total-compare",
      ( "-> Float Float Order", 2,
        bin (fun a b -> order_v (1 + compare (total_key (flt a)) (total_key (flt b)))) ) );
    ("math.sqrt", ("-> Float Float", 1, fun l -> VFloat (Float.sqrt (flt (arg l 0)))));
    ("math.exp", ("-> Float Float", 1, fun l -> VFloat (Float.exp (flt (arg l 0)))));
    ("math.log", ("-> Float Float", 1, fun l -> VFloat (Float.log (flt (arg l 0)))));
    ("math.sin", ("-> Float Float", 1, fun l -> VFloat (Float.sin (flt (arg l 0)))));
    ("math.cos", ("-> Float Float", 1, fun l -> VFloat (Float.cos (flt (arg l 0)))));
    ("math.tan", ("-> Float Float", 1, fun l -> VFloat (Float.tan (flt (arg l 0)))));
    ("math.floor", ("-> Float Float", 1, fun l -> VFloat (Float.floor (flt (arg l 0)))));
    ("math.ceil", ("-> Float Float", 1, fun l -> VFloat (Float.ceil (flt (arg l 0)))));
    ("math.round", ("-> Float Float", 1, fun l -> VFloat (round_even (flt (arg l 0)))));
    ("math.round-away", ("-> Float Float", 1, fun l -> VFloat (round_away (flt (arg l 0)))));
    (* 内部名: プレリュードの math.abs の Float の実装が使う *)
    ("#float.abs", ("-> Float Float", 1, fun l -> VFloat (Float.abs (flt (arg l 0)))));
    (* 内部名: プレリュードの show の実装だけが使う (利用者は #名前 を書けない) *)
    ("#text.quote", ("-> Text Text", 1, fun l -> VText (quote_text (txt (arg l 0)))));
    ("#show-field", ("-> Text Text", 1, fun l -> VText (show_field (txt (arg l 0)))));
    ("array.to-list", ("-> (Array a) (List a)", 1, fun l -> list_of_thunks (Array.to_list (arr (arg l 0)))));
    ("array.of-list", ("-> (List a) (Array a)", 1, fun l -> VArray (Array.of_list (list_items (arg l 0)))));
    ("array.length", ("-> (Array a) Int", 1, fun l -> VInt (Int64.of_int (Array.length (arr (arg l 0))))));
  ]

let find name = List.assoc_opt name table

let value name =
  match find name with
  | Some (_, 0, f) -> f []
  | Some (_, n, f) -> prim name n f
  | None -> raise Not_found
