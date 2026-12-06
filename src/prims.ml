(* 処理系の private API (組み込み関数)

   型は Ranuncula の型の式で書き、使われた時点の型の環境で解釈する
   (Bool や Maybe はプレリュードで定義される)。
   直和型の値は Scott 符号化なので、OCaml 側でもアームを選ぶ関数として作る。 *)
open Runtime

let prim ?(strict = true) pname parity pfn =
  VPrim ({ pname; parity; pstrict = (if strict then List.init parity Fun.id else []); pfn }, [])

let arg l i = List.nth l i

(* 直和型の値は Scott 符号化: n 個のアームを受け取り、k 番目のアームにフィールドを渡す関数 *)
let cons_code = App (Ref (0, 1), [ Ref (1, 0); Ref (1, 1) ])

(* 本体の式は (k, フィールドの数) ごとに共有する (リストの節ごとに作らない) *)
let ctor_codes : (int * int, code) Hashtbl.t = Hashtbl.create 16
let ctor_code k nf =
  match Hashtbl.find_opt ctor_codes (k, nf) with
  | Some c -> c
  | None -> let c = App (Ref (0, k), List.init nf (fun i -> Ref (1, i))) in Hashtbl.replace ctor_codes (k, nf) c; c

let ctor_v n k fields =
  match fields with
  | [] -> VClo (n, Ref (0, k), Nil, [])
  | [ a; b ] when k = 1 && n = 2 -> VClo (2, cons_code, Fr ([| a; b |], Nil), [])
  | _ -> VClo (n, ctor_code k (List.length fields), Fr (Array.of_list fields, Nil), [])

let true_v = ctor_v 2 0 []
let false_v = ctor_v 2 1 []
let none_v = ctor_v 2 0 []
let some_v th = ctor_v 2 1 [ th ]
let ok_v th = ctor_v 2 0 [ th ]
let err_v th = ctor_v 2 1 [ th ]
let nil_v = ctor_v 2 0 []
let cons_v h t = ctor_v 2 1 [ h; t ]
let unit_v = ctor_v 1 0 []
(* Order の値 (lt eq gt の順のアームを受け取る) *)
let order_v k = ctor_v 3 k []

(* Error の値 (仕様「Error」のコンストラクタの順) *)
let invalid_number_e = ctor_v 8 0 []
let out_of_range_e = ctor_v 8 1 []
let division_by_zero_e = ctor_v 8 2 []
let file_not_found_e path = ctor_v 8 3 [ ready (VText path) ]
let permission_denied_e path = ctor_v 8 4 [ ready (VText path) ]
let io_error_e msg = ctor_v 8 5 [ ready (VText msg) ]
let invalid_regex_e msg = ctor_v 8 6 [ ready (VText msg) ]
let invalid_utf8_e = ctor_v 8 7 []
let err_e e = err_v (ready e)

(* Run の値 *)
let run_v code out err = ctor_v 1 0 [ ready (VInt (Z.of_int code)); ready (VText out); ready (VText err) ]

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

let list_of_thunks l = List.fold_left (fun acc h -> cons_v h (ready acc)) nil_v (List.rev l)

let boolean b = if b then true_v else false_v

(* Num の値 (Rat.t。整数も) *)
let numq th = match force th with VInt i -> Rat.of_bigint i | VRat q -> q | _ -> Errors.internal "not a Num"

(* 回数、個数、長さ、幅、桁数: 整数でなければ切り捨てる (D61) *)
let int th = match force th with VInt i -> i | VRat q -> Num.trunc q | _ -> Errors.internal "not a Num"

(* 位置: 整数でなければ None (範囲の外として扱う。D61) *)
let index th = match force th with VInt i -> Some i | VRat _ -> None | _ -> Errors.internal "not a Num"

let flt th = match force th with VFloat f -> f | _ -> Errors.internal "not a Float"
let txt th = match force th with VText s -> s | _ -> Errors.internal "not a Text"
let byt th = match force th with VBytes s -> s | _ -> Errors.internal "not a Bytes"
let arr th = match force th with VArray a -> a | _ -> Errors.internal "not an Array"

(* ---- Num (正確な有理数。D61) ----
   整数どうしは Z のまま計算する (整数の速い道)。どちらかが分数なら Q で計算し、Runtime.num_v で整える *)
let num_bin fz fq a b =
  match (force a, force b) with
  | VInt x, VInt y -> fz x y
  | _ -> fq (numq a) (numq b)

let num_add = num_bin (fun x y -> VInt (Z.add x y)) (fun x y -> num_v (Rat.add x y))
let num_sub = num_bin (fun x y -> VInt (Z.sub x y)) (fun x y -> num_v (Rat.sub x y))
let num_mul = num_bin (fun x y -> VInt (Z.mul x y)) (fun x y -> num_v (Rat.mul x y))

(* 正確な割り算。0 で割ると 0 *)
let num_div =
  num_bin
    (fun x y -> if Z.sign y = 0 then VInt Z.zero else num_v (Rat.make x y))
    (fun x y -> if Rat.sign y = 0 then VInt Z.zero else num_v (Rat.div x y))

(* ユークリッド除算の商と剰余。0 で割ると 0 *)
let num_ediv =
  num_bin
    (fun x y -> if Z.sign y = 0 then (VInt Z.zero, VInt Z.zero) else let q, r = Z.ediv_rem x y in (VInt q, VInt r))
    (fun x y -> if Rat.sign y = 0 then (VInt Z.zero, VInt Z.zero) else let q, r = Num.ediv x y in (VInt q, num_v r))

let num_cmp a b = match (force a, force b) with VInt x, VInt y -> Z.compare x y | _ -> Rat.compare (numq a) (numq b)

let num_pow a e =
  match (force a, force e) with
  | VInt x, VInt y when Z.sign y >= 0 ->
      if Z.equal x Z.zero then VInt (if Z.sign y = 0 then Z.one else Z.zero)
      else if Z.equal x Z.one then VInt Z.one
      else if Z.equal x Z.minus_one then VInt (if Z.is_even y then Z.one else Z.minus_one)
      (* 上限は 2^40 (Z で比べる。int が 31 ビットのブラウザ版では 1 lsl 40 を作れない) *)
      else if Z.gt y Num.pow_big || not (Z.fits_int y) then Runtime.out_of_memory ()
      else VInt (Z.pow x (Z.to_int y))
  | _ -> num_v (Num.pow ~too_big:Runtime.out_of_memory (numq a) (int e))

let num_text th = match force th with VInt i -> Z.to_string i | VRat q -> Num.to_text q | _ -> "?"

(* 有限の値は正確に、nan と無限大は 0 (仕様「演算の規則」) *)
let float_to_num x = num_v (Num.of_float x)

(* ---- Float ---- *)
let float_div a b =
  if b = 0.0 then
    if a = 0.0 || Float.is_nan a then Float.nan else Float.copy_sign Float.infinity a *. Float.copy_sign 1.0 b
  else a /. b

(* 仕様「演算の規則」: a - |b| * floor(a / |b|) を IEEE 754 の演算で順に計算する *)
let float_mod a b =
  let m = Float.abs b in
  a -. (m *. Float.floor (a /. m))

(* 有限で 0 以上の値を、元の値に戻せる最短の桁数で書く (仕様「show の形式」)。
   1e21 以上か 1e-7 未満 (0 を除く) なら指数表記 (仮数は小数点を含む形)、それ以外は小数の形 *)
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
    (* 0.26 (C-10): 同じ桁数で戻せる候補が複数あれば、元の値に最も近いもの (等しければ最後の桁が偶数のもの)。
       printf の丸め (ブラウザ版は JS の toExponential で、中間は大きい側) に任せず、隣の候補と正確に比べる *)
    let digits, exp =
      let scale = exp - (String.length digits - 1) in
      let d = Z.of_string digits in
      let back c = float_of_string (Z.to_string c ^ "e" ^ string_of_int scale) = x in
      let cands = List.filter (fun c -> Z.sign c > 0 && back c) [ Z.pred d; d; Z.succ d ] in
      match cands with
      | [ _ ] | [] -> (digits, exp)
      | _ ->
          let xq = Rat.of_float x in
          let value c = if scale >= 0 then Rat.of_bigint (Z.mul c (Z.pow (Z.of_int 10) scale)) else Rat.make c (Z.pow (Z.of_int 10) (- scale)) in
          let dist c = Rat.abs (Rat.sub (value c) xq) in
          let better a b = let c = Rat.compare (dist a) (dist b) in c < 0 || (c = 0 && Z.is_even a) in
          let best = List.fold_left (fun a b -> if better a b then a else b) (List.hd cands) (List.tl cands) in
          let ds = Z.to_string best in
          (ds, scale + String.length ds - 1)
    in
    (* 末尾の 0 を除く (先頭の1桁は残す) *)
    let digits =
      let n = ref (String.length digits) in
      while !n > 1 && digits.[!n - 1] = '0' do decr n done;
      String.sub digits 0 !n
    in
    let len = String.length digits in
    if x >= 1e21 || x < 1e-7 then
      let frac = if len = 1 then "0" else String.sub digits 1 (len - 1) in
      Printf.sprintf "%c.%se%s" digits.[0] frac (if exp < 0 then "-" ^ string_of_int (- exp) else string_of_int exp)
    else
      let point = exp + 1 (* 小数点より前の桁数 *) in
      if point <= 0 then "0." ^ String.make (- point) '0' ^ digits
      else if point >= len then digits ^ String.make (point - len) '0' ^ ".0"
      else String.sub digits 0 point ^ "." ^ String.sub digits point (len - point)
  end

(* 桁数 (切り捨てた整数。負なら 0、大きすぎれば out_of_memory) *)
let digits_count n = if Z.sign n < 0 then 0 else if Z.gt n (Z.of_int 100_000) then Runtime.out_of_memory () else Z.to_int n

(* float.to-fixed (D43): 正確な 2 進数の値を、小数点以下 n 桁に丸める (ちょうど中間なら偶数側) *)
let to_fixed n x =
  if Float.is_nan x then "nan"
  else if x = Float.infinity then "inf"
  else if x = Float.neg_infinity then "-inf"
  else begin
    let n = digits_count n in
    let fr, ex = Float.frexp (Float.abs x) in
    (* |x| = m * 2^e (m は 53 ビットの整数) *)
    let m = Z.of_float (Float.ldexp fr 53) and e = ex - 53 in
    let scaled = Z.mul m (Z.pow (Z.of_int 10) n) in
    let q =
      if e >= 0 then Z.shift_left scaled e
      else
        let den = Z.shift_left Z.one (-e) in
        let q, r = Z.ediv_rem scaled den in
        let c = Z.compare (Z.shift_left r 1) den in
        if c > 0 || (c = 0 && Z.is_odd q) then Z.succ q else q
    in
    let digits = Z.to_string q in
    let digits = if String.length digits <= n then String.make (n + 1 - String.length digits) '0' ^ digits else digits in
    let k = String.length digits - n in
    let body = if n = 0 then digits else String.sub digits 0 k ^ "." ^ String.sub digits k n in
    (* 負の数は - で始める。丸めた結果が 0 なら付けない (N52) *)
    if x < 0.0 && String.exists (fun c -> c >= '1' && c <= '9') body then "-" ^ body else body
  end

let float_text x =
  if Float.is_nan x then "nan"
  else if x = Float.infinity then "inf"
  else if x = Float.neg_infinity then "-inf"
  else if Float.sign_bit x then "-" ^ float_repr (Float.neg x)
  else float_repr x

(* show の Float (仕様「show の形式」): 有限の値は末尾に f を付ける。nan、inf、(~ inf) *)
let float_show x = if x = Float.neg_infinity then "(~ inf)" else if Float.is_finite x then float_text x ^ "f" else float_text x

let _utf8_length s =
  let n = ref 0 in
  String.iter (fun c -> if Char.code c land 0xC0 <> 0x80 then incr n) s;
  !n

(* Scott 符号化のリストの要素 (サンク) を順に取り出す *)
let nil_arm = ready (VHit (0, []))
let cons_arm = ready (prim ~strict:false "<cons>" 2 (fun l -> VHit (1, l)))

(* 組み込み関数が作った「同じ組み込み関数を呼ぶサンク」(Coll.lazy_app) は、評価器を通さずに呼ぶ *)
let force_cell th =
  match th.st with
  | Delayed (App (Ref (0, 0), args), Fr (a, Nil)) -> (
      match a.(0).st with
      | Done (VPrim (p, [])) when p.parity = Array.length a - 1 && List.length args = p.parity
                                  && List.for_all (fun i -> is_ready a.(i + 1)) p.pstrict -> (
          match p.pfn (List.tl (Array.to_list a)) with
          | VTail _ -> force th
          | v -> th.st <- Done v; v)
      | _ -> force th)
  | _ -> force th

(* リストの1つの節を読む: Some (先頭, 残り) か None (空) *)
let uncons th =
  tick ();
  let v = force_cell th in
  match select_fast v with
  | Some (1, [ h; t ]) -> Some (h, t)
  | Some (0, []) -> None
  | _ -> (match apply v [ nil_arm; cons_arm ] with VHit (1, [ h; t ]) -> Some (h, t) | _ -> None)

let list_items th =
  let rec go th acc = match uncons th with Some (h, t) -> go t (h :: acc) | None -> List.rev acc in
  go th []

let invalid_number () = err_e invalid_number_e

(* 仕様「text.to-num」: f のない数値リテラルと同じ形 (前後の空白は受け付けない)。
   指数が大きすぎる形は err out-of-range (0.26、A-8。絶対値 10000 以下は必ず ok) *)
let text_to_num th =
  match Numlit.parse_full (txt th) with
  | Ok (Numlit.Num q) -> ok_v (ready (num_v q))
  | Error Numlit.Too_big -> err_e out_of_range_e
  | _ -> invalid_number ()

(* show の形式 (仕様「show の形式」) の補助 *)
(* show の Text の形 (仕様「show の形式」、0.26 C-3): 引用符とバックスラッシュと改行、タブ、復帰はエスケープ。そのほかの制御文字と
   見えない文字 (U+0020 を除く) は \u{大文字の 16 進数}。絵文字の列の部品 U+200D、U+FE0F、タグ文字はそのまま *)
let quote_text s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let d = String.get_utf_8_uchar s !i in
    let len = Uchar.utf_decode_length d in
    let cp = Uchar.to_int (Uchar.utf_decode_uchar d) in
    (match cp with
    | 0x22 -> Buffer.add_string b "\\\""
    | 0x5C -> Buffer.add_string b "\\\\"
    | 0x0A -> Buffer.add_string b "\\n"
    | 0x09 -> Buffer.add_string b "\\t"
    | 0x0D -> Buffer.add_string b "\\r"
    | 0x20 | 0x200D | 0xFE0F -> Buffer.add_string b (String.sub s !i len)
    | c when c >= 0xE0020 && c <= 0xE007F -> Buffer.add_string b (String.sub s !i len)
    | c when Grapheme.in_ranges Unicode_data.invisible c -> Buffer.add_string b (Printf.sprintf "\\u{%X}" c)
    | _ -> Buffer.add_string b (String.sub s !i len));
    i := !i + len
  done;
  Buffer.add_char b '"';
  Buffer.contents b

(* 仕様「show の形式」の括弧の規則 (0.26、C-4): show の結果を字句規則と文法の規則で読み、1つの atom として
   読めるなら囲まない (空の文字列もそのまま)。それ以外 (2つ以上の atom の関数適用、`,` を含むもの、
   構文として正しくないもの) はすべて括弧で囲む *)
let is_one_atom s =
  let open Lexer in
  let src = Errors.make_source "show" s in
  match (try Some (Array.of_list (tokenize src)) with _ -> None) with
  | None -> false
  | Some toks ->
      let n = Array.length toks in
      (* 最後は Eof。位置 k から始まる括弧の組の終わりの次の位置 *)
      let close_from k =
        let depth = ref 0 and j = ref k and fin = ref None in
        while !fin = None && !j < n do
          (match toks.(!j).tok with
          | Sym '(' -> incr depth
          | Sym ')' -> decr depth; if !depth = 0 then fin := Some (!j + 1)
          | Eof -> fin := Some (-1)
          | _ -> ());
          incr j
        done;
        match !fin with Some e when e > 0 -> e | _ -> -1
      in
      let ends_at e = e > 0 && e = n - 1 && toks.(e).tok = Eof in
      let shape_ok =
        match toks.(0).tok with
        | Name _ | Num _ | Float _ | Str _ -> n = 2
        | Sym '(' -> ends_at (close_from 0)
        | Sym '#' -> (
            n >= 4
            && match (toks.(1).tok, toks.(2).tok) with
               | Name _, Sym '(' -> ends_at (close_from 2)
               | _ -> false)
        | _ -> false
      in
      shape_ok && (try ignore (Parser.parse src); true with _ -> false)

let show_field s = if s = "" || is_one_atom s then s else "(" ^ s ^ ")"

(* ---- 入出力 (仕様「Io と入出力」) ----
   入出力の関数は、実行する処理 (action) を持つ Io の値を返すだけで、何も起こさない。
   実行は Io_exec が main.main の値を解釈して行う。 *)
exception Exit_code of int

let out_fn : (string -> unit) ref = ref print_string
let err_fn : (string -> unit) ref = ref (fun s -> flush stdout; prerr_string s; flush stderr)
(* 1行を、終わりの \n があれば含めて返す (\n の続かない \r を行の中身として残すため。0.27、N80) *)
let read_line_stdin () =
  flush stdout;
  let b = Buffer.create 80 in
  let rec go () =
    match In_channel.input_char stdin with
    | None -> if Buffer.length b = 0 then None else Some (Buffer.contents b)
    | Some '\n' -> Buffer.add_char b '\n'; Some (Buffer.contents b)
    | Some c -> Buffer.add_char b c; go ()
  in
  go ()

let read_line_fn : (unit -> string option) ref = ref read_line_stdin
let read_all_fn : (unit -> string) ref = ref (fun () -> flush stdout; In_channel.input_all stdin)
let program_args : string list ref = ref []

(* UTF-8 として正しくない部分を U+FFFD に置き換える (N41、N44) *)
let utf8_lossy = Errors.utf8_lossy

(* io.args が返す引数 (N41) *)
let visible_args () = List.map utf8_lossy !program_args

(* io.env が some を返す環境変数の一覧 ("名前=値"。N41: WASI の拡張に渡す) *)
let visible_env () =
  Sysio.environment ()
  |> List.filter (fun kv ->
         String.is_valid_utf_8 kv
         && match String.index_opt kv '=' with Some k -> Sysio.getenv (String.sub kv 0 k) = Some (String.sub kv (k + 1) (String.length kv - k - 1)) | None -> false)

(* 標準入力の代わりに文字列を読む (テスト用) *)
let set_input s =
  let pos = ref 0 in
  read_line_fn :=
    (fun () ->
      if !pos >= String.length s then None
      else
        let e = match String.index_from_opt s !pos '\n' with Some e -> e + 1 | None -> String.length s in
        let l = String.sub s !pos (e - !pos) in
        pos := e;
        Some l);
  read_all_fn := (fun () -> let r = if !pos >= String.length s then "" else String.sub s !pos (String.length s - !pos) in pos := String.length s; r)


(* Pair と Seed の値 *)
let pair_v a b = ctor_v 1 0 [ a; b ]
let seed_v s = VText (Xoshiro.to_bytes s)
let seed th = Xoshiro.of_bytes (txt th)

(* 終了コード: 0 から 255 の外の値 (負の値を含む) は 1 (仕様「io.exit」「拡張」)。整数でない値も 1 (切り捨てない。0.26、A-5) *)
let exit_code c = if Z.geq c Z.zero && Z.leq c (Z.of_int 255) then Z.to_int c else 1

(* 引数を評価せずに受け取り、実行する処理を持つ Io の値を返す関数 *)
let action aname parity arun = (parity, fun args -> VIo (IoAct ({ aname; arun }, args)))

let sys_error_e path = function
  | Sysio.Not_found -> file_not_found_e path
  | Sysio.Denied -> permission_denied_e path
  | Sysio.Other m -> io_error_e m

(* io.list-dir: 項目の名前をコードポイントの辞書順 (UTF-8 のバイト列の順と同じ) に並べる *)
let list_dir path =
  match Sysio.list_dir path with
  | Ok a ->
      let names = List.sort String.compare a in
      (* Text は UTF-8 なので、UTF-8 として正しくない名前があれば失敗とする (N40、0.17.0 で明記) *)
      if not (List.for_all String.is_valid_utf_8 names) then err_e (io_error_e (path ^ (": contains a name that is not valid UTF-8")))
      else ok_v (ready (list_of_thunks (List.map (fun n -> ready (VText n)) names)))
  | Error e -> err_e (sys_error_e path e)

(* io.glob (D51): 固定の部分のフォルダが読めなければ err *)
let glob pattern =
  if not Sysio.glob_supported then err_e (io_error_e (pattern ^ (": not available in the browser version")))
  else
  match
    Pathfns.glob ~list_dir:Sysio.list_dir ~is_dir:Sysio.is_dir ~is_link:Sysio.is_link ~exists:Sysio.exists pattern
  with
  | Ok l -> ok_v (ready (list_of_thunks (List.map (fun n -> ready (VText n)) l)))
  | Error (dir, e) -> err_e (sys_error_e dir e)

let read_file path =
  match Sysio.read_file path with
  | Ok s -> if String.is_valid_utf_8 s then ok_v (ready (VText s)) else err_e (io_error_e (path ^ (": not valid UTF-8")))
  | Error e -> err_e (sys_error_e path e)

(* io.read-line は行の終わりの \n と \r\n をどちらも取り除く (0.26、C-9) *)
(* 行の終わりの \n と \r\n を取り除く。\n の続かない \r は残す (0.27、N80。text.lines と同じ) *)
let strip_cr s =
  let n = String.length s in
  if n >= 2 && s.[n - 2] = '\r' && s.[n - 1] = '\n' then String.sub s 0 (n - 2)
  else if n >= 1 && s.[n - 1] = '\n' then String.sub s 0 (n - 1)
  else s

let write_file path content =
  match Sysio.write_file path content with Ok () -> ok_v (ready unit_v) | Error e -> err_e (sys_error_e path e)

(* 別のプログラムを起動し、終わるのを待つ *)
let run_program prog args input =
  match Sysio.run_program prog args input with
  | Ok (code, out, err) -> ok_v (ready (run_v code out err))
  | Error e -> err_e (sys_error_e prog e)

let io_table : (string * (string * (int * (thunk list -> value)))) list =
  [
    ("io.print", ("-> Text (Io Unit)", action "io.print" 1 (fun l -> !out_fn (txt (arg l 0)); unit_v)));
    ("io.println", ("-> Text (Io Unit)", action "io.println" 1 (fun l -> !out_fn (txt (arg l 0) ^ "\n"); unit_v)));
    ("io.eprint", ("-> Text (Io Unit)", action "io.eprint" 1 (fun l -> !err_fn (txt (arg l 0) ^ "\n"); unit_v)));
    ( "io.read-line",
      ("Io (Maybe Text)", action "io.read-line" 0 (fun _ -> match !read_line_fn () with Some s -> some_v (ready (VText (utf8_lossy (strip_cr s)))) | None -> none_v)) );
    (* 標準入力が UTF-8 として正しくない場合は、正しくない部分を U+FFFD にする (N44、0.18.0) *)
    ("io.read-all", ("Io Text", action "io.read-all" 0 (fun _ -> VText (utf8_lossy (!read_all_fn ())))));
    ("io.read-file", ("-> Text (Io (Result Text Error))", action "io.read-file" 1 (fun l -> read_file (txt (arg l 0)))));
    (* D64: 中身をそのままのバイト列として読み書きする (UTF-8 として確かめない) *)
    ("io.read-all-bytes", ("Io Bytes", action "io.read-all-bytes" 0 (fun _ -> VBytes (!read_all_fn ()))));
    ( "io.read-bytes",
      ( "-> Text (Io (Result Bytes Error))",
        action "io.read-bytes" 1 (fun l ->
            let p = txt (arg l 0) in
            match Sysio.read_file p with Ok s -> ok_v (ready (VBytes s)) | Error e -> err_e (sys_error_e p e)) ) );
    ( "io.write-bytes",
      ("-> Text Bytes (Io (Result Unit Error))", action "io.write-bytes" 2 (fun l -> write_file (txt (arg l 0)) (byt (arg l 1)))) );
    ( "io.write-file",
      ("-> Text Text (Io (Result Unit Error))", action "io.write-file" 2 (fun l -> write_file (txt (arg l 0)) (txt (arg l 1)))) );
    ( "io.args",
      ("Io (List Text)", action "io.args" 0 (fun _ -> list_of_thunks (List.map (fun a -> ready (VText a)) (visible_args ())))) );
    ( "io.exit",
      ( "-> Num (Io a)",
        action "io.exit" 1 (fun l -> raise (Exit_code (match force (arg l 0) with VInt c -> exit_code c | _ -> 1))) ) );
    ( "io.run",
      ( "-> Text (List Text) Text (Io (Result Run Error))",
        action "io.run" 3 (fun l ->
            let args = List.map txt (list_items (arg l 1)) in
            run_program (txt (arg l 0)) args (txt (arg l 2))) ) );
    ("io.now", ("Io Num", action "io.now" 0 (fun _ -> VInt (Z.of_float (Float.floor (Sysio.now_ms ()))))));
    ("io.monotonic", ("Io Num", action "io.monotonic" 0 (fun _ -> VInt (Z.of_int64 (Sysio.monotonic_ns ())))));
    ("io.seed", ("Io Seed", action "io.seed" 0 (fun _ -> seed_v (Xoshiro.from_os ()))));
    ( "io.env",
      ( "-> Text (Io (Maybe Text))",
        action "io.env" 1 (fun l ->
            (* UTF-8 として正しくない値は、ないものとする (N40、0.17.0 で明記) *)
            match Sysio.getenv (txt (arg l 0)) with Some v when String.is_valid_utf_8 v -> some_v (ready (VText v)) | _ -> none_v) ) );
    ("io.list-dir", ("-> Text (Io (Result (List Text) Error))", action "io.list-dir" 1 (fun l -> list_dir (txt (arg l 0)))));
    ( "io.remove-file",
      ("-> Text (Io (Result Unit Error))", action "io.remove-file" 1 (fun l -> let p = txt (arg l 0) in match Sysio.remove_file p with Ok () -> ok_v (ready unit_v) | Error e -> err_e (sys_error_e p e))) );
    ( "io.make-dir",
      ("-> Text (Io (Result Unit Error))", action "io.make-dir" 1 (fun l -> let p = txt (arg l 0) in match Sysio.make_dir p with Ok () -> ok_v (ready unit_v) | Error e -> err_e (sys_error_e p e))) );
    ("io.exists?", ("-> Text (Io Bool)", action "io.exists?" 1 (fun l -> boolean (Sysio.exists (txt (arg l 0))))));
    ("io.file?", ("-> Text (Io Bool)", action "io.file?" 1 (fun l -> boolean (Sysio.is_file (txt (arg l 0))))));
    ("io.dir?", ("-> Text (Io Bool)", action "io.dir?" 1 (fun l -> boolean (Sysio.is_dir (txt (arg l 0))))));
    ("io.current-dir", ("Io Text", action "io.current-dir" 0 (fun _ -> VText (utf8_lossy (Sysio.current_dir ())))));
    ("io.glob", ("-> Text (Io (Result (List Text) Error))", action "io.glob" 1 (fun l -> glob (txt (arg l 0)))));
    ( "io.real-path",
      ("-> Text (Io (Result Text Error))", action "io.real-path" 1 (fun l -> let p = txt (arg l 0) in match Sysio.real_path p with Ok r when String.is_valid_utf_8 r -> ok_v (ready (VText r)) | Ok _ -> err_e (io_error_e (p ^ (": contains a name that is not valid UTF-8"))) | Error e -> err_e (sys_error_e p e))) );
    ("io.pure", ("-> a (Io a)", (1, fun l -> VIo (IoPure (arg l 0)))));
    ("io.then", ("-> (Io a) (-> a (Io b)) (Io b)", (2, fun l -> VIo (IoThen (arg l 0, arg l 1)))));
    ("io.all", ("-> (List (Io a)) (Io (List a))", (1, fun l -> VIo (IoAll (arg l 0)))));
  ]

let maybe_text = function Some t -> some_v (ready (VText t)) | None -> none_v
let texts l = list_of_thunks (List.map (fun s -> ready (VText s)) l)

(* text.pad-start / text.pad-end: 幅が大きすぎる場合はメモリが足りない *)
let pad f l =
  let w = int (arg l 0) and fill = txt (arg l 1) and s = txt (arg l 2) in
  if Z.sign w <= 0 then s
  else if Z.gt w (Z.of_int (Sys.max_string_length / 8)) then (if fill = "" then s else Runtime.out_of_memory ())
  else f (Z.to_int w) fill s

let in_range i n = Z.sign i >= 0 && Z.lt i (Z.of_int n)

let bin f = fun l -> f (arg l 0) (arg l 1)
(* 演算の結果が NaN なら符号が正の NaN にする (0.26、C-1。x86 の 0/0 などは符号が負の NaN を作る) *)
let canon x = if Float.is_nan x then Float.copy_sign Float.nan 1.0 else x
let ff f = bin (fun a b -> VFloat (canon (f (flt a) (flt b))))
let fu f = fun l -> VFloat (canon (f (flt (arg l 0))))
let cmp conv f = bin (fun a b -> boolean (f (conv a) (conv b)))

(* 名前: (型, 引数の数, 実装)。引数の数 0 は定数 (実装は引数を見ない) *)
let table : (string * (string * int * (thunk list -> value))) list =
  [
    ("num.add", ("-> Num Num Num", 2, bin num_add));
    ("num.sub", ("-> Num Num Num", 2, bin num_sub));
    ("num.mul", ("-> Num Num Num", 2, bin num_mul));
    (* 仕様「演算の規則」: / と num.div は正確な割り算、num.quot はユークリッド除算の商 (0.26、B-8)、mod は剰余。0 で割ると 0 *)
    ("#num.divide", ("-> Num Num Num", 2, bin num_div));
    ("num.div", ("-> Num Num Num", 2, bin num_div));
    ("num.quot", ("-> Num Num Num", 2, bin (fun a b -> fst (num_ediv a b))));
    ("num.mod", ("-> Num Num Num", 2, bin (fun a b -> snd (num_ediv a b))));
    ( "num.checked-div",
      ( "-> Num Num (Result Num Error)", 2,
        bin (fun a b -> if Rat.sign (numq b) = 0 then err_e division_by_zero_e else ok_v (ready (num_div a b))) ) );
    ( "num.checked-mod",
      ( "-> Num Num (Result Num Error)", 2,
        bin (fun a b -> if Rat.sign (numq b) = 0 then err_e division_by_zero_e else ok_v (ready (snd (num_ediv a b)))) ) );
    ("num.pow", ("-> Num Num Num", 2, bin num_pow));
    ("num.neg", ("-> Num Num", 1, fun l -> match force (arg l 0) with VInt i -> VInt (Z.neg i) | _ -> num_v (Rat.neg (numq (arg l 0)))));
    ("num.eq?", ("-> Num Num Bool", 2, bin (fun a b -> boolean (num_cmp a b = 0))));
    ("num.lt?", ("-> Num Num Bool", 2, bin (fun a b -> boolean (num_cmp a b < 0))));
    ("num.gt?", ("-> Num Num Bool", 2, bin (fun a b -> boolean (num_cmp a b > 0))));
    ("num.le?", ("-> Num Num Bool", 2, bin (fun a b -> boolean (num_cmp a b <= 0))));
    ("num.ge?", ("-> Num Num Bool", 2, bin (fun a b -> boolean (num_cmp a b >= 0))));
    ("num.to-text", ("-> Num Text", 1, fun l -> VText (num_text (arg l 0))));
    ("num.to-float", ("-> Num Float", 1, fun l -> VFloat (Num.to_float (numq (arg l 0)))));
    ("num.to-fixed", ("-> Num Num Text", 2, bin (fun n x -> VText (Num.to_fixed (digits_count (int n)) (numq x)))));
    ("num.integer?", ("-> Num Bool", 1, fun l -> boolean (match force (arg l 0) with VInt _ -> true | _ -> false)));
    ("num.numerator", ("-> Num Num", 1, fun l -> VInt (numq (arg l 0)).num));
    ("num.denominator", ("-> Num Num", 1, fun l -> VInt (numq (arg l 0)).den));
    (* 内部: 切り捨て (回数などの引数をプレリュードで整数にする)、床、天井、丸め *)
    ("#num.trunc", ("-> Num Num", 1, fun l -> VInt (int (arg l 0))));
    ("#num.floor", ("-> Num Num", 1, fun l -> VInt (Num.floor (numq (arg l 0)))));
    ("#num.ceil", ("-> Num Num", 1, fun l -> VInt (Num.ceil (numq (arg l 0)))));
    ("#num.round", ("-> Num Num", 1, fun l -> VInt (Num.round_even (numq (arg l 0)))));
    ("#num.round-away", ("-> Num Num", 1, fun l -> VInt (Num.round_away (numq (arg l 0)))));
    ("float.add", ("-> Float Float Float", 2, ff ( +. )));
    ("float.sub", ("-> Float Float Float", 2, ff ( -. )));
    ("float.mul", ("-> Float Float Float", 2, ff ( *. )));
    ("float.div", ("-> Float Float Float", 2, ff float_div));
    ("float.mod", ("-> Float Float Float", 2, ff float_mod));
    ("float.pow", ("-> Float Float Float", 2, ff Float.pow));
    ("float.neg", ("-> Float Float", 1, fun l -> VFloat (Float.neg (flt (arg l 0)))));
    ("float.eq?", ("-> Float Float Bool", 2, cmp flt (fun a b -> a = b)));
    ("float.lt?", ("-> Float Float Bool", 2, cmp flt (fun a b -> a < b)));
    ("float.gt?", ("-> Float Float Bool", 2, cmp flt (fun a b -> a > b)));
    ("float.le?", ("-> Float Float Bool", 2, cmp flt (fun a b -> a <= b)));
    ("float.ge?", ("-> Float Float Bool", 2, cmp flt (fun a b -> a >= b)));
    ("float.to-text", ("-> Float Text", 1, fun l -> VText (float_text (flt (arg l 0)))));
    ("#float.show", ("-> Float Text", 1, fun l -> VText (float_show (flt (arg l 0)))));
    ("float.to-fixed", ("-> Num Float Text", 2, bin (fun n x -> VText (to_fixed (int n) (flt x)))));
    ("float.to-num", ("-> Float Num", 1, fun l -> float_to_num (flt (arg l 0))));
    ("#float.nan", ("Float", 0, fun _ -> VFloat (canon Float.nan)));
    (* test.eq の失敗の理由 (文面の言語に従う。0.27、D65) *)
    ("#test.eq-reason", ("-> Text Text Text Text", 3, fun l -> VText (Printf.sprintf "%s: actual %s, expected %s" (txt (arg l 0)) (txt (arg l 1)) (txt (arg l 2)))));
    ("#float.inf", ("Float", 0, fun _ -> VFloat Float.infinity));
    ("text.concat", ("-> Text Text Text", 2, bin (fun a b -> VText (txt a ^ txt b))));
    ("text.length", ("-> Text Num", 1, fun l -> VInt (Z.of_int (Grapheme.length (txt (arg l 0))))));
    ( "text.get",
      ( "-> Num Text (Maybe Text)", 2,
        bin (fun i t ->
            let t = txt t in
            match index i with
            | Some i when Z.sign i >= 0 && Z.fits_int i -> (match Grapheme.nth t (Z.to_int i) with
                | Some g -> some_v (ready (VText g)) | None -> none_v)
            | _ -> none_v) ) );
    ( "text.slice",
      ( "-> Num Num Text (Maybe Text)", 3,
        fun l ->
          let t = txt (arg l 2) in
          match (index (arg l 0), index (arg l 1)) with
          | Some a, Some b when Z.sign a >= 0 && Z.fits_int a && Z.sign b >= 0 && Z.fits_int b -> (
            match Grapheme.slice t (Z.to_int a) (Z.to_int b) with
            | Some s -> some_v (ready (VText s))
            | None -> none_v)
          | _ -> none_v ) );
    ( "text.code-points",
      ( "-> Text (List Num)", 1,
        fun l -> list_of_thunks (List.rev (List.rev_map (fun c -> ready (VInt (Z.of_int c))) (Grapheme.code_points (txt (arg l 0))))) ) );
    ("text.to-num", ("-> Text (Result Num Error)", 1, fun l -> text_to_num (arg l 0)));
    ("text.eq?", ("-> Text Text Bool", 2, cmp txt String.equal));
    (* D46 *)
    ("text.join", ("-> Text (List Text) Text", 2, bin (fun sep l -> VText (String.concat (txt sep) (List.map txt (list_items l))))));
    ("text.split", ("-> Text Text (List Text)", 2, bin (fun sep s -> texts (Textfns.split (txt sep) (txt s)))));
    ("text.lines", ("-> Text (List Text)", 1, fun l -> texts (Textfns.lines (txt (arg l 0)))));
    ("text.words", ("-> Text (List Text)", 1, fun l -> texts (Textfns.words (txt (arg l 0)))));
    ("text.chars", ("-> Text (List Text)", 1, fun l -> texts (Textfns.graphemes (txt (arg l 0)))));
    ("text.trim", ("-> Text Text", 1, fun l -> VText (Textfns.trim (txt (arg l 0)))));
    ("text.trim-start", ("-> Text Text", 1, fun l -> VText (Textfns.trim_start (txt (arg l 0)))));
    ("text.trim-end", ("-> Text Text", 1, fun l -> VText (Textfns.trim_end (txt (arg l 0)))));
    ("text.upper", ("-> Text Text", 1, fun l -> VText (Textfns.upper (txt (arg l 0)))));
    ("text.lower", ("-> Text Text", 1, fun l -> VText (Textfns.lower (txt (arg l 0)))));
    ("text.starts-with?", ("-> Text Text Bool", 2, cmp txt Textfns.starts_with));
    ("text.ends-with?", ("-> Text Text Bool", 2, cmp txt Textfns.ends_with));
    ("text.contains?", ("-> Text Text Bool", 2, cmp txt Textfns.contains));
    ( "text.index-of",
      ("-> Text Text (Maybe Num)", 2, bin (fun p s -> match Textfns.index_of (txt p) (txt s) with Some i -> some_v (ready (VInt (Z.of_int i))) | None -> none_v)) );
    ("text.replace", ("-> Text Text Text Text", 3, fun l -> VText (Textfns.replace (txt (arg l 0)) (txt (arg l 1)) (txt (arg l 2)))));
    ( "text.repeat",
      ( "-> Num Text Text", 2,
        bin (fun n s ->
            let n = int n and s = txt s in
            if Z.sign n <= 0 || s = "" then VText ""
            else if Z.gt (Z.mul n (Z.of_int (String.length s))) (Z.of_int (Sys.max_string_length / 2)) then Runtime.out_of_memory ()
            else VText (Textfns.repeat (Z.to_int n) s)) ) );
    ("text.reverse", ("-> Text Text", 1, fun l -> VText (Textfns.reverse (txt (arg l 0)))));
    (* パス (仕様「パス」、D51): 文字列のまま扱う純粋な関数 *)
    ("path.join", ("-> Text Text Text", 2, bin (fun a b -> VText (Pathfns.join (txt a) (txt b)))));
    ("path.join-all", ("-> (List Text) Text", 1, fun l -> VText (Pathfns.join_all (List.map txt (list_items (arg l 0))))));
    ("path.split", ("-> Text (List Text)", 1, fun l -> texts (Pathfns.split (txt (arg l 0)))));
    ("path.parent", ("-> Text (Maybe Text)", 1, fun l -> maybe_text (Pathfns.parent (txt (arg l 0)))));
    ("path.name", ("-> Text (Maybe Text)", 1, fun l -> maybe_text (Pathfns.name (txt (arg l 0)))));
    ("path.stem", ("-> Text (Maybe Text)", 1, fun l -> maybe_text (Pathfns.stem (txt (arg l 0)))));
    ("path.extension", ("-> Text (Maybe Text)", 1, fun l -> maybe_text (Pathfns.extension (txt (arg l 0)))));
    ("path.with-name", ("-> Text Text Text", 2, bin (fun n p -> VText (Pathfns.with_name (txt n) (txt p)))));
    ("path.with-stem", ("-> Text Text Text", 2, bin (fun n p -> VText (Pathfns.with_stem (txt n) (txt p)))));
    ("path.with-extension", ("-> Text Text Text", 2, bin (fun e p -> VText (Pathfns.with_extension (txt e) (txt p)))));
    ("path.absolute?", ("-> Text Bool", 1, fun l -> boolean (Pathfns.absolute (txt (arg l 0)))));
    ("path.normalize", ("-> Text Text", 1, fun l -> VText (Pathfns.normalize (txt (arg l 0)))));
    ("path.relative-to", ("-> Text Text (Maybe Text)", 2, bin (fun b p -> maybe_text (Pathfns.relative_to (txt b) (txt p)))));
    ("path.under?", ("-> Text Text Bool", 2, bin (fun b p -> boolean (Pathfns.under (txt b) (txt p)))));
    ("text.pad-start", ("-> Num Text Text Text", 3, fun l -> VText (pad Textfns.pad_start l)));
    ("text.pad-end", ("-> Num Text Text Text", 3, fun l -> VText (pad Textfns.pad_end l)));
    ("text.empty?", ("-> Text Bool", 1, fun l -> boolean (txt (arg l 0) = "")));
    ("text.lt?", ("-> Text Text Bool", 2, cmp txt (fun a b -> String.compare a b < 0)));
    ("text.gt?", ("-> Text Text Bool", 2, cmp txt (fun a b -> String.compare a b > 0)));
    ("text.le?", ("-> Text Text Bool", 2, cmp txt (fun a b -> String.compare a b <= 0)));
    ("text.ge?", ("-> Text Text Bool", 2, cmp txt (fun a b -> String.compare a b >= 0)));
    ("array.empty", ("Array a", 0, fun _ -> VArray [||]));
    ("array.push", ("-> a (Array a) (Array a)", 2, bin (fun x a -> VArray (Array.append (arr a) [| x |]))));
    ( "array.get",
      ( "-> Num (Array a) (Maybe a)", 2,
        bin (fun i a ->
            let a = arr a in
            match index i with Some i when in_range i (Array.length a) -> some_v a.(Z.to_int i) | _ -> none_v) ) );
    ( "array.set",
      ( "-> Num a (Array a) (Maybe (Array a))", 3,
        fun l ->
          let a = arr (arg l 2) in
          match index (arg l 0) with
          | Some i when in_range i (Array.length a) -> begin
            let a = Array.copy a in
            a.(Z.to_int i) <- arg l 1;
            some_v (ready (VArray a))
          end
          | _ -> none_v ) );
    ( "float.total-compare",
      ( "-> Float Float Order", 2,
        bin (fun a b -> order_v (1 + compare (total_key (flt a)) (total_key (flt b)))) ) );
    (* 内部名: プレリュードの compare の Num と Text の実装が使う (Map と Set の比較を速くする) *)
    ("#num.compare", ("-> Num Num Order", 2, bin (fun a b -> order_v (1 + Int.min 1 (Int.max (-1) (num_cmp a b))))));
    ("#text.compare", ("-> Text Text Order", 2, bin (fun a b -> order_v (1 + Int.min 1 (Int.max (-1) (String.compare (txt a) (txt b)))))));
    (* math.* の Float の実装 (Num の実装はプレリュードで num.to-float してから呼ぶ) *)
    ("#math.sqrt", ("-> Float Float", 1, fu Float.sqrt));
    ("#math.exp", ("-> Float Float", 1, fu Float.exp));
    ("#math.log", ("-> Float Float", 1, fu Float.log));
    ("#math.sin", ("-> Float Float", 1, fu Float.sin));
    ("#math.cos", ("-> Float Float", 1, fu Float.cos));
    ("#math.tan", ("-> Float Float", 1, fu Float.tan));
    ("#math.floor", ("-> Float Float", 1, fu Float.floor));
    ("#math.ceil", ("-> Float Float", 1, fu Float.ceil));
    ("#math.round", ("-> Float Float", 1, fu round_even));
    ("#math.round-away", ("-> Float Float", 1, fu round_away));
    ("math.pow", ("-> Float Float Float", 2, ff Float.pow));
    (* 内部名: プレリュードの math.abs の Float の実装が使う *)
    ("#float.abs", ("-> Float Float", 1, fun l -> VFloat (Float.abs (flt (arg l 0)))));
    (* 内部名: プレリュードの show の実装だけが使う (利用者は #名前 を書けない) *)
    ("#text.quote", ("-> Text Text", 1, fun l -> VText (quote_text (txt (arg l 0)))));
    ("#show-field", ("-> Text Text", 1, fun l -> VText (show_field (txt (arg l 0)))));
    (* 長い #list の展開に使う (desugar.ml の list_of)。外のリストと各チャンクの骨格 (cons と nil) だけを評価し、
       要素は評価しない。チャンクは cons と nil を並べたリテラルなので、骨格の評価は失敗しない *)
    ( "#list.concat",
      ("-> (List (List a)) (List a)", 1, fun l -> list_of_thunks (List.concat_map list_items (list_items (arg l 0)))) );
    ("array.to-list", ("-> (Array a) (List a)", 1, fun l -> list_of_thunks (Array.to_list (arr (arg l 0)))));
    ("array.of-list", ("-> (List a) (Array a)", 1, fun l -> VArray (Array.of_list (list_items (arg l 0)))));
    (* strict a b: a を弱頭部正規形まで評価してから b を返す (b は末尾の位置で評価する) *)
    ("strict", ("-> a b b", 2, fun l -> VTail (arg l 1)));
    ("random.seed-of", ("-> Num Seed", 1, fun l -> seed_v (Xoshiro.seed_of (int (arg l 0)))));
    ( "random.int",
      ( "-> Num Num Seed (Pair Num Seed)", 3,
        fun l ->
          let v, s = Xoshiro.int (int (arg l 0)) (int (arg l 1)) (seed (arg l 2)) in
          pair_v (ready (VInt v)) (ready (seed_v s)) ) );
    ( "random.float",
      ( "-> Seed (Pair Float Seed)", 1,
        fun l ->
          let v, s = Xoshiro.float (seed (arg l 0)) in
          pair_v (ready (VFloat v)) (ready (seed_v s)) ) );
    ("array.length", ("-> (Array a) Num", 1, fun l -> VInt (Z.of_int (Array.length (arr (arg l 0))))));
    (* ---- Bytes (仕様「Bytes」、D64) ---- *)
    ("bytes.length", ("-> Bytes Num", 1, fun l -> VInt (Z.of_int (String.length (byt (arg l 0))))));
    ( "bytes.get",
      ( "-> Num Bytes (Maybe Num)", 2,
        bin (fun i b ->
            let b = byt b in
            match index i with
            | Some i when in_range i (String.length b) -> some_v (ready (VInt (Z.of_int (Char.code b.[Z.to_int i]))))
            | _ -> none_v) ) );
    ( "bytes.slice",
      ( "-> Num Num Bytes (Maybe Bytes)", 3,
        fun l ->
          let b = byt (arg l 2) in
          let n = Z.of_int (String.length b) in
          match (index (arg l 0), index (arg l 1)) with
          | Some a, Some e when Z.sign a >= 0 && Z.leq a e && Z.leq e n -> some_v (ready (VBytes (String.sub b (Z.to_int a) (Z.to_int (Z.sub e a)))))
          | _ -> none_v ) );
    ("bytes.concat", ("-> Bytes Bytes Bytes", 2, bin (fun a b -> VBytes (byt a ^ byt b))));
    (* 各要素を切り捨てて整数にし、256 で割った余り (0〜255) にする *)
    ( "bytes.of-list",
      ( "-> (List Num) Bytes", 1,
        fun l ->
          let items = list_items (arg l 0) in
          let b = Buffer.create (List.length items) in
          List.iter (fun x -> Buffer.add_char b (Char.chr (Z.to_int (Z.erem (int x) (Z.of_int 256))))) items;
          VBytes (Buffer.contents b) ) );
    ( "bytes.to-list",
      ( "-> Bytes (List Num)", 1,
        fun l -> let b = byt (arg l 0) in list_of_thunks (List.init (String.length b) (fun i -> ready (VInt (Z.of_int (Char.code b.[i])))))) );
    ("bytes.of-text", ("-> Text Bytes", 1, fun l -> VBytes (txt (arg l 0))));
    ( "bytes.to-text",
      ("-> Bytes (Result Text Error)", 1, fun l -> let b = byt (arg l 0) in if String.is_valid_utf_8 b then ok_v (ready (VText b)) else err_e invalid_utf8_e) );
    ( "bytes.to-hex",
      ( "-> Bytes Text", 1,
        fun l -> let b = byt (arg l 0) in VText (String.concat "" (List.init (String.length b) (fun i -> Printf.sprintf "%02x" (Char.code b.[i])))) ) );
    ( "bytes.of-hex",
      ( "-> Text (Result Bytes Error)", 1,
        fun l ->
          let t = txt (arg l 0) in
          let hex c = match c with '0' .. '9' -> Char.code c - 48 | 'a' .. 'f' -> Char.code c - 87 | 'A' .. 'F' -> Char.code c - 55 | _ -> -1 in
          let n = String.length t in
          if n mod 2 <> 0 || String.exists (fun c -> hex c < 0) t then invalid_number ()
          else ok_v (ready (VBytes (String.init (n / 2) (fun i -> Char.chr ((hex t.[2 * i] * 16) + hex t.[(2 * i) + 1])))))) );
    (* 内部名: プレリュードの Bytes の =、compare、show の実装が使う *)
    ("#bytes.eq?", ("-> Bytes Bytes Bool", 2, cmp byt String.equal));
    ("#bytes.compare", ("-> Bytes Bytes Order", 2, bin (fun a b -> order_v (1 + Int.min 1 (Int.max (-1) (String.compare (byt a) (byt b)))))));
    ( "#bytes.show",
      ( "-> Bytes Text", 1,
        fun l -> let b = byt (arg l 0) in VText ("#bytes(" ^ String.concat " " (List.init (String.length b) (fun i -> string_of_int (Char.code b.[i]))) ^ ")") ) );
    (* デバッグ (仕様「デバッグ」、D62): 評価されたときに msg を標準エラー出力に書き、x を返す *)
    ("debug.trace", ("-> Text a a", 2, fun l -> !err_fn (txt (arg l 0) ^ "\n"); VTail (arg l 1)));
  ]

(* 呼ぶ前に評価しない引数の位置 (それ以外の引数は正格) *)
let lazy_args = ref [ ("array.push", [ 0 ]); ("array.set", [ 1 ]); ("strict", [ 1 ]); ("debug.trace", [ 1 ]) ]

let table = table @ List.map (fun (n, (t, (k, f))) -> (n, (t, k, f))) io_table
let io_names = List.map fst io_table

(* ほかのモジュール (Extern) が足す組み込み関数 *)
let extra : (string * (string * int * (thunk list -> value))) list ref = ref []

let find name = match List.assoc_opt name table with Some x -> Some x | None -> List.assoc_opt name !extra

let value name =
  match find name with
  | Some (_, 0, f) -> f []
  | Some (_, n, f) ->
      let lz = if List.mem name io_names then List.init n Fun.id else Option.value ~default:[] (List.assoc_opt name !lazy_args) in
      VPrim ({ pname = name; parity = n; pstrict = List.filter (fun i -> not (List.mem i lz)) (List.init n Fun.id); pfn = f }, [])
  | None -> raise Not_found
