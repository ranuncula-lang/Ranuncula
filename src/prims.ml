(* The implementation's private API (built-in functions)

   Types are written as Ranuncula type expressions and interpreted in the type environment at the point of use
   (Bool and Maybe are defined in the prelude).
   Sum-type values are Scott-encoded, so on the OCaml side too they are built as functions choosing an arm. *)
open Runtime

let prim ?(strict = true) pname parity pfn =
  VPrim ({ pname; parity; pstrict = (if strict then List.init parity Fun.id else []); pfn }, [])

let arg l i = List.nth l i

(* sum-type values are Scott-encoded: a function taking n arms and passing the fields to the k-th arm *)
let cons_code = App (Ref (0, 1), [ Ref (1, 0); Ref (1, 1) ])

(* the body expression is shared per (k, number of fields) (not built per list node) *)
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
(* Order values (take arms in the order lt eq gt) *)
let order_v k = ctor_v 3 k []

(* Error values (in the constructor order of reference "Error") *)
let invalid_number_e = ctor_v 8 0 []
let out_of_range_e = ctor_v 8 1 []
let division_by_zero_e = ctor_v 8 2 []
let file_not_found_e path = ctor_v 8 3 [ ready (VText path) ]
let permission_denied_e path = ctor_v 8 4 [ ready (VText path) ]
let io_error_e msg = ctor_v 8 5 [ ready (VText msg) ]
let invalid_regex_e msg = ctor_v 8 6 [ ready (VText msg) ]
let invalid_utf8_e = ctor_v 8 7 []
let err_e e = err_v (ready e)

(* Run values *)
let run_v code out err = ctor_v 1 0 [ ready (VInt (Z.of_int code)); ready (VText out); ready (VText err) ]

(* IEEE 754 totalOrder (reference "Float.total-compare") *)
let total_key x = let k = Int64.bits_of_float x in if Int64.compare k 0L < 0 then Int64.logxor k Int64.max_int else k

(* round to the nearest integer, ties to even (roundTiesToEven) *)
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

(* Num values (Rat.t; integers too) *)
let numq th = match force th with VInt i -> Rat.of_bigint i | VRat q -> q | _ -> Errors.internal "not a Num"

(* counts, sizes, lengths, widths, digit counts: truncated if not an integer (D61) *)
let int th = match force th with VInt i -> i | VRat q -> Num.trunc q | _ -> Errors.internal "not a Num"

(* positions: None if not an integer (treated as out of range; D61) *)
let index th = match force th with VInt i -> Some i | VRat _ -> None | _ -> Errors.internal "not a Num"

let flt th = match force th with VFloat f -> f | _ -> Errors.internal "not a Float"
let txt th = match force th with VText s -> s | _ -> Errors.internal "not a Text"
let byt th = match force th with VBytes s -> s | _ -> Errors.internal "not a Bytes"
let arr th = match force th with VArray a -> a | _ -> Errors.internal "not an Array"

(* ---- Num (exact rationals; D61) ----
   Integers are computed in Z (the fast integer path). If either side is a fraction, compute with Q and normalize with Runtime.num_v *)
let num_bin fz fq a b =
  match (force a, force b) with
  | VInt x, VInt y -> fz x y
  | _ -> fq (numq a) (numq b)

let num_add = num_bin (fun x y -> VInt (Z.add x y)) (fun x y -> num_v (Rat.add x y))
let num_sub = num_bin (fun x y -> VInt (Z.sub x y)) (fun x y -> num_v (Rat.sub x y))
let num_mul = num_bin (fun x y -> VInt (Z.mul x y)) (fun x y -> num_v (Rat.mul x y))

(* exact division. Division by 0 gives 0 *)
let num_div =
  num_bin
    (fun x y -> if Z.sign y = 0 then VInt Z.zero else num_v (Rat.make x y))
    (fun x y -> if Rat.sign y = 0 then VInt Z.zero else num_v (Rat.div x y))

(* quotient and remainder of Euclidean division. Division by 0 gives 0 *)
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
      (* the limit is 2^40 (compared in Z; the browser build with 31-bit int cannot build 1 lsl 40) *)
      else if Z.gt y Num.pow_big || not (Z.fits_int y) then Runtime.out_of_memory ()
      else
        (* B1, C1: the size of the result before Z.pow (GMP cannot hold more than about 2^37 bits) *)
        let bits = Z.mul (Z.of_int (Z.numbits x)) y in
        if Z.gt bits Num.pow_bits_max then Runtime.out_of_memory ();
        Runtime.check_alloc (Z.div bits (Z.of_int 8));
        VInt (Z.pow x (Z.to_int y))
  | _ -> num_v (Num.pow ~too_big:Runtime.out_of_memory (numq a) (int e))

let num_text th = match force th with VInt i -> Z.to_string i | VRat q -> Num.to_text q | _ -> "?"

(* finite values exactly, nan and infinity give 0 (reference "Rules of arithmetic") *)
let float_to_num x = num_v (Num.of_float x)

(* ---- Float ---- *)
let float_div a b =
  if b = 0.0 then
    if a = 0.0 || Float.is_nan a then Float.nan else Float.copy_sign Float.infinity a *. Float.copy_sign 1.0 b
  else a /. b

(* reference "Rules of arithmetic": compute a - |b| * floor(a / |b|) step by step with IEEE 754 operations *)
let float_mod a b =
  let m = Float.abs b in
  a -. (m *. Float.floor (a /. m))

(* Write a finite non-negative value with the fewest digits that round-trip (reference "inspect format").
   1e21 or more, or less than 1e-7 (except 0), uses exponent notation (the mantissa includes a decimal point); otherwise decimal form *)
let float_repr x =
  if x = 0.0 then "0.0"
  else begin
    (* find the shortest mantissa with %.*e: d.ddd e±XX *)
    let rec shortest p =
      let s = Printf.sprintf "%.*e" p x in
      if p >= 16 || float_of_string s = x then s else shortest (p + 1)
    in
    let s = shortest 0 in
    let k = String.index s 'e' in
    let mant = String.sub s 0 k and exp = int_of_string (String.sub s (k + 1) (String.length s - k - 1)) in
    let digits = String.concat "" (String.split_on_char '.' mant) in
    (* 0.26 (C-10): if several candidates with the same number of digits round-trip, take the one closest to the value (if equal, the one with an even last digit).
       Instead of relying on printf rounding (the browser build uses JS toExponential, which rounds ties up), compare exactly with the neighbor candidates *)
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
    (* remove trailing 0s (keep the first digit) *)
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
      let point = exp + 1 (* number of digits before the decimal point *) in
      if point <= 0 then "0." ^ String.make (- point) '0' ^ digits
      else if point >= len then digits ^ String.make (point - len) '0' ^ ".0"
      else String.sub digits 0 point ^ "." ^ String.sub digits point (len - point)
  end

(* digit count (truncated integer; 0 if negative, out_of_memory if too large) *)
let digits_count n = if Z.sign n < 0 then 0 else if Z.gt n (Z.of_int 100_000) then Runtime.out_of_memory () else Z.to_int n

(* float.to-fixed (D43): round the exact binary value to n fractional digits (ties to even) *)
let to_fixed n x =
  if Float.is_nan x then "nan"
  else if x = Float.infinity then "inf"
  else if x = Float.neg_infinity then "-inf"
  else begin
    let n = digits_count n in
    let fr, ex = Float.frexp (Float.abs x) in
    (* |x| = m * 2^e (m is a 53-bit integer) *)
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
    (* negative numbers start with -. Not added if the rounded result is 0 (N52) *)
    if x < 0.0 && String.exists (fun c -> c >= '1' && c <= '9') body then "-" ^ body else body
  end

let float_text x =
  if Float.is_nan x then "nan"
  else if x = Float.infinity then "inf"
  else if x = Float.neg_infinity then "-inf"
  else if Float.sign_bit x then "-" ^ float_repr (Float.neg x)
  else float_repr x

(* inspect for Float (reference "inspect format"): finite values end with f. nan, inf, -inf *)
(* inspect of Float (A68-29): finite values end with f; the others are written with the names that give them back *)
let float_show x =
  if Float.is_nan x then "Float.nan" else if x = Float.infinity then "Float.inf" else if x = Float.neg_infinity then "(~ Float.inf)" else float_text x ^ "f"

let _utf8_length s =
  let n = ref 0 in
  String.iter (fun c -> if Char.code c land 0xC0 <> 0x80 then incr n) s;
  !n

(* take the elements (thunks) of a Scott-encoded list in order *)
let nil_arm = ready (VHit (0, []))
let cons_arm = ready (prim ~strict:false "<cons>" 2 (fun l -> VHit (1, l)))

(* "thunks calling the same built-in" made by built-ins (Coll.lazy_app) are called without the evaluator *)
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

(* read one list node: Some (head, rest) or None (empty) *)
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

(* reference "Text.to-num": the same form as a numeric literal without f (no surrounding whitespace accepted).
   Forms whose exponent is too large give err out-of-range (0.26, A-8; absolute values up to 10000 are always ok) *)
let text_to_num th =
  match Numlit.parse_full (txt th) with
  | Ok (Numlit.Num q) -> ok_v (ready (num_v q))
  | Error Numlit.Too_big -> err_e out_of_range_e
  | _ -> invalid_number ()

(* helpers for the inspect format (reference "inspect format") *)
(* inspect form of Text (reference "inspect format", 0.26 C-3): quotes, backslashes, line feeds, tabs and carriage returns are escaped. Other control characters
   (C0 U+0000-U+001F and U+007F, C1 U+0080-U+009F; N119, the same range as the escaping of diagnostics, S5) and
   invisible characters (except U+0020) become \u{uppercase hex}. Parts of emoji sequences (U+200D, U+FE0F, tag characters) are kept *)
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

(* Bracket rule of reference "inspect format" (0.26, C-4): read the result of inspect with the lexical and grammar rules; if it reads as
   one atom, it is not bracketed (an empty string too). Everything else (an application of 2 or more atoms, anything containing `,`,
   anything syntactically invalid) is bracketed *)
let is_one_atom s =
  let open Lexer in
  let src = Errors.make_source "inspect" s in
  match (try Some (Array.of_list (tokenize src)) with _ -> None) with
  | None -> false
  | Some toks -> (
      let n = Array.length toks in
      match toks.(0).tok with
      | Name _ | Num _ | Float _ | Str _ | Interp _ -> n = 2
      | Sym ("(" | "[" | "%{" | "#record(" | "#copy(" | "#re(") ->
          (* one bracket pair that spans the whole text *)
          let depth = ref 0 and close = ref (-1) in
          Array.iteri
            (fun j t ->
              match t.tok with
              | Sym ("(" | "[" | "{" | "%{" | "#record(" | "#copy(" | "#re(") -> incr depth
              | Sym (")" | "]" | "}") -> decr depth; if !depth = 0 && !close < 0 then close := j
              | _ -> ())
            toks;
          !close = n - 2
      | _ -> false)

let show_field s = if s = "" || is_one_atom s then s else "(" ^ s ^ ")"

(* ---- input/output (reference "Io and input/output") ----
   I/O functions only return an Io value holding the operation (action); they cause nothing.
   Io_exec performs it by interpreting the value of main.main. *)
exception Exit_code of int

let out_fn : (string -> unit) ref = ref print_string
let err_fn : (string -> unit) ref = ref (fun s -> flush stdout; prerr_string s; flush stderr)
(* return one line including the trailing \n if any (so that \r not followed by \n stays in the line content; 0.27, N80) *)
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

(* replace invalid UTF-8 with U+FFFD (N41, N44) *)
let utf8_lossy = Errors.utf8_lossy

(* arguments returned by io.args (N41) *)
let visible_args () = List.map utf8_lossy !program_args

(* environment variables for which io.env returns some ("name=value"; N41: passed to WASI extensions) *)
let visible_env () =
  Sysio.environment ()
  |> List.filter (fun kv ->
         String.is_valid_utf_8 kv
         && match String.index_opt kv '=' with Some k -> Sysio.getenv (String.sub kv 0 k) = Some (String.sub kv (k + 1) (String.length kv - k - 1)) | None -> false)

(* read a string instead of standard input (for tests) *)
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


(* Pair and Seed values *)
let pair_v a b = ctor_v 1 0 [ a; b ]
let seed_v s = VText (Xoshiro.to_bytes s)
let seed th = Xoshiro.of_bytes (txt th)

(* exit code: values outside 0 to 255 (including negatives) give 1 (reference "Io.exit", "Extensions"). Non-integers also give 1 (not truncated; 0.26, A-5) *)
let exit_code c = if Z.geq c Z.zero && Z.leq c (Z.of_int 255) then Z.to_int c else 1

(* a function that takes its argument unevaluated and returns an Io value holding the operation *)
let action ?(fails = false) ?(stdio = false) aname parity arun = (parity, fun args -> VIo (IoAct ({ aname; arun; afails = fails; astdio = stdio }, args)))

(* ---- running a computation (A43): operations, deep handlers and resume ----
   The frames of the running computation are a list (top first), not the OCaml stack, so loops such as
   `loop: do { Io.println "x", loop }` run in constant memory.
   An operation looks for the innermost handler with an arm for it. The frames up to that handler (included) are the
   continuation: `resume v` pushes them back and returns v (deep handlers). An operation of Io without a handler is given to
   perform (Rana performs it at the entry; Test.run-io and Eff.run give their own) *)
let resume_twice () = Errors.runtime_err (Msg.p "R0009" "`resume` was used twice for the same operation (an operation can be resumed at most once)")

let unhandled key = Errors.internal ("unhandled operation " ^ key)

let run_eff ~(perform : action -> thunk list -> value) (start : thunk) : thunk =
  let as_io th = match force th with VIo io -> io | _ -> Errors.internal "tried to run a value that is not Eff" in
  (* nh: number of KHandle frames in ks (no search when there is none) *)
  let rec exec io ks nh =
    match io with
    | IoPure th -> return th ks nh
    | IoThen (a, f) -> exec (as_io a) (KThen f :: ks) nh
    | IoAll l -> (
        match list_items l with
        | [] -> return (ready nil_v) ks nh
        | first :: rest -> exec (as_io first) (KAll (rest, []) :: ks) nh)
    | IoAct (a, args) -> (
        match if nh = 0 then None else find a.aname ks [] with
        | Some found -> invoke found args nh
        | None ->
            let v = perform a args in
            if not a.afails then return (ready v) ks nh
            else
              match select_fast v with
              | Some (0, [ x ]) -> return x ks nh
              | Some (1, [ e ]) -> op "Fail.fail" [ e ] ks nh
              | _ -> Errors.internal "an action did not return a Result")
    | IoOp (key, args) -> op key args ks nh
    | IoHandle (c, h) -> exec (as_io c) (KHandle h :: ks) (nh + 1)
    | IoResume (r, v) ->
        if r.used then resume_twice ();
        r.used <- true;
        let k = List.length (List.filter (function KHandle _ -> true | _ -> false) r.kframes) in
        return v (r.kframes @ ks) (nh + k)
  and op key args ks nh = match if nh = 0 then None else find key ks [] with Some found -> invoke found args nh | None -> unhandled key
  and find key ks acc =
    match ks with
    | [] -> None
    | (KHandle h as f) :: rest -> (
        match List.find_opt (fun (k, _, _) -> k = key) h.hops with
        | Some (_, fn, wrap) -> Some (fn, wrap, List.rev (f :: acc), rest)
        | None -> find key rest (f :: acc))
    | f :: rest -> find key rest (f :: acc)
  and invoke (fn, wrap, captured, rest) args nh =
    let r = { kframes = captured; used = false } in
    let resume = prim ~strict:false "resume" 1 (fun l -> VIo (IoResume (r, arg l 0))) in
    let nh = nh - List.length (List.filter (function KHandle _ -> true | _ -> false) captured) in
    let v = apply (force fn) (args @ [ ready resume ]) in
    if wrap then return (ready v) rest nh else exec (as_io (ready v)) rest nh
  and return th ks nh =
    match ks with
    | [] -> th
    | KThen f :: ks -> exec (as_io (ready (apply (force f) [ th ]))) ks nh
    | KAll (rest, acc) :: ks -> (
        let acc = th :: acc in
        match rest with
        | [] -> return (ready (list_of_thunks (List.rev acc))) ks nh
        | next :: rest -> exec (as_io next) (KAll (rest, acc) :: ks) nh)
    | KHandle h :: ks -> (
        match h.hpure with
        | None -> return th ks (nh - 1)
        | Some (fn, wrap) ->
            let v = apply (force fn) [ th ] in
            if wrap then return (ready v) ks (nh - 1) else exec (as_io (ready v)) ks (nh - 1))
  in
  exec (as_io start) [] 0

(* an operation of a declared effect: a function of n arguments (n = 0: the computation itself) *)
let perform_value key n =
  if n = 0 then VIo (IoOp (key, [])) else prim ~strict:false key n (fun l -> VIo (IoOp (key, l)))

(* code of `handle c | arms`: the computation, then the arm functions *)
let handle_code cc (ops : (string * code * bool) list) (pure : (code * bool) option) =
  let n = List.length ops in
  let p =
    prim ~strict:false "#handle" (1 + n + if pure = None then 0 else 1) (fun l ->
        let c = List.hd l in
        let fns = List.tl l in
        let hops = List.mapi (fun i (k, _, w) -> (k, List.nth fns i, w)) ops in
        let hpure = match pure with Some (_, w) -> Some (List.nth fns n, w) | None -> None in
        VIo (IoHandle (c, { hops; hpure })))
  in
  App (lit p, (cc :: List.map (fun (_, c, _) -> c) ops) @ match pure with Some (c, _) -> [ c ] | None -> [])

(* Eff.run: a computation without effects *)
let eff_run th = VTail (run_eff ~perform:(fun a _ -> unhandled a.aname) th)

(* Test.run-io (A43-14): standard input and output only; the given lines are the input, the output lines are returned *)
let test_run_io lines comp =
  let input = String.concat "" (List.map (fun l -> txt l ^ "\n") (list_items lines)) in
  let out = Buffer.create 64 in
  let saved = (!out_fn, !err_fn, !read_line_fn, !read_all_fn) in
  let restore () = let o, e, rl, ra = saved in out_fn := o; err_fn := e; read_line_fn := rl; read_all_fn := ra in
  Fun.protect ~finally:restore (fun () ->
      set_input input;
      out_fn := Buffer.add_string out;
      err_fn := (fun _ -> ());
      (* allowed by the operation itself, never by its name: an extern function named like a built-in is not allowed (A1) *)
      let perform a args =
        if a.astdio then a.arun args
        else Errors.runtime_err (Msg.p "R0010" "Test.run-io: the operation `%s` is not standard input or output (handle it with `handle`)" a.aname)
      in
      let v = run_eff ~perform comp in
      ignore (force v);
      let text = Buffer.contents out in
      let ls = if text = "" then [] else String.split_on_char '\n' (if text.[String.length text - 1] = '\n' then String.sub text 0 (String.length text - 1) else text) in
      pair_v (ready (list_of_thunks (List.map (fun l -> ready (VText l)) ls))) v)

let sys_error_e path = function
  | Sysio.Not_found -> file_not_found_e path
  | Sysio.Denied -> permission_denied_e path
  | Sysio.Other m -> io_error_e m

(* io.list-dir: sort entry names by code point (same as UTF-8 byte order) *)
let list_dir path =
  match Sysio.list_dir path with
  | Ok a ->
      let names = List.sort String.compare a in
      (* Text is UTF-8, so a name that is not valid UTF-8 is a failure (N40, stated in 0.17.0) *)
      if not (List.for_all String.is_valid_utf_8 names) then err_e (io_error_e (path ^ (": contains a name that is not valid UTF-8")))
      else ok_v (ready (list_of_thunks (List.map (fun n -> ready (VText n)) names)))
  | Error e -> err_e (sys_error_e path e)

(* io.glob (D51): err if the folder of the fixed part cannot be read *)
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

(* io.read-line removes both \n and \r\n at the end of a line (0.26, C-9) *)
(* remove \n or \r\n at the end of a line. \r not followed by \n is kept (0.27, N80; same as text.lines) *)
let strip_cr s =
  let n = String.length s in
  if n >= 2 && s.[n - 2] = '\r' && s.[n - 1] = '\n' then String.sub s 0 (n - 2)
  else if n >= 1 && s.[n - 1] = '\n' then String.sub s 0 (n - 1)
  else s

let write_file path content =
  match Sysio.write_file path content with Ok () -> ok_v (ready unit_v) | Error e -> err_e (sys_error_e path e)

(* start another program and wait for it to finish *)
let run_program prog args input =
  match Sysio.run_program prog args input with
  | Ok (code, out, err) -> ok_v (ready (run_v code out err))
  | Error e -> err_e (sys_error_e prog e)

let io_table : (string * (string * (int * (thunk list -> value)))) list =
  [
    ("Io.print", ("Text -> Io Unit", action ~stdio:true "Io.print" 1 (fun l -> !out_fn (txt (arg l 0)); unit_v)));
    ("Io.println", ("Text -> Io Unit", action ~stdio:true "Io.println" 1 (fun l -> !out_fn (txt (arg l 0) ^ "\n"); unit_v)));
    ("Io.eprint", ("Text -> Io Unit", action ~stdio:true "Io.eprint" 1 (fun l -> !err_fn (txt (arg l 0)); unit_v)));
    ("Io.eprintln", ("Text -> Io Unit", action ~stdio:true "Io.eprintln" 1 (fun l -> !err_fn (txt (arg l 0) ^ "\n"); unit_v)));
    ( "Io.read-line",
      ("Io (Maybe Text)", action ~stdio:true "Io.read-line" 0 (fun _ -> match !read_line_fn () with Some s -> some_v (ready (VText (utf8_lossy (strip_cr s)))) | None -> none_v)) );
    (* if standard input is not valid UTF-8, invalid parts become U+FFFD (N44, 0.18.0) *)
    ("Io.read-all", ("Io Text", action ~stdio:true "Io.read-all" 0 (fun _ -> VText (utf8_lossy (!read_all_fn ())))));
    ( "Io.read-file", ( "Text -> Eff {Io (Fail Error)} Text", action ~fails:true "Io.read-file" 1 (fun l -> read_file (txt (arg l 0)))));
    (* D64: read and write the content as raw bytes (not checked as UTF-8) *)
    ("Io.read-all-bytes", ("Io Bytes", action "Io.read-all-bytes" 0 (fun _ -> VBytes (!read_all_fn ()))));
    ( "Io.read-bytes",
      ( "Text -> Eff {Io (Fail Error)} Bytes",
        action ~fails:true "Io.read-bytes" 1 (fun l ->
            let p = txt (arg l 0) in
            match Sysio.read_file p with Ok s -> ok_v (ready (VBytes s)) | Error e -> err_e (sys_error_e p e)) ) );
    ( "Io.write-bytes",
      ( "Text -> Bytes -> Eff {Io (Fail Error)} Unit", action ~fails:true "Io.write-bytes" 2 (fun l -> write_file (txt (arg l 0)) (byt (arg l 1)))) );
    ( "Io.write-file",
      ( "Text -> Text -> Eff {Io (Fail Error)} Unit", action ~fails:true "Io.write-file" 2 (fun l -> write_file (txt (arg l 0)) (txt (arg l 1)))) );
    ( "Io.args",
      ("Io (List Text)", action "Io.args" 0 (fun _ -> list_of_thunks (List.map (fun a -> ready (VText a)) (visible_args ())))) );
    ( "Io.exit",
      ( "Num -> Io a",
        action "Io.exit" 1 (fun l -> raise (Exit_code (match force (arg l 0) with VInt c -> exit_code c | _ -> 1))) ) );
    ( "Io.run",
      ( "Text -> List Text -> Text -> Eff {Io (Fail Error)} Run",
        action ~fails:true "Io.run" 3 (fun l ->
            let args = List.map txt (list_items (arg l 1)) in
            run_program (txt (arg l 0)) args (txt (arg l 2))) ) );
    ("Io.now", ("Io Num", action "Io.now" 0 (fun _ -> VInt (Z.of_float (Float.floor (Sysio.now_ms ()))))));
    ("Io.monotonic", ("Io Num", action "Io.monotonic" 0 (fun _ -> num_v (Rat.make (Z.of_int64 (Sysio.monotonic_ns ())) (Z.of_int 1_000_000)))));
    ("#Io.seed", ("Io Seed", action "#Io.seed" 0 (fun _ -> seed_v (Xoshiro.from_os ()))));
    ( "Io.env",
      ( "Text -> Io (Maybe Text)",
        action "Io.env" 1 (fun l ->
            (* values that are not valid UTF-8 are treated as absent (N40, stated in 0.17.0) *)
            match Sysio.getenv (txt (arg l 0)) with Some v when String.is_valid_utf_8 v -> some_v (ready (VText v)) | _ -> none_v) ) );
    ( "Io.list-dir", ( "Text -> Eff {Io (Fail Error)} (List Text)", action ~fails:true "Io.list-dir" 1 (fun l -> list_dir (txt (arg l 0)))));
    ( "Io.remove-file",
      ( "Text -> Eff {Io (Fail Error)} Unit", action ~fails:true "Io.remove-file" 1 (fun l -> let p = txt (arg l 0) in match Sysio.remove_file p with Ok () -> ok_v (ready unit_v) | Error e -> err_e (sys_error_e p e))) );
    ( "Io.make-dir",
      ( "Text -> Eff {Io (Fail Error)} Unit", action ~fails:true "Io.make-dir" 1 (fun l -> let p = txt (arg l 0) in match Sysio.make_dir p with Ok () -> ok_v (ready unit_v) | Error e -> err_e (sys_error_e p e))) );
    ("Io.exists?", ("Text -> Io Bool", action "Io.exists?" 1 (fun l -> boolean (Sysio.exists (txt (arg l 0))))));
    ("Io.file?", ("Text -> Io Bool", action "Io.file?" 1 (fun l -> boolean (Sysio.is_file (txt (arg l 0))))));
    ("Io.dir?", ("Text -> Io Bool", action "Io.dir?" 1 (fun l -> boolean (Sysio.is_dir (txt (arg l 0))))));
    ("Io.current-dir", ("Io Text", action "Io.current-dir" 0 (fun _ -> VText (utf8_lossy (Sysio.current_dir ())))));
    ( "Io.glob", ( "Text -> Eff {Io (Fail Error)} (List Text)", action ~fails:true "Io.glob" 1 (fun l -> glob (txt (arg l 0)))));
    ( "Io.real-path",
      ( "Text -> Eff {Io (Fail Error)} Text", action ~fails:true "Io.real-path" 1 (fun l -> let p = txt (arg l 0) in match Sysio.real_path p with Ok r when String.is_valid_utf_8 r -> ok_v (ready (VText r)) | Ok _ -> err_e (io_error_e (p ^ (": contains a name that is not valid UTF-8"))) | Error e -> err_e (sys_error_e p e))) );
    ("#Eff.pure", ("a -> Eff r a", (1, fun l -> VIo (IoPure (arg l 0)))));
    ("#Eff.then", ("Eff r a -> (a -> Eff r b) -> Eff r b", (2, fun l -> VIo (IoThen (arg l 0, arg l 1)))));
    (* adds Io to the row of a computation (Random.with-io): the value itself is unchanged *)
    ("#Eff.add-io", ("Eff {..r} a -> Eff {Io ..r} a", (1, fun l -> force (arg l 0))));
    ("#Io.all", ("List (Eff r a) -> Eff r (List a)", (1, fun l -> VIo (IoAll (arg l 0)))));
    ("Eff.run", ("Eff {} a -> a", (1, fun l -> eff_run (arg l 0))));
    ("Test.run-io", ("List Text -> Eff {Io} a -> Pair (List Text) a", (2, fun l -> test_run_io (arg l 0) (arg l 1))));
  ]

let maybe_text = function Some t -> some_v (ready (VText t)) | None -> none_v
let texts l = list_of_thunks (List.map (fun s -> ready (VText s)) l)

(* text.pad-start / text.pad-end: out of memory if the width is too large *)
let pad f l =
  let w = int (arg l 0) and fill = txt (arg l 1) and s = txt (arg l 2) in
  if Z.sign w <= 0 then s
  else if Z.gt w (Z.of_int (Sys.max_string_length / 8)) then (if fill = "" then s else Runtime.out_of_memory ())
  else f (Z.to_int w) fill s

let in_range i n = Z.sign i >= 0 && Z.lt i (Z.of_int n)

let bin f = function [ a; b ] -> f a b | l -> f (arg l 0) (arg l 1)
(* if the result is NaN, make it a NaN with positive sign (0.26, C-1; e.g. 0/0 on x86 produces a negative NaN) *)
let canon x = if Float.is_nan x then Float.copy_sign Float.nan 1.0 else x
let ff f = bin (fun a b -> VFloat (canon (f (flt a) (flt b))))
let fu f = fun l -> VFloat (canon (f (flt (arg l 0))))
let cmp conv f = bin (fun a b -> boolean (f (conv a) (conv b)))

(* strict-deep v (N108): evaluate v and everything inside it (the fields of constructors, the elements of arrays, the keys
   and values of maps and sets), then return v. Functions and Eff computations are values whose insides are not evaluated.
   A work stack instead of recursion, so long lists use no OCaml stack. Data without an end (ones: Cons 1 ones) never finishes *)
let strict_deep l =
  let v0 = arg l 0 in
  let work = Stack.create () in
  Stack.push v0 work;
  while not (Stack.is_empty work) do
    tick ();
    let v = force (Stack.pop work) in
    match v with
    | VArray a -> for i = Array.length a - 1 downto 0 do Stack.push a.(i) work done
    | VTree t ->
        let rec walk = function Tip -> () | Bin (_, k, x, a, b) -> walk b; Stack.push x work; Stack.push k work; walk a in
        walk t
    | VClo _ -> (
        (* the form constructors build; any other closure is a function *)
        match select_fast v with Some (_, fields) -> List.iter (fun f -> Stack.push f work) (List.rev fields) | None -> ())
    | _ -> ()
  done;
  VTail v0

(* name: (type, number of arguments, implementation). 0 arguments means a constant (the implementation ignores its arguments) *)
let table : (string * (string * int * (thunk list -> value))) list =
  [
    ("#Num.add", ("Num -> Num -> Num", 2, bin num_add));
    ("#Num.sub", ("Num -> Num -> Num", 2, bin num_sub));
    ("#Num.mul", ("Num -> Num -> Num", 2, bin num_mul));
    (* reference "Rules of arithmetic": / and num.div are exact division, num.quot is the Euclidean quotient (0.26, B-8), mod the remainder. Division by 0 gives 0 *)
    ("#Num.divide", ("Num -> Num -> Num", 2, bin num_div));
    ("Num.quot", ("Num -> Num -> Num", 2, bin (fun a b -> fst (num_ediv a b))));
    ("#Num.mod", ("Num -> Num -> Num", 2, bin (fun a b -> snd (num_ediv a b))));
    ( "Num.checked-div",
      ( "Num -> Num -> Result Error Num", 2,
        bin (fun a b -> if Rat.sign (numq b) = 0 then err_e division_by_zero_e else ok_v (ready (num_div a b))) ) );
    ( "Num.checked-mod",
      ( "Num -> Num -> Result Error Num", 2,
        bin (fun a b -> if Rat.sign (numq b) = 0 then err_e division_by_zero_e else ok_v (ready (snd (num_ediv a b)))) ) );
    ("#Num.pow", ("Num -> Num -> Num", 2, bin num_pow));
    ("#Num.neg", ("Num -> Num", 1, fun l -> match force (arg l 0) with VInt i -> VInt (Z.neg i) | _ -> num_v (Rat.neg (numq (arg l 0)))));
    ("#Num.eq?", ("Num -> Num -> Bool", 2, bin (fun a b -> boolean (num_cmp a b = 0))));
    ("#Num.lt?", ("Num -> Num -> Bool", 2, bin (fun a b -> boolean (num_cmp a b < 0))));
    ("#Num.gt?", ("Num -> Num -> Bool", 2, bin (fun a b -> boolean (num_cmp a b > 0))));
    ("#Num.le?", ("Num -> Num -> Bool", 2, bin (fun a b -> boolean (num_cmp a b <= 0))));
    ("#Num.ge?", ("Num -> Num -> Bool", 2, bin (fun a b -> boolean (num_cmp a b >= 0))));
    ("#Num.to-text", ("Num -> Text", 1, fun l -> VText (num_text (arg l 0))));
    ("Num.to-float", ("Num -> Float", 1, fun l -> VFloat (Num.to_float (numq (arg l 0)))));
    ("Num.to-fixed", ("Num -> Num -> Text", 2, bin (fun n x -> VText (Num.to_fixed (digits_count (int n)) (numq x)))));
    ("Num.integer?", ("Num -> Bool", 1, fun l -> boolean (match force (arg l 0) with VInt _ -> true | _ -> false)));
    ("Num.numerator", ("Num -> Num", 1, fun l -> VInt (numq (arg l 0)).num));
    ("Num.denominator", ("Num -> Num", 1, fun l -> VInt (numq (arg l 0)).den));
    (* internal: truncation (turns count-like arguments into integers in the prelude), floor, ceiling, rounding *)
    ("#Num.trunc", ("Num -> Num", 1, fun l -> VInt (int (arg l 0))));
    ("#Num.floor", ("Num -> Num", 1, fun l -> VInt (Num.floor (numq (arg l 0)))));
    ("#Num.ceil", ("Num -> Num", 1, fun l -> VInt (Num.ceil (numq (arg l 0)))));
    ("#Num.round", ("Num -> Num", 1, fun l -> VInt (Num.round_even (numq (arg l 0)))));
    ("#Num.round-away", ("Num -> Num", 1, fun l -> VInt (Num.round_away (numq (arg l 0)))));
    ("#Float.add", ("Float -> Float -> Float", 2, ff ( +. )));
    ("#Float.sub", ("Float -> Float -> Float", 2, ff ( -. )));
    ("#Float.mul", ("Float -> Float -> Float", 2, ff ( *. )));
    ("#Float.div", ("Float -> Float -> Float", 2, ff float_div));
    ("#Float.mod", ("Float -> Float -> Float", 2, ff float_mod));
    ("#Float.pow", ("Float -> Float -> Float", 2, ff Float.pow));
    ("#Float.neg", ("Float -> Float", 1, fun l -> VFloat (Float.neg (flt (arg l 0)))));
    ("#Float.eq?", ("Float -> Float -> Bool", 2, cmp flt (fun a b -> a = b)));
    ("#Float.lt?", ("Float -> Float -> Bool", 2, cmp flt (fun a b -> a < b)));
    ("#Float.gt?", ("Float -> Float -> Bool", 2, cmp flt (fun a b -> a > b)));
    ("#Float.le?", ("Float -> Float -> Bool", 2, cmp flt (fun a b -> a <= b)));
    ("#Float.ge?", ("Float -> Float -> Bool", 2, cmp flt (fun a b -> a >= b)));
    ("#Float.to-text", ("Float -> Text", 1, fun l -> VText (float_text (flt (arg l 0)))));
    ("#Float.inspect", ("Float -> Text", 1, fun l -> VText (float_show (flt (arg l 0)))));
    ("Float.to-fixed", ("Num -> Float -> Text", 2, bin (fun n x -> VText (to_fixed (int n) (flt x)))));
    ("Float.to-num", ("Float -> Num", 1, fun l -> float_to_num (flt (arg l 0))));
    ("#Float.nan", ("Float", 0, fun _ -> VFloat (canon Float.nan)));
    (* failure reason of test.eq (0.27, D65) *)
    ("#Test.eq-reason", ("Text -> Text -> Text -> Text", 3, fun l -> VText (Printf.sprintf "%s: actual %s, expected %s" (txt (arg l 0)) (txt (arg l 1)) (txt (arg l 2)))));
    ("#Float.inf", ("Float", 0, fun _ -> VFloat Float.infinity));
    ("#Text.concat", ("Text -> Text -> Text", 2, bin (fun a b -> VText (txt a ^ txt b))));
    ("#Text.length", ("Text -> Num", 1, fun l -> VInt (Z.of_int (Grapheme.length (txt (arg l 0))))));
    ( "Text.get",
      ( "Num -> Text -> Maybe Text", 2,
        bin (fun i t ->
            let t = txt t in
            match index i with
            | Some i when Z.sign i >= 0 && Z.fits_int i -> (match Grapheme.nth t (Z.to_int i) with
                | Some g -> some_v (ready (VText g)) | None -> none_v)
            | _ -> none_v) ) );
    ( "Text.slice",
      ( "Num -> Num -> Text -> Maybe Text", 3,
        fun l ->
          let t = txt (arg l 2) in
          match (index (arg l 0), index (arg l 1)) with
          | Some a, Some b when Z.sign a >= 0 && Z.fits_int a && Z.sign b >= 0 && Z.fits_int b -> (
            match Grapheme.slice t (Z.to_int a) (Z.to_int b) with
            | Some s -> some_v (ready (VText s))
            | None -> none_v)
          | _ -> none_v ) );
    ( "Text.code-points",
      ( "Text -> List Num", 1,
        fun l -> list_of_thunks (List.rev (List.rev_map (fun c -> ready (VInt (Z.of_int c))) (Grapheme.code_points (txt (arg l 0))))) ) );
    ("Text.to-num", ("Text -> Result Error Num", 1, fun l -> text_to_num (arg l 0)));
    ("#Text.eq?", ("Text -> Text -> Bool", 2, cmp txt String.equal));
    (* D46 *)
    ("Text.join", ("Text -> List Text -> Text", 2, bin (fun sep l -> VText (String.concat (txt sep) (List.map txt (list_items l))))));
    ("Text.split", ("Text -> Text -> List Text", 2, bin (fun sep s -> texts (Textfns.split (txt sep) (txt s)))));
    ("Text.lines", ("Text -> List Text", 1, fun l -> texts (Textfns.lines (txt (arg l 0)))));
    ("Text.words", ("Text -> List Text", 1, fun l -> texts (Textfns.words (txt (arg l 0)))));
    ("Text.graphemes", ("Text -> List Text", 1, fun l -> texts (Textfns.graphemes (txt (arg l 0)))));
    ("Text.trim", ("Text -> Text", 1, fun l -> VText (Textfns.trim (txt (arg l 0)))));
    ("Text.trim-start", ("Text -> Text", 1, fun l -> VText (Textfns.trim_start (txt (arg l 0)))));
    ("Text.trim-end", ("Text -> Text", 1, fun l -> VText (Textfns.trim_end (txt (arg l 0)))));
    ("Text.upper", ("Text -> Text", 1, fun l -> VText (Textfns.upper (txt (arg l 0)))));
    ("Text.lower", ("Text -> Text", 1, fun l -> VText (Textfns.lower (txt (arg l 0)))));
    ("Text.starts-with?", ("Text -> Text -> Bool", 2, cmp txt Textfns.starts_with));
    ("Text.ends-with?", ("Text -> Text -> Bool", 2, cmp txt Textfns.ends_with));
    ("Text.contains?", ("Text -> Text -> Bool", 2, cmp txt Textfns.contains));
    ( "Text.index-of",
      ("Text -> Text -> Maybe Num", 2, bin (fun p s -> match Textfns.index_of (txt p) (txt s) with Some i -> some_v (ready (VInt (Z.of_int i))) | None -> none_v)) );
    ("Text.replace", ("Text -> Text -> Text -> Text", 3, fun l -> VText (Textfns.replace (txt (arg l 0)) (txt (arg l 1)) (txt (arg l 2)))));
    ( "Text.repeat",
      ( "Num -> Text -> Text", 2,
        bin (fun n s ->
            let n = int n and s = txt s in
            if Z.sign n <= 0 || s = "" then VText ""
            else if Z.gt (Z.mul n (Z.of_int (String.length s))) (Z.of_int (Sys.max_string_length / 2)) then Runtime.out_of_memory ()
            else (
              (* C1: the size of the result before it is made *)
              Runtime.check_alloc (Z.mul n (Z.of_int (String.length s)));
              VText (Textfns.repeat (Z.to_int n) s))) ) );
    ("#Text.reverse", ("Text -> Text", 1, fun l -> VText (Textfns.reverse (txt (arg l 0)))));
    (* paths (reference "Paths", D51): pure functions treating paths as strings *)
    ("Path.join", ("Text -> Text -> Text", 2, bin (fun a b -> VText (Pathfns.join (txt a) (txt b)))));
    ("Path.join-all", ("List Text -> Text", 1, fun l -> VText (Pathfns.join_all (List.map txt (list_items (arg l 0))))));
    ("Path.split", ("Text -> List Text", 1, fun l -> texts (Pathfns.split (txt (arg l 0)))));
    ("Path.parent", ("Text -> Maybe Text", 1, fun l -> maybe_text (Pathfns.parent (txt (arg l 0)))));
    ("Path.name", ("Text -> Maybe Text", 1, fun l -> maybe_text (Pathfns.name (txt (arg l 0)))));
    ("Path.stem", ("Text -> Maybe Text", 1, fun l -> maybe_text (Pathfns.stem (txt (arg l 0)))));
    ("Path.extension", ("Text -> Maybe Text", 1, fun l -> maybe_text (Pathfns.extension (txt (arg l 0)))));
    ("Path.with-name", ("Text -> Text -> Text", 2, bin (fun n p -> VText (Pathfns.with_name (txt n) (txt p)))));
    ("Path.with-stem", ("Text -> Text -> Text", 2, bin (fun n p -> VText (Pathfns.with_stem (txt n) (txt p)))));
    ("Path.with-extension", ("Text -> Text -> Text", 2, bin (fun e p -> VText (Pathfns.with_extension (txt e) (txt p)))));
    ("Path.absolute?", ("Text -> Bool", 1, fun l -> boolean (Pathfns.absolute (txt (arg l 0)))));
    ("Path.normalize", ("Text -> Text", 1, fun l -> VText (Pathfns.normalize (txt (arg l 0)))));
    ("Path.relative-to", ("Text -> Text -> Maybe Text", 2, bin (fun b p -> maybe_text (Pathfns.relative_to (txt b) (txt p)))));
    ("Path.under?", ("Text -> Text -> Bool", 2, bin (fun b p -> boolean (Pathfns.under (txt b) (txt p)))));
    ("Text.pad-start", ("Num -> Text -> Text -> Text", 3, fun l -> VText (pad Textfns.pad_start l)));
    ("Text.pad-end", ("Num -> Text -> Text -> Text", 3, fun l -> VText (pad Textfns.pad_end l)));
    ("#Text.empty?", ("Text -> Bool", 1, fun l -> boolean (txt (arg l 0) = "")));
    ("#Text.lt?", ("Text -> Text -> Bool", 2, cmp txt (fun a b -> String.compare a b < 0)));
    ("#Text.gt?", ("Text -> Text -> Bool", 2, cmp txt (fun a b -> String.compare a b > 0)));
    ("#Text.le?", ("Text -> Text -> Bool", 2, cmp txt (fun a b -> String.compare a b <= 0)));
    ("#Text.ge?", ("Text -> Text -> Bool", 2, cmp txt (fun a b -> String.compare a b >= 0)));
    ("Array.empty", ("Array a", 0, fun _ -> VArray [||]));
    ("Array.push", ("a -> Array a -> Array a", 2, bin (fun x a -> VArray (Array.append (arr a) [| x |]))));
    ( "Array.get",
      ( "Num -> Array a -> Maybe a", 2,
        bin (fun i a ->
            let a = arr a in
            match index i with Some i when in_range i (Array.length a) -> some_v a.(Z.to_int i) | _ -> none_v) ) );
    ( "Array.set",
      ( "Num -> a -> Array a -> Maybe (Array a)", 3,
        fun l ->
          let a = arr (arg l 2) in
          match index (arg l 0) with
          | Some i when in_range i (Array.length a) -> begin
            let a = Array.copy a in
            a.(Z.to_int i) <- arg l 1;
            some_v (ready (VArray a))
          end
          | _ -> none_v ) );
    ( "Float.total-compare",
      ( "Float -> Float -> Order", 2,
        bin (fun a b -> order_v (1 + compare (total_key (flt a)) (total_key (flt b)))) ) );
    (* internal name: used by the prelude's compare instances for Num and Text (makes Map and Set comparison faster) *)
    ("#Num.compare", ("Num -> Num -> Order", 2, bin (fun a b -> order_v (1 + Int.min 1 (Int.max (-1) (num_cmp a b))))));
    ("#Text.compare", ("Text -> Text -> Order", 2, bin (fun a b -> order_v (1 + Int.min 1 (Int.max (-1) (String.compare (txt a) (txt b)))))));
    (* Float instances of math.* (the Num instances call these after num.to-float in the prelude) *)
    ("#Math.sqrt", ("Float -> Float", 1, fu Float.sqrt));
    ("#Math.exp", ("Float -> Float", 1, fu Float.exp));
    ("#Math.log", ("Float -> Float", 1, fu Float.log));
    ("#Math.sin", ("Float -> Float", 1, fu Float.sin));
    ("#Math.cos", ("Float -> Float", 1, fu Float.cos));
    ("#Math.tan", ("Float -> Float", 1, fu Float.tan));
    ("#Math.pi", ("Float", 0, fun _ -> VFloat Float.pi));
    ("#Math.e", ("Float", 0, fun _ -> VFloat 2.718281828459045));
    ("#Math.floor", ("Float -> Float", 1, fu Float.floor));
    ("#Math.ceil", ("Float -> Float", 1, fu Float.ceil));
    ("#Math.round", ("Float -> Float", 1, fu round_even));
    ("#Math.round-away", ("Float -> Float", 1, fu round_away));
    ("Math.pow", ("Float -> Float -> Float", 2, ff Float.pow));
    (* internal name: used by the Float instance of the prelude's math.abs *)
    ("#Float.abs", ("Float -> Float", 1, fun l -> VFloat (Float.abs (flt (arg l 0)))));
    (* internal name: used only by the prelude's inspect instances (users cannot write #name) *)
    ("#Text.quote", ("Text -> Text", 1, fun l -> VText (quote_text (txt (arg l 0)))));
    ("#inspect-field", ("Text -> Text", 1, fun l -> VText (show_field (txt (arg l 0)))));
    (* used to expand long #list (list_of in desugar.ml). Evaluates only the outer list and the skeleton (cons and nil) of each chunk,
       not the elements. Chunks are literals of cons and nil, so evaluating the skeleton cannot fail *)
    ( "#List.concat",
      ("List (List a) -> List a", 1, fun l -> list_of_thunks (List.concat_map list_items (list_items (arg l 0)))) );
    ("#Array.to-list", ("Array a -> List a", 1, fun l -> list_of_thunks (Array.to_list (arr (arg l 0)))));
    ("Array.of", ("List a -> Array a", 1, fun l -> VArray (Array.of_list (list_items (arg l 0)))));
    (* strict a b: evaluate a to weak head normal form, then return b (b is evaluated in tail position) *)
    ("strict", ("a -> b -> b", 2, fun l -> VTail (arg l 1)));
    ("#strict", ("a -> b -> b", 2, fun l -> VTail (arg l 1)));
    ("strict-deep", ("a -> a", 1, strict_deep));
    ("Random.seed-of", ("Num -> Seed", 1, fun l -> seed_v (Xoshiro.seed_of (int (arg l 0)))));
    ( "#Random.int",
      ( "Num -> Num -> Seed -> Pair Num Seed", 3,
        fun l ->
          let v, s = Xoshiro.int (int (arg l 0)) (int (arg l 1)) (seed (arg l 2)) in
          pair_v (ready (VInt v)) (ready (seed_v s)) ) );
    ( "#Random.float",
      ( "Seed -> Pair Float Seed", 1,
        fun l ->
          let v, s = Xoshiro.float (seed (arg l 0)) in
          pair_v (ready (VFloat v)) (ready (seed_v s)) ) );
    ("#Array.length", ("Array a -> Num", 1, fun l -> VInt (Z.of_int (Array.length (arr (arg l 0))))));
    (* ---- Bytes (reference "Bytes", D64) ---- *)
    ("#Bytes.length", ("Bytes -> Num", 1, fun l -> VInt (Z.of_int (String.length (byt (arg l 0))))));
    ( "Bytes.get",
      ( "Num -> Bytes -> Maybe Num", 2,
        bin (fun i b ->
            let b = byt b in
            match index i with
            | Some i when in_range i (String.length b) -> some_v (ready (VInt (Z.of_int (Char.code b.[Z.to_int i]))))
            | _ -> none_v) ) );
    ( "Bytes.slice",
      ( "Num -> Num -> Bytes -> Maybe Bytes", 3,
        fun l ->
          let b = byt (arg l 2) in
          let n = Z.of_int (String.length b) in
          match (index (arg l 0), index (arg l 1)) with
          | Some a, Some e when Z.sign a >= 0 && Z.leq a e && Z.leq e n -> some_v (ready (VBytes (String.sub b (Z.to_int a) (Z.to_int (Z.sub e a)))))
          | _ -> none_v ) );
    ("#Bytes.concat", ("Bytes -> Bytes -> Bytes", 2, bin (fun a b -> VBytes (byt a ^ byt b))));
    (* truncate each element to an integer and take it modulo 256 (0-255) *)
    ( "Bytes.of",
      ( "List Num -> Bytes", 1,
        fun l ->
          let items = list_items (arg l 0) in
          let b = Buffer.create (List.length items) in
          List.iter (fun x -> Buffer.add_char b (Char.chr (Z.to_int (Z.erem (int x) (Z.of_int 256))))) items;
          VBytes (Buffer.contents b) ) );
    ( "Bytes.to-nums",
      ( "Bytes -> List Num", 1,
        fun l -> let b = byt (arg l 0) in list_of_thunks (List.init (String.length b) (fun i -> ready (VInt (Z.of_int (Char.code b.[i])))))) );
    ("Bytes.of-text", ("Text -> Bytes", 1, fun l -> VBytes (txt (arg l 0))));
    ( "Bytes.to-text",
      ("Bytes -> Result Error Text", 1, fun l -> let b = byt (arg l 0) in if String.is_valid_utf_8 b then ok_v (ready (VText b)) else err_e invalid_utf8_e) );
    ( "Bytes.to-hex",
      ( "Bytes -> Text", 1,
        fun l -> let b = byt (arg l 0) in VText (String.concat "" (List.init (String.length b) (fun i -> Printf.sprintf "%02x" (Char.code b.[i])))) ) );
    ( "Bytes.of-hex",
      ( "Text -> Result Error Bytes", 1,
        fun l ->
          let t = txt (arg l 0) in
          let hex c = match c with '0' .. '9' -> Char.code c - 48 | 'a' .. 'f' -> Char.code c - 87 | 'A' .. 'F' -> Char.code c - 55 | _ -> -1 in
          let n = String.length t in
          if n mod 2 <> 0 || String.exists (fun c -> hex c < 0) t then invalid_number ()
          else ok_v (ready (VBytes (String.init (n / 2) (fun i -> Char.chr ((hex t.[2 * i] * 16) + hex t.[(2 * i) + 1])))))) );
    (* internal name: used by the prelude's =, compare and inspect instances for Bytes *)
    ("#Bytes.eq?", ("Bytes -> Bytes -> Bool", 2, cmp byt String.equal));
    ("#Bytes.compare", ("Bytes -> Bytes -> Order", 2, bin (fun a b -> order_v (1 + Int.min 1 (Int.max (-1) (String.compare (byt a) (byt b)))))));
    ( "#Bytes.inspect",
      ( "Bytes -> Text", 1,
        fun l -> let b = byt (arg l 0) in VText ("Bytes.of [" ^ String.concat " " (List.init (String.length b) (fun i -> string_of_int (Char.code b.[i]))) ^ "]") ) );
    (* debugging (reference "Debugging", D62): when evaluated, write msg to standard error and return x *)
    ("Debug.trace", ("Text -> a -> a", 2, fun l -> !err_fn (txt (arg l 0) ^ "\n"); VTail (arg l 1)));
  ]

(* positions of arguments not evaluated before the call (other arguments are strict) *)
let lazy_args = ref [ ("Array.push", [ 0 ]); ("Array.set", [ 1 ]); ("strict", [ 1 ]); ("#strict", [ 1 ]); ("Debug.trace", [ 1 ]) ]

let table = table @ List.map (fun (n, (t, (k, f))) -> (n, (t, k, f))) io_table
let io_names = List.map fst io_table
let io_name_set = lazy (let h = Hashtbl.create 64 in List.iter (fun n -> Hashtbl.replace h n ()) io_names; h)
let io_action_names = List.filter_map (fun (n, (_, (k, f))) -> if k = 0 then (match f [] with VIo (IoAct _) -> Some n | _ -> None) else if n.[0] <> '#' && String.length n > 3 && String.sub n 0 3 = "Io." && n <> "#Io.all" then Some n else None) io_table

(* built-ins added by other modules (Extern) *)
let extra : (string * (string * int * (thunk list -> value))) list ref = ref []

(* the table as a hash table (built on first use; the prelude looks up every built-in name) *)
let table_index =
  lazy
    (let h = Hashtbl.create (2 * List.length table) in
     List.iter (fun (k, v) -> if not (Hashtbl.mem h k) then Hashtbl.add h k v) table;
     h)

let find name = match Hashtbl.find_opt (Lazy.force table_index) name with Some x -> Some x | None -> List.assoc_opt name !extra

let value name =
  match find name with
  | Some (_, 0, f) -> f []
  | Some (_, n, f) ->
      let lz = if Hashtbl.mem (Lazy.force io_name_set) name then List.init n Fun.id else Option.value ~default:[] (List.assoc_opt name !lazy_args) in
      VPrim ({ pname = name; parity = n; pstrict = List.filter (fun i -> not (List.mem i lz)) (List.init n Fun.id); pfn = f }, [])
  | None -> raise Not_found
