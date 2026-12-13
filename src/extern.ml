(* Passing values to wasm extensions (reference "Extensions") and the functions of the standard extension (regular expressions)

   Values are exchanged with modules as byte sequences in the form of reference "Passing format".
   Writing and reading use their own stack so that long lists do not use the OCaml stack. *)
open Runtime

(* types of passed values. #sum types are recursive, so constructor field types are filled in later *)
type xty = XNum | XFloat | XText | XBytes | XSum of xsum
and xsum = { sname : string; mutable sctors : xty list array }

(* ---- writing ---- *)
let w_u32 b v =
  for i = 0 to 3 do Buffer.add_char b (Char.chr ((v lsr (8 * i)) land 0xFF)) done

let arms (s : xsum) =
  List.init (Array.length s.sctors) (fun k ->
      let n = List.length s.sctors.(k) in
      if n = 0 then ready (VHit (k, []))
      else ready (VPrim ({ pname = "<arm>"; parity = n; pstrict = []; pfn = (fun l -> VHit (k, l)) }, [])))

let select (s : xsum) th =
  match apply (force th) (arms s) with
  | VHit (k, fields) -> (k, fields)
  | _ -> Errors.internal "a sum type value did not call an arm"

let encode (vals : (thunk * xty) list) =
  let b = Buffer.create 64 in
  let stack = ref vals in
  while !stack <> [] do
    match !stack with
    | [] -> ()
    | (th, ty) :: rest -> (
        stack := rest;
        match ty with
        | XNum ->
            (* sign, absolute value of the numerator, denominator (reduced; denominator 1 or more) *)
            let num, den = match force th with
              | VInt z -> (z, Z.one)
              | VRat q -> (q.num, q.den)
              | _ -> Errors.internal "not a Num" in
            let mag z =
              let m = Z.to_bits (Z.abs z) in
              (* drop leading 0 bytes *)
              let n = ref (String.length m) in
              while !n > 0 && m.[!n - 1] = '\000' do decr n done;
              w_u32 b !n;
              Buffer.add_string b (String.sub m 0 !n)
            in
            Buffer.add_char b (if Z.sign num < 0 then '\001' else '\000');
            mag num;
            mag den
        | XFloat -> (
            match force th with
            | VFloat f ->
                let x = Int64.bits_of_float f in
                for i = 0 to 7 do
                  Buffer.add_char b (Char.chr (Int64.to_int (Int64.logand (Int64.shift_right_logical x (8 * i)) 0xFFL)))
                done
            | _ -> Errors.internal "not a Float")
        | XText -> (
            match force th with
            | VText s -> w_u32 b (String.length s); Buffer.add_string b s
            | _ -> Errors.internal "not a Text")
        | XBytes -> (
            match force th with
            | VBytes s -> w_u32 b (String.length s); Buffer.add_string b s
            | _ -> Errors.internal "not a Bytes")
        | XSum s ->
            let k, fields = select s th in
            w_u32 b k;
            stack := List.combine fields s.sctors.(k) @ !stack)
  done;
  Buffer.contents b

(* ---- reading ---- *)
exception Mismatch

let decode (ty : xty) (bytes : string) : value =
  let pos = ref 0 in
  let n = String.length bytes in
  let need k = if k < 0 || !pos + k > n then raise Mismatch in
  let u32 () =
    need 4;
    (* Values of 2^30 or more become negative in the browser build, where int is 31 bits. As lengths or indexes
       they are too large in every environment (they would not fit natively either), so they are treated as mismatches right away *)
    if Sys.int_size <= 32 && Char.code bytes.[!pos + 3] >= 0x40 then raise Mismatch;
    let v = ref 0 in
    for i = 3 downto 0 do v := (!v lsl 8) lor Char.code bytes.[!pos + i] done;
    pos := !pos + 4;
    !v
  in
  (* a constructor being built: index, number of constructors, field types not yet read, fields read (reversed) *)
  let frames = ref [] in
  let result = ref None in
  let rec deliver v =
    match !frames with
    | [] -> result := Some v
    | (k, nc, rest, acc) :: up ->
        let acc = ready v :: acc in
        if rest = [] then (frames := up; deliver (Prims.ctor_v nc k (List.rev acc)))
        else frames := (k, nc, rest, acc) :: up
  in
  let cur = ref ty in
  while !result = None do
    (match !cur with
    | XNum ->
        need 1;
        let c = bytes.[!pos] in
        if c <> '\000' && c <> '\001' then raise Mismatch;
        incr pos;
        let mag () =
          let len = u32 () in
          need len;
          let z = Z.of_bits (String.sub bytes !pos len) in
          pos := !pos + len;
          z
        in
        let num = mag () in
        let den = mag () in
        (* a zero denominator is a mismatch. Reduce if not reduced *)
        if Z.sign den = 0 then raise Mismatch;
        let num = if c = '\001' then Z.neg num else num in
        deliver (if Z.equal den Z.one then VInt num else num_v (Rat.make num den))
    | XFloat ->
        need 8;
        let x = ref 0L in
        for i = 7 downto 0 do x := Int64.logor (Int64.shift_left !x 8) (Int64.of_int (Char.code bytes.[!pos + i])) done;
        pos := !pos + 8;
        deliver (VFloat (Int64.float_of_bits !x))
    | XText ->
        let len = u32 () in
        need len;
        let s = String.sub bytes !pos len in
        pos := !pos + len;
        if not (String.is_valid_utf_8 s) then raise Mismatch;
        deliver (VText s)
    | XBytes ->
        let len = u32 () in
        need len;
        let s = String.sub bytes !pos len in
        pos := !pos + len;
        deliver (VBytes s)
    | XSum s -> (
        let k = u32 () in
        let nc = Array.length s.sctors in
        if k >= nc then raise Mismatch;
        match s.sctors.(k) with
        | [] -> deliver (Prims.ctor_v nc k [])
        | fts -> frames := (k, nc, fts, []) :: !frames));
    if !result = None then
      match !frames with
      | (k, nc, t :: rest, acc) :: up -> frames := (k, nc, rest, acc) :: up; cur := t
      | _ -> raise Mismatch
  done;
  if !pos <> n then raise Mismatch;
  match !result with Some v -> v | None -> raise Mismatch

(* ---- calling modules ---- *)
let call_module (m : Wasm.t) ~io what fname (args : (thunk * xty) list) ret =
  flush stdout;
  match Wasm.call m ~io fname (encode args) with
  | Wasm.Done bytes -> (
      try decode ret bytes
      with Mismatch | Invalid_argument _ ->
        Errors.runtime_err (Msg.p "R0007" "the bytes returned by the wasm function %s do not match the declared type" what))
  | Wasm.Trap msg -> Errors.runtime_err (Msg.p "R0008" "the wasm function %s trapped: %s" what msg)
  | Wasm.Exit c -> raise (Prims.Exit_code (Prims.exit_code (Z.of_int c)))

(* value of a function declared with #extern. Called when all arguments are present (if it returns Io, called when that Io runs) *)
let extern_value (m : Wasm.t) what fname (arg_tys : xty list) (ret : xty) ~io =
  let run args = call_module m ~io what fname (List.combine args arg_tys) ret in
  let pfn args = if io then VIo (IoAct ({ aname = what; arun = run; afails = false; astdio = false }, args)) else run args in
  if arg_tys = [] then pfn [] (* Io a that is not a function *)
  else VPrim ({ pname = what; parity = List.length arg_tys; pstrict = []; pfn }, [])

(* each module file is loaded only once (and a module with imports has one instance) *)
let base_dir = ref "."
let modules : (string, Wasm.t) Hashtbl.t = Hashtbl.create 4

(* version of the passing format (reference "Extensions" D55). Rana knows only version 1 *)
let abi_supported = 2

let check_abi shown m =
  match Wasm.abi_version m with
  | Wasm.Abi v when v = abi_supported -> Ok ()
  | Wasm.Abi v ->
      Error (Msg.p "E0701" "the module `%s` uses ABI version %d (ranuncula_abi_version); Rana supports %d" shown v abi_supported)
  | Wasm.Abi_missing ->
      Error (Msg.p "E0702" "the module `%s` does not export ranuncula_abi_version : () -> i32, which returns its ABI version" shown)
  | Wasm.Abi_trap e -> Error (Msg.p "E0703" "cannot call ranuncula_abi_version of the module `%s`: %s" shown e)

let load_module ?(shown = "") path =
  let shown = if shown = "" then path else shown in
  match Hashtbl.find_opt modules path with
  | Some m -> Ok m
  | None -> (
      match Sysio.read_module path with
      | Error _ -> Error (Msg.p "E0704" "cannot read the module file `%s`" shown)
      | Ok bytes -> (
          match Wasm.load bytes with
          | Ok m -> (
              match check_abi shown m with
              | Error e -> Error e
              | Ok () ->
              (* WASI extensions get the same arguments and environment variables as seen by io.args and io.env.
                 argv[0] is the path of the module file written in #extern (N41) *)
              Wasm.set_wasi m ~args:(shown :: Prims.visible_args ()) ~env:(Prims.visible_env ());
              Hashtbl.replace modules path m; Ok m)
          | Error e -> Error (Msg.p "E0705" "cannot load the module file `%s` as wasm: %s" shown e)))

(* ---- standard extension: regular expressions (reference "Regular expressions") ---- *)
let regex_module =
  lazy
    (match Wasm.load (Sysio.stdext_regex ()) with
    | Ok m -> (match check_abi "regex" m with Ok () -> m | Error (e : Msg.t) -> failwith e.text)
    | Error e -> failwith ("cannot load the standard extension regex: " ^ e))

let sum name ctors = let s = { sname = name; sctors = [||] } in s.sctors <- ctors; s
let x_bool = XSum (sum "Bool" [| []; [] |])
let x_maybe t = XSum (sum "Maybe" [| []; [ t ] |])
let x_list t = let s = { sname = "List"; sctors = [||] } in s.sctors <- [| []; [ t; XSum s ] |]; XSum s
let x_unit = XSum (sum "Unit" [| [] |])
let x_result a e = XSum (sum "Result" [| [ a ]; [ e ] |])

let std fname args ret = call_module ~io:false (Lazy.force regex_module) ("regex." ^ fname) fname args ret
let txt th = (th, XText)

(* return a description if the pattern is invalid (also used for the syntax-stage check of #re) *)
let regex_error pat =
  match std "compile" [ (ready (VText pat), XText) ] (x_result x_unit XText) with
  | v -> (
      match select (match x_result x_unit XText with XSum s -> s | _ -> assert false) (ready v) with
      | 0, _ -> None
      | _, [ m ] -> (match force m with VText m -> Some m | _ -> Some "")
      | _ -> Some "")

let regex_prims : (string * (string * int * (thunk list -> value))) list =
  let a l i = List.nth l i in
  [
    ( "Regex.compile",
      ( "Text -> Result Error Regex", 1,
        fun l ->
          let pat = match force (a l 0) with VText p -> p | _ -> "" in
          match regex_error pat with
          | None -> Prims.ok_v (ready (VText pat))
          | Some m -> Prims.err_e (Prims.invalid_regex_e m) ) );
    ("Regex.matches?", ("Regex -> Text -> Bool", 2, fun l -> std "matches" [ txt (a l 0); txt (a l 1) ] x_bool));
    ("Regex.find", ("Regex -> Text -> Maybe Text", 2, fun l -> std "find" [ txt (a l 0); txt (a l 1) ] (x_maybe XText)));
    ("Regex.find-all", ("Regex -> Text -> List Text", 2, fun l -> std "find_all" [ txt (a l 0); txt (a l 1) ] (x_list XText)));
    ( "Regex.groups",
      ("Regex -> Text -> Maybe (List (Maybe Text))", 2, fun l -> std "groups" [ txt (a l 0); txt (a l 1) ] (x_maybe (x_list (x_maybe XText)))) );
    (* the standard extension returns a list of pairs sorted by name. The implementation turns it into Map Text Text (D43) *)
    ( "Regex.named-groups",
      ( "Regex -> Text -> Maybe (Map Text Text)", 2,
        fun l ->
          let x_pair = XSum (sum "Pair" [| [ XText; XText ] |]) in
          let v = std "named_groups" [ txt (a l 0); txt (a l 1) ] (x_maybe (x_list x_pair)) in
          match Coll.to_maybe v with
          | None -> Prims.none_v
          | Some lst -> Prims.some_v (ready (VTree (Coll.of_sorted (Array.of_list (List.map Coll.to_pair (Prims.list_items lst))))))) );
    ("Regex.replace", ("Regex -> Text -> Text -> Text", 3, fun l -> std "replace" [ txt (a l 0); txt (a l 1); txt (a l 2) ] XText));
    ("Regex.split", ("Regex -> Text -> List Text", 2, fun l -> std "split" [ txt (a l 0); txt (a l 1) ] (x_list XText)));
    (* internal name: the content of Regex is the pattern string *)
    ("#Regex.pattern", ("Regex -> Text", 1, fun l -> force (a l 0)));
    ("#Regex.checked", ("Text -> Regex", 1, fun l -> force (a l 0)));
  ]

let () = Prims.extra := regex_prims @ !Prims.extra
