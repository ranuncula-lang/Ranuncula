(* Entry point of the browser build (the contract with the playground)

   Compiled to wasm with wasm_of_ocaml and loaded from rana.js (an ES module). When initialization finishes,
   an object with the following functions is passed to globalThis.__rana_on_ready:
   run, check, test, tokenize, provide (used by rana.js to supply the standard regex extension), version, languageVersion,
   nestingLimit (used by rana.js for the diagnostic when nesting is too deep).
   Positions are UTF-16 code units from the start of the source.
   Diagnostics have severity, message, from, to and the code (0.27, D65; texts are English only) *)
open Js_of_ocaml
open Ranuncula

let source_name = "main.rncl"

(* turn a byte offset into a UTF-16 code unit offset *)
let utf16_index text =
  let n = String.length text in
  let tbl = Array.make (n + 1) 0 in
  let i = ref 0 and u = ref 0 in
  while !i < n do
    let d = String.get_utf_8_uchar text !i in
    let len = Uchar.utf_decode_length d in
    let units = if Uchar.to_int (Uchar.utf_decode_uchar d) >= 0x10000 then 2 else 1 in
    for k = 0 to len - 1 do if !i + k <= n then tbl.(!i + k) <- !u done;
    i := !i + len;
    u := !u + units
  done;
  tbl.(n) <- !u;
  fun off -> tbl.(max 0 (min n off))

let js_str s = Js.Unsafe.inject (Js.string s)
let js_arr l = Js.Unsafe.inject (Js.array (Array.of_list l))

let diag text ~severity ~code msg (pos : Errors.pos option) =
  let from, to_ =
    match pos with
    | Some p when p.src.name = source_name ->
        let u = utf16_index text in
        (u p.off, u (Highlight.token_end text p.off))
    | _ -> (0, 0)
  in
  Js.Unsafe.obj
    [|
      ("severity", js_str severity);
      ("message", js_str msg);
      ("from", Js.Unsafe.inject from);
      ("to", Js.Unsafe.inject to_);
      ("code", js_str code);
    |]

(* message has the form "kind [code]: text" (same as natively) *)
let warnings text =
  List.map (fun (p, (m : Msg.t)) -> diag text ~severity:"warning" ~code:m.code (Errors.head Errors.Warning m ^ ": " ^ Errors.safe ~keep_tab:false m.text) (Some p)) !Driver.warning_list

let error_diag text k (m : Msg.t) pos =
  let d = diag text ~severity:"error" ~code:m.code (Errors.head k m ^ ": " ^ Errors.safe ~keep_tab:false m.text) pos in
  (* related positions of the error (N113): related = [{ from, to, message }] in UTF-16 *)
  let rel = List.filter (fun ((q : Errors.pos), _) -> q.src.name = source_name) !Errors.related in
  if rel <> [] then begin
    let u = utf16_index text in
    let item ((q : Errors.pos), note) =
      Js.Unsafe.obj
        [| ("from", Js.Unsafe.inject (u q.off)); ("to", Js.Unsafe.inject (u (Highlight.token_end text q.off))); ("message", js_str (Errors.safe ~keep_tab:false note)) |]
    in
    Js.Unsafe.set d "related" (js_arr (List.map item rel))
  end;
  d

(* failures from outside OCaml during a run (JS RangeError etc.) *)
let other_error text e =
  match e with
  | Stack_overflow | Out_of_memory -> error_diag text Errors.Runtime (Msg.p "R0001" "out of memory") None
  | Js_error.Exn je ->
      let m = Js.to_string (Js_error.to_error je)##.message in
      if Js.to_string (Js_error.to_error je)##.name = "RangeError" then error_diag text Errors.Runtime (Msg.p "R0003" "out of memory (%s)" m) None
      else error_diag text Errors.Runtime (Msg.p "R0999" "internal error: %s" m) None
  | e -> error_diag text Errors.Runtime (Msg.p "R0999" "internal error: %s" (Printexc.to_string e)) None

let nullish : Js.Unsafe.any = Js.Unsafe.js_expr "(function (v) { return v === undefined || v === null; })"
let is_nullish v = Js.to_bool (Js.Unsafe.fun_call nullish [| Js.Unsafe.inject v |])
(* position (UTF-16) of the first unpaired surrogate, or -1 if none *)
let js_lone_surrogate : Js.Unsafe.any =
  Js.Unsafe.js_expr
    {|(function (s) {
  for (let i = 0; i < s.length; i++) {
    const c = s.charCodeAt(i);
    if (c >= 0xd800 && c <= 0xdbff) {
      const d = i + 1 < s.length ? s.charCodeAt(i + 1) : 0;
      if (d >= 0xdc00 && d <= 0xdfff) { i++; continue; }
      return i;
    }
    if (c >= 0xdc00 && c <= 0xdfff) return i;
  }
  return -1;
})|}

(* receive the source. Unpaired surrogates are an error (reference "Source encoding", N43) *)
let source_text source =
  let i = int_of_float (Js.float_of_number (Js.Unsafe.fun_call js_lone_surrogate [| Js.Unsafe.inject source |])) in
  if i < 0 then Ok (Js.to_string source)
  else
    let c = int_of_float (Js.float_of_number (Js.Unsafe.meth_call source "charCodeAt" [| Js.Unsafe.inject i |])) in
    let m = Msg.p "E0607" "the source contains an unpaired surrogate (U+%04X)" c in
    Error
      (Js.Unsafe.obj
         [|
           ("severity", js_str "error");
           ("message", js_str (Errors.head Errors.Syntax m ^ ": " ^ Errors.safe ~keep_tab:false m.text));
           ("from", Js.Unsafe.inject i);
           ("to", Js.Unsafe.inject (i + 1));
           ("code", js_str m.code);
         |])

let get_opt o k = let v = Js.Unsafe.get o k in if is_nullish v then None else Some v

(* prepare one run: push I/O to events, and set stdin, args and the memory limit *)
let prepare opts =
  let events = ref [] in
  let push stream text = events := Js.Unsafe.obj [| ("stream", js_str stream); ("text", js_str text) |] :: !events in
  Prims.out_fn := push "out";
  Prims.err_fn := push "err";
  let opts = if is_nullish opts then None else Some opts in
  let field k = Option.bind opts (fun o -> get_opt o k) in
  Prims.set_input (match field "stdin" with Some s -> Js.to_string s | None -> "");
  Prims.program_args := (match field "args" with Some a -> List.map Js.to_string (Array.to_list (Js.to_array a)) | None -> []);
  (* maxMemoryBytes (default 256MB). The limit is kept in KB (to represent values over 1GB with 31-bit ints) *)
  let max_bytes = match field "maxMemoryBytes" with Some v -> Js.float_of_number v | None -> 268435456.0 in
  (* What is measured is JS heap usage (Sysio.heap_kb). It includes garbage not yet collected from type checking or earlier runs,
     so the limit is added to the usage when evaluation starts (after type checking), comparing only the growth during evaluation *)
  let set_limit () =
    let base = match Sysio.heap_kb () with Some kb -> float_of_int kb *. 1024.0 | None -> 0.0 in
    let limit = if max_bytes <= 0.0 then 0.0 else max_bytes +. base in
    let kb = limit /. 1024.0 in
    Runtime.max_memory := 0;
    Runtime.max_memory_kb := (if limit <= 0.0 then 0 else if kb >= float_of_int max_int then max_int else max 1 (int_of_float kb));
    Runtime.over_count := 0
  in
  set_limit ();
  Runtime.eval_start := set_limit;
  events

let run source opts =
  match source_text source with
  | Error d ->
      Js.Unsafe.obj
        [| ("events", js_arr []); ("exitCode", Js.Unsafe.inject 2); ("value", Js.Unsafe.inject Js.null); ("diagnostics", js_arr [ d ]) |]
  | Ok text ->
  let events = prepare opts in
  let finish ~exit_code ~value diags =
    Runtime.release ();
    Js.Unsafe.obj
      [|
        ("events", js_arr (List.rev !events));
        ("exitCode", Js.Unsafe.inject exit_code);
        ("value", match value with Some v -> js_str v | None -> Js.Unsafe.inject Js.null);
        ("diagnostics", js_arr diags);
      |]
  in
  match Driver.run_sources ~mode:Driver.Run ~single:true [ (source_name, text) ] with
  | out -> finish ~exit_code:0 ~value:(if !Driver.io_ran then None else Some out) (warnings text)
  | exception Prims.Exit_code c -> finish ~exit_code:c ~value:None (warnings text)
  | exception Errors.Error (k, msg, pos) -> finish ~exit_code:(if k = Errors.Runtime then 3 else 2) ~value:None (warnings text @ [ error_diag text k msg pos ])
  | exception e -> finish ~exit_code:3 ~value:None (warnings text @ [ other_error text e ])

let check source =
  match source_text source with
  | Error d -> Js.Unsafe.obj [| ("diagnostics", js_arr [ d ]) |]
  | Ok text ->
  let diags =
    match Driver.run_sources ~mode:Driver.Check ~single:true [ (source_name, text) ] with
    | _ -> warnings text
    | exception Errors.Error (k, msg, pos) -> warnings text @ [ error_diag text k msg pos ]
    | exception e -> warnings text @ [ other_error text e ]
  in
  Js.Unsafe.obj [| ("diagnostics", js_arr diags) |]

let test source =
  match source_text source with
  | Error d -> Js.Unsafe.obj [| ("results", js_arr []); ("exitCode", Js.Unsafe.inject 2); ("diagnostics", js_arr [ d ]) |]
  | Ok text ->
  ignore (prepare Js.undefined);
  Driver.test_results := [];
  let results () =
    List.map
      (fun (name, pass, message) ->
        Js.Unsafe.obj [| ("name", js_str name); ("pass", Js.Unsafe.inject (Js.bool pass)); ("message", js_str message) |])
      !Driver.test_results
  in
  (* exit code (D57): 0 if all succeed, 1 if a test failed, 2 for errors of the check stage, 3 for a runtime failure while evaluating tests *)
  let code, diags =
    match Driver.run_sources ~mode:Driver.Test ~single:true [ (source_name, text) ] with
    | _ -> ((if !Driver.test_runtime_failed then 3 else if !Driver.test_failed then 1 else 0), warnings text)
    | exception Prims.Exit_code c -> (c, warnings text)
    | exception Errors.Error (k, msg, pos) -> ((if k = Errors.Runtime then 3 else 2), warnings text @ [ error_diag text k msg pos ])
    | exception e -> (3, warnings text @ [ other_error text e ])
  in
  Runtime.release ();
  Js.Unsafe.obj [| ("results", js_arr (results ())); ("exitCode", Js.Unsafe.inject code); ("diagnostics", js_arr diags) |]

let tokenize source =
  let text = Js.to_string source in
  let u = utf16_index text in
  js_arr
    (List.map
       (fun (a, b, k) -> Js.Unsafe.obj [| ("from", Js.Unsafe.inject (u a)); ("to", Js.Unsafe.inject (u b)); ("kind", js_str k) |])
       (Highlight.tokenize text))

(* diagnostic for too-deep nesting (used by rana.js when it catches RangeError) *)
let nesting_limit _ =
  let m = Driver.nesting_limit_msg () in
  Js.Unsafe.obj
    [| ("severity", js_str "error"); ("message", js_str (Errors.head Errors.Syntax m ^ ": " ^ Errors.safe ~keep_tab:false m.text)); ("from", Js.Unsafe.inject 0); ("to", Js.Unsafe.inject 0); ("code", js_str m.code) |]

let provide name bytes = Sysio.provide (Js.to_string name) (Typed_array.String.of_uint8Array bytes)

let () =
  let api =
    Js.Unsafe.obj
      [|
        ("run", Js.Unsafe.inject (Js.wrap_callback run));
        ("check", Js.Unsafe.inject (Js.wrap_callback check));
        ("test", Js.Unsafe.inject (Js.wrap_callback test));
        ("tokenize", Js.Unsafe.inject (Js.wrap_callback tokenize));
        ("provide", Js.Unsafe.inject (Js.wrap_callback provide));
        ("version", js_str Driver.version);
        ("languageVersion", js_str Driver.language_label);
        ("nestingLimit", Js.Unsafe.inject (Js.wrap_callback nesting_limit));
      |]
  in
  let cb = Js.Unsafe.get Js.Unsafe.global "__rana_on_ready" in
  if Js.Optdef.test cb then ignore (Js.Unsafe.fun_call cb [| Js.Unsafe.inject api |])
  else Js.Unsafe.set Js.Unsafe.global "__rana_api" api
