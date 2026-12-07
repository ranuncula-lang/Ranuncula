(* Print the value of the last expression based on its type

   Sum-type values are functions (Scott encoding), so the content is extracted by passing, as arms,
   functions that record "which case was chosen". Constructor names do not appear in Sum per the reference, so
   top-level lambda definitions are tried, and a definition that builds each case as is gives its name. *)
open Types
open Runtime

let arms_for d =
  List.mapi
    (fun j fields ->
      if fields = [] then ready (VHit (j, []))
      else ready (VPrim ({ pname = "<arm>"; parity = List.length fields; pstrict = []; pfn = (fun ths -> VHit (j, ths)) }, [])))
    d.ctors

let quote s =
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

let is_listlike d =
  match d.ctors with [ []; [ _; t ] ] -> (match prune t with TCon (d', _) -> d' == d | _ -> false) | _ -> false

let name_cache : (decl * string option array) list ref = ref []

let probe (g : Checker.gdef) k m d =
  try
    let v = force !globals.(g.slot) in
    let dummies = List.init m (fun i -> ready (VDummy i)) in
    match apply v (dummies @ arms_for d) with
    | VHit (j, ths) when j = k && List.length ths = m ->
        List.for_all2 (fun th i -> match force th with VDummy i' -> i = i' | _ -> false) ths (List.init m Fun.id)
    | _ -> false
  with _ -> false

let ctor_names d =
  match List.assq_opt d !name_cache with
  | Some n -> n
  | None when d.cnames <> [] ->
      let names = Array.of_list (List.map Option.some d.cnames) in
      name_cache := (d, names) :: !name_cache;
      names
  | None ->
      let names = Array.make (List.length d.ctors) None in
      List.iter
        (fun (g : Checker.gdef) ->
          if g.is_lambda then
            List.iteri
              (fun k fields ->
                if names.(k) = None then begin
                  let rec peel t = function
                    | [] -> Some (prune t)
                    | _ :: rest -> (match prune t with TFun (_, b) -> peel b rest | _ -> None)
                  in
                  match peel g.gsch.sty fields with
                  | Some (TCon (d', _)) when d' == d && probe g k (List.length fields) d -> names.(k) <- Some g.name
                  | _ -> ()
                end)
              d.ctors)
        (List.rev !Checker.printable);
      name_cache := (d, names) :: !name_cache;
      names

let select th d =
  match apply (force th) (arms_for d) with
  | VHit (j, ths) -> (j, ths)
  | _ -> Errors.runtime_err (Msg.p "R0006" "a sum type value did not call any arm")

let show_dynamic = function
  | VInt i -> Z.to_string i
  | VRat q -> Num.to_text q
  | VFloat f -> Prims.float_show f
  | VText s -> quote s
  | VBytes b -> "#bytes(" ^ String.concat " " (List.init (String.length b) (fun i -> string_of_int (Char.code b.[i]))) ^ ")"
  | _ -> "<?>"

let t_dummy = TFun (TCon (Checker.d_type, []), TCon (Checker.d_type, []))

let rec show ?(nested = false) th t =
  match prune t with
  | TFun _ -> ("<function>")
  | TCon (d, args) ->
      if d == Checker.d_num || d == Checker.d_float then show_dynamic (force th)
      else if d == Checker.d_text || d == Checker.d_bytes then show_dynamic (force th)
      else if d == Checker.d_array then (
        match force th with
        | VArray a -> "#[" ^ String.concat " " (Array.to_list (Array.map (fun x -> show ~nested:true x (List.hd args)) a)) ^ "]"
        | _ -> "<?>")
      else if d == Checker.d_type then ("<type>")
      else if d == Checker.d_map || d == Checker.d_set then begin
        (* Map and Set: the internal form is not shown; printed as #map((key value) ...) and #set(...) (ascending) *)
        match force th with
        | VTree t ->
            let items = Coll.to_list t in
            if d == Checker.d_map then
              let kt, vt = match args with [ k; v ] -> (k, v) | _ -> (t_dummy, t_dummy) in
              "#map(" ^ String.concat " " (List.map (fun (k, v) -> Printf.sprintf "(%s %s)" (show ~nested:true k kt) (show ~nested:true v vt)) items) ^ ")"
            else
              let et = match args with [ e ] -> e | _ -> t_dummy in
              "#set(" ^ String.concat " " (List.map (fun (k, _) -> show ~nested:true k et) items) ^ ")"
        | _ -> "<?>"
      end
      else if not d.is_sum then "<?>"
      else if is_listlike d then begin
        let elem_t = subst_params (List.hd (List.nth d.ctors 1)) args in
        let elems = ref [] and cur = ref th and fin = ref false in
        while not !fin do
          match select !cur d with
          | 0, _ -> fin := true
          | _, [ h; tl ] -> elems := show ~nested:true h elem_t :: !elems; cur := tl
          | _ -> fin := true
        done;
        "[" ^ String.concat " " (List.rev !elems) ^ "]"
      end
      else begin
        let j, ths = select th d in
        let name =
          match (ctor_names d).(j) with Some n -> n | None -> Printf.sprintf "<%s #%d>" d.dname (j + 1)
        in
        let fts = List.map (fun f -> subst_params f args) (List.nth d.ctors j) in
        if fts = [] then name
        else
          let s = name ^ " " ^ String.concat " " (List.map2 (fun x ft -> show ~nested:true x ft) ths fts) in
          if nested then "(" ^ s ^ ")" else s
      end
  | _ -> show_dynamic (force th)
