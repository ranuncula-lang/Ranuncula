(* Splitting into grapheme clusters (extended grapheme clusters of Unicode Standard Annex #29).
   Spec "Counting strings": follows Unicode 18.0. Data comes from Unicode_data (a generated file). *)

type gcb =
  | Other | CR | LF | Control | Extend | ZWJ | RI | Prepend | SpacingMark | L | V | T | LV | LVT

(* binary search in an array of closed ranges [first; last] sorted ascending *)
let in_ranges (tbl : int array) cp =
  let n = Array.length tbl / 2 in
  let lo = ref 0 and hi = ref (n - 1) and found = ref false in
  while (not !found) && !lo <= !hi do
    let mid = (!lo + !hi) / 2 in
    if cp < tbl.(2 * mid) then hi := mid - 1
    else if cp > tbl.((2 * mid) + 1) then lo := mid + 1
    else found := true
  done;
  !found

let gcb_of cp =
  let open Unicode_data in
  if in_ranges gcb_cr cp then CR
  else if in_ranges gcb_lf cp then LF
  else if in_ranges gcb_control cp then Control
  else if in_ranges gcb_extend cp then Extend
  else if in_ranges gcb_zwj cp then ZWJ
  else if in_ranges gcb_regional_indicator cp then RI
  else if in_ranges gcb_prepend cp then Prepend
  else if in_ranges gcb_spacingmark cp then SpacingMark
  else if in_ranges gcb_l cp then L
  else if in_ranges gcb_v cp then V
  else if in_ranges gcb_t cp then T
  else if in_ranges gcb_lv cp then LV
  else if in_ranges gcb_lvt cp then LVT
  else Other

type incb = INone | IConsonant | IExtend | ILinker

let incb_of cp =
  let open Unicode_data in
  if in_ranges incb_consonant cp then IConsonant
  else if in_ranges incb_linker cp then ILinker
  else if in_ranges incb_extend cp then IExtend
  else INone

let is_ext_pict cp = in_ranges Unicode_data.extended_pictographic cp

(* Turn a UTF-8 string into an array of (code point, start byte offset). The input must be valid UTF-8 *)
let decode s =
  let n = String.length s in
  let out = ref [] in
  let i = ref 0 in
  while !i < n do
    let d = String.get_utf_8_uchar s !i in
    out := (Uchar.to_int (Uchar.utf_decode_uchar d), !i) :: !out;
    i := !i + max 1 (Uchar.utf_decode_length d)
  done;
  Array.of_list (List.rev !out)

(* (start byte offset, byte offset after the end) of each grapheme cluster *)
let clusters s : (int * int) list =
  let cps = decode s in
  let n = Array.length cps in
  if n = 0 then []
  else begin
    let props = Array.map (fun (cp, _) -> gcb_of cp) cps in
    let bounds = ref [ 0 ] in
    (* GB11: inside an ExtPict Extend* sequence *)
    let in_ep = ref false in
    (* GB9c (Unicode 18.0): after a Linker, followed only by InCB=Extend *)
    let after_linker = ref false in
    (* GB12/13: number of RI immediately preceding *)
    let ri_run = ref 0 in
    let update i =
      let cp = fst cps.(i) in
      let p = props.(i) in
      (* keep the state before ZWJ for GB11 *)
      let ep_before = !in_ep in
      in_ep := is_ext_pict cp || (p = Extend && !in_ep);
      (match incb_of cp with ILinker -> after_linker := true | IExtend -> () | _ -> after_linker := false);
      ri_run := if p = RI then !ri_run + 1 else 0;
      ep_before
    in
    let ep_zwj = ref false in
    let ep_before0 = update 0 in
    ep_zwj := props.(0) = ZWJ && ep_before0;
    for i = 1 to n - 1 do
      let prev = props.(i - 1) and cur = props.(i) in
      let cp = fst cps.(i) in
      let is_hangul_lvt = function L | V | LV | LVT -> true | _ -> false in
      let no_break =
        if prev = CR && cur = LF then true (* GB3 *)
        else if prev = Control || prev = CR || prev = LF then false (* GB4 *)
        else if cur = Control || cur = CR || cur = LF then false (* GB5 *)
        else if prev = L && is_hangul_lvt cur then true (* GB6 *)
        else if (prev = LV || prev = V) && (cur = V || cur = T) then true (* GB7 *)
        else if (prev = LVT || prev = T) && cur = T then true (* GB8 *)
        else if cur = Extend || cur = ZWJ then true (* GB9 *)
        else if cur = SpacingMark then true (* GB9a *)
        else if prev = Prepend then true (* GB9b *)
        else if incb_of cp = IConsonant && !after_linker then true (* GB9c *)
        else if !ep_zwj && is_ext_pict cp then true (* GB11 *)
        else if prev = RI && cur = RI && !ri_run mod 2 = 1 then true (* GB12, GB13 *)
        else false (* GB999 *)
      in
      if not no_break then bounds := snd cps.(i) :: !bounds;
      let ep_before = update i in
      ep_zwj := cur = ZWJ && ep_before
    done;
    let starts = List.rev !bounds in
    let ends = List.tl starts @ [ String.length s ] in
    List.combine starts ends
  end

(* ASCII text: every byte is a cluster, except that CR LF is one (GB3). Counted without building the clusters *)
let length s =
  if String.for_all (fun c -> Char.code c < 0x80) s then begin
    let n = String.length s in
    let k = ref n in
    for i = 0 to n - 2 do if s.[i] = '\r' && s.[i + 1] = '\n' then decr k done;
    !k
  end
  else List.length (clusters s)

let nth s i =
  match List.nth_opt (clusters s) i with Some (a, b) -> Some (String.sub s a (b - a)) | None -> None

(* the string joining grapheme clusters [start, end). Some only when 0 <= start <= end <= length *)
let slice s start stop =
  let cs = Array.of_list (clusters s) in
  let n = Array.length cs in
  if 0 <= start && start <= stop && stop <= n then
    if start = stop then Some ""
    else
      let a = fst cs.(start) and b = snd cs.(stop - 1) in
      Some (String.sub s a (b - a))
  else None

let code_points s = Array.to_list (Array.map fst (decode s))
