(* 道具のコマンド (仕様の外): rana fmt、rana repl、rana doc *)
open Ranuncula

let read_file f = In_channel.with_open_bin f In_channel.input_all

(* rana fmt [--check] [--no-break] [FILE...]
   FILE を指定すれば、そのファイルを書き換える。指定しなければ標準入力を整形して標準出力に出す。
   --check は書き換えず、整形が要るファイルの名前を出して終了コード 1 にする。
   --no-break は、並列の要素の改行を足さない。構文エラーのあるソースは整形せず、終了コード 2 *)
let fmt args =
  let check = List.mem "--check" args and break = not (List.mem "--no-break" args) in
  let files = List.filter (fun a -> a <> "--check" && a <> "--no-break") args in
  (match List.find_opt (fun a -> String.length a > 0 && a.[0] = '-') files with
  | Some a -> prerr_endline ("知らない指定です: " ^ a); prerr_endline "使い方: rana fmt [--check] [--no-break] [FILE...]"; exit 2
  | None -> ());
  let format name text =
    match ignore (Parser.parse_source (Errors.make_source name text)) with
    | () -> Fmt.format ~break text
    | exception Errors.Error (k, msg, pos) -> prerr_endline (Errors.render k msg pos); exit 2
  in
  let need = ref false in
  if files = [] then begin
    let text = In_channel.input_all stdin in
    let out = format "<stdin>" text in
    if check then (if out <> text then (need := true; print_endline "<stdin>")) else print_string out
  end
  else
    List.iter
      (fun f ->
        let text = try read_file f with Sys_error m -> prerr_endline ("ファイルを読めません: " ^ m); exit 2 in
        let out = format f text in
        if out <> text then
          if check then (need := true; print_endline f)
          else Out_channel.with_open_bin f (fun oc -> output_string oc out))
      files;
  exit (if !need then 1 else 0)
