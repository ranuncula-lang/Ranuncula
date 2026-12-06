(* main.main の Io の値を解釈して入出力を実行する (仕様「Io と入出力」)

   入出力が起きる順序は io.then でつないだ順で、純粋な計算がいつ評価されるかには依存しない。
   「この後に何をするか」は OCaml のスタックではなくリストに積むので、
   `loop : io.then (io.println "x") (\ _ , loop)` のような繰り返しは一定の記憶で動く。

   処理の種類を足すとき (外部の関数の呼び出しなど) は、Runtime.action を持つ IoAct を返す
   関数を作るだけでよい。ここは action の中身を知らずに arun を呼ぶ。 *)
open Runtime

type k =
  | KThen of thunk (* 結果を渡す関数 *)
  | KAll of thunk list * thunk list (* 残りの Io と、集めた結果 (逆順) *)

let as_io th =
  match force th with VIo io -> io | _ -> Errors.internal "tried to run a value that is not Io"

let run (start : thunk) : thunk =
  let rec exec io ks =
    match io with
    | IoPure th -> return th ks
    | IoThen (a, f) -> exec (as_io a) (KThen f :: ks)
    | IoAll l -> (
        match Prims.list_items l with
        | [] -> return (ready Prims.nil_v) ks
        | first :: rest -> exec (as_io first) (KAll (rest, []) :: ks))
    | IoAct (a, args) -> return (ready (a.arun args)) ks
  and return th ks =
    match ks with
    | [] -> th
    | KThen f :: ks -> exec (as_io (ready (apply (force f) [ th ]))) ks
    | KAll (rest, acc) :: ks -> (
        let acc = th :: acc in
        match rest with
        | [] -> return (ready (Prims.list_of_thunks (List.rev acc))) ks
        | next :: rest -> exec (as_io next) (KAll (rest, acc) :: ks))
  in
  exec (as_io start) []
