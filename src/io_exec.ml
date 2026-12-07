(* Interpret the Io value of main.main and perform input/output (reference "Io and input/output")

   I/O happens in the order joined by io.then, independent of when pure computations are evaluated.
   "What to do next" is pushed onto a list rather than the OCaml stack, so
   loops such as `loop : io.then (io.println "x") (\ _ , loop)` run in constant memory.

   To add a kind of operation (such as calling an external function), it is enough to write a function that
   returns an IoAct holding a Runtime.action. This module calls arun without knowing what the action does. *)
open Runtime

type k =
  | KThen of thunk (* function that receives the result *)
  | KAll of thunk list * thunk list (* remaining Io values and collected results (reversed) *)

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
