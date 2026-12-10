(* Run the Io computation of the entry: Rana performs the operations of Io that no handler takes (reference "Io and input/output", A43) *)
let run (start : Runtime.thunk) : Runtime.thunk = Prims.run_eff ~perform:(fun a args -> a.Runtime.arun args) start
