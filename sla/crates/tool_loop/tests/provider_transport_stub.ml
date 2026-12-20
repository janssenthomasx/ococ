(* Mirror stub for Provider_transport.interrupted: a
   scripted flag the oracle sets per case. *)

let interrupted_flag = ref false

let interrupted () = !interrupted_flag
