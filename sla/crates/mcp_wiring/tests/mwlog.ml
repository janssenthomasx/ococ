(* Shared observable-event log for the mcp_wiring differential:
   stubs and the oracle driver append canonical lines here; the
   driver drains and prints them after each scenario step. *)
let lines : string list ref = ref []

let add line = lines := !lines @ [ line ]

let drain () =
  let out = !lines in
  lines := [];
  out
