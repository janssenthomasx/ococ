(* Shared ordered side-effect log for the oracle stubs: every
   stub appends here so cross-module call order is observable. *)

let entries : string list ref = ref []

let add line = entries := !entries @ [ line ]
let reset () = entries := []
