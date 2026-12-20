(* Oracle host-call log: scripted stubs append one line per host
   call so the differential can compare call order and arguments
   against the SLA world's log. *)

let entries : string list ref = ref []

let log line = entries := !entries @ [ line ]

let reset () = entries := []

let all () = !entries
