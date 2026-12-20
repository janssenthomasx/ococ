(* Oracle stub for Message: deterministic Identifier.ascending
   feed (zero-padded sequence, mirrored by the SLA port's
   evt_<seq> event ids). The oracle resets [counter] between
   independent states to mirror a fresh SLA event_seq. *)
module Identifier = struct
  let counter = ref 0

  let ascending () =
    incr counter;
    Printf.sprintf "%04d" !counter
end
