(* Oracle stub for Message: deterministic Identifier.ascending
   and now_ms feeds, mirrored by SsGen in the SLA crate. *)
module Identifier = struct
  let counter = ref 0

  let ascending () =
    incr counter;
    Printf.sprintf "asc%04d" !counter
end

let ms_counter = ref 0

let now_ms () =
  let value = Int64.add 1700000000000L (Int64.of_int !ms_counter) in
  incr ms_counter;
  value
