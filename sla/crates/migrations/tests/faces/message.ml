(* Message face: now_ms scripted as base + step * idx,
   mirroring the SLA port's host clock. *)

let base = 1700000000000
let step = 7
let idx = ref 0

let reset () = idx := 0

let now_ms () =
  let v = base + (step * !idx) in
  idx := !idx + 1;
  Int64.of_int v
