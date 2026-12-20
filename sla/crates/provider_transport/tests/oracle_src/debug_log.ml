(* Scripted Debug_log stub: enabled flag + recorded lines.
   truncate is the real implementation. *)
let enabled_ref = ref false
let lines : string list ref = ref []
let ensure_calls = ref 0

let enabled () = !enabled_ref
let ensure () = incr ensure_calls
let log line = if enabled () then lines := !lines @ [ line ]
let logf fmt = Printf.ksprintf log fmt

let truncate ?(max = 500) text =
  if String.length text <= max then text
  else String.sub text 0 max ^ "...[truncated]"

let reset () =
  enabled_ref := false;
  lines := [];
  ensure_calls := 0

let take_lines () =
  let out = !lines in
  lines := [];
  out
