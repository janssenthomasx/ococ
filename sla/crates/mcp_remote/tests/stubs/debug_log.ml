(* No-op Debug_log stub for the http_engine oracle: sqrequest.ml
   only logs through it; discovery logging is not part of the
   differential surface. *)
let enabled () = false
let log _ = ()
let logf fmt = Printf.ksprintf (fun _ -> ()) fmt
