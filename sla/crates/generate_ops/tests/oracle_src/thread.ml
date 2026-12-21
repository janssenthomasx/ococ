(* Scripted Thread face. *)
let delay seconds =
  Host_log.add
    (Printf.sprintf "sleep ms=%d" (int_of_float (Float.round (seconds *. 1000.))))
let yield () = ()
