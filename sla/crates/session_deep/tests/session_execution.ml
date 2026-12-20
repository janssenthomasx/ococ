let registered = ref false
let settle_hooks : (string -> unit) list ref = ref []

let on_settle_asks hook =
  registered := true;
  settle_hooks := !settle_hooks @ [ hook ]

let settle_asks session_id = List.iter (fun hook -> hook session_id) !settle_hooks
