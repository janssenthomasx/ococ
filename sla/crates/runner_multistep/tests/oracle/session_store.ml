type t = (string * Session.t) list ref

let get store session_id = List.assoc_opt session_id !store
