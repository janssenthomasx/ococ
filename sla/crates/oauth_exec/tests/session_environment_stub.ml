type t = { mutable vars : (string * (string * string) list) list }
let global = { vars=[] }
let set t session_id variables = t.vars <- (session_id, variables) :: t.vars
let get t session_id = Option.value (List.assoc_opt session_id t.vars) ~default:[]
let clear t session_id = t.vars <- List.filter (fun (id,_) -> id <> session_id) t.vars
