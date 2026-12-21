let site url = [url]
type source = { message_id : string; id : string }
type request = { id : string; session_id : string; action : string; resources : string list; save : string list option; source : source option; message : string option; required : bool; metadata : (string * string) list; files : Message.json option; scope : string; tool_name : string option; tool_input : Message.json option }
let metadata_json_of_request request = List.map (fun (k,v) -> (k, Json.String v)) request.metadata
let pending : request list ref = ref []
let find_pending id = List.find_opt (fun r -> r.id = id) !pending
let pending_requests () = !pending
let register_pending request = pending := request :: !pending; request
let make_request ?id ?save ?source ?(metadata=[]) ?files ?(scope="") ~session_id ~action ~resources () =
  { id=Option.value id ~default:"per_1"; session_id; action; resources; save; source; message=None; required=false; metadata; files; scope; tool_name=None; tool_input=None }
type effect = Allow | Deny | Ask
let effect_of_string = function "allow" -> Some Allow | "deny" -> Some Deny | "ask" -> Some Ask | _ -> None
type rule = { action : string; resource : string; effect : effect }
let policy_for rules _permissions = rules
type decision = Allowed | Denied of string | Asking of request
let decide ~managed:_ ~policy:_ ~saved:_ request = Asking request
type reply = Once | Always | Reject
let resolve_pending ~request_id:_ ~reply:_ ?message:_ () = ()
