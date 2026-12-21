let site url = [url]
type source = { message_id : string; id : string }
type request = { id : string; session_id : string; action : string; resources : string list; save : string list option; source : source option; message : string option; required : bool; metadata : (string * string) list; metadata_json : Message.json option; files : Message.json option; scope : string option; tool_name : string option; tool_input : Message.json option }
let metadata_json_of_request request = List.map (fun (k,v) -> (k, Json.String v)) request.metadata
let pending : request list ref = ref []
let find_pending id = List.find_opt (fun r -> r.id = id) !pending
let pending_requests () = !pending
let register_pending request = pending := request :: !pending; request
let make_request ?id ?save ?source ?(metadata=[]) ?files ?scope ?tool_name ?tool_input ~session_id ~action ~resources () =
  { id=Option.value id ~default:"per_1"; session_id; action; resources; save; source; message=None; required=false; metadata; metadata_json=None; files; scope; tool_name; tool_input }
type effect = Allow | Deny | Ask
let effect_of_string = function "allow" -> Some Allow | "deny" -> Some Deny | "ask" -> Some Ask | _ -> None
type rule = { action : string; resource : string; effect : effect }
let policy_for _rules _permissions : rule list = []
type blocked = { reason : string option }
type decision = Allowed | Denied of blocked | Asking of request
let decide ?unattended:_ ~managed:_ ~policy:_ ~saved:_ request = Asking request
type reply = Once | Always | Reject
let resolve_pending ~request_id:_ ~reply:_ ?message:_ () = ()
let from_rules _rules : rule list = []
type leaf = { action : string; resources : string list; save : string list option; metadata : (string * Message.json) list }
let assert_leaf _leaf = Ok ()
type auto_mode = Autoaccept
let auto_reply ~mode:_ _request = Some Once
let blocked_message _request = ""
let effect_to_string = function Allow -> "allow" | Deny -> "deny" | Ask -> "ask"
type evaluation = { effect : effect }
let evaluate _policy _action _resource = { effect = Ask }
let is_action_denied _policy _action = false
let noninteractive_reply ~auto:_ _request = (Reject, None)
let noninteractive_requested_message _request = ""
let permission_rejected_feedback = ""
let wait_reply _request = (Once, None)
