module Subagent = struct
  let field_descriptions = [ ("description","Subagent task description"); ("prompt","Subagent prompt"); ("subagent_type","Subagent type") ]
  let description ?(wait=false) ?(join=false) () = "Subagent wait=" ^ string_of_bool wait ^ " join=" ^ string_of_bool join
  let depth_limit_of_experimental _experimental = 1
  type input = { description : string; prompt : string; subagent_type : string }
  type recovery = { child_session_id : string; parent_session_id : string; agent : string; description : string }
  let validate _json = Ok { description=""; prompt=""; subagent_type="" }
  let available_description ~registry:_ ~selected:_ description = description
  let depth_reached ~store:_ ~limit:_ _session = None
  type failure = { type_ : string; message : string }
  type output = { session_id : string; status : string; output : string }
  type execute_result = { content : Message.tool_content list; output : output }
  let model_ref_of_agent _agent = { Message.id=""; providerID=""; variant=None }
  let execute_typed ~store:_ ~agents:_ ~authorize:_ ~parent_session_id:_ ~depth_limit:_ ~wait:_ ~join:_ ~resolve_model:_ ~is_running:_ ~on_progress:_ ~start_job:_ _input : (execute_result, failure) result = Error { type_=""; message="" }
end
module Question = struct
  let description = "question"
  type field = { key : string; title : string; description : string; type_ : string; custom : bool; options : (string * string * string) list }
  type form_request = { fields : field list; session_id : string; title : string; metadata : Json.t }
  type answer_value = Single of string | Multiple of string list
  type form_state = Cancelled of string option | Answered of (string * answer_value) list
end
let action = "task"
type permission_request = { action : string; resources : string list; save : string list option }
