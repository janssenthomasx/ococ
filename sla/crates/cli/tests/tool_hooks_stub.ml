module Skill = struct let input_description="Skill id" end
module Cancel = struct
  let input_description="Cancel reason"
  type outcome = Cancelled | Finished | Missing
  let execute ~outcome:_ _ids = ""
end
module Env_secret = struct
  let name_description = "name"
  let reason_description = "reason"
  let scope_description = "scope"
  type scope = Project | Global
  type summary = { name : string; scope : scope }
  type input = { name : string; reason : string option; scope : scope option }
  type form_request = { name : string; message : string; reason : string option; title : string; default_scope : scope }
  type form_outcome = Cancelled of string option | Answered of { status : string; scope : scope option }
  let reserved_names = []
  let valid_name _name = true
  let scope_of_string = function "project" -> Some Project | "global" -> Some Global | _ -> None
  let scope_to_string = function Project -> "project" | Global -> "global"
  let form_tool : (string * string) option ref = ref None
  let last_error_metadata : (string * Message.json) list option ref = ref None
  type redactor = string -> string
  type result = string
  let create_redactor _values _retired : redactor = fun text -> text
  let execute_with_metadata ~authorize:_ ~list:_ ~ask:_ _input = Ok ""
end
module Websearch = struct
  type provider = { id : string; name : string; env : string }
  type selection = Random | Provider of string | Disabled
  type service = { providers : provider list }
  let provider_key = "websearch.provider"
  let providers = []
  let hosted_provider = { id="opencode"; name="OpenCode"; env="" }
  let selection_of_config _value = Some Random
  let make_service ~configured:_ ~kv_get:_ ~kv_set:_ ~kv_remove:_ ~providers ~execute:_ () = { providers }
  let execute_provider_credential _transport ~user_agent:_ ~credential:_ _provider ~query:_ = Error "stub"
  let available _service = false
  let default_provider _service = Ok None
  let sort_providers providers = providers
  type response = { provider_id : string; results : Tool_web.Websearch.search_result list }
  let providers_sorted = []
  let query _service ?provider_id:_ ?session_id:_ ?on_provider:_ ~query:_ () : (response, Tool_web.Websearch.error) result = Error Tool_web.Websearch.Provider_required
  let select _service _selection = ()
end
module Wait = struct
  let input_description = "Wait"
  type job = { id : string; session_id : string; kind : string; status : string; agent : string option; description : string option; command : string option; path : string option; started_ms : int; completed_ms : int option }
  let job ~id ~session_id ~kind ~status ?agent ?description ?command ?path ~started_ms ?completed_ms () = { id; session_id; kind; status; agent; description; command; path; started_ms; completed_ms }
  type inbox_item = { id : string; kind : string; delivery : string; text : string; metadata : (string * Json.t) list }
  type wake = Steer of string | Job_wake | Timeout
  type finished = { id : string; status : string; duration_ms : int option; body : string option; output_length : int option }
  let max_wait_ms = 60000
  let execute ~session_id:_ ~cap_ms:_ ~now_ms:_ ~jobs:_ ~inbox:_ ~cancel_inbox:_ ~collect:_ ~get:_ ~save:_ = ""
end
