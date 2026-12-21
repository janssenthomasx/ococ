type skill_file = { text : string option; blob : string option }
type mismatch = { check : [ `Unlisted | `Size | `Digest | `Frontmatter ]; message : string }
type status = Connected | Failed of string | Needs_auth of string | Disabled | Pending
let status_to_string = function Connected -> "connected" | Failed _ -> "failed" | Needs_auth _ -> "needs_auth" | Disabled -> "disabled" | Pending -> "pending"

type server_status = { name : string; status : status; title : string option }
type prompt_argument = { name : string; required : bool option }
type prompt_message = { content : Json.t }
type prompt_result = { messages : prompt_message list }
type prompt = { server : string; name : string; arguments : prompt_argument list }

type event_message =
  | Event_active of { cursor : string; truncated : bool }
  | Event_heartbeat of { cursor : string }
  | Event_event of { event_id : string; timestamp : string; data : Json.t; cursor : string; truncated : bool }
  | Event_error_message of string
let event_stream_error_to_string error = error
let render_list _servers = ""
type server_config = Local of { command : string list } | Remote of { url : string; identity : string option; oauth : oauth }
and oauth = Oauth_config of oauth_config | Oauth_default | Oauth_disabled
and oauth_config = { client_id : string option; client_secret : string option; scope : string option; callback_port : int option; redirect_uri : string option; auth_server_metadata_url : string option }
type config = { servers : (string * server_config) list }
let of_config _config = { servers=[] }
let server_disabled _server = false
type add_input = { name : string; command : string list; url : string option; headers : (string * string) list option; environment : (string * string) list option; global : bool }
let add_server _input = Error ""
let resolve_config_path directory = directory ^ "/opencode.json"
let add_to_config_text text _name _server = text
let added_message name _path = name
