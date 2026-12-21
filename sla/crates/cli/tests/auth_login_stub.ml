type answer = (string * Json.t) list
type attempt = { attempt_id : string; url : string; instructions : string; mode : string; paste : bool; notice : string option; created_ms : int; expires_ms : int }
type attempt_status = Complete | Failed of string | Expired | Pending
type command_attempt = { command_attempt_id : string; command_created_ms : int; command_expires_ms : int }
type command_status = Command_complete | Command_failed of string | Command_expired | Command_pending of string option
type form_field = {
  key : string; title : string option; description : string option;
  placeholder : string option; required : bool; custom : bool;
  min_length : int option; pattern : string option;
  default : Json.t option; options : (string * string) list option;
  type_ : string;
}
let form_field ~required ?description ?placeholder ?min_length ?pattern ?default ?options ?(custom=false) ~title ~key type_ =
  { key; title=Some title; description; placeholder; required; custom; min_length; pattern; default; options; type_ }
type key_method = { label : string option; form : form_field list option }
type env_method = { names : string list }
type external_method = { id : string; label : string; form : form_field list option }
type command_method = { id : string; label : string; command : string list }
type oauth_method = { id : string; label : string; form : form_field list option }
type method_ =
  | Key_method of key_method
  | Env_method of env_method
  | External_method of external_method
  | Command_method of command_method
  | OAuth_method of oauth_method
type integration = { id : string; name : string; metadata_source : string option; experimental_status : string option; methods : method_ list; connections : Json.t list }
type event =
  | Intro of string | Outro of string
  | Spinner_start of string | Spinner_stop of string * int
  | Log_info of string | Log_step of string | Log_success of string
  | Log_error of string | Log_message of string | Open_url of string
type choice = { label : string; value : string }
type login_input = { target : string option; method_target : string option; answers : string list; interactive : bool }
type account_input = { account_target : string option; credential_target : string option; account_interactive : bool }
type client = {
  load_integrations : unit -> (integration list, string) result;
  wellknown_add : string -> (unit, string) result;
  connect_key : integration_id:string -> key:string -> answer:answer option -> (unit, string) result;
  connect_external : integration_id:string -> method_id:string -> answer:answer option -> (unit, string) result;
  oauth_connect : integration_id:string -> method_id:string -> answer:answer option -> label:string option -> (attempt, string) result;
  oauth_status : integration_id:string -> attempt_id:string -> (attempt_status, string) result;
  oauth_complete : integration_id:string -> attempt_id:string -> code:string -> (unit, string) result;
  oauth_cancel : integration_id:string -> attempt_id:string -> unit;
  command_connect : integration_id:string -> method_id:string -> (command_attempt, string) result;
  command_status : integration_id:string -> attempt_id:string -> (command_status, string) result;
  command_cancel : integration_id:string -> attempt_id:string -> unit;
  select_integration : choice list -> (string, string) result;
  select_method : (string * string) list -> (string, string) result;
  prompt_secret : string -> (string, string) result;
  prompt_code : string -> (string, string) result;
  prompt_field : form_field -> (Json.t option, string) result;
  sleep_ms : int -> unit;
  emit : event -> unit;
}
let login _client _input = Error ""
let logout ~remove:_ _client _input = Error ""
let switch ~activate:_ _client _input = Error ""
let resolve_integration _integrations _target = Error ""
let sort_integrations integrations = integrations
let load_integrations _client = []
let export_output ~tty:_ ~integrations:_ ~target:_ _credentials = Ok (None, "")
let import_text _store _text = Error ""
let import_no_input_error = ""
let account_target _account = ""
let credential_connections _integration : (string * string) list = []
let target _integration = ""
