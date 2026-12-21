type provider_error = { error : Message.error; retryable : bool; code : string option; body : string option; http : Provider_error.http_context option; raw_message : string option; delivery : string option }
let provider_error ?code ?raw_message ?(retryable = false) ?body ?http ?delivery error = { error; retryable; code; body; http; raw_message; delivery }
type request = { session_id : string; agent : Agent.info; model : Message.model_ref; step : int; attempt : int; last_step : bool; system : string list; history : Message.t list }
let unreachable_codes = [ "ECONNREFUSED"; "ENOTFOUND"; "EAI_AGAIN"; "ETIMEDOUT"; "ECONNRESET" ]
let is_network_class t = t = "network" || t = "provider.transport" || t = "timeout"
let is_unreachable (e : provider_error) = is_network_class e.error.type_ && (match e.code with Some c -> List.mem c unreachable_codes | None -> false)
let contains_ci h n = let h = String.lowercase_ascii h and n = String.lowercase_ascii n in let hl = String.length h and nl = String.length n in let rec go i = i + nl <= hl && (String.sub h i nl = n || go (i+1)) in nl = 0 || go 0
let is_certificate_failure (e : provider_error) =
  is_network_class e.error.type_ && List.exists (contains_ci ((Option.value e.code ~default:"") ^ " " ^ e.error.message))
    [ "err_cert_"; "err_tls_cert_"; "self_signed_cert"; "cert_has_expired"; "certificate verify failed"; "unable_to_verify_leaf_signature" ]
type tool_hooks = {
  question_ask : (Tool_task.Question.form_request -> Tool_task.Question.form_state) option;
  subagent_handler : (Message.json * ((string * Message.json) list -> unit) -> (Message.tool_content list * Message.json option * (string * Message.json) list option, Tool_loop.host_failure) result) option;
  websearch_handler : (Message.json * ((string * Message.json) list -> unit) -> (Message.tool_content list * Message.json option * (string * Message.json) list option, Tool_loop.host_failure) result) option;
  todo_enabled : bool option;
  full_codemode : bool;
  skill_resolve : (string -> (Instructions.skill option, string) result) option;
  instruction_discover : (Tool_read.discover_info -> unit) option;
  wait_handler : (unit -> (string, string) result) option;
  cancel_handler : (string list -> (string, string) result) option;
  env_secret_handler : (Tool_hooks.Env_secret.input -> (Tool_hooks.Env_secret.result, string) result) option;
  shell_env : (unit -> (string * string) list) option;
  redactor : (unit -> Tool_hooks.Env_secret.redactor) option;
  namespace_handler : (string -> Message.json -> (string * Message.json option * (string * Message.json) list option, string) result) option;
  media_handler : (string -> Message.json -> (string * Message.json option * (string * Message.json) list option, string) result) option;
  cd_handler : (Tool_cd_classify.Cd.authorize -> string option -> (string * Message.json option * (string * Message.json) list option, string) result) option;
  classify_handler : (Message.json -> (string * Message.json option * (string * Message.json) list option, string) result) option;
}
let no_tool_hooks = { question_ask=None; subagent_handler=None; websearch_handler=None; skill_resolve=None; instruction_discover=None; wait_handler=None; cancel_handler=None; env_secret_handler=None; shell_env=None; redactor=None; namespace_handler=None; media_handler=None; cd_handler=None; classify_handler=None; todo_enabled=None; full_codemode=false }
let apply_retry_hook ~delay_ms:_ (proposed : float option) = Option.map int_of_float proposed
type retry_state = { mutable attempts : int }
let fresh_retry_state () = { attempts = 0 }
type retry_decision = { retry : bool; delay_ms : int }
let retry_policy_decision _state _error = None
let retry_one_shot f = f ()
type delivery = Mini_service.delivery = Steer | Queue
