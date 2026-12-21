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
