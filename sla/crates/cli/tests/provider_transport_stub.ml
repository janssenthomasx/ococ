type timeouts = { total_ms : int option; headers_ms : int option; chunk_ms : int option }
let default_timeouts = { total_ms=None; headers_ms=Some 300000; chunk_ms=Some 900000 }
type auth = No_auth | Bearer of string | Header of string * string | Api_key of { header : string; prefix : string; key : string }
let api_key ?header ?prefix key = let header=Option.value header ~default:"authorization" in let prefix=match prefix with Some p->p|None->if String.lowercase_ascii header="authorization" then "Bearer " else "" in Api_key {header;prefix;key}
let openai_auth key = api_key key
let anthropic_auth key = api_key ~header:"x-api-key" key
type request = { url : string; body : string; headers : (string*string) list; auth : auth; timeouts : timeouts; curl_path : string; method_ : string; content_type : string; encoding : Ai_core.Request_encoding.t option }
let make_request ~url ~body ?(headers=[]) ?(auth=No_auth) ?(timeouts=default_timeouts) ?(curl_path="curl") ?(method_="POST") ?(content_type="application/json") ?encoding () =
  { url; body; headers; auth; timeouts; curl_path; method_; content_type; encoding }
type error = { message : string; problem : string; status : int option; code : string option; retry_after_ms : int option; retryable : bool; scope : string option; timeout_ms : int option; headers : (string*string) list; body : string option; http : Provider_error.http_context option; cause : string option; delivery : string option; operation : string option }
type response_info = { status : int; headers : (string*string) list }
exception Provider_error of Provider_openai.error
let script_events : Turn.event list ref = ref []
let script_error : error option ref = ref None
let script_payloads : string list ref = ref []
let of_provider_error ?http (e:Provider_openai.error) =
  let http = match (e.http, http) with None, Some (url,status,headers) -> Some { Provider_error.url; status; headers } | _ -> e.http in
  { message=e.message; problem=e.problem; status=e.status; code=e.code; retry_after_ms=e.retry_after_ms; retryable=false; scope=None; timeout_ms=None; headers=(match http with Some h->h.headers|None->[]); body=e.body; http; cause=e.cause; delivery=None; operation=None }
let send_sse ?include_done:_ ?events:_ ?terminal:_ ?on_info _request ~on_payload =
  match !script_error with Some e -> Error e | None -> (match on_info with Some f -> f { status=200; headers=[("content-type","text/event-stream")] } | None -> ()); List.iter on_payload !script_payloads; Ok { status=200; headers=[("content-type","text/event-stream")] }
let stream_openai ?metadata_key:_ ?require_finish_reason:_ ?include_raw:_ ?custom_tools:_ _request ~on_event =
  match !script_error with Some e -> Error e | None -> List.iter on_event !script_events; Ok { status=200; headers=[] }
let stream_anthropic ?metadata_key:_ ?include_raw:_ _request ~on_event =
  match !script_error with Some e -> Error e | None -> List.iter on_event !script_events; Ok { status=200; headers=[] }

let retryable_of ~problem ~status ~headers:_ ~message:_ ~code:_ =
  match problem with "rate-limit"|"internal"|"incomplete-stream"|"unknown"|"network"|"timeout" -> true
  | _ -> (match status with Some s -> s >= 500 | None -> false)
let send_collect request = match !script_error with Some e -> Error e | None -> ignore request; Ok ({ status=200; headers=[] }, String.concat "" !script_payloads)

let send_stream _request ~on_chunk = match !script_error with Some e -> Error e | None -> List.iter on_chunk !script_payloads; Ok { status=200; headers=[] }
let timeouts_of_total total = { total_ms=Some total; headers_ms=None; chunk_ms=None }
exception Interrupted_stream
let interrupt_check () = None
let set_interrupt_check _check = ()
