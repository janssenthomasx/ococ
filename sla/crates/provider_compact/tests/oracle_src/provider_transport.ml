(* Verbatim extracts of lib/provider_transport.ml: timeouts/default_timeouts,
   auth, request, make_request, error, response_info. send_collect and
   collect_sse are scripted host refs (the real curl engine is not
   compiled into the oracle; provider_compact's config injection points
   and the default-send dispatch are exercised against these scripts). *)
let default_headers_timeout_ms = 300_000
let default_chunk_timeout_ms = 900_000
let max_retries = 10
let max_timeout_retries = 3
let retry_after_max_ms = 15 * 60 * 1000

type timeouts = {
  total_ms : int option;
  headers_ms : int option;
  chunk_ms : int option;
}

let default_timeouts =
  {
    total_ms = None;
    headers_ms = Some default_headers_timeout_ms;
    chunk_ms = Some default_chunk_timeout_ms;
  }


type auth =
  | No_auth
  | Bearer of string
  | Header of string * string (* header name, raw secret *)
  | Api_key of { header : string; prefix : string; key : string }

type request = {
  url : string;
  body : string;
  headers : (string * string) list;
  auth : auth;
  timeouts : timeouts;
  curl_path : string;
  (* Media / realtime negotiation: non-POST methods and non-JSON
     bodies (multipart form, SDP). Defaults keep the chat shape. *)
  method_ : string;
  content_type : string;
  (* http.encoding: JSON body compression (request-encoding). *)
  encoding : Ai_core.Request_encoding.t option;
}

let make_request ~url ~body ?(headers = []) ?(auth = No_auth)
    ?(timeouts = default_timeouts) ?(curl_path = "curl")
    ?(method_ = "POST") ?(content_type = "application/json") ?encoding () =
  (* Request preparation sanitizes lone surrogates everywhere but
     the model (sanitize.test.ts); the JSON body is where message
     text, tool input/output and native land. Clean bodies pass
     through byte-identical. *)
  let body =
    if content_type = "application/json" then
      let sanitized = Ai_core.sanitize_surrogates body in
      if sanitized = body then body else sanitized
    else body
  in
  {
    url;
    body;
    headers;
    auth;
    timeouts;
    curl_path;
    method_;
    content_type;
    encoding;
  }

type error = {
  message : string;
  problem : string;
  status : int option;
  code : string option;
  retry_after_ms : int option;
  retryable : bool;
  scope : string option; (* "headers" | "chunk" | "total" *)
  timeout_ms : int option;
  headers : (string * string) list;
  (* AIError.reason retention: complete body, HTTP context, cause. *)
  body : string option;
  http : Provider_error.http_context option;
  cause : string option;
  (* AIError.Network/Timeout transport annotation (schema/errors.ts):
     delivery "not-sent" | "rejected" | "ambiguous" | "accepted",
     operation "request" | "read" | "write". One-shot notRun and
     media READ_RETRY isRetryable read these. *)
  delivery : string option;
  operation : string option;
}

let make_error ~message ~problem ?status ?code ?retry_after_ms
    ?(retryable = false) ?scope ?timeout_ms ?(headers = []) ?body ?http
    ?cause ?delivery ?operation () =
  {
    message;
    problem;
    status;
    code;
    retry_after_ms;
    retryable;
    scope;
    timeout_ms;
    headers;
    body;
    http;
    cause;
    delivery;
    operation;
  }

type response_info = { status : int; headers : (string * string) list }

let script_collect :
    (request -> (response_info * string, error) result) ref =
  ref (fun _ -> failwith "unscripted send_collect")

let script_payloads :
    (request -> (string list, error) result) ref =
  ref (fun _ -> failwith "unscripted collect_sse")

let last_request : request option ref = ref None
let send_calls = ref 0

let send_collect request =
  incr send_calls;
  last_request := Some request;
  !script_collect request

let collect_sse ?include_done ?events ?terminal request =
  ignore include_done; ignore events; ignore terminal;
  incr send_calls;
  last_request := Some request;
  match !script_payloads request with
  | Ok payloads -> Ok ({ status = 200; headers = [] }, payloads)
  | Error e -> Error e
