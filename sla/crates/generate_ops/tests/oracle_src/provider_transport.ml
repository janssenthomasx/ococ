(* Provider_transport face: auth/request/error/response types,
   api_key and header_value verbatim from
   lib/provider_transport.ml; make_request builds the record
   (the real one's lone-surrogate JSON sanitizing is a host
   face, see GAPS AE7-generate_ops) and send_collect is never
   reached because env.http is injected by the oracle. *)
type auth =
  | No_auth
  | Bearer of string
  | Header of string * string
  | Api_key of { header : string; prefix : string; key : string }
let api_key ?header ?prefix key =
  let header = Option.value header ~default:"authorization" in
  let prefix =
    match prefix with
    | Some p -> p
    | None ->
        if String.lowercase_ascii header = "authorization" then "Bearer "
        else ""
  in
  Api_key { header; prefix; key }
type request = {
  url : string;
  body : string;
  headers : (string * string) list;
  auth : auth;
  method_ : string;
  content_type : string;
}
let make_request ~url ~body ?(headers = []) ?(auth = No_auth)
    ?(method_ = "POST") ?(content_type = "application/json") () =
  { url; body; headers; auth; method_; content_type }
type error = {
  message : string;
  problem : string;
  status : int option;
  code : string option;
  retry_after_ms : int option;
  retryable : bool;
  scope : string option;
  timeout_ms : int option;
  headers : (string * string) list;
  body : string option;
  http : Provider_error.http_context option;
  cause : string option;
  delivery : string option;
  operation : string option;
}
let make_error ~message ~problem ?status ?code ?retry_after_ms
    ?(retryable = false) ?scope ?timeout_ms ?(headers = []) ?body ?http
    ?cause ?delivery ?operation () =
  { message; problem; status; code; retry_after_ms; retryable; scope;
    timeout_ms; headers; body; http; cause; delivery; operation }
type response_info = { status : int; headers : (string * string) list }
let header_value name headers =
  let name = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.lowercase_ascii k = name then Some (String.trim v) else None)
    headers
let send_collect _request =
  Error (make_error ~message:"send_collect not scripted" ~problem:"network" ())
let render_auth = function
  | No_auth -> "none"
  | Bearer key -> "bearer:" ^ key
  | Header (name, value) -> "header:" ^ name ^ "=" ^ value
  | Api_key { header; prefix; key } ->
      "apikey:" ^ header ^ ":" ^ prefix ^ key
let render_request (request : request) =
  Printf.sprintf "http %s %s ct=%s auth=%s headers=[%s] body=%s"
    request.method_ request.url request.content_type
    (render_auth request.auth)
    (Host_log.pairs request.headers)
    (Host_log.escape request.body)
