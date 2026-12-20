(* Oracle stub for Http_server: the frame/header/cors surface
   server_sse uses, with the real logic copied from
   lib/http_server.ml (event_frame, heartbeat_frame,
   sse_headers, json_response, header, cors_origin_allowed,
   cors_headers). Socket serving functions are inert stubs;
   http_date_now is a fixed injected date. *)
type request = {
  method_ : string;
  path : string;
  query : (string * string) list;
  headers : (string * string) list;
  body : string;
}

type response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

type handler =
  request -> Protocol.route -> (string * string) list -> response option

let header (request : request) name =
  List.assoc_opt (String.lowercase_ascii name) request.headers

let json_response ?(status = 200) value =
  {
    status;
    headers = [ ("content-type", "application/json") ];
    body = Json.to_string value;
  }

let error_response tag message =
  json_response ~status:500
    (Json.Object [ ("_tag", Json.String tag); ("message", Json.String message) ])

let event_frame event = "data: " ^ Json.to_string event ^ "\n\n"

let heartbeat_frame = ": heartbeat\n\n"

let sse_headers =
  [
    ("content-type", "text/event-stream");
    ("cache-control", "no-cache, no-transform");
    ("x-accel-buffering", "no");
    ("x-content-type-options", "nosniff");
  ]

let cors_origins : string list ref = ref []

let set_cors_origins origins = cors_origins := origins

let cors_origin_allowed origin =
  let starts prefix =
    String.length origin >= String.length prefix
    && String.sub origin 0 (String.length prefix) = prefix
  in
  starts "http://localhost:" || starts "http://127.0.0.1:"
  || starts "oc://renderer"
  || origin = "tauri://localhost" || origin = "http://tauri.localhost"
  || origin = "https://tauri.localhost"
  || List.mem origin !cors_origins
  ||
  (* ^https://([a-z0-9-]+\.)*opencode\.ai$ *)
  let suffix = ".opencode.ai" in
  starts "https://"
  &&
  let host = String.sub origin 8 (String.length origin - 8) in
  host = "opencode.ai"
  || (String.length host > String.length suffix
      && String.sub host
           (String.length host - String.length suffix)
           (String.length suffix)
         = suffix
      &&
      let labels =
        String.sub host 0 (String.length host - String.length suffix)
      in
      labels <> ""
      && String.for_all
           (fun c ->
             (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-'
             || c = '.')
           labels)

let cors_headers request =
  match header request "origin" with
  | Some origin when cors_origin_allowed origin ->
      [ ("access-control-allow-origin", origin) ]
  | _ -> []

let http_date_now () = "Wed, 01 Jan 2025 00:00:00 GMT"

let authorized ?password:_ _request = true

let handle ?password:_ ~handler:_ _request =
  { status = 200; headers = []; body = "" }

let listen ?host:_ ~port:_ () =
  Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0

let read_request _fd = ""

let parse_request _raw : (request, string) result = Error "stub"

let write_all _fd _text = ()

let render_response _response = ""
