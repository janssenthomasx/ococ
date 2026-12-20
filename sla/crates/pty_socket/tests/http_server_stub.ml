(* Stub Http_server for the pty_socket differential oracle.
   header/query_param/cors_origin_allowed/unauthorized are the
   real implementations copied from lib/http_server.ml;
   authorized's credential check is scripted (auth_fact);
   write_all is the real write loop. *)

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

let header (request : request) name =
  List.assoc_opt (String.lowercase_ascii name) request.headers

let query_param (request : request) name = List.assoc_opt name request.query

let auth_fact = ref false

let authorized ?password _request =
  match password with
  | None | Some "" -> true
  | Some _ -> !auth_fact

let json_response ?(status = 200) value =
  {
    status;
    headers = [ ("content-type", "application/json") ];
    body = Json.to_string value;
  }

let error_response tag message =
  let status = if tag = "UnauthorizedError" then 401 else 500 in
  json_response ~status
    (Json.Object [ ("_tag", Json.String tag); ("message", Json.String message) ])

let unauthorized request =
  let challenge =
    match header request "sec-fetch-mode" with
    | None | Some "navigate" -> true
    | Some _ -> false
  in
  let base = error_response "UnauthorizedError" "Authentication required" in
  if challenge then
    {
      base with
      headers =
        ("www-authenticate", "Basic realm=\"Secure Area\"") :: base.headers;
    }
  else base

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
      && List.for_all
           (fun label ->
             label <> ""
             && String.for_all
                  (fun c ->
                    (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-')
                  label)
           (String.split_on_char '.' labels))

let write_all fd s =
  let bytes = Bytes.of_string s in
  let rec go offset =
    if offset < Bytes.length bytes then
      let n = Unix.write fd bytes offset (Bytes.length bytes - offset) in
      go (offset + n)
  in
  go 0
