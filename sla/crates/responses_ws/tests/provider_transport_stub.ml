(* Test stub for Provider_transport: the exact surface
   Responses_ws reaches (auth/request/error types, make_error,
   auth_headers/set_header copied verbatim, interrupted).
   The full module pulls Ai_core/Provider_error and the whole
   transport stack, absent from the oracle build. The http
   context field is omitted: Responses_ws never sets it. *)

type auth =
  | No_auth
  | Bearer of string
  | Header of string * string
  | Api_key of { header : string; prefix : string; key : string }

type request = {
  url : string;
  body : string;
  headers : (string * string) list;
  auth : auth;
}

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
  cause : string option;
  delivery : string option;
  operation : string option;
}

let make_error ~message ~problem ?status ?code ?retry_after_ms
    ?(retryable = false) ?scope ?timeout_ms ?(headers = []) ?body ?cause
    ?delivery ?operation () =
  { message; problem; status; code; retry_after_ms; retryable; scope;
    timeout_ms; headers; body; cause; delivery; operation }

let set_header headers (name, value) =
  let lower = String.lowercase_ascii name in
  List.filter (fun (k, _) -> String.lowercase_ascii k <> lower) headers
  @ [ (name, value) ]

let auth_headers (request : request) =
  let secret_error key =
    if key = "" then
      Some
        (make_error ~message:"Missing auth credential: apiKey"
           ~problem:"auth" ~delivery:"not-sent" ~operation:"request" ())
    else if key = "<redacted>" then
      Some
        (make_error
           ~message:
             "The API key is the \"<redacted>\" placeholder a printed key \
              leaves"
           ~problem:"auth" ~delivery:"not-sent" ~operation:"request" ())
    else None
  in
  let apply name value key =
    match secret_error key with
    | Some e -> Error e
    | None -> Ok (set_header request.headers (name, value))
  in
  match request.auth with
  | No_auth -> Ok request.headers
  | Bearer key -> apply "authorization" ("Bearer " ^ key) key
  | Header (name, key) -> apply name key key
  | Api_key { header; prefix; key } -> apply header (prefix ^ key) key

exception Interrupted_stream

let interrupted () = false
