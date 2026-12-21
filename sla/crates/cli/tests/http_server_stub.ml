type request = { method_ : string; path : string; query : (string * string) list; headers : (string * string) list; body : string }
type response = { status : int; headers : (string * string) list; body : string }
let reason = function 200 -> "OK" | 204 -> "No Content" | 400 -> "Bad Request" | 404 -> "Not Found" | 409 -> "Conflict" | 500 -> "Internal Server Error" | _ -> ""
let json_response ?(status=200) value : response = { status; headers=[("content-type","application/json")]; body=Json.to_string value }
let query_param (request : request) name = List.assoc_opt name request.query
let header (request : request) name = List.assoc_opt (String.lowercase_ascii name) (List.map (fun (k,v) -> (String.lowercase_ascii k, v)) request.headers)
let percent_decode s = s
let trim = String.trim
let js_number_of_string s = float_of_string_opt s
let write_all _fd _contents = ()
let parse_request _raw = None
type route = Protocol.route
type handler = request -> route -> (string * string) list -> response option
let listen ~host:_ ~port:_ () = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0
let port_of_socket _fd = 0
let accept_one_async ~password:_ ~handler:_ _fd = ()

let handle ~handler request = match handler request { Protocol.meth=""; pattern=""; operation="" } [] with Some response -> response | None -> { status=404; headers=[]; body="" }
let load_web_bundle_from_env () = ()
let set_cors_origins _origins = ()
let set_server_port _port = ()
