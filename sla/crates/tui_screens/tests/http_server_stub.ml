type request = { meth : string; path : string; query : (string * string) list; headers : (string * string) list; body : string }
type response = { status : int; headers : (string * string) list; body : string }
let reason = function 200 -> "OK" | 204 -> "No Content" | 400 -> "Bad Request" | 404 -> "Not Found" | 409 -> "Conflict" | 500 -> "Internal Server Error" | _ -> ""
let json_response ?(status=200) value : response = { status; headers=[("content-type","application/json")]; body=Json.to_string value }
let query_param (request : request) name = List.assoc_opt name request.query
let header (request : request) name = List.assoc_opt (String.lowercase_ascii name) (List.map (fun (k,v) -> (String.lowercase_ascii k, v)) request.headers)
let percent_decode s = s
let trim = String.trim
let js_number_of_string s = float_of_string_opt s
