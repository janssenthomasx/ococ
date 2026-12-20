(* Oracle stub for Http_server: only the surface
   lib/server_media.ml touches (request/response records,
   trim, json_response), copied verbatim from
   lib/http_server.ml. *)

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

let trim s =
  let len = String.length s in
  let rec start i =
    if i < len && (s.[i] = ' ' || s.[i] = '\t') then start (i + 1) else i
  in
  let rec stop i =
    if i > 0 && (s.[i - 1] = ' ' || s.[i - 1] = '\t' || s.[i - 1] = '\r')
    then stop (i - 1)
    else i
  in
  let a = start 0 and b = stop len in
  if b <= a then "" else String.sub s a (b - a)

let json_response ?(status = 200) value =
  {
    status;
    headers = [ ("content-type", "application/json") ];
    body = Json.to_string value;
  }
