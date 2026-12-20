(* Scripted Http_server stub for the service oracle. trim and
   header are copied verbatim from lib/http_server.ml; listen /
   accept run against the Host scripted world. parse_request's
   result is discarded by lib/service.ml (its http_get parses
   the status line itself), so the stub returns unit. *)

type request = {
  method_ : string;
  path : string;
  query : (string * string) list;
  headers : (string * string) list;
  body : string;
}

type response = { status : int; headers : (string * string) list; body : string }

type route = string

type handler = request -> route -> (string * string) list -> response option

let header (request : request) name =
  List.assoc_opt (String.lowercase_ascii name) request.headers

let trim s =
  let len = String.length s in
  let rec start i = if i < len && (s.[i] = ' ' || s.[i] = '\t') then start (i + 1) else i in
  let rec stop i =
    if i > 0 && (s.[i - 1] = ' ' || s.[i - 1] = '\t' || s.[i - 1] = '\r')
    then stop (i - 1)
    else i
  in
  let a = start 0 and b = stop len in
  if b <= a then "" else String.sub s a (b - a)

let parse_request _raw = ()

let write_all fd s =
  let bytes = Bytes.of_string s in
  let rec go offset =
    if offset < Bytes.length bytes then
      let n = Host.write fd bytes offset (Bytes.length bytes - offset) in
      go (offset + n)
  in
  go 0

let listen ?(host = "127.0.0.1") ~port () = Host.listen host port

let port_of_socket fd = Host.port_of_socket fd

let pairs_text pairs =
  String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) pairs)

let accept_one_async ?password ~(handler : handler) fd =
  match Host.pop_accept () with
  | None ->
      Host.add_log (Printf.sprintf "accept fd%d -> none" fd);
      false
  | Some entry ->
      let request =
        {
          method_ = entry.Host.a_method;
          path = entry.Host.a_path;
          query = entry.Host.a_query;
          headers = entry.Host.a_headers;
          body = entry.Host.a_body;
        }
      in
      let response = handler request entry.Host.a_route entry.Host.a_params in
      let response_text =
        match response with
        | None -> "none"
        | Some r ->
            Printf.sprintf "%d headers=[%s] body=%d:%s" r.status
              (pairs_text r.headers) (String.length r.body) (Host.esc r.body)
      in
      Host.add_log
        (Printf.sprintf
           "accept fd%d -> %s %s headers=[%s] route=%s params=[%s] password=%s resp=%s" fd
           request.method_ request.path (pairs_text request.headers) entry.Host.a_route
           (pairs_text entry.Host.a_params)
           (match password with Some p -> Host.esc p | None -> "none")
           response_text);
      true
