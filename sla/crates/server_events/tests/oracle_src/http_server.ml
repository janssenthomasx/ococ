(* Http_server stub: request/response types, query_param
   and percent_decode copied from lib/http_server.ml; the
   rest is scripted + logged host face (read/parse/render/
   write/handle/auth/keep-alive/site/date/listen/stash). *)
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

exception Header_too_large

let query_param (request : request) name = List.assoc_opt name request.query

let percent_decode s =
  let buf = Buffer.create (String.length s) in
  let hex c =
    match c with
    | '0' .. '9' -> Char.code c - Char.code '0'
    | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
    | _ -> -1
  in
  let rec go i =
    if i < String.length s then
      if s.[i] = '%' && i + 2 < String.length s then begin
        let hi = hex s.[i + 1] and lo = hex s.[i + 2] in
        if hi >= 0 && lo >= 0 then begin
          Buffer.add_char buf (Char.chr ((hi * 16) + lo));
          go (i + 3)
        end
        else begin
          Buffer.add_char buf s.[i];
          go (i + 1)
        end
      end
      else if s.[i] = '+' then begin
        Buffer.add_char buf ' ';
        go (i + 1)
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents buf

(* read_request outcomes: raw text, or raise Header_too_large
   / End_of_file / Failure. *)
type read_outcome =
  | Raw of string
  | Raise_header_too_large
  | Raise_eof
  | Raise_other of string

let read_queue : read_outcome list ref = ref []
let script_reads values = read_queue := !read_queue @ values

let read_request fd =
  ignore fd;
  let outcome =
    match !read_queue with
    | value :: rest ->
        read_queue := rest;
        value
    | [] -> Raise_eof
  in
  Host_log.add
    (Printf.sprintf "http.read_request -> %s"
       (match outcome with
        | Raw raw -> "raw:" ^ Host_log.esc raw
        | Raise_header_too_large -> "header_too_large"
        | Raise_eof -> "eof"
        | Raise_other msg -> "other:" ^ msg));
  match outcome with
  | Raw raw -> raw
  | Raise_header_too_large -> raise Header_too_large
  | Raise_eof -> raise End_of_file
  | Raise_other msg -> failwith msg

let parse_queue : (request, string) result list ref = ref []
let script_parses values = parse_queue := !parse_queue @ values

let parse_request raw =
  let result =
    match !parse_queue with
    | value :: rest ->
        parse_queue := rest;
        value
    | [] -> Error "unscripted"
  in
  Host_log.add
    (Printf.sprintf "http.parse_request %s -> %s" (Host_log.esc raw)
       (match result with
        | Ok request ->
            Printf.sprintf "ok %s %s" request.method_ request.path
        | Error msg -> "error:" ^ msg));
  result

let write_all fd text =
  ignore fd;
  Host_log.add
    (Printf.sprintf "http.write_all %s" (Host_log.esc text))

let render_queue : string list ref = ref []
let script_renders values = render_queue := !render_queue @ values

let render_response ?(keep_alive = false) response =
  let result =
    match !render_queue with
    | value :: rest ->
        render_queue := rest;
        value
    | [] -> ""
  in
  Host_log.add
    (Printf.sprintf "http.render_response status=%d keep_alive=%b body=%s -> %s"
       response.status keep_alive (Host_log.esc response.body)
       (Host_log.esc result));
  result

let keep_alive_queue : bool list ref = ref []
let script_keep_alive values = keep_alive_queue := !keep_alive_queue @ values

let keep_alive_of_request request =
  let result =
    match !keep_alive_queue with
    | value :: rest ->
        keep_alive_queue := rest;
        value
    | [] -> false
  in
  Host_log.add
    (Printf.sprintf "http.keep_alive %s %s -> %b" request.method_
       request.path result);
  result

let authorized_queue : bool list ref = ref []
let script_authorized values =
  authorized_queue := !authorized_queue @ values

let authorized ?password request =
  let result =
    match !authorized_queue with
    | value :: rest ->
        authorized_queue := rest;
        value
    | [] -> false
  in
  Host_log.add
    (Printf.sprintf "http.authorized pw=%s %s %s -> %b"
       (match password with None -> "-" | Some _ -> "set")
       request.method_ request.path result);
  result

let site_queue : bool list ref = ref []
let script_site values = site_queue := !site_queue @ values

let request_site_rejected request =
  let result =
    match !site_queue with
    | value :: rest ->
        site_queue := rest;
        value
    | [] -> false
  in
  Host_log.add
    (Printf.sprintf "http.site_rejected %s %s -> %b" request.method_
       request.path result);
  result

(* handle outcomes: invoke the handler with a scripted
   route/params (None answer -> scripted fallback response),
   or answer directly without the handler. *)
type handle_outcome =
  | Call_handler of Protocol.route * (string * string) list * response
  | Direct of response

let handle_queue : handle_outcome list ref = ref []
let script_handles values = handle_queue := !handle_queue @ values

let handle ?password ~(handler : handler) request =
  let outcome =
    match !handle_queue with
    | value :: rest ->
        handle_queue := rest;
        value
    | [] -> Direct { status = 500; headers = []; body = "unscripted" }
  in
  Host_log.add
    (Printf.sprintf "http.handle pw=%s %s %s -> %s"
       (match password with None -> "-" | Some _ -> "set")
       request.method_ request.path
       (match outcome with
        | Call_handler (route, _, _) -> "handler:" ^ route.operation
        | Direct response -> "direct:" ^ string_of_int response.status));
  match outcome with
  | Direct response -> response
  | Call_handler (route, params, fallback) -> (
      match handler request route params with
      | Some response -> response
      | None -> fallback)

let date_queue : string list ref = ref []
let script_dates values = date_queue := !date_queue @ values

let http_date_now () =
  let result =
    match !date_queue with
    | value :: rest ->
        date_queue := rest;
        value
    | [] -> "Thu, 01 Jan 1970 00:00:00 GMT"
  in
  Host_log.add (Printf.sprintf "http.date_now -> %s" result);
  result

let stash_leftover fd value =
  ignore fd;
  Host_log.add
    (Printf.sprintf "http.stash_leftover %s" (Host_log.esc value))

let listen_queue : Unix.file_descr list ref = ref []
let script_listens values = listen_queue := !listen_queue @ values

let listen ?host ~port () =
  let result =
    match !listen_queue with
    | value :: rest ->
        listen_queue := rest;
        value
    | [] -> Unix.stdin
  in
  Host_log.add
    (Printf.sprintf "http.listen host=%s port=%d"
       (match host with None -> "-" | Some host -> host)
       port);
  result
