(* Face: Http_server surface used by server_gap. *)
type request = { method_ : string; path : string; query : (string * string) list; headers : (string * string) list; body : string }
type response = { status : int; headers : (string * string) list; body : string }
type handler = request -> Protocol.route -> (string * string) list -> response option
let header (request : request) name = List.assoc_opt (String.lowercase_ascii name) request.headers
let query_param (request : request) name = List.assoc_opt name request.query
let percent_decode s =
  let buf = Buffer.create (String.length s) in
  let hex c = match c with '0'..'9' -> Char.code c - Char.code '0' | 'a'..'f' -> Char.code c - Char.code 'a' + 10 | 'A'..'F' -> Char.code c - Char.code 'A' + 10 | _ -> -1 in
  let rec go i = if i < String.length s then
    if s.[i] = '%' && i + 2 < String.length s then begin let hi = hex s.[i+1] and lo = hex s.[i+2] in
      if hi >= 0 && lo >= 0 then begin Buffer.add_char buf (Char.chr ((hi*16)+lo)); go (i+3) end
      else begin Buffer.add_char buf s.[i]; go (i+1) end end
    else if s.[i] = '+' then begin Buffer.add_char buf ' '; go (i+1) end
    else begin Buffer.add_char buf s.[i]; go (i+1) end in
  go 0; Buffer.contents buf
let trim s =
  let len = String.length s in
  let rec start i = if i < len && (s.[i] = ' ' || s.[i] = '\t') then start (i+1) else i in
  let rec stop i = if i > 0 && (s.[i-1] = ' ' || s.[i-1] = '\t' || s.[i-1] = '\r') then stop (i-1) else i in
  let a = start 0 and b = stop len in if b <= a then "" else String.sub s a (b-a)
let js_number_of_string raw =
  let text = String.trim raw in
  if text = "" then Some 0.0
  else if text = "Infinity" || text = "+Infinity" then Some infinity
  else if text = "-Infinity" then Some neg_infinity
  else
    let lower = String.lowercase_ascii text in
    let radix prefix base digits =
      if String.length lower > 2 && String.sub lower 0 2 = prefix && String.for_all (fun c -> String.contains digits c) (String.sub lower 2 (String.length lower - 2)) then
        Some (String.fold_left (fun acc c -> let digit = match c with '0'..'9' -> Char.code c - Char.code '0' | 'a'..'f' -> Char.code c - Char.code 'a' + 10 | _ -> 0 in (acc *. float_of_int base) +. float_of_int digit) 0.0 (String.sub lower 2 (String.length lower - 2)))
      else if String.length lower > 2 && String.sub lower 0 2 = prefix then None else None in
    match radix "0x" 16 "0123456789abcdef" with Some _ as v -> v | None ->
    match radix "0b" 2 "01" with Some _ as v -> v | None ->
    match radix "0o" 8 "01234567" with Some _ as v -> v | None ->
    if String.contains text '_' || String.contains text 'x' || String.contains text 'X' then None
    else match float_of_string_opt text with Some v when v = v -> Some v | _ -> None
let json_response ?(status = 200) value = { status; headers = [ ("content-type", "application/json") ]; body = Json.to_string value }
let error_response tag message =
  let status = Option.value (Protocol.error_status tag) ~default:500 in
  json_response ~status (Json.Object [ ("_tag", Json.String tag); ("message", Json.String message) ])
let unauthorized request =
  let challenge = match header request "sec-fetch-mode" with None | Some "navigate" -> true | Some _ -> false in
  let base = error_response "UnauthorizedError" "Authentication required" in
  if challenge then { base with headers = ("www-authenticate", "Basic realm=\"Secure Area\"") :: base.headers } else base
let b64_decode s =
  let val_of c = match c with 'A'..'Z' -> Char.code c - Char.code 'A' | 'a'..'z' -> Char.code c - Char.code 'a' + 26 | '0'..'9' -> Char.code c - Char.code '0' + 52 | '+' -> 62 | '/' -> 63 | '=' -> 0 | _ -> -1 in
  let buf = Buffer.create (String.length s) in
  let rec go i = if i + 3 < String.length s then begin
    let a = val_of s.[i] and b = val_of s.[i+1] and c = val_of s.[i+2] and d = val_of s.[i+3] in
    if a >= 0 && b >= 0 && c >= 0 && d >= 0 then begin
      Buffer.add_char buf (Char.chr (((a lsl 2) lor (b lsr 4)) land 0xff));
      if s.[i+2] <> '=' then Buffer.add_char buf (Char.chr ((((b land 15) lsl 4) lor (c lsr 2)) land 0xff));
      if s.[i+3] <> '=' then Buffer.add_char buf (Char.chr ((((c land 3) lsl 6) lor d) land 0xff)) end;
    go (i+4) end in
  go 0; Buffer.contents buf
let credential_of_request request =
  let from_token token =
    let decoded = b64_decode token in
    match String.index_opt decoded ':' with
    | Some i -> (String.sub decoded 0 i, String.sub decoded (i+1) (String.length decoded - i - 1))
    | None -> ("", decoded) in
  match header request "authorization" with
  | Some auth when String.length auth > 6 && String.lowercase_ascii (String.sub auth 0 6) = "basic " -> from_token (String.sub auth 6 (String.length auth - 6))
  | _ -> (match query_param request "auth_token" with Some token -> from_token token | None -> ("", ""))
let authorized ?password request =
  match password with
  | None | Some "" -> true
  | Some expected ->
      let username, password = credential_of_request request in
      Server_auth.authorized ~username ~password { Server_auth.password = Some expected; username = "opencode" }
let reason = function
  | 200 -> "OK" | 201 -> "Created" | 204 -> "No Content" | 301 -> "Moved Permanently" | 302 -> "Found"
  | 304 -> "Not Modified" | 400 -> "Bad Request" | 401 -> "Unauthorized" | 403 -> "Forbidden" | 404 -> "Not Found"
  | 405 -> "Method Not Allowed" | 409 -> "Conflict" | 410 -> "Gone" | 416 -> "Range Not Satisfiable"
  | 422 -> "Unprocessable Entity" | 429 -> "Too Many Requests" | 500 -> "Internal Server Error"
  | 501 -> "Not Implemented" | 502 -> "Bad Gateway" | 503 -> "Service Unavailable" | _ -> "Status"
let http_date_now () =
  let t = Unix.gmtime (Unix.gettimeofday ()) in
  let days = [| "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" |] in
  let months = [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |] in
  Printf.sprintf "%s, %02d %s %04d %02d:%02d:%02d GMT" days.(t.Unix.tm_wday) t.Unix.tm_mday months.(t.Unix.tm_mon) (t.Unix.tm_year + 1900) t.Unix.tm_hour t.Unix.tm_min t.Unix.tm_sec
let render_response ?(keep_alive = false) response =
  let buf = Buffer.create 256 in
  Printf.bprintf buf "HTTP/1.1 %d %s\r\n" response.status (reason response.status);
  List.iter (fun (name, value) -> if name <> "x-http-version" && name <> "x-original-method" then Printf.bprintf buf "%s: %s\r\n" name value) response.headers;
  if not (List.mem_assoc "date" response.headers) then Printf.bprintf buf "date: %s\r\n" (http_date_now ());
  if not (List.mem_assoc "content-length" response.headers) then Printf.bprintf buf "content-length: %d\r\n" (String.length response.body);
  Buffer.add_string buf (if keep_alive then "connection: keep-alive\r\n\r\n" else "connection: close\r\n\r\n");
  Buffer.add_string buf response.body; Buffer.contents buf
let write_all fd s =
  let bytes = Bytes.of_string s in
  let rec go offset = if offset < Bytes.length bytes then let n = Unix.write fd bytes offset (Bytes.length bytes - offset) in go (offset + n) in
  go 0
let upgrade_hook : (request -> Unix.file_descr -> bool) ref = ref (fun _ _ -> false)

let cors_origins : string list ref = ref []
let cors_origin_allowed origin =
  let starts prefix = String.length origin >= String.length prefix && String.sub origin 0 (String.length prefix) = prefix in
  starts "http://localhost:" || starts "http://127.0.0.1:"
  || starts "oc://renderer"
  || origin = "tauri://localhost" || origin = "http://tauri.localhost"
  || origin = "https://tauri.localhost"
  || List.mem origin !cors_origins
  || (starts "https://" &&
      let host = String.sub origin 8 (String.length origin - 8) in
      host = "opencode.ai"
      || (String.length host > 12 && String.sub host (String.length host - 12) 12 = ".opencode.ai"))
