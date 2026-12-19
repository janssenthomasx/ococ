(* HTTP server skeleton, 1:1 semantic replica of opencode server.
   Routing uses Protocol.routes (packages/protocol groups). Error bodies
   use the original TaggedError envelope {_tag, message} from
   packages/protocol/src/errors.ts. Authorization mirrors
   packages/server/src/middleware/authorization.ts and auth.ts:
   Basic credentials with username "opencode", or the auth_token query
   parameter carrying the same base64 credential. The event endpoint
   mirrors packages/server/src/handlers/event.ts and event-feed.ts:
   SSE frames are "data: <json>\n\n", the first frame is
   server.connected with data.stream, heartbeat is ": heartbeat\n\n"
   every 15 seconds in the original long-lived stream. *)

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

let parse_query qs =
  if qs = "" then []
  else
    String.split_on_char '&' qs
    |> List.filter (fun part -> part <> "")
    |> List.map (fun part ->
           match String.index_opt part '=' with
           | Some i ->
               ( percent_decode (String.sub part 0 i),
                 percent_decode
                   (String.sub part (i + 1) (String.length part - i - 1)) )
           | None -> (percent_decode part, ""))

let split_target target =
  (* WHATWG URL: a fragment in the request target is dropped
     before routing (/api/info#frag routes as /api/info). *)
  let target =
    match String.index_opt target '#' with
    | Some i -> String.sub target 0 i
    | None -> target
  in
  match String.index_opt target '?' with
  | Some i ->
      ( String.sub target 0 i,
        parse_query (String.sub target (i + 1) (String.length target - i - 1))
      )
  | None -> (target, [])

let percent_decode_path s =
  (* URL pathname decoding: %XX only, '+' stays literal. Encoded
     separators (%2F/%5C) and delimiters (%3F/%23) stay encoded so
     segment boundaries survive (new URL().pathname keeps them;
     fs/read decodes verbatim). The first segment is matched raw
     against the api/auth prefixes by the original router, so a
     percent-encoded spelling (/%61pi/info) is not an API path
     and falls through to the web shell. *)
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
      if s.[i] = '%' && i + 2 < String.length s then
        let hi = hex s.[i + 1] and lo = hex s.[i + 2] in
        if hi >= 0 && lo >= 0 && (hi * 16) + lo <> 0x2f
           && (hi * 16) + lo <> 0x5c && (hi * 16) + lo <> 0x3f
           && (hi * 16) + lo <> 0x23 then begin
          Buffer.add_char buf (Char.chr ((hi * 16) + lo));
          go (i + 3)
        end
        else if hi >= 0 && lo >= 0 then begin
          Buffer.add_substring buf s i 3;
          go (i + 3)
        end
        else begin
          Buffer.add_char buf s.[i];
          go (i + 1)
        end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
  in
  go 0;
  let decoded = Buffer.contents buf in
  if
    String.length s > 1 && s.[0] = '/' && s.[1] <> '/'
    && (let first_raw =
          match String.index_from_opt s 1 '/' with
          | Some i -> String.sub s 1 (i - 1)
          | None -> String.sub s 1 (String.length s - 1)
        in
        let first_decoded =
          match String.index_from_opt decoded 1 '/' with
          | Some i -> String.sub decoded 1 (i - 1)
          | None -> String.sub decoded 1 (String.length decoded - 1)
        in
        (first_decoded = "api" || first_decoded = "auth")
        && first_raw <> first_decoded)
  then s
  else decoded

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

(* Node llhttp request parsing: version must be HTTP/1.0 or 1.1,
   HTTP/1.1 requires Host, header lines need a colon and a token
   name, duplicate Content-Length must agree, duplicate headers
   merge with ", " (cookie with "; "), chunked bodies dechunk,
   Content-Length bodies truncate exactly. The version rides in
   a pseudo header for keep-alive decisions. *)
let decode_chunked body =
  let n = String.length body in
  let buf = Buffer.create 256 in
  let rec line_end i =
    if i >= n then None
    else if body.[i] = '\n' then Some i
    else line_end (i + 1)
  in
  let rec go pos =
    match line_end pos with
    | None -> Error "incomplete chunked body"
    | Some eol ->
        let line = trim (String.sub body pos (eol - pos)) in
        let size_text =
          match String.index_opt line ';' with
          | Some i -> trim (String.sub line 0 i)
          | None -> line
        in
        (match int_of_string_opt ("0x" ^ size_text) with
         | None -> Error "invalid chunk size"
         | Some 0 -> Ok (Buffer.contents buf)
         | Some size ->
             let start = eol + 1 in
             if start + size > n then Error "incomplete chunked body"
             else begin
               Buffer.add_substring buf body start size;
               let after = start + size in
               let after =
                 if after + 1 < n && body.[after] = '\r'
                    && body.[after + 1] = '\n'
                 then after + 2
                 else if after < n && body.[after] = '\n' then after + 1
                 else after
               in
               go after
             end)
  in
  go 0

let parse_request raw =
  let header_end =
    let n = String.length raw in
    let rec find i =
      if i >= n then None
      else if
        raw.[i] = '\r' && i + 3 < n && raw.[i + 1] = '\n'
        && raw.[i + 2] = '\r' && raw.[i + 3] = '\n'
      then Some (i, i + 4)
      else if raw.[i] = '\n' && i + 1 < n && raw.[i + 1] = '\n' then
        Some (i, i + 2)
      else find (i + 1)
    in
    find 0
  in
  match header_end with
  | None -> Error "incomplete request headers"
  | Some (head_len, body_start) -> (
      let head = String.sub raw 0 head_len in
      let raw_body =
        String.sub raw body_start (String.length raw - body_start)
      in
      let lines =
        String.split_on_char '\n' head
        |> List.map (fun line ->
               if
                 String.length line > 0
                 && line.[String.length line - 1] = '\r'
               then String.sub line 0 (String.length line - 1)
               else line)
      in
      match lines with
      | [] -> Error "empty request"
      | request_line :: header_lines -> (
          match String.split_on_char ' ' (trim request_line) with
          | [ method_; target; version ]
            when version = "HTTP/1.1" || version = "HTTP/1.0" -> (
              let token_char c =
                match c with
                | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
                | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-'
                | '.' | '^' | '_' | '`' | '|' | '~' -> true
                | _ -> false
              in
              let rec parse_headers acc = function
                | [] -> Ok (List.rev acc)
                | "" :: rest -> parse_headers acc rest
                | line :: rest -> (
                    match String.index_opt line ':' with
                    | None -> Error "malformed header line"
                    | Some i ->
                        let name =
                          String.lowercase_ascii
                            (trim (String.sub line 0 i))
                        in
                        if
                          name = ""
                          || not (String.for_all token_char name)
                        then Error "malformed header name"
                        else
                          let value =
                            trim
                              (String.sub line (i + 1)
                                 (String.length line - i - 1))
                          in
                          parse_headers ((name, value) :: acc) rest)
              in
              match parse_headers [] header_lines with
              | Error _ as error -> error
              | Ok parsed ->
                  let lengths =
                    List.filter_map
                      (fun (name, value) ->
                        if name = "content-length" then Some value
                        else None)
                      parsed
                  in
                  let length_ok =
                    match lengths with
                    | [] -> true
                    | first :: rest ->
                        List.for_all (fun value -> value = first) rest
                        && (match int_of_string_opt (trim first) with
                            | Some n -> n >= 0
                            | None -> false)
                  in
                  if not length_ok then
                    Error "invalid content-length"
                  else if
                    version = "HTTP/1.1"
                    && not (List.mem_assoc "host" parsed)
                  then Error "missing host header"
                  else
                    let headers =
                      List.fold_left
                        (fun acc (name, value) ->
                          match List.assoc_opt name acc with
                          | None -> acc @ [ (name, value) ]
                          | Some existing ->
                              let separator =
                                if name = "cookie" then "; " else ", "
                              in
                              List.map
                                (fun (n, v) ->
                                  if n = name then
                                    (n, existing ^ separator ^ value)
                                  else (n, v))
                                acc)
                        [] parsed
                    in
                    let chunked =
                      match List.assoc_opt "transfer-encoding" headers with
                      | Some value ->
                          String.lowercase_ascii value = "chunked"
                          || String.lowercase_ascii
                               (trim
                                  (match
                                     String.rindex_opt value ','
                                   with
                                   | Some i ->
                                       String.sub value (i + 1)
                                         (String.length value - i - 1)
                                   | None -> value))
                             = "chunked"
                      | None -> false
                    in
                    let body_result =
                      if chunked then decode_chunked raw_body
                      else
                        match lengths with
                        | first :: _ ->
                            let n =
                              Option.value
                                (int_of_string_opt (trim first))
                                ~default:0
                            in
                            if String.length raw_body < n then
                              Error
                                "The upload ended before its body was \
                                 complete"
                            else Ok (String.sub raw_body 0 n)
                        | [] -> Ok raw_body
                    in
                    (match body_result with
                     | Error _ as error -> error
                     | Ok body ->
                         let raw_path, query = split_target target in
                         let path = percent_decode_path raw_path in
                         Ok
                           {
                             method_;
                             path;
                             query;
                             headers =
                               (* The web fallback classifies on the
                                  raw target (web-ui.ts reads
                                  request.url / URL pathname, where
                                  percent encoding survives); routing
                                  keeps the decoded path. The pseudo
                                  header is ours: a client-supplied
                                  one is dropped. *)
                               ("x-http-version", version)
                               :: ("x-raw-path", raw_path)
                               :: List.filter
                                    (fun (name, _) -> name <> "x-raw-path")
                                    headers;
                             body;
                           }))
          | [ _; _; _ ] -> Error "unsupported HTTP version"
          | _ -> Error "malformed request line"))

(* JS Number(string) lexing (Effect NumberFromString): trims,
   empty is 0, 0x/0b/0o literals, decimal exponent; underscores
   and bare words are NaN. *)
let js_number_of_string raw =
  let text = String.trim raw in
  if text = "" then Some 0.0
  else if text = "Infinity" || text = "+Infinity" then Some infinity
  else if text = "-Infinity" then Some neg_infinity
  else
    let lower = String.lowercase_ascii text in
    let radix prefix base digits =
      if
        String.length lower > 2
        && String.sub lower 0 2 = prefix
        && String.for_all
             (fun c -> String.contains digits c)
             (String.sub lower 2 (String.length lower - 2))
      then
        let digits_text =
          String.sub lower 2 (String.length lower - 2)
        in
        Some
          (String.fold_left
             (fun acc c ->
               let digit =
                 match c with
                 | '0' .. '9' -> Char.code c - Char.code '0'
                 | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
                 | _ -> 0
               in
               (acc *. float_of_int base) +. float_of_int digit)
             0.0 digits_text)
      else if String.length lower > 2 && String.sub lower 0 2 = prefix
      then None
      else (ignore base; None)
    in
    match radix "0x" 16 "0123456789abcdef" with
    | Some _ as value -> value
    | None -> (
        match radix "0b" 2 "01" with
        | Some _ as value -> value
        | None -> (
            match radix "0o" 8 "01234567" with
            | Some _ as value -> value
            | None ->
                if
                  String.contains text '_'
                  || String.contains text 'x'
                  || String.contains text 'X'
                then None
                else
                  match float_of_string_opt text with
                  | Some value when value = value -> Some value
                  | _ -> None))

let json_response ?(status = 200) value =
  {
    status;
    headers = [ ("content-type", "application/json") ];
    body = Json.to_string value;
  }

let error_response tag message =
  let status = Option.value (Protocol.error_status tag) ~default:500 in
  json_response ~status
    (Json.Object [ ("_tag", Json.String tag); ("message", Json.String message) ])

(* middleware/defect-response.ts + schema-error.ts: an unhandled
   handler defect answers 500 UnknownError {message, ref} where ref
   is err_<first 8 of a uuid>; the stack trace goes to the server
   log annotated with ref and route, never to the client. A storage
   failure (core/database/storage-failure.ts) is the one reason a
   person can act on, so its message replaces the generic one. *)
let defect_ref () =
  let bytes = Bytes.create 4 in
  (try
     let fd = Unix.openfile "/dev/urandom" [ Unix.O_CLOEXEC; Unix.O_RDONLY ] 0 in
     let rec fill offset =
       if offset < 4 then
         let n = Unix.read fd bytes offset (4 - offset) in
         if n > 0 then fill (offset + n)
     in
     fill 0;
     Unix.close fd
   with _ ->
     let seed =
       int_of_float (Unix.gettimeofday () *. 1_000_000.) lxor Unix.getpid ()
     in
     for i = 0 to 3 do
       Bytes.set bytes i (Char.chr ((seed lsr (i * 8)) land 0xff))
     done);
  let buf = Buffer.create 12 in
  Buffer.add_string buf "err_";
  Bytes.iter
    (fun c -> Printf.bprintf buf "%02x" (Char.code c))
    bytes;
  Buffer.contents buf

(* StorageFailure.messages keyed by SQLite primary result code; the
   replica's sqlite failures surface as text, so match the engine
   wording and any embedded result code. *)
let storage_failure_message text =
  let lower = String.lowercase_ascii text in
  let contains needle =
    let n = String.length needle and m = String.length lower in
    let rec go i =
      i + n <= m && (String.sub lower i n = needle || go (i + 1))
    in
    n = 0 || go 0
  in
  if contains "database is locked" || contains "database table is locked"
     || contains "sqlite_busy" || contains "sqlite_locked"
  then Some "Storage is in use by another process"
  else if contains "readonly" || contains "read-only"
          || contains "sqlite_readonly"
  then Some "Storage is read-only"
  else if contains "disk i/o" || contains "sqlite_ioerr" then
    Some "Storage couldn't be read or written"
  else if contains "malformed" || contains "not a database"
          || contains "sqlite_corrupt" || contains "sqlite_notadb"
  then Some "Storage is damaged"
  else if contains "database or disk is full" || contains "sqlite_full" then
    Some "Storage is full"
  else if contains "unable to open database" || contains "sqlite_cantopen"
  then Some "Storage couldn't be opened"
  else None

(* Log sink for defect stack traces; serve wiring may redirect it.
   Default mirrors Effect.logError("request failed", cause) with
   ref/route annotations: one line per defect on stderr. *)
let defect_log : (string -> unit) ref =
  ref (fun line -> output_string stderr (line ^ "\n"); flush stderr)

let defect_response request exn =
  let ref_ = defect_ref () in
  let stack = Printexc.get_backtrace () in
  let cause = Printexc.to_string exn in
  !defect_log
    (Printf.sprintf "request failed ref=%s route=%s %s cause=%s%s" ref_
       request.method_ request.path cause
       (if stack = "" then "" else "\n" ^ stack));
  let message =
    Option.value (storage_failure_message cause)
      ~default:"Server failed to handle the request. Check server logs for details."
  in
  json_response ~status:500
    (Json.Object
       [
         ("_tag", Json.String "UnknownError");
         ("message", Json.String message);
         ("ref", Json.String ref_);
       ])

(* schema-error.ts response-encoding failure shape. *)
let encode_failure_response ~kind ~endpoint ~route ~reason =
  let ref_ = defect_ref () in
  let reason =
    if String.length reason <= 1024 then reason
    else
      String.sub reason 0 1024
      ^ Printf.sprintf "... (%d more chars)" (String.length reason - 1024)
  in
  !defect_log
    (Printf.sprintf
       "failed to encode response ref=%s kind=%s endpoint=%s route=%s reason=%s"
       ref_ kind endpoint route reason);
  json_response ~status:500
    (Json.Object
       [
         ("_tag", Json.String "UnknownError");
         ( "message",
           Json.String
             "Server failed to encode its response. Check server logs for details." );
         ("ref", Json.String ref_);
       ])

let base64_decode s =
  let table =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let value c =
    match String.index_opt table c with Some i -> i | None -> -1
  in
  let clean =
    String.to_seq s
    |> Seq.filter (fun c -> c <> '=' && c <> '\n' && c <> '\r' && c <> ' ')
    |> String.of_seq
  in
  let buf = Buffer.create (String.length clean * 3 / 4 + 3) in
  let rec go i acc bits =
    if i >= String.length clean then Some (Buffer.contents buf)
    else
      let v = value clean.[i] in
      if v < 0 then None
      else begin
        let acc = (acc lsl 6) lor v and bits = bits + 6 in
        if bits >= 8 then begin
          let bits = bits - 8 in
          Buffer.add_char buf (Char.chr ((acc lsr bits) land 0xff));
          go (i + 1) (acc land ((1 lsl bits) - 1)) bits
        end
        else go (i + 1) acc bits
      end
  in
  go 0 0 0

let server_port : int option ref = ref None
let set_server_port port = server_port := Some port

let credential_of_request request =
  let decode encoded =
    match base64_decode encoded with
    | Some decoded -> (
        match String.index_opt decoded ':' with
        | Some i ->
            ( String.sub decoded 0 i,
              String.sub decoded (i + 1) (String.length decoded - i - 1) )
        | None -> ("", ""))
    | None -> ("", "")
  in
  match query_param request "auth_token" with
  | Some token when token <> "" -> decode token
  | _ -> (
      match header request "authorization" with
      | Some value ->
          let len = String.length value in
          if
            len > 6
            && String.lowercase_ascii (String.sub value 0 5) = "basic"
            && (value.[5] = ' ' || value.[5] = '\t')
          then decode (trim (String.sub value 6 (len - 6)))
          else ("", "")
      | None -> ("", ""))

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

let cookie_authorized request expected =
  let port =
    match !server_port with
    | Some port -> Some port
    | None -> (
        match header request "host" with
        | Some host -> (
            match String.rindex_opt host ':' with
            | Some i ->
                int_of_string_opt
                  (String.sub host (i + 1) (String.length host - i - 1))
            | None -> None)
        | None -> None)
  in
  match (port, header request "cookie") with
  | Some port, Some cookie ->
      let name = "opencode_session_" ^ string_of_int port in
      String.split_on_char ';' cookie
      |> List.exists (fun part ->
             match String.index_opt (trim part) '=' with
             | Some i ->
                 let part = trim part in
                 String.sub part 0 i = name
                 && Server_auth.verify_session
                      (String.sub part (i + 1)
                         (String.length part - i - 1))
                      { Server_auth.password = Some expected;
                        username = "opencode" }
             | None -> false)
  | _ -> false

let authorized ?password request =
  match password with
  | None | Some "" -> true
  | Some expected ->
      let username, password = credential_of_request request in
      Server_auth.authorized ~username ~password
        { Server_auth.password = Some expected; username = "opencode" }
      || cookie_authorized request expected

let event_frame event = "data: " ^ Json.to_string event ^ "\n\n"

let heartbeat_frame = ": heartbeat\n\n"

let sse_headers =
  [
    ("content-type", "text/event-stream");
    ("cache-control", "no-cache, no-transform");
    ("x-accel-buffering", "no");
    ("x-content-type-options", "nosniff");
  ]

let stream_counter = ref 0

let event_response request =
  incr stream_counter;
  let stream = Printf.sprintf "stream_%d" !stream_counter in
  let _types = query_param request "types" in
  let event =
    Json.Object
      [
        ("id", Json.String (Printf.sprintf "evt_%d" !stream_counter));
        ("type", Json.String "server.connected");
        ("data", Json.Object [ ("stream", Json.String stream) ]);
      ]
  in
  { status = 200; headers = sse_headers; body = event_frame event }

let allowed_methods path =
  Protocol.routes
  |> List.filter_map (fun route ->
         match Protocol.match_template route.Protocol.path path with
         | Some _ -> Some route.Protocol.method_
         | None -> None)
  |> List.sort_uniq String.compare


(* GET /openapi.json: the HttpApi OpenAPI document (info verbatim
   from the original; paths from Protocol.routes with operationId
   and group tag, path params as {name}). *)
let rec openapi_response () =
  match Openapi.document_text () with
  | Some text ->
      {
        status = 200;
        headers = [ ("content-type", "application/json") ];
        body = text;
      }
  | None -> openapi_generated_response ()

and openapi_generated_response () =
  let convert_path path =
    String.split_on_char '/' path
    |> List.map (fun segment ->
           if String.length segment > 1 && segment.[0] = ':' then
             "{" ^ String.sub segment 1 (String.length segment - 1) ^ "}"
           else segment)
    |> String.concat "/"
  in
  let paths =
    List.fold_left
      (fun acc (route : Protocol.route) ->
        let path = convert_path route.path in
        let operation =
          Json.Object
            [
              ("tags", Json.Array [ Json.String route.group ]);
              ("operationId", Json.String route.operation);
              ("parameters", Json.Array []);
            ]
        in
        let method_ = String.lowercase_ascii route.method_ in
        match List.assoc_opt path acc with
        | Some (Json.Object fields) ->
            (path, Json.Object (fields @ [ (method_, operation) ]))
            :: List.remove_assoc path acc
        | _ -> (path, Json.Object [ (method_, operation) ]) :: acc)
      [] Protocol.routes
    |> List.rev
  in
  json_response
    (Json.Object
       [
         ("openapi", Json.String "3.1.0");
         ( "info",
           Json.Object
             [
               ("title", Json.String "opencode HttpApi");
               ("version", Json.String "0.0.1");
               ( "description",
                 Json.String
                   "Experimental HttpApi surface for selected instance routes." );
             ] );
         ("paths", Json.Object paths);
       ])

(* cli services/web-ui.ts serveUI: the shell and static assets
   are served before API authentication (a signed-out browser
   gets the sign-in screen); /api, /api/*, /auth/* and
   /openapi.json go to the API. Missing static assets 404
   no-store; other paths fall back to index.html with ETag
   revalidation, CSP and nosniff. The complete web bundle is
   embedded in the binary (lib/web_bundle.ml, generated from
   web/), so serve opens a working UI with no sibling files and
   no runtime download; OPENCODE_WEB_DIR disk assets
   (app-assets.ts) override it on demand. *)
(* Embedded web assets (cli app-assets.ts): raw files plus their
   brotli-compressed variants as embedded at build time. The
   default is the full bundle from web/; register_web_assets
   replaces it (tests, alternate bundles). *)
let web_assets : (string * string) list ref = ref Web_bundle.files
let web_brotli_assets : (string * string) list ref = ref []

let register_web_assets ~files ~brotli =
  web_assets := files;
  web_brotli_assets := brotli

(* app-assets.ts diskAssets: OPENCODE_WEB_DIR resolves assets on
   demand, so a running server picks up the first build, newly
   generated snippets, removed files and overwritten bytes
   without restarting. .br/.map never serve from disk, and the
   target must stay under the root. An explicitly configured disk
   bundle (OPENCODE_WEB_DIR / registered root) wins over the
   embedded bytes so a custom UI can be dropped in without
   rebuilding; a sibling web/ directory only fills gaps. *)
let web_disk_root : string option ref = ref None

let register_web_disk_root root =
  let root = String.trim root in
  web_disk_root := if root = "" then None else Some root

let load_web_bundle_from_env () =
  match Sys.getenv_opt "OPENCODE_WEB_DIR" with
  | Some root -> register_web_disk_root root
  | None -> ()

(* Default bundle locations beside the executable, mirroring
   the sqrequest sibling-program layout: a release tarball may
   ship web/ next to the binary (package/bin/web), one level up
   (package/web), or under share/opencode/web. OPENCODE_WEB_DIR
   and an explicitly registered root win. *)
let web_default_roots () =
  let dirs_of name =
    if name = "" then []
    else
      let exe =
        if Filename.is_relative name then
          Filename.concat (Sys.getcwd ()) name
        else name
      in
      let dir = Filename.dirname exe in
      [
        Filename.concat dir "web";
        Filename.concat (Filename.dirname dir) "web";
        Filename.concat (Filename.dirname dir) "share/opencode/web";
      ]
  in
  (* Sys.executable_name resolves symlinks; argv[0] keeps the
     directory the user actually launched from. *)
  dirs_of Sys.executable_name
  @ (if Array.length Sys.argv > 0 then dirs_of Sys.argv.(0) else [])

let web_explicit_roots () =
  match !web_disk_root with
  | Some root -> [ root ]
  | None -> (
      match Sys.getenv_opt "OPENCODE_WEB_DIR" with
      | Some root when String.trim root <> "" -> [ String.trim root ]
      | _ -> [])

let web_disk_roots () =
  web_explicit_roots ()
  @ List.filter
      (fun root ->
        try (Unix.stat root).Unix.st_kind = Unix.S_DIR with _ -> false)
      (web_default_roots ())

let web_disk_asset_in root key =
      let ends suffix =
        let n = String.length key and m = String.length suffix in
        n >= m && String.sub key (n - m) m = suffix
      in
      if key = "" || ends ".br" || ends ".map" then None
      else
        (* Resolve ./ and ../ segments lexically; refuse escape. *)
        let segments =
          List.fold_left
            (fun acc segment ->
              match (acc, segment) with
              | None, _ -> None
              | Some [], ".." -> None
              | Some (_ :: rest), ".." -> Some rest
              | Some acc, ("" | ".") -> Some acc
              | Some acc, segment -> Some (segment :: acc))
            (Some []) (String.split_on_char '/' key)
        in
        (match segments with
         | None | Some [] -> None
         | Some segments ->
             let target =
               List.fold_left Filename.concat root (List.rev segments)
             in
             (try
                if (Unix.stat target).Unix.st_kind <> Unix.S_REG then None
                else
                  let channel = open_in_bin target in
                  let length = in_channel_length channel in
                  let body = really_input_string channel length in
                  close_in channel;
                  Some body
              with _ -> None))

let web_disk_asset key =
  List.find_map (fun root -> web_disk_asset_in root key) (web_disk_roots ())

let web_explicit_disk_asset key =
  List.find_map (fun root -> web_disk_asset_in root key) (web_explicit_roots ())

(* A bundle is usable only when its index.html is present. The
   embedded bundle always carries one; the check still guards
   register_web_assets [] and disk-only configurations, where
   serving a shell whose assets 404 would white-screen. *)
let web_bundle_available () =
  List.mem_assoc "index.html" !web_assets
  || web_disk_asset "index.html" <> None

(* Generated favicon.ico (32x32): the original serves a bundled
   icon at /favicon.ico with immutable caching; our bundle only
   carries icons/icon.svg, so synthesize the ICO container (BMP
   DIB, BGRA bottom-up + AND mask) in code instead of embedding
   binary bytes in the generated web_bundle.ml. *)
let favicon_ico =
  let size = 32 in
  let pixel x y =
    (* dark rounded square with an amber ring, matching icon.svg *)
    let dx = x - 16 and dy = y - 16 in
    let dist2 = (dx * dx) + (dy * dy) in
    if dist2 <= 100 && dist2 >= 36 then (11, 158, 245, 255)
    else (26, 20, 17, 255)
  in
  let buf = Buffer.create 4286 in
  let u16 v =
    Buffer.add_char buf (Char.chr (v land 0xff));
    Buffer.add_char buf (Char.chr ((v lsr 8) land 0xff))
  in
  let u32 v =
    u16 (v land 0xffff);
    u16 ((v lsr 16) land 0xffff)
  in
  u16 0; u16 1; u16 1;
  Buffer.add_char buf (Char.chr size);
  Buffer.add_char buf (Char.chr size);
  Buffer.add_char buf '\x00'; Buffer.add_char buf '\x00';
  u16 1; u16 32;
  u32 (40 + (size * size * 4) + (size * 4));
  u32 22;
  u32 40; u32 size; u32 (size * 2); u16 1; u16 32;
  u32 0; u32 (size * size * 4); u32 0; u32 0; u32 0; u32 0;
  for y = size - 1 downto 0 do
    for x = 0 to size - 1 do
      let b, g, r, a = pixel x y in
      Buffer.add_char buf (Char.chr b);
      Buffer.add_char buf (Char.chr g);
      Buffer.add_char buf (Char.chr r);
      Buffer.add_char buf (Char.chr a)
    done
  done;
  for _ = 1 to size * 4 do Buffer.add_char buf '\x00' done;
  Buffer.contents buf

(* web-ui.ts handler: URL.parse of request.url against a
   localhost base decides web-vs-API and serveUI looks assets
   up by url.pathname. Reproduce that pathname from the raw
   target: double-slash targets go to the API outright;
   slash-backslash and double-backslash open an authority (the
   next segment is the host); absolute http(s) targets drop
   scheme and authority; backslashes separate segments; dot
   segments (single, double, and their %2e spellings) resolve
   while empty segments and trailing slashes survive; percent
   encoding is preserved, and characters the URL path
   percent-encode set covers are encoded. Routing itself still
   sees the decoded, unresolved path. *)
let web_pathname raw =
  let length = String.length raw in
  let starts_at index prefix =
    length >= index + String.length prefix
    && String.sub raw index (String.length prefix) = prefix
  in
  let is_separator c = c = '/' || c = '\\' in
  (* Drop an authority: leading separators, then up to the next
     separator. *)
  let drop_authority index =
    let rec skip_separators i =
      if i < length && is_separator raw.[i] then skip_separators (i + 1)
      else i
    in
    let rec skip_host i =
      if i < length && not (is_separator raw.[i]) then skip_host (i + 1)
      else i
    in
    let rest = skip_host (skip_separators index) in
    if rest >= length then "/" else String.sub raw rest (length - rest)
  in
  let lower = String.lowercase_ascii raw in
  let path =
    if
      length >= 2 && is_separator raw.[0] && is_separator raw.[1]
      && not (starts_at 0 "//")
    then drop_authority 0
    else if
      String.length lower >= 7 && String.sub lower 0 7 = "http://"
    then drop_authority 5
    else if
      String.length lower >= 8 && String.sub lower 0 8 = "https://"
    then drop_authority 6
    else raw
  in
  let path =
    String.map (fun c -> if c = '\\' then '/' else c) path
  in
  let path = if path = "" || path.[0] <> '/' then "/" ^ path else path in
  let encode_segment segment =
    let buf = Buffer.create (String.length segment) in
    String.iter
      (fun c ->
        let code = Char.code c in
        if
          code <= 0x20 || code >= 0x7f
          || String.contains "\"#<>?^`{}" c
        then Printf.bprintf buf "%%%02X" code
        else Buffer.add_char buf c)
      segment;
    Buffer.contents buf
  in
  let single_dot segment =
    let lower = String.lowercase_ascii segment in
    lower = "." || lower = "%2e"
  in
  let double_dot segment =
    let lower = String.lowercase_ascii segment in
    lower = ".." || lower = ".%2e" || lower = "%2e." || lower = "%2e%2e"
  in
  let segments =
    match String.split_on_char '/' path with
    | "" :: rest -> rest
    | segments -> segments
  in
  let rec resolve acc = function
    | [] -> List.rev acc
    | [ segment ] when double_dot segment -> (
        match acc with
        | _ :: tail -> List.rev ("" :: tail)
        | [] -> [ "" ])
    | [ segment ] when single_dot segment -> List.rev ("" :: acc)
    | segment :: rest when double_dot segment -> (
        match acc with
        | _ :: tail -> resolve tail rest
        | [] -> resolve [] rest)
    | segment :: rest when single_dot segment -> resolve acc rest
    | segment :: rest -> resolve (encode_segment segment :: acc) rest
  in
  "/" ^ String.concat "/" (resolve [] segments)

let web_ui_response request =
  let raw_path =
    match header request "x-raw-path" with
    | Some raw -> raw
    | None -> request.path
  in
  let normalized = web_pathname raw_path in
  let starts prefix =
    String.length normalized >= String.length prefix
    && String.sub normalized 0 (String.length prefix) = prefix
  in
  if
    (String.length raw_path >= 2 && String.sub raw_path 0 2 = "//")
    || normalized = "/api" || starts "/api/" || starts "/auth/"
    || normalized = "/openapi.json"
  then None
  else
    let key =
      String.sub normalized 1 (String.length normalized - 1)
    in
    if not (web_bundle_available ()) then
      (* No bundle: do not serve the shell snapshot, whose
         /_assets references would all 404 and white-screen.
         The API stays up; say so plainly (the original
         headless build answers an empty 404 here). *)
      if key <> "favicon.ico" && Server9.is_static_asset_path key then
        Some
          {
            status = 404;
            headers = [ ("cache-control", "no-store") ];
            body = "";
          }
      else if request.method_ <> "GET" && request.method_ <> "HEAD" then
        Some { status = 405; headers = []; body = "" }
      else
        Some
          {
            status = 404;
            headers =
              [
                ("content-type", "text/html");
                ("cache-control", "no-store");
                ("x-content-type-options", "nosniff");
              ];
            body =
              (if request.method_ = "HEAD" then ""
               else
                 "<!doctype html>\n<html lang=\"en\"><head><meta \
                  charset=\"utf-8\"><title>OpenCode</title></head>\
                  <body><h1>OpenCode server</h1><p>The web UI assets \
                  are not included in this build. The API is available \
                  under /api. To serve the web UI, place the web bundle \
                  in a web/ directory next to the executable or set \
                  OPENCODE_WEB_DIR to the bundle directory.</p>\
                  </body></html>\n");
          }
    else
    let shell =
      Option.value (Openapi.web_shell_text ())
        ~default:
          "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta \
           charset=\"utf-8\">\n<meta name=\"viewport\" \
           content=\"width=device-width, initial-scale=1\">\n<title>OpenCode</title>\n</head>\n<body>\n<div \
           id=\"root\"></div>\n<script>window.__OPENCODE_API__ \
           = \"/api\";</script>\n</body>\n</html>\n"
    in
    (* Bundle precedence: an explicitly configured disk bundle
       (OPENCODE_WEB_DIR / registered root with an index.html) is
       served whole — its missing assets 404 rather than mixing
       with embedded bytes. Otherwise the embedded bundle wins,
       and a sibling web/ directory fills any gaps. *)
    let explicit_index = web_explicit_disk_asset "index.html" in
    let index_html =
      match explicit_index with
      | Some _ as hit -> hit
      | None -> (
          match List.assoc_opt "index.html" !web_assets with
          | Some _ as hit -> hit
          | None -> (
              match web_disk_asset "index.html" with
              | Some _ as hit -> hit
              | None -> Some shell))
    in
    let files =
      ("index.html", Option.value index_html ~default:shell)
      :: List.remove_assoc "index.html" !web_assets
    in
    (* serveUI: a browser that takes brotli gets the embedded
       bytes as they are; the HTML stays decoded so CSP
       inspection can read the document directly. *)
    let encoded =
      if
        explicit_index = None && key <> "index.html"
        && Server9.accepts_brotli (header request "accept-encoding")
      then List.assoc_opt key !web_brotli_assets
      else None
    in
    let requested =
      if explicit_index <> None then web_explicit_disk_asset key
      else
        match encoded with
        | Some _ as hit -> hit
        | None -> (
            match List.assoc_opt key files with
            | Some _ as hit -> hit
            | None -> web_disk_asset key)
    in
    if key = "favicon.ico" && requested = None && explicit_index = None then
      if request.method_ <> "GET" && request.method_ <> "HEAD" then
        Some { status = 405; headers = []; body = "" }
      else
        Some
          {
            status = 200;
            headers =
              [
                ("content-type", "image/vnd.microsoft.icon");
                ( "cache-control",
                  "public, max-age=31536000, immutable" );
                ("vary", "accept-encoding, Origin");
              ];
            body = (if request.method_ = "HEAD" then "" else favicon_ico);
          }
    (* favicon.ico is not in the original static set: a bundle
       without one falls back to the shell (the synthesized icon
       above only stands in for our embedded bundle). *)
    else if
      key <> "favicon.ico" && Server9.is_static_asset_path key
      && requested = None
    then
      Some
        {
          status = 404;
          headers = [ ("cache-control", "no-store") ];
          body = "";
        }
    else
      let name, file =
        match requested with
        | Some file -> (key, file)
        | None -> ("index.html", List.assoc "index.html" files)
      in
      if request.method_ <> "GET" && request.method_ <> "HEAD" then
        Some { status = 405; headers = []; body = "" }
      else
        let html = name = "index.html" in
        let etag =
          Server9.web_etag
            ~digest_hex:(Provider_bedrock.sha256_hex file)
            ~brotli:(encoded <> None)
        in
        let csp =
          if html then
            match Server9.theme_preload_script file with
            | Some script ->
                Server9.web_csp
                  ~hash:
                    (Provider_bedrock.base64_encode
                       (Provider_bedrock.sha256_raw script))
                  ()
            | None -> Server9.web_csp ()
          else Server9.web_csp ()
        in
        let headers =
          [
            ("content-type", Server9.asset_content_type name);
            ("cache-control", "no-cache");
            ("etag", etag);
            ("content-security-policy", csp);
            ("x-content-type-options", "nosniff");
          ]
          @ (if (not html) && List.mem_assoc name !web_brotli_assets
             then [ ("vary", "accept-encoding") ]
             else [])
          @ (if encoded <> None then [ ("content-encoding", "br") ]
             else [])
        in
        if
          Server9.if_none_match_matches (header request "if-none-match")
            etag
        then Some { status = 304; headers; body = "" }
        else
          Some
            {
              status = 200;
              headers;
              body = (if request.method_ = "HEAD" then "" else file);
            }

(* server/src/cors.ts isAllowedCorsOrigin + Effect
   HttpMiddleware.cors (maxAge 86400): preflight answers 204
   before auth/routing, allowed origins echo back, every
   response varies on Origin. --cors extras register here. *)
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

let preflight_response request =
  {
    status = 204;
    headers =
      [ ( "vary",
          match header request "access-control-request-headers" with
          | Some _ -> "Origin, Access-Control-Request-Headers"
          | None -> "Origin" );
        ("access-control-allow-methods", "GET, HEAD, PUT, PATCH, POST, DELETE");
        ("access-control-max-age", "86400") ]
      @ (match header request "access-control-request-headers" with
         | Some headers -> [ ("access-control-allow-headers", headers) ]
         | None -> [ ("access-control-allow-headers", "") ])
      @ cors_headers request;
    body = "";
  }


(* Endpoints declaring a payload in protocol/groups/*.ts; payload
   decode (and its 415) only happens for these. *)
let payload_operations =
  [
    "artifacts.create";
    "artifacts.update";
    "automation.create";
    "automation.update";
    "blob.create";
    "blob.update";
    "config.update";
    "credential.create";
    "credential.update";
    "fs.unwatch";
    "fs.watch";
    "fs.write";
    "generate.decisions";
    "generate.image";
    "generate.speech";
    "generate.transcription";
    "generate.video.create";
    "integration.command.connect";
    "integration.connect.external";
    "integration.connect.key";
    "integration.oauth.connect";
    "integration.wellknown.add";
    "machine.add";
    "machine.update";
    "mcp.add";
    "mcp.app.call";
    "mcp.app.resource";
    "permission.saved.update";
    "persistentPty.create";
    "persistentPty.update";
    "plugin.check";
    "plugin.update";
    "pty.create";
    "pty.update";
    "push.device.register";
    "push.device.session.set";
    "push.device.update";
    "push.session.set";
    "push.settings.set";
    "rpc.call";
    "secret.set";
    "session.command";
    "session.compact";
    "session.create";
    "session.environment";
    "session.fork";
    "session.form.create";
    "session.form.reply";
    "session.generate";
    "session.import";
    "session.inbox.update";
    "session.move";
    "session.permission.create";
    "session.permission.reply";
    "session.prompt";
    "session.revert.stage";
    "session.shell";
    "session.skill";
    "session.switchAgent";
    "session.switchModel";
    "session.synthetic";
    "session.update";
    "session.view";
    "shell.create";
    "space.subscribe";
    "space.sync";
    "space.unsubscribe";
    "space.write";
    "voice.session";
    "websearch.query";
  ]

let route_has_payload operation =
  let bare =
    if
      String.length operation > 13
      && String.sub operation 0 13 = "experimental."
    then String.sub operation 13 (String.length operation - 13)
    else operation
  in
  List.mem bare payload_operations

(* request-site.ts: cross-site/same-site browser requests to /api
   are rejected (navigate, or a non-allowed Origin), except the
   artifact view surface. Runs before authorization. *)
let request_site_rejected request =
  match header request "sec-fetch-site" with
  | Some ("cross-site" | "same-site") ->
      let pathname = String.lowercase_ascii request.path in
      let starts prefix =
        String.length pathname >= String.length prefix
        && String.sub pathname 0 (String.length prefix) = prefix
      in
      if pathname <> "/api" && not (starts "/api/") then false
      else if
        let prefix = "/api/experimental/artifacts/" in
        starts prefix
        &&
        let rest =
          String.sub pathname (String.length prefix)
            (String.length pathname - String.length prefix)
        in
        match String.index_opt rest '/' with
        | Some i when i > 0 ->
            let tail = String.sub rest i (String.length rest - i) in
            tail = "/view"
            || (String.length tail >= 6
                && String.sub tail 0 6 = "/view/")
        | _ -> false
      then false
      else if header request "sec-fetch-mode" = Some "navigate" then
        true
      else
        (match header request "origin" with
         | None -> false
         | Some origin ->
             let same_host =
               match header request "host" with
               | Some host ->
                   let authority =
                     match String.index_opt origin ':' with
                     | Some i
                       when String.length origin >= i + 3
                            && String.sub origin i 3 = "://" ->
                         let rest =
                           String.sub origin (i + 3)
                             (String.length origin - i - 3)
                         in
                         (match String.index_opt rest '/' with
                          | Some j -> String.sub rest 0 j
                          | None -> rest)
                     | _ -> ""
                   in
                   authority = host
               | None -> false
             in
             not (same_host || cors_origin_allowed origin))
  | _ -> false

(* Effect HttpApi payload decode: a body whose content-type is
   not application/json is a plain-text 415. Raw-body routes
   (blob upload) accept any content-type; bodyless routes
   ignore the header entirely (location.reload probe). *)
let unsupported_content_type request route =
  match header request "content-type" with
  | None -> None
  | Some content_type ->
      let media =
        match String.index_opt content_type ';' with
        | Some i -> trim (String.sub content_type 0 i)
        | None -> trim content_type
      in
      if
        String.lowercase_ascii media = "application/json"
        || route.Protocol.operation = "experimental.blob.create"
        || route.Protocol.operation = "experimental.fs.write"
        || request.body = ""
        || not (route_has_payload route.Protocol.operation)
      then None
      else
        Some
          {
            status = 415;
            headers = [ ("content-type", "text/plain") ];
            body = "Unsupported content-type: " ^ media;
          }

let rec handle_inner ?password ~(handler : handler) request =
  (* protocol/groups/server.ts isPairingConnectURL:
     ^/auth/connect/[^/]+$ exactly. A trailing slash or extra
     segment is not a pairing URL (401, code not consumed);
     other methods on the exact URL skip auth and 404. *)
  let connect_prefix = "/auth/connect/" in
  let is_connect_path =
    String.length request.path > String.length connect_prefix
    && String.sub request.path 0 (String.length connect_prefix)
       = connect_prefix
  in
  if is_connect_path then
    let code =
      String.sub request.path (String.length connect_prefix)
        (String.length request.path - String.length connect_prefix)
    in
    if String.contains code '/' then
      if authorized ?password request then
        { status = 404; headers = []; body = "" }
      else unauthorized request
    else if request.method_ <> "GET" && request.method_ <> "HEAD" then
      { status = 404; headers = []; body = "" }
    else handle_inner_dispatch ?password ~handler request
  else handle_inner_dispatch ?password ~handler request

and handle_inner_dispatch ?password ~(handler : handler) request =
  (* Web UI before authentication, but API routes win: a path
     the protocol knows is never the shell. A double-slash
     target goes to the API in the original and matches no
     route there (plain 404 after authentication), even though
     segment matching would collapse it onto a known route. *)
  let raw_path =
    match header request "x-raw-path" with
    | Some raw -> raw
    | None -> request.path
  in
  match
    if String.length raw_path >= 2 && String.sub raw_path 0 2 = "//" then
      (None, [])
    else
      ( Protocol.match_route ~method_:request.method_ ~path:request.path,
        allowed_methods request.path )
  with
  | None, [] -> (
      match web_ui_response request with
      | Some response -> response
      | None ->
          if not (authorized ?password request) then
            unauthorized request
          else if
            request.method_ = "GET" && request.path = "/openapi.json"
          then openapi_response ()
          else { status = 404; headers = []; body = "" })
  | _ ->
      (* authorization.ts: pairing connect skips credential checks;
         its handler validates the code. *)
      let pairing =
        match
          Protocol.match_route ~method_:request.method_ ~path:request.path
        with
        | Some (route, _) -> route.Protocol.operation = "server.connect"
        | None -> false
      in
      if (not pairing) && not (authorized ?password request) then
        unauthorized request
      else if
        (match
           Protocol.match_route ~method_:request.method_ ~path:request.path
         with
        | Some (route, _) ->
            List.mem route.Protocol.group
              [
                "server.agent"; "server.command"; "server.config";
                "server.flag"; "server.form"; "server.fs";
                "server.integration"; "server.mcp"; "server.model";
                "server.permission"; "server.plugin"; "server.provider";
                "server.pty"; "server.reference"; "server.shell";
                "server.skill"; "server.vcs"; "server.websearch";
              ]
        | None -> false)
        &&
        let directory =
          match query_param request "location[directory]" with
          | Some directory when directory <> "" -> Some directory
          | _ -> (
              match header request "x-opencode-directory" with
              | Some directory when directory <> "" ->
                  Some (percent_decode directory)
              | _ -> None)
        in
        match directory with
        | Some directory ->
            not
              (try Sys.is_directory directory with Sys_error _ -> false)
        | None -> false
      then
        let directory =
          match query_param request "location[directory]" with
          | Some directory when directory <> "" -> directory
          | _ ->
              percent_decode
                (Option.value (header request "x-opencode-directory")
                   ~default:"")
        in
        json_response ~status:404
          (Json.Object
             [
               ("_tag", Json.String "LocationNotFoundError");
               ( "location",
                 Json.Object [ ("directory", Json.String directory) ] );
               ( "message",
                 Json.String ("Location not found: " ^ directory) );
             ])
      else
        match
          Protocol.match_route ~method_:request.method_ ~path:request.path
        with
        | Some (route, params) -> (
            let params =
              List.map (fun (k, v) -> (k, percent_decode v)) params
            in
            match unsupported_content_type request route with
            | Some response -> response
            | None -> (
            match
              (try handler request route params
               with exn -> Some (defect_response request exn))
            with
            | Some response -> response
            | None ->
                if route.Protocol.operation = "event.subscribe" then
                  event_response request
                else
                  defect_response request
                    (Failure ("No handler for " ^ route.Protocol.operation))))
        | None
          when request.method_ = "GET"
               && request.path = "/openapi.json" ->
            openapi_response ()
        | None -> (
            match allowed_methods request.path with
            | [] -> { status = 404; headers = []; body = "" }
            | _
              when String.length request.path >= 5
                   && String.sub request.path 0 5 = "/api/" ->
                (* HttpApi router: unmatched method is a plain 404 *)
                { status = 404; headers = []; body = "" }
            | methods ->
                let base =
                  error_response "UnknownError" "Method Not Allowed"
                in
                {
                  base with
                  status = 405;
                  headers =
                    ("allow", String.concat ", " methods) :: base.headers;
                })

(* HttpMiddleware.compression: gzip when the client accepts it
   (brotli has no compressor here; identity stays valid), never
   for no-transform / already-encoded / tiny / empty responses. *)
let gzip_body body =
  match Which_util.which ~bin:(Global_paths.current ()).bin "gzip" with
  | None -> None
  | Some gzip -> (
      try
        let stdin_read, stdin_write = Unix.pipe ~cloexec:true () in
        let stdout_read, stdout_write = Unix.pipe ~cloexec:true () in
        (* /dev/null, not the terminal: gzip errors must not leak
           into the TUI (the original compresses in-process). *)
        let devnull =
          Unix.openfile "/dev/null" [ Unix.O_WRONLY; Unix.O_CLOEXEC ] 0o600
        in
        let pid =
          Unix.create_process gzip [| gzip; "-cn" |] stdin_read stdout_write
            devnull
        in
        Unix.close devnull;
        Unix.close stdin_read;
        Unix.close stdout_write;
    let writer =
      Thread.create
        (fun () ->
          (try
             let bytes = Bytes.of_string body in
             let rec go offset =
               if offset < Bytes.length bytes then
                 let n =
                   Unix.write stdin_write bytes offset
                     (Bytes.length bytes - offset)
                 in
                 go (offset + n)
             in
             go 0
           with _ -> ());
          try Unix.close stdin_write with _ -> ())
        ()
    in
    let buf = Buffer.create (String.length body / 2) in
    let chunk = Bytes.create 16384 in
    let rec read_all () =
      let n = Unix.read stdout_read chunk 0 (Bytes.length chunk) in
      if n > 0 then begin
        Buffer.add_subbytes buf chunk 0 n;
        read_all ()
      end
    in
    read_all ();
    Unix.close stdout_read;
    Thread.join writer;
        (match Unix.waitpid [] pid with
         | _, Unix.WEXITED 0 -> Some (Buffer.contents buf)
         | _ -> None)
      with _ -> None)

let accepts_gzip request =
  match header request "accept-encoding" with
  | None -> false
  | Some value ->
      String.split_on_char ',' value
      |> List.exists (fun part ->
             let part = trim (String.lowercase_ascii part) in
             part = "gzip"
             || (String.length part > 5
                 && String.sub part 0 5 = "gzip;"
                 && not
                      (let q = trim (String.sub part 5 (String.length part - 5)) in
                       q = "q=0" || q = "q=0.0" || q = "q=0.00"
                       || q = "q=0.000")))

let compress_response request response =
  let cache_control =
    Option.value (List.assoc_opt "cache-control" response.headers)
      ~default:""
  in
  let no_transform =
    let lower = String.lowercase_ascii cache_control in
    let rec find i =
      i + 12 <= String.length lower
      && (String.sub lower i 12 = "no-transform" || find (i + 1))
    in
    find 0
  in
  if
    response.status = 204 || response.status = 304
    || String.length response.body < 1024
    || List.mem_assoc "content-encoding" response.headers
    || no_transform
    || not (accepts_gzip request)
  then response
  else
    match gzip_body response.body with
    | None -> response
    | Some compressed ->
        {
          response with
          headers =
            ("content-encoding", "gzip")
            :: List.filter
                 (fun (name, _) -> name <> "content-length")
                 response.headers;
          body = compressed;
        }

let handle ?password ~(handler : handler) request =
  if request.method_ = "OPTIONS" then preflight_response request
  else if request_site_rejected request then
    let response =
      error_response "ForbiddenError" "Cross-site requests to the API are not allowed"
    in
    {
      response with
      headers =
        response.headers
        @ [ ("vary", "Origin, Accept-Encoding") ]
        @ cors_headers request;
    }
  else
    (* HEAD routes as GET; the original method rides along so
       fs Range (GET-only in the original) and the web shell
       can tell. The body is stripped but its length stays in
       content-length, except the shell whose HEAD response is
       empty with no synthesized length. *)
    let head = request.method_ = "HEAD" in
    let request =
      if head then
        {
          request with
          method_ = "GET";
          headers = ("x-original-method", "HEAD") :: request.headers;
        }
      else request
    in
    let response = handle_inner ?password ~handler request in
    let response = if head then response else compress_response request response in
    let shell_head =
      head
      && (match Protocol.match_route ~method_:"GET" ~path:request.path with
          | None -> true
          | Some _ -> false)
      && not
           (String.length request.path >= 5
            && String.sub request.path 0 5 = "/api/")
    in
    let response =
      if head && response.body <> "" then
        {
          response with
          headers =
            (if shell_head then
               List.filter
                 (fun (name, _) -> name <> "content-length")
                 response.headers
             else
               ("content-length", string_of_int (String.length response.body))
               :: List.filter
                    (fun (name, _) -> name <> "content-length")
                    response.headers);
          body = "";
        }
      else response
    in
    let vary =
      if List.mem_assoc "vary" response.headers then []
      else if response.status = 404 && response.body = "" then
        (* Unknown routes / missing static assets bypass the
           compression middleware in the original: Origin only. *)
        [ ("vary", "Origin") ]
      else [ ("vary", "Origin, Accept-Encoding") ]
    in
    (* cors middleware overwrites, never duplicates, ACAO *)
    let headers =
      match cors_headers request with
      | [] -> response.headers
      | cors ->
          List.filter
            (fun (name, _) ->
              name <> "access-control-allow-origin")
            response.headers
          @ cors
    in
    { response with headers = headers @ vary }

let reason = function
  | 100 -> "Continue"
  | 200 -> "OK"
  | 201 -> "Created"
  | 204 -> "No Content"
  | 206 -> "Partial Content"
  | 301 -> "Moved Permanently"
  | 302 -> "Found"
  | 304 -> "Not Modified"
  | 307 -> "Temporary Redirect"
  | 308 -> "Permanent Redirect"
  | 400 -> "Bad Request"
  | 401 -> "Unauthorized"
  | 403 -> "Forbidden"
  | 404 -> "Not Found"
  | 405 -> "Method Not Allowed"
  | 409 -> "Conflict"
  | 413 -> "Payload Too Large"
  | 415 -> "Unsupported Media Type"
  | 416 -> "Range Not Satisfiable"
  | 422 -> "Unprocessable Entity"
  | 431 -> "Request Header Fields Too Large"
  | 500 -> "Internal Server Error"
  | 501 -> "Not Implemented"
  | 502 -> "Bad Gateway"
  | 503 -> "Service Unavailable"
  | _ -> "Unknown"

let http_date_now () =
  let tm = Unix.gmtime (Unix.time ()) in
  let days = [| "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" |] in
  let months =
    [|
      "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep";
      "Oct"; "Nov"; "Dec";
    |]
  in
  Printf.sprintf "%s, %02d %s %04d %02d:%02d:%02d GMT" days.(tm.tm_wday)
    tm.tm_mday months.(tm.tm_mon) (tm.tm_year + 1900) tm.tm_hour
    tm.tm_min tm.tm_sec

(* Node keep-alive: HTTP/1.1 stays open unless Connection: close,
   HTTP/1.0 closes unless Connection: keep-alive. *)
let keep_alive_of_request request =
  let tokens =
    match header request "connection" with
    | Some value ->
        String.split_on_char ',' value
        |> List.map (fun part -> trim (String.lowercase_ascii part))
    | None -> []
  in
  if List.mem "close" tokens then false
  else if header request "x-http-version" = Some "HTTP/1.0" then
    List.mem "keep-alive" tokens
  else true

let render_response ?(keep_alive = false) response =
  let buf = Buffer.create 256 in
  Printf.bprintf buf "HTTP/1.1 %d %s\r\n" response.status
    (reason response.status);
  List.iter
    (fun (name, value) ->
      if name <> "x-http-version" && name <> "x-original-method" then
        Printf.bprintf buf "%s: %s\r\n" name value)
    response.headers;
  if not (List.mem_assoc "date" response.headers) then
    Printf.bprintf buf "date: %s\r\n" (http_date_now ());
  if not (List.mem_assoc "content-length" response.headers) then
    Printf.bprintf buf "content-length: %d\r\n"
      (String.length response.body);
  Buffer.add_string buf
    (if keep_alive then "connection: keep-alive\r\n\r\n"
     else "connection: close\r\n\r\n");
  Buffer.add_string buf response.body;
  Buffer.contents buf

(* Node defaults: maxHeaderSize 16KiB (431 beyond), headersTimeout
   60s, requestTimeout 300s. Leftover pipelined bytes stash per fd
   for the next keep-alive request. *)
let max_header_bytes = 16 * 1024
let headers_timeout_seconds = 60.0
let request_timeout_seconds = 300.0

exception Header_too_large

let leftover : (Unix.file_descr, string) Hashtbl.t = Hashtbl.create 16
let leftover_mutex = Mutex.create ()

let take_leftover fd =
  Mutex.lock leftover_mutex;
  let value = Hashtbl.find_opt leftover fd in
  Hashtbl.remove leftover fd;
  Mutex.unlock leftover_mutex;
  Option.value value ~default:""

let stash_leftover fd value =
  Mutex.lock leftover_mutex;
  if value = "" then Hashtbl.remove leftover fd
  else Hashtbl.replace leftover fd value;
  Mutex.unlock leftover_mutex

let read_request fd =
  let started = Unix.gettimeofday () in
  let buf = Buffer.create 4096 in
  Buffer.add_string buf (take_leftover fd);
  let chunk = Bytes.create 16384 in
  let read_more deadline =
    let remaining = deadline -. Unix.gettimeofday () in
    if remaining <= 0. then raise (Unix.Unix_error (Unix.ETIMEDOUT, "read", ""));
    let readable, _, _ = Unix.select [ fd ] [] [] remaining in
    if readable = [] then
      raise (Unix.Unix_error (Unix.ETIMEDOUT, "read", ""));
    let n = Unix.read fd chunk 0 (Bytes.length chunk) in
    if n = 0 then false
    else begin
      Buffer.add_subbytes buf chunk 0 n;
      true
    end
  in
  let find_terminator raw =
    let n = String.length raw in
    let rec find i =
      if i >= n then None
      else if
        raw.[i] = '\r' && i + 3 < n && raw.[i + 1] = '\n'
        && raw.[i + 2] = '\r' && raw.[i + 3] = '\n'
      then Some (i + 4)
      else if raw.[i] = '\n' && i + 1 < n && raw.[i + 1] = '\n' then
        Some (i + 2)
      else find (i + 1)
    in
    find 0
  in
  let rec await_headers () =
    let raw = Buffer.contents buf in
    match find_terminator raw with
    | Some head_len ->
        if head_len > max_header_bytes then raise Header_too_large
        else head_len
    | None ->
        if Buffer.length buf > max_header_bytes then
          raise Header_too_large
        else if read_more (started +. headers_timeout_seconds) then
          await_headers ()
        else if Buffer.length buf = 0 then raise End_of_file
        else Buffer.length buf
  in
  let head_len = await_headers () in
  let raw = Buffer.contents buf in
  (* Expect: 100-continue is answered before the body is read. *)
  let head_lower =
    String.lowercase_ascii (String.sub raw 0 (min head_len (String.length raw)))
  in
  let contains needle =
    let ln = String.length needle and lh = String.length head_lower in
    let rec go i = i + ln <= lh && (String.sub head_lower i ln = needle || go (i + 1)) in
    go 0
  in
  if contains "expect:" && contains "100-continue" then begin
    let interim = "HTTP/1.1 100 Continue\r\n\r\n" in
    let bytes = Bytes.of_string interim in
    let rec write_all offset =
      if offset < Bytes.length bytes then
        let n = Unix.write fd bytes offset (Bytes.length bytes - offset) in
        write_all (offset + n)
    in
    try write_all 0 with _ -> ()
  end;
  (* Framing from the head alone: parse_request needs the whole
     body, so read the head fields directly here. *)
  let head = String.sub raw 0 head_len in
  let field name =
    String.split_on_char '\n' head
    |> List.find_map (fun line ->
           match String.index_opt line ':' with
           | Some i
             when String.lowercase_ascii (trim (String.sub line 0 i))
                  = name ->
               Some
                 (trim
                    (String.sub line (i + 1)
                       (String.length line - i - 1)))
           | _ -> None)
  in
  let chunked =
    match field "transfer-encoding" with
    | Some value ->
        let lower = String.lowercase_ascii value in
        lower = "chunked"
        || (String.length lower > 8
            && String.sub lower (String.length lower - 8) 8 = ",chunked")
        || (String.length lower > 9
            && String.sub lower (String.length lower - 9) 9 = ", chunked")
    | None -> false
  in
  let content_length =
    match field "content-length" with
    | Some value -> Option.value (int_of_string_opt (trim value)) ~default:0
    | None -> 0
  in
  let chunked_end raw =
    let n = String.length raw in
    let rec line_end i =
      if i >= n then None
      else if raw.[i] = '\n' then Some i
      else line_end (i + 1)
    in
    let rec go pos =
      match line_end pos with
      | None -> None
      | Some eol -> (
          let line = trim (String.sub raw pos (eol - pos)) in
          let size_text =
            match String.index_opt line ';' with
            | Some i -> trim (String.sub line 0 i)
            | None -> line
          in
          match int_of_string_opt ("0x" ^ size_text) with
          | None -> Some pos (* malformed: hand to parse_request *)
          | Some 0 ->
              (* trailers until a blank line *)
              let rec trailers pos =
                match line_end pos with
                | None -> None
                | Some eol ->
                    if trim (String.sub raw pos (eol - pos)) = "" then
                      Some (eol + 1)
                    else trailers (eol + 1)
              in
              trailers (eol + 1)
          | Some size ->
              let start = eol + 1 in
              if start + size > n then None
              else
                let after = start + size in
                let after =
                  if after + 1 < n && raw.[after] = '\r'
                     && raw.[after + 1] = '\n'
                  then after + 2
                  else if after < n && raw.[after] = '\n' then after + 1
                  else after
                in
                go after)
    in
    go head_len
  in
  let rec await_body () =
    let raw = Buffer.contents buf in
    let complete_end =
      if chunked then chunked_end raw
      else if String.length raw >= head_len + content_length then
        Some (head_len + content_length)
      else None
    in
    match complete_end with
    | Some total ->
        stash_leftover fd
          (String.sub raw total (String.length raw - total));
        String.sub raw 0 total
    | None ->
        if read_more (started +. request_timeout_seconds) then
          await_body ()
        else raw (* truncated: parse_request reports it *)
  in
  await_body ()

let write_all fd s =
  let bytes = Bytes.of_string s in
  let rec go offset =
    if offset < Bytes.length bytes then
      let n = Unix.write fd bytes offset (Bytes.length bytes - offset) in
      go (offset + n)
  in
  go 0

(* Node binds by hostname: localhost and IPv6 literals resolve. *)
let listen ?(host = "127.0.0.1") ~port () =
  let host =
    if
      String.length host >= 2
      && host.[0] = '['
      && host.[String.length host - 1] = ']'
    then String.sub host 1 (String.length host - 2)
    else host
  in
  let infos =
    Unix.getaddrinfo host (string_of_int port)
      [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ]
  in
  match infos with
  | [] -> failwith ("cannot resolve host: " ^ host)
  | info :: _ ->
      let fd = Unix.socket info.Unix.ai_family Unix.SOCK_STREAM 0 in
      Unix.set_close_on_exec fd;
      Unix.setsockopt fd Unix.SO_REUSEADDR true;
      (try
         Unix.setsockopt fd Unix.IPV6_ONLY false
       with _ -> ());
      Unix.bind fd info.Unix.ai_addr;
      Unix.listen fd 128;
      fd

let port_of_socket fd =
  match Unix.getsockname fd with
  | Unix.ADDR_INET (_, port) -> port
  | _ -> 0

(* WebSocket upgrade hook (machine link): returns true when it took
   over the connection; the hook owns closing the fd then. Set by
   Server_gap, which owns the machine registry. *)
let upgrade_hook : (request -> Unix.file_descr -> bool) ref =
  ref (fun _ _ -> false)

(* One thread per connection; keep-alive loops until the client
   closes or asks to close. Parse failures are Node's bare 400,
   oversized headers its bare 431. *)
let handle_client ?password ~(handler : handler) client =
  let upgraded = ref false in
  (try
     let rec loop () =
       let raw = read_request client in
       match parse_request raw with
       | Ok request when !upgrade_hook request client ->
           upgraded := true
       | Ok request ->
           let keep_alive = keep_alive_of_request request in
           write_all client
             (render_response ~keep_alive
                (handle ?password ~handler request));
           if keep_alive then loop ()
       | Error _ ->
           write_all client
             (render_response
                { status = 400; headers = []; body = "" })
     in
     loop ()
   with
   | Header_too_large ->
       (try
          write_all client
            (render_response { status = 431; headers = []; body = "" })
        with _ -> ())
   | End_of_file -> ()
   | Unix.Unix_error _ -> () (* timeout / reset: drop the client *)
   | exn ->
       (try
          write_all client
            (render_response
               (defect_response
                  {
                    method_ = "";
                    path = "";
                    query = [];
                    headers = [];
                    body = "";
                  }
                  exn))
        with _ -> ()));
  stash_leftover client "";
  if not !upgraded then try Unix.close client with _ -> ()

let accept_one_async ?password ~(handler : handler) fd =
  let client, _ = Unix.accept ~cloexec:true fd in
  Thread.create (fun () -> handle_client ?password ~handler client) ()

let serve_n ?password ~(handler : handler) fd count =
  let threads =
    List.init count (fun _ -> accept_one_async ?password ~handler fd)
  in
  List.iter Thread.join threads

let serve ?password ~(handler : handler) ?host ~port () =
  let fd = listen ?host ~port () in
  while true do
    ignore (accept_one_async ?password ~handler fd)
  done
