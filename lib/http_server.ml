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
  match String.index_opt target '?' with
  | Some i ->
      ( String.sub target 0 i,
        parse_query (String.sub target (i + 1) (String.length target - i - 1))
      )
  | None -> (target, [])

let percent_decode_path s =
  (* URL pathname decoding: %XX only, '+' stays literal. Encoded
     separators (%2F/%5C) stay encoded so segment boundaries survive
     (new URL().pathname keeps them; fs/read decodes verbatim). *)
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
           && (hi * 16) + lo <> 0x5c then begin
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
  Buffer.contents buf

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
      let body =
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
          | [ method_; target; _version ] ->
              let path, query = split_target target in
              let path = percent_decode_path path in
              let headers =
                header_lines
                |> List.filter_map (fun line ->
                       match String.index_opt line ':' with
                       | Some i ->
                           Some
                             ( String.lowercase_ascii
                                 (trim (String.sub line 0 i)),
                               trim
                                 (String.sub line (i + 1)
                                    (String.length line - i - 1)) )
                       | None -> None)
              in
              Ok { method_; path; query; headers; body }
          | _ -> Error "malformed request line"))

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
   revalidation, CSP and nosniff. The embedded bundle bytes
   beyond the shell snapshot are not carried; OPENCODE_WEB_DIR
   disk assets (app-assets.ts) fill them in on demand. *)
(* Embedded web assets (cli app-assets.ts): raw files plus their
   brotli-compressed variants as embedded at build time. Only the
   shell snapshot is carried by default; register_web_assets
   installs a fuller bundle when one is available. *)
let web_assets : (string * string) list ref = ref []
let web_brotli_assets : (string * string) list ref = ref []

let register_web_assets ~files ~brotli =
  web_assets := files;
  web_brotli_assets := brotli

(* app-assets.ts diskAssets: OPENCODE_WEB_DIR resolves assets on
   demand, so a running server picks up the first build, newly
   generated snippets, removed files and overwritten bytes
   without restarting. .br/.map never serve from disk, and the
   target must stay under the root. Registered (embedded) assets
   win over disk, as the embedded archive wins in load(). *)
let web_disk_root : string option ref = ref None

let register_web_disk_root root =
  let root = String.trim root in
  web_disk_root := if root = "" then None else Some root

let load_web_bundle_from_env () =
  match Sys.getenv_opt "OPENCODE_WEB_DIR" with
  | Some root -> register_web_disk_root root
  | None -> ()

let web_disk_asset key =
  let root =
    match !web_disk_root with
    | Some _ as root -> root
    | None -> (
        match Sys.getenv_opt "OPENCODE_WEB_DIR" with
        | Some root when String.trim root <> "" -> Some (String.trim root)
        | _ -> None)
  in
  match root with
  | None -> None
  | Some root ->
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

let web_ui_response request =
  let path = request.path in
  let starts prefix =
    String.length path >= String.length prefix
    && String.sub path 0 (String.length prefix) = prefix
  in
  if
    starts "//" || path = "/api" || starts "/api/" || starts "/auth/"
    || path = "/openapi.json"
  then None
  else
    let key =
      if String.length path > 0 && path.[0] = '/' then
        String.sub path 1 (String.length path - 1)
      else path
    in
    let shell =
      Option.value (Openapi.web_shell_text ())
        ~default:
          "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta \
           charset=\"utf-8\">\n<meta name=\"viewport\" \
           content=\"width=device-width, initial-scale=1\">\n<title>OpenCode</title>\n</head>\n<body>\n<div \
           id=\"root\"></div>\n<script>window.__OPENCODE_API__ \
           = \"/api\";</script>\n</body>\n</html>\n"
    in
    let files =
      if List.mem_assoc "index.html" !web_assets then !web_assets
      else
        ( "index.html",
          Option.value (web_disk_asset "index.html") ~default:shell )
        :: !web_assets
    in
    (* serveUI: a browser that takes brotli gets the embedded
       bytes as they are; the HTML stays decoded so CSP
       inspection can read the document directly. *)
    let encoded =
      if
        key <> "index.html"
        && Server9.accepts_brotli (header request "accept-encoding")
      then List.assoc_opt key !web_brotli_assets
      else None
    in
    let requested =
      match encoded with
      | Some _ as hit -> hit
      | None -> (
          match List.assoc_opt key files with
          | Some _ as hit -> hit
          | None -> web_disk_asset key)
    in
    if Server9.is_static_asset_path key && requested = None then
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
      then None
      else
        Some
          {
            status = 415;
            headers = [ ("content-type", "text/plain") ];
            body = "Unsupported content-type: " ^ media;
          }

let handle_inner ?password ~(handler : handler) request =
  (* Web UI before authentication, but API routes win: a path
     the protocol knows is never the shell. *)
  match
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

let handle ?password ~(handler : handler) request =
  if request.method_ = "OPTIONS" then preflight_response request
  else
    (* HEAD routes as GET; the body is stripped but its length
       stays in content-length (Effect/Bun server semantics). *)
    let head = request.method_ = "HEAD" in
    let request =
      if head then { request with method_ = "GET" } else request
    in
    let response = handle_inner ?password ~handler request in
    let response =
      if head && response.body <> "" then
        {
          response with
          headers =
            ("content-length", string_of_int (String.length response.body))
            :: response.headers;
          body = "";
        }
      else response
    in
    let vary =
      if List.mem_assoc "vary" response.headers then []
      else [ ("vary", "Origin, Accept-Encoding") ]
    in
    {
      response with
      headers = response.headers @ vary @ cors_headers request;
    }

let reason = function
  | 200 -> "OK"
  | 201 -> "Created"
  | 204 -> "No Content"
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
  | 415 -> "Unsupported Media Type"
  | 422 -> "Unprocessable Entity"
  | 500 -> "Internal Server Error"
  | 501 -> "Not Implemented"
  | 502 -> "Bad Gateway"
  | 503 -> "Service Unavailable"
  | _ -> "Unknown"

let render_response response =
  let buf = Buffer.create 256 in
  Printf.bprintf buf "HTTP/1.1 %d %s\r\n" response.status
    (reason response.status);
  List.iter
    (fun (name, value) -> Printf.bprintf buf "%s: %s\r\n" name value)
    response.headers;
  if not (List.mem_assoc "content-length" response.headers) then
    Printf.bprintf buf "content-length: %d\r\n" (String.length response.body);
  Buffer.add_string buf "connection: close\r\n\r\n";
  Buffer.add_string buf response.body;
  Buffer.contents buf

(* Audit S2/P5: header block capped at 64KiB, terminator scan
   only over newly arrived bytes (the old rescan + Buffer.contents
   per chunk was O(n^2): 4MiB header ~30s), and the socket carries
   a read timeout so a slowloris connection dies on its own. *)
let max_header_bytes = 64 * 1024
let read_timeout_seconds = 10.0

exception Header_too_large

let read_request fd =
  (try
     Unix.setsockopt_float fd Unix.SO_RCVTIMEO read_timeout_seconds;
     Unix.setsockopt_float fd Unix.SO_SNDTIMEO read_timeout_seconds
   with Unix.Unix_error _ -> ());
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 16384 in
  (* scan position: bytes before it are known terminator-free *)
  let scan = ref 0 in
  let find_terminator () =
    let raw = Buffer.contents buf in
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
    match find !scan with
    | Some _ as hit -> hit
    | None ->
        scan := max 0 (n - 3);
        None
  in
  let read_more () =
    let n = Unix.read fd chunk 0 (Bytes.length chunk) in
    if n = 0 then false
    else begin
      Buffer.add_subbytes buf chunk 0 n;
      true
    end
  in
  let rec await_headers () =
    match find_terminator () with
    | Some head_len -> head_len
    | None ->
        if Buffer.length buf > max_header_bytes then
          raise Header_too_large
        else if read_more () then await_headers ()
        else Buffer.length buf
  in
  let head_len = await_headers () in
  if head_len > max_header_bytes then raise Header_too_large;
  let raw = Buffer.contents buf in
  match parse_request raw with
  | Error _ -> raw
  | Ok request ->
      let needed =
        match header request "content-length" with
        | Some value -> (
            match int_of_string_opt (trim value) with
            | Some n when n > 0 -> head_len + n
            | _ -> head_len)
        | None -> head_len
      in
      let rec await_body () =
        if Buffer.length buf >= needed then Buffer.contents buf
        else if read_more () then await_body ()
        else Buffer.contents buf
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

let listen ?(host = "127.0.0.1") ~port () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.set_close_on_exec fd;
  Unix.setsockopt fd Unix.SO_REUSEADDR true;
  Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_of_string host, port));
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

(* One thread per connection (audit S2): an idle/slow client
   blocks only its own thread, and its socket timeout reaps it. *)
let handle_client ?password ~(handler : handler) client =
  let upgraded = ref false in
  (try
     let raw = read_request client in
     match parse_request raw with
     | Ok request when !upgrade_hook request client -> upgraded := true
     | Ok request ->
         write_all client
           (render_response (handle ?password ~handler request))
     | Error message ->
         write_all client
           (render_response (error_response "InvalidRequestError" message))
   with
   | Header_too_large ->
       (try
          write_all client
            (render_response
               (error_response "InvalidRequestError"
                  "request headers too large"))
        with _ -> ())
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
