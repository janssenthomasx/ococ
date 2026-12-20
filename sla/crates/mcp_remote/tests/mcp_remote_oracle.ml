(* mcp_remote differential oracle: drives the real
   lib/mcp_remote.ml closure against a scripted fake curl
   (tests/fake_curl.ml) and prints canonical lines identical to
   mcp_remote_harness.sla. Host faces (provider, elicitation,
   callbacks, authorize steps, event delivery) log to the shared
   FAKE_CURL_LOG file in the SLA model's formats so HTTP lines
   and host lines interleave chronologically, then drain to
   stdout after each operation. *)

module R = Mcp_remote
module P = Fake_curl_proto

let log_path = Sys.getenv "FAKE_CURL_LOG"
let rules_path = Sys.getenv "FAKE_CURL_RULES"
let state_path = Sys.getenv "FAKE_CURL_STATE"

(* ---------- canonical renders ---------- *)

let esc text =
  let buf = Buffer.create (String.length text) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c > 126 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    text;
  Buffer.contents buf

let opt_render = function None -> "-" | Some value -> "+" ^ esc value
let opt_i64 = function None -> "-" | Some n -> "+" ^ string_of_int n
let opt_f = function None -> "-" | Some f -> "+" ^ Printf.sprintf "%.6g" f
let bool_render = function true -> "true" | false -> "false"
let json_render value = Json.to_string value
let opt_json = function None -> "-" | Some value -> "+" ^ Json.to_string value

let kind_name = function
  | R.Needs_auth _ -> "needs_auth"
  | R.Session_expired _ -> "session_expired"
  | R.Request_interrupted _ -> "interrupted"
  | R.Reply_lost _ -> "reply_lost"
  | R.Http _ -> "http"
  | R.Rpc _ -> "rpc"
  | R.Rpc_code _ -> "rpc_code"
  | R.Transport _ -> "transport"

let err_render error =
  let base =
    Printf.sprintf "ERR %s %s" (kind_name error) (esc (R.error_to_string error))
  in
  match error with
  | R.Needs_auth { challenge; _ } ->
      Printf.sprintf "%s rm=%s scope=%s" base
        (opt_render challenge.resource_metadata_url)
        (opt_render challenge.scope)
  | R.Http { status; _ } -> Printf.sprintf "%s status=%d" base status
  | R.Rpc_code { code; _ } -> Printf.sprintf "%s code=%d" base code
  | _ -> base

let refusal_render = function
  | None -> "none"
  | Some Mcp.Refusal_answered -> "answered"
  | Some Mcp.Refusal_missing -> "missing"
  | Some Mcp.Refusal_repeats -> "repeats"

let print_line line =
  print_endline line;
  flush stdout

(* ---------- shared log ---------- *)

let log_offset = ref 0

let append_log line =
  try
    let fd =
      Unix.openfile log_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND ] 0o644
    in
    Unix.lockf fd Unix.F_LOCK 0;
    let bytes = Bytes.of_string (line ^ "\n") in
    let rec write off =
      if off < Bytes.length bytes then
        write (off + Unix.write fd bytes off (Bytes.length bytes - off))
    in
    write 0;
    Unix.lockf fd Unix.F_ULOCK 0;
    Unix.close fd
  with _ -> ()

let read_log_from offset =
  try
    let fd = Unix.openfile log_path [ Unix.O_RDONLY ] 0 in
    ignore (Unix.lseek fd offset Unix.SEEK_SET);
    let buf = Buffer.create 4096 in
    let chunk = Bytes.create 8192 in
    let rec loop () =
      match Unix.read fd chunk 0 (Bytes.length chunk) with
      | 0 -> ()
      | n ->
          Buffer.add_subbytes buf chunk 0 n;
          loop ()
    in
    loop ();
    Unix.close fd;
    Buffer.contents buf
  with _ -> ""

let drain () =
  let text = read_log_from !log_offset in
  let lines = String.split_on_char '\n' text in
  (* The final element is the incomplete tail (or "" when the
     text ends with a newline); only complete lines drain. *)
  let rec emit = function
    | [] -> ()
    | [ _tail ] -> ()
    | line :: rest ->
        print_line line;
        emit rest
  in
  emit lines;
  let consumed =
    match List.rev lines with
    | tail :: _ -> String.length text - String.length tail
    | [] -> 0
  in
  log_offset := !log_offset + consumed

let log_size () =
  try (Unix.stat log_path).Unix.st_size with _ -> 0

let count_occurrences needle =
  let text = read_log_from 0 in
  let n = String.length text and m = String.length needle in
  let rec loop i acc =
    if i + m > n then acc
    else if String.sub text i m = needle then loop (i + m) (acc + 1)
    else loop (i + 1) acc
  in
  if m = 0 then 0 else loop 0 0

(* Wait until the shared log stops growing (background threads
   have delivered everything scripted), then drain. *)
let quiesce () =
  let deadline = Unix.gettimeofday () +. 8.0 in
  let rec loop stable last =
    if stable >= 6 || Unix.gettimeofday () > deadline then ()
    else begin
      Unix.sleepf 0.025;
      let size = log_size () in
      if size = last then loop (stable + 1) size else loop 0 size
    end
  in
  loop 0 (log_size ());
  drain ()

let pump_until needle count =
  let deadline = Unix.gettimeofday () +. 9.0 in
  let rec loop () =
    if count_occurrences needle >= count then ()
    else if Unix.gettimeofday () > deadline then ()
    else begin
      Unix.sleepf 0.005;
      loop ()
    end
  in
  loop ();
  quiesce ()

(* ---------- scenario reset ---------- *)

let reset rules =
  let fd =
    Unix.openfile rules_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
  in
  let text = Marshal.to_string rules [] in
  let bytes = Bytes.of_string text in
  let rec write off =
    if off < Bytes.length bytes then
      write (off + Unix.write fd bytes off (Bytes.length bytes - off))
  in
  write 0;
  Unix.close fd;
  let fd =
    Unix.openfile state_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
  in
  Unix.close fd;
  let fd =
    Unix.openfile log_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
  in
  Unix.close fd;
  log_offset := 0

(* ---------- host faces ---------- *)

let provider_token : string option ref = ref None

type unauthorized_step = {
  ok : bool;
  error : string;
  set_token : bool;
  token : string;
}

let unauthorized_queue : unauthorized_step list ref = ref []

let make_provider kind : R.auth_provider =
  if kind = 0 then
    {
      R.token = (fun () -> None);
      on_unauthorized =
        (fun _ ->
          append_log "UNAUTHORIZED anonymous -> err no credential";
          Error "no credential");
    }
  else
    {
      R.token = (fun () -> !provider_token);
      on_unauthorized =
        (fun challenge ->
          let line =
            Printf.sprintf "UNAUTHORIZED rm=%s scope=%s"
              (opt_render challenge.resource_metadata_url)
              (opt_render challenge.scope)
          in
          match !unauthorized_queue with
          | [] ->
              append_log (line ^ " -> err unscripted");
              Error "unscripted"
          | step :: rest ->
              unauthorized_queue := rest;
              if step.ok then begin
                if step.set_token then provider_token := Some step.token;
                append_log (line ^ " -> ok");
                Ok ()
              end
              else begin
                append_log (line ^ " -> err " ^ step.error);
                Error step.error
              end);
    }

type elicit_step =
  | Answered of string (* answer object JSON text *)
  | Not_answered
  | Raise of string

let elicit_queue : elicit_step list ref = ref []
let form_counter = ref 0

let render_field (field : Auth_login.form_field) =
  let options =
    field.options
    |> List.map (fun (key, value) -> key ^ "=" ^ value)
    |> String.concat ";"
  in
  Printf.sprintf
    "field key=%s type=%s title=%s desc=%s required=%s hidden=%s format=%s \
     minlen=%s maxlen=%s pattern=%s min=%s max=%s minitems=%s maxitems=%s \
     options=[%s] custom=%s default=%s url=%s"
    field.key field.field_type (opt_render field.title)
    (opt_render field.description)
    (bool_render field.required) (bool_render field.hidden)
    (opt_render field.format) (opt_i64 field.min_length)
    (opt_i64 field.max_length) (opt_render field.pattern)
    (opt_f field.minimum) (opt_f field.maximum) (opt_i64 field.min_items)
    (opt_i64 field.max_items) options (bool_render field.custom)
    (opt_json field.default) (opt_render field.url)

let make_elicitation () : Mcp.elicitation_handler =
  {
    Mcp.ask =
      (fun request ->
        append_log
          (Printf.sprintf "ELICIT ask id=%s session=%s title=%s metadata=%s \
                           fields=[%s]"
             (opt_render request.id) request.session_id request.title
             (Json.to_string request.metadata)
             (request.fields |> List.map render_field
            |> String.concat " | "));
        match !elicit_queue with
        | [] ->
            append_log "ELICIT -> unscripted";
            Mcp.Not_answered
        | step :: rest -> (
            elicit_queue := rest;
            match step with
            | Answered text -> (
                match Json.parse text with
                | Ok (Json.Object fields as value) ->
                    append_log
                      ("ELICIT -> answered " ^ Json.to_string value);
                    Mcp.Answered fields
                | Ok value ->
                    append_log
                      ("ELICIT -> answered " ^ Json.to_string value);
                    Mcp.Answered []
                | Error _ ->
                    append_log "ELICIT -> answered null";
                    Mcp.Answered [])
            | Not_answered ->
                append_log "ELICIT -> not_answered";
                Mcp.Not_answered
            | Raise message ->
                append_log ("ELICIT -> raise " ^ message);
                failwith message));
    complete =
      (fun ~server ~elicitation_id ->
        append_log
          (Printf.sprintf "ELICIT complete server=%s id=%s" server
             elicitation_id));
    new_form_id =
      (fun () ->
        incr form_counter;
        "form-" ^ string_of_int !form_counter);
  }

let callback kind () = append_log ("CALLBACK " ^ kind)

let render_event_message = function
  | Mcp.Event_active { cursor; truncated } ->
      Printf.sprintf "active cursor=%s truncated=%s" (opt_render cursor)
        (bool_render truncated)
  | Mcp.Event_event { event_id; name; timestamp; data; cursor } ->
      Printf.sprintf "event id=%s name=%s ts=%s data=%s cursor=%s" event_id
        name timestamp (Json.to_string data) (opt_render cursor)
  | Mcp.Event_heartbeat { cursor } ->
      "heartbeat cursor=" ^ opt_render cursor
  | Mcp.Event_error_message { code; message; _ } ->
      Printf.sprintf "error code=%d message=%s" code message

let delivered : string list ref = ref []

let on_message message =
  let rendered = render_event_message message in
  delivered := !delivered @ [ rendered ];
  append_log ("EVENT " ^ rendered)

let render_event_stream_error = function
  | Mcp.Event_rejected { code; message } ->
      Printf.sprintf "rejected code=%d message=%s" code (esc message)
  | Mcp.Event_terminated { code; message; data } ->
      Printf.sprintf "terminated code=%d message=%s data=%s" code
        (esc message) (opt_json data)
  | Mcp.Event_failed message -> "failed message=" ^ esc message

(* ---------- authorize steps ---------- *)

let make_steps ~discover ~register ~open_url ~callbacks ~exchange :
    R.authorize_steps =
  let callback_queue = ref callbacks in
  {
    R.discover =
      (fun () ->
        append_log "STEP discover";
        discover);
    register =
      (fun discovery ->
        append_log
          (Printf.sprintf "STEP register as=%s resource=%s"
             discovery.authorization_server (opt_render discovery.resource));
        register);
    open_url =
      (fun url ->
        append_log ("STEP open_url " ^ url);
        open_url);
    wait_callback =
      (fun () ->
        append_log "STEP wait_callback";
        match !callback_queue with
        | [] -> Error "unscripted wait_callback"
        | step :: rest ->
            callback_queue := rest;
            step);
    exchange =
      (fun _discovery _client ~code ~redirect_uri ~verifier ->
        append_log
          (Printf.sprintf "STEP exchange code=%s redirect=%s verifier=%s"
             code redirect_uri verifier);
        exchange);
  }

(* ---------- HTTP response builders ---------- *)

let head ?(status = 200) ?(content_type = "application/json") ?session
    ?(extra = []) () =
  let reason =
    match status with
    | 200 -> "OK"
    | 202 -> "Accepted"
    | 400 -> "Bad Request"
    | 401 -> "Unauthorized"
    | 403 -> "Forbidden"
    | 404 -> "Not Found"
    | 405 -> "Method Not Allowed"
    | 410 -> "Gone"
    | 500 -> "Internal Server Error"
    | 501 -> "Not Implemented"
    | 503 -> "Service Unavailable"
    | _ -> "Status"
  in
  Printf.sprintf "HTTP/1.1 %d %s\r\ncontent-type: %s\r\n%s%s\r\n" status reason
    content_type
    (match session with
     | Some id -> "mcp-session-id: " ^ id ^ "\r\n"
     | None -> "")
    (extra
    |> List.map (fun (name, value) -> name ^ ": " ^ value ^ "\r\n")
    |> String.concat "")

let resp_json ?status ?session ?extra body =
  P.response [ P.chunk 0 (head ?status ?session ?extra () ^ body) ]

let resp_json_chunks ?status ?session ?extra chunks =
  match chunks with
  | [] -> resp_json ?status ?session ?extra ""
  | (delay, first) :: rest ->
      P.response
        (P.chunk delay (head ?status ?session ?extra () ^ first)
        :: List.map (fun (delay, data) -> P.chunk delay data) rest)

let sse_event ?(delay = 0) ?wait_for json =
  P.chunk ?wait_for delay ("data: " ^ json ^ "\n\n")

let resp_sse ?status ?session ?extra ?(hang = false) events =
  P.response ~hang
    (P.chunk 0 (head ?status ?session ?extra ~content_type:"text/event-stream" ())
    :: events)

let rpc_result id result =
  Printf.sprintf "{\"jsonrpc\":\"2.0\",\"id\":%d,\"result\":%s}" id result

let rpc_error id code message =
  Printf.sprintf
    "{\"jsonrpc\":\"2.0\",\"id\":%d,\"error\":{\"code\":%d,\"message\":\"%s\"}}"
    id code message

let notification method_name params =
  Printf.sprintf "{\"jsonrpc\":\"2.0\",\"method\":\"%s\",\"params\":%s}"
    method_name params

let server_request id method_name params =
  Printf.sprintf "{\"jsonrpc\":\"2.0\",\"id\":%d,\"method\":\"%s\",\"params\":%s}"
    id method_name params

(* ---------- config / connect builders ---------- *)

let timeout ?startup ?catalog ?execution () : Mcp.timeout =
  { Mcp.startup; catalog; execution }

let remote ?headers ?(oauth = Mcp.Oauth_default) ?identity ?disabled ?codemode
    ?timeout:timeout_value ?protocol url : Mcp.remote =
  {
    Mcp.url;
    headers;
    oauth;
    identity;
    disabled;
    codemode;
    timeout = timeout_value;
    protocol;
    pool = None;
  }

let url = "https://example.com/mcp"

let connect ?(version = "1.2.3") ?(provider_kind = 0) ?(elicitation = false)
    ?(events = true) ?(skills = true) ?(apps = false) ?(roots = true)
    ?global_timeout config =
  R.connect_remote_ex ~version ~provider:(make_provider provider_kind)
    ?elicitation:(if elicitation then Some (make_elicitation ()) else None)
    ~on_tools_changed:(callback "tools")
    ~on_prompts_changed:(callback "prompts")
    ~on_resources_changed:(callback "resources")
    ~on_session_expired:(callback "session_expired") ~events ~skills ~apps
    ~roots ~directory:"/work/proj" ~name:"srv" ~global_timeout config

let render_connect = function
  | Ok (client : R.client) ->
      Printf.sprintf "CONNECT ok modern=%s proto=%s session=%s title=%s \
                      instructions=%s"
        (bool_render client.modern)
        (opt_render client.protocol_version)
        (opt_render client.session_id)
        (opt_render (R.server_title client))
        (opt_render (R.instructions client))
  | Error (failure : R.connect_error) ->
      Printf.sprintf "CONNECT err refusal=%s %s"
        (refusal_render failure.refusal) (err_render failure.error)

let render_tool (tool : Mcp.tool) =
  Printf.sprintf
    "TOOL server=%s name=%s title=%s desc=%s codemode=%s input=%s output=%s \
     ann=%s meta=%s"
    tool.server tool.name (opt_render tool.title)
    (opt_render tool.description) (bool_render tool.codemode)
    (Json.to_string tool.input_schema) (opt_json tool.output_schema)
    (opt_json tool.annotations) (opt_json tool.meta)

let render_content = function
  | Mcp.Text text -> "text:" ^ esc text
  | Mcp.Media { data; mime_type; uri } ->
      Printf.sprintf "media:%s,%s,%s" (esc data) (esc mime_type)
        (opt_render uri)

let render_call (result : Mcp.call_result) =
  Printf.sprintf "CALL is_error=%s content=[%s] blocks=%s structured=%s meta=%s"
    (bool_render result.is_error)
    (result.content |> List.map render_content |> String.concat "|")
    (Json.to_string (Json.Array result.blocks))
    (opt_json result.structured) (opt_json result.meta)

let render_prompt (prompt : Mcp.prompt) =
  let args =
    prompt.arguments
    |> List.map (fun (arg : Mcp.prompt_argument) ->
           Printf.sprintf "%s:%s:%s:%s" arg.name (opt_render arg.title)
             (opt_render arg.description)
             (match arg.required with
              | None -> "-"
              | Some value -> "+" ^ bool_render value))
    |> String.concat "|"
  in
  Printf.sprintf "PROMPT server=%s name=%s title=%s desc=%s args=[%s] raw=%s"
    prompt.server prompt.name (opt_render prompt.title)
    (opt_render prompt.description) args (Json.to_string prompt.raw)

let render_resource (resource : Mcp.resource) =
  Printf.sprintf "RESOURCE server=%s name=%s uri=%s title=%s desc=%s mime=%s \
                  raw=%s"
    resource.server resource.name resource.uri (opt_render resource.title)
    (opt_render resource.description) (opt_render resource.mime_type)
    (Json.to_string resource.raw)

let render_template (template : Mcp.resource_template) =
  Printf.sprintf "TEMPLATE server=%s name=%s uri_template=%s title=%s desc=%s \
                  mime=%s raw=%s"
    template.server template.name template.uri_template
    (opt_render template.title) (opt_render template.description)
    (opt_render template.mime_type) (Json.to_string template.raw)

let render_part = function
  | Mcp.Resource_text { uri; text; mime_type; meta } ->
      Printf.sprintf "text uri=%s text=%s mime=%s meta=%s" uri (esc text)
        (opt_render mime_type) (opt_json meta)
  | Mcp.Resource_blob { uri; blob; mime_type; meta } ->
      Printf.sprintf "blob uri=%s blob=%s mime=%s meta=%s" uri (esc blob)
        (opt_render mime_type) (opt_json meta)

let render_event_type (event_type : Mcp.event_type) =
  Printf.sprintf "EVENTTYPE name=%s desc=%s delivery=[%s] input=%s payload=%s"
    event_type.name (opt_render event_type.description)
    (String.concat "," event_type.delivery)
    (Json.to_string event_type.input_schema)
    (Json.to_string event_type.payload_schema)

let render_skill (skill : Mcp.skill) =
  let resources =
    match skill.resources with
    | `Dynamic -> "dynamic"
    | `Files files ->
        "files["
        ^ (files
          |> List.map (fun (file : Mcp.skill_file_entry) ->
                 Printf.sprintf "%s,%s,%d" file.uri file.digest file.size)
          |> String.concat "|")
        ^ "]"
  in
  Printf.sprintf "SKILL uri=%s frontmatter=%s resources=%s raw=%s" skill.uri
    (Json.to_string skill.frontmatter) resources (Json.to_string skill.raw)

let render_credential value =
  "CRED " ^ Json.to_string (Credential.value_to_json value)

(* ---------- part 1: pure helpers ---------- *)

let parse_json text =
  match Json.parse text with Ok value -> value | Error _ -> Json.Null

let render_challenge (challenge : R.challenge) =
  Printf.sprintf "CHALLENGE rm=%s scope=%s"
    (opt_render challenge.resource_metadata_url)
    (opt_render challenge.scope)

let render_str_result = function
  | Ok value -> "OK " ^ esc value
  | Error message -> "ERRSTR " ^ esc message

let render_unit_str = function
  | Ok () -> "OK unit"
  | Error message -> "ERRSTR " ^ esc message

let render_url_parts = function
  | None -> "URL none"
  | Some (parts : R.url_parts) ->
      Printf.sprintf "URL scheme=%s authority=%s path=%s query=%s" parts.scheme
        parts.authority parts.path (opt_render parts.query)

let render_server_metadata = function
  | None -> "SMETA none"
  | Some (metadata : R.server_metadata) ->
      Printf.sprintf
        "SMETA issuer=%s authz=%s token=%s reg=%s scopes=[%s] authmethods=[%s] \
         cimd=%s"
        (opt_render metadata.issuer)
        (opt_render metadata.authorization_endpoint)
        (opt_render metadata.token_endpoint)
        (opt_render metadata.registration_endpoint)
        (String.concat "," metadata.scopes_supported)
        (String.concat "," metadata.token_endpoint_auth_methods_supported)
        (bool_render metadata.client_id_metadata_document_supported)

let render_resource_metadata = function
  | None -> "RMETA none"
  | Some (metadata : R.resource_metadata) ->
      Printf.sprintf "RMETA resource=%s servers=[%s] scopes=[%s]"
        (opt_render metadata.resource)
        (String.concat "," metadata.authorization_servers)
        (String.concat "," metadata.scopes_supported)

let render_client_information = function
  | None -> "CINFO none"
  | Some (info : R.client_information) ->
      Printf.sprintf "CINFO id=%s secret=%s redirects=%s raw=%s" info.client_id
        (opt_render info.client_secret)
        (match info.redirect_uris with
         | None -> "-"
         | Some uris -> "+[" ^ String.concat "," uris ^ "]")
        (Json.to_string info.raw)

let render_callback = function
  | R.Callback_wait -> "CB wait"
  | R.Callback_cancelled -> "CB cancelled"
  | R.Callback_error message -> "CB error " ^ esc message
  | R.Callback_code { code; iss; host } ->
      Printf.sprintf "CB code=%s iss=%s host=%s" (esc code) (opt_render iss)
        (opt_render host)

let render_tokens = function
  | Error message -> "TOKENS err " ^ esc message
  | Ok (tokens : R.tokens) ->
      Printf.sprintf "TOKENS access=%s type=%s expires=%s refresh=%s scope=%s \
                      issuer=%s"
        tokens.access_token (opt_render tokens.token_type)
        (opt_i64 tokens.expires_in) (opt_render tokens.refresh_token)
        (opt_render tokens.scope) (opt_render tokens.issuer)

let render_pairs pairs =
  pairs
  |> List.map (fun (key, value) -> key ^ "=" ^ esc value)
  |> String.concat "&"

let part_pure_www () =
  print_line "== pure www";
  let cases =
    [
      "Bearer resource_metadata=\"https://example.com/.well-known/oauth-protected-resource\", scope=\"read write\"";
      "Bearer scope=read";
      "Bearer realm=\"mcp\"";
      "bearer RESOURCE_METADATA=\"https://a/b\"";
      "Bearer resource_metadata = \"https://x/y\" , scope = \"s1\"";
      "Bearer resource_metadata=\"https://x/\\\"q\\\"\"";
      "Bearer";
      "";
      "Basic realm=\"x\"";
      "Bearer scope=\"\"";
      "Bearer unknown=zzz, scope=read";
      "Bearer resource_metadata=unquoted";
      "  Bearer   scope = \" spaced \"  ";
      "Bearer scope=\"a,b\"";
    ]
  in
  List.iter
    (fun value ->
      print_line (render_challenge (R.parse_www_authenticate value)))
    cases;
  print_line
    (render_challenge
       (R.challenge_of_headers
          [ ("www-authenticate", "Bearer scope=\"x\""); ("x-a", "1") ]));
  print_line (render_challenge (R.challenge_of_headers []));
  print_line
    (render_challenge
       (R.challenge_of_headers [ ("WWW-Authenticate", "Bearer scope=\"y\"") ]))

let part_pure_errors () =
  print_line "== pure errors";
  let errors =
    [
      R.Needs_auth
        {
          server = "srv";
          message = R.requires_authorization url;
          challenge =
            {
              resource_metadata_url = Some "https://example.com/rm";
              scope = Some "read";
            };
        };
      R.Needs_auth
        { server = "srv"; message = "custom"; challenge = R.parse_www_authenticate "" };
      R.Session_expired { server = "srv" };
      R.Request_interrupted { server = "srv" };
      R.Reply_lost { server = "srv" };
      R.Http { status = 404; message = "gone" };
      R.Http { status = 500; message = "" };
      R.Rpc "plain rpc";
      R.Rpc_code { code = -32601; message = "method missing" };
      R.Transport "socket closed";
    ]
  in
  List.iter
    (fun error ->
      print_line (err_render error);
      print_line
        (Printf.sprintf "STATUS %s"
           (match R.status_of_error error with
            | Mcp.Connected -> "connected"
            | Mcp.Pending -> "pending"
            | Mcp.Disabled -> "disabled"
            | Mcp.Failed message -> "failed " ^ esc message
            | Mcp.Needs_auth message -> "needs_auth " ^ esc message));
      print_line
        (Printf.sprintf "REFUSAL %s TRANSIENT %s"
           (refusal_render (R.refusal_of_error error))
           (bool_render (R.is_transient error))))
    errors;
  List.iter
    (fun status ->
      let error = R.Http { status; message = "m" } in
      print_line
        (Printf.sprintf "HTTPMATRIX %d refusal=%s transient=%s" status
           (refusal_render (R.refusal_of_error error))
           (bool_render (R.is_transient error))))
    [ 200; 400; 401; 403; 404; 408; 410; 429; 499; 500; 501; 502; 503 ];
  print_line (esc (R.identity_refused ~server:"srv" ~identity:"corp"));
  print_line (esc (R.requires_authorization "https://h/x"))

let part_pure_url () =
  print_line "== pure url";
  let cases =
    [
      "https://example.com/mcp";
      "https://example.com:8443/mcp?x=1#frag";
      "http://user@host/path";
      "https://example.com";
      "https://example.com/";
      "https://example.com/mcp?";
      "ftp://files.example.com/a/b";
      "example.com/mcp";
      "https:///path";
      "://x";
      "";
      "https://[::1]:8080/mcp";
      "https://example.com/a b";
      "HTTPS://EXAMPLE.COM/MCP";
      "https://example.com/mcp?codemode=true&x=1";
    ]
  in
  List.iter
    (fun value ->
      print_line (render_url_parts (R.parse_url value));
      match R.parse_url value with
      | Some parts ->
          print_line
            (Printf.sprintf "ORIGIN %s HOST %s REJECTS %s" (R.origin_of parts)
               (R.hostname_of parts.authority)
               (bool_render (R.rejects_unknown_query (R.hostname_of parts.authority))))
      | None -> print_line "ORIGIN - HOST - REJECTS -")
    cases;
  List.iter
    (fun (codemode, value) ->
      print_line
        (Printf.sprintf "DIAL %s %s -> %s"
           (match codemode with
            | None -> "none"
            | Some true -> "true"
            | Some false -> "false")
           value
           (opt_render (R.dial_url ~codemode value))))
    [
      (None, url);
      (Some true, url);
      (Some false, url);
      (Some false, "https://example.com/mcp?x=1");
      (Some false, "https://example.com/mcp#frag");
      (Some false, "https://api.githubcopilot.com/mcp");
      (Some false, "https://mcp.linear.app/mcp");
      (Some false, "https://example.com/mcp?codemode=false");
      (Some false, "not a url");
    ];
  List.iter
    (fun (resource, configured) ->
      print_line
        (Printf.sprintf "WDIAL %s | %s -> %s" resource configured
           (esc (R.without_dial_params ~resource ~configured))))
    [
      ("https://example.com/mcp?codemode=false", url);
      ("https://example.com/mcp?codemode=false&x=1", url);
      ("https://example.com/mcp", url);
      ("https://example.com/other?codemode=false", url);
      ("https://example.com/mcp?x=1&codemode=false", "https://example.com/mcp?x=1");
    ];
  List.iter
    (fun value ->
      print_line
        (Printf.sprintf "STRIP %s -> %s PRM %s" (esc value)
           (esc (R.strip_trailing_slash value))
           (opt_render (R.protected_resource_metadata_url value))))
    [
      "https://example.com/mcp";
      "https://example.com/mcp/";
      "https://example.com/";
      "https://example.com";
      "https://example.com/a/b//";
      "junk";
    ];
  List.iter
    (fun issuer ->
      print_line
        (Printf.sprintf "ASMETA %s -> [%s]" issuer
           (String.concat "|" (R.authorization_server_metadata_urls issuer))))
    [
      "https://auth.example.com";
      "https://auth.example.com/";
      "https://auth.example.com/tenant";
      "https://auth.example.com/tenant/";
      "junk";
    ];
  List.iter
    (fun (configured, published) ->
      print_line
        (Printf.sprintf "SELECT %s %s -> %s" configured
           (opt_render published)
           (render_str_result (R.select_resource ~configured ~published))))
    [
      (url, None);
      (url, Some url);
      (url, Some "https://example.com");
      (url, Some "https://example.com/mcp/sub");
      (url, Some "https://other.example.com/mcp");
      (url ^ "#frag", None);
      (url, Some "https://example.com/mcp?codemode=false");
      ("https://example.com/mcp2", Some "https://example.com/mcp");
    ]

let part_pure_encode () =
  print_line "== pure encode";
  List.iter
    (fun value -> print_line ("URLENC " ^ esc (R.url_encode value)))
    [ "abc XYZ"; "a+b&c=d"; "caf\xc3\xa9"; "~!*'()"; ""; "a/b?c#d" ];
  print_line
    ("FORMENC "
    ^ esc (R.form_encode [ ("a b", "x+y"); ("k", ""); ("sym", "&=") ]));
  List.iter
    (fun value ->
      print_line
        (Printf.sprintf "QP %s -> [%s]" (esc value)
           (render_pairs (R.query_params value))))
    [
      "https://h/p?a=1&b=2";
      "https://h/p?a";
      "https://h/p?=v&a=";
      "https://h/p";
      "https://h/p?a=1&&b=2";
      "junk";
    ];
  List.iter
    (fun value ->
      print_line
        (Printf.sprintf "PCT %s -> %s" (esc value)
           (esc (R.percent_decode value))))
    [ "a%20b"; "%41%42"; "%zz"; "%4"; "a+b"; "%c3%a9"; "100%"; "" ];
  List.iter
    (fun value ->
      print_line ("B64URL " ^ esc (R.base64url value));
      print_line ("B64 " ^ esc (R.base64_encode value));
      print_line ("SHA256 " ^ esc (R.sha256 value));
      print_line ("CHALLENGE " ^ R.code_challenge value))
    [
      "";
      "f";
      "fo";
      "foo";
      "foob";
      "fooba";
      "foobar";
      "hello?";
      "\xfb\xff\xfe";
      "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk";
      String.make 100 'a';
    ];
  let state = R.new_state () in
  let verifier = R.new_code_verifier () in
  let charset_ok text =
    String.for_all
      (fun c ->
        (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || c = '-' || c = '_')
      text
  in
  print_line
    (Printf.sprintf "STATE len=%d charset=%s challenge_match=%s"
       (String.length state) (bool_render (charset_ok state))
       (bool_render (R.code_challenge verifier <> "")));
  print_line
    (Printf.sprintf "VERIFIER len=%d charset=%s challenge_match=%s"
       (String.length verifier) (bool_render (charset_ok verifier))
       (bool_render (R.code_challenge verifier = R.base64url (R.sha256 verifier))))

let part_pure_oauth () =
  print_line "== pure oauth";
  let smeta_cases =
    [
      "{\"issuer\":\"https://auth.example.com\",\"authorization_endpoint\":\"https://auth.example.com/authorize\",\"token_endpoint\":\"https://auth.example.com/token\",\"registration_endpoint\":\"https://auth.example.com/register\",\"scopes_supported\":[\"read\",\"write\"],\"grant_types_supported\":[\"authorization_code\"],\"token_endpoint_auth_methods_supported\":[\"none\",\"client_secret_post\"],\"client_id_metadata_document_supported\":true}";
      "{\"issuer\":\"https://auth.example.com/\"}";
      "{\"authorization_endpoint\":5,\"scopes_supported\":\"read\",\"grant_types_supported\":[1,\"x\"],\"client_id_metadata_document_supported\":\"yes\"}";
      "{}";
      "[]";
      "\"text\"";
      "{\"issuer\":\"\",\"token_endpoint\":\"\"}";
    ]
  in
  List.iter
    (fun text -> print_line (render_server_metadata (R.decode_server_metadata (parse_json text))))
    smeta_cases;
  let issuer_cases =
    [
      ("https://auth.example.com", "{\"issuer\":\"https://auth.example.com\"}");
      ("https://auth.example.com", "{\"issuer\":\"https://auth.example.com/\"}");
      ("https://auth.example.com/", "{\"issuer\":\"https://auth.example.com\"}");
      ("https://auth.example.com", "{\"issuer\":\"https://other.example.com\"}");
      ("https://auth.example.com", "{}");
      ("https://auth.example.com/tenant", "{\"issuer\":\"https://auth.example.com/tenant\"}");
      ("https://auth.example.com", "{\"issuer\":\"HTTPS://AUTH.EXAMPLE.COM\"}");
    ]
  in
  List.iter
    (fun (expected, text) ->
      let metadata = R.decode_server_metadata (parse_json text) in
      print_line
        (Printf.sprintf "ISSUER %s %s -> matches=%s validate=%s" expected text
           (bool_render
              (match metadata with
               | Some metadata -> (
                   match metadata.issuer with
                   | Some received -> R.issuer_matches ~expected ~received
                   | None -> false)
               | None -> false))
           (match metadata with
            | Some metadata -> render_unit_str (R.validate_metadata_issuer ~expected metadata)
            | None -> "-")))
    issuer_cases;
  List.iter
    (fun value ->
      print_line
        (Printf.sprintf "NORMISSUER %s -> %s" (esc value)
           (esc (R.normalize_expected_issuer value))))
    [
      "https://auth.example.com";
      "https://auth.example.com/";
      "https://auth.example.com//";
      "https://auth.example.com/tenant/";
      "";
      "/";
    ];
  let rmeta_cases =
    [
      "{\"resource\":\"https://example.com/mcp\",\"authorization_servers\":[\"https://auth.example.com\"],\"scopes_supported\":[\"read\"]}";
      "{\"authorization_servers\":[]}";
      "{\"resource\":5,\"authorization_servers\":\"x\",\"scopes_supported\":[1]}";
      "{}";
      "42";
    ]
  in
  List.iter
    (fun text -> print_line (render_resource_metadata (R.decode_resource_metadata (parse_json text))))
    rmeta_cases;
  let cimd_metadata =
    R.decode_server_metadata
      (parse_json
         "{\"client_id_metadata_document_supported\":true,\"token_endpoint_auth_methods_supported\":[\"none\"]}")
  in
  let plain_metadata =
    R.decode_server_metadata
      (parse_json "{\"token_endpoint_auth_methods_supported\":[\"client_secret_post\"]}")
  in
  let oauth_config client_id redirect_uri : Mcp.oauth_setting =
    Mcp.Oauth_config
      {
        Mcp.client_id;
        client_secret = None;
        scope = None;
        callback_port = None;
        redirect_uri;
        auth_server_metadata_url = None;
      }
  in
  List.iter
    (fun (label, oauth, metadata) ->
      print_line
        (Printf.sprintf "REGKIND %s -> %s" label
           (match R.registration_kind ~oauth ~metadata with
            | `Static -> "static"
            | `Cimd -> "cimd"
            | `Dynamic -> "dynamic")))
    [
      ("default-cimd", Mcp.Oauth_default, cimd_metadata);
      ("default-plain", Mcp.Oauth_default, plain_metadata);
      ("default-none", Mcp.Oauth_default, None);
      ("disabled-cimd", Mcp.Oauth_disabled, cimd_metadata);
      ("static", oauth_config (Some "cid") None, cimd_metadata);
      ("redirect", oauth_config None (Some "http://127.0.0.1:9/cb"), cimd_metadata);
      ("static-empty", oauth_config (Some "") None, plain_metadata);
    ];
  List.iter
    (fun (redirect_uris, scope, has_secret) ->
      print_line
        (Printf.sprintf "CMETA -> %s"
           (Json.to_string (R.client_metadata ~redirect_uris ~scope ~has_secret))))
    [
      ([ "http://127.0.0.1:8080/callback" ], Some "read write", false);
      ([ "http://localhost:9/cb"; "http://[::1]:9/cb" ], None, true);
      ([], Some "", false);
    ];
  let cinfo_cases =
    [
      "{\"client_id\":\"cid-1\",\"client_secret\":\"s3cr3t\",\"redirect_uris\":[\"http://127.0.0.1/cb\"]}";
      "{\"client_id\":\"cid-2\"}";
      "{\"client_id\":\"\"}";
      "{\"client_secret\":\"x\"}";
      "{\"client_id\":7}";
      "\"x\"";
    ]
  in
  List.iter
    (fun text -> print_line (render_client_information (R.decode_client_information (parse_json text))))
    cinfo_cases;
  let client_with_redirects uris =
    R.decode_client_information
      (parse_json
         (Printf.sprintf "{\"client_id\":\"c\",\"redirect_uris\":[%s]}"
            (String.concat "," (List.map (fun u -> "\"" ^ u ^ "\"") uris))))
  in
  List.iter
    (fun (registered, wanted) ->
      print_line
        (Printf.sprintf "COVERS [%s] [%s] -> %s" (String.concat "," registered)
           (String.concat "," wanted)
           (match client_with_redirects registered with
            | Some info -> bool_render (R.covers_redirects info wanted)
            | None -> "-")))
    [
      ([ "http://127.0.0.1/cb" ], [ "http://127.0.0.1/cb" ]);
      ([ "http://127.0.0.1/cb" ], [ "http://localhost/cb" ]);
      ([ "http://127.0.0.1/cb"; "http://localhost/cb" ], [ "http://localhost/cb" ]);
      ([], [ "http://127.0.0.1/cb" ]);
      ([ "http://127.0.0.1/cb" ], []);
    ];
  print_line
    (Printf.sprintf "LOOPBACK -> [%s]"
       (String.concat "|" (R.loopback_redirects ~port:8080 ~path:"/callback")));
  print_line
    (Printf.sprintf "LOOPBACK -> [%s]"
       (String.concat "|" (R.loopback_redirects ~port:0 ~path:"cb")));
  print_line
    (Printf.sprintf "AUTHURL -> %s"
       (R.authorization_url ~endpoint:"https://auth.example.com/authorize"
          ~client_id:"cid 1" ~redirect_uri:"http://127.0.0.1:8080/callback"
          ~scope:(Some "read write") ~state:"st-1" ~verifier:"ver-1"
          ~resource:(Some url)));
  print_line
    (Printf.sprintf "AUTHURL -> %s"
       (R.authorization_url
          ~endpoint:"https://auth.example.com/authorize?prompt=consent"
          ~client_id:"cid" ~redirect_uri:"http://localhost/cb" ~scope:None
          ~state:"s" ~verifier:"v" ~resource:None));
  List.iter
    (fun (server_url, auth_url) ->
      print_line
        (Printf.sprintf "PREPARE %s %s -> %s" server_url auth_url
           (render_str_result (R.prepare_authorization_url ~server_url auth_url))))
    [
      (url, "https://auth.example.com/authorize?x=1");
      ("https://example.com/mcp?codemode=false", "https://auth.example.com/authorize");
      ("not a url", "https://auth.example.com/authorize");
      (url, "not a url");
      (url, "https://auth.example.com/authorize?resource=https%3A%2F%2Fexample.com%2Fmcp");
    ]

let part_pure_callback_tokens () =
  print_line "== pure callback tokens";
  let callback_cases =
    [
      ("st-1", "127.0.0.1:8080", "http://127.0.0.1:8080/callback?code=abc&state=st-1");
      ("st-1", "127.0.0.1:8080", "http://127.0.0.1:8080/callback?code=abc&state=wrong");
      ("st-1", "127.0.0.1:8080", "http://127.0.0.1:8080/callback?state=st-1");
      ("st-1", "127.0.0.1:8080", "http://127.0.0.1:8080/callback?error=access_denied&error_description=Nope&state=st-1");
      ("st-1", "127.0.0.1:8080", "http://127.0.0.1:8080/callback?error=server_error&state=st-1");
      ("st-1", "127.0.0.1:8080", "http://127.0.0.1:8080/other?code=abc&state=st-1");
      ("st-1", "localhost:8080", "http://127.0.0.1:8080/callback?code=abc&state=st-1");
      ("st-1", "127.0.0.1:8080", "http://127.0.0.1:8080/callback?code=a%20b&state=st-1&iss=https%3A%2F%2Fauth.example.com");
      ("st-1", "127.0.0.1:8080", "junk");
      ("", "127.0.0.1:8080", "http://127.0.0.1:8080/callback?code=abc");
    ]
  in
  List.iter
    (fun (state, host, callback_url) ->
      print_line
        (Printf.sprintf "CALLBACK %s -> %s" callback_url
           (render_callback (R.parse_callback ~state ~host:(Some host) callback_url))))
    callback_cases;
  let tokens_cases =
    [
      "{\"access_token\":\"at-1\",\"token_type\":\"Bearer\",\"expires_in\":3600,\"refresh_token\":\"rt-1\",\"scope\":\"read\",\"iss\":\"https://auth.example.com\"}";
      "{\"access_token\":\"at-2\"}";
      "{\"access_token\":\"\",\"expires_in\":0}";
      "{\"access_token\":\"at-3\",\"expires_in\":\"3600\"}";
      "{\"access_token\":\"at-4\",\"expires_in\":-5,\"refresh_token\":\"\"}";
      "{\"token_type\":\"Bearer\"}";
      "\"x\"";
      "{\"access_token\":\"at-5\",\"issuer\":\"https://i.example.com\"}";
    ]
  in
  List.iter
    (fun text -> print_line (render_tokens (R.decode_tokens (parse_json text))))
    tokens_cases;
  List.iter
    (fun name ->
      print_line
        (Printf.sprintf "AUTHMETHOD %s -> %s" name
           (match R.token_auth_method_of_name name with
            | Some method_ -> R.token_auth_method_name method_
            | None -> "-")))
    [ "client_secret_basic"; "client_secret_post"; "none"; "private_key_jwt"; "" ];
  let select_cases =
    [
      ([ "client_secret_basic"; "none" ], None, Some "s");
      ([ "client_secret_post" ], None, Some "s");
      ([ "none" ], None, Some "s");
      ([], None, Some "s");
      ([ "client_secret_basic" ], Some "client_secret_post", Some "s");
      ([ "client_secret_basic" ], Some "bogus", Some "s");
      ([ "client_secret_basic" ], None, None);
      ([ "client_secret_basic" ], None, Some "");
    ]
  in
  List.iter
    (fun (supported, registered_method, client_secret) ->
      print_line
        (Printf.sprintf "SELECTAUTH -> %s"
           (R.token_auth_method_name
              (R.select_token_auth_method ~supported ~registered_method
                 ~client_secret))))
    select_cases;
  List.iter
    (fun (supported, registered_method, client_secret) ->
      let headers, fields =
        R.token_client_auth ~supported ~registered_method ~client_id:"cid x"
          ~client_secret
      in
      print_line
        (Printf.sprintf "CLIENTAUTH headers=[%s] fields=[%s]"
           (render_pairs headers) (render_pairs fields)))
    select_cases;
  let client_info raw =
    match R.decode_client_information (parse_json raw) with
    | Some info -> info
    | None -> assert false
  in
  List.iter
    (fun raw ->
      print_line
        (Printf.sprintf "REGMETHOD -> %s"
           (opt_render (R.registered_token_auth_method (client_info raw)))))
    [
      "{\"client_id\":\"c\",\"token_endpoint_auth_method\":\"client_secret_basic\"}";
      "{\"client_id\":\"c\"}";
      "{\"client_id\":\"c\",\"token_endpoint_auth_method\":3}";
    ];
  List.iter
    (fun (supported, raw, fields) ->
      let headers, body = R.token_request ~supported ~client:(client_info raw) fields in
      print_line
        (Printf.sprintf "TOKENREQ headers=[%s] body=%s" (render_pairs headers)
           (esc body)))
    [
      ( [ "client_secret_basic" ],
        "{\"client_id\":\"cid\",\"client_secret\":\"sec ret\"}",
        [ ("grant_type", "authorization_code"); ("code", "c 1") ] );
      ( [ "client_secret_post" ],
        "{\"client_id\":\"cid\",\"client_secret\":\"s\"}",
        [ ("grant_type", "refresh_token"); ("refresh_token", "rt") ] );
      ([], "{\"client_id\":\"cid\"}", [ ("grant_type", "authorization_code") ]);
    ];
  List.iter
    (fun (grant, raw, redirect_uri, code, verifier, refresh_token, scope, resource) ->
      print_line
        (Printf.sprintf "TOKENBODY -> %s"
           (esc
              (R.token_request_body ~grant ~client:(client_info raw)
                 ~redirect_uri ~code ~verifier ~refresh_token ~scope ~resource))))
    [
      ( "authorization_code",
        "{\"client_id\":\"cid\",\"client_secret\":\"s\"}",
        Some "http://127.0.0.1/cb", Some "code1", Some "ver1", None,
        Some "read", Some url );
      ( "refresh_token", "{\"client_id\":\"cid\"}", None, None, None,
        Some "rt-9", None, None );
      ( "authorization_code", "{\"client_id\":\"cid\"}", Some "http://x/cb",
        Some "c", None, None, None, Some "https://example.com" );
    ];
  List.iter
    (fun body ->
      let error = R.parse_oauth_error body in
      print_line
        (Printf.sprintf "OAUTHERR code=%s message=%s uri=%s" error.code
           (esc error.message) (opt_render error.uri)))
    [
      "{\"error\":\"invalid_grant\",\"error_description\":\"bad code\",\"error_uri\":\"https://e/x\"}";
      "{\"error\":\"invalid_client\"}";
      "{\"error\":\"\",\"error_description\":\"x\"}";
      "{\"error_description\":\"only desc\"}";
      "<html>400</html>";
      "";
      "{\"error\":\"temporarily_unavailable\",\"error_description\":\"\"}";
    ]

let tokens_of text =
  match R.decode_tokens (parse_json text) with
  | Ok tokens -> tokens
  | Error _ -> assert false

let discovery_of as_ resource metadata =
  { R.authorization_server = as_; metadata; resource }

let part_pure_credential () =
  print_line "== pure credential";
  let now = 1700000000000 in
  let client =
    R.decode_client_information
      (parse_json "{\"client_id\":\"cid\",\"client_secret\":\"s\"}")
  in
  let discovery =
    discovery_of "https://auth.example.com" (Some "https://example.com") None
  in
  let cases =
    [
      ( "{\"access_token\":\"at\",\"token_type\":\"Bearer\",\"expires_in\":3600,\"refresh_token\":\"rt\",\"scope\":\"read\",\"iss\":\"https://auth.example.com\"}",
        client, Some discovery, Some "write" );
      ("{\"access_token\":\"at2\"}", None, None, Some "read");
      ( "{\"access_token\":\"at3\",\"expires_in\":0,\"refresh_token\":\"\"}",
        client, Some (discovery_of "https://a.example.com" None None), None );
      ( "{\"access_token\":\"at4\",\"expires_in\":60,\"scope\":\"\"}", None,
        Some discovery, Some "fallback" );
    ]
  in
  List.iter
    (fun (text, client, discovery, requested_scope) ->
      let credential =
        R.credential_of_tokens ~method_id:"oauth" ~server_url:url
          ~tokens:(tokens_of text) ~client ~discovery ~requested_scope
          ~now_ms:now
      in
      print_line (render_credential credential);
      print_line
        (Printf.sprintf "METAFIELD serverUrl=%s scope=%s missing=%s"
           (opt_json (R.metadata_field credential "serverUrl"))
           (opt_json (R.metadata_field credential "scope"))
           (opt_json (R.metadata_field credential "nope")));
      print_line
        (render_client_information (R.client_from_credential credential));
      print_line
        (Printf.sprintf "DISCFROM %s"
           (match R.discovery_from_credential credential with
            | None -> "-"
            | Some discovery ->
                Printf.sprintf "+as=%s resource=%s meta=%s"
                  discovery.authorization_server
                  (opt_render discovery.resource)
                  (match discovery.metadata with
                   | None -> "-"
                   | Some _ -> "+"))))
    cases;
  let key_credential =
    Credential.Key { key = "k"; metadata = None }
  in
  print_line
    (Printf.sprintf "METAFIELD key serverUrl=%s"
       (opt_json (R.metadata_field key_credential "serverUrl")));
  print_line (render_client_information (R.client_from_credential key_credential));
  let bad_client_credential =
    Credential.OAuth
      {
        method_id = "oauth";
        access = "at";
        refresh = "rt";
        expires = 0;
        metadata =
          Some
            [
              ("client", parse_json "{\"nope\":1}");
              ("discovery", parse_json "{\"resource\":\"r\"}");
            ];
      }
  in
  print_line
    (render_client_information (R.client_from_credential bad_client_credential));
  print_line
    (Printf.sprintf "DISCFROM bad %s"
       (match R.discovery_from_credential bad_client_credential with
        | None -> "-"
        | Some _ -> "+"));
  List.iter
    (fun code ->
      print_line
        (Printf.sprintf "REJECTED %s -> %s" code
           (bool_render (R.refresh_rejected code))))
    [ "invalid_grant"; "invalid_client"; "unauthorized_client"; "server_error"; "" ];
  let oauth_credential ~refresh ~expires ~with_discovery =
    Credential.OAuth
      {
        method_id = "oauth";
        access = "at-live";
        refresh;
        expires;
        metadata =
          Some
            (if with_discovery then
               [
                 ( "discovery",
                   parse_json
                     "{\"authorizationServer\":\"https://auth.example.com\",\"resource\":\"https://example.com/mcp\"}" );
               ]
             else []);
      }
  in
  let render_decision = function
    | R.Present token -> "present " ^ opt_render token
    | R.Refresh_ahead -> "refresh_ahead"
    | R.Needs_login -> "needs_login"
  in
  List.iter
    (fun (label, credential, spent) ->
      print_line
        (Printf.sprintf "DECISION %s -> %s" label
           (render_decision (R.token_decision ~now_ms:now ~spent credential))))
    [
      ("none", None, None);
      ("key", Some key_credential, None);
      ("fresh", Some (oauth_credential ~refresh:"rt" ~expires:(now + 3600000) ~with_discovery:true), None);
      ("due", Some (oauth_credential ~refresh:"rt" ~expires:(now + 10000) ~with_discovery:true), None);
      ("expired", Some (oauth_credential ~refresh:"rt" ~expires:(now - 1000) ~with_discovery:true), None);
      ("noexpiry", Some (oauth_credential ~refresh:"rt" ~expires:0 ~with_discovery:true), None);
      ("norefresh", Some (oauth_credential ~refresh:"" ~expires:(now + 10000) ~with_discovery:true), None);
      ("spent", Some (oauth_credential ~refresh:"rt" ~expires:(now + 10000) ~with_discovery:true), Some "rt");
      ("spent-other", Some (oauth_credential ~refresh:"rt" ~expires:(now + 10000) ~with_discovery:true), Some "other");
      ("nodisc", Some (oauth_credential ~refresh:"rt" ~expires:(now + 10000) ~with_discovery:false), None);
      ("margin-edge", Some (oauth_credential ~refresh:"rt" ~expires:(now + 30000) ~with_discovery:true), None);
      ("margin-over", Some (oauth_credential ~refresh:"rt" ~expires:(now + 30001) ~with_discovery:true), None);
    ];
  List.iter
    (fun (has_refresh, refresh_result) ->
      print_line
        (Printf.sprintf "UNAUTHOUTCOME -> %s"
           (match R.unauthorized_outcome ~has_refresh ~refresh_result with
            | R.Retry_with_new_token -> "retry"
            | R.Sign_out_and_needs_auth -> "signout"
            | R.Keep_and_fail message -> "keep " ^ esc message)))
    [
      (false, Ok ());
      (false, Error "invalid_grant");
      (true, Ok ());
      (true, Error "invalid_grant");
      (true, Error "invalid_client");
      (true, Error "unauthorized_client");
      (true, Error "server_error");
      (true, Error "");
    ]

let part_pure_authorize () =
  print_line "== pure authorize";
  let now = 1700000000000 in
  let metadata =
    R.decode_server_metadata
      (parse_json
         "{\"issuer\":\"https://auth.example.com\",\"authorization_endpoint\":\"https://auth.example.com/oauth/authorize\"}")
  in
  let discovery = discovery_of "https://auth.example.com" (Some url) metadata in
  let client =
    match
      R.decode_client_information
        (parse_json "{\"client_id\":\"cid-9\",\"client_secret\":\"sec\"}")
    with
    | Some info -> info
    | None -> assert false
  in
  let tokens = tokens_of "{\"access_token\":\"at-9\",\"expires_in\":120,\"refresh_token\":\"rt-9\"}" in
  let run label steps =
    reset [];
    let outcome =
      R.run_authorize ~name:"srv" ~server_url:url ~method_id:"oauth"
        ~scope:(Some "read") ~redirect_uri:"http://127.0.0.1:8080/callback"
        ~state:"st-9" ~verifier:"ver-9" ~now_ms:now steps
    in
    drain ();
    print_line
      (Printf.sprintf "AUTHORIZE %s -> %s" label
         (match outcome with
          | Ok result ->
              Printf.sprintf "ok url=%s instructions=%s %s" result.url
                (esc result.instructions)
                (render_credential result.credential)
          | Error message -> "err " ^ esc message))
  in
  run "success"
    (make_steps ~discover:(Ok discovery) ~register:(Ok client)
       ~open_url:(Ok ())
       ~callbacks:
         [
           Ok R.Callback_wait;
           Ok (R.Callback_code { code = "code-9"; iss = None; host = Some "127.0.0.1:8080" });
         ]
       ~exchange:(Ok tokens));
  run "discover-err"
    (make_steps ~discover:(Error "discovery failed") ~register:(Ok client)
       ~open_url:(Ok ()) ~callbacks:[] ~exchange:(Ok tokens));
  run "register-err"
    (make_steps ~discover:(Ok discovery) ~register:(Error "registration denied")
       ~open_url:(Ok ()) ~callbacks:[] ~exchange:(Ok tokens));
  run "open-err"
    (make_steps ~discover:(Ok discovery) ~register:(Ok client)
       ~open_url:(Error "no browser") ~callbacks:[] ~exchange:(Ok tokens));
  run "cancelled"
    (make_steps ~discover:(Ok discovery) ~register:(Ok client)
       ~open_url:(Ok ()) ~callbacks:[ Ok R.Callback_cancelled ]
       ~exchange:(Ok tokens));
  run "callback-err"
    (make_steps ~discover:(Ok discovery) ~register:(Ok client)
       ~open_url:(Ok ())
       ~callbacks:[ Ok (R.Callback_error "denied by user") ]
       ~exchange:(Ok tokens));
  run "callback-step-err"
    (make_steps ~discover:(Ok discovery) ~register:(Ok client)
       ~open_url:(Ok ()) ~callbacks:[ Error "listener died" ]
       ~exchange:(Ok tokens));
  run "exchange-err"
    (make_steps ~discover:(Ok discovery) ~register:(Ok client)
       ~open_url:(Ok ())
       ~callbacks:
         [ Ok (R.Callback_code { code = "c"; iss = Some "https://auth.example.com"; host = None }) ]
       ~exchange:(Error "invalid_grant"));
  let fallback_discovery =
    discovery_of "https://auth.example.com" (Some "https://other.example.com/mcp") None
  in
  run "resource-mismatch"
    (make_steps ~discover:(Ok fallback_discovery) ~register:(Ok client)
       ~open_url:(Ok ())
       ~callbacks:
         [ Ok (R.Callback_code { code = "c2"; iss = None; host = None }) ]
       ~exchange:(Ok tokens))

let part_pure_auth_text () =
  print_line "== pure auth text";
  print_line (esc R.auth_intro);
  print_line (esc R.auth_no_servers);
  print_line (esc R.auth_example_info);
  print_line (esc (R.auth_not_found "srv"));
  print_line (esc (R.auth_not_oauth_capable "srv"));
  print_line (esc (R.auth_expired "srv"));
  print_line (esc (R.auth_already_valid "srv"));
  print_line (esc R.auth_pass_name);
  print_line (esc (R.logout_no_credentials "srv"));
  print_line (esc (R.logout_removed "srv"));
  print_line (esc (R.authorize_instructions "srv"));
  List.iter
    (fun status ->
      print_line
        (Printf.sprintf "HINT -> %s" (opt_render (R.status_hint status))))
    [
      Mcp.Connected;
      Mcp.Pending;
      Mcp.Disabled;
      Mcp.Failed "boom";
      Mcp.Needs_auth "login";
    ];
  let choices =
    R.auth_choices
      [
        ("zeta", "int-z", true, (Mcp.Connected, true));
        ("alpha", "int-b", true, (Mcp.Needs_auth "x", false));
        ("alpha", "int-a", true, (Mcp.Failed "x", false));
        ("mid", "int-m", false, (Mcp.Connected, true));
        ("beta", "int-c", true, (Mcp.Disabled, false));
        ("gamma", "int-g", true, (Mcp.Pending, false));
      ]
  in
  List.iter
    (fun (choice : R.auth_choice) ->
      print_line
        (Printf.sprintf "CHOICE id=%s label=%s connected=%s hint=%s"
           choice.integration_id choice.label (bool_render choice.connected)
           (opt_render choice.hint)))
    choices

let part_pure_retrying () =
  print_line "== pure retrying";
  let run label timeout_ms script =
    let queue = ref script in
    let attempts = ref 0 in
    let outcome =
      R.retrying ~timeout_ms (fun () ->
          incr attempts;
          match !queue with
          | [] -> Error (R.Transport "unscripted retry operation")
          | step :: rest ->
              queue := rest;
              step)
    in
    print_line
      (Printf.sprintf "RETRY %s attempts=%d -> %s" label !attempts
         (match outcome with
          | Ok value -> "ok " ^ esc value
          | Error error -> err_render error))
  in
  run "immediate" 5000 [ Ok "v1" ];
  run "transient-then-ok" 5000
    [ Error (R.Http { status = 503; message = "busy" }); Ok "v2" ];
  run "nontransient" 5000 [ Error (R.Http { status = 400; message = "bad" }) ];
  run "exhaust" 5000
    [
      Error (R.Transport "down");
      Error (R.Transport "down");
      Error (R.Transport "down");
      Ok "late";
    ];
  run "deadline-cut" 100 [ Error (R.Transport "down"); Ok "late" ];
  run "501-not-transient" 5000 [ Error (R.Http { status = 501; message = "no" }) ]

let part_pure_messages () =
  print_line "== pure messages";
  let run label (response : R.http_response) =
    let outcome =
      try
        Ok
          (R.messages_of_response response
          |> List.map Json.to_string |> String.concat "|")
      with
      | Stream.Framing_error message -> Error message
      | Failure message -> Error message
    in
    print_line
      (Printf.sprintf "MESSAGES %s -> %s" label
         (match outcome with
          | Ok text -> "[" ^ text ^ "]"
          | Error message -> "RAISED " ^ esc message))
  in
  run "json" { R.status = 200; headers = [ ("content-type", "application/json") ]; body = "{\"a\":1}" };
  run "json-spaces" { R.status = 200; headers = []; body = "  [1,2]  " };
  run "invalid" { R.status = 200; headers = []; body = "not json" };
  run "empty" { R.status = 202; headers = []; body = "" };
  run "sse"
    {
      R.status = 200;
      headers = [ ("content-type", "text/event-stream") ];
      body = "data: {\"a\":1}\n\ndata: {\"b\":2}\n\n";
    };
  run "sse-crlf-comments"
    {
      R.status = 200;
      headers = [ ("content-type", "Text/Event-Stream; charset=utf-8") ];
      body = ": ping\r\ndata: {\"a\":1}\r\n\r\ndata: notjson\r\n\r\n";
    };
  run "sse-multiline"
    {
      R.status = 200;
      headers = [ ("content-type", "text/event-stream") ];
      body = "data: {\"a\":\ndata: 1}\n\ndata: {\"b\":2}";
    };
  run "sse-badline"
    {
      R.status = 200;
      headers = [ ("content-type", "text/event-stream") ];
      body = "data: {\"a\":1}\nbadline-without-colon\n\n";
    };
  run "sse-oversize"
    {
      R.status = 200;
      headers = [ ("content-type", "text/event-stream") ];
      body = "data: " ^ String.make (64 * 1024 * 1024 + 1) 'x' ^ "\n\n";
    }

let part_pure_mcp () =
  print_line "== pure mcp mirrors";
  List.iter
    (fun (events, skills, apps, elicitation, roots) ->
      print_line
        (Printf.sprintf "CAPS e=%s s=%s a=%s el=%s r=%s -> %s"
           (bool_render events) (bool_render skills) (bool_render apps)
           (bool_render elicitation) (bool_render roots)
           (Json.to_string
              (Mcp.client_capabilities ~events ~skills ~apps ~elicitation
                 ~roots ()))))
    [
      (true, true, false, true, true);
      (false, false, false, false, false);
      (true, false, true, false, true);
      (false, true, true, true, false);
    ];
  List.iter
    (fun text ->
      print_line
        (Printf.sprintf "TOOLDECODE -> %s"
           (match Mcp.decode_tool ~server:"srv" ~codemode:true (parse_json text) with
            | Some tool -> render_tool tool
            | None -> "-")))
    [
      "{\"name\":\"echo\",\"title\":\"Echo\",\"description\":\"Echoes\",\"inputSchema\":{\"type\":\"object\",\"properties\":{\"msg\":{\"type\":\"string\"}},\"required\":[\"msg\"],\"additionalProperties\":false},\"outputSchema\":{\"type\":\"object\"},\"annotations\":{\"readOnlyHint\":true},\"_meta\":{\"x\":1}}";
      "{\"name\":\"bare\",\"inputSchema\":{}}";
      "{\"name\":\"\",\"inputSchema\":{}}";
      "{\"name\":\"bad\",\"inputSchema\":{\"type\":\"array\"}}";
      "{\"name\":\"bad2\",\"inputSchema\":{\"type\":\"object\",\"required\":[1]}}";
      "{\"name\":\"bad3\"}";
      "{\"name\":\"bad4\",\"inputSchema\":\"x\"}";
      "{\"name\":\"extra\",\"inputSchema\":{\"properties\":\"nope\",\"required\":\"nope\",\"custom\":[1,2]}}";
      "\"x\"";
    ];
  let header_schema =
    parse_json
      "{\"type\":\"object\",\"properties\":{\"tenant\":{\"type\":\"string\",\"x-mcp-header\":\"X-Tenant\"},\"count\":{\"type\":\"integer\",\"x-mcp-header\":\"X-Count\"},\"nested\":{\"type\":\"object\",\"properties\":{\"flag\":{\"type\":\"boolean\",\"x-mcp-header\":\"X-Flag\"}}},\"plain\":{\"type\":\"string\"}}}"
  in
  let render_header_params = function
    | Error message -> "ERRSTR " ^ esc message
    | Ok params ->
        params
        |> List.map (fun (param : Mcp.header_param) ->
               String.concat "." param.path ^ "->" ^ param.header)
        |> String.concat "|"
  in
  print_line ("HEADERPARAMS " ^ render_header_params (Mcp.header_params header_schema));
  List.iter
    (fun text ->
      print_line
        (Printf.sprintf "HEADERPARAMS %s -> %s" text
           (render_header_params (Mcp.header_params (parse_json text)))))
    [
      "{}";
      "{\"type\":\"object\"}";
      "{\"type\":\"object\",\"properties\":{\"a\":{\"x-mcp-header\":5}}}";
      "{\"type\":\"object\",\"properties\":{\"a\":{\"x-mcp-header\":\"\"}}}";
      "{\"type\":\"object\",\"properties\":{\"a\":{\"x-mcp-header\":\"Bad Header\"}}}";
      "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"x-mcp-header\":\"X-A\"}}}";
      "{\"type\":\"object\",\"properties\":{\"a\":{\"x-mcp-header\":\"X-Dup\"},\"b\":{\"x-mcp-header\":\"X-Dup\"}}}";
    ];
  (match Mcp.header_params header_schema with
   | Ok params ->
       List.iter
         (fun arguments ->
           print_line
             (Printf.sprintf "PARAMHEADERS %s -> [%s]" arguments
                (render_pairs (Mcp.param_headers params (parse_json arguments)))))
         [
           "{\"tenant\":\"acme\",\"count\":42,\"nested\":{\"flag\":true}}";
           "{\"tenant\":\"a b\",\"count\":-7,\"nested\":{\"flag\":false}}";
           "{\"count\":1.5}";
           "{}";
           "{\"tenant\":null,\"count\":\"9\",\"nested\":[]}";
           "{\"tenant\":\"caf\\u00e9\"}";
           "[]";
         ]
   | Error _ -> print_line "PARAMHEADERS -");
  List.iter
    (fun (schema, values) ->
      print_line
        (Printf.sprintf "MATCHER %s" schema);
      match Mcp.matcher (parse_json schema) with
      | None -> print_line "MATCHER none"
      | Some matches ->
          List.iter
            (fun value ->
              print_line
                (Printf.sprintf "MATCH %s -> %s" value
                   (bool_render (matches (parse_json value)))))
            values)
    [
      ( "{\"type\":\"object\",\"properties\":{\"n\":{\"type\":\"integer\"},\"s\":{\"type\":\"string\",\"minLength\":2}},\"required\":[\"n\"]}",
        [ "{\"n\":1}"; "{\"n\":1,\"s\":\"ab\"}"; "{\"n\":1.5}"; "{\"s\":\"ab\"}"; "{\"n\":1,\"s\":\"a\"}"; "[]"; "null" ] );
      ( "{\"type\":\"array\",\"items\":{\"type\":\"string\"},\"minItems\":1}",
        [ "[\"a\"]"; "[]"; "[1]"; "{}" ] );
      ( "{\"enum\":[\"a\",1,true,null]}",
        [ "\"a\""; "1"; "1.0"; "true"; "null"; "\"b\"" ] );
      ( "{\"type\":\"number\",\"minimum\":2,\"maximum\":5}",
        [ "2"; "5"; "1.9"; "5.1"; "\"3\"" ] );
      ("{\"type\":\"bogus\"}", [ "1"; "\"x\"" ]);
      ("{\"allOf\":[{\"type\":\"string\"}]}", [ "\"x\""; "1" ]);
      ("{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"integer\"}]}", [ "\"x\""; "2"; "2.5" ]);
      ("{\"not\":{\"type\":\"string\"}}", [ "\"x\""; "1" ]);
      ("{\"type\":[\"string\",\"null\"]}", [ "\"x\""; "null"; "1" ]);
      ("{\"const\":{\"a\":1}}", [ "{\"a\":1}"; "{\"a\":2}" ]);
      ("{\"type\":\"string\",\"pattern\":\"^a+$\"}", [ "\"aaa\""; "\"aab\""; "\"\"" ]);
      ("{\"type\":\"string\",\"format\":\"email\"}", [ "\"a@b.co\""; "\"nope\"" ]);
      ("{\"type\":\"object\",\"additionalProperties\":false,\"properties\":{\"a\":{}}}",
        [ "{\"a\":1}"; "{\"b\":1}"; "{}" ] );
    ];
  List.iter
    (fun text ->
      print_line
        (Printf.sprintf "PROMPTDECODE -> %s"
           (match Mcp.decode_prompt ~server:"srv" (parse_json text) with
            | Some prompt -> render_prompt prompt
            | None -> "-")))
    [
      "{\"name\":\"greet\",\"title\":\"Greet\",\"description\":\"Greets\",\"arguments\":[{\"name\":\"who\",\"title\":\"Who\",\"description\":\"Target\",\"required\":true},{\"name\":\"style\"}]}";
      "{\"name\":\"bare\"}";
      "{\"name\":\"bad\",\"arguments\":[{\"title\":\"NoName\"}]}";
      "{\"name\":\"bad2\",\"arguments\":\"x\"}";
      "{\"arguments\":[]}";
      "\"x\"";
    ];
  List.iter
    (fun text ->
      print_line
        (Printf.sprintf "RESDECODE -> %s"
           (match Mcp.decode_resource ~server:"srv" (parse_json text) with
            | Some resource -> render_resource resource
            | None -> "-")))
    [
      "{\"name\":\"doc\",\"uri\":\"file:///doc\",\"title\":\"Doc\",\"description\":\"A doc\",\"mimeType\":\"text/plain\"}";
      "{\"name\":\"bare\",\"uri\":\"https://x/y\"}";
      "{\"uri\":\"file:///x\"}";
      "{\"name\":\"x\"}";
      "{\"name\":5,\"uri\":\"u\"}";
    ];
  List.iter
    (fun text ->
      print_line
        (Printf.sprintf "TPLDECODE -> %s"
           (match Mcp.decode_resource_template ~server:"srv" (parse_json text) with
            | Some template -> render_template template
            | None -> "-")))
    [
      "{\"name\":\"files\",\"uriTemplate\":\"file:///{path}\",\"mimeType\":\"text/plain\"}";
      "{\"name\":\"bare\",\"uriTemplate\":\"x://{id}\"}";
      "{\"name\":\"x\"}";
      "{\"uriTemplate\":\"x://{id}\"}";
    ];
  List.iter
    (fun text ->
      print_line
        (Printf.sprintf "PARTDECODE -> %s"
           (match Mcp.decode_resource_part (parse_json text) with
            | Some part -> render_part part
            | None -> "-")))
    [
      "{\"uri\":\"file:///a\",\"text\":\"hello\",\"mimeType\":\"text/plain\",\"_meta\":{\"csp\":{}}}";
      "{\"uri\":\"file:///b\",\"blob\":\"aGVsbG8=\",\"mimeType\":\"application/octet-stream\"}";
      "{\"uri\":\"file:///c\",\"text\":\"t\",\"blob\":\"Yg==\"}";
      "{\"text\":\"no uri\"}";
      "{\"uri\":\"file:///d\"}";
      "{\"uri\":\"file:///e\",\"text\":5}";
      "\"x\"";
    ];
  List.iter
    (fun text ->
      print_line
        (Printf.sprintf "CONTENTDECODE -> [%s]"
           (match parse_json text with
            | Json.Array blocks ->
                Mcp.decode_content blocks |> List.map render_content
                |> String.concat "|"
            | _ -> "-")))
    [
      "[{\"type\":\"text\",\"text\":\"hi\"}]";
      "[{\"type\":\"image\",\"data\":\"aGk=\",\"mimeType\":\"image/png\"}]";
      "[{\"type\":\"audio\",\"data\":\"aGk=\",\"mimeType\":\"audio/wav\",\"uri\":\"file:///a.wav\"}]";
      "[{\"type\":\"resource\",\"resource\":{\"uri\":\"file:///r\",\"text\":\"body\",\"mimeType\":\"text/plain\"}}]";
      "[{\"type\":\"resource\",\"resource\":{\"uri\":\"file:///r\",\"blob\":\"Yg==\"}}]";
      "[{\"type\":\"resource_link\",\"uri\":\"file:///l\",\"name\":\"L\"}]";
      "[{\"type\":\"unknown\",\"x\":1},{\"type\":\"text\",\"text\":5},{\"type\":\"text\"}]";
      "[]";
    ]

let part_pure_elicitation () =
  print_line "== pure elicitation";
  reset [];
  elicit_queue := [];
  form_counter := 0;
  List.iter
    (fun (key, property, required) ->
      print_line
        (Printf.sprintf "TEF %s -> %s" key
           (render_field (Mcp.to_elicitation_field key (parse_json property) required))))
    [
      ("name", "{\"type\":\"string\",\"title\":\"Name\",\"description\":\"Your name\",\"minLength\":1,\"maxLength\":10,\"pattern\":\"^[a-z]+$\",\"default\":\"bob\"}", true);
      ("email", "{\"type\":\"string\",\"format\":\"email\"}", false);
      ("site", "{\"type\":\"string\",\"format\":\"uri\"}", false);
      ("when", "{\"type\":\"string\",\"format\":\"date-time\"}", false);
      ("age", "{\"type\":\"integer\",\"minimum\":0,\"maximum\":150,\"default\":42}", true);
      ("score", "{\"type\":\"number\",\"minimum\":0.5,\"maximum\":9.25}", false);
      ("agree", "{\"type\":\"boolean\",\"default\":true}", true);
      ("color", "{\"type\":\"string\",\"enum\":[\"red\",\"blue\"],\"enumNames\":[\"Red\",\"Blue\"],\"default\":\"blue\"}", false);
      ("tags", "{\"type\":\"array\",\"items\":{\"type\":\"string\",\"enum\":[\"a\",\"b\",\"c\"]},\"minItems\":1,\"maxItems\":2,\"default\":[\"a\"]}", false);
      ("choice", "{\"oneOf\":[{\"const\":\"x\",\"title\":\"X\"},{\"const\":\"y\"}]}", false);
      ("mystery", "{\"type\":\"object\"}", false);
      ("bad", "{\"type\":\"string\",\"format\":\"bogus\"}", false);
      ("empty", "{}", false);
      ("plain", "{\"type\":\"string\"}", false);
    ];
  let run_handle label params steps =
    reset [];
    elicit_queue := steps;
    form_counter := 0;
    let outcome =
      try Ok (Mcp.handle_elicitation ~server:"srv" (make_elicitation ()) (parse_json params))
      with Failure message -> Error message
    in
    drain ();
    print_line
      (Printf.sprintf "HANDLE %s -> %s" label
         (match outcome with
          | Ok value -> Json.to_string value
          | Error message -> "RAISED " ^ esc message))
  in
  run_handle "form-accept"
    "{\"message\":\"Pick\",\"requestedSchema\":{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\",\"title\":\"Name\"},\"age\":{\"type\":\"integer\"}},\"required\":[\"name\"]}}"
    [ Answered "{\"name\":\"bob\",\"age\":7}" ];
  run_handle "form-decline"
    "{\"message\":\"Pick\",\"requestedSchema\":{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"}}}}"
    [ Not_answered ];
  run_handle "form-raise"
    "{\"message\":\"Pick\",\"requestedSchema\":{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"}}}}"
    [ Raise "handler exploded" ];
  run_handle "url-mode"
    "{\"mode\":\"url\",\"message\":\"Open\",\"url\":\"https://example.com/auth\",\"elicitationId\":\"el-1\"}"
    [ Answered "{}" ];
  run_handle "url-decline"
    "{\"mode\":\"url\",\"message\":\"Open\",\"url\":\"https://example.com/auth\",\"elicitationId\":\"el-2\"}"
    [ Not_answered ];
  run_handle "no-schema" "{\"message\":\"Hi\"}" [ Answered "{}" ];
  run_handle "bad-schema"
    "{\"message\":\"Hi\",\"requestedSchema\":{\"type\":\"array\"}}"
    [ Answered "{}" ];
  run_handle "empty-params" "{}" [ Answered "{}" ];
  run_handle "with-meta"
    "{\"message\":\"Pick\",\"_meta\":{\"trace\":\"t-1\"},\"requestedSchema\":{\"type\":\"object\",\"properties\":{\"ok\":{\"type\":\"boolean\"}}}}"
    [ Answered "{\"ok\":true}" ]

let part_pure_events_skills () =
  print_line "== pure events skills";
  List.iter
    (fun text ->
      print_line
        (Printf.sprintf "ETYPE -> %s"
           (match Mcp.decode_event_type (parse_json text) with
            | Some event_type -> render_event_type event_type
            | None -> "-"));
      print_line
        (Printf.sprintf "KNOWN -> %s"
           (match Mcp.decode_event_type (parse_json text) with
            | Some event_type -> (
                match Mcp.known_event_of event_type with
                | Some known ->
                    Printf.sprintf "headers=[%s] args_match=%s data_match=%s"
                      (known.headers
                      |> List.map (fun (param : Mcp.header_param) ->
                             String.concat "." param.path ^ "->" ^ param.header)
                      |> String.concat "|")
                      (bool_render (known.arguments_match (parse_json "{\"n\":1}")))
                      (bool_render (known.data_match (parse_json "{\"v\":\"x\"}")))
                | None -> "-")
            | None -> "-")))
    [
      "{\"name\":\"tick\",\"description\":\"Ticks\",\"delivery\":[\"push\"],\"inputSchema\":{\"type\":\"object\",\"properties\":{\"n\":{\"type\":\"integer\"}},\"required\":[\"n\"]},\"payloadSchema\":{\"type\":\"object\",\"properties\":{\"v\":{\"type\":\"string\"}},\"required\":[\"v\"]}}";
      "{\"name\":\"bare\",\"delivery\":[\"poll\"],\"inputSchema\":{},\"payloadSchema\":{}}";
      "{\"name\":\"bad\",\"delivery\":[],\"inputSchema\":{},\"payloadSchema\":{}}";
      "{\"name\":\"bad2\",\"delivery\":[1],\"inputSchema\":{},\"payloadSchema\":{}}";
      "{\"name\":\"bad3\",\"delivery\":[\"push\"],\"inputSchema\":[]}";
      "{\"delivery\":[\"push\"],\"inputSchema\":{},\"payloadSchema\":{}}";
      "{\"name\":\"hdr\",\"delivery\":[\"push\"],\"inputSchema\":{\"type\":\"object\",\"properties\":{\"t\":{\"type\":\"string\",\"x-mcp-header\":\"X-T\"}}},\"payloadSchema\":{}}";
      "{\"name\":\"badmatch\",\"delivery\":[\"push\"],\"inputSchema\":{\"type\":\"bogus\"},\"payloadSchema\":{}}";
    ];
  let meta sub = Printf.sprintf "\"_meta\":{\"io.modelcontextprotocol/subscriptionId\":%s}" sub in
  List.iter
    (fun (method_name, params) ->
      print_line
        (Printf.sprintf "ENOTIF %s -> %s" method_name
           (match Mcp.decode_event_notification method_name (parse_json params) with
            | None -> "-"
            | Some (subscription, `Message (message, heartbeat)) ->
                Printf.sprintf "sub=%s %s heartbeat=%s" subscription
                  (render_event_message message) (opt_i64 heartbeat)
            | Some (subscription, `Terminated error) ->
                Printf.sprintf "sub=%s terminated code=%d message=%s data=%s"
                  subscription error.code (esc error.message)
                  (opt_json error.data))))
    [
      ("notifications/events/active", Printf.sprintf "{%s,\"cursor\":\"c1\",\"truncated\":true,\"heartbeatMs\":5000}" (meta "\"7\""));
      ("notifications/events/active", Printf.sprintf "{%s,\"heartbeatMs\":0}" (meta "7"));
      ("notifications/events/active", Printf.sprintf "{%s}" (meta "\"7\""));
      ("notifications/events/event", Printf.sprintf "{%s,\"eventId\":\"e1\",\"name\":\"tick\",\"timestamp\":\"2026-01-01T00:00:00Z\",\"data\":{\"v\":\"x\"},\"cursor\":\"c2\"}" (meta "\"7\""));
      ("notifications/events/event", Printf.sprintf "{%s,\"eventId\":\"e1\",\"name\":\"tick\",\"timestamp\":\"not-a-time\",\"data\":{}}" (meta "\"7\""));
      ("notifications/events/event", Printf.sprintf "{%s,\"eventId\":\"e1\",\"name\":\"tick\",\"timestamp\":\"2026-13-01T00:00:00Z\",\"data\":{}}" (meta "\"7\""));
      ("notifications/events/event", Printf.sprintf "{%s,\"eventId\":\"e1\",\"name\":\"tick\",\"timestamp\":\"2026-01-01T00:00:00Z\",\"data\":[]}" (meta "\"7\""));
      ("notifications/events/heartbeat", Printf.sprintf "{%s,\"cursor\":null}" (meta "\"7\""));
      ("notifications/events/heartbeat", Printf.sprintf "{%s,\"cursor\":5}" (meta "\"7\""));
      ("notifications/events/error", Printf.sprintf "{%s,\"error\":{\"code\":-32000,\"message\":\"boom\",\"data\":{\"x\":1}}}" (meta "\"7\""));
      ("notifications/events/error", Printf.sprintf "{%s,\"error\":{\"code\":\"x\",\"message\":\"boom\"}}" (meta "\"7\""));
      ("notifications/events/terminated", Printf.sprintf "{%s,\"error\":{\"code\":-32001,\"message\":\"done\"}}" (meta "\"7\""));
      ("notifications/events/unknown", Printf.sprintf "{%s}" (meta "\"7\""));
      ("notifications/events/event", "{\"eventId\":\"e1\"}");
      ("notifications/events/heartbeat", Printf.sprintf "{%s}" (meta "true"));
    ];
  List.iter
    (fun (capabilities, id) ->
      print_line
        (Printf.sprintf "EXT %s -> offered=%s settings=%s" id
           (bool_render (Mcp.extension_offered capabilities id))
           (opt_json (Mcp.extension_settings capabilities id))))
    [
      ( Some (parse_json "{\"extensions\":{\"io.modelcontextprotocol/events\":{\"listChanged\":true}}}"),
        Mcp.events_extension );
      ( Some (parse_json "{\"extensions\":{\"io.modelcontextprotocol/events\":{}}}"),
        Mcp.skills_extension );
      (Some (parse_json "{\"extensions\":[]}"), Mcp.events_extension);
      (Some (parse_json "{}"), Mcp.events_extension);
      (None, Mcp.events_extension);
      ( Some (parse_json "{\"extensions\":{\"io.modelcontextprotocol/ui\":{\"mimeTypes\":[\"text/html;profile=mcp-app\"]}}}"),
        Mcp.app_extension );
    ];
  let skill_text = "---\nname: alpha\ndescription: Alpha skill\n---\nBody text.\n" in
  let digest = "sha256:" ^ Provider_bedrock.sha256_hex skill_text in
  let skill_json =
    Printf.sprintf
      "{\"uri\":\"skill://alpha/SKILL.md\",\"frontmatter\":{\"name\":\"alpha\",\"description\":\"Alpha skill\"},\"resources\":[{\"uri\":\"skill://alpha/SKILL.md\",\"digest\":\"%s\",\"size\":%d},{\"uri\":\"skill://alpha/notes.txt\",\"digest\":\"sha256:%s\",\"size\":5}]}"
      digest (String.length skill_text) (Provider_bedrock.sha256_hex "notes")
  in
  List.iter
    (fun text ->
      print_line
        (Printf.sprintf "SKILLDECODE -> %s"
           (match Mcp.decode_skill (parse_json text) with
            | Some skill -> render_skill skill
            | None -> "-")))
    [
      skill_json;
      "{\"uri\":\"skill://dyn/SKILL.md\",\"frontmatter\":{\"name\":\"dyn\",\"description\":\"D\"},\"resources\":\"dynamic\"}";
      "{\"uri\":\"skill://x/SKILL.md\",\"frontmatter\":{\"name\":\"x\"},\"resources\":\"dynamic\"}";
      "{\"uri\":\"skill://x/SKILL.md\",\"frontmatter\":{\"description\":\"D\"},\"resources\":\"dynamic\"}";
      "{\"frontmatter\":{\"name\":\"x\",\"description\":\"D\"},\"resources\":\"dynamic\"}";
      "{\"uri\":\"skill://x/SKILL.md\",\"frontmatter\":{\"name\":\"x\",\"description\":\"D\"},\"resources\":[{\"uri\":\"u\"}]}";
      "{\"uri\":\"skill://x/SKILL.md\",\"frontmatter\":{\"name\":\"x\",\"description\":\"D\"},\"resources\":42}";
      "{\"uri\":\"skill://x/SKILL.md\",\"frontmatter\":{\"name\":\"x\",\"description\":\"D\"}}";
    ];
  let skill =
    match Mcp.decode_skill (parse_json skill_json) with
    | Some skill -> skill
    | None -> assert false
  in
  print_line
    (Printf.sprintf "SKILLURI none=%s ref=%s nested=%s"
       (Mcp.skill_file_uri skill None)
       (Mcp.skill_file_uri skill (Some "notes.txt"))
       (Mcp.skill_file_uri skill (Some "sub/dir/file.md")));
  let render_verify label uri content =
    print_line
      (Printf.sprintf "VERIFY %s -> %s" label
         (match Mcp.verify_skill_file skill ~uri content with
          | Ok file ->
              Printf.sprintf "ok uri=%s text=%s blob=%s" file.uri
                (opt_render file.text) (opt_render file.blob)
          | Error (mismatch : Mcp.skill_mismatch) ->
              Printf.sprintf "mismatch check=%s message=%s"
                (match mismatch.check with
                 | `Unlisted -> "unlisted"
                 | `Size -> "size"
                 | `Digest -> "digest"
                 | `Frontmatter -> "frontmatter")
                (esc mismatch.message)))
  in
  render_verify "ok" "skill://alpha/SKILL.md"
    { Mcp.uri = "skill://alpha/SKILL.md"; text = Some skill_text; blob = None };
  render_verify "unlisted" "skill://alpha/other.txt"
    { Mcp.uri = "skill://alpha/other.txt"; text = Some "x"; blob = None };
  render_verify "size" "skill://alpha/SKILL.md"
    { Mcp.uri = "skill://alpha/SKILL.md"; text = Some "short"; blob = None };
  let wrong_digest_text =
    "---\nname: alpha\ndescription: Alpha skill\n---\nBody text!\n"
  in
  render_verify "digest" "skill://alpha/SKILL.md"
    { Mcp.uri = "skill://alpha/SKILL.md"; text = Some wrong_digest_text; blob = None };
  render_verify "notes-ok" "skill://alpha/notes.txt"
    { Mcp.uri = "skill://alpha/notes.txt"; text = Some "notes"; blob = None };
  let dynamic_skill =
    match
      Mcp.decode_skill
        (parse_json
           "{\"uri\":\"skill://dyn/SKILL.md\",\"frontmatter\":{\"name\":\"dyn\",\"description\":\"D\"},\"resources\":\"dynamic\"}")
    with
    | Some skill -> skill
    | None -> assert false
  in
  print_line
    (Printf.sprintf "VERIFY dynamic -> %s"
       (match
          Mcp.verify_skill_file dynamic_skill ~uri:"skill://dyn/anything"
            { Mcp.uri = "skill://dyn/anything"; text = Some "free"; blob = None }
        with
        | Ok _ -> "ok"
        | Error (mismatch : Mcp.skill_mismatch) -> "mismatch " ^ esc mismatch.message));
  (* Frontmatter mismatch needs a digest-valid file whose
     frontmatter disagrees: rebuild the skill around it. *)
  let fm_text = "---\nname: beta\ndescription: Alpha skill\n---\nBody text.\n" in
  let fm_skill =
    match
      Mcp.decode_skill
        (parse_json
           (Printf.sprintf
              "{\"uri\":\"skill://alpha/SKILL.md\",\"frontmatter\":{\"name\":\"alpha\",\"description\":\"Alpha skill\"},\"resources\":[{\"uri\":\"skill://alpha/SKILL.md\",\"digest\":\"sha256:%s\",\"size\":%d}]}"
              (Provider_bedrock.sha256_hex fm_text) (String.length fm_text)))
    with
    | Some skill -> skill
    | None -> assert false
  in
  print_line
    (Printf.sprintf "VERIFY frontmatter -> %s"
       (match
          Mcp.verify_skill_file fm_skill ~uri:"skill://alpha/SKILL.md"
            { Mcp.uri = "skill://alpha/SKILL.md"; text = Some fm_text; blob = None }
        with
        | Ok _ -> "ok"
        | Error (mismatch : Mcp.skill_mismatch) ->
            Printf.sprintf "mismatch check=%s message=%s"
              (match mismatch.check with
               | `Frontmatter -> "frontmatter"
               | `Unlisted -> "unlisted"
               | `Size -> "size"
               | `Digest -> "digest")
              (esc mismatch.message)));
  let blob_b64 = R.base64_encode "notes" in
  render_verify "blob" "skill://alpha/notes.txt"
    { Mcp.uri = "skill://alpha/notes.txt"; text = None; blob = Some blob_b64 };
  render_verify "blob-bad" "skill://alpha/notes.txt"
    { Mcp.uri = "skill://alpha/notes.txt"; text = None; blob = Some "!!!" };
  render_verify "empty" "skill://alpha/notes.txt"
    { Mcp.uri = "skill://alpha/notes.txt"; text = None; blob = None }

(* ---------- transport scenarios ---------- *)

let init_result ?(protocol_version = Some "2025-11-25") ?capabilities ?server_info
    ?instructions () =
  let fields =
    (match protocol_version with
     | Some version -> [ ("protocolVersion", Json.String version) ]
     | None -> [])
    @ (match capabilities with
       | Some caps -> [ ("capabilities", parse_json caps) ]
       | None -> [])
    @ (match server_info with
       | Some info -> [ ("serverInfo", parse_json info) ]
       | None -> [])
    @ (match instructions with
       | Some text -> [ ("instructions", Json.String text) ]
       | None -> [])
  in
  Json.to_string (Json.Object fields)

let full_caps =
  "{\"tools\":{\"listChanged\":true},\"prompts\":{\"listChanged\":true},\"resources\":{\"listChanged\":true,\"subscribe\":true}}"

let full_info = "{\"name\":\"srv-info\",\"title\":\"Srv Title\",\"version\":\"1.0\"}"

let legacy_rules ?(init = init_result ~capabilities:full_caps ~server_info:full_info
                      ~instructions:"  Be nice.  " ())
    ?(session = Some "sess-1") ?(get_events = []) ?(extra = []) () =
  [
    P.rule "POST" url ~body_contains:"\"method\":\"initialize\""
      [ resp_json ?session (rpc_result 1 init) ];
    P.rule "POST" url ~body_contains:"notifications/initialized"
      [ resp_json ~status:202 "" ];
    P.rule "GET" url [ resp_sse ~hang:true get_events ];
  ]
  @ extra

let legacy_config ?timeout_startup ?protocol ?(codemode = Some false) ?disabled
    ?headers () : Mcp.remote =
  {
    Mcp.url;
    headers;
    oauth = Mcp.Oauth_default;
    identity = None;
    disabled;
    codemode;
    timeout =
      Some (timeout ?startup:timeout_startup ~catalog:5000 ~execution:60000 ());
    protocol;
    pool = None;
  }

let connect_legacy ?provider_kind ?elicitation ?roots ?events ?skills ?apps
    config =
  connect ?provider_kind ?elicitation ?roots ?events ?skills ?apps config

let must_connect outcome =
  match outcome with
  | Ok client -> client
  | Error failure ->
      print_line ("UNEXPECTED CONNECT FAILURE " ^ render_connect (Error failure));
      assert false

let close_quiet client =
  R.close client;
  Unix.sleepf 0.05

let tool_json name ?title ?description ?output ?annotations ?meta input =
  let fields =
    [ ("name", Json.String name) ]
    @ (match title with Some t -> [ ("title", Json.String t) ] | None -> [])
    @ (match description with
       | Some d -> [ ("description", Json.String d) ]
       | None -> [])
    @ [ ("inputSchema", parse_json input) ]
    @ (match output with
       | Some o -> [ ("outputSchema", parse_json o) ]
       | None -> [])
    @ (match annotations with
       | Some a -> [ ("annotations", parse_json a) ]
       | None -> [])
    @ (match meta with Some m -> [ ("_meta", parse_json m) ] | None -> [])
  in
  Json.to_string (Json.Object fields)

let echo_tool =
  tool_json "echo" ~title:"Echo" ~description:"Echoes input"
    ~output:"{\"type\":\"object\"}" ~annotations:"{\"readOnlyHint\":true}"
    "{\"type\":\"object\",\"properties\":{\"msg\":{\"type\":\"string\"}},\"required\":[\"msg\"]}"

let sc_legacy_basic () =
  print_line "== legacy basic";
  reset
    (legacy_rules
       ~get_events:
         [
           sse_event ~delay:5 ~wait_for:"notifications/initialized"
             (notification "notifications/tools/list_changed" "{}");
           sse_event ~delay:5
             (server_request 90 "elicitation/create"
                "{\"message\":\"Pick one\",\"requestedSchema\":{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\",\"title\":\"Name\"}},\"required\":[\"name\"]}}");
           sse_event ~delay:5 (server_request 91 "ping" "{}");
           sse_event ~delay:5 (server_request 92 "roots/list" "{}");
           sse_event ~delay:5 (server_request 93 "sampling/createMessage" "{}");
           sse_event ~delay:5
             (notification "notifications/elicitation/complete"
                "{\"elicitationId\":\"el-7\"}");
           sse_event ~delay:5
             (notification "notifications/prompts/list_changed" "{}");
         ]
       ~extra:
         [
           P.rule "POST" url ~body_contains:"\"id\":90" [ resp_json ~status:202 "" ];
           P.rule "POST" url ~body_contains:"\"id\":91" [ resp_json ~status:202 "" ];
           P.rule "POST" url ~body_contains:"\"id\":92" [ resp_json ~status:202 "" ];
           P.rule "POST" url ~body_contains:"\"id\":93" [ resp_json ~status:202 "" ];
           P.rule "POST" url ~body_contains:"\"method\":\"tools/list\""
             [
               resp_json
                 (rpc_result 2
                    (Printf.sprintf "{\"tools\":[%s],\"nextCursor\":\"c2\"}"
                       echo_tool));
               resp_json
                 (rpc_result 3
                    (Printf.sprintf "{\"tools\":[%s,%s]}"
                       (tool_json "bare" "{}")
                       "{\"name\":\"broken\"}"));
             ];
           P.rule "POST" url ~body_contains:"\"name\":\"echo\""
             [
               resp_json
                 (rpc_result 4
                    "{\"content\":[{\"type\":\"text\",\"text\":\"hello back\"}],\"structuredContent\":{\"echo\":\"hello\"},\"isError\":false,\"_meta\":{\"trace\":\"t1\"}}");
             ];
           P.rule "POST" url ~body_contains:"\"name\":\"bare\""
             [
               resp_json
                 (rpc_result 5
                    "{\"content\":[{\"type\":\"image\",\"data\":\"aGk=\",\"mimeType\":\"image/png\"},{\"type\":\"resource\",\"resource\":{\"uri\":\"file:///r\",\"text\":\"body\"}}],\"isError\":true}");
             ];
           P.rule "POST" url ~body_contains:"\"method\":\"prompts/list\""
             [
               resp_json
                 (rpc_result 6
                    "{\"prompts\":[{\"name\":\"greet\",\"title\":\"Greet\",\"arguments\":[{\"name\":\"who\",\"required\":true}]}]}");
             ];
           P.rule "POST" url ~body_contains:"\"method\":\"prompts/get\""
             [
               resp_json
                 (rpc_result 7
                    "{\"description\":\"Greeting\",\"messages\":[{\"role\":\"user\",\"content\":{\"type\":\"text\",\"text\":\"hi there\"}}]}");
             ];
           P.rule "POST" url ~body_contains:"\"method\":\"resources/list\""
             [
               resp_json
                 (rpc_result 8
                    "{\"resources\":[{\"name\":\"doc\",\"uri\":\"file:///doc\",\"mimeType\":\"text/plain\"}]}");
             ];
           P.rule "POST" url ~body_contains:"\"method\":\"resources/templates/list\""
             [
               resp_json
                 (rpc_result 9
                    "{\"resourceTemplates\":[{\"name\":\"files\",\"uriTemplate\":\"file:///{path}\"}]}");
             ];
           P.rule "POST" url ~body_contains:"\"method\":\"resources/read\""
             [
               resp_json
                 (rpc_result 10
                    "{\"contents\":[{\"uri\":\"file:///doc\",\"text\":\"doc body\",\"mimeType\":\"text/plain\",\"_meta\":{\"x\":1}},{\"uri\":\"file:///bin\",\"blob\":\"Yg==\"}]}");
             ];
           P.rule "POST" url ~body_contains:"notifications/custom"
             [ resp_json ~status:202 "" ];
           P.rule "DELETE" url [ resp_json ~status:200 "" ];
         ]
       ());
  provider_token := None;
  unauthorized_queue := [];
  elicit_queue := [ Answered "{\"name\":\"bob\"}" ];
  form_counter := 0;
  let outcome =
    connect_legacy ~elicitation:true (legacy_config ~protocol:Mcp.Legacy ())
  in
  print_line (render_connect outcome);
  let client = must_connect outcome in
  pump_until "\"id\":93" 1;
  quiesce ();
  (match R.tools_list ~timeout_ms:5000 client with
   | Ok tools -> List.iter (fun tool -> print_line (render_tool tool)) tools
   | Error error -> print_line (err_render error));
  drain ();
  (match
     R.tools_call ~timeout_ms:5000 client ~name:"echo"
       ~arguments:(Some (parse_json "{\"msg\":\"hello\"}"))
   with
   | Ok result -> print_line (render_call result)
   | Error error -> print_line (err_render error));
  drain ();
  (match R.tools_call ~timeout_ms:5000 client ~name:"bare" ~arguments:None with
   | Ok result -> print_line (render_call result)
   | Error error -> print_line (err_render error));
  drain ();
  (match R.prompts_list ~timeout_ms:5000 client with
   | Ok prompts -> List.iter (fun prompt -> print_line (render_prompt prompt)) prompts
   | Error error -> print_line (err_render error));
  drain ();
  (match
     R.prompt_get ~timeout_ms:5000 client ~name:"greet"
       ~args:[ ("who", "bob") ]
   with
   | Ok result ->
       print_line
         (Printf.sprintf "PROMPTRESULT desc=%s messages=[%s] raw=%s"
            (opt_render result.description)
            (result.messages
            |> List.map (fun (message : Mcp.prompt_message) ->
                   message.role ^ ":" ^ Json.to_string message.content)
            |> String.concat "|")
            (Json.to_string result.raw))
   | Error error -> print_line (err_render error));
  drain ();
  (match R.resources_list ~timeout_ms:5000 client with
   | Ok resources ->
       List.iter (fun resource -> print_line (render_resource resource)) resources
   | Error error -> print_line (err_render error));
  drain ();
  (match R.resource_templates_list ~timeout_ms:5000 client with
   | Ok templates ->
       List.iter (fun template -> print_line (render_template template)) templates
   | Error error -> print_line (err_render error));
  drain ();
  (match R.read_resource ~timeout_ms:5000 client ~uri:"file:///doc" with
   | Ok (Some content) ->
       print_line
         (Printf.sprintf "READ server=%s uri=%s parts=[%s]" content.server
            content.uri
            (content.contents |> List.map render_part |> String.concat "|"))
   | Ok None -> print_line "READ none"
   | Error error -> print_line (err_render error));
  drain ();
  print_line
    (match
       R.notify client ~timeout_ms:5000 "notifications/custom"
         (parse_json "{\"x\":1}")
     with
     | Ok () -> "NOTIFY ok"
     | Error error -> err_render error);
  drain ();
  R.close client;
  drain ();
  R.close client;
  drain ();
  quiesce ()

let sc_caps_gate () =
  print_line "== caps gate";
  reset
    (legacy_rules
       ~init:
         (init_result ~capabilities:"{\"tools\":{}}"
            ~server_info:"{\"name\":\"x\"}" ())
       ~extra:
         [
           P.rule "POST" url ~body_contains:"\"method\":\"tools/list\""
             [ resp_json (rpc_result 2 "{\"tools\":[]}") ];
           P.rule "DELETE" url [ resp_json "" ];
         ]
       ());
  let outcome = connect_legacy (legacy_config ~protocol:Mcp.Legacy ()) in
  print_line (render_connect outcome);
  let client = must_connect outcome in
  quiesce ();
  print_line
    (Printf.sprintf "ADVERTISED tools=%s prompts=%s resources=%s events=%s"
       (bool_render (R.advertised client "tools"))
       (bool_render (R.advertised client "prompts"))
       (bool_render (R.advertised client "resources"))
       (bool_render (R.advertised client "events")));
  (match R.prompts_list ~timeout_ms:5000 client with
   | Ok prompts -> print_line (Printf.sprintf "PROMPTS %d" (List.length prompts))
   | Error error -> print_line (err_render error));
  drain ();
  (match R.resources_list ~timeout_ms:5000 client with
   | Ok resources ->
       print_line (Printf.sprintf "RESOURCES %d" (List.length resources))
   | Error error -> print_line (err_render error));
  drain ();
  (match R.resource_templates_list ~timeout_ms:5000 client with
   | Ok templates ->
       print_line (Printf.sprintf "TEMPLATES %d" (List.length templates))
   | Error error -> print_line (err_render error));
  drain ();
  (match R.read_resource ~timeout_ms:5000 client ~uri:"file:///doc" with
   | Ok (Some _) -> print_line "READ some"
   | Ok None -> print_line "READ none"
   | Error error -> print_line (err_render error));
  drain ();
  (match R.tools_list ~timeout_ms:5000 client with
   | Ok tools -> print_line (Printf.sprintf "TOOLS %d" (List.length tools))
   | Error error -> print_line (err_render error));
  drain ();
  close_quiet client;
  drain ();
  (* No capabilities at all: advertised defaults true. *)
  reset
    (legacy_rules ~init:(init_result ~protocol_version:None ())
       ~extra:
         [
           P.rule "POST" url ~body_contains:"\"method\":\"prompts/list\""
             [ resp_json (rpc_result 2 "{\"prompts\":[]}") ];
           P.rule "DELETE" url [ resp_json "" ];
         ]
       ());
  let outcome = connect_legacy (legacy_config ~protocol:Mcp.Legacy ()) in
  print_line (render_connect outcome);
  let client = must_connect outcome in
  quiesce ();
  print_line
    (Printf.sprintf "ADVERTISED prompts=%s" (bool_render (R.advertised client "prompts")));
  (match R.prompts_list ~timeout_ms:5000 client with
   | Ok prompts -> print_line (Printf.sprintf "PROMPTS %d" (List.length prompts))
   | Error error -> print_line (err_render error));
  drain ();
  close_quiet client;
  drain ()

let sc_connect_failures () =
  print_line "== connect failures";
  let run label rules ?(provider_kind = 0) ?(startup = 4000) ?(unauthorized = [])
      ?(token = None) () =
    reset rules;
    provider_token := token;
    unauthorized_queue := unauthorized;
    let outcome =
      connect_legacy ~provider_kind
        (legacy_config ~protocol:Mcp.Legacy ~timeout_startup:startup ())
    in
    drain ();
    print_line (Printf.sprintf "FAILCASE %s -> %s" label (render_connect outcome));
    match outcome with Ok client -> close_quiet client | Error _ -> ()
  in
  let init_rule responses =
    P.rule "POST" url ~body_contains:"\"method\":\"initialize\"" responses
  in
  run "401-anon"
    [
      init_rule
        [
          resp_json ~status:401
            ~extra:
              [
                ( "www-authenticate",
                  "Bearer resource_metadata=\"https://example.com/rm\", scope=\"read\"" );
              ]
            "unauthorized";
        ];
    ]
    ();
  run "401-refresh-ok"
    [
      init_rule
        [
          resp_json ~status:401
            ~extra:[ ("www-authenticate", "Bearer scope=\"read\"") ]
            "unauthorized";
          resp_json ~session:"sess-2"
            (rpc_result 1
               (init_result ~capabilities:full_caps ~server_info:full_info ()));
        ];
      P.rule "POST" url ~body_contains:"notifications/initialized"
        [ resp_json ~status:202 "" ];
      P.rule "GET" url [ resp_sse ~hang:true [] ];
      P.rule "DELETE" url [ resp_json "" ];
    ]
    ~provider_kind:1
    ~unauthorized:[ { ok = true; error = ""; set_token = true; token = "tok-2" } ]
    ~token:(Some "tok-1") ();
  run "401-refresh-err"
    [
      init_rule
        [
          resp_json ~status:401
            ~extra:[ ("www-authenticate", "Bearer") ] "unauthorized";
        ];
    ]
    ~provider_kind:1
    ~unauthorized:
      [ { ok = false; error = "refresh denied"; set_token = false; token = "" } ]
    ~token:(Some "tok-1") ();
  run "401-twice"
    [
      init_rule
        [
          resp_json ~status:401
            ~extra:[ ("www-authenticate", "Bearer scope=\"a\"") ] "unauthorized";
          resp_json ~status:401
            ~extra:[ ("www-authenticate", "Bearer scope=\"b\"") ] "still no";
        ];
    ]
    ~provider_kind:1
    ~unauthorized:[ { ok = true; error = ""; set_token = true; token = "tok-2" } ]
    ~token:(Some "tok-1") ();
  run "500-exhaust"
    [
      init_rule
        [
          resp_json ~status:500 "boom";
          resp_json ~status:500 "boom";
          resp_json ~status:500 "boom";
        ];
    ]
    ();
  run "404-missing" [ init_rule [ resp_json ~status:404 "not here" ] ] ();
  run "410-missing" [ init_rule [ resp_json ~status:410 "gone" ] ] ();
  run "400-answered" [ init_rule [ resp_json ~status:400 "bad request" ] ] ();
  run "403-scope" [ init_rule [ resp_json ~status:403 "insufficient scope" ] ] ();
  run "rpc-code"
    [ init_rule [ resp_json (rpc_error 1 (-32601) "Method not found") ] ]
    ();
  run "rpc-plain"
    [
      init_rule
        [
          resp_json
            "{\"jsonrpc\":\"2.0\",\"id\":1,\"error\":{\"message\":\"plain failure\"}}";
        ];
    ]
    ();
  run "rpc-code-string"
    [
      init_rule
        [
          resp_json
            "{\"jsonrpc\":\"2.0\",\"id\":1,\"error\":{\"code\":\"x\",\"message\":\"coded string\"}}";
        ];
    ]
    ();
  run "result-nonobject"
    [
      init_rule [ resp_json (rpc_result 1 "42") ];
      P.rule "POST" url ~body_contains:"notifications/initialized"
        [ resp_json ~status:202 "" ];
      P.rule "GET" url [ resp_sse ~hang:true [] ];
    ]
    ();
  run "head-timeout"
    [
      init_rule
        [
          P.response
            [ P.chunk 900 (head () ^ rpc_result 1 (init_result ())) ];
        ];
    ]
    ~startup:400 ();
  run "eof-no-response"
    [
      init_rule
        [ P.response []; P.response []; P.response [] ];
    ]
    ();
  run "curl-exit"
    [
      init_rule
        [
          P.response ~stderr:"curl: (7) Failed to connect\n" ~status_kind:0
            ~status_code:7 [];
          P.response ~stderr:"curl: (7) Failed to connect\n" ~status_kind:0
            ~status_code:7 [];
          P.response ~stderr:"curl: (7) Failed to connect\n" ~status_kind:0
            ~status_code:7 [];
        ];
    ]
    ();
  run "notify-fails"
    [
      init_rule
        [
          resp_json ~session:"sess-3"
            (rpc_result 1 (init_result ~capabilities:full_caps ()));
        ];
      P.rule "POST" url ~body_contains:"notifications/initialized"
        [ resp_json ~status:500 "notify boom" ];
    ]
    ()

let sc_auto_fallbacks () =
  print_line "== auto fallbacks";
  let discover_rule responses =
    P.rule "POST" url ~body_contains:"\"method\":\"server/discover\"" responses
  in
  let legacy_tail =
    [
      P.rule "POST" url ~body_contains:"\"method\":\"initialize\""
        [
          resp_json ~session:"sess-a"
            (rpc_result 2
               (init_result ~capabilities:full_caps ~server_info:full_info ()));
        ];
      P.rule "POST" url ~body_contains:"notifications/initialized"
        [ resp_json ~status:202 "" ];
      P.rule "GET" url [ resp_sse ~hang:true [] ];
      P.rule "DELETE" url [ resp_json "" ];
    ]
  in
  let modern_result =
    "{\"supportedVersions\":[\"2026-07-28\"],\"capabilities\":{\"tools\":{\"listChanged\":true}},\"instructions\":\"Modern hi\",\"_meta\":{\"io.modelcontextprotocol/serverInfo\":{\"name\":\"m\",\"title\":\"Modern Title\"}}}"
  in
  let run label rules ?(protocol = Mcp.Auto) ?(startup = 4000) () =
    reset rules;
    let outcome =
      connect_legacy (legacy_config ~protocol ~timeout_startup:startup ())
    in
    quiesce ();
    print_line (Printf.sprintf "AUTOCASE %s -> %s" label (render_connect outcome));
    (match outcome with Ok client -> close_quiet client | Error _ -> ());
    quiesce ()
  in
  run "discover-ok"
    [
      discover_rule [ resp_json (rpc_result 1 modern_result) ];
      P.rule "POST" url ~body_contains:"subscriptions/listen"
        [
          resp_sse ~hang:true
            [
              sse_event
                (notification "notifications/subscriptions/acknowledged" "{}");
            ];
        ];
    ]
    ();
  run "fallback-32601"
    (discover_rule [ resp_json (rpc_error 1 (-32601) "Method not found") ]
    :: legacy_tail)
    ();
  run "fallback-500"
    (discover_rule [ resp_json ~status:500 "probe boom" ] :: legacy_tail)
    ();
  run "fallback-unsupported"
    (discover_rule
       [
         resp_json
           (rpc_result 1
              "{\"supportedVersions\":[\"2025-11-25\",\"2024-11-05\"]}");
       ]
    :: legacy_tail)
    ();
  run "no-fallback-401"
    [
      discover_rule
        [
          resp_json ~status:401
            ~extra:[ ("www-authenticate", "Bearer scope=\"read\"") ]
            "unauthorized";
        ];
    ]
    ();
  run "no-fallback-400"
    [ discover_rule [ resp_json ~status:400 "bad probe" ] ]
    ();
  run "no-fallback-eof"
    [ discover_rule [ P.response []; P.response []; P.response [] ] ]
    ();
  run "fallback-timeout"
    (discover_rule
       [ P.response [ P.chunk 6000 (head () ^ rpc_result 1 modern_result) ] ]
    :: legacy_tail)
    ~startup:8000 ();
  run "modern-forced-fail"
    [ discover_rule [ resp_json (rpc_error 1 (-32601) "Method not found") ] ]
    ~protocol:Mcp.V2026_07_28 ();
  run "modern-invalid-result"
    [ discover_rule [ resp_json (rpc_result 1 "\"text\"") ] ]
    ~protocol:Mcp.V2026_07_28 ();
  run "modern-no-versions"
    [ discover_rule [ resp_json (rpc_result 1 "{}") ] ]
    ~protocol:Mcp.V2026_07_28 ()

let sc_dial_disabled () =
  print_line "== dial disabled";
  reset [];
  let outcome =
    connect_legacy
      (legacy_config ~protocol:Mcp.Legacy ~disabled:true ())
  in
  drain ();
  print_line (render_connect outcome);
  let dial_url = url ^ "?codemode=false" in
  let run_dial label dial_responses =
    reset
      ([
         P.rule "POST" dial_url ~body_contains:"\"method\":\"initialize\""
           dial_responses;
         P.rule "POST" url ~body_contains:"\"method\":\"initialize\""
           [
             resp_json ~session:"sess-d"
               (rpc_result 2 (init_result ~capabilities:full_caps ()));
           ];
         P.rule "POST" url ~body_contains:"notifications/initialized"
           [ resp_json ~status:202 "" ];
         P.rule "GET" url [ resp_sse ~hang:true [] ];
         P.rule "DELETE" url [ resp_json "" ];
         P.rule "POST" dial_url ~body_contains:"notifications/initialized"
           [ resp_json ~status:202 "" ];
         P.rule "GET" dial_url [ resp_sse ~hang:true [] ];
         P.rule "DELETE" dial_url [ resp_json "" ];
       ]);
    let outcome =
      connect_legacy
        (legacy_config ~protocol:Mcp.Legacy ~codemode:None ())
    in
    quiesce ();
    print_line (Printf.sprintf "DIALCASE %s -> %s" label (render_connect outcome));
    (match outcome with Ok client -> close_quiet client | Error _ -> ());
    quiesce ()
  in
  run_dial "400-retry" [ resp_json ~status:400 "unknown param" ];
  run_dial "404-retry" [ resp_json ~status:404 "nope" ];
  run_dial "500-no-dial-retry"
    [
      resp_json ~status:500 "boom";
      resp_json ~status:500 "boom";
      resp_json ~status:500 "boom";
    ];
  run_dial "dial-ok"
    [
      resp_json ~session:"sess-d2"
        (rpc_result 1 (init_result ~capabilities:full_caps ()));
    ]

let sc_session_expiry () =
  print_line "== session expiry";
  let run label tools_responses =
    reset
      (legacy_rules
         ~extra:
           [
             P.rule "POST" url ~body_contains:"\"method\":\"tools/list\""
               tools_responses;
             P.rule "DELETE" url [ resp_json "" ];
           ]
         ());
    let outcome = connect_legacy (legacy_config ~protocol:Mcp.Legacy ()) in
    print_line (render_connect outcome);
    let client = must_connect outcome in
    quiesce ();
    (match R.tools_list ~timeout_ms:5000 client with
     | Ok tools -> print_line (Printf.sprintf "TOOLS %d" (List.length tools))
     | Error error -> print_line (err_render error));
    drain ();
    (match R.tools_list ~timeout_ms:5000 client with
     | Ok tools -> print_line (Printf.sprintf "TOOLS %d" (List.length tools))
     | Error error -> print_line (err_render error));
    drain ();
    R.close client;
    drain ();
    print_line (Printf.sprintf "EXPIRYCASE %s done" label)
  in
  run "404-plain" [ resp_json ~status:404 "session gone" ];
  run "400-restart"
    [ resp_json ~status:400 "Bad Request: Server not initialized" ];
  run "400-nosession"
    [ resp_json ~status:400 "No valid session ID provided" ];
  run "404-method-not-found"
    [
      resp_json ~status:404
        "{\"jsonrpc\":\"2.0\",\"id\":2,\"error\":{\"code\":-32601,\"message\":\"Method not found\"}}";
    ];
  run "400-other" [ resp_json ~status:400 "some other bad request" ];
  run "403-scope" [ resp_json ~status:403 "insufficient scope" ]

let sc_request_engine () =
  print_line "== request engine";
  let run label call_response ?(elicit = []) ?(timeout_ms = 5000) () =
    reset
      (legacy_rules
         ~extra:
           [
             P.rule "POST" url ~body_contains:"\"method\":\"tools/call\""
               [ call_response ];
             P.rule "POST" url ~body_contains:"\"id\":95"
               [ resp_json ~status:202 "" ];
             P.rule "POST" url ~body_contains:"\"id\":96"
               [ resp_json ~status:202 "" ];
             P.rule "DELETE" url [ resp_json "" ];
           ]
         ());
    elicit_queue := elicit;
    form_counter := 0;
    let outcome = connect_legacy ~elicitation:true (legacy_config ~protocol:Mcp.Legacy ()) in
    print_line (render_connect outcome);
    let client = must_connect outcome in
    quiesce ();
    let outcome =
      try
        Ok
          (R.tools_call ~timeout_ms client ~name:"echo"
             ~arguments:(Some (parse_json "{\"msg\":\"hi\"}")))
      with Failure message -> Error message
    in
    drain ();
    print_line
      (Printf.sprintf "REQCASE %s -> %s" label
         (match outcome with
          | Ok (Ok result) -> render_call result
          | Ok (Error error) -> err_render error
          | Error message ->
              err_render (R.Rpc ("raised:" ^ Printexc.to_string (Failure message)))));
    close_quiet client;
    drain ()
  in
  run "sse-ping-then-reply"
    (resp_sse
       [
         sse_event (server_request 95 "ping" "{}");
         sse_event ~delay:10
           (rpc_result 2 "{\"content\":[{\"type\":\"text\",\"text\":\"pong\"}]}");
       ])
    ();
  run "sse-elicit-then-reply"
    (resp_sse
       [
         sse_event
           (server_request 96 "elicitation/create"
              "{\"message\":\"Mid\",\"requestedSchema\":{\"type\":\"object\",\"properties\":{\"v\":{\"type\":\"string\"}}}}");
         sse_event ~delay:10
           (rpc_result 2 "{\"content\":[{\"type\":\"text\",\"text\":\"after elicit\"}]}");
       ])
    ~elicit:[ Answered "{\"v\":\"x\"}" ] ();
  run "sse-wrong-id-then-reply"
    (resp_sse
       [
         sse_event (rpc_result 77 "{\"content\":[]}");
         sse_event ~delay:10 (rpc_result 2 "{\"content\":[{\"type\":\"text\",\"text\":\"right\"}]}");
       ])
    ();
  run "reply-lost"
    (resp_sse [ sse_event (notification "notifications/progress" "{}") ])
    ();
  run "event-timeout" (resp_sse ~hang:true []) ~timeout_ms:400 ();
  run "head-timeout"
    (P.response [ P.chunk 900 (head () ^ rpc_result 2 "{\"content\":[]}") ])
    ~timeout_ms:400 ();
  run "rpc-error-data"
    (resp_json
       "{\"jsonrpc\":\"2.0\",\"id\":2,\"error\":{\"code\":-32602,\"message\":\"bad params\",\"data\":{\"x\":1}}}")
    ();
  run "rpc-error-nocode"
    (resp_json
       "{\"jsonrpc\":\"2.0\",\"id\":2,\"error\":{\"message\":\"plain\"}}")
    ();
  run "rpc-error-nomessage"
    (resp_json
       "{\"jsonrpc\":\"2.0\",\"id\":2,\"error\":{\"code\":-32000}}")
    ();
  run "reply-no-result" (resp_json "{\"jsonrpc\":\"2.0\",\"id\":2}") ();
  run "reply-result-array" (resp_json (rpc_result 2 "[1,2]")) ();
  run "json-chunked"
    (resp_json_chunks
       [ (0, "{\"jsonrpc\":\"2.0\",\"id\":2,\"res"); (10, "ult\":{\"content\":[{\"type\":\"text\",\"text\":\"split\"}]}}") ])
    ();
  run "sse-trailing-no-blank"
    (P.response
       [
         P.chunk 0
           (head ~content_type:"text/event-stream" ()
           ^ "data: " ^ rpc_result 2 "{\"content\":[{\"type\":\"text\",\"text\":\"trail\"}]}");
       ])
    ();
  run "http-500-retry"
    (resp_json ~status:500 "call boom")
    ();
  (* 500 retry needs two more responses on the same rule; the
     run above consumed the default after exhaustion. Do a
     dedicated retry-success case. *)
  reset
    (legacy_rules
       ~extra:
         [
           P.rule "POST" url ~body_contains:"\"method\":\"tools/call\""
             [
               resp_json ~status:503 "busy";
               resp_json
                 (rpc_result 3 "{\"content\":[{\"type\":\"text\",\"text\":\"second try\"}]}");
             ];
           P.rule "DELETE" url [ resp_json "" ];
         ]
       ());
  let outcome = connect_legacy (legacy_config ~protocol:Mcp.Legacy ()) in
  print_line (render_connect outcome);
  let client = must_connect outcome in
  quiesce ();
  (match
     R.tools_call ~timeout_ms:5000 client ~name:"echo"
       ~arguments:(Some (parse_json "{\"msg\":\"hi\"}"))
   with
   | Ok result -> print_line (render_call result)
   | Error error -> print_line (err_render error));
  drain ();
  close_quiet client;
  drain ()

let sc_notify_http () =
  print_line "== notify http";
  reset
    (legacy_rules
       ~extra:
         [
           P.rule "POST" url ~body_contains:"notifications/custom"
             [
               resp_json ~status:202 "";
               resp_json ~status:500 "notify boom";
               resp_json ~status:401
                 ~extra:[ ("www-authenticate", "Bearer scope=\"n\"") ]
                 "unauthorized";
               resp_json ~status:202 "";
             ];
           P.rule "DELETE" url [ resp_json "" ];
         ]
       ());
  provider_token := Some "tok-n";
  unauthorized_queue :=
    [ { ok = true; error = ""; set_token = true; token = "tok-n2" } ];
  let outcome =
    connect_legacy ~provider_kind:1 (legacy_config ~protocol:Mcp.Legacy ())
  in
  print_line (render_connect outcome);
  let client = must_connect outcome in
  quiesce ();
  let notify () =
    print_line
      (match
         R.notify client ~timeout_ms:5000 "notifications/custom"
           (parse_json "{\"x\":1}")
       with
       | Ok () -> "NOTIFY ok"
       | Error error -> err_render error);
    drain ()
  in
  notify ();
  notify ();
  notify ();
  close_quiet client;
  drain ();
  (* Direct http_request surface. *)
  let http_run label ?(curl_path = "curl") ?(timeout_ms = 5000) rules =
    reset rules;
    let outcome =
      R.http_request ~curl_path ~method_name:"POST" ~url
        ~headers:[ ("content-type", "application/json"); ("x-a", "1") ]
        ~body:"{\"k\":1}" ~timeout_ms ()
    in
    drain ();
    print_line
      (Printf.sprintf "HTTPREQ %s -> %s" label
         (match outcome with
          | Ok (response : R.http_response) ->
              Printf.sprintf "ok status=%d headers=[%s] body=%s" response.status
                (render_pairs response.headers) (esc response.body)
          | Error error -> err_render error))
  in
  http_run "ok"
    [ P.rule "POST" url [ resp_json ~extra:[ ("x-custom", "v1") ] "{\"ok\":true}" ] ];
  http_run "1xx-skip"
    [
      P.rule "POST" url
        [
          P.response
            [
              P.chunk 0
                "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\ncontent-type: application/json\r\n\r\n{\"ok\":1}";
            ];
        ];
    ];
  http_run "exit-stderr"
    [
      P.rule "POST" url
        [
          P.response ~stderr:"curl: (7) Failed to connect\n" ~status_kind:0
            ~status_code:7 [];
        ];
    ];
  http_run "exit-nostderr"
    [ P.rule "POST" url [ P.response ~status_kind:0 ~status_code:3 [] ] ];
  http_run "signaled"
    [ P.rule "POST" url [ P.response ~status_kind:1 ~status_code:9 [] ] ];
  http_run "timeout"
    [ P.rule "POST" url [ P.response [ P.chunk 900 (head () ^ "{}") ] ] ]
    ~timeout_ms:400;
  http_run "missing-curl" [] ~curl_path:"/nonexistent/curl";
  http_run "partial-head-timeout"
    [
      P.rule "POST" url
        [ P.response ~hang:true [ P.chunk 0 "HTTP/1.1 200 OK\r\ncontent-type: applic" ] ];
    ]
    ~timeout_ms:400;
  http_run "chunked-body"
    [
      P.rule "POST" url
        [
          resp_json_chunks [ (0, "{\"a\""); (10, ":1}"); (10, "tail") ];
        ];
    ]

let modern_caps =
  "{\"tools\":{\"listChanged\":true},\"prompts\":{},\"resources\":{\"listChanged\":true},\"extensions\":{\"io.modelcontextprotocol/events\":{\"listChanged\":true},\"io.modelcontextprotocol/skills\":{}}}"

let discover_result ?(caps = modern_caps) () =
  Printf.sprintf
    "{\"supportedVersions\":[\"2026-07-28\"],\"capabilities\":%s,\"instructions\":\"Modern hi\",\"_meta\":{\"io.modelcontextprotocol/serverInfo\":{\"name\":\"m\",\"title\":\"Modern Title\"}}}"
    caps

let modern_rules ?(caps = modern_caps) ?(listen_responses = []) ?(extra = []) () =
  [
    P.rule "POST" url ~body_contains:"\"method\":\"server/discover\""
      [ resp_json (rpc_result 1 (discover_result ~caps ())) ];
    P.rule "POST" url ~body_contains:"subscriptions/listen" listen_responses;
  ]
  @ extra

let ack_event =
  sse_event (notification "notifications/subscriptions/acknowledged" "{}")

let sc_modern_basic () =
  print_line "== modern basic";
  reset
    (modern_rules
       ~listen_responses:
         [
           resp_sse
             [
               ack_event;
               sse_event ~delay:5
                 (notification "notifications/tools/list_changed" "{}");
               sse_event ~delay:5
                 (notification "notifications/events/list_changed" "{}");
             ];
           resp_sse ~hang:true
             [
               ack_event;
               sse_event ~delay:5
                 (notification "notifications/resources/list_changed" "{}");
             ];
         ]
       ~extra:
         [
           P.rule "POST" url ~body_contains:"\"method\":\"events/list\""
             [
               resp_json
                 (rpc_result 3
                    "{\"events\":[{\"name\":\"tick\",\"delivery\":[\"push\"],\"inputSchema\":{\"type\":\"object\",\"properties\":{\"n\":{\"type\":\"integer\"}},\"required\":[\"n\"]},\"payloadSchema\":{\"type\":\"object\",\"properties\":{\"v\":{\"type\":\"string\"}},\"required\":[\"v\"]}}]}");
             ];
           P.rule "POST" url ~body_contains:"\"method\":\"tools/list\""
             [
               resp_json
                 (rpc_result 5
                    (Printf.sprintf "{\"tools\":[%s,%s]}" echo_tool
                       (tool_json "hdr" ~title:"Headered"
                          "{\"type\":\"object\",\"properties\":{\"tenant\":{\"type\":\"string\",\"x-mcp-header\":\"X-Tenant\"},\"count\":{\"type\":\"integer\",\"x-mcp-header\":\"X-Count\"}}}")));
               resp_json
                 (rpc_result 7
                    (Printf.sprintf "{\"tools\":[%s,%s]}" echo_tool
                       (tool_json "hdr" ~title:"Headered"
                          "{\"type\":\"object\",\"properties\":{\"tenant\":{\"type\":\"string\",\"x-mcp-header\":\"X-Tenant\"},\"count\":{\"type\":\"integer\",\"x-mcp-header\":\"X-Count\"}}}")));
             ];
           P.rule "POST" url ~body_contains:"\"name\":\"hdr\""
             [
               resp_json (rpc_error 6 (-32020) "header mismatch");
               resp_json
                 (rpc_result 8
                    "{\"content\":[{\"type\":\"text\",\"text\":\"headered ok\"}]}");
             ];
           P.rule "POST" url ~body_contains:"\"name\":\"echo\""
             [
               resp_json
                 (rpc_result 9
                    "{\"content\":[{\"type\":\"text\",\"text\":\"modern echo\"}]}");
             ];
         ]
       ());
  let outcome =
    connect_legacy (legacy_config ~protocol:Mcp.V2026_07_28 ())
  in
  print_line (render_connect outcome);
  let client = must_connect outcome in
  pump_until "subscriptions/listen" 2;
  quiesce ();
  (match R.tools_list ~timeout_ms:5000 client with
   | Ok tools -> List.iter (fun tool -> print_line (render_tool tool)) tools
   | Error error -> print_line (err_render error));
  drain ();
  (match
     R.tools_call ~timeout_ms:5000 client ~name:"hdr"
       ~arguments:(Some (parse_json "{\"tenant\":\"acme\",\"count\":42}"))
   with
   | Ok result -> print_line (render_call result)
   | Error error -> print_line (err_render error));
  drain ();
  (match
     R.tools_call ~session_id:"sess-xyz" ~timeout_ms:5000 client ~name:"echo"
       ~arguments:(Some (parse_json "{\"msg\":\"yo\"}"))
   with
   | Ok result -> print_line (render_call result)
   | Error error -> print_line (err_render error));
  drain ();
  R.close client;
  drain ();
  quiesce ()

let sc_modern_listen_refused () =
  print_line "== modern listen refused";
  let run label listen_response ?(expect_listens = 1) () =
    reset (modern_rules ~listen_responses:[ listen_response ] ());
    let outcome =
      connect_legacy (legacy_config ~protocol:Mcp.V2026_07_28 ())
    in
    print_line (render_connect outcome);
    let client = must_connect outcome in
    pump_until "subscriptions/listen" expect_listens;
    quiesce ();
    print_line
      (Printf.sprintf "LISTENCASE %s listens=%d" label
         (count_occurrences "subscriptions/listen"));
    close_quiet client;
    drain ()
  in
  run "http-400" (resp_json ~status:400 "listen refused") ();
  run "rpc-error"
    (resp_sse [ sse_event (rpc_error 2 (-32601) "Method not found") ]) ();
  (* Closed: backoff, relist callbacks, reopen; the second
     listen meets the default 500 and refuses. *)
  run "closed-reopen"
    (resp_sse [ sse_event (rpc_result 2 "{}") ])
    ~expect_listens:2 ()

let sc_input_required () =
  print_line "== input required";
  let run label call_responses ?(elicit = []) ?(elicitation = true)
      ?(roots = true) () =
    reset
      (legacy_rules
         ~extra:
           [
             P.rule "POST" url ~body_contains:"\"method\":\"tools/call\""
               call_responses;
             P.rule "DELETE" url [ resp_json "" ];
           ]
         ());
    elicit_queue := elicit;
    form_counter := 0;
    let outcome =
      connect_legacy ~elicitation ~roots (legacy_config ~protocol:Mcp.Legacy ())
    in
    print_line (render_connect outcome);
    let client = must_connect outcome in
    quiesce ();
    let outcome =
      try
        Ok
          (R.tools_call ~timeout_ms:5000 client ~name:"echo"
             ~arguments:(Some (parse_json "{\"msg\":\"hi\"}")))
      with Failure message -> Error message
    in
    drain ();
    print_line
      (Printf.sprintf "INPUTCASE %s -> %s" label
         (match outcome with
          | Ok (Ok result) -> render_call result
          | Ok (Error error) -> err_render error
          | Error message ->
              err_render (R.Rpc ("raised:" ^ Printexc.to_string (Failure message)))));
    close_quiet client;
    drain ()
  in
  run "elicit-accept"
    [
      resp_json
        (rpc_result 2
           "{\"resultType\":\"input_required\",\"requestState\":\"state-1\",\"inputRequests\":{\"ask1\":{\"method\":\"elicitation/create\",\"params\":{\"message\":\"Need name\",\"requestedSchema\":{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"}},\"required\":[\"name\"]}}}}}");
      resp_json
        (rpc_result 3 "{\"content\":[{\"type\":\"text\",\"text\":\"got it\"}]}");
    ]
    ~elicit:[ Answered "{\"name\":\"bob\"}" ] ();
  run "elicit-decline"
    [
      resp_json
        (rpc_result 2
           "{\"resultType\":\"input_required\",\"inputRequests\":{\"ask1\":{\"method\":\"elicitation/create\",\"params\":{\"message\":\"Need name\",\"requestedSchema\":{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"}}}}}}}");
      resp_json
        (rpc_result 3 "{\"content\":[{\"type\":\"text\",\"text\":\"declined path\"}]}");
    ]
    ~elicit:[ Not_answered ] ();
  run "elicit-no-handler"
    [
      resp_json
        (rpc_result 2
           "{\"resultType\":\"input_required\",\"inputRequests\":{\"ask1\":{\"method\":\"elicitation/create\",\"params\":{\"message\":\"Need name\",\"requestedSchema\":{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"}}}}}}}");
    ]
    ~elicitation:false ();
  run "elicit-raise"
    [
      resp_json
        (rpc_result 2
           "{\"resultType\":\"input_required\",\"inputRequests\":{\"ask1\":{\"method\":\"elicitation/create\",\"params\":{\"message\":\"Need name\",\"requestedSchema\":{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"}}}}}}}");
    ]
    ~elicit:[ Raise "handler exploded" ] ();
  run "roots"
    [
      resp_json
        (rpc_result 2
           "{\"resultType\":\"input_required\",\"inputRequests\":{\"r1\":{\"method\":\"roots/list\",\"params\":{}}}}");
      resp_json
        (rpc_result 3 "{\"content\":[{\"type\":\"text\",\"text\":\"rooted\"}]}");
    ]
    ();
  run "roots-disabled"
    [
      resp_json
        (rpc_result 2
           "{\"resultType\":\"input_required\",\"inputRequests\":{\"r1\":{\"method\":\"roots/list\",\"params\":{}}}}");
    ]
    ~roots:false ();
  run "unknown-method"
    [
      resp_json
        (rpc_result 2
           "{\"resultType\":\"input_required\",\"inputRequests\":{\"u1\":{\"method\":\"sampling/createMessage\",\"params\":{}}}}");
    ]
    ();
  run "no-method"
    [
      resp_json
        (rpc_result 2
           "{\"resultType\":\"input_required\",\"inputRequests\":{\"u1\":{\"params\":{}}}}");
    ]
    ();
  run "double-round"
    [
      resp_json
        (rpc_result 2
           "{\"resultType\":\"input_required\",\"inputRequests\":{\"a\":{\"method\":\"elicitation/create\",\"params\":{\"message\":\"One\",\"requestedSchema\":{\"type\":\"object\",\"properties\":{\"x\":{\"type\":\"string\"}}}}}}}");
      resp_json
        (rpc_result 3
           "{\"resultType\":\"input_required\",\"inputRequests\":{\"b\":{\"method\":\"elicitation/create\",\"params\":{\"message\":\"Two\",\"requestedSchema\":{\"type\":\"object\",\"properties\":{\"y\":{\"type\":\"string\"}}}}}}}");
      resp_json
        (rpc_result 4 "{\"content\":[{\"type\":\"text\",\"text\":\"two rounds\"}]}");
    ]
    ~elicit:[ Answered "{\"x\":\"1\"}"; Answered "{\"y\":\"2\"}" ] ()

let sc_get_lifecycle () =
  print_line "== get lifecycle";
  let run label get_responses ?(expect_gets = 1) () =
    reset
      ([
         P.rule "POST" url ~body_contains:"\"method\":\"initialize\""
           [
             resp_json ~session:"sess-g"
               (rpc_result 1 (init_result ~capabilities:full_caps ()));
           ];
         P.rule "POST" url ~body_contains:"notifications/initialized"
           [ resp_json ~status:202 "" ];
         P.rule "GET" url get_responses;
         P.rule "DELETE" url [ resp_json "" ];
       ]);
    let outcome = connect_legacy (legacy_config ~protocol:Mcp.Legacy ()) in
    print_line (render_connect outcome);
    let client = must_connect outcome in
    pump_until "HTTP GET" expect_gets;
    quiesce ();
    print_line
      (Printf.sprintf "GETCASE %s gets=%d" label (count_occurrences "HTTP GET"));
    close_quiet client;
    drain ()
  in
  run "405-refused" [ resp_json ~status:405 "no stream" ] ();
  run "404-refused" [ resp_json ~status:404 "no stream" ] ();
  run "500-then-ok"
    [
      resp_json ~status:500 "stream boom";
      resp_sse ~hang:true
        [
          sse_event ~delay:5
            (notification "notifications/resources/list_changed" "{}");
        ];
    ]
    ~expect_gets:2 ();
  run "eof-then-ok"
    [
      resp_sse [];
      resp_sse ~hang:true
        [
          sse_event ~delay:5
            (notification "notifications/tools/list_changed" "{}");
        ];
    ]
    ~expect_gets:2 ()

let tick_type =
  "{\"name\":\"tick\",\"description\":\"Ticks\",\"delivery\":[\"push\"],\"inputSchema\":{\"type\":\"object\",\"properties\":{\"n\":{\"type\":\"integer\"}},\"required\":[\"n\"]},\"payloadSchema\":{\"type\":\"object\",\"properties\":{\"v\":{\"type\":\"string\"}},\"required\":[\"v\"]}}"

let poller_type =
  "{\"name\":\"poller\",\"delivery\":[\"poll\"],\"inputSchema\":{},\"payloadSchema\":{}}"

let hdr_type =
  "{\"name\":\"hdr\",\"delivery\":[\"push\"],\"inputSchema\":{\"type\":\"object\",\"properties\":{\"t\":{\"type\":\"string\",\"x-mcp-header\":\"X-T\"}}},\"payloadSchema\":{}}"

let event_notif method_name sub fields =
  notification method_name
    (Printf.sprintf
       "{\"_meta\":{\"io.modelcontextprotocol/subscriptionId\":\"%s\"}%s}" sub
       fields)

let sc_events () =
  print_line "== events";
  let listen_events =
    [
      ack_event;
      sse_event ~delay:5 ~wait_for:"\"method\":\"events/stream\""
        (event_notif "notifications/events/active" "6"
           ",\"cursor\":\"c0\",\"heartbeatMs\":30000");
      sse_event ~delay:5
        (event_notif "notifications/events/event" "6"
           ",\"eventId\":\"e1\",\"name\":\"tick\",\"timestamp\":\"2026-01-01T00:00:00Z\",\"data\":{\"v\":\"x\"},\"cursor\":\"c1\"");
      sse_event ~delay:5
        (event_notif "notifications/events/event" "6"
           ",\"eventId\":\"e2\",\"name\":\"tick\",\"timestamp\":\"2026-01-01T00:00:01Z\",\"data\":{\"v\":5},\"cursor\":\"c2\"");
      sse_event ~delay:5
        (event_notif "notifications/events/heartbeat" "6" ",\"cursor\":\"c2\"");
      sse_event ~delay:5
        (event_notif "notifications/events/event" "6"
           ",\"eventId\":\"e3\",\"name\":\"other\",\"timestamp\":\"2026-01-01T00:00:02Z\",\"data\":{\"v\":\"y\"},\"cursor\":\"c3\"");
      sse_event ~delay:5
        (event_notif "notifications/events/event" "6"
           ",\"eventId\":\"e4\",\"name\":\"tick\",\"timestamp\":\"2026-01-01T00:00:03Z\",\"data\":{\"v\":\"z\"},\"cursor\":\"c4\"");
    ]
  in
  reset
    (modern_rules
       ~listen_responses:[ resp_sse ~hang:true listen_events ]
       ~extra:
         [
           P.rule "POST" url ~body_contains:"\"method\":\"events/list\""
             [
               resp_json
                 (rpc_result 3
                    (Printf.sprintf "{\"events\":[%s,%s,{\"name\":\"broken\"}],\"nextCursor\":\"p2\"}"
                       tick_type poller_type));
               resp_json
                 (rpc_result 4
                    (Printf.sprintf "{\"events\":[%s]}" hdr_type));
               resp_json
                 (rpc_result 5
                    (Printf.sprintf "{\"events\":[%s,%s,%s]}" tick_type
                       poller_type hdr_type));
             ];
           P.rule "POST" url ~body_contains:"\"method\":\"events/stream\""
             [
               resp_sse [ sse_event ~delay:400 (rpc_result 6 "{}") ];
             ];
         ]
       ());
  let outcome =
    connect_legacy (legacy_config ~protocol:Mcp.V2026_07_28 ())
  in
  print_line (render_connect outcome);
  let client = must_connect outcome in
  pump_until "subscriptions/listen" 1;
  quiesce ();
  (match R.events_list ~timeout_ms:5000 client with
   | Ok types ->
       List.iter (fun event_type -> print_line (render_event_type event_type)) types
   | Error error -> print_line (err_render error));
  drain ();
  let check label name arguments =
    print_line
      (Printf.sprintf "CHECK %s -> %s" label
         (match
            R.events_check ~timeout_ms:5000 client ~name ~arguments
          with
          | Ok () -> "ok"
          | Error error -> render_event_stream_error error));
    drain ()
  in
  check "tick-ok" "tick" (Some (parse_json "{\"n\":1}"));
  check "tick-mismatch" "tick" (Some (parse_json "{\"n\":\"x\"}"));
  check "tick-noargs" "tick" None;
  check "poller" "poller" None;
  check "unknown" "nope" None;
  delivered := [];
  (match
     R.events_stream ~timeout_ms:5000 client ~name:"tick"
       ~arguments:(parse_json "{\"n\":1}") ~on_message ()
   with
   | Ok () -> print_line "STREAM ok"
   | Error error ->
       print_line ("STREAM " ^ render_event_stream_error error));
  drain ();
  print_line
    (Printf.sprintf "DELIVERED [%s]" (String.concat "|" !delivered));
  close_quiet client;
  drain ()

let sc_events_stream_cases () =
  print_line "== events stream cases";
  let run label listen_events stream_responses ?cursor ?max_age_ms
      ?(name = "tick") ?(arguments = Some "{\"n\":1}") () =
    reset
      (modern_rules
         ~listen_responses:[ resp_sse ~hang:true (ack_event :: listen_events) ]
         ~extra:
           [
             P.rule "POST" url ~body_contains:"\"method\":\"events/list\""
               [
                 resp_json
                   (rpc_result 3
                      (Printf.sprintf "{\"events\":[%s,%s]}" tick_type hdr_type));
                 resp_json
                   (rpc_result 5
                      (Printf.sprintf "{\"events\":[%s,%s]}" tick_type hdr_type));
               ];
             P.rule "POST" url ~body_contains:"\"method\":\"events/stream\""
               stream_responses;
           ]
         ());
    let outcome =
      connect_legacy (legacy_config ~protocol:Mcp.V2026_07_28 ())
    in
    print_line (render_connect outcome);
    let client = must_connect outcome in
    pump_until "subscriptions/listen" 1;
    quiesce ();
    (match R.events_list ~timeout_ms:5000 client with
     | Ok _ -> print_line "LIST ok"
     | Error error -> print_line (err_render error));
    drain ();
    delivered := [];
    (match
       R.events_stream ~timeout_ms:8000 client ~name
         ?arguments:(Option.map parse_json arguments) ?cursor ?max_age_ms
         ~on_message ()
     with
     | Ok () -> print_line "STREAM ok"
     | Error error ->
         print_line ("STREAM " ^ render_event_stream_error error));
    drain ();
    print_line
      (Printf.sprintf "STREAMCASE %s delivered=[%s]" label
         (String.concat "|" !delivered));
    close_quiet client;
    drain ()
  in
  run "terminated"
    [
      sse_event ~delay:5 ~wait_for:"\"method\":\"events/stream\""
        (event_notif "notifications/events/active" "4"
           ",\"heartbeatMs\":30000");
      sse_event ~delay:5
        (event_notif "notifications/events/event" "4"
           ",\"eventId\":\"e1\",\"name\":\"tick\",\"timestamp\":\"2026-01-01T00:00:00Z\",\"data\":{\"v\":\"x\"}");
      sse_event ~delay:5
        (event_notif "notifications/events/terminated" "4"
           ",\"error\":{\"code\":-32001,\"message\":\"stream done\"}");
    ]
    [ resp_sse [ sse_event ~delay:400 (rpc_result 4 "{}") ] ]
    ();
  run "error-message"
    [
      sse_event ~delay:5 ~wait_for:"\"method\":\"events/stream\""
        (event_notif "notifications/events/error" "4"
           ",\"error\":{\"code\":-32000,\"message\":\"soft error\",\"data\":{\"x\":1}}");
    ]
    [ resp_sse [ sse_event ~delay:200 (rpc_result 4 "{}") ] ]
    ();
  run "rejected-32024" []
    [ resp_json (rpc_error 4 (-32024) "no such stream") ]
    ();
  run "rejected-32601" []
    [ resp_json (rpc_error 4 (-32601) "Method not found") ]
    ();
  run "failed-rpc" []
    [ resp_json (rpc_error 4 (-32000) "generic failure") ]
    ();
  run "failed-http" [] [ resp_json ~status:500 "stream boom" ] ();
  run "header-retry"
    [
      sse_event ~delay:5 ~wait_for:"\"id\":6,\"method\":\"events/stream\""
        (event_notif "notifications/events/active" "6"
           ",\"heartbeatMs\":30000");
      sse_event ~delay:5
        (event_notif "notifications/events/event" "6"
           ",\"eventId\":\"h1\",\"name\":\"hdr\",\"timestamp\":\"2026-01-01T00:00:00Z\",\"data\":{}");
    ]
    [
      resp_json (rpc_error 4 (-32020) "header mismatch");
      resp_sse [ sse_event ~delay:200 (rpc_result 6 "{}") ];
    ]
    ~name:"hdr" ~arguments:(Some "{\"t\":\"acme\"}") ();
  run "silence"
    [
      sse_event ~delay:5 ~wait_for:"\"method\":\"events/stream\""
        (event_notif "notifications/events/active" "4" ",\"heartbeatMs\":1000");
    ]
    [ resp_sse [ sse_event ~delay:4000 (rpc_result 4 "{}") ] ]
    ();
  run "cursor-default-age" []
    [ resp_sse [ sse_event ~delay:50 (rpc_result 4 "{}") ] ]
    ~cursor:(Some "c9") ();
  run "cursor-null" []
    [ resp_sse [ sse_event ~delay:50 (rpc_result 4 "{}") ] ]
    ~cursor:None ();
  run "max-age" []
    [ resp_sse [ sse_event ~delay:50 (rpc_result 4 "{}") ] ]
    ~cursor:(Some "c9") ~max_age_ms:5000 ();
  run "unknown-name" [] [] ~name:"nope" ~arguments:None ();
  (* Legacy client: events not offered. *)
  reset (legacy_rules ());
  let outcome = connect_legacy (legacy_config ~protocol:Mcp.Legacy ()) in
  print_line (render_connect outcome);
  let client = must_connect outcome in
  quiesce ();
  (match R.events_list ~timeout_ms:5000 client with
   | Ok _ -> print_line "LIST ok"
   | Error error -> print_line (err_render error));
  drain ();
  (match
     R.events_stream ~timeout_ms:5000 client ~name:"tick" ~on_message ()
   with
   | Ok () -> print_line "STREAM ok"
   | Error error -> print_line ("STREAM " ^ render_event_stream_error error));
  drain ();
  close_quiet client;
  drain ()

let sc_skills () =
  print_line "== skills";
  let skill_text = "---\nname: alpha\ndescription: Alpha skill\n---\nBody text.\n" in
  let notes_text = "notes" in
  let alpha_json =
    Printf.sprintf
      "{\"uri\":\"skill://alpha/SKILL.md\",\"frontmatter\":{\"name\":\"alpha\",\"description\":\"Alpha skill\"},\"resources\":[{\"uri\":\"skill://alpha/SKILL.md\",\"digest\":\"sha256:%s\",\"size\":%d},{\"uri\":\"skill://alpha/notes.txt\",\"digest\":\"sha256:%s\",\"size\":%d}]}"
      (Provider_bedrock.sha256_hex skill_text) (String.length skill_text)
      (Provider_bedrock.sha256_hex notes_text) (String.length notes_text)
  in
  let dyn_json =
    "{\"uri\":\"skill://dyn/SKILL.md\",\"frontmatter\":{\"name\":\"dyn\",\"description\":\"Dyn skill\"},\"resources\":\"dynamic\"}"
  in
  let read_result id uri text =
    resp_json
      (rpc_result id
         (Printf.sprintf
            "{\"contents\":[{\"uri\":\"%s\",\"text\":%s,\"mimeType\":\"text/plain\"}]}"
            uri (Json.to_string (Json.String text))))
  in
  reset
    (modern_rules
       ~listen_responses:[ resp_sse ~hang:true [ ack_event ] ]
       ~extra:
         [
           P.rule "POST" url ~body_contains:"\"method\":\"skills/list\""
             [
               resp_json
                 (rpc_result 3
                    (Printf.sprintf "{\"skills\":[%s,%s,{\"uri\":\"bad\"}]}"
                       alpha_json dyn_json));
             ];
           P.rule "POST" url ~body_contains:"\"method\":\"skills/get\""
             [
               resp_json
                 (rpc_result 4 (Printf.sprintf "{\"skill\":%s}" dyn_json));
               resp_json (rpc_result 5 alpha_json);
               resp_json (rpc_result 6 "{\"uri\":\"bad\"}");
               resp_json
                 (rpc_result 12 (Printf.sprintf "{\"skill\":%s}" dyn_json));
             ];
           P.rule "POST" url ~body_contains:"\"uri\":\"skill://alpha/SKILL.md\""
             [
               read_result 7 "skill://alpha/SKILL.md" skill_text;
               read_result 10 "skill://alpha/SKILL.md"
                 "---\nname: alpha\ndescription: Alpha skill\n---\nBody text!\n";
             ];
           P.rule "POST" url ~body_contains:"\"uri\":\"skill://alpha/notes.txt\""
             [ read_result 8 "skill://alpha/notes.txt" notes_text ];
           P.rule "POST" url ~body_contains:"\"uri\":\"skill://alpha/other.txt\""
             [ read_result 9 "skill://alpha/other.txt" "other" ];
           P.rule "POST" url ~body_contains:"\"uri\":\"skill://dyn/SKILL.md\""
             [ read_result 13 "skill://dyn/SKILL.md" "dyn body" ];
           P.rule "POST" url ~body_contains:"\"uri\":\"skill://alpha/missing.txt\""
             [
               resp_json
                 (rpc_result 11
                    "{\"contents\":[{\"uri\":\"skill://alpha/notes.txt\",\"text\":\"notes\"}]}");
             ];
         ]
       ());
  let outcome =
    connect_legacy (legacy_config ~protocol:Mcp.V2026_07_28 ())
  in
  print_line (render_connect outcome);
  let client = must_connect outcome in
  pump_until "subscriptions/listen" 1;
  quiesce ();
  let alpha =
    match R.skills_list ~timeout_ms:5000 client with
    | Ok skills ->
        List.iter (fun skill -> print_line (render_skill skill)) skills;
        List.find_opt (fun (skill : Mcp.skill) -> skill.uri = "skill://alpha/SKILL.md") skills
    | Error error ->
        print_line (err_render error);
        None
  in
  drain ();
  (match R.skills_get ~timeout_ms:5000 client ~uri:"skill://dyn/SKILL.md" with
   | Ok skill -> print_line (render_skill skill)
   | Error error -> print_line (err_render error));
  drain ();
  (match R.skills_get ~timeout_ms:5000 client ~uri:"skill://alpha/SKILL.md" with
   | Ok skill -> print_line (render_skill skill)
   | Error error -> print_line (err_render error));
  drain ();
  (match R.skills_get ~timeout_ms:5000 client ~uri:"skill://bad" with
   | Ok skill -> print_line (render_skill skill)
   | Error error -> print_line (err_render error));
  drain ();
  let render_read label outcome =
    print_line
      (Printf.sprintf "SKILLREAD %s -> %s" label
         (match outcome with
          | Ok (file : Mcp.skill_file) ->
              Printf.sprintf "ok uri=%s text=%s blob=%s" file.uri
                (opt_render file.text) (opt_render file.blob)
          | Error (`Failed message) -> "failed " ^ esc message
          | Error (`Mismatch (mismatch : Mcp.skill_mismatch)) ->
              Printf.sprintf "mismatch check=%s message=%s"
                (match mismatch.check with
                 | `Unlisted -> "unlisted"
                 | `Size -> "size"
                 | `Digest -> "digest"
                 | `Frontmatter -> "frontmatter")
                (esc mismatch.message)));
    drain ()
  in
  (match alpha with
   | None -> print_line "SKILLREAD no alpha"
   | Some alpha ->
       render_read "skill-md"
         (R.skills_read ~timeout_ms:5000 client alpha ());
       render_read "notes"
         (R.skills_read ~timeout_ms:5000 client alpha ~ref:"notes.txt" ());
       render_read "unlisted"
         (R.skills_read ~timeout_ms:5000 client alpha ~ref:"other.txt" ());
       render_read "digest"
         (R.skills_read ~timeout_ms:5000 client alpha ());
       render_read "not-served"
         (R.skills_read ~timeout_ms:5000 client alpha ~ref:"missing.txt" ()));
  (match
     R.skills_get ~timeout_ms:5000 client ~uri:"skill://dyn/SKILL.md"
   with
   | Ok dyn -> render_read "dyn" (R.skills_read ~timeout_ms:5000 client dyn ())
   | Error error -> print_line (err_render error));
  close_quiet client;
  drain ();
  (* Skills extension absent: not offered. *)
  reset
    (modern_rules ~caps:"{\"tools\":{},\"resources\":{}}"
       ~listen_responses:[ resp_sse ~hang:true [] ]
       ());
  let outcome =
    connect_legacy (legacy_config ~protocol:Mcp.V2026_07_28 ())
  in
  print_line (render_connect outcome);
  let client = must_connect outcome in
  quiesce ();
  (match R.skills_list ~timeout_ms:5000 client with
   | Ok _ -> print_line "SKILLS ok"
   | Error error -> print_line (err_render error));
  drain ();
  close_quiet client;
  drain ()

let sc_catalog_edges () =
  print_line "== catalog edges";
  reset
    (legacy_rules
       ~extra:
         [
           P.rule "POST" url ~body_contains:"\"method\":\"tools/list\""
             [
               resp_json (rpc_result 2 "\"not-an-object\"");
               resp_json (rpc_result 3 "{\"nextCursor\":\"\"}");
               resp_json
                 (rpc_result 4
                    (Printf.sprintf "{\"tools\":[%s],\"nextCursor\":\"\"}"
                       echo_tool));
               resp_json
                 (rpc_result 5
                    (Printf.sprintf "{\"tools\":[%s]}" echo_tool));
             ];
           P.rule "POST" url ~body_contains:"\"method\":\"prompts/list\""
             [
               resp_json ~status:503 "busy";
               resp_json
                 (rpc_result 7
                    "{\"prompts\":[{\"name\":\"p1\"}]}");
             ];
           P.rule "POST" url ~body_contains:"\"method\":\"prompts/get\""
             [ resp_json (rpc_result 8 "\"plain\"") ];
           P.rule "POST" url ~body_contains:"\"method\":\"resources/read\""
             [
               resp_json (rpc_result 9 "\"plain\"");
               resp_json (rpc_result 10 "{\"contents\":\"nope\"}");
             ];
           P.rule "DELETE" url [ resp_json "" ];
         ]
       ());
  let outcome = connect_legacy (legacy_config ~protocol:Mcp.Legacy ()) in
  print_line (render_connect outcome);
  let client = must_connect outcome in
  quiesce ();
  let tools label codemode =
    (match R.tools_list ~codemode ~timeout_ms:5000 client with
     | Ok tools ->
         print_line (Printf.sprintf "TOOLS %s %d" label (List.length tools));
         List.iter (fun tool -> print_line (render_tool tool)) tools
     | Error error -> print_line (err_render error));
    drain ()
  in
  tools "nonobject" true;
  tools "missing-key" true;
  tools "empty-cursor" true;
  tools "codemode-false" false;
  (match R.prompts_list ~timeout_ms:5000 client with
   | Ok prompts ->
       List.iter (fun prompt -> print_line (render_prompt prompt)) prompts
   | Error error -> print_line (err_render error));
  drain ();
  (match R.prompt_get ~timeout_ms:5000 client ~name:"p1" ~args:[] with
   | Ok result ->
       print_line
         (Printf.sprintf "PROMPTRESULT desc=%s messages=%d raw=%s"
            (opt_render result.description) (List.length result.messages)
            (Json.to_string result.raw))
   | Error error -> print_line (err_render error));
  drain ();
  (match R.read_resource ~timeout_ms:5000 client ~uri:"file:///x" with
   | Ok (Some content) ->
       print_line
         (Printf.sprintf "READ parts=%d" (List.length content.contents))
   | Ok None -> print_line "READ none"
   | Error error -> print_line (err_render error));
  drain ();
  (match R.read_resource ~timeout_ms:5000 client ~uri:"file:///x" with
   | Ok (Some content) ->
       print_line
         (Printf.sprintf "READ parts=%d" (List.length content.contents))
   | Ok None -> print_line "READ none"
   | Error error -> print_line (err_render error));
  drain ();
  close_quiet client;
  drain ();
  (* connect_remote plain wrapper. *)
  reset (legacy_rules ());
  (match
     R.connect_remote ~version:"9.9" ~directory:"/work/proj" ~name:"srv"
       ~global_timeout:None
       (legacy_config ~protocol:Mcp.Legacy ())
   with
   | Ok client ->
       print_line "PLAINCONNECT ok";
       close_quiet client
   | Error error -> print_line ("PLAINCONNECT " ^ err_render error));
  drain ();
  reset
    [
      P.rule "POST" url ~body_contains:"\"method\":\"initialize\""
        [ resp_json ~status:404 "gone" ];
    ];
  (match
     R.connect_remote ~directory:"/work/proj" ~name:"srv" ~global_timeout:None
       (legacy_config ~protocol:Mcp.Legacy ())
   with
   | Ok client ->
       print_line "PLAINCONNECT ok";
       close_quiet client
   | Error error -> print_line ("PLAINCONNECT " ^ err_render error));
  drain ()

let () =
  part_pure_www ();
  part_pure_errors ();
  part_pure_url ();
  part_pure_encode ();
  part_pure_oauth ();
  part_pure_callback_tokens ();
  part_pure_credential ();
  part_pure_authorize ();
  part_pure_auth_text ();
  part_pure_retrying ();
  part_pure_messages ();
  part_pure_mcp ();
  part_pure_elicitation ();
  part_pure_events_skills ();
  sc_legacy_basic ();
  sc_caps_gate ();
  sc_connect_failures ();
  sc_auto_fallbacks ();
  sc_dial_disabled ();
  sc_session_expiry ();
  sc_request_engine ();
  sc_notify_http ();
  sc_modern_basic ();
  sc_modern_listen_refused ();
  sc_input_required ();
  sc_get_lifecycle ();
  sc_events ();
  sc_events_stream_cases ();
  sc_skills ();
  sc_catalog_edges ();
  print_line "== done"
