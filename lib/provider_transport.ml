(* Provider HTTP transport, aligned with opencode
   packages/ai/src/route/{executor,executor-service,auth,send}.ts,
   packages/ai/src/schema/{options,errors}.ts and
   packages/core/src/model-retry.ts.

   Engine choice: system [curl] subprocess (see docs/TRANSPORT.md).
   The secret never appears in argv: headers go to curl through a
   config pipe inherited as /dev/fd/N, the JSON body through stdin.
   Response headers and body stream back on stdout ([curl -i -N]);
   this module enforces the original per-phase timeouts with select:
   headers default 300_000ms, chunk default 900_000ms, total
   unbounded unless set (a zero total means unbounded, [false] in
   the original disables a phase). *)

let default_headers_timeout_ms = 300_000
let default_chunk_timeout_ms = 900_000
let max_retries = 10
let max_timeout_retries = 3
let retry_after_max_ms = 15 * 60 * 1000

type timeouts = {
  total_ms : int option;
  headers_ms : int option;
  chunk_ms : int option;
}

let default_timeouts =
  {
    total_ms = None;
    headers_ms = Some default_headers_timeout_ms;
    chunk_ms = Some default_chunk_timeout_ms;
  }

(* [false] in the original disables a phase; here [None] does.
   A scalar timeout in the original is the total budget. *)
let timeouts_of_total total_ms =
  { default_timeouts with total_ms = (if total_ms = 0 then None else Some total_ms) }

type auth =
  | No_auth
  | Bearer of string
  | Header of string * string (* header name, raw secret *)
  | Api_key of { header : string; prefix : string; key : string }

(* Auth.apiKey defaults: authorization header gets "Bearer " prefix,
   any other header gets no prefix. *)
let api_key ?header ?prefix key =
  let header = Option.value header ~default:"authorization" in
  let prefix =
    match prefix with
    | Some p -> p
    | None ->
        if String.lowercase_ascii header = "authorization" then "Bearer "
        else ""
  in
  Api_key { header; prefix; key }

let openai_auth key = api_key key
let anthropic_auth key = api_key ~header:"x-api-key" key

type request = {
  url : string;
  body : string;
  headers : (string * string) list;
  auth : auth;
  timeouts : timeouts;
  curl_path : string;
  (* Media / realtime negotiation: non-POST methods and non-JSON
     bodies (multipart form, SDP). Defaults keep the chat shape. *)
  method_ : string;
  content_type : string;
  (* http.encoding: JSON body compression (request-encoding). *)
  encoding : Ai_core.Request_encoding.t option;
}

let make_request ~url ~body ?(headers = []) ?(auth = No_auth)
    ?(timeouts = default_timeouts) ?(curl_path = "curl")
    ?(method_ = "POST") ?(content_type = "application/json") ?encoding () =
  (* Request preparation sanitizes lone surrogates everywhere but
     the model (sanitize.test.ts); the JSON body is where message
     text, tool input/output and native land. Clean bodies pass
     through byte-identical. *)
  let body =
    if content_type = "application/json" then
      let sanitized = Ai_core.sanitize_surrogates body in
      if sanitized = body then body else sanitized
    else body
  in
  {
    url;
    body;
    headers;
    auth;
    timeouts;
    curl_path;
    method_;
    content_type;
    encoding;
  }

type error = {
  message : string;
  problem : string;
  status : int option;
  code : string option;
  retry_after_ms : int option;
  retryable : bool;
  scope : string option; (* "headers" | "chunk" | "total" *)
  timeout_ms : int option;
  headers : (string * string) list;
  (* AIError.reason retention: complete body, HTTP context, cause. *)
  body : string option;
  http : Provider_error.http_context option;
  cause : string option;
}

let make_error ~message ~problem ?status ?code ?retry_after_ms
    ?(retryable = false) ?scope ?timeout_ms ?(headers = []) ?body ?http
    ?cause () =
  {
    message;
    problem;
    status;
    code;
    retry_after_ms;
    retryable;
    scope;
    timeout_ms;
    headers;
    body;
    http;
    cause;
  }

type response_info = { status : int; headers : (string * string) list }

(* --- header helpers --- *)

let header_value name headers =
  let name = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.lowercase_ascii k = name then Some (String.trim v) else None)
    headers

let set_header headers (name, value) =
  let lower = String.lowercase_ascii name in
  List.filter (fun (k, _) -> String.lowercase_ascii k <> lower) headers
  @ [ (name, value) ]

(* Auth.apply: secret rendered into its header, replacing any
   existing value. Empty key and the "<redacted>" placeholder are
   MissingCredentialError in the original. *)
let auth_headers (request : request) =
  let secret_error key =
    if key = "" then
      Some
        (make_error ~message:"Missing auth credential: apiKey"
           ~problem:"auth" ())
    else if key = "<redacted>" then
      Some
        (make_error
           ~message:
             "The API key is the \"<redacted>\" placeholder a printed key \
              leaves"
           ~problem:"auth" ())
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

(* --- retry-after (executor.ts retryAfterMs) --- *)

(* executor.ts clampRetryAfterMs: ceil, bounded to
   [0, Number.MAX_SAFE_INTEGER]. *)
let clamp_retry_after ms =
  int_of_float (min 9007199254740991. (max 0. (ceil ms)))

let month_of_name = function
  | "Jan" -> 0
  | "Feb" -> 1
  | "Mar" -> 2
  | "Apr" -> 3
  | "May" -> 4
  | "Jun" -> 5
  | "Jul" -> 6
  | "Aug" -> 7
  | "Sep" -> 8
  | "Oct" -> 9
  | "Nov" -> 10
  | "Dec" -> 11
  | _ -> -1

(* IMF-fixdate, the only HTTP-date form providers send. *)
let parse_http_date value =
  try
    let parts = String.split_on_char ' ' value in
    match List.filter (fun p -> p <> "") parts with
    | [ _weekday; day; month; year; time; _zone ] -> (
        match String.split_on_char ':' time with
        | [ h; m; s ] ->
            let tm =
              {
                Unix.tm_sec = int_of_string s;
                tm_min = int_of_string m;
                tm_hour = int_of_string h;
                tm_mday = int_of_string day;
                tm_mon = month_of_name month;
                tm_year = int_of_string year - 1900;
                tm_wday = 0;
                tm_yday = 0;
                tm_isdst = false;
              }
            in
            if tm.tm_mon < 0 then None
            else
              (* mktime is local time; correct by the local offset. *)
              let local, _ = Unix.mktime tm in
              let utc_tm = Unix.gmtime local in
              let as_utc, _ = Unix.mktime utc_tm in
              Some (local +. (local -. as_utc))
        | _ -> None)
    | _ -> None
  with _ -> None

let retry_after_ms ?(now = Unix.gettimeofday ()) headers =
  let of_millis raw =
    match float_of_string_opt raw with
    | Some ms when Float.is_finite ms -> Some (clamp_retry_after ms)
    | _ -> None
  in
  match header_value "retry-after-ms" headers with
  | Some raw -> (
      match of_millis raw with
      | Some _ as v -> v
      | None -> (
          match header_value "retry-after" headers with
          | None -> None
          | Some value -> (
              match float_of_string_opt value with
              | Some seconds when Float.is_finite seconds ->
                  Some (clamp_retry_after (seconds *. 1000.))
              | _ -> (
                  match parse_http_date value with
                  | Some date ->
                      Some (clamp_retry_after ((date -. now) *. 1000.))
                  | None -> None))))
  | None -> (
      match header_value "retry-after" headers with
      | None -> None
      | Some value -> (
          match float_of_string_opt value with
          | Some seconds when Float.is_finite seconds ->
              Some (clamp_retry_after (seconds *. 1000.))
          | _ -> (
              match parse_http_date value with
              | Some date -> Some (clamp_retry_after ((date -. now) *. 1000.))
              | None -> None)))

(* --- retry policy (errors.ts isRetryable + model-retry.ts) --- *)

let certificate_failure message code =
  let text =
    String.lowercase_ascii (Option.value code ~default:"" ^ " " ^ message)
  in
  List.exists
    (Provider_openai.contains_ci text)
    [
      "err_cert_";
      "err_tls_cert_";
      "self_signed";
      "self-signed";
      "self signed";
      "unable_to_verify_leaf_signature";
      "unable_to_get_issuer_cert";
      "cert_has_expired";
      "cert_not_yet_valid";
      "certificate verify failed";
      "hostname_mismatch";
      "unknown_ca";
    ]

let retryable_of ~problem ~status ~headers ~message ~code =
  if certificate_failure message code then false
  else
    match header_value "x-should-retry" headers with
    | Some "true" -> true
    | Some "false" -> false
    | _ -> (
        match problem with
        | "rate-limit" | "internal" | "incomplete-stream" | "unknown"
        | "network" | "timeout" ->
            true
        | _ -> (
            match status with
            | Some s -> s = 408 || s = 409 || s = 429 || s >= 500
            | None -> false))

(* Exponential from 2s capped at 10s per gap; a provider
   retry-after (rate-limit / internal only) raises the gap, itself
   capped at 15 minutes. Original adds jitter; [jitter] scales the
   exponential part so callers/tests stay deterministic by default. *)
let retry_delay_ms ?(jitter = 1.0) ~attempt error =
  if attempt < 1 || attempt > max_retries then None
  else
    let base = min 10_000 (2000 lsl min 3 (attempt - 1)) in
    let base = int_of_float (ceil (float_of_int base *. jitter)) in
    let minimum =
      match (error.problem, error.retry_after_ms) with
      | ("rate-limit" | "internal"), Some ms ->
          Some (min ms retry_after_max_ms)
      | _ -> None
    in
    Some
      (match minimum with
       | Some ms -> max base ms
       | None -> base)

(* --- error body message (executor.ts providerMessage) --- *)

let max_body_chars = 2000

let request_target url =
  let strip suffix =
    match String.index_opt url suffix with
    | Some i -> String.sub url 0 i
    | None -> url
  in
  strip '?' |> fun u ->
  match String.index_opt u '#' with
  | Some i -> String.sub u 0 i
  | None -> u

let provider_message ~url ~status body =
  let fallback = Printf.sprintf "Provider request failed with HTTP %d" status in
  let text = String.trim body in
  let from_json =
    match Stream.Json.parse_opt text with
    | Some json -> (
        let nested =
          match Provider_openai.field "error" json with
          | Some e -> Provider_openai.string_field "message" e
          | None -> None
        in
        match nested with
        | Some _ as m -> m
        | None -> Provider_openai.string_field "message" json)
    | None -> None
  in
  match from_json with
  | Some message when message <> "" -> message
  | _ ->
      let lower = String.lowercase_ascii text in
      if
        text = ""
        || Provider_openai.contains_ci
             (String.sub lower 0 (min 15 (String.length lower)))
             "<!doctype"
        || (String.length lower >= 5 && String.sub lower 0 5 = "<html")
      then Printf.sprintf "%s (POST %s)" fallback (request_target url)
      else if String.length text > max_body_chars then
        Printf.sprintf "%s: %s…" fallback
          (String.sub text 0 max_body_chars)
      else Printf.sprintf "%s: %s" fallback text

let error_of_response ~url ~status ~headers body =
  let message = provider_message ~url ~status body in
  let code =
    match Stream.Json.parse_opt (String.trim body) with
    | Some json -> (
        match Provider_openai.field "error" json with
        | Some e -> (
            match Provider_openai.field "code" e with
            | Some (Message.String c) -> Some c
            | _ -> Provider_openai.string_field "type" e)
        | None -> None)
    | None -> None
  in
  (* executor.ts httpFailure only runs for a failed (>= 400)
     response; a 2xx error envelope reaches the protocol parser,
     whose classify gets no retry-after input. classify retains
     it only on QuotaExceeded / RateLimit / Provider-internal. *)
  let retry_after =
    if status >= 400 then retry_after_ms headers else None
  in
  let classified =
    Provider_openai.classify ~message ~status ?code ~raw_body:body ~url
      ~headers ?retry_after_ms:retry_after ()
  in
  make_error ~message ~problem:classified.problem ~status ?code
    ?retry_after_ms:classified.retry_after_ms
    ~retryable:
      (retryable_of ~problem:classified.problem ~status:(Some status)
         ~headers ~message ~code)
    ~headers ~body
    ~http:
      {
        Provider_error.url;
        status;
        headers =
          List.map (fun (k, v) -> (String.lowercase_ascii k, v)) headers;
      }
    ?cause:classified.cause ()

(* --- subprocess engines ---

   The original runs on Bun, so every provider request carries
   Bun's fetch TLS/HTTP fingerprint. The opencode free gateway
   keys its usage limit on that fingerprint: the identical
   request (URL, headers, body) sent through curl or Node fetch
   is refused with FreeUsageLimitError while Bun fetch succeeds
   (verified by replaying captured requests through all three).
   So when a system [bun] is available the request goes through a
   Bun fetch host subprocess, exactly like the codemode/plugin JS
   host; otherwise it falls back to curl. The secret never
   appears in argv either way: the fetch host reads a JSON meta
   line (url, method, headers) plus the body from stdin and
   streams back a curl -i shaped response. *)

let bun_path_cache : string option option ref = ref None

let find_bun () =
  match !bun_path_cache with
  | Some cached -> cached
  | None ->
      let found = Bun_path.find () in
      bun_path_cache := Some found;
      found

(* Falling back to curl for an opencode free model must not be
   silent: the gateway keys the free limit on Bun's fingerprint,
   so a curl request can hang in headers until the 300s timeout
   with no output (field report: run CLI hung 60s+ while serve,
   whose PATH had bun, worked). Warn once, visibly. *)
let free_fallback_warned = ref false

let is_free_request (request : request) =
  let contains needle =
    let n = String.length needle and h = String.length request.body in
    let rec go i =
      i + n <= h && (String.sub request.body i n = needle || go (i + 1))
    in
    n > 0 && go 0
  in
  contains "-free\"" || contains "\"big-pickle\""
  || (let url = request.url in
      let n = String.length "opencode.ai/inference" in
      let rec go i =
        i + n <= String.length url
        && (String.sub url i n = "opencode.ai/inference" || go (i + 1))
      in
      go 0)

let warn_free_fallback request =
  if (not !free_fallback_warned) && is_free_request request then begin
    free_fallback_warned := true;
    Printf.eprintf
      "opencode: bun not found (searched PATH, ~/.bun/bin, ~/.local/bin,        /usr/local/bin); falling back to curl. Free models need bun and may        hang or hit the free usage limit without it. Install bun:        https://bun.sh\n%!"
  end

(* Effect's HttpClient tracer headers, present on every original
   provider request: b3 and traceparent sharing one span id. *)
let trace_headers () =
  let hex n =
    let buf = Buffer.create n in
    for _ = 1 to n do
      Buffer.add_string buf (Printf.sprintf "%x" (Random.int 16))
    done;
    Buffer.contents buf
  in
  let trace_id = hex 32 in
  let span_id = hex 16 in
  let parent_id = hex 16 in
  [
    ("b3", Printf.sprintf "%s-%s-1-%s" trace_id span_id parent_id);
    ("traceparent", Printf.sprintf "00-%s-%s-01" trace_id span_id);
  ]

let fetch_host_script =
  "(async()=>{const chunks=[];for await(const c of process.stdin)chunks.push(c);"
  ^ "const buf=Buffer.concat(chunks);const nl=buf.indexOf(10);"
  ^ "const meta=JSON.parse(buf.subarray(0,nl).toString());"
  ^ "const body=buf.subarray(nl+1);"
  ^ "const init={method:meta.method,headers:meta.headers};"
  ^ "if(meta.method!=='GET'&&meta.method!=='HEAD')init.body=body;"
  ^ "let res;try{res=await fetch(meta.url,init);}"
  ^ "catch(e){const code=(e&&e.cause&&e.cause.code)||(e&&e.code)||'';"
  ^ "process.stderr.write(String((e&&e.message)||e)+(code?' ('+code+')':''));"
  ^ "process.exit(1);}"
  ^ "let head='HTTP/1.1 '+res.status+' '+(res.statusText||'')+'\\r\\n';"
  ^ "res.headers.forEach((v,k)=>{head+=k+': '+v+'\\r\\n';});"
  ^ "head+='\\r\\n';process.stdout.write(head);"
  ^ "if(res.body){const reader=res.body.getReader();"
  ^ "for(;;){const{done,value}=await reader.read();if(done)break;"
  ^ "if(!process.stdout.write(Buffer.from(value)))"
  ^ "await new Promise(r=>process.stdout.once('drain',r));}}"
  ^ "})().catch(e=>{process.stderr.write(String((e&&e.message)||e));"
  ^ "process.exit(1);});"

let json_escape value =
  let buf = Buffer.create (String.length value + 8) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 0x20 ->
          Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buf c)
    value;
  Buffer.contents buf

let fetch_meta (request : request) headers =
  let fields =
    headers
    |> List.filter (fun (name, value) ->
           value <> ""
           && not
                (List.mem (String.lowercase_ascii name)
                   [ "content-length"; "expect"; "host" ]))
    |> List.map (fun (name, value) ->
           Printf.sprintf "\"%s\":\"%s\"" (json_escape name)
             (json_escape value))
    |> String.concat ","
  in
  Printf.sprintf "{\"url\":\"%s\",\"method\":\"%s\",\"headers\":{%s}}\n"
    (json_escape request.url) (json_escape request.method_) fields

let validate_timeouts timeouts =
  let bad = function Some ms -> ms < 0 | None -> false in
  if bad timeouts.total_ms || bad timeouts.headers_ms || bad timeouts.chunk_ms
  then
    Error
      (make_error ~message:"http.timeout is not a valid timeout"
         ~problem:"invalid-request" ())
  else Ok ()

let curl_config_escape value =
  let buf = Buffer.create (String.length value + 8) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' | '\r' -> ()
      | c -> Buffer.add_char buf c)
    value;
  Buffer.contents buf

(* content-type is set after caller headers so a stale value cannot
   win (protocols/shared.ts buildJsonPost). The body length is
   known, so send content-length like fetch does instead of curl's
   chunked stdin framing, and suppress curl's Expect: 100-continue,
   which fetch never sends. *)
let request_headers (request : request) =
  match auth_headers request with
  | Error e -> Error e
  | Ok headers ->
      let headers =
        List.fold_left
          (fun acc (name, value) ->
            if header_value name acc = None then acc @ [ (name, value) ]
            else acc)
          headers (trace_headers ())
      in
      let headers = set_header headers ("content-type", request.content_type) in
      let headers =
        set_header headers
          ("content-length", string_of_int (String.length request.body))
      in
      Ok (set_header headers ("expect", ""))

let curl_config headers =
  headers
  |> List.map (fun (name, value) ->
         (* An empty value removes curl's internal header of that
            name (the "Expect:" form) instead of sending it empty. *)
         if value = "" then Printf.sprintf "header = \"%s:\"\n" name
         else
           Printf.sprintf "header = \"%s: %s\"\n" name
             (curl_config_escape value))
  |> String.concat ""

let network_code_of_curl_exit = function
  | 6 -> Some "ENOTFOUND"
  | 7 -> Some "ECONNREFUSED"
  | 28 -> Some "ETIMEDOUT"
  | 35 | 51 | 58 | 59 | 60 | 64 | 66 | 77 | 80 | 82 | 83 | 90 | 91 ->
      Some "ERR_TLS_CERT_VERIFICATION_FAILED"
  | 52 -> Some "ConnectionClosed"
  | 56 -> Some "ECONNRESET"
  | 47 -> Some "EAI_AGAIN"
  | _ -> None

type phase =
  | Awaiting_headers
  | Streaming
  | Collecting_error
  | Collecting_json

(* POST [request.body] as JSON; on a <400 status, stream body
   chunks to [on_chunk] as they arrive. A >=400 body is collected
   and returned as a classified error, matching statusError. *)
let simulation_enabled () =
  match Sys.getenv_opt "OPENCODE_SIMULATE" with
  | Some value -> value = "1" || String.lowercase_ascii value = "true"
  | None -> false

let send_stream_once ?on_info (request : request) ~on_chunk =
  if simulation_enabled () then
    (* backend/index.ts route table: the driver-answered OpenAI
       endpoint first, the empty models catalog, everything else
       denied. Without OPENCODE_DRIVE there is no provider route. *)
    let origin_path =
      match String.index_opt request.url '?' with
      | Some i -> String.sub request.url 0 i
      | None -> request.url
    in
    if
      request.method_ = "POST"
      && origin_path = Simulated_provider.openai_url
      && Sys.getenv_opt "OPENCODE_DRIVE" <> None
    then
      match
        Simulated_provider.stream_openai
          (Simulated_provider.ensure_started ())
          ~url:request.url ~body_text:request.body ~on_chunk
      with
      | Ok () ->
          Ok { status = 200; headers = [ ("content-type", "text/event-stream") ] }
      | Error message ->
          Error (make_error ~message ~problem:"network" ~retryable:true ())
    else
      Error
        (make_error
           ~message:
             (Printf.sprintf
                "Simulation denied unregistered network destination: %s %s"
                request.method_ request.url)
           ~problem:"network" ~retryable:true ())
  else
  (* compressBodyAsync + buildJsonPost: only JSON bodies compress;
     failure or a missing compressor falls back to plain JSON. *)
  let request =
    if request.content_type = "application/json" then
      match Ai_core.Request_encoding.compress request.body request.encoding with
      | Some (encoding, body) ->
          {
            request with
            body;
            headers =
              set_header request.headers
                ("content-encoding", Ai_core.Request_encoding.to_string encoding);
          }
      | None -> request
    else request
  in
  match validate_timeouts request.timeouts with
  | Error e -> Error e
  | Ok () -> (
      match request_headers request with
      | Error e -> Error e
      | Ok headers -> (
          let config_r, config_w = Unix.pipe ~cloexec:false () in
          (* Parent ends must not leak into curl: a leaked write end
             keeps its config/body reads from ever seeing EOF. *)
          Unix.set_close_on_exec config_w;
          let body_r, body_w = Unix.pipe ~cloexec:true () in
          let out_r, out_w = Unix.pipe ~cloexec:true () in
          let err_path =
            Filename.temp_file "opencode-transport-" ".err"
          in
          let err_fd =
            Unix.openfile err_path [ Unix.O_CLOEXEC; Unix.O_RDWR ] 0o600
          in
          Unix.unlink err_path;
          Unix.set_close_on_exec body_w;
          Unix.set_close_on_exec out_r;
          Unix.set_close_on_exec err_fd;
          (* Engine selection (Sqrequest.resolve): auto prefers
             sqrequest, then the Bun fetch host, then curl; a
             custom curl_path pins curl. Default behavior is
             unchanged while no sqrequest binary is installed. *)
          let engine =
            Sqrequest.resolve ~curl_path:request.curl_path ~find_bun
          in
          (match engine with
           | Sqrequest.Curl -> warn_free_fallback request
           | Sqrequest.Bun _ | Sqrequest.Sqrequest _ -> ());
          let request =
            match engine with
            | Sqrequest.Bun _ | Sqrequest.Sqrequest _ ->
                { request with body = fetch_meta request headers ^ request.body }
            | Sqrequest.Curl -> request
          in
          let program, args =
            match engine with
            | Sqrequest.Sqrequest path -> (path, [| path; "--curl-compat" |])
            | Sqrequest.Bun bun -> (bun, [| bun; "-e"; fetch_host_script |])
            | Sqrequest.Curl ->
                ( request.curl_path,
                  [|
                    request.curl_path;
                    "-sS";
                    "-N";
                    "--no-buffer";
                    "-i";
                    (* No --http1.1: fetch negotiates HTTP/2 over TLS. *)
                    (* fetch follows redirects; keep the POST body
                       across 301/302/303 like the original runtime
                       does. *)
                    "--location";
                    "--max-redirs";
                    "20";
                    "--post301";
                    "--post302";
                    "--post303";
                    "-K";
                    Printf.sprintf "/dev/fd/%d" (Obj.magic config_r : int);
                    "-X";
                    request.method_;
                    "--data-binary";
                    "@-";
                    request.url;
                  |] )
          in
          let pid =
            try Unix.create_process program args body_r out_w err_fd
            with Unix.Unix_error (err, _, _) ->
              List.iter Unix.close [ config_r; config_w; body_r; body_w; out_r; out_w; err_fd ];
              raise (Unix.Unix_error (err, "create_process", program))
          in
          Unix.close config_r;
          Unix.close body_r;
          Unix.close out_w;
          (* Config first: curl reads it before sending. *)
          let config = curl_config headers in
          (try
             let rec write_all fd text pos =
               if pos < String.length text then
                 let n =
                   Unix.write_substring fd text pos (String.length text - pos)
                 in
                 write_all fd text (pos + n)
             in
             write_all config_w config 0
           with Unix.Unix_error _ -> ());
          Unix.close config_w;
          Unix.set_nonblock out_r;
          Unix.set_nonblock body_w;
          let started = Unix.gettimeofday () in
          let deadline_of = function
            | None -> None
            | Some ms -> Some (started +. (float_of_int ms /. 1000.))
          in
          let total_deadline =
            match request.timeouts.total_ms with
            | Some 0 -> None
            | other -> deadline_of other
          in
          let headers_deadline = deadline_of request.timeouts.headers_ms in
          let last_chunk_at = ref started in
          let phase = ref Awaiting_headers in
          let header_buf = Buffer.create 1024 in
          let status = ref 0 in
          let resp_headers = ref [] in
          let error_body = Buffer.create 1024 in
          let body_pos = ref 0 in
          let body_done = ref (request.body = "") in
          if !body_done then Unix.close body_w;
          let failure = ref None in
          let eof = ref false in
          let parse_header_block block =
            match String.split_on_char '\n' block with
            | status_line :: lines ->
                let status_line = String.trim status_line in
                let reason =
                  match String.split_on_char ' ' status_line with
                  | _proto :: code :: rest ->
                      status :=
                        Option.value (int_of_string_opt code) ~default:0;
                      String.concat " " rest
                  | _ ->
                      status := 0;
                      ""
                in
                resp_headers :=
                  List.filter_map
                    (fun line ->
                      let line = String.trim line in
                      match String.index_opt line ':' with
                      | Some i when i > 0 ->
                          Some
                            ( String.lowercase_ascii
                                (String.trim (String.sub line 0 i)),
                              String.trim
                                (String.sub line (i + 1)
                                   (String.length line - i - 1)) )
                      | _ -> None)
                    lines;
                reason
            | [] -> ""
          in
          let feed_body chunk =
            match !phase with
            | Streaming -> on_chunk chunk
            | Collecting_error | Collecting_json ->
                Buffer.add_string error_body chunk
            | Awaiting_headers -> ()
          in
          let feed chunk =
            match !phase with
            | Streaming | Collecting_error | Collecting_json ->
                feed_body chunk
            | Awaiting_headers ->
                Buffer.add_string header_buf chunk;
                let rec drain () =
                  let text = Buffer.contents header_buf in
                  let sep =
                    let rec find i =
                      if i + 4 <= String.length text
                         && String.sub text i 4 = "\r\n\r\n"
                      then Some (i, 4)
                      else if
                        i + 2 <= String.length text
                        && String.sub text i 2 = "\n\n"
                      then Some (i, 2)
                      else if i < String.length text then find (i + 1)
                      else None
                    in
                    find 0
                  in
                  match sep with
                  | None -> ()
                  | Some (i, len) ->
                      let block = String.sub text 0 i in
                      let rest =
                        String.sub text (i + len)
                          (String.length text - i - len)
                      in
                      Buffer.clear header_buf;
                      let reason = parse_header_block block in
                      (* Interim header blocks curl -i prints before the
                         real response: 1xx, a proxy CONNECT answer
                         (200 Connection established, after which the
                         origin response follows on the tunnel), and
                         redirect responses curl is following. Taking
                         the CONNECT 200 as final would stream the real
                         status line and error body into the protocol
                         parser, losing e.g. a 429 FreeUsageLimitError
                         as "stream ended without a finish event". *)
                      let interim =
                        (!status >= 100 && !status < 200 && !status <> 101)
                        || (!status = 200
                            && Provider_openai.contains_ci reason
                                 "connection established")
                        || (List.mem !status [ 301; 302; 303; 307; 308 ]
                            && header_value "location" !resp_headers <> None)
                      in
                      if interim then begin
                        status := 0;
                        resp_headers := [];
                        Buffer.add_string header_buf rest;
                        drain ()
                      end
                      else begin
                        let content_type =
                          Option.value
                            (header_value "content-type" !resp_headers)
                            ~default:""
                        in
                        phase :=
                          if !status >= 400 then Collecting_error
                          else if
                            Provider_openai.contains_ci content_type
                              "application/json"
                            || Provider_openai.contains_ci content_type
                                 "+json"
                          then
                            (* A JSON body where a stream was asked for
                               is a gateway error envelope even on 2xx;
                               collect it so it classifies instead of
                               being dropped by the SSE framing. A JSON
                               body without an error is replayed below. *)
                            Collecting_json
                          else Streaming;
                        last_chunk_at := Unix.gettimeofday ();
                        (match on_info with
                         | Some on_info ->
                             on_info
                               { status = !status; headers = !resp_headers }
                         | None -> ());
                        if rest <> "" then feed_body rest
                      end
                in
                drain ()
          in
          let timeout_failure scope ms message =
            failure :=
              Some
                (make_error ~message ~problem:"timeout" ~retryable:true
                   ~scope ?timeout_ms:ms ~headers:!resp_headers ())
          in
          (try
             while (not !eof) && !failure = None do
               let now = Unix.gettimeofday () in
               let deadlines =
                 List.filter_map
                   (fun x -> x)
                   [
                     Option.map (fun d -> (d, "total")) total_deadline;
                     (if !phase = Awaiting_headers then
                        Option.map (fun d -> (d, "headers")) headers_deadline
                      else None);
                     (if !phase <> Awaiting_headers then
                        Option.map
                          (fun ms ->
                            ( !last_chunk_at +. (float_of_int ms /. 1000.),
                              "chunk" ))
                          request.timeouts.chunk_ms
                      else None);
                   ]
               in
               let wait, expired =
                 List.fold_left
                   (fun (wait, expired) (deadline, scope) ->
                     if deadline <= now then (wait, Some scope)
                     else (min wait (deadline -. now), expired))
                   (1.0, None) deadlines
               in
               match expired with
               | Some scope ->
                   let message, ms =
                     match scope with
                     | "headers" ->
                         ( "Timed out waiting for response headers",
                           request.timeouts.headers_ms )
                     | "chunk" ->
                         ( "Timed out waiting for response data",
                           request.timeouts.chunk_ms )
                     | _ ->
                         ( "Timed out waiting for the response to complete",
                           request.timeouts.total_ms )
                   in
                   timeout_failure scope ms message
               | None -> (
                   let readers = [ out_r ] in
                   let writers = if !body_done then [] else [ body_w ] in
                   match Unix.select readers writers [] wait with
                   | exception Unix.Unix_error (Unix.EINTR, _, _) -> ()
                   | readable, writable, _ ->
                       if writable <> [] && not !body_done then begin
                         try
                           let n =
                             Unix.write_substring body_w request.body !body_pos
                               (String.length request.body - !body_pos)
                           in
                           body_pos := !body_pos + n;
                           if !body_pos >= String.length request.body then begin
                             body_done := true;
                             Unix.close body_w
                           end
                         with Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
                       end;
                       if readable <> [] then begin
                         let buf = Bytes.create 16384 in
                         match Unix.read out_r buf 0 (Bytes.length buf) with
                         | 0 -> eof := true
                         | n ->
                             last_chunk_at := Unix.gettimeofday ();
                             feed (Bytes.sub_string buf 0 n)
                         | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
                       end)
             done
           with exn ->
             (try Unix.kill pid Sys.sigkill with _ -> ());
             (try ignore (Unix.waitpid [] pid) with _ -> ());
             (try Unix.close out_r with _ -> ());
             (try Unix.close err_fd with _ -> ());
             if not !body_done then (try Unix.close body_w with _ -> ());
             raise exn);
          if !failure <> None then (try Unix.kill pid Sys.sigkill with _ -> ());
          let _, wait_status = Unix.waitpid [] pid in
          Unix.close out_r;
          if not !body_done then (try Unix.close body_w with _ -> ());
          let stderr_text =
            try
              ignore (Unix.lseek err_fd 0 Unix.SEEK_SET);
              let buf = Buffer.create 256 in
              let chunk = Bytes.create 1024 in
              let rec go () =
                match Unix.read err_fd chunk 0 (Bytes.length chunk) with
                | 0 -> Buffer.contents buf
                | n ->
                    Buffer.add_subbytes buf chunk 0 n;
                    go ()
              in
              go ()
            with _ -> ""
          in
          Unix.close err_fd;
          match !failure with
          | Some e -> Error e
          | None -> (
              match wait_status with
              | Unix.WEXITED 0 ->
                  if !status >= 400 then
                    Error
                      (error_of_response ~url:request.url ~status:!status
                         ~headers:!resp_headers
                         (Buffer.contents error_body))
                  else if !phase = Collecting_json then
                    let body = Buffer.contents error_body in
                    let has_error =
                      match Stream.Json.parse_opt (String.trim body) with
                      | Some json ->
                          Provider_openai.field "error" json <> None
                      | None -> false
                    in
                    if has_error then
                      Error
                        (error_of_response ~url:request.url
                           ~status:!status ~headers:!resp_headers body)
                    else begin
                      if body <> "" then on_chunk body;
                      Ok { status = !status; headers = !resp_headers }
                    end
                  else if !status = 0 then
                    Error
                      (make_error
                         ~message:"Connection lost while reading the response"
                         ~problem:"network" ~retryable:true ())
                  else Ok { status = !status; headers = !resp_headers }
              | Unix.WEXITED code ->
                  let detail =
                    let text = String.trim stderr_text in
                    if text = "" then
                      Printf.sprintf "curl exited with code %d" code
                    else text
                  in
                  let net_code = network_code_of_curl_exit code in
                  let problem, scope =
                    if code = 28 then ("timeout", None) else ("network", None)
                  in
                  Error
                    (make_error ~message:detail ~problem ?code:net_code
                       ~retryable:
                         (retryable_of ~problem ~status:None ~headers:[]
                            ~message:detail ~code:net_code)
                       ?scope ())
              | Unix.WSIGNALED _ | Unix.WSTOPPED _ ->
                  Error
                    (make_error
                       ~message:"Connection lost while reading the response"
                       ~problem:"network" ~retryable:true ()))))

(* Auto-mode fallback: a sqrequest failure before any chunk
   reaches the caller (spawn failure, fetch-level error, dead
   host pre-head) retries once on Bun, then curl -- the same
   pre-head fallback semantics as the resident Bun host.
   Failures after chunks were delivered are never replayed.
   OPENCODE_TRANSPORT=sqrequest disables the fallback so
   acceptance runs prove no Bun was involved; 0.1.13 removes
   the fallback entirely. *)
let send_stream ?on_info (request : request) ~on_chunk =
  let delivered = ref false in
  let on_chunk chunk =
    delivered := true;
    on_chunk chunk
  in
  let attempt () =
    try send_stream_once ?on_info request ~on_chunk
    with Unix.Unix_error (err, _, program) as exn ->
      (match !Sqrequest.last_engine with
       | Some (Sqrequest.Sqrequest _) -> ()
       | _ -> raise exn);
      Error
        (make_error
           ~message:
             (Printf.sprintf "%s: %s" program (Unix.error_message err))
           ~problem:"network" ~retryable:true ())
  in
  match attempt () with
  | Error _ as failure
    when (not !delivered)
         && Sqrequest.mode () = Sqrequest.Auto
         && (match !Sqrequest.last_engine with
             | Some (Sqrequest.Sqrequest _) -> true
             | _ -> false) ->
      Sqrequest.forced :=
        Some
          (match find_bun () with
           | Some bun -> Sqrequest.Bun bun
           | None -> Sqrequest.Curl);
      Fun.protect
        ~finally:(fun () -> Sqrequest.forced := None)
        (fun () ->
          match attempt () with
          | Ok _ as ok -> ok
          | Error _ -> failure)
  | result -> result

(* SSE over [send_stream]: chunks feed Stream framing incrementally,
   payloads are delivered as each event completes. *)
let send_sse ?include_done ?events ?on_info request ~on_payload =
  let parser = Stream.create ?include_done ?events () in
  match
    send_stream ?on_info request ~on_chunk:(fun chunk ->
        List.iter on_payload (Stream.feed parser chunk))
  with
  | Error e -> Error e
  | Ok info ->
      List.iter on_payload (Stream.finish parser);
      Ok info

let collect_sse ?include_done ?events request =
  let payloads = ref [] in
  match
    send_sse ?include_done ?events request ~on_payload:(fun payload ->
        payloads := payload :: !payloads)
  with
  | Error e -> Error e
  | Ok info -> Ok (info, List.rev !payloads)

(* Provider conveniences: payloads step the protocol parsers as
   they arrive; a parser error aborts the stream. *)

exception Provider_error of Provider_openai.error

let of_provider_error ?http (e : Provider_openai.error) =
  let e =
    match (e.http, http) with
    | None, Some (url, status, headers) ->
        Provider_openai.with_http e ~url ~status ~headers
    | _ -> e
  in
  let headers =
    match e.http with Some http -> http.headers | None -> []
  in
  make_error ~message:e.message ~problem:e.problem ?status:e.status
    ?code:e.code ?retry_after_ms:e.retry_after_ms
    ~retryable:
      (retryable_of ~problem:e.problem ~status:e.status ~headers
         ~message:e.message ~code:e.code)
    ~headers ?body:e.body ?http:e.http ?cause:e.cause ()

let stream_openai ?metadata_key ?require_finish_reason ?include_raw
    ?custom_tools request ~on_event =
  let parser =
    Provider_openai.create_parser ?metadata_key ?require_finish_reason
      ?include_raw ?custom_tools ()
  in
  let step payload =
    match Provider_openai.step parser payload with
    | Ok events -> List.iter on_event events
    | Error e ->
        raise
          (Provider_error
             (if e.body = None then { e with body = Some payload } else e))
  in
  let info = ref None in
  let http () =
    Option.map
      (fun (info : response_info) -> (request.url, info.status, info.headers))
      !info
  in
  try
    match
      send_sse ~include_done:true
        ~on_info:(fun received -> info := Some received)
        request ~on_payload:step
    with
    | Error e -> Error e
    | Ok info ->
        if parser.finished then Ok info
        else
          (match Provider_openai.finish_events parser with
           | Ok events ->
               List.iter on_event events;
               Ok info
           | Error e -> Error (of_provider_error ?http:(http ()) e))
  with Provider_error e -> Error (of_provider_error ?http:(http ()) e)

let stream_anthropic ?metadata_key ?include_raw request ~on_event =
  let parser =
    Provider_anthropic.create_parser ?metadata_key ?include_raw ()
  in
  let step payload =
    match Provider_anthropic.step parser payload with
    | Ok events -> List.iter on_event events
    | Error e ->
        raise
          (Provider_error
             (if e.body = None then { e with body = Some payload } else e))
  in
  let info = ref None in
  let on_info received = info := Some received in
  try
    (* includeRaw sees frames outside the named event set too. *)
    if Option.value include_raw ~default:false then
      send_sse ~on_info request ~on_payload:step
    else
      send_sse ~events:Provider_anthropic.sse_events ~on_info request
        ~on_payload:step
  with Provider_error e ->
    Error
      (of_provider_error
         ?http:
           (Option.map
              (fun (info : response_info) ->
                (request.url, info.status, info.headers))
              !info)
         e)

(* Whole-body collect for media / realtime negotiation: status,
   headers and body bytes (audio, SDP, JSON). *)
let send_collect request =
  let buf = Buffer.create 4096 in
  match send_stream request ~on_chunk:(Buffer.add_string buf) with
  | Ok info -> Ok (info, Buffer.contents buf)
  | Error e -> Error e
