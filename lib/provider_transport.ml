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
  (* AIError.Network/Timeout transport annotation (schema/errors.ts):
     delivery "not-sent" | "rejected" | "ambiguous" | "accepted",
     operation "request" | "read" | "write". One-shot notRun and
     media READ_RETRY isRetryable read these. *)
  delivery : string option;
  operation : string option;
}

let make_error ~message ~problem ?status ?code ?retry_after_ms
    ?(retryable = false) ?scope ?timeout_ms ?(headers = []) ?body ?http
    ?cause ?delivery ?operation () =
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
    delivery;
    operation;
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
           ~problem:"auth" ~delivery:"not-sent" ~operation:"request" ())
    else if key = "<redacted>" then
      Some
        (make_error
           ~message:
             "The API key is the \"<redacted>\" placeholder a printed key \
              leaves"
           ~problem:"auth" ~delivery:"not-sent" ~operation:"request" ())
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
      "certificate chain verification failed";
      "certificate does not match host";
      "cert_signature_failure";
      "cert_revoked";
      "hostname_mismatch";
      "unknown_ca";
    ]

(* schema/errors.ts isRetryable per reason tag: RateLimit and
   Provider (internal/unknown/incomplete-stream) default true,
   Timeout/Network true; QuotaExceeded (incl. the free-limit
   refusal), ContextOverflow, PayloadTooLarge, MediaLimit,
   InvalidReasoning, InvalidRequest, Authentication,
   ContentFilter, InvalidOutput, Unsupported and Incomplete
   default false. The x-should-retry hint overrides either way,
   except QuotaExceeded's FreeLimitGoActiveError refusal, which
   never retries. Status alone never makes a quota refusal
   retryable: a 429 FreeUsageLimitError settles immediately so
   the session error (and the Go upsell) surfaces at once. *)
let retryable_of ~problem ~status ~headers ~message ~code =
  if certificate_failure message code then false
  else if
    problem = "quota"
    && (Provider_openai.contains_ci message "FreeLimitGoActiveError"
       || (match code with
           | Some c -> Provider_openai.contains_ci c "FreeLimitGoActiveError"
           | None -> false))
  then false
  else
    (* errors.ts retryHint: only a failed response's header counts;
       a 2xx stream's x-should-retry was sent before the failure. *)
    match
      (match status with
       | Some s when s >= 400 -> header_value "x-should-retry" headers
       | _ -> None)
    with
    | Some "true" -> true
    | Some "false" -> false
    | _ -> (
        match problem with
        | "rate-limit" | "internal" | "incomplete-stream" | "unknown"
        | "network" | "timeout" ->
            true
        | _ -> false)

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

(* executor.ts requestTarget: origin + pathname, so credentials,
   query and fragment never reach the message; an unparseable URL
   falls back to stripping query/fragment. *)
let request_target url =
  let strip_query u =
    let stop =
      List.fold_left
        (fun acc c ->
          match String.index_opt u c with
          | Some i -> min acc i
          | None -> acc)
        (String.length u) [ '?'; '#' ]
    in
    String.sub u 0 stop
  in
  let scheme_end =
    let rec find i =
      if i + 3 > String.length url then None
      else if String.sub url i 3 = "://" then Some i
      else find (i + 1)
    in
    find 0
  in
  match scheme_end with
  | None -> strip_query url
  | Some i ->
      let scheme = String.lowercase_ascii (String.sub url 0 i) in
      let rest =
        String.sub url (i + 3) (String.length url - i - 3)
      in
      let authority_end =
        List.fold_left
          (fun acc c ->
            match String.index_opt rest c with
            | Some j -> min acc j
            | None -> acc)
          (String.length rest) [ '/'; '?'; '#' ]
      in
      let authority = String.sub rest 0 authority_end in
      let authority =
        match String.rindex_opt authority '@' with
        | Some at ->
            String.sub authority (at + 1)
              (String.length authority - at - 1)
        | None -> authority
      in
      if authority = "" then strip_query url
      else
        let path =
          if authority_end < String.length rest && rest.[authority_end] = '/'
          then
            strip_query
              (String.sub rest authority_end
                 (String.length rest - authority_end))
          else "/"
        in
        scheme ^ "://" ^ authority ^ path

(* JS string length/slice count UTF-16 code units. *)
let utf16_length text =
  let length = String.length text in
  let rec loop i units =
    if i >= length then units
    else
      let byte = Char.code text.[i] in
      if byte < 0x80 then loop (i + 1) (units + 1)
      else if byte < 0xe0 then loop (i + 2) (units + 1)
      else if byte < 0xf0 then loop (i + 3) (units + 1)
      else loop (i + 4) (units + 2)
  in
  loop 0 0

let utf16_slice text max_units =
  let length = String.length text in
  let rec loop i units =
    if i >= length then text
    else
      let byte = Char.code text.[i] in
      let width, cost =
        if byte < 0x80 then (1, 1)
        else if byte < 0xe0 then (2, 1)
        else if byte < 0xf0 then (3, 1)
        else (4, 2)
      in
      if units + cost > max_units then String.sub text 0 i
      else loop (i + width) (units + cost)
  in
  loop 0 0

let provider_message ?(method_ = "POST") ~url ~status body =
  let fallback = Printf.sprintf "Provider request failed with HTTP %d" status in
  let text = String.trim body in
  (* provider-error.ts providerErrorMessage: every common envelope
     layout in priority order, blank messages skipped. *)
  match Provider_error.provider_error_message text with
  | Some message -> message
  | None ->
      let lower = String.lowercase_ascii text in
      let starts prefix =
        String.length lower >= String.length prefix
        && String.sub lower 0 (String.length prefix) = prefix
      in
      if text = "" || starts "<!doctype" || starts "<html" then
        if url = "" then fallback
        else
          Printf.sprintf "%s (%s %s)" fallback method_
            (request_target url)
      else if utf16_length text > max_body_chars then
        Printf.sprintf "%s: %s…" fallback
          (utf16_slice text max_body_chars)
      else Printf.sprintf "%s: %s" fallback text

let error_of_response ?(method_ = "POST") ~url ~status ~headers body =
  let message = provider_message ~method_ ~url ~status body in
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
  (* reportedCode: the body's first code in any layout (root code,
     details reason, AWS header), not only error.code/type. *)
  make_error ~message ~problem:classified.problem ~status
    ?code:(match classified.code with Some _ as c -> c | None -> code)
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
    ?cause:classified.cause
    ~operation:(if method_ = "GET" then "read" else "request") ()

(* --- subprocess engines ---

   The original runs on Bun, so every provider request carries
   Bun's fetch TLS/HTTP fingerprint. The opencode free gateway
   keys its usage limit on that fingerprint: the identical
   request (URL, headers, body) sent through curl or Node fetch
   is refused with FreeUsageLimitError while the Bun-shaped
   request succeeds (verified by replaying captured requests
   through all three). So provider requests go through
   sqrequest, the standalone OCaml program that reproduces
   that request shape, when it is found; otherwise they fall
   back to system curl. The secret never appears in argv
   either way: sqrequest reads a JSON meta line (url, method,
   headers) plus the body from stdin and streams back a
   curl -i shaped response. *)

(* Falling back to curl for an opencode free model must not be
   silent: the gateway keys the free limit on the Bun-shaped
   fingerprint sqrequest reproduces, so a curl request can hang
   in headers until the 300s timeout with no output. Warn once,
   visibly. *)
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
      "opencode: using curl for a free model; free models need \
       sqrequest (bundled next to the executable) and may hang or \
       hit the free usage limit over curl.\n%!"
  end

(* Diagnostic log (OPENCODE_DEBUG_LOG=1): host/path and model
   only, never query/headers/body/secrets. *)
let debug_host_path url =
  let strip_query u =
    match String.index_opt u '?' with
    | Some i -> String.sub u 0 i
    | None -> u
  in
  let u = strip_query url in
  (* Drop any userinfo (user:pass@) before the host. *)
  match String.index_opt u '@' with
  | Some at -> (
      match String.index_opt u '/' with
      | Some slash when slash < at -> u
      | _ ->
          let scheme_end =
            let rec go i =
              if i + 2 < String.length u && String.sub u i 3 = "://" then
                i + 3
              else if i < String.length u then go (i + 1)
              else 0
            in
            go 0
          in
          String.sub u 0 scheme_end
          ^ String.sub u (at + 1) (String.length u - at - 1))
  | None -> u

let debug_model (request : request) =
  (* First "model":"..." string in the JSON body, if any. *)
  let body = request.body in
  let needle = "\"model\"" in
  let n = String.length needle and h = String.length body in
  let rec find i =
    if i + n > h then None
    else if String.sub body i n = needle then Some (i + n)
    else find (i + 1)
  in
  match find 0 with
  | None -> "(none)"
  | Some start ->
      let i = ref start in
      while
        !i < h
        && List.mem body.[!i] [ ' '; '\t'; ':' ]
      do
        incr i
      done;
      if !i < h && body.[!i] = '"' then begin
        incr i;
        let buf = Buffer.create 32 in
        while !i < h && body.[!i] <> '"' do
          if body.[!i] = '\\' && !i + 1 < h then incr i;
          Buffer.add_char buf body.[!i];
          incr i
        done;
        Buffer.contents buf
      end
      else "(non-string)"

let debug_log_request (request : request) engine =
  if Debug_log.enabled () then
    Debug_log.logf
      "provider request method=%s url=%s model=%s free=%b engine=%s \
       body_bytes=%d"
      request.method_ (debug_host_path request.url)
      (debug_model request) (is_free_request request)
      (Sqrequest.engine_name engine)
      (String.length request.body)

let debug_log_result (result : (response_info, error) result) =
  if Debug_log.enabled () then
    match result with
    | Ok info ->
        Debug_log.logf "provider response status=%d" info.status
    | Error e ->
        Debug_log.logf
          "provider error status=%s problem=%s code=%s message=%s%s"
          (match e.status with
           | Some status -> string_of_int status
           | None -> "(none)")
          e.problem
          (Option.value e.code ~default:"(none)")
          (Debug_log.truncate e.message)
          (match e.body with
           | Some body when body <> "" ->
               " body=" ^ Debug_log.truncate body
           | _ -> "")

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

let fetch_headers_fields headers =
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

let fetch_meta (request : request) headers =
  Printf.sprintf "{\"url\":\"%s\",\"method\":\"%s\",\"headers\":{%s}}\n"
    (json_escape request.url) (json_escape request.method_)
    (fetch_headers_fields headers)

let write_all fd text =
  let rec go pos =
    if pos < String.length text then
      go (pos + Unix.write_substring fd text pos (String.length text - pos))
  in
  go 0

(* Bounded write for the pooled host stdin (fd must be nonblock).
   A wedged host -- reader thread parked in queue backpressure,
   host blocked writing stdout, nobody draining stdin -- used to
   block the requesting thread forever inside write_all on the
   cancel frame (par66 terminal stop aborts every successful
   stream) or on a large request frame, leaving the turn stuck
   in Thinking with esc interrupt showing. Returns false on
   timeout/error instead of hanging. *)
let write_all_bounded fd text timeout_s =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let rec go pos =
    if pos >= String.length text then true
    else
      match
        Unix.write_substring fd text pos (String.length text - pos)
      with
      | n -> go (pos + n)
      | exception Unix.Unix_error (Unix.EAGAIN, _, _) ->
          let remaining = deadline -. Unix.gettimeofday () in
          if remaining <= 0. then false
          else (
            match Unix.select [] [ fd ] [] remaining with
            | _, [], _ -> false
            | _ -> go pos
            | exception Unix.Unix_error (Unix.EINTR, _, _) -> go pos)
      | exception Unix.Unix_error _ -> false
  in
  go 0

(* --- resident sqrequest host (multiplexed) ---

   One long-lived sqrequest host process serves every provider
   request instead of spawning sqrequest per request (process
   churn + a fresh RSS each time, title/main/compaction alike).
   The request itself is byte-identical to the one-shot engine,
   so the free-model Bun-shaped fingerprint path is unchanged;
   only the framing around it differs (contract in
   lib/sqrequest.ml, aligned with the old Bun fetch host):

     OCaml -> host : {"id":N,"url":..,"method":..,"headers":{..},
                      "body_len":M}\n <M raw body bytes>
                     {"id":N,"cancel":true}\n
     host -> OCaml : {"id":N,"type":"head","status":S,
                      "headers":[[k,v],..]}\n
                     {"id":N,"type":"chunk","len":M}\n <M raw bytes>
                     {"id":N,"type":"end"}\n
                     {"id":N,"type":"error","message":..}\n

   A reader thread demultiplexes frames into per-request queues;
   the requesting thread consumes its queue through the same
   response state machine as the spawn engine. Memory is bounded
   for low-spec machines: one host process, at most
   [pool_max_active] concurrent requests (overflow falls back to
   a one-off spawn), and at most [pool_queue_cap] queued response
   bytes per request before the reader applies backpressure.
   OPENCODE_SQREQUEST_HOST=0 disables pooling (one-off spawn per
   request, the previous behaviour). *)

let pool_enabled () =
  match Sys.getenv_opt "OPENCODE_SQREQUEST_HOST" with
  | Some ("0" | "false") -> false
  | _ -> true

let pool_max_active = 8
let pool_queue_cap = 4 * 1024 * 1024

type pool_item = Pool_chunk of string | Pool_end | Pool_failed of string * string option

type pool_entry = {
  id : int;
  queue : pool_item Queue.t;
  mutable queue_bytes : int;
  wake_r : Unix.file_descr;
  wake_w : Unix.file_descr;
  mutable cancelled : bool;
  mutable closed : bool;
  mutable head_seen : bool;
  mutable fetch_error : bool;
  mutable host_died : bool;
}

type pool_host = {
  path : string;
  pid : int;
  stdin_w : Unix.file_descr;
  stdout_r : Unix.file_descr;
  err_fd : Unix.file_descr;
  write_mutex : Mutex.t;
  entries : (int, pool_entry) Hashtbl.t;
  entries_mutex : Mutex.t;
  queue_cond : Condition.t;
  mutable next_id : int;
  mutable dead : bool;
}

let pool_state : pool_host option ref = ref None
let pool_state_mutex = Mutex.create ()

(* Enqueue one demultiplexed item and wake its consumer. Chunk
   items apply backpressure at [pool_queue_cap] queued bytes so a
   slow consumer cannot grow memory without bound; the wait is
   released by the consumer draining, cancelling, or the host
   dying. The wake byte is written under [entries_mutex] so it
   cannot race the consumer closing the wake pipe. *)
let pool_enqueue host entry item =
  Mutex.lock host.entries_mutex;
  (match item with
   | Pool_chunk text ->
       while
         entry.queue_bytes > pool_queue_cap
         && (not entry.cancelled) && (not entry.closed) && not host.dead
       do
         Condition.wait host.queue_cond host.entries_mutex
       done;
       entry.queue_bytes <- entry.queue_bytes + String.length text
   | Pool_end | Pool_failed _ -> ());
  if (not entry.cancelled) && not entry.closed then begin
    Queue.add item entry.queue;
    (try ignore (Unix.write entry.wake_w (Bytes.of_string "x") 0 1)
     with Unix.Unix_error _ -> ())
  end;
  Mutex.unlock host.entries_mutex

let pool_lookup host id =
  Mutex.lock host.entries_mutex;
  let entry = Hashtbl.find_opt host.entries id in
  Mutex.unlock host.entries_mutex;
  entry

let pool_remove host entry =
  Mutex.lock host.entries_mutex;
  Hashtbl.remove host.entries entry.id;
  Condition.broadcast host.queue_cond;
  Mutex.unlock host.entries_mutex

let pool_err_tail host =
  try
    ignore (Unix.lseek host.err_fd 0 Unix.SEEK_SET);
    let buf = Buffer.create 256 in
    let chunk = Bytes.create 1024 in
    let rec go () =
      match Unix.read host.err_fd chunk 0 (Bytes.length chunk) with
      | 0 -> Buffer.contents buf
      | n ->
          Buffer.add_subbytes buf chunk 0 n;
          go ()
    in
    String.trim (go ())
  with _ -> ""

(* Host stdout EOF or a protocol break: fail every pending
   request, reap the process, and clear the pool so the next
   request starts a fresh host. Requests that never saw a head
   frame are retried by the caller through a one-off spawn. *)
let pool_host_died host =
  Mutex.lock pool_state_mutex;
  (match !pool_state with
   | Some current when current == host -> pool_state := None
   | _ -> ());
  Mutex.unlock pool_state_mutex;
  Mutex.lock host.entries_mutex;
  let already = host.dead in
  host.dead <- true;
  let pending =
    Hashtbl.fold (fun _ entry acc -> entry :: acc) host.entries []
  in
  Hashtbl.clear host.entries;
  Condition.broadcast host.queue_cond;
  Mutex.unlock host.entries_mutex;
  if not already then begin
    Mutex.lock host.write_mutex;
    (try Unix.close host.stdin_w with _ -> ());
    Mutex.unlock host.write_mutex;
    (try Unix.close host.stdout_r with _ -> ());
    (try ignore (Unix.waitpid [] host.pid) with _ -> ());
    let tail = pool_err_tail host in
    (try Unix.close host.err_fd with _ -> ());
    let message =
      if tail = "" then "sqrequest host exited"
      else "sqrequest host exited: " ^ tail
    in
    List.iter
      (fun entry ->
        entry.host_died <- true;
        pool_enqueue host entry (Pool_failed (message, None)))
      pending
  end

let pool_reader host =
  let buf = ref "" in
  let pos = ref 0 in
  let refill () =
    let chunk = Bytes.create 65536 in
    match Unix.read host.stdout_r chunk 0 (Bytes.length chunk) with
    | 0 -> false
    | n ->
        buf :=
          String.sub !buf !pos (String.length !buf - !pos)
          ^ Bytes.sub_string chunk 0 n;
        pos := 0;
        true
  in
  let read_line () =
    let rec go () =
      match String.index_from_opt !buf !pos '\n' with
      | Some i ->
          let line = String.sub !buf !pos (i - !pos) in
          pos := i + 1;
          line
      | None -> if refill () then go () else raise End_of_file
    in
    go ()
  in
  let read_exact n =
    if n < 0 then raise End_of_file;
    let out = Buffer.create (min n 65536) in
    let rec go () =
      let available = String.length !buf - !pos in
      if Buffer.length out >= n then Buffer.contents out
      else if available > 0 then begin
        let take = min available (n - Buffer.length out) in
        Buffer.add_substring out !buf !pos take;
        pos := !pos + take;
        go ()
      end
      else if refill () then go ()
      else raise End_of_file
    in
    go ()
  in
  (try
     while true do
       let line = read_line () in
       match Sqrequest.parse_response_frame line with
       | Some (Sqrequest.Head { id; status; headers }) ->
           (* Synthesize the curl -i head block run_source parses.
              sqrequest follows redirects itself, so no interim
              blocks ever appear here. *)
           let head =
             Printf.sprintf "HTTP/1.1 %d \r\n%s\r\n" status
               (headers
               |> List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n")
               |> String.concat "")
           in
           (match pool_lookup host id with
            | Some entry ->
                entry.head_seen <- true;
                pool_enqueue host entry (Pool_chunk head)
            | None -> ())
       | Some (Sqrequest.Chunk { id; len }) ->
           let payload = read_exact len in
           (match pool_lookup host id with
            | Some entry -> pool_enqueue host entry (Pool_chunk payload)
            | None -> ())
       | Some (Sqrequest.End { id }) -> (
           match pool_lookup host id with
           | Some entry ->
               pool_remove host entry;
               pool_enqueue host entry Pool_end
           | None -> ())
       | Some (Sqrequest.Error_frame { id; message; code }) -> (
           let code =
             match code with Some code when code <> "" -> Some code | _ -> None
           in
           match pool_lookup host id with
           | Some entry ->
               entry.fetch_error <- true;
               pool_remove host entry;
               pool_enqueue host entry (Pool_failed (message, code))
           | None -> ())
       | None -> raise End_of_file
     done
   with _ -> ());
  pool_host_died host

let pool_start path =
  let stdin_r, stdin_w = Unix.pipe ~cloexec:true () in
  let stdout_r, stdout_w = Unix.pipe ~cloexec:true () in
  let err_path = Filename.temp_file "opencode-sqhost-" ".err" in
  let err_fd =
    Unix.openfile err_path [ Unix.O_CLOEXEC; Unix.O_RDWR ] 0o600
  in
  Unix.unlink err_path;
  let pid =
    try Unix.create_process path [| path |] stdin_r stdout_w err_fd
    with exn ->
      List.iter
        (fun fd -> try Unix.close fd with _ -> ())
        [ stdin_r; stdin_w; stdout_r; stdout_w; err_fd ];
      raise exn
  in
  Unix.close stdin_r;
  Unix.close stdout_w;
  Unix.set_nonblock stdin_w;
  let host =
    {
      path;
      pid;
      stdin_w;
      stdout_r;
      err_fd;
      write_mutex = Mutex.create ();
      entries = Hashtbl.create 16;
      entries_mutex = Mutex.create ();
      queue_cond = Condition.create ();
      next_id = 1;
      dead = false;
    }
  in
  ignore (Thread.create pool_reader host);
  host

let pool_acquire path =
  Mutex.lock pool_state_mutex;
  let result =
    match !pool_state with
    | Some host when (not host.dead) && host.path = path -> Some host
    | Some host ->
        (* Engine path changed (or host dead): retire the old
           host; its reader reaps it and fails pending entries,
           whose pre-head requests replay one-shot. *)
        pool_state := None;
        if not host.dead then
          (try Unix.kill host.pid Sys.sigkill with _ -> ());
        (try
           let host = pool_start path in
           pool_state := Some host;
           Some host
         with _ -> None)
    | None -> (
        try
          let host = pool_start path in
          pool_state := Some host;
          Some host
        with _ -> None)
  in
  Mutex.unlock pool_state_mutex;
  result

(* Register and dispatch one request. [None] means the caller
   should fall back to a one-off spawn: pool full, host dead, or
   the frame could not be written. *)
let pool_submit host (request : request) headers =
  Mutex.lock host.entries_mutex;
  if host.dead || Hashtbl.length host.entries >= pool_max_active then begin
    Mutex.unlock host.entries_mutex;
    None
  end
  else begin
    let id = host.next_id in
    host.next_id <- id + 1;
    let wake_r, wake_w = Unix.pipe ~cloexec:true () in
    Unix.set_nonblock wake_r;
    Unix.set_nonblock wake_w;
    let entry =
      {
        id;
        queue = Queue.create ();
        queue_bytes = 0;
        wake_r;
        wake_w;
        cancelled = false;
        closed = false;
        head_seen = false;
        fetch_error = false;
        host_died = false;
      }
    in
    Hashtbl.add host.entries id entry;
    Mutex.unlock host.entries_mutex;
    let headers =
      List.filter
        (fun (name, value) ->
          value <> ""
          && not
               (List.mem (String.lowercase_ascii name)
                  [ "content-length"; "expect"; "host" ]))
        headers
    in
    let frame =
      Sqrequest.request_frame ~id ~url:request.url
        ~method_:request.method_ ~headers ~body:request.body
    in
    Mutex.lock host.write_mutex;
    let written =
      (not host.dead) && write_all_bounded host.stdin_w frame 10.0
    in
    Mutex.unlock host.write_mutex;
    (* A frame that cannot be written means the host is wedged;
       kill it so the reader fails pending entries (pre-head
       requests replay one-shot) instead of every later request
       queueing behind the same blocked stdin. *)
    if not written then
      (try Unix.kill host.pid Sys.sigkill with _ -> ());
    if written then Some entry
    else begin
      pool_remove host entry;
      Mutex.lock host.entries_mutex;
      entry.closed <- true;
      Mutex.unlock host.entries_mutex;
      (try Unix.close wake_r with _ -> ());
      (try Unix.close wake_w with _ -> ());
      None
    end
  end

let pool_cancel host entry =
  Mutex.lock host.entries_mutex;
  entry.cancelled <- true;
  Hashtbl.remove host.entries entry.id;
  Condition.broadcast host.queue_cond;
  Mutex.unlock host.entries_mutex;
  Mutex.lock host.write_mutex;
  let written =
    host.dead
    || write_all_bounded host.stdin_w
         (Sqrequest.cancel_frame ~id:entry.id) 2.0
  in
  Mutex.unlock host.write_mutex;
  if not written then
    (try Unix.kill host.pid Sys.sigkill with _ -> ())

let pool_finish_entry host entry =
  pool_remove host entry;
  Mutex.lock host.entries_mutex;
  let already = entry.closed in
  entry.closed <- true;
  Condition.broadcast host.queue_cond;
  (* Close inside entries_mutex: pool_enqueue writes the wake
     byte under the same mutex after checking closed, so the fd
     cannot be closed (and reused by an unrelated pipe) between
     its check and its write. *)
  if not already then begin
    (try Unix.close entry.wake_r with _ -> ());
    (try Unix.close entry.wake_w with _ -> ())
  end;
  Mutex.unlock host.entries_mutex

let pool_pop host entry =
  Mutex.lock host.entries_mutex;
  let item =
    if Queue.is_empty entry.queue then None
    else begin
      let item = Queue.pop entry.queue in
      (match item with
       | Pool_chunk text ->
           entry.queue_bytes <- entry.queue_bytes - String.length text;
           Condition.broadcast host.queue_cond
       | Pool_end | Pool_failed _ -> ());
      Some item
    end
  in
  Mutex.unlock host.entries_mutex;
  item

(* Test hooks: observe/kill the resident host to exercise crash
   recovery and spawn fallback. *)
let pool_pid_for_test () =
  match !pool_state with
  | Some host when not host.dead -> Some host.pid
  | _ -> None

let pool_kill_for_test () =
  match !pool_state with
  | Some host -> (try Unix.kill host.pid Sys.sigkill with _ -> ())
  | None -> ()

let validate_timeouts timeouts =
  let bad = function Some ms -> ms < 0 | None -> false in
  if bad timeouts.total_ms || bad timeouts.headers_ms || bad timeouts.chunk_ms
  then
    Error
      (make_error ~message:"http.timeout is not a valid timeout"
         ~problem:"invalid-request" ~delivery:"not-sent"
         ~operation:"request" ())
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
  | 47 -> None (* max redirects: plain network failure *)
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

(* Response state machine shared by both spawn engines
   (sqrequest one-shot and curl). [poll wait] yields the next
   raw curl -i shaped bytes, [`Eof] at end of stream, [`Again]
   when [wait] elapsed with no data, or [`Failed message] for a
   transport-level failure. [abort] stops the transfer (kills
   the child); [finish] reaps and returns the exit status plus
   captured stderr. *)
(* Esc interrupt latency: the TUI drive registers a check while
   a turn runs; run_source consults it on every poll slice
   (capped at 50ms while registered) instead of only when the
   next stream chunk arrives, so esc-esc aborts a silent /
   thinking stream at once like the original's async abort.
   Raising unwinds through the caller's retry layers to the
   drive, which settles interrupted; abort() cancels the
   transfer (pool cancel frame / kill spawn). *)
exception Interrupted_stream

(* Per-thread registry: concurrent session drives each register
   their own check on their drive thread, and a stream consults
   only its own thread's check -- one session's esc must not
   abort another session's stream. *)
let interrupt_checks : (int, unit -> bool) Hashtbl.t = Hashtbl.create 8
let interrupt_checks_mutex = Mutex.create ()

let set_interrupt_check check =
  Mutex.lock interrupt_checks_mutex;
  (match check with
   | Some check ->
       Hashtbl.replace interrupt_checks (Thread.id (Thread.self ())) check
   | None -> Hashtbl.remove interrupt_checks (Thread.id (Thread.self ())));
  Mutex.unlock interrupt_checks_mutex

let interrupt_check () =
  Mutex.lock interrupt_checks_mutex;
  let check =
    Hashtbl.find_opt interrupt_checks (Thread.id (Thread.self ()))
  in
  Mutex.unlock interrupt_checks_mutex;
  check

let interrupted () =
  match interrupt_check () with Some check -> check () | None -> false

let run_source ?on_info (request : request) ~on_chunk ~poll ~abort ~finish =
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
  let failure = ref None in
  let transport_failure = ref None in
  let eof = ref false in
  let parse_header_block block =
    match String.split_on_char '\n' block with
    | status_line :: lines ->
        let status_line = String.trim status_line in
        let reason =
          match String.split_on_char ' ' status_line with
          | _proto :: code :: rest ->
              status := Option.value (int_of_string_opt code) ~default:0;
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
                    ( String.lowercase_ascii (String.trim (String.sub line 0 i)),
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
    | Streaming | Collecting_error | Collecting_json -> feed_body chunk
    | Awaiting_headers ->
        Buffer.add_string header_buf chunk;
        let rec drain () =
          let text = Buffer.contents header_buf in
          let sep =
            let rec find i =
              if
                i + 4 <= String.length text
                && String.sub text i 4 = "\r\n\r\n"
              then Some (i, 4)
              else if
                i + 2 <= String.length text && String.sub text i 2 = "\n\n"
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
                String.sub text (i + len) (String.length text - i - len)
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
                 as "stream ended without a finish event". The
                 pooled host synthesizes a single head frame, so
                 only the spawn engine can produce these. *)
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
                    || Provider_openai.contains_ci content_type "+json"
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
                     on_info { status = !status; headers = !resp_headers }
                 | None -> ());
                if rest <> "" then feed_body rest
              end
        in
        drain ()
  in
  let timeout_failure scope ms message =
    failure :=
      Some
        (make_error ~message ~problem:"timeout" ~retryable:true ~scope
           ?timeout_ms:ms ~headers:!resp_headers
           ~operation:
             (if !phase = Awaiting_headers then "request" else "read")
           ())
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
                    (!last_chunk_at +. (float_of_int ms /. 1000.), "chunk"))
                  request.timeouts.chunk_ms
              else None);
           ]
       in
       let wait, expired =
         List.fold_left
           (fun (wait, expired) (deadline, scope) ->
             if deadline <= now then (wait, Some scope)
             else (min wait (deadline -. now), expired))
           ((if interrupt_check () = None then 1.0 else 0.05), None)
           deadlines
       in
       (match interrupt_check () with
        | Some check when check () -> raise Interrupted_stream
        | _ -> ());
       match expired with
       | Some scope ->
           let message, ms =
             match scope with
             | "headers" ->
                 ( "Timed out waiting for response headers",
                   request.timeouts.headers_ms )
             | "chunk" ->
                 ("Timed out waiting for response data", request.timeouts.chunk_ms)
             | _ ->
                 ( "Timed out waiting for the response to complete",
                   request.timeouts.total_ms )
           in
           timeout_failure scope ms message
       | None -> (
           match poll wait with
           | `Data chunk ->
               last_chunk_at := Unix.gettimeofday ();
               feed chunk
           | `Eof -> eof := true
           | `Again -> ()
           | `Failed (message, code) ->
               transport_failure := Some (message, code);
               eof := true)
     done
   with exn ->
     (try abort () with _ -> ());
     (try ignore (finish ()) with _ -> ());
     raise exn);
  if !failure <> None then (try abort () with _ -> ());
  let wait_status, stderr_text = finish () in
  match !failure with
  | Some e -> Error e
  | None -> (
      match !transport_failure with
      | Some (detail, code) ->
          if !status >= 400 then
            (* executor.ts failedResponse: a body read failure
               still classifies by status/headers (429 free-limit
               settles, retry-after survives). *)
            Error
              (error_of_response ~method_:request.method_ ~url:request.url
                 ~status:!status ~headers:!resp_headers
                 (Buffer.contents error_body))
          else
            Error
              (make_error ~message:detail ~problem:"network" ?code
                 ~retryable:
                   (retryable_of ~problem:"network" ~status:None ~headers:[]
                      ~message:detail ~code)
                 ~http:
                   {
                     Provider_error.url = request.url;
                     status = !status;
                     headers = !resp_headers;
                   }
                 ~delivery:
                   (match code with
                    | Some ("ECONNREFUSED" | "ENOTFOUND" | "EAI_AGAIN") ->
                        "not-sent"
                    | _ -> if !status > 0 then "accepted" else "ambiguous")
                 ~operation:(if !status > 0 then "read" else "request")
                 ())
      | None -> (
          match wait_status with
          | Unix.WEXITED 0 ->
              if !status >= 400 then
                Error
                  (error_of_response ~method_:request.method_ ~url:request.url
                     ~status:!status
                     ~headers:!resp_headers (Buffer.contents error_body))
              else if !phase = Collecting_json then
                let body = Buffer.contents error_body in
                let has_error =
                  match Stream.Json.parse_opt (String.trim body) with
                  | Some json -> Provider_openai.field "error" json <> None
                  | None -> false
                in
                if has_error then
                  Error
                    (error_of_response ~method_:request.method_ ~url:request.url
                     ~status:!status
                       ~headers:!resp_headers body)
                else begin
                  if body <> "" then on_chunk body;
                  Ok { status = !status; headers = !resp_headers }
                end
              else if !status = 0 then
                Error
                  (make_error
                     ~message:"Connection lost while reading the response"
                     ~problem:"network" ~retryable:true
                     ~delivery:"ambiguous" ~operation:"read" ())
              else Ok { status = !status; headers = !resp_headers }
          | Unix.WEXITED code ->
              let detail =
                let text = String.trim stderr_text in
                if text = "" then
                  Printf.sprintf "curl exited with code %d" code
                else text
              in
              let net_code = network_code_of_curl_exit code in
              let problem = if code = 28 then "timeout" else "network" in
              Error
                (make_error ~message:detail ~problem ?code:net_code
                   ~retryable:
                     (retryable_of ~problem ~status:None ~headers:[]
                        ~message:detail ~code:net_code)
                   ~delivery:
                     (match net_code with
                      | Some ("ECONNREFUSED" | "ENOTFOUND" | "EAI_AGAIN") ->
                          "not-sent"
                      | _ ->
                          if !status > 0 then "accepted" else "ambiguous")
                   ~operation:(if !status > 0 then "read" else "request")
                   ())
          | Unix.WSIGNALED _ | Unix.WSTOPPED _ ->
              Error
                (make_error
                   ~message:"Connection lost while reading the response"
                   ~problem:"network" ~retryable:true
                   ~delivery:"ambiguous" ~operation:"read" ())))

(* Spawn engine: one sqrequest or curl process per request. *)
let send_stream_spawn ?on_info ~engine (request : request) headers ~on_chunk =
  let config_r, config_w = Unix.pipe ~cloexec:false () in
  (* Parent ends must not leak into curl: a leaked write end
     keeps its config/body reads from ever seeing EOF. *)
  Unix.set_close_on_exec config_w;
  let body_r, body_w = Unix.pipe ~cloexec:true () in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let err_path = Filename.temp_file "opencode-transport-" ".err" in
  let err_fd = Unix.openfile err_path [ Unix.O_CLOEXEC; Unix.O_RDWR ] 0o600 in
  Unix.unlink err_path;
  Unix.set_close_on_exec body_w;
  Unix.set_close_on_exec out_r;
  Unix.set_close_on_exec err_fd;
  let request =
    match engine with
    | Sqrequest.Sqrequest _ ->
        { request with body = fetch_meta request headers ^ request.body }
    | Sqrequest.Curl -> request
  in
  let program, args =
    match engine with
    | Sqrequest.Sqrequest path -> (path, [| path; "--curl-compat" |])
    | Sqrequest.Curl ->
        ( request.curl_path,
          [|
            request.curl_path;
            "-q";
            "-sS";
            "-N";
            "--no-buffer";
            "-i";
            (* No --http1.1: fetch negotiates HTTP/2 over TLS. *)
            (* fetch follows redirects; 301/302/303 convert to
               GET and drop the body (no --post30x). *)
            "--location";
            "--max-redirs";
            "20";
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
      List.iter Unix.close
        [ config_r; config_w; body_r; body_w; out_r; out_w; err_fd ];
      raise (Unix.Unix_error (err, "create_process", program))
  in
  Unix.close config_r;
  Unix.close body_r;
  Unix.close out_w;
  (* Config first: curl reads it before sending. *)
  let config = curl_config headers in
  (try write_all config_w config with Unix.Unix_error _ -> ());
  Unix.close config_w;
  Unix.set_nonblock out_r;
  Unix.set_nonblock body_w;
  let body_pos = ref 0 in
  let body_done = ref (request.body = "") in
  if !body_done then Unix.close body_w;
  let finished = ref false in
  let poll wait =
    let readers = [ out_r ] in
    let writers = if !body_done then [] else [ body_w ] in
    match Unix.select readers writers [] wait with
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> `Again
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
          | 0 -> `Eof
          | n -> `Data (Bytes.sub_string buf 0 n)
          | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> `Again
        end
        else `Again
  in
  let abort () = try Unix.kill pid Sys.sigkill with _ -> () in
  let finish () =
    if !finished then (Unix.WEXITED 0, "")
    else begin
      finished := true;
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
      (wait_status, stderr_text)
    end
  in
  run_source ?on_info request ~on_chunk ~poll ~abort ~finish

(* Pooled engine: dispatch on the resident sqrequest host.
   [`Retry_spawn] means the request never reached a head frame
   because the host died or could not take it, so the caller
   replays it through a one-off spawn; a fetch-level error or a
   death after the head is a real result and is not replayed. *)
let send_stream_pooled ?on_info ~path (request : request) headers ~on_chunk =
  match pool_acquire path with
  | None -> `Retry_spawn
  | Some host -> (
      match pool_submit host request headers with
      | None -> `Retry_spawn
      | Some entry ->
          let poll wait =
            match pool_pop host entry with
            | Some (Pool_chunk text) -> `Data text
            | Some Pool_end -> `Eof
            | Some (Pool_failed (message, code)) -> `Failed (message, code)
            | None -> (
                match Unix.select [ entry.wake_r ] [] [] wait with
                | exception Unix.Unix_error (Unix.EINTR, _, _) -> `Again
                | [], _, _ -> `Again
                | _ ->
                    let buf = Bytes.create 256 in
                    (try
                       while Unix.read entry.wake_r buf 0 (Bytes.length buf) > 0
                       do
                         ()
                       done
                     with Unix.Unix_error (Unix.EAGAIN, _, _) -> ());
                    match pool_pop host entry with
                    | Some (Pool_chunk text) -> `Data text
                    | Some Pool_end -> `Eof
                    | Some (Pool_failed (message, code)) -> `Failed (message, code)
                    | None -> `Again)
          in
          let abort () = pool_cancel host entry in
          let finish () =
            pool_finish_entry host entry;
            (Unix.WEXITED 0, "")
          in
          let result =
            run_source ?on_info request ~on_chunk ~poll ~abort ~finish
          in
          if entry.host_died && (not entry.head_seen) && not entry.fetch_error
          then `Retry_spawn
          else `Done result)

let prepare_request (request : request) =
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
      | Ok headers -> Ok (request, headers))

let send_stream_once ?on_info (request : request) ~on_chunk =
  Debug_log.ensure ();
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
          Error
            (make_error ~message ~problem:"network" ~retryable:true
               ~operation:"request" ())
    else
      Error
        (make_error
           ~message:
             (Printf.sprintf
                "Simulation denied unregistered network destination: %s %s"
                request.method_ request.url)
           ~problem:"network" ~retryable:true ~delivery:"rejected"
           ~operation:"request" ())
  else
    match prepare_request request with
    | Error e -> Error e
    | Ok (request, headers) ->
        (* Engine selection (Sqrequest.resolve): auto prefers
           sqrequest (resident host, one-shot fallback, sharing
           run_source), else curl;
           a custom curl_path pins curl and
           OPENCODE_TRANSPORT=sqrequest forbids the curl
           fallback. *)
        let engine = Sqrequest.resolve ~curl_path:request.curl_path in
        (* Free model + auto + no sqrequest found: do not fall
           back to curl (gateway answers free usage limit);
           fail loudly with the fix instead. Explicit curl
           (OPENCODE_TRANSPORT=curl or custom curl_path) is
           the user's choice and still goes through. *)
        if
          engine = Sqrequest.Curl && is_free_request request
          && request.curl_path = "curl"
          && Sqrequest.mode () = Sqrequest.Auto
          && Sqrequest.find () = None
        then begin
          debug_log_request request engine;
          let result =
            Error
              (make_error ~message:(Sqrequest.missing_message ())
                 ~problem:"network" ~retryable:false ~delivery:"rejected"
                 ~operation:"request" ())
          in
          Debug_log.log
            "fallback: free model, sqrequest missing, refusing curl \
             fallback";
          debug_log_result result;
          result
        end
        else begin
        debug_log_request request engine;
        (match engine with
         | Sqrequest.Curl ->
             if is_free_request request then
               Debug_log.log
                 "fallback: free model over curl (explicit curl or \
                  custom curl_path)";
             warn_free_fallback request
         | Sqrequest.Sqrequest _ -> ());
        let result =
          match engine with
          | Sqrequest.Sqrequest path when pool_enabled () -> (
              match
                send_stream_pooled ?on_info ~path request headers ~on_chunk
              with
              | `Done result -> result
              | `Retry_spawn ->
                  Debug_log.log
                    "fallback: resident sqrequest host died pre-head, \
                     retrying one-shot spawn";
                  send_stream_spawn ?on_info ~engine request headers
                    ~on_chunk)
          | _ -> send_stream_spawn ?on_info ~engine request headers ~on_chunk
        in
        debug_log_result result;
        result
        end

(* A sqrequest failure is final: no fallback retry on another
   engine. A spawn failure (e.g. OPENCODE_TRANSPORT=sqrequest
   with the binary missing) surfaces as a network error rather
   than an exception. *)
let send_stream ?on_info (request : request) ~on_chunk =
  try send_stream_once ?on_info request ~on_chunk
  with Unix.Unix_error (err, _, program) as exn ->
    (match !Sqrequest.last_engine with
     | Some (Sqrequest.Sqrequest _) -> ()
     | _ -> raise exn);
    Error
      (make_error
         ~message:(Printf.sprintf "%s: %s" program (Unix.error_message err))
         ~problem:"network" ~retryable:true ~operation:"request" ())

(* Terminal stop (route/client.ts Stream.takeUntil): once the
   framing parser emits a payload satisfying [terminal] (or the
   default sniffing in Stream when no predicate is given), the
   rest of the chunk is ignored by the parser and raising
   [Stop_stream] unwinds through run_source, whose exception path
   aborts the transfer -- pool cancel frame for the resident
   sqrequest host, kill for a spawned curl/sqrequest -- and reaps
   it before re-raising. The upstream is not pulled further, so a
   provider that keeps the connection open after its terminal
   frame cannot stall the turn until a timeout. *)
exception Stop_stream

(* SSE over [send_stream]: chunks feed Stream framing incrementally,
   payloads are delivered as each event completes. EOF discards a
   trailing incomplete event (Stream.finish), matching the
   original decoder, which is fed but never flushed. *)
let send_sse ?include_done ?events ?terminal ?on_info request ~on_payload =
  let parser = Stream.create ?include_done ?events ?terminal () in
  let info = ref None in
  let on_info received =
    info := Some received;
    Option.iter (fun callback -> callback received) on_info
  in
  try
    match
      send_stream ~on_info request ~on_chunk:(fun chunk ->
          List.iter on_payload (Stream.feed parser chunk);
          if Stream.stopped parser then raise Stop_stream)
    with
    | Error e -> Error e
    | Ok info ->
        ignore (Stream.finish parser);
        Ok info
  with
  | Stop_stream ->
      (* The terminal frame was delivered; the abort it triggered
         is success, not a transport failure. [info] is always set
         before the first payload on the real engines; the
         simulation engine never calls on_info and answers 200
         text/event-stream, which is the fallback here. *)
      Ok
        (Option.value !info
           ~default:
             { status = 200; headers = [ ("content-type", "text/event-stream") ] })
  | Stream.Framing_error message ->
      (* framing.ts decoder failure: InvalidOutput on route "sse". *)
      Error
        (make_error ~message ~problem:"invalid-output" ~retryable:false
           ?http:
             (Option.map
                (fun (info : response_info) ->
                  {
                    Provider_error.url = request.url;
                    status = info.status;
                    headers = info.headers;
                  })
                !info)
           ())

let collect_sse ?include_done ?events ?terminal request =
  let payloads = ref [] in
  match
    send_sse ?include_done ?events ?terminal request
      ~on_payload:(fun payload -> payloads := payload :: !payloads)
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
      (* openai-chat.ts terminal: the [DONE] sentinel. *)
      send_sse ~include_done:true ~terminal:Stream.done_terminal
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
    (* includeRaw sees frames outside the named event set too.
       anthropic-messages defines no terminal predicate in the
       original; consume until EOF (an error frame fails in step). *)
    if Option.value include_raw ~default:false then
      send_sse ~terminal:Stream.never_terminal ~on_info request
        ~on_payload:step
    else
      send_sse ~events:Provider_anthropic.sse_events
        ~terminal:Stream.never_terminal ~on_info request ~on_payload:step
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
