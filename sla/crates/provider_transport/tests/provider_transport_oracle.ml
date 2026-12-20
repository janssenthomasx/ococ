(* Oracle for provider_transport: real lib/provider_transport.ml
   + real lib/provider_error.ml + real lib/stream.ml + real
   lib/json.ml, with scripted stubs for Provider_openai /
   Provider_anthropic / Sqrequest / Debug_log / Ai_core /
   Simulated_provider / Message. Spawn engines run against a
   fake curl/sqrequest script; the pool runs against a fake
   resident host program. Direct run_source cases use scripted
   poll/abort/finish. TZ=UTC (runner) makes parse_http_date's
   mktime/gmtime correction the identity. *)
open Provider_transport

let show label value = Printf.printf "== %s ==\n%s\n--\n%!" label value

let opt_str = function None -> "none" | Some s -> "some:" ^ s
let opt_int = function None -> "none" | Some n -> "some:" ^ string_of_int n
let bool_s b = if b then "true" else "false"

let show_headers headers =
  String.concat "," (List.map (fun (n, v) -> n ^ "=" ^ v) headers)

let show_http = function
  | None -> "none"
  | Some h ->
      Printf.sprintf "some:%s|%d|%s" h.Provider_error.url h.status
        (show_headers h.headers)

let show_error (e : error) =
  String.concat "\n"
    [
      "message:" ^ e.message;
      "problem:" ^ e.problem;
      "status:" ^ opt_int e.status;
      "code:" ^ opt_str e.code;
      "retry_after_ms:" ^ opt_int e.retry_after_ms;
      "retryable:" ^ bool_s e.retryable;
      "scope:" ^ opt_str e.scope;
      "timeout_ms:" ^ opt_int e.timeout_ms;
      "headers:" ^ show_headers e.headers;
      "body:" ^ opt_str e.body;
      "http:" ^ show_http e.http;
      "cause:" ^ opt_str e.cause;
      "delivery:" ^ opt_str e.delivery;
      "operation:" ^ opt_str e.operation;
    ]

let show_result label = function
  | Ok info ->
      show label
        (Printf.sprintf "ok:%d|%s" info.status (show_headers info.headers))
  | Error e -> show label ("error\n" ^ show_error e)

let show_headers_result label = function
  | Ok headers -> show label ("ok:" ^ show_headers headers)
  | Error e -> show label ("error\n" ^ show_error e)

let show_timeouts t =
  Printf.sprintf "total=%s headers=%s chunk=%s" (opt_int t.total_ms)
    (opt_int t.headers_ms) (opt_int t.chunk_ms)

let show_auth = function
  | No_auth -> "no-auth"
  | Bearer k -> "bearer:" ^ k
  | Header (n, k) -> "header:" ^ n ^ ":" ^ k
  | Api_key { header; prefix; key } ->
      Printf.sprintf "api-key:%s|%s|%s" header prefix key

let work_dir = Sys.getenv "PT_WORK"
let fake_curl = Sys.getenv "PT_FAKE_CURL"
let fake_host = Sys.getenv "PT_FAKE_HOST"

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let read_file path =
  try
    let ic = open_in_bin path in
    let buf = Buffer.create 256 in
    (try
       while true do
         Buffer.add_string buf (input_line ic);
         Buffer.add_char buf '\n'
       done
     with End_of_file -> ());
    close_in ic;
    Buffer.contents buf
  with _ -> ""

let read_file_raw path =
  try
    let ic = open_in_bin path in
    let len = in_channel_length ic in
    let s = really_input_string ic len in
    close_in ic;
    s
  with _ -> ""

let normalize_fd text =
  let buf = Buffer.create (String.length text) in
  let i = ref 0 in
  let n = String.length text in
  while !i < n do
    if
      !i + 8 <= n
      && String.sub text !i 8 = "/dev/fd/"
      && !i + 8 < n
      && text.[!i + 8] >= '0' && text.[!i + 8] <= '9'
    then begin
      Buffer.add_string buf "/dev/fd/N";
      i := !i + 8;
      while !i < n && text.[!i] >= '0' && text.[!i] <= '9' do incr i done
    end
    else begin
      Buffer.add_char buf text.[!i];
      incr i
    end
  done;
  Buffer.contents buf

let spawn_log_path = Filename.concat work_dir "spawn.log"
let host_log_path = Filename.concat work_dir "host.log"
let resp_path = Filename.concat work_dir "resp.txt"

let reset_spawn () =
  write_file spawn_log_path "";
  Unix.putenv "PT_SPAWN_LOG" spawn_log_path;
  Unix.putenv "PT_RESP_FILE" resp_path;
  Unix.putenv "PT_EXIT" "0";
  Unix.putenv "PT_STDERR_TEXT" "";
  Unix.putenv "PT_SLEEP_BEFORE" "";
  Unix.putenv "PT_SLEEP_MID" "";
  Unix.putenv "PT_SPLIT_AT" "";
  Unix.putenv "PT_SIGNAL" ""

let show_spawn_log label program =
  let program =
    if program = fake_curl then "FAKE_CURL"
    else if program = fake_host then "FAKE_HOST"
    else program
  in
  let raw = read_file_raw spawn_log_path in
  let raw =
    if String.length raw > 0 && raw.[String.length raw - 1] = '\n' then
      String.sub raw 0 (String.length raw - 1)
    else raw
  in
  show label ("program:" ^ program ^ "\n" ^ normalize_fd raw)

let reset_all () =
  Debug_log.reset ();
  Provider_openai.log := [];
  Provider_anthropic.log := [];
  Sqrequest.mode_ref := Sqrequest.Auto;
  Sqrequest.find_ref := None;
  Sqrequest.last_engine := None;
  Ai_core.Request_encoding.mode := 0;
  Simulated_provider.kind := 0;
  Simulated_provider.chunks := [];
  Simulated_provider.error_message := "";
  free_fallback_warned := false;
  set_interrupt_check None;
  Unix.putenv "OPENCODE_SQREQUEST_HOST" "";
  Unix.putenv "OPENCODE_SIMULATE" "";
  Unix.putenv "OPENCODE_DRIVE" "";
  Random.init 42;
  reset_spawn ()

let chunks : string list ref = ref []
let infos : response_info list ref = ref []
let events : string list ref = ref []
let payloads : string list ref = ref []

let reset_collect () =
  chunks := [];
  infos := [];
  events := [];
  payloads := []

let show_chunks label =
  show label (String.concat "|" !chunks);
  show (label ^ "-infos")
    (String.concat "|"
       (List.map
          (fun (i : response_info) ->
            string_of_int i.status ^ ":" ^ show_headers i.headers)
          !infos))

let show_debug label =
  let text = String.concat "\n" (Debug_log.take_lines ()) in
  let text =
    let rec go i =
      if i + String.length fake_curl <= String.length text
         && String.sub text i (String.length fake_curl) = fake_curl
      then
        String.sub text 0 i ^ "FAKE_CURL"
        ^ String.sub text (i + String.length fake_curl)
            (String.length text - i - String.length fake_curl)
      else if i < String.length text then go (i + 1)
      else text
    in
    go 0
  in
  show label text

let () =
  (* ---- timeouts / auth construction ---- *)
  show "timeouts-default" (show_timeouts default_timeouts);
  List.iteri
    (fun i total ->
      show (Printf.sprintf "timeouts-total-%d" i)
        (show_timeouts (timeouts_of_total total)))
    [ 0; 5000; -5; 1 ];
  show "api-key-default" (show_auth (api_key "k1"));
  show "api-key-cap" (show_auth (api_key ~header:"Authorization" "k2"));
  show "api-key-x" (show_auth (api_key ~header:"x-api-key" "k3"));
  show "api-key-prefix" (show_auth (api_key ~prefix:"Token " "k4"));
  show "api-key-empty-prefix" (show_auth (api_key ~prefix:"" "k5"));
  show "openai-auth" (show_auth (openai_auth "k6"));
  show "anthropic-auth" (show_auth (anthropic_auth "k7"));

  (* ---- auth_headers ---- *)
  let auth_case label auth headers =
    let req = make_request ~url:"https://x.test/" ~body:"{}" ~headers ~auth () in
    show_headers_result label (auth_headers req)
  in
  auth_case "auth-none" No_auth [ ("a", "1") ];
  auth_case "auth-bearer" (Bearer "sek") [ ("authorization", "old"); ("b", "2") ];
  auth_case "auth-bearer-empty" (Bearer "") [];
  auth_case "auth-bearer-redacted" (Bearer "<redacted>") [];
  auth_case "auth-header" (Header ("x-key", "v")) [ ("X-Key", "old") ];
  auth_case "auth-apikey" (api_key ~header:"x-api-key" "v") [];
  auth_case "auth-apikey-empty" (api_key "") [];

  (* ---- header helpers ---- *)
  let hs = [ ("Content-Type", " text/plain "); ("x-a", "1"); ("x-a", "2") ] in
  show "hv-1" (opt_str (header_value "content-type" hs));
  show "hv-2" (opt_str (header_value "X-A" hs));
  show "hv-3" (opt_str (header_value "missing" hs));
  show "hv-empty" (opt_str (header_value "x" []));
  show "sh-1" (show_headers (set_header hs ("x-a", "9")));
  show "sh-2" (show_headers (set_header hs ("new", "v")));
  show "sh-3" (show_headers (set_header [] ("a", "b")));

  (* ---- clamp / retry-after ---- *)
  List.iteri
    (fun i v ->
      show (Printf.sprintf "clamp-%d" i) (string_of_int (clamp_retry_after v)))
    [ -1.0; 0.0; 0.2; 1.5; 1e20; infinity; neg_infinity; nan; 9007199254740991.0 ];
  let now = 1700000000.0 in
  let ra_case label headers = show label (opt_int (retry_after_ms ~now headers)) in
  ra_case "ra-ms" [ ("retry-after-ms", "1500") ];
  ra_case "ra-ms-float" [ ("retry-after-ms", "1500.2") ];
  ra_case "ra-ms-bad-fallback" [ ("retry-after-ms", "x"); ("retry-after", "3") ];
  ra_case "ra-sec" [ ("retry-after", "2") ];
  ra_case "ra-sec-float" [ ("retry-after", "0.5") ];
  ra_case "ra-sec-neg" [ ("retry-after", "-5") ];
  ra_case "ra-none" [];
  ra_case "ra-inf" [ ("retry-after", "inf") ];
  ra_case "ra-nan" [ ("retry-after", "nan") ];
  ra_case "ra-date" [ ("retry-after", "Tue, 14 Nov 2023 22:13:20 GMT") ];
  ra_case "ra-date-past" [ ("retry-after", "Tue, 14 Nov 2023 22:12:20 GMT") ];
  ra_case "ra-date-badmonth" [ ("retry-after", "Tue, 14 Foo 2023 22:13:20 GMT") ];
  ra_case "ra-date-day32" [ ("retry-after", "Tue, 32 Jan 2023 00:00:00 GMT") ];
  ra_case "ra-date-hour25" [ ("retry-after", "Tue, 14 Nov 2023 25:00:00 GMT") ];
  ra_case "ra-date-sec60" [ ("retry-after", "Tue, 14 Nov 2023 22:13:60 GMT") ];
  ra_case "ra-date-1970" [ ("retry-after", "Thu, 01 Jan 1970 00:00:00 GMT") ];
  ra_case "ra-date-spaces" [ ("retry-after", "Tue,  14   Nov 2023 22:13:20 GMT") ];
  ra_case "ra-date-badtime" [ ("retry-after", "Tue, 14 Nov 2023 22:13 GMT") ];
  ra_case "ra-date-hexday" [ ("retry-after", "Tue, 0xE Nov 2023 22:13:20 GMT") ];
  ra_case "ra-date-year0" [ ("retry-after", "Sat, 01 Jan 0000 00:00:00 GMT") ];
  ra_case "ra-case" [ ("Retry-After", "4") ];
  ra_case "ra-ms-trim" [ ("retry-after-ms", " 250 ") ];

  (* ---- retryable_of ---- *)
  let rb label problem status headers message code =
    show label
      (bool_s (retryable_of ~problem ~status ~headers ~message ~code))
  in
  rb "rb-cert-msg" "network" None [] "certificate verify failed" None;
  rb "rb-cert-code" "internal" (Some 500) [] "boom" (Some "ERR_CERT_EXPIRED");
  rb "rb-cert-selfsigned" "network" None [] "self-signed certificate" None;
  rb "rb-quota-free" "quota" (Some 429) [] "FreeLimitGoActiveError" None;
  rb "rb-quota-free-code" "quota" (Some 429) [ ("x-should-retry", "true") ] "x" (Some "freelimitgoactiveerror");
  rb "rb-hint-true" "auth" (Some 401) [ ("x-should-retry", "true") ] "x" None;
  rb "rb-hint-false" "rate-limit" (Some 429) [ ("x-should-retry", "false") ] "x" None;
  rb "rb-hint-2xx" "rate-limit" (Some 200) [ ("x-should-retry", "false") ] "x" None;
  rb "rb-hint-nostatus" "rate-limit" None [ ("x-should-retry", "false") ] "x" None;
  rb "rb-hint-other" "rate-limit" (Some 429) [ ("x-should-retry", "yes") ] "x" None;
  List.iter
    (fun p -> rb ("rb-prob-" ^ p) p (Some 500) [] "x" None)
    [ "rate-limit"; "internal"; "incomplete-stream"; "unknown"; "network";
      "timeout"; "quota"; "auth"; "invalid-request"; "context-overflow";
      "payload-too-large"; "media-limit"; "invalid-reasoning";
      "content-policy"; "invalid-output" ];

  (* ---- retry_delay_ms ---- *)
  let mk_err problem ra =
    make_error ~message:"m" ~problem ?retry_after_ms:ra ()
  in
  List.iter
    (fun attempt ->
      show (Printf.sprintf "delay-%d" attempt)
        (opt_int (retry_delay_ms ~attempt (mk_err "network" None))))
    [ 0; 1; 2; 3; 4; 5; 10; 11; -1 ];
  show "delay-jitter-half" (opt_int (retry_delay_ms ~jitter:0.5 ~attempt:2 (mk_err "network" None)));
  show "delay-jitter-2" (opt_int (retry_delay_ms ~jitter:2.0 ~attempt:1 (mk_err "network" None)));
  show "delay-jitter-0" (opt_int (retry_delay_ms ~jitter:0.0 ~attempt:3 (mk_err "network" None)));
  show "delay-ra" (opt_int (retry_delay_ms ~attempt:1 (mk_err "rate-limit" (Some 5000))));
  show "delay-ra-cap" (opt_int (retry_delay_ms ~attempt:1 (mk_err "internal" (Some 9999999))));
  show "delay-ra-other" (opt_int (retry_delay_ms ~attempt:1 (mk_err "network" (Some 5000))));
  show "delay-ra-small" (opt_int (retry_delay_ms ~attempt:4 (mk_err "rate-limit" (Some 100))));

  (* ---- request_target ---- *)
  List.iteri
    (fun i url -> show (Printf.sprintf "target-%d" i) (request_target url))
    [
      "https://api.example.com/v1/chat?key=sek#frag";
      "HTTPS://User:Pass@Host.Test:8443/a/b?x=1";
      "https://host.test";
      "https://host.test?x=1";
      "https:///path";
      "not a url?query#frag";
      "/relative/path?x=1";
      "ftp://h/p";
      "https://h/a@b/c";
      "https://user@h/";
      "";
      "https://h/p#frag?query";
    ];

  (* ---- utf16 ---- *)
  let u16 label text =
    show label
      (Printf.sprintf "len=%d slice3=%s slice0=%s" (utf16_length text)
         (utf16_slice text 3) (utf16_slice text 0))
  in
  u16 "u16-ascii" "hello";
  u16 "u16-2byte" "caf\195\169x";
  u16 "u16-3byte" "\226\130\172ab";
  u16 "u16-4byte" "\240\159\152\128ab";
  u16 "u16-trunc" "a\195";
  u16 "u16-empty" "";
  show "u16-slice-emoji"
    (utf16_slice "\240\159\152\128\240\159\152\128" 3);

  (* ---- provider_message ---- *)
  let pm label method_ url status body =
    show label (provider_message ~method_ ~url ~status body)
  in
  pm "pm-err-msg" "POST" "https://h/v1" 500 "{\"error\":{\"message\":\"kaput\"}}";
  pm "pm-array" "POST" "https://h/v1" 500 "[{\"error\":{\"message\":\"arr\"}}]";
  pm "pm-err-str" "POST" "https://h/v1" 500 "{\"error\":\"plain\"}";
  pm "pm-message" "POST" "https://h/v1" 500 "{\"message\":\"m1\"}";
  pm "pm-Message" "POST" "https://h/v1" 500 "{\"Message\":\"M1\"}";
  pm "pm-detail" "POST" "https://h/v1" 500 "{\"detail\":\"d1\"}";
  pm "pm-errors" "POST" "https://h/v1" 500 "{\"errors\":[{\"message\":\"e1\"}]}";
  pm "pm-blank-skip" "POST" "https://h/v1" 500 "{\"error\":{\"message\":\"  \"},\"message\":\"second\"}";
  pm "pm-empty" "POST" "https://h/v1?x=1" 503 "";
  pm "pm-empty-nourl" "GET" "" 404 "   ";
  pm "pm-html" "POST" "https://h/v1" 502 "<html><body>bad</body></html>";
  pm "pm-doctype" "POST" "https://h/v1" 502 "<!DOCTYPE html>xx";
  pm "pm-text" "POST" "https://h/v1" 500 "raw failure text";
  pm "pm-long" "POST" "https://h/v1" 500 (String.make 2001 'a');
  pm "pm-long-emoji" "POST" "https://h/v1" 500
    (String.concat "" (List.init 1001 (fun _ -> "\240\159\152\128")));
  pm "pm-exact2000" "POST" "https://h/v1" 500 (String.make 2000 'b');

  (* ---- error_of_response ---- *)
  let eor label method_ status headers body =
    show label (show_error (error_of_response ~method_ ~url:"https://h.test/v1?k=1" ~status ~headers body))
  in
  eor "eor-429" "POST" 429 [ ("retry-after", "3") ]
    "{\"error\":{\"message\":\"slow down\",\"code\":\"rate_limit_exceeded\"}}";
  eor "eor-401" "POST" 401 [] "{\"error\":{\"message\":\"bad key\",\"code\":\"invalid_api_key\"}}";
  eor "eor-500" "POST" 500 [] "{\"error\":{\"message\":\"internal boom\"}}";
  eor "eor-400" "POST" 400 [] "{\"error\":{\"message\":\"bad request\"}}";
  eor "eor-quota-free" "POST" 429 []
    "{\"error\":{\"message\":\"FreeUsageLimitError: limit\",\"code\":\"FreeLimitGoActiveError\"}}";
  eor "eor-overflow" "POST" 400 []
    "{\"error\":{\"message\":\"prompt is too long for this model\"}}";
  eor "eor-type-code" "POST" 403 []
    "{\"error\":{\"message\":\"no\",\"type\":\"permission_error\"}}";
  eor "eor-root-code" "POST" 429 [] "{\"code\":\"too_many_requests\",\"message\":\"slow\"}";
  eor "eor-get" "GET" 404 [] "not here";
  eor "eor-2xx" "POST" 200 [ ("retry-after", "9") ]
    "{\"error\":{\"message\":\"weird ok\",\"code\":\"rate_limit_exceeded\"}}";
  eor "eor-hint-false" "POST" 500 [ ("x-should-retry", "false") ]
    "{\"error\":{\"message\":\"internal boom\"}}";
  eor "eor-413" "POST" 413 [] "{\"error\":{\"message\":\"too big\"}}";
  eor "eor-aws" "POST" 400 [ ("x-amzn-errortype", "ThrottlingException") ]
    "{\"message\":\"throttled\"}";
  eor "eor-nonjson" "POST" 502 [] "Bad Gateway";
  eor "eor-cert" "POST" 500 [] "{\"error\":{\"message\":\"certificate verify failed\"}}";

  (* ---- make_request sanitize ---- *)
  let mr label content_type body =
    let req =
      make_request ~url:"https://h/" ~body ~content_type ()
    in
    show label req.body
  in
  mr "mr-clean" "application/json" "{\"a\":1}";
  mr "mr-lone-high" "application/json" "x\237\160\128y";
  mr "mr-pair" "application/json" "x\237\160\128\237\176\128y";
  mr "mr-lone-low" "application/json" "x\237\176\128y";
  mr "mr-nonjson" "text/plain" "x\237\160\128y";
  mr "mr-trunc" "application/json" "x\195";
  mr "mr-4byte" "application/json" "x\240\159\152\128y";

  (* ---- validate / curl config / exit codes ---- *)
  let vt label t =
    match validate_timeouts t with
    | Ok () -> show label "ok"
    | Error e -> show label ("error\n" ^ show_error e)
  in
  vt "vt-ok" default_timeouts;
  vt "vt-neg-total" { total_ms = Some (-1); headers_ms = None; chunk_ms = None };
  vt "vt-neg-chunk" { total_ms = None; headers_ms = None; chunk_ms = Some (-2) };
  vt "vt-zero" { total_ms = Some 0; headers_ms = Some 0; chunk_ms = Some 0 };
  List.iteri
    (fun i v -> show (Printf.sprintf "cce-%d" i) (curl_config_escape v))
    [ "plain"; "say \"hi\""; "back\\slash"; "a\nb\rc"; ""; "\001\031" ];
  show "curl-config"
    (curl_config [ ("authorization", "Bearer k"); ("expect", ""); ("x-a", "v\"q") ]);
  show "curl-config-empty" (curl_config []);
  List.iter
    (fun code ->
      show (Printf.sprintf "exit-%d" code)
        (opt_str (network_code_of_curl_exit code)))
    [ 0; 6; 7; 28; 35; 47; 51; 52; 56; 58; 60; 64; 66; 77; 80; 82; 83; 90; 91; 99 ];

  (* ---- json_escape / fetch meta ---- *)
  List.iteri
    (fun i v -> show (Printf.sprintf "je-%d" i) (json_escape v))
    [ "plain"; "a\"b"; "a\\b"; "a\nb\rc\td"; "\001\031\127"; "caf\195\169" ];
  show "fetch-fields"
    (fetch_headers_fields
       [ ("a", "1"); ("content-length", "5"); ("Host", "h"); ("expect", "x");
         ("empty", ""); ("b", "v\"q") ]);
  let freq =
    make_request ~url:"https://h/v1?x=\"1\"" ~body:"{}" ~method_:"PUT" ()
  in
  show "fetch-meta" (fetch_meta freq [ ("a", "1"); ("host", "h") ]);

  (* ---- request_headers (Random seeded) ---- *)
  Random.init 42;
  let rh_req =
    make_request ~url:"https://h/v1" ~body:"{\"x\":1}"
      ~headers:[ ("content-type", "text/plain"); ("x-a", "1") ]
      ~auth:(Bearer "sek") ()
  in
  show_headers_result "rh-1" (request_headers rh_req);
  Random.init 42;
  let rh_req2 =
    make_request ~url:"https://h/v1" ~body:""
      ~headers:[ ("b3", "mine") ] ()
  in
  show_headers_result "rh-2" (request_headers rh_req2);
  show_headers_result "rh-autherr"
    (request_headers (make_request ~url:"https://h/" ~body:"" ~auth:(Bearer "") ()));

  (* ---- free / debug helpers ---- *)
  let free_case label url body =
    show label
      (bool_s (is_free_request (make_request ~url ~body ())))
  in
  free_case "free-1" "https://h/v1" "{\"model\":\"x-free\"}";
  free_case "free-2" "https://h/v1" "{\"model\":\"big-pickle\"}";
  free_case "free-3" "https://opencode.ai/inference/v1" "{}";
  free_case "free-4" "https://h/v1" "{\"model\":\"paid\"}";
  free_case "free-5" "https://h/v1" "{\"model\":\"x-free\"}";
  List.iteri
    (fun i url -> show (Printf.sprintf "dhp-%d" i) (debug_host_path url))
    [
      "https://user:pass@h.test/v1?x=1";
      "https://h.test/v1?x=1";
      "https://h.test/a@b?x=1";
      "no-scheme@h/p?q=1";
      "https://h.test/v1";
    ];
  List.iteri
    (fun i body ->
      show (Printf.sprintf "dm-%d" i)
        (debug_model (make_request ~url:"https://h/" ~body ())))
    [
      "{\"model\":\"gpt-x\",\"a\":1}";
      "{\"a\":1}";
      "{\"model\": 42}";
      "{\"model\" : \"a\\\"b\"}";
      "{\"model\":\"unterminated";
      "{\"model\":\"\"}";
    ];

  (* ---- simulation / pool enabled ---- *)
  let sim_case label value =
    (match value with
     | Some v -> Unix.putenv "OPENCODE_SIMULATE" v
     | None -> Unix.putenv "OPENCODE_SIMULATE" "");
    show label (bool_s (simulation_enabled ()))
  in
  sim_case "sim-1" (Some "1");
  sim_case "sim-true" (Some "true");
  sim_case "sim-TRUE" (Some "TRUE");
  sim_case "sim-0" (Some "0");
  sim_case "sim-empty" None;
  let pool_case label value =
    (match value with
     | Some v -> Unix.putenv "OPENCODE_SQREQUEST_HOST" v
     | None -> Unix.putenv "OPENCODE_SQREQUEST_HOST" "");
    show label (bool_s (pool_enabled ()))
  in
  pool_case "poolenv-0" (Some "0");
  pool_case "poolenv-false" (Some "false");
  pool_case "poolenv-1" (Some "1");
  pool_case "poolenv-empty" None;
  reset_all ()

(* ---- direct run_source ---- *)

type poll_step = Data of string | Eof | Again | Failed of string * string option

let run_direct label ?(timeouts = default_timeouts) ?(method_ = "POST")
    ?(on_chunk_raise = false) steps wait_status stderr_text =
  reset_collect ();
  let abort_count = ref 0 in
  let finish_count = ref 0 in
  let steps_ref = ref steps in
  let poll _wait =
    match !steps_ref with
    | [] -> `Eof
    | Data s :: rest ->
        steps_ref := rest;
        `Data s
    | Eof :: rest ->
        steps_ref := rest;
        `Eof
    | Again :: rest ->
        steps_ref := rest;
        Unix.sleepf 0.01;
        `Again
    | Failed (m, c) :: rest ->
        steps_ref := rest;
        `Failed (m, c)
  in
  let abort () = incr abort_count in
  let finish () =
    incr finish_count;
    (wait_status, stderr_text)
  in
  let req =
    make_request ~url:"https://h.test/v1" ~body:"{}" ~timeouts ~method_ ()
  in
  let outcome =
    try
      let result =
        run_source req
          ~on_info:(fun info -> infos := !infos @ [ info ])
          ~on_chunk:(fun chunk ->
            chunks := !chunks @ [ chunk ];
            if on_chunk_raise then raise Exit)
          ~poll ~abort ~finish
      in
      match result with
      | Ok info -> "ok:" ^ string_of_int info.status
      | Error e -> "error\n" ^ show_error e
    with
    | Exit -> "raised:exit"
    | Interrupted_stream -> "raised:interrupted"
  in
  show label outcome;
  show (label ^ "-chunks") (String.concat "|" !chunks);
  show (label ^ "-infos")
    (String.concat "|"
       (List.map
          (fun (i : response_info) ->
            string_of_int i.status ^ ":" ^ show_headers i.headers)
          !infos));
  show (label ^ "-counts")
    (Printf.sprintf "abort=%d finish=%d" !abort_count !finish_count)

let head200 = "HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n"

let () =
  run_direct "rs-basic" [ Data (head200 ^ "hello"); Data " world"; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-split-head"
    [ Data "HTTP/1.1 200 OK\r\ncontent-type: text/pla"; Data "in\r\n\r\nbody"; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-lf-head" [ Data "HTTP/1.1 200 OK\ncontent-type: text/plain\n\nbody"; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-429"
    [ Data "HTTP/1.1 429 Too Many\r\ncontent-type: application/json\r\nretry-after: 2\r\n\r\n{\"error\":{\"message\":\"slow down\",\"code\":\"rate_limit_exceeded\"}}"; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-interim100"
    [ Data "HTTP/1.1 100 Continue\r\n\r\n"; Data (head200 ^ "x"); Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-redirect"
    [ Data "HTTP/1.1 302 Found\r\nlocation: https://h2/\r\n\r\n"; Data (head200 ^ "y"); Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-302-noloc"
    [ Data "HTTP/1.1 302 Found\r\ncontent-type: text/plain\r\n\r\nredir-body"; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-connect"
    [ Data "HTTP/1.1 200 Connection established\r\n\r\n";
      Data "HTTP/1.1 429 Nope\r\ncontent-type: application/json\r\n\r\n{\"error\":{\"message\":\"FreeUsageLimitError\",\"code\":\"FreeLimitGoActiveError\"}}"; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-json-error"
    [ Data "HTTP/1.1 200 OK\r\ncontent-type: application/json\r\n\r\n{\"error\":{\"message\":\"gw fail\",\"code\":\"rate_limit_exceeded\"}}"; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-json-replay"
    [ Data "HTTP/1.1 200 OK\r\ncontent-type: application/vnd.x+json\r\n\r\n{\"ok\":true}"; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-json-empty"
    [ Data "HTTP/1.1 200 OK\r\ncontent-type: application/json\r\n\r\n"; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-eof-nohead" [ Eof ] (Unix.WEXITED 0) "";
  run_direct "rs-head-only-eof" [ Data "HTTP/1.1 200 OK\r\ncontent-type: text/plain\r\n\r\n"; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-failed-pre" [ Failed ("conn refused", Some "ECONNREFUSED") ]
    (Unix.WEXITED 0) "";
  run_direct "rs-failed-post"
    [ Data (head200 ^ "partial"); Failed ("reset by peer", Some "ECONNRESET") ]
    (Unix.WEXITED 0) "";
  run_direct "rs-failed-429"
    [ Data "HTTP/1.1 429 Nope\r\nretry-after: 5\r\n\r\n{\"error\":{\"message\":\"FreeUsageLimitError\",\"code\":\"FreeLimitGoActiveError\"}}";
      Failed ("read died", None) ]
    (Unix.WEXITED 0) "";
  run_direct "rs-exit6" [ Data (head200 ^ "x"); Eof ] (Unix.WEXITED 6)
    "curl: (6) Could not resolve host";
  run_direct "rs-exit28" [ Eof ] (Unix.WEXITED 28) "";
  run_direct "rs-exit60" [ Eof ] (Unix.WEXITED 60) "SSL certificate problem";
  run_direct "rs-exit47" [ Eof ] (Unix.WEXITED 47) "Maximum redirects";
  run_direct "rs-signaled" [ Data (head200 ^ "x"); Eof ] (Unix.WSIGNALED 9) "";
  run_direct "rs-stopped" [ Eof ] (Unix.WSTOPPED 19) "";
  run_direct "rs-bad-statusline" [ Data "GARBAGE\r\n\r\nbody"; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-headers-weird"
    [ Data "HTTP/1.1 200 OK\r\nNoColonLine\r\n: emptyname\r\n x-spaced :  v  \r\nX-Empty:\r\n\r\nb"; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-raise" ~on_chunk_raise:true [ Data (head200 ^ "x"); Eof ]
    (Unix.WEXITED 0) "";
  (* timeouts: Again sleeps 10ms per poll *)
  run_direct "rs-headers-timeout"
    ~timeouts:{ total_ms = None; headers_ms = Some 25; chunk_ms = None }
    [ Again; Again; Again; Again; Again; Again; Eof ] (Unix.WEXITED 0) "";
  run_direct "rs-chunk-timeout"
    ~timeouts:{ total_ms = None; headers_ms = None; chunk_ms = Some 25 }
    [ Data (head200 ^ "x"); Again; Again; Again; Again; Again; Again; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-total-timeout"
    ~timeouts:{ total_ms = Some 25; headers_ms = None; chunk_ms = None }
    [ Data (head200 ^ "x"); Again; Again; Again; Again; Again; Again; Eof ]
    (Unix.WEXITED 0) "";
  run_direct "rs-total-zero"
    ~timeouts:{ total_ms = Some 0; headers_ms = None; chunk_ms = None }
    [ Data (head200 ^ "x"); Again; Again; Eof ] (Unix.WEXITED 0) "";
  run_direct "rs-no-timeouts"
    ~timeouts:{ total_ms = None; headers_ms = None; chunk_ms = None }
    [ Again; Again; Data (head200 ^ "x"); Eof ] (Unix.WEXITED 0) "";
  (* interrupt: check returns true on 3rd invocation *)
  let check_count = ref 0 in
  set_interrupt_check
    (Some
       (fun () ->
         incr check_count;
         !check_count >= 5));
  run_direct "rs-interrupt" [ Data (head200 ^ "x"); Again; Again; Again; Eof ]
    (Unix.WEXITED 0) "";
  set_interrupt_check None;
  (* GET operation on error_of_response via transport failure status>=400 *)
  run_direct "rs-get-500" ~method_:"GET"
    [ Data "HTTP/1.1 500 Err\r\n\r\n{\"error\":{\"message\":\"boom\"}}"; Eof ]
    (Unix.WEXITED 0) ""

(* ---- spawn engine via fake curl ---- *)

let curl_req ?(curl_path = fake_curl) ?(timeouts = default_timeouts)
    ?(auth = No_auth) ?(body = "{\"model\":\"m\"}") ?(headers = [])
    ?(url = "https://h.test/v1") ?(method_ = "POST") () =
  make_request ~url ~body ~headers ~auth ~timeouts ~curl_path ~method_ ()

let spawn_case label ?(program = fake_curl) req =
  write_file spawn_log_path "";
  Random.init 42;
  reset_collect ();
  let outcome =
    try
      match
        send_stream req
          ~on_info:(fun info -> infos := !infos @ [ info ])
          ~on_chunk:(fun chunk -> chunks := !chunks @ [ chunk ])
      with
      | Ok info -> "ok:" ^ string_of_int info.status
      | Error e -> "error\n" ^ show_error e
    with Unix.Unix_error (err, fn, arg) ->
      Printf.sprintf "raised:unix:%s:%s:%s" (Unix.error_message err) fn arg
  in
  show label outcome;
  show_chunks (label ^ "-stream");
  show_spawn_log (label ^ "-log") program

let () =
  reset_all ();
  Sqrequest.mode_ref := Sqrequest.Curl_only;
  write_file resp_path (head200 ^ "data: one\n\ndata: two\n\n");
  spawn_case "spawn-basic" (curl_req ());
  write_file resp_path
    "HTTP/1.1 429 Too Many\r\ncontent-type: application/json\r\nretry-after: 2\r\n\r\n{\"error\":{\"message\":\"slow down\",\"code\":\"rate_limit_exceeded\"}}";
  spawn_case "spawn-429" (curl_req ());
  write_file resp_path (head200 ^ "split-body-here");
  Unix.putenv "PT_SPLIT_AT" "10";
  spawn_case "spawn-split" (curl_req ());
  Unix.putenv "PT_SPLIT_AT" "";
  write_file resp_path (head200 ^ "x");
  Unix.putenv "PT_EXIT" "7";
  Unix.putenv "PT_STDERR_TEXT" "curl: (7) Failed to connect";
  spawn_case "spawn-exit7" (curl_req ());
  Unix.putenv "PT_EXIT" "0";
  Unix.putenv "PT_STDERR_TEXT" "";
  write_file resp_path (head200 ^ "partial");
  Unix.putenv "PT_SIGNAL" "1";
  spawn_case "spawn-signal" (curl_req ());
  Unix.putenv "PT_SIGNAL" "";
  write_file resp_path "";
  spawn_case "spawn-empty" (curl_req ());
  (* headers timeout through real spawn *)
  write_file resp_path (head200 ^ "late");
  Unix.putenv "PT_SLEEP_BEFORE" "0.6";
  spawn_case "spawn-headers-timeout"
    (curl_req
       ~timeouts:{ total_ms = None; headers_ms = Some 150; chunk_ms = None }
       ());
  Unix.putenv "PT_SLEEP_BEFORE" "";
  (* chunk timeout: head+chunk, sleep, rest *)
  write_file resp_path (head200 ^ "first-rest");
  Unix.putenv "PT_SPLIT_AT" "55";
  Unix.putenv "PT_SLEEP_MID" "0.6";
  spawn_case "spawn-chunk-timeout"
    (curl_req
       ~timeouts:{ total_ms = None; headers_ms = None; chunk_ms = Some 150 }
       ());
  Unix.putenv "PT_SPLIT_AT" "";
  Unix.putenv "PT_SLEEP_MID" "";
  (* auth + custom headers through config *)
  write_file resp_path (head200 ^ "ok");
  spawn_case "spawn-auth"
    (curl_req ~auth:(Bearer "sekrit")
       ~headers:[ ("x-custom", "v\"1"); ("content-type", "text/plain") ] ());
  (* spawn failure: curl engine raises *)
  spawn_case "spawn-missing-curl" ~program:"/nonexistent/curl-x"
    (curl_req ~curl_path:"/nonexistent/curl-x" ());
  (* sqrequest spawn engine *)
  reset_all ();
  Sqrequest.mode_ref := Sqrequest.Sqrequest_only;
  Sqrequest.find_ref := Some fake_curl;
  Unix.putenv "OPENCODE_SQREQUEST_HOST" "0";
  write_file resp_path (head200 ^ "sq-body");
  spawn_case "spawn-sq" ~program:fake_curl (curl_req ~curl_path:"curl" ());
  (* sqrequest_only with missing binary: converted to network error *)
  reset_all ();
  Sqrequest.mode_ref := Sqrequest.Sqrequest_only;
  Sqrequest.find_ref := None;
  Unix.putenv "OPENCODE_SQREQUEST_HOST" "0";
  spawn_case "spawn-sq-missing" ~program:"sqrequest" (curl_req ~curl_path:"curl" ());
  reset_all ()

(* ---- pool ---- *)

let show_host_log label =
  show label (read_file host_log_path)

let pool_case label url =
  Random.init 42;
  reset_collect ();
  write_file host_log_path "";
  Unix.putenv "PT_HOST_LOG" host_log_path;
  let req = curl_req ~curl_path:"curl" ~url () in
  let outcome =
    try
      match
        send_stream req
          ~on_info:(fun info -> infos := !infos @ [ info ])
          ~on_chunk:(fun chunk -> chunks := !chunks @ [ chunk ])
      with
      | Ok info -> "ok:" ^ string_of_int info.status
      | Error e -> "error\n" ^ show_error e
    with Unix.Unix_error (err, fn, arg) ->
      Printf.sprintf "raised:unix:%s:%s:%s" (Unix.error_message err) fn arg
  in
  show label outcome;
  show_chunks (label ^ "-stream");
  show (label ^ "-hostlog")
    (read_file host_log_path |> String.split_on_char '\n'
     |> List.filter (fun l ->
            String.length l >= 6 && String.sub l 0 6 = "{\"id\":")
     |> String.concat "\n");
  show_debug (label ^ "-debug")

let () =
  reset_all ();
  Sqrequest.mode_ref := Sqrequest.Auto;
  Sqrequest.find_ref := Some fake_host;
  write_file resp_path (head200 ^ "spawn-fallback-body");
  pool_case "pool-basic" "https://h.test/v1";
  pool_case "pool-429" "https://h.test/status429";
  pool_case "pool-fetch-error" "https://h.test/fetch-error";
  pool_case "pool-die-pre-head" "https://h.test/die-pre-head";
  pool_case "pool-die-after-head" "https://h.test/die-after-head";
  pool_case "pool-bad-frame" "https://h.test/bad-frame";
  (* pool disabled -> spawn *)
  reset_all ();
  Sqrequest.mode_ref := Sqrequest.Auto;
  Sqrequest.find_ref := Some fake_host;
  Unix.putenv "OPENCODE_SQREQUEST_HOST" "0";
  write_file resp_path (head200 ^ "spawn-body");
  (* spawn uses sqrequest engine path = fake_host as program with
     --curl-compat; fake_host would misbehave, so use curl_only *)
  Sqrequest.mode_ref := Sqrequest.Curl_only;
  spawn_case "pool-disabled" (curl_req ~curl_path:fake_curl ());
  reset_all ()

(* direct pool operations *)
let () =
  reset_all ();
  write_file host_log_path "";
  Unix.putenv "PT_HOST_LOG" host_log_path;
  let show_pop label host entry =
    let text =
      match pool_pop host entry with
      | Some (Pool_chunk s) ->
          Printf.sprintf "chunk:len=%d:%s" (String.length s)
            (String.sub s 0 (min 20 (String.length s)))
      | Some Pool_end -> "end"
      | Some (Pool_failed (m, c)) -> "failed:" ^ m ^ ":" ^ opt_str c
      | None -> "none"
    in
    show label text
  in
  let wait_pop label host entry =
    let rec go tries =
      match pool_pop host entry with
      | Some _ as item ->
          let text =
            match item with
            | Some (Pool_chunk s) ->
                Printf.sprintf "chunk:len=%d:%s" (String.length s)
                  (String.sub s 0 (min 20 (String.length s)))
            | Some Pool_end -> "end"
            | Some (Pool_failed (m, c)) -> "failed:" ^ m ^ ":" ^ opt_str c
            | None -> "none"
          in
          show label text
      | None ->
          if tries <= 0 then show label "none"
          else begin
            Unix.sleepf 0.01;
            go (tries - 1)
          end
    in
    go 200
  in
  (match pool_acquire fake_host with
   | None -> show "pool-direct" "acquire-none"
   | Some host ->
       show "pool-direct-pid"
         (match pool_pid_for_test () with
          | Some _ -> "some"
          | None -> "none");
       let req =
         make_request ~url:"https://h.test/v1" ~body:"{\"a\":1}" ()
       in
       (match pool_submit host req [ ("authorization", "Bearer k"); ("host", "h"); ("x-a", "1") ] with
        | None -> show "pool-direct-submit" "none"
        | Some entry ->
            show "pool-direct-submit" "some";
            wait_pop "pool-direct-pop1" host entry;
            wait_pop "pool-direct-pop2" host entry;
            wait_pop "pool-direct-pop3" host entry;
            wait_pop "pool-direct-pop4" host entry;
            pool_finish_entry host entry);
       (* hold + cancel *)
       let req2 = make_request ~url:"https://h.test/hold" ~body:"{}" () in
       (match pool_submit host req2 [] with
        | None -> show "pool-hold-submit" "none"
        | Some entry ->
            wait_pop "pool-hold-pop1" host entry;
            wait_pop "pool-hold-pop2" host entry;
            pool_cancel host entry;
            Unix.sleepf 0.05;
            show_pop "pool-hold-pop-after-cancel" host entry;
            pool_finish_entry host entry);
       (* big chunks / backpressure *)
       let req3 = make_request ~url:"https://h.test/big" ~body:"{}" () in
       (match pool_submit host req3 [] with
        | None -> show "pool-big-submit" "none"
        | Some entry ->
            wait_pop "pool-big-pop1" host entry;
            wait_pop "pool-big-pop2" host entry;
            wait_pop "pool-big-pop3" host entry;
            wait_pop "pool-big-pop4" host entry;
            wait_pop "pool-big-pop5" host entry;
            pool_finish_entry host entry);
       (* fill the pool *)
       let entries = ref [] in
       for i = 1 to 9 do
         let r =
           make_request ~url:"https://h.test/hold" ~body:"{}" ()
         in
         match pool_submit host r [] with
         | Some entry ->
             entries := entry :: !entries;
             show (Printf.sprintf "pool-fill-%d" i) "some"
         | None -> show (Printf.sprintf "pool-fill-%d" i) "none"
       done;
       List.iter (fun e -> pool_cancel host e) !entries;
       Unix.sleepf 0.05;
       List.iter (fun e -> pool_finish_entry host e) !entries;
       (* kill host: pending entry fails *)
       let req4 = make_request ~url:"https://h.test/hold" ~body:"{}" () in
       (match pool_submit host req4 [] with
        | None -> show "pool-kill-submit" "none"
        | Some entry ->
            wait_pop "pool-kill-pop1" host entry;
            pool_kill_for_test ();
            wait_pop "pool-kill-pop2" host entry;
            wait_pop "pool-kill-pop3" host entry;
            show "pool-kill-pid"
              (match pool_pid_for_test () with
               | Some _ -> "some"
               | None -> "none");
            pool_finish_entry host entry);
       show_host_log "pool-direct-hostlog");
  (* path change retires old host *)
  (match pool_acquire fake_host with
   | None -> show "pool-pathchange" "acquire-none"
   | Some host ->
       let req = make_request ~url:"https://h.test/hold" ~body:"{}" () in
       (match pool_submit host req [] with
        | None -> show "pool-pathchange-submit" "none"
        | Some entry ->
            wait_pop "pool-pathchange-pop1" host entry;
            (match pool_acquire "/nonexistent/host-x" with
             | Some _ -> show "pool-pathchange-acquire" "some"
             | None -> show "pool-pathchange-acquire" "none");
            wait_pop "pool-pathchange-pop2" host entry;
            wait_pop "pool-pathchange-pop3" host entry;
            pool_finish_entry host entry));
  reset_all ()

(* ---- prepare / engine selection / simulation ---- *)

let once_case label req =
  write_file spawn_log_path "";
  Random.init 42;
  reset_collect ();
  let outcome =
    try
      match
        send_stream req
          ~on_info:(fun info -> infos := !infos @ [ info ])
          ~on_chunk:(fun chunk -> chunks := !chunks @ [ chunk ])
      with
      | Ok info -> "ok:" ^ string_of_int info.status
      | Error e -> "error\n" ^ show_error e
    with
    | Unix.Unix_error (err, fn, arg) ->
        Printf.sprintf "raised:unix:%s:%s:%s" (Unix.error_message err) fn arg
    | Interrupted_stream -> "raised:interrupted"
  in
  show label outcome;
  show_chunks (label ^ "-stream");
  show_debug (label ^ "-debug")

let () =
  reset_all ();
  Debug_log.enabled_ref := true;
  Sqrequest.mode_ref := Sqrequest.Curl_only;
  write_file resp_path (head200 ^ "ok-body");
  once_case "once-debug" (curl_req ~auth:(Bearer "sek") ());
  show "once-debug-ensure" (string_of_int !Debug_log.ensure_calls);
  Debug_log.enabled_ref := false;
  (* prepare: compression *)
  reset_all ();
  Sqrequest.mode_ref := Sqrequest.Curl_only;
  Ai_core.Request_encoding.mode := 1;
  write_file resp_path (head200 ^ "ok");
  once_case "once-compress-gzip"
    (curl_req ~body:"{\"model\":\"m\"}" () |> fun r ->
     { r with encoding = Some Ai_core.Request_encoding.Gzip });
  show_spawn_log "once-compress-gzip-log" fake_curl;
  Ai_core.Request_encoding.mode := 0;
  once_case "once-compress-fail"
    (curl_req ~body:"{\"model\":\"m\"}" () |> fun r ->
     { r with encoding = Some Ai_core.Request_encoding.Zstd });
  show_spawn_log "once-compress-fail-log" fake_curl;
  once_case "once-compress-nonjson"
    (curl_req ~body:"raw" () |> fun r ->
     { r with content_type = "text/plain"; encoding = Some Ai_core.Request_encoding.Gzip });
  show_spawn_log "once-compress-nonjson-log" fake_curl;
  (* prepare errors *)
  once_case "once-bad-timeout"
    (curl_req
       ~timeouts:{ total_ms = Some (-1); headers_ms = None; chunk_ms = None }
       ());
  once_case "once-bad-auth" (curl_req ~auth:(Bearer "") ());
  (* free model, auto, no sqrequest: refused *)
  reset_all ();
  Debug_log.enabled_ref := true;
  Sqrequest.mode_ref := Sqrequest.Auto;
  Sqrequest.find_ref := None;
  once_case "once-free-missing"
    (curl_req ~curl_path:"curl" ~body:"{\"model\":\"x-free\"}" ());
  (* free model explicit curl: goes through, warns once *)
  reset_all ();
  Sqrequest.mode_ref := Sqrequest.Curl_only;
  write_file resp_path (head200 ^ "free-ok");
  once_case "once-free-curl"
    (curl_req ~body:"{\"model\":\"x-free\"}" ());
  once_case "once-free-curl-again"
    (curl_req ~body:"{\"model\":\"x-free\"}" ());
  (* simulation *)
  reset_all ();
  Unix.putenv "OPENCODE_SIMULATE" "1";
  Unix.putenv "OPENCODE_DRIVE" "1";
  Simulated_provider.chunks := [ "data: sim1\n\n"; "data: [DONE]\n\n" ];
  once_case "sim-openai"
    (make_request ~url:"https://api.openai.com/v1/chat/completions"
       ~body:"{}" ());
  Simulated_provider.kind := 1;
  Simulated_provider.error_message := "sim exploded";
  once_case "sim-error"
    (make_request ~url:"https://api.openai.com/v1/chat/completions"
       ~body:"{}" ());
  Simulated_provider.kind := 0;
  once_case "sim-denied"
    (make_request ~url:"https://other.test/v1" ~body:"{}" ());
  once_case "sim-get-denied"
    (make_request ~url:"https://api.openai.com/v1/chat/completions"
       ~body:"{}" ~method_:"GET" ());
  Unix.putenv "OPENCODE_DRIVE" "";
  once_case "sim-nodrive"
    (make_request ~url:"https://api.openai.com/v1/chat/completions"
       ~body:"{}" ());
  Unix.putenv "OPENCODE_SIMULATE" "yes";
  Unix.putenv "OPENCODE_DRIVE" "1";
  Sqrequest.mode_ref := Sqrequest.Curl_only;
  write_file resp_path (head200 ^ "real");
  once_case "sim-off-value" (curl_req ());
  reset_all ()

(* ---- SSE / provider streams ---- *)

let sse_case label ?include_done ?events ?terminal req =
  Random.init 42;
  reset_collect ();
  let outcome =
    try
      match
        send_sse ?include_done ?events ?terminal req
          ~on_info:(fun info -> infos := !infos @ [ info ])
          ~on_payload:(fun p -> payloads := !payloads @ [ p ])
      with
      | Ok info -> "ok:" ^ string_of_int info.status
      | Error e -> "error\n" ^ show_error e
    with Interrupted_stream -> "raised:interrupted"
  in
  show label outcome;
  show (label ^ "-payloads") (String.concat "|" !payloads);
  show (label ^ "-infos")
    (String.concat "|"
       (List.map
          (fun (i : response_info) ->
            string_of_int i.status ^ ":" ^ show_headers i.headers)
          !infos))

let () =
  reset_all ();
  Sqrequest.mode_ref := Sqrequest.Curl_only;
  write_file resp_path
    (head200 ^ "data: one\n\ndata: two\n\ndata: [DONE]\n\ndata: three\n\n");
  sse_case "sse-basic" (curl_req ());
  sse_case "sse-include-done" ~include_done:true (curl_req ());
  write_file resp_path
    (head200
     ^ "data: {\"type\":\"response.completed\"}\n\ndata: after\n\n");
  sse_case "sse-terminal-default" (curl_req ());
  write_file resp_path
    (head200 ^ "event: ping\ndata: p1\n\nevent: msg\ndata: m1\n\ndata: plain\n\n");
  sse_case "sse-events" ~events:[ "msg"; "message" ] (curl_req ());
  write_file resp_path (head200 ^ "data: partial-no-blank");
  sse_case "sse-trailing" (curl_req ());
  write_file resp_path
    "HTTP/1.1 500 Err\r\ncontent-type: application/json\r\n\r\n{\"error\":{\"message\":\"boom\"}}";
  sse_case "sse-http-error" (curl_req ());
  (* collect_sse *)
  reset_collect ();
  write_file resp_path (head200 ^ "data: a\n\ndata: b\n\n");
  (match collect_sse (curl_req ()) with
   | Ok (info, ps) ->
       show "collect-sse"
         (Printf.sprintf "ok:%d:%s" info.status (String.concat "|" ps))
   | Error e -> show "collect-sse" ("error\n" ^ show_error e));
  (* stream_openai *)
  let oa_case label body =
    Random.init 42;
    reset_collect ();
    Provider_openai.log := [];
    write_file resp_path (head200 ^ body);
    let outcome =
      try
        match
          stream_openai (curl_req ())
            ~on_event:(fun e -> events := !events @ [ e ])
        with
        | Ok info -> "ok:" ^ string_of_int info.status
        | Error e -> "error\n" ^ show_error e
      with Interrupted_stream -> "raised:interrupted"
    in
    show label outcome;
    show (label ^ "-events") (String.concat "|" !events);
    show (label ^ "-parserlog") (String.concat "|" !Provider_openai.log)
  in
  oa_case "oa-done" "data: hello\n\ndata: [DONE]\n\ndata: after\n\n";
  oa_case "oa-finish" "data: hello\n\n";
  oa_case "oa-empty" "";
  oa_case "oa-error" "data: ERR:kaput\n\ndata: after\n\n";
  oa_case "oa-error-after" "data: hello\n\ndata: ERR:late\n\n";
  (* stream_anthropic *)
  let an_case label ?include_raw body =
    Random.init 42;
    reset_collect ();
    Provider_anthropic.log := [];
    write_file resp_path (head200 ^ body);
    let outcome =
      try
        match
          stream_anthropic ?include_raw (curl_req ())
            ~on_event:(fun e -> events := !events @ [ e ])
        with
        | Ok info -> "ok:" ^ string_of_int info.status
        | Error e -> "error\n" ^ show_error e
      with Interrupted_stream -> "raised:interrupted"
    in
    show label outcome;
    show (label ^ "-events") (String.concat "|" !events);
    show (label ^ "-parserlog") (String.concat "|" !Provider_anthropic.log)
  in
  an_case "an-basic"
    "event: message_start\ndata: s1\n\nevent: ping\ndata: p1\n\nevent: unknown\ndata: u1\n\ndata: plain\n\n";
  an_case "an-raw" ~include_raw:true
    "event: unknown\ndata: u1\n\ndata: plain\n\n";
  an_case "an-error" "event: error\ndata: ERR:anthropic boom\n\n";
  (* send_collect *)
  reset_collect ();
  write_file resp_path (head200 ^ "whole-body-bytes");
  (match send_collect (curl_req ()) with
   | Ok (info, body) ->
       show "send-collect" (Printf.sprintf "ok:%d:%s" info.status body)
   | Error e -> show "send-collect" ("error\n" ^ show_error e));
  write_file resp_path
    "HTTP/1.1 503 Nope\r\n\r\n{\"error\":{\"message\":\"down\"}}";
  (match send_collect (curl_req ()) with
   | Ok (info, body) ->
       show "send-collect-err" (Printf.sprintf "ok:%d:%s" info.status body)
   | Error e -> show "send-collect-err" ("error\n" ^ show_error e));
  (* interrupt through send_stream spawn *)
  reset_all ();
  Sqrequest.mode_ref := Sqrequest.Curl_only;
  write_file resp_path (head200 ^ "first-rest-of-body");
  Unix.putenv "PT_SPLIT_AT" "55";
  Unix.putenv "PT_SLEEP_MID" "0.4";
  let check_count = ref 0 in
  set_interrupt_check
    (Some
       (fun () ->
         incr check_count;
         !check_count >= 5));
  once_case "spawn-interrupt" (curl_req ());
  set_interrupt_check None;
  Unix.putenv "PT_SPLIT_AT" "";
  Unix.putenv "PT_SLEEP_MID" "";
  reset_all ()
