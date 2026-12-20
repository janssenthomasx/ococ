(* Oracle for ai_executor differential: real Ai_executor + Provider_error
   + extracted Provider_transport/Tui_util surfaces. now pinned to
   1445412420.0 for direct retry_after_ms cases. *)

module PE = Provider_error
module AE = Ai_executor

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun ch ->
      let b = Char.code ch in
      if b = 92 then Buffer.add_string buf "\\\\"
      else if b = 10 then Buffer.add_string buf "\\n"
      else if b = 13 then Buffer.add_string buf "\\r"
      else if b = 9 then Buffer.add_string buf "\\t"
      else if b < 32 || b >= 127 then Buffer.add_string buf (Printf.sprintf "\\x%02x" b)
      else Buffer.add_char buf ch)
    s;
  Buffer.contents buf

let opt_str = function Some s -> "some:" ^ esc s | None -> "none"
let opt_int = function Some v -> "some:" ^ string_of_int v | None -> "none"
let bool_s b = if b then "true" else "false"

let rec show_cause (c : AE.cause) =
  esc c.AE.message
  ^ (match c.AE.code with Some cd -> "(" ^ esc cd ^ ")" | None -> "")
  ^ (match c.AE.inner with Some i -> ">" ^ show_cause i | None -> "")

let show_headers hs =
  String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) hs)

let show_http = function
  | Some (h : PE.http_context) ->
      esc h.PE.url ^ "@" ^ string_of_int h.PE.status ^ "[" ^ show_headers h.PE.headers ^ "]"
  | None -> "-"

let show_rate = function
  | Some groups ->
      String.concat ";"
        (List.map (fun (name, entries) -> name ^ ":[" ^ show_headers entries ^ "]") groups)
  | None -> "-"

let show_error (e : AE.error) =
  let r = e.AE.reason in
  "ERR tag=" ^ r.PE.tag ^ " msg=" ^ esc r.PE.message ^ " code=" ^ opt_str r.PE.code
  ^ " problem=" ^ PE.problem_of_reason r ^ " retry_after=" ^ opt_int r.PE.retry_after_ms
  ^ " body=" ^ opt_str r.PE.body ^ " http=" ^ show_http r.PE.http
  ^ " transport=" ^ opt_str r.PE.transport ^ " op=" ^ opt_str r.PE.operation
  ^ " delivery=" ^ opt_str r.PE.delivery ^ " phase=" ^ opt_str e.AE.phase
  ^ " retryable=" ^ bool_s (AE.is_retryable e) ^ " rate=" ^ show_rate e.AE.rate_limit
  ^ " cause=" ^ (match e.AE.cause with Some c -> show_cause c | None -> "-")

let case label = Printf.printf "== %s\n%!" label
let line s = Printf.printf "%s\n%!" s

let hf label ~message ?url ?status ?(headers = []) ?body ?cause () =
  case label;
  line (show_error (AE.http_failure ~message ?url ?status ~headers ?body ?cause ()))

let url = Some "https://api.example.com/v1"

let cases_a1 () =
  hf "a01" ~message:"slow down" ?url ~status:429 ~headers:[ ("retry-after-ms", "1500") ] ~body:"{\"error\":{\"code\":\"rate_limit_exceeded\",\"message\":\"slow\"}}" ();
  hf "a02" ~message:"insufficient quota" ?url ~status:429 ~headers:[ ("retry-after", "2") ] ~body:"{\"error\":{\"code\":\"insufficient_quota\"}}" ();
  hf "a03" ~message:"payment required" ?url ~status:402 ~body:"pay up" ();
  hf "a04" ~message:"Incorrect API key provided: sk-123" ?url ~status:401 ~body:"bad key" ();
  hf "a05" ~message:"Incorrect API key provided: sk-123" ?url ~status:400 ~body:"bad key" ();
  hf "a06" ~message:"request entity too large" ?url ~status:413 ~body:"big" ();
  hf "a07" ~message:"prompt is too long: 200000 tokens" ?url ~status:400 ~body:"prompt is too long" ();
  hf "a08" ~message:"rate limit: prompt is too long" ?url ~status:400 ();
  hf "a09" ~message:"too many images in request" ?url ~status:400 ();
  hf "a10" ~message:"too many images tokens in request" ?url ~status:400 ();
  hf "a11" ~message:"bad images" ?url ~status:400 ~body:"{\"error\":{\"code\":\"too_many_images\"}}" ();
  hf "a12" ~message:"too many images" ?url ~status:429 ~body:"{\"__type\":\"com.amazonaws#ThrottlingException\"}" ()

let cases_a2 () =
  hf "a13" ~message:"overloaded" ?url ~status:500 ~body:"overloaded" ();
  hf "a14" ~message:"overloaded, try again later" ?url ~status:200 ();
  hf "a15" ~message:"overloaded" ?url ~status:200 ~body:"{\"error\":{\"code\":\"model_not_found\"}}" ();
  hf "a16" ~message:"invalid signature in thinking block" ?url ~status:400 ();
  hf "a17" ~message:"blocked by content filtering policy" ?url ~status:400 ();
  hf "a18" ~message:"filtered" ?url ~status:400 ~body:"{\"error\":{\"code\":\"content_filter\"}}" ();
  hf "a19" ~message:"Gateway: [rate_limit_exceeded] slow down" ?url ~status:400 ();
  hf "a20" ~message:"gateway: [x] hi" ?url ~status:400 ();
  hf "a21" ~message:"validation failed" ?url ~status:400 ~headers:[ ("x-amzn-errortype", "com.amazonaws#ValidationException:http://x") ] ();
  hf "a22" ~message:"timeout" ?url ~status:408 ();
  hf "a23" ~message:"conflict" ?url ~status:409 ();
  hf "a24" ~message:"service unavailable" ()

let cases_a3 () =
  hf "a25" ~message:"hello" ();
  hf "a26" ~message:"bad request" ?url ~status:400 ();
  hf "a27" ~message:"image count exceeds the maximum" ?url ~status:422 ();
  hf "a28" ~message:"request body too large" ?url ~status:422 ();
  hf "a29" ~message:"payload too large" ?url ~status:429 ();
  hf "a30" ~message:"too big" ?url ~status:400 ~body:"{\"code\":\"request_too_large\"}" ();
  hf "a31" ~message:"timed out" ?url ~status:400 ~body:"{\"code\":\"user_request_timeout\"}" ();
  hf "a32" ~message:"context_length_exceeded" ?url ~status:500 ~body:"{\"error\":{\"code\":\"context_length_exceeded\"}}" ();
  hf "a33" ~message:"prompt is too long" ?url ~status:500 ();
  hf "a34" ~message:"400 (no body)" ?url ~status:400 ();
  hf "a35" ~message:"Throttling error: prompt is too long" ?url ~status:400 ();
  hf "a36" ~message:"token_quota exceeded" ?url ~status:429 ()

let cases_a4 () =
  hf "a37" ~message:"quota exceeded" ?url ~status:429 ();
  hf "a38" ~message:"rate limit exhausted" ?url ~status:429 ();
  hf "a39" ~message:"limit exhausted" ?url ~status:429 ();
  hf "a40" ~message:"slow" ?url ~status:429 ~headers:[ ("retry-after-ms", "1.5") ] ();
  hf "a41" ~message:"slow" ?url ~status:429 ~headers:[ ("retry-after-ms", "-5") ] ();
  hf "a42" ~message:"slow" ?url ~status:429 ~headers:[ ("retry-after-ms", "abc"); ("retry-after", "3") ] ();
  hf "a43" ~message:"slow" ?url ~status:429 ~headers:[ ("retry-after", "2.5") ] ();
  hf "a44" ~message:"slow" ?url ~status:429 ~headers:[ ("retry-after-ms", "1e30") ] ();
  hf "a45" ~message:"slow" ?url ~status:429 ~headers:[ ("retry-after-ms", "inf") ] ();
  hf "a46" ~message:"slow" ?url ~status:429 ~headers:[ ("retry-after-ms", "0x10") ] ();
  hf "a47" ~message:"slow" ?url ~status:429 ~headers:[ ("retry-after", "Wed, 21 Oct 2015 07:26:00 GMT") ] ();
  hf "a48" ~message:"slow" ?url ~headers:[ ("x-should-retry", "false") ] ()

let cases_a5 () =
  hf "a49" ~message:"slow" ?url ~status:429 ~headers:[ ("x-should-retry", "false") ] ();
  hf "a50" ~message:"bad request" ?url ~status:400 ~headers:[ ("x-should-retry", "true") ] ();
  hf "a51" ~message:"pay" ?url ~status:402 ~headers:[ ("x-should-retry", "true") ] ~body:"FreeLimitGoActiveError: go plan" ();
  hf "a52" ~message:"slow" ?url ~status:429
    ~headers:
      [
        ("x-ratelimit-limit-tokens", "100");
        ("x-ratelimit-remaining-tokens", "5");
        ("anthropic-ratelimit-requests-limit", "50");
        ("anthropic-ratelimit-requests-reset", "2025-01-01");
        ("X-RateLimit-Limit-Requests", "9");
        ("x-ratelimit-limit-", "7");
        ("anthropic-ratelimit--limit", "3");
      ]
    ();
  hf "a53" ~message:"wrapped" ?url ~status:400 ~body:"[{\"error\":{\"code\":\"model_not_found\"}}]" ();
  hf "a54" ~message:"details" ?url ~status:400 ~body:"{\"error\":{\"details\":[{\"reason\":\"validationexception\"}]}}" ();
  hf "a55" ~message:"resp" ?url ~status:200 ~body:"{\"response\":{\"error\":{\"code\":\"api_error\"}}}" ();
  hf "a56" ~message:"inner" ?url ~status:400 ~body:"{\"error\":{\"innererror\":{\"code\":\"content_filter\"}}}" ();
  hf "a57" ~message:"not json" ?url ~status:400 ~body:"not json" ();
  hf "a58" ~message:"numcode" ?url ~status:400 ~body:"{\"error\":{\"code\":123}}" ()

let cause_chain () =
  AE.cause ~inner:(AE.cause ~code:"E_MID" ~inner:(AE.cause ~code:"ECONNRESET" "deep") "mid") "outer"

let cases_a6 () =
  hf "a59" ~message:"boom" ?url ~status:500 ~body:"oops" ~cause:(AE.cause ~inner:(AE.cause ~inner:(AE.cause ~code:"ECONNRESET" "deep") "mid") "outer") ();
  hf "a60" ~message:"empty body" ?url ~status:400 ~body:"" ();
  hf "a61" ~message:"at most 5 images allowed" ?url ~status:400 ();
  hf "a62" ~message:"at most 5 images pixels wide" ?url ~status:400 ();
  hf "a63" ~message:"context length is only 4096 tokens" ?url ~status:400 ();
  hf "a64" ~message:"too many tokens per day, please wait" ?url ~status:400 ();
  hf "a65" ~message:"decoded body exceeds 1048576 bytes" ?url ~status:400 ();
  hf "a66" ~message:"request bodies must be at most 10 mb" ?url ~status:400 ();
  hf "a67" ~message:"invalid signature in thinking block" ?url ~status:429 ();
  hf "a68" ~message:"contains sensitive content" ?url ~status:500 ();
  hf "a69" ~message:"sensitive" ?url ~status:500 ~body:"{\"error\":{\"code\":\"sensitive_words_detected\"}}" ();
  hf "a70" ~message:"upstream connect error" ?url ~status:200 ()

let pm label method_ url status body =
  case label;
  line (esc (AE.status_error_message ~method_ ~url ~status ~body))

let repeat_str s n =
  let buf = Buffer.create (String.length s * n) in
  for _ = 1 to n do Buffer.add_string buf s done;
  Buffer.contents buf

let cases_b () =
  pm "b01" "POST" "https://api.example.com/v1" 500 "{\"error\":{\"message\":\"boom\"}}";
  pm "b02" "POST" "https://api.example.com/v1" 500 "{\"message\":\"  \"}";
  pm "b03" "POST" "https://api.example.com/v1" 500 "{\"error\":\"plain error\"}";
  pm "b04" "POST" "https://api.example.com/v1" 500 "{\"errors\":[{\"message\":\"first\"},{\"message\":\"second\"}]}";
  pm "b05" "POST" "https://user:pass@api.example.com:443/v1/chat?x=1#frag" 502 "<!DOCTYPE html><html><body>bad gateway</body></html>";
  pm "b06" "POST" "" 503 "";
  pm "b07" "GET" "notaurl?x=1" 404 "<html>err";
  pm "b08" "POST" "https://api.example.com/v1" 500 (repeat_str "a" 2001);
  pm "b09" "POST" "https://api.example.com/v1" 500 (repeat_str "a" 2000);
  pm "b10" "POST" "https://api.example.com/v1" 500 (repeat_str "\xf0\x9f\x98\x80" 1001);
  pm "b11" "POST" "https://api.example.com/v1" 500 (repeat_str "a" 1999 ^ "\xf0\x9f\x98\x80");
  pm "b12" "POST" "https://api.example.com/v1" 500 "{\"Message\":\"cap\"}";
  pm "b13" "POST" "https://api.example.com/v1" 500 "{\"detail\":\"det\"}";
  pm "b14" "POST" "https://api.example.com/v1" 500 "[{\"error\":{\"message\":\"wrapped\"}}]";
  pm "b15" "POST" "https://api.example.com/v1" 500 "{\"error\":{\"message\":\"\"}}";
  pm "b16" "POST" "HTTPS://EXAMPLE.COM/path" 502 "<html>x";
  pm "b17" "POST" "https://@host/p" 502 "<html>x";
  pm "b18" "POST" "https:///path" 502 "<html>x";
  pm "b19" "POST" "https://host" 502 "<html>x";
  pm "b20" "POST" "https://host?x=1" 502 "<html>x";
  pm "b21" "POST" "https://api.example.com/v1" 500 "  plain text body  ";
  pm "b22" "POST" "https://api.example.com/v1" 500 "{\"error\":{\"message\":\"  spaced  \"}}";
  pm "b23" "DELETE" "https://api.example.com/v1" 500 ""

let ra label headers =
  case label;
  line (opt_int (Provider_transport.retry_after_ms ~now:1445412420.0 headers))

let cases_c () =
  ra "c01" [ ("retry-after-ms", "0") ];
  ra "c02" [ ("retry-after-ms", " 42 ") ];
  ra "c03" [ ("Retry-After-Ms", "7") ];
  ra "c04" [ ("retry-after", "0") ];
  ra "c05" [ ("retry-after", "-3") ];
  ra "c06" [ ("retry-after", "1e2") ];
  ra "c07" [ ("retry-after", "Wed, 21 Oct 2015 07:26:00 GMT") ];
  ra "c08" [ ("retry-after", "Wed, 32 Oct 2015 07:28:00 GMT") ];
  ra "c09" [ ("retry-after", "Wed, 21 Oct 2015 25:28:00 GMT") ];
  ra "c10" [ ("retry-after", "Wed, 21 Foo 2015 07:28:00 GMT") ];
  ra "c11" [ ("retry-after", "Wed,  21 Oct 2015 07:28:00 GMT") ];
  ra "c12" [ ("retry-after", "Wed, 0x15 Oct 2015 07:28:00 GMT") ];
  ra "c13" [ ("retry-after", "Wed, 21 Oct 99 07:28:00 GMT") ];
  ra "c14" [ ("retry-after", "Mon, 21 Oct 2015 07:28:00 GMT") ];
  ra "c15" [ ("retry-after-ms", "nan") ];
  ra "c16" [ ("retry-after", "tomorrow") ];
  ra "c17" [ ("retry-after-ms", "0.4") ];
  ra "c18" [ ("retry-after-ms", "-0.4") ];
  ra "c19" [ ("retry-after", "Wed, 21 Oct 2015 07:28:00") ];
  ra "c20" [ ("retry-after", "21 Oct 2015 07:28:00 GMT") ];
  ra "c21" [ ("retry-after-ms", ""); ("retry-after", "5") ];
  ra "c22" []

let cases_d () =
  case "d01";
  line (show_error (AE.transport_error ~url:"https://x" (cause_chain ())));
  case "d02";
  line (show_error (AE.transport_error ~url:"https://x" (AE.cause ~code:"E_OUT" ~inner:(AE.cause "plain deep") "outer")));
  case "d03";
  line (show_error (AE.network_read_error ~url:"https://x/y" ~status:200 (Some (cause_chain ()))));
  case "d04";
  line (show_error (AE.network_read_error ~url:"https://x/y" ~status:200 None));
  case "d05";
  line (show_error (AE.network_read_error ~url:"https://x/y" ~status:200 (Some (AE.cause "socket closed"))));
  case "d06";
  line (show_error (AE.middleware_error "mw fail"));
  case "d07";
  line (show_error (AE.annotate_delivery "rejected" (AE.transport_error ~url:"https://x" (AE.cause "c1"))));
  case "d08";
  line (show_error (AE.annotate_delivery "accepted" (AE.transport_error ~url:"https://x" (AE.cause "c1"))));
  case "d09";
  line (show_error (AE.annotate_delivery "accepted" (AE.network_read_error ~url:"https://x" ~status:200 None)));
  case "d10";
  line (show_error (AE.annotate_delivery "not-sent" (AE.transport_error ~url:"https://x" (AE.cause "c1"))))

let log = ref []
let push_log s = log := !log @ [ s ]

let reset_state () =
  AE.current_tls := None;
  AE.in_scoped := false;
  log := []

let show_exec result =
  let base =
    match result with
    | Ok (resp : AE.response) ->
        "OK status=" ^ string_of_int resp.AE.status ^ " body=" ^ esc resp.AE.body
    | Error e -> show_error e
  in
  base ^ " log=[" ^ String.concat "," !log ^ "] tls="
  ^ (match !AE.current_tls with Some (k, v) -> k ^ "=" ^ v | None -> "none")
  ^ " scoped=" ^ bool_s !AE.in_scoped

let req () : AE.request =
  { AE.method_ = "POST"; url = "https://api.example.com/v1"; headers = []; tls = Some ("k", "v") }

let pass_mw tag : AE.middleware =
  fun req next ->
    push_log ("m:" ^ tag);
    next req

let handler_respond tag body : AE.handler =
  fun _req ->
    push_log ("h:" ^ tag);
    Ok (AE.respond body)

let exec_case label ?(scoped = []) ?per_call executor request =
  case label;
  reset_state ();
  line (show_exec (AE.execute ~scoped ?per_call executor request))

let cases_e1 () =
  let ex1 = AE.make_executor ~shared:[ pass_mw "m1"; pass_mw "m2" ] (handler_respond "h1" "ok") in
  exec_case "e01" ~scoped:[ pass_mw "s1" ] ~per_call:(pass_mw "p1") ex1 (req ());
  let sc : AE.middleware =
    fun _req _next ->
      push_log "m:sc";
      Ok (AE.respond ~status:201 "short")
  in
  let ex2 = AE.make_executor ~shared:[ sc ] (handler_respond "h1" "ok") in
  exec_case "e02" ex2 (req ());
  let se : AE.middleware =
    fun _req _next ->
      push_log "m:se";
      Error (AE.middleware_error "scoped stop")
  in
  let ex3 = AE.make_executor (handler_respond "h1" "ok") in
  exec_case "e03" ~scoped:[ se ] ex3 (req ());
  let mu : AE.middleware =
    fun r next ->
      push_log "m:mu";
      next { r with AE.url = "https://new.example/x" }
  in
  let echo_url : AE.handler =
    fun r ->
      push_log "h:h1";
      Ok (AE.respond r.AE.url)
  in
  let ex4 = AE.make_executor ~shared:[ mu ] echo_url in
  exec_case "e04" ex4 (req ());
  let raise_h : AE.handler =
    fun _req ->
      push_log "h:h1";
      raise (Failure "boom")
  in
  let ex5 = AE.make_executor raise_h in
  exec_case "e05" ex5 (req ());
  let mr : AE.middleware =
    fun _req _next ->
      push_log "m:mr";
      raise (Failure "mw boom")
  in
  let ex6 = AE.make_executor ~shared:[ mr ] (handler_respond "h1" "ok") in
  exec_case "e06" ex6 (req ())

let echo_tls : AE.handler =
  fun _req ->
    push_log "h:h1";
    Ok (AE.respond (match !AE.current_tls with Some (k, v) -> k ^ "=" ^ v | None -> "none"))

let cases_e2 () =
  let ex7_ref = ref (AE.make_executor echo_tls) in
  let n1 : AE.middleware =
    fun r _next ->
      push_log "m:n1";
      AE.execute ~scoped:[ pass_mw "n2" ] !ex7_ref r
  in
  let ex7 = AE.make_executor echo_tls in
  ex7_ref := ex7;
  exec_case "e07" ~scoped:[ n1 ] ex7 (req ());
  let ex8_ref = ref (AE.make_executor echo_tls) in
  let n1b : AE.middleware =
    fun r _next ->
      push_log "m:n1";
      AE.execute ~scoped:[ pass_mw "n2" ] !ex8_ref r
  in
  let ex8 = AE.make_executor ~shared:[ pass_mw "sh" ] echo_tls in
  ex8_ref := ex8;
  exec_case "e08" ~scoped:[ n1b ] ex8 (req ());
  let h9 : AE.handler =
    fun _req ->
      push_log "h:h1";
      Ok (AE.respond ~status:500 "{\"error\":{\"message\":\"srv boom\"}}")
  in
  exec_case "e09" (AE.make_executor h9) (req ());
  let h10 : AE.handler =
    fun _req ->
      push_log "h:h1";
      Ok (AE.respond ~status:429 ~headers:[ ("retry-after-ms", "2000") ] "slow down")
  in
  exec_case "e10" (AE.make_executor h10) (req ());
  let h11 : AE.handler =
    fun _req ->
      push_log "h:h1";
      Ok
        (AE.respond ~status:500
           ~read_failure:(AE.cause ~code:"ECONNRESET" "socket closed")
           "partial")
  in
  exec_case "e11" (AE.make_executor h11) (req ());
  let h12 : AE.handler =
    fun _req ->
      push_log "h:h1";
      Error (AE.transport_error ~url:"https://api.example.com/v1" (AE.cause "conn refused"))
  in
  exec_case "e12" (AE.make_executor h12) (req ())

let cases_e3 () =
  let t2 : AE.middleware =
    fun r next ->
      push_log "m:t2";
      let _ = next r in
      next r
  in
  let ex13 = AE.make_executor ~shared:[ t2 ] (handler_respond "h1" "ok") in
  exec_case "e13" ex13 (req ());
  case "e14";
  reset_state ();
  AE.in_scoped := true;
  let ex14 = AE.make_executor (handler_respond "h1" "ok") in
  line (show_exec (AE.execute ~scoped:[ pass_mw "s1" ] ex14 (req ())));
  let h15 : AE.handler =
    fun _req ->
      push_log "h:h1";
      Ok (AE.respond ~status:404 "<html>not found")
  in
  let req15 : AE.request =
    { AE.method_ = "GET"; url = "https://api.example.com/missing?x=1"; headers = []; tls = None }
  in
  exec_case "e15" (AE.make_executor h15) req15;
  let req16 : AE.request =
    { AE.method_ = "POST"; url = "https://api.example.com/v1"; headers = []; tls = None }
  in
  exec_case "e16" (AE.make_executor echo_tls) req16;
  let h17 : AE.handler =
    fun _req ->
      push_log "h:h1";
      Ok (AE.respond ~status:399 "edge")
  in
  exec_case "e17" (AE.make_executor h17) (req ());
  let h18 : AE.handler =
    fun _req ->
      push_log "h:h1";
      Ok (AE.respond ~status:400 "edge")
  in
  exec_case "e18" (AE.make_executor h18) (req ())

let cases_f1 () =
  case "f01";
  let resp = AE.respond ~chunks:[ "a"; "b" ] "ab" in
  (match AE.read_body (req ()) resp with
  | Ok (chunks, body) ->
      line ("ok=true chunks=" ^ String.concat "," chunks ^ " body=" ^ esc body)
  | Error e -> line ("ok=false " ^ show_error e));
  case "f02";
  let resp2 = AE.respond ~read_failure:(AE.cause ~code:"ECONNRESET" "reset") "ab" in
  (match AE.read_body (req ()) resp2 with
  | Ok (chunks, body) ->
      line ("ok=true chunks=" ^ String.concat "," chunks ^ " body=" ^ esc body)
  | Error e -> line ("ok=false " ^ show_error e));
  case "f03";
  let c1 = AE.make_connection ~state:AE.Connecting () in
  (match AE.send_frame c1 "f1" with
  | Ok () -> line "ok=true"
  | Error e -> line ("ok=false " ^ show_error e));
  case "f04";
  let c2 = AE.make_connection () in
  let _ = AE.send_frame c2 "f1" in
  let _ = AE.send_frame c2 "f2" in
  line ("sent=" ^ String.concat "," !(c2.AE.sent));
  case "f05";
  let c3 = AE.make_connection ~send_failure:(AE.cause "write failed") () in
  (match AE.send_frame c3 "f1" with
  | Ok () -> line "ok=true"
  | Error e -> line ("ok=false " ^ show_error e));
  case "f06";
  let c4 = AE.make_connection ~state:AE.Closed () in
  (match AE.send_frame c4 "f1" with
  | Ok () -> line "ok=true"
  | Error e -> line ("ok=false " ^ show_error e))

let cases_f2 () =
  case "f07";
  let c1 = AE.make_connection () in
  (match AE.receive_frame c1 (AE.Binary "bin") with
  | Ok t -> line ("ok=true text=" ^ esc t)
  | Error e -> line ("ok=false " ^ show_error e));
  case "f08";
  (match AE.receive_frame c1 (AE.Text "hello") with
  | Ok t -> line ("ok=true text=" ^ esc t)
  | Error e -> line ("ok=false " ^ show_error e));
  case "f09";
  let big = String.make 16777217 'a' in
  (match AE.receive_frame c1 (AE.Text big) with
  | Ok t -> line ("ok=true len=" ^ string_of_int (String.length t))
  | Error e ->
      line
        ("ok=false closes=" ^ string_of_int (List.length c1.AE.closes) ^ " bodylen="
        ^ string_of_int (String.length (Option.value e.AE.reason.PE.body ~default:""))
        ^ " " ^ show_error e));
  case "f10";
  let exact = String.make 16777216 'a' in
  (match AE.receive_frame c1 (AE.Text exact) with
  | Ok t -> line ("ok=true len=" ^ string_of_int (String.length t))
  | Error e -> line ("ok=false " ^ show_error e));
  case "f11";
  let big2 = repeat_str "\xc3\xa9" 8388609 in
  (match AE.receive_frame c1 (AE.Text big2) with
  | Ok t -> line ("ok=true len=" ^ string_of_int (String.length t))
  | Error e -> line ("ok=false " ^ show_error e));
  case "f12";
  let big3 = "\xff" ^ String.make 16777216 'a' in
  (match AE.receive_frame c1 (AE.Text big3) with
  | Ok t -> line ("ok=true len=" ^ string_of_int (String.length t))
  | Error e -> line ("ok=false " ^ show_error e));
  case "f13";
  line (show_error (AE.close_event_error ~code:1006 ~reason:"abnormal"));
  case "f14";
  line (show_error (AE.opening_error ~message:"dial failed" ~cause:(AE.cause "refused")));
  case "f15";
  line (show_error (AE.connect_timeout_error ()))

let make_driver rules : AE.driver =
  {
    AE.create =
      (fun cp -> ((match cp with Some _ -> "cont-1" | None -> "full-1"), "m"));
    observe =
      (fun frame ->
        match List.assoc_opt frame rules with Some o -> o | None -> AE.Frame frame);
  }

let show_chan = function
  | Ok (frames, cp) ->
      "OK frames=[" ^ String.concat "," frames ^ "] checkpoint="
      ^ (match cp with Some j -> Json.to_string j | None -> "-")
  | Error e -> show_error e

let chan label ?http driver frames =
  case label;
  line (show_chan (AE.run_channel ?http ~driver ~frames ()))

let cases_f3 () =
  let d1 = make_driver [ ("b", AE.Completed ("B", Some (Json.parse_exn "{\"id\":1}"))) ] in
  chan "f16" d1 [ "a"; "b"; "c" ];
  let d2 = make_driver [ ("b", AE.Rejected ("retry-full", AE.middleware_error "rejected cont")) ] in
  chan "f17" d2 [ "a"; "b"; "c" ];
  let pf_err =
    AE.http_failure ~message:"prov fail" ~url:"https://old.example/x" ~status:500
      ~body:"old body" ()
  in
  let d3 = make_driver [ ("b", AE.Provider_failure pf_err) ] in
  let http3 : PE.http_context = { PE.url = "https://new.example/y"; status = 502; headers = [] } in
  chan "f18" ~http:http3 d3 [ "a"; "b"; "c" ];
  chan "f19" d3 [ "a"; "b"; "c" ];
  chan "f20" (make_driver []) [ "a"; "b" ];
  chan "f21" (make_driver []) [];
  case "f22";
  let commits = ref 5 in
  AE.commit_channel ~commits AE.Complete;
  AE.commit_channel ~commits AE.Failed;
  AE.commit_channel ~commits AE.Partial;
  AE.commit_channel ~commits AE.Interrupted;
  AE.commit_channel ~commits AE.Complete;
  line (string_of_int !commits)

let created : AE.pool_socket list ref = ref []

let socket_index (s : AE.pool_socket) =
  let rec go i = function
    | [] -> -1
    | x :: rest -> if x == s then i else go (i + 1) rest
  in
  go 0 !created

let show_pool (pool : AE.pool) =
  let live =
    String.concat "," (List.map (fun s -> string_of_int (socket_index s)) pool.AE.sockets)
  in
  let sockets =
    String.concat ";"
      (List.mapi
         (fun i (s : AE.pool_socket) ->
           "#" ^ string_of_int i ^ " " ^ s.AE.session ^ " closed=" ^ string_of_int s.AE.closed
           ^ " poisoned=" ^ bool_s s.AE.poisoned ^ " opened=" ^ string_of_int s.AE.opened_at
           ^ " cp=" ^ (match s.AE.checkpoint with Some j -> Json.to_string j | None -> "-")
           ^ " sent=[" ^ String.concat "," !(s.AE.sent) ^ "]")
         !created)
  in
  "events=[" ^ String.concat "," !(pool.AE.events) ^ "] sticky=["
  ^ String.concat "," pool.AE.sticky_http ^ "] scope=" ^ bool_s pool.AE.scope_closed
  ^ " now=" ^ string_of_int pool.AE.now_ms ^ " live=[" ^ live ^ "] sockets=[" ^ sockets ^ "]"

let show_run = function
  | Ok frames -> "OK [" ^ String.concat "," frames ^ "]"
  | Error e -> show_error e

let make_pool_scripted ?(fallback = AE.Request) ?rotate_after_ms outcomes =
  created := [];
  let idx = ref 0 in
  let connect session =
    let o = List.nth outcomes (min !idx (List.length outcomes - 1)) in
    incr idx;
    match o with
    | Ok cp ->
        let s : AE.pool_socket =
          {
            AE.session;
            sent = ref [];
            closed = 0;
            checkpoint = cp;
            opened_at = 0;
            poisoned = false;
          }
        in
        created := !created @ [ s ];
        Ok s
    | Error e -> Error e
  in
  AE.make_pool ~fallback ?rotate_after_ms ~connect ()

let ok_outcomes = [ Ok None ]
let err_outcomes = [ Error (AE.opening_error ~message:"dial failed" ~cause:(AE.cause "refused")) ]

let done_driver () =
  make_driver [ ("done", AE.Completed ("done", Some (Json.parse_exn "{\"r\":1}"))) ]

let ex id driver frames = AE.exchange ~id ~driver ~frames ()

let cases_g1 () =
  case "g01";
  let pool = make_pool_scripted ok_outcomes in
  let r1 = AE.pool_run pool ~session:"s" (ex "x1" (done_driver ()) [ AE.Text "f1"; AE.Text "done" ]) in
  line (show_run r1);
  line (show_pool pool);
  let r2 = AE.pool_run pool ~session:"s" (ex "x2" (done_driver ()) [ AE.Text "done"; AE.Text "extra" ]) in
  line (show_run r2);
  line (show_pool pool);
  case "g02";
  let pool2 = make_pool_scripted ~rotate_after_ms:1000 ok_outcomes in
  let _ = AE.pool_run pool2 ~session:"s" (ex "x1" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  AE.advance_clock pool2 999;
  let _ = AE.pool_run pool2 ~session:"s" (ex "x2" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  AE.advance_clock pool2 1;
  let q3 = AE.pool_run pool2 ~session:"s" (ex "x3" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run q3);
  line (show_pool pool2);
  case "g03";
  let pool3 = make_pool_scripted ok_outcomes in
  let ex3 = AE.exchange ~id:"x1" ~driver:(done_driver ()) ~frames:[ AE.Text "done"; AE.Text "z" ] ~rotate_after_ms:500 () in
  let _ = AE.pool_run pool3 ~session:"s" ex3 in
  AE.advance_clock pool3 500;
  let w2 = AE.pool_run pool3 ~session:"s" ex3 in
  line (show_run w2);
  line (show_pool pool3)

let cases_g2 () =
  case "g04";
  let pool = make_pool_scripted ~fallback:AE.Never err_outcomes in
  let r1 = AE.pool_run pool ~session:"s" (ex "x1" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r1);
  line (show_pool pool);
  case "g05";
  let pool2 = make_pool_scripted ~fallback:AE.Request err_outcomes in
  let r2 = AE.pool_run pool2 ~session:"s" (ex "x1" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r2);
  line (show_pool pool2);
  case "g06";
  let pool3 = make_pool_scripted ~fallback:AE.Sticky err_outcomes in
  let r3 = AE.pool_run pool3 ~session:"s" (ex "x1" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r3);
  let r4 = AE.pool_run pool3 ~session:"s" (ex "x2" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r4);
  line (show_pool pool3);
  case "g07";
  let pool4 = make_pool_scripted ~fallback:AE.Sticky ok_outcomes in
  let _ = AE.pool_run pool4 ~session:"s" (ex "x1" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  AE.pool_server_close pool4 ~session:"s" ~code:1009;
  let r6 = AE.pool_run pool4 ~session:"s" (ex "x2" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r6);
  line (show_pool pool4);
  case "g08";
  let pool5 = make_pool_scripted ~fallback:AE.Sticky ok_outcomes in
  let _ = AE.pool_run pool5 ~session:"s" (ex "x1" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  AE.pool_server_close pool5 ~session:"s" ~code:1000;
  let r8 = AE.pool_run pool5 ~session:"s" (ex "x2" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r8);
  line (show_pool pool5)

let cases_g3 () =
  case "g09";
  let pool = make_pool_scripted ok_outcomes in
  let ex9 =
    AE.exchange ~id:"x1" ~driver:(done_driver ()) ~frames:[] ~idle_timeout_ms:(Some 500)
      ~stall_ms:500 ()
  in
  let r1 = AE.pool_run pool ~session:"s" ex9 in
  line (show_run r1);
  line (show_pool pool);
  case "g10";
  let pool2 = make_pool_scripted ok_outcomes in
  let ex10 =
    AE.exchange ~id:"x1" ~driver:(done_driver ()) ~frames:[ AE.Text "done"; AE.Text "z" ]
      ~idle_timeout_ms:(Some 500) ~stall_ms:500 ()
  in
  let r2 = AE.pool_run pool2 ~session:"s" ex10 in
  line (show_run r2);
  line (show_pool pool2);
  case "g11";
  let pool3 = make_pool_scripted ok_outcomes in
  let ex11 =
    AE.exchange ~id:"x1" ~driver:(done_driver ()) ~frames:[ AE.Text "done"; AE.Text "z" ]
      ~idle_timeout_ms:(Some 500) ~stall_ms:499 ()
  in
  let r3 = AE.pool_run pool3 ~session:"s" ex11 in
  line (show_run r3);
  line (show_pool pool3);
  case "g12";
  let pool4 = make_pool_scripted ok_outcomes in
  let ex12 =
    AE.exchange ~id:"x1" ~driver:(done_driver ()) ~frames:[ AE.Text "done"; AE.Text "z" ]
      ~idle_timeout_ms:None ~request_chunk_timeout_ms:100 ~stall_ms:99999 ()
  in
  let r4 = AE.pool_run pool4 ~session:"s" ex12 in
  line (show_run r4);
  line (show_pool pool4);
  case "g13";
  let pool5 = make_pool_scripted ok_outcomes in
  let ex13 =
    AE.exchange ~id:"x1" ~driver:(done_driver ()) ~frames:[ AE.Text "done"; AE.Text "z" ]
      ~request_chunk_timeout_ms:300 ~stall_ms:300 ()
  in
  let r5 = AE.pool_run pool5 ~session:"s" ex13 in
  line (show_run r5);
  line (show_pool pool5)

let cases_g4 () =
  case "g14";
  let pool = make_pool_scripted ok_outcomes in
  let r1 = AE.pool_run pool ~session:"s" (ex "x1" (done_driver ()) [ AE.Binary "bin" ]) in
  line (show_run r1);
  let r2 = AE.pool_run pool ~session:"s" (ex "x2" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r2);
  line (show_pool pool);
  case "g15";
  let pool2 = make_pool_scripted ok_outcomes in
  let r3 =
    AE.pool_run pool2 ~session:"s"
      (ex "x1" (done_driver ()) [ AE.Text (String.make 16777217 'a') ])
  in
  line (show_run r3);
  line (show_pool pool2);
  case "g16";
  let pool3 = make_pool_scripted ok_outcomes in
  let _ = AE.pool_run pool3 ~session:"s" (ex "x1" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  let d_rej = make_driver [ ("done", AE.Rejected ("retry-full", AE.middleware_error "rejected cont")) ] in
  let r5 = AE.pool_run pool3 ~session:"s" (ex "x2" d_rej [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r5);
  let r6 = AE.pool_run pool3 ~session:"s" (ex "x3" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r6);
  line (show_pool pool3);
  case "g17";
  let pool4 = make_pool_scripted ok_outcomes in
  let d_pf = make_driver [ ("done", AE.Provider_failure (AE.middleware_error "prov fail")) ] in
  let r7 = AE.pool_run pool4 ~session:"s" (ex "x1" d_pf [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r7);
  line (show_pool pool4)

let cases_g5 () =
  case "g18";
  let pool = make_pool_scripted ok_outcomes in
  let _ = AE.pool_run pool ~session:"s" (ex "x1" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  AE.pool_close pool "other";
  let _ = AE.pool_run pool ~session:"s" (ex "x2" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_pool pool);
  AE.pool_close pool "s";
  let r3 = AE.pool_run pool ~session:"s" (ex "x3" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r3);
  line (show_pool pool);
  case "g19";
  let pool2 = make_pool_scripted ok_outcomes in
  let _ = AE.pool_run pool2 ~session:"s1" (ex "x1" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  let _ = AE.pool_run pool2 ~session:"s2" (ex "x2" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  AE.pool_close_scope pool2;
  line (show_pool pool2);
  let q3 = AE.pool_run pool2 ~session:"s1" (ex "x3" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run q3);
  line (show_pool pool2);
  case "g20";
  let pool3 = make_pool_scripted ok_outcomes in
  let _ = AE.pool_run pool3 ~session:"s" (ex "x1" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  AE.pool_interrupt pool3 ~session:"s";
  let w2 = AE.pool_run pool3 ~session:"s" (ex "x2" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run w2);
  line (show_pool pool3);
  case "g21";
  let pool4 = make_pool_scripted ok_outcomes in
  let results =
    AE.pool_run_serial pool4 ~session:"s"
      [
        ex "x1" (done_driver ()) [ AE.Text "done"; AE.Text "z" ];
        ex "x2" (done_driver ()) [ AE.Text "f1"; AE.Text "done" ];
      ]
  in
  line (show_run (List.nth results 0));
  line (show_run (List.nth results 1));
  line (show_pool pool4)

let cases_g6 () =
  case "g22";
  let input = Json.parse_exn "{\"x\":1}" in
  line (Json.to_string (AE.continuation_frame ~previous_response_id:"r1" ~new_input:input));
  line (Json.to_string (AE.full_frame ~input));
  case "g23";
  let pool =
    make_pool_scripted ~fallback:AE.Never
      [ Error (AE.opening_error ~message:"dial failed" ~cause:(AE.cause "refused")); Ok None ]
  in
  let r1 = AE.pool_run pool ~session:"s" (ex "x1" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r1);
  let r2 = AE.pool_run pool ~session:"s" (ex "x2" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r2);
  AE.pool_close pool "s";
  let r3 = AE.pool_run pool ~session:"s" (ex "x3" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r3);
  line (show_pool pool);
  case "g24";
  let pool2 = make_pool_scripted [ Ok (Some (Json.parse_exn "{\"seed\":1}")) ] in
  let r4 = AE.pool_run pool2 ~session:"s" (ex "x1" (done_driver ()) [ AE.Text "done"; AE.Text "z" ]) in
  line (show_run r4);
  line (show_pool pool2);
  case "g25";
  let pool3 = make_pool_scripted ok_outcomes in
  let r5 = AE.pool_run pool3 ~session:"s" (ex "x1" (make_driver []) [ AE.Text "a"; AE.Text "b" ]) in
  line (show_run r5);
  line (show_pool pool3)

let () =
  cases_a1 ();
  cases_a2 ();
  cases_a3 ();
  cases_a4 ();
  cases_a5 ();
  cases_a6 ();
  cases_b ();
  cases_c ();
  cases_d ();
  cases_e1 ();
  cases_e2 ();
  cases_e3 ();
  cases_f1 ();
  cases_f2 ();
  cases_f3 ();
  cases_g1 ();
  cases_g2 ();
  cases_g3 ();
  cases_g4 ();
  cases_g5 ();
  cases_g6 ()
