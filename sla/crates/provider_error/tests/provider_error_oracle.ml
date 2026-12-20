(* Oracle: real lib/provider_error.ml + lib/json.ml *)
open Provider_error
let b01 b = if b then "1" else "0"
let opt = function Some s -> s | None -> "-"
let csv l = String.concat "," l
let () =
  let re_cases = [
    ("prompt is too long", "Error: Prompt is too long for this");
    ("a+b*c?", "xaabbb");
    ("^4(?:00|13)\\s*(status code)?\\s*\\(no body\\)", "413 (no body)");
    ("\\btoo many (?:images?|pdfs?)\\b(?!\\s*(?:pages?|tokens?))", "too many images pages");
    ("\\btoo many (?:images?|pdfs?)\\b(?!\\s*(?:pages?|tokens?))", "too many images here");
    ("(?<!token_)quota[-_\\s]?exceeded", "quota exceeded");
    ("(?<!token_)quota[-_\\s]?exceeded", "token_quota exceeded");
    ("[a-cx-z]+", "9bcxy2");
    ("[^0-9]+", "123abc");
    ("x{2,3}", "axxxx");
    ("(ab|a)(b?)", "ab");
    ("\\S", "   x");
    ("\\S", "   ");
    ("end$", "the end\n");
    ("\\bword\\b", "a word here");
    ("a.c", "a\nc");
    ("(?=foo)foo", "foobar");
    ("(?!foo)bar", "bar");
    ("(?<=ab)c", "abc");
    ("(?<!ab)c", "xbc");
    ("[]a]+", "]a]b");
    ("[\\d,]+ tokens?", "1,234 tokens");
    ("colou?r", "color");
    ("a|b|c", "xc");
    ("(?:ab)+", "ababab");
  ] in
  List.iteri (fun i (p, s) ->
    Printf.printf "re%d=%s\n" i (b01 (re_test p s))) re_cases;
  let cap_cases = [
    ("^[^:\\n]+: \\[([A-Za-z0-9_.-]+)\\]", "gw: [rate_limit-1.2] rest");
    ("(a)(b(c))", "abc");
    ("x(y)z", "xyz");
    ("(a+)(b*)", "aab");
    ("nomatch(.)", "abc");
  ] in
  List.iteri (fun i (p, s) ->
    Printf.printf "cap%d=%s\n" i
      (match re_exec_captures p s with Some l -> csv l | None -> "-")) cap_cases;
  List.iteri (fun i v ->
    Printf.printf "aws%d=%s\n" i (csv (aws_error_type v)))
    [ Some "com.amazonaws#ThrottlingException:msg"; Some "Plain"; None;
      Some "a#b#c:d"; Some ":x" ];
  let code_bodies = [
    {|{"code":"c1","__type":"ns#T1:x","error_type":"et","error":{"code":"ec","type":"et2","status":"st","error_type":"eet","innererror":{"code":"ic"},"metadata":{"error_type":"met"},"details":[{"reason":"r1"},{"x":1},{"reason":"r2"}]},"response":{"error_type":"ret","error":{"code":"rec"}},"exception":{"type":"ext"}}|};
    {|[{"error":{"code":"wrapped"}}]|};
    {|[{"error":"nope"}]|};
    {|{"error":{"code":"only"}}|};
    {|not json|};
    {|{"code":123}|};
    {|"{\"code\":\"nested\"}"|};
  ] in
  List.iteri (fun i body ->
    Printf.printf "codes%d=%s\n" i
      (csv (provider_codes (Some (Json.String body))))) code_bodies;
  Printf.printf "codes-none=%s\n" (csv (provider_codes None));
  let http1 = Some { url = "u"; status = 429;
                     headers = [ ("x-amzn-errortype", "ns#HeaderCode:x") ] } in
  Printf.printf "reported1=%s\n" (opt (reported_code (Some {|{"code":"bodycode"}|}) http1));
  Printf.printf "reported2=%s\n" (opt (reported_code None http1));
  Printf.printf "reported3=%s\n" (opt (reported_code (Some "junk") None));
  let msgs = [
    "prompt is too long"; "Rate limit: too many tokens, please wait";
    "context_length_exceeded"; "413 (no body)"; "hello world";
    "request entity too large"; "too many images";
    "maximum context length is 8192 tokens";
    "input token count 999 exceeds the maximum";
    "throttling error: prompt is too long";
  ] in
  List.iteri (fun i m ->
    Printf.printf "msg%d=%s%s%s\n" i (b01 (is_context_overflow_message m))
      (b01 (is_payload_too_large m)) (b01 (is_media_limit m))) msgs;
  let bodies = [
    {|{"error":{"message":"nested msg"}}|};
    {|[{"error":{"message":"wrapped msg"}}]|};
    {|{"error":"flat err"}|};
    {|{"message":"top msg"}|};
    {|{"Message":"cap msg"}|};
    {|{"detail":"detail msg"}|};
    {|{"errors":[{"message":"first err"}]}|};
    {|{"error":{"message":"  "},"message":"fallback"}|};
    {|{}|}; {|junk|};
  ] in
  List.iteri (fun i body ->
    Printf.printf "pem%d=%s\n" i (opt (provider_error_message body))) bodies;
  let classify_cases = [
    ("too many images", Some 400, None);
    ("request entity too large", Some 413, None);
    ("prompt is too long", Some 400, None);
    ("invalid signature in thinking block", Some 400, None);
    ("content policy violation", Some 400, None);
    ("insufficient quota", Some 402, None);
    ("incorrect api key provided", Some 400, None);
    ("rate limit exceeded", Some 429, None);
    ("service unavailable, try again", Some 503, None);
    ("model_not_found", Some 404, None);
    ("something odd", Some 400, None);
    ("something odd", None, None);
    ("gw: [throttlingexception] slow", None, None);
    ("quota exceeded", Some 429, None);
    ("overloaded", None, None);
    ("context_length_exceeded", Some 429, None);
  ] in
  List.iteri (fun i (message, status, raw_body) ->
    let r = classify_provider_failure ~message ?status ?raw_body () in
    Printf.printf "cls%d=%s|%s|%s\n" i r.tag (problem_of_reason r) (opt r.code))
    classify_cases;
  let r1 = classify_provider_failure ~message:"x" ~status:429
      ~raw_body:{|{"code":"rl1"}|} ~retry_after_ms:1500 () in
  Printf.printf "cls-retry=%s|%s|%s\n" r1.tag (opt r1.code)
    (match r1.retry_after_ms with Some n -> string_of_int n | None -> "-");
  let mk tag = make_reason tag "m" in
  let retry_cases = [
    mk "ProviderConfiguration"; mk "RateLimit"; mk "Provider";
    mk "Timeout"; { (mk "Timeout") with scope = Some "poll" };
    mk "Network"; { (mk "Network") with delivery = Some "rejected" };
    { (mk "Network") with delivery = Some "accepted" };
    { (mk "Network") with delivery = Some "accepted"; operation = Some "read" };
    mk "QuotaExceeded";
    { (mk "QuotaExceeded") with body = Some "FreeLimitGoActiveError here" };
    mk "InvalidRequest";
    { (mk "RateLimit") with http = Some { url="u"; status=429;
        headers=[("x-should-retry","false")] } };
    { (mk "InvalidRequest") with http = Some { url="u"; status=400;
        headers=[("x-should-retry","true")] } };
    { (mk "RateLimit") with http = Some { url="u"; status=200;
        headers=[("x-should-retry","false")] } };
  ] in
  List.iteri (fun i r -> Printf.printf "retry%d=%s\n" i (b01 (is_retryable r)))
    retry_cases;
  let wc1 = with_context (mk "RateLimit") ~body:{|{"code":"wc1"}|} () in
  Printf.printf "wc1=%s|%s\n" wc1.tag (opt wc1.code);
  let wc2 = with_context { (mk "Network") with code = Some "keep" }
      ~body:{|{"code":"wc2"}|} () in
  Printf.printf "wc2=%s|%s\n" wc2.tag (opt wc2.code);
  let wc3 = with_context (mk "RateLimit") ~http:{ url="u"; status=429;
      headers=[("x-amzn-errortype","ns#Hc:x")] } () in
  Printf.printf "wc3=%s|%s\n" wc3.tag (opt wc3.code);
  let ce = configuration_error "prov" "bad config" in
  Printf.printf "ce=%s|%s|%s\n" ce.tag (opt ce.provider) (problem_of_reason ce);
  Printf.printf "overflow-tag=%s%s\n" (b01 (is_context_overflow (mk "ContextOverflow")))
    (b01 (is_context_overflow (mk "Provider")))
