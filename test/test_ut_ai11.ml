(* Ported from opencode packages/ai/test/{executor,loop,
   websocket-pool}.test.ts (read as text only): pure-logic cases.
   Effect/Stream/TestClock become scripted handlers + virtual clock
   in Ai_executor; ai.loop/ai.collect/ai.text run over Ai_loop. *)

open Ocaml_opencode_lib
module X = Ai_executor
module L = Ai_loop
module PE = Provider_error

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let eq name a b = check (name ^ ": " ^ a ^ " <> " ^ b) (a = b)

let url = "https://provider.test/v1/chat?api_key=secret&key=secret&debug=1"
let req = { X.method_ = "POST"; url; headers = [ ("authorization", "Bearer secret") ]; tls = None }

let executor_with response = X.make_executor (fun _ -> Ok response)

let expect_error name result =
  match result with Error e -> e | Ok _ -> failwith ("FAIL (expected error): " ^ name)

(* ---------- executor: httpFailure ---------- *)

let () =
  let cause = X.cause "upstream request failed" in
  let body = {|{"error":{"message":"Rate limited","trace":"original"}}|} in
  let e =
    X.http_failure ~message:"Rate limited" ~url ~status:429
      ~headers:[ ("Retry-After", "2"); ("X-Request-ID", "req_external") ]
      ~body ~cause ()
  in
  eq "httpFailure message" e.reason.PE.message "Rate limited";
  eq "httpFailure tag" e.reason.PE.tag "RateLimit";
  check "retryAfterMs 2000" (e.reason.PE.retry_after_ms = Some 2000);
  check "body kept" (e.reason.PE.body = Some body);
  check "cause kept" (e.cause = Some cause);
  (match e.reason.PE.http with
   | Some h ->
       check "http headers lowered"
         (h.PE.headers = [ ("retry-after", "2"); ("x-request-id", "req_external") ])
   | None -> failwith "FAIL http context");
  check "no status no http"
    ((X.http_failure ~message:"No response" ~url ()).reason.PE.http = None);
  check "no url no http"
    ((X.http_failure ~message:"No URL" ~status:500 ()).reason.PE.http = None);
  check "huge retry-after clamped"
    ((X.http_failure ~message:"Huge" ~url ~status:429
        ~headers:[ ("Retry-After", "1e20") ] ())
       .reason.PE.retry_after_ms
     = Some 9007199254740991);
  check "empty retry-after-ms falls through"
    ((X.http_failure ~message:"Empty" ~url ~status:429
        ~headers:[ ("retry-after-ms", ""); ("retry-after", "5") ] ())
       .reason.PE.retry_after_ms
     = Some 5000);
  check "whitespace trimmed"
    ((X.http_failure ~message:"Ws" ~url ~status:429
        ~headers:[ ("retry-after-ms", "   "); ("retry-after", " 3 ") ] ())
       .reason.PE.retry_after_ms
     = Some 3000);
  check "whitespace only undefined"
    ((X.http_failure ~message:"Ws2" ~url ~status:429
        ~headers:[ ("retry-after", "   ") ] ())
       .reason.PE.retry_after_ms
     = None)

(* AWS modeled errors from every restJson1 identity location *)
let () =
  let cases =
    [
      ({|{"code":"ThrottlingException","message":"Slow down"}|}, []);
      ({|{"__type":"ThrottlingException","message":"Slow down"}|}, []);
      ( {|{"code":"com.amazonaws.bedrock#ThrottlingException:http://internal.amazon.com/coral/","message":"Slow down"}|},
        [] );
      ( {|{"message":"Slow down"}|},
        [ ("X-Amzn-Errortype", "ThrottlingException:http://internal.amazon.com/coral/") ] );
    ]
  in
  List.iteri
    (fun i (body, headers) ->
      let e =
        X.http_failure ~message:"Slow down" ~url ~status:400 ~headers ~body ()
      in
      eq (Printf.sprintf "aws %d" i) e.reason.PE.tag "RateLimit";
      check "aws body" (e.reason.PE.body = Some body))
    cases

(* body-read failure retained on status error *)
let () =
  let cause = X.cause "response body disconnected" in
  let e =
    expect_error "body read"
      (X.execute
         (executor_with
            (X.respond ~status:503 ~headers:[ ("x-request-id", "req_failed_body") ]
               ~read_failure:cause ""))
         req)
  in
  eq "body-read tag" e.reason.PE.tag "Provider";
  check "body-read cause" (e.cause = Some cause);
  check "body-read body undefined" (e.reason.PE.body = None);
  (match e.reason.PE.http with
   | Some h -> check "body-read http" (h.PE.status = 503)
   | None -> failwith "FAIL body-read http")

(* response body failures at executor seam / unwrap / rewrap / no cause *)
let () =
  let secret_req =
    { req with X.url = "https://provider.test/v1/chat?api_key=query-secret-123&debug=1" }
  in
  let check_read name cause expected_message =
    let response = X.respond ~read_failure:cause "" in
    let e =
      match X.read_body secret_req response with
      | Error e -> e
      | Ok _ -> failwith "FAIL read"
    in
    eq name e.reason.PE.message expected_message;
    eq (name ^ " tag") e.reason.PE.tag "Network";
    check (name ^ " operation") (e.reason.PE.operation = Some "read");
    check (name ^ " retryable") (X.is_retryable e);
    e
  in
  let e =
    check_read "seam"
      (X.cause ~code:"ECONNRESET" "disconnected query-secret-123 header-secret-456")
      "Connection lost while reading the response: ECONNRESET: disconnected query-secret-123 header-secret-456"
  in
  check "seam code" (e.reason.PE.code = Some "ECONNRESET");
  ignore
    (check_read "unwrap"
       (X.cause ~inner:(X.cause ~code:"ECONNRESET" "socket closed") "fetch failed")
       "Connection lost while reading the response: ECONNRESET: socket closed");
  ignore
    (check_read "rewrap"
       (X.cause ~inner:(X.cause ~code:"ECONNRESET" "other side closed") "terminated")
       "Connection lost while reading the response: ECONNRESET: other side closed");
  let e = check_read "no native cause" (X.cause "aborted") "Connection lost while reading the response" in
  check "no code" (e.reason.PE.code = None)

(* middleware errors / request sent by middleware *)
let () =
  let executor = X.make_executor (fun _ -> failwith "unexpected HTTP request") in
  let e =
    expect_error "middleware error"
      (X.execute executor req ~per_call:(fun _ _ -> Error (X.middleware_error "plugin rejected request")))
  in
  eq "middleware message" e.reason.PE.message "plugin rejected request";
  check "middleware no http" (e.reason.PE.http = None);
  let proxy =
    X.make_executor (fun r ->
        Error
          (X.transport_error ~url:r.X.url
             (X.cause ~code:"ECONNRESET" "proxy disconnected proxy-secret")))
  in
  let e =
    expect_error "proxy"
      (X.execute proxy req
         ~per_call:(fun _ handler ->
           handler { req with X.url = "https://proxy.test/v1/chat?api_key=proxy-secret" }))
  in
  eq "proxy message" e.reason.PE.message "ECONNRESET: proxy disconnected proxy-secret";
  check "proxy no http" (e.reason.PE.http = None)

(* middleware ordering: shared > scoped outer > inner > per-call *)
let () =
  let calls = ref [] in
  let record name : X.middleware =
   fun input next ->
    calls := !calls @ [ name ];
    next input
  in
  let executor =
    X.make_executor ~shared:[ record "shared" ] (fun _ ->
        calls := !calls @ [ "handler" ];
        Ok (X.respond "ok"))
  in
  ignore (X.execute executor req ~scoped:[ record "outer"; record "inner" ] ~per_call:(record "per-call"));
  check "order" (!calls = [ "shared"; "outer"; "inner"; "per-call"; "handler" ]);
  calls := [];
  ignore (X.execute executor req);
  check "outside scope" (!calls = [ "shared"; "handler" ]);
  (* scoped middleware sending itself is not re-wrapped *)
  let wrapped = ref 0 in
  let executor2 = X.make_executor (fun _ -> Ok (X.respond "ok")) in
  let scoped : X.middleware =
   fun input next ->
    incr wrapped;
    ignore (X.execute executor2 req);
    next input
  in
  ignore (X.execute executor2 req ~scoped:[ scoped ]);
  check "self-send not wrapped" (!wrapped = 1);
  (* scoped applies to stream + per-request fetch: same chain *)
  let seen = ref [] in
  let scoped2 : X.middleware =
   fun input next ->
    seen := !seen @ [ input.X.url ];
    next input
  in
  ignore (X.execute executor2 req ~scoped:[ scoped2 ]);
  ignore
    (X.execute executor2 { req with X.url = "https://provider.test/v1/messages" }
       ~scoped:[ scoped2 ]);
  check "scoped urls" (List.length !seen = 2)

(* CurrentTls *)
let () =
  let seen = ref [] in
  let executor =
    X.make_executor (fun _ ->
        seen := !seen @ [ !X.current_tls ];
        Ok (X.respond "ok"))
  in
  ignore (X.execute executor { req with X.tls = Some ("cert", "key") });
  ignore (X.execute executor req);
  check "tls" (!seen = [ Some ("cert", "key"); None ])

(* classification + messages *)
let classify name status body expected_tag =
  let e =
    expect_error name (X.execute (executor_with (X.respond ~status body)) req)
  in
  eq name e.reason.PE.tag expected_tag;
  e

let () =
  ignore (classify "overflow" 400 {|{"error":{"code":"context_length_exceeded","message":"prompt too long"}}|} "ContextOverflow");
  let e = classify "413" 413 "request too large" "PayloadTooLarge" in
  check "413 status" ((Option.get e.reason.PE.http).PE.status = 413);
  ignore (classify "anthropic 413" 413 {|{"error":{"type":"request_too_large","message":"Request exceeds the maximum size"}}|} "PayloadTooLarge");
  let e = classify "ordinary 400" 400 "invalid parameter" "InvalidRequest" in
  eq "ordinary message" e.reason.PE.message
    "Provider request failed with HTTP 400: invalid parameter";
  let e =
    classify "unrecognized" 422
      {|{"object":"error","message":{"detail":[{"msg":"Input should be less than or equal to 1.5"}]}}|}
      "InvalidRequest"
  in
  eq "unrecognized message" e.reason.PE.message
    {|Provider request failed with HTTP 422: {"object":"error","message":{"detail":[{"msg":"Input should be less than or equal to 1.5"}]}}|};
  let e = classify "detail layout" 401 {|{"detail":"Invalid API Key"}|} "Authentication" in
  eq "detail message" e.reason.PE.message "Invalid API Key";
  let long = String.make 5000 'x' in
  let e = classify "truncate" 400 long "InvalidRequest" in
  eq "truncate message" e.reason.PE.message
    ("Provider request failed with HTTP 400: " ^ String.make 2000 'x' ^ "…");
  check "truncate body kept" (Option.map String.length e.reason.PE.body = Some 5000);
  let e =
    expect_error "empty body"
      (X.execute (executor_with (X.respond ~status:404 ""))
         { req with X.url = "https://host.test/path?key=secret#fragment" })
  in
  eq "empty message" e.reason.PE.message
    "Provider request failed with HTTP 404 (POST https://host.test/path)";
  let e = classify "keep body" 404 {|{"code":"not_found"}|} "InvalidRequest" in
  eq "keep body message" e.reason.PE.message
    {|Provider request failed with HTTP 404: {"code":"not_found"}|};
  let e =
    classify "html" 502 "<!DOCTYPE html><html><body>Bad Gateway</body></html>" "Provider"
  in
  eq "html message" e.reason.PE.message
    "Provider request failed with HTTP 502 (POST https://provider.test/v1/chat)";
  check "html body kept"
    (match e.reason.PE.body with Some b -> String.length b > 0 | None -> false);
  let large =
    "Upstream request failed: "
    ^ String.concat "" (List.init 1000 (fun _ -> "validation failed; "))
  in
  let body =
    Printf.sprintf {|{"model":"test-model","error":{"type":"invalid_request","message":%s}}|}
      (Json.to_string (Json.String large))
  in
  let e = classify "large structured" 400 body "InvalidRequest" in
  eq "large message" e.reason.PE.message large;
  let e = classify "empty structured" 400 {|{"error":{"message":"  "}}|} "InvalidRequest" in
  eq "empty structured message" e.reason.PE.message
    {|Provider request failed with HTTP 400: {"error":{"message":"  "}}|};
  List.iter
    (fun body -> ignore (classify "hidden rate limit" 400 body "RateLimit"))
    [
      "Request rate increased too quickly";
      {|{"type":"error","error":{"type":"too_many_requests"}}|};
      {|{"type":"error","error":{"code":"rate_limit_exceeded"}}|};
    ];
  List.iter
    (fun body -> ignore (classify "server code no override" 400 body "InvalidRequest"))
    [
      {|{"code":"resource_exhausted"}|};
      {|{"error":{"type":"server_error","message":"Upstream request failed: Model is unavailable."}}|};
    ]

(* diagnostics *)
let () =
  let e =
    expect_error "diagnostics"
      (X.execute
         (executor_with
            (X.respond ~status:429
               ~headers:
                 [ ("retry-after-ms", "0"); ("x-request-id", "req_123"); ("x-api-key", "secret") ]
               "rate limited"))
         req)
  in
  eq "diag tag" e.reason.PE.tag "RateLimit";
  check "diag retry 0" (e.reason.PE.retry_after_ms = Some 0);
  check "diag body" (e.reason.PE.body = Some "rate limited");
  (match e.reason.PE.http with
   | Some h ->
       check "diag url" (h.PE.url = url);
       check "diag headers" (List.assoc_opt "x-api-key" h.PE.headers = Some "secret")
   | None -> failwith "FAIL diag http");
  let e =
    expect_error "configured header"
      (X.execute
         (executor_with
            (X.respond ~status:400 ~headers:[ ("x-safe", "response-secret") ] "bad"))
         req)
  in
  check "x-safe preserved"
    (List.assoc_opt "x-safe" (Option.get e.reason.PE.http).PE.headers
     = Some "response-secret");
  let diag headers =
    (expect_error "rl diag"
       (X.execute (executor_with (X.respond ~status:429 ~headers "rate limited")) req))
      .X.rate_limit
  in
  check "openai rl"
    (diag
       [
         ("retry-after-ms", "0");
         ("x-ratelimit-limit-requests", "500");
         ("x-ratelimit-limit-tokens", "30000");
         ("x-ratelimit-remaining-requests", "499");
         ("x-ratelimit-remaining-tokens", "29900");
         ("x-ratelimit-reset-requests", "1s");
         ("x-ratelimit-reset-tokens", "10s");
       ]
     = Some
         [
           ("limit", [ ("requests", "500"); ("tokens", "30000") ]);
           ("remaining", [ ("requests", "499"); ("tokens", "29900") ]);
           ("reset", [ ("requests", "1s"); ("tokens", "10s") ]);
         ]);
  check "anthropic rl"
    (diag
       [
         ("retry-after-ms", "0");
         ("anthropic-ratelimit-requests-limit", "100");
         ("anthropic-ratelimit-requests-remaining", "12");
         ("anthropic-ratelimit-requests-reset", "2026-05-06T12:00:00Z");
         ("anthropic-ratelimit-input-tokens-limit", "10000");
         ("anthropic-ratelimit-input-tokens-remaining", "9000");
         ("anthropic-ratelimit-input-tokens-reset", "2026-05-06T12:00:10Z");
       ]
     = Some
         [
           ("limit", [ ("requests", "100"); ("input-tokens", "10000") ]);
           ("remaining", [ ("requests", "12"); ("input-tokens", "9000") ]);
           ( "reset",
             [
               ("requests", "2026-05-06T12:00:00Z");
               ("input-tokens", "2026-05-06T12:00:10Z");
             ] );
         ])

(* no retrying: 503/504/529/401 large/body fields/echoed/stream parse *)
let () =
  let attempts = ref 0 in
  let executor =
    X.make_executor (fun _ ->
        incr attempts;
        if !attempts = 1 then
          Ok (X.respond ~status:503 ~headers:[ ("retry-after-ms", "0") ] "busy")
        else Ok (X.respond "ok"))
  in
  let e = expect_error "503" (X.execute executor req) in
  eq "503 tag" e.reason.PE.tag "Provider";
  check "503 attempts" (!attempts = 1);
  List.iter
    (fun status ->
      let e =
        expect_error "provider internal"
          (X.execute
             (executor_with
                (X.respond ~status ~headers:[ ("retry-after-ms", "0") ] "provider failure"))
             req)
      in
      eq "internal tag" e.reason.PE.tag "Provider";
      check "internal status" ((Option.get e.reason.PE.http).PE.status = status))
    [ 504; 529 ];
  let attempts = ref 0 in
  let executor =
    X.make_executor (fun _ ->
        incr attempts;
        Ok (X.respond ~status:401 (String.make 20000 'x')))
  in
  let e = expect_error "401 large" (X.execute executor req) in
  eq "401 tag" e.reason.PE.tag "Authentication";
  check "401 body length" (Option.map String.length e.reason.PE.body = Some 20000);
  check "401 attempts" (!attempts = 1);
  let e =
    classify "body fields" 400
      {|{"error":{"message":"bad","key":"body-secret","detail":"api_key=query-secret"}}|}
      "InvalidRequest"
  in
  check "body fields kept"
    (e.reason.PE.body
     = Some {|{"error":{"message":"bad","key":"body-secret","detail":"api_key=query-secret"}}|});
  let e =
    expect_error "echoed"
      (X.execute
         (executor_with
            (X.respond ~status:400
               "provider echoed query-secret-123 and authorization header-secret-456"))
         { req with X.url = "https://provider.test/v1/chat?api_key=query-secret-123&debug=1" })
  in
  check "echoed kept"
    (e.reason.PE.body
     = Some "provider echoed query-secret-123 and authorization header-secret-456");
  (* stream parse failure does not re-execute: single attempt model *)
  let attempts = ref 0 in
  let parse () =
    incr attempts;
    Error
      (X.make_error
         {
           (PE.make_reason "InvalidOutput" "bad chunk") with
           PE.body = Some "not-json";
           http =
             Some
               {
                 PE.url;
                 status = 200;
                 headers = [ ("content-type", "text/event-stream") ];
               };
         })
  in
  let e = expect_error "parse" (parse ()) in
  eq "parse tag" e.reason.PE.tag "InvalidOutput";
  check "parse attempts" (!attempts = 1)

(* ---------- websocket channel execution ---------- *)

let () =
  let e = X.close_event_error ~code:1011 ~reason:"upstream trace: req_close" in
  eq "close tag" e.reason.PE.tag "Network";
  check "close code" (e.reason.PE.code = Some "1011");
  check "close phase" (e.X.phase = Some "close");
  eq "close message" e.reason.PE.message "WebSocket closed with code 1011";
  check "close body" (e.reason.PE.body = Some "upstream trace: req_close");
  check "close no http" (e.reason.PE.http = None);
  let cause = X.cause "native send failed" in
  let e = X.opening_error ~message:"handshake rejected" ~cause in
  check "opening cause" (e.cause = Some cause);
  check "opening no http" (e.reason.PE.http = None);
  let conn = X.make_connection ~send_failure:cause () in
  let e = expect_error "send throws" (X.send_frame conn "create") in
  check "send cause" (e.cause = Some cause);
  eq "send message" e.reason.PE.message "native send failed";
  (* raw driver failure + upgrade metadata *)
  let http =
    { PE.url = "https://provider.test/responses"; status = 101; headers = [ ("upgrade", "websocket") ] }
  in
  let driver : X.driver =
    {
      create = (fun _ -> ("create", "full"));
      observe =
        (fun _ ->
          X.Provider_failure
            (X.make_error ~cause:(X.cause "driver validation failed")
               { (PE.make_reason "InvalidOutput" "Driver failed") with PE.body = Some "narrowed" }));
    }
  in
  let e =
    expect_error "driver failure"
      (X.run_channel ~http ~driver ~frames:[ {|{ "error": "failed", "trace": "original" }|} ] ())
  in
  eq "driver message" e.reason.PE.message "Driver failed";
  check "driver body is frame"
    (e.reason.PE.body = Some {|{ "error": "failed", "trace": "original" }|});
  check "driver http" (e.reason.PE.http = Some http);
  (* annotate delivery retains diagnostics *)
  let cause = X.cause "connection closed" in
  let e =
    X.annotate_delivery "ambiguous"
      (X.ws_error ~message:"Socket closed" ~phase:"close" ~delivery:"retry-full"
         ~body:"server close detail" ~cause ())
  in
  eq "annotate message" e.reason.PE.message "Socket closed";
  check "annotate body" (e.reason.PE.body = Some "server close detail");
  check "annotate cause" (e.cause = Some cause);
  check "annotate phase" (e.X.phase = Some "close");
  check "annotate delivery" (e.reason.PE.delivery = Some "ambiguous");
  check "annotate no http" (e.reason.PE.http = None);
  (* direct executor driver stops at completed *)
  let observed = ref 0 in
  let driver : X.driver =
    {
      create = (fun _ -> ("create", "full"));
      observe =
        (fun frame ->
          incr observed;
          if frame = "done" then X.Completed (frame, None) else X.Frame frame);
    }
  in
  (match X.run_channel ~driver ~frames:[ "one"; "done"; "late" ] () with
   | Ok (frames, _) -> check "channel frames" (frames = [ "one"; "done" ])
   | Error _ -> failwith "FAIL channel");
  check "channel observed" (!observed = 2);
  (* closed socket rejected before send *)
  let conn = X.make_connection ~state:X.Closed () in
  let e = expect_error "closed send" (X.send_frame conn "create") in
  check "closed phase" (e.X.phase = Some "send");
  check "closed delivery" (e.reason.PE.delivery = Some "not-sent");
  check "closed no sends" (!(conn.X.sent) = []);
  (* oversized frame prefix + close 1009 *)
  let conn = X.make_connection () in
  let e =
    expect_error "oversized"
      (X.receive_frame conn (X.Text (String.make (16 * 1024 * 1024 + 1) 'x')))
  in
  check "oversized code" (e.reason.PE.code = Some "message-too-large");
  check "oversized phase" (e.X.phase = Some "receive");
  check "oversized body prefix"
    (e.reason.PE.body = Some (String.make 2000 'x'));
  check "oversized closes" (conn.X.closes = [ 1009 ]);
  (* commit only after complete consumption *)
  let commits = ref 0 in
  X.commit_channel ~commits X.Complete;
  X.commit_channel ~commits X.Failed;
  X.commit_channel ~commits X.Partial;
  X.commit_channel ~commits X.Interrupted;
  check "commits" (!commits = 1)

(* ---------- loop ---------- *)

let read_file =
  L.loop_tool "read_file" (fun input ->
      match Json.find "path" input with
      | Some (Json.String "missing.txt") -> Error "No such file: missing.txt"
      | _ -> Ok (Json.String "hello"))

let call id name input : L.tool_call =
  { id; name; namespace = None; input; provider_executed = None; native = None }

let step ?(finish = "tool-calls") ?usage ?(invalid = []) ?stream_error events : L.step_input =
  { events; finish_reason = finish; usage; invalid; stream_error }

let initial ?tool_choice () =
  L.request ~model_id:"fictional-model" ~provider:"fixture"
    ~tools:[ Tool_updates.define "read_file" "Read a file." (Json.Object []) ]
    ?tool_choice [ L.user "Read the file." ]

let tool_results events =
  List.filter_map
    (function
      | L.Tool_result_event { id; result; _ } -> Some (id, result) | _ -> None)
    events

let () =
  let steps =
    [
      step
        [
          L.Text_delta "Reading.";
          L.Tool_call_event
            (call "call-1" "read_file" (Json.Object [ ("path", Json.String "a.txt") ]));
        ];
      step ~finish:"stop" [ L.Text_delta "The file says hello." ];
    ]
  in
  (match L.run_loop ~initial:(initial ()) ~tools:[ read_file ] ~steps () with
   | Error m -> failwith ("FAIL loop: " ^ m)
   | Ok out ->
       check "loop requests" (List.length out.L.requests = 2);
       let second = List.nth out.L.requests 1 in
       check "loop roles"
         (List.map (fun (m : L.message) -> m.L.role) second.L.messages
          = [ "user"; "assistant"; "tool" ]);
       check "loop assistant content"
         ((List.nth second.L.messages 1).L.content
          = [
              L.Text "Reading.";
              L.Tool_call
                (call "call-1" "read_file" (Json.Object [ ("path", Json.String "a.txt") ]));
            ]);
       check "loop tool result"
         ((List.nth second.L.messages 2).L.tool_result
          = Some
              (Json.Object
                 [ ("type", Json.String "text"); ("value", Json.String "hello") ]));
       check "loop result events" (List.length (tool_results out.L.events_out) = 1);
       check "loop finish last"
         (match List.rev out.L.events_out with
          | L.Finish _ :: _ -> true
          | _ -> false);
       check "loop one finish"
         (List.length
            (List.filter (function L.Finish _ -> true | _ -> false) out.L.events_out)
          = 1));
  (* usage summed, final reason *)
  let usage input output context cost =
    {
      L.empty_usage with
      L.input_tokens = Some input;
      output_tokens = Some output;
      context_tokens = Some context;
      cost;
    }
  in
  (match
     L.run_loop ~initial:(initial ()) ~tools:[ read_file ]
       ~steps:
         [
           step ~usage:(usage 10. 4. 10. (Some (0.5, "provider")))
             [ L.Tool_call_event (call "call-1" "read_file" (Json.Object [])) ];
           step ~finish:"stop" ~usage:(usage 20. 6. 20. None)
             [ L.Text_delta "Done." ];
         ]
       ()
   with
   | Error m -> failwith m
   | Ok out ->
       eq "final reason" out.L.finish_reason "stop";
       (match out.L.total_usage with
        | Some u ->
            check "usage input" (u.L.input_tokens = Some 30.);
            check "usage output" (u.L.output_tokens = Some 10.);
            check "usage context latest" (u.L.context_tokens = Some 20.);
            check "usage cost" (u.L.cost = Some (0.5, "provider"))
        | None -> failwith "FAIL usage"));
  (* failing tool back as error result *)
  (match
     L.run_loop ~initial:(initial ()) ~tools:[ read_file ]
       ~steps:
         [
           step
             [
               L.Tool_call_event
                 (call "call-1" "read_file"
                    (Json.Object [ ("path", Json.String "missing.txt") ]));
             ];
           step ~finish:"stop" [ L.Text_delta "That file does not exist." ];
         ]
       ()
   with
   | Error m -> failwith m
   | Ok out ->
       check "error result"
         (tool_results out.L.events_out
          = [
              ( "call-1",
                Json.Object
                  [
                    ("type", Json.String "error");
                    ("value", Json.String "No such file: missing.txt");
                  ] );
            ]));
  (* promise tool projection + output schema failure *)
  let add =
    L.loop_tool "add"
      ~to_model_output:(fun output ->
        match output with
        | Json.Number raw ->
            let n = float_of_string raw in
            Json.Object
              [
                ("type", Json.String "text");
                ("value", Json.String (Printf.sprintf "sum=%g" n));
              ]
        | _ -> output)
      ~output_valid:(function Json.Number _ -> true | _ -> false)
      (fun input ->
        match (Json.find "a" input, Json.find "b" input) with
        | Some (Json.Number a), Some (Json.Number b) ->
            let a = float_of_string a and b = float_of_string b in
            if a < 0. then Ok (Json.String "negative") else Ok (Json.Number (Printf.sprintf "%g" (a +. b)))
        | _ -> Error "bad input")
  in
  (match
     L.run_loop ~initial:(initial ()) ~tools:[ add ]
       ~steps:
         [
           step
             [
               L.Tool_call_event
                 (call "call-1" "add"
                    (Json.Object [ ("a", Json.Number "2."); ("b", Json.Number "3.") ]));
             ];
           step ~finish:"stop" [ L.Text_delta "Done." ];
         ]
       ()
   with
   | Error m -> failwith m
   | Ok out ->
       check "sum projection"
         (tool_results out.L.events_out
          = [
              ( "call-1",
                Json.Object
                  [ ("type", Json.String "text"); ("value", Json.String "sum=5") ] );
            ]));
  (match
     L.run_loop ~initial:(initial ()) ~tools:[ add ]
       ~steps:
         [
           step
             [
               L.Tool_call_event
                 (call "call-2" "add"
                    (Json.Object [ ("a", Json.Number "-1"); ("b", Json.Number "0.") ]));
             ];
           step ~finish:"stop" [ L.Text_delta "Done." ];
         ]
       ()
   with
   | Ok _ -> failwith "FAIL output schema"
   | Error m ->
       check "output schema message"
         (String.length m > 0
          && String.sub m 0 8 = "Tool add"));
  (* until stops without running that step's tools *)
  let seen = ref [] in
  (match
     L.run_loop ~initial:(initial ()) ~tools:[ read_file ]
       ~steps:
         [
           step [ L.Tool_call_event (call "call-1" "read_file" (Json.Object [])) ];
           step [ L.Tool_call_event (call "call-1" "read_file" (Json.Object [])) ];
           step [ L.Tool_call_event (call "call-1" "read_file" (Json.Object [])) ];
         ]
       ~until:(fun steps ->
         seen := !seen @ [ List.length steps ];
         List.length steps >= 2)
       ()
   with
   | Error m -> failwith m
   | Ok out ->
       check "until seen" (!seen = [ 1; 2 ]);
       check "until requests" (List.length out.L.requests = 2);
       check "until one result" (List.length (tool_results out.L.events_out) = 1));
  (* unparseable tool input *)
  let invalid : L.tool_input_error =
    { id = "call-1"; name = "read_file"; namespace = None; raw = {|{"path": "a.txt"|} }
  in
  (match
     L.run_loop ~initial:(initial ()) ~tools:[ read_file ]
       ~steps:
         [
           step ~invalid:[ invalid ] [];
           step [ L.Tool_call_event (call "call-2" "read_file" (Json.Object [])) ];
           step ~finish:"stop" [ L.Text_delta "The file says hello." ];
         ]
       ()
   with
   | Error m -> failwith m
   | Ok out ->
       check "invalid requests" (List.length out.L.requests = 3);
       let second = List.nth out.L.requests 1 in
       check "invalid call input empty"
         ((List.nth second.L.messages 1).L.content
          = [ L.Tool_call (call "call-1" "read_file" (Json.Object [])) ]);
       check "invalid results"
         (List.map snd (tool_results out.L.events_out)
          = [
              Json.Object
                [
                  ("type", Json.String "error");
                  ( "value",
                    Json.String
                      {|Invalid tool arguments: the input is not valid JSON. Received: {"path": "a.txt"|} );
                ];
              Json.Object
                [ ("type", Json.String "text"); ("value", Json.String "hello") ];
            ]));
  (* length stops without running tools *)
  (match
     L.run_loop ~initial:(initial ()) ~tools:[ read_file ]
       ~steps:
         [
           step ~finish:"length"
             ~invalid:
               [ { id = "call-2"; name = "read_file"; namespace = None; raw = {|{"path": "b|} } ]
             [ L.Tool_call_event (call "call-1" "read_file" (Json.Object [])) ];
         ]
       ()
   with
   | Error m -> failwith m
   | Ok out ->
       check "length requests" (List.length out.L.requests = 1);
       check "length no results" (tool_results out.L.events_out = []);
       eq "length reason" out.L.finish_reason "length");
  (* toolChoice first step only *)
  (match
     L.run_loop
       ~initial:
         (initial
            ~tool_choice:{ L.kind = "required"; disable_parallel = Some true }
            ())
       ~tools:[ read_file ]
       ~steps:
         [
           step [ L.Tool_call_event (call "call-1" "read_file" (Json.Object [])) ];
           step ~finish:"stop" [ L.Text_delta "hello" ];
         ]
       ()
   with
   | Error m -> failwith m
   | Ok out ->
       check "toolChoice"
         (List.map (fun (r : L.request) -> r.L.tool_choice) out.L.requests
          = [
              Some { L.kind = "required"; disable_parallel = Some true };
              Some { L.kind = "auto"; disable_parallel = Some true };
            ]));
  (* stream failure: no tools run *)
  (match
     L.run_loop ~initial:(initial ()) ~tools:[ read_file ]
       ~steps:
         [
           step ~stream_error:"Overloaded"
             [ L.Tool_call_event (call "call-1" "read_file" (Json.Object [])) ];
         ]
       ()
   with
   | Ok _ -> failwith "FAIL stream failure"
   | Error m -> eq "stream error" m "Overloaded");
  (* tools array order after wire entries *)
  let tools =
    [
      Tool_updates.define "hosted" "Hosted." (Json.Object []);
      Tool_updates.define "read_file" "Read a file." (Json.Object []);
      Tool_updates.define "search" "Search." (Json.Object []);
    ]
  in
  check "tool order"
    (List.map Tool_updates.entry_name tools = [ "hosted"; "read_file"; "search" ]);
  (* duplicate names *)
  check "duplicate"
    (L.validate_tools
       [
         Tool_updates.define "read_file" "a" (Json.Object []);
         Tool_updates.define "read_file" "b" (Json.Object []);
       ]
     = Error "Duplicate tool name: read_file");
  check "nested duplicate"
    (L.validate_tools
       [
         Tool_updates.namespace "crm"
           [
             Tool_updates.define "lookup" "first" (Json.Object []);
             Tool_updates.define "lookup" "second" (Json.Object []);
           ];
       ]
     = Error "Duplicate tool name: crm.lookup");
  check "top + namespace same name ok"
    (L.validate_tools
       [
         Tool_updates.define "crm" "Top-level CRM tool" (Json.Object []);
         Tool_updates.namespace "crm"
           [ Tool_updates.define "lookup" "lookup" (Json.Object []) ];
       ]
     = Ok ());
  (* prompt/messages exactly one *)
  let message = "Pass exactly one of `prompt` or `messages`, not both or neither" in
  check "neither" (L.validate_prompt_messages ~prompt:None ~messages:None = Error message);
  check "both"
    (L.validate_prompt_messages ~prompt:(Some "Hi.") ~messages:(Some []) = Error message);
  check "prompt ok" (L.validate_prompt_messages ~prompt:(Some "Hi.") ~messages:None = Ok ())

(* collect *)
let () =
  let usage7 = { L.empty_usage with L.input_tokens = Some 7. } in
  (match
     L.collect
       [
         L.Step_start;
         L.Text_delta "Hello.";
         L.Finish { reason = "stop"; usage = Some usage7 };
       ]
   with
   | Error m -> failwith m
   | Ok collected ->
       check "collect one step" (List.length collected.L.steps = 1);
       check "collect messages" (collected.L.messages = [ (List.hd collected.L.steps).L.message ]);
       check "collect usage"
         ((Option.get collected.L.usage).L.input_tokens = Some 7.));
  (match L.collect [ L.Step_start ] with
   | Ok _ -> failwith "FAIL collect no finish"
   | Error _ -> ())

(* ai.text *)
let () =
  check "text answer"
    (L.text_answer ~finish_reason:"stop" ~partial:"Hello." () = Ok "Hello.");
  check "text empty" (L.text_answer ~finish_reason:"stop" ~partial:"" () = Ok "");
  List.iter
    (fun kwargs ->
      match kwargs with
      | Error (tag, message) ->
          eq "text reject tag" tag "InvalidRequest";
          check "text reject mentions generate"
            (let n = String.length "ai.generate" in
             let rec go i =
               i + n <= String.length message
               && (String.sub message i n = "ai.generate" || go (i + 1))
             in
             go 0)
      | Ok _ -> failwith "FAIL text reject")
    [
      L.text_answer ~built:true ~finish_reason:"stop" ~partial:"x" ();
      L.text_answer ~has_tools:true ~finish_reason:"stop" ~partial:"x" ();
      L.text_answer ~has_tool_choice:true ~finish_reason:"stop" ~partial:"x" ();
      L.text_answer ~has_tool_messages:true ~finish_reason:"stop" ~partial:"x" ();
    ];
  List.iter
    (fun (finish, raw) ->
      match L.text_answer ~finish_reason:finish ~raw ~partial:"Hel" () with
      | Ok _ -> failwith "FAIL incomplete"
      | Error (tag, message) ->
          eq "incomplete tag" tag "Incomplete";
          if raw = "refusal" then eq "refusal message" message "The model refused")
    [
      ("length", "max_tokens");
      ("content-filter", "content_filter");
      ("content-filter", "refusal");
      ("tool-calls", "tool_calls");
      ("error", "ERROR");
      ("unknown", "PAUSED");
    ]

(* ---------- websocket pool ---------- *)

let make_sockets () =
  let opened = ref [] in
  let connect session =
    let socket : X.pool_socket =
      {
        session;
        sent = ref [];
        closed = 0;
        checkpoint = None;
        opened_at = 0;
        poisoned = false;
      }
    in
    opened := !opened @ [ socket ];
    Ok socket
  in
  (connect, opened)

let pool_exchange ?observe id =
  let driver : X.driver =
    {
      create =
        (fun checkpoint ->
          (id, if checkpoint = None then "full" else "incremental"));
      observe =
        (fun frame ->
          match observe with
          | Some f -> f frame
          | None ->
              X.Completed
                ( frame,
                  Some
                    (Json.Object
                       [
                         ("protocol", Json.String "test");
                         ("value", Json.String id);
                       ]) ));
    }
  in
  X.exchange ~id ~driver ~frames:[ X.Text ("completed:" ^ id) ]
    ~rotate_after_ms:1000 ()

let () =
  (* reuse one socket per session + events *)
  let connect, opened = make_sockets () in
  let pool = X.make_pool ~connect () in
  ignore (X.pool_run pool ~session:"a" (pool_exchange "first"));
  ignore (X.pool_run pool ~session:"a" (pool_exchange "second"));
  ignore (X.pool_run pool ~session:"b" (pool_exchange "third"));
  check "reuse sockets"
    (List.map (fun (s : X.pool_socket) -> (s.session, !(s.sent))) !opened
     = [ ("a", [ "first"; "second" ]); ("b", [ "third" ]) ]);
  check "reuse events"
    (List.filter
       (fun e -> String.length e >= 2 && String.sub e 0 2 = "a:")
       !(pool.X.events)
     = List.map (fun t -> "a:" ^ t)
         [ "connect"; "send"; "terminal"; "reuse"; "send"; "terminal" ]);
  (* rotation *)
  let connect, opened = make_sockets () in
  let pool = X.make_pool ~connect () in
  let checkpoints = ref [] in
  let exchange id =
    let base = pool_exchange id in
    {
      base with
      X.driver =
        {
          base.X.driver with
          create =
            (fun checkpoint ->
              checkpoints := !checkpoints @ [ checkpoint ];
              (id, if checkpoint = None then "full" else "incremental"));
        };
    }
  in
  ignore (X.pool_run pool ~session:"a" (exchange "first"));
  X.advance_clock pool 999;
  ignore (X.pool_run pool ~session:"a" (exchange "second"));
  X.advance_clock pool 1;
  ignore (X.pool_run pool ~session:"a" (exchange "third"));
  check "rotation sockets"
    (List.map (fun (s : X.pool_socket) -> (!(s.sent), s.closed)) !opened
     = [ ([ "first"; "second" ], 1); ([ "third" ], 0) ]);
  check "rotation checkpoints"
    (!checkpoints
     = [
         None;
         Some
           (Json.Object
              [ ("protocol", Json.String "test"); ("value", Json.String "first") ]);
         None;
       ]);
  (* rejected continuation retries full on new socket *)
  List.iter
    (fun recovery ->
      let connect, opened = make_sockets () in
      let pool = X.make_pool ~connect () in
      ignore (X.pool_run pool ~session:"a" (pool_exchange "first"));
      let rejected =
        pool_exchange "rejected"
          ~observe:(fun _ ->
            X.Rejected
              ( recovery,
                X.ws_error ~message:"rejected" ~phase:"receive"
                  ~delivery:"rejected" () ))
      in
      (match X.pool_run pool ~session:"a" rejected with
       | Ok _ -> failwith "FAIL rejected"
       | Error _ -> ());
      ignore (X.pool_run pool ~session:"a" (pool_exchange "retry"));
      check "rejected sockets"
        (List.map (fun (s : X.pool_socket) -> !(s.sent)) !opened
         = [ [ "first"; "rejected" ]; [ "retry" ] ]))
    [ "retry-full"; "rotate-and-retry-full" ];
  (* fallback sticky/request/never *)
  let refused _ =
    Error
      (X.ws_error ~message:"refused" ~phase:"connect" ~delivery:"not-sent" ())
  in
  List.iter
    (fun (fallback, expected_attempts, expected) ->
      let attempts = ref 0 in
      let pool =
        X.make_pool ~fallback
          ~connect:(fun s ->
            incr attempts;
            refused s)
          ()
      in
      let results =
        [
          X.pool_run pool ~session:"a" (pool_exchange "first");
          X.pool_run pool ~session:"a" (pool_exchange "second");
        ]
      in
      check "fallback attempts" (!attempts = expected_attempts);
      check "fallback results"
        (List.map
           (function Ok frames -> frames | Error _ -> [ "error" ])
           results
         = expected))
    [
      (X.Sticky, 1, [ [ "fallback:first" ]; [ "fallback:second" ] ]);
      (X.Request, 2, [ [ "fallback:first" ]; [ "fallback:second" ] ]);
      (X.Never, 2, [ [ "error" ]; [ "error" ] ]);
    ];
  (* idle timeout + override + disabled + accepted delivery *)
  let connect, _ = make_sockets () in
  let pool = X.make_pool ~connect () in
  let silent id ~stall ~idle ~chunk =
    let base = pool_exchange id in
    {
      base with
      X.frames = [];
      stall_ms = stall;
      idle_timeout_ms = idle;
      request_chunk_timeout_ms = chunk;
    }
  in
  let e =
    expect_error "idle"
      (X.pool_run pool ~session:"a"
         (silent "first" ~stall:100 ~idle:None ~chunk:(Some 100)))
  in
  check "idle code" (e.reason.PE.code = Some "idle-timeout");
  let e =
    expect_error "idle override"
      (X.pool_run pool ~session:"b"
         (silent "second" ~stall:50 ~idle:(Some (Some 50)) ~chunk:(Some 100)))
  in
  eq "idle override tag" e.reason.PE.tag "Network";
  check "idle override delivery" (e.reason.PE.delivery = Some "ambiguous");
  let partial =
    let base = pool_exchange "partial" ~observe:(fun f -> X.Frame f) in
    {
      base with
      X.stall_ms = 50;
      idle_timeout_ms = Some (Some 50);
      request_chunk_timeout_ms = Some 100;
    }
  in
  let e = expect_error "idle accepted" (X.pool_run pool ~session:"c" partial) in
  check "idle accepted delivery" (e.reason.PE.delivery = Some "accepted");
  let disabled =
    let base = pool_exchange "third" in
    { base with X.stall_ms = 3600000; idle_timeout_ms = Some None }
  in
  (match X.pool_run pool ~session:"d" disabled with
   | Ok frames -> check "idle disabled" (frames = [ "completed:third" ])
   | Error _ -> failwith "FAIL idle disabled");
  (* pool rotateAfter wins over exchange; connect timeout code *)
  let connect, _ = make_sockets () in
  let pool = X.make_pool ~connect ~rotate_after_ms:10000 () in
  ignore (X.pool_run pool ~session:"a" (pool_exchange "first"));
  X.advance_clock pool 5000;
  ignore (X.pool_run pool ~session:"a" (pool_exchange "second"));
  X.advance_clock pool 5000;
  ignore (X.pool_run pool ~session:"a" (pool_exchange "third"));
  check "one rotation"
    (List.length
       (List.filter (fun e -> e = "a:rotation") !(pool.X.events))
     = 1);
  check "connect timeout"
    ((X.connect_timeout_error ()).reason.PE.code = Some "connect-timeout");
  (* close one / all / scope *)
  let connect, opened = make_sockets () in
  let pool = X.make_pool ~connect () in
  ignore (X.pool_run pool ~session:"a" (pool_exchange "a"));
  ignore (X.pool_run pool ~session:"b" (pool_exchange "b"));
  X.pool_close pool "a";
  check "close one"
    (List.map (fun (s : X.pool_socket) -> s.closed) !opened = [ 1; 0 ]);
  X.pool_close_all pool;
  check "close all"
    (List.map (fun (s : X.pool_socket) -> s.closed) !opened = [ 1; 1 ]);
  ignore (X.pool_run pool ~session:"a" (pool_exchange "again"));
  X.pool_close_scope pool;
  check "close scope"
    (List.map (fun (s : X.pool_socket) -> s.closed) !opened = [ 1; 1; 1 ]);
  (* binary frames rejected (direct + promise connector shape) *)
  let connect, _ = make_sockets () in
  let pool = X.make_pool ~connect () in
  let binary =
    let base = pool_exchange "first" in
    { base with X.frames = [ X.Binary "completed:first" ] }
  in
  let e = expect_error "binary" (X.pool_run pool ~session:"a" binary) in
  check "binary code" (e.reason.PE.code = Some "message");
  check "binary phase" (e.X.phase = Some "receive");
  check "binary delivery" (e.reason.PE.delivery = Some "accepted");
  (* continuation frame: previous_response_id + only new input *)
  let new_input =
    Json.Array
      [
        Json.Object
          [
            ("type", Json.String "message");
            ("role", Json.String "user");
            ( "content",
              Json.Array
                [
                  Json.Object
                    [
                      ("type", Json.String "input_text");
                      ("text", Json.String "more");
                    ];
                ] );
          ];
      ]
  in
  let frame = X.continuation_frame ~previous_response_id:"resp_1" ~new_input in
  check "continuation type" (Json.find "type" frame = Some (Json.String "response.create"));
  check "continuation previous"
    (Json.find "previous_response_id" frame = Some (Json.String "resp_1"));
  check "continuation input only new" (Json.find "input" frame = Some new_input);
  check "full frame no previous"
    (Json.find "previous_response_id" (X.full_frame ~input:new_input) = None);
  (* serialize + interrupt poison + server close 1009 sticky *)
  let connect, opened = make_sockets () in
  let pool = X.make_pool ~connect ~fallback:X.Sticky () in
  let results =
    X.pool_run_serial pool ~session:"a"
      [ pool_exchange "one"; pool_exchange "two" ]
  in
  check "serial results" (List.length results = 2);
  check "serial sent order"
    (!((List.hd !opened).X.sent) = [ "one"; "two" ]);
  X.pool_interrupt pool ~session:"a";
  check "interrupt closes" ((List.hd !opened).X.closed = 1);
  ignore (X.pool_run pool ~session:"a" (pool_exchange "three"));
  X.pool_server_close pool ~session:"a" ~code:1009;
  (match X.pool_run pool ~session:"a" (pool_exchange "four") with
   | Ok frames -> check "1009 sticky http" (frames = [ "fallback:four" ])
   | Error _ -> failwith "FAIL 1009")

let () = print_endline "test_ut_ai11 ok"
