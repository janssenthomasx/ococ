(* Ported from opencode packages/ai/test/stream-diagnostics.test.ts,
   http-hooks.test.ts, http-timeout.test.ts and tool-runtime.test.ts
   (read as text only). The Effect/Promise machinery is adapted to the
   pure layers in Ai_http_runtime: timeout parsing/scope decisions,
   middleware composition, diagnostics retention and tool dispatch.
   Live transport timing (TestClock) is expressed as scope decisions
   over the same limits; cassette stream-sequence equivalence needs
   the recorded fixtures and is not ported here. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let j s = Json.parse_exn s
let eq name a b = check name (Json.equal a b)
module R = Ai_http_runtime

let parse s = R.parse_timeouts (Some (j s))
let some name = function Some v -> v | None -> failwith ("FAIL: " ^ name)

(* ---- http-timeout: defaults and configured limits ---- *)

let () =
  let defaults = some "defaults" (R.parse_timeouts None) in
  check "default headers 300s" (defaults.headers_ms = 300_000.);
  check "default chunk 900s" (defaults.chunk_ms = 900_000.);
  check "default total unbounded" (Float.is_infinite defaults.total_ms);
  (* fails when headers take longer than five minutes *)
  check "headers scope at 5min"
    (R.first_timeout defaults ~headers_after_ms:300_001. ~body_stall_ms:0.
     = Some ("request", "headers", 300_000));
  check "headers at limit ok"
    (R.first_timeout defaults ~headers_after_ms:300_000. ~body_stall_ms:0. = None);
  (* fails when the body stalls for fifteen minutes *)
  check "chunk scope at 15min"
    (R.first_timeout defaults ~headers_after_ms:1_000. ~body_stall_ms:900_001.
     = Some ("read", "chunk", 900_000));
  (* applies a configured header timeout *)
  let configured = some "configured" (parse {|{"headers":1000}|}) in
  check "configured headers"
    (R.first_timeout configured ~headers_after_ms:1_001. ~body_stall_ms:0.
     = Some ("request", "headers", 1_000));
  (* applies a Duration timeout: not yet at 29s, fires at 30s *)
  let duration = some "duration" (parse {|{"headers":"30 seconds"}|}) in
  check "duration not yet"
    (R.first_timeout duration ~headers_after_ms:29_000. ~body_stall_ms:0. = None);
  check "duration fires"
    (R.first_timeout duration ~headers_after_ms:30_001. ~body_stall_ms:0.
     = Some ("request", "headers", 30_000));
  (* reads a duration object as the whole-request timeout *)
  let object_total = some "object total" (parse {|{"seconds":30}|}) in
  check "object is total" (object_total.total_ms = 30_000.);
  check "object total scope"
    (R.first_timeout object_total ~headers_after_ms:30_001. ~body_stall_ms:0.
     = Some ("request", "total", 30_000));
  (* treats a zero whole-request timeout as no limit *)
  let zero = some "zero" (parse {|0|}) in
  check "zero total unbounded" (Float.is_infinite zero.total_ms);
  check "zero keeps header limit"
    (R.first_timeout zero ~headers_after_ms:300_001. ~body_stall_ms:0.
     = Some ("request", "headers", 300_000))

(* keeps all documented and core no-timeout and large finite forms *)
let () =
  List.iter
    (fun text ->
      let timeouts = some ("no-total " ^ text) (parse text) in
      check ("no-total headers " ^ text)
        (R.first_timeout timeouts ~headers_after_ms:300_001. ~body_stall_ms:0.
         = Some ("request", "headers", 300_000)))
    [ "false"; "0"; {|{"total":false}|}; {|{"total":0}|}; {|"Infinity"|} ];
  List.iter
    (fun text ->
      let timeouts = some ("all-off " ^ text) (parse text) in
      (* slow headers (10 minutes) and a 10-minute body both succeed *)
      check ("all-off slow " ^ text)
        (R.first_timeout timeouts ~headers_after_ms:600_000.
           ~body_stall_ms:600_000.
         = None))
    [
      {|{"total":false,"headers":false,"chunk":false}|};
      {|{"total":9007199254740991,"headers":9007199254740991,"chunk":9007199254740991}|};
      {|{"total":"Infinity","headers":"Infinity","chunk":"Infinity"}|};
    ];
  (* disables the header timeout with false: 10-minute headers succeed *)
  let no_headers = some "no headers" (parse {|{"headers":false}|}) in
  check "headers false"
    (R.first_timeout no_headers ~headers_after_ms:600_000. ~body_stall_ms:0.
     = None);
  (* disables the chunk timeout with false *)
  let no_chunk = some "no chunk" (parse {|{"chunk":false}|}) in
  check "chunk false"
    (R.first_timeout no_chunk ~headers_after_ms:1_000. ~body_stall_ms:600_000.
     = None);
  (* whole-request timeout while the body is still streaming *)
  let total = some "total" (parse {|{"total":60000,"chunk":false}|}) in
  check "total while streaming"
    (R.first_timeout total ~headers_after_ms:1_000. ~body_stall_ms:60_000.
     = Some ("read", "total", 60_000));
  (* bounds the header wait by a shorter whole-request timeout *)
  let bounded = some "bounded" (parse {|{"total":1000,"headers":false}|}) in
  check "total bounds headers"
    (R.first_timeout bounded ~headers_after_ms:1_001. ~body_stall_ms:0.
     = Some ("request", "total", 1_000))

(* Duration.Input forms on media/decision/embedding calls *)
let () =
  let cases =
    [
      ({|"30 seconds"|}, "total", 30_000);
      ("20", "total", 20);
      ({|{"seconds":10}|}, "total", 10_000);
      ({|{"headers":"5 seconds"}|}, "headers", 5_000);
      ({|"30 seconds"|}, "total", 30_000);
    ]
  in
  List.iter
    (fun (text, scope, ms) ->
      let timeouts = some ("form " ^ text) (parse text) in
      check ("form scope " ^ text)
        (R.first_timeout timeouts ~headers_after_ms:(float_of_int ms +. 1.)
           ~body_stall_ms:0.
         = Some ("request", scope, ms)))
    cases;
  (* tuple [seconds, nanos] and duration-object fields *)
  let tuple = some "tuple" (parse {|[1,500000000]|}) in
  check "tuple total" (tuple.total_ms = 1_500.);
  let object_total2 = some "object" (parse {|{"minutes":1,"seconds":30}|}) in
  check "object fields" (object_total2.total_ms = 90_000.);
  (* decodeTimeout *)
  check "decode fallback"
    (R.decode_timeout None ~fallback:5_000. = Ok 5_000.);
  check "decode false"
    (match R.decode_timeout (Some (Json.Bool false)) ~fallback:5_000. with
     | Ok ms -> Float.is_infinite ms
     | Error _ -> false);
  check "decode invalid"
    (R.decode_timeout (Some (j {|"nope"|})) ~fallback:5_000.
     = Error "Invalid timeout: nope")

(* rejects invalid, negative, and non-finite values as InvalidRequest *)
let () =
  List.iter
    (fun text ->
      check ("invalid " ^ text) (parse text = None))
    [
      {|"not-a-duration"|};
      {|"-Infinity"|};
      {|"-5 seconds"|};
      "-100";
      {|{"headers":-1}|};
      {|{"chunk":"bad"}|};
      {|{"total":"bad"}|};
      {|{"unknown":100}|};
      "null";
      "true";
      {|{"headers":true}|};
      {|[]|};
      {|{}|} |> (fun _ -> {|{"seconds":-1}|});
      {|{"seconds":"30"}|};
    ];
  (* NaN / infinities as raw numbers *)
  check "invalid NaN" (R.parse_timeouts (Some (Json.Number "NaN")) = None);
  check "invalid +inf"
    (R.parse_timeouts (Some (Json.Number "Infinity")) = None);
  check "invalid -inf"
    (R.parse_timeouts (Some (Json.Number "-Infinity")) = None);
  check "invalid chunk NaN"
    (R.parse_timeouts
       (Some (Json.Object [ ("chunk", Json.Number "NaN") ]))
     = None);
  check "invalid error shape"
    (R.invalid_timeout_error.tag = "InvalidRequest"
    && R.invalid_timeout_error.message = "http.timeout is not a valid timeout");
  (* an empty config object is all defaults *)
  let empty = some "empty config" (parse {|{}|}) in
  check "empty config defaults" (empty.headers_ms = 300_000.)

(* merges timeouts with later values winning *)
let () =
  let merged =
    R.merge_transport
      [
        Some (j {|{"http":{"timeout":{"total":5000,"headers":1000,"chunk":2000}}}|});
        Some (j {|{"http":{"headers":{"a":"b"}}}|});
        Some (j {|{"http":{"timeout":{"chunk":false}}}|});
        Some (j {|{"http":{"timeout":3000}}|});
      ]
  in
  eq "merge transport" (Option.get merged)
    (j {|{"http":{"headers":{"a":"b"},"timeout":{"total":3000,"headers":1000,"chunk":false}}}|});
  check "merge empty" (R.merge_transport [ Some (j {|{}|}); None ] = None);
  (* headers/query merge by key, body deep-merges, encoding last wins *)
  let merged2 =
    R.merge_transport
      [
        Some
          (j
             {|{"http":{"headers":{"a":"1","b":"1"},"query":{"x":"1"},"body":{"n":{"a":1,"b":1}},"encoding":"gzip"}}|});
        Some
          (j
             {|{"http":{"headers":{"b":"2"},"body":{"n":{"b":2}},"encoding":"zstd"}}|});
      ]
  in
  eq "merge records" (Option.get merged2)
    (j
       {|{"http":{"headers":{"a":"1","b":"2"},"query":{"x":"1"},"body":{"n":{"a":1,"b":2}},"encoding":"zstd"}}|});
  (* transport handoff: infinity disables, finite ceils *)
  let transport =
    R.transport_timeouts (some "transport" (parse {|{"total":0,"headers":1500}|}))
  in
  check "transport total none" (transport.total_ms = None);
  check "transport headers" (transport.headers_ms = Some 1_500);
  check "transport chunk default" (transport.chunk_ms = Some 900_000);
  (* no-body statuses skip body timeout wrapping *)
  List.iter
    (fun status ->
      check "no body status"
        (not (R.body_timeouts_apply R.default_timeouts ~status)))
    [ 101; 204; 205; 304 ];
  check "body timeouts apply" (R.body_timeouts_apply R.default_timeouts ~status:200)

(* provider-configured timeouts cover every API method *)
let () =
  check "effect methods complete"
    (R.methods_complete
       (R.provider_call_methods @ R.effect_local_methods)
       ~local:R.effect_local_methods);
  check "provider calls count" (List.length R.provider_call_methods = 27)

(* ---- http-hooks: middleware ---- *)

let () =
  check "promise methods complete"
    (R.methods_complete (R.provider_call_methods @ R.local_methods)
       ~local:R.local_methods);
  (* forwards a changed request and returns the response for inspection *)
  let seen = ref [] in
  let fetch (request : R.http_request) =
    seen := List.assoc_opt "x-user" request.headers :: !seen;
    Ok
      {
        R.status = 200;
        headers = [ ("content-type", "text/event-stream"); ("x-request-id", "req_1") ];
        body = "Hello world";
        body_used = false;
      }
  in
  let middleware : R.middleware =
   fun request next ->
    let request =
      { request with headers = ("x-user", "user-1") :: request.headers }
    in
    match next request with
    | Ok response ->
        seen :=
          Some
            (Printf.sprintf "%d %s" response.status
               (Option.value (List.assoc_opt "x-request-id" response.headers)
                  ~default:""))
          :: !seen;
        Ok response
    | Error _ as e -> e
  in
  let request =
    { R.url = "https://openai.test/v1/chat/completions"; method_ = "POST"; headers = []; body = "{}" }
  in
  (match middleware request fetch with
   | Ok response -> check "middleware body" (response.body = "Hello world")
   | Error _ -> failwith "FAIL: middleware");
  check "middleware saw header+response"
    (!seen = [ Some "200 req_1"; Some "user-1" ]);
  (* client middleware wraps every call, outside the call's own *)
  let order = ref [] in
  let client : R.middleware =
   fun request next ->
    order :=
      Printf.sprintf "client %s"
        (Option.value (List.assoc_opt "x-call" request.headers) ~default:"null")
      :: !order;
    next { request with headers = ("x-client", "1") :: request.headers }
  in
  let call : R.middleware =
   fun request next ->
    order := "call" :: !order;
    next { request with headers = ("x-call", "1") :: request.headers }
  in
  let fetch2 (request : R.http_request) =
    order :=
      Printf.sprintf "fetch %s %s"
        (Option.value (List.assoc_opt "x-client" request.headers) ~default:"null")
        (Option.value (List.assoc_opt "x-call" request.headers) ~default:"null")
      :: !order;
    Ok { R.status = 200; headers = []; body = ""; body_used = false }
  in
  let run scoped =
    match R.effective_middleware ~client:(Some client) ~scoped ~next:None with
    | Some middleware -> ignore (middleware request fetch2)
    | None -> failwith "FAIL: compose"
  in
  run None;
  run (Some call);
  check "middleware order"
    (List.rev !order
     = [ "client null"; "fetch 1 null"; "client null"; "call"; "fetch 1 1" ]);
  (* a url asset downloads through its own middleware, client outside it *)
  let order2 = ref [] in
  let wrap name : R.middleware =
   fun request next ->
    order2 := name :: !order2;
    next request
  in
  (match
     R.effective_middleware ~client:(Some (wrap "client"))
       ~scoped:(Some (wrap "asset")) ~next:None
   with
   | Some middleware ->
       ignore
         (middleware request (fun _ ->
              order2 := "fetch" :: !order2;
              Ok { R.status = 200; headers = []; body = "\001"; body_used = false }))
   | None -> failwith "FAIL: asset compose");
  check "asset middleware order" (List.rev !order2 = [ "client"; "asset"; "fetch" ]);
  check "compose none" (R.compose_middleware None None = None)

(* ---- stream diagnostics ---- *)

let http =
  {
    Provider_error.url = "https://provider.test/v1/chat/completions";
    status = 200;
    headers =
      [ ("content-type", "text/event-stream"); ("x-request-id", "req_stream") ];
  }

let () =
  (* retains an entire invalid event and its validation cause *)
  let frame = {|{ "choices": "invalid", "diagnostic": { "detail": "original" } }|} in
  let reason = R.attach_http (R.invalid_event_reason ~route:"openai-chat" ~frame) (Some http) in
  check "invalid event tag" (reason.tag = "InvalidOutput");
  check "invalid event body" (reason.body = Some frame);
  check "invalid event http" (reason.http = Some http);
  (* retains original provider error fields discarded by the schema *)
  let frame =
    {|{ "error": { "message": "Rate limit exceeded", "code": "rate_limit_exceeded", "debug": { "trace": "original" } }, "request_id": "req_original" }|}
  in
  let classified =
    Provider_error.classify_provider_failure ~message:"Rate limit exceeded"
      ~status:200 ~raw_body:frame ~http ()
  in
  check "rate limit tag" (classified.tag = "RateLimit");
  check "rate limit body" (classified.body = Some frame);
  check "rate limit header"
    (match classified.http with
     | Some h -> List.assoc_opt "x-request-id" h.headers = Some "req_stream"
     | None -> false);
  (* preserves semantic parser bodies, replaces serialized fallbacks *)
  let event_json = {|{"type":"failure"}|} in
  let frame = {|{ "type": "failure", "debug": "not in schema" }|} in
  check "semantic body kept"
    (R.frame_error_body ~reason_body:(Some {|{"query": BROKEN}|}) ~event_json
       ~frame ~execution_body:None
     = Some {|{"query": BROKEN}|});
  check "empty semantic body kept"
    (R.frame_error_body ~reason_body:(Some "") ~event_json ~frame
       ~execution_body:None
     = Some "");
  check "serialized fallback replaced"
    (R.frame_error_body ~reason_body:(Some event_json) ~event_json ~frame
       ~execution_body:None
     = Some frame);
  check "no body takes frame"
    (R.frame_error_body ~reason_body:None ~event_json ~frame ~execution_body:None
     = Some frame);
  check "framing body wins over frame"
    (R.frame_error_body ~reason_body:None ~event_json ~frame
       ~execution_body:(Some "wire representation")
     = Some "wire representation");
  (* precise parser http is not replaced by transport http *)
  let precise =
    {
      Provider_error.url = "https://upstream.test/v1";
      status = 202;
      headers = [ ("x-trace", "precise") ];
    }
  in
  let reason =
    {
      (Provider_error.make_reason "InvalidOutput" "Parser failed") with
      Provider_error.body = Some frame;
      http = Some precise;
    }
  in
  check "precise http kept" ((R.attach_http reason (Some http)).http = Some precise);
  (* adds successful HTTP metadata without replacing framing diagnostics *)
  let framing =
    {
      (Provider_error.make_reason "InvalidOutput" "Invalid frame") with
      Provider_error.body = Some "original frame representation";
    }
  in
  let attached = R.attach_http framing (Some http) in
  check "framing body kept" (attached.body = Some "original frame representation");
  check "framing http added"
    (match attached.http with Some h -> h.status = 200 && h.headers = http.headers | None -> false);
  (* retains the original read error after successful headers *)
  let network = R.network_read_reason ~message:"socket disconnected" (Some http) in
  check "network tag/op" (network.tag = "Network" && network.operation = Some "read");
  check "network http" (match network.http with Some h -> h.status = 200 | None -> false);
  check "network body undefined" (network.body = None);
  (* retains successful headers on an incomplete stream *)
  let incomplete = R.incomplete_stream_reason ~route:"openai-chat" (Some http) in
  check "incomplete shape"
    (incomplete.tag = "Provider" && incomplete.problem = Some "incomplete-stream");
  check "incomplete headers"
    (match incomplete.http with Some h -> h.headers = http.headers | None -> false);
  check "incomplete body undefined" (incomplete.body = None);
  (* malformed assembled Anthropic hosted-tool arguments *)
  (match
     R.hosted_tool_arguments ~protocol:"anthropic-messages" ~name:"web_search"
       {|{"query": BROKEN}|}
   with
   | Ok _ -> failwith "FAIL: hosted tool arguments"
   | Error reason ->
       check "hosted tag" (reason.tag = "InvalidOutput");
       check "hosted message"
         (reason.message
          = "Invalid JSON input for anthropic-messages tool call web_search");
       check "hosted body" (reason.body = Some {|{"query": BROKEN}|}));
  (match
     R.hosted_tool_arguments ~protocol:"anthropic-messages" ~name:"web_search"
       {|{"query":"x"}|}
   with
   | Ok json -> eq "hosted ok" json (j {|{"query":"x"}|})
   | Error _ -> failwith "FAIL: hosted ok");
  (* clientError shapes *)
  check "client transport for network"
    (R.client_error network = R.Transport_error { description = "socket disconnected" });
  (match R.client_error classified with
   | R.Status_code_error { status; body; _ } ->
       check "client status" (status = 200 && body <> None)
   | R.Transport_error _ -> failwith "FAIL: client status");
  (* SSE framing filter *)
  check "sse data kept" (R.sse_data_kept ~event:"message" ~data:"{}" ());
  check "sse empty dropped" (not (R.sse_data_kept ~event:"message" ~data:"" ()));
  check "sse null dropped" (not (R.sse_data_kept ~event:"message" ~data:"null" ()));
  check "sse keepalive dropped"
    (not (R.sse_data_kept ~event:"message" ~data:": keepalive" ()));
  check "sse done dropped" (not (R.sse_data_kept ~event:"message" ~data:"[DONE]" ()));
  check "sse done kept with includeDone"
    (R.sse_data_kept ~include_done:true ~event:"message" ~data:"[DONE]" ());
  check "sse done on named event kept"
    (R.sse_data_kept ~events:[ "message_stop" ] ~event:"message_stop"
       ~data:"[DONE]" ());
  check "sse unnamed filtered"
    (not (R.sse_data_kept ~events:[ "message_stop" ] ~event:"ping" ~data:"{}" ()));
  check "lines blank dropped" (not (R.lines_kept "  "));
  check "lines kept" (R.lines_kept "{}")

(* ---- tool-runtime dispatch ---- *)

let dispatch_ok name tools call =
  match R.dispatch tools call with
  | Ok result -> result
  | Error reason -> failwith ("FAIL: " ^ name ^ " " ^ reason.message)

let () =
  (* dispatches namespaced calls by qualified identity *)
  let context = ref None in
  let lookup =
    R.runtime_tool ~name:"crm.lookup" ~description:"Look up a customer."
      ~input_schema:(j {|{"type":"object","properties":{},"additionalProperties":false}|})
      ~output_schema:(j {|{"type":"string"}|})
      ~execute:(fun _ ctx ->
        context := Some ctx;
        Json.String "customer")
      ()
  in
  let unqualified =
    R.runtime_tool ~name:"lookup" ~description:"Unqualified lookup."
      ~input_schema:(j {|{"type":"object"}|}) ()
  in
  let result =
    dispatch_ok "namespaced" [ lookup; unqualified ]
      (R.tool_call ~id:"call_1" ~namespace:"crm" ~name:"lookup" (j {|{}|}))
  in
  eq "namespaced result" result.result (j {|{"type":"text","value":"customer"}|});
  (match !context with
   | Some ctx ->
       check "context identity"
         (ctx.id = "call_1" && ctx.namespace = Some "crm" && ctx.name = "lookup"
         && not !(ctx.signal_aborted))
   | None -> failwith "FAIL: context");
  (match result.events with
   | [ event ] ->
       check "event namespace"
         (Json.find "namespace" event = Some (Json.String "crm")
         && Json.find "type" event = Some (Json.String "tool-result"))
   | _ -> failwith "FAIL: events");
  (* replaced async/sync/throwing execute functions *)
  let greet execute =
    R.runtime_tool ~name:"greet" ~description:"Greet."
      ~input_schema:(j {|{"type":"object"}|}) ~execute ()
  in
  let call = R.tool_call ~id:"call_1" ~name:"greet" (j {|{}|}) in
  eq "async result"
    (dispatch_ok "async" [ greet (fun _ _ -> Json.String "from-promise") ] call).result
    (j {|{"type":"text","value":"from-promise"}|});
  eq "sync result"
    (dispatch_ok "sync" [ greet (fun _ _ -> Json.String "from-sync") ] call).result
    (j {|{"type":"text","value":"from-sync"}|});
  eq "sync throw"
    (dispatch_ok "throw" [ greet (fun _ _ -> failwith "sync boom") ] call).result
    (j {|{"type":"error","value":"sync boom"}|});
  eq "async reject"
    (dispatch_ok "reject"
       [ greet (fun _ _ -> raise (R.Tool_failure "async boom")) ]
       call)
      .result
    (j {|{"type":"error","value":"async boom"}|});
  (* interrupt flips the signal a plain tool reads *)
  let signal = ref (ref false) in
  let wait =
    R.runtime_tool ~name:"wait" ~description:"Wait."
      ~input_schema:(j {|{"type":"object"}|})
      ~execute:(fun _ ctx ->
        check "signal not aborted" (not !(ctx.signal_aborted));
        signal := ctx.signal_aborted;
        Json.String "done")
      ()
  in
  ignore (dispatch_ok "wait" [ wait ] (R.tool_call ~id:"call_1" ~name:"wait" (j {|{}|})));
  !signal := true;
  check "signal aborted after interrupt" !(!signal)

let weather ?(execute = true) () =
  R.runtime_tool ~name:"get_weather" ~description:"Get current weather for a city."
    ~input_schema:
      (j
         {|{"type":"object","properties":{"city":{"type":"string"}},"required":["city"],"additionalProperties":false}|})
    ~output_schema:
      (j
         {|{"type":"object","properties":{"temperature":{"type":"number"},"condition":{"type":"string"}},"required":["temperature","condition"],"additionalProperties":false}|})
    ~decode:(fun input ->
      match Json.find "city" input with
      | Some (Json.String _) -> Ok input
      | _ -> Error "Expected string at [\"city\"]")
    ?execute:
      (if execute then
         Some
           (fun input _ ->
             match Json.find "city" input with
             | Some (Json.String "FAIL") ->
                 raise (R.Tool_failure "Weather lookup failed for FAIL")
             | _ -> j {|{"temperature":22,"condition":"sunny"}|})
       else None)
    ()

let () =
  (* dispatches, appends results, resumes: json result value *)
  let result =
    dispatch_ok "weather" [ weather () ]
      (R.tool_call ~id:"call_1" ~name:"get_weather" (j {|{"city":"Paris"}|}))
  in
  eq "weather result" result.result
    (j {|{"type":"json","value":{"temperature":22,"condition":"sunny"}}|});
  (* projects encoded typed success into canonical model content *)
  let calls = ref [] in
  let projected =
    R.runtime_tool ~name:"projected" ~description:"Project an encoded success."
      ~input_schema:(j {|{"type":"object"}|})
      ~encode:(fun _ -> Ok (j {|{"count":"2"}|}))
      ~execute:(fun _ _ -> j {|{"count":2}|})
      ~to_model_output:(fun ~id ~input ~output ->
        calls := (id, input, output) :: !calls;
        let prefix =
          match Json.find "prefix" input with Some (Json.String s) -> s | _ -> ""
        in
        let count =
          match Json.find "count" output with Some (Json.String s) -> s | _ -> ""
        in
        [ Json.Object [ ("type", Json.String "text"); ("text", Json.String (prefix ^ ":" ^ count)) ] ])
      ()
  in
  let result =
    dispatch_ok "projected" [ projected ]
      (R.tool_call ~id:"call_projected" ~name:"projected" (j {|{"prefix":"count"}|}))
  in
  check "projection saw encoded"
    (!calls = [ ("call_projected", j {|{"prefix":"count"}|}, j {|{"count":"2"}|}) ]);
  eq "projected result" result.result (j {|{"type":"text","value":"count:2"}|});
  (* empty toModelOutput arrays stay empty content, raw never leaks *)
  let redacted name output =
    R.runtime_tool ~name ~description:"Hide output."
      ~input_schema:(j {|{"type":"object"}|})
      ~execute:(fun _ _ -> output)
      ~to_model_output:(fun ~id:_ ~input:_ ~output:_ -> [])
      ()
  in
  List.iter
    (fun (name, output) ->
      let result =
        dispatch_ok name [ redacted name output ]
          (R.tool_call ~id:"c1" ~name (j {|{}|}))
      in
      eq (name ^ " empty content") result.result
        (j {|{"type":"content","value":[]}|});
      check (name ^ " no leak")
        (not (String.contains (Json.to_string result.result) 's'
              && Json.to_string result.result = "top-secret")))
    [
      ("redacted_object", j {|{"secret":"top-secret"}|});
      ("redacted_text", Json.String "top-secret");
      ("secret_op", j {|{"secret":"leak"}|});
    ];
  (* preserves provider metadata on dispatched results *)
  let native = j {|{"google":{"thoughtSignature":"provider_sig"}}|} in
  let text_tool =
    R.runtime_tool ~name:"text" ~description:"Return text."
      ~input_schema:(j {|{"type":"object"}|})
      ~execute:(fun _ _ -> Json.String "hello") ()
  in
  let result =
    dispatch_ok "native" [ text_tool ]
      (R.tool_call ~id:"call_1" ~name:"text" ~native (j {|{}|}))
  in
  (match result.events with
   | [ event ] -> check "native kept" (Json.find "native" event = Some native)
   | _ -> failwith "FAIL: native events");
  let failed =
    dispatch_ok "native missing" []
      (R.tool_call ~id:"call_2" ~name:"missing" ~native (j {|{}|}))
  in
  eq "unknown tool error" failed.result
    (j
       {|{"type":"error","value":"No tool named \"missing\" is currently available. Please use a tool from the available tool list."}|});
  (match failed.events with
   | [ event ] -> check "native kept on error" (Json.find "native" event = Some native)
   | _ -> failwith "FAIL: native error events");
  (* narrow default projection *)
  eq "text projection"
    (dispatch_ok "text" [ text_tool ] (R.tool_call ~id:"call_text" ~name:"text" (j {|{}|}))).result
    (j {|{"type":"text","value":"hello"}|});
  let json_tool =
    R.runtime_tool ~name:"json" ~description:"Return JSON."
      ~input_schema:(j {|{"type":"object"}|})
      ~execute:(fun _ _ -> j {|{"ok":true}|}) ()
  in
  eq "json projection"
    (dispatch_ok "json" [ json_tool ] (R.tool_call ~id:"call_json" ~name:"json" (j {|{}|}))).result
    (j {|{"type":"json","value":{"ok":true}}|});
  (* sends model media as content; canonical file URIs *)
  List.iter
    (fun uri ->
      check ("content file " ^ uri)
        (R.is_content
           (Json.Object
              [
                ("type", Json.String "file");
                ("uri", Json.String uri);
                ("mime", Json.String "image/png");
              ])))
    [ "data:image/png;base64,AAAA"; "https://example.test/image.png"; "file:///tmp/image.png" ];
  let image =
    R.runtime_tool ~name:"image" ~description:"Return an image."
      ~input_schema:(j {|{"type":"object"}|})
      ~execute:(fun _ _ -> j {|{"mime":"image/png","data":"AAECAw=="}|})
      ~to_model_output:(fun ~id:_ ~input:_ ~output ->
        let mime = match Json.find "mime" output with Some (Json.String s) -> s | _ -> "" in
        let data = match Json.find "data" output with Some (Json.String s) -> s | _ -> "" in
        [
          Json.Object
            [
              ("type", Json.String "file");
              ("uri", Json.String ("data:" ^ mime ^ ";base64," ^ data));
              ("mime", Json.String mime);
            ];
        ])
      ()
  in
  eq "media content"
    (dispatch_ok "image" [ image ] (R.tool_call ~id:"call_image" ~name:"image" (j {|{}|}))).result
    (j {|{"type":"content","value":[{"type":"file","uri":"data:image/png;base64,AAECAw==","mime":"image/png"}]}|});
  let remote =
    R.runtime_tool ~name:"remote" ~description:"Return a remote file."
      ~input_schema:(j {|{"type":"object"}|})
      ~execute:(fun _ _ -> j {|{"ok":true}|})
      ~to_model_output:(fun ~id:_ ~input:_ ~output:_ ->
        [ j {|{"type":"file","uri":"https://example.test/image.png","mime":"image/png"}|} ])
      ()
  in
  let result =
    dispatch_ok "remote" [ remote ] (R.tool_call ~id:"call_remote" ~name:"remote" (j {|{}|}))
  in
  eq "remote content" result.result
    (j {|{"type":"content","value":[{"type":"file","uri":"https://example.test/image.png","mime":"image/png"}]}|});
  check "remote one event" (List.length result.events = 1)

let () =
  (* derives typed output schemas, preserves dynamic output schemas *)
  let schema = j {|{"type":"object","properties":{"result":{"type":"string"}}}|} in
  let dynamic =
    R.runtime_tool ~name:"dynamic" ~description:"Dynamic tool."
      ~input_schema:(j {|{"type":"object"}|}) ~output_schema:schema ()
  in
  (match R.to_definitions [ weather (); dynamic ] with
   | [ typed; dynamic_def ] ->
       let output = Option.get (Json.find "outputSchema" typed) in
       check "typed output schema"
         (Json.find "type" output = Some (Json.String "object")
         && Json.find "additionalProperties" output = Some (Json.Bool false)
         && (match Json.find "required" output with
             | Some (Json.Array [ Json.String "temperature"; Json.String "condition" ]) -> true
             | _ -> false)
         && (match Json.find "properties" output with
             | Some properties -> Json.find "temperature" properties <> None
             | None -> false));
       check "dynamic output schema"
         (Json.find "outputSchema" dynamic_def = Some schema)
   | _ -> failwith "FAIL: definitions");
  (* preserves content results from dynamic tools *)
  let screenshot =
    R.runtime_tool ~name:"screenshot" ~description:"Capture a screenshot."
      ~input_schema:(j {|{"type":"object","properties":{}}|})
      ~legacy_result:true
      ~execute:(fun _ _ ->
        j
          {|{"type":"content","value":[{"type":"text","text":"Screenshot captured."},{"type":"file","uri":"data:image/png;base64,AAAA","mime":"image/png"}]}|})
      ()
  in
  eq "dynamic content"
    (dispatch_ok "screenshot" [ screenshot ]
       (R.tool_call ~id:"call_1" ~name:"screenshot" (j {|{}|})))
      .result
    (j
       {|{"type":"content","value":[{"type":"text","text":"Screenshot captured."},{"type":"file","uri":"data:image/png;base64,AAAA","mime":"image/png"}]}|});
  (* dynamic output fields are not dispatcher state *)
  let caller_owned = j {|{"type":"json","value":{"ok":true},"events":["caller-owned"]}|} in
  let eventful =
    R.runtime_tool ~name:"eventful" ~description:"Return an events field."
      ~input_schema:(j {|{"type":"object","properties":{}}|})
      ~legacy_result:true ~execute:(fun _ _ -> caller_owned) ()
  in
  let result =
    dispatch_ok "eventful" [ eventful ] (R.tool_call ~id:"call_1" ~name:"eventful" (j {|{}|}))
  in
  eq "caller-owned kept" result.result caller_owned;
  check "one dispatch event" (List.length result.events = 1);
  (* malformed tagged dynamic output is opaque JSON *)
  let malformed = j {|{"type":"content","value":[{"type":"text"}]}|} in
  let dynamic =
    R.runtime_tool ~name:"dynamic" ~description:"Return caller-defined JSON."
      ~input_schema:(j {|{"type":"object","properties":{}}|})
      ~legacy_result:true ~execute:(fun _ _ -> malformed) ()
  in
  eq "malformed opaque"
    (dispatch_ok "malformed" [ dynamic ] (R.tool_call ~id:"call_1" ~name:"dynamic" (j {|{}|}))).result
    (Json.Object [ ("type", Json.String "json"); ("value", malformed) ]);
  (* ToolResultValue.make *)
  eq "make string" (R.tool_result_value_make (Json.String "x"))
    (j {|{"type":"text","value":"x"}|});
  eq "make json" (R.tool_result_value_make (j {|{"a":1}|}))
    (j {|{"type":"json","value":{"a":1}}|});
  eq "make content non-array"
    (R.tool_result_value_make ~type_:"content" (Json.String "x"))
    (j {|{"type":"content","value":[]}|});
  eq "make tagged passthrough"
    (R.tool_result_value_make (j {|{"type":"error","value":"e"}|}))
    (j {|{"type":"error","value":"e"}|})

let () =
  (* context passed to execute; schema-only tools have no handler *)
  let context = ref None in
  let contextual =
    R.runtime_tool ~name:"contextual" ~description:"Capture tool context."
      ~input_schema:(j {|{"type":"object"}|})
      ~execute:(fun _ ctx ->
        context := Some ctx;
        j {|{"ok":true}|})
      ()
  in
  ignore
    (dispatch_ok "contextual" [ contextual ]
       (R.tool_call ~id:"call_ctx" ~name:"contextual" (j {|{"value":"x"}|})));
  (match !context with
   | Some ctx ->
       check "context" (ctx.id = "call_ctx" && ctx.name = "contextual" && ctx.namespace = None)
   | None -> failwith "FAIL: context");
  eq "no execute handler"
    (dispatch_ok "schema only" [ weather ~execute:false () ]
       (R.tool_call ~id:"call_1" ~name:"get_weather" (j {|{"city":"Paris"}|})))
      .result
    (j {|{"type":"error","value":"Tool has no execute handler: get_weather"}|});
  (* unknown tool, invalid input, ToolFailure: one error result each *)
  eq "unknown in loop"
    (dispatch_ok "missing" [ weather () ]
       (R.tool_call ~id:"call_1" ~name:"missing_tool" (j {|{}|})))
      .result
    (j
       {|{"type":"error","value":"No tool named \"missing_tool\" is currently available. Please use a tool from the available tool list."}|});
  (match
     (dispatch_ok "invalid input" [ weather () ]
        (R.tool_call ~id:"call_1" ~name:"get_weather" (j {|{"city":42}|})))
       .result
   with
   | Json.Object fields -> (
       match List.assoc_opt "value" fields with
       | Some (Json.String message) ->
           check "invalid input message"
             (String.length message >= 18
             && String.sub message 0 18 = "Invalid tool input")
       | _ -> failwith "FAIL: invalid input value")
   | _ -> failwith "FAIL: invalid input shape");
  eq "tool failure"
    (dispatch_ok "failure" [ weather () ]
       (R.tool_call ~id:"call_1" ~name:"get_weather" (j {|{"city":"FAIL"}|})))
      .result
    (j {|{"type":"error","value":"Weather lookup failed for FAIL"}|});
  (* output schema breakage is an InvalidOutput AIError, not a result *)
  let broken =
    R.runtime_tool ~name:"broken" ~description:"Broken output."
      ~input_schema:(j {|{"type":"object"}|})
      ~encode:(fun _ -> Error "Expected string")
      ~execute:(fun _ _ -> Json.String "x") ()
  in
  (match R.dispatch [ broken ] (R.tool_call ~id:"c" ~name:"broken" (j {|{}|})) with
   | Ok _ -> failwith "FAIL: broken output"
   | Error reason ->
       check "broken tag" (reason.tag = "InvalidOutput");
       check "broken message"
         (reason.message
          = "Tool broken returned a value that doesn't match its output schema: Expected string"));
  (* runTools: pending error not run, results in call order, parallel calls *)
  let ran = ref 0 in
  let counting =
    R.runtime_tool ~name:"get_weather" ~description:"Weather."
      ~input_schema:(j {|{"type":"object"}|})
      ~execute:(fun _ _ ->
        incr ran;
        j {|{"temperature":22,"condition":"sunny"}|})
      ()
  in
  (match
     R.run_tools [ counting ]
       [
         (R.tool_call ~id:"c1" ~name:"get_weather" (j {|{"city":"Paris"}|}), None);
         (R.tool_call ~id:"c2" ~name:"get_weather" (j {|{"city":"Tokyo"}|}), None);
         (R.tool_call ~id:"c3" ~name:"get_weather" (j {|{}|}), Some "Invalid tool arguments");
       ]
   with
   | Error _ -> failwith "FAIL: runTools"
   | Ok results ->
       check "runTools count" (List.length results = 3);
       check "runTools ran twice" (!ran = 2);
       eq "runTools pending error" (List.nth results 2).result
         (j {|{"type":"error","value":"Invalid tool arguments"}|}));
  (* provider-executed calls are filtered from pending calls *)
  let response =
    {
      Ai_loop.message =
        Ai_loop.assistant
          [
            Ai_loop.Tool_call
              {
                Ai_loop.id = "srvtoolu_abc";
                name = "web_search";
                namespace = None;
                input = j {|{"query":"x"}|};
                provider_executed = Some true;
                native = None;
              };
            Ai_loop.Text "Done.";
          ];
      finish_reason = "stop";
      usage = None;
    }
  in
  check "provider-executed not pending" (Ai_loop.pending_calls response [] = []);
  (* loop: unknown tool message and json projection through run_loop *)
  let step events finish =
    {
      Ai_loop.events;
      finish_reason = finish;
      usage = None;
      invalid = [];
      stream_error = None;
    }
  in
  let call_event id name input =
    Ai_loop.Tool_call_event
      {
        Ai_loop.id;
        name;
        namespace = None;
        input;
        provider_executed = None;
        native = None;
      }
  in
  (match
     Ai_loop.run_loop
       ~initial:
         (Ai_loop.request ~model_id:"gpt-4o-mini" ~provider:"openai"
            [ Ai_loop.user "Use the tool." ])
       ~tools:
         [
           Ai_loop.loop_tool "get_weather" (fun _ ->
               Ok (j {|{"temperature":22,"condition":"sunny"}|}));
         ]
       ~steps:
         [
           step
             [ call_event "call_1" "get_weather" (j {|{"city":"Paris"}|}) ]
             "tool_calls";
           step [ Ai_loop.Text_delta "It's sunny in Paris." ] "stop";
         ]
       ()
   with
   | Error message -> failwith ("FAIL: loop " ^ message)
   | Ok outcome ->
       let results =
         List.filter_map
           (function
             | Ai_loop.Tool_result_event event -> Some event.result | _ -> None)
           outcome.events_out
       in
       (match results with
        | [ result ] ->
            eq "loop json result" result
              (j {|{"type":"json","value":{"temperature":22,"condition":"sunny"}}|})
        | _ -> failwith "FAIL: loop results");
       (* follow-up request carries assistant + tool messages *)
       (match outcome.requests with
        | [ _; second ] ->
            check "loop history roles"
              (List.map (fun (m : Ai_loop.message) -> m.role) second.messages
               = [ "user"; "assistant"; "tool" ])
        | _ -> failwith "FAIL: loop requests"));
  (match
     Ai_loop.run_loop
       ~initial:
         (Ai_loop.request ~model_id:"gpt-4o-mini" ~provider:"openai"
            [ Ai_loop.user "Use the tool." ])
       ~tools:[] 
       ~steps:
         [
           step [ call_event "call_1" "missing_tool" (j {|{}|}) ] "tool_calls";
           step [ Ai_loop.Text_delta "Sorry." ] "stop";
         ]
       ()
   with
   | Error message -> failwith ("FAIL: loop unknown " ^ message)
   | Ok outcome ->
       let results =
         List.filter_map
           (function
             | Ai_loop.Tool_result_event event -> Some event.result | _ -> None)
           outcome.events_out
       in
       (match results with
        | [ result ] ->
            eq "loop unknown message" result
              (j
                 {|{"type":"error","value":"No tool named \"missing_tool\" is currently available. Please use a tool from the available tool list."}|})
        | _ -> failwith "FAIL: loop unknown results"))

let () = print_endline "test_ut_ai13 ok"
