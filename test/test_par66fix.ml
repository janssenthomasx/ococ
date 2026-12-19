open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("par66fix: " ^ name)

let err ?code ?delivery type_ =
  Session_runner.provider_error ?code ?delivery ~retryable:true
    { Message.type_; message = "m"; status = None; retryAfterMs = None }

let () =
  (* P1-3: delivery rides the main path and network /
     provider.transport are one retry class. *)
  let transport_error =
    {
      Provider_transport.message = "connect refused";
      problem = "network";
      status = None;
      code = Some "ECONNREFUSED";
      retry_after_ms = None;
      retryable = true;
      timeout_ms = None;
      body = None;
      headers = [];
      http = None;
      cause = None;
      delivery = Some "not-sent";
      operation = Some "request";
      scope = None;
    }
  in
  let mapped = Runner_provider.error_of_transport transport_error in
  check "delivery preserved" (mapped.delivery = Some "not-sent");
  check "not_run network" (Session_runner.not_run (err ~delivery:"not-sent" "network"));
  check "not_run provider.transport"
    (Session_runner.not_run (err ~delivery:"not-sent" "provider.transport"));
  check "not_run transport code"
    (Session_runner.not_run (err ~code:"ECONNREFUSED" "provider.transport"));
  check "unreachable transport spelling"
    (Session_runner.is_unreachable (err ~code:"ENOTFOUND" "provider.transport"));
  check "certificate transport spelling"
    (Session_runner.is_certificate_failure
       (Session_runner.provider_error ~code:"ERR_CERT_AUTHORITY_INVALID"
          ~retryable:true
          {
            Message.type_ = "provider.transport";
            message = "cert";
            status = None;
            retryAfterMs = None;
          }));

  (* P1-4: malformed unicode escape is a parse failure, not an
     escaping Failure; whole-body framing failure settles as
     invalid-output instead of raising Framing_error. *)
  check "parse_opt bad unicode"
    (Stream.Json.parse_opt "\"\\uZZZZ\"" = None);
  check "parse_opt bad low surrogate"
    (Stream.Json.parse_opt "\"\\ud800\\uZZZZ\"" = None);
  check "parse_opt good" (Stream.Json.parse_opt "{\"a\":1}" <> None);
  let huge = "data: " ^ String.make (65 * 1024 * 1024) 'x' ^ "\n\n" in
  (match Provider_openai.parse_sse huge with
   | Error e -> check "openai framing invalid-output" (e.problem = "invalid-output")
   | Ok _ -> check "openai framing invalid-output" false);
  (match Provider_anthropic.parse_sse huge with
   | Error e -> check "anthropic framing invalid-output" (e.problem = "invalid-output")
   | Ok _ -> check "anthropic framing invalid-output" false);
  (match Provider_google_inter.google_parse_sse huge with
   | Error e -> check "google framing invalid-output" (e.problem = "invalid-output")
   | Ok _ -> check "google framing invalid-output" false);
  check "parse_all_result framing"
    (Result.is_error (Stream.parse_all_result huge));

  (* P1-5: compaction retry hook receives the full provider
     error's body explicitly; classify keeps delivery/code. *)
  let seen_body = ref None in
  let calls = ref 0 in
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let model = { Message.id = "m1"; providerID = "prov"; variant = None } in
  let session = Session.create_new ~agent:"build" ~model () in
  ignore (Session_store.put store session);
  Session.add_user session "first task";
  ignore
    (Session.add_message session
       (Message.assistant_text ~agent:"build" ~model "working"));
  Session.add_user session "second task";
  let ops =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           incr calls;
           if !calls < 2 then
             Error
               ( Session_runner.provider_error ~body:"{\"error\":\"slow\"}"
                   ~code:"ECONNREFUSED" ~delivery:"not-sent" ~retryable:true
                   {
                     Message.type_ = "provider.transport";
                     message = "slow";
                     status = None;
                     retryAfterMs = None;
                   },
                 None )
           else
             Ok
               {
                 Compaction_exec.text =
                   "## Objective\n- ship it\n\n## Next Move\n1. continue";
                 usage = None;
               }))
      with
      limit_of =
        (fun _ -> { Compaction.context = 20_000; input = 0; output = 16_000 });
      retry_sleep = (fun _ -> ());
      retry_hook =
        (fun ~session_id:_ ~agent:_ ~model:_ ~attempt:_ ~error:_ ~body
             ~delay_ms ->
          seen_body := body;
          Some delay_ms);
    }
  in
  let exec = Compaction_exec.create ~deep ~store ~ops in
  ignore (Compaction_exec.compact exec ~session_id:(Session.id session) ());
  check "compaction retried" (!calls >= 2);
  check "hook body explicit" (!seen_body = Some "{\"error\":\"slow\"}");
  let classified =
    ops.Compaction_exec.classify_error
      (err ~code:"ECONNREFUSED" ~delivery:"not-sent" "provider.transport")
  in
  check "classify keeps delivery" (classified.delivery = Some "not-sent");
  check "classify keeps code" (classified.code = Some "ECONNREFUSED");

  print_endline "test_par66fix ok"
