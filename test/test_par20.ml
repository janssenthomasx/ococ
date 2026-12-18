open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("par20: " ^ name)

let err ?code ~type_ ~retryable message =
  Session_runner.provider_error ?code ~retryable
    { Message.type_; message; status = None; retryAfterMs = None }

let fresh_state () : Session_runner.retry_state =
  Session_runner.fresh_retry_state ~jitter:(fun () -> 1.0)
    ~now_ms:(fun () -> 0) ()

let decide state error =
  match Session_runner.retry_policy_decision state error with
  | Some d -> (d.Session_runner.delay_ms, d.Session_runner.retry)
  | None -> (-1, false)

let () =
  (* model-retry.ts unreachableSchedule: 2,4,8,16 then 30s cap,
     general allowance untouched *)
  let state = fresh_state () in
  let dns =
    err ~code:"ENOTFOUND" ~type_:"network" ~retryable:true
      "getaddrinfo ENOTFOUND api.example"
  in
  let delays = List.init 6 (fun _ -> fst (decide state dns)) in
  check "unreachable gaps"
    (delays = [ 2_000; 4_000; 8_000; 16_000; 30_000; 30_000 ]);
  check "unreachable keeps general" (state.general = 0);
  (* an unproposed unreachable failure spends the general schedule *)
  let state = fresh_state () in
  let dns_no =
    err ~code:"ENOTFOUND" ~type_:"network" ~retryable:false "dns"
  in
  check "unproposed unreachable decision"
    (decide state dns_no = (2_000, false));
  check "unproposed unreachable spends general" (state.general = 1);
  check "unreachable budget untouched"
    (state.unreachable_waited_ms = 0);
  (* every non-certificate failure advances the schedule and
     reaches the hook, retryable or not *)
  let state = fresh_state () in
  let auth = err ~type_:"auth" ~retryable:false "bad key" in
  let internal = err ~type_:"internal" ~retryable:true "boom" in
  check "unproposed decision" (decide state auth = (2_000, false));
  check "next gap advanced" (decide state internal = (4_000, true));
  (* certificate failure: no decision, schedule untouched *)
  let state = fresh_state () in
  let cert =
    err ~code:"CERT_HAS_EXPIRED" ~type_:"network" ~retryable:true
      "certificate verify failed"
  in
  check "cert no decision"
    (Session_runner.retry_policy_decision state cert = None);
  check "cert keeps schedule" (state.general = 0);
  check "after cert first gap" (decide state internal = (2_000, true));
  (* timeouts: fourth is unproposed but still a decision *)
  let state = fresh_state () in
  let timeout = err ~type_:"timeout" ~retryable:true "timed out" in
  let results = List.init 4 (fun _ -> snd (decide state timeout)) in
  check "timeout cap" (results = [ true; true; true; false ]);
  (* general schedule exhausts after 10, then no decision *)
  let state = fresh_state () in
  for _ = 1 to 10 do
    ignore (decide state internal)
  done;
  check "schedule exhausted"
    (Session_runner.retry_policy_decision state internal = None);

  (* to-session-error.ts mapping *)
  let map ~problem ~message ~body ~status ~code ~http =
    Runner_provider.session_error_of ~problem ~message ~body ~status
      ~code ~http
  in
  let quota body =
    map ~problem:"quota" ~message:"refused" ~body:(Some body)
      ~status:(Some 429) ~code:None ~http:None
  in
  check "go-active"
    (quota {|{"error":{"type":"FreeLimitGoActiveError"}}|}
     = ( "provider.go-active",
         "OpenCode Go is active. Switch to an OpenCode Go model to \
          keep going." ));
  check "budget workspace"
    (quota {|{"error":{"type":"BudgetLimitError"}}|}
     = ( "provider.budget-limit",
         "Workspace usage limit reached. Model use is paused until \
          the limit resets." ));
  check "budget models"
    (quota
       {|{"error":{"type":"BudgetLimitError"},"metadata":{"coverage":"models"}}|}
     = ( "provider.model-budget-limit",
         "You've reached the spend limit for this model. Switch \
          models to keep going." ));
  check "go limit named"
    (quota
       {|{"error":{"type":"GoUsageLimitError"},"metadata":{"limitName":"5 hour"}}|}
     = ( "provider.go-limit",
         "OpenCode Go 5 hour usage limit reached. Switch to a free \
          model, or turn on Extra Usage on the Go page in OpenCode \
          Console to keep going." ));
  check "go limit unnamed"
    (fst (quota {|{"error":{"type":"GoUsageLimitError"}}|})
     = "provider.go-limit");
  check "free limit"
    (quota {|{"error":{"type":"FreeUsageLimitError"}}|}
     = ("provider.free-limit", Runner_provider.free_usage_limit_message));
  check "chatgpt limit"
    (map ~problem:"quota" ~message:"x"
       ~body:(Some {|{"code":"subscription_sharing_usage_limit_exceeded"}|})
       ~status:(Some 429) ~code:None ~http:None
     = ( "provider.chatgpt-limit",
         "ChatGPT usage limit reached. Check ChatGPT Settings \
          \xe2\x86\x92 Usage for details." ));
  check "chatgpt workspace limit"
    (fst
       (map ~problem:"internal" ~message:"x"
          ~body:
            (Some
               {|{"code":"subscription_sharing_workplace_individual_usage_limit_exceeded"}|})
          ~status:None ~code:None ~http:None)
     = "provider.chatgpt-workspace-limit");
  check "token sharing message override"
    (map ~problem:"auth" ~message:"raw"
       ~body:(Some {|{"code":"subscription_sharing_invalid_user"}|})
       ~status:(Some 401) ~code:None ~http:None
     = ( "auth",
         "This ChatGPT connection is no longer valid. Reconnect to \
          ChatGPT." ));
  check "go access"
    (fst
       (map ~problem:"auth" ~message:"forbidden"
          ~body:
            (Some
               {|{"metadata":{"workspace":"wrk_abc123","reason":"lapsed"}}|})
          ~status:(Some 403) ~code:None ~http:None)
     = "provider.go-access");
  check "go access needs 403"
    (fst
       (map ~problem:"auth" ~message:"forbidden"
          ~body:
            (Some
               {|{"metadata":{"workspace":"wrk_abc123","reason":"lapsed"}}|})
          ~status:(Some 401) ~code:None ~http:None)
     = "auth");
  let http : Provider_error.http_context =
    {
      url = "https://api.example.com:8443/v1/chat";
      status = 0;
      headers = [];
    }
  in
  check "unreachable names host"
    (map ~problem:"network" ~message:"getaddrinfo ENOTFOUND"
       ~body:None ~status:None ~code:(Some "ENOTFOUND") ~http:(Some http)
     = ( "provider.transport",
         "Can't reach api.example.com. Check the network connection. \
          (getaddrinfo ENOTFOUND)" ));
  let _, cert_message =
    map ~problem:"network" ~message:"self signed certificate"
      ~body:None ~status:None ~code:(Some "DEPTH_ZERO_SELF_SIGNED_CERT")
      ~http:None
  in
  check "certificate hint"
    (String.length cert_message > String.length Runner_provider.certificate_hint
     && String.sub cert_message
          (String.length cert_message
           - String.length Runner_provider.certificate_hint)
          (String.length Runner_provider.certificate_hint)
        = Runner_provider.certificate_hint);

  (* executor.ts providerMessage *)
  let pm = Provider_transport.provider_message ~url:"https://h/v1" ~status:500 in
  check "detail envelope" (pm {|{"detail":"nope"}|} = "nope");
  check "Message envelope" (pm {|{"Message":"aws says"}|} = "aws says");
  check "errors envelope"
    (pm {|{"errors":[{"message":"first"}]}|} = "first");
  check "error string envelope" (pm {|{"error":"plain"}|} = "plain");
  check "array envelope"
    (pm {|[{"error":{"message":"wrapped"}}]|} = "wrapped");
  check "blank message falls back"
    (pm {|{"error":{"message":"  "}}|}
     = "Provider request failed with HTTP 500: \
        {\"error\":{\"message\":\"  \"}}");
  check "html anchored only"
    (pm "x<!doctype html>oops"
     = "Provider request failed with HTTP 500: x<!doctype html>oops");
  check "html page target"
    (Provider_transport.provider_message ~method_:"GET"
       ~url:"https://user:secret@api.example.com/v1?key=1#frag"
       ~status:502 "<html>bad gateway</html>"
     = "Provider request failed with HTTP 502 (GET \
        https://api.example.com/v1)");
  check "empty body target root"
    (pm "" = "Provider request failed with HTTP 500 (POST https://h/v1)");
  let long = String.make 2001 'a' in
  check "truncate 2000"
    (pm long
     = "Provider request failed with HTTP 500: " ^ String.make 2000 'a'
       ^ "\xe2\x80\xa6");

  (* compaction trigger: ceiling and plan gates *)
  let limit : Compaction.limit =
    { context = 200_000; input = 0; output = 32_000 }
  in
  check "ceiling reserve share"
    (Compaction.calculate_ceiling limit None = 170_000.);
  check "ceiling buffer percent"
    (Compaction.calculate_ceiling limit (Some (Compaction.Percent 20.))
     = 160_000.);
  check "ceiling unknown window"
    (Compaction.calculate_ceiling
       { context = 0; input = 0; output = 0 } None
     = Float.infinity);
  let model : Message.model_ref =
    { id = "m"; providerID = "p"; variant = None }
  in
  let estimate : Compaction.estimate =
    { measured = 0; estimated = 100 }
  in
  let settings = { Compaction.default_settings with auto = false } in
  check "auto off skips overflow"
    (Compaction.plan ~settings ~limit ~model
       ~reason:Compaction.Overflow_trigger ~estimate []
     = Compaction.Skipped);
  check "auto not due skips"
    (Compaction.plan ~settings:Compaction.default_settings ~limit ~model
       ~reason:Compaction.Auto_trigger ~estimate []
     = Compaction.Skipped);
  print_endline "par20 ok"
