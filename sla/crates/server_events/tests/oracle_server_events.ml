(* server_events oracle: real lib/server_events.ml (copied
   into oracle_src) against scripted host stubs; prints
   section headers plus the drained host log, mirrored
   case-for-case by server_events_harness.sla. *)
let section name =
  Printf.printf "== %s\n%!" name;
  List.iter (fun line -> Printf.printf "%s\n%!" line) (Host_log.drain ())

let j text =
  match Json.parse text with Ok value -> value | Error _ -> Json.Null

let model id provider variant : Message.model_ref =
  { id; providerID = provider; variant }

let err type_ message : Message.error =
  { type_; message; status = None; retryAfterMs = None }

let err_full : Message.error =
  { type_ = "provider.x"; message = "boom \"q\"\nline";
    status = Some 429; retryAfterMs = Some 1500 }

let tokens : Message.tokens =
  { input = 100.; output = 12.5; reasoning = 3.;
    cache_read = 40.; cache_write = 0.25 }

let () =
  Server_sse.script_event_ids
    (List.init 3000 (fun i -> Printf.sprintf "evt%d" (i + 1)));
  Message.script_now
    (List.init 3000 (fun i -> Int64.of_int (1000 + i)));
  Message.script_create_id
    (List.init 200 (fun i -> Printf.sprintf "msg%d" (i + 1)));
  let producer =
    Server_events.create ~directory:"/work" ~project_id:"proj"
      ~version:"1.0" (Server_sse.bus_with_id "bus0")
  in
  section "create";
  (* publish core *)
  Server_gap.script_records
    [ Some { Sqlite_store.event_id = "d1"; aggregate_id = "sesA";
             seq = 42; created = 0L; type_ = "x"; data = Json.Null };
      None;
      Some { Sqlite_store.event_id = "d2"; aggregate_id = "proj";
             seq = 7; created = 0L; type_ = "x"; data = Json.Null } ];
  Server_events.publish_id producer ~metadata:None ~location:None
    ~id:"given1" ~type_:"session.renamed"
    ~data:(j {|{"sessionID":"sesA","title":"t"}|});
  Server_events.publish_id producer
    ~metadata:(Some (j {|{"k":1}|})) ~location:(Some true)
    ~id:"given2" ~type_:"custom.event" ~data:(j {|{"x":[1,"a;\\n"]}|});
  Server_events.publish_id producer ~metadata:None
    ~location:(Some false) ~id:"given3" ~type_:"session.deleted"
    ~data:(j {|{"note":"no session"}|});
  Server_events.publish producer ~type_:"server.connected"
    ~data:(j {|{"sessionID":"sesA"}|});
  Server_events.publish producer ~type_:"session.viewed"
    ~data:(j {|{"sessionID":"sesA","time":123}|});
  Server_events.publish producer ~type_:"session.viewed"
    ~data:(j {|{"sessionID":"sesA"}|});
  Server_events.publish producer ~type_:"session.inbox.enqueued"
    ~data:(j {|{"sessionID":"sesA","kind":"user"}|});
  Server_events.publish producer ~type_:"session.inbox.enqueued"
    ~data:(j {|{"sessionID":"sesA","kind":"synthetic"}|});
  Server_events.publish producer ~type_:"session.execution.succeeded"
    ~data:(j {|{"sessionID":"sesA","idleMessageID":"m9"}|});
  Server_events.publish producer ~type_:"session.execution.failed"
    ~data:(j {|{"sessionID":"sesA","error":{"type":"e"}}|});
  Server_events.publish_with producer
    ~metadata:(j {|{"m":true}|}) ~location:false
    ~type_:"pty.created"
    ~data:(j {|{"sessionID":"sesA","location":{"directory":"/else"}}|})
    ();
  Server_events.publish producer ~type_:"shell.created"
    ~data:(j {|{"sessionID":"sesA","location":{"directory":5}}|});
  Server_events.publish producer ~type_:"worktree.resolved"
    ~data:(j {|{"sessionID":"sesA"}|});
  section "publish";
  (* json_number_float *)
  List.iter
    (fun value ->
      Printf.printf "float %s\n%!"
        (Json.to_string (Server_events.json_number_float value)))
    [ 0.; -0.; 1.5; 0.1; 0.30000000000000004; 100.; 1e15; 1e16;
      1e20; 1e-7; 2.5e-10; 123456789.123456789; 1.7976931348623157e308;
      5e-324; Float.infinity; Float.neg_infinity; Float.nan;
      3.141592653589793; 2.0; -17.25 ];
  section "float";
  (* direct lifecycle *)
  Worktree.script_slugs [ "slug-a" ];
  let session = Session.make "ses1" in
  session.agent <- Some "build";
  session.model <- Some (model "gpt" "openai" (Some "high"));
  session.title <- Some "Title";
  session.location <- { directory = "/repo"; workspaceID = None };
  session.subpath <- Some "sub";
  let session =
    { session with parentID = Some "parent1" }
  in
  Server_events.session_created producer
    ~metadata:(j {|{"a":1}|}) ~permissions:(j {|[{"action":"edit"}]|})
    session;
  let bare = Session.make "ses2" in
  Server_events.session_created producer ~slug:"given-slug" bare;
  Server_events.session_agent_selected producer ~session_id:"ses1"
    ~agent:"plan" ~previous:"build" ();
  Server_events.session_agent_selected producer ~session_id:"ses1"
    ~agent:"plan" ();
  Server_events.session_model_selected producer ~session_id:"ses1"
    ~model:(model "claude" "anthropic" None)
    ~previous:(model "gpt" "openai" (Some "high")) ();
  Server_events.session_model_selected producer ~session_id:"ses1"
    ~model:(model "claude" "anthropic" None) ();
  Server_events.session_renamed producer ~session_id:"ses1"
    ~title:"New \"title\"";
  Server_events.session_deleted producer ~session_id:"ses1";
  Server_events.instructions_updated producer ~session_id:"ses1"
    ~delta:(j {|{"added":["a"]}|}) ~text:"" ~initial:true;
  Server_events.instructions_updated producer ~session_id:"ses1"
    ~delta:(j {|{"added":["b"]}|}) ~text:"rendered" ~initial:false;
  Server_events.instructions_updated producer ~session_id:"ses1"
    ~delta:(j {|{}|}) ~text:"" ~initial:false;
  Server_events.revert_staged producer ~session_id:"ses1"
    ~revert:(j {|{"messageID":"m1","files":["a.ts"]}|});
  Server_events.revert_cleared producer ~session_id:"ses1";
  Server_events.revert_committed producer ~session_id:"ses1" ~to_:"m1";
  Server_events.session_archived producer ~session_id:"ses1";
  Server_events.session_unarchived producer ~session_id:"ses1";
  Server_events.session_metadata_updated producer ~session_id:"ses1"
    ~metadata:(j {|{"k":"v","n":2}|});
  Server_events.session_permissions producer ~session_id:"ses1"
    ~permissions:(j {|[]|});
  section "lifecycle";
  (* inbox / execution / status *)
  Server_events.inbox_enqueued producer ~location:true
    ~session_id:"ses1" ~inbox_id:"in1"
    ~item:(j {|{"id":"in1","sessionID":"ses1","type":"user","payload":{"text":"hi"},"delivery":"steer","time":{"created":5}}|});
  Server_events.inbox_enqueued producer ~location:false
    ~session_id:"ses1" ~inbox_id:"in2"
    ~item:(j {|{"type":"synthetic","payload":{"text":"s"},"delivery":"queue"}|});
  Server_events.inbox_enqueued producer ~location:true
    ~session_id:"ses1" ~inbox_id:"in3" ~item:(j {|{"partial":true}|});
  Server_events.inbox_delivered producer ~session_id:"ses1" ~inbox_id:"in1";
  Server_events.inbox_cancelled producer ~session_id:"ses1" ~inbox_id:"in2";
  Server_events.inbox_delivery_changed producer ~session_id:"ses1"
    ~inbox_id:"in3" ~delivery:"queue";
  Server_events.execution_started producer ~session_id:"ses1";
  Server_events.execution_succeeded producer ~session_id:"ses1";
  Server_events.execution_failed producer ~session_id:"ses1" ~error:err_full;
  Server_events.execution_interrupted producer ~session_id:"ses1" ();
  Server_events.execution_interrupted producer ~session_id:"ses1"
    ~reason:"timeout" ();
  Server_events.session_status producer ~session_id:"ses1"
    ~status:(j {|{"type":"busy","attempt":2}|});
  Server_events.status_idle producer ~session_id:"ses1";
  Server_events.status_busy producer ~session_id:"ses1";
  section "inbox-execution";
  (* streaming direct *)
  Server_events.message_content_updated producer ~session_id:"ses1"
    ~message_id:"m1" ~content:[ j {|{"type":"text","text":"hi"}|}; j {|42|} ];
  Server_events.step_started producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~agent:"build"
    ~model:(model "gpt" "openai" (Some "high"))
    ~credential_id:"cred1" ~snapshot:"snap0" ~started:777L ();
  Server_events.step_started producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~agent:"build"
    ~model:(model "gpt" "openai" None) ~started:778L ();
  Server_events.step_first_token producer ~session_id:"ses1"
    ~assistant_message_id:"am1";
  Server_events.step_streamed producer ~session_id:"ses1"
    ~assistant_message_id:"am1";
  Server_events.step_ended producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~finish:"stop" ~raw_finish:"end_turn"
    ~native:(j {|{"sig":"abc"}|}) ~cost:0.0125
    ~tokens:(j {|{"input":100}|}) ~snapshot:"snap1"
    ~files:[ "a.ts"; "b.ts" ] ();
  Server_events.step_ended producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~finish:"tool-calls" ~cost:0.
    ~tokens:(j {|{}|}) ();
  Server_events.step_failed producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~error:err_full ~finish:"error"
    ~raw_finish:"raw" ~native:(j {|{"x":1}|}) ~cost:1.5
    ~tokens:(j {|{"input":3}|}) ~snapshot:"snap2" ~files:[] ();
  Server_events.step_failed producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~error:(err "e" "m") ();
  Server_events.text_started producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~ordinal:0;
  Server_events.text_delta producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~ordinal:0 ~delta:"hel";
  Server_events.text_ended producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~ordinal:0 ~text:"hello"
    ~native:(j {|{"n":1}|}) ();
  Server_events.reasoning_started producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~ordinal:0 ~native:(j {|{"r":1}|}) ();
  Server_events.reasoning_delta producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~ordinal:0 ~delta:"think";
  Server_events.reasoning_ended producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~ordinal:0 ~text:"thought" ();
  Server_events.tool_input_started producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~id:"t1" ~name:"bash";
  Server_events.tool_input_delta producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~id:"t1" ~delta:"{\"cmd\"";
  Server_events.tool_input_ended producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~id:"t1" ~text:"{\"cmd\":\"ls\"}";
  Server_events.tool_called producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~id:"t1" ~input:(j {|{"cmd":"ls"}|})
    ~executed:true ~native:(j {|{"n":2}|}) ();
  Server_events.tool_progress producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~id:"t1" ~metadata:(j {|{"pct":50}|});
  Server_events.tool_success producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~id:"t1"
    ~content:[ j {|{"type":"text","text":"out"}|} ]
    ~metadata:(j {|{"exit":0}|}) ~executed:false
    ~native:(j {|{"n":3}|}) ();
  Server_events.tool_failed producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~id:"t2" ~error:err_full
    ~content:[ j {|{"type":"text","text":"bad"}|} ]
    ~metadata:(j {|{"exit":1}|}) ~executed:true ();
  Server_events.tool_failed producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~id:"t3" ~error:(err "e" "m")
    ~executed:false ();
  Server_events.retry_scheduled producer ~session_id:"ses1"
    ~assistant_message_id:"am1" ~attempt:2 ~at:9999L ~error:err_full;
  section "streaming";
  (* compaction / usage *)
  Server_events.compaction_started producer ~session_id:"ses1"
    ~reason:"auto" ~input_id:"in9" ();
  Server_events.compaction_started producer ~session_id:"ses1"
    ~reason:"manual" ();
  Server_events.compaction_failed producer ~session_id:"ses1"
    ~reason:"auto" ~input_id:"in9" ~error:err_full ();
  Server_events.compaction_delta producer ~session_id:"ses1" ~text:"sum";
  Server_events.compaction_ended producer ~session_id:"ses1"
    ~summary:"summary" ~reason:"auto"
    ~model:(model "gpt" "openai" None) ~credential_id:"cred1"
    ~native_messages:
      [ Message.Object [ ("role", Message.String "user");
                         ("n", Message.Float 2.5);
                         ("i", Message.Float 100.) ];
        Message.String "plain" ]
    ~cost:0.5 ~tokens ();
  Server_events.compaction_ended producer ~session_id:"ses1"
    ~summary:"bare" ();
  Server_events.usage_updated producer ~session_id:"ses1" ~cost:1.25
    ~tokens:(j {|{"input":10,"output":2}|});
  section "compaction-usage";
  (* permission / form *)
  let request = Permission.make_request "req1" "ses1" "webfetch" in
  let request =
    { request with
      resources = [ "https://x"; "https://y" ];
      save = Some [ "https://x" ];
      source = Some { Permission.message_id = "m1"; id = "t1" };
      message = Some "fetch?";
      metadata = [ ("timeout", "5000"); ("note", "hi") ] }
  in
  Server_events.permission_asked producer request;
  let request2 = Permission.make_request "req2" "ses1" "edit" in
  let request2 =
    { request2 with
      metadata_json =
        Some [ ("count", Message.Float 100.);
               ("ratio", Message.Float 0.25);
               ("nested", Message.Object [ ("a", Message.Int 1) ]) ];
      files = Some (Message.Array [ Message.String "a.ts" ]) }
  in
  Server_events.permission_asked producer request2;
  let request3 = Permission.make_request "req3" "ses1" "bash" in
  Server_events.permission_asked producer request3;
  Server_events.permission_replied producer ~session_id:"ses1"
    ~request_id:"req1" ~reply:Permission.Once;
  Server_events.permission_replied producer ~session_id:"ses1"
    ~request_id:"req2" ~reply:Permission.Always;
  Server_events.permission_replied producer ~session_id:"ses1"
    ~request_id:"req3" ~reply:Permission.Reject;
  let entry : Session_deep.form_entry =
    { form_id = "form1"; session_id = "ses1"; title = "Pick";
      metadata = Some (j {|{"kind":"q"}|});
      fields = [ j {|{"name":"a","type":"string"}|}; j {|{"name":"b"}|} ];
      state = Json.Null }
  in
  Server_events.form_created producer entry;
  Server_events.form_replied producer entry
    [ ("a", Json.String "yes"); ("b", Json.Number "3") ];
  Server_events.form_cancelled producer entry;
  let entry2 = { entry with metadata = None } in
  Server_events.form_created producer entry2;
  section "permission-form";
  (* hooks fire on newest producer *)
  Permission.emit_event (Permission.Asked request3);
  Permission.emit_event
    (Permission.Replied
       { session_id = "ses1"; request_id = "req9"; reply = Permission.Once });
  Session_deep.emit_form_event (Session_deep.Form_created entry);
  Session_deep.emit_form_event
    (Session_deep.Form_replied (entry, [ ("a", Json.Bool true) ]));
  Session_deep.emit_form_event (Session_deep.Form_cancelled entry);
  let producer2 =
    Server_events.create ~directory:"/other" ~project_id:"proj2"
      ~version:"2.0" (Server_sse.bus_with_id "bus1")
  in
  Permission.emit_event (Permission.Asked request3);
  section "hooks";
  (* of_context *)
  let ctx : Server_handlers.context =
    { store = Session_store.make "store0"; directory = "/ctx";
      project_id = "ctxproj"; version = "3.0";
      deep = Session_deep.make_state "deep0" }
  in
  let producer_ctx =
    Server_events.of_context ctx (Server_sse.bus_with_id "bus2")
  in
  Server_events.session_renamed producer_ctx ~session_id:"sesC"
    ~title:"ctx";
  section "of-context";
  (* adapters: compaction *)
  Server_events.publish_compaction_event producer
    (Compaction_exec.Inbox_delivered
       { session_id = "ses1"; inbox_id = "in1" });
  Server_events.publish_compaction_event producer
    (Compaction_exec.Compaction_started
       { session_id = "ses1"; reason = "auto"; input_id = Some "in9" });
  Server_events.publish_compaction_event producer
    (Compaction_exec.Compaction_delta { session_id = "ses1"; text = "d" });
  Server_events.publish_compaction_event producer
    (Compaction_exec.Compaction_ended
       { session_id = "ses1"; reason = "auto"; summary = "s";
         model = Some (model "gpt" "openai" None);
         credential_id = Some "cred1";
         native_messages = Some [ Message.String "x" ];
         cost = Some 0.25; tokens = Some tokens });
  Server_events.publish_compaction_event producer
    (Compaction_exec.Compaction_failed
       { session_id = "ses1"; reason = "auto"; input_id = None;
         error = err_full });
  section "adapter-compaction";
  (* adapters: runner *)
  let inbox : Session_runner.inbox_item =
    { id = "inR"; session_id = "sesR"; text = "hello";
      delivery = Session_runner.Steer; seq = 1; time_created = 555L }
  in
  Server_events.publish_runner_event producer
    (Session_runner.Prompt_admitted inbox);
  Server_events.publish_runner_event producer
    (Session_runner.Prompt_promoted
       { inbox with delivery = Session_runner.Queue });
  Server_events.publish_runner_event producer
    (Session_runner.Step_started
       { session_id = "sesR"; step = 1; attempt = 1 });
  Server_events.publish_runner_event producer ~assistant_message_id:"amR"
    (Session_runner.Retry_scheduled
       { session_id = "sesR"; attempt = 1; delay_ms = 250;
         error = err_full });
  Server_events.publish_runner_event producer
    (Session_runner.Assistant_message
       { session_id = "sesR";
         message =
           { Message.msg_id = "mR";
             content_json =
               Message.Array
                 [ Message.Object
                     [ ("type", Message.String "text");
                       ("text", Message.String "hi");
                       ("n", Message.Float 2.5) ] ] } });
  Server_events.publish_runner_event producer
    (Session_runner.Assistant_message
       { session_id = "sesR";
         message = { Message.msg_id = "mR2"; content_json = Message.String "x" } });
  Server_events.publish_runner_event producer
    (Session_runner.Title_generated { session_id = "sesR"; title = "T" });
  Server_events.publish_runner_event producer
    (Session_runner.Idle
       { session_id = "sesR"; outcome = "succeeded"; error = None });
  Server_events.publish_runner_event producer
    (Session_runner.Idle
       { session_id = "sesR"; outcome = "failed"; error = Some err_full });
  Server_events.publish_runner_event producer
    (Session_runner.Idle
       { session_id = "sesR"; outcome = "failed"; error = None });
  Server_events.publish_runner_event producer
    (Session_runner.Idle
       { session_id = "sesR"; outcome = "interrupted"; error = None });
  Server_events.publish_runner_event producer
    (Session_runner.Idle
       { session_id = "sesR"; outcome = "other"; error = None });
  section "adapter-runner";
  (* adapters: multistep *)
  Server_events.publish_multistep_event producer
    (Runner_multistep.Runner
       (Session_runner.Title_generated
          { session_id = "sesR"; title = "T2" }));
  Server_events.publish_multistep_event producer
    (Runner_multistep.Permission_asked request3);
  Server_events.publish_multistep_event producer
    (Runner_multistep.Compaction_started
       { session_id = "sesR"; reason = "auto" });
  Server_events.publish_multistep_event producer
    (Runner_multistep.Compaction_completed
       { session_id = "sesR"; summary = "done" });
  Server_events.publish_multistep_event producer
    (Runner_multistep.Compaction_skipped { session_id = "sesR" });
  section "adapter-multistep";
  (* turn publisher *)
  let capture_queue : (string option, string) result list ref = ref [] in
  let files_queue :
      (string list option, string) result list ref = ref [] in
  let capture () =
    let outcome =
      match !capture_queue with
      | value :: rest -> capture_queue := rest; value
      | [] -> Ok None
    in
    Host_log.add
      (Printf.sprintf "capture -> %s"
         (match outcome with
          | Ok (Some value) -> value
          | Ok None -> "none"
          | Error _ -> "raise"));
    match outcome with Ok value -> value | Error msg -> failwith msg
  in
  let snapshot_files ~from ~to_ =
    let outcome =
      match !files_queue with
      | value :: rest -> files_queue := rest; value
      | [] -> Ok None
    in
    Host_log.add
      (Printf.sprintf "snapshot_files from=%s to=%s -> %s" from to_
         (match outcome with
          | Ok (Some files) -> String.concat "," files
          | Ok None -> "none"
          | Error _ -> "raise"));
    match outcome with Ok value -> value | Error msg -> failwith msg
  in
  let costs : Session_usage.cost list =
    [ { tier_context_size = None; input = 3.; output = 15.;
        cache_read = 0.3; cache_write = 3.75 } ]
  in
  capture_queue := [ Ok (Some "snapA"); Ok (Some "snapB") ];
  files_queue := [ Ok (Some [ "a.ts" ]) ];
  let turn_a =
    Server_events.turn_publisher producer ~session_id:"sesT"
      ~agent:"build" ~model:(model "gpt" "openai" None)
      ~assistant_message_id:"amT" ~credential_id:"cred1" ~costs
      ~capture_snapshot:capture ~snapshot_files ()
  in
  Server_events.turn_begin turn_a ~inbox_ids:[ "inT" ] ();
  Server_events.turn_step_start turn_a ~index:1;
  Server_events.turn_publish_event turn_a
    (Turn.Text_start
       { id = "tx1"; native = Some [ ("sig", Message.String "s1") ] });
  Server_events.turn_publish_event turn_a
    (Turn.Text_delta { id = "tx1"; text = "hel"; native = None });
  Server_events.turn_publish_event turn_a
    (Turn.Text_delta
       { id = "tx1"; text = "lo";
         native = Some [ ("extra", Message.Int 1) ] });
  Server_events.turn_publish_event turn_a
    (Turn.Reasoning_start
       { id = "rx1"; native = Some [ ("r", Message.Int 1) ] });
  Server_events.turn_publish_event turn_a
    (Turn.Reasoning_delta { id = "rx1"; text = "think"; native = None });
  Server_events.turn_publish_event turn_a
    (Turn.Text_end { id = "tx1"; text = None; native = None });
  Server_events.turn_publish_event turn_a
    (Turn.Reasoning_end
       { id = "rx1"; text = Some "thought"; native = None });
  Server_events.turn_inbox_delivered turn_a [ "inT2" ];
  Server_events.turn_publish_event turn_a
    (Turn.Tool_input_start
       { id = "t1"; name = "bash"; namespace = None;
         providerExecuted = Some true; native = None });
  Server_events.turn_publish_event turn_a
    (Turn.Tool_input_delta
       { id = "t1"; name = "bash"; namespace = None; text = "{\"cmd\":" });
  Server_events.turn_publish_event turn_a
    (Turn.Tool_input_delta
       { id = "t1"; name = "bash"; namespace = None; text = "\"ls\"}" });
  Server_events.turn_publish_event turn_a
    (Turn.Tool_input_end
       { id = "t1"; name = "bash"; namespace = None; native = None });
  Server_events.turn_publish_event turn_a
    (Turn.Tool_call
       { id = "t1"; name = "bash"; namespace = None;
         input = Message.Object [ ("cmd", Message.String "ls") ];
         providerExecuted = Some true;
         native = Some [ ("n", Message.Int 2) ] });
  Server_events.turn_publish_event turn_a
    (Turn.Tool_progress
       { id = "t1";
         metadata = [ ("pct", Message.Int 50); ("keep", Message.String "k") ] });
  Server_events.turn_publish_event turn_a
    (Turn.Tool_result
       { id = "t1"; name = "bash"; namespace = None;
         result =
           Message.Object
             [ ("type", Message.String "text");
               ("value", Message.String "done") ];
         providerExecuted = None; native = None;
         metadata = Some [ ("pct", Message.Int 100) ] });
  Server_events.turn_publish_event turn_a
    (Turn.Tool_call
       { id = "t2"; name = "read"; namespace = None;
         input = Message.String "raw"; providerExecuted = None;
         native = None });
  Server_events.turn_publish_event turn_a
    (Turn.Tool_result
       { id = "t2"; name = "read"; namespace = None;
         result =
           Message.Object
             [ ("type", Message.String "error");
               ( "value",
                 Message.Object
                   [ ( "error",
                       Message.Object
                         [ ("type", Message.String "tool.x");
                           ("message", Message.String "bad") ] ) ] ) ];
         providerExecuted = None; native = None;
         metadata = Some [ ("own", Message.Bool true) ] });
  Server_events.turn_publish_event turn_a
    (Turn.Step_finish
       { index = 1;
         finish =
           { Turn.reason = Turn.Stop; detail = None;
             raw = Some "end_turn" };
         usage =
           Some
             { Turn.empty_usage with
               contextTokens = Some 1000.;
               nonCachedInputTokens = Some 800.;
               cacheReadInputTokens = Some 100.;
               cacheWriteInputTokens = Some 50.;
               outputTokens = Some 200.;
               reasoningTokens = Some 50. };
         native = Some [ ("sig", Message.String "end") ] });
  Server_events.turn_finish turn_a ~outcome:(Ok ());
  Server_events.turn_finish turn_a ~outcome:(Ok ());
  Printf.printf "turn-a assistant=%s\n%!"
    (Server_events.turn_assistant_message_id turn_a);
  section "turn-a";
  (* turn retry / rotation / malformed *)
  let turn_b =
    Server_events.turn_publisher producer ~session_id:"sesT2"
      ~agent:"build" ~model:(model "gpt" "openai" None)
      ~assistant_message_id:"amT2" ()
  in
  Server_events.turn_begin turn_b ();
  Server_events.turn_retry_scheduled turn_b ~attempt:1 ~delay_ms:100
    ~error:err_full ~fresh_assistant:false;
  Server_events.turn_publish_event turn_b
    (Turn.Text_start { id = "tx1"; native = None });
  Server_events.turn_publish_event turn_b
    (Turn.Text_delta { id = "tx1"; text = "part"; native = None });
  Server_events.turn_retry_scheduled turn_b ~attempt:2 ~delay_ms:200
    ~error:(err "retry" "again") ~fresh_assistant:true;
  Printf.printf "turn-b assistant=%s\n%!"
    (Server_events.turn_assistant_message_id turn_b);
  Server_events.turn_step_start turn_b ~index:2;
  Server_events.turn_publish_event turn_b
    (Turn.Text_start { id = "tx2"; native = None });
  Server_events.turn_publish_event turn_b
    (Turn.Text_delta { id = "tx2"; text = "new"; native = None });
  Server_events.turn_publish_event turn_b
    (Turn.Tool_input_error
       { id = "t9"; name = "bash"; namespace = None; raw = "{bad" });
  Server_events.turn_publish_event turn_b
    (Turn.Step_finish
       { index = 2;
         finish =
           { Turn.reason = Turn.Length; detail = None; raw = None };
         usage = None; native = None });
  Server_events.turn_step_start turn_b ~index:3;
  Printf.printf "turn-b assistant2=%s\n%!"
    (Server_events.turn_assistant_message_id turn_b);
  Server_events.turn_finish turn_b
    ~outcome:(Error (err "aborted" "stop"));
  section "turn-b";
  (* turn content-filter *)
  capture_queue := [ Ok (Some "snapC"); Error "capfail" ];
  files_queue := [];
  let turn_c =
    Server_events.turn_publisher producer ~session_id:"sesT3"
      ~agent:"build" ~model:(model "gpt" "openai" None)
      ~assistant_message_id:"amT3" ~capture_snapshot:capture
      ~snapshot_files ()
  in
  Server_events.turn_begin turn_c ();
  Server_events.turn_publish_event turn_c
    (Turn.Tool_input_start
       { id = "t1"; name = "bash"; namespace = None;
         providerExecuted = None; native = None });
  Server_events.turn_publish_event turn_c
    (Turn.Tool_input_delta
       { id = "t1"; name = "bash"; namespace = None; text = "partial" });
  Server_events.turn_publish_event turn_c
    (Turn.Finish
       { finish =
           { Turn.reason = Turn.Content_filter;
             detail = Some "blocked"; raw = Some "cf" };
         usage =
           Some
             { Turn.empty_usage with
               outputTokens = Some 10.;
               cost_usd = Some 2.5;
               cost_source = Some "provider" };
         native = None });
  Server_events.turn_finish turn_c ~outcome:(Ok ());
  section "turn-c";
  (* turn finish error *)
  let turn_d =
    Server_events.turn_publisher producer ~session_id:"sesT4"
      ~agent:"build" ~model:(model "gpt" "openai" None)
      ~assistant_message_id:"amT4" ()
  in
  Server_events.turn_begin turn_d ();
  Server_events.turn_publish_event turn_d
    (Turn.Tool_call
       { id = "t1"; name = "bash"; namespace = None;
         input = Message.Object []; providerExecuted = None;
         native = None });
  Server_events.turn_publish_event turn_d
    (Turn.Tool_input_start
       { id = "t2"; name = "read"; namespace = None;
         providerExecuted = None; native = None });
  Server_events.turn_publish_event turn_d
    (Turn.Tool_input_delta
       { id = "t2"; name = "read"; namespace = None; text = "x" });
  Server_events.turn_finish turn_d ~outcome:(Error err_full);
  section "turn-d";
  (* turn invalid / duplicate events *)
  let turn_e =
    Server_events.turn_publisher producer ~session_id:"sesT5"
      ~agent:"build" ~model:(model "gpt" "openai" None)
      ~assistant_message_id:"amT5" ()
  in
  Server_events.turn_begin turn_e ();
  Server_events.turn_publish_event turn_e
    (Turn.Text_delta { id = "nope"; text = "x"; native = None });
  Server_events.turn_publish_event turn_e
    (Turn.Text_end { id = "nope"; text = None; native = None });
  Server_events.turn_publish_event turn_e
    (Turn.Text_start { id = "tx1"; native = None });
  Server_events.turn_publish_event turn_e
    (Turn.Text_start { id = "tx1"; native = None });
  Server_events.turn_publish_event turn_e
    (Turn.Text_delta { id = "tx1"; text = "hi"; native = None });
  Server_events.turn_publish_event turn_e
    (Turn.Tool_progress { id = "nope"; metadata = [] });
  Server_events.turn_publish_event turn_e
    (Turn.Tool_call
       { id = "t1"; name = "bash"; namespace = None;
         input = Message.Object []; providerExecuted = None;
         native = None });
  Server_events.turn_publish_event turn_e
    (Turn.Tool_call
       { id = "t1"; name = "bash"; namespace = None;
         input = Message.Object []; providerExecuted = None;
         native = None });
  Server_events.turn_publish_event turn_e
    (Turn.Tool_result
       { id = "t1"; name = "bash"; namespace = None;
         result =
           Message.Object
             [ ("type", Message.String "content");
               ( "value",
                 Message.Array
                   [ Message.Object
                       [ ("type", Message.String "text");
                         ("text", Message.String "out") ];
                     Message.Int 42 ] ) ];
         providerExecuted = Some true; native = None;
         metadata = None });
  Server_events.turn_publish_event turn_e
    (Turn.Tool_result
       { id = "t1"; name = "bash"; namespace = None;
         result =
           Message.Object
             [ ("type", Message.String "text");
               ("value", Message.String "again") ];
         providerExecuted = None; native = None; metadata = None });
  Server_events.turn_publish_event turn_e
    (Turn.Compaction
       { provider = "p"; id = None; representation = Turn.Summary None });
  Server_events.turn_publish_event turn_e (Turn.Raw Message.Null);
  Server_events.turn_publish_event turn_e (Turn.Step_start { index = 1 });
  Server_events.turn_finish turn_e ~outcome:(Ok ());
  section "turn-e";
  (* handler wrapper *)
  let route operation : Protocol.route =
    { group = ""; method_ = ""; operation; path = "";
      experimental = false }
  in
  let request body : Http_server.request =
    { method_ = "POST"; path = "/x"; query = []; headers = []; body }
  in
  let response status body : Http_server.response =
    { status; headers = []; body }
  in
  let run_handler label operation body params =
    let result =
      Server_events.handler ctx producer (request body)
        (route operation) params
    in
    Printf.printf "handler %s -> %s\n%!" label
      (match result with
       | None -> "none"
       | Some r -> string_of_int r.Http_server.status)
  in
  let ses_h = Session.make "sesH1" in
  Worktree.script_slugs [ "slug-h" ];
  Session_store.script_gets [ None; Some ses_h ];
  Server_handlers.script_handlers
    [ Some (response 201 {|{"data":{"id":"sesH1"}}|}) ];
  run_handler "create" "session.create" {|{"id":"sesH1"}|} [];
  Session_store.script_gets [ Some ses_h ];
  Server_handlers.script_handlers
    [ Some (response 201 {|{"data":{"id":"sesH1"}}|}) ];
  run_handler "create-existing" "session.create" {|{"id":"sesH1"}|} [];
  Server_handlers.script_handlers [ Some (response 201 {|{}|}) ];
  run_handler "create-nodata" "session.create" {|{}|} [];
  Session_store.script_gets [ Some ses_h ];
  Server_handlers.script_handlers [ Some (response 200 {|{}|}) ];
  run_handler "remove" "session.remove" {|{}|}
    [ ("sessionID", "sesH1") ];
  let ses_arch = Session.make "sesH1" in
  ses_arch.time_archived <- Some 123L;
  Session_store.script_gets [ Some ses_h; Some ses_arch ];
  Server_handlers.script_handlers [ Some (response 200 {|{}|}) ];
  run_handler "update" "session.update"
    {|{"title":"T","metadata":{"k":1},"permissions":[{"a":1}]}|}
    [ ("sessionID", "sesH1") ];
  Session_store.script_gets [ Some ses_arch; Some ses_h ];
  Server_handlers.script_handlers [ Some (response 200 {|{}|}) ];
  run_handler "update-unarchive" "session.update"
    {|{"title":"","metadata":"x","permissions":{}}|}
    [ ("sessionID", "sesH1") ];
  let ses_agent = Session.make "sesH1" in
  ses_agent.agent <- Some "build";
  let ses_agent2 = Session.make "sesH1" in
  ses_agent2.agent <- Some "plan";
  Session_store.script_gets [ Some ses_agent; Some ses_agent2 ];
  Server_handlers.script_handlers [ Some (response 200 {|{}|}) ];
  run_handler "switch-agent" "session.switchAgent" {|{}|}
    [ ("sessionID", "sesH1") ];
  Session_store.script_gets [ Some ses_agent2; Some ses_agent2 ];
  Server_handlers.script_handlers [ Some (response 200 {|{}|}) ];
  run_handler "switch-agent-same" "session.switchAgent" {|{}|}
    [ ("sessionID", "sesH1") ];
  let ses_model = Session.make "sesH1" in
  ses_model.model <- Some (model "gpt" "openai" None);
  let ses_model2 = Session.make "sesH1" in
  ses_model2.model <- Some (model "claude" "anthropic" None);
  Session_store.script_gets [ Some ses_model; Some ses_model2 ];
  Server_handlers.script_handlers [ Some (response 200 {|{}|}) ];
  run_handler "switch-model" "session.switchModel" {|{}|}
    [ ("sessionID", "sesH1") ];
  let ses_revert = Session.make "sesH1" in
  ses_revert.revert <- Some { Session.messageID = "m0" };
  Session_store.script_gets [ Some ses_revert ];
  Server_handlers.script_handlers
    [ Some (response 200 {|{"data":{"messageID":"m1"}}|}) ];
  run_handler "revert-stage" "session.revert.stage" {|{}|}
    [ ("sessionID", "sesH1") ];
  Session_store.script_gets [ Some ses_revert ];
  Server_handlers.script_handlers [ Some (response 200 {|{}|}) ];
  run_handler "revert-clear" "session.revert.clear" {|{}|}
    [ ("sessionID", "sesH1") ];
  Session_store.script_gets [ Some ses_h ];
  Server_handlers.script_handlers [ Some (response 200 {|{}|}) ];
  run_handler "revert-clear-none" "session.revert.clear" {|{}|}
    [ ("sessionID", "sesH1") ];
  Session_store.script_gets [ Some ses_revert ];
  Server_handlers.script_handlers [ Some (response 200 {|{}|}) ];
  run_handler "revert-commit" "session.revert.commit" {|{}|}
    [ ("sessionID", "sesH1") ];
  Session_store.script_gets [ Some ses_h ];
  Server_handlers.script_handlers [ Some (response 200 {|{}|}) ];
  run_handler "revert-commit-none" "session.revert.commit" {|{}|}
    [ ("sessionID", "sesH1") ];
  section "handler-a";
  (* handler admission *)
  ctx.deep.inbox := [];
  Session_store.script_gets [ Some ses_revert; Some ses_h; Some ses_h ];
  Server_handlers.script_handlers
    [ Some
        (response 200
           {|{"data":{"id":"inH","type":"user","payload":{"text":"hi"},"delivery":"steer"}}|}) ];
  run_handler "prompt" "session.prompt" {|{"id":"inH"}|}
    [ ("sessionID", "sesH1") ];
  Server_events.inbox_enqueued producer ~location:true
    ~session_id:"sesH1" ~inbox_id:"inSeen"
    ~item:(j {|{"type":"user","payload":{"text":"x"},"delivery":"steer"}|});
  Session_store.script_gets [ Some ses_h; Some ses_h ];
  Server_handlers.script_handlers
    [ Some
        (response 200
           {|{"data":{"id":"inSeen","type":"user","payload":{"text":"x"},"delivery":"steer"}}|}) ];
  run_handler "prompt-seen" "session.prompt" {|{"id":"inSeen"}|}
    [ ("sessionID", "sesH1") ];
  Session_store.script_gets [ Some ses_h; Some ses_h ];
  Server_handlers.script_handlers
    [ Some
        (response 200
           {|{"data":{"id":"inS","type":"synthetic","payload":{"text":"s"},"delivery":"queue"}}|}) ];
  run_handler "synthetic" "session.synthetic" {|{"id":"inS"}|}
    [ ("sessionID", "sesH1") ];
  ctx.deep.inbox :=
    [ { Session_deep.id = "inC0"; session_id = "sesH1";
        kind = "compaction"; payload = Json.Null; delivery = "queue";
        time_created = 0L; admitted_after = 0; enqueued_seq = 0;
        wake_on_restart = false } ];
  Session_store.script_gets [ Some ses_h ];
  Server_handlers.script_handlers
    [ Some
        (response 200
           {|{"data":{"id":"inC","type":"compaction","payload":{},"delivery":"queue"}}|}) ];
  run_handler "compact-pending" "session.compact" {|{}|}
    [ ("sessionID", "sesH1") ];
  ctx.deep.inbox := [];
  Session_store.script_gets [ Some ses_h; Some ses_h ];
  Server_handlers.script_handlers
    [ Some
        (response 200
           {|{"data":{"id":"inC","type":"compaction","payload":{},"delivery":"queue"}}|}) ];
  run_handler "compact" "session.compact" {|{"id":"inC"}|}
    [ ("sessionID", "sesH1") ];
  let ses_msg = Session.make "sesH1" in
  ses_msg.messages_rev <-
    [ { Message.msg_id = "inDup"; content_json = Message.Null } ];
  Session_store.script_gets [ Some ses_h; Some ses_msg ];
  Server_handlers.script_handlers
    [ Some
        (response 200
           {|{"data":{"id":"inDup","type":"user","payload":{},"delivery":"steer"}}|}) ];
  run_handler "prompt-dup-message" "session.prompt" {|{"id":"inDup"}|}
    [ ("sessionID", "sesH1") ];
  Session_store.script_gets [ Some ses_h ];
  Server_handlers.script_handlers [ Some (response 500 {|{}|}) ];
  run_handler "remove-500" "session.remove" {|{}|}
    [ ("sessionID", "sesH1") ];
  Session_store.script_gets [ Some ses_h ];
  Server_handlers.script_handlers [ None ];
  run_handler "remove-none" "session.remove" {|{}|}
    [ ("sessionID", "sesH1") ];
  section "handler-b";
  (* enqueued_seen overflow *)
  for i = 0 to 1029 do
    Server_events.inbox_enqueued producer2 ~location:false
      ~session_id:"sesO"
      ~inbox_id:(Printf.sprintf "in%d" i)
      ~item:(j {|{"type":"user","payload":{},"delivery":"queue"}|})
  done;
  Printf.printf "overflow log lines=%d\n%!"
    (List.length (Host_log.drain ()));
  ctx.deep.inbox := [];
  Session_store.script_gets [ Some ses_h; Some ses_h ];
  Server_handlers.script_handlers
    [ Some
        (response 200
           {|{"data":{"id":"in1029","type":"user","payload":{},"delivery":"queue"}}|}) ];
  let result =
    Server_events.handler ctx producer2 (request {|{"id":"in1029"}|})
      (route "session.prompt") [ ("sessionID", "sesO") ]
  in
  Printf.printf "overflow seen-late -> %s\n%!"
    (match result with None -> "none" | Some r -> string_of_int r.status);
  Session_store.script_gets [ Some ses_h; Some ses_h ];
  Server_handlers.script_handlers
    [ Some
        (response 200
           {|{"data":{"id":"in0","type":"user","payload":{},"delivery":"queue"}}|}) ];
  let result =
    Server_events.handler ctx producer2 (request {|{"id":"in0"}|})
      (route "session.prompt") [ ("sessionID", "sesO") ]
  in
  Printf.printf "overflow seen-early -> %s\n%!"
    (match result with None -> "none" | Some r -> string_of_int r.status);
  section "overflow";
  (* connection / log connection *)
  let read_fd, write_fd = Unix.pipe () in
  Unix.set_nonblock read_fd;
  Unix.set_nonblock write_fd;
  Server_sse.script_subs [ "subC" ];
  let sub = Server_sse.subscribe (Server_sse.bus_with_id "bus0") () in
  let conn : Server_events.connection =
    { fd = write_fd; sub; out = ""; out_offset = 0;
      next_heartbeat = 0.; done_ = false }
  in
  Server_events.queue_out conn "hello";
  Server_events.flush conn;
  Printf.printf "conn after flush offset=%d done=%b\n%!"
    conn.out_offset conn.done_;
  Server_events.queue_out conn " world";
  Printf.printf "conn out=%s offset=%d\n%!" (Host_log.esc conn.out)
    conn.out_offset;
  Server_sse.script_poll [ Some (Ok "frame1"); None ];
  Server_events.pump conn;
  Printf.printf "conn after pump out=%s\n%!" (Host_log.esc conn.out);
  Server_events.flush conn;
  Printf.printf "conn after flush2 offset=%d len=%d\n%!"
    conn.out_offset (String.length conn.out);
  Server_sse.script_poll
    [ Some (Error (Server_sse.Subscriber_overflow { capacity = 1 })) ];
  Server_events.pump conn;
  Printf.printf "conn after error done=%b\n%!" conn.done_;
  let gone_a, gone_b =
    Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0
  in
  Unix.set_nonblock gone_a;
  Printf.printf "gone eagain=%b\n%!"
    (Server_events.client_gone_fd gone_a);
  ignore (Unix.write gone_b (Bytes.of_string "x") 0 1);
  Printf.printf "gone data=%b\n%!"
    (Server_events.client_gone_fd gone_a);
  Unix.close gone_a;
  Unix.close gone_b;
  section "connection";
  let log_read, log_write = Unix.pipe () in
  Unix.set_nonblock log_write;
  let log_conn : Server_events.log_connection =
    { fd = log_write; session_id = "sesL"; cursor = 0; out = "";
      out_offset = 0; done_ = false }
  in
  Server_events.log_queue log_conn "head";
  Server_events.log_flush log_conn;
  Printf.printf "log after flush offset=%d\n%!" log_conn.out_offset;
  Server_gap.script_dbs [ None ];
  Server_events.log_poll log_conn;
  Printf.printf "log after nodb cursor=%d offset=%d\n%!"
    log_conn.cursor log_conn.out_offset;
  let durable seq : Sqlite_store.durable_event =
    { event_id = Printf.sprintf "d%d" seq; aggregate_id = "sesL";
      seq; created = 0L; type_ = "session.renamed"; data = Json.Null }
  in
  Server_gap.script_dbs [ Some { Sqlite_store.db_id = "db0" } ];
  Sqlite_store.script_reads [ [ durable 1; durable 2 ] ];
  Server_handlers.script_frames [ "frame-a"; "frame-b" ];
  Server_events.log_poll log_conn;
  Printf.printf "log after poll cursor=%d out=%s offset=%d\n%!"
    log_conn.cursor (Host_log.esc log_conn.out) log_conn.out_offset;
  ignore log_read;
  section "log-connection";
  (* serve loop, no connections *)
  Server_gap.script_drains
    [ [ ("session.renamed",
         j {|{"sessionID":"sesS","title":"reg"}|}, Some "reg1");
        ("custom.reg", j {|{"x":1}|}, None) ];
      [] ];
  let serve_a, serve_b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let stop_calls = ref 0 in
  Server_events.serve_fd ~should_stop:(fun () ->
      incr stop_calls; !stop_calls > 1)
    ~ctx producer serve_a;
  ignore serve_b;
  section "serve-fd";
  let listen_a, listen_b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Http_server.script_listens [ listen_a ];
  Server_events.serve ~should_stop:(fun () -> true) ~ctx producer
    ~host:"localhost" ~port:1234 ();
  ignore listen_b;
  section "serve"
