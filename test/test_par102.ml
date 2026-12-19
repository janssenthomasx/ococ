(* par102 session.inbox.enqueued event shape, differential vs
   original v2.5.1 (fresh HOME, dual serve, SSE /api/event):
   - data is {inboxID, sessionID, item} in that order for every
     admission source: prompt (resume true/false, steer/queue),
     synthetic (resume true/false, steer/queue), compact, and
     the shell synthetic notification (par100);
   - item is only {type, payload, delivery} for user/compaction
     and {type, delivery, payload} for synthetic -- never the
     full inbox row {id, sessionID, time, ...} the admission
     responses return;
   - compact admission publishes enqueued (ours published none);
     a repeat compact returning the pending item publishes no
     second enqueued.
   This test pins the shape at the producer, the runner adapter,
   the handler-wrapper fallback, and the admission-hook path. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par102: " ^ name)

let keys_of = function
  | Json.Object fields -> List.map fst fields
  | _ -> failwith "par102: expected object"

let field name json = Json.find name json

let string_field name json =
  match field name json with Some (Json.String s) -> s | _ -> ""

let drain sub =
  let rec go acc =
    match Server_sse.poll sub with
    | Some (Ok frame) -> go (frame :: acc)
    | _ -> List.rev acc
  in
  go []

let events_of frames =
  List.map
    (fun frame ->
      let body = String.sub frame 6 (String.length frame - 8) in
      match Json.parse body with
      | Ok json -> json
      | Error e -> failwith (Json.error_to_string e))
    frames

let enqueued_data events =
  List.filter_map
    (fun event ->
      if string_field "type" event = "session.inbox.enqueued" then
        field "data" event
      else None)
    events

let check_shape label data ~item_type ~item_keys =
  check (label ^ " data keys")
    (keys_of data = [ "inboxID"; "sessionID"; "item" ]);
  check (label ^ " inboxID prefix")
    (String.length (string_field "inboxID" data) > 4);
  match field "item" data with
  | Some item ->
      check (label ^ " item keys") (keys_of item = item_keys);
      check (label ^ " item type") (string_field "type" item = item_type)
  | None -> failwith ("par102: " ^ label ^ " item missing")

let full_row ~id ~kind ~payload ~delivery =
  Json.Object
    [
      ("id", Json.String id);
      ("sessionID", Json.String "ses_1");
      ("time", Json.Object [ ("created", Json.Number "123") ]);
      ("type", Json.String kind);
      ("payload", payload);
      ("delivery", Json.String delivery);
    ]

let request_of method_ path ?(body = "") () =
  match
    Http_server.parse_request
      (Printf.sprintf
         "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
         method_ path (String.length body) body)
  with
  | Ok request -> request
  | Error message -> failwith message

let () =
  (* --- producer normalization, one row per kind --- *)
  let bus = Server_sse.create_bus () in
  let producer =
    Server_events.create ~directory:"/work" ~project_id:"proj_1"
      ~version:"2.5.1" bus
  in
  let sub = Server_sse.subscribe bus () in
  Server_events.inbox_enqueued producer ~location:true ~session_id:"ses_1"
    ~inbox_id:"msg_user1"
    ~item:
      (full_row ~id:"msg_user1" ~kind:"user"
         ~payload:(Json.Object [ ("text", Json.String "hi") ])
         ~delivery:"queue");
  Server_events.inbox_enqueued producer ~location:true ~session_id:"ses_1"
    ~inbox_id:"msg_syn1"
    ~item:
      (full_row ~id:"msg_syn1" ~kind:"synthetic"
         ~payload:
           (Json.Object
              [
                ("text", Json.String "note");
                ("description", Json.String "desc");
                ("metadata", Json.Object [ ("m", Json.Number "1") ]);
              ])
         ~delivery:"steer");
  Server_events.inbox_enqueued producer ~location:true ~session_id:"ses_1"
    ~inbox_id:"msg_cmp1"
    ~item:
      (full_row ~id:"msg_cmp1" ~kind:"compaction"
         ~payload:(Json.Object []) ~delivery:"steer");
  (* runner adapter (Prompt_admitted) *)
  Server_events.publish_runner_event producer
    (Session_runner.Prompt_admitted
       {
         Session_runner.id = "msg_run1";
         session_id = "ses_1";
         text = "do it";
         delivery = Session_runner.Steer;
         seq = 1;
         time_created = 42L;
       });
  (match enqueued_data (events_of (drain sub)) with
   | [ user; synthetic; compaction; runner ] ->
       check_shape "producer user" user ~item_type:"user"
         ~item_keys:[ "type"; "payload"; "delivery" ];
       check_shape "producer synthetic" synthetic ~item_type:"synthetic"
         ~item_keys:[ "type"; "delivery"; "payload" ];
       check_shape "producer compaction" compaction
         ~item_type:"compaction"
         ~item_keys:[ "type"; "payload"; "delivery" ];
       check_shape "runner user" runner ~item_type:"user"
         ~item_keys:[ "type"; "payload"; "delivery" ];
       (match field "item" user with
        | Some item ->
            check "producer user payload"
              (field "payload" item
              = Some (Json.Object [ ("text", Json.String "hi") ]));
            check "producer user delivery"
              (string_field "delivery" item = "queue")
        | None -> failwith "par102: user item missing")
   | _ -> failwith "par102: producer enqueued count");
  Server_sse.close bus sub;

  (* --- handler wrapper fallback (no admission hook wired) --- *)
  let store = Session_store.create_store () in
  let ctx =
    Server_handlers.make_context ~directory:"/work" ~project_id:"proj_1"
      ~version:"2.5.1" store
  in
  let bus2 = Server_sse.create_bus () in
  let producer2 = Server_events.of_context ctx bus2 in
  let sub2 = Server_sse.subscribe bus2 () in
  let call2 method_ path ?(body = "") () =
    Http_server.handle ~handler:(Server_events.handler ctx producer2)
      (request_of method_ path ~body ())
  in
  let created =
    call2 "POST" "/api/session" ~body:{|{"id":"ses_2","title":"t"}|} ()
  in
  check "wrapper create" (created.status < 300);
  let prompt =
    call2 "POST" "/api/session/ses_2/prompt"
      ~body:{|{"text":"hello","resume":false,"delivery":"queue","metadata":{"k":"v"}}|}
      ()
  in
  check "wrapper prompt" (prompt.status < 300);
  let synthetic =
    call2 "POST" "/api/session/ses_2/synthetic"
      ~body:{|{"text":"note","description":"desc","resume":false,"metadata":{"m":1}}|}
      ()
  in
  check "wrapper synthetic" (synthetic.status < 300);
  let compact = call2 "POST" "/api/session/ses_2/compact" ~body:"{}" () in
  check "wrapper compact" (compact.status < 300);
  let compact_again =
    call2 "POST" "/api/session/ses_2/compact" ~body:"{}" ()
  in
  check "wrapper compact again" (compact_again.status < 300);
  (match enqueued_data (events_of (drain sub2)) with
   | [ user; synthetic; compaction ] ->
       check_shape "wrapper user" user ~item_type:"user"
         ~item_keys:[ "type"; "payload"; "delivery" ];
       check_shape "wrapper synthetic" synthetic ~item_type:"synthetic"
         ~item_keys:[ "type"; "delivery"; "payload" ];
       check_shape "wrapper compaction" compaction
         ~item_type:"compaction"
         ~item_keys:[ "type"; "payload"; "delivery" ];
       (match field "item" compaction with
        | Some item ->
            check "wrapper compaction payload"
              (field "payload" item = Some (Json.Object []))
        | None -> failwith "par102: compaction item missing")
   | events ->
       failwith
         (Printf.sprintf "par102: wrapper enqueued count %d"
            (List.length events)));
  Server_sse.close bus2 sub2;

  (* --- admission hook path (cli wiring): hook publishes, the
         wrapper must not publish a second copy --- *)
  let store3 = Session_store.create_store () in
  let bus3 = Server_sse.create_bus () in
  let producer3 =
    Server_events.create ~directory:"/work" ~project_id:"proj_1"
      ~version:"2.5.1" bus3
  in
  let ctx3 =
    Server_handlers.make_context ~directory:"/work" ~project_id:"proj_1"
      ~version:"2.5.1"
      ~on_inbox_enqueued:(fun ~session_id ~inbox_id ~item ~location ->
        Server_events.inbox_enqueued producer3 ~location ~session_id ~inbox_id ~item)
      store3
  in
  let sub3 = Server_sse.subscribe bus3 () in
  let call3 method_ path ?(body = "") () =
    Http_server.handle ~handler:(Server_events.handler ctx3 producer3)
      (request_of method_ path ~body ())
  in
  let created =
    call3 "POST" "/api/session" ~body:{|{"id":"ses_3","title":"t"}|} ()
  in
  check "hook create" (created.status < 300);
  let prompt_resume =
    call3 "POST" "/api/session/ses_3/prompt" ~body:{|{"text":"go"}|} ()
  in
  check "hook prompt resume" (prompt_resume.status < 300);
  let prompt_admit =
    call3 "POST" "/api/session/ses_3/prompt"
      ~body:{|{"text":"later","resume":false}|} ()
  in
  check "hook prompt admit" (prompt_admit.status < 300);
  let synthetic_resume =
    call3 "POST" "/api/session/ses_3/synthetic" ~body:{|{"text":"note"}|} ()
  in
  check "hook synthetic resume" (synthetic_resume.status < 300);
  let compact = call3 "POST" "/api/session/ses_3/compact" ~body:"{}" () in
  check "hook compact" (compact.status < 300);
  let compact_again =
    call3 "POST" "/api/session/ses_3/compact" ~body:"{}" ()
  in
  check "hook compact again" (compact_again.status < 300);
  (match enqueued_data (events_of (drain sub3)) with
   | [ user_resume; user_admit; synthetic; compaction ] ->
       check_shape "hook user resume" user_resume ~item_type:"user"
         ~item_keys:[ "type"; "payload"; "delivery" ];
       check_shape "hook user admit" user_admit ~item_type:"user"
         ~item_keys:[ "type"; "payload"; "delivery" ];
       check_shape "hook synthetic" synthetic ~item_type:"synthetic"
         ~item_keys:[ "type"; "delivery"; "payload" ];
       check_shape "hook compaction" compaction ~item_type:"compaction"
         ~item_keys:[ "type"; "payload"; "delivery" ]
   | events ->
       failwith
         (Printf.sprintf "par102: hook enqueued count %d"
            (List.length events)));
  Server_sse.close bus3 sub3;

  (* --- shell synthetic notification (par100 queue path) --- *)
  let dir = Filename.temp_file "par102" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let store4 = Session_store.create_store () in
  let ctx4 =
    Server_handlers.make_context ~directory:dir ~project_id:"proj_1"
      ~version:"2.5.1" store4
  in
  let call4 method_ path ?(body = "") () =
    Http_server.handle ~handler:(Server_handlers.handler ctx4)
      (request_of method_ path ~body ())
  in
  let created =
    call4 "POST" "/api/session" ~body:{|{"id":"ses_4","title":"t"}|} ()
  in
  check "shell create" (created.status < 300);
  ignore (Server_gap.drain_events_with_id Server_gap.default_state);
  let shell =
    call4 "POST" "/api/session/ses_4/shell"
      ~body:{|{"command":"echo shell-hi"}|} ()
  in
  check "shell 204" (shell.status = 204);
  let queued = Server_gap.drain_events_with_id Server_gap.default_state in
  (match
     List.filter_map
       (fun (type_, data, _) ->
         if type_ = "session.inbox.enqueued" then Some data else None)
       queued
   with
   | [ data ] ->
       check_shape "shell synthetic" data ~item_type:"synthetic"
         ~item_keys:[ "type"; "delivery"; "payload" ]
   | _ -> failwith "par102: shell enqueued count");
  print_endline "par102 ok"
