(* Session deep handlers: fork/move/compact/revert/form/inbox
   against handlers/session.ts semantics. *)

open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let store = Session_store.create_store ()

let ctx =
  Server_handlers.make_context ~directory:"/tmp" ~project_id:"proj_1"
    ~version:"2.5.1" store

let call method_ path ?(body = "") () =
  let request =
    match
      Http_server.parse_request
        (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
           method_ path (String.length body) body)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  Http_server.handle ~handler:(Server_handlers.handler ctx) request

let json_of response =
  match Json.parse response.Http_server.body with
  | Ok value -> value
  | Error e -> failwith (Json.error_to_string e)

let field name json = Json.find name json
let data response = Option.get (field "data" (json_of response))
let str name json =
  match field name json with Some (Json.String s) -> s | _ -> ""

let () =
  (* seed a session with two user messages and a settled assistant *)
  ignore
    (call "POST" "/api/session"
       ~body:{|{"id":"ses_1","title":"hello","agent":"build"}|} ());
  let p1 =
    call "POST" "/api/session/ses_1/prompt"
      ~body:{|{"id":"msg_a","text":"first"}|} ()
  in
  assert_eq "prompt status" "200" (string_of_int p1.status);
  let session = Option.get (Session_store.get store "ses_1") in
  let assistant =
    Message.Assistant
      {
        base = Message.base ();
        agent = "build";
        model = { Message.id = "m"; providerID = "p"; variant = None };
        credentialID = None;
        content = [ Message.Text { text = "reply"; native = None } ];
        finish = Some "stop";
        rawFinish = None;
        cost = None;
        tokens = None;
        error = None;
        time_first_token = None;
        time_streamed = None;
        snapshot = None;
        native = None;
        retry = None;
        time_completed = Some (Message.now_ms ());
      }
  in
  ignore (Session.add_message session assistant);
  ignore
    (call "POST" "/api/session/ses_1/prompt"
       ~body:{|{"id":"msg_b","text":"second"}|} ());

  (* fork full history *)
  let forked = call "POST" "/api/session/ses_1/fork" ~body:"{}" () in
  assert_eq "fork status" "200" (string_of_int forked.status);
  let fork_info = data forked in
  let fork_id = str "id" fork_info in
  assert_true "fork new id" (fork_id <> "ses_1" && fork_id <> "");
  assert_eq "fork title" "hello (fork #1)" (str "title" fork_info);
  assert_true "fork no parent" (field "parentID" fork_info = None);
  let fork_field = Option.get (field "fork" fork_info) in
  assert_eq "fork source" "ses_1" (str "sessionID" fork_field);
  let boundary = Option.get (field "boundary" fork_field) in
  assert_eq "fork boundary type" "through" (str "type" boundary);
  assert_eq "fork boundary id" "msg_b" (str "messageID" boundary);
  let fork_session = Option.get (Session_store.get store fork_id) in
  assert_eq "fork copied count" "3"
    (string_of_int (Session.count fork_session));
  assert_true "fork copied new ids"
    (List.for_all
       (fun m -> Message.id m <> "msg_a" && Message.id m <> "msg_b")
       (Session.history fork_session));

  (* fork before a message copies only earlier settled history *)
  let forked2 =
    call "POST" "/api/session/ses_1/fork" ~body:{|{"before":"msg_b"}|} ()
  in
  let fork2_info = data forked2 in
  let boundary2 =
    Option.get (field "boundary" (Option.get (field "fork" fork2_info)))
  in
  assert_eq "fork before type" "before" (str "type" boundary2);
  let fork2_session =
    Option.get (Session_store.get store (str "id" fork2_info))
  in
  assert_eq "fork before count" "2"
    (string_of_int (Session.count fork2_session));
  assert_eq "fork of fork title" "hello (fork #1)" (str "title" fork2_info);

  (* fork errors *)
  let fork_missing_msg =
    call "POST" "/api/session/ses_1/fork" ~body:{|{"before":"msg_nope"}|} ()
  in
  assert_eq "fork missing message status" "404"
    (string_of_int fork_missing_msg.status);
  assert_eq "fork missing message tag" "MessageNotFoundError"
    (str "_tag" (json_of fork_missing_msg));
  ignore (call "POST" "/api/session" ~body:{|{"id":"ses_empty"}|} ());
  let fork_empty = call "POST" "/api/session/ses_empty/fork" ~body:"{}" () in
  assert_eq "fork empty status" "400" (string_of_int fork_empty.status);
  assert_eq "fork empty kind" "empty_session"
    (str "kind" (json_of fork_empty));
  assert_eq "fork empty message" "Cannot fork empty session: ses_empty"
    (str "message" (json_of fork_empty));
  let fork_no_session =
    call "POST" "/api/session/ses_nope/fork" ~body:"{}" ()
  in
  assert_eq "fork missing session" "404"
    (string_of_int fork_no_session.status);

  (* inbox: resume=false prompt stays pending *)
  let pending_prompt =
    call "POST" "/api/session/ses_1/prompt"
      ~body:{|{"id":"msg_c","text":"later","resume":false,"delivery":"queue"}|}
      ()
  in
  assert_eq "pending prompt status" "200"
    (string_of_int pending_prompt.status);
  let inbox = data (call "GET" "/api/session/ses_1/inbox" ()) in
  (match inbox with
   | Json.Array [ item ] ->
       assert_eq "inbox item id" "msg_c" (str "id" item);
       assert_eq "inbox item type" "user" (str "type" item);
       assert_eq "inbox item delivery" "queue" (str "delivery" item)
   | _ -> failwith "inbox shape");
  let inbox_missing = call "GET" "/api/session/ses_nope/inbox" () in
  assert_eq "inbox missing session" "404"
    (string_of_int inbox_missing.status);

  (* inbox update: change delivery, same-mode conflicts *)
  let updated =
    call "PATCH" "/api/session/ses_1/inbox/msg_c"
      ~body:{|{"delivery":"steer"}|} ()
  in
  assert_eq "inbox update status" "204" (string_of_int updated.status);
  let same =
    call "PATCH" "/api/session/ses_1/inbox/msg_c"
      ~body:{|{"delivery":"steer"}|} ()
  in
  assert_eq "inbox same delivery conflict" "409" (string_of_int same.status);
  assert_eq "inbox conflict message"
    "Pending input cannot change to steer: msg_c"
    (str "message" (json_of same));
  let update_missing =
    call "PATCH" "/api/session/ses_1/inbox/msg_nope"
      ~body:{|{"delivery":"queue"}|} ()
  in
  assert_eq "inbox update missing conflict" "409"
    (string_of_int update_missing.status);

  (* inbox cancel: own item removed, unavailable is a no-op *)
  let cancelled = call "DELETE" "/api/session/ses_1/inbox/msg_c" () in
  assert_eq "inbox cancel status" "204" (string_of_int cancelled.status);
  (match data (call "GET" "/api/session/ses_1/inbox" ()) with
   | Json.Array [] -> ()
   | _ -> failwith "inbox not empty after cancel");
  let cancel_again = call "DELETE" "/api/session/ses_1/inbox/msg_c" () in
  assert_eq "inbox cancel unavailable noop" "204"
    (string_of_int cancel_again.status);
  let cancel_no_session =
    call "DELETE" "/api/session/ses_nope/inbox/msg_c" ()
  in
  assert_eq "inbox cancel missing session" "404"
    (string_of_int cancel_no_session.status);

  (* compact: admit, dedupe pending, id conflict *)
  let compact =
    call "POST" "/api/session/ses_1/compact" ~body:{|{"id":"msg_k"}|} ()
  in
  assert_eq "compact status" "200" (string_of_int compact.status);
  let compact_item = data compact in
  assert_eq "compact type" "compaction" (str "type" compact_item);
  assert_eq "compact delivery" "steer" (str "delivery" compact_item);
  let compact_again =
    call "POST" "/api/session/ses_1/compact" ~body:{|{"id":"msg_k2"}|} ()
  in
  assert_eq "compact dedupe pending" "msg_k" (str "id" (data compact_again));
  let compact_conflict =
    call "POST" "/api/session/ses_empty/compact" ~body:{|{"id":"msg_k"}|} ()
  in
  assert_eq "compact cross-session conflict" "409"
    (string_of_int compact_conflict.status);
  assert_true "compact conflict message"
    (String.length (str "message" (json_of compact_conflict)) > 0);
  let compact_history_id =
    call "POST" "/api/session/ses_1/compact" ~body:{|{"id":"msg_a"}|} ()
  in
  assert_eq "compact history id conflict" "409"
    (string_of_int compact_history_id.status);
  ignore (call "DELETE" "/api/session/ses_1/inbox/msg_k" ());

  (* revert stage/clear/commit *)
  let staged =
    call "POST" "/api/session/ses_1/revert/stage"
      ~body:{|{"messageID":"msg_b"}|} ()
  in
  assert_eq "revert stage status" "200" (string_of_int staged.status);
  assert_eq "revert stage message" "msg_b" (str "messageID" (data staged));
  let info = data (call "GET" "/api/session/ses_1" ()) in
  assert_true "info carries revert" (field "revert" info <> None);
  let cleared = call "DELETE" "/api/session/ses_1/revert" () in
  assert_eq "revert clear status" "204" (string_of_int cleared.status);
  let info = data (call "GET" "/api/session/ses_1" ()) in
  assert_true "info revert cleared" (field "revert" info = None);
  ignore
    (call "POST" "/api/session/ses_1/revert/stage"
       ~body:{|{"messageID":"msg_b"}|} ());
  let committed = call "POST" "/api/session/ses_1/revert/commit" () in
  assert_eq "revert commit status" "204" (string_of_int committed.status);
  assert_eq "revert commit truncates" "2"
    (string_of_int (Session.count session));
  let stage_missing =
    call "POST" "/api/session/ses_1/revert/stage"
      ~body:{|{"messageID":"msg_nope"}|} ()
  in
  assert_eq "revert stage missing message" "404"
    (string_of_int stage_missing.status);
  (* busy sessions reject revert mutations *)
  Session_deep.mark_active ctx.Server_handlers.deep "ses_1" true;
  let busy_stage =
    call "POST" "/api/session/ses_1/revert/stage"
      ~body:{|{"messageID":"msg_a"}|} ()
  in
  assert_eq "revert busy status" "409" (string_of_int busy_stage.status);
  assert_eq "revert busy tag" "SessionBusyError"
    (str "_tag" (json_of busy_stage));
  assert_eq "revert busy message" "Session is busy: ses_1"
    (str "message" (json_of busy_stage));
  let active = data (call "GET" "/api/session/active" ()) in
  assert_true "active lists running"
    (match field "ses_1" active with
     | Some entry -> str "type" entry = "running"
     | None -> false);
  Session_deep.mark_active ctx.Server_handlers.deep "ses_1" false;

  (* prompt commits a staged revert before admitting *)
  ignore
    (call "POST" "/api/session/ses_1/revert/stage"
       ~body:{|{"messageID":"msg_a"}|} ());
  ignore
    (call "POST" "/api/session/ses_1/prompt"
       ~body:{|{"id":"msg_d","text":"fresh"}|} ());
  assert_eq "prompt commits revert" "1"
    (string_of_int (Session.count session));

  (* move: idle applies directly, errors carry original wording *)
  let moved =
    call "POST" "/api/session/ses_1/move" ~body:{|{"directory":"/"}|} ()
  in
  assert_eq "move status" "204" (string_of_int moved.status);
  let info = data (call "GET" "/api/session/ses_1" ()) in
  let location = Option.get (field "location" info) in
  assert_eq "move location" "/" (str "directory" location);
  let move_missing =
    call "POST" "/api/session/ses_1/move"
      ~body:{|{"directory":"/no/such/dir-xyz"}|} ()
  in
  assert_eq "move missing status" "400" (string_of_int move_missing.status);
  assert_eq "move missing message"
    "Directory does not exist: /no/such/dir-xyz"
    (str "message" (json_of move_missing));
  let move_file =
    call "POST" "/api/session/ses_1/move"
      ~body:{|{"directory":"/etc/hosts"}|} ()
  in
  assert_eq "move file message" "Not a directory: /etc/hosts"
    (str "message" (json_of move_file));
  (* active move takes the inbox handoff *)
  Session_deep.mark_active ctx.Server_handlers.deep "ses_1" true;
  let move_active =
    call "POST" "/api/session/ses_1/move"
      ~body:{|{"directory":"/tmp","delivery":"queue"}|} ()
  in
  assert_eq "move active status" "204" (string_of_int move_active.status);
  (match data (call "GET" "/api/session/ses_1/inbox" ()) with
   | Json.Array [ item ] ->
       assert_eq "move inbox type" "move" (str "type" item);
       assert_eq "move inbox delivery" "queue" (str "delivery" item);
       let payload = Option.get (field "payload" item) in
       let loc = Option.get (field "location" payload) in
       assert_eq "move inbox directory" "/tmp" (str "directory" loc)
   | _ -> failwith "move inbox shape");
  Session_deep.mark_active ctx.Server_handlers.deep "ses_1" false;
  (* idle move cancels pending move items *)
  ignore (call "POST" "/api/session/ses_1/move" ~body:{|{"directory":"/tmp"}|} ());
  (match data (call "GET" "/api/session/ses_1/inbox" ()) with
   | Json.Array [] -> ()
   | _ -> failwith "pending move not cancelled");

  (* form create/list/get/reply/cancel *)
  let form =
    call "POST" "/api/session/ses_1/form"
      ~body:
        {|{"id":"frm_1","title":"Pick","fields":[{"key":"name","type":"string","required":true},{"key":"count","type":"integer","minimum":1},{"key":"color","type":"string","options":[{"value":"red","label":"Red"}]}]}|}
      ()
  in
  assert_eq "form create status" "200" (string_of_int form.status);
  assert_eq "form id" "frm_1" (str "id" (data form));
  let form_dup =
    call "POST" "/api/session/ses_1/form"
      ~body:{|{"id":"frm_1","title":"Again","fields":[{"key":"x","type":"string"}]}|}
      ()
  in
  assert_eq "form duplicate conflict" "409" (string_of_int form_dup.status);
  assert_eq "form duplicate message" "Form already exists: frm_1"
    (str "message" (json_of form_dup));
  let form_invalid =
    call "POST" "/api/session/ses_1/form"
      ~body:{|{"title":"Bad","fields":[]}|} ()
  in
  assert_eq "form empty fields status" "400"
    (string_of_int form_invalid.status);
  assert_eq "form empty fields message" "Missing key\n  at [\"fields\"][0]"
    (str "message" (json_of form_invalid));
  (match data (call "GET" "/api/session/ses_1/form" ()) with
   | Json.Array [ entry ] -> assert_eq "form list id" "frm_1" (str "id" entry)
   | _ -> failwith "form list shape");
  let detail = data (call "GET" "/api/session/ses_1/form/frm_1" ()) in
  let state = Option.get (field "state" detail) in
  assert_eq "form state pending" "pending" (str "status" state);
  let wrong_owner = call "GET" "/api/session/ses_empty/form/frm_1" () in
  assert_eq "form wrong owner" "404" (string_of_int wrong_owner.status);
  assert_eq "form wrong owner tag" "FormNotFoundError"
    (str "_tag" (json_of wrong_owner));
  let bad_reply =
    call "POST" "/api/session/ses_1/form/frm_1/reply"
      ~body:{|{"answer":{"count":0}}|} ()
  in
  assert_eq "form invalid answer status" "400"
    (string_of_int bad_reply.status);
  assert_eq "form invalid answer tag" "FormInvalidAnswerError"
    (str "_tag" (json_of bad_reply));
  assert_eq "form invalid answer message"
    "Missing required form field: name"
    (str "message" (json_of bad_reply));
  let reply =
    call "POST" "/api/session/ses_1/form/frm_1/reply"
      ~body:{|{"answer":{"name":"lion","count":2,"color":"red"}}|} ()
  in
  assert_eq "form reply status" "204" (string_of_int reply.status);
  let detail = data (call "GET" "/api/session/ses_1/form/frm_1" ()) in
  let state = Option.get (field "state" detail) in
  assert_eq "form state answered" "answered" (str "status" state);
  let reply_again =
    call "POST" "/api/session/ses_1/form/frm_1/reply"
      ~body:{|{"answer":{"name":"x"}}|} ()
  in
  assert_eq "form settled status" "409" (string_of_int reply_again.status);
  assert_eq "form settled message" "Form already settled: frm_1"
    (str "message" (json_of reply_again));
  (match data (call "GET" "/api/session/ses_1/form" ()) with
   | Json.Array [] -> ()
   | _ -> failwith "settled form still listed");
  let form2 =
    call "POST" "/api/session/ses_1/form"
      ~body:{|{"title":"Q","fields":[{"key":"ok","type":"boolean"}]}|} ()
  in
  let form2_id = str "id" (data form2) in
  assert_true "form generated id"
    (String.length form2_id > 4 && String.sub form2_id 0 4 = "frm_");
  let cancel =
    call "DELETE"
      ("/api/session/ses_1/form/" ^ form2_id ^ "?message=nope")
      ()
  in
  assert_eq "form cancel status" "204" (string_of_int cancel.status);
  let detail =
    data (call "GET" ("/api/session/ses_1/form/" ^ form2_id) ())
  in
  let state = Option.get (field "state" detail) in
  assert_eq "form state cancelled" "cancelled" (str "status" state);
  assert_eq "form cancel message" "nope" (str "message" state);
  (* location form list *)
  let location_forms = call "GET" "/api/form" () in
  assert_eq "form.list status" "200" (string_of_int location_forms.status);
  assert_true "form.list location envelope"
    (field "location" (json_of location_forms) <> None);

  print_endline "test_session_deep ok"
