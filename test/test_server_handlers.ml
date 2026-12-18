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
  Server_handlers.make_context ~directory:"/work" ~project_id:"proj_1"
    ~version:"2.5.1" ~urls:[ "http://127.0.0.1:4096" ] ~tmp:"/tmp/opencode"
    ~hostname:"host"
    ~models:
      [
        Json.Object
          [
            ("id", Json.String "gpt-x");
            ("providerID", Json.String "openai");
            ("type", Json.String "chat");
          ];
        Json.Object
          [
            ("id", Json.String "img-x");
            ("providerID", Json.String "openai");
            ("type", Json.String "image");
          ];
      ]
    ~providers:
      [ Json.Object [ ("id", Json.String "openai"); ("name", Json.String "OpenAI") ] ]
    ~agents:
      [ Json.Object [ ("id", Json.String "build"); ("name", Json.String "Build") ] ]
    ~config_entries:
      [
        Json.Object
          [ ("type", Json.String "directory"); ("path", Json.String "/work/.opencode") ];
      ]
    store

let call method_ path ?(body = "") () =
  let request =
    match
      Http_server.parse_request
        (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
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

let () =
  (* server.info *)
  let response = call "GET" "/api/info" () in
  assert_eq "info status" "200" (string_of_int response.status);
  let info = json_of response in
  assert_true "info version" (field "version" info = Some (Json.String "2.5.1"));
  assert_true "info hostname" (field "hostname" info = Some (Json.String "host"));
  assert_true "info paths.tmp"
    (field "paths" info
     = Some (Json.Object [ ("tmp", Json.String "/tmp/opencode") ]));

  (* session.create + idempotent retry + parent not found *)
  let created =
    call "POST" "/api/session"
      ~body:{|{"id":"ses_1","title":"hello","agent":"build","model":{"id":"gpt-x","providerID":"openai"}}|}
      ()
  in
  assert_eq "create status" "200" (string_of_int created.status);
  let data = Option.get (field "data" (json_of created)) in
  assert_true "create id" (field "id" data = Some (Json.String "ses_1"));
  assert_true "create title" (field "title" data = Some (Json.String "hello"));
  assert_true "create location"
    (field "location" data
     = Some (Json.Object [ ("directory", Json.String "/work") ]));
  let retry =
    call "POST" "/api/session" ~body:{|{"id":"ses_1","title":"changed"}|} ()
  in
  let retry_data = Option.get (field "data" (json_of retry)) in
  assert_true "create retry unchanged"
    (field "title" retry_data = Some (Json.String "hello"));
  let orphan =
    call "POST" "/api/session" ~body:{|{"parentID":"ses_missing"}|} ()
  in
  assert_eq "orphan status" "404" (string_of_int orphan.status);
  let orphan_json = json_of orphan in
  assert_true "orphan tag"
    (field "_tag" orphan_json = Some (Json.String "SessionNotFoundError"));
  assert_true "orphan sessionID"
    (field "sessionID" orphan_json = Some (Json.String "ses_missing"));
  assert_true "orphan message"
    (field "message" orphan_json
     = Some (Json.String "Session not found: ses_missing"));

  (* child + list filters *)
  ignore
    (call "POST" "/api/session"
       ~body:{|{"id":"ses_2","parentID":"ses_1","title":"child"}|} ());
  let roots = json_of (call "GET" "/api/session?parentID=null" ()) in
  (match field "data" roots with
   | Some (Json.Array [ only ]) ->
       assert_true "roots only" (field "id" only = Some (Json.String "ses_1"))
   | _ -> failwith "roots shape");
  let searched = json_of (call "GET" "/api/session?search=CHILD" ()) in
  (match field "data" searched with
   | Some (Json.Array [ only ]) ->
       assert_true "search" (field "id" only = Some (Json.String "ses_2"))
   | _ -> failwith "search shape");
  let bad_cursor = call "GET" "/api/session?cursor=!!!" () in
  assert_eq "bad cursor status" "400" (string_of_int bad_cursor.status);
  assert_true "bad cursor tag"
    (field "_tag" (json_of bad_cursor)
     = Some (Json.String "InvalidCursorError"));

  (* prompt admission, idempotent retry, cross-session conflict *)
  let prompt =
    call "POST" "/api/session/ses_1/prompt"
      ~body:{|{"id":"msg_1","text":"hi there"}|} ()
  in
  assert_eq "prompt status" "200" (string_of_int prompt.status);
  let item = Option.get (field "data" (json_of prompt)) in
  assert_true "prompt type" (field "type" item = Some (Json.String "user"));
  assert_true "prompt delivery"
    (field "delivery" item = Some (Json.String "steer"));
  assert_true "prompt payload"
    (field "payload" item
     = Some (Json.Object [ ("text", Json.String "hi there") ]));
  let prompt_retry =
    call "POST" "/api/session/ses_1/prompt"
      ~body:{|{"id":"msg_1","text":"different"}|} ()
  in
  let retry_item = Option.get (field "data" (json_of prompt_retry)) in
  assert_true "prompt retry first wins"
    (field "payload" retry_item
     = Some (Json.Object [ ("text", Json.String "hi there") ]));
  let conflict =
    call "POST" "/api/session/ses_2/prompt"
      ~body:{|{"id":"msg_1","text":"hi"}|} ()
  in
  assert_eq "prompt conflict status" "409" (string_of_int conflict.status);
  assert_true "prompt conflict tag"
    (field "_tag" (json_of conflict) = Some (Json.String "ConflictError"));
  let no_text = call "POST" "/api/session/ses_1/prompt" ~body:"{}" () in
  assert_eq "prompt no text" "400" (string_of_int no_text.status);
  let missing = call "POST" "/api/session/ses_nope/prompt" ~body:{|{"text":"x"}|} () in
  assert_eq "prompt missing session" "404" (string_of_int missing.status);

  (* messages paging + cursor rules *)
  ignore
    (call "POST" "/api/session/ses_1/prompt"
       ~body:{|{"id":"msg_2","text":"second"}|} ());
  let page = json_of (call "GET" "/api/session/ses_1/message?limit=1" ()) in
  (match field "data" page with
   | Some (Json.Array [ newest ]) ->
       assert_true "messages desc default"
         (field "id" newest = Some (Json.String "msg_2"))
   | _ -> failwith "messages shape");
  let cursor =
    match field "cursor" page with
    | Some cursor -> (
        match field "next" cursor with
        | Some (Json.String next) -> next
        | _ -> failwith "next cursor")
    | None -> failwith "cursor"
  in
  let page2 =
    json_of
      (call "GET"
         ("/api/session/ses_1/message?limit=1&cursor=" ^ cursor)
         ())
  in
  (match field "data" page2 with
   | Some (Json.Array [ older ]) ->
       assert_true "messages next page"
         (field "id" older = Some (Json.String "msg_1"))
   | _ -> failwith "messages page2 shape");
  let both =
    call "GET" "/api/session/ses_1/message?order=asc&cursor=abc" ()
  in
  assert_eq "cursor+order status" "400" (string_of_int both.status);
  assert_true "cursor+order message"
    (field "message" (json_of both)
     = Some (Json.String "Cursor cannot be combined with order"));
  let bad = call "GET" "/api/session/ses_1/message?cursor=!!!" () in
  assert_true "invalid cursor message"
    (field "message" (json_of bad) = Some (Json.String "Invalid cursor"));
  let one = json_of (call "GET" "/api/session/ses_1/message/msg_1" ()) in
  assert_true "single message"
    (field "id" (Option.get (field "data" one))
     = Some (Json.String "msg_1"));
  let no_message = call "GET" "/api/session/ses_1/message/msg_nope" () in
  assert_eq "message not found" "404" (string_of_int no_message.status);
  assert_true "message not found tag"
    (field "_tag" (json_of no_message)
     = Some (Json.String "MessageNotFoundError"));

  (* update / switch / interrupt / active *)
  let updated =
    call "PATCH" "/api/session/ses_1" ~body:{|{"title":"renamed"}|} ()
  in
  assert_eq "update 204" "204" (string_of_int updated.status);
  assert_eq "update empty" "" updated.body;
  let got = json_of (call "GET" "/api/session/ses_1" ()) in
  assert_true "renamed"
    (field "title" (Option.get (field "data" got))
     = Some (Json.String "renamed"));
  let switched =
    call "POST" "/api/session/ses_1/agent" ~body:{|{"agent":"plan"}|} ()
  in
  assert_eq "switch agent 204" "204" (string_of_int switched.status);
  let interrupt = call "POST" "/api/session/ses_1/interrupt" () in
  assert_true "interrupt idle"
    (field "interrupted" (json_of interrupt) = Some (Json.Bool false));
  let active = json_of (call "GET" "/api/session/active" ()) in
  assert_true "active empty" (field "data" active = Some (Json.Object []));

  (* model / provider / agent / config *)
  let models = json_of (call "GET" "/api/model" ()) in
  assert_true "model location"
    (field "location" models
     = Some (Json.Object [ ("directory", Json.String "/work") ]));
  (match field "data" models with
   | Some (Json.Array [ only ]) ->
       assert_true "model default chat only"
         (field "id" only = Some (Json.String "gpt-x"))
   | _ -> failwith "models shape");
  let images = json_of (call "GET" "/api/model?types=image" ()) in
  (match field "data" images with
   | Some (Json.Array [ only ]) ->
       assert_true "model types filter"
         (field "id" only = Some (Json.String "img-x"))
   | _ -> failwith "images shape");
  let default_model = json_of (call "GET" "/api/model/default" ()) in
  assert_true "model default null" (field "data" default_model = Some Json.Null);
  let provider = json_of (call "GET" "/api/provider/openai" ()) in
  assert_true "provider get"
    (field "id" (Option.get (field "data" provider))
     = Some (Json.String "openai"));
  let no_provider = call "GET" "/api/provider/nope" () in
  assert_eq "provider 404" "404" (string_of_int no_provider.status);
  assert_true "provider message"
    (field "message" (json_of no_provider)
     = Some (Json.String "Provider not found: nope"));
  let no_agent = call "GET" "/api/agent/nope" () in
  assert_true "agent message"
    (field "message" (json_of no_agent)
     = Some (Json.String "Agent not found: nope"));
  let agents = json_of (call "GET" "/api/agent" ()) in
  (match field "data" agents with
   | Some (Json.Array [ _ ]) -> ()
   | _ -> failwith "agents shape");
  let config = json_of (call "GET" "/api/config" ()) in
  (match config with
   | Json.Array [ entry ] ->
       assert_true "config entry"
         (field "type" entry = Some (Json.String "directory"))
   | _ -> failwith "config shape");

  (* remove + unknown operation falls through *)
  let removed = call "DELETE" "/api/session/ses_2" () in
  assert_eq "remove 204" "204" (string_of_int removed.status);
  let gone = call "GET" "/api/session/ses_2" () in
  assert_eq "removed gone" "404" (string_of_int gone.status);
  let unhandled = call "GET" "/api/command" () in
  assert_eq "command list handled" "200" (string_of_int unhandled.status);

  print_endline "test_server_handlers ok"
