open Ocaml_opencode_lib

let get_ok = function Ok value -> value | Error _ -> assert false

let field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let () =
  (* --- message JSON --- *)
  let model = Message.parse_model_ref "anthropic/claude-sonnet-4#high" in
  let user =
    Message.user ~metadata:[ ("source", Message.String "test") ] "hello\n\"lion\""
  in
  let user_json = Message_json.to_json user in
  assert (field "type" user_json = Some (Message.String "user"));
  assert (field "text" user_json = Some (Message.String "hello\n\"lion\""));
  assert (field "files" user_json = None);
  (match field "time" user_json with
   | Some (Message.Object [ ("created", Message.Int _) ]) -> ()
   | _ -> assert false);
  assert (get_ok (Message_json.of_json user_json) = user);
  assert (get_ok (Message_json.of_string (Message_json.to_string user)) = user);
  (* Assistant with reasoning, text and a completed tool *)
  let tool =
    Message.Tool
      {
        id = "call_1";
        name = "read";
        executed = Some true;
        native = None;
        state =
          Message.Completed
            {
              input = [ ("path", Message.String "README.md") ];
              content =
                [
                  Message.ToolText { text = "contents" };
                  Message.ToolFile
                    { uri = "file:///tmp/a.png"; mime = "image/png"; name = None };
                ];
              metadata = Some [ ("truncated", Message.Bool false) ];
            };
        time_created = 1000L;
        time_ran = Some 1001L;
        time_completed = Some 1002L;
      }
  in
  let assistant =
    Message.assistant ~agent:"build" ~model ~finish:"stop" ~cost:0.25
      ~tokens:
        {
          Message.input = 10.;
          output = 20.;
          reasoning = 5.;
          cache_read = 3.;
          cache_write = 1.;
        }
      [
        Message.Reasoning
          {
            text = "thinking";
            native = None;
            time_created = Some 900L;
            time_completed = Some 950L;
          };
        Message.Text { text = "answer"; native = None };
        tool;
      ]
  in
  let assistant_json = Message_json.to_json assistant in
  assert (field "type" assistant_json = Some (Message.String "assistant"));
  (match field "model" assistant_json with
   | Some model_json ->
       assert (field "providerID" model_json = Some (Message.String "anthropic"));
       assert (field "id" model_json = Some (Message.String "claude-sonnet-4"));
       assert (field "variant" model_json = Some (Message.String "high"))
   | None -> assert false);
  (match field "tokens" assistant_json with
   | Some tokens -> (
       match field "cache" tokens with
       | Some cache ->
           assert (field "read" cache = Some (Message.Float 3.));
           assert (field "write" cache = Some (Message.Float 1.))
       | None -> assert false)
   | None -> assert false);
  assert (field "credentialID" assistant_json = None);
  assert (get_ok (Message_json.of_json assistant_json) = assistant);
  assert (
    get_ok (Message_json.of_string (Message_json.to_string assistant))
    = assistant);
  (* Tool states and other variants round-trip *)
  let streaming =
    Message.assistant ~agent:"build" ~model
      [
        Message.Tool
          {
            id = "call_2";
            name = "bash";
            executed = None;
            native = None;
            state = Message.Streaming { input = "{\"command\"" };
            time_created = 2000L;
            time_ran = None;
            time_completed = None;
          };
      ]
  in
  assert (get_ok (Message_json.of_json (Message_json.to_json streaming)) = streaming);
  let errored =
    Message.assistant ~agent:"build" ~model
      ~error:
        {
          Message.type_ = "provider";
          message = "rate limited";
          status = Some 429;
          retryAfterMs = Some 5000;
        }
      []
  in
  assert (get_ok (Message_json.of_json (Message_json.to_json errored)) = errored);
  List.iter
    (fun message ->
      assert (get_ok (Message_json.of_json (Message_json.to_json message)) = message))
    [
      Message.system ~description:"rules" "be terse";
      Message.synthetic "note";
      Message.idle "succeeded";
    ];
  (* Unknown variant and bad id are errors, not inventions *)
  assert (
    match
      Message_json.of_string
        "{\"id\":\"msg_x\",\"time\":{\"created\":1},\"type\":\"compaction\"}"
    with
    | Error _ -> true
    | Ok _ -> false);
  assert (
    match
      Message_json.of_string
        "{\"id\":\"bad\",\"time\":{\"created\":1},\"type\":\"user\",\"text\":\"hi\"}"
    with
    | Error _ -> true
    | Ok _ -> false);
  (* --- session store --- *)
  let store = Session_store.create_store () in
  let root = get_ok (Session_store.create store ~title:"Alpha project" ()) in
  let root_id = Session.id root in
  (* Existing id returns the recorded session *)
  let again =
    get_ok (Session_store.create store ~id:root_id ~title:"other" ())
  in
  assert (again == root);
  (* Missing parent is Not_found *)
  assert (
    match Session_store.create store ~parentID:"ses_missing" () with
    | Error (Session_store.Not_found "ses_missing") -> true
    | _ -> false);
  let child =
    get_ok
      (Session_store.create store ~parentID:root_id ~title:"alpha child" ())
  in
  let other = get_ok (Session_store.create store ~title:"Beta" ()) in
  root.Session.time_updated <- 100L;
  child.Session.time_updated <- 300L;
  other.Session.time_updated <- 200L;
  let ids sessions = List.map Session.id sessions in
  (* Default list: desc by time.updated *)
  assert (ids (Session_store.list store ()) = [ Session.id child; Session.id other; root_id ]);
  assert (
    ids (Session_store.list store ~order:Session_store.Asc ())
    = [ root_id; Session.id other; Session.id child ]);
  (* parentID: root only / children *)
  assert (
    ids (Session_store.list store ~parent:Session_store.Root ())
    = [ Session.id other; root_id ]);
  assert (ids (Session_store.children store root_id) = [ Session.id child ]);
  (* search is case-insensitive on title, limit applies *)
  assert (
    ids (Session_store.list store ~search:"ALPHA" ())
    = [ Session.id child; root_id ]);
  assert (ids (Session_store.list store ~limit:1 ()) = [ Session.id child ]);
  (* Messages: append, desc default, type filter, limit *)
  ignore (get_ok (Session_store.append_message store root_id (Message.user "one")));
  ignore
    (get_ok
       (Session_store.append_message store root_id
          (Message.assistant_text ~agent:"build" ~model "two")));
  ignore (get_ok (Session_store.append_message store root_id (Message.user "three")));
  let texts messages = List.map Message.text_of messages in
  assert (
    texts (get_ok (Session_store.messages store root_id ()))
    = [ "three"; "two"; "one" ]);
  assert (
    texts
      (get_ok
         (Session_store.messages store root_id ~order:Session_store.Asc
            ~type_:"user" ()))
    = [ "one"; "three" ]);
  assert (
    texts (get_ok (Session_store.messages store root_id ~limit:1 ()))
    = [ "three" ]);
  assert (
    match Session_store.messages store "ses_missing" () with
    | Error (Session_store.Not_found _) -> true
    | _ -> false);
  (* Remove cascades to children; missing remove errors *)
  assert (get_ok (Session_store.remove store root_id) = ());
  assert (Session_store.get store root_id = None);
  assert (Session_store.get store (Session.id child) = None);
  assert (Session_store.get store (Session.id other) <> None);
  assert (
    match Session_store.remove store root_id with
    | Error (Session_store.Not_found _) -> true
    | _ -> false);
  print_endline "test_session_store ok"
