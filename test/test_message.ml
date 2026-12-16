open Ocaml_opencode_lib

let starts_with prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let () =
  (* ID prefixes and identifier length: msg_ / ses_ + 26 chars *)
  let msg_id = Message.create_id () in
  assert (starts_with "msg_" msg_id);
  assert (String.length msg_id = 4 + 26);
  let ses_id = Message.create_session_id () in
  assert (starts_with "ses_" ses_id);
  assert (String.length ses_id = 4 + 26);
  (* Model.Ref parse: provider/model#variant *)
  let model = Message.parse_model_ref "anthropic/claude-sonnet-4#high" in
  assert (model.providerID = "anthropic");
  assert (model.id = "claude-sonnet-4");
  assert (model.variant = Some "high");
  assert (Message.model_ref_to_string model = "anthropic/claude-sonnet-4#high");
  let plain = Message.parse_model_ref "openai/gpt-5" in
  assert (plain.variant = None);
  assert (
    try
      ignore (Message.parse_model_ref "no-slash");
      false
    with Invalid_argument _ -> true);
  (* User / system / synthetic type tags *)
  let user = Message.user "hello" in
  assert (Message.type_name user = "user");
  assert (Message.text_of user = "hello");
  assert (starts_with "msg_" (Message.id user));
  assert (Message.type_name (Message.system "rules") = "system");
  assert (Message.type_name (Message.synthetic "note") = "synthetic");
  (* Assistant content: text + reasoning + tool, text_of keeps text only *)
  let tool =
    Message.Tool
      {
        id = "call_1";
        name = "read";
        executed = None;
        native = None;
        state =
          Message.Completed
            {
              input = [ ("filePath", Message.String "README.md") ];
              content = [ Message.ToolText { text = "contents" } ];
              metadata = None;
            };
        time_created = Message.now_ms ();
        time_ran = None;
        time_completed = None;
      }
  in
  assert (Message.assistant_content_type tool = "tool");
  (match tool with
   | Message.Tool t ->
       assert (Message.tool_state_status t.state = "completed")
   | _ -> assert false);
  let assistant =
    Message.assistant ~agent:"build" ~model
      [
        Message.Reasoning
          {
            text = "thinking";
            native = None;
            time_created = None;
            time_completed = None;
          };
        Message.Text { text = "answer"; native = None };
        tool;
      ]
  in
  assert (Message.type_name assistant = "assistant");
  assert (Message.text_of assistant = "answer");
  (* Tool state status tags *)
  assert (
    Message.tool_state_status (Message.Streaming { input = "{" })
    = "streaming");
  assert (
    Message.tool_state_status
      (Message.Running { input = []; metadata = []; data = None })
    = "running");
  (* Session uses message/part model, default agent build *)
  let session = Session.create_new ~model () in
  assert (starts_with "ses_" (Session.id session));
  ignore (Session.add_user session "hi");
  Session.add_assistant session "hello";
  let reply = List.nth (Session.history session) 1 in
  assert (Message.type_name reply = "assistant");
  (match reply with
   | Message.Assistant m ->
       assert (m.agent = "build");
       assert (m.model.providerID = "anthropic")
   | _ -> assert false);
  assert (Session.count session = 2);
  print_endline "test_message ok"
