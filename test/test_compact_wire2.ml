open Ocaml_opencode_lib

let model : Message.model_ref =
  { id = "gpt-x"; providerID = "openai"; variant = None }

let obj fields = Message.Object fields
let str s = Message.String s

let window_json =
  [
    obj
      [ ("role", str "user");
        ( "content",
          Message.Array
            [ obj [ ("type", str "text"); ("text", str "task 3") ] ] ) ];
    obj
      [ ("role", str "assistant");
        ( "content",
          Message.Array
            [ obj
                [ ("type", str "compaction");
                  ("provider", str "openai");
                  ("id", str "cmp_1");
                  ("encrypted", str "enc-blob") ] ] ) ];
  ]

let history_with_window () =
  let compaction =
    Message.Compaction
      { base = Message.base ();
        reason = "auto";
        status =
          Message.Compaction_completed
            { model = Some model;
              credentialID = None;
              native_messages = Some window_json;
              native_extra = [];
              summary = "";
              cost = None;
              tokens = None } }
  in
  [ Message.user "task 1";
    Message.assistant_text ~agent:"build" ~model "reply 1";
    compaction;
    Message.user "next" ]

let contains haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  go 0

let () =
  (* Native window decode: retained user + encrypted compaction
     part survive window_history (to-llm-message decode). *)
  let window = Compaction.window_history (history_with_window ()) in
  assert (List.length window = 3);
  (match window with
   | [ Message.User { text = "task 3"; _ };
       Message.Assistant { content; _ };
       Message.User { text = "next"; _ } ] -> (
       match content with
       | [ Message.Compaction_part
             { provider = "openai"; id = Some "cmp_1";
               encrypted = Some "enc-blob"; text = None } ] ->
           ()
       | _ -> assert false)
   | _ -> assert false);

  (* Responses lowering replays the checkpoint as a compaction
     input item; another provider is rejected with the original
     wording. *)
  let request : Session_runner.request =
    { session_id = "ses_1";
      agent = Agent.default_info "build";
      model;
      step = 1;
      attempt = 1;
      last_step = false;
      system = [];
      history = history_with_window () }
  in
  let messages = Runner_provider.openai_messages request in
  let body =
    Provider_responses.body
      (Provider_responses.default_request ~provider:"openai"
         ~model:"gpt-x" messages)
    |> Provider_openai.json_to_string
  in
  assert (contains body "\"type\":\"compaction\"");
  assert (contains body "\"id\":\"cmp_1\"");
  assert (contains body "\"encrypted_content\":\"enc-blob\"");
  assert (contains body "task 3");
  (match
     Provider_responses.body
       (Provider_responses.default_request ~provider:"xai" ~model:"gpt-x"
          messages)
   with
   | _ -> assert false
   | exception Failure message ->
       assert
         (message
          = "Compaction state must be replayed to its originating \
             provider and API"));

  (* Chat lowering rejects the checkpoint as unsupported
     assistant content. *)
  (match
     Provider_openai.body
       (Provider_openai.default_request ~provider:"openai" ~model:"gpt-x"
          messages)
   with
   | _ -> assert false
   | exception Failure message ->
       assert
         (contains message
            "OpenAI Chat assistant messages only support text, reasoning"));

  (* Anthropic lowering: summary-text checkpoint block, only to
     its originating provider. *)
  let anthropic_messages = Runner_provider.anthropic_messages request in
  (* The encrypted openai checkpoint has no text: rejected. *)
  (match
     Provider_anthropic.body
       (Provider_anthropic.default_request ~provider:"openai"
          ~model:"gpt-x" anthropic_messages)
   with
   | _ -> assert false
   | exception Failure message ->
       assert
         (message
          = "Compaction state must be replayed to its originating \
             provider and API"));
  let text_window =
    [ obj
        [ ("role", str "assistant");
          ( "content",
            Message.Array
              [ obj
                  [ ("type", str "compaction");
                    ("provider", str "anthropic");
                    ("text", str "summary text") ] ] ) ] ]
  in
  let history =
    [ Message.Compaction
        { base = Message.base ();
          reason = "auto";
          status =
            Message.Compaction_completed
              { model =
                  Some
                    { id = "claude-x"; providerID = "anthropic";
                      variant = None };
                credentialID = None;
                native_messages = Some text_window;
                native_extra = [];
                summary = "";
                cost = None;
                tokens = None } } ]
  in
  let body =
    Provider_anthropic.body
      (Provider_anthropic.default_request ~provider:"anthropic"
         ~model:"claude-x"
         (Runner_provider.anthropic_messages
            { request with history }))
    |> Provider_openai.json_to_string
  in
  assert (contains body "\"type\":\"compaction\"");
  assert (contains body "\"content\":\"summary text\"");

  (* Gemini/Bedrock builders reject instead of dropping. *)
  (match Runner_routing.gemini_messages request with
   | _ -> assert false
   | exception Failure message ->
       assert (contains message "Gemini assistant messages only support"));
  (match Runner_routing.bedrock_messages request with
   | _ -> assert false
   | exception Failure message ->
       assert
         (contains message "Bedrock Converse assistant messages only support"));

  (* Message JSON round-trip of the compaction part. *)
  let assistant =
    Message.assistant ~agent:"build" ~model
      [ Message.Compaction_part
          { provider = "openai"; id = Some "cmp_1";
            encrypted = Some "enc-blob"; text = None } ]
  in
  (match Message_json.of_json (Message_json.to_json assistant) with
   | Ok (Message.Assistant { content; _ }) -> (
       match content with
       | [ Message.Compaction_part
             { provider = "openai"; id = Some "cmp_1";
               encrypted = Some "enc-blob"; text = None } ] ->
           ()
       | _ -> assert false)
   | _ -> assert false);

  (* Provider_compact replacement/checkpoint window JSON is the
     canonical native.messages shape window_history decodes. *)
  let replacement =
    Provider_compact.replacement_window_json
      [ Provider_compact.User_parts [ Ai_core.Content_part.Text "kept" ];
        Provider_compact.Assistant_compaction
          (Ai_core.Compaction.make ~provider:"openai" ~id:"cmp_2"
             (Turn.Encrypted "enc2")) ]
  in
  let history =
    [ Message.Compaction
        { base = Message.base ();
          reason = "auto";
          status =
            Message.Compaction_completed
              { model = Some model;
                credentialID = None;
                native_messages = Some replacement;
                native_extra = [];
                summary = "";
                cost = None;
                tokens = None } } ]
  in
  (match Compaction.window_history history with
   | [ Message.User { text = "kept"; _ };
       Message.Assistant
         { content =
             [ Message.Compaction_part
                 { provider = "openai"; id = Some "cmp_2";
                   encrypted = Some "enc2"; _ } ];
           _ } ] ->
       ()
   | _ -> assert false);
  let checkpoint =
    Provider_compact.checkpoint_json
      (Ai_core.Compaction.make ~provider:"openai" (Turn.Encrypted "e"))
    |> Provider_openai.json_to_string
  in
  assert (contains checkpoint "\"type\":\"compaction\"");
  assert (contains checkpoint "\"encrypted\":\"e\"");

  print_endline "test_compact_wire2 ok"
