(* Ported unit tests: google-interactions.test.ts (28 cases) and
   xai-responses.test.ts (12 cases) from opencode packages/ai.
   Transport-only cases (cancel fiber, websocket driver) are adapted
   to the injected-send continuation state machine; each ported case
   is marked with its original name. *)
open Ocaml_opencode_lib

module G = Provider_google_inter

let field = Provider_openai.field
let string_field = Provider_openai.string_field
let json_to_string = Provider_openai.json_to_string

let input_of body =
  match field "input" body with Some (Message.Array items) -> items | _ -> assert false

let text_of_events events =
  List.filter_map
    (function Turn.Text_delta { text; _ } -> Some text | _ -> None)
    events
  |> String.concat ""

let reasoning_of_events events =
  List.filter_map
    (function Turn.Reasoning_delta { text; _ } -> Some text | _ -> None)
    events
  |> String.concat ""

let finish_of events =
  List.find_map
    (function
      | Turn.Finish { finish; usage; native } -> Some (finish, usage, native)
      | _ -> None)
    events

let sse payloads =
  String.concat ""
    (List.map (fun payload -> "data: " ^ payload ^ "\n\n") payloads)

let google_model messages =
  G.default_google_request ~provider:"google" ~model:"gemini-3.8-flash" messages

let updating messages =
  {
    (G.default_google_request ~provider:"google" ~model:"gemini-4-neon" messages)
    with
    G.system_updates = true;
  }

let define_tool name =
  G.tool ~name ~description:(name ^ " tool")
    (Message.Object [ ("type", Message.String "object") ])

let read = define_tool "read"
let edit = define_tool "edit"
let write = define_tool "write"

let fn (tool : G.tool) =
  Message.Object
    [
      ("type", Message.String "function");
      ("name", Message.String tool.name);
      ("description", Message.String tool.description);
      ("parameters", tool.input_schema);
    ]

let ui text =
  Message.Object
    [
      ("type", Message.String "user_input");
      ( "content",
        Message.Array
          [
            Message.Object
              [ ("type", Message.String "text"); ("text", Message.String text) ];
          ] );
    ]

let mo text =
  Message.Object
    [
      ("type", Message.String "model_output");
      ( "content",
        Message.Array
          [
            Message.Object
              [ ("type", Message.String "text"); ("text", Message.String text) ];
          ] );
    ]

let si texts ?(removed = []) ?(added = []) () =
  let fields = [ ("type", Message.String "system_input") ] in
  let fields =
    if texts = [] then fields
    else
      fields
      @ [
          ( "content",
            Message.Array
              (List.map
                 (fun text ->
                   Message.Object
                     [
                       ("type", Message.String "text");
                       ("text", Message.String text);
                     ])
                 texts) );
        ]
  in
  let fields =
    if removed = [] then fields
    else
      fields
      @ [
          ( "removed_tools",
            Message.Array
              (List.map
                 (fun name ->
                   Message.Object
                     [
                       ("type", Message.String "function");
                       ("name", Message.String name);
                     ])
                 removed) );
        ]
  in
  let fields =
    if added = [] then fields
    else fields @ [ ("added_tools", Message.Array (List.map fn added)) ]
  in
  Message.Object fields

let wrapped text = ui ("<system-update>\n" ^ text ^ "\n</system-update>")

let call =
  G.Assistant
    [
      G.Tool_call_part
        {
          id = "call_1";
          name = "read";
          input = Message.Object [ ("path", Message.String "a.txt") ];
          signature = None;
        };
    ]

let result =
  G.Tool
    [
      G.Tool_result_part
        {
          id = "call_1";
          name = "read";
          result =
            G.Json_result
              (Message.Object [ ("text", Message.String "contents") ]);
          provider_executed = false;
          native_item = None;
        };
    ]

let loop =
  [
    Message.Object
      [
        ("type", Message.String "function_call");
        ("id", Message.String "call_1");
        ("name", Message.String "read");
        ( "arguments",
          Message.Object [ ("path", Message.String "a.txt") ] );
        ("signature", Message.String "skip_thought_signature_validator");
      ];
    Message.Object
      [
        ("type", Message.String "function_result");
        ("call_id", Message.String "call_1");
        ("name", Message.String "read");
        ("result", Message.Object [ ("text", Message.String "contents") ]);
      ];
  ]

let body_of request =
  match G.google_body request with Ok body -> body | Error e -> failwith e.message

let generate payloads = G.google_parse_sse (sse payloads)

let () =
  (* identity *)
  assert (G.google_adapter = "google-interactions");
  assert (G.google_api_name = "interactions");
  assert (G.google_path = "/interactions");
  assert (G.xai_adapter = "xai-responses");
  assert (G.xai_name = "xAI Responses");

  (* google: sends Gemini safety settings in the Interactions request *)
  let body =
    body_of
      {
        (google_model [ G.user_text "Hi" ]) with
        G.options =
          {
            G.default_google_options with
            safety_settings =
              Some
                [
                  ("HARM_CATEGORY_HARASSMENT", "BLOCK_LOW_AND_ABOVE");
                  ("HARM_CATEGORY_HATE_SPEECH", "BLOCK_ONLY_HIGH");
                ];
          };
      }
  in
  assert (
    field "safety_settings" body
    = Some
        (Message.Array
           [
             Message.Object
               [
                 ("type", Message.String "harassment");
                 ("threshold", Message.String "block_low_and_above");
               ];
             Message.Object
               [
                 ("type", Message.String "hate_speech");
                 ("threshold", Message.String "block_only_high");
               ];
           ]));
  assert (field "safetySettings" body = None);

  (* google: lowers DOCX as a document and rejects undocumented Office MIME *)
  let docx =
    "application/vnd.openxmlformats-officedocument.wordprocessingml.document"
  in
  let media mime =
    {
      G.kind = "document";
      media_type = mime;
      data = Some "UEsDBA==";
      uri = None;
      filename = None;
    }
  in
  let body =
    body_of (google_model [ G.User [ G.Media_content (media docx) ] ])
  in
  assert (
    input_of body
    = [
        Message.Object
          [
            ("type", Message.String "user_input");
            ( "content",
              Message.Array
                [
                  Message.Object
                    [
                      ("type", Message.String "document");
                      ("data", Message.String "UEsDBA==");
                      ("mime_type", Message.String docx);
                    ];
                ] );
          ];
      ]);
  let docm = "application/vnd.ms-word.document.macroenabled.12" in
  (match
     G.google_body (google_model [ G.User [ G.Media_content (media docm) ] ])
   with
   | Error e ->
       assert (e.tag = "InvalidRequest");
       assert (
         e.message
         = "Google Interactions does not support " ^ docm ^ " document input")
   | Ok _ -> assert false);

  (* google: premature EOF is an incomplete stream, partial kept *)
  (match
     generate
       [
         {|{"event_type":"interaction.created","interaction":{"id":"int_1"}}|};
         {|{"event_type":"step.start","index":0,"step":{"type":"model_output","content":[]}}|};
         {|{"event_type":"step.delta","index":0,"delta":{"type":"text","text":"Partial"}}|};
       ]
   with
   | Error e ->
       assert (e.tag = "Provider");
       assert (e.message = "The provider response ended unexpectedly.");
       assert (e.problem = "incomplete-stream");
       assert (G.is_retryable e)
   | Ok _ -> assert false);

  (* google: completed with function_call normalizes to tool-calls *)
  let events =
    match
      generate
        [
          {|{"event_type":"step.start","index":0,"step":{"type":"function_call","id":"call_1","name":"lookup","arguments":{"query":"weather"}}}|};
          {|{"event_type":"step.stop","index":0}|};
          {|{"event_type":"interaction.completed","interaction":{"id":"int_1","status":"completed"}}|};
        ]
    with
    | Ok events -> events
    | Error e -> failwith e.message
  in
  assert (
    List.exists
      (function
        | Turn.Tool_call { id = "call_1"; name = "lookup"; input; _ } ->
            field "query" input = Some (Message.String "weather")
        | _ -> false)
      events);
  (match finish_of events with
   | Some (finish, _, _) ->
       assert (finish.reason = Turn.Tool_calls);
       assert (finish.raw = Some "completed")
   | None -> assert false);
  let events =
    match
      generate
        [
          {|{"event_type":"step.start","index":0,"step":{"type":"model_output","content":[]}}|};
          {|{"event_type":"step.delta","index":0,"delta":{"type":"text","text":"Done."}}|};
          {|{"event_type":"step.stop","index":0}|};
          {|{"event_type":"interaction.completed","interaction":{"id":"int_2","status":"completed"}}|};
        ]
    with
    | Ok events -> events
    | Error e -> failwith e.message
  in
  (match finish_of events with
   | Some (finish, _, _) -> assert (finish.reason = Turn.Stop)
   | None -> assert false);

  (* google: malformed/unexpected codes are retryable incomplete streams *)
  List.iter
    (fun code ->
      let completed =
        Printf.sprintf
          {|{"event_type":"interaction.completed","interaction":{"status":"failed","errors":[{"code":"%s","message":"Stopped: %s"}]}}|}
          code code
      in
      (match generate [ completed ] with
       | Error e ->
           assert (e.tag = "Provider");
           assert (e.problem = "incomplete-stream");
           assert (e.message = "Stopped: " ^ code);
           assert (e.body = Some completed);
           assert (G.is_retryable e)
       | Ok _ -> assert false);
      let stream =
        Printf.sprintf
          {|{"event_type":"error","error":{"code":"%s","message":"Stream error: %s"}}|}
          code code
      in
      match generate [ stream ] with
      | Error e ->
          assert (e.problem = "incomplete-stream");
          assert (e.body = Some stream);
          assert (G.is_retryable e)
      | Ok _ -> assert false)
    [
      "malformed_function_call";
      "malformed_tool_call";
      "unexpected_tool_call";
      "malformed_response";
    ];

  (* google: deterministic rejections are non-retryable InvalidOutput *)
  List.iter
    (fun code ->
      let completed =
        Printf.sprintf
          {|{"event_type":"interaction.completed","interaction":{"status":"failed","errors":[{"code":"%s","message":"Rejected: %s"}]}}|}
          code code
      in
      (match generate [ completed ] with
       | Error e ->
           assert (e.tag = "InvalidOutput");
           assert (e.route = Some "google/interactions");
           assert (e.body = Some completed);
           assert (not (G.is_retryable e))
       | Ok _ -> assert false);
      let stream =
        Printf.sprintf
          {|{"event_type":"error","error":{"code":"%s","message":"Stream rejected: %s"}}|}
          code code
      in
      match generate [ stream ] with
      | Error e ->
          assert (e.tag = "InvalidOutput");
          assert (e.route = Some "google/interactions");
          assert (not (G.is_retryable e))
      | Ok _ -> assert false)
    [ "missing_thought_signature"; "too_many_tool_calls"; "no_image" ];

  (* google: plain-string stream errors classify by message *)
  (match
     generate [ {|{"event_type":"error","error":"Rate limit exceeded, too many requests"}|} ]
   with
   | Error e -> assert (e.tag = "RateLimit")
   | Ok _ -> assert false);
  (match generate [ {|{"event_type":"error","error":"prompt is too long"}|} ] with
   | Error e -> assert (e.tag = "ContextOverflow")
   | Ok _ -> assert false);
  (match generate [ {|{"event_type":"error"}|} ] with
   | Error e ->
       assert (e.tag = "Provider");
       assert (e.message = "Google Interactions stream error")
   | Ok _ -> assert false);

  (* google: blocked generations are non-retryable content policy *)
  List.iter
    (fun code ->
      let completed =
        Printf.sprintf
          {|{"event_type":"interaction.completed","interaction":{"status":"failed","errors":[{"code":"%s","message":"Blocked: %s"}]}}|}
          code code
      in
      (match generate [ completed ] with
       | Error e ->
           assert (e.tag = "ContentFilter");
           assert (not (G.is_retryable e))
       | Ok _ -> assert false);
      let stream =
        Printf.sprintf
          {|{"event_type":"error","error":{"code":"%s","message":"Stream blocked: %s"}}|}
          code code
      in
      match generate [ stream ] with
      | Error e -> assert (e.tag = "ContentFilter")
      | Ok _ -> assert false)
    [
      "safety";
      "recitation";
      "prohibited_content";
      "spii";
      "blocklist";
      "image_safety";
      "image_prohibited_content";
      "image_recitation";
      "content_blocked";
    ];

  (* google: annotation delta ignored, unknown delta rejected *)
  let events =
    match
      generate
        [
          {|{"event_type":"step.start","index":0,"step":{"type":"model_output","content":[]}}|};
          {|{"event_type":"step.delta","index":0,"delta":{"type":"text","text":"Hello "}}|};
          {|{"event_type":"step.delta","index":0,"delta":{"type":"text_annotation_delta","annotations":[{"type":"url_citation","url":"https://example.com"}]}}|};
          {|{"event_type":"step.delta","index":0,"delta":{"type":"text","text":"world."}}|};
          {|{"event_type":"step.stop","index":0}|};
          {|{"event_type":"interaction.completed","interaction":{"id":"int_ann","status":"completed"}}|};
        ]
    with
    | Ok events -> events
    | Error e -> failwith e.message
  in
  assert (text_of_events events = "Hello world.");
  (match
     generate
       [
         {|{"event_type":"step.start","index":0,"step":{"type":"model_output","content":[]}}|};
         {|{"event_type":"step.delta","index":0,"delta":{"type":"image","mime_type":"image/png","data":"AA=="}}|};
       ]
   with
   | Error e ->
       assert (e.tag = "InvalidOutput");
       assert (e.route = Some "google-interactions");
       assert (e.message = "Unsupported Interactions delta: image")
   | Ok _ -> assert false);

  (* google system/tool updates: system_input before next user turn *)
  let body =
    body_of
      {
        (updating
           [
             G.user_text "One.";
             G.assistant_text "Done.";
             G.system_text "Reply in French.";
             G.user_text "Two.";
           ])
        with
        G.system = [ "Be helpful." ];
      }
  in
  assert (field "system_instruction" body = Some (Message.String "Be helpful."));
  assert (
    input_of body
    = [ ui "One."; mo "Done."; si [ "Reply in French." ] (); ui "Two." ]);
  let after =
    body_of
      {
        (updating
           [
             G.user_text "One.";
             G.assistant_text "Done.";
             G.user_text "Two.";
             G.system_text "Reply in French.";
           ])
        with
        G.system = [ "Be helpful." ];
      }
  in
  assert (input_of after = input_of body);

  (* google: wrapped user text without the capability, tools fold *)
  let body =
    body_of
      {
        (google_model
           [
             G.user_text "One.";
             G.assistant_text "Done.";
             G.system_text "Reply in French.";
             G.tools_update ~add:[ write ] ~remove:[ "edit" ];
             G.user_text "Two.";
           ])
        with
        G.tools = [ read; edit ];
      }
  in
  assert (
    input_of body
    = [ ui "One."; mo "Done."; wrapped "Reply in French."; ui "Two." ]);
  assert (field "tools" body = Some (Message.Array [ fn read; fn write ]));

  (* google: tool loop continues after placeholder model step *)
  let history =
    [ G.user_text "Read a.txt."; call; result; G.system_text "Reply in French." ]
  in
  let body =
    body_of { (updating history) with G.tools = [ read ] }
  in
  let expected =
    [ ui "Read a.txt." ] @ loop @ [ mo "…"; si [ "Reply in French." ] (); ui "Continue." ]
  in
  assert (input_of body = expected);
  let replay =
    body_of
      {
        (updating (history @ [ G.assistant_text "Fini." ])) with
        G.tools = [ read ];
      }
  in
  assert (input_of replay = expected @ [ mo "Fini." ]);

  (* google: update between call and result lands after the result *)
  let body =
    body_of
      {
        (updating
           [
             G.user_text "Read a.txt.";
             call;
             G.system_text "Reply in French.";
             result;
           ])
        with
        G.tools = [ read ];
      }
  in
  assert (input_of body = expected);

  (* google: one boundary merges text and tool updates *)
  let body =
    body_of
      {
        (updating
           [
             G.user_text "One.";
             call;
             result;
             G.system_text "Reply in French.";
             G.tools_update ~add:[ write ] ~remove:[ "edit" ];
             G.system_text "Be brief.";
           ])
        with
        G.system = [ "Be helpful." ];
        tools = [ read; edit ];
      }
  in
  assert (field "tools" body = Some (Message.Array [ fn read; fn edit ]));
  assert (
    input_of body
    = [ ui "One." ] @ loop
      @ [
          mo "…";
          si [ "Reply in French."; "Be brief." ] ~removed:[ "edit" ]
            ~added:[ write ] ();
          ui "Continue.";
        ]);

  (* google: add/remove/redefine while top-level tools stay frozen *)
  let v2 =
    G.tool ~name:"edit" ~description:"edit v2"
      (Message.Object [ ("type", Message.String "object") ])
  in
  let body =
    body_of
      {
        (updating
           [
             G.user_text "One.";
             G.assistant_text "A.";
             G.tools_update ~add:[ write ] ~remove:[];
             G.user_text "Two.";
             G.assistant_text "B.";
             G.tools_update ~add:[ v2 ] ~remove:[];
             G.tools_update ~add:[] ~remove:[ "write" ];
             G.user_text "Three.";
             G.assistant_text "C.";
             G.tools_update ~add:[ read ] ~remove:[ "read" ];
             G.tools_update ~add:[] ~remove:[ "read" ];
             G.user_text "Four.";
           ])
        with
        G.tools = [ read; edit ];
      }
  in
  assert (field "tools" body = Some (Message.Array [ fn read; fn edit ]));
  assert (
    input_of body
    = [
        ui "One.";
        mo "A.";
        si [] ~added:[ write ] ();
        ui "Two.";
        mo "B.";
        si [] ~removed:[ "edit"; "write" ] ~added:[ v2 ] ();
        ui "Three.";
        mo "C.";
        si [] ~removed:[ "read" ] ();
        ui "Four.";
      ]);

  (* google: re-adding a removed tool does not remove it again *)
  let body =
    body_of
      {
        (updating
           [
             G.user_text "One.";
             G.assistant_text "A.";
             G.tools_update ~add:[] ~remove:[ "edit" ];
             G.user_text "Two.";
             G.assistant_text "B.";
             G.tools_update ~add:[ edit ] ~remove:[];
             G.user_text "Three.";
           ])
        with
        G.tools = [ read; edit ];
      }
  in
  assert (
    input_of body
    = [
        ui "One.";
        mo "A.";
        si [] ~removed:[ "edit" ] ();
        ui "Two.";
        mo "B.";
        si [] ~added:[ edit ] ();
        ui "Three.";
      ]);

  (* google: folds without system updates; hosted tools unsupported *)
  let folded =
    body_of
      {
        (google_model
           [
             G.user_text "One.";
             G.assistant_text "A.";
             G.tools_update ~add:[ write ] ~remove:[];
             G.user_text "Two.";
           ])
        with
        G.tools = [ read ];
      }
  in
  assert (field "tools" folded = Some (Message.Array [ fn read; fn write ]));
  assert (input_of folded = [ ui "One."; mo "A."; ui "Two." ]);
  let search =
    G.tool
      ~native:
        (Message.Object
           [
             ( "google",
               Message.Object
                 [ ("type", Message.String "google_search") ] );
           ])
      ~name:"google_search" ~description:"Search."
      (Message.Object [ ("type", Message.String "object") ])
  in
  (match
     G.google_body
       {
         (updating
            [
              G.user_text "One.";
              G.assistant_text "A.";
              G.tools_update ~add:[ search ] ~remove:[];
              G.user_text "Two.";
            ])
         with
         G.tools = [ read ];
       }
   with
   | Error e ->
       assert (e.tag = "InvalidRequest");
       assert (e.message = "Google Interactions hosted tools are not supported")
   | Ok _ -> assert false);

  (* google: previous_interaction_id continuation starts with update *)
  let body =
    body_of
      {
        (updating [ result; G.system_text "Reply in French." ]) with
        G.tools = [ read ];
        options =
          { G.default_google_options with previous_interaction_id = Some "int_1" };
      }
  in
  assert (
    field "previous_interaction_id" body = Some (Message.String "int_1"));
  assert (
    input_of body
    = [ List.nth loop 1; mo "…"; si [ "Reply in French." ] (); ui "Continue." ]);
  let next =
    body_of
      {
        (updating [ G.system_text "Reply in French."; G.user_text "Two." ])
        with
        G.tools = [ read ];
        options =
          { G.default_google_options with previous_interaction_id = Some "int_2" };
      }
  in
  assert (input_of next = [ si [ "Reply in French." ] (); ui "Two." ]);

  (* google continuation: scripted hops *)
  let cont_request =
    {
      (google_model [ G.user_text "Count." ]) with
      G.max_tokens = Some 66000;
      tools = [ define_tool "lookup" ];
    }
  in
  let scripted responses =
    let bodies = ref [] in
    let queue = ref responses in
    let send body =
      bodies := !bodies @ [ body ];
      match !queue with
      | [] -> G.Frames []
      | [ last ] -> last
      | first :: rest ->
          queue := rest;
          first
    in
    (bodies, send)
  in
  let start_text index =
    Printf.sprintf
      {|{"event_type":"step.start","index":%d,"step":{"type":"model_output"}}|}
      index
  in
  let text_delta index value =
    Printf.sprintf
      {|{"event_type":"step.delta","index":%d,"delta":{"type":"text","text":"%s"}}|}
      index value
  in
  let checkpoint token =
    Printf.sprintf
      {|{"event_type":"interaction.status_update","status":"in_progress","continuation_token":"%s"}|}
      token
  in
  let completed ?(extra = "") () =
    Printf.sprintf
      {|{"event_type":"interaction.completed","interaction":{"status":"completed"%s}}|}
      extra
  in
  let continue_with token =
    G.Frames
      [
        Printf.sprintf
          {|{"event_type":"interaction.completed","interaction":{"status":"requires_continuation","continuation_token":"%s"}}|}
          token;
      ]
  in

  (* joins two hops: signatures, tool calls, combined usage *)
  let bodies, send =
    scripted
      [
        G.Frames
          [
            {|{"event_type":"step.start","index":0,"step":{"type":"thought","summary":[{"type":"text","text":"Plan."}],"signature":"signed-thought"}}|};
            {|{"event_type":"step.stop","index":0}|};
            start_text 1;
            text_delta 1 "One";
            {|{"event_type":"interaction.status_update","status":"in_progress","continuation_token":"older-checkpoint","usage":{"total_input_tokens":7,"total_output_tokens":1}}|};
            text_delta 1 ", two";
            {|{"event_type":"interaction.completed","interaction":{"status":"requires_continuation","continuation_token":"next-hop","usage":{"total_input_tokens":10,"total_cached_tokens":3,"total_output_tokens":3,"total_thought_tokens":4,"total_tokens":17}}}|};
          ];
        G.Frames
          [
            start_text 1;
            text_delta 1 ", three.";
            {|{"event_type":"step.stop","index":1}|};
            {|{"event_type":"step.start","index":2,"step":{"type":"function_call","id":"call_1","name":"lookup","arguments":{"count":3}}}|};
            {|{"event_type":"step.delta","index":2,"delta":{"type":"thought_signature","signature":"signed-tool"}}|};
            {|{"event_type":"step.stop","index":2}|};
            {|{"event_type":"interaction.completed","interaction":{"id":"final-hop","status":"completed","usage":{"total_input_tokens":17,"total_cached_tokens":10,"total_output_tokens":4,"total_thought_tokens":2,"total_tokens":23}}}|};
          ];
      ]
  in
  let outcome =
    match G.google_run_continuation ~send cont_request with
    | Ok outcome -> outcome
    | Error e -> failwith e.message
  in
  assert (List.length !bodies = 2);
  assert (field "store" (List.nth !bodies 0) = Some (Message.Bool false));
  assert (
    field "continuation_token" (List.nth !bodies 1)
    = Some (Message.String "next-hop"));
  assert (text_of_events outcome.events = "One, two, three.");
  assert (reasoning_of_events outcome.events = "Plan.");
  assert (
    List.exists
      (function
        | Turn.Reasoning_end { native = Some [ ("google", native) ]; _ } ->
            string_field "interactionSignature" native = Some "signed-thought"
        | _ -> false)
      outcome.events);
  assert (
    List.exists
      (function
        | Turn.Tool_call
            { id = "call_1"; native = Some [ ("google", native) ]; _ } ->
            string_field "interactionSignature" native = Some "signed-tool"
        | _ -> false)
      outcome.events);
  assert (
    List.length
      (List.filter
         (function Turn.Finish _ -> true | _ -> false)
         outcome.events)
    = 1);
  (match finish_of outcome.events with
   | Some (finish, Some usage, Some [ ("google", native) ]) ->
       assert (finish.reason = Turn.Tool_calls);
       assert (string_field "interactionId" native = Some "final-hop");
       assert (usage.inputTokens = Some 10.);
       assert (usage.nonCachedInputTokens = Some 7.);
       assert (usage.cacheReadInputTokens = Some 3.);
       assert (usage.outputTokens = Some 13.);
       assert (usage.reasoningTokens = Some 6.);
       assert (usage.totalTokens = Some 23.)
   | _ -> assert false);

  (* resumes a broken connection at a checkpoint *)
  let bodies, send =
    scripted
      [
        G.Disconnect
          ( [
              start_text 0;
              text_delta 0 "One";
              {|{"event_type":"interaction.status_update","status":"in_progress","continuation_token":"resume","usage":{"total_input_tokens":10,"total_output_tokens":1}}|};
              {|{"event_type":"step.stop","index":0}|};
            ],
            "connection reset" );
        G.Frames
          [
            start_text 0;
            text_delta 0 ", two.";
            completed
              ~extra:
                {|,"usage":{"total_input_tokens":11,"total_output_tokens":2}|}
              ();
          ];
      ]
  in
  let outcome =
    match G.google_run_continuation ~send cont_request with
    | Ok outcome -> outcome
    | Error e -> failwith e.message
  in
  assert (List.length !bodies = 2);
  assert (text_of_events outcome.events = "One, two.");
  (match finish_of outcome.events with
   | Some (_, Some usage, _) ->
       assert (usage.inputTokens = Some 10.);
       assert (usage.outputTokens = Some 3.)
   | _ -> assert false);

  (* does not replay visible output after a checkpoint *)
  let bodies, send =
    scripted
      [
        G.Frames
          [
            start_text 0;
            text_delta 0 "One";
            checkpoint "stale";
            text_delta 0 ", two";
            checkpoint "stale";
          ];
      ]
  in
  (match G.google_run_continuation ~send cont_request with
   | Error e ->
       assert (List.length !bodies = 1);
       assert (e.tag = "Provider");
       assert (e.problem = "incomplete-stream");
       assert (G.is_retryable e)
   | Ok _ -> assert false);

  (* does not resume a tool call with replayable arguments *)
  let bodies, send =
    scripted
      [
        G.Frames
          [
            {|{"event_type":"step.start","index":0,"step":{"type":"function_call","id":"call_1","name":"lookup","arguments":{}}}|};
            checkpoint "stale";
            {|{"event_type":"step.delta","index":0,"delta":{"type":"arguments_delta","arguments":"{}"}}|};
          ];
      ]
  in
  (match G.google_run_continuation ~send cont_request with
   | Error e ->
       assert (List.length !bodies = 1);
       assert (e.problem = "incomplete-stream")
   | Ok _ -> assert false);

  (* continues from a status update owned by a stored interaction *)
  let bodies, send =
    scripted
      [
        G.Frames
          [
            {|{"event_type":"interaction.status_update","status":"requires_continuation","continuation_token":"stored-token","interaction_id":"hop-owner"}|};
            {|{"event_type":"interaction.completed","interaction":{"status":"requires_continuation"}}|};
          ];
        G.Frames [ completed () ];
      ]
  in
  let stored_request =
    {
      cont_request with
      G.options = { G.default_google_options with store = Some true };
    }
  in
  (match G.google_run_continuation ~send stored_request with
   | Ok _ ->
       assert (List.length !bodies = 2);
       let second = List.nth !bodies 1 in
       assert (field "input" second = None);
       assert (field "store" second = Some (Message.Bool true));
       assert (
         field "continuation_token" second
         = Some (Message.String "stored-token"));
       assert (
         field "previous_interaction_id" second
         = Some (Message.String "hop-owner"))
   | Error e -> failwith e.message);

  (* stops when a completed hop returns its own start token *)
  let bodies, send =
    scripted [ continue_with "repeat"; continue_with "repeat"; G.Frames [ completed () ] ]
  in
  (match G.google_run_continuation ~send cont_request with
   | Error e ->
       assert (
         List.map (fun body -> string_field "continuation_token" body) !bodies
         = [ None; Some "repeat" ]);
       assert (e.problem = "incomplete-stream")
   | Ok _ -> assert false);

  (* reconnects three times without progress, surfaces last disconnect *)
  let bodies, send =
    scripted
      [
        continue_with "repeat";
        G.Disconnect ([], "first connection reset");
        G.Frames [];
        G.Disconnect ([], "last connection reset");
        G.Frames [];
        G.Frames [ completed () ];
      ]
  in
  (match G.google_run_continuation ~send cont_request with
   | Error e ->
       assert (
         List.map (fun body -> string_field "continuation_token" body) !bodies
         = [ None; Some "repeat"; Some "repeat"; Some "repeat"; Some "repeat" ]);
       assert (e.problem = "incomplete-stream");
       assert (Provider_openai.contains_ci e.message "last connection reset");
       assert (G.is_retryable e)
   | Ok _ -> assert false);

  (* resets the reconnect budget after a new checkpoint *)
  let bodies, send =
    scripted
      [
        continue_with "first";
        G.Frames [];
        G.Frames [];
        G.Frames [];
        G.Frames [ checkpoint "new" ];
        G.Frames [];
        G.Frames [];
        G.Frames [];
        G.Frames [ completed () ];
      ]
  in
  (match G.google_run_continuation ~send cont_request with
   | Ok outcome ->
       assert (
         List.map (fun body -> string_field "continuation_token" body) !bodies
         = [
             None;
             Some "first";
             Some "first";
             Some "first";
             Some "first";
             Some "new";
             Some "new";
             Some "new";
             Some "new";
           ]);
       (match finish_of outcome.events with
        | Some (finish, _, _) -> assert (finish.reason = Turn.Stop)
        | None -> assert false)
   | Error e -> failwith e.message);

  (* HTTP error on continuation does not resume *)
  let bodies, send =
    scripted
      [
        continue_with "next-hop";
        G.Http_error (429, {|{"error":{"message":"Too many requests"}}|});
        G.Frames [ completed () ];
      ]
  in
  (match G.google_run_continuation ~send cont_request with
   | Error e ->
       assert (
         List.map (fun body -> string_field "continuation_token" body) !bodies
         = [ None; Some "next-hop" ]);
       assert (e.tag = "RateLimit");
       assert (e.status = Some 429);
       assert (G.is_retryable e)
   | Ok _ -> assert false);

  (* --- xAI Responses --- *)
  let xai_request messages =
    G.default_xai_request ~model:"grok-4.6" messages
  in
  let xai_body_of request =
    match G.xai_body request with Ok body -> body | Error e -> failwith e.message
  in

  (* composes baseline with xAI extensions: store false, encrypted include *)
  let body =
    xai_body_of (xai_request [ Provider_openai.User "Hello" ])
  in
  assert (field "store" body = Some (Message.Bool false));
  assert (
    field "include" body
    = Some (Message.Array [ Message.String "reasoning.encrypted_content" ]));

  (* opt out of encrypted reasoning *)
  let request = xai_request [ Provider_openai.User "Hello" ] in
  let body =
    xai_body_of
      {
        request with
        G.base =
          {
            request.base with
            Provider_responses.options =
              {
                request.base.options with
                Provider_responses.include_ = Some [];
              };
          };
      }
  in
  assert (field "store" body = Some (Message.Bool false));
  assert (field "include" body = None);

  (* top_k sent, penalties omitted *)
  let request = xai_request [ Provider_openai.User "Hello" ] in
  let body =
    xai_body_of
      {
        request with
        G.top_k = Some 20;
        base =
          {
            request.base with
            Provider_responses.presence_penalty = Some 0.5;
            frequency_penalty = Some 0.5;
          };
      }
  in
  assert (field "top_k" body = Some (Message.Int 20));
  assert (field "presence_penalty" body = None);
  assert (field "frequency_penalty" body = None);

  (* min_p from provider options *)
  let body =
    xai_body_of
      { (xai_request [ Provider_openai.User "Hello" ]) with G.min_p = Some 0.1 }
  in
  assert (field "min_p" body = Some (Message.Float 0.1));

  (* contextManagement rejected *)
  (match
     G.xai_body
       { (xai_request [ Provider_openai.User "Hello" ]) with
         G.context_management = true }
   with
   | Error e ->
       assert (
         Provider_openai.contains_ci e.message "explicit compaction")
   | Ok _ -> assert false);

  (* parses xAI reasoning summaries *)
  let events =
    match
      G.xai_parse_sse
        (sse
           [
             {|{"type":"response.output_item.added","item":{"type":"reasoning","id":"reasoning_1"}}|};
             {|{"type":"response.reasoning_summary_text.delta","item_id":"reasoning_1","summary_index":0,"delta":"Considering."}|};
             {|{"type":"response.output_item.done","item":{"type":"reasoning","id":"reasoning_1","encrypted_content":"opaque"}}|};
             {|{"type":"response.completed","response":{"id":"response_1"}}|};
           ])
    with
    | Ok events -> events
    | Error e -> failwith e.message
  in
  assert (reasoning_of_events events = "Considering.");
  assert (
    List.exists
      (function
        | Turn.Reasoning_end { native = Some [ ("xai", native) ]; _ } ->
            string_field "itemId" native = Some "reasoning_1"
            && string_field "reasoningEncryptedContent" native = Some "opaque"
        | _ -> false)
      events);

  (* routes reasoning summaries by output index *)
  let events =
    match
      G.xai_parse_sse
        (sse
           [
             {|{"type":"response.output_item.added","output_index":3,"item":{"type":"reasoning","id":"reasoning_1"}}|};
             {|{"type":"response.reasoning_summary_text.delta","output_index":3,"item_id":"wrong_reasoning","summary_index":0,"delta":"Considering."}|};
             {|{"type":"response.output_item.done","output_index":3,"item":{"type":"reasoning","id":"reasoning_1","encrypted_content":"opaque"}}|};
             {|{"type":"response.completed","response":{"id":"response_1"}}|};
           ])
    with
    | Ok events -> events
    | Error e -> failwith e.message
  in
  assert (reasoning_of_events events = "Considering.");

  (* replays xAI hosted tool items *)
  let item =
    Message.Object
      [
        ("type", Message.String "x_search_call");
        ("id", Message.String "x_search_1");
        ("status", Message.String "completed");
        ("action", Message.Object [ ("query", Message.String "news") ]);
      ]
  in
  let body =
    xai_body_of
      { (xai_request []) with G.hosted_replay = [ item ] }
  in
  assert (input_of body = [ item ]);

  (* shared + xAI hosted replay, OpenAI extensions rejected to user text *)
  let items =
    [
      Message.Object
        [
          ("type", Message.String "web_search_call");
          ("id", Message.String "ws_1");
          ("status", Message.String "completed");
        ];
      Message.Object
        [
          ("type", Message.String "image_generation_call");
          ("id", Message.String "ig_1");
          ("status", Message.String "completed");
          ("result", Message.String "AQID");
        ];
      Message.Object
        [
          ("type", Message.String "computer_call");
          ("id", Message.String "computer_1");
          ("status", Message.String "completed");
        ];
    ]
  in
  let body =
    xai_body_of { (xai_request []) with G.hosted_replay = items }
  in
  assert (
    input_of body
    = [
        List.nth items 0;
        List.nth items 1;
        Message.Object
          [
            ("type", Message.String "message");
            ("role", Message.String "user");
            ( "content",
              Message.Array
                [
                  Message.Object
                    [
                      ("type", Message.String "input_text");
                      ( "text",
                        Message.String (json_to_string (List.nth items 2)) );
                    ];
                ] );
          ];
      ]);

  (* untyped websocket error envelope classified *)
  let envelope =
    {|{"error":{"message":"Request validation error: {\"code\":\"400\",\"error\":\"Argument not supported: instructions and previous_response_id together\"}","type":"api_error"}}|}
  in
  let parser = G.create_xai_parser () in
  (match G.xai_step parser envelope with
   | Error e ->
       assert (e.tag = "Provider");
       assert (
         Provider_openai.contains_ci e.message
           "Argument not supported: instructions and previous_response_id together");
       assert (e.body = Some envelope)
   | Ok _ -> assert false);

  (* stored continuation drops instructions; unstored sends full *)
  let request = xai_request [ Provider_openai.User "First"; Provider_openai.User "Second" ] in
  let stored_body =
    xai_body_of
      {
        request with
        G.base =
          {
            request.base with
            Provider_responses.system = [ "You are terse." ];
            options =
              { request.base.options with Provider_responses.store = Some true };
          };
      }
  in
  let new_input =
    [
      Message.Object
        [
          ("type", Message.String "message");
          ("role", Message.String "user");
          ( "content",
            Message.Array
              [
                Message.Object
                  [
                    ("type", Message.String "input_text");
                    ("text", Message.String "Second");
                  ];
              ] );
        ];
    ]
  in
  (match
     G.xai_continuation_body stored_body ~previous_response_id:"resp_1"
       ~new_input
   with
   | Some continued ->
       assert (field "store" continued = Some (Message.Bool true));
       assert (
         field "previous_response_id" continued
         = Some (Message.String "resp_1"));
       assert (input_of continued = new_input);
       assert (
         field "include" continued
         = Some
             (Message.Array [ Message.String "reasoning.encrypted_content" ]))
   | None -> assert false);
  let unstored_body = xai_body_of request in
  assert (
    G.xai_continuation_body unstored_body ~previous_response_id:"resp_1"
      ~new_input
    = None);

  (* parses xAI hosted tool items *)
  let events =
    match
      G.xai_parse_sse
        (sse
           [
             {|{"type":"response.output_item.done","item":{"type":"x_search_call","id":"x_search_1","status":"completed","action":{"query":"news"}}}|};
             {|{"type":"response.completed","response":{"id":"response_1"}}|};
           ])
    with
    | Ok events -> events
    | Error e -> failwith e.message
  in
  assert (
    List.exists
      (function
        | Turn.Tool_call
            {
              id = "x_search_1";
              name = "x_search";
              input;
              providerExecuted = Some true;
              native = Some [ ("xai", native) ];
              _;
            } ->
            string_field "query" input = Some "news"
            && string_field "itemId" native = Some "x_search_1"
        | _ -> false)
      events);
  assert (
    List.exists
      (function
        | Turn.Tool_result { id = "x_search_1"; result; _ } ->
            string_field "type" result = Some "x_search_call"
        | _ -> false)
      events);

  (* video media lowering *)
  let video =
    {
      G.kind = "video";
      media_type = "video/mp4";
      data = None;
      uri = Some "https://example.com/clip.mp4";
      filename = None;
    }
  in
  (match G.xai_lower_media video with
   | Some json ->
       assert (string_field "type" json = Some "input_file");
       assert (string_field "filename" json = Some "file");
       assert (
         string_field "file_url" json = Some "https://example.com/clip.mp4")
   | None -> assert false);
  assert (G.xai_lower_media { video with G.kind = "image" } = None);

  print_endline "test_provider_google_inter ok"
