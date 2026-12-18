(* Ported from opencode packages/ai/test/provider/mistral-chat.test.ts
   (19 cases, each labeled with its original test name) plus the
   identity facts of providers/mistral.ts. The recorded cassette
   cases in mistral.recorded.test.ts need live recordings and are
   not ported; their shapes are covered by the mock cases here. *)

open Ocaml_opencode_lib

module M = Provider_mistral

let field = Provider_openai.field
let string_field = Provider_openai.string_field

let body_of request =
  match M.body request with Ok body -> body | Error e -> failwith e.message

let messages body =
  match field "messages" body with
  | Some (Message.Array items) -> items
  | _ -> assert false

let request messages =
  M.default_request ~provider:"mistral" ~model:"mistral-large-latest" messages

let chunk delta finish usage =
  let fields =
    [
      ( "choices",
        Message.Array
          [
            Message.Object
              [
                ("delta", delta);
                ( "finish_reason",
                  match finish with
                  | Some reason -> Message.String reason
                  | None -> Message.Null );
              ];
          ] );
    ]
  in
  let fields =
    match usage with
    | Some usage -> fields @ [ ("usage", usage) ]
    | None -> fields
  in
  Provider_openai.json_to_string (Message.Object fields)

let parse payloads =
  let parser = M.create_parser () in
  let rec go acc = function
    | [] -> (
        match M.finish_events parser with
        | Ok events -> Ok (acc @ events)
        | Error e -> Error e)
    | payload :: rest -> (
        match M.step parser payload with
        | Ok events -> go (acc @ events) rest
        | Error e -> Error e)
  in
  go [] payloads

let events_of payloads =
  match parse payloads with Ok events -> events | Error e -> failwith e.message

let text_of events =
  String.concat ""
    (List.filter_map
       (function Turn.Text_delta { text; _ } -> Some text | _ -> None)
       events)

let reasoning_of events =
  String.concat ""
    (List.filter_map
       (function Turn.Reasoning_delta { text; _ } -> Some text | _ -> None)
       events)

let tool_calls events =
  List.filter_map
    (function
      | Turn.Tool_call { id; name; input; _ } -> Some (id, name, input)
      | _ -> None)
    events

let finish_of events =
  List.find_map
    (function Turn.Finish { finish; usage; _ } -> Some (finish, usage) | _ -> None)
    events

let () =
  (* mistral-chat.test.ts: exposes native provider and protocol identities *)
  assert (M.adapter = "mistral-chat");
  assert (M.api_name = "mistral-chat");
  assert (M.provider_id = "mistral");
  assert (M.metadata_key = "mistral");
  assert (M.env_var = "MISTRAL_API_KEY");
  assert (M.default_base_url = "https://api.mistral.ai/v1");
  assert (M.path = "/chat/completions");

  (* mistral-chat.test.ts: lowers native messages, media, tool
     choice, options, and replay IDs *)
  let body =
    body_of
      {
        (request
           [
             M.System "Updated";
             M.User
               [
                 M.Text "Inspect";
                 M.Media
                   { media_type = "image/png"; source = M.Base64 "aW1hZ2U=" };
                 M.Media
                   {
                     media_type = "application/pdf";
                     source = M.Base64 "cGRm";
                   };
               ];
             M.Assistant
               [
                 M.AReasoning { text = "Think"; native_thinking = None };
                 M.AText "Calling";
                 M.ATool_call
                   {
                     id = "call.same-prefix-1";
                     name = "lookup";
                     input = Message.Object [ ("city", Message.String "Paris") ];
                     native = None;
                   };
                 M.ATool_call
                   { id = "call.same-prefix-2"; name = "other"; input = Message.Object []; native = None };
               ];
             M.Tool_results
               [
                 {
                   id = "call.same-prefix-1";
                   name = "lookup";
                   result = `Json (Message.Object [ ("ok", Message.Bool true) ]);
                 };
               ];
           ])
        with
        M.system = [ "Initial\nKeep this newline."; "Second instructions." ];
        tools =
          [
            {
              Provider_openai.name = "lookup";
              description = "Look up a city";
              input_schema = Message.Object [ ("type", Message.String "object") ];
              async_ = None;
              native = None;
            freeform = None;
            };
            {
              Provider_openai.name = "other";
              description = "Other operation";
              input_schema = Message.Object [];
              async_ = None;
              native = None;
            freeform = None;
            };
          ];
        tool_choice = Some (Provider_openai.Function "lookup");
        affinity = Some "session-1";
        max_tokens = Some 64;
        seed = Some 7;
        temperature = Some 0.2;
        top_p = Some 0.8;
        frequency_penalty = Some 0.1;
        presence_penalty = Some 0.3;
        stop = Some [ "done" ];
        options =
          {
            M.default_options with
            safe_prompt = Some true;
            document_image_limit = Some 3.;
            document_page_limit = Some 8.;
            parallel_tool_calls = Some false;
            reasoning_effort = Some "high";
          };
      }
  in
  assert (string_field "model" body = Some "mistral-large-latest");
  assert (field "stream" body = Some (Message.Bool true));
  assert (field "max_tokens" body = Some (Message.Int 64));
  assert (field "random_seed" body = Some (Message.Int 7));
  assert (string_field "prompt_cache_key" body = Some "session-1");
  assert (field "safe_prompt" body = Some (Message.Bool true));
  assert (field "parallel_tool_calls" body = Some (Message.Bool false));
  assert (string_field "reasoning_effort" body = Some "high");
  (match field "tools" body with
   | Some (Message.Array [ first; second ]) ->
       let fn tool = Option.get (field "function" tool) in
       assert (field "strict" (fn first) = Some (Message.Bool false));
       (* parameters is the input schema verbatim, {} included *)
       assert (field "parameters" (fn second) = Some (Message.Object []))
   | _ -> assert false);
  (match field "tool_choice" body with
   | Some choice ->
       assert (string_field "type" choice = Some "function");
       assert (
         string_field "name" (Option.get (field "function" choice))
         = Some "lookup")
   | None -> assert false);
  let msgs = messages body in
  assert (List.length msgs = 5);
  (match msgs with
   | system :: update :: user :: assistant :: tool_result :: _ ->
       (match field "content" system with
        | Some (Message.Array [ first; _ ]) ->
            assert (string_field "text" first = Some "Initial\nKeep this newline.")
        | _ -> assert false);
       assert (
         string_field "content" update
         = Some "<system-update>\nUpdated\n</system-update>");
       (match field "content" user with
        | Some (Message.Array [ _; image; document ]) ->
            assert (
              string_field "image_url" image
              = Some "data:image/png;base64,aW1hZ2U=");
            assert (
              string_field "document_url" document
              = Some "data:application/pdf;base64,cGRm")
        | _ -> assert false);
       assert (string_field "content" assistant = Some "Calling");
       let ids =
         match field "tool_calls" assistant with
         | Some (Message.Array calls) ->
             List.map (fun call -> Option.get (string_field "id" call)) calls
         | _ -> assert false
       in
       assert (List.length ids = 2);
       assert (List.for_all M.valid_tool_id ids);
       assert (List.nth ids 0 <> List.nth ids 1);
       assert (string_field "tool_call_id" tool_result = Some (List.nth ids 0));
       assert (string_field "name" tool_result = Some "lookup")
   | _ -> assert false);

  (* mistral-chat.test.ts: preserves valid replay IDs *)
  let body =
    body_of
      (request
         [
           M.Assistant
             [
               M.ATool_call
                 { id = "Ab12Cd34E"; name = "lookup"; input = Message.Object []; native = None };
             ];
           M.Tool_results
             [ { id = "Ab12Cd34E"; name = "lookup"; result = `Json (Message.String "ok") } ];
         ])
  in
  (match messages body with
   | [ assistant; tool_result ] ->
       (match field "tool_calls" assistant with
        | Some (Message.Array [ call ]) ->
            assert (string_field "id" call = Some "Ab12Cd34E")
        | _ -> assert false);
       assert (string_field "tool_call_id" tool_result = Some "Ab12Cd34E")
   | _ -> assert false);

  (* mistral-chat.test.ts: applies trailing prefix, cache, and
     reasoning options without changing earlier assistants *)
  let body =
    body_of
      {
        (request
           [
             M.Assistant [ M.AText "Earlier" ];
             M.User [ M.Text "Continue" ];
             M.Assistant [ M.AText "Prefix" ];
           ])
        with
        M.affinity = Some "common-key";
        options =
          {
            M.default_options with
            prompt_cache_key = Some "native-key";
            prompt_mode_reasoning = true;
          };
      }
  in
  assert (string_field "prompt_cache_key" body = Some "native-key");
  assert (string_field "prompt_mode" body = Some "reasoning");
  (match messages body with
   | [ earlier; _; prefix ] ->
       assert (field "prefix" earlier = None);
       assert (field "prefix" prefix = Some (Message.Bool true))
   | _ -> assert false);
  let body =
    body_of
      (request
         [
           M.User [ M.Text "Continue" ];
           M.Assistant [ M.AText "Prefix" ];
           M.Assistant
             [
               M.AReasoning
                 { text = "Dropped unsigned reasoning"; native_thinking = None };
             ];
         ])
  in
  (match messages body with
   | [ _; prefix ] -> assert (field "prefix" prefix = Some (Message.Bool true))
   | _ -> assert false);
  let uncached =
    body_of
      {
        (request [ M.User [ M.Text "Hello" ] ]) with
        M.affinity = Some "common-key";
        cache_none = true;
        options =
          { M.default_options with prompt_cache_key = Some "native-key" };
      }
  in
  assert (field "prompt_cache_key" uncached = None);
  let unsupported =
    body_of
      {
        (request [ M.User [ M.Text "Hello" ] ]) with
        M.affinity = Some "common-key";
        cache_affinity = Some false;
        options =
          { M.default_options with prompt_cache_key = Some "native-key" };
      }
  in
  assert (field "prompt_cache_key" unsupported = None);
  let long_key = String.concat "" (List.init 10 (fun _ -> "cache-key-")) in
  let unbounded =
    body_of
      {
        (request [ M.User [ M.Text "Hello" ] ]) with
        M.affinity = Some long_key;
      }
  in
  assert (string_field "prompt_cache_key" unbounded = Some long_key);
  (match
     M.body
       {
         (request [ M.User [ M.Text "Hello" ] ]) with
         M.options =
           {
             M.default_options with
             reasoning_effort = Some "high";
             prompt_mode_reasoning = true;
           };
       }
   with
   | Error e ->
       assert (Provider_openai.contains_ci e.message "mutually exclusive")
   | Ok _ -> assert false);

  (* mistral-chat.test.ts: omits empty assistant history unless it
     carries a tool call *)
  let body =
    body_of
      (request
         [
           M.Assistant [ M.AText " \n " ];
           M.Assistant [ M.AReasoning { text = "\t"; native_thinking = None } ];
           M.Assistant
             [
               M.AReasoning
                 {
                   text = "Foreign reasoning without mistral metadata";
                   native_thinking = None;
                 };
             ];
           M.Assistant
             [
               M.ATool_call
                 { id = "Ab12Cd34E"; name = "lookup"; input = Message.Object []; native = None };
             ];
         ])
  in
  (match messages body with
   | [ only ] ->
       assert (string_field "content" only = Some "");
       (match field "tool_calls" only with
        | Some (Message.Array [ call ]) ->
            assert (string_field "id" call = Some "Ab12Cd34E");
            assert (
              string_field "arguments" (Option.get (field "function" call))
              = Some "{}")
        | _ -> assert false)
   | _ -> assert false);

  (* mistral-chat.test.ts: preserves remote media URLs and
     structured tool-result media *)
  let body =
    body_of
      (request
         [
           M.User
             [
               M.Media
                 {
                   media_type = "image/png";
                   source = M.Url "https://assets.example.test/input.png";
                 };
               M.Media { media_type = "audio/wav"; source = M.Base64 "UklGRg==" };
             ];
           M.Tool_results
             [
               {
                 id = "Ab12Cd34E";
                 name = "inspect";
                 result =
                   `Content
                     [
                       M.CText "Result";
                       M.CFile
                         {
                           mime = "image/jpeg";
                           uri = "https://assets.example.test/output.jpg";
                           name = None;
                         };
                       M.CFile
                         { mime = "application/pdf"; uri = "cGRm"; name = None };
                       M.CFile
                         {
                           mime = "audio/mpeg";
                           uri = "data:audio/mpeg;base64,SUQz";
                           name = None;
                         };
                     ];
               };
             ];
         ])
  in
  (match messages body with
   | [ user; tool_result ] ->
       (match field "content" user with
        | Some (Message.Array [ image; audio ]) ->
            assert (
              string_field "image_url" image
              = Some "https://assets.example.test/input.png");
            assert (string_field "input_audio" audio = Some "UklGRg==")
        | _ -> assert false);
       (match field "content" tool_result with
        | Some (Message.Array [ _; image; document; audio ]) ->
            assert (
              string_field "image_url" image
              = Some "https://assets.example.test/output.jpg");
            assert (
              string_field "document_url" document
              = Some "data:application/pdf;base64,cGRm");
            assert (string_field "input_audio" audio = Some "SUQz")
        | _ -> assert false)
   | _ -> assert false);

  (* mistral-chat.test.ts: concatenates text-only user and tool
     content without separators *)
  let body =
    body_of
      (request
         [
           M.User [ M.Text "first"; M.Text "second" ];
           M.Tool_results
             [
               {
                 id = "Ab12Cd34E";
                 name = "lookup";
                 result = `Content [ M.CText "third"; M.CText "fourth" ];
               };
             ];
         ])
  in
  (match messages body with
   | [ user; tool_result ] ->
       assert (string_field "content" user = Some "firstsecond");
       assert (string_field "content" tool_result = Some "thirdfourth")
   | _ -> assert false);

  (* mistral-chat.test.ts: streams ordered thinking and text and
     replays native thinking metadata *)
  let thinking_chunk fields =
    chunk
      (Message.Object
         [ ("content", Message.Array [ Message.Object fields ]) ])
      None None
  in
  let events =
    events_of
      [
        thinking_chunk
          [
            ("type", Message.String "thinking");
            ("thinking", Message.Array []);
            ("marker", Message.String "empty");
          ];
        thinking_chunk
          [
            ("type", Message.String "thinking");
            ( "thinking",
              Message.Array
                [
                  Message.Object
                    [ ("type", Message.String "text"); ("text", Message.String "Con") ];
                ] );
          ];
        thinking_chunk
          [
            ("type", Message.String "thinking");
            ( "thinking",
              Message.Array
                [
                  Message.Object
                    [
                      ("type", Message.String "text");
                      ("text", Message.String "sider");
                    ];
                ] );
            ("closed", Message.Bool true);
          ];
        chunk
          (Message.Object
             [
               ( "content",
                 Message.Array
                   [
                     Message.Object
                       [
                         ("type", Message.String "text");
                         ("text", Message.String "Answer");
                       ];
                   ] );
             ])
          None None;
        chunk (Message.Object []) (Some "stop") None;
      ]
  in
  assert (reasoning_of events = "Consider");
  assert (text_of events = "Answer");
  let native_thinking =
    List.find_map
      (function
        | Turn.Reasoning_end { native = Some native; _ } ->
            List.assoc_opt "mistral" native
            |> Option.map (fun m -> Option.get (field "thinking" m))
        | _ -> None)
      events
  in
  let native_thinking = Option.get native_thinking in
  assert (string_field "marker" native_thinking = Some "empty");
  assert (field "closed" native_thinking = Some (Message.Bool true));
  let replay =
    body_of
      (request
         [
           M.Assistant
             [
               M.AReasoning
                 { text = "Consider"; native_thinking = Some native_thinking };
               M.AText "Answer";
             ];
         ])
  in
  (match messages replay with
   | [ assistant ] ->
       assert (field "prefix" assistant = Some (Message.Bool true));
       (match field "content" assistant with
        | Some (Message.Array [ thinking; text ]) ->
            assert (string_field "type" thinking = Some "thinking");
            assert (string_field "text" text = Some "Answer")
        | _ -> assert false)
   | _ -> assert false);

  (* mistral-chat.test.ts: replays metadata-only native thinking *)
  let events =
    events_of
      [
        thinking_chunk
          [
            ("type", Message.String "thinking");
            ("thinking", Message.Array []);
            ("marker", Message.String "opaque");
          ];
        chunk (Message.Object []) (Some "stop") None;
      ]
  in
  assert (reasoning_of events = "");
  assert (
    List.exists
      (function Turn.Reasoning_start _ -> true | _ -> false)
      events);
  let native_thinking =
    List.find_map
      (function
        | Turn.Reasoning_end { native = Some native; text; _ } ->
            assert (text = Some "");
            List.assoc_opt "mistral" native
            |> Option.map (fun m -> Option.get (field "thinking" m))
        | _ -> None)
      events
    |> Option.get
  in
  assert (string_field "marker" native_thinking = Some "opaque");

  (* mistral-chat.test.ts: merges indexed argument fragments with
     missing continuation identity *)
  let tool_chunk calls finish =
    chunk
      (Message.Object [ ("tool_calls", Message.Array calls) ])
      finish None
  in
  let tool_delta ?index ?id ?name arguments =
    let fields = [] in
    let fields =
      match index with
      | Some index -> fields @ [ ("index", Message.Int index) ]
      | None -> fields
    in
    let fields =
      match id with
      | Some id -> fields @ [ ("id", id) ]
      | None -> fields
    in
    let fn =
      (match name with
       | Some name -> [ ("name", Message.String name) ]
       | None -> [])
      @ [ ("arguments", arguments) ]
    in
    Message.Object (fields @ [ ("function", Message.Object fn) ])
  in
  let events =
    events_of
      [
        tool_chunk
          [
            tool_delta ~index:0 ~id:(Message.String "Ab12Cd34E") ~name:"lookup"
              (Message.String "{\"city\":");
          ]
          None;
        tool_chunk
          [ tool_delta ~index:0 ~name:"" (Message.String "\"Paris\"}") ]
          None;
        chunk (Message.Object []) (Some "tool_calls") None;
      ]
  in
  (match tool_calls events with
   | [ (id, name, input) ] ->
       assert (id = "Ab12Cd34E" && name = "lookup");
       assert (string_field "city" input = Some "Paris")
   | _ -> assert false);
  let kinds =
    List.filter_map
      (function
        | Turn.Tool_input_start _ -> Some "tool-input-start"
        | Turn.Tool_input_delta _ -> Some "tool-input-delta"
        | Turn.Tool_input_end _ -> Some "tool-input-end"
        | Turn.Tool_call _ -> Some "tool-call"
        | _ -> None)
      events
  in
  assert (
    kinds
    = [
        "tool-input-start";
        "tool-input-delta";
        "tool-input-delta";
        "tool-input-end";
        "tool-call";
      ]);

  (* mistral-chat.test.ts: normalizes stop to tool calls when a
     hosted model emits indexed tool fragments *)
  let events =
    events_of
      [
        tool_chunk
          [
            tool_delta ~index:0
              ~id:(Message.String "chatcmpl-tool-8cc4d8f9f07b298a")
              ~name:"lookup" (Message.String "{\"city\":\"");
          ]
          None;
        tool_chunk
          [ tool_delta ~index:0 ~name:"" (Message.String "Paris\"}") ]
          None;
        chunk (Message.Object []) (Some "stop") None;
      ]
  in
  (match finish_of events with
   | Some (finish, _) ->
       assert (finish.reason = Turn.Tool_calls);
       assert (finish.raw = Some "stop")
   | None -> assert false);
  assert (List.length (tool_calls events) = 1);

  (* mistral-chat.test.ts: generates a stable ID when the first
     indexed fragment has null identity *)
  let events =
    events_of
      [
        tool_chunk
          [
            tool_delta ~index:0 ~id:Message.Null ~name:"lookup"
              (Message.Object [ ("city", Message.String "Paris") ]);
          ]
          None;
        chunk (Message.Object []) (Some "tool_calls") None;
      ]
  in
  (match tool_calls events with
   | [ (id, name, input) ] ->
       assert (M.valid_tool_id id && name = "lookup");
       assert (string_field "city" input = Some "Paris")
   | _ -> assert false);

  (* mistral-chat.test.ts: generates distinct IDs for parallel null
     and literal-null identities *)
  let events =
    events_of
      [
        tool_chunk
          [
            tool_delta ~index:0 ~id:Message.Null ~name:"first"
              (Message.Object []);
            tool_delta ~index:1 ~id:(Message.String "null") ~name:"second"
              (Message.Object []);
          ]
          None;
        chunk (Message.Object []) (Some "tool_calls") None;
      ]
  in
  (match tool_calls events with
   | [ (first, _, _); (second, _, _) ] ->
       assert (M.valid_tool_id first && M.valid_tool_id second);
       assert (first <> second)
   | _ -> assert false);

  (* mistral-chat.test.ts: keeps parallel indexed calls independent *)
  let events =
    events_of
      [
        tool_chunk
          [
            tool_delta ~index:0 ~id:(Message.String "Ab12Cd34E") ~name:"first"
              (Message.String "{\"n\":");
            tool_delta ~index:1 ~id:(Message.String "Fg56Hi78J") ~name:"second"
              (Message.String "{\"n\":");
          ]
          None;
        tool_chunk
          [
            tool_delta ~index:0 (Message.String "1}");
            tool_delta ~index:1 (Message.String "2}");
          ]
          None;
        chunk (Message.Object []) (Some "tool_calls") None;
      ]
  in
  (match tool_calls events with
   | [ (_, "first", first); (_, "second", second) ] ->
       assert (field "n" first = Some (Message.Int 1));
       assert (field "n" second = Some (Message.Int 2))
   | _ -> assert false);

  (* mistral-chat.test.ts: correlates parallel identity-less
     fragments by batch position *)
  let events =
    events_of
      [
        tool_chunk
          [
            tool_delta ~name:"first" (Message.String "{\"n\":");
            tool_delta ~name:"second" (Message.String "{\"n\":");
          ]
          None;
        tool_chunk
          [ tool_delta (Message.String "1}"); tool_delta (Message.String "2}") ]
          None;
        chunk (Message.Object []) (Some "tool_calls") None;
      ]
  in
  (match tool_calls events with
   | [ (_, "first", first); (_, "second", second) ] ->
       assert (field "n" first = Some (Message.Int 1));
       assert (field "n" second = Some (Message.Int 2))
   | _ -> assert false);

  (* mistral-chat.test.ts: maps usage variants and clamps cache reads *)
  List.iter
    (fun (usage, cached) ->
      let events =
        events_of [ chunk (Message.Object []) (Some "stop") (Some usage) ]
      in
      match finish_of events with
      | Some (_, Some usage) ->
          assert (usage.inputTokens = Some 5.);
          assert (usage.outputTokens = Some 2.);
          assert (usage.totalTokens = Some 7.);
          assert (usage.cacheReadInputTokens = Some cached)
      | _ -> assert false)
    [
      ( Message.Object
          [
            ("prompt_tokens", Message.Int 5);
            ("completion_tokens", Message.Int 2);
            ("total_tokens", Message.Int 7);
            ("num_cached_tokens", Message.Int 9);
          ],
        5. );
      ( Message.Object
          [
            ("prompt_tokens", Message.Int 5);
            ("completion_tokens", Message.Int 2);
            ( "prompt_token_details",
              Message.Object [ ("cached_tokens", Message.Int 2) ] );
          ],
        2. );
      ( Message.Object
          [
            ("prompt_tokens", Message.Int 5);
            ("completion_tokens", Message.Int 2);
            ( "prompt_tokens_details",
              Message.Object [ ("cached_tokens", Message.Int 3) ] );
          ],
        3. );
    ];

  (* mistral-chat.test.ts: maps finish reasons and does not
     finalize truncated tool calls *)
  List.iter
    (fun (raw, reason) ->
      let events =
        events_of [ chunk (Message.Object []) (Some raw) None ]
      in
      match finish_of events with
      | Some (finish, _) ->
          assert (finish.reason = reason);
          assert (finish.raw = Some raw)
      | None -> assert false)
    [
      ("stop", Turn.Stop);
      ("model_length", Turn.Length);
      ("tool_calls", Turn.Tool_calls);
      ("future_reason", Turn.Unknown);
    ];
  List.iter
    (fun raw ->
      match parse [ chunk (Message.Object []) (Some raw) None ] with
      | Error e ->
          assert (e.message = "Mistral Chat stopped with " ^ raw)
      | Ok _ -> assert false)
    [ "error"; "network_error" ];
  let events =
    events_of
      [
        tool_chunk
          [
            tool_delta ~index:0 ~id:(Message.String "Ab12Cd34E") ~name:"lookup"
              (Message.String "{\"city\":");
          ]
          None;
        chunk (Message.Object []) (Some "length") None;
      ]
  in
  (match finish_of events with
   | Some (finish, _) -> assert (finish.reason = Turn.Length)
   | None -> assert false);
  assert (tool_calls events = []);
  assert (
    not
      (List.exists
         (function Turn.Tool_input_end _ -> true | _ -> false)
         events));

  (* mistral-chat.test.ts: ignores non-text output parts and
     rejects invalid stream endings *)
  let events =
    events_of
      [
        chunk (Message.Object [ ("content", Message.Null) ]) None None;
        chunk
          (Message.Object
             [
               ( "content",
                 Message.Array
                   [
                     Message.Object
                       [
                         ("type", Message.String "reference");
                         ("reference_ids", Message.Array [ Message.Int 1 ]);
                       ];
                     Message.Object
                       [
                         ("type", Message.String "image_url");
                         ( "image_url",
                           Message.String "https://example.test/image.png" );
                       ];
                     Message.Object
                       [
                         ("type", Message.String "text");
                         ("text", Message.String "Answer");
                       ];
                   ] );
             ])
          None None;
        chunk (Message.Object []) (Some "stop") None;
      ]
  in
  assert (text_of events = "Answer");
  (match
     parse
       [
         chunk
           (Message.Object [ ("content", Message.String "partial") ])
           None None;
       ]
   with
   | Error e ->
       assert (Provider_openai.contains_ci e.message "without finish_reason")
   | Ok _ -> assert false);
  (match
     parse
       [
         chunk (Message.Object []) (Some "stop") None;
         chunk
           (Message.Object
              [
                ( "content",
                  Message.Array
                    [
                      Message.Object
                        [
                          ("type", Message.String "text");
                          ("text", Message.String "late");
                        ];
                    ] );
              ])
           None None;
       ]
   with
   | Error e ->
       assert (
         Provider_openai.contains_ci e.message "content after the finish reason")
   | Ok _ -> assert false);

  (* mistral-chat.test.ts: uses environment bearer auth and custom
     package settings — transport/auth wiring is outside this
     adapter; the identity facts it relies on are asserted here. *)
  assert (M.env_var = "MISTRAL_API_KEY");
  assert (M.default_base_url ^ M.path = "https://api.mistral.ai/v1/chat/completions");
  let body =
    body_of
      {
        (request [ M.User [ M.Text "Hello" ] ]) with
        M.options = { M.default_options with safe_prompt = Some true };
      }
  in
  assert (field "safe_prompt" body = Some (Message.Bool true));

  print_endline "test_provider_mistral ok"
