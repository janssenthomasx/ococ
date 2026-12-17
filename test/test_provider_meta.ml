open Ocaml_opencode_lib

(* Ported from opencode packages/ai/test/provider/meta.test.ts and
   meta-capabilities.test.ts (recorded cassettes replaced with the
   same inline SSE fixtures; no network). *)

let field = Provider_meta.field
let string_field = Provider_meta.string_field

let responses_request ?options messages =
  let request =
    Provider_responses.default_request ~provider:"meta"
      ~model:"muse-spark-1.3" messages
  in
  match options with
  | None -> request
  | Some options -> { request with Provider_responses.options }

let () =
  (* meta.test: composes baseline protocols with provider-owned
     endpoints and defaults. *)
  assert (Provider_meta.provider_id = "meta");
  assert (Provider_meta.default_base_url = "https://api.meta.ai/v1");
  assert (Provider_meta.metadata_key = "meta");
  assert (Provider_meta.responses_adapter = "meta-responses");
  assert (Provider_meta.responses_path = "/responses");
  assert (Provider_meta.chat_path = "/chat/completions");
  assert (Provider_meta.messages_path = "/messages");
  assert (Provider_meta.env_var = "META_API_KEY");
  (match
     Provider_meta.responses_body
       (responses_request [ Provider_openai.User "Hello" ])
       []
   with
  | Ok body ->
      assert (field "store" body = Some (Message.Bool false));
      assert (
        field "include" body
        = Some (Message.Array [ Message.String "reasoning.encrypted_content" ]));
      assert (field "reasoning" body = None)
  | Error _ -> assert false);
  (* meta.test: Responses stays on HTTP (no WebSocket transport). *)
  assert (Provider_meta.responses_transport = "http");
  let hello_sse =
    "data: {\"type\":\"response.created\",\"response\":{\"id\":\"resp_http\"}}\n\n"
    ^ "data: {\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"id\":\"msg_http\",\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"Hello\"}]}}\n\n"
    ^ "data: {\"type\":\"response.completed\",\"response\":{\"id\":\"resp_http\"}}\n\n"
  in
  (match Provider_meta.parse_sse hello_sse with
  | Ok events ->
      assert (
        List.exists
          (function
            | Turn.Text_end { text = Some "Hello"; _ } -> true | _ -> false)
          events);
      assert (
        List.exists
          (function Turn.Finish _ -> true | _ -> false)
          events)
  | Error _ -> assert false);
  (* meta.test: package selectors preserve overrides and Chat token
     policy on custom endpoints. *)
  let options =
    {
      Provider_responses.default_options with
      store = Some true;
      include_ = Some [];
      reasoning_effort = Some "future-effort";
    }
  in
  (match
     Provider_meta.responses_body
       {
         (responses_request ~options [ Provider_openai.User "Hello" ]) with
         max_output_tokens = Some 64;
       }
       []
   with
  | Ok body ->
      assert (field "store" body = Some (Message.Bool true));
      assert (field "max_output_tokens" body = Some (Message.Int 64));
      assert (field "include" body = None);
      (match field "reasoning" body with
      | Some reasoning ->
          assert (string_field "effort" reasoning = Some "future-effort")
      | None -> assert false)
  | Error _ -> assert false);
  let chat_body =
    Provider_meta.chat_body
      {
        (Provider_openai.default_request ~provider:"meta"
           ~model:"future-model" [ Provider_openai.User "Hello" ]) with
        max_tokens = Some 64;
        reasoning_effort = Some "future-effort";
      }
  in
  assert (field "max_completion_tokens" chat_body = Some (Message.Int 64));
  assert (field "max_tokens" chat_body = None);
  assert (field "store" chat_body = None);
  assert (string_field "reasoning_effort" chat_body = Some "future-effort");
  assert (Provider_meta.chat_max_tokens_field = "max_completion_tokens");
  assert Provider_meta.chat_cache_affinity;
  (* meta-capabilities: Messages lowers native search alongside
     ordinary functions, adaptive thinking omitted by default. *)
  assert (Provider_meta.messages_headers = []);
  let lookup =
    Provider_meta.function_tool
      {
        Provider_openai.name = "lookup";
        description = "Lookup";
        input_schema = Message.Object [ ("type", Message.String "object") ];
        async_ = None;
        native = None;
      freeform = None;
      }
  in
  let search =
    Provider_meta.web_search
      ~user_location:
        {
          Provider_meta.city = None;
          region = None;
          country = Some "US";
          timezone = None;
        }
      ()
  in
  (match
     Provider_meta.messages_body ~effort:"low"
       {
         (Provider_anthropic.default_request ~model:"muse-spark-1.3"
            [ Provider_anthropic.User "Search" ]) with
         max_tokens = Some 1024;
       }
       [ search; lookup ]
   with
  | Ok body -> (
      assert (field "max_tokens" body = Some (Message.Int 1024));
      (match field "thinking" body with
      | Some thinking ->
          assert (string_field "type" thinking = Some "adaptive");
          assert (string_field "display" thinking = Some "omitted")
      | None -> assert false);
      (match field "output_config" body with
      | Some config -> assert (string_field "effort" config = Some "low")
      | None -> assert false);
      match field "tools" body with
      | Some (Message.Array [ search_tool; lookup_tool ]) ->
          assert (string_field "type" search_tool = Some "web_search");
          assert (string_field "name" search_tool = Some "web_search");
          (match field "user_location" search_tool with
          | Some location ->
              assert (string_field "type" location = Some "approximate");
              assert (string_field "country" location = Some "US")
          | None -> assert false);
          assert (string_field "name" lookup_tool = Some "lookup")
      | _ -> assert false)
  | Error _ -> assert false);
  (* Responses native tools lower verbatim (web_search with
     search_context_size, image_generation options). *)
  (match
     Provider_meta.responses_body
       (responses_request [ Provider_openai.User "Search" ])
       [
         Provider_meta.web_search ~search_context_size:"low" ();
         Provider_meta.image_generation ~size:"1024x1024"
           ~output_format:"png" ~enable_web_search:true ();
       ]
   with
  | Ok body -> (
      match field "tools" body with
      | Some (Message.Array [ search_tool; image_tool ]) ->
          assert (string_field "type" search_tool = Some "web_search");
          assert (
            string_field "search_context_size" search_tool = Some "low");
          assert (string_field "type" image_tool = Some "image_generation");
          assert (string_field "size" image_tool = Some "1024x1024");
          assert (field "enable_web_search" image_tool = Some (Message.Bool true))
      | _ -> assert false)
  | Error _ -> assert false);
  (* meta-capabilities: rejects unsupported native tools instead of
     sending them as local functions (foreign native, image tool on
     Messages, searchContextSize on Messages). *)
  let foreign =
    {
      Provider_meta.name = "foreign";
      description = "Foreign tool";
      input_schema = Message.Object [];
      native =
        Some (Message.Object [ ("type", Message.String "other_search") ]);
      async_ = None;
      freeform = None;
    }
  in
  (match
     Provider_meta.responses_body
       (responses_request [ Provider_openai.User "Hello" ])
       [ foreign ]
   with
  | Error e -> assert (e.Provider_openai.problem = "invalid-request")
  | Ok _ -> assert false);
  (match
     Provider_meta.messages_body
       (Provider_anthropic.default_request ~model:"muse-spark-1.3"
          [ Provider_anthropic.User "Hello" ])
       [ Provider_meta.image_generation () ]
   with
  | Error e -> assert (e.Provider_openai.problem = "invalid-request")
  | Ok _ -> assert false);
  (match
     Provider_meta.messages_body
       (Provider_anthropic.default_request ~model:"muse-spark-1.3"
          [ Provider_anthropic.User "Hello" ])
       [ Provider_meta.web_search ~search_context_size:"low" () ]
   with
  | Error e ->
      assert (
        e.Provider_openai.message
        = "Meta Messages does not support searchContextSize")
  | Ok _ -> assert false);
  (* meta-messages: video blocks hoist out of user tool_results. *)
  let video =
    Message.Object
      [
        ("type", Message.String "video");
        ("source", Message.Object [ ("url", Message.String "v.mp4") ]);
      ]
  in
  let message =
    Message.Object
      [
        ("role", Message.String "user");
        ( "content",
          Message.Array
            [
              Message.Object
                [
                  ("type", Message.String "tool_result");
                  ("tool_use_id", Message.String "call_1");
                  ( "content",
                    Message.Array
                      [
                        Message.Object
                          [
                            ("type", Message.String "text");
                            ("text", Message.String "done");
                          ];
                        video;
                      ] );
                ];
            ] );
      ]
  in
  (match field "content" (Provider_meta.hoist_videos message) with
  | Some (Message.Array [ tool_result; hoisted ]) ->
      assert (hoisted = video);
      (match field "content" tool_result with
      | Some (Message.Array [ only ]) ->
          assert (string_field "type" only = Some "text")
      | _ -> assert false)
  | _ -> assert false);
  (* meta-capabilities: terminal image output recovered once, with
     or without streamed items; signed replay handle. *)
  let image_item =
    "{\"type\":\"image_generation_call\",\"id\":\"ig_signed\",\"status\":\"completed\",\"result\":\"iVBORw0KGgo=\"}"
  in
  List.iter
    (fun streamed ->
      let sse =
        "data: {\"type\":\"response.created\",\"response\":{\"id\":\"resp_image\"}}\n\n"
        ^ (if streamed then
             "data: {\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":"
             ^ image_item ^ "}\n\n"
             ^ "data: {\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":"
             ^ image_item ^ "}\n\n"
           else "")
        ^ "data: {\"type\":\"response.completed\",\"response\":{\"id\":\"resp_image\",\"output\":["
        ^ image_item ^ "]}}\n\n"
      in
      match Provider_meta.parse_sse sse with
      | Ok events ->
          let results =
            List.filter
              (function Turn.Tool_result _ -> true | _ -> false)
              events
          in
          assert (List.length results = 1);
          assert (
            List.length
              (List.filter (function Turn.Finish _ -> true | _ -> false) events)
            = 1);
          (match results with
          | [ Turn.Tool_result { result; providerExecuted; _ } ] ->
              assert (providerExecuted = Some true);
              assert (string_field "type" result = Some "content");
              (match field "value" result with
              | Some (Message.Array [ file ]) ->
                  assert (string_field "type" file = Some "file");
                  assert (string_field "mime" file = Some "image/png");
                  assert (
                    string_field "uri" file
                    = Some "data:image/png;base64,iVBORw0KGgo=")
              | _ -> assert false)
          | _ -> assert false)
      | Error _ -> assert false)
    [ false; true ];
  let replay = Provider_meta.image_replay_item "ig_signed" in
  assert (string_field "type" replay = Some "image_generation_call");
  assert (string_field "id" replay = Some "ig_signed");
  assert (string_field "status" replay = Some "completed");
  assert (field "result" replay = Some Message.Null);
  assert (Provider_meta.is_image_item replay);
  (* meta-capabilities: malformed image data from terminal-only
     output is an invalid-output error. *)
  let bad_sse =
    "data: {\"type\":\"response.completed\",\"response\":{\"id\":\"resp_invalid\",\"output\":[{\"type\":\"image_generation_call\",\"id\":\"ig_invalid\",\"result\":\"!not-base64!\"}]}}\n\n"
  in
  (match Provider_meta.parse_sse bad_sse with
  | Error e ->
      assert (e.Provider_openai.problem = "invalid-output");
      assert (
        e.Provider_openai.message = "Meta returned invalid image base64")
  | Ok _ -> assert false);
  (* meta-search: hosted web_search call/result and message
     annotations land on text-end native meta. *)
  let search_sse =
    "data: {\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"id\":\"ws_1\",\"type\":\"web_search_call\",\"status\":\"completed\",\"action\":{\"type\":\"search\",\"query\":\"first moon walk\"},\"results\":[{\"url\":\"https://www.nasa.gov\",\"title\":\"NASA\"}]}}\n\n"
    ^ "data: {\"type\":\"response.output_item.done\",\"output_index\":1,\"item\":{\"id\":\"msg_1\",\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"Armstrong.\",\"annotations\":[{\"type\":\"url_citation\",\"url\":\"https://www.nasa.gov\"}]}]}}\n\n"
    ^ "data: {\"type\":\"response.completed\",\"response\":{\"id\":\"resp_search\"}}\n\n"
  in
  (match Provider_meta.parse_sse search_sse with
  | Ok events ->
      assert (
        List.exists
          (function
            | Turn.Tool_call
                { name = "web_search"; providerExecuted = Some true; _ } ->
                true
            | _ -> false)
          events);
      assert (
        List.exists
          (function
            | Turn.Tool_result
                { name = "web_search"; providerExecuted = Some true; result; _ }
              ->
                string_field "type" result = Some "json"
            | _ -> false)
          events);
      assert (
        List.exists
          (function
            | Turn.Text_end { native = Some fields; _ } -> (
                match List.assoc_opt "meta" fields with
                | Some meta -> (
                    match field "annotations" meta with
                    | Some (Message.Array [ annotation ]) ->
                        string_field "type" annotation = Some "url_citation"
                    | _ -> false)
                | None -> false)
            | _ -> false)
          events)
  | Error _ -> assert false);
  print_endline "test_provider_meta ok"
