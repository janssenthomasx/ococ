(* Ported from opencode packages/ai/test/provider/image-detail.test.ts,
   missing-tool-input.test.ts, empty-tool-choice.test.ts and
   error-retention.test.ts (read as text only). The replica's flat
   error record carries message/problem/status/code; body/http
   retention is asserted at the Provider_error reason layer. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let field name json = Provider_openai.field name json
let str_field name json = Provider_openai.string_field name json

let lookup_tool =
  Provider_openai.make_tool ~name:"lookup" ~description:"Look up a value"
    ~input_schema:
      (Message.Object
         [ ("type", Message.String "object"); ("properties", Message.Object []) ])
    ()

let () =
  (* --- image-detail: detail preserved per provider metadata key,
     undefined defaults auto, malformed rejected --- *)
  List.iter
    (fun provider ->
      let details = [ None; Some "low"; Some "high"; Some "auto" ] in
      let parts =
        List.map
          (fun detail ->
            Ai_core.Content_part.Media
              {
                asset =
                  Ai_core.Media.url ~media_type:"image/png" "https://example.com/image.png";
                filename = None;
                native =
                  Option.map
                    (fun detail ->
                      Message.Object
                        [
                          ( provider,
                            Message.Object
                              [ ("detail", Message.String detail) ] );
                        ])
                    detail;
              })
          details
      in
      let body =
        Provider_responses.body
          (Provider_responses.default_request ~provider ~model:"fixture"
             [ Provider_openai.User_content parts ])
      in
      let content =
        match field "input" body with
        | Some (Message.Array [ message ]) -> field "content" message
        | _ -> None
      in
      (match content with
       | Some (Message.Array items) ->
           check (provider ^ " image detail count")
             (List.length items = 4);
           List.iter2
             (fun detail item ->
               check (provider ^ " input_image type")
                 (str_field "type" item = Some "input_image");
               check (provider ^ " image_url")
                 (str_field "image_url" item
                 = Some "https://example.com/image.png");
               check (provider ^ " detail preserved")
                 (str_field "detail" item
                 = Some (Option.value detail ~default:"auto")))
             details items
       | _ -> check (provider ^ " image content shape") false))
    [ "openai"; "azure"; "xai" ];
  (match
     Provider_responses.body
       (Provider_responses.default_request ~provider:"openai" ~model:"fixture"
          [
            Provider_openai.User_content
              [
                Ai_core.Content_part.Media
                  {
                    asset =
                      Ai_core.Media.url ~media_type:"image/png" "https://example.com/image.png";
                    filename = None;
                    native =
                      Some
                        (Message.Object
                           [
                             ( "openai",
                               Message.Object [ ("detail", Message.Int 42) ] );
                           ]);
                  };
              ];
          ])
   with
   | _ -> check "malformed detail rejected" false
   | exception Failure message ->
       check "malformed detail InvalidRequest"
         (contains message "InvalidRequest"));
  (* file detail: omitted when unset (lowerMedia) *)
  let file_body =
    Provider_responses.body
      (Provider_responses.default_request ~provider:"openai" ~model:"fixture"
         [
           Provider_openai.User_content
             [
               Ai_core.Content_part.Media
                 {
                   asset =
                     Ai_core.Media.url ~media_type:"application/pdf" "https://example.com/doc.pdf";
                   filename = None;
                   native = None;
                 };
             ];
         ])
  in
  (match field "input" file_body with
   | Some (Message.Array [ message ]) -> (
       match field "content" message with
       | Some (Message.Array [ item ]) ->
           check "file detail omitted" (field "detail" item = None)
       | _ -> check "file content shape" false)
   | _ -> check "file input shape" false);

  (* --- missing-tool-input: undefined input is the empty object in
     this layer (session state input is an object record); defined
     non-object inputs are preserved verbatim --- *)
  let history input =
    [
      Provider_openai.User "Look up the value.";
      Provider_openai.Assistant
        {
          text = "";
          reasoning = None;
          reasoning_parts = [];
          tool_calls = [ { id = "call_1"; name = "lookup"; input; native = None } ];
        };
      Provider_openai.Tool_result { id = "call_1"; content = "Missing input" };
    ]
  in
  let chat_arguments input =
    let body =
      Provider_openai.body
        (Provider_openai.default_request ~provider:"openai"
           ~model:"gpt-4.1-mini" (history input))
    in
    match field "messages" body with
    | Some (Message.Array messages) ->
        List.find_map
          (fun message ->
            match field "tool_calls" message with
            | Some (Message.Array [ call ]) ->
                Option.bind (field "function" call) (str_field "arguments")
            | _ -> None)
          messages
    | _ -> None
  in
  let responses_arguments input =
    let body =
      Provider_responses.body
        (Provider_responses.default_request ~provider:"openai"
           ~model:"gpt-4.1-mini" (history input))
    in
    match field "input" body with
    | Some (Message.Array items) ->
        List.find_map
          (fun item ->
            if str_field "type" item = Some "function_call" then
              str_field "arguments" item
            else None)
          items
    | _ -> None
  in
  check "chat undefined input {}"
    (chat_arguments (Message.Object []) = Some "{}");
  check "responses undefined input {}"
    (responses_arguments (Message.Object []) = Some "{}");
  List.iter
    (fun (input, encoded) ->
      check ("chat preserves " ^ encoded) (chat_arguments input = Some encoded);
      check ("responses preserves " ^ encoded)
        (responses_arguments input = Some encoded))
    [
      (Message.Null, "null");
      (Message.Array [], "[]");
      (Message.Int 42, "42");
      (Message.String "invalid", "\"invalid\"");
      ( Message.Object [ ("value", Message.String "original") ],
        "{\"value\":\"original\"}" );
    ];
  (* mistral / cohere undefined input {} *)
  let mistral_body =
    Provider_mistral.body
      (Provider_mistral.default_request ~provider:"mistral-chat"
         ~model:"fixture-model"
         [
           Provider_mistral.User [ Provider_mistral.Text "Look up the value." ];
           Provider_mistral.Assistant
             [
               Provider_mistral.ATool_call
                 { id = "call12345"; name = "lookup"; input = Message.Object []; native = None };
             ];
           Provider_mistral.Tool_results
             [
               {
                 id = "call12345";
                 name = "lookup";
                 result = `Json (Message.String "Missing input");
               };
             ];
         ])
  in
  (match mistral_body with
   | Ok body -> (
       match field "messages" body with
       | Some (Message.Array messages) ->
           let arguments =
             List.find_map
               (fun message ->
                 match field "tool_calls" message with
                 | Some (Message.Array [ call ]) ->
                     Option.bind (field "function" call)
                       (str_field "arguments")
                 | _ -> None)
               messages
           in
           check "mistral undefined input {}" (arguments = Some "{}")
       | _ -> check "mistral messages shape" false)
   | Error _ -> check "mistral body ok" false);
  let cohere_body =
    Provider_cohere.body
      (Provider_cohere.default_request ~provider:"cohere-chat"
         ~model:"fixture-model"
         [
           Provider_cohere.User [ Provider_cohere.Text "Look up the value." ];
           Provider_cohere.Assistant
             [
               Provider_cohere.Tool_call
                 { id = "call12345"; name = "lookup"; input = Message.Object [] };
             ];
           Provider_cohere.Tool_result
             {
               id = "call12345";
               name = "lookup";
               result = Provider_cohere.Text_result "Missing input";
             };
         ])
  in
  (match cohere_body with
   | Ok body -> (
       match field "messages" body with
       | Some (Message.Array messages) ->
           let arguments =
             List.find_map
               (fun message ->
                 match field "tool_calls" message with
                 | Some (Message.Array [ call ]) ->
                     Option.bind (field "function" call)
                       (str_field "arguments")
                 | _ -> None)
               messages
           in
           check "cohere undefined input {}" (arguments = Some "{}")
       | _ -> check "cohere messages shape" false)
   | Error _ -> check "cohere body ok" false);

  (* --- empty-tool-choice --- *)
  let choices =
    [
      Provider_openai.Auto;
      Provider_openai.None_choice;
      Provider_openai.Required;
      Provider_openai.Function "lookup";
    ]
  in
  let histories =
    [
      [ Provider_openai.User "Say OK." ];
      history (Message.Object []);
    ]
  in
  List.iter
    (fun choice ->
      List.iter
        (fun messages ->
          let chat () =
            Provider_openai.body
              {
                (Provider_openai.default_request ~provider:"openai"
                   ~model:"gpt-4.1-mini" messages)
                with
                tools = [];
                tool_choice = Some choice;
              }
          in
          let responses () =
            Provider_responses.body
              {
                (Provider_responses.default_request ~provider:"openai"
                   ~model:"gpt-4.1-mini" messages)
                with
                tools = [];
                tool_choice = Some choice;
              }
          in
          match choice with
          | Provider_openai.Function _ ->
              List.iter
                (fun make ->
                  match make () with
                  | _ -> check "named choice without tools rejected" false
                  | exception Failure message ->
                      check "named choice message verbatim"
                        (message
                        = "Tool choice names \"lookup\", which is not one of \
                           the request's tools"))
                [ chat; responses ]
          | _ ->
              check "chat omits choice without tools"
                (field "tool_choice" (chat ()) = None);
              check "responses omits choice without tools"
                (field "tool_choice" (responses ()) = None))
        histories;
      (* preserved with active tools *)
      let chat =
        Provider_openai.body
          {
            (Provider_openai.default_request ~provider:"openai"
               ~model:"gpt-4.1-mini"
               [ Provider_openai.User "Look up the value." ])
            with
            tools = [ lookup_tool ];
            tool_choice = Some choice;
          }
      in
      let responses =
        Provider_responses.body
          {
            (Provider_responses.default_request ~provider:"openai"
               ~model:"gpt-4.1-mini"
               [ Provider_openai.User "Look up the value." ])
            with
            tools = [ lookup_tool ];
            tool_choice = Some choice;
          }
      in
      (match choice with
       | Provider_openai.Function _ ->
           check "chat named choice shape"
             (field "tool_choice" chat
             = Some
                 (Message.Object
                    [
                      ("type", Message.String "function");
                      ( "function",
                        Message.Object [ ("name", Message.String "lookup") ] );
                    ]));
           check "responses named choice shape"
             (field "tool_choice" responses
             = Some
                 (Message.Object
                    [
                      ("type", Message.String "function");
                      ("name", Message.String "lookup");
                    ]))
       | Auto ->
           check "chat auto" (field "tool_choice" chat = Some (Message.String "auto"));
           check "responses auto"
             (field "tool_choice" responses = Some (Message.String "auto"))
       | None_choice ->
           check "chat none" (field "tool_choice" chat = Some (Message.String "none"));
           check "responses none"
             (field "tool_choice" responses = Some (Message.String "none"))
       | Required ->
           check "chat required"
             (field "tool_choice" chat = Some (Message.String "required"));
           check "responses required"
             (field "tool_choice" responses = Some (Message.String "required"))))
    choices;
  (* allowed_tools omitted without tool definitions, kept with them *)
  List.iter
    (fun tools ->
      let body =
        Provider_responses.body
          {
            (Provider_responses.default_request ~provider:"fixture"
               ~model:"gpt-4.1-mini"
               [ Provider_openai.User "Look up the value." ])
            with
            tools;
            tool_choice = Some Provider_openai.Required;
            options =
              {
                Provider_responses.default_options with
                allowed_tools = Some ("required", [ "lookup" ]);
              };
          }
      in
      if tools = [] then
        check "allowed omitted without tools" (field "tool_choice" body = None)
      else
        check "allowed kept with tools"
          (field "tool_choice" body
          = Some
              (Message.Object
                 [
                   ("type", Message.String "allowed_tools");
                   ("mode", Message.String "required");
                   ( "tools",
                     Message.Array
                       [
                         Message.Object
                           [
                             ("type", Message.String "function");
                             ("name", Message.String "lookup");
                           ];
                       ] );
                 ])))
    [ []; [ lookup_tool ] ];

  (* --- error-retention: classification + body/http retained at the
     reason layer; stream parsers surface message/problem --- *)
  let retained ?status ~message ~body ~code () =
    let http =
      {
        Provider_error.url = "https://provider.test/responses";
        status = 200;
        headers = [ ("x-provider-trace", "trace-1") ];
      }
    in
    let reason =
      Provider_error.classify_provider_failure ~message ?status ~raw_body:body
        ~data:(Json.Object [ ("code", Json.String code) ])
        ~http ()
    in
    check ("retained tag RateLimit " ^ code ^ " got " ^ reason.tag) (reason.tag = "RateLimit");
    check "retained body verbatim" (reason.body = Some body);
    check "retained http" (reason.http = Some http);
    check "retained message" (contains reason.message "Slow down")
  in
  retained ~message:"rate_limit_error: Slow down"
    ~body:
      "{\"type\":\"error\",\"error\":{\"type\":\"rate_limit_error\",\"message\":\"Slow \
       down\",\"details\":{\"opaque\":[1,2]}},\"trace\":{\"opaque\":\"outer\"}}"
    ~code:"rate_limit_error" ();
  retained ~message:"Slow down"
    ~body:
      "{\"error\":{\"code\":\"rate_limit_exceeded\",\"message\":\"Slow \
       down\",\"details\":{\"opaque\":[1,2]}},\"trace\":{\"opaque\":\"outer\"}}"
    ~code:"rate_limit_exceeded" ();
  retained ~message:"Slow down"
    ~body:
      "{\"type\":\"response.failed\",\"response\":{\"id\":\"resp_error\",\"error\":{\"code\":\"rate_limit_exceeded\",\"message\":\"Slow \
       down\",\"details\":{\"opaque\":[1,2]}},\"opaque\":{\"upstream\":true}},\"trace\":{\"opaque\":\"outer\"}}"
    ~code:"rate_limit_exceeded" ();
  retained ~status:429 ~message:"Slow down"
    ~body:
      "{\"error\":{\"code\":429,\"status\":\"RESOURCE_EXHAUSTED\",\"message\":\"Slow \
       down\",\"details\":{\"opaque\":[1,2]}},\"trace\":{\"opaque\":\"outer\"}}"
    ~code:"RESOURCE_EXHAUSTED" ();
  (* stream parsers *)
  (match
     Provider_anthropic.step (Provider_anthropic.create_parser ())
       "{\"type\":\"error\",\"error\":{\"type\":\"rate_limit_error\",\"message\":\"Slow down\"}}"
   with
   | Error error ->
       check "anthropic stream message" (contains error.message "Slow down");
       check "anthropic stream problem" (error.problem = "rate-limit")
   | Ok _ -> check "anthropic stream error" false);
  (match
     Provider_gemini.step (Provider_gemini.create_parser ())
       "{\"error\":{\"code\":429,\"status\":\"RESOURCE_EXHAUSTED\",\"details\":{\"opaque\":[1,2]}},\"trace\":{\"opaque\":\"outer\"}}"
   with
   | Error error ->
       check "gemini message-less 429" (error.message = "RESOURCE_EXHAUSTED");
       check "gemini 429 problem" (error.problem = "rate-limit")
   | Ok _ -> check "gemini stream error" false);
  List.iter
    (fun payload ->
      match Provider_gemini.step (Provider_gemini.create_parser ()) payload with
      | Error error ->
          check "gemini malformed InvalidOutput"
            (error.problem = "invalid-output");
          check "gemini malformed message"
            (contains error.message
               "Invalid google/generate-content stream event")
      | Ok _ -> check "gemini malformed rejected" false)
    [
      "{\"error\":\"RESOURCE_EXHAUSTED\",\"trace\":{\"opaque\":\"outer\"}}";
      "{\"error\":null,\"trace\":{\"opaque\":\"outer\"}}";
    ];
  (match
     Provider_anthropic.step (Provider_anthropic.create_parser ())
       "{\"type\":\"error\",\"error\":{\"message\":42,\"opaque\":{\"nested\":true}},\"trace\":\"outer\"}"
   with
   | Error error ->
       check "anthropic malformed InvalidOutput"
         (error.problem = "invalid-output")
   | Ok _ -> check "anthropic malformed rejected" false);
  print_endline "test_ut_ai21 ok"
