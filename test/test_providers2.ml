(* Provider completion (gap7): alibaba/cohere/mistral media parts,
   assistant media replay, raw events across protocols, request
   encoding configuration, ai.compact execution. Aligned with
   opencode packages/ai/src/protocols/{alibaba-chat,
   alibaba-messages,cohere-chat,mistral-chat,openai-chat,
   open-responses,anthropic-messages,gemini,bedrock-converse,
   google-interactions}.ts, route/client.ts,
   protocols/utils/{responses-compaction,responses-checkpoint}.ts,
   core/src/model-resolver.ts defaultEncoding. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let body_string json = Provider_openai.json_to_string json

let png_b64 =
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8Xw8AAwMCAO+ip1sAAAAASUVORK5CYII="

let image_part =
  Ai_core.Content_part.Media
    { asset = Ai_core.Media.base64 png_b64 "image/png"; filename = None; native = None }

let text_part text = Ai_core.Content_part.Text text

let expect_failure name needle f =
  match f () with
  | exception Failure message -> check name (contains message needle)
  | _ -> check name false

(* --- Alibaba chat/messages media parts --- *)
let () =
  let request =
    Provider_alibaba.default_chat_request ~model:"qwen"
      [
        Provider_alibaba.Chat_user_content
          [ text_part "look"; image_part ];
        Provider_alibaba.Chat_tool_result_content
          { id = "call1"; content = [ text_part "done"; image_part ] };
      ]
  in
  (match Provider_alibaba.chat_body request with
   | Ok body ->
       let body = body_string body in
       check "alibaba chat image_url" (contains body "\"image_url\"");
       check "alibaba chat tool media hoists"
         (contains body "\"role\":\"tool\""
         && contains body "data:image/png;base64,")
   | Error e -> check ("alibaba chat body: " ^ e.message) false);
  expect_failure "alibaba chat assistant media unsupported"
    "OpenAI Chat assistant messages only support"
    (fun () ->
      Provider_alibaba.chat_body
        (Provider_alibaba.default_chat_request ~model:"qwen"
           [ Provider_alibaba.Chat_assistant_content [ image_part ] ]));
  let request =
    Provider_alibaba.default_messages_request ~model:"qwen"
      [
        Provider_alibaba.Messages_user_content
          [ text_part "look"; image_part ];
        Provider_alibaba.Messages_tool_result_content
          { id = "call1"; content = [ image_part ]; is_error = false };
      ]
  in
  match Provider_alibaba.messages_body request with
  | Ok body ->
      let body = body_string body in
      check "alibaba messages image block"
        (contains body "\"type\":\"image\"");
      check "alibaba messages tool image"
        (contains body "\"tool_result\"")
  | Error e -> check ("alibaba messages body: " ^ e.message) false

(* --- Cohere / Mistral canonical media --- *)
let () =
  let request =
    Provider_cohere.default_request ~provider:"cohere" ~model:"command"
      [ Provider_cohere.user_of_canonical [ text_part "look"; image_part ] ]
  in
  (match Provider_cohere.body request with
   | Ok body ->
       check "cohere canonical image"
         (contains (body_string body) "\"image_url\"")
   | Error e -> check ("cohere body: " ^ e.message) false);
  let request =
    Provider_cohere.default_request ~provider:"cohere" ~model:"command"
      [ Provider_cohere.assistant_of_canonical [ image_part ] ]
  in
  (match Provider_cohere.body request with
   | Error e ->
       check "cohere assistant media unsupported"
         (contains e.message "Cohere Chat assistant messages only support")
   | Ok _ -> check "cohere assistant media unsupported" false);
  let pdf_part =
    Ai_core.Content_part.Media
      {
        asset = Ai_core.Media.base64 "JVBERi0=" "application/pdf";
        filename = Some "doc.pdf";
        native = None;
      }
  in
  let request =
    Provider_mistral.default_request ~provider:"mistral" ~model:"mistral"
      [ Provider_mistral.user_of_canonical [ image_part; pdf_part ] ]
  in
  (match Provider_mistral.body request with
   | Ok body ->
       let body = body_string body in
       check "mistral canonical image" (contains body "\"image_url\"");
       check "mistral canonical document" (contains body "\"document_url\"")
   | Error e -> check ("mistral body: " ^ e.message) false);
  let request =
    Provider_mistral.default_request ~provider:"mistral" ~model:"mistral"
      [ Provider_mistral.assistant_of_canonical [ image_part ] ]
  in
  match Provider_mistral.body request with
  | Error e ->
      check "mistral assistant media unsupported"
        (contains e.message "Mistral Chat assistant messages only support")
  | Ok _ -> check "mistral assistant media unsupported" false

(* --- Assistant media replay: Gemini model role, Responses user
   input, Google Interactions in place; Chat/Anthropic/Bedrock
   reject with the original wording. --- *)
let () =
  let request =
    Provider_gemini.default_request ~provider:"google" ~model:"gemini"
      [
        Provider_gemini.Assistant_content
          [ text_part "generated"; image_part ];
      ]
  in
  let body = body_string (Provider_gemini.body request) in
  check "gemini assistant media model role"
    (contains body "\"role\":\"model\"" && contains body "inlineData");
  let request =
    Provider_responses.default_request ~provider:"openai" ~model:"gpt"
      [
        Provider_openai.Assistant_content
          [ text_part "before"; image_part; text_part "after" ];
      ]
  in
  let body = body_string (Provider_responses.body request) in
  check "responses assistant media user replay"
    (contains body "\"role\":\"user\"" && contains body "\"input_image\""
    && contains body "\"output_text\"");
  let request =
    Provider_google_inter.default_google_request ~provider:"google"
      ~model:"gemini"
      [
        Provider_google_inter.assistant_of_canonical
          [ text_part "generated"; image_part ];
      ]
  in
  (match Provider_google_inter.google_body request with
   | Ok body ->
       check "interactions assistant media"
         (contains (body_string body) "image/png")
   | Error e -> check ("interactions body: " ^ e.message) false);
  expect_failure "chat assistant media unsupported"
    "OpenAI Chat assistant messages only support text, reasoning, and \
     tool-call content for now"
    (fun () ->
      Provider_openai.body
        (Provider_openai.default_request ~provider:"openai" ~model:"gpt"
           [ Provider_openai.Assistant_content [ image_part ] ]));
  expect_failure "anthropic assistant media unsupported"
    "Anthropic Messages assistant messages only support"
    (fun () ->
      Provider_anthropic.body
        (Provider_anthropic.default_request ~model:"claude"
           [ Provider_anthropic.Assistant_content [ image_part ] ]));
  expect_failure "bedrock assistant media unsupported"
    "Bedrock Converse assistant messages only support"
    (fun () ->
      Provider_bedrock.body
        (Provider_bedrock.default_request ~model:"claude"
           [ Provider_bedrock.Assistant_content [ image_part ] ]))

(* --- Raw events across protocols --- *)
let raw_count events =
  List.length
    (List.filter (function Turn.Raw _ -> true | _ -> false) events)

let () =
  let sse payloads =
    String.concat "" (List.map (fun p -> "data: " ^ p ^ "\n\n") payloads)
  in
  (* OpenAI chat: [DONE] sentinel stays a string raw frame. *)
  let body =
    sse
      [
        {|{"id":"1","choices":[{"delta":{"content":"hi"},"finish_reason":"stop"}]}|};
        "[DONE]";
      ]
  in
  (match Provider_openai.parse_sse ~include_raw:true body with
   | Ok events ->
       check "openai raw frames" (raw_count events = 2);
       check "openai raw done sentinel"
         (List.exists
            (function
              | Turn.Raw (Message.String "[DONE]") -> true | _ -> false)
            events)
   | Error e -> check ("openai raw: " ^ e.message) false);
  (match Provider_openai.parse_sse body with
   | Ok events -> check "openai no raw by default" (raw_count events = 0)
   | Error e -> check ("openai plain: " ^ e.message) false);
  (* Responses *)
  let body =
    sse
      [
        {|{"type":"response.created","response":{"id":"r1"}}|};
        {|{"type":"future_event"}|};
        {|{"type":"response.completed","response":{"id":"r1","status":"completed","output":[]}}|};
      ]
  in
  (match Provider_responses.parse_sse ~include_raw:true body with
   | Ok events -> check "responses raw frames" (raw_count events = 3)
   | Error e -> check ("responses raw: " ^ e.message) false);
  (* Gemini *)
  let body =
    sse
      [
        {|{"candidates":[{"content":{"parts":[{"text":"hi"}]},"finishReason":"STOP"}]}|};
      ]
  in
  (match Provider_gemini.parse_sse ~include_raw:true body with
   | Ok events -> check "gemini raw frames" (raw_count events = 1)
   | Error e -> check ("gemini raw: " ^ e.message) false);
  (* Mistral *)
  let body =
    sse
      [
        {|{"id":"1","choices":[{"delta":{"content":"hi"},"finish_reason":"stop"}]}|};
        "[DONE]";
      ]
  in
  (match Provider_mistral.parse_sse ~include_raw:true body with
   | Ok events -> check "mistral raw frames" (raw_count events >= 1)
   | Error e -> check ("mistral raw: " ^ e.message) false);
  (* Cohere *)
  let body =
    sse
      [
        {|{"type":"message-start","id":"1"}|};
        {|{"type":"content-delta","index":0,"delta":{"message":{"content":{"text":"hi"}}}}|};
        {|{"type":"message-end","delta":{"finish_reason":"COMPLETE"}}|};
      ]
  in
  (match Provider_cohere.parse_sse ~include_raw:true body with
   | Ok events -> check "cohere raw frames" (raw_count events = 3)
   | Error e -> check ("cohere raw: " ^ e.message) false);
  (* Alibaba chat wrapper keeps the [DONE] raw frame. *)
  let body =
    sse
      [
        {|{"id":"1","choices":[{"delta":{"content":"hi"},"finish_reason":"stop"}]}|};
        "[DONE]";
      ]
  in
  (match Provider_alibaba.parse_chat_sse ~include_raw:true body with
   | Ok events ->
       check "alibaba raw frames" (raw_count events = 2)
   | Error e -> check ("alibaba raw: " ^ e.message) false);
  (* ZAI wrappers *)
  (match Provider_zai_venice.zai_chat_parse_sse ~include_raw:true body with
   | Ok events -> check "zai raw frames" (raw_count events = 2)
   | Error e -> check ("zai raw: " ^ e.message) false);
  (* Anthropic sentinel / unknown frame *)
  let body =
    "event: ping\ndata: {\"type\":\"ping\"}\n\n"
    ^ "event: future\ndata: {\"type\":\"future_event\"}\n\n"
  in
  match Provider_anthropic.parse_sse ~include_raw:true body with
  | Ok events -> check "anthropic raw unknown frames" (raw_count events = 2)
  | Error e -> check ("anthropic raw: " ^ e.message) false

(* Bedrock event-stream frames, Meta/Google/xAI/Venice wrappers. *)
let () =
  let frame event_type payload =
    Provider_bedrock.encode_frame
      ~headers:
        [ (":message-type", "event"); (":event-type", event_type) ]
      payload
  in
  let stream =
    frame "messageStart" {|{"role":"assistant"}|}
    ^ frame "contentBlockDelta"
        {|{"contentBlockIndex":0,"delta":{"text":"hi"}}|}
    ^ frame "contentBlockStop" {|{"contentBlockIndex":0}|}
    ^ frame "messageStop" {|{"stopReason":"end_turn"}|}
  in
  (match Provider_bedrock.parse_event_stream ~include_raw:true stream with
   | Ok events -> check "bedrock raw frames" (raw_count events = 4)
   | Error e -> check ("bedrock raw: " ^ e.message) false);
  let sse payloads =
    String.concat "" (List.map (fun p -> "data: " ^ p ^ "\n\n") payloads)
  in
  let responses_body =
    sse
      [
        {|{"type":"response.created","response":{"id":"r1"}}|};
        {|{"type":"response.completed","response":{"id":"r1","status":"completed","output":[]}}|};
      ]
  in
  (match Provider_meta.parse_sse ~include_raw:true responses_body with
   | Ok events -> check "meta raw frames" (raw_count events = 2)
   | Error e -> check ("meta raw: " ^ e.message) false);
  (match
     Provider_google_inter.xai_parse_sse ~include_raw:true responses_body
   with
   | Ok events -> check "xai raw frames" (raw_count events = 2)
   | Error e -> check ("xai raw: " ^ e.message) false);
  let google_body =
    sse
      [
        {|{"event_type":"interaction.created","interaction":{"id":"i1","status":"in_progress"}}|};
        {|{"event_type":"interaction.completed","interaction":{"id":"i1","status":"completed"}}|};
      ]
  in
  (match
     Provider_google_inter.google_parse_sse ~include_raw:true google_body
   with
   | Ok events -> check "google interactions raw frames" (raw_count events >= 1)
   | Error e -> check ("google raw: " ^ e.message) false);
  let venice_body =
    sse
      [
        {|{"id":"1","choices":[{"delta":{"content":"hi"},"finish_reason":"stop"}]}|};
        "[DONE]";
      ]
  in
  match Provider_zai_venice.venice_parse_sse ~include_raw:true venice_body with
  | Ok events -> check "venice raw frames" (raw_count events >= 1)
  | Error e -> check ("venice raw: " ^ e.message) false

(* --- Request encoding configuration (defaultEncoding) --- *)
let () =
  let config getenv =
    Runner_provider.create ~catalog:[]
      ~credentials:(Credential.create_store ()) ~getenv ()
  in
  let settings encoding =
    Some
      (Json.Object
         [ ("encoding", Json.String encoding) ])
  in
  let encoding config settings provider_id base_url =
    Runner_provider.encoding_of config settings ~provider_id ~base_url
  in
  check "explicit encoding wins"
    (encoding (config (fun _ -> None)) (settings "zstd") "openai"
       "https://api.openai.com/v1"
     = Some Ai_core.Request_encoding.Zstd);
  check "invalid encoding dropped, gzip default applies"
    (encoding (config (fun _ -> None)) (settings "br") "opencode"
       "https://opencode.ai/inference/openai/v1"
     = Some Ai_core.Request_encoding.Gzip);
  check "opencode host gzip default"
    (encoding (config (fun _ -> None)) None "opencode-go"
       "https://api.opencode.ai/v1"
     = Some Ai_core.Request_encoding.Gzip);
  check "non-opencode host no gzip"
    (encoding (config (fun _ -> None)) None "opencode"
       "https://example.com/v1"
     = None);
  check "http opencode host no gzip"
    (encoding (config (fun _ -> None)) None "opencode"
       "http://opencode.ai/v1"
     = None);
  check "OPENCODE_DISABLE_GZIP"
    (encoding
       (config (function
         | "OPENCODE_DISABLE_GZIP" -> Some "true"
         | _ -> None))
       None "opencode" "https://opencode.ai/v1"
     = None);
  check "explicit none beats gzip default"
    (encoding (config (fun _ -> None)) (settings "none") "opencode"
       "https://opencode.ai/v1"
     = Some Ai_core.Request_encoding.None_encoding)

(* --- ai.compact execution --- *)
let () =
  check "canCompact openai endpoint"
    (Provider_compact.can_compact Provider_compact.Openai_responses);
  check "canCompact openai trigger"
    (Provider_compact.can_compact ~mechanism:"trigger"
       Provider_compact.Openai_responses);
  check "canCompact xai trigger false"
    (not
       (Provider_compact.can_compact ~mechanism:"trigger"
          Provider_compact.Xai_responses));
  check "compact url"
    (Provider_compact.compact_url "https://api.openai.com/v1"
     = "https://api.openai.com/v1/responses/compact"
    && Provider_compact.compact_url "https://api.openai.com/v1/responses/"
       = "https://api.openai.com/v1/responses/compact");
  let request =
    {
      (Provider_responses.default_request ~provider:"openai" ~model:"gpt"
         [ Provider_openai.User "hello" ])
      with
      max_output_tokens = Some 100;
    }
  in
  (* Endpoint body keeps only the compact wire fields; overlay
     stream/store are stripped. *)
  let body =
    body_string
      (Provider_compact.endpoint_body
         ~overlay:
           (Message.Object
              [
                ("stream", Message.Bool true);
                ("store", Message.Bool false);
                ("service_tier", Message.String "flex");
              ])
         request)
  in
  check "endpoint body fields"
    (contains body "\"model\":\"gpt\"" && contains body "\"input\""
    && contains body "\"service_tier\":\"flex\""
    && not (contains body "max_output_tokens")
    && not (contains body "\"stream\"")
    && not (contains body "\"store\""));
  (* Endpoint execution through an injected transport. *)
  let seen_url = ref "" in
  let config =
    {
      (Provider_compact.default_config
         ~base_url:"https://api.openai.com/v1")
      with
      send_collect =
        Some
          (fun transport ->
            seen_url := transport.url;
            Ok
              ( { Provider_transport.status = 200; headers = [] },
                {|{"object":"response.compaction","output":[{"type":"message","role":"developer","content":"sys"},{"type":"message","role":"user","content":[{"type":"input_text","text":"hi"}]},{"type":"compaction","id":"cmp1","encrypted_content":"secret"},{"type":"message","role":"assistant","content":[{"type":"output_text","text":"summary"}]}],"usage":{"input_tokens":10,"output_tokens":5}}|}
              ));
    }
  in
  (match
     Provider_compact.compact config Provider_compact.Openai_responses
       request
   with
   | Ok (`Endpoint response) ->
       check "endpoint url" (!seen_url = "https://api.openai.com/v1/responses/compact");
       check "endpoint replacement drops developer"
         (List.length response.replacement = 3);
       check "endpoint usage"
         (match response.usage with
          | Some usage -> usage.inputTokens = Some 10.
          | None -> false)
   | Ok (`Trigger _) -> check "endpoint dispatch" false
   | Error e -> check ("endpoint compact: " ^ e.message) false);
  (* No checkpoint in the replacement window. *)
  (match
     Provider_compact.parse_endpoint_response ~provider:"openai"
       {|{"object":"response.compaction","output":[{"type":"message","role":"user","content":[{"type":"input_text","text":"hi"}]}]}|}
   with
   | Error e ->
       check "endpoint no checkpoint"
         (e.message = "Compaction response did not contain a checkpoint")
   | Ok _ -> check "endpoint no checkpoint" false);
  (* Unsupported api / mechanism wording. *)
  (match
     Provider_compact.compact config
       (Provider_compact.Unsupported_api
          { provider = "anthropic"; route = "messages" })
       request
   with
   | Error e ->
       check "unsupported compact wording"
         (e.message
          = "anthropic/messages does not support explicit compaction")
   | Ok _ -> check "unsupported compact" false);
  (match
     Provider_compact.compact config Provider_compact.Xai_responses
       ~mechanism:"trigger" request
   with
   | Error e ->
       check "unsupported trigger wording"
         (e.message = "xai/responses does not support trigger compaction")
   | Ok _ -> check "unsupported trigger" false);
  (* Trigger body validation + checkpoint collection. *)
  (match
     Provider_compact.trigger_body
       ~overlay:(Message.Object [ ("input", Message.Array []) ])
       request
   with
   | Error e ->
       check "trigger overlay rejection"
         (contains e.message "complete canonical history")
   | Ok _ -> check "trigger overlay rejection" false);
  (match Provider_compact.trigger_body request with
   | Ok body ->
       check "trigger item appended"
         (contains (body_string body) "compaction_trigger")
   | Error e -> check ("trigger body: " ^ e.message) false);
  let config =
    {
      (Provider_compact.default_config
         ~base_url:"https://api.openai.com/v1")
      with
      send_payloads =
        Some
          (fun _transport ->
            Ok
              [
                {|{"type":"response.created","response":{"id":"r1"}}|};
                {|{"type":"response.output_item.done","output_index":0,"item":{"type":"compaction","id":"cmp1","encrypted_content":"secret"}}|};
                {|{"type":"response.completed","response":{"id":"r1","status":"completed","output":[{"type":"compaction","id":"cmp1","encrypted_content":"secret"}],"usage":{"input_tokens":3,"output_tokens":2}}}|};
              ]);
    }
  in
  (match
     Provider_compact.compact config Provider_compact.Openai_responses
       ~mechanism:"trigger" request
   with
   | Ok (`Trigger response) ->
       check "trigger checkpoint"
         (response.response_id = "r1"
         && response.checkpoint.provider = "openai"
         && response.checkpoint.id = Some "cmp1"
         && response.checkpoint.representation = Turn.Encrypted "secret")
   | Ok (`Endpoint _) -> check "trigger dispatch" false
   | Error e -> check ("trigger compact: " ^ e.message) false);
  (* Trigger without a checkpoint / with two checkpoints. *)
  (match
     Provider_compact.parse_trigger_payloads ~provider:"openai"
       [
         {|{"type":"response.completed","response":{"id":"r1","status":"completed","output":[]}}|};
       ]
   with
   | Error e ->
       check "trigger exactly one checkpoint"
         (e.message = "Compaction response must contain exactly one checkpoint")
   | Ok _ -> check "trigger exactly one checkpoint" false);
  match
    Provider_compact.parse_trigger_payloads ~provider:"openai"
      [ {|{"type":"response.created","response":{"id":"r1"}}|} ]
  with
  | Error e ->
      check "trigger ended without checkpoint"
        (e.message = "Compaction response ended without a checkpoint")
  | Ok _ -> check "trigger ended without checkpoint" false

let () = print_endline "test_providers2 ok"
