(* AttachmentPaths feeding, native Mistral/Cohere/Alibaba route
   switching, Responses hosted tools, Gemini continuation and
   Bedrock Mantle routing. *)

open Ocaml_opencode_lib

module RP = Runner_provider
module RR = Runner_routing

let check name condition =
  if not condition then failwith ("media2: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let hash = String.make 64 'a'

let stored_file ?name ~mime () =
  Message.Object
    ([ ("uri", Message.String ("media:" ^ hash)); ("mime", Message.String mime) ]
    @ (match name with
       | Some name -> [ ("name", Message.String name) ]
       | None -> [])
    @ [ ("source", Message.Object [ ("type", Message.String "inline") ]) ])

let user_with files =
  Message.User
    {
      base = Message.base ();
      text = "look";
      files = Some files;
      agents = None;
      skills = None;
    }

let make_model ~provider_id ~id ?package () : Models_catalog.model_info =
  {
    Models_catalog.id;
    model_id = id;
    provider_id;
    canonical = None;
    type_ = "chat";
    family = None;
    name = id;
    package;
    settings = None;
    headers = None;
    body = None;
    capabilities =
      {
        Models_catalog.tools = true;
        input = [ "text"; "image" ];
        output = [ "text" ];
        temperature = None;
          reasoning_updates = None;
          tools_async = None;
      reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
      };
    variants = [];
    released = 1.;
    cost = [];
    status = "active";
    enabled = true;
    limit_context = 200_000;
    limit_input = None;
    speed = None;
    promotion = None;
    limit_output = 4096;
  }

let snapshot ~id ~package ~settings models : Models_catalog.snapshot =
  {
    Models_catalog.provider =
      {
        (Models_catalog.empty_provider id) with
        activation = Models_catalog.Auto;
        package;
        settings;
      };
    models;
    environment = [];
  }

let settings fields = Some (Json.Object fields)
let jstr value = Json.String value

let request provider_id id history : Session_runner.request =
  {
    session_id = "ses_media2";
    agent = Agent.default_info "build";
    model = { Message.id; providerID = provider_id; variant = None };
    step = 1;
    attempt = 1;
    last_step = false;
    system = [ "system prompt" ];
    history;
  }

let prepare catalog req =
  let config =
    RP.create ~catalog ~credentials:(Credential.create_store ())
      ~getenv:(fun _ -> None) ()
  in
  match RR.prepare config req with
  | Ok (RR.Legacy (resolved, transport)) ->
      (RP.route_to_string resolved.route, transport)
  | Ok (RR.Extended (resolved, transport)) ->
      (RR.route_to_string resolved.route, transport)
  | Error error -> failwith ("prepare: " ^ error.error.message)

let () =
  (* --- AttachmentPaths --- *)
  let blob = Filename.temp_file "media2-blob-" "" in
  let oc = open_out_bin blob in
  output_string oc "PNGDATA";
  close_out oc;
  let paths = [ (hash, blob) ] in
  let parts =
    Media_lowering.user_content ~paths
      (user_with [ stored_file ~name:"pic.png" ~mime:"image/png" () ])
  in
  (match parts with
   | [
       Ai_core.Content_part.Text "look";
       Ai_core.Content_part.Text stored;
       Ai_core.Content_part.Media _;
     ] ->
       check "stored media text"
         (stored
          = Printf.sprintf
              "The attached file \"pic.png\" is also saved, read-only, at \
               \"%s\" (image/png). To edit or move it, copy it to a path \
               ending in .png and make the copy writable."
              blob)
   | _ -> failwith "stored media shape");
  let parts =
    Media_lowering.user_content ~paths
      (user_with [ stored_file ~name:"x.zip" ~mime:"application/zip" () ])
  in
  (match parts with
   | [ Ai_core.Content_part.Text "look"; Ai_core.Content_part.Text stored ]
     ->
       check "stored non-media text"
         (contains stored "File \"x.zip\" is saved, read-only"
         && contains stored "Read it with your file tools"
         && contains stored "ending in .zip")
   | _ -> failwith "stored non-media shape");
  (* Inline attachment without stored provenance gets no path. *)
  let inline =
    Message.Object
      [
        ("data", Message.String "AAAA");
        ("mime", Message.String "application/zip");
        ("name", Message.String "x.zip");
        ("source", Message.Object [ ("type", Message.String "inline") ]);
      ]
  in
  check "inline non-media contributes nothing"
    (Media_lowering.user_content ~paths (user_with [ inline ])
     = [ Ai_core.Content_part.Text "look" ]);
  (* Missing blob hydrates as the unavailable placeholder. *)
  let parts =
    Media_lowering.user_content ~paths:[]
      (user_with [ stored_file ~name:"pic.png" ~mime:"image/png" () ])
  in
  check "missing blob placeholder"
    (List.exists
       (function
         | Ai_core.Content_part.Text text ->
             contains text "[media unavailable: pic.png (image/png)]"
         | _ -> false)
       parts);
  Sys.remove blob;

  (* --- native route switching --- *)
  check "mistral native"
    (RP.route_of_package "@opencode/ai/providers/mistral"
     = Some RP.Mistral_chat);
  check "aisdk mistral native"
    (RP.route_of_package "aisdk:@ai-sdk/mistral" = Some RP.Mistral_chat);
  check "cohere native"
    (RP.route_of_package "@opencode/ai/providers/cohere"
     = Some RP.Cohere_chat);
  check "cohere compat stays chat"
    (RP.route_of_package "@opencode/ai/providers/cohere/chat"
     = Some RP.Openai_chat);
  check "alibaba default chat"
    (RP.route_of_package "@opencode/ai/providers/alibaba"
     = Some RP.Alibaba_chat);
  check "alibaba messages"
    (RP.route_of_package "@opencode/ai/providers/alibaba/messages"
     = Some RP.Alibaba_messages);
  check "alibaba responses"
    (RR.route_of_package "@opencode/ai/providers/alibaba/responses"
     = Some RR.Alibaba_responses);

  let catalog =
    [
      snapshot ~id:"mistral" ~package:"@opencode/ai/providers/mistral"
        ~settings:(settings [ ("apiKey", jstr "k") ])
        [ make_model ~provider_id:"mistral" ~id:"mistral-large" () ];
      snapshot ~id:"cohere" ~package:"@opencode/ai/providers/cohere"
        ~settings:(settings [ ("apiKey", jstr "k") ])
        [ make_model ~provider_id:"cohere" ~id:"command-a" () ];
      snapshot ~id:"cohere-compat"
        ~package:"@opencode/ai/providers/cohere/chat"
        ~settings:(settings [ ("apiKey", jstr "k") ])
        [ make_model ~provider_id:"cohere-compat" ~id:"command-a" () ];
      snapshot ~id:"alibaba" ~package:"@opencode/ai/providers/alibaba"
        ~settings:
          (settings [ ("apiKey", jstr "k"); ("region", jstr "cn-beijing") ])
        [ make_model ~provider_id:"alibaba" ~id:"qwen-max" () ];
      snapshot ~id:"alibaba-msg"
        ~package:"@opencode/ai/providers/alibaba/messages"
        ~settings:
          (settings [ ("apiKey", jstr "k"); ("region", jstr "cn-beijing") ])
        [ make_model ~provider_id:"alibaba-msg" ~id:"qwen-max" () ];
      snapshot ~id:"alibaba-resp"
        ~package:"@opencode/ai/providers/alibaba/responses"
        ~settings:
          (settings [ ("apiKey", jstr "k"); ("region", jstr "cn-beijing") ])
        [ make_model ~provider_id:"alibaba-resp" ~id:"qwen-max" () ];
    ]
  in
  let history = [ Message.user "hello" ] in
  let route, transport = prepare catalog (request "mistral" "mistral-large" history) in
  check "mistral route" (route = "mistral-chat");
  check "mistral url"
    (transport.url = "https://api.mistral.ai/v1/chat/completions");
  let route, transport = prepare catalog (request "cohere" "command-a" history) in
  check "cohere route" (route = "cohere-chat");
  check "cohere url" (transport.url = "https://api.cohere.com/v2/chat");
  let _route, transport =
    prepare catalog (request "cohere-compat" "command-a" history)
  in
  check "cohere compat url"
    (transport.url
     = "https://api.cohere.ai/compatibility/v1/chat/completions");
  check "cohere compat max_tokens"
    (contains transport.body "\"max_tokens\""
    && not (contains transport.body "max_completion_tokens"));
  let route, transport = prepare catalog (request "alibaba" "qwen-max" history) in
  check "alibaba chat route" (route = "alibaba-chat");
  check "alibaba chat url"
    (transport.url
     = "https://dashscope.aliyuncs.com/compatible-mode/v1/chat/completions");
  let route, transport =
    prepare catalog (request "alibaba-msg" "qwen-max" history)
  in
  check "alibaba messages route" (route = "alibaba-messages");
  check "alibaba messages url"
    (transport.url
     = "https://dashscope.aliyuncs.com/apps/anthropic/v1/messages");
  let route, transport =
    prepare catalog (request "alibaba-resp" "qwen-max" history)
  in
  check "alibaba responses route" (route = "alibaba-responses");
  check "alibaba responses url"
    (transport.url
     = "https://dashscope.aliyuncs.com/compatible-mode/v1/responses");

  (* --- Responses hosted tools --- *)
  let parser = Provider_responses.create_parser ~metadata_key:"openai" () in
  let payload =
    {|{"type":"response.output_item.done","output_index":0,"item":{"id":"ws_1","type":"web_search_call","action":{"type":"search","query":"ocaml"}}}|}
  in
  (match Provider_responses.step parser payload with
   | Ok
       [
         Turn.Tool_call { id = "ws_1"; name = "web_search"; providerExecuted = Some true; _ };
         Turn.Tool_result { id = "ws_1"; name = "web_search"; providerExecuted = Some true; _ };
       ] ->
       ()
   | Ok _ -> failwith "hosted events shape"
   | Error e -> failwith e.message);
  let parser = Provider_responses.create_parser ~metadata_key:"openai" () in
  let payload =
    {|{"type":"response.output_item.done","item":{"id":"ig_1","type":"image_generation_call","result":"aGVsbG8=","output_format":"png"}}|}
  in
  let events =
    match Provider_responses.step parser payload with
    | Ok events -> events
    | Error e -> failwith e.message
  in
  let folded = Turn.fold events in
  (match Turn.content folded with
   | [
       Message.Tool
         {
           executed = Some true;
           state =
             Message.Completed
               {
                 content =
                   [
                     Message.ToolFile
                       { uri = "data:image/png;base64,aGVsbG8="; mime = "image/png"; _ };
                   ];
                 _;
               };
           _;
         };
     ] ->
       ()
   | _ -> failwith "image hosted fold shape");
  (* JSON hosted result folds to text + marker and replays verbatim. *)
  let parser = Provider_responses.create_parser ~metadata_key:"openai" () in
  let payload =
    {|{"type":"response.output_item.done","item":{"id":"ws_1","type":"web_search_call","action":{"type":"search","query":"ocaml"}}}|}
  in
  let events =
    match Provider_responses.step parser payload with
    | Ok events -> events
    | Error e -> failwith e.message
  in
  let content = Turn.content (Turn.fold events) in
  let req =
    {
      (request "openai" "gpt-x" []) with
      history =
        [
          Message.Assistant
            {
              base = Message.base ();
              agent = "build";
              model = { Message.id = "gpt-x"; providerID = "openai"; variant = None };
              credentialID = None;
              content;
              finish = None;
              rawFinish = None;
              cost = None;
              tokens = None;
              error = None;
              time_first_token = None;
              time_streamed = None;
              snapshot = None;
              native = None;
              retry = None;
              time_completed = None;
            };
        ];
    }
  in
  (match RP.hosted_items req with
   | [ Message.Object fields ] ->
       check "hosted replay id"
         (List.assoc_opt "id" fields = Some (Message.String "ws_1"))
   | _ -> failwith "hosted replay shape");
  (* Hosted declaration validation + tool choice. *)
  let body =
    Provider_responses.body
      {
        (Provider_responses.default_request ~provider:"openai" ~model:"gpt-x"
           [ Provider_openai.User "hi" ])
        with
        hosted_tools =
          [
            Message.Object [ ("type", Message.String "image_generation") ];
          ];
        tool_choice = Some (Provider_openai.Function "image_generation");
      }
  in
  let body = Provider_openai.json_to_string body in
  check "hosted declaration" (contains body "\"type\":\"image_generation\"");
  check "hosted tool choice"
    (contains body "\"tool_choice\":{\"type\":\"image_generation\"}");
  (match
     Provider_responses.body
       {
         (Provider_responses.default_request ~provider:"openai"
            ~model:"gpt-x" [])
         with
         hosted_tools =
           [
             Message.Object
               [
                 ("type", Message.String "image_generation");
                 ("quality", Message.String "ultra");
               ];
           ];
       }
   with
   | _ -> failwith "invalid hosted options accepted"
   | exception Failure message ->
       check "invalid hosted wording"
         (message
          = "OpenAI Responses image generation tool options are invalid"));

  (* --- Gemini continuation --- *)
  let sends = ref [] in
  let chunk token finish =
    Printf.sprintf
      {|{"candidates":[{"content":{"parts":[{"text":"x"}]},"finishReason":"%s"%s}],"usageMetadata":{"promptTokenCount":1,"candidatesTokenCount":1,"totalTokenCount":2}}|}
      finish
      (match token with
       | Some token -> Printf.sprintf {|,"continuationToken":"%s"|} token
       | None -> "")
  in
  let send_sse (request : Provider_transport.request) ~on_payload =
    sends := request.Provider_transport.body :: !sends;
    if List.length !sends = 1 then on_payload (chunk (Some "tok1") "CONTINUATION")
    else on_payload (chunk None "STOP");
    Ok
      {
        Provider_transport.status = 200;
        headers = [];
      }
  in
  let transport =
    Provider_transport.make_request ~url:"https://example.invalid"
      ~body:{|{"contents":[]}|} ()
  in
  let events = ref [] in
  (match
     RR.stream_gemini_with ~send_sse transport ~on_event:(fun e ->
         events := e :: !events)
   with
   | Ok () -> ()
   | Error e -> failwith e.error.message);
  check "gemini continuation resent" (List.length !sends = 2);
  check "gemini continuation token in body"
    (contains (List.hd !sends) "\"continuationToken\":\"tok1\"");
  (* Continuation without a token errors with the original wording. *)
  let send_sse _request ~on_payload =
    on_payload (chunk None "CONTINUATION");
    Ok { Provider_transport.status = 200; headers = [] }
  in
  (match RR.stream_gemini_with ~send_sse transport ~on_event:(fun _ -> ()) with
   | Ok () -> failwith "continuation without token accepted"
   | Error e ->
       check "continuation without token wording"
         (e.error.message = "Gemini continued the response without a token"));

  (* --- Bedrock Mantle --- *)
  check "mantle default responses"
    (RR.route_of_package "@opencode/ai/providers/amazon-bedrock/mantle"
     = Some RR.Bedrock_mantle_responses);
  check "mantle chat"
    (RR.route_of_package "@opencode/ai/providers/amazon-bedrock/mantle/chat"
     = Some RR.Bedrock_mantle_chat);
  check "mantle legacy anthropic model"
    (RR.route_of_package_model
       "@opencode/ai/providers/amazon-bedrock-mantle"
       "anthropic.claude-x"
     = Some RR.Bedrock_mantle_messages);
  check "mantle legacy gpt-oss model"
    (RR.route_of_package_model "aisdk:@ai-sdk/amazon-bedrock/mantle"
       "openai.gpt-oss-120b"
     = Some RR.Bedrock_mantle_chat);
  check "mantle legacy other model"
    (RR.route_of_package_model "aisdk:@ai-sdk/amazon-bedrock/mantle" "gpt-x"
     = Some RR.Bedrock_mantle_responses);
  let catalog =
    [
      snapshot ~id:"bedrock"
        ~package:"@opencode/ai/providers/amazon-bedrock/mantle"
        ~settings:
          (settings [ ("apiKey", jstr "k"); ("region", jstr "us-west-2") ])
        [ make_model ~provider_id:"bedrock" ~id:"gpt-x" () ];
      snapshot ~id:"bedrock-msg"
        ~package:"@opencode/ai/providers/amazon-bedrock/mantle/messages"
        ~settings:
          (settings [ ("apiKey", jstr "k"); ("region", jstr "us-west-2") ])
        [ make_model ~provider_id:"bedrock-msg" ~id:"anthropic.claude-x" () ];
    ]
  in
  let route, transport = prepare catalog (request "bedrock" "gpt-x" history) in
  check "mantle responses route" (route = "amazon-bedrock-mantle/responses");
  check "mantle responses url"
    (transport.url
     = "https://bedrock-mantle.us-west-2.api.aws/v1/responses");
  let _route, transport =
    prepare catalog (request "bedrock-msg" "anthropic.claude-x" history)
  in
  check "mantle messages url"
    (transport.url
     = "https://bedrock-mantle.us-west-2.api.aws/anthropic/v1/messages");
  (* Mantle auth wording. *)
  (match
     Provider_bedrock.resolve_auth ~name:"Amazon Bedrock Mantle"
       ~mode:Provider_bedrock.Bearer ~env:[] ()
   with
   | Error e ->
       check "mantle bearer wording"
         (e.message = "Amazon Bedrock Mantle bearer auth requires apiKey")
   | Ok _ -> failwith "mantle bearer without key accepted");
  print_endline "media2 ok"
