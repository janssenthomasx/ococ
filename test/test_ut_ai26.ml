(* Ported from opencode packages/ai/test/provider (read as text
   only): groq.test.ts (parsed reasoning default, GPT-OSS omission,
   typed options, reasoning replay, no strict), opencode.test.ts
   (speech language to Zen, rejected on OpenAI direct),
   bedrock-converse-options.test.ts (effort per family, manual
   budget, adaptive/disabled, Nova 2 maxTokens, service tier /
   guardrail / structured output / metadata, field order),
   cloudflare-workers-ai-images.test.ts (Run base derivation, JSON
   envelope + usage native, FLUX.2 multipart input_image_N,
   image_b64, unsupported n/images), zai-images.test.ts (alias
   userID, raw wins, http overlay, native metadata, strict decode),
   alibaba-images.test.ts (images-then-text, parameters aliases,
   region/workspace hosts, http parameters merge, native metadata,
   invalid decode).
   Effect/HTTP harness becomes Generate_ops over a mock transport
   plus the pure body layers the cases assert. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let j text =
  match Json.parse text with
  | Ok json -> json
  | Error _ -> failwith ("bad json: " ^ text)

let field name json = Json.find name json
let mfield name json = Provider_openai.field name json

(* ---------- groq ---------- *)

let groq_body ?tools ?tool_choice ?reasoning_effort ?parallel ?service_tier
    ?user ?include_reasoning ?reasoning_format model messages =
  Provider_openai.body
    {
      (Provider_openai.default_request ~provider:"custom-groq" ~model messages)
      with
      Provider_openai.base_url = "https://gateway.example/v1";
      groq = true;
      max_tokens = Some 64;
      tools = Option.value tools ~default:[];
      tool_choice;
      reasoning_effort;
      parallel_tool_calls = parallel;
      service_tier;
      user;
      include_reasoning;
      reasoning_format;
    }

let weather : Provider_openai.tool =
  {
    name = "weather";
    description = "Weather";
    input_schema = Message.Object [];
    freeform = None;
    native = None;
    async_ = None;
  }

let () =
  let body =
    groq_body ~tools:[ weather ] "llama-3.3-70b-versatile"
      [ Provider_openai.User "Hello" ]
  in
  check "groq max_completion_tokens"
    (mfield "max_completion_tokens" body = Some (Message.Int 64));
  check "groq stream usage"
    (mfield "stream_options" body
     = Some (Message.Object [ ("include_usage", Message.Bool true) ]));
  check "groq parsed default"
    (mfield "reasoning_format" body = Some (Message.String "parsed"));
  List.iter
    (fun key -> check ("groq omits " ^ key) (mfield key body = None))
    [ "store"; "max_tokens"; "include_reasoning"; "parallel_tool_calls";
      "service_tier"; "user" ];
  (match mfield "tools" body with
   | Some (Message.Array [ Message.Object tool ]) -> (
       match List.assoc_opt "function" tool with
       | Some fn -> check "groq no strict" (mfield "strict" fn = None)
       | None -> check "groq tool function" false)
   | _ -> check "groq tools shape" false);
  (* typed options lower, native parallel wins *)
  let body =
    groq_body ~tools:[ weather ] ~reasoning_effort:"default" ~parallel:false
      ~service_tier:"flex" ~user:"test-user" "qwen/qwen3.6-27b"
      [ Provider_openai.User "Hello" ]
  in
  check "groq effort"
    (mfield "reasoning_effort" body = Some (Message.String "default"));
  check "groq parallel false"
    (mfield "parallel_tool_calls" body = Some (Message.Bool false));
  check "groq tier" (mfield "service_tier" body = Some (Message.String "flex"));
  check "groq user" (mfield "user" body = Some (Message.String "test-user"));
  List.iter
    (fun key -> check ("groq no camel " ^ key) (mfield key body = None))
    [ "reasoningFormat"; "reasoningEffort"; "parallelToolCalls"; "serviceTier" ];
  (* parallel only with tools *)
  let body =
    groq_body ~parallel:true "openai/gpt-oss-20b" [ Provider_openai.User "Hi" ]
  in
  check "groq parallel needs tools" (mfield "parallel_tool_calls" body = None);
  (* reasoning replay under [reasoning], exclusion preserved *)
  let body =
    groq_body ~reasoning_effort:"low" ~include_reasoning:false
      "openai/gpt-oss-20b"
      [
        Provider_openai.User "Think";
        Provider_openai.Assistant
          { text = "Answer"; reasoning = Some "Thinking"; reasoning_parts = []; tool_calls = [] };
        Provider_openai.User "Again";
        Provider_openai.Assistant
          { text = "Answer only"; reasoning = None; reasoning_parts = []; tool_calls = [] };
        Provider_openai.User "Continue";
      ]
  in
  check "groq include false"
    (mfield "include_reasoning" body = Some (Message.Bool false));
  check "groq no format when excluded" (mfield "reasoning_format" body = None);
  (match mfield "messages" body with
   | Some (Message.Array messages) ->
       let second = List.nth messages 1 in
       check "groq replay reasoning"
         (mfield "reasoning" second = Some (Message.String "Thinking"));
       check "groq replay no reasoning_content"
         (mfield "reasoning_content" second = None);
       check "groq replay absent"
         (mfield "reasoning" (List.nth messages 3) = None)
   | _ -> check "groq messages shape" false);
  (* GPT-OSS family omits reasoning_format by default *)
  List.iter
    (fun id ->
      let body = groq_body id [ Provider_openai.User "Hello" ] in
      check ("groq gpt-oss " ^ id) (mfield "reasoning_format" body = None);
      check ("groq gpt-oss include " ^ id)
        (mfield "include_reasoning" body = None))
    [ "openai/gpt-oss-20b"; "openai/gpt-oss-120b"; "openai/gpt-oss-safeguard-20b" ]

(* ---------- bedrock-converse-options ---------- *)

let bedrock ?options ?max_tokens model =
  Provider_bedrock.body
    {
      (Provider_bedrock.default_request ~model
         [ Provider_bedrock.User "Say hello." ])
      with
      Provider_bedrock.max_tokens = Option.value max_tokens ~default:(Some 64);
      options = Option.value options ~default:Provider_bedrock.default_options;
      cache = Some Ai_core.Cache_policy.None_policy;
    }

let fields_of body =
  match mfield "additionalModelRequestFields" body with
  | Some (Message.Object fields) -> fields
  | _ -> []

let () =
  let opts effort =
    { Provider_bedrock.default_options with effort = Some effort }
  in
  check "bedrock sonnet effort"
    (fields_of (bedrock ~options:(opts "high") "us.anthropic.claude-sonnet-4-6")
     = [
         ("thinking", Message.Object [ ("type", Message.String "adaptive") ]);
         ( "output_config",
           Message.Object [ ("effort", Message.String "high") ] );
       ]);
  check "bedrock opus binding order"
    (List.map fst
       (fields_of (bedrock ~options:(opts "high") "global.anthropic.claude-opus-5-5"))
     = [ "thinking"; "output_config"; "anthropic_beta" ]);
  check "bedrock gpt-oss effort"
    (fields_of (bedrock ~options:(opts "low") "openai.gpt-oss-120b-1:0")
     = [ ("reasoning_effort", Message.String "low") ]);
  List.iter
    (fun id ->
      check ("bedrock reasoning effort " ^ id)
        (fields_of (bedrock ~options:(opts "low") id)
         = [
             ( "reasoning",
               Message.Object [ ("effort", Message.String "low") ] );
           ]))
    [ "openai.gpt-5.6"; "us.xai.grok-4.6" ];
  check "bedrock nova effort"
    (fields_of (bedrock ~options:(opts "medium") "us.amazon.nova-2-lite-v1:0")
     = [
         ( "reasoningConfig",
           Message.Object
             [
               ("type", Message.String "enabled");
               ("maxReasoningEffort", Message.String "medium");
             ] );
       ]);
  List.iter
    (fun id ->
      check ("bedrock manual effort only " ^ id)
        (fields_of (bedrock ~options:(opts "high") id)
         = [
             ( "output_config",
               Message.Object [ ("effort", Message.String "high") ] );
           ]);
      let options =
        {
          (opts "high") with
          Provider_bedrock.thinking = Some (Provider_bedrock.Thinking_enabled 1024);
        }
      in
      check ("bedrock manual budget " ^ id)
        (fields_of (bedrock ~options id)
         = [
             ( "thinking",
               Message.Object
                 [
                   ("type", Message.String "enabled");
                   ("budget_tokens", Message.Int 1024);
                 ] );
             ( "output_config",
               Message.Object [ ("effort", Message.String "high") ] );
           ]))
    [ "us.anthropic.claude-opus-4-5-20251101-v1:0";
      "us.anthropic.claude-3-7-sonnet-20250219-v1:0" ];
  let options =
    {
      (opts "low") with
      Provider_bedrock.thinking =
        Some (Provider_bedrock.Thinking_adaptive (Some "summarized"));
    }
  in
  check "bedrock adaptive display"
    (fields_of (bedrock ~options "us.anthropic.claude-sonnet-4-6")
     = [
         ( "thinking",
           Message.Object
             [
               ("type", Message.String "adaptive");
               ("display", Message.String "summarized");
             ] );
         ("output_config", Message.Object [ ("effort", Message.String "low") ]);
       ]);
  let options =
    {
      Provider_bedrock.default_options with
      thinking = Some Provider_bedrock.Thinking_disabled;
    }
  in
  check "bedrock disabled"
    (fields_of (bedrock ~options "global.anthropic.claude-opus-5-5")
     = [ ("thinking", Message.Object [ ("type", Message.String "disabled") ]) ]);
  check "bedrock nova high omits inference"
    (mfield "inferenceConfig"
       (bedrock ~options:(opts "high") "us.amazon.nova-2-lite-v1:0")
     = None);
  let options =
    {
      Provider_bedrock.default_options with
      service_tier = Some "priority";
      guardrail = Some ("abc123", "1", Some "enabled", Some "async");
      output_format =
        Some
          ( "json_schema",
            Message.Object
              [
                ("type", Message.String "object");
                ( "properties",
                  Message.Object
                    [
                      ( "product",
                        Message.Object [ ("type", Message.String "integer") ] );
                    ] );
              ],
            Some "answer",
            None );
      request_metadata = Some [ ("suite", "opencode-ai") ];
    }
  in
  let body = bedrock ~options "us.anthropic.claude-sonnet-4-6" in
  check "bedrock service tier"
    (mfield "serviceTier" body
     = Some (Message.Object [ ("type", Message.String "priority") ]));
  check "bedrock guardrail"
    (mfield "guardrailConfig" body
     = Some
         (Message.Object
            [
              ("guardrailIdentifier", Message.String "abc123");
              ("guardrailVersion", Message.String "1");
              ("trace", Message.String "enabled");
              ("streamProcessingMode", Message.String "async");
            ]));
  (match mfield "outputConfig" body with
   | Some output -> (
       match Option.bind (mfield "textFormat" output) (mfield "structure") with
       | Some structure -> (
           match mfield "jsonSchema" structure with
           | Some (Message.Object fields) ->
               check "bedrock schema field order"
                 (List.map fst fields = [ "name"; "schema" ]);
               check "bedrock schema text"
                 (List.assoc_opt "schema" fields
                  = Some
                      (Message.String
                         {|{"type":"object","properties":{"product":{"type":"integer"}}}|}))
           | _ -> check "bedrock jsonSchema shape" false)
       | None -> check "bedrock structure shape" false)
   | None -> check "bedrock outputConfig present" false);
  check "bedrock metadata"
    (mfield "requestMetadata" body
     = Some (Message.Object [ ("suite", Message.String "opencode-ai") ]))

(* ---------- media harness ---------- *)

let model ?(package = None) ?(settings = None) ~provider ~id () :
    Models_catalog.model_info =
  {
    id;
    model_id = id;
    provider_id = provider;
    canonical = None;
    type_ = "image";
    family = None;
    name = id;
    package;
    settings;
    headers = None;
    body = None;
    capabilities =
      {
        tools = true;
        input = [ "text"; "image" ];
        output = [ "text"; "image" ];
        temperature = None;
        reasoning_updates = None;
        reasoning_block_binding = None;
        tools_async = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
      };
    variants = [];
    released = 0.;
    cost = [];
    status = "active";
    enabled = true;
    speed = None;
    promotion = None;
    limit_context = 0;
    limit_input = None;
    limit_output = 0;
  }

let snapshot provider models : Models_catalog.snapshot =
  {
    provider =
      {
        (Models_catalog.empty_provider provider) with
        package = "@opencode/ai/providers/" ^ provider;
      };
    models;
    environment = [];
  }

let requests = ref []
let responder = ref (fun _ -> (400, "{}"))

let mock_http (request : Provider_transport.request) =
  requests := request :: !requests;
  let status, body = !responder request in
  Ok ({ Provider_transport.status; headers = [] }, body)

let env_of catalog =
  Generate_ops.make_env ~catalog
    ~credentials:(Credential.create_store ())
    ~getenv:(fun _ -> None) ~http:mock_http
    ~text_generate:(fun ~prompt ~model:_ -> Ok prompt)
    ()

let payload provider id extra =
  j
    (Printf.sprintf {|{"model":{"providerID":"%s","id":"%s"}%s}|} provider id
       extra)

let last () = List.hd !requests

let header request name =
  let headers =
    match Provider_transport.auth_headers request with
    | Ok headers -> headers
    | Error _ -> request.headers
  in
  Provider_transport.header_value name headers

(* ---------- cloudflare-workers-ai-images ---------- *)

let () =
  responder :=
    (fun _ ->
      ( 200,
        {|{"result":{"image":"iVBORw0KGgo=","usage":{"neurons":12}},"success":true,"errors":[],"messages":[]}|}
      ));
  let catalog =
    [
      snapshot "cloudflare-workers-ai"
        [
          model
            ~package:
              (Some "@opencode/ai/providers/cloudflare-workers-ai/images")
            ~settings:(Some (j {|{"apiKey":"test","accountId":"test-account"}|}))
            ~provider:"cloudflare-workers-ai" ~id:"@cf/leonardo/lucid-origin"
            ();
          model
            ~package:
              (Some "@opencode/ai/providers/cloudflare-workers-ai/images")
            ~settings:(Some (j {|{"apiKey":"test","accountId":"test-account"}|}))
            ~provider:"cloudflare-workers-ai"
            ~id:"@cf/black-forest-labs/flux-2-klein-4b" ();
          model
            ~package:
              (Some "@opencode/ai/providers/cloudflare-workers-ai/images")
            ~settings:(Some (j {|{"apiKey":"test","accountId":"test-account"}|}))
            ~provider:"cloudflare-workers-ai" ~id:"@cf/lykon/dreamshaper-8-lcm"
            ();
        ];
    ]
  in
  let ops = Generate_ops.generate_ops (env_of catalog) in
  requests := [];
  let result =
    ops.image
      (payload "cloudflare-workers-ai" "@cf/leonardo/lucid-origin"
         {|,"prompt":"A red apple","native":{"width":512,"height":256,"seed":7,"steps":4,"guidance":3},"http":{"body":{"guidance":5}}|})
  in
  (match result with
   | Ok json ->
       check "cf native usage"
         (contains (Json.to_string json) {|"neurons":12|});
       (match field "images" json with
        | Some (Json.Array [ image ]) ->
            check "cf mime" (field "mime" image = Some (Json.String "image/png"))
        | _ -> check "cf images shape" false)
   | Error _ -> check "cf generate ok" false);
  let request = last () in
  check "cf run url"
    (request.url
     = "https://api.cloudflare.com/client/v4/accounts/test-account/ai/run/@cf/leonardo/lucid-origin");
  check "cf auth" (header request "authorization" = Some "Bearer test");
  let body = j request.body in
  check "cf body guidance http wins"
    (field "guidance" body = Some (Json.Number "5"));
  check "cf body width" (field "width" body = Some (Json.Number "512"));
  (* FLUX.2 numbered multipart files *)
  requests := [];
  (match
     ops.image
       (payload "cloudflare-workers-ai" "@cf/black-forest-labs/flux-2-klein-4b"
          {|,"prompt":"Put the cat from image 1 in image 0","images":[{"data":"AQI=","mime":"image/png"},{"data":"AwQ=","mime":"image/jpeg"}]|})
   with
   | Ok _ -> ()
   | Error _ -> check "cf flux2 ok" false);
  let request = last () in
  check "cf flux2 multipart" (contains request.content_type "multipart/form-data");
  check "cf flux2 input_image_0" (contains request.body "name=\"input_image_0\"");
  check "cf flux2 input_image_1" (contains request.body "name=\"input_image_1\"");
  check "cf flux2 prompt" (contains request.body "Put the cat from image 1 in image 0");
  (* JSON model first image as image_b64 *)
  requests := [];
  responder := (fun _ -> (200, "\137PNG"));
  (match
     ops.image
       (payload "cloudflare-workers-ai" "@cf/lykon/dreamshaper-8-lcm"
          {|,"prompt":"Make it green","images":[{"data":"AQID","mime":"image/png"}]|})
   with
   | Ok _ -> ()
   | Error _ -> check "cf json image ok" false);
  let body = j (last ()).body in
  check "cf image_b64" (field "image_b64" body = Some (Json.String "AQID"));
  (* unsupported n and several JSON images, nothing sent *)
  requests := [];
  (match
     ops.image
       (payload "cloudflare-workers-ai" "@cf/black-forest-labs/flux-2-klein-4b"
          {|,"prompt":"test","n":2|})
   with
   | Ok _ -> check "cf n rejected" false
   | Error _ -> ());
  (match
     ops.image
       (payload "cloudflare-workers-ai" "@cf/lykon/dreamshaper-8-lcm"
          {|,"prompt":"test","images":[{"data":"AQ==","mime":"image/png"},{"data":"AQ==","mime":"image/png"}]|})
   with
   | Ok _ -> check "cf several rejected" false
   | Error _ -> ());
  check "cf unsupported not sent" (!requests = []);
  (* envelope without image is InvalidOutput *)
  responder :=
    (fun _ -> (200, {|{"result":{},"success":true,"errors":[],"messages":[]}|}));
  (match
     ops.image
       (payload "cloudflare-workers-ai" "@cf/leonardo/lucid-origin"
          {|,"prompt":"test"|})
   with
   | Ok _ -> check "cf empty envelope rejected" false
   | Error _ -> ())

(* ---------- zai-images ---------- *)

let () =
  responder :=
    (fun (request : Provider_transport.request) ->
      if contains request.url "cdn.z.ai" then (200, "png-bytes")
      else
        ( 200,
          {|{"created":1760335349,"id":"generation-1","request_id":"request-1","data":[{"url":"https://cdn.z.ai/generated.png"}],"content_filter":[{"role":"future-role","level":4.5}]}|}
        ));
  let catalog =
    [
      snapshot "zai"
        [
          model ~package:(Some "@opencode/ai/providers/zai/images")
            ~settings:
              (Some
                 (j
                    {|{"apiKey":"test","baseURL":"https://api.z.ai.test/api/paas/v4","headers":{"x-default":"yes"},"body":{"configured":true,"quality":"configured"}}|}))
            ~provider:"zai" ~id:"glm-image" ();
        ];
    ]
  in
  let ops = Generate_ops.generate_ops (env_of catalog) in
  requests := [];
  let result =
    ops.image
      (payload "zai" "glm-image"
         {|,"prompt":"A red circle on a white background","native":{"quality":"hd","userID":"alias-user","user_id":"raw-user","future_option":true},"http":{"headers":{"x-request":"yes"},"query":{"trace":"request"},"body":{"quality":"final","user_id":"final-user"}}|})
  in
  (match result with
   | Ok json ->
       check "zai native metadata"
         (contains (Json.to_string json) {|"requestID":"request-1"|});
       check "zai native contentFilter"
         (contains (Json.to_string json) {|"contentFilter"|})
   | Error _ -> check "zai generate ok" false);
  let request =
    List.find
      (fun (r : Provider_transport.request) ->
        contains r.url "/images/generations")
      !requests
  in
  check "zai url"
    (request.url
     = "https://api.z.ai.test/api/paas/v4/images/generations?trace=request");
  check "zai auth" (header request "authorization" = Some "Bearer test");
  check "zai default header" (header request "x-default" = Some "yes");
  check "zai request header" (header request "x-request" = Some "yes");
  let body = j request.body in
  check "zai quality final" (field "quality" body = Some (Json.String "final"));
  check "zai user final" (field "user_id" body = Some (Json.String "final-user"));
  check "zai alias dropped" (field "userID" body = None);
  check "zai future" (field "future_option" body = Some (Json.Bool true));
  check "zai configured" (field "configured" body = Some (Json.Bool true));
  (* alias alone lowers to user_id *)
  let body =
    match
      Provider_media.zai_images_body
        (Provider_media.image_request ~model:"model" ~prompt:"test"
           ~native:(j {|{"quality":"future-quality","userID":"x","user_id":"raw-user"}|})
           ())
    with
    | Ok body -> body
    | Error _ -> failwith "zai body"
  in
  check "zai raw wins" (field "user_id" body = Some (Json.String "raw-user"));
  check "zai alias absent" (field "userID" body = None);
  (* strict decode *)
  let route = Option.get (Provider_media.find_route "zai-images") in
  List.iter
    (fun text ->
      match Provider_media.decode_images route (j text) with
      | Ok _ -> check ("zai invalid rejected " ^ text) false
      | Error _ -> ())
    [
      {|{}|};
      {|{"data":[]}|};
      {|{"data":[{"b64_json":"image"}]}|};
      {|{"data":[{"url":1}]}|};
      {|{"data":[{"url":"https://example.test/image.jpg"}],"content_filter":[{"role":1,"level":"high"}]}|};
    ]

(* ---------- alibaba-images ---------- *)

let () =
  responder :=
    (fun (request : Provider_transport.request) ->
      if contains request.url "oss.example" then (200, "png-bytes")
      else
        ( 200,
          {|{"output":{"choices":[{"message":{"content":[{"image":"https://oss.example/first.png","type":"image"}]}},{"message":{"content":[{"image":"https://oss.example/second.png","type":"image"}]}}],"finished":true},"usage":{"image_count":2,"size":"1024*768"},"request_id":"request-1"}|}
        ));
  let catalog =
    [
      snapshot "alibaba"
        [
          model ~package:(Some "@opencode/ai/providers/alibaba/images")
            ~settings:
              (Some
                 (j
                    {|{"apiKey":"test","region":"cn-beijing","workspaceID":"llm-fixture","headers":{"x-default":"yes"}}|}))
            ~provider:"alibaba" ~id:"wan2.7-image-pro" ();
          model ~package:(Some "@opencode/ai/providers/alibaba/images")
            ~settings:(Some (j {|{"apiKey":"test","region":"ap-southeast-1"}|}))
            ~provider:"alibaba" ~id:"qwen-image-2.0" ();
        ];
    ]
  in
  let ops = Generate_ops.generate_ops (env_of catalog) in
  requests := [];
  let result =
    ops.image
      (payload "alibaba" "wan2.7-image-pro"
         {|,"prompt":"Put the clock from image 1 into image 2","images":[{"url":"https://example.test/clock.png"},{"data":"AQID","mime":"image/png"}],"n":2,"native":{"size":"1024*768","seed":7,"negativePrompt":"blurry","watermark":false,"thinkingMode":true,"bbox_list":[[],[[1,2,3,4]]]},"http":{"body":{"parameters":{"watermark":true}}}|})
  in
  (match result with
   | Ok json ->
       check "alibaba native"
         (contains (Json.to_string json) {|"requestID":"request-1"|});
       (match field "images" json with
        | Some (Json.Array images) ->
            check "alibaba two images" (List.length images = 2)
        | _ -> check "alibaba images shape" false)
   | Error _ -> check "alibaba generate ok" false);
  let request =
    List.find
      (fun (r : Provider_transport.request) ->
        contains r.url "multimodal-generation")
      !requests
  in
  check "alibaba workspace url"
    (request.url
     = "https://llm-fixture.cn-beijing.maas.aliyuncs.com/api/v1/services/aigc/multimodal-generation/generation");
  check "alibaba auth" (header request "authorization" = Some "Bearer test");
  check "alibaba default header" (header request "x-default" = Some "yes");
  let body = j request.body in
  (match
     Option.bind (field "input" body) (fun input -> field "messages" input)
   with
   | Some (Json.Array [ message ]) -> (
       match field "content" message with
       | Some (Json.Array content) ->
           check "alibaba content images then text"
             (List.map
                (fun item ->
                  match (field "image" item, field "text" item) with
                  | Some (Json.String _), _ -> "image"
                  | _, Some (Json.String _) -> "text"
                  | _ -> "?")
                content
              = [ "image"; "image"; "text" ]);
           check "alibaba data uri"
             (field "image" (List.nth content 1)
              = Some (Json.String "data:image/png;base64,AQID"))
       | _ -> check "alibaba content shape" false)
   | _ -> check "alibaba messages shape" false);
  (match field "parameters" body with
   | Some parameters ->
       check "alibaba size"
         (field "size" parameters = Some (Json.String "1024*768"));
       check "alibaba n" (field "n" parameters = Some (Json.Number "2"));
       check "alibaba seed" (field "seed" parameters = Some (Json.Number "7"));
       check "alibaba negative_prompt"
         (field "negative_prompt" parameters = Some (Json.String "blurry"));
       check "alibaba watermark http wins"
         (field "watermark" parameters = Some (Json.Bool true));
       check "alibaba thinking_mode"
         (field "thinking_mode" parameters = Some (Json.Bool true));
       check "alibaba bbox_list" (field "bbox_list" parameters <> None)
   | None -> check "alibaba parameters present" false);
  (* regional shared host *)
  requests := [];
  responder :=
    (fun (request : Provider_transport.request) ->
      if contains request.url "oss.example" then (200, "png")
      else
        ( 200,
          {|{"output":{"choices":[{"message":{"content":[{"image":"https://oss.example/generated.png"}]}}]}}|}
        ));
  (match
     ops.image (payload "alibaba" "qwen-image-2.0" {|,"prompt":"test"|})
   with
   | Ok _ -> ()
   | Error _ -> check "alibaba regional ok" false);
  check "alibaba regional url"
    (contains (last ()).url "dashscope-intl.aliyuncs.com"
     || List.exists
          (fun (r : Provider_transport.request) ->
            contains r.url "dashscope-intl.aliyuncs.com")
          !requests);
  (* aspect/resolution unsupported message *)
  (match
     Provider_media.alibaba_images_body
       (Provider_media.image_request ~model:"qwen-image-2.0" ~prompt:"test"
          ~aspect:"1:1" ~resolution:"4K" ())
   with
   | Ok _ -> check "alibaba 4K rejected" false
   | Error error ->
       check "alibaba 4K operation" (error.operation = "media.resolution");
       check "alibaba 4K message"
         (contains error.message "can't render 1:1 at 4K"));
  (* strict decode *)
  let route = Option.get (Provider_media.find_route "alibaba-images") in
  List.iter
    (fun text ->
      match Provider_media.decode_images route (j text) with
      | Ok _ -> check ("alibaba invalid rejected " ^ text) false
      | Error _ -> ())
    [
      {|{}|};
      {|{"output":{"choices":[]}}|};
      {|{"output":{"choices":[{"message":{"content":[{"text":"no image"}]}}]}}|};
      {|{"output":{"choices":[{"message":{"content":[{"image":1}]}}]}}|};
    ]

(* ---------- opencode speech language ---------- *)

let () =
  let request =
    Provider_media.speech_request ~model:"gpt-4o-mini-tts" ~text:"Hola"
      ~voice:"coral" ~language:"es" ()
  in
  (match Provider_media.openai_speech_body ~language_allowed:true request with
   | Ok body ->
       check "opencode speech language"
         (field "language" body = Some (Json.String "es"));
       check "opencode speech voice"
         (field "voice" body = Some (Json.String "coral"))
   | Error _ -> check "opencode speech ok" false);
  match Provider_media.openai_speech_body request with
  | Ok _ -> check "openai speech language rejected" false
  | Error error -> check "openai speech language op" (error.operation = "media.language")

let () = print_endline "test_ut_ai26 ok"
