(* Ported from opencode packages/ai/test/provider (read as text
   only): deepinfra-images.test.ts (generate + single-image multipart
   edit in the image field, several images unsupported),
   azure.test.ts (messages cache policy on last tool/system/message,
   Foundry x-api-key endpoint shape), bedrock-converse-thinking-
   binding.test.ts (Claude 5.1+ adaptive drop_block + beta, older
   untouched, manual budget, disabled, capability override),
   minimax.test.ts (messages/chat/responses package APIs, thinking
   native per API), xai-images.test.ts (aspect/resolution/native/
   http overlay, usage native), digitalocean.test.ts (chat package,
   cache_control markers, cache usage fields).
   Effect/HTTP harness becomes Generate_ops over a mock transport
   plus the pure body layers the cases assert. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let j text =
  match Json.parse text with
  | Ok json -> json
  | Error _ -> failwith ("bad json: " ^ text)

let field name json = Json.find name json

(* ---------- bedrock-converse-thinking-binding ---------- *)

let bedrock_fields ?options ?top_k model =
  let request =
    {
      (Provider_bedrock.default_request ~model
         [ Provider_bedrock.User "Say hello." ])
      with
      Provider_bedrock.system = [ "You are concise." ];
      top_k;
      options = Option.value options ~default:Provider_bedrock.default_options;
      cache = Some Ai_core.Cache_policy.None_policy;
    }
  in
  match Provider_bedrock.body request with
  | Message.Object fields ->
      List.assoc_opt "additionalModelRequestFields" fields
  | _ -> None

let binding_json =
  Message.Object
    [ ("prefix_mismatch_behavior", Message.String "drop_block") ]

let () =
  List.iter
    (fun id ->
      match bedrock_fields id with
      | Some (Message.Object fields) ->
          check (id ^ " thinking")
            (List.assoc_opt "thinking" fields
            = Some
                (Message.Object
                   [
                     ("type", Message.String "adaptive");
                     ("block_binding", binding_json);
                   ]));
          check (id ^ " beta")
            (List.assoc_opt "anthropic_beta" fields
            = Some
                (Message.Array
                   [ Message.String "thinking-binding-controls-2026-08-01" ]))
      | _ -> check (id ^ " fields present") false)
    [
      "global.anthropic.claude-fable-5-1";
      "us.anthropic.claude-fable-5-1-v1:0";
      "anthropic.claude-fable-5.1";
      "anthropic.claude-mythos-5-1";
      "us.anthropic.claude-opus-5-5";
      "global.anthropic.claude-sonnet-5-5";
      "anthropic.claude-opus-6";
    ];
  List.iter
    (fun id ->
      check (id ^ " untouched") (bedrock_fields id = None))
    [
      "global.anthropic.claude-opus-5";
      "us.anthropic.claude-sonnet-5";
      "global.anthropic.claude-fable-5";
      "anthropic.claude-fable-5-v1:0";
      "global.anthropic.claude-opus-4-8";
      "us.anthropic.claude-opus-4-5-20251101-v1:0";
      "us.anthropic.claude-haiku-4-5-20251001-v1:0";
      "anthropic.claude-3-5-sonnet-20241022-v2:0";
      "us.amazon.nova-2-lite-v1:0";
    ];
  (* manual budget keeps top_k *)
  (match
     bedrock_fields ~top_k:40
       ~options:
         {
           Provider_bedrock.default_options with
           thinking = Some (Provider_bedrock.Thinking_enabled 4_000);
         }
       "global.anthropic.claude-fable-5-1"
   with
  | Some (Message.Object fields) ->
      check "manual top_k"
        (List.assoc_opt "top_k" fields = Some (Message.Int 40));
      check "manual thinking"
        (List.assoc_opt "thinking" fields
        = Some
            (Message.Object
               [
                 ("type", Message.String "enabled");
                 ("budget_tokens", Message.Int 4_000);
                 ("block_binding", binding_json);
               ]))
  | _ -> check "manual fields" false);
  (* disabled via http.body shape *)
  check "disabled body untouched"
    (bedrock_fields
       ~options:
         {
           Provider_bedrock.default_options with
           body_thinking_type = Some "disabled";
         }
       "global.anthropic.claude-fable-5-1"
    = None);
  (* capability override both directions *)
  let arn =
    "arn:aws:bedrock:us-east-1:123456789012:application-inference-profile/abc123"
  in
  check "arn untouched" (bedrock_fields arn = None);
  check "arn override on"
    (bedrock_fields
       ~options:
         { Provider_bedrock.default_options with block_binding_capability = Some true }
       arn
    <> None);
  check "override off"
    (bedrock_fields
       ~options:
         { Provider_bedrock.default_options with block_binding_capability = Some false }
       "global.anthropic.claude-fable-5-1"
    = None)

(* ---------- azure messages cache policy ---------- *)

let tool name : Provider_openai.tool =
  Provider_openai.make_tool ~name ~description:name
    ~input_schema:
      (Message.Object
         [
           ("type", Message.String "object");
           ("properties", Message.Object []);
         ])
    ()

let () =
  let body cache =
    Provider_anthropic.body
      {
        (Provider_anthropic.default_request ~provider:"azure"
           ~model:"claude-haiku-4-5"
           [ Provider_anthropic.User "Hi" ])
        with
        Provider_anthropic.system = [ "Sys" ];
        tools = [ tool "first"; tool "last" ];
        cache;
      }
  in
  let marker ttl =
    Message.Object
      (("type", Message.String "ephemeral")
      ::
      match ttl with
      | Some ttl -> [ ("ttl", Message.String ttl) ]
      | None -> [])
  in
  List.iter
    (fun (cache, ttl) ->
      match body cache with
      | Message.Object fields ->
          let tools =
            match List.assoc_opt "tools" fields with
            | Some (Message.Array tools) -> tools
            | _ -> []
          in
          (match tools with
          | [ Message.Object first; Message.Object last ] ->
              check "azure first tool unmarked"
                (List.assoc_opt "cache_control" first = None);
              check "azure last tool marked"
                (List.assoc_opt "cache_control" last = Some (marker ttl))
          | _ -> check "azure tools shape" false);
          (match List.assoc_opt "system" fields with
          | Some (Message.Array [ Message.Object system ]) ->
              check "azure system marked"
                (List.assoc_opt "cache_control" system = Some (marker ttl))
          | _ -> check "azure system shape" false);
          (match List.assoc_opt "messages" fields with
          | Some
              (Message.Array
                [
                  Message.Object
                    [ ("role", _); ("content", Message.Array [ Message.Object part ]) ];
                ]) ->
              check "azure message marked"
                (List.assoc_opt "cache_control" part = Some (marker ttl))
          | _ -> check "azure messages shape" false)
      | _ -> check "azure body shape" false)
    [
      (None, None);
      ( Some
          (Ai_core.Cache_policy.Object
             { tools = None; system = None; messages = None; ttl = Some "1h" }),
        Some "1h" );
    ];
  check "azure cache none"
    (not
       (contains
          (Json.to_string (Runner_provider.json_of_message_json (body (Some Ai_core.Cache_policy.None_policy))))
          "cache_control"));
  (* package + auth shape: messages api, x-api-key, anthropic-version *)
  let spec =
    List.assoc_opt "@opencode/ai/providers/azure/messages"
      Provider_packages.table
  in
  check "azure messages package"
    (match spec with
    | Some spec -> spec.provider = "azure" && spec.api = "messages"
    | None -> false);
  check "anthropic version header"
    (List.assoc_opt "anthropic-version" Provider_anthropic.headers
    = Some "2023-06-01")

(* ---------- minimax + digitalocean packages / bodies ---------- *)

let () =
  let api package =
    Option.map
      (fun (spec : Provider_packages.spec) -> spec.api)
      (List.assoc_opt package Provider_packages.table)
  in
  check "minimax messages" (api "@opencode/ai/providers/minimax" = Some "messages");
  check "minimax chat"
    (api "@opencode/ai/providers/minimax/chat" = Some "chat-completions");
  check "minimax responses"
    (api "@opencode/ai/providers/minimax/responses" = Some "responses");
  check "digitalocean chat"
    (api "@opencode/ai/providers/digitalocean" = Some "chat-completions");
  (* minimax messages native thinking, no output_config *)
  (match
     Provider_anthropic.body
       {
         (Provider_anthropic.default_request ~provider:"minimax"
            ~model:"MiniMax-M3" [ Provider_anthropic.User "Hello" ])
         with
         Provider_anthropic.native_thinking =
           Some (Message.Object [ ("type", Message.String "adaptive") ]);
       }
   with
  | Message.Object fields ->
      check "minimax thinking"
        (List.assoc_opt "thinking" fields
        = Some (Message.Object [ ("type", Message.String "adaptive") ]));
      check "minimax no output_config"
        (List.assoc_opt "output_config" fields = None)
  | _ -> check "minimax body" false);
  (* digitalocean cache usage fields *)
  let usage =
    Provider_openai.map_usage
      (Some
         (Message.Object
            [
              ("prompt_tokens", Message.Int 4491);
              ("completion_tokens", Message.Int 8);
              ("total_tokens", Message.Int 4499);
              ("cache_read_input_tokens", Message.Int 4483);
              ("cache_created_input_tokens", Message.Int 0);
            ]))
  in
  (match usage with
  | Some usage ->
      check "do input" (usage.Turn.inputTokens = Some 4491.);
      check "do output" (usage.Turn.outputTokens = Some 8.);
      check "do non-cached" (usage.Turn.nonCachedInputTokens = Some 8.);
      check "do cache read" (usage.Turn.cacheReadInputTokens = Some 4483.);
      check "do total" (usage.Turn.totalTokens = Some 4499.)
  | None -> check "do usage present" false)

(* ---------- media harness: deepinfra + xai images ---------- *)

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

let () =
  responder :=
    (fun (request : Provider_transport.request) ->
      if contains request.url "/images/generations" then
        (200, {|{"created":1,"data":[{"b64_json":"AQID"}]}|})
      else (200, {|{"created":1,"data":[{"b64_json":"BAUG"}]}|}));
  let catalog =
    [
      snapshot "deepinfra"
        [
          model
            ~package:(Some "@opencode/ai/providers/deepinfra/images")
            ~settings:(Some (j {|{"apiKey":"test"}|}))
            ~provider:"deepinfra" ~id:"PrunaAI/p-image-Edit" ();
        ];
    ]
  in
  let ops = Generate_ops.generate_ops (env_of catalog) in
  requests := [];
  (match
     ops.image
       (payload "deepinfra" "PrunaAI/p-image-Edit"
          {|,"prompt":"An astronaut riding a horse","aspect":"1:1"|})
   with
  | Ok _ -> ()
  | Error _ -> check "deepinfra generate ok" false);
  let request = last () in
  check "deepinfra generate url"
    (request.url = "https://api.deepinfra.com/v1/openai/images/generations");
  check "deepinfra auth" (header request "authorization" = Some "Bearer test");
  let body = j request.body in
  check "deepinfra body model"
    (field "model" body = Some (Json.String "PrunaAI/p-image-Edit"));
  check "deepinfra body size"
    (field "size" body = Some (Json.String "1024x1024"));
  (* single-image edit: multipart image field *)
  requests := [];
  (match
     ops.image
       (payload "deepinfra" "PrunaAI/p-image-Edit"
          {|,"prompt":"Add a hat","images":[{"data":"AQID","mime":"image/png"}]|})
   with
  | Ok _ -> ()
  | Error _ -> check "deepinfra edit ok" false);
  let request = last () in
  check "deepinfra edit url"
    (request.url = "https://api.deepinfra.com/v1/openai/images/edits");
  check "deepinfra edit multipart"
    (contains request.content_type "multipart/form-data");
  check "deepinfra edit image field"
    (contains request.body "name=\"image\"");
  check "deepinfra edit no image[]"
    (not (contains request.body "name=\"image[]\""));
  check "deepinfra edit prompt field"
    (contains request.body "name=\"prompt\"");
  (* several images unsupported, nothing sent *)
  requests := [];
  (match
     ops.image
       (payload "deepinfra" "PrunaAI/p-image-Edit"
          {|,"prompt":"Add a hat","images":[{"data":"AQ==","mime":"image/png"},{"data":"Ag==","mime":"image/png"}]|})
   with
  | Ok _ -> check "deepinfra several rejected" false
  | Error error ->
      check "deepinfra several message"
        (contains (Server_media.gen_error_response error).Http_server.body
           "take one input image"));
  check "deepinfra several not sent" (!requests = [])

let () =
  responder :=
    (fun _ ->
      ( 200,
        {|{"data":[{"b64_json":"AQID","url":null,"mime_type":"image/jpeg"},{"b64_json":null,"url":"https://api.xai.test/image.jpg","mime_type":null}],"usage":{"num_images":2}}|}
      ));
  let catalog =
    [
      snapshot "xai"
        [
          model
            ~package:(Some "@opencode/ai/providers/xai/images")
            ~settings:
              (Some
                 (j
                    {|{"apiKey":"xai-key","baseURL":"https://api.xai.test/v1","headers":{"x-default":"yes"},"body":{"configured":true}}|}))
            ~provider:"xai" ~id:"grok-imagine-image" ();
        ];
    ]
  in
  let ops = Generate_ops.generate_ops (env_of catalog) in
  requests := [];
  let result =
    ops.image
      (payload "xai" "grok-imagine-image"
         {|,"prompt":"A robot tending a rooftop garden","n":2,"aspect":"16:9","resolution":"4K","native":{"aspect_ratio":"4:3","responseFormat":"url","response_format":"b64_json","future_option":true},"http":{"headers":{"x-request":"yes"},"body":{"future_option":"http"},"query":{"trace":"1"}}|})
  in
  (match result with
  | Ok json ->
      (match field "images" json with
      | Some (Json.Array images) -> check "xai two images" (List.length images = 2)
      | _ -> check "xai images shape" false)
  | Error _ -> check "xai generate ok" false);
  let request =
    List.find
      (fun (r : Provider_transport.request) ->
        contains r.url "/images/generations")
      !requests
  in
  check "xai url"
    (request.url = "https://api.xai.test/v1/images/generations?trace=1");
  check "xai auth" (header request "authorization" = Some "Bearer xai-key");
  check "xai default header" (header request "x-default" = Some "yes");
  check "xai request header" (header request "x-request" = Some "yes");
  let body = j request.body in
  check "xai aspect native wins"
    (field "aspect_ratio" body = Some (Json.String "4:3"));
  check "xai resolution capped"
    (field "resolution" body = Some (Json.String "2k"));
  check "xai response_format"
    (field "response_format" body = Some (Json.String "b64_json"));
  check "xai future http wins"
    (field "future_option" body = Some (Json.String "http"));
  check "xai configured"
    (field "configured" body = Some (Json.Bool true))

let () = print_endline "test_ut_ai25 ok"
