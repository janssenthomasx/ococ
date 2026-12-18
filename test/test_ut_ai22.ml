(* Ported from opencode packages/ai/test (read as text only):
   provider/media-entrypoints.test.ts (image/video/decision/embedding/
   transcription entrypoints send configured requests; openai-compatible
   without baseURL fails before sending),
   provider/error-retention.test.ts (complete event + HTTP context +
   cause retained on the flat error, not only the reason layer),
   google-interactions-images.test.ts (start body, status table,
   result decode/usage/native, terminal failures, Vertex bases),
   image-job.test.ts (queued vs inline job operations),
   keyless-auth.test.ts (apiKey:false sends no auth header, caller
   authorization survives, Azure key replaces it),
   provider-package.test.ts (package table maps media entrypoints to
   their APIs; route selection follows the package).
   Effect/HTTP harness becomes Generate_ops over a mock transport
   capturing url/headers/body, answering 400 like the original. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let j text =
  match Json.parse text with Ok json -> json | Error _ -> failwith ("bad json: " ^ text)

(* ---------- error-retention ---------- *)

let () =
  let cases =
    [
      ( "anthropic",
        {|{"type":"error","error":{"type":"rate_limit_error","message":"Slow down","details":{"opaque":[1,2]}},"trace":{"opaque":"outer"}}|},
        fun payload ->
          Provider_anthropic.step (Provider_anthropic.create_parser ()) payload
      );
      ( "openai chat",
        {|{"error":{"code":"rate_limit_exceeded","message":"Slow down","details":{"opaque":[1,2]}},"trace":{"opaque":"outer"}}|},
        fun payload ->
          Provider_openai.step (Provider_openai.create_parser ()) payload );
      ( "openai responses",
        {|{"type":"response.failed","response":{"id":"resp_error","error":{"code":"rate_limit_exceeded","message":"Slow down","details":{"opaque":[1,2]}},"opaque":{"upstream":true}},"trace":{"opaque":"outer"}}|},
        fun payload ->
          Provider_responses.step (Provider_responses.create_parser ()) payload
      );
      ( "gemini",
        {|{"error":{"code":429,"status":"RESOURCE_EXHAUSTED","message":"Slow down","details":{"opaque":[1,2]}},"trace":{"opaque":"outer"}}|},
        fun payload ->
          Provider_gemini.step (Provider_gemini.create_parser ()) payload );
    ]
  in
  List.iter
    (fun (name, body, step) ->
      match step body with
      | Error (error : Provider_openai.error) ->
          check (name ^ " message") (contains error.message "Slow down");
          check (name ^ " rate-limit") (error.problem = "rate-limit");
          check (name ^ " body verbatim") (error.body = Some body);
          check (name ^ " cause none") (error.cause = None);
          let attached =
            Provider_openai.with_http error
              ~url:"https://provider.test/responses" ~status:200
              ~headers:[ ("x-provider-trace", "trace-1") ]
          in
          (match attached.http with
           | Some http ->
               check (name ^ " http status") (http.status = 200);
               check (name ^ " http header")
                 (List.assoc_opt "x-provider-trace" http.headers
                 = Some "trace-1");
               check (name ^ " http url")
                 (contains http.url "https://provider.test/")
           | None -> check (name ^ " http present") false)
      | Ok _ -> check (name ^ " error expected") false)
    cases;
  (* message-less Gemini 429 classifies from status *)
  (match
     Provider_gemini.step (Provider_gemini.create_parser ())
       {|{"error":{"code":429,"status":"RESOURCE_EXHAUSTED","details":{"opaque":[1,2]}},"trace":{"opaque":"outer"}}|}
   with
   | Error (error : Provider_openai.error) ->
       check "gemini messageless message" (error.message = "RESOURCE_EXHAUSTED");
       check "gemini messageless rate-limit" (error.problem = "rate-limit");
       check "gemini messageless body" (error.body <> None)
   | Ok _ -> check "gemini messageless error" false);
  (* malformed Gemini error: string and explicit null *)
  List.iter
    (fun body ->
      match Provider_gemini.step (Provider_gemini.create_parser ()) body with
      | Error (error : Provider_openai.error) ->
          check "gemini malformed invalid-output"
            (error.problem = "invalid-output");
          check "gemini malformed message"
            (contains error.message
               "Invalid google/generate-content stream event");
          check "gemini malformed body" (error.body = Some body);
          check "gemini malformed cause" (error.cause <> None)
      | Ok _ -> check "gemini malformed error" false)
    [
      {|{"error":"RESOURCE_EXHAUSTED","trace":{"opaque":"outer"}}|};
      {|{"error":null,"trace":{"opaque":"outer"}}|};
    ];
  (* malformed Anthropic frame keeps body + decode cause *)
  let body =
    {|{"type":"error","error":{"message":42,"opaque":{"nested":true}},"trace":"outer"}|}
  in
  (match Provider_anthropic.step (Provider_anthropic.create_parser ()) body with
   | Error (error : Provider_openai.error) ->
       check "anthropic malformed invalid-output"
         (error.problem = "invalid-output");
       check "anthropic malformed body" (error.body = Some body);
       check "anthropic malformed cause" (error.cause <> None)
   | Ok _ -> check "anthropic malformed error" false);
  (* transport http failure retains body/http *)
  let error =
    Provider_transport.error_of_response
      ~url:"https://provider.test/responses" ~status:429
      ~headers:[ ("x-provider-trace", "fallback-1"); ("retry-after", "7") ]
      body
  in
  check "transport body" (error.body = Some body);
  (match error.http with
   | Some http ->
       check "transport http url"
         (http.url = "https://provider.test/responses");
       check "transport http status" (http.status = 429);
       check "transport http header"
         (List.assoc_opt "x-provider-trace" http.headers = Some "fallback-1")
   | None -> check "transport http present" false);
  (* reason layer cause *)
  let reason =
    Provider_error.classify_provider_failure ~message:"Slow down"
      ~status:429 ~raw_body:body ~cause:"decode failed" ()
  in
  check "reason body" (reason.body = Some body);
  check "reason cause" (reason.cause = Some "decode failed")

(* ---------- media entrypoints harness ---------- *)

let model ?(package = None) ?(settings = None) ?(headers = None) ?(body = None) ~provider ~id ~type_ () :
    Models_catalog.model_info =
  {
    id;
    model_id = id;
    provider_id = provider;
    canonical = None;
    type_;
    family = None;
    name = id;
    package;
    settings;
    headers;
    body;
    capabilities =
      {
        tools = true;
        input = [ "text"; "image" ];
        output = [ "text"; "image" ];
        temperature = None;
        reasoning_updates = None;
        tools_async = None;
        reasoning_block_binding = None;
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

let shared_settings extra =
  Some
    (j
       (Printf.sprintf
          {|{"headers":{"x-test":"yes"},"body":{"extra":true}%s}|} extra))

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

let sent_headers request =
  match Provider_transport.auth_headers request with
  | Ok headers -> headers
  | Error _ -> request.headers

let header request name =
  Provider_transport.header_value name (sent_headers request)

let check_request name ~url ~auth_name ~auth_value ?(model_in_url = false)
    ?(body_in_input = false) model_id =
  let request = last () in
  check (name ^ " url " ^ request.url) (request.url = url);
  check (name ^ " auth") (header request auth_name = Some auth_value);
  check (name ^ " x-test") (header request "x-test" = Some "yes");
  let body = j request.body in
  let scope =
    if body_in_input then Option.value (Json.find "input" body) ~default:body
    else body
  in
  check (name ^ " body extra") (Json.find "extra" scope = Some (Json.Bool true));
  if not model_in_url then
    check (name ^ " body model")
      (Json.find "model" body = Some (Json.String model_id))

(* image entrypoints: every provider sends a configured request *)
let () =
  responder := (fun _ -> (400, "{}"));
  let cases =
    [
      ( "regolo-ai", "qwen-image", "@opencode/ai/providers/openai-compatible/images",
        {|,"apiKey":"regolo-key","baseURL":"https://api.regolo.test/v1"|},
        "https://api.regolo.test/v1/images/generations", "authorization",
        "Bearer regolo-key", false );
      ( "openai", "gpt-image-2", "@opencode/ai/providers/openai/images",
        {|,"apiKey":"openai-key","organization":"org-1"|},
        "https://api.openai.com/v1/images/generations", "authorization",
        "Bearer openai-key", false );
      ( "openrouter", "openai/gpt-image-2",
        "@opencode/ai/providers/openrouter/images", {|,"apiKey":"openrouter-key"|},
        "https://openrouter.ai/api/v1/images/generations", "authorization",
        "Bearer openrouter-key", false );
      ( "vercel-ai-gateway", "openai/gpt-image-2",
        "@opencode/ai/providers/vercel-ai-gateway/images",
        {|,"apiKey":"vercel-key"|},
        "https://ai-gateway.vercel.sh/v1/images/generations", "authorization",
        "Bearer vercel-key", false );
      ( "digitalocean", "openai-gpt-image-1",
        "@opencode/ai/providers/digitalocean/images", {|,"apiKey":"do-key"|},
        "https://inference.do-ai.run/v1/images/generations", "authorization",
        "Bearer do-key", false );
      ( "azure", "gpt-image-2", "@opencode/ai/providers/azure/images",
        {|,"apiKey":"azure-key","resourceName":"fixture"|},
        "https://fixture.openai.azure.com/openai/v1/images/generations?api-version=v1",
        "api-key", "azure-key", false );
      ( "meta", "muse-image-1.0", "@opencode/ai/providers/meta/images",
        {|,"apiKey":"meta-key"|}, "https://api.meta.ai/v1/images/generations",
        "authorization", "Bearer meta-key", false );
      ( "xai", "grok-imagine-image", "@opencode/ai/providers/xai/images",
        {|,"apiKey":"xai-key"|}, "https://api.x.ai/v1/images/generations",
        "authorization", "Bearer xai-key", false );
      ( "zai", "glm-image", "@opencode/ai/providers/zai/images",
        {|,"apiKey":"zai-key","baseURL":"https://open.bigmodel.test/api/paas/v4"|},
        "https://open.bigmodel.test/api/paas/v4/images/generations",
        "authorization", "Bearer zai-key", false );
      ( "minimax", "image-01", "@opencode/ai/providers/minimax/images",
        {|,"apiKey":"minimax-key","baseURL":"https://api.minimax.cn/v1"|},
        "https://api.minimax.cn/v1/image_generation", "authorization",
        "Bearer minimax-key", false );
      ( "alibaba", "qwen-image-2.0", "@opencode/ai/providers/alibaba/images",
        {|,"apiKey":"dashscope-key","baseURL":"https://dashscope-intl.aliyuncs.com/api/v1"|},
        "https://dashscope-intl.aliyuncs.com/api/v1/services/aigc/multimodal-generation/generation",
        "authorization", "Bearer dashscope-key", false );
      ( "google", "gemini-2.5-flash-image",
        "@opencode/ai/providers/google/images", {|,"apiKey":"google-key"|},
        "https://generativelanguage.googleapis.com/v1beta/models/gemini-2.5-flash-image:generateContent",
        "x-goog-api-key", "google-key", true );
      ( "google-vertex", "gemini-2.5-flash-image",
        "@opencode/ai/providers/google-vertex/images",
        {|,"apiKey":"vertex-key"|},
        "https://aiplatform.googleapis.com/v1/publishers/google/models/gemini-2.5-flash-image:generateContent",
        "x-goog-api-key", "vertex-key", true );
      ( "cloudflare-workers-ai", "@cf/leonardo/lucid-origin",
        "@opencode/ai/providers/cloudflare-workers-ai/images",
        {|,"apiKey":"cloudflare-key","accountId":"account-1"|},
        "https://api.cloudflare.com/client/v4/accounts/account-1/ai/run/@cf/leonardo/lucid-origin",
        "authorization", "Bearer cloudflare-key", true );
    ]
  in
  List.iter
    (fun (provider, id, package, extra, url, auth_name, auth_value, in_url) ->
      requests := [];
      let catalog =
        [
          snapshot provider
            [
              model ~package:(Some package)
                ~settings:(shared_settings extra) ~provider ~id
                ~type_:"image" ();
            ];
        ]
      in
      let ops = Generate_ops.generate_ops (env_of catalog) in
      ignore
        (ops.image (payload provider id {|,"prompt":"A red circle"|}));
      check (provider ^ " one call") (List.length !requests = 1);
      check_request provider ~url ~auth_name ~auth_value ~model_in_url:in_url
        id;
      if provider = "openai" then
        check "openai organization"
          (header (last ()) "openai-organization" = Some "org-1");
      if provider = "azure" then
        check "azure no authorization" (header (last ()) "authorization" = None))
    cases

(* video entrypoints + model options from settings *)
let () =
  responder := begin
    fun _ -> (200, {|{"id":"job-1","status":"pending","task_id":"job-1"}|}) end;
  let cases =
    [
      ( "openrouter", "x-ai/grok-imagine-video-1.5-lite",
        "@opencode/ai/providers/openrouter/videos", {|,"apiKey":"openrouter-key"|},
        "https://openrouter.ai/api/v1/videos" );
      ( "byteplus", "dreamina-seedance-2-0-260128",
        "@opencode/ai/providers/byteplus/videos", {|,"apiKey":"byteplus-key"|},
        "https://ark.ap-southeast.bytepluses.com/api/v3/contents/generations/tasks"
      );
      ( "volcengine", "doubao-seedance-2-0-260128",
        "@opencode/ai/providers/volcengine/videos", {|,"apiKey":"ark-key"|},
        "https://ark.cn-beijing.volces.com/api/v3/contents/generations/tasks"
      );
      ( "minimax", "MiniMax-H3-Lite", "@opencode/ai/providers/minimax/videos",
        {|,"apiKey":"minimax-key"|}, "https://api.minimax.io/v2/video_generation" );
      ( "minimax", "MiniMax-H3", "@opencode/ai/providers/minimax/videos",
        {|,"apiKey":"minimax-key","baseURL":"https://api.minimax.cn"|},
        "https://api.minimax.cn/v2/video_generation" );
      ( "google", "gemini-omni-1.2-flash",
        "@opencode/ai/providers/google/videos", {|,"apiKey":"google-key"|},
        "https://generativelanguage.googleapis.com/v1beta/interactions" );
      ( "xai", "grok-imagine-video-1.5", "@opencode/ai/providers/xai/videos",
        {|,"apiKey":"xai-key","future_option":true|},
        "https://api.x.ai/v1/videos/generations" );
    ]
  in
  List.iter
    (fun (provider, id, package, extra, url) ->
      requests := [];
      let catalog =
        [
          snapshot provider
            [
              model ~package:(Some package)
                ~settings:(shared_settings extra) ~provider ~id
                ~type_:"video" ();
            ];
        ]
      in
      let ops = Generate_ops.generate_ops (env_of catalog) in
      ignore
        (ops.video_create (payload provider id {|,"prompt":"A red circle"|}));
      check (provider ^ " video one call") (List.length !requests = 1);
      let auth_name, auth_value =
        if provider = "google" then ("x-goog-api-key", "google-key")
        else
          ( "authorization",
            "Bearer "
            ^
            match provider with
            | "openrouter" -> "openrouter-key"
            | "byteplus" -> "byteplus-key"
            | "volcengine" -> "ark-key"
            | "minimax" -> "minimax-key"
            | _ -> "xai-key" )
      in
      check_request (provider ^ " video") ~url ~auth_name ~auth_value id;
      if provider = "xai" then
        check "xai future_option from settings"
          (Json.find "future_option" (j (last ()).body)
          = Some (Json.Bool true)))
    cases

(* decision + embedding + transcription entrypoints *)
let () =
  responder := begin
    fun request ->
      if contains request.url "/systemone" || contains request.url "/decisions"
         || contains request.url "/ai/run"
      then
        ( 200,
          {|{"answers":[{"type":"predicate","name":"red","probability":0.9}],"result":{"answers":[{"type":"predicate","name":"red","probability":0.9}]}}|}
        )
      else if contains request.url "embed" || contains request.url ":predict"
      then (200, {|{"data":[{"embedding":[0.1,0.2]}],"embeddings":[{"values":[0.1,0.2]}],"predictions":[{"embeddings":{"values":[0.1,0.2]}}]}|})
      else (200, {|{"text":"hello"}|}) end;
  let decisions =
    [
      ( "typesafe-ai", "typesafe/jev",
        "@opencode/ai/providers/typesafe-ai/decisions",
        {|,"apiKey":"amd-key","baseURL":"https://developer.amd.test/radeon/api/v1"|},
        "https://developer.amd.test/radeon/api/v1/systemone", true, false );
      ( "opencode", "jev", "@opencode/ai/providers/opencode/decisions",
        {|,"apiKey":"zen-key","baseURL":"https://opencode.ai/inference/systemone/v1"|},
        "https://opencode.ai/inference/systemone/v1/systemone", true, false );
      ( "openrouter", "cloudflare/clef-omni",
        "@opencode/ai/providers/openrouter/decisions",
        {|,"apiKey":"openrouter-key"|}, "https://openrouter.ai/api/v1/systemone",
        false, false );
      ( "lmstudio", "clef-flash",
        "@opencode/ai/providers/openai-compatible/decisions",
        {|,"apiKey":"local-key","baseURL":"http://127.0.0.1:1234/v1"|},
        "http://127.0.0.1:1234/v1/systemone", false, false );
      ( "baseten", "decision-models/baseten-elephant-9b-latest",
        "@opencode/ai/providers/baseten/decisions", {|,"apiKey":"baseten-key"|},
        "https://inference.baseten.co/v1/systemone", false, false );
      ( "digitalocean", "typesafe-jev",
        "@opencode/ai/providers/digitalocean/decisions", {|,"apiKey":"do-key"|},
        "https://inference.do-ai.run/v1/systemone", true, false );
      ( "google", "gemini-decision-eap",
        "@opencode/ai/providers/google/decisions", {|,"apiKey":"google-key"|},
        "https://generativelanguage.googleapis.com/v1beta/decisions", false,
        false );
      ( "vercel-ai-gateway", "typesafe/jev",
        "@opencode/ai/providers/vercel-ai-gateway/decisions",
        {|,"apiKey":"vercel-key"|}, "https://ai-gateway.vercel.sh/v1/decisions",
        false, false );
      ( "cloudflare-workers-ai", "@cf/cloudflare/clef-omni",
        "@opencode/ai/providers/cloudflare-workers-ai/decisions",
        {|,"apiKey":"cloudflare-key","accountId":"account-1"|},
        "https://api.cloudflare.com/client/v4/accounts/account-1/ai/run", false,
        true );
      ( "cloudflare-ai-gateway", "@cf/cloudflare/clef-omni",
        "@opencode/ai/providers/cloudflare-ai-gateway/decisions",
        {|,"apiKey":"gateway-key","accountId":"account-1","gatewayId":"gateway-1"|},
        "https://api.cloudflare.com/client/v4/accounts/account-1/ai/run", false,
        true );
    ]
  in
  List.iter
    (fun (provider, id, package, extra, url, danger, body_in_input) ->
      requests := [];
      let catalog =
        [
          snapshot provider
            [
              model ~package:(Some package)
                ~settings:(shared_settings extra) ~provider ~id
                ~type_:"decision" ();
            ];
        ]
      in
      let ops = Generate_ops.generate_ops (env_of catalog) in
      ignore
        (ops.decisions
           (payload provider id
              {|,"input":[{"type":"text","text":"The sky is red."}],"questions":[{"name":"red","type":"predicate","instructions":"Is the sky red?"}]|}));
      check (provider ^ " decision one call") (List.length !requests = 1);
      let auth_name, auth_value =
        if provider = "google" then ("x-goog-api-key", "google-key")
        else
          ( "authorization",
            "Bearer "
            ^
            match provider with
            | "typesafe-ai" -> "amd-key"
            | "opencode" -> "zen-key"
            | "openrouter" -> "openrouter-key"
            | "lmstudio" -> "local-key"
            | "baseten" -> "baseten-key"
            | "digitalocean" -> "do-key"
            | "vercel-ai-gateway" -> "vercel-key"
            | "cloudflare-workers-ai" -> "cloudflare-key"
            | _ -> "gateway-key" )
      in
      check_request (provider ^ " decision") ~url ~auth_name ~auth_value
        ~body_in_input id;
      if danger then
        check (provider ^ " danger header")
          (header (last ()) "typesafe-danger-zone-images" = Some "true");
      if provider = "cloudflare-ai-gateway" then
        check "gateway id header"
          (header (last ()) "cf-aig-gateway-id" = Some "gateway-1"))
    decisions;
  let embeddings =
    [
      ( "openai", "text-embedding-3-small",
        "@opencode/ai/providers/openai/embeddings",
        {|,"apiKey":"openai-key","organization":"org-1"|},
        "https://api.openai.com/v1/embeddings", "authorization",
        "Bearer openai-key", false );
      ( "nvidia", "nvidia/nemotron-3.5-embed-1b",
        "@opencode/ai/providers/openai-compatible/embeddings",
        {|,"apiKey":"nvidia-key","baseURL":"https://integrate.api.nvidia.test/v1"|},
        "https://integrate.api.nvidia.test/v1/embeddings", "authorization",
        "Bearer nvidia-key", false );
      ( "openrouter", "openai/text-embedding-3-small",
        "@opencode/ai/providers/openrouter/embeddings",
        {|,"apiKey":"openrouter-key"|}, "https://openrouter.ai/api/v1/embeddings",
        "authorization", "Bearer openrouter-key", false );
      ( "vercel-ai-gateway", "openai/text-embedding-3-small",
        "@opencode/ai/providers/vercel-ai-gateway/embeddings",
        {|,"apiKey":"vercel-key"|}, "https://ai-gateway.vercel.sh/v1/embeddings",
        "authorization", "Bearer vercel-key", false );
      ( "deepinfra", "BAAI/bge-m3",
        "@opencode/ai/providers/deepinfra/embeddings",
        {|,"apiKey":"deepinfra-key"|},
        "https://api.deepinfra.com/v1/openai/embeddings", "authorization",
        "Bearer deepinfra-key", false );
      ( "fireworks", "nomic-ai/nomic-embed-text-v1.5",
        "@opencode/ai/providers/fireworks/embeddings",
        {|,"apiKey":"fireworks-key"|},
        "https://api.fireworks.ai/inference/v1/embeddings", "authorization",
        "Bearer fireworks-key", false );
      ( "cohere", "embed-v4.0", "@opencode/ai/providers/cohere/embeddings",
        {|,"apiKey":"cohere-key"|},
        "https://api.cohere.ai/compatibility/v1/embeddings", "authorization",
        "Bearer cohere-key", false );
      ( "digitalocean", "bge-m3",
        "@opencode/ai/providers/digitalocean/embeddings", {|,"apiKey":"do-key"|},
        "https://inference.do-ai.run/v1/embeddings", "authorization",
        "Bearer do-key", false );
      ( "alibaba", "text-embedding-v4",
        "@opencode/ai/providers/alibaba/embeddings",
        {|,"apiKey":"dashscope-key","region":"ap-southeast-1"|},
        "https://dashscope-intl.aliyuncs.com/compatible-mode/v1/embeddings",
        "authorization", "Bearer dashscope-key", false );
      ( "azure", "text-embedding-3-small",
        "@opencode/ai/providers/azure/embeddings",
        {|,"apiKey":"azure-key","resourceName":"fixture"|},
        "https://fixture.openai.azure.com/openai/v1/embeddings?api-version=v1",
        "api-key", "azure-key", false );
      ( "google", "gemini-embedding-001",
        "@opencode/ai/providers/google/embeddings", {|,"apiKey":"google-key"|},
        "https://generativelanguage.googleapis.com/v1beta/models/gemini-embedding-001:batchEmbedContents",
        "x-goog-api-key", "google-key", true );
      ( "google-vertex", "text-embedding-005",
        "@opencode/ai/providers/google-vertex/embeddings",
        {|,"apiKey":"vertex-key"|},
        "https://aiplatform.googleapis.com/v1/publishers/google/models/text-embedding-005:predict",
        "x-goog-api-key", "vertex-key", true );
    ]
  in
  List.iter
    (fun (provider, id, package, extra, url, auth_name, auth_value, in_url) ->
      requests := [];
      let catalog =
        [
          snapshot provider
            [
              model ~package:(Some package)
                ~settings:(shared_settings extra) ~provider ~id
                ~type_:"embedding" ();
            ];
        ]
      in
      let env = env_of catalog in
      ignore
        (Generate_ops.generate_embedding env
           (payload provider id {|,"values":["The sky is red."]|}));
      check (provider ^ " embedding one call") (List.length !requests = 1);
      check_request (provider ^ " embedding") ~url ~auth_name ~auth_value
        ~model_in_url:in_url id)
    embeddings;
  (* transcription entrypoint: openai-compatible uploads to host *)
  requests := [];
  let catalog =
    [
      snapshot "groq"
        [
          model
            ~package:
              (Some "@opencode/ai/providers/openai-compatible/transcriptions")
            ~settings:
              (shared_settings
                 {|,"apiKey":"groq-key","baseURL":"https://api.groq.test/openai/v1"|})
            ~provider:"groq" ~id:"whisper-large-v3" ~type_:"transcription" ();
        ];
    ]
  in
  let ops = Generate_ops.generate_ops (env_of catalog) in
  ignore
    (ops.transcription
       (payload "groq" "whisper-large-v3"
          {|,"audio":{"data":"AQID","mime":"audio/wav"},"language":"en"|}));
  check "transcription one call" (List.length !requests = 1);
  check "transcription url"
    ((last ()).url = "https://api.groq.test/openai/v1/audio/transcriptions");
  check "transcription auth"
    (header (last ()) "authorization" = Some "Bearer groq-key");
  check "transcription x-test" (header (last ()) "x-test" = Some "yes");
  check "transcription model field"
    (contains (last ()).body "name=\"model\"\r\n\r\nwhisper-large-v3");
  check "transcription language field"
    (contains (last ()).body "name=\"language\"\r\n\r\nen")

(* openai-compatible without baseURL fails before sending, every kind *)
let () =
  responder := (fun _ -> (200, "{}"));
  let kinds =
    [
      ("image", "@opencode/ai/providers/openai-compatible/images", "gpt-image-2",
       {|,"prompt":"A red circle"|});
      ( "embedding", "@opencode/ai/providers/openai-compatible/embeddings",
        "text-embedding-3-small", {|,"values":["hi"]|} );
      ( "transcription",
        "@opencode/ai/providers/openai-compatible/transcriptions", "whisper-1",
        {|,"audio":{"data":"AQID","mime":"audio/wav"}|} );
      ( "decision", "@opencode/ai/providers/openai-compatible/decisions", "jev",
        {|,"input":[{"type":"text","text":"hi"}],"questions":[{"name":"red","type":"predicate","instructions":"red?"}]|}
      );
    ]
  in
  List.iter
    (fun (kind, package, id, extra) ->
      requests := [];
      let catalog =
        [
          snapshot "openai-compatible"
            [
              model ~package:(Some package)
                ~settings:(shared_settings {|,"apiKey":"compatible-key"|})
                ~provider:"openai-compatible" ~id ~type_:kind ();
            ];
        ]
      in
      let env = env_of catalog in
      let ops = Generate_ops.generate_ops env in
      let result =
        match kind with
        | "image" -> ops.image (payload "openai-compatible" id extra)
        | "embedding" ->
            Generate_ops.generate_embedding env
              (payload "openai-compatible" id extra)
        | "transcription" ->
            ops.transcription (payload "openai-compatible" id extra)
        | _ -> ops.decisions (payload "openai-compatible" id extra)
      in
      check (kind ^ " no request sent") (!requests = []);
      match result with
      | Error (Server_media.Invalid_request { message; _ }) ->
          check (kind ^ " baseURL message")
            (contains message "OpenAI-compatible providers require a baseURL")
      | _ -> check (kind ^ " invalid request expected") false)
    kinds

(* ---------- google-interactions-images + image-job ---------- *)

let png_b64 =
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg=="

let () =
  let request =
    Provider_media.image_request ~model:"paper-volcano-eap"
      ~prompt:"A transparent studio sticker of a red panda" ~aspect:"4:5"
      ~resolution:"2k"
      ~native:
        (j
           {|{"previous_interaction_id":"v1_prev","store":true,"response_format":{"mime_type":"image/png","background":"transparent","delivery":"inline"},"generation_config":{"thinking_level":"high","seed":7},"service_tier":"flex","tools":[{"type":"google_search"}],"future_top_level":{"enabled":true}}|})
      ()
  in
  (match Provider_media.interactions_images_body request with
   | Ok body ->
       check "interactions body"
         (Json.equal body
            (j
               {|{"model":"paper-volcano-eap","input":[{"type":"text","text":"A transparent studio sticker of a red panda"}],"background":true,"store":true,"previous_interaction_id":"v1_prev","response_format":{"type":"image","aspect_ratio":"4:5","image_size":"2K","mime_type":"image/png","background":"transparent","delivery":"inline"},"generation_config":{"thinking_level":"high","seed":7},"service_tier":"flex","tools":[{"type":"google_search"}],"future_top_level":{"enabled":true}}|}))
   | Error _ -> check "interactions body ok" false);
  let minimal =
    Provider_media.image_request ~model:"paper-volcano-eap" ~prompt:"A dot" ()
  in
  (match Provider_media.interactions_images_body minimal with
   | Ok body ->
       check "interactions minimal"
         (Json.equal body
            (j
               {|{"model":"paper-volcano-eap","input":[{"type":"text","text":"A dot"}],"background":true,"store":true,"response_format":{"type":"image"}}|}))
   | Error _ -> check "interactions minimal ok" false);
  let half =
    Provider_media.image_request ~model:"paper-volcano-eap" ~prompt:"A dot"
      ~resolution:"0.5K" ()
  in
  (match Provider_media.interactions_images_body half with
   | Ok body ->
       check "interactions 0.5K"
         (Json.find "response_format" body
         = Some (j {|{"type":"image","image_size":"512"}|}))
   | Error _ -> check "interactions half ok" false);
  (* array response_format merge, explicit wins *)
  let array_format =
    Provider_media.image_request ~model:"paper-volcano-eap"
      ~prompt:"An illustrated story" ~aspect:"16:9" ~resolution:"2K"
      ~native:
        (j
           {|{"response_format":[{"type":"text"},{"type":"image","mime_type":"image/jpeg","image_size":"4K"}]}|})
      ()
  in
  (match Provider_media.interactions_images_body array_format with
   | Ok body ->
       check "interactions array format"
         (match Json.find "response_format" body with
          | Some format ->
              Json.equal format
                (j
                   {|[{"type":"text"},{"type":"image","aspect_ratio":"16:9","image_size":"4K","mime_type":"image/jpeg"}]|})
          | None -> false)
   | Error _ -> check "interactions array ok" false);
  (* mask tagging *)
  let masked =
    Provider_media.image_request ~model:"paper-volcano-eap"
      ~prompt:"Replace the masked mug"
      ~images:
        [
          "data:image/png;base64," ^ png_b64;
          "https://generativelanguage.googleapis.com/v1beta/files/style";
        ]
      ~native:(j (Printf.sprintf {|{"mask":"data:image/png;base64,%s"}|} png_b64))
      ()
  in
  (match Provider_media.interactions_images_body masked with
   | Ok body ->
       check "mask consumed" (Json.find "mask" body = None);
       (match Json.find "input" body with
        | Some (Json.Array [ base; _style; mask; _text ]) ->
            check "base tagged"
              (contains (Json.to_string base) "base_image");
            check "mask tagged" (contains (Json.to_string mask) "\"mask\"")
        | _ -> check "mask input shape" false)
   | Error _ -> check "mask body ok" false);
  (* n>1 unsupported, orphan mask invalid, before sending *)
  (match
     Provider_media.interactions_images_body
       (Provider_media.image_request ~model:"m" ~prompt:"x" ~n:2 ())
   with
   | Error error -> check "n>1 operation" (error.operation = "media.n")
   | Ok _ -> check "n>1 rejected" false);
  (match
     Provider_media.interactions_images_body
       (Provider_media.image_request ~model:"m" ~prompt:"x"
          ~native:(j {|{"mask":"data:image/png;base64,AQID"}|})
          ())
   with
   | Error error ->
       check "orphan mask message"
         (contains error.message "mask requires at least one input image")
   | Ok _ -> check "orphan mask rejected" false);
  (* status table *)
  List.iter
    (fun (raw, expected) ->
      check ("status " ^ raw)
        (Provider_media.interactions_status
           (j (Printf.sprintf {|{"id":"v1_img_1","status":"%s"}|} raw))
        = expected))
    [
      ("in_progress", "running");
      ("completed", "completed");
      ("incomplete", "completed");
      ("failed", "failed");
      ("cancelled", "cancelled");
      ("requires_action", "completed");
      ("queued", "running");
      ("idle", "completed");
      ("budget_exceeded", "completed");
      ("provisioning", "running");
    ];
  (* result decode: z-order, thoughts skipped, usage/native *)
  let completed =
    j
      (Printf.sprintf
         {|{"id":"v1_img_1","status":"completed","model":"paper-volcano-eap","usage":{"total_input_tokens":14,"total_cached_tokens":2,"total_output_tokens":1120,"total_thought_tokens":154,"total_tokens":1288,"input_tokens_by_modality":[{"modality":"text","tokens":14}],"output_tokens_by_modality":[{"modality":"image","tokens":1120}]},"steps":[{"type":"user_input","content":[{"type":"text","text":"A red circle"}]},{"type":"thought","content":[{"type":"image","mime_type":"image/png","data":"%s"}]},{"type":"model_output","content":[{"type":"text","text":"Here are the two layers."},{"type":"image","mime_type":"image/png","data":"%s"},{"type":"image","mime_type":"image/png","data":"%s"}]}]}|}
         png_b64 png_b64 png_b64)
  in
  let route =
    List.find
      (fun (route : Provider_media.route) ->
        route.id = "interactions-images" && route.provider = "google")
      Provider_media.routes
  in
  (match
     Provider_media.decode_interactions_images ~metadata_key:"google" route
       completed
   with
   | Ok result ->
       check "result two images" (List.length result.images = 2);
       check "result text" (result.text = Some "Here are the two layers.");
       (match result.usage with
        | Some usage ->
            check "usage input"
              (Json.find "inputTokens" usage = Some (Json.Number "14"));
            check "usage non-cached"
              (Json.find "nonCachedInputTokens" usage = Some (Json.Number "12"));
            check "usage output inclusive"
              (Json.find "outputTokens" usage = Some (Json.Number "1274"));
            check "usage reasoning"
              (Json.find "reasoningTokens" usage = Some (Json.Number "154"))
        | None -> check "usage present" false);
       check "native interaction"
         (contains (Json.to_string result.native) "v1_img_1")
   | Error _ -> check "result decode ok" false);
  (* withheld / no image *)
  (match
     Provider_media.decode_interactions_images ~metadata_key:"google" route
       (j
          {|{"id":"v1_img_1","status":"completed","steps":[],"errors":[{"code":"PROHIBITED_CONTENT","message":"No."}]}|})
   with
   | Error error ->
       check "withheld operation" (error.operation = "media.content_policy");
       check "withheld message"
         (error.message = "Google Interactions Images withheld its images: No.")
   | Ok _ -> check "withheld rejected" false);
  (* image-job: inline unsupported, queued ok, cancel path *)
  let inline =
    List.find
      (fun (route : Provider_media.route) -> route.id = "google-images")
      Provider_media.routes
  in
  List.iter
    (fun operation ->
      match Ai_media_jobs.image_job_check inline operation with
      | Error error ->
          check ("inline " ^ operation ^ " tag") (error.tag = "Unsupported");
          check ("inline " ^ operation ^ " operation")
            (error.operation = Some ("image." ^ operation))
      | Ok () -> check ("inline " ^ operation ^ " rejected") false)
    [ "start"; "status"; "result"; "cancel" ];
  check "queued job ok"
    (Ai_media_jobs.image_job_check route "start" = Ok ());
  check "cancel path"
    (Ai_media_jobs.interactions_cancel_path "v1_img_1"
    = "/interactions/v1_img_1/cancel");
  check "job id encoded"
    (Ai_media_jobs.interactions_job_path "job/1" = "/interactions/job%2F1")

(* interactions generate polls to completion through Generate_ops *)
let () =
  let calls = ref 0 in
  responder := begin
    fun request ->
      incr calls;
      if request.method_ = "POST" then
        (200, {|{"id":"v1_img_1","status":"in_progress","object":"interaction","model":"paper-volcano-eap"}|})
      else if !calls < 3 then
        (200, {|{"id":"v1_img_1","status":"in_progress"}|})
      else
        ( 200,
          Printf.sprintf
            {|{"id":"v1_img_1","status":"completed","model":"paper-volcano-eap","steps":[{"type":"model_output","content":[{"type":"image","mime_type":"image/png","data":"%s"}]}]}|}
            png_b64 ) end;
  requests := [];
  let catalog =
    [
      snapshot "google"
        [
          model
            ~package:(Some "@opencode/ai/providers/google/interactions-images")
            ~settings:(Some (j {|{"apiKey":"test","baseURL":"https://google.test/v1beta"}|}))
            ~provider:"google" ~id:"paper-volcano-eap" ~type_:"image" ();
        ];
    ]
  in
  let ops = Generate_ops.generate_ops (env_of catalog) in
  (match
     ops.image
       (payload "google" "paper-volcano-eap"
          {|,"prompt":"Layers","pollIntervalMs":0|})
   with
   | Ok json -> check "polled image" (contains (Json.to_string json) png_b64)
   | Error _ -> check "polled image ok" false);
  check "poll calls"
    (List.map (fun (r : Provider_transport.request) -> r.method_ ^ " " ^ r.url)
       (List.rev !requests)
    = [
        "POST https://google.test/v1beta/interactions";
        "GET https://google.test/v1beta/interactions/v1_img_1";
        "GET https://google.test/v1beta/interactions/v1_img_1";
      ]);
  check "interactions auth"
    (header (List.hd (List.rev !requests)) "x-goog-api-key" = Some "test");
  (* Vertex project base + bearer, express base *)
  responder := begin
    fun _ ->
      ( 200,
        Printf.sprintf
          {|{"id":"v1_img_1","status":"completed","model":"gemini-nano-banana-3","steps":[{"type":"model_output","content":[{"type":"image","mime_type":"image/png","data":"%s"}]}]}|}
          png_b64 ) end;
  requests := [];
  let catalog =
    [
      snapshot "google-vertex"
        [
          model
            ~package:
              (Some "@opencode/ai/providers/google-vertex/interactions-images")
            ~settings:
              (Some
                 (j
                    {|{"accessToken":"vertex-token","project":"vertex-project","location":"global"}|}))
            ~provider:"google-vertex" ~id:"gemini-nano-banana-3"
            ~type_:"image" ();
        ];
    ]
  in
  let ops = Generate_ops.generate_ops (env_of catalog) in
  ignore
    (ops.image
       (payload "google-vertex" "gemini-nano-banana-3"
          {|,"prompt":"Upscale","pollIntervalMs":0|}));
  check "vertex interactions url"
    ((last ()).url
    = "https://aiplatform.googleapis.com/v1beta1/projects/vertex-project/locations/global/interactions");
  check "vertex bearer"
    (header (last ()) "authorization" = Some "Bearer vertex-token")

(* ---------- keyless-auth ---------- *)

let () =
  responder := begin
    fun _ -> (200, {|{"data":[{"b64_json":"AQID"}],"output_format":"png"}|}) end;
  (* apiKey:false image sends no authorization *)
  requests := [];
  let catalog =
    [
      snapshot "openai-compatible"
        [
          model
            ~package:(Some "@opencode/ai/providers/openai-compatible/images")
            ~settings:
              (Some
                 (j
                    {|{"apiKey":false,"baseURL":"https://local.test/v1","headers":{"x-gateway-token":"t"}}|}))
            ~provider:"openai-compatible" ~id:"gpt-image-2" ~type_:"image" ();
        ];
    ]
  in
  let ops = Generate_ops.generate_ops (env_of catalog) in
  (match
     ops.image
       (payload "openai-compatible" "gpt-image-2" {|,"prompt":"a lighthouse"|})
   with
   | Ok _ -> ()
   | Error _ -> check "keyless image ok" false);
  check "keyless no authorization" (header (last ()) "authorization" = None);
  check "keyless custom header"
    (header (last ()) "x-gateway-token" = Some "t");
  (* caller authorization survives apiKey:false (Azure/Vertex shape) *)
  requests := [];
  let catalog =
    [
      snapshot "azure"
        [
          model ~package:(Some "@opencode/ai/providers/azure/images")
            ~settings:
              (Some
                 (j
                    {|{"apiKey":false,"resourceName":"fixture","headers":{"authorization":"Bearer company-token"}}|}))
            ~provider:"azure" ~id:"gpt-image-2" ~type_:"image" ();
        ];
    ]
  in
  let ops = Generate_ops.generate_ops (env_of catalog) in
  ignore (ops.image (payload "azure" "gpt-image-2" {|,"prompt":"x"|}));
  check "azure keyless keeps authorization"
    (header (last ()) "authorization" = Some "Bearer company-token");
  check "azure keyless no api-key" (header (last ()) "api-key" = None);
  (* Azure api key replaces caller authorization *)
  requests := [];
  let catalog =
    [
      snapshot "azure"
        [
          model ~package:(Some "@opencode/ai/providers/azure/images")
            ~settings:
              (Some
                 (j
                    {|{"apiKey":"azure-key","resourceName":"fixture","headers":{"authorization":"Bearer company-token"}}|}))
            ~provider:"azure" ~id:"gpt-image-2" ~type_:"image" ();
        ];
    ]
  in
  let ops = Generate_ops.generate_ops (env_of catalog) in
  ignore (ops.image (payload "azure" "gpt-image-2" {|,"prompt":"x"|}));
  check "azure key replaces authorization"
    (header (last ()) "authorization" = None);
  check "azure api-key" (header (last ()) "api-key" = Some "azure-key");
  (* missing key without apiKey:false still fails *)
  requests := [];
  let catalog =
    [
      snapshot "openai-compatible"
        [
          model
            ~package:(Some "@opencode/ai/providers/openai-compatible/images")
            ~settings:(Some (j {|{"baseURL":"https://local.test/v1"}|}))
            ~provider:"openai-compatible" ~id:"gpt-image-2" ~type_:"image" ();
        ];
    ]
  in
  let ops = Generate_ops.generate_ops (env_of catalog) in
  (match
     ops.image (payload "openai-compatible" "gpt-image-2" {|,"prompt":"x"|})
   with
   | Error _ -> check "missing key no request" (!requests = [])
   | Ok _ -> check "missing key fails" false)

(* ---------- provider-package ---------- *)

let () =
  let spec name =
    match Provider_packages.get name with
    | Some spec -> spec
    | None -> failwith ("missing package " ^ name)
  in
  check "openrouter images api"
    ((spec "@opencode/ai/providers/openrouter/images").api = "openai-images");
  check "digitalocean decisions api"
    ((spec "@opencode/ai/providers/digitalocean/decisions").api = "system-one");
  check "byteplus videos api"
    ((spec "@opencode/ai/providers/byteplus/videos").api = "seedance-video");
  check "google interactions-images api"
    ((spec "@opencode/ai/providers/google/interactions-images").api
    = "interactions-images");
  check "vertex interactions-images provider"
    ((spec "@opencode/ai/providers/google-vertex/interactions-images").provider
    = "google-vertex");
  check "cloudflare gateway decisions api"
    ((spec "@opencode/ai/providers/cloudflare-ai-gateway/decisions").api
    = "cloudflare-run-decisions");
  check "alias resolves"
    ((spec "@opencode/ai/providers/openai-compatible-responses").api
    = "responses");
  print_endline "test_ut_ai22 ok"
