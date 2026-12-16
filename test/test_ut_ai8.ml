(* Ported from opencode packages/ai/test/provider-error.test.ts
   (read as text only): all 58 cases. classifyProviderFailure /
   isContextOverflowMessage / providerErrorMessage run on
   Provider_error; AIError reason retryability, status/code/
   retryAfterMs accessors and withContext on the same module. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let j s = Json.parse_exn s
let classify = Provider_error.classify_provider_failure
let tag reason = reason.Provider_error.tag

let expect_tag name expected reason =
  check (name ^ ": expected " ^ expected ^ " got " ^ tag reason) (tag reason = expected)

let () =
  (* classifies provider token limit messages as context overflow *)
  let messages =
    [
      "tokens in request more than max tokens allowed";
      "Requested token count exceeds the model's maximum context length of 131072 tokens.";
      "Requested input length 600010 exceeds maximum input length 131071";
      "Input length (265330) exceeds model's maximum context length (262144).";
      "Input length 131393 exceeds the maximum allowed input length of 131040 tokens.";
      "The input (516368 tokens) is longer than the model's context length (262144 tokens).";
      "The input is longer than the model's context length trace_id: 39d8c3a5c6c91dbc8dd9055f0b37e084";
      "Prompt has 5,958,968 tokens, but the configured context size is 256,000 tokens";
      "Range of input length should be [1, 129024]";
      "Too many tokens";
      "Input validation error: `inputs` tokens + `max_new_tokens` must be <= 131073. Given: 600035 `inputs` tokens and 16 `max_new_tokens`";
      "Token limit exceeded";
      "Prompt exceeds max length";
      "The input is too long for the selected model.";
      "This text request is too large for the model's configured input limit.";
      "[400003] Input tokens exceed the model context limit.";
      "The number of input tokens exceeds the model's context limit.";
      "litellm.ContextWindowExceededError: litellm.BadRequestError: litellm._pre_call_checks: Context Window exceeded for given call. No models have context window large enough for this call.";
    ]
  in
  check "token limit messages" (List.for_all Provider_error.is_context_overflow_message messages);

  (* Tencent 400003 through OpenCode Go *)
  let go_message = "Upstream request failed: [400003] Input tokens exceed the model context limit." in
  expect_tag "tencent go" "ContextOverflow"
    (classify ~message:go_message ~status:400
       ~raw_body:
         {|{"error":{"type":"server_error","message":"Upstream request failed: [400003] Input tokens exceed the model context limit."}}|}
       ());

  (* Anthropic request_too_large *)
  expect_tag "anthropic request_too_large" "PayloadTooLarge"
    (classify
       ~message:{|{"error":{"type":"request_too_large","message":"Request exceeds the maximum size"}}|}
       ~status:400 ());
  check "413 no body overflow" (Provider_error.is_context_overflow_message "413 status code (no body)");

  (* generic request size *)
  List.iter
    (expect_tag "generic size" "PayloadTooLarge")
    [
      classify ~message:"request too large" ~status:413 ();
      classify ~message:"upstream request entity too large" ~status:502 ();
    ];

  (* HTTP 400 byte limits and oversized 413 TPM *)
  List.iter
    (expect_tag "byte limits" "PayloadTooLarge")
    [
      classify
        ~message:"Upstream request failed: [invalid_request_error] decoded body exceeds 50331648 bytes"
        ~status:400 ();
      classify ~message:"The message size (30037042 bytes) exceeds 30.000MB limit." ~status:400 ();
      classify ~message:"request body too large, must be less than 20MB" ~status:400 ();
      classify ~message:"Request size exceeds the limit of 20MB" ~status:400 ();
      classify
        ~message:
          "Request bodies must be at most 64 MiB. Please reduce the length of the messages or attachments."
        ~raw_body:
          {|{"error":{"type":"invalid_request_error","code":"context_length_exceeded","message":"Request bodies must be at most 64 MiB. Please reduce the length of the messages or attachments."}}|}
        ~status:413 ();
      classify ~message:"Request exceeds the maximum size" ~status:400 ();
      classify
        ~message:
          "Request too large for model `qwen/qwen3.8-27b` on input tokens per minute (ITPM): Limit 7000, Requested 7362, please reduce your message size and try again."
        ~status:413 ();
    ];

  (* Copilot 408 user_request_timeout *)
  let copilot = "Timed out reading request body. Try again, or use a smaller request size." in
  List.iter
    (expect_tag "copilot 408" "PayloadTooLarge")
    [
      classify ~message:copilot
        ~raw_body:{|{"error":{"message":"Timed out reading request body. Try again, or use a smaller request size.","code":"user_request_timeout"}}|}
        ~status:408 ();
      classify ~message:"Request Timeout"
        ~raw_body:{|{"error":{"message":"Request Timeout","code":"user_request_timeout"}}|} ~status:408 ();
      classify ~message:copilot ~status:408 ();
    ];
  expect_tag "plain 408" "Provider" (classify ~message:"Request Timeout" ~status:408 ());

  (* media count limits *)
  let media_failures =
    [
      "Invalid data for image - reason too many images in request (max 32)";
      "Too many images in request: 35 > 30";
      "Upstream request failed: [invalid_request_error] request contains 52 images, exceeding the maximum of 50 allowed per request";
      "Total number of images exceeds the maximum allowed of 20.";
      "At most 8 image(s) may be provided in one prompt.";
      "Upstream request failed: [invalid_parameter] Image count exceeds limit: 101 (max: 100)";
      "Exceeded maximum number of images (50) allowed in the request.";
      "Upstream request failed: [invalid_request_error] .messages[24]: Too many images: max 600 images per request, got 601";
      "The request failed because the number of the input image (54) exceeds the limit (50).";
      "Upstream request failed: [bad_request] This turn adds 111 images; this model takes at most 4 new images per turn.";
      "Upstream request failed: [invalid_request_error] Too many PDFs in request: 6 > 3";
      "Upstream request failed: [too_many_videos] A request may include one video, earlier messages included.";
      "Too much media: 0 document pages + 102 images > 100";
      "too many images and documents: 104 + 1 > 100";
      "too much media";
    ]
  in
  List.iter
    (fun message -> expect_tag ("media: " ^ message) "MediaLimit" (classify ~message ~status:400 ()))
    media_failures;
  let non_media =
    [
      "PDF has 501 pages, which exceeds the 100-page limit.";
      "Image total pixels exceeds maximum allowed size (5242880px), actual: 5529600px";
      "The image you provided requires 47628 patches after processing, exceeding the limit of 30000.";
      "messages.12.content.1.image.source.base64: image exceeds 10 MB maximum";
      "Image exceeds the maximum image size of 5MB";
      "image exceeds the maximum allowed image dimensions of 8000x8000 pixels";
      "The number of image tokens (9000) exceeds the maximum allowed";
      "too many PDF pages: max 100";
      "You've reached your image generation limit.";
      "You have reached your daily limit of 10 images.";
      "Model supports at most 8192 output tokens";
    ]
  in
  List.iter
    (fun message ->
      check ("non-media: " ^ message) (tag (classify ~message ~status:400 ()) <> "MediaLimit"))
    non_media;

  (* rate limits are not context overflow *)
  check "rate limit not overflow"
    (not
       (List.exists Provider_error.is_context_overflow_message
          [
            "Throttling error: Too many tokens, please wait before trying again.";
            "Rate limit exceeded, please retry after 30 seconds.";
            "Too many requests. Please slow down.";
          ]));

  (* V1 plain-text / JSON rate limit fallbacks *)
  List.iter
    (fun message -> expect_tag ("v1 text rate: " ^ message) "RateLimit" (classify ~message ()))
    [
      "Request rate increased too quickly";
      "Rate limit exceeded, please try again later";
      "Too many requests, please slow down";
    ];
  List.iter
    (fun message -> expect_tag ("v1 json rate: " ^ message) "RateLimit" (classify ~message ()))
    [
      {|{"type":"error","error":{"type":"too_many_requests"}}|};
      {|{"type":"error","error":{"code":"rate_limit_exceeded"}}|};
      {|{"code":"bad_request","error":{"code":"rate_limit_exceeded"}}|};
      {|{"type":"error","error":{"code":"unknown","type":"too_many_requests"}}|};
    ];

  (* V1 overloaded provider codes *)
  List.iter
    (fun message -> expect_tag ("v1 overloaded: " ^ message) "Provider" (classify ~message ()))
    [ {|{"code":"resource_exhausted"}|}; {|{"code":"service_unavailable"}|}; {|{"code":"slow_down"}|} ];

  (* retryable server messages *)
  let server_messages =
    [
      "The model is currently at capacity due to high demand. Please try again in a few minutes, or use a higher service tier for priority processing.";
      "Try again";
      "Please retry your request shortly.";
      "You can retry the request.";
      "Try your request again.";
      "The service is temporarily at capacity.";
      "The model is overloaded.";
      "Service unavailable";
      "Internal server error";
      "The server is busy.";
      "Provider returned error";
      "Provider returned an error";
      "ResourceExhausted";
      "Upstream connection failed";
      "Exceeded request buffer limit while retrying upstream";
    ]
  in
  List.iter
    (fun message -> expect_tag ("server text: " ^ message) "Provider" (classify ~message ()))
    server_messages;
  expect_tag "server text in rawBody" "Provider"
    (classify ~message:"Provider request failed" ~raw_body:"Please try again later." ());

  (* specific failures over retryable server text *)
  let prioritized =
    [
      classify ~message:"Invalid credentials, try again" ~status:401 ();
      classify ~message:"Quota exceeded, try again" ~status:429 ();
      classify ~message:"Rate limit exceeded, try again" ();
      classify ~message:"Upstream request failed: validation failed" ~status:400 ();
      classify ~message:"Try again" ~status:200 ();
    ]
  in
  check "prioritized"
    (List.map tag prioritized
     = [ "Authentication"; "QuotaExceeded"; "RateLimit"; "InvalidRequest"; "Provider" ]);

  (* Azure content filter structured codes *)
  let filtered = "The response was filtered" in
  expect_tag "azure" "ContentFilter"
    (classify ~message:filtered ~status:400
       ~raw_body:
         {|{"error":{"message":"The response was filtered","type":null,"param":"prompt","code":"content_filter","status":400,"innererror":{"code":"ResponsibleAIPolicyViolation","content_filter_result":{}}}}|}
       ());
  expect_tag "azure inner only" "ContentFilter"
    (classify ~message:filtered ~status:400
       ~raw_body:
         {|{"error":{"message":"The response was filtered","code":null,"innererror":{"code":"ResponsibleAIPolicyViolation"}}}|}
       ());

  (* policy rejections reusing generic codes *)
  expect_tag "openai usage policy" "ContentFilter"
    (classify
       ~message:
         "Invalid prompt: your prompt was flagged as potentially violating our usage policy. Please try again with a different prompt."
       ~status:400
       ~raw_body:
         {|{"error":{"message":"Invalid prompt: your prompt was flagged as potentially violating our usage policy. Please try again with a different prompt.","type":"invalid_request_error","param":null,"code":"invalid_prompt"}}|}
       ());
  expect_tag "anthropic blocked output" "ContentFilter"
    (classify ~message:"Output blocked by content filtering policy" ~status:400
       ~raw_body:{|{"type":"error","error":{"type":"invalid_request_error","message":"Output blocked by content filtering policy"}}|}
       ());

  (* OpenRouter typed policy errors *)
  List.iter
    (expect_tag "openrouter" "ContentFilter")
    [
      classify ~message:"Your input was flagged" ~status:403
        ~raw_body:
          {|{"id":"gen-abc123","object":"chat.completion.chunk","error":{"code":403,"message":"Your input was flagged","metadata":{"error_type":"content_policy_violation","reasons":["violence"],"flagged_input":"..."}},"choices":[{"index":0,"delta":{"content":""},"finish_reason":"error"}]}|}
        ();
      classify ~message:"Your input was flagged"
        ~raw_body:
          {|{"type":"response.failed","response":{"id":"resp_abc123","status":"failed","error":{"code":"image_content_policy_violation","message":"Your input was flagged"},"error_type":"content_policy_violation"}}|}
        ();
      classify ~message:"Claude refused to respond"
        ~raw_body:{|{"type":"error","error":{"type":"invalid_request_error","message":"Claude refused to respond","error_type":"refusal"}}|}
        ();
    ];

  (* OpenAI cyber policy *)
  let cyber =
    "This content was flagged for possible cybersecurity risk. If this seems wrong, try rephrasing your request."
  in
  List.iter
    (expect_tag "cyber" "ContentFilter")
    [
      classify ~message:cyber ~status:400
        ~raw_body:
          (Printf.sprintf
             {|{"error":{"message":%S,"type":"invalid_request_error","param":null,"code":"cyber_policy"}}|}
             cyber)
        ();
      classify ~message:("cyber_policy: " ^ cyber)
        ~raw_body:
          (Printf.sprintf {|{"type":"error","sequence_number":1,"code":"cyber_policy","message":%S,"param":null}|}
             cyber)
        ();
    ];

  (* Alibaba / xAI / MiniMax moderation *)
  List.iter
    (expect_tag "moderation" "ContentFilter")
    [
      classify
        ~message:"Green net check failed for text (input): Input data may contain inappropriate content."
        ~status:400
        ~raw_body:
          {|{"request_id":"1537ecc9-6873-93f7-9865-6fe4eb1d7851","code":"DataInspectionFailed","message":"Green net check failed for text (input): Input data may contain inappropriate content."}|}
        ();
      classify ~message:"Generated video rejected by content moderation." ~status:400
        ~raw_body:{|{"code":"imagine:content-moderated","error":"Generated video rejected by content moderation.","usage":{"cost_in_usd_ticks":400000000}}|}
        ();
      classify ~message:"video description contains sensitive content (1026)" ~status:422
        ~raw_body:
          {|{"type":"error","error":{"type":"unprocessable_entity_error","message":"video description contains sensitive content (1026)","http_code":"422"}}|}
        ();
    ];

  (* NewAPI word filter as HTTP 500 *)
  let newapi_message =
    "Internal server error. Please try again later. (request id: 2026120116251656541766aDkhDqmh)"
  in
  let newapi =
    classify ~message:newapi_message ~status:500
      ~raw_body:
        (Printf.sprintf
           {|{"error":{"message":%S,"type":"api_error","param":"","code":"sensitive_words_detected"},"id":33712,"org_id":"","role":1}|}
           newapi_message)
      ()
  in
  expect_tag "newapi" "ContentFilter" newapi;
  check "newapi not retryable" (not (Provider_error.is_retryable newapi));

  (* OpenAI image moderation, direct and via Vercel gateway *)
  let moderation =
    "Your request was rejected by the safety system. If you believe this is an error, contact us at help.openai.com and include the request ID req_123."
  in
  List.iter
    (expect_tag "image moderation" "ContentFilter")
    [
      classify ~message:moderation ~status:400
        ~raw_body:
          (Printf.sprintf
             {|{"error":{"message":%S,"type":"image_generation_user_error","param":null,"code":"moderation_blocked","moderation_details":{"moderation_stage":"input","categories":["other"]}}}|}
             moderation)
        ();
      classify ~message:moderation ~status:400
        ~raw_body:
          (Printf.sprintf
             {|{"error":{"message":%S,"type":"AI_APICallError","param":{"error":%S,"statusCode":400,"name":"AI_APICallError","message":%S,"isRetryable":false}}}|}
             moderation moderation moderation)
        ();
    ];

  (* Zen message-label code recovery *)
  expect_tag "zen label" "ContentFilter"
    (classify ~message:"Upstream request failed: [content_filter] The response was filtered" ~status:400
       ~raw_body:{|{"error":{"type":"server_error","message":"Upstream request failed: [content_filter] The response was filtered"}}|}
       ());

  (* Gemini terms of use *)
  let terms = "Request rejected in accordance with our terms of use and policies." in
  List.iter
    (expect_tag "gemini terms" "ContentFilter")
    [
      classify ~message:terms ~status:403
        ~raw_body:
          (Printf.sprintf {|{"error":{"code":403,"message":%S,"status":"PERMISSION_DENIED"}}|} terms)
        ();
      classify ~message:("Upstream request failed: [403] " ^ terms) ~status:403
        ~raw_body:
          (Printf.sprintf {|{"error":{"type":"server_error","message":"Upstream request failed: [403] %s"}}|}
             terms)
        ();
    ];

  (* invalid_prompt schema validation stays invalid request *)
  let validation =
    String.concat "\n"
      [
        "SubmitRequestFailure: code=-32602, msg=219 validation errors for ResponsesRequest";
        "input.list[union[EasyInputMessageParam,ResponseComputerToolCallParam]].2.ResponseComputerToolCallParam.pending_safety_checks";
        "  Field required [type=missing, input_value={'content': [...], 'role': 'assistant', 'type': 'message'}, input_type=dict]";
      ]
  in
  expect_tag "invalid_prompt validation" "InvalidRequest"
    (classify ~message:validation ~status:200
       ~raw_body:
         (Printf.sprintf {|{"response":{"status":"failed","error":{"code":"invalid_prompt","message":%S}}}|}
            validation)
       ());

  (* policy phrases outside the provider explanation *)
  expect_tag "policy phrase in raw only" "InvalidRequest"
    (classify ~message:"Provider request failed with HTTP 400" ~status:400
       ~raw_body:{|{"error":{"message":"Unknown parameter: content_policy_id"}}|} ());

  (* transient client statuses / remaining 4xx / 402 *)
  List.iter
    (fun status ->
      expect_tag "transient status" "Provider"
        (classify ~message:(Printf.sprintf "HTTP %d" status) ~status ()))
    [ 408; 409 ];
  List.iter
    (fun status ->
      expect_tag "remaining 4xx" "InvalidRequest"
        (classify ~message:(Printf.sprintf "HTTP %d" status) ~status ()))
    [ 400; 404; 418; 422; 451 ];
  expect_tag "402" "QuotaExceeded" (classify ~message:"Payment Required" ~status:402 ());

  (* Zen account limits *)
  let zen_cases =
    [
      (429, {|{"type":"error","error":{"type":"GoUsageLimitError","message":"Go usage limit exceeded"}}|},
       "Go usage limit exceeded");
      ( 429,
        {|{"type":"error","error":{"type":"BudgetLimitError","message":"A budget policy for this model has been reached."}}|},
        "A budget policy for this model has been reached." );
      ( 429,
        {|{"error":{"code":429,"status":"RESOURCE_EXHAUSTED","message":"A budget policy for this model has been reached.","details":[{"@type":"type.googleapis.com/google.rpc.ErrorInfo","reason":"BudgetLimitError","domain":"opencode.ai","metadata":{"coverage":"models","resetsAt":"2026-11-01T00:00:00.000Z"}}]}}|},
        "A budget policy for this model has been reached." );
      ( 429,
        {|{"type":"error","error":{"type":"FreeUsageLimitError","message":"Rate limit exceeded. Please try again later."}}|},
        "Rate limit exceeded. Please try again later." );
      (402, {|{"type":"error","error":{"type":"CreditLimitExceeded","message":"Credit limit exceeded."}}|},
       "Credit limit exceeded.");
      (402, {|{"error":{"type":"server_error","message":"Upstream request failed: Insufficient account funds"}}|},
       "Upstream request failed: Insufficient account funds");
      (402, {|{"error":{"type":"server_error","message":"Upstream request failed: Account invoice is overdue"}}|},
       "Upstream request failed: Account invoice is overdue");
      (429, {|{"error":{"type":"server_error","message":"Upstream request failed: Account budget exceeded"}}|},
       "Upstream request failed: Account budget exceeded");
    ]
  in
  List.iter
    (fun (status, raw_body, message) ->
      expect_tag "zen account limit" "QuotaExceeded" (classify ~message ~status ~raw_body ()))
    zen_cases;

  (* Z.ai plan/balance, prompt length, sensitive, throttling *)
  let zai_cases =
    [
      ("1113", "Insufficient balance or no resource package. Please recharge.");
      ("1308", "Usage limit reached for 5 hours. Your limit will reset at 2026-10-01 00:00:00");
      ( "1309",
        "Your GLM Coding Plan package has expired and is temporarily unavailable. You can resume using it after renewing the subscription on the official website." );
      ("1310", "Weekly/Monthly Limit Exhausted. Your limit will reset at 2026-10-01 00:00:00");
      ("1311", "Your current subscription plan does not yet include access to glm-5");
      ("1314", "Your enterprise package has expired. Please contact your enterprise administrator.");
    ]
  in
  List.iter
    (fun (code, message) ->
      expect_tag "zai quota" "QuotaExceeded"
        (classify ~message ~status:429
           ~raw_body:(Printf.sprintf {|{"error":{"code":%S,"message":%S}}|} code message) ()))
    zai_cases;
  expect_tag "zai quota wrapped" "QuotaExceeded"
    (classify
       ~message:
         "[1309][Your GLM Coding Plan package has expired and is temporarily unavailable. You can resume using it after renewing the subscription on the official website.][20260929132151e73af01340d54b58]"
       ~status:429
       ~raw_body:
         {|{"type":"error","error":{"type":"rate_limit_error","code":"1309","message":"[1309][Your GLM Coding Plan package has expired and is temporarily unavailable. You can resume using it after renewing the subscription on the official website.][20260929132151e73af01340d54b58]"}}|}
       ());
  List.iter
    (fun (raw_body, message) ->
      expect_tag "zai prompt length" "ContextOverflow" (classify ~message ~status:400 ~raw_body ()))
    [
      ({|{"error":{"code":"1261","message":"Prompt 超长"}}|}, "Prompt 超长");
      ({|{"error":{"code":"1261","message":"Prompt too long"}}|}, "Prompt too long");
      ( {|{"type":"error","error":{"type":"invalid_request_error","code":"1261","message":"[1261][Prompt too long][2026092913]"}}|},
        "[1261][Prompt too long][2026092913]" );
    ];
  let sensitive =
    "System detected potentially unsafe or sensitive content in input or generation. Please avoid using prompts that may generate sensitive content. Thank you for your cooperation."
  in
  expect_tag "zai sensitive" "ContentFilter"
    (classify ~message:sensitive ~status:400
       ~raw_body:(Printf.sprintf {|{"error":{"code":"1301","message":%S}}|} sensitive) ());
  List.iter
    (fun (code, message) ->
      expect_tag "zai throttle" "RateLimit"
        (classify ~message ~status:429
           ~raw_body:(Printf.sprintf {|{"error":{"code":%S,"message":%S}}|} code message) ()))
    [
      ("1302", "Rate limit reached for requests");
      ("1305", "The service may be temporarily overloaded, please try again later");
    ];

  (* Bedrock throttling *)
  List.iter
    (fun body ->
      let reason =
        classify
          ~message:(Option.value (Provider_error.provider_error_message body) ~default:"")
          ~status:429 ~raw_body:body ()
      in
      expect_tag "bedrock throttle" "RateLimit" reason;
      check "bedrock throttle retryable" (Provider_error.is_retryable reason))
    [
      {|{"message":"Too many tokens, please wait before trying again."}|};
      {|{"message":"Too many tokens per day, please wait before trying again."}|};
    ];
  check "too many tokens wait not overflow"
    (not (Provider_error.is_context_overflow_message "Too many tokens, please wait before trying again."));
  check "too many tokens per day wait not overflow"
    (not
       (Provider_error.is_context_overflow_message
          "Too many tokens per day, please wait before trying again."));
  check "too many tokens overflow" (Provider_error.is_context_overflow_message "Too many tokens");

  (* 429 throttles *)
  List.iter
    (fun body ->
      let reason =
        classify
          ~message:(Option.value (Provider_error.provider_error_message body) ~default:"")
          ~status:429 ~raw_body:body ~retry_after_ms:4000 ()
      in
      expect_tag "429 throttle" "RateLimit" reason;
      check "429 retryAfterMs" (reason.retry_after_ms = Some 4000);
      check "429 retryable" (Provider_error.is_retryable reason))
    [
      {|{"message":"Tokens per minute limit exceeded - too many tokens processed.","type":"too_many_tokens_error","param":"quota","code":"token_quota_exceeded"}|};
      {|{"message":"Token limit reached: too many tokens per minute for this model."}|};
      {|{"error":{"message":"User 10s request rate limit exhausted (3 of 3).","type":"rate_limit_exceeded","code":null}}|};
    ];

  (* throttling exceptions do not infer overflow *)
  let http_throttle : Provider_error.http_context =
    {
      url = "https://bedrock.test/model/example/converse-stream";
      status = 429;
      headers = [ ("x-amzn-errortype", "ThrottlingException:http://internal.amazon.com/coral/") ];
    }
  in
  let throttle_inputs =
    [
      (fun message -> classify ~message ~status:429 ~data:(j {|{"code":"ThrottlingException"}|}) ());
      (fun message ->
        classify ~message ~status:429 ~raw_body:{|{"__type":"com.amazonaws.bedrock#ThrottlingException"}|} ());
      (fun message -> classify ~message ~raw_body:{|{"exception":{"type":"throttlingException"}}|} ());
      (fun message -> classify ~message ~status:429 ~http:http_throttle ());
    ]
  in
  List.iter
    (fun input ->
      List.iter
        (fun message ->
          let reason = input message in
          expect_tag "throttling exception" "RateLimit" reason;
          check "throttling exception retryable" (Provider_error.is_retryable reason))
        [ "Token limit exceeded"; "Too many tokens, please try again later" ])
    throttle_inputs;
  expect_tag "validation overflow" "ContextOverflow"
    (classify ~message:"prompt is too long" ~status:400 ~data:(j {|{"code":"ValidationException"}|}) ());

  (* substituted server codes do not make a 4xx retryable *)
  let substituted =
    [
      {|{"error":{"type":"server_error","message":"Upstream request failed: Model is unavailable."}}|};
      {|{"type":"error","error":{"type":"api_error","message":"Upstream request failed: Model is unavailable."}}|};
    ]
  in
  List.iter
    (fun raw_body ->
      expect_tag "substituted 4xx" "InvalidRequest"
        (classify ~message:"Upstream request failed: Model is unavailable." ~status:400 ~raw_body ()))
    substituted;
  expect_tag "substituted no status" "Provider"
    (classify ~message:"Upstream request failed: Model is unavailable."
       ~raw_body:(List.hd substituted) ());
  expect_tag "substituted 200" "Provider"
    (classify ~message:"Upstream request failed: Model is unavailable." ~status:200
       ~raw_body:(List.hd substituted) ());

  (* nested codes with a top-level code *)
  check "nested codes"
    (List.map
       (fun message -> tag (classify ~message ()))
       [
         {|{"code":"bad_request","error":{"code":"usage_not_included"}}|};
         {|{"code":"bad_request","error":{"code":"server_error"}}|};
         {|{"code":"bad_request","error":{"type":"invalid_request_error"}}|};
       ]
     = [ "QuotaExceeded"; "Provider"; "InvalidRequest" ]);

  (* unrecognized failures stay unclassified *)
  List.iter
    (fun message -> expect_tag ("unrecognized: " ^ message) "Provider" (classify ~message ()))
    [
      {|{"error":{"message":"no_kv_space"}}|};
      {|{"type":"error","error":{"code":123}}|};
      "not-json";
      "network error";
    ];

  (* rawBody envelopes without separate code inputs *)
  List.iter
    (fun (raw_body, expected) ->
      let reason = classify ~message:"Request failed" ~raw_body () in
      expect_tag ("envelope: " ^ raw_body) expected reason;
      check "envelope body preserved" (reason.body = Some raw_body))
    [
      ({|{"type":"error","error":{"type":"overloaded_error","message":"Try again"}}|}, "Provider");
      ({|{"error":{"code":"insufficient_quota","message":"Request failed"}}|}, "QuotaExceeded");
      ( {|{"type":"response.failed","response":{"error":{"code":"authentication_error","message":"Denied"}}}|},
        "Authentication" );
      ({|{"error":{"code":429,"status":"RESOURCE_EXHAUSTED","message":"Try again"}}|}, "Provider");
      ({|{"exception":{"type":"throttlingException","details":{"message":"Try again"}}}|}, "RateLimit");
    ];

  (* separately supplied SDK data *)
  List.iter
    (fun data ->
      let reason =
        classify ~message:"Request failed" ~status:400 ~raw_body:{|{"message":"Request failed"}|} ~data ()
      in
      expect_tag "sdk data" "Authentication" reason;
      check "sdk data body" (reason.body = Some {|{"message":"Request failed"}|}))
    [ j {|{"error":{"code":"authentication_error"}}|}; Json.String {|{"error":{"code":"authentication_error"}}|} ];

  (* Workers AI 413 / Amazon Nova / Cohere split *)
  let workers =
    "AiError: Ai: The estimated number of input and maximum output tokens (900047) exceeded this model context window limit (32000). (17851589-f2e6-405d-b67c-5550e52ee1c1)"
  in
  expect_tag "workers ai" "ContextOverflow"
    (classify ~message:workers ~status:413
       ~raw_body:
         (Printf.sprintf {|{"errors":[{"message":%S,"code":5021}],"success":false,"result":{},"messages":[]}|}
            workers)
       ());
  let nova =
    "The model returned the following errors: Input Tokens Exceeded: Number of input tokens exceeds maximum length. Please update the input to try again."
  in
  expect_tag "nova" "ContextOverflow"
    (classify ~message:nova
       ~raw_body:
         (Printf.sprintf
            {|{"headers":{":exception-type":{"type":"string","value":"validationException"},":content-type":{"type":"string","value":"application/json"},":message-type":{"type":"string","value":"exception"}},"body":%S}|}
            (Printf.sprintf {|{"message":%S}|} nova))
       ());
  let cohere message =
    tag
      (classify ~message ~status:400
         ~raw_body:(Printf.sprintf {|{"error_type":"TOO_MANY_TOKENS","message":%S}|} message) ())
  in
  check "cohere overflow"
    (cohere
       "too many tokens: size limit exceeded by 168512 tokens. Try using shorter or fewer inputs. The limit for this model is 132000 tokens."
     = "ContextOverflow");
  check "cohere output limit"
    (cohere
       "too many tokens: max tokens must be less than or equal to 4096, the maximum output length for this model - received 1000000."
     = "InvalidRequest");

  (* invalid API keys as HTTP 400 *)
  expect_tag "google api key" "Authentication"
    (classify ~message:"API key not valid. Please pass a valid API key." ~status:400
       ~raw_body:
         {|{"error":{"code":400,"message":"API key not valid. Please pass a valid API key.","status":"INVALID_ARGUMENT","details":[{"@type":"type.googleapis.com/google.rpc.ErrorInfo","reason":"API_KEY_INVALID","domain":"googleapis.com"},{"@type":"type.googleapis.com/google.rpc.LocalizedMessage","locale":"en-US","message":"API key not valid. Please pass a valid API key."}]}}|}
       ());
  expect_tag "xai api key" "Authentication"
    (classify
       ~message:"Incorrect API key provided. You can obtain an API key from https://console.x.ai."
       ~status:400 ~raw_body:{|{"code":"invalid-argument","error":"Incorrect API key provided."}|} ());

  (* overflow buried in raw payload / nested codes *)
  expect_tag "buried overflow" "ContextOverflow"
    (classify ~message:"Request failed"
       ~raw_body:{|{"error":{"message":"This model's maximum context length is 40960 tokens"}}|} ());
  expect_tag "nested quota" "QuotaExceeded"
    (classify ~message:"Request failed" ~raw_body:{|{"error":{"code":"insufficient_quota"}}|} ());
  expect_tag "nested model_not_found" "InvalidRequest"
    (classify ~message:"Unknown Model, please check the model code."
       ~raw_body:{|{"type":"response.failed","response":{"error":{"code":"model_not_found"}}}|} ());
  expect_tag "nested permission_denied" "Authentication"
    (classify ~message:"Your GLM Coding Plan package has expired and is temporarily unavailable."
       ~raw_body:{|{"type":"response.failed","response":{"error":{"code":"permission_denied"}}}|} ());

  (* providerErrorMessage layouts *)
  check "message layouts"
    (List.map Provider_error.provider_error_message
       [
         {|{"error":{"message":"Invalid API Key","type":"invalid_request_error"}}|};
         {|{"code":"invalid-argument","error":"Incorrect API key provided."}|};
         {|{"message":"1 validation error detected"}|};
         {|{"Message":"Invalid API Key format: Must start with pre-defined prefix"}|};
         {|{"type":"about:blank","title":"Gone","status":410,"detail":"The model has reached its end of life"}|};
         {|{"result":null,"success":false,"errors":[{"code":10000,"message":"Authentication error"}]}|};
       ]
     = List.map Option.some
         [
           "Invalid API Key";
           "Incorrect API key provided.";
           "1 validation error detected";
           "Invalid API Key format: Must start with pre-defined prefix";
           "The model has reached its end of life";
           "Authentication error";
         ]);
  check "nested message preferred"
    (Provider_error.provider_error_message
       {|{"message":"Bad Request","error":{"message":"model not found"}}|}
     = Some "model not found");

  (* array-wrapped Google/Vertex envelopes *)
  let quota_message =
    "Quota exceeded for aiplatform.googleapis.com/global_online_prediction_requests_per_base_model"
  in
  let quota_body =
    Printf.sprintf {|[{"error":{"code":429,"message":%S,"status":"RESOURCE_EXHAUSTED"}}]|} quota_message
  in
  check "wrapped quota message" (Provider_error.provider_error_message quota_body = Some quota_message);
  let quota_reason = classify ~message:quota_message ~status:429 ~raw_body:quota_body () in
  expect_tag "wrapped quota" "QuotaExceeded" quota_reason;
  check "wrapped quota code" (quota_reason.code = Some "RESOURCE_EXHAUSTED");
  let auth_body =
    {|[{"error":{"code":400,"message":"API key not valid.","status":"INVALID_ARGUMENT","details":[{"@type":"type.googleapis.com/google.rpc.ErrorInfo","reason":"API_KEY_INVALID"}]}}]|}
  in
  let auth_reason =
    classify
      ~message:(Option.value (Provider_error.provider_error_message auth_body) ~default:"")
      ~status:400 ~raw_body:auth_body ()
  in
  expect_tag "wrapped auth" "Authentication" auth_reason;
  check "wrapped auth message" (auth_reason.message = "API key not valid.");
  check "wrapped auth code" (auth_reason.code = Some "INVALID_ARGUMENT");

  (* blank / non-string / non-JSON / non-singleton arrays *)
  let non_singleton =
    [ "[]"; {|[{"message":"outer"}]|}; {|[{"error":"plain"}]|};
      {|[{"error":{"message":"a"}},{"error":{"message":"b"}}]|} ]
  in
  check "no message layouts"
    (List.map Provider_error.provider_error_message
       ([ {|{"error":{"message":"  "}}|}; {|{"message":{"detail":[{"msg":"too high"}]}}|};
          {|{"errors":[]}|}; "invalid parameter" ]
        @ non_singleton)
     = List.init 8 (fun _ -> None));
  List.iter
    (fun raw_body ->
      check "non-singleton no code" ((classify ~message:"failed" ~raw_body ()).code = None))
    non_singleton;

  (* AIError reason retryability table *)
  let reason tag = Provider_error.make_reason tag "failed" in
  let cases =
    [
      (reason "ContextOverflow", false);
      (reason "PayloadTooLarge", false);
      (reason "MediaLimit", false);
      (reason "InvalidReasoning", false);
      (reason "InvalidRequest", false);
      ({ (reason "Unsupported") with operation = Some "compact" }, false);
      (Provider_error.configuration_error "azure" "failed", false);
      (reason "Authentication", false);
      (reason "RateLimit", true);
      (reason "QuotaExceeded", false);
      (reason "ContentFilter", false);
      ({ (reason "Provider") with problem = Some "internal" }, true);
      ({ (reason "Provider") with problem = Some "incomplete-stream" }, true);
      ({ (reason "Provider") with problem = Some "unknown" }, true);
      ({ (reason "InvalidOutput") with route = Some "openai-chat" }, false);
      ({ (reason "Timeout") with operation = Some "read"; scope = Some "headers" }, true);
      ({ (reason "Timeout") with operation = Some "read"; scope = Some "chunk" }, true);
      ({ (reason "Timeout") with operation = Some "read"; scope = Some "total" }, true);
      ({ (reason "Timeout") with operation = Some "read" }, true);
      ({ (reason "Timeout") with scope = Some "poll"; timeout_ms = Some 1000 }, false);
      ({ (reason "Network") with transport = Some "websocket"; operation = Some "read" }, true);
      ( { (reason "Network") with
          transport = Some "websocket";
          operation = Some "write";
          delivery = Some "accepted"
        },
        false );
      ( { (reason "Network") with
          transport = Some "websocket";
          operation = Some "read";
          delivery = Some "rejected"
        },
        false );
    ]
  in
  List.iter
    (fun (r, retryable) ->
      check ("retryable " ^ r.Provider_error.tag) (Provider_error.is_retryable r = retryable))
    cases;
  check "only first is context overflow"
    (List.filter (fun (r, _) -> Provider_error.is_context_overflow r) cases
     = [ List.hd cases ]);

  (* status / code / isRetryable / retryAfterMs accessors *)
  let rate_limit =
    {
      (Provider_error.make_reason "RateLimit" "Rate limit reached") with
      http =
        Some
          {
            url = "https://api.test/v1";
            status = 429;
            headers = [ ("retry-after", "2") ];
          };
      retry_after_ms = Some 2000;
    }
  in
  let invalid_body =
    {|{"error":{"message":"model not found","type":"invalid_request_error","code":"model_not_found"}}|}
  in
  let invalid_request =
    classify
      ~message:(Option.value (Provider_error.provider_error_message invalid_body) ~default:"")
      ~status:404 ~raw_body:invalid_body
      ~http:{ url = "https://api.test/v1"; status = 404; headers = [] } ()
  in
  let transport =
    {
      (Provider_error.make_reason "Network" "socket hang up") with
      transport = Some "http";
      operation = Some "request";
    }
  in
  let status_of r = Option.map (fun (h : Provider_error.http_context) -> h.status) r.Provider_error.http in
  check "statuses"
    ([ status_of rate_limit; status_of invalid_request; status_of transport ]
     = [ Some 429; Some 404; None ]);
  check "codes"
    ([ rate_limit.code; invalid_request.code; transport.code ]
     = [ None; Some "model_not_found"; None ]);
  check "network code"
    (({ (Provider_error.make_reason "Network" "reset") with
        transport = Some "http";
        operation = Some "read";
        code = Some "ECONNRESET"
      } : Provider_error.reason)
       .code
     = Some "ECONNRESET");
  expect_tag "invalid request tag" "InvalidRequest" invalid_request;
  check "retryable trio"
    ([ Provider_error.is_retryable rate_limit;
       Provider_error.is_retryable invalid_request;
       Provider_error.is_retryable transport ]
     = [ true; false; true ]);
  check "retryAfterMs trio"
    ([ rate_limit.retry_after_ms; invalid_request.retry_after_ms; transport.retry_after_ms ]
     = [ Some 2000; None; None ]);

  (* Go-active free-limit refusal stays non-retryable quota *)
  let go_body =
    {|{"type":"error","error":{"type":"FreeLimitGoActiveError","message":"Free usage limit reached."},"metadata":{"workspace":"wrk_go","reason":"go_active"}}|}
  in
  expect_tag "go active" "QuotaExceeded"
    (classify ~message:"Free usage limit reached." ~status:429 ~raw_body:go_body ());
  check "go active not retryable with hint"
    (not
       (Provider_error.is_retryable
          {
            (Provider_error.make_reason "QuotaExceeded" "Free usage limit reached.") with
            body = Some go_body;
            http =
              Some
                {
                  url = "https://opencode.ai/inference/openai/v1/chat/completions";
                  status = 429;
                  headers = [ ("x-should-retry", "true") ];
                };
          }));

  (* x-should-retry applies to failed responses only *)
  let network_failure status hint =
    {
      (Provider_error.make_reason "Network"
         "Connection lost while reading the response: ECONNRESET")
      with
      transport = Some "http";
      operation = Some "read";
      code = Some "ECONNRESET";
      http =
        Some
          {
            url = "https://api.test/v1";
            status;
            headers = [ ("x-should-retry", hint) ];
          };
    }
  in
  check "x-should-retry failed"
    ([ Provider_error.is_retryable (network_failure 500 "false");
       Provider_error.is_retryable (network_failure 500 "true") ]
     = [ false; true ]);
  check "x-should-retry successful" (Provider_error.is_retryable (network_failure 200 "false"));

  (* withContext *)
  let body = {|{"error":{"code":"model_not_found","message":"bad"}}|} in
  let from_body =
    Provider_error.with_context (Provider_error.make_reason "InvalidRequest" "bad") ~body ()
  in
  check "withContext body code" (from_body.tag = "InvalidRequest" && from_body.code = Some "model_not_found");
  let bedrock_http : Provider_error.http_context =
    {
      url = "https://bedrock-runtime.us-east-1.amazonaws.com/model/claude/converse-stream";
      status = 429;
      headers =
        [ ("x-amzn-errortype", "ThrottlingException:http://internal.amazon.com/coral/com.amazon.bedrock/") ];
    }
  in
  let from_header =
    Provider_error.with_context (Provider_error.make_reason "RateLimit" "throttled") ~http:bedrock_http ()
  in
  check "withContext header code"
    (from_header.tag = "RateLimit" && from_header.code = Some "ThrottlingException");
  let preserved =
    Provider_error.with_context
      { (Provider_error.make_reason "InvalidRequest" "bad") with code = Some "already_set" }
      ~body ()
  in
  check "withContext preserved" (preserved.code = Some "already_set");
  let network =
    Provider_error.with_context
      {
        (Provider_error.make_reason "Network" "reset") with
        transport = Some "http";
        operation = Some "read";
      }
      ~body ~http:bedrock_http ()
  in
  check "withContext network no code" (network.tag = "Network" && network.code = None);
  let timeout =
    Provider_error.with_context (Provider_error.make_reason "Timeout" "timed out") ~body
      ~http:bedrock_http ()
  in
  check "withContext timeout no code" (timeout.code = None);

  print_endline "test_ut_ai8 ok"
