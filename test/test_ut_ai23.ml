(* Ported from opencode packages/ai/test (read as text only):
   google-interactions-video.test.ts, seedance-video.test.ts,
   minimax-video.test.ts, openrouter-video.test.ts (start body
   mapping, status tables, result decode/usage/native, terminal
   failure tags/messages, cancel specs), sanitize.test.ts
   (lone surrogates replaced in nested text/tool input/output,
   clean values shared) and package-paths.test.ts (provider package table
   agrees with the video APIs). Effect/HTTP harness becomes
   Ai_media_jobs pure bodies/results + Generate_ops wiring shapes. *)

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

let eq name a b =
  check (name ^ ": " ^ Json.to_string a ^ " <> " ^ Json.to_string b)
    (Json.equal a b)

module V = Ai_media_jobs

let body_of result =
  match result with
  | Ok body -> body
  | Error (e : V.ai_error) -> failwith ("unexpected error: " ^ e.message)

let error_of result =
  match result with
  | Error e -> e
  | Ok _ -> failwith "expected error"

let opts ~provider ~model ?start_frame ?end_frame ?references ?duration
    ?aspect ?resolution ?sound ?native prompt =
  V.video_options ~provider ~model ?start_frame ?end_frame ?references
    ?duration ?aspect ?resolution ?sound ?native ~prompt ()

(* ---------- google-interactions-video ---------- *)

let () =
  let model = "gemini-omni-1.2-flash" in
  let body =
    body_of
      (V.google_video_body
         (opts ~provider:"google" ~model ~duration:3. ~aspect:"9:16"
            ~resolution:"4K" ~sound:true
            ~native:
              (j
                 {|{"service_tier":"flex","response_format":{"delivery":"uri"}}|})
            "A balloon drifts upward"))
  in
  eq "google body" body
    (j
       {|{"model":"gemini-omni-1.2-flash","input":[{"type":"text","text":"A balloon drifts upward"}],"background":true,"response_format":{"type":"video","aspect_ratio":"9:16","resolution":"4k","duration":"3s","delivery":"uri"},"service_tier":"flex"}|});
  let body =
    body_of (V.google_video_body (opts ~provider:"google" ~model "x"))
  in
  eq "google unset omitted" body
    (j
       {|{"model":"gemini-omni-1.2-flash","input":[{"type":"text","text":"x"}],"background":true}|});
  let body =
    body_of
      (V.google_video_body
         (opts ~provider:"google" ~model ~aspect:"auto" ~resolution:"720p"
            ~start_frame:(V.frame_url "data:image/png;base64,AQID")
            "x"))
  in
  eq "google auto aspect" (Option.get (Json.find "response_format" body))
    (j {|{"type":"video","resolution":"720p"}|});
  let body =
    body_of
      (V.google_video_body
         (opts ~provider:"google" ~model
            ~start_frame:(V.frame_url "data:image/png;base64,AQID")
            ~end_frame:
              (V.frame_ref ~media_type:"image/jpeg" ~provider:"google"
                 "https://generativelanguage.googleapis.com/v1beta/files/last")
            "Morph"))
  in
  eq "google frames input" (Option.get (Json.find "input" body))
    (j
       {|[{"type":"image","data":"AQID","mime_type":"image/png"},{"type":"image","uri":"https://generativelanguage.googleapis.com/v1beta/files/last","mime_type":"image/jpeg"},{"type":"text","text":"Morph"}]|});
  eq "google frame task"
    (Option.get (Json.find "generation_config" body))
    (j {|{"video_config":{"task":"image_to_video"}}|});
  let body =
    body_of
      (V.google_video_body
         (opts ~provider:"google" ~model
            ~references:
              [
                V.frame_url "data:image/png;base64,AQID";
                V.frame_url ~media_type:"video/mp4"
                  "https://example.test/motion.mp4";
              ]
            "The cat plays"))
  in
  eq "google reference task"
    (Option.get (Json.find "generation_config" body))
    (j {|{"video_config":{"task":"reference_to_video"}}|});
  let body =
    body_of
      (V.google_video_body
         (opts ~provider:"google" ~model
            ~start_frame:(V.frame_url "data:image/png;base64,AQID")
            ~references:[ V.frame_url "data:image/png;base64,AQID" ]
            "x"))
  in
  check "google mixed no task" (Json.find "generation_config" body = None);
  let body =
    body_of
      (V.google_video_body
         (opts ~provider:"google" ~model ~sound:false "x"))
  in
  check "google sound omitted"
    (not (contains (Json.to_string body) "audio"));
  let e =
    error_of
      (V.google_video_body
         (opts ~provider:"google" ~model
            ~end_frame:(V.frame_url "data:image/png;base64,AQID")
            "x"))
  in
  check "google end unsupported"
    (e.tag = "Unsupported" && e.operation = Some "video.end");
  (* statuses *)
  let statuses =
    List.map
      (V.video_status_of ~provider:"google")
      [
        "in_progress"; "completed"; "incomplete"; "failed"; "cancelled";
        "requires_action"; "queued"; "idle"; "budget_exceeded";
      ]
  in
  check "google statuses"
    (statuses
    = [
        Some "running"; Some "completed"; Some "completed"; Some "failed";
        Some "cancelled"; Some "completed"; Some "running";
        Some "completed"; Some "completed";
      ]);
  (* result decode *)
  let completed =
    j
      {|{"id":"v1_abc","status":"completed","model":"gemini-omni-1.2-flash","usage":{"total_input_tokens":17,"total_output_tokens":5793,"total_thought_tokens":361,"total_tokens":6171,"output_tokens_by_modality":[{"modality":"video","tokens":5793}]},"steps":[{"type":"thought","signature":"sig"},{"type":"model_output","content":[{"type":"video","mime_type":"video/mp4","data":"AAAAIGZ0eXBpc29t"}]}]}|}
  in
  (match V.video_result_of ~provider:"google" ~id:"v1_abc" completed with
   | Ok result ->
       check "google result data" (result.data = Some "AAAAIGZ0eXBpc29t");
       check "google result mime" (result.mime = "video/mp4");
       eq "google usage" (Option.get result.usage)
         (j
            {|{"inputTokens":17,"outputTokens":6154,"reasoningTokens":361,"totalTokens":6171,"video":{"output":{"tokens":5793}}}|});
       eq "google native" (Option.get result.native)
         (j
            {|{"google":{"interactionId":"v1_abc","model":"gemini-omni-1.2-flash","status":"completed"}}|})
   | Error e -> failwith e.message);
  let e =
    error_of
      (V.video_result_of ~provider:"google" ~id:"v1_abc"
         (j {|{"id":"v1_abc","status":"in_progress"}|}))
  in
  check "google incomplete"
    (e.tag = "JobIncomplete"
    && e.message
       = "Google Interactions Video generation v1_abc has not finished; await it before reading the result");
  let terminals =
    [
      ( {|{"id":"v1_abc","status":"failed","errors":[{"code":"type.googleapis.com/INVALID_ARGUMENT","message":"Bad duration."}]}|},
        "InvalidRequest",
        "Google Interactions Video generation failed (INVALID_ARGUMENT): Bad duration." );
      ( {|{"id":"v1_abc","status":"failed","errors":[{"code":"resource-exhausted","message":"Slow down."}]}|},
        "RateLimit",
        "Google Interactions Video generation failed (RESOURCE_EXHAUSTED): Slow down." );
      ( {|{"id":"v1_abc","status":"failed","errors":[{"code":"SAFETY","message":"Blocked."}]}|},
        "ContentFilter",
        "Google Interactions Video generation failed (SAFETY): Blocked." );
      ( {|{"id":"v1_abc","status":"failed"}|},
        "Provider",
        "Google Interactions Video generation failed" );
      ( {|{"id":"v1_abc","status":"cancelled"}|},
        "JobIncomplete",
        "Google Interactions Video generation v1_abc was cancelled" );
      ( {|{"id":"v1_abc","status":"completed","steps":[],"errors":[{"code":"PROHIBITED_CONTENT","message":"No."}]}|},
        "ContentFilter",
        "Google Interactions Video withheld the video: No." );
      ( {|{"id":"v1_abc","status":"incomplete","steps":[]}|},
        "InvalidOutput",
        "Google Interactions Video incomplete without a video" );
    ]
  in
  List.iter
    (fun (body, tag, message) ->
      let e =
        error_of (V.video_result_of ~provider:"google" ~id:"v1_abc" (j body))
      in
      check ("google terminal " ^ tag) (e.tag = tag && e.message = message))
    terminals;
  check "google cancel"
    (V.video_cancel_spec ~provider:"google" ~id:"v1_abc"
    = Ok ("POST", "/interactions/v1_abc/cancel"))

(* ---------- seedance-video ---------- *)

let () =
  let model = "doubao-seedance-2-0-260128" in
  let body =
    body_of
      (V.seedance_video_body
         (opts ~provider:"volcengine" ~model
            ~start_frame:(V.frame_url "data:image/png;base64,AQID")
            ~end_frame:(V.frame_url "https://example.test/last.png")
            ~duration:5. ~aspect:"16:9" ~resolution:"720p" ~sound:false
            ~native:
              (j {|{"watermark":true,"return_last_frame":true,"future_option":1}|})
            "The kitten yawns at the camera"))
  in
  eq "seedance body" body
    (j
       {|{"model":"doubao-seedance-2-0-260128","content":[{"type":"text","text":"The kitten yawns at the camera"},{"type":"image_url","image_url":{"url":"data:image/png;base64,AQID"},"role":"first_frame"},{"type":"image_url","image_url":{"url":"https://example.test/last.png"},"role":"last_frame"}],"duration":5,"ratio":"16:9","resolution":"720p","generate_audio":false,"watermark":true,"return_last_frame":true,"future_option":1}|});
  let body =
    body_of
      (V.seedance_video_body
         (opts ~provider:"volcengine" ~model
            ~references:
              [
                V.frame_ref ~provider:"volcengine" "asset-123";
                V.frame_url ~media_type:"image/png"
                  "https://example.test/style.png";
                V.frame_url ~media_type:"video/mp4"
                  "https://example.test/motion.mp4";
                V.frame_url ~media_type:"audio/mpeg"
                  "https://example.test/voice.mp3";
              ]
            "Match @Image1 to the motion of @Video1"))
  in
  eq "seedance references" (Option.get (Json.find "content" body))
    (j
       {|[{"type":"text","text":"Match @Image1 to the motion of @Video1"},{"type":"image_url","image_url":{"url":"asset://asset-123"},"role":"reference_image"},{"type":"image_url","image_url":{"url":"https://example.test/style.png"},"role":"reference_image"},{"type":"video_url","video_url":{"url":"https://example.test/motion.mp4"},"role":"reference_video"},{"type":"audio_url","audio_url":{"url":"https://example.test/voice.mp3"},"role":"reference_audio"}]|});
  let body =
    body_of
      (V.seedance_video_body
         (opts ~provider:"volcengine" ~model ~aspect:"auto" "x"))
  in
  check "seedance adaptive"
    (Json.find "ratio" body = Some (Json.String "adaptive"));
  let body =
    body_of
      (V.seedance_video_body
         (opts ~provider:"volcengine" ~model
            ~native:(j {|{"draft_task":{"id":"cgt-draft"},"resolution":"720p"}|})
            ""))
  in
  eq "seedance draft" body
    (j
       {|{"model":"doubao-seedance-2-0-260128","content":[{"type":"draft_task","draft_task":{"id":"cgt-draft"}}],"resolution":"720p"}|});
  let e =
    error_of
      (V.seedance_video_body
         (opts ~provider:"volcengine" ~model
            ~references:[ V.frame_ref ~provider:"xai" "file_1" ]
            "x"))
  in
  check "seedance foreign ref"
    (e.tag = "InvalidRequest" && contains e.message "volcengine references");
  let statuses =
    List.map
      (V.video_status_of ~provider:"volcengine")
      [ "queued"; "running"; "succeeded"; "failed"; "cancelled"; "expired" ]
  in
  check "seedance statuses"
    (statuses
    = [
        Some "running"; Some "running"; Some "completed"; Some "failed";
        Some "cancelled"; Some "expired";
      ]);
  let succeeded =
    j
      {|{"id":"cgt-1","model":"doubao-seedance-2-0-260128","status":"succeeded","content":{"video_url":"https://ark-content.test/out.mp4"},"usage":{"completion_tokens":108900,"total_tokens":108900},"updated_at":1779348874,"seed":78674,"resolution":"720p","ratio":"16:9","duration":5,"framespersecond":24,"service_tier":"default","generate_audio":true,"draft":false}|}
  in
  (match V.video_result_of ~provider:"volcengine" ~id:"cgt-1" succeeded with
   | Ok result ->
       check "seedance url"
         (result.url = Some "https://ark-content.test/out.mp4");
       check "seedance expires"
         (result.expires_at_ms
         = Some ((1779348874. +. 86400.) *. 1000.));
       check "seedance duration" (result.duration_seconds = Some 5.);
       eq "seedance usage" (Option.get result.usage)
         (j
            {|{"outputTokens":108900,"totalTokens":108900,"video":{"output":{"tokens":108900}}}|});
       eq "seedance native" (Option.get result.native)
         (j
            {|{"volcengine":{"taskId":"cgt-1","model":"doubao-seedance-2-0-260128","seed":78674,"ratio":"16:9","resolution":"720p","duration":5,"framesPerSecond":24,"generateAudio":true,"draft":false,"serviceTier":"default"}}|})
   | Error e -> failwith e.message);
  (match
     V.video_result_of ~provider:"volcengine" ~id:"cgt-1"
       (j
          {|{"status":"succeeded","content":{"video_url":"https://ark-content.test/out.mov","last_frame_url":"https://ark-content.test/l.jpg"},"frames":57,"framespersecond":24,"output_format":"mov"}|})
   with
   | Ok result ->
       check "seedance mov" (result.mime = "video/quicktime");
       check "seedance frames duration"
         (result.duration_seconds = Some (57. /. 24.))
   | Error e -> failwith e.message);
  let terminals =
    [
      ( {|{"status":"failed","error":{"code":"InvalidParameter.TaskTypeConstraint","message":"ratio must be adaptive."}}|},
        "InvalidRequest" );
      ( {|{"status":"failed","error":{"code":"AuthenticationError","message":"Bad key."}}|},
        "Authentication" );
      ( {|{"status":"failed","error":{"code":"QuotaExceeded","message":"Too many queued tasks."}}|},
        "RateLimit" );
      ( {|{"status":"failed","error":{"code":"InternalServiceError","message":"Retry later."}}|},
        "Provider" );
      ( {|{"status":"failed","error":{"code":"constructor","message":"Future code."}}|},
        "Provider" );
      ( {|{"status":"failed","error":{"code":"OutputVideoSensitiveContentDetected","message":"The output video may be sensitive."}}|},
        "ContentFilter" );
      ( {|{"status":"cancelled"}|}, "JobIncomplete" );
      ( {|{"status":"expired"}|}, "JobIncomplete" );
      ( {|{"status":"succeeded","content":{}}|}, "InvalidOutput" );
    ]
  in
  List.iter
    (fun (body, tag) ->
      let e =
        error_of
          (V.video_result_of ~provider:"volcengine" ~id:"cgt-1" (j body))
      in
      check ("seedance terminal " ^ tag) (e.tag = tag))
    terminals;
  check "seedance cancel"
    (V.video_cancel_spec ~provider:"volcengine" ~id:"cgt-1"
    = Ok ("DELETE", "/contents/generations/tasks/cgt-1"))

(* ---------- minimax-video ---------- *)

let () =
  let model = "MiniMax-H3-Lite" in
  let body =
    body_of
      (V.minimax_video_body
         (opts ~provider:"minimax" ~model
            ~references:
              [
                V.frame_url "data:image/png;base64,AQID";
                V.frame_url ~media_type:"video/mp4"
                  "https://example.test/motion.mp4";
                V.frame_url ~media_type:"audio/mpeg"
                  "https://example.test/voice.mp3";
                V.frame_ref ~provider:"minimax" "file_1";
              ]
            ~duration:6. ~aspect:"16:9" ~resolution:"768p" ~sound:true
            ~native:
              (j
                 {|{"extra":{"prompt_expansion_mode":"disabled"},"future_option":true}|})
            "Make the water crash down"))
  in
  eq "minimax body" body
    (j
       {|{"model":"MiniMax-H3-Lite","content":[{"type":"text","text":"Make the water crash down"},{"type":"image_url","image_url":{"url":"data:image/png;base64,AQID"},"role":"reference_image"},{"type":"video_url","video_url":{"url":"https://example.test/motion.mp4"},"role":"reference_video"},{"type":"audio_url","audio_url":{"url":"https://example.test/voice.mp3"},"role":"reference_audio"},{"type":"image_url","image_url":{"url":"mm_file://file_1"},"role":"reference_image"}],"duration":6,"ratio":"16:9","resolution":"768P","extra":{"prompt_expansion_mode":"disabled"},"future_option":true}|});
  let body =
    body_of
      (V.minimax_video_body
         (opts ~provider:"minimax" ~model
            ~start_frame:(V.frame_url "https://example.test/first.png")
            ~end_frame:(V.frame_url "https://example.test/last.png")
            ~aspect:"auto" ~resolution:"2k" "test"))
  in
  check "minimax adaptive+2K"
    (Json.find "ratio" body = Some (Json.String "adaptive")
    && Json.find "resolution" body = Some (Json.String "2K"));
  List.iter
    (fun aspect ->
      let body =
        body_of
          (V.minimax_video_body
             (opts ~provider:"minimax" ~model ?aspect "test"))
      in
      check "minimax text-only ratio"
        (Json.find "ratio" body = Some (Json.String "16:9")))
    [ None; Some "auto" ];
  check "minimax base strip"
    (V.minimax_video_base "https://api.minimax.cn/v1"
     = "https://api.minimax.cn"
    && V.minimax_video_base "https://api.minimax.cn/v1/"
       = "https://api.minimax.cn"
    && V.minimax_video_base "https://api.minimax.cn/"
       = "https://api.minimax.cn");
  let succeeded =
    j
      {|{"task":{"id":"task_1","model":"MiniMax-H3-Lite","status":"succeeded","content":{"url":"https://cdn.minimax.test/out.mp4"},"resolution":"480P","duration":4,"ratio":"16:9","usage":{"total_seconds":4,"output_seconds":4,"input_image_count":0}}}|}
  in
  (match V.video_result_of ~provider:"minimax" ~id:"task_1" succeeded with
   | Ok result ->
       check "minimax url"
         (result.url = Some "https://cdn.minimax.test/out.mp4");
       check "minimax duration" (result.duration_seconds = Some 4.);
       eq "minimax usage" (Option.get result.usage)
         (j {|{"video":{"output":{"seconds":4}}}|});
       eq "minimax native" (Option.get result.native)
         (j
            {|{"minimax":{"taskId":"task_1","model":"MiniMax-H3-Lite","resolution":"480P","ratio":"16:9","usage":{"total_seconds":4,"output_seconds":4,"input_image_count":0}}}|})
   | Error e -> failwith e.message);
  (* flat response format *)
  (match
     V.video_result_of ~provider:"minimax" ~id:"task_1"
       (Option.get (Json.find "task" succeeded))
   with
   | Ok result ->
       check "minimax flat" (result.url = Some "https://cdn.minimax.test/out.mp4")
   | Error e -> failwith e.message);
  let terminals =
    [
      ("1026", "ContentFilter"); ("1027", "ContentFilter");
      ("2013", "InvalidRequest"); ("1008", "QuotaExceeded");
      ("constructor", "Provider");
    ]
  in
  List.iter
    (fun (code, tag) ->
      let body =
        j
          (Printf.sprintf
             {|{"task":{"id":"task_1","status":"failed","error":{"code":"%s","message":"m"}}}|}
             code)
      in
      let e = error_of (V.video_result_of ~provider:"minimax" ~id:"task_1" body) in
      check ("minimax terminal " ^ code)
        (e.tag = tag
        && e.message
           = Printf.sprintf "MiniMax Video generation failed (%s): m" code))
    terminals;
  check "minimax cancel"
    (V.video_cancel_spec ~provider:"minimax" ~id:"task_1"
    = Ok ("DELETE", "/v2/video_generation/task_1"))

(* ---------- openrouter-video ---------- *)

let () =
  let model = "x-ai/grok-imagine-video-1.5-lite" in
  let body =
    body_of
      (V.openrouter_video_body
         (opts ~provider:"openrouter" ~model
            ~start_frame:(V.frame_url "data:image/png;base64,AQID")
            ~end_frame:(V.frame_url "https://example.test/last.png")
            ~duration:6. ~aspect:"16:9" ~resolution:"4k" ~sound:false
            ~native:
              (j
                 {|{"provider":{"only":["seed"],"options":{"seed":{"watermark":false}}},"seed":7}|})
            "A red balloon floats up"))
  in
  eq "openrouter body" body
    (j
       {|{"model":"x-ai/grok-imagine-video-1.5-lite","prompt":"A red balloon floats up","frame_images":[{"type":"image_url","image_url":{"url":"data:image/png;base64,AQID"},"frame_type":"first_frame"},{"type":"image_url","image_url":{"url":"https://example.test/last.png"},"frame_type":"last_frame"}],"duration":6,"aspect_ratio":"16:9","resolution":"4K","generate_audio":false,"provider":{"only":["seed"],"options":{"seed":{"watermark":false}}},"seed":7}|});
  let body =
    body_of
      (V.openrouter_video_body
         (opts ~provider:"openrouter" ~model ~aspect:"auto"
            ~references:
              [
                V.frame_url "data:image/png;base64,AQID";
                V.frame_url ~media_type:"video/mp4"
                  "https://example.test/motion.mp4";
                V.frame_url ~media_type:"audio/mpeg"
                  "https://example.test/voice.mp3";
              ]
            "x"))
  in
  eq "openrouter references" (Option.get (Json.find "input_references" body))
    (j
       {|[{"type":"image_url","image_url":{"url":"data:image/png;base64,AQID"}},{"type":"video_url","video_url":{"url":"https://example.test/motion.mp4"}},{"type":"audio_url","audio_url":{"url":"https://example.test/voice.mp3"}}]|});
  check "openrouter auto omitted" (Json.find "aspect_ratio" body = None);
  let e =
    error_of
      (V.openrouter_video_body
         (opts ~provider:"openrouter" ~model
            ~references:
              [ V.frame_url ~media_type:"video/mp4" "data:video/mp4;base64,AAAA" ]
            "x"))
  in
  check "openrouter inline video unsupported"
    (e.tag = "Unsupported"
    && contains e.message "only takes reference video as http(s) URLs");
  let e =
    error_of
      (V.openrouter_video_body
         (opts ~provider:"openrouter" ~model
            ~references:
              [ V.frame_url ~media_type:"audio/mpeg" "data:audio/mpeg;base64,AAAA" ]
            "x"))
  in
  check "openrouter inline audio unsupported"
    (contains e.message "only takes reference audio as http(s) URLs");
  let completed =
    j
      {|{"id":"gen-vid-1-abc","generation_id":"gen-vid-1-abc","status":"completed","unsigned_urls":["https://openrouter.test/api/v1/videos/gen-vid-1-abc/content?index=0"],"usage":{"cost":0.03,"is_byok":false},"expires_at":1794633487}|}
  in
  (match
     V.video_result_of ~provider:"openrouter" ~id:"gen-vid-1-abc" completed
   with
   | Ok result ->
       check "openrouter expires"
         (result.expires_at_ms = Some 1794633487000.);
       eq "openrouter usage" (Option.get result.usage)
         (j {|{"cost":{"usd":0.03,"source":"provider"}}|});
       eq "openrouter native" (Option.get result.native)
         (j
            {|{"openrouter":{"id":"gen-vid-1-abc","generationId":"gen-vid-1-abc","cost":0.03,"isByok":false}}|})
   | Error e -> failwith e.message);
  let terminals =
    [
      ( {|{"id":"gen-vid-1-abc","status":"failed","error":"Upstream timed out"}|},
        "Provider",
        "OpenRouter Video generation failed: Upstream timed out" );
      ( {|{"id":"gen-vid-1-abc","status":"failed","error":"Content policy violation"}|},
        "ContentFilter",
        "OpenRouter Video generation failed: Content policy violation" );
      ( {|{"id":"gen-vid-1-abc","status":"expired","error":"Job exceeded maximum time to live"}|},
        "JobIncomplete",
        "OpenRouter Video generation gen-vid-1-abc expired: Job exceeded maximum time to live" );
      ( {|{"id":"gen-vid-1-abc","status":"cancelled","error":"Job was cancelled"}|},
        "JobIncomplete",
        "OpenRouter Video generation gen-vid-1-abc was cancelled: Job was cancelled" );
    ]
  in
  List.iter
    (fun (body, tag, message) ->
      let e =
        error_of
          (V.video_result_of ~provider:"openrouter" ~id:"gen-vid-1-abc"
             (j body))
      in
      check ("openrouter terminal " ^ tag)
        (e.tag = tag && e.message = message))
    terminals;
  let e =
    error_of (V.video_cancel_spec ~provider:"openrouter" ~id:"gen-vid-1-abc")
  in
  check "openrouter cancel unsupported" (e.tag = "Unsupported")

(* ---------- sanitize ---------- *)

let () =
  let lone_high = "\xed\xa0\x80" (* CESU-8 for U+D800 *) in
  let lone_low = "\xed\xb0\x80" (* CESU-8 for U+DC00 *) in
  let pair = "\xed\xa0\xbd\xed\xb8\x80" (* U+D83D U+DE00 = 😀 *) in
  let replacement = "\xef\xbf\xbd" in
  check "sanitize lone high"
    (Ai_core.sanitize_surrogates ("system " ^ lone_high)
    = "system " ^ replacement);
  check "sanitize lone low + pair"
    (Ai_core.sanitize_surrogates ("user " ^ lone_low ^ " " ^ pair)
    = "user " ^ replacement ^ " \xf0\x9f\x98\x80");
  let request =
    Json.Object
      [
        ("system", Json.String ("system " ^ lone_high));
        ( "messages",
          Json.Array
            [
              Json.String "hello";
              Json.Object
                [
                  ( "input",
                    Json.Object
                      [ ("q" ^ lone_high, Json.String ("input " ^ lone_low)) ]
                  );
                ];
              Json.Object
                [
                  ( "result",
                    Json.Object
                      [
                        ( "output",
                          Json.Array
                            [ Json.String ("result " ^ lone_high); Json.String "valid" ]
                        );
                      ] );
                ];
            ] );
      ]
  in
  let sanitized = Ai_core.sanitize_json request in
  check "sanitize nested"
    (not (contains (Json.to_string sanitized) lone_high)
    && contains (Json.to_string sanitized) replacement);
  (* clean subtrees shared physically *)
  let clean_message = Json.Object [ ("text", Json.String "hello") ] in
  let mixed =
    Json.Object
      [
        ("messages", Json.Array [ clean_message; Json.String ("bad " ^ lone_high) ]);
        ("native", Json.Object [ ("nested", Json.Array [ Json.String "a" ]) ]);
      ]
  in
  let sanitized = Ai_core.sanitize_json mixed in
  (match (Json.find "messages" sanitized, Json.find "native" mixed) with
   | Some (Json.Array (first :: _)), Some native ->
       check "sanitize shares clean message" (first == clean_message);
       check "sanitize shares native"
         (Option.get (Json.find "native" sanitized) == native)
   | _ -> check "sanitize shape" false);
  let clean = j {|{"system":"system","messages":["hello"]}|} in
  check "sanitize clean identical" (Ai_core.sanitize_json clean == clean);
  (* transport wiring: JSON body sanitized, clean byte-identical *)
  let request =
    Provider_transport.make_request ~url:"https://provider.test/v1"
      ~body:("{\"text\":\"bad " ^ lone_high ^ "\"}")
      ()
  in
  check "transport sanitizes body"
    (contains request.body replacement
    && not (contains request.body lone_high));
  let clean_body = {|{"text":"hello"}|} in
  let request =
    Provider_transport.make_request ~url:"https://provider.test/v1"
      ~body:clean_body ()
  in
  check "transport clean identical" (request.body == clean_body)

(* ---------- package-paths ---------- *)

let () =
  let packages =
    [
      ("@opencode/ai/providers/google/videos", "google", "google-interactions-video");
      ("@opencode/ai/providers/byteplus/videos", "byteplus", "seedance-video");
      ("@opencode/ai/providers/volcengine/videos", "volcengine", "seedance-video");
      ("@opencode/ai/providers/minimax/videos", "minimax", "minimax-video");
      ("@opencode/ai/providers/openrouter/videos", "openrouter", "openrouter-video");
    ]
  in
  List.iter
    (fun (path, provider, api) ->
      match Provider_packages.get path with
      | Some entry ->
          check ("package " ^ path)
            (entry.provider = provider && entry.api = api)
      | None -> check ("package " ^ path) false)
    packages

let () = print_endline "test_ut_ai23 ok"
