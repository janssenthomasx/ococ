open Ocaml_opencode_lib

module M = Provider_media

let check name cond =
  if not cond then failwith ("failed: " ^ name)

let field name body = Json.find name body
let sfield name body =
  match field name body with Some (Json.String s) -> Some s | _ -> None

let () =
  (* route registry: identities from protocols/*-{images,speech,
     transcription,embeddings,decisions}.ts *)
  check "route count" (List.length M.routes = 57);
  check "images routes" (List.length (M.routes_of_kind M.Image) = 17);
  check "speech routes" (List.length (M.routes_of_kind M.Speech) = 8);
  check "transcription routes"
    (List.length (M.routes_of_kind M.Transcription) = 7);
  check "embedding routes" (List.length (M.routes_of_kind M.Embedding) = 14);
  check "decision routes" (List.length (M.routes_of_kind M.Decision) = 11);
  let openai_images = Option.get (M.find_route "openai-images") in
  check "openai images base"
    (openai_images.base_url = Some "https://api.openai.com/v1");
  check "openai images path"
    (M.path_of openai_images ~model:"gpt-image-2" ~voice:"" ~edit:false
    = "/images/generations");
  check "openai images edit path"
    (M.path_of openai_images ~model:"gpt-image-2" ~voice:"" ~edit:true
    = "/images/edits");
  let google_images = Option.get (M.find_route "google-images") in
  check "google images path"
    (M.path_of google_images ~model:"gemini-3-pro-image" ~voice:""
       ~edit:false
    = "/models/gemini-3-pro-image:generateContent");
  let cf = Option.get (M.find_route "cloudflare-workers-ai-images") in
  check "cloudflare path embeds model"
    (M.path_of cf ~model:"@cf/black-forest-labs/flux-1-schnell" ~voice:""
       ~edit:false
    = "/@cf/black-forest-labs/flux-1-schnell");
  check "assemblyai queued"
    (Option.get (M.find_route "assemblyai-transcription")).queued;
  check "kind names"
    (List.map M.kind_name [ M.Image; M.Speech; M.Transcription; M.Embedding; M.Decision ]
    = [ "image"; "speech"; "transcription"; "embedding"; "decision" ]);

  (* image-sizing.test.ts, ported verbatim *)
  let gpt =
    M.limits ~max_edge:3840 ~min_pixels:655360 ~max_pixels:8294400
      ~max_ratio:3. 16
  in
  let shape ?aspect ?resolution () = { M.aspect; resolution } in
  check "fit default" (M.fit (shape ()) (M.limits 16) = { M.width = 1024; height = 1024 });
  check "fit 16:9"
    (M.fit (shape ~aspect:"16:9" ()) gpt = { M.width = 1360; height = 768 });
  check "fit 9:16 2K"
    (M.fit (shape ~aspect:"9:16" ~resolution:"2K" ()) gpt
    = { M.width = 1536; height = 2736 });
  check "fit 1:1 0.5K"
    (M.fit (shape ~aspect:"1:1" ~resolution:"0.5K" ()) (M.limits 16)
    = { M.width = 512; height = 512 });
  check "fit 16:9 4K capped"
    (M.fit (shape ~aspect:"16:9" ~resolution:"4K" ()) gpt
    = { M.width = 3840; height = 2160 });
  check "fit 1:1 4K capped"
    (M.fit (shape ~aspect:"1:1" ~resolution:"4K" ()) gpt
    = { M.width = 2880; height = 2880 });
  check "fit 1:1 0.5K min pixels"
    (M.fit (shape ~aspect:"1:1" ~resolution:"0.5K" ()) gpt
    = { M.width = 816; height = 816 });
  check "fit 4:1 max ratio"
    (M.fit (shape ~aspect:"4:1" ()) gpt = { M.width = 1776; height = 592 });
  check "fit max pixels"
    (M.fit (shape ~aspect:"16:9" ~resolution:"2K" ())
       (M.limits ~max_pixels:(2048 * 2048) 16)
    = { M.width = 2720; height = 1536 });
  check "fit min/max edge"
    (M.fit (shape ~aspect:"16:9" ())
       (M.limits ~min_edge:1024 ~max_edge:2048 32)
    = { M.width = 1824; height = 1024 });
  let standard =
    [
      { M.width = 1024; height = 1024 };
      { M.width = 1536; height = 1024 };
      { M.width = 1024; height = 1536 };
    ]
  in
  check "nearest 16:9"
    (M.nearest (shape ~aspect:"16:9" ()) standard
    = Some { M.width = 1536; height = 1024 });
  check "nearest 3:4"
    (M.nearest (shape ~aspect:"3:4" ()) standard
    = Some { M.width = 1024; height = 1536 });
  check "nearest 0.5K"
    (M.nearest (shape ~resolution:"0.5K" ())
       (List.map (fun e -> { M.width = e; height = e }) [ 256; 512; 1024 ])
    = Some { M.width = 512; height = 512 });
  check "tier" (M.tier "2K" = Some 2. && M.tier "0.5k" = Some 0.5 && M.tier "hd" = None);
  (* exact: unrequested, ok, and missed-shape error wording *)
  check "exact unrequested"
    (M.exact openai_images (shape ()) gpt = Ok None);
  (match M.exact openai_images (shape ~aspect:"16:9" ()) gpt with
   | Ok (Some s) -> check "exact ok" (s = { M.width = 1360; height = 768 })
   | _ -> check "exact ok" false);
  (match
     M.exact (Option.get (M.find_route "zai-images"))
       (shape ~resolution:"8K" ()) (M.zai_limits "cogview-4")
   with
   | Error e ->
       check "exact missed operation" (e.operation = "media.resolution");
       check "exact missed message"
         (String.length e.message > 0
         && e.message
            = "Z.ai Images: can't render 8K; the closest size it takes is \
               1440x1440 (1:1). Change aspect or resolution, or set the \
               size in native")
   | Ok _ -> check "exact missed" false);

  (* images bodies *)
  let body =
    match
      M.openai_images_body
      (M.image_request ~model:"gpt-image-2" ~prompt:"a cat" ~n:2
         ~aspect:"16:9" ())
    with Ok body -> body | Error e -> failwith e.M.message
  in
  check "openai images model" (sfield "model" body = Some "gpt-image-2");
  check "openai images size" (sfield "size" body = Some "1360x768");
  let body =
    M.xai_images_body
      (M.image_request ~model:"grok-imagine" ~prompt:"a cat"
         ~aspect:"16:9" ~resolution:"2K"
         ~images:[ "https://example.com/a.png" ] ())
  in
  check "xai resolution 2k" (sfield "resolution" body = Some "2k");
  check "xai response format" (sfield "response_format" body = Some "b64_json");
  check "xai single image field" (field "image" body <> None);
  check "xai resolution 1k"
    (M.xai_resolution
       (M.image_request ~model:"m" ~prompt:"p" ~resolution:"1K" ())
    = Some "1k");
  (match
     M.zai_images_body
       (M.image_request ~model:"glm-image" ~prompt:"p" ~n:2 ())
   with
   | Error e -> check "zai n unsupported" (e.operation = "media.n")
   | Ok _ -> check "zai n unsupported" false);
  (match
     M.google_images_body
       (M.image_request ~model:"gemini-3-pro-image" ~prompt:"p" ~n:3 ())
   with
   | Error e ->
       check "google n message"
         (e.message
         = "Google Images: generates one image per request; call it once \
            per image instead of n=3")
   | Ok _ -> check "google n" false);
  (match M.cloudflare_images_body (M.image_request ~model:"m" ~prompt:"p" ~images:[ "a"; "b" ] ()) with
   | Error e -> check "cloudflare one image" (e.operation = "media.images")
   | Ok _ -> check "cloudflare one image" false);
  (* image response decode incl. xAI moderation *)
  let resp =
    Json.Object
      [
        ( "data",
          Json.Array
            [
              Json.Object
                [
                  ("b64_json", Json.String "AAAA");
                  ("revised_prompt", Json.String "a cat, revised");
                ];
              Json.Object
                [
                  ("b64_json", Json.String "BBBB");
                  ("respect_moderation", Json.Bool false);
                ];
            ] );
      ]
  in
  (match M.decode_images (Option.get (M.find_route "xai-images")) resp with
   | Ok r ->
       check "decode images count" (List.length r.images = 1);
       check "decode revised" (r.revised_prompt = Some "a cat, revised");
       check "decode warning"
         (r.warnings
         = [ "Image 2 of 2 was withheld by xAI moderation" ])
   | Error _ -> check "decode images" false);
  (match
     M.decode_images openai_images
       (Json.Object [ ("data", Json.Array []) ])
   with
   | Error e ->
       check "no images message"
         (e.message = "OpenAI Images returned no images")
   | Ok _ -> check "no images" false);

  (* speech *)
  check "tts-1 no sse" (not (M.openai_speech_supports_sse "tts-1"));
  check "tts-1-hd no sse" (not (M.openai_speech_supports_sse "tts-1-hd"));
  check "gpt-4o-mini-tts sse" (M.openai_speech_supports_sse "gpt-4o-mini-tts");
  (match
     M.openai_speech_body
       (M.speech_request ~model:"gpt-4o-mini-tts" ~text:"hi" ~voice:"alloy"
          ~format:"pcm" ~stream:true ())
   with
   | Ok body ->
       check "speech stream_format" (sfield "stream_format" body = Some "sse");
       check "speech input" (sfield "input" body = Some "hi");
       check "speech format" (sfield "response_format" body = Some "pcm")
   | Error _ -> check "speech body" false);
  (match
     M.openai_speech_body
       (M.speech_request ~model:"tts-1" ~text:"hi" ~format:"ogg" ())
   with
   | Error e ->
       check "speech format message"
         (e.message
         = "OpenAI Speech: supports the mp3, opus, aac, flac, wav, and pcm \
            formats, not \"ogg\"")
   | Ok _ -> check "speech format" false);
  (match
     M.openai_speech_body
       (M.speech_request ~model:"tts-1" ~text:"hi" ~timestamps:true ())
   with
   | Error e -> check "speech timestamps" (e.operation = "media.timestamps")
   | Ok _ -> check "speech timestamps" false);
  check "pcm rate" (M.openai_pcm_sample_rate = 24000);
  (match
     M.decode_speech_event
       (Json.Object
          [ ("type", Json.String "speech.audio.delta"); ("audio", Json.String "AA==") ])
   with
   | Ok (M.Speech_delta "AA==") -> ()
   | _ -> check "speech delta event" false);
  (match
     M.decode_speech_event
       (Json.Object [ ("type", Json.String "speech.audio.future") ])
   with
   | Ok (M.Speech_unknown "speech.audio.future") -> ()
   | _ -> check "speech unknown event ignored" false);

  (* transcription *)
  let fields =
    M.openai_transcription_fields
      (M.transcription_request ~model:"whisper-1" ~language:"en"
         ~timestamps:true ())
  in
  check "transcription fields"
    (List.assoc_opt "model" fields = Some "whisper-1"
    && List.assoc_opt "timestamp_granularities[]" fields = Some "word");
  check "deepgram query"
    (M.deepgram_transcription_query
       (M.transcription_request ~model:"nova-3" ~language:"en" ~diarize:true ())
    = "model=nova-3&language=en&diarize=true&smart_format=true");
  check "assemblyai status"
    (M.assemblyai_job_status
       (Json.Object [ ("status", Json.String "processing") ])
    = `Pending
    && M.assemblyai_job_status
         (Json.Object [ ("status", Json.String "completed") ])
       = `Completed);
  (match
     M.decode_transcription
       (Option.get (M.find_route "openai-transcription"))
       (Json.Object
          [
            ("text", Json.String "hello");
            ("language", Json.String "en");
            ("duration", Json.Number "1.5");
          ])
   with
   | Ok r ->
       check "transcript text" (r.text = "hello");
       check "transcript duration" (r.duration = Some 1.5)
   | Error _ -> check "transcript decode" false);

  (* embeddings: embedding.test.ts shapes *)
  let body =
    M.openai_embeddings_body
      (M.embedding_request ~model:"text-embedding-3-small"
         ~values:[ "a"; "b" ] ~dimensions:256 ())
  in
  check "embeddings encoding" (sfield "encoding_format" body = Some "float");
  check "embeddings dimensions"
    (field "dimensions" body = Some (Json.Number "256"));
  check "google max batch" (M.google_embed_max_batch = 100);
  check "google task type"
    (M.google_task_type (Some "query") = Some "RETRIEVAL_QUERY"
    && M.google_task_type (Some "document") = Some "RETRIEVAL_DOCUMENT");
  let resp =
    Json.Object
      [
        ( "data",
          Json.Array
            [
              Json.Object
                [
                  ("index", Json.Number "1");
                  ("embedding", Json.Array [ Json.Number "3"; Json.Number "4" ]);
                ];
              Json.Object
                [
                  ("index", Json.Number "0");
                  ("embedding", Json.Array [ Json.Number "1"; Json.Number "2" ]);
                ];
            ] );
        ( "usage",
          Json.Object
            [
              ("prompt_tokens", Json.Number "5");
              ("total_tokens", Json.Number "5");
            ] );
      ]
  in
  (match M.decode_openai_embeddings resp with
   | Ok r ->
       check "embeddings sorted by index"
         (r.embeddings = [ [ 1.; 2. ]; [ 3.; 4. ] ]);
       check "embeddings usage" (r.input_tokens = Some 5.)
   | Error _ -> check "embeddings decode" false);
  (* base64 float32: 1.0 = 00 00 80 3f -> AACAPw== *)
  let resp =
    Json.Object
      [
        ( "data",
          Json.Array
            [
              Json.Object
                [ ("index", Json.Number "0"); ("embedding", Json.String "AACAPw==") ];
            ] );
      ]
  in
  (match M.decode_openai_embeddings resp with
   | Ok r -> check "embeddings base64" (r.embeddings = [ [ 1. ] ])
   | Error _ -> check "embeddings base64" false);
  let resp =
    Json.Object
      [
        ( "data",
          Json.Array
            [
              Json.Object
                [ ("index", Json.Number "0"); ("embedding", Json.String "AAA=") ];
            ] );
      ]
  in
  (match M.decode_openai_embeddings resp with
   | Error e ->
       check "embeddings base64 length"
         (e.message
         = "OpenAI Embeddings returned an invalid base64 embedding: byte \
            length 2 is not a multiple of 4")
   | Ok _ -> check "embeddings base64 length" false);
  (match
     M.decode_google_embeddings
       (Json.Object
          [
            ( "embeddings",
              Json.Array
                [
                  Json.Object
                    [ ("values", Json.Array [ Json.Number "0.5" ]) ];
                ] );
          ])
   with
   | Ok r -> check "google embeddings" (r.embeddings = [ [ 0.5 ] ])
   | Error _ -> check "google embeddings" false);

  (* decisions: decision.test.ts shapes *)
  let questions =
    [
      M.Predicate
        {
          name = "is_spam";
          instructions = "Is this spam?";
          criteria_true = Some "unsolicited bulk mail";
          criteria_false = None;
        };
      M.Choice
        {
          name = "sentiment";
          instructions = "Sentiment?";
          choices = [ ("positive", None); ("negative", Some "bad") ];
        };
    ]
  in
  let body =
    M.openai_decisions_body ~model:"jev-1"
      ~input:[ M.Text_part "hello"; M.Json_part (Json.Object [ ("a", Json.Number "1") ]);
               M.Json_part (Json.Number "42") ]
      ~questions ()
  in
  let body_text = Json.to_string body in
  check "predicate criteria appended"
    (let needle = "True means: unsolicited bulk mail" in
     let rec find i =
       i + String.length needle <= String.length body_text
       && (String.sub body_text i (String.length needle) = needle
          || find (i + 1))
     in
     find 0);
  check "choice empty description"
    (let needle = "\"description\":\"\"" in
     let rec find i =
       i + String.length needle <= String.length body_text
       && (String.sub body_text i (String.length needle) = needle
          || find (i + 1))
     in
     find 0);
  check "json part object input_json"
    (let needle = "\"type\":\"input_json\"" in
     let rec find i =
       i + String.length needle <= String.length body_text
       && (String.sub body_text i (String.length needle) = needle
          || find (i + 1))
     in
     find 0);
  let resp =
    Json.Object
      [
        ("model", Json.String "jev-1");
        ( "answers",
          Json.Array
            [
              Json.Object
                [
                  ("type", Json.String "choice");
                  ("name", Json.String "sentiment");
                  ("choice", Json.String "positive");
                  ( "probabilities",
                    Json.Array
                      [
                        Json.Object
                          [
                            ("value", Json.String "positive");
                            ("probability", Json.Number "0.9");
                          ];
                      ] );
                  ("confidence", Json.Number "0.9");
                ];
              Json.Object
                [
                  ("type", Json.String "predicate");
                  ("name", Json.String "is_spam");
                  ("probability", Json.Number "0.1");
                ];
            ] );
      ]
  in
  (match
     M.decode_decisions
       (Option.get (M.find_route "openai-decisions"))
       ~questions resp
   with
   | Ok answers ->
       check "answers reordered to questions"
         (List.map M.answer_name answers = [ "is_spam"; "sentiment" ])
   | Error _ -> check "decisions decode" false);
  (match
     M.decode_decisions
       (Option.get (M.find_route "openai-decisions"))
       ~questions
       (Json.Object
          [
            ( "answers",
              Json.Array
                [
                  Json.Object
                    [
                      ("type", Json.String "refusal");
                      ("name", Json.String "is_spam");
                      ("message", Json.String "no");
                    ];
                ] );
          ])
   with
   | Ok [ M.Refusal_answer { name = "is_spam"; message = Some "no" } ] -> ()
   | _ -> check "refusal answer" false);
  (* cloudflare envelope unwrap, both shapes *)
  check "cloudflare unwrap direct"
    (M.cloudflare_decisions_unwrap
       (Json.Object
          [ ("result", Json.Object [ ("answers", Json.Array []) ]) ])
    <> None);
  check "cloudflare unwrap completed"
    (M.cloudflare_decisions_unwrap
       (Json.Object
          [
            ( "result",
              Json.Object
                [
                  ("state", Json.String "Completed");
                  ( "result",
                    Json.Object [ ("answers", Json.Array []) ] );
                ] );
          ])
    <> None);

  print_endline "test_provider_media ok"
