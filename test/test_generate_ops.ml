(* Generate / voice real ops: catalog resolution, credentials,
   media execution over a mock transport, Realtime.connect
   negotiation. No network. *)

open Ocaml_opencode_lib

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let assert_true name value =
  if not value then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let model ?(package = None) ?(settings = None) ?(body = None)
    ?(capabilities =
      {
        Models_catalog.tools = true;
        input = [ "text"; "audio" ];
        output = [ "text"; "audio" ];
        temperature = None;
          reasoning_updates = None;
          tools_async = None;
      reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
      }) ~provider ~id ~type_ () : Models_catalog.model_info =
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
    headers = None;
    body;
    capabilities;
    variants = [];
    released = 1_700_000_000_000.;
    cost = [];
    status = "active";
    enabled = true;
    speed = None;
    promotion = None;
    limit_context = 0;
    limit_input = None;
    limit_output = 0;
  }

let snapshot provider env models : Models_catalog.snapshot =
  {
    provider =
      {
        (Models_catalog.empty_provider provider) with
        name = provider;
        package = "@opencode/ai/providers/" ^ provider;
      };
    models;
    environment = env;
  }

let catalog =
  [
    snapshot "openai" [ "OPENAI_API_KEY" ]
      [
        model ~provider:"openai" ~id:"gpt-test" ~type_:"chat" ();
        model ~provider:"openai" ~id:"img-1" ~type_:"image" ();
        model ~provider:"openai" ~id:"dec-1" ~type_:"decision" ();
        model ~provider:"openai" ~id:"tts-1" ~type_:"speech" ();
        model ~provider:"openai" ~id:"whisper-1" ~type_:"transcription" ();
        model ~provider:"openai" ~id:"gpt-realtime" ~type_:"realtime"
          ~package:(Some "realtime") ();
        model ~provider:"openai" ~id:"gpt-live" ~type_:"realtime"
          ~package:(Some "live") ();
      ];
    snapshot "xai" [ "XAI_API_KEY" ]
      [
        model ~provider:"xai" ~id:"vid-1" ~type_:"video" ();
        model ~provider:"xai" ~id:"grok-realtime" ~type_:"realtime"
          ~package:(Some "realtime") ();
      ];
    snapshot "google" [ "GEMINI_API_KEY" ]
      [
        model ~provider:"google" ~id:"gemini-live" ~type_:"realtime"
          ~package:(Some "bidi-generate-content") ();
      ];
    snapshot "local" []
      [
        model ~provider:"local" ~id:"local-voice" ~type_:"realtime"
          ~settings:
            (Some
               (Json.Object
                  [ ("baseURL", Json.String "http://localhost:9999/v1") ]))
          ~body:
            (Some
               (Json.Object
                  [
                    ( "realtime",
                      Json.Object
                        [
                          ("protocol", Json.String "openai-realtime");
                          ("auth", Json.String "none");
                        ] );
                  ]))
          ();
      ];
  ]

let requests = ref []

let mock_http (request : Provider_transport.request) =
  requests := request :: !requests;
  let url = request.url in
  let ok body =
    Ok ({ Provider_transport.status = 200; headers = [] }, body)
  in
  if contains url "/images/generations" then
    ok {|{"data":[{"b64_json":"aGVsbG8="}],"usage":{"input_tokens":3,"output_tokens":4}}|}
  else if contains url "/decisions" then
    ok
      {|{"answers":[{"type":"predicate","name":"ok","probability":0.9}],"usage":{"input_tokens":1,"output_tokens":2}}|}
  else if contains url "/audio/transcriptions" then
    ok {|{"text":"hello world","language":"en","duration":1.5}|}
  else if contains url "/audio/speech" then ok "FAKEAUDIO"
  else if contains url "/videos/generations" then
    ok {|{"request_id":"job-123"}|}
  else if contains url "/videos/job-123" then
    ok {|{"status":"completed","video":{"url":"https://cdn.example/v.mp4"}}|}
  else if contains url "/live/sessions" then
    ok {|{"transport":{"sdp":"v=0 live-answer"}}|}
  else if contains url "/realtime/calls" then ok "v=0 realtime-answer"
  else if contains url "/realtime/client_secrets" then
    ok {|{"value":"ek_test","expires_at":1893456000}|}
  else if contains url "/auth_tokens" then
    ok {|{"name":"auth_tokens/abc"}|}
  else
    Error
      (Provider_transport.make_error
         ~message:("unexpected url " ^ url) ~problem:"network" ())

let last_request () = List.hd !requests

let env_with ~getenv =
  let credentials = Credential.create_store () in
  Generate_ops.make_env ~catalog ~credentials ~getenv ~http:mock_http
    ~text_generate:(fun ~prompt ~model:_ -> Ok ("echo:" ^ prompt))
    ~now_ms:(fun () -> 1_800_000_000_000) ()

let payload text =
  match Json.parse text with Ok json -> json | Error _ -> assert false

let () =
  Random.init 42;
  let env =
    env_with ~getenv:(function
      | "OPENAI_API_KEY" -> Some "sk-openai"
      | "XAI_API_KEY" -> Some "sk-xai"
      | "GEMINI_API_KEY" -> Some "sk-google"
      | _ -> None)
  in
  let ops = Generate_ops.generate_ops env in
  (* text: resolution + runner seam *)
  (match
     ops.text ~prompt:"hi"
       ~model:(Some { Server_media.provider = "openai"; id = "gpt-test"; variant = None })
   with
   | Ok text -> assert_eq "text" "echo:hi" text
   | Error _ -> failwith "text failed");
  (match
     ops.text ~prompt:"hi"
       ~model:(Some { Server_media.provider = "openai"; id = "img-1"; variant = None })
   with
   | Error (Server_media.Unsupported_model { capability; message; _ }) ->
       assert_eq "unsupported capability" "chat" capability;
       assert_eq "unsupported message"
         "openai/img-1 is a image model, not a chat model" message
   | _ -> failwith "text unsupported expected");
  (match
     ops.text ~prompt:"hi"
       ~model:(Some { Server_media.provider = "openai"; id = "nope"; variant = None })
   with
   | Error (Server_media.Model_not_found { message; _ }) ->
       assert_eq "not found" "Model not found: openai/nope" message
   | _ -> failwith "text not-found expected");
  (* image *)
  requests := [];
  (match
     ops.image
       (payload
          {|{"model":{"providerID":"openai","id":"img-1"},"prompt":"a cat","aspect":"1:1"}|})
   with
   | Ok json ->
       let text = Json.to_string json in
       assert_true "image data" (contains text "aGVsbG8=");
       assert_true "image tokens" (contains text "\"input\":3");
       assert_true "image url"
         (contains (last_request ()).url "api.openai.com/v1/images/generations");
       assert_true "image auth"
         (match (last_request ()).auth with
          | Provider_transport.Api_key { key; _ } -> key = "sk-openai"
          | _ -> false)
   | Error _ -> failwith "image failed");
  (* decisions *)
  (match
     ops.decisions
       (payload
          {|{"model":{"providerID":"openai","id":"dec-1"},"input":[{"type":"text","text":"hi"}],"questions":[{"type":"predicate","name":"ok","instructions":"is it ok?"}]}|})
   with
   | Ok json ->
       assert_true "decisions answer"
         (contains (Json.to_string json) "\"probability\":0.9")
   | Error _ -> failwith "decisions failed");
  (* transcription multipart *)
  requests := [];
  (match
     ops.transcription
       (payload
          {|{"model":{"providerID":"openai","id":"whisper-1"},"audio":{"data":"aGVsbG8=","mime":"audio/mpeg"},"language":"en"}|})
   with
   | Ok json ->
       assert_true "transcription text"
         (contains (Json.to_string json) "hello world");
       let request = last_request () in
       assert_true "multipart content-type"
         (contains request.content_type "multipart/form-data");
       assert_true "multipart file" (contains request.body "hello");
       assert_true "multipart model" (contains request.body "whisper-1")
   | Error _ -> failwith "transcription failed");
  (* speech *)
  (match
     ops.speech
       (payload
          {|{"model":{"providerID":"openai","id":"tts-1"},"text":"hello","voice":"alloy"}|})
   with
   | Ok (mime, bytes) ->
       assert_eq "speech mime" "audio/mpeg" mime;
       assert_eq "speech bytes" "FAKEAUDIO" bytes
   | Error _ -> failwith "speech failed");
  (* video create + get *)
  let video_id =
    match
      ops.video_create
        (payload
           {|{"model":{"providerID":"xai","id":"vid-1"},"prompt":"a wave","duration":5,"aspect":"16:9"}|})
    with
    | Ok json -> (
        match Json.find "id" json with
        | Some (Json.String id) -> id
        | _ -> failwith "video id missing")
    | Error _ -> failwith "video create failed"
  in
  (match ops.video_get video_id with
   | Ok json ->
       let text = Json.to_string json in
       assert_true "video completed" (contains text "\"completed\"");
       assert_true "video url" (contains text "cdn.example/v.mp4")
   | Error _ -> failwith "video get failed");
  (match ops.video_get "vid_missing" with
   | Error (Server_media.Video_not_found { message; _ }) ->
       assert_eq "video not found" "Video not found: vid_missing" message
   | _ -> failwith "video not-found expected");
  (* credentials unavailable *)
  let bare = env_with ~getenv:(fun _ -> None) in
  let bare_ops = Generate_ops.generate_ops bare in
  (match
     bare_ops.image
       (payload
          {|{"model":{"providerID":"openai","id":"img-1"},"prompt":"x"}|})
   with
   | Error (Server_media.Unavailable { message; _ }) ->
       assert_eq "credentials unavailable"
         "Generation credentials are unavailable" message
   | _ -> failwith "credentials unavailable expected");
  (* voice offered + connect *)
  let voice = Generate_ops.voice_ops env in
  let models = voice.models () in
  let ids = List.map (fun (m : Server_media.voice_model) -> m.model) models in
  assert_true "voice live listed" (List.mem "gpt-live" ids);
  assert_true "voice realtime listed" (List.mem "gpt-realtime" ids);
  assert_true "voice xai listed" (List.mem "grok-realtime" ids);
  assert_true "voice gemini listed" (List.mem "gemini-live" ids);
  assert_true "voice custom first" (List.hd ids = "local/local-voice");
  let offer id =
    List.find (fun (m : Server_media.voice_model) -> m.model = id) models
  in
  assert_true "live available" (offer "gpt-live").available;
  assert_true "custom available" (offer "local/local-voice").available;
  (* live webrtc *)
  requests := [];
  (match
     voice.connect (offer "gpt-live") ~session:None
       ~transport:
         (payload {|{"type":"webrtc","sdp":"v=0 offer"}|})
   with
   | Ok json ->
       assert_true "live sdp" (contains (Json.to_string json) "live-answer");
       assert_true "live url" (contains (last_request ()).url "/live/sessions");
       assert_true "live body model"
         (contains (last_request ()).body "gpt-live")
   | Error _ -> failwith "live connect failed");
  (* realtime webrtc form *)
  requests := [];
  (match
     voice.connect (offer "gpt-realtime") ~session:None
       ~transport:(payload {|{"type":"webrtc","sdp":"v=0 offer","dcid":7}|})
   with
   | Ok json ->
       assert_true "realtime sdp"
         (contains (Json.to_string json) "realtime-answer");
       let request = last_request () in
       assert_true "realtime calls url"
         (contains request.url "/realtime/calls?dcid=7");
       assert_true "realtime form sdp" (contains request.body "v=0 offer");
       assert_true "realtime form session"
         (contains request.body "gpt-realtime")
   | Error _ -> failwith "realtime webrtc failed");
  (* realtime websocket client secret *)
  requests := [];
  (match
     voice.connect (offer "gpt-realtime") ~session:None
       ~transport:(payload {|{"type":"websocket"}|})
   with
   | Ok json ->
       let text = Json.to_string json in
       assert_true "ws token" (contains text "ek_test");
       assert_true "ws url"
         (contains text "wss://api.openai.com/v1/realtime?model=gpt-realtime");
       assert_true "client secret body"
         (contains (last_request ()).body "created_at")
   | Error _ -> failwith "realtime websocket failed");
  (* xai websocket *)
  (match
     voice.connect (offer "grok-realtime") ~session:None
       ~transport:(payload {|{"type":"websocket"}|})
   with
   | Ok json ->
       assert_true "xai ws url"
         (contains (Json.to_string json) "wss://api.x.ai/v1/realtime")
   | Error _ -> failwith "xai connect failed");
  (* gemini auth token *)
  requests := [];
  (match
     voice.connect (offer "gemini-live") ~session:None
       ~transport:(payload {|{"type":"websocket"}|})
   with
   | Ok json ->
       let text = Json.to_string json in
       assert_true "gemini token" (contains text "auth_tokens/abc");
       assert_true "gemini constrained url"
         (contains text "BidiGenerateContentConstrained");
       let request = last_request () in
       assert_true "gemini auth header"
         (match request.auth with
          | Provider_transport.Api_key { header; key; _ } ->
              header = "x-goog-api-key" && key = "sk-google"
          | _ -> false);
       assert_true "gemini setup model"
         (contains request.body "models/gemini-live")
   | Error _ -> failwith "gemini connect failed");
  (* custom keyless direct websocket: no HTTP *)
  requests := [];
  (match
     voice.connect (offer "local/local-voice") ~session:None
       ~transport:(payload {|{"type":"websocket"}|})
   with
   | Ok json ->
       let text = Json.to_string json in
       assert_true "local ws url"
         (contains text "ws://localhost:9999/v1/realtime?model=local-voice");
       assert_true "local no http" (!requests = [])
   | Error _ -> failwith "local connect failed");
  (* missing key wording *)
  let bare_voice = Generate_ops.voice_ops bare in
  let bare_models = bare_voice.models () in
  let bare_offer id =
    List.find (fun (m : Server_media.voice_model) -> m.model = id) bare_models
  in
  assert_true "bare live listed unavailable"
    (not (bare_offer "gpt-live").available);
  (match
     bare_voice.connect (bare_offer "gpt-live") ~session:None
       ~transport:(payload {|{"type":"webrtc","sdp":"v=0"}|})
   with
   | Error (Server_media.Unavailable { message; _ }) ->
       assert_eq "missing live key" Server_media.missing_live_key_message
         message
   | _ -> failwith "missing live key expected");
  (match
     bare_voice.connect (bare_offer "grok-realtime") ~session:None
       ~transport:(payload {|{"type":"websocket"}|})
   with
   | Error (Server_media.Unavailable { message; _ }) ->
       assert_eq "missing xai key"
         (Server_media.missing_key_message "xai") message
   | _ -> failwith "missing xai key expected");
  print_endline "test_generate_ops ok"
