(* Ported from opencode packages/ai/test/realtime.test.ts (4 cases:
   four engines, unsupported transports, custom baseURL/headers,
   keyless/direct auth) and speech.test.ts (describe/unsupported/
   timestamps/stream classification/speed/usage headers/ElevenLabs
   records), read as text only. Realtime runs Generate_ops
   .realtime_connect against a mock transport; speech runs the
   Ai_speech pure layer wired into generate_speech pre-flight. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let j s = Json.parse_exn s
let eq name a b = check name (Json.equal a b)
module S = Ai_speech
module SM = Server_media

let engine id = List.find (fun e -> e.SM.engine_id = id) SM.voice_engines

let requests = ref []

let mock_http (req : Provider_transport.request) =
  requests := req :: !requests;
  let respond body = Ok ({ Provider_transport.status = 200; headers = [] }, body) in
  match req.url with
  | "https://api.openai.com/v1/live/sessions" ->
      respond
        {|{"session":{"id":"s1"},"transport":{"sdp":"v=0\r\no=live-answer\r\n"}}|}
  | "https://api.openai.com/v1/realtime/calls?dcid=4" ->
      respond "v=0\r\no=rtc-answer\r\n"
  | "https://api.openai.com/v1/realtime/client_secrets" ->
      respond {|{"value":"ek_1","expires_at":1760000060}|}
  | "https://api.x.ai/v1/realtime/client_secrets" ->
      respond {|{"value":"ek_2","expires_at":1760000120}|}
  | "https://generativelanguage.googleapis.com/v1beta/auth_tokens" ->
      respond {|{"name":"auth_tokens/ek_3"}|}
  | "https://litellm.example.com/v1/realtime/client_secrets" ->
      respond {|{"value":"ek_litellm","expires_at":1760000060}|}
  | "http://127.0.0.1:8000/v1/realtime/calls" ->
      respond "v=0\r\no=local-answer\r\n"
  | "https://proxy.example.com/xai/v1/realtime/client_secrets" ->
      respond {|{"value":"ek_xai_proxy","expires_at":1760000120}|}
  | "https://proxy.example.com/gemini/v1beta/auth_tokens" ->
      respond {|{"name":"auth_tokens/ek_gemini_proxy"}|}
  | other -> failwith ("unexpected url " ^ other)

let env =
  Generate_ops.make_env ~catalog:[]
    ~credentials:(Credential.create_store ()) ~http:mock_http
    ~text_generate:(fun ~prompt:_ ~model:_ -> Ok "")
    ~now_ms:(fun () -> 1760000000000) ()

let connect ~engine_id ~model ?session ~transport ?secret ?base_url
    ?(headers = []) ?(auth = "ephemeral") () =
  Generate_ops.realtime_connect env ~engine:(engine engine_id) ~model ~session
    ~transport ~secret ~base_url ~headers ~auth

let ok name = function Ok v -> v | Error _ -> failwith ("FAIL ok: " ^ name)

let () =
  (* --- realtime: four engines --- *)
  eq "live webrtc"
    (ok "live"
       (connect ~engine_id:"openai-live" ~model:"gpt-live-1"
          ~session:(j {|{"instructions":"Be concise.","voice":"marin"}|})
          ~transport:(j {|{"type":"webrtc","sdp":"v=0\r\no=offer\r\n","dcid":4}|})
          ~secret:"live-key" ()))
    (j {|{"type":"webrtc","sdp":"v=0\r\no=live-answer\r\n"}|});
  eq "live body"
    (j (List.hd !requests).body)
    (j
       {|{"session":{"instructions":"Be concise.","voice":"marin","model":"gpt-live-1"},"transport":{"type":"webrtc","sdp":"v=0\r\no=offer\r\n","dcid":4}}|});
  eq "rtc webrtc"
    (ok "rtc"
       (connect ~engine_id:"openai-realtime" ~model:"gpt-realtime-2.1"
          ~session:(j {|{"type":"realtime","instructions":"Brief."}|})
          ~transport:(j {|{"type":"webrtc","sdp":"v=0\r\no=offer\r\n","dcid":4}|})
          ~secret:"rtc-key" ()))
    (j {|{"type":"webrtc","sdp":"v=0\r\no=rtc-answer\r\n"}|});
  check "rtc multipart sdp"
    (let body = (List.hd !requests).body in
     String.length body > 0
     && (try
           ignore (Str.search_forward (Str.regexp_string "o=offer") body 0);
           true
         with Not_found -> false));
  eq "rtc websocket"
    (ok "rtc ws"
       (connect ~engine_id:"openai-realtime" ~model:"gpt-realtime-2.1"
          ~session:(j {|{"type":"realtime","instructions":"Brief."}|})
          ~transport:(j {|{"type":"websocket"}|}) ~secret:"rtc-key" ()))
    (j
       {|{"type":"websocket","url":"wss://api.openai.com/v1/realtime?model=gpt-realtime-2.1","token":"ek_1","expiresAt":1760000060}|});
  eq "rtc secret body"
    (j (List.hd !requests).body)
    (j
       {|{"expires_after":{"anchor":"created_at","seconds":60},"session":{"type":"realtime","instructions":"Brief.","model":"gpt-realtime-2.1"}}|});
  eq "xai websocket"
    (ok "xai"
       (connect ~engine_id:"xai-realtime" ~model:"grok-voice-3.0"
          ~session:(j {|{"voice":"ara"}|})
          ~transport:(j {|{"type":"websocket"}|}) ~secret:"xai-key" ()))
    (j
       {|{"type":"websocket","url":"wss://api.x.ai/v1/realtime?model=grok-voice-3.0","token":"ek_2","expiresAt":1760000120}|});
  eq "xai body" (j (List.hd !requests).body)
    (j {|{"expires_after":{"seconds":60}}|});
  eq "gemini websocket"
    (ok "gemini"
       (connect ~engine_id:"gemini-live" ~model:"gemini-3.8-live"
          ~session:
            (j
               {|{"generationConfig":{"responseModalities":["AUDIO"]},"systemInstruction":{"parts":[{"text":"Brief."}]}}|})
          ~transport:(j {|{"type":"websocket"}|}) ~secret:"gemini-key" ()))
    (j
       {|{"type":"websocket","url":"wss://generativelanguage.googleapis.com/ws/google.ai.generativelanguage.v1beta.GenerativeService.BidiGenerateContentConstrained","token":"auth_tokens/ek_3","expiresAt":1760000060}|});
  eq "gemini body"
    (j (List.hd !requests).body)
    (j
       {|{"uses":1,"expireTime":"2025-10-09T09:23:20.000Z","newSessionExpireTime":"2025-10-09T08:54:20.000Z","bidiGenerateContentSetup":{"generationConfig":{"responseModalities":["AUDIO"]},"systemInstruction":{"parts":[{"text":"Brief."}]},"model":"models/gemini-3.8-live"}}|});
  (* unsupported transports rejected before network *)
  let before = List.length !requests in
  List.iter
    (fun (engine_id, model, transport) ->
      match
        connect ~engine_id ~model ~transport ~secret:"k" ()
      with
      | Error (SM.Invalid_request _) -> ()
      | _ -> failwith ("FAIL unsupported " ^ engine_id))
    [
      ("openai-live", "gpt-live-1", j {|{"type":"websocket"}|});
      ("xai-realtime", "grok-voice-3.0", j {|{"type":"webrtc","sdp":"v=0"}|});
      ("gemini-live", "gemini-3.8-live", j {|{"type":"webrtc","sdp":"v=0"}|});
    ];
  check "no network on unsupported" (List.length !requests = before);
  (* custom baseURL + headers *)
  eq "litellm ws"
    (ok "litellm"
       (connect ~engine_id:"openai-realtime" ~model:"vertex-gemini-live"
          ~session:(j {|{"type":"realtime","instructions":"Brief."}|})
          ~transport:(j {|{"type":"websocket"}|}) ~secret:"proxy-key"
          ~base_url:"https://litellm.example.com/v1/"
          ~headers:[ ("x-tenant", "acme") ] ()))
    (j
       {|{"type":"websocket","url":"wss://litellm.example.com/v1/realtime?model=vertex-gemini-live","token":"ek_litellm","expiresAt":1760000060}|});
  check "tenant header"
    (List.mem ("x-tenant", "acme") (List.hd !requests).headers);
  eq "local rtc keyless"
    (ok "local"
       (connect ~engine_id:"openai-realtime" ~model:"local-rtc"
          ~transport:(j {|{"type":"webrtc","sdp":"v=0\r\no=offer\r\n"}|})
          ~base_url:"http://127.0.0.1:8000/v1/"
          ~headers:[ ("x-local", "1") ] ()))
    (j {|{"type":"webrtc","sdp":"v=0\r\no=local-answer\r\n"}|});
  eq "xai proxy"
    (ok "xai proxy"
       (connect ~engine_id:"xai-realtime" ~model:"grok-proxy"
          ~transport:(j {|{"type":"websocket"}|}) ~secret:"xai-proxy-key"
          ~base_url:"https://proxy.example.com/xai/v1"
          ~headers:[ ("x-route", "xai") ] ()))
    (j
       {|{"type":"websocket","url":"wss://proxy.example.com/xai/v1/realtime?model=grok-proxy","token":"ek_xai_proxy","expiresAt":1760000120}|});
  eq "gemini proxy"
    (ok "gemini proxy"
       (connect ~engine_id:"gemini-live" ~model:"gemini-3.8-live"
          ~transport:(j {|{"type":"websocket"}|})
          ~secret:"gemini-proxy-key"
          ~base_url:"https://proxy.example.com/gemini/v1beta/"
          ~headers:[ ("x-route", "gemini") ] ()))
    (j
       {|{"type":"websocket","url":"wss://proxy.example.com/gemini/ws/google.ai.generativelanguage.v1beta.GenerativeService.BidiGenerateContentConstrained","token":"auth_tokens/ek_gemini_proxy","expiresAt":1760000060}|});
  (* keyless / direct auth, no client_secrets call *)
  let before = List.length !requests in
  eq "keyless ws"
    (ok "keyless"
       (connect ~engine_id:"openai-realtime"
          ~model:"mistralai/Voxtral-Mini-4B-Realtime-2602"
          ~transport:(j {|{"type":"websocket"}|})
          ~base_url:"http://127.0.0.1:8000/v1/" ~auth:"none" ()))
    (j
       {|{"type":"websocket","url":"ws://127.0.0.1:8000/v1/realtime?model=mistralai%2FVoxtral-Mini-4B-Realtime-2602","token":"","expiresAt":1760003600}|});
  eq "direct ws"
    (ok "direct"
       (connect ~engine_id:"openai-realtime" ~model:"vertex-gemini-live"
          ~transport:(j {|{"type":"websocket"}|}) ~secret:"direct-key"
          ~base_url:"https://litellm.example.com/v1" ~auth:"direct" ()))
    (j
       {|{"type":"websocket","url":"wss://litellm.example.com/v1/realtime?model=vertex-gemini-live","token":"direct-key","expiresAt":1760003600}|});
  eq "gemini keyless"
    (ok "gemini keyless"
       (connect ~engine_id:"gemini-live" ~model:"gemini-3.8-live"
          ~transport:(j {|{"type":"websocket"}|})
          ~base_url:"http://127.0.0.1:9000/v1beta" ~auth:"none" ()))
    (j
       {|{"type":"websocket","url":"ws://127.0.0.1:9000/ws/google.ai.generativelanguage.v1beta.GenerativeService.BidiGenerateContent","token":"","expiresAt":1760003600}|});
  (match
     connect ~engine_id:"openai-realtime" ~model:"vertex-gemini-live"
       ~transport:(j {|{"type":"websocket"}|})
       ~base_url:"https://litellm.example.com/v1" ~auth:"direct" ()
   with
   | Error (SM.Invalid_request _) -> ()
   | _ -> failwith "FAIL direct missing key");
  check "direct/keyless no http" (List.length !requests = before);
  (* --- speech describe --- *)
  let g = S.describe_google ~mime_type:(Some "audio/wav") in
  check "google wav" (g.media_type = "audio/wav"
    && (Option.get g.info).format = "wav"
    && (Option.get g.info).encoding = None);
  let pcm = S.describe_openai ~format:(Some "mp3") ~native_format:(Some "pcm") in
  check "openai pcm"
    (pcm.media_type = "audio/pcm"
    && (Option.get pcm.info).encoding = Some "pcm_s16le"
    && (Option.get pcm.info).sample_rate = Some 24000
    && (Option.get pcm.info).channels = Some 1);
  let wav = S.describe_openai ~format:None ~native_format:(Some "wav") in
  check "openai wav" (wav.media_type = "audio/wav");
  let dg = S.describe_deepgram ~encoding:(Some "mulaw") ~container:None ~sample_rate:None in
  check "deepgram wav container" (dg.media_type = "audio/wav");
  let dg2 =
    S.describe_deepgram ~encoding:(Some "mulaw") ~container:(Some "none")
      ~sample_rate:(Some 16000)
  in
  check "deepgram mulaw raw"
    ((Option.get dg2.info).encoding = Some "pcm_mulaw"
    && (Option.get dg2.info).sample_rate = Some 16000);
  let dg3 =
    S.describe_deepgram ~encoding:(Some "alaw") ~container:(Some "none")
      ~sample_rate:None
  in
  check "deepgram alaw default rate"
    ((Option.get dg3.info).encoding = Some "pcm_alaw"
    && (Option.get dg3.info).sample_rate = Some 8000);
  (* unsupported matrix *)
  let unsup route model format timestamps instructions voice stream =
    Option.map
      (fun u -> (u.S.operation, u.provider, u.route))
      (S.check_unsupported ~route ~model ~format ~timestamps ~instructions
         ~voice ~stream)
  in
  check "unsup matrix"
    ([
       unsup "openai-speech" "gpt-4o-mini-tts" None true None None false;
       unsup "openai-speech" "gpt-4o-mini-tts" (Some "ogg") false None None false;
       unsup "google-speech" "gemini-2.5-flash-preview-tts" (Some "mp3") false None None false;
       unsup "google-speech" "gemini-2.5-flash-preview-tts" None false (Some "Warm.") None false;
       unsup "elevenlabs-speech" "eleven_flash_v2_5" (Some "wav") false None (Some "v") true;
       unsup "cartesia-speech" "sonic-3" (Some "mp3") false None (Some "v") true;
       unsup "deepgram-speech" "aura-2-thalia-en" None false None (Some "thalia") false;
     ]
    = [
        Some ("media.timestamps", "openai", "openai-speech");
        Some ("media.format", "openai", "openai-speech");
        Some ("media.format", "google", "google-speech");
        Some ("media.instructions", "google", "google-speech");
        Some ("media.format", "elevenlabs", "elevenlabs-speech");
        Some ("media.format", "cartesia", "cartesia-speech");
        Some ("media.voice", "deepgram", "deepgram-speech");
      ]);
  check "gemini38 pcm rejected"
    (unsup "google-speech" "gemini-3.8-flash-tts" (Some "pcm") false None None false
     <> None
    && unsup "google-speech" "gemini-3.8-flash-lite-tts" (Some "pcm") false None None false
       <> None);
  check "timestamps false ok"
    (unsup "openai-speech" "m" None false None None false = None
    && unsup "google-speech" "gemini-2.5-flash-preview-tts" None false None None false = None
    && unsup "deepgram-speech" "m" None false None None false = None);
  (* speed *)
  List.iter
    (fun speed -> check "bad speed" (not (S.valid_speed (Some speed))))
    [ 0.; -0.5; Float.nan; Float.infinity; Float.neg_infinity ];
  check "good speed" (S.valid_speed (Some 1.5) && S.valid_speed None);
  (* usage headers *)
  List.iter
    (fun h -> check "bad usage" (S.parse_usage_header (Some h) = None))
    [ ""; "   "; "-5"; "NaN"; "Infinity" ];
  check "good usage" (S.parse_usage_header (Some " 12 ") = Some 12.);
  (* stream classification *)
  check "invalid frame"
    (match S.classify_openai_frame {|{"type":"speech.audio.delta","audio":"not base64!"}|} with
     | Some (S.Invalid_output _) -> true
     | _ -> false);
  check "unknown event ignored"
    (S.classify_openai_frame {|{"type":"speech.audio.future","value":1}|} = None
    && S.classify_openai_frame {|{"type":"speech.audio.delta","audio":"AQI="}|} = None);
  check "cartesia error"
    (match
       S.classify_cartesia_frame
         {|{"type":"error","done":true,"status_code":400,"title":"Invalid model","message":"Nope"}|}
     with
     | Some (S.Invalid_request msg) ->
         msg = "Cartesia stream failed (Invalid model): Nope"
     | _ -> false);
  check "google blocked"
    (match S.classify_google_body {|{"promptFeedback":{"blockReason":"PROHIBITED_CONTENT"}}|} with
     | Some (S.Content_filter _) -> true
     | _ -> false);
  (* ElevenLabs records split across chunks *)
  let record bytes ch start =
    Printf.sprintf
      {|{"audio_base64":"%s","alignment":{"characters":["%s"],"character_start_times_seconds":[%g],"character_end_times_seconds":[%g]}}|}
      bytes ch start (start +. 0.1)
  in
  let first = record "AQI=" "H" 0. in
  let second = record "Aw==" "i" 0.1 in
  let records =
    S.records_of_chunks
      [ first ^ "\n" ^ String.sub second 0 10;
        String.sub second 10 (String.length second - 10) ^ "\n" ]
  in
  check "eleven events"
    (S.event_types_of_records records
    = [ "audio-delta"; "timestamps"; "audio-delta"; "timestamps"; "finish" ]);
  check "eleven items"
    (List.concat_map (fun r -> r.S.items) records
    = [
        { S.text = "H"; start_seconds = 0.; end_seconds = 0.1 };
        { S.text = "i"; start_seconds = 0.1; end_seconds = 0.2 };
      ]);
  print_endline "test_ut_ai16 ok"
