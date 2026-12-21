(* Oracle for the generate_ops SLA port: the real
   lib/generate_ops.ml compiled verbatim against scripted
   dependency faces (oracle_src/). Each case builds a fresh
   env (catalog/credentials/getenv/http/text/now queues),
   prints "case.<name>", the rendered result, then drains
   the host log as "log.<line>". The SLA harness mirrors
   the same cases against its world table. *)
module G = Generate_ops
module SM = Server_media
module MC = Models_catalog

let case name = Printf.printf "case.%s\n" name
let drain () =
  List.iter (fun line -> Printf.printf "log.%s\n" line) (Host_log.drain ())

let render_error = function
  | SM.Model_not_found r ->
      Printf.sprintf "err model_not_found provider=%s model=%s message=%s"
        r.provider r.model r.message
  | SM.Unsupported_model r ->
      Printf.sprintf
        "err unsupported provider=%s model=%s capability=%s message=%s"
        r.provider r.model r.capability r.message
  | SM.Invalid_request r ->
      Printf.sprintf "err invalid message=%s field=%s" r.message
        (Host_log.opt r.field)
  | SM.Provider_request r ->
      Printf.sprintf
        "err provider provider=%s reason=%s message=%s status=%s retry=%s"
        r.provider r.reason r.message (Host_log.opt_int r.status)
        (Host_log.opt_int r.retry_after_ms)
  | SM.Unavailable r ->
      Printf.sprintf "err unavailable message=%s service=%s" r.message
        (Host_log.opt r.service)
  | SM.Video_not_found r ->
      Printf.sprintf "err video_not_found id=%s message=%s" r.id r.message

let show_json = function
  | Ok json -> Printf.printf "result.ok %s\n" (Json.to_string json)
  | Error e -> Printf.printf "result.%s\n" (render_error e)

let show_speech = function
  | Ok (mime, bytes) ->
      Printf.printf "result.ok mime=%s bytes=%s\n" mime
        (Host_log.escape bytes)
  | Error e -> Printf.printf "result.%s\n" (render_error e)

let show_text = function
  | Ok text -> Printf.printf "result.ok %s\n" (Host_log.escape text)
  | Error e -> Printf.printf "result.%s\n" (render_error e)

let show_download = function
  | Ok ((info : Provider_transport.response_info), bytes) ->
      Printf.printf "result.ok status=%d headers=[%s] body=%s\n" info.status
        (Host_log.pairs info.headers) (Host_log.escape bytes)
  | Error e -> Printf.printf "result.%s\n" (render_error e)

let show_opt_json = function
  | Some json -> Printf.printf "result.ok %s\n" (Json.to_string json)
  | None -> Printf.printf "result.none\n"

let show_opt_str = function
  | Some value -> Printf.printf "result.ok %s\n" (Host_log.escape value)
  | None -> Printf.printf "result.none\n"

(* ---------- catalog builders ---------- *)

let caps ?(tools = false) ?(output = []) () : MC.capabilities =
  { tools; input = []; output; temperature = None;
    reasoning_updates = None; reasoning_block_binding = None;
    tools_async = None; tools_freeform = None; tools_updates = [];
    system_updates = None }

let model ?model_id ?package ?settings ?headers ?body ?(variants = [])
    ?(released = 0.0) ?(status = "active") ?(enabled = true)
    ?(tools = false) ?(output = []) ~provider ~type_ id : MC.model_info =
  { id; model_id = Option.value model_id ~default:id; provider_id = provider;
    canonical = None; type_; family = None; name = id ^ " name"; package;
    settings; headers; body; capabilities = caps ~tools ~output ();
    variants; released; cost = []; status; enabled; speed = None;
    promotion = None; limit_context = 0; limit_input = None;
    limit_output = 0 }

let snapshot ?settings ?headers ?body ?(environment = []) provider models :
    MC.snapshot =
  { provider =
      { id = provider; canonical = None; integration_id = None;
        name = provider; activation = MC.Auto;
        package = "@ai-sdk/" ^ provider; settings; headers; body;
        identity = None };
    models; environment }

let json_of text =
  match Json.parse text with Ok j -> j | Error _ -> Json.Null

let settings_of text = Some (json_of text)

let catalog : MC.catalog =
  [ snapshot "openai"
      [ model ~provider:"openai" ~type_:"chat" "gpt-x";
        model ~provider:"openai" ~type_:"image"
          ~variants:[ { MC.id = "fast"; settings = None; headers = None;
                        body = None } ]
          "img1";
        model ~provider:"openai" ~type_:"speech" "tts-1";
        model ~provider:"openai" ~type_:"speech" "tts-plain";
        model ~provider:"openai" ~type_:"speech" "gpt-4o-mini-tts";
        model ~provider:"openai" ~type_:"transcription" "whisper-1";
        model ~provider:"openai" ~type_:"decision" "dec1";
        model ~provider:"openai" ~type_:"embedding" "emb1";
        model ~provider:"openai" ~type_:"realtime" ~package:"realtime"
          ~tools:true ~output:[ "audio" ] ~released:10.0 "rt1";
        model ~provider:"openai" ~type_:"realtime" ~package:"live"
          ~tools:true ~output:[ "audio" ] ~released:9.0 "live1" ];
    snapshot "google"
      [ model ~provider:"google" ~type_:"image"
          ~package:"interactions-images" "gimg";
        model ~provider:"google" ~type_:"image" "gimg2";
        model ~provider:"google" ~type_:"speech" "gsp";
        model ~provider:"google" ~type_:"transcription"
          ~model_id:"gemini-transcribe" "gtr";
        model ~provider:"google" ~type_:"embedding" "gemb";
        model ~provider:"google" ~type_:"video" "gvid";
        model ~provider:"google" ~type_:"chat" "gchat";
        model ~provider:"google" ~type_:"realtime"
          ~package:"bidi-generate-content" ~tools:true
          ~output:[ "audio" ] ~released:8.0 "gemini-rt" ];
    snapshot "xai"
      [ model ~provider:"xai" ~type_:"speech" "xsp";
        model ~provider:"xai" ~type_:"video" "xvid";
        model ~provider:"xai" ~type_:"realtime" ~package:"realtime"
          ~tools:true ~output:[ "audio" ] ~released:7.0 "xrt" ];
    snapshot "cartesia" [ model ~provider:"cartesia" ~type_:"speech" "csp" ];
    snapshot "elevenlabs"
      [ model ~provider:"elevenlabs" ~type_:"speech" "esp";
        model ~provider:"elevenlabs" ~type_:"transcription" "etr" ];
    snapshot "deepgram"
      [ model ~provider:"deepgram" ~type_:"transcription" "dtr";
        model ~provider:"deepgram" ~type_:"speech" "dsp" ];
    snapshot "assemblyai"
      [ model ~provider:"assemblyai" ~type_:"transcription" "atr" ];
    snapshot "typesafe-ai"
      [ model ~provider:"typesafe-ai" ~type_:"decision" "tdec" ];
    snapshot "cohere" [ model ~provider:"cohere" ~type_:"embedding" "cemb" ];
    snapshot "azure"
      [ model ~provider:"azure" ~type_:"embedding"
          ~settings:(json_of {|{"resourceName":"res1"}|}) "aemb";
        model ~provider:"azure" ~type_:"image"
          ~settings:(json_of
                       {|{"baseURL":"https://res1.openai.azure.com"}|})
          "aimg" ];
    snapshot "google-vertex"
      [ model ~provider:"google-vertex" ~type_:"embedding"
          ~settings:(json_of
                       {|{"project":"proj1","location":"us"}|})
          "vemb";
        model ~provider:"google-vertex" ~type_:"embedding"
          ~settings:(json_of
                       {|{"accessToken":"vtok","project":"proj1"}|})
          "vemb2" ];
    snapshot "cloudflare-workers-ai"
      [ model ~provider:"cloudflare-workers-ai" ~type_:"image"
          ~model_id:"@cf/black-forest-labs/flux-2-dev"
          ~settings:(json_of {|{"accountId":"acct1"}|})
          "cfimg" ];
    snapshot "minimax" [ model ~provider:"minimax" ~type_:"video" "mvid" ];
    snapshot "openrouter"
      [ model ~provider:"openrouter" ~type_:"video" "ovid";
        model ~provider:"openrouter" ~type_:"image" "oimg" ];
    snapshot "opencode"
      [ model ~provider:"opencode" ~type_:"chat"
          ~settings:(json_of {|{"baseURL":"https://oc.example/v1"}|})
          "occhat";
        model ~provider:"opencode" ~type_:"realtime" ~package:"live"
          ~tools:true ~output:[ "audio" ] ~released:6.0 "live1";
        model ~provider:"opencode" ~type_:"realtime" ~model_id:"live1"
          ~package:"other" ~tools:true ~output:[ "audio" ] "oc-live" ];
    snapshot "acme"
      [ model ~provider:"acme" ~type_:"image"
          ~package:"@ai-sdk/openai-compatible"
          ~settings:(json_of {|{"baseURL":"https://acme.example/v1"}|})
          "acme-img";
        model ~provider:"acme" ~type_:"embedding"
          ~package:"@ai-sdk/openai-compatible" "acme-emb";
        model ~provider:"acme" ~type_:"realtime" ~package:"custom"
          ~tools:true ~output:[ "audio" ]
          ~settings:(json_of
                       {|{"baseURL":"https://acme.example/v1","apiKey":"acme-key"}|})
          ~body:(json_of
                   {|{"realtime":{"protocol":"openai-realtime","auth":"direct","transports":["websocket"]}}|})
          "acme-rt" ];
    snapshot "local"
      [ model ~provider:"local" ~type_:"image" ~package:"openai-images"
          ~settings:(json_of
                       {|{"apiKey":false,"baseURL":"http://localhost:9/v1"}|})
          "limg" ] ]

let key_entry id integration key seq : Credential.entry * int =
  ( { id; integration_id = integration; label = id; active = true;
      value = Credential.Key { key; metadata = None } },
    seq )

let oauth_entry id integration access metadata seq : Credential.entry * int =
  ( { id; integration_id = integration; label = id; active = true;
      value =
        Credential.OAuth
          { method_id = "oauth"; refresh = "refresh"; access;
            expires = 0; metadata } },
    seq )

let default_credentials =
  Credential.store_of
    [ key_entry "k-openai" "openai" "sk-openai" 1;
      key_entry "k-google" "google" "g-key" 1;
      key_entry "k-cartesia" "cartesia" "c-key" 1;
      key_entry "k-elevenlabs" "elevenlabs" "e-key" 1;
      key_entry "k-deepgram" "deepgram" "d-key" 1;
      key_entry "k-assemblyai" "assemblyai" "a-key" 1;
      key_entry "k-typesafe" "typesafe-ai" "t-key" 1;
      key_entry "k-cohere" "cohere" "co-key" 1;
      key_entry "k-azure" "azure" "az-key" 1;
      key_entry "k-vertex" "google-vertex" "v-key" 1;
      key_entry "k-cloudflare" "cloudflare-workers-ai" "cf-key" 1;
      key_entry "k-minimax" "minimax" "mm-key" 1;
      key_entry "k-openrouter" "openrouter" "or-key" 1;
      key_entry "k-acme" "acme" "acme-cred" 1;
      oauth_entry "k-opencode" "opencode" "oc-access"
        (Some [ ("orgId", Json.String "org-1") ]) 1 ]

(* ---------- scripted env ---------- *)

type http_outcome =
  (Provider_transport.response_info * string, Provider_transport.error)
  result

let http_queue : http_outcome list ref = ref []
let text_queue : (string, SM.gen_error) result list ref = ref []

let reset () =
  ignore (Host_log.drain ());
  http_queue := [];
  text_queue := [];
  Random.queue := [];
  Message.Identifier.ascending_queue := [];
  Message.Identifier.descending_queue := [];
  Session_runner.jitter_queue := [];
  Session_runner.now_queue := [];
  Session_runner.now_ms_value := 1700000000000;
  Unix.clock := 1000.0;
  Decision.queue := [];
  Embedding.queue := [];
  Embedding.vertex_queue := [];
  Video_generation.public_queue := [];
  Video_generation.load_queue := [];
  Video_generation.blob_queue := [];
  Video_generation.cancel_queue := [];
  Video_generation.tick_queue := [];
  Sqlite_store.blob_dir_value := "/tmp/go-blobs"

let http request =
  Host_log.add (Provider_transport.render_request request);
  match !http_queue with
  | outcome :: rest ->
      http_queue := rest;
      outcome
  | [] ->
      Error
        (Provider_transport.make_error ~message:"http not scripted"
           ~problem:"network" ())

let text_generate ~prompt ~model =
  let model_render =
    match model with
    | None -> "-"
    | Some (ref : SM.model_ref) ->
        ref.provider ^ "/" ^ ref.id
        ^ (match ref.variant with Some v -> "#" ^ v | None -> "")
  in
  Host_log.add
    (Printf.sprintf "text_generate prompt=%s model=%s"
       (Host_log.escape prompt) model_render);
  match !text_queue with
  | value :: rest ->
      text_queue := rest;
      value
  | [] -> Ok ""

let make_env ?(catalog = catalog) ?(credentials = default_credentials)
    ?(env_vars = [ ("XAI_API_KEY", "x-env") ]) ?(connected_ids = [])
    ?db ?blob_dir ?(directory = "") () =
  G.make_env ~catalog ~credentials
    ~getenv:(fun name -> List.assoc_opt name env_vars)
    ~connected_ids ~http ~text_generate
    ~now_ms:Session_runner.draw_now_ms ?db ?blob_dir ~directory ()

let ok_http ?(status = 200) ?(headers = []) body : http_outcome =
  Ok ({ Provider_transport.status; headers }, body)

let err_http ?status ?code ?retry_after_ms ?retryable ?scope ?headers ?body
    ?delivery ?operation ~problem message : http_outcome =
  Error
    (Provider_transport.make_error ~message ~problem ?status ?code
       ?retry_after_ms ?retryable ?scope ?headers ?body ?delivery
       ?operation ())

let payload text = json_of text
let ref provider id : SM.model_ref = { provider; id; variant = None }

(* ---------- cases ---------- *)

let () =
  (* text dispatch *)
  reset (); case "text_no_model";
  text_queue := [ Ok "hello" ];
  show_text ((G.generate_ops (make_env ())).text ~prompt:"hi" ~model:None);
  drain ();
  reset (); case "text_with_model";
  text_queue := [ Ok "world" ];
  show_text
    ((G.generate_ops (make_env ())).text ~prompt:"hi"
       ~model:(Some (ref "openai" "gpt-x")));
  drain ();
  reset (); case "text_missing_model";
  show_text
    ((G.generate_ops (make_env ())).text ~prompt:"hi"
       ~model:(Some (ref "openai" "nope")));
  drain ();
  reset (); case "text_wrong_type";
  show_text
    ((G.generate_ops (make_env ())).text ~prompt:"hi"
       ~model:(Some (ref "openai" "img1")));
  drain ();
  (* image *)
  reset (); case "image_openai_ok";
  Message.Identifier.ascending_queue := [ "a1" ];
  http_queue :=
    [ ok_http
        {|{"data":[{"b64_json":"aGk=","revised_prompt":"r"}],"usage":{"input_tokens":3,"output_tokens":4,"total_tokens":7}}|} ];
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"img1"},"prompt":"cat","sessionID":"s1","path":"/tmp/x.png"}|}));
  drain ();
  reset (); case "image_edits_multipart";
  Random.queue := [ 42 ];
  http_queue := [ ok_http {|{"data":[{"b64_json":"aGk="}]}|} ];
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"img1"},"prompt":"edit","images":[{"data":"aGk=","mime":"image/png"}]}|}));
  drain ();
  reset (); case "image_sse";
  http_queue :=
    [ ok_http
        "data: {\"type\":\"image_generation.partial_image\",\"partial_image_b64\":\"cA==\"}\n\ndata: {\"type\":\"image_generation.completed\",\"b64_json\":\"aGk=\"}\n\n" ];
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"img1"},"prompt":"cat","native":{"stream":true}}|}));
  drain ();
  reset (); case "image_retry_rate_limit";
  Session_runner.jitter_queue := [ 1.0 ];
  http_queue :=
    [ err_http ~problem:"rate-limit" ~status:429 "slow down";
      ok_http {|{"data":[{"b64_json":"aGk="}]}|} ];
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"img1"},"prompt":"cat"}|}));
  drain ();
  reset (); case "image_missing";
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"nope"},"prompt":"cat"}|}));
  drain ();
  reset (); case "image_wrong_type";
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"gpt-x"},"prompt":"cat"}|}));
  drain ();
  reset (); case "image_variant_missing";
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"img1","variant":"slow"},"prompt":"cat"}|}));
  drain ();
  reset (); case "image_keyless_local";
  http_queue := [ ok_http {|{"data":[{"b64_json":"aGk="}]}|} ];
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"local","id":"limg"},"prompt":"cat"}|}));
  drain ();
  reset (); case "image_cloudflare_flux";
  Random.queue := [ 7 ];
  http_queue := [ ok_http "rawpng" ];
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"cloudflare-workers-ai","id":"cfimg"},"prompt":"cat"}|}));
  drain ();
  reset (); case "image_interactions_poll";
  http_queue :=
    [ ok_http {|{"id":"int1","status":"in_progress"}|};
      ok_http {|{"id":"int1","status":"in_progress"}|};
      ok_http
        {|{"id":"int1","status":"completed","steps":[{"type":"model_output","content":[{"type":"image","data":"aGk=","mime_type":"image/png"}]}]}|} ];
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"google","id":"gimg"},"prompt":"cat"}|}));
  drain ();
  reset (); case "image_interactions_failed";
  http_queue :=
    [ ok_http {|{"id":"int1","status":"failed","error":{"message":"boom"}}|} ];
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"google","id":"gimg"},"prompt":"cat"}|}));
  drain ();
  reset (); case "image_google_decode";
  http_queue :=
    [ ok_http
        {|{"candidates":[{"content":{"parts":[{"inlineData":{"mimeType":"image/png","data":"aGk="}}]},"finishReason":"STOP"}]}|} ];
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"google","id":"gimg2"},"prompt":"cat"}|}));
  drain ();
  reset (); case "image_url_download";
  http_queue :=
    [ ok_http {|{"data":[{"url":"https://cdn.example/x.png"}]}|};
      ok_http "pngbytes" ];
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"openrouter","id":"oimg"},"prompt":"cat"}|}));
  drain ();
  reset (); case "image_azure";
  http_queue := [ ok_http {|{"data":[{"b64_json":"aGk="}]}|} ];
  show_json
    (G.generate_image (make_env ())
       (payload
          {|{"model":{"providerID":"azure","id":"aimg"},"prompt":"cat"}|}));
  drain ();
  (* decisions *)
  reset (); case "decisions_ok";
  Decision.queue :=
    [ { Decision.calls =
          [ ( "https://api.typesafe.ai/v1/systemone",
              json_of {|{"q":1}|} ) ];
        result =
          Ok
            { Decision.answers = [ json_of {|{"type":"predicate","name":"p","probability":0.5}|} ];
              usage = Some (json_of {|{"input_tokens":2}|});
              native = None } } ];
  http_queue := [ ok_http {|{"answers":[]}|} ];
  show_json
    (G.generate_decisions (make_env ())
       (payload
          {|{"model":{"providerID":"typesafe-ai","id":"tdec"},"input":[{"type":"text","text":"hi"},{"type":"file","data":"aGk=","mime":"image/png","filename":"x.png"},{"type":"json","v":1}],"questions":[{"type":"predicate","name":"p","instructions":"?"}]}|}));
  drain ();
  reset (); case "decisions_send_error";
  Decision.queue :=
    [ { Decision.calls =
          [ ( "https://api.typesafe.ai/v1/systemone",
              json_of {|{"q":1}|} ) ];
        result = Error (Decision.invalid_request "nope") } ];
  http_queue := [ err_http ~problem:"internal" ~status:500 "provider down" ];
  show_json
    (G.generate_decisions (make_env ())
       (payload
          {|{"model":{"providerID":"typesafe-ai","id":"tdec"},"input":[],"questions":[]}|}));
  drain ();
  reset (); case "decisions_send_invalid_json";
  Decision.queue :=
    [ { Decision.calls =
          [ ( "https://api.typesafe.ai/v1/systemone",
              json_of {|{"q":1}|} ) ];
        result = Error (Decision.invalid_output "bad") } ];
  http_queue := [ ok_http "not json" ];
  show_json
    (G.generate_decisions (make_env ())
       (payload
          {|{"model":{"providerID":"typesafe-ai","id":"tdec"},"input":[],"questions":[]}|}));
  drain ();
  reset (); case "decisions_no_route";
  show_json
    (G.generate_decisions (make_env ())
       (payload
          {|{"model":{"providerID":"acme","id":"acme-img"},"input":[],"questions":[]}|}));
  drain ();
  (* embedding *)
  reset (); case "embedding_openai";
  Embedding.queue :=
    [ { Embedding.calls =
          [ ( "https://api.openai.com/v1/embeddings", [],
              json_of {|{"input":["a"]}|} ) ];
        result =
          Ok
            { Embedding.embeddings = [ [ 0.5; 0.25 ] ];
              usage =
                Some { Embedding.input_tokens = Some 3.0;
                       total_tokens = Some 3.0 };
              native = None } } ];
  http_queue := [ ok_http {|{"data":[]}|} ];
  show_json
    (G.generate_embedding (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"emb1"},"values":["a","b"],"dimensions":2}|}));
  drain ();
  reset (); case "embedding_google";
  Embedding.queue :=
    [ { Embedding.calls = [];
        result =
          Ok { Embedding.embeddings = [ [ 1.0 ] ]; usage = None;
               native = Some (json_of {|{"x":1}|}) } } ];
  show_json
    (G.generate_embedding (make_env ())
       (payload
          {|{"model":{"providerID":"google","id":"gemb"},"input":"hello"}|}));
  drain ();
  reset (); case "embedding_vertex_token";
  Embedding.queue :=
    [ { Embedding.calls = [];
        result =
          Ok { Embedding.embeddings = []; usage = None; native = None } } ];
  show_json
    (G.generate_embedding (make_env ())
       (payload
          {|{"model":{"providerID":"google-vertex","id":"vemb2"},"values":["a"]}|}));
  drain ();
  reset (); case "embedding_vertex_error";
  Embedding.vertex_queue :=
    [ Error
        (Embedding.make_error ~tag:"InvalidRequest" "vertex not configured") ];
  show_json
    (G.generate_embedding (make_env ())
       (payload
          {|{"model":{"providerID":"google-vertex","id":"vemb"},"values":["a"]}|}));
  drain ();
  reset (); case "embedding_cohere";
  Embedding.queue :=
    [ { Embedding.calls = [];
        result =
          Ok { Embedding.embeddings = [ [ 2.0 ] ]; usage = None;
               native = None } } ];
  show_json
    (G.generate_embedding (make_env ())
       (payload
          {|{"model":{"providerID":"cohere","id":"cemb"},"values":["a"],"inputType":"search_query"}|}));
  drain ();
  reset (); case "embedding_azure";
  Embedding.queue :=
    [ { Embedding.calls = [];
        result =
          Ok { Embedding.embeddings = []; usage = None; native = None } } ];
  show_json
    (G.generate_embedding (make_env ())
       (payload
          {|{"model":{"providerID":"azure","id":"aemb"},"values":["a"]}|}));
  drain ();
  reset (); case "embedding_compatible_no_base";
  show_json
    (G.generate_embedding (make_env ())
       (payload
          {|{"model":{"providerID":"acme","id":"acme-emb"},"values":["a"]}|}));
  drain ();
  reset (); case "embedding_unsupported";
  show_json
    (G.generate_embedding (make_env ())
       (payload
          {|{"model":{"providerID":"minimax","id":"mvid"},"values":["a"]}|}));
  drain ();
  (* transcription *)
  reset (); case "transcription_openai";
  Random.queue := [ 11 ];
  http_queue :=
    [ ok_http {|{"text":"hello","language":"en","duration":1.5,"usage":{"input_tokens":2}}|} ];
  show_json
    (G.generate_transcription (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"whisper-1"},"audio":{"data":"aGk=","mime":"audio/wav"},"language":"en"}|}));
  drain ();
  reset (); case "transcription_google";
  http_queue :=
    [ ok_http
        {|{"text":"hola","language":"es"}|} ];
  show_json
    (G.generate_transcription (make_env ())
       (payload
          {|{"model":{"providerID":"google","id":"gtr"},"audio":{"data":"aGk=","mime":"audio/wav"}}|}));
  drain ();
  reset (); case "transcription_deepgram";
  http_queue :=
    [ ok_http
        {|{"text":"hey","duration":2.0}|} ];
  show_json
    (G.generate_transcription (make_env ())
       (payload
          {|{"model":{"providerID":"deepgram","id":"dtr"},"audio":{"data":"aGk=","mime":"audio/wav"},"language":"en"}|}));
  drain ();
  reset (); case "transcription_assemblyai_poll";
  http_queue :=
    [ ok_http {|{"upload_url":"https://up.example/a"}|};
      ok_http {|{"id":"job1","status":"queued"}|};
      ok_http {|{"id":"job1","status":"processing"}|};
      ok_http
        {|{"id":"job1","status":"completed","text":"done","language_code":"EN","audio_duration":3}|} ];
  show_json
    (G.generate_transcription (make_env ())
       (payload
          {|{"model":{"providerID":"assemblyai","id":"atr"},"audio":{"data":"aGk=","mime":"audio/wav"}}|}));
  drain ();
  reset (); case "transcription_elevenlabs";
  Random.queue := [ 12 ];
  http_queue := [ ok_http {|{"text":"eleven","language_code":"en"}|} ];
  show_json
    (G.generate_transcription (make_env ())
       (payload
          {|{"model":{"providerID":"elevenlabs","id":"etr"},"audio":{"data":"aGk=","mime":"audio/mpeg"}}|}));
  drain ();
  reset (); case "transcription_validation";
  show_json
    (G.generate_transcription (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"whisper-1"},"audio":{"data":"aGk="},"speakers":0}|}));
  drain ();
  reset (); case "transcription_sse";
  Random.queue := [ 13 ];
  http_queue :=
    [ ok_http
        "data: {\"type\":\"transcript.text.delta\",\"delta\":\"he\"}\n\ndata: {\"type\":\"transcript.text.done\",\"text\":\"hello\"}\n\n" ];
  show_json
    (G.generate_transcription (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"whisper-1"},"audio":{"data":"aGk=","mime":"audio/wav"}}|}));
  drain ();
  (* speech *)
  reset (); case "speech_openai_raw";
  http_queue := [ ok_http "mp3bytes" ];
  show_speech
    (G.generate_speech (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"tts-1"},"text":"hi","voice":"alloy","format":"mp3"}|}));
  drain ();
  reset (); case "speech_openai_sse";
  http_queue :=
    [ ok_http
        "data: {\"type\":\"speech.audio.delta\",\"audio\":\"aGk=\"}\n\ndata: {\"type\":\"speech.audio.done\"}\n\n" ];
  show_speech
    (G.generate_speech (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"gpt-4o-mini-tts"},"text":"hi","voice":"alloy"}|}));
  drain ();
  reset (); case "speech_openai_sse_no_done";
  http_queue :=
    [ ok_http
        "data: {\"type\":\"speech.audio.delta\",\"audio\":\"aGk=\"}\n\n" ];
  show_speech
    (G.generate_speech (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"gpt-4o-mini-tts"},"text":"hi","voice":"alloy"}|}));
  drain ();
  reset (); case "speech_cartesia";
  http_queue :=
    [ ok_http
        "data: {\"type\":\"chunk\",\"data\":\"aGk=\"}\n\ndata: {\"type\":\"done\"}\n\n" ];
  show_speech
    (G.generate_speech (make_env ())
       (payload
          {|{"model":{"providerID":"cartesia","id":"csp"},"text":"hi","voice":"v1"}|}));
  drain ();
  reset (); case "speech_google";
  http_queue :=
    [ ok_http
        "data: {\"candidates\":[{\"content\":{\"parts\":[{\"inlineData\":{\"data\":\"aGk=\"}}]},\"finishReason\":\"STOP\"}]}\n\n" ];
  show_speech
    (G.generate_speech (make_env ())
       (payload
          {|{"model":{"providerID":"google","id":"gsp"},"text":"hi","voice":"Kore"}|}));
  drain ();
  reset (); case "speech_elevenlabs_timestamps";
  http_queue :=
    [ ok_http "{\"audio_base64\":\"aGk=\",\"alignment\":null}\n" ];
  show_speech
    (G.generate_speech (make_env ())
       (payload
          {|{"model":{"providerID":"elevenlabs","id":"esp"},"text":"hi","voice":"v1","timestamps":true}|}));
  drain ();
  reset (); case "speech_xai_timestamps";
  http_queue := [ ok_http {|{"audio":"aGk=","timestamps":[]}|} ];
  show_speech
    (G.generate_speech (make_env ())
       (payload
          {|{"model":{"providerID":"xai","id":"xsp"},"text":"hi","voice":"eve","timestamps":true}|}));
  drain ();
  reset (); case "speech_speed_invalid";
  show_speech
    (G.generate_speech (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"tts-1"},"text":"hi","speed":0}|}));
  drain ();
  reset (); case "speech_deepgram";
  http_queue := [ ok_http "wavbytes" ];
  show_speech
    (G.generate_speech (make_env ())
       (payload
          {|{"model":{"providerID":"deepgram","id":"dsp"},"text":"hi","voice":"aura","format":"wav"}|}));
  drain ();
  reset (); case "speech_empty";
  http_queue := [ ok_http "" ];
  show_speech
    (G.generate_speech (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"tts-plain"},"text":"hi","voice":"alloy"}|}));
  drain ();
  (* video in-memory *)
  reset (); case "video_create_get_completed";
  Message.Identifier.descending_queue := [ "d1" ];
  http_queue :=
    [ ok_http {|{"request_id":"req1","status":"pending"}|};
      ok_http
        {|{"status":"done","video":{"url":"https://cdn.example/v.mp4","duration":5}}|} ];
  let env = make_env () in
  show_json
    (G.video_create env
       (payload
          {|{"model":{"providerID":"xai","id":"xvid"},"prompt":"waves","sessionID":"s1"}|}));
  show_json (G.video_get env "video_d1");
  drain ();
  reset (); case "video_get_running_failed";
  Message.Identifier.descending_queue := [ "d2" ];
  http_queue :=
    [ ok_http {|{"request_id":"req2","status":"pending"}|};
      ok_http {|{"status":"pending"}|};
      ok_http {|{"status":"failed","error":{"message":"nope"}}|} ];
  let env = make_env () in
  show_json
    (G.video_create env
       (payload
          {|{"model":{"providerID":"xai","id":"xvid"},"prompt":"waves"}|}));
  show_json (G.video_get env "video_d2");
  show_json (G.video_get env "video_d2");
  drain ();
  reset (); case "video_create_minimax_failed";
  http_queue :=
    [ ok_http {|{"task_id":"t1","task":{"status":"failed","error":"bad"}}|} ];
  show_json
    (G.video_create (make_env ())
       (payload
          {|{"model":{"providerID":"minimax","id":"mvid"},"prompt":"waves"}|}));
  drain ();
  reset (); case "video_create_no_id";
  http_queue := [ ok_http {|{"status":"pending"}|} ];
  show_json
    (G.video_create (make_env ())
       (payload
          {|{"model":{"providerID":"xai","id":"xvid"},"prompt":"waves"}|}));
  drain ();
  reset (); case "video_get_unknown";
  show_json (G.video_get (make_env ()) "video_nope");
  drain ();
  reset (); case "video_cancel_google";
  Message.Identifier.descending_queue := [ "d3" ];
  http_queue :=
    [ ok_http {|{"id":"g1","status":"in_progress"}|}; ok_http "{}" ];
  let env = make_env () in
  show_json
    (G.video_create env
       (payload
          {|{"model":{"providerID":"google","id":"gvid"},"prompt":"waves"}|}));
  show_json (G.video_cancel env "video_d3");
  drain ();
  reset (); case "video_cancel_openrouter_unsupported";
  Message.Identifier.descending_queue := [ "d4" ];
  http_queue := [ ok_http {|{"id":"o1","status":"pending"}|} ];
  let env = make_env () in
  show_json
    (G.video_create env
       (payload
          {|{"model":{"providerID":"openrouter","id":"ovid"},"prompt":"waves"}|}));
  show_json (G.video_cancel env "video_d4");
  drain ();
  reset (); case "video_download_redirect";
  Message.Identifier.descending_queue := [ "d5" ];
  http_queue :=
    [ ok_http {|{"request_id":"req5","status":"pending"}|};
      ok_http ~status:302
        ~headers:[ ("location", "https://cdn.example/v.mp4") ] "";
      ok_http "videobytes" ];
  let env = make_env () in
  show_json
    (G.video_create env
       (payload
          {|{"model":{"providerID":"xai","id":"xvid"},"prompt":"waves"}|}));
  show_download
    (G.video_download_url env "video_d5" "https://api.x.ai/v1/videos/req5/content");
  drain ();
  (* video service *)
  reset (); case "video_service_create_get";
  Message.Identifier.descending_queue := [ "d6" ];
  http_queue := [ ok_http {|{"request_id":"req6","status":"pending"}|} ];
  Video_generation.public_queue :=
    [ Some (json_of {|{"id":"video_d6","status":"completed","blobs":[{"id":"b1"}]}|}) ];
  let env = make_env ~db:(Sqlite_store.make "db") () in
  show_json
    (G.video_create env
       (payload
          {|{"model":{"providerID":"xai","id":"xvid"},"prompt":"waves","sessionID":"s1","name":"clip"}|}));
  show_json (G.video_get env "video_d6");
  drain ();
  reset (); case "video_service_tick_status";
  let record =
    Video_generation.Running
      { remote = "req7"; session_id = None; name = None;
        model = json_of {|{"providerID":"xai","id":"xvid"}|};
        location = json_of {|{"directory":""}|}; created = 1 }
  in
  Video_generation.tick_queue :=
    [ [ Video_generation.Tick_status ("video_d7", record) ] ];
  http_queue :=
    [ ok_http {|{"status":"pending","progress":0.5,"phase":"render"}|} ];
  G.video_tick (make_env ~db:(Sqlite_store.make "db") ());
  Printf.printf "result.ok\n";
  drain ();
  reset (); case "video_service_tick_download";
  let record =
    Video_generation.Running
      { remote = "req8"; session_id = None; name = None;
        model = json_of {|{"providerID":"xai","id":"xvid"}|};
        location = json_of {|{"directory":""}|}; created = 1 }
  in
  Video_generation.tick_queue :=
    [ [ Video_generation.Tick_download ("video_d8", record) ] ];
  http_queue :=
    [ ok_http
        {|{"status":"done","video":{"url":"data:video/mp4;base64,aGk=","duration":2}}|} ];
  G.video_tick (make_env ~db:(Sqlite_store.make "db") ());
  Printf.printf "result.ok\n";
  drain ();
  reset (); case "video_service_tick_cancel";
  let record =
    Video_generation.Running
      { remote = "req9"; session_id = None; name = None;
        model = json_of {|{"providerID":"google","id":"gvid"}|};
        location = json_of {|{"directory":""}|}; created = 1 }
  in
  Video_generation.tick_queue :=
    [ [ Video_generation.Tick_cancel ("video_d9", record) ] ];
  http_queue := [ ok_http "{}" ];
  G.video_tick (make_env ~db:(Sqlite_store.make "db") ());
  Printf.printf "result.ok\n";
  drain ();
  reset (); case "video_wait";
  Video_generation.public_queue :=
    [ Some (json_of {|{"id":"video_d10","status":"running"}|});
      Some (json_of {|{"id":"video_d10","status":"completed"}|}) ];
  show_opt_json
    (G.video_wait (make_env ~db:(Sqlite_store.make "db") ()) "video_d10");
  drain ();
  reset (); case "video_blob_download";
  Video_generation.public_queue :=
    [ Some (json_of {|{"id":"video_d11","status":"completed","blobs":[{"id":"b1"}]}|}) ];
  Video_generation.blob_queue := [ Some "blobbytes" ];
  show_download
    (G.video_download (make_env ~db:(Sqlite_store.make "db") ()) "video_d11");
  drain ();
  reset (); case "video_service_cancel";
  Video_generation.cancel_queue := [ true ];
  show_json
    (G.video_cancel (make_env ~db:(Sqlite_store.make "db") ()) "video_d12");
  drain ();
  (* image jobs *)
  reset (); case "image_job_lifecycle";
  http_queue :=
    [ ok_http {|{"id":"int9","status":"in_progress"}|};
      ok_http {|{"id":"int9","status":"in_progress"}|};
      ok_http
        {|{"id":"int9","status":"completed","steps":[{"type":"model_output","content":[{"type":"image","data":"aGk=","mime_type":"image/png"}]}]}|};
      ok_http "{}" ];
  let env = make_env () in
  let job_payload =
    payload
      {|{"model":{"providerID":"google","id":"gimg"},"prompt":"cat","id":"int9"}|}
  in
  show_json (G.image_job_start env job_payload);
  show_json (G.image_job_status env job_payload);
  show_json (G.image_job_result env job_payload);
  show_json (G.image_job_cancel env job_payload);
  drain ();
  reset (); case "image_job_inline_unsupported";
  show_json
    (G.image_job_start (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"img1"},"prompt":"cat"}|}));
  drain ();
  (* transcription / speech jobs *)
  reset (); case "transcription_job_lifecycle";
  http_queue :=
    [ ok_http {|{"upload_url":"https://up.example/a"}|};
      ok_http {|{"id":"job9","status":"queued"}|};
      ok_http {|{"id":"job9","status":"processing"}|};
      ok_http
        {|{"id":"job9","status":"completed","text":"done","language_code":"EN","audio_duration":3}|} ];
  let env = make_env () in
  let job_payload =
    payload
      {|{"model":{"providerID":"assemblyai","id":"atr"},"audio":{"data":"aGk=","mime":"audio/wav"},"id":"job9"}|}
  in
  show_json (G.transcription_job_start env job_payload);
  show_json (G.transcription_job_status env job_payload);
  show_json (G.transcription_job_result env job_payload);
  show_json (G.transcription_job_cancel env job_payload);
  drain ();
  reset (); case "speech_job_unsupported";
  show_json
    (G.speech_job_start (make_env ())
       (payload
          {|{"model":{"providerID":"openai","id":"tts-1"},"text":"hi"}|}));
  drain ();
  (* files *)
  reset (); case "files_openai";
  Random.queue := [ 21 ];
  http_queue :=
    [ ok_http {|{"id":"file1"}|}; ok_http "filebytes";
      ok_http {|{"deleted":true}|} ];
  let env = make_env () in
  show_json
    (G.files_upload env (ref "openai" "gpt-x") ~filename:"a.txt"
       ~mime:"text/plain" ~purpose:"assistants" "hello");
  show_download (G.files_download env (ref "openai" "gpt-x") "file1");
  show_json (G.files_delete env (ref "openai" "gpt-x") "file1");
  drain ();
  reset (); case "files_google";
  http_queue :=
    [ ok_http
        ~headers:[ ("x-goog-upload-url", "https://upload.example/s1") ] "";
      ok_http {|{"file":{"name":"files/f1"}}|};
      ok_http "gfilebytes"; ok_http {|{"deleted":true}|} ];
  let env = make_env () in
  show_json
    (G.files_upload env (ref "google" "gchat") ~filename:"a.txt"
       ~mime:"text/plain" ~purpose:"assistants" "hello");
  show_download (G.files_download env (ref "google" "gchat") "f1");
  show_json (G.files_delete env (ref "google" "gchat") "f1");
  drain ();
  (* voice *)
  reset (); case "voice_models";
  let models = (G.voice_ops (make_env ())).models () in
  List.iter
    (fun (m : SM.voice_model) ->
      Printf.printf "result.model %s|%s|%s|%s|%s|%b\n" m.model m.name
        m.engine.engine_id m.provider
        (String.concat "," m.transports) m.available)
    models;
  drain ();
  reset (); case "voice_connect_realtime_ephemeral";
  http_queue := [ ok_http {|{"value":"ek_1","expires_at":1700000060}|} ];
  show_json
    ((G.voice_ops (make_env ())).connect
       { SM.model = "rt1"; name = "rt1 name";
         engine =
           { SM.engine_id = "openai-realtime"; provider = "openai";
             api = "realtime"; transports = [ "webrtc"; "websocket" ] };
         provider = "openai"; transports = [ "websocket" ];
         available = true }
       ~session:(Some (json_of {|{"voice":"alloy"}|}))
       ~transport:(json_of {|{"type":"websocket"}|}));
  drain ();
  reset (); case "voice_connect_realtime_webrtc";
  Random.queue := [ 31 ];
  http_queue := [ ok_http "answer-sdp" ];
  show_json
    ((G.voice_ops (make_env ())).connect
       { SM.model = "rt1"; name = "rt1 name";
         engine =
           { SM.engine_id = "openai-realtime"; provider = "openai";
             api = "realtime"; transports = [ "webrtc"; "websocket" ] };
         provider = "openai"; transports = [ "webrtc" ]; available = true }
       ~session:None
       ~transport:(json_of {|{"type":"webrtc","sdp":"offer-sdp","dcid":3}|}));
  drain ();
  reset (); case "voice_connect_live";
  http_queue :=
    [ ok_http {|{"transport":{"sdp":"live-sdp"}}|} ];
  show_json
    ((G.voice_ops (make_env ())).connect
       { SM.model = "live1"; name = "live1 name";
         engine =
           { SM.engine_id = "openai-live"; provider = "openai"; api = "live";
             transports = [ "webrtc" ] };
         provider = "openai"; transports = [ "webrtc" ]; available = true }
       ~session:None
       ~transport:(json_of {|{"type":"webrtc","sdp":"offer"}|}));
  drain ();
  reset (); case "voice_connect_xai_ephemeral";
  http_queue := [ ok_http {|{"value":"xek_1","expires_at":1700000060}|} ];
  show_json
    ((G.voice_ops (make_env ())).connect
       { SM.model = "xrt"; name = "xrt name";
         engine =
           { SM.engine_id = "xai-realtime"; provider = "xai";
             api = "realtime"; transports = [ "websocket" ] };
         provider = "xai"; transports = [ "websocket" ]; available = true }
       ~session:None ~transport:(json_of {|{"type":"websocket"}|}));
  drain ();
  reset (); case "voice_connect_gemini_ephemeral";
  http_queue := [ ok_http {|{"name":"auth_tokens/t1"}|} ];
  show_json
    ((G.voice_ops (make_env ())).connect
       { SM.model = "gemini-rt"; name = "gemini-rt name";
         engine =
           { SM.engine_id = "gemini-live"; provider = "google";
             api = "bidi-generate-content"; transports = [ "websocket" ] };
         provider = "google"; transports = [ "websocket" ];
         available = true }
       ~session:(Some (json_of {|{"voice":"Kore"}|}))
       ~transport:(json_of {|{"type":"websocket"}|}));
  drain ();
  reset (); case "voice_connect_custom_direct";
  show_json
    ((G.voice_ops (make_env ())).connect
       { SM.model = "acme/acme-rt"; name = "acme-rt name";
         engine =
           { SM.engine_id = "openai-realtime"; provider = "openai";
             api = "realtime"; transports = [ "webrtc"; "websocket" ] };
         provider = "acme"; transports = [ "websocket" ];
         available = true }
       ~session:None ~transport:(json_of {|{"type":"websocket"}|}));
  drain ();
  reset (); case "voice_connect_unsupported_model";
  show_json
    ((G.voice_ops (make_env ())).connect
       { SM.model = "nope"; name = "nope";
         engine =
           { SM.engine_id = "openai-realtime"; provider = "openai";
             api = "realtime"; transports = [ "websocket" ] };
         provider = "openai"; transports = [ "websocket" ];
         available = false }
       ~session:None ~transport:(json_of {|{"type":"websocket"}|}));
  drain ();
  reset (); case "voice_connect_missing_key";
  show_json
    ((G.voice_ops
        (make_env ~credentials:(Credential.store_of []) ~env_vars:[] ()))
       .connect
       { SM.model = "rt1"; name = "rt1 name";
         engine =
           { SM.engine_id = "openai-realtime"; provider = "openai";
             api = "realtime"; transports = [ "websocket" ] };
         provider = "openai"; transports = [ "websocket" ];
         available = false }
       ~session:None ~transport:(json_of {|{"type":"websocket"}|}));
  drain ();
  (* configure + helpers *)
  reset (); case "configure";
  G.configure (make_env ());
  Printf.printf "result.ok\n";
  drain ();
  reset (); case "helpers";
  Printf.printf "result.origin %s\n"
    (G.origin_of "HTTPS://User@Example.COM:443/a?b#c");
  Printf.printf "result.origin_ipv6 %s\n"
    (G.origin_of "http://[::1]:8080/a");
  Printf.printf "result.resolve_rel %s\n"
    (Host_log.opt
       (G.resolve_location "https://a.example/x/y/z" "../w?q=1"));
  Printf.printf "result.resolve_root %s\n"
    (Host_log.opt (G.resolve_location "https://a.example/x" "/root"));
  Printf.printf "result.resolve_scheme_rel %s\n"
    (Host_log.opt (G.resolve_location "https://a.example/x" "//b.example/y"));
  Printf.printf "result.iso %s\n" (G.iso8601_of_ms 1700000000123);
  Printf.printf "result.ws %s\n" (G.ws_url "https://api.example/v1/");
  Printf.printf "result.strip %s\n"
    (G.strip_version_suffix "wss://api.example/v1beta");
  Printf.printf "result.query %s\n"
    (G.query_string [ ("a b", [ "1"; "2" ]); ("c", [ "x/y" ]) ]);
  Printf.printf "result.apply_query %s\n"
    (G.query_string
       (G.apply_query_fields [ ("a", [ "1" ]); ("b", [ "2" ]) ]
          [ ("a", [ "3" ]) ]));
  Printf.printf "result.append_query %s\n"
    (G.append_query "/x?y=1" [ ("a", [ "1" ]) ]);
  let questions =
    G.questions_of
      (payload
         {|{"questions":[{"type":"predicate","name":"p","instructions":"?","criteria":{"true":"yes","false":"no"}},{"type":"choice","name":"c","instructions":"pick","choices":["a",{"value":"b","description":"bee"}]},{"type":"score","name":"s","instructions":"rate","labels":["low","high"]}]}|})
  in
  Printf.printf "result.questions %d\n" (List.length questions);
  let parts =
    G.decision_parts
      (payload
         {|{"input":[{"type":"text","text":"hi"},{"type":"file","data":"aGk=","mime":"image/png"},{"type":"other","v":1}]}|})
  in
  Printf.printf "result.parts %d\n" (List.length parts);
  Printf.printf "result.answer_pred %s\n"
    (Json.to_string
       (G.answer_json
          (Provider_media.Predicate_answer
             { name = "p"; probability = 0.5 })));
  Printf.printf "result.answer_choice %s\n"
    (Json.to_string
       (G.answer_json
          (Provider_media.Choice_answer
             { name = "c"; choice = "a";
               probabilities = [ ("a", 0.75); ("b", 0.25) ];
               confidence = 0.75 })));
  Printf.printf "result.answer_score %s\n"
    (Json.to_string
       (G.answer_json
          (Provider_media.Score_answer
             { name = "s"; score = 1.5;
               probabilities = [ (0, "low", 0.25); (1, "high", 0.75) ];
               confidence = 0.75 })));
  let progress =
    G.video_progress_fields
      (payload
         {|{"queue_position":2,"phase":"render","progress":0.5,"eta":9,"previewUrls":["u1","u2"]}|})
  in
  Printf.printf "result.progress %s\n"
    (Video_generation.render_progress progress);
  let reason, message =
    G.gen_error_reason_message
      (SM.Unavailable { message = "down"; service = Some "x" })
  in
  Printf.printf "result.reason %s %s\n" reason message;
  drain ()
