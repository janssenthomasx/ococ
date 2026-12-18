(* Batch26 provider13: video download auth, Google Files
   resumable upload/download/delete, transcription/speech job ops.
   Also covers the image-job/Files block restored after the
   ut-ai23 merge dropped it. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("provider13: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let j text =
  match Json.parse text with Ok json -> json | Error _ -> failwith text

let model ~provider ~id ~type_ ?package ?settings () :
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
    headers = None;
    body = None;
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

let requests = ref []
let responder = ref (fun _ -> (200, [], "{}"))

let mock_http (request : Provider_transport.request) =
  requests := request :: !requests;
  let status, headers, body = !responder request in
  Ok ({ Provider_transport.status; headers }, body)

let env_of catalog =
  Generate_ops.make_env ~catalog
    ~credentials:(Credential.create_store ())
    ~getenv:(fun name ->
      match name with
      | "GOOGLE_API_KEY" -> Some "google-key"
      | "OPENAI_API_KEY" -> Some "openai-key"
      | "OPENROUTER_API_KEY" -> Some "or-key"
      | "ASSEMBLYAI_API_KEY" -> Some "aai-key"
      | _ -> None)
    ~http:mock_http
    ~text_generate:(fun ~prompt ~model:_ -> Ok prompt)
    ()

let payload provider id extra =
  j
    (Printf.sprintf {|{"model":{"providerID":"%s","id":"%s"}%s}|} provider id
       extra)

(* Transcription job: AssemblyAI queued start/status/result,
   cancel unsupported; inline route start unsupported, no send. *)
let () =
  let catalog =
    [
      snapshot "assemblyai"
        [
          model ~provider:"assemblyai" ~id:"universal-2"
            ~type_:"transcription"
            ~package:"@opencode/ai/providers/assemblyai/transcription"
            ~settings:(j {|{"apiKey":"aai-key"}|}) ();
        ];
      snapshot "openai"
        [
          model ~provider:"openai" ~id:"whisper-1" ~type_:"transcription"
            ~package:"@opencode/ai/providers/openai/transcription"
            ~settings:(j {|{"apiKey":"openai-key"}|}) ();
        ];
    ]
  in
  let env = env_of catalog in
  responder :=
    (fun (request : Provider_transport.request) ->
      if contains request.url "/v2/upload" then
        (200, [], {|{"upload_url":"https://cdn.example.test/a.mp3"}|})
      else if request.method_ = "POST" then
        (200, [], {|{"id":"tr/1","status":"queued"}|})
      else
        ( 200,
          [],
          {|{"id":"tr/1","status":"completed","text":"hello","language_code":"EN","audio_duration":1.5}|}
        ));
  requests := [];
  (match
     Generate_ops.transcription_job_start env
       (payload "assemblyai" "universal-2"
          {|,"audio":{"data":"aGk=","mime":"audio/mpeg"}|})
   with
   | Ok json ->
       check "tr start id"
         (Json.find "id" json = Some (Json.String "tr/1"));
       check "tr start running"
         (Json.find "status" json = Some (Json.String "running"));
       check "tr upload first"
         (contains (List.nth !requests 1).url "/v2/upload")
   | Error _ -> check "tr start" false);
  (match
     Generate_ops.transcription_job_status env
       (payload "assemblyai" "universal-2" {|,"id":"tr/1"|})
   with
   | Ok json ->
       check "tr status completed"
         (Json.find "status" json = Some (Json.String "completed"));
       check "tr path encoded"
         (contains (List.hd !requests).url "/v2/transcript/tr%2F1")
   | Error _ -> check "tr status" false);
  (match
     Generate_ops.transcription_job_result env
       (payload "assemblyai" "universal-2" {|,"id":"tr/1"|})
   with
   | Ok json ->
       check "tr result text"
         (Json.find "text" json = Some (Json.String "hello"));
       check "tr result language lower"
         (Json.find "language" json = Some (Json.String "en"))
   | Error _ -> check "tr result" false);
  requests := [];
  (match
     Generate_ops.transcription_job_cancel env
       (payload "assemblyai" "universal-2" {|,"id":"tr/1"|})
   with
   | Error _ -> check "tr cancel no send" (!requests = [])
   | Ok _ -> check "tr cancel unsupported" false);
  (match
     Generate_ops.transcription_job_start env
       (payload "openai" "whisper-1"
          {|,"audio":{"data":"aGk=","mime":"audio/mpeg"}|})
   with
   | Error _ -> check "tr inline no send" (!requests = [])
   | Ok _ -> check "tr inline unsupported" false)

(* Speech job: every route streams, all ops unsupported, no send. *)
let () =
  let catalog =
    [
      snapshot "openai"
        [
          model ~provider:"openai" ~id:"tts-1" ~type_:"speech"
            ~package:"@opencode/ai/providers/openai/speech"
            ~settings:(j {|{"apiKey":"openai-key"}|}) ();
        ];
    ]
  in
  let env = env_of catalog in
  requests := [];
  List.iter
    (fun op ->
      match op env (payload "openai" "tts-1" {|,"text":"hi","id":"x"|}) with
      | Error _ -> ()
      | Ok _ -> check "speech job unsupported" false)
    [
      Generate_ops.speech_job_start;
      Generate_ops.speech_job_status;
      Generate_ops.speech_job_result;
      Generate_ops.speech_job_cancel;
    ];
  check "speech job no send" (!requests = [])

(* Google Files resumable upload/download/delete. *)
let () =
  let catalog =
    [
      snapshot "google"
        [
          model ~provider:"google" ~id:"gemini-2.5-pro" ~type_:"chat"
            ~settings:(j {|{"apiKey":"google-key"}|}) ();
        ];
    ]
  in
  let env = env_of catalog in
  let ref : Server_media.model_ref =
    { provider = "google"; id = "gemini-2.5-pro"; variant = None }
  in
  responder :=
    (fun (request : Provider_transport.request) ->
      if contains request.url "/upload/v1beta/files" then
        ( 200,
          [ ("x-goog-upload-url", "https://upload.example.test/session/1") ],
          "{}" )
      else if contains request.url "upload.example.test" then
        ( 200,
          [],
          {|{"file":{"name":"files/abc","uri":"https://generativelanguage.googleapis.com/v1beta/files/abc","mimeType":"video/mp4"}}|}
        )
      else if contains request.url ":download" then
        (200, [ ("content-type", "video/mp4") ], "bytes")
      else if request.method_ = "DELETE" then (200, [], {|{}|})
      else (200, [], "{}"));
  requests := [];
  (match
     Generate_ops.files_upload env ref ~filename:"clip.mp4"
       ~mime:"video/mp4" ~purpose:"vision" "bytes"
   with
   | Ok json ->
       check "google files name"
         (Json.find "name" json = Some (Json.String "files/abc"));
       let upload = List.hd !requests in
       let start = List.nth !requests 1 in
       check "resumable start url"
         (start.url
          = "https://generativelanguage.googleapis.com/upload/v1beta/files");
       check "resumable headers"
         (List.assoc_opt "X-Goog-Upload-Protocol" start.headers
          = Some "resumable"
         && List.assoc_opt "X-Goog-Upload-Command" start.headers
            = Some "start");
       check "finalize command"
         (List.assoc_opt "X-Goog-Upload-Command" upload.headers
          = Some "upload, finalize"
         && upload.body = "bytes"
         && upload.auth = Provider_transport.No_auth)
   | Error _ -> check "google files upload" false);
  (match Generate_ops.files_download env ref "files/abc" with
   | Ok (_info, bytes) ->
       check "google files download bytes" (bytes = "bytes");
       check "google download path"
         (contains (List.hd !requests).url
            "/v1beta/files/abc:download?alt=media")
   | Error _ -> check "google files download" false);
  (match Generate_ops.files_delete env ref "abc" with
   | Ok _ ->
       check "google delete path"
         (contains (List.hd !requests).url "/v1beta/files/abc")
   | Error _ -> check "google files delete" false)

(* Video download carries auth on provider origin only. *)
let () =
  let catalog =
    [
      snapshot "openrouter"
        [
          model ~provider:"openrouter" ~id:"video-model" ~type_:"video"
            ~settings:(j {|{"apiKey":"or-key"}|}) ();
        ];
    ]
  in
  let env = env_of catalog in
  responder :=
    (fun (request : Provider_transport.request) ->
      if contains request.url "cdn.example.test" then
        (200, [ ("content-type", "video/mp4") ], "videobytes")
      else if contains request.url "/content" then
        (302, [ ("location", "https://cdn.example.test/v.mp4") ], "")
      else if request.method_ = "POST" then
        (200, [], {|{"id":"job1","status":"pending"}|})
      else
        ( 200,
          [],
          {|{"id":"job1","status":"completed","unsigned_urls":["https://openrouter.ai/api/v1/videos/job1/content"]}|}
        ));
  let id =
    match
      Generate_ops.video_create env
        (payload "openrouter" "video-model" {|,"prompt":"cat"|})
    with
    | Ok json -> (
        match Json.find "id" json with
        | Some (Json.String id) -> id
        | _ -> failwith "video id")
    | Error _ -> failwith "video create"
  in
  (match Generate_ops.video_download env id with
   | Ok (_info, bytes) ->
       check "video download bytes" (bytes = "videobytes");
       let redirected = List.hd !requests in
       let content = List.nth !requests 1 in
       check "content auth carried"
         (content.auth <> Provider_transport.No_auth);
       check "redirect strips auth"
         (redirected.auth = Provider_transport.No_auth)
   | Error _ -> check "video download" false);
  (* OpenRouter has no cancel endpoint. *)
  requests := [];
  (match Generate_ops.video_cancel env id with
   | Error _ -> check "openrouter cancel no send" (!requests = [])
   | Ok _ -> check "openrouter cancel unsupported" false);
  print_endline "test_provider13 ok"
