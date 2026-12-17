(* Ported from opencode packages/ai/test/{media,transcription,
   video,promise,loop}.test.ts (read as text only): Media source
   round-trip/kind/data-url/magic/ftyp/local-file rejection,
   transcription route pre-flight + stream decoding, xAI video
   body/status/result, Promise client dispose/abort, loop collect
   incomplete-stream. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let j s = Json.parse_exn s
let eq name a b = check name (Json.equal a b)
module M = Ai_core.Media
module J = Ai_media_jobs

let bytes_of_hex hex =
  let n = String.length hex / 2 in
  String.init n (fun i ->
      Char.chr (int_of_string ("0x" ^ String.sub hex (i * 2) 2)))

let png = "\x89PNG\r\n\x1a\n\x00\x00\x00\x00"

let () =
  (* --- media: round-trip + kind --- *)
  let assets =
    [
      M.bytes png;
      M.base64 "AQID" "image/png";
      M.url ~media_type:"image/png" ~expires_at:123.
        "https://example.test/a.png";
      M.ref_ ~media_type:"image/webp" "openai" "file_123";
    ]
  in
  List.iter
    (fun (asset : M.asset) ->
      let copy =
        M.of_source (Option.get (M.source_of_json (M.source_to_json asset.source)))
      in
      check "roundtrip kind" (M.kind copy = M.kind asset);
      check "roundtrip type" (copy.media_type = asset.media_type);
      check "roundtrip expires" (M.expires_at copy = M.expires_at asset))
    assets;
  check "kinds image" (List.for_all (fun a -> M.kind a = "image") assets);
  check "unknown url type"
    ((M.url "https://example.test/unknown").media_type
    = "application/octet-stream");
  check "unknown kind" (M.kind (M.url "https://example.test/unknown") = "other");
  check "pdf kind" (M.kind (M.base64 "AQID" "application/pdf") = "document");
  check "video kind" (M.kind (M.base64 "AQID" "video/mp4") = "video");
  check "audio kind" (M.kind (M.base64 "AQID" "audio/wav") = "audio");
  (* local file rejection, construction still succeeds *)
  check "file url rejected"
    (M.local_file_rejection
       (M.url ~media_type:"video/mp4" "file:///Users/example/clip.mp4")
    <> None);
  check "file ref rejected"
    (M.local_file_rejection
       (M.ref_ ~media_type:"video/mp4" "openai" "file:///Users/example/clip.mp4")
    <> None);
  let restored =
    M.of_source
      (Option.get
         (M.source_of_json
            (j {|{"type":"url","url":" FILE:/C:/clips/video.mp4","mediaType":"video/mp4"}|})))
  in
  check "restored file rejected" (M.local_file_rejection restored <> None);
  check "gs ref ok"
    (M.local_file_rejection (M.ref_ "google" "gs://bucket/clip.mp4") = None);
  check "https ok"
    (M.local_file_rejection (M.url "https://example.test/clip.mp4") = None);
  (* data urls *)
  let asset = M.from_data_url "data:image/jpeg;base64,/9j/" in
  eq "data url source" (M.source_to_json asset.source)
    (j {|{"type":"base64","data":"/9j/","mediaType":"image/jpeg"}|});
  check "data url charset"
    ((M.from_data_url "data:text/plain;charset=utf-8;base64,aGk=").media_type
    = "text/plain");
  check "data url reject"
    (try
       ignore (M.from_data_url "https://example.test/a.png");
       false
     with M.Invalid msg ->
       msg = "Media data URLs must contain a MIME type and base64 data");
  check "data url raw reject"
    (try
       ignore (M.from_data_url "data:image/png,rawtext");
       false
     with M.Invalid _ -> true);
  (* magic bytes *)
  let detect name data expected =
    check name (M.detect_media_type data = expected)
  in
  detect "png" png (Some "image/png");
  detect "jpeg" "\xff\xd8\xff\xe0\x00\x00" (Some "image/jpeg");
  detect "gif" "GIF89a" (Some "image/gif");
  detect "webp" "RIFF\x00\x00\x00\x00WEBP" (Some "image/webp");
  detect "pdf" "%PDF-1" (Some "application/pdf");
  detect "unknown" "\x01\x02\x03" None;
  detect "mp3 id3" "ID3\x04" (Some "audio/mpeg");
  detect "mp3 frame" "\xff\xfb\x90\x64" (Some "audio/mpeg");
  detect "aac" "\xff\xf1\x50\x80" (Some "audio/aac");
  detect "wav" "RIFF\x00\x00\x00\x00WAVEfmt " (Some "audio/wav");
  detect "ogg" "OggS\x00\x02" (Some "audio/ogg");
  detect "flac" "fLaC\x00\x00\x00\x22" (Some "audio/flac");
  detect "aiff" "FORM\x00\x00\x00\x00AIFFCOMM" (Some "audio/aiff");
  detect "avi" "RIFF\x00\x00\x00\x00AVI LIST" (Some "video/x-msvideo");
  detect "webm"
    (bytes_of_hex "1a45dfa39f4286810142f7810142f2810442f381084282847765626d")
    (Some "video/webm");
  detect "mkv"
    (bytes_of_hex
       "1a45dfa3a34286810142f7810142f2810442f381084282886d6174726f736b61")
    (Some "video/x-matroska");
  detect "utf16 bom" "\xff\xfe\x61\x00" None;
  check "bytes sniff" ((M.bytes png).media_type = "image/png");
  check "bytes octet"
    ((M.bytes "\x01\x02\x03").media_type = "application/octet-stream");
  check "bytes custom"
    ((M.bytes ~media_type:"image/x-custom" "\x01\x02\x03").media_type
    = "image/x-custom");
  (* ISO-BMFF brands *)
  detect "avif"
    (bytes_of_hex "000000206674797061766966000000004d695072617669666d6961666d696631")
    (Some "image/avif");
  detect "avis" (bytes_of_hex "000000186674797061766973000000006d73663161766973")
    (Some "image/avif");
  detect "heic"
    (bytes_of_hex "000000246674797068656963000000006d6966314d6950726d6961664d694842")
    (Some "image/heic");
  detect "mif1 avif"
    (bytes_of_hex "00000018667479706d69663100000000617669666d69663100000000")
    (Some "image/avif");
  detect "mif1 heic"
    (bytes_of_hex "00000018667479706d69663100000000686569636d69663100000000")
    (Some "image/heic");
  detect "mp4"
    (bytes_of_hex "000000206674797069736f6d0000020069736f6d69736f32617663316d703431")
    (Some "video/mp4");
  detect "mov" (bytes_of_hex "00000014667479707174202000000200717420200000000877696465")
    (Some "video/quicktime");
  detect "m4a"
    (bytes_of_hex "0000001c667479704d344120000002004d34412069736f6d69736f3200000008")
    (Some "audio/mp4");
  (* headers never in JSON *)
  let url_asset =
    M.url ~media_type:"video/mp4" ~expires_at:42.
      "https://cdn.example.test/video.mp4"
  in
  eq "url json no headers" (M.source_to_json url_asset.source)
    (j
       {|{"type":"url","url":"https://cdn.example.test/video.mp4","mediaType":"video/mp4","expiresAt":42}|});
  (* file sniff by extension *)
  check "md sniff" (M.file_media_type "# hi" "notes.md" = Some "text/markdown");
  check "avif ext" (M.file_media_type "\x01\x02\x03" "photo.avif" = Some "image/avif");
  check "heic ext" (M.file_media_type "\x01\x02\x03" "photo.HEIC" = Some "image/heic");
  check "mov ext"
    (M.file_media_type "\x01\x02\x03" "clip.mov" = Some "video/quicktime");

  (* --- transcription pre-flight --- *)
  let verdict o =
    match J.validate_transcription o with
    | Ok () -> ("Ok", None)
    | Error e -> (e.tag, e.operation)
  in
  let t = J.transcription_options in
  check "diarize unsupported"
    (verdict
       (t ~route:"openai-transcription" ~model:"gpt-4o-mini-transcribe"
          ~diarize:true ())
    = ("Unsupported", Some "media.diarize"));
  check "word ts unsupported"
    (verdict
       (t ~route:"openai-transcription" ~model:"gpt-4o-mini-transcribe"
          ~timestamps:"word" ())
    = ("Unsupported", Some "media.timestamps"));
  check "diarize prompt unsupported"
    (verdict
       (t ~route:"openai-transcription" ~model:"gpt-4o-transcribe-diarize"
          ~prompt:"Names" ())
    = ("Unsupported", Some "media.prompt"));
  check "deepgram prompt"
    (verdict (t ~route:"deepgram-transcription" ~model:"nova-3" ~prompt:"x" ())
    = ("Unsupported", Some "media.prompt"));
  check "google speakers"
    (verdict
       (t ~route:"google-transcription" ~model:"gemini-3.5-transcribe"
          ~speakers:2 ())
    = ("Unsupported", Some "media.speakers"));
  check "deepgram start"
    (verdict (t ~route:"deepgram-transcription" ~model:"nova-3" ~start_job:true ())
    = ("Unsupported", Some "transcription.start"));
  check "deepgram http body"
    (verdict
       (t ~route:"deepgram-transcription" ~model:"nova-3" ~http_body:true ())
    = ("InvalidRequest", None));
  check "openai url audio"
    (verdict
       (t ~route:"openai-transcription" ~model:"gpt-transcribe"
          ~audio_kind:"url" ())
    = ("InvalidRequest", None));
  check "assembly ref audio"
    (verdict
       (t ~route:"assemblyai-transcription" ~model:"universal-3-5-pro"
          ~audio_kind:"ref" ())
    = ("InvalidRequest", None));
  check "unknown audio type"
    (verdict
       (t ~route:"openai-transcription" ~model:"gpt-transcribe"
          ~audio_media_type:"audio/x-unknown" ())
    = ("InvalidRequest", None));
  check "google non-transcribe model"
    (verdict (t ~route:"google-transcription" ~model:"gemini-3.6-flash" ())
    = ("Unsupported", Some "transcription.model"));
  check "whisper word ok"
    (verdict
       (t ~route:"openai-transcription" ~model:"whisper-1" ~timestamps:"word" ())
    = ("Ok", None));
  check "speakers non-positive"
    (verdict
       (t ~route:"assemblyai-transcription" ~model:"universal-3-5-pro"
          ~speakers:0 ())
    = ("InvalidRequest", None));
  check "assembly cancel unsupported"
    (match J.transcription_cancel "assemblyai-transcription" with
     | Error e -> e.tag = "Unsupported"
     | Ok () -> false);
  check "speaker labels from count"
    (J.assemblyai_speaker_labels ~diarize:false ~speakers:(Some 2));

  (* --- transcription stream --- *)
  (match
     J.collect_transcription
       [
         {|{"type":"transcript.text.delta","delta":"Hi"}|};
         {|{"type":"transcript.text.future","payload":1}|};
         {|{"type":"transcript.text.done","text":"Hi"}|};
         "[DONE]";
       ]
   with
   | Ok [ J.Text_delta "Hi"; J.Finish { text = "Hi"; _ } ] -> ()
   | _ -> failwith "FAIL: stream events");
  (match
     J.collect_transcription
       [
         {|{"type":"transcript.text.delta","delta":"Hi"}|};
         {|{"type":"error","error":{"type":"server_error","message":"The server had an error"}}|};
       ]
   with
   | Error e ->
       check "stream error tag" (e.tag = "Provider");
       check "stream error message" (e.message = "The server had an error")
   | Ok _ -> failwith "FAIL: stream error");
  (match
     J.collect_transcription
       [
         {|{"type":"transcript.text.segment","id":"seg_0","text":" Hello","start":0.25,"end":0.7,"speaker":"A"}|};
         {|{"type":"transcript.text.segment","id":"seg_1","text":" there.","start":0.7,"end":1.25,"speaker":"B"}|};
         {|{"type":"transcript.text.done","text":"Hello there.","usage":{"type":"duration","seconds":2}}|};
       ]
   with
   | Ok
       [
         J.Segment { text = "Hello"; speaker = Some "A"; _ };
         J.Segment { text = "there."; speaker = Some "B"; _ };
         J.Finish { text = "Hello there."; segments; duration_seconds = Some 2. };
       ] ->
       check "finish segments" (List.length segments = 2)
   | _ -> failwith "FAIL: diarized stream");
  check "incomplete stream"
    (match
       J.collect_transcription [ {|{"type":"transcript.text.delta","delta":"Hi"}|} ]
     with
     | Error e -> e.tag = "Provider"
     | Ok _ -> false);
  let segments, language =
    J.decode_verbose_transcription
      (j
         {|{"text":"Hello there.","language":"English","duration":1.25,"segments":[{"id":0,"text":" Hello","start":0.25,"end":0.7},{"id":1,"text":" there.","start":0.7,"end":1.25}]}|})
  in
  check "verbose segments"
    (List.map (fun (s : J.segment) -> s.text) segments = [ "Hello"; "there." ]);
  check "verbose language" (language = Some "english");

  (* --- xAI video body --- *)
  let body =
    match
      J.xai_video_body
        (J.video_options ~model:"grok-imagine-video-1.5"
           ~prompt:"Make the water crash down"
           ~start_frame:(J.frame_url ~media_type:"image/png" "data:image/png;base64,AQID")
           ~end_frame:(J.frame_url "https://example.test/last.png")
           ~references:
             [
               J.frame_ref "file_1";
               J.frame_url ~media_type:"audio/mpeg"
                 "https://example.test/voice.mp3";
             ]
           ~duration:10. ~aspect:"16:9" ~resolution:"720p" ~sound:false
           ~native:(j {|{"future_option":true}|})
           ())
    with
    | Ok body -> body
    | Error e -> failwith ("FAIL video body: " ^ e.message)
  in
  eq "xai body" body
    (j
       {|{"model":"grok-imagine-video-1.5","prompt":"Make the water crash down","image":{"url":"data:image/png;base64,AQID"},"last_frame":{"url":"https://example.test/last.png"},"reference_images":[{"file_id":"file_1"}],"reference_audios":[{"url":"https://example.test/voice.mp3"}],"duration":10,"aspect_ratio":"16:9","resolution":"720p","generate_audio":false,"future_option":true}|});
  let aspect_of options =
    match J.xai_video_body options with
    | Ok body -> Json.find "aspect_ratio" body
    | Error _ -> None
  in
  check "aspect auto with start dropped"
    (aspect_of
       (J.video_options ~model:"m" ~prompt:"x"
          ~start_frame:(J.frame_url "https://example.test/first.png")
          ~aspect:"auto" ())
    = None);
  check "aspect auto kept"
    (aspect_of (J.video_options ~model:"m" ~prompt:"x" ~aspect:"auto" ())
    = Some (Json.String "auto"));
  check "edit path"
    (J.xai_video_path (Some (j {|{"mode":"edit","video":{"url":"u"}}|}))
    = "/videos/edits");
  check "extend path"
    (J.xai_video_path (Some (j {|{"mode":"extend"}|})) = "/videos/extensions");
  (match
     J.xai_video_body
       (J.video_options ~model:"m" ~prompt:"brighter"
          ~native:(j {|{"mode":"edit","video":{"url":"https://example.test/in.mp4"}}|})
          ())
   with
   | Ok body ->
       eq "edit body" body
         (j {|{"model":"m","prompt":"brighter","video":{"url":"https://example.test/in.mp4"}}|})
   | Error _ -> failwith "FAIL edit body");
  check "reference video rejected"
    (match
       J.xai_video_body
         (J.video_options ~model:"m" ~prompt:"x"
            ~references:
              [
                J.frame_url ~media_type:"video/mp4"
                  "https://example.test/motion.mp4";
              ]
            ())
     with
     | Error e -> e.tag = "Unsupported"
     | Ok _ -> false);
  check "non-image frame rejected"
    (match
       J.xai_video_body
         (J.video_options ~model:"m" ~prompt:"x"
            ~start_frame:
              (J.frame_url ~media_type:"video/mp4" "data:video/mp4;base64,AAAA")
            ())
     with
     | Error e ->
         e.tag = "InvalidRequest"
         && e.message = "expected an image, got video/mp4"
     | Ok _ -> false);
  check "unknown frame sent"
    (match
       J.xai_video_body
         (J.video_options ~model:"m" ~prompt:"x"
            ~start_frame:(J.frame_url "https://example.test/frame?id=7")
            ~end_frame:(J.frame_ref "file_1") ())
     with
     | Ok body ->
         Json.find "image" body
         = Some (j {|{"url":"https://example.test/frame?id=7"}|})
         && Json.find "last_frame" body = Some (j {|{"file_id":"file_1"}|})
     | Error _ -> false);
  List.iter
    (fun duration ->
      check "bad duration"
        (match
           J.xai_video_body
             (J.video_options ~model:"m" ~prompt:"x" ~duration ())
         with
         | Error e -> e.tag = "InvalidRequest"
         | Ok _ -> false))
    [ 0.; -1.; Float.infinity ];
  (* status / result *)
  let running =
    J.parse_video_status
      (j
         {|{"status":"pending","progress":43.5,"window":2,"total_windows":5,"rendered_s":13,"eta_s":82,"phase":"refining","refine_step":2,"refine_total":4,"preview_urls":["https://video.test/window-1.mp4","https://video.test/window-2.mp4"]}|})
  in
  check "status running" (running.status = "running");
  check "status progress" (running.progress = Some 0.435);
  check "status window" (running.window = Some 2 && running.total_windows = Some 5);
  check "status phase" (running.phase = Some "refining");
  check "status previews" (List.length running.preview_urls = 2);
  check "status completed"
    ((J.parse_video_status (j {|{"status":"completed"}|})).status = "completed");
  check "job id encoded" (J.encode_job_id "../files?x=1" = "..%2Ffiles%3Fx%3D1");
  (match
     J.parse_video_result ~id:"req_1" ~model:"grok-imagine-video-1.5"
       (j
          {|{"status":"done","video":{"url":"https://vidgen.x.ai/out.mp4","duration":10,"respect_moderation":true},"model":"grok-imagine-video-1.5"}|})
   with
   | Ok result ->
       eq "video result" result
         (j
            {|{"videos":[{"source":{"type":"url","url":"https://vidgen.x.ai/out.mp4","mediaType":"video/mp4"},"info":{"durationSeconds":10}}],"native":{"xai":{"requestId":"req_1","model":"grok-imagine-video-1.5","respectModeration":true}}}|})
   | Error e -> failwith ("FAIL video result: " ^ e.message));
  check "result before finish"
    (match
       J.parse_video_result ~id:"req_1" ~model:"m"
         (j {|{"status":"pending","progress":40}|})
     with
     | Error e ->
         e.tag = "JobIncomplete"
         && e.message
            = "xAI Video generation req_1 has not finished; await it before reading the result"
     | Ok _ -> false);

  (* --- promise client --- *)
  check "default no dispose"
    (match J.promise_dispose J.default_promise_client with
     | Error _ -> true
     | Ok () -> false);
  let client = J.promise_client () in
  check "check ok" (J.promise_check client = Ok ());
  check "aborted rejects"
    (match J.promise_check ~aborted:true ~abort_reason:"user abort" client with
     | Error e -> e.message = "user abort"
     | Ok () -> false);
  check "dispose ok" (J.promise_dispose client = Ok ());
  check "dispose idempotent" (J.promise_dispose client = Ok ());
  check "disposed rejects"
    (match J.promise_check client with
     | Error e -> e.tag = "InvalidRequest"
     | Ok () -> false);
  check "text built rejected"
    (match
       J.promise_text_input ~built_request:true ~has_tools:false
         ~has_tool_choice:false
     with
     | Error e -> e.tag = "InvalidRequest"
     | Ok () -> false);
  check "text plain ok"
    (J.promise_text_input ~built_request:false ~has_tools:false
       ~has_tool_choice:false
    = Ok ());

  (* --- loop collect incomplete --- *)
  check "collect no finish"
    (match Ai_loop.collect [ Ai_loop.Step_start ] with
     | Error _ -> true
     | Ok _ -> false);
  print_endline "test_ut_ai17 ok"
