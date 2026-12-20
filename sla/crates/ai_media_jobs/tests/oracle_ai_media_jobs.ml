(* Oracle for ai_media_jobs differential: real lib modules
   (json.ml, ai_media_jobs.ml) plus the verbatim Provider_media
   stub in provider_media.ml. Mirrors ai_media_jobs_harness.sla
   case-for-case. *)

open Ai_media_jobs

let q s = Json.to_string (Json.String s)
let f x = Printf.sprintf "%g" x
let opt_f = function Some x -> f x | None -> "-"
let opt_i = function Some x -> string_of_int x | None -> "-"
let opt_s = function Some s -> q s | None -> "-"
let opt_json = function Some j -> Json.to_string j | None -> "-"
let opt_plain = function Some s -> s | None -> "-"

let err_str (e : ai_error) =
  Printf.sprintf "ERR %s %s %s" e.tag
    (match e.operation with Some op -> op | None -> "-")
    (q e.message)

let unit_str = function Ok () -> "OK" | Error e -> err_str e
let jsonres_str = function
  | Ok j -> "OK " ^ Json.to_string j
  | Error e -> err_str e

let line label body = Printf.printf "%s => %s\n" label body

let j s =
  match Json.parse s with
  | Ok v -> v
  | Error _ -> Json.String "PARSEFAIL"

let seg_str (s : segment) =
  Printf.sprintf "seg(%s,%s,%s,%s)" (q s.text) (f s.start_seconds)
    (f s.end_seconds) (opt_s s.speaker)

let segs_str segs =
  "[" ^ String.concat ";" (List.map seg_str segs) ^ "]"

let event_str = function
  | Text_delta d -> Printf.sprintf "delta(%s)" (q d)
  | Segment s -> seg_str s
  | Finish fin ->
      Printf.sprintf "finish(%s,%s,%s)" (q fin.text)
        (segs_str fin.segments) (opt_f fin.duration_seconds)
  | Ignored -> "ignored"

let event_res_str = function
  | Ok e -> "OK " ^ event_str e
  | Error e -> err_str e

let collect_str = function
  | Ok events ->
      "OK [" ^ String.concat ";" (List.map event_str events) ^ "]"
  | Error e -> err_str e

let bool_str b = if b then "true" else "false"

let status_str (st : video_status) =
  Printf.sprintf
    "status=%s progress=%s window=%s total_windows=%s rendered=%s eta=%s phase=%s refine=%s/%s previews=[%s]"
    st.status (opt_f st.progress) (opt_i st.window)
    (opt_i st.total_windows) (opt_f st.rendered_seconds)
    (opt_f st.eta_seconds) (opt_s st.phase) (opt_i st.refine_step)
    (opt_i st.refine_total)
    (String.concat "," (List.map q st.preview_urls))

let vr_str ~mask_expires = function
  | Error e -> err_str e
  | Ok (v : video_result) ->
      let exp =
        if mask_expires then
          match v.expires_at_ms with Some _ -> "some" | None -> "-"
        else opt_f v.expires_at_ms
      in
      Printf.sprintf "OK url=%s data=%s mime=%s exp=%s dur=%s usage=%s native=%s"
        (opt_s v.url) (opt_s v.data) v.mime exp
        (opt_f v.duration_seconds) (opt_json v.usage) (opt_json v.native)

let cancel_str = function
  | Ok (m, p) -> Printf.sprintf "OK %s %s" m p
  | Error e -> err_str e

let t_opts ~route ~model ?(diarize = false) ?timestamps ?prompt ?speakers
    ?(start_job = false) ?(audio_kind = "bytes") ?audio_media_type
    ?(http_body = false) () =
  transcription_options ~diarize ?timestamps ?prompt ?speakers ~start_job
    ~audio_kind ?audio_media_type ~http_body ~route ~model ()

let v_opts ~provider ~model ~prompt ?start_frame ?end_frame
    ?(references = []) ?duration ?aspect ?resolution ?sound ?native () =
  video_options ~provider ?start_frame ?end_frame ~references ?duration
    ?aspect ?resolution ?sound ?native ~model ~prompt ()

let fr_url ?media_type ?provider url = frame_url ?media_type ?provider url
let fr_ref ?media_type ?provider id = frame_ref ?media_type ?provider id

let () =
  (* contains *)
  line "contains-empty" (bool_str (contains "abc" ""));
  line "contains-hit" (bool_str (contains "abc" "bc"));
  line "contains-miss" (bool_str (contains "abc" "d"));
  line "contains-longer" (bool_str (contains "ab" "abc"));
  line "contains-empty-hay" (bool_str (contains "" "a"));
  (* validate_transcription *)
  line "vt-openai-ok"
    (unit_str (validate_transcription (t_opts ~route:"openai-transcription" ~model:"whisper-1" ())));
  line "vt-openai-diarize-bad"
    (unit_str (validate_transcription (t_opts ~route:"openai-transcription" ~model:"whisper-1" ~diarize:true ())));
  line "vt-openai-diarize-ok"
    (unit_str (validate_transcription (t_opts ~route:"openai-transcription" ~model:"gpt-4o-transcribe-diarize" ~diarize:true ())));
  line "vt-openai-word-bad"
    (unit_str (validate_transcription (t_opts ~route:"openai-transcription" ~model:"gpt-4o-transcribe" ~timestamps:"word" ())));
  line "vt-openai-word-ok"
    (unit_str (validate_transcription (t_opts ~route:"openai-transcription" ~model:"whisper-1" ~timestamps:"word" ())));
  line "vt-openai-segment-ts"
    (unit_str (validate_transcription (t_opts ~route:"openai-transcription" ~model:"gpt-4o-transcribe" ~timestamps:"segment" ())));
  line "vt-openai-prompt-diarize"
    (unit_str (validate_transcription (t_opts ~route:"openai-transcription" ~model:"gpt-4o-transcribe-diarize" ~prompt:"hi" ())));
  line "vt-openai-prompt-ok"
    (unit_str (validate_transcription (t_opts ~route:"openai-transcription" ~model:"whisper-1" ~prompt:"hi" ())));
  line "vt-openai-url"
    (unit_str (validate_transcription (t_opts ~route:"openai-transcription" ~model:"whisper-1" ~audio_kind:"url" ())));
  line "vt-openai-badtype"
    (unit_str (validate_transcription (t_opts ~route:"openai-transcription" ~model:"whisper-1" ~audio_media_type:"audio/xyz" ())));
  line "vt-openai-type-upper"
    (unit_str (validate_transcription (t_opts ~route:"openai-transcription" ~model:"whisper-1" ~audio_media_type:"AUDIO/WAV" ())));
  line "vt-openai-ref-kind"
    (unit_str (validate_transcription (t_opts ~route:"openai-transcription" ~model:"whisper-1" ~audio_kind:"ref" ())));
  line "vt-speakers-zero"
    (unit_str (validate_transcription (t_opts ~route:"openai-transcription" ~model:"whisper-1" ~diarize:true ~speakers:0 ())));
  line "vt-speakers-neg"
    (unit_str (validate_transcription (t_opts ~route:"unknown-route" ~model:"m" ~speakers:(-3) ())));
  line "vt-speakers-pos"
    (unit_str (validate_transcription (t_opts ~route:"unknown-route" ~model:"m" ~speakers:2 ())));
  line "vt-deepgram-start"
    (unit_str (validate_transcription (t_opts ~route:"deepgram-transcription" ~model:"nova" ~start_job:true ())));
  line "vt-deepgram-prompt"
    (unit_str (validate_transcription (t_opts ~route:"deepgram-transcription" ~model:"nova" ~prompt:"p" ())));
  line "vt-deepgram-body"
    (unit_str (validate_transcription (t_opts ~route:"deepgram-transcription" ~model:"nova" ~http_body:true ())));
  line "vt-deepgram-ok"
    (unit_str (validate_transcription (t_opts ~route:"deepgram-transcription" ~model:"nova" ~diarize:true ~timestamps:"word" ~speakers:3 ~audio_kind:"url" ~audio_media_type:"audio/xyz" ())));
  line "vt-google-model"
    (unit_str (validate_transcription (t_opts ~route:"google-transcription" ~model:"gemini-flash" ())));
  line "vt-google-speakers"
    (unit_str (validate_transcription (t_opts ~route:"google-transcription" ~model:"gemini-transcribe" ~speakers:2 ())));
  line "vt-google-ok"
    (unit_str (validate_transcription (t_opts ~route:"google-transcription" ~model:"gemini-transcribe" ~prompt:"p" ())));
  line "vt-assembly-ref"
    (unit_str (validate_transcription (t_opts ~route:"assemblyai-transcription" ~model:"best" ~audio_kind:"ref" ())));
  line "vt-assembly-ok"
    (unit_str (validate_transcription (t_opts ~route:"assemblyai-transcription" ~model:"best" ~prompt:"p" ~audio_kind:"url" ())));
  line "vt-eleven-prompt"
    (unit_str (validate_transcription (t_opts ~route:"elevenlabs-transcription" ~model:"scribe" ~prompt:"p" ())));
  line "vt-eleven-ok"
    (unit_str (validate_transcription (t_opts ~route:"elevenlabs-transcription" ~model:"scribe" ())));
  line "vt-unknown-ok"
    (unit_str (validate_transcription (t_opts ~route:"" ~model:"" ())));
  line "tc-assembly" (unit_str (transcription_cancel "assemblyai-transcription"));
  line "tc-openai" (unit_str (transcription_cancel "openai-transcription"));
  line "tc-empty" (unit_str (transcription_cancel ""));
  line "labels-ff" (bool_str (assemblyai_speaker_labels ~diarize:false ~speakers:None));
  line "labels-ft" (bool_str (assemblyai_speaker_labels ~diarize:false ~speakers:(Some 2)));
  line "labels-tf" (bool_str (assemblyai_speaker_labels ~diarize:true ~speakers:None));
  line "labels-tt" (bool_str (assemblyai_speaker_labels ~diarize:true ~speakers:(Some 2)));
  (* decode_transcription_event *)
  line "ev-done" (event_res_str (decode_transcription_event "  [DONE]  "));
  line "ev-badjson" (event_res_str (decode_transcription_event "{oops"));
  line "ev-empty" (event_res_str (decode_transcription_event ""));
  line "ev-delta" (event_res_str (decode_transcription_event "{\"type\":\"transcript.text.delta\",\"delta\":\"hel\"}"));
  line "ev-delta-missing" (event_res_str (decode_transcription_event "{\"type\":\"transcript.text.delta\"}"));
  line "ev-delta-num" (event_res_str (decode_transcription_event "{\"type\":\"transcript.text.delta\",\"delta\":5}"));
  line "ev-segment" (event_res_str (decode_transcription_event "{\"type\":\"transcript.text.segment\",\"text\":\" hi there \",\"start\":0.5,\"end\":2,\"speaker\":\"A\"}"));
  line "ev-segment-noend" (event_res_str (decode_transcription_event "{\"type\":\"transcript.text.segment\",\"text\":\"x\",\"start\":0}"));
  line "ev-segment-strnum" (event_res_str (decode_transcription_event "{\"type\":\"transcript.text.segment\",\"text\":\"x\",\"start\":\"0\",\"end\":1}"));
  line "ev-segment-nospeaker" (event_res_str (decode_transcription_event "{\"type\":\"transcript.text.segment\",\"text\":\"x\",\"start\":1.25,\"end\":1.5,\"speaker\":7}"));
  line "ev-done-full" (event_res_str (decode_transcription_event "{\"type\":\"transcript.text.done\",\"text\":\"all\",\"usage\":{\"seconds\":12.5}}"));
  line "ev-done-bare" (event_res_str (decode_transcription_event "{\"type\":\"transcript.text.done\"}"));
  line "ev-done-usage-str" (event_res_str (decode_transcription_event "{\"type\":\"transcript.text.done\",\"text\":9,\"usage\":{\"seconds\":\"3\"}}"));
  line "ev-error" (event_res_str (decode_transcription_event "{\"type\":\"error\",\"error\":{\"message\":\"boom\"}}"));
  line "ev-error-bare" (event_res_str (decode_transcription_event "{\"type\":\"error\"}"));
  line "ev-error-nummsg" (event_res_str (decode_transcription_event "{\"type\":\"error\",\"error\":{\"message\":3}}"));
  line "ev-unknown" (event_res_str (decode_transcription_event "{\"type\":\"ping\"}"));
  line "ev-notype" (event_res_str (decode_transcription_event "{\"delta\":\"x\"}"));
  line "ev-array" (event_res_str (decode_transcription_event "[1,2]"));
  line "ev-jsonc" (event_res_str (decode_transcription_event "// c\n{\"type\":\"transcript.text.delta\",\"delta\":\"y\",}"));
  line "ev-blockcomment" (event_res_str (decode_transcription_event "/*x*/{\"type\":\"transcript.text.delta\",\"delta\":\"z\"}"));
  (* collect_transcription *)
  line "collect-full"
    (collect_str
       (collect_transcription
          [
            "{\"type\":\"transcript.text.delta\",\"delta\":\"a\"}";
            "{\"type\":\"transcript.text.segment\",\"text\":\"s1\",\"start\":0,\"end\":1}";
            "{\"type\":\"transcript.text.segment\",\"text\":\"s2\",\"start\":1,\"end\":2,\"speaker\":\"B\"}";
            "{\"type\":\"transcript.text.done\",\"text\":\"s1s2\",\"usage\":{\"seconds\":2}}";
            "{\"type\":\"transcript.text.delta\",\"delta\":\"late\"}";
          ]));
  line "collect-incomplete"
    (collect_str
       (collect_transcription
          [ "{\"type\":\"transcript.text.delta\",\"delta\":\"a\"}" ]));
  line "collect-empty" (collect_str (collect_transcription []));
  line "collect-error"
    (collect_str
       (collect_transcription
          [
            "{\"type\":\"transcript.text.delta\",\"delta\":\"a\"}";
            "{\"type\":\"error\",\"error\":{\"message\":\"mid\"}}";
            "{\"type\":\"transcript.text.done\",\"text\":\"t\"}";
          ]));
  line "collect-ignored"
    (collect_str
       (collect_transcription
          [
            "[DONE]";
            "garbage";
            "{\"type\":\"transcript.text.done\",\"text\":\"t\"}";
          ]));
  line "collect-done-first"
    (collect_str
       (collect_transcription
          [
            "{\"type\":\"transcript.text.done\",\"text\":\"first\"}";
            "{\"type\":\"error\",\"error\":{\"message\":\"never\"}}";
          ]));
  (* decode_verbose *)
  let v1s, v1l =
    decode_verbose_transcription
      (j "{\"segments\":[{\"text\":\" a \",\"start\":0,\"end\":1},{\"text\":\"b\",\"start\":1},{\"text\":\"c\",\"start\":2,\"end\":3,\"speaker\":\"S\"}],\"language\":\"EN\"}")
  in
  line "verbose-full" (segs_str v1s ^ " lang=" ^ opt_s v1l);
  let v2s, v2l = decode_verbose_transcription (j "{\"language\":5}") in
  line "verbose-bare" (segs_str v2s ^ " lang=" ^ opt_s v2l);
  let v3s, v3l =
    decode_verbose_transcription (j "{\"segments\":\"no\",\"language\":\"fr\"}")
  in
  line "verbose-strsegs" (segs_str v3s ^ " lang=" ^ opt_s v3l);
  (* frame_json / validate_frame *)
  line "fj-url" (Json.to_string (frame_json (fr_url "http://x/y.png")));
  line "fj-ref" (Json.to_string (frame_json (fr_ref "f1")));
  line "fj-both"
    (Json.to_string
       (frame_json
          { url = Some "u"; file_id = Some "f"; media_type = None; provider = None }));
  line "fj-none"
    (Json.to_string
       (frame_json
          { url = None; file_id = None; media_type = None; provider = None }));
  line "vf-image" (unit_str (validate_frame (fr_url ~media_type:"image/png" "u")));
  line "vf-upper" (unit_str (validate_frame (fr_url ~media_type:"IMAGE/JPEG" "u")));
  line "vf-video" (unit_str (validate_frame (fr_url ~media_type:"video/mp4" "u")));
  line "vf-short" (unit_str (validate_frame (fr_url ~media_type:"img" "u")));
  line "vf-none" (unit_str (validate_frame (fr_url "u")));
  line "vf-exact6" (unit_str (validate_frame (fr_url ~media_type:"image/" "u")));
  (* xai path *)
  line "xp-edit" (xai_video_path (Some (j "{\"mode\":\"edit\"}")));
  line "xp-extend" (xai_video_path (Some (j "{\"mode\":\"extend\"}")));
  line "xp-other" (xai_video_path (Some (j "{\"mode\":\"gen\"}")));
  line "xp-none" (xai_video_path None);
  line "xp-nonobj" (xai_video_path (Some (j "\"edit\"")));
  line "xp-modenum" (xai_video_path (Some (j "{\"mode\":3}")));
  (* xai body *)
  line "xb-basic"
    (jsonres_str (xai_video_body (v_opts ~provider:"xai" ~model:"grok-video" ~prompt:"a cat" ())));
  line "xb-full"
    (jsonres_str
       (xai_video_body
          (v_opts ~provider:"xai" ~model:"m" ~prompt:"p"
             ~start_frame:(fr_url ~media_type:"image/png" "http://i/1.png")
             ~end_frame:(fr_ref "end1")
             ~references:
               [
                 fr_url "http://i/r.png";
                 fr_ref ~media_type:"audio/mp3" "aud1";
               ]
             ~duration:5.5 ~aspect:"16:9" ~resolution:"720p" ~sound:true ())));
  line "xb-dur0"
    (jsonres_str (xai_video_body (v_opts ~provider:"xai" ~model:"m" ~prompt:"p" ~duration:0. ())));
  line "xb-durneg"
    (jsonres_str (xai_video_body (v_opts ~provider:"xai" ~model:"m" ~prompt:"p" ~duration:(-2.) ())));
  line "xb-durnan"
    (jsonres_str (xai_video_body (v_opts ~provider:"xai" ~model:"m" ~prompt:"p" ~duration:nan ())));
  line "xb-durinf"
    (jsonres_str (xai_video_body (v_opts ~provider:"xai" ~model:"m" ~prompt:"p" ~duration:infinity ())));
  line "xb-startbad"
    (jsonres_str
       (xai_video_body
          (v_opts ~provider:"xai" ~model:"m" ~prompt:"p"
             ~start_frame:(fr_url ~media_type:"video/mp4" "u") ())));
  line "xb-endbad"
    (jsonres_str
       (xai_video_body
          (v_opts ~provider:"xai" ~model:"m" ~prompt:"p"
             ~end_frame:(fr_url ~media_type:"audio/mp3" "u") ())));
  line "xb-refvideo"
    (jsonres_str
       (xai_video_body
          (v_opts ~provider:"xai" ~model:"m" ~prompt:"p"
             ~references:[ fr_url ~media_type:"video/mp4" "u" ] ())));
  line "xb-auto-start"
    (jsonres_str
       (xai_video_body
          (v_opts ~provider:"xai" ~model:"m" ~prompt:"p" ~start_frame:(fr_url "u")
             ~aspect:"auto" ())));
  line "xb-auto-nostart"
    (jsonres_str
       (xai_video_body (v_opts ~provider:"xai" ~model:"m" ~prompt:"p" ~aspect:"auto" ())));
  line "xb-audio-upper"
    (jsonres_str
       (xai_video_body
          (v_opts ~provider:"xai" ~model:"m" ~prompt:"p"
             ~references:[ fr_url ~media_type:"AUDIO/MP3" "http://a/x" ] ())));
  line "xb-audio-none"
    (jsonres_str
       (xai_video_body
          (v_opts ~provider:"xai" ~model:"m" ~prompt:"p"
             ~references:
               [
                 { url = None; file_id = None; media_type = None; provider = None };
               ]
             ())));
  line "xb-native"
    (jsonres_str
       (xai_video_body
          (v_opts ~provider:"xai" ~model:"m" ~prompt:"p"
             ~native:(j "{\"mode\":\"edit\",\"model\":\"override\",\"extra\":{\"a\":1},\"video\":\"v\"}")
             ())));
  line "xb-native-nonobj"
    (jsonres_str
       (xai_video_body (v_opts ~provider:"xai" ~model:"m" ~prompt:"p" ~native:(j "[1]") ())));
  line "xb-sound-false"
    (jsonres_str
       (xai_video_body
          (v_opts ~provider:"xai" ~model:"m" ~prompt:"p" ~duration:10. ~sound:false ())));
  (* parse_video_status *)
  line "ps-done"
    (status_str
       (parse_video_status
          (j "{\"status\":\"done\",\"progress\":50,\"window\":3.7,\"total_windows\":10,\"rendered_s\":12.5,\"eta_s\":30,\"phase\":\"render\",\"refine_step\":1,\"refine_total\":4,\"preview_urls\":[\"a\",5,\"b\"]}")));
  line "ps-completed" (status_str (parse_video_status (j "{\"status\":\"completed\",\"progress\":100}")));
  line "ps-failed" (status_str (parse_video_status (j "{\"status\":\"failed\"}")));
  line "ps-error" (status_str (parse_video_status (j "{\"status\":\"error\"}")));
  line "ps-cancelled" (status_str (parse_video_status (j "{\"status\":\"cancelled\"}")));
  line "ps-canceled" (status_str (parse_video_status (j "{\"status\":\"canceled\"}")));
  line "ps-expired-cancel" (status_str (parse_video_status (j "{\"status\":\"expired\",\"phase\":\"Cancelled\"}")));
  line "ps-expired-run" (status_str (parse_video_status (j "{\"status\":\"expired\",\"phase\":\"render\"}")));
  line "ps-unknown" (status_str (parse_video_status (j "{\"status\":\"queued\",\"progress\":101}")));
  line "ps-bare" (status_str (parse_video_status (j "{}")));
  line "ps-negprogress" (status_str (parse_video_status (j "{\"status\":\"running\",\"progress\":-5,\"window\":-2.9}")));
  line "ps-strprogress" (status_str (parse_video_status (j "{\"status\":\"running\",\"progress\":\"50\"}")));
  (* parse_video_result *)
  line "pr-running" (jsonres_str (parse_video_result ~id:"job1" ~model:"m" (j "{\"status\":\"running\"}")));
  line "pr-full" (jsonres_str (parse_video_result ~id:"job1" ~model:"m" (j "{\"status\":\"done\",\"video\":{\"url\":\"http://v/x.mp4\",\"duration\":8.5,\"respect_moderation\":true}}")));
  line "pr-nomod" (jsonres_str (parse_video_result ~id:"job1" ~model:"m" (j "{\"status\":\"completed\",\"video\":{\"url\":\"u\"}}")));
  line "pr-modfalse" (jsonres_str (parse_video_result ~id:"job1" ~model:"m" (j "{\"status\":\"done\",\"video\":{\"url\":\"u\",\"respect_moderation\":false}}")));
  line "pr-novideo" (jsonres_str (parse_video_result ~id:"job1" ~model:"m" (j "{\"status\":\"done\"}")));
  line "pr-urlnum" (jsonres_str (parse_video_result ~id:"job1" ~model:"m" (j "{\"status\":\"done\",\"video\":{\"url\":7}}")));
  line "pr-failed" (jsonres_str (parse_video_result ~id:"job1" ~model:"m" (j "{\"status\":\"failed\"}")));
  (* encode_job_id *)
  line "enc-mixed" (encode_job_id "a/b c+d~e.f_g-h");
  line "enc-utf8" (encode_job_id "é");
  line "enc-empty" (encode_job_id "");
  line "enc-pct" (encode_job_id "100%");
  line "enc-query" (encode_job_id "id?x=1&y=2");
  (* frame kind / media type / data parts / http *)
  line "fk-video" (frame_kind (fr_url ~media_type:"video/mp4" "u"));
  line "fk-audio" (frame_kind (fr_url ~media_type:"AUDIO/MPEG" "u"));
  line "fk-text" (frame_kind (fr_url ~media_type:"text/plain" "u"));
  line "fk-data-png" (frame_kind (fr_url "data:image/png;base64,AAAA"));
  line "fk-data-video" (frame_kind (fr_url "data:video/mp4;base64,AAAA"));
  line "fk-data-nosemi" (frame_kind (fr_url "data:video/mp4"));
  line "fk-data-empty" (frame_kind (fr_url "data:;base64,AA"));
  line "fk-ext-mp4" (frame_kind (fr_url "http://x/V.MP4"));
  line "fk-ext-query" (frame_kind (fr_url "http://x/v.mp4?tok=1"));
  line "fk-ext-mp3" (frame_kind (fr_url "http://x/a.mp3"));
  line "fk-ext-webm" (frame_kind (fr_url "http://x/a.webm"));
  line "fk-file" (frame_kind (fr_ref "f"));
  line "fk-short" (frame_kind (fr_url "data:"));
  line "fmt-media" (opt_plain (frame_media_type (fr_url ~media_type:"image/gif" "u")));
  line "fmt-data" (opt_plain (frame_media_type (fr_url "data:image/jpeg;base64,AA")));
  line "fmt-data-nosemi" (opt_plain (frame_media_type (fr_url "data:image/jpeg")));
  line "fmt-plain" (opt_plain (frame_media_type (fr_url "http://x/a.png")));
  (match data_url_parts "data:image/png;base64,AAAA" with
   | Some (m, d) -> line "dp-full" (m ^ "|" ^ d)
   | None -> line "dp-full" "none");
  (match data_url_parts "data:,xyz" with
   | Some (m, d) -> line "dp-empty-mime" (m ^ "|" ^ d)
   | None -> line "dp-empty-mime" "none");
  (match data_url_parts "data:text/plain,hello,world" with
   | Some (m, d) -> line "dp-comma-data" (m ^ "|" ^ d)
   | None -> line "dp-comma-data" "none");
  line "dp-none" (bool_str (data_url_parts "data:image/png;base64" <> None));
  line "http-yes" (bool_str (is_http_url "http://x"));
  line "http-bare" (bool_str (is_http_url "http://"));
  line "https-yes" (bool_str (is_http_url "https://a"));
  line "https-bare" (bool_str (is_http_url "https://"));
  line "http-ftp" (bool_str (is_http_url "ftp://x"));
  line "http-upper" (bool_str (is_http_url "HTTP://x"));
  (* merge_json *)
  line "merge-nested"
    (Json.to_string
       (merge_json (j "{\"a\":{\"x\":1,\"y\":2},\"b\":[1]}")
          (j "{\"a\":{\"y\":3,\"z\":4},\"b\":[2],\"c\":null}")));
  line "merge-overlay-scalar"
    (Json.to_string (merge_json (j "{\"a\":1}") (j "5")));
  line "merge-base-scalar"
    (Json.to_string (merge_json (j "5") (j "{\"a\":1}")));
  line "merge-dup-base"
    (Json.to_string
       (merge_json (j "{\"a\":{\"x\":1},\"a\":{\"y\":2}}") (j "{\"a\":{\"z\":3}}")));
  line "merge-dup-overlay"
    (Json.to_string (merge_json (j "{\"a\":1}") (j "{\"a\":2,\"a\":3}")));
  line "merge-obj-to-scalar"
    (Json.to_string (merge_json (j "{\"a\":{\"x\":1}}") (j "{\"a\":7}")));
  line "merge-native-nonobj"
    (Json.to_string
       (Json.Object (merge_native_fields [ ("a", Json.Number "1") ] (Some (j "\"x\"")))));
  line "merge-native-none"
    (Json.to_string
       (Json.Object (merge_native_fields [ ("a", Json.Number "1") ] None)));
  (* google body *)
  line "gb-text"
    (jsonres_str (google_video_body (v_opts ~provider:"google" ~model:"veo" ~prompt:"waves" ())));
  line "gb-endonly"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~end_frame:(fr_url "data:image/png;base64,AA") ())));
  line "gb-data"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~start_frame:(fr_url "data:image/png;base64,AAAA") ())));
  line "gb-data-override"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~start_frame:(fr_url ~media_type:"image/jpeg" "data:image/png;base64,AAAA")
             ())));
  line "gb-data-nocomma"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~start_frame:(fr_url "data:image/png;base64") ())));
  line "gb-http-image"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~start_frame:(fr_url "http://x/a.png") ())));
  line "gb-http-video"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~start_frame:(fr_url "https://x/v.mp4") ())));
  line "gb-ref-google"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~start_frame:(fr_ref ~provider:"google" "files/1") ())));
  line "gb-ref-noprovider"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~start_frame:(fr_ref ~media_type:"video/mp4" "files/2") ())));
  line "gb-ref-foreign"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~start_frame:(fr_ref ~provider:"openai" "f9") ())));
  line "gb-empty-frame"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~start_frame:{ url = None; file_id = None; media_type = None; provider = None }
             ())));
  line "gb-refs-only"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~references:[ fr_url "data:image/png;base64,BB" ] ())));
  line "gb-frames-refs"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~start_frame:(fr_url "data:image/png;base64,AA")
             ~references:[ fr_url "data:audio/mp3;base64,CC" ] ())));
  line "gb-format"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p" ~duration:8.
             ~aspect:"9:16" ~resolution:"720P" ())));
  line "gb-format-auto"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p" ~duration:2.5
             ~aspect:"auto" ())));
  line "gb-native-format"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p" ~aspect:"16:9"
             ~native:(j "{\"response_format\":{\"resolution\":\"1080p\",\"extra\":1},\"temperature\":0.5}")
             ())));
  line "gb-native-format-only"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~native:(j "{\"response_format\":{\"resolution\":\"480p\"}}") ())));
  line "gb-native-format-scalar"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p" ~aspect:"4:3"
             ~native:(j "{\"response_format\":\"x\"}") ())));
  line "gb-native-model"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~native:(j "{\"model\":\"veo-3\",\"background\":false}") ())));
  line "gb-http-with-ref"
    (jsonres_str
       (google_video_body
          (v_opts ~provider:"google" ~model:"veo" ~prompt:"p"
             ~start_frame:
               { url = Some "http://x/a.png"; file_id = Some "files/3"; media_type = None; provider = None }
             ())));
  (* seedance body *)
  line "sb-basic"
    (jsonres_str (seedance_video_body (v_opts ~provider:"byteplus" ~model:"seed" ~prompt:"run" ())));
  line "sb-empty-prompt"
    (jsonres_str (seedance_video_body (v_opts ~provider:"byteplus" ~model:"seed" ~prompt:"" ())));
  line "sb-frames"
    (jsonres_str
       (seedance_video_body
          (v_opts ~provider:"volcengine" ~model:"seed" ~prompt:"go"
             ~start_frame:(fr_ref "a1") ~end_frame:(fr_url "http://x/end.png")
             ~references:
               [
                 fr_url "http://x/v.mp4";
                 fr_url "http://x/a.mp3";
                 fr_url ~media_type:"image/png" "http://x/i.png";
               ]
             ~duration:6. ~aspect:"auto" ~resolution:"1080p" ~sound:false ())));
  line "sb-foreign"
    (jsonres_str
       (seedance_video_body
          (v_opts ~provider:"byteplus" ~model:"seed" ~prompt:"p"
             ~references:[ fr_ref ~provider:"google" "z" ] ())));
  line "sb-same-provider"
    (jsonres_str
       (seedance_video_body
          (v_opts ~provider:"byteplus" ~model:"seed" ~prompt:"p"
             ~start_frame:(fr_ref ~provider:"byteplus" "z") ~aspect:"1:1" ())));
  line "sb-draft"
    (jsonres_str
       (seedance_video_body
          (v_opts ~provider:"byteplus" ~model:"seed" ~prompt:"p"
             ~native:(j "{\"draft_task\":{\"id\":\"d1\"},\"seed\":42}") ())));
  line "sb-native-merge"
    (jsonres_str
       (seedance_video_body
          (v_opts ~provider:"byteplus" ~model:"seed" ~prompt:"p" ~duration:4.
             ~native:(j "{\"duration\":9,\"watermark\":true}") ())));
  (* minimax body / base *)
  line "mb-text"
    (jsonres_str (minimax_video_body (v_opts ~provider:"minimax" ~model:"hailuo" ~prompt:"dance" ())));
  line "mb-empty"
    (jsonres_str
       (minimax_video_body
          (v_opts ~provider:"minimax" ~model:"hailuo" ~prompt:"" ~duration:6.
             ~aspect:"auto" ~resolution:"720p" ())));
  line "mb-frame-auto"
    (jsonres_str
       (minimax_video_body
          (v_opts ~provider:"minimax" ~model:"hailuo" ~prompt:"p"
             ~start_frame:(fr_ref "mf1") ~aspect:"auto" ())));
  line "mb-frame-noaspect"
    (jsonres_str
       (minimax_video_body
          (v_opts ~provider:"minimax" ~model:"hailuo" ~prompt:"p"
             ~start_frame:(fr_url "http://x/i.png") ())));
  line "mb-aspect"
    (jsonres_str
       (minimax_video_body
          (v_opts ~provider:"minimax" ~model:"hailuo" ~prompt:"p" ~aspect:"4:3"
             ~resolution:"1080p" ~native:(j "{\"prompt_optimizer\":true}") ())));
  line "mbase-v1" (minimax_video_base "https://api.minimax.io/v1");
  line "mbase-v1-slash" (minimax_video_base "https://api.minimax.io/v1/");
  line "mbase-v1-2slash" (minimax_video_base "https://api.minimax.io/v1//");
  line "mbase-v2" (minimax_video_base "https://api.minimax.io/v2");
  line "mbase-root" (minimax_video_base "https://api.minimax.io/");
  line "mbase-slash" (minimax_video_base "/");
  line "mbase-empty" (minimax_video_base "");
  line "mbase-v1beta" (minimax_video_base "https://x/v1beta");
  line "mbase-bare-v1" (minimax_video_base "v1");
  (* openrouter body *)
  line "ob-basic"
    (jsonres_str (openrouter_video_body (v_opts ~provider:"openrouter" ~model:"m" ~prompt:"fly" ())));
  line "ob-frames"
    (jsonres_str
       (openrouter_video_body
          (v_opts ~provider:"openrouter" ~model:"m" ~prompt:"p"
             ~start_frame:(fr_url "http://x/s.png") ~end_frame:(fr_ref "e1")
             ~references:
               [ fr_url "data:image/png;base64,AA"; fr_url "https://x/v.mp4" ]
             ~duration:3. ~aspect:"auto" ~resolution:"1k" ~sound:true ())));
  line "ob-bad-video"
    (jsonres_str
       (openrouter_video_body
          (v_opts ~provider:"openrouter" ~model:"m" ~prompt:"p"
             ~references:[ fr_url "data:video/mp4;base64,AA" ] ())));
  line "ob-bad-audio-ref"
    (jsonres_str
       (openrouter_video_body
          (v_opts ~provider:"openrouter" ~model:"m" ~prompt:"p"
             ~references:[ fr_ref ~media_type:"audio/mp3" "a1" ] ())));
  line "ob-res-720p"
    (jsonres_str
       (openrouter_video_body
          (v_opts ~provider:"openrouter" ~model:"m" ~prompt:"p" ~aspect:"21:9"
             ~resolution:"720p" ())));
  line "ob-res-2K"
    (jsonres_str
       (openrouter_video_body
          (v_opts ~provider:"openrouter" ~model:"m" ~prompt:"p" ~resolution:"2K" ())));
  line "ob-res-10k"
    (jsonres_str
       (openrouter_video_body
          (v_opts ~provider:"openrouter" ~model:"m" ~prompt:"p" ~resolution:"10k" ())));
  line "ob-native"
    (jsonres_str
       (openrouter_video_body
          (v_opts ~provider:"openrouter" ~model:"m" ~prompt:"p"
             ~native:(j "{\"provider\":{\"order\":[\"a\"]}}") ())));
  (* video_body dispatch *)
  line "vb-google" (jsonres_str (video_body (v_opts ~provider:"google" ~model:"veo" ~prompt:"p" ())));
  line "vb-byteplus" (jsonres_str (video_body (v_opts ~provider:"byteplus" ~model:"seed" ~prompt:"p" ())));
  line "vb-volcengine" (jsonres_str (video_body (v_opts ~provider:"volcengine" ~model:"seed" ~prompt:"p" ())));
  line "vb-minimax" (jsonres_str (video_body (v_opts ~provider:"minimax" ~model:"hailuo" ~prompt:"p" ())));
  line "vb-openrouter" (jsonres_str (video_body (v_opts ~provider:"openrouter" ~model:"m" ~prompt:"p" ())));
  line "vb-xai" (jsonres_str (video_body (v_opts ~provider:"xai" ~model:"m" ~prompt:"p" ())));
  line "vb-unknown" (jsonres_str (video_body (v_opts ~provider:"acme" ~model:"m" ~prompt:"p" ())));
  line "vb-empty-provider" (jsonres_str (video_body (v_opts ~provider:"" ~model:"m" ~prompt:"p" ())));
  (* status tables / names / failure tags *)
  line "vso-google-idle" (opt_plain (video_status_of ~provider:"google" "idle"));
  line "vso-google-upper" (opt_plain (video_status_of ~provider:"google" "COMPLETED"));
  line "vso-google-budget" (opt_plain (video_status_of ~provider:"google" "budget_exceeded"));
  line "vso-google-unknown" (opt_plain (video_status_of ~provider:"google" "succeeded"));
  line "vso-seedance-succeeded" (opt_plain (video_status_of ~provider:"byteplus" "succeeded"));
  line "vso-minimax-expired" (opt_plain (video_status_of ~provider:"minimax" "expired"));
  line "vso-or-pending" (opt_plain (video_status_of ~provider:"openrouter" "pending"));
  line "vso-or-queued" (opt_plain (video_status_of ~provider:"openrouter" "queued"));
  line "vso-default-processing" (opt_plain (video_status_of ~provider:"xai" "processing"));
  line "vso-default-done" (opt_plain (video_status_of ~provider:"acme" "done"));
  line "vso-empty" (opt_plain (video_status_of ~provider:"xai" ""));
  line "name-google" (video_name "google");
  line "name-acme" (video_name "acme");
  line "name-empty" (video_name "");
  line "norm-slash" (normalize_code "errors/invalid-argument");
  line "norm-plain" (normalize_code "resource-exhausted");
  line "norm-multi" (normalize_code "a/b/c-d");
  line "norm-trailing" (normalize_code "x/");
  line "gtag-invalid" (google_failure_tag "INVALID_ARGUMENT");
  line "gtag-quota" (google_failure_tag "RESOURCE_EXHAUSTED");
  line "gtag-safety" (google_failure_tag "SAFETY");
  line "gtag-prohibited" (google_failure_tag "PROHIBITED_CONTENT");
  line "gtag-perm" (google_failure_tag "PERMISSION_DENIED");
  line "gtag-unauth" (google_failure_tag "UNAUTHENTICATED");
  line "gtag-other" (google_failure_tag "INTERNAL");
  line "stag-sensitive" (seedance_failure_tag "SensitiveContentDetected.Policy");
  line "stag-auth" (seedance_failure_tag "AuthenticationError");
  line "stag-quota" (seedance_failure_tag "QuotaExceeded");
  line "stag-invalid" (seedance_failure_tag "InvalidParameter.Duration");
  line "stag-lower" (seedance_failure_tag "sensitivecontentdetected");
  line "mtag-1026" (minimax_failure_tag "1026");
  line "mtag-2013" (minimax_failure_tag "2013");
  line "mtag-1008" (minimax_failure_tag "1008");
  line "mtag-1039" (minimax_failure_tag "1039");
  line "mtag-2049" (minimax_failure_tag "2049");
  line "mtag-other" (minimax_failure_tag "9999");
  (* video_result_of *)
  line "vr-google-running" (vr_str ~mask_expires:false (video_result_of ~provider:"google" ~id:"i1" (j "{\"status\":\"in_progress\"}")));
  line "vr-google-unknown" (vr_str ~mask_expires:false (video_result_of ~provider:"google" ~id:"i1" (j "{\"status\":\"weird\"}")));
  line "vr-google-cancelled" (vr_str ~mask_expires:false (video_result_of ~provider:"google" ~id:"i1" (j "{\"status\":\"cancelled\"}")));
  line "vr-google-failed" (vr_str ~mask_expires:false (video_result_of ~provider:"google" ~id:"i1" (j "{\"status\":\"failed\",\"errors\":[{\"code\":\"RESOURCE_EXHAUSTED\",\"message\":\"slow down\"}]}")));
  line "vr-google-failed-fallback" (vr_str ~mask_expires:false (video_result_of ~provider:"google" ~id:"i1" (j "{\"status\":\"failed\",\"errors\":[],\"error\":{\"code\":\"permission_denied\",\"message\":\"nope\"}}")));
  line "vr-google-failed-moderated" (vr_str ~mask_expires:false (video_result_of ~provider:"google" ~id:"i1" (j "{\"status\":\"failed\",\"error\":{\"code\":\"imagine:content-moderated\"}}")));
  line "vr-google-failed-bare" (vr_str ~mask_expires:false (video_result_of ~provider:"google" ~id:"i1" (j "{\"status\":\"failed\"}")));
  line "vr-google-full" (vr_str ~mask_expires:false (video_result_of ~provider:"google" ~id:"i1" (j "{\"status\":\"completed\",\"id\":\"int1\",\"model\":\"veo\",\"steps\":[{\"type\":\"thought\",\"content\":[{\"type\":\"text\",\"text\":\"t\"}]},{\"type\":\"model_output\",\"content\":[{\"type\":\"text\",\"text\":\"x\"},{\"type\":\"video\",\"uri\":\"http://v/g.mp4\",\"mime_type\":\"video/mp4\"}]}],\"usage\":{\"total_input_tokens\":10,\"total_output_tokens\":100,\"total_thought_tokens\":5,\"total_tokens\":115,\"output_tokens_by_modality\":[{\"modality\":\"text\",\"tokens\":3},{\"modality\":\"video\",\"tokens\":97}]}}")));
  line "vr-google-data" (vr_str ~mask_expires:false (video_result_of ~provider:"google" ~id:"i1" (j "{\"status\":\"idle\",\"steps\":[{\"type\":\"model_output\",\"content\":[{\"type\":\"video\",\"data\":\"QUJD\"}]}]}")));
  line "vr-google-thought-only" (vr_str ~mask_expires:false (video_result_of ~provider:"google" ~id:"i1" (j "{\"status\":\"completed\",\"steps\":[{\"type\":\"model_output\",\"content\":[{\"type\":\"video\",\"uri\":\"u\"}]}],\"usage\":{\"total_thought_tokens\":7}}")));
  line "vr-google-withheld" (vr_str ~mask_expires:false (video_result_of ~provider:"google" ~id:"i1" (j "{\"status\":\"completed\",\"steps\":[],\"errors\":[{\"code\":\"SAFETY\",\"message\":\"blocked\"}]}")));
  line "vr-google-novideo" (vr_str ~mask_expires:false (video_result_of ~provider:"google" ~id:"i1" (j "{\"status\":\"COMPLETED\"}")));
  line "vr-seedance-running" (vr_str ~mask_expires:false (video_result_of ~provider:"byteplus" ~id:"t1" (j "{\"status\":\"queued\"}")));
  line "vr-seedance-full" (vr_str ~mask_expires:false (video_result_of ~provider:"byteplus" ~id:"t1" (j "{\"status\":\"succeeded\",\"id\":\"t1\",\"model\":\"seed\",\"content\":{\"video_url\":\"http://v/s.mp4\",\"last_frame_url\":\"http://v/l.png\"},\"output_format\":\"mov\",\"frames\":240,\"framespersecond\":24,\"updated_at\":1000,\"seed\":42,\"ratio\":\"16:9\",\"resolution\":\"1080p\",\"duration\":10,\"generate_audio\":true,\"draft\":false,\"service_tier\":\"default\",\"usage\":{\"completion_tokens\":500,\"total_tokens\":500}}")));
  line "vr-seedance-fps0" (vr_str ~mask_expires:false (video_result_of ~provider:"volcengine" ~id:"t1" (j "{\"status\":\"succeeded\",\"content\":{\"video_url\":\"u\"},\"frames\":240,\"framespersecond\":0,\"duration\":7.5,\"updated_at\":2000}")));
  line "vr-seedance-noupdated" (vr_str ~mask_expires:true (video_result_of ~provider:"byteplus" ~id:"t1" (j "{\"status\":\"succeeded\",\"content\":{\"video_url\":\"u\"}}")));
  line "vr-seedance-nourl" (vr_str ~mask_expires:false (video_result_of ~provider:"byteplus" ~id:"t1" (j "{\"status\":\"succeeded\",\"content\":{}}")));
  line "vr-seedance-failed" (vr_str ~mask_expires:false (video_result_of ~provider:"byteplus" ~id:"t1" (j "{\"status\":\"failed\",\"error\":{\"code\":\"SensitiveContentDetected\",\"message\":\"no\"}}")));
  line "vr-seedance-failed-bare" (vr_str ~mask_expires:false (video_result_of ~provider:"byteplus" ~id:"t1" (j "{\"status\":\"failed\"}")));
  line "vr-seedance-expired" (vr_str ~mask_expires:false (video_result_of ~provider:"byteplus" ~id:"t1" (j "{\"status\":\"expired\"}")));
  line "vr-minimax-full" (vr_str ~mask_expires:false (video_result_of ~provider:"minimax" ~id:"m1" (j "{\"task\":{\"status\":\"succeeded\",\"id\":\"m1\",\"model\":\"hailuo\",\"content\":{\"url\":\"http://v/m.mp4\"},\"duration\":6,\"resolution\":\"720P\",\"ratio\":\"16:9\",\"usage\":{\"prompt_tokens\":10,\"completion_tokens\":200,\"total_tokens\":210,\"input_seconds\":2,\"output_seconds\":6,\"input_image_count\":1}}}")));
  line "vr-minimax-usage-filter" (vr_str ~mask_expires:false (video_result_of ~provider:"minimax" ~id:"m1" (j "{\"status\":\"succeeded\",\"content\":{\"url\":\"u\"},\"usage\":{\"prompt_tokens\":0,\"input_seconds\":0,\"output_seconds\":-1,\"input_image_count\":0}}")));
  line "vr-minimax-usage-none" (vr_str ~mask_expires:false (video_result_of ~provider:"minimax" ~id:"m1" (j "{\"status\":\"succeeded\",\"content\":{\"url\":\"u\"}}")));
  line "vr-minimax-usage-tokens-only" (vr_str ~mask_expires:false (video_result_of ~provider:"minimax" ~id:"m1" (j "{\"status\":\"succeeded\",\"content\":{\"url\":\"u\"},\"usage\":{\"completion_tokens\":50}}")));
  line "vr-minimax-nostatus" (vr_str ~mask_expires:false (video_result_of ~provider:"minimax" ~id:"m1" (j "{\"task\":{}}")));
  line "vr-minimax-task-scalar" (vr_str ~mask_expires:false (video_result_of ~provider:"minimax" ~id:"m1" (j "{\"task\":\"x\",\"status\":\"running\"}")));
  line "vr-minimax-failed-num" (vr_str ~mask_expires:false (video_result_of ~provider:"minimax" ~id:"m1" (j "{\"status\":\"failed\",\"error\":{\"code\":1026,\"message\":\"blocked\"}}")));
  line "vr-minimax-failed-str" (vr_str ~mask_expires:false (video_result_of ~provider:"minimax" ~id:"m1" (j "{\"status\":\"failed\",\"error\":{\"code\":\"1008\",\"message\":\"quota\"}}")));
  line "vr-minimax-failed-bare" (vr_str ~mask_expires:false (video_result_of ~provider:"minimax" ~id:"m1" (j "{\"status\":\"failed\"}")));
  line "vr-or-full" (vr_str ~mask_expires:false (video_result_of ~provider:"openrouter" ~id:"o1" (j "{\"status\":\"completed\",\"id\":\"o1\",\"generation_id\":\"g1\",\"unsigned_urls\":[\"http://v/o.mp4\",\"http://v/o2.mp4\"],\"expires_at\":5000,\"usage\":{\"cost\":0.25,\"is_byok\":true}}")));
  line "vr-or-nourl" (vr_str ~mask_expires:false (video_result_of ~provider:"openrouter" ~id:"o1" (j "{\"status\":\"completed\",\"unsigned_urls\":[]}")));
  line "vr-or-urlnum" (vr_str ~mask_expires:false (video_result_of ~provider:"openrouter" ~id:"o1" (j "{\"status\":\"completed\",\"unsigned_urls\":[7]}")));
  line "vr-or-cancelled" (vr_str ~mask_expires:false (video_result_of ~provider:"openrouter" ~id:"o1" (j "{\"status\":\"cancelled\",\"error\":\"user stop\"}")));
  line "vr-or-expired" (vr_str ~mask_expires:false (video_result_of ~provider:"openrouter" ~id:"o1" (j "{\"status\":\"expired\"}")));
  line "vr-or-failed-policy" (vr_str ~mask_expires:false (video_result_of ~provider:"openrouter" ~id:"o1" (j "{\"status\":\"failed\",\"error\":\"Content policy violation\"}")));
  line "vr-or-failed-mod" (vr_str ~mask_expires:false (video_result_of ~provider:"openrouter" ~id:"o1" (j "{\"status\":\"failed\",\"error\":\"MODERATION\"}")));
  line "vr-or-failed-plain" (vr_str ~mask_expires:false (video_result_of ~provider:"openrouter" ~id:"o1" (j "{\"status\":\"failed\",\"error\":\"gpu melted\"}")));
  line "vr-or-failed-empty" (vr_str ~mask_expires:false (video_result_of ~provider:"openrouter" ~id:"o1" (j "{\"status\":\"failed\",\"error\":\"\"}")));
  line "vr-xai-full" (vr_str ~mask_expires:false (video_result_of ~provider:"xai" ~id:"x1" (j "{\"status\":\"done\",\"model\":\"grok\",\"video\":{\"url\":\"http://v/x.mp4\",\"duration\":5,\"respect_moderation\":true},\"usage\":{\"cost_in_usd_ticks\":12345678901}}")));
  line "vr-xai-moderated" (vr_str ~mask_expires:false (video_result_of ~provider:"xai" ~id:"x1" (j "{\"status\":\"completed\",\"video\":{\"respect_moderation\":false}}")));
  line "vr-xai-emptyurl" (vr_str ~mask_expires:false (video_result_of ~provider:"xai" ~id:"x1" (j "{\"status\":\"completed\",\"video\":{\"url\":\"\",\"respect_moderation\":true}}")));
  line "vr-xai-novideo" (vr_str ~mask_expires:false (video_result_of ~provider:"xai" ~id:"x1" (j "{\"status\":\"completed\"}")));
  line "vr-xai-running" (vr_str ~mask_expires:false (video_result_of ~provider:"xai" ~id:"x1" (j "{\"status\":\"processing\"}")));
  line "vr-xai-failed" (vr_str ~mask_expires:false (video_result_of ~provider:"xai" ~id:"x1" (j "{\"status\":\"failed\",\"error\":{\"code\":\"invalid_argument\",\"message\":\"bad\"}}")));
  line "vr-acme-full" (vr_str ~mask_expires:false (video_result_of ~provider:"acme" ~id:"a1" (j "{\"status\":\"done\",\"video\":{\"url\":\"u\"}}")));
  line "vr-acme-unknown" (vr_str ~mask_expires:false (video_result_of ~provider:"acme" ~id:"a1" (j "{\"status\":\"succeeded\"}")));
  line "vr-status-num" (vr_str ~mask_expires:false (video_result_of ~provider:"xai" ~id:"x1" (j "{\"status\":5}")));
  (* cancel specs *)
  line "cancel-google" (cancel_str (video_cancel_spec ~provider:"google" ~id:"a/b"));
  line "cancel-byteplus" (cancel_str (video_cancel_spec ~provider:"byteplus" ~id:"t 1"));
  line "cancel-volcengine" (cancel_str (video_cancel_spec ~provider:"volcengine" ~id:"t1"));
  line "cancel-minimax" (cancel_str (video_cancel_spec ~provider:"minimax" ~id:"m1"));
  line "cancel-xai" (cancel_str (video_cancel_spec ~provider:"xai" ~id:"x1"));
  line "cancel-openrouter" (cancel_str (video_cancel_spec ~provider:"openrouter" ~id:"o1"));
  line "cancel-acme" (cancel_str (video_cancel_spec ~provider:"acme" ~id:"a1"));
  line "cancel-empty" (cancel_str (video_cancel_spec ~provider:"" ~id:"a1"));
  (* job route checks *)
  let queued_route : Provider_media.route =
    {
      id = "interactions-images";
      name = "Google Interactions Images";
      provider = "google";
      kind = Provider_media.Image;
      base_url = None;
      path = "/interactions";
      edit_path = None;
      queued = true;
      streaming = false;
    }
  in
  let inline_route : Provider_media.route =
    {
      id = "openai-images";
      name = "OpenAI Images";
      provider = "openai";
      kind = Provider_media.Image;
      base_url = None;
      path = "/images/generations";
      edit_path = None;
      queued = false;
      streaming = false;
    }
  in
  line "ijc-queued" (unit_str (image_job_check queued_route "start"));
  line "ijc-inline" (unit_str (image_job_check inline_route "cancel"));
  line "mjc-queued" (unit_str (media_job_check ~modality:"speech" queued_route "status"));
  line "mjc-inline" (unit_str (media_job_check ~modality:"speech" inline_route "result"));
  line "mjc-transcription" (unit_str (media_job_check ~modality:"transcription" inline_route "start"));
  line "ijob-path" (interactions_job_path "a b");
  line "ijob-cancel" (interactions_cancel_path "a b");
  (* promise lifecycle *)
  let client = promise_client () in
  line "promise-check-new" (unit_str (promise_check client));
  line "promise-dispose" (unit_str (promise_dispose client));
  line "promise-check-disposed" (unit_str (promise_check client));
  line "promise-dispose-again" (unit_str (promise_dispose client));
  line "promise-disposed-aborted"
    (unit_str (promise_check ~aborted:true ~abort_reason:"stop" client));
  line "promise-default-dispose" (unit_str (promise_dispose default_promise_client));
  line "promise-default-check" (unit_str (promise_check default_promise_client));
  let client2 = promise_client () in
  line "promise-aborted" (unit_str (promise_check ~aborted:true client2));
  line "promise-aborted-custom"
    (unit_str (promise_check ~aborted:true ~abort_reason:"user cancelled" client2));
  line "text-plain"
    (unit_str (promise_text_input ~built_request:false ~has_tools:false ~has_tool_choice:false));
  line "text-built"
    (unit_str (promise_text_input ~built_request:true ~has_tools:false ~has_tool_choice:false));
  line "text-tools"
    (unit_str (promise_text_input ~built_request:false ~has_tools:true ~has_tool_choice:false));
  line "text-choice"
    (unit_str (promise_text_input ~built_request:false ~has_tools:false ~has_tool_choice:true))
