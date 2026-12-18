(* Ported from opencode packages/ai/test/{transcription,video,
   promise,media}.test.ts behaviours (read as text only): route
   capability pre-flight for transcription, OpenAI transcription
   stream decoding, xAI video request mapping / status / result
   parsing, and the Promise client's dispose/abort lifecycle.
   Pure layer; Generate_ops wires the video body + duration and
   transcription pre-flight into its request paths. *)

type ai_error = { tag : string; operation : string option; message : string }

let unsupported operation message =
  Error { tag = "Unsupported"; operation = Some operation; message }

let invalid message =
  Error { tag = "InvalidRequest"; operation = None; message }

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

(* ---- transcription pre-flight (transcription.test.ts first case
   + speaker-count / ElevenLabs rejections) ---- *)

type transcription_options = {
  route : string; (* openai-transcription | deepgram-... | ... *)
  model : string;
  diarize : bool;
  timestamps : string option; (* "word" | "segment" *)
  prompt : string option;
  speakers : int option;
  start_job : bool;
  audio_kind : string; (* "bytes" | "url" | "ref" *)
  audio_media_type : string option;
  http_body : bool;
}

let transcription_options ?(diarize = false) ?timestamps ?prompt ?speakers
    ?(start_job = false) ?(audio_kind = "bytes") ?audio_media_type
    ?(http_body = false) ~route ~model () =
  {
    route;
    model;
    diarize;
    timestamps;
    prompt;
    speakers;
    start_job;
    audio_kind;
    audio_media_type;
    http_body;
  }

let known_audio_types =
  [
    "audio/mpeg"; "audio/mp3"; "audio/wav"; "audio/x-wav"; "audio/ogg";
    "audio/flac"; "audio/mp4"; "audio/m4a"; "audio/webm"; "audio/aac";
    "audio/aiff";
  ]

let validate_transcription (o : transcription_options) :
    (unit, ai_error) result =
  match o.speakers with
  | Some n when n <= 0 ->
      invalid "speakers must be a positive count"
  | _ -> (
      match o.route with
      | "openai-transcription" ->
          let diarize_model = contains o.model "diarize" in
          if o.diarize && not diarize_model then
            unsupported "media.diarize"
              "this model does not support diarization"
          else if o.timestamps = Some "word" && o.model <> "whisper-1" then
            unsupported "media.timestamps"
              "word timestamps need whisper-1"
          else if o.prompt <> None && diarize_model then
            unsupported "media.prompt"
              "the diarization model takes no prompt"
          else if o.audio_kind = "url" then
            invalid "OpenAI transcription needs inline audio; download the URL first"
          else if
            match o.audio_media_type with
            | Some t -> not (List.mem (String.lowercase_ascii t) known_audio_types)
            | None -> false
          then invalid "unsupported audio media type"
          else Ok ()
      | "deepgram-transcription" ->
          if o.start_job then
            unsupported "transcription.start"
              "Deepgram transcription has no job start"
          else if o.prompt <> None then
            unsupported "media.prompt" "Deepgram takes no prompt"
          else if o.http_body then
            invalid "Deepgram transcription takes no http body"
          else Ok ()
      | "google-transcription" ->
          if not (contains o.model "transcribe") then
            unsupported "transcription.model"
              "this Google model is not a transcription model"
          else if o.speakers <> None then
            unsupported "media.speakers" "Google takes no speaker count"
          else Ok ()
      | "assemblyai-transcription" ->
          if o.audio_kind = "ref" then
            invalid "AssemblyAI cannot read another provider's file reference"
          else Ok ()
      | "elevenlabs-transcription" ->
          if o.prompt <> None then
            unsupported "media.prompt" "ElevenLabs takes no prompt"
          else Ok ()
      | _ -> Ok ())

(* AssemblyAI has no cancel endpoint. *)
let transcription_cancel route =
  if route = "assemblyai-transcription" then
    unsupported "transcription.cancel"
      "AssemblyAI has no cancel endpoint"
  else Ok ()

(* Speaker labels turn on when only an expected count is given. *)
let assemblyai_speaker_labels ~diarize ~speakers =
  diarize || speakers <> None

(* ---- OpenAI transcription stream events ---- *)

type segment = {
  text : string;
  start_seconds : float;
  end_seconds : float;
  speaker : string option;
}

type transcription_event =
  | Text_delta of string
  | Segment of segment
  | Finish of {
      text : string;
      segments : segment list;
      duration_seconds : float option;
    }
  | Ignored

let trim = String.trim

let segment_of_json json =
  let str k =
    match Json.find k json with Some (Json.String s) -> Some s | _ -> None
  in
  let num k = Option.bind (Json.find k json) Json.as_float in
  match (str "text", num "start", num "end") with
  | Some text, Some start, Some stop ->
      Some
        {
          text = trim text;
          start_seconds = start;
          end_seconds = stop;
          speaker = str "speaker";
        }
  | _ -> None

let decode_transcription_event (frame : string) :
    (transcription_event, ai_error) result =
  if trim frame = "[DONE]" then Ok Ignored
  else
    match Json.parse frame with
    | Error _ -> Ok Ignored
    | Ok json -> (
        match Json.find "type" json with
        | Some (Json.String "transcript.text.delta") -> (
            match Json.find "delta" json with
            | Some (Json.String delta) -> Ok (Text_delta delta)
            | _ -> Ok Ignored)
        | Some (Json.String "transcript.text.segment") -> (
            match segment_of_json json with
            | Some segment -> Ok (Segment segment)
            | None -> Ok Ignored)
        | Some (Json.String "transcript.text.done") ->
            let text =
              match Json.find "text" json with
              | Some (Json.String t) -> t
              | _ -> ""
            in
            let duration =
              match Json.find "usage" json with
              | Some usage -> Option.bind (Json.find "seconds" usage) Json.as_float
              | None -> None
            in
            Ok (Finish { text; segments = []; duration_seconds = duration })
        | Some (Json.String "error") ->
            let message =
              match Json.find "error" json with
              | Some error -> (
                  match Json.find "message" error with
                  | Some (Json.String m) -> m
                  | _ -> "transcription stream error")
              | None -> "transcription stream error"
            in
            Error { tag = "Provider"; operation = None; message }
        | _ -> Ok Ignored)

(* Fold a stream: finish carries accumulated segments; ending
   without transcript.text.done is incomplete. *)
let collect_transcription (frames : string list) :
    (transcription_event list, ai_error) result =
  let rec go segments events = function
    | [] ->
        Error
          {
            tag = "Provider";
            operation = None;
            message = "transcription stream ended without transcript.text.done";
          }
    | frame :: rest -> (
        match decode_transcription_event frame with
        | Error _ as e -> e
        | Ok Ignored -> go segments events rest
        | Ok (Segment segment as event) ->
            go (segments @ [ segment ]) (events @ [ event ]) rest
        | Ok (Finish finish) ->
            Ok
              (events
              @ [
                  Finish
                    { finish with segments = finish.segments @ segments };
                ])
        | Ok event -> go segments (events @ [ event ]) rest)
  in
  go [] [] frames

(* verbose_json segment list + language/duration (whisper-1). *)
let decode_verbose_transcription json =
  let segments =
    match Json.find "segments" json with
    | Some (Json.Array items) -> List.filter_map segment_of_json items
    | _ -> []
  in
  let language =
    match Json.find "language" json with
    | Some (Json.String l) -> Some (String.lowercase_ascii l)
    | _ -> None
  in
  (segments, language)

(* ---- xAI video (video.test.ts) ---- *)

type frame_ref = {
  url : string option;
  file_id : string option;
  media_type : string option;
  provider : string option;
}

let frame_url ?media_type ?provider url =
  { url = Some url; file_id = None; media_type; provider }

let frame_ref ?media_type ?provider file_id =
  { url = None; file_id = Some file_id; media_type; provider }

let frame_json frame =
  match (frame.file_id, frame.url) with
  | Some id, _ -> Json.Object [ ("file_id", Json.String id) ]
  | None, Some url -> Json.Object [ ("url", Json.String url) ]
  | None, None -> Json.Object []

let validate_frame frame =
  match frame.media_type with
  | Some t
    when not
           (String.length t >= 6 && String.sub (String.lowercase_ascii t) 0 6 = "image/") ->
      invalid (Printf.sprintf "expected an image, got %s" t)
  | _ -> Ok ()

type video_options = {
  provider : string;
  model : string;
  prompt : string;
  start_frame : frame_ref option;
  end_frame : frame_ref option;
  references : frame_ref list;
  duration : float option;
  aspect : string option;
  resolution : string option;
  sound : bool option;
  native : Json.t option;
}

let video_options ?(provider = "") ?start_frame ?end_frame
    ?(references = []) ?duration ?aspect ?resolution ?sound ?native ~model
    ~prompt () =
  {
    provider;
    model;
    prompt;
    start_frame;
    end_frame;
    references;
    duration;
    aspect;
    resolution;
    sound;
    native;
  }

(* native.mode edit/extend reroutes and drops the other fields. *)
let xai_video_path native =
  match Option.bind native (Json.find "mode") with
  | Some (Json.String "edit") -> "/videos/edits"
  | Some (Json.String "extend") -> "/videos/extensions"
  | _ -> "/videos/generations"

let xai_video_body (o : video_options) : (Json.t, ai_error) result =
  let ( let* ) = Result.bind in
  let* () =
    match o.duration with
    | Some d when not (d > 0. && Float.is_finite d) ->
        invalid "duration must be positive seconds"
    | _ -> Ok ()
  in
  let* () =
    match o.start_frame with Some f -> validate_frame f | None -> Ok ()
  in
  let* () =
    match o.end_frame with Some f -> validate_frame f | None -> Ok ()
  in
  let* () =
    if
      List.exists
        (fun (f : frame_ref) ->
          match f.media_type with
          | Some t ->
              String.length t >= 6
              && String.sub (String.lowercase_ascii t) 0 6 = "video/"
          | None -> false)
        o.references
    then
      unsupported "video.references" "xAI Video has no reference video input"
    else Ok ()
  in
  (* native.mode only reroutes (xai-video.ts startPath); the body
     keeps every common field and native minus mode, video included. *)
  let reference_images, reference_audios =
    List.partition
      (fun (f : frame_ref) ->
        match f.media_type with
        | Some t ->
            not
              (String.length t >= 6
              && String.sub (String.lowercase_ascii t) 0 6 = "audio/")
        | None -> true)
      o.references
  in
  let aspect =
    match (o.aspect, o.start_frame) with
    | Some "auto", Some _ -> None
    | other, _ -> other
  in
  let fields =
    [
      ("model", Json.String o.model);
      ("prompt", Json.String o.prompt);
    ]
    @ (match o.start_frame with
       | Some f -> [ ("image", frame_json f) ]
       | None -> [])
    @ (match o.end_frame with
       | Some f -> [ ("last_frame", frame_json f) ]
       | None -> [])
    @ (if reference_images = [] then []
       else
         [
           ( "reference_images",
             Json.Array (List.map frame_json reference_images) );
         ])
    @ (if reference_audios = [] then []
       else
         [
           ( "reference_audios",
             Json.Array
               (List.map
                  (fun (f : frame_ref) ->
                    Json.Object
                      [
                        ( "url",
                          Json.String
                            (Option.value f.url
                               ~default:(Option.value f.file_id ~default:"")) );
                      ])
                  reference_audios) );
         ])
    @ (match o.duration with
       | Some d -> [ ("duration", Json.Number (Printf.sprintf "%g" d)) ]
       | None -> [])
    @ (match aspect with
       | Some a -> [ ("aspect_ratio", Json.String a) ]
       | None -> [])
    @ (match o.resolution with
       | Some r -> [ ("resolution", Json.String r) ]
       | None -> [])
    @ (match o.sound with
       | Some s -> [ ("generate_audio", Json.Bool s) ]
       | None -> [])
  in
  let native_fields =
    match o.native with
    | Some (Json.Object fields) ->
        List.filter (fun (k, _) -> k <> "mode") fields
    | _ -> []
  in
  Ok (Provider_media.merge (Json.Object fields) (Json.Object native_fields))

type video_status = {
  status : string; (* running | completed | failed | cancelled *)
  progress : float option;
  window : int option;
  total_windows : int option;
  rendered_seconds : float option;
  eta_seconds : float option;
  phase : string option;
  refine_step : int option;
  refine_total : int option;
  preview_urls : string list;
}

let parse_video_status json =
  let str k =
    match Json.find k json with Some (Json.String s) -> Some s | _ -> None
  in
  let num k = Option.bind (Json.find k json) Json.as_float in
  let int k = Option.map int_of_float (num k) in
  let raw = Option.value (str "status") ~default:"" in
  let status =
    match raw with
    | "done" | "completed" -> "completed"
    | "failed" | "error" -> "failed"
    | "cancelled" | "canceled" -> "cancelled"
    | "expired"
      when (match str "phase" with
            | Some phase ->
                let phase = String.lowercase_ascii phase in
                phase = "cancelled" || phase = "canceled"
            | None -> false) ->
        "cancelled"
    | _ -> "running"
  in
  {
    status;
    progress =
      (match num "progress" with
       | Some p when p >= 0. && p <= 100. -> Some (p /. 100.)
       | _ -> None);
    window = int "window";
    total_windows = int "total_windows";
    rendered_seconds = num "rendered_s";
    eta_seconds = num "eta_s";
    phase = str "phase";
    refine_step = int "refine_step";
    refine_total = int "refine_total";
    preview_urls =
      (match Json.find "preview_urls" json with
       | Some (Json.Array items) ->
           List.filter_map (function Json.String s -> Some s | _ -> None) items
       | _ -> []);
  }

(* Finished video as expiring URL + xAI metadata; a read before
   the job finishes is JobIncomplete, a withheld video is a
   content-policy failure. *)
let parse_video_result ~id ~model json : (Json.t, ai_error) result =
  let status = parse_video_status json in
  if status.status <> "completed" then
    Error
      {
        tag = "JobIncomplete";
        operation = None;
        message =
          Printf.sprintf
            "xAI Video generation %s has not finished; await it before \
             reading the result"
            id;
      }
  else
    match Json.find "video" json with
    | Some video -> (
        match Json.find "url" video with
        | Some (Json.String url) ->
            let duration =
              Option.bind (Json.find "duration" video) Json.as_float
            in
            let moderation =
              match Json.find "respect_moderation" video with
              | Some (Json.Bool b) -> Some b
              | _ -> None
            in
            Ok
              (Json.Object
                 [
                   ( "videos",
                     Json.Array
                       [
                         Json.Object
                           ([
                              ( "source",
                                Json.Object
                                  [
                                    ("type", Json.String "url");
                                    ("url", Json.String url);
                                    ("mediaType", Json.String "video/mp4");
                                  ] );
                            ]
                           @
                           match duration with
                           | Some d ->
                               [
                                 ( "info",
                                   Json.Object
                                     [
                                       ( "durationSeconds",
                                         Json.Number (Printf.sprintf "%g" d) );
                                     ] );
                               ]
                           | None -> []);
                       ] );
                   ( "native",
                     Json.Object
                       [
                         ( "xai",
                           Json.Object
                             ([
                                ("requestId", Json.String id);
                                ("model", Json.String model);
                              ]
                             @
                             match moderation with
                             | Some b -> [ ("respectModeration", Json.Bool b) ]
                             | None -> []) );
                       ] );
                 ])
        | _ ->
            Error
              {
                tag = "ContentFilter";
                operation = None;
                message = "xAI withheld the generated video";
              })
    | None ->
        Error
          {
            tag = "ContentFilter";
            operation = None;
            message = "xAI withheld the generated video";
          }

let encode_job_id id =
  let buf = Buffer.create (String.length id) in
  String.iter
    (fun c ->
      if
        (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || c = '-' || c = '_' || c = '.' || c = '~'
      then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    id;
  Buffer.contents buf


(* ---- Video protocols: google-interactions-video / seedance-video /
   minimax-video / openrouter-video (their .test.ts files) ---- *)

let vstr json key =
  match Json.find key json with Some (Json.String s) -> Some s | _ -> None

let vnum json key = Option.bind (Json.find key json) Json.as_float

let vfields = function Json.Object fields -> fields | _ -> []

let native_fields native = vfields (Option.value native ~default:Json.Null)

(* mergeJsonRecords: nested records merge recursively. *)
let rec merge_json base overlay =
  match (base, overlay) with
  | Json.Object xs, Json.Object ys ->
      Json.Object
        (List.fold_left
           (fun acc (k, v) ->
             match List.assoc_opt k acc with
             | Some (Json.Object _ as existing) -> (
                 match v with
                 | Json.Object _ ->
                     List.map
                       (fun (k', v') ->
                         if k' = k then (k, merge_json existing v)
                         else (k', v'))
                       acc
                 | _ ->
                     List.map
                       (fun (k', v') -> if k' = k then (k, v) else (k', v'))
                       acc)
             | Some _ ->
                 List.map
                   (fun (k', v') -> if k' = k then (k, v) else (k', v'))
                   acc
             | None -> acc @ [ (k, v) ])
           xs ys)
  | _, Json.Object _ -> overlay
  | _ -> base

let merge_native_fields fields native =
  match merge_json (Json.Object fields) (Option.value native ~default:(Json.Object [])) with
  | Json.Object merged -> merged
  | _ -> fields

let num_json value = Json.Number (Printf.sprintf "%g" value)

let frame_kind (frame : frame_ref) =
  let of_type t =
    let t = String.lowercase_ascii t in
    if String.length t >= 6 && String.sub t 0 6 = "video/" then "video"
    else if String.length t >= 6 && String.sub t 0 6 = "audio/" then "audio"
    else "image"
  in
  match frame.media_type with
  | Some t -> of_type t
  | None -> (
      match frame.url with
      | Some url
        when String.length url > 5 && String.sub url 0 5 = "data:" -> (
          match String.index_opt url ';' with
          | Some i -> of_type (String.sub url 5 (i - 5))
          | None -> "image")
      | Some url ->
          let lower = String.lowercase_ascii url in
          let has suffix =
            let n = String.length lower and m = String.length suffix in
            n >= m && String.sub lower (n - m) m = suffix
          in
          if has ".mp4" || has ".mov" || has ".webm" then "video"
          else if has ".mp3" || has ".wav" || has ".m4a" then "audio"
          else "image"
      | None -> "image")

let frame_media_type (frame : frame_ref) =
  match frame.media_type with
  | Some _ as t -> t
  | None -> (
      match frame.url with
      | Some url
        when String.length url > 5 && String.sub url 0 5 = "data:" -> (
          match String.index_opt url ';' with
          | Some i -> Some (String.sub url 5 (i - 5))
          | None -> None)
      | _ -> None)

let is_data_url url =
  String.length url > 5 && String.sub url 0 5 = "data:"

let data_url_parts url =
  match String.index_opt url ',' with
  | Some i ->
      let meta = String.sub url 5 (i - 5) in
      let mime =
        match String.index_opt meta ';' with
        | Some j -> String.sub meta 0 j
        | None -> meta
      in
      Some (mime, String.sub url (i + 1) (String.length url - i - 1))
  | None -> None

let is_http_url url =
  (String.length url > 7 && String.sub url 0 7 = "http://")
  || (String.length url > 8 && String.sub url 0 8 = "https://")

(* Google Interactions: background interaction, frames/references as
   input parts before the text, response_format video sizing. *)
let google_video_body (o : video_options) : (Json.t, ai_error) result =
  if o.start_frame = None && o.end_frame <> None then
    unsupported "video.end"
      "Google Interactions Video has no way to send an end frame without a start frame"
  else
    (* GoogleInteractions.mediaContent: only a video http(s) URL or a
       google ref rides as uri; everything else must be inline. *)
    let part (frame : frame_ref) : (Json.t, ai_error) result =
      let kind = frame_kind frame in
      let mime =
        Option.value (frame_media_type frame)
          ~default:(if kind = "video" then "video/mp4" else "image/png")
      in
      let uri_part uri =
        Ok
          (Json.Object
             [
               ("type", Json.String kind);
               ("uri", Json.String uri);
               ("mime_type", Json.String mime);
             ])
      in
      match (frame.url, frame.file_id, frame.provider) with
      | Some url, _, _ when is_data_url url -> (
          match data_url_parts url with
          | Some (data_mime, data) ->
              Ok
                (Json.Object
                   [
                     ("type", Json.String kind);
                     ("data", Json.String data);
                     ( "mime_type",
                       Json.String
                         (match frame.media_type with
                          | Some _ as mime -> Option.value mime ~default:data_mime
                          | None -> data_mime) );
                   ])
          | None ->
              invalid
                "Google Interactions requires inline media (bytes or                  base64); url sources must be materialized first")
      | Some url, _, _ when kind = "video" && is_http_url url -> uri_part url
      | _, Some id, (None | Some "google") -> uri_part id
      | Some _, _, _ ->
          invalid
            "Google Interactions requires inline media (bytes or base64);              url sources must be materialized first"
      | None, Some id, Some provider ->
          invalid
            (Printf.sprintf
               "Google Interactions requires inline media (bytes or                 base64); ref sources must be materialized first (%s:%s)"
               provider id)
      | None, None, _ ->
          invalid
            "Google Interactions requires inline media (bytes or base64);              ref sources must be materialized first"
    in
    let frames =
      List.filter_map (fun f -> f) [ o.start_frame; o.end_frame ]
    in
    let parts_result =
      List.fold_left
        (fun acc frame ->
          match (acc, part frame) with
          | Ok parts, Ok part -> Ok (parts @ [ part ])
          | Error _ as error, _ -> error
          | _, (Error _ as error) -> error)
        (Ok []) (frames @ o.references)
    in
    match parts_result with
    | Error _ as error -> error
    | Ok parts ->
    let input =
      parts
      @ [ Json.Object [ ("type", Json.String "text"); ("text", Json.String o.prompt) ] ]
    in
    let native = native_fields o.native in
    let native_format = List.assoc_opt "response_format" native in
    let format_fields =
      (match o.aspect with
       | Some "auto" | None -> []
       | Some aspect -> [ ("aspect_ratio", Json.String aspect) ])
      @ (match o.resolution with
         | Some resolution ->
             [ ("resolution", Json.String (String.lowercase_ascii resolution)) ]
         | None -> [])
      @ (match o.duration with
         | Some duration ->
             [ ("duration", Json.String (Printf.sprintf "%gs" duration)) ]
         | None -> [])
    in
    let response_format =
      match (format_fields, native_format) with
      | [], None -> []
      | _, Some overlay ->
          [
            ( "response_format",
              Json.Object
                (merge_native_fields
                   (("type", Json.String "video") :: format_fields)
                   (Some overlay)) );
          ]
      | _, None ->
          [
            ( "response_format",
              Json.Object (("type", Json.String "video") :: format_fields) );
          ]
    in
    let task =
      if frames <> [] && o.references = [] then Some "image_to_video"
      else if frames = [] && o.references <> [] then
        Some "reference_to_video"
      else None
    in
    let generation_config =
      match task with
      | Some task ->
          [
            ( "generation_config",
              Json.Object
                [
                  ( "video_config",
                    Json.Object [ ("task", Json.String task) ] );
                ] );
          ]
      | None -> []
    in
    let rest =
      List.filter
        (fun (k, _) -> k <> "response_format")
        native
    in
    Ok
      (Json.Object
         (merge_native_fields
            ([
               ("model", Json.String o.model);
               ("input", Json.Array input);
               ("background", Json.Bool true);
             ]
            @ response_format @ generation_config)
            (Some (Json.Object rest))))

(* Ark content[] shared by Seedance and MiniMax H3. *)
let ark_content ?(always_text = false) ~provider (o : video_options) =
  let url_of (frame : frame_ref) =
    match (frame.file_id, frame.url) with
    | Some id, _ when provider = "minimax" -> "mm_file://" ^ id
    | Some id, _ -> "asset://" ^ id
    | None, Some url -> url
    | None, None -> ""
  in
  let item role (frame : frame_ref) =
    let kind = frame_kind frame in
    Json.Object
      [
        ("type", Json.String (kind ^ "_url"));
        (kind ^ "_url", Json.Object [ ("url", Json.String (url_of frame)) ]);
        ("role", Json.String role);
      ]
  in
  (if o.prompt = "" && not always_text then []
   else
     [
       Json.Object
         [ ("type", Json.String "text"); ("text", Json.String o.prompt) ];
     ])
  @ (match o.start_frame with
     | Some frame -> [ item "first_frame" frame ]
     | None -> [])
  @ (match o.end_frame with
     | Some frame -> [ item "last_frame" frame ]
     | None -> [])
  @ List.map
      (fun frame -> item ("reference_" ^ frame_kind frame) frame)
      o.references

let seedance_video_body (o : video_options) : (Json.t, ai_error) result =
  let foreign =
    List.find_opt
      (fun (frame : frame_ref) ->
        match frame.provider with
        | Some owner -> owner <> o.provider
        | None -> false)
      (List.filter_map (fun f -> f) [ o.start_frame; o.end_frame ]
      @ o.references)
  in
  match foreign with
  | Some frame ->
      invalid
        (Printf.sprintf
           "Seedance Video only takes %s references; got a %s reference"
           o.provider
           (Option.value frame.provider ~default:"foreign"))
  | None ->
      let native = native_fields o.native in
      let draft =
        match List.assoc_opt "draft_task" native with
        | Some draft ->
            [
              Json.Object
                [ ("type", Json.String "draft_task"); ("draft_task", draft) ];
            ]
        | None -> []
      in
      let content = ark_content ~provider:o.provider o @ draft in
      let fields =
        [
          ("model", Json.String o.model);
          ("content", Json.Array content);
        ]
        @ (match o.duration with
           | Some duration -> [ ("duration", num_json duration) ]
           | None -> [])
        @ (match o.aspect with
           | Some "auto" -> [ ("ratio", Json.String "adaptive") ]
           | Some aspect -> [ ("ratio", Json.String aspect) ]
           | None -> [])
        @ (match o.resolution with
           | Some resolution -> [ ("resolution", Json.String resolution) ]
           | None -> [])
        @ (match o.sound with
           | Some sound -> [ ("generate_audio", Json.Bool sound) ]
           | None -> [])
      in
      let rest =
        List.filter (fun (k, _) -> k <> "draft_task") native
      in
      Ok
        (Json.Object
           (merge_native_fields fields (Some (Json.Object rest))))

let minimax_video_body (o : video_options) : (Json.t, ai_error) result =
  let text_only =
    o.start_frame = None && o.end_frame = None && o.references = []
  in
  let ratio =
    match o.aspect with
    | Some "auto" when text_only -> Some "16:9"
    | Some "auto" -> Some "adaptive"
    | Some aspect -> Some aspect
    | None when text_only -> Some "16:9"
    | None -> None
  in
  let fields =
    [
      ("model", Json.String o.model);
      ("content", Json.Array (ark_content ~always_text:true ~provider:"minimax" o));
    ]
    @ (match o.duration with
       | Some duration -> [ ("duration", num_json duration) ]
       | None -> [])
    @ (match ratio with
       | Some ratio -> [ ("ratio", Json.String ratio) ]
       | None -> [])
    @ (match o.resolution with
       | Some resolution ->
           [ ("resolution", Json.String (String.uppercase_ascii resolution)) ]
       | None -> [])
  in
  Ok (Json.Object (merge_native_fields fields o.native))

(* A baseURL shared with the other MiniMax APIs carries /v1; the
   video API is /v2 on the host root. *)
let minimax_video_base base =
  let trimmed =
    let rec strip s =
      if s <> "" && s.[String.length s - 1] = '/' then
        strip (String.sub s 0 (String.length s - 1))
      else s
    in
    strip base
  in
  if
    String.length trimmed >= 3
    && String.sub trimmed (String.length trimmed - 3) 3 = "/v1"
  then String.sub trimmed 0 (String.length trimmed - 3)
  else trimmed

let openrouter_video_body (o : video_options) : (Json.t, ai_error) result =
  let bad_reference =
    List.find_opt
      (fun (frame : frame_ref) ->
        let kind = frame_kind frame in
        (kind = "video" || kind = "audio")
        &&
        match frame.url with
        | Some url -> not (is_http_url url)
        | None -> true)
      o.references
  in
  match bad_reference with
  | Some frame ->
      unsupported "video.references"
        (Printf.sprintf
           "OpenRouter Video only takes reference %s as http(s) URLs"
           (frame_kind frame))
  | None ->
      let item ?frame_type (frame : frame_ref) =
        let kind = frame_kind frame in
        Json.Object
          ([
             ("type", Json.String (kind ^ "_url"));
             ( kind ^ "_url",
               Json.Object
                 [
                   ( "url",
                     Json.String (Option.value frame.url ~default:"") );
                 ] );
           ]
          @ (match frame_type with
             | Some frame_type -> [ ("frame_type", Json.String frame_type) ]
             | None -> []))
      in
      let frame_images =
        (match o.start_frame with
         | Some frame -> [ item ~frame_type:"first_frame" frame ]
         | None -> [])
        @ (match o.end_frame with
           | Some frame -> [ item ~frame_type:"last_frame" frame ]
           | None -> [])
      in
      let fields =
        [
          ("model", Json.String o.model);
          ("prompt", Json.String o.prompt);
        ]
        @ (if frame_images = [] then []
           else [ ("frame_images", Json.Array frame_images) ])
        @ (if o.references = [] then []
           else
             [
               ( "input_references",
                 Json.Array (List.map (fun f -> item f) o.references) );
             ])
        @ (match o.duration with
           | Some duration -> [ ("duration", num_json duration) ]
           | None -> [])
        @ (match o.aspect with
           | Some "auto" | None -> []
           | Some aspect -> [ ("aspect_ratio", Json.String aspect) ])
        @ (match o.resolution with
           | Some resolution ->
               let resolution =
                 if
                   String.length resolution = 2
                   && resolution.[0] >= '0' && resolution.[0] <= '9'
                   && resolution.[1] = 'k'
                 then String.uppercase_ascii resolution
                 else resolution
               in
               [ ("resolution", Json.String resolution) ]
           | None -> [])
        @ (match o.sound with
           | Some sound -> [ ("generate_audio", Json.Bool sound) ]
           | None -> [])
      in
      Ok (Json.Object (merge_native_fields fields o.native))

let video_body (o : video_options) : (Json.t, ai_error) result =
  match o.provider with
  | "google" -> google_video_body o
  | "byteplus" | "volcengine" -> seedance_video_body o
  | "minimax" -> minimax_video_body o
  | "openrouter" -> openrouter_video_body o
  | "xai" -> xai_video_body o
  | _ -> xai_video_body o

(* Status tables: raw provider status -> running/completed/failed/
   cancelled/expired. Unknown start statuses keep the job. *)
let video_status_of ~provider raw =
  let table =
    match provider with
    | "google" ->
        [
          ("in_progress", "running");
          ("queued", "running");
          ("requires_continuation", "running");
          ("completed", "completed");
          ("incomplete", "completed");
          ("requires_action", "completed");
          ("idle", "completed");
          ("budget_exceeded", "completed");
          ("failed", "failed");
          ("cancelled", "cancelled");
        ]
    | "byteplus" | "volcengine" | "minimax" ->
        [
          ("queued", "running");
          ("running", "running");
          ("succeeded", "completed");
          ("failed", "failed");
          ("cancelled", "cancelled");
          ("expired", "expired");
        ]
    | "openrouter" ->
        [
          ("pending", "running");
          ("in_progress", "running");
          ("completed", "completed");
          ("failed", "failed");
          ("cancelled", "cancelled");
          ("expired", "expired");
        ]
    | _ ->
        [
          ("pending", "running");
          ("queued", "running");
          ("running", "running");
          ("processing", "running");
          ("in_progress", "running");
          ("done", "completed");
          ("completed", "completed");
          ("failed", "failed");
          ("cancelled", "cancelled");
          ("canceled", "cancelled");
          ("expired", "expired");
        ]
  in
  List.assoc_opt (String.lowercase_ascii raw) table

type video_result = {
  url : string option;
  data : string option;
  mime : string;
  expires_at_ms : float option;
  duration_seconds : float option;
  usage : Json.t option;
  native : Json.t option;
}

let video_name provider =
  match provider with
  | "google" -> "Google Interactions Video"
  | "byteplus" | "volcengine" -> "Seedance Video"
  | "minimax" -> "MiniMax Video"
  | "openrouter" -> "OpenRouter Video"
  | "xai" -> "xAI Video"
  | other -> other ^ " Video"

let job_error tag message = Error { tag; operation = None; message }

let normalize_code code =
  let code =
    match String.rindex_opt code '/' with
    | Some i -> String.sub code (i + 1) (String.length code - i - 1)
    | None -> code
  in
  String.uppercase_ascii
    (String.map (fun c -> if c = '-' then '_' else c) code)

let google_failure_tag code =
  match normalize_code code with
  | "INVALID_ARGUMENT" -> "InvalidRequest"
  | "RESOURCE_EXHAUSTED" -> "RateLimit"
  | "SAFETY" | "PROHIBITED_CONTENT" -> "ContentFilter"
  | "PERMISSION_DENIED" | "UNAUTHENTICATED" -> "Authentication"
  | _ -> "Provider"

let seedance_failure_tag code =
  if contains code "SensitiveContentDetected" then "ContentFilter"
  else if contains code "Authentication" then "Authentication"
  else if contains code "Quota" then "RateLimit"
  else if contains code "InvalidParameter" then "InvalidRequest"
  else "Provider"

let minimax_failure_tag code =
  match code with
  | "1026" | "1027" -> "ContentFilter"
  | "2013" -> "InvalidRequest"
  | "1008" -> "QuotaExceeded"
  | "1002" | "1039" -> "RateLimit"
  | "1004" | "2049" -> "Authentication"
  | _ -> "Provider"

let opt_field name value =
  match value with Some v -> [ (name, v) ] | None -> []

let str_field name value =
  opt_field name (Option.map (fun s -> Json.String s) value)

let num_field name value =
  opt_field name (Option.map num_json value)

(* Decode a finished/failed job document. [id] is the provider job
   id, used in incomplete/cancelled wording. *)
let video_result_of ~provider ~id (json : Json.t) :
    (video_result, ai_error) result =
  let name = video_name provider in
  let doc =
    if provider = "minimax" then
      match Json.find "task" json with
      | Some (Json.Object _ as task) -> task
      | _ -> json
    else json
  in
  let raw_status = Option.value (vstr doc "status") ~default:"" in
  let status = video_status_of ~provider raw_status in
  let incomplete () =
    job_error "JobIncomplete"
      (Printf.sprintf
         "%s generation %s has not finished; await it before reading the result"
         name id)
  in
  match status with
  | None when provider = "minimax" && raw_status = "" ->
      job_error "InvalidOutput" (name ^ " returned a task without a status")
  | None ->
      job_error "InvalidOutput"
        (Printf.sprintf "%s reported an unknown job status: %s" name
           (Json.to_string (Json.String raw_status)))
  | Some "running" -> incomplete ()
  | Some "cancelled" ->
      let detail =
        if provider = "openrouter" then
          match vstr doc "error" with
          | Some error when error <> "" -> ": " ^ error
          | _ -> ""
        else ""
      in
      job_error "JobIncomplete"
        (Printf.sprintf "%s generation %s was cancelled%s" name id detail)
  | Some "expired" ->
      let detail =
        if provider = "openrouter" then
          match vstr doc "error" with
          | Some error when error <> "" -> ": " ^ error
          | _ -> ""
        else ""
      in
      job_error "JobIncomplete"
        (Printf.sprintf "%s generation %s expired%s" name id detail)
  | Some "failed" -> (
      match provider with
      | "google" -> (
          match Json.find "errors" doc with
          | Some (Json.Array (first :: _)) ->
              let code = Option.value (vstr first "code") ~default:"" in
              let message =
                Option.value (vstr first "message") ~default:""
              in
              job_error (google_failure_tag code)
                (Printf.sprintf "%s generation failed (%s): %s" name
                   (normalize_code code) message)
          | _ -> (
          (* xAI: error {code, message}, FAILURE table by code. *)
          let error = Json.find "error" doc in
          let code = Option.bind error (fun e -> vstr e "code") in
          let detail = Option.bind error (fun e -> vstr e "message") in
          let tag =
            match code with
            | Some ("invalid_argument" | "failed_precondition") ->
                "InvalidRequest"
            | Some "permission_denied" -> "Authentication"
            | Some "imagine:content-moderated" -> "ContentFilter"
            | _ -> "Provider"
          in
          job_error tag
            (Printf.sprintf "%s generation failed%s%s" name
               (match code with
                | Some code -> " (" ^ code ^ ")"
                | None -> "")
               (match detail with
                | Some detail -> ": " ^ detail
                | None -> ""))))
      | "byteplus" | "volcengine" -> (
          match Json.find "error" doc with
          | Some error ->
              let code = Option.value (vstr error "code") ~default:"" in
              let message =
                Option.value (vstr error "message") ~default:""
              in
              job_error (seedance_failure_tag code)
                (Printf.sprintf "%s generation failed (%s): %s" name code
                   message)
          | None -> job_error "Provider" (name ^ " generation failed"))
      | "minimax" -> (
          match Json.find "error" doc with
          | Some error ->
              let code =
                match Json.find "code" error with
                | Some (Json.String s) -> s
                | Some (Json.Number n) -> n
                | _ -> ""
              in
              let message =
                Option.value (vstr error "message") ~default:""
              in
              job_error (minimax_failure_tag code)
                (Printf.sprintf "%s generation failed (%s): %s" name code
                   message)
          | None -> job_error "Provider" (name ^ " generation failed"))
      | "openrouter" ->
          let detail = vstr doc "error" in
          let message =
            match detail with
            | Some detail when detail <> "" ->
                Printf.sprintf "%s generation failed: %s" name detail
            | _ -> name ^ " generation failed"
          in
          let lower =
            String.lowercase_ascii (Option.value detail ~default:"")
          in
          let tag =
            if contains lower "content policy" || contains lower "moderat"
            then "ContentFilter"
            else "Provider"
          in
          job_error tag message
      | _ -> job_error "Provider" (name ^ " generation failed"))
  | Some _ -> (
      (* completed *)
      match provider with
      | "google" -> (
          let parts =
            match Json.find "steps" doc with
            | Some (Json.Array steps) ->
                List.concat_map
                  (fun step ->
                    if vstr step "type" = Some "model_output" then
                      match Json.find "content" step with
                      | Some (Json.Array parts) -> parts
                      | _ -> []
                    else [])
                  steps
            | _ -> []
          in
          let video =
            List.find_opt (fun part -> vstr part "type" = Some "video") parts
          in
          match video with
          | None -> (
              match Json.find "errors" doc with
              | Some (Json.Array (first :: _)) ->
                  let code =
                    Option.value (vstr first "code") ~default:""
                  in
                  let message =
                    Option.value (vstr first "message") ~default:""
                  in
                  job_error (google_failure_tag code)
                    (Printf.sprintf "%s withheld the video: %s" name message)
              | _ ->
                  job_error "InvalidOutput"
                    (Printf.sprintf "%s %s without a video" name
                       (String.lowercase_ascii raw_status)))
          | Some part ->
              let usage =
                match Json.find "usage" doc with
                | Some usage ->
                    let input = vnum usage "total_input_tokens" in
                    let output = vnum usage "total_output_tokens" in
                    let thought = vnum usage "total_thought_tokens" in
                    let total = vnum usage "total_tokens" in
                    let video_tokens =
                      match Json.find "output_tokens_by_modality" usage with
                      | Some (Json.Array items) ->
                          List.find_map
                            (fun item ->
                              if vstr item "modality" = Some "video" then
                                vnum item "tokens"
                              else None)
                            items
                      | _ -> None
                    in
                    Some
                      (Json.Object
                         (num_field "inputTokens" input
                         @ num_field "outputTokens"
                             (match (output, thought) with
                              | Some o, Some t -> Some (o +. t)
                              | other, None -> other
                              | None, other -> other)
                         @ num_field "reasoningTokens" thought
                         @ num_field "totalTokens" total
                         @ (match video_tokens with
                            | Some tokens ->
                                [
                                  ( "video",
                                    Json.Object
                                      [
                                        ( "output",
                                          Json.Object
                                            [ ("tokens", num_json tokens) ]
                                        );
                                      ] );
                                ]
                            | None -> [])))
                | None -> None
              in
              Ok
                {
                  url = vstr part "uri";
                  data = vstr part "data";
                  mime =
                    Option.value (vstr part "mime_type")
                      ~default:"video/mp4";
                  expires_at_ms = None;
                  duration_seconds = None;
                  usage;
                  native =
                    Some
                      (Json.Object
                         [
                           ( "google",
                             Json.Object
                               (str_field "interactionId" (vstr doc "id")
                               @ str_field "model" (vstr doc "model")
                               @ [ ("status", Json.String raw_status) ]) );
                         ]);
                })
      | "byteplus" | "volcengine" -> (
          let content = Option.value (Json.find "content" doc) ~default:Json.Null in
          match vstr content "video_url" with
          | None ->
              job_error "InvalidOutput"
                (name ^ " completed without a video URL")
          | Some url ->
              let format = vstr doc "output_format" in
              let mime =
                match format with
                | Some "mov" -> "video/quicktime"
                | _ -> "video/mp4"
              in
              let duration =
                match (vnum doc "frames", vnum doc "framespersecond") with
                | Some frames, Some fps when fps <> 0. -> Some (frames /. fps)
                | _ -> vnum doc "duration"
              in
              let expires =
                match vnum doc "updated_at" with
                | Some updated -> Some ((updated +. 86400.) *. 1000.)
                | None ->
                    Some
                      ((Unix.gettimeofday () +. 86400.) *. 1000.)
              in
              let usage =
                match Json.find "usage" doc with
                | Some usage ->
                    let completion = vnum usage "completion_tokens" in
                    Some
                      (Json.Object
                         (num_field "outputTokens" completion
                         @ num_field "totalTokens" (vnum usage "total_tokens")
                         @ (match completion with
                            | Some tokens ->
                                [
                                  ( "video",
                                    Json.Object
                                      [
                                        ( "output",
                                          Json.Object
                                            [ ("tokens", num_json tokens) ]
                                        );
                                      ] );
                                ]
                            | None -> [])))
                | None -> None
              in
              Ok
                {
                  url = Some url;
                  data = None;
                  mime;
                  expires_at_ms = expires;
                  duration_seconds = duration;
                  usage;
                  native =
                    Some
                      (Json.Object
                         [
                           ( provider,
                             Json.Object
                               (str_field "taskId" (vstr doc "id")
                               @ str_field "model" (vstr doc "model")
                               @ num_field "seed" (vnum doc "seed")
                               @ str_field "ratio" (vstr doc "ratio")
                               @ str_field "resolution"
                                   (vstr doc "resolution")
                               @ num_field "duration" (vnum doc "duration")
                               @ num_field "framesPerSecond"
                                   (vnum doc "framespersecond")
                               @ opt_field "generateAudio"
                                   (Json.find "generate_audio" doc)
                               @ opt_field "draft" (Json.find "draft" doc)
                               @ str_field "serviceTier"
                                   (vstr doc "service_tier")
                               @ num_field "frames" (vnum doc "frames")
                               @ str_field "outputFormat" format
                               @ str_field "lastFrameUrl"
                                   (vstr content "last_frame_url")) );
                         ]);
                })
      | "minimax" -> (
          let content = Option.value (Json.find "content" doc) ~default:Json.Null in
          match vstr content "url" with
          | None ->
              job_error "InvalidOutput"
                (name ^ " completed without a video URL")
          | Some url ->
              let usage_doc = Json.find "usage" doc in
              let usage_num key =
                Option.bind usage_doc (fun u -> vnum u key)
              in
              let positive = function
                | Some value when value > 0. -> Some value
                | _ -> None
              in
              let input_seconds = positive (usage_num "input_seconds") in
              let output_seconds = positive (usage_num "output_seconds") in
              let video_tokens = positive (usage_num "completion_tokens") in
              let images = positive (usage_num "input_image_count") in
              let usage =
                if
                  List.for_all
                    (fun value -> value = None)
                    [
                      usage_num "prompt_tokens";
                      usage_num "completion_tokens";
                      usage_num "total_tokens";
                      input_seconds;
                      output_seconds;
                      images;
                    ]
                then None
                else
                  Some
                    (Json.Object
                       (num_field "inputTokens" (usage_num "prompt_tokens")
                       @ num_field "outputTokens"
                           (usage_num "completion_tokens")
                       @ num_field "totalTokens" (usage_num "total_tokens")
                       @ (if
                            input_seconds = None && output_seconds = None
                            && video_tokens = None
                          then []
                          else
                            [
                              ( "video",
                                Json.Object
                                  ((match input_seconds with
                                    | Some seconds ->
                                        [
                                          ( "input",
                                            Json.Object
                                              [
                                                ( "seconds",
                                                  num_json seconds );
                                              ] );
                                        ]
                                    | None -> [])
                                  @
                                  if output_seconds = None
                                     && video_tokens = None
                                  then []
                                  else
                                    [
                                      ( "output",
                                        Json.Object
                                          (num_field "seconds" output_seconds
                                          @ num_field "tokens" video_tokens)
                                      );
                                    ]) );
                            ])
                       @ (match images with
                          | Some images ->
                              [
                                ( "image",
                                  Json.Object
                                    [
                                      ( "input",
                                        Json.Object
                                          [ ("images", num_json images) ] );
                                    ] );
                              ]
                          | None -> [])))
              in
              Ok
                {
                  url = Some url;
                  data = None;
                  mime = "video/mp4";
                  expires_at_ms = None;
                  duration_seconds = vnum doc "duration";
                  usage;
                  native =
                    Some
                      (Json.Object
                         [
                           ( "minimax",
                             Json.Object
                               (str_field "taskId" (vstr doc "id")
                               @ str_field "model" (vstr doc "model")
                               @ str_field "resolution"
                                   (vstr doc "resolution")
                               @ str_field "ratio" (vstr doc "ratio")
                               @ opt_field "usage" usage_doc) );
                         ]);
                })
      | "openrouter" -> (
          let url =
            match Json.find "unsigned_urls" doc with
            | Some (Json.Array (Json.String url :: _)) -> Some url
            | _ -> None
          in
          match url with
          | None ->
              job_error "InvalidOutput"
                (name ^ " completed without a video URL")
          | Some url ->
              let usage_doc = Json.find "usage" doc in
              let cost =
                Option.bind usage_doc (fun u -> vnum u "cost")
              in
              Ok
                {
                  url = Some url;
                  data = None;
                  mime = "video/mp4";
                  expires_at_ms =
                    Option.map (fun s -> s *. 1000.) (vnum doc "expires_at");
                  duration_seconds = None;
                  usage =
                    (match cost with
                     | Some cost ->
                         Some
                           (Json.Object
                              [
                                ( "cost",
                                  Json.Object
                                    [
                                      ("usd", num_json cost);
                                      ("source", Json.String "provider");
                                    ] );
                              ])
                     | None -> None);
                  native =
                    Some
                      (Json.Object
                         [
                           ( "openrouter",
                             Json.Object
                               (str_field "id" (vstr doc "id")
                               @ str_field "generationId"
                                   (vstr doc "generation_id")
                               @ num_field "cost" cost
                               @ opt_field "isByok"
                                   (Option.bind usage_doc
                                      (fun u -> Json.find "is_byok" u))) );
                         ]);
                })
      | _ -> (
          (* xAI: video {url, duration, width, height,
             respect_moderation}; usage cost_in_usd_ticks. *)
          let video = Json.find "video" doc in
          let url =
            match Option.bind video (fun v -> vstr v "url") with
            | Some "" | None -> None
            | Some _ as url -> url
          in
          let moderated =
            match Option.bind video (fun v -> Json.find "respect_moderation" v) with
            | Some (Json.Bool false) -> true
            | _ -> false
          in
          match url with
          | None when moderated ->
              job_error "ContentFilter"
                (name ^ " withheld the video for moderation")
          | None ->
              job_error "InvalidOutput"
                (name ^ " completed without a video URL")
          | Some url ->
              let usage_doc = Json.find "usage" doc in
              let ticks =
                Option.bind usage_doc (fun u -> vnum u "cost_in_usd_ticks")
              in
              Ok
                {
                  url = Some url;
                  data = None;
                  mime = "video/mp4";
                  expires_at_ms = None;
                  duration_seconds =
                    Option.bind video (fun v -> vnum v "duration");
                  usage =
                    (match ticks with
                     | Some ticks ->
                         Some
                           (Json.Object
                              [
                                ( "cost",
                                  Json.Object
                                    [
                                      ( "usd",
                                        num_json (ticks /. 10000000000.) );
                                      ("source", Json.String "provider");
                                    ] );
                              ])
                     | None -> None);
                  native =
                    Some
                      (Json.Object
                         [
                           ( "xai",
                             Json.Object
                               ([ ("requestId", Json.String id) ]
                               @ str_field "model" (vstr doc "model")
                               @ opt_field "respectModeration"
                                   (Option.bind video
                                      (fun v ->
                                        Json.find "respect_moderation" v))
                               @ opt_field "usage" usage_doc) );
                         ]);
                }))

(* Cancel: (method, path suffix) or Unsupported. *)
let video_cancel_spec ~provider ~id : (string * string, ai_error) result =
  match provider with
  | "google" -> Ok ("POST", "/interactions/" ^ encode_job_id id ^ "/cancel")
  | "byteplus" | "volcengine" ->
      Ok ("DELETE", "/contents/generations/tasks/" ^ encode_job_id id)
  | "minimax" -> Ok ("DELETE", "/v2/video_generation/" ^ encode_job_id id)
  | "xai" -> Ok ("DELETE", "/videos/" ^ encode_job_id id)
  | "openrouter" ->
      unsupported "video.cancel"
        "openrouter/openrouter-video has no way to cancel a video generation"
  | _ ->
      unsupported "video.cancel"
        (Printf.sprintf "%s/%s-video has no way to cancel a video generation"
           provider provider)

(* ---- Image jobs (image-job.test.ts) ---- *)

(* Every job call on an inline route fails Unsupported before
   sending; queued routes (Interactions) start/status/result/cancel. *)
let image_job_check (route : Provider_media.route) operation =
  if route.queued then Ok ()
  else
    unsupported
      ("image." ^ operation)
      (Printf.sprintf "%s does not support image.%s" route.name operation)

(* media-client.ts notQueued: start/status/result/cancel on an
   inline or stream route fail Unsupported before sending. Speech
   routes are all stream, so every speech job op lands here;
   transcription only AssemblyAI is queued. *)
let media_job_check ~modality (route : Provider_media.route) operation =
  if route.queued then Ok ()
  else
    unsupported
      (modality ^ "." ^ operation)
      (Printf.sprintf
         "%s/%s is not a queued route; use generate or stream"
         route.provider route.id)

let interactions_job_path id = "/interactions/" ^ encode_job_id id
let interactions_cancel_path id = interactions_job_path id ^ "/cancel"

(* ---- Promise client lifecycle (promise.test.ts) ---- *)

type promise_client = { mutable disposed : bool; is_default : bool }

let promise_client () = { disposed = false; is_default = false }
let default_promise_client = { disposed = false; is_default = true }

(* The default client has no dispose to kill its shared runtime. *)
let promise_dispose client =
  if client.is_default then
    Error
      {
        tag = "InvalidRequest";
        operation = None;
        message = "the default client cannot be disposed";
      }
  else begin
    client.disposed <- true;
    Ok ()
  end

let promise_check ?(aborted = false) ?(abort_reason = "aborted") client :
    (unit, ai_error) result =
  if client.disposed then
    invalid "this AI client has been disposed"
  else if aborted then
    Error { tag = "Aborted"; operation = None; message = abort_reason }
  else Ok ()

(* ai.text rejects built requests / tools without sending. *)
let promise_text_input ~built_request ~has_tools ~has_tool_choice :
    (unit, ai_error) result =
  if built_request || has_tools || has_tool_choice then
    invalid "ai.text takes a plain prompt; use ai.generate for tools or built requests"
  else Ok ()
