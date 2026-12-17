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

type frame_ref = { url : string option; file_id : string option; media_type : string option }

let frame_url ?media_type url = { url = Some url; file_id = None; media_type }
let frame_ref file_id = { url = None; file_id = Some file_id; media_type = None }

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

let video_options ?start_frame ?end_frame ?(references = []) ?duration
    ?aspect ?resolution ?sound ?native ~model ~prompt () =
  {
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
      unsupported "media.references" "xAI has no field for a reference video"
    else Ok ()
  in
  let mode =
    match Option.bind o.native (Json.find "mode") with
    | Some (Json.String ("edit" | "extend")) -> true
    | _ -> false
  in
  if mode then
    let video = Option.bind o.native (Json.find "video") in
    Ok
      (Json.Object
         ([
            ("model", Json.String o.model);
            ("prompt", Json.String o.prompt);
          ]
         @ (match video with Some v -> [ ("video", v) ] | None -> [])))
  else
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
               Json.Array (List.map frame_json reference_audios) );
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
          List.filter (fun (k, _) -> k <> "mode" && k <> "video") fields
      | _ -> []
    in
    Ok (Json.Object (fields @ native_fields))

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
    | "expired" when str "phase" = Some "cancelled" -> "cancelled"
    | _ -> "running"
  in
  {
    status;
    progress = Option.map (fun p -> p /. 100.) (num "progress");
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

(* ---- Image jobs (image-job.test.ts) ---- *)

(* Every job call on an inline route fails Unsupported before
   sending; queued routes (Interactions) start/status/result/cancel. *)
let image_job_check (route : Provider_media.route) operation =
  if route.queued then Ok ()
  else
    unsupported
      ("image." ^ operation)
      (Printf.sprintf "%s does not support image.%s" route.name operation)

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
