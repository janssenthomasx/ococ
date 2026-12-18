(* Speech pure layer ported from opencode packages/ai/test/speech.test.ts
   (read as text only): audio description by actual requested format,
   unsupported pre-flight checks, speed validation, usage-header parsing,
   stream-failure classification, ElevenLabs timestamp records. *)

type audio_info = {
  format : string;
  encoding : string option;
  sample_rate : int option;
  channels : int option;
}

type described = { media_type : string; info : audio_info option }

let mime_of_format = function
  | "wav" -> "audio/wav"
  | "pcm" -> "audio/pcm"
  | "opus" -> "audio/ogg"
  | "aac" -> "audio/aac"
  | "flac" -> "audio/flac"
  | "mp3" -> "audio/mpeg"
  | _ -> "application/octet-stream"

(* OpenAI: describe in the format the body actually asked for
   (native/http body response_format wins over the format field). *)
let describe_openai ~format ~native_format =
  let format = Option.value native_format ~default:(Option.value format ~default:"mp3") in
  if format = "pcm" then
    {
      media_type = "audio/pcm";
      info =
        Some
          {
            format = "pcm";
            encoding = Some "pcm_s16le";
            sample_rate = Some 24000;
            channels = Some 1;
          };
    }
  else
    {
      media_type = mime_of_format format;
      info =
        Some { format; encoding = None; sample_rate = None; channels = None };
    }

(* Deepgram (deepgram-speech.ts finish): headerless encodings are
   linear16 (24000 default), mulaw/alaw (8000); raw encodings ride in
   a default WAV container; default encoding is MP3. *)
let describe_deepgram ~encoding ~container ~sample_rate =
  let headerless =
    match encoding with
    | Some "linear16" -> Some ("pcm_s16le", "audio/pcm", 24000)
    | Some "mulaw" -> Some ("pcm_mulaw", "audio/mulaw", 8000)
    | Some "alaw" -> Some ("pcm_alaw", "audio/alaw", 8000)
    | _ -> None
  in
  let container =
    match container with
    | Some _ as container -> container
    | None -> if headerless = None then None else Some "wav"
  in
  match (headerless, container) with
  | Some (codec, media_type, default_rate), Some "none" ->
      {
        media_type;
        info =
          Some
            {
              format = "pcm";
              encoding = Some codec;
              sample_rate = Some (Option.value sample_rate ~default:default_rate);
              channels = Some 1;
            };
      }
  | _ ->
      let format =
        if container = Some "wav" then "wav"
        else Option.value encoding ~default:"mp3"
      in
      {
        media_type = mime_of_format format;
        info =
          Some
            { format; encoding = None; sample_rate = None; channels = None };
      }

let sample_rate_of_mime mime =
  match mime with
  | None -> None
  | Some mime -> (
      let lower = String.lowercase_ascii mime in
      let rec find i =
        if i + 5 > String.length lower then None
        else if String.sub lower i 5 = "rate=" then
          let digits = Buffer.create 8 in
          let rec take j =
            if j < String.length lower && lower.[j] >= '0' && lower.[j] <= '9'
            then begin
              Buffer.add_char digits lower.[j];
              take (j + 1)
            end
          in
          take (i + 5);
          int_of_string_opt (Buffer.contents digits)
        else find (i + 1)
      in
      find 0)

(* Google (google-speech.ts finish): WAV stays WAV; anything else is
   raw PCM at the mime's rate (24000 default), mediaType preserved. *)
let describe_google ~mime_type =
  let sample_rate = Option.value (sample_rate_of_mime mime_type) ~default:24000 in
  let base =
    match mime_type with
    | Some mime -> (
        match String.index_opt mime ';' with
        | Some i -> String.lowercase_ascii (String.trim (String.sub mime 0 i))
        | None -> String.lowercase_ascii (String.trim mime))
    | None -> ""
  in
  if base = "audio/wav" then
    {
      media_type = "audio/wav";
      info =
        Some
          {
            format = "wav";
            encoding = None;
            sample_rate = Some sample_rate;
            channels = None;
          };
    }
  else
    {
      media_type =
        Option.value mime_type
          ~default:(Printf.sprintf "audio/L16;codec=pcm;rate=%d" sample_rate);
      info =
        Some
          {
            format = "pcm";
            encoding = Some "pcm_s16le";
            sample_rate = Some sample_rate;
            channels = Some 1;
          };
    }

(* ---------- unsupported pre-flight ---------- *)

type unsupported = { operation : string; provider : string; route : string }

let provider_of_route = function
  | "openai-speech" -> "openai"
  | "google-speech" -> "google"
  | "elevenlabs-speech" -> "elevenlabs"
  | "cartesia-speech" -> "cartesia"
  | "deepgram-speech" -> "deepgram"
  | "xai-speech" -> "xai"
  | other -> other

(* /^gemini-3\.8-.*-tts(?:-|$)/ *)
let is_gemini_38_tts model =
  let prefix = "gemini-3.8-" in
  let n = String.length model and p = String.length prefix in
  if n < p || String.sub model 0 p <> prefix then false
  else
    let rec go i =
      if i + 4 > n then false
      else if
        String.sub model i 4 = "-tts"
        && (i + 4 = n || model.[i + 4] = '-')
      then true
      else go (i + 1)
    in
    go p

let is_gemini_38 = is_gemini_38_tts

(* Returns Some unsupported when the route cannot produce the request;
   checked before any network I/O. timestamps=false never asks.
   Field order follows each protocol's `unsupported` list
   (route/media.ts rejectUnsupported runs before body.from). *)
let check_unsupported_full ?speed ?language ?provider
    ?(language_allowed = false) ~route ~model ~format ~timestamps
    ~instructions ~voice ~stream () =
  (* ?speed/?language wrap the request's own option values. *)
  let speed = Option.join speed in
  let language = Option.join language in
  let provider =
    match provider with Some provider -> provider | None -> provider_of_route route
  in
  let mk operation = Some { operation; provider; route } in
  let present value = value <> None in
  match route with
  | "openai-speech" ->
      if present language && not language_allowed then mk "media.language"
      else if timestamps then mk "media.timestamps"
      else if
        match format with
        | Some f ->
            not (List.mem f [ "mp3"; "opus"; "aac"; "flac"; "wav"; "pcm" ])
        | None -> false
      then mk "media.format"
      else None
  | "google-speech" ->
      if present instructions then mk "media.instructions"
      else if present speed then mk "media.speed"
      else if timestamps then mk "media.timestamps"
      else if format = Some "pcm" && is_gemini_38_tts model && not stream
      then mk "media.format"
      else if
        match format with Some f -> f <> "pcm" | None -> false
      then mk "media.format"
      else None
  | "elevenlabs-speech" ->
      if present instructions then mk "media.instructions"
      else if stream && format = Some "wav" then mk "media.format"
      else None
  | "cartesia-speech" ->
      if present instructions then mk "media.instructions"
      else if
        match format with
        | Some f -> not (List.mem f [ "pcm"; "wav"; "mp3" ])
        | None -> false
      then mk "media.format"
      else if (stream || timestamps) && format <> None && format <> Some "pcm"
      then mk "media.format"
      else None
  | "deepgram-speech" ->
      if present voice then mk "media.voice"
      else if present language then mk "media.language"
      else if present instructions then mk "media.instructions"
      else if timestamps then mk "media.timestamps"
      else None
  | "xai-speech" ->
      if present instructions then mk "media.instructions"
      else if
        match format with
        | Some f ->
            not (List.mem f [ "mp3"; "wav"; "pcm"; "mulaw"; "alaw" ])
        | None -> false
      then mk "media.format"
      else None
  | _ -> None

let check_unsupported ~route ~model ~format ~timestamps ~instructions ~voice
    ~stream =
  check_unsupported_full ~route ~model ~format ~timestamps ~instructions
    ~voice ~stream ()

let valid_speed = function
  | None -> true
  | Some speed -> speed > 0. && Float.is_finite speed

(* Usage headers: empty/whitespace/non-numeric/negative/non-finite
   are ignored; a trimmed valid number is kept. *)
let parse_usage_header value =
  match value with
  | None -> None
  | Some raw -> (
      let trimmed = String.trim raw in
      if trimmed = "" then None
      else
        match float_of_string_opt trimmed with
        | Some n when n >= 0. && Float.is_finite n -> Some n
        | _ -> None)

(* ---------- stream failure classification ---------- *)

type stream_error =
  | Provider_incomplete (* truncated stream, no finish *)
  | Invalid_output of string (* malformed frame, body kept *)
  | Invalid_request of string (* provider error frame, body kept *)
  | Content_filter of string

let classify_openai_frame frame =
  match Json.parse frame with
  | Error _ -> Some (Invalid_output frame)
  | Ok json -> (
      match Json.find "type" json with
      | Some (Json.String "speech.audio.delta") -> (
          match Json.find "audio" json with
          | Some (Json.String audio) ->
              (* base64 alphabet check *)
              let ok =
                String.for_all
                  (fun c ->
                    (c >= 'A' && c <= 'Z')
                    || (c >= 'a' && c <= 'z')
                    || (c >= '0' && c <= '9')
                    || c = '+' || c = '/' || c = '=')
                  audio
              in
              if ok then None else Some (Invalid_output frame)
          | _ -> Some (Invalid_output frame))
      | _ -> None)

let classify_cartesia_frame frame =
  match Json.parse frame with
  | Ok json when Json.find "type" json = Some (Json.String "error") ->
      let title =
        match Json.find "title" json with
        | Some (Json.String s) -> s
        | _ -> "error"
      in
      let message =
        match Json.find "message" json with
        | Some (Json.String s) -> s
        | _ -> ""
      in
      Some
        (Invalid_request
           (Printf.sprintf "Cartesia stream failed (%s): %s" title message))
  | _ -> None

let classify_google_body body =
  match Json.parse body with
  | Ok json -> (
      match Json.find "promptFeedback" json with
      | Some feedback when Json.find "blockReason" feedback <> None ->
          Some (Content_filter body)
      | _ -> None)
  | Error _ -> None

(* ---------- ElevenLabs timestamped records (NDJSON, chunk-split) ---------- *)

type timestamp_item = { text : string; start_seconds : float; end_seconds : float }

type record = { audio_base64 : string; items : timestamp_item list }

let parse_record line =
  match Json.parse line with
  | Error _ -> None
  | Ok json ->
      let audio =
        match Json.find "audio_base64" json with
        | Some (Json.String s) -> s
        | _ -> ""
      in
      let items =
        match Json.find "alignment" json with
        | Some alignment ->
            let strings name =
              match Json.find name alignment with
              | Some (Json.Array values) ->
                  List.filter_map
                    (function Json.String s -> Some s | _ -> None)
                    values
              | _ -> []
            in
            let floats name =
              match Json.find name alignment with
              | Some (Json.Array values) ->
                  List.filter_map Json.as_float values
              | _ -> []
            in
            let chars = strings "characters" in
            let starts = floats "character_start_times_seconds" in
            let ends = floats "character_end_times_seconds" in
            List.mapi
              (fun i text ->
                {
                  text;
                  start_seconds = (try List.nth starts i with _ -> 0.);
                  end_seconds = (try List.nth ends i with _ -> 0.);
                })
              chars
        | None -> []
      in
      Some { audio_base64 = audio; items }

(* Feed network chunks; complete NDJSON lines yield records in order,
   each record expands to audio-delta then timestamps events. *)
let records_of_chunks chunks =
  let buffer = ref "" in
  let records = ref [] in
  List.iter
    (fun chunk ->
      buffer := !buffer ^ chunk;
      let rec drain () =
        match String.index_opt !buffer '\n' with
        | Some idx ->
            let line = String.sub !buffer 0 idx in
            buffer :=
              String.sub !buffer (idx + 1) (String.length !buffer - idx - 1);
            (match parse_record (String.trim line) with
             | Some record -> records := record :: !records
             | None -> ());
            drain ()
        | None -> ()
      in
      drain ())
    chunks;
  List.rev !records

let event_types_of_records records =
  List.concat_map (fun _ -> [ "audio-delta"; "timestamps" ]) records
  @ [ "finish" ]
