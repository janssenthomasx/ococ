(* Media call outcomes (opencode packages/ai
   test/media-outcomes.test.ts, compaction-http.test.ts and
   stream-sequence.test.ts, read as text only): a Google media
   answer cut off or filtered fails typed, with the partial text
   callers branch on; collecting a media stream without its finish
   event is a retryable incomplete-stream Provider failure; a
   compaction checkpoint replays as the first input item; stream
   event sequences are chunk-size invariant. *)

type outcome = { reason : string; partial : string option }

let field name = function
  | Json.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with Some (Json.String value) -> Some value | _ -> None

(* Google generateContent document: candidates[0] finishReason and
   the modality part (speech inlineData / transcription text). *)
let google_media_outcome ~modality body =
  let candidate =
    match field "candidates" body with
    | Some (Json.Array (first :: _)) -> Some first
    | _ -> None
  in
  let finish =
    Option.bind candidate (fun candidate ->
        string_field "finishReason" candidate)
  in
  let parts =
    match Option.bind candidate (field "content") with
    | Some content -> (
        match field "parts" content with
        | Some (Json.Array parts) -> parts
        | _ -> [])
    | None -> []
  in
  let partial_text =
    match modality with
    | "transcription" ->
        List.find_map
          (fun part ->
            Option.bind (field "audioTranscription" part)
              (string_field "text"))
          parts
    | _ -> Some ""
  in
  match finish with
  | Some "MAX_TOKENS" ->
      Error { reason = "Incomplete"; partial = partial_text }
  | Some ("SAFETY" | "PROHIBITED_CONTENT" | "BLOCKLIST" | "SPII") ->
      Error { reason = "ContentFilter"; partial = None }
  | Some ("STOP" | "FINISH_REASON_UNSPECIFIED") -> Ok ()
  | _ ->
      (* No finish reason: a cut-off/incomplete answer. *)
      Error { reason = "Provider"; partial = None }

(* collect{Image,Speech,Transcription}Response without a finish
   event: typed incomplete stream, retryable. *)
type collect_error = { reason : string; problem : string; retryable : bool }

let collect_media_response events =
  if List.exists (fun event -> event = "finish") events then Ok events
  else
    Error
      { reason = "Provider"; problem = "incomplete-stream"; retryable = true }

(* collect{Image,Speech,Transcription}Response: the modality
   wording of the incomplete-stream failure. *)
let collect_response ~modality events =
  match collect_media_response events with
  | Ok events -> Ok events
  | Error error ->
      Error
        {
          error with
          problem =
            Printf.sprintf "The %s stream completed without a finish event"
              modality;
        }

(* Compaction over HTTP: the compact call is not streamed, its
   checkpoint output replays verbatim as the first input item of
   the next streamed call, and a tool result follows its call. *)
let compaction_checkpoint body =
  match field "output" body with
  | Some (Json.Array (first :: _)) -> Some first
  | _ -> None

let replay_input ~checkpoint items = checkpoint :: items

let tool_result_item ~id ~output =
  Json.Object
    [
      ("type", Json.String "function_call_output");
      ("call_id", Json.String id);
      ("output", Json.String output);
    ]

(* Stream-sequence equivalence: feeding the same SSE bytes in any
   chunking yields the same payload sequence. The framer buffers
   partial lines across chunks. *)
let chunk_bytes bytes size =
  let length = String.length bytes in
  let rec go offset acc =
    if offset >= length then List.rev acc
    else
      let take = min size (length - offset) in
      go (offset + take) (String.sub bytes offset take :: acc)
  in
  if size <= 0 then [ bytes ] else go 0 []

let sse_payloads_of_chunks chunks =
  let buffer = Buffer.create 256 in
  List.iter (Buffer.add_string buffer) chunks;
  match
    Stream.parse_all_result ~include_done:true (Buffer.contents buffer)
  with
  | Ok payloads -> payloads
  | Error _ -> []

(* collectImageResponse / collectTranscriptionResponse over the
   provider stream events (openai-images.ts / openai-transcription.ts
   onEvent + finish): partial/delta events fold away, the completed
   / done event is the finish; a stream ending without one is the
   retryable incomplete-stream failure, never an empty success.
   Unknown event types are ignored; an error event fails with the
   route's stream-failed wording. *)

let sse_events body =
  (match Stream.parse_all_result body with
   | Ok payloads -> payloads
   | Error _ -> [])
  |> List.filter_map (fun payload ->
         match Json.parse payload with Ok json -> Some json | Error _ -> None)

let is_sse_body body =
  let starts prefix =
    String.length body >= String.length prefix
    && String.sub body 0 (String.length prefix) = prefix
  in
  starts "data:" || starts "event:" || starts ":"
  ||
  let rec contains i =
    i + 6 <= String.length body
    && (String.sub body i 6 = "\ndata:" || contains (i + 1))
  in
  contains 0

type image_collect = {
  images : (string * string) list; (* (b64, output_format) *)
  usage : Json.t option;
}

let collect_image_events ~route_name events =
  let rec go images usage = function
    | [] ->
        if images = [] then
          Error
            {
              reason = "Provider";
              problem = "The image stream completed without a finish event";
              retryable = true;
            }
        else Ok { images = List.rev images; usage }
    | event :: rest -> (
        match string_field "type" event with
        | Some ("image_generation.completed" | "image_edit.completed") -> (
            match string_field "b64_json" event with
            | Some b64 ->
                let format =
                  Option.value (string_field "output_format" event)
                    ~default:"png"
                in
                go ((b64, format) :: images)
                  (match field "usage" event with
                   | Some _ as usage -> usage
                   | None -> usage)
                  rest
            | None -> go images usage rest)
        | Some "error" ->
            let message =
              match field "error" event with
              | Some error -> string_field "message" error
              | None -> None
            in
            Error
              {
                reason = "Provider";
                problem =
                  Printf.sprintf "%s stream failed: %s" route_name
                    (Option.value message ~default:"unknown error");
                retryable = false;
              }
        | _ -> go images usage rest)
  in
  go [] None events

type transcription_collect = {
  text : string;
  language : string option;
  duration : float option;
  usage : Json.t option;
}

let collect_transcription_events ~route_name events =
  let rec go transcript = function
    | [] -> (
        match transcript with
        | Some transcript -> Ok transcript
        | None ->
            Error
              {
                reason = "Provider";
                problem =
                  "The transcription stream completed without a finish event";
                retryable = true;
              })
    | event :: rest -> (
        match string_field "type" event with
        | Some "transcript.text.done" ->
            go
              (Some
                 {
                   text =
                     Option.value (string_field "text" event) ~default:"";
                   language =
                     Option.map String.lowercase_ascii
                       (string_field "language" event);
                   duration =
                     (match field "durationSeconds" event with
                      | Some (Json.Number raw) -> float_of_string_opt raw
                      | _ -> (
                          match field "duration" event with
                          | Some (Json.Number raw) -> float_of_string_opt raw
                          | _ -> None));
                   usage = field "usage" event;
                 })
              rest
        | Some "error" ->
            let message =
              match field "error" event with
              | Some error -> string_field "message" error
              | None -> None
            in
            Error
              {
                reason = "Provider";
                problem =
                  Printf.sprintf "%s stream failed: %s" route_name
                    (Option.value message ~default:"unknown error");
                retryable = false;
              }
        | _ -> go transcript rest)
  in
  go None events
