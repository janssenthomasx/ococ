(* Server_media face generate_ops reads: gen_error / model_ref /
   generate_ops / voice types, voice_engines, missing-key
   wording, speech_mime and model_ref_of_json verbatim from
   lib/server_media.ml; configure logs instead of installing
   into the handler state. *)
type gen_error =
  | Model_not_found of { provider : string; model : string; message : string }
  | Unsupported_model of {
      provider : string;
      model : string;
      capability : string;
      message : string;
    }
  | Invalid_request of { message : string; field : string option }
  | Provider_request of {
      provider : string;
      reason : string;
      message : string;
      status : int option;
      retry_after_ms : int option;
    }
  | Unavailable of { message : string; service : string option }
  | Video_not_found of { id : string; message : string }
type model_ref = { provider : string; id : string; variant : string option }
let string_field payload name =
  match Json.find name payload with
  | Some (Json.String value) -> Some value
  | _ -> None
let model_ref_of_json = function
  | Json.Object _ as value -> (
      match (string_field value "providerID", string_field value "id") with
      | Some provider, Some id when provider <> "" && id <> "" ->
          Some { provider; id; variant = string_field value "variant" }
      | _ -> None)
  | _ -> None
let model_ref payload =
  match Json.find "model" payload with
  | Some value -> model_ref_of_json value
  | None -> None
type generate_ops = {
  text : prompt:string -> model:model_ref option -> (string, gen_error) result;
  image : Json.t -> (Json.t, gen_error) result;
  decisions : Json.t -> (Json.t, gen_error) result;
  transcription : Json.t -> (Json.t, gen_error) result;
  speech : Json.t -> (string * string, gen_error) result;
  video_create : Json.t -> (Json.t, gen_error) result;
  video_get : string -> (Json.t, gen_error) result;
}
let speech_mime format =
  match format with
  | Some "wav" -> "audio/wav"
  | Some "pcm" -> "audio/pcm"
  | Some "opus" -> "audio/ogg"
  | Some "aac" -> "audio/aac"
  | Some "flac" -> "audio/flac"
  | Some "mp3" | None -> "audio/mpeg"
  | Some _ -> "application/octet-stream"
type voice_engine = {
  engine_id : string;
  provider : string;
  api : string;
  transports : string list;
}
let voice_engines =
  [
    { engine_id = "openai-live"; provider = "openai"; api = "live";
      transports = [ "webrtc" ] };
    { engine_id = "openai-realtime"; provider = "openai"; api = "realtime";
      transports = [ "webrtc"; "websocket" ] };
    { engine_id = "xai-realtime"; provider = "xai"; api = "realtime";
      transports = [ "websocket" ] };
    { engine_id = "gemini-live"; provider = "google";
      api = "bidi-generate-content"; transports = [ "websocket" ] };
  ]
let missing_key_message = function
  | "openai" ->
      "Voice needs an OpenAI API key on the server (a stored key or \
       OPENAI_API_KEY). ChatGPT sign-in can't start voice sessions."
  | "xai" ->
      "Voice needs an xAI API key on the server (a stored key or \
       XAI_API_KEY)."
  | "google" ->
      "Voice needs a Google API key on the server (a stored key, \
       GEMINI_API_KEY, GOOGLE_GENERATIVE_AI_API_KEY, or GOOGLE_API_KEY)."
  | provider ->
      Printf.sprintf "Voice needs an API key on the server for provider %s."
        provider
let missing_live_key_message =
  "GPT-Live needs an OpenAI API key (a stored key or OPENAI_API_KEY) or \
   an OpenCode Console connection on the server. ChatGPT sign-in can't \
   start voice sessions."
type voice_model = {
  model : string;
  name : string;
  engine : voice_engine;
  provider : string;
  transports : string list;
  available : bool;
}
type voice_ops = {
  models : unit -> voice_model list;
  connect :
    voice_model ->
    session:Json.t option ->
    transport:Json.t ->
    (Json.t, gen_error) result;
}
let configure ?generate_ops ?voice_ops ?db:_ () =
  Host_log.add
    (Printf.sprintf "configure generate=%b voice=%b"
       (generate_ops <> None) (voice_ops <> None))
