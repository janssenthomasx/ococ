(* Media protocol shapes, aligned with opencode packages/ai/src/protocols
   *-images / *-speech / *-transcription / *-embeddings / *-decisions
   and protocols/utils/image-sizing.ts. Route identities, default base
   URLs, paths, request-body lowering, image sizing, and response
   decoding for the media kinds. Transport, auth, job polling, and
   multipart upload execution stay with the caller; shapes here are
   pure so they can be checked against the original unit tests
   (test/image.test.ts, embedding.test.ts, decision.test.ts,
   image-sizing.test.ts, api-media.test.ts, media-outcomes.test.ts). *)

type kind = Image | Speech | Transcription | Embedding | Decision

let kind_name = function
  | Image -> "image"
  | Speech -> "speech"
  | Transcription -> "transcription"
  | Embedding -> "embedding"
  | Decision -> "decision"

type route = {
  id : string;
  name : string;
  provider : string;
  kind : kind;
  base_url : string option;
  path : string; (* may contain {model} / {voice} placeholders *)
  edit_path : string option;
  queued : bool; (* job-polled routes *)
  streaming : bool;
}

let route ?base_url ?edit_path ?(queued = false) ?(streaming = false) id name
    provider kind path =
  { id; name; provider; kind; base_url; path; edit_path; queued; streaming }

let google_base = "https://generativelanguage.googleapis.com/v1beta"
let openai_base = "https://api.openai.com/v1"

let routes =
  [
    route "alibaba-images" "Alibaba Images" "alibaba" Image
      "/services/aigc/multimodal-generation/generation";
    route "cloudflare-workers-ai-images" "Cloudflare Workers AI"
      "cloudflare-workers-ai" Image "/{model}";
    route ~base_url:google_base "google-images" "Google Images" "google"
      Image "/models/{model}:generateContent";
    route ~base_url:google_base ~queued:true "google-interactions-images"
      "Google Interactions Images" "google" Image "/interactions";
    route ~base_url:"https://api.meta.ai/v1" "meta-images" "Meta Images"
      "meta" Image "/images/generations" ~edit_path:"/images/edits";
    route ~base_url:"https://api.minimax.io/v1" "minimax-images"
      "MiniMax Images" "minimax" Image "/image_generation";
    route ~base_url:openai_base ~streaming:true "openai-images"
      "OpenAI Images" "openai" Image "/images/generations"
      ~edit_path:"/images/edits";
    route ~base_url:"https://api.x.ai/v1" "xai-images" "xAI Images" "xai"
      Image "/images/generations" ~edit_path:"/images/edits";
    route ~base_url:"https://api.z.ai/api/paas/v4" "zai-images" "Z.ai Images"
      "zai" Image "/images/generations";
    route ~base_url:"https://api.cartesia.ai" ~streaming:true
      "cartesia-speech" "Cartesia" "cartesia" Speech "/tts/bytes";
    route ~base_url:"https://api.deepgram.com" "deepgram-speech" "Deepgram"
      "deepgram" Speech "/v1/speak";
    route ~base_url:"https://api.elevenlabs.io" ~streaming:true
      "elevenlabs-speech" "ElevenLabs" "elevenlabs" Speech
      "/v1/text-to-speech/{voice}";
    route ~base_url:google_base "google-speech" "Google Speech" "google"
      Speech "/models/{model}:generateContent";
    route ~base_url:openai_base ~streaming:true "openai-speech"
      "OpenAI Speech" "openai" Speech "/audio/speech";
    route ~base_url:"https://api.x.ai/v1" "xai-speech" "xAI Speech" "xai"
      Speech "/tts";
    route ~base_url:"https://api.assemblyai.com" ~queued:true
      "assemblyai-transcription" "AssemblyAI" "assemblyai" Transcription
      "/v2/transcript";
    route ~base_url:"https://api.deepgram.com" "deepgram-transcription"
      "Deepgram" "deepgram" Transcription "/v1/listen";
    route ~base_url:"https://api.elevenlabs.io" "elevenlabs-transcription"
      "ElevenLabs Transcription" "elevenlabs" Transcription
      "/v1/speech-to-text";
    route ~base_url:google_base "google-transcription" "Google Transcription"
      "google" Transcription "/models/{model}:generateContent";
    route ~base_url:openai_base ~streaming:true "openai-transcription"
      "OpenAI Transcription" "openai" Transcription "/audio/transcriptions";
    route ~base_url:google_base "google-embed-content" "Google embedContent"
      "google" Embedding "/models/{model}:batchEmbedContents";
    route "google-vertex-embed-content" "Google Vertex embedContent"
      "google-vertex" Embedding "/models/{model}:embedContent";
    route "google-vertex-predict-embeddings"
      "Google Vertex text embeddings" "google-vertex" Embedding
      "/publishers/google/models/{model}:predict";
    route ~base_url:openai_base "openai-embeddings" "OpenAI Embeddings"
      "openai" Embedding "/embeddings";
    route ~base_url:"https://api.cohere.com/v2" "cohere-embed"
      "Cohere Embed" "cohere" Embedding "/embed";
    route ~base_url:"https://openrouter.ai/api/v1" "openrouter-embeddings"
      "OpenRouter Embeddings" "openrouter" Embedding "/embeddings";
    route ~base_url:"https://ai-gateway.vercel.sh/v1" "vercel-embeddings"
      "Vercel AI Gateway Embeddings" "vercel-ai-gateway" Embedding
      "/embeddings";
    route "cloudflare-run-decisions" "Cloudflare Run" "cloudflare-workers-ai"
      Decision "";
    route ~base_url:google_base "google-decisions" "Google Decisions"
      "google" Decision "/decisions";
    route ~base_url:openai_base "openai-decisions" "OpenAI Decisions"
      "openai" Decision "/decisions";
    route ~base_url:"https://api.typesafe.ai/v1" "system-one" "System One"
      "typesafe-ai" Decision "/systemone";
    route ~base_url:"https://inference.baseten.co/v1" "baseten-system-one"
      "Baseten System One" "baseten" Decision "/systemone";
    route ~base_url:"https://openrouter.ai/api/v1" "openrouter-system-one"
      "OpenRouter System One" "openrouter" Decision "/systemone";
    route ~base_url:"https://ai-gateway.vercel.sh/v1" "vercel-decisions"
      "Vercel AI Gateway Decisions" "vercel-ai-gateway" Decision
      "/decisions";
  ]

let find_route id = List.find_opt (fun r -> r.id = id) routes
let routes_of_kind kind = List.filter (fun r -> r.kind = kind) routes

let fill_path template ~model ~voice =
  let replace_all s from repl =
    let lf = String.length from in
    let buf = Buffer.create (String.length s) in
    let rec go i =
      if i + lf <= String.length s && String.sub s i lf = from then begin
        Buffer.add_string buf repl;
        go (i + lf)
      end
      else if i < String.length s then begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
    in
    go 0;
    Buffer.contents buf
  in
  replace_all (replace_all template "{model}" model) "{voice}" voice

let path_of route ~model ~voice ~edit =
  let template =
    match (edit, route.edit_path) with
    | true, Some p -> p
    | _ -> route.path
  in
  fill_path template ~model ~voice

(* ---------- errors ---------- *)

type error = { operation : string; message : string }

let unsupported route operation message =
  Error { operation; message = Printf.sprintf "%s: %s" route.name message }

let invalid _route message =
  Error { operation = "media.invalid"; message }

(* ---------- JSON helpers ---------- *)

let obj fields =
  Json.Object
    (List.filter_map
       (fun (k, v) -> match v with None -> None | Some v -> Some (k, v))
       fields)

let str s = Some (Json.String s)
let opt_str = Option.map (fun s -> Json.String s)
let num f = Some (Json.Number (Printf.sprintf "%g" f))
let opt_num = Option.map (fun f -> Json.Number (Printf.sprintf "%g" f))
let int_ i = Some (Json.Number (string_of_int i))
let opt_int = Option.map (fun i -> Json.Number (string_of_int i))
let bool_ b = Some (Json.Bool b)

let merge base overlay =
  match (base, overlay) with
  | Json.Object xs, Json.Object ys ->
      Json.Object
        (List.filter (fun (k, _) -> not (List.mem_assoc k ys)) xs @ ys)
  | _, Json.Object _ -> overlay
  | _ -> base

let merge_native body = function
  | None -> body
  | Some native -> merge body native

(* ---------- image sizing (utils/image-sizing.ts) ---------- *)

type size = { width : int; height : int }
type shape = { aspect : string option; resolution : string option }

type limits = {
  multiple : int;
  min_edge : int option;
  max_edge : int option;
  min_pixels : int option;
  max_pixels : int option;
  max_ratio : float option;
}

let limits ?min_edge ?max_edge ?min_pixels ?max_pixels ?max_ratio multiple =
  { multiple; min_edge; max_edge; min_pixels; max_pixels; max_ratio }

let is_requested shape = shape.aspect <> None || shape.resolution <> None

(* 1K is 1, 2K is 2, 0.5K is 0.5; anything else is not a tier. *)
let tier resolution =
  let s = String.lowercase_ascii resolution in
  let n = String.length s in
  if n >= 2 && s.[n - 1] = 'k' then
    float_of_string_opt (String.sub s 0 (n - 1))
  else None

let aspect_ratio shape =
  match shape.aspect with
  | None -> 1.
  | Some aspect -> (
      match String.split_on_char ':' aspect with
      | [ w; h ] -> (
          match (float_of_string_opt w, float_of_string_opt h) with
          | Some w, Some h when h <> 0. -> w /. h
          | _ -> 1.)
      | _ -> 1.)

let target_pixels shape =
  let t =
    match shape.resolution with
    | None -> 1.
    | Some r -> Option.value (tier r) ~default:1.
  in
  (t *. 1024.) ** 2.

let fit shape limits =
  let max_ratio = Option.value limits.max_ratio ~default:infinity in
  let ratio =
    min max_ratio (max (1. /. max_ratio) (aspect_ratio shape))
  in
  let area = target_pixels shape in
  let width = sqrt (area *. ratio) in
  let height = sqrt (area /. ratio) in
  let up =
    max
      (float_of_int (Option.value limits.min_edge ~default:0)
      /. min width height)
      (sqrt (float_of_int (Option.value limits.min_pixels ~default:0) /. area))
  in
  let scaled = max 1. up in
  let down =
    min
      (float_of_int (Option.value limits.max_edge ~default:max_int)
      /. (max width height *. scaled))
      (sqrt
         (float_of_int (Option.value limits.max_pixels ~default:max_int)
         /. area)
      /. scaled)
  in
  let round =
    if down <= 1. then floor else if up >= 1. then ceil else Float.round
  in
  let snap edge =
    max limits.multiple
      (int_of_float
         (round
            (Float.round
               (edge *. scaled *. min 1. down
               /. float_of_int limits.multiple
               *. 1e6)
            /. 1e6))
      * limits.multiple)
  in
  { width = snap width; height = snap height }

let nearest shape sizes =
  let ratio = log (aspect_ratio shape) in
  let area = log (target_pixels shape) in
  let distance size =
    ( abs_float (log (float_of_int size.width /. float_of_int size.height) -. ratio),
      abs_float (log (float_of_int (size.width * size.height)) -. area) )
  in
  match sizes with
  | [] -> None
  | first :: rest ->
      Some
        (List.fold_left
           (fun best size ->
             let sr, sa = distance size in
             let br, ba = distance best in
             if abs_float (sr -. br) > 1e-9 then
               if sr < br then size else best
             else if sa < ba then size
             else best)
           first rest)

let rec gcd a b = if b = 0 then a else gcd b (a mod b)

let describe_size size =
  let d = gcd size.width size.height in
  let w = size.width / d and h = size.height / d in
  let ratio =
    if w <= 32 && h <= 32 then Printf.sprintf "%d:%d" w h
    else Printf.sprintf "%.2f:1" (float_of_int size.width /. float_of_int size.height)
  in
  Printf.sprintf "%dx%d (%s)" size.width size.height ratio

(* A size more than 2% off the requested aspect or more than sqrt2
   per edge off the requested tier misses. *)
let exact route shape limits =
  if not (is_requested shape) then Ok None
  else
    let size = fit shape limits in
    let aspect_missed =
      shape.aspect <> None
      && abs_float
           (log
              (float_of_int size.width /. float_of_int size.height
              /. aspect_ratio shape))
         > 0.02
    in
    let resolution_missed =
      match shape.resolution with
      | None -> false
      | Some r -> (
          match tier r with
          | None -> true
          | Some t ->
              abs_float
                (log (sqrt (float_of_int (size.width * size.height))
                      /. (t *. 1024.))
                /. log 2.)
              > 0.5)
    in
    if not (aspect_missed || resolution_missed) then Ok (Some size)
    else
      let requested =
        String.concat " at "
          (List.filter_map (fun x -> x) [ shape.aspect; shape.resolution ])
      in
      unsupported route
        (if shape.resolution = None then "media.aspect"
         else "media.resolution")
        (Printf.sprintf
           "can't render %s; the closest size it takes is %s. Change aspect \
            or resolution, or set the size in native"
           requested (describe_size size))

(* ---------- images ---------- *)

type image_request = {
  model : string;
  prompt : string;
  n : int option;
  aspect : string option;
  resolution : string option;
  images : string list; (* references: url / data: / file_id *)
  mask : string option;
  native : Json.t option;
}

let image_request ~model ~prompt ?n ?aspect ?resolution ?(images = [])
    ?mask ?native () =
  { model; prompt; n; aspect; resolution; images; mask; native }

let shape_of (r : image_request) =
  { aspect = r.aspect; resolution = r.resolution }

let size_string size = Printf.sprintf "%dx%d" size.width size.height

let one_per_request route (r : image_request) =
  match r.n with
  | None | Some 1 -> Ok ()
  | Some n ->
      unsupported route "media.n"
        (Printf.sprintf
           "generates one image per request; call it once per image instead \
            of n=%d"
           n)

let openai_images_body r =
  let size =
    match exact (Option.get (find_route "openai-images")) (shape_of r)
            (limits ~max_edge:3840 ~min_pixels:655360 ~max_pixels:8294400
               ~max_ratio:3. 16)
    with
    | Ok (Some s) -> Some (size_string s)
    | _ -> None
  in
  merge_native
    (obj
       [
         ("model", str r.model);
         ("prompt", str r.prompt);
         ("n", opt_int r.n);
         ("size", opt_str size);
       ])
    r.native

let xai_resolution r =
  match r.resolution with
  | None -> None
  | Some res -> Some (if Option.value (tier res) ~default:1. < 1.5 then "1k" else "2k")

let xai_images_body r =
  let reference value =
    if String.length value > 4 && String.sub value 0 5 = "file_" then
      obj [ ("file_id", str value) ]
    else obj [ ("url", str value); ("type", str "image_url") ]
  in
  let refs = List.map reference r.images in
  merge_native
    (obj
       [
         ("model", str r.model);
         ("prompt", str r.prompt);
         ( "image",
           match refs with [ one ] -> Some one | _ -> None );
         ( "images",
           match refs with
           | _ :: _ :: _ -> Some (Json.Array refs)
           | _ -> None );
         ("n", opt_int r.n);
         ("aspect_ratio", opt_str r.aspect);
         ("resolution", opt_str (xai_resolution r));
         ("response_format", str "b64_json");
       ])
    r.native

let zai_limits model =
  if String.length model >= 9 && String.sub model 0 9 = "glm-image" then
    limits ~min_edge:1024 ~max_edge:2048 ~max_pixels:(1 lsl 22) 32
  else limits ~min_edge:512 ~max_edge:2048 ~max_pixels:(1 lsl 21) 16

let zai_images_body r =
  let route = Option.get (find_route "zai-images") in
  match one_per_request route r with
  | Error e -> Error e
  | Ok () -> (
      match exact route (shape_of r) (zai_limits r.model) with
      | Error e -> Error e
      | Ok size ->
          Ok
            (merge_native
               (obj
                  [
                    ("model", str r.model);
                    ("prompt", str r.prompt);
                    ("size", opt_str (Option.map size_string size));
                  ])
               r.native))

let google_images_body r =
  let route = Option.get (find_route "google-images") in
  match one_per_request route r with
  | Error e -> Error e
  | Ok () ->
      let parts =
        Json.Array
          (obj [ ("text", str r.prompt) ]
           :: List.map
                (fun image ->
                  obj [ ("inlineData", Some (obj [ ("data", str image) ])) ])
                r.images)
      in
      Ok
        (merge_native
           (obj
              [
                ( "contents",
                  Some
                    (Json.Array
                       [ obj [ ("role", str "user"); ("parts", Some parts) ] ])
                );
                ( "generationConfig",
                  Some
                    (obj
                       [
                         ("responseModalities", Some (Json.Array [ Json.String "IMAGE" ]));
                         ( "imageConfig",
                           Some
                             (obj
                                [
                                  ("aspectRatio", opt_str r.aspect);
                                  ("imageSize", opt_str r.resolution);
                                ]) );
                       ]) );
              ])
           r.native)

let minimax_images_body r =
  merge_native
    (obj
       [
         ("model", str r.model);
         ("prompt", str r.prompt);
         ("n", opt_int r.n);
         ("aspect_ratio", opt_str r.aspect);
         ("response_format", str "base64");
       ])
    r.native

let meta_images_body r =
  merge_native
    (obj
       [
         ("model", str r.model);
         ("prompt", str r.prompt);
         ("n", opt_int r.n);
         ( "image_url",
           match r.images with
           | [] -> None
           | images ->
               Some
                 (Json.Array
                    (List.map
                       (fun i -> obj [ ("image_url", str i) ])
                       images)) );
       ])
    r.native

let alibaba_images_body r =
  let route = Option.get (find_route "alibaba-images") in
  match
    exact route (shape_of r)
      (limits ~min_pixels:(512 * 512) ~max_pixels:(2048 * 2048) 16)
  with
  | Error e -> Error e
  | Ok size ->
      Ok
        (merge_native
           (obj
              [
                ("model", str r.model);
                ( "input",
                  Some
                    (obj
                       [
                         ( "messages",
                           Some
                             (Json.Array
                                [
                                  obj
                                    [
                                      ("role", str "user");
                                      ( "content",
                                        Some
                                          (Json.Array
                                             (obj [ ("text", str r.prompt) ]
                                              :: List.map
                                                   (fun i ->
                                                     obj [ ("image", str i) ])
                                                   r.images)) );
                                    ];
                                ]) );
                       ]) );
                ( "parameters",
                  Some
                    (obj
                       [
                         ("n", opt_int r.n);
                         ( "size",
                           opt_str
                             (Option.map
                                (fun s ->
                                  Printf.sprintf "%d*%d" s.width s.height)
                                size) );
                       ]) );
              ])
           r.native)

let cloudflare_images_body r =
  let route = Option.get (find_route "cloudflare-workers-ai-images") in
  match r.n with
  | Some n when n <> 1 ->
      unsupported route "media.n"
        "generates one image per request; call it once per image"
  | _ -> (
      match r.images with
      | _ :: _ :: _ ->
          unsupported route "media.images"
            (Printf.sprintf "%s takes one input image as image_b64" r.model)
      | images ->
          let size =
            match
              exact route (shape_of r)
                (limits ~min_edge:256 ~max_edge:2048 16)
            with
            | Ok s -> s
            | Error _ -> None
          in
          Ok
            (merge_native
               (obj
                  [
                    ("prompt", str r.prompt);
                    ("image_b64", opt_str (List.nth_opt images 0));
                    ("width", opt_int (Option.map (fun s -> s.width) size));
                    ("height", opt_int (Option.map (fun s -> s.height) size));
                  ])
               r.native))

(* image response decoding: data[] with b64_json / url *)

type image_result = {
  images : (string * string) list; (* (kind, value): b64|url *)
  revised_prompt : string option;
  warnings : string list;
}

let decode_images route body =
  match Json.find "data" body with
  | Some (Json.Array items) ->
      let withheld =
        List.filter_map
          (fun (i, item) ->
            match Json.find "respect_moderation" item with
            | Some (Json.Bool false) -> Some (i + 1)
            | _ -> None)
          (List.mapi (fun i x -> (i, x)) items)
      in
      if items <> [] && List.length withheld = List.length items then
        Error
          {
            operation = "media.content_policy";
            message =
              Printf.sprintf "%s withheld every image for content moderation"
                route.name;
          }
      else
        let images =
          List.filter_map
            (fun item ->
              if Json.find "respect_moderation" item = Some (Json.Bool false)
              then None
              else
                match
                  ( Json.find "b64_json" item,
                    Json.find "url" item )
                with
                | Some (Json.String b64), _ -> Some ("b64", b64)
                | _, Some (Json.String url) -> Some ("url", url)
                | _ -> None)
            items
        in
        if images = [] then
          invalid route (Printf.sprintf "%s returned no images" route.name)
        else
          let revised =
            match items with
            | first :: _ -> (
                match Json.find "revised_prompt" first with
                | Some (Json.String s) -> Some s
                | _ -> None)
            | [] -> None
          in
          let warnings =
            if withheld = [] then []
            else
              [
                Printf.sprintf
                  "%s %s of %d %s withheld by xAI moderation"
                  (if List.length withheld = 1 then "Image" else "Images")
                  (String.concat ", " (List.map string_of_int withheld))
                  (List.length items)
                  (if List.length withheld = 1 then "was" else "were");
              ]
          in
          Ok { images; revised_prompt = revised; warnings }
  | _ -> invalid route (Printf.sprintf "%s returned no images" route.name)

(* ---------- speech ---------- *)

type speech_request = {
  model : string;
  text : string;
  voice : string option;
  instructions : string option;
  format : string option;
  speed : float option;
  language : string option;
  timestamps : bool;
  stream : bool;
  native : Json.t option;
}

let speech_request ~model ~text ?voice ?instructions ?format ?speed
    ?language ?(timestamps = false) ?(stream = false) ?native () =
  { model; text; voice; instructions; format; speed; language; timestamps;
    stream; native }

let openai_speech_formats = [ "mp3"; "opus"; "aac"; "flac"; "wav"; "pcm" ]
let openai_pcm_sample_rate = 24000

(* sse is not supported for tts-1 / tts-1-hd *)
let openai_speech_supports_sse model =
  not
    (model = "tts-1" || model = "tts-1-hd"
    || (String.length model > 6 && String.sub model 0 6 = "tts-1-"))

let openai_speech_body r =
  let route = Option.get (find_route "openai-speech") in
  if r.timestamps then
    unsupported route "media.timestamps" "does not return timestamps"
  else
    match r.format with
    | Some f when not (List.mem f openai_speech_formats) ->
        unsupported route "media.format"
          (Printf.sprintf
             "supports the mp3, opus, aac, flac, wav, and pcm formats, not \
              \"%s\""
             f)
    | _ ->
        Ok
          (merge_native
             (obj
                [
                  ("model", str r.model);
                  ("input", str r.text);
                  ("voice", opt_str r.voice);
                  ("instructions", opt_str r.instructions);
                  ("response_format", opt_str r.format);
                  ("speed", opt_num r.speed);
                  ( "stream_format",
                    if r.stream && openai_speech_supports_sse r.model then
                      str "sse"
                    else None );
                ])
             r.native)

let cartesia_speech_body r =
  merge_native
    (obj
       [
         ("model_id", str r.model);
         ("transcript", str r.text);
         ( "voice",
           Option.map
             (fun v -> obj [ ("mode", str "id"); ("id", str v) ])
             r.voice );
         ("language", opt_str r.language);
         ( "output_format",
           Some
             (obj
                [
                  ("container", str (Option.value r.format ~default:"mp3"));
                  ("sample_rate", int_ 44100);
                ]) );
       ])
    r.native

let deepgram_speech_body r =
  merge_native (obj [ ("text", str r.text) ]) r.native

let deepgram_speech_query r =
  "model=" ^ r.model
  ^ (match r.format with Some f -> "&encoding=" ^ f | None -> "")

let elevenlabs_speech_body r =
  merge_native
    (obj
       [
         ("text", str r.text);
         ("model_id", str r.model);
         ("language_code", opt_str r.language);
         ( "voice_settings",
           Option.map
             (fun s -> obj [ ("speed", num s) ])
             r.speed );
       ])
    r.native

let xai_speech_body r =
  merge_native
    (obj
       [
         ("model", str r.model);
         ("text", str r.text);
         ("voice_id", opt_str r.voice);
         ("language", opt_str r.language);
         ("speed", opt_num r.speed);
         ( "output_format",
           Option.map
             (fun f -> obj [ ("codec", str f) ])
             r.format );
       ])
    r.native

let google_speech_body r =
  merge_native
    (obj
       [
         ( "contents",
           Some
             (Json.Array
                [
                  obj
                    [
                      ( "parts",
                        Some
                          (Json.Array [ obj [ ("text", str r.text) ] ]) );
                    ];
                ]) );
         ( "generationConfig",
           Some
             (obj
                [
                  ( "responseModalities",
                    Some (Json.Array [ Json.String "AUDIO" ]) );
                  ( "speechConfig",
                    Some
                      (obj
                         [
                           ( "voiceConfig",
                             Option.map
                               (fun v ->
                                 obj
                                   [
                                     ( "prebuiltVoiceConfig",
                                       Some (obj [ ("voiceName", str v) ]) );
                                   ])
                               r.voice );
                           ("languageCode", opt_str r.language);
                         ]) );
                ]) );
       ])
    r.native

(* OpenAI speech SSE events *)
type speech_event =
  | Speech_delta of string (* base64 audio *)
  | Speech_done of (float option * float option * float option)
  | Speech_unknown of string

let decode_speech_event body =
  match Json.find "type" body with
  | Some (Json.String "speech.audio.delta") -> (
      match Json.find "audio" body with
      | Some (Json.String audio) -> Ok (Speech_delta audio)
      | _ -> Error { operation = "media.invalid"; message = "missing audio" })
  | Some (Json.String "speech.audio.done") ->
      let usage = Json.find "usage" body in
      let field name =
        match usage with
        | Some u -> (
            match Json.find name u with
            | Some v -> Json.as_float v
            | None -> None)
        | None -> None
      in
      Ok
        (Speech_done
           (field "input_tokens", field "output_tokens", field "total_tokens"))
  | Some (Json.String other) -> Ok (Speech_unknown other)
  | _ -> Error { operation = "media.invalid"; message = "missing type" }

(* ---------- transcription ---------- *)

type transcription_request = {
  model : string;
  audio_url : string option;
  language : string option;
  prompt : string option;
  format : string option;
  timestamps : bool;
  diarize : bool;
  native : Json.t option;
}

let transcription_request ~model ?audio_url ?language ?prompt ?format
    ?(timestamps = false) ?(diarize = false) ?native () =
  { model; audio_url; language; prompt; format; timestamps; diarize; native }

(* multipart field shapes for form routes *)
let openai_transcription_fields r =
  List.filter_map
    (fun (k, v) -> Option.map (fun v -> (k, v)) v)
    [
      ("model", Some r.model);
      ("language", r.language);
      ("prompt", r.prompt);
      ("response_format", r.format);
      ( "timestamp_granularities[]",
        if r.timestamps then Some "word" else None );
    ]

let elevenlabs_transcription_fields r =
  List.filter_map
    (fun (k, v) -> Option.map (fun v -> (k, v)) v)
    [
      ("model_id", Some r.model);
      ("language_code", r.language);
      ("diarize", if r.diarize then Some "true" else None);
      ("timestamps_granularity", if r.timestamps then Some "word" else None);
    ]

let assemblyai_transcription_body r =
  merge_native
    (obj
       [
         ("audio_url", opt_str r.audio_url);
         ("speech_model", str r.model);
         ("language_code", opt_str r.language);
         ("speaker_labels", if r.diarize then bool_ true else None);
       ])
    r.native

let deepgram_transcription_query r =
  "model=" ^ r.model
  ^ (match r.language with Some l -> "&language=" ^ l | None -> "")
  ^ (if r.diarize then "&diarize=true" else "")
  ^ "&smart_format=true"

let google_transcription_body r =
  merge_native
    (obj
       [
         ( "contents",
           Some
             (Json.Array
                [
                  obj
                    [
                      ( "parts",
                        Some
                          (Json.Array
                             [
                               obj
                                 [
                                   ( "text",
                                     str
                                       (Option.value r.prompt
                                          ~default:
                                            "Transcribe this audio.") );
                                 ];
                               obj
                                 [
                                   ( "fileData",
                                     Some
                                       (obj
                                          [
                                            ("fileUri", opt_str r.audio_url);
                                          ]) );
                                 ];
                             ]) );
                    ];
                ]) );
       ])
    r.native

type transcription_result = {
  text : string;
  language : string option;
  duration : float option;
}

let decode_transcription route body =
  let text =
    match
      ( Json.find "text" body,
        Json.find "transcript" body )
    with
    | Some (Json.String t), _ -> Some t
    | _, Some (Json.String t) -> Some t
    | _ -> None
  in
  match text with
  | None ->
      invalid route
        (Printf.sprintf "%s returned no transcript" route.name)
  | Some text ->
      Ok
        {
          text;
          language =
            (match Json.find "language" body with
             | Some (Json.String l) -> Some l
             | _ -> None);
          duration =
            (match Json.find "duration" body with
             | Some v -> Json.as_float v
             | None -> None);
        }

(* AssemblyAI job status mapping (job-outcomes identity.status:
   an unknown state is invalid output, not running). *)
let assemblyai_job_status body =
  match Ai_job_outcomes.assemblyai_status body with
  | Ai_job_outcomes.Running -> `Pending
  | Ai_job_outcomes.Completed -> `Completed
  | Ai_job_outcomes.Failed _ -> `Failed
  | _ -> `Unknown

(* ---------- embeddings ---------- *)

type embedding_request = {
  model : string;
  values : string list;
  dimensions : int option;
  input_type : string option;
  native : Json.t option;
}

let embedding_request ~model ~values ?dimensions ?input_type ?native () =
  { model; values; dimensions; input_type; native }

let google_embed_max_batch = 100

let openai_embeddings_body r =
  merge_native
    (obj
       [
         ("encoding_format", str "float");
         ("model", str r.model);
         ( "input",
           Some (Json.Array (List.map (fun v -> Json.String v) r.values)) );
         ("dimensions", opt_int r.dimensions);
       ])
    r.native

let google_task_type = function
  | Some "query" -> Some "RETRIEVAL_QUERY"
  | Some "document" -> Some "RETRIEVAL_DOCUMENT"
  | other -> other

let google_embed_body r =
  let fields =
    obj
      [
        ("taskType", opt_str (google_task_type r.input_type));
        ("outputDimensionality", opt_int r.dimensions);
      ]
  in
  merge_native
    (obj
       [
         ( "requests",
           Some
             (Json.Array
                (List.map
                   (fun value ->
                     merge
                       (obj
                          [
                            ("model", str ("models/" ^ r.model));
                            ( "content",
                              Some
                                (obj
                                   [
                                     ( "parts",
                                       Some
                                         (Json.Array
                                            [ obj [ ("text", str value) ] ])
                                     );
                                   ]) );
                          ])
                       fields)
                   r.values)) );
       ])
    r.native

let vertex_predict_embeddings_body r =
  merge_native
    (obj
       [
         ( "instances",
           Some
             (Json.Array
                (List.map
                   (fun value ->
                     obj
                       [
                         ("content", str value);
                         ( "task_type",
                           opt_str (google_task_type r.input_type) );
                       ])
                   r.values)) );
         ( "parameters",
           Some
             (obj [ ("outputDimensionality", opt_int r.dimensions) ]) );
       ])
    r.native

type embedding_result = {
  embeddings : float list list;
  input_tokens : float option;
  total_tokens : float option;
}

let floats_of_json = function
  | Json.Array items -> List.filter_map Json.as_float items
  | _ -> []

(* base64 little-endian float32 *)
let base64_decode s =
  let table =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let value c =
    match String.index_opt table c with Some i -> i | None -> -1
  in
  let buf = Buffer.create (String.length s * 3 / 4) in
  let acc = ref 0 and bits = ref 0 in
  String.iter
    (fun c ->
      if c <> '=' && c <> '\n' && c <> '\r' then
        let v = value c in
        if v >= 0 then begin
          acc := (!acc lsl 6) lor v;
          bits := !bits + 6;
          if !bits >= 8 then begin
            bits := !bits - 8;
            Buffer.add_char buf (Char.chr ((!acc lsr !bits) land 0xff))
          end
        end)
    s;
  Buffer.contents buf

let float32_of_bytes bytes offset =
  let bits =
    Int32.logor
      (Int32.of_int (Char.code bytes.[offset]))
      (Int32.logor
         (Int32.shift_left (Int32.of_int (Char.code bytes.[offset + 1])) 8)
         (Int32.logor
            (Int32.shift_left (Int32.of_int (Char.code bytes.[offset + 2])) 16)
            (Int32.shift_left (Int32.of_int (Char.code bytes.[offset + 3])) 24)))
  in
  Int32.float_of_bits bits

let decode_openai_embeddings body =
  let route = Option.get (find_route "openai-embeddings") in
  match Json.find "data" body with
  | Some (Json.Array items) ->
      let indexed =
        List.mapi
          (fun pos item ->
            let index =
              match Json.find "index" item with
              | Some v -> Option.value (Json.as_int v) ~default:pos
              | None -> pos
            in
            (index, Json.find "embedding" item))
          items
      in
      let sorted = List.sort (fun (a, _) (b, _) -> compare a b) indexed in
      let rec collect acc = function
        | [] -> Ok (List.rev acc)
        | (_, Some (Json.Array _ as arr)) :: rest ->
            collect (floats_of_json arr :: acc) rest
        | (_, Some (Json.String b64)) :: rest ->
            let bytes = base64_decode b64 in
            if String.length bytes mod 4 <> 0 then
              invalid route
                (Printf.sprintf
                   "%s returned an invalid base64 embedding: byte length %d \
                    is not a multiple of 4"
                   route.name (String.length bytes))
            else
              let vec =
                List.init (String.length bytes / 4) (fun i ->
                    float32_of_bytes bytes (i * 4))
              in
              collect (vec :: acc) rest
        | _ :: _ ->
            invalid route
              (Printf.sprintf "%s returned an invalid embedding" route.name)
      in
      (match collect [] sorted with
       | Error e -> Error e
       | Ok embeddings ->
           let usage = Json.find "usage" body in
           let field name =
             match usage with
             | Some u -> (
                 match Json.find name u with
                 | Some v -> Json.as_float v
                 | None -> None)
             | None -> None
           in
           Ok
             {
               embeddings;
               input_tokens = field "prompt_tokens";
               total_tokens = field "total_tokens";
             })
  | _ -> invalid route (Printf.sprintf "%s returned no embeddings" route.name)

let decode_google_embeddings body =
  match Json.find "embeddings" body with
  | Some (Json.Array items) ->
      Ok
        {
          embeddings =
            List.map
              (fun item ->
                match Json.find "values" item with
                | Some arr -> floats_of_json arr
                | None -> [])
              items;
          input_tokens = None;
          total_tokens = None;
        }
  | _ ->
      invalid
        (Option.get (find_route "google-embed-content"))
        "Google embedContent returned no embeddings"

(* Cohere native /v2/embed over the shared embedding request:
   inputType query|document lowers to search_query/search_document. *)
let cohere_embed_body r =
  let request =
    Provider_cohere.embed_request ~model:r.model ~texts:r.values
      ?input_type:r.input_type ?output_dimension:r.dimensions ()
  in
  let rec convert = function
    | Message.Object fields ->
        Json.Object (List.map (fun (k, v) -> (k, convert v)) fields)
    | Message.Array items -> Json.Array (List.map convert items)
    | Message.String s -> Json.String s
    | Message.Bool b -> Json.Bool b
    | Message.Null -> Json.Null
    | Message.Int i -> Json.Number (string_of_int i)
    | Message.Float f -> Json.Number (Printf.sprintf "%g" f)
  in
  match Provider_cohere.embed_body request with
  | Ok body -> merge_native (convert body) r.native
  | Error e -> Json.Object [ ("error", Json.String e.message) ]

let decode_cohere_embeddings body =
  let route = Option.get (find_route "cohere-embed") in
  let rec convert = function
    | Json.Object fields ->
        Message.Object (List.map (fun (k, v) -> (k, convert v)) fields)
    | Json.Array items -> Message.Array (List.map convert items)
    | Json.String s -> Message.String s
    | Json.Bool b -> Message.Bool b
    | Json.Null -> Message.Null
    | Json.Number n -> (
        match int_of_string_opt n with
        | Some i -> Message.Int i
        | None ->
            Message.Float (Option.value (float_of_string_opt n) ~default:0.))
  in
  match Provider_cohere.decode_embed (convert body) with
  | Ok result ->
      Ok
        {
          embeddings = result.embeddings;
          input_tokens = result.input_tokens;
          total_tokens = result.input_tokens;
        }
  | Error e -> invalid route e.message

(* ---------- decisions ---------- *)

type question =
  | Predicate of {
      name : string;
      instructions : string;
      criteria_true : string option;
      criteria_false : string option;
    }
  | Choice of {
      name : string;
      instructions : string;
      choices : (string * string option) list;
    }
  | Score of { name : string; instructions : string; labels : string list }

let question_name = function
  | Predicate q -> q.name
  | Choice q -> q.name
  | Score q -> q.name

type decision_part =
  | Text_part of string
  | Json_part of Json.t
  | Image_part of string

let openai_decisions_body ~model ~input ~questions ?native () =
  let input_part = function
    | Text_part text -> obj [ ("type", str "input_text"); ("text", str text) ]
    | Json_part (Json.Object _ as value) ->
        obj [ ("type", str "input_json"); ("data", Some value) ]
    | Json_part (Json.Array items as value)
      when List.for_all (function Json.Object _ -> true | _ -> false) items ->
        obj [ ("type", str "input_json"); ("data", Some value) ]
    | Json_part value ->
        obj
          [
            ("type", str "input_text");
            ("text", str (Json.to_string value));
          ]
    | Image_part url ->
        obj [ ("type", str "input_image"); ("image_url", str url) ]
  in
  let question_json = function
    | Predicate q ->
        let meanings =
          List.filter_map
            (fun x -> x)
            [
              Option.map (fun t -> "True means: " ^ t) q.criteria_true;
              Option.map (fun f -> "False means: " ^ f) q.criteria_false;
            ]
        in
        obj
          [
            ("name", str q.name);
            ("type", str "predicate");
            ( "instructions",
              str
                (if meanings = [] then q.instructions
                 else
                   q.instructions ^ "\n\n" ^ String.concat "\n" meanings) );
          ]
    | Choice q ->
        obj
          [
            ("name", str q.name);
            ("type", str "choice");
            ("instructions", str q.instructions);
            ( "choices",
              Some
                (Json.Array
                   (List.map
                      (fun (value, description) ->
                        obj
                          [
                            ("value", str value);
                            ( "description",
                              str (Option.value description ~default:"") );
                          ])
                      q.choices)) );
          ]
    | Score q ->
        obj
          [
            ("name", str q.name);
            ("type", str "score");
            ("instructions", str q.instructions);
            ( "labels",
              Some (Json.Array (List.map (fun l -> Json.String l) q.labels)) );
          ]
  in
  merge_native
    (obj
       [
         ("model", str model);
         ( "input",
           Some
             (Json.Array
                [
                  obj
                    [
                      ("role", str "user");
                      ( "content",
                        Some (Json.Array (List.map input_part input)) );
                    ];
                ]) );
         ( "questions",
           Some (Json.Array (List.map question_json questions)) );
       ])
    native

type answer =
  | Predicate_answer of { name : string; probability : float }
  | Choice_answer of {
      name : string;
      choice : string;
      probabilities : (string * float) list;
      confidence : float;
    }
  | Score_answer of {
      name : string;
      score : float;
      probabilities : (int * string * float) list;
      confidence : float;
    }
  | Refusal_answer of { name : string; message : string option }

let answer_name = function
  | Predicate_answer a -> a.name
  | Choice_answer a -> a.name
  | Score_answer a -> a.name
  | Refusal_answer a -> a.name

let probability_ok p = p >= 0. && p <= 1.

let decode_decisions route ~questions body =
  match Json.find "answers" body with
  | Some (Json.Array items) ->
      let decode item =
        let name =
          match Json.find "name" item with
          | Some (Json.String s) -> s
          | _ -> ""
        in
        match Json.find "type" item with
        | Some (Json.String "predicate") ->
            let p =
              match Json.find "probability" item with
              | Some v -> Option.value (Json.as_float v) ~default:(-1.)
              | None -> -1.
            in
            if probability_ok p then
              Ok (Predicate_answer { name; probability = p })
            else
              invalid route
                (Printf.sprintf "%s returned an invalid probability" route.name)
        | Some (Json.String "choice") ->
            let choice =
              match Json.find "choice" item with
              | Some (Json.String s) -> s
              | Some (Json.Bool b) -> string_of_bool b
              | _ -> ""
            in
            let probabilities =
              match Json.find "probabilities" item with
              | Some (Json.Array ps) ->
                  List.filter_map
                    (fun p ->
                      match (Json.find "value" p, Json.find "probability" p) with
                      | Some (Json.String v), Some prob ->
                          Option.map (fun f -> (v, f)) (Json.as_float prob)
                      | Some (Json.Bool b), Some prob ->
                          Option.map
                            (fun f -> (string_of_bool b, f))
                            (Json.as_float prob)
                      | _ -> None)
                    ps
              | _ -> []
            in
            let confidence =
              match Json.find "confidence" item with
              | Some v -> Option.value (Json.as_float v) ~default:0.
              | None -> 0.
            in
            Ok (Choice_answer { name; choice; probabilities; confidence })
        | Some (Json.String "score") ->
            let score =
              match Json.find "score" item with
              | Some v -> Option.value (Json.as_float v) ~default:0.
              | None -> 0.
            in
            let probabilities =
              match Json.find "probabilities" item with
              | Some (Json.Array ps) ->
                  List.filter_map
                    (fun p ->
                      match
                        ( Json.find "value" p,
                          Json.find "label" p,
                          Json.find "probability" p )
                      with
                      | Some v, Some (Json.String label), Some prob -> (
                          match (Json.as_int v, Json.as_float prob) with
                          | Some i, Some f -> Some (i, label, f)
                          | _ -> None)
                      | _ -> None)
                    ps
              | _ -> []
            in
            let confidence =
              match Json.find "confidence" item with
              | Some v -> Option.value (Json.as_float v) ~default:0.
              | None -> 0.
            in
            Ok (Score_answer { name; score; probabilities; confidence })
        | Some (Json.String "refusal") ->
            Ok
              (Refusal_answer
                 {
                   name;
                   message =
                     (match Json.find "message" item with
                      | Some (Json.String s) -> Some s
                      | _ -> None);
                 })
        | _ ->
            invalid route
              (Printf.sprintf "%s returned an unknown answer type" route.name)
      in
      let rec collect acc = function
        | [] -> Ok (List.rev acc)
        | item :: rest -> (
            match decode item with
            | Ok a -> collect (a :: acc) rest
            | Error e -> Error e)
      in
      (match collect [] items with
       | Error e -> Error e
       | Ok answers ->
           (* reorder to question order when every question is answered *)
           let ordered =
             List.filter_map
               (fun q ->
                 List.find_opt
                   (fun a -> answer_name a = question_name q)
                   answers)
               questions
           in
           Ok
             (if List.length ordered = List.length answers then ordered
              else answers))
  | _ -> invalid route (Printf.sprintf "%s returned no answers" route.name)

(* Cloudflare run envelope: result is the System One response or a
   completed run record wrapping it. *)
let cloudflare_decisions_body ~model ~input_json =
  obj [ ("model", str model); ("input", Some input_json) ]

let cloudflare_decisions_unwrap body =
  match Json.find "result" body with
  | Some (Json.Object _ as result) -> (
      match Json.find "answers" result with
      | Some _ -> Some result
      | None -> (
          match (Json.find "state" result, Json.find "result" result) with
          | Some (Json.String "Completed"), Some inner -> Some inner
          | _ -> None))
  | _ -> None
