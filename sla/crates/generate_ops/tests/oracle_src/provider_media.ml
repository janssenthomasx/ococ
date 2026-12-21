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
    route ~base_url:google_base ~queued:true "interactions-images"
      "Google Interactions Images" "google" Image "/interactions";
    route ~queued:true "interactions-images"
      "Google Interactions Images" "google-vertex" Image "/interactions";
    route ~base_url:"https://aiplatform.googleapis.com/v1" "google-images"
      "Google Images" "google-vertex" Image
      "/publishers/google/models/{model}:generateContent";
    route ~base_url:openai_base ~streaming:true "openai-images"
      "OpenAI Images" "openai" Image "/images/generations"
      ~edit_path:"/images/edits";
    (* media-entrypoints.test.ts: OpenAI Images protocol hosted by
       other providers; the package api id stays openai-images, the
       provider picks the default base (openai-compatible/azure have
       none: baseURL / resourceName settings supply it). *)
    route "openai-images" "OpenAI Images" "openai-compatible" Image
      "/images/generations" ~edit_path:"/images/edits";
    route ~base_url:"https://openrouter.ai/api/v1" "openai-images"
      "OpenAI Images" "openrouter" Image "/images/generations"
      ~edit_path:"/images/edits";
    route ~base_url:"https://ai-gateway.vercel.sh/v1" "openai-images"
      "OpenAI Images" "vercel-ai-gateway" Image "/images/generations"
      ~edit_path:"/images/edits";
    route ~base_url:"https://inference.do-ai.run/v1" "openai-images"
      "OpenAI Images" "digitalocean" Image "/images/generations"
      ~edit_path:"/images/edits";
    route "openai-images" "OpenAI Images" "azure" Image
      "/images/generations" ~edit_path:"/images/edits";
    route ~base_url:"https://api.deepinfra.com/v1/openai" "openai-images"
      "OpenAI Images" "deepinfra" Image "/images/generations"
      ~edit_path:"/images/edits";
    route ~base_url:"https://api.meta.ai/v1" "meta-images" "Meta Images"
      "meta" Image "/images/generations" ~edit_path:"/images/edits";
    route ~base_url:"https://api.minimax.io/v1" "minimax-images"
      "MiniMax Images" "minimax" Image "/image_generation";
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
    route "google-speech" "Google Speech" "google-vertex" Speech
      "/models/{model}:generateContent";
    route ~base_url:openai_base ~streaming:true "openai-speech"
      "OpenAI Speech" "openai" Speech "/audio/speech";
    route ~streaming:true "openai-speech" "OpenAI Speech"
      "openai-compatible" Speech "/audio/speech";
    route ~streaming:true "openai-speech" "OpenAI Speech" "opencode" Speech
      "/audio/speech";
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
    route ~streaming:true "openai-transcription" "OpenAI Transcription"
      "openai-compatible" Transcription "/audio/transcriptions";
    route ~streaming:true "openai-transcription" "OpenAI Transcription"
      "opencode" Transcription "/audio/transcriptions";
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
    route "openai-embeddings" "OpenAI Embeddings" "openai-compatible"
      Embedding "/embeddings";
    route ~base_url:"https://inference.do-ai.run/v1" "openai-embeddings"
      "OpenAI Embeddings" "digitalocean" Embedding "/embeddings";
    route ~base_url:"https://api.deepinfra.com/v1/openai"
      "openai-embeddings" "OpenAI Embeddings" "deepinfra" Embedding
      "/embeddings";
    route ~base_url:"https://api.fireworks.ai/inference/v1"
      "openai-embeddings" "OpenAI Embeddings" "fireworks" Embedding
      "/embeddings";
    route "openai-embeddings" "OpenAI Embeddings" "azure" Embedding
      "/embeddings";
    route "openai-embeddings" "OpenAI Embeddings" "alibaba" Embedding
      "/embeddings";
    route ~base_url:"https://api.cohere.ai/compatibility/v1"
      "openai-embeddings" "OpenAI Embeddings" "cohere" Embedding
      "/embeddings";
    route "cloudflare-run-decisions" "Cloudflare Run" "cloudflare-workers-ai"
      Decision "";
    route "cloudflare-run-decisions" "Cloudflare Run"
      "cloudflare-ai-gateway" Decision "";
    route ~base_url:"https://inference.do-ai.run/v1" "system-one"
      "System One" "digitalocean" Decision "/systemone";
    route "system-one" "System One" "opencode" Decision "/systemone";
    route "system-one" "System One" "openai-compatible" Decision
      "/systemone";
    route ~base_url:google_base "google-decisions" "Google Decisions"
      "google" Decision "/decisions";
    route ~base_url:openai_base "openai-decisions" "OpenAI Decisions"
      "openai" Decision "/decisions";
    route ~base_url:"https://api.typesafe.ai/v1" "system-one" "System One"
      "typesafe-ai" Decision "/systemone";
    route ~base_url:"https://inference.baseten.co/v1" "baseten-system-one"
      "Baseten System One" "baseten" Decision "/systemone";
    route ~base_url:"https://openrouter.ai/api/v1" "system-one"
      "OpenRouter System One" "openrouter" Decision "/systemone";
    route ~base_url:"https://ai-gateway.vercel.sh/v1" "openai-decisions"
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

(* route.unsupported (route/media-protocol.ts) carries the message
   verbatim; callers include the route name as the original does. *)
let unsupported _route operation message = Error { operation; message }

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

(* mergeJsonRecords (schema/options.ts): later records win, nested
   records merge recursively, arrays/primitives/null replace. *)
let rec merge base overlay =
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
                         if k' = k then (k, merge existing v) else (k', v'))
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
           "%s can't render %s; the closest size it takes is %s. Change \
            aspect or resolution, or set the size in native"
           route.name requested (describe_size size))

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

let native_fields r =
  match r.native with Some (Json.Object fields) -> fields | _ -> []

let native_has r key = List.mem_assoc key (native_fields r)

(* Typed native aliases lower to snake_case and are consumed; every
   other native key passes through as written. A raw snake_case key
   wins over its alias ({ output_format: alias, ...native }). *)
let lower_native r aliases =
  match r.native with
  | Some (Json.Object fields) ->
      Some
        (Json.Object
           (List.filter_map
              (fun (k, v) ->
                match List.assoc_opt k aliases with
                | Some target when List.mem_assoc target fields -> None
                | Some target -> Some (target, v)
                | None -> Some (k, v))
              fields))
  | other -> other

(* Google/Z.ai/Interactions n guard; Z.ai rejects any n <> 1
   ("returns"), the Google routes only n > 1 ("generates"). *)
let one_per_request ?(verb = "generates") ?(any = false) route
    (r : image_request) =
  match r.n with
  | Some n when (if any then n <> 1 else n > 1) ->
      unsupported route "media.n"
        (Printf.sprintf
           "%s %s one image per request; call it once per image instead of \
            n=%d"
           route.name verb n)
  | _ -> Ok ()

(* OpenAI Images (protocols/openai-images.ts): fixed size lists for
   dall-e/gpt-image-1/chatgpt-image, free limits for later gpt-image,
   pass-through multiple for gateway models. JSON edits carry
   images/mask references; inline bytes upload multipart (caller). *)
let openai_sizes model =
  let id =
    match String.rindex_opt model '/' with
    | Some i -> String.sub model (i + 1) (String.length model - i - 1)
    | None -> model
  in
  let starts prefix =
    String.length id >= String.length prefix
    && String.sub id 0 (String.length prefix) = prefix
  in
  if starts "dall-e-2" then
    `Fixed
      (List.map (fun e -> { width = e; height = e }) [ 256; 512; 1024 ])
  else if starts "dall-e-3" then
    `Fixed
      [
        { width = 1024; height = 1024 };
        { width = 1792; height = 1024 };
        { width = 1024; height = 1792 };
      ]
  else if starts "gpt-image-1" || starts "chatgpt-image" then
    `Fixed
      [
        { width = 1024; height = 1024 };
        { width = 1536; height = 1024 };
        { width = 1024; height = 1536 };
      ]
  else if starts "gpt-image-" then
    `Limits
      (limits ~max_edge:3840 ~min_pixels:655360 ~max_pixels:8294400
         ~max_ratio:3. 16)
  else `Limits (limits 16)

let openai_reference value =
  if String.length value > 4 && String.sub value 0 5 = "file_" then
    obj [ ("file_id", str value) ]
  else obj [ ("image_url", str value) ]

(* Effective mask: the request field, else native.mask as a string
   reference or an asset object ({data,mime} / {url} / {uri}). *)
let image_mask r =
  match r.mask with
  | Some _ as m -> m
  | None -> (
      match List.assoc_opt "mask" (native_fields r) with
      | Some (Json.String m) -> Some m
      | Some (Json.Object _ as asset) -> (
          match
            ( Json.find "data" asset,
              Json.find "url" asset,
              Json.find "uri" asset )
          with
          | Some (Json.String data), _, _ ->
              let mime =
                match
                  (Json.find "mime" asset, Json.find "mediaType" asset)
                with
                | Some (Json.String mime), _ -> mime
                | _, Some (Json.String mime) -> mime
                | _ -> "image/png"
              in
              Some ("data:" ^ mime ^ ";base64," ^ data)
          | _, Some (Json.String url), _ -> Some url
          | _, _, Some (Json.String uri) -> Some uri
          | _ -> None)
      | _ -> None)

(* How input images travel (openai-images.ts OpenAIImageInput):
   OpenRouter keeps edits on /images/generations as input_references
   (providers/openrouter.ts); the ChatGPT backend (baseURL under
   https://chatgpt.com/, providers/openai.ts) rejects multipart, so
   edits go as JSON; every other host uploads owned bytes multipart
   and sends references as JSON. *)
type openai_image_input = Edits | Json_edits | References

let openai_image_input ~provider ~base_url =
  if provider = "openrouter" then References
  else if
    provider = "openai"
    &&
    match base_url with
    | Some url ->
        let prefix = "https://chatgpt.com/" in
        String.length url >= String.length prefix
        && String.sub url 0 (String.length prefix) = prefix
    | None -> false
  then Json_edits
  else Edits

let starts_with prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let openai_images_body ?(provider = "openai") ?base_url
    ?default_response_format r =
  let route = Option.get (find_route "openai-images") in
  let input = openai_image_input ~provider ~base_url in
  let mask = image_mask r in
  if input = References && mask <> None then
    unsupported route "media.mask"
      (Printf.sprintf "%s image edits take no mask" provider)
  else if mask <> None && r.images = [] then
    invalid route "An OpenAI image mask requires at least one input image"
  else if provider = "deepinfra" && List.length r.images > 1 then
    (* DeepInfra's single `image` upload field keeps only one image. *)
    unsupported route "media.images"
      "deepinfra image edits take one input image"
  else if native_has r "size" && is_requested (shape_of r) then
    invalid route
      "OpenAI native.size replaces aspect and resolution; set one or the other"
  else
    (* Sizing lowering per host: OpenRouter takes aspect_ratio plus a
       resolution tier (providers/openrouter.ts imageSizing), Vercel's
       Grok models read providerOptions.xai (vercel-ai-gateway.ts),
       everyone else a pixel size. *)
    let sizing =
      if provider = "openrouter" then
        let resolution =
          match r.resolution with
          | None -> None
          | Some res ->
              let upper = String.uppercase_ascii res in
              let mapped =
                if upper = "0.5K" then "512"
                else if upper = "0.75K" then "768"
                else upper
              in
              if
                List.mem mapped [ "512"; "768"; "1K"; "1.5K"; "2K"; "4K" ]
              then Some mapped
              else None
        in
        [
          ("aspect_ratio", opt_str r.aspect);
          ("resolution", opt_str resolution);
        ]
      else if
        provider = "vercel-ai-gateway"
        && (starts_with "spacexai/" r.model || starts_with "xai/" r.model)
      then
        if r.aspect = None && r.resolution = None then []
        else
          [
            ( "providerOptions",
              Some
                (obj
                   [
                     ( "xai",
                       Some
                         (obj
                            [
                              ("aspect_ratio", opt_str r.aspect);
                              ( "resolution",
                                opt_str
                                  (Option.map
                                     (fun res ->
                                       if
                                         Option.value (tier res) ~default:1.
                                         < 1.5
                                       then "1k"
                                       else "2k")
                                     r.resolution) );
                            ]) );
                   ]) );
          ]
      else
        let size =
          if not (is_requested (shape_of r)) then None
          else
            Some
              (size_string
                 (match openai_sizes r.model with
                  | `Fixed sizes ->
                      Option.get (nearest (shape_of r) sizes)
                  | `Limits lim -> fit (shape_of r) lim))
        in
        [ ("size", opt_str size) ]
    in
    (* nativeOptions: response_format: null drops a provider default
       (openai-compatible hosts); partialImages/mask are consumed. *)
    let drop_response_format =
      List.assoc_opt "response_format" (native_fields r) = Some Json.Null
    in
    let native =
      match
        lower_native r
          [
            ("outputFormat", "output_format");
            ("outputCompression", "output_compression");
          ]
      with
      | Some (Json.Object fields) ->
          Some
            (Json.Object
               (List.filter
                  (fun (k, _) ->
                    k <> "partialImages" && k <> "mask"
                    && not (drop_response_format && k = "response_format"))
                  fields))
      | other -> other
    in
    let references =
      match input with
      | References ->
          [
            ( "input_references",
              match r.images with
              | [] -> None
              | images ->
                  Some
                    (Json.Array
                       (List.map
                          (fun image ->
                            obj
                              [
                                ("type", str "image_url");
                                ( "image_url",
                                  Some (obj [ ("url", str image) ]) );
                              ])
                          images)) );
          ]
      | Edits | Json_edits ->
          [
            ( "images",
              match r.images with
              | [] -> None
              | images ->
                  Some (Json.Array (List.map openai_reference images)) );
            ("mask", Option.map openai_reference mask);
          ]
    in
    Ok
      (merge_native
         (obj
            ([
               ("model", str r.model);
               ("prompt", str r.prompt);
             ]
            @ references
            @ [ ("n", opt_int r.n) ]
            @ sizing
            @
            if drop_response_format then []
            else
              [
                ( "response_format",
                  opt_str
                    (if native_has r "response_format" then None
                     else default_response_format) );
              ]))
         native)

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
  (* nativeOptions: responseFormat alias, raw response_format wins,
     b64_json default. *)
  let native =
    match lower_native r [ ("responseFormat", "response_format") ] with
    | Some (Json.Object fields) ->
        Some
          (Json.Object
             (if List.mem_assoc "response_format" fields then fields
              else fields @ [ ("response_format", Json.String "b64_json") ]))
    | _ -> Some (obj [ ("response_format", str "b64_json") ])
  in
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
       ])
    native

let zai_limits model =
  if String.length model >= 9 && String.sub model 0 9 = "glm-image" then
    limits ~min_edge:1024 ~max_edge:2048 ~max_pixels:(1 lsl 22) 32
  else limits ~min_edge:512 ~max_edge:2048 ~max_pixels:(1 lsl 21) 16

let zai_images_body r =
  let route = Option.get (find_route "zai-images") in
  (* protocol unsupported: ["images"] rejects before body.from *)
  if r.images <> [] then
    unsupported route "media.images" "zai/zai-images does not support images"
  else
  match one_per_request ~verb:"returns" ~any:true route r with
  | Error e -> Error e
  | Ok () -> (
      match exact route (shape_of r) (zai_limits r.model) with
      | Error e -> Error e
      | Ok size ->
          (* userID is the typed alias; a raw user_id wins and the
             alias never reaches the wire (zai-images.test.ts). *)
          let native =
            match r.native with
            | Some (Json.Object fields) ->
                let fields =
                  if List.mem_assoc "user_id" fields then
                    List.filter (fun (k, _) -> k <> "userID") fields
                  else
                    List.map
                      (fun (k, v) -> if k = "userID" then ("user_id", v) else (k, v))
                      fields
                in
                Some (Json.Object fields)
            | other -> other
          in
          Ok
            (merge_native
               (obj
                  [
                    ("model", str r.model);
                    ("prompt", str r.prompt);
                    ("size", opt_str (Option.map size_string size));
                  ])
               native))

let google_images_body r =
  let route = Option.get (find_route "google-images") in
  match one_per_request route r with
  | Error e -> Error e
  | Ok () -> (
      (* mediaPart: owned bytes inline; a url/ref source must be
         materialized first (requireInlineMedia). *)
      let part image =
        if starts_with "data:" image then
          match String.index_opt image ',' with
          | Some comma ->
              let header = String.sub image 5 (comma - 5) in
              let mime =
                match String.split_on_char ';' header with
                | mime :: _ when mime <> "" -> mime
                | _ -> "image/png"
              in
              Ok
                (obj
                   [
                     ( "inlineData",
                       Some
                         (obj
                            [
                              ("mimeType", str mime);
                              ( "data",
                                str
                                  (String.sub image (comma + 1)
                                     (String.length image - comma - 1)) );
                            ]) );
                   ])
          | None ->
              Error
                {
                  operation = "media.invalid";
                  message =
                    "Google Images requires inline media (bytes or \
                     base64); url sources must be materialized first";
                }
        else
          Error
            {
              operation = "media.invalid";
              message =
                Printf.sprintf
                  "Google Images requires inline media (bytes or base64); \
                   %s sources must be materialized first"
                  (if starts_with "file_" image then "ref" else "url");
            }
      in
      match
        List.fold_left
          (fun acc image ->
            match (acc, part image) with
            | Ok parts, Ok part -> Ok (parts @ [ part ])
            | Error e, _ -> Error e
            | _, Error e -> Error e)
          (Ok []) r.images
      with
      | Error e -> Error e
      | Ok image_parts ->
          (* Native options are generationConfig fields;
             thinkingLevel/includeThoughts nest in thinkingConfig.
             Google names the half tier 512 and rejects 0.5K. *)
          let fields = native_fields r in
          let thinking =
            obj
              [
                ("thinkingLevel", List.assoc_opt "thinkingLevel" fields);
                ("includeThoughts", List.assoc_opt "includeThoughts" fields);
              ]
          in
          let native =
            Json.Object
              (List.filter
                 (fun (k, _) ->
                   k <> "thinkingLevel" && k <> "includeThoughts")
                 fields)
          in
          let image_size =
            Option.map
              (fun resolution ->
                let upper = String.uppercase_ascii resolution in
                if upper = "0.5K" then "512" else upper)
              r.resolution
          in
          let image_config =
            if r.aspect = None && image_size = None then None
            else
              Some
                (obj
                   [
                     ("aspectRatio", opt_str r.aspect);
                     ("imageSize", opt_str image_size);
                   ])
          in
          let generation_config =
            merge
              (obj
                 [
                   ( "responseModalities",
                     Some (Json.Array [ Json.String "IMAGE" ]) );
                   ("imageConfig", image_config);
                   ( "thinkingConfig",
                     match thinking with
                     | Json.Object [] -> None
                     | _ -> Some thinking );
                 ])
              native
          in
          Ok
            (obj
               [
                 ( "contents",
                   Some
                     (Json.Array
                        [
                          obj
                            [
                              ("role", str "user");
                              ( "parts",
                                Some
                                  (Json.Array
                                     (obj [ ("text", str r.prompt) ]
                                      :: image_parts)) );
                            ];
                        ]) );
                 ("generationConfig", Some generation_config);
               ]))

(* MiniMax Images (protocols/minimax-images.ts): aspect presets,
   free width/height only on image-01, one character subject. *)
let minimax_presets model =
  let all =
    [
      ("1:1", { width = 1024; height = 1024 });
      ("16:9", { width = 1280; height = 720 });
      ("4:3", { width = 1152; height = 864 });
      ("3:2", { width = 1248; height = 832 });
      ("2:3", { width = 832; height = 1248 });
      ("3:4", { width = 864; height = 1152 });
      ("9:16", { width = 720; height = 1280 });
      ("21:9", { width = 1344; height = 576 });
    ]
  in
  if model = "image-01" then all
  else List.filter (fun (k, _) -> k <> "21:9") all

let minimax_images_body r =
  let route = Option.get (find_route "minimax-images") in
  if List.length r.images > 1 then
    unsupported route "media.images"
      "MiniMax Images takes one subject reference image"
  else if
    (native_has r "aspect_ratio" || native_has r "width"
   || native_has r "height")
    && is_requested (shape_of r)
  then
    invalid route
      "MiniMax native aspect_ratio, width and height replace aspect and \
       resolution; set one or the other"
  else
    let sizing =
      if not (is_requested (shape_of r)) then Ok []
      else
        let presets = minimax_presets r.model in
        let aspect = Option.value r.aspect ~default:"1:1" in
        let preset_ok =
          List.mem_assoc aspect presets
          && (r.resolution = None
              || Option.bind r.resolution tier = Some 1.)
        in
        if preset_ok then Ok [ ("aspect_ratio", str aspect) ]
        else if r.model = "image-01" then
          match exact route (shape_of r)
                  (limits ~min_edge:512 ~max_edge:2048 8) with
          | Error e -> Error e
          | Ok None -> Ok []
          | Ok (Some size) ->
              Ok
                [
                  ("width", int_ size.width);
                  ("height", int_ size.height);
                ]
        else
          let closest =
            Option.get (nearest (shape_of r) (List.map snd presets))
          in
          let name =
            fst
              (List.find (fun (_, v) -> v = closest) presets)
          in
          unsupported route
            (if r.resolution = None then "media.aspect"
             else "media.resolution")
            (Printf.sprintf
               "%s can't render %s; the closest size it takes is %s (%s). \
                Change aspect or resolution, or set aspect_ratio in native"
               r.model
               (String.concat " at "
                  (List.filter_map (fun x -> x) [ r.aspect; r.resolution ]))
               (size_string closest) name)
    in
    match sizing with
    | Error e -> Error e
    | Ok sizing ->
        let native =
          lower_native r
            [ ("responseFormat", "response_format");
              ("promptOptimizer", "prompt_optimizer") ]
        in
        let body =
          merge_native
            (obj
               ([
                  ("model", str r.model);
                  ("prompt", str r.prompt);
                  ( "subject_reference",
                    match r.images with
                    | [] -> None
                    | images ->
                        Some
                          (Json.Array
                             (List.map
                                (fun i ->
                                  obj
                                    [
                                      ("type", str "character");
                                      ("image_file", str i);
                                    ])
                                images)) );
                  ("n", opt_int r.n);
                ]
               @ sizing))
            native
        in
        Ok
          (match Json.find "response_format" body with
           | Some _ -> body
           | None -> merge body (obj [ ("response_format", str "base64") ]))

(* Meta Images (protocols/meta-images.ts): images list of image_url
   objects, aspect lowers to a size hint, typed aliases consumed. *)
let meta_images_body r =
  let route = Option.get (find_route "meta-images") in
  if native_has r "size" && r.aspect <> None then
    invalid route "Meta native.size replaces aspect; set one or the other"
  else
    let size =
      Option.map
        (fun aspect ->
          size_string (fit { aspect = Some aspect; resolution = None }
                         (limits 16)))
        r.aspect
    in
    Ok
      (merge_native
         (obj
            [
              ("model", str r.model);
              ("prompt", str r.prompt);
              ( "images",
                match r.images with
                | [] -> None
                | images ->
                    Some
                      (Json.Array
                         (List.map
                            (fun i -> obj [ ("image_url", str i) ])
                            images)) );
              ("n", opt_int r.n);
              ("size", opt_str size);
            ])
         (lower_native r
            [ ("outputFormat", "output_format");
              ("responseFormat", "response_format");
              ("reasoningStrength", "reasoning_strength");
              ("toolEnablement", "tool_enablement") ]))

let alibaba_images_body r =
  let route = Option.get (find_route "alibaba-images") in
  match
    exact route (shape_of r)
      (limits ~min_pixels:(512 * 512) ~max_pixels:(2048 * 2048) 16)
  with
  | Error e -> Error e
  | Ok size ->
      (* Native options are Model Studio parameters: typed aliases
         lower to snake_case, everything else rides in parameters
         (alibaba-images.test.ts). Content is images then text. *)
      let parameters =
        obj
          [
            ("n", opt_int r.n);
            ( "size",
              opt_str
                (Option.map
                   (fun s -> Printf.sprintf "%d*%d" s.width s.height)
                   size) );
          ]
      in
      let parameters =
        match r.native with
        | Some (Json.Object fields) ->
            let aliases =
              [
                ("negativePrompt", "negative_prompt");
                ("promptExtend", "prompt_extend");
                ("thinkingMode", "thinking_mode");
                ("enableSequential", "enable_sequential");
              ]
            in
            merge parameters
              (Json.Object
                 (List.filter_map
                    (fun (k, v) ->
                      match List.assoc_opt k aliases with
                      | Some target when List.mem_assoc target fields ->
                          None
                      | Some target -> Some (target, v)
                      | None -> Some (k, v))
                    fields))
        | _ -> parameters
      in
      Ok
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
                                          (List.map
                                             (fun i -> obj [ ("image", str i) ])
                                             r.images
                                          @ [ obj [ ("text", str r.prompt) ] ]))
                                   );
                                 ];
                             ]) );
                    ]) );
             ( "parameters",
               match parameters with
               | Json.Object [] -> None
               | _ -> Some parameters );
           ])

let contains_sub haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1)) in
  ln = 0 || go 0

(* FLUX.2 models only accept multipart form fields, even for a
   prompt alone (cloudflare-workers-ai-images.ts). *)
let cloudflare_flux2 model =
  starts_with "@cf/black-forest-labs/flux-2-" model

let cloudflare_images_body r =
  let route = Option.get (find_route "cloudflare-workers-ai-images") in
  let flux2 = cloudflare_flux2 r.model in
  match r.n with
  | Some n when n > 1 ->
      unsupported route "media.n"
        "Cloudflare Workers AI generates one image per request; call it \
         once per image"
  | _ -> (
      match exact route (shape_of r) (limits ~min_edge:256 ~max_edge:2048 16) with
      | Error e -> Error e
      | Ok size -> (
          match r.images with
          | _ :: _ :: _ when not flux2 ->
              unsupported route "media.images"
                (Printf.sprintf "%s takes one input image as image_b64"
                   r.model)
          | images ->
              let inline image =
                if starts_with "data:" image then
                  match String.index_opt image ',' with
                  | Some comma ->
                      Ok
                        (String.sub image (comma + 1)
                           (String.length image - comma - 1))
                  | None -> Error image
                else Error image
              in
              let inline_required image =
                Error
                  {
                    operation = "media.invalid";
                    message =
                      Printf.sprintf
                        "cloudflare-workers-ai-images requires inline media \
                         (bytes or base64); %s sources must be materialized \
                         first"
                        (if starts_with "file_" image then "ref" else "url");
                  }
              in
              (* Flux uploads ride multipart (caller); the JSON body
                 here carries the scalar form fields. Non-flux takes
                 one inline image as image_b64. *)
              match
                if flux2 then
                  match
                    List.find_map
                      (fun image ->
                        match inline image with
                        | Ok _ -> None
                        | Error _ -> Some image)
                      images
                  with
                  | Some image -> inline_required image
                  | None -> Ok None
                else
                  match images with
                  | [] -> Ok None
                  | [ image ] -> (
                      match inline image with
                      | Ok b64 -> Ok (Some b64)
                      | Error _ -> inline_required image)
                  | _ -> Ok None
              with
              | Error e -> Error e
              | Ok image_b64 ->
                  Ok
                    (merge_native
                       (obj
                          [
                            ("prompt", str r.prompt);
                            ("image_b64", opt_str image_b64);
                            ( "width",
                              opt_int (Option.map (fun s -> s.width) size) );
                            ( "height",
                              opt_int (Option.map (fun s -> s.height) size)
                            );
                          ])
                       r.native)))

(* Google Interactions Images (protocols/google-interactions-images.ts):
   queued job on /interactions; native mask/imageAnnotations are
   consumed, every other native key passes through top-level. *)
let interactions_media_item value =
  let starts prefix =
    String.length value >= String.length prefix
    && String.sub value 0 (String.length prefix) = prefix
  in
  if starts "data:" then
    match String.index_opt value ',' with
    | Some comma ->
        let header = String.sub value 5 (comma - 5) in
        let mime =
          match String.split_on_char ';' header with
          | mime :: _ when mime <> "" -> mime
          | _ -> "image/png"
        in
        obj
          [
            ("type", str "image");
            ( "data",
              str
                (String.sub value (comma + 1)
                   (String.length value - comma - 1)) );
            ("mime_type", str mime);
          ]
    | None -> obj [ ("type", str "image"); ("uri", str value) ]
  else
    let mime =
      if Filename.check_suffix value ".jpg" || Filename.check_suffix value ".jpeg"
      then "image/jpeg"
      else if Filename.check_suffix value ".webp" then "image/webp"
      else "image/png"
    in
    obj
      [ ("type", str "image"); ("uri", str value); ("mime_type", str mime) ]

let interactions_images_body r =
  let route =
    Option.get
      (List.find_opt
         (fun route -> route.id = "interactions-images")
         routes)
  in
  match r.n with
  | Some n when n > 1 ->
      unsupported route "media.n"
        (Printf.sprintf
           "%s generates one image per request; call it once per image \
            instead of n=%d"
           route.name n)
  | _ -> (
      let native_fields =
        match r.native with Some (Json.Object fields) -> fields | _ -> []
      in
      let mask = List.assoc_opt "mask" native_fields in
      let annotations = List.assoc_opt "imageAnnotations" native_fields in
      let native_format = List.assoc_opt "response_format" native_fields in
      let native =
        Json.Object
          (List.filter
             (fun (key, _) ->
               not
                 (List.mem key
                    [ "mask"; "imageAnnotations"; "response_format" ]))
             native_fields)
      in
      if mask <> None && r.images = [] then
        Error
          {
            operation = "media.invalid";
            message =
              "A Google Interactions image mask requires at least one input \
               image";
          }
      else
        let annotation_lists =
          match annotations with
          | Some (Json.Array lists) -> lists
          | _ -> []
        in
        let has_base_tag =
          List.exists
            (function
              | Json.Array items ->
                  List.exists
                    (fun item ->
                      Json.find "reference_type" item
                      = Some (Json.String "base_image"))
                    items
              | _ -> false)
            annotation_lists
        in
        let items =
          List.mapi
            (fun index image ->
              let extra =
                match List.nth_opt annotation_lists index with
                | Some (Json.Array items) -> items
                | _ -> []
              in
              let tagged =
                if mask <> None && not has_base_tag && index = 0 then
                  obj
                    [
                      ("type", str "image_metadata");
                      ("reference_type", str "base_image");
                    ]
                  :: extra
                else extra
              in
              let item = interactions_media_item image in
              if tagged = [] then item
              else
                merge item
                  (obj [ ("annotations", Some (Json.Array tagged)) ]))
            r.images
        in
        let items =
          match mask with
          | None -> items
          | Some (Json.String value) ->
              items
              @ [
                  merge (interactions_media_item value)
                    (obj
                       [
                         ( "annotations",
                           Some
                             (Json.Array
                                [
                                  obj
                                    [
                                      ("type", str "image_metadata");
                                      ("reference_type", str "mask");
                                    ];
                                ]) );
                       ]);
                ]
          | Some (Json.Object _ as value) ->
              (* Media asset object: data/uri/url plus mime/mediaType *)
              let value_string =
                match
                  ( Json.find "data" value,
                    Json.find "uri" value,
                    Json.find "url" value )
                with
                | Some (Json.String data), _, _ ->
                    let mime =
                      match
                        (Json.find "mime" value, Json.find "mediaType" value)
                      with
                      | Some (Json.String mime), _ -> mime
                      | _, Some (Json.String mime) -> mime
                      | _ -> "image/png"
                    in
                    "data:" ^ mime ^ ";base64," ^ data
                | _, Some (Json.String uri), _ -> uri
                | _, _, Some (Json.String url) -> url
                | _ -> ""
              in
              items
              @ [
                  merge (interactions_media_item value_string)
                    (obj
                       [
                         ( "annotations",
                           Some
                             (Json.Array
                                [
                                  obj
                                    [
                                      ("type", str "image_metadata");
                                      ("reference_type", str "mask");
                                    ];
                                ]) );
                       ]);
                ]
          | Some _ -> items
        in
        let input =
          items
          @
          if r.prompt = "" then []
          else [ obj [ ("type", str "text"); ("text", str r.prompt) ] ]
        in
        let image_size =
          Option.map
            (fun resolution ->
              let upper = String.uppercase_ascii resolution in
              if upper = "0.5K" then "512" else upper)
            r.resolution
        in
        let format_base =
          obj
            [
              ("type", str "image");
              ("aspect_ratio", opt_str r.aspect);
              ("image_size", opt_str image_size);
            ]
        in
        let response_format =
          match native_format with
          | Some (Json.Array entries) ->
              Json.Array
                (List.map
                   (fun entry ->
                     if Json.find "type" entry = Some (Json.String "image")
                     then merge format_base entry
                     else entry)
                   entries)
          | Some (Json.Object _ as entry) -> merge format_base entry
          | _ -> format_base
        in
        Ok
          (merge
             (obj
                [
                  ("model", str r.model);
                  ( "input",
                    if input = [] then None
                    else Some (Json.Array input) );
                  ("background", bool_ true);
                  ("store", bool_ true);
                  ("response_format", Some response_format);
                ])
             native))

(* InteractionsJob STATUS table (protocols/utils/interactions-job.ts);
   an unknown start status reads running, the next read decides. *)
let interactions_status body =
  match Json.find "status" body with
  | Some (Json.String status) -> (
      match status with
      | "queued" | "in_progress" | "requires_continuation" -> "running"
      | "requires_action" | "completed" | "incomplete" | "idle"
      | "budget_exceeded" ->
          "completed"
      | "failed" -> "failed"
      | "cancelled" -> "cancelled"
      | _ -> "running")
  | _ -> "running"

let interactions_errors body =
  match Json.find "errors" body with
  | Some (Json.Array errors) ->
      List.filter_map
        (fun error ->
          match (Json.find "code" error, Json.find "message" error) with
          | Some (Json.String code), message ->
              let segment =
                match List.rev (String.split_on_char '/' code) with
                | last :: _ -> last
                | [] -> code
              in
              let code =
                String.uppercase_ascii (String.trim segment)
                |> String.map (fun c -> if c = '-' then '_' else c)
              in
              Some
                ( code,
                  match message with
                  | Some (Json.String message) -> String.trim message
                  | _ -> "" )
          | _ -> None)
        errors
  | _ -> []

type interactions_result = {
  images : (string * string * string option) list;
      (* (kind b64|url|ref, value, mime) *)
  text : string option;
  usage : Json.t option;
  native : Json.t;
}

let decode_interactions_images ~metadata_key route body =
  let contents =
    match Json.find "steps" body with
    | Some (Json.Array steps) ->
        List.concat_map
          (fun step ->
            if Json.find "type" step = Some (Json.String "model_output")
            then
              match Json.find "content" step with
              | Some (Json.Array content) -> content
              | _ -> []
            else [])
          steps
    | _ -> []
  in
  let images =
    List.filter_map
      (fun content ->
        if Json.find "type" content <> Some (Json.String "image") then None
        else
          let mime =
            match Json.find "mime_type" content with
            | Some (Json.String mime) -> Some mime
            | _ -> None
          in
          match (Json.find "data" content, Json.find "uri" content) with
          | Some (Json.String data), _ -> Some ("b64", data, mime)
          | _, Some (Json.String uri)
            when String.length uri >= 7
                 && (String.sub uri 0 7 = "http://"
                    || (String.length uri >= 8
                       && String.sub uri 0 8 = "https://")) ->
              Some ("url", uri, mime)
          | _, Some (Json.String uri) -> Some ("ref", uri, mime)
          | _ -> None)
      contents
  in
  let text =
    contents
    |> List.filter_map (fun content ->
           if Json.find "type" content = Some (Json.String "text") then
             match Json.find "text" content with
             | Some (Json.String text) when String.trim text <> "" ->
                 Some (String.trim text)
             | _ -> None
           else None)
    |> String.concat "\n"
  in
  let text = if text = "" then None else Some text in
  if images = [] then
    let errors = interactions_errors body in
    let codes = List.map fst errors in
    let messages =
      List.filter_map
        (fun (_, message) -> if message = "" then None else Some message)
        errors
    in
    let blocked =
      List.exists
        (fun code ->
          code = "CONTENT_BLOCKED"
          || List.mem code
               [
                 "IMAGE_SAFETY";
                 "RECITATION";
                 "SAFETY";
                 "BLOCKLIST";
                 "PROHIBITED_CONTENT";
                 "SPII";
                 "MODEL_ARMOR";
                 "IMAGE_PROHIBITED_CONTENT";
                 "IMAGE_RECITATION";
                 "LANGUAGE";
               ])
        codes
    in
    if blocked then
      Error
        {
          operation = "media.content_policy";
          message =
            Printf.sprintf "%s withheld its images%s" route.name
              (if messages = [] then ""
               else ": " ^ String.concat "\n" messages);
        }
    else
      let status =
        match Json.find "status" body with
        | Some (Json.String status) -> status
        | _ -> "completed"
      in
      invalid route
        (Printf.sprintf "%s %s without an image%s" route.name status
           (match text with None -> "" | Some text -> ": " ^ text))
  else
    let usage =
      match Json.find "usage" body with
      | Some (Json.Object _ as usage) ->
          let num name =
            match Json.find name usage with
            | Some value -> Json.as_float value
            | None -> None
          in
          let input = num "total_input_tokens" in
          let cached = num "total_cached_tokens" in
          let thoughts = num "total_thought_tokens" in
          let output =
            match (num "total_output_tokens", thoughts) with
            | Some output, Some thoughts -> Some (output +. thoughts)
            | Some _ as output, None -> output
            | None, thoughts -> thoughts
          in
          let modality name kind =
            match Json.find name usage with
            | Some (Json.Array items) ->
                List.find_map
                  (fun item ->
                    if Json.find "modality" item = Some (Json.String kind)
                    then
                      match Json.find "tokens" item with
                      | Some value -> Json.as_float value
                      | None -> None
                    else None)
                  items
            | _ -> None
          in
          Some
            (obj
               [
                 ("inputTokens", opt_num input);
                 ( "nonCachedInputTokens",
                   opt_num
                     (match (input, cached) with
                      | Some input, Some cached ->
                          Some (max 0. (input -. cached))
                      | _ -> None) );
                 ("cacheReadInputTokens", opt_num cached);
                 ("outputTokens", opt_num output);
                 ("reasoningTokens", opt_num thoughts);
                 ("totalTokens", opt_num (num "total_tokens"));
                 ( "image",
                   match modality "output_tokens_by_modality" "image" with
                   | Some tokens ->
                       Some
                         (obj
                            [
                              ( "output",
                                Some (obj [ ("tokens", opt_num (Some tokens)) ]) );
                            ])
                   | None -> None );
                 ("native", Some (obj [ (metadata_key, Some usage) ]));
               ])
      | _ -> None
    in
    Ok
      {
        images;
        text;
        usage;
        native =
          obj
            [
              ( metadata_key,
                Some
                  (obj
                     [
                       ("interactionId", Json.find "id" body);
                       ("model", Json.find "model" body);
                       ("status", Json.find "status" body);
                       ("text", opt_str text);
                     ]) );
            ];
      }

(* image response decoding: data[] with b64_json / url *)

type image_result = {
  images : (string * string * string option) list;
      (* (kind, value, mime): b64|url *)
  revised_prompt : string option;
  warnings : string list;
  native : Json.t option;
}

let valid_base64 s =
  let n = String.length s in
  let pad =
    if n >= 2 && s.[n - 1] = '=' && s.[n - 2] = '=' then 2
    else if n >= 1 && s.[n - 1] = '=' then 1
    else 0
  in
  n > 0 && n mod 4 = 0
  &&
  let rec go i =
    i >= n - pad
    ||
    (match s.[i] with
     | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '+' | '/' -> go (i + 1)
     | _ -> false)
  in
  go 0

(* Magic-byte sniff for undeclared types (utils/media-type.ts). *)
let sniff_image_mime b64 =
  let table =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let head = String.sub b64 0 (min 24 (String.length b64)) in
  let buf = Buffer.create 18 in
  let acc = ref 0 and bits = ref 0 in
  String.iter
    (fun c ->
      match String.index_opt table c with
      | Some v ->
          acc := (!acc lsl 6) lor v;
          bits := !bits + 6;
          if !bits >= 8 then begin
            bits := !bits - 8;
            Buffer.add_char buf (Char.chr ((!acc lsr !bits) land 0xff))
          end
      | None -> ())
    head;
  let bytes = Buffer.contents buf in
  let starts prefix =
    String.length bytes >= String.length prefix
    && String.sub bytes 0 (String.length prefix) = prefix
  in
  if starts "\x89PNG\r\n\x1a\n" then Some "image/png"
  else if starts "\xff\xd8\xff" then Some "image/jpeg"
  else if starts "GIF8" then Some "image/gif"
  else if
    String.length bytes >= 12
    && String.sub bytes 0 4 = "RIFF"
    && String.sub bytes 8 4 = "WEBP"
  then Some "image/webp"
  else None

let decode_images ?requested_format route body =
  let invalid_output message =
    Error { operation = "media.invalid_output"; message }
  in
  (* One data[] item (MediaInput.imageOutput): b64_json wins, a data:
     URL decodes inline, any other URL stays a URL; neither fails. *)
  let data_item index item mime =
    let label = Printf.sprintf "%s result %d" route.name index in
    match (Json.find "b64_json" item, Json.find "url" item) with
    | Some (Json.String b64), _ when b64 <> "" ->
        if valid_base64 b64 then
          Ok
            ( "b64",
              b64,
              match mime with
              | Some _ as mime -> mime
              | None -> sniff_image_mime b64 )
        else invalid_output (label ^ " contains invalid base64 data")
    | _, Some (Json.String url) when starts_with "data:" url -> (
        match String.index_opt url ',' with
        | Some comma ->
            let header = String.sub url 5 (comma - 5) in
            let data_mime =
              match String.split_on_char ';' header with
              | mime :: _ when mime <> "" -> Some mime
              | _ -> None
            in
            let data =
              String.sub url (comma + 1) (String.length url - comma - 1)
            in
            if data_mime = None then
              invalid_output (label ^ " has an invalid data URL")
            else Ok ("b64", data, data_mime)
        | None -> invalid_output (label ^ " has an invalid data URL"))
    | _, Some (Json.String url) when url <> "" -> Ok ("url", url, mime)
    | _ -> invalid_output (label ^ " has neither image data nor a URL")
  in
  let collect results =
    List.fold_left
      (fun acc result ->
        match (acc, result) with
        | Ok items, Ok item -> Ok (items @ [ item ])
        | Error e, _ -> Error e
        | _, Error e -> Error e)
      (Ok []) results
  in
  match Json.find "data" body with
  | Some (Json.Array items) -> (
      (* respect_moderation / revised_prompt are xAI fields; the
         OpenAI/Meta/Z.ai schemas ignore them. *)
      let xai = route.id = "xai-images" in
      let withheld =
        if not xai then []
        else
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
        (* Z.ai: every item carries a url string; content_filter
           entries are objects with optional role/level. *)
        let zai_invalid =
          route.id = "zai-images"
          && (List.exists
                (fun item ->
                  match Json.find "url" item with
                  | Some (Json.String _) -> false
                  | _ -> true)
                items
             ||
             match Json.find "content_filter" body with
             | Some (Json.Array entries) ->
                 List.exists
                   (fun entry ->
                     match entry with
                     | Json.Object _ ->
                         (match Json.find "role" entry with
                          | Some (Json.String _) | None -> false
                          | Some _ -> true)
                         ||
                         (match Json.find "level" entry with
                          | Some (Json.Number _) | None -> false
                          | Some _ -> true)
                     | _ -> true)
                   entries
             | Some _ -> true
             | None -> false)
        in
        if zai_invalid then
          invalid_output
            (Printf.sprintf "%s returned an invalid response" route.name)
        else
          let mime =
            match route.id with
            | "meta-images" ->
                (* output_format, else the requested one, else webp *)
                let format =
                  match Json.find "output_format" body with
                  | Some (Json.String format) -> format
                  | _ -> Option.value requested_format ~default:"webp"
                in
                Some ("image/" ^ format)
            | "openai-images" -> (
                match Json.find "output_format" body with
                | Some (Json.String format) -> Some ("image/" ^ format)
                | _ -> None)
            | _ -> None
          in
          let delivered =
            List.filter
              (fun (i, _) -> not (List.mem (i + 1) withheld))
              (List.mapi (fun i x -> (i, x)) items)
          in
          match
            collect
              (List.map
                 (fun (index, item) ->
                   let item_mime =
                     if xai then
                       match Json.find "mime_type" item with
                       | Some (Json.String mime) -> Some mime
                       | _ -> None
                     else mime
                   in
                   data_item index item item_mime)
                 delivered)
          with
          | Error e -> Error e
          | Ok [] ->
              invalid_output
                (Printf.sprintf "%s returned no images" route.name)
          | Ok images ->
              let revised =
                if not xai then None
                else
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
                  let list =
                    match List.map string_of_int withheld with
                    | [ one ] -> one
                    | many ->
                        let rec split = function
                          | [ last ] -> ([], last)
                          | x :: rest ->
                              let init, last = split rest in
                              (x :: init, last)
                          | [] -> ([], "")
                        in
                        let init, last = split many in
                        String.concat ", " init ^ " and " ^ last
                  in
                  [
                    Printf.sprintf
                      "%s %s of %d %s withheld by xAI moderation"
                      (if List.length withheld = 1 then "Image" else "Images")
                      list (List.length items)
                      (if List.length withheld = 1 then "was" else "were");
                  ]
              in
              Ok
                {
                  images;
                  revised_prompt = revised;
                  warnings;
                  native =
                    (if route.id = "zai-images" then
                       Some
                         (obj
                            [
                              ( "zai",
                                Some
                                  (obj
                                     [
                                       ("created", Json.find "created" body);
                                       ("id", Json.find "id" body);
                                       ( "requestID",
                                         Json.find "request_id" body );
                                       ( "contentFilter",
                                         Json.find "content_filter" body );
                                     ]) );
                            ])
                     else None);
                })
  | _ -> (
      (* Native shapes: Google generateContent inlineData, MiniMax
         data.image_base64/image_urls (data is an object there),
         Alibaba output.choices content image, Cloudflare result. *)
      let strings name json =
        match Json.find name json with
        | Some (Json.Array items) ->
            List.filter_map
              (function Json.String value -> Some value | _ -> None)
              items
        | _ -> []
      in
      (* MiniMax answers errors with HTTP 200 and a non-zero
         base_resp.status_code (minimax-images.ts FAILURE table). *)
      let minimax_error =
        if route.id <> "minimax-images" then None
        else
          match Json.find "base_resp" body with
          | Some base_resp -> (
              match
                Option.bind (Json.find "status_code" base_resp) Json.as_float
              with
              | Some code when code <> 0. ->
                  let code = int_of_float code in
                  let message =
                    Printf.sprintf "%s failed (%d): %s" route.name code
                      (match Json.find "status_msg" base_resp with
                       | Some (Json.String msg) -> msg
                       | _ -> "unknown error")
                  in
                  let operation =
                    match code with
                    | 1026 -> "media.content_policy"
                    | 1008 -> "media.quota"
                    | 1002 -> "media.rate_limit"
                    | 1004 | 2049 -> "media.authentication"
                    | 2013 -> "media.invalid_request"
                    | _ -> "media.provider"
                  in
                  Some (Error { operation; message })
              | _ -> None)
          | None -> None
      in
      match minimax_error with
      | Some error -> error
      | None -> (
          let images_result =
            match route.id with
            | "google-images" -> (
                match Json.find "candidates" body with
                | Some (Json.Array candidates) ->
                    (* Thought parts are drafts; only non-thought
                       inlineData is a final image. *)
                    Ok
                      (List.concat_map
                         (fun candidate ->
                           match
                             Option.bind (Json.find "content" candidate)
                               (Json.find "parts")
                           with
                           | Some (Json.Array parts) ->
                               List.filter_map
                                 (fun part ->
                                   if
                                     Json.find "thought" part
                                     = Some (Json.Bool true)
                                   then None
                                   else
                                     match Json.find "inlineData" part with
                                     | Some inline -> (
                                         match Json.find "data" inline with
                                         | Some (Json.String data) ->
                                             Some
                                               ( "b64",
                                                 data,
                                                 match
                                                   Json.find "mimeType" inline
                                                 with
                                                 | Some (Json.String mime) ->
                                                     Some mime
                                                 | _ -> sniff_image_mime data )
                                         | _ -> None)
                                     | None -> None)
                                 parts
                           | _ -> [])
                         candidates)
                | _ -> Ok [])
            | "minimax-images" -> (
                match Json.find "data" body with
                | Some data ->
                    collect
                      (List.mapi
                         (fun index value ->
                           if valid_base64 value then
                             Ok ("b64", value, sniff_image_mime value)
                           else
                             invalid_output
                               (Printf.sprintf
                                  "%s result %d contains invalid base64 data"
                                  route.name index))
                         (strings "image_base64" data))
                    |> Result.map (fun b64 ->
                           b64
                           @ List.map
                               (fun value -> ("url", value, None))
                               (strings "image_urls" data))
                | None -> Ok [])
            | "alibaba-images" -> (
                match
                  Option.bind (Json.find "output" body) (Json.find "choices")
                with
                | Some (Json.Array choices) ->
                    Ok
                      (List.concat_map
                         (fun choice ->
                           match
                             Option.bind (Json.find "message" choice)
                               (Json.find "content")
                           with
                           | Some (Json.Array content) ->
                               List.filter_map
                                 (fun item ->
                                   match Json.find "image" item with
                                   | Some (Json.String url) ->
                                       Some ("url", url, None)
                                   | _ -> None)
                                 content
                           | _ -> [])
                         choices)
                | _ -> Ok [])
            | "cloudflare-workers-ai-images" -> (
                match Json.find "result" body with
                | Some (Json.Object _ as result) -> (
                    match Json.find "image" result with
                    | Some (Json.String data) ->
                        if valid_base64 data then
                          Ok [ ("b64", data, sniff_image_mime data) ]
                        else
                          invalid_output
                            (route.name
                           ^ " result contains invalid base64 data")
                    | _ -> Ok [])
                | Some (Json.String data) ->
                    Ok [ ("b64", data, sniff_image_mime data) ]
                | _ -> Ok [])
            | _ -> Ok []
          in
          match images_result with
          | Error e -> Error e
          | Ok [] ->
              if route.id = "google-images" then
                let candidates =
                  match Json.find "candidates" body with
                  | Some (Json.Array candidates) -> candidates
                  | _ -> []
                in
                let finish_reasons =
                  List.filter_map
                    (fun candidate ->
                      match Json.find "finishReason" candidate with
                      | Some (Json.String reason) -> Some reason
                      | _ -> None)
                    candidates
                in
                let content_filtered =
                  [
                    "IMAGE_SAFETY";
                    "RECITATION";
                    "SAFETY";
                    "BLOCKLIST";
                    "PROHIBITED_CONTENT";
                    "SPII";
                    "MODEL_ARMOR";
                    "IMAGE_PROHIBITED_CONTENT";
                    "IMAGE_RECITATION";
                    "LANGUAGE";
                  ]
                in
                if
                  List.exists
                    (fun reason -> List.mem reason content_filtered)
                    finish_reasons
                then
                  Error
                    {
                      operation = "media.content_policy";
                      message =
                        Printf.sprintf
                          "%s withheld its images (finish reasons: %s)"
                          route.name
                          (String.concat ", " finish_reasons);
                    }
                else
                  match
                    Option.bind (Json.find "promptFeedback" body)
                      (Json.find "blockReason")
                  with
                  | Some (Json.String reason) ->
                      Error
                        {
                          operation = "media.content_policy";
                          message =
                            Printf.sprintf "%s blocked the request (%s)%s"
                              route.name reason
                              (match
                                 Option.bind
                                   (Json.find "promptFeedback" body)
                                   (Json.find "blockReasonMessage")
                               with
                               | Some (Json.String msg) -> ": " ^ msg
                               | _ -> "");
                        }
                  | _ ->
                      let reply =
                        List.find_map
                          (fun candidate ->
                            match
                              Option.bind (Json.find "content" candidate)
                                (Json.find "parts")
                            with
                            | Some (Json.Array parts) ->
                                List.find_map
                                  (fun part ->
                                    if
                                      Json.find "thought" part
                                      = Some (Json.Bool true)
                                    then None
                                    else
                                      match Json.find "text" part with
                                      | Some (Json.String text)
                                        when String.trim text <> "" ->
                                          Some (String.trim text)
                                      | _ -> None)
                                  parts
                            | _ -> None)
                          candidates
                      in
                      invalid_output
                        (Printf.sprintf "%s returned no final images%s%s"
                           route.name
                           (if finish_reasons = [] then ""
                            else
                              Printf.sprintf " (finish reasons: %s)"
                                (String.concat ", " finish_reasons))
                           (match reply with
                            | None ->
                                "; inspect body for prompt feedback and \
                                 candidate details"
                            | Some reply -> ": " ^ reply))
              else if route.id = "minimax-images" then
                let failed =
                  match
                    Option.bind (Json.find "metadata" body)
                      (Json.find "failed_count")
                  with
                  | Some (Json.Number n) ->
                      Option.value (float_of_string_opt n) ~default:0.
                  | Some (Json.String n) ->
                      Option.value (float_of_string_opt n) ~default:0.
                  | _ -> 0.
                in
                if failed > 0. then
                  Error
                    {
                      operation = "media.content_policy";
                      message =
                        Printf.sprintf
                          "%s blocked %d image(s) for content safety"
                          route.name (int_of_float failed);
                    }
                else
                  invalid_output
                    (Printf.sprintf "%s returned no images" route.name)
              else if route.id = "cloudflare-workers-ai-images" then
                invalid_output
                  (Printf.sprintf "%s returned no image" route.name)
              else
                invalid_output
                  (Printf.sprintf "%s returned no images" route.name)
          | Ok images ->
              let native =
                match route.id with
                | "cloudflare-workers-ai-images" -> (
                    match Json.find "result" body with
                    | Some result -> (
                        match Json.find "usage" result with
                        | Some usage ->
                            Some
                              (obj
                                 [
                                   ( "cloudflare-workers-ai",
                                     Some (obj [ ("usage", Some usage) ]) );
                                 ])
                        | None -> None)
                    | None -> None)
                | "alibaba-images" ->
                    Some
                      (obj
                         [
                           ( "alibaba",
                             Some
                               (obj
                                  [
                                    ( "requestID",
                                      Json.find "request_id" body );
                                    ("usage", Json.find "usage" body);
                                  ]) );
                         ])
                | "minimax-images" ->
                    let metadata = Json.find "metadata" body in
                    Some
                      (obj
                         [
                           ( "minimax",
                             Some
                               (obj
                                  [
                                    ( "id",
                                      match Json.find "id" body with
                                      | Some Json.Null -> None
                                      | other -> other );
                                    ( "successCount",
                                      Option.bind metadata
                                        (Json.find "success_count") );
                                    ( "failedCount",
                                      Option.bind metadata
                                        (Json.find "failed_count") );
                                  ]) );
                         ])
                | _ -> None
              in
              Ok { images; revised_prompt = None; warnings = []; native }))

(* ---------- speech ---------- *)

type speech_request = {
  model : string;
  text : string;
  voice : string option;
  (* OpenAI custom voice `{ id }` passes through as written; the
     other routes take [voice] (SpeechStream.voiceID). *)
  voice_json : Json.t option;
  instructions : string option;
  format : string option;
  speed : float option;
  language : string option;
  timestamps : bool;
  stream : bool;
  native : Json.t option;
  http_body : Json.t option;
}

let speech_request ~model ~text ?voice ?voice_json ?instructions ?format
    ?speed ?language ?(timestamps = false) ?(stream = false) ?native
    ?http_body () =
  {
    model;
    text;
    voice;
    voice_json;
    instructions;
    format;
    speed;
    language;
    timestamps;
    stream;
    native;
    http_body;
  }

let native_fields_of = function
  | Some (Json.Object fields) -> fields
  | _ -> []

let native_without r keys =
  match
    List.filter (fun (k, _) -> not (List.mem k keys)) (native_fields_of r.native)
  with
  | [] -> None
  | fields -> Some (Json.Object fields)

let native_string r key =
  match Option.bind r.native (Json.find key) with
  | Some (Json.String value) -> Some value
  | _ -> None

let native_number r key =
  Option.bind (Option.bind r.native (Json.find key)) Json.as_float

(* Body layering (route/media.ts + each protocol): generated fields,
   then native, then http.body, deep-merged. *)
let speech_merge body native http_body =
  merge_native (merge_native body native) http_body

let speech_route id = Option.get (find_route id)

let openai_speech_formats = [ "mp3"; "opus"; "aac"; "flac"; "wav"; "pcm" ]
let openai_pcm_sample_rate = 24000

(* sse is not supported for tts-1 / tts-1-hd: /^tts-1(-hd)?(-|$)/ *)
let openai_speech_supports_sse model =
  let starts prefix =
    String.length model >= String.length prefix
    && String.sub model 0 (String.length prefix) = prefix
  in
  not
    (model = "tts-1" || model = "tts-1-hd" || starts "tts-1-"
    || starts "tts-1-hd-")

let openai_speech_body ?(language_allowed = false) r =
  let route = speech_route "openai-speech" in
  if r.language <> None && not language_allowed then
    unsupported route "media.language"
      (Printf.sprintf "openai/openai-speech does not support language")
  else if r.timestamps then
    unsupported route "media.timestamps"
      (route.name ^ " does not return timestamps")
  else
    match r.format with
    | Some f when not (List.mem f openai_speech_formats) ->
        unsupported route "media.format"
          (Printf.sprintf
             "%s supports the mp3, opus, aac, flac, wav, and pcm formats, \
              not \"%s\""
             route.name f)
    | _ ->
        Ok
          (speech_merge
             (obj
                [
                  ("model", str r.model);
                  ("input", str r.text);
                  ( "voice",
                    match r.voice_json with
                    | Some _ as voice -> voice
                    | None -> opt_str r.voice );
                  ("instructions", opt_str r.instructions);
                  ("response_format", opt_str r.format);
                  ("speed", opt_num r.speed);
                  ("language", opt_str r.language);
                  ( "stream_format",
                    if r.stream && openai_speech_supports_sse r.model then
                      str "sse"
                    else None );
                ])
             r.native r.http_body)

(* Cartesia (cartesia-speech.ts): SSE endpoint for stream and for
   timestamps; only raw PCM streams. *)
let cartesia_api_version = "2026-08-14"

let cartesia_uses_sse r = r.stream || r.timestamps

let cartesia_speech_path r =
  if cartesia_uses_sse r then "/tts/sse" else "/tts/bytes"

let cartesia_output_format r =
  let route = speech_route "cartesia-speech" in
  let sse = cartesia_uses_sse r in
  let format = Option.value r.format ~default:(if sse then "pcm" else "mp3") in
  let container =
    match format with
    | "pcm" -> Some "raw"
    | "wav" -> Some "wav"
    | "mp3" -> Some "mp3"
    | _ -> None
  in
  match container with
  | None ->
      unsupported route "media.format"
        (Printf.sprintf "%s supports the pcm, wav, and mp3 formats, not \"%s\""
           route.name format)
  | Some container when sse && container <> "raw" ->
      unsupported route "media.format"
        (Printf.sprintf
           "%s streams and timestamps only raw PCM; request format \"pcm\" \
            instead of \"%s\""
           route.name format)
  | Some container ->
      let sample_rate =
        Option.value (native_number r "sampleRate") ~default:44100.
      in
      Ok
        (obj
           [
             ("container", str container);
             ( "encoding",
               if container = "mp3" then None
               else
                 str
                   (Option.value (native_string r "encoding")
                      ~default:"pcm_s16le") );
             ("sample_rate", num sample_rate);
             ( "bit_rate",
               if container = "mp3" then
                 num (Option.value (native_number r "bitRate") ~default:128000.)
               else None );
           ])

let cartesia_speech_body r =
  let route = speech_route "cartesia-speech" in
  match r.voice with
  | None ->
      Error
        {
          operation = "media.invalid";
          message = "Cartesia requires a voice id; pass it as `voice`";
        }
  | Some voice -> (
      match cartesia_output_format r with
      | Error _ as error -> error
      | Ok output_format ->
          ignore route;
          Ok
            (speech_merge
               (obj
                  [
                    ("model_id", str r.model);
                    ("transcript", str r.text);
                    ( "voice",
                      Some
                        (obj [ ("mode", str "id"); ("id", str voice) ]) );
                    ("output_format", Some output_format);
                    ("language", opt_str r.language);
                    ( "generation_config",
                      Option.map
                        (fun s -> obj [ ("speed", num s) ])
                        r.speed );
                    ( "add_timestamps",
                      if r.timestamps then bool_ true else None );
                  ])
               (native_without r [ "sampleRate"; "bitRate"; "encoding" ])
               r.http_body))

(* Deepgram (deepgram-speech.ts): native options ride the query, not
   the body; format maps to encoding/container. *)
let deepgram_format_map = function
  | "mp3" -> Some ("mp3", None)
  | "wav" -> Some ("linear16", Some "wav")
  | "pcm" -> Some ("linear16", Some "none")
  | "opus" -> Some ("opus", None)
  | "flac" -> Some ("flac", None)
  | "aac" -> Some ("aac", None)
  | _ -> None

let deepgram_audio_format r =
  let mapped = Option.bind r.format deepgram_format_map in
  ( (match native_string r "encoding" with
     | Some _ as encoding -> encoding
     | None -> Option.map fst mapped),
    match native_string r "container" with
    | Some _ as container -> container
    | None -> Option.bind mapped snd )

let deepgram_speech_body r =
  let route = speech_route "deepgram-speech" in
  if r.timestamps then
    unsupported route "media.timestamps"
      (route.name ^ " does not return timestamps")
  else if
    r.format <> None
    && deepgram_format_map (Option.value r.format ~default:"") = None
    && native_string r "encoding" = None
  then
    unsupported route "media.format"
      (Printf.sprintf "%s has no encoding for format \"%s\"; pass native.encoding"
         route.name (Option.value r.format ~default:""))
  else
    Ok (merge_native (obj [ ("text", str r.text) ]) r.http_body)

let query_scalar = function
  | Json.String value -> Some value
  | Json.Number raw -> (
      match float_of_string_opt raw with
      | Some value when Float.is_integer value && abs_float value < 1e15 ->
          Some (Printf.sprintf "%.0f" value)
      | _ -> Some raw)
  | Json.Bool value -> Some (if value then "true" else "false")
  | _ -> None

(* MediaInput.query: scalars (or scalar arrays) only, String(value);
   JS object spread keeps first key position, later value wins. *)
let query_of_fields route_id fields =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | (_, Json.Null) :: rest -> go acc rest
    | (key, Json.Array items) :: rest -> (
        let values = List.map query_scalar items in
        if List.exists (fun value -> value = None) values then
          Error
            {
              operation = "media.invalid";
              message =
                Printf.sprintf "%s cannot send \"%s\" as a query parameter"
                  route_id key;
            }
        else
          go
            ((key, List.filter_map (fun value -> value) values)
            :: List.remove_assoc key acc)
            rest)
    | (key, value) :: rest -> (
        match query_scalar value with
        | Some scalar -> go ((key, [ scalar ]) :: List.remove_assoc key acc) rest
        | None ->
            Error
              {
                operation = "media.invalid";
                message =
                  Printf.sprintf "%s cannot send \"%s\" as a query parameter"
                    route_id key;
              })
  in
  (* remove_assoc + prepend would reorder; rebuild in first-seen order *)
  match go [] fields with
  | Error _ as error -> error
  | Ok reversed ->
      let order =
        List.fold_left
          (fun acc (key, _) ->
            if List.mem key acc then acc else acc @ [ key ])
          [] fields
      in
      Ok
        (List.filter_map
           (fun key ->
             Option.map (fun values -> (key, values)) (List.assoc_opt key reversed))
           order)

let deepgram_speech_query r =
  let encoding, container = deepgram_audio_format r in
  let native =
    List.filter
      (fun (k, _) ->
        not (List.mem k [ "encoding"; "container"; "sampleRate"; "bitRate" ]))
      (native_fields_of r.native)
  in
  let fields =
    native
    @ [ ("model", Json.String r.model) ]
    @ (match encoding with
       | Some encoding -> [ ("encoding", Json.String encoding) ]
       | None -> [])
    @ (match container with
       | Some container -> [ ("container", Json.String container) ]
       | None -> [])
    @ (match Option.bind r.native (Json.find "sampleRate") with
       | Some value -> [ ("sample_rate", value) ]
       | None -> [])
    @ (match Option.bind r.native (Json.find "bitRate") with
       | Some value -> [ ("bit_rate", value) ]
       | None -> [])
    @ (match r.speed with
       | Some speed -> [ ("speed", Json.Number (Printf.sprintf "%g" speed)) ]
       | None -> [])
  in
  query_of_fields "deepgram-speech" fields

(* ElevenLabs (elevenlabs-speech.ts): output_format is a query
   parameter; voice id in the path; /stream and /with-timestamps
   suffixes. *)
let elevenlabs_output_format r =
  let route = speech_route "elevenlabs-speech" in
  let format =
    match native_string r "outputFormat" with
    | Some _ as format -> format
    | None -> (
        match Option.value r.format ~default:"mp3" with
        | "mp3" -> Some "mp3_44100_128"
        | "pcm" -> Some "pcm_24000"
        | "wav" -> Some "wav_24000"
        | "opus" -> Some "opus_48000_64"
        | _ -> None)
  in
  match format with
  | None ->
      unsupported route "media.format"
        (Printf.sprintf
           "%s has no default output format for \"%s\"; pass native.outputFormat"
           route.name (Option.value r.format ~default:""))
  | Some format
    when r.stream
         && String.length format >= 4
         && String.sub format 0 4 = "wav_" ->
      unsupported route "media.format"
        (Printf.sprintf
           "%s streams mp3, pcm, opus, ulaw, and alaw but not \"%s\"; use \
            generate for WAV"
           route.name format)
  | Some format -> Ok format

let elevenlabs_speech_query r =
  match elevenlabs_output_format r with
  | Ok format -> Ok [ ("output_format", [ format ]) ]
  | Error _ as error -> error

let encode_uri_component value =
  let buf = Buffer.create (String.length value) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~'
      | '!' | '\'' | '(' | ')' | '*' ->
          Buffer.add_char buf c
      | c -> Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    value;
  Buffer.contents buf

let elevenlabs_speech_path r =
  "/v1/text-to-speech/"
  ^ encode_uri_component (Option.value r.voice ~default:"")
  ^ (if r.stream then "/stream" else "")
  ^ if r.timestamps then "/with-timestamps" else ""

let elevenlabs_speech_body r =
  match r.voice with
  | None ->
      Error
        {
          operation = "media.invalid";
          message = "ElevenLabs requires a voice id; pass it as `voice`";
        }
  | Some _ -> (
      match elevenlabs_output_format r with
      | Error _ as error -> error
      | Ok _ ->
          Ok
            (speech_merge
               (obj
                  [
                    ("text", str r.text);
                    ("model_id", str r.model);
                    ("language_code", opt_str r.language);
                    ( "voice_settings",
                      Option.map (fun s -> obj [ ("speed", num s) ]) r.speed
                    );
                  ])
               (native_without r [ "outputFormat" ])
               r.http_body))

(* xAI (xai-speech.ts): no model field; voice/language defaults;
   output_format always carries codec + sample_rate. *)
let xai_speech_body r =
  let route = speech_route "xai-speech" in
  let format = Option.value r.format ~default:"mp3" in
  if not (List.mem format [ "mp3"; "wav"; "pcm"; "mulaw"; "alaw" ]) then
    unsupported route "media.format"
      (Printf.sprintf
         "%s supports the mp3, wav, pcm, mulaw, and alaw formats, not \"%s\""
         route.name format)
  else
    Ok
      (speech_merge
         (obj
            [
              ("text", str r.text);
              ("voice_id", str (Option.value r.voice ~default:"eve"));
              ("language", str (Option.value r.language ~default:"auto"));
              ( "output_format",
                Some
                  (obj
                     [
                       ("codec", str format);
                       ( "sample_rate",
                         num
                           (Option.value (native_number r "sampleRate")
                              ~default:24000.) );
                       ( "bit_rate",
                         if format = "mp3" then
                           Option.map num (native_number r "bitRate")
                           |> Option.join
                         else None );
                     ]) );
              ("speed", opt_num r.speed);
              ( "with_timestamps",
                if r.timestamps then bool_ true else None );
            ])
         (native_without r [ "sampleRate"; "bitRate" ])
         r.http_body)

(* Google (google-speech.ts): native merges into generationConfig,
   http.body over the whole document; only explicit pcm format. *)
let google_speech_body r =
  let route = speech_route "google-speech" in
  if r.timestamps then
    unsupported route "media.timestamps"
      (route.name ^ " does not return timestamps")
  else if r.format <> None && r.format <> Some "pcm" then
    unsupported route "media.format"
      (route.name
       ^ " only accepts raw PCM as an explicit format; omit it to accept \
          the provider's default output")
  else
    let generation_config =
      merge_native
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
           ])
        r.native
    in
    Ok
      (merge_native
         (obj
            [
              ( "contents",
                Some
                  (Json.Array
                     [
                       obj
                         [
                           ("role", str "user");
                           ( "parts",
                             Some
                               (Json.Array [ obj [ ("text", str r.text) ] ]) );
                         ];
                     ]) );
              ("generationConfig", Some generation_config);
            ])
         r.http_body)

let google_speech_path ~model ~stream =
  if stream then "/models/" ^ model ^ ":streamGenerateContent?alt=sse"
  else "/models/" ^ model ^ ":generateContent"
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
