(* generate_image / generate_video leaves, mirroring
   tool/plugin/image-generate.ts and video-generate.ts in the
   original tree: names, descriptions, input field descriptions,
   model resolution (configured default preference with fallback
   note for image, silent fallback for video), aspect validation,
   started-job wording and background-result notices. Both tools
   register only while a model of their type is available and
   experimental.<kind>_generate is not false, with
   options.codemode {pinned:true}: inside Code Mode, listed with
   a signature in the catalog. Execution (permission, input media
   loading, background job, save, notice delivery) is the host
   handler the CLI wires; this module is the pure leaf. *)

let started_hint offered =
  if offered then
    "Keep working on other tasks, or call `wait` when you have nothing \
     else to do."
  else
    "Work on other tasks, or briefly tell the user what you started and \
     end your response."

(* session/background-result.ts render *)
let background_notice ~kind ~id ~state body =
  Printf.sprintf "<background-result kind=\"%s\" id=\"%s\" state=\"%s\">\n%s\n</background-result>"
    kind id state body

(* ---------- model resolution ---------- *)

type model = {
  provider_id : string;
  id : string;
  variants : string list;
  input : string list; (* capabilities.input *)
}

type configured = {
  provider_id : string;
  model : string;
  variant : string option;
  duration : int option;
}

(* experimental.image_generate / video_generate: false disables,
   an object may carry a default model selection (short string or
   explicit object, ConfigModel.Selection) and, for video, a
   default duration. Read per field from the last config document
   that sets it (the caller passes that document's value). *)
type setting = Disabled | Enabled of configured option

let setting_of_json = function
  | Some (Json.Bool false) -> Disabled
  | Some (Json.Object _ as value) ->
      let configured =
        match Json.find "model" value with
        | Some selection -> (
            match Config_model.decode selection with
            | Ok selection ->
                Some
                  {
                    provider_id = selection.provider_id;
                    model = selection.model;
                    variant = selection.variant;
                    duration =
                      Option.bind (Json.find "duration" value) Json.as_int;
                  }
            | Error _ -> None)
        | None -> None
      in
      Enabled configured
  | _ -> Enabled None

(* Model.Ref.parse: providerID/modelID[#variant]; the model id may
   itself contain slashes. *)
let parse_ref input =
  match String.index_opt input '/' with
  | None -> None
  | Some slash ->
      let provider_id = String.sub input 0 slash in
      let rest =
        String.sub input (slash + 1) (String.length input - slash - 1)
      in
      if provider_id = "" || rest = "" || String.contains provider_id '#'
      then None
      else
        match String.index_opt rest '#' with
        | None -> Some (provider_id, rest, None)
        | Some hash ->
            let id = String.sub rest 0 hash in
            let variant =
              String.sub rest (hash + 1) (String.length rest - hash - 1)
            in
            if id = "" || variant = "" || String.contains variant '#'
            then None
            else Some (provider_id, id, Some variant)

let ref_string (model : model) variant =
  model.provider_id ^ "/" ^ model.id
  ^ match variant with Some variant -> "#" ^ variant | None -> ""

let accepts_images (model : model) =
  List.exists
    (fun item ->
      String.length item >= 5 && String.sub item 0 5 = "image")
    model.input

type resolved = { model : model; variant : string option; note : string }

(* resolveModel shared shape; [kind] is "image" or "video".
   Image: a configured default that can't serve the call falls
   back automatically and says so in [note]. Video: silent. *)
let rec resolve ~kind ~available ~configured ~session_provider ~images input =
  let find provider_id id =
    List.find_opt
      (fun (model : model) -> model.provider_id = provider_id && model.id = id)
      available
  in
  match input with
  | Some "" -> resolve ~kind ~available ~configured ~session_provider ~images None
  | Some input -> (
      match parse_ref input with
      | None ->
          Error
            (Printf.sprintf
               "Invalid model \"%s\". Use \"providerID/modelID\" or \
                \"providerID/modelID#variant\"."
               input)
      | Some (provider_id, id, variant) -> (
          match find provider_id id with
          | None ->
              Error
                (Printf.sprintf
                   "Model \"%s/%s\" is not an available %s model. Use the \
                    models tool with type: \"%s\" to see what is available."
                   provider_id id kind kind)
          | Some model ->
              if
                variant <> None
                && not (List.mem (Option.get variant) model.variants)
              then
                Error
                  (if model.variants = [] then
                     Printf.sprintf
                       "Model \"%s/%s\" has no variants. Omit the variant."
                       provider_id id
                   else
                     Printf.sprintf
                       "Variant \"%s\" is not available for \"%s/%s\". \
                        Available: %s."
                       (Option.get variant) provider_id id
                       (String.concat ", " model.variants))
              else if kind = "image" && images && not (accepts_images model)
              then
                let capable =
                  available |> List.filter accepts_images
                  |> List.filteri (fun index _ -> index < 3)
                in
                Error
                  (if capable = [] then
                     Printf.sprintf
                       "Model \"%s/%s\" does not accept input images, and \
                        no available image model does."
                       provider_id id
                   else
                     Printf.sprintf
                       "Model \"%s/%s\" does not accept input images. \
                        Image models that do: %s."
                       provider_id id
                       (String.concat ", "
                          (List.map
                             (fun (model : model) ->
                               model.provider_id ^ "/" ^ model.id)
                             capable)))
              else Ok { model; variant; note = "" }))
  | None ->
      let preferred =
        Option.bind configured (fun configured ->
            find configured.provider_id configured.model)
      in
      let variant_missing =
        match (configured, preferred) with
        | Some { variant = Some variant; _ }, Some model ->
            not (List.mem variant model.variants)
        | _ -> false
      in
      let preferred_serves =
        match preferred with
        | Some model ->
            (not variant_missing)
            && (kind <> "image" || (not images) || accepts_images model)
        | None -> false
      in
      if preferred_serves then
        Ok
          {
            model = Option.get preferred;
            variant =
              Option.bind configured (fun configured -> configured.variant);
            note = "";
          }
      else
        let candidates =
          if kind = "image" && images then
            List.filter accepts_images available
          else available
        in
        let model =
          match
            List.find_opt
              (fun (model : model) -> Some model.provider_id = session_provider)
              candidates
          with
          | Some _ as model -> model
          | None -> (
              match candidates with [] -> None | model :: _ -> Some model)
        in
        (match model with
         | None ->
             Error
               (if kind = "image" && images then
                  "None of the available image models accept input images."
                else Printf.sprintf "No %s model is available." kind)
         | Some model ->
             let note =
               match (kind, configured) with
               | "image", Some configured ->
                   let ref =
                     configured.provider_id ^ "/" ^ configured.model
                     ^ match configured.variant with
                       | Some variant -> "#" ^ variant
                       | None -> ""
                   in
                   let reason =
                     if preferred = None then "isn't available"
                     else if variant_missing then
                       Printf.sprintf "has no variant \"%s\""
                         (Option.get configured.variant)
                     else "doesn't accept input images"
                   in
                   Printf.sprintf " %s %s; used %s/%s." ref reason
                     model.provider_id model.id
               | _ -> ""
             in
             Ok { model; variant = None; note })

(* configuredDuration: the default length only goes with the
   configured model. *)
let configured_duration configured (model : model) =
  match configured with
  | Some configured
    when configured.provider_id = model.provider_id
         && configured.model = model.id ->
      configured.duration
  | _ -> None

(* ImageAspect / VideoAspectRatio: "width:height" numbers, video
   also "auto". *)
let valid_aspect value =
  (* Original regex ^\d+(?:\.\d+)?:\d+(?:\.\d+)?$ *)
  let number text =
    let digits s =
      s <> ""
      && String.for_all (fun c -> c >= '0' && c <= '9') s
    in
    match String.split_on_char '.' text with
    | [ whole ] -> digits whole
    | [ whole; frac ] -> digits whole && digits frac
    | _ -> false
  in
  match String.split_on_char ':' value with
  | [ width; height ] -> number width && number height
  | _ -> false

let valid_video_aspect value = value = "auto" || valid_aspect value

(* ---------- generate_image ---------- *)

module Image = struct
  let name = "generate_image"
  let id = "opencode.tool.image-generate"
  let max_input_bytes = 20 * 1024 * 1024
  let input_types = [ "image/png"; "image/jpeg"; "image/webp"; "image/gif" ]

  let extensions =
    [
      ("image/png", ".png");
      ("image/jpeg", ".jpg");
      ("image/webp", ".webp");
      ("image/gif", ".gif");
      ("image/svg+xml", ".svg");
      ("image/avif", ".avif");
      ("image/heic", ".heic");
      ("image/heif", ".heif");
      ("image/bmp", ".bmp");
      ("image/tiff", ".tiff");
    ]

  let format_list =
    let unique =
      List.fold_left
        (fun acc (_, ext) -> if List.mem ext acc then acc else acc @ [ ext ])
        [] extensions
    in
    match List.rev unique with
    | [] -> ""
    | [ only ] -> only
    | last :: rest_rev ->
        String.concat ", " (List.rev rest_rev) ^ " or " ^ last

  let description =
    String.concat "\n"
      [
        "Generates a new image, or edits existing ones.";
        "Only call this when the user asks you to create or edit an \
         image. If you think an image would help but the user didn't ask \
         for one, ask them first instead of generating it.";
        "Images you pass are used as the source to edit, or as \
         references for style and subject.";
        "Each call makes one image. For several images, call it once per \
         image.";
        "It runs in the background: the call starts a job and returns \
         right away, and you are notified automatically when the image \
         is saved, with its path. Never poll, sleep, or check for the \
         file while you wait.";
        "Don't repeat a request unless the user asks.";
      ]

  let field_descriptions =
    [
      ( "prompt",
        "What to create, or for edits, what to change. Be specific about \
         subject, style, composition and any text that should appear in \
         the image." );
      ( "images",
        "Images to edit, or to use as references for style and subject \
         when creating a new image, in order (up to 16). Local file \
         paths (relative to the session directory or absolute) or \
         http(s) URLs." );
      ("aspect", "Aspect ratio as \"width:height\", such as \"16:9\" or \"1:1\".");
      ("resolution", "Output size tier, such as \"1K\", \"2K\", or \"4K\".");
      ( "model",
        "NEVER set this unless the user explicitly asks for a particular \
         image model or variant. The value is written as \
         \"providerID/modelID\", or \"providerID/modelID#variant\" to \
         include a variant. Do not guess the ID: look it up with the \
         models tool using type: \"image\", filtering to your own \
         provider first." );
      ( "path",
        "Where to save the image, relative to the session directory or \
         absolute. The extension is replaced with the image's real \
         format, and existing files are overwritten. Further images \
         from the same request go next to it with -1, -2, … before the \
         extension. Defaults to a new file in the session's temp folder." );
    ]

  let notice ~id ~state body = background_notice ~kind:"image" ~id ~state body

  let started_output ~id ~ref ~stem ~note ~wait =
    String.concat "\n"
      [
        Printf.sprintf
          "Image job %s started in the background with %s. It will be \
           saved as %s with the extension of its real format (%s); the \
           notice gives the exact path.%s"
          id ref stem format_list note;
        "You will be notified automatically when it finishes or fails.";
        "DO NOT sleep, poll, check whether the file exists, or request \
         the same image again while it runs.";
        started_hint wait;
      ]

  let finished_output ~written ~total ~ref ~warnings ~failed =
    (* [failed] is (file, reason) when saving a later image stopped;
       [total] counts every output the model returned. *)
    let count = List.length written in
    String.concat "\n"
      ([
         (match failed with
          | Some (file, reason) ->
              Printf.sprintf "Saved %d of %d images: %s (%s); stopped at %s: %s."
                count total (String.concat ", " written) ref file reason
          | None ->
              if count = 1 then
                Printf.sprintf "Image request finished. Saved image: %s (%s)."
                  (List.hd written) ref
              else
                Printf.sprintf "Image request finished. Saved %d images: %s (%s)."
                  count (String.concat ", " written) ref);
       ]
      @ List.map (fun warning -> "Note: " ^ warning ^ ".") warnings
      @ [
          (if failed <> None then
             if count = 1 then
               "Use the read tool on the saved path to view the image."
             else "Use the read tool on the saved paths to view the images."
           else if count = 1 then
             "Use the read tool on this path to view the image."
           else "Use the read tool on these paths to view the images.");
        ])
end

(* ---------- generate_video ---------- *)

module Video = struct
  let name = "generate_video"
  let id = "opencode.tool.video-generate"
  let max_input_bytes = 100 * 1024 * 1024

  let url_types =
    [
      ("mp4", "video/mp4");
      ("mov", "video/quicktime");
      ("webm", "video/webm");
      ("mp3", "audio/mpeg");
      ("wav", "audio/wav");
      ("m4a", "audio/mp4");
      ("ogg", "audio/ogg");
      ("flac", "audio/flac");
    ]

  let url_type url =
    (* Original regex: first .ext followed by ?# or end. *)
    let n = String.length url in
    let rec scan i =
      if i >= n then None
      else if url.[i] <> '.' then scan (i + 1)
      else
        let rec take j =
          if j < n
             && ((url.[j] >= 'a' && url.[j] <= 'z')
                || (url.[j] >= 'A' && url.[j] <= 'Z')
                || (url.[j] >= '0' && url.[j] <= '9'))
          then take (j + 1)
          else j
        in
        let j = take (i + 1) in
        if j = i + 1 then scan (i + 1)
        else if j < n && url.[j] <> '?' && url.[j] <> '#' then scan (i + 1)
        else
          let extension =
            String.lowercase_ascii (String.sub url (i + 1) (j - i - 1))
          in
          match List.assoc_opt extension url_types with
          | Some _ as hit -> hit
          | None -> scan (i + 1)
    in
    scan 0

  let description =
    String.concat "\n"
      [
        "Generates a video from a prompt, optionally starting or ending \
         on given images and guided by reference images, videos or audio.";
        "Only call this when the user asks for a video: videos are slow \
         and expensive.";
        "It runs in the background, and you are notified with every \
         saved file when it finishes. Never poll, sleep, or check for \
         the file while you wait.";
      ]

  let field_descriptions =
    [
      ( "prompt",
        "What happens in the video. Describe the subject, action, camera \
         movement, style and, when sound is on, any dialogue or sound." );
      ( "start",
        "Image the video starts on exactly. A local file path (relative \
         to the session directory or absolute) or an http(s) URL." );
      ("end", "Image the video ends on exactly. A local file path or an http(s) URL.");
      ( "references",
        "Images, videos or audio that guide the subject, style, motion \
         or voice without being shown as-is. Local file paths or \
         http(s) URLs." );
      ("duration", "Length in seconds.");
      ( "aspect",
        "Aspect ratio as \"width:height\", such as \"16:9\" or \"9:16\", \
         or \"auto\" to follow the start image." );
      ("resolution", "Output resolution, such as \"480p\", \"720p\", \"1080p\" or \"4k\".");
      ("sound", "Whether the video has generated sound. Unset uses the model's default.");
      ( "model",
        "NEVER set this unless the user explicitly asks for a particular \
         video model or variant. The value is written as \
         \"providerID/modelID\", or \"providerID/modelID#variant\" to \
         include a variant. Do not guess the ID: look it up with the \
         models tool using type: \"video\", filtering to your own \
         provider first." );
      ( "path",
        "Where to save the video, relative to the session directory or \
         absolute, usually ending in .mp4. An existing file is \
         overwritten. Further videos from the same job go next to it \
         with -1, -2, … before the extension. Defaults to a new file \
         in the session's temp folder." );
    ]

  let notice ~id ~state body = background_notice ~kind:"video" ~id ~state body

  let started_output ~id ~ref ~model_given ~file ~wait =
    String.concat "\n"
      [
        Printf.sprintf
          "Video job %s started in the background%s. It will be saved to \
           %s; if the model returns more than one video, the others are \
           saved next to it with -1, -2, … added to the name."
          id
          (if model_given then "" else " with " ^ ref)
          file;
        "You will be notified automatically when it finishes or fails. \
         Videos usually take a few minutes.";
        "DO NOT sleep, poll, check whether the file exists, or request \
         the same video again while it runs.";
        started_hint wait;
      ]

  let finished_output files =
    if List.length files = 1 then
      "Video request finished. Saved video: " ^ List.hd files ^ "."
    else
      Printf.sprintf "Video request finished. Saved %d videos: %s."
        (List.length files) (String.concat ", " files)
end
