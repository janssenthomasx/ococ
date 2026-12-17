(* gap12 codemode cli wiring + image/video registry: media leaf
   resolution/wording, registry definitions (codemode pinned),
   model_tools and registry_entries availability gating, direct
   dispatch through the media host handler, and plugin execute
   hooks entering the codemode host. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let contains haystack needle =
  let rec go index =
    index + String.length needle <= String.length haystack
    && (String.sub haystack index (String.length needle) = needle
       || go (index + 1))
  in
  needle = "" || go 0

let model provider_id id ?(variants = []) ?(input = [ "text"; "image" ]) () :
    Tool_media.model =
  { provider_id; id; variants; input }

let () =
  (* ---- leaf: aspect / ref parsing ---- *)
  check "aspect ok" (Tool_media.valid_aspect "16:9");
  check "aspect bad" (not (Tool_media.valid_aspect "wide"));
  check "video auto" (Tool_media.valid_video_aspect "auto");
  check "image auto bad" (not (Tool_media.valid_aspect "auto"));
  check "parse ref"
    (Tool_media.parse_ref "openai/gpt-image-1#hd"
     = Some ("openai", "gpt-image-1", Some "hd"));
  check "parse ref slashes"
    (Tool_media.parse_ref "fal/fal-ai/flux/dev"
     = Some ("fal", "fal-ai/flux/dev", None));
  check "parse ref bad" (Tool_media.parse_ref "noprovider" = None);

  (* ---- leaf: setting ---- *)
  check "setting disabled"
    (Tool_media.setting_of_json (Some (Json.Bool false))
     = Tool_media.Disabled);
  (match
     Tool_media.setting_of_json
       (Some
          (Json.Object
             [
               ("model", Json.String "openai/gpt-image-1#hd");
               ("duration", Json.Number "8");
             ]))
   with
   | Tool_media.Enabled (Some configured) ->
       check "setting model" (configured.provider_id = "openai");
       check "setting variant" (configured.variant = Some "hd");
       check "setting duration" (configured.duration = Some 8)
   | _ -> failwith "setting object");

  (* ---- leaf: resolution ---- *)
  let available =
    [
      model "openai" "gpt-image-1" ~variants:[ "hd" ] ();
      model "google" "imagen-4" ~input:[ "text" ] ();
    ]
  in
  (match
     Tool_media.resolve ~kind:"image" ~available ~configured:None
       ~session_provider:(Some "google") ~images:false None
   with
   | Ok resolved ->
       check "session provider preferred"
         (resolved.model.provider_id = "google")
   | Error message -> failwith message);
  (match
     Tool_media.resolve ~kind:"image" ~available ~configured:None
       ~session_provider:(Some "google") ~images:true None
   with
   | Ok resolved ->
       check "image-capable only" (resolved.model.provider_id = "openai")
   | Error message -> failwith message);
  (match
     Tool_media.resolve ~kind:"image" ~available ~configured:None
       ~session_provider:None ~images:false (Some "openai/gpt-image-1#sd")
   with
   | Error message ->
       check "variant wording"
         (message
          = "Variant \"sd\" is not available for \"openai/gpt-image-1\". \
             Available: hd.")
   | Ok _ -> failwith "variant should fail");
  (match
     Tool_media.resolve ~kind:"video" ~available:[] ~configured:None
       ~session_provider:None ~images:false None
   with
   | Error message -> check "no video" (message = "No video model is available.")
   | Ok _ -> failwith "empty should fail");
  let configured : Tool_media.configured =
    {
      provider_id = "missing";
      model = "gone";
      variant = None;
      duration = Some 8;
    }
  in
  (match
     Tool_media.resolve ~kind:"image" ~available
       ~configured:(Some configured) ~session_provider:None ~images:false
       None
   with
   | Ok resolved ->
       check "fallback note"
         (contains resolved.note "missing/gone isn't available; used openai/gpt-image-1.")
   | Error message -> failwith message);
  check "configured duration only with its model"
    (Tool_media.configured_duration (Some configured)
       (model "openai" "gpt-image-1" ())
     = None);

  (* ---- leaf: wording ---- *)
  let started =
    Tool_media.Image.started_output ~id:"image_1" ~ref:"openai/gpt-image-1"
      ~stem:"/tmp/x/image_1" ~note:"" ~wait:true
  in
  check "image started" (contains started "Image job image_1 started");
  check "image wait hint" (contains started "call `wait`");
  let finished =
    Tool_media.Image.finished_output ~written:[ "/tmp/a.png" ] ~total:1
      ~ref:"openai/gpt-image-1" ~warnings:[] ~failed:None
  in
  check "image finished"
    (contains finished "Saved image: /tmp/a.png (openai/gpt-image-1).");
  let video_started =
    Tool_media.Video.started_output ~id:"video_1" ~ref:"fal/veo"
      ~model_given:true ~file:"/tmp/v.mp4" ~wait:false
  in
  check "video started hides explicit model"
    (not (contains video_started "with fal/veo"));
  check "notice shape"
    (Tool_media.Image.notice ~id:"image_1" ~state:"completed" "body"
     = "<background-result kind=\"image\" id=\"image_1\" \
        state=\"completed\">\nbody\n</background-result>");
  check "url type" (Tool_media.Video.url_type "https://x/y.MP4?z=1" = Some "video/mp4");

  (* ---- registry ---- *)
  (match Tool_loop.find "generate_image" with
   | Some definition ->
       check "image pinned" definition.pinned;
       check "image codemode" (definition.codemode = Tool_loop.Codemode);
       check "image id" (definition.id = "opencode.tool.image-generate");
       check "image action" (definition.permission_action = "generate_image")
   | None -> failwith "generate_image missing from registry");
  (match Tool_loop.find "generate_video" with
   | Some definition ->
       check "video pinned" definition.pinned;
       check "video codemode" (definition.codemode = Tool_loop.Codemode)
   | None -> failwith "generate_video missing from registry");

  (* ---- model_tools gating ---- *)
  let names tools =
    List.map (fun (tool : Provider_openai.tool) -> tool.name) tools
  in
  let plain = names (Runner_provider.model_tools ()) in
  check "plain hides media"
    (not (List.mem "generate_image" plain)
    && not (List.mem "generate_video" plain));
  let denied =
    names
      (Runner_provider.model_tools ~execute_denied:true ~image:true
         ~video:true ())
  in
  check "execute denied shows media direct"
    (List.mem "generate_image" denied && List.mem "generate_video" denied);
  let denied_unavailable =
    names (Runner_provider.model_tools ~execute_denied:true ())
  in
  check "unavailable media stays hidden"
    (not (List.mem "generate_image" denied_unavailable));

  (* ---- registry_entries gating + pinned ---- *)
  let paths entries =
    List.map (fun (entry : Codemode_exec.tool_entry) -> entry.path) entries
  in
  let entries = Codemode_exec.registry_entries () in
  check "catalog hides unavailable media"
    (not (List.mem "generate_image" (paths entries)));
  let entries =
    Codemode_exec.registry_entries ~image:true ~video:true
      ~input_schemas:Runner_provider.tool_schemas ()
  in
  check "catalog shows media"
    (List.mem "generate_image" (paths entries)
    && List.mem "generate_video" (paths entries));
  (match
     List.find_opt
       (fun (entry : Codemode_exec.tool_entry) ->
         entry.path = "generate_image")
       entries
   with
   | Some entry ->
       check "entry pinned" entry.pinned;
       check "entry signature has prompt" (contains entry.signature "prompt")
   | None -> failwith "generate_image entry missing");

  (* ---- direct dispatch through media handler ---- *)
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test"
      ~media_handler:(fun name _input ->
        Ok ("started " ^ name, None, Some [ ("jobID", Message.String "j1") ]))
      ()
  in
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c1" ~name:"generate_video"
         (Message.Object [ ("prompt", Message.String "a cat") ]))
  in
  (match settled.outcome with
   | Tool_loop.Completed { content; _ } ->
       check "media dispatch"
         (List.exists
            (function
              | Message.ToolText { text } -> text = "started generate_video"
              | _ -> false)
            content)
   | _ -> failwith "media dispatch should complete");
  let bare =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test" ()
  in
  let settled =
    Tool_loop.execute_call bare
      (Tool_loop.call ~id:"c2" ~name:"generate_image"
         (Message.Object [ ("prompt", Message.String "a cat") ]))
  in
  (match settled.outcome with
   | Tool_loop.Failed error ->
       check "no handler wording"
         (error.message = "No image model is available.")
   | _ -> failwith "bare media should fail");

  (* ---- plugin hooks enter the codemode host ---- *)
  let wiring : Plugin_wiring.t =
    {
      host = None;
      plugins = [];
      diagnostics = [];
      registry = Plugin_transform.create_registry ();
      retained = ref false;
    }
  in
  let hooks = Plugin_wiring.codemode_hooks wiring ~session_id:"ses_test" in
  (match hooks.tool_before with
   | Some before ->
       check "hook before ok"
         (before
            {
              Codemode_exec.name = "read";
              input = Message.Object [];
              key = "k1";
            }
          = Ok ())
   | None -> failwith "tool_before missing");
  check "extension hooks none" (hooks.extension_before = None);

  print_endline "test_codemode_wire ok"
