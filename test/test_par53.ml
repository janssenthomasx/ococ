open Ocaml_opencode_lib

module M = Provider_media

let check name cond = if not cond then failwith ("failed: " ^ name)

let j text = match Json.parse text with Ok v -> v | Error _ -> failwith text
let field name body = Json.find name body
let sfield name body =
  match field name body with Some (Json.String s) -> Some s | _ -> None

let body_of = function Ok body -> body | Error e -> failwith e.M.message

(* par53 subline A: image generation request shapes *)
let () =
  (* OpenRouter references variant: input_references on generations,
     aspect_ratio/resolution sizing, mask unsupported *)
  let req =
    M.image_request ~model:"openai/gpt-image-2" ~prompt:"edit"
      ~aspect:"16:9" ~resolution:"0.5K"
      ~images:[ "data:image/png;base64,AQID"; "https://example.com/a.png" ]
      ()
  in
  let body = body_of (M.openai_images_body ~provider:"openrouter" req) in
  check "openrouter input_references"
    (field "input_references" body
    = Some
        (j
           {|[{"type":"image_url","image_url":{"url":"data:image/png;base64,AQID"}},{"type":"image_url","image_url":{"url":"https://example.com/a.png"}}]|}));
  check "openrouter no images field" (field "images" body = None);
  check "openrouter aspect_ratio" (sfield "aspect_ratio" body = Some "16:9");
  check "openrouter resolution 512" (sfield "resolution" body = Some "512");
  check "openrouter no size" (field "size" body = None);
  check "openrouter input kind"
    (M.openai_image_input ~provider:"openrouter" ~base_url:None
    = M.References);
  (match
     M.openai_images_body ~provider:"openrouter"
       (M.image_request ~model:"m" ~prompt:"p" ~images:[ "https://x/a.png" ]
          ~mask:"data:image/png;base64,AQID" ())
   with
   | Error e ->
       check "openrouter mask operation" (e.operation = "media.mask");
       check "openrouter mask message"
         (e.message = "openrouter image edits take no mask")
   | Ok _ -> check "openrouter mask rejected" false);
  (* unlisted OpenRouter resolution tier is left out *)
  let body =
    body_of
      (M.openai_images_body ~provider:"openrouter"
         (M.image_request ~model:"m" ~prompt:"p" ~resolution:"3K" ()))
  in
  check "openrouter resolution omitted" (field "resolution" body = None);
  (* ChatGPT backend: json-edits, never multipart *)
  check "chatgpt input kind"
    (M.openai_image_input ~provider:"openai"
       ~base_url:(Some "https://chatgpt.com/backend-api/codex")
    = M.Json_edits);
  check "openai input kind"
    (M.openai_image_input ~provider:"openai"
       ~base_url:(Some "https://api.openai.com/v1")
    = M.Edits);
  let body =
    body_of
      (M.openai_images_body ~provider:"openai"
         ~base_url:"https://chatgpt.com/backend-api/codex"
         (M.image_request ~model:"gpt-image-2" ~prompt:"edit"
            ~images:[ "data:image/png;base64,AQID" ]
            ~mask:"data:image/png;base64,BAUG" ()))
  in
  check "chatgpt json images"
    (field "images" body
    = Some (j {|[{"image_url":"data:image/png;base64,AQID"}]|}));
  check "chatgpt json mask"
    (field "mask" body
    = Some (j {|{"image_url":"data:image/png;base64,BAUG"}|}));
  (* deepinfra: one input image only *)
  (match
     M.openai_images_body ~provider:"deepinfra"
       (M.image_request ~model:"m" ~prompt:"p"
          ~images:[ "data:image/png;base64,AQID"; "data:image/png;base64,BAUG" ]
          ())
   with
   | Error e ->
       check "deepinfra images operation" (e.operation = "media.images");
       check "deepinfra images message"
         (e.message = "deepinfra image edits take one input image")
   | Ok _ -> check "deepinfra images rejected" false);
  (* vercel Grok sizing rides providerOptions.xai *)
  let body =
    body_of
      (M.openai_images_body ~provider:"vercel-ai-gateway"
         (M.image_request ~model:"xai/grok-imagine" ~prompt:"p"
            ~aspect:"16:9" ~resolution:"2K" ()))
  in
  check "vercel xai providerOptions"
    (field "providerOptions" body
    = Some (j {|{"xai":{"aspect_ratio":"16:9","resolution":"2k"}}|}));
  check "vercel xai no size" (field "size" body = None);
  (* response_format default + null drop (openai-compatible) *)
  let body =
    body_of
      (M.openai_images_body ~provider:"openai-compatible"
         ~default_response_format:"b64_json"
         (M.image_request ~model:"flux" ~prompt:"p" ()))
  in
  check "compat response_format default"
    (sfield "response_format" body = Some "b64_json");
  let body =
    body_of
      (M.openai_images_body ~provider:"openai-compatible"
         ~default_response_format:"b64_json"
         (M.image_request ~model:"flux" ~prompt:"p"
            ~native:(j {|{"response_format":null}|}) ()))
  in
  check "compat response_format null dropped"
    (field "response_format" body = None);
  (* raw snake_case wins over typed alias *)
  let body =
    body_of
      (M.openai_images_body
         (M.image_request ~model:"gpt-image-2" ~prompt:"p"
            ~native:(j {|{"outputFormat":"png","output_format":"webp"}|}) ()))
  in
  check "output_format raw wins" (sfield "output_format" body = Some "webp");
  (* xAI responseFormat alias + raw wins + default *)
  let body =
    M.xai_images_body
      (M.image_request ~model:"grok" ~prompt:"p"
         ~native:(j {|{"responseFormat":"url"}|}) ())
  in
  check "xai responseFormat alias"
    (sfield "response_format" body = Some "url"
    && field "responseFormat" body = None);
  (* Z.ai images unsupported, n wording *)
  (match
     M.zai_images_body
       (M.image_request ~model:"glm-image" ~prompt:"p"
          ~images:[ "https://x/a.png" ] ())
   with
   | Error e ->
       check "zai images message"
         (e.message = "zai/zai-images does not support images")
   | Ok _ -> check "zai images rejected" false);
  (match M.zai_images_body (M.image_request ~model:"glm-image" ~prompt:"p" ~n:2 ()) with
   | Error e ->
       check "zai n message"
         (e.message
         = "Z.ai Images returns one image per request; call it once per \
            image instead of n=2")
   | Ok _ -> check "zai n rejected" false);
  (* Google: native inside generationConfig, thinkingConfig,
     imageSize 512, inlineData mimeType/data, url rejected *)
  let body =
    body_of
      (M.google_images_body
         (M.image_request ~model:"gemini-3-pro-image" ~prompt:"p"
            ~aspect:"16:9" ~resolution:"0.5K"
            ~images:[ "data:image/jpeg;base64,AQID" ]
            ~native:(j {|{"thinkingLevel":"HIGH","seed":7}|}) ()))
  in
  check "google generationConfig"
    (field "generationConfig" body
    = Some
        (j
           {|{"responseModalities":["IMAGE"],"imageConfig":{"aspectRatio":"16:9","imageSize":"512"},"thinkingConfig":{"thinkingLevel":"HIGH"},"seed":7}|}));
  check "google no top native" (field "seed" body = None);
  check "google inlineData part"
    (match field "contents" body with
     | Some (Json.Array [ content ]) -> (
         match field "parts" content with
         | Some (Json.Array [ _; part ]) ->
             field "inlineData" part
             = Some (j {|{"mimeType":"image/jpeg","data":"AQID"}|})
         | _ -> false)
     | _ -> false);
  (match
     M.google_images_body
       (M.image_request ~model:"m" ~prompt:"p"
          ~images:[ "https://example.com/a.png" ] ())
   with
   | Error e ->
       check "google url image message"
         (e.message
         = "Google Images requires inline media (bytes or base64); url \
            sources must be materialized first")
   | Ok _ -> check "google url image rejected" false);
  let body =
    body_of (M.google_images_body (M.image_request ~model:"m" ~prompt:"p" ()))
  in
  check "google imageConfig omitted"
    (field "generationConfig" body
    = Some (j {|{"responseModalities":["IMAGE"]}|}));
  (* Alibaba aliases + empty parameters omitted *)
  let body =
    body_of
      (M.alibaba_images_body
         (M.image_request ~model:"qwen-image" ~prompt:"p"
            ~native:(j {|{"promptExtend":true,"enableSequential":false}|}) ()))
  in
  check "alibaba aliases"
    (field "parameters" body
    = Some (j {|{"prompt_extend":true,"enable_sequential":false}|}));
  let body =
    body_of (M.alibaba_images_body (M.image_request ~model:"m" ~prompt:"p" ()))
  in
  check "alibaba parameters omitted" (field "parameters" body = None);
  (* Cloudflare flux-2 prefix, exact sizing error, inline required *)
  check "cloudflare flux2 prefix"
    (M.cloudflare_flux2 "@cf/black-forest-labs/flux-2-dev"
    && not (M.cloudflare_flux2 "@cf/black-forest-labs/flux-1-schnell")
    && not (M.cloudflare_flux2 "flux-2-dev"));
  (match
     M.cloudflare_images_body
       (M.image_request ~model:"@cf/leonardo/lucid-origin" ~prompt:"p"
          ~images:[ "https://example.com/a.png" ] ())
   with
   | Error e ->
       check "cloudflare inline message"
         (e.message
         = "cloudflare-workers-ai-images requires inline media (bytes or \
            base64); url sources must be materialized first")
   | Ok _ -> check "cloudflare url rejected" false);
  (* decode: data URL url field, neither-data error, mime sniff,
     xAI moderation list, meta webp default *)
  let openai_route = Option.get (M.find_route "openai-images") in
  (match
     M.decode_images openai_route
       (j {|{"data":[{"url":"data:image/webp;base64,AQID"}]}|})
   with
   | Ok r ->
       check "decode data url"
         (r.images = [ ("b64", "AQID", Some "image/webp") ])
   | Error _ -> check "decode data url ok" false);
  (match M.decode_images openai_route (j {|{"data":[{}]}|}) with
   | Error e ->
       check "decode neither message"
         (e.message
         = "OpenAI Images result 0 has neither image data nor a URL")
   | Ok _ -> check "decode neither rejected" false);
  let xai_route = Option.get (M.find_route "xai-images") in
  (match
     M.decode_images xai_route
       (j
          {|{"data":[{"b64_json":"iVBORw0KGgo="},{"b64_json":"AQID","respect_moderation":false},{"b64_json":"AQID","respect_moderation":false}]}|})
   with
   | Ok r ->
       check "xai warning list"
         (r.warnings
         = [ "Images 2 and 3 of 3 were withheld by xAI moderation" ]);
       check "xai sniff png"
         (r.images = [ ("b64", "iVBORw0KGgo=", Some "image/png") ])
   | Error _ -> check "xai decode ok" false);
  let meta_route = Option.get (M.find_route "meta-images") in
  (match M.decode_images meta_route (j {|{"data":[{"b64_json":"AQID"}]}|}) with
   | Ok r ->
       check "meta webp default"
         (r.images = [ ("b64", "AQID", Some "image/webp") ])
   | Error _ -> check "meta decode ok" false);
  (* MiniMax base_resp error + failed_count *)
  let minimax_route = Option.get (M.find_route "minimax-images") in
  (match
     M.decode_images minimax_route
       (j {|{"base_resp":{"status_code":1026,"status_msg":"sensitive"}}|})
   with
   | Error e ->
       check "minimax content policy"
         (e.operation = "media.content_policy"
         && e.message = "MiniMax Images failed (1026): sensitive")
   | Ok _ -> check "minimax base_resp rejected" false);
  (match
     M.decode_images minimax_route
       (j {|{"data":{},"metadata":{"failed_count":"2"}}|})
   with
   | Error e ->
       check "minimax failed count"
         (e.message = "MiniMax Images blocked 2 image(s) for content safety")
   | Ok _ -> check "minimax failed rejected" false);
  (* Google decode: thought excluded, blocked, no-final-images *)
  let google_route = Option.get (M.find_route "google-images") in
  (match
     M.decode_images google_route
       (j
          {|{"candidates":[{"content":{"parts":[{"inlineData":{"mimeType":"image/png","data":"AQID"},"thought":true},{"text":"no"}]},"finishReason":"STOP"}]}|})
   with
   | Error e ->
       check "google no final"
         (e.message
         = "Google Images returned no final images (finish reasons: STOP): no")
   | Ok _ -> check "google thought rejected" false);
  (match
     M.decode_images google_route
       (j {|{"promptFeedback":{"blockReason":"SAFETY","blockReasonMessage":"bad"}}|})
   with
   | Error e ->
       check "google blocked"
         (e.operation = "media.content_policy"
         && e.message = "Google Images blocked the request (SAFETY): bad")
   | Ok _ -> check "google blocked rejected" false);
  print_endline "test_par53 ok"

(* par53 subline C: media viewer / pip vs component/media/
   {model,viewer,pip,seek-bar}.tsx, context/media.tsx,
   prompt/index.tsx draftMedia, routes/session/gallery.ts *)
let () =
  let module S = Tui_screens in
  (* model.ts MEDIA_EXTENSIONS / mediaKind / isPlayableVideo *)
  check "media mime bmp absent" (S.media_mime_of_name "a.bmp" = None);
  check "media mime mov" (S.media_mime_of_name "A.MOV" = Some "video/quicktime");
  check "media kind mime wins"
    (S.media_kind_of ~mime:"image/png" ~name:"a.mp4" () = S.Media_image);
  check "media kind generic sniffs"
    (S.media_kind_of ~mime:"application/octet-stream" ~name:"a.mp4" ()
    = S.Media_video);
  check "media kind concrete other"
    (S.media_kind_of ~mime:"application/pdf" ~name:"a.png" () = S.Media_other);
  let video mime name =
    S.media_make ~id:"v" ~kind:S.Media_video ~mime ?name "file:///tmp/v"
  in
  check "playable mp4" (S.media_is_playable (video "video/mp4" None));
  check "playable by name"
    (S.media_is_playable (video "video/x-matroska" (Some "v.mov")));
  check "not playable webm"
    (not (S.media_is_playable (video "video/webm" (Some "v.webm"))));
  check "unsupported other"
    (S.media_unsupported
       (S.media_make ~id:"o" ~kind:S.Media_other ~mime:"application/pdf" "x")
    = Some [ "No preview for this file"; "application/pdf" ]);
  check "unsupported video hint"
    (match S.media_unsupported (video "video/webm" None) with
     | Some [ "Can't play video/webm"; hint ] -> hint = S.media_playable_hint
     | _ -> false);
  (* mediaName / mediaPath *)
  check "media name basename"
    (S.media_name
       (S.media_make ~id:"i" ~kind:S.Media_image ~mime:"image/png"
          ~name:"/tmp/dir/shot.png" "data:image/png;base64,AA")
    = "shot.png");
  check "media name kind fallback"
    (S.media_name (video "video/mp4" None) = "Video");
  check "media path file url decode"
    (S.media_path
       (S.media_make ~id:"i" ~kind:S.Media_image ~mime:"image/png"
          "file:///tmp/a%20b.png")
    = Some "/tmp/a b.png");
  check "media path windows drive"
    (S.media_path
       (S.media_make ~id:"i" ~kind:S.Media_image ~mime:"image/png"
          "file:///c:/Users/a.png")
    = Some "c:\\Users\\a.png");
  check "media path data none"
    (S.media_path
       (S.media_make ~id:"i" ~kind:S.Media_image ~mime:"image/png"
          "data:image/png;base64,AA")
    = None);
  (* viewerMedia: dedup by file, index last / item's file *)
  let a =
    S.media_make ~id:"a" ~kind:S.Media_image ~mime:"image/png"
      "file:///tmp/a.png"
  in
  let a2 =
    S.media_make ~id:"a2" ~kind:S.Media_image ~mime:"image/png"
      ~source:"file:///tmp/a.png" "data:image/png;base64,AA"
  in
  let b = video "video/mp4" (Some "b.mp4") in
  let items, index = S.media_viewer_items [ a; b; a2 ] in
  check "viewer dedup" (List.length items = 2 && index = 1);
  let _items, index = S.media_viewer_items ~item:a2 [ a; b; a2 ] in
  check "viewer item index" (index = 0);
  (* formatDuration / timecode *)
  check "duration m:ss" (S.media_format_duration 65. = "1:05");
  check "duration h:mm:ss" (S.media_format_duration 3661. = "1:01:01");
  check "timecode floors" (S.media_format_timecode 65.9 = "1:05");
  (* viewer geometry *)
  check "roomy 22" (S.media_roomy ~height:22 && not (S.media_roomy ~height:21));
  check "filmstrip gate"
    (S.media_filmstrip ~height:24 ~count:2
    && not (S.media_filmstrip ~height:23 ~count:2)
    && not (S.media_filmstrip ~height:40 ~count:1));
  let card, first, shown = S.media_strip ~width:120 ~count:3 ~index:2 in
  check "strip wide" (card = 18 && first = 0 && shown = 3);
  let card, first, shown = S.media_strip ~width:40 ~count:10 ~index:9 in
  check "strip window" (card = 12 && shown = 2 && first = 8);
  (* pip geometry: width clamp, right above prompt, clamped *)
  check "pip width third" (S.media_pip_width ~width:120 = 40);
  check "pip width cap" (S.media_pip_width ~width:300 = 48);
  check "pip width floor" (S.media_pip_width ~width:60 = 24);
  check "pip video height 16/9"
    (S.media_pip_video_height ~width:40 ~height:36 () = 11);
  check "pip place default"
    (S.media_pip_place ~width:120 ~height:36 ~pip_width:40 ~video_height:11 ()
    = (78, 15));
  check "pip place clamp"
    (S.media_pip_place ~width:80 ~height:24 ~pip_width:27 ~video_height:8
       ~moved:(1000, 1000) ()
    = (53, 14));
  (* seek bar head / total visibility *)
  check "seek head mid"
    (S.media_seek_head ~width:11 ~position:5. ~duration:10. = 5);
  check "seek head no duration"
    (S.media_seek_head ~width:11 ~position:5. ~duration:0. = 0);
  check "show total"
    (S.media_show_total ~bar_width:20 ~total:"1:05" ~gap:2 ~shown:false
    && not (S.media_show_total ~bar_width:12 ~total:"1:05" ~gap:2 ~shown:false));

  (* dispatch flows *)
  let make ?(rich = false) () =
    let session = Session.create_new ~title:"Alpha" () in
    let tui =
      Tui.create ~agent:"build" ~model:"m0" ~provider:"p0"
        ~directory:"/tmp/proj" ~color_enabled:false session
    in
    let state = Tui_app.create ~width:120 ~height:36 tui in
    let state =
      {
        state with
        screens =
          {
            state.screens with
            experiments_flag_enabled = (fun name -> rich && name = "rich_media");
          };
      }
    in
    (session, state)
  in
  let chip uri name label =
    {
      Tui_input.uri;
      name;
      path = None;
      label;
      start = 0;
      stop = String.length label;
    }
  in
  (* legacy prompt.images.view: draft data:image only, dialog *)
  let _session, state = make () in
  let state =
    {
      state with
      input =
        {
          state.input with
          files =
            [
              chip "data:image/png;base64,AAAA" (Some "shot.png") "[Image 1]";
              chip "data:video/mp4;base64,AAAA" (Some "clip.mp4") "[Video 1]";
              chip "file:///tmp/other.png" (Some "other.png") "[Image 2]";
            ];
        };
    }
  in
  let state, _ = Tui_app.dispatch_command state "prompt.images.view" in
  check "legacy prompt images draft only"
    (state.panel <> None && not state.media_viewer
    && List.length state.screens.images = 1);
  (* Enter does not close the legacy preview either (dialog shell
     esc/ctrl+c only); left/right wrap *)
  let state, _ =
    Tui_app.step_term_event state (`Key (`Enter, []))
  in
  check "legacy enter keeps preview" (state.panel <> None);
  let state, _ = Tui_app.step_term_event state (`Key (`Escape, [])) in
  check "legacy esc closes" (state.panel = None);
  (* session.media.view without rich_media: gallery empty, no-op
     even with draft chips (prompt layer owns the draft) *)
  let state, _ = Tui_app.dispatch_command state "session.media.view" in
  check "session media rich gated" (state.panel = None);
  (* rich prompt viewer: draft image+video, index 0 *)
  let _session, state = make ~rich:true () in
  let state =
    {
      state with
      input =
        {
          state.input with
          files =
            [
              chip "data:image/png;base64,AAAA" (Some "shot.png") "[Image 1]";
              chip "data:video/mp4;base64,AAAA" (Some "clip.mp4") "[Video 1]";
              chip "data:application/pdf;base64,AAAA" (Some "doc.pdf") "[File 1]";
            ];
        };
    }
  in
  let state, _ = Tui_app.dispatch_command state "prompt.images.view" in
  check "rich draft viewer"
    (state.media_viewer && List.length state.media_items = 2
    && state.image_index = 0);
  (* navigation: ] next, [ prev, pageup wraps, enter/q semantics *)
  let state, _ = Tui_app.step_term_event state (`Key (`ASCII ']', [])) in
  check "viewer ] next" (state.image_index = 1);
  let state, _ = Tui_app.step_term_event state (`Key (`Enter, [])) in
  check "viewer enter keeps" (state.panel <> None && state.image_index = 1);
  (* space toggles video playback; m/l flash OSD *)
  let playing = state.media_playing in
  let state, _ = Tui_app.step_term_event state (`Key (`ASCII ' ', [])) in
  check "viewer space toggles" (state.media_playing = not playing);
  let state, _ = Tui_app.step_term_event state (`Key (`ASCII 'm', [])) in
  check "viewer mute osd"
    (state.media_muted
    && Option.map fst state.media_osd = Some "Muted");
  let state, _ = Tui_app.step_term_event state (`Key (`ASCII 'l', [])) in
  check "viewer loop osd"
    (state.media_loop && Option.map fst state.media_osd = Some "Loop on");
  (* shift+right seeks +5s on video *)
  let state, _ =
    Tui_app.step_term_event state (`Key (`Arrow `Right, [ `Shift ]))
  in
  check "viewer shift-right seek"
    (state.media_position = 5.
    && Option.map fst state.media_osd = Some "+5s");
  (* up/down volume *)
  let state, _ = Tui_app.step_term_event state (`Key (`Arrow `Up, [])) in
  check "viewer volume capped osd"
    (Option.map fst state.media_osd = Some "Volume 100%");
  let state, _ = Tui_app.step_term_event state (`Key (`Arrow `Down, [])) in
  check "viewer volume down"
    (state.media_volume = 0.9
    && Option.map fst state.media_osd = Some "Volume 90%");
  (* ? keys panel: esc closes keys first, then viewer *)
  let state, _ = Tui_app.step_term_event state (`Key (`ASCII '?', [])) in
  check "viewer keys open" state.media_keys;
  let state, _ = Tui_app.step_term_event state (`Key (`Escape, [])) in
  check "viewer esc closes keys only"
    (state.panel <> None && not state.media_keys);
  (* i details toggles; q closes details before viewer *)
  let state, _ = Tui_app.step_term_event state (`Key (`ASCII 'i', [])) in
  check "viewer info open" state.media_info;
  let state, _ = Tui_app.step_term_event state (`Key (`ASCII 'q', [])) in
  check "viewer q closes info only"
    (state.panel <> None && not state.media_info);
  (* p moves playable video to pip; pip commands then work *)
  let state, _ = Tui_app.step_term_event state (`Key (`ASCII 'p', [])) in
  check "viewer p to pip"
    (state.panel = None && state.pip_item <> None && not state.media_viewer);
  let pip_playing = state.pip_playing in
  let state, _ = Tui_app.dispatch_command state "media.pip.toggle" in
  check "pip toggle" (state.pip_playing = not pip_playing);
  let state, _ = Tui_app.dispatch_command state "media.pip.expand" in
  check "pip expand viewer single"
    (state.media_viewer && List.length state.media_items = 1
    && state.pip_item = None);
  let state, _ = Tui_app.step_term_event state (`Key (`ASCII 'p', [])) in
  let state, _ = Tui_app.dispatch_command state "media.pip.close" in
  check "pip close" (state.pip_item = None);
  (* pip commands with no pip are no-ops, expand does not open
     a gallery *)
  let state, action = Tui_app.dispatch_command state "media.pip.expand" in
  check "pip expand no pip noop"
    (action = Tui_app.Continue && state.panel = None);
  (* rich session gallery: user file + tool file, dedup, last
     index; draft not included *)
  let session, state = make ~rich:true () in
  ignore (Session.add_message session
    (Message.user
       ~files:
         [
           Message.Object
             [
               ("mime", Message.String "image/png");
               ("uri", Message.String "data:image/png;base64,AAAA");
               ("name", Message.String "shot.png");
               ( "mention",
                 Message.Object [ ("text", Message.String "[Image 1]") ] );
               ( "source",
                 Message.Object [ ("type", Message.String "inline") ] );
             ];
           Message.Object
             [
               ("mime", Message.String "application/pdf");
               ("uri", Message.String "data:application/pdf;base64,AAAA");
               ("name", Message.String "doc.pdf");
             ];
         ]
       "look"));
  ignore (Session.add_message session
    (Message.assistant ~agent:"build"
       ~model:{ Message.id = "m0"; providerID = "p0"; variant = None }
       ~time_completed:1L
       [
         Message.Tool
           {
             id = "tool1";
             name = "bash";
             executed = None;
             native = None;
             state =
               Message.Completed
                 {
                   input = [];
                   content =
                     [
                       Message.ToolFile
                         {
                           uri = "data:video/mp4;base64,AAAA";
                           mime = "video/mp4";
                           name = Some "clip.mp4";
                         };
                       Message.ToolFile
                         {
                           uri = "data:image/png;base64,";
                           mime = "image/png";
                           name = Some "dropped.png";
                         };
                     ];
                   metadata = None;
                 };
             time_created = 0L;
             time_ran = None;
             time_completed = Some 1L;
           };
       ]));
  let state =
    {
      state with
      input =
        {
          state.input with
          files =
            [ chip "data:image/png;base64,BBBB" (Some "draft.png") "[Image 1]" ];
        };
    }
  in
  let state, _ = Tui_app.dispatch_command state "session.media.view" in
  check "session gallery items"
    (state.media_viewer && List.length state.media_items = 2
    && state.image_index = 1);
  check "session gallery last is video"
    (match List.nth_opt state.media_items 1 with
     | Some item -> item.kind = S.Media_video
     | None -> false);
  print_endline "test_par53 media ok"

(* par53 subline B: speech/video generation request shapes *)
module B = Ai_media_jobs
module S = Ai_speech

let bcheck name cond = if not cond then failwith ("failed B: " ^ name)
let bj text = match Json.parse text with Ok v -> v | Error _ -> failwith text
let bfield name body = Json.find name body
let bbody = function Ok body -> body | Error e -> failwith e.M.message
let bbody_b = function Ok body -> body | Error e -> failwith e.B.message

let () =
  (* Cartesia: container mapping, bit_rate, generation_config,
     add_timestamps, native extraction, voice required *)
  let req =
    M.speech_request ~model:"sonic-3" ~text:"hi" ~voice:"v1" ~speed:1.2
      ~native:(bj {|{"sampleRate":24000,"bitRate":64000,"extra":1}|}) ()
  in
  let body = bbody (M.cartesia_speech_body req) in
  bcheck "cartesia mp3 output_format"
    (bfield "output_format" body
    = Some (bj {|{"container":"mp3","sample_rate":24000,"bit_rate":64000}|}));
  bcheck "cartesia generation_config"
    (bfield "generation_config" body = Some (bj {|{"speed":1.2}|}));
  bcheck "cartesia native extracted"
    (bfield "sampleRate" body = None && bfield "extra" body <> None);
  let stream_req =
    M.speech_request ~model:"sonic-3" ~text:"hi" ~voice:"v1" ~stream:true
      ~timestamps:true ()
  in
  let body = bbody (M.cartesia_speech_body stream_req) in
  bcheck "cartesia stream raw pcm"
    (bfield "output_format" body
    = Some
        (bj {|{"container":"raw","encoding":"pcm_s16le","sample_rate":44100}|})
    && bfield "add_timestamps" body = Some (Json.Bool true)
    && M.cartesia_speech_path stream_req = "/tts/sse"
    && M.cartesia_api_version = "2026-08-14");
  bcheck "cartesia voice required"
    (match
       M.cartesia_speech_body (M.speech_request ~model:"m" ~text:"hi" ())
     with
     | Error e -> e.M.message = "Cartesia requires a voice id; pass it as `voice`"
     | Ok _ -> false);
  (* Deepgram: format mapping into query, native not in body *)
  let req =
    M.speech_request ~model:"aura-2" ~text:"hi" ~format:"pcm" ~speed:1.1
      ~native:(bj {|{"sampleRate":16000,"tag":"t"}|}) ()
  in
  bcheck "deepgram body text only"
    (bbody (M.deepgram_speech_body req) = bj {|{"text":"hi"}|});
  (match M.deepgram_speech_query req with
   | Ok query ->
       bcheck "deepgram query"
         (query
         = [
             ("tag", [ "t" ]);
             ("model", [ "aura-2" ]);
             ("encoding", [ "linear16" ]);
             ("container", [ "none" ]);
             ("sample_rate", [ "16000" ]);
             ("speed", [ "1.1" ]);
           ])
   | Error e -> failwith e.M.message);
  (* ElevenLabs: output_format query, path suffixes, voice required *)
  let req =
    M.speech_request ~model:"eleven_flash_v2_5" ~text:"hi" ~voice:"v/1"
      ~format:"opus" ~stream:true ~timestamps:true ()
  in
  bcheck "elevenlabs path"
    (M.elevenlabs_speech_path req
    = "/v1/text-to-speech/v%2F1/stream/with-timestamps");
  bcheck "elevenlabs query"
    (M.elevenlabs_speech_query req
    = Ok [ ("output_format", [ "opus_48000_64" ]) ]);
  bcheck "elevenlabs unknown format"
    (match
       M.elevenlabs_speech_body
         (M.speech_request ~model:"m" ~text:"hi" ~voice:"v" ~format:"aac" ())
     with
     | Error e -> e.M.operation = "media.format"
     | Ok _ -> false);
  (* xAI: no model, defaults, output_format always *)
  let body =
    bbody (M.xai_speech_body (M.speech_request ~model:"m" ~text:"hi" ()))
  in
  bcheck "xai defaults"
    (bfield "model" body = None
    && bfield "voice_id" body = Some (Json.String "eve")
    && bfield "language" body = Some (Json.String "auto")
    && bfield "output_format" body
       = Some (bj {|{"codec":"mp3","sample_rate":24000}|}));
  (* Google: role user, native into generationConfig, wav rejected *)
  let body =
    bbody
      (M.google_speech_body
         (M.speech_request ~model:"gemini-tts" ~text:"hi" ~voice:"Kore"
            ~native:(bj {|{"temperature":0.5}|}) ()))
  in
  bcheck "google contents role"
    (bfield "contents" body
    = Some
        (bj
           {|[{"role":"user","parts":[{"text":"hi"}]}]|}));
  bcheck "google native in generationConfig"
    (match bfield "generationConfig" body with
     | Some config -> bfield "temperature" config <> None
     | None -> false);
  bcheck "google wav unsupported"
    (S.check_unsupported_full ~route:"google-speech" ~model:"gemini-tts"
       ~format:(Some "wav") ~timestamps:false ~instructions:None ~voice:None
       ~stream:true ()
    <> None);
  bcheck "google speed unsupported"
    (match
       S.check_unsupported_full ~speed:(Some 1.2) ~route:"google-speech"
         ~model:"gemini-tts" ~format:None ~timestamps:false
         ~instructions:None ~voice:None ~stream:true ()
     with
     | Some u -> u.S.operation = "media.speed"
     | None -> false);
  bcheck "deepgram language unsupported"
    (match
       S.check_unsupported_full ~language:(Some "en") ~route:"deepgram-speech"
         ~model:"aura-2" ~format:None ~timestamps:false ~instructions:None
         ~voice:None ~stream:true ()
     with
     | Some u -> u.S.operation = "media.language"
     | None -> false);
  bcheck "openai sse regex"
    (not (M.openai_speech_supports_sse "tts-1-hd-2024")
    && not (M.openai_speech_supports_sse "tts-1-hdx")
    && M.openai_speech_supports_sse "tts-1hd"
    && M.openai_speech_supports_sse "gpt-4o-mini-tts");
  (* deep merge: nested native records merge, not replace *)
  let body =
    bbody
      (M.elevenlabs_speech_body
         (M.speech_request ~model:"m" ~text:"hi" ~voice:"v" ~speed:0.9
            ~native:(bj {|{"voice_settings":{"stability":0.5}}|}) ()))
  in
  bcheck "deep merge voice_settings"
    (bfield "voice_settings" body
    = Some (bj {|{"speed":0.9,"stability":0.5}|}));
  (* xAI video: mode keeps fields, reference audios url-only *)
  let body =
    bbody_b
      (B.video_body
         (B.video_options ~provider:"xai" ~model:"grok-video" ~prompt:"p"
            ~duration:5. ~aspect:"16:9"
            ~references:
              [ B.frame_ref ~media_type:"audio/mpeg" "voice-1" ]
            ~native:(bj {|{"mode":"edit","video":{"url":"https://x/v.mp4"}}|})
            ()))
  in
  bcheck "xai edit body"
    (bfield "duration" body <> None
    && bfield "video" body = Some (bj {|{"url":"https://x/v.mp4"}|})
    && bfield "mode" body = None
    && bfield "reference_audios" body
       = Some (bj {|[{"url":"voice-1"}]|}));
  bcheck "xai cancel delete"
    (B.video_cancel_spec ~provider:"xai" ~id:"req 1"
    = Ok ("DELETE", "/videos/req%201"));
  bcheck "openrouter cancel unsupported"
    (match B.video_cancel_spec ~provider:"openrouter" ~id:"1" with
     | Error e ->
         e.B.message
         = "openrouter/openrouter-video has no way to cancel a video \
            generation"
     | Ok _ -> false);
  (* OpenRouter resolution: only Nk uppercases *)
  let body =
    bbody_b
      (B.video_body
         (B.video_options ~provider:"openrouter" ~model:"m" ~prompt:"p"
            ~resolution:"720p" ()))
  in
  bcheck "openrouter 720p stays"
    (bfield "resolution" body = Some (Json.String "720p"));
  let body =
    bbody_b
      (B.video_body
         (B.video_options ~provider:"openrouter" ~model:"m" ~prompt:"p"
            ~resolution:"2k" ()))
  in
  bcheck "openrouter 2K" (bfield "resolution" body = Some (Json.String "2K"));
  (* MiniMax: empty prompt still sends text item *)
  let body =
    bbody_b
      (B.video_body
         (B.video_options ~provider:"minimax" ~model:"m" ~prompt:"" ()))
  in
  bcheck "minimax empty text item"
    (bfield "content" body = Some (bj {|[{"type":"text","text":""}]|}));
  (* Google video: image URL must be inline, video URL rides uri *)
  bcheck "google image url inline required"
    (match
       B.video_body
         (B.video_options ~provider:"google" ~model:"m" ~prompt:"p"
            ~start_frame:
              (B.frame_url ~media_type:"image/png" "https://x/a.png")
            ())
     with
     | Error e -> e.B.tag = "InvalidRequest"
     | Ok _ -> false);
  let body =
    bbody_b
      (B.video_body
         (B.video_options ~provider:"google" ~model:"m" ~prompt:"p"
            ~references:
              [ B.frame_url ~media_type:"video/mp4" "https://x/v.mp4" ]
            ~native:
              (bj {|{"generation_config":{"temperature":0.5}}|})
            ()))
  in
  bcheck "google video uri + generation_config merge"
    (bfield "input" body
    = Some
        (bj
           {|[{"type":"video","uri":"https://x/v.mp4","mime_type":"video/mp4"},{"type":"text","text":"p"}]|})
    && bfield "generation_config" body
       = Some
           (bj
              {|{"video_config":{"task":"reference_to_video"},"temperature":0.5}|}));
  (* status tables *)
  bcheck "status tables"
    (B.video_status_of ~provider:"google" "requires_continuation"
     = Some "running"
    && B.video_status_of ~provider:"openrouter" "queued" = None
    && B.video_status_of ~provider:"byteplus" "canceled" = None
    && B.video_status_of ~provider:"xai" "succeeded" = None);
  (* xAI result: duration/usage/native from video + ticks *)
  (match
     B.video_result_of ~provider:"xai" ~id:"req_1"
       (bj
          {|{"status":"done","model":"grok-video","video":{"url":"https://x/v.mp4","duration":6,"respect_moderation":true},"usage":{"cost_in_usd_ticks":5000000000}}|})
   with
   | Ok result ->
       bcheck "xai result"
         (result.B.duration_seconds = Some 6.
         && result.B.usage <> None && result.B.native <> None)
   | Error e -> failwith e.B.message);
  bcheck "xai moderated withheld"
    (match
       B.video_result_of ~provider:"xai" ~id:"req_1"
         (bj
            {|{"status":"done","video":{"url":"","respect_moderation":false}}|})
     with
     | Error e -> e.B.tag = "ContentFilter"
     | Ok _ -> false);
  (* Seedance duration: frames/fps wins *)
  (match
     B.video_result_of ~provider:"byteplus" ~id:"t1"
       (bj
          {|{"status":"succeeded","content":{"video_url":"https://x/v.mp4"},"duration":9,"frames":120,"framespersecond":24,"updated_at":1000}|})
   with
   | Ok result -> bcheck "seedance frames duration" (result.B.duration_seconds = Some 5.)
   | Error e -> failwith e.B.message);
  (* download origin normalization + relative redirect resolution *)
  bcheck "origin normalization"
    (Generate_ops.origin_of "HTTPS://API.X.AI:443/v1" = "https://api.x.ai"
    && Generate_ops.origin_of "https://user@api.x.ai:8443/v1"
       = "https://api.x.ai:8443");
  bcheck "resolve location"
    (Generate_ops.resolve_location "https://a.example/x/y.mp4" "../z.mp4"
     = Some "https://a.example/z.mp4"
    && Generate_ops.resolve_location "https://a.example/x/y.mp4" "/z.mp4"
       = Some "https://a.example/z.mp4"
    && Generate_ops.resolve_location "https://a.example/x/y.mp4"
         "//b.example/z.mp4"
       = Some "https://b.example/z.mp4");
  print_endline "test_par53 speech/video ok"
