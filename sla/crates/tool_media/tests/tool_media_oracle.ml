(* Oracle for tool_media: real lib/tool_media.ml + lib/json.ml +
   lib/model_ref.ml + lib/config_model.ml. *)
open Tool_media

let show label value =
  Printf.printf "== %s ==\n%s\n--\n" label value

let opt_str = function None -> "none" | Some s -> "some:" ^ s

let show_setting label value =
  let text =
    match setting_of_json value with
    | Disabled -> "disabled"
    | Enabled None -> "enabled-none"
    | Enabled (Some c) ->
        Printf.sprintf "enabled:%s/%s#%s dur=%s" c.provider_id c.model
          (match c.variant with None -> "-" | Some v -> v)
          (match c.duration with None -> "none" | Some d -> string_of_int d)
  in
  show label text

let parse_json s =
  match Json.parse s with Ok v -> Some v | Error _ -> None

let show_ref label input =
  let text =
    match parse_ref input with
    | None -> "none"
    | Some (p, id, v) ->
        Printf.sprintf "%s|%s|%s" p id
          (match v with None -> "-" | Some v -> v)
  in
  show label text

let model provider_id id variants input : model =
  { provider_id; id; variants; input }

let model_a = model "provA" "img1" [ "fast"; "hq" ] [ "text"; "image" ]
let model_b = model "provB" "img2" [] [ "text" ]
let model_c = model "provA" "img3" [ "v1" ] [ "image" ]
let model_d = model "provC" "vid1" [] [ "text" ]
let model_e = model "provD" "img4" [] [ "image" ]
let model_f = model "provE" "img5" [] [ "image" ]

let show_resolve label ~kind ~available ~configured ~session_provider ~images
    input =
  let text =
    match resolve ~kind ~available ~configured ~session_provider ~images input with
    | Error e -> "error:" ^ e
    | Ok r ->
        Printf.sprintf "ok:%s/%s variant=%s note=[%s]" r.model.provider_id
          r.model.id
          (match r.variant with None -> "-" | Some v -> v)
          r.note
  in
  show label text

let cfg provider_id model variant duration : configured option =
  Some { provider_id; model; variant; duration }

let () =
  show "hint-true" (started_hint true);
  show "hint-false" (started_hint false);
  show "notice" (background_notice ~kind:"image" ~id:"j1" ~state:"done" "body text");
  show "image-notice" (Image.notice ~id:"j2" ~state:"failed" "oops");
  show "video-notice" (Video.notice ~id:"j3" ~state:"done" "multi\nline");
  (* setting_of_json *)
  show_setting "setting-none" None;
  show_setting "setting-false" (parse_json "false");
  show_setting "setting-true" (parse_json "true");
  show_setting "setting-null" (parse_json "null");
  show_setting "setting-num" (parse_json "3");
  show_setting "setting-str" (parse_json "\"x\"");
  show_setting "setting-arr" (parse_json "[]");
  show_setting "setting-empty-obj" (parse_json "{}");
  show_setting "setting-short" (parse_json "{\"model\":\"p/m\"}");
  show_setting "setting-short-variant" (parse_json "{\"model\":\"p/m#v\"}");
  show_setting "setting-bad-short" (parse_json "{\"model\":\"bad\"}");
  show_setting "setting-obj" (parse_json "{\"model\":{\"providerID\":\"p\",\"model\":\"m\"}}");
  show_setting "setting-obj-full"
    (parse_json "{\"model\":{\"providerID\":\"p\",\"model\":\"m\",\"variant\":\"v\"},\"duration\":12}");
  show_setting "setting-dur-float"
    (parse_json "{\"model\":\"p/m\",\"duration\":12.0}");
  show_setting "setting-dur-frac"
    (parse_json "{\"model\":\"p/m\",\"duration\":12.5}");
  show_setting "setting-dur-str"
    (parse_json "{\"model\":\"p/m\",\"duration\":\"12\"}");
  show_setting "setting-dur-neg"
    (parse_json "{\"model\":\"p/m\",\"duration\":-3}");
  show_setting "setting-dur-exp"
    (parse_json "{\"model\":\"p/m\",\"duration\":1e3}");
  show_setting "setting-dur-big"
    (parse_json "{\"model\":\"p/m\",\"duration\":9007199254740993}");
  show_setting "setting-dur-round"
    (parse_json "{\"model\":\"p/m\",\"duration\":4503599627370496.5}");
  show_setting "setting-dur-bool"
    (parse_json "{\"model\":\"p/m\",\"duration\":true}");
  show_setting "setting-dur-only" (parse_json "{\"duration\":12}");
  show_setting "setting-model-num" (parse_json "{\"model\":123}");
  show_setting "setting-obj-missing" (parse_json "{\"model\":{\"providerID\":\"p\"}}");
  show_setting "setting-obj-empty-provider"
    (parse_json "{\"model\":{\"providerID\":\"\",\"model\":\"m\"}}");
  show_setting "setting-hash-end" (parse_json "{\"model\":\"p/m#\"}");
  show_setting "setting-slash-first" (parse_json "{\"model\":\"/m\"}");
  show_setting "setting-slash-end" (parse_json "{\"model\":\"p/\"}");
  show_setting "setting-deep" (parse_json "{\"model\":\"a/b/c#v\"}");
  show_setting "setting-two-hash" (parse_json "{\"model\":\"a/b#c#d\"}");
  (* parse_ref *)
  show_ref "ref-1" "p/m";
  show_ref "ref-2" "p/m#v";
  show_ref "ref-3" "p/a/b";
  show_ref "ref-4" "p/a/b#v";
  show_ref "ref-5" "p";
  show_ref "ref-6" "p/";
  show_ref "ref-7" "/m";
  show_ref "ref-8" "p/m#";
  show_ref "ref-9" "p/#v";
  show_ref "ref-10" "p/m#v#w";
  show_ref "ref-11" "p#x/m";
  show_ref "ref-12" "";
  show_ref "ref-13" "p/m#v/w";
  show_ref "ref-14" "a/b#c/d";
  show "ref-string-none" (ref_string model_a None);
  show "ref-string-some" (ref_string model_a (Some "hq"));
  (* accepts_images *)
  let show_accepts label m =
    show label (string_of_bool (accepts_images m))
  in
  show_accepts "accepts-1" (model "p" "m" [] [ "image" ]);
  show_accepts "accepts-2" (model "p" "m" [] [ "images" ]);
  show_accepts "accepts-3" (model "p" "m" [] [ "image/png" ]);
  show_accepts "accepts-4" (model "p" "m" [] [ "imag" ]);
  show_accepts "accepts-5" (model "p" "m" [] [ "text"; "imagex" ]);
  show_accepts "accepts-6" (model "p" "m" [] []);
  show_accepts "accepts-7" (model "p" "m" [] [ "IMAGE" ]);
  (* resolve: explicit *)
  let all = [ model_a; model_b; model_c; model_d ] in
  show_resolve "res-explicit" ~kind:"image" ~available:all ~configured:None
    ~session_provider:None ~images:false (Some "provA/img1");
  show_resolve "res-explicit-variant" ~kind:"image" ~available:all
    ~configured:None ~session_provider:None ~images:false (Some "provA/img1#hq");
  show_resolve "res-bad-variant" ~kind:"image" ~available:all ~configured:None
    ~session_provider:None ~images:false (Some "provA/img1#nope");
  show_resolve "res-no-variants" ~kind:"image" ~available:all ~configured:None
    ~session_provider:None ~images:false (Some "provB/img2#x");
  show_resolve "res-not-available" ~kind:"image" ~available:all ~configured:None
    ~session_provider:None ~images:false (Some "provX/img9");
  show_resolve "res-not-available-video" ~kind:"video" ~available:all
    ~configured:None ~session_provider:None ~images:false (Some "provX/img9");
  show_resolve "res-invalid" ~kind:"image" ~available:all ~configured:None
    ~session_provider:None ~images:false (Some "bad");
  show_resolve "res-empty-input" ~kind:"image" ~available:all ~configured:None
    ~session_provider:None ~images:false (Some "");
  show_resolve "res-no-accept" ~kind:"image" ~available:all ~configured:None
    ~session_provider:None ~images:true (Some "provB/img2");
  show_resolve "res-no-accept-3" ~kind:"image"
    ~available:[ model_a; model_b; model_c; model_e; model_f ] ~configured:None
    ~session_provider:None ~images:true (Some "provB/img2");
  show_resolve "res-no-accept-none" ~kind:"image" ~available:[ model_b ]
    ~configured:None ~session_provider:None ~images:true (Some "provB/img2");
  show_resolve "res-video-images" ~kind:"video" ~available:all ~configured:None
    ~session_provider:None ~images:true (Some "provB/img2");
  (* resolve: default *)
  show_resolve "res-default" ~kind:"image" ~available:all ~configured:None
    ~session_provider:None ~images:false None;
  show_resolve "res-default-session" ~kind:"image" ~available:all
    ~configured:None ~session_provider:(Some "provB") ~images:false None;
  show_resolve "res-default-session-video" ~kind:"video" ~available:all
    ~configured:None ~session_provider:(Some "provC") ~images:false None;
  show_resolve "res-configured" ~kind:"image" ~available:all
    ~configured:(cfg "provB" "img2" None None) ~session_provider:None
    ~images:false None;
  show_resolve "res-configured-variant" ~kind:"image" ~available:all
    ~configured:(cfg "provA" "img1" (Some "fast") None) ~session_provider:None
    ~images:true None;
  show_resolve "res-configured-missing-variant" ~kind:"image" ~available:all
    ~configured:(cfg "provB" "img2" (Some "x") None) ~session_provider:None
    ~images:false None;
  show_resolve "res-configured-unavailable" ~kind:"image" ~available:all
    ~configured:(cfg "provZ" "img9" None None) ~session_provider:None
    ~images:false None;
  show_resolve "res-configured-no-accept" ~kind:"image" ~available:all
    ~configured:(cfg "provB" "img2" None None) ~session_provider:(Some "provA")
    ~images:true None;
  show_resolve "res-configured-no-accept-session" ~kind:"image" ~available:all
    ~configured:(cfg "provB" "img2" None None) ~session_provider:(Some "provB")
    ~images:true None;
  show_resolve "res-configured-video-silent" ~kind:"video" ~available:all
    ~configured:(cfg "provZ" "img9" None None) ~session_provider:None
    ~images:false None;
  show_resolve "res-configured-video-variant" ~kind:"video" ~available:all
    ~configured:(cfg "provB" "img2" (Some "x") None) ~session_provider:None
    ~images:false None;
  show_resolve "res-empty-image" ~kind:"image" ~available:[] ~configured:None
    ~session_provider:None ~images:false None;
  show_resolve "res-empty-video" ~kind:"video" ~available:[] ~configured:None
    ~session_provider:None ~images:false None;
  show_resolve "res-none-accept" ~kind:"image" ~available:[ model_b ]
    ~configured:None ~session_provider:None ~images:true None;
  show_resolve "res-images-session-pick" ~kind:"image" ~available:all
    ~configured:None ~session_provider:(Some "provA") ~images:true None;
  (* configured_duration *)
  let show_dur label configured m =
    show label
      (match configured_duration configured m with
       | None -> "none"
       | Some d -> string_of_int d)
  in
  show_dur "dur-match" (cfg "provA" "img1" None (Some 8)) model_a;
  show_dur "dur-model-mismatch" (cfg "provA" "img3" None (Some 8)) model_a;
  show_dur "dur-provider-mismatch" (cfg "provB" "img1" None (Some 8)) model_a;
  show_dur "dur-none-configured" None model_a;
  show_dur "dur-none-duration" (cfg "provA" "img1" None None) model_a;
  (* aspects *)
  let aspects =
    [
      "16:9"; "1:1"; "1.5:2.25"; "0:0"; "16:"; ":9"; "16"; "16:9:3"; "a:b";
      "1.:2"; ".5:2"; "1.2.3:4"; ""; " 16:9"; "16:9 "; "007:009"; "1e2:3";
      "auto"; "Auto"; "auto:1";
    ]
  in
  List.iteri
    (fun i a ->
      show (Printf.sprintf "aspect-%d" i)
        (Printf.sprintf "%s/%s" (string_of_bool (valid_aspect a))
           (string_of_bool (valid_video_aspect a))))
    aspects;
  (* Image constants *)
  show "image-name" Image.name;
  show "image-id" Image.id;
  show "image-max" (string_of_int Image.max_input_bytes);
  show "image-input-types" (String.concat "," Image.input_types);
  show "image-extensions"
    (String.concat "," (List.map (fun (m, e) -> m ^ "=" ^ e) Image.extensions));
  show "image-format-list" Image.format_list;
  show "image-description" Image.description;
  List.iter
    (fun (f, t) -> show ("image-field-" ^ f) t)
    Image.field_descriptions;
  show "image-started-wait"
    (Image.started_output ~id:"job1" ~ref:"provA/img1" ~stem:"out/pic" ~note:""
       ~wait:true);
  show "image-started-nowait"
    (Image.started_output ~id:"job2" ~ref:"provB/img2" ~stem:"pic"
       ~note:" provZ/img9 isn't available; used provB/img2." ~wait:false);
  show "image-finished-1"
    (Image.finished_output ~written:[ "a.png" ] ~total:1 ~ref:"provA/img1"
       ~warnings:[] ~failed:None);
  show "image-finished-3"
    (Image.finished_output ~written:[ "a.png"; "b.png"; "c.png" ] ~total:3
       ~ref:"provA/img1" ~warnings:[] ~failed:None);
  show "image-finished-failed-1"
    (Image.finished_output ~written:[ "a.png" ] ~total:3 ~ref:"provA/img1"
       ~warnings:[] ~failed:(Some ("b.png", "disk full")));
  show "image-finished-failed-0"
    (Image.finished_output ~written:[] ~total:2 ~ref:"provA/img1" ~warnings:[]
       ~failed:(Some ("a.png", "boom")));
  show "image-finished-failed-2"
    (Image.finished_output ~written:[ "a.png"; "b.png" ] ~total:4
       ~ref:"provA/img1" ~warnings:[ "first"; "second" ]
       ~failed:(Some ("c.png", "nope")));
  show "image-finished-warnings"
    (Image.finished_output ~written:[ "a.png" ] ~total:1 ~ref:"provA/img1"
       ~warnings:[ "clamped" ] ~failed:None);
  (* Video constants *)
  show "video-name" Video.name;
  show "video-id" Video.id;
  show "video-max" (string_of_int Video.max_input_bytes);
  show "video-url-types"
    (String.concat "," (List.map (fun (e, m) -> e ^ "=" ^ m) Video.url_types));
  show "video-description" Video.description;
  List.iter
    (fun (f, t) -> show ("video-field-" ^ f) t)
    Video.field_descriptions;
  let urls =
    [
      "http://x/v.mp4"; "v.MP4"; "v.mp4?x=1"; "v.mp4#frag"; "v.mp4x";
      "a.b/v.mp4"; "v.mov?"; "v."; "v..mp4"; "x.mp3"; "x.wav#"; "noext";
      "v.mp4/"; "v.MoV"; "a.mp4.bak"; "a.bak.mp4"; ""; ".mp4"; "v.webm";
      "v.flac?dl=1"; "v.m4a"; "v.ogg#t=3"; "a.b.c/d.e.mp4";
    ]
  in
  List.iteri
    (fun i u -> show (Printf.sprintf "url-%d" i) (opt_str (Video.url_type u)))
    urls;
  show "video-started-given"
    (Video.started_output ~id:"vjob1" ~ref:"provC/vid1" ~model_given:true
       ~file:"out/v.mp4" ~wait:true);
  show "video-started-default"
    (Video.started_output ~id:"vjob2" ~ref:"provC/vid1" ~model_given:false
       ~file:"v.mp4" ~wait:false);
  show "video-finished-1" (Video.finished_output [ "a.mp4" ]);
  show "video-finished-2" (Video.finished_output [ "a.mp4"; "b.mp4" ]);
  show "video-finished-0" (Video.finished_output [])
