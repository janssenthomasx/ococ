(* Differential oracle for the media_limit crate. Compiles the
   real lib/media_limit.ml (oracle_src/media_limit.ml) with the
   real lib/mime.ml and dumps parse / measure / replace / bound /
   bound_media / learned-caps results; the SLA harness mirrors
   it case for case. *)

open Media_limit

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if code >= 32 && code <= 126 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents buf

let line name value = Printf.printf "%s %s\n" name value
let bool_str b = if b then "true" else "false"
let opt_int = function None -> "none" | Some v -> string_of_int v
let opt_str = function None -> "none" | Some v -> esc v
let kind_opt = function None -> "none" | Some k -> kind_name k

let kinds_str kinds = String.concat "," (List.map kind_name kinds)

let kw_str counts =
  "["
  ^ String.concat ","
      (List.map
         (fun (kind, w) ->
           Printf.sprintf "%s:%d/%d" (kind_name kind) w.trigger w.target)
         counts)
  ^ "]"

let bounds_str = function
  | None -> "none"
  | Some b ->
      Printf.sprintf "counts=%s total=%s" (kw_str b.counts)
        (match b.total_bytes with
         | None -> "none"
         | Some w -> Printf.sprintf "%d/%d" w.trigger w.target)

let counts_str c =
  Printf.sprintf "image=%d pdf=%d video=%d audio=%d" c.image c.pdf c.video
    c.audio

(* ---------- message rendering ---------- *)

let source_str = function
  | Base64 data -> Printf.sprintf "base64:%d" (String.length data)
  | Bytes data -> Printf.sprintf "bytes:%d" (String.length data)
  | Remote -> "remote"

let name_str = function None -> "-" | Some n -> esc n

let tool_content_str = function
  | Tool_text text -> Printf.sprintf "ttext(%s)" (esc text)
  | Tool_file { uri; mime; name } ->
      Printf.sprintf "tfile(%s,%s,%s)" (esc uri) (esc mime) (name_str name)

let part_str = function
  | Text text -> Printf.sprintf "text(%s)" (esc text)
  | Media { mime; name; source } ->
      Printf.sprintf "media(%s,%s,%s)" (esc mime) (name_str name)
        (source_str source)
  | Tool_result content ->
      "tool(" ^ String.concat "," (List.map tool_content_str content) ^ ")"

let dump_messages name messages =
  List.iteri
    (fun i message ->
      line
        (Printf.sprintf "%s[%d]" name i)
        (Printf.sprintf "role=%s %s" (esc message.role)
           (String.concat " | " (List.map part_str message.content))))
    messages;
  if messages = [] then line name "empty"

let repeat c n = String.make n c

let media mime name source = Media { mime; name; source }

(* Message set A: system first (bound index accounting), mixed
   parts, tool files data:/https. *)
let set_a =
  [
    { role = "system";
      content = [ media "image/png" (Some "sys") (Base64 (repeat 's' 100)) ] };
    { role = "user";
      content =
        [
          Text "hello";
          media "image/png" (Some "a.png") (Base64 (repeat 'a' 10));
          media "image/jpeg" None (Bytes (repeat 'b' 9));
          media "application/pdf" (Some "doc.pdf") Remote;
          Tool_result
            [
              Tool_text "tool out";
              Tool_file
                { uri = "data:image/png;base64,XXXX"; mime = "image/png";
                  name = Some "t.png" };
              Tool_file
                { uri = "https://example.com/x.gif"; mime = "image/gif";
                  name = None };
              Tool_file
                { uri = "data:application/pdf;base64,YY";
                  mime = "application/pdf"; name = None };
            ];
        ] };
    { role = "assistant";
      content =
        [
          media "audio/mpeg" (Some "song.mp3") (Base64 (repeat 'c' 8));
          media "video/mp4" None (Bytes (repeat 'd' 30));
          media "text/plain" None (Base64 (repeat 'e' 5));
          Text "done";
        ] };
    { role = "user"; content = [] };
  ]

let set_remote =
  [
    { role = "user";
      content =
        [
          media "image/png" (Some "r1") Remote;
          media "image/png" (Some "r2") Remote;
          media "image/png" (Some "r3") Remote;
          media "image/png" (Some "local") (Base64 (repeat 'x' 10));
        ] };
  ]

let set_av =
  [
    { role = "user";
      content =
        [
          media "audio/mpeg" (Some "a1") (Base64 (repeat 'a' 4));
          media "video/mp4" (Some "v1") (Base64 (repeat 'v' 6));
          media "application/pdf" None (Base64 (repeat 'p' 100));
          media "audio/ogg" (Some "a2") Remote;
          media "video/webm" (Some "v2") (Bytes (repeat 'w' 3));
          media "audio/wav" (Some "a3") (Base64 (repeat 'a' 2));
        ] };
  ]

let set_big_images =
  [
    { role = "user";
      content =
        [
          media "image/png" (Some "big1") (Base64 (repeat 'a' (10 * 1024 * 1024)));
          media "image/png" (Some "big2") (Base64 (repeat 'b' (10 * 1024 * 1024)));
          media "image/png" (Some "big3") (Base64 (repeat 'c' (10 * 1024 * 1024)));
          Text "after";
        ] };
  ]

let set_many_av =
  [
    { role = "user";
      content =
        List.init 6 (fun i ->
            media "audio/mpeg" (Some (Printf.sprintf "a%d" i))
              (Base64 (repeat 'a' 4))) };
  ]

(* ---------- parse cases ---------- *)

let parse_cases =
  [
    ("empty", "");
    ("plain_error", "something went wrong");
    ("too_many_images", "too many images in request");
    ("max_images_colon", "Max images: 3");
    ("maximum_allowed", "maximum allowed images: 10");
    ("max_number_of", "max number of images 4");
    ("maximum_number_of_pdfs", "maximum allowed number of pdfs is 2");
    ("max_for_model", "max for model gpt-4o 7");
    ("max_for_model_of", "max for model xyz of 7 images");
    ("max_paren", "max (5)");
    ("max_colon_tight", "max:5");
    ("maximum_paren_spaces", "MAXIMUM IMAGES ( 12 )");
    ("at_most", "at most 3 images");
    ("at_most_new", "at most 3 new images");
    ("at_most_paren_s", "at most 1 image(s)");
    ("at_most_documents", "at most 2 documents");
    ("images_gt", "images > 4");
    ("digits_gt", "10 > 3 images");
    ("pages_gt", "pages > 9");
    ("page_gt_tight", "page>9");
    ("limit_of", "limit of 6");
    ("limit_paren", "limit (6)");
    ("limit_paren_tight", "limit( 6 )");
    ("may_include_one", "may include one image");
    ("may_include_digits", "may include 2 pdfs");
    ("may_include_one_doc", "may include one document");
    ("too_many_images_code", "too_many_images");
    ("too_many_multi", "too_many_pdfs and too_many_videos");
    ("doc_limit_per_turn", "document limit of 3 per turn");
    ("per_message_max", "images per message max 2");
    ("per_turn_only", "per turn");
    ("per_message_only", "per message");
    ("perturn", "perturn");
    ("image_word", "image");
    ("images_word", "images");
    ("imagess", "imagess");
    ("ximage", "ximage");
    ("imagex", "imagex");
    ("underscore_image", "_image_");
    ("pdf_upper", "PDF");
    ("pdfs_mixed", "PdfS");
    ("audio_video", "audio and video");
    ("all_kinds", "video audio image pdf document");
    ("max_zero", "max 0 images");
    ("max_leading_zeros", "max 007");
    ("max_overflow", "maximum of 99999999999999999999999 images");
    ("at_most_overflow", "at most 9999999999999999999 images");
    ("max_before_at_most", "max images: 3 and at most 5 pdfs");
    ("at_most_before_max", "at most 5 pdfs, max images: 3");
    ("limit_per_message", "limit of 6 images per message");
    ("may_include_per_turn", "may include one image per turn");
    ("provider_style", "error 429: too many images, maximum is 20");
    ("maximum_is", "maximum is 20");
    ("max_is", "max is 20");
    ("max_of", "max of 20");
    ("maximum_allowed_is", "maximum allowed is 20");
    ("max_allowed_bare", "max allowed 20");
    ("max_whitespace", "max\timages\n:\r3");
    ("max_digit_word_suffix", "max images : 3x");
    ("max_digit_period", "max images: 3.");
    ("dash_max", "x-max: 3");
    ("underscore_max", "_max: 3");
    ("maximums", "maximums: 3");
    ("at_most_singular", "at most 3 image");
    ("at_most_word_suffix", "at most 3 imagesx");
    ("at_most_new_doc_paren", "at most 3 new document(s)");
    ("digits_gt_digits", "3 > 2");
    ("images_gt_tight", "images>2");
    ("documents_gt", "documents > 11");
    ("audio_gt_video_gt", "audio > 1 video > 2");
    ("limit_of_tight", "limit of6");
    ("limit_bare", "limit 6");
    ("may_include_12", "may include 12 videos");
    ("may_include_onex", "may include onex image");
    ("may_include_one_plural", "may include one images");
    ("max_videos", "maximum number of videos is 4");
    ("max_audio", "max audio: 2");
    ("max_documents", "max documents: 8");
    ("max_kind_missing_sep", "max images 3");
    ("max_model_nonws", "max for model a/b-c:d 9");
    ("gt_no_space_left", "pdfs> 2");
    ("limit_of_images", "limit of 6 images");
    ("at_most_audio", "at most 4 audios");
    ("too_many_audios", "too_many_audios");
    ("case_mixed_max", "MaXiMuM AlLoWeD ImAgEs Is 6");
    ("newline_per_message", "too many pdfs\nper message");
    ("max_int_exact", "max 4611686018427387903");
    ("max_int_plus_one", "max 4611686018427387904");
    ("may_include_one_upper", "may include ONE image");
  ]

let () =
  (* kinds / counts *)
  line "kinds" (kinds_str kinds);
  List.iter
    (fun k -> line ("kind_name_" ^ kind_name k) (kind_name k))
    kinds;
  line "zero_counts" (counts_str zero_counts);
  let sample = { image = 1; pdf = 2; video = 3; audio = 4 } in
  List.iter
    (fun k ->
      line ("count_of_" ^ kind_name k) (string_of_int (count_of sample k)))
    kinds;
  (* matcher primitives *)
  let probe_bytes =
    [ 0; 9; 10; 11; 12; 13; 31; 32; 47; 48; 57; 58; 64; 65; 90; 91; 95; 96;
      97; 122; 123; 127; 128; 255 ]
  in
  List.iter
    (fun code ->
      let c = Char.chr code in
      line (Printf.sprintf "is_word_char_%d" code) (bool_str (is_word_char c));
      line (Printf.sprintf "is_space_%d" code) (bool_str (is_space c)))
    probe_bytes;
  (* parse *)
  List.iter
    (fun (name, message) ->
      let rendered =
        try
          let found_kinds, max = parse_media_count_limit message in
          Printf.sprintf "kinds=%s max=%s" (kinds_str found_kinds)
            (opt_int max)
        with Failure msg -> "raised:" ^ msg
      in
      line ("parse_" ^ name) rendered)
    parse_cases;
  (* direct pattern search *)
  let search_msgs =
    [
      "max images: 3"; "at most 2 pdfs"; "images > 4"; "limit of 6";
      "may include one video"; "too_many_audios per turn"; "nothing here";
      "document per message";
    ]
  in
  List.iteri
    (fun mi message ->
      List.iter
        (fun kind ->
          let pattern = List.assoc kind kind_patterns in
          let rendered =
            match search pattern message with
            | None -> "none"
            | Some capture -> "found cap=" ^ opt_str capture
          in
          line
            (Printf.sprintf "search_kind_%d_%s" mi (kind_name kind))
            rendered)
        kinds;
      List.iteri
        (fun pi pattern ->
          let rendered =
            match search pattern message with
            | None -> "none"
            | Some capture -> "found cap=" ^ opt_str capture
          in
          line (Printf.sprintf "search_max_%d_%d" mi pi) rendered)
        max_count_patterns;
      let rendered =
        match search scoped_cap_pattern message with
        | None -> "none"
        | Some capture -> "found cap=" ^ opt_str capture
      in
      line (Printf.sprintf "search_scoped_%d" mi) rendered)
    search_msgs;
  (* mime modality *)
  let mimes =
    [
      "image/png"; "image/"; "images/png"; "IMAGE/PNG"; "audio/mpeg";
      "video/mp4"; "application/pdf"; "application/pdf; name=x";
      " application/pdf "; "Image/Png; charset=binary"; "text/plain"; "";
      "image"; "audio"; "application/pdfx"; "\tvideo/webm\r\n";
      "image/png;charset=utf-8";
    ]
  in
  List.iteri
    (fun i mime ->
      line (Printf.sprintf "mime_to_modality_%d" i)
        (kind_opt (mime_to_modality mime));
      line (Printf.sprintf "media_kind_%d" i) (kind_opt (media_kind mime)))
    mimes;
  (* removed notes *)
  line "image_removed" (esc image_removed);
  let note_cases =
    [
      ("image/png", Some "a.png"); ("image/png", None);
      ("application/pdf", Some "d.pdf"); ("application/pdf", None);
      ("video/mp4", Some "v.mp4"); ("audio/mpeg", None);
      ("text/plain", Some "t.txt"); ("text/plain", None);
      ("application/octet-stream", Some "weird name.bin");
      ("IMAGE/PNG; x=1", Some "up.png");
    ]
  in
  List.iteri
    (fun i (mime, name) ->
      line (Printf.sprintf "removed_note_%d" i)
        (esc (removed_note ~mime ~name)))
    note_cases;
  (* media_bytes *)
  List.iter
    (fun n ->
      line (Printf.sprintf "media_bytes_base64_%d" n)
        (string_of_int (media_bytes (Base64 (repeat 'a' n))));
      line (Printf.sprintf "media_bytes_bytes_%d" n)
        (string_of_int (media_bytes (Bytes (repeat 'a' n)))))
    [ 0; 1; 2; 3; 4; 5; 6; 7; 100 ];
  line "media_bytes_remote" (string_of_int (media_bytes Remote));
  (* for_each / measure *)
  let dump_visits name messages =
    let visits = ref [] in
    for_each_media messages (fun mime size -> visits := (mime, size) :: !visits);
    line name
      (String.concat ","
         (List.map
            (fun (mime, size) -> Printf.sprintf "%s:%d" (esc mime) size)
            (List.rev !visits)))
  in
  dump_visits "for_each_a" set_a;
  dump_visits "for_each_remote" set_remote;
  dump_visits "for_each_empty" [];
  let dump_measure name messages =
    let counts, bytes = measure_media messages in
    line name (Printf.sprintf "%s bytes=%d" (counts_str counts) bytes)
  in
  dump_measure "measure_a" set_a;
  dump_measure "measure_remote" set_remote;
  dump_measure "measure_av" set_av;
  dump_measure "measure_empty" [];
  dump_measure "measure_big" set_big_images;
  (* replace_media modes *)
  let replace_mode mode param messages =
    replace_media messages (fun ~mime ~name ~size ->
        match mode with
        | 0 -> Some (removed_note ~mime ~name)
        | 1 -> None
        | 2 ->
            Some
              (Printf.sprintf "note:%s:%s:%d" mime
                 (match name with None -> "-" | Some n -> n)
                 size)
        | _ -> if size > param then Some (removed_note ~mime ~name) else None)
  in
  dump_messages "replace_mode0_a" (replace_mode 0 0 set_a);
  dump_messages "replace_mode1_a" (replace_mode 1 0 set_a);
  dump_messages "replace_mode2_a" (replace_mode 2 0 set_a);
  dump_messages "replace_mode3_10_a" (replace_mode 3 10 set_a);
  dump_messages "replace_mode3_0_remote" (replace_mode 3 0 set_remote);
  dump_messages "replace_mode0_empty" (replace_mode 0 0 []);
  (* bound direct *)
  let matches_of match_kind match_param mime =
    match match_kind with
    | 0 -> media_kind mime = Some Image
    | 1 -> (
        match media_kind mime with Some Audio | Some Video -> true | _ -> false)
    | 2 -> media_kind mime = Some match_param
    | _ -> media_kind mime <> None
  in
  let dump_bound name messages match_kind match_param trigger target =
    dump_messages name
      (bound messages ~matches:(matches_of match_kind match_param) ~trigger
         ~target)
  in
  dump_bound "bound_image_bytes_a" set_a 0 Image
    { bytes = 15; count = None } { bytes = 10; count = None };
  dump_bound "bound_image_count_a" set_a 0 Image
    { bytes = max_int; count = Some 2 } { bytes = max_int; count = Some 1 };
  dump_bound "bound_av_count" set_av 1 Image
    { bytes = 1000; count = Some 2 } { bytes = 1000; count = Some 1 };
  dump_bound "bound_av_bytes" set_av 1 Image
    { bytes = 10; count = None } { bytes = 5; count = None };
  dump_bound "bound_pdf_a" set_a 2 Pdf
    { bytes = 0; count = None } { bytes = 0; count = None };
  dump_bound "bound_all_a" set_a 3 Image
    { bytes = 50; count = None } { bytes = 20; count = None };
  dump_bound "bound_remote_bytes" set_remote 0 Image
    { bytes = 5; count = None } { bytes = 5; count = None };
  dump_bound "bound_remote_count" set_remote 0 Image
    { bytes = max_int; count = Some 2 } { bytes = max_int; count = Some 1 };
  dump_bound "bound_no_match" set_av 2 Image
    { bytes = 0; count = Some 0 } { bytes = 0; count = Some 0 };
  dump_bound "bound_empty" [] 0 Image
    { bytes = 0; count = None } { bytes = 0; count = None };
  dump_bound "bound_no_cut" set_a 0 Image
    { bytes = 100000; count = None } { bytes = 10; count = None };
  dump_bound "bound_negative_trigger" set_remote 0 Image
    { bytes = -1; count = None } { bytes = 0; count = None };
  dump_bound "bound_target_above_trigger" set_a 0 Image
    { bytes = 15; count = None } { bytes = 100; count = None };
  dump_bound "bound_count_zero" set_av 1 Image
    { bytes = max_int; count = Some 0 } { bytes = max_int; count = Some 0 };
  (* bound_media *)
  line "image_bytes_trigger" (string_of_int image_bytes_trigger);
  line "image_bytes_target" (string_of_int image_bytes_target);
  line "audio_video_trigger"
    (Printf.sprintf "%d/%s" audio_video_trigger.bytes
       (opt_int audio_video_trigger.count));
  line "audio_video_target"
    (Printf.sprintf "%d/%s" audio_video_target.bytes
       (opt_int audio_video_target.count));
  dump_messages "bound_media_none_a" (bound_media set_a None);
  dump_messages "bound_media_big" (bound_media set_big_images None);
  dump_messages "bound_media_many_av" (bound_media set_many_av None);
  dump_messages "bound_media_overrides"
    (bound_media set_a
       (Some
          { counts = [ (Image, { trigger = 2; target = 1 });
                       (Pdf, { trigger = 1; target = 1 }) ];
            total_bytes = Some { trigger = 20; target = 10 } }));
  dump_messages "bound_media_overrides_dup"
    (bound_media set_a
       (Some
          { counts = [ (Image, { trigger = 1; target = 0 });
                       (Image, { trigger = 100; target = 100 }) ];
            total_bytes = None }));
  dump_messages "bound_media_overrides_empty"
    (bound_media set_a (Some { counts = []; total_bytes = None }));
  dump_messages "bound_media_overrides_total_only"
    (bound_media set_av
       (Some { counts = []; total_bytes = Some { trigger = 10; target = 4 } }));
  dump_messages "bound_media_empty" (bound_media [] None);
  (* to_window *)
  List.iter
    (fun trigger ->
      let w = to_window trigger in
      line (Printf.sprintf "to_window_%d" trigger)
        (Printf.sprintf "%d/%d" w.trigger w.target))
    [ -5; -1; 0; 1; 2; 3; 4; 5; 7; 8; 100; 101; 1000000;
      1000000000000000000; 3074457345618258602; 4611686018427387903 ];
  (* merge_counts *)
  let dump_merge name route session =
    line name
      (match merge_counts route session with
       | None -> "none"
       | Some counts -> kw_str counts)
  in
  dump_merge "merge_none_none" None None;
  dump_merge "merge_route_only"
    (Some [ (Image, { trigger = 5; target = 3 }) ]) None;
  dump_merge "merge_session_only" None
    (Some [ (Pdf, { trigger = 2; target = 1 }) ]);
  dump_merge "merge_session_tighter"
    (Some [ (Image, { trigger = 5; target = 3 }); (Pdf, { trigger = 4; target = 3 }) ])
    (Some [ (Image, { trigger = 3; target = 2 }); (Video, { trigger = 2; target = 1 }) ]);
  dump_merge "merge_session_looser"
    (Some [ (Image, { trigger = 3; target = 2 }) ])
    (Some [ (Image, { trigger = 5; target = 3 }) ]);
  dump_merge "merge_equal_trigger"
    (Some [ (Image, { trigger = 3; target = 2 }) ])
    (Some [ (Image, { trigger = 3; target = 1 }) ]);
  dump_merge "merge_duplicates"
    (Some [ (Image, { trigger = 9; target = 6 }); (Image, { trigger = 5; target = 3 }) ])
    (Some [ (Image, { trigger = 7; target = 5 }); (Audio, { trigger = 1; target = 1 }) ]);
  dump_merge "merge_all_kinds"
    (Some [ (Audio, { trigger = 8; target = 6 }) ])
    (Some
       [ (Image, { trigger = 4; target = 3 }); (Pdf, { trigger = 4; target = 3 });
         (Video, { trigger = 4; target = 3 }); (Audio, { trigger = 4; target = 3 }) ]);
  (* next_cap grid *)
  let cap_str = function
    | None -> "none"
    | Some Reuse -> "reuse"
    | Some (Explicit cap) -> Printf.sprintf "explicit:%d" cap
    | Some (Halved cap) -> Printf.sprintf "halved:%d" cap
  in
  List.iter
    (fun count ->
      List.iter
        (fun max_cap ->
          List.iter
            (fun prev ->
              line
                (Printf.sprintf "next_cap_c%d_m%s_p%d" count (opt_int max_cap)
                   prev)
                (cap_str (next_cap ~count ~max:max_cap ~prev)))
            [ 0; 1; 2; 3; 5; 10; max_int ])
        [ None; Some 0; Some 1; Some 2; Some 4; Some 10 ])
    [ -1; 0; 1; 2; 3; 5; 10 ];
  (* route_key *)
  line "route_key_base"
    (esc (route_key ~provider_id:"prov" ~model_id:"model"
            ~base_url:(Some "https://x.example/v1")));
  line "route_key_no_base"
    (esc (route_key ~provider_id:"prov" ~model_id:"model" ~base_url:None));
  line "route_key_empty_base"
    (esc (route_key ~provider_id:"" ~model_id:"" ~base_url:(Some "")));
  (* service scenario *)
  let service = make_service () in
  let route1 = route_key ~provider_id:"p1" ~model_id:"m1" ~base_url:None in
  let route2 = route_key ~provider_id:"p2" ~model_id:"m2"
      ~base_url:(Some "https://api.example") in
  let dump_bounds name session_id route =
    line name (bounds_str (bounds service ~session_id ~route))
  in
  let record name session_id route message sent =
    let rendered =
      try
        bool_str
          (record_count_failure service ~session_id ~route ~message ~sent)
      with Failure msg -> "raised:" ^ msg
    in
    line name rendered;
    dump_bounds (name ^ "_bounds") session_id route
  in
  let sent i p v a = { image = i; pdf = p; video = v; audio = a } in
  dump_bounds "svc_initial" "s1" route1;
  record "svc_explicit_shared" "s1" route1 "max images: 3" (sent 5 0 0 0);
  dump_bounds "svc_shared_other_session" "s2" route1;
  record "svc_explicit_tighter" "s2" route1 "maximum images is 2" (sent 4 0 0 0);
  dump_bounds "svc_tighter_seen_s1" "s1" route1;
  record "svc_reuse" "s1" route1 "too many images" (sent 5 0 0 0);
  record "svc_halved_pdf" "s1" route1 "too many pdfs" (sent 0 8 0 0);
  dump_bounds "svc_halved_pdf_other" "s2" route1;
  record "svc_reuse_pdf" "s1" route1 "too many pdfs" (sent 0 8 0 0);
  record "svc_halved_pdf_again" "s1" route1 "too many pdfs" (sent 0 3 0 0);
  record "svc_scoped_per_turn" "s1" route1 "max images: 1 per turn"
    (sent 3 0 0 0);
  dump_bounds "svc_scoped_other_session" "s2" route1;
  record "svc_no_shrink_single" "s1" route2 "too many images" (sent 1 0 0 0);
  record "svc_zero_sent" "s1" route2 "max images: 3" (sent 0 0 0 0);
  record "svc_multi_kind" "s1" route2 "too_many_pdfs and too_many_videos, limit of 2"
    (sent 0 6 6 0);
  record "svc_explicit_zero" "s3" route2 "max images: 0" (sent 2 0 0 0);
  record "svc_halved_to_zero" "s3" route2 "max images: 0" (sent 1 0 0 0);
  record "svc_overflow_raise" "s3" route2
    "maximum of 99999999999999999999999 images" (sent 5 0 0 0);
  (* payload failures *)
  let payload name session_id route sent_bytes =
    line name
      (bool_str (record_payload_failure service ~session_id ~route ~sent_bytes));
    dump_bounds (name ^ "_bounds") session_id route
  in
  payload "svc_payload_first" "s1" route1 1000;
  payload "svc_payload_tighten" "s1" route1 500;
  payload "svc_payload_looser" "s1" route1 10000;
  payload "svc_payload_zero" "s1" route1 0;
  payload "svc_payload_negative" "s1" route1 (-5);
  payload "svc_payload_one" "s9" route2 1;
  payload "svc_payload_one_again" "s9" route2 1;
  (* set_session patches *)
  set_session service "s4" route1
    { counts = [ (Video, { trigger = 3; target = 2 }) ];
      total_bytes = Some { trigger = 100; target = 50 } };
  dump_bounds "svc_set_full" "s4" route1;
  line "svc_session_bounds_s4" (bounds_str (session_bounds service "s4" route1));
  set_session service "s4" route1
    { counts = []; total_bytes = Some { trigger = 80; target = 40 } };
  dump_bounds "svc_set_total_only" "s4" route1;
  set_session service "s4" route1
    { counts = [ (Audio, { trigger = 2; target = 1 }) ]; total_bytes = None };
  dump_bounds "svc_set_counts_only" "s4" route1;
  set_session service "s4" route1 { counts = []; total_bytes = None };
  dump_bounds "svc_set_empty_patch" "s4" route1;
  line "svc_session_bounds_missing"
    (bounds_str (session_bounds service "nobody" route1));
  line "svc_session_bounds_wrong_route"
    (bounds_str (session_bounds service "s4" route2));
  (* clear_session *)
  clear_session service "s1";
  dump_bounds "svc_cleared_s1" "s1" route1;
  dump_bounds "svc_cleared_route_kept_s2" "s2" route1;
  clear_session service "nobody";
  dump_bounds "svc_clear_missing" "s2" route1;
  (* fresh service isolation *)
  let service2 = make_service () in
  line "svc_fresh_isolated"
    (bounds_str (bounds service2 ~session_id:"s2" ~route:route1))
