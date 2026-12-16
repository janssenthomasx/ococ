open Ocaml_opencode_lib

(* Ported unit tests, next core batch: mime.test.ts,
   oauth-page.test.ts, flag.test.ts (Flag.resolve),
   model.test.ts (Model.parse), media-limit.test.ts.
   Effect-harness cases (Flag.enabled publishing) are not ported;
   see commit notes. *)

let contains haystack needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec go i =
    i + nlen <= hlen && (String.sub haystack i nlen = needle || go (i + 1))
  in
  nlen = 0 || go 0

let count_occurrences haystack needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec go i acc =
    if i + nlen > hlen then acc
    else if String.sub haystack i nlen = needle then go (i + nlen) (acc + 1)
    else go (i + 1) acc
  in
  go 0 0

let bytes_of_hex hex =
  let value c =
    if c >= '0' && c <= '9' then Char.code c - Char.code '0'
    else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
    else Char.code c - Char.code 'A' + 10
  in
  String.init
    (String.length hex / 2)
    (fun i -> Char.chr ((value hex.[2 * i] lsl 4) lor value hex.[(2 * i) + 1]))

(* ---------- mime.test.ts: Mime.detect ---------- *)

let () =
  (* "leaves samples without media headers to the text fallback" *)
  List.iter
    (fun (bytes, mime) ->
      assert (Mime.detect_media bytes = None);
      assert (Mime.detect bytes = mime))
    [
      ("\x41", "text/plain");
      ("\xff", "application/octet-stream");
      (* A sample may end inside a UTF-8 character. *)
      ("\xe2\x82", "text/plain");
      (* A UTF-16LE byte order mark is not MPEG audio. *)
      ("\xff\xfe\x61\x00", "application/octet-stream");
    ];
  (* "keeps ordinary text starting with BM as text" *)
  List.iter
    (fun text -> assert (Mime.detect text = "text/plain"))
    [ "BM"; "BMW service schedule\n" ];
  (* "detects Windows and OS/2 bitmaps from a prefix" *)
  List.iter
    (fun hex ->
      let bytes = bytes_of_hex hex in
      assert (Mime.detect bytes = "image/bmp");
      assert (Mime.detect (String.sub bytes 0 18) = "image/bmp"))
    [
      "424d3a000000000000003600000028000000010000000100000001001800"
      ^ String.concat "" (List.init 28 (fun _ -> "00"));
      "424d1e000000000000001a0000000c000000010001000100180000000000";
    ];
  (* "finds a PDF header within the first kilobyte" *)
  let pdf prefix =
    prefix ^ "%PDF-1.7\n%\xe2\xe3\xcf\xd3\n"
  in
  assert (Mime.detect (pdf "") = "application/pdf");
  assert (Mime.detect (pdf "\r\n") = "application/pdf");
  assert (Mime.detect (pdf (String.make 1000 'x')) = "application/pdf");
  assert (Mime.detect (pdf (String.make 2000 'x')) = "application/octet-stream");
  assert (Mime.detect (pdf "\xef\xbb\xbf") = "application/pdf");
  (* "leaves containers with a PDF member to the binary fallback" *)
  let pdf_bytes = "%PDF-1.7\n%\xe2\xe3\xcf\xd3\n" in
  let tar =
    let buf = Bytes.make 512 '\000' in
    Bytes.blit_string "doc.pdf" 0 buf 0 7;
    Bytes.blit_string "0000644\000" 0 buf 100 8;
    Bytes.blit_string "ustar\000" 0 buf 257 6;
    Bytes.to_string buf
  in
  let zip =
    bytes_of_hex ("504b03040a0000000000" ^ String.concat "" (List.init 16 (fun _ -> "00")) ^ "07000000")
    ^ "doc.pdf"
  in
  List.iter
    (fun bytes ->
      assert (Mime.detect (bytes ^ pdf_bytes) = "application/octet-stream"))
    [ tar; zip ];
  (* "keeps text mentioning a PDF header as text" *)
  List.iter
    (fun text -> assert (Mime.detect text = "text/plain"))
    [
      "Every PDF starts with %PDF-1.7 on its first line.\n";
      "header:\n%PDF-2.0\n";
    ];
  List.iter
    (fun text -> assert (Mime.detect_media text = None))
    [
      (* latin1 samples from the original *)
      "Caf\xe9 notes: %PDF-1.4 header\n";
      "Notes: %PDF-1.4 header, caf\xe9\n";
      "header:\n%PDF-1.4\nr\xe9sum\xe9\n";
    ];
  (* "detects audio and video containers" *)
  List.iter
    (fun (header, mime) -> assert (Mime.detect header = mime))
    [
      ("ID3\x04\000\000\000\000\000\000", "audio/mpeg");
      ("\xff\xfb\x90\x64", "audio/mpeg");
      ("RIFF\000\000\000\000WAVEfmt ", "audio/wav");
      ("\x1a\x45\xdf\xa3\x9f\x42\x86\x81\x01\x42\x82\x84webm", "video/webm");
      ( "\x1a\x45\xdf\xa3\xa3\x42\x86\x81\x01\x42\x82\x88matroska",
        "video/x-matroska" );
      ("OggS\000\x02", "audio/ogg");
      ("fLaC\000\000\000\x22", "audio/flac");
      ("\xff\xf1\x50\x80", "audio/aac");
      ("FORM\000\000\000\000AIFFCOMM", "audio/aiff");
    ];
  (* "tells ISO-BMFF brands apart" *)
  List.iter
    (fun (hex, mime) -> assert (Mime.detect (bytes_of_hex hex) = mime))
    [
      ("000000206674797061766966000000004d695072617669666d6961666d696631", "image/avif");
      ("000000186674797061766973000000006d73663161766973", "image/avif");
      ("00000018667479706d69663100000000617669666d69663100000000", "image/avif");
      ("000000246674797068656963000000006d6966314d6950726d6961664d694842", "image/heic");
      ("00000018667479706d69663100000000686569636d69663100000000", "image/heic");
      ("000000206674797069736f6d0000020069736f6d69736f32617663316d703431", "video/mp4");
      ("00000014667479707174202000000200717420200000000877696465", "video/quicktime");
      ("0000001c667479704d344120000002004d34412069736f6d69736f3200000008", "audio/mp4");
    ];
  (* essence / isValidBase64 / detectMediaFromBase64 / isTextual,
     from the same module *)
  assert (Mime.essence "Application/PDF; name=a.pdf" = "application/pdf");
  assert (Mime.essence " text/plain " = "text/plain");
  assert (Mime.is_valid_base64 "QUJD");
  assert (Mime.is_valid_base64 "QUJD\nREVG");
  assert (Mime.is_valid_base64 "QQ==");
  assert (not (Mime.is_valid_base64 ""));
  assert (not (Mime.is_valid_base64 "Q"));
  assert (not (Mime.is_valid_base64 "QUJD!"));
  assert (not (Mime.is_valid_base64 "QQ="));
  assert (Mime.detect_media_from_base64 "iVBORw0KGgo=" = Some "image/png");
  assert (Mime.detect_media_from_base64 "aGVsbG8=" = None);
  assert (Mime.detect_media_from_base64 "QQ" = None);
  assert (Mime.is_textual "");
  assert (Mime.is_textual "text/markdown");
  assert (Mime.is_textual "application/vnd.api+json");
  assert (Mime.is_textual "application/atom+xml");
  assert (not (Mime.is_textual "image/png"));
  assert (List.mem "video/webm" Mime.audio_video);
  assert (not (List.mem "video/x-matroska" Mime.audio_video))

(* ---------- oauth-page.test.ts: OauthCallbackPage ---------- *)

let () =
  (* "renders a neutral page when sign-in is cancelled" *)
  let html = Oauth_page.cancelled ~provider:"Poe" () in
  assert (contains html "Authorization cancelled");
  assert (contains html "You didn't connect OpenCode to Poe.");
  assert (contains html "data-status=\"cancelled\"");
  assert (not (contains html "Authorization failed"));
  assert (not (contains html "<script>"));
  (* "escapes bootstrap options embedded in the inline script" *)
  let html =
    Oauth_page.bootstrap
      ~provider:"xAI</script><script>alert(\"provider\")</script>"
      ~token_path:"/token</script><script>alert(\"path\")</script>"
      ()
  in
  assert (count_occurrences html "</script>" = 1);
  assert
    (contains html
       "xAI\\u003c/script>\\u003cscript>alert(\\\"provider\\\")\\u003c/script>");
  assert
    (contains html
       "/token\\u003c/script>\\u003cscript>alert(\\\"path\\\")\\u003c/script>")

(* ---------- flag.test.ts: Flag.resolve ---------- *)

let document experimental =
  Config_load.Document
    {
      path = None;
      info =
        {
          Config.empty with
          extra =
            (match experimental with
             | None -> []
             | Some fields -> [ ("experimental", Json.Object fields) ]);
        };
    }

let resolve ?overrides ~channel entries =
  Server_seed.resolve_flags
    ~getenv:(function "OPENCODE_FLAGS" -> overrides | _ -> None)
    ~channel entries

let flag_state flags key =
  let state = List.assoc key flags in
  (state.Server_seed.enabled, state.Server_seed.source)

(* Build defaults and both wildcards leave opt-in flags off. *)
let every state local =
  List.map
    (fun key ->
      if
        List.mem key
          [ "todo"; "codemode_wait"; "env_secrets"; "model_speeds";
            "idle_compaction" ]
      then (key, (false, "default"))
      else if key = "opencode_api" then (key, local)
      else (key, state))
    Server_seed.flag_registry

let assert_flags flags expected =
  List.iter
    (fun (key, state) -> assert (flag_state flags key = state))
    expected

let () =
  (* "applies %s build defaults" *)
  List.iter
    (fun (channel, enabled) ->
      assert_flags
        (resolve ~channel [])
        (every (enabled, "default") (enabled, "default")))
    [ ("local", true); ("dev", true); ("latest", false); ("unknown", false) ];
  (* opt-in only *)
  List.iter
    (fun key ->
      assert (
        flag_state (resolve ~channel:"dev" ~overrides:"all" []) key
        = (false, "default"));
      assert (
        flag_state (resolve ~channel:"latest" ~overrides:key []) key
        = (true, "env"));
      assert (
        flag_state
          (resolve ~channel:"latest" [ document (Some [ (key, Json.Bool true) ]) ])
          key
        = (true, "config")))
    [ "todo"; "codemode_wait"; "env_secrets"; "model_speeds"; "idle_compaction" ];
  (* "opencode_api defaults to on in local and dev builds and stays
     unavailable in releases" *)
  let resolve_api channel overrides experimental =
    flag_state
      (resolve ~channel ?overrides
         (match experimental with
          | None -> []
          | Some value ->
              [ document (Some [ ("opencode_api", Json.Bool value) ]) ]))
      "opencode_api"
  in
  assert (resolve_api "local" None None = (true, "default"));
  assert (resolve_api "dev" None None = (true, "default"));
  assert (resolve_api "dev" (Some "all") None = (true, "env"));
  assert (resolve_api "dev" (Some "-opencode_api") None = (false, "env"));
  assert (resolve_api "dev" None (Some false) = (false, "config"));
  List.iter
    (fun channel ->
      assert (resolve_api channel None None = (false, "default"));
      assert (resolve_api channel (Some "opencode_api") None = (false, "default"));
      assert (resolve_api channel None (Some true) = (false, "default")))
    [ "beta"; "latest"; "my-branch"; "unknown" ];
  (* regular flags follow overrides and wildcards *)
  List.iter
    (fun key ->
      assert (flag_state (resolve ~channel:"local" []) key = (true, "default"));
      assert (flag_state (resolve ~channel:"dev" []) key = (true, "default"));
      assert (flag_state (resolve ~channel:"latest" []) key = (false, "default"));
      assert (
        flag_state (resolve ~channel:"latest" ~overrides:key []) key
        = (true, "env"));
      assert (
        flag_state
          (resolve ~channel:"latest" [ document (Some [ (key, Json.Bool true) ]) ])
          key
        = (true, "config"));
      assert (
        flag_state
          (resolve ~channel:"dev" [ document (Some [ (key, Json.Bool false) ]) ])
          key
        = (false, "config"));
      assert (
        flag_state (resolve ~channel:"dev" ~overrides:("-" ^ key) []) key
        = (false, "env"));
      assert (
        flag_state
          (resolve ~channel:"latest" ~overrides:"all"
             [ document (Some [ (key, Json.Bool false) ]) ])
          key
        = (true, "env"));
      assert (
        flag_state
          (resolve ~channel:"latest"
             [ document (Some [ ("all_flags", Json.Bool true) ]) ])
          key
        = (true, "config")))
    [ "full_codemode"; "codemode_repl"; "sqlite_fts"; "mcp_apps"; "subagent_join" ];
  (* "config overrides the default and OPENCODE_FLAGS overrides config" *)
  let flags =
    resolve ~channel:"dev" ~overrides:" media_blob , -full_codemode,unknown_flag"
      [
        document
          (Some
             [ ("full_codemode", Json.Bool true); ("machines", Json.Bool false) ]);
      ]
  in
  assert (flag_state flags "full_codemode" = (false, "env"));
  assert (flag_state flags "machines" = (false, "config"));
  assert (flag_state flags "media_blob" = (true, "env"));
  assert (flag_state flags "artifacts" = (true, "default"));
  (* "reads experimental from the highest-priority document that
     sets it, as before" *)
  let flags =
    resolve ~channel:"latest"
      [
        document (Some [ ("full_codemode", Json.Bool true) ]);
        document (Some [ ("subagent_depth", Json.Number "2") ]);
        document None;
      ]
  in
  assert (flag_state flags "full_codemode" = (false, "default"));
  (* "OPENCODE_FLAGS=all turns every flag on, and a -key in the same
     list still wins" *)
  let entries = [ document (Some [ ("media_blob", Json.Bool false) ]) ] in
  assert_flags
    (resolve ~channel:"latest" ~overrides:"all" entries)
    (every (true, "env") (false, "default"));
  assert_flags
    (resolve ~channel:"latest" ~overrides:" -media_blob , all, " [])
    (List.map
       (fun (key, state) ->
         if key = "media_blob" then (key, (false, "env")) else (key, state))
       (every (true, "env") (false, "default")));
  assert_flags
    (resolve ~channel:"latest" ~overrides:"-all" entries)
    (List.map
       (fun key -> (key, flag_state (resolve ~channel:"latest" entries) key))
       Server_seed.flag_registry);
  (* "experimental.all_flags turns every flag on below OPENCODE_FLAGS
     and below a per-flag setting" *)
  assert_flags
    (resolve ~channel:"latest" ~overrides:"-artifacts"
       [
         document
           (Some
              [ ("all_flags", Json.Bool true); ("media_blob", Json.Bool false) ]);
       ])
    (List.map
       (fun (key, state) ->
         if key = "media_blob" then (key, (false, "config"))
         else if key = "artifacts" then (key, (false, "env"))
         else (key, state))
       (every (true, "config") (false, "default")));
  (* "experimental.all_flags: false is not a kill switch, and
     all_flags in OPENCODE_FLAGS does nothing" *)
  assert_flags
    (resolve ~channel:"dev"
       [ document (Some [ ("all_flags", Json.Bool false) ]) ])
    (every (true, "default") (true, "default"));
  assert_flags
    (resolve ~channel:"latest" ~overrides:"all_flags" [])
    (List.map
       (fun key -> (key, flag_state (resolve ~channel:"latest" []) key))
       Server_seed.flag_registry);
  (* "a global all_flags survives a project experimental block, and
     a project all_flags: false stops it" *)
  let global = document (Some [ ("all_flags", Json.Bool true) ]) in
  assert_flags
    (resolve ~channel:"latest"
       [
         global;
         document
           (Some
              [
                ("subagent_depth", Json.Number "2");
                ("full_codemode", Json.Bool false);
              ]);
       ])
    (List.map
       (fun (key, state) ->
         if key = "full_codemode" then (key, (false, "config"))
         else (key, state))
       (every (true, "config") (false, "default")));
  assert_flags
    (resolve ~channel:"latest"
       [ global; document (Some [ ("all_flags", Json.Bool false) ]) ])
    (every (false, "default") (false, "default"))

(* ---------- model.test.ts: Model.parse ---------- *)

let () =
  List.iter
    (fun (input, provider_id, model_id) ->
      assert (Model_ref.parse_model input = (provider_id, model_id)))
    [
      ("vendor/model", "vendor", "model");
      ("vendor/team/model", "vendor", "team/model");
      ("vendor", "vendor", "");
    ]

(* ---------- media-limit.test.ts ---------- *)

let () =
  (* "extracts media kind and numeric cap across provider wordings" *)
  let cases =
    [
      ( "Invalid data for image - reason too many images in request (max 32)",
        [ Media_limit.Image ], Some 32 );
      ("Too many images in request: 35 > 30", [ Image ], Some 30);
      ( "[invalid_request_error] request contains 52 images, exceeding the \
         maximum of 50 allowed per request",
        [ Image ], Some 50 );
      ( "Total number of images exceeds the maximum allowed of 20.",
        [ Image ], Some 20 );
      ( "too many images: maximum allowed for model gemini-4-neon is 10, got 12",
        [ Image ], Some 10 );
      ("At most 8 image(s) may be provided in one prompt.", [ Image ], Some 8);
      ( "[invalid_parameter] Image count exceeds limit: 101 (max: 100)",
        [ Image ], Some 100 );
      ( "Exceeded maximum number of images (50) allowed in the request.",
        [ Image ], Some 50 );
      ( ".messages[24]: Too many images: max 600 images per request, got 601",
        [ Image ], Some 600 );
      ( "The request failed because the number of the input image (54) exceeds \
         the limit (50).",
        [ Image ], Some 50 );
      ( "This turn adds 111 images; this model takes at most 4 new images per \
         turn.",
        [ Image ], Some 4 );
      ("At most 8 images per request (MAX_IMAGES).", [ Image ], Some 8);
      ("Too many PDFs in request: 6 > 3", [ Pdf ], Some 3);
      ( "[too_many_videos] A request may include one video, earlier messages \
         included.",
        [ Video ], Some 1 );
      ( "Too much media: 0 document pages + 102 images > 100",
        [ Pdf; Image ], Some 100 );
      ("too many images and documents: 104 + 1 > 100", [ Pdf; Image ], Some 100);
      ("Too many images in request. Max is 10.", [ Image ], Some 10);
      ("Too many images<h1>413</h1>", [ Image ], None);
      ("Request contains too many images", [ Image ], None);
      ("too much media", [ Image; Pdf; Video; Audio ], None);
    ]
  in
  List.iter
    (fun (message, kinds, max) ->
      assert (Media_limit.parse_media_count_limit message = (kinds, max)))
    cases;
  (* "applies count hysteresis so following turns keep a stable
     trimmed prefix" *)
  let img n =
    {
      Media_limit.role = "user";
      content =
        [
          Media_limit.Media
            {
              mime = "image/png";
              name = Some (string_of_int n ^ ".png");
              source = Media_limit.Base64 "AAAA";
            };
        ];
    }
  in
  let removed messages =
    List.length
      (List.filter
         (fun message ->
           match message.Media_limit.content with
           | [ Media_limit.Text _ ] -> true
           | _ -> false)
         messages)
  in
  let overrides =
    Some
      {
        Media_limit.counts =
          [ (Media_limit.Image, { Media_limit.trigger = 4; target = 3 }) ];
        total_bytes = None;
      }
  in
  let five = List.init 5 img in
  assert (removed (Media_limit.bound_media five overrides) = 2);
  assert (
    (fst (Media_limit.measure_media (Media_limit.bound_media five overrides)))
      .image
    = 3);
  (* Adding a 6th image leaves 4 retained (<= trigger 4), so the
     removed prefix does not move. *)
  let six = List.init 6 img in
  assert (removed (Media_limit.bound_media six overrides) = 2);
  assert (
    (fst (Media_limit.measure_media (Media_limit.bound_media six overrides)))
      .image
    = 4);
  (* A 7th image crosses trigger 4 and trims down to target 3. *)
  let seven = List.init 7 img in
  assert (removed (Media_limit.bound_media seven overrides) = 4);
  assert (
    (fst (Media_limit.measure_media (Media_limit.bound_media seven overrides)))
      .image
    = 3);
  (* "remote images count toward image limits but not inline byte
     limits" *)
  let media_message source =
    {
      Media_limit.role = "user";
      content =
        [
          Media_limit.Media { mime = "image/png"; name = None; source };
        ];
    }
  in
  let url = media_message Media_limit.Remote in
  let ref_ = media_message Media_limit.Remote in
  let first = media_message (Media_limit.Base64 "AAAA") in
  let last = media_message (Media_limit.Base64 "BBBB") in
  let messages = [ url; ref_; first; last ] in
  let is_text message =
    match message.Media_limit.content with
    | [ Media_limit.Text _ ] -> true
    | _ -> false
  in
  let bytes =
    Media_limit.bound_media messages
      (Some
         {
           Media_limit.counts = [];
           total_bytes = Some { Media_limit.trigger = 7; target = 4 };
         })
  in
  assert (List.nth bytes 0 = url);
  assert (List.nth bytes 1 = ref_);
  assert (is_text (List.nth bytes 2));
  assert (List.nth bytes 3 = last);
  let count =
    Media_limit.bound_media messages
      (Some
         {
           Media_limit.counts =
             [ (Media_limit.Image, { Media_limit.trigger = 3; target = 2 }) ];
           total_bytes = None;
         })
  in
  assert (is_text (List.nth count 0));
  assert (is_text (List.nth count 1));
  assert (List.nth count 2 = first && List.nth count 3 = last);
  (* "totalBytes drops a single oversized file while keeping a
     smaller follow-up file" *)
  let file_message ~mime ~name data =
    {
      Media_limit.role = "user";
      content =
        [
          Media_limit.Media
            { mime; name = Some name; source = Media_limit.Base64 data };
        ];
    }
  in
  let huge =
    file_message ~mime:"application/pdf" ~name:"big.pdf" (String.make 1000 'a')
  in
  let small =
    file_message ~mime:"image/png" ~name:"small.png" (String.make 100 'a')
  in
  let overrides =
    Some
      {
        Media_limit.counts = [];
        total_bytes = Some { Media_limit.trigger = 999; target = 499 };
      }
  in
  let first = Media_limit.bound_media [ huge ] overrides in
  assert (snd (Media_limit.measure_media first) = 0);
  (match (List.hd first).content with
   | [ Media_limit.Text text ] -> assert (contains text "PDF was removed")
   | _ -> assert false);
  let second = Media_limit.bound_media [ huge; small ] overrides in
  assert (is_text (List.nth second 0));
  assert (List.nth second 1 = small);
  assert (snd (Media_limit.measure_media second) = 100);
  (* "shares explicit request caps across the route, while keeping
     unnumbered halving and per-turn caps per session" *)
  let service = Media_limit.make_service () in
  let route =
    Media_limit.route_key ~provider_id:"gateway" ~model_id:"vision"
      ~base_url:(Some "https://gateway.test/v1")
  in
  let other_route =
    Media_limit.route_key ~provider_id:"other" ~model_id:"vision-2"
      ~base_url:(Some "https://other.test/v1")
  in
  let sent image = { Media_limit.zero_counts with image } in
  let image_window session_id route =
    match Media_limit.bounds service ~session_id ~route with
    | None -> None
    | Some bounds -> List.assoc_opt Media_limit.Image bounds.counts
  in
  let window trigger target = Some { Media_limit.trigger; target } in
  (* Unnumbered rejection halves only for s1 and clears on
     compaction. *)
  assert (
    Media_limit.record_count_failure service ~session_id:"ses_media_1" ~route
      ~message:"Request contains too many images" ~sent:(sent 10));
  assert (image_window "ses_media_1" route = window 5 3);
  assert (Media_limit.bounds service ~session_id:"ses_media_2" ~route = None);
  (* Explicit per-turn cap also stays scoped to s1. *)
  assert (
    Media_limit.record_count_failure service ~session_id:"ses_media_1" ~route
      ~message:"this model takes at most 4 new images per turn" ~sent:(sent 5));
  assert (image_window "ses_media_1" route = window 4 3);
  assert (Media_limit.bounds service ~session_id:"ses_media_2" ~route = None);
  Media_limit.clear_session service "ses_media_1";
  assert (Media_limit.bounds service ~session_id:"ses_media_1" ~route = None);
  (* Explicit per-message cap stays scoped to (session, route) and
     does not leak across models. *)
  assert (
    Media_limit.record_count_failure service ~session_id:"ses_media_1" ~route
      ~message:"at most 2 images per message" ~sent:(sent 3));
  assert (image_window "ses_media_1" route = window 2 1);
  assert (
    Media_limit.bounds service ~session_id:"ses_media_1" ~route:other_route
    = None);
  Media_limit.clear_session service "ses_media_1";
  (* Explicit per-request cap is shared across both sessions on the
     route; an in-flight second session that sent 33 images retries
     against 32 instead of double-halving to 16. *)
  assert (
    Media_limit.record_count_failure service ~session_id:"ses_media_1" ~route
      ~message:"too many images in request (max 32)" ~sent:(sent 33));
  assert (
    Media_limit.record_count_failure service ~session_id:"ses_media_2" ~route
      ~message:"too many images in request (max 32)" ~sent:(sent 33));
  assert (image_window "ses_media_2" route = window 32 24);
  Media_limit.clear_session service "ses_media_1";
  assert (image_window "ses_media_1" route = window 32 24);
  (* Session payload byte caps are also scoped per route so
     switching models clears them immediately. *)
  assert (
    Media_limit.record_payload_failure service ~session_id:"ses_media_1" ~route
      ~sent_bytes:1000);
  assert (
    (match Media_limit.bounds service ~session_id:"ses_media_1" ~route with
     | Some bounds -> bounds.total_bytes
     | None -> None)
    = window 999 499);
  assert (
    Media_limit.bounds service ~session_id:"ses_media_1" ~route:other_route
    = None)

let () = print_endline "test_ut_core2 ok"
