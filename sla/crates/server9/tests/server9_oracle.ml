(* Differential oracle for server9: runs the real
   lib/server9.ml (+ lib/json.ml) over scripted follow/queue
   scenarios, header strings and HTML samples. The wait_idle
   blocking case uses a real waiter thread: it can only wake
   through the Condition.broadcast in follow_dequeue's empty
   branch, so the blocked/woke observations are deterministic. *)

let line label value = Printf.printf "%s=%s\n%!" label value
let b2s b = if b then "true" else "false"

let ev_s (e : Server9.follow_event) =
  e.ev_type ^ "|" ^ string_of_int e.ev_seq ^ "|" ^ Json.to_string e.ev_data

let ev_opt_s = function None -> "none" | Some e -> ev_s e

let unchecked_s f = String.concat "," (Server9.unchecked_ids f)

let seq_s = function None -> "none" | Some n -> string_of_int n

let mk_event ev_type ev_data ev_seq : Server9.follow_event =
  { Server9.ev_type; ev_data; ev_seq }

let () =
  line "r01" (string_of_int Server9.retry_after_ms);
  (* --- follow queue basics --- *)
  let f = Server9.make_follow () in
  line "q01" (string_of_int (Server9.follow_pending_length f));
  line "q02" (ev_opt_s (Server9.follow_peek f));
  line "q03" (ev_opt_s (Server9.follow_dequeue f));
  line "q04" (b2s f.Server9.draining);
  let e1 = mk_event "tick" (Json.Object [ ("n", Json.Number "1") ]) 10 in
  let e2 =
    mk_event "tock"
      (Json.Array [ Json.Number "1"; Json.String "x"; Json.Bool true; Json.Null ])
      11
  in
  let e3 = mk_event "tick" (Json.String "s\"q\n\\\001\127\195\169") 12 in
  line "q05" (b2s (Server9.follow_enqueue f e1));
  line "q06" (b2s (Server9.follow_enqueue f e2));
  line "q07" (string_of_int (Server9.follow_pending_length f));
  line "q08" (ev_opt_s (Server9.follow_peek f));
  line "q09" (b2s (Server9.follow_enqueue f e3));
  line "q10" (string_of_int (Server9.follow_pending_length f));
  line "q11" (ev_opt_s (Server9.follow_dequeue f));
  line "q12" (ev_opt_s (Server9.follow_dequeue f));
  line "q13" (ev_opt_s (Server9.follow_peek f));
  line "q14" (string_of_int (Server9.follow_pending_length f));
  (* drop_head with a fresh, equal-valued record: physical
     inequality keeps the head *)
  let e3_copy = mk_event "tick" (Json.String "s\"q\n\\\001\127\195\169") 12 in
  Server9.follow_drop_head f e3_copy;
  line "q15" (string_of_int (Server9.follow_pending_length f));
  line "q16" (ev_opt_s (Server9.follow_peek f));
  (* drop_head with the peeked (identical) record drops it *)
  (match Server9.follow_peek f with
   | Some head -> Server9.follow_drop_head f head
   | None -> ());
  line "q17" (string_of_int (Server9.follow_pending_length f));
  line "q18" (ev_opt_s (Server9.follow_dequeue f));
  line "q19" (b2s f.Server9.draining);
  let e4 = mk_event "empty-obj" (Json.Object []) 13 in
  let e5 = mk_event "empty-arr" (Json.Array []) 14 in
  let e6 =
    mk_event "dup"
      (Json.Object [ ("a", Json.Number "1.50e+3"); ("a", Json.String "") ])
      15
  in
  line "q20" (b2s (Server9.follow_enqueue f e4));
  line "q21" (b2s (Server9.follow_enqueue f e5));
  line "q22" (b2s (Server9.follow_enqueue f e6));
  line "q23" (string_of_int (Server9.follow_pending_length f));
  Server9.follow_clear f;
  line "q24" (string_of_int (Server9.follow_pending_length f));
  line "q25" (ev_opt_s (Server9.follow_dequeue f));
  line "q26" (b2s f.Server9.draining);
  line "q27" (ev_opt_s (Server9.follow_peek f));
  (* clear on an already-empty queue *)
  Server9.follow_clear f;
  line "q28" (string_of_int (Server9.follow_pending_length f));
  (* --- wait_idle --- *)
  let wf = Server9.make_follow () in
  Server9.follow_wait_idle wf;
  line "wi01" "returned";
  let e7 = mk_event "wait" (Json.String "") 20 in
  ignore (Server9.follow_enqueue wf e7);
  let woke = ref false in
  let waiter =
    Thread.create
      (fun () ->
        Server9.follow_wait_idle wf;
        woke := true)
      ()
  in
  Thread.delay 0.05;
  line "wi02" (if !woke then "woke" else "blocked");
  line "wi03" (ev_opt_s (Server9.follow_dequeue wf));
  Thread.delay 0.05;
  line "wi04" (if !woke then "woke" else "blocked");
  line "wi05" (ev_opt_s (Server9.follow_dequeue wf));
  Thread.join waiter;
  line "wi06" (if !woke then "woke" else "blocked");
  (* --- unchecked / reindex / catch_up --- *)
  let uf = Server9.make_follow () in
  line "u01" (seq_s (Server9.follow_seq uf));
  line "u02" (b2s (Server9.catch_up_needed uf ~latest:5));
  Server9.set_follow_seq uf 5;
  line "u03" (seq_s (Server9.follow_seq uf));
  line "u04" (b2s (Server9.catch_up_needed uf ~latest:5));
  line "u05" (b2s (Server9.catch_up_needed uf ~latest:6));
  line "u06" (b2s (Server9.catch_up_needed uf ~latest:4));
  line "u07" (b2s (Server9.catch_up_needed uf ~latest:(-3)));
  Server9.reindex_result uf ~message_ids:[ "a"; "b"; "c" ] ~unchecked:[ "b"; "c" ];
  line "u08" (unchecked_s uf);
  line "u09" (b2s (Server9.catch_up_needed uf ~latest:5));
  Server9.reindex_result uf ~message_ids:[ "b"; "d" ] ~unchecked:[ "d" ];
  line "u10" (unchecked_s uf);
  Server9.reindex_result uf ~message_ids:[ "d"; "d"; "e" ] ~unchecked:[ "d"; "e" ];
  line "u11" (unchecked_s uf);
  uf.Server9.unchecked <- [ "x"; "x"; "y" ];
  Server9.reindex_result uf ~message_ids:[ "x" ] ~unchecked:[];
  line "u12" (unchecked_s uf);
  Server9.reindex_result uf ~message_ids:[] ~unchecked:[ "z" ];
  line "u13" (unchecked_s uf);
  Server9.reindex_result uf ~message_ids:[ "z" ] ~unchecked:[ "z"; "z" ];
  line "u14" (unchecked_s uf);
  Server9.reindex_result uf ~message_ids:[ "y"; "z" ] ~unchecked:[];
  line "u15" (unchecked_s uf);
  Server9.set_follow_seq uf 5;
  line "u16" (b2s (Server9.catch_up_needed uf ~latest:5));
  (* --- back_off / retry_due --- *)
  let bf = Server9.make_follow () in
  line "b01" (string_of_int bf.Server9.retry_at);
  Server9.reindex_result bf ~message_ids:[ "m" ] ~unchecked:[ "m" ];
  line "b02" (b2s (Server9.retry_due bf ~now_ms:(-1)));
  line "b03" (b2s (Server9.retry_due bf ~now_ms:0));
  Server9.back_off bf ~environment_ready:true ~unchecked_count:2 ~now_ms:1000;
  line "b04" (string_of_int bf.Server9.retry_at);
  line "b05" (b2s (Server9.retry_due bf ~now_ms:30999));
  line "b06" (b2s (Server9.retry_due bf ~now_ms:31000));
  line "b07" (b2s (Server9.retry_due bf ~now_ms:31001));
  Server9.back_off bf ~environment_ready:false ~unchecked_count:2 ~now_ms:5000;
  line "b08" (string_of_int bf.Server9.retry_at);
  Server9.back_off bf ~environment_ready:true ~unchecked_count:0 ~now_ms:6000;
  line "b09" (string_of_int bf.Server9.retry_at);
  Server9.back_off bf ~environment_ready:true ~unchecked_count:(-1) ~now_ms:6000;
  line "b10" (string_of_int bf.Server9.retry_at);
  Server9.back_off bf ~environment_ready:true ~unchecked_count:1 ~now_ms:100000;
  line "b11" (string_of_int bf.Server9.retry_at);
  line "b12" (b2s (Server9.retry_due bf ~now_ms:129999));
  line "b13" (b2s (Server9.retry_due bf ~now_ms:130000));
  Server9.back_off bf ~environment_ready:true ~unchecked_count:3
    ~now_ms:(max_int - 30000);
  line "b14" (string_of_int bf.Server9.retry_at);
  Server9.reindex_result bf ~message_ids:[ "m" ] ~unchecked:[];
  line "b15" (b2s (Server9.retry_due bf ~now_ms:max_int));
  (* --- race guard --- *)
  let g = Server9.make_guard () in
  line "g01" (string_of_int (Server9.guard_generation g));
  line "g02" (b2s (Server9.guard_leading g));
  line "g03" (b2s (Server9.may_run g 0));
  line "g04" (string_of_int (Server9.promote g));
  line "g05" (string_of_int (Server9.guard_generation g));
  line "g06" (b2s (Server9.guard_leading g));
  line "g07" (b2s (Server9.may_run g 1));
  line "g08" (b2s (Server9.may_run g 0));
  line "g09" (b2s (Server9.may_run g 2));
  line "g10" (b2s (Server9.may_run g (-1)));
  line "g11" (string_of_int (Server9.promote g));
  line "g12" (b2s (Server9.may_run g 1));
  line "g13" (b2s (Server9.may_run g 2));
  Server9.demote g;
  line "g14" (string_of_int (Server9.guard_generation g));
  line "g15" (b2s (Server9.guard_leading g));
  line "g16" (b2s (Server9.may_run g 3));
  line "g17" (b2s (Server9.may_run g 2));
  line "g18" (string_of_int (Server9.promote g));
  line "g19" (b2s (Server9.may_run g 4));
  Server9.demote g;
  Server9.demote g;
  line "g20" (string_of_int (Server9.guard_generation g));
  line "g21" (string_of_int (Server9.promote g));
  line "g22" (b2s (Server9.may_run g 7));
  line "g23" (b2s (Server9.may_run g 6));
  (* --- stats SQL --- *)
  line "s01" (Server9.stats_main_sql ~from_ms:0L ~to_ms:1000L);
  line "s02" (Server9.stats_main_sql ~from_ms:(-5L) ~to_ms:5L);
  line "s03" (Server9.stats_main_sql ~from_ms:1000L ~to_ms:0L);
  line "s04" (Server9.stats_main_sql ~from_ms:Int64.max_int ~to_ms:Int64.min_int);
  line "s05" (Server9.stats_main_sql ~from_ms:1700000000000L ~to_ms:1700003600000L);
  (* --- web asset routing --- *)
  let wa_paths =
    [
      "/assets/app.js"; "assets/app.js"; "/app.js"; "app.js"; "/index.html";
      "/"; ""; "//assets/x"; "/_assets/"; "/_assets"; "/fonts"; "/fonts/";
      "/THIRD_PARTY_NOTICES.md"; "/third_party_notices.md"; "/LICENSE";
      "/license"; "/sw.js"; "/sw.jsx"; "/assets"; "/i18n/en.json";
      "/spell/en.dic"; "/math/x"; "/sounds/a.mp3"; "/snippets/"; "/icons";
      "/favicon.ico"; "/manifest.webmanifest"; "/x/manifest.webmanifest";
      "/assets2/x"; "assets"; "/a/b/c"; "/warm.js"; "/boot.js";
      "/highlights.wasm"; "/app_bg.wasm"; "/mermaid.wasm"; "/spell.wasm";
      "/themes.json"; "/app_bg.wasm/extra"; "/assets/"; "/spell/";
      "/spell.wasm/"; "/LICENSE/x";
    ]
  in
  List.iteri
    (fun i p ->
      line (Printf.sprintf "wa%02d" (i + 1)) (b2s (Server9.is_web_asset p)))
    wa_paths;
  let sp_paths =
    [ "assets/x"; "/assets/x"; "app.js"; "/app.js"; "_assets/a"; "LICENSE"; "" ]
  in
  List.iteri
    (fun i p ->
      line
        (Printf.sprintf "sp%02d" (i + 1))
        (b2s (Server9.is_static_asset_path p)))
    sp_paths;
  (* --- content type --- *)
  let ct_paths =
    [
      "x.svg.body"; "x.SVG.BODY"; "x.body"; "x.dic"; "x.aff"; "x.html"; "x.htm";
      "x.js"; "x.mjs"; "x.css"; "x.json"; "x.map"; "x.webmanifest"; "x.wasm";
      "x.svg"; "x.png"; "x.jpg"; "x.jpeg"; "x.gif"; "x.webp"; "x.ico";
      "x.woff2"; "x.woff"; "x.ttf"; "x.md"; "x.txt"; "x.mp3"; "x.wav"; "x.mp4";
      "x.webm"; "x.opus"; "x.ogg"; "x.flac"; "x.pdf"; "x.avif"; "x.bmp";
      "x.csv"; "x.xml"; "x.otf"; "x.eot"; "xjs"; "x.JS"; ".js"; "";
      "x.json.map"; "x.map.json"; "x.svg.body.txt"; "dir/x.PNG?v=1"; "x.tar.gz";
      "x.woff2 "; "THIRD_PARTY_NOTICES.md"; "manifest.webmanifest";
      "a/b/c.min.js"; "x.dic.aff"; "x.aff.dic"; ".svg.body"; "svg.body";
    ]
  in
  List.iteri
    (fun i p ->
      line (Printf.sprintf "ct%02d" (i + 1)) (Server9.asset_content_type p))
    ct_paths;
  (* --- CSP --- *)
  line "c01" (Server9.web_csp ());
  line "c02" (Server9.web_csp ~hash:"abc+/=" ());
  line "c03" (Server9.web_csp ~hash:"" ());
  line "c04" (Server9.web_csp ~hash:"a'b" ());
  (* --- theme preload script --- *)
  let tp_cases =
    [
      "<html></html>";
      "<script id=\"oc-theme-preload-script\">var x=1;</script>";
      "<SCRIPT ID=\"OC-THEME-PRELOAD-SCRIPT\">B</SCRIPT>";
      "<script src=\"a.js\" id=\"oc-theme-preload-script\">B</script>";
      "<script id=\"oc-theme-preload-script\" src=\"a.js\">B</script>";
      "<script data-x=\"src=\" id=\"oc-theme-preload-script\">B</script>";
      "oc-theme-preload-script <script id=\"oc-theme-preload-script\">B</script>";
      "<div oc-theme-preload-script";
      "<script id=\"oc-theme-preload-script\">B";
      "<script id=\"oc-theme-preload-script\"></script>";
      "<script id=\"oc-theme-preload-script\">if(a<b){}</script>";
      "<script id=\"oc-theme-preload-script\">B</SCRIPT>";
      "<script id=\"oc-theme-preload-script\">B</scriptx>";
      "oc-theme-preload-script>B</script>";
      "<script src=\"x\" id=\"oc-theme-preload-script\">A</script><script id=\"oc-theme-preload-script\">B</script>";
      "<p>oc-theme-preload-script</p>";
      "<script id=\"oc-theme-preload-script\">var s=\"</script>\";</script>";
      "<script id='oc-theme-preload-script'>single</script>";
      "xx<script id=\"oc-theme-preload-script\">multi word body</script>yy";
      "<script id=\"oc-theme-preload-script\" >spaced</script>";
      "<script id=\"oc-theme-preload-script\">a</script >";
      "<div id=\"oc-theme-preload-script\">notscript</div>";
      "<script id=\"oc-theme-preload-script\">x</scr</script>";
      "no needle but </script> here";
      "<script id=\"oc-theme-preload-script\">B</script><script id=\"oc-theme-preload-script\">C</script>";
      "SRC=oc-theme-preload-script>B</script>";
      "<script id=\"oc-theme-preload-script\">B</script";
      "";
      "oc-theme-preload-scrip";
    ]
  in
  List.iteri
    (fun i html ->
      line
        (Printf.sprintf "tp%02d" (i + 1))
        (match Server9.theme_preload_script html with
         | None -> "none"
         | Some body -> "some:" ^ body))
    tp_cases;
  (* --- etag --- *)
  let etag_s digest_hex brotli =
    try Server9.web_etag ~digest_hex ~brotli
    with Failure msg -> "raise:" ^ msg
  in
  let sha_empty =
    "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
  in
  let sha_abc =
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  in
  let zeros64 = String.make 64 '0' in
  let et_cases =
    [
      (sha_empty, false);
      (sha_empty, true);
      (sha_abc, false);
      (sha_abc, true);
      (zeros64, false);
      (String.make 64 'f', false);
      (String.uppercase_ascii sha_abc, false);
      ("", false);
      ("", true);
      ("ab", false);
      ("abcdef", false);
      ("abcdefg", false);
      ("abcdefabcdef", false);
      ("0123456789abcdef01234567", false);
      ("0123456789abcdef0123456789abcd", false);
      ("zz" ^ String.make 62 '0', false);
      ("0g" ^ String.make 62 '0', false);
      ("1_" ^ String.make 62 '0', false);
      ("_1" ^ String.make 62 '0', false);
      ("00000g", false);
      ("ABCDEF", false);
      ("abcdef", true);
      ("0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef", false);
      ("abcde", false);
      ("abcdef12", false);
    ]
  in
  List.iteri
    (fun i (digest, brotli) ->
      line (Printf.sprintf "et%02d" (i + 1)) (etag_s digest brotli))
    et_cases;
  (* --- if-none-match --- *)
  let im_cases =
    [
      (None, "\"abc\"");
      (Some "*", "\"abc\"");
      (Some " * ", "\"abc\"");
      (Some "\"abc\"", "\"abc\"");
      (Some "\"abd\"", "\"abc\"");
      (Some "W/\"abc\"", "\"abc\"");
      (Some "\"abc\"", "W/\"abc\"");
      (Some "\"x\", \"abc\"", "\"abc\"");
      (Some "\"x\",\"y\"", "\"abc\"");
      (Some "abc", "\"abc\"");
      (Some "\"abc", "\"abc\"");
      (Some "", "\"abc\"");
      (Some "   ", "\"abc\"");
      (Some "\"ab\"c\"", "\"abc\"");
      (Some "\"abc\" ", "\"abc\"");
      (Some "*abc", "\"abc\"");
      (Some "\"*\"", "\"abc\"");
      (Some "\"a\"", "\"a\"b\"");
      (Some "W/\"abc\", \"abd\"", "\"abd\"");
      (Some "\t\"abc\"\n", "\"abc\"");
      (Some "\"ABC\"", "\"abc\"");
      (Some "w/\"abc\"", "\"abc\"");
      (Some "\"abc\"\"abd\"", "\"abd\"");
      (Some "\"\"", "\"\"");
      (Some "W/\"abc\"", "W/\"abc\"");
    ]
  in
  List.iteri
    (fun i (header, etag) ->
      line
        (Printf.sprintf "im%02d" (i + 1))
        (b2s (Server9.if_none_match_matches header etag)))
    im_cases;
  (* --- accepts-brotli --- *)
  let br_cases =
    [
      None;
      Some "";
      Some "br";
      Some "BR";
      Some " br ";
      Some "gzip";
      Some "gzip, br";
      Some "br;q=0";
      Some "br;q=0.0";
      Some "br;q=0.";
      Some "br;q=0.00";
      Some "br;q=0.5";
      Some "br;q=1";
      Some "br; q=0";
      Some "br;Q=0";
      Some "br;q=00";
      Some "br;q=";
      Some "br;q=0, gzip";
      Some "gzip;q=0, br";
      Some "br;q=0.0001";
      Some "br;foo=bar;q=0";
      Some "br ; q=0";
      Some "brx";
      Some "xbr";
      Some ",br";
      Some "br,";
      Some "br;q=0.0;q=1";
      Some "br;q=1;q=0";
      Some "br;q= 0";
      Some "br;q=0 ";
      Some "br;q=-0";
      Some "br;q=0.0.0";
      Some "deflate, gzip;q=1.0, *;q=0.5";
      Some "br;q=0.000";
      Some ";br";
      Some "br;;q=0";
    ]
  in
  List.iteri
    (fun i header ->
      line
        (Printf.sprintf "br%02d" (i + 1))
        (b2s (Server9.accepts_brotli header)))
    br_cases
