(* Differential oracle for stats_debug: runs the real
   lib/stats_debug.ml (oracle_src copy) with verbatim
   json/global_paths and the Fuzzy.locale_compare extract,
   printing one escaped line per observation. Run twice by
   the runner: TZ=Asia/Shanghai and TZ=America/New_York;
   argv.(1) is the section label. The SLA harness mirrors
   both sections with the timezone injected as SdTz data. *)

module Sd = Stats_debug

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code < 32 || code > 126 then
        Buffer.add_string buf (Printf.sprintf "\\x%02x" code)
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label (esc value)
let raw label value = Printf.printf "%s=%s\n" label value
let bool_s b = if b then "1" else "0"
let opt_s = function None -> "-" | Some s -> esc s
let fbits f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let strs xs = String.concat "," (List.map esc xs)
let lines label xs = List.iter (line label) xs

let tokens i o r cr cw : Sd.tokens =
  { input = i; output = o; reasoning = r; cache_read = cr; cache_write = cw }

let model provider id variant steps toks cost : Sd.model_usage =
  { provider_id = provider; model_id = id; variant; steps; tokens = toks; cost }

let tool name calls ok fail unfin p50 : Sd.tool_usage =
  { name; calls; succeeded = ok; failed = fail; unfinished = unfin;
    duration_p50 = p50 }

let totals c ok fail unfin : Sd.tool_totals =
  { t_calls = c; t_succeeded = ok; t_failed = fail; t_unfinished = unfin }

let activity_rows =
  [ ("2025-05-20", 3); ("2025-05-21", 0); ("2025-05-27", 9);
    ("2025-06-02", 1); ("2025-06-03", 9); ("2025-06-10", 40);
    ("2025-06-14", 2); ("2025-06-15", 17); ("2025-06-15", 99) ]

let stats_full : Sd.stats =
  { range_from_ms = 1747267200000.; range_to_ms = 1749988800001.;
    sessions = 12; subagents = 3; prompts = 40; steps = 231;
    tokens = tokens 1234567. 89012. 3456. 456789. 12345.;
    cost = 12.345;
    tools =
      Sd.Tools_detail
        ( totals 100 90 5 5,
          [ tool "bash" 50 45 3 2 (Some 1234.5);
            tool "read" 30 30 0 0 (Some 42.4);
            tool "edit" 20 15 2 3 None;
            tool "grep" 0 0 0 0 None ] );
    active_days = 9; streak = 4;
    activity =
      List.map (fun (date, steps) -> ({ date; steps } : Sd.activity))
        activity_rows;
    models =
      [ model "anthropic" "claude-sonnet-4" (Some "high") 100
          (tokens 1000000. 50000. 3000. 400000. 10000.) 10.5;
        model "openai" "gpt-5" None 80
          (tokens 200000. 30000. 400. 50000. 2000.) 1.845;
        model "local" "tiny" None 51 (tokens 36567. 9012. 56. 6789. 345.) 0. ] }

let stats_empty : Sd.stats =
  { stats_full with sessions = 0; subagents = 0; prompts = 0; steps = 0;
                    tools = Sd.Tools_none; activity = []; models = [] }

let render label stats ~label_text ~scope ~models ~tools ~cost ~limit
    ~color ~width ~colorfgbg =
  line label
    (Sd.render_stats stats
       { label = label_text; scope; show_models = models;
         show_tools = tools; show_cost = cost; limit; color; width;
         colorfgbg })

let tz_cases () =
  let now_cases =
    [ 1749988800000.; 1741532400000.; 1762084800000.; 1767227400000.;
      1709247600000. ]
  in
  let opt_variants =
    [ Sd.default_stats_options;
      { Sd.default_stats_options with all = true };
      { Sd.default_stats_options with days = Some 0 };
      { Sd.default_stats_options with days = Some 1 };
      { Sd.default_stats_options with days = Some 2 };
      { Sd.default_stats_options with days = Some 30 };
      { Sd.default_stats_options with days = Some 365 };
      { Sd.default_stats_options with year = Some 2024 };
      { Sd.default_stats_options with year = Some 2025 };
      { Sd.default_stats_options with year = Some 2027 } ]
  in
  List.iter
    (fun now ->
      List.iter
        (fun o ->
          let r = Sd.stats_range ~now_ms:now o in
          raw "range"
            (String.concat "|"
               [ fbits now;
                 (match r.from_ms with None -> "-" | Some f -> fbits f);
                 fbits r.to_ms; esc r.label ]))
        opt_variants)
    now_cases;
  (* activity calendar under this tz *)
  let cal_cases =
    [ (1747267200000., 1749988800001., 80);
      (1747267200000., 1749988800001., 8);
      (1747267200000., 1749988800001., 1);
      (1747267200000., 1749988800001., 0);
      (1749988800000., 1747267200000., 80);
      (1735689600000., 1767225600000., 200);
      (1741532400000., 1741618800000., 80) ]
  in
  List.iter
    (fun (from_ms, to_ms, max_weeks) ->
      let cal =
        Sd.activity_calendar ~activity:stats_full.activity ~from_ms ~to_ms
          ~max_weeks
      in
      raw "calendar"
        (String.concat "|"
           [ bool_s cal.clipped;
             String.concat ";"
               (List.map
                  (fun w -> String.concat "," (List.map string_of_int w))
                  cal.weeks);
             String.concat ";"
               (List.map (fun (l, s) -> l ^ ":" ^ string_of_int s)
                  cal.months) ]))
    cal_cases;
  render "render_summary" stats_full ~label_text:"last 30 days"
    ~scope:"all projects" ~models:false ~tools:false ~cost:false
    ~limit:5 ~color:false ~width:80 ~colorfgbg:None;
  render "render_summary_color" stats_full ~label_text:"2025 so far"
    ~scope:"current project" ~models:false ~tools:false ~cost:false
    ~limit:5 ~color:true ~width:80 ~colorfgbg:(Some "15;0");
  render "render_narrow_clipped" stats_full ~label_text:"all time"
    ~scope:"selected project" ~models:false ~tools:false ~cost:false
    ~limit:5 ~color:true ~width:30 ~colorfgbg:(Some "0;15")

let () =
  let section = if Array.length Sys.argv > 1 then Sys.argv.(1) else "?" in
  raw "section" section;
  tz_cases ();
  if section <> "shanghai" then exit 0;
  (* ---- string helpers ---- *)
  List.iter (fun s -> line "trim" (Sd.trim s))
    [ "  hello  "; "\t\n\r x \r\n"; ""; "   "; "\012x\012"; "a b" ];
  List.iter (fun s -> line "trim_end" (Sd.trim_end s))
    [ "hello  \t\r"; "hello\n"; ""; "  "; "x \n " ];
  List.iter
    (fun (s, p) -> raw "starts" (bool_s (Sd.starts_with s p)))
    [ ("hello", "he"); ("hello", ""); ("he", "hello"); ("", "") ];
  List.iter
    (fun (s, p) -> raw "ends" (bool_s (Sd.ends_with s p)))
    [ ("hello", "lo"); ("hello", ""); ("lo", "hello") ];
  List.iter
    (fun (s, p) -> raw "contains" (bool_s (Sd.contains_sub s p)))
    [ ("hello", "ell"); ("hello", ""); ("hello", "z"); ("", "a") ];
  List.iter
    (fun (s, p) -> raw "contains_ci" (bool_s (Sd.contains_ci s p)))
    [ ("HeLLo", "ell"); ("abc", "D"); ("API_KEY", "api_key") ];
  List.iter
    (fun s -> raw "utf8_len" (string_of_int (Sd.utf8_len s)))
    [ ""; "abc"; "héllo"; "→→"; "\xff\xfe"; "a\xc3" ];
  List.iter
    (fun (s, n) -> line "utf8_slice" (Sd.utf8_slice s n))
    [ ("héllo", 2); ("héllo", 0); ("héllo", 99); ("abc", -1);
      ("→→→", 2) ];
  List.iter
    (fun (s, w) -> line "pad_end" (Sd.pad_end s w))
    [ ("ab", 5); ("abcde", 3); ("hé", 4); ("", 0) ];
  List.iter
    (fun (s, w) -> line "pad_start" (Sd.pad_start s w))
    [ ("ab", 5); ("abcde", 3); ("hé", 4) ];
  List.iter (fun s -> raw "split_lines" (strs (Sd.split_lines s)))
    [ "a\nb\n"; ""; "\n"; "abc" ];
  List.iter
    (fun (f, r, s) -> line "replace_all" (Sd.replace_all f r s))
    [ ("a", "bb", "banana"); ("", "x", "abc"); ("aa", "b", "aaaa");
      ("'", "'\\''", "it's") ];
  (* ---- options ---- *)
  let opt_cases =
    [ Sd.default_stats_options;
      { Sd.default_stats_options with days = Some (-1) };
      { Sd.default_stats_options with year = Some 1969 };
      { Sd.default_stats_options with year = Some 10000 };
      { Sd.default_stats_options with limit = 0 };
      { Sd.default_stats_options with days = Some 3; all = true };
      { Sd.default_stats_options with year = Some 2025; days = Some 3 };
      { Sd.default_stats_options with project = Some "" };
      { Sd.default_stats_options with project = Some "." };
      { Sd.default_stats_options with days = Some (-5); year = Some 100;
        limit = 0 } ]
  in
  List.iter
    (fun o ->
      match Sd.validate_stats_options o with
      | Ok o' ->
          raw "validate"
            (String.concat "|"
               [ "ok"; opt_s o'.project;
                 (match o'.days with None -> "-" | Some d -> string_of_int d) ])
      | Error e -> line "validate" ("error:" ^ e))
    opt_cases;
  List.iter
    (fun o -> line "tool_mode" (Sd.tool_mode_name (Sd.requested_tool_mode o)))
    [ Sd.default_stats_options;
      { Sd.default_stats_options with json = true };
      { Sd.default_stats_options with tools = true };
      { Sd.default_stats_options with full = true };
      { Sd.default_stats_options with models = true };
      { Sd.default_stats_options with cost = true };
      { Sd.default_stats_options with models = true; tools = true } ];
  List.iter (fun p -> line "scope" (Sd.stats_scope p))
    [ None; Some "."; Some "/x"; Some "" ];
  List.iter
    (fun (y, m, d) ->
      let ord = Sd.days_from_civil y m d in
      let y', m', d' = Sd.civil_from_days ord in
      raw "civil"
        (Printf.sprintf "%d|%d-%d-%d" ord y' m' d'))
    [ (1970, 1, 1); (1969, 12, 31); (2000, 2, 29); (1900, 3, 1);
      (2025, 6, 15); (1, 1, 1); (9999, 12, 31); (2024, 2, 29) ];
  List.iter
    (fun z ->
      let y, m, d = Sd.civil_from_days z in
      raw "civil_from" (Printf.sprintf "%d|%d-%d-%d" z y m d))
    [ 0; -1; -719468; 20000; -100000 ];
  (* ---- palette / formatting ---- *)
  List.iter
    (fun c ->
      let p = Sd.terminal_palette c in
      raw "palette" (p.primary ^ "|" ^ strs p.activity))
    [ None; Some "15;0"; Some "0;15"; Some "7"; Some "6.9"; Some "x";
      Some ""; Some "1;2;"; Some " 15 ; 8 "; Some "nan"; Some "inf";
      Some "-3"; Some "0x10" ];
  line "style_on" (Sd.style true "1;36" "hi");
  line "style_off" (Sd.style false "1;36" "hi");
  List.iter (fun v -> line "trim_decimal" (Sd.trim_decimal v))
    [ 1.0; 1.25; 1.05; 0.04; 0.05; 2.675; 123.45; -1.25; 0.0; -0.04 ];
  List.iter (fun v -> line "format_number" (Sd.format_number v))
    [ 0.; 1.; 12.; 999.; 999.5; 1000.; 1234.; 999499.; 999500.;
      1000000.; 1234567.; 999999999.; 1000000000.; 2500000000.;
      -5.; -1234.; 0.4; 0.5; 1e15; nan; infinity ];
  List.iter (fun v -> line "format_percent" (Sd.format_percent v))
    [ 0.; 0.125; 9.99; 10.; 99.95; 100.; 33.333; 0.004; 0.005 ];
  List.iter (fun v -> line "format_duration" (Sd.format_duration v))
    [ 0.; 0.4; 0.5; 42.4; 999.4; 999.5; 1000.; 1234.5; 59999.; 60000.;
      -5. ];
  List.iter
    (fun (s, w) -> line "truncate" (Sd.truncate s w))
    [ ("hello", 10); ("hello", 5); ("hello", 4); ("héllo", 3);
      ("hello", 1); ("hello", 0) ];
  raw "total_tokens" (fbits (Sd.total_tokens stats_full.tokens));
  raw "zero_tokens" (fbits (Sd.total_tokens Sd.zero_tokens));
  (* ---- rendering ---- *)
  render "render_empty" stats_empty ~label_text:"today"
    ~scope:"all projects" ~models:false ~tools:false ~cost:false
    ~limit:5 ~color:false ~width:80 ~colorfgbg:None;
  render "render_empty_color" stats_empty ~label_text:"today"
    ~scope:"all projects" ~models:false ~tools:false ~cost:false
    ~limit:5 ~color:true ~width:80 ~colorfgbg:None;
  render "render_cost" stats_full ~label_text:"last 30 days"
    ~scope:"all projects" ~models:false ~tools:false ~cost:true
    ~limit:5 ~color:false ~width:80 ~colorfgbg:None;
  render "render_models" stats_full ~label_text:"last 30 days"
    ~scope:"all projects" ~models:true ~tools:false ~cost:false
    ~limit:2 ~color:false ~width:80 ~colorfgbg:None;
  render "render_models_narrow" stats_full ~label_text:"last 30 days"
    ~scope:"all projects" ~models:true ~tools:false ~cost:false
    ~limit:2 ~color:false ~width:40 ~colorfgbg:None;
  render "render_models_all" stats_full ~label_text:"x" ~scope:"y"
    ~models:true ~tools:false ~cost:false ~limit:99 ~color:false
    ~width:80 ~colorfgbg:None;
  render "render_models_none" stats_empty ~label_text:"x" ~scope:"y"
    ~models:true ~tools:false ~cost:false ~limit:5 ~color:false
    ~width:80 ~colorfgbg:None;
  render "render_tools" stats_full ~label_text:"last 30 days"
    ~scope:"all projects" ~models:false ~tools:true ~cost:false
    ~limit:3 ~color:false ~width:80 ~colorfgbg:None;
  render "render_tools_narrow" stats_full ~label_text:"last 30 days"
    ~scope:"all projects" ~models:false ~tools:true ~cost:false
    ~limit:3 ~color:false ~width:40 ~colorfgbg:None;
  render "render_tools_summary" { stats_full with tools = Sd.Tools_summary (totals 10 9 1 0) }
    ~label_text:"x" ~scope:"y" ~models:false ~tools:true ~cost:false
    ~limit:5 ~color:false ~width:80 ~colorfgbg:None;
  render "render_tools_none" stats_empty ~label_text:"x" ~scope:"y"
    ~models:false ~tools:true ~cost:false ~limit:5 ~color:false
    ~width:80 ~colorfgbg:None;
  render "render_tools_empty_detail"
    { stats_full with tools = Sd.Tools_detail (totals 0 0 0 0, []) }
    ~label_text:"x" ~scope:"y" ~models:false ~tools:true ~cost:false
    ~limit:5 ~color:false ~width:80 ~colorfgbg:None;
  render "render_full" stats_full ~label_text:"last 30 days"
    ~scope:"all projects" ~models:true ~tools:true ~cost:true
    ~limit:1 ~color:true ~width:80 ~colorfgbg:(Some "0;15");
  let singular =
    { stats_full with sessions = 1; subagents = 0; prompts = 1; steps = 1;
                      tokens = tokens 1. 0. 0. 0. 0.;
                      tools = Sd.Tools_summary (totals 1 1 0 0);
                      active_days = 1; streak = 1 }
  in
  render "render_singular" singular ~label_text:"today"
    ~scope:"current project" ~models:false ~tools:false ~cost:false
    ~limit:5 ~color:false ~width:80 ~colorfgbg:None;
  let no_tools_summary =
    { stats_full with tools = Sd.Tools_summary (totals 0 0 0 3) }
  in
  render "render_no_tool_calls" no_tools_summary ~label_text:"today"
    ~scope:"all projects" ~models:false ~tools:false ~cost:false
    ~limit:5 ~color:false ~width:80 ~colorfgbg:None;
  (* ---- stats JSON ---- *)
  line "stats_output_json"
    (Sd.stats_output stats_full
       { Sd.default_stats_options with json = true }
       ~label:"x" ~color:false ~width:80 ~colorfgbg:None);
  line "stats_output_text"
    (Sd.stats_output stats_full
       { Sd.default_stats_options with full = true; limit = 2 }
       ~label:"last 30 days" ~color:false ~width:80 ~colorfgbg:None);
  let weird =
    { stats_full with
      tokens = tokens 0.1 (-0.) 1e21 123456.789 0.000012345;
      cost = 2.675;
      tools =
        Sd.Tools_detail
          ( totals 1 1 0 0, [ tool "x" 1 1 0 0 (Some 0.000099999) ] ) }
  in
  line "stats_json_weird" (Json.to_string_pretty (Sd.stats_json weird));
  let show_stats label (s : Sd.stats) =
    raw label
      (String.concat "|"
         [ fbits s.range_from_ms; fbits s.range_to_ms;
           string_of_int s.sessions; string_of_int s.subagents;
           string_of_int s.prompts; string_of_int s.steps;
           fbits s.tokens.input; fbits s.tokens.output;
           fbits s.tokens.reasoning; fbits s.tokens.cache_read;
           fbits s.tokens.cache_write; fbits s.cost;
           (match s.tools with
            | Sd.Tools_none -> "none"
            | Sd.Tools_summary t ->
                Printf.sprintf "summary:%d,%d,%d,%d" t.t_calls t.t_succeeded
                  t.t_failed t.t_unfinished
            | Sd.Tools_detail (t, usage) ->
                Printf.sprintf "detail:%d,%d,%d,%d:[%s]" t.t_calls
                  t.t_succeeded t.t_failed t.t_unfinished
                  (String.concat ";"
                     (List.map
                        (fun (u : Sd.tool_usage) ->
                          Printf.sprintf "%s,%d,%d,%d,%d,%s" (esc u.name)
                            u.calls u.succeeded u.failed u.unfinished
                            (match u.duration_p50 with
                             | None -> "-"
                             | Some f -> fbits f))
                        usage)));
           string_of_int s.active_days; string_of_int s.streak;
           String.concat ";"
             (List.map
                (fun (a : Sd.activity) ->
                  esc a.date ^ ":" ^ string_of_int a.steps)
                s.activity);
           String.concat ";"
             (List.map
                (fun (m : Sd.model_usage) ->
                  String.concat ","
                    [ esc m.provider_id; esc m.model_id; opt_s m.variant;
                      string_of_int m.steps; fbits m.tokens.input;
                      fbits m.cost ])
                s.models) ])
  in
  show_stats "of_json_roundtrip" (Sd.stats_of_json (Sd.stats_json stats_full));
  let payloads =
    [ Json.Object [];
      Json.String "nope";
      Json.Object
        [ ("range", Json.Object [ ("from", Json.Number "1.5e3") ]);
          ("sessions", Json.Number "3.9");
          ("tokens", Json.Object [ ("input", Json.String "5");
                                    ("cache", Json.Number "7") ]);
          ("tools", Json.Object [ ("mode", Json.String "summary") ]);
          ("activity", Json.Array [ Json.Object [ ("steps", Json.Number "2") ];
                                    Json.Object [ ("date", Json.String "2025-01-01") ] ]);
          ("models",
           Json.Array
             [ Json.Object [ ("model", Json.Object [ ("id", Json.String "m") ]) ];
               Json.Object
                 [ ("model",
                    Json.Object [ ("id", Json.String "m2");
                                  ("providerID", Json.String "p");
                                  ("variant", Json.Number "3") ]);
                   ("steps", Json.Number "2.7"); ("cost", Json.Number "1e999") ] ]) ];
      Json.Object
        [ ("tools",
           Json.Object
             [ ("mode", Json.String "detail");
               ("usage",
                Json.Array
                  [ Json.Object [ ("calls", Json.Number "1") ];
                    Json.Object [ ("name", Json.String "bash");
                                  ("durationP50", Json.String "x") ];
                    Json.Object [ ("name", Json.String "read");
                                  ("durationP50", Json.Number "12.5") ] ]) ]) ];
      Json.Object [ ("tools", Json.Object [ ("mode", Json.String "bogus") ]) ] ]
  in
  List.iter (fun p -> show_stats "of_json" (Sd.stats_of_json p)) payloads;
  line "request_error" (Sd.stats_request_error ~url:"http://localhost:4096");
  (* ---- debug ---- *)
  let paths : Global_paths.t =
    { home = "/home/u"; data = "/home/u/.local/share/opencode";
      cache = "/home/u/.cache/opencode"; config = "/home/u/.config/opencode";
      state = "/home/u/.local/state/opencode"; tmp = "/tmp/opencode";
      bin = "/home/u/.cache/opencode/bin";
      log = "/home/u/.local/share/opencode/log";
      repos = "/home/u/.local/share/opencode/repos";
      db = "/home/u/.local/share/opencode/opencode.db" }
  in
  List.iter
    (fun name ->
      match Sd.debug_paths_output paths name with
      | Ok v -> line "debug_paths" v
      | Error e -> line "debug_paths" ("error:" ^ e))
    [ None; Some "home"; Some "db"; Some "bogus"; Some "" ];
  List.iter
    (fun k -> raw "secret_name" (k ^ "|" ^ bool_s (Sd.secret_name k)))
    [ "apiKey"; "api_key"; "api-key"; "apikey"; "apiXkey"; "x-api-key";
      "privateKey"; "private_key"; "myprivatekey"; "secret"; "clientSecret";
      "password"; "token"; "access_token"; "tokens"; "authorization";
      "Proxy-Authorization"; "cookie"; "set-cookie"; "credentials";
      "credentialId"; "username"; "monkey"; "keyboard"; "private";
      "key"; "auth" ];
  List.iter
    (fun u ->
      raw "url_secret"
        (esc u ^ "|"
        ^ (match Sd.url_has_secret u with
           | None -> "none"
           | Some b -> bool_s b)))
    [ "https://example.com/path"; "https://example.com/?api_key=x";
      "https://user:pass@example.com/"; "http://example.com/?q=1&token=2";
      "ftp://example.com/?token=2"; "https://"; "https://exa mple.com";
      "HTTPS://EXAMPLE.COM/?TOKEN=2"; "https://example.com?next=/x";
      "https:///path"; "https://example.com/?monkey=1";
      "https://example.com/?a&secret"; "not a url" ];
  let config =
    Json.Object
      [ ("apiKey", Json.String "sk-123");
        ("model", Json.String "gpt-5");
        ("baseURL", Json.String "https://api.example.com/v1?api_key=zzz");
        ("plainURL", Json.String "https://example.com/docs");
        ("headers",
         Json.Object [ ("Authorization", Json.String "Bearer x");
                       ("X-Custom", Json.Number "3") ]);
        ("nested",
         Json.Array
           [ Json.Object [ ("password", Json.String "hunter2");
                           ("count", Json.Number "2");
                           ("enabled", Json.Bool true) ];
             Json.String "https://example.com/?token=abc";
             Json.Null ]);
        ("tokenCount", Json.Number "42");
        ("secretFlag", Json.Bool false) ]
  in
  line "debug_config" (Sd.debug_config_output config);
  line "redact_headers"
    (Json.to_string_pretty
       (Sd.redact_config ~headers:true
          (Json.Object [ ("a", Json.String "1"); ("b", Json.Number "2") ])));
  let agents =
    [ Json.Object [ ("id", Json.String "beta"); ("n", Json.Number "1") ];
      Json.Object [ ("id", Json.String "Alpha") ];
      Json.Object [ ("id", Json.String "alpha") ];
      Json.Object [ ("name", Json.String "noid") ];
      Json.String "raw";
      Json.Object [ ("id", Json.String "10x") ];
      Json.Object [ ("id", Json.String "_under") ];
      Json.Object [ ("id", Json.String "beta"); ("n", Json.Number "2") ];
      Json.Object [ ("id", Json.Number "7") ] ]
  in
  line "debug_agents" (Sd.debug_agents_output agents);
  line "heap_no_server" Sd.heap_dump_no_server_error;
  line "heap_unsupported" (Sd.heap_dump_unsupported_error "http://x:1");
  line "heap_ignored_warning" Sd.heap_dump_ignored_directory_warning;
  List.iter
    (fun (cwd, dir) ->
      raw "heap_dir" (opt_s (Sd.heap_dump_directory ~cwd dir)))
    [ ("/work", None); ("/work", Some "/abs/dir"); ("/work", Some "rel");
      ("/work/", Some "rel"); ("/work", Some ""); ("", Some "rel") ];
  List.iter
    (fun (dir, snap) ->
      raw "heap_ignored"
        (bool_s (Sd.heap_dump_directory_ignored ~directory:dir
                   ~snapshot_path:snap)))
    [ (None, "/tmp/a.heapsnapshot");
      (Some "/tmp", "/tmp/a.heapsnapshot");
      (Some "/tmp/", "/tmp/a.heapsnapshot");
      (Some "/other", "/tmp/a.heapsnapshot");
      (Some "C:\\snaps", "C:\\snaps\\a.heapsnapshot");
      (Some "C:\\snaps\\", "C:\\snaps\\a.heapsnapshot");
      (Some "\\\\srv\\share", "\\\\srv\\share\\a.heapsnapshot");
      (Some "/tmp", "a.heapsnapshot") ];
  (* ---- upgrade ---- *)
  List.iter
    (fun m ->
      raw "method"
        (Sd.method_name m ^ "|" ^ Sd.install_name m ^ "|"
        ^ (match Sd.method_of_string (Sd.method_name m) with
           | Some m' -> Sd.method_name m'
           | None -> "-")))
    Sd.methods;
  List.iter
    (fun s ->
      raw "method_of"
        (esc s ^ "|"
        ^ (match Sd.method_of_string s with
           | Some m -> Sd.method_name m
           | None -> "-")))
    [ "curl"; "CURL"; ""; "winget"; "vite+" ];
  List.iter
    (fun v ->
      match Sd.parse_release_version v with
      | None -> raw "release" (esc v ^ "|-")
      | Some r ->
          raw "release"
            (esc v ^ "|" ^ r.major ^ "|" ^ r.core ^ "|"
            ^ strs r.prerelease))
    [ "1.2.3"; "v1.2.3"; " 1.2.3 "; "1.2.3-alpha.1"; "1.2.3+build.5";
      "1.2.3-rc.1+build"; "01.2.3"; "1.02.3"; "1.2"; "1.2.3.4"; "1.2.x";
      "9007199254740991.0.0"; "9007199254740992.0.0";
      "12345678901234567.0.0"; "1.2.3-01"; "1.2.3-alpha_beta";
      "1.2.3-"; "1.2.3+"; "1.2.3-alpha..1"; "v"; ""; "1.2.3-0";
      "0.0.0"; String.make 300 '1' ];
  List.iter
    (fun (a, b) ->
      let same =
        match (Sd.parse_release_version a, Sd.parse_release_version b) with
        | Some x, Some y -> bool_s (Sd.same_release x y)
        | _ -> "-"
      in
      raw "same_release" (a ^ "|" ^ b ^ "|" ^ same))
    [ ("1.2.3", "v1.2.3"); ("1.2.3-alpha", "1.2.3-beta");
      ("1.2.3-alpha.1", "1.2.3-alpha.1"); ("1.2.4", "1.2.3");
      ("1.2.3+build", "1.2.3") ];
  List.iter
    (fun (current, latest, policy) ->
      let action =
        match Sd.update_action ~current ~latest policy with
        | Sd.Action_none -> "none"
        | Sd.Action_notify -> "notify"
        | Sd.Action_auto -> "auto"
      in
      raw "update_action" (current ^ "|" ^ latest ^ "|" ^ action))
    [ ("1.2.3", "1.2.4", Sd.Policy_notify);
      ("1.2.3", "1.2.4", Sd.Policy_auto);
      ("1.2.3", "1.2.4", Sd.Policy_disable);
      ("1.2.3", "1.2.3", Sd.Policy_auto);
      ("bogus", "1.2.4", Sd.Policy_auto);
      ("1.2.3", "bogus", Sd.Policy_notify) ];
  List.iter (fun v -> line "normalize" (Sd.normalize_version v))
    [ "v1.2.3"; " 1.2.3 "; "vv1"; "" ];
  List.iter
    (fun (channel, artifact, method_, current, brew_core) ->
      line "release_url"
        (Sd.release_url ~channel ~artifact ~method_ ~current ~brew_core))
    [ ("latest", "cli", Some Sd.Npm, "1.2.3", false);
      ("beta", "cli", Some Sd.Brew, "1.2.3", false);
      ("latest", "cli", None, "1.2.3", false);
      ("latest", "cli", Some Sd.Brew, "1.2.3", true) ];
  raw "winget" (Sd.winget_package ^ "|" ^ strs Sd.winget_args);
  List.iter
    (fun (method_, package) ->
      raw "removal"
        (Sd.method_name method_ ^ "|"
        ^ (match
             Sd.removal_command ~npm:"npm" ~npm_prefix_args:[ "--prefix"; "/x" ]
               ~package method_
           with
           | None -> "-"
           | Some cmd -> strs cmd)))
    (List.concat_map
       (fun m -> [ (m, Some "opencode-ai"); (m, None) ])
       Sd.methods);
  let show_commands label cmds =
    List.iter
      (fun (c : Sd.upgrade_command) ->
        raw label
          (String.concat "|"
             [ strs c.command; strs c.display_command; opt_s c.title;
               opt_s c.retry ]))
      cmds
  in
  List.iter
    (fun method_ ->
      show_commands ("upgrade_cmd_" ^ Sd.method_name method_)
        (Sd.upgrade_commands ~method_ ~version:"1.2.4"
           ~package:"opencode-ai" ~installed_package:(Some "opencode-ai")
           ~artifact:"cli" ~npm:"npm" ~npm_prefix_args:[]
           ~bash:"/bin/bash" ~installer:"/tmp/install.sh"
           ~cache_dir:"/tmp/cache"))
    Sd.methods;
  show_commands "upgrade_cmd_npm_migrate"
    (Sd.upgrade_commands ~method_:Sd.Npm ~version:"1.2.4"
       ~package:"opencode-ai" ~installed_package:(Some "@opencode/cli-node")
       ~artifact:"cli" ~npm:"/usr/bin/npm"
       ~npm_prefix_args:[ "--prefix"; "/opt" ] ~bash:"bash"
       ~installer:"i" ~cache_dir:"c");
  show_commands "upgrade_cmd_npm_none"
    (Sd.upgrade_commands ~method_:Sd.Npm ~version:"1.2.4"
       ~package:"opencode-ai" ~installed_package:None ~artifact:"desktop"
       ~npm:"npm" ~npm_prefix_args:[] ~bash:"bash" ~installer:"i"
       ~cache_dir:"c");
  show_commands "upgrade_cmd_vp_migrate"
    (Sd.upgrade_commands ~method_:Sd.Vp ~version:"1.2.4"
       ~package:"opencode-ai" ~installed_package:(Some "other")
       ~artifact:"cli" ~npm:"npm" ~npm_prefix_args:[] ~bash:"bash"
       ~installer:"i" ~cache_dir:"c");
  List.iter
    (fun (method_, installed) ->
      raw "migration"
        (opt_s
           (Sd.upgrade_migration_error ~method_ ~package:"opencode-ai"
              ~version:"1.2.4" ~installed_package:installed)))
    [ (Sd.Pnpm, Some "old-pkg"); (Sd.Yarn, Some "old-pkg");
      (Sd.Npm, Some "old-pkg"); (Sd.Pnpm, Some "opencode-ai");
      (Sd.Pnpm, None) ];
  let managed =
    Sd.managed_error ~owner_name:"Homebrew" ~owner_command:"brew upgrade "
      ~target:"opencode"
  in
  raw "managed"
    (String.concat "|" [ esc managed.title; esc managed.detail;
                         opt_s managed.command; esc managed.retry ]);
  line "managed_message" (Sd.managed_message managed);
  line "managed_message_none"
    (Sd.managed_message { managed with command = None });
  line "detect_error" Sd.could_not_detect_method_error;
  line "detect_check" Sd.could_not_detect_method_check_message;
  List.iter (fun s -> line "strip_vt" (Sd.strip_vt s))
    [ "\x1b[31mred\x1b[0m plain"; "\x1b]8;;http://x\x07link\x1b]8;;\x07";
      "no escapes"; "\x1b[1;2Hpos"; "trailing\x1b["; "a\x1bb" ];
  let many_lines =
    String.concat "\n" (List.init 20 (fun i -> "line " ^ string_of_int i))
  in
  List.iter
    (fun s -> raw "concise" (opt_s (Sd.concise_detail s)))
    [ ""; "  \n \n"; "one line"; "a\r\nb\r\n"; many_lines;
      "\x1b[31merror\x1b[0m happened\n  \nsecond";
      String.make 2500 'x';
      String.concat "\n" (List.init 12 (fun i -> "l" ^ string_of_int i)) ];
  List.iter
    (fun (code, out, err) ->
      line "result_detail" (Sd.result_detail ~code ~stdout:out ~stderr:err))
    [ (1, "out", "err text"); (2, "out text", ""); (3, "", "");
      (0, "", "  ") ];
  List.iter
    (fun (s, w) -> raw "wrap" (strs (Sd.wrap_text s w)))
    [ ("the quick brown fox jumps over", 10);
      ("short", 80);
      ("a\tb c d e f g", 3);
      ("one\ntwo three four five", 7);
      ("supercalifragilistic expialidocious", 10);
      ("", 10) ];
  let upgrade_err : Sd.upgrade_error =
    { title = "Upgrade failed"; detail = "The package manager exited with an error while installing the new version of OpenCode.";
      command = Some "npm install --global opencode-ai@1.2.4";
      retry = "Check your network connection, then run opencode upgrade again." }
  in
  List.iter
    (fun w -> line "format_upgrade_error" (Sd.format_upgrade_error ~width:w upgrade_err))
    [ 80; 40; 120; 20 ];
  line "format_upgrade_error_nocmd"
    (Sd.format_upgrade_error ~width:80 { upgrade_err with command = None });
  line "format_upgrade_error_vt"
    (Sd.format_upgrade_error ~width:60
       { title = "\x1b[31mBad\x1b[0m  title\nsecond";
         detail = "detail\rwith\rcarriage";
         command = Some "run  this\t now"; retry = "retry  later" });
  let show_plan label plan =
    match plan with
    | Sd.Upgrade_error msg -> line label ("error:" ^ msg)
    | Sd.Upgrade_skipped ls -> raw label ("skipped|" ^ strs ls)
    | Sd.Upgrade_run { lines = ls; method_; version } ->
        raw label
          ("run|" ^ strs ls ^ "|" ^ Sd.method_name method_ ^ "|" ^ version)
  in
  show_plan "plan_none"
    (Sd.plan_upgrade ~current:"1.2.3" ~requested_method:None
       ~detected_method:None ~managed:None ~target:None ~latest:"1.2.4");
  show_plan "plan_managed"
    (Sd.plan_upgrade ~current:"1.2.3" ~requested_method:None
       ~detected_method:None ~managed:(Some managed) ~target:None
       ~latest:"1.2.4");
  show_plan "plan_skip"
    (Sd.plan_upgrade ~current:"1.2.3" ~requested_method:(Some Sd.Npm)
       ~detected_method:(Some Sd.Bun) ~managed:None ~target:None
       ~latest:"v1.2.3");
  show_plan "plan_run"
    (Sd.plan_upgrade ~current:"1.2.3" ~requested_method:None
       ~detected_method:(Some Sd.Brew) ~managed:None
       ~target:(Some "v1.3.0") ~latest:"1.2.4");
  lines "complete_lines" Sd.upgrade_complete_lines;
  lines "failed_lines" Sd.upgrade_failed_lines;
  (* ---- uninstall ---- *)
  List.iter
    (fun n -> raw "service_reg" (esc n ^ "|" ^ bool_s (Sd.is_service_registration n)))
    [ "service.json"; "service-abc.json"; "serviceabc.json";
      "service-.json"; "other.json"; "service.json.bak"; "service";
      "service-x.txt" ];
  List.iter
    (fun content -> line "clean_shell" (Sd.clean_shell_config content))
    [ "# opencode\nexport PATH=\"$HOME/.opencode/bin:$PATH\"\nexport EDITOR=vim\n";
      "export PATH=/usr/bin:$PATH\n# opencode\nfish_add_path $HOME/.opencode/bin\n";
      "# opencode\n# keep\nexport PATH=\"$HOME/.opencode/bin:$PATH\"";
      "  export PATH=\"$HOME/.opencode/bin:$PATH\"  \nfoo";
      ""; "no changes\nhere\n" ];
  List.iter
    (fun (home, xdg, zdot, shell) ->
      raw "shell_candidates"
        (shell ^ "|"
        ^ strs
            (Sd.shell_config_candidates ~home ~xdg_config:xdg ~zdotdir:zdot
               ~shell)))
    [ ("/home/u", "/home/u/.config", "/home/u", "fish");
      ("/home/u", "/home/u/.config", "/home/u/.config/zsh", "zsh");
      ("/home/u", "/xdg", "/zdot", "ash");
      ("/home/u", "/xdg", "/zdot", "sh");
      ("/home/u", "/home/u/.config", "/home/u", "bash");
      ("/home/u", "/home/u", "/home/u", "fish");
      ("/home/u", "/xdg", "/zdot", "tcsh") ];
  let uninstall_base : Sd.uninstall_plan_input =
    { method_ = Some Sd.Npm; cache = "/home/u/.cache/opencode";
      cache_exists = true; state = "/home/u/.local/state/opencode";
      services = [ "service-abc.json" ];
      shell_files = [ "/home/u/.bashrc" ];
      removal = Some [ "npm"; "uninstall"; "--global"; "opencode-ai" ];
      exec_path = "/usr/local/bin/opencode" }
  in
  lines "uninstall_plan" (Sd.uninstall_plan_lines uninstall_base);
  lines "uninstall_plan_curl"
    (Sd.uninstall_plan_lines
       { uninstall_base with method_ = Some Sd.Curl; removal = None });
  lines "uninstall_plan_unknown"
    (Sd.uninstall_plan_lines
       { uninstall_base with method_ = None; cache_exists = false;
                             services = []; shell_files = [];
                             removal = None });
  lines "dry_run" Sd.uninstall_dry_run_lines;
  lines "cancelled" Sd.uninstall_cancelled_lines;
  line "confirm" Sd.uninstall_confirm_message;
  line "noninteractive" Sd.uninstall_noninteractive_error;
  List.iter
    (fun p -> lines "binary_removal" (Sd.uninstall_binary_removal_lines p))
    [ "/usr/local/bin/opencode"; "/home/o'brien/opencode" ]
