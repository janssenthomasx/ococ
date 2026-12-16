open Ocaml_opencode_lib
open Stats_debug

let check name cond =
  if not cond then failwith ("check failed: " ^ name)

let contains s sub = contains_sub s sub

let sample_stats =
  {
    range_from_ms = 1767225600000.;
    (* 2026-01-01 UTC *)
    range_to_ms = 1767225600000. +. (14. *. 86400000.);
    sessions = 3;
    subagents = 1;
    prompts = 10;
    steps = 25;
    tokens =
      {
        input = 1500.;
        output = 500.;
        reasoning = 100.;
        cache_read = 300.;
        cache_write = 100.;
      };
    cost = 1.234;
    tools =
      Tools_detail
        ( { t_calls = 10; t_succeeded = 9; t_failed = 1; t_unfinished = 0 },
          [
            {
              name = "read";
              calls = 6;
              succeeded = 6;
              failed = 0;
              unfinished = 0;
              duration_p50 = Some 12.;
            };
            {
              name = "shell";
              calls = 4;
              succeeded = 3;
              failed = 1;
              unfinished = 0;
              duration_p50 = Some 1500.;
            };
          ] );
    active_days = 5;
    streak = 3;
    activity =
      [
        { date = "2026-01-01"; steps = 2 };
        { date = "2026-01-02"; steps = 10 };
        { date = "2026-01-05"; steps = 5 };
      ];
    models =
      [
        {
          provider_id = "opencode";
          model_id = "free-model";
          variant = None;
          steps = 20;
          tokens = { zero_tokens with input = 1000.; output = 400. };
          cost = 0.;
        };
        {
          provider_id = "anthropic";
          model_id = "claude-x";
          variant = Some "high";
          steps = 5;
          tokens = { zero_tokens with input = 500.; output = 100. };
          cost = 1.234;
        };
      ];
  }

let render ?(models = false) ?(tools = false) ?(cost = false) ?(width = 80)
    ?(color = false) ?colorfgbg stats =
  render_stats stats
    {
      label = "2026 so far";
      scope = "all projects";
      show_models = models;
      show_tools = tools;
      show_cost = cost;
      limit = 5;
      color;
      width;
      colorfgbg;
    }

let () =
  (* options validation *)
  check "combine error"
    (validate_stats_options
       { default_stats_options with days = Some 7; all = true }
     = Error "--days, --year, and --all cannot be combined");
  check "days negative"
    (match validate_stats_options { default_stats_options with days = Some (-1) } with
     | Error _ -> true
     | Ok _ -> false);
  check "year range"
    (match validate_stats_options { default_stats_options with year = Some 1969 } with
     | Error _ -> true
     | Ok _ -> false);
  check "limit default" (default_stats_options.limit = 5);
  check "empty project absent"
    (match validate_stats_options { default_stats_options with project = Some "" } with
     | Ok o -> o.project = None
     | Error _ -> false);
  check "tool mode detail json"
    (requested_tool_mode { default_stats_options with json = true } = Mode_detail);
  check "tool mode none models"
    (requested_tool_mode { default_stats_options with models = true } = Mode_none);
  check "tool mode summary plain"
    (requested_tool_mode default_stats_options = Mode_summary);
  check "scope" (stats_scope (Some ".") = "current project");
  (* range labels *)
  let now = Unix.gettimeofday () *. 1000. in
  check "all label"
    ((stats_range ~now_ms:now { default_stats_options with all = true }).label
     = "all time");
  check "today label"
    ((stats_range ~now_ms:now { default_stats_options with days = Some 0 }).label
     = "today");
  check "last days label"
    ((stats_range ~now_ms:now { default_stats_options with days = Some 7 }).label
     = "last 7 days");
  check "past year label"
    ((stats_range ~now_ms:now { default_stats_options with year = Some 2020 }).label
     = "2020");
  (* formatting *)
  check "format k" (format_number 1500. = "1.5k");
  check "format m" (format_number 2_000_000. = "2m");
  check "format group" (format_number 999. = "999");
  check "percent" (format_percent 90. = "90.0%" && format_percent 5.556 = "5.56%");
  check "duration" (format_duration 250. = "250ms" && format_duration 1500. = "1.5s");
  check "truncate" (truncate "abcdef" 4 = "abc…");
  (* summary render *)
  let out = render sample_stats in
  check "heading" (contains out "opencode stats · 2026 so far · all projects");
  check "sessions line" (contains out "3 sessions · 1 subagent");
  check "prompts line" (contains out "10 prompts · 25 steps · 2.5k tokens");
  check "tool line"
    (contains out "90.0% tool success · 5 active days · best streak 3 days");
  check "activity" (contains out "activity" && contains out "less" && contains out "more");
  check "footer" (contains out "opencode.ai");
  (* empty render *)
  let empty =
    render
      { sample_stats with sessions = 0; subagents = 0; prompts = 0; steps = 0 }
  in
  check "empty" (contains empty "no activity in this range");
  (* detail sections *)
  let cost = render ~cost:true sample_stats in
  check "cost section" (contains cost "COST & TOKENS" && contains cost "$1.23");
  check "cached input" (contains cost "cached input");
  let models = render ~models:true sample_stats in
  check "models section"
    (contains models "MODELS" && contains models "opencode/free-model"
    && contains models "anthropic/claude-x#high");
  let tools = render ~tools:true sample_stats in
  check "tools section"
    (contains tools "TOOL RELIABILITY" && contains tools "10 finished calls");
  let narrow = render ~tools:true ~width:60 sample_stats in
  check "tools narrow" (contains narrow "6 calls · 0.00% error · 12ms p50");
  let no_tools = render ~tools:true { sample_stats with tools = Tools_none } in
  check "tools unavailable" (contains no_tools "tool details unavailable");
  (* color palette *)
  let colored = render ~color:true sample_stats in
  check "color ansi" (contains colored "\x1b[1;36mopencode stats\x1b[0m");
  let light = terminal_palette (Some "0;15") in
  check "light palette" (light.primary = "38;2;59;125;216");
  let dark = terminal_palette (Some "15;0") in
  check "dark palette" (dark.primary = "38;2;250;178;131");
  (* json *)
  let json = Json.to_string_pretty (stats_json sample_stats) in
  check "json mode" (contains json "\"mode\": \"detail\"");
  check "json variant" (contains json "\"variant\": \"high\"");
  (* debug paths *)
  let paths = Global_paths.of_env (fun _ -> None) in
  (match debug_paths_output paths None with
   | Ok out -> check "paths pad" (contains out "home       ")
   | Error _ -> failwith "paths");
  check "paths bad name"
    (match debug_paths_output paths (Some "nope") with Error _ -> true | Ok _ -> false);
  (* redact *)
  let config =
    Json.Object
      [
        ("apiKey", Json.String "sk-secret");
        ("model", Json.String "x");
        ("headers", Json.Object [ ("X-Custom", Json.String "v") ]);
        ("url", Json.String "https://user:pass@example.com/v1");
        ("plain", Json.String "https://example.com/v1?token=abc");
        ("ok", Json.String "https://example.com/v1");
      ]
  in
  let redacted = debug_config_output config in
  check "redact apiKey" (not (contains redacted "sk-secret"));
  check "redact headers" (contains redacted "\"X-Custom\": \"***\"");
  check "redact url creds" (not (contains redacted "user:pass"));
  check "redact url token" (not (contains redacted "token=abc"));
  check "keep plain url" (contains redacted "https://example.com/v1\"");
  check "secret names"
    (secret_name "refreshToken" && secret_name "Authorization"
    && not (secret_name "model"));
  (* debug agents sort *)
  let agents =
    debug_agents_output
      [
        Json.Object [ ("id", Json.String "general") ];
        Json.Object [ ("id", Json.String "build") ];
      ]
  in
  check "agents sorted"
    (match String.index_opt agents 'b' with
     | Some i -> i < (match String.index_opt agents 'g' with Some j -> j | None -> max_int)
     | None -> false);
  (* heap dump *)
  check "heap relative"
    (heap_dump_directory ~cwd:"/work" (Some "snaps") = Some "/work/snaps");
  check "heap ignored"
    (heap_dump_directory_ignored ~directory:(Some "/tmp/x")
       ~snapshot_path:"/var/log/heap.json");
  check "heap not ignored"
    (not
       (heap_dump_directory_ignored ~directory:(Some "/tmp/x")
          ~snapshot_path:"/tmp/x/heap.json"));
  (* upgrade versions *)
  check "parse version" (parse_release_version "v2.5.1" <> None);
  check "parse prerelease" (parse_release_version "2.5.1-beta.1+build" <> None);
  check "reject leading zero" (parse_release_version "02.5.1" = None);
  check "reject junk" (parse_release_version "latest" = None);
  check "same release"
    (match (parse_release_version "2.5.1", parse_release_version "v2.5.1") with
     | Some a, Some b -> same_release a b
     | _ -> false);
  check "action notify"
    (update_action ~current:"2.5.1" ~latest:"2.6.0" Policy_notify = Action_notify);
  check "action disabled"
    (update_action ~current:"2.5.1" ~latest:"2.6.0" Policy_disable = Action_none);
  check "methods" (method_of_string "brew" = Some Brew && method_of_string "apt" = None);
  (* upgrade plan *)
  (match
     plan_upgrade ~current:"2.5.1" ~requested_method:None ~detected_method:None
       ~managed:None ~target:None ~latest:"2.6.0"
   with
   | Upgrade_error msg -> check "detect error" (msg = could_not_detect_method_error)
   | _ -> failwith "detect");
  (match
     plan_upgrade ~current:"2.5.1" ~requested_method:(Some Npm) ~detected_method:None
       ~managed:None ~target:(Some "v2.5.1") ~latest:"2.6.0"
   with
   | Upgrade_skipped lines ->
       check "skipped" (contains (String.concat "\n" lines) "already installed")
   | _ -> failwith "skipped");
  (match
     plan_upgrade ~current:"2.5.1" ~requested_method:None ~detected_method:(Some Curl)
       ~managed:None ~target:None ~latest:"2.6.0"
   with
   | Upgrade_run { lines; version; _ } ->
       check "run plan"
         (version = "2.6.0"
         && contains (String.concat "\n" lines) "From 2.5.1 → 2.6.0")
   | _ -> failwith "run plan");
  (* upgrade commands *)
  let npm_cmds =
    upgrade_commands ~method_:Npm ~version:"2.6.0" ~package:"opencode"
      ~installed_package:(Some "opencode") ~artifact:"cli" ~npm:"npm"
      ~npm_prefix_args:[] ~bash:"bash" ~installer:"/tmp/install" ~cache_dir:"/tmp/cache"
  in
  check "npm command"
    ((List.hd npm_cmds).command
     = [ "npm"; "install"; "--global"; "--allow-scripts=opencode"; "--force";
         "opencode@2.6.0" ]);
  check "removal winget"
    (removal_command ~npm:"npm" ~npm_prefix_args:[] ~package:None Winget
     = Some ("winget" :: "uninstall" :: winget_args));
  check "removal curl none"
    (removal_command ~npm:"npm" ~npm_prefix_args:[] ~package:(Some "opencode") Curl
     = None);
  (* upgrade error formatting *)
  let formatted =
    format_upgrade_error ~width:80
      {
        title = "npm could not install OpenCode";
        detail = "boom";
        command = Some "npm install --global opencode@2.6.0";
        retry = "Fix the issue above, then run opencode upgrade again.";
      }
  in
  check "error format"
    (contains formatted "Command  npm install" && contains formatted "Retry    Fix");
  check "concise detail"
    (concise_detail "\x1b[31merror\x1b[0m\n" = Some "error");
  check "result detail"
    (result_detail ~code:1 ~stdout:"" ~stderr:""
     = "The command exited with code 1 without any error output.");
  (* uninstall *)
  check "service file" (is_service_registration "service.json");
  check "service channel" (is_service_registration "service-local.json");
  check "not service" (not (is_service_registration "config.json"));
  let cleaned =
    clean_shell_config
      "# opencode\nexport PATH=\"$HOME/.opencode/bin:$PATH\"\nexport EDITOR=vim\n"
  in
  check "clean shell" (cleaned = "export EDITOR=vim\n");
  let plan =
    uninstall_plan_lines
      {
        method_ = Some Curl;
        cache = "/home/u/.cache/opencode";
        cache_exists = true;
        state = "/home/u/.local/state/opencode";
        services = [ "service.json" ];
        shell_files = [ "/home/u/.bashrc" ];
        removal = None;
        exec_path = "/home/u/.opencode/bin/opencode";
      }
  in
  let plan_text = String.concat "\n" plan in
  check "uninstall plan"
    (contains plan_text "Cache: /home/u/.cache/opencode"
    && contains plan_text "Binary (manual removal):");
  check "binary rm"
    (contains
       (String.concat "\n" (uninstall_binary_removal_lines "/a/b/opencode"))
       "rm '/a/b/opencode'");
  print_endline "test_stats_debug ok"
