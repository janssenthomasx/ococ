open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let () =
  (* Isolated DB/config so wiring tests never touch real state. *)
  let dir = Filename.temp_file "lion-cli-test" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  Unix.putenv "HOME" dir;
  Unix.putenv "OPENCODE_DB" (Filename.concat dir "opencode.db");
  Unix.putenv "OPENCODE_CONFIG_DIR" (Filename.concat dir "config");
  (* No real catalog fetch or key in wiring tests: the free-model
     catalog path is covered with mocks in test_free_live. *)
  Unix.putenv "XDG_CACHE_HOME" (Filename.concat dir "cache");
  Unix.putenv "OPENCODE_DISABLE_MODELS_FETCH" "1";
  Unix.putenv "OPENCODE_MODELS_URL" "";
  Unix.putenv "OPENCODE_MODELS_PATH" "";
  Unix.putenv "OPENCODE_API_KEY" "";
  (* Help/version mirror opencode v2.5.1 *)
  assert (contains Cli.root_help "OpenCode command line interface");
  assert (contains Cli.root_help "opencode <subcommand> [flags] [<directory>]");
  assert (contains Cli.root_help "mini               Start the minimal interactive interface");
  assert (contains Cli.root_help "run                Run OpenCode with a message");
  assert (contains Cli.run_help "provider/model#variant");
  assert (contains Cli.mini_help "Start the minimal interactive interface");
  assert (contains Cli.auth_help "manage integrations and credentials");
  assert (contains Cli.auth_list_help "opencode auth list [flags]");
  assert (contains Cli.models_help "List all available models");
  assert (contains Cli.session_help "Manage sessions");
  assert (contains Cli.session_list_help "--max-count, -n integer");
  assert (contains Cli.session_delete_help "<sessionID>");
  assert (contains Cli.session_export_help "--sanitize");
  assert (contains Cli.session_import_help "JSON file or URL");
  assert (contains Cli.debug_help "Debugging and troubleshooting tools");
  assert (Cli.run [| "opencode"; "--help" |] = 0);
  assert (Cli.run [| "opencode"; "--version" |] = 0);
  assert (Cli.run [| "opencode"; "--version"; "extra" |] = 0);
  assert (Cli.run [| "opencode"; "run"; "--help" |] = 0);
  assert (Cli.run [| "opencode"; "mini"; "--help" |] = 0);
  (* mini is wired to Mini_live + transport_of_runner; without a
     TTY stdout it refuses before any turn, and option validation
     keeps the original messages/exit code. *)
  assert (Cli.run [| "opencode"; "mini" |] = 1);
  assert (Cli.run [| "opencode"; "mini"; "--fork" |] = 1);
  assert (Cli.run [| "opencode"; "mini"; "--model"; "badformat" |] = 1);
  assert (Cli.run [| "opencode"; "mini"; "--replay-limit"; "0" |] = 1);
  assert (Cli.run [| "opencode"; "mini"; "--badflag" |] = 1);
  assert (Cli.run [| "opencode"; "auth"; "--help" |] = 0);
  assert (Cli.run [| "opencode"; "auth"; "list"; "--help" |] = 0);
  assert (Cli.run [| "opencode"; "models"; "--help" |] = 0);
  assert (Cli.run [| "opencode"; "session"; "--help" |] = 0);
  assert (Cli.run [| "opencode"; "session"; "list"; "--help" |] = 0);
  assert (Cli.run [| "opencode"; "debug"; "--help" |] = 0);
  assert (Cli.run [| "opencode"; "debug"; "paths"; "--help" |] = 0);
  (* Unknown flag / command: help + ERROR on stderr, exit 1. *)
  assert (Cli.run [| "opencode"; "--badflag" |] = 1);
  assert (Cli.run [| "opencode"; "run"; "--badflag"; "xyz" |] = 1);
  assert (Cli.run [| "opencode"; "auth"; "--badflag" |] = 1);
  assert (Cli.run [| "opencode"; "auth"; "list"; "--format"; "xml" |] = 1);
  assert (Cli.run [| "opencode"; "models"; "--badflag" |] = 1);
  assert (Cli.run [| "opencode"; "session"; "list"; "--format"; "xml" |] = 1);
  assert (Cli.run [| "opencode"; "session"; "list"; "-n"; "abc" |] = 1);
  assert (Cli.run [| "opencode"; "session"; "delete" |] = 1);
  assert (Cli.run [| "opencode"; "session"; "import" |] = 1);
  assert (Cli.run [| "opencode"; "no-such-dir-or-command-xyz" |] = 1);
  (* Wired commands on empty state. *)
  assert (Cli.run [| "opencode"; "auth"; "list" |] = 0);
  assert (Cli.run [| "opencode"; "auth"; "list"; "--format"; "json" |] = 0);
  (* auth export/import/switch/logout/login real execution on the
     isolated store (non-interactive paths; no real login). *)
  assert (Cli.run [| "opencode"; "auth"; "export" |] = 0);
  assert (Cli.run [| "opencode"; "auth"; "export"; "nosuch" |] = 1);
  assert (Cli.run [| "opencode"; "auth"; "logout" |] = 1);
  assert (Cli.run [| "opencode"; "auth"; "logout"; "anthropic" |] = 1);
  assert (Cli.run [| "opencode"; "auth"; "login" |] = 1);
  assert (Cli.run [| "opencode"; "auth"; "login"; "nosuch" |] = 1);
  assert (
    Cli.run
      [| "opencode"; "auth"; "login"; "anthropic"; "--method"; "key" |]
    = 1);
  let creds_file = Filename.concat dir "creds.json" in
  let channel = open_out creds_file in
  output_string channel
    "[{\"id\":\"cred_cli1\",\"integrationID\":\"anthropic\",\"label\":\"work\",\"active\":true,\"value\":{\"type\":\"key\",\"key\":\"sk-cli-1\"}},     {\"id\":\"cred_cli2\",\"integrationID\":\"anthropic\",\"label\":\"home\",\"active\":false,\"value\":{\"type\":\"key\",\"key\":\"sk-cli-2\"}}]";
  close_out channel;
  assert (Cli.run [| "opencode"; "auth"; "import"; creds_file |] = 0);
  assert (Cli.run [| "opencode"; "auth"; "import"; creds_file |] = 0);
  assert (Cli.run [| "opencode"; "auth"; "export"; "anthropic" |] = 0);
  assert (Cli.run [| "opencode"; "auth"; "switch"; "anthropic"; "home" |] = 0);
  assert (Cli.run [| "opencode"; "auth"; "logout"; "anthropic"; "work" |] = 0);
  assert (
    Cli.run [| "opencode"; "auth"; "logout"; "anthropic"; "work" |] = 1);
  assert (Cli.run [| "opencode"; "models" |] = 0);
  assert (Cli.run [| "opencode"; "session"; "list" |] = 0);
  assert (Cli.run [| "opencode"; "session"; "list"; "--format"; "json" |] = 0);
  assert (Cli.run [| "opencode"; "session"; "delete"; "ses_nope" |] = 1);
  assert (Cli.run [| "opencode"; "session"; "export"; "ses_nope" |] = 1);
  assert (Cli.run [| "opencode"; "debug"; "paths" |] = 0);
  assert (Cli.run [| "opencode"; "debug"; "paths"; "config" |] = 0);
  assert (Cli.run [| "opencode"; "debug"; "paths"; "badname" |] = 1);
  (* run with no configured model: original runner error, exit 1;
     the session is still persisted and listable. *)
  assert (Cli.run [| "opencode"; "run"; "hello" |] = 1);
  assert (Cli.run [| "opencode"; "run"; "--format"; "json"; "hello" |] = 1);
  assert (Cli.run [| "opencode"; "session"; "list"; "--format"; "json" |] = 0);
  (* CLI wiring 2: acp/stats/debug/service/serve/mcp/plugin help and
     exit semantics mirror the original binary. *)
  assert (contains Cli.acp_help "Agent Client Protocol");
  assert (contains Cli.stats_help "Show shareable usage statistics");
  assert (contains Cli.service_help "Manage the background server");
  assert (contains Cli.serve_help "v2 API and web server");
  assert (contains Cli.mcp_help "Model Context Protocol");
  assert (contains Cli.plugin_help "Manage plugins");
  List.iter
    (fun argv -> assert (Cli.run argv = 0))
    [
      [| "opencode"; "acp"; "--help" |];
      [| "opencode"; "stats"; "--help" |];
      [| "opencode"; "debug"; "agents"; "--help" |];
      [| "opencode"; "debug"; "config"; "--help" |];
      [| "opencode"; "debug"; "heap-dump"; "--help" |];
      [| "opencode"; "service"; "--help" |];
      [| "opencode"; "service"; "start"; "--help" |];
      [| "opencode"; "service"; "get"; "--help" |];
      [| "opencode"; "service"; "set"; "--help" |];
      [| "opencode"; "service"; "unset"; "--help" |];
      [| "opencode"; "serve"; "--help" |];
      [| "opencode"; "mcp"; "--help" |];
      [| "opencode"; "mcp"; "list"; "--help" |];
      [| "opencode"; "mcp"; "add"; "--help" |];
      [| "opencode"; "plugin"; "--help" |];
      [| "opencode"; "plugin"; "list"; "--help" |];
    ];
  List.iter
    (fun argv -> assert (Cli.run argv = 1))
    [
      [| "opencode"; "acp"; "--badflag" |];
      [| "opencode"; "stats"; "--badflag" |];
      [| "opencode"; "stats"; "--days"; "1"; "--all" |];
      [| "opencode"; "service"; "badcmd" |];
      [| "opencode"; "service"; "set" |];
      [| "opencode"; "serve"; "--badflag" |];
      [| "opencode"; "serve"; "--service"; "--stdio" |];
      [| "opencode"; "mcp"; "badcmd" |];
      [| "opencode"; "mcp"; "add" |];
      [| "opencode"; "plugin"; "badcmd" |];
      [| "opencode"; "debug"; "badcmd" |];
      [| "opencode"; "debug"; "heap-dump" |];
    ];
  (* Wired commands on empty state. *)
  assert (Cli.run [| "opencode"; "stats" |] = 0);
  assert (Cli.run [| "opencode"; "stats"; "--json" |] = 0);
  assert (Cli.run [| "opencode"; "debug"; "agents" |] = 0);
  assert (Cli.run [| "opencode"; "debug"; "config" |] = 0);
  assert (Cli.run [| "opencode"; "service"; "status" |] = 0);
  assert (Cli.run [| "opencode"; "service"; "get" |] = 0);
  assert (Cli.run [| "opencode"; "service"; "set"; "port"; "4567" |] = 0);
  assert (Cli.run [| "opencode"; "service"; "get"; "port" |] = 0);
  assert (Cli.run [| "opencode"; "service"; "unset"; "port" |] = 0);
  assert (Cli.run [| "opencode"; "mcp"; "list" |] = 0);
  assert (Cli.run [| "opencode"; "plugin"; "list" |] = 0);
  assert (Cli.run [| "opencode"; "plugin"; "list"; "--builtin" |] = 0);
  (* mcp auth/logout + plugin add/check/update/remove real
     execution (offline paths): unknown server/plugin and invalid
     target fail, empty inventory succeeds. *)
  assert (Cli.run [| "opencode"; "mcp"; "auth" |] = 1);
  assert (Cli.run [| "opencode"; "mcp"; "auth"; "definitelynotaserver" |] = 1);
  assert (Cli.run [| "opencode"; "mcp"; "logout"; "definitelynotaserver" |] = 1);
  assert (Cli.run [| "opencode"; "plugin"; "check" |] = 0);
  assert (Cli.run [| "opencode"; "plugin"; "check"; "definitelynotaplugin" |] = 1);
  assert (Cli.run [| "opencode"; "plugin"; "update" |] = 0);
  assert (Cli.run [| "opencode"; "plugin"; "remove"; "definitelynotaplugin" |] = 0);
  assert (Cli.run [| "opencode"; "plugin"; "add"; "./local" |] = 1);
  (* CLI wiring 3: configured provider/model flows through
     Free_models.prepare + Runner_provider selection; no endpoint
     or key is configured, so the turn fails cleanly (exit 1)
     instead of inventing a default, and the session persists via
     Store_wiring. *)
  let config_dir = Filename.concat dir "config" in
  (try Unix.mkdir config_dir 0o700 with Unix.Unix_error _ -> ());
  let oc = open_out (Filename.concat config_dir "opencode.json") in
  output_string oc
    "{\"model\":\"testprov/m1\",\"providers\":{\"testprov\":{\"name\":\"Test\",\"models\":{\"m1\":{\"name\":\"M1\"}}}},\"opencode\":{\"name\":\"OpenCode\",\"models\":{\"free1\":{\"name\":\"Free\",\"cost\":{\"input\":0,\"output\":0}}}}}}";
  close_out oc;
  assert (Cli.run [| "opencode"; "models" |] = 0);
  assert (Cli.run [| "opencode"; "run"; "-m"; "testprov/m1"; "hello" |] = 1);
  assert (Cli.run [| "opencode"; "run"; "-m"; "nope/nada"; "hello" |] = 1);
  assert (Cli.run [| "opencode"; "run"; "hello" |] = 1);
  assert (Cli.run [| "opencode"; "session"; "list"; "--format"; "json" |] = 0);
  assert (Cli.run [| "opencode"; "auth"; "list" |] = 0);
  (* Conformance help surface: top-level and nested help for
     upgrade/update/uninstall/api/reload/machine/pair and
     auth/mcp/plugin/machine subcommands, unknown subcommand with
     --help printing parent help, upgrade unknown-flag shape. *)
  assert (contains Cli.upgrade_help "opencode upgrade [flags] [<target>]");
  assert (contains Cli.machine_help "Manage remote machines");
  assert (contains Cli.pair_help "one-time links");
  List.iter
    (fun argv -> assert (Cli.run argv = 0))
    [
      [| "opencode"; "upgrade"; "--help" |];
      [| "opencode"; "update"; "--help" |];
      [| "opencode"; "uninstall"; "--help" |];
      [| "opencode"; "api"; "--help" |];
      [| "opencode"; "reload"; "--help" |];
      [| "opencode"; "machine"; "--help" |];
      [| "opencode"; "pair"; "--help" |];
      [| "opencode"; "auth"; "login"; "--help" |];
      [| "opencode"; "auth"; "logout"; "--help" |];
      [| "opencode"; "auth"; "export"; "--help" |];
      [| "opencode"; "auth"; "import"; "--help" |];
      [| "opencode"; "auth"; "switch"; "--help" |];
      [| "opencode"; "mcp"; "auth"; "--help" |];
      [| "opencode"; "mcp"; "logout"; "--help" |];
      [| "opencode"; "plugin"; "add"; "--help" |];
      [| "opencode"; "plugin"; "check"; "--help" |];
      [| "opencode"; "plugin"; "update"; "--help" |];
      [| "opencode"; "plugin"; "remove"; "--help" |];
      [| "opencode"; "machine"; "add"; "--help" |];
      [| "opencode"; "machine"; "list"; "--help" |];
      [| "opencode"; "machine"; "remove"; "--help" |];
      [| "opencode"; "machine"; "update"; "--help" |];
      [| "opencode"; "auth"; "definitelynotacommand"; "--help" |];
      [| "opencode"; "session"; "definitelynotacommand"; "--help" |];
      [| "opencode"; "debug"; "definitelynotacommand"; "--help" |];
      [| "opencode"; "mcp"; "definitelynotacommand"; "--help" |];
      [| "opencode"; "plugin"; "definitelynotacommand"; "--help" |];
      [| "opencode"; "service"; "definitelynotacommand"; "--help" |];
      [| "opencode"; "machine"; "definitelynotacommand"; "--help" |];
    ];
  List.iter
    (fun argv -> assert (Cli.run argv = 1))
    [
      [| "opencode"; "upgrade"; "--badflag" |];
      [| "opencode"; "update"; "--badflag" |];
      [| "opencode"; "api"; "--badflag" |];
      [| "opencode"; "api" |];
      [| "opencode"; "machine"; "--badflag" |];
      [| "opencode"; "machine"; "badcmd" |];
      [| "opencode"; "machine"; "add" |];
      [| "opencode"; "auth"; "badcmd" |];
      [| "opencode"; "session"; "badcmd" |];
      [| "opencode"; "plugin"; "add" |];
      [| "opencode"; "plugin"; "remove" |];
      [| "opencode"; "mcp"; "logout" |];
    ];
  (* upgrade/uninstall/api/reload/pair real execution: upgrade to the
     installed version skips without network, uninstall --dry-run
     only reports, invalid method and pair flag conflicts error. *)
  assert (
    Cli.run [| "opencode"; "upgrade"; "--method"; "curl"; Cli.version |] = 0);
  assert (Cli.run [| "opencode"; "update"; "-m"; "npm"; "v" ^ Cli.version |] = 0);
  assert (Cli.run [| "opencode"; "upgrade"; "--method"; "bogus" |] = 1);
  assert (Cli.run [| "opencode"; "uninstall"; "--dry-run" |] = 0);
  assert (
    Cli.run
      [| "opencode"; "pair"; "--remote"; "--url"; "https://example.com" |]
    = 1);
  assert (
    Cli.run
      [| "opencode"; "api"; "GET"; "/api/info"; "--server";
         "http://127.0.0.1:1" |]
    = 1);
  assert (
    Cli.run [| "opencode"; "reload"; "--server"; "http://127.0.0.1:1" |] = 1);
  (* Regression (live run hang): with a message argument, an open,
     silent socket stdin (spawn's default stdio) must not hold the
     run; read_piped_input gives up after the grace period. A pipe
     or a socket that delivers data is still read in full. *)
  let sock_a, sock_b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let started = Unix.gettimeofday () in
  assert (Cli.read_piped_input ~grace:0.2 ~has_message:true sock_a = None);
  assert (Unix.gettimeofday () -. started < 2.0);
  ignore (Unix.write_substring sock_b "extra context" 0 13);
  Unix.close sock_b;
  assert (
    Cli.read_piped_input ~grace:0.2 ~has_message:true sock_a
    = Some "extra context");
  Unix.close sock_a;
  let pipe_r, pipe_w = Unix.pipe () in
  let started = Unix.gettimeofday () in
  assert (Cli.read_piped_input ~grace:0.2 ~has_message:true pipe_r = None);
  assert (Unix.gettimeofday () -. started < 2.0);
  ignore (Unix.write_substring pipe_w "piped" 0 5);
  Unix.close pipe_w;
  assert (
    Cli.read_piped_input ~grace:0.2 ~has_message:true pipe_r = Some "piped");
  Unix.close pipe_r;
  (* Final wiring: --completions is global (wins over the command,
     --help wins over it, --version over a valid value); missing,
     invalid, empty and repeated values exit 1. *)
  List.iter
    (fun argv -> assert (Cli.run argv = 0))
    [
      [| "opencode"; "--completions"; "bash" |];
      [| "opencode"; "--completions=zsh" |];
      [| "opencode"; "run"; "--completions"; "fish" |];
      [| "opencode"; "--completions"; "bash"; "--help" |];
      [| "opencode"; "--version"; "--completions"; "bash" |];
    ];
  List.iter
    (fun argv -> assert (Cli.run argv = 1))
    [
      [| "opencode"; "--completions" |];
      [| "opencode"; "--completions"; "tcsh" |];
      [| "opencode"; "--completions=" |];
      [| "opencode"; "--completions"; "--help" |];
      [| "opencode"; "run"; "--completions" |];
      [| "opencode"; "--completions"; "bash"; "--completions"; "zsh" |];
    ];
  print_endline "test_cli ok"
