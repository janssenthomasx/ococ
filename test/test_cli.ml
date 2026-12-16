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
  print_endline "test_cli ok"
