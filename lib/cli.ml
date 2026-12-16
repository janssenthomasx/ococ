(* Command surface mirrors opencode v2.5.1 (see docs/ALIGNMENT.md).
   Help text and flag names follow the original CLI; do not invent
   commands, flags, or output formats here. *)

let version = "2.5.1"

let global_flags =
  String.concat "\n"
    [
      "GLOBAL FLAGS";
      "  --help, -h                                                          Show help information";
      "  --version, -v                                                       Show version information";
      "  --wizard                                                            Start wizard mode for a command";
      "  --completions <bash|zsh|fish|powershell|sh|pwsh>                    Print shell completion script (choices: bash, zsh, fish, powershell, sh, pwsh)";
      "  --log-level <all|trace|debug|info|warn|warning|error|fatal|none>    Sets the minimum log level (choices: all, trace, debug, info, warn, warning, error, fatal, none)";
      "  --print-logs                                                        Print logs to stderr (server logs require --standalone)";
    ]

let server_global_flags =
  global_flags
  ^ "\n"
  ^ String.concat "\n"
      [
        "  --standalone                                                        Run with a private server instead of the background service";
        "  --server string                                                     Connect to a server URL instead of the background service";
      ]

let root_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  OpenCode command line interface";
      "";
      "USAGE";
      "  opencode <subcommand> [flags] [<directory>]";
      "";
      "ARGUMENTS";
      "  directory string    Directory to start OpenCode in (optional)";
      "";
      "FLAGS";
      "  --standalone            Run with a private server instead of the background service";
      "  --server string         Connect to a server URL instead of the background service";
      "  --auto                  Auto-approve permissions that are not explicitly denied";
      "  --continue, -c          Continue the last session";
      "  --session, -s string    Session ID to continue, or to create if it does not exist";
      "  --prompt, -p string     Prompt to use";
      "";
      global_flags;
      "";
      "SUBCOMMANDS";
      "  upgrade, update    Upgrade OpenCode to the latest or a specific version";
      "  uninstall          Uninstall OpenCode, keeping session data, configuration, and state";
      "  acp                Start an Agent Client Protocol server";
      "  api                Make a request to the running server";
      "  debug              Debugging and troubleshooting tools";
      "  auth               manage integrations and credentials";
      "  mcp                Manage MCP (Model Context Protocol) servers";
      "  plugin             Manage plugins";
      "  models             List all available models";
      "  stats              Show shareable usage statistics";
      "  mini               Start the minimal interactive interface";
      "  run                Run OpenCode with a message";
      "  session            Manage sessions";
      "  service            Manage the background server";
      "  reload             Reload configuration";
      "  machine            Manage remote machines";
      "  pair               Print one-time links to connect a browser or app";
      "  serve              Start the v2 API and web server";
      "";
    ]

let run_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Run OpenCode with a message";
      "";
      "USAGE";
      "  opencode run [flags] [<message...>]";
      "";
      "ARGUMENTS";
      "  message... string    Message to send (optional)";
      "";
      "FLAGS";
      "  --continue, -c            Continue the last session";
      "  --session, -s string      Session ID to continue, or to create if it does not exist";
      "  --fork                    Fork the session before continuing";
      "  --worktree, -w [=name]    Start a new session in a new git worktree, optionally with this name";
      "  --model, -m string        Model to use in the format provider/model#variant";
      "  --agent string            Agent to use";
      "  --format choice           Output format (choices: default, json)";
      "  --file, -f string         File to attach to the message";
      "  --title string            Session title";
      "  --archived                Create the session archived so it stays out of session lists (useful for scripted or CI runs)";
      "  --thinking                Show thinking blocks";
      "  --auto                    Auto-approve permissions that are not explicitly denied";
      "";
      server_global_flags;
      "";
    ]

let mini_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Start the minimal interactive interface";
      "";
      "USAGE";
      "  opencode mini [flags]";
      "";
      "FLAGS";
      "  --continue, -c            Continue the last session";
      "  --session, -s string      Session ID to continue, or to create if it does not exist";
      "  --fork                    Fork the session when continuing";
      "  --replay                  Restore session history on resume and resize (disable with --no-replay)";
      "  --replay-limit integer    Limit replay to the newest N messages (default: 200)";
      "  --model, -m string        Model to use in the format provider/model";
      "  --agent string            Agent to use";
      "  --prompt, -p string       Prompt to use";
      "";
      server_global_flags;
      "";
    ]

let debug_paths_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Show global paths (data, config, cache, state)";
      "";
      "USAGE";
      "  opencode debug paths [flags] [<name>]";
      "";
      "ARGUMENTS";
      "  name choice    Print only one path: db, home, data, config, cache, state, tmp, bin, log, repos (optional)";
      "";
      global_flags;
      "";
    ]

let help_text = root_help

let is_directory path =
  try Sys.is_directory path with Sys_error _ -> false

let has_help args = List.mem "--help" args || List.mem "-h" args

let has_version args = List.mem "--version" args || List.mem "-v" args

(* Flags taking a value in [run]/[mini]; parsing mirrors the original
   flag names. Unknown flags show the subcommand help, exit 1, like
   the original Effect CLI. *)
let value_flags =
  [
    "--session"; "-s"; "--model"; "-m"; "--agent"; "--format"; "--file";
    "-f"; "--title"; "--prompt"; "-p"; "--replay-limit"; "--server";
    "--log-level"; "--completions";
  ]

let bool_flags =
  [
    "--continue"; "-c"; "--fork"; "--archived"; "--thinking"; "--auto";
    "--standalone"; "--print-logs"; "--wizard"; "--replay"; "--no-replay";
    "--yolo"; "--dangerously-skip-permissions";
  ]

let rec parse_args ~help args message =
  match args with
  | [] -> Ok (List.rev message)
  | "--" :: rest -> Ok (List.rev_append message rest)
  | arg :: rest when List.mem arg bool_flags -> parse_args ~help rest message
  | arg :: _value :: rest when List.mem arg value_flags ->
      parse_args ~help rest message
  | arg :: _ when String.length arg > 0 && arg.[0] = '-' ->
      Error help
  | arg :: rest -> parse_args ~help rest (arg :: message)

let run_command args =
  if has_help args then begin
    print_string run_help;
    0
  end
  else if has_version args then begin
    print_endline ("opencode v" ^ version);
    0
  end
  else
    match parse_args ~help:run_help args [] with
    | Error help ->
        print_string help;
        1
    | Ok [] -> Repl.run ()
    | Ok message_parts ->
        let message = String.concat " " message_parts in
        let session = Session.create "ses_run" in
        Session.add_user session message;
        let reply = Repl.default_responder session message in
        Session.add_assistant session reply;
        print_endline reply;
        0

let mini_command args =
  if has_help args then begin
    print_string mini_help;
    0
  end
  else if has_version args then begin
    print_endline ("opencode v" ^ version);
    0
  end
  else
    match parse_args ~help:mini_help args [] with
    | Error help ->
        print_string help;
        1
    | Ok _ ->
        let options = ref Mini.default_options in
        let rec loop = function
          | [] -> ()
          | ("--continue" | "-c") :: rest ->
              options := { !options with Mini.continue_ = true };
              loop rest
          | "--fork" :: rest ->
              options := { !options with Mini.fork = true };
              loop rest
          | "--replay" :: rest ->
              options := { !options with Mini.replay = true };
              loop rest
          | "--no-replay" :: rest ->
              options := { !options with Mini.replay = false };
              loop rest
          | ("--session" | "-s") :: value :: rest ->
              options := { !options with Mini.session_id = Some value };
              loop rest
          | "--replay-limit" :: value :: rest ->
              options :=
                {
                  !options with
                  Mini.replay_limit = int_of_string_opt value;
                };
              loop rest
          | ("--model" | "-m") :: value :: rest ->
              options := { !options with Mini.model = Some value };
              loop rest
          | "--agent" :: value :: rest ->
              options := { !options with Mini.agent = Some value };
              loop rest
          | ("--prompt" | "-p") :: value :: rest ->
              options := { !options with Mini.prompt = Some value };
              loop rest
          | _ :: rest -> loop rest
        in
        loop args;
        let options =
          {
            !options with
            Mini.directory = Sys.getcwd ();
            Mini.version = version;
          }
        in
        Mini.run ~options (Session.create_new ())

let debug_paths_command args =
  if has_help args then begin
    print_string debug_paths_help;
    0
  end
  else if has_version args then begin
    print_endline ("opencode v" ^ version);
    0
  end
  else
    let paths = Global_paths.current () in
    match args with
    | [] ->
        List.iter
          (fun (key, value) ->
            Printf.printf "%-10s %s\n" key value)
          (Global_paths.entries paths);
        0
    | [ name ] -> (
        match Global_paths.get paths name with
        | Some value ->
            print_endline value;
            0
        | None ->
            print_string debug_paths_help;
            Printf.eprintf
              "\nERROR\n  Invalid value for argument <name>: \"%s\". Expected: \"db\" | \"home\" | \"data\" | \"config\" | \"cache\" | \"state\" | \"tmp\" | \"bin\" | \"log\" | \"repos\"\n"
              name;
            1)
    | _ ->
        print_string debug_paths_help;
        1

let debug_command = function
  | "paths" :: rest -> debug_paths_command rest
  | _ ->
      print_string root_help;
      1

let run argv =
  match Array.to_list argv with
  | [] -> 1
  | [ _ ] -> Tui.run (Session.create_new ())
  | _ :: ("--help" | "-h") :: _ ->
      print_string root_help;
      0
  | _ :: ("--version" | "-v") :: _ ->
      print_endline ("opencode v" ^ version);
      0
  | _ :: "run" :: rest -> run_command rest
  | _ :: "mini" :: rest -> mini_command rest
  | _ :: "debug" :: rest -> debug_command rest
  | _ :: arg :: _ when is_directory arg ->
      Sys.chdir arg;
      Tui.run (Session.create_new ())
  | _ :: _ ->
      print_string root_help;
      1
