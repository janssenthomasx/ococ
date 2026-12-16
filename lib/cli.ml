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


let auth_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  manage integrations and credentials";
      "";
      "USAGE";
      "  opencode auth <subcommand> [flags]";
      "";
      server_global_flags;
      "";
      "SUBCOMMANDS";
      "  list      list integrations and credentials";
      "  login     connect an integration";
      "  logout    log out of a saved account";
      "  export    print stored credentials, including secrets, as JSON";
      "  import    import credentials exported by auth export";
      "  switch    switch the active account for an integration";
      "";
    ]

let auth_list_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  list integrations and credentials";
      "";
      "USAGE";
      "  opencode auth list [flags]";
      "";
      "FLAGS";
      "  --format choice    Output format (choices: default, json)";
      "";
      server_global_flags;
      "";
    ]

let models_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  List all available models";
      "";
      "USAGE";
      "  opencode models [flags]";
      "";
      server_global_flags;
      "";
    ]

let session_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Manage sessions";
      "";
      "USAGE";
      "  opencode session <subcommand> [flags]";
      "";
      server_global_flags;
      "";
      "SUBCOMMANDS";
      "  list      List top-level sessions in the current project, newest first";
      "  delete    Delete a session and its child sessions";
      "  export    Export session data as JSON";
      "  import    Import session data from a JSON file or URL";
      "";
    ]

let session_list_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  List top-level sessions in the current project, newest first";
      "";
      "USAGE";
      "  opencode session list [flags]";
      "";
      "FLAGS";
      "  --max-count, -n integer    Limit to N most recent sessions (default: 100)";
      "  --format choice            Output format (choices: table, json)";
      "";
      server_global_flags;
      "";
    ]

let session_delete_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Delete a session and its child sessions";
      "";
      "USAGE";
      "  opencode session delete [flags] <sessionID>";
      "";
      "ARGUMENTS";
      "  sessionID string    Session ID to delete";
      "";
      server_global_flags;
      "";
    ]

let session_export_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Export session data as JSON";
      "";
      "USAGE";
      "  opencode session export [flags] [<session>]";
      "";
      "ARGUMENTS";
      "  session string    Session ID to export (optional)";
      "";
      "FLAGS";
      "  --sanitize    Redact sensitive transcript and file data";
      "";
      server_global_flags;
      "";
    ]

let session_import_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Import session data from a JSON file or URL";
      "";
      "USAGE";
      "  opencode session import [flags] <file>";
      "";
      "ARGUMENTS";
      "  file string    JSON file or URL to import";
      "";
      "FLAGS";
      "  --directory string    Directory in which to import the session";
      "";
      server_global_flags;
      "";
    ]

let debug_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Debugging and troubleshooting tools";
      "";
      "USAGE";
      "  opencode debug <subcommand> [flags]";
      "";
      global_flags;
      "";
      "SUBCOMMANDS";
      "  agents       List all agents";
      "  config       List configuration sources";
      "  heap-dump    Write a heap snapshot of the running server and print its path";
      "  paths        Show global paths (data, config, cache, state)";
      "";
    ]

let acp_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Start an Agent Client Protocol server";
      "";
      "USAGE";
      "  opencode acp [flags]";
      "";
      "FLAGS";
      "  --login    Run auth login instead of starting the server";
      "";
      global_flags;
      "";
    ]

let stats_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Show shareable usage statistics";
      "";
      "USAGE";
      "  opencode stats [flags]";
      "";
      "FLAGS";
      "  --days integer      Show the last N days; 0 means today";
      "  --year integer      Show a calendar year";
      "  --all               Show lifetime statistics";
      "  --project string    Filter by project ID, or use \".\" for the current project";
      "  --models            Show model usage";
      "  --tools             Show tool reliability";
      "  --cost              Show cost and token details";
      "  --full              Show every detailed section";
      "  --limit integer     Number of rows in detailed sections";
      "  --json              Output statistics as JSON";
      "";
      server_global_flags;
      "";
    ]

let debug_agents_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  List all agents";
      "";
      "USAGE";
      "  opencode debug agents [flags]";
      "";
      server_global_flags;
      "";
    ]

let debug_config_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  List configuration sources";
      "";
      "USAGE";
      "  opencode debug config [flags]";
      "";
      server_global_flags;
      "";
    ]

let debug_heap_dump_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Write a heap snapshot of the running server and print its path";
      "";
      "USAGE";
      "  opencode debug heap-dump [flags]";
      "";
      "FLAGS";
      "  --directory string    Directory to write the snapshot into instead of the server's log directory";
      "";
      global_flags;
      "  --server string                                                     Connect to a server URL instead of the background service";
      "";
    ]

let service_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Manage the background server";
      "";
      "USAGE";
      "  opencode service <subcommand> [flags]";
      "";
      global_flags;
      "";
      "SUBCOMMANDS";
      "  start      Start the background server";
      "  restart    Restart the background server";
      "  status     Show background server status";
      "  stop       Stop the background server";
      "  get        Get service configuration";
      "  set        Set service configuration";
      "  unset      Unset service configuration";
      "";
    ]

let service_simple_help description name =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  " ^ description;
      "";
      "USAGE";
      "  opencode service " ^ name ^ " [flags]";
      "";
      global_flags;
      "";
    ]

let service_get_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Get service configuration";
      "";
      "USAGE";
      "  opencode service get [flags] [<key>] [<name>]";
      "";
      "ARGUMENTS";
      "  key string     Service setting or env (optional)";
      "  name string    Environment variable name (optional)";
      "";
      global_flags;
      "";
    ]

let service_set_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Set service configuration";
      "";
      "USAGE";
      "  opencode service set [flags] <key> <value> [<env-value>]";
      "";
      "ARGUMENTS";
      "  key string          Service setting or env";
      "  value string        Setting value or environment variable name";
      "  env-value string    Environment variable value (optional)";
      "";
      global_flags;
      "";
    ]

let service_unset_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Unset service configuration";
      "";
      "USAGE";
      "  opencode service unset [flags] <key> [<name>]";
      "";
      "ARGUMENTS";
      "  key string     Service setting or env";
      "  name string    Environment variable name (optional)";
      "";
      global_flags;
      "";
    ]

let serve_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Start the v2 API and web server";
      "";
      "USAGE";
      "  opencode serve [flags]";
      "";
      "FLAGS";
      "  --hostname string    ";
      "  --port integer       ";
      "  --cors string        Additional allowed CORS origin (repeat for multiple origins)";
      "  --service            ";
      "  --stdio              ";
      "";
      global_flags;
      "";
    ]

let mcp_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Manage MCP (Model Context Protocol) servers";
      "";
      "USAGE";
      "  opencode mcp <subcommand> [flags]";
      "";
      global_flags;
      "";
      "SUBCOMMANDS";
      "  list      List configured MCP servers and their status";
      "  add       Add an MCP server to your configuration";
      "  auth      Authenticate with an OAuth-capable remote MCP server";
      "  logout    Remove stored OAuth credentials for an MCP server";
      "";
    ]

let mcp_list_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  List configured MCP servers and their status";
      "";
      "USAGE";
      "  opencode mcp list [flags]";
      "";
      server_global_flags;
      "";
    ]

let mcp_add_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Add an MCP server to your configuration";
      "";
      "USAGE";
      "  opencode mcp add [flags] <name> [<command...>]";
      "";
      "ARGUMENTS";
      "  name string          Name of the MCP server";
      "  command... string    Command and arguments for a local server, passed after -- (optional)";
      "";
      "FLAGS";
      "  --url string          URL for a remote MCP server";
      "  --header key=value    HTTP header for a remote server, as name=value";
      "  --env key=value       Environment variable for a local server, as name=value";
      "  --global              Write to the global config instead of the project config";
      "";
      global_flags;
      "";
    ]

let plugin_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Manage plugins";
      "";
      "USAGE";
      "  opencode plugin <subcommand> [flags]";
      "";
      global_flags;
      "";
      "SUBCOMMANDS";
      "  list      List plugins";
      "  add       Install a plugin and add it to the global configuration";
      "  check     Check package plugins for updates";
      "  update    Update package plugins";
      "  remove    Remove a plugin from global configuration";
      "";
    ]

let plugin_list_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  List plugins";
      "";
      "USAGE";
      "  opencode plugin list [flags]";
      "";
      "FLAGS";
      "  --builtin    Include built-in server plugins";
      "";
      server_global_flags;
      "";
    ]

let upgrade_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Upgrade OpenCode to the latest or a specific version";
      "";
      "USAGE";
      "  opencode upgrade [flags] [<target>]";
      "";
      "ARGUMENTS";
      "  target string    Version to upgrade to (with or without a leading v) (optional)";
      "";
      "FLAGS";
      "  --method, -m choice    Installation method to use (choices: curl, npm, pnpm, bun, yarn, vp, brew, winget)";
      "";
      global_flags;
      "";
    ]

let uninstall_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Uninstall OpenCode, keeping session data, configuration, and state";
      "";
      "USAGE";
      "  opencode uninstall [flags]";
      "";
      "FLAGS";
      "  --dry-run      Show what would be removed without removing";
      "  --force, -f    Skip confirmation prompts";
      "";
      global_flags;
      "";
    ]

let api_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Make a request to the running server";
      "";
      "USAGE";
      "  opencode api [flags] <operation | method path...>";
      "";
      "ARGUMENTS";
      "  operation | method path... string OpenAPI operation ID, or an HTTP method followed by a path";
      "";
      "FLAGS";
      "  --data, -d string      Request body";
      "  --header, -H string    Request header in name:value form";
      "  --param key=value      OpenAPI path or query parameter";
      "";
      server_global_flags;
      "";
    ]

let reload_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Reload configuration";
      "";
      "USAGE";
      "  opencode reload [flags]";
      "";
      server_global_flags;
      "";
    ]

let machine_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Manage remote machines";
      "";
      "USAGE";
      "  opencode machine <subcommand> [flags]";
      "";
      server_global_flags;
      "";
      "SUBCOMMANDS";
      "  add       Add a machine and print a one-time join string";
      "  list      List machines";
      "  remove    Remove a machine";
      "  update    Update a machine's worker";
      "";
    ]

let pair_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Print one-time links to connect a browser or app";
      "";
      "USAGE";
      "  opencode pair [flags]";
      "";
      "FLAGS";
      "  --url string    Use an external HTTP(S) server URL in pairing links";
      "  --remote        Pair through the OpenTunnel remote address, enabling remote access if needed (exposes the server to the internet)";
      "  --yes, -y       Accept exposing the server to the internet when --remote enables remote access for the first time (required without an interactive terminal)";
      "";
      global_flags;
      "";
    ]

let auth_login_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  connect an integration";
      "";
      "USAGE";
      "  opencode auth login [flags] [<target>]";
      "";
      "ARGUMENTS";
      "  target string    Integration ID, name, or well-known provider URL (optional)";
      "";
      "FLAGS";
      "  --method string    Authentication method ID";
      "  --answer string    Provider form answer (key=value; repeat for multiple fields)";
      "";
      server_global_flags;
      "";
    ]

let auth_logout_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  log out of a saved account";
      "";
      "USAGE";
      "  opencode auth logout [flags] [<target>] [<credential>]";
      "";
      "ARGUMENTS";
      "  target string        Integration ID or name (optional)";
      "  credential string    Credential ID or label (opens an account picker when omitted) (optional)";
      "";
      server_global_flags;
      "";
    ]

let auth_export_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  print stored credentials, including secrets, as JSON";
      "";
      "USAGE";
      "  opencode auth export [flags] [<target>]";
      "";
      "ARGUMENTS";
      "  target string    Integration ID or name (exports every integration when omitted) (optional)";
      "";
      server_global_flags;
      "";
    ]

let auth_import_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  import credentials exported by auth export";
      "";
      "USAGE";
      "  opencode auth import [flags] [<file>]";
      "";
      "ARGUMENTS";
      "  file string    JSON file to import (reads stdin when omitted) (optional)";
      "";
      server_global_flags;
      "";
    ]

let auth_switch_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  switch the active account for an integration";
      "";
      "USAGE";
      "  opencode auth switch [flags] [<target>] [<credential>]";
      "";
      "ARGUMENTS";
      "  target string        Integration ID or name (optional)";
      "  credential string    Credential ID or label (opens an account picker when omitted) (optional)";
      "";
      server_global_flags;
      "";
    ]

let mcp_auth_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Authenticate with an OAuth-capable remote MCP server";
      "";
      "USAGE";
      "  opencode mcp auth [flags] [<name>]";
      "";
      "ARGUMENTS";
      "  name string    Name of the MCP server (optional)";
      "";
      server_global_flags;
      "";
    ]

let mcp_logout_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Remove stored OAuth credentials for an MCP server";
      "";
      "USAGE";
      "  opencode mcp logout [flags] <name>";
      "";
      "ARGUMENTS";
      "  name string    Name of the MCP server";
      "";
      server_global_flags;
      "";
    ]

let plugin_add_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Install a plugin and add it to the global configuration";
      "";
      "USAGE";
      "  opencode plugin add [flags] <package>";
      "";
      "ARGUMENTS";
      "  package string    npm registry or Git package specifier";
      "";
      global_flags;
      "";
    ]

let plugin_check_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Check package plugins for updates";
      "";
      "USAGE";
      "  opencode plugin check [flags] [<target>]";
      "";
      "ARGUMENTS";
      "  target string    Configured package target (optional)";
      "";
      server_global_flags;
      "";
    ]

let plugin_update_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Update package plugins";
      "";
      "USAGE";
      "  opencode plugin update [flags] [<target>]";
      "";
      "ARGUMENTS";
      "  target string    Configured package target; omit to update all outdated plugins (optional)";
      "";
      server_global_flags;
      "";
    ]

let plugin_remove_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Remove a plugin from global configuration";
      "";
      "USAGE";
      "  opencode plugin remove [flags] <package>";
      "";
      "ARGUMENTS";
      "  package string    configured package specifier";
      "";
      global_flags;
      "";
    ]

let machine_add_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Add a machine and print a one-time join string";
      "";
      "USAGE";
      "  opencode machine add [flags] <name>";
      "";
      "ARGUMENTS";
      "  name string    Name of the machine";
      "";
      "FLAGS";
      "  --url string    Use an external HTTP(S) server URL in the join string";
      "  --replace       Replace the key of an already-paired machine";
      "";
      server_global_flags;
      "";
    ]

let machine_list_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  List machines";
      "";
      "USAGE";
      "  opencode machine list [flags]";
      "";
      server_global_flags;
      "";
    ]

let machine_remove_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Remove a machine";
      "";
      "USAGE";
      "  opencode machine remove [flags] <name>";
      "";
      "ARGUMENTS";
      "  name string    Name of the machine";
      "";
      server_global_flags;
      "";
    ]

let machine_update_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Update a machine's worker";
      "";
      "USAGE";
      "  opencode machine update [flags] [<name>]";
      "";
      "ARGUMENTS";
      "  name string    Name of the machine (optional)";
      "";
      "FLAGS";
      "  --all          Update every online machine";
      "  --to string    Worker version to update to, such as 0.2.0 (default: the one this server recommends)";
      "  --force        Stop running commands and port forwards instead of waiting for them";
      "  --wait         Wait until each machine reconnects on the new version";
      "";
      server_global_flags;
      "";
    ]

let help_text = root_help

let is_directory path =
  try Sys.is_directory path with Sys_error _ -> false

let has_help args = List.mem "--help" args || List.mem "-h" args

let has_version args = List.mem "--version" args || List.mem "-v" args

(* Effect CLI error shape: help on stdout, blank line + ERROR block
   on stderr, exit 1 (verified against the original binary). *)
let error_exit help message =
  print_string help;
  Printf.eprintf "\nERROR\n  %s\n" message;
  1

let print_version () =
  print_endline ("opencode v" ^ version);
  0

(* --- generic flag parsing for the wired subcommands --- *)

type parsed = {
  values : (string * string) list;
  bools : string list;
  positionals : string list;
}

let global_value_flags =
  [ ("--server", "--server"); ("--log-level", "--log-level");
    ("--completions", "--completions") ]

let global_bool_flags = [ "--standalone"; "--print-logs"; "--wizard" ]

let split_eq arg =
  match String.index_opt arg '=' with
  | Some i when i > 0 ->
      (String.sub arg 0 i, Some (String.sub arg (i + 1) (String.length arg - i - 1)))
  | _ -> (arg, None)

let parse_spec ?(server_flags = true) ~command ~value_flags ~bool_flags args =
  let value_flags =
    value_flags
    @ (if server_flags then global_value_flags
       else
         List.filter
           (fun (name, _) -> name <> "--server")
           global_value_flags)
  in
  let bool_flags =
    bool_flags
    @ (if server_flags then global_bool_flags
       else List.filter (fun name -> name <> "--standalone") global_bool_flags)
  in
  let rec loop values bools pos = function
    | [] -> Ok { values = List.rev values; bools = List.rev bools; positionals = List.rev pos }
    | "--" :: rest ->
        Ok { values = List.rev values; bools = List.rev bools;
             positionals = List.rev pos @ rest }
    | arg :: rest ->
        let name, inline = split_eq arg in
        (match List.assoc_opt name value_flags with
         | Some canonical -> (
             match inline with
             | Some value -> loop ((canonical, value) :: values) bools pos rest
             | None -> (
                 match rest with
                 | value :: rest' ->
                     loop ((canonical, value) :: values) bools pos rest'
                 | [] -> Error ("Missing value for flag " ^ canonical)))
         | None ->
             if List.mem name bool_flags then
               loop values (name :: bools) pos rest
             else if String.length arg > 1 && arg.[0] = '-' && arg <> "-" then
               Error
                 (Printf.sprintf "Unrecognized flag: %s in command %s" name
                    command)
             else loop values bools (arg :: pos) rest)
  in
  loop [] [] [] args

let value_of parsed name = List.assoc_opt name parsed.values
let has_bool parsed name = List.mem name parsed.bools

(* Help/flag surface for commands whose execution is not wired yet:
   --help and unknown-flag shapes match the original binary; a real
   invocation reports unavailability instead of inventing behavior. *)
let stub_command ~help ~command ?(server_flags = true) ~value_flags
    ~bool_flags ?required args =
  if has_help args then begin
    print_string help;
    0
  end
  else if has_version args then print_version ()
  else
    match parse_spec ~server_flags ~command ~value_flags ~bool_flags args with
    | Error message -> error_exit help message
    | Ok parsed -> (
        match (required, parsed.positionals) with
        | Some name, [] ->
            error_exit help ("Missing required argument: " ^ name)
        | _ ->
            prerr_endline (command ^ " is not available in this build");
            1)

(* Unknown subcommand: --help wins over the error and prints the
   parent help (verified against the original binary). *)
let parent_help_wins known = function
  | arg :: _ when List.mem arg known -> false
  | args -> has_help args

(* --- runtime context: config + sqlite-backed stores --- *)

type context = {
  config : Config.t;
  config_entries : Config_load.entry list;
  wired : Store_wiring.t option;
  store : Session_store.t;
  credentials : Credential.store;
  catalog : Models_catalog.catalog;
  connected : bool;
  connected_ids : string list;
  agents : Agent.registry;
}

(* App identity for the companion request headers the gateway
   requires (User-Agent opencode/<channel>/<version>/<client> and
   x-opencode-client): channel is the release channel of this
   build, client follows OPENCODE_CLIENT as in server-process.ts. *)
(* Build-time identity (cli/script/build.ts, script/src/index.ts):
   a release build embeds channel "latest" and artifact "cli", so
   the User-Agent is opencode/latest/<version>/cli and
   x-opencode-client is "cli" unless OPENCODE_CLIENT overrides it
   (server-process.ts: process.env.OPENCODE_CLIENT ?? artifact). *)
let app_channel = "latest"

let app_name () =
  match Sys.getenv_opt "OPENCODE_CLIENT" with
  | Some name -> name
  | None -> "cli"

let user_agent () =
  Printf.sprintf "opencode/%s/%s/%s" app_channel version (app_name ())

(* server-process.ts truthy(): only "1" / "true" (any case). *)
let truthy_env name =
  match Sys.getenv_opt name with
  | Some value -> value = "1" || String.lowercase_ascii value = "true"
  | None -> false

let env_nonempty name =
  match Sys.getenv_opt name with
  | Some value when value <> "" -> Some value
  | _ -> None

(* Models catalog through Catalog_fetch, wired as server-process.ts
   wires ModelsDev options: OPENCODE_MODELS_URL source,
   OPENCODE_MODELS_PATH file, OPENCODE_DISABLE_MODELS_FETCH fetch
   switch. Populate precedence is file > pending > KV cache >
   bundled > fetch; a stale cache is refreshed (TTL/ETag inside
   Catalog_fetch) and a refreshed catalog replaces the populated
   one. Offline with no cache the catalog is empty and configured
   providers still apply, instead of failing the command. The
   original refreshes in the background on the TTL; this shell is
   synchronous, so a stale cache refreshes inline. *)
let load_catalog (paths : Global_paths.t) =
  let options =
    {
      (Catalog_fetch.default_options ~app_version:version
         ~user_agent:(user_agent ()) ~cache_dir:paths.cache) with
      Catalog_fetch.source =
        Option.value (env_nonempty "OPENCODE_MODELS_URL")
          ~default:Models_catalog.default_source;
      file = env_nonempty "OPENCODE_MODELS_PATH";
      fetch_enabled = not (truthy_env "OPENCODE_DISABLE_MODELS_FETCH");
    }
  in
  let fetch = Catalog_fetch.create options in
  match Catalog_fetch.get fetch with
  | Error _ -> []
  | Ok base ->
      if options.file = None && options.fetch_enabled && base <> [] then
        match Catalog_fetch.refresh fetch with
        | Catalog_fetch.Refreshed_catalog catalog -> catalog
        | _ -> base
      else base

let load_context () =
  let paths = Global_paths.current () in
  let start = Sys.getcwd () in
  let config, config_entries =
    try
      let sources = Config_discovery.discover ~paths ~start () in
      let loaded = Config_load.load ~paths ~sources ~start () in
      (loaded.Config_load.config, loaded.Config_load.entries)
    with _ -> (Config.empty, [])
  in
  (* Store_wiring owns the sqlite load/persist path (migration
     checks, session/credential caches); fall back to empty
     in-memory stores only when the database cannot be opened. *)
  let wired =
    match
      Store_wiring.open_default
        ~location:(Store_wiring.default_location ~version start)
        ()
    with
    | Ok wired -> Some wired
    | Error _ -> None
  in
  let store, credentials =
    match wired with
    | Some wired -> (Store_wiring.sessions wired, Store_wiring.credentials wired)
    | None -> (Session_store.create_store (), Credential.create_store ())
  in
  let connected_ids =
    List.sort_uniq String.compare
      (List.map
         (fun (entry : Credential.entry) -> entry.integration_id)
         (Credential.all credentials))
  in
  let connected = List.mem Free_models.provider_id connected_ids in
  (* Catalog: models.dev base through Catalog_fetch (populate /
     refresh / KV cache, offline falls back to cache or empty),
     prepared like the models-dev plugin, configured
     providers/models overlaid, then the free-model transforms so
     signed-out opencode free models are enabled with the public
     key and paid opencode models are disabled. *)
  let catalog =
    let base = Models_catalog.prepare (load_catalog paths) in
    let overlaid, _configured = Models_catalog.apply_config base config in
    Free_models.prepare ~getenv:Sys.getenv_opt ~connected overlaid
  in
  let agents =
    Agent.apply_config ~home:paths.home
      (Agent.registry_of (Agent.builtins ~home:paths.home ()))
      config
  in
  {
    config;
    config_entries;
    wired;
    store;
    credentials;
    catalog;
    connected;
    connected_ids;
    agents;
  }

let close_context ctx =
  match ctx.wired with Some wired -> Store_wiring.close wired | None -> ()

let project_id_of directory = Project_id.resolve directory

let persist_session ctx session =
  match ctx.wired with
  | None -> ()
  | Some wired -> ignore (Store_wiring.put_session wired session)

let recent_model ctx =
  Session_store.list ctx.store ~parent:Session_store.Root ~limit:50 ()
  |> List.find_map (fun (session : Session.t) -> session.model)

(* Free_models.default over the usable catalog: configured, then
   recent session model, then first available (preferred free when
   signed out). *)
let default_model_ref ctx : Message.model_ref option =
  let recent =
    Option.map
      (fun (ref : Message.model_ref) -> (ref.providerID, ref.id))
      (recent_model ctx)
  in
  Free_models.default_model ~getenv:Sys.getenv_opt ~connected:ctx.connected
    ~connected_ids:ctx.connected_ids ~configured:ctx.config.Config.model
    ~recent ctx.catalog
  |> Option.map (fun (model : Models_catalog.model_info) ->
         {
           Message.id = model.model_id;
           providerID = model.provider_id;
           variant = None;
         })

let runner_config ?session ctx =
  let recent =
    Option.map
      (fun (ref : Message.model_ref) ->
        {
          Model_ref.provider_id = ref.providerID;
          model_id = ref.id;
          variant = ref.variant;
        })
      (recent_model ctx)
  in
  Runner_provider.create ~catalog:ctx.catalog ~credentials:ctx.credentials
    ~getenv:Sys.getenv_opt ?configured_model:ctx.config.Config.model
    ?recent_model:recent ~app_name:(app_name ()) ~app_version:version
    ~app_channel ~project_id:(project_id_of (Sys.getcwd ()))
    ?parent_session_id:
      (Option.bind session (fun (session : Session.t) -> session.parentID))
    ()

let agent_info ctx agent_id =
  match Agent.resolve ctx.agents (Some agent_id) with
  | Some agent -> agent
  | None -> (
      match Agent.selected_default ctx.agents with
      | Some agent -> agent
      | None -> Agent.default_info agent_id)


(* System prompt assembly (session/model-request.ts baseTranscript +
   session/context.ts instruction order): baseline prompt with tool
   guidance (or agent.system), then initial instructions in source
   order -- skills, discovery (AGENTS.md), builtins (date +
   environment), agent instructions last. Provider prompt
   optimization is applied by the runner once the model resolves. *)
let system_parts_for ctx agent =
  let paths = Global_paths.current () in
  let directory = Sys.getcwd () in
  let skills =
    let sources =
      Instructions.resolve_sources
        ~config_directories:
          [ paths.config; Filename.concat directory ".opencode" ]
        ~configured:(Option.value ctx.config.Config.skills ~default:[])
        ~home:paths.home ~location:directory
    in
    Instructions.load_skills sources
    |> Instructions.available
         (Permission.from_rules [ agent.Agent.permissions ])
  in
  let skill_instructions =
    if
      List.exists
        (fun (skill : Instructions.skill) ->
          skill.description <> None && skill.autoinvoke <> Some false)
        skills
    then [ Instructions.render_guidance skills ]
    else []
  in
  let discovery =
    match
      Instructions.load ~paths ~start:directory ~root:directory
        ~configured:
          (Option.value ctx.config.Config.instructions ~default:[])
        ()
    with
    | Ok files when files <> [] -> [ Instructions.render files ]
    | _ -> []
  in
  let builtins =
    System_prompt.builtin_instructions ~directory
      ~project_directory:directory
      ~git:(System_prompt.is_git_directory directory) ~tmp:paths.tmp
  in
  let agent_instructions =
    match Agent.instruction_texts agent with
    | Some texts -> [ texts.Agent.active ]
    | None -> []
  in
  Agent.system_parts
    ~default_prompt:(System_prompt.make Tool_loop.names)
    agent
    ~initial_instructions:
      (skill_instructions @ discovery @ builtins @ agent_instructions)

(* One provider turn through Runner_routing: model selection
   (explicit, agent, history, configured, free default), credential
   resolution, companion headers and the wire transport all live
   there, with Chat/Messages delegating to Runner_provider and
   Responses/Gemini/Bedrock/Vertex packages routed to their own
   adapters; callers keep their own event rendering/settlement.
   Run, root TUI and ACP all share this turn. *)
let stream_turn ctx ~session ~agent_id ~model ~emit =
  let agent = agent_info ctx agent_id in
  let request : Session_runner.request =
    {
      session_id = session.Session.id;
      agent;
      model;
      step = 1;
      attempt = 1;
      last_step = false;
      system = system_parts_for ctx agent;
      history = Session.history session;
    }
  in
  match Runner_routing.stream ~on_event:emit (runner_config ~session ctx) request with
  | Ok _ -> Ok ()
  | Error error -> Error error.Session_runner.error.message

let empty_model_ref : Message.model_ref =
  { id = ""; providerID = ""; variant = None }

(* Configured providers from config, plus every provider with a
   stored credential or a present known env var. No default
   provider/model is invented. *)
let known_provider_ids =
  [
    "opencode"; "anthropic"; "openai"; "google"; "google-vertex";
    "github-copilot"; "azure"; "amazon-bedrock"; "openrouter"; "groq";
    "mistral"; "xai"; "deepseek"; "bifrost"; "kong"; "litellm";
    "portkey"; "databricks"; "neon"; "cloudflare-workers-ai";
    "snowflake-cortex";
  ]

let configured_providers ctx =
  Option.value ctx.config.Config.providers ~default:[]

let provider_env_names ctx provider_id =
  let configured =
    match List.assoc_opt provider_id (configured_providers ctx) with
    | Some provider -> provider.Config.env
    | None -> None
  in
  Provider_env.env_names ?configured provider_id

let integrations ctx =
  let ids =
    List.sort_uniq String.compare
      (known_provider_ids
      @ List.map fst (configured_providers ctx)
      @ List.map
          (fun (entry : Credential.entry) -> entry.integration_id)
          (Credential.all ctx.credentials))
  in
  List.map
    (fun id ->
      let name =
        match List.assoc_opt id (configured_providers ctx) with
        | Some { Config.name = Some name; _ } -> name
        | _ -> id
      in
      Auth_models.integration_of_store ~store:ctx.credentials ~id ~name
        ~env_names:(provider_env_names ctx id) ~getenv:Sys.getenv_opt)
    ids

(* Configured providers.<id>.models are listed alongside the
   usable catalog models (signed out, the opencode free models). *)
let configured_models ctx =
  List.concat_map
    (fun (provider_id, provider) ->
      match provider.Config.models with
      | None -> []
      | Some models ->
          List.map
            (fun (id, _) -> { Auth_models.provider_id; id })
            models)
    (configured_providers ctx)

(* --- run --- *)

let read_fd_all fd =
  let buf = Buffer.create 1024 in
  let chunk = Bytes.create 4096 in
  let rec go () =
    match Unix.read fd chunk 0 (Bytes.length chunk) with
    | 0 -> Buffer.contents buf
    | n ->
        Buffer.add_subbytes buf chunk 0 n;
        go ()
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> go ()
  in
  go ()

(* run.ts + util/io.ts readStdinIfReady: with a message argument,
   stdin is extra context, read only if it has data or ends within
   the 1000ms grace, otherwise left unread so the open, silent
   stdin that spawn's default stdio gives a child cannot hold the
   run. The original reads a FIFO/file in full however slow its
   producer, but a spawn pipe is indistinguishable from a shell
   pipe here, so the grace applies to pipes too; once data starts
   within the grace the input is still read in full, and a
   redirected file is always immediately readable. Without a
   message argument stdin is the message and is read in full. *)
let piped_input_grace_seconds = 1.0

let read_piped_input ?(grace = piped_input_grace_seconds) ~has_message fd =
  let some_of text = match text with "" -> None | text -> Some text in
  if not has_message then some_of (read_fd_all fd)
  else
    match Unix.select [ fd ] [] [] grace with
    | [], _, _ -> None
    | _ -> some_of (read_fd_all fd)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> None

(* Run turn: Runner_routing over the session history run_cmd just
   admitted; explicit -m wins, otherwise selection falls through
   agent/history/configured to the free default. *)
let run_transport ctx (request : Run_cmd.request) emit =
  match Session_store.get ctx.store request.session_id with
  | None -> Error ("Session not found: " ^ request.session_id)
  | Some session ->
      stream_turn ctx ~session ~agent_id:request.agent
        ~model:(Option.value request.model ~default:empty_model_ref)
        ~emit

let run_command args =
  if has_help args then begin
    print_string run_help;
    0
  end
  else if has_version args then print_version ()
  else
    match Run_cmd.parse args with
    | Error message ->
        let message =
          if String.length message > 14 && String.sub message 0 14 = "Unknown flag: "
          then
            "Unrecognized flag: "
            ^ String.sub message 14 (String.length message - 14)
            ^ " in command opencode run"
          else if
            String.length message > 16
            && String.sub message 0 16 = "Invalid format: "
          then
            let rest =
              String.sub message 16 (String.length message - 16)
            in
            let value =
              match String.index_opt rest ' ' with
              | Some i -> String.sub rest 0 i
              | None -> rest
            in
            Printf.sprintf
              "Invalid value for flag --format: \"%s\". Expected: \"default\" | \"json\""
              value
          else message
        in
        error_exit run_help message
    | Ok options ->
        let ctx = load_context () in
        let piped =
          if Unix.isatty Unix.stdin then None
          else
            read_piped_input
              ~has_message:
                (String.concat " " options.Run_cmd.message <> "")
              Unix.stdin
        in
        let sink : Run_cmd.sink =
          {
            stdout = print_string;
            stderr = prerr_string;
            is_tty = Unix.isatty Unix.stdout;
          }
        in
        let outcome =
          Run_cmd.execute ~store:ctx.store
            ~transport:(run_transport ctx) ~sink ?piped options
        in
        (match outcome.Run_cmd.session_id with
         | Some session_id -> (
             match Session_store.get ctx.store session_id with
             | Some session -> persist_session ctx session
             | None -> ())
         | None -> ());
        close_context ctx;
        outcome.exit_code

(* --- mini / root TUI --- *)

(* Mini terminal loop over Mini_live: split-footer repaint exactly
   as Mini.run (append-only settled scrollback, live entries +
   blocker/prompt footer repainted in place, no alternate screen),
   but submits run a real turn through Mini_live.run with
   transport_of_runner (Runner_routing: catalog/auth resolution,
   companion headers, package protocol routing, streaming).
   Enter is intercepted before Mini_live.step_key because step_key
   already begins the prompt; Mini_live.run owns submit -> queue ->
   stream -> settle -> promote, repainting via on_frame. *)
let mini_live_terminal ctx ~options session =
  match Mini.validate_options options with
  | Error message -> Mini.fail message
  | Ok () ->
      if not (Unix.isatty Unix.stdout) then
        Mini.fail "opencode mini requires a TTY stdout"
      else
        let piped =
          if Unix.isatty Unix.stdin then None
          else Some (Mini.read_all_stdin ())
        in
        let initial = Mini.merge_input piped options.Mini.prompt in
        let input_fd, close_input =
          if Unix.isatty Unix.stdin then (Unix.stdin, fun () -> ())
          else
            try
              let fd = Unix.openfile "/dev/tty" [ Unix.O_RDONLY ] 0 in
              (fd, fun () -> Unix.close fd)
            with Unix.Unix_error _ -> (Unix.stdin, fun () -> ())
        in
        if (not (Unix.isatty Unix.stdin)) && input_fd = Unix.stdin then
          Mini.fail "opencode mini requires a controlling terminal for input"
        else begin
          let options =
            if options.Mini.directory = "" then
              { options with Mini.directory = Sys.getcwd () }
            else options
          in
          (* No --model: footer/request model is the resolved
             default (configured -> recent -> free), as root TUI. *)
          let options =
            match options.Mini.model with
            | Some _ -> options
            | None -> (
                match default_model_ref ctx with
                | Some ref ->
                    {
                      options with
                      Mini.model =
                        Some
                          (ref.Message.providerID ^ "/" ^ ref.Message.id
                          ^
                          match ref.Message.variant with
                          | Some variant -> "#" ^ variant
                          | None -> "");
                    }
                | None -> options)
          in
          let config = runner_config ~session ctx in
          let transport (request : Mini_live.request) emit ask =
            let agent = agent_info ctx request.agent in
            Mini_live.transport_of_runner ~config ~agent
              ~system:(system_parts_for ctx agent)
              session request emit ask
          in
          let state = ref (Mini_live.create ~options session) in
          let printed = ref 0 in
          let frame_height = ref 0 in
          let drop n list =
            List.filteri (fun i _ -> i >= n) list
          in
          let paint () =
            let width, height = Mini.terminal_size () in
            let settled =
              Mini.scrollback_lines ~width (!state).Mini_live.mini
            in
            if List.length settled < !printed then
              printed := List.length settled;
            let fresh = drop !printed settled in
            let live =
              List.concat_map
                (Mini.entry_lines ~width ~mono:options.Mini.mono)
                (Mini_live.live_entries !state)
            in
            let frame =
              live @ Mini_live.footer_lines ~width ~height !state
            in
            if !frame_height > 0 then
              Printf.printf "\027[%dA" !frame_height;
            List.iter
              (fun line -> print_string ("\r\027[2K" ^ line ^ "\r\n"))
              (fresh @ frame);
            let extra =
              !frame_height - (List.length fresh + List.length frame)
            in
            if extra > 0 then begin
              for _ = 1 to extra do
                print_string "\r\027[2K\r\n"
              done;
              Printf.printf "\027[%dA" extra
            end;
            printed := List.length settled;
            frame_height := List.length frame;
            flush stdout
          in
          let run_text text =
            let next, action =
              Mini_live.run ~on_frame:(fun s ->
                  state := s;
                  paint ())
                !state transport text
            in
            state := next;
            paint ();
            action
          in
          let cycle_agent () =
            let ids =
              Agent.list ctx.agents
              |> List.filter (fun (agent : Agent.info) -> not agent.hidden)
              |> List.map (fun (agent : Agent.info) -> agent.id)
            in
            match ids with
            | [] -> ()
            | _ ->
                let current = (!state).Mini_live.mini.Mini.agent in
                let rec next = function
                  | a :: b :: _ when a = current -> b
                  | _ :: rest -> next rest
                  | [] -> List.hd ids
                in
                state :=
                  {
                    !state with
                    Mini_live.mini =
                      { (!state).Mini_live.mini with Mini.agent = next ids };
                  }
          in
          let original = Unix.tcgetattr input_fd in
          let raw =
            {
              original with
              Unix.c_icanon = false;
              c_echo = false;
              c_isig = false;
              c_ixon = false;
              c_icrnl = false;
              c_vmin = 1;
              c_vtime = 0;
            }
          in
          Unix.tcsetattr input_fd Unix.TCSANOW raw;
          let restore () =
            Unix.tcsetattr input_fd Unix.TCSANOW original;
            close_input ()
          in
          let exit_now = ref false in
          (try
             paint ();
             (match initial with
              | Some text when String.trim text <> "" ->
                  if run_text text = Mini_live.Exit then exit_now := true
              | _ -> ());
             while not !exit_now do
               let key = Mini.read_key input_fd in
               let mini = (!state).Mini_live.mini in
               if
                 key = Mini.Enter
                 && (not (Mini_live.awaiting_blocker !state))
                 && mini.Mini.mode = Mini.Normal
                 && String.trim mini.Mini.input <> ""
               then begin
                 let text = mini.Mini.input in
                 state :=
                   {
                     !state with
                     Mini_live.mini =
                       { mini with Mini.input = ""; cursor = 0 };
                   };
                 if run_text text = Mini_live.Exit then exit_now := true
               end
               else begin
                 let next, action = Mini_live.step_key !state key in
                 state := next;
                 (match action with
                  | Mini_live.Exit -> exit_now := true
                  | Mini_live.Clear_screen ->
                      print_string "\027[H\027[2J";
                      printed := 0;
                      frame_height := 0
                  | Mini_live.Agent_cycle -> cycle_agent ()
                  | Mini_live.New_session ->
                      printed := 0;
                      frame_height := 0;
                      print_string "\027[H\027[2J"
                  | _ -> ());
                 if not !exit_now then paint ()
               end
             done
           with e ->
             restore ();
             raise e);
          restore ();
          if
            (not (!state).Mini_live.mini.Mini.first)
            && options.Mini.splash_show
          then begin
            let width, _ = Mini.terminal_size () in
            List.iter print_endline
              (Mini.exit_splash_lines ~width (!state).Mini_live.mini)
          end;
          0
        end

let mini_command args =
  if has_help args then begin
    print_string mini_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode mini"
        ~value_flags:
          [
            ("--session", "--session"); ("-s", "--session");
            ("--replay-limit", "--replay-limit");
            ("--model", "--model"); ("-m", "--model");
            ("--agent", "--agent"); ("--prompt", "--prompt");
            ("-p", "--prompt");
          ]
        ~bool_flags:
          [ "--continue"; "-c"; "--fork"; "--replay"; "--no-replay" ]
        args
    with
    | Error message -> error_exit mini_help message
    | Ok parsed ->
        if parsed.positionals <> [] then
          error_exit mini_help
            (Printf.sprintf "Unexpected argument: %s"
               (List.hd parsed.positionals))
        else
          let replay_limit =
            match value_of parsed "--replay-limit" with
            | None -> Ok None
            | Some text -> (
                match int_of_string_opt text with
                | Some n -> Ok (Some n)
                | None ->
                    Error
                      (Printf.sprintf
                         "Invalid value for flag --replay-limit: \"%s\". Expected a string representing a finite number"
                         text))
          in
          (match replay_limit with
           | Error message -> error_exit mini_help message
           | Ok replay_limit ->
               let ctx = load_context () in
               let session =
                 match value_of parsed "--session" with
                 | Some id -> (
                     match Session_store.get ctx.store id with
                     | Some session -> session
                     | None -> Session.create id)
                 | None ->
                     if has_bool parsed "--continue" || has_bool parsed "-c"
                     then
                       match
                         Session_store.list ctx.store
                           ~parent:Session_store.Root ~limit:1 ()
                       with
                       | session :: _ -> session
                       | [] -> Session.create_new ()
                     else Session.create_new ()
               in
               let options =
                 {
                   Mini.default_options with
                   continue_ =
                     has_bool parsed "--continue" || has_bool parsed "-c";
                   session_id = value_of parsed "--session";
                   fork = has_bool parsed "--fork";
                   replay = not (has_bool parsed "--no-replay");
                   replay_limit;
                   model = value_of parsed "--model";
                   agent = value_of parsed "--agent";
                   prompt = value_of parsed "--prompt";
                   directory = Sys.getcwd ();
                   version;
                 }
               in
               let code = mini_live_terminal ctx ~options session in
               persist_session ctx session;
               close_context ctx;
               code)

let root_tui ~directory ~prompt ~session_id ~continue_ =
  let ctx = load_context () in
  let session =
    match session_id with
    | Some id -> (
        match Session_store.get ctx.store id with
        | Some session -> session
        | None -> Session.create id)
    | None ->
        if continue_ then
          match
            Session_store.list ctx.store ~parent:Session_store.Root ~limit:1 ()
          with
          | session :: _ -> session
          | [] -> Session.create_new ()
        else Session.create_new ()
  in
  (match prompt with
   | Some text when String.trim text <> "" -> Session.add_user session text
   | _ -> ());
  let model, provider, variant =
    match default_model_ref ctx with
    | Some ref -> (Some ref.Message.id, Some ref.providerID, ref.variant)
    | None -> (None, None, None)
  in
  let transport (request : Tui_live.request) emit _ask =
    stream_turn ctx ~session ~agent_id:request.agent ~model:request.model
      ~emit
  in
  let code =
    Tui_wiring.run ?model ?provider ?variant ~directory
      ~data:
        (Tui_wiring.data_of ~directory ~catalog:ctx.catalog
           ~agents:ctx.agents ~store:ctx.store ())
      ~hooks:
        {
          Tui_wiring.default_hooks with
          on_activate_session =
            (fun id -> Session_store.get ctx.store id);
        }
      ~transport session
  in
  persist_session ctx session;
  close_context ctx;
  code

(* --- auth / models --- *)

let auth_list_command args =
  if has_help args then begin
    print_string auth_list_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode auth list"
        ~value_flags:[ ("--format", "--format") ] ~bool_flags:[] args
    with
    | Error message ->
        let message =
          if message = "Missing value for flag --format" then
            "Missing value for flag --format. Expected: default | json"
          else message
        in
        error_exit auth_list_help message
    | Ok parsed -> (
        match value_of parsed "--format" with
        | None | Some "default" | Some "json" ->
            let format =
              match value_of parsed "--format" with
              | Some "json" -> Auth_models.Json
              | _ -> Auth_models.Default
            in
            let ctx = load_context () in
            print_string
              (Auth_models.auth_list_output ~format (integrations ctx));
            close_context ctx;
            0
        | Some other ->
            error_exit auth_list_help
              (Printf.sprintf
                 "Invalid value for flag --format: \"%s\". Expected: \"default\" | \"json\""
                 other))

let auth_command args =
  if
    parent_help_wins
      [ "list"; "login"; "logout"; "export"; "import"; "switch" ]
      args
  then begin
    print_string auth_help;
    0
  end
  else
    match args with
  | [] ->
      print_string auth_help;
      0
  | ("--help" | "-h") :: _ ->
      print_string auth_help;
      0
  | ("--version" | "-v") :: _ -> print_version ()
  | "list" :: rest -> auth_list_command rest
  | "login" :: rest ->
      stub_command ~help:auth_login_help ~command:"opencode auth login"
        ~value_flags:
          [ ("--method", "--method"); ("--answer", "--answer") ]
        ~bool_flags:[] rest
  | "logout" :: rest ->
      stub_command ~help:auth_logout_help ~command:"opencode auth logout"
        ~value_flags:[] ~bool_flags:[] rest
  | "export" :: rest ->
      stub_command ~help:auth_export_help ~command:"opencode auth export"
        ~value_flags:[] ~bool_flags:[] rest
  | "import" :: rest ->
      stub_command ~help:auth_import_help ~command:"opencode auth import"
        ~value_flags:[] ~bool_flags:[] rest
  | "switch" :: rest ->
      stub_command ~help:auth_switch_help ~command:"opencode auth switch"
        ~value_flags:[] ~bool_flags:[] rest
  | arg :: _ when String.length arg > 0 && arg.[0] = '-' ->
      error_exit auth_help
        (Printf.sprintf "Unrecognized flag: %s in command opencode auth" arg)
  | arg :: _ ->
      error_exit auth_help
        (Printf.sprintf "Unknown subcommand \"%s\" for \"opencode auth\"" arg)

let models_command args =
  if has_help args then begin
    print_string models_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode models" ~value_flags:[] ~bool_flags:[]
        args
    with
    | Error message -> error_exit models_help message
    | Ok parsed ->
        if parsed.positionals <> [] then
          error_exit models_help
            (Printf.sprintf "Unexpected argument: %s"
               (List.hd parsed.positionals))
        else begin
          let ctx = load_context () in
          let available =
            Free_models.available_catalog ~getenv:Sys.getenv_opt
              ~connected:ctx.connected ~connected_ids:ctx.connected_ids
              ctx.catalog
            |> Models_catalog.available_models
            |> List.map (fun (model : Models_catalog.model_info) ->
                   {
                     Auth_models.provider_id = model.provider_id;
                     id = model.model_id;
                   })
          in
          let models =
            List.sort_uniq
              (fun a b ->
                compare
                  (a.Auth_models.provider_id, a.id)
                  (b.Auth_models.provider_id, b.id))
              (available @ configured_models ctx)
          in
          print_string (Auth_models.models_output models);
          close_context ctx;
          0
        end

(* --- session --- *)

let session_list_command args =
  if has_help args then begin
    print_string session_list_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode session list"
        ~value_flags:
          [ ("--max-count", "--max-count"); ("-n", "--max-count");
            ("--format", "--format") ]
        ~bool_flags:[] args
    with
    | Error message -> error_exit session_list_help message
    | Ok parsed -> (
        let format =
          match value_of parsed "--format" with
          | None | Some "table" -> Ok Session_cmd.Table
          | Some "json" -> Ok Session_cmd.Json
          | Some other ->
              Error
                (Printf.sprintf
                   "Invalid value for flag --format: \"%s\". Expected: \"table\" | \"json\""
                   other)
        in
        let max_count =
          match value_of parsed "--max-count" with
          | None -> Ok None
          | Some text -> (
              match int_of_string_opt text with
              | Some n -> Ok (Some n)
              | None ->
                  Error
                    (Printf.sprintf
                       "Invalid value for flag --max-count: \"%s\". Expected a string representing a finite number"
                       text))
        in
        match (format, max_count) with
        | Error message, _ | _, Error message ->
            error_exit session_list_help message
        | Ok format, Ok max_count ->
            let ctx = load_context () in
            let directory = Sys.getcwd () in
            print_string
              (Session_cmd.list ctx.store
                 ~project_id:(project_id_of directory) ~directory ?max_count
                 ~format ());
            close_context ctx;
            0)

let session_delete_command args =
  if has_help args then begin
    print_string session_delete_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode session delete" ~value_flags:[]
        ~bool_flags:[] args
    with
    | Error message -> error_exit session_delete_help message
    | Ok parsed -> (
        match parsed.positionals with
        | [] ->
            error_exit session_delete_help
              "Missing required argument: sessionID"
        | session_id :: _ ->
            let ctx = load_context () in
            let result = Session_cmd.delete ctx.store session_id in
            (match result with
             | Ok output ->
                 (match ctx.wired with
                  | Some wired ->
                      ignore (Store_wiring.remove_session wired session_id)
                  | None -> ());
                 print_string output
             | Error message -> prerr_endline message);
            close_context ctx;
            (match result with Ok _ -> 0 | Error _ -> 1))

let session_export_command args =
  if has_help args then begin
    print_string session_export_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode session export" ~value_flags:[]
        ~bool_flags:[ "--sanitize" ] args
    with
    | Error message -> error_exit session_export_help message
    | Ok parsed -> (
        match parsed.positionals with
        | [] ->
            if Unix.isatty Unix.stdin && Unix.isatty Unix.stdout then
              error_exit session_export_help
                "Missing required argument: session"
            else begin
              prerr_endline Session_cmd.export_no_id_error;
              1
            end
        | session_id :: _ ->
            let ctx = load_context () in
            let directory = Sys.getcwd () in
            let result =
              Session_cmd.export_by_id ctx.store
                ~project_id:(project_id_of directory) ~directory
                ~sanitize:(has_bool parsed "--sanitize") session_id
            in
            (match result with
             | Ok output -> print_string output
             | Error message -> prerr_endline message);
            close_context ctx;
            (match result with Ok _ -> 0 | Error _ -> 1))

let read_file path =
  let channel = open_in_bin path in
  let text =
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () ->
        let buf = Buffer.create 4096 in
        (try
           while true do
             Buffer.add_channel buf channel 4096
           done
         with End_of_file -> ());
        Buffer.contents buf)
  in
  text

let session_import_command args =
  if has_help args then begin
    print_string session_import_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode session import"
        ~value_flags:[ ("--directory", "--directory") ] ~bool_flags:[] args
    with
    | Error message -> error_exit session_import_help message
    | Ok parsed -> (
        match parsed.positionals with
        | [] ->
            error_exit session_import_help "Missing required argument: file"
        | file :: _ -> (
            let text =
              if
                String.length file > 7
                && (String.sub file 0 7 = "http://"
                   || String.sub file 0 8 = "https://")
              then
                Error
                  "Importing a session from a URL is not available in this build"
              else
                try Ok (read_file file)
                with Sys_error message -> Error message
            in
            match text with
            | Error message ->
                prerr_endline message;
                1
            | Ok text ->
                let ctx = load_context () in
                let result = Session_cmd.import_into ctx.store text in
                (match result with
                 | Ok (Session_cmd.Imported session_id) ->
                     (match Session_store.get ctx.store session_id with
                      | Some session -> persist_session ctx session
                      | None -> ());
                     print_string
                       (Session_cmd.import_output
                          (Session_cmd.Imported session_id))
                 | Ok Session_cmd.Already_exists ->
                     print_string
                       (Session_cmd.import_output Session_cmd.Already_exists)
                 | Error message -> prerr_endline message);
                close_context ctx;
                (match result with Ok _ -> 0 | Error _ -> 1)))

let session_command args =
  if parent_help_wins [ "list"; "delete"; "export"; "import" ] args then begin
    print_string session_help;
    0
  end
  else
    match args with
  | [] ->
      print_string session_help;
      0
  | ("--help" | "-h") :: _ ->
      print_string session_help;
      0
  | ("--version" | "-v") :: _ -> print_version ()
  | "list" :: rest -> session_list_command rest
  | "delete" :: rest -> session_delete_command rest
  | "export" :: rest -> session_export_command rest
  | "import" :: rest -> session_import_command rest
  | arg :: _ when String.length arg > 0 && arg.[0] = '-' ->
      error_exit session_help
        (Printf.sprintf "Unrecognized flag: %s in command opencode session"
           arg)
  | arg :: _ ->
      error_exit session_help
        (Printf.sprintf "Unknown subcommand \"%s\" for \"opencode session\"" arg)

(* --- acp --- *)

let acp_command args =
  if has_help args then begin
    print_string acp_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~server_flags:false ~command:"opencode acp" ~value_flags:[]
        ~bool_flags:[ "--login" ] args
    with
    | Error message -> error_exit acp_help message
    | Ok parsed ->
        if parsed.positionals <> [] then
          error_exit acp_help
            (Printf.sprintf "Unexpected argument: %s"
               (List.hd parsed.positionals))
        else if has_bool parsed "--login" then begin
          (* auth login flow is not wired yet. *)
          prerr_endline "auth login is not available in this build";
          1
        end
        else begin
          let ctx = load_context () in
          (* The ACP server owns its session store; the turn closure
             reads history from it once create_server returns. *)
          let acp_store = ref None in
          let turn ~session_id ~prompt:_ ~emit =
            let session =
              Option.bind !acp_store (fun store ->
                  Session_store.get store session_id)
            in
            match session with
            | None ->
                Error
                  (Acp.service_failure ("Session not found: " ^ session_id))
            | Some session ->
                let assistant_id = Message.create_id () in
                let events = ref [] in
                let emit_event event =
                  events := event :: !events;
                  match event with
                  | Turn.Text_delta { text; _ } ->
                      emit
                        (Acp.agent_message_chunk ~message_id:assistant_id
                           text)
                  | Turn.Reasoning_delta { text; _ } ->
                      emit
                        (Acp.agent_thought_chunk ~message_id:assistant_id
                           ~ordinal:0 text)
                  | _ -> ()
                in
                let model =
                  Option.value session.Session.model
                    ~default:empty_model_ref
                in
                let agent_id =
                  Option.value session.Session.agent
                    ~default:Session.default_agent
                in
                (match
                   stream_turn ctx ~session ~agent_id ~model
                     ~emit:emit_event
                 with
                 | Error message -> Error (Acp.service_failure message)
                 | Ok () ->
                     let finish, text =
                       match Turn.complete (Turn.fold (List.rev !events)) with
                       | Ok turn ->
                           ( Some
                               (Turn.finish_reason_to_string
                                  turn.Turn.finish.reason),
                             turn.Turn.content
                             |> List.filter_map (function
                                  | Message.Text { text; _ } -> Some text
                                  | _ -> None)
                             |> String.concat "" )
                       | Error _ -> (None, "")
                     in
                     if text <> "" then
                       Session.add_assistant ~agent:agent_id ~model session
                         text;
                     Ok
                       (Acp.prompt_response ~terminal:Acp.Succeeded ?finish
                          ()))
          in
          let server = Acp.create_server ~version ~turn () in
          acp_store := Some server.Acp.store;
          Acp.serve_stdio server ();
          List.iter (persist_session ctx)
            (Session_store.list server.Acp.store ~limit:10000 ());
          close_context ctx;
          0
        end

(* --- stats --- *)

let stats_of_store store options range : Stats_debug.stats =
  let in_range ms =
    let ms = Int64.to_float ms in
    ms < range.Stats_debug.to_ms
    && (match range.from_ms with None -> true | Some from -> ms >= from)
  in
  let sessions =
    Session_store.list store ~limit:100000 ()
    |> List.filter (fun (s : Session.t) -> in_range s.time_created)
  in
  let prompts = ref 0 and steps = ref 0 in
  let tokens = ref Stats_debug.zero_tokens in
  let cost = ref 0. in
  let models = Hashtbl.create 16 in
  let tools = Hashtbl.create 16 in
  let activity = Hashtbl.create 64 in
  let add_tokens (t : Message.tokens) =
    let cur = !tokens in
    tokens :=
      {
        Stats_debug.input = cur.input +. t.input;
        output = cur.output +. t.output;
        reasoning = cur.reasoning +. t.reasoning;
        cache_read = cur.cache_read +. t.cache_read;
        cache_write = cur.cache_write +. t.cache_write;
      }
  in
  List.iter
    (fun (session : Session.t) ->
      List.iter
        (fun message ->
          if in_range (Message.time_created message) then
            match message with
            | Message.User _ -> incr prompts
            | Message.Assistant m ->
                incr steps;
                let day =
                  let lt =
                    Unix.localtime
                      (Int64.to_float m.base.time_created /. 1000.)
                  in
                  Printf.sprintf "%04d-%02d-%02d" (lt.tm_year + 1900)
                    (lt.tm_mon + 1) lt.tm_mday
                in
                Hashtbl.replace activity day
                  (1 + Option.value (Hashtbl.find_opt activity day) ~default:0);
                (match m.tokens with Some t -> add_tokens t | None -> ());
                let mcost = Option.value m.cost ~default:0. in
                cost := !cost +. mcost;
                let key =
                  (m.model.providerID, m.model.id, m.model.variant)
                in
                let usage =
                  Option.value (Hashtbl.find_opt models key)
                    ~default:
                      {
                        Stats_debug.provider_id = m.model.providerID;
                        model_id = m.model.id;
                        variant = m.model.variant;
                        steps = 0;
                        tokens = Stats_debug.zero_tokens;
                        cost = 0.;
                      }
                in
                let mtokens =
                  match m.tokens with
                  | None -> usage.tokens
                  | Some t ->
                      {
                        Stats_debug.input = usage.tokens.input +. t.input;
                        output = usage.tokens.output +. t.output;
                        reasoning = usage.tokens.reasoning +. t.reasoning;
                        cache_read =
                          usage.tokens.cache_read +. t.cache_read;
                        cache_write =
                          usage.tokens.cache_write +. t.cache_write;
                      }
                in
                Hashtbl.replace models key
                  {
                    usage with
                    steps = usage.steps + 1;
                    tokens = mtokens;
                    cost = usage.cost +. mcost;
                  };
                List.iter
                  (function
                    | Message.Tool { name; state; _ } ->
                        let usage =
                          Option.value (Hashtbl.find_opt tools name)
                            ~default:
                              {
                                Stats_debug.name;
                                calls = 0;
                                succeeded = 0;
                                failed = 0;
                                unfinished = 0;
                                duration_p50 = None;
                              }
                        in
                        let usage =
                          match state with
                          | Message.Completed _ ->
                              {
                                usage with
                                calls = usage.calls + 1;
                                succeeded = usage.succeeded + 1;
                              }
                          | Message.Error _ ->
                              {
                                usage with
                                calls = usage.calls + 1;
                                failed = usage.failed + 1;
                              }
                          | Message.Streaming _ | Message.Running _ ->
                              {
                                usage with
                                calls = usage.calls + 1;
                                unfinished = usage.unfinished + 1;
                              }
                        in
                        Hashtbl.replace tools name usage
                    | Message.Text _ | Message.Reasoning _ -> ())
                  m.content
            | _ -> ())
        (Session.history session))
    sessions;
  let tool_list =
    Hashtbl.fold (fun _ usage acc -> usage :: acc) tools []
    |> List.sort (fun a b -> compare b.Stats_debug.calls a.calls)
  in
  let totals =
    List.fold_left
      (fun acc (u : Stats_debug.tool_usage) ->
        {
          Stats_debug.t_calls = acc.Stats_debug.t_calls + u.calls;
          t_succeeded = acc.t_succeeded + u.succeeded;
          t_failed = acc.t_failed + u.failed;
          t_unfinished = acc.t_unfinished + u.unfinished;
        })
      {
        Stats_debug.t_calls = 0;
        t_succeeded = 0;
        t_failed = 0;
        t_unfinished = 0;
      }
      tool_list
  in
  let activity_list =
    Hashtbl.fold
      (fun date steps acc -> { Stats_debug.date; steps } :: acc)
      activity []
    |> List.sort (fun a b -> String.compare a.Stats_debug.date b.date)
  in
  let streak =
    let today =
      let lt = Unix.localtime (Unix.gettimeofday ()) in
      Stats_debug.days_from_civil (lt.tm_year + 1900) (lt.tm_mon + 1)
        lt.tm_mday
    in
    let active =
      List.map
        (fun (a : Stats_debug.activity) ->
          match String.split_on_char '-' a.date with
          | [ y; m; d ] ->
              Stats_debug.days_from_civil (int_of_string y) (int_of_string m)
                (int_of_string d)
          | _ -> -1)
        activity_list
    in
    let rec go day count =
      if List.mem day active then go (day - 1) (count + 1) else count
    in
    if List.mem today active then go today 0 else go (today - 1) 0
  in
  {
    Stats_debug.range_from_ms =
      Option.value range.from_ms ~default:0.;
    range_to_ms = range.to_ms;
    sessions =
      List.length
        (List.filter
           (fun (s : Session.t) -> s.parentID = None)
           sessions);
    subagents =
      List.length
        (List.filter
           (fun (s : Session.t) -> s.parentID <> None)
           sessions);
    prompts = !prompts;
    steps = !steps;
    tokens = !tokens;
    cost = !cost;
    tools =
      (match Stats_debug.requested_tool_mode options with
       | Stats_debug.Mode_none -> Stats_debug.Tools_none
       | Mode_summary -> Tools_summary totals
       | Mode_detail -> Tools_detail (totals, tool_list));
    active_days = List.length activity_list;
    streak;
    activity = activity_list;
    models =
      Hashtbl.fold (fun _ usage acc -> usage :: acc) models []
      |> List.sort
           (fun (a : Stats_debug.model_usage) (b : Stats_debug.model_usage) ->
             compare b.steps a.steps);
  }

let stats_command args =
  if has_help args then begin
    print_string stats_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode stats"
        ~value_flags:
          [
            ("--days", "--days"); ("--year", "--year");
            ("--project", "--project"); ("--limit", "--limit");
          ]
        ~bool_flags:[ "--all"; "--models"; "--tools"; "--cost"; "--full"; "--json" ]
        args
    with
    | Error message -> error_exit stats_help message
    | Ok parsed -> (
        let int_flag name =
          match value_of parsed name with
          | None -> Ok None
          | Some text -> (
              match int_of_string_opt text with
              | Some n -> Ok (Some n)
              | None ->
                  Error
                    (Printf.sprintf
                       "Invalid value for flag %s: \"%s\". Expected a string representing a finite number"
                       name text))
        in
        match (int_flag "--days", int_flag "--year", int_flag "--limit") with
        | Error message, _, _ | _, Error message, _ | _, _, Error message ->
            error_exit stats_help message
        | Ok days, Ok year, Ok limit -> (
            let options =
              {
                Stats_debug.days;
                year;
                all = has_bool parsed "--all";
                project = value_of parsed "--project";
                models = has_bool parsed "--models";
                tools = has_bool parsed "--tools";
                cost = has_bool parsed "--cost";
                full = has_bool parsed "--full";
                limit = Option.value limit ~default:5;
                json = has_bool parsed "--json";
              }
            in
            match Stats_debug.validate_stats_options options with
            | Error message -> error_exit stats_help message
            | Ok options ->
                let ctx = load_context () in
                let now_ms = Unix.gettimeofday () *. 1000. in
                let range = Stats_debug.stats_range ~now_ms options in
                let stats = stats_of_store ctx.store options range in
                let width =
                  match Sys.getenv_opt "COLUMNS" with
                  | Some text ->
                      Option.value (int_of_string_opt text) ~default:80
                  | None -> 80
                in
                let color =
                  Unix.isatty Unix.stdout && Sys.getenv_opt "NO_COLOR" = None
                in
                print_endline
                  (Stats_debug.stats_output stats options ~label:range.label
                     ~color ~width ~colorfgbg:(Sys.getenv_opt "COLORFGBG"));
                close_context ctx;
                0))

(* --- service / serve --- *)

let service_command_line () =
  [ Sys.executable_name; "serve"; "--service" ]

let service_simple_command name description action args =
  if has_help args then begin
    print_string (service_simple_help description name);
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~server_flags:false
        ~command:("opencode service " ^ name) ~value_flags:[] ~bool_flags:[]
        args
    with
    | Error message ->
        error_exit (service_simple_help description name) message
    | Ok parsed ->
        if parsed.positionals <> [] then
          error_exit (service_simple_help description name)
            (Printf.sprintf "Unexpected argument: %s"
               (List.hd parsed.positionals))
        else action ()

let service_result = function
  | Ok endpoint ->
      print_endline endpoint.Service.url;
      0
  | Error message ->
      prerr_endline message;
      1

let service_get_command args =
  if has_help args then begin
    print_string service_get_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~server_flags:false ~command:"opencode service get"
        ~value_flags:[] ~bool_flags:[] args
    with
    | Error message -> error_exit service_get_help message
    | Ok parsed -> (
        let key, name =
          match parsed.positionals with
          | [] -> (None, None)
          | [ key ] -> (Some key, None)
          | key :: name :: _ -> (Some key, Some name)
        in
        match
          Service.service_get (Global_paths.current ()) ?key ?name ()
        with
        | Ok output ->
            print_endline output;
            0
        | Error message ->
            prerr_endline message;
            1)

let service_set_command args =
  if has_help args then begin
    print_string service_set_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~server_flags:false ~command:"opencode service set"
        ~value_flags:[] ~bool_flags:[] args
    with
    | Error message -> error_exit service_set_help message
    | Ok parsed -> (
        match parsed.positionals with
        | [] -> error_exit service_set_help "Missing required argument: key"
        | [ _ ] ->
            error_exit service_set_help "Missing required argument: value"
        | key :: value :: rest -> (
            let nested_value =
              match rest with [] -> None | v :: _ -> Some v
            in
            match
              Service.service_set (Global_paths.current ())
                ~stop_service:(fun () -> Service.stop ()) ~key ~value
                ?nested_value ()
            with
            | Ok () -> 0
            | Error message ->
                prerr_endline message;
                1))

let service_unset_command args =
  if has_help args then begin
    print_string service_unset_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~server_flags:false ~command:"opencode service unset"
        ~value_flags:[] ~bool_flags:[] args
    with
    | Error message -> error_exit service_unset_help message
    | Ok parsed -> (
        match parsed.positionals with
        | [] -> error_exit service_unset_help "Missing required argument: key"
        | key :: rest -> (
            let name = match rest with [] -> None | n :: _ -> Some n in
            match
              Service.service_unset (Global_paths.current ())
                ~stop_service:(fun () -> Service.stop ()) ~key ?name ()
            with
            | Ok () -> 0
            | Error message ->
                prerr_endline message;
                1))

let service_command args =
  if
    parent_help_wins
      [ "start"; "restart"; "status"; "stop"; "get"; "set"; "unset" ]
      args
  then begin
    print_string service_help;
    0
  end
  else
    match args with
  | [] ->
      print_string service_help;
      0
  | ("--help" | "-h") :: _ ->
      print_string service_help;
      0
  | ("--version" | "-v") :: _ -> print_version ()
  | "start" :: rest ->
      service_simple_command "start" "Start the background server"
        (fun () ->
          service_result
            (Service.start ~version ~command:(service_command_line ()) ()))
        rest
  | "restart" :: rest ->
      service_simple_command "restart" "Restart the background server"
        (fun () ->
          service_result
            (Service.restart ~version ~command:(service_command_line ()) ()))
        rest
  | "status" :: rest ->
      service_simple_command "status" "Show background server status"
        (fun () ->
          print_endline (Service.status ());
          0)
        rest
  | "stop" :: rest ->
      service_simple_command "stop" "Stop the background server"
        (fun () ->
          Service.stop ();
          0)
        rest
  | "get" :: rest -> service_get_command rest
  | "set" :: rest -> service_set_command rest
  | "unset" :: rest -> service_unset_command rest
  | arg :: _ when String.length arg > 0 && arg.[0] = '-' ->
      error_exit service_help
        (Printf.sprintf "Unrecognized flag: %s in command opencode service"
           arg)
  | arg :: _ ->
      error_exit service_help
        (Printf.sprintf "Unknown subcommand \"%s\" for \"opencode service\""
           arg)

(* Serve lifecycle identical to Service.run_serve (registration,
   password, listening line), but the accept loop is
   Server_events.serve_fd so event.subscribe streams stay open and
   observe mutations published by the wrapped handlers. The
   background service reaches this through [serve --service]. *)
let serve_with_events paths options server_ctx =
  match Service.resolve_serve paths options with
  | Error _ as error -> error
  | Ok resolved -> (
      let file = Service.registration_file paths () in
      let incumbent_found =
        if resolved.Service.mode = Service.Service_mode then
          match resolved.port with
          | Some port ->
              Service.incumbent ~file
                ~url:(Service.service_url resolved.hostname port) ()
              <> None
          | None -> false
        else false
      in
      if incumbent_found then Ok ()
      else
        try
          let fd = Service.listen_serve resolved in
          let bound_port = Http_server.port_of_socket fd in
          let url = Service.service_url resolved.hostname bound_port in
          let info =
            {
              Service.id = Some (Service.random_uuid ());
              version = Some version;
              url;
              pid = Unix.getpid ();
              password = Some resolved.password;
            }
          in
          if resolved.mode = Service.Service_mode then begin
            (match Service.read_config paths () with
             | Ok config when config.password = None ->
                 ignore
                   (Service.config_password paths
                      ~value:resolved.password ())
             | _ -> ());
            Service.write_info file info
          end;
          (match resolved.mode with
           | Service.Stdio_mode ->
               print_endline
                 (Json.to_string
                    (Json.Object [ ("url", Json.String url) ]));
               flush stdout
           | Service.Default | Service.Service_mode ->
               print_endline ("server listening on " ^ url);
               if
                 resolved.mode = Service.Default
                 && not resolved.environment_password
               then print_endline ("server password " ^ resolved.password);
               flush stdout);
          let producer =
            Server_events.of_context server_ctx (Server_sse.create_bus ())
          in
          let last_check = ref (Unix.gettimeofday ()) in
          let replaced = ref false in
          let should_stop () =
            if resolved.mode = Service.Service_mode && not !replaced then begin
              let now = Unix.gettimeofday () in
              if now -. !last_check >= 5.0 then begin
                last_check := now;
                match Service.read_info file with
                | Some registered when Service.owns_info registered info -> ()
                | _ -> replaced := true
              end
            end;
            !replaced
          in
          Server_events.serve_fd ~password:resolved.password ~should_stop
            ~ctx:server_ctx producer fd;
          Unix.close fd;
          if resolved.mode = Service.Service_mode then
            (match Service.read_info file with
             | Some registered when Service.owns_info registered info ->
                 (try Sys.remove file with Sys_error _ -> ())
             | _ -> ());
          Ok ()
        with Unix.Unix_error (error, _, _) ->
          Error (Unix.error_message error))

let serve_command args =
  if has_help args then begin
    print_string serve_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~server_flags:false ~command:"opencode serve"
        ~value_flags:
          [
            ("--hostname", "--hostname"); ("--port", "--port");
            ("--cors", "--cors");
          ]
        ~bool_flags:[ "--service"; "--stdio" ] args
    with
    | Error message -> error_exit serve_help message
    | Ok parsed -> (
        let port =
          match value_of parsed "--port" with
          | None -> Ok None
          | Some text -> (
              match int_of_string_opt text with
              | Some n -> Ok (Some n)
              | None ->
                  Error
                    (Printf.sprintf
                       "Invalid value for flag --port: \"%s\". Expected a string representing a finite number"
                       text))
        in
        match port with
        | Error message -> error_exit serve_help message
        | Ok port ->
            let options =
              {
                Service.hostname = value_of parsed "--hostname";
                port;
                cors =
                  List.filter_map
                    (fun (name, value) ->
                      if name = "--cors" then Some value else None)
                    parsed.values;
                service = has_bool parsed "--service";
                stdio = has_bool parsed "--stdio";
              }
            in
            (match Service.validate_serve_options options with
             | Error message -> error_exit serve_help message
             | Ok () ->
                 let ctx = load_context () in
                 let paths = Global_paths.current () in
                 let directory = Sys.getcwd () in
                 let server_ctx =
                   Server_handlers.make_context ~directory
                     ~project_id:(project_id_of directory) ~version
                     ~tmp:paths.tmp ctx.store
                 in
                 let result =
                   serve_with_events paths options server_ctx
                 in
                 close_context ctx;
                 (match result with
                  | Ok () -> 0
                  | Error message ->
                      prerr_endline message;
                      1)))

(* --- mcp --- *)

let mcp_list_command args =
  if has_help args then begin
    print_string mcp_list_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode mcp list" ~value_flags:[] ~bool_flags:[]
        args
    with
    | Error message -> error_exit mcp_list_help message
    | Ok _ ->
        let ctx = load_context () in
        let config = Mcp.of_config ctx.config in
        let servers =
          List.map
            (fun (name, server) ->
              {
                Mcp.name;
                status =
                  (if Mcp.server_disabled server then Mcp.Disabled
                   else Mcp.Pending);
                title = None;
              })
            config.servers
        in
        print_string (Mcp.render_list servers);
        close_context ctx;
        0

let split_key_value text =
  match String.index_opt text '=' with
  | Some i ->
      Some
        ( String.sub text 0 i,
          String.sub text (i + 1) (String.length text - i - 1) )
  | None -> None

let mcp_add_command args =
  if has_help args then begin
    print_string mcp_add_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~server_flags:false ~command:"opencode mcp add"
        ~value_flags:
          [
            ("--url", "--url"); ("--header", "--header");
            ("--env", "--env");
          ]
        ~bool_flags:[ "--global" ] args
    with
    | Error message -> error_exit mcp_add_help message
    | Ok parsed -> (
        match parsed.positionals with
        | [] -> error_exit mcp_add_help "Missing required argument: name"
        | name :: command ->
            let collect flag =
              let values =
                List.filter_map
                  (fun (n, v) -> if n = flag then Some v else None)
                  parsed.values
              in
              match values with
              | [] -> None
              | _ -> Some (List.filter_map split_key_value values)
            in
            let input =
              {
                Mcp.name;
                command;
                url = value_of parsed "--url";
                headers = collect "--header";
                environment = collect "--env";
                global = has_bool parsed "--global";
              }
            in
            (match Mcp.add_server input with
             | Error message ->
                 prerr_endline message;
                 1
             | Ok server ->
                 let directory =
                   if input.global then (Global_paths.current ()).config
                   else Sys.getcwd ()
                 in
                 let config_path = Mcp.resolve_config_path directory in
                 let existing =
                   try read_file config_path with Sys_error _ -> "{}"
                 in
                 (try
                    let channel = open_out_bin config_path in
                    output_string channel
                      (Mcp.add_to_config_text existing name server);
                    close_out channel;
                    print_string (Mcp.added_message name config_path);
                    0
                  with Sys_error message ->
                    prerr_endline message;
                    1)))

let mcp_command args =
  if parent_help_wins [ "list"; "add"; "auth"; "logout" ] args then begin
    print_string mcp_help;
    0
  end
  else
    match args with
  | [] ->
      print_string mcp_help;
      0
  | ("--help" | "-h") :: _ ->
      print_string mcp_help;
      0
  | ("--version" | "-v") :: _ -> print_version ()
  | "list" :: rest -> mcp_list_command rest
  | "add" :: rest -> mcp_add_command rest
  | "auth" :: rest ->
      stub_command ~help:mcp_auth_help ~command:"opencode mcp auth"
        ~value_flags:[] ~bool_flags:[] rest
  | "logout" :: rest ->
      stub_command ~help:mcp_logout_help ~command:"opencode mcp logout"
        ~value_flags:[] ~bool_flags:[] ~required:"name" rest
  | arg :: _ when String.length arg > 0 && arg.[0] = '-' ->
      error_exit mcp_help
        (Printf.sprintf "Unrecognized flag: %s in command opencode mcp" arg)
  | arg :: _ ->
      error_exit mcp_help
        (Printf.sprintf "Unknown subcommand \"%s\" for \"opencode mcp\"" arg)

(* --- plugin --- *)

let plugin_list_command args =
  if has_help args then begin
    print_string plugin_list_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode plugin list" ~value_flags:[]
        ~bool_flags:[ "--builtin" ] args
    with
    | Error message -> error_exit plugin_list_help message
    | Ok parsed ->
        let ctx = load_context () in
        let paths = Global_paths.current () in
        let entries, _diagnostics = Plugin.entries_of_config ctx.config in
        let operations =
          List.filter_map
            (fun entry ->
              match Plugin.operation_of_entry entry with
              | Ok (Plugin.Add { target; _ })
                when not (Plugin.is_skipped_target target) ->
                  Some target
              | _ -> None)
            entries
        in
        let info_of_target target =
          let resolved =
            Plugin.resolve_target ~config_directory:paths.config target
          in
          let source =
            if is_directory resolved || Sys.file_exists resolved then
              Plugin.Local resolved
            else
              Plugin.Package
                {
                  target;
                  version = None;
                  outdated = false;
                  updating = false;
                }
          in
          {
            Plugin.id = None;
            source;
            features = Plugin.no_features;
            state = Plugin.Active;
          }
        in
        let discovered =
          Plugin.discover_in paths.config
          @ Plugin.discover_in
              (Filename.concat (Sys.getcwd ()) ".opencode")
        in
        let plugins =
          List.map info_of_target operations
          @ List.map
              (fun path ->
                {
                  Plugin.id = None;
                  source = Plugin.Local path;
                  features = Plugin.no_features;
                  state = Plugin.Active;
                })
              discovered
        in
        print_endline
          (Plugin.list_output ~builtin:(has_bool parsed "--builtin") plugins
             []);
        close_context ctx;
        0

let plugin_command args =
  if
    parent_help_wins [ "list"; "add"; "check"; "update"; "remove" ] args
  then begin
    print_string plugin_help;
    0
  end
  else
    match args with
  | [] ->
      print_string plugin_help;
      0
  | ("--help" | "-h") :: _ ->
      print_string plugin_help;
      0
  | ("--version" | "-v") :: _ -> print_version ()
  | "list" :: rest -> plugin_list_command rest
  | "add" :: rest ->
      stub_command ~help:plugin_add_help ~command:"opencode plugin add"
        ~server_flags:false ~value_flags:[] ~bool_flags:[]
        ~required:"package" rest
  | "check" :: rest ->
      stub_command ~help:plugin_check_help ~command:"opencode plugin check"
        ~value_flags:[] ~bool_flags:[] rest
  | "update" :: rest ->
      stub_command ~help:plugin_update_help
        ~command:"opencode plugin update" ~value_flags:[] ~bool_flags:[]
        rest
  | "remove" :: rest ->
      stub_command ~help:plugin_remove_help
        ~command:"opencode plugin remove" ~server_flags:false
        ~value_flags:[] ~bool_flags:[] ~required:"package" rest
  | arg :: _ when String.length arg > 0 && arg.[0] = '-' ->
      error_exit plugin_help
        (Printf.sprintf "Unrecognized flag: %s in command opencode plugin"
           arg)
  | arg :: _ ->
      error_exit plugin_help
        (Printf.sprintf "Unknown subcommand \"%s\" for \"opencode plugin\""
           arg)

(* --- debug --- *)

let debug_paths_command args =
  if has_help args then begin
    print_string debug_paths_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode debug paths" ~value_flags:[]
        ~bool_flags:[] args
    with
    | Error message -> error_exit debug_paths_help message
    | Ok parsed ->
        let paths = Global_paths.current () in
        (match parsed.positionals with
         | [] ->
             List.iter
               (fun (key, value) -> Printf.printf "%-10s %s\n" key value)
               (Global_paths.entries paths);
             0
         | [ name ] -> (
             match Global_paths.get paths name with
             | Some value ->
                 print_endline value;
                 0
             | None ->
                 error_exit debug_paths_help
                   (Printf.sprintf
                      "Invalid value for argument <name>: \"%s\". Expected: \"db\" | \"home\" | \"data\" | \"config\" | \"cache\" | \"state\" | \"tmp\" | \"bin\" | \"log\" | \"repos\""
                      name))
         | name :: _ ->
             error_exit debug_paths_help
               (Printf.sprintf "Unexpected argument: %s" name))

let agent_json (agent : Agent.info) =
  Json.Object
    ([
       ("id", Json.String agent.id);
       ("name", Json.String agent.name);
       ("mode", Json.String (Agent.mode_to_string agent.mode));
       ("hidden", Json.Bool agent.hidden);
     ]
    @ (match agent.description with
       | Some description -> [ ("description", Json.String description) ]
       | None -> [])
    @
    match agent.model with
    | Some ref ->
        [
          ( "model",
            Json.Object
              ([
                 ("id", Json.String ref.Model_ref.model_id);
                 ("providerID", Json.String ref.provider_id);
               ]
              @
              match ref.variant with
              | Some variant -> [ ("variant", Json.String variant) ]
              | None -> []) );
        ]
    | None -> [])

let debug_agents_command args =
  if has_help args then begin
    print_string debug_agents_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode debug agents" ~value_flags:[]
        ~bool_flags:[] args
    with
    | Error message -> error_exit debug_agents_help message
    | Ok _ ->
        let ctx = load_context () in
        let registry = ctx.agents in
        print_endline
          (Stats_debug.debug_agents_output
             (List.map agent_json (Agent.list registry)));
        close_context ctx;
        0

let config_entry_json = function
  | Config_load.Document { path; info } ->
      Json.Object
        ([
           ("type", Json.String "document");
           ( "info",
             Json.Object
               (info.Config.extra
               @ (match info.model with
                  | Some ref ->
                      [
                        ( "model",
                          Json.String
                            (ref.provider_id ^ "/" ^ ref.model_id
                            ^
                            match ref.variant with
                            | Some variant -> "#" ^ variant
                            | None -> "") );
                      ]
                  | None -> [])
               @
               match info.plugins with
               | Some plugins -> [ ("plugins", Json.Array plugins) ]
               | None -> []) );
         ]
        @
        match path with
        | Some path -> [ ("path", Json.String path) ]
        | None -> [])
  | Config_load.Directory path ->
      Json.Object
        [ ("type", Json.String "directory"); ("path", Json.String path) ]

let debug_config_command args =
  if has_help args then begin
    print_string debug_config_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode debug config" ~value_flags:[]
        ~bool_flags:[] args
    with
    | Error message -> error_exit debug_config_help message
    | Ok _ ->
        let ctx = load_context () in
        print_endline
          (Stats_debug.debug_config_output
             (Json.Array (List.map config_entry_json ctx.config_entries)));
        close_context ctx;
        0

let debug_heap_dump_command args =
  if has_help args then begin
    print_string debug_heap_dump_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~server_flags:false ~command:"opencode debug heap-dump"
        ~value_flags:
          [ ("--directory", "--directory"); ("--server", "--server") ]
        ~bool_flags:[] args
    with
    | Error message -> error_exit debug_heap_dump_help message
    | Ok parsed -> (
        match value_of parsed "--server" with
        | None ->
            prerr_endline Stats_debug.heap_dump_no_server_error;
            1
        | Some url ->
            (* The heap-dump endpoint is not wired on the server yet. *)
            prerr_endline (Stats_debug.heap_dump_unsupported_error url);
            1)

let debug_command args =
  if parent_help_wins [ "paths"; "agents"; "config"; "heap-dump" ] args
  then begin
    print_string debug_help;
    0
  end
  else
    match args with
  | [] ->
      print_string debug_help;
      0
  | ("--help" | "-h") :: _ ->
      print_string debug_help;
      0
  | ("--version" | "-v") :: _ -> print_version ()
  | "paths" :: rest -> debug_paths_command rest
  | "agents" :: rest -> debug_agents_command rest
  | "config" :: rest -> debug_config_command rest
  | "heap-dump" :: rest -> debug_heap_dump_command rest
  | arg :: _ when String.length arg > 0 && arg.[0] = '-' ->
      error_exit debug_help
        (Printf.sprintf "Unrecognized flag: %s in command opencode debug" arg)
  | arg :: _ ->
      error_exit debug_help
        (Printf.sprintf "Unknown subcommand \"%s\" for \"opencode debug\"" arg)

(* --- upgrade / uninstall / api / reload / machine / pair --- *)

let upgrade_command args =
  stub_command ~help:upgrade_help ~command:"opencode upgrade"
    ~server_flags:false
    ~value_flags:[ ("--method", "--method"); ("-m", "--method") ]
    ~bool_flags:[] args

let uninstall_command args =
  stub_command ~help:uninstall_help ~command:"opencode uninstall"
    ~server_flags:false ~value_flags:[]
    ~bool_flags:[ "--dry-run"; "--force"; "-f" ] args

let api_command args =
  stub_command ~help:api_help ~command:"opencode api"
    ~value_flags:
      [
        ("--data", "--data"); ("-d", "--data"); ("--header", "--header");
        ("-H", "--header"); ("--param", "--param");
      ]
    ~bool_flags:[] ~required:"operation | method path" args

let reload_command args =
  stub_command ~help:reload_help ~command:"opencode reload" ~value_flags:[]
    ~bool_flags:[] args

let pair_command args =
  stub_command ~help:pair_help ~command:"opencode pair" ~server_flags:false
    ~value_flags:[ ("--url", "--url") ]
    ~bool_flags:[ "--remote"; "--yes"; "-y" ] args

(* --- machine execution (handlers/machine/*.ts) --- *)

let machine_report_error ?name error =
  prerr_endline (Machine.format_error ?name error);
  1

(* ensureMachineClient: --standalone and a disabled background
   service are refused before resolving the server connection. *)
let machine_client parsed =
  if has_bool parsed "--standalone" then
    Error
      (Machine.plain_error
         "--standalone starts a server for this command only; a machine needs one that keeps running.")
  else
    let paths = Global_paths.current () in
    let server = value_of parsed "--server" in
    let disabled =
      match Service.read_config paths () with
      | Ok config -> config.disabled = Some true
      | Error _ -> false
    in
    if server = None && disabled then
      Error
        (Machine.plain_error
           "Managing machines requires the background service; run `opencode service unset disabled` first.")
    else
      match
        Service.resolve_connection paths ?server ~standalone:false ()
      with
      | Error message -> Error (Machine.plain_error message)
      | Ok connection ->
          Ok
            (Machine.http_client
               ~endpoint:(Service.connection_endpoint connection))

(* Shared parse/validate for machine subcommands: help/version,
   unknown flags, --server/--url URL shapes, positional count. *)
let machine_parse ~help ~command ~value_flags ~bool_flags ~max_positionals
    ?required args =
  let invalid flag value expected =
    error_exit help
      (Printf.sprintf "Invalid value for flag %s: %s. %s" flag
         (Json.to_string (Json.String value)) expected)
  in
  if has_help args then begin
    print_string help;
    Error 0
  end
  else if has_version args then Error (print_version ())
  else
    match parse_spec ~command ~value_flags ~bool_flags args with
    | Error message -> Error (error_exit help message)
    | Ok parsed -> (
        match value_of parsed "--server" with
        | Some value -> (
            match Service.infer_server_url value with
            | Error _ ->
                Error
                  (invalid "--server" value
                     "Expected an http(s) server URL or a host such as \
                      example.com")
            | Ok inferred ->
                let parsed =
                  {
                    parsed with
                    values =
                      ("--server", inferred)
                      :: List.remove_assoc "--server" parsed.values;
                  }
                in
                Ok parsed)
        | None -> Ok parsed)
        |> (function
             | Error _ as error -> error
             | Ok parsed -> (
                 match value_of parsed "--url" with
                 | Some value -> (
                     match Service.parse_server_url value with
                     | Error _ ->
                         Error
                           (invalid "--url" value
                              "Expected an HTTP(S) server URL without \
                               credentials, query parameters, or a fragment")
                     | Ok url ->
                         Ok
                           {
                             parsed with
                             values =
                               ("--url", url)
                               :: List.remove_assoc "--url" parsed.values;
                           })
                 | None -> Ok parsed))
        |> function
        | Error _ as error -> error
        | Ok parsed -> (
            match (required, parsed.positionals) with
            | Some name, [] ->
                Error (error_exit help ("Missing required argument: " ^ name))
            | _ when List.length parsed.positionals > max_positionals ->
                let extra =
                  List.nth parsed.positionals max_positionals
                in
                Error
                  (error_exit help
                     (Printf.sprintf "Unexpected positional argument: %s"
                        (Json.to_string (Json.String extra))))
            | _ -> Ok parsed)

let machine_add_command args =
  match
    machine_parse ~help:machine_add_help ~command:"opencode machine add"
      ~value_flags:[ ("--url", "--url") ] ~bool_flags:[ "--replace" ]
      ~max_positionals:1 ~required:"name" args
  with
  | Error code -> code
  | Ok parsed -> (
      let name = List.hd parsed.positionals in
      match machine_client parsed with
      | Error error -> machine_report_error ~name error
      | Ok client -> (
          let urls =
            match value_of parsed "--url" with
            | Some url -> Ok [ url ]
            | None -> Machine.info_urls client
          in
          match urls with
          | Error error -> machine_report_error ~name error
          | Ok urls -> (
              let reach = Machine.machine_reach urls in
              match
                Machine.add client ~name ~reach
                  ~replace:(has_bool parsed "--replace")
              with
              | Error error -> machine_report_error ~name error
              | Ok invited ->
                  print_string
                    (Machine.format_add ~name:invited.name
                       ~join:invited.join ~expires:invited.expires
                       ~reach:(Option.value invited.reach ~default:reach)
                       ~tty:(Unix.isatty Unix.stdout)
                       ~now:
                         (int_of_float (Unix.gettimeofday () *. 1000.0)));
                  0)))

let machine_list_command args =
  match
    machine_parse ~help:machine_list_help ~command:"opencode machine list"
      ~value_flags:[] ~bool_flags:[] ~max_positionals:0 args
  with
  | Error code -> code
  | Ok parsed -> (
      match machine_client parsed with
      | Error error -> machine_report_error error
      | Ok client -> (
          match Machine.list client with
          | Error error -> machine_report_error error
          | Ok machines ->
              print_endline (Machine.format_list machines);
              0))

let machine_remove_command args =
  match
    machine_parse ~help:machine_remove_help
      ~command:"opencode machine remove" ~value_flags:[] ~bool_flags:[]
      ~max_positionals:1 ~required:"name" args
  with
  | Error code -> code
  | Ok parsed -> (
      let name = List.hd parsed.positionals in
      match machine_client parsed with
      | Error error -> machine_report_error ~name error
      | Ok client -> (
          match Machine.remove client ~name with
          | Error error -> machine_report_error ~name error
          | Ok () ->
              Printf.printf "Removed machine %s.\n" name;
              0))

let machine_update_command args =
  match
    machine_parse ~help:machine_update_help
      ~command:"opencode machine update"
      ~value_flags:[ ("--to", "--to") ]
      ~bool_flags:[ "--all"; "--force"; "--wait" ] ~max_positionals:1 args
  with
  | Error code -> code
  | Ok parsed -> (
      let name =
        match parsed.positionals with [] -> None | name :: _ -> Some name
      in
      match machine_client parsed with
      | Error error -> machine_report_error ?name error
      | Ok client -> (
          let output =
            {
              Machine.stdout = print_endline;
              stderr = prerr_endline;
            }
          in
          match
            Machine.run_update client ~name
              ~all:(has_bool parsed "--all")
              ~version:(value_of parsed "--to")
              ~force:(has_bool parsed "--force")
              ~wait:(has_bool parsed "--wait") ~output ()
          with
          | Error error -> machine_report_error ?name error
          | Ok failed -> if failed then 1 else 0))

let machine_command args =
  if parent_help_wins [ "add"; "list"; "remove"; "update" ] args then begin
    print_string machine_help;
    0
  end
  else
    match args with
    | [] ->
        print_string machine_help;
        0
    | ("--help" | "-h") :: _ ->
        print_string machine_help;
        0
    | ("--version" | "-v") :: _ -> print_version ()
    | "add" :: rest -> machine_add_command rest
    | "list" :: rest -> machine_list_command rest
    | "remove" :: rest -> machine_remove_command rest
    | "update" :: rest -> machine_update_command rest
    | arg :: _ when String.length arg > 0 && arg.[0] = '-' ->
        error_exit machine_help
          (Printf.sprintf
             "Unrecognized flag: %s in command opencode machine" arg)
    | arg :: _ ->
        error_exit machine_help
          (Printf.sprintf "Unknown subcommand \"%s\" for \"opencode machine\""
             arg)

(* --- root --- *)

(* --completions is a global flag: it wins over the command (even an
   unknown one), but --help wins over it and --version wins over a
   valid value. A missing/invalid value reports the invoked
   command's help + ERROR block, exit 1 (verified against the
   original binary). *)
let completions_help_for = function
  | "run" :: _ -> run_help
  | "mini" :: _ -> mini_help
  | "auth" :: "list" :: _ -> auth_list_help
  | "auth" :: "login" :: _ -> auth_login_help
  | "auth" :: "logout" :: _ -> auth_logout_help
  | "auth" :: "export" :: _ -> auth_export_help
  | "auth" :: "import" :: _ -> auth_import_help
  | "auth" :: "switch" :: _ -> auth_switch_help
  | "auth" :: _ -> auth_help
  | "models" :: _ -> models_help
  | "session" :: "list" :: _ -> session_list_help
  | "session" :: "delete" :: _ -> session_delete_help
  | "session" :: "export" :: _ -> session_export_help
  | "session" :: "import" :: _ -> session_import_help
  | "session" :: _ -> session_help
  | "debug" :: "paths" :: _ -> debug_paths_help
  | "debug" :: "agents" :: _ -> debug_agents_help
  | "debug" :: "config" :: _ -> debug_config_help
  | "debug" :: "heap-dump" :: _ -> debug_heap_dump_help
  | "debug" :: _ -> debug_help
  | "acp" :: _ -> acp_help
  | "stats" :: _ -> stats_help
  | "service" :: "get" :: _ -> service_get_help
  | "service" :: "set" :: _ -> service_set_help
  | "service" :: "unset" :: _ -> service_unset_help
  | "service" :: _ -> service_help
  | "serve" :: _ -> serve_help
  | "mcp" :: "list" :: _ -> mcp_list_help
  | "mcp" :: "add" :: _ -> mcp_add_help
  | "mcp" :: "auth" :: _ -> mcp_auth_help
  | "mcp" :: "logout" :: _ -> mcp_logout_help
  | "mcp" :: _ -> mcp_help
  | "plugin" :: "list" :: _ -> plugin_list_help
  | "plugin" :: "add" :: _ -> plugin_add_help
  | "plugin" :: "check" :: _ -> plugin_check_help
  | "plugin" :: "update" :: _ -> plugin_update_help
  | "plugin" :: "remove" :: _ -> plugin_remove_help
  | "plugin" :: _ -> plugin_help
  | ("upgrade" | "update") :: _ -> upgrade_help
  | "uninstall" :: _ -> uninstall_help
  | "api" :: _ -> api_help
  | "reload" :: _ -> reload_help
  | "machine" :: "add" :: _ -> machine_add_help
  | "machine" :: "list" :: _ -> machine_list_help
  | "machine" :: "remove" :: _ -> machine_remove_help
  | "machine" :: "update" :: _ -> machine_update_help
  | "machine" :: _ -> machine_help
  | "pair" :: _ -> pair_help
  | _ -> root_help

(* Returns [Some exit_code] when --completions decides the
   invocation, [None] to dispatch normally. *)
let completions_command args =
  let rec scan occurrences = function
    | [] | "--" :: _ -> List.rev occurrences
    | "--completions" :: rest ->
        let value, rest =
          match rest with
          | value :: rest'
            when value = "-" || value = ""
                 || not (String.length value > 1 && value.[0] = '-') ->
              (Some value, rest')
          | _ -> (None, rest)
        in
        scan (value :: occurrences) rest
    | arg :: rest ->
        let prefix = "--completions=" in
        if
          String.length arg >= String.length prefix
          && String.sub arg 0 (String.length prefix) = prefix
        then
          let value =
            String.sub arg (String.length prefix)
              (String.length arg - String.length prefix)
          in
          scan (Some value :: occurrences) rest
        else scan occurrences rest
  in
  match scan [] args with
  | [] -> None
  | occurrences ->
      (* --help wins, unless it is the token right after a bare
         --completions (then the value is simply missing). *)
      let help_is_value_slot =
        let rec go = function
          | "--completions" :: ("--help" | "-h") :: _ -> true
          | _ :: rest -> go rest
          | [] -> false
        in
        go args
      in
      if has_help args && not help_is_value_slot then None
      else
        let help = completions_help_for args in
        (match occurrences with
         | _ :: _ :: _ ->
             Some
               (error_exit help
                  (Printf.sprintf
                     "Invalid value for flag --completions: \"%d \
                      occurrences\". Expected: at most 1 value"
                     (List.length occurrences)))
         | [ None ] -> Some (error_exit help Completions.missing_message)
         | [ Some "" ] ->
             Some
               (error_exit help
                  "Missing value for flag --completions. Expected: \
                   \"bash\" | \"zsh\" | \"fish\" | \"powershell\" | \"sh\" | \
                   \"pwsh\"")
         | [ Some value ] -> (
             match Completions.script value with
             | Some script ->
                 if has_version args then None
                 else begin
                   print_string script;
                   flush stdout;
                   Some 0
                 end
             | None ->
                 Some
                   (error_exit help (Completions.invalid_message value)))
         | [] -> None)

let root_command args =
  if has_help args then begin
    print_string root_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode"
        ~value_flags:
          [
            ("--session", "--session"); ("-s", "--session");
            ("--prompt", "--prompt"); ("-p", "--prompt");
          ]
        ~bool_flags:[ "--auto"; "--continue"; "-c" ] args
    with
    | Error message -> error_exit root_help message
    | Ok parsed -> (
        match parsed.positionals with
        | [] ->
            root_tui ~directory:(Sys.getcwd ())
              ~prompt:(value_of parsed "--prompt")
              ~session_id:(value_of parsed "--session")
              ~continue_:
                (has_bool parsed "--continue" || has_bool parsed "-c")
        | [ directory ] when is_directory directory ->
            Sys.chdir directory;
            root_tui ~directory:(Sys.getcwd ())
              ~prompt:(value_of parsed "--prompt")
              ~session_id:(value_of parsed "--session")
              ~continue_:
                (has_bool parsed "--continue" || has_bool parsed "-c")
        | arg :: _ ->
            error_exit root_help
              (Printf.sprintf "No directory or command named \"%s\"" arg))

let rec run argv =
  match Array.to_list argv with
  | [] -> 1
  | [ _ ] -> root_command []
  | _ :: args -> (
      match completions_command args with
      | Some code -> code
      | None -> dispatch args)

and dispatch = function
  | "run" :: rest -> run_command rest
  | "mini" :: rest -> mini_command rest
  | "auth" :: rest -> auth_command rest
  | "models" :: rest -> models_command rest
  | "session" :: rest -> session_command rest
  | "debug" :: rest -> debug_command rest
  | "acp" :: rest -> acp_command rest
  | "stats" :: rest -> stats_command rest
  | "service" :: rest -> service_command rest
  | "serve" :: rest -> serve_command rest
  | "mcp" :: rest -> mcp_command rest
  | "plugin" :: rest -> plugin_command rest
  | ("upgrade" | "update") :: rest -> upgrade_command rest
  | "uninstall" :: rest -> uninstall_command rest
  | "api" :: rest -> api_command rest
  | "reload" :: rest -> reload_command rest
  | "machine" :: rest -> machine_command rest
  | "pair" :: rest -> pair_command rest
  | rest -> root_command rest
