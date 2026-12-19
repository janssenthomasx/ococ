(* Command surface mirrors opencode v2.5.1 (see docs/ALIGNMENT.md).
   Help text and flag names follow the original CLI; do not invent
   commands, flags, or output formats here. *)

(* version.ts: the build embeds OPENCODE_VERSION / OPENCODE_CHANNEL
   (script/index.ts); unset, this is the aligned release build. *)
(* Build-embedded identity: runtime OPENCODE_CHANNEL /
   OPENCODE_VERSION env vars do not change it (verified against
   the original binary: --version stays opencode v2.5.1). *)
let app_channel, version = Cli_wire.release_identity ()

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
      "  OpenCode command line interface (opencode-fast 0.1.39)";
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

let login_help =
  String.concat "\n"
    [
      "DESCRIPTION";
      "  Connect an integration (alias for auth login)";
      "";
      "USAGE";
      "  opencode login [flags] [<target>]";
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

let bool_expected =
  "\"true\" | \"yes\" | \"on\" | \"1\" | \"y\" | \"false\" | \"no\" | \"off\" | \
   \"0\" | \"n\""

let bool_of_string_opt = function
  | "true" | "yes" | "on" | "1" | "y" -> Some true
  | "false" | "no" | "off" | "0" | "n" -> Some false
  | _ -> None

let split_eq arg =
  match String.index_opt arg '=' with
  | Some i when i > 0 ->
      (String.sub arg 0 i, Some (String.sub arg (i + 1) (String.length arg - i - 1)))
  | _ -> (arg, None)

(* A help/version token: long, --h/--v, short, =bool forms, and
   short clusters containing h/v (Effect CLI cluster parsing;
   verified: -hv, -vh, -ch, -xh all show help). Tokens after [--]
   are positionals, never help/version. *)
let cluster_chars arg =
  let name, _ = split_eq arg in
  if
    String.length name > 1 && name.[0] = '-' && name.[1] <> '-'
  then
    Some
      (List.init (String.length name - 1) (fun i -> name.[i + 1]))
  else None

let help_version_token kind arg =
  let long, short = if kind = `Help then ("--help", 'h') else ("--version", 'v') in
  let name, inline = split_eq arg in
  if name = long || name = "--" ^ String.make 1 short
     || name = "-" ^ String.make 1 short
  then
    match inline with
    | None -> `Valid
    | Some "" -> `Missing
    | Some value -> (
        match bool_of_string_opt value with
        | Some _ -> `Valid
        | None -> `Invalid value)
  else
    match cluster_chars arg with
    | Some chars when List.mem short chars -> (
        (* Cluster: the inline value belongs to the last char
           (-hv=true is help, -vh=bogus invalid help, -hc=bogus
           valid help); earlier chars are bare occurrences. *)
        let last = List.nth chars (List.length chars - 1) in
        let single =
          List.length (List.filter (( = ) short) chars) = 1
        in
        match inline with
        | Some "" when last = short && single -> `Missing
        | Some value
          when last = short && single && bool_of_string_opt value = None ->
            `Invalid value
        | _ -> `Valid)
    | _ -> `No

let scan_help_version kind args =
  let short = if kind = `Help then 'h' else 'v' in
  let rec go valid invalid = function
    | [] | "--" :: _ -> (valid, invalid)
    | arg :: rest -> (
        match help_version_token kind arg with
        | `Valid ->
            (* Each cluster char is an occurrence: -hh and
               -hv=false --help are duplicate help. *)
            let occurrences =
              let name, _ = split_eq arg in
              if
                List.mem name
                  [ "--help"; "--version"; "--h"; "--v"; "-h"; "-v" ]
              then 1
              else
                match cluster_chars arg with
                | Some chars ->
                    List.length (List.filter (( = ) short) chars)
                | None -> 1
            in
            go (valid + occurrences) invalid rest
        | `Missing ->
            go valid
              (invalid
              @ [
                  Printf.sprintf "Missing value for flag %s. Expected %s"
                    (if kind = `Help then "--help" else "--version")
                    bool_expected;
                ])
              rest
        | `Invalid value ->
            go valid
              (invalid
              @ [
                  Printf.sprintf
                    "Invalid value for flag %s: %S. Expected %s"
                    (if kind = `Help then "--help" else "--version")
                    value bool_expected;
                ])
              rest
        | `No -> go valid invalid rest)
  in
  go 0 [] args

let has_help args = fst (scan_help_version `Help args) > 0

let has_version args = fst (scan_help_version `Version args) > 0

(* Effect CLI error shape: help on stdout, blank line + ERROR block
   on stderr, exit 1 (verified against the original binary).
   Multiple parse errors print ERRORS with one error per line; the
   message carries the leading S. *)
(* OPENCODE_PRINT_LOGS=1 (observability/logging.ts): the cli
   starting line on stderr before anything else, and a cli
   process failed line on failure. --print-logs alone does not
   emit these for help/version (verified against the original
   binary). Timestamp/run id are per-process, as in the
   original. *)
exception Cli_exit of int

let print_logs_state : (string * string list * bool) option ref = ref None

let log_timestamp () =
  let now = Unix.gettimeofday () in
  let tm = Unix.gmtime now in
  let ms = int_of_float ((now -. floor now) *. 1000.) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ" (tm.Unix.tm_year + 1900)
    (tm.Unix.tm_mon + 1) tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min
    tm.Unix.tm_sec ms

let json_escape text =
  let buffer = Buffer.create (String.length text + 8) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | '\t' -> Buffer.add_string buffer "\\t"
      | c when Char.code c < 0x20 ->
          Buffer.add_string buffer (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buffer c)
    text;
  Buffer.contents buffer

let log_args args =
  "["
  ^ String.concat ","
      (List.map (fun arg -> "\\\"" ^ json_escape arg ^ "\\\"") args)
  ^ "]"

(* util/observability/logging.ts minimumLogLevel: OPENCODE_LOG_LEVEL
   DEBUG/INFO/WARN/ERROR (any case), anything else means INFO.
   The cli starting line is INFO, cli process failed is ERROR. *)
let log_level_rank () =
  match Sys.getenv_opt "OPENCODE_LOG_LEVEL" with
  | Some value -> (
      match String.uppercase_ascii value with
      | "DEBUG" -> 0
      | "INFO" -> 1
      | "WARN" -> 2
      | "ERROR" -> 3
      | _ -> 1)
  | None -> 1

(* cli/index.ts loggedArgs: values after [service set] (or
   [service set env <name>]) may be secrets and are redacted. *)
let logged_args args =
  let rec find index = function
    | "service" :: "set" :: rest ->
        index
        + (match rest with "env" :: _ -> 4 | _ -> 3)
    | _ :: rest -> find (index + 1) rest
    | [] -> List.length args
  in
  let kept = find 0 args in
  List.mapi (fun index arg -> if index < kept then arg else "<redacted>") args

(* Observability file logger: every process appends to
   <log>/opencode.log; OPENCODE_PRINT_LOGS=1 also mirrors to
   stderr. Global directories are created first, as
   Global.acquire does before any command runs. *)
let log_trim_started = ref false

let append_log_line line =
  try
    let paths = Global_paths.current () in
    Global_paths.ensure_directories paths;
    if not !log_trim_started then begin
      log_trim_started := true;
      let target =
        Filename.concat paths.Global_paths.log "opencode.log"
      in
      Logging.trim target;
      (* fileLogger: repeat trim spaced LOG_TRIM_INTERVAL (1 hour)
         for the life of the process, not only at first write. *)
      ignore
        (Thread.create
           (fun () ->
             let rec loop () =
               Thread.delay Logging.log_trim_interval_seconds;
               Logging.trim target;
               loop ()
             in
             loop ())
           ())
    end;
    let channel =
      open_out_gen
        [ Open_append; Open_creat; Open_binary ]
        0o666
        (Filename.concat paths.Global_paths.log "opencode.log")
    in
    output_string channel line;
    close_out channel
  with Sys_error _ | Unix.Unix_error _ -> ()

let print_logs_start args =
  let args = logged_args args in
  let seed =
    int_of_float (Unix.gettimeofday () *. 1000.) lxor Unix.getpid ()
  in
  let run_id = Printf.sprintf "%08x" (seed land 0xffffffff) in
  let print_logs_flag =
    let rec scan state = function
      | [] | "--" :: _ -> state
      | "--print-logs" :: rest -> scan true rest
      | "--no-print-logs" :: rest -> scan false rest
      | arg :: rest ->
          let name, inline = split_eq arg in
          if name = "--print-logs" then
            scan
              (match inline with
               | Some value -> bool_of_string_opt value = Some true
               | None -> true)
              rest
          else if name = "--no-print-logs" then scan false rest
          else scan state rest
    in
    scan false args
  in
  print_logs_state := Some (run_id, args, print_logs_flag);
  if log_level_rank () <= 1 then begin
    let line =
      Printf.sprintf
        "timestamp=%s level=INFO run=%s message=\"cli starting\" \
         version=%s channel=%s local=false args=\"%s\" role=cli\n"
        (log_timestamp ()) run_id version app_channel (log_args args)
    in
    append_log_line line;
    if Sys.getenv_opt "OPENCODE_PRINT_LOGS" = Some "1" then
      prerr_string line
  end
  else
    (* Directories still exist even when the INFO line is
       filtered out by the log level. *)
    (try Global_paths.ensure_directories (Global_paths.current ())
     with Sys_error _ | Unix.Unix_error _ -> ())

let print_logs_failed cause =
  match !print_logs_state with
  | None -> ()
  | Some (run_id, args, _) when log_level_rank () <= 3 ->
      let line =
        Printf.sprintf
          "timestamp=%s level=ERROR run=%s message=\"cli process \
           failed\" cause=\"%s\" args=\"%s\" role=cli\n"
          (log_timestamp ()) run_id cause (log_args args)
      in
      append_log_line line;
      if Sys.getenv_opt "OPENCODE_PRINT_LOGS" = Some "1" then
        prerr_string line
  | Some _ -> ()

(* Handler failure with the original's stack frames (Cause.pretty
   shape); caught in [run]'s guard. The kind mirrors Effect:
   Effect.fail is Fail, a thrown error is Die; it only shows in
   the OPENCODE_PRINT_LOGS cause. *)
type handler_cause = Fail | Die

exception Handler_error of handler_cause * string * string list

(* Preformatted Cause.pretty (named error + frames + [cause] chain),
   e.g. NpmInstallFailedError / UnknownError tryPromise. *)
exception Handler_pretty of handler_cause * string

let handler_fail message frames = Handler_error (Fail, message, frames)
let handler_die message frames = Handler_error (Die, message, frames)

let error_exit ?(handler_log = false) help message =
  print_string help;
  if
    String.length message > 0
    && (message.[0] = '\n'
       || (String.length message > 1 && message.[0] = 'S'
          && message.[1] = '\n'))
  then Printf.eprintf "\nERROR%s\n" message
  else Printf.eprintf "\nERROR\n  %s\n" message;
  print_logs_failed
    "Cause([Fail(~effect/cli/CliError/ShowHelp: Help requested)])";
  (* Root handler ShowHelp (unknown directory/command) with
     --print-logs: the original also mirrors the cli process
     failed line to stderr, even at --log-level none; plain
     parse errors do not. *)
  (if handler_log && Sys.getenv_opt "OPENCODE_PRINT_LOGS" <> Some "1" then
     match !print_logs_state with
     | Some (run_id, args, true) ->
         prerr_string
           (Printf.sprintf
              "timestamp=%s level=ERROR run=%s message=\"cli process \
               failed\" \
               cause=\"Cause([Fail(~effect/cli/CliError/ShowHelp: Help \
               requested)])\" args=\"%s\" role=cli\n"
              (log_timestamp ()) run_id (log_args args))
     | _ -> ());
  1

let format_errors = function
  | [ error ] -> "  " ^ error |> fun s -> "\n" ^ s
  | errors -> "S\n  " ^ String.concat "\n  " errors

let print_version () =
  print_endline ("opencode v" ^ version);
  0

(* Startup dependency gate (user-requested first-run list +
   install prompt): armed in [run] for every invocation but
   only flushed by a real startup command (root TUI, run, mini,
   serve, acp) after its arguments parse, so parse errors,
   help/version, wizard and management commands never print
   the list. *)
let deps_gate_pending = ref false

let flush_deps_gate () =
  if !deps_gate_pending then begin
    deps_gate_pending := false;
    let gate =
      Deps.gate
        ~bin:(Some (Global_paths.current ()).bin)
        ~state_dir:(Global_paths.current ()).state
        ~interactive:(Unix.isatty Unix.stdin && Unix.isatty Unix.stderr)
        ~read_line:(fun () ->
          try Some (input_line stdin) with End_of_file -> None)
        ~write:(fun text ->
          prerr_string text;
          flush stderr)
        ~run_command:Deps.run_install ~euid:(Unix.geteuid ()) ()
    in
    match (gate.Deps.exit_code, gate.Deps.message) with
    | Some code, message ->
        prerr_endline message;
        raise (Cli_exit code)
    | None, "" -> ()
    | None, warning -> prerr_endline warning
  end

(* Did-you-mean: Levenshtein distance <= 2 on dash-stripped names,
   candidates are the command's own flags (global flags and
   help/version excluded; verified against the original binary). *)
let levenshtein a b =
  let la = String.length a and lb = String.length b in
  let prev = Array.init (lb + 1) (fun j -> j) in
  for i = 1 to la do
    let cur = Array.make (lb + 1) i in
    for j = 1 to lb do
      let cost = if a.[i - 1] = b.[j - 1] then 0 else 1 in
      cur.(j) <-
        min (min (prev.(j) + 1) (cur.(j - 1) + 1)) (prev.(j - 1) + cost)
    done;
    Array.blit cur 0 prev 0 (lb + 1)
  done;
  prev.(lb)

let strip_dashes name =
  let rec go i =
    if i < String.length name && name.[i] = '-' then go (i + 1) else i
  in
  let i = go 0 in
  String.sub name i (String.length name - i)

let suggestions candidates name =
  let target = strip_dashes name in
  let scored =
    List.map
      (fun candidate -> (candidate, levenshtein target (strip_dashes candidate)))
      candidates
  in
  match scored with
  | [] -> []
  | _ ->
      let best =
        List.fold_left (fun acc (_, d) -> min acc d) max_int scored
      in
      if best > 2 then []
      else
        List.filter_map
          (fun (candidate, d) -> if d = best then Some candidate else None)
          scored

let did_you_mean candidates name =
  match suggestions candidates name with
  | [] -> ""
  | found ->
      "\n\n  Did you mean this?\n"
      ^ String.concat "\n" (List.map (fun c -> "    " ^ c) found)

let unrecognized_flag ~command ~candidates name =
  Printf.sprintf "Unrecognized flag: %s in command %s%s" name command
    (did_you_mean candidates name)

let unknown_subcommand ~command ~candidates name =
  Printf.sprintf "Unknown subcommand %S for %S%s" name command
    (did_you_mean candidates name)

let unexpected_positionals extras =
  match extras with
  | [ extra ] -> Printf.sprintf "Unexpected positional argument: %S" extra
  | _ ->
      "Unexpected positional arguments: "
      ^ String.concat ", " (List.map (Printf.sprintf "%S") extras)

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

let expected_of_flag ~command canonical =
  match (command, canonical) with
  | _, "--log-level" ->
      "all | trace | debug | info | warn | warning | error | fatal | none"
  | _, "--completions" -> "bash | zsh | fish | powershell | sh | pwsh"
  | "opencode auth list", "--format" -> "default | json"
  | "opencode session list", "--format" -> "table | json"
  | "opencode upgrade", "--method" ->
      "curl | npm | pnpm | bun | yarn | vp | brew | winget"
  | "opencode mcp add", ("--header" | "--env") -> "key=value"
  | "opencode api", "--param" -> "key=value"
  | _, ("--port" | "--days" | "--year" | "--limit" | "--max-count"
       | "--replay-limit") ->
      "integer"
  | _ -> "string"

let missing_value_message ~command canonical =
  Printf.sprintf "Missing value for flag %s. Expected: %s" canonical
    (expected_of_flag ~command canonical)

(* Integer flags (commands.ts Flag.Int + optional Schema checks):
   the value first parses as a finite decimal number (non-numeric
   text reports "a string representing a finite number"), then
   must be a safe integer ("Expected an integer" for 1.5, .5,
   5e-1 and magnitudes past 2^53-1), then the per-flag schema
   range. Verified against the original binary: +5, 007 and 1e3
   are accepted; 0x10, 5., Infinity and NaN are not numeric. *)
let int_flag_range = function
  | "--days" -> Some (0, None)
  | "--year" -> Some (1970, Some 9999)
  | "--limit" | "--max-count" -> Some (1, None)
  | "--port" -> Some (0, Some 65535)
  | "--replay-limit" -> None
  | _ -> None

let is_int_flag canonical =
  List.mem canonical
    [ "--port"; "--days"; "--year"; "--limit"; "--max-count";
      "--replay-limit" ]

let parse_int_flag canonical text =
  let invalid expected =
    Error
      (Printf.sprintf "Invalid value for flag %s: %S. %s" canonical text
         expected)
  in
  let numeric =
    let n = String.length text in
    let digit i = i < n && text.[i] >= '0' && text.[i] <= '9' in
    let rec digits i = if digit i then digits (i + 1) else i in
    let i = if n > 0 && (text.[0] = '+' || text.[0] = '-') then 1 else 0 in
    let int_end = digits i in
    let mantissa_end, mantissa_ok =
      if int_end > i then
        if int_end < n && text.[int_end] = '.' then
          let frac_end = digits (int_end + 1) in
          (frac_end, frac_end > int_end + 1)
        else (int_end, true)
      else if i < n && text.[i] = '.' then
        let frac_end = digits (i + 1) in
        (frac_end, frac_end > i + 1)
      else (i, false)
    in
    if not mantissa_ok then false
    else if mantissa_end = n then true
    else if text.[mantissa_end] = 'e' || text.[mantissa_end] = 'E' then
      let j =
        if
          mantissa_end + 1 < n
          && (text.[mantissa_end + 1] = '+'
             || text.[mantissa_end + 1] = '-')
        then mantissa_end + 2
        else mantissa_end + 1
      in
      let exp_end = digits j in
      exp_end > j && exp_end = n
    else false
  in
  if not numeric then
    invalid "Expected a string representing a finite number"
  else
    let value = float_of_string text in
    if
      (not (Float.is_integer value))
      || abs_float value > 9007199254740991.
    then invalid "Expected an integer"
    else
      let n = int_of_float value in
      (* Schema range errors echo the normalized number, not the
         raw token (+0 / 0e3 / -0 report "0", +70000 reports
         "70000"); the finite/integer errors above echo the raw
         token. Verified against the original binary. *)
      let invalid_schema expected =
        Error
          (Printf.sprintf "Invalid value for flag %s: %S. %s" canonical
             (string_of_int n) expected)
      in
      match int_flag_range canonical with
      | Some (minimum, None) when n < minimum ->
          invalid_schema
            (Printf.sprintf
               "Expected: Schema validation failed: Expected a value \
                greater than or equal to %d"
               minimum)
      | Some (minimum, Some maximum) when n < minimum || n > maximum ->
          invalid_schema
            (Printf.sprintf
               "Expected: Schema validation failed: Expected a value \
                between %d and %d"
               minimum maximum)
      | _ -> Ok n

(* Empty inline value (--format=): choice/integer flags report a
   missing value with the validation phrasing; string flags accept
   the empty string (verified against the original binary). *)
let empty_value_message ~command canonical =
  let expected = expected_of_flag ~command canonical in
  if expected = "integer" then
    Some
      (Printf.sprintf
         "Missing value for flag %s. Expected a string representing a \
          finite number"
         canonical)
  else if String.contains expected '|' then
    Some
      (Printf.sprintf "Missing value for flag %s. Expected: %s" canonical
         (String.concat " | "
            (List.map
               (fun choice -> Printf.sprintf "%S" (String.trim choice))
               (String.split_on_char '|' expected))))
  else None

let repeatable_flags =
  [ "--answer"; "--header"; "--env"; "--cors"; "--file"; "--param" ]

let flag_like token =
  String.length token > 1 && token.[0] = '-'
  && (token.[1] = '-' || (token.[1] >= 'a' && token.[1] <= 'z')
     || (token.[1] >= 'A' && token.[1] <= 'Z'))

(* Effect CLI: a negative numeric token (-1, -1.5, -.5, -1e3) is a
   positional argument, never a short-flag cluster (verified
   against the original binary). *)
let negative_numeric token =
  let n = String.length token in
  let digit i = i < n && token.[i] >= '0' && token.[i] <= '9' in
  let rec digits i = if digit i then digits (i + 1) else i in
  if n < 2 || token.[0] <> '-' then false
  else
    let int_end = digits 1 in
    let mantissa_end, ok =
      if int_end > 1 then
        if int_end < n && token.[int_end] = '.' then
          let frac_end = digits (int_end + 1) in
          (frac_end, true)
        else (int_end, true)
      else if token.[1] = '.' then
        let frac_end = digits 2 in
        (frac_end, frac_end > 2)
      else (1, false)
    in
    if not ok then false
    else if mantissa_end = n then true
    else if token.[mantissa_end] = 'e' || token.[mantissa_end] = 'E' then
      let j =
        if
          mantissa_end + 1 < n
          && (token.[mantissa_end + 1] = '+'
             || token.[mantissa_end + 1] = '-')
        then mantissa_end + 2
        else mantissa_end + 1
      in
      let exp_end = digits j in
      exp_end > j && exp_end = n
    else false

(* [arity] = (min, max, missing messages by count): positional arity is
   checked before flag value validation, matching Effect CLI
   (verified: api --log-level bogus reports the missing required
   argument, stats extra --log-level bogus the unexpected
   positional). Unknown-flag / missing-value errors still win. *)
let parse_spec ?(server_flags = true) ?arity ~command ~value_flags ~bool_flags
    args =
  let local_candidates =
    List.filter
      (fun name ->
        not (List.mem name [ "--help"; "-h"; "--version"; "-v" ]))
      (bool_flags @ List.map fst value_flags)
  in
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
  let errors = ref [] in
  (* (is_global, message): local flag validation beats positional
     arity, global flag validation (--log-level/--completions)
     loses to it (verified against the original binary). *)
  let validation = ref [] in
  let add_validation ?(duplicate = false) canonical message =
    let is_global =
      List.mem canonical [ "--log-level"; "--completions"; "--server" ]
    in
    (* Duplicate-occurrence validation beats value validation for
       the same flag (pair --url a --url b reports occurrences). *)
    if duplicate then validation := (is_global, message) :: !validation
    else validation := !validation @ [ (is_global, message) ]
  in
  let counts = ref [] in
  let count canonical =
    let n =
      match List.assoc_opt canonical !counts with
      | Some n -> n + 1
      | None -> 1
    in
    counts := (canonical, n) :: List.remove_assoc canonical !counts;
    if n = 2 && not (List.mem canonical repeatable_flags) then
      add_validation ~duplicate:true canonical
        (Printf.sprintf
           "Invalid value for flag %s: \"2 occurrences\". Expected: at \
            most 1 value"
           canonical)
  in
  (* Short bool aliases share the long flag's canonical name so
     duplicates across spellings count together (-c/--continue). *)
  let bool_canonical name =
    match
      List.assoc_opt name
        [ ("-c", "--continue"); ("-f", "--force"); ("-y", "--yes") ]
    with
    | Some long when List.mem long bool_flags -> long
    | _ -> name
  in
  let add_bool bools canonical value =
    let canonical = bool_canonical canonical in
    count canonical;
    if value then
      if List.mem canonical bools then bools
      else
        canonical
        :: List.filter
             (fun name -> name <> "--no" ^ String.sub canonical 1 (String.length canonical - 1))
             bools
    else
      (* Record the negation so default-true bools (--replay) can
         tell --no-replay from absence. *)
      let marker =
        if String.length canonical > 2 && canonical.[1] = '-' then
          "--no-" ^ String.sub canonical 2 (String.length canonical - 2)
        else canonical
      in
      marker :: List.filter (fun name -> name <> canonical) bools
  in
  let record_value canonical value values =
    (match (canonical, value) with
     | "--log-level", value
       when not
              (List.mem value
                 [ "all"; "trace"; "debug"; "info"; "warn"; "warning";
                   "error"; "fatal"; "none" ]) ->
         add_validation "--log-level"
           (Printf.sprintf
              "Invalid value for flag --log-level: %S. Expected: \
               \"all\" | \"trace\" | \"debug\" | \"info\" | \"warn\" | \
               \"warning\" | \"error\" | \"fatal\" | \"none\""
              value)
     | "--completions", value
       when not
              (List.mem value
                 [ "bash"; "zsh"; "fish"; "powershell"; "sh"; "pwsh" ]) ->
         add_validation "--completions"
           (Printf.sprintf
              "Invalid value for flag --completions: %S. Expected: \
               \"bash\" | \"zsh\" | \"fish\" | \"powershell\" | \"sh\" | \
               \"pwsh\""
              value)
     | "--server", "" ->
         errors :=
           !errors
           @ [
               "Missing value for flag --server. Expected an http(s) \
                server URL or a host such as example.com";
             ]
     | "--server", value
       when (let valid_host_port host =
               let hostname, port =
                 if String.length host > 0 && host.[0] = '[' then
                   match String.index_opt host ']' with
                   | Some i ->
                       ( String.sub host 0 (i + 1),
                         if i + 1 < String.length host
                            && host.[i + 1] = ':'
                         then
                           Some
                             (String.sub host (i + 2)
                                (String.length host - i - 2))
                         else if i + 1 = String.length host then None
                         else Some "" )
                   | None -> (host, Some "")
                 else
                   match String.rindex_opt host ':' with
                   | Some i ->
                       ( String.sub host 0 i,
                         Some
                           (String.sub host (i + 1)
                              (String.length host - i - 1)) )
                   | None -> (host, None)
               in
               hostname <> ""
               && String.for_all
                    (fun c ->
                      (c >= 'a' && c <= 'z')
                      || (c >= 'A' && c <= 'Z')
                      || (c >= '0' && c <= '9')
                      || String.contains "._-[]:" c)
                    hostname
               &&
               match port with
               | None -> true
               | Some port ->
                   port <> ""
                   && String.for_all
                        (fun c -> c >= '0' && c <= '9')
                        port
             in
             let authority =
               match String.index_opt value ':' with
               | Some i
                 when i + 2 < String.length value
                      && String.sub value (i + 1) 2 = "//" ->
                   if
                     not
                       (List.mem (String.sub value 0 i)
                          [ "http"; "https" ])
                   then None
                   else
                     let rest =
                       String.sub value (i + 3)
                         (String.length value - i - 3)
                     in
                     Some
                       (match String.index_opt rest '/' with
                        | Some j -> String.sub rest 0 j
                        | None -> rest)
               | _ ->
                   Some
                     (match String.index_opt value '/' with
                      | Some j -> String.sub value 0 j
                      | None -> value)
             in
             String.exists
               (fun c -> c = ' ' || c = '\t' || c = '\n' || c = '@')
               value
             ||
             match authority with
             | None -> true
             | Some host -> not (valid_host_port host)) ->
         add_validation "--server"
           (Printf.sprintf
              "Invalid value for flag --server: %S. Expected an http(s) \
               server URL or a host such as example.com"
              value)
     | canonical, value
       when expected_of_flag ~command canonical = "key=value" -> (
         match String.index_opt value '=' with
         | None ->
             add_validation canonical
               (Printf.sprintf
                  "Invalid value for flag %s: %S. Expected: Invalid \
                   key=value format. Expected format: key=value, got: %s"
                  canonical value value)
         | Some i when i = 0 || i = String.length value - 1 ->
             add_validation canonical
               (Printf.sprintf
                  "Invalid value for flag %s: %S. Expected: Invalid \
                   key=value format. Both key and value must be \
                   non-empty. Got: %s"
                  canonical value value)
         | Some _ -> ())
     | canonical, value
       when (match (command, canonical) with
             | "opencode auth list", "--format" ->
                 not (List.mem value [ "default"; "json" ])
             | "opencode session list", "--format" ->
                 not (List.mem value [ "table"; "json" ])
             | "opencode upgrade", "--method" ->
                 not
                   (List.mem value
                      [ "curl"; "npm"; "pnpm"; "bun"; "yarn"; "vp"; "brew";
                        "winget" ])
             | _ -> false) ->
         let choices =
           match (command, canonical) with
           | "opencode auth list", _ -> [ "default"; "json" ]
           | "opencode session list", _ -> [ "table"; "json" ]
           | _ ->
               [ "curl"; "npm"; "pnpm"; "bun"; "yarn"; "vp"; "brew";
                 "winget" ]
         in
         add_validation canonical
           (Printf.sprintf "Invalid value for flag %s: %S. Expected: %s"
              canonical value
              (String.concat " | "
                 (List.map (Printf.sprintf "%S") choices)))
     | "--url", value
       when command = "opencode pair" && value <> ""
            && (match Service.parse_server_url value with
                | Ok _ -> false
                | Error _ -> true) ->
         add_validation "--url"
           (Printf.sprintf
              "Invalid value for flag --url: %S. Expected an HTTP(S) \
               server URL without credentials, query parameters, or a \
               fragment"
              value)
     | canonical, value when is_int_flag canonical -> (
         match parse_int_flag canonical value with
         | Ok _ -> ()
         | Error message -> add_validation canonical message)
     | _ -> ());
    (canonical, value) :: values
  in
  let bool_inline ?(negated = false) ?(space_form = false) canonical inline =
    match inline with
    | None -> Some true
    | Some value when negated ->
        (* --no-thinking=false is itself invalid (verified). *)
        errors :=
          !errors
          @ [
              Printf.sprintf
                "Invalid value for flag %s: %S. Expected: omit the value \
                 and use --no-%s%s by itself to set %s to false"
                canonical value
                (String.sub canonical 2 (String.length canonical - 2))
                (if space_form then "" else "=" ^ value)
                canonical;
            ];
        None
    | Some "" ->
        errors :=
          !errors
          @ [
              Printf.sprintf "Missing value for flag %s. Expected %s"
                canonical bool_expected;
            ];
        None
    | Some value -> (
        match bool_of_string_opt value with
        | Some parsed -> Some parsed
        | None ->
            add_validation canonical
              (Printf.sprintf "Invalid value for flag %s: %S. Expected %s"
                 canonical value bool_expected);
            None)
  in
  (* Resolve a long name: exact, --<short> alias, --no-<bool>. *)
  let resolve_long name =
    match List.assoc_opt name value_flags with
    | Some canonical -> `Value canonical
    | None ->
        if List.mem name bool_flags then
          if
            String.length name > 5
            && String.sub name 0 5 = "--no-"
            && List.mem ("--" ^ String.sub name 5 (String.length name - 5))
                 bool_flags
          then
            `Bool
              ("--" ^ String.sub name 5 (String.length name - 5), true)
          else `Bool (name, false)
        else if
          String.length name > 5
          && String.sub name 0 5 = "--no-"
          && List.mem ("--" ^ String.sub name 5 (String.length name - 5))
               bool_flags
        then
          `Bool ("--" ^ String.sub name 5 (String.length name - 5), true)
        else if String.length name = 3 && name.[0] = '-' && name.[1] = '-'
        then
          let short = "-" ^ String.make 1 name.[2] in
          match List.assoc_opt short value_flags with
          | Some canonical -> `Value canonical
          | None ->
              if List.mem short bool_flags then `Bool (short, false)
              else `Unknown
        else `Unknown
  in
  let rec loop values bools pos = function
    | [] -> (values, bools, pos)
    | "--" :: rest -> (values, bools, List.rev pos @ rest |> List.rev)
    | arg :: rest -> (
        let name, inline = split_eq arg in
        if name = "--" && inline <> None then
          (* --=foo: empty flag name is a positional in the
             original (root: No directory or command named). *)
          loop values bools (arg :: pos) rest
        else if String.length name >= 2 && name.[0] = '-' && name.[1] = '-' then
          match resolve_long name with
          | `Value canonical -> (
              count canonical;
              match inline with
              | Some "" -> (
                  match empty_value_message ~command canonical with
                  | Some message ->
                      errors := !errors @ [ message ];
                      loop values bools pos rest
                  | None -> loop (record_value canonical "" values) bools pos rest)
              | Some value -> loop (record_value canonical value values) bools pos rest
              | None -> (
                  match rest with
                  | value :: rest' when not (flag_like value) ->
                      loop (record_value canonical value values) bools pos rest'
                  | _ ->
                      errors :=
                        !errors @ [ missing_value_message ~command canonical ];
                      loop values bools pos rest))
          | `Bool (canonical, negated) -> (
              (* A boolean flag consumes a following boolean literal
                 token as its value (stats --models false,
                 run --thinking true); --no-<bool> <literal> is the
                 omit-the-value error. Verified against the
                 original binary. *)
              let inline, rest, space_form =
                match (inline, rest) with
                | None, next :: rest'
                  when bool_of_string_opt next <> None ->
                    (Some next, rest', true)
                | _ -> (inline, rest, false)
              in
              match bool_inline ~negated ~space_form canonical inline with
              | Some value ->
                  loop values
                    (add_bool bools canonical (value <> negated))
                    pos rest
              | None ->
                  count (bool_canonical canonical);
                  loop values bools pos rest)
          | `Unknown ->
              errors :=
                !errors
                @ [
                    unrecognized_flag ~command ~candidates:local_candidates
                      name;
                  ];
              loop values bools pos rest
        else if negative_numeric arg then
          loop values bools (arg :: pos) rest
        else if String.length name > 1 && name.[0] = '-' then
          (* Short cluster: each character is a flag; a value flag
             takes =value or the next argument only when last. *)
          let chars =
            List.init (String.length name - 1) (fun i -> name.[i + 1])
          in
          let rec cluster values bools = function
            | [] -> loop values bools pos rest
            | [ last ] -> (
                let short = "-" ^ String.make 1 last in
                match List.assoc_opt short value_flags with
                | Some canonical -> (
                    count canonical;
                    match inline with
                    | Some "" -> (
                        match empty_value_message ~command canonical with
                        | Some message ->
                            errors := !errors @ [ message ];
                            loop values bools pos rest
                        | None ->
                            loop (record_value canonical "" values) bools pos rest)
                    | Some value ->
                        loop (record_value canonical value values) bools pos rest
                    | None -> (
                        match rest with
                        | value :: rest' when not (flag_like value) ->
                            loop (record_value canonical value values) bools pos
                              rest'
                        | _ ->
                            errors :=
                              !errors
                              @ [ missing_value_message ~command canonical ];
                            loop values bools pos rest))
                | None ->
                    if List.mem short bool_flags then
                      let inline, rest =
                        match (inline, rest) with
                        | None, next :: rest'
                          when bool_of_string_opt next <> None ->
                            (Some next, rest')
                        | _ -> (inline, rest)
                      in
                      match bool_inline short inline with
                      | Some value ->
                          loop values (add_bool bools short value) pos rest
                      | None ->
                          count (bool_canonical short);
                          loop values bools pos rest
                    else if last = 'h' || last = 'v' then
                      loop values bools pos rest
                    else begin
                      errors :=
                        !errors
                        @ [
                            unrecognized_flag ~command
                              ~candidates:local_candidates short;
                          ];
                      loop values bools pos rest
                    end)
            | char :: more -> (
                let short = "-" ^ String.make 1 char in
                match List.assoc_opt short value_flags with
                | Some canonical ->
                    count canonical;
                    errors :=
                      !errors @ [ missing_value_message ~command canonical ];
                    cluster values bools more
                | None ->
                    if List.mem short bool_flags then
                      cluster values (add_bool bools short true) more
                    else if char = 'h' || char = 'v' then
                      cluster values bools more
                    else begin
                      errors :=
                        !errors
                        @ [
                            unrecognized_flag ~command
                              ~candidates:local_candidates short;
                          ];
                      cluster values bools more
                    end)
          in
          cluster values bools chars
        else loop values bools (arg :: pos) rest)
  in
  let values, bools, pos = loop [] [] [] args in
  let positionals = List.rev pos in
  let arity =
    match arity with
    | Some _ -> arity
    | None ->
        (* Positional arity per command spec (commands.ts). *)
        let spec minimum maximum missing =
          Some (minimum, maximum, missing)
        in
        (match command with
         | "opencode api" ->
             spec 1 (Some 2)
               [ "Missing required argument: operation | method path" ]
         | "opencode mcp add" ->
             spec 1 None [ "Missing required argument: name" ]
         | "opencode plugin add" ->
             spec 1 (Some 1) [ "Missing required argument: package" ]
         | "opencode plugin remove" ->
             spec 1 (Some 1) [ "Missing required argument: package" ]
         | "opencode machine add" | "opencode machine remove"
         | "opencode mcp logout" ->
             spec 1 (Some 1) [ "Missing required argument: name" ]
         | "opencode session delete" ->
             spec 1 (Some 1) [ "Missing required argument: sessionID" ]
         | "opencode session import" ->
             spec 1 (Some 1) [ "Missing required argument: file" ]
         | "opencode service set" ->
             spec 2 (Some 3)
               [ "Missing required argument: key";
                 "Missing required argument: value" ]
         | "opencode service unset" ->
             spec 1 (Some 2) [ "Missing required argument: key" ]
         | "opencode service get" | "opencode auth logout"
         | "opencode auth switch" ->
             spec 0 (Some 2) []
         | "opencode auth login" | "opencode auth export"
         | "opencode auth import" | "opencode session export"
         | "opencode mcp auth"
         | "opencode plugin check" | "opencode plugin update"
         | "opencode machine update" | "opencode upgrade" ->
             spec 0 (Some 1) []
         | "opencode debug paths" -> spec 0 None []
         | "opencode mini" | "opencode auth list" | "opencode models"
         | "opencode session list" | "opencode acp" | "opencode stats"
         | "opencode serve" | "opencode mcp list"
         | "opencode plugin list" | "opencode debug agents"
         | "opencode debug config" | "opencode debug heap-dump"
         | "opencode uninstall" | "opencode reload" | "opencode pair"
         | "opencode machine list" ->
             spec 0 (Some 0) []
         | _ -> None)
  in
  let arity_error =
    match arity with
    | None -> None
    | Some (minimum, maximum, missing) ->
        let count = List.length positionals in
        if count < minimum then
          Some
            (match List.nth_opt missing count with
             | Some message -> message
             | None -> "Missing required argument")
        else
          match maximum with
          | Some maximum when count > maximum ->
              Some
                (unexpected_positionals
                   (List.filteri (fun i _ -> i >= maximum) positionals))
          | _ -> None
  in
  let local_validation =
    List.find_map
      (fun (is_global, message) -> if is_global then None else Some message)
      !validation
  in
  let global_validation =
    List.find_map
      (fun (is_global, message) -> if is_global then Some message else None)
      !validation
  in
  match (!errors, local_validation, arity_error, global_validation) with
  | [], None, None, None ->
      Ok { values = List.rev values; bools = List.rev bools; positionals }
  | [], Some message, _, _ -> Error (format_errors [ message ])
  | [], None, Some message, _ -> Error (format_errors [ message ])
  | [], None, None, Some message -> Error (format_errors [ message ])
  | errors, _, _, _ -> Error (format_errors errors)

let value_of parsed name = List.assoc_opt name parsed.values
let has_bool parsed name = List.mem name parsed.bools

(* Extra positionals beyond [max]: original wording, checked
   before any context load so the error is immediate. *)

let require_positionals ~help ~max parsed =
  match
    let count = List.length parsed.positionals in
    if count <= max then None
    else
      Some
        (unexpected_positionals
           (List.filteri (fun i _ -> i >= max) parsed.positionals))
  with
  | Some message -> raise (Cli_exit (error_exit help message))
  | None -> ()

let positional_error ~max parsed =
  let count = List.length parsed.positionals in
  if count <= max then None
  else
    Some
      (unexpected_positionals
         (List.filteri (fun i _ -> i >= max) parsed.positionals))

(* Unknown subcommand: --help wins over the error and prints the
   parent help (verified against the original binary). *)
let parent_help_wins known = function
  | arg :: _ when List.mem arg known -> false
  | args -> has_help args

(* Parent command dispatch: global flags may precede the
   subcommand (auth --log-level info list), unknown flags before
   a known subcommand report the subcommand help with the parent
   command name, unknown subcommands get Did-you-mean
   suggestions (all verified against the original binary). *)
let is_global_flag_token arg =
  let name, _ = split_eq arg in
  List.mem name
    [ "--server"; "--log-level"; "--completions"; "--standalone";
      "--print-logs"; "--wizard"; "--no-standalone"; "--no-print-logs";
      "--no-wizard"; "--help"; "--h"; "-h"; "--version"; "--v"; "-v" ]

let scan_leading_flags ~value_flags ~bool_flags args =
  let rec scan leading unknowns = function
    | [] -> (List.rev leading, List.rev unknowns, [])
    | "--" :: rest -> (List.rev leading, List.rev unknowns, "--" :: rest)
    | arg :: rest
      when String.length arg > 1 && arg.[0] = '-' && arg <> "-"
           && not (negative_numeric arg) -> (
        let name, inline = split_eq arg in
        if List.mem name value_flags then
          match (inline, rest) with
          | None, value :: rest' when not (flag_like value) ->
              scan (value :: arg :: leading) unknowns rest'
          | _ -> scan (arg :: leading) unknowns rest
        else if
          List.mem name bool_flags || is_global_flag_token arg
          || (String.length name > 5
             && String.sub name 0 5 = "--no-"
             && List.mem
                  ("--" ^ String.sub name 5 (String.length name - 5))
                  bool_flags)
        then scan (arg :: leading) unknowns rest
        else if String.length name >= 2 && name.[1] = '-' then
          scan leading (name :: unknowns) rest
        else
          (* Short cluster: known bool chars stay, unknown chars
             each report; h/v are help/version. *)
          let chars =
            List.init (String.length name - 1) (fun i -> name.[i + 1])
          in
          let unknown_chars =
            List.filter
              (fun c ->
                c <> 'h' && c <> 'v'
                && not (List.mem ("-" ^ String.make 1 c) bool_flags)
                && not (List.mem ("-" ^ String.make 1 c) value_flags))
              chars
          in
          if unknown_chars = [] then scan (arg :: leading) unknowns rest
          else
            scan leading
              (List.rev_map (fun c -> "-" ^ String.make 1 c) unknown_chars
              @ unknowns)
              rest)
    | rest -> (List.rev leading, List.rev unknowns, rest)
  in
  scan [] [] args

let parent_dispatch ~help ~command ~subs args =
  let known = List.map (fun (name, _, _) -> name) subs in
  let leading, unknowns, rest =
    scan_leading_flags
      ~value_flags:[ "--server"; "--log-level"; "--completions" ]
      ~bool_flags:[] args
  in
  let unknown_errors () =
    format_errors
      (List.map (unrecognized_flag ~command ~candidates:[]) unknowns)
  in
  match rest with
  | sub :: sub_rest when List.mem sub known ->
      let _, sub_help, handler =
        List.find (fun (name, _, _) -> name = sub) subs
      in
      if unknowns <> [] && not (has_help args) then
        error_exit sub_help (unknown_errors ())
      else handler (leading @ sub_rest)
  | [] ->
      if has_help args then begin
        print_string help;
        0
      end
      else if has_version args then print_version ()
      else if unknowns <> [] then error_exit help (unknown_errors ())
      else
        (* Validate bare global flags (missing/duplicate/invalid)
           through the generic parser. *)
        let check =
          List.filter
            (fun arg ->
              help_version_token `Help arg = `No
              && help_version_token `Version arg = `No)
            leading
        in
        (match
           parse_spec ~command ~value_flags:[] ~bool_flags:[] check
         with
        | Error message -> error_exit help message
        | Ok _ ->
            print_string help;
            0)
  | "--" :: extras ->
      (* After [--] every token is a positional, never a
         subcommand: auth -- list / auth -- --help are unexpected
         positionals, bare auth -- prints the parent help. *)
      if unknowns <> [] then error_exit help (unknown_errors ())
      else if extras = [] then begin
        print_string help;
        0
      end
      else error_exit help (unexpected_positionals extras)
  | arg :: _ ->
      if has_help args then begin
        print_string help;
        0
      end
      else if unknowns <> [] then error_exit help (unknown_errors ())
      else
        error_exit help (unknown_subcommand ~command ~candidates:known arg)

(* --- runtime context: config + sqlite-backed stores --- *)

type context = {
  mutable config : Config.t;
  mutable config_entries : Config_load.entry list;
  wired : Store_wiring.t option;
  store : Session_store.t;
  mutable credentials : Credential.store;
  mutable catalog : Models_catalog.catalog;
  mutable connected : bool;
  mutable connected_ids : string list;
  (* Recompute connection state from the credential store and
     re-finalize the catalog when it changed (a /connect sign-in
     during the session must surface the paid models, like the
     original's reactive integration/model stores). *)
  refresh_connected : unit -> unit;
  mutable agents : Agent.registry;
  (* Wired subsystems (Cli_wire): formatter service for this
     location, identity token service and goal plugin (built
     lazily through hooks below, their env/generate live further
     down this file), plugin transform commands/default model and
     the loaded plugin host. *)
  formatter : Formatter.t;
  identity_service : Identity.service option ref;
  goal : Goal_wire.t option ref;
  mutable plugin_commands : (string * string option) list;
  mutable plugin_default_model : Model_ref.t option;
  mutable plugin_wiring : Plugin_wiring.t option;
  (* Server plugin load deferred off the TUI first frame
     (root_tui); run once by the startup thread, merging plugin
     agents/catalog/commands into this context. *)
  deferred_plugin_load : (unit -> unit) option ref;
  (* Catalog load deferred off the TUI first frame (root_tui):
     decoding the models.dev snapshot (marshal cache hit included)
     took ~0.5s before any paint. The startup thread runs this;
     a turn submitted before it lands waits in ensure_catalog. *)
  deferred_catalog_load : (unit -> unit) option ref;
  catalog_mutex : Mutex.t;
  (* Session deep state (inbox/fork/move/revert/form), shared by
     the server handlers and the goal plugin's compact admission,
     attached to the database when wired. *)
  deep : Session_deep.state;
  (* One compaction executor per context (wake coalescing and
     precomputed summaries are per-context state; a process-wide
     single-slot cache rebuilt it whenever contexts alternated). *)
  compaction_executor : Compaction_exec.t option ref;
  (* Config observers + the domain services they feed
     (config/plugin/observers.ts): shell, websearch, tool-output,
     snapshot, image/compaction settings, watcher, worktree. *)
  config_wire : Config_wire.t;
}

let shell_notice_ctx : context option ref = ref None

(* Package plugin installer (plugin/module.ts Npm.add branch),
   filled after plugin_install below; load_context passes it to
   Cli_wire.load_plugins so configured package specifiers install
   and load as installed {directory, name}. *)
let plugin_install_hook :
    (string -> (string * string option, string) result) option ref =
  ref None

(* Flag.enabled over the resolved experimental flags
   (core/flag.ts), as the media_blob wiring resolves it. *)
let flag_enabled ctx name =
  Server_seed.resolve_flags ~channel:app_channel ctx.config_entries
  |> List.assoc_opt name
  |> Option.map (fun (state : Server_seed.flag_state) -> state.enabled)
  |> Option.value ~default:false

(* App identity for the companion request headers the gateway
   requires (User-Agent opencode/<channel>/<version>/<client> and
   x-opencode-client): channel is the release channel of this
   build, client follows OPENCODE_CLIENT as in server-process.ts. *)
(* Build-time identity (cli/script/build.ts, script/src/index.ts):
   a release build embeds channel "latest" and artifact "cli", so
   the User-Agent is opencode/latest/<version>/cli and
   x-opencode-client is "cli" unless OPENCODE_CLIENT overrides it
   (server-process.ts: process.env.OPENCODE_CLIENT ?? artifact). *)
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

(* server-process.ts: `truthy(A ?? B)` — when A is set at all
   (even to a non-truthy value) B is ignored. *)
let truthy_env_fallback first second =
  match Sys.getenv_opt first with
  | Some _ -> truthy_env first
  | None -> truthy_env second

(* server-process.ts config/instructions env gates. *)
let project_config_enabled () =
  not
    (truthy_env_fallback "OPENCODE_CONFIG_PROJECT_DISABLE"
       "OPENCODE_DISABLE_PROJECT_CONFIG")

(* fs.filewatcher gate: OPENCODE_FILEWATCHER_DISABLE ??
   OPENCODE_DISABLE_FILEWATCHER (server-process.ts, tui watch.ts). *)
let filewatcher_enabled () =
  not
    (truthy_env_fallback "OPENCODE_FILEWATCHER_DISABLE"
       "OPENCODE_DISABLE_FILEWATCHER")

(* server-process.ts fs.fff: unset -> on except win32; set ->
   !truthy. The replica search path is ripgrep (the original's
   fff-off layer), so the gate is recorded for parity. *)
let fff_enabled () =
  match Sys.getenv_opt "OPENCODE_DISABLE_FFF" with
  | None -> Sys.os_type <> "Win32"
  | Some _ -> not (truthy_env "OPENCODE_DISABLE_FFF")

(* server-process.ts simulation: truthy(OPENCODE_SIMULATE) swaps
   the service graph for the simulation backend. *)
let simulation_enabled () = truthy_env "OPENCODE_SIMULATE"

let integrations_activated = ref false

(* mini-host.ts startup.showTiming: OPENCODE_SHOW_TTFD 1/true. *)
let show_ttfd () = truthy_env "OPENCODE_SHOW_TTFD"

let claude_skills_enabled () =
  not
    (truthy_env "OPENCODE_DISABLE_CLAUDE_CODE"
    || truthy_env "OPENCODE_DISABLE_CLAUDE_CODE_SKILLS")

let claude_prompt_enabled () =
  not
    (truthy_env "OPENCODE_DISABLE_CLAUDE_CODE"
    || truthy_env "OPENCODE_DISABLE_CLAUDE_CODE_PROMPT")

let env_nonempty name =
  match Sys.getenv_opt name with
  | Some value when value <> "" -> Some value
  | _ -> None

let discover_sources paths start =
  Config_discovery.discover ~paths ~start
    ~project_enabled:(project_config_enabled ())
    ~claude_enabled:(claude_skills_enabled ())
    (* server-process.ts config.file: OPENCODE_CONFIG explicit file *)
    ?explicit:(env_nonempty "OPENCODE_CONFIG") ()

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

(* Simulated tool registry (simulation/backend simulated-provider.ts
   plugin opencode.simulation.tools): tool.attach registrations
   become model tools for the step; calls invoke over the Drive
   socket with the registration generation captured here, so a
   replaced registration fails the call instead of running stale. *)
let simulated_tools_snapshot () =
  if not (simulation_enabled ()) then (None, [])
  else
    match Simulated_provider.current_opt () with
    | None -> (None, [])
    | Some provider ->
        let generation, registrations =
          Simulated_provider.registrations_snapshot provider
        in
        let tools =
          List.map
            (fun registration ->
              let name = Simulated_provider.exposed_tool_name registration in
              let description =
                Option.value
                  (Option.bind (Json.find "description" registration)
                     Json.as_string)
                  ~default:""
              in
              let input_schema =
                Tool_loop.message_json_of_json
                  (Option.value (Json.find "inputSchema" registration)
                     ~default:(Json.Object []))
              in
              let output_schema =
                Option.map Tool_loop.message_json_of_json
                  (Json.find "outputSchema" registration)
              in
              let permission =
                Option.value
                  (Option.bind (Json.find "permission" registration)
                     Json.as_string)
                  ~default:name
              in
              let codemode =
                match Json.find "options" registration with
                | Some options ->
                    Json.find "codemode" options <> Some (Json.Bool false)
                | None -> true
              in
              (* Registry catalog path (simulated-provider.ts
                 draft.add keeps name + options.namespace): the
                 Code Mode catalog lists ns.leaf, while the
                 provider-facing direct name is the exposed
                 ns_leaf. *)
              let catalog_path =
                match Json.find "options" registration with
                | Some options -> (
                    match
                      ( Option.bind (Json.find "namespace" options)
                          Json.as_string,
                        Option.bind (Json.find "name" registration)
                          Json.as_string )
                    with
                    | Some namespace, Some leaf -> namespace ^ "." ^ leaf
                    | _ -> name)
                | None -> name
              in
              ( name,
                description,
                input_schema,
                output_schema,
                permission,
                codemode,
                catalog_path ))
            registrations
        in
        (Some (provider, generation), tools)

let simulated_handler_of snapshot ~session_id ~agent_id ~message_id
    ~progress =
  match snapshot with
  | None -> None
  | Some (provider, generation) ->
      Some
        (fun name input ->
          try
            match
              Simulated_provider.invoke_tool provider ~name
                ~input:(Tool_loop.json_of_message_json input) ~session_id
                ~agent:agent_id ~message_id ~call_id:name
                ~progress:(fun update ->
                  match update with
                  | Json.Object fields ->
                      progress
                        (List.map
                           (fun (key, value) ->
                             (key, Tool_loop.message_json_of_json value))
                           fields)
                  | _ -> ())
                ~generation:(Some generation) ()
            with
            | Error message -> Error message
            | Ok (structured, content) ->
                let content =
                  List.filter_map
                    (fun part ->
                      match
                        Option.bind (Json.find "type" part) Json.as_string
                      with
                      | Some "text" ->
                          Some
                            (Message.ToolText
                               {
                                 text =
                                   Option.value
                                     (Option.bind (Json.find "text" part)
                                        Json.as_string)
                                     ~default:"";
                               })
                      | Some "file" ->
                          Some
                            (Message.ToolFile
                               {
                                 uri =
                                   Option.value
                                     (Option.bind (Json.find "uri" part)
                                        Json.as_string)
                                     ~default:"";
                                 mime =
                                   Option.value
                                     (Option.bind (Json.find "mime" part)
                                        Json.as_string)
                                     ~default:"";
                                 name =
                                   Option.bind (Json.find "name" part)
                                     Json.as_string;
                               })
                      | _ -> None)
                    content
                in
                let content =
                  if content = [] then
                    [
                      Message.ToolText
                        { text = Json.to_string structured };
                    ]
                  else content
                in
                Ok
                  ( content,
                    Some (Tool_loop.message_json_of_json structured),
                    None )
          with Failure message -> Error message)


(* Code Mode inner calls resolve registrations at call time: the
   cached host context outlives a single step's snapshot. *)
let simulated_dynamic_handler ~session_id ~agent_id ~message_id ~progress =
  if not (simulation_enabled ()) then None
  else
    Some
      (fun name input ->
        let snapshot, tools = simulated_tools_snapshot () in
        let exposed =
          List.find_map
            (fun (tool_name, _, _, _, _, _, catalog_path) ->
              if tool_name = name || catalog_path = name then Some tool_name
              else None)
            tools
        in
        match exposed with
        | None ->
          Error
            (Printf.sprintf
               "No tool named \"%s\" is currently available. Please use a \
                tool from the available tool list."
               name)
        | Some exposed -> (
            match
              simulated_handler_of snapshot ~session_id ~agent_id ~message_id
                ~progress
            with
            | Some handler -> handler exposed input
            | None -> Error "Drive tool controller is not attached"))

let simulated_permission_list tools =
  List.concat_map
    (fun (name, _, _, _, permission, _, catalog_path) ->
      if catalog_path = name then [ (name, permission) ]
      else [ (name, permission); (catalog_path, permission) ])
    tools

(* Process-wide catalog fetch singleton (memory red line): every
   load_context / config reload used to build a fresh
   Catalog_fetch.t, re-decode the whole catalog into a new copy,
   and spawn another immortal refresh thread whose closure kept
   that copy resident forever. Fresh-dir first run (config watcher
   reloads while cache files appear) stacked copies toward GBs.
   One fetch object + one refresh thread per (cache, source, file)
   key; refresh callbacks accumulate so every live context still
   re-finalizes on a refreshed catalog. *)
type catalog_singleton = {
  fetch : Catalog_fetch.t;
  options : Catalog_fetch.options;
  callbacks : (Models_catalog.catalog -> unit) list ref;
  mutable thread_started : bool;
}

let catalog_singletons : (string, catalog_singleton) Hashtbl.t =
  Hashtbl.create 4

let catalog_singleton_mutex = Mutex.create ()

let catalog_fetch_of (paths : Global_paths.t) =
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
  let key =
    String.concat "\n"
      [
        options.cache_dir;
        options.source;
        Option.value options.file ~default:"";
        string_of_bool options.fetch_enabled;
      ]
  in
  Mutex.lock catalog_singleton_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock catalog_singleton_mutex)
    (fun () ->
      match Hashtbl.find_opt catalog_singletons key with
      | Some singleton -> singleton
      | None ->
          let singleton =
            {
              fetch = Catalog_fetch.create options;
              options;
              callbacks = ref [];
              thread_started = false;
            }
          in
          Hashtbl.replace catalog_singletons key singleton;
          singleton)

let load_catalog ?on_refresh (paths : Global_paths.t) =
  (* Simulation backend (simulation/src/backend): the models route
     answers an empty catalog; providers come from seeded config. *)
  if simulation_enabled () then begin
    (* OPENCODE_DRIVE set: DriveManifest.resolve runs at backend
       startup; an invalid manifest aborts with its message. *)
    (match Sys.getenv_opt "OPENCODE_DRIVE" with
    | Some _ ->
        (* layerDrive: start the backend control websocket; a
           failed driver installation aborts startup (orDie). *)
        ignore (Simulated_provider.ensure_started ~version ())
    | None -> ());
    []
  end
  else
  let singleton = catalog_fetch_of paths in
  let options = singleton.options and fetch = singleton.fetch in
  (match on_refresh with
   | Some apply -> singleton.callbacks := apply :: !(singleton.callbacks)
   | None -> ());
  match Catalog_fetch.get fetch with
  | Error _ -> []
  | Ok base ->
      if
        options.file = None && options.fetch_enabled && base <> []
        && not singleton.thread_started
      then begin
        singleton.thread_started <- true;
        (* Original refreshes in the background (TTL); doing it
           inline blocked TUI startup for the full curl timeout on
           a fresh machine. The refreshed catalog lands in the
           cache for the next start. *)
        ignore
          (Thread.create
             (fun () ->
               (* models-dev.ts: background refresh repeats on the
                  TTL and publishes Refreshed; the plugin reloads
                  providers from the new catalog in-process, so a
                  model added upstream appears without a restart
                  (previously the refreshed catalog only landed in
                  the cache for the next start). *)
               let rec loop () =
                 (match Catalog_fetch.refresh fetch with
                  | Catalog_fetch.Refreshed_catalog raw ->
                      List.iter
                        (fun apply -> try apply raw with _ -> ())
                        !(singleton.callbacks);
                      (* Raw pending/bundled copies are duplicates
                         once applied; do not keep them resident. *)
                      Catalog_fetch.release_transient fetch
                  | _ -> ());
                 (* catalog JSON parse churn leaves the major heap
                    mostly empty; compact so idle RSS returns the
                    pages instead of holding ~70MB. Only when the
                    heap is actually bloated: compacting with two
                    catalogs live transiently doubles the copy. *)
                 let stat = Gc.quick_stat () in
                 if stat.Gc.heap_words > 2 * stat.Gc.live_words then
                   Gc.compact ();
                 Thread.delay
                   (float_of_int Models_catalog.cache_ttl_ms /. 1000.);
                 loop ()
               in
               loop ())
             ());
        base
      end
      else base

(* Populate only (file/cache/bundled), never the network refresh:
   for commands the original answers from the already-running
   service without waiting on a catalog fetch (auth export). *)
let load_catalog_cached (paths : Global_paths.t) =
  if simulation_enabled () then []
  else
    let singleton = catalog_fetch_of paths in
    match Catalog_fetch.get singleton.fetch with
    | Error _ -> []
    | Ok base -> base

(* Config discovery/load only, without store/catalog/plugins:
   for flag checks the original resolves before starting or
   contacting a server (machine commands). *)
let load_config_only () =
  let paths = Global_paths.current () in
  let start = Sys.getcwd () in
  try
    let sources = discover_sources paths start in
    let loaded = Config_load.load ?content:(Sys.getenv_opt "OPENCODE_CONFIG_CONTENT") ~paths ~sources ~start () in
    (paths, loaded.Config_load.config, loaded.Config_load.entries)
  with Sys_error _ as exn -> raise exn | _ -> (paths, Config.empty, [])

(* Serve only: a config load defect (OPENCODE_CONFIG at a
   directory) does not stop the server; requests answer the
   defect 500 shape. CLI commands keep raising. *)
let serve_config_defect : string option ref = ref None

(* Console integration document (plugin/provider/opencode.ts) and
   well-known documents (config.ts loadWellknown): both load right
   after managed policies, so user/project config overrides their
   settings while their policies outrank user/project policies. *)
let console_entry : Config_load.entry option ref = ref None
let console_connection : string option ref = ref None
let wellknown_entries : Config_load.entry list ref = ref []

let insert_remote_entries entries =
  let remote = Option.to_list !console_entry @ !wellknown_entries in
  let entries =
    List.filter
      (function
        | Config_load.Integration _ -> false
        | Config_load.Wellknown _ -> false
        | _ -> true)
      entries
  in
  if remote = [] then entries
  else
    let rec go acc = function
      | [] -> List.rev acc @ remote
      | (Config_load.Document { info; _ } as head) :: rest
        when info.Config.policies <> None
             && info = { Config.empty with Config.policies = info.policies } ->
          go (head :: acc) rest
      | rest -> List.rev acc @ remote @ rest
    in
    go [] entries

let insert_console_entry = insert_remote_entries

(* Managed-policy lockdown statements (config.ts supplies): only
   managed policies can withhold an integration document. *)
let lockdown_statements entries =
  let rec take acc = function
    | (Config_load.Document { info; _ } as head) :: rest
      when info.Config.policies <> None
           && info = { Config.empty with Config.policies = info.policies } ->
        take (head :: acc) rest
    | _ -> List.rev acc
  in
  Managed_policy.statements_of_entries (take [] entries)

(* --- WellKnown service wiring (wellknown.ts + wellknown/plugin.ts) --- *)

(* Set by load_context: reload well-known (and Console) documents
   into the live context. WellKnown.Event.Updated and credential
   switches for a well-known origin both land here. *)
let wellknown_reload_hook : (unit -> unit) option ref = ref None
let wellknown_polling = ref false

let wellknown_http : Wellknown.http =
  {
    Wellknown.get =
      (fun ~url ~headers ->
        let curl_argv _config =
          [ "curl"; "-sSL"; "-i"; "--max-time"; "15" ]
          @ List.concat_map
              (fun (name, value) -> [ "-H"; name ^ ": " ^ value ])
              headers
          @ [ url ]
        in
        match
          Http_engine.request ~method_:"GET" ~url ~headers ~body:None
            ~redirects:5 ~curl_argv
            ~deadline:(Unix.gettimeofday () +. 15.0)
            ()
        with
        | Error message -> Error message
        | Ok collected -> (
            (* curl -L -i stacks one head per redirect hop. *)
            let rec final raw =
              match Http_engine.split_head raw with
              | Some (status, _headers, body)
                when status >= 300 && status < 400
                     && String.length body >= 5
                     && String.sub body 0 5 = "HTTP/" ->
                  final body
              | other -> other
            in
            match final collected.raw with
            | Some (status, _headers, body) -> Ok (status, body)
            | None -> (
                match collected.status with
                | Unix.WEXITED 0 -> Ok (200, collected.raw)
                | _ ->
                    Error
                      (let message = Http_server.trim collected.stderr in
                       if message = "" then "request failed" else message))));
  }

let wellknown_memory : (string, Json.t) Hashtbl.t = Hashtbl.create 8

let wellknown_service_cache : (string * Wellknown.service) option ref =
  ref None

let wellknown_service_of_db (db : Sqlite_store.t option) =
  let key =
    match db with
    | Some db -> db.Sqlite_store.path
    | None -> ":memory:"
  in
  match !wellknown_service_cache with
  | Some (cached, service) when cached = key -> service
  | _ ->
      let kv : Wellknown.kv =
        match db with
        | Some db ->
            {
              Wellknown.get = (fun key -> Kv.get db key);
              set = (fun key value -> Kv.set db key value);
              remove = (fun key -> Kv.remove db key);
            }
        | None ->
            {
              Wellknown.get = (fun key -> Hashtbl.find_opt wellknown_memory key);
              set =
                (fun key value -> Hashtbl.replace wellknown_memory key value);
              remove = (fun key -> Hashtbl.remove wellknown_memory key);
            }
      in
      let service =
        Wellknown.make_service ~http:wellknown_http ~kv
          ~publish:(fun () ->
            match !wellknown_reload_hook with
            | Some reload -> (try reload () with _ -> ())
            | None -> ())
      in
      wellknown_service_cache := Some (key, service);
      service

let wellknown_service ctx =
  wellknown_service_of_db (Option.map Store_wiring.db ctx.wired)

(* wellknown/plugin.ts integration rows: hostname name, one command
   method "login" / "Log in". Snapshot only; discovery (entries)
   runs in load_context / add, not on every list. *)
let wellknown_integration_rows ctx =
  let service = wellknown_service ctx in
  (* A source added through the server API lands in KV first; pick
     it up when the registered origins moved. *)
  let snapshot = Wellknown.snapshot service in
  let entries =
    if
      List.sort String.compare (Wellknown.origins service)
      = List.sort String.compare
          (List.map (fun (e : Wellknown.entry) -> e.origin) snapshot)
    then snapshot
    else try Wellknown.entries service with _ -> snapshot
  in
  List.filter_map
    (fun (entry : Wellknown.entry) ->
      Option.map
        (fun (auth : Wellknown.auth) ->
          {
            Auth_login.id = entry.integration_id;
            name = Wellknown.hostname_of_origin entry.origin;
            metadata_source = None;
            experimental_status = None;
            methods =
              [
                Auth_login.Command_method
                  { id = "login"; label = "Log in"; command = auth.command };
              ];
            connections =
              Auth_models.connections ~store:ctx.credentials
                ~integration_id:entry.integration_id ~env_names:[]
                ~getenv:Sys.getenv_opt ();
          })
        entry.manifest.auth)
    entries

(* Agent documents in config entry order: JSON documents plus
   agent/mode markdown files from each Directory entry. *)
let agent_documents entries =
  List.concat_map
    (function
      | Config_load.Document { info; _ } -> [ info ]
      | Config_load.Integration { info; _ } -> [ info ]
      | Config_load.Wellknown { info; _ } -> [ info ]
      | Config_load.Directory path -> Agent.documents_of_directory path)
    entries

let load_context ?(defer_plugins = false) ?(defer_catalog = false)
    ?(tolerate_config_defect = false) () =
  let paths = Global_paths.current () in
  let start = Sys.getcwd () in
  let config, config_entries =
    try
      let sources = discover_sources paths start in
      let loaded = Config_load.load ?content:(Sys.getenv_opt "OPENCODE_CONFIG_CONTENT") ~paths ~sources ~start () in
      (loaded.Config_load.config, loaded.Config_load.entries)
    with
    | Sys_error message when tolerate_config_defect ->
        serve_config_defect := Some message;
        (Config.empty, [])
    | Sys_error _ as exn -> raise exn
    | _ -> (Config.empty, [])
  in
  (* Store_wiring owns the sqlite load/persist path (migration
     checks, session/credential caches). A database that cannot be
     opened (sqlite3 child failed, migrations pending, corrupt
     file) is a hard error: silently falling back to empty
     in-memory stores would lose every session/credential write
     while reporting success. *)
  let wired =
    match
      Store_wiring.open_default
        ~location:(Store_wiring.default_location ~version start)
        ()
    with
    | Ok wired -> Some wired
    | Error error ->
        raise
          (handler_die
             (Printf.sprintf "cannot open database %s: %s" paths.db
                (Store_wiring.error_to_string error))
             [])
  in
  let store, credentials =
    match wired with
    | Some wired -> (Store_wiring.sessions wired, Store_wiring.credentials wired)
    | None -> (Session_store.create_store (), Credential.create_store ())
  in
  (* experimental.media_blob: session writes externalize inline
     media to <data>/blobs (session/blob.ts). *)
  (match wired with
   | Some wired ->
       let enabled =
         Server_seed.resolve_flags ~channel:app_channel config_entries
         |> List.assoc_opt "media_blob"
         |> Option.map (fun (state : Server_seed.flag_state) -> state.enabled)
         |> Option.value ~default:false
       in
       Store_wiring.set_media_blob wired ~enabled
         ~blob_dir:(Some (Filename.concat paths.data "blobs"))
   | None -> ());
  let deep = Session_deep.make_state () in
  (match wired with
   | Some wired -> Session_deep.attach_db deep (Store_wiring.db wired)
   | None -> ());
  (* Built-in config observers registered over the loaded entries
     (config/plugin/observers.ts); the snapshot service joins
     revert stage/clear. *)
  let config_wire =
    Config_wire.create ~paths ~directory:start
      ~project_id:(Project_id.resolve start) ~entries:config_entries
  in
  Session_deep.attach_snapshot deep config_wire.Config_wire.snapshot;
  let connected_ids_of () =
    (* Integration connections (core/integration.ts resolveConnections):
       stored credentials plus env connections from provider plugin
       descriptors (e.g. COPILOT_GITHUB_TOKEN, GITLAB_TOKEN), which
       catalog environment lists do not always carry. Without the env
       half, /model stayed free-only for env-connected providers. *)
    let stored =
      List.map
        (fun (entry : Credential.entry) -> entry.integration_id)
        (Credential.all credentials)
    in
    let from_env =
      Provider_plugins.all
      |> List.filter (fun (plugin : Provider_plugins.plugin) ->
             plugin.methods
             |> List.exists (fun (method_ : Provider_plugins.auth_method) ->
                    method_.kind = Provider_plugins.Env
                    && Provider_env.lookup ~getenv:Sys.getenv_opt
                         method_.env_names
                       <> None))
      |> List.map (fun (plugin : Provider_plugins.plugin) ->
             plugin.integration_id)
    in
    List.sort_uniq String.compare (stored @ from_env)
  in
  (* Model discovery wiring (plugin/provider/local.ts +
     discovery.ts): the pure decoders in Provider_plugins were never
     called, so ollama/lmstudio/vllm and gateway-discovery providers
     never contributed models to /model. Runs inside compute_catalog
     (deferred off the first frame in the TUI); localhost refusals
     fail fast, each request is deadline-bounded. *)
  let discovery_http ~method_ ~url ~headers ~body =
    let curl_argv _config =
      [ "curl"; "-fsSL"; "--max-time"; "15"; "-X"; method_ ]
      @ List.concat_map
          (fun (name, value) -> [ "-H"; name ^ ": " ^ value ])
          headers
      @ (match body with
         | Some text -> [ "--data-binary"; text ]
         | None -> [])
      @ [ url ]
    in
    match
      Http_engine.request ~method_ ~url ~headers ~body ~redirects:5
        ~curl_argv
        ~deadline:(Unix.gettimeofday () +. 15.0)
        ()
    with
    | Error _ -> None
    | Ok collected -> (
        let text =
          match collected.engine with
          | Sqrequest.Curl -> collected.raw
          | Sqrequest.Sqrequest _ -> (
              match Http_engine.split_head collected.raw with
              | Some (code, _headers, body) when code >= 200 && code < 300 ->
                  body
              | _ -> "")
        in
        match collected.status with
        | Unix.WEXITED 0 -> (
            match Json.parse text with Ok json -> Some json | Error _ -> None)
        | _ -> None)
  in
  let discovery_api_key provider_id snapshot =
    let stored =
      Credential.all credentials
      |> List.find_map (fun (entry : Credential.entry) ->
             if entry.integration_id = provider_id then
               match entry.value with
               | Credential.Key { key; _ } when key <> "" -> Some key
               | Credential.OAuth { access; _ } when access <> "" ->
                   Some access
               | _ -> None
             else None)
    in
    match stored with
    | Some _ as found -> found
    | None -> (
        match Models_catalog.configured_api_key snapshot.Models_catalog.provider with
        | Some _ as found -> found
        | None ->
            Option.map snd
              (Provider_env.lookup ~getenv:Sys.getenv_opt
                 (Provider_env.credential_env_names provider_id
                    snapshot.environment)))
  in
  let discovery_model provider_id (item : Provider_plugins.local_model) =
    let base = Models_catalog.empty_model provider_id item.id in
    {
      base with
      Models_catalog.name = item.name;
      family = item.family;
      type_ = (if item.decision then "decision" else "chat");
      package =
        Some
          (if item.decision then Provider_plugins.Local.decision_package
           else Provider_plugins.Local.package);
      capabilities =
        {
          base.capabilities with
          tools = item.tools;
          input = "text" :: (if item.vision then [ "image" ] else []);
          output = (if item.decision then [ "decision" ] else [ "text" ]);
        };
      limit_context =
        (match item.context with
         | Some context when context > 0 -> context
         | _ -> base.limit_context);
    }
  in
  let discover_local catalog =
    let locals =
      [
        ("ollama", "Ollama", Provider_plugins.Ollama.origin,
         Provider_plugins.Ollama.strip_suffixes);
        ("lmstudio", "LM Studio", Provider_plugins.Lmstudio.origin,
         Provider_plugins.Lmstudio.strip_suffixes);
        ("vllm", "vLLM", Provider_plugins.Vllm.origin, [ "/v1" ]);
      ]
    in
    List.fold_left
      (fun catalog (provider_id, name, origin, suffixes) ->
        (* Local plugins register their provider even when the
           catalog has no entry for it (ollama/lmstudio/vllm are
           absent from the models.dev chat catalog). *)
        let snapshot =
          match
            List.find_opt
              (fun (snap : Models_catalog.snapshot) ->
                snap.provider.id = provider_id)
              catalog
          with
          | Some snapshot -> snapshot
          | None ->
              {
                Models_catalog.provider =
                  { (Models_catalog.empty_provider provider_id) with name };
                models = [];
                environment = [];
              }
        in
            if snapshot.provider.activation = Models_catalog.Disabled then
              catalog
            else
              let configured_base =
                Option.bind snapshot.provider.settings
                  (Models_catalog.field_string "baseURL")
              in
              let base_url =
                Provider_plugins.strip_trailing_slashes
                  (Option.value configured_base ~default:(origin ^ "/v1"))
              in
              let root =
                Provider_plugins.Local.root_of ~suffixes base_url
              in
              let api_key = discovery_api_key provider_id snapshot in
              let headers =
                ("accept", "application/json")
                :: (match api_key with
                    | Some key -> [ ("authorization", "Bearer " ^ key) ]
                    | None -> [])
              in
              let get path =
                discovery_http ~method_:"GET" ~url:(root ^ path) ~headers
                  ~body:None
              in
              let models =
                match provider_id with
                | "ollama" -> (
                    match get "/api/tags" with
                    | None -> []
                    | Some tags ->
                        Provider_plugins.Ollama.decode ~tags
                          ~show:(fun model ->
                            discovery_http ~method_:"POST"
                              ~url:(root ^ "/api/show")
                              ~headers:
                                (("content-type", "application/json")
                                :: headers)
                              ~body:
                                (Some
                                   (Json.to_string
                                      (Json.Object
                                         [ ("model", Json.String model) ])))))
                | "lmstudio" -> (
                    match get "/api/v1/models" with
                    | None -> []
                    | Some json -> Provider_plugins.Lmstudio.decode json)
                | _ -> (
                    match get "/v1/models" with
                    | None -> []
                    | Some json -> Provider_plugins.Vllm.decode json)
              in
              if models = [] then catalog
              else
                let settings =
                  Json.Object
                    ([ ("baseURL", Json.String base_url);
                       ("provider", Json.String provider_id) ]
                    @ (match api_key with
                       | Some key -> [ ("apiKey", Json.String key) ]
                       | None -> []))
                in
                let updated =
                  {
                    snapshot with
                    Models_catalog.provider =
                      {
                        snapshot.provider with
                        name;
                        activation = Models_catalog.Enabled;
                        package = Provider_plugins.Local.package;
                        settings = Some settings;
                      };
                    models = List.map (discovery_model provider_id) models;
                  }
                in
                if
                  List.exists
                    (fun (snap : Models_catalog.snapshot) ->
                      snap.provider.id = provider_id)
                    catalog
                then
                  List.map
                    (fun (snap : Models_catalog.snapshot) ->
                      if snap.provider.id = provider_id then updated else snap)
                    catalog
                else catalog @ [ updated ])
      catalog locals
  in
  let discover_gateway catalog =
    let enabled =
      Server_seed.resolve_flags ~channel:app_channel config_entries
      |> List.assoc_opt "gateway_discovery"
      |> Option.map (fun (state : Server_seed.flag_state) -> state.enabled)
      |> Option.value ~default:false
    in
    if not enabled then catalog
    else
      let configured = Option.value config.providers ~default:[] in
      List.fold_left
        (fun catalog (provider_id, (item : Config.provider)) ->
          match item.discovery with
          | None -> catalog
          | Some discovery -> (
              let format =
                Option.bind (Json.find "format" discovery) Json.as_string
              in
              let path =
                Option.bind (Json.find "path" discovery) Json.as_string
              in
              match
                ( format,
                  List.find_opt
                    (fun (snap : Models_catalog.snapshot) ->
                      snap.provider.id = provider_id)
                    catalog )
              with
              | Some format, Some snapshot
                when List.mem format [ "openai"; "openrouter"; "litellm" ] -> (
                  let base_url =
                    Option.bind snapshot.provider.settings
                      (Models_catalog.field_string "baseURL")
                  in
                  match base_url with
                  | None -> catalog
                  | Some base_url ->
                      let base_url =
                        Provider_plugins.strip_trailing_slashes
                          (String.trim base_url)
                      in
                      (* listURL: path on the base host, else base
                         path + /models (litellm: /v1/model/info). *)
                      let origin, base_path =
                        let scheme_end =
                          match String.index_opt base_url ':' with
                          | Some i -> i + 3
                          | None -> 0
                        in
                        match
                          String.index_from_opt base_url scheme_end '/'
                        with
                        | Some i ->
                            ( String.sub base_url 0 i,
                              String.sub base_url i
                                (String.length base_url - i) )
                        | None -> (base_url, "")
                      in
                      let list_path =
                        match path with
                        | Some path -> path
                        | None ->
                            if format = "litellm" then
                              let stripped =
                                if
                                  Provider_plugins.ends_with ~suffix:"/v1"
                                    base_path
                                then
                                  String.sub base_path 0
                                    (String.length base_path - 3)
                                else base_path
                              in
                              stripped ^ "/v1/model/info"
                            else base_path ^ "/models"
                      in
                      let api_key = discovery_api_key provider_id snapshot in
                      let headers =
                        ("accept", "application/json")
                        :: ("user-agent", user_agent ())
                        :: (match api_key with
                            | Some key ->
                                [ ("authorization", "Bearer " ^ key) ]
                            | None -> [])
                        @ Option.value snapshot.provider.headers ~default:[]
                      in
                      let rec pages url cursor acc count =
                        if count >= 50 then acc
                        else
                          let url =
                            match cursor with
                            | None -> url
                            | Some cursor ->
                                url
                                ^ (if String.contains url '?' then "&"
                                   else "?")
                                ^ (if format = "openrouter" then
                                     "page_token="
                                   else "after=")
                                ^ cursor
                          in
                          match
                            discovery_http ~method_:"GET" ~url ~headers
                              ~body:None
                          with
                          | None -> acc
                          | Some json ->
                              let items =
                                match Json.find "data" json with
                                | Some (Json.Array items) -> items
                                | _ -> []
                              in
                              let ids =
                                items
                                |> List.filter_map (fun item ->
                                       let id =
                                         Option.bind (Json.find "id" item)
                                           Json.as_string
                                         |> Option.fold
                                              ~none:
                                                (Option.bind
                                                   (Json.find "model_name"
                                                      item)
                                                   Json.as_string)
                                              ~some:(fun id -> Some id)
                                       in
                                       match id with
                                       | Some id when id <> "" -> Some id
                                       | _ -> None)
                                |> List.filter (fun id ->
                                       not (List.mem id acc))
                              in
                              let acc = acc @ ids in
                              let next =
                                if format = "litellm" then None
                                else
                                  match
                                    Option.bind
                                      (Json.find
                                         (if format = "openrouter" then
                                            "next_page_token"
                                          else "last_id")
                                         json)
                                      Json.as_string
                                  with
                                  | Some next when next <> "" && ids <> [] ->
                                      Some next
                                  | _ -> None
                              in
                              (match next with
                               | None -> acc
                               | Some next -> pages url (Some next) acc (count + 1))
                      in
                      let ids = pages (origin ^ list_path) None [] 0 in
                      if ids = [] then catalog
                      else
                        let known id =
                          List.find_opt
                            (fun (model : Models_catalog.model_info) ->
                              model.id = id)
                            snapshot.models
                        in
                        let models =
                          List.map
                            (fun id ->
                              match known id with
                              | Some model -> model
                              | None ->
                                  discovery_model provider_id
                                    {
                                      Provider_plugins.id;
                                      name = id;
                                      family = None;
                                      tools = true;
                                      vision = false;
                                      context = None;
                                      decision = false;
                                    })
                            ids
                        in
                        let updated =
                          {
                            snapshot with
                            Models_catalog.provider =
                              {
                                snapshot.provider with
                                activation = Models_catalog.Enabled;
                              };
                            models;
                          }
                        in
                        List.map
                          (fun (snap : Models_catalog.snapshot) ->
                            if snap.provider.id = provider_id then updated
                            else snap)
                          catalog)
              | _ -> catalog))
        catalog configured
  in
  (* Subscription discovery (github-copilot/digitalocean/litellm/
     google-ai-plan/gitlab/console): live model lists replace or
     extend the static catalog for connected accounts. *)
  let credential_for integration_id =
    Credential.all credentials
    |> List.find_opt (fun (e : Credential.entry) ->
           e.integration_id = integration_id)
  in
  let metadata_string metadata name =
    Option.bind metadata (List.assoc_opt name)
    |> Option.fold ~none:None ~some:Json.as_string
  in
  let replace_snapshot catalog (updated : Models_catalog.snapshot) =
    if
      List.exists
        (fun (s : Models_catalog.snapshot) -> s.provider.id = updated.provider.id)
        catalog
    then
      List.map
        (fun (s : Models_catalog.snapshot) ->
          if s.provider.id = updated.provider.id then updated else s)
        catalog
    else catalog @ [ updated ]
  in
  let find_snapshot catalog id =
    List.find_opt
      (fun (s : Models_catalog.snapshot) -> s.provider.id = id)
      catalog
  in
  let discover_copilot catalog =
    match find_snapshot catalog "github-copilot" with
    | None -> catalog
    | Some snapshot ->
        let token, metadata =
          match credential_for "github-copilot" with
          | Some { value = Credential.OAuth { refresh; metadata; _ }; _ } ->
              (Some refresh, metadata)
          | Some { value = Credential.Key { key; metadata }; _ } ->
              (Some key, metadata)
          | _ ->
              ( Sys.getenv_opt "COPILOT_GITHUB_TOKEN",
                None )
        in
        (match token with
         | None | Some "" -> catalog
         | Some token ->
             let enterprise = metadata_string metadata "enterpriseUrl" in
             let user_url =
               (match enterprise with
                | Some domain -> "https://api." ^ domain
                | None -> "https://api.github.com")
               ^ "/copilot_internal/user"
             in
             let endpoint =
               discovery_http ~method_:"GET" ~url:user_url
                 ~headers:
                   [
                     ("accept", "application/json");
                     ("authorization", "Bearer " ^ token);
                     ("user-agent", user_agent ());
                     ( "x-github-api-version",
                       Subscription_models.Copilot.user_api_version );
                   ]
                 ~body:None
               |> (fun result ->
                    match result with
                    | Some json -> (
                        match Json.find "endpoints" json with
                        | Some e ->
                            Option.bind (Json.find "api" e) Json.as_string
                        | None -> None)
                    | None -> None)
             in
             let root =
               match endpoint with
               | Some url when url <> "" ->
                   Provider_plugins.strip_trailing_slashes url
               | _ -> (
                   match metadata_string metadata "apiEndpoint" with
                   | Some url when url <> "" -> url
                   | _ -> (
                       match enterprise with
                       | Some domain -> "https://copilot-api." ^ domain
                       | None -> "https://api.githubcopilot.com"))
             in
             let headers =
               Option.value snapshot.provider.headers ~default:[]
               @ [
                   ("authorization", "Bearer " ^ token);
                   ("user-agent", user_agent ());
                   ( "x-github-api-version",
                     Subscription_models.Copilot.api_version );
                 ]
             in
             let models_json =
               discovery_http ~method_:"GET" ~url:(root ^ "/models")
                 ~headers ~body:None
             in
             let tiers =
               match
                 discovery_http ~method_:"GET" ~url:(root ^ "/meta")
                   ~headers ~body:None
               with
               | Some json -> Subscription_models.Copilot.decode_tiers json
               | None -> Subscription_models.Copilot.standard_tiers
             in
             let models =
               match models_json with
               | Some json ->
                   let remotes =
                     Subscription_models.Copilot.decode_models json
                   in
                   if remotes = [] then
                     List.map
                       (Subscription_models.Copilot.route_catalog ~root)
                       snapshot.models
                   else
                     Subscription_models.Copilot.derive ~root remotes
                       snapshot.models tiers
               | None ->
                   List.map
                     (Subscription_models.Copilot.route_catalog ~root)
                     snapshot.models
             in
             replace_snapshot catalog { snapshot with models })
  in
  let discover_digitalocean catalog =
    match (find_snapshot catalog "digitalocean", credential_for "digitalocean") with
    | Some snapshot, Some { value = Credential.OAuth { access; expires; method_id = "browser"; _ }; _ }
      when expires = 0 || float_of_int expires > Unix.gettimeofday () *. 1000. ->
        (match
           discovery_http ~method_:"GET"
             ~url:"https://api.digitalocean.com/v2/gen-ai/models/routers"
             ~headers:
               [
                 ("accept", "application/json");
                 ("authorization", "Bearer " ^ access);
                 ("user-agent", user_agent ());
               ]
             ~body:None
         with
         | None -> catalog
         | Some json ->
             let routers = Subscription_models.digitalocean_models json in
             let existing =
               List.filter
                 (fun (m : Models_catalog.model_info) ->
                   not
                     (List.exists
                        (fun (r : Models_catalog.model_info) -> r.id = m.id)
                        routers))
                 snapshot.models
             in
             replace_snapshot catalog
               { snapshot with models = existing @ routers })
    | _ -> catalog
  in
  let discover_litellm catalog =
    match find_snapshot catalog "litellm" with
    | None -> catalog
    | Some snapshot ->
        let credential = credential_for "litellm" in
        let metadata =
          match credential with
          | Some { value = Credential.OAuth { metadata; _ }; _ } -> metadata
          | Some { value = Credential.Key { metadata; _ }; _ } -> metadata
          | _ -> None
        in
        let configured_base =
          Option.bind snapshot.provider.settings
            (Models_catalog.field_string "baseURL")
        in
        let root =
          [ configured_base; metadata_string metadata "baseURL";
            Sys.getenv_opt "LITELLM_BASE_URL";
            Sys.getenv_opt "LITELLM_PROXY_URL" ]
          |> List.find_map (fun v ->
                 Option.bind v (fun url ->
                     let url =
                       Provider_plugins.strip_trailing_slashes (String.trim url)
                     in
                     if url = "" then None
                     else if Provider_plugins.ends_with ~suffix:"/v1" url then
                       Some (String.sub url 0 (String.length url - 3))
                     else Some url))
        in
        (match root with
         | None -> catalog
         | Some root ->
             let api_key =
               match credential with
               | Some { value = Credential.Key { key; _ }; _ } -> Some key
               | Some { value = Credential.OAuth { access; _ }; _ } ->
                   Some access
               | _ ->
                   Option.fold
                     ~none:(Sys.getenv_opt "LITELLM_PROXY_API_KEY")
                     ~some:(fun k -> Some k)
                     (Sys.getenv_opt "LITELLM_API_KEY")
             in
             let headers =
               ("accept", "application/json")
               :: ("user-agent", user_agent ())
               :: (match api_key with
                   | Some key -> [ ("authorization", "Bearer " ^ key) ]
                   | None -> [])
               @ Option.value snapshot.provider.headers ~default:[]
             in
             let discovered =
               match
                 discovery_http ~method_:"GET" ~url:(root ^ "/v1/model/info")
                   ~headers ~body:None
               with
               | Some json ->
                   let items = Subscription_models.Litellm.decode_info json in
                   if items = [] then
                     match
                       discovery_http ~method_:"GET"
                         ~url:(root ^ "/v1/models") ~headers ~body:None
                     with
                     | Some listed ->
                         Subscription_models.Litellm.decode_listed listed
                     | None -> []
                   else items
               | None -> (
                   match
                     discovery_http ~method_:"GET" ~url:(root ^ "/v1/models")
                       ~headers ~body:None
                   with
                   | Some listed ->
                       Subscription_models.Litellm.decode_listed listed
                   | None -> [])
             in
             if discovered = [] then catalog
             else
               let configured =
                 Option.value config.providers ~default:[]
                 |> List.assoc_opt "litellm"
                 |> Option.fold ~none:[] ~some:(fun (p : Config.provider) ->
                        Option.value p.models ~default:[] |> List.map fst)
               in
               replace_snapshot catalog
                 {
                   snapshot with
                   provider =
                     {
                       snapshot.provider with
                       name = "LiteLLM";
                       activation = Models_catalog.Enabled;
                       package = "@opencode/ai/providers/openai-compatible";
                       settings =
                         Some
                           (Subscription_models.merge_settings
                              snapshot.provider.settings
                              [
                                ("baseURL", Json.String (root ^ "/v1"));
                                ("provider", Json.String "litellm");
                              ]);
                     };
                   models =
                     Subscription_models.Litellm.apply ~configured
                       snapshot.models discovered;
                 })
  in
  let discover_google_plan catalog =
    match find_snapshot catalog "google" with
    | None -> catalog
    | Some google ->
        replace_snapshot catalog
          (Subscription_models.google_plan_snapshot google)
  in
  let discover_console catalog =
    let credential =
      match Credential.active_entry credentials "opencode" with
      | Some _ as found -> found
      | None -> credential_for "opencode"
    in
    match credential with
    | None ->
        console_entry := None;
        console_connection := None;
        catalog
    | Some ({ id = connection_id; value; _ } : Credential.entry) -> (
        let access, metadata =
          match value with
          | Credential.OAuth { access; metadata; _ } -> (access, metadata)
          | Credential.Key { key; metadata } -> (key, metadata)
          | Credential.External _ -> ("", None)
        in
        if access = "" then begin
          console_entry := None;
          console_connection := None;
          catalog
        end
        else
          let server =
            Connect.console_server (Option.value metadata ~default:[])
          in
          (* A load that fails for the connection already in place
             keeps its last config: dropping it would lift
             organization policy while the credential keeps
             working. A different connection, a 404 (no document
             in the workspace) or a signed-out/SSO answer clears
             it (plugin/provider/opencode.ts). *)
          let keep_last () =
            if !console_connection = Some connection_id then
              match !console_entry with
              | Some entry -> (
                  match Config_load.entry_info entry with
                  | Some info ->
                      fst (Models_catalog.apply_config catalog info)
                  | None -> catalog)
              | None -> catalog
            else begin
              console_entry := None;
              console_connection := Some connection_id;
              catalog
            end
          in
          match
            wellknown_http.Wellknown.get
              ~url:(Connect.console_config_url ~server)
              ~headers:
                (("user-agent", user_agent ())
                :: ("accept", "application/json")
                :: Connect.console_headers ~access
                     ~metadata:(Option.value metadata ~default:[]))
          with
          | Ok (404, _) | Ok (401, _) | Ok (403, _) ->
              console_entry := None;
              console_connection := Some connection_id;
              catalog
          | Ok (status, body) when status >= 200 && status < 300 -> (
              match Json.parse body with
              | Ok remote -> (
                  (* ConfigIntegration.Remote + make: only the
                     allow-listed, sanitized keys enter config
                     entries; a strict-key malformation rejects
                     the document and keeps the last one. *)
                  match Config_load.remote_document remote with
                  | Some remote_config ->
                      let entry =
                        Config_load.Integration
                          {
                            integration_id = "opencode";
                            organization =
                              (match metadata with
                               | Some fields -> (
                                   match List.assoc_opt "orgName" fields with
                                   | Some (Json.String name) -> Some name
                                   | _ -> None)
                               | None -> None);
                            info = remote_config;
                          }
                      in
                      let entry =
                        if
                          Managed_policy.integration_denied
                            (lockdown_statements config_entries)
                            credentials "opencode"
                        then Config_load.withhold entry
                        else entry
                      in
                      console_entry := Some entry;
                      console_connection := Some connection_id;
                      let info =
                        Option.value (Config_load.entry_info entry)
                          ~default:Config.empty
                      in
                      fst (Models_catalog.apply_config catalog info)
                  | None -> keep_last ())
              | Error _ -> keep_last ())
          | _ -> keep_last ())
  in
  (* config.ts loadWellknown: each registered source whose auth
     credential is a key resolves its embedded + remote config
     (failure keeps the last resolved config; logging out drops
     it). Documents enter entries after the Console document;
     managed integration.use deny withholds all but policies. *)
  let discover_wellknown catalog =
    let service =
      wellknown_service_of_db (Option.map Store_wiring.db wired)
    in
    if Wellknown.origins service = [] then begin
      wellknown_entries := [];
      catalog
    end
    else
      let lockdown = lockdown_statements config_entries in
      let documents = ref [] in
      let catalog =
        List.fold_left
          (fun catalog (entry : Wellknown.entry) ->
            let variables =
              match entry.manifest.auth with
              | Some auth -> (
                  (* credentials.list(...).at(-1): the last, i.e.
                     active/newest, credential decides. *)
                  match
                    List.rev
                      (Credential.list credentials entry.integration_id)
                  with
                  | { Credential.value = Credential.Key { key; _ }; _ }
                    :: _ ->
                      Some [ (auth.Wellknown.env, key) ]
                  | _ -> None)
              | None -> None
            in
            match variables with
            | None ->
                Wellknown.clear_cached service entry.origin;
                catalog
            | Some variables ->
                let configs =
                  match
                    Wellknown.resolve_service service entry variables
                  with
                  | Ok configs -> configs
                  | Error _ -> Wellknown.cached service entry.origin
                in
                List.fold_left
                  (fun catalog config ->
                    match
                      Config_load.parse_document
                        ~getenv:(fun name ->
                          match List.assoc_opt name variables with
                          | Some _ as value -> value
                          | None -> Sys.getenv_opt name)
                        ~home:paths.home ~dir:entry.origin
                        ~source:entry.origin (Json.to_string config)
                    with
                    | Some info, _, _ ->
                        let document =
                          Config_load.Wellknown
                            { integration_id = entry.integration_id; info }
                        in
                        let document =
                          if
                            Managed_policy.denied lockdown
                              "integration.use" entry.integration_id
                          then Config_load.withhold document
                          else document
                        in
                        documents := !documents @ [ document ];
                        let info =
                          Option.value
                            (Config_load.entry_info document)
                            ~default:Config.empty
                        in
                        fst (Models_catalog.apply_config catalog info)
                    | None, _, _ -> catalog)
                  catalog configs)
          catalog
          (try Wellknown.entries service with _ -> [])
      in
      wellknown_entries := !documents;
      catalog
  in
  let discover_subscription catalog =
    catalog |> discover_google_plan |> discover_copilot
    |> discover_digitalocean |> discover_litellm |> discover_console
    |> discover_wellknown
  in
  let discover_models catalog =
    discover_subscription (discover_gateway (discover_local catalog))
  in
  let connected_ids = ref (connected_ids_of ()) in
  let connected = ref (List.mem Free_models.provider_id !connected_ids) in
  (* Catalog: models.dev base through Catalog_fetch (populate /
     refresh / KV cache, offline falls back to cache or empty),
     prepared like the models-dev plugin, configured
     providers/models overlaid, then the free-model transforms so
     signed-out opencode free models are enabled with the public
     key and paid opencode models are disabled. *)
  let catalog_refresh_apply = ref (fun _raw -> ()) in
  let compute_catalog () =
    let started = Unix.gettimeofday () in
    let raw =
      load_catalog
        ~on_refresh:(fun raw -> !catalog_refresh_apply raw)
        paths
    in
    Tui_wiring.timing_log "catalog.fetch_decode" started;
    let started = Unix.gettimeofday () in
    let base = Models_catalog.prepare raw in
    Tui_wiring.timing_log "catalog.prepare" started;
    (* No synchronous Gc.compact here: it paused first frame for
       the whole major-heap compaction. The TUI startup thread
       compacts after the first frame lands (idle RSS returns
       the catalog parse pages then). *)
    let started = Unix.gettimeofday () in
    let overlaid, _configured = Models_catalog.apply_config base config in
    Tui_wiring.timing_log "catalog.apply_config" started;
    let started = Unix.gettimeofday () in
    let overlaid = discover_models overlaid in
    Tui_wiring.timing_log "catalog.discovery" started;
    overlaid
  in
  (* pre-finalize catalog the plugin transforms load over *)
  let catalog_base = ref (if defer_catalog then [] else compute_catalog ()) in
  let agents =
    Agent.apply_documents ~home:paths.home
      (Agent.registry_of
         (Agent.builtins ~home:paths.home
            ~full_codemode:
              (Server_seed.resolve_flags ~channel:app_channel config_entries
               |> List.assoc_opt "full_codemode"
               |> Option.map (fun (state : Server_seed.flag_state) ->
                      state.enabled)
               |> Option.value ~default:false)
            ()))
      (agent_documents config_entries)
  in
  (* Plugin transform state: configured/discovered plugins load
     over the seeded registries and their agent/command/provider/
     model snapshots merge back (core/state.ts replay), before the
     free-model transforms run over the merged catalog. *)
  let plugin_entries, _diagnostics = Plugin.entries_of_config config in
  (* plugin/module.ts: plugin.use deny blocks the load. *)
  let plugin_entries =
    let statements = Managed_policy.statements_of_entries config_entries in
    List.filter
      (fun entry ->
        let spec = Plugin.entry_target entry in
        let target =
          if Filename.is_relative spec then spec
          else
            (* resolve .. lexically like path.resolve *)
            let parts =
              List.fold_left
                (fun acc part ->
                  match (part, acc) with
                  | ("" | "."), _ -> acc
                  | "..", _ :: rest -> rest
                  | part, _ -> part :: acc)
                [] (String.split_on_char '/' spec)
            in
            "/" ^ String.concat "/" (List.rev parts)
        in
        not (Managed_policy.plugin_denied statements ~target ~spec))
      plugin_entries
  in
  let seed_commands =
    Server_seed.commands config
    |> List.filter_map (fun command ->
           match Json.find "name" command with
           | Some (Json.String name) ->
               Some
                 ( name,
                   match Json.find "description" command with
                   | Some (Json.String description) -> Some description
                   | _ -> None )
           | _ -> None)
  in
  (* Attribution plugins (plugin/provider/attribution.ts): stamp
     gateway attribution headers on matching providers; llmgateway
     only for configured+active integrations. Then the free-model
     transforms over the merged catalog. *)
  let finalize_catalog catalog =
    (* config/plugin/policy.ts: provider.use / integration.use deny
       removes the provider from the catalog. *)
    let statements = Managed_policy.statements_of_entries config_entries in
    let catalog =
      List.filter
        (fun (snap : Models_catalog.snapshot) ->
          not (Managed_policy.denied statements "provider.use" snap.provider.id)
          && not
               (Managed_policy.integration_denied statements credentials
                  (Option.value snap.provider.integration_id
                     ~default:snap.provider.id)))
        catalog
    in
    let catalog =
      List.fold_left
        (fun catalog (rule : Provider_plugins.Attribution.rule) ->
          let configured =
            if rule.configured_only then Some !connected_ids else None
          in
          let providers =
            Provider_plugins.Attribution.apply ?configured rule
              (List.map
                 (fun (snap : Models_catalog.snapshot) -> snap.provider)
                 catalog)
          in
          List.map2
            (fun (snap : Models_catalog.snapshot) provider ->
              { snap with provider })
            catalog providers)
        catalog Provider_plugins.Attribution.rules
    in
    Free_models.prepare ~getenv:Sys.getenv_opt ~connected:!connected catalog
  in
  let load_server_plugins agents catalog =
    Cli_wire.load_plugins ~install:!plugin_install_hook
      ~config_directories:
        [ paths.config; Filename.concat start ".opencode" ]
      ~config_directory:paths.config ~entries:plugin_entries ~agents
      ~catalog ~commands:seed_commands
  in
  (* Pre-finalize catalog the free-model transforms run over;
     plugin transforms merge into it, catalog refresh replaces it.
     Kept so a connection change can re-finalize (paid opencode
     models enable on sign-in, disable on sign-out). *)
  let merged_base = ref !catalog_base in
  let ctx_ref = ref None in
  let refresh_connected () =
    let ids = connected_ids_of () in
    if ids <> !connected_ids then begin
      connected_ids := ids;
      connected := List.mem Free_models.provider_id ids;
      match !ctx_ref with
      | Some ctx ->
          ctx.connected <- !connected;
          ctx.connected_ids <- ids;
          ctx.catalog <- finalize_catalog !merged_base
      | None -> ()
    end
  in
  let ctx =
    {
      config;
      config_entries = insert_console_entry config_entries;
      wired;
      store;
      credentials;
      catalog = finalize_catalog !catalog_base;
      connected = !connected;
      connected_ids = !connected_ids;
      refresh_connected;
      agents;
      formatter = Cli_wire.formatter_of_config ~directory:start config;
      identity_service = ref None;
      goal = ref None;
      plugin_commands = [];
      plugin_default_model = None;
      plugin_wiring = None;
      deferred_plugin_load = ref None;
      deferred_catalog_load = ref None;
      catalog_mutex = Mutex.create ();
      deep;
      compaction_executor = ref None;
      config_wire;
    }
  in
  catalog_refresh_apply :=
    (fun raw ->
      let base =
        discover_models
          (fst
             (Models_catalog.apply_config (Models_catalog.prepare raw) config))
      in
      catalog_base := base;
      merged_base := base;
      ctx.config_entries <- insert_console_entry ctx.config_entries;
      ctx.catalog <- finalize_catalog base);
  ctx_ref := Some ctx;
  shell_notice_ctx := Some ctx;
  (* Remote documents reload (config.ts): WellKnown.Event.Updated,
     a credential switch for a well-known origin (or the Console
     connection), and the 10-minute well-known manifest poll all
     re-resolve the documents into entries/catalog/agents. A failed
     refresh keeps the last resolved config (discover_wellknown /
     discover_console). *)
  let reload_remote () =
    let base = discover_wellknown (discover_console !merged_base) in
    merged_base := base;
    ctx.config_entries <- insert_remote_entries ctx.config_entries;
    ctx.catalog <- finalize_catalog base;
    ctx.agents <-
      Agent.apply_documents ~home:paths.home
        (Agent.registry_of
           (Agent.builtins ~home:paths.home
              ~full_codemode:
                (Server_seed.resolve_flags ~channel:app_channel
                   ctx.config_entries
                |> List.assoc_opt "full_codemode"
                |> Option.map (fun (state : Server_seed.flag_state) ->
                       state.enabled)
                |> Option.value ~default:false)
              ()))
        (agent_documents ctx.config_entries)
  in
  wellknown_reload_hook := Some reload_remote;
  Credential.subscribe_switched credentials
    (fun ~integration_id _ ->
      let service =
        wellknown_service_of_db (Option.map Store_wiring.db wired)
      in
      if
        integration_id = "opencode"
        || List.mem integration_id (Wellknown.origins service)
      then try reload_remote () with _ -> ());
  (let service =
     wellknown_service_of_db (Option.map Store_wiring.db wired)
   in
   if Wellknown.snapshot service <> [] && not !wellknown_polling then begin
     wellknown_polling := true;
     ignore
       (Thread.create
          (fun () ->
            let rec loop () =
              Thread.delay 600.0;
              if Wellknown.snapshot service = [] then
                wellknown_polling := false
              else begin
                (* refresh publishes Updated when manifests moved
                   (the hook reloads); unchanged still re-resolves
                   the remote configs, as in config.ts. *)
                let changed =
                  try Wellknown.refresh service with _ -> false
                in
                if not changed then
                  (match !wellknown_reload_hook with
                   | Some reload -> (try reload () with _ -> ())
                   | None -> ());
                loop ()
              end
            in
            loop ())
          ())
   end);
  let apply_server_plugins () =
    let agents, catalog, plugin_commands, plugin_default_model, plugin_wiring =
      load_server_plugins agents !catalog_base
    in
    ctx.agents <- agents;
    merged_base := catalog;
    ctx.catalog <- finalize_catalog catalog;
    ctx.plugin_commands <- plugin_commands;
    ctx.plugin_default_model <- plugin_default_model;
    ctx.plugin_wiring <- plugin_wiring;
    integrations_activated := true
  in
  if defer_catalog then
    ctx.deferred_catalog_load :=
      Some
        (fun () ->
          let base = compute_catalog () in
          catalog_base := base;
          merged_base := base;
          ctx.config_entries <- insert_console_entry ctx.config_entries;
          ctx.catalog <- finalize_catalog base);
  if defer_plugins then
    (* Server plugins (npm install + JS host setup) load off the
       first frame; the startup thread runs this and the startup
       refresh re-feeds agents/models/commands/plugin failures. *)
    ctx.deferred_plugin_load := Some apply_server_plugins
  else apply_server_plugins ();
  ctx

(* Run a deferred server-plugin load exactly once (TUI startup
   thread); no-op when plugins already loaded synchronously. *)
let run_deferred_plugins ctx =
  match !(ctx.deferred_plugin_load) with
  | Some load ->
      ctx.deferred_plugin_load := None;
      (try load () with _ -> ())
  | None -> ()

(* Run a deferred catalog load exactly once; a turn submitted
   before the startup thread lands it waits here instead of
   routing against an empty catalog. *)
let ensure_catalog ctx =
  Mutex.lock ctx.catalog_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock ctx.catalog_mutex)
    (fun () ->
      match !(ctx.deferred_catalog_load) with
      | Some load ->
          ctx.deferred_catalog_load := None;
          (try load () with _ -> ())
      | None -> ())

let close_context ctx =
  (match ctx.plugin_wiring with
   | Some wiring -> Plugin_wiring.shutdown wiring
   | None -> ());
  match ctx.wired with Some wired -> Store_wiring.close wired | None -> ()

let project_id_of directory = Project_id.resolve directory

(* ProjectTable.worktree lookup for session.list subpath="" root
   rows (session/store.ts). *)
let project_worktree_of ctx project_id =
  match ctx.wired with
  | Some wired -> (
      match Sqlite_store.get_project (Store_wiring.db wired) project_id with
      | Ok (Some project) -> Some project.Sqlite_store.worktree
      | _ -> None)
  | None -> None

(* Persist is a full-history rewrite (delete + reinsert): two
   concurrent persists (title thread vs turn settle, compaction
   settle vs notice) could interleave and the older snapshot
   would erase the newest messages. Serialize, and snapshot
   inside the lock. *)
let persist_mutex = Mutex.create ()

let persist_session ctx session =
  match ctx.wired with
  | None -> ()
  | Some wired ->
      Mutex.lock persist_mutex;
      Fun.protect
        ~finally:(fun () -> Mutex.unlock persist_mutex)
        (fun () -> ignore (Store_wiring.put_session wired session))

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
    ~connected_ids:ctx.connected_ids
    ~configured:
      (match ctx.config.Config.model with
       | Some _ as configured -> configured
       | None -> ctx.plugin_default_model)
    ~recent ctx.catalog
  |> Option.map (fun (model : Models_catalog.model_info) ->
         {
           Message.id = model.model_id;
           providerID = model.provider_id;
           variant = None;
         })

(* The Oauth_exec env builder lives with the auth section below;
   runner_config (above it) reaches it through this hook, filled
   at module load before any command runs. *)
let oauth_env_hook : (context -> Oauth_exec.env) option ref = ref None

(* Identity service / goal plugin builders live with the auth and
   turn sections below; load_context callers reach them through
   these hooks, filled at module load before any command runs. *)
let identity_service_hook : (context -> Identity.service) option ref =
  ref None

let goal_hook : (context -> Goal_wire.t) option ref = ref None

(* The /connect executor builder lives with the auth section
   below (auth_client); the root TUI reaches it through this hook. *)
let connect_executor_hook : (context -> Connect_exec.t) option ref =
  ref None

(* plugins.tsx check/update executor lives with the plugin command
   section below; the root TUI reaches it through this hook. *)
let plugin_action_hook :
    (context ->
     string ->
     (Tui_feature.plugin_entry list option, string) result)
    option
    ref =
  ref None

(* External TUI plugin host lifecycle (startup auto-load, command
   table feed, keymap dispatch) lives with the plugin section. *)
let tui_plugin_startup_hook : (context -> unit) option ref = ref None

let tui_plugin_commands_hook :
    (unit -> Tui_plugin_js.command list) option ref =
  ref None

let tui_plugin_slots_hook :
    (Tui_plugin_js.slot_input ->
     (string * string * string) list * Tui_plugin_js.panel_event list)
    option
    ref =
  ref None

let tui_plugin_panel_hook :
    (unit -> (string * string * string) option) option ref =
  ref None

let tui_plugin_panel_close_hook : (unit -> unit) option ref = ref None

let tui_plugin_pending_dialogs_hook :
    ((Tui_plugin_js.dialog_request -> Json.t) -> bool) option ref =
  ref None

let tui_plugin_dispatch_hook :
    ((Tui_plugin_js.dialog_request -> Json.t) ->
     string ->
     string option ->
     string list)
    option
    ref =
  ref None

let identity_service_of ctx =
  match !(ctx.identity_service) with
  | Some service -> Some service
  | None -> (
      match !identity_service_hook with
      | None -> None
      | Some build ->
          let service = build ctx in
          ctx.identity_service := Some service;
          Some service)

let goal_of ctx =
  match !(ctx.goal) with
  | Some goal -> Some goal
  | None -> (
      match !goal_hook with
      | None -> None
      | Some build ->
          let goal = build ctx in
          ctx.goal := Some goal;
          Some goal)

(* Code Mode catalog context (gates/mode/media/artifact) for the
   runner's system-prompt catalog; builders live below
   (namespace_gates/media_available), filled at module load. *)
let catalog_context_hook :
    (context ->
    Session.t option ->
    Tool_namespace.gates * Codemode.mode * bool * bool * string option)
    option
    ref =
  ref None

(* core/codemode catalog delta state per session: loaded from the
   instruction_entry rows on first use, persisted on every delta,
   so turn N+1 sends only the catalog change (instructions.ts). *)
let catalog_states : (string, (string * Json.t) list ref) Hashtbl.t =
  Hashtbl.create 8

let catalog_state_for ctx session =
  match session with
  | None -> (None, None)
  | Some (session : Session.t) ->
      let state =
        match Hashtbl.find_opt catalog_states session.id with
        | Some state -> state
        | None ->
            let loaded =
              match ctx.wired with
              | Some wired -> (
                  match
                    Store_wiring.instruction_entries wired session.id
                  with
                  | Ok entries -> entries
                  | Error _ -> [])
              | None -> []
            in
            let state = ref loaded in
            Hashtbl.replace catalog_states session.id state;
            state
      in
      let persist delta hash_delta text initial =
        match ctx.wired with
        | Some wired ->
            List.iter
              (fun (key, value) ->
                ignore
                  (Store_wiring.instruction_entry_put wired session.id key
                     value))
              delta;
            (* instruction-state commit + message-updater
               session.instructions.updated: a non-initial delta with
               rendered text appends a system notice whose metadata
               carries instructionDelta, so fork/revert can rebuild
               the state at any message (InstructionState.at). *)
            if (not initial) && delta <> [] && text <> "" then begin
              let sources = List.map fst hash_delta in
              let delta_json =
                Message.Object
                  (List.map
                     (fun (key, hash) ->
                       ( key,
                         match hash with
                         | Some hash -> Message.String hash
                         | None -> Message.Null ))
                     hash_delta)
              in
              ignore
                (Store_wiring.append_message wired session.id
                   (Message.system
                      ~metadata:
                        [
                          ("notice", Message.String "instructions");
                          ( "instructionSources",
                            Message.Array
                              (List.map
                                 (fun source -> Message.String source)
                                 sources) );
                          ("instructionDelta", delta_json);
                        ]
                      ~description:
                        ("Instructions updated: "
                        ^ String.concat ", " sources)
                      text))
            end
        | None -> ()
      in
      (Some state, Some persist)

(* The directory a session's context assembles from: its own
   location, never the process cwd. A session switched/forked/
   childed into another project must not inherit the launching
   directory's instructions, tools cwd, or project identity
   (that is cross-project context bleed: the model answers about
   the wrong codebase). Falls back to cwd only when the recorded
   location no longer exists. *)
let session_directory (session : Session.t) =
  let directory = session.Session.location.directory in
  if directory <> "" && Sys.file_exists directory then directory
  else Sys.getcwd ()

(* The session's working directory (cd): the stored cwd when set
   and present, else the Location directory. *)
let session_cwd_directory (session : Session.t) =
  match Session.cwd session with
  | Some (absolute, "local")
    when absolute <> "" && Sys.file_exists absolute ->
      absolute
  | _ -> session_directory session

let runner_config ?session ?tools ?kind ?output_cap ctx =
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
  let state_dir = (Global_paths.current ()).state in
  (try Unix.mkdir state_dir 0o700 with _ -> ());
  let catalog_context =
    Option.map (fun build -> build ctx session) !catalog_context_hook
  in
  let catalog_field pick = Option.map pick catalog_context in
  Runner_provider.create ~catalog:ctx.catalog ~credentials:ctx.credentials
    ~getenv:Sys.getenv_opt ?tools
    ?oauth_env:(Option.map (fun build -> build ctx) !oauth_env_hook)
    ~credential_lock_dir:state_dir
    ~persist_credential:(fun id value ->
      match ctx.wired with
      | Some wired ->
          Store_wiring.credential_update wired id ~value ()
          |> Result.map_error Store_wiring.error_to_string
          |> Result.map ignore
      | None -> Ok ())
    ?identity_service:(identity_service_of ctx)
    ?configured_model:
      (match ctx.config.Config.model with
       | Some _ as configured -> configured
       | None -> ctx.plugin_default_model)
    ?recent_model:recent ~app_name:(app_name ()) ~app_version:version
    ~app_channel
    ~project_id:
      (project_id_of
         (match session with
          | Some session -> session_directory session
          | None -> Sys.getcwd ()))
    ?catalog_gates:(catalog_field (fun (gates, _, _, _, _) -> gates))
    ?catalog_mode:(catalog_field (fun (_, mode, _, _, _) -> mode))
    ?catalog_image:(catalog_field (fun (_, _, image, _, _) -> image))
    ?catalog_video:(catalog_field (fun (_, _, _, video, _) -> video))
    ?catalog_artifact_description:
      (Option.bind catalog_context
         (fun (_, _, _, _, description) -> description))
    ?catalog_state_on_change:(snd (catalog_state_for ctx session))
    ?parent_session_id:
      (Option.bind session (fun (session : Session.t) -> session.parentID))
    ?catalog_state:
      (match (session, ctx.wired) with
       | Some (session : Session.t), Some wired ->
           Some
             (ref
                (Sqlite_store.instruction_values_load
                   (Store_wiring.db wired) session.id))
       | _ -> None)
    ?on_catalog_state:
      (match (session, ctx.wired) with
       | Some (session : Session.t), Some wired ->
           Some
             (fun values ->
               Sqlite_store.instruction_values_save
                 (Store_wiring.db wired) session.id values)
       | _ -> None)
    ?request_kind:kind ?output_cap ~config_entries:ctx.config_entries ()

let agent_info ctx agent_id =
  match Agent.resolve ctx.agents (Some agent_id) with
  | Some agent -> agent
  | None -> (
      match Agent.selected_default ctx.agents with
      | Some agent -> agent
      | None -> Agent.default_info agent_id)

(* permission.ts configured: agent rules ++ session rules. *)
(* Agent.select(undefined): configured default_agent, else build,
   else first selectable. *)
let default_agent_id ctx = (Agent.select ctx.agents None).Agent.id

let policy_of (agent : Agent.info) (session : Session.t) =
  Permission.policy_for agent.Agent.permissions session.Session.permissions


(* System prompt assembly (session/model-request.ts baseTranscript +
   session/context.ts instruction order): baseline prompt with tool
   guidance (or agent.system), then initial instructions in source
   order -- skills, discovery (AGENTS.md), builtins (date +
   environment), agent instructions last. Provider prompt
   optimization is applied by the runner once the model resolves. *)
(* Flag-gated tool registry (plugin/internal.ts): one registry per
   context, rebuilt once per changed flag snapshot; config reload
   edits that flip no gated flag keep the registered set. *)
let gated_registries : (context * Flag_service.registry) list ref = ref []

let gated_tools_of ctx =
  let flags =
    Server_seed.resolve_flags ~channel:app_channel ctx.config_entries
  in
  let registry =
    match
      List.find_map
        (fun (cached, registry) ->
          if cached == ctx then Some registry else None)
        !gated_registries
    with
    | Some registry -> registry
    | None ->
        let registry = Flag_service.make_registry flags in
        gated_registries := (ctx, registry) :: !gated_registries;
        registry
  in
  ignore (Flag_service.refresh_registry registry flags);
  Flag_service.registry_gated registry

(* Reference service (reference.ts + config/plugin/reference.ts):
   config references register once per context; Git sources
   materialize through RepositoryCache.ensure (daily throttle, KV
   attempt record) on a background thread, hourly polling while a
   Git reference exists. Failures log, never block the turn. *)
let reference_services : (context * string * Reference.service) list ref =
  ref []

(* reference.updated publish (reference.ts notify -> bus.publish
   Reference.Event.Updated {}): the service is created lazily per
   context, possibly before serve mounts its SSE producer, so
   publish goes through this hook; serve_with_events installs it
   and every later change reaches event.subscribe subscribers.
   Without a producer (run/TUI local) there is no bus to publish
   on, matching the original's per-location bus. *)
let reference_publish_hook : (unit -> unit) option ref = ref None

let reference_registrations :
    (context * string * (unit -> unit)) list ref =
  ref []

(* (Re)register the config references transform for [ctx]:
   config reload unregisters the previous transform and registers
   the reloaded entries, so a references edit replays through
   State.changes and publishes reference.updated like the
   original config plugin re-registration. *)
let register_reference_config ?directory ctx service =
  let directory = Option.value directory ~default:(Sys.getcwd ()) in
  (match
     List.find_map
       (fun (cached, dir, unregister) ->
         if cached == ctx && dir = directory then Some unregister else None)
       !reference_registrations
   with
  | Some unregister -> unregister ()
  | None -> ());
  let paths = Global_paths.current () in
  let infos =
    Server_seed.references ~directory ~home:paths.home
      ~repos:paths.repos ctx.config_entries
  in
  let unregister =
    Reference.transform_scoped service (fun editor ->
      List.iter
        (fun item ->
          let name =
            Option.bind (Json.find "name" item) Json.as_string
          in
          let source = Json.find "source" item in
          let field key =
            Option.bind source (fun source ->
                Option.bind (Json.find key source) Json.as_string)
          in
          let description = field "description" in
          let hidden =
            match
              Option.bind source (fun source ->
                  Json.find "hidden" source)
            with
            | Some (Json.Bool flag) -> Some flag
            | _ -> None
          in
          match (name, field "type") with
          | Some name, Some "local" -> (
              match field "path" with
              | Some path ->
                  editor.Reference.add name
                    (Reference.Local { path; description; hidden })
              | None -> ())
          | Some name, Some "git" -> (
              match field "repository" with
              | Some repository ->
                  editor.Reference.add name
                    (Reference.Git
                       {
                         repository;
                         branch = field "branch";
                         description;
                         hidden;
                       })
              | None -> ())
          | _ -> ())
        infos)
  in
  reference_registrations :=
    (ctx, directory, unregister)
    :: List.filter
         (fun (cached, dir, _) -> cached != ctx || dir <> directory)
         !reference_registrations

let reference_service_of ?directory ctx =
  let directory = Option.value directory ~default:(Sys.getcwd ()) in
  match
    List.find_map
      (fun (cached, dir, service) ->
        if cached == ctx && dir = directory then Some service else None)
      !reference_services
  with
  | Some service -> service
  | None ->
      let paths = Global_paths.current () in
      let db = Option.map Store_wiring.db ctx.wired in
      let ensure (input : Reference.ensure_input) =
        ignore
          (Thread.create
             (fun () ->
               match
                 Repository_cache.ensure ~repos:paths.repos
                   ~kv_get:(fun key ->
                     Option.bind db (fun db -> Kv.get db key))
                   ~kv_set:(fun key value ->
                     Option.iter (fun db -> Kv.set db key value) db)
                   ?branch:input.branch
                   ~refresh:
                     (match input.refresh with
                      | "forced" -> Repository_cache.Forced
                      | "never" -> Repository_cache.Never
                      | _ -> Repository_cache.Daily)
                   input.reference
               with
               | Ok _ -> ()
               | Error error ->
                   Logging.warn
                     ("failed to materialize reference: "
                     ^ Repository_cache.error_message error))
             ())
      in
      let schedule delay_ms callback =
        let cancelled = ref false in
        ignore
          (Thread.create
             (fun () ->
               Thread.delay (float_of_int delay_ms /. 1000.);
               if not !cancelled then callback ())
             ());
        fun () -> cancelled := true
      in
      let service =
        Reference.make_service ~repos:paths.repos ~ensure
          ~publish:(fun () ->
            match !reference_publish_hook with
            | Some publish -> publish ()
            | None -> ())
          ~schedule
      in
      reference_services := (ctx, directory, service) :: !reference_services;
      register_reference_config ~directory ctx service;
      service

let namespace_mcp_registry : Mcp_wiring.t option ref = ref None

(* ---------- skill resolution ---------- *)

(* MCP-origin skills (plugin/mcp-skill.ts) over the connected MCP
   registry, when one exists: listed skills register as
   server:name, confirmed ones resolve by SKILL.md URI. *)
let mcp_skill_registry_cache :
    (Mcp_wiring.t * Mcp_skill.registry) option ref =
  ref None

let mcp_skill_registry () =
  match !namespace_mcp_registry with
  | None -> None
  | Some registry -> (
      match !mcp_skill_registry_cache with
      | Some (owner, cached) when owner == registry -> Some cached
      | _ ->
          let created =
            Mcp_skill.create
           ~read_skill:(fun ~server ~entry ~file ->
             match
               Mcp_wiring.read_skill registry ~server entry ?ref:file ()
             with
             | Ok (file : Mcp.skill_file) ->
                 let bytes =
                   match (file.text, file.blob) with
                   | Some text, _ -> text
                   | None, Some blob -> blob
                   | None, None -> ""
                 in
                 Ok { Mcp_skill.body = file.text; bytes }
             | Error (`Mismatch mismatch) ->
                 Error
                   (`Mismatch
                      ( (match mismatch.Mcp.check with
                        | `Unlisted -> "unlisted"
                        | `Size -> "size"
                        | `Digest -> "digest"
                        | `Frontmatter -> "frontmatter"),
                        mismatch.Mcp.message ))
             | Error (`Failed message) -> Error (`Failed message))
              ~get_skill:(fun ~server ~uri ->
                Mcp_wiring.get_skill registry ~server ~uri)
              (Mcp_wiring.skills registry)
          in
          mcp_skill_registry_cache := Some (registry, created);
          Some created)

(* Builtin skills (plugin/skill.ts, codemode-agents.ts): registered
   first, config/MCP skills override by id keeping position. *)
let builtin_skills ctx =
  let paths = Global_paths.current () in
  let api = flag_enabled ctx "opencode_api" in
  let opencode_content =
    if not api then Skill_builtins.opencode_md
    else
      (* Replace ## [API] section up to ## [Client]. *)
      let content = Skill_builtins.opencode_md in
      let find needle =
        let n = String.length content and m = String.length needle in
        let rec go i =
          if i + m > n then None
          else if String.sub content i m = needle then Some i
          else go (i + 1)
        in
        go 0
      in
      match (find "## [API]", find "## [Client]") with
      | Some start, Some stop when stop > start ->
          String.sub content 0 start
          ^ Skill_builtins.opencode_api_md ^ "\n"
          ^ String.sub content stop (String.length content - stop)
      | _ -> content
  in
  let plugins =
    Option.value ctx.config.Config.plugins ~default:[]
    |> List.filter_map (function
         | Json.String name -> Some name
         | Json.Object fields -> (
             match List.assoc_opt "package" fields with
             | Some (Json.String name) -> Some name
             | _ -> None)
         | _ -> None)
    |> List.sort String.compare
  in
  let env name =
    match Sys.getenv_opt name with
    | Some value when value <> "" -> Some value
    | _ -> None
  in
  let terminal =
    [ ("TERM_PROGRAM", env "TERM_PROGRAM"); ("TERM", env "TERM");
      ("COLORTERM", env "COLORTERM") ]
    |> List.filter_map (fun (name, value) ->
           Option.map (fun value -> name ^ "=" ^ value) value)
    |> function
    | [] -> "Unavailable: terminal environment variables are not set"
    | parts -> String.concat ", " parts
  in
  let shell =
    match env "SHELL" with
    | Some shell -> shell
    | None -> (
        match env "ComSpec" with
        | Some shell -> shell
        | None ->
            Option.value (env "COMSPEC")
              ~default:"Unavailable: shell environment variable is not set")
  in
  let uname args =
    try
      let ic = Unix.open_process_in ("uname " ^ args ^ " 2>/dev/null") in
      let line = try input_line ic with End_of_file -> "" in
      ignore (Unix.close_process_in ic);
      String.trim line
    with _ -> ""
  in
  let os_type =
    match uname "-s" with
    | "Linux" -> "Linux"
    | "Darwin" -> "Darwin"
    | other -> other
  in
  let platform =
    match String.lowercase_ascii os_type with
    | "linux" -> "linux"
    | "darwin" -> "darwin"
    | other -> other
  in
  let arch =
    match uname "-m" with
    | "x86_64" -> "x64"
    | "aarch64" | "arm64" -> "arm64"
    | other -> other
  in
  let report_content =
    String.concat "\n"
      [
        Skill_builtins.report_md;
        "";
        "## Runtime Diagnostics Snapshot";
        "";
        "These values were captured when the built-in report skill was registered. Verify them before publishing.";
        "";
        "- opencode version: " ^ version;
        "- install/channel: " ^ app_channel;
        Printf.sprintf "- OS: %s %s (%s %s)" os_type (uname "-r") platform
          arch;
        "- Terminal: " ^ terminal;
        "- Shell: " ^ shell;
        "- Active plugins: "
        ^ (if plugins = [] then "None found in config"
           else String.concat ", " plugins);
        "- Log directory: " ^ paths.Global_paths.log;
      ]
  in
  let skill id name description content files : Instructions.skill =
    {
      id;
      name;
      description = Some description;
      autoinvoke = None;
      path = "skill://" ^ id ^ "/SKILL.md";
      content;
      files;
      origin_server = None;
    }
  in
  [
    skill "opencode" "OpenCode" Skill_builtins.opencode_description
      opencode_content
      (if api then Skill_builtins.opencode_api_files else []);
    skill "report" "Report" Skill_builtins.report_description
      report_content [];
    skill "browser" "Browser" Skill_builtins.browser_description
      Skill_builtins.browser_md [];
  ]
  @
  if flag_enabled ctx "codemode_agents" then
    [
      skill "codemode-agents" "Code Mode agents"
        Skill_builtins.codemode_agents_description
        Skill_builtins.codemode_agents_md [];
    ]
  else []

let skills_of ?directory ctx =
  let paths = Global_paths.current () in
  let directory = Option.value directory ~default:(Sys.getcwd ()) in
  (* config/discovery.ts sources: global, project .opencode
     ancestors root->cwd, managed system last; claude/agents roots
     global then ancestors. Project/claude disable switches gate
     the walk (OPENCODE_DISABLE_PROJECT_CONFIG,
     OPENCODE_DISABLE_CLAUDE_CODE_SKILLS). *)
  let discovered = discover_sources paths directory in
  let config_directories =
    (match discovered.Config_discovery.global with
     | Some dir -> [ dir ]
     | None -> [])
    @ List.map fst discovered.Config_discovery.project
    @ (match discovered.Config_discovery.system with
       | Some (dir, true) -> [ dir ]
       | _ -> [])
  in
  let sources =
    Instructions.resolve_sources ~config_directories
      ~configured:(Option.value ctx.config.Config.skills ~default:[])
      ~home:paths.home ~location:directory
  in
  (* Activation order: builtin, compatibility (.claude/.agents
     roots), config/discovered, MCP. Later sources override by id
     keeping the first position; MCP never overrides an existing
     id (mcp-skill.ts editor.get skip). *)
  let compat =
    Instructions.compatibility_directories
      ~claude:discovered.Config_discovery.claude
      ~agents:discovered.Config_discovery.agents
    |> List.concat_map Instructions.load_skill_directory
  in
  let local =
    Instructions.merge_skills
      [ builtin_skills ctx; compat; Instructions.load_skills ~pull:Skill_discovery.pull_memoized sources ]
    |> List.filter (fun (skill : Instructions.skill) ->
           not
             (Managed_policy.denied
                (Managed_policy.statements_of_entries ctx.config_entries)
                "skill.use" skill.id))
  in
  match mcp_skill_registry () with
  | None -> local
  | Some registry ->
      let local_ids = List.map (fun (s : Instructions.skill) -> s.id) local in
      local
      @ List.filter
          (fun (s : Instructions.skill) ->
            not (List.mem s.id local_ids)
            && not
                 (Managed_policy.denied
                    (Managed_policy.statements_of_entries ctx.config_entries)
                    "skill.use" s.id))
          (Mcp_skill.skills registry)

let system_parts_for ?directory ?session ctx agent =
  let paths = Global_paths.current () in
  let directory = Option.value directory ~default:(Sys.getcwd ()) in
  (* skill/instructions.ts: guidance over the full registry
     (builtin, compat, config, MCP), deny-filtered by the
     agent+session policy. *)
  let skills =
    skills_of ~directory ctx
    |> Instructions.available
         (match session with
          | Some session -> policy_of agent session
          | None -> Permission.from_rules [ agent.Agent.permissions ])
  in
  (* mcp/instructions.ts: server instructions for servers with a
     reachable tool, first in session/context.ts order. The registry
     is the one the tool namespace connected; guidance never forces
     a connect of its own. *)
  let mcp_instructions =
    match !namespace_mcp_registry with
    | None -> []
    | Some registry -> (
        match
          Mcp_wiring.guidance_summaries
            ~policy:
              (match session with
               | Some session -> policy_of agent session
               | None -> Permission.from_rules [ agent.Agent.permissions ])
            registry
        with
        | [] -> []
        | summaries -> [ Instructions.render_mcp_summaries summaries ])
  in
  (* reference/instructions.ts: described project references from
     config, ahead of skills (session/context.ts order). *)
  let reference_instructions =
    let infos = Reference.list (reference_service_of ~directory ctx) in
    match Instructions.reference_summaries infos with
    | [] -> []
    | summaries -> [ Instructions.render_reference_summaries summaries ]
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
        ~options:
          { Instructions.default_options with
            claude = claude_prompt_enabled () }
        ~configured:
          (Option.value ctx.config.Config.instructions ~default:[])
        ()
    with
    | Ok files when files <> [] -> [ Instructions.render files ]
    | _ -> []
  in
  let builtins =
    System_prompt.builtin_instructions ~directory
      ~project_directory:(System_prompt.project_directory directory)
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
      (mcp_instructions @ reference_instructions @ skill_instructions
       @ discovery @ builtins @ agent_instructions)

(* One provider turn through Runner_routing: model selection
   (explicit, agent, history, configured, free default), credential
   resolution, companion headers and the wire transport all live
   there, with Chat/Messages delegating to Runner_provider and
   Responses/Gemini/Bedrock/Vertex packages routed to their own
   adapters; callers keep their own event rendering/settlement.
   Run, root TUI and ACP all share this turn. *)
let empty_model_ref : Message.model_ref =
  { id = ""; providerID = ""; variant = None }

let codemode_hosts : (string, Codemode_exec.host) Hashtbl.t =
  Hashtbl.create 8

(* repl.ts forget: session projector (fork/revert) drops warm
   bindings in every cached codemode host. *)
let () =
  Session_deep.repl_forget_hook :=
    fun session_id ->
      Hashtbl.iter
        (fun _ host -> Codemode_exec.repl_forget host ~session_id)
        codemode_hosts
;
  Session_deep.repl_cancel_hook := Codemode_exec.cancel_session_jobs

(* Inner-tool context of each cached codemode host, so each turn
   can adopt its surface ask + saved approvals into the host
   (execute-script tools ask through the same surface as direct
   tools, not the default reject of the spawning turn). *)
let codemode_contexts : (string, Tool_loop.context) Hashtbl.t =
  Hashtbl.create 8

let codemode_asks :
    (string,
     (Permission.request -> Permission.reply * string option) ref)
    Hashtbl.t =
  Hashtbl.create 8

(* projector session delete: repl.releaseSession warm side. *)
let () =
  Sqlite_store.repl_release_hook :=
    fun session_id ->
      Codemode_exec.cancel_session_jobs session_id;
      Hashtbl.iter
        (fun _ host -> Codemode_exec.repl_forget host ~session_id)
        codemode_hosts;
      Hashtbl.remove codemode_hosts session_id;
      Hashtbl.remove codemode_contexts session_id;
      Hashtbl.remove codemode_asks session_id

(* worktree_wiring lives with the run command below; the namespace
   tool handler reaches it through this hook, filled at module
   load before any command runs. *)
let worktree_wiring_hook :
    (context -> directory:string -> Worktree_wire.wiring * Worktree.project)
    option
    ref =
  ref None

(* Compaction wiring hooks (runner/llm.ts advanceToStep boundary +
   runStep auto/overflow), filled where compaction_executor is
   defined below. Boundary consumes a manual compaction control;
   auto returns Error when the step must fail; overflow reports
   whether recovery compacted and the step should retry. *)
let compaction_boundary_hook : (context -> string -> unit) option ref =
  ref None

let compaction_auto_hook :
    (context -> string -> (unit, Message.error) result) option ref =
  ref None

let compaction_overflow_hook : (context -> string -> bool) option ref =
  ref None

(* precompute before the step and again at idle (with the cache
   window); resume takes a ready idle summary before the prompt
   is promoted. *)
let compaction_precompute_hook :
    (context -> string -> (int64 * string option) option -> unit)
    option ref =
  ref None

let compaction_resume_hook : (context -> string -> bool) option ref =
  ref None

(* ---------- host-hook tools wiring (question/subagent/websearch/
   skill/wait/cancel/request_secret) ----------

   The leaves live in Tool_task/Tool_web/Tool_hooks; this is the
   location composition: form ask over the session deep form state
   (terminal prompt on a tty, external client reply while serving,
   non-interactive cancellation otherwise), subagent child sessions
   run on a thread with background-result notice delivery, the
   websearch service over the five provider plugins, skill
   resolution from the configured sources, wait/cancel over the
   codemode job registry + child sessions + inbox, and the
   env-secret store (sqlite env_secret table when wired) with
   shell injection and output scrubbing. *)

let flag_of ctx key =
  Server_seed.resolve_flags ~channel:app_channel ctx.config_entries
  |> List.assoc_opt key
  |> Option.map (fun (state : Server_seed.flag_state) -> state.enabled)
  |> Option.value ~default:false

(* experimental.subagent_depth from the last config document
   that sets it (same read as media_setting); the error wording
   has always told users to raise it, so honor it everywhere a
   depth check runs. *)
let subagent_depth_limit ctx =
  let experimental =
    List.fold_left
      (fun acc entry ->
        match entry with
        | Config_load.Document { info; _ } -> (
            match List.assoc_opt "experimental" info.Config.extra with
            | Some (Json.Object fields as value)
              when List.mem_assoc "subagent_depth" fields ->
                Some value
            | _ -> acc)
        | Config_load.Integration { info; _ } -> (
            match List.assoc_opt "experimental" info.Config.extra with
            | Some (Json.Object fields as value)
              when List.mem_assoc "subagent_depth" fields ->
                Some value
            | _ -> acc)
        | Config_load.Wellknown { info; _ } -> (
            match List.assoc_opt "experimental" info.Config.extra with
            | Some (Json.Object fields as value)
              when List.mem_assoc "subagent_depth" fields ->
                Some value
            | _ -> acc)
        | Config_load.Directory _ -> acc)
      None ctx.config_entries
  in
  Tool_task.Subagent.depth_limit_of_experimental experimental

(* True while serving: form asks wait for an external client reply
   instead of prompting/cancelling locally. *)
let form_client_attached = ref false

(* ACP elicitation hook (acp/elicitation.ts): installed by the acp
   command; form_ask routes credential-free question/websearch
   forms through elicitation/create, others cancel unshown. *)
(* ACP live child updates: installed while the ACP server serves;
   subagent start/settle report child status through it (turn.ts
   ChildUpdate). Root is the parent session for a direct child. *)
let acp_child_sink :
    (root_session_id:string ->
     Acp.child_session ->
     Acp.child_event ->
     unit)
    option
    ref =
  ref None

(* translate.ts childCreated: depth is parent depth + 1 (root
   children are 1), title is the session title, root is the
   topmost ancestor. *)
let acp_child_of ctx (session : Session.t) =
  match session.parentID with
  | None -> None
  | Some parent_id ->
      let rec walk depth seen id =
        if List.mem id seen then (depth, id)
        else
          match Session_store.get ctx.store id with
          | Some parent -> (
              match parent.Session.parentID with
              | Some grandparent -> walk (depth + 1) (id :: seen) grandparent
              | None -> (depth, id))
          | None -> (depth, id)
      in
      let depth, root_session_id = walk 1 [ session.id ] parent_id in
      Some
        ( root_session_id,
          {
            Acp.child_id = session.id;
            parent_id;
            depth;
            child_title = session.title;
          } )

let acp_child_status ctx ~child_id status error =
  match (!acp_child_sink, Session_store.get ctx.store child_id) with
  | Some sink, Some session -> (
      match acp_child_of ctx session with
      | Some (root_session_id, child) ->
          sink ~root_session_id child (Acp.Child_status { status; error })
      | None -> ())
  | _ -> ()

(* Child internal updates (translate.ts route): installed by the
   acp command; a child session's stream_turn emits through its
   own translator so text/tool updates project as child updates
   instead of merging into the parent turn. *)
let acp_child_emit_hook :
    (root_session_id:string ->
     Acp.child_session ->
     cwd:string ->
     (Turn.event -> unit) option)
    option
    ref =
  ref None

let acp_elicit_hook :
    (session_id:string ->
     title:string ->
     metadata:Json.t ->
     fields:Json.t list ->
     (string * Json.t) list option)
    option
    ref =
  ref None

(* Background consumer seams (acp/turn.ts handoff): a turn woken
   by a background-result notice while the ACP server serves
   streams to the client and asks through it, instead of the
   serve publisher / wait_reply registry. *)
let acp_wake_emit_hook :
    (session_id:string -> cwd:string -> (Turn.event -> unit) option) option ref
    =
  ref None

let acp_ask_hook :
    (Permission.request -> Permission.reply * string option) option ref =
  ref None

(* ACP goal changed -> session_info_update _meta opencode/goal *)
let acp_goal_hook :
    (session_id:string -> Goal.state option -> unit) option ref =
  ref None

(* ACP slash command execution (turn.ts submit -> session.command):
   execute_server_command is defined with the serve section below;
   filled at module load. Returns Error message on failure. *)
let acp_command_hook :
    (context ->
     directory:string ->
     session_id:string ->
     name:string ->
     text:string ->
     (bool, string) result)
    option
    ref =
  ref None

(* TUI typed server command (prompt/index.tsx session.command):
   execute_server_command is defined with the serve section
   below; filled at module load. [None] = not a server command
   (typed text is an ordinary prompt); [Some (Ok text)] = the
   prompt text the command admits, [Ok None] = admitted
   elsewhere (subagent command). *)
let tui_server_command_hook :
    (context ->
     directory:string ->
     mcp_registry:Mcp_wiring.t ->
     session_id:string ->
     name:string ->
     args:string ->
     (string option, string) result option)
    option
    ref =
  ref None

(* run (noninteractive.ts): forms are never shown on a TTY; a
   question cancels with feedback, any other input request cancels
   and fails the run. Set for the duration of [run]. *)
let noninteractive_forms = ref false

let question_cancelled_feedback =
  "This non-interactive run cannot ask the user questions, so the question \
   was cancelled. Continue without an answer; make reasonable assumptions \
   and state them."

type form_field = {
  key : string;
  title : string option;
  description : string option;
  type_ : string;
  required : bool;
  custom : bool;
  default : string option;
  options : (string * string * string option) list;
}

let form_field_json field =
  Json.Object
    ([
       ("key", Json.String field.key);
       ("type", Json.String field.type_);
       ("required", Json.Bool field.required);
       ("custom", Json.Bool field.custom);
     ]
    @ (match field.title with
      | Some title -> [ ("title", Json.String title) ]
      | None -> [])
    @ (match field.description with
      | Some description -> [ ("description", Json.String description) ]
      | None -> [])
    @ (match field.default with
      | Some default -> [ ("default", Json.String default) ]
      | None -> [])
    @
    if field.options = [] then []
    else
      [
        ( "options",
          Json.Array
            (List.map
               (fun (value, label, description) ->
                 Json.Object
                   ([
                      ("value", Json.String value);
                      ("label", Json.String label);
                    ]
                   @
                   match description with
                   | Some description ->
                       [ ("description", Json.String description) ]
                   | None -> []))
               field.options) );
      ])

type form_outcome =
  | Form_answered of (string * Json.t) list
  | Form_cancelled of string option

let read_terminal_line () =
  try
    match input_line stdin with
    | line -> Some line
    | exception End_of_file -> None
  with _ -> None

(* Terminal form UI: numbered options, free text when custom,
   comma-separated numbers for multiselect, EOF cancels. *)
let terminal_form ~title fields =
  Printf.printf "%s\n%!" title;
  let rec go acc = function
    | [] -> Form_answered (List.rev acc)
    | field :: rest ->
        (match field.title with
        | Some title -> Printf.printf "%s\n%!" title
        | None -> ());
        (match field.description with
        | Some description -> Printf.printf "%s\n%!" description
        | None -> ());
        List.iteri
          (fun index (_, label, description) ->
            Printf.printf "  %d. %s%s\n%!" (index + 1) label
              (match description with
              | Some description -> " - " ^ description
              | None -> ""))
          field.options;
        if field.custom && field.options <> [] then
          Printf.printf "  Type your own answer\n%!";
        Printf.printf "> %!";
        (match read_terminal_line () with
        | None -> Form_cancelled None
        | Some line ->
            let line = String.trim line in
            let pick text =
              match int_of_string_opt text with
              | Some number
                when number >= 1 && number <= List.length field.options ->
                  let value, _, _ = List.nth field.options (number - 1) in
                  Some value
              | _ -> None
            in
            let answer =
              if field.type_ = "multiselect" then
                let values =
                  String.split_on_char ',' line
                  |> List.filter_map (fun part ->
                         let part = String.trim part in
                         match pick part with
                         | Some value -> Some value
                         | None -> if part = "" then None else Some part)
                in
                Json.Array (List.map (fun value -> Json.String value) values)
              else
                match pick line with
                | Some value -> Json.String value
                | None ->
                    if line = "" then
                      Json.String (Option.value field.default ~default:"")
                    else Json.String line
            in
            go ((field.key, answer) :: acc) rest)
  in
  go [] fields

(* Form.ask: register the form in the deep state (clients list /
   reply / cancel it through the server routes), then settle by
   surface. [timeout_ms] bounds the external wait (websearch
   provider selection: 1 minute). *)
let form_ask ctx ~session_id ~title ~metadata ~fields ?timeout_ms
    ?cancel_message () =
  let entry =
    Session_deep.form_create ctx.deep ~id:None ~session_id ~title
      ~metadata:(Some metadata)
      ~fields:(List.map form_field_json fields)
  in
  match entry with
  | Error _ -> Form_cancelled cancel_message
  | Ok entry ->
      let settle outcome =
        (match outcome with
        | Form_answered answer ->
            ignore
              (Session_deep.form_reply ctx.deep ~id:entry.form_id ~answer)
        | Form_cancelled message ->
            ignore
              (Session_deep.form_cancel ctx.deep ~id:entry.form_id ~message));
        outcome
      in
      if !noninteractive_forms then
        settle
          (Form_cancelled
             (match Json.find "kind" metadata with
              | Some (Json.String "question") ->
                  Some question_cancelled_feedback
              | _ -> cancel_message))
      else
      match !acp_elicit_hook with
      | Some elicit -> (
          match
            elicit ~session_id ~title ~metadata
              ~fields:(List.map form_field_json fields)
          with
          | Some answer -> settle (Form_answered answer)
          | None ->
              settle
                (Form_cancelled
                   (match Json.find "kind" metadata with
                   | Some (Json.String "question") ->
                       Some Form_elicitation.unshown_question_message
                   | _ -> cancel_message)))
      | None -> (
          (* Attached TUI presenter (FormPrompt): the form renders
             as a dialog over the session. Without it the cooked
             terminal prompt below deadlocks against notty raw
             input, which is how websearch provider selection and
             question forms hung with no dialog shown. *)
          match
            Form_present.present ~session_id:(Some session_id) ~title
              ~fields:
                (List.map
                   (fun (field : form_field) ->
                     {
                       Form_present.key = field.key;
                       title = field.title;
                       description = field.description;
                       type_ = field.type_;
                       required = field.required;
                       custom = field.custom;
                       default = field.default;
                       options = field.options;
                     })
                   fields)
              ~timeout_ms
          with
          | Some (Form_present.Answered answer) ->
              settle (Form_answered answer)
          | Some Form_present.Cancelled ->
              (* form.tsx esc: cancel without message -> dismissal
                 interrupts (question.ts CancelledError), not the
                 non-interactive feedback *) 
              settle (Form_cancelled None)
          | None ->
      if !form_client_attached then
        let deadline =
          Option.map
            (fun ms -> Unix.gettimeofday () +. (float_of_int ms /. 1000.))
            timeout_ms
        in
        let rec poll () =
          match Session_deep.form_get ctx.deep entry.form_id with
          | Some current -> (
              match Json.find "status" current.state with
              | Some (Json.String "answered") -> (
                  match Json.find "answer" current.state with
                  | Some (Json.Object answer) -> Form_answered answer
                  | _ -> Form_answered [])
              | Some (Json.String "cancelled") ->
                  Form_cancelled
                    (match Json.find "message" current.state with
                    | Some (Json.String message) -> Some message
                    | _ -> cancel_message)
              | _ ->
                  if
                    match deadline with
                    | Some deadline -> Unix.gettimeofday () >= deadline
                    | None -> false
                  then settle (Form_cancelled cancel_message)
                  else (
                    Thread.delay 0.05;
                    poll ()))
          | None -> Form_cancelled cancel_message
        in
        poll ()
      else if Unix.isatty Unix.stdin && Unix.isatty Unix.stdout then
        settle (terminal_form ~title fields)
      else settle (Form_cancelled cancel_message))

let question_ask_of ctx =
  fun (request : Tool_task.Question.form_request) ->
    let fields =
      List.map
        (fun (field : Tool_task.Question.field) ->
          {
            key = field.key;
            title = Some field.title;
            description = Some field.description;
            type_ = field.type_;
            (* question.ts toField: not required, may submit unanswered *)
            required = false;
            custom = field.custom;
            default = None;
            options =
              List.map
                (fun (value, label, description) ->
                  (value, label, Some description))
                field.options;
          })
        request.fields
    in
    match
      form_ask ctx ~session_id:request.session_id ~title:request.title
        ~metadata:request.metadata ~fields
        ~cancel_message:question_cancelled_feedback ()
    with
    | Form_cancelled message -> Tool_task.Question.Cancelled message
    | Form_answered answer ->
        Tool_task.Question.Answered
          (List.map
             (fun (key, value) ->
               ( key,
                 match value with
                 | Json.Array values ->
                     Tool_task.Question.Multiple
                       (List.filter_map Json.as_string values)
                 | Json.String value -> Tool_task.Question.Single value
                 | other ->
                     Tool_task.Question.Single (Json.to_string other) ))
             answer)

(* ---------- subagent child sessions ---------- *)

(* Running/finished subagent children started by the subagent tool
   in this process: child id -> (parent id, agent, description,
   started ms, state). State: running | completed | error |
   cancelled, with the report body once settled. *)
type subagent_job = {
  parent_id : string;
  agent : string;
  description : string;
  started_ms : int;
  mutable status : string;
  mutable completed_ms : int option;
  mutable body : string option;
  mutable claimed : bool;
}

let subagent_jobs : (string, subagent_job) Hashtbl.t = Hashtbl.create 16
let subagent_jobs_mutex = Mutex.create ()

let with_subagent_jobs f =
  Mutex.lock subagent_jobs_mutex;
  let result = try f () with exn -> Mutex.unlock subagent_jobs_mutex; raise exn in
  Mutex.unlock subagent_jobs_mutex;
  result

(* schema/job.ts Subagent + job.ts Event.Updated: title is the
   description (tool/plugin/subagent.ts). The host installs the
   SSE publisher where serve_event_producer is defined. *)
let subagent_job_json child_id job =
  Json.Object
    [
      ("kind", Json.String "subagent");
      ("id", Json.String child_id);
      ("sessionID", Json.String job.parent_id);
      ("status", Json.String job.status);
      ("title", Json.String job.description);
      ( "time",
        Json.Object
          ([
             ("started", Json.Number (string_of_int job.started_ms));
           ]
          @
          match job.completed_ms with
          | Some at -> [ ("completed", Json.Number (string_of_int at)) ]
          | None -> []) );
      ("childSessionID", Json.String child_id);
      ("agent", Json.String job.agent);
      ("description", Json.String job.description);
    ]

let subagent_updated_hook : (Json.t -> unit) option ref = ref None

let notify_subagent_updated child_id job =
  Option.iter
    (fun hook -> try hook (subagent_job_json child_id job) with _ -> ())
    !subagent_updated_hook

(* subagent-completion.ts text(): last assistant message only,
   text parts joined with a blank line, empty parts dropped *)
let last_assistant_text (session : Session.t) =
  Session.history session
  |> List.rev
  |> List.find_map (function
       | Message.Assistant message ->
           let texts =
             List.filter_map
               (function
                 | Message.Text { text; _ } when text <> "" -> Some text
                 | _ -> None)
               message.content
           in
           Some
             (match texts with
             | [] -> "Subagent completed without a text response."
             | _ -> String.concat "\n\n" texts)
       | _ -> None)

(* Wake an idle session after a background notice lands in its
   inbox (filled where wake_session is defined). *)
let notice_wake_hook : (context -> string -> unit) option ref = ref None


let wake_for_notice ctx session_id =
  (* synthetic.ts: admit + unconditional wake; an active drain
     coalesces into pendingWake and a successor drain runs after
     settle, so a notice landing in the final step is not lost. *)
  Option.iter (fun wake -> wake ctx session_id) !notice_wake_hook

(* background-result notice for a settled subagent
   (subagent-completion.ts deliver): admitted into the parent
   inbox (synthetic, steer) unless claimed. *)
let deliver_subagent_notice ctx job child_id =
  let state =
    match job.status with
    | "error" -> "error"
    | "cancelled" -> "cancelled"
    | _ -> "completed"
  in
  let body =
    Option.value job.body
      ~default:
        (match state with
        | "error" -> "Subagent failed"
        | "cancelled" -> "Subagent cancelled"
        | _ -> "Subagent completed without a text response.")
  in
  let text =
    Printf.sprintf
      "<background-result kind=\"subagent\" sessionID=\"%s\" state=\"%s\" description=\"%s\">\n%s\n</background-result>"
      child_id state job.description body
  in
  ignore
    (Session_deep.admit ctx.deep ~session_id:job.parent_id
       ~id:("msg_" ^ Message.Identifier.ascending ())
       ~kind:"synthetic"
       ~payload:
         (Json.Object
            [
              ("text", Json.String text);
              ("description", Json.String job.description);
              ( "metadata",
                Json.Object
                  [
                    ("source", Json.String "subagent");
                    ("childID", Json.String child_id);
                    ("agent", Json.String job.agent);
                    ("state", Json.String state);
                  ] );
            ])
       ~delivery:"steer" ~admitted_after:0);
  wake_for_notice ctx job.parent_id

(* permission.assert for the subagent tool (tool/plugin/subagent.ts):
   action "subagent", resources [agent.id], save [agent.id]. Ask
   goes to the surface permission footer (TUI popup / serve pending
   / noninteractive reply), Always persists via on_save; only deny
   and reject settle as "Subagent denied: <id>" in the leaf. *)
let authorize_subagent ~policy ?(managed = []) ?managed_fn ~session_id ?scope
    ?tool_input
    ?(ask =
      fun request -> Permission.noninteractive_reply ~auto:false request)
    ?(saved = ref []) ?(on_save = fun _ _ -> ())
    (request : Tool_task.permission_request) =
  let permission_request =
    Permission.make_request ~session_id ~action:request.action
      ~resources:request.resources ?save:request.save ?scope
      ~tool_name:"subagent" ?tool_input ()
  in
  match Permission.decide ~managed:(match managed_fn with Some fn -> fn () | None -> managed) ~policy ~saved:!saved permission_request with
  | Permission.Allowed -> true
  | Permission.Denied blocked -> raise (Tool_loop.Blocked_call blocked)
  | Permission.Asking permission_request -> (
      match ask permission_request with
      | Permission.Once, _ -> true
      | Permission.Always, _ ->
          (match permission_request.save with
           | Some resources ->
               List.iter
                 (fun resource ->
                   if not (List.mem (permission_request.action, resource) !saved)
                   then begin
                     saved := !saved @ [ (permission_request.action, resource) ];
                     on_save permission_request.action resource
                   end)
                 resources
           | None -> ());
          true
      | Permission.Reject, Some feedback ->
          raise (Tool_loop.Corrected_call feedback)
      | Permission.Reject, None -> raise Tool_loop.Declined_call)

let subagent_handler_of ctx ~session ~agent ~emit ~run_child ?ask ?saved
    ?on_save () =
  fun (input, progress) ->
    let json = Tool_loop.json_of_message input in
    match Tool_task.Subagent.validate json with
    | Error issues ->
        Error
          (Tool_loop.host_failure
             (Tool_loop.invalid_arguments "subagent" issues input))
    | Ok tool_input ->
        let policy = policy_of agent session in
        let authorize =
          authorize_subagent ~policy
            ~managed_fn:(fun () ->
          Managed_policy.statements_of_entries ctx.config_entries)
            ~session_id:session.Session.id
            ~scope:(project_id_of (session_directory session))
            ~tool_input:input ?ask ?saved ?on_save
        in
        let wait =
          flag_of ctx "full_codemode" && flag_of ctx "codemode_wait"
          && not (flag_of ctx "subagent_join")
        in
        let join = flag_of ctx "subagent_join" in
        let is_running child_id =
          with_subagent_jobs (fun () ->
              match Hashtbl.find_opt subagent_jobs child_id with
              | Some job -> job.status = "running"
              | None -> false)
        in
        let start_job (recovery : Tool_task.Subagent.recovery) =
          (* Follow-up to a running child: the prompt is already
             appended to the child and its active drain reloads
             history each step (and re-runs on a trailing prompt
             below). Starting a second job/thread would coalesce
             to an instant Ok and misreport completion with the
             previous answer. *)
          let already_running =
            with_subagent_jobs (fun () ->
                match
                  Hashtbl.find_opt subagent_jobs
                    recovery.child_session_id
                with
                | Some job -> job.status = "running"
                | None -> false)
          in
          if already_running then ()
          else
          let job =
            {
              parent_id = recovery.parent_session_id;
              agent = recovery.agent;
              description = recovery.description;
              started_ms = int_of_float (Unix.gettimeofday () *. 1000.);
              status = "running";
              completed_ms = None;
              body = None;
              claimed = false;
            }
          in
          with_subagent_jobs (fun () ->
              Hashtbl.replace subagent_jobs recovery.child_session_id job);
          notify_subagent_updated recovery.child_session_id job;
          acp_child_status ctx ~child_id:recovery.child_session_id
            "created" None;
          acp_child_status ctx ~child_id:recovery.child_session_id
            "running" None;
          let _thread =
            Thread.create
              (fun () ->
                let rec run_until_settled () =
                  match
                    Session_store.get ctx.store recovery.child_session_id
                  with
                  | None -> Error "Subagent session not found"
                  | Some child -> (
                      match run_child child with
                      | Error _ as error -> error
                      | Ok () ->
                          (* A follow-up admitted after the final
                             step leaves a trailing user/synthetic
                             prompt: run another round instead of
                             reporting completion without it. *)
                          let trailing =
                            match List.rev (Session.history child) with
                            | (Message.User _ | Message.Synthetic _)
                              :: _ ->
                                true
                            | _ -> false
                          in
                          let cancelled =
                            with_subagent_jobs (fun () ->
                                job.status = "cancelled")
                          in
                          if trailing && not cancelled then
                            run_until_settled ()
                          else Ok ())
                in
                let outcome = run_until_settled () in
                let deliver =
                  with_subagent_jobs (fun () ->
                      if job.status = "cancelled" then false
                      else (
                        job.status <-
                          (match outcome with
                          | Ok () -> "completed"
                          | Error _ -> "error");
                        job.completed_ms <-
                          Some (int_of_float (Unix.gettimeofday () *. 1000.));
                        job.body <-
                          (match outcome with
                          | Error message -> Some message
                          | Ok () -> (
                              match
                                Session_store.get ctx.store
                                  recovery.child_session_id
                              with
                              | Some child -> last_assistant_text child
                              | None -> None));
                        not job.claimed))
                in
                if job.status <> "cancelled" then
                  notify_subagent_updated recovery.child_session_id job;
                acp_child_status ctx
                  ~child_id:recovery.child_session_id
                  (match outcome with
                   | Ok () -> "completed"
                   | Error _ -> "failed")
                  (match outcome with
                   | Ok () -> None
                   | Error message -> Some ("unknown", message));
                (match
                   Session_store.get ctx.store recovery.child_session_id
                 with
                | Some child -> persist_session ctx child
                | None -> ());
                if deliver then
                  deliver_subagent_notice ctx job recovery.child_session_id)
              ()
          in
          ()
        in
        (match
           Tool_task.Subagent.execute_typed ~store:ctx.store
             ~agents:ctx.agents ~authorize
             ~parent_session_id:session.Session.id
             ~depth_limit:(subagent_depth_limit ctx) ~wait ~join
             ~resolve_model:(fun input ->
               Result.map Tool_task.Subagent.model_ref_of_agent
                 (Models_catalog.resolve_ref ctx.catalog input))
             ~is_running
             ~on_progress:(fun child_id ->
               progress
                 [
                   ("sessionID", Message.String child_id);
                   ("status", Message.String "running");
                 ])
             ~start_job tool_input
         with
        | Error failure ->
            Error
              (Tool_loop.host_failure ~type_:failure.type_ failure.message)
        | Ok result ->
            ignore emit;
            (match
               Session_store.get ctx.store result.output.session_id
             with
            | Some child -> persist_session ctx child
            | None -> ());
            Ok
              ( result.content,
                Some
                  (Message.Object
                     [
                       ("sessionID", Message.String result.output.session_id);
                       ("status", Message.String result.output.status);
                       ("output", Message.String result.output.output);
                     ]),
                Some
                  [
                    ("sessionID", Message.String result.output.session_id);
                    ("status", Message.String result.output.status);
                  ] ))

(* ---------- websearch ---------- *)

let websearch_transport ~url ~accept ~headers ~body =
  let headers =
    ("Accept", accept) :: ("Content-Type", "application/json") :: headers
  in
  let body_text = Json.to_string body in
  let curl_argv config =
    [
      "curl"; "-sS"; "-i"; "--max-time"; "25"; "-K"; config; "-X"; "POST";
      "--data-binary"; "@-"; url;
    ]
  in
  match
    Http_engine.request ~method_:"POST" ~url ~headers
      ~body:(Some body_text) ~redirects:0 ~curl_argv
      ~deadline:(Unix.gettimeofday () +. 25.0)
      ()
  with
  | Error message ->
      raise (Unix.Unix_error (Unix.ENOENT, "create_process", message))
  | Ok collected ->
      let output = collected.raw in
      let errors = collected.stderr in
      let status = collected.status in
  match status with
  | Unix.WEXITED 0 ->
      (* Skip intermediate header blocks (proxy CONNECT). *)
      let rec split_headers text =
        match String.index_opt text '\n' with
        | None -> (0, [], text)
        | Some _ -> (
            let separator =
              let rec find i =
                if i + 3 >= String.length text then None
                else if String.sub text i 4 = "\r\n\r\n" then Some (i, 4)
                else if String.sub text i 2 = "\n\n" then Some (i, 2)
                else find (i + 1)
              in
              find 0
            in
            match separator with
            | None -> (0, [], text)
            | Some (index, width) ->
                let block = String.sub text 0 index in
                let rest =
                  String.sub text (index + width)
                    (String.length text - index - width)
                in
                let lines =
                  String.split_on_char '\n' block
                  |> List.map String.trim
                  |> List.filter (fun line -> line <> "")
                in
                (match lines with
                | status_line :: header_lines ->
                    let code =
                      match String.split_on_char ' ' status_line with
                      | _ :: code :: _ ->
                          Option.value (int_of_string_opt code) ~default:0
                      | _ -> 0
                    in
                    if code >= 100 && code < 200 then split_headers rest
                    else
                      let headers =
                        List.filter_map
                          (fun line ->
                            match String.index_opt line ':' with
                            | Some colon ->
                                Some
                                  ( String.trim
                                      (String.sub line 0 colon),
                                    String.trim
                                      (String.sub line (colon + 1)
                                         (String.length line - colon - 1)) )
                            | None -> None)
                          header_lines
                      in
                      (code, headers, rest)
                | [] -> (0, [], rest)))
      in
      Ok (split_headers output)
  | Unix.WEXITED code ->
      Error
        (Printf.sprintf "Web search request failed (curl exit %d)%s" code
           (if String.trim errors = "" then ""
            else ": " ^ String.trim errors))
  | _ -> Error "Web search request failed"

(* Generic method/body transport over Http_engine (Console
   artifact calls): headers on stdin/config pipe, body on stdin,
   status + body out. *)
let http_method_transport ~method_ ~url ~headers ~body =
  let body_text = Option.value body ~default:"" in
  let curl_argv config =
    [
      "curl"; "-sS"; "-i"; "--max-time"; "25"; "-K"; config; "-X"; method_;
      "--data-binary"; "@-"; url;
    ]
  in
  match
    Http_engine.request ~method_ ~url ~headers ~body:(Some body_text)
      ~redirects:0 ~curl_argv
      ~deadline:(Unix.gettimeofday () +. 25.0)
      ()
  with
  | Error message -> Error message
  | Ok collected ->
      let output = collected.raw in
      let status = collected.status in
      (match status with
      | Unix.WEXITED 0 ->
          let rec split text =
            let separator =
              let rec find i =
                if i + 3 >= String.length text then None
                else if String.sub text i 4 = "\r\n\r\n" then Some (i, 4)
                else if String.sub text i 2 = "\n\n" then Some (i, 2)
                else find (i + 1)
              in
              find 0
            in
            match separator with
            | None -> (0, text)
            | Some (index, width) ->
                let block = String.sub text 0 index in
                let rest =
                  String.sub text (index + width)
                    (String.length text - index - width)
                in
                let code =
                  match String.split_on_char ' ' block with
                  | _ :: code :: _ ->
                      Option.value (int_of_string_opt (String.trim code))
                        ~default:0
                  | _ -> 0
                in
                if code >= 100 && code < 200 then split rest
                else (code, rest)
          in
          Ok (split output)
      | Unix.WEXITED code ->
          Error (Printf.sprintf "Console request failed (curl exit %d)" code)
      | _ -> Error "Console request failed")

let websearch_service ctx =
  let configured =
    match List.assoc_opt "websearch" ctx.config.Config.extra with
    | Some value -> Tool_hooks.Websearch.selection_of_config value
    | None -> None
  in
  let db = Option.map Store_wiring.db ctx.wired in
  let kv_get () =
    match db with
    | Some db -> Kv.get db Tool_hooks.Websearch.provider_key
    | None -> None
  in
  let kv_set value =
    match db with
    | Some db -> Kv.set db Tool_hooks.Websearch.provider_key value
    | None -> ()
  in
  let kv_remove () =
    match db with
    | Some db -> Kv.remove db Tool_hooks.Websearch.provider_key
    | None -> ()
  in
  (* Integration connection resolution: the active credential
     (key/OAuth/external), else the provider's env key method. *)
  let credential (provider : Tool_hooks.Websearch.provider) =
    match Credential.active_entry ctx.credentials provider.id with
    | Some entry -> Some entry.Credential.value
    | None ->
        Option.map
          (fun key -> Credential.Key { key; metadata = None })
          (Sys.getenv_opt provider.env)
  in
  (* Hosted OpenCode Web Search is offered only while the Console
     config selects it and a Console connection is active
     (plugin/provider/opencode.ts); the merged config selection and
     an active non-external opencode credential are that signal
     here. *)
  let hosted =
    configured = Some (Tool_hooks.Websearch.Provider "opencode")
    &&
    match Credential.active_entry ctx.credentials "opencode" with
    | Some { Credential.value = Credential.External _; _ } -> false
    | Some _ -> true
    | None -> Sys.getenv_opt "OPENCODE_API_KEY" <> None
  in
  let providers =
    let all =
      if hosted then
        Tool_hooks.Websearch.providers
        @ [ Tool_hooks.Websearch.hosted_provider ]
      else Tool_hooks.Websearch.providers
    in
    (* config/plugin/policy.ts: websearch.use / integration.use deny
       removes the provider (every builtin shares its integration). *)
    let statements = Managed_policy.statements_of_entries ctx.config_entries in
    List.filter
      (fun (provider : Tool_hooks.Websearch.provider) ->
        not (Managed_policy.denied statements "websearch.use" provider.id)
        && not
             (Managed_policy.integration_denied statements ctx.credentials
                provider.id))
      all
  in
  Tool_hooks.Websearch.make_service ~configured ~kv_get ~kv_set ~kv_remove
    ~providers
    ~execute:(fun provider ~query ->
      Tool_hooks.Websearch.execute_provider_credential websearch_transport
        ~user_agent:
          (Printf.sprintf "opencode/%s/%s/cli" app_channel version)
        ~credential:(credential provider) provider ~query)
    ()

let websearch_services : (context * Tool_hooks.Websearch.service) list ref =
  ref []

let websearch_service_of ctx =
  match
    List.find_map
      (fun (cached, service) -> if cached == ctx then Some service else None)
      !websearch_services
  with
  | Some service -> service
  | None ->
      let service = websearch_service ctx in
      websearch_services := (ctx, service) :: !websearch_services;
      service

let websearch_available ctx =
  Tool_hooks.Websearch.available (websearch_service_of ctx)

(* Provider selection consent (websearch.ts plugin): allow via the
   listed providers / choose another / disable. Serialized on one
   lock; inside it the stored selection is re-checked, so a call
   that waited behind another consent neither asks again nor
   persists "random" over the choice just made. The whole flow,
   lock wait included, caps at 1 minute. *)
let websearch_consent_lock = Mutex.create ()

let websearch_select_provider ctx ~session_id =
  let deadline = Unix.gettimeofday () +. 60. in
  let remaining_ms () =
    max 0 (int_of_float ((deadline -. Unix.gettimeofday ()) *. 1000.))
  in
  let rec acquire () =
    if Mutex.try_lock websearch_consent_lock then true
    else if Unix.gettimeofday () >= deadline then false
    else (
      Thread.delay 0.01;
      acquire ())
  in
  if not (acquire ()) then Ok Tool_web.Websearch.Cancelled
  else
    Fun.protect
      ~finally:(fun () -> Mutex.unlock websearch_consent_lock)
      (fun () ->
        let service = websearch_service_of ctx in
        match Tool_hooks.Websearch.default_provider service with
        | Ok (Some _) -> Ok Tool_web.Websearch.Already_selected
        | Error _ -> Ok Tool_web.Websearch.Already_selected
        | Ok None -> (
            let providers =
              Tool_hooks.Websearch.sort_providers service.providers
            in
            match providers with
            | [] -> Error "Unable to search the web"
            | _first :: _ -> (
                let fields =
                  [
                    {
                      key = "choice";
                      title = None;
                      description =
                        Some
                          "Allow OpenCode to search the web for up-to-date \
                           information?";
                      type_ = "string";
                      required = true;
                      custom = false;
                      default = None;
                      options =
                        [
                          ( "allow",
                            "Allow search via "
                            ^ String.concat ", "
                                (List.map
                                   (fun (p : Tool_hooks.Websearch.provider) ->
                                     p.name)
                                   providers),
                            None );
                          ("choose", "Choose another provider", None);
                          ("disable", "Disable web search", None);
                        ];
                    };
                  ]
                in
                match
                  form_ask ctx ~session_id ~title:"Web Search"
                    ~metadata:
                      (Json.Object
                         [ ("kind", Json.String "websearch.provider") ])
                    ~fields ~timeout_ms:(remaining_ms ()) ()
                with
                | Form_cancelled _ -> Ok Tool_web.Websearch.Cancelled
                | Form_answered answer -> (
                    match List.assoc_opt "choice" answer with
                    | Some (Json.String "disable") ->
                        Ok Tool_web.Websearch.Disable
                    | Some (Json.String "choose") -> (
                        let fields =
                          [
                            {
                              key = "provider";
                              title = None;
                              description =
                                Some "Choose a provider for web search.";
                              type_ = "string";
                              required = true;
                              custom = false;
                              default = None;
                              options =
                                List.map
                                  (fun (p : Tool_hooks.Websearch.provider) ->
                                    (p.id, p.name, None))
                                  providers;
                            };
                          ]
                        in
                        match
                          form_ask ctx ~session_id
                            ~title:"Choose a web search provider"
                            ~metadata:
                              (Json.Object
                                 [ ("kind", Json.String "websearch.provider") ])
                            ~fields ~timeout_ms:(remaining_ms ()) ()
                        with
                        | Form_cancelled _ -> Ok Tool_web.Websearch.Cancelled
                        | Form_answered answer -> (
                            match List.assoc_opt "provider" answer with
                            | Some (Json.String id)
                              when List.exists
                                     (fun (p : Tool_hooks.Websearch.provider) ->
                                       p.id = id)
                                     providers ->
                                Ok (Tool_web.Websearch.Provider id)
                            | _ -> Error "Unable to search the web"))
                    | _ -> Ok Tool_web.Websearch.Random))))

let websearch_handler_of ctx ~session ~agent =
  fun (input, progress) ->
    let query =
      match input with
      | Message.Object fields -> (
          match List.assoc_opt "query" fields with
          | Some (Message.String query) -> query
          | _ -> "")
      | _ -> ""
    in
    let policy = policy_of agent session in
    let authorize (request : Tool_web.permission_request) =
      if
        (Permission.evaluate policy request.action (List.hd request.resources))
          .effect
        = Permission.Deny
      then Error ("Permission denied: " ^ request.action)
      else Ok ()
    in
    let service = websearch_service_of ctx in
    let search ?provider_id ~query () =
      Tool_hooks.Websearch.query service ?provider_id
        ~session_id:session.Session.id
        ~on_provider:(fun provider_id ->
          progress [ ("provider", Message.String provider_id) ])
        ~query ()
    in
    let select_provider () =
      websearch_select_provider ctx ~session_id:session.Session.id
    in
    let persist_selection selection =
      Tool_hooks.Websearch.select service
        (match selection with
        | Tool_web.Websearch.Random -> Tool_hooks.Websearch.Random
        | Tool_web.Websearch.Provider id ->
            Tool_hooks.Websearch.Provider id
        | Tool_web.Websearch.Disable -> Tool_hooks.Websearch.Disabled
        | Tool_web.Websearch.Cancelled | Tool_web.Websearch.Already_selected ->
            Tool_hooks.Websearch.Random)
    in
    match
      Tool_web.Websearch.execute_full ~authorize ~search ~select_provider
        ~persist_selection { Tool_web.Websearch.query }
    with
    | Error failure ->
        Error
          (Tool_loop.host_failure ~type_:failure.type_
             ?metadata:
               (Option.map
                  (fun provider -> [ ("provider", Message.String provider) ])
                  failure.provider)
             failure.message)
    | Ok result ->
        Ok
          ( result.content,
            Some
              (Message.Array
                 (List.map
                    (fun (hit : Tool_web.Websearch.search_result) ->
                      Message.Object
                        ([ ("url", Message.String hit.url) ]
                        @ (match hit.title with
                          | Some title -> [ ("title", Message.String title) ]
                          | None -> [])
                        @ (match hit.content with
                          | Some content ->
                              [ ("content", Message.String content) ]
                          | None -> [])
                        @
                        match hit.published with
                        | Some published ->
                            [ ("published", Message.Float published) ]
                        | None -> []))
                    result.output)),
            Some
              [ ("provider", Message.String result.metadata_provider) ] )

let skill_resolve_of ctx ~session =
  fun id ->
    match
      List.find_opt
        (fun (skill : Instructions.skill) -> skill.id = id)
        (skills_of ~directory:(session_directory session) ctx)
    with
    | Some _ as found -> Ok found
    | None -> (
        (* server:SKILL.md-uri addresses confirm through skills/get. *)
        match mcp_skill_registry () with
        | None -> Ok None
        | Some registry -> (
            match Mcp_skill.resolve registry id with
            | Error message -> Error message
            | Ok None -> Ok None
            | Ok (Some resolved) ->
                Ok
                  (List.find_opt
                     (fun (skill : Instructions.skill) ->
                       skill.id = resolved)
                     (Mcp_skill.skills registry))))

(* SessionInstructions.discover: after a successful read, nearby
   AGENTS.md/CLAUDE.md (below the cwd/location, already covered
   above it) are admitted as a durable synthetic steer with
   metadata {instruction:{paths}}, deduplicated against earlier
   synthetics in the session history.  No wake: the original
   publishes the synthetic directly, mid-turn. *)
let instruction_discover_claimed : (string, string list) Hashtbl.t =
  Hashtbl.create 16

let instruction_discover_of ctx ~session =
  fun (info : Tool_read.discover_info) ->
    let directory = session_directory session in
    let already_injected =
      Session.history session
      |> List.concat_map (fun message ->
             match message with
             | Message.Synthetic { base; _ } -> (
                 match base.Message.metadata with
                 | Some metadata -> (
                     match List.assoc_opt "instruction" metadata with
                     | Some (Message.Object fields) -> (
                         match List.assoc_opt "paths" fields with
                         | Some (Message.Array paths) ->
                             List.filter_map
                               (function
                                 | Message.String path -> Some path
                                 | _ -> None)
                               paths
                         | _ -> [])
                     | _ -> [])
                 | None -> [])
             | _ -> [])
    in
    (* In-flight claim: concurrent reads in one step must not
       admit the same instruction file twice before the synthetic
       lands in history. *)
    let claimed =
      Option.value
        (Hashtbl.find_opt instruction_discover_claimed session.Session.id)
        ~default:[]
    in
    let files =
      Instructions.discover_after_read ~cwd:directory ~location:directory
        ~target:info.absolute ~is_directory:info.is_directory
        ~external_:info.external_
        ~names:(Instructions.filenames ~claude:(claude_prompt_enabled ()))
        ~already_injected:(already_injected @ claimed)
    in
    if files <> [] then begin
      Hashtbl.replace instruction_discover_claimed session.Session.id
        (claimed
        @ List.map (fun (file : Instructions.file) -> file.path) files);
      let root = System_prompt.project_directory directory in
      let describe path =
        if
          String.length path > String.length root
          && String.sub path 0 (String.length root + 1) = root ^ "/"
        then
          String.sub path (String.length root + 1)
            (String.length path - String.length root - 1)
        else path
      in
      ignore
        (Session_deep.admit ctx.deep ~session_id:session.Session.id
           ~id:("msg_" ^ Message.Identifier.ascending ())
           ~kind:"synthetic"
           ~payload:
             (Json.Object
                [
                  ("text", Json.String (Instructions.render files));
                  ( "description",
                    Json.String
                      ("Loaded "
                      ^ String.concat ", "
                          (List.map
                             (fun (file : Instructions.file) ->
                               describe file.path)
                             files)) );
                  ( "metadata",
                    Json.Object
                      [
                        ( "instruction",
                          Json.Object
                            [
                              ( "paths",
                                Json.Array
                                  (List.map
                                     (fun (file : Instructions.file) ->
                                       Json.String file.path)
                                     files) );
                            ] );
                      ] );
                ])
           ~delivery:"steer" ~admitted_after:0)
    end

(* ---------- wait / cancel ---------- *)

let wait_jobs_of _ctx ~session =
  let codemode =
    Codemode_exec.job_snapshots session.Session.id
    |> List.map (fun (job : Codemode_exec.job_snapshot) ->
           Tool_hooks.Wait.job ~id:job.id ~session_id:session.Session.id
             ~kind:"codemode" ~status:job.status
             ~started_ms:(int_of_float (job.started_at *. 1000.))
             ?completed_ms:
               (Option.map
                  (fun at -> int_of_float (at *. 1000.))
                  job.completed_at)
             ())
  in
  let subagents =
    with_subagent_jobs (fun () ->
        Hashtbl.fold
          (fun child_id job acc ->
            if job.parent_id = session.Session.id then
              Tool_hooks.Wait.job ~id:child_id
                ~session_id:session.Session.id ~kind:"subagent"
                ~status:job.status ~agent:job.agent
                ~description:job.description ~started_ms:job.started_ms
                ?completed_ms:job.completed_ms ()
              :: acc
            else acc)
          subagent_jobs [])
  in
  let background =
    Background_jobs.list session.Session.id
    |> List.filter (fun (job : Background_jobs.job) ->
           job.status = Running
           || (not job.claimed && not job.quiet_cancelled))
    |> List.map (fun (job : Background_jobs.job) ->
           Tool_hooks.Wait.job ~id:job.id ~session_id:session.Session.id
             ~kind:(Background_jobs.kind_to_string job.kind)
             ~status:(Background_jobs.status_to_string job.status)
             ~command:(Option.value job.command ~default:"")
             ~path:(Option.value job.path ~default:"")
             ~started_ms:(int_of_float (job.started_at *. 1000.))
             ?completed_ms:
               (Option.map
                  (fun at -> int_of_float (at *. 1000.))
                  job.completed_at)
             ())
  in
  codemode @ subagents @ background

let wait_inbox_of ctx ~session =
  Session_deep.inbox_list ctx.deep session.Session.id
  |> List.map (fun (item : Session_deep.inbox_item) ->
         let text =
           match Json.find "text" item.payload with
           | Some (Json.String text) -> text
           | _ -> ""
         in
         let metadata =
           match Json.find "metadata" item.payload with
           | Some (Json.Object fields) -> fields
           | _ -> []
         in
         {
           Tool_hooks.Wait.id = item.id;
           kind = item.kind;
           delivery = item.delivery;
           text;
           metadata;
         })

let wait_handler_of ctx ~session =
  fun () ->
    let jobs () = wait_jobs_of ctx ~session in
    let inbox () = wait_inbox_of ctx ~session in
    let cancel_inbox inbox_id =
      match Session_deep.find_inbox ctx.deep inbox_id with
      | Some item when item.session_id = session.Session.id ->
          Session_deep.remove_inbox ctx.deep inbox_id;
          true
      | _ -> false
    in
    let collect claimable running_ids cap_ms steer_check =
      (* Job.collect: claim only jobs already finished when the
         wait ends; still-running jobs keep their completion
         notice. *)
      let deadline =
        Unix.gettimeofday () +. (float_of_int cap_ms /. 1000.)
      in
      let rec poll () =
        match steer_check () with
        | Tool_hooks.Wait.Steer _ as reason -> reason
        | _ ->
            let settled =
              List.exists
                (fun id ->
                  match Codemode_exec.job_status id with
                  | Some status -> status <> "running"
                  | None -> (
                      match Background_jobs.find session.Session.id id with
                      | Some job -> job.Background_jobs.status <> Running
                      | None ->
                      with_subagent_jobs (fun () ->
                          match Hashtbl.find_opt subagent_jobs id with
                          | Some job -> job.status <> "running"
                          | None -> false)))
                running_ids
            in
            if settled then Tool_hooks.Wait.Job_wake
            else if cap_ms <= 0 || Unix.gettimeofday () >= deadline then
              Tool_hooks.Wait.Timeout
            else (
              Thread.delay 0.05;
              poll ())
      in
      let woke_by = if cap_ms <= 0 then Tool_hooks.Wait.Timeout else poll () in
      let finished =
        (claimable
        |> List.filter_map (fun id ->
               match Background_jobs.find session.Session.id id with
               | Some job
                 when job.Background_jobs.status <> Running
                      && not job.claimed && not job.quiet_cancelled ->
                   Some
                     {
                       Tool_hooks.Wait.id = job.id;
                       status = Background_jobs.status_to_string job.status;
                       duration_ms =
                         Option.map
                           (fun at ->
                             max 0
                               (int_of_float
                                  ((at -. job.started_at) *. 1000.)))
                           job.completed_at;
                       body = Some job.body;
                       output_length = Some (String.length job.body);
                     }
               | _ -> None))
        @ (claimable
        |> List.filter_map (fun id ->
               Codemode_exec.job_snapshots session.Session.id
               |> List.find_opt (fun (job : Codemode_exec.job_snapshot) ->
                      job.id = id && job.status <> "running")
               |> Option.map (fun (job : Codemode_exec.job_snapshot) ->
                      {
                        Tool_hooks.Wait.id = job.id;
                        status = job.status;
                        duration_ms =
                          Option.map
                            (fun completed ->
                              max 0
                                (int_of_float
                                   ((completed -. job.started_at) *. 1000.)))
                            job.completed_at;
                        body = job.body;
                        output_length = None;
                      })))
      in
      List.iter
        (fun (entry : Tool_hooks.Wait.finished) ->
          ignore (Codemode_exec.claim_job entry.id);
          match Background_jobs.find session.Session.id entry.id with
          | Some job -> Background_jobs.claim job
          | None -> ())
        finished;
      (woke_by, finished)
    in
    let get id =
      List.find_opt
        (fun (job : Tool_hooks.Wait.job) -> job.id = id)
        (jobs ())
    in
    let save text =
      let paths = Global_paths.current () in
      let directory =
        Filename.concat (Filename.concat paths.data "tool-output") ""
      in
      (try Unix.mkdir (Filename.concat paths.data "tool-output") 0o700
       with _ -> ());
      let path =
        Filename.concat directory
          ("tool_" ^ Message.Identifier.ascending () ^ ".txt")
      in
      try
        let channel = open_out_bin path in
        output_string channel text;
        close_out channel;
        Some path
      with _ -> None
    in
    Ok
      (Tool_hooks.Wait.execute ~session_id:session.Session.id
         ~cap_ms:Tool_hooks.Wait.max_wait_ms
         ~now_ms:(fun () -> int_of_float (Unix.gettimeofday () *. 1000.))
         ~jobs ~inbox ~cancel_inbox ~collect ~get ~save)

let cancel_handler_of ctx ~session =
  fun ids ->
    let outcome id =
      let codemode =
        Codemode_exec.job_snapshots session.Session.id
        |> List.find_opt (fun (job : Codemode_exec.job_snapshot) ->
               job.id = id && job.status = "running")
      in
      match codemode with
      | Some _ ->
          if Codemode_exec.cancel_job id then Tool_hooks.Cancel.Cancelled
          else Tool_hooks.Cancel.Finished
      | None -> (
          match Background_jobs.cancel session.Session.id id with
          | Background_jobs.Cancelled_now -> Tool_hooks.Cancel.Cancelled
          | Background_jobs.Already_finished -> Tool_hooks.Cancel.Finished
          | Background_jobs.Missing -> (
          (* Subagent child session of the caller. *)
          match Session_store.get ctx.store id with
          | Some child when child.Session.parentID = Some session.Session.id ->
              let reported =
                wait_inbox_of ctx ~session
                |> List.exists (fun (item : Tool_hooks.Wait.inbox_item) ->
                       item.kind = "synthetic"
                       && List.assoc_opt "childID" item.metadata
                          = Some (Json.String id))
              in
              let busy =
                with_subagent_jobs (fun () ->
                    match Hashtbl.find_opt subagent_jobs id with
                    | Some job -> job.status = "running"
                    | None -> false)
                || Session_deep.is_active ctx.deep id
                || List.exists
                     (fun (job : Background_jobs.job) ->
                       job.status = Running)
                     (Background_jobs.list id)
              in
              if not busy then
                if reported then Tool_hooks.Cancel.Finished
                else Tool_hooks.Cancel.Missing
              else (
                let cancelled_job =
                  with_subagent_jobs (fun () ->
                      match Hashtbl.find_opt subagent_jobs id with
                      | Some job when job.status = "running" ->
                          job.status <- "cancelled";
                          job.completed_ms <-
                            Some
                              (int_of_float (Unix.gettimeofday () *. 1000.));
                          Some job
                      | _ -> None)
                in
                Option.iter (notify_subagent_updated id) cancelled_job;
                Background_jobs.cancel_session id;
                ignore (Session_execution.interrupt id);
                if reported then Tool_hooks.Cancel.Finished
                else Tool_hooks.Cancel.Cancelled)
          | _ -> Tool_hooks.Cancel.Missing))
    in
    Ok (Tool_hooks.Cancel.execute ~outcome ids)

(* ---------- env-secret store ---------- *)

type env_secret_row = {
  name : string;
  scope : Tool_hooks.Env_secret.scope;
  value : string;
}

let env_secret_memory : env_secret_row list ref = ref []
let env_secret_retired : (string * string) list ref = ref []

let env_secret_project_id ?session _ctx =
  project_id_of
    (match session with
     | Some session -> session_directory session
     | None -> Sys.getcwd ())


(* permission/saved.ts: always rules persist per project in the
   permission table; loaded as fallback policy each turn. *)
let permission_saved_load ctx session =
  match ctx.wired with
  | None -> []
  | Some wired -> (
      let db = Store_wiring.db wired in
      let project_id = project_id_of (session_directory session) in
      match
        Sqlite_store.query db [ "action"; "resource" ]
          (Printf.sprintf
             "FROM permission WHERE project_id = %s ORDER BY time_created ASC"
             (Sqlite_store.sql_text project_id))
      with
      | Ok rows ->
          List.filter_map
            (function
              | [ Some action; Some resource ] -> Some (action, resource)
              | _ -> None)
            rows
      | Error _ -> [])

let permission_saved_persist ctx session action resource =
  match ctx.wired with
  | None -> ()
  | Some wired ->
      let db = Store_wiring.db wired in
      let project_id = project_id_of (session_directory session) in
      let now = int_of_float (Unix.gettimeofday () *. 1000.) in
      ignore
        (Sqlite_store.exec db
           (Printf.sprintf
              "INSERT OR IGNORE INTO permission (id, project_id, action, \
               resource, time_created, time_updated) VALUES (%s, %s, %s, %s, \
               %d, %d);"
              (Sqlite_store.sql_text
                 ("psv_" ^ Message.Identifier.ascending ()))
              (Sqlite_store.sql_text project_id)
              (Sqlite_store.sql_text action)
              (Sqlite_store.sql_text resource) now now))

(* A failed read is not an empty secret list (original
   EnvSecret.list/resolve orDie on DB error): surface it instead
   of letting callers conclude no secret is stored. The message
   carries no secret value. *)
let env_secret_rows ?session ctx =
  match ctx.wired with
  | None -> !env_secret_memory
  | Some wired -> (
      let db = Store_wiring.db wired in
      let project_id = env_secret_project_id ?session ctx in
      match
        Sqlite_store.query db [ "name"; "scope"; "value" ]
          (Printf.sprintf
             "FROM env_secret WHERE scope = 'global' OR project_id = %s \
              ORDER BY name ASC, scope ASC"
             (Sqlite_store.sql_text project_id))
      with
      | Ok rows ->
          List.filter_map
            (function
              | [ Some name; Some scope; Some value ] ->
                  Option.map
                    (fun scope ->
                      { name; scope; value })
                    (Tool_hooks.Env_secret.scope_of_string scope)
              | _ -> None)
            rows
      | Error error ->
          failwith
            ("failed to read stored secrets: "
            ^ Sqlite_store.error_to_string error))

let env_secret_summaries ?session ctx =
  List.map
    (fun row ->
      { Tool_hooks.Env_secret.name = row.name; scope = row.scope })
    (env_secret_rows ?session ctx)

(* resolve: project overrides global, reserved names excluded. *)
let env_secret_resolved ?session ctx =
  if not (flag_of ctx "env_secrets") then []
  else
    let rows = env_secret_rows ?session ctx in
    let names =
      List.sort_uniq String.compare (List.map (fun row -> row.name) rows)
    in
    List.filter_map
      (fun name ->
        if List.mem name Tool_hooks.Env_secret.reserved_names then None
        else
          let effective =
            match
              List.find_opt
                (fun row ->
                  row.name = name
                  && row.scope = Tool_hooks.Env_secret.Project)
                rows
            with
            | Some _ as row -> row
            | None -> List.find_opt (fun row -> row.name = name) rows
          in
          Option.map (fun row -> (row.name, row.value)) effective)
      names

(* env-secret.ts set/remove: validation, upsert preserving
   id/time_created, retired values kept for redaction, summaries
   only out. Entry points: TUI /secret masked prompt, server
   PUT/DELETE /api/experimental/secret (server_gap). *)
let env_secret_validate name value =
  if not (Tool_hooks.Env_secret.valid_name name) then
    Error ("Invalid secret name: " ^ name)
  else if List.mem name Tool_hooks.Env_secret.reserved_names then
    Error ("Environment variable name is reserved: " ^ name)
  else if value = "" || String.contains value '\x00' then
    Error "Secret value is invalid"
  else Ok ()

let env_secret_retire name value =
  if value <> "" then
    env_secret_retired := (name, value) :: !env_secret_retired

let env_secret_set ?session ctx ~name ~scope ~value =
  match env_secret_validate name value with
  | Error _ as e -> e
  | Ok () ->
      let previous =
        List.find_opt
          (fun row -> row.name = name && row.scope = scope)
          (env_secret_rows ?session ctx)
      in
      (match previous with
       | Some row when row.value <> value -> env_secret_retire name row.value
       | _ -> ());
      (match ctx.wired with
       | None ->
           env_secret_memory :=
             { name; scope; value }
             :: List.filter
                  (fun row -> not (row.name = name && row.scope = scope))
                  !env_secret_memory;
           Ok { Tool_hooks.Env_secret.name; scope }
       | Some wired ->
           let db = Store_wiring.db wired in
           let project_id =
             match scope with
             | Tool_hooks.Env_secret.Project ->
                 Some (env_secret_project_id ?session ctx)
             | Global -> None
           in
           let scope_key =
             match project_id with
             | Some id -> "project:" ^ id
             | None -> "global"
           in
           let project_result =
             match project_id with
             | Some id ->
                 Sqlite_store.exec db
                   ("INSERT OR IGNORE INTO project (id, worktree, sandboxes, \
                     time_created, time_updated) VALUES ("
                   ^ Sqlite_store.sql_text id ^ ", "
                   ^ Sqlite_store.sql_text (Sys.getcwd ()) ^ ", '[]', "
                   ^ Int64.to_string (Message.now_ms ()) ^ ", "
                   ^ Int64.to_string (Message.now_ms ()) ^ ");")
                 |> Result.map ignore
             | None -> Ok ()
           in
           (match project_result with
            | Error error -> Error (Sqlite_store.error_to_string error)
            | Ok () ->
           let now = Int64.to_string (Message.now_ms ()) in
           let sql =
             "INSERT INTO env_secret (id, name, scope, scope_key, \
              project_id, value, time_created, time_updated) VALUES ("
             ^ String.concat ", "
                 [
                   Sqlite_store.sql_text ("sec_" ^ Message.Identifier.ascending ());
                   Sqlite_store.sql_text name;
                   Sqlite_store.sql_text
                     (Tool_hooks.Env_secret.scope_to_string scope);
                   Sqlite_store.sql_text scope_key;
                   (match project_id with
                    | Some id -> Sqlite_store.sql_text id
                    | None -> "NULL");
                   Sqlite_store.sql_text value;
                   now;
                   now;
                 ]
             ^ ") ON CONFLICT(scope_key, name) DO UPDATE SET \
                value = excluded.value, time_updated = excluded.time_updated;"
           in
            (match Sqlite_store.exec db sql with
             | Ok _ -> Ok { Tool_hooks.Env_secret.name; scope }
             | Error error -> Error (Sqlite_store.error_to_string error))))

let env_secret_remove ?session ctx ~name ~scope =
  let previous =
    List.find_opt
      (fun row -> row.name = name && row.scope = scope)
      (env_secret_rows ?session ctx)
  in
  (match previous with
   | Some row -> env_secret_retire name row.value
   | None -> ());
  match ctx.wired with
  | None ->
      env_secret_memory :=
        List.filter
          (fun row -> not (row.name = name && row.scope = scope))
          !env_secret_memory;
      Ok ()
  | Some wired ->
      let scope_key =
        match scope with
        | Tool_hooks.Env_secret.Project ->
            "project:" ^ env_secret_project_id ?session ctx
        | Global -> "global"
      in
      (match
         Sqlite_store.exec (Store_wiring.db wired)
           ("DELETE FROM env_secret WHERE scope_key = "
           ^ Sqlite_store.sql_text scope_key ^ " AND name = "
           ^ Sqlite_store.sql_text name ^ ";")
       with
       | Ok _ -> Ok ()
       | Error error -> Error (Sqlite_store.error_to_string error))

let env_secret_handler_of ctx ~session =
  fun (input : Tool_hooks.Env_secret.input) ->
    let ask (request : Tool_hooks.Env_secret.form_request) =
      let fields =
        [
          {
            key = "status";
            title = Some "Status";
            description =
              Some
                (Printf.sprintf
                   "Choose Done once %s is added in OpenCode Secrets."
                   request.name);
            type_ = "string";
            required = true;
            custom = false;
            default = None;
            options =
              [
                ("saved", "Done, it is added", None);
                ("skipped", "Not now", None);
              ];
          };
          {
            key = "scope";
            title = Some "Scope";
            description = None;
            type_ = "string";
            required = false;
            custom = false;
            default =
              Some
                (Tool_hooks.Env_secret.scope_to_string request.default_scope);
            options =
              [ ("project", "Project", None); ("global", "Global", None) ];
          };
        ]
      in
      let metadata =
        Json.Object
          ([
             ("kind", Json.String "env-secret");
             ("message", Json.String request.message);
             ("name", Json.String request.name);
           ]
          @ (match request.reason with
             | Some reason -> [ ("reason", Json.String reason) ]
             | None -> [])
          @ [
              ( "defaultScope",
                Json.String
                  (Tool_hooks.Env_secret.scope_to_string
                     request.default_scope) );
              ("projectID", Json.String (env_secret_project_id ~session ctx));
            ]
          @
          match !Tool_hooks.Env_secret.form_tool with
          | Some (message_id, id) ->
              [
                ( "tool",
                  Json.Object
                    [
                      ("messageID", Json.String message_id);
                      ("id", Json.String id);
                    ] );
              ]
          | None -> [])
      in
      match
        form_ask ctx ~session_id:session.Session.id ~title:request.title
          ~metadata ~fields ()
      with
      | Form_cancelled message -> Tool_hooks.Env_secret.Cancelled message
      | Form_answered answer ->
          let status =
            match List.assoc_opt "status" answer with
            | Some (Json.String status) -> status
            | _ -> "skipped"
          in
          let scope =
            match List.assoc_opt "scope" answer with
            | Some (Json.String scope) ->
                Tool_hooks.Env_secret.scope_of_string scope
            | _ -> None
          in
          Tool_hooks.Env_secret.Answered { status; scope }
    in
    match
      Tool_hooks.Env_secret.execute_with_metadata
        ~authorize:(fun _ -> true)
        ~list:(fun () -> env_secret_summaries ~session ctx)
        ~ask input
    with
    | Ok _ as ok -> ok
    | Error (message, metadata) ->
        Tool_hooks.Env_secret.last_error_metadata := metadata;
        Error message


(* ---------- namespace tools wiring (opencode.*/machine/
   automation) ----------

   Gates from the flag registry + config automations (plugin
   registration conditions); services are the location's session
   store/deep state, worktree wiring, catalog, server-gap
   artifact/automation/machine state and the MCP wiring. *)

let namespace_gates ctx =
  Tool_namespace_wire.gates_of ~machines:(flag_of ctx "machines")
    ~automations:(Option.value ctx.config.Config.automations ~default:true)
    ~artifacts:
      (List.mem "opencode_artifact_create"
         (gated_tools_of ctx).Flag_service.registered)
    ~session_search:(flag_of ctx "sqlite_fts")

(* Artifact provider registry (artifact.ts + opencode-artifacts.ts):
   local always, Console while an opencode credential is active
   (the x-opencode-artifacts sync signal), Console default then. *)
let rec refresh_artifact_providers ctx =
  (* artifact.reload from a JS plugin refreshes the active
     registry immediately, not only on the next explicit refresh. *)
  Plugin_wiring.on_artifact_reload (fun () ->
      ignore (refresh_artifact_providers ctx));
  let registry = Artifact_provider.create_registry () in
  let local : Artifact_provider.provider =
    {
      id = "local";
      name = "Local";
      capabilities = [ "static" ];
      audiences = [ "local" ];
      default_audience = "local";
      prompt = Artifact_provider.local_prompt;
      destination = (fun _target -> Ok "local");
      create =
        (fun input ->
          Ok
            {
              Artifact_provider.url =
                Some ("/api/experimental/artifacts/" ^ input.id ^ "/view/");
              receipt = None;
            });
      update =
        (fun id _input ->
          Ok
            {
              Artifact_provider.url =
                Some ("/api/experimental/artifacts/" ^ id ^ "/view/");
              receipt = None;
            });
      read = (fun _ _ -> Error "local artifacts read through the server");
      delete = (fun _ _ -> Ok ());
    }
  in
  Artifact_provider.add registry local;
  (match Credential.active_entry ctx.credentials "opencode" with
  | Some { Credential.value = Credential.External _; _ } -> ()
  | Some entry ->
      let credential () = Some entry.Credential.value in
      let metadata =
        Option.value
          (match entry.Credential.value with
          | Credential.Key { metadata; _ } -> metadata
          | Credential.OAuth { metadata; _ } -> metadata
          | Credential.External { metadata; _ } -> metadata)
          ~default:[]
      in
      let server = Connect.console_server metadata in
      let token =
        match entry.Credential.value with
        | Credential.OAuth { access; _ } -> access
        | Credential.Key { key; _ } -> key
        | Credential.External _ -> ""
      in
      let transport ~method_ ~path ~body =
        http_method_transport ~method_ ~url:(server ^ path)
          ~headers:
            (("Authorization", "Bearer " ^ token)
            :: ("Accept", "application/json")
            ::
            (match List.assoc_opt "orgID" metadata with
            | Some (Json.String org_id) -> [ ("x-org-id", org_id) ]
            | _ -> []))
          ~body
      in
      let db = Option.map Store_wiring.db ctx.wired in
      Artifact_provider.add registry
        (Artifact_provider.console_provider ~transport ~credential
           ~storage_get:(fun key ->
             match db with
             | Some db -> (
                 match Kv.get db key with
                 | Some (Json.String slug) -> Some slug
                 | _ -> None)
             | None -> None)
           ~storage_set:(fun key slug ->
             match db with
             | Some db -> Kv.set db key (Json.String slug)
             | None -> ())
           ~storage_remove:(fun key ->
             match db with
             | Some db -> Kv.remove db key
             | None -> ())
           ~wakes:false);
      Artifact_provider.set_default registry
        Artifact_provider.console_provider_id
  | None -> ());
  (* JS plugin experimental.artifact providers register over the
     built-ins; a plugin default.set wins over Console. *)
  (match ctx.plugin_wiring with
   | Some wiring ->
       List.iter (Artifact_provider.add registry)
         (Plugin_wiring.artifact_providers wiring);
       Option.iter (Artifact_provider.set_default registry)
         (Plugin_wiring.artifact_default wiring)
   | None -> ());
  Tool_namespace_wire.artifact_providers := registry;
  Artifact_provider.active := registry;
  registry

let artifact_description_of ctx =
  ignore (refresh_artifact_providers ctx);
  Tool_namespace_wire.artifact_create_description ()

let namespace_handler_of ctx ~session ~run_child =
  Tool_namespace_wire.search_db :=
    Option.map Store_wiring.db ctx.wired;
  Tool_namespace_wire.artifact_record_db :=
    Option.map Store_wiring.db ctx.wired;
  Tool_namespace_wire.depth_limit := subagent_depth_limit ctx;
  let env : Tool_namespace_wire.env =
    {
      session_id = session.Session.id;
      store = ctx.store;
      deep = ctx.deep;
      agents = ctx.agents;
      catalog = ctx.catalog;
      project_id = session.Session.projectID;
      directory = session_directory session;
      home = (Global_paths.current ()).home;
      gates = namespace_gates ctx;
      persist = persist_session ctx;
      deliver_prompt =
        (fun ~session_id ~text ~delivery ~origin ->
          (* Admit only: promote_inbox lands it in history at the
             target's next step. Appending here too duplicated
             the prompt. *)
          ignore
            (Session_deep.admit ctx.deep ~session_id
               ~id:("msg_" ^ Message.Identifier.ascending ()) ~kind:"user"
               ~payload:
                 (Json.Object
                    [
                      ("text", Json.String text);
                      ( "metadata",
                        Json.Object
                          [
                            ( "sessionOrigin",
                              Json.Object
                                [ ("sessionID", Json.String origin) ] );
                          ] );
                    ])
               ~delivery ~admitted_after:0);
          if
            delivery = "steer"
            && not (Session_deep.is_active ctx.deep session_id)
          then
            match Session_store.get ctx.store session_id with
            | Some target ->
                ignore
                  (Thread.create
                     (fun () -> ignore (run_child target))
                     ())
            | None -> ());
      interrupt_session =
        (fun session_id ->
          List.iter
            (fun (job : Codemode_exec.job_snapshot) ->
              if job.status = "running" then
                ignore (Codemode_exec.cancel_job job.id))
            (Codemode_exec.job_snapshots session_id);
          let cancelled_job =
            with_subagent_jobs (fun () ->
                match Hashtbl.find_opt subagent_jobs session_id with
                | Some job when job.status = "running" ->
                    job.status <- "cancelled";
                    job.completed_ms <-
                      Some (int_of_float (Unix.gettimeofday () *. 1000.));
                    Some job
                | _ -> None)
          in
          Option.iter (notify_subagent_updated session_id) cancelled_job;
          Background_jobs.cancel_session session_id;
          ignore (Session_execution.interrupt session_id);
          Background_jobs.cancel_session session_id;
          Session_deep.mark_active ctx.deep session_id false);
      worktree =
        (fun () ->
          match !worktree_wiring_hook with
          | Some wiring ->
              let wiring, project =
                wiring ctx ~directory:(session_directory session)
              in
              (wiring.Worktree_wire.service, project)
          | None ->
              let service =
                {
                  Worktree.store = Worktree.store_create ();
                  local = true;
                  load_settings =
                    (fun _ ->
                      Error
                        (Worktree.Operation
                           {
                             message = "Worktrees require a local environment";
                             force_required = None;
                           }));
                  on_updated = (fun _ -> ());
                }
              in
              ( service,
                {
                  Worktree.id = session.Session.projectID;
                  worktree = session_directory session;
                  start_command = None;
                } ));
      server_state = Server_gap.default_state;
      mcp =
        (fun () ->
          match !namespace_mcp_registry with
          | Some registry -> registry
          | None ->
              let registry =
                Mcp_wiring.of_config
                  ~directory:(session_directory session) ~version
                  ~managed:
                    (Managed_policy.statements_of_entries ctx.config_entries)
                  ~apps:(flag_enabled ctx "mcp_apps")
                  ~form_state:ctx.deep
                  ?kv_db:(Option.map Store_wiring.db ctx.wired)
                  ?workspace_id:None (* local location: workspaceID undefined *)
                  ~credentials:ctx.credentials
                  ?identity_service:(identity_service_of ctx)
                  ~identities:
                    (Identity_wire.configured
                       (Cli_wire.entries_configs ctx.config_entries))
                  ctx.config
              in
              ignore (Mcp_wiring.connect_all registry);
              namespace_mcp_registry := Some registry;
              registry);
    }
  in
  fun path input ->
    let local = session.Session.location.workspaceID = None in
    Tool_namespace_wire.local_environment := (local, local);
    Tool_namespace_wire.skill_virtual :=
      (fun id ->
        match
          List.find_opt
            (fun (skill : Instructions.skill) -> skill.id = id)
            (skills_of ~directory:(session_directory session) ctx)
        with
        | Some skill -> String.starts_with ~prefix:"skill://" skill.path
        | None -> false);
    Tool_namespace_wire.handler env path input

(* ---------- generate_image / generate_video ---------- *)

(* experimental.image_generate / video_generate from the last config
   document that sets the field (image-generate.ts setting()). *)
let media_setting ctx kind =
  let key = kind ^ "_generate" in
  let value =
    List.fold_left
      (fun acc entry ->
        match entry with
        | Config_load.Document { info; _ } -> (
            match List.assoc_opt "experimental" info.Config.extra with
            | Some (Json.Object experimental) -> (
                match List.assoc_opt key experimental with
                | Some _ as value -> value
                | None -> acc)
            | _ -> acc)
        | Config_load.Integration { info; _ } -> (
            match List.assoc_opt "experimental" info.Config.extra with
            | Some (Json.Object experimental) -> (
                match List.assoc_opt key experimental with
                | Some _ as value -> value
                | None -> acc)
            | _ -> acc)
        | Config_load.Wellknown { info; _ } -> (
            match List.assoc_opt "experimental" info.Config.extra with
            | Some (Json.Object experimental) -> (
                match List.assoc_opt key experimental with
                | Some _ as value -> value
                | None -> acc)
            | _ -> acc)
        | Config_load.Directory _ -> acc)
      None ctx.config_entries
  in
  Tool_media.setting_of_json value

(* Models.available([kind]) over connected providers, newest first. *)
let media_models ctx kind =
  Models_catalog.available_catalog ~getenv:Sys.getenv_opt
    ~connected_ids:ctx.connected_ids ctx.catalog
  |> fun catalog -> Models_catalog.available_of_types catalog [ kind ]

let media_available ctx kind =
  match media_setting ctx kind with
  | Tool_media.Disabled -> false
  | Tool_media.Enabled _ -> media_models ctx kind <> []

let () =
  catalog_context_hook :=
    Some
      (fun ctx session ->
        let mode : Codemode.mode =
          {
            full = flag_of ctx "full_codemode";
            agents = flag_of ctx "codemode_agents";
            repl = flag_of ctx "codemode_repl";
            subagent =
              (match session with
               | Some session -> session.Session.parentID <> None
               | None -> false);
          }
        in
        let gates = namespace_gates ctx in
        ( gates,
          mode,
          media_available ctx "image",
          media_available ctx "video",
          (* artifact description only feeds the catalog when the
             artifacts gate registers those tools; refreshing the
             provider registry otherwise is wasted churn. *)
          if gates.Tool_namespace.artifacts then
            Some (artifact_description_of ctx)
          else None ))

let media_model_of (model : Models_catalog.model_info) : Tool_media.model =
  {
    provider_id = model.provider_id;
    id = model.id;
    variants =
      List.map (fun (variant : Models_catalog.variant) -> variant.id)
        model.variants;
    input = model.capabilities.input;
  }

let media_env ctx =
  Generate_ops.make_env ~catalog:ctx.catalog ~credentials:ctx.credentials
    ~connected_ids:ctx.connected_ids
    ?db:(Option.map Store_wiring.db ctx.wired)
    ~directory:(Sys.getcwd ())
    ~text_generate:(fun ~prompt:_ ~model:_ ->
      Error
        (Server_media.Unavailable
           {
             message = "Generation credentials are unavailable";
             service = None;
           }))
    ~user_agent:(user_agent ()) ()

let media_gen_error_message = function
  | Server_media.Unavailable { message; _ } -> message
  | Server_media.Provider_request { message; _ } -> message
  | Server_media.Video_not_found { message; _ } -> message
  | Server_media.Invalid_request { message; _ } -> message
  | Server_media.Model_not_found { message; _ } -> message
  | Server_media.Unsupported_model { message; _ } -> message

let media_mkdir_p dir =
  let rec go path =
    if path <> "/" && path <> "." && path <> "" && not (Sys.file_exists path)
    then begin
      go (Filename.dirname path);
      Unix.mkdir path 0o700
    end
  in
  go dir

let media_write_file path bytes =
  media_mkdir_p (Filename.dirname path);
  let channel = open_out_bin path in
  output_string channel bytes;
  close_out channel

let media_read_file path =
  let channel = open_in_bin path in
  let length = in_channel_length channel in
  let bytes = really_input_string channel length in
  close_in channel;
  bytes

let media_is_url value =
  String.starts_with ~prefix:"http://" value
  || String.starts_with ~prefix:"https://" value

let media_resolve_path ~cwd value =
  if Filename.is_relative value then Filename.concat cwd value else value

let media_strip_extension path =
  let base = Filename.basename path in
  match String.rindex_opt base '.' with
  | Some dot when dot > 0 ->
      Filename.concat (Filename.dirname path) (String.sub base 0 dot)
  | _ -> path

(* background-result notice into the session inbox (synthetic,
   steer), unless wait already claimed the job inline. *)
let deliver_media_notice ctx ~session_id ~kind ~id ~state body =
  match Background_jobs.find session_id id with
  | Some job when job.claimed || job.quiet_cancelled -> ()
  | _ ->
      let text =
        Tool_media.background_notice ~kind ~id ~state body
      in
      ignore
        (Session_deep.admit ctx.deep ~session_id
           ~id:("msg_" ^ Message.Identifier.ascending ())
           ~kind:"synthetic"
           ~payload:
             (Json.Object
                [
                  ("text", Json.String text);
                  ( "description",
                    Json.String
                      (if kind = "video" then "Video generation"
                       else "Image generation") );
                  ( "metadata",
                    Json.Object
                      [
                        ("source", Json.String kind);
                        ("jobID", Json.String id);
                        ("state", Json.String state);
                      ] );
                ])
           ~delivery:"steer" ~admitted_after:0);
      wake_for_notice ctx session_id

let media_handler_of ctx ~session ~agent =
  let cwd = session_directory session in
  ignore agent;
  let wait =
    flag_of ctx "full_codemode" && flag_of ctx "codemode_wait"
    && not (flag_of ctx "subagent_join")
  in
  let session_provider =
    Option.map (fun (model : Message.model_ref) -> model.providerID)
      session.Session.model
  in
  let field input name =
    match input with
    | Message.Object fields -> List.assoc_opt name fields
    | _ -> None
  in
  let string_field input name =
    match field input name with
    | Some (Message.String value) -> Some value
    | _ -> None
  in
  let resource_of absolute =
    if Tool_read.contains ~root:cwd absolute then
      if absolute = cwd then "."
      else
        String.sub absolute (String.length cwd + 1)
          (String.length absolute - String.length cwd - 1)
    else absolute
  in
  let assert_leaf action resources save metadata =
    Permission.assert_leaf
      { Permission.action; resources; save; metadata }
  in
  (* FileAccess.authorizeExternal + edit/read asserts, in leaf
     order: external boundary first, then the action itself. *)
  let authorize_external paths =
    let outside =
      List.filter
        (fun path -> not (Tool_read.contains ~root:cwd path))
        paths
    in
    match outside with
    | [] -> Ok ()
    | _ ->
        assert_leaf "external_directory"
          (List.map
             (fun path -> Filename.dirname path ^ "/*")
             outside)
          (Some [ "*" ]) []
  in
  let authorize_target paths =
    match authorize_external paths with
    | Error message -> Error message
    | Ok () ->
        assert_leaf "edit"
          (List.map resource_of paths)
          (Some [ "*" ]) []
  in
  let authorize_read path =
    match authorize_external [ path ] with
    | Error message -> Error message
    | Ok () ->
        assert_leaf "read" [ resource_of path ] (Some [ "*" ]) []
  in
  let assert_generate action input model_ref =
    let metadata =
      match input with
      | Message.Object fields ->
          List.filter
            (fun (name, _) ->
              List.mem name
                [
                  "prompt";
                  "images";
                  "start";
                  "end";
                  "references";
                  "aspect";
                  "resolution";
                  "duration";
                  "sound";
                  "path";
                ])
            fields
          @ [ ("model", Message.String model_ref) ]
      | _ -> [ ("model", Message.String model_ref) ]
    in
    assert_leaf action [ model_ref ] (Some [ "*" ]) metadata
  in
  let download ~source ~max_bytes =
    match
      assert_leaf "webfetch" [ source ]
        (Some (Permission.site source))
        [ ("url", Message.String source) ]
    with
    | Error message -> Error message
    | Ok () ->
        let request =
          Provider_transport.make_request ~url:source ~body:""
            ~headers:[ ("User-Agent", user_agent ()) ] ~method_:"GET"
            ~timeouts:(Provider_transport.timeouts_of_total 30_000)
            ()
        in
        (match Provider_transport.send_collect request with
         | Error error ->
             if error.Provider_transport.scope <> None then
               Error (Printf.sprintf "Timed out downloading %s." source)
             else Error (Printf.sprintf "Unable to download %s" source)
         | Ok (_info, bytes) ->
             if String.length bytes > max_bytes then
               Error
                 (Printf.sprintf "%s is larger than %d MiB." source
                    (max_bytes / 1024 / 1024))
             else Ok bytes)
  in
  let load_local ~source ~max_bytes =
    let path = media_resolve_path ~cwd source in
    match authorize_read path with
    | Error message -> Error message
    | Ok () ->
        if not (Sys.file_exists path) then
          Error ("File not found: " ^ source)
        else
          let bytes = media_read_file path in
          if String.length bytes > max_bytes then
            Error
              (Printf.sprintf "%s is larger than %d MiB." source
                 (max_bytes / 1024 / 1024))
          else Ok bytes
  in
  let generate_image input =
    let prompt = Option.value (string_field input "prompt") ~default:"" in
    let images =
      match field input "images" with
      | Some (Message.Array items) ->
          List.filter_map
            (function Message.String value -> Some value | _ -> None)
            items
      | _ -> []
    in
    let aspect = string_field input "aspect" in
    let configured =
      match media_setting ctx "image" with
      | Tool_media.Enabled configured -> configured
      | Tool_media.Disabled -> None
    in
    let available = List.map media_model_of (media_models ctx "image") in
    match
      Tool_media.resolve ~kind:"image" ~available ~configured
        ~session_provider ~images:(images <> [])
        (string_field input "model")
    with
    | Error message -> Error message
    | Ok resolved -> (
        match aspect with
        | Some aspect when not (Tool_media.valid_aspect aspect) ->
            Error
              (Printf.sprintf
                 "Invalid aspect \"%s\". Use \"width:height\", such as \
                  \"16:9\" or \"1:1\"."
                 aspect)
        | _ ->
            let model_ref =
              Tool_media.ref_string resolved.model resolved.variant
            in
            let stem =
              match string_field input "path" with
              | Some path ->
                  media_strip_extension (media_resolve_path ~cwd path)
              | None ->
                  let paths = Global_paths.current () in
                  Filename.concat
                    (Filename.concat
                       (Filename.concat paths.tmp "images")
                       session.Session.id)
                    ("image_" ^ Message.Identifier.ascending ())
            in
            match assert_generate "generate_image" input model_ref with
            | Error message -> Error message
            | Ok () -> (
                match
                  if string_field input "path" = None then Ok ()
                  else authorize_target [ stem; stem ^ ".png" ]
                with
                | Error message -> Error message
                | Ok () ->
                (* Load input images in the foreground so a bad
                   source fails the call, as in the original. *)
                let rec load acc = function
                  | [] -> Ok (List.rev acc)
                  | source :: rest -> (
                      let loaded =
                        if media_is_url source then
                          download ~source
                            ~max_bytes:Tool_media.Image.max_input_bytes
                        else
                          load_local ~source
                            ~max_bytes:Tool_media.Image.max_input_bytes
                      in
                      match loaded with
                      | Error message -> Error message
                      | Ok bytes -> (
                          match Mime.detect_media_type bytes with
                          | Some mime
                            when List.mem mime
                                   Tool_media.Image.input_types ->
                              load ((bytes, mime) :: acc) rest
                          | _ ->
                              Error
                                (source
                               ^ " is not a PNG, JPEG, WebP or GIF image.")))
                in
                (match load [] images with
                 | Error message -> Error message
                 | Ok loaded -> (
                          let id =
                            "image_" ^ Message.Identifier.ascending ()
                          in
                          let job =
                            Background_jobs.register
                              ~session_id:session.Session.id
                              ~kind:Background_jobs.Image ~id ~path:stem
                              ~model:model_ref ()
                          in
                          let payload =
                            Json.Object
                              ([
                                 ( "model",
                                   Json.Object
                                     ([
                                        ( "providerID",
                                          Json.String
                                            resolved.model.provider_id );
                                        ("id", Json.String resolved.model.id);
                                      ]
                                     @
                                     match resolved.variant with
                                     | Some variant ->
                                         [ ("variant", Json.String variant) ]
                                     | None -> []) );
                                 ("prompt", Json.String prompt);
                                 ( "images",
                                   Json.Array
                                     (List.map
                                        (fun (bytes, mime) ->
                                          Json.Object
                                            [
                                              ( "data",
                                                Json.String
                                                  (Generate_ops
                                                   .base64_encode bytes) );
                                              ("mime", Json.String mime);
                                            ])
                                        loaded) );
                               ]
                              @ (match aspect with
                                 | Some aspect ->
                                     [ ("aspect", Json.String aspect) ]
                                 | None -> [])
                              @
                              match string_field input "resolution" with
                              | Some resolution ->
                                  [ ("resolution", Json.String resolution) ]
                              | None -> [])
                          in
                          let env = media_env ctx in
                          ignore
                            (Thread.create
                               (fun () ->
                                 let settle state body =
                                   Background_jobs.settle job
                                     (if state = "error" then
                                        Background_jobs.Error_status
                                      else Background_jobs.Completed)
                                     body;
                                   deliver_media_notice ctx
                                     ~session_id:session.Session.id
                                     ~kind:"image" ~id ~state body
                                 in
                                 match
                                   Generate_ops.generate_image env payload
                                 with
                                 | Error error ->
                                     settle "error"
                                       (Printf.sprintf
                                          "Image request failed for %s: %s"
                                          (Filename.basename stem)
                                          (media_gen_error_message error))
                                 | Ok result -> (
                                     let outputs =
                                       match Json.find "images" result with
                                       | Some (Json.Array items) -> items
                                       | _ -> []
                                     in
                                     if outputs = [] then
                                       settle "error"
                                         (Printf.sprintf
                                            "Image request failed for %s: \
                                             %s returned no image."
                                            (Filename.basename stem) model_ref)
                                     else
                                       let warnings =
                                         match Json.find "warnings" result with
                                         | Some (Json.Array items) ->
                                             List.filter_map
                                               (function
                                                 | Json.String w -> Some w
                                                 | _ -> None)
                                               items
                                         | _ -> []
                                       in
                                       let written = ref [] in
                                       let failed = ref None in
                                       List.iteri
                                         (fun index output ->
                                           if !failed = None then
                                             let data =
                                               Option.bind
                                                 (Json.find "data" output)
                                                 Json.as_string
                                             in
                                             let mime =
                                               Option.bind
                                                 (Json.find "mime" output)
                                                 Json.as_string
                                             in
                                             let bytes =
                                               Option.map
                                                 Provider_media.base64_decode
                                                 data
                                             in
                                             let extension =
                                               let detected =
                                                 Option.bind bytes
                                                   Mime.detect_media_type
                                               in
                                               let mime =
                                                 match detected with
                                                 | Some _ -> detected
                                                 | None -> mime
                                               in
                                               Option.value
                                                 (Option.bind mime (fun mime ->
                                                      List.assoc_opt mime
                                                        Tool_media.Image
                                                        .extensions))
                                                 ~default:".png"
                                             in
                                             let file =
                                               if index = 0 then
                                                 stem ^ extension
                                               else
                                                 Printf.sprintf "%s-%d%s" stem
                                                   index extension
                                             in
                                             match bytes with
                                             | None ->
                                                 failed :=
                                                   Some
                                                     ( file,
                                                       "no image data" )
                                             | Some bytes -> (
                                                 try
                                                   media_write_file file bytes;
                                                   written :=
                                                     !written @ [ file ]
                                                 with error ->
                                                   failed :=
                                                     Some
                                                       ( file,
                                                         Printexc.to_string
                                                           error )))
                                         outputs;
                                       if !written = [] then
                                         settle "error"
                                           (Printf.sprintf
                                              "Image request failed for %s: \
                                               %s"
                                              (Filename.basename stem)
                                              (match !failed with
                                               | Some (_, reason) -> reason
                                               | None -> "no image"))
                                       else
                                         settle "completed"
                                           (Tool_media.Image.finished_output
                                              ~written:!written
                                              ~total:(List.length outputs)
                                              ~ref:model_ref ~warnings
                                              ~failed:!failed)))
                               ());
                          let started =
                            Tool_media.Image.started_output ~id
                              ~ref:model_ref ~stem ~note:resolved.note ~wait
                          in
                          Ok
                            ( started,
                              Some (Message.String started),
                              Some
                                [
                                  ("path", Message.String stem);
                                  ("model", Message.String model_ref);
                                  ("jobID", Message.String id);
                                ] )))))
  in
  let generate_video input =
    let prompt = Option.value (string_field input "prompt") ~default:"" in
    let aspect = string_field input "aspect" in
    let configured =
      match media_setting ctx "video" with
      | Tool_media.Enabled configured -> configured
      | Tool_media.Disabled -> None
    in
    let available = List.map media_model_of (media_models ctx "video") in
    match
      Tool_media.resolve ~kind:"video" ~available ~configured
        ~session_provider ~images:false (string_field input "model")
    with
    | Error message -> Error message
    | Ok resolved -> (
        match aspect with
        | Some aspect when not (Tool_media.valid_video_aspect aspect) ->
            Error
              (Printf.sprintf
                 "Invalid aspect \"%s\". Use \"width:height\", such as \
                  \"16:9\", or \"auto\"."
                 aspect)
        | _ ->
            let model_ref =
              Tool_media.ref_string resolved.model resolved.variant
            in
            let file =
              match string_field input "path" with
              | Some path -> media_resolve_path ~cwd path
              | None ->
                  let paths = Global_paths.current () in
                  Filename.concat
                    (Filename.concat
                       (Filename.concat paths.tmp "videos")
                       session.Session.id)
                    ("video_" ^ Message.Identifier.ascending () ^ ".mp4")
            in
            match assert_generate "generate_video" input model_ref with
            | Error message -> Error message
            | Ok () -> (
                match
                  if string_field input "path" = None then Ok ()
                  else
                    authorize_target
                      [
                        file;
                        media_strip_extension file ^ "-1"
                        ^ Filename.extension file;
                      ]
                with
                | Error message -> Error message
                | Ok () ->
                (* Media inputs: URLs pass through after webfetch
                   permission; local files are read inline. *)
                let load_media ~expect value =
                  if media_is_url value then
                    match
                      assert_leaf "webfetch" [ value ]
                        (Some (Permission.site value))
                        [ ("url", Message.String value) ]
                    with
                    | Error message -> Error message
                    | Ok () ->
                      Ok
                        (Json.Object
                           ([
                              ("type", Json.String "url");
                              ("url", Json.String value);
                            ]
                           @
                           match Tool_media.Video.url_type value with
                           | Some mime -> [ ("mime", Json.String mime) ]
                           | None -> []))
                  else
                    match
                      load_local ~source:value
                        ~max_bytes:Tool_media.Video.max_input_bytes
                    with
                    | Error message -> Error message
                    | Ok bytes -> (
                        match Mime.detect_media bytes with
                        | None ->
                            Error
                              (value
                             ^ " is not a supported image, video or audio \
                                file.")
                        | Some mime ->
                            let kind =
                              match String.split_on_char '/' mime with
                              | kind :: _ -> kind
                              | [] -> "other"
                            in
                            if expect <> [] && not (List.mem kind expect)
                            then
                              Error
                                (Printf.sprintf "%s must be %s." value
                                   (String.concat ", " expect))
                            else
                              Ok
                                (Json.Object
                                   [
                                     ("type", Json.String kind);
                                     ( "data",
                                       Json.String
                                         (Generate_ops.base64_encode bytes) );
                                     ("mime", Json.String mime);
                                   ]))
                in
                let start = string_field input "start" in
                let finish = string_field input "end" in
                let references =
                  match field input "references" with
                  | Some (Message.Array items) ->
                      List.filter_map
                        (function Message.String v -> Some v | _ -> None)
                        items
                  | _ -> []
                in
                let rec load_all acc = function
                  | [] -> Ok (List.rev acc)
                  | (expect, value) :: rest -> (
                      match load_media ~expect value with
                      | Error message -> Error message
                      | Ok media -> load_all (media :: acc) rest)
                in
                let inputs =
                  (match start with
                   | Some value -> [ ([ "image" ], value) ]
                   | None -> [])
                  @ (match finish with
                     | Some value -> [ ([ "image" ], value) ]
                     | None -> [])
                  @ List.map
                      (fun value -> ([ "image"; "video"; "audio" ], value))
                      references
                in
                (match load_all [] inputs with
                 | Error message -> Error message
                 | Ok loaded ->
                     let duration =
                       match field input "duration" with
                       | Some (Message.Int value) -> Some value
                       | Some (Message.Float value) ->
                           Some (int_of_float value)
                       | _ ->
                           Tool_media.configured_duration configured
                             resolved.model
                     in
                     (
                          let payload =
                            Json.Object
                              ([
                                 ( "model",
                                   Json.Object
                                     ([
                                        ( "providerID",
                                          Json.String
                                            resolved.model.provider_id );
                                        ("id", Json.String resolved.model.id);
                                      ]
                                     @
                                     match resolved.variant with
                                     | Some variant ->
                                         [ ("variant", Json.String variant) ]
                                     | None -> []) );
                                 ("prompt", Json.String prompt);
                               ]
                              @ (let start_media, rest =
                                   match (start, loaded) with
                                   | Some _, first :: rest ->
                                       ([ ("start", first) ], rest)
                                   | _ -> ([], loaded)
                                 in
                                 let end_media, references_media =
                                   match (finish, rest) with
                                   | Some _, first :: rest ->
                                       ([ ("end", first) ], rest)
                                   | _ -> ([], rest)
                                 in
                                 start_media @ end_media
                                 @
                                 if references_media = [] then []
                                 else
                                   [
                                     ( "references",
                                       Json.Array references_media );
                                   ])
                              @ (match duration with
                                 | Some duration ->
                                     [
                                       ( "duration",
                                         Json.Number
                                           (string_of_int duration) );
                                     ]
                                 | None -> [])
                              @ (match aspect with
                                 | Some aspect ->
                                     [ ("aspect", Json.String aspect) ]
                                 | None -> [])
                              @ (match string_field input "resolution" with
                                 | Some resolution ->
                                     [ ("resolution", Json.String resolution) ]
                                 | None -> [])
                              @ (match field input "sound" with
                                 | Some (Message.Bool sound) ->
                                     [ ("sound", Json.Bool sound) ]
                                 | _ -> [])
                              @ [
                                  ("sessionID", Json.String session.Session.id);
                                  ("name", Json.String file);
                                  ("path", Json.String file);
                                  ( "directory",
                                    Json.String (session_directory session) );
                                ])
                          in
                          let env = media_env ctx in
                          (* Submit in the foreground so a rejection
                             fails the call. *)
                          (match Generate_ops.video_create env payload with
                           | Error error ->
                               Error (media_gen_error_message error)
                           | Ok created ->
                               let provider_id =
                                 Option.value
                                   (Option.bind (Json.find "id" created)
                                      Json.as_string)
                                   ~default:""
                               in
                               (* One id贯穿 server/tool/job
                                  (VideoID video_<descending>). *)
                               let id = provider_id in
                               let job =
                                 Background_jobs.register
                                   ~session_id:session.Session.id
                                   ~kind:Background_jobs.Video ~id ~path:file
                                   ~model:model_ref
                                   ~cancel:(fun () ->
                                     ignore
                                       (Generate_ops.video_cancel env id))
                                   ()
                               in
                               ignore
                                 (Thread.create
                                    (fun () ->
                                      let settle state body =
                                        Background_jobs.settle job
                                          (if state = "error" then
                                             Background_jobs.Error_status
                                           else Background_jobs.Completed)
                                          body;
                                        deliver_media_notice ctx
                                          ~session_id:session.Session.id
                                          ~kind:"video" ~id ~state body
                                      in
                                      let deadline =
                                        Unix.gettimeofday () +. 7200.
                                      in
                                      let rec poll () =
                                        if
                                          job.Background_jobs.status
                                          <> Background_jobs.Running
                                        then ()
                                        else
                                          match
                                            Generate_ops.video_get env
                                              provider_id
                                          with
                                          | Error error ->
                                              settle "error"
                                                (Printf.sprintf
                                                   "Video request failed \
                                                    for %s: %s"
                                                   file
                                                   (media_gen_error_message
                                                      error))
                                          | Ok result -> (
                                              let status =
                                                Option.bind
                                                  (Json.find "status" result)
                                                  Json.as_string
                                              in
                                              match status with
                                              | Some "completed" -> (
                                                  let videos =
                                                    match
                                                      Json.find "videos"
                                                        result
                                                    with
                                                    | Some (Json.Array items) ->
                                                        items
                                                    | _ -> (
                                                        (* Completed jobs
                                                           carry blobs;
                                                           write each
                                                           blob's bytes
                                                           to its path. *)
                                                        match
                                                          Json.find "blobs"
                                                            result
                                                        with
                                                        | Some
                                                            (Json.Array items) ->
                                                            List.map
                                                              (fun blob ->
                                                                Json.Object
                                                                  [
                                                                    ( "data",
                                                                      Json.String
                                                                        (match
                                                                           Option.bind
                                                                             (Json.find
                                                                                "id"
                                                                                blob)
                                                                             Json.as_string
                                                                         with
                                                                         | Some
                                                                             blob_id -> (
                                                                             match
                                                                               Generate_ops.video_blob_bytes
                                                                                 env
                                                                                 blob_id
                                                                             with
                                                                             | Some
                                                                                 bytes ->
                                                                                 Generate_ops.base64_encode
                                                                                   bytes
                                                                             | None ->
                                                                                 "")
                                                                         | None ->
                                                                             "") );
                                                                  ])
                                                              items
                                                        | _ -> [])
                                                  in
                                                  let written = ref [] in
                                                  let failure = ref None in
                                                  List.iteri
                                                    (fun index video ->
                                                      if !failure = None then
                                                        let target =
                                                          if index = 0 then
                                                            file
                                                          else
                                                            media_strip_extension
                                                              file
                                                            ^ Printf.sprintf
                                                                "-%d" index
                                                            ^ Filename
                                                              .extension file
                                                        in
                                                        let url =
                                                          Option.bind
                                                            (Json.find "url"
                                                               video)
                                                            Json.as_string
                                                        in
                                                        let data =
                                                          Option.bind
                                                            (Json.find "data"
                                                               video)
                                                            Json.as_string
                                                        in
                                                        match (data, url) with
                                                        | Some data, _ -> (
                                                            try
                                                              media_write_file
                                                                target
                                                                (Provider_media
                                                                 .base64_decode
                                                                   data);
                                                              written :=
                                                                !written
                                                                @ [ target ]
                                                            with error ->
                                                              failure :=
                                                                Some
                                                                  (Printexc
                                                                   .to_string
                                                                     error))
                                                        | None, Some url
                                                          when String.length
                                                                 url
                                                               >= 5
                                                               && String.sub
                                                                    url 0 5
                                                                  = "data:" -> (
                                                            match
                                                              String.index_opt
                                                                url ','
                                                            with
                                                            | Some comma -> (
                                                                try
                                                                  media_write_file
                                                                    target
                                                                    (Provider_media
                                                                     .base64_decode
                                                                       (String
                                                                        .sub
                                                                          url
                                                                          (comma
                                                                         + 1)
                                                                          (String
                                                                           .length
                                                                             url
                                                                          - comma
                                                                          - 1)));
                                                                  written :=
                                                                    !written
                                                                    @ [ target ]
                                                                with error ->
                                                                  failure :=
                                                                    Some
                                                                      (Printexc
                                                                       .to_string
                                                                         error))
                                                            | None ->
                                                                failure :=
                                                                  Some
                                                                    "no video \
                                                                     data")
                                                        | None, Some url -> (
                                                            (* Provider-origin
                                                               URLs download
                                                               with the API
                                                               key; cross-origin
                                                               hops strip it
                                                               (media-io.ts). *)
                                                            match
                                                              Generate_ops
                                                              .video_download_url
                                                                env
                                                                provider_id
                                                                url
                                                            with
                                                            | Ok (_info, bytes)
                                                              -> (
                                                                try
                                                                  media_write_file
                                                                    target
                                                                    bytes;
                                                                  written :=
                                                                    !written
                                                                    @ [ target ]
                                                                with error ->
                                                                  failure :=
                                                                    Some
                                                                      (Printexc
                                                                       .to_string
                                                                         error))
                                                            | Error error ->
                                                                failure :=
                                                                  Some
                                                                    (media_gen_error_message
                                                                       error))
                                                        | None, None ->
                                                            failure :=
                                                              Some
                                                                "no video \
                                                                 data")
                                                    videos;
                                                  match (!written, !failure)
                                                  with
                                                  | [], Some reason ->
                                                      settle "error"
                                                        (Printf.sprintf
                                                           "Video request \
                                                            failed for %s: %s"
                                                           file reason)
                                                  | [], None ->
                                                      settle "error"
                                                        (Printf.sprintf
                                                           "Video request \
                                                            failed for %s: \
                                                            %s returned no \
                                                            video."
                                                           file model_ref)
                                                  | files, _ ->
                                                      settle "completed"
                                                        (Tool_media.Video
                                                         .finished_output
                                                           files))
                                              | Some "error" ->
                                                  settle "error"
                                                    (Printf.sprintf
                                                       "Video request failed \
                                                        for %s: %s"
                                                       file
                                                       (Option.value
                                                          (Option.bind
                                                             (Json.find
                                                                "error" result)
                                                             Json.as_string)
                                                          ~default:
                                                            "generation \
                                                             failed"))
                                              | _ ->
                                                  if
                                                    Unix.gettimeofday ()
                                                    >= deadline
                                                  then
                                                    settle "error"
                                                      (Printf.sprintf
                                                         "Video request \
                                                          failed for %s: \
                                                          Video generation \
                                                          timed out after \
                                                          30 minutes."
                                                         file)
                                                  else (
                                                    Thread.delay 5.;
                                                    poll ()))
                                      in
                                      poll ())
                                    ());
                               Ok
                                 (let started =
                                    Tool_media.Video.started_output ~id
                                      ~ref:model_ref
                                      ~model_given:
                                        (match string_field input "model" with
                                         | Some model -> model <> ""
                                         | None -> false)
                                      ~file ~wait
                                  in
                                  ( started,
                                    Some (Message.String started),
                                   Some
                                     [
                                       ("path", Message.String file);
                                       ("model", Message.String model_ref);
                                       ("jobID", Message.String id);
                                     ] )))))))
  in
  fun name input ->
    if name = "generate_image" then generate_image input
    else generate_video input


(* cd tool host (tool/plugin/cd.ts): local paths here; a machine
   path settles with the unable wording (no paired-machine tool
   environment in this replica yet). External targets authorize
   before probing, project worktrees exempt; takes effect from
   the next step via the stored session cwd, location untouched. *)
let cd_handler_of ctx ~session authorize path =
  let module Cd = Tool_cd_classify.Cd in
  match path with
  | None ->
      Session.set_cwd session None;
      persist_session ctx session;
      Ok
        ( Cd.reset_content,
          Some
            (Message.Object
               [ ("cwd", Message.Null); ("environment", Message.Null) ]),
          None )
  | Some trimmed -> (
      match Cd.classify trimmed with
      | Cd.Machine _ -> Error (Cd.unable (Some trimmed))
      | Cd.Refused message ->
          Error (Cd.unable (Some trimmed) ^ ": " ^ message)
      | Cd.Local raw ->
          let cwd = session_cwd_directory session in
          let location = session_directory session in
          let expanded =
            File_access.resolve_path
              ~home:(Option.value (Sys.getenv_opt "HOME") ~default:"")
              cwd raw
          in
          let access : File_access.context =
            {
              directory = cwd;
              project_directory =
                System_prompt.project_directory location;
              home = Option.value (Sys.getenv_opt "HOME") ~default:"";
              environment_id = "local";
              type_following =
                (fun path ->
                  try
                    match (Unix.stat path).Unix.st_kind with
                    | Unix.S_DIR -> Some File_access.Directory
                    | _ -> Some File_access.File
                  with _ -> None);
              exists = Sys.file_exists;
              ready = true;
            }
          in
          let target =
            File_access.resolve access ~kind:File_access.Directory expanded
          in
          let worktrees =
            match ctx.wired with
            | Some wired -> (
                match
                  Sqlite_store.worktree_list (Store_wiring.db wired)
                    ~project_id:session.Session.projectID
                with
                | Ok entries ->
                    List.map
                      (fun (entry : Sqlite_store.worktree_entry) ->
                        entry.directory)
                      entries
                | Error _ -> [])
            | None -> []
          in
          let authorized =
            match target.File_access.external_directory with
            | None -> Ok ()
            | Some _
              when List.exists
                     (fun worktree ->
                       File_access.contains worktree expanded)
                     worktrees ->
                Ok ()
            | Some external_ ->
                authorize ~action:"external_directory"
                  ~resources:[ external_.File_access.resource ]
                  ~save:
                    (Option.map (fun save -> [ save ])
                       external_.File_access.save)
                  ~metadata:[ ("cd", Message.Bool true) ]
          in
          (match authorized with
           | Error _ as error -> error
           | Ok () ->
               if not (Sys.file_exists expanded) then
                 Error (Cd.not_exist trimmed)
               else if not (Sys.is_directory expanded) then
                 Error (Cd.not_directory trimmed)
               else begin
                 Session.set_cwd session (Some (expanded, "local"));
                 persist_session ctx session;
                 Ok
                   ( Cd.set_content expanded,
                     Some
                       (Message.Object
                          [
                            ("cwd", Message.String expanded);
                            ("environment", Message.String "local");
                          ]),
                     None )
               end))

(* classify tool host (tool/plugin/classify.ts): resolve the
   decision model (session provider first, else first available),
   generate through Generate_ops, key answers by name. *)
let classify_handler_of ctx ~session payload =
  let module Classify = Tool_cd_classify.Classify in
  let models = media_models ctx "decision" in
  let field name =
    match payload with
    | Message.Object fields -> List.assoc_opt name fields
    | _ -> None
  in
  let resolve =
    match field "model" with
    | Some (Message.String input) when input <> "" -> (
        (* Model.Ref: provider/id with an optional #variant suffix
           that lookup ignores; the id may contain slashes. *)
        let input =
          match String.index_opt input '#' with
          | Some hash -> String.sub input 0 hash
          | None -> input
        in
        match String.index_opt input '/' with
        | None -> Error (Classify.invalid_model input)
        | Some i ->
            let provider = String.sub input 0 i in
            let id =
              String.sub input (i + 1) (String.length input - i - 1)
            in
            if provider = "" || id = "" then
              Error (Classify.invalid_model input)
            else
              match
                List.find_opt
                  (fun (m : Models_catalog.model_info) ->
                    m.provider_id = provider && m.model_id = id)
                  models
              with
              | Some model -> Ok model
              | None -> Error (Classify.unavailable_model provider id))
    | _ -> (
        let provider =
          Option.map
            (fun (model : Message.model_ref) -> model.providerID)
            session.Session.model
        in
        match
          List.find_opt
            (fun (m : Models_catalog.model_info) ->
              Some m.provider_id = provider)
            models
        with
        | Some model -> Ok model
        | None -> (
            match models with
            | model :: _ -> Ok model
            | [] -> Error Classify.no_model))
  in
  match resolve with
  | Error _ as e -> e
  | Ok model ->
      let ref = model.provider_id ^ "/" ^ model.model_id in
      let rec to_json = function
        | Message.Null -> Json.Null
        | Message.Bool b -> Json.Bool b
        | Message.Int n -> Json.Number (string_of_int n)
        | Message.Float f -> Json.Number (Printf.sprintf "%g" f)
        | Message.String s -> Json.String s
        | Message.Array items -> Json.Array (List.map to_json items)
        | Message.Object fields ->
            Json.Object (List.map (fun (k, v) -> (k, to_json v)) fields)
      in
      let rec of_json = function
        | Json.Null -> Message.Null
        | Json.Bool b -> Message.Bool b
        | Json.Number n -> (
            match int_of_string_opt n with
            | Some i -> Message.Int i
            | None ->
                Message.Float (Option.value (float_of_string_opt n) ~default:0.))
        | Json.String s -> Message.String s
        | Json.Array items -> Message.Array (List.map of_json items)
        | Json.Object fields ->
            Message.Object (List.map (fun (k, v) -> (k, of_json v)) fields)
      in
      let body =
        Json.Object
          [
            ( "model",
              Json.Object
                [
                  ("providerID", Json.String model.provider_id);
                  ("modelID", Json.String model.model_id);
                ] );
            ("input", to_json (Option.value (field "input") ~default:Message.Null));
            ( "questions",
              to_json (Option.value (field "questions") ~default:Message.Null) );
          ]
      in
      (match Generate_ops.generate_decisions (media_env ctx) body with
      | Error _ -> Error Classify.unable
      | Ok result ->
          let answers =
            match Json.find "answers" result with
            | Some (Json.Array items) -> List.map of_json items
            | _ -> []
          in
          let metadata =
            [ ("model", Message.String ref) ]
            @ (match Json.find "cost" result with
              | Some cost -> [ ("cost", of_json cost) ]
              | None -> [])
            @ (match Json.find "tokens" result with
              | Some tokens -> [ ("tokens", of_json tokens) ]
              | None -> [])
            @ []
          in
          Ok
            ( String.concat "\n" (List.map Classify.line answers),
              Some (Classify.output_of_answers answers),
              Some metadata ))


(* ---------- assembled hooks ---------- *)

let tool_hooks_of ctx ~session ~agent ~emit ~run_child ?ask ?saved
    ?on_save () : Session_runner.tool_hooks =
  {
    Session_runner.question_ask = Some (question_ask_of ctx);
    subagent_handler =
      Some
        (subagent_handler_of ctx ~session ~agent ~emit ~run_child ?ask
           ?saved ?on_save ());
    websearch_handler = Some (websearch_handler_of ctx ~session ~agent);
    skill_resolve = Some (skill_resolve_of ctx ~session);
    instruction_discover = Some (instruction_discover_of ctx ~session);
    wait_handler = Some (wait_handler_of ctx ~session);
    cancel_handler = Some (cancel_handler_of ctx ~session);
    env_secret_handler = Some (env_secret_handler_of ctx ~session);
    shell_env =
      (if flag_of ctx "env_secrets" then
         Some (fun () -> env_secret_resolved ~session ctx)
       else None);
    redactor =
      (if flag_of ctx "env_secrets" then
         Some
           (fun () ->
             Tool_hooks.Env_secret.create_redactor
               (env_secret_resolved ~session ctx) !env_secret_retired)
       else None);
    namespace_handler =
      Some (namespace_handler_of ctx ~session ~run_child);
    media_handler = Some (media_handler_of ctx ~session ~agent);
    cd_handler = Some (cd_handler_of ctx ~session);
    classify_handler = Some (classify_handler_of ctx ~session);
    todo_enabled = Some (flag_of ctx "todo");
    full_codemode = flag_of ctx "full_codemode";
  }


(* SessionExecution.wake registry: one drain per session at a
   time, process-global. Shared by serve session.prompt and
   codemode fetch opencode:// session.prompt (fetch.ts), so an
   admitted prompt actually runs its turn. *)

(* Inbox items admitted while their session's turn is running:
   promoted (session.inbox.delivered) by the next drain. *)
let wake_pending_inbox : (string, string list) Hashtbl.t =
  Hashtbl.create 16

let wake_mutex = Mutex.create ()

(* Compaction wake: codemode fetch reads it through these hooks.
   The ctx form is installed with the other compaction hooks
   below, so a session.compact admitted through fetch inside a
   TUI/run turn wakes the same executor serve uses, not only a
   serve-registered one. *)
let compaction_wake_hook : (string -> unit) option ref = ref None
let compaction_wake_ctx_hook : (context -> string -> unit) option ref =
  ref None

(* session/title.ts: beside the first turn of an untitled root
   session, the title agent names it (small model preferred,
   primary fallback); a rename meanwhile wins. *)
let title_in_flight : (string, unit) Hashtbl.t = Hashtbl.create 16
let title_mutex = Mutex.create ()

let maybe_generate_title ctx ~session ~model =
  let untitled = Session.is_exact_root_fallback session in
  let first_user =
    Session.history session
    |> List.find_map (function
         | Message.User _ as message -> Some (Message.text_of message)
         | _ -> None)
  in
  match (session.Session.parentID, untitled, first_user) with
  | None, true, Some first_text when String.trim first_text <> "" ->
      Mutex.lock title_mutex;
      let already = Hashtbl.mem title_in_flight session.Session.id in
      if not already then
        Hashtbl.replace title_in_flight session.Session.id ();
      Mutex.unlock title_mutex;
      if not already then
        ignore
          (Thread.create
             (fun () ->
               (try
                  let agent = agent_info ctx "title" in
                  let primary = model in
                  let preferred =
                    match agent.Agent.model with
                    | Some (ref : Model_ref.t) ->
                        Some
                          {
                            Message.id = ref.model_id;
                            providerID = ref.provider_id;
                            variant = ref.variant;
                          }
                    | None -> (
                        match
                          Models_catalog.small_model ctx.catalog
                            primary.Message.providerID
                        with
                        | Some (info : Models_catalog.model_info) ->
                            Some
                              {
                                Message.id = info.id;
                                providerID = info.provider_id;
                                variant = None;
                              }
                        | None -> None)
                  in
                  let prompt =
                    "Here is the first message of the conversation:\n\n<message>\n"
                    ^ first_text
                    ^ "\n</message>\n\nReply with only the title."
                  in
                  let attempt model_ref =
                    let text = Buffer.create 128 in
                    let request : Session_runner.request =
                      {
                        session_id = session.Session.id;
                        agent;
                        model = model_ref;
                        step = 1;
                        attempt = 1;
                        last_step = false;
                        system =
                          (match agent.Agent.system with
                           | Some system -> [ system ]
                           | None -> []);
                        history = [ Message.user prompt ];
                      }
                    in
                    match
                      Runner_routing.stream
                        ~on_event:(function
                          | Turn.Text_delta { text = delta; _ } ->
                              Buffer.add_string text delta
                          | _ -> ())
                        (runner_config ~tools:[] ~kind:"title" ctx) request
                    with
                    | Ok _ ->
                        Buffer.contents text
                        |> String.split_on_char '\n'
                        |> List.map String.trim
                        |> List.find_opt (fun line -> line <> "")
                    | Error _ -> None
                  in
                  let once () =
                    match preferred with
                    | Some ref when ref <> primary -> (
                        match attempt ref with
                        | Some _ as title -> title
                        | None -> attempt primary)
                    | _ -> attempt primary
                  in
                  (* The free gateway refuses a second concurrent
                     request beside the turn (429 quota shape), so
                     a failed title attempt retries after the turn
                     settles instead of giving up untitled. *)
                  let rec retry delays =
                    match once () with
                    | Some _ as title -> title
                    | None -> (
                        match delays with
                        | [] -> None
                        | delay :: rest ->
                            Unix.sleepf delay;
                            if not (Session.is_exact_root_fallback session)
                            then None
                            else retry rest)
                  in
                  let title = retry [ 5.; 10.; 20. ] in
                  match title with
                  | Some raw ->
                      let title = Message.truncate_title (String.trim raw) in
                      let still_untitled =
                        Session.is_exact_root_fallback session
                      in
                      (* The title thread outlives the turn: only
                         write back when this exact session object
                         is still the stored one, so a deleted or
                         replaced session is not resurrected by
                         persist. *)
                      let still_stored =
                        match Session_store.get ctx.store session.Session.id with
                        | Some stored -> stored == session
                        | None -> false
                      in
                      if title <> "" && still_untitled && still_stored then begin
                        session.Session.title <- Some title;
                        Session.touch session;
                        persist_session ctx session
                      end
                  | None -> ()
                with _ -> ());
               Mutex.lock title_mutex;
               Hashtbl.remove title_in_flight session.Session.id;
               Mutex.unlock title_mutex)
             ())
  | _ -> ()

(* Serve SSE producer (set by serve_with_events): the whole serve
   turn publishes through it (execution/status/step/text/reasoning/
   tool events on the SSE bus, publish-stream-event.ts). *)
let serve_event_producer : Server_events.t option ref = ref None

(* stream_turn's result is a bare message for its many surfaces;
   the structured SessionError (type/status/retryAfterMs) parks
   here per session for the surface that settles the turn: serve
   wake records it on the idle marker, run puts it in the json
   error line, TUI/mini settle the assistant message with it,
   ACP reports it as service-failure data. *)
let last_turn_errors : (string, Message.error) Hashtbl.t = Hashtbl.create 8

let session_error (error : Message.error) : Message.error =
  let starts prefix =
    String.length error.type_ >= String.length prefix
    && String.sub error.type_ 0 (String.length prefix) = prefix
  in
  if
    starts "provider." || starts "compaction." || starts "tool."
    || List.mem error.type_ [ "unknown"; "aborted" ]
  then error
  else
    { error with type_ = Runner_provider.session_error_type error.type_ }

let stash_turn_error session_id error =
  Hashtbl.replace last_turn_errors session_id (session_error error)

let take_turn_error session_id message =
  match Hashtbl.find_opt last_turn_errors session_id with
  | Some error when error.Message.message = message ->
      Hashtbl.remove last_turn_errors session_id;
      Some error
  | _ -> None

(* runner/retry.ts decide: the session.retry plugin hook sees
   every policy decision, proposed or not, and may refuse it,
   flip it, or override the delay. Shared by step retries and
   compaction deliver() retries (compaction.ts policy input:
   agent/model are the session context's). *)
let retry_hook_decision ctx ~session_id ~agent_id ~model ~attempt ~error
    ?body ~retry ~delay_ms () =
  (* Built-in provider retry hooks (plugin/provider/*.ts), applied
     before external session.retry plugins as in the original
     registration order: Claude Agent never replays a turn;
     ChatGPT token-sharing refusal codes in the response body are
     terminal; Google AI Plan transient 503/504 gets exactly two
     retries at 2s/4s; Google/Snowflake 401 at the first retry
     force-refreshes the saved OAuth credential and replays once
     immediately (Snowflake refresh failure is fatal in the
     original, so it propagates; Google's is swallowed). *)
  let contains haystack needle =
    let h = String.length haystack and n = String.length needle in
    let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
    n = 0 || go 0
  in
  let active_oauth integration_id method_id =
    match Credential.active_entry ctx.credentials integration_id with
    | Some ({ Credential.value = Credential.OAuth { method_id = actual; _ }; _ } as entry)
      when actual = method_id ->
        Some entry
    | _ -> None
  in
  let force_refresh integration_id method_id ~fatal =
    match (!oauth_env_hook, active_oauth integration_id method_id) with
    | Some build, Some entry -> (
        let rejected =
          match entry.Credential.value with
          | Credential.OAuth { access; _ } -> Some access
          | _ -> None
        in
        (* Stale check: another process/turn may already have
           refreshed past the rejected token. *)
        match Credential.get ctx.credentials entry.id with
        | Some current
          when (match current.Credential.value with
                | Credential.OAuth { access; _ } -> Some access <> rejected
                | _ -> false) ->
            true
        | _ -> (
            match
              Oauth_exec.refresh_impl (build ctx) ~integration_id
                entry.Credential.value
            with
            | Some (Ok value) -> (
                (* Persist before touching the in-memory copy: a
                   failed write must not report a refreshed
                   credential the database does not hold. *)
                match ctx.wired with
                | Some wired -> (
                    match
                      Store_wiring.credential_update wired entry.id ~value ()
                    with
                    | Ok _ ->
                        ignore
                          (Credential.update ctx.credentials entry.id ~value
                             ());
                        true
                    | Error error ->
                        if fatal then
                          failwith (Store_wiring.error_to_string error)
                        else false)
                | None ->
                    ignore
                      (Credential.update ctx.credentials entry.id ~value ());
                    true)
            | Some (Error message) ->
                if fatal then failwith message else false
            | None -> false))
    | _ -> false
  in
  let provider_id = model.Message.providerID in
  let retry, delay_ms =
    if provider_id = "claude-agent" then (false, delay_ms)
    else if
      provider_id = "openai"
      && Option.is_some (active_oauth "openai" "chatgpt-token-sharing")
      &&
      match body with
      | Some body ->
          List.exists (contains body)
            [
              "subscription_sharing_usage_limit_exceeded";
              "subscription_sharing_workplace_individual_usage_limit_exceeded";
              "subscription_sharing_user_not_eligible";
              "subscription_sharing_unsupported_capability";
              "subscription_sharing_route_not_supported";
              "subscription_sharing_invalid_user";
              "chatpass_v2_scope_not_authorized";
              "chatpass_v2_invalid_authorization_context";
            ]
      | None -> false
    then (false, delay_ms)
    else if
      provider_id = "google-ai-plan" && retry
      && List.mem error.Message.status [ Some 503; Some 504 ]
    then
      if attempt > 3 then (false, delay_ms)
      else (true, 2000 lsl (attempt - 2))
    else if
      provider_id = "google-ai-plan" && error.Message.status = Some 401
      && attempt = 2
      && force_refresh "google-ai-plan" "google" ~fatal:false
    then (true, 0)
    else if
      provider_id = "snowflake-cortex" && error.Message.status = Some 401
      && attempt = 2
      && Sys.getenv_opt "SNOWFLAKE_CORTEX_TOKEN" = None
      && Sys.getenv_opt "SNOWFLAKE_CORTEX_PAT" = None
      && force_refresh "snowflake-cortex" "browser" ~fatal:true
    then (true, 0)
    else (retry, delay_ms)
  in
  let proposed = if retry then Some delay_ms else None in
  match ctx.plugin_wiring with
  | Some wiring
    when Plugin_wiring.has_hook_point wiring ~domain:"session"
           ~name:"retry" -> (
      let event =
        Json.Object
          [
            ("sessionID", Json.String session_id);
            ("agent", Json.String agent_id);
            ( "model",
              Session_cmd.json_of_message_json
                (Message_json.model_ref_to_json model) );
            ( "error",
              let base =
                Session_cmd.json_of_message_json
                  (Message_json.error_to_json (session_error error))
              in
              match (base, body) with
              | Json.Object fields, Some body ->
                  Json.Object
                    (fields
                    @ [
                        ( "response",
                          Json.Object [ ("body", Json.String body) ] );
                      ])
              | _ -> base );
            ("attempt", Json.Number (string_of_int attempt));
            ( "decision",
              if retry then
                Json.Object
                  [
                    ("retry", Json.Bool true);
                    ("delay", Json.Number (string_of_int delay_ms));
                  ]
              else Json.Object [ ("retry", Json.Bool false) ] );
          ]
      in
      match
        Plugin_wiring.trigger wiring ~domain:"session" ~name:"retry" event
      with
      | Error _ -> proposed
      | Ok edited -> (
          match Json.find "decision" edited with
          | Some decision -> (
              match Json.find "retry" decision with
              | Some (Json.Bool false) -> None
              | Some (Json.Bool true) ->
                  Session_runner.apply_retry_hook ~delay_ms
                    (Some
                       (match Json.find "delay" decision with
                        | Some (Json.Number text) ->
                            Option.value (float_of_string_opt text)
                              ~default:(float_of_int delay_ms)
                        | _ -> float_of_int delay_ms))
              | _ -> proposed)
          | None -> proposed))
  | _ -> proposed

let rec stream_turn ?ask ?on_retry ?(settle_final = false) ctx ~session
    ~agent_id ~model ~emit =
  (* One drain per session: a concurrent turn for the same
     session (background-child notice resume, goal synthetic,
     second surface) coalesces into the active drain instead of
     running a second turn over a divergent history snapshot.
     The admitted message is already in the session and the
     active drain reloads history each step, so it is seen, not
     lost. Re-entry on the owning thread (wake drain already
     registered) runs as before and does not finish the drain. *)
  let claim = Session_execution.claim_drain session.Session.id in
  if claim = Session_execution.Busy then Ok ()
  else
    (* Transport-level interrupt: the streaming read polls this
       check every 50ms and aborts the response, so serve/ACP/
       run interrupts land mid-stream, not only at step
       boundaries (the TUI registers its own flag; chain it). *)
    let previous_interrupt_check = Provider_transport.interrupt_check () in
    Provider_transport.set_interrupt_check
      (Some
         (fun () ->
           Session_execution.is_interrupted session.Session.id
           ||
           match previous_interrupt_check with
           | Some check -> check ()
           | None -> false));
    Fun.protect
      ~finally:(fun () ->
        Provider_transport.set_interrupt_check previous_interrupt_check;
        if claim = Session_execution.Owned then
          Session_execution.finish_drain session.Session.id)
      (fun () ->
        (* Identity: id-keyed lookups during the turn (compaction,
           goal, subagent) must resolve to this live object, the
           one carrying the admitted prompt -- not a store copy
           reloaded from DB. *)
        (match Session_store.get ctx.store session.Session.id with
         | Some recorded when recorded == session -> ()
         | _ -> ignore (Session_store.put ctx.store session));
        (* Admitted inbox items (background notices, resume:false
           prompts) land in history before the turn reads it. *)
        session.Session.time_busy <- Some (Message.now_ms ());
        if Session_deep.promote_inbox ~reach:`Input ctx.deep session > 0 then
          persist_session ctx session;
        maybe_generate_title ctx ~session ~model;
        let emit =
          match (!acp_child_emit_hook, acp_child_of ctx session) with
          | Some hook, Some (root_session_id, child) -> (
              match
                hook ~root_session_id child
                  ~cwd:session.Session.location.directory
              with
              | Some child_emit -> child_emit
              | None -> emit)
          | _ -> emit
        in
        (* Goal watchdog: execution events arm/disarm the wait
           timer and pause on failure; a child turn touches the
           parent goal's timer. *)
        let goal_event event =
          match goal_of ctx with
          | Some goal ->
              Goal_wire.on_event goal ~session_id:session.Session.id event
          | None -> ()
        in
        goal_event `Execution_started;
        goal_event `Step_started;
        (* Callers that do not fold events themselves (subagent
           child, notice resume) ask the turn to settle its final
           assistant into its own session; otherwise the child's
           answer never lands in child history and its events
           pollute the parent fold. *)
        let collected = ref [] in
        let emit event =
          if settle_final then collected := event :: !collected;
          emit event
        in
        let result =
          stream_turn_depth ?ask ?on_retry ctx ~depth:0
            ~overflow_recovered:false ~session ~agent_id ~model ~emit
        in
        (match result with
         | (Ok () | Error "Step interrupted") when settle_final -> (
             match Turn.complete (Turn.fold (List.rev !collected)) with
             | Ok turn when turn.Turn.content <> [] ->
                 ignore
                   (Session.add_message session
                      (Message.assistant ~agent:agent_id ~model
                         ?error:
                           (match result with
                            | Error _ ->
                                Some
                                  {
                                    Message.type_ = "aborted";
                                    message = "Step interrupted";
                                    status = None;
                                    retryAfterMs = None;
                                  }
                            | Ok () -> None)
                         ?time_first_token:turn.Turn.time_first_token
                         ?time_streamed:turn.Turn.time_streamed
                         ~time_completed:(Message.now_ms ())
                         ~finish:
                           (Turn.finish_reason_to_string
                              turn.Turn.finish.reason)
                         ~tokens:turn.Turn.tokens turn.Turn.content));
                 persist_session ctx session
             | _ -> ())
         | _ -> ());
        goal_event `Step_ended;
        (match result with
         | Ok () -> goal_event `Execution_succeeded
         | Error _
           when Session_execution.is_interrupted session.Session.id ->
             goal_event (`Execution_interrupted "user")
         | Error message -> goal_event (`Execution_failed message));
        result)

(* Wake a session for an admitted prompt: run its turn beside the
   caller. A prompt admitted to the session whose turn is already
   running (codemode fetch from inside that turn) coalesces into
   the active drain, which reloads history each step. *)
and wake_session ctx ?current_session_id session_id =
  wake_session_ids ctx ?current_session_id ~inbox_ids:[] session_id

and wake_session_ids ctx ?current_session_id ~inbox_ids session_id =
  if current_session_id = Some session_id && inbox_ids = [] then ()
  else (
    let already = not (Session_execution.begin_drain session_id) in
    if already then begin
      Mutex.lock wake_mutex;
      let pending =
        Option.value (Hashtbl.find_opt wake_pending_inbox session_id)
          ~default:[]
      in
      Hashtbl.replace wake_pending_inbox session_id
        (pending @ if inbox_ids = [] then [ "" ] else inbox_ids);
      Mutex.unlock wake_mutex
    end;
    if not already then
      ignore
        (Thread.create
           (fun () ->
             (try
                match Session_store.get ctx.store session_id with
                | None -> ()
                | Some session ->
                    let agent_id =
                      Option.value session.Session.agent
                        ~default:(default_agent_id ctx)
                    in
                    let model =
                      Option.value session.Session.model
                        ~default:
                          (Option.value (default_model_ref ctx)
                             ~default:empty_model_ref)
                    in
                    let events = ref [] in
                    (* assistantMessageID is known at step start in
                       the original; pre-generate it so the bus
                       frames name the message that settles below.
                       Later steps rotate it in the publisher. *)
                    let assistant_message_id = Message.create_id () in
                    let publisher =
                      Option.map
                        (fun producer ->
                          (* step.ts Input: resolved credential,
                             catalog pricing, snapshot service. *)
                          (* Resolved.credentialID from the actual
                             route resolution: stored credential
                             only, env/configured/keyless/identity
                             carry none. *)
                          let credential_id =
                            Runner_routing.credential_id_of
                              (runner_config ctx)
                              {
                                Session_runner.session_id;
                                agent = agent_info ctx agent_id;
                                model;
                                step = 1;
                                attempt = 1;
                                last_step = false;
                                system = [];
                                history = [];
                              }
                          in
                          let costs =
                            match
                              Models_catalog.find_model ctx.catalog
                                model.providerID model.id
                            with
                            | Some info ->
                                List.map
                                  (fun (cost : Models_catalog.cost) ->
                                    {
                                      Session_usage.tier_context_size =
                                        Option.map float_of_int
                                          cost.tier_size;
                                      input = cost.input;
                                      output = cost.output;
                                      cache_read = cost.cache_read;
                                      cache_write = cost.cache_write;
                                    })
                                  info.cost
                            | None -> []
                          in
                          let snapshot =
                            ctx.config_wire.Config_wire.snapshot
                          in
                          Server_events.turn_publisher producer
                            ~session_id ~agent:agent_id ~model
                            ~assistant_message_id ?credential_id ~costs
                            ~capture_snapshot:(fun () ->
                              Snapshot.capture snapshot)
                            ~snapshot_files:(fun ~from ~to_ ->
                              match Snapshot.files snapshot ~from ~to_ with
                              | Ok files -> Some files
                              | Error _ -> None)
                            ())
                        !serve_event_producer
                    in
                    Option.iter
                      (fun publisher ->
                        Server_events.turn_begin publisher ~inbox_ids ())
                      publisher;
                    let acp_emit =
                      match !acp_wake_emit_hook with
                      | Some hook ->
                          hook ~session_id
                            ~cwd:session.Session.location.directory
                      | None -> None
                    in
                    let emit event =
                      events := event :: !events;
                      Option.iter (fun emit -> emit event) acp_emit;
                      match (publisher, event) with
                      | Some publisher, Turn.Step_start { index } ->
                          Server_events.turn_step_start publisher ~index
                      | Some publisher, event ->
                          Server_events.turn_publish_event publisher event
                      | None, _ -> ()
                    in
                    (match
                       stream_turn
                         ~ask:
                           (match !acp_ask_hook with
                            | Some ask -> ask
                            | None -> Permission.wait_reply)
                         ?on_retry:
                           (Option.map
                              (fun publisher ~attempt ~delay_ms ~error
                                   ~fresh_assistant ->
                                Server_events.turn_retry_scheduled
                                  publisher ~attempt ~delay_ms ~error
                                  ~fresh_assistant)
                              publisher)
                         ctx ~session ~agent_id ~model ~emit
                     with
                     | Ok () -> (
                         Option.iter
                           (fun publisher ->
                             Server_events.turn_finish publisher
                               ~outcome:(Ok ()))
                           publisher;
                         match
                           Turn.complete (Turn.fold (List.rev !events))
                         with
                         | Ok turn ->
                             ignore
                               (Session.add_message session
                                  (Message.assistant
                                     ?time_first_token:turn.time_first_token
                                     ?time_streamed:turn.time_streamed
                                     ~id:
                                       (match publisher with
                                        | Some publisher ->
                                            Server_events
                                            .turn_assistant_message_id
                                              publisher
                                        | None -> assistant_message_id)
                                     ~agent:agent_id ~model
                                     ~time_completed:(Message.now_ms ())
                                     ~finish:
                                       (Turn.finish_reason_to_string
                                          turn.finish.reason)
                                     ~tokens:turn.tokens turn.content));
                             Session_view.apply_execution session
                               ~now:(Message.now_ms ())
                               ~outcome:"succeeded" ~reason:"user"
                         | Error _ -> ())
                     | Error message ->
                         let typed_error =
                           take_turn_error session_id message
                         in
                         Option.iter
                           (fun publisher ->
                             Server_events.turn_finish publisher
                               ~outcome:
                                 (Error
                                    (Option.value typed_error
                                       ~default:
                                         (Message.error_of_message
                                            message))))
                           publisher;
                         Session.record_turn_failure ~agent:agent_id ~model
                           ?error:typed_error session message);
                    persist_session ctx session
              with _ -> ());
             Session_execution.finish_drain session_id;
             Mutex.lock wake_mutex;
             let pending =
               Option.value
                 (Hashtbl.find_opt wake_pending_inbox session_id)
                 ~default:[]
             in
             Hashtbl.remove wake_pending_inbox session_id;
             Mutex.unlock wake_mutex;
             if pending <> [] then
               wake_session_ids ctx ~inbox_ids:pending session_id)
           ()))

(* Code Mode execute host for this session: real agent()/llm() over
   child sessions (Codemode_agents_wire) and background-job notice
   delivery into the session, resuming it for another turn. *)
and ensure_codemode ?ask ?saved ctx (session : Session.t) ~agent_id
    ~(model : Message.model_ref) ~emit =
  let ask_fn =
    Option.value ask
      ~default:(fun request ->
        Permission.noninteractive_reply ~auto:false request)
  in
  let ask_ref =
    match Hashtbl.find_opt codemode_asks session.id with
    | Some existing ->
        existing := ask_fn;
        existing
    | None ->
        let created = ref ask_fn in
        Hashtbl.replace codemode_asks session.id created;
        created
  in
  (match Hashtbl.find_opt codemode_contexts session.id with
   | Some context ->
       context.Tool_loop.ask <- ask_fn;
       (match saved with
        | Some saved ->
            context.Tool_loop.saved <- saved;
            context.Tool_loop.permission_scope <-
              Some (project_id_of (session_directory session))
        | None -> ())
   | None -> ());
  Codemode_exec.set_notice_handler
    (fun ~session_id ~job_id ~status ~output ~error ->
      ignore
        (Codemode_agents_wire.deliver_notice ~store:ctx.store
           ~persist:(persist_session ctx)
           ~resume:(fun resumed ->
             ignore
               (stream_turn ~settle_final:true ctx ~session:resumed
                  ~agent_id:
                    (Option.value resumed.Session.agent
                       ~default:(default_agent_id ctx))
                  ~model:
                    (Option.value resumed.Session.model
                       ~default:empty_model_ref)
                  ~emit:(fun _ -> ())))
           ~session_id ~job_id ~status ?output ?error ()));
  let flags =
    Server_seed.resolve_flags ~channel:app_channel ctx.config_entries
  in
  let flag key =
    match List.assoc_opt key flags with
    | Some state -> state.Server_seed.enabled
    | None -> false
  in
  let mode : Codemode.mode =
    {
      full = flag "full_codemode";
      agents = flag "codemode_agents";
      repl = flag "codemode_repl";
      subagent = session.parentID <> None;
    }
  in
  (* wait-guidance.ts: wait offered with full codemode + codemode_wait
     and without subagent_join. *)
  let wait =
    mode.full && flag "codemode_wait" && not (flag "subagent_join")
  in
  if not (Hashtbl.mem codemode_hosts session.id) then (
    let generate ~model ~system ~prompt ~output =
      let model =
        match model with
        | Some model -> model
        | None ->
            Option.value (default_model_ref ctx) ~default:empty_model_ref
      in
      let prompt =
        match output with
        | None -> prompt
        | Some (output : Codemode_exec.output_schema) ->
            prompt
            ^ "\n\nAnswer with only a JSON value matching this schema:\n"
            ^ Json.to_string
                (Codemode_agents_wire.json_of_message output.json)
      in
      let text = Buffer.create 256 in
      let request : Session_runner.request =
        {
          session_id = session.id;
          agent = agent_info ctx agent_id;
          model;
          step = 1;
          attempt = 1;
          last_step = false;
          system =
            (match system with Some system -> [ system ] | None -> []);
          history = [ Message.user prompt ];
        }
      in
      match
        Runner_routing.stream
          ~on_event:(function
            | Turn.Text_delta { text = delta; _ } ->
                Buffer.add_string text delta
            | _ -> ())
          (runner_config ~session ~tools:[] ~kind:"generate" ctx)
          request
      with
      | Error error ->
          Error
            (Codemode_exec.call_error
               ~limit:
                 (Codemode_agents_wire.is_limit
                    error.Session_runner.error.type_)
               error.Session_runner.error.message)
      | Ok _ ->
          let text = Buffer.contents text in
          if output = None then Ok (Message.String text)
          else
            match Json.parse text with
            | Ok parsed ->
                let rec convert = function
                  | Json.Null -> Message.Null
                  | Json.Bool b -> Message.Bool b
                  | Json.Number raw -> (
                      match int_of_string_opt raw with
                      | Some n -> Message.Int n
                      | None -> Message.Float (float_of_string raw))
                  | Json.String s -> Message.String s
                  | Json.Array items ->
                      Message.Array (List.map convert items)
                  | Json.Object fields ->
                      Message.Object
                        (List.map (fun (k, v) -> (k, convert v)) fields)
                in
                Ok (convert parsed)
            | Error _ -> Ok (Message.String text)
    in
    let env : Codemode_agents_wire.env =
      {
        store = ctx.store;
        agents = ctx.agents;
        catalog = ctx.catalog;
        parent_id = session.id;
        depth_limit = subagent_depth_limit ctx;
        authorize =
          (fun agent ->
            let info = agent_info ctx agent_id in
            authorize_subagent
              ~policy:(policy_of info session)
              ~managed_fn:(fun () ->
                Managed_policy.statements_of_entries ctx.config_entries)
              ~session_id:session.id
              ~scope:(project_id_of (session_directory session))
              ~ask:(fun request -> !ask_ref request)
              ?saved
              ~on_save:(permission_saved_persist ctx session)
              {
                Tool_task.action = "subagent";
                resources = [ agent ];
                save = Some [ agent ];
              });
        run_turn =
          (fun child ->
            match
              stream_turn ~ask:(fun request -> !ask_ref request) ctx
                ~session:child
                ~agent_id:
                  (Option.value child.Session.agent ~default:"general")
                ~model:
                  (Option.value child.Session.model
                     ~default:empty_model_ref)
                ~emit
            with
            | Ok () -> Ok ()
            | Error message ->
                Error
                  (Codemode_exec.call_error
                     ~limit:(Codemode_agents_wire.is_limit message)
                     message));
        generate;
        persist = persist_session ctx;
        stop = (fun _ -> ());
      }
    in
    let hooks =
      tool_hooks_of ctx ~session ~agent:(agent_info ctx agent_id) ~emit
        ~run_child:(fun child ->
          stream_turn ~ask:(fun request -> !ask_ref request)
            ~settle_final:true ctx ~session:child
            ~agent_id:
              (Option.value child.Session.agent ~default:"general")
            ~model:
              (Option.value child.Session.model ~default:empty_model_ref)
            ~emit:(fun _ -> ()))
        ~ask:(fun request -> !ask_ref request) ?saved
        ~on_save:(permission_saved_persist ctx session) ()
    in
    let context =
      Tool_loop.make_context ~cwd:(session_cwd_directory session)
        ~location:(session_directory session)
        ~project_directory:
          (System_prompt.project_directory (session_directory session))
        ~subagent_join:(flag_of ctx "subagent_join")
        ~codemode_shell_timeout:(flag_of ctx "codemode_shell_timeout")
        ~wait_offered:wait
        ~session_id:session.id
        ~permission_scope:(project_id_of (session_directory session))
        ~policy:(policy_of (agent_info ctx agent_id) session)
        ~managed_fn:(fun () ->
          Managed_policy.statements_of_entries ctx.config_entries)
        ~ask:ask_fn ?saved
        ~formatter:ctx.formatter ?question_ask:hooks.question_ask
        ?subagent_handler:hooks.subagent_handler
        ?websearch_handler:hooks.websearch_handler
        ?skill_resolve:hooks.skill_resolve
        ?instruction_discover:hooks.instruction_discover
        ?wait_handler:hooks.wait_handler ?cancel_handler:hooks.cancel_handler
        ?env_secret_handler:hooks.env_secret_handler
        ?shell_env:hooks.shell_env ?redactor:hooks.redactor
        ?namespace_handler:hooks.namespace_handler
        ?media_handler:hooks.media_handler
        ?cd_handler:hooks.cd_handler
        ?classify_handler:hooks.classify_handler
        ~todo_enabled:(flag_of ctx "todo")
        ~full_codemode:(flag_of ctx "full_codemode")
        ~tool_output:ctx.config_wire.Config_wire.tool_output
        ~shell_select:ctx.config_wire.Config_wire.shell ~agent_id
        ~home:(Global_paths.current ()).home
        ~simulated_tools:
          (simulated_permission_list (snd (simulated_tools_snapshot ())))
        ?simulated_handler:
          (simulated_dynamic_handler ~session_id:session.id ~agent_id
             ~message_id:"" ~progress:(fun _ -> ()))
        ()
    in
    let handler =
      Codemode_exec.registry_handler
        ?agents:
          (if mode.agents then Some (Codemode_agents_wire.handler env)
           else None)
        context
    in
    (* fetch.ts fetchOpencode: the in-process API, gated by the
       opencode_api flag (disabled message otherwise), with
       x-opencode-directory injected for the session directory. *)
    let codemode_api (request : Codemode_exec.api_request) =
      let flags =
        Server_seed.resolve_flags ~channel:app_channel ctx.config_entries
      in
      let enabled =
        match List.assoc_opt "opencode_api" flags with
        | Some state -> state.Server_seed.enabled
        | None -> false
      in
      if not enabled then
        Error
          (Codemode_exec.diagnostic "ExecutionFailure"
             Codemode.api_disabled_message)
      else
        let directory = session_directory session in
        let headers =
          Codemode_fetch.opencode_headers ~directory
            ~path:request.api_path request.api_headers
        in
        let path, query =
          match String.index_opt request.api_path '?' with
          | Some i ->
              ( String.sub request.api_path 0 i,
                String.sub request.api_path (i + 1)
                  (String.length request.api_path - i - 1)
                |> String.split_on_char '&'
                |> List.filter_map (fun pair ->
                       match String.index_opt pair '=' with
                       | Some j ->
                           Some
                             ( Http_server.percent_decode
                                 (String.sub pair 0 j),
                               Http_server.percent_decode
                                 (String.sub pair (j + 1)
                                    (String.length pair - j - 1)) )
                       | None -> Some (Http_server.percent_decode pair, "")) )
          | None -> (request.api_path, [])
        in
        let server_ctx =
          Server_handlers.make_context ~directory
            ~project_id:(project_id_of directory) ~version
            ~project_worktree:(project_worktree_of ctx)
            ~deep:ctx.deep
            ~prompt_wake:(wake_session ctx ~current_session_id:session.id)
            ~compaction_wake:(fun session_id ->
              match !compaction_wake_ctx_hook with
              | Some wake -> wake ctx session_id
              | None -> (
                  match !compaction_wake_hook with
                  | Some wake -> wake session_id
                  | None -> ()))
            ~skill_registry:(fun ~directory -> skills_of ~directory ctx)
            ~skill_resolve:(fun ~directory id ->
              match
                List.find_opt
                  (fun (skill : Instructions.skill) -> skill.id = id)
                  (skills_of ~directory ctx)
              with
              | Some _ as found -> Ok found
              | None -> (
                  match mcp_skill_registry () with
                  | None -> Ok None
                  | Some registry -> (
                      match Mcp_skill.resolve registry id with
                      | Error message -> Error message
                      | Ok None -> Ok None
                      | Ok (Some resolved) ->
                          Ok
                            (List.find_opt
                               (fun (skill : Instructions.skill) ->
                                 skill.id = resolved)
                               (Mcp_skill.skills registry)))))
            ~config_entries:(Server_seed.entries_json ctx.config_entries)
            ~persist_session:(persist_session ctx)
            ctx.store
        in
        let response =
          Http_server.handle ~handler:(Server_handlers.handler server_ctx)
            {
              Http_server.method_ = request.api_method;
              path;
              query;
              headers;
              body = Option.value request.api_body ~default:"";
            }
        in
        Ok
          {
            Codemode_exec.api_status = response.status;
            api_status_text = Http_server.reason response.status;
            api_response_headers = response.headers;
            api_response_body = response.body;
          }
    in
    (* tool.ts snapshot: hidden (model policy) and whole-tool
       permission-denied tools never enter the Code Mode inventory,
       so the runtime catalog/search cannot offer them. The host is
       cached per session, as are its mode/gates. *)
    let policy = policy_of (agent_info ctx agent_id) session in
    let host =
      Codemode_exec.spawn ~api:codemode_api
        ~entries:
          (Codemode_exec.registry_entries ~mode
             ~input_schemas:Runner_provider.tool_schemas
             ~output_schemas:Runner_provider.tool_output_schemas
             ~subagent_join:(flag_of ctx "subagent_join")
             ~codemode_shell_timeout:(flag_of ctx "codemode_shell_timeout")
             ~shell_name:
               (Shell_select.name
                  (Shell_select.resolve_service
                     ctx.config_wire.Config_wire.shell Shell_select.Compat))
             ~gates:(namespace_gates ctx)
             ~artifact_description:
               (artifact_description_of ctx)
             ~image:(media_available ctx "image")
             ~video:(media_available ctx "video")
             ~machines:(flag_of ctx "machines")
             ~decision:(media_models ctx "decision" <> [])
             ~hidden:
               (Codemode.model_tools_hidden
                  ?model:
                    (if model.Message.id = "" then None
                     else
                       match
                         Models_catalog.find_model ctx.catalog
                           model.providerID model.id
                       with
                       | Some info -> Some (info.id, info.model_id)
                       | None -> Some (model.id, model.id))
                  ~websearch:(websearch_available ctx)
                  ~full_codemode:mode.full ())
             ~denied_actions:
               (List.filter
                  (Permission.is_action_denied policy)
                  (List.map
                     (fun (d : Tool_loop.definition) -> d.permission_action)
                     Tool_loop.registry))
             ())
        ~handler ()
    in
    (* Durable agent()/shell phases and plugin execute hooks enter
       the execute path (codemode/tool.ts Host wiring): agent only
       under codemode_agents, shell over a session registry in the
       data shell directory, hooks from the plugin wiring when one
       is loaded. *)
    Codemode_exec.set_directory host (session_directory session);
    (match ctx.wired with
     | Some wired ->
         Codemode_exec.set_repl_db host (Store_wiring.db wired)
           ~agents:mode.agents
     | None -> ());
    if mode.agents then
      Codemode_exec.set_agent_durable host
        (Codemode_agents_wire.agent_durable env);
    let shell_registry =
      Shell_registry.make
        ~output_dir:
          (Filename.concat
             (Filename.concat (Global_paths.current ()).data
                Shell_registry.directory_name)
             (let project = project_id_of (session_directory session) in
              if project = "" then "global" else project))
        ~directory:(session_directory session) ()
    in
    Codemode_exec.register_shell_durable host
      (Codemode_exec.shell_durable_phases ~registry:shell_registry
         ~authorize:(fun (request : Tool_bash.permission_request) ->
           match
             Tool_loop.authorize_with_metadata context
               (Tool_loop.call ~id:"execute" ~name:"shell" Message.Null)
               ~action:request.action ~resources:request.resources
               ~metadata:request.metadata ~save:request.save ()
           with
           | true -> Ok ()
           | false -> Error ("Permission denied: " ^ request.action)
           | exception Tool_loop.Blocked_call blocked ->
               Error (Permission.blocked_message blocked)
           | exception Tool_loop.Corrected_call feedback -> Error feedback
           | exception Tool_loop.Declined_call ->
               Error Permission.permission_rejected_feedback)
         ~cwd:(session_cwd_directory session) ~session_id:session.id
         ~codemode_timeout:(flag_of ctx "codemode_shell_timeout")
         ~subagent_join:(flag_of ctx "subagent_join")
         ~shell:
           (Shell_select.resolve_service ctx.config_wire.Config_wire.shell
              Shell_select.Compat)
         ~max_lines:
           ctx.config_wire.Config_wire.tool_output.Tool_output.limits
             .max_lines
         ~max_bytes:
           (min
              ctx.config_wire.Config_wire.tool_output.Tool_output.limits
                .max_bytes (64 * 1024 * 1024))
         ~extra_env:
           (if flag_of ctx "env_secrets" then
              env_secret_resolved ~session ctx
            else [])
         ());
    Codemode_exec.set_fetch_permission host
      ~authorize:(fun ~url ~save ->
        match
          Tool_loop.authorize context
            (Tool_loop.call ~id:"execute" ~name:"webfetch" Message.Null)
            ~action:"webfetch" ~resources:[ url ] ~save:(Some save)
        with
        | true -> Ok ()
        | false -> Error ("Permission denied: webfetch")
        | exception Tool_loop.Blocked_call blocked ->
            Error (Permission.blocked_message blocked)
        | exception Tool_loop.Corrected_call feedback ->
            Error ("The user rejected fetching " ^ url ^ ": " ^ feedback)
        | exception Tool_loop.Declined_call ->
            Error Permission.permission_rejected_feedback)
      ~assert_not_denied:(fun ~url ~redirected_from:_ ->
        let request =
          Permission.make_request ~session_id:session.id ~action:"webfetch"
            ~resources:[ url ] ?scope:context.Tool_loop.permission_scope ()
        in
        match
          Permission.decide ?unattended:context.Tool_loop.unattended
            ~managed:(context.Tool_loop.managed ())
            ~policy:context.Tool_loop.policy
            ~saved:!(context.Tool_loop.saved) request
        with
        | Permission.Denied blocked ->
            Error (Permission.blocked_message blocked)
        | Permission.Allowed | Permission.Asking _ -> Ok ())
      ~api_authorize:(fun ~url ~method_ ~path ->
        (* fetch.ts fetchOpencode: shell rules for the equivalent
           `opencode api` command, saving what shell saves. *)
        match
          Tool_loop.authorize context
            (Tool_loop.call ~id:"execute" ~name:"shell" Message.Null)
            ~action:"shell"
            ~resources:
              [
                "opencode api " ^ String.lowercase_ascii method_ ^ " " ^ path;
              ]
            ~save:(Some [ "opencode *" ])
        with
        | true -> Ok ()
        | false -> Error "Permission denied: shell"
        | exception Tool_loop.Blocked_call blocked ->
            Error (Permission.blocked_message blocked)
        | exception Tool_loop.Corrected_call feedback ->
            Error ("The user rejected fetching " ^ url ^ ": " ^ feedback)
        | exception Tool_loop.Declined_call ->
            Error Permission.permission_rejected_feedback)
      ();
    (* bun.ts: Bun.file/Bun.write/Glob through FileAccess +
       permission, as the file tools ask. *)
    Codemode_exec.set_file_authorize host (fun ~action ~path ->
        let cwd = session_directory session in
        let access : File_access.context =
          {
            directory = cwd;
            (* Same internal boundary as the file tools: the cwd
               or the project worktree, not the cwd alone. *)
            project_directory = System_prompt.project_directory cwd;
            home = (Global_paths.current ()).home;
            environment_id = "local";
            type_following =
              (fun absolute ->
                try
                  match (Unix.stat absolute).Unix.st_kind with
                  | Unix.S_DIR -> Some File_access.Directory
                  | _ -> Some File_access.File
                with _ -> None);
            exists = Sys.file_exists;
            ready = true;
          }
        in
        let target = File_access.resolve access path in
        let ask ~action ~resources ~save =
          match
            Tool_loop.authorize context
              (Tool_loop.call ~id:"execute"
                 ~name:(if action = "edit" then "write" else "read")
                 Message.Null)
              ~action ~resources ~save
          with
          | true -> Ok ()
          | false -> Error ("Permission denied: " ^ action)
          | exception Tool_loop.Blocked_call blocked ->
              Error (Permission.blocked_message blocked)
          | exception Tool_loop.Corrected_call feedback -> Error feedback
          | exception Tool_loop.Declined_call ->
              Error Permission.permission_rejected_feedback
        in
        match File_access.external_directory_request [ target ] with
        | Some (ext_action, resources, save) -> (
            match ask ~action:ext_action ~resources ~save with
            | Error _ as error -> error
            | Ok () ->
                ask ~action ~resources:[ target.resource ]
                  ~save:(Some [ File_access.always target ]))
        | None ->
            ask ~action ~resources:[ target.resource ]
              ~save:(Some [ File_access.always target ]));
    (match ctx.plugin_wiring with
     | Some wiring ->
         Codemode_exec.set_hooks host
           (Plugin_wiring.codemode_hooks wiring ~session_id:session.id)
     | None -> ());
    Hashtbl.replace codemode_hosts session.id host;
    Hashtbl.replace codemode_contexts session.id context;
    Codemode_exec.register ~session_id:session.id ~mode host);
  (mode, wait)

and stream_turn_depth ?ask ?on_retry ctx ~depth ~overflow_recovered ~session
    ~agent_id ~model ~emit =
  (* advanceToStep boundary: a compaction control admitted since
     the last step owns this boundary before the model runs. *)
  Option.iter
    (fun boundary -> boundary ctx session.Session.id)
    !compaction_boundary_hook;
  (* resume(): a ready idle summary is taken before promoting
     the next prompt; the history load below picks it up. *)
  ignore
    (Option.fold !compaction_resume_hook ~none:false
       ~some:(fun resume -> resume ctx session.Session.id));
  (* runStep auto check: compact when due before the step; a
     failed auto compaction fails the step, a completed one is
     picked up by the history load below. *)
  match
    Option.fold !compaction_auto_hook ~none:(Ok ())
      ~some:(fun auto -> auto ctx session.Session.id)
  with
  | Error error ->
      stash_turn_error session.Session.id error;
      Error error.Message.message
  | Ok () ->
  (* precompute: near the ceiling a background summary starts
     before the step runs. *)
  Option.iter
    (fun precompute -> precompute ctx session.Session.id None)
    !compaction_precompute_hook;
  let ask_fn =
    Option.value ask
      ~default:(fun request ->
        Permission.noninteractive_reply ~auto:false request)
  in
  let saved = ref (permission_saved_load ctx session) in
  let mode, wait =
    ensure_codemode ~ask:ask_fn ~saved ctx session ~agent_id ~model
      ~emit
  in
  let agent = agent_info ctx agent_id in
  (* Tool.snapshot definitions for this session: execute appended
     unless policy denies it; structured_output only for a schema
     agent() child (codemode_agents plugin context hook). *)
  let flags =
    Server_seed.resolve_flags ~channel:app_channel ctx.config_entries
  in
  let flag key =
    match List.assoc_opt key flags with
    | Some state -> state.Server_seed.enabled
    | None -> false
  in
  let policy = policy_of agent session in
  let simulated_snapshot, simulated_tools = simulated_tools_snapshot () in
  let tools =
    Runner_provider.model_tools ~mode ~wait ~simulated:simulated_tools
      ?model:
        (if model.Message.id = "" then None
         else
           (* model-policy.ts usesPatch reads the catalog model's id
              and modelID; fall back to the selected ref's id. *)
           match
             Models_catalog.find_model ctx.catalog model.providerID
               model.id
           with
           | Some info -> Some (info.id, info.model_id)
           | None -> Some (model.id, model.id))
      ~todo_enabled:(List.mem "todowrite" (gated_tools_of ctx).Flag_service.registered)
      ~websearch:(websearch_available ctx)
      ~env_secrets:(flag "env_secrets")
      ~subagent_join:(flag "subagent_join")
      ~subagent_description:
        (Tool_task.Subagent.available_description ~registry:ctx.agents
           ~selected:agent
           (Tool_task.Subagent.description ~wait
              ~join:(flag "subagent_join") ()))
      ~delegate:
        (not (Permission.is_action_denied policy "subagent")
        && Tool_task.Subagent.depth_reached ~store:ctx.store
             ~limit:(subagent_depth_limit ctx) session
           = None)
      ~denied_actions:
        (List.filter
           (Permission.is_action_denied policy)
           (List.map
              (fun (d : Tool_loop.definition) -> d.permission_action)
              Tool_loop.registry))
      ?structured_schema:
        (if mode.agents then
           Option.map
             (fun (output : Codemode_exec.output_schema) -> output.json)
             (Codemode_agents_wire.expected_output session)
         else None)
      ~gates:(namespace_gates ctx)
      ~artifact_description:
        (artifact_description_of ctx)
      ~execute_denied:
        (Permission.is_action_denied
           (policy_of agent session)
           "execute")
      ~image:(media_available ctx "image")
      ~video:(media_available ctx "video")
      ~machines:(flag "machines")
      ~decision:(media_models ctx "decision" <> [])
      ~codemode_shell_timeout:(flag "codemode_shell_timeout")
      ~shell_name:
        (Shell_select.name
           (Shell_select.resolve_service ctx.config_wire.Config_wire.shell
              Shell_select.Compat))
      (* environment.local / local id: a workspace sandbox session
         (workspaceID set) registers neither move/worktree/
         cross-session nor machine/automation. *)
      ~local:(session.Session.location.workspaceID = None)
      ~local_id:(session.Session.location.workspaceID = None)
      ()
  in
  (* History is loaded fresh at every step (advanceToStep), not
     snapshotted at turn start: messages admitted mid-turn (steer
     prompt, background-child notice, goal synthetic, a landed
     compaction checkpoint) must reach the next step, and the
     intermediate assistant settled below is already in the
     session, so it appears exactly once. A snapshot made the
     model answer without the newest instruction. *)
  let load_history_count () =
    let promoted = Session_deep.promote_inbox ctx.deep session in
    (* runner/llm.ts loadContext: mode.repl + needsEmptyNotice +
       repl.isEmpty publishes the repl-reset synthetic once and
       reloads history with it. *)
    (if mode.Codemode.repl then
       let history = Session.history session in
       if Codemode_exec.needs_empty_notice history then
         let empty =
           match
             ( Hashtbl.find_opt codemode_hosts session.Session.id,
               ctx.wired )
           with
           | Some host, Some wired ->
               Codemode_exec.repl_is_empty host (Store_wiring.db wired)
                 ~session_id:session.Session.id
           | Some host, None ->
               (* No database: warm bindings are the whole state. *)
               Codemode_exec.bindings host ~session_id:session.Session.id
               = []
           | None, _ -> true
         in
         if empty then begin
           ignore
             (Session.add_message session
                (Message.synthetic
                   ~metadata:[ ("notice", Message.String "repl-reset") ]
                   ~description:"Code Mode REPL reset"
                   Codemode_exec.empty_notice));
           persist_session ctx session
         end);
    (* Window first, then the goal reminder: inserting the
       reminder into the full history put it before the
       compaction checkpoint, where the downstream window
       cut it -- after compaction the model forgot the goal. *)
    let windowed = Compaction.window_history (Session.history session) in
    ( (match goal_of ctx with
       | Some goal ->
           Goal_wire.context goal ~session_id:session.Session.id windowed
       | None -> windowed),
      promoted )
  in
  let load_history () = fst (load_history_count ()) in
  (* Multi-step tool loop (runner/llm.ts): each provider step's
     tool calls settle through Tool_loop (permission asks go to
     the surface [ask]: TUI footer, run noninteractive, serve
     pending reply), settled results emit as tool-result events
     and feed the next step's history until no continuation.
     Without this the turn ended at the first tool call and the
     UI sat on the running tool row forever. *)
  let hooks =
    tool_hooks_of ctx ~session ~agent ~emit
      ~run_child:(fun child ->
        stream_turn ~ask:ask_fn ~settle_final:true ctx ~session:child
          ~agent_id:
            (Option.value child.Session.agent ~default:"general")
          ~model:
            (Option.value child.Session.model ~default:empty_model_ref)
          ~emit:(fun _ -> ()))
      ~ask:ask_fn ~saved
      ~on_save:(permission_saved_persist ctx session) ()
  in
  let system =
    system_parts_for ~directory:(session_directory session) ~session ctx agent
  in
  (* Whether the attempt that just failed had produced output;
     overflow recovery is barred once it has (step.ts). *)
  let last_attempt_output = ref false in
  let rec step_loop step =
    (* Step boundary after the first: a compaction control
       admitted during the previous step, and the auto check,
       own this boundary before the model runs again. *)
    let boundary_error =
      if Session_execution.is_interrupted session.Session.id then
        Some
          {
            Message.type_ = "aborted";
            message = "Step interrupted";
            status = None;
            retryAfterMs = None;
          }
      else if step = 1 then None
      else begin
        Option.iter
          (fun boundary -> boundary ctx session.Session.id)
          !compaction_boundary_hook;
        match
          Option.fold !compaction_auto_hook ~none:(Ok ())
            ~some:(fun auto -> auto ctx session.Session.id)
        with
        | Ok () -> None
        | Error error -> Some error
      end
    in
    match boundary_error with
    | Some error ->
        stash_turn_error session.Session.id error;
        Error (Session_runner.provider_error error)
    | None ->
    let history, promoted = load_history_count () in
    (* runner/llm.ts: promoting new input resets the step
       allowance (a steer batch resets it once). *)
    let step = if promoted > 0 && step > 1 then 1 else step in
    let last_step =
      match agent.Agent.steps with
      | Some max -> step >= max
      | None -> false
    in
    let request : Session_runner.request =
      {
        session_id = session.Session.id;
        agent;
        model;
        step;
        attempt = 1;
        last_step;
        system;
        history =
          (if last_step then
             history
             @ [
                 Message.assistant_text ~agent:agent_id ~model
                   (match Codemode_agents_wire.expected_output session with
                    | Some _ ->
                        "This is your last step: only structured_output \
                         will run. Call structured_output now with your \
                         result."
                    | None -> Tool_loop.max_steps_prompt);
               ]
           else history);
      }
    in
    let events = ref [] in
    (* Step_start is emitted lazily with the first provider event:
       a model that fails resolution (unknown provider/model)
       errors before any step starts, so run prints no
       "> agent · model" header for it, matching the original. *)
    let step_started = ref false in
    let output_started = ref false in
    let emit_step event =
      (match event with
       | Turn.Text_start _ | Turn.Reasoning_start _
       | Turn.Tool_input_start _ | Turn.Tool_input_error _
       | Turn.Tool_call _ ->
           output_started := true
       | _ -> ());
      if not !step_started then begin
        step_started := true;
        emit (Turn.Step_start { index = step })
      end;
      events := event :: !events;
      emit event
    in
    (* runner/{step,retry}.ts: a retryable provider failure
       retries the step, RetryScheduled published before the
       wait. Before any output the same assistant message carries
       the retry; after output the partial assistant settles as
       failed and a fresh assistant takes the next attempt over
       history including the failed message. The session.retry
       plugin hook may refuse or override the delay
       (retry.ts decide). *)
    let retry_state : Session_runner.retry_state =
      Session_runner.fresh_retry_state ()
    in
    let retry_hook_decision ~attempt ~error ?body ~retry ~delay_ms () =
      retry_hook_decision ctx ~session_id:session.Session.id ~agent_id
        ~model ~attempt ~error ?body ~retry ~delay_ms ()
    in
    let rec attempt_loop attempt history =
      events := [];
      output_started := false;
      match
        (try
           Runner_routing.stream ~on_event:emit_step
             (runner_config ~session ~tools ctx)
             { request with attempt; history }
         with Provider_transport.Interrupted_stream ->
           Error
             (Session_runner.provider_error
                {
                  Message.type_ = "aborted";
                  message = "Step interrupted";
                  status = None;
                  retryAfterMs = None;
                }))
      with
      | Error error -> (
          last_attempt_output := !output_started;
          (* step.ts: retry proposed when retryable, or after
             output on an interrupted stream; context-overflow /
             payload / media failures never reach the hook. Every
             other failure advances the policy schedule and reaches
             the hook, which may flip an unproposed decision. *)
          let proposed =
            error.Session_runner.retryable
            || (!output_started
               && error.Session_runner.error.type_ = "incomplete-stream")
          in
          let excluded =
            List.mem error.Session_runner.error.type_
              [
                "context-overflow";
                "payload-too-large";
                "media-limit";
                "aborted";
              ]
          in
          if excluded then Error error
          else
            match
              Session_runner.retry_policy_decision retry_state
                { error with Session_runner.retryable = proposed }
            with
            | None -> Error error
            | Some decision -> (
                match
                  retry_hook_decision ~attempt:(attempt + 1)
                    ~error:error.Session_runner.error ?body:error.body
                    ~retry:decision.Session_runner.retry
                    ~delay_ms:decision.Session_runner.delay_ms ()
                with
                | None -> Error error
                | Some delay_ms ->
                    let fresh_assistant = !output_started in
                    let history =
                      if fresh_assistant then begin
                        (* Settle the partial assistant as failed;
                           the surface fold splits on the
                           Step_finish/Step_start pair below. *)
                        let partial =
                          Message.assistant ~agent:agent_id ~model
                            ~time_completed:(Message.now_ms ())
                            ~finish:"error"
                            ~error:(session_error error.error)
                            (Message.fail_unsettled_tools
                               (Turn.content
                                  (Turn.fold (List.rev !events))))
                        in
                        ignore (Session.add_message session partial);
                        persist_session ctx session;
                        emit
                          (Turn.Step_finish
                             {
                               index = step;
                               finish =
                                 {
                                   Turn.reason = Turn.Error;
                                   detail =
                                     Some error.Session_runner.error.message;
                                   raw = None;
                                 };
                               usage = None;
                               native = None;
                             });
                        step_started := false;
                        load_history ()
                      end
                      else history
                    in
                    Option.iter
                      (fun on_retry ->
                        on_retry ~attempt:(attempt + 1) ~delay_ms
                          ~error:(session_error error.error)
                          ~fresh_assistant)
                      on_retry;
                    (* runner/llm.ts Retry wait: an interrupt during
                       the wait settles the step instead of running
                       the next attempt (a retry-after can be
                       minutes). *)
                    let rec wait remaining_ms =
                      if Session_execution.is_interrupted session.Session.id
                      then false
                      else if remaining_ms <= 0 then true
                      else begin
                        Thread.delay
                          (float_of_int (min 50 remaining_ms) /. 1000.);
                        wait (remaining_ms - 50)
                      end
                    in
                    if wait delay_ms then
                      attempt_loop (attempt + 1) history
                    else
                      Error
                        (Session_runner.provider_error
                           {
                             Message.type_ = "aborted";
                             message = "Step interrupted";
                             status = None;
                             retryAfterMs = None;
                           })))
      | result -> result
    in
    match attempt_loop 1 history with
    | Error _ as error -> error
    | Ok _ -> (
        match Turn.complete (Turn.fold (List.rev !events)) with
        | Error message ->
            (* step.ts: no terminal finish is an incomplete-stream
               provider failure, never a silent success. *)
            Error
              (Session_runner.provider_error ~retryable:true
                 {
                   Message.type_ = "incomplete-stream";
                   message;
                   status = None;
                   retryAfterMs = None;
                 })
        | Ok turn
          when turn.finish.reason = Turn.Content_filter
               || turn.finish.reason = Turn.Unknown ->
            (* step.ts: content-filter / unknown finish never run
               tools; unsettled calls settle interrupted and the
               step fails (unknown is incomplete-stream). *)
            let error : Message.error =
              if turn.finish.reason = Turn.Content_filter then
                {
                  type_ = "provider.content-filter";
                  message =
                    Option.value turn.finish.detail
                      ~default:"The provider response was filtered.";
                  status = None;
                  retryAfterMs = None;
                }
              else
                {
                  type_ = "incomplete-stream";
                  message =
                    "The provider response ended with an unknown finish \
                     reason.";
                  status = None;
                  retryAfterMs = None;
                }
            in
            ignore
              (Session.add_message session
                 (Message.assistant ~agent:agent_id ~model
                    ~time_completed:(Message.now_ms ()) ~finish:"error"
                    ~error:(session_error error)
                    (Message.fail_unsettled_tools turn.content)));
            persist_session ctx session;
            Error
              (Session_runner.provider_error
                 ~retryable:(turn.finish.reason = Turn.Unknown)
                 error)
        | Ok turn ->
            let structured =
              Codemode_agents_wire.expected_output session
            in
            (* session.tool.progress: publish to the surface and
               keep the last metadata per call, so a failure
               settles with the progress snapshot merged under its
               own metadata (publish-stream-event failureSnapshot). *)
            let progress_by_id = Hashtbl.create 8 in
            let progress_mutex = Mutex.create () in
            let context =
              Tool_loop.make_context ~cwd:(session_cwd_directory session)
                ~location:(session_directory session)
                ~project_directory:
                  (System_prompt.project_directory
                     (session_directory session))
                ~subagent_join:(flag "subagent_join")
                ~codemode_shell_timeout:(flag "codemode_shell_timeout")
                ~wait_offered:wait
                ~session_id:session.Session.id
                ~permission_scope:(project_id_of (session_directory session))
                ~policy:
                  (policy_of agent session)
                ~managed_fn:(fun () ->
                  Managed_policy.statements_of_entries ctx.config_entries)
                ~saved ~ask:ask_fn ~last_step ~formatter:ctx.formatter
                ~on_save:(permission_saved_persist ctx session)
                ~progress:(fun ~id metadata ->
                  Mutex.lock progress_mutex;
                  Hashtbl.replace progress_by_id id metadata;
                  Mutex.unlock progress_mutex;
                  emit (Turn.Tool_progress { id; metadata }))
                ?question_ask:hooks.question_ask
                ?subagent_handler:hooks.subagent_handler
                ?websearch_handler:hooks.websearch_handler
                ?skill_resolve:hooks.skill_resolve
                ?instruction_discover:hooks.instruction_discover
                ?wait_handler:hooks.wait_handler
                ?cancel_handler:hooks.cancel_handler
                ?env_secret_handler:hooks.env_secret_handler
                ?shell_env:hooks.shell_env ?redactor:hooks.redactor
                ?namespace_handler:hooks.namespace_handler
                ?media_handler:hooks.media_handler
                ?cd_handler:hooks.cd_handler
                ?classify_handler:hooks.classify_handler
                ~todo_enabled:(flag_of ctx "todo")
                ~full_codemode:(flag_of ctx "full_codemode")
                ~tool_output:ctx.config_wire.Config_wire.tool_output
                ~shell_select:ctx.config_wire.Config_wire.shell
                ~agent_id:agent.Agent.id
                ~home:(Global_paths.current ()).home
                ~simulated_tools:
                  (simulated_permission_list simulated_tools)
                ?simulated_handler:
                  (simulated_handler_of simulated_snapshot
                     ~session_id:session.Session.id ~agent_id
                     ~message_id:""
                     ~progress:(fun metadata ->
                       emit
                         (Turn.Tool_progress
                            { id = "simulated"; metadata })))
                ?ends_turn_tool:
                  (Option.map (fun _ -> "structured_output") structured)
                ?structured_output:
                  (Option.map
                     (fun _ ->
                       Codemode_agents_wire.structured_output_handler
                         session)
                     structured)
                ()
            in
            let result = Tool_loop.settle_turn context turn in
            List.iter
              (fun (settled : Tool_loop.settled) ->
                emit
                  (Turn.Tool_result
                     {
                       id = settled.call.id;
                       name = settled.call.name;
                       namespace = None;
                       result =
                         (match
                            Tool_loop.tool_result_json settled
                          with
                          | Message.Object fields -> (
                              match List.assoc_opt "result" fields with
                              | Some result -> result
                              | None -> Message.Null)
                          | _ -> Message.Null);
                       providerExecuted = None;
                       native = None;
                       metadata =
                         (let own =
                            match settled.outcome with
                            | Tool_loop.Completed { metadata; _ } ->
                                metadata
                            | Tool_loop.Failed _ | Tool_loop.Declined ->
                                None
                          in
                          match
                            (Hashtbl.find_opt progress_by_id settled.call.id, own)
                          with
                          | None, own -> own
                          | Some progress, None -> Some progress
                          | Some progress, Some own ->
                              Some
                                (List.filter
                                   (fun (key, _) ->
                                     not (List.mem_assoc key own))
                                   progress
                                @ own));
                     }))
              result.settled;
            if result.declined then
              (* step.ts: a declined tool fails the step with
                 STEP_INTERRUPTED; the footer renders
                 "· interrupted" and suppresses the Error row. *)
              Error
                (Session_runner.provider_error
                   {
                     Message.type_ = "aborted";
                     message = "Step interrupted";
                     status = None;
                     retryAfterMs = None;
                   })
            else if result.needs_continuation then
              (* Consume settled results in order: duplicate call
                 ids in one step must not all take the first
                 result. *)
              let remaining_settled = ref result.settled in
              let settled_content =
                List.map
                  (function
                    | Message.Tool tool as content -> (
                        let rec take acc = function
                          | [] -> None
                          | (s : Tool_loop.settled) :: rest
                            when s.call.id = tool.id ->
                              remaining_settled := List.rev acc @ rest;
                              Some s
                          | s :: rest -> take (s :: acc) rest
                        in
                        match take [] !remaining_settled with
                        | Some s -> s.content
                        | None -> content)
                    | content -> content)
                  turn.content
              in
              let assistant =
                Message.assistant ~agent:agent.id ~model
                  ?time_first_token:turn.time_first_token
                  ?time_streamed:turn.time_streamed
                  ~time_completed:(Message.now_ms ())
                  ~finish:
                    (Turn.finish_reason_to_string turn.finish.reason)
                  ~tokens:turn.tokens settled_content
              in
              (* Intermediate step settles into the session (and
                 the store) now, as the original runner persists
                 each step message; the surface fold holds only
                 the final step, which the caller settles. *)
              ignore (Session.add_message session assistant);
              persist_session ctx session;
              step_loop (step + 1)
            else if turn.finish.reason = Turn.Length then
              (* runner/llm.ts OutputLimit: length without tool
                 continuation injects the synthetic continue prompt
                 and reruns the same step; three length finishes in
                 a row fail output-limit. *)
              let recent =
                Session.history session
                |> List.filter_map (function
                     | Message.User _ -> Some `User
                     | Message.Assistant { finish; _ } ->
                         Some (`Assistant finish)
                     | _ -> None)
                |> List.rev
              in
              let streak =
                match recent with
                | `Assistant (Some "length")
                  :: `Assistant (Some "length") :: _ -> 2
                | `Assistant (Some "length") :: _ -> 1
                | _ -> 0
              in
              if streak >= 2 then
                Error
                  (Session_runner.provider_error
                     {
                       Message.type_ = "output-limit";
                       message =
                         "Response still truncated after two output \
                          token limit continuations";
                       status = None;
                       retryAfterMs = None;
                     })
              else begin
                ignore
                  (Session.add_message session
                     (Message.assistant ~agent:agent.id ~model
                        ?time_first_token:turn.time_first_token
                        ?time_streamed:turn.time_streamed
                        ~time_completed:(Message.now_ms ())
                        ~finish:"length" ~tokens:turn.tokens
                        turn.content));
                ignore
                  (Session.add_message session
                     (Message.synthetic
                        "Your last response hit the output token limit \
                         (stop reason: length). Do not apologize, \
                         recap, or repeat yourself. Break the \
                         remaining work into smaller pieces."));
                persist_session ctx session;
                step_loop step
              end
            else Ok ())
  in
  match step_loop 1 with
  | Error error
    when (error.Session_runner.error.type_ = "context-overflow"
         || error.Session_runner.error.type_ = "payload-too-large")
         && not !last_attempt_output
         && not overflow_recovered
         && Option.fold !compaction_overflow_hook ~none:false
              ~some:(fun recover -> recover ctx session.Session.id) ->
      (* step.ts recoverOverflow: context-overflow and
         payload-too-large (after media trimming) compact and
         retry the step once, only before any output. *)
      stream_turn_depth ?ask ?on_retry ctx ~depth ~overflow_recovered:true
        ~session
        ~agent_id ~model ~emit
  | Error error ->
      stash_turn_error session.Session.id error.Session_runner.error;
      Error error.Session_runner.error.message
  | Ok _ ->
      (* Step boundary: consume a compaction control admitted
         during the step before going idle. *)
      Option.iter
        (fun boundary -> boundary ctx session.Session.id)
        !compaction_boundary_hook;
      (* Idle precompute: the session is about to go idle, which
         leaves the background summary time to finish; the cache
         window arms the idle timer. *)
      Option.iter
        (fun precompute ->
          precompute ctx session.Session.id
            (Some (Message.now_ms (), None)))
        !compaction_precompute_hook;
      (* Goal idle hook: judge the round; a synthetic continuation
         wakes the session for another turn, bounded by the goal
         round cap the judge loop itself enforces. *)
      (match goal_of ctx with
       | Some goal when depth < Goal.max_rounds ->
           let before = Session.count session in
           let background =
             (* experimental.idle background: own running
                shell/image/video jobs + own active child
                sessions (subagent); descendants excluded *)
             let jobs =
               Background_jobs.list session.Session.id
               |> List.filter_map
                    (fun (job : Background_jobs.job) ->
                      if job.status <> Background_jobs.Running then None
                      else
                        Some
                          {
                            Goal.kind =
                              (match job.kind with
                               | Background_jobs.Shell -> Goal.Shell
                               | Image -> Goal.Image
                               | Video -> Goal.Video);
                            session_id = session.Session.id;
                            command =
                              Option.value job.command ~default:"";
                          })
             in
             let children =
               Session_store.list ctx.store ~limit:500 ()
               |> List.filter_map (fun (child : Session.t) ->
                      if
                        child.parentID = Some session.Session.id
                        && (Session_execution.is_active child.id
                           || Session_deep.is_active ctx.deep child.id)
                      then
                        Some
                          {
                            Goal.kind = Goal.Subagent;
                            session_id = session.Session.id;
                            command = "";
                          }
                      else None)
             in
             jobs @ children
           in
           Goal_wire.idle goal ~session_id:session.Session.id
             ~background;
           if Session.count session > before then
             stream_turn_depth ?ask ?on_retry ctx ~depth:(depth + 1)
              ~overflow_recovered:false ~session ~agent_id ~model ~emit
           else Ok ()
       | _ -> Ok ())

(* Goal plugin real ops: kv storage, synthetic/prompt admission
   into the session store, judge generate through the same runner
   (collecting text, overflow mapped to the goal layer's
   ContextOverflow convention), compaction admission, rpc changed
   onto the server event bus when serving. *)
let goal_event_producer : Server_events.t option ref = ref None

(* Compaction execution (session/compaction.ts): the summary call
   runs through the same runner routing as a turn. The request is
   the unchanged conversation window (same system prefix as a
   normal turn, so the prompt cache is reused) with the summary
   prompt appended, or the flattened transcript when deliver()
   shrinks; usage is recorded with SessionUsage.record against
   the selected model's catalog cost. Events publish on the
   server bus when serving. One executor per context so wake
   coalescing sees the active drain. *)
let rec compaction_executor ctx =
  match !(ctx.compaction_executor) with
  | Some executor -> executor
  | None ->
      let executor = build_compaction_executor ctx in
      ctx.compaction_executor := Some executor;
      executor

and build_compaction_executor ctx =
  (* selectModel: compaction agent's model when configured, else
     the session model, else the default model. *)
  let compaction_agent_model =
    match Agent.resolve ctx.agents (Some "compaction") with
    | Some agent ->
        Option.map
          (fun (model : Model_ref.t) ->
            {
              Message.id = model.model_id;
              providerID = model.provider_id;
              variant = model.variant;
            })
          agent.Agent.model
    | None -> None
  in
  let model_of session_id =
    match compaction_agent_model with
    | Some _ as model -> model
    | None -> (
        match Session_store.get ctx.store session_id with
        | Some session -> session.Session.model
        | None -> None)
  in
  let limit_of (model : Message.model_ref) =
    let lookup provider_id model_id =
      Models_catalog.find_model ctx.catalog provider_id model_id
    in
    let info =
      if model.providerID <> "" && model.id <> "" then
        lookup model.providerID model.id
      else None
    in
    let info =
      match info with
      | Some _ as info -> info
      | None ->
          Option.bind (default_model_ref ctx) (fun default ->
              lookup default.providerID default.id)
    in
    match info with
    | Some info ->
        {
          Compaction.context = info.limit_context;
          input = Option.value info.limit_input ~default:0;
          output = info.limit_output;
        }
    | None -> { Compaction.context = 0; input = 0; output = 0 }
  in
  let output_cap : (string, int) Hashtbl.t = Hashtbl.create 8 in
  let last_provider_error : Session_runner.provider_error option ref =
    ref None
  in
  let summarize ~on_delta ~session_id ~messages =
    let session = Session_store.get ctx.store session_id in
    let agent_id =
      Option.value
        (Option.bind session (fun session -> session.Session.agent))
        ~default:(default_agent_id ctx)
    in
    let model =
      match model_of session_id with
      | Some model -> model
      | None -> (
          match default_model_ref ctx with
          | Some model -> model
          | None -> { Message.id = ""; providerID = ""; variant = None })
    in
    let text = Buffer.create 256 in
    let usage = ref None in
    let request : Session_runner.request =
      {
        session_id;
        agent = agent_info ctx agent_id;
        model;
        step = 1;
        attempt = 1;
        last_step = false;
        (* Same system prefix as the session's normal turn:
           the unchanged window then reuses the prompt cache. *)
        system =
          system_parts_for
            ?directory:(Option.map session_directory session)
            ?session ctx (agent_info ctx agent_id);
        history = messages;
      }
    in
    let recorded () =
      Option.map
        (fun (usage : Turn.usage) ->
          let costs =
            match
              Models_catalog.find_model ctx.catalog model.providerID
                model.id
            with
            | Some info ->
                List.map
                  (fun (cost : Models_catalog.cost) ->
                    {
                      Session_usage.tier_context_size =
                        Option.map float_of_int cost.tier_size;
                      input = cost.input;
                      output = cost.output;
                      cache_read = cost.cache_read;
                      cache_write = cost.cache_write;
                    })
                  info.cost
            | None -> []
          in
          Session_usage.record
            {
              Session_usage.non_cached_input_tokens =
                usage.nonCachedInputTokens;
              cache_read_input_tokens = usage.cacheReadInputTokens;
              cache_write_input_tokens = usage.cacheWriteInputTokens;
              output_tokens = usage.outputTokens;
              reasoning_tokens = usage.reasoningTokens;
              context_tokens = usage.contextTokens;
              cost_usd = usage.cost_usd;
              cost_source = usage.cost_source;
              native = [];
            }
            costs)
        !usage
    in
    (* Summary is a one-shot text request: no tools (a tool call
       reply would fail the template), compaction kind, and this
       session's fitOutput cap carried on the config only. *)
    let result =
      Runner_routing.stream
        ~on_event:(function
          | Turn.Text_delta { text = delta; _ } ->
              Buffer.add_string text delta;
              Option.iter (fun on_delta -> on_delta delta) on_delta
          | Turn.Step_finish { usage = reported; _ }
          | Turn.Finish { usage = reported; _ } ->
              Option.iter (fun reported -> usage := Some reported) reported
          | _ -> ())
        (runner_config ?session ~tools:[] ~kind:"compaction"
           ?output_cap:(Hashtbl.find_opt output_cap session_id)
           ctx)
        request
    in
    match result with
    | Ok _ ->
        Ok
          {
            Compaction_exec.text = Buffer.contents text;
            usage = recorded ();
          }
    | Error error ->
        last_provider_error := Some error;
        Error (error.Session_runner.error, recorded ())
  in
  (* Resolved model settings (model-resolver prepare): provider
     settings overlaid with the model's compaction/cache/encoding
     settings, then the variant's (a variant can't change the
     prompt cache). *)
  let settings_of (model : Message.model_ref) =
    match
      List.find_opt
        (fun (snapshot : Models_catalog.snapshot) ->
          snapshot.provider.id = model.providerID)
        ctx.catalog
    with
    | None -> None
    | Some snapshot -> (
        match
          List.find_opt
            (fun (info : Models_catalog.model_info) -> info.id = model.id)
            snapshot.models
        with
        | None -> snapshot.provider.settings
        | Some info ->
            let variant_settings =
              Option.bind model.variant (fun variant_id ->
                  List.find_opt
                    (fun (variant : Models_catalog.variant) ->
                      variant.id = variant_id)
                    info.variants
                  |> Option.map (fun (variant : Models_catalog.variant) ->
                         Models_catalog.omit_settings [ "cache" ]
                           variant.settings))
            in
            Runner_provider.merge_json_options
              [ snapshot.provider.settings;
                Models_catalog.model_settings info.settings;
                Option.join variant_settings ])
  in
  let native_of model =
    match Runner_provider.json_field "compaction" (settings_of model) with
    | Some (Json.Object fields) ->
        List.assoc_opt "type" fields = Some (Json.String "native")
    | _ -> false
  in
  let cache_ttl_of model =
    match Runner_provider.json_field "cache" (settings_of model) with
    | Some (Json.Object fields) -> (
        match List.assoc_opt "ttl" fields with
        | Some (Json.String ttl) -> Some ttl
        | _ -> None)
    | _ -> None
  in
  (* compactNatively: the unchanged window through the session
     model's route; retained user messages within keep precede a
     trigger checkpoint (recentUserMessages). *)
  let native_compact ~session_id ~messages ~keep ~budget:_ =
    let session = Session_store.get ctx.store session_id in
    let agent_id =
      Option.value
        (Option.bind session (fun session -> session.Session.agent))
        ~default:(default_agent_id ctx)
    in
    let model =
      match Option.bind session (fun session -> session.Session.model) with
      | Some model -> model
      | None -> (
          match default_model_ref ctx with
          | Some model -> model
          | None -> { Message.id = ""; providerID = ""; variant = None })
    in
    let request : Session_runner.request =
      { session_id;
        agent = agent_info ctx agent_id;
        model;
        step = 1;
        attempt = 1;
        last_step = false;
        system =
          system_parts_for
            ?directory:(Option.map session_directory session)
            ?session ctx (agent_info ctx agent_id);
        history = messages }
    in
    (* recentUserMessages over the window: task inputs only,
       skills stripped, media parts retained, sized shaped. *)
    let retained =
      Compaction.retained_window_json
        (List.map Compaction.entry_of_message messages)
        keep
    in
    match
      Runner_routing.compact_native
        (runner_config ?session ~kind:"compaction" ctx) request
        ~retained
    with
    | Ok (native_messages, usage) ->
        let recorded =
          Option.map
            (fun (usage : Turn.usage) ->
              let costs =
                match
                  Models_catalog.find_model ctx.catalog model.providerID
                    model.id
                with
                | Some info ->
                    List.map
                      (fun (cost : Models_catalog.cost) ->
                        { Session_usage.tier_context_size =
                            Option.map float_of_int cost.tier_size;
                          input = cost.input;
                          output = cost.output;
                          cache_read = cost.cache_read;
                          cache_write = cost.cache_write })
                      info.cost
                | None -> []
              in
              Session_usage.record
                { Session_usage.non_cached_input_tokens =
                    usage.nonCachedInputTokens;
                  cache_read_input_tokens = usage.cacheReadInputTokens;
                  cache_write_input_tokens = usage.cacheWriteInputTokens;
                  output_tokens = usage.outputTokens;
                  reasoning_tokens = usage.reasoningTokens;
                  context_tokens = usage.contextTokens;
                  cost_usd = usage.cost_usd;
                  cost_source = usage.cost_source;
                  native = [] }
                costs)
            usage
        in
        Ok { Compaction_exec.native_messages; usage = recorded }
    | Error error ->
        last_provider_error := Some error;
        Error (error.Session_runner.error, None)
  in
  Compaction_exec.create ~deep:ctx.deep ~store:ctx.store
    ~ops:
      {
        (Compaction_exec.default_ops ~summarize:(summarize ~on_delta:None)) with
        publish =
          (fun event ->
            (match event with
            | Compaction_exec.Compaction_ended { session_id; _ } -> (
                (* InstructionState.advanceEpoch on compaction end. *)
                match ctx.wired with
                | Some wired ->
                    ignore
                      (Sqlite_store.instruction_advance_epoch_current
                         (Store_wiring.db wired) session_id)
                | None -> ())
            | _ -> ());
            match !goal_event_producer with
            | Some producer ->
                Server_events.publish_compaction_event producer event
            | None -> ());
        persist = persist_session ctx;
        clear_media = Media_limit_wire.clear_session;
        settings = Compaction.settings_of_config ctx.config;
        model_of;
        limit_of;
        jobs = flag_of ctx "compaction_jobs";
        summarize_stream =
          Some
            (fun ~session_id ~messages ~on_delta ->
              summarize ~on_delta:(Some on_delta) ~session_id ~messages);
        native_of;
        native_compact;
        cache_ttl_of;
        credential_id_of =
          (fun model ->
            Runner_routing.credential_id_of (runner_config ctx)
              {
                Session_runner.session_id = "";
                agent = agent_info ctx (default_agent_id ctx);
                model;
                step = 1;
                attempt = 1;
                last_step = false;
                system = [];
                history = [];
              });
        idle_compaction = flag_of ctx "idle_compaction";
        system_of =
          (fun session_id ->
            let session = Session_store.get ctx.store session_id in
            let agent_id =
              match session with
              | Some session ->
                  Option.value session.Session.agent
                    ~default:(default_agent_id ctx)
              | None -> (default_agent_id ctx)
            in
            system_parts_for
              ?directory:(Option.map session_directory session)
              ?session ctx (agent_info ctx agent_id));
        tools_of =
          (fun _session_id ->
            (runner_config ctx).Runner_provider.tools
            |> List.map (fun (tool : Provider_openai.tool) ->
                   tool.name ^ tool.description
                   ^ Provider_openai.json_to_string tool.input_schema));
        classify_error =
          (fun error ->
            match !last_provider_error with
            | Some provider_error
              when provider_error.Session_runner.error == error ->
                provider_error
            | _ ->
                Session_runner.provider_error
                  ~retryable:
                    (List.mem error.Message.type_
                       [
                         "rate-limit";
                         "provider.rate-limit";
                         "internal";
                         "provider.internal";
                         "unknown";
                         "provider.unknown";
                         "incomplete-stream";
                         "timeout";
                         "network";
                         "provider.transport";
                       ])
                  error);
        output_cap;
        retry_hook =
          (fun ~session_id ~agent ~model ~attempt ~error ~delay_ms ->
            (* compaction_exec encodes an unproposed decision as a
               negative delay (see its retry_decision). *)
            retry_hook_decision ctx ~session_id ~agent_id:agent ~model
              ~attempt ~error
              ?body:
                (match !last_provider_error with
                 | Some provider_error
                   when provider_error.Session_runner.error == error ->
                     provider_error.body
                 | _ -> None)
              ~retry:(delay_ms >= 0) ~delay_ms:(abs delay_ms) ());
        (* Job.runningBackground: codemode + shell/image/video +
           subagent jobs, as OutstandingItem shapes. *)
        running_background =
          (fun () ->
            let codemode =
              Codemode_exec.all_running_jobs ()
              |> List.map (fun (job : Codemode_exec.job_info) ->
                     Message.Object
                       [ ("kind", Message.String "codemode");
                         ("sessionID", Message.String job.session_id);
                         ("jobID", Message.String job.id) ])
            in
            let media_shell =
              Background_jobs.all_running ()
              |> List.map (fun (job : Background_jobs.job) ->
                     match job.kind with
                     | Background_jobs.Shell ->
                         Message.Object
                           [
                             ("kind", Message.String "shell");
                             ("sessionID", Message.String job.session_id);
                             ("shellID", Message.String job.id);
                             ( "command",
                               Message.String
                                 (Option.value job.command ~default:"") );
                           ]
                     | Background_jobs.Image ->
                         Message.Object
                           [
                             ("kind", Message.String "image");
                             ("sessionID", Message.String job.session_id);
                             ( "path",
                               Message.String
                                 (Option.value job.path ~default:"") );
                             ( "model",
                               Message.String
                                 (Option.value job.model ~default:"") );
                           ]
                     | Background_jobs.Video ->
                         Message.Object
                           [
                             ("kind", Message.String "video");
                             ("sessionID", Message.String job.session_id);
                             ( "path",
                               Message.String
                                 (Option.value job.path ~default:"") );
                           ])
            in
            let subagents =
              with_subagent_jobs (fun () ->
                  Hashtbl.fold
                    (fun child_id job acc ->
                      if job.status = "running" then
                        Message.Object
                          [
                            ("kind", Message.String "subagent");
                            ("sessionID", Message.String job.parent_id);
                            ("childSessionID", Message.String child_id);
                            ("agent", Message.String job.agent);
                            ("description", Message.String job.description);
                          ]
                        :: acc
                      else acc)
                    subagent_jobs [])
            in
            codemode @ media_shell @ subagents);
      }

let publish_job_updated info =
  match !serve_event_producer with
  | Some producer ->
      Server_events.publish producer ~type_:"experimental.job.updated"
        ~data:(Json.Object [ ("info", info) ])
  | None -> ()

let () =
  Background_jobs.updated_hook :=
    Some (fun job -> publish_job_updated (Server_gap.job_json job));
  Codemode_exec.set_updated_handler (fun (event : Codemode_exec.job_event) ->
      publish_job_updated
        (Server_gap.codemode_job_json ~id:event.id
           ~session_id:event.session_id ~status:event.status
           ~started_at:event.started_at
           ~completed_at:event.completed_at));
  subagent_updated_hook := Some publish_job_updated;
  Server_gap.extra_job_items :=
    (fun () ->
      with_subagent_jobs (fun () ->
          Hashtbl.fold
            (fun child_id job acc ->
              if job.claimed then acc
              else subagent_job_json child_id job :: acc)
            subagent_jobs []));
  Server_gap.extra_job_cancel :=
    (fun id ->
      let cancelled_job =
        with_subagent_jobs (fun () ->
            match Hashtbl.find_opt subagent_jobs id with
            | Some job when job.status = "running" ->
                job.status <- "cancelled";
                job.completed_ms <-
                  Some (int_of_float (Unix.gettimeofday () *. 1000.));
                Some job
            | _ -> None)
      in
      match cancelled_job with
      | None -> false
      | Some job ->
          notify_subagent_updated id job;
          Background_jobs.cancel_session id;
          ignore (Session_execution.interrupt id);
          true);
  Background_jobs.notify_hook :=
    Some
      (fun job ->
        match !shell_notice_ctx with
        | None -> ()
        | Some ctx ->
            let state = Background_jobs.status_to_string job.status in
            let command = Option.value job.command ~default:"" in
            let text =
              Printf.sprintf
                "<background-result kind=\"shell\" id=\"%s\" state=\"%s\" command=\"%s\">\n%s\n</background-result>"
                job.id state command job.body
            in
            ignore
              (Session_deep.admit ctx.deep ~session_id:job.session_id
                 ~id:("msg_" ^ Message.Identifier.ascending ())
                 ~kind:"synthetic"
                 ~payload:
                   (Json.Object
                      [
                        ("text", Json.String text);
                        ( "description",
                          Json.String
                            (Option.value job.command ~default:"") );
                        ( "metadata",
                          Json.Object
                            ([
                               ("source", Json.String "shell");
                               ("shellID", Json.String job.id);
                               ("jobID", Json.String job.id);
                               ("state", Json.String state);
                             ]
                            @ !(job.notice_metadata)) );
                      ])
                 ~delivery:"steer" ~admitted_after:0);
            wake_for_notice ctx job.session_id);
  notice_wake_hook :=
    Some (fun ctx session_id -> wake_session ctx session_id);
  compaction_wake_ctx_hook :=
    Some
      (fun ctx session_id ->
        Compaction_exec.wake (compaction_executor ctx) ~session_id ());
  compaction_boundary_hook :=
    Some
      (fun ctx session_id ->
        Compaction_exec.wake (compaction_executor ctx) ~session_id ());
  compaction_auto_hook :=
    Some
      (fun ctx session_id ->
        match Compaction_exec.auto (compaction_executor ctx) ~session_id with
        | Compaction_exec.Failed error -> Error error
        | _ -> Ok ());
  compaction_precompute_hook :=
    Some
      (fun ctx session_id idle ->
        Compaction_exec.precompute (compaction_executor ctx) ~session_id
          ?idle ());
  compaction_resume_hook :=
    Some
      (fun ctx session_id ->
        Compaction_exec.resume (compaction_executor ctx) ~session_id);
  compaction_overflow_hook :=
    Some
      (fun ctx session_id ->
        match
          Compaction_exec.overflow (compaction_executor ctx) ~session_id
        with
        | Compaction_exec.Completed _ -> true
        | _ -> false)

(* session.compact admission + wake, shared by the goal plugin,
   the TUI session.compact command, and mini /compact: one
   pending compaction inbox item (staged revert commits first),
   then the drain consumes it and runs the summary now. *)
let compact_session_now ctx session_id =
  ignore
    (Cli_wire.compact_admission ~deep:ctx.deep ~store:ctx.store
       ~session_id);
  Compaction_exec.wake (compaction_executor ctx) ~session_id ();
  match Session_store.get ctx.store session_id with
  | Some session -> persist_session ctx session
  | None -> ()

(* TUI session.compact: optimistic queued divider is already on
   screen; admit first, busy turns drain at the steer boundary,
   idle wake runs off the UI thread so queued -> running shows. *)
let compact_session_tui ctx session_id =
  ignore
    (Cli_wire.compact_admission ~deep:ctx.deep ~store:ctx.store
       ~session_id);
  if
    Session_deep.is_active ctx.deep session_id
    || Session_execution.is_active session_id
  then ()
  else
    ignore
      (Thread.create
         (fun () ->
           Compaction_exec.wake (compaction_executor ctx) ~session_id ();
           match Session_store.get ctx.store session_id with
           | Some session -> persist_session ctx session
           | None -> ())
         ())

let build_goal ctx =
  let generate ~session_id ~prompt =
    let session = Session_store.get ctx.store session_id in
    let agent_id =
      Option.value
        (Option.bind session (fun session -> session.Session.agent))
        ~default:(default_agent_id ctx)
    in
    let model =
      match Option.bind session (fun session -> session.Session.model) with
      | Some model -> model
      | None -> (
          match default_model_ref ctx with
          | Some model -> model
          | None -> { Message.id = ""; providerID = ""; variant = None })
    in
    let text = Buffer.create 256 in
    let request : Session_runner.request =
      {
        session_id;
        agent = agent_info ctx agent_id;
        model;
        step = 1;
        attempt = 1;
        last_step = false;
        system = [];
        (* session.generate semantics: the judge prompt rides on
           the session's own history -- the template judges
           "evidence in the conversation above", so sending the
           prompt alone made the reviewer blind (and the
           overflow->compaction->re-judge path unreachable). *)
        history =
          (match session with
           | Some session -> Session.history session
           | None -> [])
          @ [ Message.user prompt ];
      }
    in
    match
      Runner_routing.stream
        ~on_event:(function
          | Turn.Text_delta { text = delta; _ } ->
              Buffer.add_string text delta
          | _ -> ())
        (runner_config ?session ~tools:[] ~kind:"generate" ctx) request
    with
    | Ok _ -> Ok (Buffer.contents text)
    | Error error ->
        if error.Session_runner.error.type_ = "context-overflow" then
          Error "ContextOverflow"
        else Error error.Session_runner.error.message
  in
  Cli_wire.goal_create ~store:ctx.store
    ~db:(Option.map Store_wiring.db ctx.wired)
    ~generate
    ~emit_changed:(fun ~session_id goal ->
      (match !acp_goal_hook with
       | Some hook -> hook ~session_id goal
       | None -> ());
      match !goal_event_producer with
      | Some producer ->
          Server_events.publish producer ~type_:"rpc.opencode.goal.changed"
            ~data:
              (Json.Object
                 [
                   ("sessionID", Json.String session_id);
                   ( "goal",
                     match goal with
                     | Some goal -> Goal.state_to_json goal
                     | None -> Json.Null );
                 ])
      | None -> ())
    ~persist:(persist_session ctx)
    ~compact:(fun ~session_id -> compact_session_now ctx session_id)

let () = goal_hook := Some build_goal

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
        | _ -> (
            match
              List.find_map
                (fun (snapshot : Models_catalog.snapshot) ->
                  if snapshot.provider.id = id then
                    Some snapshot.provider.name
                  else None)
                ctx.catalog
            with
            | Some name -> name
            | None -> id)
      in
      Auth_models.integration_of_store ~store:ctx.credentials ~id ~name
        ~env_names:(provider_env_names ctx id) ~getenv:Sys.getenv_opt
        ~shared:
          (Identity_wire.shared_groups
             ~entries:(Cli_wire.entries_configs ctx.config_entries)
             ~provider_id:id)
        ())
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
  | Some session -> (
      Run_cmd.set_structured_error None;
      match
        stream_turn
          ~ask:(fun permission_request ->
            let reply =
              Permission.noninteractive_reply ~auto:request.auto
                permission_request
            in
            (match reply with
             | Permission.Reject, _ ->
                 prerr_endline
                   ("\x1b[93m\x1b[1m! \x1b[0m"
                   ^ Permission.noninteractive_requested_message
                       permission_request)
             | _ -> ());
            reply)
          ctx ~session ~agent_id:request.agent
          ~model:(Option.value request.model ~default:empty_model_ref)
          ~emit
      with
      | Ok () -> Ok ()
      | Error message ->
          Run_cmd.set_structured_error
            (take_turn_error request.session_id message);
          Error message)

(* Worktree wiring (session-target.ts + handlers/worktree.ts):
   service over the current project checkout, config worktree
   directory applied, stored inventory seeded with the root. *)
let worktree_wiring ctx ~directory =
  let paths = Global_paths.current () in
  let project_id = project_id_of directory in
  let checkout =
    match Worktree.git_discover directory with
    | Some (top, _) -> top
    | None -> directory
  in
  let project =
    Cli_wire.worktree_project
      ~db:(Option.map Store_wiring.db ctx.wired)
      ~id:project_id ~worktree:checkout
  in
  let resolve_project id =
    if id = project_id then Some project else None
  in
  let wiring =
    match ctx.wired with
    | Some wired ->
        (* Stored inventory in the sqlite worktree table; the
           project row must exist first (worktree.project_id
           cascades from project). *)
        let db = Store_wiring.db wired in
        ignore
          (Sqlite_store.upsert_project db ~id:project_id
             ~worktree:checkout ());
        Worktree_wire.make_sqlite ~db ~data_dir:paths.data ~resolve_project
          ?config:(Worktree_wire.config_of ctx.config) ()
    | None ->
        Worktree_wire.make ~data_dir:paths.data ~resolve_project
          ?config:(Worktree_wire.config_of ctx.config) ()
  in
  Worktree_wire.seed_root wiring project;
  (wiring, project)

let () = worktree_wiring_hook := Some worktree_wiring

(* DialogWorkspaces project resolution by session projectID: the
   session directory may be gone (location recovery), so the
   checkout comes from the project row, not git discovery. *)
let workspace_wiring_for_session ctx (session : Session.t) =
  let paths = Global_paths.current () in
  let checkout =
    match ctx.wired with
    | Some wired -> (
        match
          Sqlite_store.get_project (Store_wiring.db wired)
            session.Session.projectID
        with
        | Ok (Some project) -> project.Sqlite_store.worktree
        | _ ->
            if
              Sys.file_exists session.Session.location.directory
              && Sys.is_directory session.Session.location.directory
            then
              match
                Worktree.git_discover session.Session.location.directory
              with
              | Some (top, _) -> top
              | None -> session.Session.location.directory
            else Sys.getcwd ())
    | None ->
        if
          Sys.file_exists session.Session.location.directory
          && Sys.is_directory session.Session.location.directory
        then session.Session.location.directory
        else Sys.getcwd ()
  in
  let project =
    Cli_wire.worktree_project
      ~db:(Option.map Store_wiring.db ctx.wired)
      ~id:session.Session.projectID ~worktree:checkout
  in
  let resolve_project id =
    if id = session.Session.projectID then Some project else None
  in
  let wiring =
    match ctx.wired with
    | Some wired ->
        let db = Store_wiring.db wired in
        ignore
          (Sqlite_store.upsert_project db ~id:session.Session.projectID
             ~worktree:checkout ());
        Worktree_wire.make_sqlite ~db ~data_dir:paths.data
          ~resolve_project
          ?config:(Worktree_wire.config_of ctx.config) ()
    | None ->
        Worktree_wire.make ~data_dir:paths.data ~resolve_project
          ?config:(Worktree_wire.config_of ctx.config) ()
  in
  if Sys.file_exists checkout && Sys.is_directory checkout then
    Worktree_wire.seed_root wiring project;
  (wiring, project)

(* session.move (handlers/session.ts move): idle or
   source-unavailable applies now, active takes inbox handoff,
   same-directory children follow. *)
let move_session_to ctx (session : Session.t) directory =
  let home =
    Option.value (Sys.getenv_opt "HOME")
      ~default:session.Session.location.directory
  in
  match
    Session_deep.resolve_destination
      ~session_directory:session.Session.location.directory ~home
      directory
  with
  | Error (Session_deep.Destination_not_found directory) ->
      Error ("Directory does not exist: " ^ directory)
  | Error (Session_deep.Destination_not_directory directory) ->
      Error ("Not a directory: " ^ directory)
  | Ok destination ->
      let rec move_one (sess : Session.t) =
        let here = sess.Session.location.directory in
        let source_unavailable = not (Sys.file_exists here) in
        if
          source_unavailable
          || not (Session_deep.is_active ctx.deep sess.Session.id)
        then begin
          Session_deep.apply_move ctx.deep ~session_id:sess.Session.id
            destination;
          sess.Session.projectID <- destination.project_id;
          sess.Session.location <-
            {
              Session.directory = destination.directory;
              workspaceID = destination.workspace_id;
            };
          sess.Session.subpath <- destination.subpath;
          persist_session ctx sess
        end
        else
          ignore
            (Session_deep.admit ctx.deep ~session_id:sess.Session.id
               ~id:(Message.create_id ()) ~kind:"move"
               ~payload:(Session_deep.move_payload destination)
               ~delivery:"steer" ~admitted_after:(Session.count sess));
        Session_store.children ctx.store sess.Session.id
        |> List.iter (fun listed ->
               if listed.Session.location.directory = here then
                 let child =
                   Option.value
                     (Session_store.get ctx.store (Session.id listed))
                     ~default:listed
                 in
                 move_one child)
      in
      move_one session;
      Ok session

(* run --server (run.ts execute over the client): prompt admitted
   on the server session, permission asks auto-replied, question
   forms cancelled with feedback, messages polled until the idle
   marker after our prompt, then rendered. *)
let run_signal_exit = ref 0

let run_remote ~endpoint ~(options : Run_cmd.options) ~sink ~directory ~piped =
  let base =
    let url = endpoint.Service.url in
    if String.length url > 0 && url.[String.length url - 1] = '/' then
      String.sub url 0 (String.length url - 1)
    else url
  in
  let headers =
    Service.auth_headers endpoint
    @ [ ("content-type", "application/json");
        ("x-opencode-directory", directory) ]
  in
  let request ~method_ path body =
    let curl_argv _config =
      [ "curl"; "-sS"; "-i"; "--max-time"; "30"; "-X"; method_ ]
      @ List.concat_map
          (fun (name, value) -> [ "-H"; name ^ ": " ^ value ])
          headers
      @ (match body with
         | Some _ -> [ "--data-binary"; "@-" ]
         | None -> [])
      @ [ base ^ path ]
    in
    match
      Http_engine.request ~method_ ~url:(base ^ path) ~headers ~body
        ~redirects:0 ~curl_argv
        ~deadline:(Unix.gettimeofday () +. 30.0)
        ()
    with
    | Error _ -> None
    | Ok collected -> (
        match Http_engine.split_head collected.raw with
        | Some (code, _headers, text) -> Some (code, text)
        | None -> None)
  in
  let json_request ~method_ path body =
    match request ~method_ path body with
    | Some (code, text) when code >= 200 && code < 300 ->
        if String.trim text = "" then Some Json.Null
        else (match Json.parse text with Ok json -> Some json | Error _ -> None)
    | _ -> None
  in
  let data_of json =
    match Json.find "data" json with Some data -> data | None -> json
  in
  let fail ?session_id message =
    Run_cmd.report_error ~sink ~format:options.Run_cmd.format ?session_id
      message;
    1
  in
  match Run_cmd.prepare_message options piped with
  | Error message -> fail message
  | Ok message -> (
      match Run_cmd.prepare_files ~directory options.Run_cmd.files with
      | Error message -> fail message
      | Ok file_parts ->
          let prompt_text =
            String.concat "\n\n"
              (message
              :: List.filter_map
                   (function
                     | Run_cmd.Text_file text -> Some text
                     | Run_cmd.Attachment _ -> None)
                   file_parts)
          in
          let files =
            List.filter_map
              (function
                | Run_cmd.Attachment { uri; name } ->
                    Some
                      (Json.Object
                         [ ("uri", Json.String uri);
                           ("name", Json.String name) ])
                | Run_cmd.Text_file _ -> None)
              file_parts
          in
          (* run.ts parseRunModel + session-target: the explicit -m
             model rides session.create and, for a resumed/forked
             session, session.switchModel before the prompt (same for
             --agent / switchAgent). Dropping it made run --server
             silently use the server default model. *)
          let model_result =
            match options.Run_cmd.model with
            | None | Some "" -> Ok None
            | Some value -> (
                match Model_ref.parse value with
                | Ok ref -> Ok (Some ref)
                | Error message -> Error message)
          in
          match model_result with
          | Error message -> fail message
          | Ok model_ref ->
          let model_json =
            match model_ref with
            | None -> None
            | Some ref ->
                Some
                  (Json.Object
                     ([ ("providerID", Json.String ref.Model_ref.provider_id);
                        ("id", Json.String ref.Model_ref.model_id) ]
                     @
                     match ref.Model_ref.variant with
                     | Some variant -> [ ("variant", Json.String variant) ]
                     | None -> []))
          in
          let session_id =
            match options.Run_cmd.session with
            | Some id when id <> "" -> Some id
            | _ ->
                if options.Run_cmd.continue_ then
                  match
                    json_request ~method_:"GET"
                      "/api/session?limit=50&order=desc" None
                  with
                  | Some json -> (
                      match data_of json with
                      | Json.Array (first :: _) -> (
                          match Json.find "id" first with
                          | Some (Json.String id) -> Some id
                          | _ -> None)
                      | _ -> None)
                  | None -> None
                else None
          in
          let session_id =
            match session_id with
            | Some id when not options.Run_cmd.fork -> Some id
            | Some id ->
                (* A failed remote fork is an error (None -> fail
                   "Session not found" below, like the local fork
                   path), never a silent continue in the original
                   session the user asked to fork away from. *)
                (match
                   json_request ~method_:"POST"
                     ("/api/session/" ^ id ^ "/fork")
                     (Some "{}")
                 with
                 | Some json -> (
                     match Json.find "id" (data_of json) with
                     | Some (Json.String forked) -> Some forked
                     | _ -> None)
                 | None -> None)
            | None -> (
                let payload =
                  Json.Object
                    ([ ("location",
                         Json.Object
                           [ ("directory", Json.String directory) ]) ]
                    @ (match options.Run_cmd.agent with
                       | Some agent -> [ ("agent", Json.String agent) ]
                       | None -> [])
                    @ (match model_json with
                       | Some model -> [ ("model", model) ]
                       | None -> [])
                    @
                    match options.Run_cmd.title with
                    | Some title -> [ ("title", Json.String title) ]
                    | None -> [])
                in
                match
                  json_request ~method_:"POST" "/api/session"
                    (Some (Json.to_string payload))
                with
                | Some json -> (
                    match Json.find "id" (data_of json) with
                    | Some (Json.String id) -> Some id
                    | _ -> None)
                | None -> None)
          in
          match session_id with
          | None -> fail "Session not found"
          | Some session_id ->
              let message_id = Message.create_id () in
              let payload =
                Json.Object
                  [ ("id", Json.String message_id);
                    ("text", Json.String prompt_text);
                    ("files", Json.Array files);
                    ("delivery", Json.String "steer") ]
              in
              (* noninteractive.ts lifecycle: switchAgent, then
                 switchModel, then admit the prompt. *)
              let switch path body =
                match request ~method_:"POST" path (Some (Json.to_string body)) with
                | Some (code, _) when code >= 200 && code < 300 -> Ok ()
                | Some (_, text) ->
                    let message =
                      match Json.parse text with
                      | Ok json -> (
                          match
                            Option.bind (Json.find "data" json)
                              (Json.find "message")
                          with
                          | Some (Json.String message) -> message
                          | _ -> (
                              match Json.find "message" json with
                              | Some (Json.String message) -> message
                              | _ -> text))
                      | Error _ -> text
                    in
                    Error message
                | None -> Error "request failed"
              in
              let switched =
                match options.Run_cmd.agent with
                | Some agent ->
                    switch
                      ("/api/session/" ^ session_id ^ "/agent")
                      (Json.Object [ ("agent", Json.String agent) ])
                | None -> Ok ()
              in
              let switched =
                match (switched, model_json) with
                | Ok (), Some model ->
                    switch
                      ("/api/session/" ^ session_id ^ "/model")
                      (Json.Object [ ("model", model) ])
                | result, _ -> result
              in
              (match switched with
               | Error message -> fail ~session_id message
               | Ok () -> (
              match
                 json_request ~method_:"POST"
                   ("/api/session/" ^ session_id ^ "/prompt")
                   (Some (Json.to_string payload))
               with
               | None -> fail ~session_id "Prompt was not promoted"
               | Some _ ->
                   let replied = Hashtbl.create 8 in
                   let rec poll () =
                     if !run_signal_exit <> 0 then begin
                       ignore
                         (request ~method_:"POST"
                            ("/api/session/" ^ session_id ^ "/interrupt")
                            (Some "{}"));
                       !run_signal_exit
                     end
                     else begin
                       (* permission asks: auto once / reject+warning *)
                       (match
                          json_request ~method_:"GET"
                            ("/api/session/" ^ session_id ^ "/permission")
                            None
                        with
                        | Some json -> (
                            match data_of json with
                            | Json.Array asks ->
                                List.iter
                                  (fun ask ->
                                    match Json.find "id" ask with
                                    | Some (Json.String id)
                                      when not (Hashtbl.mem replied id) ->
                                        Hashtbl.replace replied id ();
                                        let required =
                                          match Json.find "metadata" ask with
                                          | Some metadata ->
                                              Json.find "required" metadata
                                              = Some (Json.Bool true)
                                          | None -> false
                                        in
                                        let approve =
                                          options.Run_cmd.auto && not required
                                        in
                                        if not approve then begin
                                          let action =
                                            match Json.find "action" ask with
                                            | Some (Json.String a) -> a
                                            | _ -> ""
                                          in
                                          let resources =
                                            match Json.find "resources" ask with
                                            | Some (Json.Array items) ->
                                                String.concat ", "
                                                  (List.filter_map
                                                     Json.as_string items)
                                            | _ -> ""
                                          in
                                          sink.Run_cmd.stderr
                                            ("\x1b[93m\x1b[1m! \x1b[0mpermission \
                                              requested: "
                                            ^ action ^ " (" ^ resources
                                            ^ "); auto-rejecting\n")
                                        end;
                                        ignore
                                          (request ~method_:"POST"
                                             ("/api/session/" ^ session_id
                                             ^ "/permission/" ^ id ^ "/reply")
                                             (Some
                                                (Json.to_string
                                                   (Json.Object
                                                      ([ ("decision",
                                                           Json.String
                                                             (if approve
                                                              then "once"
                                                              else "reject")) ]
                                                      @
                                                      if approve then []
                                                      else
                                                        [ ("message",
                                                           Json.String
                                                             Permission
                                                             .permission_rejected_feedback)
                                                        ])))))
                                    | _ -> ())
                                  asks
                            | _ -> ())
                        | None -> ());
                       (* question forms: cancel with feedback *)
                       (match
                          json_request ~method_:"GET"
                            ("/api/session/" ^ session_id ^ "/form") None
                        with
                        | Some json -> (
                            match data_of json with
                            | Json.Array forms ->
                                List.iter
                                  (fun form ->
                                    match Json.find "id" form with
                                    | Some (Json.String id)
                                      when not (Hashtbl.mem replied id) ->
                                        Hashtbl.replace replied id ();
                                        let question =
                                          match Json.find "metadata" form with
                                          | Some metadata ->
                                              Json.find "kind" metadata
                                              = Some (Json.String "question")
                                          | None -> false
                                        in
                                        ignore
                                          (request ~method_:"DELETE"
                                             ("/api/session/" ^ session_id
                                             ^ "/form/" ^ id
                                             ^ if question then
                                                 "?message="
                                                 ^ question_cancelled_feedback
                                               else "")
                                             None)
                                    | _ -> ())
                                  forms
                            | _ -> ())
                        | None -> ());
                       match
                         json_request ~method_:"GET"
                           ("/api/session/" ^ session_id
                           ^ "/message?limit=200&order=asc")
                           None
                       with
                       | Some json -> (
                           match data_of json with
                           | Json.Array messages ->
                               let after =
                                 let rec go seen = function
                                   | [] -> []
                                   | m :: rest ->
                                       if seen then m :: go true rest
                                       else if
                                         Json.find "id" m
                                         = Some (Json.String message_id)
                                       then go true rest
                                       else go false rest
                                 in
                                 go false messages
                               in
                               let idle =
                                 List.find_opt
                                   (fun m ->
                                     Json.find "type" m
                                     = Some (Json.String "idle"))
                                   after
                               in
                               (match idle with
                                | None ->
                                    Thread.delay 0.2;
                                    poll ()
                                | Some idle ->
                                    let outcome =
                                      match Json.find "outcome" idle with
                                      | Some (Json.String o) -> o
                                      | _ -> "succeeded"
                                    in
                                    List.iter
                                      (fun m ->
                                        if
                                          Json.find "type" m
                                          = Some (Json.String "assistant")
                                        then
                                          match Json.find "content" m with
                                          | Some (Json.Array parts) ->
                                              List.iter
                                                (fun part ->
                                                  match
                                                    ( Json.find "type" part,
                                                      Json.find "text" part )
                                                  with
                                                  | Some (Json.String "text"),
                                                    Some (Json.String text)
                                                    when String.trim text <> ""
                                                    ->
                                                      if
                                                        options.Run_cmd.format
                                                        = Run_cmd.Json
                                                      then
                                                        sink.Run_cmd.stdout
                                                          (Json.to_string
                                                             (Json.Object
                                                                [ ("type",
                                                                   Json.String
                                                                     "text");
                                                                  ("timestamp",
                                                                   Json.Number
                                                                     (Int64
                                                                      .to_string
                                                                        (Message
                                                                         .now_ms
                                                                           ())));
                                                                  ("sessionID",
                                                                   Json.String
                                                                     session_id);
                                                                  ("part",
                                                                   part) ])
                                                          ^ "\n")
                                                      else
                                                        sink.Run_cmd.stdout
                                                          (String.trim text
                                                          ^ "\n")
                                                  | _ -> ())
                                                parts
                                          | _ -> ())
                                      after;
                                    if outcome = "succeeded" then 0
                                    else begin
                                      let message =
                                        match Json.find "error" idle with
                                        | Some error -> (
                                            match Json.find "message" error with
                                            | Some (Json.String m) -> m
                                            | _ -> "Session " ^ outcome)
                                        | None -> "Session " ^ outcome
                                      in
                                      fail ~session_id message
                                    end)
                           | _ ->
                               Thread.delay 0.2;
                               poll ())
                       | None ->
                           Thread.delay 0.2;
                           poll ()
                     end
                   in
                   poll ())))


let run_command args =
  if has_help args then begin
    print_string run_help;
    0
  end
  else if has_version args then print_version ()
  else
    match Run_cmd.parse args with
    | Error message -> error_exit run_help message
    | Ok options ->
        let ctx = load_context () in
        let sink : Run_cmd.sink =
          {
            (* process.stdout.write per event: flush each write so
               json/text consumers see events during a long turn. *)
            stdout =
              (fun text ->
                print_string text;
                flush stdout);
            stderr = prerr_string;
            is_tty = Unix.isatty Unix.stdout;
          }
        in
        (* SIGINT/SIGTERM/SIGHUP (index.ts + shutdown-deadline):
           cancel the session, persist, exit 130/143. *)
        run_signal_exit := 0;
        Run_cmd.set_cancelled false;
        noninteractive_forms := true;
        let on_signal code _ =
          run_signal_exit := code;
          Run_cmd.set_cancelled true;
          List.iter
            (fun id -> ignore (Session_execution.interrupt id))
            (Session_execution.active ())
        in
        let old_int = Sys.signal Sys.sigint (Sys.Signal_handle (on_signal 130)) in
        let old_term =
          Sys.signal Sys.sigterm (Sys.Signal_handle (on_signal 143))
        in
        let old_hup = Sys.signal Sys.sighup (Sys.Signal_handle (on_signal 143)) in
        let restore_signals () =
          ignore (Sys.signal Sys.sigint old_int);
          ignore (Sys.signal Sys.sigterm old_term);
          ignore (Sys.signal Sys.sighup old_hup);
          noninteractive_forms := false
        in
        (* run.ts validates fork/worktree before reading stdin: a
           bad combination must not block on an open pipe. *)
        match Run_cmd.validate options with
        | Error message ->
            Run_cmd.report_error ~sink ~format:options.Run_cmd.format
              message;
            restore_signals ();
            close_context ctx;
            1
        | Ok () ->
        flush_deps_gate ();
        let piped =
          if Unix.isatty Unix.stdin then None
          else
            read_piped_input
              ~has_message:
                (String.concat " " options.Run_cmd.message <> "")
              Unix.stdin
        in
        let directory = Sys.getcwd () in
        (* run.ts order: fork/worktree validation, merged message,
           and file preparation all fail before execute() creates
           a worktree or resolves the session target; errors go
           through reportRunError (json line on stdout under
           --format json, red UI error otherwise). *)
        let preflight =
          match Run_cmd.validate options with
          | Error _ as error -> error
          | Ok () -> (
              match Run_cmd.prepare_message options piped with
              | Error _ as error -> error
              | Ok _ -> (
                  match
                    Run_cmd.prepare_files ~directory options.Run_cmd.files
                  with
                  | Error _ as error -> error
                  | Ok _ -> Ok ()))
        in
        let worktree_directory =
          match preflight with
          | Error _ as error -> error
          | Ok () -> (
              match options.Run_cmd.worktree with
          | None -> Ok directory
          | Some worktree ->
              let wiring, project = worktree_wiring ctx ~directory in
              let name =
                match worktree with
                | Run_cmd.Unnamed -> None
                | Run_cmd.Named name -> Some name
              in
              (match
                 Worktree_wire.create_location wiring ~project ~directory
                   ?name ()
               with
               | Ok location ->
                   prerr_endline (Worktree_wire.run_line location.root);
                   Ok location.directory
               | Error error -> Error (Worktree.error_message error)))
        in
        let server_outcome =
          match (worktree_directory, options.Run_cmd.server) with
          | Ok directory, Some _ -> (
              if options.Run_cmd.standalone then
                Some
                  (Run_cmd.report_error ~sink
                     ~format:options.Run_cmd.format
                     "--server and --standalone cannot be combined";
                   1)
              else
                match
                  Service.resolve_connection
                    ?server:options.Run_cmd.server ~standalone:false
                    ~autostart:false ~mismatch:`Ignore ~version
                    (Global_paths.current ()) ()
                with
                | Error message ->
                    Some
                      (Run_cmd.report_error ~sink
                         ~format:options.Run_cmd.format message;
                       1)
                | Ok connection ->
                    Some
                      (run_remote
                         ~endpoint:(Service.connection_endpoint connection)
                         ~options ~sink ~directory ~piped))
          | _ -> None
        in
        let outcome =
          match server_outcome with
          | Some code ->
              { Run_cmd.exit_code = code; session_id = None; resume = false;
                forked_from = None; title = None; archived = false;
                worktree = options.worktree }
          | None -> (
          match worktree_directory with
          | Error message ->
              Run_cmd.report_error ~sink ~format:options.Run_cmd.format
                message;
              {
                Run_cmd.exit_code = 1;
                session_id = None;
                resume = false;
                forked_from = None;
                title = None;
                archived = false;
                worktree = options.worktree;
              }
          | Ok directory ->
              Run_cmd.execute ~store:ctx.store
                ~transport:(run_transport ctx) ~sink ?piped ~directory
                ~validate_agent:(fun agent ->
                  match Agent.get ctx.agents agent with
                  | Some _ -> Ok ()
                  | None ->
                      Error (Printf.sprintf "Agent not found: %S" agent))
                options)
        in
        (match outcome.Run_cmd.session_id with
         | Some session_id -> (
             match Session_store.get ctx.store session_id with
             | Some session -> persist_session ctx session
             | None -> ())
         | None -> ());
        restore_signals ();
        close_context ctx;
        if !run_signal_exit <> 0 then !run_signal_exit else outcome.exit_code

(* --- mini / root TUI --- *)

(* Mini terminal loop over Mini_live's async engine: split-footer
   repaint (append-only settled scrollback, live entries +
   blocker/prompt footer repainted in place, no alternate
   screen) while the turn runs on its own thread, so the footer
   stays editable during a turn -- typing, steer/queue admits,
   esc interrupt, permission/form footer replies. Paint is
   mutex-serialized and seq-guarded against out-of-order frames
   from the turn thread; the cursor parks at the input insertion
   point after every paint. *)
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
              let fd = Unix.openfile "/dev/tty" [ Unix.O_CLOEXEC; Unix.O_RDONLY ] 0 in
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
          (* The turn runs against the session the prompt was
             admitted to (request.session), never the startup
             session: after /new the startup object is the old
             conversation. Register the live object so id-keyed
             lookups find a /new session, persist on settle. *)
          let transport (request : Mini_live.request) emit ask =
            Mini_live.set_structured_error None;
            let session = request.Mini_live.session in
            ignore (Session_store.put ctx.store session);
            session.Session.agent <- Some request.agent;
            (if request.Mini_live.model.Message.id <> "" then
               session.Session.model <- Some request.Mini_live.model);
            let prompt = String.trim request.prompt in
            let goal_text =
              if prompt = "/goal" then Some ""
              else if
                String.length prompt > 6
                && String.sub prompt 0 5 = "/goal"
                && (prompt.[5] = ' ' || prompt.[5] = '\t'
                   || prompt.[5] = '\n' || prompt.[5] = '\r')
              then
                Some (String.sub prompt 6 (String.length prompt - 6))
              else None
            in
            let result =
              match (goal_text, goal_of ctx) with
              | Some text, Some goal -> (
                  match
                    Goal_wire.execute_outcome goal
                      ~session_id:session.Session.id
                      {
                        Goal_wire.text;
                        files = [];
                        agents = [];
                        skills = [];
                        delivery = Session_runner.Steer;
                      }
                  with
                  | Error message -> Error message
                  | Ok false -> Ok ()
                  | Ok true ->
                      stream_turn ~ask ctx ~session
                        ~agent_id:request.agent
                        ~model:request.Mini_live.model ~emit)
              | _ ->
                  stream_turn ~ask ctx ~session
                    ~agent_id:request.agent
                    ~model:request.Mini_live.model ~emit
            in
            persist_session ctx session;
            match result with
            | Ok () -> Ok ()
            | Error message ->
                Mini_live.set_structured_error
                  (take_turn_error session.Session.id message);
                Error message
          in
          (* Shell turn: async in the engine, stdout/stderr drained
             concurrently, esc kills the process group. Record a
             Shell message (never a user prompt); scrollback shows
             "$ cmd" plus output only when shell_output=show. *)
          let shell ~register_kill state command =
            let session = state.Mini_live.mini.Mini.session in
            let directory =
              session.Session.location.Session.directory
            in
            let result =
              Mini_live.run_shell_command ~directory ~register_kill command
            in
            ignore
              (Session.add_message session
                 (Message.shell
                    ~shellID:("shl_" ^ Message.Identifier.ascending ())
                    ~command ~status:"exited"
                    ~exit:(float_of_int result.Mini_live.exit_code)
                    ~output:
                      {
                        Message.output = result.output;
                        cursor = String.length result.output;
                        size = String.length result.output;
                        truncated = false;
                      }
                    ~time_completed:(Message.now_ms ()) ()));
            persist_session ctx session;
            result
          in
          let startup_start = Unix.gettimeofday () in
          let paint_mutex = Mutex.create () in
          let printed = ref 0 in
          let frame_height = ref 0 in
          let parked_row = ref 0 in
          let paint_width = ref 0 in
          let last_seq = ref (-1) in
          let paint_suppressed = ref false in
          let paint_state seq state =
            Mutex.lock paint_mutex;
            if (not !paint_suppressed) && seq >= !last_seq then begin
              last_seq := seq;
              let width, height = Mini.terminal_size () in
              let settled =
                Mini.scrollback_lines ~width state.Mini_live.mini
              in
              (* resize rewraps settled scrollback, so its line
                 count no longer matches what was printed: skip
                 reprinting it and repaint the live frame whole *)
              if !paint_width <> 0 && width <> !paint_width then begin
                printed := List.length settled;
                print_string "\027[H\027[2J";
                frame_height := 0;
                parked_row := 0
              end;
              paint_width := width;
              if List.length settled < !printed then
                printed := List.length settled;
              let fresh =
                List.filteri (fun i _ -> i >= !printed) settled
              in
              let live =
                List.concat_map
                  (Mini.entry_lines ~width ~mono:options.Mini.mono)
                  (Mini_live.live_entries state)
              in
              let footer =
                Mini_live.footer_lines ~width ~height state
              in
              let frame = live @ footer in
              if !frame_height > 0 then
                Printf.printf "\r\027[%dA" !parked_row;
              List.iter
                (fun line ->
                  print_string ("\r\027[2K" ^ line ^ "\r\n"))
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
              (match Mini_live.footer_cursor ~width ~height state with
               | Some (row, col) ->
                   let row = List.length live + row in
                   parked_row := row;
                   Printf.printf "\027[%dA\r" (List.length frame - row);
                   if col > 0 then Printf.printf "\027[%dC" col
               | None -> parked_row := List.length frame);
              flush stdout
            end;
            Mutex.unlock paint_mutex
          in
          let engine =
            Mini_live.create_engine ~on_frame:paint_state ~shell transport
              (Mini_live.create ~options session)
          in
          let paint_current () =
            let seq, state = Mini_live.engine_snapshot engine in
            paint_state seq state
          in
          let clear_and_repaint () =
            Mutex.lock paint_mutex;
            print_string "\027[H\027[2J";
            printed := 0;
            frame_height := 0;
            parked_row := 0;
            last_seq := -1;
            Mutex.unlock paint_mutex;
            paint_current ()
          in
          let cycle_agent () =
            let ids =
              Agent.list ctx.agents
              |> List.filter (fun (agent : Agent.info) ->
                     agent.mode <> Agent.Subagent && not agent.hidden)
              |> List.map (fun (agent : Agent.info) -> agent.id)
            in
            match ids with
            | [] -> ()
            | _ ->
                Mini_live.engine_update engine (fun state ->
                    let current = state.Mini_live.mini.Mini.agent in
                    let rec next = function
                      | a :: b :: _ when a = current -> b
                      | _ :: rest -> next rest
                      | [] -> List.hd ids
                    in
                    {
                      state with
                      Mini_live.mini =
                        { state.Mini_live.mini with Mini.agent = next ids };
                    })
          in
          let show_settings () =
            Mini_live.engine_update engine (fun state ->
                let mini = state.Mini_live.mini in
                {
                  state with
                  Mini_live.mini =
                    {
                      mini with
                      Mini.entries =
                        mini.Mini.entries
                        @ [
                            {
                              Mini.kind = Mini.System;
                              text =
                                Printf.sprintf
                                  "Settings\nverbosity quiet\nthinking \
                                   hide\ntools hide\nshell_output %s\n\
                                   turn_summary %s"
                                  (if options.Mini.shell_output_show then
                                     "show"
                                   else "hide")
                                  (if options.Mini.turn_summary_show then
                                     "show"
                                   else "hide");
                            };
                          ];
                    };
                })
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
          let exit_now = ref false in
          let open_editor () =
            if Mini_live.is_running (Mini_live.engine_state engine) then
              Mini_live.engine_update engine (fun state ->
                  {
                    state with
                    Mini_live.mini =
                      {
                        state.Mini_live.mini with
                        Mini.notice = "editor unavailable while running";
                      };
                  })
            else begin
              let editor =
                match Sys.getenv_opt "VISUAL" with
                | Some editor when editor <> "" -> editor
                | _ -> (
                    match Sys.getenv_opt "EDITOR" with
                    | Some editor when editor <> "" -> editor
                    | _ -> "vi")
              in
              let file = Filename.temp_file "opencode-mini" ".md" in
              let draft =
                (Mini_live.engine_state engine).Mini_live.mini.Mini.input
              in
              Mutex.lock paint_mutex;
              paint_suppressed := true;
              Mutex.unlock paint_mutex;
              (try
                 let oc = open_out file in
                 output_string oc draft;
                 close_out oc;
                 print_string "\027[?2004l";
                 flush stdout;
                 Unix.tcsetattr input_fd Unix.TCSANOW original;
                 let code =
                   Sys.command (editor ^ " " ^ Filename.quote file)
                 in
                 Unix.tcsetattr input_fd Unix.TCSANOW raw;
                 print_string "\027[?2004h";
                 flush stdout;
                 if code = 0 then begin
                   let ic = open_in file in
                   let text =
                     really_input_string ic (in_channel_length ic)
                   in
                   close_in ic;
                   let text =
                     if
                       String.length text > 0
                       && text.[String.length text - 1] = '\n'
                     then String.sub text 0 (String.length text - 1)
                     else text
                   in
                   Mini_live.engine_update engine (fun state ->
                       {
                         state with
                         Mini_live.mini =
                           {
                             state.Mini_live.mini with
                             Mini.input = text;
                             cursor =
                               List.length (Mini.codepoints text);
                           };
                       })
                 end
                 else
                   Mini_live.engine_update engine (fun state ->
                       {
                         state with
                         Mini_live.mini =
                           {
                             state.Mini_live.mini with
                             Mini.notice = "failed to open editor";
                           };
                       })
               with _ ->
                 (try Unix.tcsetattr input_fd Unix.TCSANOW raw with _ -> ());
                 print_string "\027[?2004h";
                 flush stdout;
                 Mini_live.engine_update engine (fun state ->
                     {
                       state with
                       Mini_live.mini =
                         {
                           state.Mini_live.mini with
                           Mini.notice = "failed to open editor";
                         };
                     }));
              (try Sys.remove file with _ -> ());
              Mutex.lock paint_mutex;
              paint_suppressed := false;
              Mutex.unlock paint_mutex;
              clear_and_repaint ()
            end
          in
          let handle_action = function
            | Mini_live.Exit -> exit_now := true
            | Mini_live.Clear_screen -> clear_and_repaint ()
            | Mini_live.Agent_cycle -> cycle_agent ()
            | Mini_live.Settings -> show_settings ()
            | Mini_live.Editor -> open_editor ()
            | Mini_live.New_session -> clear_and_repaint ()
            | Mini_live.Compact ->
                compact_session_now ctx
                  (Mini_live.engine_state engine).Mini_live.mini.Mini
                    .session.Session.id;
                paint_current ()
            | _ -> ()
          in
          let previous_presenter = !Form_present.presenter in
          let restore () =
            Form_present.presenter := previous_presenter;
            print_string "\027[?2004l";
            flush stdout;
            Unix.tcsetattr input_fd Unix.TCSANOW original;
            close_input ()
          in
          Unix.tcsetattr input_fd Unix.TCSANOW raw;
          print_string "\027[?2004h";
          flush stdout;
          (* form/question asks render in the mini footer and
             block the turn thread until answered/cancelled;
             without this they fell to terminal_form, which hangs
             against raw-mode input *)
          Form_present.presenter :=
            Some (Mini_live.engine_present_form engine);
          (try
             if options.Mini.show_timing then
               Mini_live.engine_update engine (fun state ->
                   let ms =
                     max 0
                       (int_of_float
                          ((Unix.gettimeofday () -. startup_start)
                           *. 1000.))
                   in
                   {
                     state with
                     Mini_live.mini =
                       {
                         state.Mini_live.mini with
                         Mini.entries =
                           state.Mini_live.mini.Mini.entries
                           @ [
                               {
                                 Mini.kind = Mini.System;
                                 text = Printf.sprintf "startup %dms" ms;
                               };
                             ];
                       };
                   });
             paint_current ();
             (match initial with
              | Some text when String.trim text <> "" ->
                  handle_action (Mini_live.engine_submit engine text)
              | _ -> ());
             while not !exit_now do
               List.iter handle_action
                 (Mini_live.engine_drain_events engine);
               if not !exit_now then
                 match Mini.read_key_timeout input_fd (Some 0.1) with
                 | None -> Mini_live.engine_tick engine
                 | Some key ->
                     handle_action (Mini_live.engine_step_key engine key)
             done
           with e ->
             Mini_live.engine_close engine;
             restore ();
             raise e);
          Mini_live.engine_close engine;
          restore ();
          let final_state = Mini_live.engine_state engine in
          if
            (not final_state.Mini_live.mini.Mini.first)
            && options.Mini.splash_show
          then begin
            let width, _ = Mini.terminal_size () in
            List.iter print_endline
              (Mini.exit_splash_lines ~width final_state.Mini_live.mini)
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
          [
            "--continue"; "-c"; "--fork"; "--replay"; "--no-replay";
            "--demo";
          ]
        args
    with
    | Error message -> error_exit mini_help message
    | Ok parsed ->
        if parsed.positionals <> [] then
          error_exit mini_help
            (unexpected_positionals parsed.positionals)
        else
          let replay_limit =
            match value_of parsed "--replay-limit" with
            | None -> Ok None
            | Some text ->
                Result.map Option.some (parse_int_flag "--replay-limit" text)
          in
          (match replay_limit with
           | Error message -> error_exit mini_help message
           | Ok replay_limit ->
               (* mini.ts validate(): the TTY check runs before any
                  context/server load, so a piped stdout fails
                  immediately instead of after startup. *)
               if not (Unix.isatty Unix.stdout) then
                 Mini.fail "opencode mini requires a TTY stdout"
               else begin
               flush_deps_gate ();
               let ctx = load_context () in
               (* Session target (mini.ts/session-target.ts):
                  --session resumes or creates that id, --continue
                  resumes the newest root non-archived session in
                  this directory, --fork copies the target history
                  into a new session before continuing (a missing
                  fork target is an error, not a fresh session). *)
               let fork = has_bool parsed "--fork" in
               let session_result =
                 match value_of parsed "--session" with
                 | Some id -> (
                     match Session_store.get ctx.store id with
                     | Some session ->
                         Ok
                           (if fork then Run_cmd.fork_session ?db:(Option.map Store_wiring.db ctx.wired)
                                ctx.store session
                            else session)
                     | None ->
                         if fork then Error "Session not found"
                         else
                           Ok
                             (Session_store.put ctx.store
                                (Session.create
                                   ~location:
                                     {
                                       Session.directory = Sys.getcwd ();
                                       workspaceID = None;
                                     }
                                   id)))
                 | None ->
                     if has_bool parsed "--continue" || has_bool parsed "-c"
                     then
                       match
                         Session_store.list ctx.store
                           ~parent:Session_store.Root
                           ~directory:(Sys.getcwd ()) ~archived:false
                           ~limit:1 ()
                       with
                       | listed :: _ ->
                           (* list returns metadata for unloaded
                              sessions; materialize the live session
                              (with history) before continuing/forking *)
                           let session =
                             Option.value
                               (Session_store.get ctx.store listed.Session.id)
                               ~default:listed
                           in
                           Ok
                             (if fork then
                                Run_cmd.fork_session ?db:(Option.map Store_wiring.db ctx.wired)
                                ctx.store session
                              else session)
                       | [] ->
                           if fork then Error "Session not found"
                           else
                             Ok
                               (Session_store.put ctx.store
                                  (Session.create_new
                                     ~location:
                                       {
                                         Session.directory = Sys.getcwd ();
                                         workspaceID = None;
                                       }
                                     ()))
                     else
                       Ok
                         (Session_store.put ctx.store
                            (Session.create_new
                               ~location:
                                 {
                                   Session.directory = Sys.getcwd ();
                                   workspaceID = None;
                                 }
                               ()))
               in
               match session_result with
               | Error message ->
                   close_context ctx;
                   Mini.fail message
               | Ok session ->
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
                   demo = has_bool parsed "--demo";
                 }
               in
               let code = mini_live_terminal ctx ~options session in
               persist_session ctx session;
               close_context ctx;
               code
               end)

(* Installed plugin inventory (plugin list / plugins panel):
   config entries resolved against the config directory plus
   discovered plugin files in config and project .opencode. *)
(* TUI plugin setup failures by id, recorded by the startup
   activation / toggle paths; home footer counts them *)
let tui_plugin_failed : (string, string) Hashtbl.t = Hashtbl.create 16

(* Set semantics of inventory.ts configured targets: first
   occurrence wins, configured order is preserved. *)
let dedup_targets targets =
  List.fold_left
    (fun kept target -> if List.mem target kept then kept else kept @ [ target ])
    [] targets

let plugins_of_ctx ctx =
  let paths = Global_paths.current () in
  let entries, _diagnostics = Plugin.entries_of_config ctx.config in
  (* Config documents merge in load order with plugins
     concatenated (OPENCODE_CONFIG_CONTENT last among user
     sources), so remove operations apply across documents: an
     env "-target" drops the file entry, a later add re-adds. *)
  let operations =
    entries
    |> List.filter_map (fun entry ->
           match Plugin.operation_of_entry entry with
           | Ok operation -> Some operation
           | Error _ -> None)
    |> Plugin.apply_operations
    |> List.filter_map (function
         | Plugin.Add { target; _ }
           when not (Plugin.is_skipped_target target) ->
             Some target
         | _ -> None)
    |> dedup_targets
  in
  let info_of_local path =
    if is_directory path then
      {
        Plugin.id = Some (Plugin.package_id path);
        source = Plugin.Local path;
        features =
          Plugin.features_of_entrypoints (Plugin.resolve_entrypoints path);
        state = Plugin.Active;
      }
    else
      (* a discovered/configured source file is a server plugin *)
      {
        Plugin.id = None;
        source = Plugin.Local path;
        features = { Plugin.no_features with server = true };
        state = Plugin.Active;
      }
  in
  let info_of_target target =
    let resolved =
      Plugin.resolve_target ~config_directory:paths.config target
    in
    if is_directory resolved || Sys.file_exists resolved then
      info_of_local resolved
    else
      {
        Plugin.id = None;
        source =
          Plugin.Package
            { target; version = None; outdated = false; updating = false };
        (* config plugin entries are server plugins until the
           installed package entrypoints say otherwise *)
        features = { Plugin.no_features with server = true };
        state = Plugin.Active;
      }
  in
  let discovered =
    Plugin.discover_in paths.config
    @ Plugin.discover_in (Filename.concat (Sys.getcwd ()) ".opencode")
  in
  let infos =
    List.map info_of_target operations @ List.map info_of_local discovered
  in
  (* server plugin load failures from the wiring inventory, and
     TUI setup failures, mark the row failed (home/footer.tsx
     counts failed TUI + failed server) *)
  let server_failed =
    match ctx.plugin_wiring with
    | Some wiring ->
        List.filter_map
          (fun (info : Plugin.info) ->
            match info.state with
            | Plugin.Failed { error; _ } -> Some (info.id, error)
            | Plugin.Active -> None)
          (Plugin_wiring.infos wiring)
    | None -> []
  in
  List.map
    (fun (info : Plugin.info) ->
      let failure =
        match info.id with
        | Some id -> (
            match Hashtbl.find_opt tui_plugin_failed id with
            | Some _ as found -> found
            | None ->
                List.find_map
                  (fun (failed_id, error) ->
                    if failed_id = Some id then Some error else None)
                  server_failed)
        | None -> None
      in
      match failure with
      | Some error -> { info with state = Plugin.failed_state error }
      | None -> info)
    infos

(* Plugins panel rows (feature-plugins/system/plugins.tsx):
   the same inventory the plugin list command prints. *)
let plugin_panel_lines ctx =
  match Plugin.format_list (plugins_of_ctx ctx) [] with
  | "" -> []
  | output -> String.split_on_char '\n' output

(* Terminal panel rows (terminals-tab.tsx): live pty terminals
   from the server registry; empty keeps the + New terminal
   empty state. *)
let terminal_panel_lines () =
  match Pty.list (Server_gap.pty_registry Server_gap.default_state) with
  | [] -> []
  | terminals ->
      "+ New terminal"
      :: List.map
           (fun (info : Pty.info) ->
             Printf.sprintf "%s (%s)" info.title info.status)
           terminals

let config_watcher_hook :
    (context -> paths:Global_paths.t -> directory:string -> unit)
    option ref =
  ref None

(* location.reload (app.tsx): synchronous config reload over the
   same domain rebuild the watcher performs; installed where the
   watcher is defined below. *)
let config_reload_hook :
    (context -> paths:Global_paths.t -> directory:string ->
     (unit, string) result)
    option ref =
  ref None

(* Credential changes during the session (connect/delete) must
   reach the model catalog immediately: connected() syncs
   integration/model/provider in the original. *)
let refresh_connected ctx =
  (* wired credential writes replace the store object; ctx held
     the load-time snapshot, so new sign-ins were invisible *)
  (match ctx.wired with
   | Some wired -> ctx.credentials <- Store_wiring.credentials wired
   | None -> ());
  ctx.connected_ids <-
    List.sort_uniq String.compare
      (List.map
         (fun (entry : Credential.entry) -> entry.integration_id)
         (Credential.all ctx.credentials));
  ctx.connected <- List.mem Free_models.provider_id ctx.connected_ids;
  (* the load-time free transform disabled paid opencode models
     while signed out; signing in/out mid-session flips them *)
  ctx.catalog <-
    if ctx.connected then
      List.map
        (fun (snapshot : Models_catalog.snapshot) ->
          if snapshot.provider.id = Free_models.provider_id then
            {
              snapshot with
              models =
                List.map
                  (fun (model : Models_catalog.model_info) ->
                    { model with enabled = true })
                  snapshot.models;
            }
          else snapshot)
        ctx.catalog
    else
      Free_models.prepare ~getenv:Sys.getenv_opt ~connected:false
        ctx.catalog

let root_tui ~auto ~directory ~prompt ~session_id ~continue_ =
  let ctx = load_context ~defer_plugins:true ~defer_catalog:true () in
  (* plugin/context.tsx: external TUI plugins activate
     asynchronously after the first frame (plugin loading never
     blocks startup); the startup refresh below lands their
     commands and any setup failure in the home footer *)
  (match !config_watcher_hook with
   | Some start ->
       start ctx ~paths:(Global_paths.current ()) ~directory
   | None -> ());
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
          | listed :: _ ->
              (* materialize with history; listed may be metadata *)
              Option.value
                (Session_store.get ctx.store listed.Session.id)
                ~default:listed
          | [] -> Session.create_new ()
        else Session.create_new ()
  in
  (match prompt with
   | Some text when String.trim text <> "" -> Session.add_user session text
   | _ -> ());
  let model, provider, variant =
    match default_model_ref ctx with
    | Some ref -> (Some ref.Message.id, Some ref.providerID, ref.variant)
    | None -> (
        (* catalog still loading off the first frame: configured /
           recent / preferred-free selection needs no catalog; the
           startup refresh fills labels and corrects the default
           when none of these apply *)
        match ctx.config.Config.model with
        | Some ref ->
            (Some ref.Model_ref.model_id, Some ref.Model_ref.provider_id,
             ref.Model_ref.variant)
        | None -> (
            match recent_model ctx with
            | Some ref -> (Some ref.Message.id, Some ref.providerID, ref.variant)
            | None ->
                if
                  (not ctx.connected)
                  && not
                       (Free_models.disable_free ~getenv:Sys.getenv_opt)
                then
                  ( Some (List.hd Models_catalog.preferred_free),
                    Some Free_models.provider_id, None )
                else (None, None, None)))
  in
  (* live session follows session.new/session.clear/tab switches
     via on_session_changed; host state below must not keep reading
     the startup session *)
  let current_session = ref session in
  (* command-specific agent/model override (config command
     agent/model): session.command runs after the composer
     selection commit, so the override wins for the turn it
     admits; consumed by the next transport call for that
     session *)
  let command_override :
      (string * string option * Message.model_ref option) option ref =
    ref None
  in
  Tui_app.set_goal_command_hook (fun ~session_id ~text ->
      match goal_of ctx with
      | Some goal ->
          Goal_wire.execute_outcome goal ~session_id
            {
              Goal_wire.text;
              files = [];
              agents = [];
              skills = [];
              delivery = Session_runner.Steer;
            }
      | None -> Error "Command not found: goal");
  let transport (request : Tui_live.request) emit ask =
    (* The turn runs against the session the prompt was admitted
       to: session.new/session.clear and tab switches replace the
       live session, and the user message was appended to that
       object. Running the startup-captured [session] instead
       sent the OLD history (without the new prompt) to the model
       after /clear. Register the live object so id-keyed lookups
       (goal/compaction/subagent) resolve to it, and record the
       retained agent/model selection on it like prompt admission. *)
    let session = request.session in
    current_session := session;
    (match Session_store.get ctx.store session.Session.id with
     | Some recorded when recorded == session -> ()
     | _ -> ignore (Session_store.put ctx.store session));
    session.agent <- Some request.agent;
    if request.model.Message.id <> "" then
      session.model <- Some request.model;
    let agent_id, model =
      match !command_override with
      | Some (session_id, agent, model)
        when session_id = session.Session.id ->
          command_override := None;
          (match agent with
           | Some agent_id -> session.agent <- Some agent_id
           | None -> ());
          (match model with
           | Some model -> session.model <- Some model
           | None -> ());
          ( Option.value agent ~default:request.agent,
            Option.value model ~default:request.model )
      | _ -> (request.agent, request.model)
    in
    (* /goal server command: execute against the goal plugin, then
       the kickoff/continuation synthetic drives the turn. *)
    let prompt = String.trim request.prompt in
    let goal_text =
      if prompt = "/goal" then Some ""
      else if
        String.length prompt > 6
        && String.sub prompt 0 5 = "/goal"
        && (prompt.[5] = ' ' || prompt.[5] = '\t' || prompt.[5] = '\n'
           || prompt.[5] = '\r')
      then Some (String.sub prompt 6 (String.length prompt - 6))
      else None
    in
    (* /goal command: pause/clear/status/error drive no model
       turn; create/resume synthetic drives it (goal.ts) *)
    let goal_outcome =
      match (goal_text, goal_of ctx) with
      | Some text, Some goal ->
          Some
            (Goal_wire.execute_outcome goal
               ~session_id:session.Session.id
               {
                 Goal_wire.text;
                 files = [];
                 agents = [];
                 skills = [];
                 delivery = Session_runner.Steer;
               })
      | _ -> None
    in
    match goal_outcome with
    | Some (Error message) -> Error message
    | Some (Ok false) -> Ok ()
    | _ ->
    (* --auto auto-accepts non-required asks once; required asks
       still go through the permission footer. *)
    let ask request =
      if auto then
        match Permission.auto_reply ~mode:Permission.Autoaccept request with
        | Some reply -> (reply, None)
        | None -> ask request
      else ask request
    in
    Tui_live.set_structured_error None;
    ensure_catalog ctx;
    match
      stream_turn ~ask ctx ~session ~agent_id ~model ~emit
    with
    | Ok () -> Ok ()
    | Error message ->
        Tui_live.set_structured_error
          (take_turn_error session.Session.id message);
        Error message
  in
  let paths = Global_paths.current () in
  let tokens, cost, _ = Tui_wiring.usage_of_session session in
  let env : Tui_data.env =
    {
      paths;
      directory;
      version;
      channel = app_channel;
      store = ctx.store;
      deep = Some ctx.deep;
      current_session_id = Some session.id;
      server_urls = Tui_data.server_urls ~port:0xc0de ();
      signed_in = ctx.connected;
      fetch_limits = (fun () -> None);
      project_info =
        Option.map
          (fun wired project_id ->
            match
              Sqlite_store.get_project (Store_wiring.db wired) project_id
            with
            | Ok (Some project) ->
                Some (project.Sqlite_store.name, project.worktree)
            | _ -> None)
          ctx.wired;
      fetch_update = Tui_data.curl_fetch;
      model_name = model;
      tokens;
      cost;
    }
  in
  let connect_executor =
    Option.map (fun build -> build ctx) !connect_executor_hook
  in
  (* Panel/dialog snapshots re-feed after a turn, a shell command
     and on panel/dialog open (the original reads reactive
     stores); usage follows the live session. *)
  (* MCP sidebar/dialog feed: location load connects configured
     servers once; statuses then read from the registry *)
  let mcp_registry_cache = ref None in
  let mcp_connect_started = ref false in
  let mcp_connected = ref false in
  let mcp_servers () =
    let registry =
      match !mcp_registry_cache with
      | Some registry -> registry
      | None ->
          let registry =
            Mcp_wiring.of_config ~directory ~version
              ~managed:(Managed_policy.statements_of_entries ctx.config_entries)
              ~apps:(flag_enabled ctx "mcp_apps") ~form_state:ctx.deep
              ?kv_db:(Option.map Store_wiring.db ctx.wired)
              ?workspace_id:None ~credentials:ctx.credentials
              ?identity_service:(identity_service_of ctx)
              ~identities:
                (Identity_wire.configured
                   (Cli_wire.entries_configs ctx.config_entries))
              ctx.config
          in
          mcp_registry_cache := Some registry;
          (* location MCP connects off the first frame; the home
             footer/sidebar read configured rows now and connected
             statuses after the startup refresh *)
          if registry.Mcp_wiring.servers <> [] && not !mcp_connect_started
          then begin
            mcp_connect_started := true;
            ignore
              (Thread.create
                 (fun () ->
                   (try ignore (Mcp_wiring.connect_all registry)
                    with _ -> ());
                   mcp_connected := true)
                 ())
          end
          else mcp_connected := true;
          registry
    in
    List.map
      (fun (server : Mcp_wiring.server_state) ->
        {
          Tui_dialogs.name = server.name;
          status = Mcp.status_to_string server.status;
          error =
            (match server.status with
             | Mcp.Failed error | Mcp.Needs_auth error -> Some error
             | _ -> None);
          integration_id = server.integration_id;
        })
      registry.Mcp_wiring.servers
  in
  (* typed server commands (/review, /init, /automation, config,
     MCP prompt, plugin transform) execute like session.command *)
  Tui_app.server_command_hook :=
    (fun ~session_id ~name ~args ->
      match !tui_server_command_hook with
      | None -> None
      | Some execute ->
          let session =
            match Session_store.get ctx.store session_id with
            | Some _ as found -> found
            | None
              when (!current_session).Session.id = session_id ->
                (* draft session: register the live object so
                   command execution resolves it, like transport *)
                ignore (Session_store.put ctx.store !current_session);
                Some !current_session
            | None -> None
          in
          let before_agent =
            Option.bind session (fun s -> s.Session.agent)
          in
          let before_model =
            Option.bind session (fun s -> s.Session.model)
          in
          ignore (mcp_servers ());
          let registry = Option.get !mcp_registry_cache in
          let directory =
            match session with
            | Some s -> s.Session.location.directory
            | None -> directory
          in
          let result =
            execute ctx ~directory ~mcp_registry:registry ~session_id
              ~name ~args
          in
          (match (result, session) with
           | Some (Ok (Some _)), Some s
             when s.Session.agent <> before_agent
                  || s.Session.model <> before_model ->
               command_override :=
                 Some
                   ( session_id,
                     (if s.Session.agent <> before_agent then
                        s.Session.agent
                      else None),
                     if s.Session.model <> before_model then
                       s.Session.model
                     else None )
           | _ -> ());
          result);
  let workspace_name () =
    match Credential.active_entry ctx.credentials "opencode" with
    | Some entry -> (
        let metadata =
          match entry.Credential.value with
          | Credential.Key { metadata; _ } -> metadata
          | Credential.OAuth { metadata; _ } -> metadata
          | Credential.External { metadata; _ } -> metadata
        in
        match metadata with
        | Some metadata -> (
            match
              ( List.assoc_opt "orgID" metadata,
                List.assoc_opt "orgName" metadata )
            with
            | Some (Json.String org_id), Some (Json.String name)
              when name <> "" && name <> org_id ->
                Some name
            | _, Some (Json.String name) when name <> "" -> Some name
            | _ -> None)
        | None -> None)
    | None -> None
  in
  (* build_data runs on the refresh/startup threads now; serialize
     it (plugin JS hooks, MCP registry cache, session reads are not
     safe for concurrent builds) *)
  let build_data_mutex = Mutex.create () in
  let last_plugin_slot_texts = ref [] in
  let build_data_inner ?(light = false) () =
    ctx.refresh_connected ();
    let started = Unix.gettimeofday () in
    let result =
    let tokens, cost, _ =
      Tui_wiring.usage_of_session !current_session
    in
    let env =
      { env with
        Tui_data.tokens;
        cost;
        current_session_id = Some !current_session.Session.id;
      }
    in
    Tui_wiring.data_of ~light ~directory ~mcp_servers:(mcp_servers ())
      ~skills:
        (if light then Tui_dialogs.Loaded []
         else
           let paths = Global_paths.current () in
           let sources =
             Instructions.resolve_sources
               ~config_directories:
                 [ paths.config; Filename.concat directory ".opencode" ]
               ~configured:
                 (Option.value ctx.config.Config.skills ~default:[])
               ~home:paths.home ~location:directory
           in
           Tui_dialogs.Loaded
             (List.map
                (fun (skill : Instructions.skill) ->
                  {
                    Tui_dialogs.id = skill.id;
                    skill_name = skill.name;
                    description = skill.description;
                  })
                (Instructions.load_skills ~pull:Skill_discovery.pull_memoized sources)))
      ~references:
        (if light then []
         else
           let paths = Global_paths.current () in
           Server_seed.references ~directory ~home:paths.home
             ~repos:paths.repos ctx.config_entries
           |> List.filter_map (fun item ->
                  match
                    ( Option.bind (Json.find "name" item) Json.as_string,
                      Option.bind (Json.find "path" item) Json.as_string )
                  with
                  | Some name, Some path ->
                      let source = Json.find "source" item in
                      let field key =
                        Option.bind source (fun source ->
                            Option.bind (Json.find key source)
                              Json.as_string)
                      in
                      Some
                        {
                          Tui_wiring.ref_name = name;
                          ref_path = path;
                          ref_description =
                            Some
                              (" "
                              ^ Option.value
                                  (match field "type" with
                                   | Some "git" -> field "repository"
                                   | _ -> field "path")
                                  ~default:path);
                          ref_hidden =
                            (match Json.find "hidden" item with
                             | Some (Json.Bool flag) -> flag
                             | _ -> false);
                        }
                  | _ -> None))
      ?default_model:
        (Option.map
           (fun (ref : Message.model_ref) -> (ref.providerID, ref.id))
           (default_model_ref ctx))
      ?goal:
        (match goal_of ctx with
         | Some goal -> (
             match
               Goal_wire.rpc_get goal !current_session.Session.id
             with
             | Some state ->
                 Some
                   {
                     Tui_screens.goal_objective = state.Goal.objective;
                     goal_status =
                       (match state.Goal.status with
                        | Goal.Active -> Tui_screens.Goal_active
                        | Goal.Paused -> Tui_screens.Goal_paused
                        | Goal.Complete -> Tui_screens.Goal_complete);
                     goal_reason = state.Goal.reason;
                   }
             | None -> None)
         | None -> None)
      ~plugin_commands:
        (match !tui_plugin_commands_hook with
         | Some commands -> commands ()
         | None -> [])
      ~server_commands:
        (Server_seed.commands_with ~plugin_commands:ctx.plugin_commands
           ~entries:ctx.config_entries
           ~mcp_prompts:
             (match !mcp_registry_cache with
              | Some registry -> Mcp_wiring.prompts registry
              | None -> [])
           ctx.config
         |> List.filter_map (fun command ->
                match Json.find "name" command with
                | Some (Json.String name) ->
                    Some
                      ( name,
                        match Json.find "description" command with
                        | Some (Json.String description) ->
                            Some description
                        | _ -> None )
                | _ -> None))
      ~plugin_slot_texts:
        (match !tui_plugin_slots_hook with
         | Some slots ->
             let texts =
               fst
                 (slots
                    {
                      Tui_plugin_js.default_slot_input with
                      session_id = !current_session.Session.id;
                    })
             in
             last_plugin_slot_texts := texts;
             texts
         | None -> [])
      ?plugin_panel:
        (match !tui_plugin_panel_hook with
         | Some panel -> panel ()
         | None -> None)
      ?workspace_name:(workspace_name ())
      ~catalog:
        (Models_catalog.available_catalog ~getenv:Sys.getenv_opt
           ~connected_ids:ctx.connected_ids ctx.catalog)
      ~agents:ctx.agents ~store:ctx.store
      ~screens:
        (let screens =
           Tui_data.screens_of_env ~light
             ~plugin_lines:(plugin_panel_lines ctx)
             ~plugin_infos:(plugins_of_ctx ctx)
             ~terminal_lines:(terminal_panel_lines ()) env
         in
         if light then screens
         else
           (* DialogWorkspaces data: stored inventory for the
              current session project (checkout resolved from the
              project row, so a gone session directory still
              lists its worktrees) + session bindings *)
           let wiring, project =
             workspace_wiring_for_session ctx !current_session
           in
           {
             screens with
             Tui_screens.workspace_roots =
               Worktree.list wiring.Worktree_wire.service project;
             workspace_sessions =
               Session_store.list ctx.store
                 ~project_id:!current_session.Session.projectID
                 ~limit:200 ()
               |> List.map (fun (sess : Session.t) ->
                      {
                        Worktree.session_id = sess.Session.id;
                        parent_id = sess.Session.parentID;
                        project_id = sess.Session.projectID;
                        directory = sess.Session.location.directory;
                        workspace_id =
                          sess.Session.location.workspaceID;
                        subpath = sess.Session.subpath;
                      });
             workspace_project_id =
               !current_session.Session.projectID;
             workspace_current_directory =
               Some !current_session.Session.location.directory;
           })
      ~usage_view:(Tui_data.usage_view_of_env env)
      ~settings_stored:(Tui_data.settings_stored_of_env env)
      ~integrations:
        (match connect_executor with
         | Some executor -> Connect_exec.integrations executor
         | None -> [])
      ()
    in
    Tui_wiring.timing_log
      (if light then "build_data.light" else "build_data.full") started;
    result
  in
  let build_data ?light () =
    Mutex.lock build_data_mutex;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock build_data_mutex)
      (fun () -> build_data_inner ?light ())
  in
  (* startup snapshots built on the startup thread, delivered on
     idle ticks: one after catalog+plugins land (model labels /
     dialog data), one after MCP/update settle *)
  let startup_data : Tui_wiring.data list ref = ref [] in
  let startup_data_mutex = Mutex.create () in
  let push_startup_data ?light () =
    let data = build_data ?light () in
    Mutex.lock startup_data_mutex;
    startup_data := !startup_data @ [ data ];
    Mutex.unlock startup_data_mutex
  in
  (* plugin/context.tsx reconcile starts on mount, gated on
     neither catalog nor server-plugin wiring: local TUI
     plugins (config + discovered, plugins_of_ctx needs no
     catalog) activate on their own thread so slot claims land
     on the first frames. The deferred thread below re-runs
     the hook for package plugins whose entrypoints only exist
     after deferred install; the hook is idempotent per id. *)
  ignore
    (Thread.create
       (fun () ->
         (match !tui_plugin_startup_hook with
          | Some start -> (try start ctx with _ -> ())
          | None -> ());
         push_startup_data ~light:true ())
       ());
  ignore
    (Thread.create
       (fun () ->
         ensure_catalog ctx;
         run_deferred_plugins ctx;
         (match !tui_plugin_startup_hook with
          | Some start -> (try start ctx with _ -> ())
          | None -> ());
         push_startup_data ();
         (* wait for the MCP connect + update check started by
            the light first-frame build, bounded so a hung server
            still lands plugin state *)
         let deadline = Unix.gettimeofday () +. 10. in
         let was_pending =
           (not !mcp_connected) || Tui_data.update_pending ()
         in
         while
           (not !mcp_connected || Tui_data.update_pending ())
           && Unix.gettimeofday () < deadline
         do
           Thread.delay 0.05
         done;
         (* already settled before the wait: the push above
            already carries MCP/update state; a third full
            build_data was pure startup CPU/heap churn *)
         if was_pending then push_startup_data ())
         (* No Gc.compact here: it held the runtime lock for
            100-200ms two seconds after startup, freezing typing
            mid-keystroke to return catalog-parse heap pages.
            The major GC reuses those pages for the session; RSS
            staying at the catalog-parse high-water mark is the
            cheaper trade on a desktop TUI. *)
       ());
  let code =
    Tui_wiring.run ?model ?provider ?variant ~auto ~directory
      ~data:(build_data ~light:true ())
      ~hooks:
        {
          (Tui_wiring.hooks_of_env env) with
          on_pending_admit =
            (fun (entry : Tui_app.pending_prompt) ->
              (* session.inbox admission: steer promotes before
                 the next model call, queue stays parked *)
              let rec json_of_message = function
                | Message.Null -> Json.Null
                | Message.Bool value -> Json.Bool value
                | Message.Int value -> Json.Number (string_of_int value)
                | Message.Float value ->
                    Json.Number (Printf.sprintf "%g" value)
                | Message.String value -> Json.String value
                | Message.Array items ->
                    Json.Array (List.map json_of_message items)
                | Message.Object fields ->
                    Json.Object
                      (List.map
                         (fun (key, value) ->
                           (key, json_of_message value))
                         fields)
              in
              let payload =
                Json.Object
                  ([ ("text", Json.String entry.pending_text) ]
                  @
                  match Prompt_attach.files_json entry.pending_files with
                  | Some files ->
                      [ ("files", Json.Array (List.map json_of_message files)) ]
                  | None -> [])
              in
              ignore
                (Session_deep.admit_at ctx.deep
                   ~time_created:entry.pending_admitted_at
                   ~session_id:entry.pending_session_id
                   ~id:entry.pending_id ~kind:"user" ~payload
                   ~delivery:
                     (match entry.pending_delivery with
                      | Tui_app.Steer -> "steer"
                      | Tui_app.Queue -> "queue")
                   ~admitted_after:0));
          on_pending_update =
            (fun session_id inbox_id action ->
              match action with
              | `Cancel ->
                  Session_deep.cancel_inbox ctx.deep ~session_id
                    ~inbox_id
              | `Steer ->
                  ignore
                    (Session_deep.change_delivery ctx.deep ~session_id
                       ~inbox_id ~delivery:"steer")
              | `Queue ->
                  ignore
                    (Session_deep.change_delivery ctx.deep ~session_id
                       ~inbox_id ~delivery:"queue"));
          on_shell =
            (fun command ->
              (* prompt shell mode -> session.shell: the original
                 sends async; the Shell message lands in history
                 at submit (running) in transcript order, then
                 settles in place, so a busy turn and the next
                 queued prompt both see it in context. *)
              let session = !current_session in
              let directory = session_directory session in
              let id = Message.create_id () in
              let shell_id = Message.create_id () in
              let created = Message.now_ms () in
              ignore
                (Session.add_message session
                   (Message.shell ~id ~time_created:created
                      ~shellID:shell_id ~command ~status:"running" ()));
              (match Session_store.get ctx.store session.Session.id with
               | Some recorded when recorded == session -> ()
               | _ -> ignore (Session_store.put ctx.store session));
              persist_session ctx session;
              ignore
                (Thread.create
                   (fun () ->
                     let result =
                       Mini_live.run_shell_command ~directory command
                     in
                     let output = result.Mini_live.output in
                     ignore
                       (Session.replace_message session
                          (Message.shell ~id ~time_created:created
                             ~shellID:shell_id ~command ~status:"exited"
                             ~exit:
                               (float_of_int result.Mini_live.exit_code)
                             ~time_completed:(Message.now_ms ())
                             ~output:
                               {
                                 Message.output;
                                 cursor = String.length output;
                                 size = String.length output;
                                 truncated = false;
                               }
                             ()));
                     persist_session ctx session)
                   ());
              Ok ());
          on_session_changed =
            (fun session ->
              current_session := session;
              (match Session_store.get ctx.store session.Session.id with
               | Some recorded when recorded == session -> ()
               | _ -> ignore (Session_store.put ctx.store session)));
          on_refresh_data = (fun () -> Some (build_data ()));
          on_startup_data =
            (fun () ->
              Mutex.lock startup_data_mutex;
              let data =
                match !startup_data with
                | [] -> None
                | data :: rest ->
                    startup_data := rest;
                    Some data
              in
              Mutex.unlock startup_data_mutex;
              data);
          on_rename_submit =
            (fun session_id title ->
              match Session_store.get ctx.store session_id with
              | None -> Error ("Session not found: " ^ session_id)
              | Some target ->
                  target.Session.title <- Some title;
                  Session.touch target;
                  persist_session ctx target;
                  Ok ());
          on_session_delete =
            (fun session_id ->
              let result =
                match ctx.wired with
                | Some wired ->
                    Result.map_error Store_wiring.error_to_string
                      (Store_wiring.remove_session wired session_id)
                | None -> (
                    match Session_store.remove ctx.store session_id with
                    | Ok () -> Ok ()
                    | Error (Session_store.Not_found id) ->
                        Error ("Session not found: " ^ id))
              in
              (match result with
               | Ok () ->
                   Goal_wire.notify_deleted session_id;
                   Tui_wiring.save_pinned
                     (List.filter
                        (fun pinned -> pinned <> session_id)
                        (Tui_wiring.load_pinned ()))
               | Error _ -> ());
              result);
          on_connect_selected =
            (fun state _value ->
              (* provider.connect entry: return to the model
                 picker after sign-in, refresh the integration
                 snapshot the dialog just opened with *)
              (match connect_executor with
               | Some executor ->
                   Connect_exec.set_on_connected executor
                     (Some
                        (fun integration_id state ->
                          Tui_app.open_after_sign_in state integration_id));
                   Tui_app.set_integrations state
                     (Connect_exec.integrations executor)
                   |> fun state -> Tui_app.open_dialog state Tui_app.Connect
               | None -> state));
          on_connect_prompt_warning =
            (fun state ->
              (* promptModelWarning entry: DialogIntegration with
                 no onConnected return -- signing in just closes *)
              (match connect_executor with
               | Some executor ->
                   Connect_exec.set_on_connected executor None;
                   Tui_app.set_integrations state
                     (Connect_exec.integrations executor)
                   |> fun state -> Tui_app.open_dialog state Tui_app.Connect
               | None -> state));
          on_mcp_sign_in =
            (fun state integration ->
              match connect_executor with
              | Some executor ->
                  Connect_exec.set_on_connected executor
                    (Some
                       (fun _integration_id state ->
                         Tui_app.open_dialog state Tui_app.Mcps));
                  let state =
                    Tui_app.set_integrations state
                      (Connect_exec.integrations executor)
                  in
                  let state, action =
                    Tui_app.open_connect_auto state integration
                  in
                  (match action with
                   | Tui_app.Continue -> state
                   | action -> Connect_exec.handle executor state action)
              | None -> state);
          on_connect_action =
            (fun state action ->
              match connect_executor with
              | Some executor -> Connect_exec.handle executor state action
              | None -> state);
          on_connect_poll =
            (fun state ->
              match connect_executor with
              | Some executor -> Connect_exec.poll executor state
              | None -> (state, false));
          on_secret_submit =
            (fun name value ->
              match
                env_secret_set ~session:!current_session ctx ~name
                  ~scope:Tool_hooks.Env_secret.Project ~value
              with
              | Ok _ -> Ok ()
              | Error message -> Error message);
          on_secret_remove =
            (fun name ->
              env_secret_remove ~session:!current_session ctx ~name
                ~scope:Tool_hooks.Env_secret.Project);
          on_plugin_action =
            (fun command ->
              match !plugin_action_hook with
              | Some action -> action ctx command
              | None -> Ok None);
          on_plugin_pending_dialogs =
            (fun on_dialog ->
              match !tui_plugin_pending_dialogs_hook with
              | Some present -> present on_dialog
              | None -> false);
          on_plugin_panel_close =
            (fun () ->
              match !tui_plugin_panel_close_hook with
              | Some close -> close ()
              | None -> ());
          on_plugin_slots =
            (fun input ->
              (* Idle-tick poll on the UI thread: a refresh thread
                 holds build_data_mutex for a whole full build
                 (git scans, catalog projections), and blocking
                 here queued keystrokes behind it -- the first-key
                 echo lag at startup. Serve the last texts while a
                 build is in flight; the next tick re-polls. *)
              if Mutex.try_lock build_data_mutex then
                Fun.protect
                  ~finally:(fun () -> Mutex.unlock build_data_mutex)
                  (fun () ->
                    match !tui_plugin_slots_hook with
                    | Some slots ->
                        let texts, events = slots input in
                        last_plugin_slot_texts := texts;
                        (texts, events)
                    | None -> ([], []))
              else (!last_plugin_slot_texts, []));
          on_plugin_command =
            (fun on_dialog id input ->
              Mutex.lock build_data_mutex;
              Fun.protect
                ~finally:(fun () -> Mutex.unlock build_data_mutex)
                (fun () ->
                  match !tui_plugin_dispatch_hook with
                  | Some dispatch -> dispatch on_dialog id input
                  | None -> []));
          on_service_restart =
            (fun () ->
              match
                Service.restart ~version
                  ~command:
                    [ Sys.executable_name; "serve"; "--service" ]
                  ()
              with
              | Ok _endpoint -> Ok ()
              | Error message -> Error message);
          on_location_reload =
            (fun () ->
              match !config_reload_hook with
              | Some reload ->
                  reload ctx ~paths:(Global_paths.current ())
                    ~directory
              | None -> Ok ());
          on_workspace_delete =
            (fun directory ->
              let wiring, project =
                workspace_wiring_for_session ctx !current_session
              in
              ignore
                (Worktree.remove wiring.Worktree_wire.service project
                   {
                     Worktree.project_id =
                       !current_session.Session.projectID;
                     directory;
                     force = false;
                   }));
          on_workspace_refresh =
            (fun () ->
              let wiring, project =
                workspace_wiring_for_session ctx !current_session
              in
              ignore
                (Worktree.refresh wiring.Worktree_wire.service project));
          on_workspace_move =
            (fun state mode selection ->
              let session = !current_session in
              let directory_result =
                match selection with
                | Worktree.Directory { directory; _ } -> Ok directory
                | Worktree.New name ->
                    let wiring, project =
                      workspace_wiring_for_session ctx session
                    in
                    (match
                       Worktree.create wiring.Worktree_wire.service
                         project
                         {
                           Worktree.project_id =
                             session.Session.projectID;
                           from = Some project.Worktree.worktree;
                           branch = None;
                           directory = None;
                           name =
                             (if String.trim name = "" then None
                              else Some (String.trim name));
                         }
                     with
                     | Ok created -> Ok created.Worktree.directory
                     | Error error ->
                         Error (Worktree.error_message error))
              in
              match directory_result with
              | Error _ as e -> e
              | Ok directory ->
                  if mode = `Move || state.Tui_app.workspace_recovery
                  then
                    match move_session_to ctx session directory with
                    | Ok moved ->
                        current_session := moved;
                        Ok moved
                    | Error _ as e -> e
                  else
                    (* ordinary Enter: navigate home at the
                       location (new empty session there) *)
                    let home =
                      Option.value (Sys.getenv_opt "HOME")
                        ~default:directory
                    in
                    (match
                       Session_deep.resolve_destination
                         ~session_directory:
                           session.Session.location.directory
                         ~home directory
                     with
                     | Error
                         (Session_deep.Destination_not_found directory) ->
                         Error
                           ("Directory does not exist: " ^ directory)
                     | Error
                         (Session_deep.Destination_not_directory
                            directory) ->
                         Error ("Not a directory: " ^ directory)
                     | Ok destination ->
                         let fresh =
                           Session.create_new
                             ~projectID:destination.project_id
                             ~location:
                               {
                                 Session.directory =
                                   destination.directory;
                                 workspaceID =
                                   destination.workspace_id;
                               }
                             ?subpath:destination.subpath ()
                         in
                         ignore (Session_store.put ctx.store fresh);
                         persist_session ctx fresh;
                         current_session := fresh;
                         Ok fresh));
          on_command =
            (fun name ->
              if name = "session.compact" then begin
                (* Manual /compact must reach the session: admit
                   + wake on the live session, not just a toast. *)
                compact_session_tui ctx !current_session.Session.id;
                true
              end
              else if name = "goal" || String.starts_with ~prefix:"goal:" name
              then
                let goal_text =
                  if String.length name > 5 then
                    String.sub name 5 (String.length name - 5)
                  else ""
                in
                match goal_of ctx with
                | Some goal ->
                    ignore
                      (Goal_wire.execute goal
                         ~session_id:!current_session.Session.id
                         {
                           Goal_wire.text = goal_text;
                           files = [];
                           agents = [];
                           skills = [];
                           delivery = Session_runner.Steer;
                         });
                    true
                | None -> true
              else true);
        }
      ~transport session
  in
  persist_session ctx !current_session;
  if !current_session != session then persist_session ctx session;
  close_context ctx;
  code

(* --- auth / models --- *)

(* --- auth login/logout/export/import/switch execution ---
   Handlers mirror packages/cli/src/commands/handlers/auth/*.ts:
   login/logout/switch run the Auth_login flow with clack-shaped
   output (intro/log/spinner/outro, log.error + outro "Failed" and
   exit 1 on error, handlePromptErrors); export/import print plain
   JSON / summary with the error message on stderr and exit 1.
   Credentials persist through Store_wiring (SQLite) when wired. *)

let auth_interactive () = Unix.isatty Unix.stdin && Unix.isatty Unix.stdout

let clack_lines prefix message =
  String.split_on_char '\n' message
  |> List.iteri (fun index line ->
         if index = 0 then Printf.printf "%s  %s\n" prefix line
         else Printf.printf "\xe2\x94\x82  %s\n" line);
  flush stdout

let auth_emit = function
  | Auth_login.Intro message ->
      Printf.printf "\xe2\x94\x8c  %s\n" message;
      flush stdout
  | Auth_login.Outro message ->
      Printf.printf "\xe2\x94\x82\n\xe2\x94\x94  %s\n\n" message;
      flush stdout
  | Auth_login.Spinner_start message ->
      Printf.printf "\xe2\x97\x87  %s\n" message;
      flush stdout
  | Auth_login.Spinner_stop (message, code) ->
      clack_lines (if code = 0 then "\xe2\x97\x86" else "\xe2\x96\xa0")
        message
  | Auth_login.Log_info message -> clack_lines "\xe2\x97\x8f" message
  | Auth_login.Log_step message -> clack_lines "\xe2\x97\x86" message
  | Auth_login.Log_success message -> clack_lines "\xe2\x97\x86" message
  | Auth_login.Log_error message -> clack_lines "\xe2\x96\xa0" message
  | Auth_login.Log_message message -> clack_lines "\xe2\x94\x82" message
  | Auth_login.Open_url url ->
      (* ui/prompt.ts openUrl: best effort, URL already printed. *)
      let opener =
        if Sys.file_exists "/usr/bin/xdg-open" then Some "xdg-open"
        else if Sys.file_exists "/usr/bin/open" then Some "open"
        else None
      in
      (match opener with
       | Some program -> (
           match Unix.fork () with
           | 0 ->
               let devnull =
                 Unix.openfile "/dev/null" [ Unix.O_CLOEXEC; Unix.O_WRONLY ] 0o600
               in
               Unix.dup2 devnull Unix.stdout;
               Unix.dup2 devnull Unix.stderr;
               (try Unix.execvp program [| program; url |] with _ -> ());
               exit 127
           | _ -> ()
           | exception _ -> ())
       | None -> ())

let auth_fail message =
  (* handlePromptErrors: log.error + outro "Failed", exit 1. The
     intro line is absent when the failure precedes intro (the
     requireInteractive checks), matching the original. *)
  Printf.printf "\xe2\x94\x82\n";
  clack_lines "\xe2\x96\xa0" message;
  Printf.printf "\xe2\x94\x82\n\xe2\x94\x94  Failed\n\n";
  flush stdout;
  1

let auth_connections ctx id =
  Auth_models.connections ~store:ctx.credentials ~integration_id:id
    ~env_names:(provider_env_names ctx id) ~getenv:Sys.getenv_opt
    ~shared:
      (Identity_wire.shared_groups
             ~entries:(Cli_wire.entries_configs ctx.config_entries)
         ~provider_id:id)
    ()

(* integration.list equivalent: built-in console/plan/plugin
   integrations, then catalog/configured/credential-only providers
   with key+env methods. Names prefer config, then catalog. *)
(* models-dev plugin activation registers catalog integrations
   (plugin/models-dev.ts integration.transform); before activation
   only builtin/configured/credential integrations exist, so e.g.
   anthropic is IntegrationNotFound until plugins load. *)
(* JS name.localeCompare approximation: case-insensitive, and
   punctuation weighs after letters (ICU variable weighting puts
   "ai&" after "AI/ML API", before "AIGROW"); map '&' to '`',
   between '/' and letters. *)
let locale_compare_name a b =
  let key name =
    String.map
      (fun c -> if c = '&' then '`' else Char.lowercase_ascii c)
      name
  in
  let by_key = String.compare (key a) (key b) in
  if by_key <> 0 then by_key else String.compare a b

let auth_integrations_of ~activated ~config ~entries ~catalog ~credentials :
    Auth_login.integration list =
  let configured = Option.value config.Config.providers ~default:[] in
  let snapshot_of id =
    List.find_opt
      (fun (snap : Models_catalog.snapshot) -> snap.provider.id = id)
      catalog
  in
  let env_names id =
    let configured_env =
      match List.assoc_opt id configured with
      | Some provider -> provider.Config.env
      | None -> None
    in
    match id with
    | "amazon-bedrock" -> [ "AWS_BEARER_TOKEN_BEDROCK" ]
    | "google-vertex" -> [ "GOOGLE_VERTEX_API_KEY" ]
    | _ -> (
        let known = Provider_env.env_names ?configured:configured_env id in
        if known <> [] then known
        else
          (* models-dev.ts: env names are the catalog environment *)
          match snapshot_of id with
          | Some snap -> snap.environment
          | None -> [])
  in
  let connections id =
    Auth_models.connections ~store:credentials ~integration_id:id
      ~env_names:(env_names id) ~getenv:Sys.getenv_opt
      ~shared:(Identity_wire.shared_groups
        ~entries:(Cli_wire.entries_configs entries) ~provider_id:id)
      ()
  in
  let catalog_name id =
    List.find_map
      (fun (snapshot : Models_catalog.snapshot) ->
        if snapshot.provider.id = id then Some snapshot.provider.name
        else None)
      catalog
  in
  let name_of id =
    match List.assoc_opt id configured with
    | Some { Config.name = Some name; _ } -> name
    | _ -> (
        (* provider plugin integration transforms rename these *)
        match id with
        | "xai" -> "xAI"
        | "bifrost" -> "Bifrost"
        | "kong" -> "Kong AI Gateway"
        | "litellm" -> "LiteLLM"
        | "portkey" -> "Portkey"
        | _ -> Option.value (catalog_name id) ~default:id)
  in
  let builtin =
    Connect.builtin_integrations ~connections_of:connections
    |> List.map (fun item ->
           let item = Connect.to_auth_login item in
           if item.Auth_login.name = item.id then
             { item with Auth_login.name = name_of item.id }
           else item)
  in
  let known = List.map (fun item -> item.Auth_login.id) builtin in
  let extra_ids =
    List.sort_uniq String.compare
      ((if activated then
          known_provider_ids
          @ List.map
              (fun (snapshot : Models_catalog.snapshot) ->
                snapshot.provider.id)
              catalog
        else [])
      @ List.map fst configured)
    |> List.filter (fun id -> not (List.mem id known))
  in
  (* models-dev.ts: every catalog provider with environment
     variables registers key + env methods; provider plugins then
     update/remove (github-copilot removes key, bedrock/vertex
     narrow env and add external, google renames to Gemini API
     key). Builtin plugin rows must not lose the catalog methods:
     OpenAI sign-in sat beside no API key entry before this. *)
  let merge_catalog_methods (item : Auth_login.integration) =
    let snapshot =
      List.find_opt
        (fun (snap : Models_catalog.snapshot) ->
          snap.provider.id = item.id)
        catalog
    in
    let has_key =
      List.exists
        (function Auth_login.Key_method _ -> true | _ -> false)
        item.methods
    in
    let has_env =
      List.exists
        (function Auth_login.Env_method _ -> true | _ -> false)
        item.methods
    in
    let methods =
      if item.id = "google" then
        List.map
          (function
            | Auth_login.Key_method key ->
                Auth_login.Key_method
                  { key with label = Some "Gemini API key" }
            | method_ -> method_)
          item.methods
      else item.methods
    in
    let methods =
      match snapshot with
      | Some snap when snap.environment <> [] && not has_key
                       && item.id <> "github-copilot" ->
          methods
          @ [
              Auth_login.Key_method
                {
                  label =
                    (match item.id with
                     | "google" -> Some "Gemini API key"
                     | "amazon-bedrock" -> Some "Bedrock API key"
                     | _ -> None);
                  form = None;
                };
            ]
      | _ -> methods
    in
    let methods =
      match snapshot with
      | Some snap when snap.environment <> [] && not has_env ->
          methods
          @ [
              Auth_login.Env_method
                {
                  names =
                    (match item.id with
                     | "amazon-bedrock" -> [ "AWS_BEARER_TOKEN_BEDROCK" ]
                     | "google-vertex" -> [ "GOOGLE_VERTEX_API_KEY" ]
                     | _ -> snap.environment);
                };
            ]
      | _ -> methods
    in
    let methods =
      match item.id with
      | "amazon-bedrock"
        when not
               (List.exists
                  (function
                    | Auth_login.External_method { id; _ } ->
                        id = "aws-profile"
                    | _ -> false)
                  methods) ->
          methods
          @ [
              Auth_login.External_method
                {
                  id = "aws-profile";
                  label = "AWS profile (SSO or named profile)";
                  form =
                    Some
                      [
                        Auth_login.form_field ~required:true
                          ~title:"AWS profile" ~custom:true
                          ~key:"profile" "string";
                      ];
                };
            ]
      | "google-vertex"
        when not
               (List.exists
                  (function
                    | Auth_login.External_method _ -> true | _ -> false)
                  methods) ->
          methods
          @ [
              Auth_login.External_method
                {
                  id = "adc";
                  label =
                    "Google Cloud credentials (gcloud auth or environment)";
                  form =
                    Some
                      [
                        Auth_login.form_field ~required:true
                          ~title:"Google Cloud project" ~custom:true
                          ~key:"project" "string";
                      ];
                };
            ]
      | _ -> methods
    in
    let name =
      if item.id = "google" then "Gemini API key" else item.name
    in
    { item with Auth_login.name; methods }
  in
  let extra_row id =
    let catalog_env =
      match snapshot_of id with
      | Some snap -> snap.environment
      | None -> []
    in
    let is_configured = List.mem_assoc id configured in
    let methods =
      if catalog_env <> [] then
        [
          Auth_login.Key_method { label = None; form = None };
          Auth_login.Env_method { names = env_names id };
        ]
      else if is_configured then
        (* config/plugin/provider.ts: configured providers get a
           manual key entry; env only when env is configured *)
        Auth_login.Key_method
          { label = Some "Manually enter API Key"; form = None }
        ::
        (match env_names id with
         | [] -> []
         | names -> [ Auth_login.Env_method { names } ])
      else
        [ Auth_login.Key_method { label = None; form = None } ]
    in
    {
      Auth_login.id;
      name = name_of id;
      metadata_source = None;
      experimental_status = None;
      methods;
      connections = connections id;
    }
  in
  (* plugin/websearch: five key+env integrations *)
  let websearch_rows =
    [
      ("exa", "Exa", "EXA_API_KEY");
      ("firecrawl", "Firecrawl", "FIRECRAWL_API_KEY");
      ("parallel", "Parallel", "PARALLEL_API_KEY");
      ("tavily", "Tavily", "TAVILY_API_KEY");
      ("tinyfish", "TinyFish", "TINYFISH_API_KEY");
    ]
    |> List.filter (fun (id, _, _) -> not (List.mem id known))
    |> List.map (fun (id, name, env_name) ->
           {
             Auth_login.id;
             name;
             metadata_source = None;
             experimental_status = None;
             methods =
               [
                 Auth_login.Key_method { label = None; form = None };
                 Auth_login.Env_method { names = [ env_name ] };
               ];
             connections =
               Auth_models.connections ~store:credentials
                 ~integration_id:id ~env_names:[ env_name ]
                 ~getenv:Sys.getenv_opt ();
           })
  in
  let rows =
    Cli_wire.auth_integrations ~entries ~credentials
      (List.map merge_catalog_methods
         (builtin @ List.map extra_row extra_ids @ websearch_rows))
  in
  (* v2.5.1 binary integration surface: gateway/local provider
     plugins (bifrost/kong/litellm/ollama/portkey/vllm) register no
     integration unless configured/credentialed; elevenlabs does.
     Method order is key, env, then oauth/external/command. *)
  let configured_ids = List.map fst configured in
  let credential_ids =
    List.map
      (fun (entry : Credential.entry) -> entry.integration_id)
      (Credential.all credentials)
  in
  let rows =
    List.filter
      (fun (row : Auth_login.integration) ->
        (not
           (List.mem row.id
              [ "bifrost"; "kong"; "litellm"; "ollama"; "portkey"; "vllm" ]))
        || List.mem row.id configured_ids
        || List.mem row.id credential_ids)
      rows
  in
  let rows =
    if List.exists (fun (r : Auth_login.integration) -> r.id = "elevenlabs") rows
    then rows
    else
      {
        Auth_login.id = "elevenlabs";
        name = "ElevenLabs";
        metadata_source = None;
        experimental_status = None;
        methods =
          [
            Auth_login.Key_method { label = None; form = None };
            Auth_login.Env_method { names = [ "ELEVENLABS_API_KEY" ] };
          ];
        connections = connections "elevenlabs";
      }
      :: rows
  in
  let normalize (row : Auth_login.integration) =
    let methods =
      List.filter_map
        (fun method_ ->
          match (row.id, method_) with
          | "azure", Auth_login.External_method { id = "azure-cli"; _ } ->
              None
          | ( ("lmstudio" | "modal" | "openrouter"),
              Auth_login.Key_method key ) ->
              Some (Auth_login.Key_method { key with label = None })
          | "azure", Auth_login.Key_method key ->
              Some
                (Auth_login.Key_method
                   {
                     key with
                     form =
                       Some
                         [
                           Auth_login.form_field ~required:true
                             ~title:"Enter Azure Resource Name"
                             ~placeholder:"e.g. my-models"
                             ~key:"resourceName" "string";
                         ];
                   })
          | "amazon-bedrock", Auth_login.Key_method key ->
              Some
                (Auth_login.Key_method
                   { key with label = Some "Bedrock API key" })
          | "amazon-bedrock", Auth_login.External_method ext ->
              Some
                (Auth_login.External_method
                   {
                     ext with
                     form =
                       Some
                         [
                           Auth_login.form_field ~required:true
                             ~title:"AWS profile"
                             ~description:
                               "No profiles found in your AWS \
                                configuration."
                             ~min_length:1 ~pattern:"\\S"
                             ~placeholder:"Profile name" ~custom:true
                             ~key:"profile" "string";
                         ];
                   })
          | "google-vertex", Auth_login.External_method ext ->
              Some
                (Auth_login.External_method
                   {
                     ext with
                     id = "google-adc";
                     form =
                       Some
                         [
                           Auth_login.form_field ~required:true
                             ~title:"Google Cloud project"
                             ~description:
                               "No projects found in your gcloud \
                                configuration."
                             ~min_length:1 ~pattern:"\\S"
                             ~placeholder:"Project ID" ~custom:true
                             ~key:"project" "string";
                           Auth_login.form_field ~required:true
                             ~title:"Location"
                             ~description:
                               "global serves the most models. Use us, \
                                eu, or a single region for data residency \
                                or regional quota."
                             ~min_length:1 ~pattern:"\\S"
                             ~placeholder:"Location"
                             ~default:(Json.String "global")
                             ~options:
                               [
                                 ("global", "global");
                                 ("us", "us");
                                 ("eu", "eu");
                               ]
                             ~custom:true ~key:"location" "string";
                         ];
                   })
          | "claude-agent", Auth_login.External_method ext ->
              Some
                (Auth_login.External_method
                   {
                     ext with
                     label = "Claude Code login (claude auth login)";
                   })
          | "alibaba", Auth_login.Env_method _ ->
              Some (Auth_login.Env_method { names = [ "DASHSCOPE_API_KEY" ] })
          | "meta", Auth_login.Env_method _ ->
              Some (Auth_login.Env_method { names = [ "META_MODEL_API_KEY" ] })
          | ( ("cloudflare-ai-gateway" | "cloudflare-workers-ai"),
              Auth_login.Key_method key ) ->
              let form =
                Option.map
                  (List.map (fun (field : Auth_login.form_field) ->
                       {
                         field with
                         placeholder =
                           Some
                             (if field.key = "gatewayId" then "e.g. my-gateway"
                              else
                                "e.g. 1234567890abcdef1234567890abcdef");
                       }))
                  key.form
              in
              Some (Auth_login.Key_method { key with form })
          | _ -> Some method_)
        row.methods
    in
    let rank = function
      | Auth_login.Key_method _ -> 0
      | Auth_login.Env_method _ -> 1
      | _ -> 2
    in
    {
      row with
      name =
        (if row.id = "claude-agent" then "Claude Agent" else row.name);
      methods =
        List.stable_sort
          (fun a b -> compare (rank a) (rank b))
          methods;
    }
  in
  let rows = List.map normalize rows in
  (* integration.ts list: name.localeCompare order *)
  List.stable_sort
    (fun (a : Auth_login.integration) (b : Auth_login.integration) ->
      locale_compare_name a.name b.name)
    rows

let auth_integrations ctx =
  refresh_connected ctx;
  let rows =
    auth_integrations_of ~activated:!integrations_activated ~config:ctx.config
      ~entries:ctx.config_entries ~catalog:ctx.catalog
      ~credentials:ctx.credentials
  in
  (* wellknown/plugin.ts rows join the integration list. *)
  let known = List.map (fun (row : Auth_login.integration) -> row.id) rows in
  let extra =
    List.filter
      (fun (row : Auth_login.integration) -> not (List.mem row.id known))
      (wellknown_integration_rows ctx)
  in
  if extra = [] then rows
  else
    List.stable_sort
      (fun (a : Auth_login.integration) (b : Auth_login.integration) ->
        locale_compare_name a.name b.name)
      (rows @ extra)

let auth_credential_create ctx ?label ?activate ~integration_id value =
  let label =
    match label with
    | Some _ as label -> label
    | None ->
        let base =
          match
            List.find_opt
              (fun (integration : Auth_login.integration) ->
                integration.id = integration_id)
              (auth_integrations ctx)
          with
          | Some integration -> integration.name
          | None -> integration_id
        in
        Some (Credential.unique_label ctx.credentials ~integration_id base)
  in
  match ctx.wired with
  | Some wired ->
      Store_wiring.credential_create wired ?label ?activate ~integration_id
        value
      |> Result.map_error Store_wiring.error_to_string
      |> Result.map ignore
  | None ->
      ignore
        (Credential.create ctx.credentials ?label ?activate ~integration_id
           value);
      Ok ()

(* Integration.connection.remove: revoke remotely first
   (best-effort), then remove the local credential; the wired
   store persists the removal to SQLite. Defined before
   oauth_env below, so it reaches it through oauth_env_hook. *)
let auth_credential_remove ctx id =
  (* Revoke remotely first (best-effort, as the original), then
     delete from SQLite, and only then from the in-memory store:
     a failed database delete must not leave the credential gone
     in memory but present (and resurrecting) on disk. *)
  (match (!oauth_env_hook, Credential.get ctx.credentials id) with
   | Some build, Some entry -> (
       match entry.Credential.value with
       | Credential.OAuth _ as value ->
           ignore
             (Oauth_exec.revoke_impl (build ctx)
                ~integration_id:entry.integration_id value)
       | _ -> ())
   | _ -> ());
  match ctx.wired with
  | Some wired -> (
      match Store_wiring.credential_remove wired id with
      | Ok _ ->
          ignore (Credential.remove ctx.credentials id);
          Ok ()
      | Error error -> Error (Store_wiring.error_to_string error))
  | None ->
      ignore (Credential.remove ctx.credentials id);
      Ok ()

let auth_credential_activate ctx id =
  match ctx.wired with
  | Some wired ->
      Store_wiring.credential_activate wired id
      |> Result.map_error Store_wiring.error_to_string
      |> Result.map ignore
  | None ->
      ignore (Credential.activate ctx.credentials id);
      Ok ()

(* Interactive prompts (clack select/autocomplete/password/text
   shapes reduced to line input on the TTY; cancel = EOF). *)
let auth_read_line () =
  match input_line stdin with
  | line -> Ok (String.trim line)
  | exception End_of_file -> Error "Cancelled"

let auth_prompt_select message options =
  Printf.printf "\xe2\x94\x82\n\xe2\x97\x86  %s\n" message;
  List.iteri
    (fun index (_, label) ->
      Printf.printf "\xe2\x94\x82    %d. %s\n" (index + 1) label)
    options;
  Printf.printf "\xe2\x94\x82  > ";
  flush stdout;
  match auth_read_line () with
  | Error _ as error -> error
  | Ok answer -> (
      match int_of_string_opt answer with
      | Some number when number >= 1 && number <= List.length options ->
          Ok (fst (List.nth options (number - 1)))
      | _ -> (
          match
            List.find_opt
              (fun (value, label) ->
                String.lowercase_ascii value = String.lowercase_ascii answer
                || String.lowercase_ascii label
                   = String.lowercase_ascii answer)
              options
          with
          | Some (value, _) -> Ok value
          | None -> Error "Cancelled"))

let auth_prompt_secret message =
  Printf.printf "\xe2\x94\x82\n\xe2\x97\x86  %s\n\xe2\x94\x82  > " message;
  flush stdout;
  let original = Unix.tcgetattr Unix.stdin in
  let quiet = { original with Unix.c_echo = false } in
  Unix.tcsetattr Unix.stdin Unix.TCSANOW quiet;
  let result =
    match input_line stdin with
    | line -> Ok line
    | exception End_of_file -> Error "Cancelled"
  in
  Unix.tcsetattr Unix.stdin Unix.TCSANOW original;
  print_newline ();
  result

let auth_prompt_text message =
  Printf.printf "\xe2\x94\x82\n\xe2\x97\x86  %s\n\xe2\x94\x82  > " message;
  flush stdout;
  auth_read_line ()

(* Console device flow over Http_engine (connect.ml shapes); the
   attempt state lives in this closure. Non-console OAuth and
   command methods run through Oauth_exec. *)
(* Bodyless POST/PUT/PATCH must still send Content-Length: 0
   (fetch does; curl -X POST without data sends no length at all,
   which some servers treat as a dropped request, 2.6.1 #72112). *)
let bodyless_length_args method_ =
  match String.uppercase_ascii method_ with
  | "POST" | "PUT" | "PATCH" -> [ "-H"; "content-length: 0" ]
  | _ -> []

(* Body-only JSON over Http_engine: curl argv has no -i, so on the
   sqrequest engine the head is split off here; status handling
   matches the old curl shape (any HTTP status with a JSON body
   parses, transport failure is "request failed"). *)
let auth_http_body ~method_ ~url ~headers ~body ~curl_argv =
  match
    Http_engine.request ~method_ ~url ~headers ~body ~redirects:0
      ~curl_argv
      ~deadline:(Unix.gettimeofday () +. 30.0)
      ()
  with
  | Error _ -> Error "request failed"
  | Ok collected -> (
      let text =
        match collected.engine with
        | Sqrequest.Curl -> collected.raw
        | Sqrequest.Sqrequest _ -> (
            match Http_engine.split_head collected.raw with
            | Some (_status, _headers, body) -> body
            | None -> "")
      in
      match collected.status with
      | Unix.WEXITED 0 -> (
          match Json.parse text with
          | Ok json -> Ok json
          | Error _ -> Error text)
      | _ -> Error (if text = "" then "request failed" else text))

(* provider/opencode.ts send(): acceptJson + schemaBodyJson, and
   every Console request carries App.useragent via mapRequest.
   The replica sent neither accept nor User-Agent on the device
   flow, so the request shape differed from the original. *)
let auth_http_json ~url ~body ~headers =
  let headers =
    ("accept", "application/json")
    :: ("content-type", "application/json")
    :: ("user-agent", user_agent ())
    :: headers
  in
  let curl_argv _config =
    [ "curl"; "-sS"; "--max-time"; "30"; "-X"; "POST"; url ]
    @ List.concat_map (fun (k, v) -> [ "-H"; k ^ ": " ^ v ]) headers
    @ [ "--data-binary"; "@-" ]
  in
  auth_http_body ~method_:"POST" ~url ~headers
    ~body:(Some (Json.to_string body)) ~curl_argv

let auth_http_get_json ~url ~headers =
  let headers =
    ("accept", "application/json")
    :: ("user-agent", user_agent ())
    :: headers
  in
  let curl_argv _config =
    [ "curl"; "-sS"; "--max-time"; "30"; url ]
    @ List.concat_map (fun (k, v) -> [ "-H"; k ^ ": " ^ v ]) headers
  in
  auth_http_body ~method_:"GET" ~url ~headers ~body:None ~curl_argv

(* Oauth_exec transport: the shared Http_engine transport in
   Oauth_exec (status/headers/body, no redirect following --
   LiteLLM posts must not replay codes). *)
let oauth_transport = Oauth_exec.curl_transport

let oauth_storage_path () =
  Filename.concat (Global_paths.current ()).state "plugin-storage.json"

let oauth_storage_load () =
  match
    (let ic = open_in_bin (oauth_storage_path ()) in
     let text = really_input_string ic (in_channel_length ic) in
     close_in ic;
     Json.parse text)
  with
  | Ok (Json.Object fields) -> fields
  | _ -> []
  | exception _ -> []

let oauth_env ctx : Oauth_exec.env =
    {
      Oauth_exec.transport = oauth_transport;
      user_agent = user_agent ();
      now_ms = (fun () -> int_of_float (Unix.gettimeofday () *. 1000.));
      sleep_ms = (fun ms -> Unix.sleepf (float_of_int ms /. 1000.));
      getenv = Sys.getenv_opt;
      save =
        (fun ~integration_id ~label value ->
          auth_credential_create ctx ?label ~integration_id value);
      storage_get =
        (fun key -> List.assoc_opt key (oauth_storage_load ()));
      storage_set =
        (fun key value ->
          let fields =
            (key, value)
            :: List.remove_assoc key (oauth_storage_load ())
          in
          let path = oauth_storage_path () in
          (try Unix.mkdir (Filename.dirname path) 0o700 with _ -> ());
          let oc = open_out_bin path in
          output_string oc (Json.to_string (Json.Object fields));
          close_out oc;
          Unix.chmod path 0o600);
      active_credential =
        (fun integration_id ->
          Credential.all ctx.credentials
          |> List.filter (fun (entry : Credential.entry) ->
                 entry.integration_id = integration_id && entry.active)
          |> (function
               | entry :: _ -> Some entry.Credential.value
               | [] -> None));
      command_of =
        (fun ~integration_id ~method_id ->
          auth_integrations ctx
          |> List.find_opt (fun item -> item.Auth_login.id = integration_id)
          |> fun found ->
          Option.bind found (fun item ->
                 List.find_map
                   (function
                     | Auth_login.Command_method { id; command; _ }
                       when id = method_id ->
                         Some command
                     | _ -> None)
                   item.Auth_login.methods));
      litellm_base_url =
        (match List.assoc_opt "litellm" (configured_providers ctx) with
         | Some provider -> (
             match provider.Config.settings with
             | Some settings -> (
                 match Json.find "baseURL" settings with
                 | Some (Json.String url) -> Some url
                 | _ -> None)
             | None -> None)
         | None -> None);
    }

let oauth_executor ctx = Oauth_exec.create (oauth_env ctx)

let () = oauth_env_hook := Some oauth_env

(* Identity token service over the same transport/clock; renewed
   credentials persist under the identity integration. *)
let build_identity_service ctx =
  Cli_wire.identity_service ~env:(oauth_env ctx)
    ~entries:ctx.config_entries ~credentials:ctx.credentials
    ~save:(fun ~integration_id value ->
      auth_credential_create ctx ~integration_id value)

let () = identity_service_hook := Some build_identity_service

(* Identity sign-in attempt (identity/oidc.ts authorize): loopback
   callback or pasted redirect, settled credential stored under
   the identity integration. *)
let identity_attempt :
    (string * string * Oauth_exec.authorization) option ref =
  ref None

let identity_oauth_connect ctx ~integration_id:_ ~method_id =
  let prefix = "identity:" in
  if
    String.length method_id <= String.length prefix
    || String.sub method_id 0 (String.length prefix) <> prefix
  then None
  else
    let identity_id =
      String.sub method_id (String.length prefix)
        (String.length method_id - String.length prefix)
    in
    let entries = Cli_wire.entries_configs ctx.config_entries in
    match List.assoc_opt identity_id (Identity_wire.configured entries) with
    | Some (Identity.Oidc identity) -> (
        match
          Identity.authorize (oauth_env ctx) ~id:identity_id ~identity
        with
        | Error message -> Some (Error message)
        | Ok authorization ->
            let attempt_id =
              "con_" ^ Message.Identifier.ascending ()
            in
            identity_attempt :=
              Some (attempt_id, identity_id, authorization);
            let now = int_of_float (Unix.gettimeofday () *. 1000.) in
            Some
              (Ok
                 {
                   Auth_login.attempt_id;
                   url = authorization.url;
                   instructions = authorization.instructions;
                   mode = "auto";
                   paste = authorization.paste;
                   notice = authorization.notice;
                   created_ms = now;
                   expires_ms =
                     Option.value authorization.expires_at
                       ~default:(now + 10 * 60 * 1000);
                 }))
    | _ -> None

let identity_oauth_status ctx ~attempt_id =
  match !identity_attempt with
  | Some (id, identity_id, authorization) when id = attempt_id -> (
      match authorization.poll () with
      | None -> Some (Ok Auth_login.Pending)
      | Some (Oauth_exec.Failed message) ->
          identity_attempt := None;
          Some (Ok (Auth_login.Failed message))
      | Some (Oauth_exec.Settled (label, value)) ->
          identity_attempt := None;
          Some
            (match
               auth_credential_create ctx ?label
                 ~integration_id:(Identity.integration_id identity_id)
                 value
             with
             | Ok () -> Ok Auth_login.Complete
             | Error message -> Ok (Auth_login.Failed message)))
  | _ -> None

let auth_client ctx : Auth_login.client =
  let device = ref None in
  let executor = oauth_executor ctx in
  let json_string json key =
    Option.bind (Json.find key json) Json.as_string
  in
  {
    Auth_login.load_integrations = (fun () -> Ok (auth_integrations ctx));
    wellknown_add =
      (fun url ->
        (* WellKnown.add: fetch + persist the manifest and source;
           the Updated publish reloads its config document, and
           the integration row (hostname + command login) joins
           load_integrations for resolution. *)
        match Wellknown.add (wellknown_service ctx) url with
        | Ok _entry -> Ok ()
        | Error message -> Error message);
    connect_key =
      (fun ~integration_id ~key ~answer ->
        let metadata =
          match answer with
          | Some fields when fields <> [] -> Some fields
          | _ -> None
        in
        auth_credential_create ctx ~integration_id
          (Credential.Key { key; metadata }));
    connect_external =
      (fun ~integration_id ~method_id ~answer ->
        let metadata =
          match answer with
          | Some fields when fields <> [] -> Some fields
          | _ -> None
        in
        auth_credential_create ctx ~integration_id
          (Credential.External { method_id; metadata }));
    oauth_connect =
      (fun ~integration_id ~method_id ~answer ~label ->
        if
          integration_id = Connect.console_integration_id
          && method_id = Connect.console_method_id
        then
          let server =
            match answer with
            | Some fields -> (
                match List.assoc_opt "server" fields with
                | Some (Json.String value) -> value
                | _ -> Connect.console_default_server)
            | None -> Connect.console_default_server
          in
          match Connect.normalize_server server with
          | Error _ as error -> error
          | Ok server -> (
              let url, body = Connect.console_device_code_request ~server in
              match auth_http_json ~url ~body ~headers:[] with
              | Error _ as error -> error
              | Ok json -> (
                  match
                    ( json_string json "device_code",
                      json_string json "user_code",
                      json_string json "verification_uri_complete" )
                  with
                  | Some device_code, Some user_code, Some verification ->
                      let interval_ms =
                        Option.value
                          (Option.bind (Json.find "interval" json)
                             Json.as_int)
                          ~default:5
                        * 1000
                      in
                      let expires_ms =
                        int_of_float (Unix.gettimeofday () *. 1000.)
                        + (Option.value
                             (Option.bind (Json.find "expires_in" json)
                                Json.as_int)
                             ~default:900
                          * 1000)
                      in
                      device :=
                        Some (server, device_code, ref interval_ms, ref 0);
                      (match
                         Connect.console_verification_url ~server
                           verification
                       with
                       | Error _ as error -> error
                       | Ok url ->
                           Ok
                             {
                               Auth_login.attempt_id =
                                 "con_" ^ Message.Identifier.ascending ();
                               url;
                               instructions =
                                 Connect.console_instructions user_code;
                               mode = "auto";
                               paste = false;
                               notice = None;
                               created_ms =
                                 int_of_float (Unix.gettimeofday () *. 1000.);
                               expires_ms;
                             })
                  | _ -> Error "Device authorization failed"))
        else
          match identity_oauth_connect ctx ~integration_id ~method_id with
          | Some result -> result
          | None ->
              executor.Oauth_exec.oauth_connect ~integration_id ~method_id
                ~answer ~label);
    oauth_status =
      (fun ~integration_id ~attempt_id ->
        match identity_oauth_status ctx ~attempt_id with
        | Some result -> result
        | None -> (
            match !device with
        | None -> executor.Oauth_exec.oauth_status ~integration_id ~attempt_id
        | Some (server, device_code, interval, next_poll_ms) -> (
            (* Never sleep here: the TUI wiring loop calls this on
               its idle tick, and sleeping the device interval
               (5s+) froze mouse/key handling in the dialog --
               link/button clicks and ESC appeared dead. Gate by
               time instead and report Pending until due. *)
            let now_ms = int_of_float (Unix.gettimeofday () *. 1000.) in
            if now_ms < !next_poll_ms then Ok Auth_login.Pending
            else (
              next_poll_ms := now_ms + !interval;
            let url, body =
              Connect.console_device_token_request ~server ~device_code
            in
            match auth_http_json ~url ~body ~headers:[] with
            | Error message -> Ok (Auth_login.Failed message)
            | Ok json -> (
                match json_string json "error" with
                | Some error -> (
                    match Connect.device_poll_step (`Error error) with
                    | Connect.Device_pending -> Ok Auth_login.Pending
                    | Connect.Device_slow_down ->
                        interval :=
                          Connect.device_next_interval_ms
                            ~interval_ms:!interval Connect.Device_slow_down;
                        next_poll_ms := now_ms + !interval;
                        Ok Auth_login.Pending
                    | Connect.Device_failed message ->
                        Ok (Auth_login.Failed message)
                    | Connect.Device_token -> Ok Auth_login.Pending)
                | None -> (
                    match
                      ( json_string json "access_token",
                        json_string json "refresh_token" )
                    with
                    | Some access, Some refresh ->
                        let expires =
                          int_of_float (Unix.gettimeofday () *. 1000.)
                          + (Option.value
                               (Option.bind (Json.find "expires_in" json)
                                  Json.as_int)
                               ~default:0
                            * 1000)
                        in
                        (* credential(): user + orgs, org choice,
                           account/email/org metadata + label *)
                        let headers =
                          [ ("authorization", "Bearer " ^ access) ]
                        in
                        (* credential(): user + orgs concurrent
                           (Effect.all concurrency 2), not serial *)
                        let user_slot = ref None in
                        let user_thread =
                          Thread.create
                            (fun () ->
                              user_slot :=
                                Some
                                  (auth_http_get_json
                                     ~url:(Connect.console_user_url ~server)
                                     ~headers))
                            ()
                        in
                        let orgs_json =
                          auth_http_get_json
                            ~url:(Connect.console_orgs_url ~server)
                            ~headers
                        in
                        Thread.join user_thread;
                        let user =
                          Option.value !user_slot
                            ~default:(Error "request failed")
                        in
                        let orgs =
                          match orgs_json with
                          | Ok (Json.Array items) ->
                              List.filter_map
                                (fun item ->
                                  match
                                    ( json_string item "id",
                                      json_string item "name" )
                                  with
                                  | Some id, Some name -> Some (id, name)
                                  | _ -> None)
                                items
                          | _ -> []
                        in
                        let account_id, email =
                          match user with
                          | Ok json ->
                              ( Option.value (json_string json "id")
                                  ~default:"",
                                Option.value (json_string json "email")
                                  ~default:"" )
                          | Error _ -> ("", "")
                        in
                        let metadata =
                          match
                            Connect.console_choose_org
                              ~org_id:(json_string json "org_id") orgs
                          with
                          | Ok org ->
                              Connect.console_credential_metadata ~server
                                ~account_id ~email ~org
                          | Error _ ->
                              [ ("server", Json.String server) ]
                        in
                        (match
                           auth_credential_create ctx
                             ?label:(Connect.console_label metadata)
                             ~integration_id:Connect.console_integration_id
                             (Credential.OAuth
                                {
                                  method_id = Connect.console_method_id;
                                  refresh;
                                  access;
                                  expires;
                                  metadata = Some metadata;
                                })
                         with
                         | Ok () -> Ok Auth_login.Complete
                         | Error message -> Ok (Auth_login.Failed message))
                    | _ -> Ok Auth_login.Pending))))));
    oauth_complete =
      (fun ~integration_id ~attempt_id ~code ->
        match !identity_attempt with
        | Some (id, _, authorization) when id = attempt_id -> (
            match authorization.submit with
            | Some submit -> submit code
            | None -> Error "This sign-in does not accept a pasted code")
        | _ ->
            executor.Oauth_exec.oauth_complete ~integration_id ~attempt_id
              ~code);
    oauth_cancel =
      (fun ~integration_id ~attempt_id ->
        device := None;
        (match !identity_attempt with
         | Some (id, _, authorization) when id = attempt_id ->
             authorization.cancel ();
             identity_attempt := None
         | _ -> ());
        executor.Oauth_exec.oauth_cancel ~integration_id ~attempt_id);
    command_connect = executor.Oauth_exec.command_connect;
    command_status = executor.Oauth_exec.command_status;
    command_cancel = executor.Oauth_exec.command_cancel;
    select_integration =
      (fun choices ->
        auth_prompt_select "Select integration"
          (List.map
             (fun (choice : Auth_login.choice) ->
               (choice.value, choice.label))
             choices));
    select_method =
      (fun options -> auth_prompt_select "Select login method" options);
    prompt_secret = auth_prompt_secret;
    prompt_code = auth_prompt_text;
    prompt_field =
      (fun field ->
        let title = Option.value field.Auth_login.title ~default:field.key in
        match auth_prompt_text title with
        | Error _ as error -> error
        | Ok "" -> Ok None
        | Ok value -> Ok (Some (Json.String value)));
    sleep_ms = (fun ms -> Unix.sleepf (float_of_int ms /. 1000.));
    emit = auth_emit;
  }

(* /connect executor over the auth client: oauth/command/key/
   external attempts poll through the wiring loop, accounts
   activate/rename/remove persist through the credential store,
   connected opens the model picker (openAfterSignIn). *)
let auth_credential_rename ctx id label =
  match ctx.wired with
  | Some wired ->
      Store_wiring.credential_update wired id ~label ()
      |> Result.map_error Store_wiring.error_to_string
      |> Result.map ignore
  | None ->
      if Credential.update ctx.credentials id ~label () then Ok ()
      else Error "Credential not found"

let connect_open_url url =
  let opener =
    if Sys.file_exists "/usr/bin/xdg-open" then Some "xdg-open"
    else if Sys.file_exists "/usr/bin/open" then Some "open"
    else None
  in
  match opener with
  | None -> Error "Could not open the browser"
  | Some program -> (
      match Unix.fork () with
      | 0 ->
          let devnull =
            Unix.openfile "/dev/null" [ Unix.O_CLOEXEC; Unix.O_WRONLY ] 0o600
          in
          Unix.dup2 devnull Unix.stdout;
          Unix.dup2 devnull Unix.stderr;
          (try Unix.execvp program [| program; url |] with _ -> ());
          exit 127
      | _ -> Ok ()
      | exception _ -> Error "Could not open the browser")

let build_connect_executor ctx =
  Connect_exec.create
    {
      Connect_exec.client = auth_client ctx;
      integrations =
        (fun () ->
          List.map Connect.of_auth_login (auth_integrations ctx));
      open_url = connect_open_url;
      copy = Tui_effects.copy_to_clipboard;
      rename_credential = auth_credential_rename ctx;
      remove_credential = auth_credential_remove ctx;
      activate_credential = auth_credential_activate ctx;
      on_connected =
        Some
          (fun integration_id state ->
            ctx.refresh_connected ();
            Tui_app.open_after_sign_in state integration_id);
      now_ms =
        (fun () -> int_of_float (Unix.gettimeofday () *. 1000.));
    }

let () = connect_executor_hook := Some build_connect_executor

let auth_parse_positionals ~help ~command ~value_flags args =
  if has_help args then begin
    print_string help;
    Error 0
  end
  else if has_version args then Error (print_version ())
  else
    match parse_spec ~command ~value_flags ~bool_flags:[] args with
    | Error message -> Error (error_exit help message)
    | Ok parsed -> Ok parsed

let auth_login_command ?(help = auth_login_help)
    ?(command = "opencode auth login") args =
  match
    auth_parse_positionals ~help ~command
      ~value_flags:[ ("--method", "--method"); ("--answer", "--answer") ]
      args
  with
  | Error code -> code
  | Ok parsed -> (
      match parsed.positionals with
      | [] | [ _ ] ->
          (* login.ts requireInteractive runs before intro/client
             creation: no target without a TTY fails immediately
             (even with a bogus --method), before context load. *)
          if parsed.positionals = [] && not (auth_interactive ()) then
            auth_fail
              "Pass an integration ID or name when running without an \
               interactive terminal"
          else
          let ctx = load_context () in
          let answers =
            List.filter_map
              (fun (name, value) ->
                if name = "--answer" then Some value else None)
              parsed.values
          in
          let result =
            Auth_login.login (auth_client ctx)
              {
                Auth_login.target =
                  (match parsed.positionals with
                   | [ target ] -> Some target
                   | _ -> None);
                method_target = value_of parsed "--method";
                answers;
                interactive = auth_interactive ();
              }
          in
          close_context ctx;
          (match result with Ok () -> 0 | Error message -> auth_fail message)
      | _ :: _extra :: _ ->
          error_exit help
            (unexpected_positionals (List.tl parsed.positionals)))

(* Interactive account picker (account.ts chooseIntegration /
   chooseCredential) runs before the flow when arguments are
   omitted on a TTY; non-interactive omission errors inside the
   flow with the original wording. *)
let auth_account_command ~kind args =
  let help, command =
    match kind with
    | `Logout -> (auth_logout_help, "opencode auth logout")
    | `Switch -> (auth_switch_help, "opencode auth switch")
  in
  match
    auth_parse_positionals ~help ~command ~value_flags:[] args
  with
  | Error code -> code
  | Ok parsed -> (
      match parsed.positionals with
      | [] | [ _ ] | [ _; _ ] ->
          (* switch.ts/logout.ts: requireInteractive runs before
             intro/client creation, so a non-TTY omission fails
             immediately instead of after context load. *)
          let interactive = auth_interactive () in
          if (not interactive) && parsed.positionals = [] then
            auth_fail
              "Pass an integration ID or name when running without an \
               interactive terminal"
          else if
            (not interactive)
            && (match parsed.positionals with [ _ ] -> true | _ -> false)
          then
            auth_fail
              "Pass a credential ID or label when running without an \
               interactive terminal"
          else
          let ctx = load_context () in
          let integrations =
            Auth_login.sort_integrations (auth_integrations ctx)
          in
          let target, credential =
            match parsed.positionals with
            | [ target; credential ] -> (Some target, Some credential)
            | [ target ] -> (Some target, None)
            | _ -> (None, None)
          in
          let pick () =
            if not interactive then Ok (target, credential)
            else
              let target_result =
                match target with
                | Some _ -> Ok target
                | None ->
                    let configured =
                      List.filter
                        (fun item ->
                          Auth_login.credential_connections item <> [])
                        integrations
                    in
                    if configured = [] then
                      Error "No stored credentials found"
                    else
                      Result.map Option.some
                        (auth_prompt_select "Select integration"
                           (List.map
                              (fun item ->
                                (item.Auth_login.id, item.Auth_login.name))
                              configured))
              in
              match target_result with
              | Error _ as error -> error
              | Ok None -> Ok (None, credential)
              | Ok (Some target_id) -> (
                  match credential with
                  | Some _ -> Ok (Some target_id, credential)
                  | None -> (
                      match
                        Auth_login.resolve_integration integrations target_id
                      with
                      | Error _ as error -> error
                      | Ok integration -> (
                          let credentials =
                            Auth_login.credential_connections integration
                          in
                          match credentials with
                          | [] -> Ok (Some target_id, None)
                          | _ ->
                              let action =
                                match kind with
                                | `Logout -> "log out"
                                | `Switch -> "switch to"
                              in
                              Result.map
                                (fun id -> (Some target_id, Some id))
                                (auth_prompt_select
                                   (Printf.sprintf
                                      "Select %s account to %s"
                                      integration.name action)
                                   (List.mapi
                                      (fun index (id, label) ->
                                        ( id,
                                          if index = 0 then
                                            label ^ " (active)"
                                          else label ))
                                      credentials)))))
          in
          let result =
            match pick () with
            | Error message -> Error message
            | Ok (target, credential) ->
                let input =
                  {
                    Auth_login.account_target = target;
                    credential_target = credential;
                    account_interactive = interactive;
                  }
                in
                (match kind with
                 | `Logout ->
                     Auth_login.logout
                       ~remove:(auth_credential_remove ctx)
                       (auth_client ctx) input
                 | `Switch ->
                     Auth_login.switch
                       ~activate:(auth_credential_activate ctx)
                       (auth_client ctx) input)
          in
          close_context ctx;
          (match result with Ok () -> 0 | Error message -> auth_fail message)
      | _ :: _ :: _extra :: _ ->
          error_exit help
            (unexpected_positionals
               (List.filteri (fun i _ -> i >= 2) parsed.positionals)))

let auth_export_command args =
  match
    auth_parse_positionals ~help:auth_export_help
      ~command:"opencode auth export" ~value_flags:[] args
  with
  | Error code -> code
  | Ok parsed -> (
      match parsed.positionals with
      | [] | [ _ ] ->
          (* Export answers from the integration/credential lists
             only; the original resolves an unknown target
             immediately instead of waiting on a catalog refresh
             or plugin load, so build those lists lightweight
             (cached/bundled catalog, direct store open). *)
          let paths, config, entries = load_config_only () in
          let start = Sys.getcwd () in
          let wired =
            match
              Store_wiring.open_default
                ~location:(Store_wiring.default_location ~version start)
                ()
            with
            | Ok wired -> Some wired
            | Error error ->
                raise
                  (handler_die
                     (Printf.sprintf "cannot open database %s: %s" paths.db
                        (Store_wiring.error_to_string error))
                     [])
          in
          let credentials =
            match wired with
            | Some wired -> Store_wiring.credentials wired
            | None -> Credential.create_store ()
          in
          let catalog =
            let base = Models_catalog.prepare (load_catalog_cached paths) in
            fst (Models_catalog.apply_config base config)
          in
          let result =
            Auth_login.export_output ~tty:(Unix.isatty Unix.stdout)
              ~integrations:
                (auth_integrations_of ~activated:!integrations_activated ~config ~entries ~catalog
                   ~credentials)
              ~target:
                (match parsed.positionals with
                 | [ target ] -> Some target
                 | _ -> None)
              (Credential.all credentials)
          in
          (match wired with
           | Some wired -> Store_wiring.close wired
           | None -> ());
          (match result with
           | Ok (warning, text) ->
               (match warning with
                | Some warning -> prerr_endline warning
                | None -> ());
               print_string text;
               flush stdout;
               0
           | Error message ->
               prerr_endline message;
               1)
      | _ :: _extra :: _ ->
          error_exit auth_export_help
            (unexpected_positionals (List.tl parsed.positionals)))

let auth_import_command args =
  match
    auth_parse_positionals ~help:auth_import_help
      ~command:"opencode auth import" ~value_flags:[] args
  with
  | Error code -> code
  | Ok parsed -> (
      match parsed.positionals with
      | [] | [ _ ] ->
          let file =
            match parsed.positionals with [ file ] -> Some file | _ -> None
          in
          if file = None && Unix.isatty Unix.stdin then begin
            prerr_endline Auth_login.import_no_input_error;
            1
          end
          else
            let text_result =
              match file with
              | Some path -> (
                  match open_in_bin path with
                  | channel ->
                      let text = really_input_string channel
                          (in_channel_length channel) in
                      close_in channel;
                      Ok text
                  | exception Sys_error _ ->
                      Error
                        (Printf.sprintf
                           "ENOENT: no such file or directory, open '%s'"
                           path))
              | None -> Ok (read_fd_all Unix.stdin)
            in
            (match text_result with
             | Error message ->
                 prerr_endline message;
                 1
             | Ok text ->
                 let ctx = load_context () in
                 (* Import through the wired store when present so
                    rows persist; Auth_login.import_text drives the
                    in-memory store, then new rows write through. *)
                 let before =
                   List.map
                     (fun (entry : Credential.entry) -> entry.id)
                     (Credential.all ctx.credentials)
                 in
                 let result = Auth_login.import_text ctx.credentials text in
                 let result =
                   match (result, ctx.wired) with
                   | Ok summary, Some wired ->
                       let fresh =
                         List.filter
                           (fun (entry : Credential.entry) ->
                             not (List.mem entry.id before))
                           (Credential.all ctx.credentials)
                       in
                       let rec write = function
                         | [] -> Ok summary
                         | (entry : Credential.entry) :: rest -> (
                             match
                               Store_wiring.credential_create wired
                                 ~id:entry.id ~label:entry.label
                                 ~activate:entry.active
                                 ~integration_id:entry.integration_id
                                 entry.value
                             with
                             | Ok _ -> write rest
                             | Error error ->
                                 Error (Store_wiring.error_to_string error))
                       in
                       write fresh
                   | result, _ -> result
                 in
                 close_context ctx;
                 (match result with
                  | Ok summary ->
                      prerr_endline summary;
                      0
                  | Error message ->
                      prerr_endline message;
                      1))
      | _ :: _extra :: _ ->
          error_exit auth_import_help
            (unexpected_positionals (List.tl parsed.positionals)))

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
            require_positionals ~help:auth_list_help ~max:0 parsed;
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
  parent_dispatch ~help:auth_help ~command:"opencode auth"
    ~subs:
      [
        ("list", auth_list_help, auth_list_command);
        ("login", auth_login_help, fun args -> auth_login_command args);
        ("logout", auth_logout_help, auth_account_command ~kind:`Logout);
        ("export", auth_export_help, auth_export_command);
        ("import", auth_import_help, auth_import_command);
        ("switch", auth_switch_help, auth_account_command ~kind:`Switch);
      ]
    args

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
            (unexpected_positionals parsed.positionals)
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
          | Some text ->
              Result.map Option.some (parse_int_flag "--max-count" text)
        in
        match (format, max_count) with
        | Error message, _ | _, Error message ->
            error_exit session_list_help message
        | Ok format, Ok max_count ->
            require_positionals ~help:session_list_help ~max:0 parsed;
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
        require_positionals ~help:session_delete_help ~max:1 parsed;
        match parsed.positionals with
        | [] ->
            error_exit session_delete_help
              "Missing required argument: sessionID"
        | session_id :: _ ->
            (* The sessionID schema (string starting with "ses")
               is validated by the server route before any lookup;
               an empty id never reaches it (empty path segment).
               Both error immediately, before context load. *)
            if session_id = "" then begin
              prerr_endline "UnsupportedContentType";
              1
            end
            else if
              String.length session_id < 3
              || String.sub session_id 0 3 <> "ses"
            then begin
              prerr_endline "Expected a string starting with \"ses\"";
              prerr_endline "  at [\"sessionID\"]";
              1
            end
            else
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
        require_positionals ~help:session_export_help ~max:1 parsed;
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
            if
              String.length session_id < 3
              || String.sub session_id 0 3 <> "ses"
            then begin
              prerr_endline "Expected a string starting with \"ses\"";
              prerr_endline "  at [\"sessionID\"]";
              1
            end
            else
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
        require_positionals ~help:session_import_help ~max:1 parsed;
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
                match Credential_chain.http ~meth:"GET" file with
                | Ok (status, body) when status >= 200 && status < 300 ->
                    Ok body
                | Ok (status, _) ->
                    Error
                      (Printf.sprintf
                         "Failed to read session data: Failed to fetch \
                          session data: %s"
                         (Http_server.reason status))
                | Error message ->
                    Error ("Failed to read session data: " ^ message)
              else if is_directory file then
                Error
                  "Failed to read session data: Directories cannot be \
                   read like files"
              else
                try Ok (read_file file)
                with Sys_error _ ->
                  Error
                    (Printf.sprintf
                       "Failed to read session data: ENOENT: no such \
                        file or directory, open '%s'"
                       file)
            in
            match text with
            | Error message ->
                raise
                  (handler_fail message
                       [ "at cli.session.import \
                          (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
                         "at cli.session.import (definition) \
                          (/$bunfs/root/chunk-zmzz6gph.js:2:1538)" ])
            | Ok text ->
                let ctx = load_context () in
                let directory =
                  match value_of parsed "--directory" with
                  | Some dir when dir <> "" ->
                      if Filename.is_relative dir then
                        Filename.concat (Sys.getcwd ()) dir
                      else dir
                  | _ -> Sys.getcwd ()
                in
                let result =
                  Session_cmd.import_into ~directory
                    ~project_id:(project_id_of directory) ctx.store text
                in
                (match result with
                 | Ok (Session_cmd.Imported session_id) ->
                     (match Session_store.get ctx.store session_id with
                      | Some session -> persist_session ctx session
                      | None -> ());
                     print_string
                       (Session_cmd.import_output
                          (Session_cmd.Imported session_id))
                 | Ok Session_cmd.Already_exists ->
                     prerr_string
                       (Session_cmd.import_output Session_cmd.Already_exists)
                 | Error message -> prerr_endline message);
                close_context ctx;
                (match result with Ok _ -> 0 | Error _ -> 1)))

let session_command args =
  parent_dispatch ~help:session_help ~command:"opencode session"
    ~subs:
      [
        ("list", session_list_help, session_list_command);
        ("delete", session_delete_help, session_delete_command);
        ("export", session_export_help, session_export_command);
        ("import", session_import_help, session_import_command);
      ]
    args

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
        (* handlers/acp.ts: OPENCODE_CLIENT=acp for provider headers *)
        Unix.putenv "OPENCODE_CLIENT" "acp";
        if parsed.positionals <> [] then
          error_exit acp_help
            (unexpected_positionals parsed.positionals)
        else if has_bool parsed "--login" then auth_login_command []
        else begin
          flush_deps_gate ();
          let ctx = load_context () in
          (* The ACP server owns its session store; the turn closure
             reads history from it once create_server returns. *)
          let acp_store = ref None in
          let acp_server = ref None in
          (* acp/translate.ts sessionEvent fold, one translator per
             session: root updates emit directly, child updates
             route through emit_child_live (child.ts project). *)
          let make_translator ~cwd ~sink =
            let assistant_id = Message.create_id () in
            let events = ref [] in
            let emit = sink in
                let tools = Hashtbl.create 8 in
                let tool_of id name =
                  match Hashtbl.find_opt tools id with
                  | Some tool -> tool
                  | None ->
                      let tool =
                        ( Option.value name ~default:"tool",
                          ref (Some (Message.Object [])),
                          ref None )
                      in
                      Hashtbl.replace tools id tool;
                      tool
                in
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
                  | Turn.Tool_input_start { id; name; _ } ->
                      ignore (tool_of id (Some name));
                      emit
                        (Acp.pending_tool_call ~cwd ~tool_call_id:id
                           ~tool_name:name
                           ~input:(Some (Message.Object [])))
                  | Turn.Tool_call { id; name; input; _ } ->
                      let _, input_ref, _ = tool_of id (Some name) in
                      input_ref := Some input;
                      emit
                        (Acp.running_tool_update ~cwd ~tool_call_id:id
                           ~tool_name:name ~input:(Some input))
                  | Turn.Tool_progress { id; metadata } -> (
                      match Hashtbl.find_opt tools id with
                      | None -> ()
                      | Some (name, input_ref, metadata_ref) ->
                          metadata_ref := Some metadata;
                          emit
                            (Acp.running_tool_update ~cwd
                               ~tool_call_id:id ~tool_name:name
                               ~input:!input_ref))
                  | Turn.Tool_result { id; name; result; metadata; _ } ->
                      let tool_name, input_ref, metadata_ref =
                        tool_of id (Some name)
                      in
                      Hashtbl.remove tools id;
                      let field key =
                        match result with
                        | Message.Object fields ->
                            List.assoc_opt key fields
                        | _ -> None
                      in
                      (match field "type" with
                       | Some (Message.String "error") ->
                           let error =
                             match field "value" with
                             | Some (Message.String message) -> message
                             | Some (Message.Object fields) -> (
                                 match List.assoc_opt "error" fields with
                                 | Some (Message.Object error) -> (
                                     match
                                       List.assoc_opt "message" error
                                     with
                                     | Some (Message.String message) ->
                                         message
                                     | _ -> "")
                                 | _ -> "")
                             | _ -> ""
                           in
                           emit
                             (Acp.error_tool_update ~cwd
                                ~tool_call_id:id ~tool_name
                                ~input:!input_ref
                                ~metadata:
                                  (match metadata with
                                   | Some _ -> metadata
                                   | None -> !metadata_ref)
                                ~content:[] ~error)
                       | _ ->
                           let content =
                             match (field "type", field "value") with
                             | Some (Message.String "text"), Some (Message.String text) ->
                                 [ Message.ToolText { text } ]
                             | Some (Message.String "content"), Some (Message.Array items) ->
                                 List.filter_map
                                   (function
                                     | Message.Object fields -> (
                                         match
                                           ( List.assoc_opt "type" fields,
                                             List.assoc_opt "text" fields,
                                             List.assoc_opt "uri" fields,
                                             List.assoc_opt "mime" fields )
                                         with
                                         | Some (Message.String "text"), Some (Message.String text), _, _ ->
                                             Some (Message.ToolText { text })
                                         | Some (Message.String "file"), _, Some (Message.String uri), Some (Message.String mime) ->
                                             Some
                                               (Message.ToolFile
                                                  { uri; mime; name = None })
                                         | _ -> None)
                                     | _ -> None)
                                   items
                             | _, Some value ->
                                 [
                                   Message.ToolText
                                     {
                                       text =
                                         Json.to_string
                                           (Acp.json_of_message value);
                                     };
                                 ]
                             | _ -> []
                           in
                           emit
                             (Acp.with_completed_diffs ~cwd
                                {
                                  Acp.tool_name;
                                  input = !input_ref;
                                  metadata;
                                }
                                (Acp.completed_tool_update ~cwd
                                   ~tool_call_id:id ~tool_name
                                   ~input:!input_ref ~metadata ~content)))
                  | _ -> ()
                in
                (events, emit_event)
          in
          (* acp/permission.ts: ask the client via
             session/request_permission; no channel or a failed
             round trip rejects. Shared by the prompt turn and
             background/woken turns. *)
          let acp_ask request =
            match !acp_server with
            | None ->
                (Permission.Reject, Some Permission.permission_rejected_feedback)
            | Some server -> (
                let cwd =
                  match
                    Session_store.get ctx.store request.Permission.session_id
                  with
                  | Some session -> session.Session.location.directory
                  | None -> Sys.getcwd ()
                in
                match
                  Acp.request_permission server
                    ?child:
                      (match
                         Session_store.get ctx.store
                           request.Permission.session_id
                       with
                       | Some child_session ->
                           Option.map snd (acp_child_of ctx child_session)
                       | None -> None)
                    ~cwd request
                with
                | Ok reply -> (reply, None)
                | Error _ ->
                    ( Permission.Reject,
                      Some Permission.permission_rejected_feedback ))
          in
          let turn ~session_id ~prompt:prepared ~emit =
            let session =
              Option.bind !acp_store (fun store ->
                  Session_store.get store session_id)
            in
            match session with
            | None ->
                Error
                  (Acp.service_failure ("Session not found: " ^ session_id))
            | Some session ->
                let cwd = session.Session.location.directory in
                let events, emit_event =
                  make_translator ~cwd ~sink:emit
                in
                let model =
                  Option.value session.Session.model
                    ~default:empty_model_ref
                in
                let agent_id =
                  Option.value session.Session.agent
                    ~default:(default_agent_id ctx)
                in
                (* turn.ts submit: synthetic context first (steer,
                   resume:false), then compaction / catalog command
                   / prompt with files+skills. Previously only the
                   visible text was admitted and the rest dropped. *)
                if prepared.Acp.synthetic <> [] then
                  ignore
                    (Session_deep.admit ctx.deep ~session_id
                       ~id:("msg_" ^ Message.Identifier.ascending ())
                       ~kind:"synthetic"
                       ~payload:
                         (Json.Object
                            [
                              ( "text",
                                Json.String
                                  (String.concat "\n\n"
                                     prepared.Acp.synthetic) );
                              ( "description",
                                Json.String "ACP embedded context" );
                            ])
                       ~delivery:"steer"
                       ~admitted_after:(Session.count session));
                let slash = prepared.Acp.slash in
                let command_names =
                  Server_seed.commands_with
                    ~plugin_commands:ctx.plugin_commands
                    ~entries:ctx.config_entries ~mcp_prompts:[] ctx.config
                  |> List.filter_map (fun command ->
                         match Json.find "name" command with
                         | Some (Json.String name) -> Some name
                         | _ -> None)
                in
                let outcome =
                  match slash with
                  | Some ("compact", _) ->
                      compact_session_now ctx session_id;
                      `Done
                  | Some (name, args)
                    when List.mem name command_names -> (
                      match !acp_command_hook with
                      | Some hook -> (
                          match
                            hook ctx ~directory:cwd ~session_id ~name
                              ~text:args
                          with
                          | Ok true -> `Command
                          | Ok false -> `Done
                          | Error message -> `Error message)
                      | None -> `Prompt)
                  | _ -> `Prompt
                in
                (match outcome with
                 | `Done ->
                     Ok (Acp.prompt_response ~terminal:Acp.Succeeded ())
                 | `Error message -> Error (Acp.service_failure message)
                 | `Command ->
                     (* turn.ts execute: command prompt returns
                        succeeded at once; the admitted turn streams
                        behind it through the live emit. *)
                     ignore
                       (Thread.create
                          (fun () ->
                            ignore
                              (stream_turn ~ask:acp_ask ctx ~session
                                 ~agent_id
                                 ~model:
                                   (Option.value session.Session.model
                                      ~default:model)
                                 ~emit:emit_event);
                            persist_session ctx session)
                          ());
                     Ok (Acp.prompt_response ~terminal:Acp.Succeeded ())
                 | `Prompt ->
                     let skill =
                       match slash with
                       | Some (name, _) ->
                           List.find_opt
                             (fun (skill : Instructions.skill) ->
                               skill.id = name)
                             (skills_of ~directory:cwd ctx)
                       | None -> None
                     in
                     (match skill with
                      | Some skill ->
                          ignore
                            (Session.add_message session
                               (Message.Skill
                                  {
                                    base =
                                      {
                                        Message.id = Message.create_id ();
                                        metadata = None;
                                        time_created = Message.now_ms ();
                                      };
                                    skill = skill.id;
                                    name = skill.name;
                                    text = skill.content;
                                  }))
                      | None -> ());
                     let files =
                       match prepared.Acp.files with
                       | [] -> None
                       | files ->
                           Some
                             (List.map
                                (fun (uri, name) ->
                                  Message.Object
                                    ([ ("uri", Message.String uri) ]
                                    @
                                    match name with
                                    | Some name ->
                                        [ ("name", Message.String name) ]
                                    | None -> []))
                                files)
                     in
                     let skills =
                       Option.map
                         (fun (skill : Instructions.skill) ->
                           [
                             Message.Object
                               [
                                 ("id", Message.String skill.id);
                                 ("name", Message.String skill.name);
                                 ("text", Message.String skill.content);
                               ];
                           ])
                         skill
                     in
                     ignore
                       (Session.add_message session
                          (Message.user ?files ?skills prepared.Acp.text));
                     persist_session ctx session;
                (match
                   stream_turn
                     ~ask:acp_ask
                     ctx ~session ~agent_id ~model ~emit:emit_event
                 with
                 | Error message -> (
                     (* acp/translate.ts failure(): the SessionError
                        rides as service/errorName/status/
                        retryAfterMs data. *)
                     match take_turn_error session_id message with
                     | Some error
                       when error.Message.type_ = "provider.auth" ->
                         Error Acp.auth_required
                     | Some error ->
                         Error
                           (Acp.service_failure ~service:"session"
                              ~error_name:error.Message.type_
                              ?status:error.Message.status
                              ?retry_after_ms:error.Message.retryAfterMs
                              (if error.Message.message = "" then
                                 "OpenCode prompt failed"
                               else error.Message.message))
                     | None -> Error (Acp.service_failure message))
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
                          ())))
          in
          (* acp/catalog.ts: models/modes/commands for
             configOptions + available_commands_update. *)
          let acp_catalog () =
            ensure_catalog ctx;
            let available =
              Models_catalog.available_catalog ~getenv:Sys.getenv_opt
                ~connected_ids:ctx.connected_ids ctx.catalog
            in
            let provider_name provider_id =
              match
                List.find_opt
                  (fun (snap : Models_catalog.snapshot) ->
                    snap.provider.id = provider_id)
                  available
              with
              | Some snap -> snap.provider.name
              | None -> provider_id
            in
            let models =
              Models_catalog.available_models available
              |> List.map (fun (model : Models_catalog.model_info) ->
                     {
                       Acp.provider_id = model.provider_id;
                       provider_name = provider_name model.provider_id;
                       model_id = model.id;
                       model_name = model.name;
                       variants =
                         List.map
                           (fun (variant : Models_catalog.variant) ->
                             variant.id)
                           model.variants;
                     })
            in
            let modes =
              Agent.list ctx.agents
              |> List.filter (fun (agent : Agent.info) ->
                     (agent.mode = Agent.Primary || agent.mode = Agent.All)
                     && not agent.hidden)
              |> List.map (fun (agent : Agent.info) ->
                     {
                       Acp.mode_id = agent.id;
                       mode_name = agent.name;
                       mode_description = agent.description;
                     })
            in
            let mcp_prompts =
              match !namespace_mcp_registry with
              | Some registry -> Mcp_wiring.prompts registry
              | None -> []
            in
            (* acp/catalog.ts: command.list (builtins, MCP prompts,
               config/markdown, plugin) minus ACP builtin compact;
               skills whose id no command claims. *)
            let acp_commands =
              Server_seed.commands_with
                ~plugin_commands:ctx.plugin_commands
                ~entries:ctx.config_entries ~mcp_prompts ctx.config
              |> List.filter_map (fun command ->
                     match Json.find "name" command with
                     | Some (Json.String name) when name <> "compact" ->
                         Some
                           ( name,
                             match Json.find "description" command with
                             | Some (Json.String text) -> text
                             | _ -> "" )
                     | _ -> None)
            in
            let claimed = "compact" :: List.map fst acp_commands in
            let acp_skills =
              List.filter_map
                (fun (skill : Instructions.skill) ->
                  if List.mem skill.id claimed then None
                  else
                    Some
                      (skill.id, Option.value skill.description ~default:""))
                (skills_of ctx)
            in
            {
              Acp.models;
              modes;
              default_model =
                (match Models_catalog.available_models available with
                | model :: _ -> Some (model.provider_id, model.id)
                | [] -> None);
              default_mode =
                Option.map
                  (fun (agent : Agent.info) -> agent.id)
                  (Agent.selected_default ctx.agents);
              commands = acp_commands;
              skills = acp_skills;
            }
          in
          let server =
            Acp.create_server ~version ~turn ~catalog:acp_catalog
              ~store:ctx.store ~persist:(persist_session ctx)
              ?db:(Option.map Store_wiring.db ctx.wired) ()
          in
          server.Acp.cancel_handler <-
            Some
              (fun session_id ->
                ignore (Session_execution.interrupt session_id));
          server.Acp.steer_handler <-
            Some
              (fun session_id prepared ->
                if not (Session_execution.is_active session_id) then false
                else begin
                  List.iter
                    (fun text ->
                      ignore
                        (Session_deep.admit ctx.deep ~session_id
                           ~id:("msg_" ^ Message.Identifier.ascending ())
                           ~kind:"synthetic"
                           ~payload:
                             (Json.Object [ ("text", Json.String text) ])
                           ~delivery:"steer" ~admitted_after:0))
                    prepared.Acp.synthetic;
                  ignore
                    (Session_deep.admit ctx.deep ~session_id
                       ~id:("msg_" ^ Message.Identifier.ascending ())
                       ~kind:"user"
                       ~payload:
                         (Json.Object
                            ([ ("text", Json.String prepared.Acp.text) ]
                            @
                            match prepared.Acp.files with
                            | [] -> []
                            | files ->
                                [
                                  ( "files",
                                    Json.Array
                                      (List.map
                                         (fun (uri, name) ->
                                           Json.Object
                                             ([ ("uri", Json.String uri) ]
                                             @
                                             match name with
                                             | Some name ->
                                                 [
                                                   ( "name",
                                                     Json.String name );
                                                 ]
                                             | None -> []))
                                         files) );
                                ]))
                       ~delivery:"steer" ~admitted_after:0);
                  true
                end);
          acp_store := Some server.Acp.store;
          acp_server := Some server;
          acp_child_sink :=
            Some
              (fun ~root_session_id child event ->
                Acp.emit_child_live server ~root_session_id child event);
          acp_child_emit_hook :=
            Some
              (fun ~root_session_id child ~cwd ->
                let _, emit_event =
                  make_translator ~cwd
                    ~sink:(fun update ->
                      Acp.emit_child_live server ~root_session_id child
                        (Acp.Child_update update))
                in
                Some emit_event);
          acp_ask_hook := Some acp_ask;
          acp_goal_hook :=
            Some
              (fun ~session_id goal ->
                Acp.emit_session_update server ~session_id
                  (Acp.session_info_update
                     ~meta:
                       (Json.Object
                          [
                            ( "opencode/goal",
                              match goal with
                              | Some state -> Goal.state_to_json state
                              | None -> Json.Null );
                          ])
                     ()));
          acp_wake_emit_hook :=
            Some
              (fun ~session_id ~cwd ->
                let _, emit_event =
                  make_translator ~cwd
                    ~sink:(fun update ->
                      Acp.emit_session_update server ~session_id update)
                in
                Some emit_event);
          acp_elicit_hook :=
            Some
              (fun ~session_id ~title ~metadata ~fields ->
                match
                  Form_elicitation.requested_schema
                    ~form_elicitation:
                      server.Acp.capabilities.Acp.form_elicitation
                    ~metadata:(Some metadata) ~fields
                with
                | None -> None
                | Some requested_schema -> (
                    match
                      let child =
                      match Session_store.get ctx.store session_id with
                      | Some child_session ->
                          Option.map snd (acp_child_of ctx child_session)
                      | None -> None
                    in
                    let tool_call_id =
                      match Json.find "tool" metadata with
                      | Some tool ->
                          Option.map
                            (Acp.child_tool_call_id child)
                            (Option.bind (Json.find "id" tool)
                               Json.as_string)
                      | None -> None
                    in
                    Acp.elicit server
                        (Form_elicitation.create_params ~session_id
                           ?tool_call_id
                           ~message:(Acp.child_prefix_title child title)
                           ~requested_schema ())
                    with
                    | Error _ -> None
                    | Ok response ->
                        Form_elicitation.answer ~fields
                          ~action:
                            (Option.value
                               (Option.bind
                                  (Json.find "action" response)
                                  Json.as_string)
                               ~default:"cancel")
                          ~content:(Json.find "content" response)));
          Acp.serve_stdio server ();
          acp_child_sink := None;
          acp_child_emit_hook := None;
          acp_ask_hook := None;
          acp_goal_hook := None;
          acp_wake_emit_hook := None;
          acp_elicit_hook := None;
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
    (fun (listed : Session.t) ->
      (* listed may be metadata; scan history uncached, one
         session at a time, without pinning it in the store *)
      let session =
        Option.value
          (Session_store.load_uncached store listed.Session.id)
          ~default:listed
      in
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
                    | Message.Text _ | Message.Reasoning _ | Message.Compaction_part _ -> ())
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
          | Some text -> Result.map Option.some (parse_int_flag name text)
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
            | Error message ->
                (* handlers/stats.ts catches its own failure: bare
                   message on stderr, exitCode 1, no failed log. *)
                prerr_endline message;
                1
            | Ok options ->
                require_positionals ~help:stats_help ~max:0 parsed;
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
            (unexpected_positionals parsed.positionals)
        else action ()

let service_error_frames operation =
  match operation with
  | "get" ->
      [ "at w (/$bunfs/root/chunk-f5xmjx72.js:2:3621)";
        "at <anonymous> (/$bunfs/root/chunk-f5xmjx72.js:3:781)";
        "at cli.service-config.get (/$bunfs/root/chunk-sedvnsaa.js:2:904)";
        "at cli.service-config.get (definition) \
         (/$bunfs/root/chunk-f5xmjx72.js:3:618)";
        "at cli.service.get (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
        "at cli.service.get (definition) \
         (/$bunfs/root/chunk-sedvnsaa.js:2:840)" ]
  | "set" ->
      [ "at w (/$bunfs/root/chunk-f5xmjx72.js:2:3621)";
        "at <anonymous> (/$bunfs/root/chunk-f5xmjx72.js:3:1342)";
        "at cli.service-config.set (/$bunfs/root/chunk-et713jd9.js:2:911)";
        "at cli.service-config.set (definition) \
         (/$bunfs/root/chunk-f5xmjx72.js:3:1291)";
        "at cli.service.set (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
        "at cli.service.set (definition) \
         (/$bunfs/root/chunk-et713jd9.js:2:819)" ]
  | _ ->
      [ "at w (/$bunfs/root/chunk-f5xmjx72.js:2:3621)";
        "at <anonymous> (/$bunfs/root/chunk-f5xmjx72.js:3:2693)";
        "at cli.service-config.unset (/$bunfs/root/chunk-8r7yc2z4.js:2:861)";
        "at cli.service-config.unset (definition) \
         (/$bunfs/root/chunk-f5xmjx72.js:3:2642)";
        "at cli.service.unset (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
        "at cli.service.unset (definition) \
         (/$bunfs/root/chunk-8r7yc2z4.js:2:817)" ]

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
        require_positionals ~help:service_get_help ~max:2 parsed;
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
            raise (handler_die message (service_error_frames "get")))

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
        require_positionals ~help:service_set_help ~max:3 parsed;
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
                raise (handler_die message (service_error_frames "set"))))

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
        require_positionals ~help:service_unset_help ~max:2 parsed;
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
                raise
                  (handler_die message (service_error_frames "unset"))))

let service_command args =
  parent_dispatch ~help:service_help ~command:"opencode service"
    ~subs:
      [
        ( "start",
          service_simple_help "Start the background server" "start",
          service_simple_command "start" "Start the background server"
            (fun () ->
              service_result
                (Service.start ~version
                   ~command:(service_command_line ()) ())) );
        ( "restart",
          service_simple_help "Restart the background server" "restart",
          service_simple_command "restart" "Restart the background server"
            (fun () ->
              service_result
                (Service.restart ~version
                   ~command:(service_command_line ()) ())) );
        ( "status",
          service_simple_help "Show background server status" "status",
          service_simple_command "status" "Show background server status"
            (fun () ->
              print_endline (Service.status ());
              0) );
        ( "stop",
          service_simple_help "Stop the background server" "stop",
          service_simple_command "stop" "Stop the background server"
            (fun () ->
              Service.stop ();
              0) );
        ("get", service_get_help, service_get_command);
        ("set", service_set_help, service_set_command);
        ("unset", service_unset_help, service_unset_command);
      ]
    args

(* Serve lifecycle identical to Service.run_serve (registration,
   password, listening line), but the accept loop is
   Server_events.serve_fd so event.subscribe streams stay open and
   observe mutations published by the wrapped handlers. The
   background service reaches this through [serve --service]. *)
(* Config watch (core/config.ts reconcileWatches + reload): poll
   the Config_watch.plan targets, debounce, and on an input change
   reload entries, reapply observers (Config_wire.reload) and
   publish config.updated. Polling stands in for the native
   watcher; plan/inputs semantics are the original's. *)
let config_watch_snapshot sources =
  let is_input = Config_watch.inputs sources [] in
  let files = ref [] in
  let rec walk depth path =
    if depth <= 6 && List.length !files < 4000 then
      match (try Some (Unix.stat path) with _ -> None) with
      | None -> ()
      | Some stat ->
          if stat.Unix.st_kind = Unix.S_DIR then
            if not (List.mem (Filename.basename path)
                      Config_watch.ignored_directories) then begin
              (* directories are snapshot entries too (size -2):
                 the quick poll stats known entries only and a
                 changed directory mtime triggers the full walk,
                 instead of readdir-ing the whole tree twice a
                 second at idle *)
              files := (path, stat.Unix.st_mtime, -2) :: !files;
              (try
                 Array.iter
                   (fun name -> walk (depth + 1) (Filename.concat path name))
                   (Sys.readdir path)
               with _ -> ())
            end
          else if is_input path then
            files := (path, stat.Unix.st_mtime, stat.Unix.st_size) :: !files
  in
  List.iter
    (function
      | Config_watch.Directory { path; _ } -> walk 0 path
      | Config_watch.Entries { path; names } ->
          List.iter
            (fun name ->
              let file = Filename.concat path name in
              if is_input file then
                match (try Some (Unix.stat file) with _ -> None) with
                | Some stat ->
                    files :=
                      (file, stat.Unix.st_mtime, stat.Unix.st_size) :: !files
                | None -> files := (file, -1., -1) :: !files)
            names)
    (Config_watch.plan sources);
  List.sort compare !files

(* Cheap idle poll: stat the known snapshot entries only. Any
   mtime/size drift (or a vanished/appeared entry) falls back to
   the full discover+walk. *)
let config_watch_unchanged snapshot =
  List.for_all
    (fun (path, mtime, size) ->
      match (try Some (Unix.stat path) with _ -> None) with
      | None -> mtime = -1.
      | Some stat ->
          stat.Unix.st_mtime = mtime
          && (size = -2 || stat.Unix.st_size = size))
    snapshot

let reload_config_now ctx ~paths ~directory =
  try
    let next_sources = discover_sources paths directory in
                let loaded =
                  Config_load.load
                    ?content:(Sys.getenv_opt "OPENCODE_CONFIG_CONTENT")
                    ~paths ~sources:next_sources ~start:directory ()
                in
                (* domain reload: rebuild config/catalog/agents
                   over the reloaded entries (config.ts reload
                   replays the domain services; plugin transforms
                   are not re-run) *)
                ctx.config <- loaded.Config_load.config;
                ctx.config_entries <-
                  insert_remote_entries loaded.Config_load.entries;
                let base =
                  Models_catalog.prepare (load_catalog paths)
                in
                let overlaid, _ =
                  Models_catalog.apply_config base ctx.config
                in
                let catalog =
                  List.fold_left
                    (fun catalog
                         (rule : Provider_plugins.Attribution.rule) ->
                      let configured =
                        if rule.configured_only then
                          Some ctx.connected_ids
                        else None
                      in
                      let providers =
                        Provider_plugins.Attribution.apply ?configured
                          rule
                          (List.map
                             (fun (snap : Models_catalog.snapshot) ->
                               snap.provider)
                             catalog)
                      in
                      List.map2
                        (fun (snap : Models_catalog.snapshot) provider ->
                          { snap with provider })
                        catalog providers)
                    overlaid Provider_plugins.Attribution.rules
                in
                ctx.catalog <-
                  Free_models.prepare ~getenv:Sys.getenv_opt
                    ~connected:ctx.connected catalog;
                ctx.agents <-
                  Agent.apply_documents ~home:paths.home
                    (Agent.registry_of
                       (Agent.builtins ~home:paths.home
                          ~full_codemode:(flag_of ctx "full_codemode")
                          ()))
                    (agent_documents ctx.config_entries);
                Config_wire.reload ctx.config_wire ctx.config_entries;
                List.iter
                  (fun (cached, directory, service) ->
                    if cached == ctx then
                      register_reference_config ~directory ctx service)
                  !reference_services;
                (match !goal_event_producer with
                 | Some producer ->
                     Server_events.publish producer
                       ~type_:"config.updated" ~data:(Json.Object [])
                 | None -> ());
    Ok ()
  with e -> Error (Printexc.to_string e)

let start_config_watcher ctx ~paths ~directory =
  if not (filewatcher_enabled ()) then ()
  else
  ignore
    (Thread.create
       (fun () ->
         let sources = ref (discover_sources paths directory) in
         let snapshot = ref (config_watch_snapshot !sources) in
         while true do
           Unix.sleepf 1.0;
           (try
              if config_watch_unchanged !snapshot then ()
              else
              let next_sources = discover_sources paths directory in
              let next = config_watch_snapshot next_sources in
              if next <> !snapshot then begin
                (* debounce 100ms like the original reload stream *)
                Unix.sleepf 0.1;
                sources := next_sources;
                snapshot := config_watch_snapshot next_sources;
                ignore (reload_config_now ctx ~paths ~directory)
              end
            with _ -> ())
         done)
       ())

let () =
  config_watcher_hook := Some start_config_watcher;
  config_reload_hook := Some reload_config_now

(* Set when serve stops via SIGINT/SIGTERM: the original turns
   signals into interruption, cleans up (registration file,
   connections) and exits 130/143. *)
let serve_signal_exit_code = ref 0

let serve_with_events paths (options : Service.serve_options) server_ctx =
  (* app-assets.ts load(): OPENCODE_WEB_DIR disk bundle registers
     for serveUI and wins over the embedded web bundle
     (lib/web_bundle.ml); without it the embedded UI serves. *)
  Http_server.load_web_bundle_from_env ();
  Http_server.set_cors_origins options.Service.cors;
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
          let fd =
            (* server-process.ts: a managed service whose port is
               taken polls for an incumbent and retries the bind
               for up to 15s (the old service may be exiting),
               then reports the managed-service message. *)
            let deadline =
              Unix.gettimeofday ()
              +. (match
                    Sys.getenv_opt "OPENCODE_SERVICE_BIND_TIMEOUT_MS"
                  with
                 | Some value -> (
                     match float_of_string_opt value with
                     | Some ms when ms > 0. -> ms /. 1000.
                     | _ -> 15.)
                 | None -> 15.)
            in
            let rec attempt () =
              try Service.listen_serve resolved
              with Unix.Unix_error (Unix.EADDRINUSE, _, _) as error ->
                if
                  resolved.Service.mode <> Service.Service_mode
                  || Unix.gettimeofday () >= deadline
                then raise error
                else begin
                  Unix.sleepf 0.1;
                  match resolved.port with
                  | Some port
                    when Service.incumbent ~file
                           ~url:
                             (Service.service_url resolved.hostname port)
                           ()
                         <> None ->
                      raise error
                  | _ -> attempt ()
                end
            in
            attempt ()
          in
          let bound_port = Http_server.port_of_socket fd in
          Http_server.set_server_port bound_port;
          Server_gap.configure ~password:resolved.password ();
          let url = Service.service_url resolved.hostname bound_port in
          (* server.info: bound url + machine hostname
             (handlers/server.ts ServerInfo). *)
          server_ctx.Server_handlers.urls <-
            (let host = resolved.hostname in
             if host = "0.0.0.0" || host = "::" || host = "[::]" then
               (* server-info.ts connectionURLs: wildcard binds
                  report loopback plus non-internal interfaces,
                  never the wildcard itself (pair links are
                  built from these). *)
               let loopback =
                 if host = "0.0.0.0" then "127.0.0.1" else "::1"
               in
               let interfaces =
                 try
                   let entry = Unix.gethostbyname (Unix.gethostname ()) in
                   Array.to_list entry.Unix.h_addr_list
                   |> List.map Unix.string_of_inet_addr
                   |> List.filter (fun addr ->
                          (not
                             (String.length addr >= 4
                              && String.sub addr 0 4 = "127."))
                          && addr <> "::1"
                          && (host = "0.0.0.0"
                              = (not (String.contains addr ':'))))
                 with _ -> []
               in
               List.sort_uniq String.compare (loopback :: interfaces)
               |> List.map (fun addr ->
                      Service.service_url addr bound_port)
               |> fun urls ->
               (* loopback first, as the original *)
               let loop_url = Service.service_url loopback bound_port in
               loop_url :: List.filter (fun u -> u <> loop_url) urls
             else [ url ]);
          server_ctx.Server_handlers.hostname <-
            (try Some (Unix.gethostname ()) with _ -> None);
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
          goal_event_producer := Some producer;
          serve_event_producer := Some producer;
          reference_publish_hook :=
            Some
              (fun () ->
                Server_events.publish producer
                  ~type_:Reference.updated_event ~data:(Json.Object []));
          let last_check = ref (Unix.gettimeofday ()) in
          let replaced = ref false in
          (* server-process.ts waitForStdinClose: --stdio serves
             until stdin ends/closes, then shuts down. *)
          let stdin_closed = ref false in
          let signal_stop = ref false in
          let on_signal code _ =
            serve_signal_exit_code := code;
            signal_stop := true
          in
          Sys.set_signal Sys.sigint
            (Sys.Signal_handle (on_signal 130));
          Sys.set_signal Sys.sigterm
            (Sys.Signal_handle (on_signal 143));
          if resolved.mode = Service.Stdio_mode then
            ignore
              (Thread.create
                 (fun () ->
                   (try
                      let buffer = Bytes.create 4096 in
                      while Unix.read Unix.stdin buffer 0 4096 > 0 do
                        ()
                      done
                    with _ -> ());
                   stdin_closed := true)
                 ());
          let should_stop () =
            if !stdin_closed || !signal_stop then true
            else
              begin
                if resolved.mode = Service.Service_mode && not !replaced
                then begin
                  let now = Unix.gettimeofday () in
                  if now -. !last_check >= 5.0 then begin
                    last_check := now;
                    match Service.read_info file with
                    | Some registered when Service.owns_info registered info ->
                        ()
                    | _ -> replaced := true
                  end
                end;
                !replaced
              end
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
        with
        | Unix.Unix_error (Unix.EADDRINUSE, _, _) -> (
            match resolved.port with
            | Some port
              when resolved.Service.mode = Service.Service_mode ->
                Error
                  (Printf.sprintf
                     "Managed service port %d on %s is already in use \
                      by another process. Configure another port with \
                      `opencode service set port <port>` and start the \
                      service again."
                     port resolved.hostname)
            | Some port ->
                Error
                  (Printf.sprintf
                     "Failed to start server. Is port %d in use?" port)
            | None -> Error "Address already in use")
        | Unix.Unix_error (error, _, _) ->
            Error (Unix.error_message error))

(* Generate / voice real ops (core/generate.ts + voice.ts): the
   runner serves text (fresh session id for gateway attribution, no
   Session stored), catalog + credentials resolve media and voice
   models, Realtime.connect negotiates over the same transport. *)
let configure_generate_ops ctx =
  let text_generate ~prompt ~model =
    let model_ref =
      match model with
      | Some (ref : Server_media.model_ref) ->
          Some
            {
              Message.id = ref.id;
              providerID = ref.provider;
              variant = ref.variant;
            }
      | None -> default_model_ref ctx
    in
    match model_ref with
    | None ->
        Error
          (Server_media.Unavailable
             {
               message =
                 "No model specified and no supported model is available";
               service = None;
             })
    | Some model_ref ->
        let text = Buffer.create 256 in
        let request : Session_runner.request =
          {
            session_id = Message.create_session_id ();
            agent = agent_info ctx (default_agent_id ctx);
            model = model_ref;
            step = 1;
            attempt = 1;
            last_step = false;
            system = [];
            history = [ Message.user prompt ];
          }
        in
        (match
           (* model-retry.ts retryOneShot: text generation retries
              only not-run failures, at most three times. Partial
              text from a failed attempt is discarded. *)
           Session_runner.retry_one_shot (fun () ->
               Buffer.clear text;
               Runner_routing.stream
                 ~on_event:(function
                   | Turn.Text_delta { text = delta; _ } ->
                       Buffer.add_string text delta
                   | _ -> ())
                 (runner_config ~tools:[] ~kind:"generate" ctx) request)
         with
         | Ok _ -> Ok (Buffer.contents text)
         | Error error ->
             (* generate.ts providerError + credentials(): a
                missing credential (no http status) is
                Unavailable; a provider refusal keeps its reason,
                status and retryAfterMs. *)
             let session_error = error.Session_runner.error in
             let message = session_error.message in
             let status = session_error.status in
             let retry_after_ms = session_error.retryAfterMs in
             let provider_request reason =
               Error
                 (Server_media.Provider_request
                    {
                      provider = model_ref.providerID;
                      reason;
                      message;
                      status;
                      retry_after_ms;
                    })
             in
             (match session_error.type_ with
              | "provider.auth" | "auth" when status = None ->
                  Error
                    (Server_media.Unavailable
                       {
                         message =
                           "Generation credentials are unavailable";
                         service = None;
                       })
              | "provider.auth" | "auth" ->
                  provider_request "authentication"
              | "rate-limit" | "provider.rate-limit" | "quota"
              | "provider.quota" | "provider.free-limit"
              | "provider.go-limit" | "provider.budget-limit"
              | "provider.model-budget-limit" ->
                  provider_request "rate_limit"
              | "content-policy" | "content-filter"
              | "provider.content-filter" ->
                  provider_request "content_filter"
              | "invalid-request" | "context-overflow"
              | "payload-too-large" | "media-limit"
              | "invalid-reasoning" | "provider.invalid-request" ->
                  if status = None then
                    Error
                      (Server_media.Invalid_request
                         { message; field = None })
                  else provider_request "invalid_request"
              | "unsupported" | "provider.unsupported-operation"
              | "provider.no-route" | "configuration" ->
                  Error
                    (Server_media.Invalid_request { message; field = None })
              | "internal" | "provider.internal" | "unknown"
              | "provider.unknown" ->
                  provider_request
                    (match status with
                     | Some (503 | 529) -> "overloaded"
                     | _ -> "provider")
              | _ -> provider_request "provider"))
  in
  Generate_ops.configure
    (Generate_ops.make_env ~catalog:ctx.catalog
       ~credentials:ctx.credentials ~connected_ids:ctx.connected_ids
       ?db:(Option.map Store_wiring.db ctx.wired)
       ~directory:(Sys.getcwd ())
       ~text_generate ~user_agent:(user_agent ()) ())

(* Seed the location list endpoints with real data (command /
   reference / skill / form / mcp / plugin / shell / pty /
   worktree / permission / integration, config policies and
   experimental flags) as the core services would hold them. *)
(* Server model/provider/agent lists (handlers/model.ts,
   provider.ts, agent.ts): models and available providers come
   from the available catalog; provider.get searches the full
   catalog. *)
let server_catalog_lists ctx =
  let available =
    Models_catalog.available_catalog ~getenv:Sys.getenv_opt
      ~connected_ids:ctx.connected_ids ctx.catalog
  in
  let paired =
    List.concat_map
      (fun (snapshot : Models_catalog.snapshot) ->
        List.map (fun model -> (snapshot.provider, model)) snapshot.models)
      available
    |> List.filter (fun (_, (model : Models_catalog.model_info)) ->
           model.enabled
           && Models_catalog.speed_offered available model)
    |> List.sort (fun (_, (a : Models_catalog.model_info)) (_, b) ->
           compare b.released a.released)
  in
  let models =
    (* Model.available: preferFree judged on chat models only. *)
    let chat =
      List.filter_map
        (fun (_, (model : Models_catalog.model_info)) ->
          if model.type_ = "chat" then Some model else None)
        paired
    in
    let preferred = Models_catalog.prefer_free chat in
    let reordered =
      if preferred = chat then paired
      else
        let pick_ids = List.map (fun (m : Models_catalog.model_info) -> (m.provider_id, m.id)) preferred in
        let picked =
          List.filter_map
            (fun key ->
              List.find_opt
                (fun (_, (m : Models_catalog.model_info)) ->
                  (m.provider_id, m.id) = key)
                paired)
            pick_ids
        in
        picked
        @ List.filter
            (fun (_, (m : Models_catalog.model_info)) ->
              not (List.mem (m.provider_id, m.id) pick_ids))
            paired
    in
    List.map
      (fun (provider, model) ->
        Models_catalog.snapshot_model_json provider model)
      reordered
  in
  let providers =
    List.map
      (fun (snapshot : Models_catalog.snapshot) ->
        Models_catalog.provider_to_json snapshot.provider)
      available
  in
  let all_providers =
    List.map
      (fun (snapshot : Models_catalog.snapshot) ->
        Models_catalog.provider_to_json snapshot.provider)
      ctx.catalog
  in
  let default_model =
    Option.bind (default_model_ref ctx) (fun (ref : Message.model_ref) ->
        List.find_map
          (fun (snapshot : Models_catalog.snapshot) ->
            if snapshot.provider.id <> ref.providerID then None
            else
              List.find_opt
                (fun (m : Models_catalog.model_info) ->
                  m.id = ref.id || m.model_id = ref.id)
                snapshot.models
              |> Option.map (Models_catalog.snapshot_model_json snapshot.provider))
          available)
  in
  (models, providers, all_providers, default_model)

let server_agent_json (agent : Agent.info) =
  let opt name value fields =
    match value with
    | Some value -> (name, value) :: fields
    | None -> fields
  in
  Json.Object
    ([
       ("id", Json.String agent.id);
       ("name", Json.String agent.name);
     ]
    @ opt "model"
        (Option.map
           (fun (ref : Model_ref.t) ->
             Json.Object
               ([
                  ("id", Json.String ref.model_id);
                  ("providerID", Json.String ref.provider_id);
                ]
               @
               match ref.variant with
               | Some variant -> [ ("variant", Json.String variant) ]
               | None -> []))
           agent.model)
        []
    @ [
       ( "request",
         Json.Object
           [
             ("settings", agent.request.settings);
             ( "headers",
               Json.Object
                 (List.map
                    (fun (key, value) -> (key, Json.String value))
                    agent.request.headers) );
             ("body", agent.request.body);
           ] );
     ]
    @ opt "system"
        (Option.map (fun value -> Json.String value) agent.system)
        []
    @ opt "instructions"
        (Option.map
           (function
             | Agent.Text text -> Json.String text
             | Agent.Selected_unselected { selected; unselected } ->
                 Json.Object
                   [
                     ("selected", Json.String selected);
                     ("unselected", Json.String unselected);
                   ])
           agent.instructions)
        []
    @ opt "description"
        (Option.map (fun value -> Json.String value) agent.description)
        []
    @ [
        ("mode", Json.String (Agent.mode_to_string agent.mode));
        ("hidden", Json.Bool agent.hidden);
      ]
    @ opt "color"
        (Option.map (fun value -> Json.String value) agent.color)
        []
    @ opt "steps"
        (Option.map
           (fun value -> Json.Number (string_of_int value))
           agent.steps)
        []
    @ [
        ( "permissions",
          Json.Array
            (List.map
               (fun (rule : Permission.rule) ->
                 Json.Object
                   [
                     ("action", Json.String rule.action);
                     ("resource", Json.String rule.resource);
                     ( "effect",
                       Json.String (Permission.effect_to_string rule.effect)
                     );
                   ])
               agent.permissions) );
      ])

let seed_server_lists ctx (paths : Global_paths.t) directory =
  let mcp_registry =
    Mcp_wiring.of_config ~directory ~version
      ~managed:(Managed_policy.statements_of_entries ctx.config_entries)
      ~apps:(flag_enabled ctx "mcp_apps") ~form_state:ctx.deep
      ?kv_db:(Option.map Store_wiring.db ctx.wired)
      ?workspace_id:None (* local location: workspaceID undefined *)
      ~credentials:ctx.credentials
      ?identity_service:(identity_service_of ctx)
      ~identities:
        (Identity_wire.configured
           (Cli_wire.entries_configs ctx.config_entries))
      ctx.config
  in
  (* Location load connects MCP servers; failures are statuses,
     prompts then feed command.list. *)
  ignore (Mcp_wiring.connect_all mcp_registry);
  namespace_mcp_registry := Some mcp_registry;
  let skills = skills_of ~directory ctx in
  let mcp_statuses =
    List.map
      (fun (server : Mcp_wiring.server_state) ->
        ( {
            Mcp.name = server.name;
            status = server.status;
            title = server.title;
          },
          server.integration_id ))
      mcp_registry.servers
  in
  let plugin_infos =
    let entries, _diagnostics = Plugin.entries_of_config ctx.config in
    let operations =
      entries
      |> List.filter_map (fun entry ->
             match Plugin.operation_of_entry entry with
             | Ok operation -> Some operation
             | Error _ -> None)
    in
    let removes =
      List.filter_map
        (function Plugin.Remove target -> Some target | Plugin.Add _ -> None)
        operations
    in
    let targets =
      operations
      |> Plugin.apply_operations
      |> List.filter_map (function
           | Plugin.Add { target; _ }
             when not (Plugin.is_skipped_target target) ->
               Some target
           | _ -> None)
      |> dedup_targets
    in
    let info_of_local path =
      if is_directory path then
        {
          Plugin.id = Some (Plugin.package_id path);
          source = Plugin.Local path;
          features =
            Plugin.features_of_entrypoints
              (Plugin.resolve_entrypoints path);
          state = Plugin.Active;
        }
      else
        {
          Plugin.id = None;
          source = Plugin.Local path;
          features = { Plugin.no_features with server = true };
          state = Plugin.Active;
        }
    in
    let info_of_target target =
      let resolved =
        Plugin.resolve_target ~config_directory:paths.config target
      in
      if is_directory resolved || Sys.file_exists resolved then
        info_of_local resolved
      else
        {
          Plugin.id = Some target;
          source =
            Plugin.Package
              { target; version = None; outdated = false; updating = false };
          features = { Plugin.no_features with server = true };
          state = Plugin.Active;
        }
    in
    let external_rows =
      List.map info_of_target targets
      @ List.map info_of_local
          (Plugin.discover_in paths.config
          @ Plugin.discover_in (Filename.concat directory ".opencode"))
    in
    (* supervisor.ts: pre builtins, package plugins, post builtins;
       a duplicate id becomes a failed row after the active rows *)
    let pre, post = Plugin.builtin_infos ~removes in
    let rows = pre @ external_rows @ post in
    let seen = Hashtbl.create 128 in
    let active, failed =
      List.partition
        (fun (info : Plugin.info) ->
          match info.id with
          | None -> true
          | Some id ->
              if Hashtbl.mem seen id then false
              else begin
                Hashtbl.add seen id ();
                true
              end)
        rows
    in
    active
    @ List.map
        (fun (info : Plugin.info) ->
          {
            info with
            Plugin.state =
              Plugin.Failed
                {
                  error =
                    "Duplicate plugin ID: "
                    ^ Option.value info.id ~default:"";
                  ref_ = None;
                };
          })
        failed
  in
  Server_seed.seed_with_mcp_prompts
    ~plugin_commands:ctx.plugin_commands Server_gap.default_state
    {
      Server_seed.config = ctx.config;
      entries = ctx.config_entries;
      directory;
      home = paths.home;
      repos = paths.repos;
      project_id = project_id_of directory;
      channel = app_channel;
      skills;
      mcp_statuses;
      plugin_infos;
      integrations =
        (* MCP remote servers register OAuth integrations with
           metadata.source=mcp (core mcp/index.ts register) *)
        (let mcp_rows =
          List.filter_map
            (fun ((server : Mcp.server_status), integration_id) ->
              Option.map
                (fun id ->
                  {
                    Auth_login.id;
                    name = server.name;
                    metadata_source = Some "mcp";
                    experimental_status = None;
                    methods =
                      [
                        Auth_login.OAuth_method
                          { id; label = server.name; form = None };
                      ];
                    connections =
                      Auth_models.connections ~store:ctx.credentials
                        ~integration_id:id ~env_names:[]
                        ~getenv:Sys.getenv_opt ();
                  })
                integration_id)
            mcp_statuses
        in
        List.stable_sort
          (fun (a : Auth_login.integration)
               (b : Auth_login.integration) ->
            locale_compare_name a.name b.name)
          (auth_integrations ctx @ mcp_rows));
      permission_saved = [];
      permission_requests = [];
      forms = [];
      shells = [];
      ptys = [];
    }
    (Mcp_wiring.prompts mcp_registry);
  Server_gap.set_migration_status Server_gap.default_state (fun () ->
      Cli_wire.v1_status_json ~db_path:paths.db);
  mcp_registry


(* --- server hook wiring (session.command / session.generate /
   websearch.query / rpc.call registries) --- *)

(* plugin/command.ts builtin templates (initialize.txt/review.txt). *)
let command_initialize_template = "Create or update `AGENTS.md` for this repository.\n\nThe goal is a compact instruction file that helps future OpenCode sessions avoid mistakes and ramp up quickly. Every line should answer: \"Would an agent likely miss this without help?\" If not, leave it out.\n\nUser-provided focus or constraints (honor these):\n$ARGUMENTS\n\n## How to investigate\n\nRead the highest-value sources first:\n- `README*`, root manifests, workspace config, lockfiles\n- build, test, lint, formatter, typecheck, and codegen config\n- CI workflows and pre-commit / task runner config\n- existing instruction files (`AGENTS.md`, `CLAUDE.md`, `.cursor/rules/`, `.cursorrules`, `.github/copilot-instructions.md`)\n- repo-local OpenCode config such as `opencode.json`\n\nIf architecture is still unclear after reading config and docs, inspect a small number of representative code files to find the real entrypoints, package boundaries, and execution flow. Prefer reading the files that explain how the system is wired together over random leaf files.\n\nPrefer executable sources of truth over prose. If docs conflict with config or scripts, trust the executable source and only keep what you can verify.\n\n## What to extract\n\nLook for the highest-signal facts for an agent working in this repo:\n- exact developer commands, especially non-obvious ones\n- how to run a single test, a single package, or a focused verification step\n- required command order when it matters, such as `lint -> typecheck -> test`\n- monorepo or multi-package boundaries, ownership of major directories, and the real app/library entrypoints\n- framework or toolchain quirks: generated code, migrations, codegen, build artifacts, special env loading, dev servers, infra deploy flow\n- testing quirks: fixtures, integration test prerequisites, snapshot workflows, required services, flaky or expensive suites\n- important constraints from existing instruction files worth preserving\n\nGood `AGENTS.md` content is usually hard-earned context that took reading multiple files to infer.\n\n## Questions\n\nOnly ask the user questions if the repo cannot answer something important. Use the `question` tool for one short batch at most.\n\nGood questions:\n- undocumented team conventions\n- branch / PR / release expectations\n- missing setup or test prerequisites that are known but not written down\n\nDo not ask about anything the repo already makes clear.\n\n## Writing rules\n\nInclude only high-signal, repo-specific guidance such as:\n- exact commands and shortcuts the agent would otherwise guess wrong\n- architecture notes that are not obvious from filenames\n- conventions that differ from language or framework defaults\n- setup requirements, environment quirks, and operational gotchas\n- references to existing instruction sources that matter\n\nExclude:\n- generic software advice\n- long tutorials or exhaustive file trees\n- obvious language conventions\n- speculative claims or anything you could not verify\n- content better stored in another file referenced via `opencode.json` `instructions`\n\nWhen in doubt, omit.\n\nPrefer short sections and bullets. If the repo is simple, keep the file simple. If the repo is large, summarize the few structural facts that actually change how an agent should work.\n\nIf `AGENTS.md` already exists at `${path}`, improve it in place rather than rewriting blindly. Preserve verified useful guidance, delete fluff or stale claims, and reconcile it with the current codebase.\n"

let command_review_template = "You are a code reviewer. Your job is to review code changes and provide actionable feedback.\n\n---\n\nInput: $ARGUMENTS\n\n---\n\n## Determining What to Review\n\nBased on the input provided, determine which type of review to perform:\n\n1. **No arguments (default)**: Review all uncommitted changes\n   - Run: `git diff` for unstaged changes\n   - Run: `git diff --cached` for staged changes\n   - Run: `git status --short` to identify untracked (net new) files\n\n2. **Commit hash** (40-char SHA or short hash): Review that specific commit\n   - Run: `git show $ARGUMENTS`\n\n3. **Branch name**: Compare current branch to the specified branch\n   - Run: `git diff $ARGUMENTS...HEAD`\n\n4. **PR URL or number** (contains \"github.com\" or \"pull\" or looks like a PR number): Review the pull request\n   - Run: `gh pr view $ARGUMENTS` to get PR context\n   - Run: `gh pr diff $ARGUMENTS` to get the diff\n\nUse best judgement when processing input.\n\n---\n\n## Gathering Context\n\n**Diffs alone are not enough.** After getting the diff, read the entire file(s) being modified to understand the full context. Code that looks wrong in isolation may be correct given surrounding logic—and vice versa.\n\n- Use the diff to identify which files changed\n- Use `git status --short` to identify untracked files, then read their full contents\n- Read the full file to understand existing patterns, control flow, and error handling\n- Check for existing style guide or conventions files (CONVENTIONS.md, AGENTS.md, .editorconfig, etc.)\n\n---\n\n## What to Look For\n\n**Bugs** - Your primary focus.\n- Logic errors, off-by-one mistakes, incorrect conditionals\n- If-else guards: missing guards, incorrect branching, unreachable code paths\n- Edge cases: null/empty/undefined inputs, error conditions, race conditions\n- Security issues: injection, auth bypass, data exposure\n- Broken error handling that swallows failures, throws unexpectedly or returns error types that are not caught.\n\n**Structure** - Does the code fit the codebase?\n- Does it follow existing patterns and conventions?\n- Are there established abstractions it should use but doesn't?\n- Excessive nesting that could be flattened with early returns or extraction\n\n**Performance** - Only flag if obviously problematic.\n- O(n²) on unbounded data, N+1 queries, blocking I/O on hot paths\n\n**Behavior Changes** - If a behavioral change is introduced, raise it (especially if it's possibly unintentional).\n\n---\n\n## Before You Flag Something\n\n**Be certain.** If you're going to call something a bug, you need to be confident it actually is one.\n\n- Only review the changes - do not review pre-existing code that wasn't modified\n- Don't flag something as a bug if you're unsure - investigate first\n- Don't invent hypothetical problems - if an edge case matters, explain the realistic scenario where it breaks\n- If you need more context to be sure, use the tools below to get it\n\n**Don't be a zealot about style.** When checking code against conventions:\n\n- Verify the code is *actually* in violation. Don't complain about else statements if early returns are already being used correctly.\n- Some \"violations\" are acceptable when they're the simplest option. A `let` statement is fine if the alternative is convoluted.\n- Excessive nesting is a legitimate concern regardless of other style choices.\n\n---\n\n## Tools\n\nUse these to inform your review:\n\n- **Explore agent** - Find how existing code handles similar problems. Check patterns, conventions, and prior art before claiming something doesn't fit.\n- **Available documentation and code-search tools** - Verify correct usage of libraries/APIs before flagging something as wrong.\n- **Web Search** - Research best practices if you're unsure about a pattern.\n\nIf you're uncertain about something and can't verify it with these tools, say \"I'm not sure about X\" rather than flagging it as a definite issue.\n\n---\n\n## Output\n\n1. If there is a bug, be direct and clear about why it is a bug.\n2. Clearly communicate severity of issues. Do not overstate severity.\n3. Critiques should clearly and explicitly communicate the scenarios, environments, or inputs that are necessary for the bug to arise. The comment should immediately indicate that the issue's severity depends on these factors.\n4. Your tone should be matter-of-fact and not accusatory or overly positive. It should read as a helpful AI assistant suggestion without sounding too much like a human reviewer.\n5. Write so the reader can quickly understand the issue without reading too closely.\n6. AVOID flattery, do not give any comments that are not helpful to the reader.\n"

let json_string_field json key =
  match Json.find key json with
  | Some (Json.String value) -> Some value
  | _ -> None

let replace_all_text text needle replacement =
  let length = String.length text and needle_length = String.length needle in
  if needle_length = 0 then text
  else
    let buffer = Buffer.create length in
    let rec go index =
      if index >= length then ()
      else if
        index + needle_length <= length
        && String.sub text index needle_length = needle
      then begin
        Buffer.add_string buffer replacement;
        go (index + needle_length)
      end
      else begin
        Buffer.add_char buffer text.[index];
        go (index + 1)
      end
    in
    go 0;
    Buffer.contents buffer

type server_command =
  | Command_template of {
      template : string;
      agent : string option;
      model : Message.model_ref option;
      subagent : bool option;
      description : string option;
    }
  | Command_mcp_prompt of Mcp.prompt
  | Command_plugin

let command_model_of_json value =
  match value with
  | Some (Json.String text) -> (
      match Model_ref.parse text with
      | Ok ref ->
          Some
            {
              Message.providerID = ref.provider_id;
              id = ref.model_id;
              variant = ref.variant;
            }
      | Error _ -> None)
  | Some (Json.Object _ as object_) -> (
      match (json_string_field object_ "providerID", json_string_field object_ "model") with
      | Some provider_id, Some model_id ->
          Some
            {
              Message.providerID = provider_id;
              id = model_id;
              variant = json_string_field object_ "variant";
            }
      | _ -> None)
  | _ -> None

let command_model_of_string text =
  Option.bind text (fun text -> command_model_of_json (Some (Json.String text)))

(* Command registry in registration order: config documents and
   markdown directories in entry order, then builtins init/review,
   MCP prompts, and plugin transform commands. Later registrations
   replace earlier ones (State editor map set). *)
(* tool/plugin/automation.ts PROMPT_AUTOMATION
   (plugin/command/automation.txt) *)
let command_automation_template =
  "Manage this project's automations.\n\nRequest: $ARGUMENTS\n\nUse \
   the `automation` tools: `tools.automation.create` to add one, and \
   `list`, `update`, `pause`, `resume` or `delete` to manage them \
   (find ids with `list`). Their descriptions explain triggers and \
   actions. If the request is empty, list the automations with \
   their name, trigger, status and next run.\n\nReply in one line: \
   what changed and when it runs.\n"

let server_command_registry ctx ~directory ~mcp_registry =
  let registry = ref [] in
  let add name command =
    registry :=
      (name, command)
      :: List.remove_assoc name !registry
  in
  add "init"
    (Command_template
       {
         template =
           replace_all_text command_initialize_template "${path}"
             directory;
         agent = None;
         model = None;
         subagent = None;
         description = Some "guided AGENTS.md setup";
       });
  add "review"
    (Command_template
       {
         template = command_review_template;
         agent = None;
         model = None;
         subagent = None;
         description =
           Some "review changes [commit|branch|pr], defaults to uncommitted";
       });
  if ctx.config.Config.automations <> Some false then
    add "automation"
      (Command_template
         {
           template = command_automation_template;
           agent = None;
           model = None;
           subagent = None;
           description =
             Some
               "create an automation, or list, pause, resume \
                and delete this project's automations";
         });
  List.iter
    (fun prompt ->
      add (Mcp_wiring.prompt_command_name prompt) (Command_mcp_prompt prompt))
    (Mcp_wiring.prompts mcp_registry);
  List.iter
    (function
      | Config_load.Document { info; _ } ->
          List.iter
            (fun (name, command) ->
              match json_string_field command "template" with
              | None -> ()
              | Some template ->
                  add name
                    (Command_template
                       {
                         template;
                         agent = json_string_field command "agent";
                         model =
                           command_model_of_json (Json.find "model" command);
                         subagent =
                           (match Json.find "subagent" command with
                           | Some (Json.Bool flag) -> Some flag
                           | _ -> (
                               match Json.find "subtask" command with
                               | Some (Json.Bool flag) -> Some flag
                               | _ -> None));
                         description = json_string_field command "description";
                       }))
            (Option.value info.Config.commands ~default:[])
      | Config_load.Integration { info; _ } ->
          List.iter
            (fun (name, command) ->
              match json_string_field command "template" with
              | None -> ()
              | Some template ->
                  add name
                    (Command_template
                       {
                         template;
                         agent = json_string_field command "agent";
                         model =
                           command_model_of_json (Json.find "model" command);
                         subagent =
                           (match Json.find "subagent" command with
                           | Some (Json.Bool flag) -> Some flag
                           | _ -> (
                               match Json.find "subtask" command with
                               | Some (Json.Bool flag) -> Some flag
                               | _ -> None));
                         description = json_string_field command "description";
                       }))
            (Option.value info.Config.commands ~default:[])
      | Config_load.Wellknown { info; _ } ->
          List.iter
            (fun (name, command) ->
              match json_string_field command "template" with
              | None -> ()
              | Some template ->
                  add name
                    (Command_template
                       {
                         template;
                         agent = json_string_field command "agent";
                         model =
                           command_model_of_json (Json.find "model" command);
                         subagent =
                           (match Json.find "subagent" command with
                           | Some (Json.Bool flag) -> Some flag
                           | _ -> (
                               match Json.find "subtask" command with
                               | Some (Json.Bool flag) -> Some flag
                               | _ -> None));
                         description = json_string_field command "description";
                       }))
            (Option.value info.Config.commands ~default:[])
      | Config_load.Directory path ->
          List.iter
            (fun (command : Server_seed.markdown_command) ->
              add command.name
                (Command_template
                   {
                     template = command.template;
                     agent = command.agent;
                     model = command_model_of_string command.model;
                     subagent = command.subagent;
                     description = command.description;
                   }))
            (Server_seed.scan_markdown_commands path))
    ctx.config_entries;
  List.iter
    (fun (name, _description) -> add name Command_plugin)
    ctx.plugin_commands;
  !registry

let admit_command_prompt ctx ~session_id ~text ~payload =
  match Session_store.get ctx.store session_id with
  | None -> Error ("execution", "Session not found: " ^ session_id)
  | Some session ->
      let delivery =
        Option.value (json_string_field payload "delivery") ~default:"steer"
      in
      let message =
        Message.User
          {
            base =
              {
                Message.id =
                  Option.value (json_string_field payload "id")
                    ~default:(Message.create_id ());
                metadata = None;
                time_created = Message.now_ms ();
              };
            text;
            files = None;
            agents = None;
            skills = None;
          }
      in
      ignore
        (Session_deep.commit_revert ctx.deep ctx.store ~session_id);
      (* TUI expand mode: the composer admits the returned text
         itself (idle turn / steer row / queued dock), so
         execution must not admit a second copy. *)
      if Json.find "tui_expand" payload = Some (Json.Bool true) then
        Ok (Some text)
      else begin
        if Json.find "resume" payload = Some (Json.Bool false) then
          ignore
            (Session_deep.admit ctx.deep ~session_id
               ~id:(Message.id message) ~kind:"user"
               ~payload:(Json.Object [ ("text", Json.String text) ])
               ~delivery ~admitted_after:(Session.count session))
        else ignore (Session.add_message session message);
        Ok (Some text)
      end

let execute_server_command ctx ~directory ~mcp_registry ~session_id ~name
    ~text ~payload =
  let registry = server_command_registry ctx ~directory ~mcp_registry in
  match List.assoc_opt name registry with
  | None -> Error ("not_found", "Command not found: " ^ name)
  | Some Command_plugin ->
      (* Plugin transform commands carry no execute definition in the
         host registry snapshot; admission is the observable part. *)
      admit_command_prompt ctx ~session_id ~text ~payload
  | Some (Command_mcp_prompt prompt) -> (
      let args = Mcp_wiring.parse_arguments text in
      let missing =
        List.filteri
          (fun index (argument : Mcp.prompt_argument) ->
            argument.required = Some true
            && List.nth_opt args index = None)
          prompt.arguments
      in
      if missing <> [] then
        Error
          ( "execution",
            Printf.sprintf "/%s needs %s. Usage: /%s %s" name
              (String.concat ", "
                 (List.map
                    (fun (argument : Mcp.prompt_argument) -> argument.name)
                    missing))
              name
              (String.concat " "
                 (List.map
                    (fun (argument : Mcp.prompt_argument) ->
                      if argument.required = Some true then
                        "<" ^ argument.name ^ ">"
                      else "[" ^ argument.name ^ "]")
                    prompt.arguments)) )
      else
        let supplied =
          List.filter_map
            (fun (index, (argument : Mcp.prompt_argument)) ->
              Option.map
                (fun value -> (argument.name, value))
                (List.nth_opt args index))
            (List.mapi (fun index argument -> (index, argument))
               prompt.arguments)
        in
        match
          Mcp_wiring.prompt mcp_registry ~server:prompt.server
            ~name:prompt.name ~args:supplied
        with
        | Error error ->
            Error
              ( "execution",
                Printf.sprintf "MCP prompt %s:%s failed: %s" prompt.server
                  prompt.name error )
        | Ok None ->
            Error
              ( "execution",
                Printf.sprintf "MCP prompt not found: %s:%s" prompt.server
                  prompt.name )
        | Ok (Some result) ->
            let text =
              result.messages
              |> List.map (fun (message : Mcp.prompt_message) ->
                     match Json.find "type" message.content with
                     | Some (Json.String "text") ->
                         Option.value
                           (json_string_field message.content "text")
                           ~default:""
                     | Some (Json.String "resource") -> (
                         match Json.find "resource" message.content with
                         | Some resource ->
                             Option.value
                               (json_string_field resource "text")
                               ~default:""
                         | None -> "")
                     | _ -> "")
              |> String.concat "\n" |> String.trim
            in
            admit_command_prompt ctx ~session_id ~text ~payload)
  | Some (Command_template { template; agent; model; subagent; description })
    -> (
      match Session_store.get ctx.store session_id with
      | None -> Error ("execution", "Session not found: " ^ session_id)
      | Some session -> (
          let run_shell command =
            try
              let channel =
                Unix.open_process_in
                  (Printf.sprintf "cd %s && %s 2>/dev/null"
                     (Filename.quote directory) command)
              in
              let buffer = Buffer.create 256 in
              (try
                 while true do
                   Buffer.add_channel buffer channel 4096
                 done
               with End_of_file -> ());
              match Unix.close_process_in channel with
              | Unix.WEXITED 0 -> Ok (String.trim (Buffer.contents buffer))
              | Unix.WEXITED code ->
                  Error (Printf.sprintf "exit code %d" code)
              | _ -> Error "shell terminated abnormally"
            with error -> Error (Printexc.to_string error)
          in
          match
            Server_seed.evaluate_template ~run_shell template text
          with
          | Error message -> Error ("execution", message)
          | Ok evaluated ->
              let agent_mode_subagent =
                match agent with
                | Some agent_id -> (
                    match Agent.resolve ctx.agents (Some agent_id) with
                    | Some info -> info.Agent.mode = Agent.Subagent
                    | None -> false)
                | None -> false
              in
              if Option.value subagent ~default:agent_mode_subagent then begin
                let child_agent =
                  Option.value agent
                    ~default:
                      (Option.value session.agent
                         ~default:(default_agent_id ctx))
                in
                let child =
                  Session_store.create ctx.store ~parentID:session_id
                    ~agent:child_agent
                    ?model:
                      (match model with
                      | Some _ as model -> model
                      | None -> session.model)
                    ?title:description ()
                in
                match child with
                | Error (Session_store.Not_found id) ->
                    Error ("execution", "Session not found: " ^ id)
                | Ok child -> (
                    match
                      admit_command_prompt ctx ~session_id:child.id
                        ~text:
                          ("You are a subagent spawned by another \
                            session.\n"
                          ^ evaluated)
                        ~payload:
                          (Json.Object [ ("resume", Json.Bool false) ])
                    with
                    | Ok _ -> Ok None
                    | Error _ as error -> error)
              end
              else begin
                (match agent with
                | Some agent_id -> session.agent <- Some agent_id
                | None -> ());
                (match model with
                | Some model -> session.model <- Some model
                | None -> ());
                admit_command_prompt ctx ~session_id ~text:evaluated
                  ~payload
              end))

let () =
  acp_command_hook :=
    Some
      (fun ctx ~directory ~session_id ~name ~text ->
        match
          execute_server_command ctx ~directory
            ~mcp_registry:
              (match !namespace_mcp_registry with
               | Some registry -> registry
               | None ->
                   Mcp_wiring.of_config ~directory ~version
                     ~managed:
                       (Managed_policy.statements_of_entries
                          ctx.config_entries)
                     ~credentials:ctx.credentials ctx.config)
            ~session_id ~name ~text
            ~payload:(Json.Object [ ("delivery", Json.String "steer") ])
        with
        | Ok _ -> Ok true
        | Error ("not_found", _) -> (
            (* builtin goal plugin command, as in serve *)
            ignore (goal_of ctx);
            match
              Goal_wire.execute_server_command ~session_id ~name ~text
                ~payload:
                  (Json.Object [ ("delivery", Json.String "steer") ])
            with
            | Some result -> result
            | None -> Error ("Command not found: " ^ name))
        | Error (_, message) -> Error message);
  tui_server_command_hook :=
    Some
      (fun ctx ~directory ~mcp_registry ~session_id ~name ~args ->
        match
          execute_server_command ctx ~directory ~mcp_registry
            ~session_id ~name ~text:args
            ~payload:
              (Json.Object
                 [
                   ("delivery", Json.String "steer");
                   ("tui_expand", Json.Bool true);
                 ])
        with
        | Ok expanded -> Some (Ok expanded)
        | Error ("not_found", _) -> None
        | Error (_, message) -> Some (Error message))

let generate_for_session ctx ~session_id ~prompt ~payload =
  (* handlers/session.ts session.generate: the v2.5.1 payload is
     {prompt} only; excess keys (model/history/system/output/files/
     skills) are stripped by decode, never read here. Errors map to
     ServiceUnavailableError with error.message verbatim, so the
     raw provider message wins over session-error wording. *)
  ignore payload;
  match Session_store.get ctx.store session_id with
  | None -> Error ("Session not found: " ^ session_id)
  | Some session -> (
      let agent_id =
        Option.value session.agent ~default:(default_agent_id ctx)
      in
      match Agent.resolve ctx.agents (Some agent_id) with
      | None -> Error (Printf.sprintf "Agent not found: %S" agent_id)
      | Some agent ->
          let model =
            match session.model with
            | Some model -> model
            | None -> (
                match default_model_ref ctx with
                | Some model -> model
                | None ->
                    { Message.id = ""; providerID = ""; variant = None })
          in
          let request : Session_runner.request =
            {
              session_id;
              agent;
              model;
              step = 1;
              attempt = 1;
              last_step = false;
              system =
                system_parts_for
                  ~directory:(session_directory session) ~session ctx agent;
              history =
                Compaction.window_history (Session.history session)
                @ [ Message.user prompt ];
            }
          in
          let text = Buffer.create 256 in
          let usage = ref None in
          match
            Runner_routing.stream
              ~on_event:(function
                | Turn.Text_delta { text = delta; _ } ->
                    Buffer.add_string text delta
                | Turn.Step_finish { usage = step_usage; _ }
                | Turn.Finish { usage = step_usage; _ } ->
                    if step_usage <> None then usage := step_usage
                | _ -> ())
              (runner_config ~session ~tools:[] ~kind:"generate" ctx) request
          with
          | Error error ->
              Error
                (Option.value error.Session_runner.raw_message
                   ~default:error.Session_runner.error.message)
          | Ok _ ->
              let tokens = Turn.tokens_of_usage !usage in
              let number value = Json.Number (Printf.sprintf "%g" value) in
              Ok
                (Json.Object
                   [
                     ("text", Json.String (Buffer.contents text));
                     ( "tokens",
                       Json.Object
                         [
                           ("input", number tokens.input);
                           ("output", number tokens.output);
                           ("reasoning", number tokens.reasoning);
                           ( "cache",
                             Json.Object
                               [
                                 ("read", number tokens.cache_read);
                                 ("write", number tokens.cache_write);
                               ] );
                         ] );
                     ("cost", Json.Number "0");
                   ]))

(* Automation watch re-authorization + MCP follow source +
   authorizing-agent lookup (automation.ts checkWatch /
   AutomationEvent.follow), fed from this context's store, agent
   registry and MCP registry. *)
let configure_automation_hooks ctx ~mcp_registry =
  (* Per-directory config: automations enablement resolves from
     each automation directory's own config chain (location
     config), cached per directory. *)
  (* Cache keyed by directory with the config files' mtimes:
     a changed/added/removed config file invalidates the entry
     (config/watch), so per-directory enablement tracks edits
     without a restart. *)
  let directory_config_cache = Hashtbl.create 8 in
  let config_mtimes sources =
    let files =
      List.filter_map
        (fun item -> item)
        [
          Option.map fst sources.Config_discovery.system;
          sources.Config_discovery.global;
          sources.Config_discovery.explicit;
        ]
      @ sources.Config_discovery.direct
      @ List.map fst sources.Config_discovery.project
      @ sources.Config_discovery.claude @ sources.Config_discovery.agents
    in
    List.map
      (fun file ->
        ( file,
          try (Unix.stat file).Unix.st_mtime with _ -> -1. ))
      files
  in
  Server_gap.set_automation_directory_config Server_gap.default_state
    (fun directory ->
      if directory = "" then ctx.config.Config.automations
      else
        try
          let paths = Global_paths.current () in
          let sources = discover_sources paths directory in
          let mtimes = config_mtimes sources in
          match Hashtbl.find_opt directory_config_cache directory with
          | Some (value, cached) when cached = mtimes -> value
          | _ ->
              let value =
                try
                  let loaded =
                    Config_load.load
                      ?content:(Sys.getenv_opt "OPENCODE_CONFIG_CONTENT")
                      ~paths ~sources ~start:directory ()
                  in
                  loaded.Config_load.config.Config.automations
                with _ -> None
              in
              Hashtbl.replace directory_config_cache directory
                (value, mtimes);
              value
        with _ -> None);
  Server_gap.set_automation_session_agent Server_gap.default_state
    (fun session_id ->
      match Session_store.get ctx.store session_id with
      | None -> None
      | Some session ->
          Some (Option.value session.Session.agent ~default:"build"));
  Server_gap.set_automation_watch_check Server_gap.default_state
    (fun item server ->
      let owner =
        Option.bind (json_string_field item "sessionID")
          (Session_store.get ctx.store)
      in
      match owner with
      | None ->
          Error "The session that authorized this watch moved or was deleted"
      | Some owner ->
          if
            owner.Session.projectID
            <> Option.value (json_string_field item "projectID") ~default:""
            || owner.Session.location.directory
               <> Option.value (json_string_field item "directory")
                    ~default:""
            || owner.Session.location.workspaceID <> None
          then
            Error
              "The session that authorized this watch moved or was deleted"
          else
            let authorized =
              match Json.find "eventPosition" item with
              | Some position -> json_string_field position "agent"
              | None -> None
            in
            let selection = Agent.select ctx.agents owner.Session.agent in
            if selection.Agent.info = None || Some selection.Agent.id <> authorized
            then
              Error "The session agent that authorized this watch changed"
            else
              let agent = Option.get selection.Agent.info in
              let request : Permission.request =
                {
                  id = "";
                  session_id = owner.Session.id;
                  action = "opencode_watch_mcp_event";
                  resources = [ server ];
                  save = None;
                  source = None;
                  message = None;
                  required = false;
                  metadata = [];
                  metadata_json = None;
                  tool_name = None;
                  tool_input = None;
                  scope = None;
                  files = None;
                }
              in
              (match
                 Permission.decide
                   ~managed:
                     (Managed_policy.statements_of_entries ctx.config_entries)
                   ~policy:(policy_of agent owner)
                   ~saved:[]
                   ~unattended:
                     [
                       {
                         Permission.action = "opencode_watch_mcp_event";
                         resource = server;
                         effect = Permission.Allow;
                       };
                     ]
                   request
               with
               | Permission.Allowed -> Ok ()
               | Permission.Denied blocked ->
                   Error
                     (Option.value blocked.Permission.reason
                        ~default:
                          ("Permission opencode_watch_mcp_event denied for "
                          ^ server))
               | Permission.Asking _ ->
                   Error
                     ("Permission opencode_watch_mcp_event needs approval                        for " ^ server)));
  Server_gap.set_automation_event_source Server_gap.default_state
    (fun server event_name arguments cursor on_update ->
      match Mcp_wiring.events_list mcp_registry ~server with
      | Error _ | Ok [] ->
          Error
            (Printf.sprintf
               "MCP server %s is not connected or offers no events" server)
      | Ok _ -> (
          match
            Mcp_wiring.events_stream mcp_registry ~server ~name:event_name
              ?arguments ~cursor:cursor
              ~on_message:(fun message ->
                ignore
                  (match message with
                | Mcp.Event_active { cursor; truncated } ->
                    ignore truncated;
                    on_update
                      (Server_gap.Watch_position { cursor })
                | Mcp.Event_heartbeat { cursor } ->
                    on_update (Server_gap.Watch_position { cursor })
                | Mcp.Event_event { event_id; timestamp; data; cursor; _ } ->
                    on_update
                      (Server_gap.Watch_event
                         {
                           event =
                             Json.Object
                               [
                                 ("id", Json.String event_id);
                                 ("timestamp", Json.String timestamp);
                                 ("data", data);
                               ];
                           cursor;
                           truncated = false;
                         })
                   | Mcp.Event_error_message _ -> false))
              ()
          with
          | Ok () -> Ok ()
          | Error error ->
              Error (Mcp.event_stream_error_to_string error)))

let configure_server_hooks ctx ~directory ~mcp_registry =
  configure_automation_hooks ctx ~mcp_registry;
  Server_handlers.command_hook :=
    Some
      (fun ~session_id ~name ~text ~payload ->
        match
          execute_server_command ctx ~directory ~mcp_registry
            ~session_id ~name ~text ~payload
        with
        | Ok _ -> Ok ()
        | Error _ as error -> error);
  Server_handlers.generate_hook :=
    Some
      (fun ~session_id ~prompt ~payload ->
        generate_for_session ctx ~session_id ~prompt ~payload);
  Server_gap.websearch_executor_hook :=
    Some
      (fun payload ->
        match json_string_field payload "query" with
        | None -> Error Server_gap.Websearch_provider_required
        | Some query -> (
            let service = websearch_service_of ctx in
            match
              Tool_hooks.Websearch.query service
                ?provider_id:(json_string_field payload "providerID")
                ~query ()
            with
            | Ok response ->
                Ok
                  (Json.Object
                     [
                       ("providerID", Json.String response.provider_id);
                       ( "results",
                         Json.Array
                           (List.map
                              (fun (result : Tool_web.Websearch.search_result) ->
                                Json.Object
                                  ([ ("url", Json.String result.url) ]
                                  @ (match result.title with
                                     | Some title ->
                                         [ ("title", Json.String title) ]
                                     | None -> [])
                                  @ (match result.content with
                                     | Some content ->
                                         [ ("content", Json.String content) ]
                                     | None -> [])
                                  @ [
                                      ( "time",
                                        Json.Object
                                          (match result.published with
                                          | Some published ->
                                              [
                                                ( "published",
                                                  Json.Number
                                                    (Printf.sprintf "%g"
                                                       published) );
                                              ]
                                          | None -> []) );
                                    ]))
                              response.results) );
                     ])
            | Error error ->
                Error
                  (match error with
                   | Tool_web.Websearch.Provider_required ->
                       Server_gap.Websearch_provider_required
                   | Tool_web.Websearch.Provider_not_found id ->
                       Server_gap.Websearch_provider_not_found id
                   | Tool_web.Websearch.Disabled ->
                       Server_gap.Websearch_disabled
                   | Tool_web.Websearch.Request { provider_id; _ } ->
                       Server_gap.Websearch_request_failed provider_id)));
  Server_gap.seed Server_gap.default_state "websearch"
    (List.map
       (fun (provider : Tool_hooks.Websearch.provider) ->
         Json.Object
           [
             ("id", Json.String provider.id);
             ("name", Json.String provider.name);
           ])
       Tool_hooks.Websearch.providers_sorted);
  Server_gap.rpc_handler_hook :=
    Some
      (fun ~rpc_id ~method_ ~input ->
        (* builtin goal plugin RPC (schema/goal.ts Definition):
           get -> State | null *)
        if rpc_id = Goal.plugin_id && method_ = "get" then
          match
            Option.bind input (fun input ->
                Option.bind (Json.find "sessionID" input) Json.as_string)
          with
          | Some session_id -> (
              match goal_of ctx with
              | Some goal ->
                  Ok
                    (Some
                       (match Goal_wire.rpc_get goal session_id with
                        | Some state -> Goal.state_to_json state
                        | None -> Json.Null))
              | None ->
                  Error
                    ( "rpc.unavailable",
                      "RPC is unavailable: " ^ rpc_id,
                      None ))
          | None ->
              Error
                ( "rpc.invalid_input",
                  "Invalid RPC input",
                  None )
        else
        match
          Option.bind ctx.plugin_wiring (fun wiring ->
              Plugin_wiring.host_for_rpc wiring ~rpc_id)
        with
        | Some host -> (
            match
              Plugin_js.rpc_call host ~rpc_id ~method_name:method_
                ~input:(Option.value input ~default:Json.Null)
            with
            | Ok Json.Null -> Ok None
            | Ok output -> Ok (Some output)
            | Error failure ->
                Error (failure.type_, failure.message, failure.data))
        | _ ->
            Error
              ( "rpc.unavailable",
                "RPC is unavailable: " ^ rpc_id,
                None ))


let serve_command args =
  form_client_attached := true;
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
          | Some text ->
              Result.map Option.some (parse_int_flag "--port" text)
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
             | Error message ->
                 raise
                   (handler_fail message
                      [ "at <anonymous> \
                         (/$bunfs/root/chunk-myhqv5h9.js:3:9409)" ])
             | Ok () ->
                 require_positionals ~help:serve_help ~max:0 parsed;
                 flush_deps_gate ();
                 let ctx = load_context ~tolerate_config_defect:true () in
                 let paths = Global_paths.current () in
                 let directory = Sys.getcwd () in
                 (* Database-backed services attach before serving:
                    space rows/epoch, machine registry/invitations
                    and session deep inbox/location/fork/revert. *)
                 Cli_wire.attach_serve_db ~deep:ctx.deep
                   ~db:(Option.map Store_wiring.db ctx.wired)
                   ~directory ~project_id:(project_id_of directory);
                 (* handlers/machine.ts machineRelays +
                    cli/server-process.ts OPENCODE_PTY_HANDOFF: the
                    inherited handoff is consumed once (deleted from
                    the environment tools inherit), an invalid one
                    warns and terminals start fresh. *)
                 let pty_handoff =
                   match Sys.getenv_opt "OPENCODE_PTY_HANDOFF" with
                   | None -> None
                   | Some inherited ->
                       Unix.putenv "OPENCODE_PTY_HANDOFF" "";
                       (match Cli_wire.pty_handoff_of_string inherited with
                        | Some _ as handoff -> handoff
                        | None ->
                            prerr_endline Cli_wire.pty_handoff_warning;
                            None)
                 in
                 Server_gap.configure ~directory
                   ~project_id:(project_id_of directory)
                   ~machine_relays:
                     (Cli_wire.machine_relays_of_entries
                        ctx.config_entries)
                   ~pty_handoff ();
                 (* V1Migration.layer fork + goal plugin load
                    (startup sweep) beside the server. *)
                 Cli_wire.start_v1_migration ~db_path:paths.db
                   ~data_dir:paths.data;
                 ignore (goal_of ctx);
                 configure_generate_ops ctx;
                 let mcp_registry = seed_server_lists ctx paths directory in
                 configure_server_hooks ctx ~directory ~mcp_registry;
                 let worktree, _project =
                   worktree_wiring ctx ~directory
                 in
                 let models, providers, all_providers, default_model =
                   server_catalog_lists ctx
                 in
                 (* session.prompt execution.wake: run the agent
                    turn beside the server; one turn per session at
                    a time, later prompts are picked up from history
                    by the next wake. *)
                 (* Artifact providers for the server routes too:
                    local plus Console while connected, Console
                    default then (artifact.ts registry). *)
                 ignore (refresh_artifact_providers ctx);
                 let prompt_wake = wake_session ctx in
                 compaction_wake_hook :=
                   Some
                     (fun session_id ->
                       Compaction_exec.wake (compaction_executor ctx)
                         ~session_id ());
                 Server_gap.set_automation_wake
                   Server_gap.default_state prompt_wake;
                 let server_ctx =
                   Server_handlers.make_context ~directory
                     ~project_id:(project_id_of directory) ~version
                     ~project_worktree:(project_worktree_of ctx)
                     ~tmp:paths.tmp ~worktree ~deep:ctx.deep ~models
                     ~providers ~all_providers ?default_model
                     ~agents:
                       (List.map server_agent_json (Agent.list ctx.agents))
                     ~compaction_wake:(fun session_id ->
                       Compaction_exec.wake (compaction_executor ctx)
                         ~session_id ())
                     ~prompt_wake
                     ~on_inbox_enqueued:(fun ~session_id ~inbox_id ~item ->
                       Option.iter
                         (fun producer ->
                           Server_events.inbox_enqueued producer
                             ~session_id ~inbox_id ~item)
                         !serve_event_producer)
                     ~prompt_wake_inbox:(fun ~session_id ~inbox_id ->
                       wake_session_ids ctx ~inbox_ids:[ inbox_id ]
                         session_id)
                     ~on_skill_activated:
                       (fun ~session_id ~id ~name ~text ->
                         Option.iter
                           (fun producer ->
                             Server_events.publish producer
                               ~type_:"session.skill.activated"
                               ~data:
                                 (Json.Object
                                    [
                                      ("sessionID", Json.String session_id);
                                      ("id", Json.String id);
                                      ("name", Json.String name);
                                      ("text", Json.String text);
                                    ]))
                           !serve_event_producer)
                     ~skill_registry:(fun ~directory -> skills_of ~directory ctx)
                     ~skill_resolve:(fun ~directory id ->
              match
                List.find_opt
                  (fun (skill : Instructions.skill) -> skill.id = id)
                  (skills_of ~directory ctx)
              with
              | Some _ as found -> Ok found
              | None -> (
                  match mcp_skill_registry () with
                  | None -> Ok None
                  | Some registry -> (
                      match Mcp_skill.resolve registry id with
                      | Error message -> Error message
                      | Ok None -> Ok None
                      | Ok (Some resolved) ->
                          Ok
                            (List.find_opt
                               (fun (skill : Instructions.skill) ->
                                 skill.id = resolved)
                               (Mcp_skill.skills registry)))))
                     ~prompt_hook:(fun ~session_id:_ ~message_id:_ ~event ->
                       match ctx.plugin_wiring with
                       | None -> event
                       | Some wiring -> (
                           match
                             Plugin_wiring.trigger wiring
                               ~domain:"session" ~name:"prompt" event
                           with
                           | Ok edited -> edited
                           | Error _ -> event))
                     ~config_entries:
                       (Server_seed.entries_json ctx.config_entries)
                     ?config_defect:!serve_config_defect
                     ~persist_session:(persist_session ctx)
                     ~remove_session:(fun session_id ->
                       match ctx.wired with
                       | Some wired ->
                           Result.map_error Store_wiring.error_to_string
                             (Store_wiring.remove_session wired session_id)
                       | None -> (
                           match Session_store.remove ctx.store session_id with
                           | Ok () -> Ok ()
                           | Error (Session_store.Not_found id) ->
                               Error ("Session not found: " ^ id)))
                     ctx.store
                 in
                 start_config_watcher ctx ~paths ~directory;
                 (* experimental.config.update reloads synchronously
                    after writing the global document (config.ts
                    update), refreshing what config.get and
                    experimental.flag.get serve. *)
                 Server_gap.set_config_reload Server_gap.default_state
                   (fun () ->
                     ignore (reload_config_now ctx ~paths ~directory);
                     Server_handlers.set_config_entries server_ctx
                       (Server_seed.entries_json ctx.config_entries);
                     Server_gap.set_flags Server_gap.default_state
                       (Json.Object
                          (List.map
                             (fun (key, flag_state) ->
                               ( key,
                                 Json.Bool
                                   flag_state.Server_seed.enabled ))
                             (Server_seed.resolve_flags
                                ~channel:app_channel ctx.config_entries)
                          @ [ ( "automations",
                                Json.Bool
                                  (Option.value
                                     ctx.config.Config.automations
                                     ~default:true) ) ])));
                 let result =
                   serve_with_events paths options server_ctx
                 in
                 close_context ctx;
                 (match result with
                  | Ok () -> !serve_signal_exit_code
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
    | Ok parsed ->
        require_positionals ~help:mcp_list_help ~max:0 parsed;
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
                 let site =
                   if String.length message >= 11 && String.sub message 0 11 = "Invalid URL" then "2:733"
                   else if message = "Provide either --url <url> or a command after --, not both" then "2:542"
                   else if message = "--env is only valid for local MCP servers" then "2:784"
                   else if message = "--header is only valid for remote MCP servers" then "2:859"
                   else "2:636"
                 in
                 raise
                   (handler_fail message
                        [ "at <anonymous> (/$bunfs/root/chunk-8zpbk6kj.js:"
                          ^ site ^ ")";
                          "at cli.mcp.add \
                           (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
                          "at cli.mcp.add (definition) \
                           (/$bunfs/root/chunk-8zpbk6kj.js:2:352)" ])
             | Ok server ->
                 let directory =
                   if input.global then (Global_paths.current ()).config
                   else Sys.getcwd ()
                 in
                 let config_path = Mcp.resolve_config_path directory in
                 let existing =
                   (* add.ts: only ENOENT means start from {}; any
                      other read error propagates instead of
                      truncating the existing config. *)
                   try read_file config_path
                   with Sys_error message ->
                     if Sys.file_exists config_path then
                       raise
                         (handler_fail
                            ("Failed to read config: " ^ message)
                            [ "at cli.mcp.add \
                               (/$bunfs/root/chunk-q3t3fa98.js:7:24446)" ])
                     else "{}"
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

(* --- mcp auth / logout (handlers/mcp/auth.ts, logout.ts) --- *)

let interactive_terminal () = Unix.isatty Unix.stdin && Unix.isatty Unix.stdout

(* clack intro/outro/log rendering as the original prints it. *)
let clack_intro message = Printf.printf "┌  %s\n│\n%!" message
let clack_outro message = Printf.printf "│\n└  %s\n\n%!" message
let clack_log symbol message = Printf.printf "%s  %s\n%!" symbol message

let mcp_registry ctx =
  Mcp_wiring.of_config ~directory:(Sys.getcwd ()) ~version
    ~managed:(Managed_policy.statements_of_entries ctx.config_entries)
    ~apps:(flag_enabled ctx "mcp_apps") ~form_state:ctx.deep
    ?kv_db:(Option.map Store_wiring.db ctx.wired)
    ?workspace_id:None (* local location: workspaceID undefined *)
    ~credentials:ctx.credentials
    ?identity_service:(identity_service_of ctx)
    ~identities:
      (Identity_wire.configured
         (Cli_wire.entries_configs ctx.config_entries))
    ctx.config

(* Mcp_wiring mutates the in-memory credential store; write the
   difference through to sqlite so logout/re-auth persist. Any
   failed write is returned: reporting a saved/removed credential
   the database does not reflect is the failure being fixed. *)
let sync_credentials ctx before =
  match ctx.wired with
  | None -> Ok ()
  | Some wired ->
      let after = Credential.all ctx.credentials in
      let result = ref (Ok ()) in
      let run operation =
        match !result with
        | Error _ -> ()
        | Ok () ->
            result :=
              operation ()
              |> Result.map_error Store_wiring.error_to_string
              |> Result.map ignore
      in
      let after_ids = List.map (fun (e : Credential.entry) -> e.id) after in
      List.iter
        (fun (entry : Credential.entry) ->
          if not (List.mem entry.id after_ids) then
            run (fun () -> Store_wiring.credential_remove wired entry.id))
        before;
      List.iter
        (fun (entry : Credential.entry) ->
          match
            List.find_opt
              (fun (old : Credential.entry) -> old.id = entry.id)
              before
          with
          | None ->
              run (fun () ->
                  Store_wiring.credential_create wired ~id:entry.id
                    ~label:entry.label ~activate:entry.active
                    ~integration_id:entry.integration_id entry.value)
          | Some old ->
              if old.label <> entry.label || old.value <> entry.value then
                run (fun () ->
                    Store_wiring.credential_update wired entry.id
                      ~label:entry.label ~value:entry.value ());
              if entry.active && not old.active then
                run (fun () ->
                    Store_wiring.credential_activate wired entry.id))
        after;
      !result

let http_json ~method_name ~url ~headers ~body =
  match
    Mcp_remote.http_request ~method_name ~url ~headers ~body
      ~timeout_ms:30_000 ()
  with
  | Error error -> Error (Mcp_remote.error_to_string error)
  | Ok response -> Ok response

let fetch_json url =
  match
    http_json ~method_name:"GET" ~url
      ~headers:[ ("Accept", "application/json") ] ~body:""
  with
  | Ok response when response.status >= 200 && response.status < 300 -> (
      match Json.parse response.body with
      | Ok json -> Some json
      | Error _ -> None)
  | _ -> None

(* authorize steps over real HTTP: RFC 9728 protected-resource
   metadata, RFC 8414/OpenID authorization-server metadata, static /
   CIMD / dynamic client registration, browser open, loopback
   callback listener, token exchange. *)
let mcp_authorize ctx (plan : Mcp_wiring.auth_plan) =
  match plan.server.config with
  | Mcp.Remote { identity = Some identity_id; _ } -> (
      let entries = Cli_wire.entries_configs ctx.config_entries in
      match
        List.assoc_opt identity_id (Identity_wire.configured entries)
      with
      | Some (Identity.Oidc identity) -> (
          match
            Identity.authorize (oauth_env ctx) ~id:identity_id ~identity
          with
          | Error message -> Error message
          | Ok authorization ->
              Printf.printf "Sign in: %s\n%!" authorization.url;
              let rec poll () =
                match authorization.poll () with
                | Some (Oauth_exec.Settled (_, value)) -> Ok value
                | Some (Oauth_exec.Failed message) -> Error message
                | None ->
                    Unix.sleepf 0.5;
                    poll ()
              in
              poll ())
      | _ -> Error (Mcp_remote.auth_not_oauth_capable plan.server.name))
  | _ -> (
      match plan.server.config with
  | Mcp.Local _ -> Error (Mcp_remote.auth_not_oauth_capable plan.server.name)
  | Mcp.Remote remote ->
      let oauth =
        match remote.oauth with
        | Mcp.Oauth_config config -> config
        | Mcp.Oauth_default | Mcp.Oauth_disabled ->
            {
              Mcp.client_id = None;
              client_secret = None;
              scope = None;
              callback_port = None;
              redirect_uri = None;
              auth_server_metadata_url = None;
            }
      in
      let port = Option.value oauth.callback_port ~default:19876 in
      let redirect_uri =
        Option.value oauth.redirect_uri
          ~default:(Printf.sprintf "http://127.0.0.1:%d/callback" port)
      in
      let state = Mcp_remote.new_state () in
      let verifier = Mcp_remote.new_code_verifier () in
      let listener = ref None in
      let steps : Mcp_remote.authorize_steps =
        {
          discover =
            (fun () ->
              let resource_meta =
                match Mcp_remote.protected_resource_metadata_url remote.url with
                | None -> None
                | Some url ->
                    fetch_json url
                    |> Option.fold ~none:None
                         ~some:Mcp_remote.decode_resource_metadata
              in
              let issuer =
                match oauth.auth_server_metadata_url with
                | Some _ -> None
                | None -> (
                    match resource_meta with
                    | Some { authorization_servers = first :: _; _ } ->
                        Some first
                    | _ -> (
                        match Mcp_remote.parse_url remote.url with
                        | Some parts -> Some (Mcp_remote.origin_of parts)
                        | None -> None))
              in
              let metadata_urls =
                match oauth.auth_server_metadata_url with
                | Some url -> [ url ]
                | None -> (
                    match issuer with
                    | Some issuer ->
                        Mcp_remote.authorization_server_metadata_urls issuer
                    | None -> [])
              in
              let metadata =
                List.find_map
                  (fun url ->
                    fetch_json url
                    |> Option.fold ~none:None
                         ~some:Mcp_remote.decode_server_metadata)
                  metadata_urls
              in
              match (issuer, metadata) with
              | None, None ->
                  Error
                    (Printf.sprintf
                       "Could not discover OAuth authorization server for %s"
                       plan.server.name)
              | _ ->
                  Ok
                    {
                      Mcp_remote.authorization_server =
                        (match (issuer, metadata) with
                        | Some issuer, _ -> issuer
                        | None, Some { issuer = Some issuer; _ } -> issuer
                        | None, _ -> remote.url);
                      metadata;
                      resource =
                        Option.bind resource_meta (fun meta -> meta.resource);
                    });
          register =
            (fun discovery ->
              match
                Mcp_remote.registration_kind ~oauth:remote.oauth
                  ~metadata:discovery.metadata
              with
              | `Static ->
                  Ok
                    {
                      Mcp_remote.client_id = Option.get oauth.client_id;
                      client_secret = oauth.client_secret;
                      redirect_uris = Some [ redirect_uri ];
                      raw = Json.Object [];
                    }
              | `Cimd ->
                  Ok
                    {
                      Mcp_remote.client_id = Mcp_remote.client_metadata_url;
                      client_secret = None;
                      redirect_uris = None;
                      raw = Json.Object [];
                    }
              | `Dynamic -> (
                  let endpoint =
                    match discovery.metadata with
                    | Some { registration_endpoint = Some endpoint; _ } ->
                        Some endpoint
                    | _ -> None
                  in
                  match endpoint with
                  | None ->
                      Error
                        "OAuth server does not support dynamic client registration"
                  | Some endpoint -> (
                      let body =
                        Json.to_string
                          (Mcp_remote.client_metadata
                             ~redirect_uris:
                               (Mcp_remote.loopback_redirects ~port
                                  ~path:"/callback")
                             ~scope:oauth.scope
                             ~has_secret:(oauth.client_secret <> None))
                      in
                      match
                        http_json ~method_name:"POST" ~url:endpoint
                          ~headers:
                            [ ("Content-Type", "application/json");
                              ("Accept", "application/json") ]
                          ~body
                      with
                      | Error _ as error -> error
                      | Ok response -> (
                          match Json.parse response.body with
                          | Ok json -> (
                              match Mcp_remote.decode_client_information json with
                              | Some client -> Ok client
                              | None ->
                                  Error
                                    "OAuth client registration did not return a client_id")
                          | Error _ ->
                              Error "OAuth client registration failed"))));
          open_url =
            (fun url ->
              (* Bind the loopback listener before opening the browser
                 so the redirect cannot race past us. *)
              (match Mcp_remote.parse_url redirect_uri with
              | Some parts
                when String.starts_with ~prefix:"127.0.0.1" parts.authority
                     || String.starts_with ~prefix:"localhost" parts.authority ->
                  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
                  Unix.set_close_on_exec sock;
                  Unix.setsockopt sock Unix.SO_REUSEADDR true;
                  Unix.bind sock
                    (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
                  Unix.listen sock 4;
                  listener := Some sock
              | _ -> ());
              clack_log "◇" (Mcp_remote.authorize_instructions plan.server.name);
              Printf.printf "│  %s\n%!" url;
              let opener =
                if Sys.file_exists "/usr/bin/open" then "open" else "xdg-open"
              in
              ignore
                (try
                   Unix.create_process opener [| opener; url |] Unix.stdin
                     Unix.stdout Unix.stderr
                 with _ -> -1);
              Ok ());
          wait_callback =
            (fun () ->
              match !listener with
              | None ->
                  Error
                    "OAuth callback listener is not available for this redirect_uri"
              | Some sock -> (
                  match Unix.select [ sock ] [] [] 300.0 with
                  | [], _, _ -> Error "OAuth authorization timed out"
                  | _ ->
                      let client, _ = Unix.accept ~cloexec:true sock in
                      let buf = Bytes.create 8192 in
                      let count = Unix.read client buf 0 (Bytes.length buf) in
                      let request = Bytes.sub_string buf 0 count in
                      let target =
                        match String.split_on_char ' ' request with
                        | _ :: target :: _ -> target
                        | _ -> "/"
                      in
                      let html =
                        "<!doctype html><html><body><p>Authorization complete. You can close this window.</p></body></html>"
                      in
                      let response =
                        Printf.sprintf
                          "HTTP/1.1 200 OK\r\nContent-Type: text/html\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                          (String.length html) html
                      in
                      ignore
                        (Unix.write client (Bytes.of_string response) 0
                           (String.length response));
                      Unix.close client;
                      Ok
                        (Mcp_remote.parse_callback ~state
                           ~host:(Some "127.0.0.1")
                           ("http://127.0.0.1" ^ target))));
          exchange =
            (fun discovery client ~code ~redirect_uri ~verifier ->
              let endpoint =
                match discovery.metadata with
                | Some { token_endpoint = Some endpoint; _ } -> endpoint
                | _ -> discovery.authorization_server ^ "/token"
              in
              let resource =
                match
                  Mcp_remote.select_resource ~configured:remote.url
                    ~published:discovery.resource
                with
                | Ok resource -> Some resource
                | Error _ -> None
              in
              let body =
                Mcp_remote.token_request_body ~grant:"authorization_code"
                  ~client ~redirect_uri:(Some redirect_uri) ~code:(Some code)
                  ~verifier:(Some verifier) ~refresh_token:None
                  ~scope:oauth.scope ~resource
              in
              match
                http_json ~method_name:"POST" ~url:endpoint
                  ~headers:
                    [ ("Content-Type", "application/x-www-form-urlencoded");
                      ("Accept", "application/json") ]
                  ~body
              with
              | Error _ as error -> error
              | Ok response -> (
                  match Json.parse response.body with
                  | Ok json -> Mcp_remote.decode_tokens json
                  | Error _ -> Error "OAuth token response was not JSON"));
        }
      in
      let result =
        Mcp_remote.run_authorize ~name:plan.server.name ~server_url:remote.url
          ~method_id:plan.method_id ~scope:oauth.scope ~redirect_uri ~state
          ~verifier
          ~now_ms:(int_of_float (Unix.gettimeofday () *. 1000.))
          steps
      in
      (match !listener with
      | Some sock -> ( try Unix.close sock with _ -> ())
      | None -> ());
      Result.map (fun (r : Mcp_remote.authorize_result) -> r.credential) result)

let pick_mcp_server choices =
  List.iteri
    (fun index (choice : Mcp_remote.auth_choice) ->
      Printf.printf "│  %d. %s%s%s\n%!" (index + 1) choice.label
        (if choice.connected then " (connected)" else "")
        (match choice.hint with Some hint -> " (" ^ hint ^ ")" | None -> ""))
    choices;
  Printf.printf "│  Select MCP server: %!";
  match read_line () with
  | exception End_of_file -> Error "Cancelled"
  | line -> (
      match int_of_string_opt (String.trim line) with
      | Some n when n >= 1 && n <= List.length choices ->
          Ok (List.nth choices (n - 1)).label
      | _ ->
          let name = String.trim line in
          if
            List.exists
              (fun (c : Mcp_remote.auth_choice) -> c.label = name)
              choices
          then Ok name
          else Error "Cancelled")

let mcp_auth_command args =
  if has_help args then begin
    print_string mcp_auth_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode mcp auth" ~value_flags:[] ~bool_flags:[]
        args
    with
    | Error message -> error_exit mcp_auth_help message
    | Ok parsed -> (
        require_positionals ~help:mcp_auth_help ~max:1 parsed;
        let name =
          match parsed.positionals with [] -> None | name :: _ -> Some name
        in
        let interactive = interactive_terminal () in
        if name = None && not interactive then begin
          Printf.printf "│\n■  %s\n" Mcp_remote.auth_pass_name;
          clack_outro "Failed";
          1
        end
        else begin
          clack_intro Mcp_remote.auth_intro;
          let ctx = load_context () in
          let before = Credential.all ctx.credentials in
          let registry = mcp_registry ctx in
          let finish code =
            let synced = sync_credentials ctx before in
            close_context ctx;
            match synced with
            | Ok () -> code
            | Error message ->
                prerr_endline
                  ("failed to save credential changes: " ^ message);
                if code = 0 then 1 else code
          in
          let fail message =
            clack_log "■" message;
            clack_outro "Failed";
            finish 1
          in
          let run_plan (plan : Mcp_wiring.auth_plan) =
            (match plan.warning with
            | Some warning -> clack_log "▲" warning
            | None -> ());
            let proceed =
              match plan.confirm with
              | None -> Ok true
              | Some question ->
                  Printf.printf "│  %s (y/N) %!" question;
                  (match read_line () with
                  | exception End_of_file -> Ok false
                  | line ->
                      let answer = String.lowercase_ascii (String.trim line) in
                      Ok (answer = "y" || answer = "yes"))
            in
            match proceed with
            | Error message -> fail message
            | Ok false ->
                clack_outro "Cancelled";
                finish 0
            | Ok true -> (
                match
                  Mcp_wiring.complete_auth registry plan
                    ~authorize:(mcp_authorize ctx)
                with
                | Ok _ ->
                    clack_outro "Done";
                    finish 0
                | Error message -> fail message)
          in
          match
            Mcp_wiring.start_auth ~interactive registry name
          with
          | Error message -> fail message
          | Ok (Mcp_wiring.Auth_no_servers message) ->
              clack_log "▲" Mcp_remote.auth_no_servers;
              clack_log "●"
                (String.sub message
                   (String.length Mcp_remote.auth_no_servers + 1)
                   (String.length message
                   - String.length Mcp_remote.auth_no_servers - 1));
              clack_outro "Done";
              finish 0
          | Ok (Mcp_wiring.Auth_plan plan) -> run_plan plan
          | Ok (Mcp_wiring.Auth_pick choices) -> (
              match pick_mcp_server choices with
              | Error _ ->
                  clack_outro "Cancelled";
                  finish 0
              | Ok picked -> (
                  match Mcp_wiring.plan_auth ~interactive registry picked with
                  | Error message -> fail message
                  | Ok plan -> run_plan plan))
        end)

let mcp_logout_command args =
  if has_help args then begin
    print_string mcp_logout_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode mcp logout" ~value_flags:[]
        ~bool_flags:[] args
    with
    | Error message -> error_exit mcp_logout_help message
    | Ok parsed -> (
        require_positionals ~help:mcp_logout_help ~max:1 parsed;
        match parsed.positionals with
        | [] -> error_exit mcp_logout_help "Missing required argument: name"
        | name :: _ ->
            let ctx = load_context () in
            let before = Credential.all ctx.credentials in
            let registry = mcp_registry ctx in
            let result = Mcp_wiring.logout registry name in
            let synced = sync_credentials ctx before in
            close_context ctx;
            (match (result, synced) with
            | Ok _, Error message ->
                prerr_endline
                  ("failed to save credential changes: " ^ message);
                1
            | Ok message, Ok () ->
                print_endline message;
                0
            | Error message, _ ->
                raise
                  (handler_fail message
                     [ "at <anonymous> \
                        (/$bunfs/root/chunk-c44mwh5r.js:2:1066)";
                       "at cli.mcp.logout \
                        (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
                       "at cli.mcp.logout (definition) \
                        (/$bunfs/root/chunk-c44mwh5r.js:2:1303)" ])))

let mcp_command args =
  parent_dispatch ~help:mcp_help ~command:"opencode mcp"
    ~subs:
      [
        ("list", mcp_list_help, mcp_list_command);
        ("add", mcp_add_help, mcp_add_command);
        ("auth", mcp_auth_help, mcp_auth_command);
        ("logout", mcp_logout_help, mcp_logout_command);
      ]
    args

(* --- plugin --- *)

(* cli/src/config/config.ts Config.get, plugins field only:
   OPENCODE_CLI_CONFIG_CONTENT is parsed as a record and deep-merged
   over cli.json (mergeRecords), so its plugins array replaces the
   file's array wholesale (arrays are not records; an empty array
   clears the file list, a missing key keeps it). Content that is
   not a record, or whose plugins value fails the Plugin schema
   (string | {package, options?}), fails the Info decode and is
   ignored entirely, keeping the file list. An unreadable/invalid
   cli.json likewise drops out, leaving only the env content (the
   service's last-good value starts as merge(content)). No {env:}
   substitution happens on this path, unlike server config. *)
let cli_config_plugins path =
  let valid_entry = function
    | Json.String _ -> true
    | Json.Object fields -> (
        match List.assoc_opt "package" fields with
        | Some (Json.String _) -> (
            match List.assoc_opt "options" fields with
            | None | Some (Json.Object _) -> true
            | Some _ -> false)
        | _ -> false)
    | _ -> false
  in
  (* Some (Some entries): plugins present; Some None: absent;
     None: document invalid for the plugins field. *)
  let plugins_field fields =
    match List.assoc_opt "plugins" fields with
    | None -> Some None
    | Some (Json.Array entries) when List.for_all valid_entry entries ->
        Some (Some entries)
    | Some _ -> None
  in
  let of_text text =
    match Json.parse text with
    | Ok (Json.Object fields) -> plugins_field fields
    | _ -> None
  in
  let file =
    match (try Some (read_file path) with Sys_error _ -> None) with
    | None -> Some None
    | Some text -> of_text text
  in
  let content =
    match Sys.getenv_opt "OPENCODE_CLI_CONFIG_CONTENT" with
    | Some text when text <> "" -> of_text text
    | _ -> Some None
  in
  match content with
  | Some (Some entries) -> entries
  | Some None | None -> (
      match file with Some (Some entries) -> entries | _ -> [])

let plugin_entry_target = function
  | Json.String target -> Some target
  | Json.Object fields -> (
      match List.assoc_opt "package" fields with
      | Some (Json.String target) -> Some target
      | _ -> None)
  | _ -> None

(* npm-package-arg registry/git classification (util/npm.ts parse):
   registry name[@spec] or a git specifier; local paths, file: and
   bare URLs are not installable plugin targets. *)
let plugin_target_kind spec =
  let starts prefix = String.starts_with ~prefix spec in
  if
    starts "git+" || starts "git://" || starts "github:" || starts "gitlab:"
    || starts "bitbucket:" || starts "gist:"
    || (String.contains spec '/' && String.contains spec ':'
        && (starts "http://" || starts "https://" || starts "ssh://")
        && String.ends_with ~suffix:".git"
             (match String.index_opt spec '#' with
             | Some i -> String.sub spec 0 i
             | None -> spec))
  then `Git
  else if
    starts "." || starts "/" || starts "~" || starts "file:" || starts "link:"
    || starts "http://" || starts "https://" || spec = ""
    || String.contains spec ' ' || String.contains spec '\\'
  then `Invalid
  else
    (* name or @scope/name, optional @spec *)
    let name_part =
      if starts "@" then
        match String.index_from_opt spec 1 '/' with
        | None -> None
        | Some slash -> (
            match String.index_from_opt spec (slash + 1) '@' with
            | Some at -> Some (String.sub spec 0 at)
            | None -> Some spec)
      else
        match String.index_opt spec '@' with
        | Some at -> Some (String.sub spec 0 at)
        | None -> Some spec
    in
    match name_part with
    | Some name
      when name <> ""
           && String.for_all
                (fun c ->
                  (c >= 'a' && c <= 'z')
                  || (c >= '0' && c <= '9')
                  || c = '-' || c = '.' || c = '_' || c = '~' || c = '@'
                  || c = '/')
                name ->
        `Registry name
    | _ -> `Invalid

let plugin_cache_key spec =
  match plugin_target_kind spec with
  | `Registry name ->
      let spec_part =
        if spec = name then "latest"
        else String.sub spec (String.length name + 1)
               (String.length spec - String.length name - 1)
      in
      name ^ "@" ^ spec_part
  | _ -> spec

let plugin_install_dir paths spec =
  let base =
    Filename.concat (Filename.concat paths.Global_paths.cache "npm")
      (plugin_cache_key spec)
  in
  let generations =
    try
      Sys.readdir base |> Array.to_list
      |> List.filter_map int_of_string_opt
      |> List.sort compare
    with Sys_error _ -> []
  in
  match List.rev generations with
  | latest :: _ -> Filename.concat base (string_of_int latest)
  | [] -> Filename.concat base "1"

(* handlers/plugin/list.ts configured TUI rows: entries from the
   merged cli config (file + OPENCODE_CLI_CONFIG_CONTENT); skipped
   directives drop out, a local directory lists only with a TUI
   entrypoint, and a package lists only when installed in the npm
   cache with a TUI entrypoint (npm.resolve + Host.resolve). *)
let tui_plugin_rows paths =
  let config_path = Filename.concat paths.Global_paths.config "cli.json" in
  cli_config_plugins config_path
  |> List.filter_map plugin_entry_target
  |> List.filter (fun target -> not (Plugin.is_skipped_target target))
  |> dedup_targets
  |> List.filter_map (fun target ->
         let local =
           if String.starts_with ~prefix:"file://" target then
             Some (String.sub target 7 (String.length target - 7))
           else if
             String.starts_with ~prefix:"./" target
             || String.starts_with ~prefix:"../" target
           then Some (Filename.concat paths.Global_paths.config target)
           else if String.starts_with ~prefix:"/" target then Some target
           else None
         in
         match local with
         | Some directory ->
             let directory = Plugin.normalize_path directory in
             if
               is_directory directory
               && (Plugin.resolve_entrypoints directory).Plugin.tui <> None
             then
               Some
                 { Plugin.target = directory; version = Some "local" }
             else None
         | None -> (
             match plugin_target_kind target with
             | `Invalid -> None
             | kind ->
                 let name =
                   match kind with `Registry name -> name | _ -> target
                 in
                 let directory =
                   Filename.concat
                     (Filename.concat (plugin_install_dir paths target)
                        "node_modules")
                     name
                 in
                 if
                   not (is_directory directory)
                   || (Plugin.resolve_entrypoints ~name directory).Plugin.tui
                      = None
                 then None
                 else
                   let version =
                     match
                       (try
                          Some
                            (read_file
                               (Filename.concat directory "package.json"))
                        with Sys_error _ -> None)
                     with
                     | Some text -> (
                         match Json.parse text with
                         | Ok json -> (
                             match Json.find "version" json with
                             | Some (Json.String version) -> Some version
                             | _ -> None)
                         | Error _ -> None)
                     | None -> None
                   in
                   Some { Plugin.target; version }))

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
        require_positionals ~help:plugin_list_help ~max:0 parsed;
        let ctx = load_context () in
        let plugins = plugins_of_ctx ctx in
        print_endline
          (Plugin.list_output ~builtin:(has_bool parsed "--builtin") plugins
             (tui_plugin_rows (Global_paths.current ())));
        close_context ctx;
        0

(* --- plugin add/check/update/remove (handlers/plugin/*.ts) --- *)

let mkdir_p path =
  let rec go dir =
    if dir = "" || dir = "." || Sys.file_exists dir then ()
    else begin
      go (Filename.dirname dir);
      try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  go path

let write_file_atomic path text =
  mkdir_p (Filename.dirname path);
  let temporary = path ^ ".tmp" in
  let channel = open_out_bin temporary in
  output_string channel text;
  close_out channel;
  Unix.rename temporary path

let run_capture argv =
  let out_path = Filename.temp_file "opencode-plugin-" ".log" in
  let fd = Unix.openfile out_path [ Unix.O_CLOEXEC; Unix.O_WRONLY ] 0o600 in
  let status =
    try
      let pid =
        Unix.create_process argv.(0) argv Unix.stdin fd fd
      in
      snd (Unix.waitpid [] pid)
    with Unix.Unix_error _ -> Unix.WEXITED 127
  in
  Unix.close fd;
  let output = try read_file out_path with Sys_error _ -> "" in
  (try Sys.remove out_path with Sys_error _ -> ());
  (status, output)

(* Npm.add: install into cache/npm/<key>/<generation> with scripts
   ignored; an existing install is reused. *)
let plugin_install paths spec =
  let dir = plugin_install_dir paths spec in
  let name =
    match plugin_target_kind spec with `Registry name -> name | _ -> spec
  in
  let installed = Filename.concat (Filename.concat dir "node_modules") name in
  if Sys.file_exists installed then Ok installed
  else begin
    mkdir_p dir;
    let manifest = Filename.concat dir "package.json" in
    if not (Sys.file_exists manifest) then
      write_file_atomic manifest "{\"private\":true}\n";
    let status, output =
      run_capture
        [| "npm"; "install"; "--prefix"; dir; "--ignore-scripts";
           "--no-audit"; "--no-fund"; "--save-exact"; spec |]
    in
    match status with
    | Unix.WEXITED 0 when Sys.file_exists installed -> Ok installed
    | _ ->
        (* git specs install under their real package name *)
        let modules = Filename.concat dir "node_modules" in
        let found =
          try
            Sys.readdir modules |> Array.to_list
            |> List.find_map (fun entry ->
                   let candidate = Filename.concat modules entry in
                   if entry = ".package-lock.json" then None
                   else if String.starts_with ~prefix:"@" entry then
                     try
                       Sys.readdir candidate |> Array.to_list
                       |> List.find_map (fun sub ->
                              Some (Filename.concat candidate sub))
                     with Sys_error _ -> None
                   else Some candidate)
          with Sys_error _ -> None
        in
        (match (status, found) with
        | Unix.WEXITED 0, Some directory -> Ok directory
        | _ ->
            Error
              (Printf.sprintf "Failed to install %s%s" spec
                 (let detail =
                    (* npm error 404 Not Found - GET <url> - Not found *)
                    let lines = String.split_on_char '\n' output in
                    let strip line =
                      let line = String.trim line in
                      if String.starts_with ~prefix:"npm error " line then
                        String.sub line 10 (String.length line - 10)
                      else line
                    in
                    match
                      List.find_opt
                        (fun line ->
                          let line = strip line in
                          String.contains line '-'
                          && (String.starts_with ~prefix:"404 " line
                             || String.starts_with ~prefix:"E404" line
                             || String.starts_with ~prefix:"ENOTFOUND" line))
                        lines
                    with
                    | Some line -> strip line
                    | None -> (
                        match
                          List.find_opt
                            (fun line ->
                              String.starts_with ~prefix:"npm error "
                                (String.trim line)
                              && not
                                   (String.starts_with
                                      ~prefix:"npm error code"
                                      (String.trim line))
                              && not
                                   (String.starts_with
                                      ~prefix:"npm error A complete log"
                                      (String.trim line)))
                            lines
                        with
                        | Some line -> strip line
                        | None -> String.trim output)
                  in
                  if detail = "" then "" else ": " ^ detail)))
  end

let () =
  plugin_install_hook :=
    Some
      (fun spec ->
        let paths = Global_paths.current () in
        match plugin_install paths spec with
        | Error _ as error -> error
        | Ok directory ->
            let name =
              match plugin_target_kind spec with
              | `Registry name -> Some name
              | _ -> Plugin.package_name directory
            in
            Ok (directory, name))

let plugins_of_config_text path =
  match (try Some (read_file path) with Sys_error _ -> None) with
  | None -> Ok (`Missing, [])
  | Some text -> (
      match Json.parse text with
      | Ok (Json.Object fields) -> (
          match List.assoc_opt "plugins" fields with
          | None -> Ok (`Present (text, fields), [])
          | Some (Json.Array entries) -> Ok (`Present (text, fields), entries)
          | Some _ -> Error (Plugin.invalid_plugins_configuration path))
      | _ -> Error (Plugin.invalid_global_configuration path))

let entry_matches spec = function
  | Json.String entry -> entry = spec
  | Json.Object fields -> List.assoc_opt "package" fields = Some (Json.String spec)
  | _ -> false

(* writePluginConfig/removePluginConfig edit the JSONC document in
   place (jsonc-parser modify/applyEdits): comments and formatting
   outside the plugins array survive. *)
let write_plugins path text entries =
  let updated =
    match Jsonc_edit.modify text [ "plugins" ] (Json.Array entries) with
    | Some updated -> updated
    | None ->
        Json.to_string_pretty
          (Json.Object [ ("plugins", Json.Array entries) ])
  in
  write_file_atomic path
    (if String.ends_with ~suffix:"\n" updated then updated
     else updated ^ "\n")

(* writePluginConfig: returns whether the config changed. *)
let write_plugin_config path spec =
  match plugins_of_config_text path with
  | Error _ as error -> error
  | Ok (`Missing, _) ->
      write_plugins path "{}" [ Json.String spec ];
      Ok true
  | Ok (`Present (text, _), entries) ->
      if List.exists (entry_matches spec) entries then Ok false
      else begin
        write_plugins path text (entries @ [ Json.String spec ]);
        Ok true
      end

let remove_plugin_config path spec =
  match plugins_of_config_text path with
  | Error _ as error -> error
  | Ok (`Missing, _) -> Ok false
  | Ok (`Present (text, _), entries) ->
      if not (List.exists (entry_matches spec) entries) then Ok false
      else begin
        write_plugins path text
          (List.filter (fun entry -> not (entry_matches spec entry)) entries);
        Ok true
      end

let tui_config_path paths = Filename.concat paths.Global_paths.config "cli.json"

let plugin_add_command args =
  if has_help args then begin
    print_string plugin_add_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~server_flags:false ~command:"opencode plugin add"
        ~value_flags:[] ~bool_flags:[] args
    with
    | Error message -> error_exit plugin_add_help message
    | Ok parsed -> (
        require_positionals ~help:plugin_add_help ~max:1 parsed;
        match parsed.positionals with
        | [] -> error_exit plugin_add_help "Missing required argument: package"
        | package :: _ -> (
            match plugin_target_kind package with
            | `Invalid ->
                raise
                  (handler_fail Plugin.add_target_error
                     [ "at <anonymous> \
                        (/$bunfs/root/chunk-6ab9x9ba.js:2:1306)";
                       "at cli.plugin.add \
                        (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
                       "at cli.plugin.add (definition) \
                        (/$bunfs/root/chunk-6ab9x9ba.js:2:1220)" ])
            | _ -> (
                let paths = Global_paths.current () in
                match plugin_install paths package with
                | Error message ->
                    (* Npm.add failure: NpmInstallFailedError with
                       the registry cause (util/npm.ts). *)
                    let detail =
                      let prefix = "Failed to install " ^ package in
                      if String.starts_with ~prefix message then
                        let rest =
                          String.sub message (String.length prefix)
                            (String.length message - String.length prefix)
                        in
                        if String.starts_with ~prefix:": " rest then
                          String.sub rest 2 (String.length rest - 2)
                        else rest
                      else message
                    in
                    raise
                      (Handler_pretty
                         ( Fail,
                           Printf.sprintf
                             "NpmInstallFailedError: Failed to install %s: %s\n\
                             \    at catch (/$bunfs/root/chunk-v9c2w6hg.js:3:3481)\n\
                             \    at Npm.reify (/$bunfs/root/chunk-v9c2w6hg.js:3:3520)\n\
                             \    at Npm.add (/$bunfs/root/chunk-6ab9x9ba.js:2:1408)\n\
                             \    at Npm.add (definition) (/$bunfs/root/chunk-v9c2w6hg.js:3:5246)\n\
                             \    at cli.plugin.add (/$bunfs/root/chunk-q3t3fa98.js:7:24446)\n\
                             \    at cli.plugin.add (definition) (/$bunfs/root/chunk-6ab9x9ba.js:2:1220) {\n\
                             \  [cause]: G_: %s\n\
                             \      at <anonymous> (/$bunfs/root/chunk-4ysedf75.js:32:1158)\n\
                             \      at processTicksAndRejections (native:7:39)\n}"
                             package detail detail ))
                | Ok directory -> (
                    let name =
                      match plugin_target_kind package with
                      | `Registry name -> Some name
                      | _ -> Plugin.package_name directory
                    in
                    let entrypoints =
                      Plugin.resolve_entrypoints ?name directory
                    in
                    match Plugin.configuration_target entrypoints with
                    | None ->
                        prerr_endline
                          (Printf.sprintf
                             "Error: Plugin package has no server, GUI, or TUI entrypoint: %s"
                             package);
                        1
                    | Some Plugin.Server_config -> (
                        let config_path =
                          Mcp.resolve_config_path paths.config
                        in
                        match write_plugin_config config_path package with
                        | Error message ->
                            prerr_endline ("Error: " ^ message);
                            1
                        | Ok changed ->
                            print_endline
                              (Plugin.added_message ~package ~config_path
                                 ~changed);
                            0)
                    | Some Plugin.Tui_config -> (
                        let config_path = tui_config_path paths in
                        match write_plugin_config config_path package with
                        | Error message ->
                            prerr_endline ("Error: " ^ message);
                            1
                        | Ok _ ->
                            print_endline
                              (Plugin.tui_added_message ~package ~config_path);
                            0)))))

let plugin_remove_command args =
  if has_help args then begin
    print_string plugin_remove_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~server_flags:false ~command:"opencode plugin remove"
        ~value_flags:[] ~bool_flags:[] args
    with
    | Error message -> error_exit plugin_remove_help message
    | Ok parsed -> (
        require_positionals ~help:plugin_remove_help ~max:1 parsed;
        match parsed.positionals with
        | [] ->
            error_exit plugin_remove_help "Missing required argument: package"
        | package :: _ -> (
            let paths = Global_paths.current () in
            let config_path = Mcp.resolve_config_path paths.config in
            match remove_plugin_config config_path package with
            | Error message ->
                prerr_endline ("Error: " ^ message);
                1
            | Ok server -> (
                let tui_path = tui_config_path paths in
                match remove_plugin_config tui_path package with
                | Error message ->
                    prerr_endline ("Error: " ^ message);
                    1
                | Ok tui ->
                    let removed =
                      (if server then [ config_path ] else [])
                      @ if tui then [ tui_path ] else []
                    in
                    print_endline
                      (Plugin.removed_message ~package ~paths:removed);
                    0)))

(* inventory.inspect: configured package plugins from the global
   (server) config and the TUI cli config; installed version from
   the npm cache, outdated via the registry dist-tag when the
   target follows latest/a range. *)
let plugin_inventory ctx paths selected =
  let entries, _ = Plugin.entries_of_config ctx.config in
  (* Server entries arrive already merged across config documents
     in load order (global < project < OPENCODE_CONFIG_CONTENT,
     plugins concatenated), so a later "-target" remove operation
     from the env content drops an earlier file entry and a later
     add re-adds it (config/plugin/source.ts operations). *)
  let server_targets =
    entries
    |> List.filter_map (fun entry ->
           match Plugin.operation_of_entry entry with
           | Ok operation -> Some operation
           | Error _ -> None)
    |> Plugin.apply_operations
    |> List.filter_map (function
         | Plugin.Add { target; _ }
           when not (Plugin.is_skipped_target target)
                && plugin_target_kind target <> `Invalid ->
             Some target
         | _ -> None)
    |> dedup_targets
  in
  (* TUI entries come from the merged cli config: the
     OPENCODE_CLI_CONFIG_CONTENT plugins array replaces cli.json's
     (see cli_config_plugins); "-target" here is only a skipped
     directive, it does not remove an earlier TUI entry. *)
  let tui_targets =
    cli_config_plugins (tui_config_path paths)
    |> List.filter_map plugin_entry_target
    |> List.filter (fun target ->
           not (Plugin.is_skipped_target target)
           && plugin_target_kind target <> `Invalid)
    |> dedup_targets
  in
  let item runtime target =
    let dir = plugin_install_dir paths target in
    let name =
      match plugin_target_kind target with
      | `Registry name -> name
      | _ -> target
    in
    let manifest =
      Filename.concat
        (Filename.concat (Filename.concat dir "node_modules") name)
        "package.json"
    in
    let version =
      match (try Some (read_file manifest) with Sys_error _ -> None) with
      | Some text -> (
          match Json.parse text with
          | Ok json -> (
              match Json.find "version" json with
              | Some (Json.String version) ->
                  Some (Plugin.display_version version)
              | _ -> None)
          | Error _ -> None)
      | None -> None
    in
    (* npm.check: unpinned/latest registry targets compare the
       installed version against the registry latest dist-tag;
       pinned specs and git targets are not outdated. *)
    let outdated, error =
      match (plugin_target_kind target, version) with
      | `Registry name, Some installed
        when plugin_cache_key target = name ^ "@latest" -> (
          let encoded =
            String.concat "%2f" (String.split_on_char '/' name)
          in
          let registry_url = "https://registry.npmjs.org/" ^ encoded in
          let status, output =
            (* Http_engine (sqrequest, curl fallback); -fsSL =
               follow redirects, non-2xx fails. *)
            match
              Http_engine.request ~method_:"GET" ~url:registry_url
                ~headers:[] ~body:None ~redirects:20
                ~curl_argv:(fun _config ->
                  [ "curl"; "-fsSL"; "--max-time"; "15"; registry_url ])
                ~deadline:(Unix.gettimeofday () +. 15.0)
                ()
            with
            | Error message -> (Unix.WEXITED 1, message)
            | Ok collected -> (
                match collected.engine with
                | Sqrequest.Curl -> (collected.status, collected.raw)
                | Sqrequest.Sqrequest _ -> (
                    match Http_engine.split_head collected.raw with
                    | Some (code, _headers, body)
                      when code >= 200 && code < 300 ->
                        (Unix.WEXITED 0, body)
                    | Some (code, _headers, _body) ->
                        ( Unix.WEXITED 22,
                          Printf.sprintf
                            "curl: (22) The requested URL returned error: %d"
                            code )
                    | None -> (Unix.WEXITED 1, collected.stderr)))
          in
          match status with
          | Unix.WEXITED 0 -> (
              match Json.parse output with
              | Ok json -> (
                  match
                    Json.find "dist-tags" json
                    |> Option.map (Json.find "latest")
                    |> Option.join
                  with
                  | Some (Json.String latest) ->
                      (Plugin.display_version latest <> installed, None)
                  | _ -> (false, Some "registry response has no latest"))
              | Error _ -> (false, Some "registry response is not JSON"))
          | _ ->
              ( false,
                Some
                  (let text = String.trim output in
                   if text = "" then "registry check failed" else text) ))
      | _ -> (false, None)
    in
    { Plugin.runtime; target; name = target; version; outdated; error }
  in
  let items =
    List.map (item Plugin.Server) server_targets
    @ List.map (item Plugin.Tui) tui_targets
  in
  match selected with
  | None -> Ok items
  | Some target -> (
      match List.filter (fun (i : Plugin.inventory_item) -> i.target = target) items with
      | [] -> Error (Plugin.not_configured target)
      | items -> Ok items)

let plugin_check_command args =
  if has_help args then begin
    print_string plugin_check_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode plugin check" ~value_flags:[]
        ~bool_flags:[] args
    with
    | Error message -> error_exit plugin_check_help message
    | Ok parsed ->
        require_positionals ~help:plugin_check_help ~max:1 parsed;
        let ctx = load_context () in
        let paths = Global_paths.current () in
        let selected =
          match parsed.positionals with [] -> None | target :: _ -> Some target
        in
        let result = plugin_inventory ctx paths selected in
        close_context ctx;
        (match result with
        | Error message ->
            raise
              (handler_fail message
                 [ "at <anonymous> \
                    (/$bunfs/root/chunk-93ndear0.js:2:1642)";
                   "at cli.plugin.inspect \
                    (/$bunfs/root/chunk-93jmm3pb.js:2:1360)";
                   "at cli.plugin.inspect (definition) \
                    (/$bunfs/root/chunk-93ndear0.js:2:339)";
                   "at cli.plugin.check \
                    (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
                   "at cli.plugin.check (definition) \
                    (/$bunfs/root/chunk-93jmm3pb.js:2:1312)" ])
        | Ok items ->
            print_endline (Plugin.check_output items);
            if List.exists (fun (i : Plugin.inventory_item) -> i.error <> None) items
            then 1
            else 0)

let plugin_update_command args =
  if has_help args then begin
    print_string plugin_update_help;
    0
  end
  else if has_version args then print_version ()
  else
    match
      parse_spec ~command:"opencode plugin update" ~value_flags:[]
        ~bool_flags:[] args
    with
    | Error message -> error_exit plugin_update_help message
    | Ok parsed ->
        require_positionals ~help:plugin_update_help ~max:1 parsed;
        let ctx = load_context () in
        let paths = Global_paths.current () in
        let selected =
          match parsed.positionals with [] -> None | target :: _ -> Some target
        in
        let result = plugin_inventory ctx paths selected in
        close_context ctx;
        (match result with
        | Error message ->
            raise
              (handler_fail message
                 [ "at <anonymous> \
                    (/$bunfs/root/chunk-93ndear0.js:2:1642)";
                   "at cli.plugin.inspect \
                    (/$bunfs/root/chunk-j8trqj22.js:2:1385)";
                   "at cli.plugin.inspect (definition) \
                    (/$bunfs/root/chunk-93ndear0.js:2:339)";
                   "at cli.plugin.update \
                    (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
                   "at cli.plugin.update (definition) \
                    (/$bunfs/root/chunk-j8trqj22.js:2:1336)" ])
        | Ok items ->
            List.iter
              (fun (item : Plugin.inventory_item) ->
                match item.error with
                | Some error ->
                    prerr_endline (Plugin.check_failed_message item error)
                | None -> ())
              items;
            let outdated =
              List.filter (fun (i : Plugin.inventory_item) -> i.outdated) items
            in
            if outdated = [] then begin
              print_endline Plugin.no_updates_available;
              if
                List.exists
                  (fun (i : Plugin.inventory_item) -> i.error <> None)
                  items
              then 1
              else 0
            end
            else
              List.fold_left
                (fun code (item : Plugin.inventory_item) ->
                  (* Update installs into a fresh generation. *)
                  let base =
                    Filename.concat
                      (Filename.concat paths.cache "npm")
                      (plugin_cache_key item.target)
                  in
                  let next =
                    let generations =
                      try
                        Sys.readdir base |> Array.to_list
                        |> List.filter_map int_of_string_opt
                      with Sys_error _ -> []
                    in
                    List.fold_left max 0 generations + 1
                  in
                  let dir = Filename.concat base (string_of_int next) in
                  mkdir_p dir;
                  write_file_atomic
                    (Filename.concat dir "package.json")
                    "{\"private\":true}\n";
                  let status, output =
                    run_capture
                      [| "npm"; "install"; "--prefix"; dir;
                         "--ignore-scripts"; "--no-audit"; "--no-fund";
                         "--save-exact"; item.target |]
                  in
                  match status with
                  | Unix.WEXITED 0 ->
                      print_endline (Plugin.updated_message item);
                      code
                  | _ ->
                      prerr_endline
                        (Plugin.update_failed_message item
                           (String.trim output));
                      1)
                0 outdated)

(* plugins.tsx check/update: check re-queries the registry for the
   whole inventory and returns fresh entries (outdated flags
   applied directly); update installs the target into a fresh
   generation then refetches. Toggle is local TUI gating. *)
let plugin_entries_checked ctx paths =
  match plugin_inventory ctx paths None with
  | Error message -> Error message
  | Ok items ->
      let infos =
        List.map
          (fun (info : Plugin.info) ->
            match info.source with
            | Plugin.Package package -> (
                match
                  List.find_opt
                    (fun (item : Plugin.inventory_item) ->
                      item.target = package.target)
                    items
                with
                | Some item ->
                    {
                      info with
                      source =
                        Plugin.Package
                          {
                            package with
                            version = item.version;
                            outdated = item.outdated;
                          };
                      state =
                        (match item.error with
                         | Some error -> Plugin.Failed { error; ref_ = None }
                         | None -> info.state);
                    }
                | None -> info)
            | _ -> info)
          (plugins_of_ctx ctx)
      in
      Ok
        (Tui_feature.builtin_plugin_entries
           ~active:Tui_feature.builtin_tui_plugins
        @ Tui_feature.plugin_entries_of_infos infos)

let plugin_update_install paths (item : Plugin.inventory_item) =
  (* Update installs into a fresh generation. *)
  let base =
    Filename.concat
      (Filename.concat paths.Global_paths.cache "npm")
      (plugin_cache_key item.target)
  in
  let next =
    let generations =
      try
        Sys.readdir base |> Array.to_list
        |> List.filter_map int_of_string_opt
      with Sys_error _ -> []
    in
    List.fold_left max 0 generations + 1
  in
  let dir = Filename.concat base (string_of_int next) in
  mkdir_p dir;
  write_file_atomic
    (Filename.concat dir "package.json")
    "{\"private\":true}\n";
  let status, output =
    run_capture
      [| "npm"; "install"; "--prefix"; dir; "--ignore-scripts";
         "--no-audit"; "--no-fund"; "--save-exact"; item.target |]
  in
  match status with
  | Unix.WEXITED 0 -> Ok ()
  | _ -> Error (Plugin.update_failed_message item (String.trim output))

let tui_plugin_registrations :
    (string, Tui_feature.tui_plugin_registration) Hashtbl.t =
  Hashtbl.create 16

(* External TUI plugins are OCaml executables speaking NDJSON
   (Tui_plugin_js): activate loads + setup, deactivate cleanup.
   JS/TS TUI entries fail load with a migration error recorded
   in tui_plugin_failed; Bun/Node is never spawned. *)
let tui_plugin_hosts : (string, Tui_plugin_js.loaded) Hashtbl.t =
  Hashtbl.create 16

(* Startup activation runs on two threads (early local load,
   then again after deferred package install): serialize the
   hook so both cannot pass the hosts check for the same id
   and spawn duplicate plugin processes. *)
let tui_plugin_load_mutex = Mutex.create ()

let tui_plugin_entry_of_id ctx id =
  List.find_map
    (fun (info : Plugin.info) ->
      if info.id = Some id then
        match info.source with
        | Plugin.Local path -> Some path
        | Plugin.Package { target; _ } ->
            let paths = Global_paths.current () in
            let dir = plugin_install_dir paths target in
            let name =
              match plugin_target_kind target with
              | `Registry name -> name
              | _ -> target
            in
            Some
              (Filename.concat
                 (Filename.concat dir "node_modules")
                 name)
        | Plugin.Builtin | Plugin.Sdk -> None
      else None)
    (plugins_of_ctx ctx)

let () =
  tui_plugin_startup_hook :=
    Some
      (fun ctx ->
        Mutex.lock tui_plugin_load_mutex;
        Fun.protect
          ~finally:(fun () -> Mutex.unlock tui_plugin_load_mutex)
          (fun () ->
            List.iter
              (fun (info : Plugin.info) ->
                match (info.id, info.state) with
                | Some id, Plugin.Active
                  when info.features.tui
                       && not (Hashtbl.mem tui_plugin_hosts id) -> (
                    let already_inactive =
                      match Hashtbl.find_opt tui_plugin_registrations id with
                      | Some reg -> not reg.Tui_feature.plugin_active
                      | None -> false
                    in
                    if not already_inactive then
                      match tui_plugin_entry_of_id ctx id with
                      | None -> ()
                      | Some entry -> (
                          match Tui_plugin_js.load entry with
                          | Ok loaded ->
                              Hashtbl.remove tui_plugin_failed id;
                              Hashtbl.replace tui_plugin_hosts id loaded;
                              let reg =
                                Tui_feature.tui_plugin_register id
                              in
                              Hashtbl.replace tui_plugin_registrations id
                                { reg with plugin_active = true }
                          | Error message ->
                              Hashtbl.replace tui_plugin_failed id message))
                | _ -> ())
              (plugins_of_ctx ctx)));
  tui_plugin_commands_hook :=
    Some
      (fun () ->
        Hashtbl.fold
          (fun _ (loaded : Tui_plugin_js.loaded) acc ->
            if not loaded.alive then acc
            else
              (* custom layer modes are reachable only while the
                 plugin holds the mode (keymap.mode.push) *)
              let mode_reachable mode =
                List.mem mode [ "base"; "global"; "modal"; "autocomplete" ]
                || List.mem mode loaded.modes
              in
              let commands =
                List.map
                  (fun (c : Tui_plugin_js.command) ->
                    if mode_reachable c.layer_mode then c
                    else { c with layer_enabled = false })
                  loaded.commands
              in
              let bindings =
                List.map
                  (fun (b : Tui_plugin_js.layer_binding) ->
                    {
                      Tui_plugin_js.key = "binding:" ^ b.binding_id;
                      id = Some b.binding_id;
                      title = None;
                      description = None;
                      group = None;
                      slash_name = None;
                      slash_aliases = [];
                      slash_arguments = false;
                      bind = None;
                      bind_disabled = false;
                      palette = false;
                      suggested = false;
                      enabled = true;
                      layer_mode = b.binding_mode;
                      layer_priority = b.binding_priority;
                      layer_enabled =
                        b.binding_enabled && mode_reachable b.binding_mode;
                      layer_target = None;
                      layer_target_active = b.binding_target_active;
                    })
                  loaded.bindings
              in
              commands @ bindings @ acc)
          tui_plugin_hosts []);
  tui_plugin_pending_dialogs_hook :=
    Some
      (fun on_dialog ->
        let presented = ref false in
        Hashtbl.iter
          (fun _ (loaded : Tui_plugin_js.loaded) ->
            if loaded.alive then
              List.iter
                (fun (seq, request) ->
                  presented := true;
                  let answer = on_dialog request in
                  Tui_plugin_js.answer_pending_dialog loaded seq answer)
                loaded.pending_dialogs)
          tui_plugin_hosts;
        !presented);
  tui_plugin_slots_hook :=
    Some
      (fun input ->
        Hashtbl.fold
          (fun _ (loaded : Tui_plugin_js.loaded) (texts, events) ->
            if loaded.alive then
              let fresh, raised =
                Tui_plugin_js.render_slots loaded input
              in
              (fresh @ texts, events @ raised)
            else (texts, events))
          tui_plugin_hosts ([], []));
  tui_plugin_panel_hook :=
    Some
      (fun () ->
        Hashtbl.fold
          (fun _ (loaded : Tui_plugin_js.loaded) acc ->
            match (acc, loaded.panel_state) with
            | Some _, _ -> acc
            | None, Some (name, presentation) ->
                Some (loaded.plugin_id, name, presentation)
            | None, None -> None)
          tui_plugin_hosts None);
  tui_plugin_panel_close_hook :=
    Some
      (fun () ->
        Hashtbl.iter
          (fun _ (loaded : Tui_plugin_js.loaded) ->
            loaded.panel_state <- None)
          tui_plugin_hosts);
  tui_plugin_dispatch_hook :=
    Some
      (fun on_dialog id input ->
        let host =
          Hashtbl.fold
            (fun _ (loaded : Tui_plugin_js.loaded) acc ->
              match acc with
              | Some _ -> acc
              | None ->
                  if
                    loaded.alive
                    && List.exists
                         (fun (c : Tui_plugin_js.command) ->
                           c.id = Some id || c.slash_name = Some id
                           || List.mem id c.slash_aliases)
                         loaded.commands
                  then Some loaded
                  else None)
            tui_plugin_hosts None
        in
        match host with
        | None -> []
        | Some loaded -> (
            match
              Tui_plugin_js.dispatch ~on_dialog loaded ~id ?input ()
            with
            | Ok toasts ->
                List.map
                  (fun (toast : Tui_plugin_js.toast) -> toast.message)
                  toasts
            | Error message -> [ message ]));
  plugin_action_hook :=
    Some
      (fun ctx command ->
        let paths = Global_paths.current () in
        if command = "dialog.plugins.check" then
          match plugin_entries_checked ctx paths with
          | Ok entries -> Ok (Some entries)
          | Error message -> Error message
        else if String.starts_with ~prefix:"dialog.plugins.update:" command
        then begin
          let target =
            String.sub command
              (String.length "dialog.plugins.update:")
              (String.length command
              - String.length "dialog.plugins.update:")
          in
          match plugin_inventory ctx paths (Some target) with
          | Error message -> Error message
          | Ok items -> (
              match
                List.find_opt
                  (fun (item : Plugin.inventory_item) -> item.outdated)
                  items
              with
              | None -> (
                  match plugin_entries_checked ctx paths with
                  | Ok entries -> Ok (Some entries)
                  | Error message -> Error message)
              | Some item -> (
                  match plugin_update_install paths item with
                  | Error message -> Error message
                  | Ok () -> (
                      match plugin_entries_checked ctx paths with
                      | Ok entries -> Ok (Some entries)
                      | Error message -> Error message)))
        end
        else if String.starts_with ~prefix:"plugins.toggle:" command then begin
          (* plugin/context.tsx activate/deactivate lifecycle *)
          let id =
            String.sub command (String.length "plugins.toggle:")
              (String.length command - String.length "plugins.toggle:")
          in
          let reg =
            match Hashtbl.find_opt tui_plugin_registrations id with
            | Some reg -> reg
            | None ->
                let reg = Tui_feature.tui_plugin_register id in
                (* builtins start active *)
                let reg =
                  if
                    List.mem id Tui_feature.builtin_tui_plugins
                    || Hashtbl.mem tui_plugin_hosts id
                  then { reg with plugin_active = true }
                  else reg
                in
                Hashtbl.replace tui_plugin_registrations id reg;
                reg
          in
          let reg, _ =
            if reg.plugin_active then
              Tui_feature.tui_plugin_deactivate reg ~cleanup:(fun () ->
                  (match Hashtbl.find_opt tui_plugin_hosts id with
                   | Some loaded ->
                       Tui_plugin_js.deactivate loaded;
                       Hashtbl.remove tui_plugin_hosts id
                   | None -> ());
                  Ok ())
            else
              Tui_feature.tui_plugin_activate reg ~setup:(fun () ->
                  match tui_plugin_entry_of_id ctx id with
                  | None -> Ok ([], [], 0)
                  | Some entry -> (
                      match Tui_plugin_js.load entry with
                      | Error message -> Error message
                      | Ok loaded ->
                          Hashtbl.replace tui_plugin_hosts id loaded;
                          Ok
                            ( List.filter_map
                                (fun (c : Tui_plugin_js.command) -> c.id)
                                loaded.commands,
                              loaded.slots,
                              List.length loaded.commands )))
          in
          Hashtbl.replace tui_plugin_registrations id reg;
          match plugin_entries_checked ctx paths with
          | Error message -> Error message
          | Ok entries ->
              Ok
                (Some
                   (List.map
                      (fun (e : Tui_feature.plugin_entry) ->
                        if e.id = Some id then
                          {
                            e with
                            status =
                              (if reg.plugin_active then "active"
                               else "inactive");
                          }
                        else e)
                      entries))
        end
        else Ok None)


let plugin_command args =
  parent_dispatch ~help:plugin_help ~command:"opencode plugin"
    ~subs:
      [
        ("list", plugin_list_help, plugin_list_command);
        ("add", plugin_add_help, plugin_add_command);
        ("check", plugin_check_help, plugin_check_command);
        ("update", plugin_update_help, plugin_update_command);
        ("remove", plugin_remove_help, plugin_remove_command);
      ]
    args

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
         | name :: extras -> (
             match Global_paths.get paths name with
             | Some value ->
                 if extras <> [] then
                   error_exit debug_paths_help
                     (unexpected_positionals extras)
                 else begin
                   print_endline value;
                   0
                 end
             | None ->
                 error_exit debug_paths_help
                   (Printf.sprintf
                      "Invalid value for argument <name>: \"%s\". Expected: \"db\" | \"home\" | \"data\" | \"config\" | \"cache\" | \"state\" | \"tmp\" | \"bin\" | \"log\" | \"repos\""
                      name)))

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
    | Ok parsed ->
        require_positionals ~help:debug_agents_help ~max:0 parsed;
        let ctx = load_context () in
        let registry = ctx.agents in
        print_endline
          (Stats_debug.debug_agents_output
             (Agent.list registry
              |> List.sort (fun (a : Agent.info) (b : Agent.info) ->
                     String.compare a.id b.id)
              |> List.map server_agent_json));
        close_context ctx;
        0

let config_entry_json = function
  | Config_load.Document { path; info } ->
      Json.Object
        ([ ("type", Json.String "document") ]
        @ (match path with
           | Some path -> [ ("path", Json.String path) ]
           | None -> [])
        @ [ ("info", Config.info_to_json info) ])
  | Config_load.Directory path ->
      Json.Object
        [ ("type", Json.String "directory"); ("path", Json.String path) ]
  | Config_load.Integration { info; _ } ->
      Json.Object
        [ ("type", Json.String "document");
          ("info", Config.info_to_json info) ]
  | Config_load.Wellknown { info; _ } ->
      Json.Object
        [ ("type", Json.String "document");
          ("info", Config.info_to_json info) ]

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
    | Ok parsed ->
        require_positionals ~help:debug_config_help ~max:0 parsed;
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
        require_positionals ~help:debug_heap_dump_help ~max:0 parsed;
        match
          (match value_of parsed "--server" with
           | Some url -> Some { Service.url; password = None }
           | None -> Service.discover ())
        with
        | None ->
            prerr_endline Stats_debug.heap_dump_no_server_error;
            1
        | Some endpoint ->
            let directory =
              Stats_debug.heap_dump_directory ~cwd:(Sys.getcwd ())
                (value_of parsed "--directory")
            in
            let base =
              let url = endpoint.Service.url in
              if String.length url > 0 && url.[String.length url - 1] = '/'
              then String.sub url 0 (String.length url - 1)
              else url
            in
            let url =
              base ^ "/api/debug/heap-dump"
              ^ (match directory with
                 | Some dir ->
                     "?directory=" ^ Credential_chain.url_encode dir
                 | None -> "")
            in
            (match
               Credential_chain.http ~meth:"POST"
                 ~headers:(Service.auth_headers endpoint) url
             with
             | Ok (404, _) ->
                 prerr_endline
                   (Stats_debug.heap_dump_unsupported_error endpoint.url);
                 1
             | Ok (status, body) when status >= 200 && status < 300 -> (
                 match Json.parse body with
                 | Ok json -> (
                     match Json.find "path" json with
                     | Some (Json.String path) ->
                         if
                           Stats_debug.heap_dump_directory_ignored ~directory
                             ~snapshot_path:path
                         then
                           prerr_endline
                             Stats_debug.heap_dump_ignored_directory_warning;
                         print_endline path;
                         0
                     | _ ->
                         prerr_endline body;
                         1)
                 | Error _ ->
                     prerr_endline body;
                     1)
             | Ok (_, body) ->
                 let message =
                   match Json.parse body with
                   | Ok json -> (
                       match Json.find "message" json with
                       | Some (Json.String message) -> message
                       | _ -> body)
                   | Error _ -> body
                 in
                 prerr_endline message;
                 1
             | Error message ->
                 prerr_endline message;
                 1))

let debug_command args =
  parent_dispatch ~help:debug_help ~command:"opencode debug"
    ~subs:
      [
        ("paths", debug_paths_help, debug_paths_command);
        ("agents", debug_agents_help, debug_agents_command);
        ("config", debug_config_help, debug_config_command);
        ("heap-dump", debug_heap_dump_help, debug_heap_dump_command);
      ]
    args

(* --- upgrade / uninstall / api / reload / pair ---
   Real execution aligned with packages/cli/src/commands/handlers/
   {upgrade,uninstall,api,reload,pair}.ts and services/updater.ts,
   server-connection.ts, service-urls.ts. Clack intro/log/outro
   rendering matches the original binary's non-TTY output. *)

let clack_intro title = Printf.printf "┌  %s\n│\n%!" title
(* The trailing rail is deferred so a following spinner can put
   its hide-cursor escape before the rail, like clack does. *)
let clack_pending_rail = ref false
let clack_flush_rail () =
  if !clack_pending_rail then begin
    clack_pending_rail := false;
    Printf.printf "│\n%!"
  end
let clack_log symbol message =
  clack_flush_rail ();
  List.iter
    (fun line -> Printf.printf "%s  %s\n" symbol line)
    (String.split_on_char '\n' message);
  clack_pending_rail := true
let clack_info message = clack_log "●" message
let clack_warn message = clack_log "▲" message
let clack_error message = clack_log "■" message
let clack_message message =
  clack_flush_rail ();
  List.iter
    (fun line -> Printf.printf "│  %s\n" line)
    (String.split_on_char '\n' message);
  clack_pending_rail := true
let clack_outro message =
  clack_flush_rail ();
  Printf.printf "└  %s\n\n%!" message
let clack_fail message =
  clack_error message;
  clack_outro "Failed";
  1

(* Clack spinner (uninstall): start hides the cursor and prints
   the rail; stop prints the final diamond line and restores
   the cursor. Non-TTY output keeps both escape sequences
   (verified against the original binary). *)
let clack_spinner_start () =
  clack_pending_rail := false;
  Printf.printf "\027[?25l│\n%!"
let clack_spinner_stop message =
  Printf.printf "◇  %s\n\027[?25h│\n%!" message

let parse_command ~help ~command ?(server_flags = true) ~value_flags
    ~bool_flags args =
  if has_help args then begin
    print_string help;
    Error 0
  end
  else if has_version args then Error (print_version ())
  else
    match parse_spec ~server_flags ~command ~value_flags ~bool_flags args with
    | Error message -> Error (error_exit help message)
    | Ok parsed -> Ok parsed

(* Run a command capturing stdout/stderr; [None] on spawn failure. *)
let run_capture ?(timeout_s = 300) argv =
  match argv with
  | [] -> None
  | prog :: _ -> (
      try
        let out_r, out_w = Unix.pipe ~cloexec:true () in
        let err_r, err_w = Unix.pipe ~cloexec:true () in
        let pid =
          Unix.create_process prog (Array.of_list argv) Unix.stdin out_w err_w
        in
        Unix.close out_w;
        Unix.close err_w;
        Unix.set_nonblock out_r;
        Unix.set_nonblock err_r;
        let out_buf = Buffer.create 4096 in
        let err_buf = Buffer.create 4096 in
        let chunk = Bytes.create 4096 in
        let deadline = Unix.gettimeofday () +. float_of_int timeout_s in
        let rec drain fds =
          match fds with
          | [] -> ()
          | _ ->
              let remaining = deadline -. Unix.gettimeofday () in
              if remaining <= 0.0 then begin
                (try Unix.kill pid Sys.sigkill with _ -> ());
                List.iter Unix.close fds
              end
              else
                let readable, _, _ = Unix.select fds [] [] (min remaining 1.0) in
                let next =
                  List.filter
                    (fun fd ->
                      if not (List.mem fd readable) then true
                      else
                        match Unix.read fd chunk 0 (Bytes.length chunk) with
                        | 0 ->
                            Unix.close fd;
                            false
                        | n ->
                            Buffer.add_subbytes
                              (if fd = out_r then out_buf else err_buf)
                              chunk 0 n;
                            true
                        | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> true)
                    fds
                in
                drain next
        in
        drain [ out_r; err_r ];
        let _, status = Unix.waitpid [] pid in
        let code =
          match status with
          | Unix.WEXITED code -> code
          | Unix.WSIGNALED signal -> 128 + signal
          | Unix.WSTOPPED signal -> 128 + signal
        in
        Some (code, Buffer.contents out_buf, Buffer.contents err_buf)
      with Unix.Unix_error _ -> None)

let realpath path =
  try Unix.realpath path with Unix.Unix_error _ -> path

let file_exists path = try Sys.file_exists path with Sys_error _ -> false

let read_file_opt path =
  try
    let ic = open_in_bin path in
    let buf = Buffer.create 1024 in
    (try
       while true do
         Buffer.add_channel buf ic 4096
       done
     with End_of_file -> ());
    close_in ic;
    Some (Buffer.contents buf)
  with Sys_error _ -> None

let contains_sub haystack needle =
  let n = String.length needle and m = String.length haystack in
  let rec go i =
    i + n <= m && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

(* updater.ts install detection: executable identity, installed
   package manifest, formula/winget paths, Volta/mise ownership. *)
type install_info = {
  executable : string;
  installed_package : string option;
  installed_formula : string option;
  installed_winget : bool;
  owner : (string * string) option; (* name, command prefix *)
  npm : string;
  npm_prefix_args : string list;
}

let install_info (paths : Global_paths.t) =
  let executable = realpath Sys.executable_name in
  let package_dir = Filename.dirname (Filename.dirname executable) in
  let installed_package =
    match read_file_opt (Filename.concat package_dir "package.json") with
    | Some text -> (
        match Json.parse text with
        | Ok json -> (
            match Json.find "name" json with
            | Some (Json.String name)
              when List.mem name
                     [ "@opencode/cli"; "@opencode-ai/cli";
                       "@opencode/cli-node"; "@opencode-ai/cli-node" ] -> (
                match Json.find "bin" json with
                | Some (Json.Object fields) ->
                    if
                      List.exists
                        (function
                          | _, Json.String bin ->
                              realpath (Filename.concat package_dir bin)
                              = executable
                          | _ -> false)
                        fields
                    then Some name
                    else None
                | _ -> None)
            | _ -> None)
        | Error _ -> None)
    | None -> None
  in
  let installed_formula =
    List.find_opt
      (fun name -> contains_sub executable ("/Cellar/" ^ name ^ "/"))
      [ "opencode"; "opencode-beta"; "opencode-v2" ]
  in
  let lower = String.lowercase_ascii executable in
  let installed_winget =
    contains_sub lower "/winget/packages/anomaly.opencode_"
  in
  let owner =
    match installed_package with
    | None -> None
    | Some _ ->
        if contains_sub executable "/tools/image/packages/" then
          Some ("Volta", "volta install ")
        else if contains_sub executable "/installs/npm-" then
          Some ("mise", "mise use -g npm:")
        else None
  in
  let npm_prefix =
    match installed_package with
    | Some package when owner = None ->
        let suffix = "/lib/node_modules/" ^ package in
        if
          String.length package_dir > String.length suffix
          && String.sub package_dir
               (String.length package_dir - String.length suffix)
               (String.length suffix)
             = suffix
        then
          Some
            (String.sub package_dir 0
               (String.length package_dir - String.length suffix))
        else None
    | _ -> None
  in
  let npm =
    match npm_prefix with
    | Some prefix ->
        let candidate = Filename.concat (Filename.concat prefix "bin") "npm" in
        if file_exists candidate then candidate else "npm"
    | None -> "npm"
  in
  ignore paths;
  {
    executable;
    installed_package;
    installed_formula;
    installed_winget;
    owner;
    npm;
    npm_prefix_args =
      (match npm_prefix with Some prefix -> [ "--prefix"; prefix ] | None -> []);
  }

let detect_method paths info =
  let curl_path =
    Filename.concat
      (Filename.concat (Filename.concat paths.Global_paths.home ".opencode") "bin")
      "opencode"
  in
  if info.executable = realpath curl_path then Some Stats_debug.Curl
  else if info.installed_formula <> None then Some Stats_debug.Brew
  else if info.installed_winget then Some Stats_debug.Winget
  else
    match info.installed_package with
    | None -> None
    | Some _ when info.owner <> None -> None
    | Some package ->
        let checks =
          [
            ( Stats_debug.Npm,
              [ info.npm; "list"; "-g"; "--depth=0" ] @ info.npm_prefix_args
              @ [ package ] );
            (Stats_debug.Pnpm, [ "pnpm"; "list"; "-g"; "--depth=0"; package ]);
            (Stats_debug.Bun, [ "bun"; "pm"; "ls"; "-g" ]);
            (Stats_debug.Yarn, [ "yarn"; "global"; "list" ]);
            (Stats_debug.Vp, [ "vp"; "list"; "-g"; "--json"; package ]);
          ]
        in
        let parts =
          String.split_on_char '/' (String.lowercase_ascii info.executable)
          |> List.map (fun part ->
                 if String.length part > 0 && part.[0] = '.' then
                   String.sub part 1 (String.length part - 1)
                 else part)
        in
        let checks =
          List.stable_sort
            (fun (a, _) (b, _) ->
              compare
                (List.mem (Stats_debug.method_name b) parts)
                (List.mem (Stats_debug.method_name a) parts))
            checks
        in
        List.find_map
          (fun (method_, command) ->
            match run_capture ~timeout_s:30 command with
            | Some (_, stdout, _) ->
                let found =
                  if method_ = Stats_debug.Vp then
                    match Json.parse stdout with
                    | Ok (Json.Array items) ->
                        List.exists
                          (fun item ->
                            Json.find "name" item = Some (Json.String package))
                          items
                    | _ -> false
                  else contains_sub stdout package
                in
                if found then Some method_ else None
            | None -> None)
          checks

(* HTTP via Http_engine (sqrequest, curl fallback): status, body.
   Headers never carry secrets in argv beyond the service password
   the original also sends as a header; body goes through stdin. *)
let http_request ~method_ ~url ~headers ~body =
  let curl_argv _config =
    let header_args =
      List.concat_map (fun (name, value) -> [ "-H"; name ^ ": " ^ value ]) headers
    in
    let header_args =
      match body with
      | Some body ->
          header_args
          @ [ "-H"; "content-length: " ^ string_of_int (String.length body);
              "-H"; "expect:" ]
      | None -> header_args @ bodyless_length_args method_
    in
    [ "curl"; "-sS"; "-i"; "--max-time"; "30"; "-X"; method_ ] @ header_args
    @ (match body with Some _ -> [ "--data-binary"; "@-" ] | None -> [])
    @ [ url ]
  in
  try
    match
      Http_engine.request ~method_ ~url ~headers ~body ~redirects:0
        ~curl_argv
        ~deadline:(Unix.gettimeofday () +. 30.0)
        ()
    with
    | Error _ -> None
    | Ok collected ->
        let raw = collected.raw in
        let status = collected.status in
    match status with
    | Unix.WEXITED 0 -> (
        (* Skip intermediate header blocks (proxy CONNECT, 1xx). *)
        let rec parse raw =
          match String.index_opt raw '\n' with
          | None -> None
          | Some line_end -> (
              let line = String.trim (String.sub raw 0 line_end) in
              match String.split_on_char ' ' line with
              | _version :: code :: rest -> (
                  match int_of_string_opt code with
                  | Some status -> (
                      let header_end =
                        let rec find i =
                          if i + 4 <= String.length raw
                             && String.sub raw i 4 = "\r\n\r\n" then Some (i + 4)
                          else if i + 2 <= String.length raw
                                  && String.sub raw i 2 = "\n\n" then
                            Some (i + 2)
                          else if i < String.length raw then find (i + 1)
                          else None
                        in
                        find 0
                      in
                      match header_end with
                      | Some start ->
                          let body =
                            String.sub raw start (String.length raw - start)
                          in
                          if
                            (status >= 100 && status < 200)
                            || contains_sub line "Connection established"
                          then parse body
                          else
                            Some
                              ( status,
                                String.concat " " rest,
                                body )
                      | None -> Some (status, String.concat " " rest, ""))
                  | None -> None)
              | _ -> None)
        in
        parse raw)
    | _ -> None
  with Unix.Unix_error _ -> None

let endpoint_headers (endpoint : Service.endpoint) =
  Service.auth_headers endpoint

let resolve_endpoint parsed =
  let paths = Global_paths.current () in
  match
    Service.resolve_connection ?server:(value_of parsed "--server")
      ~standalone:(has_bool parsed "--standalone") ~mismatch:`Ignore
      ~version
      ~standalone_command:[ Sys.executable_name; "serve" ]
      ~command:[ Sys.executable_name; "serve"; "--service" ]
      paths ()
  with
  | Ok connection -> Ok (Service.connection_endpoint connection)
  | Error message -> Error message

let release_info method_ info =
  let brew_core =
    method_ = Stats_debug.Brew && info.installed_formula = Some "opencode"
  in
  let url =
    Stats_debug.release_url ~channel:app_channel ~artifact:"cli"
      ~method_:(Some method_) ~current:version ~brew_core
  in
  match http_request ~method_:"GET" ~url ~headers:[] ~body:None with
  | None ->
      Error
        {
          Stats_debug.title = "Could not check for OpenCode updates";
          detail = "The update service could not be reached.";
          command = None;
          retry = "Check your network, then run opencode upgrade again.";
        }
  | Some (status, _, _) when status < 200 || status >= 300 ->
      Error
        {
          Stats_debug.title = "Could not check for OpenCode updates";
          detail =
            Printf.sprintf "The update service returned HTTP %d." status;
          command = None;
          retry = "Try again in a few minutes.";
        }
  | Some (_, _, body) -> (
      match Json.parse body with
      | Ok json ->
          let version_field =
            if brew_core then
              match Json.find "versions" json with
              | Some versions -> Json.find "stable" versions
              | None -> None
            else Json.find "version" json
          in
          let package_field =
            if brew_core then Some (Json.String "opencode")
            else
              match Json.find "metadata" json with
              | Some metadata -> Json.find "package" metadata
              | None -> None
          in
          (match (version_field, package_field) with
           | Some (Json.String version), Some (Json.String package) ->
               Ok (package, version)
           | _ ->
               Error
                 {
                   Stats_debug.title =
                     "Could not read the OpenCode update information";
                   detail =
                     "The update service returned incomplete release information.";
                   command = None;
                   retry = "Try again in a few minutes.";
                 })
      | Error _ ->
          Error
            {
              Stats_debug.title =
                "Could not read the OpenCode update information";
              detail = "The update service returned invalid release information.";
              command = None;
              retry = "Try again in a few minutes.";
            })

let upgrade_command args =
  match
    parse_command ~help:upgrade_help ~command:"opencode upgrade"
      ~server_flags:false
      ~value_flags:[ ("--method", "--method"); ("-m", "--method") ]
      ~bool_flags:[] args
  with
  | Error code -> code
  | Ok parsed -> (
      match value_of parsed "--method" with
      | Some value when Stats_debug.method_of_string value = None ->
          error_exit upgrade_help
            (Printf.sprintf
               "Invalid value for flag --method: %S. Expected: \"curl\" | \"npm\" | \"pnpm\" | \"bun\" | \"yarn\" | \"vp\" | \"brew\" | \"winget\""
               value)
      | _ ->
          require_positionals ~help:upgrade_help ~max:1 parsed;
          clack_intro "Upgrade";
          let paths = Global_paths.current () in
          let info = install_info paths in
          let requested =
            Option.bind (value_of parsed "--method")
              Stats_debug.method_of_string
          in
          let target = List.nth_opt parsed.positionals 0 in
          match
            match requested with
            | Some _ -> requested
            | None -> detect_method paths info
          with
          | None -> (
              match info.owner with
              | Some (owner_name, owner_command) -> (
                  match release_info Stats_debug.Npm info with
                  | Error error ->
                      clack_fail
                        (Stats_debug.format_upgrade_error ~width:80 error)
                  | Ok (package, latest) ->
                      let version =
                        match target with
                        | Some target -> Stats_debug.normalize_version target
                        | None -> latest
                      in
                      let error =
                        Stats_debug.managed_error ~owner_name ~owner_command
                          ~target:(package ^ "@" ^ version)
                      in
                      clack_fail
                        (Stats_debug.format_upgrade_error ~width:80 error))
              | None ->
                  clack_fail Stats_debug.could_not_detect_method_error)
          | Some method_ ->
              clack_info
                ("Using method: " ^ Stats_debug.method_name method_);
              let latest =
                match target with
                | Some target -> Ok target
                | None -> (
                    match release_info method_ info with
                    | Ok (_, latest) -> Ok latest
                    | Error error -> Error error)
              in
              (match latest with
               | Error error ->
                   clack_fail
                     (Stats_debug.format_upgrade_error ~width:80 error)
               | Ok target ->
                   let target_version = Stats_debug.normalize_version target in
                   if target_version = version then begin
                     clack_warn
                       (Printf.sprintf
                          "OpenCode upgrade skipped: %s is already installed"
                          target_version);
                     clack_outro "Done";
                     0
                   end
                   else if
                     Stats_debug.parse_release_version target = None
                   then clack_fail ("Invalid version: " ^ target)
                   else begin
                     clack_info
                       (Printf.sprintf "From %s → %s" version target_version);
                     let package =
                       match method_ with
                       | Stats_debug.Winget -> Ok Stats_debug.winget_package
                       | Stats_debug.Brew
                         when info.installed_formula = Some "opencode" ->
                           Ok "opencode"
                       | _ -> (
                           match release_info method_ info with
                           | Ok (package, _) -> Ok package
                           | Error error -> Error error)
                     in
                     match package with
                     | Error error ->
                         clack_log "◇" "Upgrade failed";
                         clack_fail
                           (Stats_debug.format_upgrade_error ~width:80 error)
                     | Ok package -> (
                         match
                           Stats_debug.upgrade_migration_error ~method_
                             ~package ~version:target_version
                             ~installed_package:info.installed_package
                         with
                         | Some message -> clack_fail message
                         | None ->
                             let cache_dir =
                               Filename.concat paths.Global_paths.cache
                                 ("update-" ^ string_of_int (Unix.getpid ()))
                             in
                             (try Unix.mkdir cache_dir 0o755 with _ -> ());
                             let installer =
                               Filename.concat cache_dir "install"
                             in
                             let commands =
                               Stats_debug.upgrade_commands ~method_
                                 ~version:target_version ~package
                                 ~installed_package:info.installed_package
                                 ~artifact:"cli" ~npm:info.npm
                                 ~npm_prefix_args:info.npm_prefix_args
                                 ~bash:"bash" ~installer ~cache_dir
                             in
                             clack_log "◇" "Upgrading...";
                             let rec run = function
                               | [] -> Ok ()
                               | (command : Stats_debug.upgrade_command)
                                 :: rest -> (
                                   match
                                     run_capture ~timeout_s:300
                                       command.command
                                   with
                                   | Some (0, _, _) -> run rest
                                   | Some (code, stdout, stderr) ->
                                       Error
                                         {
                                           Stats_debug.title =
                                             Option.value command.title
                                               ~default:
                                                 (Stats_debug.install_name
                                                    method_
                                                 ^ " could not install OpenCode");
                                           detail =
                                             Stats_debug.result_detail ~code
                                               ~stdout ~stderr;
                                           command =
                                             Some
                                               (String.concat " "
                                                  command.display_command);
                                           retry =
                                             Option.value command.retry
                                               ~default:
                                                 "Fix the issue above, then run opencode upgrade again.";
                                         }
                                   | None ->
                                       Error
                                         {
                                           Stats_debug.title =
                                             Option.value command.title
                                               ~default:
                                                 (Stats_debug.install_name
                                                    method_
                                                 ^ " could not install OpenCode");
                                           detail =
                                             "Failed to update with "
                                             ^ Stats_debug.method_name method_;
                                           command =
                                             Some
                                               (String.concat " "
                                                  command.display_command);
                                           retry =
                                             Option.value command.retry
                                               ~default:
                                                 "Fix the issue above, then run opencode upgrade again.";
                                         })
                             in
                             (match run commands with
                              | Ok () ->
                                  clack_log "◇" "Upgrade complete";
                                  clack_outro "Done";
                                  0
                              | Error error ->
                                  clack_log "◇" "Upgrade failed";
                                  clack_fail
                                    (Stats_debug.format_upgrade_error
                                       ~width:80 error)))
                   end))

let remove_tree path =
  let rec go path =
    match Unix.lstat path with
    | { Unix.st_kind = Unix.S_DIR; _ } ->
        Array.iter
          (fun name -> go (Filename.concat path name))
          (Sys.readdir path);
        Unix.rmdir path
    | _ -> Unix.unlink path
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()
  in
  go path

let uninstall_command args =
  match
    parse_command ~help:uninstall_help ~command:"opencode uninstall"
      ~server_flags:false ~value_flags:[]
      ~bool_flags:[ "--dry-run"; "--force"; "-f" ] args
  with
  | Error code -> code
  | Ok parsed ->
      require_positionals ~help:uninstall_help ~max:0 parsed;
      clack_intro "Uninstall OpenCode";
      let paths = Global_paths.current () in
      let info = install_info paths in
      let method_ = detect_method paths info in
      let removal =
        Option.bind method_ (fun method_ ->
            Stats_debug.removal_command ~npm:info.npm
              ~npm_prefix_args:info.npm_prefix_args
              ~package:info.installed_package method_)
      in
      let services =
        if file_exists paths.Global_paths.state then
          Sys.readdir paths.Global_paths.state |> Array.to_list
          |> List.filter Stats_debug.is_service_registration
        else []
      in
      let shell_files =
        if method_ <> Some Stats_debug.Curl then []
        else
          let bin = Filename.dirname info.executable in
          let others =
            try
              Sys.readdir bin |> Array.to_list
              |> List.exists (fun name -> name <> Filename.basename info.executable)
            with Sys_error _ -> false
          in
          if others then []
          else
            let shell =
              match Sys.getenv_opt "SHELL" with
              | Some shell -> Filename.basename shell
              | None -> "bash"
            in
            Stats_debug.shell_config_candidates
              ~home:paths.Global_paths.home
              ~xdg_config:
                (match Sys.getenv_opt "XDG_CONFIG_HOME" with
                 | Some value when value <> "" -> value
                 | _ -> Filename.concat paths.Global_paths.home ".config")
              ~zdotdir:
                (match Sys.getenv_opt "ZDOTDIR" with
                 | Some value when value <> "" -> value
                 | _ -> paths.Global_paths.home)
              ~shell
            |> List.filter (fun file ->
                   match read_file_opt file with
                   | Some content ->
                       Stats_debug.clean_shell_config content <> content
                   | None -> false)
      in
      clack_info
        ("Installation method: "
        ^ match method_ with
          | Some method_ -> Stats_debug.method_name method_
          | None -> "unknown");
      clack_message
        "The following global files will be removed (shared by OpenCode versions and channels):";
      if file_exists paths.Global_paths.cache then
        clack_info ("  Cache: " ^ paths.Global_paths.cache);
      List.iter
        (fun name ->
          clack_info
            ("  Stop background service and persistent terminals: "
            ^ Filename.concat paths.Global_paths.state name))
        services;
      List.iter (fun file -> clack_info ("  Shell PATH: " ^ file)) shell_files;
      (match removal with
       | Some command -> clack_info ("  Package: " ^ String.concat " " command)
       | None -> ());
      if method_ = Some Stats_debug.Curl then
        clack_info ("  Binary (manual removal): " ^ info.executable);
      if method_ = None then
        clack_warn
          "Could not detect the installation method. Remove the installation manually after cleanup.";
      if has_bool parsed "--dry-run" then begin
        clack_warn "Dry run - no changes made";
        clack_outro "Done";
        0
      end
      else
        let confirmed =
          if has_bool parsed "--force" || has_bool parsed "-f" then Ok true
          else if not (Unix.isatty Unix.stdin && Unix.isatty Unix.stdout) then
            Error Stats_debug.uninstall_noninteractive_error
          else begin
            Printf.printf "◆  %s (y/N) %!"
              Stats_debug.uninstall_confirm_message;
            match read_line () with
            | answer ->
                Ok
                  (List.mem
                     (String.lowercase_ascii (String.trim answer))
                     [ "y"; "yes" ])
            | exception End_of_file -> Ok false
          end
        in
        (match confirmed with
         | Error message -> clack_fail message
         | Ok false ->
             clack_outro "Cancelled";
             0
         | Ok true ->
             let errors = ref [] in
             if services <> [] then begin
               clack_spinner_start ();
               List.iter
                 (fun name ->
                   ignore
                     (Service.stop
                        ~file:(Filename.concat paths.Global_paths.state name)
                        ()))
                 services;
               clack_spinner_stop "Background services stopped"
             end;
             clack_spinner_start ();
             (try
                remove_tree paths.Global_paths.cache;
                clack_spinner_stop "Removed Cache"
              with Unix.Unix_error (error, _, _) ->
                clack_spinner_stop "Failed to remove Cache";
                errors :=
                  ("Cache: " ^ Unix.error_message error) :: !errors);
             List.iter
               (fun file ->
                 match read_file_opt file with
                 | Some content -> (
                     try
                       let oc = open_out_bin file in
                       output_string oc
                         (Stats_debug.clean_shell_config content);
                       close_out oc
                     with Sys_error message ->
                       errors :=
                         Printf.sprintf "Shell config %s: %s" file message
                         :: !errors)
                 | None -> ())
               shell_files;
             (match removal with
              | Some command ->
                  clack_spinner_start ();
                  (match run_capture ~timeout_s:300 command with
                   | Some (0, _, _) -> clack_spinner_stop "Package removed"
                   | Some (code, stdout, stderr) ->
                       clack_spinner_stop
                         "Package manager uninstall failed";
                       errors :=
                         Stats_debug.result_detail ~code ~stdout ~stderr
                         :: !errors;
                       clack_warn
                         ("Run manually: " ^ String.concat " " command)
                   | None ->
                       clack_spinner_stop
                         "Package manager uninstall failed";
                       errors :=
                         ("Failed to run " ^ String.concat " " command)
                         :: !errors;
                       clack_warn
                         ("Run manually: " ^ String.concat " " command))
              | None -> ());
             if method_ = Some Stats_debug.Curl then
               List.iter clack_info
                 (Stats_debug.uninstall_binary_removal_lines info.executable);
             match List.rev !errors with
             | [] ->
                 clack_outro "Done";
                 0
             | errors -> clack_fail (String.concat "\n" errors))

(* Streaming variant of http_request for `api`: writes each chunk to
   stdout as it arrives (handlers/api.ts writeBody), so streaming
   responses such as /api/event show up before they end; stops when
   stdout closes. Returns (status, status_text) or None when the
   server cannot be reached. No overall timeout, like fetch. *)
let http_stream ~method_ ~url ~headers ~body =
  let curl_argv _config =
    let header_args =
      List.concat_map (fun (name, value) -> [ "-H"; name ^ ": " ^ value ]) headers
    in
    let header_args =
      match body with
      | Some body ->
          header_args
          @ [ "-H"; "content-length: " ^ string_of_int (String.length body);
              "-H"; "expect:" ]
      | None -> header_args @ bodyless_length_args method_
    in
    [ "curl"; "-sS"; "-i"; "-N"; "-X"; method_ ] @ header_args
    @ (match body with Some _ -> [ "--data-binary"; "@-" ] | None -> [])
    @ [ url ]
  in
  try
    let spawned =
      match
        Http_engine.spawn ~method_ ~url ~headers ~body ~redirects:0
          ~curl_argv ()
      with
      | Ok spawned -> spawned
      | Error message ->
          raise (Unix.Unix_error (Unix.ENOENT, "create_process", message))
    in
    let pid = spawned.pid in
    let stdout_r = spawned.out in
    let writer = spawned.writer in
    let chunk = Bytes.create 16384 in
    let pending = Buffer.create 4096 in
    let status = ref None in
    let last = ref None in
    let output_closed = ref false in
    let write_out text =
      if text <> "" && not !output_closed then
        try
          let rec write_all offset =
            if offset < String.length text then
              let written =
                Unix.write_substring Unix.stdout text offset
                  (String.length text - offset)
              in
              write_all (offset + written)
          in
          write_all 0;
          last := Some text.[String.length text - 1]
        with Unix.Unix_error (Unix.EPIPE, _, _) ->
          output_closed := true;
          (try Unix.kill pid Sys.sigterm with _ -> ())
    in
    (* Consume header blocks (skipping proxy CONNECT and 1xx) from
       [pending]; once the final block is consumed, flush the rest. *)
    let rec consume_headers () =
      let raw = Buffer.contents pending in
      let header_end =
        let rec find i =
          if i + 4 <= String.length raw && String.sub raw i 4 = "\r\n\r\n"
          then Some (i + 4)
          else if i + 2 <= String.length raw && String.sub raw i 2 = "\n\n"
          then Some (i + 2)
          else if i < String.length raw then find (i + 1)
          else None
        in
        find 0
      in
      match header_end with
      | None -> ()
      | Some start -> (
          let line =
            match String.index_opt raw '\n' with
            | Some line_end -> String.trim (String.sub raw 0 line_end)
            | None -> String.trim raw
          in
          match String.split_on_char ' ' line with
          | _version :: code :: rest -> (
              match int_of_string_opt code with
              | Some code ->
                  Buffer.clear pending;
                  Buffer.add_string pending
                    (String.sub raw start (String.length raw - start));
                  if
                    (code >= 100 && code < 200)
                    || contains_sub line "Connection established"
                  then consume_headers ()
                  else begin
                    status := Some (code, String.concat " " rest);
                    write_out (Buffer.contents pending);
                    Buffer.clear pending
                  end
              | None -> ())
          | _ -> ())
    in
    let rec loop () =
      match Unix.read stdout_r chunk 0 (Bytes.length chunk) with
      | 0 -> ()
      | n ->
          if !status = None then begin
            Buffer.add_subbytes pending chunk 0 n;
            consume_headers ()
          end
          else write_out (Bytes.sub_string chunk 0 n);
          if not !output_closed then loop ()
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
    in
    Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
    loop ();
    Thread.join writer;
    Unix.close spawned.err_fd;
    Unix.close stdout_r;
    let _, process_status = Unix.waitpid [] pid in
    match (!status, process_status) with
    | Some (code, text), _ ->
        (match !last with
         | Some last when last <> '\n' && not !output_closed ->
             write_out "\n"
         | _ -> ());
        Some (code, text)
    | None, _ -> None
  with Unix.Unix_error _ -> None

let url_hostname url =
  match Service.parse_http_url url with
  | Some (host, _, _) -> Some host
  | None -> None

(* services/service-urls.ts isLoopback *)
let is_loopback hostname =
  let normalized =
    if String.length hostname > 0
       && hostname.[String.length hostname - 1] = '.'
    then String.sub hostname 0 (String.length hostname - 1)
    else hostname
  in
  normalized = "localhost"
  || (String.length normalized > 10
      && String.sub normalized (String.length normalized - 10) 10
         = ".localhost")
  || normalized = "::1" || normalized = "[::1]"
  || (String.length normalized > 4
      && String.sub normalized 0 4 = "127."
      && String.for_all
           (fun c -> (c >= '0' && c <= '9') || c = '.')
           normalized)

(* services/remote-tunnel.ts hostname: the OpenTunnel identity is
   persisted under the XDG data directory once the certificate is
   ready, so this is None until then. *)
let tunnel_hostname paths route =
  let file =
    Filename.concat
      (Filename.concat
         (Filename.concat (Filename.dirname paths.Global_paths.data)
            "opentunnel")
         "default")
      "tunnel.json"
  in
  match read_file_opt file with
  | None -> None
  | Some contents -> (
      match Json.parse contents with
      | Ok json -> (
          match Json.find "hostname" json with
          | Some (Json.String hostname) -> Some (route ^ "." ^ hostname)
          | _ -> None)
      | Error _ -> None)

let api_methods =
  [ "delete"; "get"; "head"; "options"; "patch"; "post"; "put" ]

let percent_encode value =
  let buf = Buffer.create (String.length value) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' ->
          Buffer.add_char buf c
      | c -> Printf.bprintf buf "%%%02X" (Char.code c))
    value;
  Buffer.contents buf

(* ServerConnection.resolve failure shape (services/server-connection.ts
   connectError + Cause.pretty), shared by api/reload handlers;
   chunk/definition frames differ per handler file. *)
let server_connection_error ?(handler_frames = true) ~handler ~chunk
    ~resolve_at ~definition_at message =
  let frames =
    Printf.sprintf
      "\n    at cli.server-connection.resolve (/$bunfs/root/%s:%s)\n    at cli.server-connection.resolve (definition) (/$bunfs/root/chunk-11a2388v.js:2:471)"
      chunk resolve_at
    ^
    if handler_frames then
      Printf.sprintf
        "\n    at cli.%s (/$bunfs/root/chunk-q3t3fa98.js:7:24446)\n    at cli.%s (definition) (/$bunfs/root/%s:%s)"
        handler handler chunk definition_at
    else ""
  in
  if message = "--server and --standalone cannot be combined" then
    Handler_pretty
      ( Fail,
        "Error: " ^ message
        ^ "\n    at <anonymous> (/$bunfs/root/chunk-11a2388v.js:2:651)"
        ^ frames )
  else if String.starts_with ~prefix:"Could not reach server at " message then
    let detail =
      "ECONNREFUSED: Unable to connect. Is the computer able to access the url?"
    in
    Handler_pretty
      ( Fail,
        "Error: "
        ^ (if
             String.length message >= String.length detail
             && String.sub message
                  (String.length message - String.length detail)
                  (String.length detail)
                = detail
           then message
           else message ^ ": " ^ detail)
        ^ frames
        ^ " {\n  [cause]: ClientError: Transport: " ^ detail
        ^ "\n      at <anonymous> (/$bunfs/root/chunk-yskkk1tv.js:2:1067)\n      at async <anonymous> (/$bunfs/root/chunk-yskkk1tv.js:2:1315) {\n    [cause]: TypeError: "
        ^ detail
        ^ "\n        at async <anonymous> (/$bunfs/root/chunk-yskkk1tv.js:2:1031)\n        at async <anonymous> (/$bunfs/root/chunk-yskkk1tv.js:2:1315)\n  }\n}" )
  else
    (* health/unauthorized/version classes (401 included): the
       resolve message carries the client reason after the colon
       and the encoded cause after \x00 (service.ml). *)
    let headline, cause =
      match String.index_opt message '\x00' with
      | Some i ->
          ( String.sub message 0 i,
            Some
              (String.sub message (i + 1)
                 (String.length message - i - 1)) )
      | None -> (message, None)
    in
    let cause_text =
      match cause with
      | Some encoded -> (
          match String.split_on_char '\x01' encoded with
          | [ text; status ] ->
              (* UnexpectedStatus *)
              "ClientError: "
              ^ String.sub text 13 (String.length text - 13)
              ^ "\n      at <anonymous> \
                 (/$bunfs/root/chunk-yskkk1tv.js:2:1215) {\n    \
                 [cause]: Error: {\"status\":" ^ status ^ "}\n  }"
          | _ ->
              if encoded = "ClientError: UnsupportedContentType" then
                encoded
                ^ "\n      at v \
                   (/$bunfs/root/chunk-yskkk1tv.js:13:41698)\n      \
                   at async <anonymous> \
                   (/$bunfs/root/chunk-yskkk1tv.js:2:1164)"
              else
                encoded
                ^ "\n      at k \
                   (/$bunfs/root/chunk-yskkk1tv.js:13:41998)\n      \
                   at <anonymous> \
                   (/$bunfs/root/chunk-yskkk1tv.js:2:1156)")
      | None ->
          let reason =
            match String.index_opt headline ':' with
            | Some i when String.starts_with ~prefix:"Server at " headline
              ->
                String.sub headline (i + 1)
                  (String.length headline - i - 1)
                |> String.trim
            | _ -> headline
          in
          "ClientError: " ^ reason
          ^ "\n      at <anonymous> \
             (/$bunfs/root/chunk-yskkk1tv.js:2:1067)\n      at async \
             <anonymous> (/$bunfs/root/chunk-yskkk1tv.js:2:1315)"
    in
    Handler_pretty
      (Fail, "Error: " ^ headline ^ frames ^ " {\n  [cause]: " ^ cause_text ^ "\n}")

let api_command args =
  match
    parse_command ~help:api_help ~command:"opencode api"
      ~value_flags:
        [
          ("--data", "--data"); ("-d", "--data"); ("--header", "--header");
          ("-H", "--header"); ("--param", "--param");
        ]
      ~bool_flags:[] args
  with
  | Error code -> code
  | Ok parsed -> (
      match parsed.positionals with
      | [] -> error_exit api_help "Missing required argument: operation | method path"
      | _ -> (
          require_positionals ~help:api_help ~max:2 parsed;
          (* handlers/api.ts: header shape and the operation/method
             shape are handler failures (Effect.fail + stack). *)
          List.iter
            (fun (name, value) ->
              if name = "--header" then
                match String.index_opt value ':' with
                | Some i when i >= 1 -> ()
                | _ ->
                    raise
                      (handler_fail
                         ("Invalid header, expected name:value: " ^ value)
                         [ "at <anonymous> \
                            (/$bunfs/root/chunk-x7nj3rpb.js:2:1246)";
                           "at cli.api \
                            (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
                           "at cli.api (definition) \
                            (/$bunfs/root/chunk-x7nj3rpb.js:2:1026)" ]))
            parsed.values;
          (match parsed.positionals with
           | [ _ ] -> ()
           | [ method_; path ]
             when List.mem (String.lowercase_ascii method_) api_methods
                  && String.length path > 0 && path.[0] = '/' -> ()
           | _ ->
               raise
                 (handler_fail
                    "Expected an operation name or an HTTP method and path"
                    [ "at y (/$bunfs/root/chunk-x7nj3rpb.js:2:2410)";
                      "at <anonymous> \
                       (/$bunfs/root/chunk-x7nj3rpb.js:2:1130)";
                      "at cli.api \
                       (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
                      "at cli.api (definition) \
                       (/$bunfs/root/chunk-x7nj3rpb.js:2:1026)" ]));
          match resolve_endpoint parsed with
          | Error message ->
              raise
                (server_connection_error ~handler:"api"
                   ~chunk:"chunk-x7nj3rpb.js" ~resolve_at:"2:1066"
                   ~definition_at:"2:1026" message)
          | Ok endpoint ->
              let params =
                parsed.values
                |> List.filter_map (fun (name, value) ->
                       if name <> "--param" then None
                       else
                         match String.index_opt value '=' with
                         | Some i ->
                             Some
                               ( String.sub value 0 i,
                                 String.sub value (i + 1)
                                   (String.length value - i - 1) )
                         | None -> Some (value, ""))
              in
              let request =
                match parsed.positionals with
                | [ method_; path ]
                  when List.mem (String.lowercase_ascii method_) api_methods
                       && String.length path > 0 && path.[0] = '/' ->
                    Ok (String.uppercase_ascii method_, path)
                | [ operation ] -> (
                    match
                      http_request ~method_:"GET"
                        ~url:(endpoint.Service.url ^ "/openapi.json")
                        ~headers:(endpoint_headers endpoint) ~body:None
                    with
                    | Some (status, _, _) when status < 200 || status >= 300 ->
                        Error
                          (Printf.sprintf
                             "Failed to load OpenAPI document: HTTP %d" status)
                    | Some (_, _, body) -> (
                        match Json.parse body with
                        | Ok json -> (
                            let found = ref None in
                            (match Json.find "paths" json with
                             | Some (Json.Object paths) ->
                                 List.iter
                                   (fun (path, operations) ->
                                     match operations with
                                     | Json.Object operations ->
                                         List.iter
                                           (fun (method_, op) ->
                                             if
                                               !found = None
                                               && List.mem method_ api_methods
                                               && Json.find "operationId" op
                                                  = Some (Json.String operation)
                                             then
                                               found :=
                                                 Some
                                                   ( String.uppercase_ascii
                                                       method_,
                                                     path ))
                                           operations
                                     | _ -> ())
                                   paths
                             | _ -> ());
                            match !found with
                            | None ->
                                Error ("Operation not found: " ^ operation)
                            | Some (method_, path) ->
                                let used = ref [] in
                                let missing = ref None in
                                let buf = Buffer.create (String.length path) in
                                let rec go i =
                                  if i < String.length path then
                                    if path.[i] = '{' then
                                      match String.index_from_opt path i '}' with
                                      | Some j ->
                                          let name =
                                            String.sub path (i + 1)
                                              (j - i - 1)
                                          in
                                          (match List.assoc_opt name params with
                                           | Some value ->
                                               used := name :: !used;
                                               Buffer.add_string buf
                                                 (percent_encode value)
                                           | None -> missing := Some name);
                                          go (j + 1)
                                      | None ->
                                          Buffer.add_char buf path.[i];
                                          go (i + 1)
                                    else begin
                                      Buffer.add_char buf path.[i];
                                      go (i + 1)
                                    end
                                in
                                go 0;
                                (match !missing with
                                 | Some name ->
                                     Error ("Missing path parameter: " ^ name)
                                 | None ->
                                     let query =
                                       params
                                       |> List.filter (fun (name, _) ->
                                              not (List.mem name !used))
                                       |> List.map (fun (name, value) ->
                                              percent_encode name ^ "="
                                              ^ percent_encode value)
                                       |> String.concat "&"
                                     in
                                     Ok
                                       ( method_,
                                         Buffer.contents buf
                                         ^ if query = "" then ""
                                           else "?" ^ query )))
                        | Error e ->
                            Error (Json.syntax_error_string body e))
                    | None ->
                        Error
                          ("Could not reach server at " ^ endpoint.Service.url))
                | _ ->
                    Error
                      "Expected an operation name or an HTTP method and path"
              in
              (match request with
               | Error message ->
                   (* handlers/api.ts runs the request in
                      Effect.tryPromise: failures surface as
                      UnknownError with the original as [cause]. *)
                   let cause_frames =
                     if String.starts_with ~prefix:"Operation not found: " message
                     then
                       [ "at g (/$bunfs/root/chunk-x7nj3rpb.js:2:2172)";
                         "at <anonymous> (/$bunfs/root/chunk-x7nj3rpb.js:2:2645)" ]
                     else if
                       String.starts_with ~prefix:"Missing path parameter: "
                         message
                     then
                       [ "at <anonymous> (/$bunfs/root/chunk-x7nj3rpb.js:2:2775)";
                         "at replaceAll (unknown)";
                         "at O (/$bunfs/root/chunk-x7nj3rpb.js:2:2715)";
                         "at g (/$bunfs/root/chunk-x7nj3rpb.js:2:2154)";
                         "at <anonymous> (/$bunfs/root/chunk-x7nj3rpb.js:2:2645)" ]
                     else if
                       String.starts_with
                         ~prefix:"Failed to load OpenAPI document: HTTP "
                         message
                     then
                       [ "at <anonymous> (/$bunfs/root/chunk-x7nj3rpb.js:2:2583)" ]
                     else if
                       String.starts_with ~prefix:"SyntaxError: " message
                     then
                       [ "at <parse> (:0)"; "at json (unknown)";
                         "at <anonymous> (/$bunfs/root/chunk-x7nj3rpb.js:2:2658)" ]
                     else if
                       String.starts_with ~prefix:"Could not reach server at "
                         message
                     then
                       [ "at async <anonymous> (/$bunfs/root/chunk-x7nj3rpb.js:2:2540)" ]
                     else
                       [ "at <anonymous> (/$bunfs/root/chunk-x7nj3rpb.js:2:2645)" ]
                   in
                   let cause_head =
                     if String.starts_with ~prefix:"SyntaxError: " message
                     then message
                     else if
                       String.starts_with ~prefix:"Could not reach server at "
                         message
                     then
                       "TypeError: ECONNREFUSED: Unable to connect. Is the computer able to access the url?"
                     else "Error: " ^ message
                   in
                   raise
                     (Handler_pretty
                        ( Fail,
                          "UnknownError: An error occurred in Effect.tryPromise\n"
                          ^ "    at <anonymous> (/$bunfs/root/chunk-ezvg65an.js:24:6451)\n"
                          ^ "    at cli.api (/$bunfs/root/chunk-q3t3fa98.js:7:24446)\n"
                          ^ "    at cli.api (definition) (/$bunfs/root/chunk-x7nj3rpb.js:2:1026) {\n"
                          ^ "  [cause]: " ^ cause_head ^ "\n"
                          ^ String.concat "\n"
                              (List.map (fun f -> "      " ^ f) cause_frames)
                          ^ "\n}" ))
               | Ok (method_, path) ->
                   let headers = ref (endpoint_headers endpoint) in
                   let invalid = ref None in
                   List.iter
                     (fun (name, value) ->
                       if name = "--header" then
                         match String.index_opt value ':' with
                         | Some i when i >= 1 ->
                             headers :=
                               ( String.trim (String.sub value 0 i),
                                 String.trim
                                   (String.sub value (i + 1)
                                      (String.length value - i - 1)) )
                               :: List.remove_assoc
                                    (String.trim (String.sub value 0 i))
                                    !headers
                         | _ ->
                             invalid :=
                               Some
                                 ("Invalid header, expected name:value: "
                                 ^ value))
                     parsed.values;
                   (match !invalid with
                    | Some message ->
                        Printf.eprintf "Error: %s\n%!" message;
                        1
                    | None ->
                        let body = value_of parsed "--data" in
                        let headers =
                          if
                            body <> None
                            && not
                                 (List.exists
                                    (fun (name, _) ->
                                      String.lowercase_ascii name
                                      = "content-type")
                                    !headers)
                          then ("content-type", "application/json") :: !headers
                          else !headers
                        in
                        (match
                           http_stream ~method_
                             ~url:(endpoint.Service.url ^ path) ~headers ~body
                         with
                         | None ->
                             raise
                               (Handler_pretty
                                  ( Fail,
                                    "UnknownError: An error occurred in Effect.tryPromise\n    at <anonymous> (/$bunfs/root/chunk-ezvg65an.js:24:6451)\n    at cli.api (/$bunfs/root/chunk-q3t3fa98.js:7:24446)\n    at cli.api (definition) (/$bunfs/root/chunk-x7nj3rpb.js:2:1026) {\n  [cause]: TypeError: ECONNREFUSED: Unable to connect. Is the computer able to access the url?\n      at async <anonymous> (/$bunfs/root/chunk-x7nj3rpb.js:2:1240)\n}" ))
                         | Some (status, status_text) ->
                             if status < 200 || status >= 300 then begin
                               Printf.eprintf "HTTP %d %s\n%!" status
                                 status_text;
                               1
                             end
                             else 0)))))

let reload_command args =
  match
    parse_command ~help:reload_help ~command:"opencode reload"
      ~value_flags:[] ~bool_flags:[] args
  with
  | Error code -> code
  | Ok parsed -> (
      require_positionals ~help:reload_help ~max:0 parsed;
      match resolve_endpoint parsed with
      | Error message ->
          raise
            (server_connection_error ~handler:"reload"
               ~chunk:"chunk-zx5wawdv.js" ~resolve_at:"2:999"
               ~definition_at:"2:958" message)
      | Ok endpoint -> (
          match
            http_request ~method_:"POST"
              ~url:(endpoint.Service.url ^ "/api/location/reload")
              ~headers:(endpoint_headers endpoint) ~body:None
          with
          | Some (204, _, _) ->
              print_endline "Configuration reloaded";
              0
          | Some (status, _, _) ->
              (* client.location.reload: non-204 is ClientError
                 UnexpectedStatus with {status} cause. *)
              raise
                (Handler_pretty
                   ( Fail,
                     Printf.sprintf
                       "ClientError: UnexpectedStatus: %d\n    at <anonymous> (/$bunfs/root/chunk-yskkk1tv.js:2:1215)\n    at cli.reload (/$bunfs/root/chunk-q3t3fa98.js:7:24446)\n    at cli.reload (definition) (/$bunfs/root/chunk-zx5wawdv.js:2:958) {\n  [cause]: Error: {\"status\":%d}\n}"
                       status status ))
          | None ->
              raise
                (Handler_pretty
                   ( Fail,
                     "ClientError: Transport: ECONNREFUSED: Unable to connect. Is the computer able to access the url?\n    at <anonymous> (/$bunfs/root/chunk-yskkk1tv.js:2:1067)\n    at cli.reload (/$bunfs/root/chunk-q3t3fa98.js:7:24446)\n    at cli.reload (definition) (/$bunfs/root/chunk-zx5wawdv.js:2:958) {\n  [cause]: TypeError: ECONNREFUSED: Unable to connect. Is the computer able to access the url?\n      at async <anonymous> (/$bunfs/root/chunk-yskkk1tv.js:2:1031)\n}" ))))

let pair_command args =
  match
    parse_command ~help:pair_help ~command:"opencode pair"
      ~server_flags:false ~value_flags:[ ("--url", "--url") ]
      ~bool_flags:[ "--remote"; "--yes"; "-y" ] args
  with
  | Error code -> code
  | Ok parsed ->
      (match value_of parsed "--url" with
       | Some "" ->
           raise
             (Cli_exit
                (error_exit pair_help
                   "Missing value for flag --url. Expected an HTTP(S) \
                    server URL without credentials, query parameters, or \
                    a fragment"))
       | Some url -> (
           match Service.parse_server_url url with
           | Ok _ -> ()
           | Error _ ->
               raise
                 (Cli_exit
                    (error_exit pair_help
                       (Printf.sprintf
                          "Invalid value for flag --url: %S. Expected an \
                           HTTP(S) server URL without credentials, query \
                           parameters, or a fragment"
                          url))))
       | None -> ());
      require_positionals ~help:pair_help ~max:0 parsed;
      let paths = Global_paths.current () in
      let config =
        match Service.read_config paths () with
        | Ok config -> config
        | Error _ -> Service.empty_config
      in
      let remote = has_bool parsed "--remote" in
      let url = value_of parsed "--url" in
      if config.Service.disabled = Some true then
        raise
          (handler_fail
             "Pairing requires the background service; run `opencode \
              service unset disabled` first"
             [ "at <anonymous> (/$bunfs/root/chunk-92shg3re.js:2:1070)";
               "at cli.pair (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
               "at cli.pair (definition) \
                (/$bunfs/root/chunk-92shg3re.js:2:988)" ])
      else if remote && url <> None then
        raise
          (handler_fail "--remote cannot be combined with --url"
             [ "at <anonymous> (/$bunfs/root/chunk-92shg3re.js:2:1203)";
               "at cli.pair (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
               "at cli.pair (definition) \
                (/$bunfs/root/chunk-92shg3re.js:2:988)" ])
      else
        let consent =
          if (not remote) || config.Service.remote_route <> None then Ok true
          else if config.Service.remote_accepted then Ok true
          else
            let yes = has_bool parsed "--yes" || has_bool parsed "-y" in
            if (not yes) && not (Unix.isatty Unix.stdin && Unix.isatty Unix.stdout)
            then begin
              Printf.eprintf
                "This will expose your OpenCode server to the internet.\nTraffic is end-to-end encrypted, and access requires your server password.\nTo pair locally instead, run `opencode pair` without the --remote flag.\nRun interactively or pass --yes to continue.\n%!";
              Error 1
            end
            else begin
              clack_warn
                "This will expose your OpenCode server to the internet.\nTraffic is end-to-end encrypted, and access requires your server password.\nTo pair locally instead, run `opencode pair` without the --remote flag.";
              if yes then Ok true
              else begin
                Printf.printf "◆  Expose your server to the internet? (Y/n) %!";
                match read_line () with
                | answer ->
                    let answer =
                      String.lowercase_ascii (String.trim answer)
                    in
                    if List.mem answer [ ""; "y"; "yes" ] then Ok true
                    else begin
                      clack_info
                        "Remote access was not enabled. To pair locally, run `opencode pair`.";
                      Ok false
                    end
                | exception End_of_file -> Ok false
              end
            end
        in
        (match consent with
         | Error code -> code
         | Ok false -> 0
         | Ok true ->
             if remote && config.Service.remote_route = None then
               ignore
                 (Service.service_set paths ~key:"remote" ~value:"true" ());
             (match
                Service.ensure ~version
                  ~command:[ Sys.executable_name; "serve"; "--service" ]
                  ()
              with
              | Error message ->
                  raise (handler_fail message [ "at cli.pair (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
               "at cli.pair (definition) \
                (/$bunfs/root/chunk-92shg3re.js:2:988)" ])
              | Ok endpoint -> (
                  (* pairingURLs / remoteURL (handlers/pair.ts): remote
                     waits up to 3 minutes, retrying every second, for
                     the tunnel URL whose hostname matches the route. *)
                  let server_info_urls () =
                    match
                      http_request ~method_:"GET"
                        ~url:(endpoint.Service.url ^ "/api/info")
                        ~headers:(endpoint_headers endpoint) ~body:None
                    with
                    | Some (status, _, body)
                      when status >= 200 && status < 300 -> (
                        match Json.parse body with
                        | Ok json -> (
                            match Json.find "urls" json with
                            | Some (Json.Array items) ->
                                List.filter_map
                                  (function
                                    | Json.String url -> Some url | _ -> None)
                                  items
                            | _ -> [])
                        | Error _ -> [])
                    | _ -> []
                  in
                  let urls =
                    if remote then
                      let deadline = Unix.gettimeofday () +. 180.0 in
                      let rec wait () =
                        let route =
                          match Service.read_config paths () with
                          | Ok config -> config.Service.remote_route
                          | Error _ -> None
                        in
                        let hostname =
                          match route with
                          | Some route -> tunnel_hostname paths route
                          | None -> None
                        in
                        let found =
                          List.find_opt
                            (fun candidate ->
                              hostname <> None
                              && url_hostname candidate = hostname)
                            (server_info_urls ())
                        in
                        match found with
                        | Some url -> Ok [ url ]
                        | None ->
                            if Unix.gettimeofday () >= deadline then
                              Error
                                "Timed out waiting for the remote tunnel; \
                                 run `opencode pair --remote` again to \
                                 retry.\nBehind an HTTP proxy, give the \
                                 background service its address with \
                                 `opencode service set env HTTPS_PROXY \
                                 <url>` (and `NO_PROXY` for hosts to reach \
                                 directly)."
                            else begin
                              Unix.sleepf 1.0;
                              wait ()
                            end
                      in
                      wait ()
                    else
                      match url with
                      | Some url -> Ok [ url ]
                      | None -> Ok (server_info_urls ())
                  in
                  match urls with
                  | Error message ->
                      raise (handler_fail message [ "at cli.pair (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
               "at cli.pair (definition) \
                (/$bunfs/root/chunk-92shg3re.js:2:988)" ])
                  | Ok urls -> (
                      match
                        http_request ~method_:"POST"
                          ~url:(endpoint.Service.url ^ "/api/pair")
                          ~headers:(endpoint_headers endpoint) ~body:None
                      with
                      | Some (status, _, body)
                        when status >= 200 && status < 300 -> (
                          match Json.parse body with
                          | Ok json -> (
                              match
                                ( Json.find "code" json,
                                  Json.find "expires_in" json )
                              with
                              | Some (Json.String code), expires ->
                                  let expires_in =
                                    match expires with
                                    | Some (Json.Number n) ->
                                        int_of_float (float_of_string n)
                                    | _ -> 0
                                  in
                                  let links =
                                    List.map
                                      (fun url ->
                                        let base =
                                          if
                                            String.length url > 0
                                            && url.[String.length url - 1]
                                               = '/'
                                          then
                                            String.sub url 0
                                              (String.length url - 1)
                                          else url
                                        in
                                        base ^ "/auth/connect/" ^ code)
                                      urls
                                  in
                                  Printf.printf
                                    "\n  Open a link to connect. Links work once and expire in %d minutes.\n\n"
                                    (int_of_float
                                       (Float.round
                                          (float_of_int expires_in /. 60.0)));
                                  (match links with
                                   | [] -> print_endline "  (no server URLs)"
                                   | links ->
                                       List.iter
                                         (fun link ->
                                           print_endline ("  " ^ link))
                                         links);
                                  (* Loopback URLs are useless to the
                                     scanning device, so the QR code only
                                     carries reachable addresses. *)
                                  let remote_urls =
                                    List.filter
                                      (fun candidate ->
                                        match url_hostname candidate with
                                        | Some hostname ->
                                            not (is_loopback hostname)
                                        | None -> false)
                                      urls
                                  in
                                  (match remote_urls with
                                   | [] -> ()
                                   | _ ->
                                       let payload =
                                         Json.to_string
                                           (Json.Object
                                              [
                                                ("code", Json.String code);
                                                ( "urls",
                                                  Json.Array
                                                    (List.map
                                                       (fun url ->
                                                         Json.String url)
                                                       remote_urls) );
                                              ])
                                       in
                                       print_newline ();
                                       String.split_on_char '\n'
                                         (Qr.render_unicode_compact ~border:2
                                            payload)
                                       |> List.iter (fun line ->
                                              print_endline ("  " ^ line)));
                                  print_newline ();
                                  flush stdout;
                                  if remote || url <> None then 0
                                  else
                                    let host_port =
                                      match Service.parse_http_url endpoint.Service.url with
                                      | Some (host, port, _) -> Some (host, port)
                                      | None -> None
                                    in
                                    (match host_port with
                                     | Some (host, port)
                                       when List.mem host
                                              [ "localhost"; "127.0.0.1"; "::1" ] ->
                                         Printf.eprintf
                                           "  Over SSH? Forward the port, then open the link on your machine:\n  ssh -L %d:%s:%d <host>\n  If port %d is busy locally, forward another port and use it in the link.\n\n  To connect from other devices, run `opencode service set hostname 0.0.0.0`.\n\n%!"
                                           port host port port;
                                         0
                                     | _ -> 0)
                              | _ ->
                                  raise
                                    (handler_fail
                                       "Pairing response did not include a code"
                                       [ "at cli.pair (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
               "at cli.pair (definition) \
                (/$bunfs/root/chunk-92shg3re.js:2:988)" ]))
                          | Error _ ->
                              raise
                                (handler_fail
                                   "Pairing response was not valid JSON"
                                   [ "at cli.pair (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
               "at cli.pair (definition) \
                (/$bunfs/root/chunk-92shg3re.js:2:988)" ]))
                      | Some (status, status_text, _) ->
                          raise
                            (handler_fail
                               (Printf.sprintf "HTTP %d %s" status
                                  status_text)
                               [ "at cli.pair (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
               "at cli.pair (definition) \
                (/$bunfs/root/chunk-92shg3re.js:2:988)" ])
                      | None ->
                          raise
                            (handler_fail
                               ("Could not reach server at "
                               ^ endpoint.Service.url)
                               [ "at cli.pair (/$bunfs/root/chunk-q3t3fa98.js:7:24446)";
               "at cli.pair (definition) \
                (/$bunfs/root/chunk-92shg3re.js:2:988)" ])))))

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
    else if
      (* The server gates every machine route on the machines
         flag and answers ForbiddenError; resolve the same flag
         locally (OPENCODE_FLAGS / experimental.machines) so a
         disabled setup reports that immediately instead of
         after a background-service start attempt. An explicit
         --server still decides for itself. *)
      server = None
      &&
      let _paths, _config, entries = load_config_only () in
      not
        (Server_seed.resolve_flags ~channel:app_channel entries
         |> List.assoc_opt "machines"
         |> Option.map (fun (state : Server_seed.flag_state) ->
                state.enabled)
         |> Option.value ~default:false)
    then
      Error
        {
          Machine.tag = "ForbiddenError";
          message = "";
          kind = None;
          resource = None;
          machine = None;
        }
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
                 | Some "" ->
                     Error
                       (error_exit help
                          "Missing value for flag --url. Expected an \
                           HTTP(S) server URL without credentials, query \
                           parameters, or a fragment")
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
                Error
                  (error_exit help
                     (unexpected_positionals
                        (List.filteri
                           (fun i _ -> i >= max_positionals)
                           parsed.positionals)))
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
      (* ensureMachineClient refuses --standalone before the
         name/--all validation (verified against the binary). *)
      if has_bool parsed "--standalone" then
        machine_report_error
          (Machine.plain_error
             "--standalone starts a server for this command only; a machine needs one that keeps running.")
      else if name <> None && has_bool parsed "--all" then begin
        prerr_endline "Pass a machine name or --all, not both.";
        1
      end
      else if name = None && not (has_bool parsed "--all") then begin
        prerr_endline
          "Pass a machine name, or --all to update every online machine.";
        1
      end
      else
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
  parent_dispatch ~help:machine_help ~command:"opencode machine"
    ~subs:
      [
        ("add", machine_add_help, machine_add_command);
        ("list", machine_list_help, machine_list_command);
        ("remove", machine_remove_help, machine_remove_command);
        ("update", machine_update_help, machine_update_command);
      ]
    args

(* --- root --- *)

(* --completions is a global flag: it wins over the command (even an
   unknown one), but --help wins over it and --version wins over a
   valid value. A missing/invalid value reports the invoked
   command's help + ERROR block, exit 1 (verified against the
   original binary). *)
let completions_help_for args =
  let args =
    match args with
    | parent :: rest
      when List.mem parent
             [ "auth"; "session"; "service"; "mcp"; "plugin"; "debug";
               "machine" ] ->
        let _, _, rest =
          scan_leading_flags
            ~value_flags:[ "--server"; "--log-level"; "--completions" ]
            ~bool_flags:[] rest
        in
        parent :: rest
    | _ -> args
  in
  match args with
  | "run" :: _ -> run_help
  | "mini" :: _ -> mini_help
  | "auth" :: "list" :: _ -> auth_list_help
  | "auth" :: "login" :: _ -> auth_login_help
  | "login" :: _ -> login_help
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
  | "service" :: "start" :: _ ->
      service_simple_help "Start the background server" "start"
  | "service" :: "restart" :: _ ->
      service_simple_help "Restart the background server" "restart"
  | "service" :: "status" :: _ ->
      service_simple_help "Show background server status" "status"
  | "service" :: "stop" :: _ ->
      service_simple_help "Stop the background server" "stop"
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
        ~bool_flags:
          [ "--auto"; "--yolo"; "--dangerously-skip-permissions";
            "--continue"; "-c" ] args
    with
    | Error message -> error_exit root_help message
    | Ok parsed -> (
        (* Session ID schema (starts with "ses") is checked after
           positional validation, before the TUI starts; an empty
           id reaches the server and fails there. *)
        let session_error =
          match value_of parsed "--session" with
          | Some "" -> Some "Error: UnexpectedStatus: 500"
          | Some id
            when String.length id < 3 || String.sub id 0 3 <> "ses" ->
              Some
                "Error: Expected a string starting with \"ses\"\n  at \
                 [\"sessionID\"]"
          | _ -> None
        in
        let start directory =
          (* --server connects (and fails) before the session
             schema check and the TUI, like the original root
             handler; a reachable server still renders the local
             TUI (remote TUI data path is a known gap). *)
          (match value_of parsed "--server" with
           | None -> ()
           | Some url ->
               if has_bool parsed "--standalone" then
                 raise
                   (server_connection_error ~handler_frames:false
                      ~handler:"root" ~chunk:"chunk-2j4be997.js"
                      ~resolve_at:"3:6726" ~definition_at:"2:471"
                      "--server and --standalone cannot be combined")
               else
                 match
                   Service.resolve_connection
                     (Global_paths.current ())
                     ~server:
                       (match Service.infer_server_url url with
                        | Ok inferred -> inferred
                        | Error _ -> url)
                     ~standalone:false ~mismatch:`Ignore
                     ~version ()
                 with
                 | Ok _ -> ()
                 | Error message ->
                     raise
                       (server_connection_error ~handler_frames:false
                          ~handler:"root" ~chunk:"chunk-2j4be997.js"
                          ~resolve_at:"3:6726" ~definition_at:"2:471"
                          message));
          match session_error with
          | Some message ->
              prerr_endline message;
              1
          | None ->
              flush_deps_gate ();
              root_tui
                ~auto:
                  (has_bool parsed "--auto" || has_bool parsed "--yolo"
                  || has_bool parsed "--dangerously-skip-permissions")
                ~directory
                ~prompt:(value_of parsed "--prompt")
                ~session_id:(value_of parsed "--session")
                ~continue_:
                  (has_bool parsed "--continue" || has_bool parsed "-c")
        in
        match parsed.positionals with
        | [] -> start (Sys.getcwd ())
        | [ directory ] when is_directory directory ->
            Sys.chdir directory;
            start (Sys.getcwd ())
        | [ arg ] ->
            error_exit ~handler_log:true root_help
              (Printf.sprintf "No directory or command named \"%s\"" arg)
        | _ :: extras ->
            error_exit root_help (unexpected_positionals extras))
let known_commands =
  [ "run"; "mini"; "auth"; "login"; "models"; "session"; "debug"; "acp"; "stats";
    "service"; "serve"; "mcp"; "plugin"; "upgrade"; "update"; "uninstall";
    "api"; "reload"; "machine"; "pair" ]

(* Help/version precedence and global missing-value slots,
   verified against the original binary: invalid/duplicate help
   beats version, valid help beats invalid version and unknown
   flags, valid version beats unknown flags/extra positionals,
   but a bare --log-level/--completions (and --server inside a
   subcommand) followed by a help/version token reports the
   missing value instead. Flags before a known command are
   hoisted into it (--log-level info run, --prompt x run). *)
(* --wizard: interactive command builder (wizard.rs semantics).
   Spec is derived from the command's help text: FLAGS/ARGUMENTS are
   prompted (optional ones behind a Set? confirm), SUBCOMMANDS via
   a select, then "Run this command?" and exec of the built line.
   EOF/Ctrl-C cancels with exit 0. *)
exception Wizard_quit

let wizard_read_char () =
  let buf = Bytes.create 1 in
  match Unix.read Unix.stdin buf 0 1 with
  | 0 -> raise Wizard_quit
  | _ -> Bytes.get buf 0
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> raise Wizard_quit

(* Arrow-key prompt rendering, following wizard/prompt.rs
   (Effect CLI prompts): hide cursor, ❯ pointer with underline
   primary title, paging arrows at 10 per page, ✔ … submitted
   line, beep on unhandled keys, Esc/Ctrl-C/Ctrl-D quit.
   Colors only when stdout is a terminal and NO_COLOR is unset
   or empty. Keys are read even from a pipe (no line-input
   fallback), as in the original. *)
let wizard_colors () =
  Unix.isatty Unix.stdout
  &&
  match Sys.getenv_opt "NO_COLOR" with
  | None | Some "" -> true
  | Some _ -> false

let wizard_annotate text styles =
  if wizard_colors () then String.concat "" styles ^ text ^ "\027[0m"
  else text

let wizard_bold = "\027[1m"
let wizard_italic = "\027[3m"
let wizard_underline = "\027[4m"
let wizard_red = "\027[31m"
let wizard_green = "\027[32m"
let wizard_magenta = "\027[35m"
let wizard_white = "\027[37m"
let wizard_muted = "\027[90m"
let wizard_primary = "\027[96m"

let wizard_write text =
  Printf.printf "%s%!" text

let wizard_columns () =
  match Notty_unix.winsize Unix.stdout with
  | Some (width, _) -> width
  | None -> 0

(* JavaScript string length, in UTF-16 units. *)
let wizard_utf16_length text =
  let rec go i acc =
    if i >= String.length text then acc
    else
      let lead = Char.code text.[i] in
      let size, units =
        if lead < 0x80 then (1, 1)
        else if lead >= 0xF0 then (4, 2)
        else if lead >= 0xE0 then (3, 1)
        else if lead >= 0xC0 then (2, 1)
        else (1, 1)
      in
      go (i + size) (acc + units)
  in
  go 0 0

let wizard_render_prompt ~value ~message ~leading ~trailing ~plain =
  let lines =
    String.split_on_char '\n' message
    |> List.map (fun line ->
           let line =
             if
               String.length line > 0
               && line.[String.length line - 1] = '\r'
             then String.sub line 0 (String.length line - 1)
             else line
           in
           if plain then line else wizard_annotate line [ wizard_bold ])
  in
  let output = if leading = "" then "" else leading ^ " " in
  let output = output ^ String.concat "\n" lines in
  let output =
    if trailing <> "" then output ^ " " ^ trailing else output
  in
  if value <> "" then output ^ " " ^ value
  else if trailing <> "" then output ^ " "
  else output

let wizard_symbol symbol styles =
  if symbol = "" then "" else wizard_annotate symbol styles

let wizard_active_symbols () =
  ( wizard_symbol "?" [ wizard_primary ],
    wizard_symbol "›" [ wizard_muted ] )

let wizard_submitted_symbols () =
  ( wizard_symbol "✔" [ wizard_green ],
    wizard_symbol "…" [ wizard_muted ] )

let wizard_erase_lines rows =
  let buf = Buffer.create 32 in
  for index = 0 to rows - 1 do
    Buffer.add_string buf "\027[2K";
    if index + 1 < rows then Buffer.add_string buf "\027[1A"
  done;
  if rows > 0 then Buffer.add_string buf "\027[G";
  Buffer.contents buf

let wizard_erase_text text columns =
  if columns = 0 then "\027[2K\027[1G"
  else
    let rows =
      String.split_on_char '\n' text
      |> List.fold_left
           (fun acc line ->
             acc + 1 + (max 0 (wizard_utf16_length line - 1) / columns))
           0
    in
    wizard_erase_lines rows

let wizard_entries_to_display cursor total max_per_page =
  let start =
    min (total - max_per_page) (cursor - (max_per_page / 2)) |> max 0
  in
  (start, min (start + max_per_page) total)

type wizard_key =
  | WUp
  | WDown
  | WLeft
  | WRight
  | WHome
  | WEnd
  | WDelete
  | WEnter
  | WTab
  | WBackspace
  | WCtrl_a
  | WCtrl_e
  | WCtrl_u
  | WChar of string
  | WOther

let wizard_read_key () =
  match wizard_read_char () with
  | '\003' | '\004' -> raise Wizard_quit
  | '\r' | '\n' -> WEnter
  | '\t' -> WTab
  | '\127' | '\008' -> WBackspace
  | '\001' -> WCtrl_a
  | '\005' -> WCtrl_e
  | '\021' -> WCtrl_u
  | '\027' -> (
      (* Esc alone quits; an escape sequence is an arrow etc.
         Sequences arrive in one read on a tty, so a short
         select separates them. *)
      match Unix.select [ Unix.stdin ] [] [] 0.05 with
      | [], _, _ -> raise Wizard_quit
      | _ -> (
          match wizard_read_char () with
          | '[' -> (
              let rec params acc =
                match wizard_read_char () with
                | ('A' | 'B' | 'C' | 'D' | 'H' | 'F' | '~') as final ->
                    (acc, final)
                | c -> params (acc ^ String.make 1 c)
              in
              match params "" with
              | _, 'A' -> WUp
              | _, 'B' -> WDown
              | _, 'C' -> WRight
              | _, 'D' -> WLeft
              | _, 'H' -> WHome
              | _, 'F' -> WEnd
              | ("1" | "7"), '~' -> WHome
              | ("4" | "8"), '~' -> WEnd
              | "3", '~' -> WDelete
              | _ -> WOther)
          | 'O' -> (
              match wizard_read_char () with
              | 'A' -> WUp
              | 'B' -> WDown
              | 'C' -> WRight
              | 'D' -> WLeft
              | 'H' -> WHome
              | 'F' -> WEnd
              | _ -> WOther)
          | _ -> WOther)
      | exception Unix.Unix_error _ -> raise Wizard_quit)
  | c when Char.code c < 0x20 -> WOther
  | c ->
      let lead = Char.code c in
      let size =
        if lead >= 0xF0 then 3
        else if lead >= 0xE0 then 2
        else if lead >= 0xC0 then 1
        else 0
      in
      let buf = Buffer.create 4 in
      Buffer.add_char buf c;
      for _ = 1 to size do
        Buffer.add_char buf (wizard_read_char ())
      done;
      WChar (Buffer.contents buf)

(* Raw mode as Node setRawMode: no echo/canon/signals, CR kept. *)
let wizard_with_raw f =
  if not (Unix.isatty Unix.stdin) then
    Fun.protect ~finally:(fun () -> wizard_write "\027[?25h") f
  else
    let saved = Unix.tcgetattr Unix.stdin in
    Unix.tcsetattr Unix.stdin Unix.TCSANOW
      {
        saved with
        Unix.c_icanon = false;
        c_echo = false;
        c_isig = false;
        c_icrnl = false;
        c_inlcr = false;
        c_igncr = false;
        c_ixon = false;
      };
    Fun.protect
      ~finally:(fun () ->
        (try Unix.tcsetattr Unix.stdin Unix.TCSANOW saved
         with Unix.Unix_error _ -> ());
        wizard_write "\027[?25h")
      f

type ('state, 'output) wizard_action =
  | WBeep
  | WNext of 'state
  | WSubmit of 'output

(* runLoop: draw, read a key, clear + redraw, submit line. *)
let wizard_run_prompt ~initial ~frame ~submitted ~clear ~process =
  wizard_with_raw (fun () ->
      let state = ref initial in
      wizard_write (frame !state);
      let rec loop () =
        let key = wizard_read_key () in
        match process key !state with
        | WBeep ->
            wizard_write "\007";
            loop ()
        | WNext next ->
            let erase = clear !state (wizard_columns ()) in
            state := next;
            wizard_write (erase ^ frame !state);
            loop ()
        | WSubmit value ->
            let erase = clear !state (wizard_columns ()) in
            wizard_write (erase ^ submitted !state value);
            value
      in
      loop ())

let wizard_clear_of plain_text columns =
  wizard_erase_text plain_text columns ^ "\027[2K\027[G"

(* --- Select --- *)

let wizard_select_choices choices cursor plain =
  let total = List.length choices in
  let start, stop = wizard_entries_to_display cursor total 10 in
  let lines = ref [] in
  for index = stop - 1 downto start do
    let paging =
      if index = start && start > 0 then "↑"
      else if index + 1 = stop && stop < total then "↓"
      else " "
    in
    let selected = index = cursor in
    let prefix =
      if selected && plain then "❯" ^ paging
      else if selected then wizard_symbol "❯" [ wizard_primary ] ^ paging
      else paging ^ " "
    in
    let title, description = List.nth choices index in
    let title =
      if selected && not plain then
        wizard_annotate title [ wizard_underline; wizard_primary ]
      else title
    in
    let description =
      match description with
      | Some desc when selected ->
          let text = "- " ^ desc in
          if plain then text else wizard_annotate text [ wizard_muted ]
      | _ -> ""
    in
    lines := Printf.sprintf "%s%s %s" prefix title description :: !lines
  done;
  String.concat "\n" !lines

let wizard_select_frame message choices cursor =
  let leading, trailing = wizard_active_symbols () in
  "\027[?25l"
  ^ wizard_render_prompt ~value:"" ~message ~leading ~trailing
      ~plain:false
  ^ "\n" ^ wizard_select_choices choices cursor false

let wizard_select message choices =
  let total = List.length choices in
  wizard_run_prompt ~initial:0
      ~frame:(wizard_select_frame message choices)
      ~submitted:(fun cursor _ ->
        let leading, trailing = wizard_submitted_symbols () in
        wizard_render_prompt ~value:"" ~message ~leading ~trailing
          ~plain:false
        ^ " "
        ^ wizard_annotate (fst (List.nth choices cursor))
            [ wizard_white ]
        ^ "\n")
      ~clear:(fun cursor columns ->
        wizard_clear_of
          (wizard_render_prompt ~value:"" ~message ~leading:"?"
             ~trailing:"›" ~plain:true
          ^ "\n" ^ wizard_select_choices choices cursor true)
          columns)
      ~process:(fun key cursor ->
        match key with
        | WChar "k" | WUp ->
            WNext (if cursor = 0 then total - 1 else cursor - 1)
        | WChar "j" | WDown ->
            WNext (if cursor + 1 = total then 0 else cursor + 1)
        | WTab -> WNext ((cursor + 1) mod total)
        | WEnter -> WSubmit cursor
        | _ -> WBeep)

(* --- Confirm / Toggle --- *)

let wizard_confirm_frame message placeholders state =
  let leading, trailing = wizard_active_symbols () in
  let placeholder = if state then fst placeholders else snd placeholders in
  "\027[?25l"
  ^ wizard_render_prompt
      ~value:(wizard_annotate placeholder [ wizard_muted ])
      ~message ~leading ~trailing ~plain:false

let wizard_confirm_gen message labels placeholders =
  wizard_run_prompt ~initial:false
      ~frame:(wizard_confirm_frame message placeholders)
      ~submitted:(fun _ value ->
        let leading, trailing = wizard_submitted_symbols () in
        wizard_render_prompt
          ~value:(if value then fst labels else snd labels)
          ~message ~leading ~trailing ~plain:false
        ^ "\n")
      ~clear:(fun state columns ->
        wizard_clear_of
          (wizard_render_prompt
             ~value:(if state then fst placeholders else snd placeholders)
             ~message ~leading:"?" ~trailing:"›" ~plain:true)
          columns)
      ~process:(fun key state ->
        match key with
        | WEnter -> WSubmit state
        | WChar text ->
            let value = String.lowercase_ascii text in
            let starts c =
              String.length value > 0 && value.[0] = c
            in
            let ends c =
              String.length value > 0
              && value.[String.length value - 1] = c
            in
            if starts 'y' || ends 't' then WSubmit true
            else if starts 'n' || ends 'f' then WSubmit false
            else WBeep
        | _ -> WBeep)

let wizard_confirm message =
  wizard_confirm_gen message ("yes", "no") ("(Y/n)", "(y/N)")

let wizard_confirm_bool message =
  wizard_confirm_gen message ("true", "false") ("(T/f)", "(t/F)")

let wizard_toggle_text active inactive value submitted =
  let separator = wizard_symbol "/" [ wizard_muted ] in
  let selected =
    [ wizard_underline; if submitted then wizard_white else wizard_primary ]
  in
  let active, inactive =
    if value then (wizard_annotate active selected, inactive)
    else (active, wizard_annotate inactive selected)
  in
  Printf.sprintf "%s %s %s" active separator inactive

let wizard_toggle_frame message active inactive value =
  let leading, trailing = wizard_active_symbols () in
  "\027[?25l"
  ^ wizard_render_prompt
      ~value:(wizard_toggle_text active inactive value false)
      ~message ~leading ~trailing ~plain:false

let wizard_toggle message active inactive =
  wizard_run_prompt ~initial:true
      ~frame:(wizard_toggle_frame message active inactive)
      ~submitted:(fun state _ ->
        let leading, trailing = wizard_submitted_symbols () in
        wizard_render_prompt
          ~value:(wizard_toggle_text active inactive state true)
          ~message ~leading ~trailing ~plain:false
        ^ "\n")
      ~clear:(fun _ columns ->
        wizard_clear_of
          (wizard_render_prompt
             ~value:(Printf.sprintf "%s / %s" active inactive)
             ~message ~leading:"?" ~trailing:"›" ~plain:true)
          columns)
      ~process:(fun key _state ->
        match key with
        | WChar ("0" | "j") | WDelete | WRight | WDown -> WNext false
        | WChar ("1" | "k") | WLeft | WUp -> WNext true
        | WTab -> WNext (not _state)
        | WEnter -> WSubmit _state
        | _ -> WBeep)

(* --- Text / Int fields --- *)

type wizard_field = {
  wcursor : int;
  wvalue : string list;
  werror : string option;
}

let wizard_field_of_string value =
  let rec go i acc =
    if i >= String.length value then List.rev acc
    else
      let lead = Char.code value.[i] in
      let size =
        if lead >= 0xF0 then 4
        else if lead >= 0xE0 then 3
        else if lead >= 0xC0 then 2
        else 1
      in
      let size = min size (String.length value - i) in
      go (i + size) (String.sub value i size :: acc)
  in
  let chars = go 0 [] in
  { wcursor = List.length chars; wvalue = chars; werror = None }

let wizard_field_text field = String.concat "" field.wvalue

let wizard_render_error error plain =
  match error with
  | None -> ""
  | Some error ->
      if plain then "› " ^ error
      else
        "\027[s\n"
        ^ wizard_symbol "›" [ wizard_red ]
        ^ " "
        ^ wizard_annotate error [ wizard_italic; wizard_red ]
        ^ "\027[u"

let wizard_field_frame message field ~submitted =
  let leading, trailing =
    if submitted then wizard_submitted_symbols ()
    else wizard_active_symbols ()
  in
  let text = wizard_field_text field in
  let value =
    if text = "" then ""
    else if field.werror <> None && not submitted then
      wizard_annotate text [ wizard_red ]
    else if submitted then wizard_annotate text [ wizard_white ]
    else wizard_annotate text [ wizard_underline; wizard_primary ]
  in
  let output =
    wizard_render_prompt ~value ~message ~leading ~trailing
      ~plain:false
  in
  if submitted then output ^ "\n"
  else
    let offset = field.wcursor - List.length field.wvalue in
    let moved =
      if offset = 0 then ""
      else if offset > 0 then Printf.sprintf "\027[%dC" offset
      else Printf.sprintf "\027[%dD" (-offset)
    in
    output ^ wizard_render_error field.werror false ^ moved

let wizard_field_clear message field columns =
  let output =
    wizard_render_prompt ~value:(wizard_field_text field) ~message
      ~leading:"?" ~trailing:"›" ~plain:true
  in
  match field.werror with
  | None -> wizard_clear_of output columns
  | Some error ->
      let error_text = wizard_render_error (Some error) true in
      let lines =
        if columns = 0 then
          List.length (String.split_on_char '\n' error_text)
        else
          String.split_on_char '\n' error_text
          |> List.fold_left
               (fun acc line ->
                 acc
                 + max 1
                     ((wizard_utf16_length line + columns - 1)
                     / columns))
               0
      in
      Printf.sprintf "\027[%dB" lines
      ^ wizard_erase_text ("\n" ^ error_text) columns
      ^ wizard_erase_text output columns
      ^ "\027[2K\027[G"

let wizard_text message =
  wizard_run_prompt
      ~initial:(wizard_field_of_string "")
      ~frame:(fun field -> wizard_field_frame message field ~submitted:false)
      ~submitted:(fun field _ ->
        wizard_field_frame message field ~submitted:true)
      ~clear:(wizard_field_clear message)
      ~process:(fun key field ->
        let length = List.length field.wvalue in
        let at cursor = { field with wcursor = cursor; werror = None } in
        match key with
        | WCtrl_u -> WNext (wizard_field_of_string "")
        | WCtrl_a -> WNext (at 0)
        | WCtrl_e -> WNext (at length)
        | WBackspace ->
            if field.wcursor = 0 then WBeep
            else
              let rec remove i = function
                | [] -> []
                | _ :: rest when i = 0 -> rest
                | head :: rest -> head :: remove (i - 1) rest
              in
              WNext
                {
                  wcursor = field.wcursor - 1;
                  wvalue = remove (field.wcursor - 1) field.wvalue;
                  werror = None;
                }
        | WLeft ->
            if field.wcursor = 0 then WBeep
            else WNext (at (field.wcursor - 1))
        | WRight ->
            if field.wcursor >= length then WBeep
            else WNext (at (field.wcursor + 1))
        | WHome -> WNext (at 0)
        | WEnd -> WNext (at length)
        | WEnter -> WSubmit (wizard_field_text field)
        | WTab ->
            if field.wvalue = [] then WBeep else WNext (at length)
        | WChar text ->
            let before, after =
              let rec split i acc = function
                | rest when i = 0 -> (List.rev acc, rest)
                | head :: rest -> split (i - 1) (head :: acc) rest
                | [] -> (List.rev acc, [])
              in
              split field.wcursor [] field.wvalue
            in
            WNext
              {
                wcursor = field.wcursor + 1;
                wvalue = before @ [ text ] @ after;
                werror = None;
              }
        | _ -> WBeep)

(* JavaScript parseInt: optional sign, then leading digits. *)
let wizard_parse_int text =
  let text =
    let rec trim i =
      if i < String.length text && text.[i] = ' ' then trim (i + 1)
      else String.sub text i (String.length text - i)
    in
    trim 0
  in
  let sign, rest =
    if String.length text > 0 && text.[0] = '-' then
      ("-", String.sub text 1 (String.length text - 1))
    else if String.length text > 0 && text.[0] = '+' then
      ("", String.sub text 1 (String.length text - 1))
    else ("", text)
  in
  let rec digits i =
    if i < String.length rest && rest.[i] >= '0' && rest.[i] <= '9'
    then digits (i + 1)
    else i
  in
  let count = digits 0 in
  if count = 0 then None
  else int_of_string_opt (sign ^ String.sub rest 0 count)

let wizard_int ~message ~default ~min_value ~max_value =
  wizard_run_prompt
      ~initial:(wizard_field_of_string (string_of_int default))
      ~frame:(fun field -> wizard_field_frame message field ~submitted:false)
      ~submitted:(fun field _ ->
        wizard_field_frame message field ~submitted:true)
      ~clear:(wizard_field_clear message)
      ~process:(fun key field ->
        let text = wizard_field_text field in
        let with_text value =
          { (wizard_field_of_string value) with werror = None }
        in
        match key with
        | WCtrl_u -> WNext (wizard_field_of_string "")
        | WBackspace ->
            if text = "" then WBeep
            else
              WNext
                (with_text
                   (String.sub text 0 (String.length text - 1)))
        | WChar "k" | WUp ->
            WNext
              (with_text
                 (string_of_int
                    (match text with
                    | "" | "-" -> 1
                    | _ ->
                        Option.value (wizard_parse_int text) ~default:0
                        + 1)))
        | WChar "j" | WDown ->
            WNext
              (with_text
                 (string_of_int
                    (match text with
                    | "" | "-" -> -1
                    | _ ->
                        Option.value (wizard_parse_int text) ~default:0
                        - 1)))
        | WEnter -> (
            match wizard_parse_int text with
            | None ->
                WNext
                  { field with werror = Some "Must provide an integer value" }
            | Some value when value < min_value ->
                WNext
                  {
                    field with
                    werror =
                      Some
                        (Printf.sprintf
                           "%d must be greater than or equal to %d"
                           value min_value);
                  }
            | Some value
              when Option.value max_value ~default:max_int < value ->
                WNext
                  {
                    field with
                    werror =
                      Some
                        (Printf.sprintf
                           "%d must be less than or equal to %d" value
                           (Option.value max_value ~default:0));
                  }
            | Some value -> WSubmit value)
        | WChar input ->
            if text = "" && input = "-" then WNext (with_text "-")
            else begin
              match wizard_parse_int (text ^ input) with
              | Some value -> WNext (with_text (string_of_int value))
              | None -> WBeep
            end
        | WLeft | WRight | WHome | WEnd | WDelete | WTab | WCtrl_a
        | WCtrl_e | WOther ->
            WBeep)

type wizard_param = {
  wname : string;
  wdesc : string;
  wflag : bool;
  wtype : string option;
  wchoices : string list;
  woptional : bool;
  wvariadic : bool;
}

let wizard_parse_help help =
  let section = ref "" in
  let flags = ref [] in
  let args = ref [] in
  let subs = ref [] in
  let description = ref "" in
  let lines = String.split_on_char '\n' help in
  let starts s prefix =
    String.length s >= String.length prefix
    && String.sub s 0 (String.length prefix) = prefix
  in
  let contains s sub =
    let n = String.length s and m = String.length sub in
    let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
    m = 0 || go 0
  in
  let choices_of desc typ =
    let from_choices =
      match String.index_opt desc '(' with
      | Some i when contains desc "(choices:" ->
          let j = i + String.length "(choices:" in
          let k =
            match String.index_from_opt desc j ')' with
            | Some k -> k
            | None -> String.length desc
          in
          String.split_on_char ',' (String.sub desc j (k - j))
          |> List.map String.trim
      | _ -> []
    in
    if from_choices <> [] then from_choices
    else
      match typ with
      | Some t when starts t "<" ->
          String.sub t 1 (String.length t - 2)
          |> String.split_on_char '|' |> List.map String.trim
      | _ -> []
  in
  List.iter
    (fun line ->
      let trimmed = String.trim line in
      if
        List.mem trimmed
          [ "DESCRIPTION"; "USAGE"; "ARGUMENTS"; "FLAGS"; "GLOBAL FLAGS";
            "SUBCOMMANDS" ]
      then section := trimmed
      else if starts line "  " && trimmed <> "" then begin
        (* split name part / description on 2+ spaces *)
        let rec find_gap i =
          if i + 1 >= String.length line then None
          else if line.[i] = ' ' && line.[i + 1] = ' ' && i > 2 then Some i
          else find_gap (i + 1)
        in
        let name_part, desc =
          match find_gap 2 with
          | Some i ->
              ( String.trim (String.sub line 0 i),
                String.trim
                  (String.sub line i (String.length line - i)) )
          | None -> (trimmed, "")
        in
        match !section with
        | "DESCRIPTION" -> if !description = "" then description := trimmed
        | "FLAGS" when starts name_part "--" ->
            let tokens = String.split_on_char ' ' name_part in
            let flag =
              match tokens with
              | first :: _ ->
                  let first =
                    match String.index_opt first ',' with
                    | Some i -> String.sub first 0 i
                    | None -> first
                  in
                  String.sub first 2 (String.length first - 2)
              | [] -> ""
            in
            let typ =
              tokens
              |> List.filter (fun t ->
                     not (starts t "--") && not (starts t "-")
                     && t <> ",")
              |> (function [] -> None | t :: _ -> Some t)
            in
            flags :=
              {
                wname = flag;
                wdesc = desc;
                wflag = true;
                wtype = typ;
                wchoices = choices_of desc typ;
                woptional = true;
                wvariadic = contains name_part "...";
              }
              :: !flags
        | "ARGUMENTS" ->
            let tokens = String.split_on_char ' ' name_part in
            (match tokens with
            | name :: rest ->
                let typ = match rest with t :: _ -> Some t | [] -> None in
                args :=
                  {
                    wname = name;
                    wdesc = desc;
                    wflag = false;
                    wtype = typ;
                    wchoices = choices_of desc typ;
                    woptional =
                      contains desc "(optional)" || contains name "...";
                    wvariadic = contains name "...";
                  }
                  :: !args
            | [] -> ())
        | "SUBCOMMANDS" ->
            let name =
              match String.split_on_char ' ' name_part with
              | first :: _ -> (
                  match String.index_opt first ',' with
                  | Some i -> String.sub first 0 i
                  | None -> first)
              | [] -> ""
            in
            if name <> "" then subs := (name, desc) :: !subs
        | _ -> ()
      end)
    lines;
  ( !description,
    List.rev !flags,
    List.rev !args,
    List.rev !subs )

let wizard_label param =
  let desc =
    let desc = String.trim param.wdesc in
    let strip_suffix_marker marker desc =
      let rec find i =
        if i + String.length marker > String.length desc then None
        else if String.sub desc i (String.length marker) = marker then
          Some i
        else find (i + 1)
      in
      match find 0 with
      | Some i -> String.trim (String.sub desc 0 i)
      | None -> desc
    in
    desc |> strip_suffix_marker " (choices:" |> strip_suffix_marker " (optional)"
  in
  let base =
    if param.wflag && desc <> "" && String.length desc <= 32 then desc
    else
      let words =
        String.split_on_char '-' param.wname
        |> List.concat_map (String.split_on_char '_')
        |> List.filter (fun w -> w <> "")
      in
      match words with
      | [] -> param.wname
      | first :: rest ->
          String.capitalize_ascii first
          ^ (if rest = [] then "" else " " ^ String.concat " " rest)
  in
  if param.wflag then Printf.sprintf "%s (--%s)" base param.wname else base

let wizard_shell_word arg =
  let plain =
    arg <> ""
    && String.for_all
         (fun c ->
           (c >= 'a' && c <= 'z')
           || (c >= 'A' && c <= 'Z')
           || (c >= '0' && c <= '9')
           || String.contains "_./:@%+=,-" c)
         arg
  in
  if plain then arg
  else "'" ^ String.concat "'\"'\"'" (String.split_on_char '\'' arg) ^ "'"

(* wrapCommand: shell words on lines of at most 88 columns,
   continued with a backslash. *)
let wizard_wrap_command line =
  let width = 88 in
  let first = "  $ " in
  let continuation = "    " in
  let lines = ref [] in
  let current = ref first in
  List.iter
    (fun arg ->
      let arg = wizard_shell_word arg in
      let separator =
        if !current = first || !current = continuation then "" else " "
      in
      if
        wizard_utf16_length !current + String.length separator
        + wizard_utf16_length arg
        > width
        && !current <> first
      then begin
        lines := (!current ^ " \\") :: !lines;
        current := continuation ^ arg
      end
      else current := !current ^ separator ^ arg)
    line;
  if !current <> first then lines := !current :: !lines;
  List.rev !lines

let wizard_log_command ?(color = wizard_magenta)
    ?(label_color = wizard_white) label line =
  let lines =
    wizard_annotate label [ wizard_bold; label_color ]
    :: List.map
         (fun wrapped -> wizard_annotate wrapped [ color ])
         (wizard_wrap_command line)
    @ [ "" ]
  in
  Printf.printf "%s\n%!" (String.concat "\n" lines)

let rec wizard_prompt_command ~help_for path line =
  let help = help_for path in
  let _desc, flags, args, subs = wizard_parse_help help in
  let section =
    match List.rev path with [] -> "ROOT" | name :: _ -> String.uppercase_ascii name
  in
  let prompt_param param =
    let label = wizard_label param in
    if param.woptional && not (wizard_confirm (Printf.sprintf "Set %s?" label))
    then begin
      print_newline ();
      []
    end
    else begin
      let count =
        if param.wvariadic then
          wizard_int ~message:(Printf.sprintf "%s count" label)
            ~default:0 ~min_value:0 ~max_value:None
        else 1
      in
      let values =
        List.init count (fun _ ->
            if param.wchoices <> [] then begin
              let index =
                wizard_select label
                  (List.map (fun c -> (c, None)) param.wchoices)
              in
              List.nth param.wchoices index
            end
            else if param.wflag && param.wtype = None then
              if wizard_confirm_bool label then "true" else "false"
            else wizard_text label)
      in
      print_newline ();
      if not param.wflag then values
      else if param.wtype = None then
        (* boolean flag: only emit when true *)
        if values = [ "true" ] then [ "--" ^ param.wname ] else []
      else
        List.concat_map
          (fun value ->
            if String.length value > 1 && value.[0] = '-' then
              [ Printf.sprintf "--%s=%s" param.wname value ]
            else [ "--" ^ param.wname; value ])
          values
    end
  in
  let line = ref line in
  if subs = [] && flags <> [] then begin
    Printf.printf "%s %s %s\n%!" (wizard_annotate (String.uppercase_ascii section) [ wizard_bold; wizard_primary ]) (wizard_annotate "·" [ wizard_muted ]) (wizard_annotate "FLAGS" [ wizard_bold; wizard_white ]);
    List.iter (fun p -> line := !line @ prompt_param p) flags;
    if args <> [] then wizard_log_command "Current command" !line
  end;
  if subs = [] && args <> [] then begin
    Printf.printf "%s %s %s\n%!" (wizard_annotate (String.uppercase_ascii section) [ wizard_bold; wizard_primary ]) (wizard_annotate "·" [ wizard_muted ]) (wizard_annotate "ARGUMENTS" [ wizard_bold; wizard_white ]);
    List.iter (fun p -> line := !line @ prompt_param p) args
  end;
  if subs <> [] then begin
    let index =
      wizard_select "Command"
        (List.map (fun (name, desc) -> (name, Some desc)) subs)
    in
    print_newline ();
    let child, _ = List.nth subs index in
    line := !line @ [ child ];
    wizard_log_command "Current command" !line;
    line := wizard_prompt_command ~help_for (path @ [ child ]) !line
  end;
  !line

let wizard_run ~help_for args =
  let path =
    (* Only a known command path selects the wizard spec; extra
       positionals stay in the built line (run --wizard extra
       still shows RUN). The update alias canonicalizes to
       upgrade for the section title. *)
    let positional =
      List.filter
        (fun arg -> not (String.length arg > 0 && arg.[0] = '-'))
        args
    in
    match positional with
    | [] -> []
    | first :: rest ->
        let first = if first = "update" then "upgrade" else first in
        if not (List.mem first known_commands) then []
        else if
          List.mem first
            [ "auth"; "session"; "service"; "mcp"; "plugin"; "debug";
              "machine" ]
        then
          match rest with
          | second :: _
            when List.mem second
                   [ "list"; "login"; "logout"; "export"; "import";
                     "switch"; "delete"; "add"; "auth"; "check"; "update";
                     "remove"; "paths"; "agents"; "config"; "heap-dump";
                     "start"; "restart"; "status"; "stop"; "get"; "set";
                     "unset" ] ->
              [ first; second ]
          | _ -> [ first ]
        else [ first ]
  in
  let base_args =
    List.filter
      (fun arg ->
        arg <> "--wizard"
        && not
             (String.length arg >= 9
             && String.sub arg 0 9 = "--wizard="))
      args
  in
  (* Header description is always the root command's, even for
     a subcommand wizard (verified against the original). *)
  let description, _, _, _ = wizard_parse_help root_help in
  Printf.printf "%s %s %s\n"
    (wizard_annotate "opencode" [ wizard_bold; wizard_primary ])
    (wizard_annotate ("v" ^ version) [ wizard_white ])
    (wizard_annotate "· Command wizard" [ wizard_bold; wizard_white ]);
  if description <> "" then Printf.printf "%s\n" description;
  Printf.printf "%s\n\n%!"
    (wizard_annotate
       "Build a command interactively. Press Ctrl+C to cancel."
       [ wizard_muted ]);
  try
    let line = "opencode" :: base_args in
    wizard_log_command "Current command" line;
    let line = wizard_prompt_command ~help_for path line in
    wizard_log_command ~color:wizard_primary ~label_color:wizard_green "Command ready" line;
    let run = wizard_toggle "Run this command?" "yes" "no" in
    print_newline ();
    if not run then 0
    else begin
      let argv = Array.of_list (Sys.executable_name :: List.tl line) in
      Unix.execv Sys.executable_name argv
    end
  with Wizard_quit ->
    Printf.printf "\n%s\n%!" (wizard_annotate "Wizard cancelled." [ wizard_red ]);
    0

let dispatch_with_precheck dispatch args =
  let leading, unknowns, rest =
    scan_leading_flags
      ~value_flags:
        [ "--server"; "--log-level"; "--completions"; "--session"; "-s";
          "--prompt"; "-p" ]
      ~bool_flags:
        [ "--auto"; "--yolo"; "--dangerously-skip-permissions";
          "--continue"; "-c" ] args
  in
  let hoisted, effective =
    match rest with
    | command :: command_rest when List.mem command known_commands ->
        (true, command :: (leading @ command_rest))
    | _ -> (false, args)
  in
  let help = completions_help_for effective in
  let in_subcommand =
    hoisted
    || (match args with
       | command :: _ -> List.mem command known_commands
       | [] -> false)
  in
  let is_help_version_token arg =
    help_version_token `Help arg <> `No
    || help_version_token `Version arg <> `No
  in
  let rec missing_slot = function
    | [] | "--" :: _ -> None
    | flag :: next :: _
      when List.mem flag [ "--log-level"; "--completions" ]
           && is_help_version_token next ->
        Some flag
    | "--server" :: next :: _
      when in_subcommand && is_help_version_token next ->
        Some "--server"
    | _ :: rest -> missing_slot rest
  in
  let help_valid, help_invalid = scan_help_version `Help args in
  let version_valid, version_invalid = scan_help_version `Version args in
  let duplicate flag count =
    Printf.sprintf
      "Invalid value for flag %s: \"%d occurrences\". Expected: at most 1 \
       value"
      flag count
  in
  match missing_slot args with
  | Some flag ->
      error_exit help
        (if flag = "--completions" then Completions.missing_message
         else missing_value_message ~command:"opencode" flag)
  | None ->
      if help_valid + List.length help_invalid > 1 then
        error_exit help
          (duplicate "--help" (help_valid + List.length help_invalid))
      else if help_invalid <> [] then
        error_exit help (format_errors help_invalid)
      else if
        help_valid = 0
        && version_valid + List.length version_invalid > 1
      then
        error_exit help
          (duplicate "--version"
             (version_valid + List.length version_invalid))
      else if help_valid = 0 && version_invalid <> [] then
        error_exit help (format_errors version_invalid)
      else
        match completions_command effective with
        | Some code -> code
        | None when help_valid = 0 && version_valid = 0 -> (
            (* Wizard presence (even --wizard=false / --no-wizard)
               starts the builder, but its bool value and
               occurrence count are validated first; help/version
               above win over both. Tokens after [--] do not
               count. *)
            let wizard_tokens =
              let rec take acc = function
                | [] | "--" :: _ -> List.rev acc
                | arg :: rest ->
                    let name, _ = split_eq arg in
                    if name = "--wizard" || name = "--no-wizard" then
                      take (arg :: acc) rest
                    else take acc rest
              in
              take [] effective
            in
            match wizard_tokens with
            | [] ->
                if help_valid = 0 && version_valid = 1 then
                  print_version ()
                else if hoisted && unknowns <> [] && help_valid = 0 then
                  error_exit help
                    (format_errors
                       (List.map
                          (unrecognized_flag ~command:"opencode"
                             ~candidates:
                               [ "--auto"; "--continue"; "-c";
                                 "--session"; "-s"; "--prompt"; "-p" ])
                          unknowns))
                else dispatch effective
            | _ :: _ :: _ ->
                error_exit help
                  (duplicate "--wizard" (List.length wizard_tokens))
            | [ token ] -> (
                let name, inline = split_eq token in
                match (name, inline) with
                | "--no-wizard", Some value ->
                    error_exit help
                      (Printf.sprintf
                         "Invalid value for flag --wizard: %S. \
                          Expected: omit the value and use \
                          --no-wizard=%s by itself to set --wizard to \
                          false"
                         value value)
                | "--wizard", Some "" ->
                    error_exit help
                      (Printf.sprintf
                         "Missing value for flag --wizard. Expected %s"
                         bool_expected)
                | "--wizard", Some value
                  when bool_of_string_opt value = None ->
                    error_exit help
                      (Printf.sprintf
                         "Invalid value for flag --wizard: %S. \
                          Expected %s"
                         value bool_expected)
                | _ -> wizard_run ~help_for:completions_help_for effective))
        | None ->
            if help_valid = 0 && version_valid = 1 then print_version ()
            else if hoisted && unknowns <> [] && help_valid = 0 then
              error_exit help
                (format_errors
                   (List.map
                      (unrecognized_flag ~command:"opencode"
                         ~candidates:
                           [ "--auto"; "--continue"; "-c"; "--session";
                             "-s"; "--prompt"; "-p" ])
                      unknowns))
            else dispatch effective

let rec run argv =
  Printexc.record_backtrace true;
  (* index.ts: keep local-service requests off any proxy (merge
     both NO_PROXY spellings, force loopback entries) and never
     leak the OSC 7577 resume token to children. *)
  let no_proxy =
    let seen = Hashtbl.create 16 in
    [ Sys.getenv_opt "NO_PROXY"; Sys.getenv_opt "no_proxy";
      Some "127.0.0.1,localhost,::1" ]
    |> List.concat_map (fun value ->
           String.split_on_char ',' (Option.value value ~default:"")
           |> List.map String.trim
           |> List.filter (fun entry ->
                  entry <> "" && not (Hashtbl.mem seen entry)
                  && (Hashtbl.add seen entry (); true)))
    |> String.concat ","
  in
  Unix.putenv "NO_PROXY" no_proxy;
  Unix.putenv "no_proxy" no_proxy;
  (try Pty.unsetenv "OSC7577_TOKEN" with _ -> ());
  (* cli/index.ts: an uncaught handler failure prints Cause.pretty
     (message + stack) to stderr and exits 1; interrupts only are
     quiet. Parse errors keep their ERROR block shape above. *)
  let guard f =
    try f ()
    with
    | Cli_exit code -> code
    | Sys.Break -> 130
    | Handler_pretty (kind, text) ->
        print_logs_failed
          (Printf.sprintf "Cause([%s(%s)])"
             (match kind with Fail -> "Fail" | Die -> "Die")
             text);
        prerr_endline text;
        1
    | Handler_error (kind, message, frames) ->
        print_logs_failed
          (Printf.sprintf "Cause([%s(Error: %s)])"
             (match kind with Fail -> "Fail" | Die -> "Die")
             message);
        prerr_endline
          (String.concat "\n"
             (("Error: " ^ message)
              :: List.map (fun frame -> "    " ^ frame) frames));
        1
    | exn ->
        let message =
          match exn with
          | Failure message -> message
          | Invalid_argument message -> message
          | _ -> Printexc.to_string exn
        in
        print_logs_failed
          (Printf.sprintf "Cause([Die(Error: %s)])" message);
        prerr_endline
          (Cli_wire.handler_error_pretty exn
             (Printexc.get_backtrace ()));
        1
  in
  (* Arm the startup dependency gate; a real startup command
     flushes it after argument parsing (flush_deps_gate). *)
  deps_gate_pending := true;
  (match Array.to_list argv with
   | _ :: args ->
       (* global.ts acquire creates the global directories on
          every start, including --help/--version. *)
       Global_paths.ensure_dirs (Global_paths.current ());
       (* Diagnostic log file (OPENCODE_DEBUG_LOG=1 or
          --log-level debug|all): path printed to stderr. *)
       Debug_log.init ~args ~version ();
       print_logs_start args
   | [] -> ());
  match Array.to_list argv with
  | [] -> 1
  | [ _ ] -> guard (fun () -> root_command [])
  | _ :: args -> guard (fun () -> dispatch_with_precheck dispatch args)

and dispatch = function
  | "run" :: rest -> run_command rest
  | "mini" :: rest -> mini_command rest
  | "auth" :: rest -> auth_command rest
  | "login" :: rest ->
      auth_login_command ~help:login_help ~command:"opencode login" rest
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
