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

let parse_spec ~command ~value_flags ~bool_flags args =
  let value_flags = value_flags @ global_value_flags in
  let bool_flags = bool_flags @ global_bool_flags in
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

(* --- runtime context: config + sqlite-backed stores --- *)

type context = {
  config : Config.t;
  db : Sqlite_store.t option;
  store : Session_store.t;
  credentials : Credential.store;
}

let load_context () =
  let paths = Global_paths.current () in
  let start = Sys.getcwd () in
  let config =
    try
      let sources = Config_discovery.discover ~paths ~start () in
      (Config_load.load ~paths ~sources ~start ()).Config_load.config
    with _ -> Config.empty
  in
  let store = Session_store.create_store () in
  let credentials = Credential.create_store () in
  let db =
    match Sqlite_store.open_default () with
    | Error _ -> None
    | Ok db ->
        (match Sqlite_store.list_sessions db ~limit:10000 () with
         | Ok sessions ->
             List.iter
               (fun (session : Session.t) ->
                 let full =
                   match Sqlite_store.get_session db session.id with
                   | Ok (Some full) -> full
                   | _ -> session
                 in
                 ignore (Session_store.put store full))
               sessions
         | Error _ -> ());
        (match Sqlite_store.credential_all db with
         | Ok entries ->
             List.iter
               (fun (entry : Credential.entry) ->
                 ignore
                   (Credential.create credentials ~id:entry.id
                      ~label:entry.label ~activate:entry.active
                      ~integration_id:entry.integration_id entry.value))
               entries
         | Error _ -> ());
        Some db
  in
  { config; db; store; credentials }

let close_context ctx =
  match ctx.db with Some db -> Sqlite_store.close db | None -> ()

let project_id_of directory = "global:" ^ directory

let location_of directory : Sqlite_store.session_location =
  {
    project_id = project_id_of directory;
    directory;
    slug = Filename.basename directory;
    version;
    workspace_id = None;
    path = None;
  }

let persist_session ctx session =
  match ctx.db with
  | None -> ()
  | Some db ->
      let directory = Sys.getcwd () in
      ignore
        (Sqlite_store.upsert_project db ~id:(project_id_of directory)
           ~worktree:directory ());
      ignore
        (Sqlite_store.save_session db ~location:(location_of directory)
           session)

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

(* Models come only from configured providers.<id>.models; the
   models.dev catalog sync is a later segment, so unconfigured
   installs list nothing rather than an invented catalog. *)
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

let read_stdin_all () =
  let buf = Buffer.create 1024 in
  (try
     while true do
       Buffer.add_channel buf stdin 4096
     done
   with End_of_file -> ());
  Buffer.contents buf

(* Transport seam: no provider catalog/credential resolution is wired
   yet, so an unconfigured run fails with the original runner wording
   instead of inventing a default provider. A configured model with
   no available catalog entry is "Model unavailable", matching
   SessionRunnerModel.ModelUnavailableError. *)
let unconfigured_transport ctx (request : Run_cmd.request) _emit =
  let model =
    match request.model with
    | Some _ -> request.model
    | None ->
        Option.map
          (fun (ref : Model_ref.t) ->
            {
              Message.id = ref.model_id;
              providerID = ref.provider_id;
              variant = ref.variant;
            })
          ctx.config.Config.model
  in
  match model with
  | None ->
      Error
        (Printf.sprintf "No model is available for session %s"
           request.session_id)
  | Some model ->
      Error
        (Printf.sprintf "Model unavailable: %s/%s" model.providerID model.id)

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
            match read_stdin_all () with "" -> None | text -> Some text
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
            ~transport:(unconfigured_transport ctx) ~sink ?piped options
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
               let code = Mini.run ~options session in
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
    match ctx.config.Config.model with
    | Some ref -> (Some ref.Model_ref.model_id, Some ref.provider_id, ref.variant)
    | None -> (None, None, None)
  in
  let code =
    Tui_notty.run ?model ?provider ?variant ~directory session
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

let auth_command = function
  | [] ->
      print_string auth_help;
      0
  | ("--help" | "-h") :: _ ->
      print_string auth_help;
      0
  | ("--version" | "-v") :: _ -> print_version ()
  | "list" :: rest -> auth_list_command rest
  | arg :: _ when String.length arg > 0 && arg.[0] = '-' ->
      error_exit auth_help
        (Printf.sprintf "Unrecognized flag: %s in command opencode auth" arg)
  | arg :: _ ->
      error_exit auth_help
        (Printf.sprintf "No command named \"%s\" in opencode auth" arg)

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
          print_string (Auth_models.models_output (configured_models ctx));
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
                 (match ctx.db with
                  | Some db -> ignore (Sqlite_store.remove_session db session_id)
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

let session_command = function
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
        (Printf.sprintf "No command named \"%s\" in opencode session" arg)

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

let debug_command = function
  | [] ->
      print_string debug_help;
      0
  | ("--help" | "-h") :: _ ->
      print_string debug_help;
      0
  | ("--version" | "-v") :: _ -> print_version ()
  | "paths" :: rest -> debug_paths_command rest
  | arg :: _ when String.length arg > 0 && arg.[0] = '-' ->
      error_exit debug_help
        (Printf.sprintf "Unrecognized flag: %s in command opencode debug" arg)
  | arg :: _ ->
      error_exit debug_help
        (Printf.sprintf "No command named \"%s\" in opencode debug" arg)

(* --- root --- *)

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

let run argv =
  match Array.to_list argv with
  | [] -> 1
  | [ _ ] -> root_command []
  | _ :: "run" :: rest -> run_command rest
  | _ :: "mini" :: rest -> mini_command rest
  | _ :: "auth" :: rest -> auth_command rest
  | _ :: "models" :: rest -> models_command rest
  | _ :: "session" :: rest -> session_command rest
  | _ :: "debug" :: rest -> debug_command rest
  | _ :: rest -> root_command rest
