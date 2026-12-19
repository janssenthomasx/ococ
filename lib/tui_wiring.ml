(* Root TUI wiring: the terminal loop and real-data feeding that
   switch the root command from the Tui_live shell to the Tui_app
   integrated state machine (sidebar/input/dialog/themes/live),
   interface 1:1 opencode. Tui_app stays pure; this module owns
   the notty terminal, snapshot builders from the real catalog /
   agent registry / session store / filesystem, and the effects
   Tui_app returns as actions (submit drive, shell command,
   session activation, model/agent/theme selection, editor).

   The cli root command keeps its context loading (config, store,
   catalog, credentials, runner transport) and hands the pieces
   here: [data_of] builds the snapshots, [run] is a drop-in for
   Tui_live.run with the same transport shape. *)

let timing_log = Tui_util.timing_log

(* app.exit requested mid-turn: deferred until the turn settles,
   then unwinds the loop *)
exception Exit_loop

(* --- snapshot data fed to Tui_app --- *)

type data = {
  models : Tui_dialog.model_entry list;
  agents : (string * string option) list;
  agent_colors : (string * string option) list;
  sessions : Tui_dialog.session_entry list;
  session_all_projects : bool;
  session_pinned : string list;
  session_tabs_enabled : bool;
  candidates : Tui_input.candidates;
  commands : Tui_dialog.command list;
  themes : Tui_themes.registry;
  theme_name : string;
  theme_mode : Tui_theme.mode;
  screens : Tui_screens.data;
  usage_lines : string list;
  usage_view : Tui_dialogs.usage_view;
  settings_stored : Tui_dialogs.setting -> Tui_dialogs.setting_value option;
  integrations : Connect.integration list;
  mcp_servers : Tui_dialogs.mcp_server list;
  plugin_failed : int;
  skills : Tui_dialogs.skill_load;
  debug_entries : Tui_dialogs.debug_entry list;
  model_variants : (string * string list) list;
  context_limits : (string * int) list;
  plugin_commands : Tui_plugin_js.command list;
  workspace_name : string option;
  (* default model (provider, id) once the catalog has landed;
     fills an empty first-frame selection on refresh *)
  default_model : (string * string) option;
  goal : Tui_screens.goal_view option;
}

let empty_data =
  {
    models = [];
    agents = [];
    agent_colors = [];
    sessions = [];
    session_all_projects = false;
    session_pinned = [];
    session_tabs_enabled = true;
    candidates = Tui_input.no_candidates;
    commands = Tui_dialog.default_commands;
    themes = Tui_themes.empty_registry;
    theme_name = "opencode";
    theme_mode = Tui_theme.Dark;
    screens = Tui_screens.default_data;
    usage_lines = [];
    usage_view = Tui_dialogs.Usage_lines_view [];
    settings_stored = (fun _ -> None);
    integrations = [];
    mcp_servers = [];
    plugin_failed = 0;
    skills = Tui_dialogs.Loaded [];
    debug_entries = [];
    model_variants = [];
    context_limits = [];
    plugin_commands = [];
    workspace_name = None;
    default_model = None;
    goal = None;
  }

(* dialog-model.tsx entries from the usable catalog: enabled chat
   models, free = every cost tier input 0 (the opencode free
   models when signed out). Provider name is the category. *)
(* model-options.tsx ModelDetail: input modalities, context
   window, Reasoning when variants exist (price omitted in the
   free dialog, shown as Free/price in the connected one) *)
let model_detail (model : Models_catalog.model_info) =
  let tokens value =
    if value >= 1_000_000 then
      Printf.sprintf "%.1fM" (float_of_int value /. 1_000_000.)
    else if value >= 1_000 then
      Printf.sprintf "%dK" (int_of_float (Float.round (float_of_int value /. 1000.)))
    else string_of_int value
  in
  let modality value =
    if value = "pdf" then "PDF"
    else String.capitalize_ascii value
  in
  let facts =
    List.filter
      (fun fact -> fact <> "")
      [
        String.concat ", " (List.map modality model.capabilities.input);
        tokens model.limit_context;
        (if model.variants <> [] then "Reasoning" else "");
      ]
  in
  match facts with [] -> None | _ -> Some (String.concat " · " facts)

let models_of_catalog ?workspace_name (catalog : Models_catalog.catalog) =
  let preference = Model_preference.load () in
  let favorite_rank provider_id model_id =
    let rec go index = function
      | [] -> None
      | (item : Model_preference.model) :: rest ->
          if item.provider_id = provider_id && item.model_id = model_id
          then Some index
          else go (index + 1) rest
    in
    go 0 preference.favorite
  in
  let recent_rank provider_id model_id =
    let rec go index = function
      | [] -> None
      | (item : Model_preference.model) :: rest ->
          if item.provider_id = provider_id && item.model_id = model_id
          then Some index
          else go (index + 1) rest
    in
    go 0 preference.recent
  in
  (* Model.available order: enabled chat models, newest release
     first (preferred free first when only free models are
     available); dialog-model drops deprecated models. The catalog
     here is already restricted to available providers by the
     caller (build_data), like the server's model.list. *)
  let provider_name_of provider_id =
    match
      List.find_opt
        (fun (snapshot : Models_catalog.snapshot) ->
          snapshot.provider.id = provider_id)
        catalog
    with
    | Some snapshot -> (
        match workspace_name with
        | Some workspace
          when snapshot.provider.id = "opencode"
               && snapshot.provider.name = "OpenCode" && workspace <> "" ->
            workspace ^ " / OpenCode"
        | _ -> snapshot.provider.name)
    | None -> provider_id
  in
  Models_catalog.available_models catalog
  |> List.filter (fun (model : Models_catalog.model_info) ->
         model.status <> "deprecated")
  |> List.map (fun (model : Models_catalog.model_info) ->
             {
               Tui_dialog.provider_id = model.provider_id;
               provider_name = provider_name_of model.provider_id;
               model_id = model.model_id;
               name = model.name;
               favorite =
                 favorite_rank model.provider_id model.model_id <> None;
               favorite_rank =
                 favorite_rank model.provider_id model.model_id;
               detail_text = model_detail model;
               recent_rank = recent_rank model.provider_id model.model_id;
               free =
                 model.cost <> []
                 && List.for_all
                      (fun (cost : Models_catalog.cost) -> cost.input = 0.)
                      model.cost;
             })

(* Agent dialog / cycle list: selectable agents only (primary,
   not hidden), selected default first (Agent.list order). *)
let agents_of_registry registry =
  Agent.list registry
  |> List.filter_map (fun (agent : Agent.info) ->
         match Agent.selectable (Some agent) with
         | None -> None
         | Some agent -> Some (agent.id, agent.description))

(* context/local.tsx visible agents (!hidden, subagents included)
   with config color overrides; color index is into this list *)
let agent_colors_of_registry registry =
  Agent.list registry
  |> List.filter_map (fun (agent : Agent.info) ->
         if agent.hidden then None else Some (agent.id, agent.color))

(* autocomplete.tsx @agent candidates: subagent + all agents
   (!hidden && mode !== "primary"), shown as @id, no description *)
let mention_agents_of_registry registry =
  Agent.list registry
  |> List.filter_map (fun (agent : Agent.info) ->
         if agent.hidden || agent.mode = Agent.Primary then None
         else Some (agent.id, None))

(* util/session-title-fallback withTimestampedFallback *)
let session_title_fallback (session : Session.t) =
  match session.title with
  | Some title -> title
  | None ->
      let tm =
        Unix.gmtime (Int64.to_float session.time_created /. 1000.)
      in
      Printf.sprintf "%s session - %04d-%02d-%02dT%02d:%02d:%02d.%03dZ"
        (if session.parentID = None then "New" else "Child")
        (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min
        tm.tm_sec
        (Int64.to_int (Int64.rem session.time_created 1000L))

(* dialog-session-list.tsx snapshot: every session the picker can
   reach (scoped list, global pins, exact-id lookup); the dialog
   applies scope/search/order/limit. Footer is the relative
   directory basename (truncated 25) when the session root is
   outside the current directory. *)
let session_entry_of ?directory (session : Session.t) =
  let footer =
    match directory with
    | Some current
      when session.location.directory <> ""
           && session.location.directory <> current ->
        let base = Filename.basename session.location.directory in
        Some
          (if String.length base > 25 then String.sub base 0 25 else base)
    | _ -> None
  in
  let gutter =
    if
      List.exists
        (fun request -> request.Permission.session_id = session.id)
        (Permission.pending_requests ())
    then Some "!"
    else if Session_execution.is_active session.id then Some "◐"
    else None
  in
  Tui_dialog.make_session_entry ~id:session.id
    ~title:(session_title_fallback session)
    ~directory:session.location.directory ~project_id:session.projectID
    ?subpath:session.subpath ?parent_id:session.parentID
    ~archived:(session.time_archived <> None)
    ~created_ms:session.time_created ~updated_ms:session.time_updated
    ?footer ?gutter ()

let sessions_of_store ?directory ?(limit = 500) store =
  Session_store.list store ~limit ()
  |> List.map (session_entry_of ?directory)

(* context/storage.tsx session-list prefs + context/local.tsx
   pinned sessions: state/latest/tui/session-list.json
   {"allProjects":bool}, state/session.json {"pinned":[...]} *)
let session_list_path () =
  Filename.concat
    (Global_paths.current ()).state
    "latest/tui/session-list.json"

let pinned_path () =
  Filename.concat (Global_paths.current ()).state "session.json"

let read_json_file path =
  try
    let channel = open_in_bin path in
    let text = really_input_string channel (in_channel_length channel) in
    close_in channel;
    (match Json.parse text with Ok json -> Some json | Error _ -> None)
  with _ -> None

let write_json_file path json =
  try
    let dir = Filename.dirname path in
    let rec mkdir_p dir =
      if dir <> "" && dir <> "." && not (Sys.file_exists dir) then begin
        mkdir_p (Filename.dirname dir);
        try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ()
      end
    in
    mkdir_p dir;
    let tmp = path ^ ".tmp" in
    let channel = open_out_bin tmp in
    output_string channel (Json.to_string json);
    close_out channel;
    Sys.rename tmp path
  with _ -> ()

let load_session_all_projects ~tabs_scope =
  match read_json_file (session_list_path ()) with
  | Some json -> (
      match Json.find "allProjects" json with
      | Some (Json.Bool value) -> value
      | _ -> tabs_scope <> "cwd")
  | None -> tabs_scope <> "cwd"

let save_session_all_projects value =
  write_json_file (session_list_path ())
    (Json.Object [ ("allProjects", Json.Bool value) ])

let load_pinned () =
  match read_json_file (pinned_path ()) with
  | Some json -> (
      match Json.find "pinned" json with
      | Some (Json.Array items) ->
          List.filter_map
            (function Json.String id -> Some id | _ -> None)
            items
      | _ -> [])
  | None -> []

let save_pinned pinned =
  write_json_file (pinned_path ())
    (Json.Object
       [
         ( "pinned",
           Json.Array (List.map (fun id -> Json.String id) pinned) );
       ])

let tabs_enabled_of settings_stored =
  match
    List.find_opt
      (fun (setting : Tui_dialogs.setting) ->
        setting.path = [ "tabs"; "mode" ])
      Tui_dialogs.settings
  with
  | Some setting -> (
      match settings_stored setting with
      | Some (Tui_dialogs.SString "off") -> false
      | _ -> true)
  | None -> true

(* @file candidates: walk the project directory, skipping VCS and
   dependency trees, capped so a huge tree cannot stall startup.
   Ranking stays with Tui_input's fuzzy filter over these. *)
let file_candidates ?(cap = 2000) ?(prefix = "") ?(kind = Tui_input.OFile) directory =
  let skip = [ ".git"; "node_modules"; "_build"; ".opencode" ] in
  let found = ref [] in
  let count = ref 0 in
  (* Slow mounts (WSL /mnt) can make each stat tens of ms; bound
     the walk so @file completion degrades to a partial list
     instead of pinning the startup thread for tens of seconds. *)
  let deadline = Unix.gettimeofday () +. 2. in
  let expired () = Unix.gettimeofday () > deadline in
  let rec walk depth relative =
    if !count < cap && depth <= 8 && not (expired ()) then begin
      let absolute =
        if relative = "" then directory
        else Filename.concat directory relative
      in
      match Sys.readdir absolute with
      | exception Sys_error _ -> ()
      | entries ->
          Array.sort String.compare entries;
          Array.iter
            (fun entry ->
              if
                !count < cap && not (List.mem entry skip)
                && (!count land 63 <> 0 || not (expired ()))
              
              then begin
                let rel =
                  if relative = "" then entry else relative ^ "/" ^ entry
                in
                let path = Filename.concat directory rel in
                let is_dir =
                  try Sys.is_directory path with Sys_error _ -> false
                in
                if is_dir then begin
                  (* file.find entries include directories (value
                     with trailing slash); tab expands them *)
                  incr count;
                  found :=
                    {
                      Tui_input.display = prefix ^ rel ^ "/";
                      value = prefix ^ rel ^ "/";
                      description = None;
                      kind;
                      is_directory = true;
                      aliases = [];
                      queueable = false;
                      takes_arguments = false;
                      command_id = None;
                    }
                    :: !found;
                  walk (depth + 1) rel
                end
                else begin
                  incr count;
                  found :=
                    {
                      Tui_input.display = prefix ^ rel;
                      value = prefix ^ rel;
                      description = None;
                      kind;
                      is_directory = false;
                      aliases = [];
                      queueable = false;
                      takes_arguments = false;
                      command_id = None;
                    }
                    :: !found
                end
              end)
            entries
    end
  in
  walk 0 "";
  List.rev !found

(* reference.list entries for @ completion: (name, path,
   description shown after a space, hidden) *)
type reference_candidate = {
  ref_name : string;
  ref_path : string;
  ref_description : string option;
  ref_hidden : bool;
}

let candidates_of ?(files = true) ?(skills = []) ?(references = [])
    ?(server_commands = []) ?(goal_enabled = true) ~plugin_commands ~directory ~agents
    ~commands () =
  ignore commands;
  {
    (* The @file walk stats the whole tree (seconds on a large
       home directory or a slow WSL mount); the original searches
       files on demand, so the light first-frame build skips it
       and the startup-thread full build fills it in. *)
    Tui_input.files =
      (if files then
         file_candidates directory
         @ List.concat_map
             (fun reference ->
               if reference.ref_hidden then []
               else
                 file_candidates ~cap:500
                   ~prefix:(reference.ref_name ^ "/")
                   ~kind:Tui_input.OReference reference.ref_path)
             references
       else []);
    agents =
      List.map
        (fun (id, description) ->
          {
            Tui_input.display = "@" ^ id;
            value = id;
            description;
            kind = Tui_input.OAgent;
            is_directory = false;
            aliases = [];
            queueable = false;
            takes_arguments = false;
                      command_id = None;
          })
        agents;
    skills =
      List.map
        (fun (skill : Tui_dialogs.skill) ->
          {
            Tui_input.display = "@" ^ skill.id;
            value = skill.id;
            description = skill.description;
            kind = Tui_input.OSkill;
            is_directory = false;
            aliases = [];
            queueable = false;
            takes_arguments = false;
            command_id = None;
          })
        skills;
    references =
      references
      |> List.filter (fun reference -> not reference.ref_hidden)
      |> List.map (fun reference ->
             {
               Tui_input.display = "@" ^ reference.ref_name;
               value = reference.ref_name;
               description = reference.ref_description;
               kind = Tui_input.OReference;
               is_directory = true;
               aliases = [];
               queueable = false;
               takes_arguments = false;
               command_id = None;
             });
    commands =
      (* slash completion candidates are the Tui_slash registry
         (display "/name", padded, aliases, argument commands
         insert); palette-only commands have no slash entry.
         [commands] still drives the command palette. *)
      Tui_slash.completion_options ~goal_enabled
        ~server:
          (List.map
             (fun (name, description) ->
               {
                 Tui_slash.server_name = name;
                 server_description = description;
               })
             server_commands)
        ~plugin:
          (List.filter_map
             (fun (c : Tui_plugin_js.command) ->
               match (c.id, c.slash_name) with
               | Some id, Some name ->
                   Some
                     {
                       Tui_slash.plugin_id = id;
                       plugin_name = name;
                       plugin_aliases = c.slash_aliases;
                       plugin_description =
                         (match c.description with
                          | Some _ as d -> d
                          | None -> c.title);
                       plugin_arguments = c.slash_arguments;
                     }
               | _ -> None)
             plugin_commands)
        ();
  }

(* Sidebar usage from the session history: last assistant tokens
   and summed cost (routes/session/sidebar context section).
   contextUsage (util/session.ts): last assistant with usage,
   tokens <= 0 hides, percent from that assistant's model limit. *)
let usage_of_session session =
  let tokens = ref None and cost = ref 0. and model = ref None in
  List.iter
    (function
      | Message.Assistant { tokens = Some t; cost = c; model = m; _ } ->
          let total =
            int_of_float
              (t.Message.input +. t.output +. t.reasoning
             +. t.cache_read +. t.cache_write)
          in
          tokens := (if total > 0 then Some total else None);
          model := Some m;
          cost := !cost +. Option.value c ~default:0.
      | Message.Assistant { cost = c; _ } ->
          cost := !cost +. Option.value c ~default:0.
      | _ -> ())
    (Session.history session);
  (!tokens, !cost, !model)

(* util/todo.ts sessionTodos: last completed todowrite input. *)
let todos_of_session session =
  let found = ref [] in
  List.iter
    (function
      | Message.Assistant { content; _ } ->
          List.iter
            (function
              | Message.Tool
                  {
                    name = "todowrite";
                    state = Message.Completed { input; _ };
                    _;
                  } -> (
                  match List.assoc_opt "todos" input with
                  | Some (Message.Array items) ->
                      found :=
                        List.filter_map
                          (fun item ->
                            let field name =
                              match item with
                              | Message.Object fields ->
                                  List.assoc_opt name fields
                              | _ -> None
                            in
                            match (field "content", field "status") with
                            | Some (Message.String content), status ->
                                Some
                                  {
                                    Tui_sidebar.content;
                                    status =
                                      (match status with
                                       | Some (Message.String "in_progress") ->
                                           Tui_sidebar.In_progress
                                       | Some (Message.String "completed") ->
                                           Tui_sidebar.Completed
                                       | Some (Message.String "cancelled") ->
                                           Tui_sidebar.Cancelled
                                       | _ -> Tui_sidebar.Pending);
                                  }
                            | _ -> None)
                          items
                  | _ -> ())
              | _ -> ())
            content
      | _ -> ())
    (Session.history session);
  !found

(* feature-plugins/sidebar/limit.tsx: workspace limit row for the
   selected model from the usage snapshot ("$X left" footer). *)
let limit_of_usage usage_view provider model =
  match usage_view with
  | Tui_dialogs.Usage_limits_view { rows; _ } ->
      let value = provider ^ "/" ^ model in
      List.find_map
        (fun (row : Tui_dialogs.usage_row) ->
          if row.usage_value <> value then None
          else
            match row.usage_footer with
            | Some footer
              when String.length footer > 6
                   && String.sub footer 0 1 = "$"
                   && String.sub footer (String.length footer - 5) 5
                      = " left" ->
                let amount =
                  String.sub footer 1 (String.length footer - 6)
                in
                (match float_of_string_opt amount with
                 | Some left -> Some (left, row.usage_footer_danger)
                 | None -> None)
            | _ -> None)
        rows
  | _ -> None

let sidebar_title = session_title_fallback

let sidebar_of ?context_limit ?(context_limits = []) ?usage_view
    ?provider ?model ?previous ?(mcp_servers = [])
    ?(onboarding = false) ~directory ~theme ~color_enabled session =
  let tokens, cost, last_model = usage_of_session session in
  let limit =
    match last_model with
    | Some m ->
        List.assoc_opt (m.Message.providerID ^ "/" ^ m.Message.id)
          context_limits
    | None -> None
  in
  let limit = match limit with Some _ -> limit | None -> context_limit in
  let percent =
    match (tokens, limit) with
    | Some tokens, Some limit when limit > 0 ->
        Some
          (int_of_float
             (Float.round (float_of_int tokens /. float_of_int limit *. 100.)))
    | _ -> None
  in
  let mcp =
    List.map
      (fun (server : Tui_dialogs.mcp_server) ->
        {
          Tui_sidebar.name = server.name;
          status =
            (match server.status with
             | "connected" -> Tui_sidebar.Connected
             | "failed" -> Tui_sidebar.Failed
             | "disabled" -> Tui_sidebar.Disabled
             | "needs_auth" -> Tui_sidebar.Needs_auth
             | _ -> Tui_sidebar.Pending_mcp);
        })
      mcp_servers
  in
  let limit_left, limit_danger =
    match (usage_view, provider, model) with
    | Some view, Some provider, Some model -> (
        match limit_of_usage view provider model with
        | Some (left, danger) -> (Some left, danger)
        | None -> (None, false))
    | _ -> (None, false)
  in
  let visible, mcp_open, todo_open, scroll =
    match previous with
    | Some (prev : Tui_sidebar.sidebar) ->
        (prev.visible, prev.mcp_open, prev.todo_open, prev.scroll)
    | None ->
        ( true,
          Tui_sidebar.load_mcp_open (),
          Tui_sidebar.load_todo_open (),
          0 )
  in
  Tui_sidebar.create_sidebar ~visible ~mcp_open ~todo_open ~scroll
    ~title:(sidebar_title session)
    ~title_pending:(session.title = None) ?tokens ?percent ~cost
    ?limit_left ~limit_danger ~mcp ~todos:(todos_of_session session)
    ~onboarding
    ~directory:
      (let shown =
         Tui_util.abbreviate_home
           ~home:(Option.value (Sys.getenv_opt "HOME") ~default:"")
           directory
       in
       match Tui.git_branch directory with
       | Some branch -> shown ^ ":" ^ branch
       | None -> shown)
    ~theme ~color_enabled ()

(* command-palette.tsx: named palette commands from every
   keymap layer, plugin commands included; title falls back to
   id, category is the command group. *)
let palette_commands plugin_commands =
  Tui_dialog.default_commands
  @ List.map
      (fun (c : Tui_plugin_js.command) ->
        (* inline commands (bind only, no id) dispatch by key;
           palette commands require an id in the original *)
        let id = Option.value c.id ~default:("plugin.command:" ^ c.key) in
        Tui_dialog.make_command ~id
          ~title:(Option.value c.title ~default:id)
          ~group:(Option.value c.group ~default:"")
          ?description:c.description
          ~shortcut:(Option.value c.bind ~default:"")
          ~suggested:c.suggested
          ~palette:(c.palette && c.id <> None)
          ~enabled:c.enabled ~bind_disabled:c.bind_disabled
          ~layer_mode:c.layer_mode ~layer_priority:c.layer_priority
          ~layer_enabled:c.layer_enabled
          ~layer_target_active:c.layer_target_active
          ~key_only:(String.length c.key >= 8 && String.sub c.key 0 8 = "binding:")
          ())
      plugin_commands

let tabs_scope_of settings_stored =
  match
    List.find_opt
      (fun (setting : Tui_dialogs.setting) ->
        setting.path = [ "tabs"; "scope" ])
      Tui_dialogs.settings
  with
  | Some setting -> (
      match settings_stored setting with
      | Some (Tui_dialogs.SString "global") -> "global"
      | _ -> "cwd")
  | None -> "cwd"

let data_of ?commands ?(plugin_commands = []) ?(server_commands = [])
    ?(goal_enabled = true)
    ?(plugin_slot_texts = []) ?plugin_panel
    ?default_model ?goal
    ?workspace_name
    ?themes ?theme_name ?theme_mode ?screens
    ?(usage_lines = []) ?usage_view
    ?(settings_stored = fun _ -> None) ?(integrations = [])
    ?(mcp_servers = []) ?plugin_failed ?(skills = Tui_dialogs.Loaded [])
    ?(references = [])
    ?(debug_entries = []) ?(light = false) ~directory ~catalog ~agents
    ~store () =
  (* context/theme.tsx: active theme is config.theme.name or
     "opencode"; mode is config.theme.mode when dark/light. The
     settings store carries the same cli.json values, so a theme
     picked in /themes (or set for the original) is the theme
     rendered here -- default opencode, whose dialog selection is
     background.action.primary.focused (classic primary orange
     #fab283 in dark mode, as shipped in v2.5.1). *)
  let setting_string path =
    match
      List.find_opt
        (fun (setting : Tui_dialogs.setting) -> setting.path = path)
        Tui_dialogs.settings
    with
    | Some setting -> (
        match settings_stored setting with
        | Some (Tui_dialogs.SString value) when value <> "" -> Some value
        | _ -> None)
    | None -> None
  in
  (* context/theme.tsx onMount syncCustomThemes:
     discoverThemes(configDirectories(config, cwd)) feeds
     setCustomThemes; on failure the active theme falls back
     to opencode. Explicit [themes] (tests) skips discovery. *)
  let themes, theme_discovery_ok =
    match themes with
    | Some themes -> (themes, true)
    | None ->
        Tui_themes.discover_registry
          ~config:(Global_paths.current ()).config ~cwd:directory
  in
  let theme_name =
    if not theme_discovery_ok then "opencode"
    else
      match theme_name with
      | Some name -> name
      | None ->
          Option.value (setting_string [ "theme"; "name" ])
            ~default:"opencode"
  in
  let theme_mode =
    match theme_mode with
    | Some mode -> mode
    | None -> (
        match setting_string [ "theme"; "mode" ] with
        | Some "light" -> Tui_theme.Light
        | _ -> Tui_theme.Dark)
  in
  let t_models = Unix.gettimeofday () in
  let models = models_of_catalog ?workspace_name catalog in
  timing_log "data_of.models" t_models;
  let t_sessions = Unix.gettimeofday () in
  let sessions = sessions_of_store ~directory store in
  timing_log "data_of.sessions" t_sessions;
  let agent_list = agents_of_registry agents in
  let commands =
    Option.value commands ~default:(palette_commands plugin_commands)
  in
  {
    models;
    agents = agent_list;
    agent_colors = agent_colors_of_registry agents;
    sessions;
    session_all_projects =
      load_session_all_projects ~tabs_scope:(tabs_scope_of settings_stored);
    session_pinned = load_pinned ();
    session_tabs_enabled = tabs_enabled_of settings_stored;
    candidates =
      (let t = Unix.gettimeofday () in
       let result =
         candidates_of ~files:(not light) ~plugin_commands
           ~server_commands ~goal_enabled ~directory
           ~skills:
             (match skills with
              | Tui_dialogs.Loaded loaded -> loaded
              | Tui_dialogs.Loading | Tui_dialogs.Failed _ -> [])
           ~references
           ~agents:(mention_agents_of_registry agents) ~commands ()
       in
       timing_log "data_of.candidates" t;
       result);
    commands;
    themes;
    theme_name;
    theme_mode;
    screens =
      {
        (Option.value screens ~default:Tui_screens.default_data) with
        Tui_screens.plugin_slot_texts;
        plugin_panel;
      };
    usage_lines;
    usage_view =
      Option.value usage_view
        ~default:(Tui_dialogs.Usage_lines_view usage_lines);
    settings_stored;
    integrations;
    mcp_servers;
    plugin_failed =
      (match plugin_failed with
       | Some count -> count
       | None ->
           (* home/footer.tsx Plugins: failed TUI + failed server *)
           (match screens with
            | Some screens ->
                List.length
                  (List.filter
                     (fun (e : Tui_feature.plugin_entry) ->
                       e.status = "failed")
                     screens.Tui_screens.plugin_entries)
            | None -> 0));
    skills;
    debug_entries;
    context_limits =
      List.concat_map
        (fun (snapshot : Models_catalog.snapshot) ->
          List.map
            (fun (model : Models_catalog.model_info) ->
              ( model.provider_id ^ "/" ^ model.model_id,
                model.limit_context ))
            snapshot.models)
        catalog;
    model_variants =
      List.concat_map
        (fun (snapshot : Models_catalog.snapshot) ->
          List.filter_map
            (fun (model : Models_catalog.model_info) ->
              if model.variants = [] then None
              else
                Some
                  ( model.provider_id ^ "/" ^ model.model_id,
                    List.map
                      (fun (v : Models_catalog.variant) -> v.id)
                      model.variants ))
            snapshot.models)
        catalog;
    plugin_commands;
    workspace_name;
    default_model;
    goal;
  }

(* sidebar/footer.tsx: getting-started card while no provider is
   connected (free models alone do not count) *)
let onboarding_of data =
  (not (Tui_sidebar.onboarding_dismissed ()))
  && not
    (List.exists
       (fun (model : Tui_dialog.model_entry) ->
         not (model.free && model.provider_id = "opencode"))
       data.models)

(* --- state construction --- *)

let create_state ?width ?height ?agent ?model ?provider ?variant
    ?color_enabled ?(auto = false) ~directory ~data session =
  let variant =
    match (variant, provider, model) with
    | Some _, _, _ -> variant
    | None, Some provider_id, Some model_id ->
        Model_preference.resolve_variant (Model_preference.load ())
          { Model_preference.provider_id; model_id }
    | None, _, _ -> None
  in
  let theme =
    match Tui_themes.resolve data.themes data.theme_name data.theme_mode with
    | Ok theme -> theme
    | Error _ -> Tui_theme.default
  in
  (* promptDisplay labels from the catalog (context/local.tsx
     parsed): model/provider display names for the metadata row *)
  let entry =
    match (provider, model) with
    | Some provider_id, Some model_id ->
        List.find_opt
          (fun (e : Tui_dialog.model_entry) ->
            e.provider_id = provider_id && e.model_id = model_id)
          data.models
    | _ -> None
  in
  (* context/local.tsx current(): no explicit choice falls back
     to agents().at(0), i.e. the selected default (default_agent
     config / build / first selectable), list order puts it first *)
  let agent_id =
    Option.value agent
      ~default:
        (match data.agents with (id, _) :: _ -> id | [] -> "build")
  in
  let agent_index =
    let rec go i = function
      | [] -> 0
      | (id, _) :: _ when id = agent_id -> i
      | _ :: rest -> go (i + 1) rest
    in
    go 0 data.agent_colors
  in
  let tui =
    Tui.create ~agent:agent_id ?model ?provider
      ?agent_color_override:
        (Option.value (List.assoc_opt agent_id data.agent_colors)
           ~default:None)
      ~agent_index
      ?model_label:(Option.map (fun e -> e.Tui_dialog.name) entry)
      ?provider_label:
        (Option.map (fun e -> e.Tui_dialog.provider_name) entry)
      ?variant ~directory ~theme ?color_enabled ~auto
      ?context_limit:
        (match (provider, model) with
         | Some provider_id, Some model_id ->
             List.assoc_opt (provider_id ^ "/" ^ model_id)
               data.context_limits
         | _ -> None)
      ~thinking_show:data.screens.session_thinking_show
      ~session_grouping_auto:data.screens.session_grouping_auto
      ~session_verbosity:data.screens.session_verbosity
      ~session_markdown_source:data.screens.session_markdown_source
      ~tps_show:data.screens.session_tps session
  in
  let sidebar =
    sidebar_of
      ?context_limit:tui.context_limit ~context_limits:data.context_limits
      ~usage_view:data.usage_view ?provider ?model
      ~mcp_servers:data.mcp_servers
      ~onboarding:(onboarding_of data) ~directory ~theme
      ~color_enabled:tui.color_enabled session
  in
  let tabs =
    let stored =
      Tui_sidebar.load_stored_tabs
        ~scope:(tabs_scope_of data.settings_stored) ~directory ()
    in
    let session_id = Session.id session in
    let tabs =
      if
        List.exists
          (fun (tab : Tui_sidebar.tab) -> tab.session_id = session_id)
          stored
      then stored
      else if Session.history session = [] then
        stored
        @ [
            Tui_sidebar.make_tab ~title:Tui_sidebar.new_session_tab_title
              ~draft:true session_id;
          ]
      else
        stored
        @ [ Tui_sidebar.make_tab ?title:session.Session.title session_id ]
    in
    Tui_sidebar.create_tabs ~theme ~color_enabled:tui.color_enabled tabs
      session_id
  in
  Tui_app.create ?width ?height ~sidebar ~tabs ~candidates:data.candidates
    ~commands:data.commands ~models:data.models ~agents:data.agents
    ~agent_colors:data.agent_colors
    ~sessions:data.sessions
    ~session_all_projects:data.session_all_projects
    ~session_pinned:data.session_pinned
    ~session_tabs_enabled:data.session_tabs_enabled
    ~integrations:data.integrations
    ~mcp_servers:data.mcp_servers ~plugin_failed:data.plugin_failed ~skills:data.skills
    ~settings_stored:data.settings_stored ~usage_lines:data.usage_lines
    ~usage_view:data.usage_view
    ~debug_entries:data.debug_entries ~screens:data.screens
    ~variants:
      (match (provider, model) with
       | Some provider_id, Some model_id ->
           Option.value
             (List.assoc_opt (provider_id ^ "/" ^ model_id)
                data.model_variants)
             ~default:[]
       | _ -> [])
    ?variant_current:variant ~model_variants:data.model_variants
    ~themes:data.themes
    ~theme_name:data.theme_name ~theme_mode:data.theme_mode tui

(* Sidebar Context is reactive in the original (context.tsx memo
   over the message list): each step finish lands usage on the
   assistant message and the tokens/percent/cost rows update
   mid-turn, not only when the turn settles. The drive ticker
   calls this on its tick; unchanged usage returns the same
   state so the draw skip still applies. *)
let refresh_sidebar_usage state data =
  let tui = Tui_app.tui state in
  let tokens, cost, last_model = usage_of_session tui.Tui.session in
  let limit =
    match last_model with
    | Some m ->
        List.assoc_opt (m.Message.providerID ^ "/" ^ m.Message.id)
          data.context_limits
    | None -> None
  in
  let limit = match limit with Some _ -> limit | None -> tui.Tui.context_limit in
  let percent =
    match (tokens, limit) with
    | Some tokens, Some limit when limit > 0 ->
        Some
          (int_of_float
             (Float.round (float_of_int tokens /. float_of_int limit *. 100.)))
    | _ -> None
  in
  let sidebar = state.Tui_app.sidebar in
  if sidebar.Tui_sidebar.tokens = tokens
     && sidebar.Tui_sidebar.percent = percent
     && sidebar.Tui_sidebar.cost = cost
  then state
  else
    {
      state with
      Tui_app.sidebar =
        { sidebar with Tui_sidebar.tokens; percent; cost };
    }

(* Refresh the caller-fed snapshots in place (catalog/store may
   have changed under a running turn); dialog and input survive.
   The diff viewer's session-local picks (base/source/detail and
   its loaded files) survive a refresh whose snapshot carries no
   diff of its own, and an open panel is rebuilt from the fresh
   data (open_panel's guards keep diff expansion, plugin
   selection and stats scroll). *)
let refresh_data state data =
  let screens =
    let fresh = data.screens and old = state.Tui_app.screens in
    {
      fresh with
      Tui_screens.diff_base =
        (match fresh.Tui_screens.diff_base with
         | Some _ as base -> base
         | None -> old.Tui_screens.diff_base);
      diff_source =
        (if fresh.Tui_screens.diff_files = [] then
           old.Tui_screens.diff_source
         else fresh.Tui_screens.diff_source);
      diff_source_detail =
        (if fresh.Tui_screens.diff_files = [] then
           old.Tui_screens.diff_source_detail
         else fresh.Tui_screens.diff_source_detail);
      diff_files =
        (if fresh.Tui_screens.diff_files = [] then
           old.Tui_screens.diff_files
         else fresh.Tui_screens.diff_files);
      diff_loading =
        fresh.Tui_screens.diff_loading
        && old.Tui_screens.diff_files = [];
    }
  in
  let state =
    let tui = Tui_app.tui state in
    let provider, model =
      if tui.Tui.model <> "" then (tui.Tui.provider, tui.Tui.model)
      else
        match data.default_model with
        | Some (provider, model) -> (provider, model)
        | None -> (tui.Tui.provider, tui.Tui.model)
    in
    match
      List.find_opt
        (fun (e : Tui_dialog.model_entry) ->
          e.provider_id = provider && e.model_id = model)
        data.models
    with
    | Some entry ->
        Tui_app.set_model_labels state ~provider ~model
          ~model_label:entry.Tui_dialog.name
          ~provider_label:entry.Tui_dialog.provider_name
          ~context_limit:
            (List.assoc_opt (provider ^ "/" ^ model) data.context_limits)
    | None -> state
  in
  let state =
    state
    |> fun s -> Tui_app.set_models s data.models
    |> fun s -> Tui_app.set_agents s data.agents
    |> fun s -> Tui_app.set_agent_colors s data.agent_colors
    |> fun s -> Tui_app.set_sessions s data.sessions
    |> fun s ->
    Tui_app.set_session_prefs s ~pinned:data.session_pinned
      ~tabs_enabled:data.session_tabs_enabled
    |> fun s -> Tui_app.set_candidates s data.candidates
    |> fun s -> Tui_app.set_commands s data.commands
    |> fun s -> Tui_app.set_themes s data.themes
    |> fun s -> Tui_app.set_screens s screens
    |> fun s -> Tui_app.set_usage_lines s data.usage_lines
    |> fun s -> Tui_app.set_usage_view s data.usage_view
    |> fun s -> Tui_app.set_settings_stored s data.settings_stored
    |> fun s -> Tui_app.set_integrations s data.integrations
    |> fun s -> Tui_app.set_mcp_servers s data.mcp_servers
    |> fun s -> Tui_app.set_plugin_failed s data.plugin_failed
    |> fun s -> Tui_app.set_skills s data.skills
    |> fun s -> Tui_app.set_debug_entries s data.debug_entries
    |> fun s -> Tui_app.set_goal s data.goal
    |> fun s ->
    (* catalog landing after first frame must also sync the
       current model's variant list, or ctrl+t stays a no-op
       while the palette already shows Switch model variant *)
    let tui = Tui_app.tui s in
    let variants =
      Option.value
        (List.assoc_opt (tui.Tui.provider ^ "/" ^ tui.Tui.model)
           data.model_variants)
        ~default:[]
    in
    Tui_app.set_variants
      { s with Tui_app.model_variants = data.model_variants }
      variants tui.Tui.variant
    |> fun s ->
    let tui = Tui_app.tui s in
    (* session tab follows the live session: draft becomes real
       once it has history, title tracks title generation *)
    let session = tui.Tui.session in
    let session_id = Session.id session in
    let has_history = Session.history session <> [] in
    let tabs =
      List.map
        (fun (tab : Tui_sidebar.tab) ->
          if tab.session_id <> session_id then tab
          else if has_history then
            {
              tab with
              Tui_sidebar.draft = false;
              title =
                (match session.Session.title with
                 | Some _ as title -> title
                 | None -> if tab.draft then None else tab.title);
            }
          else tab)
        s.Tui_app.tabs.Tui_sidebar.tabs
    in
    let tabs =
      if
        has_history
        && not
             (List.exists
                (fun (tab : Tui_sidebar.tab) ->
                  tab.session_id = session_id)
                tabs)
      then
        tabs
        @ [ Tui_sidebar.make_tab ?title:session.Session.title session_id ]
      else tabs
    in
    let tabs = Tui_sidebar.dedupe_tabs tabs in
    Tui_sidebar.save_stored_tabs
      ~scope:(tabs_scope_of data.settings_stored)
      ~directory:tui.Tui.directory tabs;
    {
      s with
      Tui_app.tabs = { s.Tui_app.tabs with Tui_sidebar.tabs };
      Tui_app.sidebar =
        sidebar_of ?context_limit:tui.Tui.context_limit
          ~context_limits:data.context_limits ~usage_view:data.usage_view
          ~provider:tui.Tui.provider ~model:tui.Tui.model
          ~previous:s.Tui_app.sidebar ~mcp_servers:data.mcp_servers
          ~onboarding:(onboarding_of data) ~directory:tui.Tui.directory
          ~theme:tui.Tui.theme ~color_enabled:tui.Tui.color_enabled
          tui.Tui.session;
    }
  in
  match state.Tui_app.panel with
  | Some (kind, _) -> Tui_app.open_panel state kind
  | None -> (
      (* reactive DialogModel/DialogIntegration: fresh model and
         integration snapshots rebuild the open dialog, keeping
         the filter text and selection position *)
      match state.Tui_app.dialog with
      | Some (Tui_app.Palette, _) -> Tui_app.rebuild_palette_dialog state
      | Some ((Tui_app.Models | Tui_app.Connect) as kind, old) ->
          let state = Tui_app.open_dialog state kind in
          (match state.Tui_app.dialog with
           | Some (kind, dialog) ->
               let dialog =
                 {
                   dialog with
                   Tui_dialog.filter = old.Tui_dialog.filter;
                   selected =
                     min old.Tui_dialog.selected
                       (max 0
                          (List.length (Tui_dialog.visible_options dialog)
                          - 1));
                 }
               in
               { state with Tui_app.dialog = Some (kind, dialog) }
           | None -> state)
      | _ -> state)

(* --- terminal run loop --- *)

type hooks = {
  on_command : string -> bool;
  (* app.tsx service.restart / location.reload: async client
     calls; the wiring shows the info toast, runs these off the
     render path, then success/error toast + refresh. *)
  on_service_restart : unit -> (unit, string) result;
  on_location_reload : unit -> (unit, string) result;
  (* tab/session activation: receives the current state so the
     outgoing session can be persisted before the switch -- a
     fresh/new session lives only in state until its first turn
     lands in the store, and activating its tab used to find
     nothing and silently stay on the old session *)
  on_activate_session : Tui_app.state -> string -> Session.t option;
  (* command-palette.tsx remote session.get for an exact id the
     local snapshot misses *)
  on_session_lookup : string -> Tui_dialog.session_entry option;
  (* live session replaced (session.new/session.clear, tab or
     list activation, fork): host-side state keyed to the current
     session (usage, goal target, exit persist) must follow *)
  on_session_changed : Session.t -> unit;
  on_model_selected : string -> unit;
  on_agent_selected : string -> unit;
  on_theme_selected : string -> unit;
  on_shell : string -> (unit, string) result;
  on_connect_selected : Tui_app.state -> string -> Tui_app.state;
  on_connect_prompt_warning : Tui_app.state -> Tui_app.state;
  (* Connect executor: performs the action and returns the next
     state (attempt fed in, toast, dialog closed, model picker);
     on_connect_poll is the 500ms attempt poll tick, returning
     whether to keep waking. *)
  on_connect_action : Tui_app.state -> Tui_app.action -> Tui_app.state;
  on_connect_poll : Tui_app.state -> Tui_app.state * bool;
  on_setting_changed : string -> Tui_dialogs.setting_value -> unit;
  on_mcp_toggle : string -> unit;
  on_mcp_sign_in : Tui_app.state -> string -> Tui_app.state;
  on_debug_copy : string -> bool;
  on_rename_submit : string -> string -> (unit, string) result;
  on_session_delete : string -> (unit, string) result;
  on_session_pin_toggle : string -> unit;
  on_session_all_projects : bool -> unit;
  on_secret_submit : string -> string -> (unit, string) result;
  on_secret_remove : string -> (unit, string) result;
  on_open_selected : Tui_screens.open_target -> Session.t option;
  (* dialog-open ctrl+n: create worktree, navigate home there *)
  on_open_new_worktree :
    string -> string option -> (Session.t, string) result;
  on_experiment_changed : string -> bool -> unit;
  on_stash_selected : string -> string option;
  on_stash_delete : string -> unit;
  on_update_action : Tui_screens.update_action -> unit;
  on_workspace_delete : string -> unit;
  on_workspace_refresh : unit -> unit;
  (* DialogWorkspaces onSelect / ctrl+m: recovery and move go
     through session.move, ordinary Enter navigates to a session
     at the location; Ok session is switched to *)
  on_workspace_move :
    Tui_app.state ->
    [ `Select | `Move ] ->
    Worktree.selection ->
    (Session.t, string) result;
  (* dialog-fork/dialog-message effects: fork returns the new
     session plus restored prompt; revert returns the restored
     prompt once staged; copy writes the message text *)
  on_fork :
    Tui_app.state -> string option -> (Session.t * string option, string) result;
  on_revert : Tui_app.state -> string -> (string option, string) result;
  on_copy_message : Tui_app.state -> string -> bool;
  (* plugins.tsx toggle/update/check *)
  on_plugin_action :
    string -> (Tui_feature.plugin_entry list option, string) result;
  (* external TUI plugin keymap command dispatch: id -> input ->
     toast messages shown by the host run *)
  on_plugin_command :
    (Tui_plugin_js.dialog_request -> Json.t) ->
    string ->
    string option ->
    string list;
  on_plugin_panel_close : unit -> unit;
  (* slot re-render with the real panel-host input; returns
     fresh claim texts + focus/close/toggle events *)
  on_plugin_slots :
    Tui_plugin_js.slot_input ->
    (string * string * string) list * Tui_plugin_js.panel_event list;
  (* diff-viewer source switch: files + source detail *)
  on_diff_source :
    Tui_app.state -> string -> Tui_feature.diff_file list * string option;
  (* DiffBaseDialog onSelect: reload current source vs chosen base *)
  on_diff_base :
    Tui_app.state -> string -> Tui_feature.diff_file list * string option;
  (* Panel/dialog data is a startup snapshot in the original's
     reactive stores; the loop re-feeds it after a turn, a shell
     command, and whenever a panel/dialog opens. None keeps the
     snapshot (tests, static data). *)
  on_refresh_data : unit -> data option;
  (* startup async loads (MCP connect, TUI plugin activation,
     update check) land after the first frame; idle tick polls *)
  on_startup_data : unit -> data option;
  (* setup-time ui.dialog requests queued by plugin hosts *)
  on_plugin_pending_dialogs :
    (Tui_plugin_js.dialog_request -> Json.t) -> bool;
  (* mid-turn prompt admission (steer/queue) into the session
     inbox, and delivery change / cancel *)
  (* turn settled (final assistant message in session): host
     persists immediately, not only at exit *)
  on_turn_settled : Session.t -> unit;
  on_pending_admit : Tui_app.pending_prompt -> unit;
  on_pending_update :
    string -> string -> [ `Steer | `Queue | `Cancel ] -> unit;
}

let default_hooks =
  {
    on_command = (fun _ -> true);
    on_service_restart = (fun () -> Ok ());
    on_location_reload = (fun () -> Ok ());
    on_activate_session = (fun _ _ -> None);
    on_session_lookup = (fun _ -> None);
    on_session_changed = (fun _ -> ());
    on_model_selected = (fun _ -> ());
    on_agent_selected = (fun _ -> ());
    on_theme_selected = (fun _ -> ());
    on_shell = (fun _ -> Ok ());
    on_connect_selected = (fun state _ -> state);
    on_connect_prompt_warning = (fun state -> state);
    on_connect_action = (fun state _ -> state);
    on_connect_poll = (fun state -> (state, false));
    on_setting_changed = (fun _ _ -> ());
    on_mcp_toggle = (fun _ -> ());
    on_mcp_sign_in = (fun state _ -> state);
    on_debug_copy = (fun text -> Tui_effects.copy_to_clipboard text);
    on_rename_submit = (fun _ _ -> Ok ());
    on_session_delete = (fun _ -> Ok ());
    on_session_pin_toggle = (fun _ -> ());
    on_session_all_projects = (fun _ -> ());
    on_secret_submit = (fun _ _ -> Ok ());
    on_secret_remove = (fun _ -> Ok ());
    on_open_selected = (fun _ -> None);
    on_open_new_worktree = (fun _ _ -> Error "Worktrees unavailable");
    on_experiment_changed = (fun _ _ -> ());
    on_stash_selected = (fun _ -> None);
    on_stash_delete = (fun _ -> ());
    on_update_action = (fun _ -> ());
    on_workspace_delete = (fun _ -> ());
    on_workspace_refresh = (fun () -> ());
    on_workspace_move = (fun _ _ _ -> Error "Workspaces unavailable");
    on_fork = (fun _ _ -> Error "Fork unavailable");
    on_revert = (fun _ _ -> Error "Revert unavailable");
    on_copy_message =
      (fun state message_id ->
        match Tui_app.message_by_id state message_id with
        | Some message ->
            Tui_effects.copy_to_clipboard
              (Tui_feature.message_copy_text message)
        | None -> false);
    on_plugin_action = (fun _ -> Ok None);
    on_plugin_command = (fun _ _ _ -> []);
    on_plugin_panel_close = (fun () -> ());
    on_plugin_slots = (fun _ -> ([], []));
    on_diff_source = (fun _ _ -> ([], None));
    on_diff_base = (fun _ _ -> ([], None));
    on_refresh_data = (fun () -> None);
    on_startup_data = (fun () -> None);
    on_plugin_pending_dialogs = (fun _ -> false);
    on_turn_settled = (fun _ -> ());
    on_pending_admit = (fun _ -> ());
    on_pending_update = (fun _ _ _ -> ());
  }

(* Real hooks over a Tui_data.env: settings/experiments persist to
   the TUI config, stash reads/writes prompt-stash.jsonl, rename
   updates the store, open activates the stored session. *)
let hooks_of_env (env : Tui_data.env) =
  let config_path = Tui_data.tui_config_path env.paths in
  let config = ref (Tui_effects.load_config config_path) in
  {
    default_hooks with
    on_session_delete =
      (fun id ->
        match Session_store.remove env.store id with
        | Ok () ->
            save_pinned
              (List.filter (fun pinned -> pinned <> id) (load_pinned ()));
            Ok ()
        | Error (Session_store.Not_found id) ->
            Error ("Session not found: " ^ id));
    on_session_pin_toggle =
      (fun id ->
        let pinned = load_pinned () in
        save_pinned
          (if List.mem id pinned then
             List.filter (fun pinned -> pinned <> id) pinned
           else pinned @ [ id ]));
    on_session_all_projects = save_session_all_projects;
    on_activate_session =
      (fun state id ->
        (* persist the outgoing session first (it may exist only
           in state: initial session, /new draft), then load the
           target; a target tab whose session never reached the
           store materializes as a fresh session under its id so
           the click always switches *)
        let current = (Tui_app.tui state).Tui.session in
        if Session.id current = id then Some current
        else begin
          ignore (Session_store.put env.store current);
          match Session_store.get env.store id with
          | Some _ as found -> found
          | None ->
              let session =
                Session.create
                  ~location:
                    { Session.directory = env.directory; workspaceID = None }
                  id
              in
              ignore (Session_store.put env.store session);
              Some session
        end);
    on_session_lookup =
      (fun id ->
        Option.map
          (session_entry_of ~directory:env.directory)
          (Session_store.get_metadata env.store id));
    on_open_selected =
      (function
       | Tui_screens.Open_session id -> Session_store.get env.store id
       | Tui_screens.Open_project _ -> None);
    on_setting_changed =
      (fun id value ->
        match Tui_effects.find_setting id with
        | Some setting ->
            config :=
              Tui_effects.save_setting ~path:config_path !config setting
                value
        | None -> ());
    on_experiment_changed =
      (fun id next ->
        config := Tui_data.save_experiment ~path:config_path !config id next);
    on_stash_selected =
      (fun stash_id ->
        Tui_data.load_stash ~path:(Tui_data.stash_path env.paths)
        |> List.find_opt
             (fun (entry : Tui_screens.stash_entry) ->
               entry.stash_id = stash_id)
        |> Option.map (fun (entry : Tui_screens.stash_entry) -> entry.text));
    on_stash_delete =
      (fun stash_id ->
        ignore
          (Tui_data.stash_remove ~path:(Tui_data.stash_path env.paths)
             stash_id));
    on_rename_submit =
      (fun session_id title ->
        match Session_store.get env.store session_id with
        | Some session ->
            session.title <- Some title;
            Session.touch session;
            Ok ()
        | None -> Error ("Session not found: " ^ session_id));
    on_fork =
      (fun state before ->
        let session = (Tui_app.tui state).Tui.session in
        (* the live session may not be in the store yet *)
        ignore (Session_store.put env.store session);
        let restored =
          match before with
          | Some message_id -> (
              match Tui_app.message_by_id state message_id with
              | Some message -> Tui_feature.restored_prompt_text message
              | None -> None)
          | None -> None
        in
        let deep =
          Option.value env.deep ~default:(Session_deep.make_state ())
        in
        match
          Session_deep.fork deep env.store
            ~session_id:(Session.id session) ~before
            ~default_location:
              {
                Session_deep.directory = env.directory;
                workspace_id = None;
                project_id = Project_id.resolve env.directory;
                subpath = None;
              }
        with
        | Ok forked -> Ok (forked, restored)
        | Error `Session_not_found -> Error "Session not found"
        | Error (`Fork (Session_deep.Fork_message_not_found id)) ->
            Error ("Message not found: " ^ id)
        | Error (`Fork Session_deep.Fork_empty) ->
            Error "Cannot fork an empty session");
    on_revert =
      (fun state message_id ->
        let session = (Tui_app.tui state).Tui.session in
        ignore (Session_store.put env.store session);
        let restored =
          match Tui_app.message_by_id state message_id with
          | Some message -> Tui_feature.restored_prompt_text message
          | None -> None
        in
        let deep =
          Option.value env.deep ~default:(Session_deep.make_state ())
        in
        if env.deep = None then
          Session_deep.attach_snapshot deep
          (Snapshot.create ~directory:env.directory
             ~project_directory:env.directory
             ~data:(Global_paths.current ()).data
             ~project_id:(Project_id.resolve env.directory)
             ~vcs_git:(System_prompt.is_git_directory env.directory)
             ());
        match
          Session_deep.stage_revert deep env.store
            ~session_id:(Session.id session) ~message_id ()
        with
        | Ok _ -> Ok restored
        | Error Session_deep.Revert_busy -> Error "Session is busy"
        | Error (Session_deep.Revert_message_not_found id) ->
            Error ("Message not found: " ^ id));
    on_diff_source =
      (fun state mode ->
        let turn_files =
          if mode = "turn" then
            Tui_data.turn_files_of_messages ~directory:env.directory
              (Session.history (Tui_app.tui state).Tui.session)
          else []
        in
        Tui_data.diff_files_of_source ~directory:env.directory ~mode
          ~turn_files ?base:state.screens.diff_base ());
    on_diff_base =
      (fun state base ->
        let mode = state.screens.diff_source in
        let mode =
          if mode = "branch" || mode = "committed" then mode else "branch"
        in
        Tui_data.diff_files_of_source ~directory:env.directory ~mode
          ~base ());
  }

(* Drop-in for Tui_live.run: same transport, same non-tty line
   mode, but the tty loop drives Tui_app (dialogs, sidebar, tabs,
   composer, input editing, themes) instead of the bare shell. *)
let run ?agent ?model ?provider ?variant ?directory ?color_enabled
    ?(auto = false) ?(data = empty_data) ?(hooks = default_hooks) ~transport
    session =
  Tui_app.set_pending_hooks ~admit:hooks.on_pending_admit
    ~update:hooks.on_pending_update;
  let directory =
    match directory with Some d -> d | None -> Sys.getcwd ()
  in
  if not (Unix.isatty Unix.stdin) then begin
    let state =
      ref
        (create_state ?agent ?model ?provider ?variant ?color_enabled
           ~auto ~directory ~data session)
    in
    let rec lines () =
      match input_line stdin with
      | exception End_of_file -> 0
      | line ->
          let text = String.trim line in
          if text = "" then lines ()
          else
            (* same admission as the tty loop: slash commands
               dispatch (session.clear/new switch the live
               session) and prompts are admitted to the CURRENT
               session, never the startup-captured one *)
            let next, action = Tui_app.submit_prompt !state text in
            state := next;
            match action with
            | Tui_app.Exit -> 0
            | Tui_app.Submit prompt ->
                let next, _ =
                  Tui_app.drive ~on_settle:hooks.on_turn_settled ~transport
                    !state prompt
                in
                state := next;
                lines ()
            | Tui_app.Activate_session session_id -> (
                (match hooks.on_activate_session !state session_id with
                 | Some session ->
                     state := Tui_app.switch_session !state session
                 | None -> ());
                lines ())
            | Tui_app.Command command ->
                if hooks.on_command command then lines () else 0
            | _ -> lines ()
    in
    lines ()
  end
  else begin
    (* renderer.console capture: seed the overlay with lines
       logged before mount, then feed live log entries into it
       instead of stderr (which would corrupt the frame) *)
    List.iter Tui_app.console_log (Logging.recent ());
    Logging.set_sink (Some Tui_app.console_log);
    let term = ref (Tui_notty.create_term ~mouse:data.screens.Tui_screens.mouse_enabled ()) in
    let width, height = Notty_unix.Term.size !term in
    let state =
      ref
        (create_state ~width ~height ?agent ?model ?provider ?variant
           ?color_enabled ~auto ~directory ~data session)
    in
    (* Full redraw on the frames where stale cells are most visible
       (placeholder replaced by typed text, submit entering the
       transcript, resize): notty diffing alone can leave ghost
       placeholder text on terminals that mishandle its sequences. *)
    let prev_input_empty = ref true in
    let prev_size = ref (width, height) in
    let frame_diff = Tui_notty.create_frame_diff () in
    let graphics_shown = ref false in
    (* Spinner animation runs on a 40ms ticker: the knight-rider
       blocks (ui/spinner.ts interval 40) advance every tick,
       braille frames (spinner-frames.ts 80ms) every other tick *)
    (* runs
       on a ticker thread while a turn drives synchronously, so
       the glyph keeps moving between stream events; draw is
       mutex-guarded against the drive thread's on_render.
       Streaming renders are throttled to ~60fps (opentui frame
       coalescing): at 100 tok/s a 30fps cap merged 3-4 tokens
       per frame and the typewriter effect read as chunky;
       frames cost ~0.1ms since the width-table fix, so 60fps
       keeps per-token growth visible without repaint churn.
       Forced draws always paint. *)
    let draw_mutex = Mutex.create () in
    let last_draw_at = ref 0. in
    let fps_ema = ref 0. in
    (* Last state actually painted. The streaming ticker calls
       draw every 16ms and the idle loop on every animation
       wake; re-rendering an unchanged state (full transcript
       cache walk + notty frame) saturated slow machines
       (Cloud Shell) and starved input/stream threads through
       the runtime lock, reading as a freeze at low fps. An
       unchanged state paints nothing new: skip the render.
       Console/debug overlays change without a state change,
       so they bypass. Cleared when the frame diff is
       invalidated outside draw (terminal resume). *)
    let last_drawn_state : Tui_app.state option ref = ref None in
    (* Caller holds draw_mutex. [force] bypasses the 60fps stream
       throttle only; a full Term.refresh (whole-screen repaint)
       happens solely on the placeholder<->typed transition, not
       on every spinner tick. *)
    let draw_locked ?(force = false) () =
      if Tui_notty.take_focus_repaint () then begin
        Tui_notty.invalidate_frame frame_diff;
        last_drawn_state := None
      end;
      let now = Unix.gettimeofday () in
      if
        (match !last_drawn_state with
         | Some drawn -> drawn == !state
         | None -> false)
        && not (Tui_app.debug_fps_is_enabled ())
        && not (Tui_app.console_is_open ())
      then ()
      else if (not force) && now -. !last_draw_at < 0.016 then ()
      else begin
      last_drawn_state := Some !state;
      let interval = now -. !last_draw_at in
      last_draw_at := now;
      let t0 = Unix.gettimeofday () in
      (* Row-diff frame in one synchronized write; Term.image is a
         whole-screen repaint whose per-row erase-to-EOL shows as
         ghost bands on VTE (native Ubuntu) and drags fps down at
         wide sizes, while Windows Terminal/WSL hides it. *)
      let size = (Tui_app.width !state, Tui_app.height !state) in
      let empty = !state.Tui_app.input.Tui_input.text = "" in
      if empty <> !prev_input_empty || size <> !prev_size then
        Tui_notty.invalidate_frame frame_diff;
      prev_input_empty := empty;
      prev_size := size;
      Tui_notty.write_frame
        (Tui_notty.diff_frame_output
           ?cursor_style:(Tui_app.cursor_style_param !state)
           frame_diff ~width:(fst size) ~height:(snd size)
           (Tui_app.image_of_state !state)
           ~cursor:(Tui_app.cursor_of_state !state));
      (* Kitty/Sixel image preview rides over the cell frame; the
         Kitty image is deleted when the preview closes. *)
      (match Tui_app.graphics_overlay !state with
      | Some escape ->
          output_string stdout escape;
          flush stdout;
          graphics_shown := true
      | None ->
          if !graphics_shown then begin
            output_string stdout
              (Tui_graphics.kitty_delete ~id:Tui_pixel.kitty_image_id);
            flush stdout;
            graphics_shown := false
          end);
      let frame_ms = (Unix.gettimeofday () -. t0) *. 1000. in
      if frame_ms > 20. then begin
        let n, b, _ = Tui_message.cache_stats Tui_message.message_cache in
        timing_log
          (Printf.sprintf "%.3f draw miss=%d dyn=%d missb=%d cache=%d/%d" t0
             !Tui_message.dbg_miss !Tui_message.dbg_dynamic
             !Tui_message.dbg_miss_bytes n b)
          t0;
        Tui_message.dbg_miss := 0; Tui_message.dbg_dynamic := 0;
        Tui_message.dbg_miss_bytes := 0
      end;
      (* FPS overlay measures frame cadence while frames are
         being produced; an idle poll gap (500ms home-screen
         wait) is not a 2fps render rate and must not drag the
         average down -- frame_ms beside it is the render cost *)
      if interval > 0. && interval < 0.25 then begin
        let fps = 1. /. interval in
        fps_ema :=
          if !fps_ema = 0. then fps else (!fps_ema *. 0.8) +. (fps *. 0.2)
      end;
      Tui_app.set_frame_stats ~fps:!fps_ema ~frame_ms
      end
    in
    (* draw_mutex only: since upstream b43c007 the drive registry has
       its own leaf mutex, so the render path no longer takes the
       state lock (the old ABBA was ticker: state -> draw_mutex vs
       draw: draw_mutex -> state). Wrapping the whole render in the
       state lock would only serialize state updates behind a frame. *)
    let draw ?force () =
      Mutex.lock draw_mutex;
      Fun.protect
        ~finally:(fun () -> Mutex.unlock draw_mutex)
        (fun () -> draw_locked ?force ())
    in
    let reader = ref (Tui_notty.create_input_reader !term) in

    (* Drive ui endpoint (simulation/frontend): when OPENCODE_DRIVE
       is set the TUI also serves the ui websocket; actions inject
       terminal events into this loop, capture/state/snapshot read
       the live frame. *)
    let drive_queue : Tui_notty.term_event list ref = ref [] in
    let drive_mutex = Mutex.create () in
    let drive_consumed = ref false in
    let drive_active = ref false in
    let drive_enqueue events =
      Mutex.lock drive_mutex;
      drive_queue := !drive_queue @ events;
      Mutex.unlock drive_mutex;
      let deadline = Unix.gettimeofday () +. 10. in
      let rec wait () =
        Mutex.lock drive_mutex;
        let done_ = !drive_queue = [] && !drive_consumed in
        Mutex.unlock drive_mutex;
        if done_ || Unix.gettimeofday () > deadline then ()
        else begin
          Thread.delay 0.01;
          wait ()
        end
      in
      wait ();
      Mutex.lock drive_mutex;
      drive_consumed := false;
      Mutex.unlock drive_mutex
    in
    let drive_frame_lines () =
      Tui_app.render_lines ~color:true
        ~width:(Tui_app.width !state) ~height:(Tui_app.height !state)
        !state
    in
    let drive_spans line =
      (* ANSI SGR -> CapturedSpan {text, fg, bg, attributes, width} *)
      let fg = ref None and bg = ref None and attrs = ref [] in
      let spans = ref [] in
      let text = Buffer.create 64 in
      let flush () =
        if Buffer.length text > 0 then begin
          let value = Buffer.contents text in
          Buffer.clear text;
          spans :=
            Json.Object
              ([
                 ("text", Json.String value);
                 ( "attributes",
                   Json.Number (string_of_int (List.length !attrs)) );
                 ( "width",
                   Json.Number
                     (string_of_int (Tui_util.string_width value)) );
               ]
              @ (match !fg with
                 | Some value -> [ ("fg", Json.String value) ]
                 | None -> [])
              @
              match !bg with
              | Some value -> [ ("bg", Json.String value) ]
              | None -> [])
            :: !spans
        end
      in
      let i = ref 0 in
      let n = String.length line in
      while !i < n do
        if line.[!i] = '\027' && !i + 1 < n && line.[!i + 1] = '[' then begin
          flush ();
          let j = ref (!i + 2) in
          while !j < n && not (line.[!j] >= '@' && line.[!j] <= '~') do
            incr j
          done;
          if !j < n && line.[!j] = 'm' then begin
            let params =
              String.sub line (!i + 2) (!j - !i - 2)
              |> String.split_on_char ';'
              |> List.map (fun part ->
                     Option.value (int_of_string_opt part) ~default:0)
            in
            let rec apply = function
              | [] -> ()
              | 0 :: rest ->
                  fg := None;
                  bg := None;
                  attrs := [];
                  apply rest
              | 38 :: 2 :: r :: g :: b :: rest ->
                  fg :=
                    Some (Printf.sprintf "#%02x%02x%02x" r g b);
                  apply rest
              | 48 :: 2 :: r :: g :: b :: rest ->
                  bg :=
                    Some (Printf.sprintf "#%02x%02x%02x" r g b);
                  apply rest
              | code :: rest ->
                  attrs := code :: !attrs;
                  apply rest
            in
            apply params
          end;
          i := !j + 1
        end
        else begin
          Buffer.add_char text line.[!i];
          incr i
        end
      done;
      flush ();
      Json.Array (List.rev !spans)
    in
    let drive_state () =
      let width = Tui_app.width !state and height = Tui_app.height !state in
      let cursor = Tui_app.cursor_of_state !state in
      let editor =
        Json.Object
          [
            ("num", Json.Number "1");
            ("x", Json.Number "0");
            ( "y",
              Json.Number
                (string_of_int
                   (match cursor with Some (_, y) -> y | None -> height - 1))
            );
            ("width", Json.Number (string_of_int width));
            ("height", Json.Number "1");
            ("focusable", Json.Bool true);
            ("focused", Json.Bool true);
            ("clickable", Json.Bool true);
            ("editor", Json.Bool true);
          ]
      in
      Json.Object
        [
          ( "focused",
            Json.Object
              [
                ("renderable", Json.Number "1");
                ("editor", Json.Bool true);
              ] );
          ("elements", Json.Array [ editor ]);
        ]
    in
    let drive_harness : Drive_ui.harness =
      {
        capture =
          (fun () ->
            Json.Object
              [
                ("cols", Json.Number (string_of_int (Tui_app.width !state)));
                ( "rows",
                  Json.Number (string_of_int (Tui_app.height !state)) );
                ( "cursor",
                  Json.Array
                    (match Tui_app.cursor_of_state !state with
                    | Some (x, y) ->
                        [
                          Json.Number (string_of_int x);
                          Json.Number (string_of_int y);
                        ]
                    | None -> [ Json.Number "0"; Json.Number "0" ]) );
                ( "lines",
                  Json.Array (List.map drive_spans (drive_frame_lines ())) );
              ]);
        state = drive_state;
        snapshot =
          (fun () ->
            Json.Object
              [
                ("format", Json.String "opencode-ui-snapshot-v1");
                ( "nodes",
                  Json.Array
                    (if Tui_live.awaiting_permission !state.Tui_app.live
                     then
                       [
                         Json.Object
                           [
                             ("id", Json.String "session.permission");
                             ("element", Json.Number "2");
                             ("role", Json.String "dialog");
                             ( "label",
                               Json.String "Permission required" );
                             ("actions", Json.Array [ Json.String "click" ]);
                           ];
                       ]
                     else []) );
              ]);
        matches =
          (fun text ->
            List.exists
              (fun line ->
                let plain = Tui_util.strip_ansi line in
                let rec contains i =
                  i + String.length text <= String.length plain
                  && (String.sub plain i (String.length text) = text
                      || contains (i + 1))
                in
                text = "" || contains 0)
              (drive_frame_lines ()));
        execute =
          (fun method_ params ->
            let field name =
              match Json.find name params with
              | Some (Json.String value) -> value
              | _ -> ""
            in
            let int_field name =
              match Json.find name params with
              | Some (Json.Number raw) ->
                  Option.value (int_of_string_opt raw) ~default:0
              | _ -> 0
            in
            let key_events text =
              let events = ref [] in
              let i = ref 0 in
              while !i < String.length text do
                let codepoint, len = Tui_util.decode text !i in
                events :=
                  `Key (`Uchar (Uchar.of_int codepoint), []) :: !events;
                i := !i + len
              done;
              List.rev !events
            in
            let width = Tui_app.width !state
            and height = Tui_app.height !state in
            match method_ with
            | "ui.type" ->
                drive_enqueue (key_events (field "text"));
                Ok (drive_state ())
            | "ui.enter" ->
                drive_enqueue [ `Key (`Enter, []) ];
                Ok (drive_state ())
            | "ui.press" -> (
                let key = String.lowercase_ascii (field "key") in
                let event =
                  match key with
                  | "enter" | "return" -> Some (`Key (`Enter, []))
                  | "escape" | "esc" -> Some (`Key (`Escape, []))
                  | "tab" -> Some (`Key (`Tab, []))
                  | "backspace" -> Some (`Key (`Backspace, []))
                  | "up" -> Some (`Key (`Arrow `Up, []))
                  | "down" -> Some (`Key (`Arrow `Down, []))
                  | "left" -> Some (`Key (`Arrow `Left, []))
                  | "right" -> Some (`Key (`Arrow `Right, []))
                  | _ -> None
                in
                match event with
                | Some event ->
                    drive_enqueue [ event ];
                    Ok (drive_state ())
                | None ->
                    drive_enqueue (key_events (field "key"));
                    Ok (drive_state ()))
            | "ui.arrow" ->
                let direction =
                  match String.lowercase_ascii (field "direction") with
                  | "up" -> `Up
                  | "down" -> `Down
                  | "left" -> `Left
                  | _ -> `Right
                in
                drive_enqueue [ `Key (`Arrow direction, []) ];
                Ok (drive_state ())
            | "ui.resize" ->
                let cols = int_field "cols" and rows = int_field "rows" in
                if cols <= 0 || rows <= 0 then
                  Error "resize cols and rows must be positive integers"
                else begin
                  drive_enqueue [ `Resize (cols, rows) ];
                  Ok (drive_state ())
                end
            | "ui.mouse" ->
                let x = int_field "x" and y = int_field "y" in
                if x < 0 || y < 0 || x >= width || y >= height then
                  Error "mouse position must be within the terminal viewport"
                else begin
                  drive_enqueue
                    [
                      `Mouse (`Press `Left, (x, y), []);
                      `Mouse (`Release, (x, y), []);
                    ];
                  Ok (drive_state ())
                end
            | "ui.click" -> (
                match Json.find "target" params with
                | Some (Json.Number raw) when int_of_string_opt raw = Some 1 ->
                    let x = int_field "x" and y = int_field "y" in
                    if x < 0 || y < 0 || x >= width || y >= height then
                      Error "click position must be within the target element"
                    else begin
                      drive_enqueue
                        [
                          `Mouse (`Press `Left, (x, y), []);
                          `Mouse (`Release, (x, y), []);
                        ];
                      Ok (drive_state ())
                    end
                | Some (Json.String id) ->
                    Error
                      ("semantic click target is stale or unavailable: " ^ id)
                | Some (Json.Number raw) ->
                    Error ("click target is stale or unavailable: " ^ raw)
                | _ -> Error "click target is stale or unavailable: ")
            | "ui.focus" -> (
                match Json.find "target" params with
                | Some (Json.Number raw) when int_of_string_opt raw = Some 1 ->
                    Ok (drive_state ())
                | Some (Json.Number raw) ->
                    Error ("click target is stale or unavailable: " ^ raw)
                | _ -> Ok (drive_state ()))
            | other -> Error ("Unknown simulation method: " ^ other));
      }
    in
    (match Sys.getenv_opt "OPENCODE_DRIVE" with
    | Some value when value <> "" && value <> "0" -> (
        try
          let manifest =
            match Drive_manifest.resolve () with
            | Ok manifest -> manifest
            | Error _ -> failwith "drive manifest"
          in
          let server =
            Drive_ui.start ~endpoint:manifest.Drive_manifest.ui
              ~version:"2.5.1" drive_harness
          in
          drive_active := true;
          Printf.eprintf "opencode drive ui websocket: %s\n%!"
            (Drive_ui.url server)
        with _ -> ())
    | _ -> ());
    (* embedded terminal pane: pty registry + output buffer fed
       into the app VT screen on the loop tick *)
    let pty_registry = Pty.make_registry ~directory () in
    let pty_output = Buffer.create 8192 in
    let pty_current : string option ref = ref None in
    let pty_attachments : (string, Pty.attachment) Hashtbl.t =
      Hashtbl.create 4
    in
    let cleaned = ref false in
    let cleanup () =
      if not !cleaned then begin
        cleaned := true;
        Logging.set_sink None;
        Form_present.presenter := None;
        Tui_notty.release_input_reader !reader;
        Pty.shutdown pty_registry;
        Tui_notty.release_term !term
      end
    in
    (* External editor suspend/resume: release only the terminal
       + input reader, never the pty registry; resume recreates
       both and forces a full repaint, so input (CR submit, kitty
       keys, SIGWINCH) works after the editor exits. The old path
       suspended through [cleanup], permanently killing the
       reader/pty and refreshing a released term. *)
    let suspend_term () =
      Tui_notty.release_input_reader !reader;
      Tui_notty.release_term !term
    in
    let resume_term () =
      term := Tui_notty.create_term ~mouse:(!state).Tui_app.screens.Tui_screens.mouse_enabled ();
      reader := Tui_notty.create_input_reader !term;
      prev_input_empty := not (!state.Tui_app.input.Tui_input.text = "");
      Tui_notty.invalidate_frame frame_diff;
      last_drawn_state := None;
      last_draw_at := 0.
    in
    let next_event () =
      match Tui_notty.reader_event !reader !term with
      | Some event -> event
      | None -> `End
    in
    let drive prompt =
      (* mid-turn terminal events step the drive state itself:
         typing, queueing, dialogs and tab clicks survive stream
         renders; surface-moving actions are deferred by
         Tui_app.drive and applied below once the turn settles *)
      let poll_event drive_state =
        if Tui_notty.reader_pending !reader then begin
          let event = next_event () in
          let next, action = Tui_app.step_term_event drive_state event in
          Mutex.lock draw_mutex;
          state := next;
          Mutex.unlock draw_mutex;
          (next, action)
        end
        else (drive_state, Tui_app.Continue)
      in
      let on_pending_action action pending_state =
        state := pending_state;
        (match action with
         | Tui_app.Exit -> raise Exit_loop
         | Tui_app.Activate_session session_id -> (
             match hooks.on_activate_session !state session_id with
             | Some session ->
                 state := Tui_app.switch_session !state session
             | None -> ())
         | Tui_app.Command command ->
             let starts prefix =
               String.length command > String.length prefix
               && String.sub command 0 (String.length prefix) = prefix
             in
             if command = "session.fork" || starts "session.fork:" then begin
               let before =
                 if command = "session.fork" then None
                 else
                   Some
                     (String.sub command 13
                        (String.length command - 13))
               in
               match hooks.on_fork !state before with
               | Ok (forked, restored) ->
                   state :=
                     Tui_app.fork_settled !state forked
                       ~restored_prompt:restored
               | Error message ->
                   state := Tui_app.fork_failed !state message
             end
             else if starts "session.revert:" then begin
               let message_id =
                 String.sub command 15 (String.length command - 15)
               in
               match hooks.on_revert !state message_id with
               | Ok restored ->
                   state :=
                     Tui_app.revert_settled !state
                       ~restored_prompt:restored
               | Error message ->
                   state :=
                     Tui_app.show_toast !state
                       (Tui_screens.toast_make
                          ~variant:Tui_screens.Toast_error
                          ~duration_ms:5000 message)
             end
             else ignore (hooks.on_command command)
         | Tui_app.Shell_command command -> ignore (hooks.on_shell command)
         | Tui_app.Terminal_input bytes -> (
             match !pty_current with
             | Some id -> ignore (Pty.write pty_registry id bytes)
             | None -> ())
         | Tui_app.Model_selected value -> hooks.on_model_selected value
         | Tui_app.Agent_selected value -> hooks.on_agent_selected value
         | Tui_app.Theme_selected value -> hooks.on_theme_selected value
         | Tui_app.Variant_selected variant ->
             let tui = (!state).live.app.tui in
             if tui.Tui.provider <> "" && tui.Tui.model <> "" then
               Model_preference.save_variant
                 {
                   Model_preference.provider_id = tui.Tui.provider;
                   model_id = tui.Tui.model;
                 }
                 variant
         | Tui_app.Setting_changed (id, value) ->
             hooks.on_setting_changed id value
         | Tui_app.Mcp_toggle name ->
             hooks.on_mcp_toggle name;
             state := Tui_app.mcp_settled !state name
         | Tui_app.Rename_submit (session_id, title) ->
             ignore (hooks.on_rename_submit session_id title)
         | Tui_app.Session_delete session_id ->
             ignore (hooks.on_session_delete session_id)
         | Tui_app.Session_pin_toggle session_id ->
             hooks.on_session_pin_toggle session_id
         | Tui_app.Session_all_projects all_projects ->
             hooks.on_session_all_projects all_projects
         | Tui_app.Open_selected target -> (
             match hooks.on_open_selected target with
             | Some session ->
                 state := Tui_app.switch_session !state session
             | None -> ())
         | Tui_app.Open_editor text -> (
             let result =
               Tui_input.open_editor ~cwd:directory ~suspend:suspend_term
                 ~resume:resume_term text
             in
             match result with
             | Ok content ->
                 state :=
                   {
                     !state with
                     input =
                       Tui_input.apply_editor_result !state.input content;
                   }
             | Error _ -> ())
         | Tui_app.Connect_selected value ->
             state := hooks.on_connect_selected !state value
         | Tui_app.Connect_prompt_warning ->
             state := hooks.on_connect_prompt_warning !state
         | ( Tui_app.Connect_method_selected _
           | Tui_app.Connect_key_submit _
           | Tui_app.Connect_account_activate _
           | Tui_app.Connect_account_rename _
           | Tui_app.Connect_account_delete _
           | Tui_app.Connect_oauth_open _
           | Tui_app.Connect_oauth_copy _
           | Tui_app.Connect_oauth_complete _
           | Tui_app.Connect_form_answer _ ) as connect_action ->
             (* paint the Starting authorization panel before the
                executor's synchronous device-code request, like
                the original's async authorize *)
             draw ~force:true ();
             state := hooks.on_connect_action !state connect_action
         | _ -> ());
        !state
      in
      (* Permission footer: the transport blocks in [ask] while
         the footer is up; drive terminal events here until the
         user replies (once/always/reject), exactly as the
         original replaces the prompt footer with the blocker. *)
      let ask (request : Permission.request) =
        (* pending per session like the form: tab switches and
           dialogs stay live while the ask blocks, switching
           away hides the footer and returning re-shows it;
           view/setting actions execute, submits park as steer
           for their session's drive *)
        state :=
          Tui_app.set_permission_owner !state (Some request.session_id);
        let rec wait () =
          draw ~force:true ();
          let event = next_event () in
          (* step under the state lock like the main loop and the
             drive poller: an unlocked read-modify-write here
             raced the poller/ticker and could resurrect the
             composer text a submit had just cleared, sending
             the same prompt twice *)
          let action =
            Tui_app.with_state_lock (fun () ->
                let next, action =
                  Tui_app.step_term_event !state event
                in
                state := next;
                action)
          in
          match action with
          | Tui_app.Permission_reply reply ->
              state := Tui_app.set_permission_owner !state None;
              (reply.Mini_service.decision, reply.Mini_service.message)
          | Tui_app.Activate_session session_id -> (
              (match hooks.on_activate_session !state session_id with
               | Some session ->
                   state := Tui_app.switch_session !state session
               | None -> ());
              wait ())
          | Tui_app.Model_selected value ->
              hooks.on_model_selected value;
              wait ()
          | Tui_app.Agent_selected value ->
              hooks.on_agent_selected value;
              wait ()
          | Tui_app.Theme_selected value ->
              hooks.on_theme_selected value;
              wait ()
          | Tui_app.Setting_changed (id, value) ->
              hooks.on_setting_changed id value;
              wait ()
          | Tui_app.Copy_selection text ->
              ignore (Tui_effects.copy_to_clipboard text);
              wait ()
          | Tui_app.Submit text ->
              state := Tui_app.queue_submitted !state text;
              wait ()
          | _ -> wait ()
        in
        wait ()
      in
      let animating = ref true in
      let ticker =
        Thread.create
          (fun () ->
            (* Renderer cadence is 60fps while streaming, like the
               idle debug-fps loop and the original opentui frame
               loop: token-driven on_render draws alone cap the
               visible rate at the token rate (~20fps) and the
               16ms throttle drops frames with no trailing paint.
               The ticker paints the latest state every 16ms
               (frame coalescing); the spinner animation still
               steps on its 40ms interval (ui/spinner.ts), gated
               by elapsed time so glyph speed is unchanged. *)
            let last_tick_at = ref (Unix.gettimeofday ()) in
            while !animating do
              Thread.delay 0.016;
              if !animating then begin
                (* tick+draw atomically under the draw mutex: an
                   unlocked tick could overwrite a fresher stream
                   state with tick(stale), freezing the spinner
                   and dropping tokens until the next event *)
                Tui_app.with_state_lock (fun () ->
                    Mutex.lock draw_mutex;
                    Fun.protect
                      ~finally:(fun () -> Mutex.unlock draw_mutex)
                      (fun () ->
                        state := Tui_app.apply_goal_changed !state;
                        state := refresh_sidebar_usage !state data;
                        let now = Unix.gettimeofday () in
                        if now -. !last_tick_at >= 0.04 then begin
                          last_tick_at := now;
                          state := Tui_app.tick !state
                        end;
                        draw_locked ~force:true ()))
              end
            done)
          ()
      in
      Fun.protect
        ~finally:(fun () ->
          animating := false;
          Thread.join ticker)
        (fun () ->
          let rec drive_loop prompt =
            let next, _ =
              Tui_app.drive ~shared_state:state
                ~on_render:(fun _ -> draw ())
                ~ask ~poll_event ~on_pending_action
                ~on_settle:hooks.on_turn_settled ~transport !state
                prompt
            in
            state := next;
            (* a submit parked during an ask for the now-current
               session (no drive of its own) starts here *)
            let current_id =
              Session.id (Tui_app.tui !state).Tui.session
            in
            if Tui_app.drive_running current_id then ()
            else
              match Tui_app.dequeue !state with
              | next, Tui_app.Submit text ->
                  state := next;
                  drive_loop text
              | next, _ -> state := next
          in
          drive_loop prompt)
    in
    (* Connect attempt polling: while the executor reports an
       attempt in flight, wake every 500ms (OAuthAuto /
       CommandPending poll interval) even without terminal input. *)
    let connect_polling = ref false in
    (* service.restart / location.reload in flight: (success
       message, result slot) landed on idle ticks *)
    let async_command_mutex = Mutex.create () in
    let async_commands :
        (string * (unit, string) result option ref) list ref =
      ref []
    in
    let run_async_command ~info ~success action =
      state :=
        Tui_app.show_toast !state
          (Tui_screens.toast_make ~variant:Tui_screens.Toast_info
             ~duration_ms:30000 info);
      draw ~force:true ();
      let slot = ref None in
      Mutex.lock async_command_mutex;
      async_commands := !async_commands @ [ (success, slot) ];
      Mutex.unlock async_command_mutex;
      ignore
        (Thread.create
           (fun () ->
             slot :=
               Some
                 (try action ()
                  with e -> Error (Printexc.to_string e)))
           ())
    in
    (* Data refresh runs off the render path: building the full
       snapshot (git diff/branches, catalog projections, plugin
       hooks) took hundreds of ms synchronously before the first
       paint of every dialog/panel a slash command opened. The
       dialog paints with the data already in state, the refresh
       lands on an idle tick like the original's reactive stores.
       Requests coalesce: one build in flight, one rerun queued. *)
    let refresh_mutex = Mutex.create () in
    let refresh_running = ref false in
    let refresh_queued = ref false in
    let refresh_pending : data option ref = ref None in
    (* command-palette.tsx matched resource result slot *)
    let palette_lookup_slot :
        (string * Tui_dialog.session_entry option) option ref =
      ref None
    in
    let last_discover_refresh = ref 0. in
    let apply_palette_lookup () =
      match !palette_lookup_slot with
      | Some (id, entry) ->
          palette_lookup_slot := None;
          Tui_app.with_state_lock (fun () ->
              state := Tui_app.apply_palette_lookup !state id entry)
      | None -> ()
    in
    let rec refresh () =
      Mutex.lock refresh_mutex;
      if !refresh_running then begin
        refresh_queued := true;
        Mutex.unlock refresh_mutex
      end
      else begin
        refresh_running := true;
        Mutex.unlock refresh_mutex;
        ignore
          (Thread.create
             (fun () ->
               let started = Unix.gettimeofday () in
               let data =
                 try hooks.on_refresh_data () with _ -> None
               in
               timing_log "refresh" started;
               Mutex.lock refresh_mutex;
               (match data with
                | Some _ -> refresh_pending := data
                | None -> ());
               refresh_running := false;
               let queued = !refresh_queued in
               refresh_queued := false;
               Mutex.unlock refresh_mutex;
               if queued then refresh ())
             ())
      end
    in
    let refresh_busy () =
      Mutex.lock refresh_mutex;
      let busy = !refresh_running || !refresh_pending <> None in
      Mutex.unlock refresh_mutex;
      busy
    in
    let apply_pending_refresh () =
      Mutex.lock refresh_mutex;
      let data = !refresh_pending in
      refresh_pending := None;
      Mutex.unlock refresh_mutex;
      match data with
      | Some data ->
          Tui_app.with_state_lock (fun () ->
              state := refresh_data !state data)
      | None -> ()
    in
    let apply_async_commands () =
      Mutex.lock async_command_mutex;
      let pending = !async_commands in
      let done_, waiting =
        List.partition (fun (_, slot) -> !slot <> None) pending
      in
      async_commands := waiting;
      Mutex.unlock async_command_mutex;
      List.iter
        (fun (success, slot) ->
          match !slot with
          | Some (Ok ()) ->
              Tui_app.with_state_lock (fun () ->
                  state :=
                    Tui_app.show_toast !state
                      (Tui_screens.toast_make
                         ~variant:Tui_screens.Toast_success success));
              refresh ()
          | Some (Error message) ->
              Tui_app.with_state_lock (fun () ->
                  state :=
                    Tui_app.show_toast !state
                      (Tui_screens.toast_error message))
          | None -> ())
        done_
    in
    let surface_of state =
      ( Option.map fst state.Tui_app.panel,
        Option.map fst state.Tui_app.dialog )
    in
    let prev_surface = ref (surface_of !state) in
    (* ui.dialog round-trip (plugin/api.tsx createDialogApi):
       alert/confirm/prompt/select/show presented with the
       original DialogAlert/DialogConfirm/DialogPrompt/
       DialogSelect semantics, blocking on keys until answered *)
    let plugin_dialog_answer (request : Tui_plugin_js.dialog_request) =
      let theme = (!state).live.app.tui.Tui.theme in
      let color_enabled = (!state).live.app.tui.Tui.color_enabled in
      let size =
        match request.size with
        | "large" -> Tui_dialog.Large
        | "xlarge" -> Tui_dialog.Xlarge
        | _ -> Tui_dialog.Medium
      in
      let titlecase text =
        if text = "" then text
        else
          String.make 1 (Char.uppercase_ascii text.[0])
          ^ String.sub text 1 (String.length text - 1)
      in
      let select_items indices =
        List.filter_map
          (fun i ->
            match List.nth_opt request.options i with
            | None -> None
            | Some option ->
                Some
                  (Tui_dialog.make_item ~value:(string_of_int i)
                     ~title:option.option_title
                     ?description:option.option_description
                     ?footer:option.option_footer
                     ?category:option.option_category
                     ~disabled:option.option_disabled
                     ~current:(request.current_index = Some i) ()))
          indices
      in
      let all_indices =
        List.init (List.length request.options) (fun i -> i)
      in
      let dialog =
        match request.kind with
        | "confirm" ->
            (* DialogConfirm: buttons [cancel, confirm] titlecased,
               confirm active, message muted *)
            {
              (Tui_dialog.create ~theme ~color_enabled ~size ~centered:request.centered
                 ~kind:Tui_dialog.Commands ~title:request.title
                 ~title_placeholder:"" ?description:request.message
                 ~render_filter:false ~hide_list:true
                 ~buttons:
                   [
                     titlecase
                       (Option.value request.cancel_label ~default:"cancel");
                     titlecase
                       (Option.value request.confirm_label
                          ~default:"confirm");
                   ]
                 [])
              with
              Tui_dialog.selected = 1;
            }
        | "prompt" ->
            (* DialogPrompt: description, textarea placeholder
               "Enter text", Submit button *)
            {
              (Tui_dialog.create ~theme ~color_enabled ~size ~centered:request.centered
                 ~kind:Tui_dialog.Commands ~title:request.title
                 ~title_placeholder:
                   (Option.value request.placeholder
                      ~default:"Enter text")
                 ?description:request.description ~hide_list:true
                 ~buttons:[ "Submit" ] [])
              with
              Tui_dialog.filter = Option.value request.value ~default:"";
            }
        | "select" ->
            let indices =
              match request.search_fn with
              | Some search -> (
                  match search "" with
                  | Some indices -> indices
                  | None -> all_indices)
              | None -> all_indices
            in
            let footer_actions =
              List.map
                (fun (action : Tui_plugin_js.dialog_action) ->
                  ( action.action_title,
                    Option.value action.action_bind ~default:"" ))
                request.actions
            in
            Tui_dialog.create ~theme ~color_enabled ~size ~centered:request.centered
              ~kind:Tui_dialog.Commands ~title:request.title
              ~title_placeholder:
                (Option.value request.placeholder ~default:"Search")
              ~skip_filter:(request.search_fn <> None)
              ~footer_actions
              ?current:
                (Option.map string_of_int request.current_index)
              (select_items indices)
        | _ ->
            (* DialogAlert / dialog.show: message muted, ok button *)
            Tui_dialog.create ~theme ~color_enabled ~size ~centered:request.centered
              ~kind:Tui_dialog.Commands ~title:request.title
              ~title_placeholder:"" ?description:request.message
              ~render_filter:false ~hide_list:true ~buttons:[ "ok" ] []
      in
      state := Tui_app.open_plugin_dialog !state dialog;
      let selected_index dialog =
        match Tui_dialog.selected_option dialog with
        | Some item -> int_of_string_opt item.Tui_dialog.value
        | None -> None
      in
      let rec wait dialog =
        state := Tui_app.open_plugin_dialog !state dialog;
        draw ~force:true ();
        (* ui.dialog.clear/set are live while open (dialog.tsx):
           poll the host between terminal events *)
        match request.clear_poll () with
        | `Clear -> Json.Null
        | `Set (size, centered) ->
            wait
              {
                dialog with
                Tui_dialog.size =
                  (match size with
                   | "large" -> Tui_dialog.Large
                   | "xlarge" -> Tui_dialog.Xlarge
                   | _ -> Tui_dialog.Medium);
                centered;
              }
        | `None -> (
            match Tui_notty.reader_event ~timeout:0.1 !reader !term with
            | None -> wait dialog
            | Some event -> (
        match event with
        | `End -> Json.Null
        | `Resize _ as event ->
            let next, _ = Tui_app.step_term_event !state event in
            state := Tui_app.open_plugin_dialog next dialog;
            wait dialog
        | `Hover (x, y) -> (
            let dialog, action =
              Tui_dialog.mouse_step ~width:(Tui_app.width !state)
                ~height:(Tui_app.height !state) dialog
                Tui_dialog.Mouse_move ~x ~y
            in
            match action with
            | Tui_dialog.Mouse_continue -> wait dialog
            | _ -> wait dialog)
        | `Mouse (kind, (x, y), _) -> (
            let mouse_kind =
              match kind with
              | `Drag -> Some Tui_dialog.Mouse_move
              | `Press `Left -> Some Tui_dialog.Mouse_down
              | `Release -> Some Tui_dialog.Mouse_up
              | _ -> None
            in
            match mouse_kind with
            | None -> wait dialog
            | Some mouse_kind -> (
                let dialog, action =
                  Tui_dialog.mouse_step ~width:(Tui_app.width !state)
                    ~height:(Tui_app.height !state) dialog mouse_kind ~x ~y
                in
                match action with
                | Tui_dialog.Mouse_continue -> wait dialog
                | Tui_dialog.Mouse_close -> Json.Null
                | Tui_dialog.Mouse_footer index ->
                    trigger_action dialog index;
                    wait dialog
                | Tui_dialog.Mouse_select value -> answer dialog value))
        | #Notty.Unescape.event as event -> (
            let key = Tui_notty.dialog_key_of_event event in
            (* DialogSelect actions: bound keys trigger without
               closing; selection-required needs a selection *)
            let action_index =
              match Tui_app.event_key_string event with
              | None -> None
              | Some key_string ->
                  List.fold_left
                    (fun acc (index, action) ->
                      match acc with
                      | Some _ -> acc
                      | None ->
                          let action : Tui_plugin_js.dialog_action =
                            action
                          in
                          (match action.action_bind with
                           | Some bind
                             when Tui_keybind.key_equal bind key_string ->
                               Some index
                           | _ -> None))
                    None
                    (List.mapi
                       (fun index action -> (index, action))
                       request.actions)
            in
            match (request.kind, key, action_index) with
            | "select", _, Some index ->
                trigger_action dialog index;
                wait dialog
            | "confirm", (Tui_dialog.Left | Tui_dialog.Right | Tui_dialog.Tab),
              _ ->
                wait
                  {
                    dialog with
                    Tui_dialog.selected =
                      (if dialog.selected = 1 then 0 else 1);
                  }
            | "confirm", Tui_dialog.Escape, _ ->
                (* new-designs escape chooses cancel *)
                Json.Bool false
            | "confirm", Tui_dialog.Enter, _ ->
                Json.Bool (dialog.selected = 1)
            | "prompt", Tui_dialog.Enter, _ -> Json.String dialog.filter
            | ("alert" | "show"), Tui_dialog.Enter, _ -> Json.Null
            | _, (Tui_dialog.Escape | Tui_dialog.Ctrl_c), _ -> Json.Null
            | _ ->
                let dialog, action =
                  Tui_dialog.step_bound (!state).screens.keybinds
                    (Tui_app.event_key_string event) dialog key
                in
                match action with
                | Tui_dialog.Close -> Json.Null
                | Tui_dialog.Select value -> answer dialog value
                | Tui_dialog.Continue ->
                    (* custom search re-runs on every filter change *)
                    let dialog =
                      match (request.kind, request.search_fn) with
                      | "select", Some search -> (
                          match search dialog.filter with
                          | Some indices ->
                              {
                                dialog with
                                Tui_dialog.options = select_items indices;
                                selected = 0;
                              }
                          | None -> dialog)
                      | _ -> dialog
                    in
                    wait dialog)))
      and trigger_action dialog index =
        match
          ( List.nth_opt request.actions index,
            request.action_fn )
        with
        | Some action, Some trigger ->
            if
              action.action_selection = "none"
              || selected_index dialog <> None
            then trigger index (selected_index dialog)
        | _ -> ()
      and answer _dialog value =
        match request.kind with
        | "select" ->
            Json.Number
              (string_of_int
                 (int_of_string_opt value |> Option.value ~default:0))
        | "prompt" -> Json.String _dialog.filter
        | _ -> Json.Null
      in
      let answer = wait dialog in
      state := Tui_app.close_plugin_dialog !state;
      draw ~force:true ();
      answer
    in
    (* Form.ask presenter (routes/session/form.tsx FormPrompt):
       a blocking form from a tool (websearch provider selection,
       question) renders over the session instead of falling
       through to a cooked-terminal prompt that notty raw input
       starves. Fields present sequentially; esc cancels the
       whole form; [timeout_ms] bounds the wait (websearch
       provider selection: 1 minute) via the dialog clear poll. *)
    let form_presenter ~session_id ~title ~fields ~timeout_ms =
      Tui_app.begin_terminal_ask ();
      Fun.protect ~finally:Tui_app.end_terminal_ask (fun () ->
      (* FormPrompt replaces the prompt (form.tsx); the view
         state machine lives in Form_present, this loop only
         feeds terminal events and bounds the wait *)
      let deadline =
        Option.map
          (fun ms -> Unix.gettimeofday () +. (float_of_int ms /. 1000.))
          timeout_ms
      in
      let view = ref (Form_present.create_view ~title ~fields) in
      let pasting = ref false in
      let paste_buffer = ref "" in
      state := Tui_app.set_form_prompt !state (Some !view);
      (* Pending per session: navigation (tab switch, leader
         dialogs) stays live while the form waits; switching
         away hides it, returning re-shows it. The presenter
         used to swallow every non-form event, so the options
         were unreachable after switching interface. *)
      let owner =
        Option.value session_id
          ~default:(Session.id (Tui_app.tui !state).Tui.session)
      in
      state := Tui_app.set_form_owner !state (Some owner);
      let in_owner () =
        Session.id (Tui_app.tui !state).Tui.session = owner
      in
      let overlay_open () =
        !state.dialog <> None || !state.panel <> None
        || !state.connect_view <> None
      in
      let navigate event =
        let next, action = Tui_app.step_term_event !state event in
        state := next;
        (* actions that only move the view / pick a setting are
           safe while the asking tool blocks; submits and
           commands wait for the form to settle *)
        match action with
        | Tui_app.Activate_session session_id -> (
            match hooks.on_activate_session !state session_id with
            | Some session ->
                state := Tui_app.switch_session !state session
            | None -> ())
        | Tui_app.Model_selected value -> hooks.on_model_selected value
        | Tui_app.Agent_selected value -> hooks.on_agent_selected value
        | Tui_app.Theme_selected value -> hooks.on_theme_selected value
        | Tui_app.Setting_changed (id, value) ->
            hooks.on_setting_changed id value
        | Tui_app.Copy_selection text ->
            ignore (Tui_effects.copy_to_clipboard text)
        | Tui_app.Submit text ->
            state := Tui_app.queue_submitted !state text
        | _ -> ()
      in
      let mouse_outside_form x y =
        let layout =
          Tui_app.layout_of ~width:(Tui_app.width !state) !state
        in
        let strip = if layout.tabs_horizontal then 1 else 0 in
        let pad = if layout.content_width < 44 then 1 else 2 in
        let inner = max 1 (layout.content_width - (2 * pad)) in
        let form_len =
          List.length
            (Tui_app.form_lines ~color:false ~width:inner !state !view)
        in
        let form_top =
          strip + (Tui_app.height !state - strip) - 1 - form_len
        in
        y < form_top || x < layout.tabs_width
        || x >= layout.tabs_width + layout.content_width
      in
      let finish outcome =
        state := Tui_app.set_form_prompt !state None;
        draw ~force:true ();
        Some outcome
      in
      let rec wait () =
        state := Tui_app.set_form_prompt !state (Some !view);
        draw ~force:true ();
        if
          match deadline with
          | Some deadline -> Unix.gettimeofday () >= deadline
          | None -> false
        then finish Form_present.Cancelled
        else
          match Tui_notty.reader_event ~timeout:0.1 !reader !term with
          | None -> wait ()
          | Some `End -> finish Form_present.Cancelled
          | Some (`Resize _ as event) ->
              let next, _ = Tui_app.step_term_event !state event in
              state := next;
              wait ()
          | Some (`Hover (x, y) as event)
            when (not (in_owner ())) || overlay_open ()
                 || mouse_outside_form x y ->
              navigate event;
              wait ()
          | Some (`Hover (x, y)) ->
              let next, outcome =
                Tui_app.form_mouse_step !state `Drag ~x ~y
              in
              state := next;
              (match Tui_app.form_prompt_of !state with
               | Some current -> view := current
               | None -> ());
              (match outcome with
               | Some outcome -> finish outcome
               | None -> wait ())
          | Some (`Mouse (_, (x, y), _) as event)
            when (not (in_owner ())) || overlay_open ()
                 || mouse_outside_form x y ->
              navigate event;
              wait ()
          | Some (`Mouse (kind, (x, y), _)) ->
              (* form.tsx mouse: option hover/down selects, up
                 confirms; tab up switches (see
                 Tui_app.form_mouse_step) *)
              let next, outcome =
                Tui_app.form_mouse_step !state kind ~x ~y
              in
              state := next;
              (match Tui_app.form_prompt_of !state with
               | Some current -> view := current
               | None -> ());
              (match outcome with
               | Some outcome -> finish outcome
               | None -> wait ())
          | Some (`Paste `Start) when in_owner () && not (overlay_open ()) ->
              pasting := true;
              paste_buffer := "";
              wait ()
          | Some (`Paste `End) when !pasting ->
              pasting := false;
              let text = !paste_buffer in
              paste_buffer := "";
              if text = "" then wait ()
              else
                let next, outcome =
                  Form_present.step_view !view
                    (Form_present.Char_key text)
                in
                view := next;
                (match outcome with
                 | Some outcome -> finish outcome
                 | None -> wait ())
          | Some (#Notty.Unescape.event as event) when !pasting -> (
              (* literal paste text: a newline inside the paste
                 must not submit the form mid-paste *)
              (match event with
               | `Paste _ -> ()
               | _ ->
                   let text =
                     if
                       Tui_notty.is_return event
                       || Tui_notty.is_newline event
                     then Some " "
                     else Tui_notty.text_of_event event
                   in
                   match text with
                   | Some text -> paste_buffer := !paste_buffer ^ text
                   | None -> ());
              wait ())
          | Some (#Notty.Unescape.event as event)
            when (not (in_owner ())) || overlay_open ()
                 || Tui_app.form_navigation_key !state event ->
              navigate event;
              wait ()
          | Some (#Notty.Unescape.event as event) ->
              let key =
                if Tui_app.event_key_string event = Some "shift+tab"
                then Form_present.Shift_tab_key
                else
                  match Tui_notty.dialog_key_of_event event with
                  | Tui_dialog.Tab -> Form_present.Tab_key
                  | Tui_dialog.Up -> Form_present.Up_key
                  | Tui_dialog.Down -> Form_present.Down_key
                  | Tui_dialog.Enter -> Form_present.Enter_key
                  | Tui_dialog.Escape -> Form_present.Escape_key
                  | Tui_dialog.Backspace -> Form_present.Backspace_key
                  | Tui_dialog.Ctrl_c -> Form_present.Escape_key
                  | Tui_dialog.Char " " -> Form_present.Space_key
                  | Tui_dialog.Char text -> Form_present.Char_key text
                  | _ -> Form_present.Char_key ""
              in
              if key = Form_present.Char_key "" then wait ()
              else
                let next, outcome = Form_present.step_view !view key in
                view := next;
                (match outcome with
                | Some outcome -> finish outcome
                | None -> wait ())
      in
      wait ())
    in
    Form_present.presenter := Some form_presenter;
    (try
       let last_session_id =
         ref (Session.id (Tui_app.tui !state).Tui.session)
       in
       let notify_session_changed () =
         let session = (Tui_app.tui !state).Tui.session in
         if Session.id session <> !last_session_id then begin
           last_session_id := Session.id session;
           (* goal.tsx createEffect on sessionID: clear, then load;
              the refresh below is the load, so the previous
              session's goal never shows on the new one *)
           state := Tui_app.set_goal !state None;
           hooks.on_session_changed session;
           refresh ()
         end
       in
       let needs_draw = ref true in
       (* goal.tsx rpc changed subscription: apply the current
          session's change at once, ignore other sessions' *)
       let apply_goal_changed () =
         let before = !state in
         state := Tui_app.apply_goal_changed !state;
         if !state != before then needs_draw := true
       in
       (* Idle CPU: only paint when something changed. The old
          loop force-drew the full frame on every 500ms poll;
          with a long transcript that alone was ~5% CPU at rest
          (official idles ~1%). Events, animation, toast expiry,
          terminal output and landed async data mark dirty. *)
       (* one-event stash for motion coalescing below *)
       let pending_event = ref None in
       (* last input event or busy tick: idle compaction
          (Gc_policy.idle_tick) only runs once this is old enough,
          so its stop-the-world pause never lands on a keypress or
          a streaming frame *)
       let last_activity = ref (Unix.gettimeofday ()) in
       let rec loop () =
         notify_session_changed ();
         apply_goal_changed ();
         let before_refresh = !state in
         apply_pending_refresh ();
         if !state != before_refresh then needs_draw := true;
         (* a panel/dialog that just opened re-feeds its data
            off the render path; it paints first with the data
            already in state, like the original's reactive read *)
         let surface = surface_of !state in
         if surface <> !prev_surface then begin
           prev_surface := surface;
           match surface with
           | None, None -> ()
           | _ -> refresh ()
         end;
         (* Animation/toast only set the wake cadence below:
            their tick changes state, which marks needs_draw.
            Force-drawing on animation_active alone repainted
            the full frame every loop turn (hovered tab after a
            click, toast on screen) even when nothing changed. *)
         if
           !needs_draw || Tui_app.debug_fps_is_enabled ()
           || Tui_app.console_is_open ()
         then begin
           draw ~force:true ();
           needs_draw := false
         end;
         let timeout =
           match Tui_app.diff_base_timeout !state with
           | Some due -> Some (min 0.5 due)
           | None ->
               if Tui_app.debug_fps_is_enabled () then
                 (* debug overlay on: run the frame loop at
                    renderer cadence (~60fps with frame cost) so
                    fps/frame_ms measure the real frame cost
                    instead of the idle poll *)
                 Some 0.014
               else if
                 !state.Tui_app.terminal_active || refresh_busy ()
               then Some 0.05
               else if Tui_app.animation_active !state then
                 (* tab marquee steps every 80ms
                    (session-tabs.tsx MARQUEE_INTERVAL); plugin
                    slots re-render on the same tick *)
                 Some 0.08
               else if Tui_app.toast_active !state then Some 0.5
               else Some 1.0
         in
         Mutex.lock drive_mutex;
         if !drive_queue = [] then drive_consumed := true;
         Mutex.unlock drive_mutex;
         let timeout =
           if !drive_active then Some 0.05 else timeout
         in
         let event =
           let raw =
             match !pending_event with
             | Some event ->
                 pending_event := None;
                 Some event
             | None -> (
                 Mutex.lock drive_mutex;
                 let queued =
                   match !drive_queue with
                   | event :: rest ->
                       drive_queue := rest;
                       Some event
                   | [] -> None
                 in
                 Mutex.unlock drive_mutex;
                 match queued with
                 | Some event -> Some event
                 | None -> Tui_notty.reader_event ?timeout !reader !term)
           in
           (* Motion coalescing: any-event tracking reports far
              faster than frames; stepping+painting every report
              is a repaint storm (web terminals fragment the
              frames into flicker). Keep only the latest of a
              consecutive Hover/Drag run already queued. *)
           let motion_kind = function
             | `Hover _ -> Some `Hover
             | `Mouse (`Drag, _, _) -> Some `Drag
             | _ -> None
           in
           match raw with
           | Some event when motion_kind event <> None ->
               let kind = motion_kind event in
               let rec drain latest =
                 match
                   Tui_notty.reader_event ~timeout:0. !reader !term
                 with
                 | Some next when motion_kind next = kind ->
                     drain next
                 | Some next ->
                     pending_event := Some next;
                     latest
                 | None -> latest
               in
               Some (drain event)
           | other -> other
         in
         match event with
         | None ->
             let before_tick = !state in
             state := Tui_app.tick !state;
             if !state != before_tick then needs_draw := true;
             if !state.Tui_app.terminal_active then begin
               Pty.poll pty_registry;
               if Buffer.length pty_output > 0 then begin
                 let output = Buffer.contents pty_output in
                 Buffer.clear pty_output;
                 state := Tui_app.feed_terminal !state output;
                 draw ()
               end
             end;
             if !connect_polling then begin
               let next, active = hooks.on_connect_poll !state in
               state := next;
               connect_polling := active
             end;
             (* title generation lands beside the turn; pick it up
                when it arrives instead of waiting for a keypress *)
             apply_pending_refresh ();
             apply_palette_lookup ();
             (* dialog-model.tsx discovering: model options are
                reactive in the original, so while the 10s window
                runs, re-feed data on the idle tick and the open
                dialog rebuilds as discovery lands *)
             (match (!state.Tui_app.dialog, !state.Tui_app.model_discover_until) with
              | Some (Tui_app.Models, _), Some _
                when Unix.gettimeofday () -. !last_discover_refresh >= 1. ->
                  last_discover_refresh := Unix.gettimeofday ();
                  refresh ()
              | _ -> ());
             apply_async_commands ();
             (match hooks.on_startup_data () with
              | Some data ->
          Tui_app.with_state_lock (fun () ->
              state := refresh_data !state data)
              | None -> ());
             ignore (hooks.on_plugin_pending_dialogs plugin_dialog_answer);
             (* reactive slot re-render: panel input getters and
                signal reads stay current on the idle tick. Poll
                unconditionally: gating on existing panel/texts
                meant a plugin that finished loading after the
                first frame (no texts yet) was never picked up
                until some unrelated refresh. With no plugin
                hosts loaded the hook folds an empty table. *)
             begin
               let texts, events =
                 hooks.on_plugin_slots
                   (Tui_app.plugin_slot_input !state)
               in
               if
                 texts <> !state.Tui_app.screens.plugin_slot_texts
                 || events <> []
               then
                 state :=
                   Tui_app.apply_plugin_slots !state texts events
             end;
             (let session = (Tui_app.tui !state).Tui.session in
              match session.Session.title with
              | Some title
                when title <> !state.Tui_app.sidebar.Tui_sidebar.title ->
                  refresh ()
              | _ -> ());
             if !state != before_tick then needs_draw := true;
             (* a running turn / animation / terminal pane / data
                refresh counts as activity (frames are being made);
                the idle tick's own repaint does not -- tick
                returns a fresh state every second *)
             if
               Tui_app.animation_active !state
               || !state.Tui_app.terminal_active || refresh_busy ()
             then last_activity := Unix.gettimeofday ()
             else
               Gc_policy.idle_tick
                 ~idle_for:(Unix.gettimeofday () -. !last_activity);
             loop ()
         | Some event ->
         last_activity := Unix.gettimeofday ();
         let before_event, next, action =
           Tui_app.with_state_lock (fun () ->
               let before = !state in
               let next, action = Tui_app.step_term_event before event in
               state := next;
               (before, next, action))
         in
         (* hover that changed nothing visible returns the same
            state physically; do not repaint for it *)
         if
           match event with
           | `Hover _ -> next != before_event
           | _ -> true
         then needs_draw := true;
         notify_session_changed ();
         (match event with
          | `Resize (width, height) when !state.Tui_app.terminal_active -> (
              match !pty_current with
              | Some id ->
                  ignore
                    (Pty.update pty_registry id ~title:None
                       ~size:(Some (max 1 (width - 2), max 1 (height - 1))))
              | None -> ())
          | _ -> ());
         match action with
         | Tui_app.Exit -> ()
         | Continue | Interrupt | Background | Permission_reply _ -> loop ()
         | Submit prompt ->
             (* user message enters the transcript waterfall before
                the (blocking) transport drive starts *)
             draw ~force:true ();
             drive prompt;
             refresh ();
             (let history =
                Session.history (Tui_app.tui !state).Tui.session
              in
              match List.rev history with
              | Message.Assistant { error = Some e; _ } :: _
                when List.mem e.type_
                       [ "provider.free-limit"; "provider.go-limit";
                         "provider.go-access" ] ->
                  let path =
                    Filename.concat
                      (try Sys.getenv "HOME" with Not_found -> ".")
                      ".local/state/opencode/go-upsell.json"
                  in
                  let store =
                    try
                      let ic = open_in path in
                      let text =
                        really_input_string ic (in_channel_length ic)
                      in
                      close_in ic;
                      (match Json.parse text with Ok json -> Tui_screens.go_upsell_store_of_json json | Error _ -> { Tui_screens.last_seen_at = None; dont_show = false })
                    with _ ->
                      { Tui_screens.last_seen_at = None; dont_show = false }
                  in
                  let now_ms = Unix.gettimeofday () *. 1000. in
                  let input = !state.Tui_app.input in
                  let decision =
                    Tui_screens.limit_restore_decision
                      ~error_type:e.type_
                      ~input_empty:
                        (String.trim input.Tui_input.text = ""
                        && input.Tui_input.pasted = []
                        && input.Tui_input.mentions = [])
                      ~mode_normal:(input.Tui_input.mode = Tui_input.Normal)
                      ~dialog_open:
                        (!state.panel <> None || !state.dialog <> None)
                      ~now_ms store
                  in
                  (match decision with
                   | Tui_screens.Skip -> ()
                   | Restore_only | Restore_and_offer ->
                       (* restorePrompt: recalled user text back into
                          the empty prompt *)
                       state :=
                         {
                           !state with
                           Tui_app.input =
                             {
                               input with
                               Tui_input.text = prompt;
                               cursor = String.length prompt;
                               anchor = None;
                             };
                         };
                       if decision = Restore_and_offer then begin
                         (try
                            ignore
                              (Sys.command
                                 ("mkdir -p "
                                 ^ Filename.quote (Filename.dirname path)));
                            let oc = open_out path in
                            output_string oc
                              (Json.to_string
                                 (Tui_screens.go_upsell_store_to_json
                                    { store with last_seen_at = Some now_ms }));
                            close_out oc
                          with _ -> ());
                         state :=
                           Tui_app.open_go_upsell
                             ?reset:
                               (Option.map
                                  (fun retry ->
                                    Tui_screens.format_reset_time
                                      (now_ms +. float_of_int retry))
                                  e.retryAfterMs)
                             !state
                       end)
              | _ -> ());
             draw ~force:true ();
             loop ()
         | Shell_command command ->
             ignore (hooks.on_shell command);
             refresh ();
             loop ()
         | Terminal_input bytes ->
             (match !pty_current with
              | Some id -> ignore (Pty.write pty_registry id bytes)
              | None -> ());
             loop ()
         | Command command ->
             let starts prefix =
               String.length command > String.length prefix
               && String.sub command 0 (String.length prefix) = prefix
             in
             let arg prefix =
               String.sub command (String.length prefix)
                 (String.length command - String.length prefix)
             in
             if starts "model.favorite:" then begin
              let value = arg "model.favorite:" in
              (match String.index_opt value '/' with
               | Some slash ->
                   let provider_id = String.sub value 0 slash in
                   let model_id =
                     String.sub value (slash + 1)
                       (String.length value - slash - 1)
                   in
                   let enabled =
                     Model_preference.toggle_favorite
                       { Model_preference.provider_id; model_id }
                   in
                   let models =
                     List.map
                       (fun (m : Tui_dialog.model_entry) ->
                         if
                           m.provider_id = provider_id
                           && m.model_id = model_id
                         then { m with favorite = enabled }
                         else m)
                       !state.models
                   in
                   state :=
                     Tui_app.reopen_dialog
                       { !state with models } Tui_app.Models
               | None -> ());
              draw ~force:true ();
              loop ()
            end
            else if command = "session.fork" || starts "session.fork:" then begin
               draw ~force:true ();
               let before =
                 if command = "session.fork" then None
                 else Some (arg "session.fork:")
               in
               (match hooks.on_fork !state before with
                | Ok (forked, restored) ->
                    state :=
                      Tui_app.fork_settled !state forked
                        ~restored_prompt:restored
                | Error message ->
                    state := Tui_app.fork_failed !state message);
               draw ~force:true ();
               loop ()
             end
             else if starts "session.revert:" then begin
               (match hooks.on_revert !state (arg "session.revert:") with
                | Ok restored ->
                    state :=
                      Tui_app.revert_settled !state
                        ~restored_prompt:restored
                | Error message ->
                    state :=
                      Tui_app.show_toast !state
                        (Tui_screens.toast_make
                           ~variant:Tui_screens.Toast_error
                           ~duration_ms:5000 message));
               loop ()
             end
             else if starts "message.copy:" then begin
               if not (hooks.on_copy_message !state (arg "message.copy:"))
               then
                 state :=
                   Tui_app.set_toast !state
                     (Some "Failed to copy message");
               loop ()
             end
             else if
               starts "plugins.toggle:" || starts "dialog.plugins.update:"
               || command = "dialog.plugins.check"
             then begin
               (match hooks.on_plugin_action command with
                | Ok entries ->
                    (match entries with
                     | Some entries ->
                         state :=
                           {
                             !state with
                             screens =
                               {
                                 !state.screens with
                                 plugin_entries =
                                   Tui_feature.sort_plugin_entries entries;
                               };
                           }
                     | None -> ())
                | Error message ->
                    if starts "plugins.toggle:" then
                      state :=
                        Tui_app.plugin_toggle_revert !state
                          (arg "plugins.toggle:");
                    let message =
                      if starts "plugins.toggle:" then
                        "Failed to update plugin " ^ arg "plugins.toggle:"
                      else message
                    in
                    state :=
                      Tui_app.show_toast !state
                        (Tui_screens.toast_make
                           ~variant:Tui_screens.Toast_error message));
               state := Tui_app.set_plugin_checking !state false;
               state := Tui_app.set_plugin_updating !state [];
               loop ()
             end
             else if starts "diff.source:" || starts "diff.base:" then begin
               let files, detail =
                 if starts "diff.base:" then
                   hooks.on_diff_base !state (arg "diff.base:")
                 else hooks.on_diff_source !state (arg "diff.source:")
               in
               state :=
                 {
                   !state with
                   screens =
                     {
                       !state.screens with
                       diff_files = files;
                       diff_source_detail = detail;
                       diff_loading = false;
                     };
                 };
               state := Tui_app.open_panel !state Tui_app.Diff;
               loop ()
             end
             else if command = "session.terminal" || starts "session.terminal:"
             then begin
               let existing =
                 if starts "session.terminal:" then
                   Pty.get pty_registry (arg "session.terminal:")
                 else None
               in
               let info =
                 match existing with
                 | Some info -> Ok info
                 | None ->
                     Pty.create pty_registry
                       {
                         Pty.command = None;
                         args = [];
                         cwd = Some directory;
                         title = None;
                         env = [];
                       }
               in
               (match info with
                | Ok info ->
                    pty_current := Some info.Pty.id;
                    if not (Hashtbl.mem pty_attachments info.Pty.id) then
                      (match
                         Pty.attach pty_registry info.Pty.id ~cursor:(Some 0)
                           ~on_data:(fun data ->
                             Buffer.add_string pty_output data)
                           ~on_end:(fun _ ->
                             state :=
                               Tui_app.set_terminal_failure !state
                                 "Terminal disconnected")
                       with
                       | Ok attachment ->
                           Hashtbl.replace pty_attachments info.Pty.id
                             attachment;
                           Buffer.add_string pty_output attachment.replay;
                           attachment.activate ()
                       | Error _ -> ());
                    let width, height = Notty_unix.Term.size !term in
                    state :=
                      Tui_app.open_terminal_pane !state
                        ~title:info.Pty.title ~cols:width
                        ~rows:(max 1 (height - 1));
                    state :=
                      Tui_app.set_terminal_entries !state
                        (Pty.list pty_registry
                         |> List.map (fun (i : Pty.info) -> (i.id, i.title)));
                    Pty.poll pty_registry;
                    if Buffer.length pty_output > 0 then begin
                      let output = Buffer.contents pty_output in
                      Buffer.clear pty_output;
                      state := Tui_app.feed_terminal !state output;
                      let responses =
                        Tui_app.drain_terminal_responses !state
                      in
                      if responses <> "" then
                        ignore
                          (Pty.write pty_registry info.Pty.id responses)
                    end
                | Error message ->
                    state :=
                      Tui_app.set_toast !state
                        (Some ("Unable to load terminal: " ^ message)));
               draw ~force:true ();
               loop ()
             end
             else if starts "plugin.command:" then begin
               let rest = arg "plugin.command:" in
               let id, input =
                 match String.index_opt rest '\n' with
                 | Some i ->
                     ( String.sub rest 0 i,
                       Some
                         (String.sub rest (i + 1)
                            (String.length rest - i - 1)) )
                 | None -> (rest, None)
               in
               let on_dialog = plugin_dialog_answer in
               let toasts = hooks.on_plugin_command on_dialog id input in
               refresh ();
               (match toasts with
                | [] -> ()
                | messages ->
                    state :=
                      Tui_app.set_toast !state
                        (Some (List.hd (List.rev messages))));
               draw ~force:true ();
               loop ()
             end
             else if command = "terminal.suspend" then begin
               (* app.tsx terminal.suspend (ctrl+z, non-Windows):
                  renderer.suspend, SIGTSTP the process group,
                  resume on SIGCONT *)
               suspend_term ();
               (try Unix.kill 0 Sys.sigtstp with Unix.Unix_error _ -> ());
               resume_term ();
               draw ~force:true ();
               loop ()
             end
             else if command = "service.restart" then begin
               state := Tui_app.close_dialog !state;
               run_async_command ~info:"Restarting service\xe2\x80\xa6"
                 ~success:"Service restarted" hooks.on_service_restart;
               loop ()
             end
             else if command = "location.reload" then begin
               state := Tui_app.close_dialog !state;
               run_async_command ~info:"Reloading configuration\xe2\x80\xa6"
                 ~success:"Configuration reloaded"
                 hooks.on_location_reload;
               loop ()
             end
             else begin
               (* visible feedback for commands handled by the caller
                  (compact/undo/redo/reload/restart/custom): toast
                  the command title *)
               let title =
                 match
                   List.find_opt
                     (fun c -> c.Tui_slash.id = command)
                     Tui_slash.registry
                 with
                 | Some c -> c.Tui_slash.title
                 | None -> command
               in
               state := Tui_app.set_toast !state (Some title);
               draw ~force:true ();
               if hooks.on_command command then loop ()
             end
         | Activate_session session_id ->
             (match hooks.on_activate_session !state session_id with
              | Some session ->
                  state := Tui_app.switch_session !state session
              | None -> ());
             loop ()
         | Palette_session_lookup session_id ->
             draw ~force:true ();
             ignore
               (Thread.create
                  (fun () ->
                    palette_lookup_slot :=
                      Some
                        ( session_id,
                          try hooks.on_session_lookup session_id
                          with _ -> None ))
                  ());
             loop ()
         | Model_selected value ->
             hooks.on_model_selected value;
             loop ()
         | Agent_selected value ->
             hooks.on_agent_selected value;
             loop ()
         | Theme_selected value ->
             hooks.on_theme_selected value;
             loop ()
         | Connect_selected value ->
             state := hooks.on_connect_selected !state value;
             loop ()
         | Connect_prompt_warning ->
             state := hooks.on_connect_prompt_warning !state;
             loop ()
         | ( Connect_method_selected _ | Connect_key_submit _
           | Connect_account_activate _ | Connect_account_rename _
           | Connect_account_delete _ | Connect_oauth_open _
           | Connect_oauth_copy _ | Connect_oauth_complete _
           | Connect_form_answer _ ) as action ->
             draw ~force:true ();
             state := hooks.on_connect_action !state action;
             let next, active = hooks.on_connect_poll !state in
             state := next;
             connect_polling := active;
             loop ()
         | Composer_select (tab, index) ->
             (* Only Subagents entries are sessions; Shell output /
                Scripts select are handled in the tab components
                (shell-tab.tsx DialogShellOutput) -- never activate
                a job id as a session. *)
             (match tab with
              | Tui_sidebar.Subagents -> (
                  match
                    List.nth_opt
                      (Option.value
                         (List.assoc_opt tab (!state).composer.entry_ids)
                         ~default:[])
                      index
                  with
                  | Some session_id -> (
                      match hooks.on_activate_session !state session_id with
                      | Some session ->
                          state := Tui_app.switch_session !state session
                      | None -> ())
                  | None -> ())
              | _ -> ());
             loop ()
         | Composer_interrupt (tab, index) ->
             (match
                List.nth_opt
                  (Option.value
                     (List.assoc_opt tab (!state).composer.entry_ids)
                     ~default:[])
                  index
              with
              | Some id -> (
                  match tab with
                  | Tui_sidebar.Subagents ->
                      ignore (Session_execution.interrupt id)
                  | Tui_sidebar.Shell ->
                      ignore (Background_jobs.cancel_any id)
                  | Tui_sidebar.Scripts ->
                      ignore (Codemode_exec.cancel_job id)
                  | Tui_sidebar.Terminals -> ())
              | None -> ());
             loop ()
         | Variant_selected variant ->
             let tui = (!state).live.app.tui in
             if tui.Tui.provider <> "" && tui.Tui.model <> "" then
               Model_preference.save_variant
                 {
                   Model_preference.provider_id = tui.Tui.provider;
                   model_id = tui.Tui.model;
                 }
                 variant;
             loop ()
         | Mcp_selected _ | Skill_selected _
         | Setting_open_picker _ -> loop ()
         | Setting_changed (id, value) ->
             hooks.on_setting_changed id value;
             loop ()
         | Mcp_toggle name ->
             hooks.on_mcp_toggle name;
             state := Tui_app.mcp_settled !state name;
             loop ()
         | Mcp_sign_in integration ->
             state := hooks.on_mcp_sign_in !state integration;
             let next, active = hooks.on_connect_poll !state in
             state := next;
             connect_polling := active;
             loop ()
         | Debug_copy text ->
             if not (hooks.on_debug_copy text) then
               state :=
                 Tui_app.set_toast !state
                   (Some "Failed to copy debug info");
             loop ()
         | Rename_submit (session_id, title) ->
             (match hooks.on_rename_submit session_id title with
              | Ok () -> ()
              | Error message ->
                  state :=
                    Tui_app.show_toast !state
                      (Tui_screens.toast_make
                         ~variant:Tui_screens.Toast_error ~duration_ms:5000
                         (Tui_dialogs.rename_error message)));
             loop ()
         | Session_delete session_id ->
             (match hooks.on_session_delete session_id with
              | Ok () -> ()
              | Error message ->
                  state :=
                    Tui_app.show_toast !state
                      (Tui_screens.toast_make
                         ~variant:Tui_screens.Toast_error ~duration_ms:5000
                         ("Failed to delete session: " ^ message)));
             loop ()
         | Session_pin_toggle session_id ->
             hooks.on_session_pin_toggle session_id;
             loop ()
         | Session_all_projects all_projects ->
             hooks.on_session_all_projects all_projects;
             loop ()
         | Secret_submit (name, value) ->
             (match hooks.on_secret_submit name value with
              | Ok () ->
                  state :=
                    Tui_app.set_toast !state
                      (Some (name ^ " is now set"))
              | Error message ->
                  state := Tui_app.set_toast !state (Some message));
             loop ()
         | Secret_remove name ->
             (match hooks.on_secret_remove name with
              | Ok () ->
                  state :=
                    Tui_app.set_toast !state (Some (name ^ " removed"))
              | Error message ->
                  state := Tui_app.set_toast !state (Some message));
             loop ()
         | Open_selected target ->
             (match hooks.on_open_selected target with
              | Some session ->
                  state := Tui_app.switch_session !state session
              | None -> ());
             loop ()
         | Open_new_worktree (project_id, name) ->
             (match hooks.on_open_new_worktree project_id name with
              | Ok session ->
                  state := Tui_app.switch_session !state session
              | Error message ->
                  state :=
                    Tui_app.show_toast !state
                      (Tui_screens.toast_make
                         ~title:
                           Tui_screens.open_creating_worktree_failed_title
                         ~variant:Tui_screens.Toast_error message));
             loop ()
         | Experiment_changed (id, next) ->
             hooks.on_experiment_changed id next;
             loop ()
         | Stash_selected stash_id ->
             (match hooks.on_stash_selected stash_id with
              | Some text ->
                  state :=
                    {
                      !state with
                      input =
                        {
                          (Tui_input.create ~width:!state.input.width ()) with
                          text;
                          cursor = String.length text;
                        };
                    }
              | None -> ());
             loop ()
         | Stash_delete stash_id ->
             hooks.on_stash_delete stash_id;
             loop ()
         | Update_action action ->
             hooks.on_update_action action;
             loop ()
         | Workspace_delete directory ->
             hooks.on_workspace_delete directory;
             (match hooks.on_refresh_data () with
              | Some data -> state := refresh_data !state data
              | None -> ());
             state :=
               {
                 !state with
                 Tui_app.workspace_removing = None;
                 workspace_to_delete = None;
               };
             state := Tui_app.open_dialog !state Tui_app.Workspaces;
             loop ()
         | Workspace_refresh ->
             hooks.on_workspace_refresh ();
             (match hooks.on_refresh_data () with
              | Some data -> state := refresh_data !state data
              | None -> ());
             state := Tui_app.open_dialog !state Tui_app.Workspaces;
             loop ()
         | Workspace_selected selection ->
             (match hooks.on_workspace_move !state `Select selection with
              | Ok session ->
                  state :=
                    Tui_app.switch_session
                      { !state with Tui_app.workspace_recovery = false }
                      session
              | Error message ->
                  let title =
                    match selection with
                    | Worktree.New _ -> "Creating workspace failed"
                    | Worktree.Directory _ -> "Failed to move session"
                  in
                  state :=
                    Tui_app.show_toast !state
                      (Tui_screens.toast_make ~title
                         ~variant:Tui_screens.Toast_error message));
             loop ()
         | Workspace_move directory ->
             (match
                hooks.on_workspace_move !state `Move
                  (Worktree.Directory
                     { directory; subdirectory = false })
              with
              | Ok session ->
                  state :=
                    Tui_app.switch_session
                      { !state with Tui_app.workspace_recovery = false }
                      session
              | Error message ->
                  state :=
                    Tui_app.show_toast !state
                      (Tui_screens.toast_make
                         ~title:"Failed to move session"
                         ~variant:Tui_screens.Toast_error message));
             loop ()
         | Onboarding_dismiss ->
             Tui_sidebar.dismiss_onboarding ();
             loop ()
         | Sidebar_mcp_open_changed open_ ->
             Tui_sidebar.save_mcp_open open_;
             loop ()
         | Sidebar_todo_open_changed open_ ->
             Tui_sidebar.save_todo_open open_;
             loop ()
         | Plugin_panel_close ->
             hooks.on_plugin_panel_close ();
             loop ()
         | Workspace_new | Error_back | Toast_action _ -> loop ()
         | Shell_copy (_, text) | Error_copy text ->
             ignore (Tui_effects.copy_to_clipboard text);
             loop ()
         | Open_url url | Go_connect_open url ->
             ignore (Tui_effects.open_url url);
             loop ()
         | Go_upsell_action "subscribe" ->
             ignore (Tui_effects.open_url Tui_screens.go_url);
             loop ()
         | Go_connect_copy text | Btw_copy text | Copy_selection text
         | Export_result_copy text | Execute_copy (_, text) ->
             ignore (Tui_effects.copy_to_clipboard text);
             loop ()
         | Paste_clipboard ->
             (* ctrl+v prompt.paste: bounded clipboard read, image
                chip or text paste; never blocks past the timeout *)
             (match Prompt_attach.read_clipboard () with
              | Some content ->
                  let next, _ = Tui_app.apply_clipboard !state content in
                  state := next
              | None -> ());
             loop ()
         | Go_upsell_action "don't show again" ->
             (try
                let path =
                  Filename.concat
                    (try Sys.getenv "HOME" with Not_found -> ".")
                    ".local/state/opencode/go-upsell.json"
                in
                ignore
                  (Sys.command
                     ("mkdir -p " ^ Filename.quote (Filename.dirname path)));
                let oc = open_out path in
                output_string oc
                  (Json.to_string
                     (Tui_screens.go_upsell_store_to_json
                        {
                          Tui_screens.last_seen_at =
                            Some (Unix.gettimeofday () *. 1000.);
                          dont_show = true;
                        }));
                close_out oc
              with _ -> ());
             loop ()
         | Export_confirm (options, action) ->
             (* routes/session session.export: markdown is
                formatSessionTranscript(thinking, tools), json is
                the export payload (sanitize option); copy writes
                the clipboard, export writes
                session-<uuid>.<md|json> under temp/project and
                shows DialogExportResult *)
             let session = (Tui_app.tui !state).Tui.session in
             (try
                let content =
                  match options.Tui_screens.export_format with
                  | Tui_screens.Export_markdown ->
                      Session_cmd.format_session_transcript
                        ~thinking:options.export_thinking
                        ~tools:options.export_tools session
                        (Session.history session)
                  | Tui_screens.Export_json ->
                      Session_cmd.export
                        {
                          Session_cmd.session;
                          project_id = session.Session.projectID;
                          directory;
                        }
                        ~sanitize:options.export_sanitize ()
                in
                if action = "copy" then begin
                  ignore (Tui_effects.copy_to_clipboard content);
                  state :=
                    Tui_app.show_toast !state
                      (Tui_screens.toast_make
                         ~variant:Tui_screens.Toast_success
                         "Copied to clipboard")
                end
                else begin
                  let dir =
                    match options.export_location with
                    | Tui_screens.Export_temp -> Filename.get_temp_dir_name ()
                    | Tui_screens.Export_project -> directory
                  in
                  let ext =
                    match options.export_format with
                    | Tui_screens.Export_markdown -> "md"
                    | Tui_screens.Export_json -> "json"
                  in
                  let path =
                    Filename.concat dir
                      (Printf.sprintf "session-%s.%s"
                         (Service.random_uuid ()) ext)
                  in
                  let oc = open_out_bin path in
                  output_string oc content;
                  close_out oc;
                  state := Tui_app.open_export_result !state path
                end
              with _ ->
                state :=
                  Tui_app.show_toast !state
                    (Tui_screens.toast_make
                       ~variant:Tui_screens.Toast_error
                       "Failed to export session"));
             loop ()
         | Goal_command text -> (
             (* GoalDialog pause/resume/clear via session.command;
                failure toast Failed to update the goal *)
             (match !Tui_app.goal_command_hook with
              | Some hook -> (
                  match
                    hook
                      ~session_id:
                        (Session.id (Tui_app.tui !state).Tui.session)
                      ~text ~files:[] ~mentions:[] ~delivery:`Steer
                  with
                  | Ok _ -> ()
                  | Error message ->
                      state :=
                        Tui_app.show_toast !state
                          (Tui_screens.toast_make
                             ~title:"Failed to update the goal"
                             ~variant:Tui_screens.Toast_error message))
              | None -> ());
             (match hooks.on_refresh_data () with
              | Some data -> state := refresh_data !state data
              | None -> ());
             draw ~force:true ();
             loop ())
         | Go_upsell_action _ | Go_connect_cancel
         | Alert_confirm | Export_result_close
         | Workspace_changes_choice _ | Workspace_changes_cancel ->
             loop ()
         | Error_investigate prompt ->
             state :=
               {
                 !state with
                 input =
                   {
                     (Tui_input.create ~width:!state.input.width ()) with
                     text = prompt;
                     cursor = String.length prompt;
                   };
               };
             loop ()
         | Open_editor text ->
             let result =
               Tui_input.open_editor ~cwd:directory ~suspend:suspend_term
                 ~resume:resume_term text
             in
             (match result with
              | Ok content ->
                  state :=
                    {
                      !state with
                      input =
                        Tui_input.apply_editor_result !state.input content;
                    }
              | Error _ -> ());
             loop ()
       in
       loop ()
     with
     | Exit_loop -> ()
     | e ->
         cleanup ();
         raise e);
    cleanup ();
    0
  end
