(* Server list-endpoint seeding, 1:1 semantic replica of opencode.
   The protocol list routes delegate to core services
   (packages/server/src/handlers/{command,reference,skill,form,mcp,
   plugin,shell,pty,worktree,permission,integration,flag}.ts); this
   module encodes the real location data those services hold --
   config commands/references/policies, discovered skills, MCP
   server statuses, plugin inventory, integrations with their
   connections, git worktrees -- into the schema Info shapes
   (packages/schema/src/{command,reference,skill,form,mcp,plugin,
   shell,pty,worktree,permission-saved,integration}.ts) and seeds
   Server_gap's collections, so serve answers with real data
   instead of empty lists. Flag resolution mirrors
   core/src/flag/resolve.ts over schema/config/flag.ts; policy
   statements mirror schema/config/policy.ts (including the legacy
   integration.use prefix conversion). No name, field or wording
   is invented here. *)

let str value = Json.String value
let obj fields = Json.Object fields

let opt_field name = function
  | Some value -> [ (name, value) ]
  | None -> []

let opt_string name value =
  opt_field name (Option.map str value)

(* --- command.list (Command.Info; plugin/command.ts builtins,
   config/plugin/command.ts config commands) --- *)

let builtin_commands =
  [
    ("init", Some "guided AGENTS.md setup");
    ( "review",
      Some "review changes [commit|branch|pr], defaults to uncommitted" );
    ("goal", Some "keep working until an objective is met [pause|resume|clear]");
    ( "automation",
      Some
        "create an automation, or list, pause, resume and delete \
         this project's automations" );
  ]

let command_info name description =
  obj (("name", str name) :: opt_string "description" description)

(* config/plugin/command.ts loadDirectory: {command,commands}/**/*.md
   under each config directory, sorted, name is the relative path
   minus the command(s)/ prefix and .md suffix; frontmatter decodes
   as ConfigCommand.Info with template = trimmed body, invalid
   files are skipped. Document commands and directory commands
   interleave in entry order. *)
type markdown_command = {
  name : string;
  description : string option;
  template : string;
  agent : string option;
  model : string option;
  subagent : bool option;
  info : Json.t;
}

let join_legacy_variant fields =
  match (List.assoc_opt "model" fields, List.assoc_opt "variant" fields) with
  | Some (Json.String model), Some (Json.String variant)
    when not (String.contains model '#')
         && variant <> "" && not (String.contains variant '#') ->
      List.map
        (fun (key, value) ->
          if key = "model" then (key, Json.String (model ^ "#" ^ variant))
          else (key, value))
        fields
  | _ -> fields

let decode_markdown_command ~name content =
  match Instructions.parse_markdown content with
  | None -> None
  | Some (frontmatter, body) ->
      let fields =
        frontmatter.Instructions.fields
        |> List.map (fun (key, value) -> (key, Instructions.yaml_to_json value))
        |> join_legacy_variant
      in
      let string_opt key =
        match List.assoc_opt key fields with
        | None -> Ok None
        | Some (Json.String text) -> Ok (Some text)
        | Some _ -> Error ()
      in
      let bool_opt key =
        match List.assoc_opt key fields with
        | None -> Ok None
        | Some (Json.Bool flag) -> Ok (Some flag)
        | Some _ -> Error ()
      in
      (match
         ( string_opt "description",
           string_opt "agent",
           string_opt "model",
           bool_opt "subagent",
           bool_opt "subtask" )
       with
      | Ok description, Ok agent, Ok model, Ok subagent, Ok subtask ->
          let template = String.trim body in
          let info =
            obj
              ((List.filter
                  (fun (key, _) -> key <> "template")
                  fields)
              @ [ ("template", str template) ])
          in
          Some
            {
              name;
              description;
              template;
              agent;
              model;
              subagent =
                (match subagent with Some _ -> subagent | None -> subtask);
              info;
            }
      | _ -> None)

let scan_markdown_commands directory =
  let rec walk dir relative acc =
    let entries =
      try Array.to_list (Sys.readdir dir) with Sys_error _ -> []
    in
    List.fold_left
      (fun acc entry ->
        let path = Filename.concat dir entry in
        let relative = if relative = "" then entry else relative ^ "/" ^ entry in
        let is_dir =
          try (Unix.stat path).Unix.st_kind = Unix.S_DIR with _ -> false
        in
        if is_dir then walk path relative acc
        else if Filename.check_suffix entry ".md" then (relative, path) :: acc
        else acc)
      acc entries
  in
  [ "command"; "commands" ]
  |> List.concat_map (fun source ->
         walk (Filename.concat directory source) source [])
  |> List.sort (fun (_, a) (_, b) -> String.compare a b)
  |> List.filter_map (fun (relative, path) ->
         let content =
           try
             let channel = open_in_bin path in
             let text = really_input_string channel (in_channel_length channel) in
             close_in channel;
             Some text
           with Sys_error _ -> None
         in
         Option.bind content (fun content ->
             let name =
               relative
               |> (fun text ->
                    match String.index_opt text '/' with
                    | Some index ->
                        String.sub text (index + 1)
                          (String.length text - index - 1)
                    | None -> text)
               |> fun text ->
               if Filename.check_suffix text ".md" then
                 String.sub text 0 (String.length text - 3)
               else text
             in
             decode_markdown_command ~name content))

(* config/plugin/command.ts evaluateTemplate: $ARGUMENTS and $n
   placeholders (the last placeholder takes the remaining
   arguments), bare input appended when the template has no
   placeholder, !`command` shell interpolation through the
   injected runner. *)
let evaluate_template ~run_shell template input =
  let args = Mcp_wiring.parse_arguments input in
  let length = String.length template in
  let placeholder_at index =
    if index + 1 < length && template.[index] = '$' then
      if
        index + 10 <= length
        && String.sub template (index + 1) 9 = "ARGUMENTS"
      then Some (`Arguments, index + 10)
      else if template.[index + 1] >= '1' && template.[index + 1] <= '9' then
        let rec digits j =
          if j < length && template.[j] >= '0' && template.[j] <= '9' then
            digits (j + 1)
          else j
        in
        let stop = digits (index + 1) in
        Some
          ( `Position
              (int_of_string (String.sub template (index + 1) (stop - index - 1))),
            stop )
      else None
    else None
  in
  let positions = ref [] in
  let rec collect index =
    if index < length then
      match placeholder_at index with
      | Some (`Position position, stop) ->
          positions := position :: !positions;
          collect stop
      | Some (`Arguments, stop) -> collect stop
      | None -> collect (index + 1)
  in
  collect 0;
  let last = List.fold_left max 0 !positions in
  let has_arguments =
    let rec find index =
      index + 10 <= length
      && (String.sub template index 10 = "$ARGUMENTS" || find (index + 1))
    in
    find 0
  in
  let buffer = Buffer.create length in
  let rec substitute index =
    if index < length then
      match placeholder_at index with
      | Some (`Arguments, stop) ->
          Buffer.add_string buffer input;
          substitute stop
      | Some (`Position position, stop) ->
          let arg_index = position - 1 in
          if arg_index < List.length args then
            Buffer.add_string buffer
              (if position = last then
                 args
                 |> List.filteri (fun i _ -> i >= arg_index)
                 |> String.concat " "
               else List.nth args arg_index);
          substitute stop
      | None ->
          Buffer.add_char buffer template.[index];
          substitute (index + 1)
  in
  substitute 0;
  let with_arguments = Buffer.contents buffer in
  let text =
    if !positions = [] && not has_arguments && String.trim input <> "" then
      String.trim (with_arguments ^ "\n\n" ^ input)
    else String.trim with_arguments
  in
  (* shellRegex !`([^`]+)` *)
  let rec shell_matches index acc =
    if index + 2 < String.length text && text.[index] = '!'
       && text.[index + 1] = '`'
    then
      match String.index_from_opt text (index + 2) '`' with
      | Some stop when stop > index + 2 ->
          shell_matches (stop + 1)
            ((index, stop, String.sub text (index + 2) (stop - index - 2))
             :: acc)
      | _ -> shell_matches (index + 1) acc
    else if index < String.length text then shell_matches (index + 1) acc
    else List.rev acc
  in
  match shell_matches 0 [] with
  | [] -> Ok text
  | matches ->
      let rec run_all acc = function
        | [] -> Ok (List.rev acc)
        | (_, _, source) :: rest -> (
            match run_shell source with
            | Ok output -> run_all (output :: acc) rest
            | Error message ->
                Error
                  (Printf.sprintf "Shell interpolation failed for %s: %s"
                     (Json.to_string (Json.String source))
                     message))
      in
      (match run_all [] matches with
       | Error _ as error -> error
       | Ok outputs ->
           let buffer = Buffer.create (String.length text) in
           let cursor = ref 0 in
           List.iter2
             (fun (start, stop, _) output ->
               Buffer.add_substring buffer text !cursor (start - !cursor);
               Buffer.add_string buffer output;
               cursor := stop + 1)
             matches outputs;
           Buffer.add_substring buffer text !cursor
             (String.length text - !cursor);
           Ok (Buffer.contents buffer))

(* command.list order: builtins and MCP prompt commands from
   plugin/command.ts, then config documents and markdown
   directories in entry order (config/plugin/command.ts).
   Editor.add replaces by name, keeping first insertion order. *)
let commands_with ?(plugin_commands = []) ~entries ~mcp_prompts (config : Config.t) =
  let configured_of info =
    Option.value info.Config.commands ~default:[]
    |> List.map (fun (name, info) ->
           let description =
             match Json.find "description" info with
             | Some (Json.String text) -> Some text
             | _ -> None
           in
           (name, description))
  in
  let from_entries =
    List.concat_map
      (function
        | Config_load.Document { info; _ } -> configured_of info
        | Config_load.Integration { info; _ } -> configured_of info
        | Config_load.Wellknown { info; _ } -> configured_of info
        | Config_load.Directory directory ->
            scan_markdown_commands directory
            |> List.map (fun command -> (command.name, command.description)))
      entries
  in
  (* The merged config carries the documents' commands; entry order
     then decides markdown vs document precedence. *)
  let configured = configured_of config @ from_entries in
  let mcp_commands =
    List.map
      (fun (prompt : Mcp.prompt) ->
        (Mcp_wiring.prompt_command_name prompt, prompt.description))
      mcp_prompts
  in
  let merged =
    List.fold_left
      (fun acc (name, description) ->
        if List.mem_assoc name acc then
          List.map
            (fun (key, value) ->
              if key = name then (key, description) else (key, value))
            acc
        else acc @ [ (name, description) ])
      ((if Plugin.builtin_enabled_of_config config "opencode.goal" then
          builtin_commands
        else
          List.filter (fun (name, _) -> name <> "goal") builtin_commands)
      @ mcp_commands)
      (configured @ plugin_commands)
  in
  List.map (fun (name, description) -> command_info name description) merged

let commands config = commands_with ~entries:[] ~mcp_prompts:[] config

(* --- reference.list (Reference.Info; config/plugin/reference.ts) --- *)

let valid_alias name =
  name <> ""
  && not
       (String.exists
          (fun c -> c = '/' || c = '\\' || c = ' ' || c = '\t' || c = '`'
                    || c = ',')
          name)

let is_local_entry = function
  | Json.String value ->
      value <> ""
      && (value.[0] = '.' || value.[0] = '/' || value.[0] = '~')
  | Json.Object fields -> List.mem_assoc "path" fields
  | _ -> false

let local_path ~directory ~home value =
  if String.length value >= 2 && String.sub value 0 2 = "~/" then
    Filename.concat home (String.sub value 2 (String.length value - 2))
  else if Filename.is_relative value then
    let joined = Filename.concat directory value in
    (* path.resolve normalization for ./ segments *)
    let parts = String.split_on_char '/' joined in
    let normalized =
      List.fold_left
        (fun acc part ->
          match part with
          | "" | "." -> acc
          | ".." -> ( match acc with _ :: rest -> rest | [] -> [])
          | _ -> part :: acc)
        [] parts
      |> List.rev
    in
    "/" ^ String.concat "/" normalized
  else value

(* Repository.cachePath: <repos>/<host>/<owner>/<repo>[@branch];
   non-remote repositories are dropped from the list. *)
let repository_cache_path ~repos repository branch =
  match Repository.parse repository with
  | Some reference when Repository.is_remote reference ->
      Some (Repository.cache_path repos reference ?branch ())
  | _ -> None

let references ~directory ~home ~repos entries =
  (* Well-known documents are documents without a path
     (config/plugin/reference.ts): base is the location. *)
  let entries =
    List.map
      (function
        | Config_load.Wellknown { info; _ } ->
            Config_load.Document { path = None; info }
        | entry -> entry)
      entries
  in
  List.concat_map
    (fun entry ->
      match entry with
      | Config_load.Directory _ -> []
      | Config_load.Integration _ -> []
      | Config_load.Wellknown _ -> []
      | Config_load.Document { path; info } -> (
          let base =
            match path with
            | Some path -> Filename.dirname path
            | None -> directory
          in
          match List.assoc_opt "references" info.Config.extra with
          | Some (Json.Object fields) ->
              List.filter_map
                (fun (name, value) ->
                  if not (valid_alias name) then None
                  else
                    let description =
                      match Json.find "description" value with
                      | Some (Json.String text) -> Some text
                      | _ -> None
                    in
                    let hidden =
                      match Json.find "hidden" value with
                      | Some (Json.Bool flag) -> Some flag
                      | _ -> None
                    in
                    let common =
                      opt_string "description" description
                      @ opt_field "hidden"
                          (Option.map (fun flag -> Json.Bool flag) hidden)
                    in
                    if is_local_entry value then
                      let raw =
                        match value with
                        | Json.String text -> text
                        | _ -> (
                            match Json.find "path" value with
                            | Some (Json.String text) -> text
                            | _ -> "")
                      in
                      let resolved = local_path ~directory:base ~home raw in
                      Some
                        (obj
                           ([ ("name", str name); ("path", str resolved) ]
                           @ common
                           @ [
                               ( "source",
                                 obj
                                   ([ ("type", str "local");
                                      ("path", str resolved) ]
                                   @ common) );
                             ]))
                    else
                      let repository =
                        match value with
                        | Json.String text -> text
                        | _ -> (
                            match Json.find "repository" value with
                            | Some (Json.String text) -> text
                            | _ -> "")
                      in
                      let branch =
                        match Json.find "branch" value with
                        | Some (Json.String text) -> Some text
                        | _ -> None
                      in
                      match
                        repository_cache_path ~repos repository branch
                      with
                      | None -> None
                      | Some cache ->
                          Some
                            (obj
                               ([ ("name", str name); ("path", str cache) ]
                               @ common
                               @ [
                                   ( "source",
                                     obj
                                       ([ ("type", str "git");
                                          ("repository", str repository) ]
                                       @ opt_string "branch" branch
                                       @ common) );
                                 ])))
                fields
          | _ -> []))
    entries
  (* Editor.add replaces by name, keeping first insertion order. *)
  |> List.fold_left
       (fun acc item ->
         let name =
           match Json.find "name" item with
           | Some (Json.String text) -> text
           | _ -> ""
         in
         if
           List.exists
             (fun other -> Json.find "name" other = Some (Json.String name))
             acc
         then
           List.map
             (fun other ->
               if Json.find "name" other = Some (Json.String name) then item
               else other)
             acc
         else acc @ [ item ])
       []

(* --- skill.list (Skill.Info) --- *)

let skill_info (skill : Instructions.skill) =
  obj
    ([ ("id", str skill.id); ("name", str skill.name) ]
    @ opt_string "description" skill.description
    @ opt_field "autoinvoke"
        (Option.map (fun flag -> Json.Bool flag) skill.autoinvoke)
    @ [ ("path", str skill.path); ("content", str skill.content) ])

let skills list = List.map skill_info list

(* --- mcp.list (Mcp.Server; sorted by name) --- *)

let mcp_status = function
  | Mcp.Connected -> obj [ ("status", str "connected") ]
  | Mcp.Pending -> obj [ ("status", str "pending") ]
  | Mcp.Disabled -> obj [ ("status", str "disabled") ]
  | Mcp.Failed error ->
      obj [ ("status", str "failed"); ("error", str error) ]
  | Mcp.Needs_auth error ->
      obj [ ("status", str "needs_auth"); ("error", str error) ]

let mcp_servers statuses =
  statuses
  |> List.sort
       (fun ((a : Mcp.server_status), _) ((b : Mcp.server_status), _) ->
         String.compare a.name b.name)
  |> List.map (fun ((server : Mcp.server_status), integration_id) ->
         obj
           ([ ("name", str server.name);
              ("status", mcp_status server.status) ]
           @ opt_string "title" server.title
           @ opt_string "integrationID" integration_id))

(* --- plugin.list (Plugin.Info) --- *)

let plugins infos = List.map Plugin.info_to_json infos

(* --- integration.list (Integration.Info) --- *)

let form_field_json (field : Auth_login.form_field) =
  obj
    ([ ("key", str field.key) ]
    @ opt_string "title" field.title
    @ opt_string "description" field.description
    @ (if field.required then [ ("required", Json.Bool true) ] else [])
    @ (if field.hidden then [ ("hidden", Json.Bool true) ] else [])
    @ (match field.when_ with
       | [] -> []
       | conditions ->
           [
             ( "when",
               Json.Array
                 (List.map
                    (fun (key, op, value) ->
                      obj
                        [ ("key", str key); ("op", str op);
                          ("value", value) ])
                    conditions) );
           ])
    @ [ ("type", str field.field_type) ]
    @ opt_string "format" field.format
    @ opt_field "minLength"
        (Option.map
           (fun n -> Json.Number (string_of_int n))
           field.min_length)
    @ opt_field "maxLength"
        (Option.map
           (fun n -> Json.Number (string_of_int n))
           field.max_length)
    @ opt_string "pattern" field.pattern
    @ opt_field "minimum"
        (Option.map
           (fun n -> Json.Number (string_of_float n))
           field.minimum)
    @ opt_field "maximum"
        (Option.map
           (fun n -> Json.Number (string_of_float n))
           field.maximum)
    @ opt_field "minItems"
        (Option.map (fun n -> Json.Number (string_of_int n)) field.min_items)
    @ opt_field "maxItems"
        (Option.map (fun n -> Json.Number (string_of_int n)) field.max_items)
    @ opt_string "placeholder" field.placeholder
    @ opt_field "default" field.default
    @ (match field.options with
       | [] when field.custom -> [ ("options", Json.Array []) ]
       | [] -> []
       | options ->
           [
             ( "options",
               Json.Array
                 (List.map
                    (fun (value, label) ->
                      obj
                        ([ ("value", str value); ("label", str label) ]
                        @ opt_string "description"
                            (List.assoc_opt value
                               field.option_descriptions)))
                    options) );
           ])
    @ (if field.custom then [ ("custom", Json.Bool true) ] else [])
    @ opt_string "url" field.url)

let form_json = function
  | None -> []
  | Some fields ->
      [ ("form", Json.Array (List.map form_field_json fields)) ]

let method_json = function
  | Auth_login.Key_method { label; form } ->
      obj ([ ("type", str "key") ] @ opt_string "label" label @ form_json form)
  | Auth_login.OAuth_method { id; label; form } ->
      obj
        ([ ("id", str id); ("type", str "oauth"); ("label", str label) ]
        @ form_json form)
  | Auth_login.Command_method { id; label; command } ->
      obj
        [
          ("id", str id);
          ("type", str "command");
          ("label", str label);
          ("command", Json.Array (List.map str command));
        ]
  | Auth_login.External_method { id; label; form } ->
      obj
        ([ ("id", str id); ("type", str "external"); ("label", str label) ]
        @ form_json form)
  | Auth_login.Env_method { names } ->
      obj
        [ ("type", str "env"); ("names", Json.Array (List.map str names)) ]

let connection_status_json (status : Auth_models.status) =
  obj
    ([ ("status", str "needs_auth"); ("message", str status.message) ]
    @ opt_string "url" status.url)

let connection_json = function
  | Auth_models.Credential_connection
      { id; label; method_name; status; identity } ->
      obj
        ([ ("type", str "credential"); ("id", str id);
           ("label", str label); ("method", str method_name) ]
        @ opt_field "status" (Option.map connection_status_json status)
        @ (match identity with
           | Some identity ->
               [
                 ( "experimental",
                   obj [ ("identity", str identity) ] );
               ]
           | None -> []))
  | Auth_models.Env_connection { name; status } ->
      obj
        ([ ("type", str "env"); ("name", str name) ]
        @ opt_field "status" (Option.map connection_status_json status))

let integration_info (item : Auth_login.integration) =
  obj
    ([ ("id", str item.id); ("name", str item.name) ]
    @ (match item.metadata_source with
       | Some source ->
           [ ("metadata", obj [ ("source", str source) ]) ]
       | None -> [])
    @ [
        ("methods", Json.Array (List.map method_json item.methods));
        ( "connections",
          Json.Array (List.map connection_json item.connections) );
      ]
    @ (match item.experimental_status with
       | Some status ->
           [
             ( "experimental",
               obj [ ("status", connection_status_json status) ] );
           ]
       | None -> []))

let integrations list = List.map integration_info list

(* --- worktree.list (Worktree.Directory; git worktree list) --- *)

let git_worktrees directory =
  let command =
    Printf.sprintf "git -C %s worktree list --porcelain 2>/dev/null"
      (Filename.quote directory)
  in
  try
    let channel = Unix.open_process_in command in
    let lines = ref [] in
    (try
       while true do
         lines := input_line channel :: !lines
       done
     with End_of_file -> ());
    ignore (Unix.close_process_in channel);
    List.rev !lines
    |> List.filter_map (fun line ->
           let prefix = "worktree " in
           if
             String.length line > String.length prefix
             && String.sub line 0 (String.length prefix) = prefix
           then
             Some
               (obj
                  [
                    ( "directory",
                      str
                        (String.sub line (String.length prefix)
                           (String.length line - String.length prefix)) );
                  ])
           else None)
  with Unix.Unix_error _ -> []

(* --- permission.saved.list (PermissionSaved.Info) --- *)

let permission_saved ~project_id saved =
  List.mapi
    (fun index (action, resource) ->
      obj
        [
          ("id", str (Printf.sprintf "psv_%d" (index + 1)));
          ("projectID", str project_id);
          ("action", str action);
          ("resource", str resource);
          ( "time",
            obj
              [ ("created", Json.Number "0"); ("updated", Json.Number "0") ]
          );
        ])
    saved

(* --- config policy (ConfigPolicy.Info) --- *)

let policy_actions =
  [
    "provider.use";
    "tool.use";
    "experimental.tool.auto";
    "experimental.permission.save";
    "experimental.server.pair";
    "integration.connect";
    "integration.use";
    "mcp.use";
    "skill.use";
    "plugin.use";
    "websearch.use";
  ]

let normalize_policy ?message value =
  match
    ( Json.find "action" value,
      Json.find "resource" value,
      Json.find "effect" value )
  with
  | Some (Json.String action), Some (Json.String resource),
    Some (Json.String effect)
    when List.mem action policy_actions
         && (effect = "allow" || effect = "deny") ->
      let action, resource =
        if action = "integration.use" then
          match String.index_opt resource ':' with
          | Some i -> (
              let prefix = String.sub resource 0 i in
              let rest =
                String.sub resource (i + 1)
                  (String.length resource - i - 1)
              in
              match prefix with
              | "mcp" -> ("mcp.use", rest)
              | "skill" -> ("skill.use", rest)
              | "plugin" -> ("plugin.use", rest)
              | _ -> (action, resource))
          | None -> (action, resource)
        else (action, resource)
      in
      Some
        (obj
           ([
              ("action", str action);
              ("resource", str resource);
              ("effect", str effect);
            ]
           @
           match
             ( message,
               Option.bind (Json.find "message" value) Json.as_string )
           with
           | _, Some m -> [ ("message", str m) ]
           | Some m, None -> [ ("message", str m) ]
           | None, None -> []))
  | _ -> None

(* Policies evaluate earliest-loaded first (config.ts), so the
   seeded list keeps entry order; generated provider policies in
   config_load already live inside each document's policies. *)
let policies entries =
  List.concat_map
    (fun entry ->
      match entry with
      | Config_load.Directory _ -> []
      | Config_load.Integration { organization; info; _ } ->
          Option.value info.Config.policies ~default:[]
          |> List.filter_map
               (normalize_policy
                  ~message:
                    (Permission.policy_blocked_message
                       (match organization with
                        | Some _ as org -> org
                        | None -> Some "")))
      | Config_load.Document { info; _ } ->
          Option.value info.Config.policies ~default:[]
          |> List.filter_map normalize_policy
      | Config_load.Wellknown { info; _ } ->
          Option.value info.Config.policies ~default:[]
          |> List.filter_map normalize_policy)
    entries

(* --- experimental.flag.get (flag/resolve.ts) --- *)

let flag_registry =
  [
    "todo"; "media_blob"; "session_asset"; "artifacts"; "console_watches";
    "model_promotions"; "model_speeds"; "full_codemode"; "codemode_wait";
    "subagent_join"; "codemode_repl"; "codemode_shell_timeout";
    "codemode_agents"; "machines"; "home_memory"; "project_overlay";
    "opencode_api"; "idle_compaction"; "compaction_jobs"; "sqlite_fts";
    "portkey"; "bifrost"; "gateway_discovery"; "identity_status";
    "browser_stream_tunnel"; "rich_media"; "mcp_apps"; "no_project";
    "sidebar_multi_select"; "env_secrets";
  ]

(* v2.5.1 binary reports three UI flags; sidebar_multi_select /
   no_project joined the registry after that build. *)
let flag_ui = [ "full_codemode"; "mcp_apps"; "env_secrets" ]

let flag_opt_in_only =
  [ "todo"; "codemode_wait"; "env_secrets"; "model_speeds";
    "idle_compaction" ]

let flag_local_only = [ "opencode_api" ]

type flag_state = { enabled : bool; source : string }

let resolve_flags ?(getenv = Sys.getenv_opt) ~channel entries =
  let overrides = Option.value (getenv "OPENCODE_FLAGS") ~default:"" in
  let env =
    (* A Map in the original: a repeated key's last entry wins. *)
    String.split_on_char ',' overrides
    |> List.map (fun item ->
           let is_space c =
             c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\x0b'
             || c = '\x0c'
           in
           let len = String.length item in
           let start = ref 0 and stop = ref len in
           while !start < len && is_space item.[!start] do
             incr start
           done;
           while !stop > !start && is_space item.[!stop - 1] do
             decr stop
           done;
           String.sub item !start (!stop - !start))
    |> List.filter (fun item -> item <> "")
    |> List.map (fun item ->
           if item.[0] = '-' then
             (String.sub item 1 (String.length item - 1), false)
           else (item, true))
    |> List.rev
  in
  let all = List.assoc_opt "all" env = Some true in
  let experimental_of entry =
    match entry with
    | Config_load.Document { info; _ } ->
        List.assoc_opt "experimental" info.Config.extra
    | Config_load.Integration { info; _ } ->
        List.assoc_opt "experimental" info.Config.extra
    | Config_load.Wellknown { info; _ } ->
        List.assoc_opt "experimental" info.Config.extra
    | Config_load.Directory _ -> None
  in
  let last_experimental =
    List.fold_left
      (fun acc entry ->
        match experimental_of entry with
        | Some _ as value -> value
        | None -> acc)
      None entries
  in
  let all_flags =
    List.fold_left
      (fun acc entry ->
        match experimental_of entry with
        | Some experimental -> (
            match Json.find "all_flags" experimental with
            | Some (Json.Bool flag) -> flag
            | _ -> acc)
        | None -> acc)
      false entries
  in
  let on_by_default = channel = "local" || channel = "dev" in
  List.map
    (fun key ->
      let state =
        if List.mem key flag_local_only && not on_by_default then
          { enabled = false; source = "default" }
        else
          let opt_in_only = List.mem key flag_opt_in_only in
          let override =
            match List.assoc_opt key env with
            | Some _ as value -> value
            | None -> if all && not opt_in_only then Some true else None
          in
          let configured =
            let from_experimental =
              match last_experimental with
              | Some experimental -> (
                  match Json.find key experimental with
                  | Some (Json.Bool flag) -> Some flag
                  | _ -> None)
              | None -> None
            in
            match from_experimental with
            | Some _ as value -> value
            | None ->
                if all_flags && not opt_in_only then Some true else None
          in
          match override with
          | Some enabled -> { enabled; source = "env" }
          | None -> (
              match configured with
              | Some enabled -> { enabled; source = "config" }
              | None ->
                  { enabled = (not opt_in_only) && on_by_default;
                    source = "default" })
      in
      (key, state))
    flag_registry

let flag_ui_json states =
  obj
    (List.map
       (fun key ->
         ( key,
           Json.Bool
             (match List.assoc_opt key states with
              | Some state -> state.enabled
              | None -> false) ))
       flag_ui)

(* --- seeding --- *)

type input = {
  config : Config.t;
  entries : Config_load.entry list;
  directory : string;
  home : string;
  repos : string;
  project_id : string;
  channel : string;
  skills : Instructions.skill list;
  mcp_statuses : (Mcp.server_status * string option) list;
  plugin_infos : Plugin.info list;
  integrations : Auth_login.integration list;
  permission_saved : (string * string) list;
  permission_requests : Json.t list;
  forms : Json.t list;
  shells : Json.t list;
  ptys : Json.t list;
}

(* Evaluation order for Server_gap.policy_effect: earliest-loaded
   document first, last statement within a document first. *)
let policies_evaluation entries =
  List.concat_map
    (fun entry ->
      match entry with
      | Config_load.Directory _ -> []
      | Config_load.Integration { organization; info; _ } ->
          List.rev
            (Option.value info.Config.policies ~default:[]
            |> List.filter_map
                 (normalize_policy
                    ~message:
                      (Permission.policy_blocked_message
                         (match organization with
                          | Some _ as org -> org
                          | None -> Some ""))))
      | Config_load.Document { info; _ } ->
          List.rev
            (Option.value info.Config.policies ~default:[]
            |> List.filter_map normalize_policy)
      | Config_load.Wellknown { info; _ } ->
          List.rev
            (Option.value info.Config.policies ~default:[]
            |> List.filter_map normalize_policy))
    entries

let seed_with_mcp_prompts ?plugin_commands state input mcp_prompts =
  Server_gap.seed state "command"
    (commands_with ?plugin_commands ~entries:input.entries ~mcp_prompts
       input.config);
  Server_gap.seed state "reference"
    (references ~directory:input.directory ~home:input.home
       ~repos:input.repos input.entries);
  Server_gap.seed state "skill" (skills input.skills);
  Server_gap.seed state "form" input.forms;
  Server_gap.seed state "mcp" (mcp_servers input.mcp_statuses);
  Server_gap.seed state "plugin" (plugins input.plugin_infos);
  Server_gap.seed state "shell" input.shells;
  Server_gap.seed state "pty" input.ptys;
  state.Server_gap.project_id <- input.project_id;
  Server_gap.seed state "worktree" (git_worktrees input.directory);
  Server_gap.seed state "permission" input.permission_requests;
  Server_gap.seed state "permission_saved"
    (permission_saved ~project_id:input.project_id input.permission_saved);
  Server_gap.seed state "integration" (integrations input.integrations);
  Server_gap.set_policies state (policies_evaluation input.entries);
  (* state.flags carries the whole registry for flag_enabled
     gates (artifacts/machines/...) plus top-level automations
     (enabled by default, config/normalize.ts); the flag.get
     endpoint filters to the UI subset. *)
  Server_gap.set_flags state
    (obj
       (List.map
          (fun (key, flag_state) -> (key, Json.Bool flag_state.enabled))
          (resolve_flags ~channel:input.channel input.entries)
       @ [ ( "automations",
             Json.Bool
               (Option.value input.config.Config.automations
                  ~default:true) ) ]))

let seed state input = seed_with_mcp_prompts state input []

(* config.get: Config.Entry array (schema/config.ts Document /
   Directory), info carrying policies and experimental verbatim. *)
let entry_json = function
  | Config_load.Document { path; info } ->
      obj
        ([ ("type", str "document") ] @ opt_string "path" path
        @ [ ("info", Config.info_to_json info) ])
  | Config_load.Directory path ->
      obj [ ("type", str "directory"); ("path", str path) ]
  | Config_load.Integration { info; _ } ->
      (* Wire Entry schema strips organization (schema/config.ts). *)
      obj [ ("type", str "document"); ("info", Config.info_to_json info) ]
  | Config_load.Wellknown { info; _ } ->
      obj [ ("type", str "document"); ("info", Config.info_to_json info) ]

let entries_json entries = List.map entry_json entries
