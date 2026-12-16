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
  ]

let command_info name description =
  obj (("name", str name) :: opt_string "description" description)

let commands (config : Config.t) =
  let configured =
    Option.value config.commands ~default:[]
    |> List.map (fun (name, info) ->
           let description =
             match Json.find "description" info with
             | Some (Json.String text) -> Some text
             | _ -> None
           in
           (name, description))
  in
  (* Editor.add replaces by name, keeping first insertion order. *)
  let merged =
    List.fold_left
      (fun acc (name, description) ->
        if List.mem_assoc name acc then
          List.map
            (fun (key, value) ->
              if key = name then (key, description) else (key, value))
            acc
        else acc @ [ (name, description) ])
      builtin_commands configured
  in
  List.map (fun (name, description) -> command_info name description) merged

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
  let strip_suffix suffix text =
    let ls = String.length suffix and lt = String.length text in
    if lt > ls && String.sub text (lt - ls) ls = suffix then
      String.sub text 0 (lt - ls)
    else text
  in
  let path =
    let text = strip_suffix ".git" repository in
    match String.index_opt text ':' with
    | Some i
      when not (String.contains (String.sub text 0 i) '/')
           && not
                (i + 2 < String.length text
                && String.sub text (i + 1) 2 = "//") ->
        (* scp-like git@host:owner/repo *)
        let host_part = String.sub text 0 i in
        let host =
          match String.rindex_opt host_part '@' with
          | Some at ->
              String.sub host_part (at + 1)
                (String.length host_part - at - 1)
          | None -> host_part
        in
        host ^ "/"
        ^ String.sub text (i + 1) (String.length text - i - 1)
    | _ -> (
        match String.index_opt text '/' with
        | _ -> (
            let scheme_end =
              let rec find i =
                if i + 2 < String.length text
                   && String.sub text i 3 = "://"
                then Some (i + 3)
                else if i < String.length text then find (i + 1)
                else None
              in
              find 0
            in
            match scheme_end with
            | Some start ->
                let rest =
                  String.sub text start (String.length text - start)
                in
                let rest =
                  match String.rindex_opt rest '@' with
                  | Some at
                    when not
                           (String.contains
                              (String.sub rest 0 at) '/') ->
                      String.sub rest (at + 1)
                        (String.length rest - at - 1)
                  | _ -> rest
                in
                rest
            | None -> text))
  in
  if not (String.contains path '/') then None
  else
    Some
      (Filename.concat repos path
      ^ match branch with Some branch -> "@" ^ branch | None -> "")

let references ~directory ~home ~repos entries =
  List.concat_map
    (fun entry ->
      match entry with
      | Config_load.Directory _ -> []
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
    ([ ("key", str field.key); ("type", str field.field_type) ]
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
    @ (match field.options with
       | [] -> []
       | options ->
           [
             ( "options",
               Json.Array
                 (List.map
                    (fun (value, label) ->
                      obj [ ("value", str value); ("label", str label) ])
                    options) );
           ])
    @ (if field.custom then [ ("custom", Json.Bool true) ] else [])
    @ opt_field "default" field.default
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
        @ opt_string "identity" identity)
  | Auth_models.Env_connection { name; status } ->
      obj
        ([ ("type", str "env"); ("name", str name) ]
        @ opt_field "status" (Option.map connection_status_json status))

let integration_info (item : Auth_login.integration) =
  obj
    [
      ("id", str item.id);
      ("name", str item.name);
      ("methods", Json.Array (List.map method_json item.methods));
      ("connections", Json.Array (List.map connection_json item.connections));
    ]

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

let normalize_policy value =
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
           [
             ("action", str action);
             ("resource", str resource);
             ("effect", str effect);
           ])
  | _ -> None

(* Policies evaluate earliest-loaded first (config.ts), so the
   seeded list keeps entry order; generated provider policies in
   config_load already live inside each document's policies. *)
let policies entries =
  List.concat_map
    (fun entry ->
      match entry with
      | Config_load.Directory _ -> []
      | Config_load.Document { info; _ } ->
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

let flag_ui =
  [ "full_codemode"; "mcp_apps"; "env_secrets"; "sidebar_multi_select";
    "no_project" ]

let flag_opt_in_only =
  [ "todo"; "codemode_wait"; "env_secrets"; "model_speeds";
    "idle_compaction" ]

let flag_local_only = [ "opencode_api" ]

type flag_state = { enabled : bool; source : string }

let resolve_flags ?(getenv = Sys.getenv_opt) ~channel entries =
  let overrides = Option.value (getenv "OPENCODE_FLAGS") ~default:"" in
  let env =
    String.split_on_char ',' overrides
    |> List.map (fun item ->
           let item =
             let rec trim text =
               if text <> "" && (text.[0] = ' ' || text.[0] = '\t') then
                 trim (String.sub text 1 (String.length text - 1))
               else if
                 text <> ""
                 && (text.[String.length text - 1] = ' '
                    || text.[String.length text - 1] = '\t')
               then trim (String.sub text 0 (String.length text - 1))
               else text
             in
             trim item
           in
           item)
    |> List.filter (fun item -> item <> "")
    |> List.map (fun item ->
           if item.[0] = '-' then
             (String.sub item 1 (String.length item - 1), false)
           else (item, true))
  in
  let all = List.assoc_opt "all" env = Some true in
  let experimental_of entry =
    match entry with
    | Config_load.Document { info; _ } ->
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

let seed state input =
  Server_gap.seed state "command" (commands input.config);
  Server_gap.seed state "reference"
    (references ~directory:input.directory ~home:input.home
       ~repos:input.repos input.entries);
  Server_gap.seed state "skill" (skills input.skills);
  Server_gap.seed state "form" input.forms;
  Server_gap.seed state "mcp" (mcp_servers input.mcp_statuses);
  Server_gap.seed state "plugin" (plugins input.plugin_infos);
  Server_gap.seed state "shell" input.shells;
  Server_gap.seed state "pty" input.ptys;
  Server_gap.seed state "worktree" (git_worktrees input.directory);
  Server_gap.seed state "permission" input.permission_requests;
  Server_gap.seed state "permission_saved"
    (permission_saved ~project_id:input.project_id input.permission_saved);
  Server_gap.seed state "integration" (integrations input.integrations);
  Server_gap.set_policies state (policies input.entries);
  Server_gap.set_flags state
    (flag_ui_json (resolve_flags ~channel:input.channel input.entries))

(* config.get: Config.Entry array (schema/config.ts Document /
   Directory), info carrying policies and experimental verbatim. *)
let entry_json = function
  | Config_load.Document { path; info } ->
      obj
        ([ ("type", str "document");
           ( "info",
             obj
               (info.Config.extra
               @ (match info.model with
                  | Some ref ->
                      [
                        ( "model",
                          str
                            (ref.provider_id ^ "/" ^ ref.model_id
                            ^
                            match ref.variant with
                            | Some variant -> "#" ^ variant
                            | None -> "") );
                      ]
                  | None -> [])
               @ (match info.plugins with
                  | Some plugins -> [ ("plugins", Json.Array plugins) ]
                  | None -> [])
               @
               match info.policies with
               | Some policies ->
                   [ ("policies", Json.Array (List.filter_map normalize_policy policies)) ]
               | None -> []) ) ]
        @ opt_string "path" path)
  | Config_load.Directory path ->
      obj [ ("type", str "directory"); ("path", str path) ]

let entries_json entries = List.map entry_json entries
