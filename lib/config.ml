(* Config.Info decoding and merging, mirroring opencode:
   - schema: packages/schema/src/config.ts and config/*.ts
   - loading: packages/core/src/config.ts parses JSONC with trailing
     commas, normalizes (core/src/config/normalize.ts) and decodes
     with onExcessProperty "ignore": unknown fields are dropped,
     invalid fields are dropped with a diagnostic, and a document
     whose root is not an object is rejected.
   - entries are ordered lowest to highest priority; scalar fields
     take the latest defined value (Config.latest), permission /
     plugin / skill / instruction lists concatenate in order, and
     agents / providers maps overlay per key. *)

type diagnostic_kind = Conflict | Invalid | Removed | Unsupported

type diagnostic = {
  kind : diagnostic_kind;
  path : string list;
  message : string;
}

type permission_effect = Allow | Deny | Ask

type permission_rule = {
  action : string;
  resource : string;
  effect : permission_effect;
}

type agent = {
  model : Model_ref.t option;
  request : Json.t option;
  system : string option;
  description : string option;
  mode : string option;
  hidden : bool option;
  color : string option;
  steps : int option;
  disabled : bool option;
  permissions : permission_rule list option;
}

type provider = {
  canonical : string option;
  name : string option;
  env : string list option;
  package : string option;
  settings : Json.t option;
  headers : (string * string) list option;
  body : Json.t option;
  identity : string option;
  discovery : Json.t option;
  models : (string * Json.t) list option;
  compatibility : Json.t option;
}

(* schema/config/formatter.ts *)
type formatter_entry = {
  disabled : bool option;
  command : string list option;
  environment : (string * string) list option;
  extensions : string list option;
}

type formatter_config =
  | Formatter_bool of bool
  | Formatter_entries of (string * formatter_entry) list

type t = {
  schema : string option;
  shell : string option;
  model : Model_ref.t option;
  default_agent : string option;
  update : string option;
  share : string option;
  enterprise_url : string option;
  username : string option;
  timezone : string option;
  automations : bool option;
  permissions : permission_rule list option;
  policies : Json.t list option;
  agents : (string * agent) list option;
  snapshots : bool option;
  skills : string list option;
  commands : (string * Json.t) list option;
  instructions : string list option;
  plugins : Json.t list option;
  providers : (string * provider) list option;
  identities : (string * Json.t) list option;
  formatter : formatter_config option;
  (* Known top-level fields whose nested schema is owned by other
     modules (watcher, lsp, media, tool_output, mcp, compaction,
     references, websearch, worktree, warming, experimental) are
     preserved verbatim. *)
  extra : (string * Json.t) list;
}

let empty =
  {
    schema = None;
    shell = None;
    model = None;
    default_agent = None;
    update = None;
    share = None;
    enterprise_url = None;
    username = None;
    timezone = None;
    automations = None;
    permissions = None;
    policies = None;
    agents = None;
    snapshots = None;
    skills = None;
    commands = None;
    instructions = None;
    plugins = None;
    providers = None;
    identities = None;
    formatter = None;
    extra = [];
  }

let extra_fields =
  [
    "enterprise";
    "watcher";
    "formatter";
    "lsp";
    "media";
    "tool_output";
    "mcp";
    "compaction";
    "references";
    "websearch";
    "worktree";
    "warming";
    "experimental";
  ]

(* --- decoding helpers: invalid values drop with a diagnostic --- *)

let diagnostics = ref []

let diagnose kind path message =
  diagnostics := { kind; path; message } :: !diagnostics

let invalid path =
  diagnose Invalid path "skipped malformed recognized value";
  None

let decode_string path = function
  | Json.String s -> Some s
  | _ -> invalid path

let decode_bool path = function
  | Json.Bool b -> Some b
  | _ -> invalid path

let decode_literals path allowed = function
  | Json.String s when List.mem s allowed -> Some s
  | _ -> invalid path

let decode_string_list path = function
  | Json.Array items ->
      if
        List.for_all (function Json.String _ -> true | _ -> false) items
      then
        Some
          (List.filter_map
             (function Json.String s -> Some s | _ -> None)
             items)
      else invalid path
  | _ -> invalid path

let decode_model path = function
  | Json.String s -> (
      match Model_ref.parse s with
      | Ok ref -> Some ref
      | Error _ -> invalid path)
  | Json.Object _ as value -> (
      match
        ( Option.bind (Json.find "providerID" value) Json.as_string,
          Option.bind (Json.find "model" value) Json.as_string )
      with
      | Some provider_id, Some model_id
        when provider_id <> "" && model_id <> ""
             && (not (String.contains provider_id '/'))
             && (not (String.contains provider_id '#'))
             && not (String.contains model_id '#') -> (
          match Json.find "variant" value with
          | None -> Some (Model_ref.make ~provider_id ~model_id ())
          | Some (Json.String variant)
            when variant <> "" && not (String.contains variant '#') ->
              Some (Model_ref.make ~provider_id ~model_id ~variant ())
          | Some _ -> invalid path)
      | _ -> invalid path)
  | _ -> invalid path

let decode_permission_rule path = function
  | Json.Object _ as value -> (
      match
        ( Option.bind (Json.find "action" value) Json.as_string,
          Option.bind (Json.find "resource" value) Json.as_string,
          Option.bind (Json.find "effect" value) Json.as_string )
      with
      | Some action, Some resource, Some "allow" ->
          Some { action; resource; effect = Allow }
      | Some action, Some resource, Some "deny" ->
          Some { action; resource; effect = Deny }
      | Some action, Some resource, Some "ask" ->
          Some { action; resource; effect = Ask }
      | _ -> invalid path)
  | _ -> invalid path

let decode_permissions path = function
  | Json.Array items ->
      Some (List.filter_map (decode_permission_rule path) items)
  | _ -> invalid path

let valid_color s =
  String.length s = 7
  && s.[0] = '#'
  &&
  let rec go i =
    i >= 7
    ||
    (match s.[i] with
     | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> go (i + 1)
     | _ -> false)
  in
  go 1

let decode_agent path = function
  | Json.Object _ as value ->
      let before = List.length !diagnostics in
      let field name decode =
        match Json.find name value with
        | None -> None
        | Some raw -> decode (path @ [ name ]) raw
      in
      {
          model = field "model" decode_model;
          request = Json.find "request" value;
          system = field "system" decode_string;
          description = field "description" decode_string;
          mode =
            field "mode" (fun p v ->
                decode_literals p [ "subagent"; "primary"; "all" ] v);
          hidden = field "hidden" decode_bool;
          (* An unsupported color drops the color, not the agent. *)
          color =
            (match field "color" decode_string with
             | Some color when valid_color color -> Some color
             | _ -> None);
          steps =
            (match Json.find "steps" value with
             | None -> None
             | Some raw -> (
                 match Json.as_int raw with
                 | Some n when n > 0 -> Some n
                 | _ -> invalid (path @ [ "steps" ])));
          disabled = field "disabled" decode_bool;
          permissions = field "permissions" decode_permissions;
        }
      |> fun agent ->
      if List.length !diagnostics > before then None else Some agent
  | _ -> invalid path

let decode_provider path = function
  | Json.Object _ as value ->
      let before = List.length !diagnostics in
      let field name decode =
        match Json.find name value with
        | None -> None
        | Some raw -> decode (path @ [ name ]) raw
      in
      {
          canonical = field "canonical" decode_string;
          name = field "name" decode_string;
          env = field "env" decode_string_list;
          package = field "package" decode_string;
          settings = Json.find "settings" value;
          headers =
            (match Json.find "headers" value with
             | Some (Json.Object fields) ->
                 Some
                   (List.filter_map
                      (fun (key, raw) ->
                        match raw with
                        | Json.String s -> Some (key, s)
                        | _ -> None)
                      fields)
             | Some _ -> invalid (path @ [ "headers" ])
             | None -> None);
          body = Json.find "body" value;
          identity = field "identity" decode_string;
          discovery = Json.find "discovery" value;
          models =
            (match Json.find "models" value with
             | Some (Json.Object fields) -> Some fields
             | Some _ -> invalid (path @ [ "models" ])
             | None -> None);
          compatibility = Json.find "compatibility" value;
        }
      |> fun provider ->
      if List.length !diagnostics > before then None else Some provider
  | _ -> invalid path

let decode_formatter_entry path = function
  | Json.Object _ as value ->
      let before = List.length !diagnostics in
      let field name decode =
        match Json.find name value with
        | None -> None
        | Some raw -> decode (path @ [ name ]) raw
      in
      let entry =
        {
          disabled = field "disabled" decode_bool;
          command = field "command" decode_string_list;
          environment =
            (match Json.find "environment" value with
             | None -> None
             | Some (Json.Object fields)
               when List.for_all
                      (function _, Json.String _ -> true | _ -> false)
                      fields ->
                 Some
                   (List.filter_map
                      (fun (key, raw) ->
                        match raw with
                        | Json.String item -> Some (key, item)
                        | _ -> None)
                      fields)
             | Some _ -> invalid (path @ [ "environment" ]));
          extensions = field "extensions" decode_string_list;
        }
      in
      if List.length !diagnostics > before then None else Some entry
  | _ -> invalid path

let decode_formatter path = function
  | Json.Bool value -> Some (Formatter_bool value)
  | Json.Object fields ->
      let entries =
        List.filter_map
          (fun (name, raw) ->
            match decode_formatter_entry (path @ [ name ]) raw with
            | Some entry -> Some (name, entry)
            | None -> None)
          fields
      in
      (* normalizeSelection: an all-invalid non-empty map is omitted;
         an explicit empty map is kept. *)
      if fields <> [] && entries = [] then None
      else Some (Formatter_entries entries)
  | _ -> invalid path

let decode_map path decode = function
  | Json.Object fields ->
      Some
        (List.filter_map
           (fun (name, raw) ->
             match decode (path @ [ name ]) raw with
             | Some value -> Some (name, value)
             | None -> None)
           fields)
  | _ -> invalid path

let decode value =
  diagnostics := [];
  match value with
  | Json.Object fields ->
      let get name = List.assoc_opt name fields in
      let field name decode =
        match get name with
        | None -> None
        | Some raw -> decode [ name ] raw
      in
      let config =
        {
          schema = field "$schema" decode_string;
          shell = field "shell" decode_string;
          model = field "model" decode_model;
          default_agent = field "default_agent" decode_string;
          update =
            field "update" (fun p v ->
                decode_literals p [ "disable"; "notify"; "auto" ] v);
          share =
            field "share" (fun p v ->
                decode_literals p [ "manual"; "auto"; "disabled" ] v);
          enterprise_url =
            (match get "enterprise" with
             | Some (Json.Object _ as enterprise) ->
                 Option.bind (Json.find "url" enterprise) Json.as_string
             | Some _ -> invalid [ "enterprise" ]
             | None -> None);
          username = field "username" decode_string;
          timezone = field "timezone" decode_string;
          automations = field "automations" decode_bool;
          permissions = field "permissions" decode_permissions;
          policies =
            (match get "policies" with
             | Some (Json.Array items) -> Some items
             | Some _ -> invalid [ "policies" ]
             | None -> None);
          agents = field "agents" (fun _ raw -> decode_map [ "agents" ] decode_agent raw);
          snapshots = field "snapshots" decode_bool;
          skills = field "skills" decode_string_list;
          commands =
            (match get "commands" with
             | Some (Json.Object entries) -> Some entries
             | Some _ -> invalid [ "commands" ]
             | None -> None);
          instructions = field "instructions" decode_string_list;
          plugins =
            (match get "plugins" with
             | Some (Json.Array items) -> Some items
             | Some _ -> invalid [ "plugins" ]
             | None -> None);
          providers =
            field "providers" (fun _ raw -> decode_map [ "providers" ] decode_provider raw);
          identities =
            (match get "identities" with
             | Some (Json.Object entries) ->
                 Some entries
             | Some _ -> invalid [ "identities" ]
             | None -> None);
          formatter = field "formatter" decode_formatter;
          extra =
            List.filter (fun (name, _) -> List.mem name extra_fields) fields;
        }
      in
      Ok (config, List.rev !diagnostics)
  | _ ->
      Error
        [
          {
            kind = Invalid;
            path = [ "$" ];
            message = "rejected configuration because its root is not an object";
          };
        ]

(* {env:VAR} substitution, mirroring config/variable.ts: raw values
   first, JSON-escaped only when raw substitution breaks parsing.
   A missing variable substitutes the empty string. *)
let substitute_env ?(getenv = Sys.getenv_opt) text =
  let replace escape =
    let buf = Buffer.create (String.length text) in
    let len = String.length text in
    let rec loop i =
      if i >= len then Buffer.contents buf
      else if
        i + 5 <= len && String.sub text i 5 = "{env:"
      then
        match String.index_from_opt text i '}' with
        | Some close when close > i + 5 ->
            let name = String.sub text (i + 5) (close - i - 5) in
            let value = Option.value (getenv name) ~default:"" in
            let value =
              if escape then
                let printed = Json.to_string (Json.String value) in
                String.sub printed 1 (String.length printed - 2)
              else value
            in
            Buffer.add_string buf value;
            loop (close + 1)
        | Some _ | None ->
            Buffer.add_char buf text.[i];
            loop (i + 1)
      else begin
        Buffer.add_char buf text.[i];
        loop (i + 1)
      end
    in
    loop 0
  in
  if not (String.contains text '{') then text
  else
    let raw = replace false in
    match Json.parse raw with Ok _ -> raw | Error _ -> replace true

let parse_text ?getenv text =
  match Json.parse (substitute_env ?getenv text) with
  | Error error -> Error error
  | Ok value -> (
      match decode value with
      | Ok (config, found) -> Ok (config, found)
      | Error found ->
          Error
            {
              Json.message =
                (match found with
                 | first :: _ -> first.message
                 | [] -> "rejected configuration");
              offset = 0;
              line = 1;
              column = 1;
            })

(* --- merging entries, lowest to highest priority --- *)

let latest pick entries =
  List.fold_left
    (fun acc entry -> match pick entry with Some _ as value -> value | None -> acc)
    None entries

let concat pick entries =
  let items = List.concat_map (fun entry -> Option.value (pick entry) ~default:[]) entries in
  if items = [] && List.for_all (fun entry -> pick entry = None) entries then None
  else Some items

(* JS object semantics: an overwritten key keeps its first-insertion
   position; new keys append. *)
let assoc_overlay merge acc (name, value) =
  match List.assoc_opt name acc with
  | Some existing ->
      List.map
        (fun (key, item) -> if key = name then (key, merge existing value) else (key, item))
        acc
  | None -> acc @ [ (name, value) ]

let overlay_map merge entries pick =
  let merged =
    List.fold_left
      (fun acc entry ->
        List.fold_left (assoc_overlay merge) acc
          (Option.value (pick entry) ~default:[]))
      [] entries
  in
  if merged = [] && List.for_all (fun entry -> pick entry = None) entries then None
  else Some merged

let prefer newer older = match newer with Some _ -> newer | None -> older

(* config/plugin/agent.ts applies documents in order: permissions
   push-append, request.headers/body Object.assign per key. *)
let merge_request older newer =
  match (older, newer) with
  | None, value | value, None -> value
  | Some (Json.Object a), Some (Json.Object b) ->
      let assign key =
        match (List.assoc_opt key a, List.assoc_opt key b) with
        | Some (Json.Object x), Some (Json.Object y) ->
            Some
              ( key,
                Json.Object
                  (List.fold_left (assoc_overlay (fun _ v -> v)) x y) )
        | _, Some v -> Some (key, v)
        | Some v, None -> Some (key, v)
        | None, None -> None
      in
      let keys =
        List.map fst a
        @ List.filter (fun k -> not (List.mem_assoc k a)) (List.map fst b)
      in
      Some (Json.Object (List.filter_map assign keys))
  | Some _, (Some _ as value) -> value

let merge_agent (older : agent) (newer : agent) =
  {
    model = prefer newer.model older.model;
    request = merge_request older.request newer.request;
    system = prefer newer.system older.system;
    description = prefer newer.description older.description;
    mode = prefer newer.mode older.mode;
    hidden = prefer newer.hidden older.hidden;
    color = prefer newer.color older.color;
    steps = prefer newer.steps older.steps;
    disabled = prefer newer.disabled older.disabled;
    permissions =
      (match (older.permissions, newer.permissions) with
       | None, value | value, None -> value
       | Some a, Some b -> Some (a @ b));
  }

let merge_provider (older : provider) (newer : provider) =
  {
    canonical = prefer newer.canonical older.canonical;
    name = prefer newer.name older.name;
    (* foldProvider joins env lists across documents. *)
    env =
      (match (older.env, newer.env) with
       | None, value | value, None -> value
       | Some a, Some b -> Some (a @ b));
    package = prefer newer.package older.package;
    settings = prefer newer.settings older.settings;
    headers =
      (match (older.headers, newer.headers) with
       | None, value | value, None -> value
       | Some a, Some b ->
           Some (List.fold_left (assoc_overlay (fun _ v -> v)) a b));
    body = prefer newer.body older.body;
    identity = prefer newer.identity older.identity;
    discovery = prefer newer.discovery older.discovery;
    models =
      (match (older.models, newer.models) with
       | None, value | value, None -> value
       | Some a, Some b ->
           Some (List.fold_left (assoc_overlay (fun _ v -> v)) a b));
    compatibility = prefer newer.compatibility older.compatibility;
  }

let merge_formatter_entry (older : formatter_entry)
    (newer : formatter_entry) =
  {
    disabled = prefer newer.disabled older.disabled;
    command = prefer newer.command older.command;
    environment =
      (match (older.environment, newer.environment) with
       | None, value | value, None -> value
       | Some older, Some newer ->
           Some
             (List.fold_left
                (fun acc (key, value) ->
                  if List.mem_assoc key acc then
                    List.map
                      (fun (name, item) ->
                        if name = key then (name, value) else (name, item))
                      acc
                  else acc @ [ (key, value) ])
                older newer));
    extensions = prefer newer.extensions older.extensions;
  }

(* config/plugin/formatter.ts resolve: documents apply lowest to
   highest; a boolean resets everything before it, an object merges
   each named formatter's supplied fields over earlier objects. *)
let resolve_formatter entries =
  List.fold_left
    (fun result entry ->
      match entry.formatter with
      | None -> result
      | Some (Formatter_bool _ as value) -> Some value
      | Some (Formatter_entries configured) ->
          let base =
            match result with
            | Some (Formatter_entries entries) -> entries
            | _ -> []
          in
          Some
            (Formatter_entries
               (List.fold_left
                  (fun acc (name, item) ->
                    match List.assoc_opt name acc with
                    | Some existing ->
                        List.map
                          (fun (key, value) ->
                            if key = name then
                              (key, merge_formatter_entry existing item)
                            else (key, value))
                          acc
                    | None -> acc @ [ (name, item) ])
                  base configured)))
    None entries

let merge entries =
  let instructions =
    match concat (fun c -> c.instructions) entries with
    | None -> None
    | Some items ->
        (* instruction plugin deduplicates through a Set, keeping order. *)
        Some
          (List.fold_left
             (fun acc item -> if List.mem item acc then acc else acc @ [ item ])
             [] items)
  in
  {
    schema = latest (fun c -> c.schema) entries;
    shell = latest (fun c -> c.shell) entries;
    model = latest (fun c -> c.model) entries;
    default_agent = latest (fun c -> c.default_agent) entries;
    update = latest (fun c -> c.update) entries;
    share = latest (fun c -> c.share) entries;
    enterprise_url = latest (fun c -> c.enterprise_url) entries;
    username = latest (fun c -> c.username) entries;
    timezone = latest (fun c -> c.timezone) entries;
    automations = latest (fun c -> c.automations) entries;
    permissions = concat (fun c -> c.permissions) entries;
    policies = concat (fun c -> c.policies) entries;
    agents = overlay_map merge_agent entries (fun c -> c.agents);
    snapshots = latest (fun c -> c.snapshots) entries;
    skills = concat (fun c -> c.skills) entries;
    commands =
      overlay_map (fun _ newer -> newer) entries (fun c -> c.commands);
    instructions;
    plugins = concat (fun c -> c.plugins) entries;
    providers = overlay_map merge_provider entries (fun c -> c.providers);
    (* Identity.configured: later document replaces same ID. *)
    identities =
      overlay_map (fun _ newer -> newer) entries (fun c -> c.identities);
    formatter = resolve_formatter entries;
    extra =
      List.fold_left
        (fun acc entry ->
          List.fold_left
            (fun acc (name, value) ->
              (name, value) :: List.remove_assoc name acc)
            acc entry.extra)
        [] entries
      |> List.rev;
  }


(* Config.Info encode in schema field order (schema/config.ts),
   for debug config / config.get entry documents. The model
   selection encodes in explicit {providerID, model, variant}
   form, as the original's Selection decode produces. *)
let selection_to_json (ref : Model_ref.t) =
  Json.Object
    ([ ("providerID", Json.String ref.provider_id);
       ("model", Json.String ref.model_id) ]
    @
    match ref.variant with
    | Some variant -> [ ("variant", Json.String variant) ]
    | None -> [])

let permission_rule_to_json rule =
  Json.Object
    [ ("action", Json.String rule.action);
      ("resource", Json.String rule.resource);
      ( "effect",
        Json.String
          (match rule.effect with
           | Allow -> "allow"
           | Deny -> "deny"
           | Ask -> "ask") ) ]

let info_to_json info =
  let opt name value = match value with Some v -> [ (name, v) ] | None -> [] in
  let opt_string name value =
    opt name (Option.map (fun v -> Json.String v) value)
  in
  let opt_bool name value = opt name (Option.map (fun v -> Json.Bool v) value) in
  let opt_strings name value =
    opt name
      (Option.map
         (fun items -> Json.Array (List.map (fun v -> Json.String v) items))
         value)
  in
  let extra name = List.assoc_opt name info.extra in
  let agent_to_json (agent : agent) =
    Json.Object
      (opt "model" (Option.map selection_to_json agent.model)
      @ opt "request" agent.request
      @ opt_string "system" agent.system
      @ opt_string "description" agent.description
      @ opt_string "mode" agent.mode
      @ opt_bool "hidden" agent.hidden
      @ opt_string "color" agent.color
      @ opt "steps"
          (Option.map (fun v -> Json.Number (string_of_int v)) agent.steps)
      @ opt_bool "disabled" agent.disabled
      @ opt "permissions"
          (Option.map
             (fun rules -> Json.Array (List.map permission_rule_to_json rules))
             agent.permissions))
  in
  let provider_to_json (provider : provider) =
    Json.Object
      (opt_string "canonical" provider.canonical
      @ opt_string "name" provider.name
      @ opt_strings "env" provider.env
      @ opt_string "package" provider.package
      @ opt "compatibility" provider.compatibility
      @ opt "settings" provider.settings
      @ opt "headers"
          (Option.map
             (fun fields ->
               Json.Object
                 (List.map (fun (k, v) -> (k, Json.String v)) fields))
             provider.headers)
      @ opt "body" provider.body
      @ opt_string "identity" provider.identity
      @ opt "discovery" provider.discovery
      @ opt "models"
          (Option.map (fun models -> Json.Object models) provider.models))
  in
  let formatter_to_json = function
    | Formatter_bool value -> Json.Bool value
    | Formatter_entries entries ->
        Json.Object
          (List.map
             (fun (name, entry) ->
               ( name,
                 Json.Object
                   (opt_bool "disabled" entry.disabled
                   @ opt_strings "command" entry.command
                   @ opt "environment"
                       (Option.map
                          (fun fields ->
                            Json.Object
                              (List.map
                                 (fun (k, v) -> (k, Json.String v))
                                 fields))
                          entry.environment)
                   @ opt_strings "extensions" entry.extensions) ))
             entries)
  in
  Json.Object
    (opt_string "$schema" info.schema
    @ opt_string "shell" info.shell
    @ opt "model" (Option.map selection_to_json info.model)
    @ opt_string "default_agent" info.default_agent
    @ opt_string "update" info.update
    @ opt_string "share" info.share
    @ opt "enterprise" (extra "enterprise")
    @ opt_string "username" info.username
    @ opt_string "timezone" info.timezone
    @ opt_bool "automations" info.automations
    @ opt "permissions"
        (Option.map
           (fun rules -> Json.Array (List.map permission_rule_to_json rules))
           info.permissions)
    @ opt "policies"
        (Option.map (fun items -> Json.Array items) info.policies)
    @ opt "agents"
        (Option.map
           (fun agents ->
             Json.Object
               (List.map (fun (name, a) -> (name, agent_to_json a)) agents))
           info.agents)
    @ opt_bool "snapshots" info.snapshots
    @ opt "watcher" (extra "watcher")
    @ opt "formatter" (Option.map formatter_to_json info.formatter)
    @ opt "lsp" (extra "lsp")
    @ opt "media" (extra "media")
    @ opt "tool_output" (extra "tool_output")
    @ opt "mcp" (extra "mcp")
    @ opt "compaction" (extra "compaction")
    @ opt_strings "skills" info.skills
    @ opt "commands"
        (Option.map (fun entries -> Json.Object entries) info.commands)
    @ opt_strings "instructions" info.instructions
    @ opt "references" (extra "references")
    @ opt "websearch" (extra "websearch")
    @ opt "plugins"
        (Option.map (fun items -> Json.Array items) info.plugins)
    @ opt "worktree" (extra "worktree")
    @ opt "warming" (extra "warming")
    @ opt "providers"
        (Option.map
           (fun providers ->
             Json.Object
               (List.map
                  (fun (name, p) -> (name, provider_to_json p))
                  providers))
           info.providers)
    @ opt "identities"
        (Option.map (fun entries -> Json.Object entries) info.identities)
    @ opt "experimental" (extra "experimental"))
