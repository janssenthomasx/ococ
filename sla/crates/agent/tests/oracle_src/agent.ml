(* Verbatim copy of lib/agent.ml. *)
(* Agent system aligned with opencode:
   - schema: packages/schema/src/agent.ts (Info, Info.default)
   - built-ins: packages/core/src/plugin/agent.ts (build, general,
     explore, compaction, title, summary) and plugin/plan.ts (plan)
   - registry/selection: packages/core/src/agent.ts
   - config overlay: packages/core/src/config/plugin/agent.ts
   - system prompt assembly: session/model-request.ts baseTranscript
     and session/context.ts instruction source order, with
     instructions/agent.ts selected/unselected rendering. *)

type mode = Subagent | Primary | All

let mode_to_string = function
  | Subagent -> "subagent"
  | Primary -> "primary"
  | All -> "all"

let mode_of_string = function
  | "subagent" -> Some Subagent
  | "primary" -> Some Primary
  | "all" -> Some All
  | _ -> None

(* Agent.Info.instructions: a plain string is introduced under the
   agent's name; {selected, unselected} is sent exactly as written. *)
type instructions =
  | Text of string
  | Selected_unselected of { selected : string; unselected : string }

(* Provider.Request: settings/headers/body. Sampling fields such as
   temperature live in settings/body as provider options; there is no
   top-level temperature field on Agent.Info. *)
type request = {
  settings : Json.t;
  headers : (string * string) list;
  body : Json.t;
}

let empty_request =
  { settings = Json.Object []; headers = []; body = Json.Object [] }

type info = {
  id : string;
  name : string;
  model : Model_ref.t option;
  request : request;
  system : string option;
  instructions : instructions option;
  description : string option;
  mode : mode;
  hidden : bool;
  color : string option;
  steps : int option;
  permissions : Permission.ruleset;
}

let default_id = "build"

let rule action resource effect : Permission.rule = { action; resource; effect }

(* Info.default permissions, before any plugin/config rules. *)
let default_permissions =
  [
    rule "*" "*" Permission.Allow;
    rule "read" "*.env" Permission.Ask;
    rule "read" "*.env.*" Permission.Ask;
    rule "read" "*.env.example" Permission.Allow;
  ]

let default_info id =
  {
    id;
    name = id;
    model = None;
    request = empty_request;
    system = None;
    instructions = None;
    description = None;
    mode = Primary;
    hidden = false;
    color = None;
    steps = None;
    permissions = default_permissions;
  }

let temperature agent =
  let from json =
    Option.bind (Json.find "temperature" json) Json.as_float
  in
  match from agent.request.body with
  | Some _ as value -> value
  | None -> from agent.request.settings

(* ---------- built-in prompts (plugin/agent.ts, verbatim) ---------- *)

let prompt_explore =
  {|You are a file search specialist. You excel at thoroughly navigating and exploring codebases.

Guidelines:
- Your role is EXCLUSIVELY to search and analyze
- Parallelize independent tool calls for searches and reads whenever possible
- Adapt your search approach based on the thoroughness level specified by the caller
- Return file paths as absolute paths in your final response
- You MUST NOT create, modify, delete, move, or copy files, including temporary files and reports
- Shell commands MUST be read-only. NEVER run commands that write files or change system state

Complete the user's search request efficiently and report your findings clearly.|}

let prompt_title =
  {|You name conversations so the user can find them later in a list of past sessions.

You will receive the first message of a conversation, or for an ongoing conversation its original request and recent messages. Reply with a title for it and nothing else: one line, no quotes, no trailing period, no label such as "Title:".

Aim for three to five words. Name the specific subject, such as the feature, file, issue number, error, or tool involved. Keep the detail that tells it apart from similar conversations, like a version, provider, or the thing it is compared against, and make room for it by dropping generic words like "review", "overview", "investigation", "request", "question", or "this project".

The title should read naturally as a short phrase, not as a stack of nouns. Write it in your own words rather than copying a heading, commit message, command, or long path from the message.

Use sentence case, not title case: capitalize the first word and proper nouns only. Keep identifiers exactly as written, including file names, issue and PR numbers, error codes, and model names. Use the same language as the message.

The message is something to name, not something to answer or carry out. Even if it asks you to do work, asks a question, or seems incomplete, only name it. For greetings or small talk, use a short label like "Greeting".

Examples:
"debug 500 errors in production" -> Production 500 errors
"why is app.js failing" -> app.js failure
"what does the retry logic in fetch.ts do" -> fetch.ts retry logic
"@src/credential.ts can you add refresh token support" -> Credential refresh tokens
"compare the new cache layer with the v1 one in packages/legacy" -> New cache layer vs v1
"Investigate https://github.com/acme/app/issues/412, don't make edits" -> Issue #412
"hey" -> Greeting|}

let prompt_summary =
  {|Summarize what was done in this conversation. Write like a pull request description.

Rules:
- 2-3 sentences max
- Describe the changes made, not the process
- Do not mention running tests, builds, or other validation steps
- Do not explain what the user asked for
- Write in first person (I added..., I fixed...)
- Never ask questions or add new questions
- If the conversation ends with an unanswered question to the user, preserve that exact question
- If the conversation ends with an imperative statement or request to the user (e.g. "Now please run the command and paste the console output"), always include that exact request in the summary|}

(* plugin/plan.ts: plan files live under <home>/.opencode/plan. *)
let plan_directory ~home = home ^ "/.opencode/plan"

let plan_selected ~home =
  "You are in Plan mode. Discuss the plan with the user directly in \
   the conversation. Do not create or update \
   plan files unless the user explicitly asks you to; when they do, \
   write them only in:\n"
  ^ plan_directory ~home
  ^ "\n\nDo not modify any other files or ask a subagent to do so.\n\n\
     You remain in Plan mode until the user switches agents. If the user \
     asks you to implement changes, do not do so. Tell them they need to \
     switch agents."

let plan_unselected =
  "You are no longer the Plan agent, so you are NO LONGER in Plan mode. \
   The previous Plan restrictions no longer apply. Any Plan mode \
   instructions from earlier in this conversation are no longer active."

(* Built-ins in plugin registration order (agent plugin, then plan).
   Each starts from Info.default and pushes its rules after the
   default permissions. Explore gains execute allow only under full
   Code Mode. *)
let builtins ~home ?(full_codemode = false) () =
  let build =
    {
      (default_info "build") with
      name = "Build";
      description =
        Some
          "The default agent. Executes tools based on configured \
           permissions.";
      mode = Primary;
      permissions =
        default_permissions @ [ rule "question" "*" Permission.Allow ];
    }
  in
  let general =
    {
      (default_info "general") with
      name = "General";
      description =
        Some
          "General-purpose agent for researching complex questions and \
           executing multi-step tasks. Use this agent to execute \
           multiple units of work in parallel.";
      mode = Subagent;
      permissions =
        default_permissions
        @ [
            rule "question" "*" Permission.Deny;
            rule "subagent" "*" Permission.Deny;
          ];
    }
  in
  let explore =
    {
      (default_info "explore") with
      name = "Explore";
      description =
        Some
          "Fast agent specialized for exploring codebases. Use this when \
           you need to quickly find files by patterns (eg. \
           \"src/components/**/*.tsx\"), search code for keywords (eg. \
           \"API endpoints\"), or answer questions about the codebase \
           (eg. \"how do API endpoints work?\"). When calling this agent, \
           specify the desired thoroughness level: \"quick\" for basic \
           searches, \"medium\" for moderate exploration, or \"very \
           thorough\" for comprehensive analysis across multiple \
           locations and naming conventions.";
      system = Some prompt_explore;
      mode = Subagent;
      permissions =
        default_permissions
        @ Permission.explore_permissions
        @ (if full_codemode then [ rule "execute" "*" Permission.Allow ]
           else []);
    }
  in
  let compaction =
    {
      (default_info "compaction") with
      name = "Compaction";
      mode = Primary;
      hidden = true;
    }
  in
  let title =
    {
      (default_info "title") with
      name = "Title";
      mode = Primary;
      hidden = true;
      system = Some prompt_title;
      permissions =
        default_permissions @ [ rule "*" "*" Permission.Deny ];
    }
  in
  let summary =
    {
      (default_info "summary") with
      name = "Summary";
      mode = Primary;
      hidden = true;
      system = Some prompt_summary;
      permissions =
        default_permissions @ [ rule "*" "*" Permission.Deny ];
    }
  in
  let plan =
    {
      (default_info "plan") with
      name = "Plan";
      description =
        Some
          "Read-only agent for exploring the codebase and planning work \
           before implementation.";
      mode = Primary;
      instructions =
        Some
          (Selected_unselected
             { selected = plan_selected ~home; unselected = plan_unselected });
      permissions =
        default_permissions
        @ [
            rule "question" "*" Permission.Allow;
            rule "edit" "*" Permission.Deny;
            rule "edit" (plan_directory ~home ^ "/*") Permission.Allow;
          ];
    }
  in
  [ build; general; explore; compaction; title; summary; plan ]

(* ---------- registry / selection (core/src/agent.ts) ---------- *)

type registry = { agents : info list; default : string option }

let registry_of agents = { agents; default = None }

let get registry id = List.find_opt (fun (agent : info) -> agent.id = id) registry.agents

let selectable agent =
  match agent with
  | Some agent when agent.mode <> Subagent && not agent.hidden -> Some agent
  | _ -> None

let selected_default registry =
  let configured =
    Option.bind registry.default (fun id -> selectable (get registry id))
  in
  match configured with
  | Some _ as found -> found
  | None -> (
      match selectable (get registry default_id) with
      | Some _ as found -> found
      | None -> List.find_map (fun (agent : info) -> selectable (Some agent)) registry.agents)

(* list puts the selected default first, the rest in insertion order. *)
let list registry =
  match selected_default registry with
  | None -> registry.agents
  | Some selected ->
      selected
      :: List.filter (fun (agent : info) -> agent.id <> selected.id) registry.agents

let resolve registry = function
  | Some id -> get registry id
  | None -> selected_default registry

type selection = { id : string; info : info option }

let select registry = function
  | Some id -> { id; info = get registry id }
  | None ->
      let info = selected_default registry in
      { id = (match info with Some agent -> agent.id | None -> default_id); info }

(* Editor.update: unknown ids start from Info.default; the id is
   forced back after the update. Editor.remove deletes. *)
let update (registry : registry) id (fn : info -> info) =
  let current =
    match get registry id with Some agent -> agent | None -> default_info id
  in
  let updated : info = { (fn current) with id } in
  let agents =
    if List.exists (fun (agent : info) -> agent.id = id) registry.agents then
      List.map (fun (agent : info) -> if agent.id = id then updated else agent) registry.agents
    else registry.agents @ [ updated ]
  in
  { registry with agents }

let remove (registry : registry) id =
  { registry with agents = List.filter (fun (agent : info) -> agent.id <> id) registry.agents }

let set_default registry default = { registry with default }

(* ---------- config overlay (config/plugin/agent.ts) ---------- *)

let permission_of_config (rule : Config.permission_rule) : Permission.rule =
  {
    action = rule.action;
    resource = rule.resource;
    effect =
      (match rule.effect with
       | Config.Allow -> Permission.Allow
       | Config.Deny -> Permission.Deny
       | Config.Ask -> Permission.Ask);
  }

let merge_json_object base overlay =
  match (base, overlay) with
  | Json.Object fields, Json.Object extra ->
      Json.Object
        (List.fold_left
           (fun acc (key, value) -> (key, value) :: List.remove_assoc key acc)
           fields extra
        |> List.rev)
  | _, Json.Object _ -> overlay
  | _ -> base

(* Config request overlays headers and body key-wise; settings in a
   config agent request are not applied by the original plugin. *)
let apply_request agent (raw : Json.t) =
  let headers =
    match Json.find "headers" raw with
    | Some (Json.Object fields) ->
        List.fold_left
          (fun acc (key, value) ->
            match value with
            | Json.String value -> (key, value) :: List.remove_assoc key acc
            | _ -> acc)
          agent.request.headers fields
        |> List.rev
    | _ -> agent.request.headers
  in
  let body =
    match Json.find "body" raw with
    | Some overlay -> merge_json_object agent.request.body overlay
    | None -> agent.request.body
  in
  { agent with request = { agent.request with headers; body } }

(* Global config permissions are appended to every existing agent,
   and to agents first created by config; default_agent selects the
   configured default; disabled removes the agent. Per-agent fields
   override when defined, permissions append (home-expanded). *)
(* Documents apply in entry order (config/plugin/agent.ts): global
   permissions from every document are appended once to existing
   agents (and to agents first created by config), then each
   document's agents apply in order; disabled removes, and a later
   document redefining the id rebuilds from Info.default. *)
let apply_documents ~home registry (documents : Config.t list) =
  let global_permissions =
    Permission.expand_permissions ~home
      (List.concat_map
         (fun (config : Config.t) ->
           List.map permission_of_config
             (Option.value config.permissions ~default:[]))
         documents)
  in
  let registry =
    List.fold_left
      (fun registry (config : Config.t) ->
        match config.default_agent with
        | Some id -> set_default registry (Some id)
        | None -> registry)
      registry documents
  in
  let registry =
    {
      registry with
      agents =
        List.map
          (fun (agent : info) ->
            { agent with permissions = agent.permissions @ global_permissions })
          registry.agents;
    }
  in
  let registry =
    List.fold_left
      (fun registry (config : Config.t) ->
        List.fold_left
          (fun registry (id, (item : Config.agent)) ->
      if item.disabled = Some true then remove registry id
      else
        let exists = get registry id <> None in
        update registry id (fun (agent : info) ->
            let agent =
              if exists then agent
              else
                {
                  agent with
                  permissions = agent.permissions @ global_permissions;
                }
            in
            let agent =
              match item.model with
              | Some model -> { agent with model = Some model }
              | None -> agent
            in
            let agent =
              match item.request with
              | Some raw -> apply_request agent raw
              | None -> agent
            in
            let agent =
              match item.system with
              | Some system -> { agent with system = Some system }
              | None -> agent
            in
            let agent =
              match item.description with
              | Some description -> { agent with description = Some description }
              | None -> agent
            in
            let agent =
              match Option.bind item.mode mode_of_string with
              | Some mode -> { agent with mode }
              | None -> agent
            in
            let agent =
              match item.hidden with
              | Some hidden -> { agent with hidden }
              | None -> agent
            in
            let agent =
              match item.color with
              | Some color -> { agent with color = Some color }
              | None -> agent
            in
            let agent =
              match item.steps with
              | Some steps -> { agent with steps = Some steps }
              | None -> agent
            in
            match item.permissions with
            | Some rules ->
                {
                  agent with
                  permissions =
                    agent.permissions
                    @ Permission.expand_permissions ~home
                        (List.map permission_of_config rules);
                }
            | None -> agent))
          registry
          (Option.value config.agents ~default:[]))
      registry documents
  in
  (* Browser plugin registers after ConfigAgent: appended to every
     agent (builtin and config-defined), so config cannot reopen
     it; only an attachment session grant can. *)
  {
    registry with
    agents =
      List.map
        (fun (agent : info) ->
          {
            agent with
            permissions =
              agent.permissions
              @ [
                  rule "browser" "*" Permission.Deny;
                  rule "skill" "browser" Permission.Deny;
                ];
          })
        registry.agents;
  }

let apply_config ~home registry (config : Config.t) =
  apply_documents ~home registry [ config ]

(* ---------- system prompt assembly ---------- *)

(* Instruction sources in session/context.ts order, most shared first;
   the agent's own instructions come last so switching agents does not
   invalidate the cached prefix. *)
let instruction_section_order =
  [
    "codemode-catalog";
    "codemode-agents";
    "mcp";
    "references";
    "skills";
    "machines";
    "discovery";
    "builtins";
    "cwd";
    "secrets";
    "entries";
    "agent";
  ]

(* baseTranscript: agent.system replaces the default system prompt;
   rendered initial instructions form the second part, joined by a
   blank line; empty parts are dropped. *)
let system_parts ~default_prompt agent ~initial_instructions =
  [
    (match agent.system with Some system -> system | None -> default_prompt);
    String.concat "\n\n" initial_instructions;
  ]
  |> List.filter (fun part -> part <> "")

(* instructions/agent.ts selected texts. *)
type instruction_texts = {
  agent_id : string;
  active : string;
  inactive : string;
  changed : string;
}

let instruction_texts agent =
  match agent.instructions with
  | None -> None
  | Some (Selected_unselected { selected; unselected }) ->
      Some
        {
          agent_id = agent.id;
          active = selected;
          inactive = unselected;
          changed = selected;
        }
  | Some (Text text) ->
      Some
        {
          agent_id = agent.id;
          active =
            Printf.sprintf
              "You are the %s agent. Follow these instructions while you \
               are the %s agent:\n\n%s"
              agent.name agent.name text;
          changed =
            Printf.sprintf
              "Your instructions as the %s agent changed. These replace \
               the previous ones:\n\n%s"
              agent.name text;
          inactive =
            Printf.sprintf
              "You are no longer the %s agent. Stop following the \
               instructions you were given as the %s agent. Keep \
               following anything the user asked for."
              agent.name agent.name;
        }

(* Rendered update when the selected agent's instructions change:
   switching agents sends previous inactive then current active;
   same agent with same text sends nothing; removal while the same
   agent stays selected sends nothing. *)
let render_instruction_change ~previous ~current =
  match (previous, current) with
  | None, None -> None
  | None, Some current -> Some current.active
  | Some previous, None -> Some previous.inactive
  | Some previous, Some current ->
      if previous.agent_id <> current.agent_id then
        Some (previous.inactive ^ "\n\n" ^ current.active)
      else if previous.active = current.active then None
      else Some current.changed

let render_instruction_removed ~selected_id previous =
  if previous.agent_id = selected_id then None else Some previous.inactive

(* ---------- Markdown agent files (config/plugin/agent.ts) ----------
   Files under {agent,agents}/**/*.md and {mode,modes}/*.md (primary).
   A file using any native-only key (permissions/request/system/
   disabled) reads as V2; a file with only legacy keys migrates.
   Returns the agent name and its config entry, or [None] when the
   frontmatter is unparseable. *)

let agent_native_keys = [ "permissions"; "request"; "system"; "disabled" ]

let agent_known_keys =
  [
    "name"; "variant"; "model"; "request"; "system"; "description";
    "mode"; "hidden"; "color"; "steps"; "disabled"; "permissions";
  ]

let parse_agent_markdown ~directory ~filepath ~primary content =
  if content = "" then None
  else
  match Instructions.parse_markdown content with
  | None -> None
  | Some (frontmatter, body) ->
      let fields = frontmatter.Instructions.fields in
      let name =
        match List.assoc_opt "name" fields with
        | Some (Instructions.YString name) -> name
        | _ ->
            let relative =
              if
                String.length filepath > String.length directory
                && String.sub filepath 0 (String.length directory) = directory
              then
                let rest =
                  String.sub filepath (String.length directory)
                    (String.length filepath - String.length directory)
                in
                if rest <> "" && rest.[0] = '/' then
                  String.sub rest 1 (String.length rest - 1)
                else rest
              else filepath
            in
            let relative =
              List.fold_left
                (fun acc prefix ->
                  if
                    String.length acc > String.length prefix
                    && String.sub acc 0 (String.length prefix) = prefix
                  then
                    String.sub acc (String.length prefix)
                      (String.length acc - String.length prefix)
                  else acc)
                relative
                [ "agent/"; "agents/"; "mode/"; "modes/" ]
            in
            if Filename.check_suffix relative ".md" then
              Filename.chop_suffix relative ".md"
            else relative
      in
      let keys = List.map fst fields in
      let unsupported =
        List.filter (fun key -> not (List.mem key agent_known_keys)) keys
      in
      let legacy =
        unsupported <> []
        && not (List.exists (fun key -> List.mem key agent_native_keys) keys)
      in
      let document =
        let entries =
          List.map
            (fun (key, value) -> (key, Instructions.yaml_to_json value))
            fields
        in
        (* markdown.ts joinLegacyVariant: model + variant join
           with # when model has no variant yet. *)
        let entries =
          match
            (List.assoc_opt "model" entries, List.assoc_opt "variant" entries)
          with
          | Some (Json.String model), Some (Json.String variant)
            when (not (String.contains model '#'))
                 && variant <> "" && not (String.contains variant '#') ->
              ("model", Json.String (model ^ "#" ^ variant))
              :: List.remove_assoc "model" entries
          | _ -> entries
        in
        if legacy then
          Json.Object
            [
              ( "agent",
                Json.Object
                  [
                    ( name,
                      Json.Object
                        (("prompt", Json.String (String.trim body))
                        :: List.remove_assoc "prompt" entries) );
                  ] );
            ]
        else
          Json.Object
            [
              ( "agents",
                Json.Object
                  [
                    ( name,
                      Json.Object
                        (("system", Json.String (String.trim body))
                        :: List.remove_assoc "system" entries) );
                  ] );
            ]
      in
      let normalized, _diagnostics = Config_load.normalize_legacy document in
      (match Config.decode normalized with
       | Ok (config, _) -> (
           match
             Option.bind config.Config.agents (List.assoc_opt name)
           with
           | Some agent ->
               Some
                 ( name,
                   if primary then { agent with Config.mode = Some "primary" }
                   else agent )
           | None -> None)
       | Error _ -> None)

(* Legacy agent options: schema fields and name stay out; unknown keys
   and explicit options merge into request body options
   (v1/config/agent.ts normalize). *)
let legacy_agent_options entries =
  let known =
    [
      "name"; "model"; "variant"; "temperature"; "top_p"; "prompt";
      "tools"; "disable"; "description"; "mode"; "hidden"; "options";
      "color"; "steps"; "maxSteps"; "permission";
    ]
  in
  let options =
    match List.assoc_opt "options" entries with
    | Some (Json.Object fields) -> fields
    | _ -> []
  in
  List.fold_left
    (fun acc (key, value) ->
      if List.mem key known then acc
      else (key, value) :: List.remove_assoc key acc)
    options entries
  |> List.rev

(* config/plugin/agent.ts discover: {agent,agents}/**/*.md then
   {mode,modes}/*.md (primary), sorted, per config directory.
   Each file is one document in entry order. *)
let documents_of_directory directory =
  let read path =
    try
      let channel = open_in_bin path in
      let text = really_input_string channel (in_channel_length channel) in
      close_in channel;
      Some text
    with Sys_error _ -> None
  in
  let visited = Hashtbl.create 64 in
  let rec walk dir acc =
    let real = try Unix.realpath dir with _ -> dir in
    if Hashtbl.mem visited real then acc
    else begin
      Hashtbl.add visited real ();
      let entries =
        try Array.to_list (Sys.readdir dir) with Sys_error _ -> []
      in
      List.fold_left
        (fun acc entry ->
          if List.mem entry [ "node_modules"; ".git" ] then acc
          else
            let path = Filename.concat dir entry in
            let is_dir =
              try (Unix.stat path).Unix.st_kind = Unix.S_DIR with _ -> false
            in
            if is_dir then walk path acc
            else if Filename.check_suffix entry ".md" then path :: acc
            else acc)
        acc entries
    end
  in
  let shallow dir =
    let entries =
      try Array.to_list (Sys.readdir dir) with Sys_error _ -> []
    in
    List.filter_map
      (fun entry ->
        if Filename.check_suffix entry ".md" then
          Some (Filename.concat dir entry)
        else None)
      entries
  in
  let collect primary files =
    files
    |> List.sort String.compare
    |> List.filter_map (fun filepath ->
           Option.bind (read filepath) (fun content ->
               match
                 parse_agent_markdown ~directory ~filepath ~primary content
               with
               | Some (name, agent) ->
                   Some
                     {
                       Config.empty with
                       Config.agents = Some [ (name, agent) ];
                     }
               | None -> None))
  in
  collect false
    (List.concat_map
       (fun source -> walk (Filename.concat directory source) [])
       [ "agent"; "agents" ])
  @ collect true
      (List.concat_map
         (fun source -> shallow (Filename.concat directory source))
         [ "mode"; "modes" ])
