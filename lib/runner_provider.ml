(* Real provider wiring for the session runner, aligned with
   opencode's model selection and request preparation:
   - packages/core/src/session/runner/model.ts (session model, then
     agent model, then the model the session last ran on, then the
     configured/available fallback; unavailable and unselected
     wording)
   - packages/core/src/model-resolver.ts (variant overlays, active
     connection before environment before settings.apiKey, keyless
     enabled providers, unsupported package and unresolved endpoint
     variable wording)
   - packages/core/src/integration.ts (saved credentials are the
     active connection ahead of env connections)
   - packages/core/src/session/model-request.ts (output limit,
     session affinity headers, generation options versus native
     body overlay)
   - packages/core/src/session/runner/to-llm-message.ts (history
     lowering for the message subset this replica models)
   - packages/core/src/session/to-session-error.ts (provider error
     classification; [provider_error] keeps the transport problem as
     its type so Session_runner's retry policy can see network and
     timeout failures, and [session_error_type] gives the durable
     session-error name)

   Protocol adapters routed here: OpenAI Chat Completions and
   Anthropic Messages (including compatible packages), plus the
   native Mistral Chat, Cohere Chat and Alibaba Chat/Messages
   adapters. Other catalog packages fail with the original
   unsupported-package wording instead of being silently sent to
   the wrong wire protocol. *)

type route =
  | Openai_chat
  | Anthropic_messages
  | Mistral_chat
  | Cohere_chat
  | Alibaba_chat
  | Alibaba_messages

let route_to_string = function
  | Openai_chat -> Provider_openai.adapter
  | Anthropic_messages -> Provider_anthropic.adapter
  | Mistral_chat -> Provider_mistral.adapter
  | Cohere_chat -> Provider_cohere.adapter
  | Alibaba_chat -> Provider_alibaba.chat_adapter
  | Alibaba_messages -> Provider_alibaba.messages_adapter

(* model-request.ts unsupportedParts api name per route. *)
let route_api_name = function
  | Openai_chat | Mistral_chat | Cohere_chat | Alibaba_chat ->
      "chat-completions"
  | Anthropic_messages | Alibaba_messages -> "messages"

type auth_source =
  | Stored_credential of string
  | Environment of string
  | Configured_settings
  | Keyless
  | Identity_token of string

type resolved = {
  snapshot : Models_catalog.snapshot;
  model : Models_catalog.model_info;
  variant : Models_catalog.variant option;
  package : string;
  route : route;
  base_url : string;
  url : string;
  auth : Provider_transport.auth;
  auth_source : auth_source;
  credential_id : string option;
  settings : Json.t option;
  headers : (string * string) list;
  body_overlay : Json.t option;
  timeouts : Provider_transport.timeouts;
}

type config = {
  catalog : Models_catalog.catalog;
  credentials : Credential.store;
  getenv : string -> string option;
  configured_model : Model_ref.t option;
  recent_model : Model_ref.t option;
  tools : Provider_openai.tool list;
  (* model-request.ts kind: primary/compaction carry an output
     limit; title/generate keep the provider default (no max). *)
  request_kind : string;
  (* fitOutput cap for this request only (compaction summary):
     per-config, never a process global, so a summary in flight
     cannot cap a concurrent primary/title/judge request. *)
  output_cap : int option;
  timeouts : Provider_transport.timeouts option;
  curl_path : string;
  app_name : string;
  app_version : string;
  app_channel : string;
  project_id : string option;
  parent_session_id : string option;
  fork_session_id : string option;
  on_event : Turn.event -> unit;
  (* connection.resolve environment: when present, an expiring
     stored OAuth credential is refreshed through
     Oauth_exec.resolve_credential before use, and a refreshed
     value is written back through [persist_credential]. *)
  oauth_env : Oauth_exec.env option;
  credential_lock_dir : string option;
  persist_credential :
    (string -> Credential.value -> (unit, string) result) option;
  (* Identity token service (model-resolver prepare): a provider
     naming an identity sends its current token in headers and no
     configured key; {identity:<id>} header placeholders fill from
     the same service. *)
  identity_service : Identity.service option;
  (* SessionContext.attachmentPaths: stored blob paths for user
     attachments decoded from stored refs, present only while the
     media_blob experimental flag is on. *)
  attachment_paths : Message.t list -> Media_lowering.attachment_paths option;
  (* Code Mode catalog registration context (codemode/catalog.ts):
     the same gates/mode/media the execute host registers with,
     fed from the cli context so the system-prompt catalog counts
     match the runtime inventory. Defaults reproduce the captured
     default-gates request. *)
  catalog_gates : Tool_namespace.gates;
  catalog_mode : Codemode.mode;
  catalog_image : bool;
  catalog_video : bool;
  catalog_artifact_description : string option;
  (* core/codemode instructions state: stored key -> catalog JSON
     from the previous request. When fed, the catalog renders as
     the instructions entry (initial full, then changed/removed
     delta) instead of the captured default rendering. *)
  catalog_state : (string * Json.t) list ref option;
  (* Persist catalog_state after a delta (instruction-state). *)
  on_catalog_state : ((string * Json.t) list -> unit) option;
  (* Persist the delta state after each request (instruction_entry
     rows), so a resumed session diffs against the shown catalog.
     Arguments: value delta, hash delta (instructionDelta), rendered
     update text, initial-baseline flag (instruction-state commit:
     initial sync is not chronological history, later deltas append
     a system notice carrying metadata.instructionDelta). *)
  catalog_state_on_change :
    ((string * Json.t option) list ->
     (string * string option) list ->
     string ->
     bool ->
     unit)
    option;
}

(* ---------- tool definitions ---------- *)

let schema properties required =
  Message.Object
    [
      ("type", Message.String "object");
      ("properties", Message.Object properties);
      ( "required",
        Message.Array (List.map (fun name -> Message.String name) required) );
      ("additionalProperties", Message.Bool false);
    ]

let string_schema description =
  Message.Object
    [ ("type", Message.String "string"); ("description", Message.String description) ]

let integer_schema description =
  Message.Object
    [
      ("type", Message.String "integer");
      ("description", Message.String description);
    ]

let boolean_schema description =
  Message.Object
    [
      ("type", Message.String "boolean");
      ("description", Message.String description);
    ]

let any_schema description =
  Message.Object [ ("description", Message.String description) ]

let enum_schema description values =
  Message.Object
    [
      ("type", Message.String "string");
      ("description", Message.String description);
      ("enum", Message.Array (List.map (fun v -> Message.String v) values));
    ]

let object_schema description properties required =
  Message.Object
    [
      ("type", Message.String "object");
      ("description", Message.String description);
      ("properties", Message.Object properties);
      ( "required",
        Message.Array (List.map (fun name -> Message.String name) required) );
      ("additionalProperties", Message.Bool false);
    ]

let patterned_string description pattern =
  Message.Object
    [
      ("type", Message.String "string");
      ("description", Message.String description);
      ("pattern", Message.String pattern);
    ]

let non_empty_string description =
  Message.Object
    [
      ("type", Message.String "string");
      ("description", Message.String description);
      ("minLength", Message.Int 1);
    ]

let bounded_integer description minimum maximum =
  Message.Object
    ([ ("type", Message.String "integer");
       ("description", Message.String description) ]
    @ (match minimum with
       | Some minimum -> [ ("minimum", Message.Int minimum) ]
       | None -> [])
    @ match maximum with
      | Some maximum -> [ ("maximum", Message.Int maximum) ]
      | None -> [])

let record_string_schema description =
  Message.Object
    [
      ("type", Message.String "object");
      ("description", Message.String description);
      ("additionalProperties", Message.Object [ ("type", Message.String "string") ]);
    ]

let const_schema value =
  Message.Object [ ("const", Message.String value) ]

let union_schema description variants =
  Message.Object
    [
      ("description", Message.String description);
      ("anyOf", Message.Array variants);
    ]

(* automation Trigger/Action tagged unions (schema/automation.ts),
   descriptions stripped as withoutDescriptions renders them. *)
let automation_trigger_schema description =
  let tz = ("tz", string_schema "") in
  union_schema description
    [
      schema [ ("type", const_schema "at"); ("at", string_schema ""); tz ]
        [ "type"; "at" ];
      schema
        [ ("type", const_schema "every"); ("every", string_schema ""); tz ]
        [ "type"; "every" ];
      schema
        [ ("type", const_schema "cron"); ("cron", string_schema ""); tz ]
        [ "type"; "cron" ];
      schema
        [
          ("type", const_schema "event");
          ("server", non_empty_string "");
          ("event", non_empty_string "");
          ( "args",
            Message.Object
              [
                ("type", Message.String "object");
                ("additionalProperties", Message.Object []);
              ] );
        ]
        [ "type"; "server"; "event" ];
    ]

let automation_action_schema description =
  let model_pattern = "^[^/#]+/[^#]+(?:#[^#]+)?$" in
  union_schema description
    [
      schema
        [
          ("type", const_schema "prompt");
          ("prompt", non_empty_string "");
          ( "to",
            Message.Object
              [
                ( "anyOf",
                  Message.Array
                    [
                      schema
                        [
                          ( "session",
                            patterned_string "" "^ses" );
                        ]
                        [ "session" ];
                      schema
                        [
                          ("subagent", non_empty_string "");
                          ("model", patterned_string "" model_pattern);
                        ]
                        [ "subagent" ];
                    ] );
              ] );
        ]
        [ "type"; "prompt" ];
      schema
        [
          ("type", const_schema "code");
          ("code", non_empty_string "");
          ("args", any_schema "");
        ]
        [ "type"; "code" ];
      schema
        [
          ("type", const_schema "shell");
          ("command", non_empty_string "");
        ]
        [ "type"; "command" ];
    ]

let string_or_false_schema description =
  Message.Object
    [
      ("description", Message.String description);
      ( "anyOf",
        Message.Array
          [
            Message.Object [ ("type", Message.String "string") ];
            Message.Object [ ("const", Message.Bool false) ];
          ] );
    ]

(* generate_image / generate_video input schemas
   (tool/plugin/{image,video}-generate.ts): prompt is required
   minLength 1; images 1..16 non-empty strings; references
   non-empty; duration a positive integer. *)
let media_field name description =
  let string_array min max =
    Message.Object
      ([
         ("type", Message.String "array");
         ("description", Message.String description);
         ("minItems", Message.Int min);
       ]
      @ (match max with Some max -> [ ("maxItems", Message.Int max) ] | None -> [])
      @ [
          ( "items",
            Message.Object
              [ ("type", Message.String "string"); ("minLength", Message.Int 1) ] );
        ])
  in
  match name with
  | "prompt" ->
      Message.Object
        [
          ("type", Message.String "string");
          ("description", Message.String description);
          ("minLength", Message.Int 1);
        ]
  | "images" -> string_array 1 (Some 16)
  | "references" -> string_array 1 None
  | "duration" ->
      Message.Object
        [
          ("type", Message.String "integer");
          ("description", Message.String description);
          ("exclusiveMinimum", Message.Int 0);
        ]
  | "start" | "end" -> non_empty_string description
  | "sound" -> boolean_schema description
  | _ -> string_schema description

let media_schema fields =
  schema
    (List.map (fun (name, description) -> (name, media_field name description)) fields)
    [ "prompt" ]

(* shell.ts input variants: direct (timeout/background, wait
   wording, persistent under subagent_join) and Code Mode (no
   background; timeout only under codemode_shell_timeout, with
   its own description; persistent under subagent_join). *)
let shell_input_schema ?(wait = false) ?(persistent = false)
    ?(codemode = false) ?(codemode_timeout = false) () =
  let timeout_field description =
    Message.Object
      [
        ("type", Message.String "integer");
        ("minimum", Message.Int 0);
        ("description", Message.String description);
      ]
  in
  schema
    ([
       ("command", string_schema "Shell command string to execute");
       ( "workdir",
         string_schema
           "Working directory to execute the command in. Defaults to the current working directory. When possible, avoid changing directories in the command and set the working directory here instead." );
     ]
    @ (if codemode then
         if codemode_timeout then
           [
             ( "timeout",
               timeout_field
                 (Printf.sprintf
                    "Stops the command and throws after this many milliseconds (default %d, max %d)."
                    Tool_bash.codemode_timeout_ms
                    Tool_bash.codemode_max_timeout_ms) );
           ]
         else []
       else
         [
           ( "timeout",
             timeout_field
               "Optional timeout in milliseconds. The foreground wait defaults to 120000 and is capped at 600000 (10 minutes). After that, the command moves to the background and you will be notified when it finishes. With background: true, an explicit timeout stops the command." );
           ( "background",
             boolean_schema (Tool_bash.background_parameter ~wait ()) );
         ])
    @
    if persistent then
      [ ("persistent", boolean_schema Tool_bash.persistent_marker) ]
    else [])
    [ "command" ]

let tool_schemas =
  [
    ( "read",
      schema
        [
          ("path", string_schema "File or directory to read");
          ("offset",
            integer_schema
              "The line or directory entry to start reading from (1-based)");
          ( "limit",
            (* NonNegativeInt *)
            Message.Object
              [
                ("type", Message.String "integer");
                ("minimum", Message.Int 0);
                ( "description",
                  Message.String
                    "The maximum number of lines or directory entries to \
                     read (defaults to and capped at 2000)" );
              ] );
        ]
        [ "path" ] );
    ( "glob",
      schema
        [
          ("pattern", string_schema "Glob pattern to match files against");
          ("path",
            string_schema
              "Directory to search. Defaults to the current working directory.");
          ("hidden",
            boolean_schema
              "Include hidden files and directories (default: false).");
          ( "limit",
            integer_schema
              "Maximum number of matching files to return (default: 100)" );
        ]
        [ "pattern" ] );
    ( "grep",
      schema
        [
          ("pattern",
            string_schema
              "Regular expression or literal text to match in file contents.");
          ("path",
            string_schema
              "File or directory to search. Defaults to the current working \
               directory.");
          ("include",
            string_schema
              "Glob pattern to filter files (for example, \"*.js\" or \
               \"*.{ts,tsx}\")");
          ( "literal",
            boolean_schema
              "Treat `pattern` as exact text instead of a regular expression \
               (default: false). When true, alternation (`|`) and other regex \
               operators are matched literally; omit `literal` for regex \
               searches." );
          ("caseSensitive",
            boolean_schema "Use case-sensitive matching (default: true).");
          ("limit",
            integer_schema
              "Maximum number of matching lines to return (default: 100)");
        ]
        [ "pattern" ] );
    ( "edit",
      schema
        [
          ("path", string_schema "File to edit");
          ("oldString", string_schema "Exact text to find and replace");
          ("newString",
            string_schema
              "Text to replace oldString with (must differ from oldString)");
          ("replaceAll",
            boolean_schema
              "Whether to replace every occurrence of oldString. When false, \
               oldString must match exactly once. Defaults to false.");
        ]
        [ "path"; "oldString"; "newString" ] );
    ( "write",
      schema
        [
          ("path", string_schema "Path to the file to write to");
          ("content", string_schema "Content to write to the file");
        ]
        [ "path"; "content" ] );
    ( "patch",
      schema
        [
          ( "patchText",
            string_schema
              "The full patch text describing add, update, and delete operations" );
        ]
        [ "patchText" ] );
    ("shell", shell_input_schema ());
    ( "question",
      schema
        [
          ( "questions",
            Message.Object
              [
                ("type", Message.String "array");
                ("description", Message.String "Questions to ask");
                ("minItems", Message.Int 1);
                ( "items",
                  schema
                    [
                      ("question", string_schema "Complete question");
                      ( "header",
                        string_schema "Very short label (max 30 chars)" );
                      ( "options",
                        Message.Object
                          [
                            ("type", Message.String "array");
                            ( "description",
                              Message.String "Available choices" );
                            ( "items",
                              schema
                                [
                                  ( "label",
                                    string_schema
                                      "Display text (1-5 words, concise)" );
                                  ( "description",
                                    string_schema "Explanation of choice" );
                                ]
                                [ "label"; "description" ] );
                          ] );
                      ( "multiple",
                        boolean_schema "Allow selecting multiple choices" );
                    ]
                    [ "question"; "header"; "options" ] );
              ] );
        ]
        [ "questions" ] );
    ( "subagent",
      schema
        (List.map
           (fun (name, description) ->
             ( name,
               if name = "sessionID" then
                 Message.Object
                   [
                     ("type", Message.String "string");
                     ("pattern", Message.String "^ses");
                     ("description", Message.String description);
                   ]
               else string_schema description ))
           Tool_task.Subagent.field_descriptions)
        [ "agent"; "description"; "prompt" ] );
    ( "todowrite",
      schema
        [
          ( "todos",
            Message.Object
              [
                ("type", Message.String "array");
                ("description", Message.String "The updated todo list");
                ( "items",
                  schema
                    [
                      ( "content",
                        string_schema "Brief description of the task" );
                      ( "status",
                        Message.Object
                          [
                            ("type", Message.String "string");
                            ( "description",
                              Message.String
                                "Current status of the task: pending, \
                                 in_progress, completed, cancelled" );
                            ( "enum",
                              Message.Array
                                (List.map
                                   (fun v -> Message.String v)
                                   [
                                     "pending";
                                     "in_progress";
                                     "completed";
                                     "cancelled";
                                   ]) );
                          ] );
                    ]
                    [ "content"; "status" ] );
              ] );
        ]
        [ "todos" ] );
    ( "webfetch",
      schema
        [
          ("url", string_schema Tool_web.Webfetch.url_parameter);
          ( "format",
            Message.Object
              [
                ("type", Message.String "string");
                ( "description",
                  Message.String Tool_web.Webfetch.format_parameter );
                ( "enum",
                  Message.Array
                    (List.map
                       (fun v -> Message.String v)
                       [ "text"; "markdown"; "html" ]) );
              ] );
          ( "timeout",
            Message.Object
              [
                ("type", Message.String "number");
                ( "description",
                  Message.String Tool_web.Webfetch.timeout_parameter );
              ] );
        ]
        [ "url" ] );
    ( "websearch",
      schema
        [ ("query", string_schema Tool_web.Websearch.query_parameter) ]
        [ "query" ] );
    (* Namespace tools (tool/plugin/{opencode,cross-session,
       session-search,session-interrupt,artifact,mcp-resource,
       mcp-events,machine,automation}.ts), keyed by effective name. *)
    ( "opencode_session_rename",
      schema
        [
          ( "sessionID",
            patterned_string "Omit to rename the current session." "^ses" );
          ("title", non_empty_string "New session title.");
        ]
        [ "title" ] );
    ( "opencode_session_move",
      schema
        [
          ( "sessionID",
            Message.Object
              [
                ("type", Message.String "string");
                ( "description",
                  Message.String "Omit to move the current session." );
                ("pattern", Message.String "^ses");
              ] );
          ( "directory",
            Message.Object
              [
                ("type", Message.String "string");
                ( "description",
                  Message.String
                    "Destination directory, relative to the target \
                     session's directory or absolute. Supports ~." );
                ("minLength", Message.Int 1);
              ] );
        ]
        [ "directory" ] );
    ( "opencode_worktree_create",
      schema [ ("name", non_empty_string "Worktree name.") ] [ "name" ] );
    ("opencode_worktree_list", schema [] []);
    ( "opencode_worktree_remove",
      schema
        [
          ( "directory",
            Message.Object
              [
                ("type", Message.String "string");
                ( "description",
                  Message.String "Absolute path of the worktree to remove." );
                ("minLength", Message.Int 1);
              ] );
          ( "force",
            boolean_schema
              "Discard modified and untracked files. Only set this when the \
               user has confirmed forced removal." );
        ]
        [ "directory" ] );
    ( "opencode_models",
      schema
        [
          ( "query",
            string_schema "Text to search for in model names and IDs." );
          ( "provider",
            string_schema
              "Provider ID or name to filter by. Try your own provider first." );
          ( "type",
            enum_schema
              "Which kind of model to list. Defaults to \"chat\".\n\"chat\": a \
               language model (LLM). Powers sessions, agents and subagents, \
               and can call tools.\n\"image\": generates or edits images from \
               a prompt. It can't chat or call tools.\n\"video\": generates \
               videos from a prompt. It can't chat or call tools.\n\"decision\": \
               a classifier that answers questions with probabilities, for \
               the classify tool. It can't chat or call tools."
              [ "chat"; "image"; "video"; "decision" ] );
          ( "all",
            boolean_schema
              "Include older versions of each model family. By default only \
               the newest version is listed." );
          ( "limit",
            bounded_integer "Maximum number of models to return. Defaults to 20."
              (Some 1) (Some 100) );
          ( "offset",
            bounded_integer "Number of models to skip, for paging through results."
              (Some 0) None );
        ]
        [] );
    ( "opencode_session_create",
      schema
        [
          ("title", non_empty_string "");
          ( "directory",
            non_empty_string
              "Existing directory for the new session, relative to this \
               session's directory or absolute. Supports ~." );
          ("agent", non_empty_string "");
          ( "model",
            non_empty_string
              "Model reference: \"providerID/modelID\" or \
               \"providerID/modelID#variant\". Defaults to this session's." );
          ("prompt", non_empty_string "");
        ]
        [] );
    ( "opencode_session_prompt",
      schema
        [
          ("sessionID", patterned_string "" "^ses");
          ("text", non_empty_string "");
          ( "queue",
            boolean_schema "Wait until the session's current work is done." );
        ]
        [ "sessionID"; "text" ] );
    ( "opencode_session_search",
      schema
        [
          ( "query",
            string_schema
              "Distinctive keywords, names, numbers or phrases. Omit to list \
               sessions." );
          ( "scope",
            enum_schema
              "Which sessions to cover: \"project\" (default) for this \
               project, \"all\" for every project."
              [ "project"; "all" ] );
          ( "sessionID",
            patterned_string "Search only inside this session, in any project."
              "^ses" );
          ( "directory",
            string_schema "Only sessions in this directory or below it." );
          ( "subagents",
            boolean_schema
              "When listing, include subagent sessions (default false). \
               Searches include them by default." );
          ( "limit",
            integer_schema
              "Max sessions. Default 5 when searching (max 20), 20 when \
               listing (max 100)." );
          ( "offset",
            bounded_integer "When listing, skip this many sessions." (Some 0)
              None );
        ]
        [] );
    ( "opencode_session_read",
      schema
        [
          ("sessionID", patterned_string "Session to read." "^ses");
          ( "messageID",
            patterned_string
              "Anchor message, from session.search or a cursor. Omit to start \
               from the newest or oldest message."
              "^msg_" );
          ( "direction",
            enum_schema
              "Which messages to read relative to the anchor (default \
               \"around\"). Without messageID, \"around\" and \"before\" read \
               the newest messages and \"after\" the oldest."
              [ "around"; "before"; "after" ] );
          ( "limit",
            integer_schema "Number of messages. Default 7, at most 50." );
          ( "full",
            boolean_schema
              "Show each tool call's full input, output and error, and include \
               system messages. Default false." );
        ]
        [ "sessionID" ] );
    ( "opencode_session_interrupt",
      schema
        [ ("sessionID", patterned_string "The session to interrupt." "^ses") ]
        [ "sessionID" ] );
    ( "opencode_artifact_create",
      schema
        [
          ("title", string_schema "Human-readable artifact title.");
          ( "files",
            record_string_schema
              "UTF-8 file map keyed by relative path (for example index.html \
               and assets/app.js). Pass this or directory, not both." );
          ( "directory",
            string_schema
              "Folder to publish, such as a build's output. Dotfiles and \
               node_modules are skipped. Pass this or files, not both." );
          ( "entry",
            string_schema
              "Entry file path relative to the artifact root, or to the assets \
               folder with artifact.json. Defaults to index.html, index.md, or \
               the sole file." );
          ( "provider",
            non_empty_string
              "Artifact provider ID to override the default provider for this \
               request." );
          ( "visibility",
            enum_schema
              "Who can open it: one of the provider's audiences. Defaults to \
               the provider's default audience."
              [ "local"; "private"; "public" ] );
        ]
        [ "title" ] );
    ( "opencode_artifact_read",
      schema [ ("id", patterned_string "Artifact ID (art_...) to read." "^art_") ] [ "id" ] );
    ( "opencode_artifact_update",
      schema
        [
          ("id", patterned_string "Artifact ID (art_...) to update." "^art_");
          ( "title",
            string_schema "Updated title, or omit to keep the current title." );
          ( "files",
            record_string_schema
              "Replacement UTF-8 file map keyed by relative path. Pass this or \
               directory, not both." );
          ( "directory",
            string_schema
              "Folder to publish, such as a build's output. Dotfiles and \
               node_modules are skipped. Pass this or files, not both." );
          ("entry", string_schema "Updated entry file path.");
        ]
        [ "id" ] );
    ( "opencode_artifact_delete",
      schema [ ("id", patterned_string "Artifact ID (art_...) to delete." "^art_") ] [ "id" ] );
    ( "opencode_list_mcp_resources",
      schema
        [
          ( "server",
            string_schema "MCP server name as configured. Omit to list every server." );
        ]
        [] );
    ( "opencode_read_mcp_resource",
      schema
        [
          ("server", string_schema "The server field of the discovered resource.");
          ( "uri",
            string_schema
              "Exact resource URI from discovery, an expanded uriTemplate, or \
               the user." );
        ]
        [ "server"; "uri" ] );
    ( "opencode_list_mcp_events",
      schema [ ("server", string_schema "MCP server name as configured") ]
        [ "server" ] );
    ("machine_list", schema [] []);
    ( "machine_copy",
      schema
        [
          ( "from",
            string_schema
              "The file to read: a machine path such as `gpu:~/data.bin`, or \
               on this server such as `/tmp/data.bin`." );
          ( "to",
            string_schema
              "Where it goes: on a machine such as `pro:/srv/data.bin`, or on \
               this server such as `/tmp/data.bin` (or `local:~/data.bin`). Its \
               directory must exist; a file there is replaced." );
        ]
        [ "from"; "to" ] );
    ( "machine_move",
      schema
        [
          ( "from",
            string_schema
              "The file to read: a machine path such as `gpu:~/data.bin`, or \
               on this server such as `/tmp/data.bin`." );
          ( "to",
            string_schema
              "Where it goes: on a machine such as `pro:/srv/data.bin`, or on \
               this server such as `/tmp/data.bin` (or `local:~/data.bin`). Its \
               directory must exist; a file there is replaced." );
        ]
        [ "from"; "to" ] );
    ( "machine_forward",
      schema
        [
          ( "from",
            object_schema "The machine and loopback port to listen on"
              [
                ( "machine",
                  patterned_string "" "^[a-z][a-z0-9-]{1,62}$" );
                ("port", bounded_integer "" (Some 1) (Some 65535));
              ]
              [ "machine"; "port" ] );
          ( "to",
            object_schema "The machine and loopback port each connection reaches"
              [
                ( "machine",
                  patterned_string "" "^[a-z][a-z0-9-]{1,62}$" );
                ("port", bounded_integer "" (Some 1) (Some 65535));
              ]
              [ "machine"; "port" ] );
        ]
        [ "from"; "to" ] );
    ( "machine_unforward",
      schema [ ("id", string_schema "The id `machine.forward` returned") ]
        [ "id" ] );
    ( "automation_create",
      schema
        [
          ("name", non_empty_string "A short label shown in lists.");
          ( "trigger",
            automation_trigger_schema
              "When it runs: { type: \"at\", at: \"in 20 minutes\" | \
               \"2026-10-27T09:00\" }, { type: \"every\", every: \"1 hour\" } or \
               { type: \"cron\", cron: \"0 9 * * 1-5\" }, each with an optional \
               tz. Or { type: \"event\", server, event, args? } for a \
               connected MCP server advertising push delivery." );
          ( "action",
            automation_action_schema
              "What it does: { type: \"prompt\", prompt, to? } sends a prompt; \
               { type: \"code\", code, args? } runs Code Mode; { type: \
               \"shell\", command } runs a fixed shell command." );
          ( "expires",
            string_schema
              "When it stops for good: an instant, a wall-clock time in tz, or \
               \"in 8 hours\"." );
          ( "timeout",
            string_schema
              "Max run duration for code and shell only, like \"10 minutes\" \
               (no limit if unset)." );
          ( "state",
            any_schema
              "Initial JSON state (`input.state` for code actions). Defaults \
               to `null`." );
        ]
        [ "name"; "trigger"; "action" ] );
    ( "automation_update",
      schema
        [
          ("id", patterned_string "Automation id from automation.list." "^aut_");
          ("name", non_empty_string "A short label shown in lists.");
          ( "trigger",
            automation_trigger_schema
              "When it runs: { type: \"at\", at: \"in 20 minutes\" | \
               \"2026-10-27T09:00\" }, { type: \"every\", every: \"1 hour\" } or \
               { type: \"cron\", cron: \"0 9 * * 1-5\" }, each with an optional \
               tz. Or { type: \"event\", server, event, args? } for a \
               connected MCP server advertising push delivery." );
          ( "action",
            automation_action_schema
              "What it does: { type: \"prompt\", prompt, to? } sends a prompt; \
               { type: \"code\", code, args? } runs Code Mode; { type: \
               \"shell\", command } runs a fixed shell command." );
          ( "expires",
            string_or_false_schema
              "When it stops for good: an instant, a wall-clock time in tz, \
               \"in 8 hours\", or false to remove." );
          ( "timeout",
            string_or_false_schema
              "Max run duration for code and shell only, like \"10 minutes\", \
               or false to remove." );
          ( "state",
            any_schema
              "Replace saved JSON state (`input.state` for code actions). Pass \
               `null` to reset." );
        ]
        [ "id" ] );
    ("automation_list", schema [] []);
    ( "automation_pause",
      schema [ ("id", string_schema "Automation id from automation.list.") ]
        [ "id" ] );
    ( "automation_resume",
      schema [ ("id", string_schema "Automation id from automation.list.") ]
        [ "id" ] );
    ( "automation_delete",
      schema [ ("id", string_schema "Automation id from automation.list.") ]
        [ "id" ] );
    ( "skill",
      schema
        [ ("id", string_schema Tool_hooks.Skill.input_description) ]
        [ "id" ] );
    ("wait", schema [] []);
    ( "cancel",
      schema
        [
          ( "ids",
            Message.Object
              [
                ("type", Message.String "array");
                ( "description",
                  Message.String Tool_hooks.Cancel.input_description );
                ("minItems", Message.Int 1);
                ( "items",
                  Message.Object [ ("type", Message.String "string") ] );
              ] );
        ]
        [ "ids" ] );
    ( "request_secret",
      schema
        [
          ( "name",
            Message.Object
              [
                ("type", Message.String "string");
                ( "description",
                  Message.String Tool_hooks.Env_secret.name_description );
                ("pattern", Message.String "^[A-Z_][A-Z0-9_]*$");
                ("minLength", Message.Int 1);
                ("maxLength", Message.Int 128);
              ] );
          ("reason", string_schema Tool_hooks.Env_secret.reason_description);
          ( "scope",
            Message.Object
              [
                ("type", Message.String "string");
                ( "description",
                  Message.String Tool_hooks.Env_secret.scope_description );
                ( "enum",
                  Message.Array
                    [ Message.String "global"; Message.String "project" ] );
              ] );
        ]
        [ "name" ] );
    ("generate_image", media_schema Tool_media.Image.field_descriptions);
    ("generate_video", media_schema Tool_media.Video.field_descriptions);
    ( "cd",
      schema
        [
          ( "path",
            Message.Object
              [
                ( "type",
                  Message.Array
                    [ Message.String "string"; Message.String "null" ] );
                ( "description",
                  Message.String Tool_cd_classify.Cd.path_description );
              ] );
        ]
        [ "path" ] );
    ( "classify",
      schema
        [
          ( "input",
            Message.Object
              [
                ( "description",
                  Message.String Tool_cd_classify.Classify.input_description );
                ( "anyOf",
                  Message.Array
                    [
                      Message.Object [ ("type", Message.String "string") ];
                      Message.Object
                        [
                          ("type", Message.String "array");
                          ("minItems", Message.Int 1);
                          ( "items",
                            Message.Object
                              [
                                ( "anyOf",
                                  Message.Array
                                    [
                                      schema
                                        [
                                          ( "type",
                                            Message.Object
                                              [
                                                ( "const",
                                                  Message.String "text" );
                                              ] );
                                          ("text", string_schema "");
                                        ]
                                        [ "type"; "text" ];
                                      schema
                                        [
                                          ( "type",
                                            Message.Object
                                              [
                                                ( "const",
                                                  Message.String "json" );
                                              ] );
                                          ("value", any_schema "");
                                        ]
                                        [ "type"; "value" ];
                                    ] );
                              ] );
                        ];
                      Message.Object [ ("type", Message.String "object") ];
                    ] );
              ] );
          ( "questions",
            Message.Object
              [
                ("type", Message.String "array");
                ("minItems", Message.Int 1);
                ( "description",
                  Message.String
                    Tool_cd_classify.Classify.questions_description );
                ( "items",
                  Message.Object
                    [
                      ( "anyOf",
                        Message.Array
                          [
                            schema
                              [
                                ( "type",
                                  Message.Object
                                    [ ("const", Message.String "predicate") ]
                                );
                                ("name", string_schema "");
                                ("instructions", string_schema "");
                                ( "criteria",
                                  object_schema ""
                                    [
                                      ("true", string_schema "");
                                      ("false", string_schema "");
                                    ]
                                    [] );
                              ]
                              [ "type"; "name"; "instructions" ];
                            schema
                              [
                                ( "type",
                                  Message.Object
                                    [ ("const", Message.String "choice") ] );
                                ("name", string_schema "");
                                ("instructions", string_schema "");
                                ( "choices",
                                  Message.Object
                                    [
                                      ("type", Message.String "array");
                                      ("minItems", Message.Int 1);
                                      ( "items",
                                        schema
                                          [
                                            ( "value",
                                              Message.Object
                                                [
                                                  ( "anyOf",
                                                    Message.Array
                                                      [
                                                        Message.Object
                                                          [
                                                            ( "type",
                                                              Message.String
                                                                "string" );
                                                          ];
                                                        Message.Object
                                                          [
                                                            ( "type",
                                                              Message.String
                                                                "boolean" );
                                                          ];
                                                        Message.Object
                                                          [
                                                            ( "type",
                                                              Message.String
                                                                "number" );
                                                          ];
                                                      ] );
                                                ] );
                                            ("description", string_schema "");
                                          ]
                                          [ "value" ] );
                                    ] );
                              ]
                              [ "type"; "name"; "instructions"; "choices" ];
                            schema
                              [
                                ( "type",
                                  Message.Object
                                    [ ("const", Message.String "score") ] );
                                ("name", string_schema "");
                                ("instructions", string_schema "");
                                ( "levels",
                                  Message.Object
                                    [
                                      ("type", Message.String "array");
                                      ("minItems", Message.Int 1);
                                      ( "items",
                                        schema
                                          [
                                            ("label", string_schema "");
                                            ("description", string_schema "");
                                          ]
                                          [ "label" ] );
                                    ] );
                              ]
                              [ "type"; "name"; "instructions"; "levels" ];
                          ] );
                    ] );
              ] );
          ( "model",
            string_schema Tool_cd_classify.Classify.model_description );
        ]
        [ "input"; "questions" ] );
  ]

(* Structured output schemas (tool/plugin/*.ts Output), feeding
   the Code Mode catalog signatures. Descriptions stripped in the
   original (withoutDescriptions) stay absent here. *)
let tool_output_schemas =
  let str = Message.Object [ ("type", Message.String "string") ] in
  let bool = Message.Object [ ("type", Message.String "boolean") ] in
  let num = Message.Object [ ("type", Message.String "number") ] in
  let int = Message.Object [ ("type", Message.String "integer") ] in
  (* PositiveInt *)
  let positive_int =
    Message.Object
      [
        ("type", Message.String "integer");
        ("exclusiveMinimum", Message.Int 0);
      ]
  in
  let next description =
    Message.Object
      [
        ("type", Message.String "integer");
        ("exclusiveMinimum", Message.Int 0);
        ("description", Message.String description);
      ]
  in
  let nullable t =
    Message.Object
      [ ("anyOf", Message.Array [ t; Message.Object [ ("type", Message.String "null") ] ]) ]
  in
  let arr items =
    Message.Object
      [ ("type", Message.String "array"); ("items", items) ]
  in
  let obj fields required = schema fields required in
  [
    ( "read",
      Message.Object
        [
          ( "anyOf",
            Message.Array
              [
                obj
                  [
                    ("type", Message.Object [ ("const", Message.String "text") ]);
                    ("offset", positive_int);
                    ( "next",
                      next
                        "The line to continue reading from. Absent when the \
                         content reaches the end of the file." );
                    ("content", str);
                  ]
                  [ "type"; "offset"; "content" ];
                obj
                  [
                    ( "type",
                      Message.Object [ ("const", Message.String "directory") ] );
                    ( "next",
                      next
                        "The entry to continue reading from. Absent when the \
                         listing reaches the last entry." );
                    ("entries", arr str);
                  ]
                  [ "type"; "entries" ];
                obj
                  [
                    ("type", Message.Object [ ("const", Message.String "media") ]);
                    ("uri", str);
                    ("mime", str);
                    ("name", str);
                  ]
                  [ "type"; "uri"; "mime"; "name" ];
              ] );
        ] );
    ( "glob",
      arr
        (obj
           [
             ("path", str);
             ( "type",
               Message.Object
                 [
                   ( "anyOf",
                     Message.Array
                       [
                         Message.Object
                           [ ("const", Message.String "file") ];
                         Message.Object
                           [ ("const", Message.String "directory") ];
                       ] );
                 ] );
           ]
           [ "path"; "type" ]) );
    ( "grep",
      arr
        (obj
           [
             ("entry", obj [ ("path", str); ("type", str) ] [ "path"; "type" ]);
             ("line", int);
             ("offset", int);
             ("text", str);
             ( "submatches",
               arr (obj [ ("text", str); ("start", int); ("end", int) ] [ "text"; "start"; "end" ]) );
           ]
           [ "entry"; "line"; "offset"; "text"; "submatches" ]) );
    ("edit", str);
    ("write", str);
    ( "patch",
      Message.Object
        [
          ("type", Message.String "object");
          ("additionalProperties", Message.Bool false);
        ] );
    ( "shell",
      obj
        [
          ("output", str);
          ("exitCode", nullable int);
          ("truncated", bool);
          ("wallTimeSeconds", num);
          ("shellID", str);
          ("signal", str);
          ("killed", str);
          ("fullOutputPath", str);
          ("pid", int);
        ]
        [ "output"; "exitCode"; "truncated"; "wallTimeSeconds" ] );
    (* Output items: only url is required; title/content/published
       are optional (websearch.ts Output). *)
    ("websearch", arr (obj [ ("url", str); ("title", str); ("content", str); ("published", num) ] [ "url" ]));
    ("webfetch", obj [ ("contentType", str); ("output", str) ] [ "contentType"; "output" ]);
    ("question", obj [ ("answers", arr (arr str)) ] [ "answers" ]);
    ( "subagent",
      obj
        [
          ("sessionID", str);
          ( "status",
            Message.Object [ ("const", Message.String "running") ] );
          ("output", str);
        ]
        [ "sessionID"; "status"; "output" ] );
    ( "todowrite",
      obj
        [
          ( "todos",
            arr (obj [ ("content", str); ("status", str) ] [ "content"; "status" ]) );
        ]
        [ "todos" ] );
    ("skill", obj [ ("directory", str); ("content", str) ] [ "directory"; "content" ]);
    ("wait", str);
    ("cancel", str);
    ( "request_secret",
      obj
        [
          ("name", str);
          ( "status",
            Message.Object
              [
                ("type", Message.String "string");
                ( "enum",
                  Message.Array
                    [
                      Message.String "already_set";
                      Message.String "set";
                    ] );
              ] );
          ( "scope",
            Message.Object
              [
                ("type", Message.String "string");
                ( "enum",
                  Message.Array
                    [ Message.String "global"; Message.String "project" ] );
              ] );
        ]
        [ "name"; "status"; "scope" ] );
    ( "cd",
      obj [ ("cwd", nullable str); ("environment", nullable str) ]
        [ "cwd"; "environment" ] );
    ( "classify",
      Message.Object
        [
          ("type", Message.String "object");
          ( "additionalProperties",
            Message.Object
              [
                ( "anyOf",
                  Message.Array
                    [
                      obj
                        [
                          ( "type",
                            Message.Object
                              [ ("const", Message.String "predicate") ] );
                          ("probability", num);
                        ]
                        [ "type"; "probability" ];
                      obj
                        [
                          ( "type",
                            Message.Object
                              [ ("const", Message.String "choice") ] );
                          ( "choice",
                            Message.Object
                              [
                                ( "anyOf",
                                  Message.Array [ str; bool; num ] );
                              ] );
                          ( "probabilities",
                            arr
                              (obj
                                 [
                                   ( "value",
                                     Message.Object
                                       [
                                         ( "anyOf",
                                           Message.Array [ str; bool; num ] );
                                       ] );
                                   ("probability", num);
                                 ]
                                 [ "value"; "probability" ]) );
                          ("confidence", num);
                        ]
                        [ "type"; "choice"; "probabilities"; "confidence" ];
                      obj
                        [
                          ( "type",
                            Message.Object
                              [ ("const", Message.String "score") ] );
                          ("score", num);
                          ( "probabilities",
                            arr
                              (obj
                                 [
                                   ("value", int);
                                   ("label", str);
                                   ("probability", num);
                                 ]
                                 [ "value"; "label"; "probability" ]) );
                          ("confidence", num);
                        ]
                        [ "type"; "score"; "probabilities"; "confidence" ];
                      obj
                        [
                          ( "type",
                            Message.Object
                              [ ("const", Message.String "error") ] );
                          ("reason", str);
                          ("message", str);
                        ]
                        [ "type"; "reason" ];
                    ] );
              ] );
        ] );
    ("generate_image", str);
    ("generate_video", str);
    ( "opencode_session_rename",
      obj [ ("sessionID", str); ("title", str) ] [ "sessionID"; "title" ] );
    ( "opencode_session_move",
      obj [ ("sessionID", str); ("directory", str) ]
        [ "sessionID"; "directory" ] );
    ("opencode_worktree_create", obj [ ("directory", str) ] [ "directory" ]);
    ( "opencode_worktree_list",
      obj
        [
          ( "worktrees",
            arr (obj [ ("directory", str); ("strategy", str) ] [ "directory" ]) );
        ]
        [ "worktrees" ] );
    ( "opencode_worktree_remove",
      obj [ ("directory", str); ("removed", bool) ] [ "directory"; "removed" ] );
    ( "opencode_models",
      obj
        [
          ( "providers",
            arr
              (obj
                 [
                   ("id", str);
                   ("name", str);
                   ( "models",
                     arr
                       (obj
                          [
                            ("id", str);
                            ("name", str);
                            ("released", str);
                            ("variants", arr str);
                            ( "cost",
                              obj
                                [
                                  ("input", num);
                                  ("output", num);
                                  ("cacheRead", num);
                                  ("cacheWrite", num);
                                ]
                                [] );
                            ( "status",
                              Message.Object
                                [
                                  ("type", Message.String "string");
                                  ( "enum",
                                    Message.Array
                                      [
                                        Message.String "active";
                                        Message.String "alpha";
                                        Message.String "beta";
                                        Message.String "deprecated";
                                      ] );
                                ] );
                          ]
                          [ "id"; "name" ]) );
                 ]
                 [ "id"; "name"; "models" ]) );
          ("total", int);
          ("next", nullable int);
        ]
        [ "providers"; "total"; "next" ] );
    ( "opencode_session_create",
      obj [ ("sessionID", str); ("directory", str) ]
        [ "sessionID"; "directory" ] );
    ("opencode_session_prompt", obj [ ("delivered", bool) ] [ "delivered" ]);
    ( "opencode_session_search",
      obj
        [
          ("next", int);
          ( "results",
            arr
              (obj
                 [
                   ("sessionID", str);
                   ("title", str);
                   ("directory", str);
                   ("updated", str);
                   ("messageID", str);
                   ("type", str);
                   ("snippet", str);
                 ]
                 [ "sessionID"; "title"; "directory"; "updated" ]) );
          ( "sessions",
            arr
              (obj
                 [
                   ("sessionID", str);
                   ("title", str);
                   ("directory", str);
                   ("updated", str);
                   ("parentID", str);
                   ("agent", str);
                 ]
                 [ "sessionID"; "title"; "directory"; "updated" ]) );
        ]
        [] );
    ( "opencode_session_read",
      obj
        [
          ( "session",
            obj
              [
                ("sessionID", str);
                ("title", str);
                ("directory", str);
                ("updated", str);
                ("parentID", str);
                ("agent", str);
              ]
              [ "sessionID"; "title"; "directory"; "updated" ] );
          ("older", str);
          ("newer", str);
          ( "messages",
            arr
              (obj
                 [
                   ("messageID", str);
                   ("type", str);
                   ("time", str);
                   ("text", str);
                   ( "calls",
                     arr
                       (obj
                          [
                            ("tool", str);
                            ("status", str);
                            ("input", Message.Object []);
                            ("output", Message.Object []);
                            ("error", str);
                          ]
                          [ "tool"; "status" ]) );
                 ]
                 [ "messageID"; "type"; "time" ]) );
        ]
        [ "session"; "messages" ] );
    ("opencode_session_interrupt", str);
    ( "opencode_artifact_create",
      obj
        [
          ("id", str);
          ("provider", str);
          ("sessionID", str);
          ("title", str);
          ("entry", str);
          ("url", str);
          ( "visibility",
            Message.Object
              [
                ("type", Message.String "string");
                ( "enum",
                  Message.Array
                    [
                      Message.String "local";
                      Message.String "private";
                      Message.String "public";
                    ] );
              ] );
          ( "time",
            obj [ ("created", num); ("updated", num) ] [ "created"; "updated" ] );
        ]
        [ "id"; "provider"; "title"; "entry"; "url"; "time" ] );
    ( "opencode_artifact_update",
      obj
        [
          ("id", str);
          ("provider", str);
          ("sessionID", str);
          ("title", str);
          ("entry", str);
          ("url", str);
          ( "visibility",
            Message.Object
              [
                ("type", Message.String "string");
                ( "enum",
                  Message.Array
                    [
                      Message.String "local";
                      Message.String "private";
                      Message.String "public";
                    ] );
              ] );
          ( "time",
            obj [ ("created", num); ("updated", num) ] [ "created"; "updated" ] );
        ]
        [ "id"; "provider"; "title"; "entry"; "url"; "time" ] );
    ( "opencode_artifact_read",
      obj
        [
          ( "info",
            obj
              [
                ("id", str);
                ("provider", str);
                ("sessionID", str);
                ("title", str);
                ("entry", str);
                ("url", str);
                ("visibility", str);
                ( "time",
                  obj [ ("created", num); ("updated", num) ]
                    [ "created"; "updated" ] );
              ]
              [ "id"; "provider"; "title"; "entry"; "url"; "time" ] );
          ( "files",
            Message.Object
              [
                ("type", Message.String "object");
                ("additionalProperties", str);
              ] );
          ( "omitted",
            Message.Object
              [
                ("type", Message.String "object");
                ("additionalProperties", num);
              ] );
          ( "source",
            Message.Object
              [
                ("type", Message.String "string");
                ( "enum",
                  Message.Array
                    [ Message.String "live"; Message.String "snapshot" ] );
              ] );
        ]
        [ "info"; "files"; "omitted"; "source" ] );
    ( "opencode_artifact_delete",
      obj [ ("id", str); ("deleted", bool) ] [ "id"; "deleted" ] );
    ( "opencode_list_mcp_resources",
      obj
        [
          ( "resources",
            arr
              (obj
                 [
                   ("server", str);
                   ("name", str);
                   ("uri", str);
                   ("description", str);
                   ("mimeType", str);
                 ]
                 [ "server"; "name"; "uri" ]) );
          ( "templates",
            arr
              (obj
                 [
                   ("server", str);
                   ("name", str);
                   ("uriTemplate", str);
                   ("description", str);
                   ("mimeType", str);
                 ]
                 [ "server"; "name"; "uriTemplate" ]) );
        ]
        [ "resources"; "templates" ] );
    ( "opencode_read_mcp_resource",
      obj
        [
          ("server", str);
          ("uri", str);
          ( "contents",
            arr
              (Message.Object
                 [
                   ( "anyOf",
                     Message.Array
                       [
                         obj
                           [
                             ("type", const_schema "text");
                             ("uri", str);
                             ("text", str);
                             ("mimeType", str);
                           ]
                           [ "type"; "uri"; "text" ];
                         obj
                           [
                             ("type", const_schema "blob");
                             ("uri", str);
                             ("blob", str);
                             ("mimeType", str);
                           ]
                           [ "type"; "uri"; "blob" ];
                       ] );
                 ]) );
        ]
        [ "server"; "uri"; "contents" ] );
    ( "opencode_list_mcp_events",
      obj
        [
          ( "events",
            arr
              (obj
                 [
                   ("server", str);
                   ("event", str);
                   ("description", str);
                   ("args", Message.Object []);
                   ("data", Message.Object []);
                 ]
                 [ "server"; "event" ]) );
        ]
        [ "events" ] );
    ( "machine_list",
      obj
        [
          ( "machines",
            arr
              (obj
                 [
                   ("id", str);
                   ( "status",
                     Message.Object
                       [
                         ("type", Message.String "string");
                         ( "enum",
                           Message.Array
                             [
                               Message.String "unpaired";
                               Message.String "offline";
                               Message.String "online";
                               Message.String "incompatible";
                             ] );
                       ] );
                 ]
                 [ "id"; "status" ]) );
        ]
        [ "machines" ] );
    ("machine_copy", obj [ ("from", str); ("to", str) ] [ "from"; "to" ]);
    ("machine_move", obj [ ("from", str); ("to", str) ] [ "from"; "to" ]);
    ("machine_forward", obj [ ("id", str) ] [ "id" ]);
    ("machine_unforward", obj [ ("removed", bool) ] [ "removed" ]);
    ( "automation_create",
      obj
        [
          ("id", str);
          ("name", str);
          ("trigger", automation_trigger_schema "");
          ("tz", str);
          ("action", automation_action_schema "");
          ("status", str);
          ("nextDueAt", str);
          ("expires", str);
          ("timeout", str);
          ("runCount", int);
          ("lastRunAt", str);
          ("lastOutcome", str);
          ("lastOutput", str);
          ("state", Message.Object []);
        ]
        [ "id"; "name"; "trigger"; "tz"; "action"; "status"; "runCount" ] );
    ( "automation_update",
      obj
        [
          ("id", str);
          ("name", str);
          ("trigger", automation_trigger_schema "");
          ("tz", str);
          ("action", automation_action_schema "");
          ("status", str);
          ("nextDueAt", str);
          ("expires", str);
          ("timeout", str);
          ("runCount", int);
          ("lastRunAt", str);
          ("lastOutcome", str);
          ("lastOutput", str);
          ("state", Message.Object []);
        ]
        [ "id"; "name"; "trigger"; "tz"; "action"; "status"; "runCount" ] );
    ( "automation_pause",
      obj
        [
          ("id", str);
          ("name", str);
          ("trigger", automation_trigger_schema "");
          ("tz", str);
          ("action", automation_action_schema "");
          ("status", str);
          ("nextDueAt", str);
          ("expires", str);
          ("timeout", str);
          ("runCount", int);
          ("lastRunAt", str);
          ("lastOutcome", str);
          ("lastOutput", str);
          ("state", Message.Object []);
        ]
        [ "id"; "name"; "trigger"; "tz"; "action"; "status"; "runCount" ] );
    ( "automation_resume",
      obj
        [
          ("id", str);
          ("name", str);
          ("trigger", automation_trigger_schema "");
          ("tz", str);
          ("action", automation_action_schema "");
          ("status", str);
          ("nextDueAt", str);
          ("expires", str);
          ("timeout", str);
          ("runCount", int);
          ("lastRunAt", str);
          ("lastOutcome", str);
          ("lastOutput", str);
          ("state", Message.Object []);
        ]
        [ "id"; "name"; "trigger"; "tz"; "action"; "status"; "runCount" ] );
    ( "automation_list",
      obj
        [
          ("now", str);
          ( "automations",
            arr
              (obj
                 [
                   ("id", str);
                   ("name", str);
                   ("trigger", automation_trigger_schema "");
                   ("tz", str);
                   ("action", automation_action_schema "");
                   ("status", str);
                   ("nextDueAt", str);
                   ("expires", str);
                   ("timeout", str);
                   ("runCount", int);
                   ("lastRunAt", str);
                   ("lastOutcome", str);
                   ("lastOutput", str);
                   ("state", Message.Object []);
                 ]
                 [
                   "id";
                   "name";
                   "trigger";
                   "tz";
                   "action";
                   "status";
                   "runCount";
                 ]) );
        ]
        [ "now"; "automations" ] );
    ( "automation_delete",
      obj [ ("id", str); ("removed", bool) ] [ "id"; "removed" ] );
  ]


let direct_tool ?description ?(wait = false) ?(subagent_join = false)
    ?shell_name (definition : Tool_loop.definition) : Provider_openai.tool =
  let wire =
    List.find_opt (fun (name, _, _) -> name = definition.name) Tool_wire.overrides
  in
  {
    Provider_openai.name = definition.name;
    description =
      (match (description, wire) with
      | Some description, _ -> description
      | None, _ when definition.name = "shell" ->
          (* Named for the selected compatible shell and OS;
             persistent adds the cleanup sentence. *)
          Tool_bash.description
            ~shell:
              (Option.value shell_name
                 ~default:(Shell_select.name (Tool_bash.select_shell ())))
            ~persistent:subagent_join ()
      | None, Some (_, description, _) -> description
      | None, None -> definition.description);
    input_schema =
      (if definition.name = "shell" then
         shell_input_schema ~wait ~persistent:subagent_join ()
       else
         match wire with
         | Some (_, _, schema) -> schema
         | None ->
             Option.value
               (List.assoc_opt definition.name tool_schemas)
               ~default:(schema [] []));
    async_ = definition.async_;
    native = definition.native;
    freeform = definition.freeform;
  }

(* Code Mode execute definition (codemode/tool.ts create): appended
   after the direct tools in Tool.snapshot definitions. *)
let execute_tool ?(mode = Codemode.plain_mode) ?(wait = false)
    ?(gates = Tool_namespace.all_gates) ?artifact_description
    ?(image = false) ?(video = false) ?(machines = false)
    ?(decision = false) ?(hidden = []) ?(denied_actions = [])
    ?(extra_entries = []) ?(subagent_join = false)
    ?(codemode_shell_timeout = false) ?shell_name ?(local = true)
    ?(local_id = true) () : Provider_openai.tool =
  let entries =
    Codemode_exec.registry_entries ~mode ~input_schemas:tool_schemas
      ~output_schemas:tool_output_schemas ~gates ?artifact_description
      ~image ~video ~machines ~decision ~hidden ~denied_actions
      ~extra_entries ~subagent_join ~codemode_shell_timeout ?shell_name
      ~local ~local_id ()
  in
  let definition = Codemode_exec.definition ~mode ~wait ~entries () in
  if mode = Codemode.plain_mode && not wait then
    match
      List.find_opt (fun (name, _, _) -> name = "execute") Tool_wire.overrides
    with
    | Some (_, description, input_schema) ->
        {
          Provider_openai.name = "execute";
          description;
          input_schema;
          async_ = None;
          native = None;
          freeform = None;
        }
    | None ->
        {
          Provider_openai.name = definition.name;
          description = definition.description;
          input_schema = Codemode_exec.input_schema ~mode ();
          async_ = None;
          native = None;
          freeform = None;
        }
  else
    {
      Provider_openai.name = definition.name;
      description = definition.description;
      input_schema = Codemode_exec.input_schema ~mode ();
      async_ = None;
      native = None;
      freeform = None;
    }

(* structured_output (tool/plugin/codemode-agents.ts): codemode:false
   direct tool, shown only to an agent() child with a schema, whose
   own schema replaces the registered {type:object} input through
   the context hook. *)
let structured_output_description =
  "Return your final result to the script that started you. Call it once when your work is done; your turn ends immediately once the result is accepted."

let structured_output_tool schema : Provider_openai.tool =
  {
    Provider_openai.name = "structured_output";
    description = structured_output_description;
    input_schema = schema;
    async_ = None;
    native = None;
    freeform = None;
  }

(* Tool.snapshot definitions (tool.ts snapshot + tool/model-policy.ts
   + session/context.ts): hidden tools and policy-denied actions are
   dropped; codemode tools go to the execute catalog when execute is
   reachable, direct otherwise; direct tools sorted by name, then
   execute. todowrite registers only under the todo flag; websearch
   is hidden without a search integration and full codemode hides
   glob/grep/webfetch; the model policy hides patch or edit/write.
   subagent is hidden when delegation is unavailable ([delegate]
   false: policy-denied or depth reached). structured_output joins
   the direct tools only when [structured_schema] is present. *)
(* Simulated codemode entries from the latest model_tools call:
   the system-prompt catalog renders from the same inventory, so
   a Drive-registered tool is discoverable inside execute. *)
let simulated_catalog_entries : Codemode_exec.tool_entry list ref = ref []

(* Hidden / whole-tool-denied names from the latest model_tools
   call, for the same catalog render: tool.ts snapshot drops them
   from the Code Mode inventory, not just the direct table. *)
let catalog_hidden : string list ref = ref []
let catalog_local : (bool * bool) ref = ref (true, true)
let catalog_denied_actions : string list ref = ref []

let model_tools ?(mode = Codemode.plain_mode) ?(wait = false)
    ?structured_schema ?(execute_denied = false) ?(todo_enabled = false)
    ?(websearch = false) ?(env_secrets = false) ?(subagent_join = false)
    ?subagent_description ?model ?(delegate = true) ?(hidden = [])
    ?(denied_actions = []) ?(gates = Tool_namespace.all_gates)
    ?artifact_description ?(image = false) ?(video = false)
    ?(machines = false) ?(decision = false) ?(simulated = [])
    ?(codemode_shell_timeout = false) ?shell_name ?(local = true)
    ?(local_id = true) () =
  let policy_hidden =
    Codemode.model_tools_hidden ?model ~websearch ~full_codemode:mode.full ()
  in
  (* wait registers only when waitOffered ([wait] here), cancel
     only under full_codemode, request_secret only under the
     env_secrets flag (tool/plugin/{wait,cancel,env-secret}.ts). *)
  let hidden =
    hidden @ policy_hidden
    @ (if delegate then [] else [ "subagent" ])
    @ (if todo_enabled then [] else [ "todowrite" ])
    @ (if wait then [] else [ "wait" ])
    @ (if mode.full then [] else [ "cancel" ])
    @ (if env_secrets then [] else [ "request_secret" ])
    (* generate_image/generate_video register only while a model of
       their type is available and experimental.<kind>_generate is
       not false (tool/plugin/{image,video}-generate.ts). *)
    @ (if image then [] else [ "generate_image" ])
    @ (if video then [] else [ "generate_video" ])
    (* cd registers only under machines; classify only while a
       decision model is available. *)
    @ (if machines then [] else [ "cd" ])
    @ (if decision then [] else [ "classify" ])
  in
  let direct =
    Tool_loop.registry
    |> List.filter (fun (definition : Tool_loop.definition) ->
           (not (List.mem definition.name hidden))
           && (not (List.mem definition.permission_action denied_actions))
           &&
           (match Tool_namespace.find_effective definition.name with
           | Some namespace_definition ->
               Tool_namespace.enabled ~local ~local_id gates
                 namespace_definition
           | None -> true)
           &&
           match definition.codemode with
           | Tool_loop.Direct -> true
           | Tool_loop.Codemode -> execute_denied
           | Tool_loop.Full_codemode -> execute_denied || not mode.full)
    |> List.map (fun (definition : Tool_loop.definition) ->
           (* subagent description is wait/join-shaped and the
              session context hook appends available subagents. *)
           let description =
             if definition.name = "opencode_artifact_create" then
               artifact_description
             else if definition.name = "subagent" then
               Some
                 (Option.value subagent_description
                    ~default:
                      (Tool_task.Subagent.description ~wait
                         ~join:subagent_join ()))
             else None
           in
           direct_tool ?description ~wait ~subagent_join ?shell_name
             definition)
  in
  (* Simulated tools (tool.snapshot): codemode tools join the
     execute catalog unless execute is denied (then direct);
     codemode:false registrations are direct. Policy-denied
     permission actions are dropped. *)
  let simulated =
    List.filter
      (fun (_, _, _, _, permission, _, _) ->
        not (List.mem permission denied_actions))
      simulated
  in
  let simulated_direct, simulated_catalog =
    List.partition
      (fun (_, _, _, _, _, codemode, _) -> execute_denied || not codemode)
      simulated
  in
  let direct =
    direct
    @ List.map
        (fun (name, description, input_schema, _, _, _, _) ->
          {
            Provider_openai.name;
            description;
            input_schema;
            async_ = None;
            native = None;
            freeform = None;
          })
        simulated_direct
  in
  let simulated_entries =
    Codemode_exec.entries_of_schemas
      (List.map
         (fun (_, description, input_schema, output_schema, _, _,
               catalog_path) ->
           (catalog_path, description, input_schema, output_schema, false))
         simulated_catalog)
  in
  simulated_catalog_entries := simulated_entries;
  catalog_hidden := hidden;
  catalog_local := (local, local_id);
  catalog_denied_actions := denied_actions;
  let direct =
    match structured_schema with
    | Some schema -> structured_output_tool schema :: direct
    | None -> direct
  in
  let direct =
    List.sort
      (fun (a : Provider_openai.tool) (b : Provider_openai.tool) ->
        String.compare a.name b.name)
      direct
  in
  if execute_denied then direct
  else
    direct
    @ [
        execute_tool ~mode ~wait ~gates ?artifact_description ~image ~video
          ~local ~local_id
          ~machines ~decision ~hidden ~denied_actions
          ~extra_entries:simulated_entries ~subagent_join
          ~codemode_shell_timeout ?shell_name ();
      ]

let default_tools = lazy (model_tools ())

let create ~catalog ~credentials ?(getenv = Provider_env.getenv)
    ?configured_model ?recent_model ?(tools = Lazy.force default_tools) ?timeouts
    ?(curl_path = "curl") ?(app_name = "opencode") ?(app_version = "unknown")
    ?(app_channel = "unknown") ?project_id ?parent_session_id
    ?fork_session_id ?(on_event = fun _ -> ()) ?oauth_env
    ?credential_lock_dir ?persist_credential ?identity_service
    ?config_entries ?attachment_paths
    ?(catalog_gates =
      {
        Tool_namespace.machines = false;
        automations = true;
        artifacts = false;
        session_search = false;
      })
    ?(catalog_mode = Codemode.plain_mode) ?(catalog_image = true)
    ?(catalog_video = true) ?catalog_artifact_description ?catalog_state ?on_catalog_state
    ?catalog_state_on_change ?(request_kind = "primary") ?output_cap
    () =
  {
    catalog;
    credentials;
    getenv;
    configured_model;
    recent_model;
    tools;
    output_cap;
    timeouts;
    curl_path;
    app_name;
    app_version;
    app_channel;
    project_id;
    parent_session_id;
    fork_session_id;
    on_event;
    oauth_env;
    credential_lock_dir;
    persist_credential;
    identity_service;
    attachment_paths =
      (match attachment_paths with
       | Some resolver -> resolver
       | None ->
           fun history ->
             let flags =
               Server_seed.resolve_flags ~getenv ~channel:app_channel
                 (Option.value config_entries ~default:[])
             in
             if
               not
                 (match List.assoc_opt "media_blob" flags with
                  | Some state -> state.Server_seed.enabled
                  | None -> false)
             then None
             else
               let blobs =
                 (Global_paths.of_env getenv).data ^ "/blobs"
               in
               Some
                 (Media_lowering.stored_hashes history
                  |> List.filter_map (fun hash ->
                         let path = blobs ^ "/" ^ hash in
                         if Sys.file_exists path then Some (hash, path)
                         else None)));
    catalog_gates;
    catalog_mode;
    catalog_image;
    catalog_video;
    catalog_artifact_description;
    catalog_state;
    on_catalog_state;
    catalog_state_on_change;
    request_kind;
  }

(* ---------- errors ---------- *)

let make_provider_error ?code ?raw_message ?(retryable = false) ~type_
    ~message ?status ?retry_after_ms ?body ?http ?delivery () =
  Session_runner.provider_error ?code ?raw_message ~retryable ?body ?http
    ?delivery
    { Message.type_; message; status; retryAfterMs = retry_after_ms }

let no_route message =
  make_provider_error ~type_:"provider.no-route" ~message ()

let session_error_type problem =
  match problem with
  | "provider.free-limit" -> "provider.free-limit"
  | "rate-limit" -> "provider.rate-limit"
  | "quota" -> "provider.quota"
  | "context-overflow" | "payload-too-large" | "media-limit"
  | "invalid-reasoning" | "invalid-request" ->
      "provider.invalid-request"
  | "auth" -> "provider.auth"
  | "content-policy" | "content-filter" -> "provider.content-filter"
  | "internal" -> "provider.internal"
  | "unknown" -> "provider.unknown"
  | "invalid-output" | "incomplete-stream" -> "provider.invalid-output"
  | "timeout" | "network" -> "provider.transport"
  | "unsupported" -> "provider.unsupported-operation"
  | "provider-configuration" -> "unknown"
  | other -> "provider." ^ other

(* to-session-error.ts: the opencode gateway's free-usage refusal
   (429, error type FreeUsageLimitError) is its own session error,
   not a retryable paid rate limit; the wording is the original's. *)
let free_usage_limit_message =
  "Free usage limit reached. Connect a provider or subscribe to \
   OpenCode Go to keep going, or switch models."

(* to-session-error.ts tokenSharingMessages, verbatim. *)
let token_sharing_messages =
  [
    ( "subscription_sharing_user_not_eligible",
      "ChatGPT token sharing isn't available for this account. Connect \
       with an API key or choose another provider." );
    ( "subscription_sharing_usage_limit_exceeded",
      "ChatGPT usage limit reached. Check ChatGPT Settings \xe2\x86\x92 Usage \
       for details." );
    ( "subscription_sharing_workplace_individual_usage_limit_exceeded",
      "You've reached the usage limit your ChatGPT workspace admin set \
       for you. Ask them to raise it in the OpenAI Admin Console." );
    ( "subscription_sharing_usage_unavailable",
      "ChatGPT usage can't be checked right now. Try again later." );
    ( "subscription_sharing_unsupported_capability",
      "This request uses a feature ChatGPT token sharing doesn't \
       support. Remove the unsupported feature and try again." );
    ( "subscription_sharing_route_not_supported",
      "ChatGPT token sharing doesn't support this API route. Check the \
       configured endpoint and HTTP method." );
    ( "subscription_sharing_invalid_user",
      "This ChatGPT connection is no longer valid. Reconnect to ChatGPT." );
    ( "subscription_sharing_user_unavailable",
      "Your ChatGPT account is temporarily unavailable. Try again later." );
    ( "chatpass_v2_scope_not_authorized",
      "This ChatGPT connection isn't authorized for this request. \
       Reconnect to ChatGPT or choose another connection." );
    ( "chatpass_v2_invalid_authorization_context",
      "This ChatGPT connection isn't authorized for this request. \
       Reconnect to ChatGPT or choose another connection." );
  ]

let certificate_hint =
  "\n\nIf this certificate is trusted elsewhere, the OpenCode \
   background service may have started before it changed. Set the CA \
   with `opencode service set env NODE_EXTRA_CA_CERTS <pem>`, then run \
   `opencode service restart`."

let contains_exact haystack needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec go i =
    i + nlen <= hlen
    && (String.sub haystack i nlen = needle || go (i + 1))
  in
  nlen = 0 || go 0

(* The value of a JSON string field in a raw body, as the original's
   limitName and coverage pattern checks read it. *)
let body_string_field body name =
  match body with
  | None -> None
  | Some body -> (
      let needle = "\"" ^ name ^ "\"" in
      let blen = String.length body and nlen = String.length needle in
      let rec find i =
        if i + nlen > blen then None
        else if String.sub body i nlen = needle then Some (i + nlen)
        else find (i + 1)
      in
      let skip_ws i =
        let rec go i =
          if
            i < blen
            && (body.[i] = ' ' || body.[i] = '\t' || body.[i] = '\n'
               || body.[i] = '\r')
          then go (i + 1)
          else i
        in
        go i
      in
      match find 0 with
      | None -> None
      | Some after -> (
          let colon = skip_ws after in
          if colon >= blen || body.[colon] <> ':' then None
          else
            let quote = skip_ws (colon + 1) in
            if quote >= blen || body.[quote] <> '"' then None
            else
              match String.index_from_opt body (quote + 1) '"' with
              | Some close when close > quote + 1 ->
                  Some (String.sub body (quote + 1) (close - quote - 1))
              | _ -> None))

let host_of_url url =
  let authority =
    match
      let rec find i =
        if i + 3 > String.length url then None
        else if String.sub url i 3 = "://" then Some (i + 3)
        else find (i + 1)
      in
      find 0
    with
    | None -> None
    | Some start ->
        let rest = String.sub url start (String.length url - start) in
        let stop =
          List.fold_left
            (fun acc c ->
              match String.index_opt rest c with
              | Some i -> min acc i
              | None -> acc)
            (String.length rest) [ '/'; '?'; '#' ]
        in
        Some (String.sub rest 0 stop)
  in
  match authority with
  | None | Some "" -> None
  | Some authority ->
      let authority =
        match String.rindex_opt authority '@' with
        | Some i ->
            String.sub authority (i + 1) (String.length authority - i - 1)
        | None -> authority
      in
      if authority = "" then None
      else if authority.[0] = '[' then
        match String.index_opt authority ']' with
        | Some i -> Some (String.sub authority 0 (i + 1))
        | None -> Some authority
      else
        match String.index_opt authority ':' with
        | Some i -> Some (String.sub authority 0 i)
        | None -> Some authority

(* to-session-error.ts toSessionError for a provider failure: the
   session error type and message. Body markers decide the ChatGPT
   and Console quota refusals whatever the classified problem; a
   403 Go refusal reads as Go's standing; an unreachable host names
   the network; a certificate failure gains the CA hint. The
   default keeps the flat problem as the type (normalized to the
   provider.* session type downstream). *)
let session_error_of ~problem ~message ~body ~status ~code ~http =
  let body_has marker =
    match body with
    | Some body -> contains_exact body marker
    | None -> false
  in
  let body_or_code marker = body_has marker || code = Some marker in
  let token_sharing =
    List.find_map
      (fun (marker, text) -> if body_or_code marker then Some text else None)
      token_sharing_messages
  in
  let network_error =
    Session_runner.provider_error ?code ~retryable:false ?body ?http
      { Message.type_ = "network"; message; status; retryAfterMs = None }
  in
  let with_hint text =
    if problem = "network" && Session_runner.is_certificate_failure network_error
    then text ^ certificate_hint
    else text
  in
  if body_or_code "subscription_sharing_usage_limit_exceeded" then
    ( "provider.chatgpt-limit",
      Option.value token_sharing ~default:message )
  else if
    body_or_code "subscription_sharing_workplace_individual_usage_limit_exceeded"
  then
    ( "provider.chatgpt-workspace-limit",
      Option.value token_sharing ~default:message )
  else if
    problem = "auth" && status = Some 403
    &&
    match Schema_contracts.go_refusal_decode body with
    | Some refusal -> refusal.reason <> None && refusal.workspace <> None
    | None -> false
  then ("provider.go-access", with_hint message)
  else if problem = "quota" && body_has "FreeLimitGoActiveError" then
    ( "provider.go-active",
      "OpenCode Go is active. Switch to an OpenCode Go model to keep \
       going." )
  else if problem = "quota" && body_has "FreeUsageLimitError" then ("provider.free-limit", free_usage_limit_message)
  else if problem = "quota" && body_has "BudgetLimitError" then
    if body_string_field body "coverage" = Some "models" then
      ( "provider.model-budget-limit",
        "You've reached the spend limit for this model. Switch models \
         to keep going." )
    else
      ( "provider.budget-limit",
        "Workspace usage limit reached. Model use is paused until the \
         limit resets." )
  else if problem = "quota" && body_has "GoUsageLimitError" then
    let name =
      match body_string_field body "limitName" with
      | Some name -> name ^ " "
      | None -> ""
    in
    ( "provider.go-limit",
      "OpenCode Go " ^ name
      ^ "usage limit reached. Switch to a free model, or turn on Extra \
         Usage on the Go page in OpenCode Console to keep going." )
  else if problem = "network" && Session_runner.is_unreachable network_error
  then
    let host =
      match Option.bind http (fun (h : Provider_error.http_context) ->
          host_of_url h.url)
      with
      | Some host -> host
      | None -> "the provider"
    in
    ( "provider.transport",
      "Can't reach " ^ host
      ^ ". Check the network connection. (" ^ message ^ ")" )
  else
    ( problem,
      with_hint (Option.value token_sharing ~default:message) )

let error_of_transport (error : Provider_transport.error) =
  (* to-session-error.ts providerError: status is reason.http.status
     and retryAfterMs exists only on QuotaExceeded / RateLimit /
     Provider-internal reasons; other failures drop the header. *)
  let retry_after_ms =
    match error.problem with
    | "quota" | "rate-limit" | "internal" -> error.retry_after_ms
    | _ -> None
  in
  let http = error.http in
  let type_, message =
    session_error_of ~problem:error.problem ~message:error.message
      ~body:error.body ~status:error.status ~code:error.code ~http
  in
  (* The free-usage and Go-active refusals settle at once so the
     upsell surfaces; other quota refusals keep the transport's
     retryable verdict (the x-should-retry hint). *)
  let retryable =
    if type_ = "provider.free-limit" || type_ = "provider.go-active"
    then false
    else error.retryable
  in
  make_provider_error ?code:error.code ~raw_message:error.message
    ~retryable ~type_ ~message ?status:error.status ?retry_after_ms
    ?body:error.body ?http ?delivery:error.delivery ()

(* google-ai-plan http.response hook: quota/limit/eligibility
   answers are rewritten before classification (402 shown once,
   burst 429 keeps Retry-After and retries). *)
let error_of_transport_for provider_id (error : Provider_transport.error) =
  if provider_id <> "google-ai-plan" then error_of_transport error
  else
    match (error.status, error.body) with
    | Some status, Some body -> (
        let retry_after_header =
          List.find_map
            (fun (name, value) ->
              if String.lowercase_ascii name = "retry-after" then
                float_of_string_opt (String.trim value)
              else None)
            error.headers
        in
        match
          Subscription_models.Google_quota.rewrite_error ~status ~body
            ~retry_after_header
        with
        | Some (429, message, retry_after_s) ->
            make_provider_error ~retryable:true
              ~type_:"provider.rate-limit" ~message ~status:429
              ?retry_after_ms:
                (Option.map
                   (fun seconds -> int_of_float (seconds *. 1000.))
                   retry_after_s)
              ~body ?http:error.http ?delivery:error.delivery ()
        | Some (status, message, _) ->
            make_provider_error ~retryable:false ~type_:"provider.quota"
              ~message ~status ~body ?http:error.http
              ?delivery:error.delivery ()
        | None -> error_of_transport error)
    | _ -> error_of_transport error

(* ---------- JSON helpers ---------- *)

let rec message_json_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool value -> Message.Bool value
  | Json.Number text -> (
      match int_of_string_opt text with
      | Some value -> Message.Int value
      | None -> (
          match float_of_string_opt text with
          | Some value -> Message.Float value
          | None -> Message.String text))
  | Json.String value -> Message.String value
  | Json.Array values -> Message.Array (List.map message_json_of_json values)
  | Json.Object fields ->
      Message.Object
        (List.map
           (fun (name, value) -> (name, message_json_of_json value))
           fields)

let rec json_of_message_json = function
  | Message.Null -> Json.Null
  | Message.Bool value -> Json.Bool value
  | Message.Int value -> Json.Number (string_of_int value)
  | Message.Float value -> Json.Number (Printf.sprintf "%g" value)
  | Message.String value -> Json.String value
  | Message.Array values -> Json.Array (List.map json_of_message_json values)
  | Message.Object fields ->
      Json.Object
        (List.map
           (fun (name, value) -> (name, json_of_message_json value))
           fields)

let json_field name = function
  | Some json -> Json.find name json
  | None -> None

let json_string_field name json =
  Option.bind (json_field name json) Json.as_string

let json_float_field name json =
  Option.bind (json_field name json) Json.as_float

let json_int_field name json = Option.bind (json_field name json) Json.as_int

let json_bool_field name json =
  Option.bind (json_field name json) Json.as_bool

let first_some values = List.find_map Fun.id values

(* SessionAffinity + promptCacheKey: ses_<64 hex> strips prefix, then
   clamp to 64 chars (model-request.ts, shared.ts). *)
(* model.cache.ttl (session/model-request.ts) and compatibility
   cacheFormat (model-resolver.ts) from model settings. *)
let cache_policy_of_settings settings =
  match json_field "cache" settings with
  | Some cache -> (
      match json_string_field "ttl" (Some cache) with
      | Some ttl ->
          Some
            (Ai_core.Cache_policy.Object
               { tools = None; system = None; messages = None; ttl = Some ttl })
      | None -> None)
  | None -> None

let cache_explicit_of_settings settings =
  match json_string_field "cacheFormat" settings with
  | Some "alibaba" -> Some Ai_core.Cache_policy.qwen
  | Some "anthropic" ->
      Some
        (Ai_core.Cache_policy.Explicit_targets
           {
             targets = [ "tools"; "system"; "messages" ];
             max_breakpoints = None;
           })
  | _ -> None

(* shared.ts promptCacheKey: the request affinity (model-request.ts
   strips ses_ only for the ses_ + 64 hex form), clamped to 64
   characters, unicode-aware. Callers pass the affinity id; the
   strip here keeps a raw session id correct too. *)
let prompt_cache_key affinity =
  let is_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') in
  let affinity =
    if
      String.length affinity = 68
      && String.sub affinity 0 4 = "ses_"
      && String.for_all is_hex (String.sub affinity 4 64)
    then String.sub affinity 4 64
    else affinity
  in
  let rec clamp index count =
    if index >= String.length affinity || count = 64 then index
    else
      let byte = Char.code affinity.[index] in
      (* Continuation bytes do not start a character. *)
      if byte land 0xC0 = 0x80 then clamp (index + 1) count
      else clamp (index + 1) (count + 1)
  in
  let length = clamp 0 0 in
  (* The clamp stops at a character start; extend over the last
     character's continuation bytes. *)
  let rec extend index =
    if
      index < String.length affinity
      && Char.code affinity.[index] land 0xC0 = 0x80
    then extend (index + 1)
    else index
  in
  String.sub affinity 0 (extend length)

let metadata_pairs settings overlay =
  let from json =
    match json_field "metadata" json with
    | Some (Json.Object fields) ->
        let pairs =
          List.filter_map
            (fun (k, v) -> Option.map (fun v -> (k, v)) (Json.as_string v))
            fields
        in
        if pairs = [] then None else Some pairs
    | _ -> None
  in
  first_some [ from overlay; from settings ]

let string_list_field name settings overlay =
  let from json =
    match json_field name json with
    | Some (Json.Array values) ->
        let strings = List.filter_map Json.as_string values in
        if strings = [] then None else Some strings
    | _ -> None
  in
  first_some [ from overlay; from settings ]

let merge_json_options values =
  List.fold_left Models_catalog.merge_overlay None values

let merge_header_options values =
  Option.value
    (List.fold_left Models_catalog.merge_headers None values)
    ~default:[]

(* ---------- catalog selection ---------- *)

let integration_id (snapshot : Models_catalog.snapshot) =
  Option.value snapshot.provider.integration_id
    ~default:snapshot.provider.id

let connected_provider_ids config =
  List.filter_map
    (fun (snapshot : Models_catalog.snapshot) ->
      let identity_connected =
        match (snapshot.provider.identity, config.identity_service) with
        | Some identity, Some service -> service.get identity <> None
        | _ -> false
      in
      if
        (not identity_connected)
        && Credential.list config.credentials (integration_id snapshot) = []
      then None
      else Some snapshot.provider.id)
    config.catalog

let available_catalog config =
  Models_catalog.available_catalog ~getenv:config.getenv
    ~connected_ids:(connected_provider_ids config)
    config.catalog

let find_snapshot catalog provider_id =
  List.find_opt
    (fun snapshot -> snapshot.Models_catalog.provider.id = provider_id)
    catalog

let find_available catalog provider_id model_id =
  match find_snapshot catalog provider_id with
  | None -> None
  | Some snapshot ->
      List.find_opt
        (fun (model : Models_catalog.model_info) ->
          model.id = model_id && model.enabled && model.type_ = "chat")
        snapshot.models
      |> Option.map (fun model -> (snapshot, model))

let model_unavailable provider_id model_id =
  let message =
    if provider_id = "azure-cognitive-services" then
      Printf.sprintf
        "Model unavailable: %s/%s. This provider has been deprecated; use \
         azure/%s instead."
        provider_id model_id model_id
    else if provider_id = "google-vertex-anthropic" then
      Printf.sprintf
        "Model unavailable: %s/%s. This provider has been deprecated; use \
         google-vertex/%s instead."
        provider_id model_id model_id
    else Printf.sprintf "Model unavailable: %s/%s" provider_id model_id
  in
  no_route message

let last_history_model history =
  List.rev history
  |> List.find_map (function
       | Message.Assistant message
         when message.model.providerID <> "" && message.model.id <> "" ->
           Some
             {
               Model_ref.provider_id = message.model.providerID;
               model_id = message.model.id;
               variant = message.model.variant;
             }
       | _ -> None)

let select_model config (request : Session_runner.request) =
  let available = available_catalog config in
  let explicit =
    if request.model.providerID = "" || request.model.id = "" then None
    else
      Some
        {
          Model_ref.provider_id = request.model.providerID;
          model_id = request.model.id;
          variant = request.model.variant;
        }
  in
  match explicit with
  | Some ref -> (
      match find_available available ref.provider_id ref.model_id with
      | Some (snapshot, model) -> Ok (snapshot, model, ref.variant)
      | None -> Error (model_unavailable ref.provider_id ref.model_id))
  | None ->
      let preferred =
        [
          request.agent.model;
          last_history_model request.history;
          config.configured_model;
          config.recent_model;
        ]
      in
      let chosen =
        List.find_map
          (fun ref ->
            Option.bind ref (fun (ref : Model_ref.t) ->
                find_available available ref.provider_id ref.model_id
                |> Option.map (fun (snapshot, model) ->
                       (snapshot, model, ref.variant))))
          preferred
      in
      (match chosen with
       | Some _ as chosen -> Ok (Option.get chosen)
       | None -> (
           match
             Models_catalog.default_model available ~configured:None
               ~recent:None
           with
           | Some model -> (
               match find_available available model.provider_id model.id with
               | Some (snapshot, model) -> Ok (snapshot, model, None)
               | None ->
                   Error
                     (no_route
                        ("No model is available for session "
                        ^ request.session_id)))
           | None ->
               Error
                 (no_route
                    ("No model is available for session "
                    ^ request.session_id))))

let resolve_variant (model : Models_catalog.model_info) variant_id =
  match variant_id with
  | None | Some "default" -> Ok None
  | Some id -> (
      match
        List.find_opt
          (fun (variant : Models_catalog.variant) -> variant.id = id)
          model.variants
      with
      | Some variant -> Ok (Some variant)
      | None ->
          Error
            (no_route
               (Printf.sprintf "Variant unavailable for %s/%s: %s"
                  model.provider_id model.id id)))

(* ---------- package routing ---------- *)

let starts_with prefix value =
  String.length value >= String.length prefix
  && String.sub value 0 (String.length prefix) = prefix

let ends_with suffix value =
  String.length value >= String.length suffix
  && String.sub value
       (String.length value - String.length suffix)
       (String.length suffix)
     = suffix

let contains needle value = Provider_openai.contains_ci value needle

let normalize_package package =
  let package = String.trim package in
  if starts_with "@opencode-ai/ai/" package then
    "@opencode/ai/"
    ^ String.sub package
        (String.length "@opencode-ai/ai/")
        (String.length package - String.length "@opencode-ai/ai/")
  else if package = "@opencode/ai/providers/openai-compatible-responses" then
    "@opencode/ai/providers/openai-compatible/responses"
  else package

let route_of_package package =
  let package = normalize_package package in
  let anthropic_packages =
    [
      "@opencode/ai/providers/anthropic";
      "@opencode/ai/providers/anthropic-compatible";
      "aisdk:@ai-sdk/anthropic";
      "@ai-sdk/anthropic";
    ]
  in
  let openai_chat_packages =
    [
      "@opencode/ai/providers/openai/chat";
      "@opencode/ai/providers/openai-compatible";
      "@opencode/ai/providers/opencode";
      "@opencode/ai/providers/baseten";
      "@opencode/ai/providers/cerebras";
      "@opencode/ai/providers/deepinfra";
      "@opencode/ai/providers/deepseek";
      "@opencode/ai/providers/fireworks";
      "@opencode/ai/providers/groq";
      "@opencode/ai/providers/openrouter";
      "@opencode/ai/providers/togetherai";
      "@opencode/ai/providers/xai";
      "@opencode/ai/providers/azure/chat";
      "@opencode/ai/providers/cohere/chat";
      "@opencode/ai/providers/digitalocean/chat";
      "@opencode/ai/providers/meta/chat";
      "@opencode/ai/providers/minimax/chat";
      "@opencode/ai/providers/moonshot/chat";
      "aisdk:@ai-sdk/openai-compatible";
      "@ai-sdk/openai-compatible";
    ]
  in
  if
    package = "@opencode/ai/providers/mistral"
    || package = "aisdk:@ai-sdk/mistral" || package = "@ai-sdk/mistral"
  then Some Mistral_chat
  else if
    package = "@opencode/ai/providers/cohere"
    || package = "aisdk:@ai-sdk/cohere" || package = "@ai-sdk/cohere"
  then Some Cohere_chat
  else if
    package = "@opencode/ai/providers/alibaba"
    || package = "@opencode/ai/providers/alibaba/chat"
  then Some Alibaba_chat
  else if package = "@opencode/ai/providers/alibaba/messages" then
    Some Alibaba_messages
  else if
    List.mem package anthropic_packages
    || ends_with "/messages" package
       && starts_with "@opencode/ai/providers/" package
       && not (contains "google-vertex" package)
       && not (contains "amazon-bedrock" package)
  then Some Anthropic_messages
  else if List.mem package openai_chat_packages then Some Openai_chat
  else None

let package_of snapshot (model : Models_catalog.model_info) =
  match model.package with
  | Some package when String.trim package <> "" -> Some (normalize_package package)
  | _ ->
      let package = String.trim snapshot.Models_catalog.provider.package in
      if package = "" then None else Some (normalize_package package)

(* ---------- settings, endpoint, auth ---------- *)

let substitute_variables config ~provider_id ~model_id settings base_url =
  let missing = ref [] in
  let buf = Buffer.create (String.length base_url) in
  let rec go index =
    if index < String.length base_url then
      if
        index + 1 < String.length base_url
        && base_url.[index] = '$'
        && base_url.[index + 1] = '{'
      then
        match String.index_from_opt base_url (index + 2) '}' with
        | Some close ->
            let name =
              String.sub base_url (index + 2) (close - index - 2)
            in
            let value =
              if name = "AWS_REGION" then
                match json_string_field "region" settings with
                | Some _ as value -> value
                | None -> config.getenv name
              else config.getenv name
            in
            (match value with
             | Some value -> Buffer.add_string buf value
             | None ->
                 if not (List.mem name !missing) then
                   missing := !missing @ [ name ];
                 Buffer.add_string buf
                   (String.sub base_url index (close - index + 1)));
            go (close + 1)
        | None ->
            Buffer.add_char buf base_url.[index];
            go (index + 1)
      else begin
        Buffer.add_char buf base_url.[index];
        go (index + 1)
      end
  in
  go 0;
  match !missing with
  | [] -> Ok (Buffer.contents buf)
  | variables ->
      Error
        (no_route
           (Printf.sprintf
              "Cannot initialize %s/%s: %s %s required to resolve the \
               provider endpoint"
              provider_id model_id
              (String.concat ", " variables)
              (if List.length variables = 1 then "is" else "are")))

let trim_trailing_slashes value =
  let rec go length =
    if length > 0 && value.[length - 1] = '/' then go (length - 1)
    else length
  in
  String.sub value 0 (go (String.length value))

let join_url ?provider_id route base_url =
  let base = trim_trailing_slashes (String.trim base_url) in
  let append path =
    if ends_with path base then base else base ^ path
  in
  match route with
  | Openai_chat | Alibaba_chat -> append Provider_openai.path
  | Mistral_chat -> append Provider_mistral.path
  | Cohere_chat -> append Provider_cohere.path
  | Anthropic_messages ->
      (* anthropic-messages.ts endpoint: provider "anthropic" gets
         /messages?beta=true, every other provider plain /messages. *)
      let path =
        if provider_id = Some "anthropic" then
          Provider_anthropic.path ^ "?beta=true"
        else Provider_anthropic.path
      in
      if ends_with Provider_anthropic.path base then base ^ (if provider_id = Some "anthropic" then "?beta=true" else "")
      else if base = "https://api.anthropic.com" then base ^ "/v1" ^ path
      else base ^ path
  | Alibaba_messages -> append Provider_anthropic.path

let default_base_url route package provider_id =
  match route with
  | Anthropic_messages -> Some Provider_anthropic.default_base_url
  | Mistral_chat -> Some Provider_mistral.default_base_url
  | Cohere_chat -> Some Provider_cohere.default_base_url
  | Alibaba_chat | Alibaba_messages -> None
  | Openai_chat ->
      if package = "@opencode/ai/providers/cohere/chat" then
        Some Provider_cohere.compatibility_base_url
      else if package = "@opencode/ai/providers/meta/chat" then
        Some Provider_meta.default_base_url
      else if
        package = "@opencode/ai/providers/openai/chat"
        || provider_id = "openai"
      then Some Provider_openai.default_base_url
      else if package = "@opencode/ai/providers/groq" || provider_id = "groq"
      then Some "https://api.groq.com/openai/v1"
      else if provider_id = "opencode" then Some "https://opencode.ai/zen/v1"
      else None

let timeout_setting settings name =
  match json_field name settings with
  | Some (Json.Bool false) -> Some None
  | Some value -> (
      (* HttpTimeout: a positive finite number of ms (fractions
         allowed) or false; 0/negative/invalid drops to default. *)
      match Json.as_float value with
      | Some ms when ms > 0. && Float.is_finite ms ->
          Some (Some (max 1 (int_of_float ms)))
      | _ -> None)
  | None -> None

let timeouts_of config settings (model : Models_catalog.model_info) =
  match config.timeouts with
  | Some timeouts -> timeouts
  | None ->
      let family = Option.value model.family ~default:"" in
      let long_header =
        starts_with "gemini" family || starts_with "deepseek" family
      in
      {
        Provider_transport.total_ms =
          Option.value (timeout_setting settings "timeout") ~default:None;
        headers_ms =
          Option.value
            (timeout_setting settings "headerTimeout")
            ~default:
              (Some (if long_header then 600_000 else 300_000));
        chunk_ms =
          Option.value
            (timeout_setting settings "chunkTimeout")
            ~default:(Some 900_000);
      }

(* model-resolver.ts defaultEncoding + provider.ts encoding():
   an explicit settings.encoding wins (invalid values dropped);
   otherwise opencode/opencode-go on an https opencode.ai host
   defaults to gzip unless OPENCODE_DISABLE_GZIP is 1/true. *)
let is_opencode_host base_url =
  let lower = String.lowercase_ascii (String.trim base_url) in
  let prefix = "https://" in
  if not (starts_with prefix lower) then false
  else
    let rest =
      String.sub lower (String.length prefix)
        (String.length lower - String.length prefix)
    in
    let host =
      match String.index_opt rest '/' with
      | Some i -> String.sub rest 0 i
      | None -> rest
    in
    let host =
      match String.index_opt host ':' with
      | Some i -> String.sub host 0 i
      | None -> host
    in
    host = "opencode.ai" || ends_with ".opencode.ai" host

(* ChatGPT sign-in (openai.ts / chatgpt.ts provider plugins): the
   ChatGPT backend rejects uncompressed bodies over ~1 MiB and
   decodes zstd, so an OAuth ChatGPT credential defaults encoding
   to zstd unless config set a custom baseURL (which may not decode
   it) or an explicit encoding. *)
let openai_oauth_method config =
  match Credential.active_entry config.credentials "openai" with
  | Some { Credential.value = Credential.OAuth { method_id; metadata; _ }; _ }
    ->
      Some (method_id, metadata)
  | _ -> None

let chatgpt_credential config provider_id =
  provider_id = "openai"
  &&
  match openai_oauth_method config with
  | Some (("chatgpt-browser" | "chatgpt-headless" | "chatgpt-token-sharing"), _)
    ->
      true
  | _ -> false

let copilot_metadata config =
  match Credential.active_entry config.credentials "github-copilot" with
  | Some { Credential.value = Credential.OAuth { metadata; _ }; _ } -> metadata
  | _ -> None

let encoding_of config settings ~provider_id ~base_url =
  match
    Option.bind (json_string_field "encoding" settings)
      Ai_core.Request_encoding.of_string
  with
  | Some _ as explicit -> explicit
  | None ->
      if
        chatgpt_credential config provider_id
        && json_string_field "baseURL" settings = None
      then Some Ai_core.Request_encoding.Zstd
      else (
        match config.getenv "OPENCODE_DISABLE_GZIP" with
        | Some value
          when List.mem
                 (String.lowercase_ascii value)
                 [ "1"; "true" ] ->
            None
        | _ ->
            if
              List.mem provider_id [ "opencode"; "opencode-go" ]
              && is_opencode_host base_url
            then Some Ai_core.Request_encoding.Gzip
            else None)

let auth_for_secret ?provider_id route secret =
  match (provider_id, route) with
  (* providers/azure.ts: chat/responses use the api-key header,
     Anthropic-on-Azure x-api-key. *)
  | Some "azure", Openai_chat ->
      Provider_transport.api_key ~header:"api-key" secret
  (* github-copilot applyHeaders: Bearer on every route, the
     x-api-key of the Messages route is deleted. *)
  | Some "github-copilot", _ -> Provider_transport.openai_auth secret
  | _, Anthropic_messages -> Provider_transport.anthropic_auth secret
  | _ -> Provider_transport.openai_auth secret

(* Integration.connection.resolve: non-OAuth values as stored;
   OAuth refreshed only when expiring and a refresh implementation
   exists (Oauth_exec.resolve_credential), failures surface as
   AuthorizationError. Without an oauth env the stored value is
   used as-is, as before this wiring. *)
let resolved_credential_value config (entry : Credential.entry) =
  match (entry.value, config.oauth_env) with
  | Credential.OAuth _, Some env -> (
      match
        Oauth_exec.resolve_credential env config.credentials
          ?lock_dir:config.credential_lock_dir ~id:entry.id ()
      with
      | Ok (Some value) -> (
          (* A refreshed credential that cannot be written back is
             a failure, not a success: the next process would
             replay the stale (possibly revoked) refresh token.
             Original Credential.refresh/update orDie on DB error. *)
          match
            if value = entry.value then Ok ()
            else
              match config.persist_credential with
              | None -> Ok ()
              | Some persist -> persist entry.id value
          with
          | Ok () -> Ok value
          | Error message ->
              Error
                (make_provider_error ~type_:"provider.auth"
                   ~message:
                     ("failed to save refreshed credential: " ^ message)
                   ()))
      | Ok None ->
          Error
            (make_provider_error ~type_:"provider.auth"
               ~message:"Authorization failed" ())
      | Error error ->
          Error
            (make_provider_error ~type_:"provider.auth"
               ~message:(Oauth_refresh.error_message error) ()))
  | value, _ -> Ok value

(* model-resolver.ts prepare: read the identity token on every
   resolve; only an identity the provider names explicitly is used
   and an undefined one fails rather than falling back. Returns
   filled headers and, for a named identity, the auth override
   (no configured key; the bearer header carries the token). *)
let identity_apply config snapshot headers =
  let provider = snapshot.Models_catalog.provider in
  match config.identity_service with
  | None -> (
      match provider.identity with
      | None -> Ok (headers, None)
      | Some identity ->
          Error
            (make_provider_error ~type_:"provider.auth"
               ~message:
                 (Identity.error_message (Identity.Not_found identity))
               ()))
  | Some service -> (
      match provider.identity with
      | None -> (
          match service.headers (Some headers) with
          | Ok filled -> Ok (Option.value filled ~default:headers, None)
          | Error error ->
              Error
                (make_provider_error ~type_:"provider.auth"
                   ~message:(Identity.error_message error) ()))
      | Some identity -> (
          match
            Identity_wire.provider_headers service ~identity
              ~headers:(Some headers)
          with
          | Ok filled ->
              Ok
                ( filled,
                  Some
                    ( Provider_transport.No_auth,
                      Identity_token identity,
                      None ) )
          | Error error ->
              Error
                (make_provider_error ~type_:"provider.auth"
                   ~message:(Identity.error_message error) ())))

let resolve_auth config snapshot model route settings =
  let provider = snapshot.Models_catalog.provider in
  let credential =
    Credential.active_entry config.credentials (integration_id snapshot)
  in
  let configured_secret =
    first_some
      [
        Option.map
          (fun secret -> (secret, `Api_key))
          (match json_string_field "apiKey" settings with
           | Some secret when secret <> "" -> Some secret
           | _ -> None);
        Option.map
          (fun secret -> (secret, `Bearer))
          (match json_string_field "authToken" settings with
           | Some secret when secret <> "" -> Some secret
           | _ -> None);
        Option.map
          (fun secret -> (secret, `Bearer))
          (match json_string_field "accessToken" settings with
           | Some secret when secret <> "" -> Some secret
           | _ -> None);
        Option.map
          (fun secret -> (secret, `Api_key))
          (match json_string_field "gatewayApiKey" settings with
           | Some secret when secret <> "" -> Some secret
           | _ -> None);
      ]
  in
  (* settings.apiKey: false is explicit keyless (keyless-auth.test.ts):
     no credential/env/configured secret is sent; caller headers stay. *)
  let explicit_keyless = json_field "apiKey" settings = Some (Json.Bool false) in
  let keyless =
    explicit_keyless
    || provider.activation = Models_catalog.Enabled
    || (provider.id = "opencode"
       && not
            (List.exists
               (fun (cost : Models_catalog.cost) -> cost.input > 0.)
               model.Models_catalog.cost))
  in
  if explicit_keyless then Ok (Provider_transport.No_auth, Keyless, None)
  else if provider.identity <> None then
    (* A provider naming an identity sends the identity token
       (identity_apply fills it); a saved key/env/configured
       secret is never sent and none is required, and the
       connection carries no credentialID. *)
    Ok
      ( Provider_transport.No_auth,
        Identity_token (Option.get provider.identity),
        None )
  else
  match credential with
  | Some entry -> (
      match resolved_credential_value config entry with
      | Error _ as error -> error
      | Ok value -> (
      match value with
      | Credential.Key { key; _ } when key <> "" ->
          Ok
            ( auth_for_secret ~provider_id:provider.id route key,
              Stored_credential entry.id,
              Some entry.id )
      | Credential.OAuth { access; _ } when access <> "" ->
          Ok
            ( Provider_transport.api_key access,
              Stored_credential entry.id,
              Some entry.id )
      | Credential.External _ when keyless ->
          Ok (Provider_transport.No_auth, Keyless, Some entry.id)
      | _ ->
          Error
            (make_provider_error ~type_:"provider.auth"
               ~message:"Authorization failed" ())))
  | None -> (
      let environment =
        Provider_env.credential_env_names provider.id snapshot.environment
      in
      match Provider_env.lookup ~getenv:config.getenv environment with
      | Some (name, secret) ->
          Ok (auth_for_secret ~provider_id:provider.id route secret, Environment name, None)
      | None -> (
          match configured_secret with
          | Some (secret, `Api_key) ->
              Ok (auth_for_secret ~provider_id:provider.id route secret, Configured_settings, None)
          | Some (secret, `Bearer) ->
              Ok
                ( Provider_transport.api_key secret,
                  Configured_settings,
                  None )
          | None ->
              if keyless then Ok (Provider_transport.No_auth, Keyless, None)
              else
                Error
                  (model_unavailable provider.id model.id)))

(* Gateway key-header hooks (plugin/provider/{kong,bifrost,
   portkey}.ts http.request): the openai-compatible package sends
   the key as Authorization: Bearer, and each gateway reads its
   own header. Kong (apikey) and Bifrost (x-bf-vk) move only a key
   OpenCode knows — the active or any saved credential, the env
   key, settings.apiKey — so an identity token or a token set in
   the provider's headers stays a bearer token; Kong also leaves
   a hand-written package's key alone (only the package its
   plugin sets, openai-compatible, moves). Portkey copies any
   bearer token into x-portkey-api-key unless one is already
   there, and keeps Authorization for an open-source gateway. *)
let gateway_header_move config snapshot ~package ~settings ~headers ~auth =
  let provider_id = snapshot.Models_catalog.provider.id in
  let spec =
    match provider_id with
    | "kong" -> Some Provider_plugins.Gateway_plugin.kong
    | "bifrost" -> Some Provider_plugins.Gateway_plugin.bifrost
    | "portkey" -> Some Provider_plugins.Gateway_plugin.portkey
    | _ -> None
  in
  match spec with
  | None -> (headers, auth)
  | Some spec -> (
      match spec.key_header with
      | None -> (headers, auth)
      | Some key_header ->
          let lower = String.lowercase_ascii in
          let header_value name =
            List.find_map
              (fun (key, value) ->
                if lower key = name then Some (String.trim value) else None)
              headers
          in
          let bearer_token value =
            let prefix = "bearer " in
            if
              String.length value > String.length prefix
              && lower (String.sub value 0 (String.length prefix)) = prefix
            then
              let token =
                String.trim
                  (String.sub value (String.length prefix)
                     (String.length value - String.length prefix))
              in
              if
                token <> ""
                && not
                     (String.exists
                        (fun c -> c = ' ' || c = '\t' || c = '\r' || c = '\n')
                        token)
              then Some token
              else None
            else None
          in
          (* The token the final Authorization header carries: auth
             replaces any caller value for its own header. *)
          let auth_authorization, token =
            match auth with
            | Provider_transport.Bearer key -> (true, Some key)
            | Provider_transport.Api_key { header; prefix; key }
              when lower header = "authorization" ->
                (true, bearer_token (prefix ^ key))
            | Provider_transport.Header (name, key)
              when lower name = "authorization" ->
                (true, bearer_token key)
            | _ ->
                ( false,
                  Option.bind (header_value "authorization") bearer_token )
          in
          match (provider_id, token) with
          | _, None -> (headers, auth)
          | "portkey", Some token ->
              if header_value key_header <> None then (headers, auth)
              else (headers @ [ (key_header, token) ], auth)
          | _, Some token ->
              let known_keys =
                let saved =
                  Credential.list config.credentials
                    (integration_id snapshot)
                  |> List.filter_map (fun (entry : Credential.entry) ->
                         match entry.value with
                         | Credential.Key { key; _ } when key <> "" ->
                             Some key
                         | _ -> None)
                in
                let environment =
                  Provider_env.credential_env_names provider_id
                    snapshot.environment
                  |> List.filter_map config.getenv
                  |> List.filter (fun value -> value <> "")
                in
                let configured =
                  match json_string_field "apiKey" settings with
                  | Some key when key <> "" -> [ key ]
                  | _ -> []
                in
                saved @ environment @ configured
              in
              if
                not (List.mem token known_keys)
                || (provider_id = "kong"
                   && normalize_package package
                      <> "@opencode/ai/providers/openai-compatible")
              then (headers, auth)
              else
                let headers =
                  List.filter
                    (fun (key, _) ->
                      lower key <> "authorization" && lower key <> key_header)
                    headers
                  @ [ (key_header, token) ]
                in
                ( headers,
                  if auth_authorization then Provider_transport.No_auth
                  else auth ))

let resolve config (request : Session_runner.request) =
  match select_model config request with
  | Error _ as error -> error
  | Ok (snapshot, model, variant_id) -> (
      match resolve_variant model variant_id with
      | Error _ as error -> error
      | Ok variant -> (
          let package = package_of snapshot model in
          match package with
          | None ->
              Error
                (no_route
                   (Printf.sprintf "Unsupported package for %s/%s: %s"
                      model.provider_id model.id "unknown"))
          | Some package -> (
              match route_of_package package with
              | None ->
                  Error
                    (no_route
                       (Printf.sprintf "Unsupported package for %s/%s: %s"
                          model.provider_id model.id package))
              | Some route ->
                  let settings =
                    merge_json_options
                      [
                        snapshot.provider.settings;
                        model.settings;
                        Option.bind variant (fun v -> v.settings);
                        Some request.agent.request.settings;
                      ]
                  in
                  let base_url =
                    match route with
                    | Alibaba_chat | Alibaba_messages -> (
                        (* providers/alibaba.ts placement: an explicit
                           baseURL replaces every API base; otherwise
                           region (+ workspaceID) selects the host. *)
                        match
                          Provider_alibaba.resolve_placement
                            ?region:(json_string_field "region" settings)
                            ?workspace_id:
                              (json_string_field "workspaceID" settings)
                            ?base_url:(json_string_field "baseURL" settings)
                            ()
                        with
                        | Ok placement ->
                            Ok
                              (Provider_alibaba.base_url_of placement
                                 (route_api_name route))
                        | Error error -> Error (no_route error.message))
                    | _ -> (
                        match
                          first_some
                            [
                              json_string_field "baseURL" settings;
                              default_base_url route package
                                model.provider_id;
                            ]
                        with
                        | Some base -> Ok base
                        | None ->
                            Error
                              (no_route
                                 (Printf.sprintf
                                    "Cannot initialize %s/%s: baseURL is \
                                     required"
                                    model.provider_id model.id)))
                  in
                  (match base_url with
                   | Error _ as error -> error
                   | Ok base_url -> (
                       match
                         substitute_variables config
                           ~provider_id:model.provider_id ~model_id:model.id
                           settings base_url
                       with
                       | Error _ as error -> error
                       | Ok base_url -> (
                           let base_url =
                             (* Credential-aware provider transforms:
                                Codex legacy reroutes api.openai.com
                                to the ChatGPT backend; token-sharing
                                pins the resource; Copilot uses the
                                account endpoint from metadata. *)
                             match model.provider_id with
                             | "openai" -> (
                                 match openai_oauth_method config with
                                 | Some
                                     ( ("chatgpt-browser"
                                       | "chatgpt-headless"),
                                       _ )
                                   when is_opencode_host base_url
                                        || String.lowercase_ascii
                                             (String.trim base_url)
                                           = "https://api.openai.com"
                                        || String.lowercase_ascii
                                             (String.trim base_url)
                                           = "https://api.openai.com/v1" ->
                                     "https://chatgpt.com/backend-api/codex"
                                 | Some ("chatgpt-token-sharing", _) ->
                                     "https://api.openai.com/v1"
                                 | _ -> base_url)
                             | "github-copilot" -> (
                                 match copilot_metadata config with
                                 | Some fields ->
                                     let field key =
                                       match List.assoc_opt key fields with
                                       | Some (Json.String value) ->
                                           Some value
                                       | _ -> None
                                     in
                                     Provider_plugins.Copilot
                                     .base_url_of_metadata
                                       ~api_endpoint:(field "apiEndpoint")
                                       ~enterprise_url:
                                         (field "enterpriseUrl")
                                 | None -> base_url)
                             | _ -> base_url
                           in
                           let headers =
                             merge_header_options
                               [
                                 snapshot.provider.headers;
                                 model.headers;
                                 Option.bind variant (fun v -> v.headers);
                                 Some request.agent.request.headers;
                               ]
                           in
                           let headers =
                             let add name value headers =
                               if
                                 List.exists
                                   (fun (key, _) ->
                                     String.lowercase_ascii key
                                     = String.lowercase_ascii name)
                                   headers
                               then headers
                               else headers @ [ (name, value) ]
                             in
                             match model.provider_id with
                             | "google-ai-plan" ->
                                 (* http.request hook: plain harness
                                    User-Agent for Google attribution. *)
                                 List.filter
                                   (fun (key, _) ->
                                     String.lowercase_ascii key
                                     <> "user-agent")
                                   headers
                                 @ [
                                     ( "user-agent",
                                       Subscription_models.Google_quota
                                       .user_agent config.app_version );
                                   ]
                             | "openai" -> (
                                 match openai_oauth_method config with
                                 | Some
                                     ( ("chatgpt-browser"
                                       | "chatgpt-headless"),
                                       metadata ) ->
                                     let headers =
                                       add "originator" "opencode" headers
                                     in
                                     let headers =
                                       add "x-codex-beta-features"
                                         "remote_compaction_v2" headers
                                     in
                                     (match metadata with
                                      | Some fields -> (
                                          match
                                            List.assoc_opt "accountID" fields
                                          with
                                          | Some (Json.String account_id)
                                            when account_id <> "" ->
                                              add "chatgpt-account-id"
                                                account_id headers
                                          | _ -> headers)
                                      | None -> headers)
                                 | Some ("chatgpt-token-sharing", _) ->
                                     headers
                                 | _ -> headers)
                             | "github-copilot" ->
                                 (* applyHeaders sets (not adds) the
                                    Copilot headers; x-initiator is
                                    agent for non-agent interaction
                                    kinds, else user unless declared. *)
                                 let set name value headers =
                                   List.filter
                                     (fun (key, _) ->
                                       String.lowercase_ascii key
                                       <> String.lowercase_ascii name)
                                     headers
                                   @ [ (name, value) ]
                                 in
                                 let headers =
                                   set "Openai-Intent" "conversation-edits"
                                     headers
                                 in
                                 let headers =
                                   set "X-GitHub-Api-Version"
                                     Provider_plugins.Copilot.api_version
                                     headers
                                 in
                                 let interaction =
                                   Provider_plugins.Copilot
                                   .interaction_type
                                     ~kind:config.request_kind
                                     ~is_child:
                                       (config.parent_session_id <> None)
                                 in
                                 let headers =
                                   if interaction <> "conversation-agent"
                                   then set "x-initiator" "agent" headers
                                   else add "x-initiator" "user" headers
                                 in
                                 let headers =
                                   add "X-Interaction-Type"
                                     (Provider_plugins.Copilot
                                      .interaction_type
                                        ~kind:config.request_kind
                                        ~is_child:
                                          (config.parent_session_id <> None))
                                     headers
                                 in
                                 let headers =
                                   add "X-Interaction-Id" request.session_id
                                     headers
                                 in
                                 (* model.request hook: Auto session
                                    token only for the picked model. *)
                                 (match
                                    Subscription_models.Copilot_auto
                                    .session_token_header request.session_id
                                      model.model_id
                                  with
                                  | Some (name, value) ->
                                      set name value headers
                                  | None -> headers)
                             | _ -> headers
                           in
                           match identity_apply config snapshot headers with
                           | Error _ as error -> error
                           | Ok (headers, identity_auth) -> (
                               match
                                 match identity_auth with
                                 | Some auth -> Ok auth
                                 | None ->
                                     resolve_auth config snapshot model route
                                       settings
                               with
                               | Error _ as error -> error
                               | Ok (auth, auth_source, credential_id) ->
                               let body_overlay =
                                 merge_json_options
                                   [
                                     snapshot.provider.body;
                                     model.body;
                                     Option.bind variant (fun v -> v.body);
                                     Some request.agent.request.body;
                                   ]
                               in
                               Ok
                                 {
                                   snapshot;
                                   model;
                                   variant;
                                   package;
                                   route;
                                   base_url;
                                   url =
                                     (let url =
                                       join_url
                                         ~provider_id:snapshot.provider.id
                                         route base_url
                                     in
                                     (* providers/azure.ts: chat query
                                        is api-version (default v1)
                                        under queryParams; a proxy
                                        baseURL takes queryParams
                                        alone. *)
                                     if
                                       snapshot.provider.id = "azure"
                                       && route = Openai_chat
                                     then
                                       let params =
                                         match json_field "queryParams" settings with
                                         | Some (Json.Object fields) ->
                                             List.filter_map
                                               (function
                                                 | name, Json.String value ->
                                                     Some (name, value)
                                                 | _ -> None)
                                               fields
                                         | _ -> []
                                       in
                                       let proxy =
                                         let lower =
                                           String.lowercase_ascii base_url
                                         in
                                         not
                                           (let needle =
                                              ".openai.azure.com"
                                            in
                                            let rec go i =
                                              i + String.length needle
                                              <= String.length lower
                                              && (String.sub lower i
                                                    (String.length needle)
                                                  = needle
                                                 || go (i + 1))
                                            in
                                            go 0)
                                       in
                                       let query =
                                         (if proxy then []
                                          else
                                            [
                                              ( "api-version",
                                                Option.value
                                                  (json_string_field
                                                     "apiVersion" settings)
                                                  ~default:"v1" );
                                            ])
                                         |> List.filter (fun (name, _) ->
                                                not (List.mem_assoc name params))
                                         |> fun base -> base @ params
                                       in
                                       match query with
                                       | [] -> url
                                       | _ ->
                                           url
                                           ^ (if String.contains url '?' then "&" else "?")
                                           ^ String.concat "&"
                                               (List.map
                                                  (fun (name, value) ->
                                                    name ^ "=" ^ value)
                                                  query)
                                     else url);
                                   auth;
                                   auth_source;
                                   credential_id;
                                   settings;
                                   headers;
                                   body_overlay;
                                   timeouts =
                                     timeouts_of config settings model;
                                 })))))))

(* ---------- history lowering ---------- *)

let text_of_tool_content content =
  List.filter_map
    (function
      | Message.ToolText { text } -> Some text
      | Message.ToolFile { uri; mime; name } ->
          Some
            (Printf.sprintf "[file %s %s %s]"
               (Option.value name ~default:"")
               mime uri))
    content
  |> String.concat "\n"

let tool_input_of_state = function
  | Message.Streaming { input } -> (
      match Json.parse input with
      | Ok json -> message_json_of_json json
      | Error _ -> Message.String input)
  | Message.Running { input; _ }
  | Message.Completed { input; _ }
  | Message.Error { input; _ } ->
      Message.Object input

(* Tool result: text form plus canonical parts when the content
   carries media files (toolFileMedia lowering). *)
let tool_parts_of_content content =
  if
    List.exists
      (function Message.ToolFile _ -> true | _ -> false)
      content
  then Some (Media_lowering.tool_content_parts content)
  else None

(* History lowering backfill: an unsettled call in settled
   history (interrupted before failUnsettledTools landed, or
   imported) still needs a tool output, or the provider rejects
   the request ("No tool output found for function call ...").
   Async-enabled routes keep a still-running call resultless. *)
let tool_result_of_content ?(async_enabled = false) = function
  | Message.Tool
      {
        id;
        state = Message.Completed { content; _ };
        _;
      } ->
      Some (id, text_of_tool_content content, false, tool_parts_of_content content)
  | Message.Tool
      {
        id;
        state = Message.Error { error; content; _ };
        _;
      } ->
      let text =
        match content with
        | Some content when content <> [] -> text_of_tool_content content
        | _ -> error.message
      in
      let parts =
        match content with
        | Some content -> tool_parts_of_content content
        | None -> None
      in
      Some (id, text, true, parts)
  | Message.Tool
      {
        id;
        executed;
        state = Message.Streaming _ | Message.Running _;
        _;
      }
    when (not async_enabled) && executed <> Some true ->
      Some (id, "Tool execution interrupted", true, None)
  | _ -> None

let assistant_parts ?(async_enabled = false) content =
  let text =
    List.filter_map
      (function Message.Text { text; _ } -> Some text | _ -> None)
      content
    |> String.concat ""
  in
  let reasoning =
    List.filter_map
      (function
        | Message.Reasoning { text; _ } when text <> "" -> Some text
        | _ -> None)
      content
    |> String.concat ""
  in
  let signature =
    List.find_map
      (function
        | Message.Reasoning { native = Some native; _ } -> (
            match List.assoc_opt "signature" native with
            | Some (Message.String signature) -> Some signature
            | _ -> None)
        | _ -> None)
      content
  in
  let calls =
    List.filter_map
      (function
        | Message.Tool { id; name; executed; native; state; _ }
          when executed <> Some true ->
            Some
              {
                Provider_openai.id = id;
                name;
                input = tool_input_of_state state;
                native;
              }
        | _ -> None)
      content
  in
  let results =
    List.filter_map (tool_result_of_content ~async_enabled) content
  in
  (text, (if reasoning = "" then None else Some reasoning), signature, calls, results)

(* Canonical compaction parts in an assistant message (native
   window replay). Responses/Anthropic lower them; other
   protocols reject them as unsupported assistant content. *)
let compaction_parts content =
  List.filter_map
    (function
      | Message.Compaction_part { provider; id; encrypted; text } ->
          Some (provider, id, encrypted, text)
      | _ -> None)
    content

let reject_compaction ~route content =
  if compaction_parts content <> [] then
    failwith
      (Printf.sprintf
         "%s assistant messages only support text, reasoning, and \
          tool-call content for now"
         route)

let user_text (message : Message.t) =
  match message with
  | Message.User { text; skills; _ } ->
      let skill_text =
        Option.value skills ~default:[]
        |> List.filter_map (function
             | Message.Object fields -> (
                 match List.assoc_opt "text" fields with
                 | Some (Message.String text) -> Some text
                 | _ -> None)
             | _ -> None)
      in
      String.concat "\n\n" (skill_text @ if text = "" then [] else [ text ])
  | _ -> ""

(* userContent parts: prompt text (with skills) then attachment
   content; [None] when there is nothing beyond plain text. *)
let user_parts ?paths (message : Message.t) =
  match message with
  | Message.User { files; _ } ->
      let attachments =
        Media_lowering.user_attachment_content ?paths
          (Media_lowering.attachments_of_files ?paths files)
      in
      if attachments = [] then None
      else
        let text = user_text message in
        Some
          ((if text = "" then []
            else [ Ai_core.Content_part.Text text ])
           @ attachments)
  | _ -> None

(* Async-tool history (async-tools.ts applyAsyncTools): where the
   route does not lower async tools, a running call whose final
   result landed later folds into the ordinary call — the earlier
   running tool part is dropped, the final call+result remain.
   A still-running call keeps its part (lowering emits the call
   with no result, as before). *)
let async_running_ids history =
  List.concat_map
    (function
      | Message.Assistant { content; _ } ->
          List.filter_map
            (function
              | Message.Tool { id; state = Message.Running _; _ } -> Some id
              | _ -> None)
            content
      | _ -> [])
    history

let fold_async_history history =
  let final_ids =
    List.concat_map
      (function
        | Message.Assistant { content; _ } ->
            List.filter_map
              (function
                | Message.Tool
                    { id; state = (Message.Completed _ | Message.Error _); _ } ->
                    Some id
                | _ -> None)
              content
        | _ -> [])
      history
  in
  let running = async_running_ids history in
  let folded_ids = List.filter (fun id -> List.mem id final_ids) running in
  if folded_ids = [] then history
  else
    List.map
      (function
        | Message.Assistant ({ content; _ } as message) ->
            Message.Assistant
              {
                message with
                content =
                  List.filter
                    (function
                      | Message.Tool
                          { id; state = Message.Running _; _ } ->
                          not (List.mem id folded_ids)
                      | _ -> true)
                    content;
              }
        | message -> message)
      history

(* Responses body async marking for an async-enabled route:
   tool.async declarations from the request tools plus the
   settings.asyncTools channel. *)
let mark_async_responses_body ?(tools = []) ~settings ~history body =
  let declared =
    List.filter_map
      (fun (tool : Provider_openai.tool) ->
        if tool.async_ = Some true then Some tool.name else None)
      tools
  in
  let async_names =
    declared @ Ai_async_tools.async_tool_names_of_settings settings
  in
  let running_ids = async_running_ids history in
  if async_names = [] && running_ids = [] then body
  else
    message_json_of_json
      (Ai_async_tools.mark_responses_body ~async_names ~running_ids
         (json_of_message_json body))

let openai_messages ?paths ?(exclude_result_ids = [])
    ?(keep_effort_markers = false) ?(async_enabled = false)
    (request : Session_runner.request) =
  let request =
    if async_enabled then request
    else { request with history = fold_async_history request.history }
  in
  let system =
    match List.filter (fun text -> text <> "") request.system with
    | [] -> []
    | parts -> [ Provider_openai.System (String.concat "\n" parts) ]
  in
  let history =
    List.concat_map
      (function
        | Message.User _ as message -> (
            match user_parts ?paths message with
            | Some parts -> [ Provider_openai.User_content parts ]
            | None ->
                let text = user_text message in
                if text = "" then [] else [ Provider_openai.User text ])
        | Message.Synthetic { text; _ } -> [ Provider_openai.User text ]
        | (Message.LocationSwitched _ | Message.Skill _ | Message.Shell _) as message ->
            (match Message.llm_user_text message with
             | Some text -> [ Provider_openai.User text ]
             | None -> [])
        | Message.System { text; _ } ->
            [ Provider_openai.System_update text ]
        | Message.Assistant { content; _ } ->
            let text, reasoning, _signature, calls, results =
              assistant_parts ~async_enabled content
            in
            let reasoning_parts =
              List.filter_map
                (function
                  | Message.Reasoning { text; native; _ } ->
                      Some (text, native)
                  | _ -> None)
                content
            in
            let results =
              List.filter
                (fun (id, _, _, _) ->
                  not (List.mem id exclude_result_ids))
                results
            in
            let assistant =
              if
                text = "" && reasoning = None && calls = []
                && reasoning_parts = []
              then []
              else
                [
                  Provider_openai.Assistant
                    { text; reasoning; reasoning_parts; tool_calls = calls };
                ]
            in
            List.map
              (fun (provider, id, encrypted, text) ->
                Provider_openai.Assistant_compaction
                  { provider; id; encrypted; text })
              (compaction_parts content)
            @ assistant
            @ List.map
                (fun (id, content, _is_error, parts) ->
                  match parts with
                  | Some parts ->
                      Provider_openai.Tool_result_content
                        { id; content = parts }
                  | None -> Provider_openai.Tool_result { id; content })
                results
        | Message.ModelSelected _ as message ->
            if keep_effort_markers then
              match Provider3_wire.effort_marker message request.model with
              | Some (effort, _) -> [ Provider_openai.Effort_update effort ]
              | None -> []
            else []
        | Message.AgentSelected _ | Message.Idle _ | Message.Compaction _ ->
            [])
      (Compaction.window_history request.history)
  in
  system @ history

let anthropic_messages ?paths ?(keep_effort_markers = false)
    ?(metadata_key = "anthropic") (request : Session_runner.request) =
  let request =
    { request with history = fold_async_history request.history }
  in
  List.concat_map
    (function
      | Message.User _ as message -> (
          match user_parts ?paths message with
          | Some parts -> [ Provider_anthropic.User_content parts ]
          | None ->
              let text = user_text message in
              if text = "" then [] else [ Provider_anthropic.User text ])
      | Message.Synthetic { text; _ } -> [ Provider_anthropic.User text ]
        | (Message.LocationSwitched _ | Message.Skill _ | Message.Shell _) as message ->
            (match Message.llm_user_text message with
             | Some text -> [ Provider_anthropic.User text ]
             | None -> [])
      | Message.System { text; _ } ->
          [ Provider_anthropic.System_update text ]
      | Message.Assistant { content; model; _ } ->
          let text, thinking, signature, calls, results =
            assistant_parts content
          in
          (* A thinking block replays only to its originating
             provider with its signature: reasoning produced by
             another provider (model switch mid-session) has no
             valid signature here, and an unsigned/foreign
             thinking block is rejected or, worse, treated as
             this model's own chain. Text and tool calls carry
             over; the foreign reasoning does not. *)
          let thinking, signature =
            match signature with
            | Some signature
              when signature <> ""
                   && model.Message.providerID
                      = request.model.Message.providerID ->
                (thinking, Some signature)
            | _ -> (None, None)
          in
          let assistant =
            if text = "" && thinking = None && calls = [] then []
            else
              [
                Provider_anthropic.Assistant
                  { text; thinking; signature; tool_calls = calls };
              ]
          in
          (* Hosted server tools replay inside the assistant
             message (lowerServerToolCall/Result), not as user
             tool_result blocks. Payload prefers
             native[metadata_key].result, else the stored JSON
             text / error message. *)
          let hosted =
            let executed =
              List.filter_map
                (function
                  | Message.Tool
                      { id; name; executed = Some true; native; state; _ } ->
                      Some (id, name, native, state)
                  | _ -> None)
                content
            in
            if executed = [] then []
            else
              [
                Provider_anthropic.Assistant_hosted
                  {
                    calls =
                      List.map
                        (fun (id, name, native, state) ->
                          {
                            Provider_openai.id;
                            name;
                            input = tool_input_of_state state;
                            native;
                          })
                        executed;
                    results =
                      List.filter_map
                        (fun (id, name, native, state) ->
                          let payload =
                            match native with
                            | Some fields -> (
                                match List.assoc_opt metadata_key fields with
                                | Some (Message.Object meta) ->
                                    List.assoc_opt "result" meta
                                | _ -> None)
                            | None -> None
                          in
                          match (payload, state) with
                          | Some payload, _ -> Some (id, name, payload)
                          | None, Message.Completed { content; _ } ->
                              let text = text_of_tool_content content in
                              let value =
                                match Json.parse text with
                                | Ok json -> message_json_of_json json
                                | Error _ -> Message.String text
                              in
                              Some (id, name, value)
                          | None, Message.Error { error; _ } ->
                              Some (id, name, Message.String error.message)
                          | None, _ -> None)
                        executed;
                  };
              ]
          in
          let results =
            List.filter
              (fun (id, _, _, _) ->
                not
                  (List.exists
                     (function
                       | Message.Tool
                           { id = tool_id; executed = Some true; _ } ->
                           tool_id = id
                       | _ -> false)
                     content))
              results
          in
          List.map
            (fun (provider, _id, _encrypted, text) ->
              Provider_anthropic.Assistant_compaction { provider; text })
            (compaction_parts content)
          @ assistant @ hosted
          @ List.map
              (fun (id, content, is_error, parts) ->
                match parts with
                | Some parts ->
                    Provider_anthropic.Tool_result_content
                      { id; content = parts; is_error }
                | None ->
                    Provider_anthropic.Tool_result { id; content; is_error })
              results
      | Message.ModelSelected _ as message ->
          if keep_effort_markers then
            match Provider3_wire.effort_marker message request.model with
            | Some (effort, _) -> [ Provider_anthropic.Effort_update effort ]
            | None -> []
          else []
      | Message.AgentSelected _ | Message.Idle _ | Message.Compaction _ -> [])
    (Compaction.window_history request.history)

(* Detailed tool results for the native adapters (name/executed
   matter there) and hosted-item replay. *)
type tool_result_detail = {
  id : string;
  name : string;
  executed : bool;
  native : (string * Message.json) list option;
  text : string;
  is_error : bool;
  content : Message.tool_content list;
}

let tool_result_details content =
  List.filter_map
    (function
      | Message.Tool { id; name; executed; native; state; _ } -> (
          match state with
          | Message.Completed { content; _ } ->
              Some
                {
                  id;
                  name;
                  executed = executed = Some true;
                  native;
                  text = text_of_tool_content content;
                  is_error = false;
                  content;
                }
          | Message.Error { error; content; _ } ->
              let content = Option.value content ~default:[] in
              Some
                {
                  id;
                  name;
                  executed = executed = Some true;
                  native;
                  text =
                    (if content <> [] then text_of_tool_content content
                     else error.message);
                  is_error = true;
                  content;
                }
          | _ -> None)
      | _ -> None)
    content

(* Hosted Responses items to replay verbatim: a provider-executed
   result stored as JSON text under the $opencodeJsonResult marker
   whose item id matches the native itemId (to-llm-message.ts). *)
let hosted_items (request : Session_runner.request) =
  List.concat_map
    (function
      | Message.Assistant { content; _ } ->
          tool_result_details content
          |> List.filter_map (fun result ->
                 if not result.executed then None
                 else
                   let native = Option.value result.native ~default:[] in
                   let marker =
                     List.assoc_opt "$opencodeJsonResult" native
                     = Some (Message.Bool true)
                   in
                   let item_id =
                     match List.assoc_opt "itemId" native with
                     | Some (Message.String id) -> Some id
                     | _ -> (
                         List.find_map
                           (function
                             | _, Message.Object fields -> (
                                 match List.assoc_opt "itemId" fields with
                                 | Some (Message.String id) -> Some id
                                 | _ -> None)
                             | _ -> None)
                           native)
                   in
                   match (marker, result.content) with
                   | true, [ Message.ToolText { text } ] -> (
                       match Json.parse text with
                       | Ok json ->
                           let item = message_json_of_json json in
                           let id =
                             match item with
                             | Message.Object fields -> (
                                 match List.assoc_opt "id" fields with
                                 | Some (Message.String id) -> Some id
                                 | _ -> None)
                             | _ -> None
                           in
                           if id <> None && id = item_id then Some item
                           else None
                       | Error _ -> None)
                   | _ -> None)
      | _ -> [])
    request.history

(* Native message lowering for Mistral/Cohere/Alibaba, sharing the
   canonical user parts (AttachmentPaths included). *)
let canonical_user_parts ?paths (message : Message.t) =
  match user_parts ?paths message with
  | Some parts -> parts
  | None ->
      let text = user_text message in
      if text = "" then [] else [ Ai_core.Content_part.Text text ]

let mistral_messages ?paths (request : Session_runner.request) =
  List.concat_map
    (function
      | Message.User _ as message ->
          let parts = canonical_user_parts ?paths message in
          if parts = [] then []
          else [ Provider_mistral.user_of_canonical parts ]
      | Message.Synthetic { text; _ } ->
          [ Provider_mistral.User [ Provider_mistral.Text text ] ]
      | (Message.LocationSwitched _ | Message.Skill _ | Message.Shell _) as message ->
          (match Message.llm_user_text message with
           | Some text -> [ Provider_mistral.User [ Provider_mistral.Text text ] ]
           | None -> [])
      | Message.System { text; _ } -> [ Provider_mistral.System text ]
      | Message.Assistant { content; _ } ->
          reject_compaction ~route:"Mistral Chat" content;
          let text, reasoning, _signature, calls, _results =
            assistant_parts content
          in
          let parts =
            (match reasoning with
             | Some reasoning ->
                 [
                   Provider_mistral.AReasoning
                     { text = reasoning; native_thinking = None };
                 ]
             | None -> [])
            @ (if text = "" then [] else [ Provider_mistral.AText text ])
            @ List.map
                (fun call -> Provider_mistral.ATool_call call)
                calls
          in
          let assistant =
            if parts = [] then [] else [ Provider_mistral.Assistant parts ]
          in
          let results =
            tool_result_details content
            |> List.filter (fun result -> not result.executed)
            |> List.map (fun result ->
                   {
                     Provider_mistral.id = result.id;
                     name = result.name;
                     result =
                       `Content
                         (List.map
                            (function
                              | Message.ToolText { text } ->
                                  Provider_mistral.CText text
                              | Message.ToolFile { uri; mime; name } ->
                                  Provider_mistral.CFile { mime; uri; name })
                            (if result.content = [] then
                               [ Message.ToolText { text = result.text } ]
                             else result.content));
                   })
          in
          assistant
          @
          if results = [] then []
          else [ Provider_mistral.Tool_results results ]
      | Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _
      | Message.Compaction _ ->
          [])
    (Compaction.window_history request.history)

let cohere_messages ?paths (request : Session_runner.request) =
  List.concat_map
    (function
      | Message.User _ as message ->
          let parts = canonical_user_parts ?paths message in
          if parts = [] then []
          else [ Provider_cohere.user_of_canonical parts ]
      | Message.Synthetic { text; _ } ->
          [ Provider_cohere.User [ Provider_cohere.Text text ] ]
      | (Message.LocationSwitched _ | Message.Skill _ | Message.Shell _) as message ->
          (match Message.llm_user_text message with
           | Some text -> [ Provider_cohere.User [ Provider_cohere.Text text ] ]
           | None -> [])
      | Message.System { text; _ } -> [ Provider_cohere.System_update text ]
      | Message.Assistant { content; _ } ->
          reject_compaction ~route:"Cohere Chat" content;
          let text, reasoning, _signature, calls, _results =
            assistant_parts content
          in
          let parts =
            (match reasoning with
             | Some reasoning -> [ Provider_cohere.Thinking reasoning ]
             | None -> [])
            @ (if text = "" then [] else [ Provider_cohere.Text text ])
            @ List.map
                (fun (call : Provider_openai.tool_call) ->
                  Provider_cohere.Tool_call
                    { id = call.id; name = call.name; input = call.input })
                calls
          in
          let assistant =
            if parts = [] then [] else [ Provider_cohere.Assistant parts ]
          in
          let results =
            tool_result_details content
            |> List.filter (fun result -> not result.executed)
            |> List.map (fun result ->
                   Provider_cohere.Tool_result
                     {
                       id = result.id;
                       name = result.name;
                       result =
                         (if
                            List.exists
                              (function
                                | Message.ToolFile _ -> true | _ -> false)
                              result.content
                          then
                            Provider_cohere.Content_result
                              (List.map
                                 (function
                                   | Message.ToolText { text } ->
                                       Provider_cohere.Tool_text text
                                   | Message.ToolFile { uri; mime; _ } ->
                                       Provider_cohere.Tool_file
                                         { mime; uri })
                                 result.content)
                          else Provider_cohere.Text_result result.text);
                     })
          in
          assistant @ results
      | Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _
      | Message.Compaction _ ->
          [])
    (Compaction.window_history request.history)

let alibaba_chat_messages ?paths (request : Session_runner.request) =
  let system =
    List.filter (fun text -> text <> "") request.system
    |> List.map (fun text -> Provider_alibaba.Chat_system text)
  in
  let history =
    List.concat_map
      (function
        | Message.User _ as message -> (
            match user_parts ?paths message with
            | Some parts -> [ Provider_alibaba.Chat_user_content parts ]
            | None ->
                let text = user_text message in
                if text = "" then [] else [ Provider_alibaba.Chat_user text ])
        | Message.Synthetic { text; _ } ->
            [ Provider_alibaba.Chat_user text ]
        | (Message.LocationSwitched _ | Message.Skill _ | Message.Shell _) as message ->
            (match Message.llm_user_text message with
             | Some text -> [ Provider_alibaba.Chat_user text ]
             | None -> [])
        | Message.System { text; _ } ->
            [ Provider_alibaba.Chat_system_update text ]
        | Message.Assistant { content; _ } ->
            reject_compaction ~route:"OpenAI Chat" content;
            let text, reasoning, _signature, calls, results =
              assistant_parts content
            in
            let assistant =
              if text = "" && reasoning = None && calls = [] then []
              else
                [
                  Provider_alibaba.Chat_assistant
                    { text; reasoning; tool_calls = calls };
                ]
            in
            assistant
            @ List.map
                (fun (id, content, _is_error, parts) ->
                  match parts with
                  | Some parts ->
                      Provider_alibaba.Chat_tool_result_content
                        { id; content = parts }
                  | None ->
                      Provider_alibaba.Chat_tool_result { id; content })
                results
        | Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _
        | Message.Compaction _ ->
            [])
      (Compaction.window_history request.history)
  in
  system @ history

let alibaba_messages_messages ?paths (request : Session_runner.request) =
  List.concat_map
    (function
      | Message.User _ as message -> (
          match user_parts ?paths message with
          | Some parts ->
              [ Provider_alibaba.Messages_user_content parts ]
          | None ->
              let text = user_text message in
              if text = "" then []
              else [ Provider_alibaba.Messages_user text ])
      | Message.Synthetic { text; _ } ->
          [ Provider_alibaba.Messages_user text ]
        | (Message.LocationSwitched _ | Message.Skill _ | Message.Shell _) as message ->
            (match Message.llm_user_text message with
             | Some text -> [ Provider_alibaba.Messages_user text ]
             | None -> [])
      | Message.System { text; _ } ->
          [ Provider_alibaba.Messages_system_update text ]
      | Message.Assistant { content; _ } ->
          let text, thinking, signature, calls, results =
            assistant_parts content
          in
          let reasoning =
            match thinking with
            | Some thinking ->
                [ { Provider_alibaba.text = thinking; signature } ]
            | None -> []
          in
          let assistant =
            if text = "" && reasoning = [] && calls = [] then []
            else
              [
                Provider_alibaba.Messages_assistant
                  { text; reasoning; tool_calls = calls };
              ]
          in
          List.map
            (fun (provider, _id, _encrypted, text) ->
              Provider_alibaba.Messages_assistant_compaction
                { provider; text })
            (compaction_parts content)
          @ assistant
          @ List.map
              (fun (id, content, is_error, parts) ->
                match parts with
                | Some parts ->
                    Provider_alibaba.Messages_tool_result_content
                      { id; content = parts; is_error }
                | None ->
                    Provider_alibaba.Messages_tool_result
                      { id; content; is_error })
              results
      | Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _
      | Message.Compaction _ ->
          [])
    (Compaction.window_history request.history)

(* History System messages are chronological updates lowered in
   place (native/wrapped), never hoisted into top-level system. *)
let anthropic_system (request : Session_runner.request) =
  List.filter (fun text -> text <> "") request.system

(* ---------- request construction ---------- *)

(* fitOutput cap for a compaction summary call (compaction.ts
   fitOutput), carried on the request config so legacy and
   extended routes honour it without a process-global ref that
   concurrent requests could observe. *)
let apply_output_cap ~cap = function
  | Some value -> (
      match cap with
      | Some cap -> Some (min cap value)
      | None -> Some value)
  | None -> cap

(* model-request.ts outputLimit: the catalog output limit fitted to
   the room the prompt leaves in the context window (primary keeps
   WINDOW_HEADROOM). Without the fit, a model whose output limit
   equals its context (262144/262144) sends max_tokens=256000 and
   the provider rejects even a tiny prompt: requested = input +
   max_new_tokens exceeds the context. *)
let fitted_output_limit ~kind ~tools (model : Models_catalog.model_info)
    (request : Session_runner.request) =
  let limit =
    {
      Compaction.context = model.limit_context;
      input = Option.value model.limit_input ~default:0;
      output = model.limit_output;
    }
  in
  let estimate =
    Compaction.estimate_prompt ~system:request.system
      ~tools:
        (List.map
           (fun (tool : Provider_openai.tool) ->
             tool.name ^ tool.description
             ^ Provider_openai.json_to_string tool.input_schema)
           tools)
      ~model:request.model
      (Compaction.window_entries request.history)
  in
  Compaction.output_limit ~input_tokens:estimate
    ~headroom:(if kind = "primary" then 0.01 else 0.)
    limit

let generation_int names settings body =
  List.find_map
    (fun name ->
      first_some [ json_int_field name body; json_int_field name settings ])
    names

let generation_float names settings body =
  List.find_map
    (fun name ->
      first_some
        [ json_float_field name body; json_float_field name settings ])
    names

let generation_string names settings body =
  List.find_map
    (fun name ->
      first_some
        [ json_string_field name body; json_string_field name settings ])
    names

let generation_stop settings body =
  let from json =
    match json_field "stop" json with
    | Some (Json.String value) -> Some [ value ]
    | Some (Json.Array values) ->
        let strings =
          List.filter_map Json.as_string values
        in
        if strings = [] then None else Some strings
    | _ -> (
        match json_field "stopSequences" json with
        | Some (Json.Array values) ->
            let strings = List.filter_map Json.as_string values in
            if strings = [] then None else Some strings
        | _ -> None)
  in
  first_some [ from body; from settings ]

let apply_body_overlay body overlay =
  match overlay with
  | None -> body
  | Some (Json.Object fields) ->
      let overlay =
        Json.Object
          (List.filter
             (fun (name, _) ->
               not
                 (List.mem name
                    [
                      "apiKey";
                      "authToken";
                      "accessToken";
                      "gatewayApiKey";
                      "baseURL";
                      "timeout";
                      "headerTimeout";
                      "chunkTimeout";
                      "maxTokens";
                      "maxOutputTokens";
                      "topP";
                      "topK";
                      "frequencyPenalty";
                      "presencePenalty";
                      "reasoningEffort";
                      "stopSequences";
                    ]))
             fields)
      in
      let merged =
        Models_catalog.merge_overlay
          (Some (json_of_message_json body))
          (Some overlay)
      in
      Option.value
        (Option.map message_json_of_json merged)
        ~default:body
  | Some _ -> body

let force_stream_and_model body model_id =
  match body with
  | Message.Object fields ->
      let fields =
        List.filter
          (fun (name, _) -> name <> "stream" && name <> "model")
          fields
      in
      Message.Object
        (("model", Message.String model_id)
        :: fields
        @ [ ("stream", Message.Bool true) ])
  | body -> body

(* session/model-request.ts http.headers, in the original order:
   affinity is SessionAffinity.get (parent, else fork source, else
   the session itself); parent headers appear only for children;
   x-opencode-project is session.projectID, always present in the
   original, so an unset project falls back to the global ID. *)
let affinity_of config (request : Session_runner.request) =
  match config.parent_session_id with
  | Some parent -> parent
  | None -> (
      match config.fork_session_id with
      | Some fork -> fork
      | None -> request.session_id)

(* model-request.ts: request.affinity strips ses_ only for the
   ses_ + 64 hex form. *)
let request_affinity config request =
  let affinity = affinity_of config request in
  let is_hex c =
    (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
  in
  if
    String.length affinity = 68
    && String.sub affinity 0 4 = "ses_"
    && String.for_all is_hex (String.sub affinity 4 64)
  then String.sub affinity 4 64
  else affinity

(* Body prompt_cache_key affinity (protocols/shared.ts
   acceptsAffinity/sendsPromptCacheKey, schema/options.ts cache):
   compatibility.supportsPromptCacheKey (carried in settings, see
   Models_catalog.with_prompt_cache_compatibility) overrides the
   package capability either way. Chat packages declaring
   cache.affinity = true: openai/azure/meta/moonshot chat,
   cerebras, deepinfra, digitalocean, fireworks, openrouter
   (providers/*.ts), plus the catalog providers the
   prompt-cache-key plugin marks (plugin/provider/
   prompt-cache-key.ts). None leaves it to the protocol default:
   OpenAI Chat omits the key, Responses/Mistral/Venice send it. *)
let prompt_cache_affinity ~provider_id ~package ~settings =
  match json_bool_field "supportsPromptCacheKey" settings with
  | Some _ as value -> value
  | None ->
      if
        List.mem provider_id
          [
            "abliteration-ai"; "aihubmix"; "anyapi"; "auriko"; "edenai";
            "jalapeno"; "llama"; "morph"; "snowflake-cortex";
            "tencent-tokenhub"; "upstage"; "venice";
          ]
        || List.mem (normalize_package package)
             [
               "@opencode/ai/providers/openai/chat";
               "@opencode/ai/providers/azure/chat";
               "@opencode/ai/providers/cerebras";
               "@opencode/ai/providers/deepinfra";
               "@opencode/ai/providers/digitalocean/chat";
               "@opencode/ai/providers/fireworks";
               "@opencode/ai/providers/meta/chat";
               "@opencode/ai/providers/moonshot/chat";
               "@opencode/ai/providers/openrouter";
               "@opencode/ai/providers/venice";
             ]
      then Some true
      else None

(* request.cache = "none" (shared.ts sendsPromptCacheKey): settings
   cache false / "none" disables body-level prompt_cache_key on
   every protocol; header affinity is unaffected. *)
let cache_none_of settings =
  json_bool_field "cache" settings = Some false
  || json_string_field "cache" settings = Some "none"

(* openai-chat.ts lowerOptions: only an explicit affinity = true
   sends prompt_cache_key. *)
let chat_prompt_cache_key config request ~provider_id ~package ~settings =
  if
    prompt_cache_affinity ~provider_id ~package ~settings = Some true
    && not (cache_none_of settings)
  then Some (prompt_cache_key (request_affinity config request))
  else None

(* open-responses.ts lowerGeneration: sends unless affinity is
   explicitly false or caching is off. *)
let responses_prompt_cache_key config request ~provider_id ~package
    ~settings =
  if
    prompt_cache_affinity ~provider_id ~package ~settings = Some false
    || cache_none_of settings
  then None
  else Some (prompt_cache_key (request_affinity config request))

let session_headers config (request : Session_runner.request) =
  let affinity = affinity_of config request in
  let parent =
    match config.parent_session_id with
    | Some parent -> parent
    | None -> ""
  in
  [
    ("x-opencode-session-id", request.session_id);
  ]
  @ (match config.parent_session_id with
     | Some _ -> [ ("x-opencode-parent-session-id", parent) ]
     | None -> [])
  @ [
      ("x-session-affinity", affinity);
      ("X-Session-Id", affinity);
    ]
  @ (match config.parent_session_id with
     | Some _ -> [ ("x-parent-session-id", parent) ]
     | None -> [])
  @ [
      ( "User-Agent",
        Printf.sprintf "opencode/%s/%s/%s" config.app_channel
          config.app_version config.app_name );
      ( "x-opencode-project",
        Option.value config.project_id ~default:"global" );
      ("x-opencode-session", affinity);
      ("x-opencode-client", config.app_name);
    ]
  @
  (* chatgpt.ts model.request: session-id is the affinity id,
     thread-id / x-client-request-id are this session. *)
  match openai_oauth_method config with
  | Some ("chatgpt-token-sharing", _) ->
      [
        ("session-id", affinity);
        ("thread-id", request.session_id);
        ("x-client-request-id", request.session_id);
      ]
  | _ -> []


(* plugin/optimize.ts: provider prompt rules transform the first
   system part once the model is known, unless the agent sets its
   own system prompt. Tool names are the advertised definitions. *)
let optimize_system config (request : Session_runner.request)
    (model : Models_catalog.model_info) =
  if request.agent.Agent.system <> None then request
  else
    match request.system with
    | [] -> request
    | first :: rest ->
        let tools =
          if model.capabilities.tools then
            List.map
              (fun (tool : Provider_openai.tool) -> tool.name)
              config.tools
          else []
        in
        let output_schema fields required =
          Message.Object
            [
              ("type", Message.String "object");
              ("properties", Message.Object fields);
              ( "required",
                Message.Array
                  (List.map (fun name -> Message.String name) required) );
              ("additionalProperties", Message.Bool false);
            ]
        in
        let str_field =
          Message.Object [ ("type", Message.String "string") ]
        in
        (* v2.5.1 binary catalog rendering (captured): partial
           catalog header, multiline search signature, namespace
           tool counts. The instructions-source delta machinery
           keeps its block codec for change detection, but the
           initial / full-replacement text shown to the model is
           this rendering, not the source-HEAD Namespaces form. *)
        let v251_catalog entries =
          System_prompt.codemode_catalog
            ({
               System_prompt.path = "classify";
               description = "";
               signature = "";
               pinned = false;
               namespace_description = [];
             }
            :: List.filter_map
                 (fun (entry : Codemode_exec.tool_entry) ->
                   if
                     List.mem entry.path
                       [
                         "automation.resume";
                         "opencode.session.prompt";
                         "opencode.list_mcp_events";
                       ]
                   then None
                   else
                     Some
                       {
                         System_prompt.path = entry.path;
                         description = entry.description;
                         signature = entry.signature;
                         pinned =
                           entry.pinned
                           && not
                                (List.mem entry.path
                                   [
                                     "generate_image";
                                     "generate_video";
                                     "opencode.session.create";
                                   ]);
                         namespace_description =
                           entry.namespace_description;
                       })
                 entries)
        in
        let catalog_output_schemas =
          [
            ( "opencode_session_move",
              output_schema
                [
                  ( "sessionID",
                    Message.Object
                      [
                        ("type", Message.String "string");
                        ("pattern", Message.String "^ses");
                      ] );
                  ("directory", str_field);
                ]
                [ "sessionID"; "directory" ] );
            ( "opencode_worktree_create",
              output_schema [ ("directory", str_field) ] [ "directory" ] );
            ( "opencode_worktree_list",
              output_schema
                [
                  ( "worktrees",
                    Message.Object
                      [
                        ("type", Message.String "array");
                        ( "items",
                          output_schema
                            [
                              ("directory", str_field);
                              ("strategy", str_field);
                            ]
                            [ "directory" ] );
                      ] );
                ]
                [ "worktrees" ] );
            ( "opencode_worktree_remove",
              output_schema
                [
                  ("directory", str_field);
                  ( "removed",
                    Message.Object [ ("type", Message.String "boolean") ] );
                ]
                [ "directory"; "removed" ] );
          ]
        in
        let catalog =
          if List.mem "execute" tools && config.catalog_state <> None then
            let state = Option.get config.catalog_state in
            let entries =
              Codemode_exec.registry_entries ~mode:config.catalog_mode
                ~input_schemas:tool_schemas
                ~output_schemas:(catalog_output_schemas @ tool_output_schemas)
                ~gates:config.catalog_gates
                ?artifact_description:
                  config.catalog_artifact_description
                ~image:config.catalog_image ~video:config.catalog_video
                ~hidden:!catalog_hidden
                ~denied_actions:!catalog_denied_actions
                ~extra_entries:!simulated_catalog_entries
                ~local:(fst !catalog_local) ~local_id:(snd !catalog_local)
                ()
            in
            let inventory = Codemode_exec.catalog_inventory entries in
            let source = Codemode.instructions_source (Some inventory) in
            let observed = Instructions.read_sources [ source ] in
            let previous_hashes =
              List.map
                (fun (key, value) ->
                  (key, Instructions.instruction_hash value))
                !state
            in
            let admission =
              Instructions.diff_sources observed (Some previous_hashes)
            in
            let delta =
              List.map
                (fun (key, change) ->
                  ( key,
                    match change with
                    | `Removed -> None
                    | `Hash hash -> List.assoc_opt hash admission.blobs ))
                admission.delta
            in
            let text =
              Instructions.render_update_sources [ source ] !state delta
            in
            let replacement_prefix =
              "Code Mode catalog updated. This catalog replaces the \
               previous one:\n\n"
            in
            let text =
              if text = "" then text
              else if !state = [] then v251_catalog entries
              else if
                String.length text >= String.length replacement_prefix
                && String.sub text 0 (String.length replacement_prefix)
                   = replacement_prefix
              then replacement_prefix ^ v251_catalog entries
              else text
            in
            (match config.catalog_state_on_change with
             | Some persist ->
                 persist delta
                   (List.map
                      (fun (key, change) ->
                        ( key,
                          match change with
                          | `Removed -> None
                          | `Hash hash -> Some hash ))
                      admission.delta)
                   text (!state = [])
             | None -> ());
            state :=
              List.fold_left
                (fun acc (key, value) ->
                  match value with
                  | None -> List.remove_assoc key acc
                  | Some json -> (key, json) :: List.remove_assoc key acc)
                !state delta;
            (match config.on_catalog_state with
             | Some persist -> persist !state
             | None -> ());
            if text = "" then [] else [ text ]
          else if List.mem "execute" tools then
            let entries =
              Codemode_exec.registry_entries ~mode:config.catalog_mode
                ~input_schemas:tool_schemas
                ~output_schemas:(catalog_output_schemas @ tool_output_schemas)
                ~gates:config.catalog_gates
                ?artifact_description:
                  config.catalog_artifact_description
                ~image:config.catalog_image ~video:config.catalog_video
                ~hidden:!catalog_hidden
                ~denied_actions:!catalog_denied_actions
                ~extra_entries:!simulated_catalog_entries
                ~local:(fst !catalog_local) ~local_id:(snd !catalog_local)
                ()
            in
            [ v251_catalog entries ]
          else []
        in
        let skills =
          if
            List.mem "skill" tools
            && not
                 (List.exists
                    (fun part ->
                      let needle = "<available_skills>" in
                      let rec find i =
                        i + String.length needle <= String.length part
                        && (String.sub part i (String.length needle) = needle
                           || find (i + 1))
                      in
                      find 0)
                    rest)
          then [ "\n" ^ System_prompt.skills_guidance ^ "\n" ]
          else []
        in
        let rest =
          match List.rev rest with
          | last :: before ->
              List.rev ((last ^ "\n" ^ System_prompt.worktree_hint) :: before)
          | [] -> [ System_prompt.worktree_hint ]
        in
        {
          request with
          system =
            System_prompt.apply_optimize first ~model_id:model.model_id
              ~name:model.name ?family:model.family tools
            :: System_prompt.identity ~name:model.name
                 ~provider_id:model.provider_id ~model_id:model.model_id
            :: (catalog @ skills @ rest);
        }

(* Native provider options ride settings/body under their camelCase
   names; they are consumed by the adapter, never overlaid raw. *)
let native_json settings overlay keys =
  Message.Object
    (List.filter_map
       (fun name ->
         match
           first_some [ json_field name overlay; json_field name settings ]
         with
         | Some value -> Some (name, message_json_of_json value)
         | None -> None)
       keys)

let native_keys_of_route = function
  | Mistral_chat -> Provider_mistral.native_keys
  | Cohere_chat -> Provider_cohere.native_keys
  | Alibaba_chat ->
      [
        "reasoningEffort"; "enableThinking"; "thinkingBudget";
        "preserveThinking"; "clearThinking"; "thinking"; "toolStream";
        "parallelToolCalls"; "repetitionPenalty"; "responseFormat";
        "enableSearch"; "searchOptions"; "region"; "workspaceID";
      ]
  | Alibaba_messages ->
      [ "effort"; "thinking"; "region"; "workspaceID" ]
  | Anthropic_messages ->
      [
        "thinking"; "contextManagement"; "context_management"; "metadata";
        "serviceTier"; "service_tier"; "speed"; "container";
        "inferenceGeo"; "inference_geo"; "cacheControl"; "cache_control";
        "outputConfig"; "output_config";
      ]
  | Openai_chat -> []

let body_or_fail = function
  | Ok body -> body
  | Error (error : Provider_openai.error) -> failwith error.message

let prepare_inner config (request : Session_runner.request) =
  match resolve config request with
  | Error _ as error -> error
  | Ok resolved ->
      let request = optimize_system config request resolved.model in
      (* model-request.ts prepare: unsupportedParts, then
         boundMedia with learned caps. *)
      let history =
        Media_lowering.unsupported_history
          ~capabilities_input:resolved.model.capabilities.input
          ~provider:(Some resolved.model.provider_id)
          ~api:(Some (route_api_name resolved.route))
          request.history
      in
      let history, _sent =
        Media_limit_wire.bound_history ~session_id:request.session_id
          ~route:
            (Media_limit_wire.route
               ~provider_id:resolved.model.provider_id
               ~model_id:resolved.model.model_id
               ~base_url:resolved.base_url)
          history
      in
      let request = { request with history } in
      let paths = config.attachment_paths request.history in
      let settings = resolved.settings in
      let overlay = resolved.body_overlay in
      let temperature =
        if resolved.model.capabilities.temperature = Some false then None
        else generation_float [ "temperature" ] settings overlay
      in
      let tools =
        if resolved.model.capabilities.tools then
          Provider3_wire.project_tools
            ?sanitizer:(Provider3_wire.sanitizer_of_settings settings)
            ?protocol_sanitizer:
              (if
                 List.mem resolved.model.provider_id
                   [ "moonshotai"; "moonshotai-cn"; "kimi-for-coding" ]
               then Some "moonshot"
               else None)
            ~model_id:resolved.model.model_id config.tools
        else []
      in
      let max_tokens =
        if
          resolved.model.provider_id = "openai"
          && (match openai_oauth_method config with
              | Some (("chatgpt-browser" | "chatgpt-headless"), _) -> true
              | _ -> false)
          && List.mem config.request_kind [ "context"; "compaction" ]
        then None
        else
        apply_output_cap ~cap:config.output_cap
          (match
             generation_int [ "maxTokens"; "max_tokens"; "maxOutputTokens" ]
               settings overlay
           with
           | Some value when value > 0 -> Some value
           | _ ->
               if config.request_kind = "title"
                  || config.request_kind = "generate"
               then None
               else
                 Some
                   (fitted_output_limit ~kind:config.request_kind ~tools
                      resolved.model request))
      in
      let body =
        match resolved.route with
        | Openai_chat ->
            let reasoning_effort =
              match
                generation_string
                  [ "reasoningEffort"; "reasoning_effort"; "effort" ]
                  settings overlay
              with
              | Some _ as value -> value
              | None -> (
                  match resolved.variant with
                  | Some variant
                    when List.mem variant.id
                           [
                             "none";
                             "minimal";
                             "low";
                             "medium";
                             "high";
                             "xhigh";
                             "max";
                           ] ->
                      Some variant.id
                  | _ -> None)
            in
            let provider_request =
              {
                (Provider_openai.default_request
                   ~provider:resolved.model.provider_id
                   ~model:resolved.model.model_id
                   (openai_messages ?paths request))
                with
                Provider_openai.base_url = resolved.base_url;
                tools;
                max_tokens;
                temperature;
                top_p = generation_float [ "topP"; "top_p" ] settings overlay;
                frequency_penalty =
                  generation_float
                    [ "frequencyPenalty"; "frequency_penalty" ]
                    settings overlay;
                presence_penalty =
                  generation_float
                    [ "presencePenalty"; "presence_penalty" ]
                    settings overlay;
                seed = generation_int [ "seed" ] settings overlay;
                stop = generation_stop settings overlay;
                reasoning_effort;
                stream_usage =
                  Option.value
                    (json_bool_field "streamUsage" settings)
                    ~default:true;
                store =
                  first_some
                    [ json_bool_field "store" overlay;
                      json_bool_field "store" settings ];
                prompt_cache_key =
                  chat_prompt_cache_key config request
                    ~provider_id:resolved.model.provider_id
                    ~package:resolved.package ~settings;
                service_tier =
                  generation_string [ "serviceTier" ] settings overlay;
                parallel_tool_calls =
                  first_some
                    [ json_bool_field "parallelToolCalls" overlay;
                      json_bool_field "parallelToolCalls" settings ];
                metadata = metadata_pairs settings overlay;
                safety_identifier =
                  generation_string [ "safetyIdentifier" ] settings overlay;
                verbosity =
                  generation_string [ "textVerbosity"; "verbosity" ] settings
                    overlay;
                cache = cache_policy_of_settings settings;
                cache_explicit = cache_explicit_of_settings settings;
                freeform_formats =
                  Option.value resolved.model.capabilities.tools_freeform
                    ~default:[];
                groq =
                  resolved.package = "@opencode/ai/providers/groq"
                  || resolved.model.provider_id = "groq";
                reasoning_format =
                  generation_string [ "reasoningFormat" ] settings overlay;
                include_reasoning =
                  first_some
                    [ json_bool_field "includeReasoning" overlay;
                      json_bool_field "includeReasoning" settings ];
                user = generation_string [ "user" ] settings overlay;
              }
            in
            Provider_openai.body provider_request
        | Anthropic_messages ->
            let thinking =
              match json_field "thinking" overlay with
              | Some _ -> None
              | None -> (
                  match json_field "thinking" settings with
                  | Some (Json.Object fields) -> (
                      match Json.find "type" (Json.Object fields) with
                      | Some (Json.String "adaptive") ->
                          Some Provider_anthropic.Adaptive
                      | Some (Json.String "disabled") ->
                          Some Provider_anthropic.Disabled
                      | Some (Json.String "enabled") ->
                          Some
                            (Provider_anthropic.Enabled
                               (Option.value
                                  (Option.bind
                                     (Json.find "budget_tokens"
                                        (Json.Object fields))
                                     Json.as_int)
                                  ~default:1024))
                      | _ -> None)
                  | Some (Json.Bool true) -> Some Provider_anthropic.Adaptive
                  | Some (Json.Bool false) -> Some Provider_anthropic.Disabled
                  | _ -> None)
            in
            let current_effort =
              generation_string
                [ "reasoningEffort"; "reasoning_effort"; "effort" ]
                settings overlay
            in
            let keep_effort_markers, frozen_effort =
              Provider3_wire.effort_plan
                ~protocol:Effort_updates.Anthropic_messages
                ~model_id:resolved.model.model_id
                ?updates_override:
                  (Provider3_wire.effort_override resolved.model settings)
                ?thinking:
                  (match thinking with
                   | Some Provider_anthropic.Disabled -> Some "disabled"
                   | Some Provider_anthropic.Adaptive -> Some "adaptive"
                   | Some (Provider_anthropic.Enabled _) -> Some "enabled"
                   | None -> None)
                ~current:current_effort request.history request.model
            in
            let provider_request =
              {
                (Provider_anthropic.default_request
                   ~model:resolved.model.model_id
                   (anthropic_messages ?paths ~keep_effort_markers request))
                with
                Provider_anthropic.system = anthropic_system request;
                tools;
                max_tokens;
                temperature;
                top_p = generation_float [ "topP"; "top_p" ] settings overlay;
                top_k = generation_int [ "topK"; "top_k" ] settings overlay;
                stop_sequences = generation_stop settings overlay;
                thinking;
                block_binding_capability =
                  resolved.model.capabilities.reasoning_block_binding;
                native_thinking =
                  Option.map message_json_of_json
                    (first_some
                       [ json_field "thinking" overlay;
                         (match json_field "thinking" settings with
                          | Some (Json.Object _) as value -> value
                          | _ -> None) ]);
                native_context_management =
                  Option.map message_json_of_json
                    (first_some
                       [
                         json_field "context_management" overlay;
                         json_field "context_management" settings;
                         json_field "contextManagement" overlay;
                         json_field "contextManagement" settings;
                       ]);
                metadata =
                  Option.map message_json_of_json
                    (first_some
                       [ json_field "metadata" overlay;
                         json_field "metadata" settings ]);
                service_tier =
                  generation_string [ "service_tier"; "serviceTier" ]
                    settings overlay;
                output_effort = frozen_effort;
                speed = generation_string [ "speed" ] settings overlay;
                container =
                  Option.map message_json_of_json
                    (first_some
                       [ json_field "container" overlay;
                         json_field "container" settings ]);
                inference_geo =
                  generation_string [ "inference_geo"; "inferenceGeo" ]
                    settings overlay;
                cache_control =
                  Option.map message_json_of_json
                    (first_some
                       [
                         json_field "cache_control" overlay;
                         json_field "cache_control" settings;
                         json_field "cacheControl" overlay;
                         json_field "cacheControl" settings;
                       ]);
                output_format =
                  Option.bind
                    (first_some
                       [
                         json_field "output_config" overlay;
                         json_field "output_config" settings;
                         json_field "outputConfig" overlay;
                         json_field "outputConfig" settings;
                       ])
                    (fun config ->
                      Option.map message_json_of_json
                        (json_field "format" (Some config)));
                system_updates =
                  resolved.model.capabilities.system_updates;
                tool_updates = resolved.model.capabilities.tools_updates;
                cache = cache_policy_of_settings settings;
                cache_explicit = cache_explicit_of_settings settings;
              }
            in
            Provider_anthropic.body provider_request
        | Mistral_chat ->
            let native =
              native_json settings overlay Provider_mistral.native_keys
            in
            let field name = Provider_openai.field name native in
            let options =
              {
                Provider_mistral.safe_prompt =
                  (match field "safePrompt" with
                   | Some (Message.Bool value) -> Some value
                   | _ -> None);
                document_image_limit =
                  Provider_openai.float_field "documentImageLimit" native;
                document_page_limit =
                  Provider_openai.float_field "documentPageLimit" native;
                parallel_tool_calls =
                  (match field "parallelToolCalls" with
                   | Some (Message.Bool value) -> Some value
                   | _ -> None);
                reasoning_effort =
                  Provider_openai.string_field "reasoningEffort" native;
                prompt_mode_reasoning =
                  field "promptMode" = Some (Message.String "reasoning");
                prompt_cache_key =
                  Provider_openai.string_field "promptCacheKey" native;
              }
            in
            let provider_request =
              {
                (Provider_mistral.default_request
                   ~provider:resolved.model.provider_id
                   ~model:resolved.model.model_id
                   (mistral_messages ?paths request))
                with
                Provider_mistral.system =
                  List.filter (fun text -> text <> "") request.system;
                tools;
                max_tokens;
                temperature;
                top_p = generation_float [ "topP"; "top_p" ] settings overlay;
                frequency_penalty =
                  generation_float
                    [ "frequencyPenalty"; "frequency_penalty" ]
                    settings overlay;
                presence_penalty =
                  generation_float
                    [ "presencePenalty"; "presence_penalty" ]
                    settings overlay;
                seed = generation_int [ "seed" ] settings overlay;
                stop = generation_stop settings overlay;
                (* mistral-chat.ts: options.promptCacheKey, else the
                   request affinity unclamped, unless affinity is
                   explicitly false or caching is off. *)
                affinity = Some (request_affinity config request);
                cache_none = cache_none_of settings;
                cache_affinity =
                  prompt_cache_affinity
                    ~provider_id:resolved.model.provider_id
                    ~package:resolved.package ~settings;
                options;
              }
            in
            body_or_fail (Provider_mistral.body provider_request)
        | Cohere_chat ->
            let native =
              native_json settings overlay Provider_cohere.native_keys
            in
            let thinking =
              match Provider_openai.field "thinking" native with
              | Some (Message.Object fields) ->
                  Some
                    {
                      Provider_cohere.thinking_type =
                        Provider_openai.string_field "type"
                          (Message.Object fields);
                      token_budget =
                        Provider_openai.int_field "tokenBudget"
                          (Message.Object fields);
                    }
              | _ -> None
            in
            let provider_request =
              {
                (Provider_cohere.default_request
                   ~provider:resolved.model.provider_id
                   ~model:resolved.model.model_id
                   (cohere_messages ?paths request))
                with
                Provider_cohere.system =
                  List.filter (fun text -> text <> "") request.system;
                tools =
                  List.map
                    (fun (tool : Provider_openai.tool) ->
                      Provider_cohere.tool ~name:tool.name
                        ~description:tool.description tool.input_schema)
                    tools;
                max_tokens;
                temperature;
                top_p = generation_float [ "topP"; "top_p" ] settings overlay;
                top_k = generation_int [ "topK"; "top_k" ] settings overlay;
                frequency_penalty =
                  generation_float
                    [ "frequencyPenalty"; "frequency_penalty" ]
                    settings overlay;
                presence_penalty =
                  generation_float
                    [ "presencePenalty"; "presence_penalty" ]
                    settings overlay;
                seed = generation_int [ "seed" ] settings overlay;
                stop = generation_stop settings overlay;
                thinking;
              }
            in
            body_or_fail (Provider_cohere.body provider_request)
        | Alibaba_chat ->
            let provider_request =
              {
                (Provider_alibaba.default_chat_request
                   ~model:resolved.model.model_id
                   (alibaba_chat_messages ?paths request))
                with
                Provider_alibaba.tools;
                max_tokens;
                temperature;
                top_p = generation_float [ "topP"; "top_p" ] settings overlay;
                top_k = generation_int [ "topK"; "top_k" ] settings overlay;
                native =
                  native_json settings overlay
                    (native_keys_of_route Alibaba_chat);
                cache = cache_policy_of_settings settings;
                cache_explicit = cache_explicit_of_settings settings;
                freeform_formats =
                  Option.value resolved.model.capabilities.tools_freeform
                    ~default:[];
              }
            in
            body_or_fail (Provider_alibaba.chat_body provider_request)
        | Alibaba_messages ->
            let provider_request =
              {
                (Provider_alibaba.default_messages_request
                   ~model:resolved.model.model_id
                   (alibaba_messages_messages ?paths request))
                with
                Provider_alibaba.system = anthropic_system request;
                tools;
                max_tokens;
                temperature;
                top_p = generation_float [ "topP"; "top_p" ] settings overlay;
                top_k = generation_int [ "topK"; "top_k" ] settings overlay;
                native =
                  native_json settings overlay
                    (native_keys_of_route Alibaba_messages);
                cache = cache_policy_of_settings settings;
                cache_explicit = cache_explicit_of_settings settings;
              }
            in
            body_or_fail (Provider_alibaba.messages_body provider_request)
      in
      let body =
        Provider3_wire.append_hosted Provider3_wire.Tools_array body
          (Provider3_wire.validate_hosted
             ~kind:
               (match resolved.route with
                | Anthropic_messages | Alibaba_messages ->
                    Provider3_wire.Hosted_anthropic
                | Mistral_chat -> Provider3_wire.Hosted_mistral
                | Cohere_chat -> Provider3_wire.Hosted_cohere
                | Openai_chat | Alibaba_chat -> Provider3_wire.Hosted_chat)
             ~model_id:resolved.model.model_id
             ?sanitizer:(Provider3_wire.sanitizer_of_settings settings)
             (Provider3_wire.hosted_declarations settings overlay))
      in
      let overlay = Provider3_wire.strip_hosted_overlay overlay in
      let overlay =
        match overlay with
        | Some (Json.Object fields) ->
            Some
              (Json.Object
                 (List.filter
                    (fun (name, _) ->
                      not (List.mem name (native_keys_of_route resolved.route)))
                    fields))
        | other -> other
      in
      let body =
        body |> fun body -> apply_body_overlay body overlay
        |> fun body -> force_stream_and_model body resolved.model.model_id
      in
      let headers =
        merge_header_options
          [
            (match resolved.route with
             | Anthropic_messages | Alibaba_messages ->
                 Some
                   [
                     ("anthropic-version", "2023-06-01");
                     ( "anthropic-beta",
                       Provider_anthropic.required_betas
                         ?existing:
                           (List.find_map
                              (fun (name, value) ->
                                if
                                  String.lowercase_ascii name
                                  = "anthropic-beta"
                                then Some value
                                else None)
                              resolved.headers)
                         body );
                   ]
             | Openai_chat | Mistral_chat | Cohere_chat | Alibaba_chat ->
                 None);
            Some resolved.headers;
            Some (session_headers config request);
            (* xai.ts: OpenAIChat api adds x-grok-conv-id from
               request.affinity. *)
            (match (resolved.model.provider_id, resolved.route) with
             | "xai", Openai_chat ->
                 Some
                   [ ("x-grok-conv-id", request_affinity config request) ]
             | _ -> None);
          ]
      in
      let headers, auth =
        gateway_header_move config resolved.snapshot
          ~package:resolved.package ~settings ~headers ~auth:resolved.auth
      in
      let transport_request =
        Provider_transport.make_request ~url:resolved.url
          ~body:(Provider_openai.json_to_string body)
          ~headers ~auth ~timeouts:resolved.timeouts
          ?encoding:
            (encoding_of config resolved.settings
               ~provider_id:resolved.model.provider_id
               ~base_url:resolved.base_url)
          ~curl_path:config.curl_path ()
      in
      Ok (resolved, transport_request)

(* Adapter media lowering raises Failure with the original
   invalidRequest wording. *)
let prepare config request =
  try prepare_inner config request
  with Failure message ->
    Error
      (make_provider_error ~type_:"provider.invalid-request" ~message ())

let stream ?on_event ?(include_raw = false) ?prepared config request =
  (* runner/{llm,step}.ts recoverMedia: a MediaLimit /
     PayloadTooLarge failure before any output records the learned
     cap and retries with trimmed media, at most
     MAX_MEDIA_RECOVERIES times. *)
  let rec attempt recoveries =
    match
      match (prepared, recoveries) with
      | Some prepared, r when r = Media_limit_wire.max_media_recoveries ->
          Ok prepared
      | _ -> prepare config request
    with
    | Error _ as error -> error
    | Ok (resolved, transport_request) ->
        let events = ref [] in
        let emit event =
          events := event :: !events;
          config.on_event event;
          Option.iter (fun callback -> callback event) on_event
        in
        let stream_parser ~include_done ~create ~step ~finish =
          let parser = create () in
          let on_payload payload =
            match step parser payload with
            | Ok events -> List.iter emit events
            | Error error ->
                raise (Provider_transport.Provider_error error)
          in
          try
            match
              Provider_transport.send_sse ~include_done
                transport_request ~on_payload
            with
            | Error error -> Error error
            | Ok info -> (
                match finish parser with
                | Ok events ->
                    List.iter emit events;
                    Ok info
                | Error error ->
                    Error (Provider_transport.of_provider_error error))
          with Provider_transport.Provider_error error ->
            Error (Provider_transport.of_provider_error error)
        in
        let custom_tools =
          Provider_openai.custom_tools config.tools
            (Option.value resolved.model.capabilities.tools_freeform
               ~default:[])
        in
        let result =
          match resolved.route with
          | Openai_chat ->
              Provider_transport.stream_openai ~include_raw ~custom_tools
                transport_request ~on_event:emit
          | Anthropic_messages ->
              Provider_transport.stream_anthropic ~include_raw
                transport_request ~on_event:emit
          | Mistral_chat ->
              stream_parser ~include_done:true
                ~create:(fun () ->
                  Provider_mistral.create_parser ~include_raw ())
                ~step:Provider_mistral.step
                ~finish:Provider_mistral.finish_events
          | Cohere_chat ->
              stream_parser ~include_done:false
                ~create:(fun () ->
                  Provider_cohere.create_parser ~include_raw ())
                ~step:Provider_cohere.step
                ~finish:Provider_cohere.finish_events
          | Alibaba_chat ->
              Provider_transport.stream_openai ~metadata_key:"alibaba"
                ~include_raw ~custom_tools transport_request ~on_event:emit
          | Alibaba_messages ->
              Provider_transport.stream_anthropic ~metadata_key:"alibaba"
                ~include_raw transport_request ~on_event:emit
        in
        (match result with
         | Ok _ -> Ok (List.rev !events)
         | Error error ->
             let route =
               Media_limit_wire.route
                 ~provider_id:resolved.model.provider_id
                 ~model_id:resolved.model.model_id
                 ~base_url:resolved.base_url
             in
             let _history, sent =
               Media_limit_wire.bound_history
                 ~session_id:request.session_id ~route request.history
             in
             if
               recoveries > 0 && !events = []
               && Media_limit_wire.record_failure
                    ~session_id:request.session_id ~route
                    ~problem:error.problem ~message:error.message ~sent
             then attempt (recoveries - 1)
             else Error (error_of_transport error))
  in
  attempt Media_limit_wire.max_media_recoveries

let provider config request = stream config request

let make_provider = provider
