(* Namespace built-in tools, mirroring opencode's tool/plugin/
   {opencode,machine,automation,artifact,cross-session,session-search,
   session-interrupt,mcp-resource,mcp-events}.ts registrations:
   options.namespace flattens the direct model name to
   [<namespace with dots as underscores>_<name>] (tool/runtime.ts
   effectiveName) while Code Mode calls them by dotted path
   (tools.opencode.session.rename). All of them default into Code
   Mode (codemode true/object); pinned only marks catalog priority.
   Namespace descriptions are registered once (editor.namespace).

   The leaves need host services (session store, worktree, machines,
   automations, artifacts, MCP); Tool_loop dispatch routes them to
   the context's namespace handler, and the validation and content
   shaping that does not need a service lives here with the
   original wording. *)

type definition = {
  namespace : string;
  name : string;
  id : string;
  description : string;
  permission_action : string;
  idempotent : bool;
  pinned : bool;
  async_ : bool option;
  native : Message.json option;
}

let effective_name definition =
  String.map (fun c -> if c = '.' then '_' else c) definition.namespace
  ^ "_" ^ definition.name

let qualified_path definition = definition.namespace ^ "." ^ definition.name

let namespace_descriptions =
  [
    ( "opencode",
      "Tools for managing OpenCode itself, such as working with sessions and \
       worktrees, searching the available models, and reading MCP resources." );
    ( "machine",
      "The other computers this server can work on. See which machines exist \
       and which are connected, to pick one or to run the same thing on \
       several. Use a machine by naming it in a path, such as `gpu:~/project`, \
       for the file tools or as the shell tool's workdir. Copy or move a file \
       between two machines, or between a machine and this server (an \
       unprefixed path, or `local:...`), or map a port on one to a port on \
       another. Two machines connect to each other directly for a transfer; a \
       transfer with this server streams through the server." );
    ( "automation",
      "Schedule recurring or one-off jobs (cron jobs, timers, reminders). Each \
       one runs a prompt or Code Mode action at a time, every interval, on a \
       cron or when a connected MCP server pushes an event. Use these when the \
       user asks you to schedule, remind, repeat or check back on something, \
       instead of waiting, sleeping or polling." );
  ]

let def ~namespace ~name ~id ~description ?permission_action
    ?(idempotent = false) ?(pinned = false) ?async_ ?native () =
  let definition =
    {
      namespace;
      name;
      id;
      description;
      permission_action = "";
      idempotent;
      pinned;
      async_;
      native;
    }
  in
  {
    definition with
    permission_action =
      Option.value permission_action ~default:(effective_name definition);
  }

let definitions =
  [
    (* tool/plugin/opencode.ts (id opencode.tools) *)
    def ~namespace:"opencode.session" ~name:"rename" ~id:"opencode.tools"
      ~description:
        "Rename a session, or omit sessionID to rename the current session. \
         Use a short, specific title that summarizes the work being done."
      ();
    def ~namespace:"opencode.session" ~name:"move" ~id:"opencode.tools"
      ~description:
        "Move a session to another directory, or omit sessionID to move the \
         current session. The current session moves at the next safe boundary; \
         do not run destination-dependent tools in the same execute call."
      ~pinned:true ();
    def ~namespace:"opencode" ~name:"worktree_create" ~id:"opencode.tools"
      ~description:"Create a named worktree. Returns its directory."
      ~pinned:true ();
    def ~namespace:"opencode" ~name:"worktree_list" ~id:"opencode.tools"
      ~description:"List a repository's worktrees." ~pinned:true
      ~idempotent:true ();
    def ~namespace:"opencode" ~name:"worktree_remove" ~id:"opencode.tools"
      ~description:
        "Remove a worktree. The repository location selects configuration; \
         directory identifies the worktree to remove."
      ~permission_action:"edit" ~pinned:true ();
    def ~namespace:"opencode" ~name:"models" ~id:"opencode.tools"
      ~description:
        "Search the models available to use. Use this to turn a model name the \
         user mentions into an exact reference for a tool that takes a model. \
         Check your own provider first. Prefer the standard offering unless \
         the user explicitly requests another tier. Use the listed pricing to \
         compare costs when available; missing pricing does not mean free."
      ~idempotent:true ();
    (* tool/plugin/cross-session.ts *)
    def ~namespace:"opencode.session" ~name:"create"
      ~id:"opencode.tool.cross-session"
      ~description:
        "Create independent sessions in existing directories only when \
         explicitly requested by the user. Use the built-in subagent tool for \
         ordinary delegation; subagents return results through their normal \
         final response, not session prompting tools."
      ~pinned:true ();
    def ~namespace:"opencode.session" ~name:"prompt"
      ~id:"opencode.tool.cross-session"
      ~description:
        "Send a user-requested instruction to another independent session, \
         immediately or queued. Use only when the user asks for cross-session \
         communication or it is necessary within an explicitly requested \
         cross-session workflow."
      ();
    (* tool/plugin/session-search.ts *)
    def ~namespace:"opencode.session" ~name:"search"
      ~id:"opencode.tool.session-search"
      ~description:
        "Find the user's past sessions, in this project unless scope is \
         \"all\". With query: full-text search over session titles, user and \
         assistant messages, and compaction summaries. Matches any query word, \
         ranked so messages with more and rarer words come first; supports \
         \"exact phrase\", prefix*, AND, OR, NOT. Returns the best-matching \
         sessions with up to 3 snippets and messageIDs each. Without query: \
         lists sessions, most recently updated first. Filter either way by \
         directory. Follow up with opencode.session.read({ sessionID, \
         messageID })."
      ~idempotent:true ();
    def ~namespace:"opencode.session" ~name:"read"
      ~id:"opencode.tool.session-search"
      ~description:
        "Read messages from one session, including history from before \
         compaction. With messageID (from opencode.session.search), returns \
         messages around it; direction \"before\" or \"after\" reads only one \
         side. Without messageID, reads the newest messages, or the oldest \
         with direction \"after\". Tool calls are one-line summaries in calls \
         unless full is true. To keep reading, pass older as messageID with \
         direction \"before\", or newer with direction \"after\"; pages never \
         repeat."
      ~idempotent:true ();
    (* tool/plugin/session-interrupt.ts *)
    def ~namespace:"opencode.session" ~name:"interrupt"
      ~id:"opencode.tool.session-interrupt"
      ~description:
        "Interrupt a session, and stop its background commands and subagents \
         too."
      ();
    (* tool/plugin/artifact.ts; create's description is rendered from
       the active providers at registration (renderCreateDescription),
       [artifact_create_description] below. *)
    def ~namespace:"opencode" ~name:"artifact_create"
      ~id:"opencode.tool.artifact"
      ~description:"Publish a new artifact to the default artifact provider or a named override."
      ();
    def ~namespace:"opencode" ~name:"artifact_read"
      ~id:"opencode.tool.artifact"
      ~description:
        "Read an artifact's metadata and file contents so you can inspect or \
         update it. Binary files and text past 64 KiB a file or 256 KiB in all \
         are listed in omitted with their byte size instead."
      ~idempotent:true ();
    def ~namespace:"opencode" ~name:"artifact_update"
      ~id:"opencode.tool.artifact"
      ~description:
        "Replace an existing artifact's files at the same ID and URL. Files a \
         read listed in omitted are kept unless you send that path, and can be \
         overwritten but not deleted; text files you were shown and leave out \
         are removed. A directory is the whole artifact, so a file it no \
         longer has is removed."
      ();
    def ~namespace:"opencode" ~name:"artifact_delete"
      ~id:"opencode.tool.artifact"
      ~description:"Delete an artifact and remove its stored copy." ();
    (* tool/plugin/mcp-resource.ts, mcp-events.ts *)
    def ~namespace:"opencode" ~name:"list_mcp_resources"
      ~id:"opencode.tools.mcp-resources"
      ~description:
        "List documents, records, and other data exposed by MCP servers. Use \
         this when the user refers to something that is not a local file, such \
         as a URI with a custom scheme, then load a match with \
         read_mcp_resource. Each entry names the server to read it from. \
         Templates are resources addressed by a parameter such as a record ID; \
         fill in the uriTemplate placeholders before reading."
      ~idempotent:true ();
    def ~namespace:"opencode" ~name:"read_mcp_resource"
      ~id:"opencode.tools.mcp-resources"
      ~description:
        "Read one MCP resource by server and URI. Not for local files. Always \
         return the full contents rather than slicing or filtering them; \
         oversized output is truncated automatically and the full content is \
         saved to a file you can read. Images and PDFs are shown to you \
         directly."
      ~idempotent:true ();
    def ~namespace:"opencode" ~name:"list_mcp_events"
      ~id:"opencode.tools.mcp-events"
      ~description:
        "List the events an MCP server sends. Use one as an automation's event \
         trigger."
      ~idempotent:true ();
    (* tool/plugin/machine.ts *)
    def ~namespace:"machine" ~name:"list" ~id:"opencode.tool.machine"
      ~description:
        "List the machines: each one's name (`id`) and `status`: `online` with \
         its system, chip and worker version (`os`, `arch`, `version`), \
         `offline`, `unpaired` while it is still waiting to join, or \
         `incompatible` with the `reason` its worker was refused."
      ~idempotent:true ();
    def ~namespace:"machine" ~name:"copy" ~id:"opencode.tool.machine"
      ~description:
        "Copy one file between two machines, or between a machine and this \
         server. A path names a machine (`gpu:~/data.bin`) or this server \
         (`/tmp/data.bin`, `local:~/data.bin`); two machines transfer directly, \
         while a transfer with this server streams through the server. Only \
         single files, not directories."
      ();
    def ~namespace:"machine" ~name:"move" ~id:"opencode.tool.machine"
      ~description:
        "Move one file between two machines, or between a machine and this \
         server. A path names a machine (`gpu:~/data.bin`) or this server \
         (`/tmp/data.bin`, `local:~/data.bin`); two machines transfer directly, \
         while a transfer with this server streams through the server. The \
         source is removed once the copy is written. Only single files, not \
         directories."
      ();
    def ~namespace:"machine" ~name:"forward" ~id:"opencode.tool.machine"
      ~description:
        "Map a loopback port on one machine to a loopback port on another: \
         each connection to `from` reaches `to`, directly between the two \
         machines, until `machine.unforward` or either machine disconnects. \
         Returns the forward's id."
      ();
    def ~namespace:"machine" ~name:"unforward" ~id:"opencode.tool.machine"
      ~description:"End a forward `machine.forward` started." ();
    (* tool/plugin/automation.ts *)
    def ~namespace:"automation" ~name:"create" ~id:"opencode.tool.automation"
      ~description:
        "Create an automation that runs a prompt, a Code Mode script, or a \
         shell command once at a set time, on an interval, on a cron, or when \
         an MCP server sends an event."
      ();
    def ~namespace:"automation" ~name:"update" ~id:"opencode.tool.automation"
      ~description:"Update an automation in place; omitted fields stay unchanged."
      ();
    def ~namespace:"automation" ~name:"list" ~id:"opencode.tool.automation"
      ~description:
        "List this project's automations with their status and next run, and \
         the current time."
      ~idempotent:true ();
    def ~namespace:"automation" ~name:"pause" ~id:"opencode.tool.automation"
      ~description:
        "Pause an automation. It keeps its settings and does not run until \
         resumed."
      ();
    def ~namespace:"automation" ~name:"resume" ~id:"opencode.tool.automation"
      ~description:
        "Resume a paused automation. A missed `at` runs once; repeating timers \
         resume at their next slot. Event watches request replay from their \
         saved cursor."
      ();
    def ~namespace:"automation" ~name:"delete" ~id:"opencode.tool.automation"
      ~description:"Delete an automation for good." ();
  ]

let find_effective name =
  List.find_opt (fun d -> effective_name d = name) definitions

let find_path path =
  List.find_opt (fun d -> qualified_path d = path) definitions

(* Registration gates (plugin effect bodies): machine tools need the
   machines flag on the local environment, automation the automations
   config, artifact the artifacts flag, session search/read the
   sqlite_fts flag. Everything else registers unconditionally. *)
type gates = {
  machines : bool;
  automations : bool;
  artifacts : bool;
  session_search : bool;
}

let all_gates =
  { machines = true; automations = true; artifacts = true; session_search = true }

(* Registration also depends on the environment: move/worktree
   and cross-session need the server's local host filesystem
   (environment.local); machine and automation need the local
   environment id (a bare server Location keeps them, a workspace
   sandbox gets neither). *)
let enabled ?(local = true) ?(local_id = true) gates definition =
  match definition.namespace with
  | "machine" -> gates.machines && local_id
  | "automation" -> gates.automations && local_id
  | _ ->
      if String.starts_with ~prefix:"artifact_" definition.name then
        gates.artifacts
      else if
        definition.namespace = "opencode.session"
        && (definition.name = "search" || definition.name = "read")
      then gates.session_search
      else if
        (definition.namespace = "opencode.session"
        && List.mem definition.name [ "move"; "create"; "prompt" ])
        || (definition.namespace = "opencode"
           && String.starts_with ~prefix:"worktree_" definition.name)
      then local
      else true

let enabled_definitions ?local ?local_id gates =
  List.filter (enabled ?local ?local_id gates) definitions

(* ---------- leaf validation / content (original wording) ---------- *)

let fields = function Message.Object fields -> fields | _ -> []

let string_field input name =
  match List.assoc_opt name (fields input) with
  | Some (Message.String value) -> Some value
  | _ -> None

let trim text =
  let text = String.trim text in
  let strip_seq seq s =
    let rec go s =
      if String.starts_with ~prefix:seq s then
        go (String.sub s (String.length seq) (String.length s - String.length seq))
      else if String.ends_with ~suffix:seq s then
        go (String.sub s 0 (String.length s - String.length seq))
      else s
    in
    go s
  in
  text |> strip_seq "\xc2\xa0" |> strip_seq "\xe3\x80\x80" |> String.trim

(* opencode.session.rename: title trimmed, empty refuses. *)
let rename_title input =
  match string_field input "title" with
  | Some title when trim title <> "" -> Ok (trim title)
  | _ -> Error "Session title must not be empty"

let renamed_content session_id title =
  Printf.sprintf "Renamed session %s to %s." session_id title

let moved_content session_id directory =
  Printf.sprintf "Moved session %s to %s." session_id directory

let worktree_created_content directory =
  Printf.sprintf "Created worktree in %s." directory

let worktree_removed_content directory =
  Printf.sprintf "Removed worktree %s." directory

(* opencode.ts removeFailure *)
let worktree_remove_failure ~directory ~kind ?strategy () =
  match kind with
  | `Directory_unavailable ->
      Printf.sprintf
        "Unable to remove worktree %s: the directory does not exist or is not \
         a directory."
        directory
  | `Invalid_directory ->
      Printf.sprintf
        "Unable to remove %s: it is not a worktree of this project. Use \
         worktree_list to see the project's worktrees."
        directory
  | `Strategy_unavailable ->
      Printf.sprintf
        "Unable to remove worktree %s: its worktree strategy %s is not \
         available."
        directory (Option.value strategy ~default:"")
  | `Force_required ->
      Printf.sprintf
        "Unable to remove worktree %s: it has modified or untracked files."
        directory
  | `Other -> Printf.sprintf "Unable to remove worktree %s." directory

(* cross-session create/prompt content *)
let session_created_content session_id directory ~prompt =
  Printf.sprintf "Created session %s in %s.%s" session_id directory
    (if prompt then " Initial prompt delivered." else "")

let prompt_delivered_content session_id =
  Printf.sprintf "Prompt delivered to session %s." session_id

let directory_missing directory =
  Printf.sprintf "Directory does not exist: %s" directory

let agent_cannot_run agent =
  Printf.sprintf "Agent %s can't run a session." agent

let depth_limit_reached limit =
  Printf.sprintf
    "Subagent depth limit reached (%d), so this session can't reach other \
     sessions. Put the result in your final response instead."
    limit

(* session-interrupt: caller and ancestors refuse *)
let interrupt_self_error = "A session can't interrupt itself or a session above it"

let interrupted_content session_id =
  Printf.sprintf "Interrupted session %s." session_id

(* artifact source: files xor directory *)
let artifact_source input =
  let files_ok =
    match List.assoc_opt "files" (fields input) with
    | Some (Message.Object entries) ->
        List.for_all
          (fun (_, v) -> match v with Message.String _ -> true | _ -> false)
          entries
    | _ -> false
  in
  let has_files = List.mem_assoc "files" (fields input) in
  let directory = string_field input "directory" in
  if has_files && not files_ok then
    Error "Expected files to be a record of strings"
  else
    match (has_files, directory) with
  | true, None -> Ok `Files
  | false, Some directory -> Ok (`Directory directory)
  | _ -> Error "Pass either files or directory"

let artifact_published_content ~title ~id ~provider ~url =
  Printf.sprintf "Published %s (%s via %s): %s" title id provider url

let artifact_updated_content ~title ~id ~url =
  Printf.sprintf "Updated %s (%s): %s" title id url

let artifact_deleted_content id = "Deleted " ^ id

let artifact_read_content ~title ~id ~file_count ~omitted =
  let omitted =
    String.concat ", "
      (List.map (fun (path, bytes) -> Printf.sprintf "%s (%d bytes)" path bytes) omitted)
  in
  Printf.sprintf "%s (%s · %d files)%s" title id file_count
    (if omitted = "" then "" else "; omitted: " ^ omitted)

(* renderCreateDescription *)
let artifact_create_description ~default_provider ~others =
  let describe (id, capabilities, audiences) =
    Printf.sprintf "%s [%s; %s]" id
      (String.concat ", " capabilities)
      (String.concat ", " audiences)
  in
  let default_id, default_prompt = default_provider in
  let lines =
    [
      "Publish a new artifact to the default artifact provider or a named \
       override.";
      Printf.sprintf "Default provider (%s): %s" (describe default_id)
        default_prompt;
    ]
  in
  let lines =
    if others = [] then lines
    else
      lines
      @ [
          Printf.sprintf
            "Other active providers (pass provider to override): %s."
            (String.concat ", " (List.map describe others));
        ]
  in
  String.concat "\n"
    (lines
    @ [
        "Without artifact.json, every file is served as is. With it, only the \
         assets folder is public: {\"assets\": \"dist\", \"spa\": true, \
         \"server\": \"server.js\", \"bindings\": [{\"name\": \"DB\", \"kind\": \
         \"sqlite\" | \"kv\" | \"blob\", \"migrations\": [\"migrations\"]}], \
         \"crons\": [{\"schedule\": \"0 * * * *\", \"path\": \
         \"/tasks/hourly\"}]}. Every key is optional, but name assets, server, \
         or both, and keep them, migrations and artifact.json apart. A \
         provider refuses what its capabilities lack.";
      ])

(* machine transfer path classification: [machine:path], [local:path]
   and unprefixed paths are this server. *)
let machine_of_path path =
  match String.index_opt path ':' with
  | Some i when i > 0 ->
      let prefix = String.sub path 0 i in
      let rest = String.sub path (i + 1) (String.length path - i - 1) in
      let name_ok =
        String.length prefix >= 2 && String.length prefix <= 63
        && prefix.[0] >= 'a' && prefix.[0] <= 'z'
        && String.for_all
             (fun c ->
               (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-')
             prefix
      in
      let rooted =
        rest <> "" && not (String.starts_with ~prefix:"//" rest)
        && (rest.[0] = '/' || rest.[0] = '~'
           || (String.length rest >= 3
              && ((rest.[0] >= 'A' && rest.[0] <= 'Z')
                 || (rest.[0] >= 'a' && rest.[0] <= 'z'))
              && rest.[1] = ':' && (rest.[2] = '/' || rest.[2] = '\\')))
      in
      if name_ok && rooted && prefix <> "local" then Some prefix else None
  | _ -> None

let transfer_check ~from ~to_ =
  let source = machine_of_path from in
  let target = machine_of_path to_ in
  if source = None && target = None then
    Error "At least one path must be on a machine, such as `gpu:~/file`."
  else if source = target then
    Error
      "Source and destination must be on different machines (or one on this \
       server); use the shell tool to copy or move files within one machine."
  else Ok ()

let transfer_content ~move ~from ~to_ =
  Printf.sprintf "%s %s to %s." (if move then "Moved" else "Copied") from to_

let forward_content ~from_machine ~from_port ~to_machine ~to_port ~id =
  Printf.sprintf "Forwarding %s:%d to %s:%d (%s)." from_machine from_port
    to_machine to_port id

(* automation summary lines (automation.ts summary/clip) *)
let clip text =
  (* JS length/clip in UTF-16 code units, never splitting a scalar. *)
  let units = ref 0 and cut = ref None in
  let i = ref 0 in
  while !i < String.length text do
    let c = Char.code text.[!i] in
    let len = if c < 0x80 then 1 else if c < 0xe0 then 2 else if c < 0xf0 then 3 else 4 in
    let len = min len (String.length text - !i) in
    units := !units + (if len = 4 then 2 else 1);
    if !units <= 79 then cut := Some (!i + len);
    i := !i + len
  done;
  if !units > 80 then
    String.sub text 0 (Option.value !cut ~default:0) ^ "…"
  else text

let json_string text = Json.to_string (Json.String text)

let trigger_summary trigger =
  match (string_field trigger "type", trigger) with
  | Some "at", _ ->
      "at " ^ Option.value (string_field trigger "at") ~default:""
  | Some "every", _ ->
      "every " ^ Option.value (string_field trigger "every") ~default:""
  | Some "cron", _ ->
      Printf.sprintf "cron \"%s\""
        (Option.value (string_field trigger "cron") ~default:"")
  | Some "event", _ ->
      Printf.sprintf "on %s %s"
        (Option.value (string_field trigger "server") ~default:"")
        (Option.value (string_field trigger "event") ~default:"")
  | _ -> ""

let action_summary action =
  match string_field action "type" with
  | Some "prompt" ->
      let target =
        match List.assoc_opt "to" (fields action) with
        | Some to_ -> (
            match string_field to_ "session" with
            | Some session -> session
            | None ->
                let subagent =
                  Option.value (string_field to_ "subagent") ~default:""
                in
                "subagent " ^ subagent
                ^
                match string_field to_ "model" with
                | Some model -> " on " ^ model
                | None -> "")
        | None -> ""
      in
      Printf.sprintf "prompt %s: %s" target
        (json_string (clip (Option.value (string_field action "prompt") ~default:"")))
  | Some "shell" ->
      "shell: "
      ^ json_string (clip (Option.value (string_field action "command") ~default:""))
  | Some "code" ->
      let code = Option.value (string_field action "code") ~default:"" in
      let first =
        String.split_on_char '\n' code
        |> List.find_opt (fun line -> trim line <> "")
        |> Option.map trim |> Option.value ~default:""
      in
      "code: " ^ json_string (clip first)
  | _ -> ""

let automation_summary view =
  let parts =
    [
      Printf.sprintf "%s \"%s\": %s (%s)"
        (Option.value (string_field view "id") ~default:"")
        (Option.value (string_field view "name") ~default:"")
        (trigger_summary
           (Option.value (List.assoc_opt "trigger" (fields view))
              ~default:(Message.Object [])))
        (Option.value (string_field view "tz") ~default:"");
      Option.value (string_field view "status") ~default:"";
    ]
  in
  let optional label field =
    match string_field view field with
    | Some value -> [ label ^ " " ^ value ]
    | None -> []
  in
  let parts =
    parts @ optional "next" "nextDueAt" @ optional "expires" "expires"
    @ optional "timeout" "timeout"
    @ [
        action_summary
          (Option.value (List.assoc_opt "action" (fields view))
             ~default:(Message.Object []));
      ]
    @ (match string_field view "lastOutput" with
      | Some output -> [ "output: " ^ json_string (clip output) ]
      | None -> [])
  in
  String.concat ", " (List.filter (fun part -> part <> "") parts)

let automation_changed_content verb view = verb ^ ": " ^ automation_summary view

let automation_list_content ~now views =
  String.concat "\n"
    (("Now: " ^ now)
    :: (if views = [] then [ "No automations." ]
        else List.map automation_summary views))

let automation_deleted_content id = Printf.sprintf "Deleted automation %s." id

(* mcp-resource: ui:// entries are client UI, not model content *)
let mcp_visible uri = not (String.starts_with ~prefix:"ui://" uri)

let mcp_not_connected server =
  Printf.sprintf "MCP server \"%s\" is not connected or does not expose resources" server

let mcp_events_not_connected server =
  Printf.sprintf "MCP server \"%s\" is not connected or sends no events" server

(* opencode.models search: own provider first, provider id, newest;
   browsing hides older family versions, search lists every match. *)
type model_entry = {
  provider_id : string;
  provider_name : string;
  id : string;
  name : string;
  released : int;
  family : string option;
}

let models_search ~own ~query ~provider ~all ~limit ~offset entries =
  let terms =
    match query with
    | None -> []
    | Some query ->
        String.lowercase_ascii query
        |> String.map (fun c ->
               if c = '\t' || c = '\n' || c = '\r' || c = '\x0b' || c = '\x0c'
               then ' '
               else c)
        |> String.split_on_char ' '
        |> List.filter (fun term -> term <> "")
  in
  let provider = Option.map String.lowercase_ascii provider in
  let contains haystack needle =
    let haystack = String.lowercase_ascii haystack in
    let rec go i =
      i + String.length needle <= String.length haystack
      && (String.sub haystack i (String.length needle) = needle || go (i + 1))
    in
    needle = "" || go 0
  in
  let matching =
    entries
    |> List.filter (fun entry ->
           match provider with
           | None -> true
           | Some provider ->
               String.lowercase_ascii entry.provider_id = provider
               || String.lowercase_ascii entry.provider_name = provider)
    |> List.filter (fun entry ->
           let text =
             entry.provider_id ^ "/" ^ entry.id ^ " " ^ entry.name
           in
           List.for_all (contains text) terms)
    |> List.sort (fun left right ->
           let own_rank entry = if Some entry.provider_id = own then 0 else 1 in
           match compare (own_rank left) (own_rank right) with
           | 0 -> (
               match
                 String.compare
                   (String.lowercase_ascii left.provider_id)
                   (String.lowercase_ascii right.provider_id)
               with
               | 0 -> compare right.released left.released
               | order -> order)
           | order -> order)
  in
  let matching =
    if all || terms <> [] then matching
    else
      List.filter
        (fun entry ->
          match entry.family with
          | None -> true
          | Some family ->
              let newest =
                List.find_opt
                  (fun other ->
                    other.provider_id = entry.provider_id
                    && other.family = Some family)
                  matching
              in
              (match newest with
              | Some newest -> newest.released = entry.released
              | None -> true))
        matching
  in
  let total = List.length matching in
  let page =
    matching
    |> List.filteri (fun i _ -> i >= offset && i < offset + limit)
  in
  let next = if offset + limit < total then Some (offset + limit) else None in
  (page, total, next)

(* Leaf permission assertions, mirroring the original plugin
   executes: only leaves whose execute asserts get a request here
   (rename/models/list/... assert nothing in the original, so a
   whole-tool deny reaches them only through snapshot filtering).
   - opencode.session.move: file-access authorizeExternal on the
     destination (the project's own worktrees are exempt in the
     original; the loop has no worktree list, so an outside-cwd
     worktree destination still asks here).
   - opencode.worktree_remove: edit on the directory (opencode.ts;
     no external_directory assert in the original).
   - machine.copy/move: authorizeExternal([source; target]), read
     on the source, edit on the target, and for a move edit on the
     source too (machine.ts).
   - machine.forward: machine_forward on "from to" (machine.ts).
   - opencode.list_mcp_resources / read_mcp_resource /
     list_mcp_events assert in the wire handler, which knows the
     registry (listing every server checks each server name) and
     runs the skill:// guard before the read assert.
   - opencode.artifact_create/update with a directory source:
     authorizeRead on the folder (external_directory + read);
     the original also asserts read on every published file and
     artifact_publish through the publish authorizer (the latter
     already wired in Tool_loop).
   Resources/saves follow the file tools' shapes: relative inside
   the cwd, absolute outside, [machine:path] on a machine, save
   ["*"] locally and ["machine:*"] on a machine
   (FileAccess.always). *)
type permission_request = {
  action : string;
  resources : string list;
  save : string list option;
  metadata : (string * string) list;
}

type perm_target = {
  resource : string;
  always : string;
  external_resource : string option; (* external_directory resource *)
  external_save : string option; (* external_directory save *)
}

let perm_target ~cwd ~directory path =
  match machine_of_path path with
  | Some machine ->
      let rest =
        String.sub path (String.length machine + 1)
          (String.length path - String.length machine - 1)
      in
      let boundary =
        if directory then rest else Tool_read.dirname rest
      in
      let external_resource = machine ^ ":" ^ boundary ^ "/*" in
      {
        resource = machine ^ ":" ^ rest;
        always = machine ^ ":*";
        external_resource = Some external_resource;
        external_save = Some external_resource;
      }
  | None ->
      let path =
        if String.starts_with ~prefix:"local:" path then
          String.sub path 6 (String.length path - 6)
        else path
      in
      (* The same FileAccess resolution as the file tools: internal
         is the cwd or the project worktree, and a symlink landing
         outside is external even when its lexical path is inside.
         A purely lexical contains check here let session.move,
         machine.copy/move and artifact directory sources reach
         outside through an in-workspace link without the
         external_directory approval read/write would ask for. *)
      let target =
        Tool_read.resolve_target ~cwd
          ~kind:
            (if directory then File_access.Directory
             else File_access.File)
          path
      in
      {
        resource = target.resource;
        always = "*";
        external_resource =
          Option.map
            (fun (external_ : File_access.external_directory) ->
              external_.resource)
            target.external_directory;
        external_save =
          Option.bind target.external_directory
            (fun (external_ : File_access.external_directory) ->
              external_.save);
      }

let external_request targets =
  let pairs =
    List.filter_map
      (fun target ->
        Option.map
          (fun resource -> (resource, target.external_save))
          target.external_resource)
      targets
    |> List.fold_left
         (fun acc ((resource, _) as pair) ->
           if List.exists (fun (seen, _) -> seen = resource) acc then acc
           else acc @ [ pair ])
         []
  in
  match pairs with
  | [] -> []
  | _ ->
      [
        {
          action = "external_directory";
          resources = List.map fst pairs;
          save =
            (if List.for_all (fun (_, save) -> save <> None) pairs then
               Some (List.filter_map snd pairs)
             else None);
          metadata = [];
        };
      ]

let leaf_request action target =
  {
    action;
    resources = [ target.resource ];
    save = Some [ target.always ];
    metadata = [];
  }

let permission_requests ~cwd definition input =
  match qualified_path definition with
  | "opencode.session.move" -> (
      match string_field input "directory" with
      | Some directory ->
          external_request [ perm_target ~cwd ~directory:true directory ]
      | None -> [])
  | "opencode.worktree_remove" -> (
      match string_field input "directory" with
      | Some directory ->
          [ leaf_request "edit" (perm_target ~cwd ~directory:true directory) ]
      | None -> [])
  | ("machine.copy" | "machine.move") as path -> (
      match (string_field input "from", string_field input "to") with
      | Some from, Some to_ ->
          let source = perm_target ~cwd ~directory:false from in
          let target = perm_target ~cwd ~directory:false to_ in
          external_request [ source; target ]
          @ [ leaf_request "read" source; leaf_request "edit" target ]
          @ (if path = "machine.move" then [ leaf_request "edit" source ]
             else [])
      | _ -> [])
  | "machine.forward" -> (
      let endpoint name =
        match List.assoc_opt name (fields input) with
        | Some endpoint -> (
            match
              ( string_field endpoint "machine",
                List.assoc_opt "port" (fields endpoint) )
            with
            | Some machine, Some (Message.Int port) ->
                Some (Printf.sprintf "%s:%d" machine port)
            | Some machine, Some (Message.Float port) ->
                Some (Printf.sprintf "%s:%d" machine (int_of_float port))
            | _ -> None)
        | None -> None
      in
      match (endpoint "from", endpoint "to") with
      | Some from, Some to_ ->
          let resource = from ^ " " ^ to_ in
          [
            {
              action = "machine_forward";
              resources = [ resource ];
              save = Some [ resource ];
              metadata = [];
            };
          ]
      | _ -> [])
  | "opencode.artifact_create" | "opencode.artifact_update" -> (
      match string_field input "directory" with
      | Some directory ->
          let target = perm_target ~cwd ~directory:true directory in
          external_request [ target ] @ [ leaf_request "read" target ]
      | None -> [])
  | _ -> []

(* ---------- input decode (tool/plugin/*.ts Input schemas) ----------

   Schema decode failures settle as invalid-arguments with one
   issue per field, never a defaulted empty string or a clamped
   number. Execute-time refusals (empty rename title, files xor
   directory, transfer shape, interrupt self) stay in [validate]
   below with their ToolFailure wording. *)

let decode definition input =
  let issues = ref [] in
  let issue path message = issues := !issues @ [ (path, message) ] in
  let field input name = List.assoc_opt name (fields input) in
  let req_string input path name =
    match field input name with
    | Some (Message.String value) -> Some value
    | Some _ ->
        issue path "Expected string";
        None
    | None ->
        issue path "Missing key";
        None
  in
  let opt_string input path name =
    match field input name with
    | None -> None
    | Some (Message.String value) -> Some value
    | Some _ ->
        issue path "Expected string";
        None
  in
  let non_empty path = function
    | Some value when value = "" ->
        issue path "Expected a length of at least 1"
    | _ -> ()
  in
  let req_non_empty input path name =
    let value = req_string input path name in
    non_empty path value;
    value
  in
  let opt_non_empty input path name =
    let value = opt_string input path name in
    non_empty path value;
    value
  in
  let starts_with path prefix = function
    | Some value when not (String.starts_with ~prefix value) ->
        issue path
          (Printf.sprintf "Expected a string starting with \"%s\"" prefix)
    | _ -> ()
  in
  let opt_bool input path name =
    match field input name with
    | None | Some (Message.Bool _) -> ()
    | Some _ -> issue path "Expected boolean"
  in
  let opt_int input path name ?min ?max () =
    let check value =
      (match min with
       | Some min when value < min ->
           issue path
             (Printf.sprintf "Expected a value greater than or equal to %d"
                min)
       | _ -> ());
      match max with
      | Some max when value > max ->
          issue path
            (Printf.sprintf "Expected a value less than or equal to %d" max)
      | _ -> ()
    in
    match field input name with
    | None -> ()
    | Some (Message.Int value) -> check value
    | Some (Message.Float value) when Float.is_integer value ->
        check (int_of_float value)
    | Some _ -> issue path "Expected integer"
  in
  let opt_enum input path name values =
    match opt_string input path name with
    | Some value when not (List.mem value values) ->
        issue path
          (Printf.sprintf "Expected %s"
             (String.concat " | "
                (List.map (fun value -> "\"" ^ value ^ "\"") values)))
    | _ -> ()
  in
  let session_id input path name ~required =
    let value =
      if required then req_string input path name
      else opt_string input path name
    in
    starts_with path "ses" value
  in
  let model_ref path = function
    | Some value ->
        let valid =
          match String.index_opt value '/' with
          | None -> false
          | Some slash ->
              let provider = String.sub value 0 slash in
              let rest =
                String.sub value (slash + 1)
                  (String.length value - slash - 1)
              in
              provider <> ""
              && (not (String.contains provider '#'))
              &&
              match String.index_opt rest '#' with
              | None -> rest <> ""
              | Some hash ->
                  let id = String.sub rest 0 hash in
                  let variant =
                    String.sub rest (hash + 1)
                      (String.length rest - hash - 1)
                  in
                  id <> "" && variant <> ""
                  && not (String.contains variant '#')
        in
        if not valid then
          issue path
            "Expected a string matching the pattern \
             ^[^/#]+/[^#]+(?:#[^#]+)?$"
    | None -> ()
  in
  let trigger path value =
    match value with
    | Message.Object _ -> (
        match string_field value "type" with
        | Some "at" ->
            ignore (req_string value (path ^ ".at") "at");
            ignore (opt_string value (path ^ ".tz") "tz")
        | Some "every" ->
            ignore (req_string value (path ^ ".every") "every");
            ignore (opt_string value (path ^ ".tz") "tz")
        | Some "cron" ->
            ignore (req_string value (path ^ ".cron") "cron");
            ignore (opt_string value (path ^ ".tz") "tz")
        | Some "event" ->
            ignore (req_non_empty value (path ^ ".server") "server");
            ignore (req_non_empty value (path ^ ".event") "event");
            (match field value "args" with
             | None | Some (Message.Object _) -> ()
             | Some _ -> issue (path ^ ".args") "Expected an object")
        | Some _ ->
            issue (path ^ ".type")
              "Expected \"at\" | \"every\" | \"cron\" | \"event\""
        | None -> issue (path ^ ".type") "Missing key")
    | _ -> issue path "Expected an object"
  in
  let target path value =
    match value with
    | Message.Object _ -> (
        match
          (field value "session", field value "subagent", field value "model")
        with
        | Some _, None, None ->
            session_id value (path ^ ".session") "session" ~required:true
        | None, Some _, _ ->
            ignore (req_string value (path ^ ".subagent") "subagent");
            model_ref (path ^ ".model")
              (opt_string value (path ^ ".model") "model")
        | _ ->
            issue path
              "Expected { session } or { subagent, model? }")
    | _ -> issue path "Expected an object"
  in
  let action path value =
    match value with
    | Message.Object _ -> (
        match string_field value "type" with
        | Some "prompt" ->
            ignore (req_non_empty value (path ^ ".prompt") "prompt");
            (match field value "to" with
             | Some to_ -> target (path ^ ".to") to_
             | None -> ())
        | Some "code" -> ignore (req_non_empty value (path ^ ".code") "code")
        | Some "shell" ->
            ignore (req_non_empty value (path ^ ".command") "command")
        | Some _ ->
            issue (path ^ ".type") "Expected \"prompt\" | \"code\" | \"shell\""
        | None -> issue (path ^ ".type") "Missing key")
    | _ -> issue path "Expected an object"
  in
  let automation_id input =
    starts_with "id" "aut_" (req_string input "id" "id")
  in
  let artifact_files input =
    match field input "files" with
    | None -> ()
    | Some (Message.Object entries) ->
        List.iter
          (fun (path, value) ->
            match value with
            | Message.String _ -> ()
            | _ -> issue ("files." ^ path) "Expected string")
          entries
    | Some _ -> issue "files" "Expected an object"
  in
  (match input with
   | Message.Object _ -> ()
   | _ -> issue "root" "Expected an object");
  if !issues = [] then
    (match qualified_path definition with
     | "opencode.session.rename" ->
         session_id input "sessionID" "sessionID" ~required:false;
         non_empty "title" (req_string input "title" "title")
     | "opencode.session.move" ->
         session_id input "sessionID" "sessionID" ~required:false;
         ignore (req_non_empty input "directory" "directory")
     | "opencode.worktree_create" ->
         (match req_string input "name" "name" with
          | Some name when trim name = "" ->
              issue "name" "Expected a length of at least 1"
          | _ -> ())
     | "opencode.worktree_list" | "machine.list" | "automation.list" -> ()
     | "opencode.worktree_remove" ->
         ignore (req_non_empty input "directory" "directory");
         opt_bool input "force" "force"
     | "opencode.models" ->
         ignore (opt_string input "query" "query");
         ignore (opt_string input "provider" "provider");
         opt_enum input "type" "type" [ "chat"; "image"; "video"; "decision" ];
         opt_bool input "all" "all";
         opt_int input "limit" "limit" ~min:1 ~max:100 ();
         opt_int input "offset" "offset" ~min:0 ()
     | "opencode.session.create" ->
         ignore (opt_non_empty input "title" "title");
         ignore (opt_non_empty input "directory" "directory");
         ignore (opt_non_empty input "agent" "agent");
         ignore (opt_non_empty input "model" "model");
         ignore (opt_non_empty input "prompt" "prompt")
     | "opencode.session.prompt" ->
         session_id input "sessionID" "sessionID" ~required:true;
         ignore (req_non_empty input "text" "text");
         opt_bool input "queue" "queue"
     | "opencode.session.search" ->
         ignore (opt_string input "query" "query");
         opt_enum input "scope" "scope" [ "project"; "all" ];
         session_id input "sessionID" "sessionID" ~required:false;
         ignore (opt_string input "directory" "directory");
         opt_bool input "subagents" "subagents";
         opt_int input "limit" "limit" ();
         opt_int input "offset" "offset" ~min:0 ()
     | "opencode.session.read" ->
         session_id input "sessionID" "sessionID" ~required:true;
         starts_with "messageID" "msg_"
           (opt_string input "messageID" "messageID");
         opt_enum input "direction" "direction"
           [ "around"; "before"; "after" ];
         opt_int input "limit" "limit" ();
         opt_bool input "full" "full"
     | "opencode.session.interrupt" ->
         session_id input "sessionID" "sessionID" ~required:true
     | "opencode.artifact_create" ->
         ignore (req_string input "title" "title");
         artifact_files input;
         ignore (opt_string input "directory" "directory");
         ignore (opt_string input "entry" "entry");
         ignore (opt_string input "provider" "provider");
         opt_enum input "visibility" "visibility"
           [ "local"; "private"; "public" ]
     | "opencode.artifact_read" | "opencode.artifact_delete" ->
         starts_with "id" "art_" (req_string input "id" "id")
     | "opencode.artifact_update" ->
         starts_with "id" "art_" (req_string input "id" "id");
         ignore (opt_string input "title" "title");
         artifact_files input;
         ignore (opt_string input "directory" "directory");
         ignore (opt_string input "entry" "entry")
     | "opencode.list_mcp_resources" ->
         ignore (opt_string input "server" "server")
     | "opencode.read_mcp_resource" ->
         ignore (req_string input "server" "server");
         ignore (req_string input "uri" "uri")
     | "opencode.list_mcp_events" ->
         ignore (req_string input "server" "server")
     | "machine.copy" | "machine.move" ->
         ignore (req_string input "from" "from");
         ignore (req_string input "to" "to")
     | "machine.forward" ->
         List.iter
           (fun side ->
             match field input side with
             | None -> issue side "Missing key"
             | Some (Message.Object _ as endpoint) ->
                 (match req_string endpoint (side ^ ".machine") "machine" with
                  | Some name ->
                      let valid =
                        String.length name >= 2 && String.length name <= 63
                        && name.[0] >= 'a' && name.[0] <= 'z'
                        && String.for_all
                             (fun c ->
                               (c >= 'a' && c <= 'z')
                               || (c >= '0' && c <= '9') || c = '-')
                             name
                      in
                      if not valid then
                        issue (side ^ ".machine")
                          "Expected a string matching the pattern \
                           ^[a-z][a-z0-9-]{1,62}$"
                      else if name = "local" then
                        issue (side ^ ".machine")
                          "Expected a name other than local"
                  | None -> ());
                 (match field endpoint "port" with
                  | None -> issue (side ^ ".port") "Missing key"
                  | Some _ ->
                      opt_int endpoint (side ^ ".port") "port" ~min:1
                        ~max:65535 ())
             | Some _ -> issue side "Expected an object")
           [ "from"; "to" ]
     | "machine.unforward" -> ignore (req_string input "id" "id")
     | "automation.create" ->
         ignore (req_non_empty input "name" "name");
         (match field input "trigger" with
          | Some value -> trigger "trigger" value
          | None -> issue "trigger" "Missing key");
         (match field input "action" with
          | Some value -> action "action" value
          | None -> issue "action" "Missing key");
         ignore (opt_string input "expires" "expires");
         ignore (opt_string input "timeout" "timeout")
     | "automation.update" ->
         automation_id input;
         ignore (opt_non_empty input "name" "name");
         (match field input "trigger" with
          | Some value -> trigger "trigger" value
          | None -> ());
         (match field input "action" with
          | Some value -> action "action" value
          | None -> ());
         List.iter
           (fun name ->
             match field input name with
             | None | Some (Message.String _) | Some (Message.Bool false) ->
                 ()
             | Some _ -> issue name "Expected string | false")
           [ "expires"; "timeout" ]
     | "automation.pause" | "automation.resume" | "automation.delete" ->
         automation_id input
     | _ -> ());
  match !issues with [] -> Ok () | issues -> Error issues

(* Dispatch validation that needs no host service; [Ok ()] hands the
   call to the host handler. *)
let validate ~session_id definition input =
  match qualified_path definition with
  | "opencode.session.rename" -> (
      match rename_title input with Ok _ -> Ok () | Error e -> Error e)
  | "opencode.artifact_create" | "opencode.artifact_update" -> (
      match artifact_source input with Ok _ -> Ok () | Error e -> Error e)
  | "machine.copy" | "machine.move" -> (
      match (string_field input "from", string_field input "to") with
      | Some from, Some to_ -> transfer_check ~from ~to_
      | _ -> Ok ())
  | "opencode.session.interrupt" -> (
      match string_field input "sessionID" with
      | Some target when target = session_id -> Error interrupt_self_error
      | _ -> Ok ())
  | _ -> Ok ()

let unavailable definition =
  Printf.sprintf "Unable to run %s: no host service is available in this session."
    (qualified_path definition)

(* opencode.models output assembly: page grouped by provider in
   first-appearance order (own provider first from the sort),
   entries carry variants/cost/status. *)
let models_output_json ~own ~query ~provider ~all ~limit ~offset entries =
  let page, total, next =
    models_search ~own ~query ~provider ~all ~limit ~offset
      (List.map (fun (entry, _, _, _) -> entry) entries)
  in
  let lookup entry =
    List.find
      (fun (candidate, _, _, _) ->
        candidate.provider_id = entry.provider_id && candidate.id = entry.id)
      entries
  in
  let provider_ids =
    List.fold_left
      (fun acc entry ->
        if List.mem entry.provider_id acc then acc
        else acc @ [ entry.provider_id ])
      [] page
  in
  Message.Object
    [
      ( "providers",
        Message.Array
          (List.map
             (fun provider_id ->
               let models =
                 List.filter
                   (fun entry -> entry.provider_id = provider_id)
                   page
               in
               Message.Object
                 [
                   ("id", Message.String provider_id);
                   ( "name",
                     Message.String
                       (match models with
                       | entry :: _ -> entry.provider_name
                       | [] -> provider_id) );
                   ( "models",
                     Message.Array
                       (List.map
                          (fun entry ->
                            let _, variants, cost, status = lookup entry in
                            Message.Object
                              [
                                ( "id",
                                  Message.String
                                    (entry.provider_id ^ "/" ^ entry.id) );
                                ("name", Message.String entry.name);
                                ("released", Message.Int entry.released);
                                ( "variants",
                                  Message.Array
                                    (List.map
                                       (fun variant -> Message.String variant)
                                       variants) );
                                ("cost", cost);
                                ("status", Message.String status);
                              ])
                          models) );
                 ])
             provider_ids) );
      ("total", Message.Int total);
      ( "next",
        match next with Some next -> Message.Int next | None -> Message.Null );
    ]
