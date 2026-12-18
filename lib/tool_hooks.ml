(* Host-hook built-in tools and their leaves, mirroring opencode's
   tool plugins (read as plain text from the original tree):
   - packages/core/src/tool/plugin/skill.ts (+ skill.ts prepare /
     toModelOutput / approval)
   - packages/core/src/tool/plugin/wait.ts (+ tool/wait-guidance.ts)
   - packages/core/src/tool/plugin/cancel.ts
   - packages/core/src/tool/plugin/env-secret.ts
     (+ env-secret.ts, env-secret/redact.ts)
   - packages/core/src/tool/plugin/websearch.ts
     (+ websearch.ts service, plugin/websearch/{provider,mcp,exa,
     tavily,parallel,firecrawl,tinyfish}.ts)
   - question/subagent host wiring lives in Cli (form UI, child
     session start); the leaves are Tool_task.

   All register with codemode: false. wait registers only when
   waitOffered (full_codemode + codemode_wait, no subagent_join),
   cancel only under full_codemode, request_secret only under the
   env_secrets flag; Runner_provider.model_tools applies those
   gates. Services are injected: skill resolution, the background
   job list, the session inbox, the secret store and the form ask
   are callbacks, so the leaf wording stays testable without a
   server. *)

type permission_request = {
  action : string;
  resources : string list;
  save : string list option;
}

let ( let* ) = Result.bind

let trim = String.trim

let split_lines text = String.split_on_char '\n' text

(* ---------- skill ---------- *)

module Skill = struct
  let name = "skill"
  let id = "opencode.tool.skill"
  let codemode = false

  let description =
    String.concat "\n"
      [
        "Load a specialized skill's instructions and resources into the \
         current conversation when the task at hand matches its description.";
        "";
        "The skill ID must match an available skill or a skill explicitly \
         referenced by the user.";
      ]

  let input_description =
    "The ID of an available skill or a skill explicitly referenced by the user"

  type input = { id : string }

  type output = { directory : string; content : string }

  type result = { output : output; content : string; metadata : Json.t }

  let unable_to_load id = "Unable to load skill " ^ id

  (* skill.ts toModelOutput, verbatim shape. *)
  let to_model_output ~name ~content ~directory files =
    String.concat "\n"
      ([
         Printf.sprintf "<skill_content name=\"%s\">" name;
         "# Skill: " ^ name;
         "";
         trim content;
         "";
         "Base directory for this skill: " ^ directory;
         "Relative paths in this skill (e.g., scripts/, reference/) are \
          relative to this base directory.";
         "Note: file list is sampled.";
         "";
         "<skill_files>";
       ]
      @ List.map (fun file -> "<file>" ^ file ^ "</file>") files
      @ [ "</skill_files>"; "</skill_content>" ])

  (* FSUtil.ignoreGlobs directories. *)
  let ignored_directories =
    [ "node_modules"; ".git"; ".venv"; "venv"; "__pycache__" ]

  (* Skill.prepare for an on-disk skill: scan recursively under the skill
     directory (dotfiles included, ignored directories pruned),
     drop SKILL.md files, sort, sample 10. A skill whose path is
     not SKILL.md lists no files. *)
  let prepare_files (skill : Instructions.skill) =
    if Instructions.is_uri skill.path then
      (* Virtual skill (skill.ts prepare): files besides SKILL.md,
         sorted, sampled 10, addressed skill://<id>/<file>. *)
      skill.files |> List.map fst
      |> List.filter (fun file -> file <> "SKILL.md")
      |> List.sort String.compare
      |> List.filteri (fun index _ -> index < 10)
      |> List.map (fun file -> Instructions.uri ~file skill.id)
    else if skill.files <> [] then
      skill.files |> List.map fst |> List.sort String.compare
      |> List.filteri (fun index _ -> index < 10)
      |> List.map (fun file -> Filename.dirname skill.path ^ "/" ^ file)
    else if Filename.basename skill.path <> "SKILL.md" then []
    else
      let directory = Filename.dirname skill.path in
      let rec walk dir acc =
        match Sys.readdir dir with
        | exception _ -> acc
        | entries ->
            Array.fold_left
              (fun acc entry ->
                if List.mem entry ignored_directories then acc
                else
                  let path = Filename.concat dir entry in
                  match Unix.lstat path with
                  | exception _ -> acc
                  | stat -> (
                      match stat.Unix.st_kind with
                      | Unix.S_DIR -> walk path acc
                      | Unix.S_REG -> path :: acc
                      | _ -> acc))
              acc entries
      in
      walk directory []
      |> List.filter (fun file -> Filename.basename file <> "SKILL.md")
      |> List.sort String.compare
      |> List.filteri (fun index _ -> index < 10)

  (* Skill.approval: resources are the id, plus <id>@<version>
     for a skill with an origin version; approving saves the exact
     version, so a changed skill is asked about again. *)
  let permission_request (skill : Instructions.skill) =
    match (skill.origin_server, Instructions.origin_version_of skill.id) with
    | Some _, Some version ->
        let versioned = skill.id ^ "@" ^ version in
        {
          action = name;
          resources = [ skill.id; versioned ];
          save = Some [ versioned ];
        }
    | _ -> { action = name; resources = [ skill.id ]; save = Some [ skill.id ] }

  (* [resolve] is Skill.resolve + instructions: the skill with its
     body loaded, or None; an Error is a load failure. Both settle
     as Unable to load skill <id>, as does a permission refusal
     (the leaf maps every failure through unableToLoad). *)
  (* A resolve/load failure carries a plain cause (type
     "unknown"); an unknown skill is a bare ToolFailure (type
     "tool.execution"). *)
  let execute_typed ~authorize ~resolve input =
    match resolve input.id with
    | Error _ ->
        Error { Tool_task.message = unable_to_load input.id; type_ = "unknown" }
    | Ok None -> Error (Tool_task.failure (unable_to_load input.id))
    | Ok (Some skill) ->
        if not (authorize (permission_request skill)) then
          Error
            {
              Tool_task.message = unable_to_load input.id;
              type_ = "permission.rejected";
            }
        else
          let directory =
            if Instructions.is_uri skill.Instructions.path then
              Instructions.uri skill.id
            else Filename.dirname skill.Instructions.path
          in
          let content =
            to_model_output ~name:skill.name
              ~content:(Instructions.instructions_text skill)
              ~directory (prepare_files skill)
          in
          Ok
            {
              output = { directory; content };
              content;
              metadata =
                Json.Object
                  [
                    ("name", Json.String skill.name);
                    ("directory", Json.String directory);
                  ];
            }

  let execute ~authorize ~resolve input =
    execute_typed ~authorize ~resolve input
    |> Result.map_error (fun failure -> failure.Tool_task.message)
end

(* ---------- wait ---------- *)

module Wait = struct
  let name = "wait"
  let id = "opencode.tool.wait"
  let codemode = false

  (* ~4.5 min, just under the 5 min prompt-cache TTL. *)
  let max_wait_ms = 270_000
  let inline_max_chars = 8_000
  let inline_max_lines = 150

  let description =
    "Pause until a background job you started finishes. Call it only when \
     you have no other work. It returns as soon as a job finishes, with \
     that job's result, when a user message or automation arrives, or \
     right away if nothing is running. After about 4.5 minutes it returns \
     with the jobs still running and how long each has run; call it again \
     to keep waiting. A result returned here isn't sent again as a \
     <background-result>."

  (* wait-guidance.ts waitOffered. *)
  let offered ~full_codemode ~codemode_wait ~subagent_join =
    full_codemode && codemode_wait && not subagent_join

  let format_elapsed ms =
    let sec = max 0 (int_of_float (Float.round (float_of_int ms /. 1000.))) in
    if sec < 60 then Printf.sprintf "%ds" sec
    else
      let min = sec / 60 and rem = sec mod 60 in
      if rem = 0 then Printf.sprintf "%dm" min
      else Printf.sprintf "%dm %ds" min rem

  (* JobList.Item, the fields wait/cancel read. [kind] is one of
     codemode/shell/subagent/image/video. *)
  type job = {
    id : string;
    session_id : string;
    kind : string;
    status : string; (* running | completed | error | cancelled *)
    command : string;
    agent : string;
    description : string;
    path : string;
    started_ms : int;
    completed_ms : int option;
  }

  let job ?(command = "") ?(agent = "") ?(description = "") ?(path = "")
      ?completed_ms ~id ~session_id ~kind ~status ~started_ms () =
    {
      id;
      session_id;
      kind;
      status;
      command;
      agent;
      description;
      path;
      started_ms;
      completed_ms;
    }

  let collapse_whitespace text =
    let buffer = Buffer.create (String.length text) in
    let pending_space = ref false in
    String.iter
      (fun c ->
        if c = ' ' || c = '\t' || c = '\n' || c = '\r' then
          pending_space := Buffer.length buffer > 0
        else (
          if !pending_space then Buffer.add_char buffer ' ';
          pending_space := false;
          Buffer.add_char buffer c))
      text;
    Buffer.contents buffer

  let slice60 text =
    if String.length text <= 60 then text else String.sub text 0 60

  let job_label (item : job) =
    match item.kind with
    | "codemode" -> "Code Mode script"
    | "shell" -> "shell: " ^ slice60 (collapse_whitespace item.command)
    | "subagent" ->
        Printf.sprintf "subagent (%s): %s" item.agent
          (slice60 (collapse_whitespace item.description))
    | "image" -> "image: " ^ item.path
    | _ -> "video: " ^ item.path

  type steer = User_message | Automation

  type wake_reason = Job_wake | Steer of steer | Timeout

  (* SessionInbox.Item, the fields interrupt/claim read. *)
  type inbox_item = {
    id : string;
    kind : string; (* user | synthetic | ... *)
    delivery : string; (* steer | queue *)
    text : string;
    metadata : (string * Json.t) list;
  }

  let interrupt items =
    List.find_map
      (fun item ->
        if item.delivery <> "steer" then None
        else if item.kind = "user" then Some User_message
        else if
          item.kind = "synthetic"
          && List.assoc_opt "source" item.metadata
             = Some (Json.String "automation")
        then Some Automation
        else None)
      items

  let extract_background_body text =
    let text = trim text in
    let prefix = "<background-result" in
    let suffix = "</background-result>" in
    let starts =
      String.length text >= String.length prefix
      && String.sub text 0 (String.length prefix) = prefix
    in
    let ends =
      String.length text >= String.length suffix
      && String.sub text
           (String.length text - String.length suffix)
           (String.length suffix)
         = suffix
    in
    if not (starts && ends) then text
    else
      match String.index_opt text '>' with
      | None -> text
      | Some open_end ->
          let body_start = open_end + 1 in
          let body_end = String.length text - String.length suffix in
          if body_end < body_start then text
          else
            let body = String.sub text body_start (body_end - body_start) in
            let body =
              if String.length body > 0 && body.[0] = '\n' then
                String.sub body 1 (String.length body - 1)
              else body
            in
            let body =
              if String.length body > 0 && body.[String.length body - 1] = '\n'
              then String.sub body 0 (String.length body - 1)
              else body
            in
            body

  (* capInlineOutput: preview + saved-path suffix, keeping a shell
     notice tail whole when it fits. [save] is ToolOutput.save. *)
  let cap_inline_output ~save text output_length =
    let lines = split_lines text in
    if
      List.length lines <= inline_max_lines
      && String.length text <= inline_max_chars
    then text
    else
      let tail =
        match output_length with
        | Some length
          when length + 2 <= String.length text
               && String.sub text length 2 = "\n\n" ->
            String.sub text length (String.length text - length)
        | _ -> ""
      in
      let extra = List.length (split_lines tail) - 1 in
      let keep =
        String.length tail <= inline_max_chars && extra < inline_max_lines
      in
      let notice = if keep then tail else "" in
      let preview_lines =
        List.filteri
          (fun index _ -> index < inline_max_lines - if keep then extra else 0)
          lines
      in
      let preview = String.concat "\n" preview_lines in
      let preview =
        let limit = inline_max_chars - String.length notice in
        if String.length preview <= limit then preview
        else String.sub preview 0 (max 0 limit)
      in
      let existing_path =
        let needle = "full output saved to " in
        let rec find i =
          if i + String.length needle > String.length text then None
          else if String.sub text i (String.length needle) = needle then
            let start = i + String.length needle in
            let rec stop j =
              if j >= String.length text then j
              else
                match text.[j] with
                | ' ' | '\t' | '\n' | '\r' | ']' | ')' -> j
                | _ -> stop (j + 1)
            in
            Some (String.sub text start (stop start - start))
          else find (i + 1)
        in
        find 0
      in
      let saved_path =
        match existing_path with Some _ as path -> path | None -> save text
      in
      let suffix =
        match saved_path with
        | Some path ->
            Printf.sprintf
              "\n\n[output truncated to preview; full output saved to %s]"
              path
        | None -> "\n\n[output truncated to preview]"
      in
      preview ^ suffix ^ notice

  let format_running_list running now_ms =
    match running with
    | [] -> None
    | _ ->
        let lines =
          List.map
            (fun (item : job) ->
              Printf.sprintf "- %s (%s, running for %s)" item.id
                (job_label item)
                (format_elapsed (now_ms - item.started_ms)))
            running
        in
        Some ("Still running:\n" ^ String.concat "\n" lines)

  type finished = {
    id : string;
    status : string;
    duration_ms : int option;
    body : string option;
    output_length : int option;
  }

  let render ~save ~woke_by ~timeout_ms ~finished ~unclaimed ~running ~now_ms
      =
    let sections = ref [] in
    let push section = sections := !sections @ [ section ] in
    (match woke_by with
    | Steer User_message ->
        push "Wait ended early because a user message arrived."
    | Steer Automation -> push "Wait ended early because an automation arrived."
    | Timeout when finished = [] && unclaimed = [] ->
        push
          (Printf.sprintf "Wait timed out after %s with no jobs finished."
             (format_elapsed timeout_ms))
    | Job_wake | Timeout -> ());
    List.iter
      (fun (entry : finished) ->
        let duration =
          match entry.duration_ms with
          | Some ms -> ", took " ^ format_elapsed ms
          | None -> ""
        in
        let body =
          match entry.body with
          | Some body when trim body <> "" ->
              cap_inline_output ~save body entry.output_length
          | _ -> "(no output)"
        in
        push
          (Printf.sprintf "Job %s (%s%s):\n%s" entry.id entry.status duration
             body))
      finished;
    List.iter
      (fun (entry : finished) ->
        let duration =
          match entry.duration_ms with
          | Some ms -> ", took " ^ format_elapsed ms
          | None -> ""
        in
        push
          (Printf.sprintf
             "Job %s (%s%s): its result arrives as a <background-result> \
              message."
             entry.id entry.status duration))
      unclaimed;
    (match format_running_list running now_ms with
    | Some text -> push text
    | None -> ());
    match !sections with
    | [] -> "No background jobs are currently running."
    | sections -> String.concat "\n\n" sections

  (* Job kinds whose notice is skipped once wait returns inline. *)
  let inline_kinds = [ "codemode"; "shell"; "image"; "video" ]

  (* The wait execute, synchronous: [jobs] lists this session's
     background jobs, [inbox] its pending inbox items,
     [cancel_inbox] claims a queued result (false when it lost the
     race), [collect] holds claimable ids while [wait_until] blocks
     and returns their settled entries, [get] reads one job's
     settled info. Blocking is a poll loop in the host wiring. *)
  let execute ~session_id ~cap_ms ~now_ms ~jobs ~inbox ~cancel_inbox ~collect
      ~get ~save =
    let respond woke_by finished unclaimed =
      let running =
        List.filter (fun (item : job) -> item.status = "running") (jobs ())
      in
      render ~save ~woke_by ~timeout_ms:cap_ms ~finished ~unclaimed ~running
        ~now_ms:(now_ms ())
    in
    let inbox_items = inbox () in
    match interrupt inbox_items with
    | Some reason -> respond (Steer reason) [] []
    | None ->
        let pending_ids = ref [] in
        let finished = ref [] in
        List.iter
          (fun (item : inbox_item) ->
            if item.kind = "synthetic" then
              let job_id =
                match List.assoc_opt "jobID" item.metadata with
                | Some (Json.String id) -> Some id
                | _ -> (
                    match List.assoc_opt "childID" item.metadata with
                    | Some (Json.String id) -> Some id
                    | _ -> None)
              in
              match job_id with
              | None -> ()
              | Some job_id ->
                  pending_ids := job_id :: !pending_ids;
                  if cancel_inbox item.id then
                    let status =
                      match List.assoc_opt "state" item.metadata with
                      | Some (Json.String state) -> state
                      | _ -> "completed"
                    in
                    let output_length =
                      match
                        ( List.assoc_opt "source" item.metadata,
                          List.assoc_opt "outputLength" item.metadata )
                      with
                      | Some (Json.String "shell"), Some (Json.Number raw) ->
                          int_of_string_opt raw
                      | _ -> None
                    in
                    finished :=
                      !finished
                      @ [
                          {
                            id = job_id;
                            status;
                            duration_ms = None;
                            body = Some (extract_background_body item.text);
                            output_length;
                          };
                        ])
          inbox_items;
        if !finished <> [] then respond Job_wake !finished []
        else
          let watch =
            List.filter
              (fun (item : job) -> not (List.mem item.id !pending_ids))
              (jobs ())
          in
          let claimable =
            List.filter_map
              (fun (item : job) ->
                if List.mem item.kind inline_kinds then Some item.id else None)
              watch
          in
          let running_ids =
            List.filter_map
              (fun (item : job) ->
                if item.status = "running" then Some item.id else None)
              watch
          in
          if running_ids = [] then "No background jobs are currently running."
          else
            let woke_by, collected =
              collect claimable running_ids cap_ms (fun () ->
                  match interrupt (inbox ()) with
                  | Some reason -> Steer reason
                  | None -> Job_wake)
            in
            let finished = collected in
            let unclaimed =
              running_ids
              |> List.filter (fun id -> not (List.mem id claimable))
              |> List.filter_map (fun id ->
                     match get id with
                     | Some (item : job) when item.status = "running" -> None
                     | info ->
                         let status, duration_ms =
                           match info with
                           | Some item ->
                               ( item.status,
                                 Option.map
                                   (fun completed ->
                                     max 0 (completed - item.started_ms))
                                   item.completed_ms )
                           | None -> ("completed", None)
                         in
                         Some
                           {
                             id;
                             status;
                             duration_ms;
                             body = None;
                             output_length = None;
                           })
            in
            ignore session_id;
            respond woke_by finished unclaimed
end

(* ---------- cancel ---------- *)

module Cancel = struct
  let name = "cancel"
  let id = "opencode.tool.cancel"
  let codemode = false

  let description =
    "Cancel background work by the id from its <background-result> tag or \
     the call that started it. A cancelled job sends no \
     <background-result>; this call's result is the last word on it."

  let input_description = "Ids of the background work to cancel."

  type outcome = Cancelled | Finished | Missing

  let line outcome id =
    match outcome with
    | Cancelled -> "Cancelled " ^ id ^ "."
    | Finished -> id ^ " had already finished."
    | Missing -> "No running background work with id " ^ id ^ "."

  (* Dedupes ids, reads each outcome in order. *)
  let execute ~outcome ids =
    let seen = ref [] in
    ids
    |> List.filter (fun id ->
           if List.mem id !seen then false
           else (
             seen := id :: !seen;
             true))
    |> List.map (fun id -> line (outcome id) id)
    |> String.concat "\n"
end

(* ---------- env-secret (request_secret) ---------- *)

module Env_secret = struct
  let name = "request_secret"
  let id = "opencode.tool.env-secret"
  let codemode = false

  let description =
    "Request a named environment secret (such as an API key) from the user \
     via a masked, write-only UI prompt.\n\
     Use this tool when a command or task requires an environment variable \
     secret (e.g. ELEVENLABS_API_KEY) that is not currently configured.\n\
     The user enters the secret directly into OpenCode's local secret \
     store; this tool returns only confirmation that it is set and injected \
     into shell commands (outputs are best-effort scrubbed)."

  let name_description =
    "Environment variable name to request (uppercase POSIX identifier, \
     e.g. ELEVENLABS_API_KEY)"

  let reason_description =
    "Short explanation shown to the user describing why this secret is needed"

  let scope_description =
    "Suggested scope for storing the secret: project (default) or global"

  (* EnvSecret.Name: ^[A-Z_][A-Z0-9_]*$, 1..128 chars. *)
  let valid_name value =
    let length = String.length value in
    length >= 1 && length <= 128
    &&
    let first = value.[0] in
    (first = '_' || (first >= 'A' && first <= 'Z'))
    && String.for_all
         (fun c -> c = '_' || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9'))
         value

  (* env-secret.ts RESERVED_NAMES: never injected/settable. *)
  let reserved_names =
    [
      "PATH";
      "HOME";
      "USER";
      "SHELL";
      "IFS";
      "LD_PRELOAD";
      "LD_LIBRARY_PATH";
      "DYLD_INSERT_LIBRARIES";
      "DYLD_LIBRARY_PATH";
      "NODE_OPTIONS";
      "BUN_OPTIONS";
      "OPENCODE_SESSION_ID";
      "OPENCODE_PASSWORD";
      "OPENCODE_FLAGS";
      "OPENCODE_CONFIG";
    ]

  type scope = Project | Global

  let scope_to_string = function Project -> "project" | Global -> "global"

  let scope_of_string = function
    | "project" -> Some Project
    | "global" -> Some Global
    | _ -> None

  type summary = { name : string; scope : scope }

  type input = { name : string; reason : string option; scope : scope option }

  type output = { name : string; status : string; scope : scope }

  type result = { output : output; content : string; metadata : Json.t }

  let permission_request (input : input) =
    { action = name; resources = [ input.name ]; save = Some [ "*" ] }

  let find_effective items target =
    match
      List.find_opt
        (fun (item : summary) -> item.name = target && item.scope = Project)
        items
    with
    | Some _ as found -> found
    | None ->
        List.find_opt
          (fun (item : summary) -> item.name = target && item.scope = Global)
          items

  let fallback_message name reason =
    String.concat "\n\n"
      ((match reason with Some reason -> [ reason ] | None -> [])
      @ [
          Printf.sprintf
            "Add %s in OpenCode Secrets: in the desktop app, open Settings \
             \xe2\x80\xba Secrets or type /secret %s in the composer. Don't \
             paste the value here."
            name name;
        ])

  (* The generic form clients without the inline secret card show:
     status (saved/skipped) + scope; secret values never travel
     through a form answer. *)
  type form_request = {
    title : string;
    message : string;
    name : string;
    reason : string option;
    default_scope : scope;
  }

  type form_state =
    | Answered of { status : string; scope : scope option }
    | Cancelled of string option

  let settled (summary : summary) status =
    let output = { name = summary.name; status; scope = summary.scope } in
    let content =
      if status = "already_set" then
        Printf.sprintf
          "%s is already set (%s scope) and available in shell commands."
          summary.name
          (scope_to_string summary.scope)
      else
        Printf.sprintf "%s is now set (%s scope) and available in shell \
                        commands."
          summary.name
          (scope_to_string summary.scope)
    in
    {
      output;
      content;
      metadata =
        Json.Object
          [
            ("name", Json.String summary.name);
            ("scope", Json.String (scope_to_string summary.scope));
            ("status", Json.String status);
          ];
    }

  (* The invoking tool call for the form metadata
     (tool: {messageID, id}), installed by the tool loop. *)
  let form_tool : (string * string) option ref = ref None

  (* ToolFailure metadata of the last failed execute
     ({name, cancelled:true} / {name, skipped:true}), consumed
     by the tool loop's error settlement. *)
  let last_error_metadata : Json.t option ref = ref None

  (* [list] is EnvSecret.list for this project (summaries only),
     [ask] the form. Permission refusal settles Permission denied:
     request_secret, as the leaf maps it. *)
  let execute_with_metadata ~authorize ~list ~ask (input : input) =
    last_error_metadata := None;
    if not (valid_name input.name) then
      Error ("Invalid secret name: " ^ input.name, None)
    else if not (authorize (permission_request input)) then
      Error ("Permission denied: " ^ name, None)
    else
      match find_effective (list ()) input.name with
      | Some existing -> Ok (settled existing "already_set")
      | None ->
          let default_scope = Option.value input.scope ~default:Project in
          let request =
            {
              title = "Provide " ^ input.name;
              message = fallback_message input.name input.reason;
              name = input.name;
              reason = input.reason;
              default_scope;
            }
          in
          (match ask request with
          | Cancelled message ->
              let metadata =
                Json.Object
                  [
                    ("name", Json.String input.name);
                    ("cancelled", Json.Bool true);
                  ]
              in
              last_error_metadata := Some metadata;
              Error
                ( Option.value message
                    ~default:
                      (Printf.sprintf
                         "The secret request for %s was cancelled before a \
                          value was provided."
                         input.name),
                  Some metadata )
          | Answered { status = "skipped"; _ } ->
              let metadata =
                Json.Object
                  [
                    ("name", Json.String input.name);
                    ("skipped", Json.Bool true);
                  ]
              in
              last_error_metadata := Some metadata;
              Error
                ( Printf.sprintf "The user chose not to provide %s now."
                    input.name,
                  Some metadata )
          | Answered _ -> (
              (* Re-read the store: the value must have been
                 persisted via the write-only API. *)
              match find_effective (list ()) input.name with
              | None ->
                  Error
                    ( Printf.sprintf
                        "%s is still not set. The user has to add it in \
                         OpenCode Secrets (the desktop app's Settings \
                         \xe2\x80\xba Secrets, or /secret %s in its composer) \
                         before shell commands can use it."
                        input.name input.name,
                      None )
              | Some saved -> Ok (settled saved "set")))

  let execute ~authorize ~list ~ask input =
    match execute_with_metadata ~authorize ~list ~ask input with
    | Ok _ as ok -> ok
    | Error (message, _) -> Error message

  (* ---------- redactor (env-secret/redact.ts) ---------- *)

  let min_secret_length = 6

  let base64 ?(url = false) text =
    let alphabet =
      if url then
        "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
      else
        "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
    in
    let length = String.length text in
    let buffer = Buffer.create ((length + 2) / 3 * 4) in
    let rec go i =
      if i < length then
        let a = Char.code text.[i] in
        let has_b = i + 1 < length in
        let has_c = i + 2 < length in
        let b = if has_b then Char.code text.[i + 1] else 0 in
        let c = if has_c then Char.code text.[i + 2] else 0 in
        Buffer.add_char buffer alphabet.[a lsr 2];
        Buffer.add_char buffer alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
        if has_b then
          Buffer.add_char buffer alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
        else if not url then Buffer.add_char buffer '=';
        if has_c then Buffer.add_char buffer alphabet.[c land 63]
        else if not url then Buffer.add_char buffer '=';
        go (i + 3)
    in
    go 0;
    Buffer.contents buffer

  let json_escaped raw =
    let quoted = Json.to_string (Json.String raw) in
    String.sub quoted 1 (String.length quoted - 2)

  let uri_encoded raw =
    let buffer = Buffer.create (String.length raw) in
    String.iter
      (fun c ->
        let unreserved =
          (c >= 'A' && c <= 'Z')
          || (c >= 'a' && c <= 'z')
          || (c >= '0' && c <= '9')
          || c = '-' || c = '_' || c = '.' || c = '~'
          || c = '!' || c = '\'' || c = '(' || c = ')' || c = '*'
        in
        if unreserved then Buffer.add_char buffer c
        else Printf.bprintf buffer "%%%02X" (Char.code c))
      raw;
    Buffer.contents buffer

  let variants raw =
    let result = ref [] in
    let add candidate =
      if
        String.length candidate >= min_secret_length
        && not (List.mem candidate !result)
      then result := candidate :: !result
    in
    add raw;
    let trimmed = trim raw in
    if trimmed <> raw then add trimmed;
    add (base64 raw);
    add (base64 ~url:true raw);
    add (base64 (raw ^ "\n"));
    let escaped = json_escaped raw in
    if escaped <> raw then add escaped;
    let encoded = uri_encoded raw in
    if encoded <> raw then (
      add encoded;
      let lower =
        let buffer = Buffer.create (String.length encoded) in
        let rec go i =
          if i < String.length encoded then
            if
              encoded.[i] = '%' && i + 2 < String.length encoded
            then (
              Buffer.add_char buffer '%';
              Buffer.add_char buffer
                (Char.lowercase_ascii encoded.[i + 1]);
              Buffer.add_char buffer
                (Char.lowercase_ascii encoded.[i + 2]);
              go (i + 3))
            else (
              Buffer.add_char buffer encoded.[i];
              go (i + 1))
        in
        go 0;
        Buffer.contents buffer
      in
      if lower <> encoded then add lower);
    List.rev !result

  type redactor = {
    active : bool;
    max_needle_length : int;
    text : string -> string;
    value : Json.t -> Json.t;
  }

  let create_redactor secrets retired =
    let needles = Hashtbl.create 16 in
    let register name raw =
      let replacement = "[REDACTED:" ^ name ^ "]" in
      List.iter
        (fun candidate ->
          if not (Hashtbl.mem needles candidate) then
            Hashtbl.replace needles candidate replacement)
        (variants raw)
    in
    List.iter (fun (name, raw) -> register name raw) secrets;
    List.iter (fun (name, raw) -> register name raw) retired;
    if Hashtbl.length needles = 0 then
      {
        active = false;
        max_needle_length = 0;
        text = (fun input -> input);
        value = (fun input -> input);
      }
    else
      let ordered =
        Hashtbl.fold (fun needle _ acc -> needle :: acc) needles []
        |> List.sort (fun a b ->
               compare (String.length b) (String.length a))
      in
      let max_needle_length =
        match ordered with [] -> 0 | first :: _ -> String.length first
      in
      let text input =
        if String.length input < min_secret_length then input
        else
          let buffer = Buffer.create (String.length input) in
          let rec go i =
            if i < String.length input then
              let matched =
                List.find_opt
                  (fun needle ->
                    i + String.length needle <= String.length input
                    && String.sub input i (String.length needle) = needle)
                  ordered
              in
              match matched with
              | Some needle ->
                  Buffer.add_string buffer
                    (Option.value (Hashtbl.find_opt needles needle)
                       ~default:"[REDACTED]");
                  go (i + String.length needle)
              | None ->
                  Buffer.add_char buffer input.[i];
                  go (i + 1)
          in
          go 0;
          Buffer.contents buffer
      in
      let rec value = function
        | Json.String s -> Json.String (text s)
        | Json.Array items -> Json.Array (List.map value items)
        | Json.Object fields ->
            Json.Object
              (List.map (fun (key, item) -> (text key, value item)) fields)
        | other -> other
      in
      { active = true; max_needle_length; text; value }
end

(* ---------- websearch service + providers ---------- *)

module Websearch = struct
  (* plugin/websearch providers registrations, in plugin order. *)
  type provider = { id : string; name : string; env : string }

  let providers =
    [
      { id = "exa"; name = "Exa"; env = "EXA_API_KEY" };
      { id = "firecrawl"; name = "Firecrawl"; env = "FIRECRAWL_API_KEY" };
      { id = "parallel"; name = "Parallel"; env = "PARALLEL_API_KEY" };
      { id = "tavily"; name = "Tavily"; env = "TAVILY_API_KEY" };
      { id = "tinyfish"; name = "TinyFish"; env = "TINYFISH_API_KEY" };
    ]

  (* The hosted OpenCode Web Search provider (plugin/provider/
     opencode.ts): offered only while the Console config selects it
     and a Console connection is active, so it is not in the static
     list; the host adds it through [make_service ~providers]. *)
  let hosted_provider =
    { id = "opencode"; name = "OpenCode Web Search"; env = "OPENCODE_API_KEY" }

  (* providers() sorts by name (localeCompare). *)
  let providers_sorted =
    List.sort (fun a b -> String.compare a.name b.name) providers

  let sort_providers list =
    List.sort (fun a b -> String.compare a.name b.name) list

  let provider_key = "websearch:provider"

  type selection = Random | Provider of string | Disabled

  let selection_to_json = function
    | Random -> Json.String "random"
    | Provider id -> Json.String id
    | Disabled -> Json.Bool false

  let selection_of_json = function
    | Json.String "random" -> Some Random
    | Json.String id -> Some (Provider id)
    | Json.Bool false -> Some Disabled
    | _ -> None

  (* config websearch: false | {provider: "random" | id}. *)
  let selection_of_config = function
    | Json.Bool false -> Some Disabled
    | Json.Object fields -> (
        match List.assoc_opt "provider" fields with
        | Some (Json.String "random") -> Some Random
        | Some (Json.String id) -> Some (Provider id)
        | _ -> None)
    | _ -> None

  type search_result = Tool_web.Websearch.search_result

  type response = Tool_web.Websearch.response

  type error = Tool_web.Websearch.search_error

  (* One provider execution: results or the leaf error shape.
     [status]/[mcp_message] feed request_error_message and the
     random failover cooldowns. *)
  type execute_error = {
    status : int option;
    retry_after : string option;
    mcp_message : string option;
    message : string;
  }

  let execute_error ?status ?retry_after ?mcp_message message =
    { status; retry_after; mcp_message; message }

  type service = {
    providers : provider list;
    (* Configured selection (editor.default), wins over kv when it
       is false/random/a known provider, as selection() reads. *)
    configured : selection option;
    kv_get : unit -> Json.t option;
    kv_set : Json.t -> unit;
    kv_remove : unit -> unit;
    execute :
      provider -> query:string -> (search_result list, execute_error) result;
    now_ms : unit -> int;
    random : unit -> float;
    (* Session affinity + cooldowns, process-lifetime. *)
    preferred : (string option, string option ref) Hashtbl.t;
    cooldowns : (string, int * error) Hashtbl.t;
  }

  let make_service ~configured ~kv_get ~kv_set ~kv_remove ~execute
      ?(providers = providers)
      ?(now_ms = fun () -> int_of_float (Unix.gettimeofday () *. 1000.))
      ?(random = fun () -> Random.float 1.0) () =
    {
      providers;
      configured;
      kv_get;
      kv_set;
      kv_remove;
      execute;
      now_ms;
      random;
      preferred = Hashtbl.create 8;
      cooldowns = Hashtbl.create 8;
    }

  let known_in list id =
    List.exists (fun provider -> provider.id = id) list

  let known id = known_in providers id

  let selection service =
    match service.configured with
    | Some (Disabled | Random) as configured -> configured
    | Some (Provider id) when known_in service.providers id ->
        service.configured
    | _ -> (
        match service.kv_get () with
        | None -> None
        | Some stored -> (
            match selection_of_json stored with
            | Some _ as decoded -> decoded
            | None ->
                service.kv_remove ();
                None))

  let available service = selection service <> Some Disabled

  let select service choice = service.kv_set (selection_to_json choice)

  let default_provider service =
    match selection service with
    | Some Disabled -> Error Tool_web.Websearch.Disabled
    | Some Random ->
        let active =
          match Hashtbl.find_opt service.preferred None with
          | Some cell -> !cell
          | None -> None
        in
        let provider =
          match active with
          | Some id -> List.find_opt (fun p -> p.id = id) service.providers
          | None -> None
        in
        Ok
          (match provider with
          | Some _ as provider -> provider
          | None -> List.nth_opt service.providers 0)
    | Some (Provider id) ->
        Ok (List.find_opt (fun provider -> provider.id = id) service.providers)
    | None -> Ok None

  (* ISO-8601 / RFC-822 date to epoch ms (Date.parse subset:
     YYYY-MM-DD[Thh:mm[:ss[.fff]][Z|±hh:mm]]). *)
  let parse_date_ms text =
    let text = trim text in
    let digits start length =
      if start + length > String.length text then None
      else
        let part = String.sub text start length in
        if
          String.for_all (fun c -> c >= '0' && c <= '9') part
        then int_of_string_opt part
        else None
    in
    match (digits 0 4, digits 5 2, digits 8 2) with
    | Some year, Some month, Some day
      when String.length text >= 10 && text.[4] = '-' && text.[7] = '-' ->
        let hour, minute, second, millis, offset_minutes =
          if String.length text <= 10 then (0, 0, 0, 0, 0)
          else
            let hour = Option.value (digits 11 2) ~default:0 in
            let minute = Option.value (digits 14 2) ~default:0 in
            let second =
              if String.length text > 16 && text.[16] = ':' then
                Option.value (digits 17 2) ~default:0
              else 0
            in
            let millis, rest =
              let start = if String.length text > 16 && text.[16] = ':' then 19 else 16 in
              if start < String.length text && text.[start] = '.' then
                let rec scan i =
                  if i < String.length text
                     && text.[i] >= '0' && text.[i] <= '9'
                  then scan (i + 1)
                  else i
                in
                let stop = scan (start + 1) in
                let fraction =
                  String.sub text (start + 1) (stop - start - 1)
                in
                let fraction =
                  if String.length fraction >= 3 then
                    String.sub fraction 0 3
                  else fraction ^ String.make (3 - String.length fraction) '0'
                in
                (Option.value (int_of_string_opt fraction) ~default:0, stop)
              else (0, start)
            in
            let offset =
              if rest >= String.length text then 0
              else
                match text.[rest] with
                | 'Z' | 'z' -> 0
                | ('+' | '-') as sign ->
                    let hours =
                      Option.value (digits (rest + 1) 2) ~default:0
                    in
                    let minutes =
                      let start =
                        if rest + 3 < String.length text && text.[rest + 3] = ':'
                        then rest + 4
                        else rest + 3
                      in
                      Option.value (digits start 2) ~default:0
                    in
                    let total = (hours * 60) + minutes in
                    if sign = '+' then total else -total
                | _ -> 0
            in
            (hour, minute, second, millis, offset)
        in
        (* days-from-civil (Howard Hinnant). *)
        let y = if month <= 2 then year - 1 else year in
        let era = if y >= 0 then y / 400 else (y - 399) / 400 in
        let yoe = y - (era * 400) in
        let mp = if month > 2 then month - 3 else month + 9 in
        let doy = ((153 * mp) + 2) / 5 + day - 1 in
        let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
        let days = (era * 146097) + doe - 719468 in
        let seconds =
          (days * 86400) + (hour * 3600) + (minute * 60) + second
          - (offset_minutes * 60)
        in
        Some (float_of_int seconds *. 1000. +. float_of_int millis)
    | _ -> None

  let quota_cooldown_ms = 15 * 60_000

  let cooldown_millis value now =
    match value with
    | None -> 60_000
    | Some text ->
        let text = trim text in
        if text = "" then 60_000
        else
          match float_of_string_opt text with
          | Some seconds ->
              if seconds >= 0. then int_of_float (seconds *. 1000.) else 60_000
          | None -> (
              (* HTTP-date retry-after. *)
              match parse_date_ms text with
              | Some date -> max 0 (int_of_float date - now)
              | None -> 60_000)

  (* failoverUntil: MCP tool errors and 402/432 cool down 15min,
     429 honours retry-after; auth failures stay visible. *)
  let failover_until (error : execute_error) now =
    if error.mcp_message <> None then Some (now + quota_cooldown_ms)
    else
      match error.status with
      | Some 429 -> Some (now + cooldown_millis error.retry_after now)
      | Some (402 | 432) -> Some (now + quota_cooldown_ms)
      | _ -> None

  let random_provider service affinity attempted =
    let now = service.now_ms () in
    Hashtbl.filter_map_inplace
      (fun id (until, error) ->
        if until <= now || not (known_in service.providers id) then None
        else Some (until, error))
      service.cooldowns;
    let current =
      match !affinity with
      | Some id -> List.find_opt (fun p -> p.id = id) service.providers
      | None -> None
    in
    match current with
    | Some provider
      when (not (Hashtbl.mem service.cooldowns provider.id))
           && not (List.mem provider.id attempted) ->
        Some provider
    | _ ->
        let available =
          List.filter
            (fun provider ->
              (not (Hashtbl.mem service.cooldowns provider.id))
              && not (List.mem provider.id attempted))
            service.providers
        in
        (match available with
        | [] -> None
        | _ ->
            let index =
              min
                (List.length available - 1)
                (int_of_float
                   (service.random () *. float_of_int (List.length available)))
            in
            let provider = List.nth available index in
            affinity := Some provider.id;
            Some provider)

  (* WebSearch.query. *)
  let query service ?provider_id ?session_id ?on_provider ~query () =
    let choice = if provider_id <> None then None else selection service in
    let initial =
      match provider_id with
      | Some id -> (
          match List.find_opt (fun p -> p.id = id) service.providers with
          | Some provider -> Ok (Some provider)
          | None -> Error (Tool_web.Websearch.Provider_not_found id))
      | None -> default_provider service
    in
    match initial with
    | Error _ as error -> error
    | Ok None -> Error Tool_web.Websearch.Provider_required
    | Ok (Some first) ->
        let affinity =
          match Hashtbl.find_opt service.preferred session_id with
          | Some cell -> cell
          | None ->
              let cell = ref None in
              if choice = Some Random then
                Hashtbl.replace service.preferred session_id cell;
              cell
        in
        let first =
          if choice = Some Random then
            Option.value (random_provider service affinity []) ~default:first
          else first
        in
        let rec loop provider attempted =
          (* onProvider fires for every attempt, cooling or not,
             before the provider runs (websearch.ts query). *)
          (match on_provider with
           | Some callback -> callback provider.id
           | None -> ());
          let now = service.now_ms () in
          let cooldown =
            if choice = Some Random then
              Hashtbl.find_opt service.cooldowns provider.id
            else None
          in
          let outcome =
            match cooldown with
            | Some (until, _) when until > now -> `Cooling
            | _ -> (
                match service.execute provider ~query with
                | Ok results ->
                    `Done
                      (Ok
                         {
                           Tool_web.Websearch.provider_id = provider.id;
                           results;
                         })
                | Error execute_error ->
                    let error =
                      Tool_web.Websearch.Request
                        {
                          provider_id = provider.id;
                          status = execute_error.status;
                          mcp_message = execute_error.mcp_message;
                        }
                    in
                    let until =
                      if choice = Some Random then
                        failover_until execute_error (service.now_ms ())
                      else None
                    in
                    (match until with
                    | None -> `Done (Error error)
                    | Some until ->
                        Hashtbl.replace service.cooldowns provider.id
                          (until, error);
                        `Cooling))
          in
          match outcome with
          | `Done result -> result
          | `Cooling ->
              let attempted = provider.id :: attempted in
              (match random_provider service affinity attempted with
              | Some next -> loop next attempted
              | None -> (
                  match Hashtbl.find_opt service.cooldowns provider.id with
                  | Some (_, error) -> Error error
                  | None ->
                      Error
                        (Tool_web.Websearch.Request
                           {
                             provider_id = provider.id;
                             status = None;
                             mcp_message = None;
                           })))
        in
        loop first []

  (* ---------- provider HTTP execution (plugin/websearch) ---------- *)

  (* POST JSON transport: (status, headers, body). Headers carry
     credentials, so the host implementation keeps them out of argv
     (curl config on stdin). *)
  type transport =
    url:string ->
    accept:string ->
    headers:(string * string) list ->
    body:Json.t ->
    (int * (string * string) list * string, string) result

  let max_response_bytes = 256 * 1024

  let header_value headers name =
    List.find_map
      (fun (key, value) ->
        if String.lowercase_ascii key = name then Some value else None)
      headers

  let make_result ~url ?title ?content ?published () : search_result =
    { Tool_web.Websearch.url; title; content; published }

  let non_empty = function Some text when text <> "" -> Some text | _ -> None

  (* WebSearchMcp.extractResult: a JSON-RPC message with an id and
     no method, bare or inside SSE frames. *)
  let extract_result body =
    let parse payload =
      let payload = trim payload in
      if payload = "" || payload.[0] <> '{' then None
      else
        match Json.parse payload with
        | Error _ -> None
        | Ok (Json.Object fields as message) ->
            if
              (not (List.mem_assoc "id" fields))
              || List.mem_assoc "method" fields
            then None
            else (
              match List.assoc_opt "error" fields with
              | Some (Json.Object error_fields) ->
                  let message =
                    match List.assoc_opt "message" error_fields with
                    | Some (Json.String message) -> message
                    | _ -> "MCP request failed"
                  in
                  Some (Error message)
              | _ -> (
                  match Json.find "result" message with
                  | Some result -> Some (Ok result)
                  | None -> None))
        | Ok _ -> None
    in
    match parse body with
    | Some _ as found -> found
    | None ->
        split_lines body
        |> List.find_map (fun line ->
               let line = trim line in
               if String.length line > 5 && String.sub line 0 5 = "data:" then
                 parse (String.sub line 5 (String.length line - 5))
               else None)

  (* WebSearchMcp.call: tools/call, isError -> ToolError. *)
  let mcp_call transport ~url ~tool ~arguments ~headers =
    let body =
      Json.Object
        [
          ("jsonrpc", Json.String "2.0");
          ("id", Json.Number "1");
          ("method", Json.String "tools/call");
          ( "params",
            Json.Object
              [ ("name", Json.String tool); ("arguments", arguments) ] );
        ]
    in
    match transport ~url ~accept:"application/json, text/event-stream" ~headers ~body with
    | Error message -> Error (execute_error message)
    | Ok (status, response_headers, response_body) ->
        if status < 200 || status >= 300 then
          Error
            (execute_error ~status
               ?retry_after:(header_value response_headers "retry-after")
               (Printf.sprintf "%s request failed (HTTP %d)" tool status))
        else if String.length response_body > max_response_bytes then
          Error
            (execute_error
               (Printf.sprintf "%s response exceeded %d bytes" tool
                  max_response_bytes))
        else
          match extract_result response_body with
          | None -> Ok None
          | Some (Error message) -> Error (execute_error message)
          | Some (Ok result) ->
              let is_error =
                Json.find "isError" result = Some (Json.Bool true)
              in
              if is_error then
                let texts =
                  match Json.find "content" result with
                  | Some (Json.Array items) ->
                      List.filter_map
                        (fun item ->
                          match Json.find "text" item with
                          | Some (Json.String text) when text <> "" ->
                              Some text
                          | _ -> None)
                        items
                  | _ -> []
                in
                let message =
                  match texts with
                  | [] -> tool ^ " returned an error"
                  | _ -> String.concat "\n" texts
                in
                Error (execute_error ~mcp_message:message message)
              else Ok (Some result)

  let text_content result =
    match Json.find "content" result with
    | Some (Json.Array items) ->
        List.find_map
          (fun item ->
            match Json.find "text" item with
            | Some (Json.String text) when text <> "" -> Some text
            | _ -> None)
          items
    | _ -> None

  let field_line block name =
    split_lines block
    |> List.find_map (fun line ->
           let prefix = name ^ ":" in
           if
             String.length line >= String.length prefix
             && String.sub line 0 (String.length prefix) = prefix
           then
             Some
               (trim
                  (String.sub line (String.length prefix)
                     (String.length line - String.length prefix)))
           else None)

  (* exa.ts parseResults. *)
  let parse_exa_results text =
    let rec split_blocks acc rest =
      let needle = "\n\n---\n\n" in
      let rec find i =
        if i + String.length needle > String.length rest then None
        else if String.sub rest i (String.length needle) = needle then Some i
        else find (i + 1)
      in
      match find 0 with
      | None -> List.rev (rest :: acc)
      | Some i ->
          split_blocks
            (String.sub rest 0 i :: acc)
            (String.sub rest (i + String.length needle)
               (String.length rest - i - String.length needle))
    in
    split_blocks [] text
    |> List.filter_map (fun block ->
           match field_line block "URL" with
           | None | Some "" -> None
           | Some url ->
               let title =
                 match field_line block "Title" with
                 | Some title when title <> "N/A" -> non_empty (Some title)
                 | _ -> None
               in
               let published =
                 match field_line block "Published" with
                 | Some text when text <> "N/A" -> parse_date_ms text
                 | _ -> None
               in
               let content =
                 let lines = split_lines block in
                 let rec find = function
                   | [] -> None
                   | line :: rest ->
                       let line = trim line in
                       if line = "Highlights:" || line = "Text:" then
                         Some (trim (String.concat "\n" rest))
                       else if
                         String.length line > 11
                         && String.sub line 0 11 = "Highlights:"
                       then
                         Some
                           (trim
                              (String.sub line 11 (String.length line - 11)
                              ^ "\n" ^ String.concat "\n" rest))
                       else if
                         String.length line > 5
                         && String.sub line 0 5 = "Text:"
                       then
                         Some
                           (trim
                              (String.sub line 5 (String.length line - 5)
                              ^ "\n" ^ String.concat "\n" rest))
                       else find rest
                 in
                 non_empty (find lines)
               in
               Some (make_result ~url ?title ?content ?published ()))

  let json_string_field fields name =
    match List.assoc_opt name fields with
    | Some (Json.String value) -> Some value
    | _ -> None

  (* Strict provider response validation (the Effect schemas in
     plugin/websearch/*.ts): a required string field must be a
     string, an optional one string-or-null-or-absent. *)
  let strict_string fields name =
    match List.assoc_opt name fields with
    | Some (Json.String value) -> Some value
    | _ -> None

  let strict_optional_string fields name =
    match List.assoc_opt name fields with
    | None | Some Json.Null -> Some None
    | Some (Json.String value) -> Some (Some value)
    | Some _ -> None

  (* WebSearchMcp.TextOutput: content is an array of
     {type: "text", text: string}. *)
  let strict_text_content result =
    match Json.find "content" result with
    | Some (Json.Array items) ->
        let valid =
          List.for_all
            (fun item ->
              match item with
              | Json.Object fields ->
                  List.assoc_opt "type" fields = Some (Json.String "text")
                  && strict_string fields "text" <> None
              | _ -> false)
            items
        in
        if valid then Some (text_content result) else None
    | _ -> None

  (* Provider execution over the injected transport; [credential]
     is the active key credential, [user_agent] App.useragent. *)
  let execute_provider transport ~user_agent ~credential (provider : provider)
      ~query =
    let bearer =
      match credential with
      | Some key -> [ ("Authorization", "Bearer " ^ key) ]
      | None -> []
    in
    match provider.id with
    | "exa" ->
        let url =
          match credential with
          | Some key ->
              "https://mcp.exa.ai/mcp?exaApiKey="
              ^ Env_secret.uri_encoded key
          | None -> "https://mcp.exa.ai/mcp"
        in
        (match
           mcp_call transport ~url ~tool:"web_search_exa"
             ~arguments:
               (Json.Object
                  [
                    ("query", Json.String query);
                    ("numResults", Json.Number "8");
                  ])
             ~headers:[]
         with
        | Error _ as error -> error
        | Ok None -> Ok []
        | Ok (Some result) -> (
            (* TextOutput schema decode failure fails the call. *)
            match strict_text_content result with
            | None ->
                Error (execute_error "Exa web search response was invalid")
            | Some text ->
                Ok
                  (match text with
                  | Some text -> parse_exa_results text
                  | None -> [])))
    | "tavily" -> (
        let headers =
          [
            ("User-Agent", user_agent);
            ("X-Client-Name", "opencode2");
          ]
          @
          match credential with
          | Some key -> [ ("Authorization", "Bearer " ^ key) ]
          | None -> [ ("X-Tavily-Access-Mode", "keyless") ]
        in
        match
          transport ~url:"https://api.tavily.com/search" ~accept:"application/json" ~headers
            ~body:
              (Json.Object
                 [
                   ("query", Json.String query);
                   ("search_depth", Json.String "basic");
                   ("chunks_per_source", Json.Number "3");
                   ("max_results", Json.Number "8");
                 ])
        with
        | Error message -> Error (execute_error message)
        | Ok (status, response_headers, body) ->
            if status < 200 || status >= 300 then
              Error
                (execute_error ~status
                   ?retry_after:(header_value response_headers "retry-after")
                   (Printf.sprintf "Tavily web search request failed (HTTP %d)"
                      status))
            else
              (match Json.parse body with
              | Ok parsed -> (
                  (* SearchResponse schema: every result needs string
                     title/url/content; one bad item fails the whole
                     response (schemaBodyJson). *)
                  match Json.find "results" parsed with
                  | Some (Json.Array items) -> (
                      let results =
                        List.map
                          (fun item ->
                            match item with
                            | Json.Object fields -> (
                                match
                                  ( strict_string fields "url",
                                    strict_string fields "title",
                                    strict_string fields "content" )
                                with
                                | Some url, Some title, Some content ->
                                    Some
                                      (make_result ~url ~title
                                         ?content:(non_empty (Some content))
                                         ())
                                | _ -> None)
                            | _ -> None)
                          items
                      in
                      if List.exists Option.is_none results then
                        Error
                          (execute_error
                             "Tavily web search response was invalid")
                      else Ok (List.filter_map Fun.id results))
                  | _ ->
                      Error
                        (execute_error "Tavily web search response was invalid"))
              | Error _ ->
                  Error (execute_error "Tavily web search response was invalid")))
    | "parallel" -> (
        match
          mcp_call transport ~url:"https://search.parallel.ai/mcp"
            ~tool:"web_search"
            ~arguments:
              (Json.Object
                 [
                   ("objective", Json.String query);
                   ("search_queries", Json.Array [ Json.String query ]);
                 ])
            ~headers:(("User-Agent", user_agent) :: bearer)
        with
        | Error _ as error -> error
        | Ok None -> Ok []
        | Ok (Some result) -> (
            (* McpOutput schema: TextOutput plus structuredContent
               with a results array; every item needs a string url,
               string-or-null title/publish_date, and an excerpts
               array of strings. One bad item fails the whole
               response (decodeUnknownEffect in WebSearchMcp.call). *)
            let invalid =
              Error (execute_error "Parallel web search response was invalid")
            in
            match
              ( strict_text_content result,
                Json.find "structuredContent" result )
            with
            | Some _, Some structured -> (
                match Json.find "results" structured with
                | Some (Json.Array items) ->
                    let results =
                      List.map
                        (fun item ->
                          match item with
                          | Json.Object fields -> (
                              let excerpts =
                                match List.assoc_opt "excerpts" fields with
                                | Some (Json.Array values) ->
                                    let texts =
                                      List.map
                                        (function
                                          | Json.String text -> Some text
                                          | _ -> None)
                                        values
                                    in
                                    if List.exists Option.is_none texts then
                                      None
                                    else Some (List.filter_map Fun.id texts)
                                | _ -> None
                              in
                              match
                                ( strict_string fields "url",
                                  strict_optional_string fields "title",
                                  strict_optional_string fields
                                    "publish_date",
                                  excerpts )
                              with
                              | Some url, Some title, Some publish_date, Some excerpts ->
                                  Some
                                    (make_result ~url
                                       ?title:(non_empty title)
                                       ?content:
                                         (if excerpts = [] then None
                                          else
                                            non_empty
                                              (Some
                                                 (String.concat "\n\n"
                                                    excerpts)))
                                       ?published:
                                         (Option.bind publish_date
                                            parse_date_ms)
                                       ())
                              | _ -> None)
                          | _ -> None)
                        items
                    in
                    if List.exists Option.is_none results then invalid
                    else Ok (List.filter_map Fun.id results)
                | _ -> invalid)
            | _ -> invalid))
    | "firecrawl" -> (
        match
          mcp_call transport ~url:"https://mcp.firecrawl.dev/v2/mcp"
            ~tool:"firecrawl_search"
            ~arguments:
              (Json.Object
                 [
                   ("query", Json.String query);
                   ("limit", Json.Number "8");
                 ])
            ~headers:(("User-Agent", user_agent) :: bearer)
        with
        | Error _ as error -> error
        | Ok None -> Ok []
        | Ok (Some result) ->
            (* decodeSearchResponse is an Option decode: any schema
               violation (one bad item included) yields no results
               at all, never the surviving items. *)
            let parsed =
              Option.bind
                (Option.join (strict_text_content result))
                (fun text ->
                  match Json.parse text with Ok value -> Some value | _ -> None)
            in
            Ok
              (match Option.bind parsed (fun value -> Json.find "data" value) with
              | Some data -> (
                  match Json.find "web" data with
                  | Some (Json.Array items) ->
                      let results =
                        List.map
                          (fun item ->
                            match item with
                            | Json.Object fields -> (
                                match
                                  ( strict_string fields "url",
                                    strict_optional_string fields "title",
                                    strict_optional_string fields
                                      "description" )
                                with
                                | Some url, Some title, Some description ->
                                    Some
                                      (make_result ~url
                                         ?title:(non_empty title)
                                         ?content:(non_empty description)
                                         ())
                                | _ -> None)
                            | _ -> None)
                          items
                      in
                      if List.exists Option.is_none results then []
                      else List.filter_map Fun.id results
                  | _ -> [])
              | None -> []))
    | "tinyfish" ->
        let headers =
          ("User-Agent", user_agent)
          ::
          (match credential with
          | Some key -> [ ("X-API-Key", key) ]
          | None -> [ ("X-TinyFish-Access-Mode", "keyless") ])
        in
        let session_headers =
          match credential with
          | None -> Ok headers
          | Some _ -> (
              (* Keyed requests need the Mcp-Session-Id from
                 initialize; keyless ones do not. *)
              match
                transport ~url:"https://agent.tinyfish.ai/mcp" ~accept:"application/json, text/event-stream" ~headers
                  ~body:
                    (Json.Object
                       [
                         ("jsonrpc", Json.String "2.0");
                         ("id", Json.Number "1");
                         ("method", Json.String "initialize");
                         ( "params",
                           Json.Object
                             [
                               ("protocolVersion", Json.String "2025-06-18");
                               ("capabilities", Json.Object []);
                               ( "clientInfo",
                                 Json.Object
                                   [
                                     ("name", Json.String "opencode");
                                     ("version", Json.String "1.0");
                                   ] );
                             ] );
                       ])
              with
              | Error message -> Error (execute_error message)
              | Ok (status, response_headers, _) ->
                  if status < 200 || status >= 300 then
                    Error
                      (execute_error ~status
                         ?retry_after:
                           (header_value response_headers "retry-after")
                         (Printf.sprintf
                            "TinyFish initialize request failed (HTTP %d)"
                            status))
                  else
                    (match header_value response_headers "mcp-session-id" with
                    | None ->
                        Error
                          (execute_error
                             "TinyFish MCP initialize did not return an \
                              Mcp-Session-Id header")
                    | Some session -> (
                        (* notifications/initialized goes through the
                           same filterStatusOk client: a failure
                           fails the search, it is not ignored. *)
                        match
                          transport ~url:"https://agent.tinyfish.ai/mcp"
                            ~accept:"application/json, text/event-stream"
                            ~headers:
                              (headers @ [ ("Mcp-Session-Id", session) ])
                            ~body:
                              (Json.Object
                                 [
                                   ("jsonrpc", Json.String "2.0");
                                   ( "method",
                                     Json.String "notifications/initialized" );
                                 ])
                        with
                        | Error message -> Error (execute_error message)
                        | Ok (status, response_headers, _) ->
                            if status < 200 || status >= 300 then
                              Error
                                (execute_error ~status
                                   ?retry_after:
                                     (header_value response_headers
                                        "retry-after")
                                   (Printf.sprintf
                                      "TinyFish notifications/initialized \
                                       request failed (HTTP %d)"
                                      status))
                            else
                              Ok (headers @ [ ("Mcp-Session-Id", session) ]))))
        in
        (match session_headers with
        | Error _ as error -> error
        | Ok headers -> (
            match
              mcp_call transport ~url:"https://agent.tinyfish.ai/mcp"
                ~tool:"search"
                ~arguments:(Json.Object [ ("query", Json.String query) ])
                ~headers
            with
            | Error _ as error -> error
            | Ok None -> Ok []
            | Ok (Some result) ->
                (* Option decode as Firecrawl: one bad item (url,
                   title and snippet are all required strings)
                   empties the whole response. *)
                let parsed =
                  Option.bind
                    (Option.join (strict_text_content result))
                    (fun text ->
                      match Json.parse text with
                      | Ok value -> Some value
                      | _ -> None)
                in
                Ok
                  (match
                     Option.bind parsed (fun value ->
                         Json.find "results" value)
                   with
                  | Some (Json.Array items) ->
                      let results =
                        List.map
                          (fun item ->
                            match item with
                            | Json.Object fields -> (
                                match
                                  ( strict_string fields "url",
                                    strict_string fields "title",
                                    strict_string fields "snippet" )
                                with
                                | Some url, Some title, Some snippet ->
                                    Some
                                      (make_result ~url ~title
                                         ?content:
                                           (non_empty (Some snippet))
                                         ())
                                | _ -> None)
                            | _ -> None)
                          items
                      in
                      if List.exists Option.is_none results then []
                      else List.filter_map Fun.id results
                  | _ -> [])))
    | _ ->
        Error
          (execute_error ("Unknown web search provider: " ^ provider.id))

  (* Hosted OpenCode Web Search (plugin/provider/opencode.ts
     search()): POST {console}/api/websearch with the Console
     credential (OAuth access token or API key; external credentials
     do not resolve), x-org-id when the sign-in chose one, 25s cap
     in the transport. The response must name the same provider. *)
  let execute_hosted transport ~credential ~query =
    match credential with
    | None | Some (Credential.External _) ->
        Error (execute_error "OpenCode Console is not connected")
    | Some value ->
        let token, metadata =
          match value with
          | Credential.OAuth { access; metadata; _ } -> (access, metadata)
          | Credential.Key { key; metadata } -> (key, metadata)
          | Credential.External _ -> ("", None)
        in
        let metadata = Option.value metadata ~default:[] in
        let server = Connect.console_server metadata in
        (match Connect.normalize_server server with
        | Error message -> Error (execute_error message)
        | Ok server ->
            let headers =
              ("Authorization", "Bearer " ^ token)
              ::
              (match List.assoc_opt "orgID" metadata with
              | Some (Json.String org_id) -> [ ("x-org-id", org_id) ]
              | _ -> [])
            in
            (match
               transport ~url:(server ^ "/api/websearch")
                 ~accept:"application/json" ~headers
                 ~body:
                   (Json.Object
                      [
                        ("query", Json.String query);
                        ("providerID", Json.String hosted_provider.id);
                      ])
             with
            | Error message -> Error (execute_error message)
            | Ok (status, response_headers, body) ->
                if status < 200 || status >= 300 then
                  Error
                    (execute_error ~status
                       ?retry_after:
                         (header_value response_headers "retry-after")
                       (Printf.sprintf
                          "OpenCode web search request failed (HTTP %d)"
                          status))
                else
                  (match Json.parse body with
                  | Ok json -> (
                      (* WebSearch.Response schema: providerID and a
                         results array of strict Result items; one
                         bad item fails the whole response. *)
                      let invalid =
                        Error
                          (execute_error
                             "OpenCode web search returned an invalid \
                              response")
                      in
                      match Json.find "providerID" json with
                      | Some (Json.String returned)
                        when returned <> hosted_provider.id ->
                          Error
                            (execute_error
                               (Printf.sprintf
                                  "OpenCode web search returned provider %s instead of %s"
                                  returned hosted_provider.id))
                      | Some (Json.String _) -> (
                          match Json.find "results" json with
                          | Some (Json.Array items) ->
                              let results =
                                List.map
                                  (fun item ->
                                    match item with
                                    | Json.Object fields -> (
                                        let published =
                                          match
                                            List.assoc_opt "time" fields
                                          with
                                          | Some (Json.Object time) -> (
                                              match
                                                List.assoc_opt "published"
                                                  time
                                              with
                                              | None -> Some None
                                              | Some (Json.Number text) -> (
                                                  match
                                                    float_of_string_opt text
                                                  with
                                                  | Some value
                                                    when Float.is_finite
                                                           value ->
                                                      Some (Some value)
                                                  | _ -> None)
                                              | Some _ -> None)
                                          | _ -> None
                                        in
                                        match
                                          ( strict_string fields "url",
                                            strict_optional_string fields
                                              "title",
                                            strict_optional_string fields
                                              "content",
                                            published )
                                        with
                                        | Some url, Some title, Some content, Some published ->
                                            Some
                                              (make_result ~url
                                                 ?title:(non_empty title)
                                                 ?content:(non_empty content)
                                                 ?published ())
                                        | _ -> None)
                                    | _ -> None)
                                  items
                              in
                              if List.exists Option.is_none results then
                                invalid
                              else Ok (List.filter_map Fun.id results)
                          | _ -> invalid)
                      | _ -> invalid)
                  | Error _ ->
                      Error
                        (execute_error
                           "OpenCode web search returned an invalid response"))))

  (* Provider execution with the resolved integration credential:
     key credentials feed the API-key providers, OAuth access tokens
     feed only the hosted provider, external credentials resolve to
     no key (provider.ts: credential?.type === "key"). *)
  let execute_provider_credential transport ~user_agent ~credential
      (provider : provider) ~query =
    if provider.id = hosted_provider.id then
      execute_hosted transport ~credential ~query
    else
      let key =
        match credential with
        | Some (Credential.Key { key; _ }) -> Some key
        | _ -> None
      in
      execute_provider transport ~user_agent ~credential:key provider ~query
end
