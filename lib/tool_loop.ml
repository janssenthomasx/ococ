(* Tool execution loop, mirroring opencode's core session runner:
   packages/core/src/session/runner/step.ts (local tool calls start
   after their Tool.Called publication, provider-executed calls are
   not run locally, Tool.Error settles model-visible, a permission
   decline stops the turn, last-step refusal, needsContinuation),
   runner/llm.ts (multi-step loop, agent step allowance,
   MAX_STEPS_PROMPT), runner/publish-stream-event.ts (malformed
   tool input, needsContinuation), runner/to-llm-message.ts
   (tool result backfill), tool.ts (registry dispatch, unknown
   tool), tool/runtime.ts (input decode failure wording, content
   normalization) and permission.ts (Blocked / Corrected /
   Declined settlement) in the original tree.

   Calls in one step run concurrently (one thread per call, like
   the original's forked fibers) and settle in call order; a
   decline interrupts siblings that had not finished when it
   landed. Permission/question asks serialize on the context
   mutexes, as the original presents one pending ask at a time. *)

(* ---------- registry ---------- *)

(* options.codemode in the original: [Direct] is codemode:false,
   [Codemode] is codemode true/object (the default for plugin/MCP
   tools), [Full_codemode] is the pinned set whose codemode option
   only applies under the full_codemode flag (read/edit/write/
   patch/shell/websearch), direct otherwise. *)
type codemode_option = Direct | Codemode | Full_codemode

type definition = {
  (* Effective (direct model) name: namespace tools flatten to
     [<namespace with dots as underscores>_<leaf>] (tool/runtime.ts
     effectiveName). *)
  name : string;
  id : string;
  description : string;
  (* options.codemode.description override shown in the Code Mode
     catalog/search instead of [description] (read/edit/write/
     patch/shell under full_codemode). *)
  codemode_description : string option;
  permission_action : string;
  codemode : codemode_option;
  namespace : string option;
  leaf_name : string;
  idempotent : bool;
  pinned : bool;
  (* ToolDefinition.async / native (ai schema/tools.ts): async
     tools may answer running-then-final; native present makes a
     provider-hosted tool. Built-ins declare neither. *)
  async_ : bool option;
  native : Message.json option;
  (* ToolDefinition.freeform: patch declares lark grammar
     (tool/plugin/patch.ts); other built-ins declare none. *)
  freeform : Ai_freeform.format option;
}

let definition ~name ~id ~description ~permission_action ~codemode
    ?codemode_description ?(pinned = false) ?async_ ?native ?freeform () =
  {
    name;
    id;
    description;
    codemode_description;
    permission_action;
    codemode;
    namespace = None;
    leaf_name = name;
    idempotent = false;
    pinned;
    async_;
    native;
    freeform;
  }

(* Code Mode path: tools.<namespace>.<leaf>, or the bare name. *)
let qualified_path (definition : definition) =
  match definition.namespace with
  | Some namespace -> namespace ^ "." ^ definition.leaf_name
  | None -> definition.name

let registry =
  [
    definition ~name:Tool_read.name ~id:Tool_read.id
      ~description:Tool_read.description
      ~codemode_description:Tool_read.codemode_description
      ~permission_action:"read" ~codemode:Full_codemode ~pinned:true ();
    definition ~name:Tool_glob.name ~id:Tool_glob.id
      ~description:Tool_glob.description ~permission_action:"glob"
      ~codemode:Direct ();
    definition ~name:Tool_grep.name ~id:Tool_grep.id
      ~description:Tool_grep.description ~permission_action:"grep"
      ~codemode:Direct ();
    definition ~name:Tool_edit.Edit.name ~id:Tool_edit.Edit.id
      ~description:Tool_edit.Edit.description
      ~codemode_description:Tool_edit.Edit.codemode_description
      ~permission_action:Tool_edit.Edit.permission_action
      ~codemode:Full_codemode ~pinned:true ();
    definition ~name:Tool_edit.Write.name ~id:Tool_edit.Write.id
      ~description:Tool_edit.Write.description
      ~codemode_description:Tool_edit.Write.codemode_description
      ~permission_action:Tool_edit.Write.permission_action
      ~codemode:Full_codemode ~pinned:true ();
    definition ~name:Tool_patch.name ~id:Tool_patch.id
      ~description:Tool_patch.description
      ~codemode_description:Tool_patch.codemode_description
      ~permission_action:Tool_patch.permission_action
      ~codemode:Full_codemode ~pinned:true
      ~freeform:(Ai_freeform.Lark { grammar = Tool_patch.grammar; field = None })
      ();
    definition ~name:Tool_bash.name ~id:Tool_bash.id
      ~description:(Tool_bash.description ())
      ~codemode_description:(Tool_bash.codemode_description ())
      ~permission_action:"shell" ~codemode:Full_codemode ~pinned:true ();
    (* codemode:false built-ins (tool/plugin/{question,subagent,
       todo,webfetch}.ts); todowrite only registers under the
       opt-in todo flag, filtered in Runner_provider.model_tools. *)
    definition ~name:Tool_task.Question.name ~id:Tool_task.Question.id
      ~description:Tool_task.Question.description
      ~permission_action:"question" ~codemode:Direct ();
    definition ~name:Tool_task.Subagent.name ~id:Tool_task.Subagent.id
      ~description:(Tool_task.Subagent.description ())
      ~permission_action:"subagent" ~codemode:Direct ();
    definition ~name:Tool_task.Todo.name ~id:Tool_task.Todo.id
      ~description:Tool_task.Todo.description
      ~permission_action:"todowrite" ~codemode:Direct ();
    definition ~name:Tool_web.Webfetch.name ~id:Tool_web.Webfetch.id
      ~description:Tool_web.Webfetch.description
      ~permission_action:"webfetch" ~codemode:Direct ();
    definition ~name:Tool_web.Websearch.name ~id:Tool_web.Websearch.id
      ~description:(Tool_web.Websearch.description ())
      ~permission_action:"websearch" ~codemode:Full_codemode ~pinned:true
      ();
    (* codemode:false host-hook built-ins (tool/plugin/{skill,wait,
       cancel,env-secret}.ts); wait/cancel/request_secret register
       only under their flags, filtered in
       Runner_provider.model_tools. *)
    definition ~name:Tool_hooks.Skill.name ~id:Tool_hooks.Skill.id
      ~description:Tool_hooks.Skill.description ~permission_action:"skill"
      ~codemode:Direct ();
    definition ~name:Tool_hooks.Wait.name ~id:Tool_hooks.Wait.id
      ~description:Tool_hooks.Wait.description ~permission_action:"wait"
      ~codemode:Direct ();
    definition ~name:Tool_hooks.Cancel.name ~id:Tool_hooks.Cancel.id
      ~description:Tool_hooks.Cancel.description
      ~permission_action:"cancel" ~codemode:Direct ();
    definition ~name:Tool_hooks.Env_secret.name
      ~id:Tool_hooks.Env_secret.id
      ~description:Tool_hooks.Env_secret.description
      ~permission_action:"request_secret" ~codemode:Direct ();
    (* codemode:{pinned:true} media tools (tool/plugin/{image,
       video}-generate.ts); each registers only while a model of
       its type is available and experimental.<kind>_generate is
       not false, filtered in Runner_provider.model_tools and
       Codemode_exec.registry_entries. *)
    definition ~name:Tool_media.Image.name ~id:Tool_media.Image.id
      ~description:Tool_media.Image.description
      ~permission_action:"generate_image" ~codemode:Codemode ~pinned:true
      ();
    definition ~name:Tool_media.Video.name ~id:Tool_media.Video.id
      ~description:Tool_media.Video.description
      ~permission_action:"generate_video" ~codemode:Codemode ~pinned:true
      ();
    (* codemode:true cd (machines flag) / classify (decision model
       available); filtered in Runner_provider.model_tools and
       Codemode_exec.registry_entries. *)
    definition ~name:Tool_cd_classify.Cd.name ~id:Tool_cd_classify.Cd.id
      ~description:Tool_cd_classify.Cd.description ~permission_action:"cd"
      ~codemode:Codemode ();
    definition ~name:Tool_cd_classify.Classify.name
      ~id:Tool_cd_classify.Classify.id
      ~description:Tool_cd_classify.Classify.description
      ~permission_action:"classify" ~codemode:Codemode ();
  ]
  @ List.map
      (fun (d : Tool_namespace.definition) ->
        {
          name = Tool_namespace.effective_name d;
          id = d.id;
          description = d.description;
          codemode_description = None;
          permission_action = d.permission_action;
          codemode = Codemode;
          namespace = Some d.namespace;
          leaf_name = d.name;
          idempotent = d.idempotent;
          pinned = d.pinned;
          async_ = d.async_;
          native = d.native;
          freeform = None;
        })
      Tool_namespace.definitions

let names = List.map (fun definition -> definition.name) registry

let find name = List.find_opt (fun definition -> definition.name = name) registry

(* runner/llm.ts: appended as an assistant message on the final
   step of the agent's step allowance. *)
let max_steps_prompt =
  "This is your last step: tools won't run. Reply with what you did, \
   what's left, and what to do next."

(* step.ts constants *)
let tools_interrupted : Message.error =
  { type_ = "aborted"; message = "Tool execution interrupted"; status = None; retryAfterMs = None }

let result_missing : Message.error =
  {
    type_ = "tool.result-missing";
    message = "Provider did not return a tool result";
    status = None;
    retryAfterMs = None;
  }

let declined_error : Message.error =
  {
    type_ = "aborted";
    message = "The user declined this tool call";
    status = None;
    retryAfterMs = None;
  }

(* QuestionTool.CancelledError dismissal (form esc, no
   message): step.ts failTool aborted with the reason
   message and the turn interrupts; it must never become
   model-facing tool output the model continues from. *)
let dismissed_error : Message.error =
  {
    type_ = "aborted";
    message = "The user dismissed this question";
    status = None;
    retryAfterMs = None;
  }


(* A hosted leaf failure: model-facing message, session error
   type (to-session-error.ts), and ToolFailure metadata. *)
type host_failure = {
  message : string;
  type_ : string;
  metadata : (string * Message.json) list option;
}

let host_failure ?(type_ = "tool.execution") ?metadata message =
  { message; type_; metadata }

(* ---------- context ---------- *)

type context = {
  cwd : string;
  (* Location directory + project worktree: structured search
     paths are Location-relative, external boundaries treat the
     worktree as internal. Default to [cwd]. *)
  location : string;
  project_directory : string;
  session_id : string;
  (* One step's calls run concurrently; asks (permission footer,
     question form) present one at a time like the original's
     pending-ask queue, and [saved] updates stay atomic. *)
  ask_mutex : Mutex.t;
  question_mutex : Mutex.t;
  (* set when an ask declines: siblings still queued on
     [ask_mutex] settle interrupted instead of presenting
     another ask (step.ts decline interrupts sibling fibers) *)
  declined : bool ref;
  message_id : string option;
  policy : Permission.policy;
  (* Saved "always" approvals, shared across steps of one run.
     Mutable so the cached codemode host context can adopt the
     current turn's saved set (inner tools share outer approvals). *)
  mutable saved : (string * string) list ref;
  (* Project scope of this run's asks (Permission.request.scope):
     the project [saved]/[on_save] are bound to. Mutable for the
     codemode host adoption reason above: a session that moved
     projects adopts the current turn's scope with its saved set,
     so an Always cascade cannot settle another project's asks. *)
  mutable permission_scope : string option;
  (* Persist a newly saved always rule (permission/saved.ts). *)
  mutable on_save : string -> string -> unit;
  unattended : Permission.ruleset option;
  (* Managed config policies (managed-policy.ts), earliest first.
     A thunk so config reload is seen on the next evaluation, as
     permission.ts re-reads config.entries() per ask. *)
  managed : unit -> Permission.managed_statement list;
  (* Asked only when policy evaluation says ask. The reply carries
     optional feedback: reject with feedback is Corrected (the
     model continues), reject without is Declined (the turn
     stops). Callers wire prompt / --auto / noninteractive here,
     e.g. with Permission.auto_reply / noninteractive_reply. *)
  (* Mutable for the same host-adoption reason as [saved]: the
     surface ask of the current turn, not the turn that spawned
     the codemode host. *)
  mutable ask : Permission.request -> Permission.reply * string option;
  last_step : bool;
  ends_turn_tool : string option;
  (* Formatter service for this location; [None] is the original's
     unconfigured registry (no formatters run). *)
  formatter : Formatter.t option;
  (* True for calls made inside an execute script (context.codemode);
     structured_output refuses those. *)
  codemode : bool;
  (* Parent execute call id while a Code Mode script runs
     (codemode/tool.ts Parent reference); question form metadata
     names it instead of the inner call. A ref so the codemode
     host's context copy shares the dispatch's value. *)
  parent_call_id : string option ref;
  (* Registration gates the dispatch must honour: todowrite only
     registers under the todo flag, webfetch is hidden (and not
     in the Code Mode catalog) under full_codemode. [None] todo
     means the host did not gate it (direct unit contexts). *)
  todo_enabled : bool option;
  full_codemode : bool;
  (* structured_output settlement for a Code Mode agent child with a
     schema; [None] is the original's no-expected-output failure. *)
  structured_output : (Message.json -> (string, string) result) option;
  (* Session todo state (todowrite replaces the full list). *)
  todo_state : Tool_task.Todo.state;
  (* Host services for the direct built-ins whose leaf needs one:
     question form, subagent child sessions, websearch provider.
     A handler returns model content, structured output and
     metadata, or the model-facing failure message. [None] settles
     with the leaf's unavailable wording instead of unknown-tool. *)
  question_ask :
    (Tool_task.Question.form_request -> Tool_task.Question.form_state)
    option;
  (* Hosted leaf handlers receive the call input and a progress
     sink (context.progress metadata for this call); failures
     carry their session error type and error metadata. *)
  subagent_handler :
    (Message.json * ((string * Message.json) list -> unit) ->
    (string * Message.json option * (string * Message.json) list option,
     host_failure)
    result)
    option;
  websearch_handler :
    (Message.json * ((string * Message.json) list -> unit) ->
    (string * Message.json option * (string * Message.json) list option,
     host_failure)
    result)
    option;
  (* Host services for namespace tools (opencode.*/machine/
     automation): receives the qualified path and raw input, returns
     model content, structured output and metadata, or the
     model-facing failure message. [None] settles with
     Tool_namespace.unavailable. *)
  namespace_handler :
    (string ->
    Message.json ->
    (string * Message.json option * (string * Message.json) list option,
     string)
    result)
    option;
  (* skill resolution (Skill.resolve + instructions), wait/cancel
     background-work host, request_secret store+form. [None]
     settles with the leaf's unavailable wording. *)
  skill_resolve :
    (string -> (Instructions.skill option, string) result) option;
  (* SessionInstructions.discover after a successful read: nearby
     AGENTS.md/CLAUDE.md become durable synthetic instructions.
     [None] skips discovery (read.ts catches its failures). *)
  instruction_discover : (Tool_read.discover_info -> unit) option;
  wait_handler : (unit -> (string, string) result) option;
  cancel_handler : (string list -> (string, string) result) option;
  env_secret_handler :
    (Tool_hooks.Env_secret.input ->
    (Tool_hooks.Env_secret.result, string) result)
    option;
  (* env-secret plugin hooks: shell create.before injection and
     tool execute.after scrubbing. [None] when the flag is off. *)
  shell_env : (unit -> (string * string) list) option;
  redactor : (unit -> Tool_hooks.Env_secret.redactor) option;
  (* generate_image/generate_video host: receives the tool name and
     raw input, starts the background job and returns the started
     wording, structured output and metadata. [None] settles with
     the no-model-available wording. *)
  media_handler :
    (string ->
    Message.json ->
    (string * Message.json option * (string * Message.json) list option,
     string)
    result)
    option;
  (* cd host: receives the decoded path (None resets), validates
     and persists the session cwd, returns content/output. *)
  cd_handler :
    (Tool_cd_classify.Cd.authorize ->
    string option ->
    (string * Message.json option * (string * Message.json) list option,
     string)
    result)
    option;
  (* Flag-shaped execution context (shell.ts start): automation
     calls, subagent_join persistent shells, codemode_shell_timeout,
     and whether wait is offered. *)
  automation : bool;
  subagent_join : bool;
  codemode_shell_timeout : bool;
  wait_offered : bool;
  (* classify host: receives the normalized payload, resolves the
     decision model and generates answers. *)
  classify_handler :
    (Message.json ->
    (string * Message.json option * (string * Message.json) list option,
     string)
    result)
    option;
  (* ToolOutput service (tool-output.ts): settled outcomes are
     bounded to the configured line/byte limits, a failed tool's
     message likewise (session/runner/step.ts). [None] leaves
     outcomes unbounded. *)
  tool_output : Tool_output.t option;
  (* Shell selection service (shell/select.ts) fed by the config
     shell observer; [None] keeps the environment default. *)
  shell_select : Shell_select.t option;
  (* context.progress (session.tool.progress): a running call's
     metadata, replaced wholesale; codemode execute publishes
     toolCalls/files while it runs. Mutable like [ask] so the
     cached codemode host adopts the current turn's surface. *)
  mutable progress :
    (id:string -> (string * Message.json) list -> unit) option;
  (* plugin/plan.ts execute.after: the plan agent's blocked
     edit/write/patch failures are rewritten with the Plan
     directory. [agent_id] is the turn agent, [home] Global.home. *)
  agent_id : string option;
  home : string option;
  (* Simulated tools (simulation/backend simulated-provider.ts
     plugin opencode.simulation.tools): exposed name -> permission
     action, plus the invoke host. A call whose name is registered
     here asserts permission then invokes over the Drive socket;
     [None] handler settles unknown-tool as before. *)
  simulated_tools : (string * string) list;
  simulated_handler :
    (string ->
    Message.json ->
    (Message.tool_content list * Message.json option
     * (string * Message.json) list option,
     string)
    result)
    option;
}

let make_context ~cwd ?location ?project_directory ~session_id ?message_id ?(policy = Permission.empty)
    ?(saved = ref []) ?unattended ?(managed = []) ?managed_fn
    ?(ask =
      fun _ -> (Permission.Reject, Some Permission.permission_rejected_feedback))
    ?(last_step = false) ?ends_turn_tool ?formatter ?(codemode = false)
    ?todo_enabled ?(full_codemode = false)
    ?structured_output ?(todo_state = Tool_task.Todo.create_state ())
    ?question_ask ?subagent_handler ?websearch_handler ?namespace_handler
    ?skill_resolve ?instruction_discover ?wait_handler ?cancel_handler
    ?env_secret_handler
    ?shell_env ?redactor ?media_handler ?cd_handler ?classify_handler
    ?tool_output ?shell_select ?progress ?(automation = false)
    ?(subagent_join = false) ?(codemode_shell_timeout = false)
    ?(wait_offered = false)
    ?agent_id ?home ?(simulated_tools = []) ?simulated_handler
    ?permission_scope ?(on_save = fun _ _ -> ()) () =
  {
    cwd;
    location = Option.value location ~default:cwd;
    project_directory = Option.value project_directory ~default:cwd;
    session_id;
    ask_mutex = Mutex.create ();
    question_mutex = Mutex.create ();
    declined = ref false;
    message_id;
    policy;
    saved;
    permission_scope;
    on_save;
    unattended;
    managed =
      (match managed_fn with Some fn -> fn | None -> fun () -> managed);
    ask;
    last_step;
    ends_turn_tool;
    formatter;
    codemode;
    parent_call_id = ref None;
    todo_enabled;
    full_codemode;
    structured_output;
    todo_state;
    question_ask;
    subagent_handler;
    websearch_handler;
    namespace_handler;
    skill_resolve;
    instruction_discover;
    wait_handler;
    cancel_handler;
    env_secret_handler;
    shell_env;
    redactor;
    media_handler;
    cd_handler;
    classify_handler;
    automation;
    subagent_join;
    codemode_shell_timeout;
    wait_offered;
    tool_output;
    shell_select;
    progress;
    agent_id;
    home;
    simulated_tools;
    simulated_handler;
  }

let format_file context path =
  match context.formatter with
  | Some formatter -> Formatter.file formatter path
  | None -> false

(* ---------- calls and settlement ---------- *)

type call = {
  id : string;
  name : string;
  input : Message.json;
  provider_executed : bool;
}

let call ?(provider_executed = false) ~id ~name input =
  { id; name; input; provider_executed }

type outcome =
  | Completed of {
      content : Message.tool_content list;
      metadata : (string * Message.json) list option;
      output : Message.json option;
    }
  | Failed of Message.error
  | Declined

type settled = {
  call : call;
  outcome : outcome;
  (* ToolFailure metadata on a failed call (request_secret
     cancelled/skipped), carried into the error state. *)
  error_metadata : (string * Message.json) list option;
  (* Assistant content with the tool state settled, ready to
     persist / replay. *)
  content : Message.assistant_content;
}

let input_record = function Message.Object fields -> fields | _ -> []

let declined_error_for (call : call) =
  if call.name = "question" then dismissed_error else declined_error

let settled_content ?error_metadata call outcome =
  let state =
    match outcome with
    | Completed { content; metadata; _ } ->
        Message.Completed { input = input_record call.input; content; metadata }
    | Failed error ->
        Message.Error
          {
            input = input_record call.input;
            error;
            content = None;
            metadata = error_metadata;
          }
    | Declined ->
        Message.Error
          {
            input = input_record call.input;
            error = declined_error_for call;
            content = None;
            metadata = None;
          }
  in
  let now = Message.now_ms () in
  Message.Tool
    {
      id = call.id;
      name = call.name;
      executed = (if call.provider_executed then Some true else None);
      native = None;
      state;
      time_created = now;
      time_ran = Some now;
      time_completed = Some now;
    }

let settle ?error_metadata call outcome =
  {
    call;
    outcome;
    error_metadata;
    content = settled_content ?error_metadata call outcome;
  }

let failed call type_ message =
  settle call
    (Failed { Message.type_; message; status = None; retryAfterMs = None })

(* ToolFailure metadata lands on the settled tool state's
   metadata (step.ts failTool), beside the error, and on the
   settled record's error_metadata. *)
let with_error_metadata settled metadata =
  match (settled.content, metadata) with
  | Message.Tool tool, Some metadata ->
      let state =
        match tool.state with
        | Message.Error error ->
            Message.Error { error with metadata = Some metadata }
        | state -> state
      in
      {
        settled with
        error_metadata = Some metadata;
        content = Message.Tool { tool with state };
      }
  | _ -> settled

let error_metadata settled = settled.error_metadata

let failed_with_metadata call type_ message metadata =
  settle ?error_metadata:metadata call
    (Failed { Message.type_; message; status = None; retryAfterMs = None })

(* ---------- permission authorize wiring ---------- *)

exception Blocked_call of Permission.blocked
exception Corrected_call of string
exception Declined_call
exception Interrupted_call

(* Permission.assert: deny is Blocked (model-visible), ask goes to
   the caller, reject without feedback is the Declined defect
   tunnel, reject with feedback is Corrected (model-visible).
   Raising here keeps the leaf tools' own "Permission denied"
   strings from replacing the policy settlement, matching
   tool/runtime.ts settleError unwrapping. *)
let authorize_with_metadata_locked context call ~action ~resources ~metadata
    ?metadata_json ?files ~save () =
  if !(context.declined) then raise Interrupted_call;
  let source =
    Option.map
      (fun message_id -> { Permission.message_id; id = call.id })
      context.message_id
  in
  let request =
    Permission.make_request ~session_id:context.session_id ~action ~resources
      ?save ?source ~metadata ?metadata_json ?scope:context.permission_scope
      ~tool_name:call.name
      ~tool_input:call.input ?files ()
  in
  match
    Permission.decide ?unattended:context.unattended ~managed:(context.managed ()) ~policy:context.policy
      ~saved:!(context.saved) request
  with
  | Permission.Allowed -> true
  | Permission.Denied blocked -> raise (Blocked_call blocked)
  | Permission.Asking request -> (
      match context.ask request with
      | Permission.Once, _ -> true
      | Permission.Always, _ ->
          (match request.save with
           | Some resources ->
               List.iter
                 (fun resource ->
                   if not (List.mem (action, resource) !(context.saved)) then begin
                     context.saved :=
                       !(context.saved) @ [ (action, resource) ];
                     context.on_save action resource
                   end)
                 resources
           | None -> ());
          true
      | Permission.Reject, Some feedback -> raise (Corrected_call feedback)
      | Permission.Reject, None ->
          context.declined := true;
          raise Declined_call)

(* Concurrent calls queue their asks: the surface presents one
   pending permission at a time (permission.ts pending list, the
   TUI footer shows the head), and a saved Always from one call
   must be visible to the next call's decide. *)
let authorize_with_metadata context call ~action ~resources ~metadata
    ?metadata_json ?files ~save () =
  Mutex.lock context.ask_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock context.ask_mutex)
    (fun () ->
      authorize_with_metadata_locked context call ~action ~resources
        ~metadata ?metadata_json ?files ~save ())

(* Install the leaf authorizer for a host-handler call whose leaf
   asserts inside the handler; restores the previous one. *)
let with_leaf_authorizer context call f =
  let previous = !Permission.leaf_authorizer in
  Permission.leaf_authorizer :=
    Some
      (fun (request : Permission.leaf_request) ->
        ignore
          (authorize_with_metadata context call ~action:request.action
             ~resources:request.resources ~metadata:[]
             ~metadata_json:request.metadata ~save:request.save ());
        Ok ());
  Fun.protect
    ~finally:(fun () -> Permission.leaf_authorizer := previous)
    f

let authorize context call ~action ~resources ~save =
  authorize_with_metadata context call ~action ~resources ~metadata:[] ~save ()

(* Permission.allows, for the edit miss hint disclosure gate. *)
let allows context ~action ~resources =
  let request =
    Permission.make_request ~session_id:context.session_id ~action ~resources
      ?scope:context.permission_scope ~save:[ "*" ] ()
  in
  match
    Permission.decide ?unattended:context.unattended ~managed:(context.managed ()) ~policy:context.policy
      ~saved:!(context.saved) request
  with
  | Permission.Allowed -> true
  | Permission.Denied _ | Permission.Asking _ -> false

(* ---------- input decode (tool/runtime.ts formatInputIssues) ---------- *)

let json_to_string ?(indent = None) json =
  let pad level = String.make (level * 2) ' ' in
  let rec go level = function
    | Message.Null -> "null"
    | Message.Bool b -> if b then "true" else "false"
    | Message.Int i -> string_of_int i
    | Message.Float f ->
        if Float.is_integer f && Float.abs f < 1e15 then
          Printf.sprintf "%.0f" f
        else Printf.sprintf "%g" f
    | Message.String s -> quote s
    | Message.Array [] -> "[]"
    | Message.Array items -> (
        match indent with
        | None ->
            "[" ^ String.concat "," (List.map (go level) items) ^ "]"
        | Some _ ->
            "[\n"
            ^ String.concat ",\n"
                (List.map (fun item -> pad (level + 1) ^ go (level + 1) item) items)
            ^ "\n" ^ pad level ^ "]")
    | Message.Object [] -> "{}"
    | Message.Object fields -> (
        match indent with
        | None ->
            "{"
            ^ String.concat ","
                (List.map (fun (k, v) -> quote k ^ ":" ^ go level v) fields)
            ^ "}"
        | Some _ ->
            "{\n"
            ^ String.concat ",\n"
                (List.map
                   (fun (k, v) ->
                     pad (level + 1) ^ quote k ^ ": " ^ go (level + 1) v)
                   fields)
            ^ "\n" ^ pad level ^ "}")
  and quote s =
    let buf = Buffer.create (String.length s + 2) in
    Buffer.add_char buf '"';
    String.iter
      (fun c ->
        match c with
        | '"' -> Buffer.add_string buf "\\\""
        | '\\' -> Buffer.add_string buf "\\\\"
        | '\n' -> Buffer.add_string buf "\\n"
        | '\r' -> Buffer.add_string buf "\\r"
        | '\t' -> Buffer.add_string buf "\\t"
        | c when Char.code c < 0x20 ->
            Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
        | c -> Buffer.add_char buf c)
      s;
    Buffer.add_char buf '"';
    Buffer.contents buf
  in
  go 0 json

(* tool/runtime.ts formatInputIssues; Code Mode calls also name
   the expected input signature. shell/glob/grep/cd share this
   wording on both surfaces. *)
let invalid_arguments ?signature name issues input =
  let shown = List.filteri (fun i _ -> i < 5) issues in
  let details =
    List.map (fun (path, message) -> "- " ^ path ^ ": " ^ message) shown
  in
  let details =
    if List.length issues > 5 then
      details
      @ [
          Printf.sprintf "- ...and %d more %s"
            (List.length issues - 5)
            (if List.length issues = 6 then "issue" else "issues");
        ]
    else details
  in
  Printf.sprintf
    "Invalid arguments for tool \"%s\":\n%s%s\n\nArguments provided:\n%s\n\n\
     Update the arguments and call the tool again."
    name (String.concat "\n" details)
    (match signature with
     | Some signature -> "\n\nExpected input: " ^ signature
     | None -> "")
    (json_to_string ~indent:(Some 2) input)

let expected_input_signature context name =
  match name with
  | "shell" ->
      if context.codemode then
        "{ command: string; workdir?: string"
        ^ (if context.codemode_shell_timeout then "; timeout?: number"
           else "")
        ^ (if context.subagent_join then "; persistent?: boolean" else "")
        ^ " }"
      else
        "{ command: string; workdir?: string; timeout?: number; background?: boolean"
        ^ (if context.subagent_join then "; persistent?: boolean" else "")
        ^ " }"
  | "glob" ->
      "{ pattern: string; path?: string; hidden?: boolean; limit?: number }"
  | "grep" ->
      "{ pattern: string; path?: string; include?: string; literal?: boolean; caseSensitive?: boolean; limit?: number }"
  | "cd" -> "{ path: string | null }"
  | _ -> "{}"

type decoder = {
  fields : (string * Message.json) list;
  mutable issues : (string * string) list;
}

let decoder_of ?signature name input =
  match input with
  | Message.Object fields -> Ok { fields; issues = [] }
  | _ ->
      Error
        (invalid_arguments ?signature name
           [ ("root", "Expected an object") ] input)

let issue decoder path message =
  decoder.issues <- decoder.issues @ [ (path, message) ]

let req_string decoder field =
  match List.assoc_opt field decoder.fields with
  | Some (Message.String value) -> value
  | Some _ ->
      issue decoder field "Expected string";
      ""
  | None ->
      issue decoder field "Missing key";
      ""

let opt_string decoder field =
  match List.assoc_opt field decoder.fields with
  | None -> None
  | Some (Message.String value) -> Some value
  | Some _ ->
      issue decoder field "Expected string";
      None

let opt_bool decoder field =
  match List.assoc_opt field decoder.fields with
  | None -> None
  | Some (Message.Bool value) -> Some value
  | Some _ ->
      issue decoder field "Expected boolean";
      None

let opt_int ?min ?(min_message = "Expected a value greater than or equal to 0") decoder field =
  let check value =
    match min with
    | Some min when value < min ->
        issue decoder field min_message;
        None
    | _ -> Some value
  in
  match List.assoc_opt field decoder.fields with
  | None -> None
  | Some (Message.Int value) -> check value
  | Some (Message.Float value) when Float.is_integer value ->
      check (int_of_float value)
  | Some _ ->
      issue decoder field "Expected integer";
      None

let finish_decode ?signature name input decoder build =
  if decoder.issues = [] then Ok (build ())
  else Error (invalid_arguments ?signature name decoder.issues input)

(* ---------- per-tool dispatch ---------- *)

let text_content text = [ Message.ToolText { text } ]

let base64_encode text =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let length = String.length text in
  let buf = Buffer.create ((length + 2) / 3 * 4) in
  let rec go i =
    if i < length then begin
      let a = Char.code text.[i] in
      let b = if i + 1 < length then Char.code text.[i + 1] else 0 in
      let c = if i + 2 < length then Char.code text.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < length then alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf
        (if i + 2 < length then alphabet.[c land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let diff_json (diff : Tool_edit.file_diff) =
  Message.Object
    [
      ("file", Message.String diff.file);
      ("patch", Message.String diff.patch);
      ("additions", Message.Int diff.additions);
      ("deletions", Message.Int diff.deletions);
      ("status", Message.String (Tool_edit.status_to_string diff.status));
    ]

let opt_field name value =
  match value with None -> [] | Some value -> [ (name, value) ]

let execute_read context call input =
  match decoder_of call.name input with
  | Error message -> failed call "tool.execution" message
  | Ok decoder ->
      let path = req_string decoder "path" in
      let offset = opt_int decoder "offset" in
      let limit = opt_int ~min:0 decoder "limit" in
      (match
         finish_decode call.name input decoder (fun () ->
             { Tool_read.path; offset; limit })
       with
       | Error message -> failed call "tool.execution" message
       | Ok tool_input -> (
           let authorize (request : Tool_read.permission_request) =
             authorize context call ~action:request.action
               ~resources:request.resources ~save:(Some request.save)
           in
           (* skill:// reads resolve through the same registry as
              the skill tool; only virtual skills are readable. *)
           let skill_lookup id =
             match context.skill_resolve with
             | None -> None
             | Some resolve -> (
                 match resolve id with
                 | Ok (Some skill)
                   when String.length skill.Instructions.path >= 8
                        && String.sub skill.Instructions.path 0 8
                           = "skill://" ->
                     Some
                       {
                         Tool_read.skill_id = skill.id;
                         approval_resources = [ skill.id ];
                         approval_save = [ skill.id ];
                         manifest = skill.content;
                         files = skill.files;
                       }
                 | _ -> None)
           in
           match
             Tool_read.execute ~cwd:context.cwd ~authorize ~skill_lookup
               ~allows_read:(fun resource ->
                 allows context ~action:"read" ~resources:[ resource ])
               ?discover:context.instruction_discover
               ~codemode:context.codemode tool_input
           with
           | Error message -> failed call "tool.execution" message
           | Ok result ->
               let content =
                 match result.output with
                 | Tool_read.Media { mime; name; bytes; _ } ->
                     (* tool.ts normalizeImages: image file content goes
                        through Image.normalize; ResizerUnavailable keeps
                        the original, Decode/Size drop the image with an
                        omission note. Non-image media passes through. *)
                     let text =
                       Message.ToolText
                         {
                           text =
                             Tool_read.to_model_content ~path:result.path ~offset
                               result.output;
                         }
                     in
                     let file mime bytes =
                       Message.ToolFile
                         {
                           uri =
                             "data:" ^ mime ^ ";base64," ^ base64_encode bytes;
                           mime;
                           (* toModelContent names the file by the
                              path as written, not the basename. *)
                           name = Some result.path;
                         }
                     in
                     if
                       String.length mime >= 6
                       && String.sub mime 0 6 = "image/"
                     then
                       match
                         Image_resize.normalize_bytes
                           ~limits:Image_resize.default_limits ~resource:name
                           ~mime bytes
                       with
                       | Ok (mime, bytes) -> [ text; file mime bytes ]
                       | Error Image_resize.Resizer_unavailable ->
                           [ text; file mime bytes ]
                       | Error error ->
                           [
                             text;
                             Message.ToolText
                               {
                                 text =
                                   Image_resize.omitted_note ~count:1 error;
                               };
                           ]
                     else [ text; file mime bytes ]
                 | _ ->
                     text_content
                       (Tool_read.to_model_content ~path:result.path ~offset result.output)
               in
               let output =
                 match result.output with
                 | Tool_read.Text { offset; next; content; _ } ->
                     Message.Object
                       ([ ("type", Message.String "text");
                          ("offset", Message.Int offset);
                          ("content", Message.String content) ]
                        @ opt_field "next" (Option.map (fun n -> Message.Int n) next))
                 | Tool_read.Directory { next; entries } ->
                     Message.Object
                       ([ ("type", Message.String "directory");
                          ( "entries",
                            Message.Array
                              (List.map (fun e -> Message.String e) entries) ) ]
                        @ opt_field "next" (Option.map (fun n -> Message.Int n) next))
                 | Tool_read.Media { mime; name; uri; _ } ->
                     Message.Object
                       [
                         ("type", Message.String "media");
                         ("uri", Message.String uri);
                         ("mime", Message.String mime);
                         ("name", Message.String name);
                       ]
               in
               settle call
                 (Completed
                    {
                      content;
                      metadata =
                        Some [ ("truncated", Message.Bool result.truncated) ];
                      output = Some output;
                    })))

let execute_glob context call input =
  let signature = expected_input_signature context call.name in
  match decoder_of ~signature call.name input with
  | Error message -> failed call "tool.execution" message
  | Ok decoder ->
      let pattern = req_string decoder "pattern" in
      let path = opt_string decoder "path" in
      let hidden = opt_bool decoder "hidden" in
      let limit =
        opt_int ~min:1 ~min_message:"Expected a value greater than or equal to 1" decoder
          "limit"
      in
      (match
         finish_decode ~signature call.name input decoder (fun () ->
             { Tool_glob.pattern; path; hidden; limit })
       with
       | Error message -> failed call "tool.execution" message
       | Ok tool_input -> (
           let authorize (request : Tool_glob.permission_request) =
             authorize_with_metadata context call ~action:request.action
               ~resources:request.resources ~metadata:[]
               ~metadata_json:request.metadata ~save:request.save ()
           in
           match
             Tool_glob.execute ~location:context.location
               ~project_directory:context.project_directory ~cwd:context.cwd
               ~authorize tool_input
           with
           | Error message -> failed call "tool.execution" message
           | Ok result ->
               settle call
                 (Completed
                    {
                      content =
                        text_content
                          (Tool_glob.to_model_content ~cwd:context.location
                             result.entries result.truncated);
                      metadata =
                        Some
                          [
                            ("count", Message.Int result.count);
                            ("truncated", Message.Bool result.truncated);
                          ];
                      output =
                        Some
                          (Message.Array
                             (List.map
                                (fun (entry : Tool_glob.entry) ->
                                  Message.Object
                                    [
                                      ("path", Message.String entry.path);
                                      ("type", Message.String entry.entry_type);
                                    ])
                                result.entries));
                    })))

let execute_grep context call input =
  let signature = expected_input_signature context call.name in
  match decoder_of ~signature call.name input with
  | Error message -> failed call "tool.execution" message
  | Ok decoder ->
      let pattern = req_string decoder "pattern" in
      if pattern = "" && decoder.issues = [] then
        issue decoder "pattern" "Pattern must not be empty";
      let path = opt_string decoder "path" in
      let include_ = opt_string decoder "include" in
      let literal = opt_bool decoder "literal" in
      let case_sensitive = opt_bool decoder "caseSensitive" in
      let limit =
        opt_int ~min:1 ~min_message:"Expected a value greater than or equal to 1" decoder
          "limit"
      in
      (match
         finish_decode ~signature call.name input decoder (fun () ->
             {
               Tool_grep.pattern;
               path;
               include_;
               literal;
               case_sensitive;
               limit;
             })
       with
       | Error message -> failed call "tool.execution" message
       | Ok tool_input -> (
           let authorize (request : Tool_grep.permission_request) =
             authorize_with_metadata context call ~action:request.action
               ~resources:request.resources ~metadata:[]
               ~metadata_json:request.metadata ~save:request.save ()
           in
           match
             Tool_grep.execute
               ?max_bytes:
                 (Option.map
                    (fun (output : Tool_output.t) -> output.limits.max_bytes)
                    context.tool_output)
               ~location:context.location
               ~project_directory:context.project_directory ~cwd:context.cwd
               ~authorize tool_input
           with
           | Error message -> failed call "tool.execution" message
           | Ok result ->
               settle call
                 (Completed
                    {
                      content = text_content result.content;
                      metadata =
                        Some
                          [
                            ("matches", Message.Int result.count);
                            ("truncated", Message.Bool result.truncated);
                          ];
                      output =
                        Some
                          (Message.Array
                             (List.map
                                (fun (match_ : Tool_grep.match_) ->
                                  Message.Object
                                    [
                                      ( "entry",
                                        Message.Object
                                          [
                                            ( "path",
                                              Message.String match_.entry_path );
                                            ( "type",
                                              Message.String match_.entry_type );
                                          ] );
                                      ("line", Message.Int match_.line);
                                      ("offset", Message.Int match_.offset);
                                      ("text", Message.String match_.text);
                                      ( "submatches",
                                        Message.Array
                                          (List.map
                                             (fun (sub : Tool_grep.submatch) ->
                                               Message.Object
                                                 [
                                                   ("text", Message.String sub.text);
                                                   ("start", Message.Int sub.start);
                                                   ("end", Message.Int sub.end_);
                                                 ])
                                             match_.submatches) );
                                    ])
                                result.matches));
                    })))

let execute_edit context call input =
  match decoder_of call.name input with
  | Error message -> failed call "tool.execution" message
  | Ok decoder ->
      let path = req_string decoder "path" in
      let old_string = req_string decoder "oldString" in
      let new_string = req_string decoder "newString" in
      let replace_all =
        Option.value (opt_bool decoder "replaceAll") ~default:false
      in
      (match
         finish_decode call.name input decoder (fun () ->
             { Tool_edit.Edit.path; old_string; new_string; replace_all })
       with
       | Error message -> failed call "tool.execution" message
       | Ok tool_input -> (
           let authorize (request : Tool_edit.permission_request) =
             authorize_with_metadata context call ~action:request.action
               ~resources:request.resources ~metadata:[]
               ?files:
                 (Option.map
                    (fun files ->
                      Message.Array (List.map diff_json files))
                    request.files)
               ~save:(Some request.save) ()
           in
           let target = Tool_edit.resolve_target ~cwd:context.cwd path in
           let allows_read =
             allows context ~action:"read" ~resources:[ target.resource ]
           in
           match
             Tool_edit.Edit.execute ~cwd:context.cwd ~authorize ~allows_read
               ~format_file:(format_file context) tool_input
           with
           | Error message -> failed call "tool.execution" message
           | Ok result ->
               settle call
                 (Completed
                    {
                      content = text_content result.output;
                      metadata =
                        Some
                          [
                            ( "files",
                              Message.Array [ diff_json result.diff ] );
                          ];
                      output = Some (Message.String result.output);
                    })))

let execute_write context call input =
  match decoder_of call.name input with
  | Error message -> failed call "tool.execution" message
  | Ok decoder ->
      let path = req_string decoder "path" in
      let content = req_string decoder "content" in
      (match
         finish_decode call.name input decoder (fun () ->
             { Tool_edit.Write.path; content })
       with
       | Error message -> failed call "tool.execution" message
       | Ok tool_input -> (
           let authorize (request : Tool_edit.permission_request) =
             authorize_with_metadata context call ~action:request.action
               ~resources:request.resources ~metadata:[]
               ?files:
                 (Option.map
                    (fun files ->
                      Message.Array (List.map diff_json files))
                    request.files)
               ~save:(Some request.save) ()
           in
           match
             Tool_edit.Write.execute ~cwd:context.cwd ~authorize
               ~format_file:(format_file context) tool_input
           with
           | Error message -> failed call "tool.execution" message
           | Ok result ->
               settle call
                 (Completed
                    {
                      content = text_content result.output;
                      metadata = None;
                      output = Some (Message.String result.output);
                    })))

let execute_patch context call input =
  match decoder_of call.name input with
  | Error message -> failed call "tool.execution" message
  | Ok decoder ->
      let patch_text = req_string decoder "patchText" in
      (match
         finish_decode call.name input decoder (fun () ->
             { Tool_patch.patch_text })
       with
       | Error message -> failed call "tool.execution" message
       | Ok tool_input -> (
           let authorize (request : Tool_edit.permission_request) =
             authorize_with_metadata context call ~action:request.action
               ~resources:request.resources
               ~metadata:
                 (match request.metadata with
                  | Some metadata -> metadata
                  | None ->
                      (* The edit assert carries {filepath, diff,
                         files}; an external assert without its own
                         metadata carries none. *)
                      if request.action <> "edit" then []
                      else
                        [
                          ("filepath", String.concat ", " request.resources);
                          ( "diff",
                            match request.files with
                            | Some files ->
                                String.concat ""
                                  (List.map
                                     (fun (f : Tool_edit.file_diff) ->
                                       f.patch ^ "\n")
                                     files)
                            | None -> "" );
                        ])
               ?files:
                 (Option.map
                    (fun files ->
                      Message.Array (List.map diff_json files))
                    request.files)
               ~save:(Some request.save) ()
           in
           match
             Tool_patch.execute ~cwd:context.cwd ~authorize
               ~format_file:(format_file context) tool_input
           with
           | Error message -> failed call "tool.execution" message
           | Ok result ->
               settle call
                 (Completed
                    {
                      content = text_content result.output;
                      metadata =
                        Some
                          [
                            ( "files",
                              Message.Array
                                (List.map diff_json result.files) );
                          ];
                      output = Some (Message.Object []);
                    })))

let execute_shell context call input =
  let signature = expected_input_signature context call.name in
  match decoder_of ~signature call.name input with
  | Error message -> failed call "tool.execution" message
  | Ok decoder ->
      let command = req_string decoder "command" in
      let workdir = opt_string decoder "workdir" in
      let timeout = opt_int ~min:0 decoder "timeout" in
      let background = opt_bool decoder "background" in
      let persistent = opt_bool decoder "persistent" in
      (match
         finish_decode ~signature call.name input decoder (fun () ->
             { Tool_bash.command; workdir; timeout; background })
       with
       | Error message -> failed call "tool.execution" message
       | Ok tool_input -> (
           let authorize (request : Tool_bash.permission_request) =
             if
               authorize_with_metadata context call ~action:request.action
                 ~resources:request.resources ~metadata:request.metadata
                 ~save:request.save ()
             then Ok ()
             else Error ("Permission denied: " ^ request.action)
           in
           let interrupted_metadata = ref None in
           let limits =
             Option.map
               (fun (output : Tool_output.t) -> output.limits)
               context.tool_output
           in
           match
             Tool_bash.execute ~authorize ~cwd:context.cwd
               ~has_shell_deny:(Permission.has_deny context.policy "shell")
               ~persistent:(Option.value persistent ~default:false)
               ~subagent_join:context.subagent_join
               ~automation:context.automation ~codemode:context.codemode
               ~codemode_timeout:context.codemode_shell_timeout
               ~wait:context.wait_offered
               ?max_lines:
                 (Option.map
                    (fun (limits : Tool_output.limits) -> limits.max_lines)
                    limits)
               ?max_bytes:
                 (Option.map
                    (fun (limits : Tool_output.limits) ->
                      min limits.max_bytes (64 * 1024 * 1024))
                    limits)
               ~on_interrupted:(fun metadata ->
                 interrupted_metadata := Some metadata)
               ~cancelled:(fun () ->
                 Provider_transport.interrupted ()
                 || Session_execution.is_interrupted context.session_id)
               ~session_id:context.session_id
               ?shell:
                 (Option.map
                    (fun select ->
                      Shell_select.resolve_service select Shell_select.Compat)
                    context.shell_select)
               ~extra_env:
                 (match context.shell_env with
                 | Some resolve -> resolve ()
                 | None -> [])
               tool_input
           with
           | Error message -> (
               match !interrupted_metadata with
               | Some metadata ->
                   failed_with_metadata call "tool.execution" message (Some metadata)
               | None -> failed call "tool.execution" message)
           | Ok output ->
               let timeout_ms =
                 if context.subagent_join
                    && Option.value persistent ~default:false
                 then 0
                 else
                   match timeout with
                   | Some value when value > 0 ->
                       if context.codemode && context.codemode_shell_timeout
                       then min value Tool_bash.codemode_max_timeout_ms
                       else if
                         context.codemode || context.automation
                         || Option.value background ~default:false
                       then value
                       else min value Tool_bash.max_timeout_ms
                   | _ ->
                       if context.codemode && context.codemode_shell_timeout
                       then Tool_bash.codemode_timeout_ms
                       else Tool_bash.default_timeout_ms
               in
               let content =
                 List.map
                   (fun text -> Message.ToolText { text })
                   (Tool_bash.to_model_content ~wait:context.wait_offered
                      output timeout_ms)
               in
               let structured =
                 Message.Object
                   (opt_field "shellID"
                      (Option.map (fun id -> Message.String id) output.shell_id)
                    @ [
                        ( "exitCode",
                          match output.exit_code with
                          | Some code -> Message.Int code
                          | None -> Message.Null );
                      ]
                    @ opt_field "signal"
                        (Option.map (fun s -> Message.String s) output.signal)
                    @ [ ("truncated", Message.Bool output.truncated) ]
                    @ opt_field "fullOutputPath"
                        (Option.map
                           (fun p -> Message.String p)
                           output.full_output_path)
                    @ opt_field "pid"
                        (Option.map (fun pid -> Message.Int pid) output.pid)
                    @ [
                        ("wallTimeSeconds", Message.Float output.wall_time_seconds);
                        ("output", Message.String output.output);
                      ])
               in
               settle call
                 (Completed
                    {
                      content;
                      (* toolResult metadata order:
                         {status, truncated, exit, signal, timeout,
                         killed, shellID, pid} *)
                      metadata =
                        Some
                          ([
                             ( "status",
                               Message.String
                                 (match output.status with
                                  | Tool_bash.Completed -> "completed"
                                  | Tool_bash.Running -> "running") );
                             ("truncated", Message.Bool output.truncated);
                           ]
                           @ opt_field "exit"
                               (Option.map (fun c -> Message.Int c) output.exit_code)
                           @ opt_field "signal"
                               (Option.map (fun s -> Message.String s) output.signal)
                           @ (if output.timeout
                              then [ ("timeout", Message.Bool true) ]
                              else [])
                           @ opt_field "shellID"
                               (Option.map
                                  (fun id -> Message.String id)
                                  output.shell_id)
                           @ opt_field "pid"
                               (Option.map
                                  (fun pid -> Message.Int pid)
                                  output.pid));
                      output = Some structured;
                    })))


(* ---------- direct built-ins: question/subagent/todo/web ---------- *)

let rec json_of_message = function
  | Message.Null -> Json.Null
  | Message.Bool value -> Json.Bool value
  | Message.Int value -> Json.Number (string_of_int value)
  | Message.Float value -> Json.Number (Printf.sprintf "%g" value)
  | Message.String value -> Json.String value
  | Message.Array values -> Json.Array (List.map json_of_message values)
  | Message.Object fields ->
      Json.Object (List.map (fun (k, v) -> (k, json_of_message v)) fields)

let rec message_of_json = function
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
  | Json.Array values -> Message.Array (List.map message_of_json values)
  | Json.Object fields ->
      Message.Object (List.map (fun (k, v) -> (k, message_of_json v)) fields)

let metadata_of_json = function
  | Json.Object fields ->
      Some (List.map (fun (k, v) -> (k, message_of_json v)) fields)
  | _ -> None

let completed_text call ~content ~metadata ~output =
  settle call
    (Completed
       { content = text_content content; metadata; output })

let execute_todowrite context call input =
  match Tool_task.Todo.validate (json_of_message input) with
  | Error issues ->
      failed call "tool.execution" (invalid_arguments call.name issues input)
  | Ok tool_input -> (
      let authorize (request : Tool_task.permission_request) =
        authorize context call ~action:request.action
          ~resources:request.resources ~save:request.save
      in
      match
        Tool_task.Todo.execute ~authorize ~state:context.todo_state tool_input
      with
      | Error message -> failed call "tool.execution" message
      | Ok result ->
          completed_text call ~content:result.content
            ~metadata:(metadata_of_json result.metadata)
            ~output:
              (Some
                 (Message.Object
                    [
                      ( "todos",
                        message_of_json
                          (Tool_task.Todo.todos_to_json result.output.todos) );
                    ])))

let execute_question context call input =
  match Tool_task.Question.validate (json_of_message input) with
  | Error issues ->
      failed call "tool.execution" (invalid_arguments call.name issues input)
  | Ok tool_input -> (
      match context.question_ask with
      | None ->
          (* no ask channel: dismissal defect, stop the turn *)
          context.declined := true;
          settle call Declined
      | Some ask -> (
          let ask request =
            Mutex.lock context.question_mutex;
            Fun.protect
              ~finally:(fun () -> Mutex.unlock context.question_mutex)
              (fun () -> ask request)
          in
          let authorize (request : Tool_task.permission_request) =
            authorize context call ~action:request.action
              ~resources:request.resources ~save:request.save
          in
          match
            Tool_task.Question.execute ~authorize ~ask
              ~session_id:context.session_id ?message_id:context.message_id
              ?parent_id:
                (if context.codemode then !(context.parent_call_id) else None)
              ~call_id:call.id tool_input
          with
          | Error message -> failed call "tool.execution" message
          | Ok result ->
              completed_text call ~content:result.content
                ~metadata:(metadata_of_json result.metadata)
                ~output:
                  (Some
                     (Message.Object
                        [
                          ( "answers",
                            Message.Array
                              (List.map
                                 (fun values ->
                                   Message.Array
                                     (List.map
                                        (fun v -> Message.String v)
                                        values))
                                 result.output.answers) );
                        ]))
          | exception Tool_task.Question.Cancelled ->
              (* dismissal defect: settle Declined so the step
                 interrupts instead of feeding the model a
                 tool error it continues from (esc appeared
                 to not cancel) *)
              context.declined := true;
              settle call Declined))

let execute_webfetch context call input =
  match decoder_of call.name input with
  | Error message -> failed call "tool.execution" message
  | Ok decoder ->
      let url = req_string decoder "url" in
      let format =
        match opt_string decoder "format" with
        | None -> Tool_web.Webfetch.Markdown
        | Some text -> (
            match Tool_web.Webfetch.format_of_string text with
            | Some format -> format
            | None ->
                issue decoder "format" "Expected \"text\", \"markdown\" or \"html\"";
                Tool_web.Webfetch.Markdown)
      in
      let timeout =
        match List.assoc_opt "timeout" decoder.fields with
        | None -> None
        | Some (Message.Int value) -> Some (float_of_int value)
        | Some (Message.Float value) -> Some value
        | Some _ ->
            issue decoder "timeout" "Expected number";
            None
      in
      (match timeout with
       | Some value when not (Float.is_finite value && value > 0. && value <= 120.) ->
           issue decoder "timeout"
             "Expected a value greater than 0 and less than or equal to 120"
       | _ -> ());
      (match
         finish_decode call.name input decoder (fun () ->
             { Tool_web.Webfetch.url; format; timeout })
       with
       | Error message -> failed call "tool.execution" message
       | Ok tool_input -> (
           let authorize (request : Tool_web.permission_request) =
             if
               authorize_with_metadata context call ~action:request.action
                 ~resources:request.resources ~metadata:request.metadata
                 ~save:(Some request.save) ()
             then Ok ()
             else Error ("Permission denied: " ^ request.action)
           in
           let assert_not_denied (request : Tool_web.permission_request) =
             let source =
               Option.map
                 (fun message_id -> { Permission.message_id; id = call.id })
                 context.message_id
             in
             let permission_request =
               Permission.make_request ~session_id:context.session_id
                 ~action:request.action ~resources:request.resources
                 ~metadata:request.metadata ?source
                 ?scope:context.permission_scope
                 ~tool_name:call.name ~tool_input:call.input ()
             in
             match
               Permission.decide ?unattended:context.unattended
                 ~managed:(context.managed ()) ~policy:context.policy ~saved:!(context.saved)
                 permission_request
             with
             | Permission.Denied blocked ->
                 (* Blocked settlement unwraps past the leaf's
                    Unable-to-fetch wrapper (runtime settleError). *)
                 raise (Blocked_call blocked)
             | Permission.Allowed | Permission.Asking _ -> Ok ()
           in
           match
             Tool_web.Webfetch.execute ~authorize ~assert_not_denied tool_input
           with
           | Error _message ->
               (* ToolFailure with a plain cause: type "unknown",
                  curated message (to-session-error.ts). *)
               failed call "unknown" ("Unable to fetch " ^ url)
           | Ok result ->
               completed_text call ~content:result.content
                 ~metadata:
                   (Some
                      [
                        ( "contentType",
                          Message.String result.metadata_content_type );
                      ])
                 ~output:
                   (Some
                      (Message.Object
                         [
                           ( "contentType",
                             Message.String result.output.content_type );
                           ("output", Message.String result.output.output);
                         ]))))

let execute_skill context call input =
  match decoder_of call.name input with
  | Error message -> failed call "tool.execution" message
  | Ok decoder ->
      let id = req_string decoder "id" in
      (match
         finish_decode call.name input decoder (fun () ->
             { Tool_hooks.Skill.id })
       with
      | Error message -> failed call "tool.execution" message
      | Ok tool_input -> (
          match context.skill_resolve with
          | None ->
              failed call "tool.execution"
                (Tool_hooks.Skill.unable_to_load tool_input.id)
          | Some resolve -> (
              let authorize (request : Tool_hooks.permission_request) =
                authorize context call ~action:request.action
                  ~resources:request.resources ~save:request.save
              in
              match
                Tool_hooks.Skill.execute_typed ~authorize ~resolve tool_input
              with
              | Error failure -> failed call failure.type_ failure.message
              | Ok result ->
                  completed_text call ~content:result.content
                    ~metadata:(metadata_of_json result.metadata)
                    ~output:
                      (Some
                         (Message.Object
                            [
                              ( "directory",
                                Message.String result.output.directory );
                              ("content", Message.String result.output.content);
                            ])))))

let execute_wait context call =
  match call.input with
  | Message.Object _ -> (
      match context.wait_handler with
      | None ->
          failed call "tool.execution"
            "No background jobs are currently running."
      | Some handler -> (
          match handler () with
          | Error message -> failed call "tool.execution" message
          | Ok content ->
              completed_text call ~content ~metadata:None
                ~output:(Some (Message.String content))))
  | _ ->
      failed call "tool.execution"
        (invalid_arguments call.name
           [ ("root", "Expected an object") ]
           call.input)

let execute_cancel context call input =
  match decoder_of call.name input with
  | Error message -> failed call "tool.execution" message
  | Ok decoder ->
      let ids =
        match List.assoc_opt "ids" decoder.fields with
        | Some (Message.Array values) ->
            List.filter_map
              (function
                | Message.String value -> Some value
                | _ ->
                    issue decoder "ids" "Expected string";
                    None)
              values
        | Some _ ->
            issue decoder "ids" "Expected an array";
            []
        | None ->
            issue decoder "ids" "Missing key";
            []
      in
      if ids = [] && decoder.issues = [] then
        issue decoder "ids" "Expected a length of at least 1";
      let ids =
        List.fold_left
          (fun acc id -> if List.mem id acc then acc else acc @ [ id ])
          [] ids
      in
      (match finish_decode call.name input decoder (fun () -> ids) with
      | Error message -> failed call "tool.execution" message
      | Ok ids -> (
          match context.cancel_handler with
          | None ->
              let content =
                Tool_hooks.Cancel.execute
                  ~outcome:(fun _ -> Tool_hooks.Cancel.Missing)
                  ids
              in
              completed_text call ~content ~metadata:None
                ~output:(Some (Message.String content))
          | Some handler -> (
              match handler ids with
              | Error message -> failed call "tool.execution" message
              | Ok content ->
                  completed_text call ~content ~metadata:None
                    ~output:(Some (Message.String content)))))

let execute_env_secret context call input =
  match decoder_of call.name input with
  | Error message -> failed call "tool.execution" message
  | Ok decoder ->
      let name = req_string decoder "name" in
      if decoder.issues = [] then begin
        if String.length name < 1 then
          issue decoder "name" "Expected a length of at least 1"
        else if String.length name > 128 then
          issue decoder "name" "Expected a length of at most 128"
        else if not (Tool_hooks.Env_secret.valid_name name) then
          issue decoder "name"
            "Expected a string matching the pattern ^[A-Z_][A-Z0-9_]*$"
      end;
      let reason = opt_string decoder "reason" in
      let scope =
        match opt_string decoder "scope" with
        | None -> None
        | Some text -> (
            match Tool_hooks.Env_secret.scope_of_string text with
            | Some scope -> Some scope
            | None ->
                issue decoder "scope"
                  "Expected \"global\" | \"project\"";
                None)
      in
      (match
         finish_decode call.name input decoder (fun () ->
             { Tool_hooks.Env_secret.name; reason; scope })
       with
      | Error message -> failed call "tool.execution" message
      | Ok tool_input -> (
          (* Permission is asserted here, as the leaf does, before
             the host store/form handler runs. *)
          let request = Tool_hooks.Env_secret.permission_request tool_input in
          if
            not
              (authorize context call ~action:request.action
                 ~resources:request.resources ~save:request.save)
          then
            failed call "tool.execution"
              ("Permission denied: " ^ Tool_hooks.Env_secret.name)
          else
            match context.env_secret_handler with
            | None ->
                failed call "tool.execution"
                  (Printf.sprintf
                     "%s is still not set. The user has to add it in                       OpenCode Secrets (the desktop app's Settings                       \xe2\x80\xba Secrets, or /secret %s in its composer)                       before shell commands can use it."
                     tool_input.name tool_input.name)
            | Some handler -> (
                Tool_hooks.Env_secret.form_tool :=
                  Option.map
                    (fun message_id -> (message_id, call.id))
                    context.message_id;
                Tool_hooks.Env_secret.last_error_metadata := None;
                let outcome = handler tool_input in
                Tool_hooks.Env_secret.form_tool := None;
                match outcome with
                | Error message -> (
                    match !Tool_hooks.Env_secret.last_error_metadata with
                    | Some (Json.Object fields) ->
                        failed_with_metadata call "tool.execution" message
                          (Some
                             (List.map
                                (fun (key, value) ->
                                  (key, message_of_json value))
                                fields))
                    | _ -> failed call "tool.execution" message)
                | Ok result ->
                    completed_text call ~content:result.content
                      ~metadata:(metadata_of_json result.metadata)
                      ~output:
                        (Some
                           (Message.Object
                              [
                                ("name", Message.String result.output.name);
                                ( "status",
                                  Message.String result.output.status );
                                ( "scope",
                                  Message.String
                                    (Tool_hooks.Env_secret.scope_to_string
                                       result.output.scope) );
                              ])))))

let execute_hosted context call handler unavailable =
  match handler with
  | None -> failed call "tool.execution" unavailable
  | Some handler -> (
      let progress metadata =
        match context.progress with
        | Some progress -> progress ~id:call.id metadata
        | None -> ()
      in
      match handler (call.input, progress) with
      | Error failure ->
          failed_with_metadata call failure.type_ failure.message
            failure.metadata
      | Ok (content, output, metadata) ->
          completed_text call ~content ~metadata ~output)

(* generate_image / generate_video input decode
   (tool/plugin/{image,video}-generate.ts Input): schema failures
   are invalid-arguments, never a defaulted empty prompt. *)
let media_decode_issues name input =
  let issues = ref [] in
  let issue path message = issues := !issues @ [ (path, message) ] in
  (match input with
   | Message.Object fields ->
       let field name = List.assoc_opt name fields in
       let opt_string name =
         match field name with
         | None -> None
         | Some (Message.String value) -> Some value
         | Some _ ->
             issue name "Expected string";
             None
       in
       let non_empty name value =
         match value with
         | Some "" -> issue name "Expected a length of at least 1"
         | _ -> ()
       in
       (match field "prompt" with
        | Some (Message.String prompt) ->
            if prompt = "" then
              issue "prompt" "Expected a length of at least 1"
        | Some _ -> issue "prompt" "Expected string"
        | None -> issue "prompt" "Missing key");
       let string_array name ~max =
         match field name with
         | None -> ()
         | Some (Message.Array items) ->
             if items = [] then
               issue name "Expected a length of at least 1";
             (match max with
              | Some max when List.length items > max ->
                  issue name
                    (Printf.sprintf "Expected a length of at most %d" max)
              | _ -> ());
             List.iteri
               (fun index item ->
                 match item with
                 | Message.String "" ->
                     issue
                       (Printf.sprintf "%s[%d]" name index)
                       "Expected a length of at least 1"
                 | Message.String _ -> ()
                 | _ ->
                     issue
                       (Printf.sprintf "%s[%d]" name index)
                       "Expected string")
               items
         | Some _ -> issue name "Expected an array"
       in
       if name = "generate_image" then begin
         string_array "images" ~max:(Some 16);
         ignore (opt_string "aspect");
         ignore (opt_string "resolution");
         ignore (opt_string "model");
         ignore (opt_string "path")
       end
       else begin
         non_empty "start" (opt_string "start");
         non_empty "end" (opt_string "end");
         string_array "references" ~max:None;
         (match field "duration" with
          | None -> ()
          | Some (Message.Int value) ->
              if value <= 0 then
                issue "duration" "Expected a value greater than 0"
          | Some (Message.Float value) when Float.is_integer value ->
              if value <= 0. then
                issue "duration" "Expected a value greater than 0"
          | Some _ -> issue "duration" "Expected integer");
         ignore (opt_string "aspect");
         ignore (opt_string "resolution");
         (match field "sound" with
          | None | Some (Message.Bool _) -> ()
          | Some _ -> issue "sound" "Expected boolean");
         ignore (opt_string "model");
         ignore (opt_string "path")
       end
   | _ -> issue "root" "Expected an object");
  !issues

(* codemode execute dispatch hook, registered by Codemode_exec *)
let execute_hook : (context -> call -> settled) option ref = ref None

(* Permission.publish_authorizer is a process-global slot the
   namespace handler reads; concurrent namespace calls serialize
   around it so one call's authorizer cannot answer another's. *)
let namespace_mutex = Mutex.create ()

(* ---------- one call ---------- *)

let execute_call_inner context call =
  try
    if call.provider_executed then
      (* Hosted calls settle from the provider stream, never here;
         unsettled at step end they fail result-missing. *)
      settle call (Failed result_missing)
    else if context.last_step && Some call.name <> context.ends_turn_tool then
      failed call "tool.execution" "Tools are disabled on the last step."
    else
      match call.name with
      | "read" -> execute_read context call call.input
      | "glob" -> execute_glob context call call.input
      | "grep" -> execute_grep context call call.input
      | "edit" -> execute_edit context call call.input
      | "write" -> execute_write context call call.input
      | "patch" -> execute_patch context call call.input
      | "shell" -> execute_shell context call call.input
      | "question" -> execute_question context call call.input
      | "subagent" -> (
          match Tool_task.Subagent.validate (json_of_message call.input) with
          | Error issues ->
              failed call "tool.execution"
                (invalid_arguments call.name issues call.input)
          | Ok _ ->
              execute_hosted context call context.subagent_handler
                "Subagent is not available in this session.")
      | "todowrite" ->
          if context.todo_enabled = Some false then
            failed call "tool.execution"
              "Tool is not available for this request: todowrite"
          else execute_todowrite context call call.input
      | "webfetch" ->
          if context.full_codemode then
            failed call "tool.execution"
              "Tool is not available for this request: webfetch"
          else execute_webfetch context call call.input
      | "websearch" -> (
          (* permission.assert (tool/plugin/websearch.ts): action
             websearch, resources [query], save ["*"], metadata
             {query}; ask goes to the surface permission footer,
             deny blocks. The host handler only re-checks deny. *)
          match call.input with
          | Message.Object fields -> (
              match List.assoc_opt "query" fields with
              | Some (Message.String query) ->
                  ignore
                    (authorize_with_metadata context call ~action:"websearch"
                       ~resources:[ query ] ~metadata:[ ("query", query) ]
                       ~save:(Some [ "*" ]) ());
                  execute_hosted context call context.websearch_handler
                    ("Unable to search the web for " ^ query)
              | Some _ ->
                  failed call "tool.execution"
                    (invalid_arguments call.name
                       [ ("query", "Expected string") ] call.input)
              | None ->
                  failed call "tool.execution"
                    (invalid_arguments call.name
                       [ ("query", "Missing key") ] call.input))
          | _ ->
              failed call "tool.execution"
                (invalid_arguments call.name
                   [ ("root", "Expected an object") ] call.input))
      | "skill" -> execute_skill context call call.input
      | "wait" -> execute_wait context call
      | "cancel" -> execute_cancel context call call.input
      | "request_secret" -> execute_env_secret context call call.input
      | ("generate_image" | "generate_video") as name -> (
          match media_decode_issues name call.input with
          | _ :: _ as issues ->
              failed call "tool.execution"
                (invalid_arguments name issues call.input)
          | [] -> (
              match context.media_handler with
              | None ->
                  failed call "tool.execution"
                    (if name = "generate_image" then
                       "No image model is available."
                     else "No video model is available.")
              | Some handler -> (
                  match
                    with_leaf_authorizer context call (fun () ->
                        handler name call.input)
                  with
                  | Error message -> failed call "tool.execution" message
                  | Ok (content, output, metadata) ->
                      completed_text call ~content ~metadata ~output)))
      | "cd" -> (
          match Tool_cd_classify.Cd.decode_issues call.input with
          | Error issues ->
              failed call "tool.execution"
                (invalid_arguments
                   ~signature:(expected_input_signature context "cd")
                   "cd" issues call.input)
          | Ok (Some path) when String.trim path = "" ->
              failed call "tool.execution"
                "Working directory path must not be empty."
          | Ok path ->
              let path = Option.map String.trim path in
              (match context.cd_handler with
               | None ->
                   failed call "tool.execution"
                     (Tool_cd_classify.Cd.unable path)
               | Some handler -> (
                   let authorize ~action ~resources ~save ~metadata =
                     if
                       authorize_with_metadata context call ~action ~resources
                         ~metadata:[] ~metadata_json:metadata ~save ()
                     then Ok ()
                     else Error ("Permission denied: " ^ action)
                   in
                   match handler authorize path with
                   | Error message -> failed call "tool.execution" message
                   | Ok (content, output, metadata) ->
                       completed_text call ~content ~metadata ~output)))
      | "classify" -> (
          match Tool_cd_classify.Classify.decode_issues call.input with
          | Error issues ->
              failed call "tool.execution"
                (invalid_arguments call.name issues call.input)
          | Ok payload -> (
              match context.classify_handler with
              | None ->
                  failed call "tool.execution"
                    Tool_cd_classify.Classify.no_model
              | Some handler -> (
                  match handler payload with
                  | Error message -> failed call "tool.execution" message
                  | Ok (content, output, metadata) ->
                      completed_text call ~content ~metadata ~output)))
      | "structured_output" ->
          if context.codemode then
            failed call "tool.execution"
              "structured_output must be called directly, not inside execute."
          else (
            match context.structured_output with
            | None ->
                failed call "tool.execution"
                  "structured_output only works in an agent started by a Code Mode script with a schema."
            | Some handler -> (
                match handler call.input with
                | Ok text ->
                    settle call
                      (Completed
                         {
                           content = [ Message.ToolText { text } ];
                           metadata = None;
                           (* The leaf returns content only. *)
                           output = None;
                         })
                | Error message -> failed call "tool.execution" message))
      | "execute" -> (
          match !execute_hook with
          | Some hook -> hook context call
          | None ->
              failed call "tool.execution"
                "No tool named \"execute\" is currently available. Please use a tool from the available tool list.")
      | name when List.mem_assoc name context.simulated_tools -> (
          let action = List.assoc name context.simulated_tools in
          ignore
            (authorize context call ~action ~resources:[ "*" ]
               ~save:(Some [ "*" ]));
          match context.simulated_handler with
          | None ->
              failed call "tool.execution"
                (Printf.sprintf
                   "No tool named \"%s\" is currently available. Please use a \
                    tool from the available tool list."
                   name)
          | Some handler -> (
              match handler name call.input with
              | Error message -> failed call "tool.execution" message
              | Ok (content, output, metadata) ->
                  settle call (Completed { content; metadata; output })))
      | name -> (
          match Tool_namespace.find_effective name with
          | Some definition -> (
              match Tool_namespace.decode definition call.input with
              | Error issues ->
                  failed call "tool.execution"
                    (invalid_arguments name issues call.input)
              | Ok () -> (
              match
                Tool_namespace.validate ~session_id:context.session_id
                  definition call.input
              with
              | Error message -> failed call "tool.execution" message
              | Ok () -> (
                  match context.namespace_handler with
                  | None ->
                      failed call "tool.execution"
                        (Tool_namespace.unavailable definition)
                  | Some handler -> (
                      (* Leaf permission assertions (the original
                         plugin executes assert before acting):
                         deny settles permission.rejected, ask goes
                         to the surface, as for direct tools. Runs
                         for direct and Code Mode calls alike, since
                         both dispatch through here. *)
                      List.iter
                        (fun (request : Tool_namespace.permission_request) ->
                          ignore
                            (authorize_with_metadata context call
                               ~action:request.action
                               ~resources:request.resources
                               ~metadata:request.metadata
                               ~save:request.save ()))
                        (Tool_namespace.permission_requests
                           ~cwd:context.cwd definition call.input);
                      Mutex.lock namespace_mutex;
                      Fun.protect
                        ~finally:(fun () -> Mutex.unlock namespace_mutex)
                        (fun () ->
                      (* artifact_publish assertion for the namespace
                         artifact tools (tool/plugin/artifact.ts):
                         explicit allow only, resource and save are
                         destination:visibility, metadata carries the
                         prompt's title/provider/destination/visibility. *)
                      let previous_authorizer =
                        !Permission.publish_authorizer
                      in
                      Permission.publish_authorizer :=
                        Some
                          (fun target ->
                            ignore
                              (authorize_with_metadata context call
                                 ~action:"artifact_publish"
                                 ~resources:
                                   [
                                     target.destination ^ ":"
                                     ^ target.visibility;
                                   ]
                                 ~metadata:
                                   [
                                     ("title", target.title);
                                     ("provider", target.provider);
                                     ("destination", target.destination);
                                     ("visibility", target.visibility);
                                   ]
                                 ~save:
                                   (Some
                                      [
                                        target.destination ^ ":"
                                        ^ target.visibility;
                                      ])
                                 ());
                            Ok ());
                      Permission.pending_tool_content := None;
                      let outcome =
                        try
                          with_leaf_authorizer context call (fun () ->
                              handler
                                (Tool_namespace.qualified_path definition)
                                call.input)
                        with exn ->
                          Permission.publish_authorizer :=
                            previous_authorizer;
                          raise exn
                      in
                      Permission.publish_authorizer :=
                        previous_authorizer;
                      match outcome with
                      | Error message -> failed call "tool.execution" message
                      | Ok (content, output, metadata) -> (
                          match !Permission.pending_tool_content with
                          | Some parts ->
                              Permission.pending_tool_content := None;
                              settle call
                                (Completed
                                   { content = parts; metadata; output })
                          | None ->
                              completed_text call ~content ~metadata
                                ~output))))))
          | None ->
              failed call "tool.execution"
            (Printf.sprintf
               "No tool named \"%s\" is currently available. Please use a \
                tool from the available tool list."
                 name))
  with
  | Blocked_call blocked ->
      (* plugin/plan.ts: only the plan agent's edit/write/patch
         permission blocks are rewritten; other failures keep
         their message. *)
      let message =
        match (context.agent_id, context.home) with
        | Some "plan", Some home
          when List.mem call.name [ "edit"; "write"; "patch" ] ->
            Printf.sprintf
              "Cannot use %s to modify files outside the Plan directory: %s"
              call.name (Agent.plan_directory ~home)
        | _ -> Permission.blocked_message blocked
      in
      failed call "permission.rejected" message
  | Corrected_call feedback -> failed call "permission.rejected" feedback
  | Declined_call -> settle call Declined
  | Interrupted_call -> settle call (Failed tools_interrupted)
  | Unix.Unix_error (err, _, _) ->
      failed call "unknown" (Unix.error_message err)
  | Sys_error message -> failed call "unknown" message
  | exn -> failed call "tool.execution" (Printexc.to_string exn)

(* env-secret tool execute.after: scrub settled content/output/
   metadata and error messages through the redactor. *)
let scrub_settled context settled =
  match context.redactor with
  | None -> settled
  | Some resolve -> (
      let redactor = resolve () in
      if not redactor.active then settled
      else
        let scrub_json json =
          message_of_json (redactor.value (json_of_message json))
        in
        let outcome =
          match settled.outcome with
          | Completed { content; metadata; output } ->
              Completed
                {
                  content =
                    List.map
                      (function
                        | Message.ToolText { text } ->
                            Message.ToolText { text = redactor.text text }
                        | file -> file)
                      content;
                  metadata =
                    Option.map
                      (List.map (fun (key, value) ->
                           (redactor.text key, scrub_json value)))
                      metadata;
                  output = Option.map scrub_json output;
                }
          | Failed error ->
              Failed { error with message = redactor.text error.message }
          | Declined -> Declined
        in
        settle
          ?error_metadata:
            (Option.map
               (List.map (fun (key, value) ->
                    (redactor.text key, scrub_json value)))
               settled.error_metadata)
          settled.call outcome)

let execute_call context call =
  scrub_settled context (execute_call_inner context call)

(* A step's calls concurrently, settling in call order
   (step.ts forkScoped per tool-call event, joined at step end).
   A decline stops the step: siblings that had not finished when
   the decline landed settle interrupted (failUnsettledTools),
   siblings already settled keep their outcome. The executor is
   injected so MCP/plugin dispatch shares the same concurrency
   and decline semantics instead of re-serializing. *)
let execute_calls_with execute calls =
  match calls with
  | [] -> []
  | [ call ] -> [ execute call ]
  | _ ->
      let slots = Array.make (List.length calls) None in
      let threads =
        List.mapi
          (fun index call ->
            Thread.create
              (fun () ->
                let settled =
                  try execute call
                  with exn ->
                    failed call "tool.execution" (Printexc.to_string exn)
                in
                slots.(index) <- Some (settled, Unix.gettimeofday ()))
              ())
          calls
      in
      List.iter Thread.join threads;
      let results =
        Array.to_list slots
        |> List.map (function
             | Some result -> result
             | None -> assert false)
      in
      let decline_at =
        List.fold_left
          (fun acc (settled, finished_at) ->
            if settled.outcome = Declined then
              match acc with
              | None -> Some finished_at
              | Some earliest -> Some (min earliest finished_at)
            else acc)
          None results
      in
      List.map
        (fun (settled, finished_at) ->
          match decline_at with
          | Some at
            when settled.outcome <> Declined && finished_at > at ->
              settle settled.call (Failed tools_interrupted)
          | _ -> settled)
        results

let reset_declined context = context.declined := false

let execute_calls context calls =
  reset_declined context;
  execute_calls_with (execute_call context) calls

(* ---------- result backfill (to-llm-message.ts) ---------- *)

let tool_content_json = function
  | Message.ToolText { text } ->
      Message.Object
        [ ("type", Message.String "text"); ("text", Message.String text) ]
  | Message.ToolFile { uri; mime; name } ->
      Message.Object
        ([ ("type", Message.String "file");
           ("uri", Message.String uri);
           ("mime", Message.String mime) ]
         @ opt_field "name" (Option.map (fun n -> Message.String n) name))

(* ToolResultPart: completed single text becomes a text result,
   other content a content result; errors carry the session error
   plus any content. *)
let tool_result_json settled =
  let result =
    match settled.outcome with
    | Completed { content = [ Message.ToolText { text } ]; _ } ->
        Message.Object
          [ ("type", Message.String "text"); ("value", Message.String text) ]
    | Completed { content; _ } ->
        Message.Object
          [
            ("type", Message.String "content");
            ("value", Message.Array (List.map tool_content_json content));
          ]
    | Failed _ | Declined ->
        let error =
          match settled.outcome with
          | Declined -> declined_error_for settled.call
          | Failed error -> error
          | Completed _ -> declined_error
        in
        Message.Object
          [
            ("type", Message.String "error");
            ( "value",
              Message.Object
                [
                  ( "error",
                    Message.Object
                      [
                        ("type", Message.String error.type_);
                        ("message", Message.String error.message);
                      ] );
                  ("content", Message.Array []);
                ] );
          ]
  in
  Message.Object
    ([
       ("type", Message.String "tool-result");
       ("id", Message.String settled.call.id);
       ("name", Message.String settled.call.name);
       ("result", result);
     ]
     @
     if settled.call.provider_executed then
       [ ("providerExecuted", Message.Bool true) ]
     else [])

(* ---------- one step over a folded turn ---------- *)

type step_result = {
  turn : Turn.result;
  settled : settled list;
  needs_continuation : bool;
  declined : bool;
  ends_turn : bool;
}

(* Malformed tool input settles as tool.input-json with the raw
   excerpt, publish-stream-event.ts INPUT_FAILURES. *)
let malformed_settled (id, name, raw) =
  let excerpt =
    if String.length raw > 2048 then String.sub raw 0 2048 else raw
  in
  let message =
    "The tool input could not be parsed as JSON, so the call was not \
     executed. Reissue the call with valid JSON arguments."
    ^ if raw = "" then ""
      else
        Printf.sprintf
          "\n\nInput excerpt (first %d of %d characters):\n%s%s"
          (String.length excerpt) (String.length raw) excerpt
          (if String.length raw > String.length excerpt then "\n[truncated]"
           else "")
  in
  failed
    { id; name; input = Message.Object []; provider_executed = false }
    "tool.input-json" message

let calls_of_turn (turn : Turn.result) =
  List.filter_map
    (function
      | Message.Tool tool -> (
          match tool.state with
          | Message.Running { input; _ } ->
              Some
                {
                  id = tool.id;
                  name = tool.name;
                  input = Message.Object input;
                  provider_executed = tool.executed = Some true;
                }
          | Message.Streaming _ | Message.Completed _ | Message.Error _ ->
              None)
      | Message.Text _ | Message.Reasoning _ | Message.Compaction_part _ -> None)
    turn.content

(* Streaming tool input that never became a call settles
   tool.input-incomplete (length variant when the output limit
   cut the arguments off). *)
let incomplete_settled turn =
  List.filter_map
    (function
      | Message.Tool tool -> (
          match tool.state with
          | Message.Streaming { input } ->
              let message =
                if turn.Turn.finish.reason = Turn.Length then
                  "The tool call was not executed because the output \
                   token limit (stop reason: length) was reached before \
                   you could complete the arguments. Break large \
                   payloads into smaller tool calls and reissue the \
                   call with complete arguments."
                else
                  "Tool call arguments were not completed and were not \
                   executed. Reissue the call with complete arguments."
              in
              let excerpt =
                if String.length input > 2048 then String.sub input 0 2048
                else input
              in
              let message =
                message
                ^ if input = "" then ""
                  else
                    Printf.sprintf
                      "\n\nInput excerpt (first %d of %d characters):\n%s%s"
                      (String.length excerpt) (String.length input) excerpt
                      (if String.length input > String.length excerpt then
                         "\n[truncated]"
                       else "")
              in
              Some
                (failed
                   {
                     id = tool.id;
                     name = tool.name;
                     input = Message.Object [];
                     provider_executed = tool.executed = Some true;
                   }
                   "tool.input-incomplete" message)
          | _ -> None)
      | Message.Text _ | Message.Reasoning _ | Message.Compaction_part _ -> None)
    turn.content

(* step.ts: executeTool outcome flatMap toolOutput.truncate; a
   Tool.Error message is truncated as a single text part and the
   bounded text joins back into the error message. *)
let rec json_of_message_json = function
  | Message.Null -> Json.Null
  | Message.Bool value -> Json.Bool value
  | Message.Int value -> Json.Number (string_of_int value)
  | Message.Float value -> Json.Number (Printf.sprintf "%g" value)
  | Message.String value -> Json.String value
  | Message.Array items -> Json.Array (List.map json_of_message_json items)
  | Message.Object fields ->
      Json.Object
        (List.map (fun (key, value) -> (key, json_of_message_json value)) fields)

let rec message_json_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool value -> Message.Bool value
  | Json.Number raw -> (
      match int_of_string_opt raw with
      | Some value -> Message.Int value
      | None -> Message.Float (float_of_string raw))
  | Json.String value -> Message.String value
  | Json.Array items -> Message.Array (List.map message_json_of_json items)
  | Json.Object fields ->
      Message.Object
        (List.map (fun (key, value) -> (key, message_json_of_json value)) fields)

let bound_outcome context (settled : settled) =
  match context.tool_output with
  | None -> settled
  | Some output -> (
      match settled.outcome with
      | Declined -> settled
      | Completed { content; metadata; output = structured } ->
          let bounded =
            Tool_output.truncate output
              {
                Tool_output.content =
                  List.map
                    (function
                      | Message.ToolText { text } -> Tool_output.Text text
                      | Message.ToolFile { uri; mime; name } ->
                          Tool_output.File
                            (Json.Object
                               ([
                                  ("uri", Json.String uri);
                                  ("mime", Json.String mime);
                                ]
                               @
                               match name with
                               | Some name -> [ ("name", Json.String name) ]
                               | None -> [])))
                    content;
                metadata =
                  List.map
                    (fun (key, value) -> (key, json_of_message_json value))
                    (Option.value metadata ~default:[]);
              }
          in
          let content =
            List.map
              (function
                | Tool_output.Text text -> Message.ToolText { text }
                | Tool_output.File json ->
                    Message.ToolFile
                      {
                        uri =
                          Option.value
                            (Option.bind (Json.find "uri" json) Json.as_string)
                            ~default:"";
                        mime =
                          Option.value
                            (Option.bind (Json.find "mime" json) Json.as_string)
                            ~default:"";
                        name =
                          Option.bind (Json.find "name" json) Json.as_string;
                      })
              bounded.content
          in
          settle settled.call
            (Completed
               {
                 content;
                 metadata =
                   Some
                     (List.map
                        (fun (key, value) ->
                          (key, message_json_of_json value))
                        bounded.metadata);
                 output = structured;
               })
      | Failed error ->
          let bounded =
            Tool_output.truncate output
              {
                Tool_output.content = [ Tool_output.Text error.message ];
                metadata = [];
              }
          in
          let message =
            bounded.content
            |> List.filter_map (function
                 | Tool_output.Text text -> Some text
                 | Tool_output.File _ -> None)
            |> String.concat "\n"
          in
          with_error_metadata
            (settle settled.call (Failed { error with message }))
            (error_metadata settled))

let settle_turn context turn =
  let local_calls, hosted_calls =
    List.partition
      (fun call -> not call.provider_executed)
      (calls_of_turn turn)
  in
  let settled_local = execute_calls context local_calls in
  let settled_hosted =
    List.map (fun call -> settle call (Failed result_missing)) hosted_calls
  in
  let settled_invalid =
    List.map malformed_settled turn.invalid @ incomplete_settled turn
  in
  let settled =
    List.map (bound_outcome context)
      (settled_local @ settled_hosted @ settled_invalid)
  in
  let declined =
    List.exists (fun settled -> settled.outcome = Declined) settled
  in
  let ends_turn =
    match context.ends_turn_tool with
    | None -> false
    | Some name ->
        List.exists
          (fun settled ->
            settled.call.name = name
            &&
            match settled.outcome with Completed _ -> true | _ -> false)
          settled
  in
  (* needsContinuation: a local tool was called or settled, unless
     the step ends the turn, is the last step, or was declined. *)
  let needs_continuation =
    (not declined) && (not ends_turn) && (not context.last_step)
    && (local_calls <> [] || settled_invalid <> [])
  in
  { turn; settled; needs_continuation; declined; ends_turn }

(* ---------- multi-step loop (runner/llm.ts) ---------- *)

type history_entry = { step : int; result : step_result }

type loop_outcome = Done | Declined_stop | Errored of string

type loop_result = { steps : step_result list; loop_outcome : loop_outcome }

(* [next] produces the next assistant turn given the history so
   far (settled tool results are backfilled through
   [tool_result_json] by the caller's request builder). On the
   final step of [max_steps] the caller appends
   [max_steps_prompt] and tools are refused. *)
let run_loop context ?max_steps ~next () =
  let rec go step history =
    let last_step =
      context.last_step
      ||
      match max_steps with Some max -> step >= max | None -> false
    in
    match next ~step ~last_step (List.rev history) with
    | Error message ->
        {
          steps = List.rev (List.map (fun entry -> entry.result) history);
          loop_outcome = Errored message;
        }
    | Ok turn ->
        let context = { context with last_step } in
        let result = settle_turn context turn in
        let history = { step; result } :: history in
        if result.declined then
          {
            steps = List.rev (List.map (fun entry -> entry.result) history);
            loop_outcome = Declined_stop;
          }
        else if result.needs_continuation then go (step + 1) history
        else
          {
            steps = List.rev (List.map (fun entry -> entry.result) history);
            loop_outcome = Done;
          }
  in
  go 1 []
