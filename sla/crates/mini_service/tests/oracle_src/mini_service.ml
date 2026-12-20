(* Mini service wiring logic mirroring opencode's mini frontend
   transport layer. See docs/MINI.md. Original evidence (read as plain
   text only): packages/cli/src/mini.ts (runMini, resolveMiniTarget),
   packages/cli/src/session-target.ts (resolveSessionTarget),
   packages/tui/src/mini/runtime.queue.ts (prompt queue),
   permission.shared.ts / form.shared.ts (footer blockers),
   footer.command.tsx (agent/model/variant menus), footer.prompt.tsx
   (@ mention autocomplete), catalog.shared.ts, variant.shared.ts,
   session.shared.ts, session-data.ts and theme.ts (RunTheme mapping).
   Everything here is pure data/state so the terminal loop and the
   HTTP client can be wired on top without changing semantics. *)

let trim = String.trim
let lower = String.lowercase_ascii

let take_last limit list =
  let len = List.length list in
  if len <= limit then list
  else List.filteri (fun i _ -> i >= len - limit) list

(* ---------- session target (continue / session / fork) ---------- *)

(* Subset of SessionInfo the mini target resolution reads. *)
type session_info = {
  id : string;
  title : string option;
  directory : string;
  parent_id : string option;
  archived : bool;
  agent : string option;
  model : Model_ref.t option;
  time_updated : int64;
}

type target = {
  (* [Some id] resumes (or forks) that session; [None] creates a new
     session, reusing [create_id] when the user named one that does
     not exist yet (session-target.ts passes id to session.create). *)
  session_id : string option;
  create_id : string option;
  fork_from : string option;
  resume : bool;
  directory : string;
  model : Model_ref.t option;
  agent : string option;
  title : string option;
}

(* session-target.ts selectSession + resolveSessionTarget, with the
   mini prepare step (mini.ts prepareTarget): requested agent wins,
   model is requested ?? selected session model. *)
let resolve_target ~sessions ~directory ?(continue_ = false) ?session_id
    ?(fork = false) ?model ?agent () =
  let find id = List.find_opt (fun (s : session_info) -> s.id = id) sessions in
  let of_selected (selected : session_info) =
    {
      session_id = Some selected.id;
      create_id = None;
      fork_from = (if fork then Some selected.id else None);
      resume = true;
      directory = selected.directory;
      model = (match model with Some _ -> model | None -> selected.model);
      agent = (match agent with Some _ -> agent | None -> selected.agent);
      title = selected.title;
    }
  in
  let create ?create_id () =
    {
      session_id = None;
      create_id;
      fork_from = None;
      resume = false;
      directory;
      model;
      agent;
      title = None;
    }
  in
  match session_id with
  | Some id -> (
      match find id with
      | Some selected -> Ok (of_selected selected)
      | None ->
          (* Explicit id not found: fork is an input error
             ("Session not found", mini.ts MiniInputError), otherwise
             a fresh session is created under that id. *)
          if fork then Error "Session not found"
          else Ok (create ~create_id:id ()))
  | None ->
      if not continue_ then Ok (create ())
      else
        (* latestSession: root, unarchived, same directory, newest
           first (list order desc, page limit 50 server-side). *)
        let candidates =
          List.filter
            (fun (s : session_info) ->
              s.parent_id = None && not s.archived
              && s.directory = directory)
            sessions
        in
        let sorted =
          List.sort
            (fun a b -> Int64.compare b.time_updated a.time_updated)
            candidates
        in
        match sorted with
        | selected :: _ -> Ok (of_selected selected)
        | [] -> Ok (create ())

(* ---------- replay / resume data ---------- *)

type replay_data = {
  first : bool;
  entries : Mini.entry list;
  history : string list;
  model : Model_ref.t option;
  variant : string option;
}

(* session.shared.ts resolveCurrentSession + sessionHistory (limit
   200) and the mini replay rule: newest replay-limit messages into
   scrollback, prompt history ring always built from user messages. *)
let replay_data ~options session =
  let model =
    match session.Session.model with
    | Some ref ->
        Some
          (Model_ref.make ~provider_id:ref.Message.providerID
             ~model_id:ref.Message.id ?variant:ref.Message.variant ())
    | None -> None
  in
  {
    first = Session.count session = 0;
    entries = Mini.replay_entries options session;
    history = Mini.prompt_history_of_session session;
    model;
    variant =
      (match model with Some ref -> ref.Model_ref.variant | None -> None);
  }

(* ---------- queued prompts (runtime.queue.ts) ---------- *)

type delivery = Queue | Steer

let delivery_to_string = function Queue -> "queue" | Steer -> "steer"

type prompt = {
  text : string;
  shell : bool;
  has_file : bool;
  (* Prompt file attachments (RunPrompt parts file entries),
     carried through queue/admit so promotion sends them once. *)
  files : Tui_input.file_chip list;
  delivery : delivery option;
  skill_command : bool;
  (* Durable admission identity (runtime.queue Admit): the user
     message is created at admit time in the original, so a
     promoted prompt keeps its admitted id + time.created instead
     of being re-stamped at promotion. *)
  message_id : string option;
  admitted_at : int64 option;
}

let prompt ?(shell = false) ?has_file ?(files = []) ?delivery
    ?(skill_command = false) ?message_id ?admitted_at text =
  {
    text;
    shell;
    has_file = Option.value has_file ~default:(files <> []);
    files;
    delivery;
    skill_command;
    message_id;
    admitted_at;
  }

type queue_state = {
  active : prompt option;
  queued : prompt list; (* local FIFO, chronological *)
  closed : bool;
}

let empty_queue = { active = None; queued = []; closed = false }

type submit_decision =
  | Ignore (* closed, or empty without a file part *)
  | Close (* exit command *)
  | Admit of delivery (* durable server queue while a turn runs *)
  | Enqueue (* local FIFO *)

let is_local_command text =
  Mini.is_new_command text || Mini.is_compact_command text

(* runtime.queue.ts submit(): Enter admits with delivery=steer by
   default (leader+return queues); ordinary prompts during an
   ordinary active turn are admitted to the durable queue, unless
   they are shell/new/compact/skill or a local command is already
   queued ahead of them. *)
let submit_decision state prompt =
  if
    state.closed
    || (trim prompt.text = "" && (prompt.shell || not prompt.has_file))
  then Ignore
  else if (not prompt.shell) && Mini.is_exit_command prompt.text then Close
  else
    match state.active with
    | Some active
      when (not active.shell) && not prompt.shell
           && not prompt.skill_command
           && not (is_local_command prompt.text)
           && not
                (List.exists
                   (fun item ->
                     (not item.shell) && is_local_command item.text)
                   state.queued) ->
        Admit (Option.value prompt.delivery ~default:Steer)
    | _ -> Enqueue

let submit state prompt =
  match submit_decision state prompt with
  | Enqueue -> ({ state with queued = state.queued @ [ prompt ] }, Enqueue)
  | decision -> (state, decision)

(* Shell/new/compact/exit/settings cannot be queued behind a running
   turn (footer status wording from docs/MINI.md). *)
let can_queue prompt =
  (not prompt.shell)
  && not (is_local_command prompt.text)
  && not (Mini.is_exit_command prompt.text)
  && not (Mini.is_settings_command prompt.text)

let cannot_queue_status = "this prompt cannot be queued"

(* drain(): status emitted while a queued prompt starts. *)
let drain_status prompt =
  if (not prompt.shell) && Mini.is_new_command prompt.text then
    "starting new session"
  else if (not prompt.shell) && Mini.is_compact_command prompt.text then
    "compacting session"
  else "sending prompt"

let drain_next state =
  if state.closed then (state, None)
  else
    match state.queued with
    | [] -> (state, None)
    | next :: rest ->
        ( { state with queued = rest; active = Some next },
          Some (next, drain_status next) )

let finish_active state = { state with active = None }

(* close(): queue dropped; only a shell turn is aborted, an ordinary
   turn is detached (session.interrupt is not sent on exit). *)
let close_queue state =
  let abort_shell =
    match state.active with Some active -> active.shell | None -> false
  in
  ({ state with queued = []; closed = true }, abort_shell)

(* Durable queued prompts shown in the footer (footer.view.tsx):
   "N pending", steer/queue/cancel actions by message id. *)
type queued_prompt = {
  message_id : string;
  text : string;
  delivery : delivery;
  admitted_at : int64;
  files : Tui_input.file_chip list;
}

let pending_label queued =
  match queued with
  | [] -> None
  | _ -> Some (Printf.sprintf "%d pending" (List.length queued))

type queued_action = Steer_prompt | Queue_prompt | Cancel_prompt

let queued_action queued action message_id =
  match action with
  | Cancel_prompt ->
      List.filter (fun item -> item.message_id <> message_id) queued
  | Steer_prompt | Queue_prompt ->
      let delivery = if action = Steer_prompt then Steer else Queue in
      List.map
        (fun item ->
          if item.message_id = message_id then { item with delivery }
          else item)
        queued

let undo_queued_shell_status =
  "leave shell mode before undoing a queued prompt"

(* ---------- permission footer (permission.shared.ts) ---------- *)

type permission_stage = Permission | Always | Reject_stage

type permission_option = Once | Always_option | Reject_option | Confirm | Cancel

type permission_state = {
  request_id : string;
  session_id : string;
  stage : permission_stage;
  selected : permission_option;
  message : string;
  submitting : bool;
  can_always : bool;
}

let permission_create (request : Permission.request) =
  {
    request_id = request.id;
    session_id = request.session_id;
    stage = Permission;
    selected = Once;
    message = "";
    submitting = false;
    can_always =
      (match request.save with Some (_ :: _) -> true | _ -> false);
  }

let permission_options = function
  | Permission -> [ Once; Always_option; Reject_option ]
  | Always -> [ Confirm; Cancel ]
  | Reject_stage -> []

(* footer.permission.tsx: Always only when save is non-empty. *)
let permission_options_of_state state =
  match state.stage with
  | Permission ->
      Once
      :: ((if state.can_always then [ Always_option ] else [])
         @ [ Reject_option ])
  | Always -> [ Confirm; Cancel ]
  | Reject_stage -> []

(* util/permission.ts permissionOptionLabel *)
let permission_label = function
  | Once -> "Allow once"
  | Always_option -> "Always allow"
  | Reject_option -> "Reject"
  | Confirm -> "Confirm"
  | Cancel -> "Cancel"

(* util/permission.ts permissionAlwaysLines *)
let permission_always_lines ~action ~save =
  match save with
  | [ "*" ] ->
      [ Printf.sprintf "This will always allow %s for this project." action ]
  | _ ->
      "This will always allow the following patterns for this project."
      :: List.map (fun item -> "- " ^ item) save

let permission_shift state dir =
  let options = permission_options_of_state state in
  match options with
  | [] -> state
  | _ ->
      let rec index i = function
        | [] -> 0
        | option :: _ when option = state.selected -> i
        | _ :: rest -> index (i + 1) rest
      in
      let len = List.length options in
      let next = List.nth options ((index 0 options + dir + len) mod len) in
      { state with selected = next }

type permission_reply = {
  session_id : string;
  request_id : string;
  decision : Permission.reply;
  message : string option;
}

let make_reply (state : permission_state) decision message =
  {
    session_id = state.session_id;
    request_id = state.request_id;
    decision;
    message =
      (match message with
       | Some text when trim text <> "" -> Some (trim text)
       | _ -> None);
  }

(* permissionRun: always/reject first move to their confirm stages. *)
let permission_run state option =
  if state.submitting then (state, None)
  else
    match state.stage with
    | Permission -> (
        match option with
        | Always_option ->
            ({ state with stage = Always; selected = Confirm }, None)
        | Reject_option ->
            ({ state with stage = Reject_stage; selected = Reject_option }, None)
        | _ -> (state, Some (make_reply state Permission.Once None)))
    | Always -> (
        match option with
        | Cancel ->
            ({ state with stage = Permission; selected = Always_option }, None)
        | _ -> (state, Some (make_reply state Permission.Always None)))
    | Reject_stage -> (state, None)

let permission_reject state =
  if state.submitting then None
  else Some (make_reply state Permission.Reject (Some state.message))

let permission_cancel state =
  { state with stage = Permission; selected = Reject_option }

let permission_escape state =
  match state.stage with
  | Always -> { state with stage = Permission; selected = Always_option }
  | _ -> { state with stage = Reject_stage; selected = Reject_option }

(* ---------- form footer (form.shared.ts + util/form.ts) ---------- *)

type form_value =
  | Str of string
  | Num of float
  | Bool of bool
  | Str_list of string list

type form_field_type =
  | F_string
  | F_number
  | F_integer
  | F_boolean
  | F_multiselect
  | F_external
  | F_unknown of string

type form_option = { value : string; label : string; description : string option }

type form_field = {
  key : string;
  title : string option;
  field_type : form_field_type;
  required : bool;
  default : form_value option;
  options : form_option list option;
  custom : bool;
  placeholder : string option;
  min_length : int option;
  max_length : int option;
  pattern : string option;
  url : string option;
  conditional : bool;
}

let form_field ?title ?(required = false) ?default ?options ?(custom = false)
    ?placeholder ?min_length ?max_length ?pattern ?url ?(conditional = false)
    ~key field_type =
  {
    key;
    title;
    field_type;
    required;
    default;
    options;
    custom;
    placeholder;
    min_length;
    max_length;
    pattern;
    url;
    conditional;
  }

type form = { id : string; session_id : string; fields : form_field list }

let form_label field =
  match field.title with
  | Some title -> title
  | None -> (
      match (field.field_type, field.url) with
      | F_external, Some url -> url
      | _ -> field.key)

let form_textual = function
  | None -> false
  | Some field -> (
      match field.field_type with
      | F_number | F_integer -> true
      | F_string -> field.options = None
      | _ -> false)

let form_custom = function
  | None -> false
  | Some field -> (
      match field.field_type with
      | F_string when field.options <> None -> field.custom
      | F_multiselect -> field.custom
      | _ -> false)

type form_row = { value : form_value; label : string; description : string option }

let form_rows = function
  | None -> []
  | Some field -> (
      match field.field_type with
      | F_boolean ->
          [
            { value = Bool true; label = "Yes"; description = None };
            { value = Bool false; label = "No"; description = None };
          ]
      | F_string | F_multiselect -> (
          match field.options with
          | None -> []
          | Some options ->
              List.map
                (fun (option : form_option) ->
                  {
                    value = Str option.value;
                    label = option.label;
                    description = option.description;
                  })
                options)
      | _ -> [])

let form_selected field value =
  match (field, value) with
  | None, _ | _, None | _, Some (Str_list _) -> 0
  | Some field, Some value ->
      let rows = form_rows (Some field) in
      let rec find i = function
        | [] -> None
        | row :: _ when row.value = value -> Some i
        | _ :: rest -> find (i + 1) rest
      in
      (match find 0 rows with
       | Some index -> index
       | None -> (
           match value with
           | Str _ when form_custom (Some field) -> List.length rows
           | _ -> 0))

type form_state = {
  form_id : string;
  field : int;
  answers : (string * form_value) list;
  custom_text : (string * string) list;
  selected : int;
  editing : bool;
  external_ready : string list;
  submitting : bool;
  error : string;
}

let assoc_set key value list =
  (key, value) :: List.filter (fun (k, _) -> k <> key) list

let form_create (form : form) =
  let answers =
    List.filter_map
      (fun field ->
        match field.default with
        | Some value -> Some (field.key, value)
        | None -> None)
      form.fields
  in
  let custom_text =
    List.filter_map
      (fun field ->
        match (field.field_type, field.options, field.custom, field.default) with
        | F_string, Some options, true, Some (Str value)
          when not (List.exists (fun (o : form_option) -> o.value = value) options) ->
            Some (field.key, value)
        | _ -> None)
      form.fields
  in
  let first = match form.fields with field :: _ -> Some field | [] -> None in
  {
    form_id = form.id;
    field = 0;
    answers;
    custom_text;
    selected =
      form_selected first
        (match first with
         | Some field -> List.assoc_opt field.key answers
         | None -> None);
    editing = form_textual first;
    external_ready = [];
    submitting = false;
    error = "";
  }

let form_sync state form =
  if state.form_id = form.id then state else form_create form

(* formUnsupported: exact mini wording. *)
let form_unsupported (form : form) =
  if form.fields = [] then Some "This form has no supported fields."
  else
    List.find_map
      (fun field ->
        if field.conditional then
          Some "Conditional forms are not supported in Mini yet."
        else if field.field_type = F_string && field.pattern <> None then
          Some "Pattern-constrained forms are not supported in Mini yet."
        else
          match field.field_type with
          | F_unknown name ->
              Some (Printf.sprintf "Field type %s is not supported in Mini yet." name)
          | _ -> None)
      form.fields

let form_current form state =
  if state.field < 0 then None else List.nth_opt form.fields state.field
let form_confirm form state = state.field >= List.length form.fields

let form_single form =
  match form.fields with
  | [ field ] -> (
      match field.field_type with
      | F_boolean | F_number | F_integer | F_external | F_string -> true
      | _ -> false)
  | _ -> false

let form_placeholder = function
  | Some field when field.field_type = F_string ->
      Option.value field.placeholder ~default:"Type your answer"
  | _ -> "Enter a number"

let form_move state form dir =
  let field = form_current form state in
  let total =
    List.length (form_rows field) + if form_custom field then 1 else 0
  in
  if total = 0 then state
  else
    {
      state with
      selected = ((state.selected + dir) mod total + total) mod total;
      error = "";
    }

let form_set_field state form index =
  let bounded = max 0 (min (List.length form.fields) index) in
  let field = List.nth_opt form.fields bounded in
  {
    state with
    field = bounded;
    selected =
      form_selected field
        (match field with
         | Some field -> List.assoc_opt field.key state.answers
         | None -> None);
    editing = form_textual field;
    error = "";
  }

let toggle_multiselect current value =
  let values = match current with Some (Str_list values) -> values | _ -> [] in
  if List.mem value values then List.filter (fun v -> v <> value) values
  else values @ [ value ]

let form_pick state form =
  match form_current form state with
  | None -> state
  | Some field
    when field.field_type = F_external || form_textual (Some field) ->
      state
  | Some field ->
      let rows = form_rows (Some field) in
      if state.selected = List.length rows && form_custom (Some field) then
        { state with editing = true; error = "" }
      else
        (match
           (if state.selected < 0 then None
            else List.nth_opt rows state.selected)
         with
         | None -> state
         | Some row -> (
             match field.field_type with
             | F_multiselect ->
                 let value =
                   match row.value with Str value -> value | _ -> ""
                 in
                 {
                   state with
                   answers =
                     assoc_set field.key
                       (Str_list
                          (toggle_multiselect
                             (List.assoc_opt field.key state.answers)
                             value))
                       state.answers;
                   error = "";
                 }
             | _ ->
                 let next =
                   {
                     state with
                     answers = assoc_set field.key row.value state.answers;
                     error = "";
                   }
                 in
                 form_set_field next form
                   (if form_single form then state.field else state.field + 1)))

(* util/form.ts formValidateValue (string/required core; numeric and
   format checks join with the form schema segment). *)
let form_validate_value field value =
  match value with
  | None -> if field.required then Some "Answer required" else None
  | Some value ->
      if
        field.required
        && (value = Str "" || value = Str_list [])
      then
        Some
          (if field.field_type = F_multiselect then
             "Select at least one option"
           else "Answer required")
      else
        (match (field.field_type, value) with
         | F_string, Str text ->
             if
               match field.min_length with
               | Some min -> String.length text < min
               | None -> false
             then
               Some
                 (Printf.sprintf "Must be at least %d characters"
                    (Option.get field.min_length))
             else if
               match field.max_length with
               | Some max -> String.length text > max
               | None -> false
             then
               Some
                 (Printf.sprintf "Must be at most %d characters"
                    (Option.get field.max_length))
             else if
               match field.options with
               | Some options when not field.custom ->
                   not (List.exists (fun (o : form_option) -> o.value = text) options)
               | _ -> false
             then Some "Select an available option"
             else None
         | F_string, _ -> Some "Expected text"
         | F_integer, Num number when Float.trunc number <> number ->
             Some "Expected an integer"
         | (F_number | F_integer), Num _ -> None
         | (F_number | F_integer), _ -> Some "Expected a number"
         | _ -> None)

let form_validate form state =
  match form_unsupported form with
  | Some _ as unsupported -> unsupported
  | None ->
      List.find_map
        (fun field ->
          if field.field_type = F_external then
            if List.assoc_opt field.key state.answers = Some (Bool true) then
              None
            else Some ("Acknowledge " ^ form_label field)
          else
            match
              form_validate_value field (List.assoc_opt field.key state.answers)
            with
            | Some invalid -> Some (form_label field ^ ": " ^ invalid)
            | None -> None)
        form.fields

let form_answer form state =
  if form_validate form state <> None then None
  else
    Some
      (List.filter_map
         (fun field ->
           match List.assoc_opt field.key state.answers with
           | Some value -> Some (field.key, value)
           | None -> None)
         form.fields)

type form_reply = {
  session_id : string;
  form_id : string;
  answer : (string * form_value) list;
}

let form_reply form state =
  match form_answer form state with
  | None -> None
  | Some answer ->
      Some { session_id = form.session_id; form_id = form.id; answer }

let form_commit_input state form text =
  match form_current form state with
  | None -> state
  | Some field
    when field.field_type = F_external || field.field_type = F_boolean ->
      state
  | Some field ->
      let input = trim text in
      if field.field_type = F_multiselect then
        let values =
          if input = "" then
            match List.assoc_opt field.key state.answers with
            | Some (Str_list values) -> values
            | _ -> []
          else
            toggle_multiselect (List.assoc_opt field.key state.answers) input
        in
        (match form_validate_value field (Some (Str_list values)) with
         | Some invalid -> { state with error = invalid; submitting = false }
         | None ->
             {
               state with
               answers = assoc_set field.key (Str_list values) state.answers;
               custom_text = assoc_set field.key input state.custom_text;
               editing = false;
               error = "";
             })
      else
        let value =
          if input = "" then None
          else
            match field.field_type with
            | F_number | F_integer ->
                Option.map (fun n -> Num n) (float_of_string_opt input)
            | _ -> Some (Str input)
        in
        (match form_validate_value field value with
         | Some invalid -> { state with error = invalid; submitting = false }
         | None ->
             {
               state with
               answers =
                 (match value with
                  | Some value -> assoc_set field.key value state.answers
                  | None ->
                      List.filter (fun (k, _) -> k <> field.key) state.answers);
               custom_text = assoc_set field.key input state.custom_text;
               editing = false;
               error = "";
             })

let form_acknowledge state form =
  match form_current form state with
  | Some field
    when field.field_type = F_external
         && List.mem field.key state.external_ready ->
      let next =
        {
          state with
          answers = assoc_set field.key (Bool true) state.answers;
          error = "";
        }
      in
      form_set_field next form
        (if form_single form then state.field else state.field + 1)
  | _ -> state

(* session-data.ts pickBlockerView / blockerStatus: permission wins
   over form, both replace the prompt footer. *)
type footer_view =
  | Prompt_view
  | Permission_view of permission_state
  | Form_view of form_state

let pick_blocker_view ?permission ?form () =
  match (permission, form) with
  | Some state, _ -> Permission_view state
  | None, Some state -> Form_view state
  | None, None -> Prompt_view

let blocker_status = function
  | Permission_view _ -> "awaiting permission"
  | Form_view _ -> "awaiting form"
  | Prompt_view -> ""

(* ---------- model / agent / variant menus ---------- *)

type menu_item = {
  display : string;
  description : string option;
  category : string;
  footer : string option;
  current : bool;
  keywords : string;
  value : string;
}

let menu_item ?description ?(category = "") ?footer ?(current = false)
    ?(keywords = "") ~display ~value () =
  { display; description; category; footer; current; keywords; value }

(* footer.command.tsx RunAgentSelectBody: primary/all, not hidden,
   display is the agent id, current footer. *)
let agent_menu ~current agents =
  List.filter_map
    (fun (agent : Agent.info) ->
      if agent.mode = Agent.Subagent || agent.hidden then None
      else
        Some
          (menu_item ~display:agent.id ~value:agent.id
             ?description:agent.description
             ?footer:(if current = Some agent.id then Some "current" else None)
             ~current:(current = Some agent.id)
             ~keywords:
               (agent.id ^ " " ^ agent.name ^ " "
               ^ Option.value agent.description ~default:"")
             ()))
    agents

type catalog_model = {
  id : string;
  name : string;
  cost_input : float option;
  status : string;
  variants : string list;
}

type catalog_provider = {
  id : string;
  name : string;
  models : catalog_model list;
}

(* catalog.shared.ts runProviders grouping is the caller's job; the
   menu (RunModelSelectBody) drops deprecated models, sorts the
   opencode provider first then provider name then model display,
   footer is current / Free (opencode zero-cost) / model id. *)
let model_menu ~current providers =
  let entries =
    List.concat_map
      (fun (provider : catalog_provider) ->
        List.filter_map
          (fun (model : catalog_model) ->
            if model.status = "deprecated" then None
            else
              let is_current =
                match current with
                | Some (ref : Model_ref.t) ->
                    ref.provider_id = provider.id && ref.model_id = model.id
                | None -> false
              in
              let footer =
                if is_current then Some "current"
                else if model.cost_input = Some 0. && provider.id = "opencode"
                then Some "Free"
                else if model.name <> model.id then Some model.id
                else None
              in
              Some
                ( provider,
                  menu_item ~display:model.name
                    ~value:(provider.id ^ "/" ^ model.id)
                    ~category:provider.name ?footer ~current:is_current
                    ~keywords:
                      (provider.id ^ " " ^ provider.name ^ " " ^ model.id
                     ^ " " ^ model.name ^ " "
                      ^ Option.value footer ~default:"")
                    () ))
          provider.models)
      providers
  in
  List.sort
    (fun ((a : catalog_provider), (x : menu_item))
         ((b : catalog_provider), (y : menu_item)) ->
      let rank (p : catalog_provider) = if p.id = "opencode" then 0 else 1 in
      match compare (rank a) (rank b) with
      | 0 -> (
          match String.compare a.name b.name with
          | 0 -> String.compare x.display y.display
          | other -> other)
      | other -> other)
    entries
  |> List.map snd

let model_menu_empty ~loaded =
  if loaded then "No results found" else "Models loading"

(* RunVariantSelectBody: Default row first, then named variants. *)
let variant_menu ~current variants =
  menu_item ~display:"Default" ~value:""
    ?footer:(if current = None then Some "current" else None)
    ~current:(current = None) ~keywords:"default" ()
  :: List.map
       (fun variant ->
         menu_item ~display:variant ~value:variant
           ?footer:(if current = Some variant then Some "current" else None)
           ~current:(current = Some variant) ~keywords:variant ())
       variants

(* model-preference.ts normalize/cycle + variant.shared.ts resolve:
   CLI flag wins; session then saved, dropped when not offered. *)
let normalize_variant = function Some "default" -> None | other -> other

let cycle_variant current variants =
  let named = List.filter (fun variant -> variant <> "default") variants in
  match named with
  | [] -> None
  | first :: _ -> (
      match normalize_variant current with
      | None -> Some first
      | Some value ->
          let rec next = function
            | [] -> None
            | [ last ] when last = value -> None
            | item :: (following :: _ as rest) ->
                if item = value then Some following else next rest
            | _ -> None
          in
          next named)

let resolve_variant ~input ~session ~saved ~variants =
  match input with
  | Some _ -> normalize_variant input
  | None ->
      let fit value =
        match normalize_variant value with
        | Some value when variants = [] || List.mem value variants ->
            Some value
        | _ -> None
      in
      (match fit session with Some _ as found -> found | None -> fit saved)

(* variant.shared.ts formatModelLabel: "model · provider · variant",
   names fall back to ids. *)
let format_model_label ~providers (ref : Model_ref.t) variant =
  let provider =
    List.find_opt (fun (p : catalog_provider) -> p.id = ref.provider_id) providers
  in
  let provider_name =
    match provider with Some p -> p.name | None -> ref.provider_id
  in
  let model_name =
    match provider with
    | Some p -> (
        match List.find_opt (fun (m : catalog_model) -> m.id = ref.model_id) p.models with
        | Some model -> model.name
        | None -> ref.model_id)
    | None -> ref.model_id
  in
  model_name ^ " · " ^ provider_name
  ^ match variant with Some variant -> " · " ^ variant | None -> ""

(* footer.menu.tsx menu state: 8 rows, selection clamps (no wrap). *)
let footer_menu_rows = 8
let footer_compact_width = 40

type menu_state = { selected : int; offset : int; limit : int }

let menu_create ?(limit = footer_menu_rows) () =
  { selected = 0; offset = 0; limit = max 1 limit }

let menu_reconcile state count =
  let selected =
    if count <= 0 then 0 else max 0 (min (count - 1) state.selected)
  in
  let offset =
    if selected < state.offset then selected
    else if selected >= state.offset + state.limit then
      selected - state.limit + 1
    else state.offset
  in
  { state with selected; offset = max 0 offset }

let menu_move state count dir =
  if count <= 0 then menu_reconcile state count
  else
    menu_reconcile
      { state with selected = max 0 (min (count - 1) (state.selected + dir)) }
      count

let menu_visible state items =
  items
  |> List.filteri (fun i _ -> i >= state.offset && i < state.offset + state.limit)

(* ---------- @file completion (footer.prompt.tsx) ---------- *)

(* prompt/display.ts mentionTriggerIndex: last @ before the cursor,
   preceded by start/whitespace, query contains no whitespace. *)
let mention_query text cursor =
  let before = String.sub text 0 (min cursor (String.length text)) in
  let rec last_at i =
    if i < 0 then None
    else if before.[i] = '@' then Some i
    else last_at (i - 1)
  in
  match last_at (String.length before - 1) with
  | None -> None
  | Some index ->
      let query = String.sub before index (String.length before - index) in
      let preceded =
        index = 0
        || (let c = before.[index - 1] in
            c = ' ' || c = '\t' || c = '\n' || c = '\r')
      in
      let has_space =
        String.exists
          (fun c -> c = ' ' || c = '\t' || c = '\n' || c = '\r')
          query
      in
      if preceded && not has_space then
        Some (index, String.sub query 1 (String.length query - 1))
      else None

type mention_kind = Mention_agent | Mention_file | Mention_reference

type mention_candidate = {
  kind : mention_kind;
  display : string;
  value : string;
  description : string option;
  directory : bool;
  mime : string option;
}

(* Agents: not hidden, mode is not primary (subagents are mentionable);
   display "@name", value is the agent id. *)
let agent_mentions agents =
  List.filter_map
    (fun (agent : Agent.info) ->
      if agent.hidden || agent.mode = Agent.Primary then None
      else
        Some
          {
            kind = Mention_agent;
            display = "@" ^ agent.name;
            value = agent.id;
            description = agent.description;
            directory = false;
            mime = None;
          })
    agents

(* Files come from findFiles(query) server-side; a trailing slash is
   a directory (mime application/x-directory, else text/plain). *)
let file_mentions files =
  List.map
    (fun path ->
      let directory =
        String.length path > 0 && path.[String.length path - 1] = '/'
      in
      {
        kind = Mention_file;
        display = "@" ^ path;
        value = path;
        description = None;
        directory;
        mime =
          Some (if directory then "application/x-directory" else "text/plain");
      })
    files

type reference = { name : string; description : string option; source : string }

let reference_mentions references =
  List.map
    (fun (reference : reference) ->
      {
        kind = Mention_reference;
        display = "@" ^ reference.name;
        value = reference.name;
        description =
          Some (Option.value reference.description ~default:reference.source);
        directory = true;
        mime = Some "application/x-directory";
      })
    references

(* mentionOptions order is agents, files, references. With a query,
   agents/references are fuzzy-filtered while files are already the
   findFiles result for that query and stay unfiltered. *)
let fuzzy_match query text = Option.is_some (Fuzzy.single_score query text)

(* mini/footer.prompt.tsx: agents and references each fuzzysort.go
   over value/display/description, files stay in findFiles order. *)
let fuzzy_rank query items =
  let arr = Array.of_list items in
  Fuzzy.go
    ~keys:(fun item -> [ Some item.value; Some item.display; item.description ])
    ~score_fn:(fun _scores combined _index -> combined)
    query items
  |> List.map (fun i -> arr.(i))

let mention_candidates ~query ~agents ~files ~references =
  let agent_items = agent_mentions agents in
  let file_items = file_mentions files in
  let reference_items = reference_mentions references in
  if query = "" then agent_items @ file_items @ reference_items
  else
    fuzzy_rank query agent_items @ file_items
    @ fuzzy_rank query reference_items

(* Selecting a candidate replaces the @query span with @value. *)
let apply_mention text cursor candidate =
  match mention_query text cursor with
  | None -> (text, cursor)
  | Some (index, _) ->
      let inserted = "@" ^ candidate.value in
      let after =
        String.sub text cursor (String.length text - cursor)
      in
      ( String.sub text 0 index ^ inserted ^ after,
        index + String.length inserted )

(* ---------- theme application (mini/theme.ts map) ---------- *)

type mini_theme = {
  background : Tui_theme.color;
  (* footer *)
  action_secondary_text : Tui_theme.color;
  action_focused_bg : Tui_theme.color;
  action_focused_text : Tui_theme.color;
  formfield_text : Tui_theme.color;
  formfield_focused_bg : Tui_theme.color;
  formfield_focused_text : Tui_theme.color;
  selection : Tui_theme.color;
  running : Tui_theme.color;
  question : Tui_theme.color;
  permission_color : Tui_theme.color;
  success : Tui_theme.color;
  link : Tui_theme.color;
  categorical : Tui_theme.color list;
  warning : Tui_theme.color;
  error_color : Tui_theme.color;
  muted : Tui_theme.color;
  text : Tui_theme.color;
  shade : Tui_theme.color;
  surface : Tui_theme.color;
  pane : Tui_theme.color;
  border : Tui_theme.color;
  line : Tui_theme.color;
  (* scrollback entries *)
  entry_system : Tui_theme.color;
  entry_user : Tui_theme.color;
  entry_assistant : Tui_theme.color;
  entry_reasoning : Tui_theme.color;
  entry_tool : Tui_theme.color;
  entry_error : Tui_theme.color;
  (* splash *)
  splash_left : Tui_theme.color;
  splash_right : Tui_theme.color;
  splash_left_shadow : Tui_theme.color;
}

(* theme.ts map(): footer/entry/splash tones from resolved tokens.
   Scrollback colors are quantized to the terminal palette in the
   original; here the exact token colors are kept and quantization
   stays a terminal-layer concern. *)
let theme_of_tui (theme : Tui_theme.t) =
  let focused stateful = Tui_theme.stateful_get stateful Tui_theme.Focused in
  let base stateful = Tui_theme.stateful_get stateful Tui_theme.Base in
  let categorical =
    List.fold_left
      (fun acc scale ->
        let color = Tui_theme.hue_get scale 400 in
        if List.mem color acc then acc else acc @ [ color ])
      [] theme.categorical
  in
  {
    background = theme.background_base;
    action_secondary_text = base theme.text_action_secondary;
    action_focused_bg = focused theme.background_action_primary;
    action_focused_text = focused theme.text_action_primary;
    formfield_text = base theme.text_formfield;
    formfield_focused_bg = focused theme.background_formfield;
    formfield_focused_text = focused theme.text_formfield;
    selection = theme.text_selection;
    running = Tui_theme.hue_get theme.hue.interactive 400;
    question = Tui_theme.hue_get theme.hue.accent 400;
    permission_color = Tui_theme.hue_get theme.hue.accent 400;
    success = theme.text_feedback_success.base;
    link = theme.markdown.link;
    categorical;
    warning = theme.text_feedback_warning.base;
    error_color = theme.text_feedback_error.base;
    muted = theme.text_muted;
    text = theme.text_base;
    shade = theme.background_raised_base;
    surface = theme.background_raised_base;
    pane = theme.background_raised_high;
    border = theme.border_base;
    line = theme.background_raised_high;
    entry_system = theme.text_muted;
    entry_user = theme.text_base;
    entry_assistant = theme.markdown.text;
    entry_reasoning = theme.text_muted;
    entry_tool = theme.text_muted;
    entry_error = theme.text_feedback_error.base;
    splash_left = theme.text_muted;
    splash_right = theme.text_base;
    splash_left_shadow = theme.background_raised_base;
  }

(* theme.ts monoTheme: foreground/background only. *)
let mono_theme mode =
  let foreground, background =
    match mode with
    | Tui_theme.Light -> (Tui_theme.rgb 0 0 0, Tui_theme.rgb 255 255 255)
    | Tui_theme.Dark -> (Tui_theme.rgb 255 255 255, Tui_theme.rgb 0 0 0)
  in
  {
    background;
    action_secondary_text = foreground;
    action_focused_bg = background;
    action_focused_text = foreground;
    formfield_text = foreground;
    formfield_focused_bg = background;
    formfield_focused_text = foreground;
    selection = foreground;
    running = foreground;
    question = foreground;
    permission_color = foreground;
    success = foreground;
    link = foreground;
    categorical = [ foreground ];
    warning = foreground;
    error_color = foreground;
    muted = foreground;
    text = foreground;
    shade = background;
    surface = background;
    pane = background;
    border = foreground;
    line = background;
    entry_system = foreground;
    entry_user = foreground;
    entry_assistant = foreground;
    entry_reasoning = foreground;
    entry_tool = foreground;
    entry_error = foreground;
    splash_left = foreground;
    splash_right = foreground;
    splash_left_shadow = background;
  }

let default_theme = theme_of_tui Tui_theme.default

let entry_color theme = function
  | Mini.User -> theme.entry_user
  | Mini.Assistant -> theme.entry_assistant
  | Mini.Reasoning -> theme.entry_reasoning
  | Mini.Tool -> theme.entry_tool
  | Mini.System | Mini.Summary -> theme.entry_system
  | Mini.Error_entry -> theme.entry_error

(* Color application helpers over the plain-text mini rendering:
   entry lines in their tone, menu rows with the focused action
   colors (footer.menu.tsx), statusline muted with the running /
   permission / error accents. [enabled:false] returns plain text. *)
let paint_entry ?(enabled = true) theme (entry : Mini.entry) line =
  Tui_theme.style ~enabled ~fg:(entry_color theme entry.kind) line

let paint_menu_item ?(enabled = true) theme ~selected line =
  if selected then
    Tui_theme.style ~enabled ~fg:theme.action_focused_text
      ~bg:theme.action_focused_bg ~bold:true line
  else Tui_theme.style ~enabled ~fg:theme.formfield_text line

let paint_status ?(enabled = true) theme view line =
  let fg =
    match view with
    | Permission_view _ -> theme.permission_color
    | Form_view _ -> theme.question
    | Prompt_view -> theme.muted
  in
  Tui_theme.style ~enabled ~fg line

let paint_prompt_rail ?(enabled = true) theme rail =
  Tui_theme.style ~enabled ~fg:theme.border rail
