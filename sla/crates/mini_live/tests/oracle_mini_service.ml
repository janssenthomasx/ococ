(* Mini_service host face: queue/permission/form sections copied
   verbatim from lib/mini_service.ml (lines 143-858). *)
let trim = String.trim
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
*)
