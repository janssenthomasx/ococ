(* Mini live turn wiring: submit -> queue decision -> streaming
   Turn.event fold -> scrollback entries, with the permission/form
   blocker footer and the durable pending queue in the statusline.
   Interface semantics are 1:1 opencode: layout, placeholder,
   statusline and keybindings stay in lib/mini.ml; queue, blocker
   and menu state machines are Mini_service's (runtime.queue.ts,
   permission.shared.ts, form.shared.ts, session-data.ts
   pickBlockerView). This module is the transport-independent core:
   the caller injects a [transport] emitting provider-neutral
   [Turn.event]s (mock in tests; [transport_of_runner] adapts
   Runner_routing.stream, which resolves catalog/auth, routes the
   package protocol and streams through Provider_transport) and an
   [ask] for permission requests raised while a turn runs. The footer is put up before [ask] is
   consulted, exactly as the original replaces the prompt footer
   with the blocker view. *)

type request = {
  session_id : string;
  (* The live session the prompt was admitted to. Transports must
     run against this object, never a startup-captured session:
     after /new the captured object is the old conversation. *)
  session : Session.t;
  prompt : string;
  files : Tui_input.file_chip list;
  shell : bool;
  agent : string;
  model : Message.model_ref;
  delivery : Mini_service.delivery;
}

type ask = Permission.request -> Permission.reply * string option

type transport =
  request -> (Turn.event -> unit) -> ask -> (unit, string) result

(* As Tui_live: the structured SessionError beside the bare
   transport message, for the settled assistant message. *)
let structured_error : Message.error option ref = ref None

let set_structured_error error = structured_error := error

let take_structured_error message =
  let error = !structured_error in
  structured_error := None;
  match error with
  | Some error when error.Message.message = message -> Some error
  | _ -> None

type state = {
  mini : Mini.state;
  queue : Mini_service.queue_state;
  (* Durable admitted prompts (runtime.queue Admit): shown in the
     footer as "N pending" until promoted after the active turn. *)
  pending : Mini_service.queued_prompt list;
  turn : Turn.state option;
  permission : (Permission.request * Mini_service.permission_state) option;
  form : (Mini_service.form * Mini_service.form_state) option;
  (* Form_present view installed by the async engine's presenter
     (question/form footer); permission still wins over it. *)
  form_view : Form_present.view option;
  leader : bool; (* ctrl+x pressed: next Enter queues *)
  frame : int;
  started_at : float option;
  last_error : string option;
  next_id : int;
}

type action =
  | Continue
  | Exit
  | Submit of string
  | Shell_submit of string
  | New_session
  | Compact
  | Settings
  | Editor
  | Interrupt
  | Clear_screen
  | Command_palette
  | Agent_cycle
  | Variant_cycle
  | Status of string
  | Queued of Mini_service.delivery
  | Enqueued
  | Permission_reply of Mini_service.permission_reply
  | Form_reply of Mini_service.form_reply
  | Form_outcome of Form_present.outcome
  | Form_cancelled

let create ?options session =
  {
    mini = Mini.create ?options session;
    queue = Mini_service.empty_queue;
    pending = [];
    turn = None;
    permission = None;
    form = None;
    form_view = None;
    leader = false;
    frame = 0;
    started_at = None;
    last_error = None;
    next_id = 1;
  }

let of_mini mini =
  {
    mini;
    queue = Mini_service.empty_queue;
    pending = [];
    turn = None;
    permission = None;
    form = None;
    form_view = None;
    leader = false;
    frame = 0;
    started_at = None;
    last_error = None;
    next_id = 1;
  }

let is_running state = state.mini.Mini.phase = Mini.Running
let pending_count state = List.length state.pending

(* footer three-way: prompt | permission | form, permission
   first (session-data.ts pickBlockerView). *)
type blocker = Prompt_blocker | Permission_blocker | Form_blocker

let footer_view state =
  if state.permission <> None then Permission_blocker
  else if state.form <> None || state.form_view <> None then Form_blocker
  else Prompt_blocker

let awaiting_blocker state = footer_view state <> Prompt_blocker

let model_ref state =
  {
    Message.id = state.mini.Mini.model;
    providerID = state.mini.Mini.provider;
    variant = state.mini.Mini.variant;
  }

let request_of_prompt state (prompt : Mini_service.prompt) =
  {
    session_id = Session.id state.mini.Mini.session;
    session = state.mini.Mini.session;
    prompt = prompt.text;
    files = prompt.files;
    shell = prompt.shell;
    agent = state.mini.Mini.agent;
    model = model_ref state;
    delivery = Option.value prompt.delivery ~default:Mini_service.Steer;
  }

(* --- live scrollback entries from the in-progress turn --- *)

let tool_entry_text name state =
  match state with
  | Message.Streaming _ -> name
  | Message.Running _ -> name
  | Message.Completed { content; _ } ->
      let text =
        content
        |> List.filter_map (function
             | Message.ToolText { text } -> Some text
             | Message.ToolFile { name; uri; _ } ->
                 Some (Option.value name ~default:uri))
        |> String.concat "\n"
      in
      if String.trim text = "" then name else name ^ "\n" ^ text
  | Message.Error { error; _ } -> name ^ ": " ^ error.Message.message

let entries_of_content options content =
  let has_tools =
    List.exists (function Message.Tool _ -> true | _ -> false) content
  in
  content
  |> List.filter_map (function
       | Message.Text { text; _ } ->
           if text = "" || (has_tools && not options.Mini.tools_show) then None
           else Some { Mini.kind = Mini.Assistant; text }
       | Message.Reasoning { text; _ } ->
           if String.trim text = "" || not options.Mini.thinking_show then None
           else
             Some
               {
                 Mini.kind = Mini.Reasoning;
                 text =
                   (if
                      String.length text >= 9
                      && String.sub text 0 9 = "Thinking:"
                    then text
                    else "Thinking: " ^ text);
               }
       | Message.Tool { name; state; _ } ->
           if options.Mini.tools_show then
             Some { Mini.kind = Mini.Tool; text = tool_entry_text name state }
           else None
       | Message.Compaction_part _ -> None)

let live_entries state =
  match state.turn with
  | None -> []
  | Some turn -> entries_of_content state.mini.Mini.options (Turn.content turn)

let live_message state =
  match state.turn with
  | None -> None
  | Some turn ->
      Some
        (Message.assistant ~agent:state.mini.Mini.agent
           ~model:(model_ref state)
           ~time_completed:(Message.now_ms ()) (Turn.content turn))

(* --- turn lifecycle --- *)

(* Start [prompt] as the active turn: the user entry lands in
   scrollback and in the session exactly once (Mini.submit), the
   footer status becomes the drain status, phase flips to Running. *)
let begin_prompt ?(now = Unix.gettimeofday ()) state
    (prompt : Mini_service.prompt) =
  let mini =
    {
      state.mini with
      Mini.input = prompt.text;
      attachments = prompt.files;
      cursor = List.length (Mini.codepoints prompt.text);
      mode = (if prompt.shell then Mini.Shell else Mini.Normal);
    }
  in
  let mini, _ =
    Mini.submit ?message_id:prompt.Mini_service.message_id
      ?admitted_at:prompt.Mini_service.admitted_at mini
  in
  let mini =
    {
      mini with
      Mini.phase = Mini.Running;
      status = Mini_service.drain_status prompt;
      notice = "";
      interrupt_armed = false;
    }
  in
  {
    state with
    mini;
    queue = { state.queue with active = Some prompt };
    turn = Some (Turn.empty ());
    frame = 0;
    started_at = Some now;
    last_error = None;
  }

let on_turn_event state event =
  (match state.turn with
   | None -> ()
   | Some turn -> ignore (Turn.reduce turn event));
  state

let format_duration seconds =
  if seconds < 1. then Printf.sprintf "%dms" (int_of_float (seconds *. 1000.))
  else if seconds < 60. then Printf.sprintf "%.1fs" seconds
  else
    Printf.sprintf "%dm%02ds" (int_of_float (seconds /. 60.))
      (int_of_float seconds mod 60)

(* turn_summary (default show): "agent \xc2\xb7 model \xc2\xb7 duration"
   appended after a model turn settles; shell turns never get one. *)
let turn_summary_entry state ~now =
  let shell =
    match state.queue.active with
    | Some prompt -> prompt.Mini_service.shell
    | None -> false
  in
  if shell || not state.mini.Mini.options.Mini.turn_summary_show then []
  else
    let separator =
      if state.mini.Mini.options.Mini.mono then " - " else " \xc2\xb7 "
    in
    let duration =
      match state.started_at with
      | Some started -> format_duration (max 0. (now -. started))
      | None -> format_duration 0.
    in
    let parts =
      [ Mini.display_label state.mini.Mini.agent ]
      @ (if state.mini.Mini.model = "" then []
         else [ Mini.display_label state.mini.Mini.model ])
      @ [ duration ]
    in
    [ { Mini.kind = Mini.Summary; text = String.concat separator parts } ]

let settle ?(now = Unix.gettimeofday ()) state ?error () =
  let structured =
    match error with Some text -> take_structured_error text | None -> None
  in
  let entries = live_entries state in
  let entries =
    match (entries, error) with
    | [], Some message -> [ { Mini.kind = Mini.Error_entry; text = message } ]
    | _ -> entries
  in
  (match live_message state with
   | Some message ->
       let message =
         match error with
         | None -> message
         | Some text -> (
             match message with
             | Message.Assistant m ->
                 Message.Assistant
                   {
                     m with
                     error =
                       Some
                         (match structured with
                          | Some error -> error
                          | None -> Message.error_of_message text);
                     content = Message.fail_unsettled_tools m.content;
                   }
             | other -> other)
       in
       ignore (Session.add_message state.mini.Mini.session message)
   | None -> ());
  {
    state with
    mini =
      {
        state.mini with
        Mini.phase = Mini.Idle;
        status = "";
        interrupt_armed = false;
        entries =
          state.mini.Mini.entries @ entries
          @ turn_summary_entry state ~now;
      };
    queue = Mini_service.finish_active state.queue;
    turn = None;
    permission = None;
    started_at = None;
    last_error = error;
  }

(* After a turn settles, promote the next work: durable admitted
   prompts first (they were admitted ahead of local FIFO items),
   then the local queue (shell/new/compact). Returns the prompt the
   caller should run next, if any. Local commands (/new, /compact)
   are applied in place and draining continues past them. *)
let rec promote_next_locals state =
  match state.pending with
  | next :: rest ->
      let prompt =
        Mini_service.prompt ~delivery:next.Mini_service.delivery
          ~files:next.Mini_service.files
          ~message_id:next.Mini_service.message_id
          ~admitted_at:next.Mini_service.admitted_at next.text
      in
      let state = { state with pending = rest } in
      (begin_prompt state prompt, Some prompt, [])
  | [] -> (
      let queue, drained = Mini_service.drain_next state.queue in
      match drained with
      | None -> ({ state with queue }, None, [])
      | Some (prompt, _status) ->
          let state = { state with queue } in
          if (not prompt.shell) && Mini_service.is_local_command prompt.text
          then
            let mini =
              { state.mini with Mini.input = prompt.text; cursor = 0 }
            in
            let mini, _ = Mini.submit mini in
            let state =
              {
                state with
                mini;
                queue = Mini_service.finish_active state.queue;
              }
            in
            let state, next, locals = promote_next_locals state in
            (state, next, prompt.text :: locals)
          else (begin_prompt state prompt, Some prompt, []))

let promote_next state =
  let state, next, _locals = promote_next_locals state in
  (state, next)

(* Stream ended: the fold must carry a terminal finish, exactly as
   the runner requires; a finish error settles with that error. *)
let finish_turn state =
  match state.turn with
  | None -> (state, None, None)
  | Some turn -> (
      match Turn.complete turn with
      | Error message ->
          let state = settle state ~error:message () in
          let state, next = promote_next state in
          (state, next, Some message)
      | Ok result ->
          let error =
            if result.Turn.finish.reason = Turn.Error then
              Some
                (Option.value result.Turn.finish.detail
                   ~default:"The model returned an error.")
            else None
          in
          let state = settle state ?error () in
          let state, next = promote_next state in
          (state, next, error))

let fail_turn state message =
  if state.turn = None then
    ({ state with last_error = Some message }, None, Some message)
  else
    let state = settle state ~error:message () in
    let state, next = promote_next state in
    (state, next, Some message)

(* session.interrupt: partial content settles with the original
   "Step interrupted" error entry. *)
let interrupt_turn state =
  if state.turn = None then (state, None)
  else
    let state = settle state ~error:"Step interrupted" () in
    promote_next state

(* --- submit / queue --- *)

let submit_text state ?delivery ?(shell = false) ?files text =
  let files =
    match files with
    | Some files -> files
    | None ->
        if shell then []
        else Mini.sync_attachments text state.mini.Mini.attachments
  in
  let state =
    { state with mini = { state.mini with Mini.attachments = [] } }
  in
  (* /settings and /editor are local footer actions, never model
     prompts (footer.prompt.tsx slash actions). *)
  if
    (not shell)
    && (Mini.is_settings_command text || Mini.is_editor_command text)
  then
    let mini =
      { state.mini with Mini.input = text; cursor = 0; mode = Mini.Normal }
    in
    let mini, _ = Mini.submit mini in
    ( { state with mini },
      if Mini.is_settings_command text then Settings else Editor )
  else
  let prompt = Mini_service.prompt ~shell ~files ?delivery text in
  match Mini_service.submit_decision state.queue prompt with
  | Mini_service.Ignore ->
      let message =
        if state.queue.closed then "session closed"
        else if is_running state then "waiting for current response"
        else "empty prompt ignored"
      in
      ( { state with mini = { state.mini with Mini.notice = message } },
        Status message )
  | Mini_service.Close ->
      let queue, _abort_shell = Mini_service.close_queue state.queue in
      ({ state with queue; pending = [] }, Exit)
  | Mini_service.Admit delivery ->
      let queued =
        {
          Mini_service.message_id = Message.create_id ();
          text;
          delivery;
          admitted_at = Message.now_ms ();
          files;
        }
      in
      ( {
          state with
          pending = state.pending @ [ queued ];
          next_id = state.next_id + 1;
        },
        Queued delivery )
  | Mini_service.Enqueue ->
      let queue, _ = Mini_service.submit state.queue prompt in
      let state = { state with queue } in
      if is_running state then
        let notice =
          if Mini_service.can_queue prompt then state.mini.Mini.notice
          else Mini_service.cannot_queue_status
        in
        ( { state with mini = { state.mini with Mini.notice = notice } },
          Enqueued )
      else
        let state, next = promote_next state in
        (match next with
         | Some started ->
             ( state,
               if started.shell then Shell_submit started.text
               else Submit started.text )
         | None ->
             (* Only local commands were queued and applied. *)
             if Mini.is_new_command text then (state, New_session)
             else if Mini.is_compact_command text then (state, Compact)
             else (state, Continue))

let steer_pending state message_id =
  {
    state with
    pending =
      Mini_service.queued_action state.pending Mini_service.Steer_prompt
        message_id;
  }

let queue_pending state message_id =
  {
    state with
    pending =
      Mini_service.queued_action state.pending Mini_service.Queue_prompt
        message_id;
  }

let cancel_pending state message_id =
  {
    state with
    pending =
      Mini_service.queued_action state.pending Mini_service.Cancel_prompt
        message_id;
  }

let close state =
  let queue, abort_shell = Mini_service.close_queue state.queue in
  ({ state with queue; pending = [] }, abort_shell)

(* --- blockers --- *)

let request_permission state request =
  {
    state with
    permission = Some (request, Mini_service.permission_create request);
  }

let request_form state form =
  match Mini_service.form_unsupported form with
  | Some message ->
      ( { state with mini = { state.mini with Mini.notice = message } },
        Some message )
  | None ->
      ( { state with form = Some (form, Mini_service.form_create form) },
        None )

let permission_lines ~width state =
  match state.permission with
  | None -> []
  | Some (request, footer) ->
      let pad_line line = Mini.pad width (Mini.truncate width line) in
      let title =
        Printf.sprintf "Permission required: %s" request.Permission.action
      in
      let resources =
        List.map (fun resource -> pad_line ("  " ^ resource)) request.resources
      in
      let message_lines =
        match request.message with
        | Some message when String.trim message <> "" ->
            [ pad_line ("  " ^ message) ]
        | _ -> []
      in
      let body =
        match footer.stage with
        | Mini_service.Always ->
            Mini_service.permission_always_lines ~action:request.action
              ~save:(Option.value request.save ~default:[ "*" ])
            |> List.map (fun line -> pad_line ("  " ^ line))
        | Mini_service.Reject_stage -> [ pad_line ("  " ^ footer.message) ]
        | Mini_service.Permission -> []
      in
      let options = Mini_service.permission_options_of_state footer in
      let options_line =
        if options = [] then []
        else
          [
            pad_line
              ("  "
              ^ String.concat "  "
                  (List.map
                     (fun option ->
                       let label = Mini_service.permission_label option in
                       if option = footer.selected then "› " ^ label
                       else "  " ^ label)
                     options));
          ]
      in
      pad_line title :: resources @ message_lines @ body @ options_line

let form_lines ~width state =
  match state.form with
  | None -> []
  | Some (form, footer) ->
      let pad_line line = Mini.pad width (Mini.truncate width line) in
      let title =
        match Mini_service.form_current form footer with
        | Some field -> Mini_service.form_label field
        | None -> "Confirm"
      in
      let rows =
        match Mini_service.form_current form footer with
        | None -> []
        | Some field ->
            Mini_service.form_rows (Some field)
            |> List.mapi (fun index row ->
                   let marker = if index = footer.selected then "› " else "  " in
                   pad_line (marker ^ row.Mini_service.label))
      in
      let draft =
        if footer.editing && state.mini.Mini.input <> "" then
          [ pad_line ("┃ " ^ state.mini.Mini.input) ]
        else []
      in
      let error =
        if footer.error = "" then [] else [ pad_line footer.error ]
      in
      pad_line title :: rows @ draft @ error

(* Footer integration: a blocker replaces the prompt footer
   (pickBlockerView); otherwise the prompt footer renders with the
   pending-queue label taking the status slot. *)
(* Form_present view in the mini footer (form.shared.ts footer
   form): title, field tabs for multi-field forms, option rows
   or the textual input, review rows on the Submit tab. *)
let form_view_lines ~width (view : Form_present.view) =
  let pad_line line = Mini.pad width (Mini.truncate width line) in
  let title =
    if view.view_title = "" then [] else [ pad_line view.view_title ]
  in
  let tabs =
    if Form_present.single view then []
    else
      let labels =
        List.map Form_present.field_label view.view_fields @ [ "Submit" ]
      in
      [
        pad_line
          (String.concat "  "
             (List.mapi
                (fun index label ->
                  if index = view.tab then "› " ^ label else "  " ^ label)
                labels));
      ]
  in
  let body =
    match Form_present.current_field view with
    | None ->
        List.map
          (fun (field : Form_present.field) ->
            pad_line
              (Form_present.field_label field
              ^ ": "
              ^ Form_present.display_value view field))
          view.view_fields
        @ [ pad_line "› Submit" ]
    | Some field ->
        let label =
          [ pad_line (Form_present.field_label field) ]
          @ (match field.description with
             | Some description when description <> "" ->
                 [ pad_line ("  " ^ description) ]
             | _ -> [])
        in
        if Form_present.textual field then
          label @ [ pad_line ("┃ " ^ view.text) ]
        else
          let rows = Form_present.rows field in
          let checked value =
            match Form_present.answer_of view field.key with
            | Some (Json.Array values) -> List.mem value values
            | Some answer -> answer = value
            | None -> false
          in
          let row_lines =
            List.mapi
              (fun index (value, row_label, description) ->
                let marker = if index = view.selected then "› " else "  " in
                let box =
                  if field.type_ = "multiselect" then
                    if checked value then "[x] " else "[ ] "
                  else ""
                in
                pad_line
                  (marker ^ box ^ row_label
                  ^
                  match description with
                  | Some description when description <> "" ->
                      " - " ^ description
                  | _ -> ""))
              rows
          in
          let custom =
            if not (Form_present.has_custom field) then []
            else
              let marker =
                if view.selected = List.length rows then "› " else "  "
              in
              if view.editing then [ pad_line ("┃ " ^ view.text) ]
              else [ pad_line (marker ^ "Type your own answer") ]
          in
          label @ row_lines @ custom
  in
  let error = if view.error = "" then [] else [ pad_line view.error ] in
  title @ tabs @ body @ error

let blocker_status = function
  | Permission_blocker -> "awaiting permission"
  | Form_blocker -> "awaiting form"
  | Prompt_blocker -> ""

let footer_lines ~width ~height state =
  let statusline_with status =
    Mini.statusline ~width
      { state.mini with Mini.notice = status; status = "" }
  in
  match footer_view state with
  | Permission_blocker ->
      permission_lines ~width state
      @ [ statusline_with (blocker_status Permission_blocker) ]
  | Form_blocker ->
      let lines =
        match state.form_view with
        | Some view -> form_view_lines ~width view
        | None -> form_lines ~width state
      in
      lines @ [ statusline_with (blocker_status Form_blocker) ]
  | Prompt_blocker -> (
      match Mini_service.pending_label state.pending with
      | Some label ->
          Mini.prompt_lines ~width ~height state.mini
          @ [ statusline_with label ]
      | None -> Mini.footer_lines ~width ~height state.mini)

(* (row, col) of the insertion point within footer_lines, when
   the footer has a text input (prompt, textual/custom form). *)
let footer_cursor ~width ~height state =
  match footer_view state with
  | Prompt_blocker -> Some (Mini.prompt_cursor ~width ~height state.mini)
  | Permission_blocker -> None
  | Form_blocker -> (
      match state.form_view with
      | Some view -> (
          match Form_present.current_field view with
          | Some field
            when Form_present.textual field || view.editing ->
              let lines = form_view_lines ~width view in
              let rec find index = function
                | [] -> None
                | line :: rest ->
                    if
                      String.length line >= 4
                      && String.sub line 0 4 = "┃ "
                    then Some (index, 2 + Mini.text_width view.text)
                    else find (index + 1) rest
              in
              find 0 lines
          | _ -> None)
      | None -> None)

let scrollback_lines ~width state =
  Mini.scrollback_lines ~width state.mini
  @ List.concat_map
      (Mini.entry_lines ~width ~mono:state.mini.Mini.options.mono)
      (live_entries state)

let render_lines ~width ~height state =
  let width = max 1 width and height = max 1 height in
  let footer = footer_lines ~width ~height state in
  let body_height = max 0 (height - List.length footer) in
  let body = Mini.take_last body_height (scrollback_lines ~width state) in
  let blanks =
    List.init (body_height - List.length body) (fun _ -> Mini.pad width "")
  in
  blanks @ body @ footer

let render ~width ~height state =
  String.concat "\r\n" (render_lines ~width ~height state)

let tick state =
  if is_running state then { state with frame = state.frame + 1 } else state

(* --- key step --- *)

let step_permission state key =
  match state.permission with
  | None -> (state, Continue)
  | Some (request, footer) ->
      let with_footer footer =
        { state with permission = Some (request, footer) }
      in
      let reply reply =
        ({ state with permission = None }, Permission_reply reply)
      in
      (match key with
       | Mini.Ctrl_c -> (
           match Mini_service.permission_reject footer with
           | Some r -> reply r
           | None -> (state, Continue))
       | Mini.Escape ->
           (with_footer (Mini_service.permission_escape footer), Continue)
       | Mini.Left ->
           (with_footer (Mini_service.permission_shift footer (-1)), Continue)
       | Mini.Right ->
           (with_footer (Mini_service.permission_shift footer 1), Continue)
       | Mini.Enter -> (
           match footer.stage with
           | Mini_service.Reject_stage -> (
               match Mini_service.permission_reject footer with
               | Some r -> reply r
               | None -> (state, Continue))
           | _ -> (
               let footer, decided =
                 Mini_service.permission_run footer footer.selected
               in
               match decided with
               | Some r -> reply r
               | None -> (with_footer footer, Continue)))
       | Mini.Backspace when footer.stage = Mini_service.Reject_stage ->
           let message = footer.message in
           let chars = Mini.codepoints message in
           let kept =
             List.filteri (fun i _ -> i < List.length chars - 1) chars
           in
           ( with_footer { footer with message = String.concat "" kept },
             Continue )
       | Mini.Char text when footer.stage = Mini_service.Reject_stage ->
           (with_footer { footer with message = footer.message ^ text }, Continue)
       | _ -> (state, Continue))

let step_form state key =
  match state.form with
  | None -> (state, Continue)
  | Some (form, footer) ->
      let with_footer footer = { state with form = Some (form, footer) } in
      let maybe_reply state =
        match state.form with
        | Some (form, footer)
          when Mini_service.form_confirm form footer
               || Mini_service.form_single form -> (
            match Mini_service.form_reply form footer with
            | Some reply -> ({ state with form = None }, Form_reply reply)
            | None -> (state, Continue))
        | _ -> (state, Continue)
      in
      (match key with
       | Mini.Escape -> ({ state with form = None }, Form_cancelled)
       | Mini.Up -> (with_footer (Mini_service.form_move footer form (-1)), Continue)
       | Mini.Down -> (with_footer (Mini_service.form_move footer form 1), Continue)
       | Mini.Enter ->
           let footer =
             if footer.editing && state.mini.Mini.input <> "" then
               Mini_service.form_commit_input footer form state.mini.Mini.input
             else Mini_service.form_pick footer form
           in
           let state =
             {
               (with_footer footer) with
               mini = { state.mini with Mini.input = ""; cursor = 0 };
             }
           in
           maybe_reply state
       | Mini.Char text when footer.editing ->
           ( {
               state with
               mini =
                 {
                   state.mini with
                   Mini.input = state.mini.Mini.input ^ text;
                   cursor = state.mini.Mini.cursor + 1;
                 };
             },
             Continue )
       | Mini.Backspace when footer.editing ->
           let chars = Mini.codepoints state.mini.Mini.input in
           let kept =
             List.filteri (fun i _ -> i < List.length chars - 1) chars
           in
           ( {
               state with
               mini =
                 {
                   state.mini with
                   Mini.input = String.concat "" kept;
                   cursor = max 0 (state.mini.Mini.cursor - 1);
                 };
             },
             Continue )
       | _ -> (state, Continue))

let step_form_view state key =
  match state.form_view with
  | None -> (state, Continue)
  | Some view ->
      let view_key =
        match key with
        | Mini.Tab -> Some Form_present.Tab_key
        | Mini.Shift_tab -> Some Form_present.Shift_tab_key
        | Mini.Up -> Some Form_present.Up_key
        | Mini.Down -> Some Form_present.Down_key
        | Mini.Enter -> Some Form_present.Enter_key
        | Mini.Escape | Mini.Ctrl_c -> Some Form_present.Escape_key
        | Mini.Backspace -> Some Form_present.Backspace_key
        | Mini.Char " " -> Some Form_present.Space_key
        | Mini.Char text -> Some (Form_present.Char_key text)
        | Mini.Paste text -> Some (Form_present.Char_key text)
        | _ -> None
      in
      (match view_key with
       | None -> (state, Continue)
       | Some view_key -> (
           let view, outcome = Form_present.step_view view view_key in
           match outcome with
           | Some outcome ->
               ({ state with form_view = None }, Form_outcome outcome)
           | None -> ({ state with form_view = Some view }, Continue)))

(* [async]: the turn runs on another thread, so Interrupt only
   signals (the engine interrupts the session and the turn thread
   settles); the synchronous loop settles in place. *)
let step_key ?(async = false) state key =
  match footer_view state with
  | Permission_blocker -> step_permission state key
  | Form_blocker ->
      if state.form_view <> None then step_form_view state key
      else step_form state key
  | Prompt_blocker -> (
      match key with
      | Mini.Ctrl_x ->
          ( {
              state with
              leader = true;
              mini =
                { state.mini with Mini.notice = "leader: enter to queue" };
            },
            Continue )
      | Mini.Enter when String.trim state.mini.Mini.input <> "" ->
          (* Enter steers by default; leader+return queues *)
          let delivery =
            if state.leader then Mini_service.Queue else Mini_service.Steer
          in
          let text = state.mini.Mini.input in
          let shell = state.mini.Mini.mode = Mini.Shell in
          let state =
            {
              state with
              leader = false;
              mini =
                {
                  state.mini with
                  Mini.input = "";
                  cursor = 0;
                  mode = Mini.Normal;
                  notice = "";
                };
            }
          in
          submit_text state ~delivery ~shell text
      | Mini.Enter
        when state.mini.Mini.input = "" && is_running state
             && state.pending <> [] ->
          (* empty Enter while running steers the first queued *)
          let first = List.hd state.pending in
          let state = steer_pending { state with leader = false } first.message_id in
          ( {
              state with
              mini =
                { state.mini with Mini.notice = "steering queued prompt" };
            },
            Queued Mini_service.Steer )
      | _ ->
          let state = { state with leader = false } in
          let mini, action = Mini.step state.mini key in
          let state = { state with mini } in
          (match action with
           | Mini.Continue -> (state, Continue)
           | Mini.Exit ->
               let state, _ = close state in
               (state, Exit)
           | Mini.Submit text -> (state, Submit text)
           | Mini.Shell_submit text -> (state, Shell_submit text)
           | Mini.New_session -> (state, New_session)
           | Mini.Compact -> (state, Compact)
           | Mini.Settings -> (state, Settings)
           | Mini.Editor -> (state, Editor)
           | Mini.Interrupt ->
               if async then (state, Interrupt)
               else
                 let state, _next = interrupt_turn state in
                 (state, Interrupt)
           | Mini.Clear_screen -> (state, Clear_screen)
           | Mini.Command_palette -> (state, Command_palette)
           | Mini.Agent_cycle -> (state, Agent_cycle)
           | Mini.Variant_cycle -> (state, Variant_cycle)
           | Mini.Status message -> (state, Status message)))

(* --- synchronous run loop (mock transport in tests) --- *)

let default_ask _request =
  (Permission.Reject, Some Permission.permission_rejected_feedback)

(* Submit [text] and run turns until the queue drains. [on_frame]
   observes every intermediate state (each streamed event, blocker
   up/down) so a terminal loop can repaint the footer and append
   settled scrollback; tests capture frames to assert the streaming
   scrollback. Permission requests raised by the transport put the
   blocker footer up before [ask] answers. *)
let run ?(ask = default_ask) ?(on_frame = fun _ -> ())
    ?(on_settle = fun _ -> ()) state transport text =
  let state = ref state in
  let emit event =
    state := on_turn_event !state event;
    on_frame !state
  in
  let ask_with_footer request =
    state := request_permission !state request;
    on_frame !state;
    let reply = ask request in
    state := { !state with permission = None };
    on_frame !state;
    reply
  in
  let rec run_prompt prompt =
    let request = request_of_prompt !state prompt in
    on_frame !state;
    match transport request emit ask_with_footer with
    | Ok () -> (
        let next_state, next, _error = finish_turn !state in
        on_settle request.session;
        state := next_state;
        on_frame !state;
        match next with Some prompt -> run_prompt prompt | None -> ())
    | Error message -> (
        let next_state, next, _error = fail_turn !state message in
        on_settle request.session;
        state := next_state;
        on_frame !state;
        match next with Some prompt -> run_prompt prompt | None -> ())
  in
  let submitted, action = submit_text !state text in
  state := submitted;
  (match (!state).queue.active with
   | Some prompt when is_running !state -> run_prompt prompt
   | _ -> ());
  (!state, action)

(* --- shell execution ---
   stdout and stderr are drained by concurrent reader threads:
   reading one to EOF before the other deadlocks once the child
   fills the unread pipe. The child runs in its own session /
   process group so interrupt kills the whole tree. *)
type shell_result = { output : string; exit_code : int }

let run_shell_command ~directory ?(register_kill = fun _ -> ()) command =
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let err_r, err_w = Unix.pipe ~cloexec:true () in
  match Unix.fork () with
  | 0 ->
      (try
         ignore (Unix.setsid ());
         (try Unix.chdir directory
          with Unix.Unix_error (error, _, _) ->
            let message = Unix.error_message error ^ "\n" in
            ignore (Unix.write err_w (Bytes.of_string message) 0 (String.length message)));
         Unix.dup2 out_w Unix.stdout;
         Unix.dup2 err_w Unix.stderr;
         let devnull =
           Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0
         in
         Unix.dup2 devnull Unix.stdin;
         Unix.execve "/bin/sh" [| "/bin/sh"; "-c"; command |]
           (Unix.environment ())
       with _ -> ());
      Unix._exit 127
  | pid ->
      Unix.close out_w;
      Unix.close err_w;
      let killed = ref false in
      register_kill (fun () ->
          if not !killed then begin
            killed := true;
            (try Unix.kill (-pid) Sys.sigterm with _ -> ());
            ignore
              (Thread.create
                 (fun () ->
                   Thread.delay 1.0;
                   try Unix.kill (-pid) Sys.sigkill with _ -> ())
                 ())
          end);
      let read_all fd =
        let buf = Buffer.create 4096 in
        let chunk = Bytes.create 4096 in
        let rec go () =
          match Unix.read fd chunk 0 (Bytes.length chunk) with
          | 0 -> ()
          | got ->
              Buffer.add_subbytes buf chunk 0 got;
              go ()
          | exception Unix.Unix_error (Unix.EINTR, _, _) -> go ()
        in
        go ();
        Unix.close fd;
        Buffer.contents buf
      in
      let out_text = ref "" and err_text = ref "" in
      let out_thread =
        Thread.create (fun () -> out_text := read_all out_r) ()
      in
      let err_thread =
        Thread.create (fun () -> err_text := read_all err_r) ()
      in
      let rec wait () =
        match Unix.waitpid [] pid with
        | _, Unix.WEXITED code -> code
        | _, Unix.WSIGNALED signal -> 128 + signal
        | _, Unix.WSTOPPED signal -> 128 + signal
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> wait ()
      in
      let exit_code = wait () in
      Thread.join out_thread;
      Thread.join err_thread;
      { output = !out_text ^ !err_text; exit_code }

(* --- async engine ---
   The turn (model stream or shell) runs on its own thread; the
   main thread keeps reading keys, so the footer stays editable
   while a turn runs: typing, steer/queue admits, esc interrupt,
   permission/form replies. Shared state is one immutable [state]
   swapped under a mutex; every swap bumps [seq] and reports
   (seq, snapshot) to [on_frame] outside the lock, so paint can
   drop out-of-order frames. Permission/form asks block the turn
   thread on a condition until the main thread's footer reply. *)

type shell_runner =
  register_kill:((unit -> unit) -> unit) -> state -> string -> shell_result

type permission_waiter = {
  p_request : Permission.request;
  p_reply : (Permission.reply * string option) option ref;
}

type form_waiter = {
  f_view : Form_present.view;
  f_outcome : Form_present.outcome option ref;
}

type engine = {
  mutex : Mutex.t;
  cond : Condition.t;
  mutable engine_state : state;
  mutable seq : int;
  transport : transport;
  shell : shell_runner;
  on_settle : Session.t -> unit;
  on_frame : int -> state -> unit;
  mutable thread_active : bool;
  mutable interrupt_requested : bool;
  mutable shell_kill : (unit -> unit) option;
  mutable permission_waiters : permission_waiter list;
  mutable form_waiters : form_waiter list;
  mutable events : action list;
  mutable closed : bool;
}

let default_shell_runner ~register_kill state command =
  run_shell_command
    ~directory:state.mini.Mini.session.Session.location.Session.directory
    ~register_kill command

let create_engine ?(on_frame = fun _ _ -> ()) ?(shell = default_shell_runner)
    ?(on_settle = fun _ -> ()) transport state =
  {
    mutex = Mutex.create ();
    cond = Condition.create ();
    engine_state = state;
    seq = 0;
    transport;
    shell;
    on_settle;
    on_frame;
    thread_active = false;
    interrupt_requested = false;
    shell_kill = None;
    permission_waiters = [];
    form_waiters = [];
    events = [];
    closed = false;
  }

let engine_snapshot engine =
  Mutex.lock engine.mutex;
  let snapshot = (engine.seq, engine.engine_state) in
  Mutex.unlock engine.mutex;
  snapshot

let engine_state engine = snd (engine_snapshot engine)

let engine_drain_events engine =
  Mutex.lock engine.mutex;
  let events = engine.events in
  engine.events <- [];
  Mutex.unlock engine.mutex;
  events

let engine_wait_idle engine ~timeout =
  let deadline = Unix.gettimeofday () +. timeout in
  let rec go () =
    Mutex.lock engine.mutex;
    let idle = not engine.thread_active in
    Mutex.unlock engine.mutex;
    if idle then true
    else if Unix.gettimeofday () >= deadline then false
    else begin
      Thread.delay 0.01;
      go ()
    end
  in
  go ()

(* Swap state under the lock, then paint the snapshot unlocked. *)
let engine_mutate engine f =
  Mutex.lock engine.mutex;
  let state, result = f engine.engine_state in
  engine.engine_state <- state;
  engine.seq <- engine.seq + 1;
  let seq = engine.seq in
  Mutex.unlock engine.mutex;
  engine.on_frame seq state;
  result

let engine_update engine f = engine_mutate engine (fun state -> (f state, ()))

let engine_tick engine =
  if is_running (engine_state engine) then
    engine_update engine tick

(* Cancel every blocked ask (interrupt / exit): permission
   rejects, forms cancel, the turn thread wakes and settles. *)
let cancel_waiters_locked engine =
  List.iter
    (fun waiter ->
      if !(waiter.p_reply) = None then
        waiter.p_reply :=
          Some (Permission.Reject, Some Permission.permission_rejected_feedback))
    engine.permission_waiters;
  List.iter
    (fun waiter ->
      if !(waiter.f_outcome) = None then
        waiter.f_outcome := Some Form_present.Cancelled)
    engine.form_waiters;
  engine.permission_waiters <- [];
  engine.form_waiters <- [];
  Condition.broadcast engine.cond

let engine_interrupt engine =
  Mutex.lock engine.mutex;
  let running = is_running engine.engine_state in
  if running then engine.interrupt_requested <- true;
  let kill = engine.shell_kill in
  let session_id = Session.id engine.engine_state.mini.Mini.session in
  cancel_waiters_locked engine;
  engine.engine_state <-
    { engine.engine_state with permission = None; form_view = None };
  engine.seq <- engine.seq + 1;
  let seq = engine.seq and state = engine.engine_state in
  Mutex.unlock engine.mutex;
  if running then begin
    ignore (Session_execution.interrupt session_id);
    Option.iter (fun kill -> kill ()) kill
  end;
  engine.on_frame seq state;
  running

let engine_close engine =
  Mutex.lock engine.mutex;
  let already = engine.closed in
  engine.closed <- true;
  let kill = engine.shell_kill in
  cancel_waiters_locked engine;
  Mutex.unlock engine.mutex;
  if not already then Option.iter (fun kill -> kill ()) kill

let engine_ask engine request =
  Mutex.lock engine.mutex;
  if engine.closed then begin
    Mutex.unlock engine.mutex;
    (Permission.Reject, Some Permission.permission_rejected_feedback)
  end
  else begin
    let waiter = { p_request = request; p_reply = ref None } in
    let head = engine.permission_waiters = [] in
    engine.permission_waiters <- engine.permission_waiters @ [ waiter ];
    if head then
      engine.engine_state <- request_permission engine.engine_state request;
    engine.seq <- engine.seq + 1;
    let seq = engine.seq and state = engine.engine_state in
    Mutex.unlock engine.mutex;
    engine.on_frame seq state;
    Mutex.lock engine.mutex;
    while !(waiter.p_reply) = None do
      Condition.wait engine.cond engine.mutex
    done;
    let reply = Option.get !(waiter.p_reply) in
    Mutex.unlock engine.mutex;
    reply
  end

let engine_present_form engine ~session_id:_ ~title ~fields ~timeout_ms =
  Mutex.lock engine.mutex;
  if engine.closed then begin
    Mutex.unlock engine.mutex;
    Some Form_present.Cancelled
  end
  else begin
    let waiter =
      {
        f_view = Form_present.create_view ~title ~fields;
        f_outcome = ref None;
      }
    in
    let head = engine.form_waiters = [] in
    engine.form_waiters <- engine.form_waiters @ [ waiter ];
    if head then
      engine.engine_state <-
        { engine.engine_state with form_view = Some waiter.f_view };
    engine.seq <- engine.seq + 1;
    let seq = engine.seq and state = engine.engine_state in
    Mutex.unlock engine.mutex;
    engine.on_frame seq state;
    (match timeout_ms with
     | Some ms when ms > 0 ->
         ignore
           (Thread.create
              (fun () ->
                Thread.delay (float_of_int ms /. 1000.);
                Mutex.lock engine.mutex;
                if !(waiter.f_outcome) = None then begin
                  waiter.f_outcome := Some Form_present.Cancelled;
                  let was_head =
                    match engine.form_waiters with
                    | first :: _ -> first == waiter
                    | [] -> false
                  in
                  engine.form_waiters <-
                    List.filter (fun w -> w != waiter) engine.form_waiters;
                  if was_head then
                    engine.engine_state <-
                      {
                        engine.engine_state with
                        form_view =
                          (match engine.form_waiters with
                           | next :: _ -> Some next.f_view
                           | [] -> None);
                      };
                  engine.seq <- engine.seq + 1;
                  let seq = engine.seq and state = engine.engine_state in
                  Condition.broadcast engine.cond;
                  Mutex.unlock engine.mutex;
                  engine.on_frame seq state
                end
                else Mutex.unlock engine.mutex)
              ())
     | _ -> ());
    Mutex.lock engine.mutex;
    while !(waiter.f_outcome) = None do
      Condition.wait engine.cond engine.mutex
    done;
    let outcome = Option.get !(waiter.f_outcome) in
    Mutex.unlock engine.mutex;
    Some outcome
  end

let rec engine_run_loop engine (prompt : Mini_service.prompt) =
  let state = engine_state engine in
  let request = request_of_prompt state prompt in
  let emit event =
    engine_update engine (fun state -> on_turn_event state event)
  in
  let register_kill kill =
    Mutex.lock engine.mutex;
    engine.shell_kill <- Some kill;
    let interrupted = engine.interrupt_requested in
    Mutex.unlock engine.mutex;
    if interrupted then kill ()
  in
  let owned =
    if prompt.shell then false
    else Session_execution.begin_drain request.session_id
  in
  let result =
    try
      if prompt.shell then
        Ok (engine.shell ~register_kill state prompt.text)
      else
        match engine.transport request emit (engine_ask engine) with
        | Ok () -> Ok { output = ""; exit_code = 0 }
        | Error message -> Error message
    with exn -> Error (Printexc.to_string exn)
  in
  if owned then Session_execution.finish_drain request.session_id;
  Mutex.lock engine.mutex;
  let interrupted = engine.interrupt_requested in
  let state = engine.engine_state in
  let state =
    if prompt.shell then
      let output =
        match result with Ok shell -> shell.output | Error _ -> ""
      in
      let entries =
        if
          state.mini.Mini.options.Mini.shell_output_show
          && String.trim output <> ""
        then
          state.mini.Mini.entries
          @ [ { Mini.kind = Mini.System; text = String.trim output } ]
        else state.mini.Mini.entries
      in
      {
        state with
        mini =
          {
            state.mini with
            Mini.phase = Mini.Idle;
            status = "";
            interrupt_armed = false;
            entries;
          };
        queue = Mini_service.finish_active state.queue;
        turn = None;
        permission = None;
        started_at = None;
        last_error = None;
      }
    else if interrupted then settle state ~error:"Step interrupted" ()
    else
      match result with
      | Error message -> settle state ~error:message ()
      | Ok _ -> (
          match state.turn with
          | None -> state
          | Some turn -> (
              match Turn.complete turn with
              | Error message -> settle state ~error:message ()
              | Ok turn_result ->
                  let error =
                    if turn_result.Turn.finish.reason = Turn.Error then
                      Some
                        (Option.value turn_result.Turn.finish.detail
                           ~default:"The model returned an error.")
                    else None
                  in
                  settle state ?error ()))
  in
  let state, next, locals = promote_next_locals state in
  List.iter
    (fun text ->
      engine.events <-
        engine.events
        @ [
            (if Mini.is_compact_command text then Compact else New_session);
          ])
    locals;
  engine.shell_kill <- None;
  engine.interrupt_requested <- false;
  (match next with None -> engine.thread_active <- false | Some _ -> ());
  engine.engine_state <- state;
  engine.seq <- engine.seq + 1;
  let seq = engine.seq in
  Mutex.unlock engine.mutex;
  (* settled assistant message is in the session now; persist
     before promoting/painting on, like the original runner *)
  if not prompt.shell then engine.on_settle request.session;
  engine.on_frame seq state;
  match next with
  | Some prompt -> engine_run_loop engine prompt
  | None -> ()

(* Start the turn thread for a Submit/Shell_submit action when
   no loop is running; a running loop promotes queued work
   itself after settle. *)
let engine_maybe_start engine action =
  match action with
  | Submit _ | Shell_submit _ ->
      Mutex.lock engine.mutex;
      let prompt =
        if engine.thread_active then None
        else
          match engine.engine_state.queue.active with
          | Some prompt ->
              engine.thread_active <- true;
              engine.interrupt_requested <- false;
              Some prompt
          | None -> None
      in
      Mutex.unlock engine.mutex;
      Option.iter
        (fun prompt ->
          ignore (Thread.create (engine_run_loop engine) prompt))
        prompt
  | _ -> ()

let engine_submit engine ?delivery ?(shell = false) text =
  let action =
    engine_mutate engine (fun state -> submit_text state ?delivery ~shell text)
  in
  engine_maybe_start engine action;
  action

let engine_step_key engine key =
  Mutex.lock engine.mutex;
  let state, action = step_key ~async:true engine.engine_state key in
  let state =
    match action with
    | Permission_reply reply -> (
        match engine.permission_waiters with
        | waiter :: rest ->
            waiter.p_reply := Some (reply.decision, reply.message);
            engine.permission_waiters <- rest;
            Condition.broadcast engine.cond;
            (match rest with
             | next :: _ -> request_permission state next.p_request
             | [] -> state)
        | [] -> state)
    | Form_outcome outcome -> (
        match engine.form_waiters with
        | waiter :: rest ->
            waiter.f_outcome := Some outcome;
            engine.form_waiters <- rest;
            Condition.broadcast engine.cond;
            (match rest with
             | next :: _ -> { state with form_view = Some next.f_view }
             | [] -> state)
        | [] -> state)
    | _ -> state
  in
  engine.engine_state <- state;
  engine.seq <- engine.seq + 1;
  let seq = engine.seq in
  Mutex.unlock engine.mutex;
  engine.on_frame seq state;
  (match action with
   | Interrupt -> ignore (engine_interrupt engine)
   | Exit -> engine_close engine
   | _ -> ());
  engine_maybe_start engine action;
  action

(* Adapt Runner_routing (catalog/auth resolution, package protocol
   routing + real streaming transport) to the mini transport shape.
   History is read from the session at call time, so the
   just-submitted user message and all
   settled turns are included, as the runner expects. *)
let transport_of_runner ~config ~agent ?(system = []) () : transport =
 fun request emit _ask ->
  let runner_request : Session_runner.request =
    {
      session_id = request.session_id;
      agent;
      model = request.model;
      step = 1;
      attempt = 1;
      last_step = false;
      system;
      history = Session.history request.session;
    }
  in
  match Runner_routing.stream ~on_event:emit config runner_request with
  | Ok _events -> Ok ()
  | Error error ->
      set_structured_error (Some (Message.normalize_error error.Session_runner.error));
      Error error.Session_runner.error.Message.message
