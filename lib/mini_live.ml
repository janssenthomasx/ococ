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

let create ?options session =
  {
    mini = Mini.create ?options session;
    queue = Mini_service.empty_queue;
    pending = [];
    turn = None;
    permission = None;
    form = None;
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
    frame = 0;
    started_at = None;
    last_error = None;
    next_id = 1;
  }

let is_running state = state.mini.Mini.phase = Mini.Running
let pending_count state = List.length state.pending

let footer_view state =
  Mini_service.pick_blocker_view
    ?permission:(Option.map snd state.permission)
    ?form:(Option.map snd state.form)
    ()

let awaiting_blocker state = footer_view state <> Mini_service.Prompt_view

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
    shell = prompt.shell;
    agent = state.mini.Mini.agent;
    model = model_ref state;
    delivery = Option.value prompt.delivery ~default:Mini_service.Queue;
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

let entries_of_content content =
  content
  |> List.filter_map (function
       | Message.Text { text; _ } ->
           if text = "" then None
           else Some { Mini.kind = Mini.Assistant; text }
       | Message.Reasoning { text; _ } ->
           if String.trim text = "" then None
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
           Some { Mini.kind = Mini.Tool; text = tool_entry_text name state }
       | Message.Compaction_part _ -> None)

let live_entries state =
  match state.turn with
  | None -> []
  | Some turn -> entries_of_content (Turn.content turn)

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
      cursor = List.length (Mini.codepoints prompt.text);
      mode = (if prompt.shell then Mini.Shell else Mini.Normal);
    }
  in
  let mini, _ = Mini.submit mini in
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

let settle state ?error () =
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
        entries = state.mini.Mini.entries @ entries;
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
let rec promote_next state =
  match state.pending with
  | next :: rest ->
      let prompt =
        Mini_service.prompt ~delivery:next.Mini_service.delivery next.text
      in
      let state = { state with pending = rest } in
      (begin_prompt state prompt, Some prompt)
  | [] -> (
      let queue, drained = Mini_service.drain_next state.queue in
      match drained with
      | None -> ({ state with queue }, None)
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
            promote_next state
          else (begin_prompt state prompt, Some prompt))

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

let submit_text state ?delivery ?(shell = false) text =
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
  let prompt = Mini_service.prompt ~shell ?delivery text in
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
          Mini_service.message_id =
            Printf.sprintf "msg_live_%d" state.next_id;
          text;
          delivery;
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
      let options = Mini_service.permission_options footer.stage in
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
let footer_lines ~width ~height state =
  let statusline_with status =
    Mini.statusline ~width
      { state.mini with Mini.notice = status; status = "" }
  in
  match footer_view state with
  | Mini_service.Permission_view _ ->
      permission_lines ~width state
      @ [ statusline_with (Mini_service.blocker_status (footer_view state)) ]
  | Mini_service.Form_view _ ->
      form_lines ~width state
      @ [ statusline_with (Mini_service.blocker_status (footer_view state)) ]
  | Mini_service.Prompt_view -> (
      match Mini_service.pending_label state.pending with
      | Some label ->
          Mini.prompt_lines ~width ~height state.mini
          @ [ statusline_with label ]
      | None -> Mini.footer_lines ~width ~height state.mini)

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
       | Mini.Escape -> ({ state with form = None }, Continue)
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

let step_key state key =
  match footer_view state with
  | Mini_service.Permission_view _ -> step_permission state key
  | Mini_service.Form_view _ -> step_form state key
  | Mini_service.Prompt_view -> (
      match key with
      | Mini.Enter when String.trim state.mini.Mini.input <> "" ->
          let text = state.mini.Mini.input in
          let shell = state.mini.Mini.mode = Mini.Shell in
          let state =
            {
              state with
              mini =
                {
                  state.mini with
                  Mini.input = "";
                  cursor = 0;
                  mode = Mini.Normal;
                };
            }
          in
          submit_text state ~shell text
      | _ ->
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
let run ?(ask = default_ask) ?(on_frame = fun _ -> ()) state transport text =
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
        state := next_state;
        on_frame !state;
        match next with Some prompt -> run_prompt prompt | None -> ())
    | Error message -> (
        let next_state, next, _error = fail_turn !state message in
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
