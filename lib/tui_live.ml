(* TUI live turn wiring: submit -> streaming Turn.event fold ->
   message rendering, with spinner, two-stage esc interrupt and the
   permission footer. Interface semantics are 1:1 opencode: layout,
   keybindings and theme stay in lib/tui.ml, lib/tui_message.ml,
   lib/tui_dialog.ml and lib/tui_theme.ml; the permission footer
   state machine is Mini_service's (permission.shared.ts) and the
   interrupt hint/spinner come from Tui_message
   (component/prompt/index.tsx InterruptHint, component/spinner.tsx).
   This module is the transport-independent core: the caller injects
   a [transport] emitting provider-neutral [Turn.event]s (mock in
   tests; Provider_transport.stream_openai/stream_anthropic adapt to
   it at the cli wiring segment) and an [ask] for permission
   requests raised while a turn runs. *)

type request = {
  session_id : string;
  prompt : string;
  agent : string;
  model : Message.model_ref;
}

(* Emits one turn's events through the callback; Ok when the stream
   ends, Error message on failure. The [ask] callback answers
   permission requests raised mid-turn (tool loop); the footer is
   put up before it is consulted. Provider transports ignore it. *)
type ask = Permission.request -> Permission.reply * string option

type transport =
  request -> (Turn.event -> unit) -> ask -> (unit, string) result

(* The transport result is a bare message; the cli transport parks
   the structured SessionError here so the settled assistant
   message keeps type/status/retryAfterMs (the TUI reads
   retryAfterMs for usage-limit resets). *)
let structured_error : Message.error option ref = ref None

let set_structured_error error = structured_error := error

let take_structured_error message =
  let error = !structured_error in
  structured_error := None;
  match error with
  | Some error when error.Message.message = message -> Some error
  | _ -> None

type phase = Idle | Running

type permission_footer = {
  request : Permission.request;
  footer : Mini_service.permission_state;
}

type state = {
  app : Tui_notty.app;
  phase : phase;
  turn : Turn.state option;
  frame : int;
  started_at : float option;
  interrupt_armed_at : float option;
  permission : permission_footer option;
  last_error : string option;
  expanded_reasoning_groups : string list;
}

type action =
  | Continue
  | Exit
  | Submit of string
  | Command of string
  | Interrupt
  | Permission_reply of Mini_service.permission_reply

let create ?width ?height tui =
  {
    app = Tui_notty.create_app ?width ?height tui;
    phase = Idle;
    turn = None;
    frame = 0;
    started_at = None;
    interrupt_armed_at = None;
    permission = None;
    last_error = None;
    expanded_reasoning_groups = [];
  }

let of_app app =
  {
    app;
    phase = Idle;
    turn = None;
    frame = 0;
    started_at = None;
    interrupt_armed_at = None;
    permission = None;
    last_error = None;
    expanded_reasoning_groups = [];
  }

let is_running state = state.phase = Running
let awaiting_permission state = state.permission <> None

let model_ref state =
  let tui = state.app.tui in
  {
    Message.id = tui.Tui.model;
    providerID = tui.Tui.provider;
    variant = tui.Tui.variant;
  }

let request_of_prompt state prompt =
  {
    session_id = Session.id state.app.tui.session;
    prompt;
    agent = state.app.tui.agent;
    model = model_ref state;
  }

(* --- turn lifecycle --- *)

let begin_turn ?(now = Unix.gettimeofday ()) state _prompt =
  {
    state with
    phase = Running;
    turn = Some (Turn.empty ());
    frame = 0;
    started_at = Some now;
    interrupt_armed_at = None;
    last_error = None;
  }

let on_turn_event state event =
  match state.turn with
  | None -> state
  | Some turn ->
      ignore (Turn.reduce turn event);
      state

(* The in-progress assistant message, folded from the events seen so
   far. Rendered (without the completed footer) while running. *)
let live_message state =
  match state.turn with
  | None -> None
  | Some turn ->
      Some
        (Message.assistant ~agent:state.app.tui.agent
           ~model:(model_ref state) (Turn.content turn))

let started_ms state =
  Option.map (fun started -> Int64.of_float (started *. 1000.)) state.started_at

let duration_ms ?(now = Unix.gettimeofday ()) state =
  match state.started_at with
  | None -> None
  | Some started -> Some (int_of_float ((now -. started) *. 1000.))

let settle state message =
  ignore (Session.add_message state.app.tui.session message);
  {
    state with
    phase = Idle;
    turn = None;
    interrupt_armed_at = None;
    permission = None;
  }

(* Stream ended cleanly: fold must have a terminal finish, exactly
   as the runner requires; a finish error settles with that error. *)
let finish_turn state =
  match state.turn with
  | None -> (state, None)
  | Some turn -> (
      match Turn.complete turn with
      | Error message ->
          let assistant =
            Message.assistant
              ~error:(Message.error_of_message message)
              ?time_created:(started_ms state)
              ?time_first_token:turn.Turn.time_first_token
              ?time_streamed:turn.Turn.time_streamed
              ~time_completed:(Message.now_ms ())
              ~agent:state.app.tui.agent ~model:(model_ref state)
              (Turn.content turn)
          in
          ({ (settle state assistant) with last_error = Some message },
           Some message)
      | Ok result ->
          let error =
            if result.Turn.finish.reason = Turn.Error then
              Some
                (Message.error_of_message
                   (Option.value result.Turn.finish.detail
                      ~default:"The model returned an error."))
            else None
          in
          let assistant =
            Message.assistant
              ~finish:(Turn.finish_reason_to_string result.Turn.finish.reason)
              ?rawFinish:result.Turn.finish.raw
              ?cost:
                (Option.bind result.Turn.usage (fun u -> u.Turn.cost_usd))
              ~tokens:result.Turn.tokens ?error
              ?time_created:(started_ms state)
              ?time_first_token:result.Turn.time_first_token
              ?time_streamed:result.Turn.time_streamed
              ~time_completed:(Message.now_ms ())
              ~agent:state.app.tui.agent ~model:(model_ref state)
              result.Turn.content
          in
          let state = settle state assistant in
          (match error with
           | Some e -> ({ state with last_error = Some e.message }, Some e.message)
           | None -> (state, None)))

let fail_turn state message =
  let error =
    match take_structured_error message with
    | Some error -> error
    | None -> Message.error_of_message message
  in
  match state.turn with
  | None -> ({ state with last_error = Some message }, Some message)
  | Some turn ->
      let assistant = Message.assistant ~error
          ?time_created:(started_ms state)
          ?time_first_token:turn.Turn.time_first_token
          ?time_streamed:turn.Turn.time_streamed
          ~time_completed:(Message.now_ms ())
          ~agent:state.app.tui.agent ~model:(model_ref state)
          (Turn.content turn)
      in
      ({ (settle state assistant) with last_error = Some message },
       Some message)

(* session.interrupt: partial content settles with the original
   "Step interrupted" error, which the assistant footer renders as
   "· interrupted" (routes/session/index.tsx AssistantFooter). *)
let interrupt_turn state =
  match state.turn with
  | None -> state
  | Some turn ->
      let assistant =
        Message.assistant
          ~error:
            {
              Message.type_ = "unknown";
              message = "Step interrupted";
              status = None;
              retryAfterMs = None;
            }
          ?time_created:(started_ms state)
          ?time_first_token:turn.Turn.time_first_token
          ?time_streamed:turn.Turn.time_streamed
          ~time_completed:(Message.now_ms ())
          ~agent:state.app.tui.agent ~model:(model_ref state)
          (Turn.content turn)
      in
      settle state assistant

(* --- permission footer --- *)

let request_permission state request =
  {
    state with
    permission =
      Some { request; footer = Mini_service.permission_create request };
  }

let permission_lines ?color ~width state =
  match state.permission with
  | None -> []
  | Some { request; footer } ->
      let tui = state.app.tui in
      let color = Option.value color ~default:tui.color_enabled in
      let theme = tui.theme in
      let styled fg = Tui_theme.style ~enabled:color ~fg in
      let pad_line visible rendered =
        rendered
        ^ String.make (max 0 (width - Tui.text_width visible)) ' '
      in
      let title =
        Printf.sprintf "Permission required: %s" request.Permission.action
      in
      let resources =
        List.map
          (fun resource ->
            let visible = "  " ^ resource in
            pad_line visible
              ("  " ^ styled theme.Tui_theme.text_muted resource))
          request.resources
      in
      let message_lines =
        match request.message with
        | Some message when String.trim message <> "" ->
            [ pad_line ("  " ^ message)
                ("  " ^ styled theme.Tui_theme.text_muted message) ]
        | _ -> []
      in
      let body =
        match footer.stage with
        | Mini_service.Always ->
            Mini_service.permission_always_lines ~action:request.action
              ~save:(Option.value request.save ~default:[ "*" ])
            |> List.map (fun line ->
                   pad_line ("  " ^ line)
                     ("  " ^ styled theme.Tui_theme.text_muted line))
        | Mini_service.Reject_stage ->
            let visible = "  " ^ footer.message in
            [ pad_line visible
                ("  " ^ styled theme.Tui_theme.text_base footer.message) ]
        | Mini_service.Permission -> []
      in
      let options = Mini_service.permission_options footer.stage in
      let option_visible =
        options
        |> List.map (fun option ->
               let label = Mini_service.permission_label option in
               if option = footer.selected then "› " ^ label else "  " ^ label)
        |> String.concat "  "
      in
      let options_line =
        if options = [] then []
        else
          [
            pad_line ("  " ^ option_visible)
              ("  "
              ^ (options
                 |> List.map (fun option ->
                        let label = Mini_service.permission_label option in
                        if option = footer.selected then
                          styled theme.Tui_theme.text_base ("› " ^ label)
                        else
                          styled theme.Tui_theme.text_muted ("  " ^ label))
                 |> String.concat "  "));
          ]
      in
      pad_line title (styled theme.Tui_theme.text_base title)
      :: resources @ message_lines @ body @ options_line

(* Keys while the permission footer is up. Left/right (and tab)
   cycle the options, return runs the selected option (always and
   reject first move to their confirm stages, permission.shared.ts),
   esc cancels the always stage back / opens the reject stage, and
   in the reject stage typing edits the feedback message and return
   sends the rejection. Ctrl+c rejects outright. *)
let step_permission state event =
  match state.permission with
  | None -> (state, Continue)
  | Some ({ footer; _ } as pending) ->
      let with_footer footer =
        { state with permission = Some { pending with footer } }
      in
      let reply reply =
        ({ state with permission = None }, Permission_reply reply)
      in
      if Tui_notty.is_ctrl 'c' event then
        match Mini_service.permission_reject footer with
        | Some r -> reply r
        | None -> (state, Continue)
      else
        match event with
        | `Key (`Escape, _) ->
            (with_footer (Mini_service.permission_escape footer), Continue)
        | `Key (`Arrow `Left, _) ->
            (with_footer (Mini_service.permission_shift footer (-1)), Continue)
        | `Key (`Arrow `Right, _) | `Key (`Tab, _) ->
            (with_footer (Mini_service.permission_shift footer 1), Continue)
        | _ when Tui_notty.is_return event -> (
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
        | `Key (`Backspace, _) when footer.stage = Mini_service.Reject_stage ->
            ( with_footer
                { footer with message = Tui.drop_last_char footer.message },
              Continue )
        | _ -> (
            match Tui_notty.text_of_event event with
            | Some text when footer.stage = Mini_service.Reject_stage ->
                (with_footer { footer with message = footer.message ^ text },
                 Continue)
            | _ -> (state, Continue))

(* --- key / terminal-event step --- *)

(* prompt/index.tsx: esc while running arms the interrupt hint,
   a second esc within 5s interrupts; the armed hint expires. *)
let interrupt_window_s = 5.

let step_term_event ?(now = Unix.gettimeofday ()) state
    (event : Tui_notty.term_event) =
  match state.permission with
  | Some _ -> (
      match event with
      | `Key _ as event -> step_permission state event
      | `Resize (width, height) ->
          let app, _ = Tui_notty.step_app state.app event in
          ignore (width, height);
          ({ state with app }, Continue)
      | _ -> (state, Continue))
  | None -> (
      match event with
      | `Key (`Escape, _) when state.phase = Running -> (
          match state.interrupt_armed_at with
          | Some armed when now -. armed <= interrupt_window_s ->
              ({ state with interrupt_armed_at = None }, Interrupt)
          | _ -> ({ state with interrupt_armed_at = Some now }, Continue))
      | _ ->
          let app, action = Tui_notty.step_app state.app event in
          let state = { state with app } in
          (match action with
           | Tui_notty.Continue -> (state, Continue)
           | Tui_notty.Exit -> (state, Exit)
           | Tui_notty.Command command -> (state, Command command)
           | Tui_notty.Submit prompt ->
               if state.phase = Running then
                 (* A second submit while a turn runs does not start
                    a parallel turn; queueing is the session layer's
                    job (mini runtime.queue), not this core's. *)
                 (state, Continue)
               else (begin_turn ~now state prompt, Submit prompt)))

(* Spinner tick (40ms cadence: knight-rider interval; braille
   frames render frame/2 for their 80ms cadence) and armed-hint
   expiry. The run loop calls this on its select timeout. *)
let tick ?(now = Unix.gettimeofday ()) state =
  let state =
    if state.phase = Running then { state with frame = state.frame + 1 }
    else state
  in
  match state.interrupt_armed_at with
  | Some armed when now -. armed > interrupt_window_s ->
      { state with interrupt_armed_at = None }
  | _ -> state

(* --- rendering --- *)

(* Full transcript body lines (routes/session scrollbox content):
   every history message plus the live turn, unsliced. The app
   layer windows these by its independent transcript scroll
   offset; [render_lines] below keeps the sticky-bottom slice. *)
let transcript_lines ?color ~width ~height state =
  let width = max 1 width and height = max 1 height in
  let tui = state.app.tui in
  let color = Option.value color ~default:tui.color_enabled in
  let history = Session.history tui.session in
  if history = [] && state.phase = Idle then
    (* home: logo + prompt, exactly the shell rendering *)
    Tui.render_lines ~color ~width ~height tui
    |> List.filteri (fun i _ -> i < max 0 (height - 6))
  else
    Tui_message.render_messages ~color ~theme:tui.theme
      ?model_name:
        (if tui.model_label <> "" then Some tui.model_label else None)
      ~thinking:(if tui.thinking_show then Tui_message.Show else Hide)
      ~tps:tui.tps_show
      ~expanded_groups:state.expanded_reasoning_groups
      ~frame:(state.frame / 2) ~width history
    @ (match live_message state with
       | None -> []
       | Some message ->
           (* live parts only; the agent/model footer settles
              with the completed message *)
           let lines =
             Tui_message.message_lines ~color ~theme:tui.theme
               ~thinking:
                 (if tui.thinking_show then Tui_message.Show else Hide)
               ~frame:(state.frame / 2) ~width message
           in
           (* no trailing spinner row: the only running animation
              outside thinking/tool headers is the prompt footer
              knight-rider (prompt/index.tsx) *)
           List.filteri (fun i _ -> i < List.length lines - 1) lines)

(* Windowed session body: [Tui.pad width ""] :: transcript,
   sliced to [height] by [offset] (None = sticky bottom) and
   padded when short. Only visible history lines are
   concatenated, so frame cost stays flat as history grows. *)
let transcript_body_window ?color ~width ~height ~offset state =
  let width = max 1 width and height = max 0 height in
  let tui = state.app.tui in
  let color = Option.value color ~default:tui.color_enabled in
  let history = Session.history tui.session in
  let live =
    match live_message state with
    | None -> []
    | Some message ->
        let lines =
          Tui_message.message_lines ~color ~theme:tui.theme
            ~thinking:(if tui.thinking_show then Tui_message.Show else Hide)
            ~frame:state.frame ~width message
        in
        List.filteri (fun i _ -> i < List.length lines - 1) lines
        @ [
            "   "
            ^ Tui_message.spinner_line ~color ~theme:tui.theme
                ~frame:state.frame "";
          ]
  in
  (* ask for a window covering the whole body height from the
     history, then merge the (small) live tail and re-slice:
     total = 1 pad + history_total + live_len *)
  let hist_total, _, hist_window =
    Tui_message.render_messages_window ~color ~theme:tui.theme
      ?model_name:
        (if tui.model_label <> "" then Some tui.model_label else None)
      ~thinking:(if tui.thinking_show then Tui_message.Show else Hide)
      ~tps:tui.tps_show
      ~expanded_groups:state.expanded_reasoning_groups ~frame:state.frame
      ~width ~height:(height + List.length live)
      ~offset:
        (match offset with
         | None -> None
         | Some offset -> Some (max 0 (offset - 1)))
      history
  in
  let total = 1 + hist_total + List.length live in
  let max_offset = max 0 (total - height) in
  let offset =
    match offset with
    | None -> max_offset
    | Some offset -> max 0 (min offset max_offset)
  in
  (* hist_window starts at max 0 (offset-1) clamped to its own
     bottom; rebuild the exact slice from pad+window+live when
     the window reaches the tail, else it is already exact *)
  let assembled =
    if offset = 0 then Tui.pad width "" :: (hist_window @ live)
    else hist_window @ live
  in
  let drop =
    if offset = 0 then 0
    else
      (* hist_window may start before offset-1 when clamped at
         the history bottom (live tail pushes total past it) *)
      let hist_start =
        min (max 0 (offset - 1)) (max 0 (hist_total - (height + List.length live)))
      in
      offset - 1 - hist_start
  in
  let visible =
    assembled
    |> List.filteri (fun i _ -> i >= drop && i < drop + height)
  in
  visible
  @ List.init (max 0 (height - List.length visible)) (fun _ ->
        Tui.pad width "")

let render_lines ?color ~width ~height state =
  let width, height = Tui_util.clamp_terminal_size width height in
  let tui = state.app.tui in
  let color = Option.value color ~default:tui.color_enabled in
  match state.app.dialog with
  | Some dialog -> Tui_dialog.render_lines ~width ~height dialog
  | None ->
      let body = transcript_lines ~color ~width ~height state in
      let bottom =
        match state.permission with
        | Some _ -> permission_lines ~color ~width state
        | None ->
            Tui.prompt_lines ~color ~width tui
            @ [
                (if state.phase = Running then
                   let hint =
                     Tui_message.interrupt_hint ~color ~theme:tui.theme
                       ~armed:(state.interrupt_armed_at <> None) ()
                   in
                   " "
                   ^ Tui_message.knight_rider_line ~color ~theme:tui.theme
                       ~frame:state.frame ~fg:(Tui.agent_color tui) ()
                   ^ " " ^ hint
                   ^ String.make
                       (max 0
                          (width - 10
                          - Tui.text_width
                              (if state.interrupt_armed_at <> None then
                                 "esc again to interrupt"
                               else "esc interrupt")))
                       ' '
                 else Tui.footer_line ~color ~width tui);
              ]
      in
      let body_height = max 0 (height - List.length bottom) in
      let body =
        let len = List.length body in
        if len > body_height then
          List.filteri (fun i _ -> i >= len - body_height) body
        else body @ List.init (body_height - len) (fun _ -> Tui.pad width "")
      in
      body @ bottom

let image_of_state state =
  Tui_notty.image_of_lines
    (render_lines ~width:state.app.width ~height:state.app.height state)

let cursor_of_state state =
  if state.permission <> None then None
  else Tui_notty.cursor_of_app state.app

(* --- synchronous drive (mock transport in tests) --- *)

exception Interrupted

(* Run one turn to completion. [on_render] fires after begin, after
   every stream event and after settle, so a caller can redraw the
   live message exactly as events arrive. [ask] answers permission
   requests raised during the turn: the footer is put up (and
   rendered) before [ask] is consulted, and cleared with its reply.
   [poll_interrupt], when given, is consulted after every event;
   returning true aborts the transport and settles interrupted. *)
let drive ?(on_render = fun _ -> ()) ?(ask = fun _ -> (Permission.Reject, None))
    ?(poll_interrupt = fun _ -> false) ~transport state prompt =
  let state = ref (begin_turn state prompt) in
  on_render !state;
  let request = request_of_prompt !state prompt in
  let interrupted = ref false in
  let on_event event =
    state := on_turn_event !state event;
    on_render !state;
    if poll_interrupt !state then begin
      interrupted := true;
      raise Interrupted
    end
  in
  (* Permission asks during the turn go through the footer state;
     transports/tool loops that need one call this via [ask]. *)
  let ask_with_footer permission_request =
    state := request_permission !state permission_request;
    on_render !state;
    let reply = ask permission_request in
    state := { !state with permission = None };
    on_render !state;
    reply
  in
  let result =
    try transport request on_event ask_with_footer
    with Interrupted -> Error "interrupted"
  in
  if !interrupted then begin
    state := interrupt_turn !state;
    on_render !state;
    (!state, Error "interrupted")
  end
  else
    match result with
    | Error message ->
        let state, _ = fail_turn !state message in
        on_render state;
        (state, Error message)
    | Ok () ->
        let state, error = finish_turn !state in
        on_render state;
        (match error with
         | Some message -> (state, Error message)
         | None -> (state, Ok ()))

(* Adapt a Provider_transport stream to [transport]: the caller
   builds the provider request (url/body/auth) from our [request],
   so credentials never pass through this module. *)
let transport_of_provider ~build ~stream prompt_request on_event _ask =
  match stream (build prompt_request) ~on_event with
  | Ok _ -> Ok ()
  | Error (e : Provider_transport.error) ->
      set_structured_error
        (Some
           (Message.normalize_error
              {
                Message.type_ = e.problem;
             message = e.message;
             status = e.status;
             retryAfterMs =
               (match e.problem with
                | "quota" | "rate-limit" | "internal" -> e.retry_after_ms
                | _ -> None);
              }));
      Error e.message

(* --- terminal run loop --- *)

(* Idle: block on terminal events. Submit starts a turn driven
   synchronously; between stream events the keyboard is polled
   non-blockingly so esc can arm/confirm the interrupt, and the
   spinner frame advances per event. A turn with no events for a
   long stretch therefore does not animate or take esc until the
   next event arrives; the service-backed loop (SSE + select over
   both fds) replaces this at the cli wiring segment. *)
let run ?agent ?model ?provider ?variant ?directory ?theme ?color_enabled
    ?(on_command = fun _ -> true) ~transport session =
  let directory =
    match directory with Some d -> d | None -> Sys.getcwd ()
  in
  if not (Unix.isatty Unix.stdin) then begin
    let tui =
      Tui.create ?agent ?model ?provider ?variant ~directory ?theme
        ?color_enabled session
    in
    let state = ref (create tui) in
    let rec lines () =
      match input_line stdin with
      | exception End_of_file -> 0
      | line ->
          let text = String.trim line in
          if text <> "" then begin
            Session.add_user session text;
            let next, _ = drive ~transport !state text in
            state := next
          end;
          lines ()
    in
    lines ()
  end
  else begin
    let tui =
      Tui.create ?agent ?model ?provider ?variant ~directory ?theme
        ?color_enabled session
    in
    let term = Tui_notty.create_term () in
    let width, height = Notty_unix.Term.size term in
    let state = ref (create ~width ~height tui) in
    let draw () =
      Notty_unix.Term.image term (image_of_state !state);
      Notty_unix.Term.cursor term (cursor_of_state !state)
    in
    let cleanup () = Tui_notty.release_term term in
    (try
       let rec loop () =
         draw ();
         let event = Notty_unix.Term.event term in
         let next, action = step_term_event !state event in
         state := next;
         match action with
         | Exit -> ()
         | Continue | Interrupt | Permission_reply _ -> loop ()
         | Command command -> if on_command command then loop ()
         | Submit prompt ->
             let poll_interrupt _ =
               if Notty_unix.Term.pending term then begin
                 let event = Notty_unix.Term.event term in
                 let next, action = step_term_event !state event in
                 state := next;
                 action = Interrupt
               end
               else false
             in
             let next, _ =
               drive
                 ~on_render:(fun s ->
                   state := s;
                   draw ())
                 ~poll_interrupt ~transport !state prompt
             in
             state := next;
             loop ()
       in
       loop ()
     with e ->
       cleanup ();
       raise e);
    cleanup ();
    0
  end
