(* par43: TUI interaction combinations vs original v2.5.1.
   Permission/form pending are per session (routes/session
   permissions()/forms()), tab bindings are global-mode
   (app.tsx), the dialog stack is app-level (ui/dialog.tsx),
   selection keys intercept at priority 101 (app.tsx), scroll
   anchors are per tab (context/session-tabs.tsx). *)

open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("test_par43: " ^ name)

let contains needle lines =
  List.exists
    (fun line ->
      let n = String.length needle and m = String.length line in
      let rec go i =
        i + n <= m && (String.sub line i n = needle || go (i + 1))
      in
      go 0)
    lines

let session_with title text =
  let session = Session.create_new ~title () in
  Session.add_user session text;
  session

let state_of a b =
  let tui =
    Tui.create ~agent:"build" ~model:"m0" ~provider:"p0"
      ~directory:"/tmp/proj" ~color_enabled:false a
  in
  let state = Tui_app.create ~width:120 ~height:36 tui in
  {
    state with
    Tui_app.tabs =
      Tui_sidebar.create_tabs
        [
          Tui_sidebar.make_tab ~title:"Alpha" (Session.id a);
          Tui_sidebar.make_tab ~title:"Beta" (Session.id b);
        ]
        (Session.id a);
  }

let lines state =
  Tui_app.render_lines ~color:false ~width:120 ~height:36 state

let key event state = Tui_app.step_term_event state event
let ctrl_tab = `Key (`Tab, [ `Ctrl ])
let esc = `Key (`Escape, [])
let enter = `Key (`Enter, [])

let permission_request session_id =
  Permission.make_request ~session_id ~action:"bash"
    ~resources:[ "ls" ] ~save:[ "ls *" ]
    ~tool_input:(Message.Object [ ("command", Message.String "ls") ])
    ()

let () =
  let a = session_with "Alpha" "first question" in
  let b = session_with "Beta" "second question" in

  (* --- permission pending: switch hides, return re-shows --- *)
  let state = state_of a b in
  let state =
    Tui_app.request_permission state (permission_request (Session.id a))
  in
  check "permission shown in owner"
    (contains "Permission required" (lines state));
  let state_b = Tui_app.switch_session state b in
  check "permission hidden in other tab"
    (not (contains "Permission required" (lines state_b)));
  check "permission still pending"
    (Tui_app.visible_permission state_b = None
    && state_b.live.Tui_live.permission <> None);
  (* typing in the other tab goes to its prompt, not the footer *)
  let state_b, _ = key (`Key (`ASCII 'x', [])) state_b in
  check "other tab typing reaches prompt"
    (state_b.input.Tui_input.text = "x");
  let state_a = Tui_app.switch_session state_b a in
  check "permission re-shown on return"
    (contains "Permission required" (lines state_a));
  (* esc in owner still rejects *)
  let _state, action = key esc state_a in
  check "esc rejects in owner"
    (match action with
     | Tui_app.Permission_reply reply ->
         reply.decision = Permission.Reject
     | _ -> false);

  (* --- global tab key under permission / dialog / panel --- *)
  let state, action = key ctrl_tab state_a in
  check "ctrl+tab switches under permission"
    (match action with
     | Tui_app.Activate_session id -> id = Session.id b
     | _ -> false);
  ignore state;
  let state = state_of a b in
  let state, _ = Tui_app.dispatch_command state "command.palette.show" in
  check "palette open" (state.dialog <> None);
  let state, action = key ctrl_tab state in
  check "ctrl+tab switches under dialog"
    (match action with
     | Tui_app.Activate_session id -> id = Session.id b
     | _ -> false);
  (* dialog stack survives the switch (app-level overlay) *)
  let state_b = Tui_app.switch_session state b in
  check "dialog survives tab switch" (state_b.dialog <> None);
  check "dialog cursor wins over permission"
    (Tui_app.cursor_of_state
       (Tui_app.request_permission state_b
          (permission_request (Session.id b)))
     <> None);
  (* esc closes the dialog, not the permission under it *)
  let state =
    Tui_app.request_permission state_b (permission_request (Session.id b))
  in
  let state, action = key esc state in
  check "esc closes dialog first"
    (state.dialog = None && action = Tui_app.Continue);
  check "permission still pending under closed dialog"
    (contains "Permission required" (lines state));

  (* --- leader dialog from permission, palette from permission --- *)
  for i = 1 to 60 do
    Session.add_user a (Printf.sprintf "history %d" i)
  done;
  let state = state_of a b in
  let state =
    Tui_app.request_permission state (permission_request (Session.id a))
  in
  let state, _ = key (`Key (`ASCII 'x', [ `Ctrl ])) state in
  let state, _ = key (`Key (`ASCII 'm', [])) state in
  check "leader+m opens model dialog over permission"
    (state.dialog <> None);
  let state, _ = key esc state in
  check "back to permission after dialog"
    (state.dialog = None
    && contains "Permission required" (lines state));
  let state, _ = key (`Key (`ASCII 'p', [ `Ctrl ])) state in
  check "ctrl+p palette over permission" (state.dialog <> None);
  let state, _ = key esc state in
  (* scroll keys reach the transcript while permission pends *)
  let state, _ = key (`Key (`Page `Up, [])) state in
  check "pageup scrolls under permission"
    (state.transcript_offset <> None);

  (* --- wheel + tab click fall through the permission footer --- *)
  let state = state_of a b in
  for i = 1 to 60 do
    Session.add_user a (Printf.sprintf "line %d" i)
  done;
  let state =
    Tui_app.request_permission state (permission_request (Session.id a))
  in
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Press (`Scroll `Up), (10, 5), []))
  in
  check "wheel scrolls under permission"
    (state.transcript_offset <> None);

  (* --- permission before form when both pend --- *)
  let view =
    Form_present.create_view ~title:"Pick"
      ~fields:
        [
          {
            Form_present.key = "color";
            title = Some "color";
            description = Some "Question color";
            type_ = "string";
            required = true;
            custom = true;
            default = None;
            options = [ ("red", "Red", None) ];
          };
        ]
  in
  let state = Tui_app.set_form_prompt state (Some view) in
  check "permission renders before form"
    (contains "Permission required" (lines state)
    && not (contains "Type your own answer" (lines state)));

  (* --- per-tab scroll stash/restore --- *)
  let state = state_of a b in
  let state = { state with Tui_app.transcript_offset = Some 7 } in
  let state_b = Tui_app.switch_session state b in
  check "other tab starts at its own scroll"
    (state_b.transcript_offset = None);
  let state_b = { state_b with Tui_app.transcript_offset = Some 3 } in
  let state_a = Tui_app.switch_session state_b a in
  check "scroll restored on return" (state_a.transcript_offset = Some 7);
  let state_b = Tui_app.switch_session state_a b in
  check "second tab scroll restored" (state_b.transcript_offset = Some 3);

  (* --- selection keys intercept above dialog --- *)
  let state = state_of a b in
  let state, _ = Tui_app.dispatch_command state "command.palette.show" in
  let state =
    { state with Tui_app.text_selection = Some ((2, 2), (8, 2)) }
  in
  let state, _ = key esc state in
  check "esc clears selection before dialog"
    (state.text_selection = None && state.dialog <> None);
  let state, _ = key esc state in
  check "second esc closes dialog" (state.dialog = None);

  (* --- paste routing: permission / panel / form --- *)
  let state = state_of a b in
  let state =
    Tui_app.request_permission state (permission_request (Session.id a))
  in
  (* reject stage is child-only; root esc rejects, so use the
     live footer directly for the paste target check *)
  let live =
    match state.live.Tui_live.permission with
    | Some pending ->
        {
          state.live with
          Tui_live.permission =
            Some
              {
                pending with
                footer =
                  {
                    pending.footer with
                    stage = Mini_service.Reject_stage;
                  };
              };
        }
    | None -> state.live
  in
  let state = { state with live } in
  let state, _ = Tui_app.step_term_event state (`Paste `Start) in
  let state, _ = key (`Key (`ASCII 'n', [])) state in
  let state, _ = key enter state in
  let state, _ = key (`Key (`ASCII 'o', [])) state in
  let state, action = Tui_app.step_term_event state (`Paste `End) in
  check "paste newline does not confirm reject"
    (action = Tui_app.Continue);
  check "paste lands in reject message"
    (match state.live.Tui_live.permission with
     | Some pending -> pending.footer.message = "n o"
     | None -> false);
  check "paste does not reach hidden prompt"
    (state.input.Tui_input.text = "");

  (* rename panel paste inserts at cursor, not the prompt *)
  let state = state_of a b in
  let state, _ = Tui_app.dispatch_command state "session.rename" in
  let state =
    { state with Tui_app.rename_text = "ab"; rename_cursor = 1 }
  in
  let state, _ = Tui_app.step_term_event state (`Paste `Start) in
  let state, _ = key (`Key (`ASCII 'X', [])) state in
  let state, _ = Tui_app.step_term_event state (`Paste `End) in
  check "paste into rename panel" (state.rename_text = "aXb");
  check "rename paste spares prompt" (state.input.Tui_input.text = "");

  (* --- stale autocomplete hidden under permission --- *)
  let state = state_of a b in
  let state, _ = Tui_app.step_input state (Tui_input.Char "/zzz") in
  let state =
    Tui_app.request_permission state (permission_request (Session.id a))
  in
  check "autocomplete not over permission"
    (not (contains "No matching commands" (lines state)));

  (* --- busy steer + queue + tab switch keeps entries tagged --- *)
  let state = state_of a b in
  let state, _ = Tui_app.submit_prompt state "first" in
  let state, _ = Tui_app.submit_prompt state "steer me" in
  let state_b = Tui_app.switch_session state b in
  check "steer row hidden in other tab"
    (not (contains "steer me" (lines state_b)));
  let state_a = Tui_app.switch_session state_b a in
  check "steer row back in owner tab" (contains "steer me" (lines state_a));

  print_endline "test_par43 ok"
