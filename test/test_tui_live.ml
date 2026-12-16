open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let render state =
  Tui_live.render_lines ~color:false ~width:80 ~height:24 state
  |> String.concat "\n"

let decode_one bytes =
  let filter = Notty.Unescape.create () in
  let b = Bytes.of_string bytes in
  Notty.Unescape.input filter b 0 (Bytes.length b);
  Notty.Unescape.input filter b 0 0;
  match Notty.Unescape.next filter with
  | #Notty.Unescape.event as event -> event
  | _ -> assert false

let esc = decode_one "\027"
let enter = decode_one "\r"
let right = decode_one "\027[C"

let finish_event =
  Turn.Finish
    {
      finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
      usage = None;
      native = None;
    }

let make_state () =
  let session = Session.create_new () in
  let tui =
    Tui.create ~model:"test-model" ~provider:"test" ~directory:"/tmp"
      ~color_enabled:false session
  in
  (session, Tui_live.create ~width:80 ~height:24 tui)

let () =
  (* submit starts a turn; streaming events drive the live render *)
  let session, state = make_state () in
  let state, action =
    Tui_live.step_term_event state
      (`Key (`ASCII 'h', []))
  in
  assert (action = Tui_live.Continue);
  let state, action =
    Tui_live.step_term_event state
      (`Key (`ASCII 'i', []))
  in
  assert (action = Tui_live.Continue);
  let state, action = Tui_live.step_term_event state enter in
  assert (action = Tui_live.Submit "hi");
  assert (Tui_live.is_running state);
  assert (contains (render state) "hi");
  assert (contains (render state) "esc interrupt");
  (* second submit while running does not start a parallel turn *)
  let _, action = Tui_live.step_term_event state enter in
  assert (action = Tui_live.Continue);
  (* reasoning + text deltas render live, spinner present *)
  let state =
    Tui_live.on_turn_event state
      (Turn.Reasoning_delta { id = "r1"; text = "thinking"; native = None })
  in
  let state =
    Tui_live.on_turn_event state
      (Turn.Text_delta { id = "t1"; text = "Hello "; native = None })
  in
  let state =
    Tui_live.on_turn_event state
      (Turn.Text_delta { id = "t1"; text = "world"; native = None })
  in
  let live = render state in
  assert (contains live "Hello world");
  assert (contains live (Tui_message.spinner_frame 0));
  (* tick advances the spinner frame *)
  let state = Tui_live.tick state in
  assert (contains (render state) (Tui_message.spinner_frame 1));
  (* finish settles the assistant message with footer *)
  let state = Tui_live.on_turn_event state finish_event in
  let state, error = Tui_live.finish_turn state in
  assert (error = None);
  assert (not (Tui_live.is_running state));
  assert (Session.count session = 2);
  let settled = render state in
  assert (contains settled "Hello world");
  assert (contains settled "Build");
  assert (contains settled "ctrl+p commands");

  (* two-stage esc interrupt within the window *)
  let session, state = make_state () in
  Session.add_user session "go";
  let state = Tui_live.begin_turn ~now:100. state "go" in
  let state =
    Tui_live.on_turn_event state
      (Turn.Text_delta { id = "t1"; text = "partial"; native = None })
  in
  let state, action = Tui_live.step_term_event ~now:101. state esc in
  assert (action = Tui_live.Continue);
  assert (contains (render state) "esc again to interrupt");
  let state, action = Tui_live.step_term_event ~now:103. state esc in
  assert (action = Tui_live.Interrupt);
  let state = Tui_live.interrupt_turn state in
  assert (not (Tui_live.is_running state));
  assert (contains (render state) "partial");
  assert (contains (render state) "interrupted");
  (* armed hint expires after 5s: esc re-arms instead of interrupting *)
  let _, state = make_state () in
  let state = Tui_live.begin_turn ~now:100. state "go" in
  let state, _ = Tui_live.step_term_event ~now:101. state esc in
  let state = Tui_live.tick ~now:107. state in
  assert (not (contains (render state) "again"));
  let _, action = Tui_live.step_term_event ~now:107. state esc in
  assert (action = Tui_live.Continue);

  (* permission footer: cycle, always confirm stage, reply *)
  let _, state = make_state () in
  let state = Tui_live.begin_turn state "go" in
  let request =
    Permission.make_request ~session_id:"ses_test" ~action:"edit"
      ~resources:[ "src/main.ml" ] ~save:[ "src/*" ] ()
  in
  let state = Tui_live.request_permission state request in
  assert (Tui_live.awaiting_permission state);
  let footer = render state in
  assert (contains footer "Permission required: edit");
  assert (contains footer "src/main.ml");
  assert (contains footer "› Allow once");
  assert (contains footer "Always allow");
  assert (contains footer "Reject");
  let state, action = Tui_live.step_term_event state right in
  assert (action = Tui_live.Continue);
  assert (contains (render state) "› Always allow");
  let state, action = Tui_live.step_term_event state enter in
  assert (action = Tui_live.Continue);
  assert (contains (render state) "always allow the following patterns");
  assert (contains (render state) "- src/*");
  assert (contains (render state) "› Confirm");
  (* esc cancels back to the option stage *)
  let state, _ = Tui_live.step_term_event state esc in
  assert (contains (render state) "› Always allow");
  let state, _ = Tui_live.step_term_event state enter in
  let state, action = Tui_live.step_term_event state enter in
  (match action with
   | Tui_live.Permission_reply reply ->
       assert (reply.decision = Permission.Always);
       assert (reply.request_id = request.id)
   | _ -> assert false);
  assert (not (Tui_live.awaiting_permission state));
  (* reject stage collects feedback *)
  let state = Tui_live.request_permission state request in
  let state, _ = Tui_live.step_term_event state right in
  let state, _ = Tui_live.step_term_event state right in
  assert (contains (render state) "› Reject");
  let state, _ = Tui_live.step_term_event state enter in
  let state, _ =
    Tui_live.step_term_event state (`Key (`ASCII 'n', []))
  in
  let state, _ =
    Tui_live.step_term_event state (`Key (`ASCII 'o', []))
  in
  assert (contains (render state) "no");
  let _, action = Tui_live.step_term_event state enter in
  (match action with
   | Tui_live.Permission_reply reply ->
       assert (reply.decision = Permission.Reject);
       assert (reply.message = Some "no")
   | _ -> assert false);

  (* mock transport drive: renders per event, permission ask mid-turn *)
  let session, state = make_state () in
  Session.add_user session "edit it";
  let renders = ref [] in
  let asked = ref false in
  let transport _request emit ask =
    emit (Turn.Step_start { index = 0 });
    emit
      (Turn.Tool_call
         {
           id = "call1";
           name = "edit";
           namespace = None;
           input = Message.Object [];
           providerExecuted = None;
           native = None;
         });
    let reply, _ = ask request in
    asked := reply = Permission.Once;
    emit (Turn.Text_delta { id = "t1"; text = "done"; native = None });
    emit finish_event;
    Ok ()
  in
  let state, result =
    Tui_live.drive
      ~on_render:(fun s -> renders := render s :: !renders)
      ~ask:(fun _ -> (Permission.Once, None))
      ~transport state "edit it"
  in
  assert (result = Ok ());
  assert (!asked);
  assert (not (Tui_live.is_running state));
  assert (contains (render state) "done");
  (* some intermediate render showed the permission footer *)
  assert (List.exists (fun r -> contains r "Permission required") !renders);
  (* and some intermediate render showed the spinner + esc hint *)
  assert (List.exists (fun r -> contains r "esc interrupt") !renders);

  (* transport failure and missing finish settle with error *)
  let _, state = make_state () in
  let state, result =
    Tui_live.drive
      ~transport:(fun _ _ _ -> Error "boom")
      state "go"
  in
  assert (result = Error "boom");
  assert (contains (render state) "Error: boom");
  let _, state = make_state () in
  let state, result =
    Tui_live.drive
      ~transport:(fun _ emit _ ->
        emit (Turn.Text_delta { id = "t1"; text = "x"; native = None });
        Ok ())
      state "go"
  in
  assert (result = Error "The stream ended without a finish event.");
  assert (contains (render state) "stream ended without a finish");

  (* poll_interrupt aborts the transport and settles interrupted *)
  let _, state = make_state () in
  let state, result =
    Tui_live.drive
      ~poll_interrupt:(fun _ -> true)
      ~transport:(fun _ emit _ ->
        emit (Turn.Text_delta { id = "t1"; text = "part"; native = None });
        emit (Turn.Text_delta { id = "t1"; text = "never"; native = None });
        Ok ())
      state "go"
  in
  assert (result = Error "interrupted");
  assert (contains (render state) "part");
  assert (not (contains (render state) "never"));
  assert (contains (render state) "interrupted");

  print_endline "test_tui_live ok"
