open Ocaml_opencode_lib
module L = Mini_live

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let render state =
  String.concat "\n" (L.render_lines ~width:80 ~height:24 state)

let finish_event =
  Turn.Finish
    {
      finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
      usage = None;
      native = None;
    }

let text_delta text = Turn.Text_delta { id = "t1"; text; native = None }

let options =
  {
    Mini.default_options with
    model = Some "anthropic/claude";
    directory = "/work";
    version = "2.5.1";
  }

let () =
  (* one real turn: submit -> streaming scrollback -> settled *)
  let session = Session.create "ses_live" in
  let frames = ref [] in
  let transport _request emit _ask =
    emit (Turn.Step_start { index = 0 });
    emit (Turn.Reasoning_delta { id = "r1"; text = "thinking"; native = None });
    emit (text_delta "Hello ");
    emit (text_delta "world");
    emit finish_event;
    Ok ()
  in
  let state, action =
    L.run ~on_frame:(fun s -> frames := render s :: !frames)
      (L.create ~options session) transport "hi there"
  in
  assert (action = L.Submit "hi there");
  assert (not (L.is_running state));
  let final = render state in
  assert (contains final "› hi there");
  assert (contains final "Thinking: thinking");
  assert (contains final "Hello world");
  assert (contains final "build");
  (* an intermediate frame showed the partial stream *)
  assert (List.exists (fun frame -> contains frame "Hello") !frames);
  assert (Session.count session = 2);
  (* queue: ordinary prompt admitted while a turn runs, promoted after *)
  let session = Session.create "ses_queue" in
  let state, action = L.submit_text (L.create ~options session) "first" in
  assert (action = L.Submit "first" && L.is_running state);
  let state, action = L.submit_text state "second" in
  assert (action = L.Queued Mini_service.Queue);
  assert (L.pending_count state = 1);
  assert (contains (render state) "1 pending");
  let state = L.on_turn_event state (text_delta "one") in
  let state = L.on_turn_event state finish_event in
  let state, next, error = L.finish_turn state in
  assert (error = None);
  assert (match next with Some p -> p.Mini_service.text = "second" | None -> false);
  assert (L.pending_count state = 0 && L.is_running state);
  assert (contains (render state) "› second");
  let state = L.on_turn_event state (text_delta "two") in
  let state = L.on_turn_event state finish_event in
  let state, next, _ = L.finish_turn state in
  assert (next = None && not (L.is_running state));
  assert (contains (render state) "one" && contains (render state) "two");
  (* steer/cancel pending *)
  let state, _ = L.submit_text state "third" in
  let state, _ = L.submit_text state "fourth" in
  let pending_id = (List.hd state.L.pending).Mini_service.message_id in
  let state = L.steer_pending state pending_id in
  assert (
    (List.hd state.L.pending).Mini_service.delivery = Mini_service.Steer);
  let state = L.cancel_pending state pending_id in
  assert (L.pending_count state = 0);
  (* shell cannot queue behind a running turn: local FIFO + notice *)
  let state, action = L.submit_text state ~shell:true "git status" in
  assert (action = L.Enqueued);
  assert (contains (render state) Mini_service.cannot_queue_status);
  let state = L.on_turn_event state finish_event in
  let state, next, _ = L.finish_turn state in
  assert (match next with Some p -> p.Mini_service.shell | None -> false);
  assert (contains (render state) "› git status");
  (* permission blocker replaces the footer during ask *)
  let session = Session.create "ses_perm" in
  let seen_footer = ref "" in
  let transport _request emit ask =
    let request =
      Permission.make_request ~session_id:"ses_perm" ~action:"edit"
        ~resources:[ "src/main.ml" ] ()
    in
    let reply, _ = ask request in
    assert (reply = Permission.Once);
    emit (text_delta "edited");
    emit finish_event;
    Ok ()
  in
  let ask _request = (Permission.Once, None) in
  let state, _ =
    L.run ~ask
      ~on_frame:(fun s ->
        if L.awaiting_blocker s then seen_footer := render s)
      (L.create ~options session) transport "edit it"
  in
  assert (contains !seen_footer "Permission required: edit");
  assert (contains !seen_footer "src/main.ml");
  assert (contains !seen_footer "Allow once");
  assert (contains !seen_footer "awaiting permission");
  assert (contains (render state) "edited");
  (* permission key step: right + enter opens always stage, esc back *)
  let request =
    Permission.make_request ~session_id:"ses_perm" ~action:"shell"
      ~resources:[ "ls" ] ~save:[ "ls *" ] ()
  in
  let state = L.request_permission state request in
  let state, action = L.step_key state Mini.Right in
  assert (action = L.Continue);
  let state, action = L.step_key state Mini.Enter in
  assert (action = L.Continue);
  assert (contains (render state) "always allow");
  let state, _ = L.step_key state Mini.Escape in
  assert (contains (render state) "Allow once");
  let state, _ = L.step_key state Mini.Left in
  let state, action = L.step_key state Mini.Enter in
  (match action with
   | L.Permission_reply reply -> assert (reply.decision = Permission.Once)
   | _ -> assert false);
  assert (not (L.awaiting_blocker state));
  (* form blocker: footer view, pick answer, reply *)
  let form : Mini_service.form =
    {
      id = "form_1";
      session_id = "ses_perm";
      fields =
        [
          Mini_service.form_field ~key:"color" ~title:"Pick a color"
            ~options:
              [
                { Mini_service.value = "red"; label = "Red"; description = None };
                {
                  Mini_service.value = "blue";
                  label = "Blue";
                  description = None;
                };
              ]
            Mini_service.F_string;
        ];
    }
  in
  let state, unsupported = L.request_form state form in
  assert (unsupported = None);
  assert (contains (render state) "awaiting form");
  assert (contains (render state) "Red");
  let state, _ = L.step_key state Mini.Down in
  let _state, action = L.step_key state Mini.Enter in
  (match action with
   | L.Form_reply reply ->
       assert (reply.answer = [ ("color", Mini_service.Str "blue") ])
   | _ -> assert false);
  (* transport error settles an error entry, phase back to idle *)
  let session = Session.create "ses_err" in
  let transport _request emit _ask =
    emit (text_delta "partial");
    Error "provider exploded"
  in
  let state, _ = L.run (L.create ~options session) transport "boom" in
  assert (not (L.is_running state));
  assert (state.L.last_error = Some "provider exploded");
  assert (contains (render state) "partial");
  (* interrupt settles partial content *)
  let session = Session.create "ses_int" in
  let state, _ = L.submit_text (L.create ~options session) "long task" in
  let state = L.on_turn_event state (text_delta "working") in
  let state, next = L.interrupt_turn state in
  assert (next = None && not (L.is_running state));
  assert (contains (render state) "working");
  assert (state.L.last_error = Some "Step interrupted");
  (* key step: typing then enter submits through the queue decision *)
  let session = Session.create "ses_keys" in
  let state = L.create ~options session in
  let state, _ = L.step_key state (Mini.Char "h") in
  let state, _ = L.step_key state (Mini.Char "i") in
  let state, action = L.step_key state Mini.Enter in
  assert (action = L.Submit "hi" && L.is_running state);
  (* exit command closes the queue *)
  let session = Session.create "ses_exit" in
  let _state, action =
    L.submit_text (L.create ~options session) "/exit"
  in
  assert (action = L.Exit);
  print_endline "test_mini_live ok"
