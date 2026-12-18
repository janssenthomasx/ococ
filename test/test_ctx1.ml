open Ocaml_opencode_lib

(* Context cross-talk matrix: every TUI session-lifecycle
   transition, simulated with a capturing mock transport.
   Invariant per scenario: the request history contains only the
   current session's messages, the new prompt exactly once, and
   the reply lands on that same session. *)

let texts session = List.map Message.text_of (Session.history session)

let count needle list =
  List.length (List.filter (fun text -> text = needle) list)

type captured = {
  session_id : string;
  prompt : string;
  history : string list;
  agent : string;
  model : string;
}

let reply_events emit prompt =
  emit
    (Turn.Text_delta
       { id = "t1"; text = "reply:" ^ prompt; native = None });
  emit
    (Turn.Finish
       {
         finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
         usage = None;
         native = None;
       })

let transport captured (request : Tui_live.request) emit _ask =
  captured :=
    {
      session_id = request.session_id;
      prompt = request.prompt;
      history = texts request.session;
      agent = request.agent;
      model = request.model.Message.id;
    }
    :: !captured;
  reply_events emit request.prompt;
  Ok ()

let make_state ?(agent = "build") ?(model = "model-a")
    ?(provider = "prov-a") session =
  let tui =
    Tui.create ~agent ~model ~provider ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  Tui_app.create ~width:120 ~height:40 tui
  |> fun state ->
  Tui_app.set_candidates state
    { Tui_input.no_candidates with commands = Tui_slash.completion_options () }

let session_with ~projectID pairs =
  let session =
    Session.create_new ~projectID
      ~location:{ Session.directory = "/tmp/proj"; workspaceID = None }
      ()
  in
  List.iter
    (fun (user, assistant) ->
      Session.add_user session user;
      ignore
        (Session.add_message session
           (Message.assistant ~agent:"build"
              ~model:
                {
                  Message.id = "model-a";
                  providerID = "prov-a";
                  variant = None;
                }
              ~finish:"stop" ~time_completed:(Message.now_ms ())
              [ Message.Text { text = assistant; native = None } ])))
    pairs;
  session

(* submit + drive one prompt, asserting the captured request *)
let ask captured state prompt =
  (* enter clears the composer before submit_prompt runs *)
  let state =
    {
      state with
      Tui_app.input =
        Tui_input.create ~width:state.Tui_app.input.Tui_input.width ();
    }
  in
  let state, action = Tui_app.submit_prompt state prompt in
  assert (action = Tui_app.Submit prompt);
  let state, result =
    Tui_app.drive ~transport:(transport captured) state prompt
  in
  assert (result = Ok ());
  state

let last captured = List.hd !captured

let () =
  (* --- /clear, /new, session.new, repeated clear --- *)
  let old =
    session_with ~projectID:"proj-1"
      [ ("evaluate codebase", "Engineering Assessment") ]
  in
  let captured = ref [] in
  let state = make_state old in
  let state, _ = Tui_app.submit_prompt state "/clear" in
  let fresh = (Tui_app.tui state).Tui.session in
  assert (Session.id fresh <> Session.id old);
  assert (fresh.Session.projectID = "proj-1");
  let state = ask captured state "what model are you?" in
  assert ((last captured).session_id = Session.id fresh);
  assert ((last captured).history = [ "what model are you?" ]);
  assert (texts fresh = [ "what model are you?"; "reply:what model are you?" ]);
  assert (texts old = [ "evaluate codebase"; "Engineering Assessment" ]);
  let state, _ = Tui_app.submit_prompt state "/new" in
  let fresh2 = (Tui_app.tui state).Tui.session in
  assert (Session.id fresh2 <> Session.id fresh);
  let state = ask captured state "second" in
  assert ((last captured).history = [ "second" ]);
  let state, _ = Tui_app.dispatch_command state "session.new" in
  let fresh3 = (Tui_app.tui state).Tui.session in
  let state = ask captured state "third" in
  assert ((last captured).session_id = Session.id fresh3);
  assert ((last captured).history = [ "third" ]);
  (* clear after clear with no prompt between *)
  let state, _ = Tui_app.submit_prompt state "/clear" in
  let state, _ = Tui_app.submit_prompt state "/clear" in
  let state = ask captured state "fourth" in
  assert ((last captured).history = [ "fourth" ]);
  ignore state;

  (* --- tab switch away and back; /sessions select --- *)
  let a = session_with ~projectID:"p" [ ("a1", "ra1") ] in
  let b = session_with ~projectID:"p" [ ("b1", "rb1"); ("b2", "rb2") ] in
  let store = Session_store.create_store () in
  ignore (Session_store.put store a);
  ignore (Session_store.put store b);
  let captured = ref [] in
  let state = make_state a in
  let state = Tui_app.switch_session state b in
  let state = ask captured state "b3" in
  assert ((last captured).history = [ "b1"; "rb1"; "b2"; "rb2"; "b3" ]);
  assert (count "b3" (texts b) = 1);
  assert (texts a = [ "a1"; "ra1" ]);
  (* sessions dialog select returns Activate_session; wiring
     resolves it through the store *)
  let state, action =
    Tui_app.select_dialog state Tui_app.Sessions (Session.id a)
  in
  assert (action = Tui_app.Activate_session (Session.id a));
  let target = Option.get (Session_store.get store (Session.id a)) in
  let state = Tui_app.switch_session state target in
  let state = ask captured state "a2" in
  assert ((last captured).history = [ "a1"; "ra1"; "a2" ]);
  assert (count "b3" (texts a) = 0);
  ignore state;

  (* --- fork: prefix copied, parent untouched, restored prompt --- *)
  let parent =
    session_with ~projectID:"p" [ ("p1", "rp1"); ("p2", "rp2") ]
  in
  parent.Session.agent <- Some "build";
  parent.Session.model <-
    Some { Message.id = "model-a"; providerID = "prov-a"; variant = None };
  let store = Session_store.create_store () in
  ignore (Session_store.put store parent);
  let deep = Session_deep.make_state () in
  let boundary =
    Session.history parent
    |> List.find (fun m -> Message.text_of m = "p2")
  in
  let forked =
    match
      Session_deep.fork deep store ~session_id:(Session.id parent)
        ~before:(Some (Message.id boundary))
        ~default_location:
          {
            Session_deep.directory = "/tmp/proj";
            workspace_id = None;
            project_id = "p";
            subpath = None;
          }
    with
    | Ok forked -> forked
    | Error _ -> assert false
  in
  assert (texts forked = [ "p1"; "rp1" ]);
  let captured = ref [] in
  let state = make_state parent in
  let state =
    Tui_app.fork_settled state forked ~restored_prompt:(Some "p2")
  in
  assert (state.Tui_app.input.Tui_input.text = "p2");
  let state = ask captured state "p2 edited" in
  assert ((last captured).history = [ "p1"; "rp1"; "p2 edited" ]);
  assert (texts parent = [ "p1"; "rp1"; "p2"; "rp2" ]);
  ignore state;

  (* --- resume: first prompt carries resumed history once --- *)
  let resumed =
    session_with ~projectID:"p" [ ("old q", "old a") ]
  in
  resumed.Session.agent <- Some "plan";
  resumed.Session.model <-
    Some { Message.id = "model-b"; providerID = "prov-b"; variant = None };
  let captured = ref [] in
  let state =
    make_state ~agent:"plan" ~model:"model-b" ~provider:"prov-b" resumed
  in
  let state = ask captured state "continue please" in
  assert ((last captured).history = [ "old q"; "old a"; "continue please" ]);
  assert ((last captured).agent = "plan");
  assert ((last captured).model = "model-b");
  ignore state;

  (* --- clear, then switch model/agent, then ask --- *)
  let old = session_with ~projectID:"p" [ ("x", "y") ] in
  let captured = ref [] in
  let state = make_state old in
  let state, _ = Tui_app.submit_prompt state "/clear" in
  let state, action =
    Tui_app.select_dialog state Tui_app.Models "prov-b/model-b"
  in
  assert (action = Tui_app.Model_selected "prov-b/model-b");
  let state, action =
    Tui_app.select_dialog state Tui_app.Agents "plan"
  in
  assert (action = Tui_app.Agent_selected "plan");
  let state = ask captured state "fresh question" in
  assert ((last captured).history = [ "fresh question" ]);
  assert ((last captured).agent = "plan");
  assert ((last captured).model = "model-b");
  ignore state;

  (* --- permission pause/resume: same request, prompt once --- *)
  let session = session_with ~projectID:"p" [ ("before", "done") ] in
  let captured = ref [] in
  let asks = ref 0 in
  let permission_transport (request : Tui_live.request) emit ask =
    captured :=
      {
        session_id = request.session_id;
        prompt = request.prompt;
        history = texts request.session;
        agent = request.agent;
        model = request.model.Message.id;
      }
      :: !captured;
    let reply, _ =
      ask
        (Permission.make_request ~session_id:request.session_id
           ~action:"edit" ~resources:[ "src/main.ml" ] ())
    in
    assert (reply = Permission.Once);
    reply_events emit request.prompt;
    Ok ()
  in
  let state = make_state session in
  let state, action = Tui_app.submit_prompt state "edit it" in
  assert (action = Tui_app.Submit "edit it");
  let state, result =
    Tui_app.drive ~transport:permission_transport
      ~ask:(fun _ ->
        incr asks;
        (Permission.Once, None))
      state "edit it"
  in
  assert (result = Ok ());
  assert (!asks = 1);
  assert ((last captured).history = [ "before"; "done"; "edit it" ]);
  assert (count "edit it" (texts session) = 1);
  ignore state;

  (* --- retry after provider error: same session, no leak --- *)
  let session = session_with ~projectID:"p" [ ("q0", "a0") ] in
  let other = session_with ~projectID:"p" [ ("other", "side") ] in
  let captured = ref [] in
  let attempts = ref 0 in
  let flaky (request : Tui_live.request) emit _ask =
    incr attempts;
    captured :=
      {
        session_id = request.session_id;
        prompt = request.prompt;
        history = texts request.session;
        agent = request.agent;
        model = request.model.Message.id;
      }
      :: !captured;
    if !attempts = 1 then Error "provider exploded"
    else begin
      reply_events emit request.prompt;
      Ok ()
    end
  in
  let state = make_state session in
  let state, _ = Tui_app.submit_prompt state "try this" in
  let state, result = Tui_app.drive ~transport:flaky state "try this" in
  assert (result = Error "provider exploded");
  let state, _ = Tui_app.submit_prompt state "try this" in
  let state, result = Tui_app.drive ~transport:flaky state "try this" in
  assert (result = Ok ());
  assert ((last captured).session_id = Session.id session);
  assert (count "other" (last captured).history = 0);
  assert (texts other = [ "other"; "side" ]);
  ignore state;

  (* --- queued prompt drains after an error, in order --- *)
  let session = session_with ~projectID:"p" [] in
  let captured = ref [] in
  let calls = ref 0 in
  let failing_first (request : Tui_live.request) emit _ask =
    incr calls;
    captured :=
      {
        session_id = request.session_id;
        prompt = request.prompt;
        history = texts request.session;
        agent = request.agent;
        model = request.model.Message.id;
      }
      :: !captured;
    if !calls = 1 then Error "boom"
    else begin
      reply_events emit request.prompt;
      Ok ()
    end
  in
  let state = make_state session in
  let state, _ = Tui_app.submit_prompt state "first" in
  (* queue a follow-up while the first turn is running *)
  let state, action = Tui_app.submit_prompt state "queued follow-up" in
  assert (action = Tui_app.Continue);
  assert
    (match state.Tui_app.queued with
     | [ entry ] ->
         entry.Tui_app.pending_session_id = Session.id session
         && entry.pending_text = "queued follow-up"
         && entry.pending_delivery = Tui_app.Steer
     | _ -> false);
  let state, _result =
    Tui_app.drive ~transport:failing_first state "first"
  in
  assert (!calls = 2);
  assert ((last captured).prompt = "queued follow-up");
  assert (count "queued follow-up" (texts session) = 1);
  assert (state.Tui_app.queued = []);
  ignore state;

  (* --- queued prompt survives a switch, runs only back home --- *)
  let a = session_with ~projectID:"p" [ ("a1", "ra1") ] in
  let b = session_with ~projectID:"p" [ ("b1", "rb1") ] in
  let captured = ref [] in
  let state = make_state a in
  let state, _ = Tui_app.submit_prompt state "a2" in
  let state, _ = Tui_app.submit_prompt state "a3 queued" in
  let state = Tui_app.switch_session state b in
  assert
    (match state.Tui_app.queued with
     | [ entry ] ->
         entry.Tui_app.pending_session_id = Session.id a
         && entry.pending_text = "a3 queued"
     | _ -> false);
  let state, action = Tui_app.dequeue state in
  assert (action = Tui_app.Continue);
  assert (count "a3 queued" (texts b) = 0);
  let state = Tui_app.switch_session state a in
  let state, action = Tui_app.dequeue state in
  assert (action = Tui_app.Submit "a3 queued");
  let state, result =
    Tui_app.drive ~transport:(transport captured) state "a3 queued"
  in
  assert (result = Ok ());
  assert ((last captured).session_id = Session.id a);
  assert (count "a3 queued" (last captured).history = 1);
  assert (count "b1" (last captured).history = 0);
  ignore state;

  (* --- revert staged, then ask: reverted history excluded --- *)
  let session =
    session_with ~projectID:"p" [ ("keep", "kept"); ("drop", "dropped") ]
  in
  let store = Session_store.create_store () in
  ignore (Session_store.put store session);
  let deep = Session_deep.make_state () in
  let boundary =
    Session.history session
    |> List.find (fun m -> Message.text_of m = "drop")
  in
  (match
     Session_deep.stage_revert deep store
       ~session_id:(Session.id session) ~message_id:(Message.id boundary) ()
   with
   | Ok _ -> ()
   | Error _ -> assert false);
  let captured = ref [] in
  let state = make_state session in
  let state =
    Tui_app.revert_settled state ~restored_prompt:(Some "drop")
  in
  assert (state.Tui_app.input.Tui_input.text = "drop");
  let state = ask captured state "drop edited" in
  assert ((last captured).history = [ "keep"; "kept"; "drop edited" ]);
  assert (session.Session.revert = None);
  ignore state;

  (* --- /undo then ask; /undo + /redo then ask --- *)
  let session =
    session_with ~projectID:"p" [ ("one", "r1"); ("two", "r2") ]
  in
  let captured = ref [] in
  let state = make_state session in
  let state, action = Tui_app.submit_prompt state "/undo" in
  assert (action = Tui_app.Continue);
  assert (state.Tui_app.input.Tui_input.text = "two");
  assert (session.Session.revert <> None);
  let state = ask captured state "two edited" in
  assert ((last captured).history = [ "one"; "r1"; "two edited" ]);
  let state, _ = Tui_app.submit_prompt state "/undo" in
  assert (state.Tui_app.input.Tui_input.text = "two edited");
  let state, action = Tui_app.submit_prompt state "/redo" in
  assert (action = Tui_app.Continue);
  assert (session.Session.revert = None);
  assert (state.Tui_app.input.Tui_input.text = "");
  let state = ask captured state "three" in
  assert (
    (last captured).history
    = [ "one"; "r1"; "two edited"; "reply:two edited"; "three" ]);
  ignore state;

  (* --- /goal submits through transport on current session;
     clear/switch safe (ctx3: bare Command never drove a turn) --- *)
  let a = session_with ~projectID:"p" [ ("a1", "ra1") ] in
  let state = make_state a in
  let state, action = Tui_app.submit_prompt state "/goal ship it" in
  assert (action = Tui_app.Submit "/goal ship it");
  assert (texts a = [ "a1"; "ra1"; "/goal ship it" ]);
  let state, _ = Tui_app.submit_prompt state "/clear" in
  let fresh = (Tui_app.tui state).Tui.session in
  let state, action = Tui_app.submit_prompt state "/goal new goal" in
  assert (action = Tui_app.Submit "/goal new goal");
  assert (texts fresh = [ "/goal new goal" ]);
  let captured = ref [] in
  let state, result =
    Tui_app.drive ~transport:(transport captured) state "/goal new goal"
  in
  assert (result = Ok ());
  assert ((last captured).history = [ "/goal new goal" ]);
  let state = ask captured state "after goal" in
  assert (
    (last captured).history
    = [ "/goal new goal"; "reply:/goal new goal"; "after goal" ]);
  ignore state;

  (* --- mid-turn typing queues and runs on the same session --- *)
  let session = session_with ~projectID:"p" [ ("seed", "grown") ] in
  let captured = ref [] in
  let typed = ref false in
  let enter = `Key (`ASCII 'M', [ `Ctrl ]) in
  let poll_event state =
    if !typed then (state, Tui_app.Continue)
    else begin
      typed := true;
      let state =
        String.fold_left
          (fun state c ->
            fst (Tui_app.step_term_event state (`Key (`ASCII c, []))))
          state "follow up"
      in
      Tui_app.step_term_event state enter
    end
  in
  let state = make_state session in
  let state, _ = Tui_app.submit_prompt state "main question" in
  let state, result =
    Tui_app.drive ~transport:(transport captured) ~poll_event state
      "main question"
  in
  assert (result = Ok ());
  assert (List.length !captured = 2);
  assert ((last captured).prompt = "follow up");
  assert (
    (last captured).history
    = [ "seed"; "grown"; "main question"; "reply:main question"; "follow up" ]);
  assert (state.Tui_app.queued = []);
  ignore state;

  (* --- mid-turn tab switch: reply settles home, held prompt
         runs against the switched-to session --- *)
  let a = session_with ~projectID:"p" [ ("a1", "ra1") ] in
  let b = session_with ~projectID:"p" [ ("b1", "rb1") ] in
  let store = Session_store.create_store () in
  ignore (Session_store.put store a);
  ignore (Session_store.put store b);
  let captured = ref [] in
  let stage = ref 0 in
  let poll_event state =
    incr stage;
    match !stage with
    | 1 ->
        (* click b's tab mid-turn *)
        Tui_app.select_dialog state Tui_app.Sessions (Session.id b)
    | 2 ->
        let state =
          String.fold_left
            (fun state c ->
              fst (Tui_app.step_term_event state (`Key (`ASCII c, []))))
            state "for b"
        in
        Tui_app.step_term_event state enter
    | _ -> (state, Tui_app.Continue)
  in
  let on_pending_action action state =
    match action with
    | Tui_app.Activate_session session_id -> (
        match Session_store.get store session_id with
        | Some session -> Tui_app.switch_session state session
        | None -> state)
    | _ -> state
  in
  (* transport emitting two events so poll runs twice *)
  let two_event_transport captured (request : Tui_live.request) emit _ask =
    captured :=
      {
        session_id = request.session_id;
        prompt = request.prompt;
        history = texts request.session;
        agent = request.agent;
        model = request.model.Message.id;
      }
      :: !captured;
    emit
      (Turn.Text_delta
         { id = "t1"; text = "reply:" ^ request.prompt; native = None });
    emit
      (Turn.Finish
         {
           finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
           usage = None;
           native = None;
         });
    Ok ()
  in
  let state = make_state a in
  let state = Tui_app.switch_session state b in
  let state = Tui_app.switch_session state a in
  let state, _ = Tui_app.submit_prompt state "a2" in
  let state, result =
    Tui_app.drive ~transport:(two_event_transport captured) ~poll_event
      ~on_pending_action state "a2"
  in
  assert (result = Ok ());
  assert (texts a = [ "a1"; "ra1"; "a2"; "reply:a2" ]);
  assert (texts b = [ "b1"; "rb1"; "for b"; "reply:for b" ]);
  assert ((last captured).session_id = Session.id b);
  assert ((last captured).history = [ "b1"; "rb1"; "for b" ]);
  assert (Session.id (Tui_app.tui state).Tui.session = Session.id b);
  ignore state;

  (* --- mid-turn /clear: held prompt lands on the fresh session --- *)
  let old =
    session_with ~projectID:"p" [ ("evaluate", "assessment") ]
  in
  let captured = ref [] in
  let stage = ref 0 in
  let poll_event state =
    incr stage;
    match !stage with
    | 1 ->
        let state =
          String.fold_left
            (fun state c ->
              fst (Tui_app.step_term_event state (`Key (`ASCII c, []))))
            state "/clear"
        in
        Tui_app.step_term_event state enter
    | 2 ->
        let state =
          String.fold_left
            (fun state c ->
              fst (Tui_app.step_term_event state (`Key (`ASCII c, []))))
            state "who are you"
        in
        Tui_app.step_term_event state enter
    | _ -> (state, Tui_app.Continue)
  in
  let state = make_state old in
  let state, _ = Tui_app.submit_prompt state "evaluate more" in
  let state, result =
    Tui_app.drive ~transport:(two_event_transport captured) ~poll_event state
      "evaluate more"
  in
  assert (result = Ok ());
  let fresh = (Tui_app.tui state).Tui.session in
  assert (Session.id fresh <> Session.id old);
  assert (texts fresh = [ "who are you"; "reply:who are you" ]);
  assert (
    texts old
    = [ "evaluate"; "assessment"; "evaluate more"; "reply:evaluate more" ]);
  assert ((last captured).history = [ "who are you" ]);
  ignore state;

  print_endline "test_ctx1 ok"
