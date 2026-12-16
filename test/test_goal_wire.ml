(* Goal wiring tests: storage/rpc/command/idle/context/watchdog/
   sweep against goal.ts Plugin effect semantics. *)

open Ocaml_opencode_lib
let () =
  let store = Hashtbl.create 8 in
  let emitted = ref [] in
  let synthetics = ref [] in
  let prompts = ref [] in
  let titles = ref [] in
  let timers = Hashtbl.create 4 in
  let generate_reply = ref (Ok {|{"verdict":"done","reason":"tests pass"}|}) in
  let history = ref [] in
  let session = Session.create "ses_1" in
  let ops : Goal_wire.ops =
    {
      storage =
        {
          get = (fun k -> Hashtbl.find_opt store k);
          set = (fun k v -> Hashtbl.replace store k v);
          remove = (fun k -> Hashtbl.remove store k);
          scan =
            (fun prefix ->
              Hashtbl.fold
                (fun k v acc ->
                  if
                    String.length k >= String.length prefix
                    && String.sub k 0 (String.length prefix) = prefix
                  then (k, v) :: acc
                  else acc)
                store []);
        };
      emit_changed =
        (fun ~session_id goal -> emitted := (session_id, goal) :: !emitted);
      synthetic =
        (fun ~session_id:_ ~text ~description ~metadata ~delivery:_ ->
          synthetics := (text, description, metadata) :: !synthetics);
      prompt =
        (fun ~session_id:_ ~input:_ ~text ~metadata ->
          prompts := (text, metadata) :: !prompts);
      generate = (fun ~session_id:_ ~prompt:_ -> !generate_reply);
      compact = (fun ~session_id:_ -> ());
      get_session =
        (fun id -> if id = "ses_1" then Some session else None);
      update_title =
        (fun ~session_id:_ ~title -> titles := title :: !titles);
      history = (fun ~session_id:_ -> !history);
      now_ms = (fun () -> 1000.);
      new_id = (fun () -> "goal-1");
      boot = "boot-1";
      arm_timer =
        (fun ~session_id ~delay_ms:_ fire ->
          Hashtbl.replace timers session_id fire);
      disarm_timer = (fun ~session_id -> Hashtbl.remove timers session_id);
      has_timer = (fun ~session_id -> Hashtbl.mem timers session_id);
      log_warning = (fun _ -> ());
    }
  in
  let t = Goal_wire.create ops in
  let input text : Goal_wire.prompt_input =
    { text; files = []; agents = []; skills = []; delivery = Steer }
  in
  (* command create: storage write, changed event, title, kickoff
     synthetic with description + metadata *)
  assert (Goal_wire.execute t ~session_id:"ses_1" (input "Ship it") = Ok ());
  let goal = Option.get (Goal_wire.rpc_get t "ses_1") in
  assert (goal.objective = "Ship it" && goal.status = Goal.Active);
  assert (Hashtbl.mem store "session:ses_1");
  assert (!titles = [ "Ship it" ]);
  (match !synthetics with
   | [ (text, Some description, metadata) ] ->
       assert (description = "Goal: Ship it");
       assert (List.assoc_opt "goalID" metadata = Some (Message.String "goal-1"));
       assert (String.length text > 0)
   | _ -> assert false);
  (* empty command describes goal + usage *)
  (match Goal_wire.execute t ~session_id:"ses_1" (input "") with
   | Error message ->
       assert (String.length message > String.length Goal.usage)
   | Ok () -> assert false);
  (* context reminder inserted after first message, not duplicated
     when objective visible *)
  let messages = [ Message.user "hi"; Message.user "there" ] in
  let with_reminder = Goal_wire.context t ~session_id:"ses_1" messages in
  assert (List.length with_reminder = 3);
  let visible =
    [ Message.user (Goal.kickoff "Ship it") ]
  in
  assert (Goal_wire.context t ~session_id:"ses_1" visible = visible);
  (* idle: judge done settles complete *)
  history :=
    [
      Message.assistant_text ~agent:"build"
        ~model:{ Message.id = "m"; providerID = "p"; variant = None }
        "done";
      Message.synthetic ~metadata:(Goal_wire.metadata "goal-1") "kickoff";
    ];
  Goal_wire.idle t ~session_id:"ses_1" ~background:[];
  let goal = Option.get (Goal_wire.read t "ses_1") in
  assert (goal.status = Goal.Complete && goal.reason = Some "tests pass");
  (* pause/resume/clear *)
  ignore (Goal_wire.execute t ~session_id:"ses_1" (input "Second"));
  assert (Goal_wire.execute t ~session_id:"ses_1" (input "pause") = Ok ());
  assert ((Option.get (Goal_wire.read t "ses_1")).status = Goal.Paused);
  assert (Goal_wire.execute t ~session_id:"ses_1" (input "resume") = Ok ());
  let goal = Option.get (Goal_wire.read t "ses_1") in
  assert (goal.status = Goal.Active && goal.rounds = 1);
  (* watchdog: succeeded arms timer, firing pauses; started disarms *)
  Goal_wire.on_event t ~session_id:"ses_1" `Execution_succeeded;
  assert (Hashtbl.mem timers "ses_1");
  Goal_wire.on_event t ~session_id:"ses_1" `Execution_started;
  assert (not (Hashtbl.mem timers "ses_1"));
  Goal_wire.on_event t ~session_id:"ses_1" `Execution_succeeded;
  (Hashtbl.find timers "ses_1") ();
  assert ((Option.get (Goal_wire.read t "ses_1")).status = Goal.Paused);
  (* interrupted by user pauses; shutdown does not *)
  ignore (Goal_wire.execute t ~session_id:"ses_1" (input "resume"));
  Goal_wire.on_event t ~session_id:"ses_1" (`Execution_interrupted "shutdown");
  assert ((Option.get (Goal_wire.read t "ses_1")).status = Goal.Active);
  Goal_wire.on_event t ~session_id:"ses_1" (`Execution_interrupted "user");
  assert ((Option.get (Goal_wire.read t "ses_1")).status = Goal.Paused);
  (* deleted drops storage *)
  Goal_wire.on_event t ~session_id:"ses_1" `Deleted;
  assert (Goal_wire.read t "ses_1" = None);
  (* sweep: orphan dropped, stale boot paused *)
  Hashtbl.replace store "session:ses_gone"
    (Goal.state_to_json
       { goal with status = Goal.Active; boot = "boot-1" });
  Hashtbl.replace store "session:ses_1"
    (Goal.state_to_json
       { goal with status = Goal.Active; boot = "boot-old" });
  Goal_wire.sweep t;
  assert (not (Hashtbl.mem store "session:ses_gone"));
  assert ((Option.get (Goal_wire.read t "ses_1")).status = Goal.Paused);
  (* slash registration: /goal in completion options, queueable *)
  let options = Tui_slash.completion_options () in
  let goal_option =
    List.find
      (fun (o : Tui_input.completion_option) -> o.value = "goal")
      options
  in
  assert (goal_option.queueable);
  assert (
    goal_option.description
    = Some "keep working until an objective is met [pause|resume|clear]");
  print_endline "test_goal_wire ok"
