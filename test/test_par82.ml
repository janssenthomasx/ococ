(* par82 /goal parity: command outcome drives-turn split
   (create/resume drive, pause/clear/status/error do not),
   resume synthetic always steers, footer labels, mini/TUI
   slash-head recognition. *)

open Ocaml_opencode_lib

let () =
  let store = Hashtbl.create 8 in
  let deliveries = ref [] in
  let session = Session.create "ses_1" in
  let ops : Goal_wire.ops =
    {
      storage =
        {
          get = (fun k -> Hashtbl.find_opt store k);
          set = (fun k v -> Hashtbl.replace store k v);
          remove = (fun k -> Hashtbl.remove store k);
          scan = (fun _ -> []);
        };
      emit_changed = (fun ~session_id:_ _ -> ());
      synthetic =
        (fun ~session_id:_ ~text:_ ~description:_ ~metadata:_ ~delivery ->
          deliveries := delivery :: !deliveries);
      prompt = (fun ~session_id:_ ~input:_ ~text:_ ~metadata:_ -> ());
      generate = (fun ~session_id:_ ~prompt:_ -> Ok "{}");
      compact = (fun ~session_id:_ -> ());
      get_session =
        (fun id -> if id = "ses_1" then Some session else None);
      update_title = (fun ~session_id:_ ~title:_ -> ());
      history = (fun ~session_id:_ -> []);
      now_ms = (fun () -> 1000.);
      new_id = (fun () -> "goal-1");
      boot = "boot-1";
      arm_timer = (fun ~session_id:_ ~delay_ms:_ _ -> ());
      disarm_timer = (fun ~session_id:_ -> ());
      has_timer = (fun ~session_id:_ -> false);
      log_warning = (fun _ -> ());
    }
  in
  let t = Goal_wire.create ops in
  let input ?(delivery = Session_runner.Steer) text :
      Goal_wire.prompt_input =
    { text; files = []; agents = []; skills = []; delivery }
  in
  (* create drives, pause does not, resume drives, clear does not *)
  assert (
    Goal_wire.execute_outcome t ~session_id:"ses_1" (input "Ship it")
    = Ok true);
  assert (
    Goal_wire.execute_outcome t ~session_id:"ses_1" (input "pause")
    = Ok false);
  (* resume synthetic steers even when command delivery is queue *)
  deliveries := [];
  assert (
    Goal_wire.execute_outcome t ~session_id:"ses_1"
      (input ~delivery:Session_runner.Queue "resume")
    = Ok true);
  assert (!deliveries = [ Session_runner.Steer ]);
  let goal = Option.get (Goal_wire.rpc_get t "ses_1") in
  assert (goal.status = Goal.Active && goal.rounds = 1);
  assert (goal.reason = None && goal.stalls = None);
  assert (
    Goal_wire.execute_outcome t ~session_id:"ses_1" (input "clear")
    = Ok false);
  assert (Goal_wire.rpc_get t "ses_1" = None);
  (* empty/status and bad control are errors, never drive *)
  (match Goal_wire.execute_outcome t ~session_id:"ses_1" (input "") with
   | Error message -> assert (message = Goal.usage)
   | Ok _ -> assert false);
  (match
     Goal_wire.execute_outcome t ~session_id:"ses_1" (input "pause")
   with
   | Error message -> assert (message = "No active goal to pause.")
   | Ok _ -> assert false);
  (* server command entry propagates outcome *)
  assert (
    Goal_wire.execute_server_command ~session_id:"ses_1" ~name:"goal"
      ~text:"Again"
      ~payload:
        (Json.Object [ ("delivery", Json.String "queue") ])
    = Some (Ok true));
  assert (
    Goal_wire.execute_server_command ~session_id:"ses_1" ~name:"goal"
      ~text:"pause" ~payload:(Json.Object [])
    = Some (Ok false));
  (* footer labels (footer.tsx GoalStatus) *)
  assert (Tui_screens.goal_footer_label Goal_active = "◎ goal");
  assert (
    Tui_screens.goal_footer_label Goal_paused = "◎ goal paused");
  assert (Tui_screens.goal_footer_label Goal_complete = "◎ goal met");
  (* slash-head recognition: any whitespace, case-sensitive *)
  assert (Tui_app.is_goal_command_text "/goal ship it");
  assert (Tui_app.is_goal_command_text "/goal\tship it");
  assert (Tui_app.is_goal_command_text "/goal");
  assert (not (Tui_app.is_goal_command_text "/GOAL ship it"));
  assert (not (Tui_app.is_goal_command_text "/goalkeeper x"));
  assert (Mini.is_goal_command "/goal ship it");
  assert (Mini.is_goal_command "/goal\tship it");
  assert (not (Mini.is_goal_command "/GOAL ship it"));
  print_endline "test_par82 ok"
