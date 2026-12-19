(* /goal UI vs original feature-plugins/prompt/goal.tsx +
   footer.tsx: ◎ goal[/paused|/met] in the prompt footer, click/
   dialog objective + ◎ Active/Paused/Met + p/r/x actions, and
   the typed /goal submit reaching the transport (which executes
   the goal plugin) instead of expanding to a plain prompt. The
   registry half of that bug (seed commands echoed back as plugin
   commands overwriting templates/goal) lives in cli.ml and is
   covered by the pty check; here the TUI contract is pinned. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let make_state () =
  let session = Session.create_new ~title:"Goal UI" () in
  let tui =
    Tui.create ~model:"test-model" ~provider:"test"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  (session, Tui_app.create ~width:120 ~height:40 tui)

let image_text state =
  Tui_notty.render_to_string ~width:(Tui_app.width state)
    ~height:(Tui_app.height state)
    (Tui_app.image_of_state state)

let goal status =
  {
    Tui_screens.goal_objective = "ship it";
    goal_status = status;
    goal_reason = None;
  }

let () =
  (* footer labels (goal.tsx goalLabel) *)
  assert (Tui_screens.goal_footer_label Goal_active = "◎ goal");
  assert (Tui_screens.goal_footer_label Goal_paused = "◎ goal paused");
  assert (Tui_screens.goal_footer_label Goal_complete = "◎ goal met");
  (* no goal: footer has no goal indicator *)
  let session, state = make_state () in
  assert (not (contains (image_text state) "◎ goal"));
  (* changed event for the current session shows it at once *)
  Tui_app.notify_goal_changed ~session_id:session.Session.id
    (Some (goal Goal_active));
  let state = Tui_app.apply_goal_changed state in
  assert (contains (image_text state) "◎ goal");
  (* other sessions' changes are ignored *)
  Tui_app.notify_goal_changed ~session_id:"ses_other"
    (Some (goal Goal_paused));
  let state = Tui_app.apply_goal_changed state in
  assert (not (contains (image_text state) "goal paused"));
  (* paused / met labels render in the footer *)
  let state = Tui_app.set_goal state (Some (goal Goal_paused)) in
  assert (contains (image_text state) "◎ goal paused");
  let state = Tui_app.set_goal state (Some (goal Goal_complete)) in
  assert (contains (image_text state) "◎ goal met");
  (* clear removes it *)
  Tui_app.notify_goal_changed ~session_id:session.Session.id None;
  let state = Tui_app.apply_goal_changed state in
  assert (not (contains (image_text state) "◎ goal"));
  (* dialog: objective + status + actions by status *)
  let state =
    Tui_app.open_goal (snd (make_state ())) (Some (goal Goal_active))
  in
  let text = image_text state in
  assert (contains text "Goal");
  assert (contains text "ship it");
  assert (contains text "◎ Active");
  (* typed /goal with no config command replacing it: the server
     hook answers None and the full text goes to the transport,
     which executes the goal plugin and drives the kickoff *)
  Tui_app.server_command_hook := (fun ~session_id:_ ~name:_ ~args:_ -> None);
  let _, state = make_state () in
  let _, action = Tui_app.submit_prompt state "/goal ship it" in
  assert (action = Tui_app.Submit "/goal ship it");
  let _, state = make_state () in
  let _, action = Tui_app.submit_prompt state "/goal pause" in
  assert (action = Tui_app.Submit "/goal pause");
  print_endline "test_goalui ok"
