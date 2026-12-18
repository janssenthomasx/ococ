open Ocaml_opencode_lib

let () =
  let registry = Agent.registry_of (Agent.builtins ~home:"/tmp" ()) in
  (* @mention candidates: subagent + all, not primary, no hidden *)
  let mentions = Tui_wiring.mention_agents_of_registry registry in
  let mention_ids = List.map fst mentions in
  assert (List.mem "general" mention_ids);
  assert (List.mem "explore" mention_ids);
  assert (not (List.mem "build" mention_ids));
  assert (not (List.mem "plan" mention_ids));
  assert (List.for_all (fun (_, d) -> d = None) mentions);
  (* agent colors index over visible agents incl. subagents *)
  let colors = Tui_wiring.agent_colors_of_registry registry in
  let color_ids = List.map fst colors in
  assert (color_ids = [ "build"; "general"; "explore"; "plan" ]);
  (* default agent: selected default first in dialog list *)
  let registry = Agent.set_default registry (Some "plan") in
  let agents = Tui_wiring.agents_of_registry registry in
  assert (fst (List.hd agents) = "plan");
  let data =
    {
      Tui_wiring.empty_data with
      agents;
      agent_colors = Tui_wiring.agent_colors_of_registry registry;
    }
  in
  let session = Session.create "ses_par19" in
  let state =
    Tui_wiring.create_state ~width:80 ~height:24 ~directory:"." ~data
      session
  in
  assert ((Tui_app.tui state).Tui.agent = "plan");
  (* agent.cycle.reverse wraps; empty list silent *)
  let state, _ = Tui_app.dispatch_command state "agent.cycle.reverse" in
  assert ((Tui_app.tui state).Tui.agent = "build");
  let state, action =
    Tui_app.dispatch_command
      (Tui_app.set_agents state [])
      "agent.cycle"
  in
  assert (action = Tui_app.Continue);
  ignore state;
  (* per-session agent/model restored on switch; child tab
     normalizes to parent *)
  let parent = Session.create "ses_parent" in
  let state =
    Tui_wiring.create_state ~width:80 ~height:24 ~directory:"."
      ~data:Tui_wiring.empty_data parent
  in
  let child = Session.create ~parentID:"ses_parent" "ses_child" in
  child.agent <- Some "explore";
  child.model <-
    Some { Message.id = "m1"; providerID = "p1"; variant = Some "high" };
  let state = Tui_app.switch_session state child in
  let tui = Tui_app.tui state in
  assert (tui.Tui.agent = "explore");
  assert (tui.Tui.provider = "p1" && tui.Tui.model = "m1");
  assert (tui.Tui.variant = Some "high");
  assert (state.tabs.Tui_sidebar.active = "ses_parent");
  assert (
    not
      (List.exists
         (fun (tab : Tui_sidebar.tab) -> tab.session_id = "ses_child")
         state.tabs.tabs));
  (* session.parent navigates back *)
  let _, action = Tui_app.dispatch_command state "session.parent" in
  assert (action = Tui_app.Activate_session "ses_parent");
  (* session.child.first opens composer with descendants *)
  let state = Tui_app.switch_session state parent in
  let entry id parent_id title =
    Tui_dialog.make_session_entry ~id ?parent_id ~title ()
  in
  let state =
    Tui_app.set_sessions state
      [
        entry "ses_parent" None "Parent";
        entry "ses_child" (Some "ses_parent") "Explore task";
        entry "ses_other" None "Other";
      ]
  in
  let state, _ = Tui_app.dispatch_command state "session.child.first" in
  assert state.composer.open_;
  assert (
    List.assoc Tui_sidebar.Subagents state.composer.entry_ids
    = [ "ses_child" ]);
  assert (
    List.assoc Tui_sidebar.Subagents state.composer.entries
    = [ "Explore task" ]);
  (* pressing again closes outside a child *)
  let state, _ = Tui_app.dispatch_command state "session.child.first" in
  assert (not state.composer.open_);
  print_endline "test_par19 ok"
