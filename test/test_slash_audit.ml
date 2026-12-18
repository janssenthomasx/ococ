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
  Tui_app.render_lines ~color:false ~width:120 ~height:40 state
  |> String.concat "\n"

let fresh () =
  let session = Session.create_new () in
  let tui =
    Tui.create ~model:"big-pickle" ~provider:"opencode" ~directory:"/tmp"
      ~color_enabled:false session
  in
  Tui_app.create ~width:120 ~height:40
    ~candidates:
      {
        Tui_input.no_candidates with
        commands = Tui_slash.completion_options ();
      }
    tui

let type_enter state text =
  let state = ref state in
  String.iter
    (fun c ->
      let next, _ = Tui_app.step_term_event !state (`Key (`ASCII c, [])) in
      state := next)
    text;
  Tui_app.step_term_event !state (`Key (`ASCII 'M', [ `Ctrl ]))

let () =
  (* registry: 39 commands, singular aliases resolve *)
  assert (List.length Tui_slash.registry = 39);
  List.iter
    (fun (alias, id) ->
      match Tui_slash.resolve alias with
      | Some c -> assert (c.Tui_slash.id = id)
      | None -> assert false)
    [
      ("model", "model.list"); ("agent", "agent.list");
      ("session", "session.list"); ("theme", "theme.switch");
      ("q", "app.exit"); ("quit", "app.exit");
      ("connect", "provider.connect"); ("login", "provider.connect");
    ];
  (* exact fuzzy match ranks first (/exit not editor) *)
  let candidates =
    {
      Tui_input.no_candidates with
      commands = Tui_slash.completion_options ();
    }
  in
  let input =
    Tui_input.refresh_autocomplete
      { (Tui_input.create ()) with text = "/exit"; cursor = 5 }
      candidates
  in
  (match input.Tui_input.autocomplete with
   | Some ac ->
       assert ((List.hd ac.Tui_input.options).Tui_input.value = "exit")
   | None -> assert false);
  (* /model and /models open the model dialog *)
  List.iter
    (fun cmd ->
      let state, _ = type_enter (fresh ()) cmd in
      assert (contains (render state) "Search"))
    [ "/model"; "/models" ];
  (* /exit exits, /q exits *)
  List.iter
    (fun cmd ->
      let _, action = type_enter (fresh ()) cmd in
      assert (action = Tui_app.Exit))
    [ "/exit"; "/q"; "/quit" ];
  (* typed slash with arguments dispatches, not a prompt *)
  let _, action = Tui_app.submit_prompt (fresh ()) "/rename Hello" in
  (match action with
   | Tui_app.Rename_submit (_, "Hello") -> ()
   | _ -> assert false);
  let _, action = Tui_app.submit_prompt (fresh ()) "/model" in
  assert (action = Tui_app.Continue);
  let _, action = Tui_app.submit_prompt (fresh ()) "/goal ship it" in
  (* /goal submits through the transport so the kickoff drives a
     turn instead of sitting in history *)
  assert (action = Tui_app.Submit "/goal ship it");
  (* /new switches to a fresh session with toast *)
  let state = fresh () in
  let before = Session.id (Tui_app.tui state).Tui.session in
  let state, _ = type_enter state "/new" in
  assert (Session.id (Tui_app.tui state).Tui.session <> before);
  assert (state.Tui_app.toast = Some "New session");
  (* /sessions dialog shows at least the current session *)
  let state, _ = type_enter (fresh ()) "/sessions" in
  assert (contains (render state) "Search sessions");
  (* /copy is handled internally (messages.copy, toast);
     /reload surfaces as Command for the caller *)
  let state, action = Tui_app.submit_prompt (fresh ()) "/copy" in
  assert (action = Tui_app.Continue);
  assert (state.Tui_app.toast = Some "No assistant messages found");
  let _, action = Tui_app.submit_prompt (fresh ()) "/reload" in
  (match action with
   | Tui_app.Command "location.reload" -> ()
   | _ -> assert false);
  (* undo/redo stage/clear the revert internally *)
  List.iter
    (fun cmd ->
      let _, action = Tui_app.submit_prompt (fresh ()) cmd in
      assert (action = Tui_app.Continue))
    [ "/undo"; "/redo" ];
  (* compact/diff/plugins/stats/terminal open dedicated panels *)
  List.iter
    (fun cmd ->
      let state, _ = Tui_app.submit_prompt (fresh ()) cmd in
      assert (state.Tui_app.panel <> None))
    [ "/compact"; "/terminal"; "/diff"; "/plugins"; "/stats" ];
  print_endline "test_slash_audit ok"
