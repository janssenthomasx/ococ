open Ocaml_opencode_lib

(* /connect -> OpenCode -> OpenCode account: the device method's
   form is a single hidden server field. Selecting it must open
   the Starting authorization view and emit the form answer with
   the default server immediately, not park in a Connecting...
   form that only finishes on the next keypress. *)
let () =
  let session = Session.create_new () in
  let tui =
    Tui.create ~model:"test-model" ~provider:"test" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  let state =
    Tui_app.create ~width:120 ~height:40
      ~candidates:Tui_input.no_candidates ~models:[] ~agents:[]
      ~tabs:
        (Tui_sidebar.create_tabs ~color_enabled:false [] (Session.id session))
      tui
  in
  let integrations =
    Connect.builtin_integrations ~connections_of:(fun _ -> [])
  in
  let state = Tui_app.set_integrations state integrations in
  let state, action = Tui_app.open_connect_integration state "opencode" in
  assert (action = Tui_app.Continue);
  (* methods dialog is open; select the first (OpenCode account) *)
  let filter = Notty.Unescape.create () in
  let bytes = Bytes.of_string "\r" in
  Notty.Unescape.input filter bytes 0 1;
  Notty.Unescape.input filter bytes 0 0;
  let enter =
    match Notty.Unescape.next filter with
    | #Notty.Unescape.event as event -> event
    | _ -> assert false
  in
  let state, action = Tui_app.step_term_event state enter in
  (match action with
   | Tui_app.Connect_form_answer (integration_id, method_id, answers) ->
       assert (integration_id = "opencode");
       assert (method_id = "device");
       assert (
         List.assoc_opt "server" answers
         = Some (Json.String Connect.console_default_server))
   | _ -> assert false);
  (match state.Tui_app.connect_view with
   | Some (Tui_app.Connect_oauth { message; attempt = None; _ }) ->
       assert (message = Connect.starting_authorization)
   | _ -> assert false);
  print_endline "test_conn ok"
