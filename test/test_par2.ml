open Ocaml_opencode_lib

let () =
  (* routes/session/index.tsx messages.copy (/copy, <leader>y):
     last assistant text before revert boundary, toast wording *)
  let session = Session.create_new () in
  let tui = Tui.create ~agent:"build" ~model:"m0" ~provider:"p0" session in
  let state = Tui_app.create tui in
  let state, action = Tui_app.dispatch_command state "messages.copy" in
  assert (action = Tui_app.Continue);
  let rendered =
    Tui_app.render_lines ~color:false ~width:80 ~height:24 state
    |> String.concat "\n"
  in
  assert (String.length rendered > 0);
  Session.add_user session "hi";
  ignore (Session.add_message session
    (Message.assistant_text ~agent:"build"
       ~model:{ Message.providerID = "p0"; id = "m0"; variant = None }
       "  hello copy  "));
  let state = Tui_app.create tui in
  let _state, action = Tui_app.dispatch_slash state "copy" in
  assert (action = Tui_app.Copy_selection "hello copy");
  let _state, action = Tui_app.dispatch_command state "session.copy.id" in
  assert (action = Tui_app.Copy_selection (Session.id session));
  let _state, action = Tui_app.dispatch_command state "session.copy" in
  (match action with
   | Tui_app.Copy_selection text ->
       assert (String.length text > 0)
   | _ -> assert false);
  print_endline "test_par2 ok"
