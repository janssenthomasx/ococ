open Ocaml_opencode_lib

let contains h n =
  let lh = String.length h and ln = String.length n in
  let rec go i = i + ln <= lh && (String.sub h i ln = n || go (i + 1)) in
  ln = 0 || go 0

let state ?settings_stored () =
  let session = Session.create_new ~title:"Sel" () in
  Session.add_user session "alpha bravo charlie";
  ignore
    (Session.add_message session
       (Message.assistant_text ~agent:"build"
          ~model:
            { Message.id = "m"; providerID = "test"; variant = None }
          "delta echo foxtrot\ngolf hotel india"));
  let tui =
    Tui.create ~model:"m" ~provider:"test" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  Tui_app.create ?settings_stored ~width:80 ~height:30 tui

let mouse kind x y = `Mouse (kind, (x, y), [])
let step st ev = Tui_app.step_term_event st ev

let drag st =
  let st, _ = step st (mouse (`Press `Left) 2 2) in
  let st, _ = step st (mouse `Drag 40 20) in
  step st (mouse `Release 40 20)

let () =
  (* select mode (default): drag release copies large text *)
  let st, action = drag (state ()) in
  (match action with
   | Tui_app.Copy_selection text ->
       assert (contains text "alpha bravo");
       assert (contains text "delta echo");
       assert (contains text "golf hotel")
   | _ -> assert false);
  (* release copies and clears at once: frame restored, as the
     original; highlight only shows while dragging *)
  assert (st.Tui_app.text_selection = None);
  let colored =
    Tui_app.render_lines ~width:80 ~height:30 st |> String.concat "\n"
  in
  assert (not (contains colored "\027[7m"));
  let st, _ = step (state ()) (mouse (`Press `Left) 2 2) in
  let st, _ = step st (mouse `Drag 40 20) in
  let colored =
    Tui_app.render_lines ~width:80 ~height:30 st |> String.concat "\n"
  in
  assert (contains colored "\027[7m");
  let plain =
    Tui_app.render_lines ~color:false ~width:80 ~height:30 st
    |> String.concat "\n"
  in
  assert (not (contains plain "\027[7m"));
  (* Escape clears *)
  let st, _ = step st (`Key (`Escape, [])) in
  assert (st.Tui_app.text_selection = None);
  (* manual mode: release does not copy, right-click does *)
  let manual =
    state
      ~settings_stored:(fun (s : Tui_dialogs.setting) ->
        if s.path = [ "terminal"; "copy" ] then
          Some (Tui_dialogs.SString "manual")
        else None)
      ()
  in
  let st, action = drag manual in
  assert (action = Tui_app.Continue);
  let _st, action = step st (mouse (`Press `Right) 10 10) in
  (match action with
   | Tui_app.Copy_selection text -> assert (contains text "alpha")
   | _ -> assert false);
  (* plain click does not select/copy *)
  let st = state () in
  let st, _ = step st (mouse (`Press `Left) 5 5) in
  let _st, action = step st (mouse `Release 6 5) in
  assert (action <> Tui_app.Copy_selection "");
  print_endline "test_selcopy ok"
