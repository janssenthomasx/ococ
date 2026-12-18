open Ocaml_opencode_lib

(* par27: dialog/layer z-order, keybind table + actual triggers,
   theme colors vs original v2.5.1 source (read as plain text):
   config/keybind.ts Definitions (253), ui/toast.tsx zIndex 2600
   above diff/media viewer 2500 and below dialog 3000,
   theme/assets (32 v1 + v2 opencode/classic). *)

let assert_ cond msg = if not cond then failwith msg

let contains haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let make_state ?(models = []) () =
  let session = Session.create_new ~title:"Alpha" () in
  Session.add_user session "first question";
  let tui =
    Tui.create ~agent:"build" ~model:"m0" ~provider:"p0"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  (session, Tui_app.create ~width:120 ~height:36 ~models tui)

let model_entry provider_id model_id recent_rank favorite_rank =
  {
    Tui_dialog.provider_id;
    provider_name = provider_id;
    model_id;
    name = model_id;
    favorite = favorite_rank <> None;
    free = false;
    detail_text = None;
    recent_rank;
    favorite_rank;
  }

let () =
  (* keybind table: 253 definitions, which-key block present in
     original position (before media.pip entries) *)
  assert_ (List.length Tui_keybind.definitions = 253) "253 definitions";
  let names = List.map (fun d -> d.Tui_keybind.name) Tui_keybind.definitions in
  let index_of name =
    names |> List.mapi (fun i n -> (i, n)) |> List.find (fun (_, n) -> n = name) |> fst
  in
  assert_ (index_of "which-key.toggle" < index_of "media.pip.toggle")
    "which-key before media.pip";
  assert_ (index_of "plugins.list" < index_of "which-key.toggle")
    "which-key after plugins.list";
  (match Tui_keybind.find "which-key.toggle" with
   | Some d -> assert_ (d.default = "ctrl+alt+k") "which-key.toggle default"
   | None -> failwith "which-key.toggle missing");
  (match Tui_keybind.find "which-key.end" with
   | Some d -> assert_ (d.default = "ctrl+alt+end") "which-key.end default"
   | None -> failwith "which-key.end missing");
  (* overrides resolve for which-key names like any other *)
  let resolved =
    Tui_keybind.resolve
      (Json.Object
         [ ("keybinds", Json.Object [ ("which-key.toggle", Json.String "ctrl+k") ]) ])
  in
  assert_
    (Tui_keybind.keys_for resolved "which-key.toggle" = [ "ctrl+k" ])
    "which-key override resolves";

  (* themes: 32 v1 + opencode + opencode-classic + system *)
  let registry = Tui_themes.empty_registry in
  let names = Tui_themes.all_names registry in
  assert_ (List.length names = 35) "35 theme names";
  List.iter
    (fun name ->
      match Tui_themes.resolve registry name Tui_theme.Dark with
      | Ok _ -> ()
      | Error e -> failwith ("theme resolve " ^ name ^ ": " ^ e))
    names;
  (* opencode dark resolved tokens (v2/opencode.json base+dark) *)
  let theme = Tui_theme.opencode Tui_theme.Dark in
  assert_ (Tui_theme.to_hex theme.background_base = "#080808") "bg base";
  assert_ (Tui_theme.to_hex theme.text_base = "#ffffff") "text base";
  assert_ (Tui_theme.to_hex theme.border_base = "#484848") "border";
  assert_ (Tui_theme.to_hex theme.scrollbar_base = "#606060") "scrollbar";
  let light = Tui_theme.opencode Tui_theme.Light in
  assert_ (Tui_theme.to_hex light.background_base = "#ffffff") "light bg";
  assert_ (Tui_theme.to_hex light.border_base = "#b8b8b8") "light border";

  (* terminal.select (leader+down) opens the terminal list panel,
     not a leaked Command *)
  let _session, state = make_state () in
  let state, action = Tui_app.dispatch_command state "terminal.select" in
  assert_ (action = Tui_app.Continue) "terminal.select continues";
  assert_
    (match state.panel with Some (Tui_app.Terminal, _) -> true | _ -> false)
    "terminal.select opens Terminal panel";
  (* media.pip.toggle consumed without a pip surface *)
  let _state, action = Tui_app.dispatch_command state "media.pip.toggle" in
  assert_ (action = Tui_app.Continue) "media.pip.toggle consumed";
  (* terminal.suspend surfaces as the wiring command *)
  let _state, action = Tui_app.dispatch_command state "terminal.suspend" in
  assert_ (action = Tui_app.Command "terminal.suspend") "suspend command";

  (* session.queued_prompts dialog: list, steer, delete, undo *)
  let session, state = make_state () in
  let sid = Session.id session in
  let pending id text =
    {
      Tui_app.pending_session_id = sid;
      pending_id = id;
      pending_text = text;
      pending_files = [];
      pending_delivery = Tui_app.Queue;
      pending_admitted_at = Message.now_ms ();
    }
  in
  let state =
    {
      state with
      queued =
        [
          pending "msg_q1" "queued one";
          pending "msg_q2" "queued two";
          pending "msg_q3" "queued three";
        ];
    }
  in
  let state, action =
    Tui_app.dispatch_command state "session.queued_prompts"
  in
  assert_ (action = Tui_app.Continue) "queued dialog continues";
  assert_
    (match state.dialog with
     | Some (Tui_app.Queued_prompts, dialog) ->
         List.length dialog.options = 3
         && dialog.title = "Queued prompts"
     | _ -> false)
    "queued dialog options";
  (* select second: delivery becomes steer, dialog closes *)
  let state, _ = Tui_app.select_dialog state Tui_app.Queued_prompts "1" in
  assert_ (state.dialog = None) "steer closes dialog";
  assert_
    (match state.queued with
     | [ one; two; _three ] ->
         one.pending_delivery = Tui_app.Queue
         && two.pending_text = "queued two"
         && two.pending_delivery = Tui_app.Steer
     | _ -> false)
    "steer changes delivery";
  (* ctrl+d deletes, ctrl+u undoes into the input *)
  let state, _ = Tui_app.dispatch_command state "session.queued_prompts" in
  let ctrl_d = `Key (`ASCII 'd', [ `Ctrl ]) in
  let state, _ = Tui_app.step_term_event state ctrl_d in
  assert_ (List.length state.queued = 2) "ctrl+d deletes queued";
  let ctrl_u = `Key (`ASCII 'u', [ `Ctrl ]) in
  let state, _ = Tui_app.step_term_event state ctrl_u in
  assert_ (List.length state.queued = 1) "ctrl+u removes queued";
  assert_ (state.input.text = "queued three") "ctrl+u restores input";
  assert_ (state.dialog = None) "last queued closes dialog";
  (* empty queue: command is a no-op (enabled guard) *)
  let state, action =
    Tui_app.dispatch_command state "session.queued_prompts"
  in
  assert_ (action = Tui_app.Continue && state.dialog = None)
    "empty queued no dialog";

  (* prompt.images.view opens image preview from draft chips;
     session.media.view is the session gallery (rich-gated);
     no images is a no-op *)
  let _session, state = make_state () in
  let state, action = Tui_app.dispatch_command state "session.media.view" in
  assert_ (action = Tui_app.Continue && state.panel = None)
    "media view empty no-op";
  let chip =
    {
      Tui_input.uri = "data:image/png;base64,AAAA";
      name = Some "shot.png";
      path = None;
      label = "[Image 1]";
      start = 0;
      stop = 9;
    }
  in
  let state = { state with input = { state.input with files = [ chip ] } } in
  let state, _ = Tui_app.dispatch_command state "prompt.images.view" in
  assert_
    (match state.panel with
     | Some (Tui_app.Image_preview, _) ->
         List.length state.screens.images = 1
     | _ -> false)
    "media view opens preview";

  (* model.cycle_recent walks recent_rank order with wrap;
     cycle_favorite with none toasts *)
  let models =
    [
      model_entry "p0" "m0" (Some 0) None;
      model_entry "p1" "m1" (Some 1) None;
      model_entry "p2" "m2" (Some 2) None;
    ]
  in
  let _session, state = make_state ~models () in
  let state, action = Tui_app.dispatch_command state "model.cycle_recent" in
  assert_ (action = Tui_app.Model_selected "p1/m1") "cycle recent next";
  let state, action =
    Tui_app.dispatch_command state "model.cycle_recent_reverse"
  in
  assert_ (action = Tui_app.Model_selected "p0/m0") "cycle recent reverse";
  let _state, action =
    Tui_app.dispatch_command state "model.cycle_favorite"
  in
  assert_ (action = Tui_app.Continue) "cycle favorite empty toasts";

  (* session.messages_last_user jumps without error *)
  let _session, state = make_state () in
  let _state, action =
    Tui_app.dispatch_command state "session.messages_last_user"
  in
  assert_ (action = Tui_app.Continue) "messages_last_user continues";

  (* z-order: toast (2600) renders over the diff viewer (2500)
     but stays under a dialog (3000) *)
  let _session, state = make_state () in
  let state =
    Tui_app.show_toast state
      (Tui_screens.toast_make ~variant:Tui_screens.Toast_info "toast-marker")
  in
  let state, _ = Tui_app.dispatch_command state "diff.open" in
  let rendered =
    Tui_app.render_lines ~color:false ~width:120 ~height:36 state
    |> String.concat "\n"
  in
  assert_ (contains rendered "toast-marker") "toast over diff viewer";
  let state, _ = Tui_app.dispatch_command state "model.list" in
  let rendered =
    Tui_app.render_lines ~color:false ~width:120 ~height:36 state
    |> String.concat "\n"
  in
  assert_ (not (contains rendered "toast-marker")) "toast under dialog";

  print_endline "test_par27 ok"
