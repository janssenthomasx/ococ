(* par109 TUI backlog: palette remote session.get lookup,
   model discovering auto-rebuild (wiring tick re-feed, covered
   here at the dialog level), scrollAcceleration/speed.
   Original: component/command-palette.tsx, dialog-model.tsx,
   util/scroll.ts getScrollAcceleration. *)
open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("assert failed: " ^ name)

let session_id = "ses_" ^ String.make 26 'b'

let entry =
  Tui_dialog.make_session_entry ~id:session_id ~title:"Remote fix"
    ~directory:"/work/repo" ~project_id:"proj_1" ()

let () =
  (* remote hit prepends the session row *)
  let palette =
    Tui_dialog.command_palette ~sessions:[] ~filter:session_id
      ~remote_session:entry ()
  in
  check "remote row first"
    (match Tui_dialog.visible_options palette with
     | first :: _ ->
         first.value = "session:" ^ session_id && first.title = "Remote fix"
     | [] -> false);
  (* remote entry for another id is ignored *)
  let other =
    Tui_dialog.make_session_entry ~id:("ses_" ^ String.make 26 'c')
      ~title:"Other" ()
  in
  let palette =
    Tui_dialog.command_palette ~sessions:[] ~filter:session_id
      ~remote_session:other ()
  in
  check "remote mismatch ignored"
    (not
       (List.exists
          (fun (item : Tui_dialog.item) -> item.title = "Other")
          (Tui_dialog.visible_options palette)));
  (* Searching only while loading *)
  let searching =
    Tui_dialog.command_palette ~sessions:[] ~filter:session_id
      ~searching:true ()
  in
  check "searching view" (searching.no_match_view = Some "Searching session\u{2026}");
  let settled =
    Tui_dialog.command_palette ~sessions:[] ~filter:session_id ()
  in
  check "settled no searching" (settled.no_match_view = None);
  (* local exact id fallback: any local id, not only ses_ shape *)
  let local =
    Tui_dialog.make_session_entry ~id:"custom-id" ~title:"Local" ()
  in
  check "palette_session_id local fallback"
    (Tui_dialog.palette_session_id ~sessions:[ local ] " custom-id "
     = Some "custom-id");
  check "palette_session_id unknown plain"
    (Tui_dialog.palette_session_id ~sessions:[ local ] "nope" = None);
  let palette =
    Tui_dialog.command_palette ~sessions:[ local ] ~filter:"custom-id" ()
  in
  check "local fallback row"
    (match Tui_dialog.visible_options palette with
     | first :: _ -> first.value = "session:custom-id"
     | [] -> false);

  (* scroll: default speed 3, fractional speed accumulates,
     acceleration grows over a rapid burst and resets *)
  let session = Session.create_new ~title:"t" () in
  let tui =
    Tui.create ~model:"m" ~provider:"p" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  let state = Tui_app.create ~width:120 ~height:30 tui in
  let _, delta = Tui_app.scroll_step ~now:100. state `Down in
  check "default speed 3" (delta = 3);
  let stored speed acceleration (setting : Tui_dialogs.setting) =
    match setting.path with
    | [ "scroll"; "speed" ] -> Some (Tui_dialogs.SNumber speed)
    | [ "scroll"; "acceleration" ] -> Some (Tui_dialogs.SBool acceleration)
    | _ -> None
  in
  let state =
    Tui_app.create ~width:120 ~height:30
      ~settings_stored:(stored 0.5 false) tui
  in
  let state, d1 = Tui_app.scroll_step ~now:100. state `Down in
  let _state, d2 = Tui_app.scroll_step ~now:101. state `Down in
  check "fractional accumulates" (d1 = 0 && d2 = 1);
  let state =
    Tui_app.create ~width:120 ~height:30
      ~settings_stored:(stored 3. true) tui
  in
  let state, a1 = Tui_app.scroll_step ~now:100. state `Down in
  let state, a2 = Tui_app.scroll_step ~now:100.05 state `Down in
  let state, a3 = Tui_app.scroll_step ~now:100.10 state `Down in
  let _state, a4 = Tui_app.scroll_step ~now:101. state `Down in
  check "acceleration burst grows" (a1 = 1 && a2 = 1 && a3 = 3);
  check "acceleration resets after pause" (a4 = 1);
  print_endline "test_par109 ok"
