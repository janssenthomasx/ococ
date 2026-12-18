(* layoutfix: slot_render input width. The original passes
   width only on session.panel (panel-host.tsx right-pane
   width); app/home.footer/session.composer.top claims align
   against the full terminal. Reporting the sidebar width
   misplaced middle/right slot claims, and home reported 0. *)

open Ocaml_opencode_lib

let () =
  let session = Session.create_new ~title:"Layout" () in
  let tui =
    Tui.create ~model:"mock-1" ~provider:"mock" ~model_label:"Mock"
      ~provider_label:"MockProv" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  (* no panel: full terminal width, not sidebar/0 *)
  let state = Tui_app.create ~width:160 ~height:40 tui in
  let input = Tui_app.plugin_slot_input state in
  assert (input.width = 160);
  assert (input.name = "");
  (* panel open: right-pane width, narrower than terminal *)
  let screens =
    {
      Tui_screens.default_data with
      plugin_panel = Some ("plug", "mypanel", "panel");
    }
  in
  let state = Tui_app.create ~width:160 ~height:40 ~screens tui in
  let input = Tui_app.plugin_slot_input state in
  assert (input.name = "mypanel");
  assert (input.width > 0 && input.width < 160);
  (* fullscreen panel: whole frame *)
  let state =
    Tui_app.apply_plugin_slots state []
      [ Tui_plugin_js.Panel_toggle "fullscreen" ]
  in
  let input = Tui_app.plugin_slot_input state in
  assert (input.presentation = "fullscreen");
  assert (input.width = 160);
  print_endline "layoutfix ok"
