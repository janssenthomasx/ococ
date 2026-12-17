(* Batch26 tui19: panel render input/focus, dialog fit/tight,
   leader config validation, JSX reactive approximation. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let () = Unix.putenv "OPENCODE_PLUGIN_RUNTIME" "legacy" (* JS host coverage; product default is OCaml-only *)
let () =
  (* --- leader config (config/index.tsx leader.timeout) --- *)
  let cfg json =
    match Json.parse json with Ok value -> value | Error _ -> Json.Null
  in
  assert (Tui_data.leader_timeout_of_config (cfg "{}") = 2000);
  assert (
    Tui_data.leader_timeout_of_config
      (cfg {|{"leader":{"timeout":500}}|})
    = 500);
  assert (
    Tui_data.leader_timeout_of_config (cfg {|{"leader_timeout":750}|})
    = 750);
  (* v2 wins over v1 *)
  assert (
    Tui_data.leader_timeout_of_config
      (cfg {|{"leader":{"timeout":500},"leader_timeout":750}|})
    = 500);
  (* Schema.Int > 0: zero/negative/float/string fall back *)
  assert (
    Tui_data.leader_timeout_of_config
      (cfg {|{"leader":{"timeout":0}}|})
    = 2000);
  assert (
    Tui_data.leader_timeout_of_config
      (cfg {|{"leader":{"timeout":-5}}|})
    = 2000);
  assert (
    Tui_data.leader_timeout_of_config
      (cfg {|{"leader":{"timeout":1.5}}|})
    = 2000);
  assert (
    Tui_data.leader_timeout_of_config
      (cfg {|{"leader":{"timeout":"500"}}|})
    = 2000);

  (* --- dialog fit/tight (ui/dialog.tsx) --- *)
  let options =
    List.init 8 (fun i ->
        Tui_dialog.make_item ~value:(string_of_int i)
          ~title:(Printf.sprintf "item-%d" i) ())
  in
  let long_description = String.concat " " (List.init 120 (fun _ -> "word")) in
  let fit_dialog =
    Tui_dialog.create ~color_enabled:false ~kind:Tui_dialog.Commands
      ~title:"T" ~title_placeholder:"Search" ~fit:true
      ~description:long_description
      ~footer_actions:[ ("select", "enter") ] options
  in
  let plain_dialog =
    Tui_dialog.create ~color_enabled:false ~kind:Tui_dialog.Commands
      ~title:"T" ~title_placeholder:"Search"
      ~description:long_description
      ~footer_actions:[ ("select", "enter") ] options
  in
  (* tall terminal: fit keeps the usual top gap, not tight *)
  let lay = Tui_dialog.layout ~width:100 ~height:40 fit_dialog in
  assert (not lay.tight);
  assert (lay.box_y = 10);
  (* short terminal: fit raises the box so nothing is cut *)
  let lay = Tui_dialog.layout ~width:100 ~height:16 fit_dialog in
  let plain = Tui_dialog.layout ~width:100 ~height:16 plain_dialog in
  assert (plain.box_y = 4);
  assert (lay.box_y < plain.box_y);
  assert (lay.box_y = 0);
  (* very short: tight drops pad/gap rows *)
  let lay = Tui_dialog.layout ~width:100 ~height:10 fit_dialog in
  assert lay.tight;
  assert (lay.header_y = lay.box_y);
  assert (lay.list_y = lay.box_y + lay.header_height);
  let rendered =
    Tui_dialog.render_lines ~color:false ~width:100 ~height:10
      fit_dialog
  in
  assert (List.length rendered = 10);
  assert (contains (String.concat "\n" rendered) "T");
  (* pixel dialog_image fit/tight helpers *)
  assert (Tui_pixel.dialog_tight ~fit:true ~height:10 ~content_height:12);
  assert (
    not (Tui_pixel.dialog_tight ~fit:false ~height:10 ~content_height:12));
  assert (
    Tui_pixel.dialog_top ~fit:true ~centered:false ~height:16
      ~content_height:14 ~tight:false
    = 3);
  assert (
    Tui_pixel.dialog_top ~fit:false ~centered:false ~height:16
      ~content_height:14 ~tight:false
    = 4);

  (* --- panel render input + focus events (app state) --- *)
  let session = Session.create_new ~title:"Panel" () in
  ignore
    (Session.add_message session
       (Message.User
          {
            base =
              { id = "msg_u"; metadata = None; time_created = 1_000L };
            text = "hi";
            files = None;
            agents = None;
            skills = None;
          }));
  let tui =
    Tui.create ~model:"mock-1" ~provider:"mock" ~model_label:"Mock"
      ~provider_label:"MockProv" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  let screens =
    {
      Tui_screens.default_data with
      plugin_panel = Some ("plug", "mypanel", "panel");
      plugin_slot_texts = [ ("append", "session.panel", "old") ];
    }
  in
  let state =
    Tui_app.create ~width:160 ~height:40 ~screens tui
  in
  let input = Tui_app.plugin_slot_input state in
  assert (input.name = "mypanel");
  assert (input.presentation = "panel");
  assert (input.session_id = session.Session.id);
  assert (input.width > 0);
  assert (not input.focused);
  (* focus callback event *)
  let state =
    Tui_app.apply_plugin_slots state
      [ ("append", "session.panel", "new") ]
      [ Tui_plugin_js.Panel_focus ]
  in
  assert state.plugin_panel_focused;
  assert ((Tui_app.plugin_slot_input state).focused);
  (* toggleFullscreen event *)
  let state =
    Tui_app.apply_plugin_slots state []
      [ Tui_plugin_js.Panel_toggle "fullscreen" ]
  in
  assert ((Tui_app.plugin_slot_input state).presentation = "fullscreen");
  (* close event *)
  let state =
    Tui_app.apply_plugin_slots state [] [ Tui_plugin_js.Panel_close ]
  in
  assert (state.screens.plugin_panel = None);
  assert (not state.plugin_panel_focused);

  (* --- JS host: real input, reactive Show/For, callbacks --- *)
  let dir = Filename.temp_file "tui19" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let entry = Filename.concat dir "plugin.mjs" in
  let oc = open_out entry in
  output_string oc
    {|
let count = 1;
export default {
  id: "panelplug",
  setup(ctx) {
    ctx.ui.panel.open("mypanel");
    ctx.ui.slot({
      append: "session.panel",
      render: (input) => {
        if (input.focused) input.toggleFullscreen();
        return { type: "box", props: { children: [
          { type: "text", props: { children: `name=${input.name} sid=${input.sessionID} w=${input.width} pres=${input.presentation} foc=${input.focused} count=${count}` } },
          { type: "Show", props: { when: () => count > 1, fallback: { type: "text", props: { children: "small" } }, children: { type: "text", props: { children: "big" } } } },
          { type: "For", props: { each: () => ["a", "b"].slice(0, count), children: (item) => ({ type: "text", props: { children: "row-" + item } }) } },
        ] } };
      },
    });
    ctx.keymap.layer(() => ({ commands: [{
      id: "panelplug.bump", title: "Bump",
      run: () => { count = 2; },
    }] }));
  },
};
|};
  close_out oc;
  (match Tui_plugin_js.load entry with
   | Error message -> failwith ("load: " ^ message)
   | Ok loaded ->
       let input : Tui_plugin_js.slot_input =
         {
           session_id = "ses_1";
           name = "mypanel";
           width = 42;
           presentation = "panel";
           focused = false;
         }
       in
       let texts, events = Tui_plugin_js.render_slots loaded input in
       let joined =
         String.concat "\n" (List.map (fun (_, _, t) -> t) texts)
       in
       assert (contains joined "name=mypanel");
       assert (contains joined "sid=ses_1");
       assert (contains joined "w=42");
       assert (contains joined "pres=panel");
       assert (contains joined "foc=false");
       assert (contains joined "count=1");
       assert (contains joined "small");
       assert (contains joined "row-a");
       assert (not (contains joined "row-b"));
       assert (events = []);
       (* dispatch mutates the signal; re-render is reactive *)
       (match Tui_plugin_js.dispatch loaded ~id:"panelplug.bump" () with
        | Ok _ -> ()
        | Error message -> failwith ("dispatch: " ^ message));
       let texts, _ = Tui_plugin_js.render_slots loaded input in
       let joined =
         String.concat "\n" (List.map (fun (_, _, t) -> t) texts)
       in
       assert (contains joined "count=2");
       assert (contains joined "big");
       assert (contains joined "row-b");
       (* focused input: render callback toggleFullscreen fires *)
       let _texts, events =
         Tui_plugin_js.render_slots loaded
           { input with focused = true }
       in
       assert (
         List.exists
           (function
             | Tui_plugin_js.Panel_toggle "fullscreen" -> true
             | _ -> false)
           events);
       Tui_plugin_js.deactivate loaded);
  print_endline "test_tui19 ok"
