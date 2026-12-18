(* par81: Plugins dialog 1:1 (plugins.tsx DialogSelect, large):
   title + Search, Server category, failed x gutter + footer,
   view error enter / show internal ctrl+a footer hints. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let enter = `Key (`ASCII 'M', [ `Ctrl ])
let esc = `Key (`Escape, [])
let step state event = Tui_app.step_term_event state event
let dialog_kind state = Option.map fst state.Tui_app.dialog

let lines_text state =
  Tui_app.render_lines ~color:false ~width:(Tui_app.width state)
    ~height:(Tui_app.height state) state
  |> String.concat "\n"

let make_state entries =
  let session = Session.create_new ~title:"t" () in
  let tui =
    Tui.create ~agent:"build" ~model:"big-pickle" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  Tui_app.set_screens state
    { Tui_screens.default_data with plugin_entries = entries }

let () =
  Unix.putenv "HOME" "/home/tester";
  (* screenshot case: failed local server plugin, no id *)
  let entries =
    Tui_feature.plugin_entries_of_infos
      [
        {
          Plugin.id = None;
          source =
            Plugin.Local "/home/tester/.config/opencode/plugins/claude-mem.js";
          features = { Plugin.no_features with server = true };
          state = Plugin.Failed { error = "kaboom"; ref_ = None };
        };
      ]
  in
  let state = make_state entries in
  let state, _ = Tui_app.dispatch_command state "plugins.list" in
  (* DialogSelect dialog, not a fullscreen panel *)
  assert (dialog_kind state = Some Tui_app.Plugins_list);
  assert (state.Tui_app.panel = None);
  (match state.Tui_app.dialog with
   | Some (_, dialog) ->
       assert (dialog.Tui_dialog.title = "Plugins");
       assert (dialog.Tui_dialog.title_placeholder = "Search");
       assert (dialog.Tui_dialog.size = Tui_dialog.Large);
       assert (not dialog.Tui_dialog.search_in_title);
       (* par84: secondary (show internal) left, primary
          (view error enter) right *)
       assert (
         dialog.Tui_dialog.footer_actions
         = [ ("show internal", "ctrl+a"); ("view error", "enter") ]);
       assert (dialog.Tui_dialog.footer_secondary = 1);
       (match dialog.Tui_dialog.options with
        | [ item ] ->
            assert (item.Tui_dialog.category = Some "Server");
            assert (
              item.Tui_dialog.title
              = "~/.config/opencode/plugins/claude-mem.js");
            assert (item.Tui_dialog.footer = Some "failed, local");
            assert item.Tui_dialog.footer_danger;
            assert (item.Tui_dialog.gutter = Some "x")
        | _ -> assert false)
   | None -> assert false);
  let text = lines_text state in
  assert (contains text "Plugins");
  assert (contains text "Search");
  assert (contains text "Server");
  assert (contains text "~/.config/opencode/plugins/claude-mem.js");
  assert (contains text "failed, local");
  assert (contains text "view error");
  assert (contains text "show internal");
  assert (contains text "ctrl+a");
  (* search filters by target text *)
  let state, _ = step state (`Key (`ASCII 'c', [])) in
  let state, _ = step state (`Key (`ASCII 'l', [])) in
  assert (contains (lines_text state) "claude-mem");
  let state, _ = step state (`Key (`ASCII 'z', [])) in
  let state, _ = step state (`Key (`ASCII 'z', [])) in
  assert (contains (lines_text state) "No results found");
  let state, _ = step state esc in
  assert (dialog_kind state = None);
  (* enter on failed server entry opens error detail, esc returns *)
  let state = make_state entries in
  let state, _ = Tui_app.dispatch_command state "plugins.list" in
  let state, _ = step state enter in
  assert (contains (lines_text state) "Server plugin error");
  assert (contains (lines_text state) "kaboom");
  let state, _ = step state esc in
  assert (dialog_kind state = Some Tui_app.Plugins_list);
  assert (state.Tui_app.plugin_detail = None);
  (* ctrl+a toggles internal, footer flips *)
  let state, _ = step state (`Key (`ASCII 'a', [ `Ctrl ])) in
  assert (contains (lines_text state) "hide internal");
  let state, _ = step state (`Key (`ASCII 'a', [ `Ctrl ])) in
  assert (contains (lines_text state) "show internal");
  (* empty inventory: DialogSelect default empty text *)
  let state = make_state [] in
  let state, _ = Tui_app.dispatch_command state "plugins.list" in
  assert (contains (lines_text state) "No items available");
  assert (not (contains (lines_text state) "No plugins installed"));
  print_endline "test_par81 ok"
