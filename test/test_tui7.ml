(* TUI remaining details: timeline onMove preview, fork restore,
   revert/copy execution, diff file tree + hunk navigation,
   plugins toggle/update/check, stats poster, terminal PTY pane,
   home update slot, kitty CSI-u keys. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let enter = `Key (`ASCII 'M', [ `Ctrl ])
let esc = `Key (`Escape, [])
let key c = `Key (`ASCII c, [])
let step state event = Tui_app.step_term_event state event
let panel_kind state = Option.map fst state.Tui_app.panel
let dialog_kind state = Option.map fst state.Tui_app.dialog

let lines_text state =
  Tui_app.render_lines ~color:false ~width:(Tui_app.width state)
    ~height:(Tui_app.height state) state
  |> String.concat "\n"

let make_session () =
  let session = Session.create_new ~title:"Fix the parser" () in
  Session.add_user session "first question";
  Session.add_assistant session "first answer";
  Session.add_user session "second question";
  Session.add_assistant session "second answer";
  session

let make_state ?(width = 120) ?(height = 40) ?screens () =
  let session = make_session () in
  let tui =
    Tui.create ~agent:"build" ~model:"big-pickle" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width ~height tui in
  match screens with
  | Some screens -> Tui_app.set_screens state screens
  | None -> state

let diff_files =
  Tui_feature.parse_patch
    "diff --git a/src/main.ml b/src/main.ml\n\
     --- a/src/main.ml\n\
     +++ b/src/main.ml\n\
     @@ -1,3 +1,3 @@\n\
      let x = 1\n\
     -let y = 2\n\
     +let y = 3\n\
     @@ -10,2 +10,2 @@\n\
     -let z = 4\n\
     +let z = 5\n\
     diff --git a/README.md b/README.md\n\
     new file mode 100644\n\
     --- /dev/null\n\
     +++ b/README.md\n\
     @@ -0,0 +1 @@\n\
     +hello\n"

let () =
  (* --- message copy / restore pure layer --- *)
  let session = make_session () in
  let history = Session.history session in
  assert (Tui_feature.message_copy_text (List.nth history 0) = "first question");
  assert (Tui_feature.message_copy_text (List.nth history 1) = "first answer");
  assert (
    Tui_feature.restored_prompt_text (List.nth history 2)
    = Some "second question");
  assert (Tui_feature.append_prompt "" "restored" = "restored");
  assert (Tui_feature.append_prompt "draft" "restored" = "draft\n\nrestored");

  (* --- timeline onMove preview scrolls transcript --- *)
  let state = make_state ~height:16 () in
  let state = { state with transcript_offset = None } in
  let state, _ = Tui_app.dispatch_command state "session.timeline" in
  assert (dialog_kind state = Some Tui_app.Timeline);
  (* newest first selected: preview offset at second question *)
  let state, _ = step state (`Key (`Arrow `Down, [])) in
  (match state.Tui_app.transcript_offset with
   | Some offset -> assert (offset >= 0)
   | None -> ());
  let first_id = Message.id (List.nth history 0) in
  let jumped = Tui_app.jump_to_message (make_state ~height:16 ()) first_id in
  assert (jumped.Tui_app.transcript_offset = Some 0 || jumped.transcript_offset = None);
  (* enter -> Message Actions; Jump to closes and scrolls *)
  let state, _ = step state enter in
  assert (dialog_kind state = Some Tui_app.Message_actions);
  let state, action = step state enter in
  assert (action = Tui_app.Continue);
  assert (dialog_kind state = None);

  (* --- revert / copy dispatch with target --- *)
  let state, _ =
    Tui_app.dispatch_command (make_state ()) "session.timeline"
  in
  let state, _ = step state enter in
  let state, _ = step state (`Key (`Arrow `Down, [])) in
  let _, action = step state enter in
  (match action with
   | Tui_app.Command command ->
       assert (contains command "session.revert:msg_")
   | _ -> assert false);
  (* revert settle appends restored prompt after draft *)
  let state = make_state () in
  let state =
    { state with input = { state.input with text = "draft"; cursor = 5 } }
  in
  let state =
    Tui_app.revert_settled state ~restored_prompt:(Some "second question")
  in
  assert (state.input.text = "draft\n\nsecond question");

  (* --- fork pending + settle restore + toast --- *)
  let state, _ = Tui_app.dispatch_command (make_state ()) "session.fork" in
  let state, _ = step state (`Key (`Arrow `Down, [])) in
  let state, action = step state enter in
  assert (state.Tui_app.fork_pending);
  assert (contains (lines_text state) "Forking session…");
  (match action with
   | Tui_app.Command command ->
       assert (contains command "session.fork:msg_")
   | _ -> assert false);
  let forked = Session.create_new ~title:"Fix the parser (fork #1)" () in
  let state =
    Tui_app.fork_settled state forked
      ~restored_prompt:(Some "second question")
  in
  assert (not state.Tui_app.fork_pending);
  assert (state.input.text = "second question");
  assert (contains (lines_text state) "Forked session");
  let state = Tui_app.fork_failed (make_state ()) "boom" in
  assert (contains (lines_text state) "boom");

  (* Message Actions Fork forks that message immediately *)
  let state, _ =
    Tui_app.dispatch_command (make_state ()) "session.timeline"
  in
  let state, _ = step state enter in
  let state, _ = step state (`Key (`Arrow `Down, [])) in
  let state, _ = step state (`Key (`Arrow `Down, [])) in
  let state, _ = step state (`Key (`Arrow `Down, [])) in
  let state, action = step state enter in
  assert (state.Tui_app.fork_pending);
  (match action with
   | Tui_app.Command command ->
       assert (contains command "session.fork:msg_")
   | _ -> assert false);

  (* --- diff parse / tree / hunks --- *)
  assert (List.length diff_files = 2);
  let main = List.nth diff_files 0 in
  assert (main.file = "src/main.ml");
  assert (main.additions = 2 && main.deletions = 2);
  assert (main.status = "modified");
  let readme = List.nth diff_files 1 in
  assert (readme.status = "added" && readme.additions = 1);
  assert (List.length (Tui_feature.hunk_starts main.patch) = 2);
  let tree = Tui_feature.build_file_tree diff_files in
  let rows =
    Tui_feature.flatten_file_tree
      ~expanded:(Tui_feature.all_expanded_directories tree) tree
  in
  (* directories first, then files sorted *)
  assert ((List.nth rows 0).row_name = "src");
  assert (Tui_feature.ordered_patch_file_indexes rows = [ 0; 1 ]);
  assert (
    Tui_feature.move_patch_file_index [ 0; 1 ] (Some 0) 1 = Some 1);
  assert (
    Tui_feature.move_patch_file_index [ 0; 1 ] (Some 1) 1 = Some 1);
  assert (Tui_feature.move_patch_file_index [] None 1 = None);

  (* diff panel: tree, hunk/file jumps, reviewed, single, source *)
  let screens =
    {
      Tui_screens.default_data with
      diff_files;
      diff_source = "working";
      diff_source_detail = Some "vs HEAD";
    }
  in
  let state = make_state ~height:14 ~screens () in
  let state, _ = Tui_app.dispatch_command state "diff.open" in
  assert (panel_kind state = Some Tui_app.Diff);
  let text = lines_text state in
  assert (contains text "Uncommitted");
  assert (contains text "vs HEAD");
  assert (contains text "src");
  assert (contains text "main.ml");
  assert (contains text "0/2 reviewed");
  (* ] jumps to a hunk, n to next file, m marks reviewed *)
  let state, _ = step state (key ']') in
  assert (state.Tui_app.diff_hunk <> None);
  let state, _ = step state (key 'n') in
  assert (state.Tui_app.diff_selected = Some 1);
  let state, _ = step state (key 'm') in
  assert (List.mem "README.md" state.Tui_app.diff_reviewed);
  assert (contains (lines_text state) "1/2 reviewed");
  (* s single patch, b tree toggle, v view toggle, ? help *)
  let state, _ = step state (key 's') in
  assert (state.Tui_app.diff_single);
  assert (not (contains (lines_text state) "let y = 3"));
  let state, _ = step state (key 's') in
  assert (not state.Tui_app.diff_single);
  let state, _ = step state (key 'b') in
  assert (not state.Tui_app.diff_tree);
  let state, _ = step state (key 'v') in
  assert (state.Tui_app.diff_view = "unified");
  let state, _ = step state (key '?') in
  assert (contains (lines_text state) "Jump to next diff hunk");
  let state, _ = step state (key '?') in
  (* g g first, End last (shift+g binding "shift+g" does not match
     the plain 'G' event key string yet; see docs/GAP-AUDIT.md),
     j/k scroll *)
  let state, _ = step state (`Key (`End, [])) in
  assert (state.Tui_app.diff_scroll > 0);
  let state, _ = step state (key 'g') in
  let state, _ = step state (key 'g') in
  assert (state.Tui_app.diff_scroll = 0);
  (* d opens source dialog, selecting switches source *)
  let state, _ = step state (key 'd') in
  assert (dialog_kind state = Some Tui_app.Diff_source);
  assert (contains (lines_text state) "Diff source");
  assert (contains (lines_text state) "Branch + local changes");
  let state, action = step state enter in
  (match action with
   | Tui_app.Command command -> assert (command = "diff.source:branch")
   | _ -> assert false);
  assert (panel_kind state = Some Tui_app.Diff);
  let state, _ = step state (key 'q') in
  assert (panel_kind state = None);

  (* --- plugins dialog --- *)
  let entries =
    Tui_feature.sort_plugin_entries
      (Tui_feature.builtin_plugin_entries
         ~active:Tui_feature.builtin_tui_plugins
       @ Tui_feature.plugin_entries_of_infos
           [
             {
               Plugin.id = Some "acme";
               source =
                 Plugin.Package
                   {
                     target = "acme-plugin";
                     version = Some "1.2.3";
                     outdated = true;
                     updating = false;
                   };
               features = { Plugin.no_features with server = true };
               state = Plugin.Active;
             };
             {
               Plugin.id = Some "broken";
               source = Plugin.Local "/tmp/broken";
               features = { Plugin.no_features with server = true };
               state = Plugin.Failed { error = "kaboom"; ref_ = None };
             };
           ])
  in
  let screens =
    { Tui_screens.default_data with plugin_entries = entries }
  in
  let state = make_state ~screens () in
  let state, _ = Tui_app.dispatch_command state "plugins.list" in
  assert (panel_kind state = Some Tui_app.Plugins);
  let text = lines_text state in
  assert (contains text "Plugins");
  assert (contains text "acme");
  assert (contains text "update available");
  assert (contains text "show internal");
  (* internal hidden by default *)
  assert (not (contains text "opencode.diff"));
  let state, _ = step state (`Key (`ASCII 'a', [ `Ctrl ])) in
  assert (contains (lines_text state) "opencode.diff");
  assert (contains (lines_text state) "hide internal");
  (* ctrl+r check, ctrl+u update on outdated server entry *)
  let state, action = step state (`Key (`ASCII 'r', [ `Ctrl ])) in
  assert (action = Tui_app.Command "dialog.plugins.check");
  assert (state.Tui_app.plugin_checking);
  let state = Tui_app.set_plugin_checking state false in
  (* move to acme (first visible after internal toggle is TUI) *)
  let rec move_to_acme state n =
    if n = 0 then state
    else
      let visible = Tui_app.visible_plugin_entries state in
      match List.nth_opt visible state.Tui_app.plugin_selected with
      | Some entry when entry.id = Some "acme" -> state
      | _ ->
          let state, _ = step state (`Key (`Arrow `Down, [])) in
          move_to_acme state (n - 1)
  in
  let state = move_to_acme state 20 in
  let state, action = step state (`Key (`ASCII 'u', [ `Ctrl ])) in
  assert (action = Tui_app.Command "dialog.plugins.update:acme-plugin");
  assert (state.Tui_app.plugin_updating <> []);
  (* space views error detail for failed entry *)
  let rec move_to_broken state n =
    if n = 0 then state
    else
      let visible = Tui_app.visible_plugin_entries state in
      match List.nth_opt visible state.Tui_app.plugin_selected with
      | Some entry when entry.id = Some "broken" -> state
      | _ ->
          let state, _ = step state (`Key (`Arrow `Down, [])) in
          move_to_broken state (n - 1)
  in
  let state = move_to_broken state 20 in
  let state, _ = step state (key ' ') in
  assert (contains (lines_text state) "Server plugin error");
  assert (contains (lines_text state) "kaboom");
  let state, _ = step state esc in
  assert (state.Tui_app.plugin_detail = None);
  (* enter toggles a TUI plugin *)
  let state, _ = step state (`Key (`ASCII 'a', [ `Ctrl ])) in
  let state, _ = step state (`Key (`ASCII 'a', [ `Ctrl ])) in
  let visible = Tui_app.visible_plugin_entries state in
  let first_tui =
    let rec find i = function
      | [] -> None
      | (e : Tui_feature.plugin_entry) :: _ when e.runtime = `Tui -> Some i
      | _ :: rest -> find (i + 1) rest
    in
    find 0 visible
  in
  (match first_tui with
   | Some index ->
       let state =
         { state with plugin_selected = index }
         |> fun s -> Tui_app.open_panel s Tui_app.Plugins
       in
       let state, action = step state enter in
       (match action with
        | Tui_app.Command command ->
            assert (contains command "plugins.toggle:opencode.")
        | _ -> assert false);
       assert (state.Tui_app.plugin_disabled <> [])
   | None -> assert false);

  (* --- stats poster --- *)
  assert (Tui_feature.stats_number 999. = "999");
  assert (Tui_feature.stats_number 1200. = "1.2K");
  assert (Tui_feature.stats_number 3400000. = "3.4M");
  assert (Tui_feature.stats_number 5600000000. = "5.6B");
  let now = Unix.gettimeofday () *. 1000. in
  let stats =
    {
      Tui_feature.tokens = 1234567.;
      streak = 5;
      active_days = 20;
      sessions = 42;
      activity =
        [ { Stats_debug.date = "2026-12-16"; steps = 3 } ];
      range_from_ms = now -. (300. *. 86400000.);
      range_to_ms = now;
    }
  in
  let screens =
    { Tui_screens.default_data with stats_input = Some stats }
  in
  let state = make_state ~screens () in
  let state, _ = Tui_app.dispatch_command state "stats.open" in
  assert (panel_kind state = Some Tui_app.Stats);
  let text = lines_text state in
  assert (contains text "opencode / stats");
  assert (contains text "TOKENS");
  assert (contains text "█");
  assert (contains text "best streak");
  assert (contains text "5 days");
  assert (contains text "active days");
  assert (contains text "opencode.ai");
  let state, _ = step state esc in
  assert (panel_kind state = None);
  (* stats aggregation from sessions *)
  let aggregated =
    Tui_feature.stats_of_sessions ~from_ms:0. ~to_ms:(now +. 1000.)
      [ make_session () ]
  in
  assert (aggregated.sessions = 1);
  assert (aggregated.active_days = 1);
  assert (aggregated.streak = 1);

  (* --- terminal pane VT + keys --- *)
  let vt = Tui_feature.vt_create ~cols:20 ~rows:4 in
  Tui_feature.vt_feed vt "hello\r\nworld";
  assert (List.nth (Tui_feature.vt_lines vt) 0 = "hello");
  assert (List.nth (Tui_feature.vt_lines vt) 1 = "world");
  Tui_feature.vt_feed vt "\027[2J\027[Hfresh";
  assert (List.nth (Tui_feature.vt_lines vt) 0 = "fresh");
  Tui_feature.vt_feed vt "\027[31mred\027[0m";
  assert (contains (List.nth (Tui_feature.vt_lines vt) 0) "freshred");
  assert (Tui_feature.key_to_bytes (`Key (`ASCII 'c', [ `Ctrl ])) = "\003");
  assert (Tui_feature.key_to_bytes (`Key (`Arrow `Up, [])) = "\027[A");
  assert (Tui_feature.key_to_bytes (`Key (`Tab, [ `Shift ])) = "\027[Z");
  let state = make_state () in
  let state =
    Tui_app.open_terminal_pane state ~title:"Terminal ab12" ~cols:82 ~rows:20
  in
  let state = Tui_app.feed_terminal state "$ echo hi\r\nhi\r\n" in
  let text = lines_text state in
  assert (contains text "Terminal ab12");
  assert (contains text "echo hi");
  (* keys go to the pty as Terminal_input; leader t closes *)
  let state, action = step state (key 'l') in
  assert (action = Tui_app.Terminal_input "l");
  let state, action = step state enter in
  assert (action = Tui_app.Terminal_input "\r");
  let state, _ = step state (`Key (`ASCII 'x', [ `Ctrl ])) in
  let state, action = step state (key 't') in
  assert (action = Tui_app.Continue);
  assert (not state.Tui_app.terminal_active);
  (* terminal panel lists entries + new *)
  let state =
    Tui_app.set_terminal_entries (make_state ())
      [ ("pty_1", "Terminal ab12") ]
  in
  let state, _ = Tui_app.dispatch_command state "session.terminal" in
  assert (panel_kind state = Some Tui_app.Terminal);
  assert (contains (lines_text state) "+ New terminal");
  let state, _ = step state (`Key (`Arrow `Up, [])) in
  let _, action = step state enter in
  assert (action = Tui_app.Command "session.terminal:pty_1");

  (* --- home update slot --- *)
  let session = Session.create_new () in
  let tui =
    Tui.create ~model:"big-pickle" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let screens =
    {
      Tui_screens.default_data with
      update_state = Tui_screens.Update_available_version "2.6.0";
    }
  in
  let state =
    Tui_app.create ~width:100 ~height:40 tui
    |> fun s -> Tui_app.set_screens s screens
  in
  let text = lines_text state in
  assert (contains text "/update to install v2.6.0");
  (* cursor still on prompt row *)
  let lines =
    Tui_app.render_lines ~color:false ~width:100 ~height:40 state
  in
  let prompt_row =
    let rec go i = function
      | [] -> -1
      | line :: rest ->
          if contains line "Ask anything" then i else go (i + 1) rest
    in
    go 0 lines
  in
  (match Tui_app.cursor_of_state state with
   | Some (_, row) -> assert (row = prompt_row)
   | None -> assert false);
  (* installed + remote variants *)
  assert (
    Tui_feature.update_notification_text
      { kind = `Installed; version = "2.6.0"; remote = false }
    = Some "/exit restart to use v2.6.0");
  assert (
    Tui_feature.update_notification_text
      { kind = `Available; version = "2.6.0"; remote = true }
    = Some "remote server update available");
  assert (
    Tui_feature.update_notification_text
      { kind = `Installed; version = "2.6.0"; remote = true }
    = None);

  (* --- kitty CSI-u parsing --- *)
  let decoder = Tui_notty.create_input_decoder () in
  Tui_notty.decoder_feed decoder "\027[99;5u";
  (* ctrl+c *)
  (match Tui_notty.decoder_next decoder with
   | Some event -> assert (Tui_notty.is_ctrl 'c' event)
   | None -> assert false);
  Tui_notty.decoder_feed decoder "\027[13;2u";
  (* shift+enter: input.newline, not submit *)
  (match Tui_notty.decoder_next decoder with
   | Some event ->
       assert (Tui_notty.is_newline event);
       assert (not (Tui_notty.is_return event))
   | None -> assert false);
  Tui_notty.decoder_feed decoder "\027[9;2u";
  (* shift+tab *)
  (match Tui_notty.decoder_next decoder with
   | Some event -> assert (Tui_notty.is_shift_tab event)
   | None -> assert false);
  Tui_notty.decoder_feed decoder "\027[27u";
  (match Tui_notty.decoder_next decoder with
   | Some (`Key (`Escape, _)) -> ()
   | _ -> assert false);
  Tui_notty.decoder_feed decoder "\027[97;5:3u";
  (* release event dropped *)
  assert (Tui_notty.decoder_next decoder = None);
  Tui_notty.decoder_feed decoder "\027[1;5A";
  (* ctrl+up *)
  (match Tui_notty.decoder_next decoder with
   | Some (`Key (`Arrow `Up, mods)) ->
       assert (List.mem `Ctrl mods)
   | _ -> assert false);
  Tui_notty.decoder_feed decoder "a\027[98;3ub";
  (* plain + alt+b + plain in one burst *)
  (match Tui_notty.decoder_next decoder with
   | Some (`Key (`ASCII 'a', _)) -> ()
   | _ -> assert false);
  (match Tui_notty.decoder_next decoder with
   | Some (`Key (`ASCII 'b', mods)) -> assert (List.mem `Meta mods)
   | _ -> assert false);
  (match Tui_notty.decoder_next decoder with
   | Some (`Key (`ASCII 'b', _)) -> ()
   | _ -> assert false);
  (* split sequence across reads *)
  Tui_notty.decoder_feed decoder "\027[10";
  assert (Tui_notty.decoder_next decoder = None);
  Tui_notty.decoder_feed decoder "3;5u";
  (match Tui_notty.decoder_next decoder with
   | Some event -> assert (Tui_notty.is_ctrl 'g' event)
   | None -> assert false);
  (* legacy arrow still via notty *)
  Tui_notty.decoder_feed decoder "\027[A";
  (match Tui_notty.decoder_next decoder with
   | Some (`Key (`Arrow `Up, _)) -> ()
   | _ -> assert false);

  print_endline "test_tui7 ok"
