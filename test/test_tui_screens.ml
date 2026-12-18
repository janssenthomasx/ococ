open Ocaml_opencode_lib

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let any_contains lines needle = List.exists (fun line -> contains line needle) lines

let () =
  (* DialogOpen *)
  assert (Tui_screens.open_time_ago ~now_ms:1_000_000.0 999_000.0 = "now");
  assert (Tui_screens.open_time_ago ~now_ms:3_600_000.0 0.0 = "1h");
  assert (Tui_screens.open_time_ago ~now_ms:(86400000.0 *. 40.0) 0.0 = "1mo");
  let session id updated attention in_tab : Tui_screens.open_session =
    {
      session_id = id;
      title = "t" ^ id;
      directory = "/home/u/proj";
      project_name = Some "proj";
      project_canonical = Some "/home/u/proj";
      updated_ms = updated;
      attention;
      running = false;
      in_tab;
      parent_id = None;
      archived = false;
    }
  in
  let sessions =
    [ session "a" 100.0 false true; session "b" 50.0 true true;
      session "c" 200.0 false false ]
  in
  let visible =
    Tui_screens.open_visible_sessions ~filter:"" ~matched_id:None sessions
  in
  (* attention first; open tab without attention excluded *)
  assert (List.map (fun s -> s.Tui_screens.session_id) visible = [ "b"; "c" ]);
  let visible =
    Tui_screens.open_visible_sessions ~filter:"x" ~matched_id:None sessions
  in
  assert (List.length visible = 3);
  assert (
    Tui_screens.open_decode_target
      (Tui_screens.open_encode_target
         (Tui_screens.Open_project
            { directory = "/x"; project_id = Some "p1" }))
    = Some (Tui_screens.Open_project { directory = "/x"; project_id = Some "p1" }));
  assert (
    Tui_screens.open_refresh_failed ~sessions_failed:true
      ~projects_failed:true
    = "Could not refresh sessions and projects.");
  let dialog =
    Tui_screens.open_dialog ~color_enabled:false ~now_ms:1_000_000.0 ~home:"/home/u"
      ~current_directory:"/home/u/proj" ~current_session_id:None ~filter:""
      ~matched_id:None sessions
      [
        {
          project_id = Some "p1";
          canonical = "/home/u/proj";
          name = Some "proj";
          vcs_git = true;
        };
        { project_id = None; canonical = "/"; name = None; vcs_git = false };
      ]
  in
  let lines = Tui_dialog.render_lines ~width:100 ~height:30 dialog in
  assert (any_contains lines "Search sessions and projects");
  assert (any_contains lines "Sessions");
  assert (any_contains lines "Projects");
  assert (any_contains lines "~/proj →");
  (* DialogWorkspaces *)
  assert (
    Tui_screens.workspaces_empty_lines (Tui_screens.Workspaces_failed "boom")
    = [ "Could not load worktrees"; "boom";
        "Close and reopen Worktrees to try again." ]);
  let roots : Worktree.directory_entry list =
    [
      { directory = "/repo"; strategy = None };
      { directory = "/repo-wt"; strategy = Some "git" };
    ]
  in
  let dialog =
    Tui_screens.workspaces_dialog ~color_enabled:false ~roots
      ~current_directory:(Some "/repo") ~sessions:[] ~project_id:"p"
      ~home:"/home/u" ~to_delete:(Some "/repo-wt") ~removing:None ()
  in
  let lines = Tui_dialog.render_lines ~width:120 ~height:30 dialog in
  assert (any_contains lines "Worktrees"); (* par84: default Search placeholder *)
  assert (any_contains lines "Current");
  assert (any_contains lines "Press ctrl+d again to confirm");
  assert (
    Tui_screens.workspace_decode "/repo-wt\nroot"
    = Some (Worktree.Directory { directory = "/repo-wt"; subdirectory = false }));
  (* DialogHighlights *)
  let items : Tui_screens.highlight list =
    [ { highlight_title = "Faster"; body = "Use `opencode run` now" } ]
  in
  assert (Tui_screens.highlights_title "2.5.1" = "What's new in 2.5.1");
  assert (Tui_screens.highlights_max_height ~terminal_height:40 = 22);
  let panel =
    Tui_screens.highlights_panel ~color_enabled:false ~version:"2.5.1" ~width:80 ~max_height:10
      ~offset:0 items
  in
  let lines = Tui_dialogs.render_panel_lines ~width:80 ~height:24 panel in
  assert (any_contains lines "What's new in 2.5.1");
  assert (any_contains lines "Use opencode run now");
  assert (any_contains lines "ok");
  (* DialogPair *)
  let info =
    Tui_screens.pair_info_of ~urls:[ "http://127.0.0.1:4096" ] ~code:"abc"
      ~expires_in:300
  in
  assert (info.minutes = 5 && info.loopback);
  assert (info.links = [ "http://127.0.0.1:4096/auth/connect/abc" ]);
  assert (info.localhost = Some "http://localhost:4096/auth/connect/abc");
  let lines =
    Tui_screens.pair_lines ~width:60 (Tui_screens.Pair_loaded info)
  in
  assert (any_contains lines "expire in");
  assert (any_contains lines "This device");
  assert (any_contains lines "hostname 0.0.0.0");
  assert (List.length lines > 10 (* QR block *));
  assert (
    Tui_screens.pair_lines ~width:60 (Tui_screens.Pair_failed "nope")
    = [ "Could not load server information"; "nope";
        "Close and reopen Pair to try again." ]);
  (* DialogUpdate *)
  assert (Tui_screens.update_title Tui_screens.Update_available = "Update available");
  assert (Tui_screens.update_buttons Tui_screens.Update_available = [ "Skip"; "Update" ]);
  assert (Tui_screens.update_buttons (Tui_screens.Update_installing "1") = []);
  assert (
    Tui_screens.update_confirm Tui_screens.Update_installed 1
    = Tui_screens.Update_restart);
  assert (Tui_screens.update_move Tui_screens.Update_available 1 1 = 0);
  (* DialogExperiments *)
  assert (List.length Tui_screens.experiments = 6);
  let new_designs = List.hd Tui_screens.experiments in
  assert (
    Tui_screens.experiment_enabled ~config:[] ~flag_enabled:(fun _ -> false)
      new_designs);
  assert (
    Tui_screens.experiment_change ~config:[] ~flag_enabled:(fun _ -> false)
      ~flag_source_env:(fun _ -> false) ~saving:false new_designs
    = Tui_screens.Experiment_toggle ("new-designs", false));
  let rich = List.nth Tui_screens.experiments 5 in
  (match
     Tui_screens.experiment_change ~config:[] ~flag_enabled:(fun _ -> true)
       ~flag_source_env:(fun _ -> true) ~saving:false rich
   with
   | Tui_screens.Experiment_env_locked message ->
       assert (contains message "OPENCODE_FLAGS sets Rich media")
   | _ -> assert false);
  (* DialogStash *)
  let now = 1_000_000_000.0 in
  assert (
    Tui_screens.stash_relative_time ~now_ms:now ~datetime:(fun _ -> "date")
      (now -. 30_000.0)
    = "just now");
  assert (
    Tui_screens.stash_relative_time ~now_ms:now ~datetime:(fun _ -> "date")
      (now -. 7_200_000.0)
    = "2h ago");
  assert (Tui_screens.stash_preview "  hello\nworld" = "hello");
  assert (
    Tui_screens.stash_delete_step ~to_delete:None "x"
    = Tui_screens.Stash_arm "x");
  assert (
    Tui_screens.stash_delete_step ~to_delete:(Some "x") "x"
    = Tui_screens.Stash_delete_now "x");
  (* DialogImagePreview *)
  assert (Tui_screens.image_title ~index:0 ~count:3 = "Image 1 of 3");
  assert (Tui_screens.image_move ~count:3 2 1 = 0);
  assert (Tui_screens.image_move ~count:1 0 1 = 0);
  assert (Tui_screens.image_clamp_index ~count:3 9 = 2);
  (* DialogShellOutput *)
  assert (Tui_screens.shell_status_label (Tui_screens.Shell_exited (Some 2)) = "Exited · code 2");
  assert (Tui_screens.shell_text "\027[31mred\027[0m\r\nnext" = "red\nnext");
  let tail, omitted = Tui_screens.shell_tail (String.make 70000 'x') in
  assert (omitted && String.length tail = Tui_screens.shell_page_bytes);
  assert (
    Tui_screens.shell_copy_action ~copied:(Some Tui_screens.Shell_copy_command)
      Tui_screens.Shell_copy_command
    = ("✓ copied", ""));
  (* DialogErrorDetails *)
  let details : Tui_screens.error_details =
    {
      error_title = "Plugin failed";
      source = Some "/x/plugin.ts";
      error = "boom";
      context = Some "loading";
      diagnostic_ref = Some "ref1";
    }
  in
  assert (
    Tui_screens.error_details_text details
    = "Plugin failed\nloading\nError: boom\nReference: ref1");
  assert (
    contains (Tui_screens.error_details_prompt details)
      "matching reference ref1");
  (* Toast queue semantics *)
  let toast message =
    Tui_screens.toast_make ~variant:Tui_screens.Toast_info message
  in
  let queue = Tui_screens.toast_show ~now_ms:0.0 Tui_screens.toast_empty (toast "a") in
  (* not paused, no queue: show replaces current *)
  let queue = Tui_screens.toast_show ~now_ms:10.0 queue (toast "b") in
  assert (Option.map (fun t -> t.Tui_screens.message) queue.current = Some "b");
  let queue = Tui_screens.toast_pause ~now_ms:1010.0 queue in
  assert (queue.remaining_ms = 4000);
  let queue = Tui_screens.toast_show ~now_ms:2000.0 queue (toast "c") in
  assert (Tui_screens.toast_pending queue = 1);
  let queue = Tui_screens.toast_resume ~now_ms:3000.0 queue in
  assert (not (Tui_screens.toast_expired ~now_ms:6000.0 queue));
  assert (Tui_screens.toast_expired ~now_ms:7000.0 queue);
  let queue = Tui_screens.toast_dismiss ~now_ms:7000.0 queue in
  assert (Option.map (fun t -> t.Tui_screens.message) queue.current = Some "c");
  let lines =
    Tui_screens.overlay_toast ~width:80 ~color_enabled:false queue
      (List.init 10 (fun _ -> String.make 80 ' '))
  in
  assert (any_contains lines "┃");
  assert (any_contains lines "c");
  assert (any_contains lines "x");
  (* tui_app wiring: slash open/highlights/update/pair + toast overlay *)
  let session = Session.create_new () in
  let tui =
    Tui.create ~model:"m" ~provider:"p" ~directory:"/tmp"
      ~color_enabled:false session
  in
  let screens =
    {
      Tui_screens.default_data with
      highlights_version = "2.5.1";
      highlights_items = items;
      update_state = Tui_screens.Update_available;
      pair_load = Tui_screens.Pair_loaded info;
    }
  in
  let state = Tui_app.create ~width:100 ~height:30 ~screens tui in
  let state, _ = Tui_app.dispatch_command state "open.menu" in
  assert (Tui_app.dialog_open state);
  let state, _ = Tui_app.dispatch_command state "opencode.highlights" in
  let lines = Tui_app.render_lines ~width:100 ~height:30 state in
  assert (any_contains lines "What's new in 2.5.1");
  let state, _ =
    Tui_app.step_term_event state (`Key (`Escape, []))
  in
  assert (not (Tui_app.dialog_open state));
  let state, _ = Tui_app.dispatch_command state "opencode.update" in
  let lines = Tui_app.render_lines ~width:100 ~height:30 state in
  assert (any_contains lines "Update available");
  assert (any_contains lines "[Update]");
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'M', [ `Ctrl ]))
  in
  ignore state;
  (match action with
   | Tui_app.Update_action Tui_screens.Update_install -> ()
   | _ -> assert false);
  let state = Tui_app.create ~width:100 ~height:30 ~screens tui in
  let state =
    Tui_app.show_toast ~now:0.0 state
      (Tui_screens.toast_make ~variant:Tui_screens.Toast_success "Saved")
  in
  let lines = Tui_app.render_lines ~width:100 ~height:30 state in
  assert (any_contains lines "Saved");
  print_endline "test_tui_screens ok"
