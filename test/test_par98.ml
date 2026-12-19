(* par98: diff help popup/grouping/header counts/compact footer/
   loading-error states + form external filtering and Opening
   link… transition + OAuth link geometry.
   Original: diff-viewer.tsx DiffViewerHelpDialog (Review/Scroll/
   View groups, shortcut column 17+gap2, conditional tree/
   fullscreen rows), DiffViewerContent (compact <88: no tree,
   footer close/see-all; header reviewed/total right; loading/
   error/unavailable/empty body switch), dialog-integration.tsx
   externalAnswer (DialogSelect search, Opening link… OAuthView
   until openUrl settles), OAuthView body order LinkRows first. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let make_state ~width =
  let session = Session.create_new ~title:"par98" () in
  let tui =
    Tui.create ~agent:"build" ~model:"iceman-free" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  Tui_app.create ~width ~height:40 tui

let diff_file file =
  {
    Tui_feature.file;
    patch = "@@ -1 +1 @@\n-old\n+new\n";
    additions = 1;
    deletions = 1;
    status = "modified";
  }

let with_diff state ~files ~source ~detail ~loading =
  {
    state with
    Tui_app.screens =
      {
        state.Tui_app.screens with
        Tui_screens.diff_files = files;
        diff_source = source;
        diff_source_detail = detail;
        diff_loading = loading;
      };
  }

let open_diff state =
  fst (Tui_app.dispatch_command state "diff.open")

let lines ~width state =
  Tui_app.render_lines ~width ~height:40 state

let text ~width state = String.concat "\n" (lines ~width state)

let () =
  (* --- pure layout/state helpers --- *)
  assert (Tui_feature.diff_full_layout_min_width = 88);
  assert (Tui_feature.diff_compact 87);
  assert (not (Tui_feature.diff_compact 88));
  let state_text ~loading ~mode ~detail ~file_count =
    Tui_feature.diff_body_state ~loading ~mode ~detail ~file_count
    |> Tui_feature.diff_body_state_text
  in
  assert (
    state_text ~loading:true ~mode:"branch" ~detail:None ~file_count:0
    = Some "Loading diff…");
  assert (
    state_text ~loading:false ~mode:"branch"
      ~detail:(Some "Base or diff unavailable") ~file_count:0
    = Some
        "Could not load diff. Choose a base branch from Diff source, \
         or select Uncommitted.");
  assert (
    state_text ~loading:false ~mode:"working"
      ~detail:(Some "Base or diff unavailable") ~file_count:0
    = Some "Could not load diff. Reopen the diff viewer to try again.");
  assert (
    state_text ~loading:false ~mode:"turn"
      ~detail:(Some "Diff unavailable") ~file_count:0
    = Some "Could not load diff. Reopen the diff viewer to try again.");
  assert (
    state_text ~loading:false ~mode:"committed"
      ~detail:(Some "Base not reported") ~file_count:0
    = Some
        "Committed comparison unavailable without base metadata. \
         Choose a base branch from Diff source.");
  assert (
    state_text ~loading:false ~mode:"branch"
      ~detail:(Some "Base not reported") ~file_count:0
    = Some "No changes to show");
  assert (
    Tui_feature.diff_source_detail ~loading:true ~mode:"branch"
      ~detail:None
    = Some "Resolving diff…");
  assert (
    Tui_feature.diff_source_detail ~loading:false ~mode:"working"
      ~detail:None
    = Some "vs HEAD");
  (* help groups: conditional rows + single label *)
  let groups =
    Tui_feature.diff_help_groups ~single:false ~tree:true
      ~fullscreen:true
  in
  assert (List.map fst groups = [ "Review"; "Scroll"; "View" ]);
  let labels =
    List.concat_map
      (fun (_, rows) ->
        List.map (fun r -> r.Tui_feature.help_label) rows)
      groups
  in
  assert (List.mem "Review + collapse / reopen" labels);
  assert (List.mem "Show / hide file tree" labels);
  assert (List.mem "Full screen / split view" labels);
  assert (List.mem "File menu (heading or tree)" labels);
  let compact_groups =
    Tui_feature.diff_help_groups ~single:true ~tree:false
      ~fullscreen:false
  in
  let compact_labels =
    List.concat_map
      (fun (_, rows) ->
        List.map (fun r -> r.Tui_feature.help_label) rows)
      compact_groups
  in
  assert (List.mem "Review + next / reopen" compact_labels);
  assert (not (List.mem "Show / hide file tree" compact_labels));
  assert (not (List.mem "Full screen / split view" compact_labels));

  (* --- rendered panel: header counts, compact footer --- *)
  let files = [ diff_file "a.ml"; diff_file "b.ml" ] in
  let state =
    make_state ~width:120
    |> with_diff ~files ~source:"branch" ~detail:(Some "vs main")
         ~loading:false
    |> open_diff
  in
  let state = { state with Tui_app.diff_reviewed = [ "a.ml" ] } in
  let wide = lines ~width:120 state in
  assert (contains (List.hd wide) "All · vs main");
  assert (contains (List.hd wide) "1/2");
  assert (not (contains (List.hd wide) "reviewed"));
  (* compact: footer pinned last row, close left / see all right *)
  let narrow = lines ~width:80 state in
  let footer = List.nth narrow (List.length narrow - 1) in
  assert (contains footer "escape close");
  assert (contains footer "? see all");
  assert (contains (List.hd narrow) "1/2");
  (* loading / error / unavailable / empty bodies *)
  let loading_state =
    make_state ~width:120
    |> with_diff ~files:[] ~source:"branch" ~detail:None ~loading:true
    |> open_diff
  in
  let body = text ~width:120 loading_state in
  assert (contains body "Loading diff…");
  assert (contains body "Resolving diff…");
  let error_state =
    make_state ~width:120
    |> with_diff ~files:[] ~source:"branch"
         ~detail:(Some "Base or diff unavailable") ~loading:false
    |> open_diff
  in
  let body = text ~width:120 error_state in
  assert (contains body "Base or diff unavailable");
  assert (contains body "Choose a base branch from Diff source");
  let unavailable_state =
    make_state ~width:120
    |> with_diff ~files:[] ~source:"committed"
         ~detail:(Some "Base not reported") ~loading:false
    |> open_diff
  in
  assert (
    contains (text ~width:120 unavailable_state)
      "Committed comparison unavailable");
  (* help popup grouped with shortcut column *)
  let help_state = { state with Tui_app.diff_help = true } in
  let body = text ~width:120 help_state in
  assert (contains body "Diff shortcuts");
  assert (contains body "esc close");
  assert (contains body "Review");
  assert (contains body "Scroll");
  assert (contains body "View");
  assert (contains body "Next file");
  assert (contains body "right-click");
  assert (contains body "File menu (heading or tree)");
  assert (contains body "Close diff viewer");
  assert (not (contains body "Move diff viewer down"));

  (* --- form external filtering + Opening link… --- *)
  let field =
    Auth_login.form_field ~title:"Authorize" ~url:"https://example.com/auth"
      ~description:"Finish in the browser" ~key:"auth" "external"
  in
  let form =
    {
      Tui_app.cf_integration = "test";
      cf_method = "external";
      cf_title = "Connect test";
      cf_fields = [ field ];
      cf_answers = [];
      cf_done = [];
      cf_selected = 0;
      cf_editing = false;
      cf_text = "";
      cf_cursor = 0;
      cf_error = None;
      cf_opened = false;
      cf_opening = false;
      cf_multi = [];
      cf_filter = "";
    }
  in
  let state =
    {
      (make_state ~width:120) with
      Tui_app.connect_view = Some (Tui_app.Connect_form form);
    }
  in
  let form_of state =
    match state.Tui_app.connect_view with
    | Some (Tui_app.Connect_form form) -> form
    | _ -> failwith "par98: connect form lost"
  in
  (* typing filters the select; "fin" leaves only I finished *)
  let state, _ =
    Tui_app.step_connect_form state form (Tui_dialog.Char "fin")
  in
  let form = form_of state in
  assert (form.Tui_app.cf_filter = "fin");
  (* Enter on the filtered I finished row: disabled, no answer *)
  let state, action =
    Tui_app.step_connect_form state form Tui_dialog.Enter
  in
  assert (action = Tui_app.Continue);
  assert ((form_of state).Tui_app.cf_done = []);
  (* clear filter, Enter on Open link: Opening link… transition *)
  let form = { (form_of state) with Tui_app.cf_filter = "" } in
  let state =
    { state with Tui_app.connect_view = Some (Tui_app.Connect_form form) }
  in
  let state, action =
    Tui_app.step_connect_form state form Tui_dialog.Enter
  in
  assert (
    action = Tui_app.Connect_oauth_open "https://example.com/auth");
  assert (form_of state).Tui_app.cf_opening;
  (* keys are inert while opening *)
  let state2, action =
    Tui_app.step_connect_form state (form_of state) Tui_dialog.Down
  in
  assert (action = Tui_app.Continue);
  assert (form_of state2).Tui_app.cf_opening;
  (* executor success: back to select, opened, I finished enabled *)
  let state = Tui_app.set_connect_external_opened state true in
  assert (not (form_of state).Tui_app.cf_opening);
  assert (form_of state).Tui_app.cf_opened;
  let form = { (form_of state) with Tui_app.cf_selected = 1 } in
  let state =
    { state with Tui_app.connect_view = Some (Tui_app.Connect_form form) }
  in
  let state, _ =
    Tui_app.step_connect_form state form Tui_dialog.Enter
  in
  (* last field answered: form finishes and leaves Connect_form *)
  (match state.Tui_app.connect_view with
   | Some (Tui_app.Connect_form form) ->
       assert (form.Tui_app.cf_done = [ "auth" ])
   | _ -> ());

  (* --- OAuth link geometry: link rows at body top --- *)
  let theme = (Tui_app.tui (make_state ~width:120)).Tui.theme in
  let attempt =
    {
      Connect.attempt_id = "att";
      url = "https://example.com/authorize?x=1";
      instructions = "Open the link and approve access for this app.";
      notice = Some "The code expires soon.";
      mode = `Auto;
      paste = false;
      expires_ms = 0;
    }
  in
  let message = Connect.waiting_authorization in
  let box_x, box_y, bw, _fx, _fy, _widths, link_y, link_rows =
    Tui_pixel.connect_oauth_geometry ~theme ~width:120 ~height:40
      ~attempt ~message
  in
  ignore (box_y, bw);
  assert (link_rows = 1);
  assert (
    Tui_pixel.connect_oauth_link_at ~theme ~width:120 ~height:40
      ~attempt ~message ~x:(box_x + 4) ~y:link_y);
  (* instructions row below the link is not the link *)
  assert (
    not
      (Tui_pixel.connect_oauth_link_at ~theme ~width:120 ~height:40
         ~attempt ~message ~x:(box_x + 4) ~y:(link_y + 2)));
  print_endline "test_par98 ok"
