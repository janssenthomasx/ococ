open Ocaml_opencode_lib

(* dialog-session-list.tsx: order/grouping/time/search/delete/
   rename/restore/empty state. *)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let now = Message.now_ms ()
let day = 86_400_000L

let entry ?(directory = "/tmp/proj") ?(project_id = "proj1") ?parent_id
    ?(archived = false) ?(updated = now) ?footer id title =
  Tui_dialog.make_session_entry ~id ~title ~directory ~project_id
    ?parent_id ~archived ~created_ms:(Int64.sub updated 1000L)
    ~updated_ms:updated ?footer ()

let sessions =
  [
    entry "ses_alpha" "Alpha refactor";
    entry ~updated:(Int64.sub now 1000L) "ses_beta" "Beta bug hunt";
    entry ~updated:(Int64.sub now (Int64.mul 3L day)) "ses_old"
      "Old thing";
    entry ~archived:true "ses_arch000000000000000000" "Archived thing";
    entry ~parent_id:"ses_alpha" "ses_child00000000000000000" "Child session";
    entry ~directory:"/tmp/other" ~project_id:"proj2"
      ~footer:"other" "ses_other" "Other project";
  ]

let values options =
  List.map (fun (item : Tui_dialog.item) -> item.value) options

let categories options =
  List.map
    (fun (item : Tui_dialog.item) -> Option.value item.category ~default:"")
    options

let () =
  (* scoped list: root, unarchived, current project, updated desc *)
  let options =
    Tui_dialog.session_options ~now_ms:now ~directory:"/tmp/proj"
      ~project_id:"proj1" ~filter:"" sessions
  in
  assert (values options = [ "ses_alpha"; "ses_beta"; "ses_old" ]);
  assert (List.nth (categories options) 0 = "Today");
  assert (List.nth (categories options) 2 <> "Today");
  assert (contains (List.nth (categories options) 2) "20");
  (* all projects includes other directory with footer *)
  let options =
    Tui_dialog.session_options ~now_ms:now ~all_projects:true
      ~directory:"/tmp/proj" ~project_id:"proj1" ~filter:"" sessions
  in
  assert (List.mem "ses_other" (values options));
  assert (not (List.mem "ses_arch000000000000000000" (values options)));
  assert (not (List.mem "ses_child00000000000000000" (values options)));
  let other =
    List.find (fun (i : Tui_dialog.item) -> i.value = "ses_other") options
  in
  assert (other.footer = Some "other");
  (* search substring on title/id, case-insensitive, no fuzzy *)
  let options =
    Tui_dialog.session_options ~now_ms:now ~directory:"/tmp/proj"
      ~project_id:"proj1" ~filter:"BETA" sessions
  in
  assert (values options = [ "ses_beta" ]);
  let options =
    Tui_dialog.session_options ~now_ms:now ~directory:"/tmp/proj"
      ~project_id:"proj1" ~filter:"alp" sessions
  in
  assert (values options = [ "ses_alpha" ]);
  (* exact id finds child/archived/outside scope, prepended *)
  let options =
    Tui_dialog.session_options ~now_ms:now ~directory:"/tmp/proj"
      ~project_id:"proj1" ~filter:"ses_child00000000000000000" sessions
  in
  assert (List.hd (values options) = "ses_child00000000000000000");
  let options =
    Tui_dialog.session_options ~now_ms:now ~directory:"/tmp/proj"
      ~project_id:"proj1" ~filter:"ses_arch000000000000000000" sessions
  in
  assert (List.hd (values options) = "ses_arch000000000000000000");
  (* pins lead when tabs disabled, slot gutter; hidden with tabs *)
  let options =
    Tui_dialog.session_options ~now_ms:now ~tabs_enabled:false
      ~pinned:[ "ses_other"; "ses_beta" ] ~directory:"/tmp/proj"
      ~project_id:"proj1" ~filter:"" sessions
  in
  assert (List.nth (values options) 0 = "ses_other");
  assert (List.nth (values options) 1 = "ses_beta");
  assert (List.nth (categories options) 0 = "Pinned");
  assert ((List.nth options 0).gutter = Some "1");
  assert ((List.nth options 1).gutter = Some "2");
  let options =
    Tui_dialog.session_options ~now_ms:now ~tabs_enabled:true
      ~pinned:[ "ses_other" ] ~directory:"/tmp/proj" ~project_id:"proj1"
      ~filter:"" sessions
  in
  assert (not (List.mem "ses_other" (values options)));
  (* delete arm title *)
  let options =
    Tui_dialog.session_options ~now_ms:now ~to_delete:"ses_alpha"
      ~directory:"/tmp/proj" ~project_id:"proj1" ~filter:"" sessions
  in
  assert ((List.hd options).title = "Press ctrl+d again to confirm");
  (* empty states + placeholder + footer actions *)
  let dialog =
    Tui_dialog.session_dialog ~directory:"/tmp/proj" ~project_id:"proj1"
      ~project_name:"proj" []
  in
  let text = Tui_dialog.render ~color:false ~width:120 ~height:40 dialog in
  assert (contains text "No sessions available");
  assert (contains text "Search sessions in proj");
  assert (contains text "all projects");
  assert (contains text "ctrl+a");
  assert (contains text "delete");
  assert (contains text "rename");
  assert (not (contains text "pin/unpin"));
  let dialog =
    Tui_dialog.session_dialog ~directory:"/tmp/proj" ~project_id:"proj1"
      ~project_name:"proj" ~filter:"zzzz" sessions
  in
  let text = Tui_dialog.render ~color:false ~width:120 ~height:40 dialog in
  assert (contains text "No sessions found");
  let dialog =
    Tui_dialog.session_dialog ~all_projects:true ~directory:"/tmp/proj"
      ~project_id:"proj1" ~project_name:"proj" sessions
  in
  let text = Tui_dialog.render ~color:false ~width:120 ~height:40 dialog in
  assert (contains text "current directory");
  assert (contains text "Search sessions");
  (* timestamped fallback title *)
  let session = Session.create_new () in
  let title = Tui_wiring.session_title_fallback session in
  assert (contains title "New session - ");
  assert (contains title "Z");
  (* app-level: open, search, ctrl+a, delete arm/confirm, rename *)
  let current = Session.create_new () in
  Session.add_user current "hi";
  let tui =
    Tui.create ~agent:"build" ~directory:"/tmp/proj" current
  in
  let screens =
    {
      Tui_screens.default_data with
      workspace_project_id = "proj1";
    }
  in
  let state =
    Tui_app.create ~width:120 ~height:40 ~sessions ~screens tui
  in
  let state, _ = Tui_app.dispatch_command state "session.list" in
  let text =
    Tui_app.render_lines ~color:false ~width:120 ~height:40 state
    |> String.concat "\n"
  in
  assert (contains text "Alpha refactor");
  assert (not (contains text "Archived thing"));
  assert (not (contains text "Other project"));
  (* ctrl+a toggles scope *)
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'a', [ `Ctrl ]))
  in
  assert (action = Tui_app.Session_all_projects true);
  let text =
    Tui_app.render_lines ~color:false ~width:120 ~height:40 state
    |> String.concat "\n"
  in
  assert (contains text "Other project");
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'a', [ `Ctrl ]))
  in
  assert (action = Tui_app.Session_all_projects false);
  (* typing filters by substring *)
  let state, _ =
    Tui_app.step_term_event state (`Key (`ASCII 'b', []))
  in
  let state, _ =
    Tui_app.step_term_event state (`Key (`ASCII 'e', []))
  in
  let text =
    Tui_app.render_lines ~color:false ~width:120 ~height:40 state
    |> String.concat "\n"
  in
  assert (contains text "Beta bug hunt");
  assert (not (contains text "Alpha refactor"));
  (* ctrl+d arms, move disarms, ctrl+d twice deletes *)
  let state, _ = Tui_app.dispatch_command state "session.list" in
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'd', [ `Ctrl ]))
  in
  assert (action = Tui_app.Continue);
  let text =
    Tui_app.render_lines ~color:false ~width:120 ~height:40 state
    |> String.concat "\n"
  in
  assert (contains text "Press ctrl+d again to confirm");
  let state, _ =
    Tui_app.step_term_event state (`Key (`Arrow `Down, []))
  in
  let text =
    Tui_app.render_lines ~color:false ~width:120 ~height:40 state
    |> String.concat "\n"
  in
  assert (not (contains text "Press ctrl+d again to confirm"));
  let state, _ =
    Tui_app.step_term_event state (`Key (`ASCII 'd', [ `Ctrl ]))
  in
  let _state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'd', [ `Ctrl ]))
  in
  assert (action = Tui_app.Session_delete "ses_beta");
  (* ctrl+r renames selected, prefilled, submit targets it *)
  let state, _ = Tui_app.dispatch_command state "session.list" in
  let state, _ =
    Tui_app.step_term_event state (`Key (`ASCII 'r', [ `Ctrl ]))
  in
  let text =
    Tui_app.render_lines ~color:false ~width:120 ~height:40 state
    |> String.concat "\n"
  in
  assert (contains text "Rename session");
  assert (contains text "Alpha refactor");
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'M', [ `Ctrl ]))
  in
  assert (action = Tui_app.Rename_submit ("ses_alpha", "Alpha refactor"));
  ignore state;
  (* restore activates selected *)
  let state, _ = Tui_app.dispatch_command state "session.list" in
  let _state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'M', [ `Ctrl ]))
  in
  assert (action = Tui_app.Activate_session "ses_alpha");
  print_endline "test_sessions ok"
