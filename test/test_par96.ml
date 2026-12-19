(* par96: dialog footer geometry / legacy new-designs-off /
   Plugins detail popup / dialog-open worktrees subview.
   Original: ui/dialog.tsx DialogFooter (secondary left, primary
   right, band+hover pad new, plain legacy, narrow<60 secondary
   column), ui/dialog-select.tsx legacy (no search-in-title, no
   description/detail, ● marker, no ┃ bar, category inset-1),
   feature-plugins/system/plugins.tsx DialogErrorDetails in the
   large dialog with diagnosticRef, component/dialog-open.tsx
   worktrees subview (right/left/esc, ctrl+n new worktree). *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("test_par96: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let strip_ansi s =
  let b = Buffer.create (String.length s) in
  let rec go i =
    if i < String.length s then
      if s.[i] = '\027' then
        let rec skip j =
          if j >= String.length s then j
          else if s.[j] >= '@' && s.[j] <= '~' then j + 1
          else skip (j + 1)
        in
        go (skip (i + 1))
      else begin
        Buffer.add_char b s.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents b

(* --- footer geometry --- *)

let () =
  let actions = [ ("show internal", "ctrl+a"); ("view error", "enter") ] in
  (* new designs, DialogSelect inset 1, large box 88:
     secondary label at list inset 4 (cell x=3 with hover pad),
     primary right edge at 88-4 (cell ends 85) *)
  let cells =
    Tui_dialog.footer_cells ~new_designs:true ~inset:1 ~box_width:88
      ~width:120 ~secondary:1 actions
  in
  check "new secondary cell" (List.nth cells 0 = (0, 0, 3, 22));
  let _, _, px, pw = List.nth cells 1 in
  check "new primary right" (px + pw = 85);
  (* legacy: no pad, labels at 4, primary ends at 84 *)
  let cells =
    Tui_dialog.footer_cells ~new_designs:false ~inset:1 ~box_width:88
      ~width:120 ~secondary:1 actions
  in
  check "legacy secondary cell" (List.nth cells 0 = (0, 0, 4, 20));
  let _, _, px, pw = List.nth cells 1 in
  check "legacy primary right" (px + pw = 84);
  (* narrow: secondary stacks, primary stays row 0 *)
  let cells =
    Tui_dialog.footer_cells ~new_designs:true ~inset:1 ~box_width:50
      ~width:52 ~secondary:2
      [ ("one", "a"); ("two", "b"); ("go", "enter") ]
  in
  check "narrow rows"
    (List.map (fun (_, r, _, _) -> r) cells = [ 0; 1; 0 ]);
  check "narrow footer_rows"
    (Tui_dialog.footer_rows ~new_designs:true ~inset:1 ~box_width:50
       ~width:52 ~secondary:2
       [ ("one", "a"); ("two", "b"); ("go", "enter") ]
     = 2);
  (* hit test follows the same cells, incl narrow second row *)
  let dialog =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"T"
      ~title_placeholder:"Search" ~size:Tui_dialog.Large
      ~footer_actions:[ ("one", "a"); ("two", "b"); ("go", "enter") ]
      ~footer_secondary:2
      [ Tui_dialog.make_item ~value:"x" ~title:"x" () ]
  in
  let lay = Tui_dialog.layout ~width:52 ~height:40 dialog in
  let fy = Option.get lay.Tui_dialog.footer_y in
  check "hit secondary row1"
    (Tui_dialog.footer_action_at ~width:52 ~height:40 dialog
       ~x:(lay.box_x + 4) ~y:(fy + 1)
     = Some 1);
  check "hit primary row0 right"
    (Tui_dialog.footer_action_at ~width:52 ~height:40 dialog
       ~x:(lay.box_x + lay.box_width - 5) ~y:fy
     = Some 2);
  check "miss below footer"
    (Tui_dialog.footer_action_at ~width:52 ~height:40 dialog
       ~x:(lay.box_x + 4) ~y:(fy + 2)
     = None)

(* --- legacy dialog render --- *)

let () =
  let make new_designs =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Pick"
      ~title_placeholder:"Search things" ~search_in_title:true
      ~description:"muted description" ~new_designs ~current:"a"
      [
        Tui_dialog.make_item ~value:"a" ~title:"alpha" ~category:"Group" ();
        Tui_dialog.make_item ~value:"b" ~title:"beta" ~category:"Group" ();
      ]
  in
  let legacy =
    Tui_dialog.render_lines ~color:false ~width:100 ~height:30 (make false)
    |> String.concat "\n" |> strip_ansi
  in
  check "legacy title shown" (contains legacy "Pick");
  check "legacy placeholder below title" (contains legacy "Search things");
  check "legacy no description" (not (contains legacy "muted description"));
  check "legacy current marker" (contains legacy "●");
  check "legacy no bar" (not (contains legacy "┃"));
  let fresh =
    Tui_dialog.render_lines ~color:false ~width:100 ~height:30 (make true)
    |> String.concat "\n" |> strip_ansi
  in
  check "new search in title" (contains fresh "Search things");
  check "new marker" (contains fresh "▪");
  check "new bar" (contains fresh "┃")

(* --- error panel / plugins detail --- *)

let () =
  let details : Tui_screens.error_details =
    {
      error_title = "Server plugin error";
      source = Some "/home/tester/.config/opencode/plugins/x.js";
      error = "kaboom";
      context = Some "Plugin: x";
      diagnostic_ref = Some "ref-123";
    }
  in
  let panel =
    Tui_screens.error_panel ~copied:false ~width:120 ~offset:0 details
  in
  check "error panel large" (panel.Tui_dialogs.size = Tui_dialog.Large);
  check "error panel ref line"
    (List.exists (fun l -> l = "Reference: ref-123") panel.lines);
  check "error panel muted source+ref"
    (panel.muted_lines = [ 0; List.length panel.lines - 1 ]);
  check "error panel new footer"
    (panel.footer_actions
     = [ ("investigate", "i"); ("copy details", "c") ]
     && panel.footer_secondary = 0);
  let legacy =
    Tui_screens.error_panel ~new_designs:false ~copied:true ~width:120
      ~offset:0 details
  in
  check "error panel legacy footer"
    (legacy.footer_actions
     = [ ("investigate", "i"); ("✓ copied", ""); ("scroll", "↑/↓") ]
     && legacy.footer_secondary = 2);
  (* plugin entries carry the server failed ref, tui row none *)
  let entries =
    Tui_feature.plugin_entries_of_infos
      [
        {
          Plugin.id = Some "plug";
          source = Plugin.Local "/tmp/plug";
          features = { Plugin.server = true; tui = true; rpc = false; gui = false };
          state = Plugin.Failed { error = "boom"; ref_ = Some "ref-9" };
        };
      ]
  in
  let server =
    List.find (fun e -> e.Tui_feature.runtime = `Server) entries
  in
  let tui = List.find (fun e -> e.Tui_feature.runtime = `Tui) entries in
  check "server error_ref" (server.error_ref = Some "ref-9");
  check "tui error_ref none" (tui.error_ref = None)

(* --- dialog-open worktrees subview --- *)

let make_state () =
  let session = Session.create_new ~title:"t" () in
  let tui =
    Tui.create ~agent:"build" ~model:"big-pickle" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  Tui_app.set_screens state
    {
      Tui_screens.default_data with
      home = "/home/tester";
      open_projects =
        [
          {
            Tui_screens.project_id = Some "proj_1";
            canonical = "/tmp/proj";
            name = Some "proj";
            vcs_git = true;
          };
        ];
      open_worktrees = [ ("proj_1", [ "/tmp/proj"; "/tmp/proj-wt" ]) ];
    }

let step state event = Tui_app.step_term_event state event
let right = `Key (`Arrow `Right, [])
let left = `Key (`Arrow `Left, [])
let esc = `Key (`Escape, [])
let enter = `Key (`ASCII 'M', [ `Ctrl ])

let () =
  let state = make_state () in
  let state, _ = Tui_app.dispatch_command state "open.menu" in
  (match state.Tui_app.dialog with
   | Some (Tui_app.Open, dialog) ->
       check "open title" (dialog.Tui_dialog.title = "Open")
   | _ -> check "open dialog" false);
  (* right on the git project opens the worktrees subview *)
  let state, _ = step state right in
  check "view project" (state.Tui_app.open_view_project = Some "proj_1");
  (match state.Tui_app.dialog with
   | Some (Tui_app.Open, dialog) ->
       check "worktrees title"
         (dialog.Tui_dialog.title = "proj / Worktrees");
       check "worktrees placeholder"
         (dialog.Tui_dialog.title_placeholder = "Search worktrees…");
       check "worktrees footer hint"
         (dialog.Tui_dialog.footer_actions
          = [ ("new worktree", "ctrl+n") ]);
       let titles =
         Tui_dialog.visible_options dialog
         |> List.map (fun (i : Tui_dialog.item) -> i.title)
       in
       check "worktree rows" (titles = [ "proj"; "proj-wt" ])
   | _ -> check "worktrees dialog" false);
  (* ctrl+n opens the creation prompt; esc returns to subview *)
  let state, _ = step state (`Key (`ASCII 'n', [ `Ctrl ])) in
  check "creation panel"
    (Option.map fst state.Tui_app.panel = Some Tui_app.Open_new_worktree);
  let state, _ = step state esc in
  check "esc back to subview"
    (state.Tui_app.open_view_project = Some "proj_1"
     && Option.map fst state.Tui_app.dialog = Some Tui_app.Open);
  (* left returns to projects with snapshot *)
  let state, _ = step state left in
  check "back to projects" (state.Tui_app.open_view_project = None);
  (match state.Tui_app.dialog with
   | Some (Tui_app.Open, dialog) ->
       check "projects title again" (dialog.Tui_dialog.title = "Open")
   | _ -> check "projects dialog" false);
  (* right again, ctrl+n, type a name, enter creates *)
  let state, _ = step state right in
  let state, _ = step state (`Key (`ASCII 'n', [ `Ctrl ])) in
  let state =
    List.fold_left
      (fun state c -> fst (step state (`Key (`ASCII c, []))))
      state [ 'f'; 'e'; 'a'; 't' ]
  in
  let _state, action = step state enter in
  check "create action"
    (action = Tui_app.Open_new_worktree ("proj_1", Some "feat"))

let () = print_endline "test_par96 ok"
