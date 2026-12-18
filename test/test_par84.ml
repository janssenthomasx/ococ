(* par84: dialog-by-dialog parity fixes.
   Framework: page wrap jumps to ends, ctrl+c clears filter,
   render_filter=false typing is inert, grouped selected index,
   empty vs no-match views. Select: placeholders, footers,
   skill/mcp/stash/workspaces/queued, model search keys.
   Panel/connect/settings/plugins covered via builders. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let item value title = Tui_dialog.make_item ~value ~title ()

let () =
  (* page wrap: past the end jumps to first, not modulo *)
  let options = List.init 25 (fun i -> item (string_of_int i) ("opt" ^ string_of_int i)) in
  let dialog =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"T"
      ~title_placeholder:"Search" options
  in
  let dialog = { dialog with Tui_dialog.selected = 20 } in
  let dialog, _ = Tui_dialog.step dialog Tui_dialog.Page_down in
  assert (dialog.Tui_dialog.selected = 0);
  let dialog = { dialog with Tui_dialog.selected = 5 } in
  let dialog, _ = Tui_dialog.step dialog Tui_dialog.Page_up in
  assert (dialog.Tui_dialog.selected = 24);
  (* ctrl+c clears filter before closing *)
  let dialog = { dialog with Tui_dialog.filter = "opt1" } in
  let dialog, action = Tui_dialog.step dialog Tui_dialog.Ctrl_c in
  assert (action = Tui_dialog.Continue);
  assert (dialog.Tui_dialog.filter = "");
  let _, action = Tui_dialog.step dialog Tui_dialog.Ctrl_c in
  assert (action = Tui_dialog.Close);
  (* render_filter=false: typing does not accumulate or reset *)
  let dialog =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Variant"
      ~title_placeholder:"Search" ~render_filter:false
      [ item "default" "Default"; item "low" "low" ]
  in
  let dialog = { dialog with Tui_dialog.selected = 1 } in
  let dialog, _ =
    Tui_dialog.step_bound [] (Some "x") dialog (Tui_dialog.Char "x")
  in
  assert (dialog.Tui_dialog.filter = "");
  assert (dialog.Tui_dialog.selected = 1);
  (* grouped order: selected addresses grouped rows *)
  let dialog =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"T"
      ~title_placeholder:"Search"
      [
        Tui_dialog.make_item ~value:"a1" ~title:"A1" ~category:"A" ();
        Tui_dialog.make_item ~value:"b1" ~title:"B1" ~category:"B" ();
        Tui_dialog.make_item ~value:"a2" ~title:"A2" ~category:"A" ();
      ]
  in
  let values =
    List.map
      (fun (i : Tui_dialog.item) -> i.value)
      (Tui_dialog.visible_options dialog)
  in
  assert (values = [ "a1"; "a2"; "b1" ]);
  let dialog = { dialog with Tui_dialog.selected = 1 } in
  (match Tui_dialog.selected_option dialog with
   | Some i -> assert (i.Tui_dialog.value = "a2")
   | None -> assert false);
  (* current index skips disabled *)
  let dialog =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"T"
      ~title_placeholder:"Search" ~current:"b"
      [
        Tui_dialog.make_item ~value:"x" ~title:"X" ~disabled:true ();
        item "a" "A";
        item "b" "B";
      ]
  in
  assert (dialog.Tui_dialog.selected = 1);
  (* empty vs no-match *)
  let dialog =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"T"
      ~title_placeholder:"Search" ~empty_view:"Nothing here"
      ~no_match_view:"No matches here" [ item "a" "Alpha" ]
  in
  assert (Tui_dialog.empty_message dialog = "Nothing here");
  let dialog = { dialog with Tui_dialog.filter = "zzz" } in
  assert (Tui_dialog.empty_message dialog = "No matches here");
  (* skill dialog states *)
  let dialog = Tui_dialogs.skill_dialog Tui_dialogs.Loading in
  assert (dialog.Tui_dialog.title_placeholder = "Search");
  assert (not dialog.Tui_dialog.render_filter);
  assert (Tui_dialog.empty_message dialog = "Loading skills…");
  let dialog = Tui_dialogs.skill_dialog (Tui_dialogs.Loaded []) in
  assert (Tui_dialog.empty_message dialog = "No skills available");
  let dialog = { dialog with Tui_dialog.filter = "x" } in
  assert (Tui_dialog.empty_message dialog = "No skills found");
  (* mcp footer follows focused status/error *)
  let servers : Tui_dialogs.mcp_server list =
    [
      { name = "a"; status = "connected"; error = None; integration_id = None };
      {
        name = "b";
        status = "failed";
        error = Some "boom";
        integration_id = None;
      };
    ]
  in
  assert (
    Tui_dialogs.mcp_footer_actions servers (Some "a")
    = [ ("disconnect", "space") ]);
  assert (
    Tui_dialogs.mcp_footer_actions servers (Some "b")
    = [ ("retry", "space"); ("view error", "enter") ]);
  (* stash footer + placeholder *)
  let dialog =
    Tui_screens.stash_dialog ~now_ms:0.0 ~datetime:Tui_dialog.locale_datetime
      ~to_delete:None []
  in
  assert (dialog.Tui_dialog.title_placeholder = "Search");
  assert (dialog.Tui_dialog.footer_actions = [ ("delete", "ctrl+d") ]);
  (* experiments placeholder *)
  let dialog =
    Tui_screens.experiments_dialog ~config:[] ~flag_enabled:(fun _ -> false) ()
  in
  assert (dialog.Tui_dialog.title_placeholder = "Search");
  (* workspaces footer grouping + empty/no-match *)
  let dialog =
    Tui_screens.workspaces_dialog ~roots:[] ~current_directory:None
      ~sessions:[] ~project_id:"p" ~home:"/home/tester" ~to_delete:None
      ~removing:None ()
  in
  assert (dialog.Tui_dialog.title_placeholder = "Search");
  assert (
    dialog.Tui_dialog.footer_actions
    = [
        ("new", "ctrl+a");
        ("refresh", "ctrl+r");
        ("move", "ctrl+m");
        ("delete", "ctrl+d");
      ]);
  assert (dialog.Tui_dialog.footer_secondary = 2);
  assert (Tui_dialog.empty_message dialog = "No worktrees available");
  (* model search: title/provider keys, not model id; favorite first *)
  let model provider_id provider_name model_id name favorite :
      Tui_dialog.model_entry =
    {
      provider_id;
      provider_name;
      model_id;
      name;
      favorite;
      free = false;
      detail_text = None;
      recent_rank = None;
      favorite_rank = (if favorite then Some 0 else None);
    }
  in
  let dialog =
    Tui_dialog.model_dialog ~current:"p1/m1"
      [
        model "p1" "Provider One" "m1" "Alpha" true;
        model "p2" "Provider Two" "secret-id" "Alpha Two" false;
      ]
  in
  assert (
    List.mem ("unfavorite", "ctrl+f") dialog.Tui_dialog.footer_actions);
  let dialog = { dialog with Tui_dialog.filter = "secret" } in
  assert (Tui_dialog.visible_options dialog = []);
  let dialog = { dialog with Tui_dialog.filter = "alpha" } in
  (match Tui_dialog.visible_options dialog with
   | first :: _ -> assert (first.Tui_dialog.value = "p1/m1")
   | [] -> assert false);
  (* settings: detail, choice footer, legacy hint *)
  let stored _ = None in
  let dialog =
    Tui_dialogs.config_dialog ~current:"theme.name" ~stored ()
  in
  assert (dialog.Tui_dialog.footer_actions = []);
  assert (dialog.Tui_dialog.current = None);
  (match Tui_dialog.selected_option dialog with
   | Some i ->
       assert (contains (Option.value i.Tui_dialog.footer ~default:"") "↵");
       assert (i.Tui_dialog.detail <> None)
   | None -> assert false);
  let dialog =
    Tui_dialogs.config_dialog ~current:"theme.name" ~new_designs:false
      ~stored ()
  in
  assert (dialog.Tui_dialog.footer_actions = [ ("change", "←/→") ]);
  assert (dialog.Tui_dialog.current <> None);
  print_endline "test_par84 ok"
