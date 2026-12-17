open Ocaml_opencode_lib

let entry id name ?(favorite = false) ?recent_rank ?detail_text () :
    Tui_dialog.model_entry =
  {
    provider_id = "opencode";
    provider_name = "OpenCode";
    model_id = id;
    name;
    favorite;
    free = true;
    detail_text;
    recent_rank; favorite_rank = None;
  }

let () =
  (* free models dialog: favorites, recent, preferred free order;
     detail line carried *)
  let models =
    [
      entry "muse-ember-1.1-free" "Ember" ~detail_text:"Text · 200K" ();
      entry "big-pickle" "Big Pickle" ();
      entry "other-free" "Other" ~recent_rank:0 ();
      entry "fav-free" "Fav" ~favorite:true ();
    ]
  in
  let dialog =
    Tui_dialog.model_dialog ~connected:false models
  in
  let titles =
    List.map (fun (item : Tui_dialog.item) -> item.title) dialog.options
  in
  assert (titles = [ "Fav"; "Other"; "Big Pickle"; "Ember" ]);
  let ember =
    List.find
      (fun (item : Tui_dialog.item) -> item.title = "Ember")
      dialog.options
  in
  assert (ember.detail = Some "Text · 200K");
  (* dialog.select registry: remapped next key works, default
     down no longer moves when rebound *)
  let bindings =
    Tui_keybind.resolve
      (Json.Object
         [
           ( "keybinds",
             Json.Object
               [ ("dialog.select.next", Json.String "ctrl+j") ] );
         ])
  in
  let dialog2 = Tui_dialog.model_dialog ~connected:false models in
  let moved, _ =
    Tui_dialog.step_bound bindings (Some "ctrl+j") dialog2
      Tui_dialog.Other
  in
  assert (moved.selected = dialog2.selected + 1);
  let unmoved, _ =
    Tui_dialog.step_bound bindings (Some "down") dialog2 Tui_dialog.Down
  in
  assert (unmoved.selected = dialog2.selected);
  (* model preference round trip incl. explicit default *)
  let path =
    Filename.concat (Filename.get_temp_dir_name ()) "tui10-model.json"
  in
  (try Sys.remove path with _ -> ());
  let model =
    { Model_preference.provider_id = "opencode"; model_id = "m1" }
  in
  Model_preference.save_variant ~path model (Some "high");
  assert (
    Model_preference.resolve_variant (Model_preference.load ~path ()) model
    = Some "high");
  Model_preference.save_variant ~path model None;
  let pref = Model_preference.load ~path () in
  assert (Model_preference.resolve_variant pref model = None);
  assert (List.assoc_opt "opencode/m1" pref.variant = Some "default");
  Model_preference.add_recent ~path model;
  Model_preference.set_favorite ~path model true;
  let pref = Model_preference.load ~path () in
  assert (pref.recent = [ model ] && pref.favorite = [ model ]);
  (* autocomplete alias display *)
  let options = Tui_slash.completion_options () in
  let filtered = Tui_input.filter_options Tui_input.Command "quit" options in
  assert (
    List.exists
      (fun (opt : Tui_input.completion_option) ->
        String.starts_with ~prefix:"/quit" opt.display)
      filtered);
  (* horizontal tab strip: title cell then add button *)
  let tabs =
    Tui_sidebar.create_tabs
      [
        {
          Tui_sidebar.session_id = "s1";
          title = None;
          detail = "";
          unread = None;
          busy = false;
          draft = false;
        };
      ]
      "s1"
  in
  let strip =
    Tui_sidebar.render_tabs_horizontal ~color:false ~width:120 tabs
  in
  assert (String.starts_with ~prefix:"   New session" strip);
  assert (String.contains strip '+');
  print_endline "test_tui10 ok"
