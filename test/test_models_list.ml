open Ocaml_opencode_lib

let entry ~provider_id ~provider_name id name ?(favorite = false)
    ?recent_rank ?(free = false) () : Tui_dialog.model_entry =
  {
    provider_id;
    provider_name;
    model_id = id;
    name;
    favorite;
    free;
    detail_text = None;
    recent_rank; favorite_rank = None;
  }

let () =
  (* dialog-model.tsx connected list: Favorites, Recent, then
     grouped providers (opencode-go, opencode, provider name),
     opencode Free group last; favorites/recents are not repeated
     in the main list *)
  let models =
    [
      entry ~provider_id:"anthropic" ~provider_name:"Anthropic" "claude"
        "Claude" ();
      entry ~provider_id:"opencode" ~provider_name:"Personal / OpenCode"
        "free-1" "Free One" ~free:true ();
      entry ~provider_id:"opencode" ~provider_name:"Personal / OpenCode"
        "paid-1" "Paid One" ();
      entry ~provider_id:"opencode-go" ~provider_name:"OpenCode Go" "go-1"
        "Go One" ();
      entry ~provider_id:"opencode" ~provider_name:"Personal / OpenCode"
        "fav-1" "Fav One" ~favorite:true ();
      entry ~provider_id:"opencode" ~provider_name:"Personal / OpenCode"
        "recent-1" "Recent One" ~recent_rank:1 ();
      entry ~provider_id:"anthropic" ~provider_name:"Anthropic" "recent-2"
        "Recent Two" ~recent_rank:0 ();
    ]
  in
  let dialog = Tui_dialog.model_dialog ~connected:true models in
  let rows =
    List.map
      (fun (item : Tui_dialog.item) ->
        (Option.value item.category ~default:"", item.title))
      dialog.options
  in
  assert (
    rows
    = [
        ("Favorites", "Fav One");
        ("Recent", "Recent Two");
        ("Recent", "Recent One");
        ("OpenCode Go", "Go One");
        ("Personal / OpenCode", "Paid One");
        ("Anthropic", "Claude");
        ("Free", "Free One");
      ]);
  (* Model.available order in models_of_catalog: newest release
     first, deprecated/disabled/non-chat dropped, paid models of a
     connected provider included (not only free) *)
  let model provider_id id ~released ?(status = "active")
      ?(enabled = true) ?(type_ = "chat") ?(input = 1.) () =
    {
      (Models_catalog.empty_model provider_id id) with
      Models_catalog.name = id;
      released;
      status;
      enabled;
      type_;
      cost =
        [
          {
            Models_catalog.tier_size = None;
            input;
            output = 1.;
            cache_read = 0.;
            cache_write = 0.;
          };
        ];
    }
  in
  let snapshot id name models : Models_catalog.snapshot =
    {
      provider = { (Models_catalog.empty_provider id) with name };
      models;
      environment = [];
    }
  in
  let catalog =
    [
      snapshot "opencode" "OpenCode"
        [
          model "opencode" "old-paid" ~released:100. ();
          model "opencode" "new-paid" ~released:300. ();
          model "opencode" "deprecated" ~released:400.
            ~status:"deprecated" ();
          model "opencode" "disabled" ~released:500. ~enabled:false ();
          model "opencode" "image" ~released:600. ~type_:"image" ();
          model "opencode" "free" ~released:200. ~input:0. ();
        ];
      snapshot "anthropic" "Anthropic"
        [ model "anthropic" "claude" ~released:250. () ];
    ]
  in
  let listed = Tui_wiring.models_of_catalog catalog in
  assert (
    List.map (fun (e : Tui_dialog.model_entry) -> e.model_id) listed
    = [ "new-paid"; "claude"; "free"; "old-paid" ]);
  (* dialog selection highlight: opencode theme
     background.action.primary.focused is interactive.600, the
     dark blue #23344b -- not the classic theme's orange *)
  let theme = Tui_theme.opencode_dark in
  let focused = theme.Tui_theme.background_action_primary.focused in
  assert ((focused.r, focused.g, focused.b) = (0x23, 0x34, 0x4b));
  let dialog =
    Tui_dialog.model_dialog ~theme ~connected:true
      [
        entry ~provider_id:"opencode" ~provider_name:"OpenCode" "a" "A" ();
        entry ~provider_id:"opencode" ~provider_name:"OpenCode" "b" "B" ();
      ]
  in
  let lines = Tui_dialog.render_lines ~width:80 ~height:24 dialog in
  let rendered = String.concat "\n" lines in
  let contains needle =
    let rec go i =
      i + String.length needle <= String.length rendered
      && (String.sub rendered i (String.length needle) = needle
         || go (i + 1))
    in
    go 0
  in
  assert (contains "48;2;35;52;75");
  print_endline "test_models_list ok"
