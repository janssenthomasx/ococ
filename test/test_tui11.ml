(* Batch19 tui11: free-limit notice + Go upsell decision,
   assistant footer duration/display name, tab marquee/hover
   close, favorite ctrl+f, panels keybind registry, JS TUI
   plugin activate/deactivate lifecycle. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let () =
  (* --- free-limit notice + footer --- *)
  let model : Message.model_ref =
    {
      providerID = "opencode";
      id = "muse-ember-1.1-free";
      variant = None;
    }
  in
  let error : Message.error =
    {
      type_ = "provider.free-limit";
      message = "Free usage limit reached";
      status = Some 429;
      retryAfterMs = None;
    }
  in
  let message =
    match
      Message.assistant ~error ~agent:"build" ~model
        [ Message.Text { text = ""; native = None } ]
    with
    | Message.Assistant a ->
        Message.Assistant
          {
            a with
            base = { a.base with time_created = 1000L };
            time_completed = Some 3500L;
          }
    | other -> other
  in
  let lines =
    Tui_message.message_lines ~color:false
      ~model_name:"Muse Ember 1.1 Free" ~width:80 message
  in
  let joined = String.concat "\n" lines in
  assert (contains joined "You've used today's free messages.");
  assert (contains joined "Upgrade to OpenCode Go");
  assert (contains joined "/connect");
  assert (contains joined "/models");
  assert (not (contains joined "Error: Free usage"));
  (* footer: display name + auto duration 2.5s *)
  assert (contains joined "Build");
  assert (contains joined "Muse Ember 1.1 Free");
  assert (contains joined "2.5s");
  (* --- Go upsell decision --- *)
  let store last dont =
    { Tui_screens.last_seen_at = last; dont_show = dont }
  in
  assert (Tui_screens.go_upsell_should_show ~now_ms:1000. (store None false));
  assert (
    not
      (Tui_screens.go_upsell_should_show ~now_ms:1000. (store None true)));
  assert (
    not
      (Tui_screens.go_upsell_should_show ~now_ms:1000.
         (store (Some 999.) false)));
  assert (
    Tui_screens.go_upsell_should_show ~now_ms:(86_400_000. +. 1000.)
      (store (Some 1000.) false));
  let roundtrip =
    Tui_screens.go_upsell_store_of_json
      (Tui_screens.go_upsell_store_to_json (store (Some 42.) true))
  in
  assert (roundtrip.last_seen_at = Some 42. && roundtrip.dont_show);
  (* --- tab marquee --- *)
  assert (Tui_sidebar.marquee_overflows "abcdefghij" 5);
  assert (not (Tui_sidebar.marquee_overflows "abc" 5));
  assert (Tui_sidebar.marquee_text "abcdefghij" 5 0 = "abcde");
  assert (Tui_sidebar.marquee_text "abcdefghij" 5 3 = "defgh");
  (* wrap through gap *)
  let wrapped = Tui_sidebar.marquee_text "abcdefghij" 5 10 in
  assert (contains wrapped "·" || contains wrapped "a");
  (* hover close glyph in strip *)
  let session = Session.create_new () in
  let tui =
    Tui.create ~agent:"build" ~model:"big-pickle" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  let strip =
    Tui_sidebar.render_tabs_horizontal ~color:false
      ~hovered:(Session.id session) ~width:120 state.tabs
  in
  assert (contains strip "✕");
  let strip_plain =
    Tui_sidebar.render_tabs_horizontal ~color:false ~width:120 state.tabs
  in
  assert (not (contains strip_plain "✕"));
  (* close_tab_by_id *)
  let tabs_state, action =
    Tui_sidebar.close_tab_by_id state.tabs (Session.id session)
  in
  assert (tabs_state.tabs = []);
  assert (action = Tui_sidebar.Closed (Session.id session));
  (* --- favorite ctrl+f --- *)
  let models : Tui_dialog.model_entry list =
    [
      {
        provider_id = "opencode";
        provider_name = "OpenCode";
        model_id = "big-pickle";
        name = "Big Pickle";
        favorite = false;
        detail_text = None;
        recent_rank = None; favorite_rank = None;
        free = true;
      };
    ]
  in
  let state = { state with models } in
  let state = Tui_app.open_dialog state Tui_app.Models in
  let _, action =
    Tui_app.step_term_event state (`Key (`ASCII 'f', [ `Ctrl ]))
  in
  assert (action = Tui_app.Command "model.favorite:opencode/big-pickle");
  (* toggle_favorite persistence roundtrip *)
  let path = Filename.temp_file "model-pref" ".json" in
  let model_pref : Model_preference.model =
    { provider_id = "opencode"; model_id = "big-pickle" }
  in
  assert (Model_preference.toggle_favorite ~path model_pref);
  assert (not (Model_preference.toggle_favorite ~path model_pref));
  Sys.remove path;
  (* --- panels keybind registry: plugins nav rebind --- *)
  let keybinds =
    Tui_keybind.resolve
      (Json.Object
         [
           ( "keybinds",
             Json.Object
               [ ("dialog.select.next", Json.String "ctrl+j") ] );
         ])
  in
  assert (Tui_keybind.matches keybinds "dialog.select.next" "ctrl+j");
  assert (not (Tui_keybind.matches keybinds "dialog.select.next" "down"));
  (* --- JS TUI plugin lifecycle --- *)
  let reg = Tui_feature.tui_plugin_register "ext.plugin" in
  let reg, ok =
    Tui_feature.tui_plugin_activate reg
      ~setup:(fun () -> Ok ([ "home" ], [ "sidebar" ], 2))
  in
  assert (ok && reg.plugin_active && reg.plugin_routes = [ "home" ]);
  let cleaned = ref false in
  let reg, ok =
    Tui_feature.tui_plugin_deactivate reg
      ~cleanup:(fun () ->
        cleaned := true;
        Ok ())
  in
  assert (ok && !cleaned && not reg.plugin_active);
  assert (reg.plugin_routes = [] && reg.plugin_slots = []);
  (* deactivate inactive is no-op false *)
  let _, ok =
    Tui_feature.tui_plugin_deactivate reg ~cleanup:(fun () -> Ok ())
  in
  assert (not ok);
  (* setup failure clears contributions + records error *)
  let reg, ok =
    Tui_feature.tui_plugin_activate reg
      ~setup:(fun () -> Error "boom")
  in
  assert (not ok && not reg.plugin_active);
  assert (reg.plugin_setup_error = Some "boom");
  (* --- wide-screen screenshot items --- *)
  (* tab overflow markers *)
  let many_tabs =
    List.init 20 (fun i ->
        {
          Tui_sidebar.session_id = "ses_" ^ string_of_int i;
          title = Some ("Tab " ^ string_of_int i);
          detail = "";
          busy = false;
          draft = false;
          unread = None;
        })
  in
  let tabs_state = { state.tabs with tabs = many_tabs; active = "ses_19" } in
  let strip =
    Tui_sidebar.render_tabs_horizontal ~color:false ~width:120 tabs_state
  in
  assert (contains strip "‹");
  (* footer context usage + auto metadata *)
  let usage_message =
    Message.assistant ~agent:"build" ~model
      ~tokens:
        {
          Message.input = 200000.;
          output = 20300.;
          reasoning = 0.;
          cache_read = 0.;
          cache_write = 0.;
        }
      [ Message.Text { text = "hi"; native = None } ]
  in
  let session2 = Session.create_new () in
  ignore (Session.add_message session2 usage_message);
  let tui2 =
    Tui.create ~agent:"build" ~model:"muse-ember-1.1-free"
      ~provider:"opencode" ~model_label:"Muse Ember 1.1 Free"
      ~provider_label:"Personal/OpenCode" ~variant:"high" ~auto:true
      ~context_limit:1048576 ~directory:"/tmp/proj" ~color_enabled:false
      session2
  in
  assert (contains (Tui.metadata_line tui2) "Build auto");
  assert (contains (Tui.metadata_line tui2) "Personal/OpenCode");
  assert (contains (Tui.metadata_line tui2) "high");
  let footer = Tui.footer_line ~color:false ~width:160 tui2 in
  assert (contains footer "220.3K (21%)");
  assert (contains footer "ctrl+p commands");
  (* knight rider YOYO *)
  assert (Tui_message.knight_rider_position 0 = (0, true));
  assert (Tui_message.knight_rider_position 7 = (7, true));
  assert (Tui_message.knight_rider_position 20 = (3, false));
  let f0 = Tui_message.knight_rider_line ~color:false ~frame:0 () in
  let f4 = Tui_message.knight_rider_line ~color:false ~frame:4 () in
  assert (f0 <> f4);
  assert (contains f0 "■");
  print_endline "test_tui11 ok"
