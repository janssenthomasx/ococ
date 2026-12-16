open Ocaml_opencode_lib

(* TUI dialog side effects: settings save, mcp toggle, debug
   clipboard, rename submit, usage data, Settings left/right. *)

let contains haystack needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec go i =
    i + nlen <= hlen
    && (String.sub haystack i nlen = needle || go (i + 1))
  in
  nlen = 0 || go 0

let temp_dir () =
  let dir = Filename.temp_file "tui-effects" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o755;
  dir

let () =
  (* --- settings save/load round trip, other keys preserved --- *)
  let dir = temp_dir () in
  let path = Filename.concat dir "tui.json" in
  let channel = open_out_bin path in
  output_string channel {|{"mouse":false,"theme":{"name":"opencode"}}|};
  close_out channel;
  let config = Tui_effects.load_config path in
  let mouse = Option.get (Tui_effects.find_setting "mouse") in
  assert (Tui_effects.stored_lookup config mouse = Some (Tui_dialogs.SBool false));
  let animations = Option.get (Tui_effects.find_setting "animations") in
  let config =
    Tui_effects.save_setting ~path config animations (Tui_dialogs.SBool true)
  in
  assert (Tui_effects.stored_lookup config animations = Some (Tui_dialogs.SBool true));
  let reloaded = Tui_effects.load_config path in
  assert (Tui_effects.stored_lookup reloaded mouse = Some (Tui_dialogs.SBool false));
  let theme = Option.get (Tui_effects.find_setting "theme.name") in
  assert (
    Tui_effects.stored_lookup reloaded theme
    = Some (Tui_dialogs.SString "opencode"));
  (* nested path write replaces non-object intermediate *)
  let config =
    Tui_effects.set_path (Json.Object [ ("session", Json.String "x") ])
      [ "session"; "sidebar" ] (Json.String "hide")
  in
  assert (
    Tui_effects.get_path config [ "session"; "sidebar" ]
    = Some (Json.String "hide"));
  (* missing file loads empty *)
  assert (
    Tui_effects.load_config (Filename.concat dir "nope.json")
    = Json.Object []);

  (* --- mcp toggle decisions --- *)
  let server name status integration_id error : Tui_dialogs.mcp_server =
    { name; status; integration_id; error }
  in
  let servers =
    [
      server "a" "connected" None None;
      server "b" "disabled" None None;
      server "c" "needs_auth" (Some "int-1") (Some "nope");
      server "d" "pending" None None;
      server "e" "failed" None (Some "boom");
    ]
  in
  assert (Tui_effects.mcp_toggle ~loading:[] servers "a" = Mcp_disconnect "a");
  assert (Tui_effects.mcp_toggle ~loading:[] servers "b" = Mcp_connect "b");
  assert (Tui_effects.mcp_toggle ~loading:[] servers "e" = Mcp_connect "e");
  assert (Tui_effects.mcp_toggle ~loading:[] servers "c" = Mcp_sign_in "int-1");
  assert (Tui_effects.mcp_toggle ~loading:[] servers "d" = Mcp_busy);
  assert (Tui_effects.mcp_toggle ~loading:[ "a" ] servers "a" = Mcp_busy);
  assert (Tui_effects.mcp_toggle ~loading:[] servers "zz" = Mcp_unknown);
  assert (Tui_effects.mcp_settle [ "a"; "b" ] "a" = [ "b" ]);
  let title, error, context =
    Tui_effects.mcp_error_detail (List.nth servers 4)
  in
  assert (title = "MCP server: e" && error = "boom");
  assert (contains context "Configuration: mcp.servers.e");

  (* --- debug clipboard --- *)
  assert (Tui_effects.base64 "hello" = "aGVsbG8=");
  assert (Tui_effects.osc52 "hi" = "\027]52;c;aGk=\007");
  let emitted = ref "" in
  let ok =
    Tui_effects.copy_to_clipboard
      ~emit:(fun text -> emitted := text)
      ~run:(fun _ _ -> true)
      "Version: 2.5.1 (latest)"
  in
  assert ok;

  (* --- rename submit --- *)
  assert (Tui_effects.rename_submit "   " = Rename_noop);
  assert (Tui_effects.rename_submit "  New title " = Rename_submit "New title");

  (* --- usage data --- *)
  assert (Tui_effects.usage_lines Usage_loading = [ "Loading…" ]);
  assert (
    contains
      (List.hd (Tui_effects.usage_lines Usage_signed_out))
      "/connect");
  let lines =
    Tui_effects.usage_lines
      (Usage_limits
         {
           workspace = Some "acme";
           resets = Some "Resets tomorrow";
           go = [ ("5 hour", "resets soon", "42% used") ];
           rows = [ ("Model A", Some "$3.00 left") ];
         })
  in
  assert (List.hd lines = "Workspace: acme");
  assert (List.exists (fun line -> contains line "42% used") lines);
  assert (List.exists (fun line -> contains line "Console limits") lines);
  let empty =
    Tui_effects.usage_lines
      (Usage_limits { workspace = None; resets = None; go = []; rows = [] })
  in
  assert (contains (List.hd empty) "No limits apply");
  let session_lines =
    Tui_effects.usage_lines_of_session ~tokens:(Some 1234) ~cost:0.5
      ~model_name:(Some "Model A")
  in
  assert (List.exists (fun line -> contains line "1234") session_lines);

  (* --- Tui_app: Settings left/right + Enter, selection kept --- *)
  let session = Session.create "ses_test" in
  let tui = Tui.create ~directory:dir session in
  let state = Tui_app.create tui in
  let state, _ = Tui_app.dispatch_command state "opencode.settings" in
  assert (state.dialog <> None);
  (* move to Animations (index 2), Right toggles on *)
  let key k = Tui_app.step_term_event state k in
  ignore key;
  let state, _ =
    Tui_app.step_term_event state (`Key (`Arrow `Down, []))
  in
  let state, _ =
    Tui_app.step_term_event state (`Key (`Arrow `Down, []))
  in
  let state, action =
    Tui_app.step_term_event state (`Key (`Arrow `Right, []))
  in
  (match action with
   | Tui_app.Setting_changed ("animations", Tui_dialogs.SBool true) -> ()
   | _ -> assert false);
  assert (state.dialog <> None);
  (* Left toggles back off, dialog still open *)
  let state, action =
    Tui_app.step_term_event state (`Key (`Arrow `Left, []))
  in
  (match action with
   | Tui_app.Setting_changed ("animations", Tui_dialogs.SBool false) -> ()
   | _ -> assert false);
  (* Enter cycles forward too *)
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'M', [ `Ctrl ]))
  in
  (match action with
   | Tui_app.Setting_changed ("animations", Tui_dialogs.SBool true) -> ()
   | _ -> assert false);
  assert (state.dialog <> None);

  (* --- Tui_app: MCP space toggle + Enter detail --- *)
  let state =
    Tui_app.set_mcp_servers (Tui_app.create tui) servers
  in
  let state, _ = Tui_app.dispatch_command state "mcp.list" in
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII ' ', []))
  in
  (match action with
   | Tui_app.Mcp_toggle "a" -> ()
   | _ -> assert false);
  assert (state.mcp_loading = [ "a" ]);
  (* second space while loading is a no-op *)
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII ' ', []))
  in
  assert (action = Tui_app.Continue);
  let state = Tui_app.mcp_settled state "a" in
  assert (state.mcp_loading = []);

  (* --- Tui_app: debug copy --- *)
  let entries =
    Tui_dialogs.debug_entries ~version:"2.5.1" ~channel:"latest"
      ~date:"2026-12-17" ~os:"linux" ~terminal:"xterm"
      ~session_id:(Some "ses_test") ~model:(Some "opencode/model")
  in
  let state =
    Tui_app.set_debug_entries (Tui_app.create tui) entries
  in
  let state, _ = Tui_app.dispatch_command state "opencode.debug" in
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'c', []))
  in
  (match action with
   | Tui_app.Debug_copy text ->
       assert (contains text "Version: 2.5.1 (latest)")
   | _ -> assert false);
  assert state.debug_copied;
  assert (state.toast = Some Tui_dialogs.debug_copied_toast);
  let rendered =
    Tui_app.render_lines ~width:80 ~height:24 state
    |> String.concat "\n"
  in
  assert (contains rendered "✓ copied");

  (* --- Tui_app: rename submit --- *)
  let state, _ =
    Tui_app.dispatch_command (Tui_app.create tui) "session.rename"
  in
  assert (state.panel <> None);
  let type_text state text =
    String.fold_left
      (fun state char ->
        fst
          (Tui_app.step_term_event state
             (`Key (`ASCII char, []))))
      state text
  in
  let state = type_text state "  Hello" in
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'M', [ `Ctrl ]))
  in
  (match action with
   | Tui_app.Rename_submit ("ses_test", "Hello") -> ()
   | _ -> assert false);
  assert (state.panel = None);
  (* empty rename stays open, no submit *)
  let state, _ =
    Tui_app.dispatch_command (Tui_app.create tui) "session.rename"
  in
  let _state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'M', [ `Ctrl ]))
  in
  assert (action = Tui_app.Continue);

  print_endline "test_tui_effects ok"
