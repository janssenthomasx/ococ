(* TUI residual: keybind registry dispatch + config override,
   plugins check/update keys, diff base picker, agent color
   override. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let make_state ?screens ?agents ?agent_colors session =
  let tui =
    Tui.create ~agent:"build" ~model:"big-pickle" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state =
    Tui_app.create ~width:120 ~height:40 ?agents ?agent_colors tui
  in
  match screens with
  | Some screens -> Tui_app.set_screens state screens
  | None -> state

let key_event c mods = `Key (`ASCII c, mods)

let dialog_kind state = Option.map fst state.Tui_app.dialog

let () =
  (* --- keybind registry matching --- *)
  let defaults = Tui_keybind.resolve (Json.Object []) in
  assert (Tui_keybind.matches defaults "command.palette.show" "ctrl+p");
  assert (not (Tui_keybind.matches defaults "command.palette.show" "ctrl+o"));
  assert (Tui_keybind.is_leader_key defaults "ctrl+x");
  assert (Tui_keybind.leader_command defaults "n" = Some "session.new");
  assert (Tui_keybind.leader_command defaults "m" = Some "model.list");
  assert (Tui_keybind.leader_command defaults "z" = None);
  (* leader bindings do not match in the global layer *)
  assert (not (Tui_keybind.matches defaults "session.new" "n"));
  (* config override: rebind palette, disable exit ctrl+c, new leader *)
  let config =
    match
      Json.parse
        {|{"keybinds":{"command.palette.show":"ctrl+k","app.exit":["ctrl+q"],"leader":"ctrl+g","session.new":"<leader>N"}}|}
    with
    | Ok json -> json
    | Error _ -> assert false
  in
  let bindings = Tui_keybind.resolve config in
  assert (Tui_keybind.matches bindings "command.palette.show" "ctrl+k");
  assert (not (Tui_keybind.matches bindings "command.palette.show" "ctrl+p"));
  assert (Tui_keybind.matches bindings "app.exit" "ctrl+q");
  assert (not (Tui_keybind.matches bindings "app.exit" "ctrl+c"));
  assert (Tui_keybind.is_leader_key bindings "ctrl+g");
  assert (Tui_keybind.leader_command bindings "N" = Some "session.new");
  assert (Tui_keybind.leader_command bindings "n" = None);
  (* false disables *)
  let config =
    match Json.parse {|{"keybinds":{"agent.cycle":false}}|} with
    | Ok json -> json
    | Error _ -> assert false
  in
  assert (
    not
      (Tui_keybind.matches (Tui_keybind.resolve config) "agent.cycle"
         "shift+tab"));

  (* --- dispatch through the registry in the app step --- *)
  let session = Session.create_new () in
  let screens =
    { Tui_screens.default_data with keybinds = bindings }
  in
  let state = make_state ~screens session in
  (* ctrl+k (rebound) opens the palette; ctrl+p no longer does *)
  let state, _ = Tui_app.step_term_event state (key_event 'k' [ `Ctrl ]) in
  assert (dialog_kind state <> None);
  let state = make_state ~screens session in
  let state, action =
    Tui_app.step_term_event state (key_event 'p' [ `Ctrl ])
  in
  assert (dialog_kind state = None);
  assert (action = Tui_app.Continue);
  (* new leader ctrl+g then N creates a new session (toast) *)
  let state, _ = Tui_app.step_term_event state (key_event 'g' [ `Ctrl ]) in
  let _state, _ = Tui_app.step_term_event state (key_event 'N' []) in
  (* ctrl+q exits with empty input; ctrl+c does not *)
  let state = make_state ~screens session in
  let _state, action =
    Tui_app.step_term_event state (key_event 'c' [ `Ctrl ])
  in
  assert (action <> Tui_app.Exit);
  let _state, action =
    Tui_app.step_term_event state (key_event 'q' [ `Ctrl ])
  in
  assert (action = Tui_app.Exit);
  (* default bindings still work without config *)
  let state = make_state session in
  let state, _ = Tui_app.step_term_event state (key_event 'p' [ `Ctrl ]) in
  assert (dialog_kind state <> None);
  let state = make_state session in
  let state, _ = Tui_app.step_term_event state (key_event 'x' [ `Ctrl ]) in
  let state, _ = Tui_app.step_term_event state (key_event 'm' []) in
  assert (dialog_kind state <> None);

  (* --- diff base picker --- *)
  let screens =
    {
      Tui_screens.default_data with
      diff_branches = [ "main"; "origin/dev"; "feature/x" ];
      diff_branch_search =
        (fun _ -> Ok [ "main"; "origin/dev"; "feature/x" ]);
      diff_source = "branch";
      diff_source_detail = Some "vs main";
    }
  in
  let state = make_state ~screens session in
  let state = Tui_app.open_dialog state Tui_app.Diff_source in
  let text =
    Tui_app.render_lines ~color:false ~width:120 ~height:40 state
    |> String.concat "\n"
  in
  assert (contains text "Base");
  (* select Base row: move to last item and submit *)
  let rec down state n =
    if n = 0 then state
    else
      let state, _ =
        Tui_app.step_term_event state (`Key (`Arrow `Down, []))
      in
      down state (n - 1)
  in
  let state = down state 4 in
  let state, _ = Tui_app.step_term_event state (`Key (`ASCII 'M', [ `Ctrl ])) in
  assert (dialog_kind state = Some Tui_app.Diff_base);
  (* branches load async: loading view first, tick resolves *)
  let state =
    Tui_app.tick ~now:(Unix.gettimeofday () +. 1.) state
  in
  let text =
    Tui_app.render_lines ~color:false ~width:120 ~height:40 state
    |> String.concat "\n"
  in
  assert (contains text "Search local and remote branches");
  assert (contains text "origin/dev");
  assert (contains text "feature/x");
  (* pick origin/dev *)
  let state = down state 1 in
  let state, action = Tui_app.step_term_event state (`Key (`ASCII 'M', [ `Ctrl ])) in
  assert (action = Tui_app.Command "diff.base:origin/dev");
  assert (state.screens.diff_base = Some "origin/dev");

  (* --- agent color override --- *)
  let tui =
    Tui.create ~agent:"build" ~agent_color_override:"#ff8800"
      ~agent_index:1 ~color_enabled:false session
  in
  let color = Tui.agent_color tui in
  assert (color.Tui_theme.r = 255 && color.g = 136 && color.b = 0);
  (* invalid override falls back to categorical *)
  let tui =
    Tui.create ~agent:"build" ~agent_color_override:"not-a-color"
      ~color_enabled:false session
  in
  let _ = Tui.agent_color tui in
  (* cycle syncs override + index *)
  let agents = [ ("build", None); ("plan", None); ("custom", None) ] in
  let agent_colors =
    [ ("build", None); ("plan", Some "#00ff00"); ("custom", None) ]
  in
  let state = make_state ~agents ~agent_colors session in
  let state, action =
    Tui_app.step_term_event state (`Key (`Tab, [ `Shift ]))
  in
  assert (action = Tui_app.Agent_selected "plan");
  let tui = Tui_app.tui state in
  assert (tui.Tui.agent_color_override = Some "#00ff00");
  assert (tui.Tui.agent_index = 1);
  let color = Tui.agent_color tui in
  assert (color.Tui_theme.g = 255 && color.r = 0);

  print_endline "test_tui9 ok"
