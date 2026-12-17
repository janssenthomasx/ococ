open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let render state =
  Tui_dialog.render ~color:false ~width:80 ~height:24 state

let () =
  (* command palette: Suggested first, placeholder, esc hint *)
  let palette = Tui_dialog.command_palette ~color_enabled:false () in
  let text = render palette in
  assert (contains text "Search commands");
  assert (contains text "esc");
  assert (contains text "Suggested");
  assert (contains text "Switch model");
  assert (contains text "┃");
  (* suggested duplicates strip back to the command id on select *)
  let first = Tui_dialog.selected_option palette in
  assert (Option.is_some first);
  (* filter narrows and flattens, typing resets selection *)
  let state, _ = Tui_dialog.step palette (Tui_dialog.Char "model") in
  let values =
    Tui_dialog.visible_options state
    |> List.map (fun (item : Tui_dialog.item) -> item.value)
  in
  assert (List.mem "model.list" values);
  assert (state.selected = 0);
  let _, action = Tui_dialog.step state Tui_dialog.Enter in
  assert (action = Tui_dialog.Select "model.list");
  (* no match *)
  let state, _ = Tui_dialog.step palette (Tui_dialog.Char "zzzzqq") in
  assert (contains (render state) "No results found");
  let _, action = Tui_dialog.step state Tui_dialog.Enter in
  assert (action = Tui_dialog.Continue);
  (* movement wraps, ctrl+p prev / ctrl+n next inside dialog *)
  let state, _ = Tui_dialog.step palette Tui_dialog.Up in
  let count = List.length (Tui_dialog.visible_options palette) in
  assert (state.selected = count - 1);
  let state, _ = Tui_dialog.step state Tui_dialog.Ctrl_n in
  assert (state.selected = 0);
  let state, _ = Tui_dialog.step state Tui_dialog.Page_down in
  assert (state.selected = 10 mod count);
  let state, _ = Tui_dialog.step state Tui_dialog.End in
  assert (state.selected = count - 1);
  let _, action = Tui_dialog.step state Tui_dialog.Escape in
  assert (action = Tui_dialog.Close);
  (* leader ctrl+x sequences and ctrl+p palette outside dialog *)
  let leader, action = Tui_dialog.global_step Tui_dialog.Idle Tui_dialog.Ctrl_p in
  assert (leader = Tui_dialog.Idle && action = Tui_dialog.Open_palette);
  let leader, action =
    Tui_dialog.global_step Tui_dialog.Idle (Tui_dialog.Char "\024")
  in
  assert (match leader with Tui_dialog.Leader_pending _ -> action = Tui_dialog.Leader_armed | Idle -> false);
  let leader, action =
    Tui_dialog.global_step leader (Tui_dialog.Char "m")
  in
  assert (leader = Tui_dialog.Idle && action = Tui_dialog.Run_command "model.list");
  let _, action =
    Tui_dialog.global_step (Tui_dialog.Leader_pending (Unix.gettimeofday () +. 2.0)) (Tui_dialog.Char "l")
  in
  assert (action = Tui_dialog.Run_command "session.list");
  (* model dialog *)
  let models =
    [
      {
        Tui_dialog.provider_id = "anthropic";
        provider_name = "Anthropic";
        model_id = "claude-sonnet";
        name = "Claude Sonnet";
        favorite = true;
        free = false; detail_text = None; recent_rank = None; favorite_rank = None;
      };
      {
        Tui_dialog.provider_id = "opencode";
        provider_name = "OpenCode";
        model_id = "free-1";
        name = "Free One";
        favorite = false;
        free = true; detail_text = None; recent_rank = None; favorite_rank = None;
      };
    ]
  in
  let dialog =
    Tui_dialog.model_dialog ~color_enabled:false
      ~current:"anthropic/claude-sonnet" models
  in
  let text = render dialog in
  assert (contains text "Search models");
  assert (contains text "Anthropic");
  assert (contains text "Claude Sonnet");
  assert (contains text "▪");
  assert (contains text "connect integration");
  assert (contains text "ctrl+a");
  (* agent dialog *)
  let dialog =
    Tui_dialog.agent_dialog ~color_enabled:false ~current:"build"
      [ ("build", Some "Build agent"); ("plan", Some "Plan agent") ]
  in
  let text = render dialog in
  assert (contains text "Search agents");
  assert (contains text "build");
  assert (contains text "Build agent");
  (* session dialog is large, footer actions present *)
  let dialog =
    Tui_dialog.session_dialog ~color_enabled:false ~current:"ses_1" ~tabs_enabled:false ~directory:"/tmp/proj" ~project_id:"proj1" ~project_name:"proj"
      [
        Tui_dialog.make_session_entry ~directory:"/tmp/proj" ~project_id:"proj1" ~id:"ses_1" ~title:"Fix tests"
          ~updated_ms:(Int64.of_float (Unix.gettimeofday () *. 1000.))
          ();
      ]
  in
  assert (dialog.size = Tui_dialog.Large);
  let text = Tui_dialog.render ~color:false ~width:100 ~height:30 dialog in
  assert (contains text "Search sessions");
  assert (contains text "Today");
  assert (contains text "Fix tests");
  assert (contains text "pin/unpin");
  assert (contains text "all projects");
  (* empty list *)
  let dialog = Tui_dialog.agent_dialog ~color_enabled:false [] in
  assert (contains (render dialog) "No items available");
  print_endline "test_tui_dialog ok"
