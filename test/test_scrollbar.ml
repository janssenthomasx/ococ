open Ocaml_opencode_lib

(* Transcript scrollbar: config session.scrollbar (default on,
   original) renders the opentui track/thumb at the content
   column's right edge; thumb tracks offset, wheel moves it,
   track press jumps and thumb drags. Settings live in cli.json
   (tui.json is only the migration source while cli.json is
   absent) -- reading tui.json directly ignored an enabled
   scrollbar written by the original. *)

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let long_state ~width ~height pairs =
  let session = Session.create_new ~title:"Scroll" () in
  for i = 1 to pairs do
    Session.add_user session (Printf.sprintf "question-%02d" i);
    ignore
      (Session.add_message session
         (Message.assistant_text ~agent:"build"
            ~model:
              { Message.id = "test-model"; providerID = "test"; variant = None }
            (Printf.sprintf "answer-%02d line one\nanswer-%02d line two" i i)))
  done;
  let tui =
    Tui.create ~model:"test-model" ~provider:"test"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  Tui_app.create ~width ~height tui

let enable state =
  fst (Tui_app.dispatch_command state "session.toggle.scrollbar")

(* thumb rows + column from the rendered cell frame *)
let thumb_cells state ~width ~height =
  Tui_app.image_of_state state
  |> Tui_notty.render_to_string ~width ~height
  |> String.split_on_char '\n'
  |> List.mapi (fun y line ->
         (* byte index of the block; content is ASCII here *)
         let rec find i =
           if i + 3 > String.length line then None
           else if String.sub line i 3 = "\xe2\x96\x88" then Some i
           else find (i + 1)
         in
         Option.map (fun x -> (x, y)) (find 0))
  |> List.filter_map Fun.id

let step state event = fst (Tui_app.step_term_event state event)

let page state key n =
  let rec go state n =
    if n = 0 then state else go (step state (`Key (key, []))) (n - 1)
  in
  go state n

let () =
  (* --- config source: cli.json wins, tui.json migrates --- *)
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "scrollbar-%d" (Unix.getpid ()))
  in
  Tui_effects.mkdir_p dir;
  let cli = Filename.concat dir "cli.json" in
  let tui_json = Filename.concat dir "tui.json" in
  let scrollbar_of config =
    Tui_effects.get_path config [ "session"; "scrollbar" ]
  in
  write tui_json {|{"session":{"scrollbar":true}}|};
  assert (scrollbar_of (Tui_effects.load_config cli) = Some (Json.Bool true));
  write cli {|{"session":{"scrollbar":false}}|};
  assert (scrollbar_of (Tui_effects.load_config cli) = Some (Json.Bool false));
  write cli {|{"session":{"scrollbar":true}}|};
  assert (scrollbar_of (Tui_effects.load_config cli) = Some (Json.Bool true));
  let paths : Global_paths.t =
    {
      home = dir;
      data = dir;
      cache = dir;
      config = dir;
      state = dir;
      tmp = dir;
      bin = dir;
      log = dir;
      repos = dir;
      db = dir;
    }
  in
  assert (Tui_data.tui_config_path paths = cli);

  (* --- rendering: on by default, toggle off/on --- *)
  let state = long_state ~width:80 ~height:30 60 in
  assert (thumb_cells state ~width:80 ~height:30 <> []);
  let state = enable state in
  assert (thumb_cells state ~width:80 ~height:30 = []);
  let state = enable state in
  let bottom = thumb_cells state ~width:80 ~height:30 in
  assert (bottom <> []);
  (* one column, at the content right edge (width 80, no sidebar) *)
  let track_x = fst (List.hd bottom) in
  assert (List.for_all (fun (x, _) -> x = track_x) bottom);
  assert (track_x >= 76 && track_x < 80);
  let rows cells = List.map snd cells in
  let bottom_top = List.hd (rows bottom) in
  (* sticky bottom: thumb sits low; pageup to top: thumb at top *)
  let top = page state (`Page `Up) 80 in
  let top_cells = thumb_cells top ~width:80 ~height:30 in
  assert (top_cells <> []);
  assert (List.hd (rows top_cells) < bottom_top);
  assert (List.hd (rows top_cells) <= 1);
  (* middle: some pageups land between *)
  let mid = page state (`Page `Up) 3 in
  let mid_cells = thumb_cells mid ~width:80 ~height:30 in
  assert (mid_cells <> []);
  assert (List.hd (rows mid_cells) < bottom_top);
  assert (List.hd (rows mid_cells) > List.hd (rows top_cells));
  (* wheel up moves the thumb up from the bottom *)
  let wheeled =
    let rec go state n =
      if n = 0 then state
      else
        go (step state (`Mouse (`Press (`Scroll `Up), (40, 10), []))) (n - 1)
    in
    go state 10
  in
  let wheel_cells = thumb_cells wheeled ~width:80 ~height:30 in
  assert (wheel_cells <> []);
  assert (List.hd (rows wheel_cells) < bottom_top);

  (* --- short content: no scrollbar even when enabled --- *)
  let short = long_state ~width:80 ~height:30 1 in
  assert (thumb_cells short ~width:80 ~height:30 = []);

  (* --- resize: taller viewport, thumb still rendered/tracked --- *)
  let resized = Tui_app.resize_terminal state ~cols:100 ~rows:40 in
  let resized_cells = thumb_cells resized ~width:100 ~height:40 in
  assert (resized_cells <> []);
  let resized_top = page resized (`Page `Up) 80 in
  let resized_top_cells = thumb_cells resized_top ~width:100 ~height:40 in
  assert (resized_top_cells <> []);
  assert (List.hd (rows resized_top_cells) < List.hd (rows resized_cells));

  (* --- sidebar present: track before the sidebar, not under it --- *)
  let wide = (long_state ~width:160 ~height:40 60) in
  let wide_cells = thumb_cells wide ~width:160 ~height:40 in
  assert (wide_cells <> []);
  let wide_x = fst (List.hd wide_cells) in
  assert (wide_x < 120);

  (* --- track press jumps to top, drag moves, release ends --- *)
  let press_y = 1 in
  let jumped =
    step state (`Mouse (`Press `Left, (track_x, press_y), []))
  in
  let jumped_cells = thumb_cells jumped ~width:80 ~height:30 in
  assert (jumped_cells <> []);
  assert (List.hd (rows jumped_cells) <= 1);
  let dragged = step jumped (`Mouse (`Drag, (track_x, 20), [])) in
  let dragged_cells = thumb_cells dragged ~width:80 ~height:30 in
  assert (dragged_cells <> []);
  assert (List.hd (rows dragged_cells) > List.hd (rows jumped_cells));
  let released = step dragged (`Mouse (`Release, (track_x, 20), [])) in
  let after_release = step released (`Mouse (`Drag, (track_x, 0), [])) in
  assert (
    thumb_cells after_release ~width:80 ~height:30
    = thumb_cells released ~width:80 ~height:30);
  print_endline "test_scrollbar ok"
