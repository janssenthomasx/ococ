open Ocaml_opencode_lib

let model =
  { Message.id = "test-model"; providerID = "test"; variant = None }

let make_state pairs =
  let session = Session.create_new ~title:"Fpsfix" () in
  for i = 1 to pairs do
    Session.add_user session (Printf.sprintf "question %d" i);
    ignore
      (Session.add_message session
         (Message.assistant_text ~agent:"build" ~model
            (Printf.sprintf
               "## Reply %d\n\n- **CLI**: streaming `code` and **bold** \
                text wrapping across the terminal width for measurement \
                purposes in this reply here.\n\n普通段落 with inline code \
                and more wrapping text to fill several terminal rows.\n"
               i)))
  done;
  let tui =
    Tui.create ~model:"test-model" ~provider:"test"
      ~directory:"/tmp/proj" session
  in
  Tui_app.create ~width:160 ~height:50 tui

let pct sorted p =
  let n = Array.length sorted in
  sorted.(min (n - 1) (int_of_float (p *. float_of_int n)))

let report name times =
  let sorted = Array.of_list times in
  Array.sort compare sorted;
  let avg =
    List.fold_left ( +. ) 0. times /. float_of_int (List.length times)
  in
  Printf.printf
    "%s avg=%.2fms p50=%.2f p95=%.2f max=%.2f fps=%.1f\n%!" name avg
    (pct sorted 0.5) (pct sorted 0.95) (pct sorted 1.0) (1000. /. avg);
  avg

let () =
  (* idle steady frame *)
  let state = make_state 200 in
  for _ = 1 to 3 do
    ignore (Tui_app.image_of_state state)
  done;
  let idle =
    List.init 60 (fun _ ->
        let t0 = Unix.gettimeofday () in
        ignore (Tui_app.image_of_state state);
        (Unix.gettimeofday () -. t0) *. 1000.)
  in
  let idle_avg = report "idle   " idle in
  (* streaming: live assistant text grows ~1 token per frame *)
  let state = make_state 200 in
  let live =
    Tui_live.begin_turn state.Tui_app.live "go"
  in
  let state = { state with Tui_app.live } in
  let chunk =
    " streaming token with **bold** and `code` plus 普通中文文本 wrapping"
  in
  let diff = Tui_notty.create_frame_diff () in
  let times = ref [] in
  let state = ref state in
  for i = 1 to 300 do
    let live =
      Tui_live.on_turn_event !state.Tui_app.live
        (Turn.Text_delta
           { id = "t1"; text = chunk; native = None })
    in
    (* paragraph break every ~8 tokens like real markdown *)
    let live =
      if i mod 8 = 0 then
        Tui_live.on_turn_event live
          (Turn.Text_delta { id = "t1"; text = "\n\n"; native = None })
      else live
    in
    state := { !state with Tui_app.live };
    let t0 = Unix.gettimeofday () in
    let image = Tui_app.image_of_state !state in
    let out =
      Tui_notty.diff_frame_output diff ~width:160 ~height:50 image
        ~cursor:(Tui_app.cursor_of_state !state)
    in
    ignore (String.length out);
    times := ((Unix.gettimeofday () -. t0) *. 1000.) :: !times
  done;
  let stream_avg = report "stream " (List.rev !times) in
  (* last 100 frames: live message is long *)
  let tail = List.filteri (fun i _ -> i >= 200) (List.rev !times) in
  let tail_avg = report "stream-tail" tail in
  (* breakdown on final streaming state *)
  let bench name f =
    let t0 = Unix.gettimeofday () in
    for _ = 1 to 100 do ignore (f ()) done;
    Printf.printf "%s %.2fms\n%!" name
      ((Unix.gettimeofday () -. t0) *. 10.)
  in
  bench "render_lines" (fun () ->
      Tui_app.render_lines ~width:160 ~height:50 !state);
  bench "image_of_state" (fun () -> Tui_app.image_of_state !state);
  bench "transcript_total" (fun () ->
      Tui_live.transcript_total ~width:156 ~height:50 !state.Tui_app.live);
  bench "body_window" (fun () ->
      Tui_live.transcript_body_window ~width:156 ~height:40 ~offset:None
        !state.Tui_app.live);
  bench "cursor" (fun () -> Tui_app.cursor_of_state !state);
  assert (idle_avg < 16.);
  assert (stream_avg < 16.);
  assert (tail_avg < 16.);
  print_endline "test_fpsfix ok"
