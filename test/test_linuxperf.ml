open Ocaml_opencode_lib

(* Linux perf audit: phase timings for the frame path at real
   terminal sizes. Prints ms/frame and output bytes; assertions
   are generous budgets so parallel-suite load does not flake. *)

let model =
  { Message.id = "muse-ember-1.1-free"; providerID = "opencode";
    variant = None }

let bench name n f =
  (* warmup + min of 3 batches *)
  ignore (f ());
  let batch () =
    let t0 = Unix.gettimeofday () in
    for _ = 1 to n do
      ignore (f ())
    done;
    (Unix.gettimeofday () -. t0) *. 1000. /. float_of_int n
  in
  let ms = min (batch ()) (min (batch ()) (batch ())) in
  Printf.printf "%s %.2f ms\n%!" name ms;
  ms

let state_with ~width ~height n =
  let session = Session.create_new () in
  for i = 1 to n do
    Session.add_user session (Printf.sprintf "question %d 功能" i);
    ignore
      (Session.add_message session
         (Message.assistant_text ~agent:"build" ~model
            (Printf.sprintf
               "## Reply %d\n\n- **CLI**: root TUI 流式输出 `auth/login` \
                补全与 compaction、formatter、goal。\n\n普通段落 with \
                `inline code` and **bold** wrapping across the width \
                for measurement purposes in this reply.\n"
               i)))
  done;
  let tui =
    Tui.create ~agent:"build" ~model:"muse-ember-1.1-free"
      ~provider:"opencode" ~directory:"/tmp/proj" session
  in
  Tui_app.create ~width ~height tui

let () =
  List.iter
    (fun (width, height) ->
      let state = state_with ~width ~height 100 in
      let tag = Printf.sprintf "%dx%d" width height in
      ignore
        (bench (tag ^ " render_lines") 20 (fun () ->
             Tui_app.render_lines ~width ~height state));
      ignore
        (bench (tag ^ " image_of_state") 20 (fun () ->
             Tui_app.image_of_state state));
      let diff = Tui_notty.create_frame_diff () in
      let image = Tui_app.image_of_state state in
      let full =
        Tui_notty.diff_frame_output diff ~width ~height image
          ~cursor:None
      in
      Printf.printf "%s full_frame_bytes %d\n%!" tag
        (String.length full);
      ignore
        (bench (tag ^ " diff_frame_same") 20 (fun () ->
             Tui_notty.diff_frame_output diff ~width ~height image
               ~cursor:None));
      (* one typed char: step + image + diff output bytes *)
      let state2, _ =
        Tui_app.step_term_event state (`Key (`ASCII 'x', []))
      in
      let image2 = Tui_app.image_of_state state2 in
      let out =
        Tui_notty.diff_frame_output diff ~width ~height image2
          ~cursor:None
      in
      Printf.printf "%s one_key_bytes %d\n%!" tag (String.length out);
      (* span diff: one typed char must not repaint the row *)
      assert (String.length out < 160);
      ignore
        (bench (tag ^ " key_frame") 20 (fun () ->
             let s, _ =
               Tui_app.step_term_event state (`Key (`ASCII 'x', []))
             in
             Tui_notty.diff_frame_output diff ~width ~height
               (Tui_app.image_of_state s) ~cursor:None)))
    [ (120, 40); (160, 40); (220, 60) ];
  (* long transcript *)
  let state = state_with ~width:160 ~height:40 1000 in
  ignore (Tui_app.image_of_state state);
  let ms =
    bench "1000msg image_of_state" 10 (fun () ->
        Tui_app.image_of_state state)
  in
  assert (ms < 50.);
  (* dialog open: models dialog over the transcript *)
  let state, _ = Tui_app.dispatch_command state "model.list" in
  ignore (Tui_app.image_of_state state);
  let ms =
    bench "dialog image_of_state" 10 (fun () ->
        Tui_app.image_of_state state)
  in
  assert (ms < 50.);
  let diff = Tui_notty.create_frame_diff () in
  let out =
    Tui_notty.diff_frame_output diff ~width:160 ~height:40
      (Tui_app.image_of_state state) ~cursor:None
  in
  Printf.printf "dialog full_frame_bytes %d\n%!" (String.length out);
  print_endline "test_linuxperf ok"
