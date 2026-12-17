open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let model =
  { Message.id = "muse-ember-1.1-free"; providerID = "opencode";
    variant = None }

(* Long session: [n] completed assistant messages with markdown,
   measure steady-state frame time (image_of_state, the exact
   per-tick cost) after warmup. *)
let frame_ms n =
  let session = Session.create_new () in
  for i = 1 to n do
    ignore
      (Session.add_message session
         (Message.assistant_text ~agent:"build" ~model
            (Printf.sprintf
               "## Reply %d 功能覆盖\n\n- **CLI**: root TUI run/mini/acp \
                流式输出 `auth/login/mcp` 补全，shell 命令分析与 \
                compaction、formatter、goal 状态机、worktree。\n\
                - **Core**: 路径/配置发现、JSONC、Session.Info、\
                SQLite 持久化与迁移。\n\n普通段落 with `inline code` \
                and **bold** text wrapping across the terminal width \
                for measurement purposes here in this reply.\n"
               i)))
  done;
  let tui =
    Tui.create ~agent:"build" ~model:"muse-ember-1.1-free"
      ~provider:"opencode" ~directory:"/tmp/proj" session
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  (* warmup: first frames populate caches *)
  for _ = 1 to 3 do
    ignore (Tui_app.image_of_state state)
  done;
  Gc.full_major ();
  let heap_before = (Gc.stat ()).Gc.heap_words in
  (* min of batches: steady-state frame cost, resistant to
     parallel-load scheduling noise in full-suite runs *)
  let batch () =
    let frames = 10 in
    let t0 = Unix.gettimeofday () in
    for _ = 1 to frames do
      ignore (Tui_app.image_of_state state)
    done;
    (Unix.gettimeofday () -. t0) *. 1000. /. float_of_int frames
  in
  let per_frame = min (batch ()) (min (batch ()) (batch ())) in
  let heap_after = (Gc.stat ()).Gc.heap_words in
  Printf.printf
    "messages=%d frame=%.2f ms heap_delta=%d words\n%!" n per_frame
    (heap_after - heap_before);
  per_frame

let () =
  let f100 = frame_ms 100 in
  let f1000 = frame_ms 1000 in
  let f5000 = frame_ms 5000 in
  (* steady state must stay inside the 80ms ticker / 60fps budget
     and not cliff as history grows past cache bounds *)
  assert_true "100 msgs frame < 16ms" (f100 < 16.);
  assert_true "1000 msgs frame < 16ms" (f1000 < 16.);
  assert_true "5000 msgs frame < 16ms" (f5000 < 16.);
  (* windowed rendering must equal slicing the full transcript *)
  let msgs =
    List.init 50 (fun i ->
        Message.assistant_text ~agent:"build" ~model
          (Printf.sprintf "reply %d\nsecond line %d" i i))
  in
  let full = Tui_message.render_messages ~width:80 msgs in
  List.iter
    (fun offset ->
      let total, used, window =
        Tui_message.render_messages_window ~width:80 ~height:17
          ~offset msgs
      in
      assert_true "window total" (total = List.length full);
      let expected =
        full
        |> List.filteri (fun i _ -> i >= used && i < used + 17)
      in
      assert_true "window equals slice" (window = expected))
    [ None; Some 0; Some 1; Some 37; Some 100000 ];
  print_endline "test_fps2 ok"
