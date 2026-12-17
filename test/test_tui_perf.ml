open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let long_md =
  let buf = Buffer.create 65536 in
  for i = 1 to 100 do
    Buffer.add_string buf
      (Printf.sprintf
         "## Section %d 功能覆盖\n\n- **CLI**: root TUI、run/mini/acp/api（含流式）`auth/login/mcp/plugin/models` 补全脚本字节级一致，shell 命令分析 (bash+PowerShell)、agents/instructions/skills、compaction、formatter (26 内置)、goal 状态机、worktree/workspace。\n- **Core**: 路径/配置发现、JSONC、Session.Info 全模型、SQLite 持久化（78/78 迁移、33 表 schema）。\n\n```ocaml\nlet render_frame state =\n  let lines = transcript_lines state in\n  List.map highlight lines (* syntax *)\n```\n\n普通段落 with `inline code` and **bold** and [link](https://example.com) text wrapping across the width of the terminal for measurement purposes here.\n\n"
         i)
  done;
  Buffer.contents buf

let () =
  (* width correctness preserved by the fast scan *)
  assert_true "ascii width" (Tui.text_width "hello" = 5);
  assert_true "cjk width" (Tui.text_width "功能覆盖" = 8);
  assert_true "ansi width"
    (Tui.text_width "\027[38;2;255;0;0mred\027[0m" = 3);
  assert_true "combining width" (Tui.text_width "e\204\129" = 1);
  assert_true "zwj width"
    (Tui.text_width
       "\240\159\145\168\226\128\141\240\159\145\169\226\128\141\240\159\145\167"
     = 2);
  (* frame budget: 68KB markdown history, cached after first frame *)
  let session = Session.create_new () in
  Session.add_user session "hi";
  let model =
    { Message.id = "muse-ember-1.1-free"; providerID = "opencode";
      variant = None }
  in
  ignore
    (Session.add_message session
       (Message.assistant_text ~agent:"build" ~model long_md));
  let tui =
    Tui.create ~agent:"build" ~model:"muse-ember-1.1-free"
      ~provider:"opencode" ~directory:"/tmp/proj" session
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  ignore (Tui_app.image_of_state state);
  let t0 = Unix.gettimeofday () in
  let frames = 50 in
  for _ = 1 to frames do
    ignore (Tui_app.image_of_state state)
  done;
  let per_frame =
    (Unix.gettimeofday () -. t0) *. 1000. /. float_of_int frames
  in
  Printf.printf "frame %.2f ms\n%!" per_frame;
  assert_true "frame under 16ms" (per_frame < 16.);
  (* streaming: 500 tokens growing one paragraph, render every
     3rd (30fps throttle at 100 tok/s) must keep up: total render
     time well under the 5s the stream takes *)
  let text = ref "" in
  let chunk = "token 流式输出 **bold** `code` word " in
  let t0 = Unix.gettimeofday () in
  for i = 1 to 500 do
    text := !text ^ chunk;
    if i mod 3 = 0 then
      ignore
        (Tui_message.message_lines ~width:117
           (Message.assistant_text ~agent:"build" ~model !text))
  done;
  let stream_ms = (Unix.gettimeofday () -. t0) *. 1000. in
  Printf.printf "stream renders %.1f ms total\n%!" stream_ms;
  assert_true "stream keeps up" (stream_ms < 2000.);
  (* FPS overlay: off by default, app.debug toggles, label shows *)
  assert_true "fps off default" (not !Tui_app.debug_fps_enabled);
  let lines = Tui_app.render_lines ~width:120 ~height:40 state in
  assert_true "no fps label"
    (not
       (List.exists
          (fun l ->
            let rec has i =
              i + 3 <= String.length l
              && (String.sub l i 3 = "fps" || has (i + 1))
            in
            has 0)
          lines));
  Tui_app.set_frame_stats ~fps:60. ~frame_ms:1.5;
  let state2, _ = Tui_app.dispatch_command state "app.debug" in
  ignore state2;
  assert_true "fps toggled on" !Tui_app.debug_fps_enabled;
  let lines = Tui_app.render_lines ~width:120 ~height:40 state in
  assert_true "fps label top-right"
    (let first = List.hd lines in
     let rec has i =
       i + 3 <= String.length first
       && (String.sub first i 3 = "fps" || has (i + 1))
     in
     has 0);
  Tui_app.toggle_debug_fps ();
  print_endline "test_tui_perf ok"
