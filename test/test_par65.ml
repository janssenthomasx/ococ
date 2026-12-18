open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let join lines = String.concat "\n" lines

let tool id name state =
  Message.Tool
    {
      id;
      name;
      executed = None;
      native = None;
      state;
      time_created = 0L;
      time_ran = None;
      time_completed = Some 1000L;
    }

let completed =
  Message.Completed { input = []; content = []; metadata = None }

let reasoning text =
  Message.Reasoning
    {
      text;
      native = None;
      time_created = Some 0L;
      time_completed = Some 1000L;
    }

let assistant ?finish content =
  Message.assistant ~agent:"build" ?finish
    ~model:{ Message.id = "m1"; providerID = "p1"; variant = None }
    content

let text_part text = Message.Text { text; native = None }

let () =
  (* low (default): a run of thoughts/tools across messages folds
     into one activity summary (activity-summary.ts) *)
  let messages =
    [
      Message.user "hi";
      assistant ~finish:"tool-calls"
        [
          reasoning "**Plan**\n\nbody";
          tool "t1" "read" completed;
          tool "t2" "grep" completed;
        ];
      assistant ~finish:"tool-calls"
        [ tool "t3" "shell" completed; tool "t4" "edit" completed ];
      assistant ~finish:"stop" [ text_part "done" ];
    ]
  in
  let text =
    join (Tui_message.render_messages ~color:false ~width:80 messages)
  in
  assert (contains text "+ 1 command, 1 edit, 1 thought, 1 read, 1 tool");
  assert (not (contains text "Read"));
  assert (contains text "done");
  (* expanded activity shows subgroups + individual tools *)
  let rows =
    Tui_message.group_summary_rows ~color:false ~width:80 messages
  in
  assert (List.length rows = 1);
  let key = fst (List.hd rows) in
  let text =
    join
      (Tui_message.render_messages ~color:false ~width:80
         ~expanded_groups:[ key ] messages)
  in
  assert (contains text "\u{2212} 1 command");
  assert (contains text "+ Thought: Plan");
  assert (contains text "Explored: 1 read, 1 search");
  (* medium: exploration group + reasoning group, other tools
     individual *)
  let text =
    join
      (Tui_message.render_messages ~color:false ~width:80
         ~verbosity:Tui_message.Medium messages)
  in
  assert (contains text "+ Thought: Plan");
  assert (contains text "Explored: 1 read, 1 search");
  assert (not (contains text "1 command, 1 edit"));
  (* grouping none: exploration tools individual at medium *)
  let text =
    join
      (Tui_message.render_messages ~color:false ~width:80
         ~verbosity:Tui_message.Medium
         ~grouping:Tui_message.Grouping_none messages)
  in
  assert (not (contains text "Explored:"));
  (* high: exploration group open by default *)
  let messages =
    [
      assistant ~finish:"tool-calls"
        [ tool "t1" "read" completed; tool "t2" "webfetch" completed ];
      assistant ~finish:"stop" [ text_part "done" ];
    ]
  in
  let text =
    join
      (Tui_message.render_messages ~color:false ~width:80
         ~verbosity:Tui_message.High messages)
  in
  assert (contains text "Explored: 1 read, 1 fetch");
  assert (contains text "Read");
  (* exploring while running: busy label at low, Exploring at
     medium *)
  let running =
    Message.Running { input = []; metadata = []; data = None }
  in
  let messages =
    [
      assistant
        [
          Message.Tool
            {
              id = "t1";
              name = "shell";
              executed = None;
              native = None;
              state = running;
              time_created = 0L;
              time_ran = None;
              time_completed = None;
            };
        ];
    ]
  in
  let text =
    join (Tui_message.render_messages ~color:false ~width:80 messages)
  in
  assert (contains text "Running command\u{2026}");
  (* question stands alone even at low *)
  let messages =
    [
      assistant ~finish:"tool-calls"
        [ tool "t1" "read" completed; tool "t2" "question" completed ];
      assistant ~finish:"stop" [ text_part "done" ];
    ]
  in
  let text =
    join (Tui_message.render_messages ~color:false ~width:80 messages)
  in
  assert (contains text "+ 1 read");
  (* instructions group by distinct files *)
  let synthetic paths =
    Message.Synthetic
      {
        base =
          Message.base
            ~metadata:
              [
                ( "instruction",
                  Message.Object
                    [
                      ( "paths",
                        Message.Array
                          (List.map (fun p -> Message.String p) paths) );
                    ] );
              ]
            ();
        text = "instructions";
        description = Some "Instructions";
      }
  in
  let messages =
    [
      synthetic [ "AGENTS.md"; "docs/x.md" ];
      synthetic [ "AGENTS.md" ];
      assistant ~finish:"stop" [ text_part "done" ];
    ]
  in
  let text =
    join
      (Tui_message.render_messages ~color:false ~width:80
         ~verbosity:Tui_message.Medium messages)
  in
  assert (contains text "Instructions: 2 files");
  let text =
    join (Tui_message.render_messages ~color:false ~width:80 messages)
  in
  assert (contains text "+ 2 instructions");
  (* verbosity/grouping commands cycle + persist *)
  let session = Session.create_new ~title:"t" () in
  Session.add_user session "hi";
  let tui =
    Tui.create ~agent:"build" ~model:"m1" ~provider:"p1"
      ~color_enabled:false session
  in
  let state =
    Tui_app.set_screens
      (Tui_app.create ~width:80 ~height:24 tui)
      Tui_screens.default_data
  in
  let state, action =
    Tui_app.dispatch_command state "session.verbosity.cycle"
  in
  assert (state.screens.session_verbosity = "medium");
  assert (
    match action with
    | Tui_app.Setting_changed ("session.verbosity", _) -> true
    | _ -> false);
  let state, _ = Tui_app.dispatch_command state "session.verbosity.cycle" in
  assert (state.screens.session_verbosity = "high");
  let state, _ = Tui_app.dispatch_command state "session.verbosity.cycle" in
  assert (state.screens.session_verbosity = "low");
  let state, action =
    Tui_app.dispatch_command state "session.toggle.exploration_grouping"
  in
  assert (not state.screens.session_grouping_auto);
  assert (
    match action with
    | Tui_app.Setting_changed ("session.grouping", _) -> true
    | _ -> false);
  print_endline "test_par65 ok"
