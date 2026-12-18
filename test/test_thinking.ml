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

let reasoning text created completed =
  Message.Reasoning
    {
      text;
      native = None;
      time_created = Some created;
      time_completed = completed;
    }

let assistant content =
  Message.assistant ~agent:"build"
    ~model:{ Message.id = "m1"; providerID = "p1"; variant = None }
    content

let () =
  (* default (config session.thinking unset = hide): one collapsed
     line, title from the bold summary head, body hidden *)
  let msg =
    assistant
      [
        reasoning "**Adding numbers**\n\n17 plus 25 is 42." 1000L
          (Some 1470L);
        Message.Text { text = "42"; native = None };
      ]
  in
  let text =
    join
      (Tui_message.message_lines ~color:false ~width:80
         ~verbosity:Tui_message.Medium msg)
  in
  assert (contains text "+ Thought: Adding numbers · 470ms");
  (* default low folds the thought into the activity summary *)
  let text = join (Tui_message.message_lines ~color:false ~width:80 msg) in
  assert (contains text "+ 1 thought");
  assert (not (contains text "17 plus 25"));
  assert (contains text "42");
  (* consecutive reasoning parts group: latest title, steps, summed
     duration (group-view.tsx) *)
  let msg =
    assistant
      [
        reasoning "**First**\n\nbody one" 1000L (Some 2000L);
        reasoning "**Second**\n\nbody two" 2000L (Some 3500L);
        Message.Text { text = "done"; native = None };
      ]
  in
  let text =
    join
      (Tui_message.message_lines ~color:false ~width:80
         ~verbosity:Tui_message.Medium msg)
  in
  assert (contains text "+ Thought: Second · 2 steps · 2.5s");
  assert (not (contains text "body one"));
  (* streaming: spinner with title *)
  let msg =
    assistant [ reasoning "**Working**\n\npartial" 1000L None ]
  in
  let text =
    join
      (Tui_message.message_lines ~color:false ~width:80 ~frame:1
         ~verbosity:Tui_message.Medium msg)
  in
  assert (contains text "Thinking: Working");
  (* low: busy label without title (activity-summary busyLabel) *)
  let text =
    join (Tui_message.message_lines ~color:false ~width:80 ~frame:1 msg)
  in
  assert (contains text "Thinking\u{2026}");
  assert (not (contains text "partial"));
  (* show mode: open block, Thought header, muted body *)
  let msg =
    assistant
      [
        reasoning "**Adding numbers**\n\n17 plus 25 is 42." 1000L
          (Some 1470L);
        Message.Text { text = "42"; native = None };
      ]
  in
  let text =
    join
      (Tui_message.message_lines ~color:false ~width:80
         ~verbosity:Tui_message.Medium ~thinking:Tui_message.Show msg)
  in
  assert (contains text "┃ Thought: 470ms");
  assert (contains text "17 plus 25 is 42.");
  (* empty / redacted-only reasoning renders nothing *)
  let msg = assistant [ reasoning "[REDACTED]" 1000L (Some 1100L) ] in
  let text = join (Tui_message.message_lines ~color:false ~width:80 msg) in
  assert (not (contains text "Thought"));
  (* Responses reasoning summary deltas fold into a reasoning part *)
  let events =
    [
      Turn.Reasoning_start { id = "rs_1:0"; native = None };
      Turn.Reasoning_delta
        { id = "rs_1:0"; text = "**Adding**\n\nbody"; native = None };
      Turn.Reasoning_end { id = "rs_1:0"; text = None; native = None };
      Turn.Text_delta { id = "msg_1"; text = "42"; native = None };
    ]
  in
  let content = Turn.content (Turn.fold events) in
  assert
    (match content with
     | Message.Reasoning { text; _ } :: _ -> text = "**Adding**\n\nbody"
     | _ -> false);
  print_endline "test_thinking ok"
