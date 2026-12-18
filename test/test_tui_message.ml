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

let tool name state =
  Message.Tool
    {
      id = "tool-1";
      name;
      executed = None;
      native = None;
      state;
      time_created = 0L;
      time_ran = None;
      time_completed = None;
    }

let completed input =
  Message.Completed { input; content = []; metadata = None }

let () =
  (* spinner frames verbatim, animations-off fallback *)
  assert (Tui_message.spinner_frames
          = [ "⠋"; "⠙"; "⠹"; "⠸"; "⠼"; "⠴"; "⠦"; "⠧"; "⠇"; "⠏" ]);
  assert (Tui_message.spinner_interval_ms = 80);
  assert (Tui_message.spinner_line ~color:false ~frame:0 "Thinking"
          = "⠋ Thinking");
  assert (Tui_message.spinner_line ~color:false ~frame:10 "Thinking"
          = "⠋ Thinking");
  assert (Tui_message.spinner_line ~color:false ~animations:false "Thinking"
          = "⋯ Thinking");
  assert (Tui_message.spinner_line ~color:false ~animations:false "" = "⋯");
  (* interrupt hint wording *)
  assert (Tui_message.interrupt_hint ~color:false ~armed:false ()
          = "esc interrupt");
  assert (Tui_message.interrupt_hint ~color:false ~armed:true ()
          = "esc again to interrupt");
  (* Locale.duration / titlecase *)
  assert (Tui_message.duration_ms 500 = "500ms");
  assert (Tui_message.duration_ms 1500 = "1.5s");
  assert (Tui_message.duration_ms 65000 = "1m 5s");
  assert (Tui_message.duration_ms 3660000 = "1h 1m");
  assert (Tui_message.titlecase "build" = "Build");
  assert (Tui_message.titlecase "general-purpose" = "General-Purpose");
  (* user message: left border, padding, chips *)
  let user =
    Message.user
      ~files:
        [ Message.Object
            [ ("mime", Message.String "text/plain");
              ("name", Message.String "a.txt") ] ]
      ~skills:[ Message.Object [ ("name", Message.String "review") ] ]
      "hello world"
  in
  let lines = Tui_message.message_lines ~color:false ~width:40 user in
  let text = join lines in
  assert (contains text "┃  hello world");
  assert (contains text " skill  review ");
  assert (contains text " file  a.txt ");
  assert (List.length lines = 5);
  (* empty user renders nothing *)
  assert (Tui_message.message_lines ~color:false ~width:40 (Message.user "  ")
          = []);
  (* assistant text part paddingLeft 3 + markdown conceal *)
  let assistant =
    Message.assistant ~agent:"build" ~finish:"stop"
      ~model:{ Message.id = "m1"; providerID = "p1"; variant = None }
      [ Message.Text
          { text = "# Title\n\nHello **bold** and `code` and [x](https://e.x)";
            native = None } ]
  in
  let text =
    join (Tui_message.message_lines ~color:false ~width:80 assistant)
  in
  assert (contains text "   Title");
  assert (contains text "   Hello bold and code and x (https://e.x)");
  assert (contains text "   Build · p1/m1");
  assert (not (contains text "**"));
  (* source markdown keeps markers *)
  let text =
    join
      (Tui_message.message_lines ~color:false ~width:80
         ~markdown:Tui_message.Source assistant)
  in
  assert (contains text "# Title");
  assert (contains text "**bold**");
  (* markdown blocks *)
  let md =
    join
      (Tui_message.markdown_lines ~color:false ~width:40
         "- one\n- two\n1. first\n> quoted\n---\n```\nlet x = 1\n```")
  in
  assert (contains md "- one");
  assert (contains md "1. first");
  assert (contains md "│ quoted");
  assert (contains md "───");
  assert (contains md "let x = 1");
  assert (not (contains md "```"));
  (* reasoning: done header, duration, redacted stripped, body border *)
  let reasoning =
    Message.Reasoning
      {
        text = "**Plan**\n\n[REDACTED] thinking body";
        native = None;
        time_created = Some 1000L;
        time_completed = Some 2500L;
      }
  in
  let text =
    join (Tui_message.reasoning_part_lines ~color:false ~width:60 reasoning)
  in
  assert (contains text "┃ Thought");
  assert (contains text "thinking body");
  assert (not (contains text "REDACTED"));
  (* hide mode collapsed: + Thought: title · duration *)
  let text =
    join
      (Tui_message.reasoning_part_lines ~color:false ~width:60
         ~thinking:Tui_message.Hide reasoning)
  in
  assert (contains text "+ Thought: Plan · 1.5s");
  assert (not (contains text "thinking body"));
  (* running reasoning spinner *)
  let running =
    Message.Reasoning
      {
        text = "**Plan**\n\nbody";
        native = None;
        time_created = Some 1000L;
        time_completed = None;
      }
  in
  let text =
    join
      (Tui_message.reasoning_part_lines ~color:false ~width:60
         ~thinking:Tui_message.Hide ~frame:1 running)
  in
  assert (contains text "⠙ Thinking: Plan");
  (* tool rows: icons, labels, pending *)
  let read =
    tool "read"
      (completed
         [ ("path", Message.String "src/main.ml");
           ("offset", Message.Int 3);
           ("limit", Message.Int 10) ])
  in
  let text =
    join (Tui_message.tool_part_lines ~color:false ~width:80 read)
  in
  assert (contains text "   → Read src/main.ml:3-12");
  let glob =
    tool "glob"
      (Message.Completed
         {
           input = [ ("pattern", Message.String "**/*.ml") ];
           content = [];
           metadata = Some [ ("count", Message.Int 1) ];
         })
  in
  assert
    (contains
       (join (Tui_message.tool_part_lines ~color:false ~width:80 glob))
       "✱ Glob \"**/*.ml\" (1 match)");
  let pending_read = tool "read" (Message.Streaming { input = "{" }) in
  assert
    (contains
       (join (Tui_message.tool_part_lines ~color:false ~width:80 pending_read))
       "⠋ Reading file…");
  (* generic tool summary + error *)
  let generic =
    tool "custom"
      (Message.Error
         {
           input = [ ("path", Message.String "x") ];
           error =
             {
               Message.type_ = "tool";
               message = "boom";
               status = None;
               retryAfterMs = None;
             };
           content = None;
           metadata = None;
         })
  in
  let text =
    join
      (Tui_message.tool_part_lines ~color:false ~width:80
         ~error_expanded:true generic)
  in
  assert (contains text "✗ custom [path=x]");
  assert (contains text "     boom");
  (* shell block *)
  let shell =
    tool "bash"
      (Message.Completed
         {
           input = [ ("command", Message.String "ls -la") ];
           content = [ Message.ToolText { text = "file.txt" } ];
           metadata = None;
         })
  in
  let text =
    join (Tui_message.tool_part_lines ~color:false ~width:60 shell)
  in
  assert (contains text "┃  $ ls -la");
  assert (contains text "file.txt");
  (* write block *)
  let write =
    tool "write"
      (completed
         [ ("path", Message.String "a.txt");
           ("content", Message.String "one\ntwo") ])
  in
  let text =
    join (Tui_message.tool_part_lines ~color:false ~width:60 write)
  in
  assert (contains text "# Wrote a.txt");
  assert (contains text "  1 one");
  (* diff unified + split *)
  let patch =
    "@@ -1,3 +1,3 @@\n context\n-old line\n+new line\n tail"
  in
  let text =
    join (Tui_message.diff_lines ~color:false ~width:60 patch)
  in
  (* patch-diff.tsx: first hunk header row is not rendered *)
  assert (not (contains text "@@ -1,3 +1,3 @@"));
  assert (contains text "-old line");
  assert (contains text "+new line");
  assert (contains text " context");
  let split =
    join
      (Tui_message.diff_lines ~color:false ~width:140
         ~view:Tui_message.Split patch)
  in
  assert (contains split "-old line");
  assert (contains split "+new line");
  (* auto split only above 120 *)
  let auto_narrow =
    Tui_message.diff_lines ~color:false ~width:120 patch
  in
  assert (List.length auto_narrow = 4);
  (* edit tool with metadata diff *)
  let edit =
    tool "edit"
      (Message.Completed
         {
           input = [ ("path", Message.String "a.txt") ];
           content = [];
           metadata =
             Some
               [ ( "files",
                   Message.Array
                     [ Message.Object
                         [ ("relativePath", Message.String "a.txt");
                           ("patch", Message.String patch) ] ] ) ];
         })
  in
  let text =
    join (Tui_message.tool_part_lines ~color:false ~width:60 edit)
  in
  assert (contains text "← Edit a.txt");
  assert (contains text "+new line");
  (* assistant footer: interrupted + error *)
  let interrupted =
    Message.assistant ~agent:"build"
      ~model:{ Message.id = "m1"; providerID = "p1"; variant = None }
      ~error:
        {
          Message.type_ = "aborted";
          message = "Step interrupted";
          status = None;
          retryAfterMs = None;
        }
      []
  in
  let text =
    join (Tui_message.message_lines ~color:false ~width:80 interrupted)
  in
  assert (contains text "Build · p1/m1 · interrupted");
  assert (not (contains text "Error:"));
  let failed =
    Message.assistant ~agent:"build"
      ~model:{ Message.id = "m1"; providerID = "p1"; variant = None }
      ~error:
        {
          Message.type_ = "provider";
          message = "nope";
          status = None;
          retryAfterMs = None;
        }
      []
  in
  let text =
    join (Tui_message.message_lines ~color:false ~width:80 failed)
  in
  assert (contains text "Error: nope");
  (* switch / notice / idle *)
  let switched =
    Message.AgentSelected
      { base = Message.base (); agent = "plan"; previous = Some "build" }
  in
  assert
    (contains
       (join (Tui_message.message_lines ~color:false ~width:80 switched))
       "Switched agent from Build to Plan");
  let notice = Message.system ~description:"Instructions updated" "x" in
  assert
    (contains
       (join (Tui_message.message_lines ~color:false ~width:80 notice))
       "◈ Instructions updated");
  (* color on emits ANSI, color off does not *)
  let colored =
    join (Tui_message.message_lines ~color:true ~width:40 user)
  in
  assert (contains colored "\027[");
  print_endline "test_tui_message ok"
