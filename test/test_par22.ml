open Ocaml_opencode_lib

let contains text needle =
  let n = String.length text and m = String.length needle in
  let rec go i = i + m <= n && (String.sub text i m = needle || go (i + 1)) in
  m = 0 || go 0

let join lines = String.concat "\n" lines
let trim = String.trim

let () =
  (* diff wrap: default word wraps long lines, continuation has
     blank gutter/sign and keeps the tail; none truncates *)
  let long =
    "alpha beta gamma delta epsilon zeta eta theta iota kappa lambda"
  in
  let patch = "@@ -1,1 +1,1 @@\n-old " ^ long ^ "\n+new " ^ long in
  let lines = Tui_message.diff_lines ~color:false ~width:40 patch in
  let text = join lines in
  assert (contains text "lambda");
  assert (List.length lines > 3);
  List.iter (fun line -> assert (Tui.text_width line <= 40)) lines;
  (* continuation rows: no +/- sign, no line number *)
  let cont =
    List.filter
      (fun line ->
        contains line "epsilon" || contains line "theta")
      lines
  in
  assert (cont <> []);
  List.iter
    (fun line ->
      let t = trim line in
      assert (t = "" || (t.[0] <> '+' && t.[0] <> '-')))
    cont;
  let lines =
    Tui_message.diff_lines ~color:false ~wrap:Tui_message.Wrap_none
      ~width:40 patch
  in
  assert (List.length lines = 3);
  assert (not (contains (join lines) "lambda"));
  (* over-long word hard-breaks; indentation preserved *)
  let patch =
    "@@ -1,1 +1,1 @@\n+    " ^ String.make 70 'x' ^ " end"
  in
  let lines = Tui_message.diff_lines ~color:false ~width:40 patch in
  let text = join lines in
  assert (contains text "end");
  assert (contains text "    xxxx");
  (* split: each cell wraps, pair height is the taller cell *)
  let patch = "@@ -1,1 +1,1 @@\n-short\n+new " ^ long in
  let lines =
    Tui_message.diff_lines ~color:false ~view:Tui_message.Split
      ~width:80 patch
  in
  assert (contains (join lines) "lambda");
  assert (List.length lines > 2);
  List.iter (fun line -> assert (Tui.text_width line <= 80)) lines;
  let lines =
    Tui_message.diff_lines ~color:false ~view:Tui_message.Split
      ~wrap:Tui_message.Wrap_none ~width:80 patch
  in
  assert (List.length lines = 2);
  (* session.copy transcript: formatSessionTranscript shape *)
  let session =
    Session.create ~title:"My Title" ~time_created:1700000000000L
      ~time_updated:1700000060000L "ses_par22"
  in
  let model : Message.model_ref =
    { id = "m"; providerID = "p"; variant = None }
  in
  let messages =
    [
      Message.user "hello there";
      Message.shell ~shellID:"sh1" ~command:"ls -la" ~status:"exited"
        ~output:
          {
            Message.output = "file.txt";
            cursor = 8;
            size = 8;
            truncated = false;
          }
        ();
      Message.assistant ~agent:"build" ~model
        [
          Message.Reasoning
            {
              text = "thinking hard";
              native = None;
              time_created = None;
              time_completed = None;
            };
          Message.Text { text = "answer text"; native = None };
          Message.Tool
            {
              id = "call1";
              name = "read";
              executed = None;
              native = None;
              state =
                Message.Completed
                  {
                    input = [ ("path", Message.String "a.txt") ];
                    content =
                      [
                        Message.ToolText { text = "file body" };
                        Message.ToolFile
                          {
                            uri = "file:///a.png";
                            mime = "image/png";
                            name = Some "a.png";
                          };
                      ];
                    metadata = None;
                  };
              time_created = 1700000000000L;
              time_ran = None;
              time_completed = None;
            };
          Message.Tool
            {
              id = "call2";
              name = "shell";
              executed = None;
              native = None;
              state =
                Message.Error
                  {
                    input = [ ("command", Message.String "false") ];
                    error =
                      {
                        Message.type_ = "tool.execution";
                        message = "exit 1";
                        status = None;
                        retryAfterMs = None;
                      };
                    content = None;
                    metadata = None;
                  };
              time_created = 1700000000000L;
              time_ran = None;
              time_completed = None;
            };
        ];
      Message.system "secret system";
      Message.synthetic "synthetic note";
    ]
  in
  let text =
    Session_cmd.format_session_transcript ~thinking:true ~tools:true
      session messages
  in
  assert (contains text "# My Title\n");
  assert (contains text "**Session ID:** ses_par22\n");
  assert (contains text "**Created:** ");
  assert (contains text "**Updated:** ");
  assert (contains text "\n---\n\n## User\n\nhello there\n\n---\n");
  assert (contains text "## Shell\n\n```\n$ ls -la\nfile.txt\n```");
  assert (contains text "## Assistant\n\n_Thinking:_\n\nthinking hard");
  assert (contains text "answer text");
  assert
    (contains text
       "**Tool: read**\n\n**Input:**\n```json\n{\n  \"path\": \"a.txt\"\n}\n```\n\nfile body\na.png");
  assert (contains text "**Tool: shell**");
  assert (contains text "exit 1");
  assert (not (contains text "secret system"));
  assert (not (contains text "synthetic note"));
  assert (text.[String.length text - 1] = '\n');
  (* thinking/tools off (export options) *)
  let text =
    Session_cmd.format_session_transcript ~thinking:false ~tools:false
      session messages
  in
  assert (not (contains text "thinking hard"));
  assert (not (contains text "**Tool:"));
  assert (contains text "answer text");
  (* title fallback *)
  let session =
    Session.create ~time_created:1700000000000L
      ~time_updated:1700000000000L "ses_notitle"
  in
  let text = Session_cmd.format_session_transcript session [] in
  assert (contains text "# New session - 2023-11-14T");
  (* subagent permission: ask reaches the surface, Always saves,
     reject/deny block, allow/saved pass without asking *)
  let request : Tool_task.permission_request =
    { action = "subagent"; resources = [ "explore" ]; save = Some [ "explore" ] }
  in
  let policy effect =
    Permission.from_rules
      [ [ { Permission.action = "subagent"; resource = "*"; effect } ] ]
  in
  let asked = ref 0 in
  let saved = ref [] in
  let persisted = ref [] in
  let authorize effect reply =
    Cli.authorize_subagent ~policy:(policy effect) ~session_id:"ses_par22"
      ~ask:(fun req ->
        incr asked;
        assert (req.Permission.action = "subagent");
        assert (req.resources = [ "explore" ]);
        assert (req.save = Some [ "explore" ]);
        (reply, None))
      ~saved
      ~on_save:(fun a r -> persisted := (a, r) :: !persisted)
      request
  in
  assert (authorize Permission.Allow Permission.Reject);
  assert (!asked = 0);
  (match authorize Permission.Deny Permission.Once with
   | _ -> assert false
   | exception Tool_loop.Blocked_call _ -> ());
  assert (!asked = 0);
  assert (authorize Permission.Ask Permission.Once);
  assert (!asked = 1);
  assert (!saved = []);
  (match authorize Permission.Ask Permission.Reject with
   | _ -> assert false
   | exception Tool_loop.Declined_call -> ());
  assert (!asked = 2);
  assert (authorize Permission.Ask Permission.Always);
  assert (!asked = 3);
  assert (!saved = [ ("subagent", "explore") ]);
  assert (!persisted = [ ("subagent", "explore") ]);
  (* saved approval settles later asks without prompting *)
  assert (authorize Permission.Ask Permission.Reject);
  assert (!asked = 3);
  print_endline "test_par22 ok"
