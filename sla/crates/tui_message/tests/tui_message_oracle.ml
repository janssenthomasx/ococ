(* Differential oracle for tui_message: runs the real
   lib/tui_message.ml (with Message.now_ms pinned by the runner's
   sed patch and Tui/Tui_screens verbatim stubs) and prints
   escaped results, one CASE block per case. *)

let esc s =
  let b = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string b "\\\\"
      else if code = 27 then Buffer.add_string b "\\e"
      else if code = 10 then Buffer.add_string b "\\n"
      else if code = 9 then Buffer.add_string b "\\t"
      else if code = 13 then Buffer.add_string b "\\r"
      else if code >= 32 && code < 127 then Buffer.add_char b c
      else Buffer.add_string b (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents b

let case name f =
  Printf.printf "CASE %s\n" name;
  (try f ()
   with Invalid_argument _ | Failure _ -> Printf.printf "raised\n");
  flush stdout

let out_str s = Printf.printf "|%s\n" (esc s)

let out_lines lines =
  Printf.printf "n=%d\n" (List.length lines);
  List.iter out_str lines

let out_chunks chunks =
  Printf.printf "n=%d\n" (List.length chunks);
  List.iter
    (fun lines ->
      Printf.printf "chunk %d\n" (List.length lines);
      List.iter out_str lines)
    chunks

let theme = Tui_theme.default
let theme_light = Tui_theme.opencode Tui_theme.Light

open Message

let base id tc = { id; metadata = None; time_created = tc }

let mk_user id tc text =
  User { base = base id tc; text; files = None; agents = None; skills = None }

let tokens inp outp rea cr cw =
  { input = inp; output = outp; reasoning = rea; cache_read = cr;
    cache_write = cw }

type afields = {
  a_agent : string;
  a_model : model_ref;
  a_credential : string option;
  a_content : assistant_content list;
  a_snapshot : assistant_snapshot option;
  a_finish : string option;
  a_raw : string option;
  a_native : (string * json) list option;
  a_cost : float option;
  a_tokens : tokens option;
  a_error : error option;
  a_retry : assistant_retry option;
  a_tft : int64 option;
  a_streamed : int64 option;
  a_completed : int64 option;
}

let af_default content =
  { a_agent = "build";
    a_model = { id = "gpt-x"; providerID = "openai"; variant = None };
    a_credential = None; a_content = content; a_snapshot = None;
    a_finish = None; a_raw = None; a_native = None; a_cost = None;
    a_tokens = None; a_error = None; a_retry = None; a_tft = None;
    a_streamed = None; a_completed = None }

let mk_assistant_of id tc a =
  Assistant
    { base = base id tc; agent = a.a_agent; model = a.a_model;
      credentialID = a.a_credential; content = a.a_content;
      snapshot = a.a_snapshot; finish = a.a_finish; rawFinish = a.a_raw;
      native = a.a_native; cost = a.a_cost; tokens = a.a_tokens;
      error = a.a_error; retry = a.a_retry; time_first_token = a.a_tft;
      time_streamed = a.a_streamed; time_completed = a.a_completed }

let mk_assistant id tc content = mk_assistant_of id tc (af_default content)

let with_assistant m f =
  match m with
  | Assistant
      { base; agent; model; credentialID; content; snapshot; finish;
        rawFinish; native; cost; tokens; error; retry; time_first_token;
        time_streamed; time_completed } ->
      let a =
        f
          { a_agent = agent; a_model = model; a_credential = credentialID;
            a_content = content; a_snapshot = snapshot; a_finish = finish;
            a_raw = rawFinish; a_native = native; a_cost = cost;
            a_tokens = tokens; a_error = error; a_retry = retry;
            a_tft = time_first_token; a_streamed = time_streamed;
            a_completed = time_completed }
      in
      Assistant
        { base; agent = a.a_agent; model = a.a_model;
          credentialID = a.a_credential; content = a.a_content;
          snapshot = a.a_snapshot; finish = a.a_finish; rawFinish = a.a_raw;
          native = a.a_native; cost = a.a_cost; tokens = a.a_tokens;
          error = a.a_error; retry = a.a_retry; time_first_token = a.a_tft;
          time_streamed = a.a_streamed; time_completed = a.a_completed }
  | _ -> m

let text_part text = Text { text; native = None }

let reasoning_part text created completed =
  Reasoning
    { text; native = None; time_created = created; time_completed = completed }

let tool_part id name state created completed =
  Tool
    { id; name; executed = None; native = None; state;
      time_created = created; time_ran = None; time_completed = completed }

let completed_state input content metadata =
  Completed { input; content; metadata }

let running_state input metadata =
  Running { input; metadata; data = None }

let error_state input error content metadata =
  Error { input; error; content; metadata }

let err type_ message = { type_; message; status = None; retryAfterMs = None }

let fields pairs = pairs

let flat ?(width = 80) ?(color = true) ?(thinking = Tui_message.Hide)
    ?(tps = true) ?(expanded_reasoning = false) ?(expanded_groups = [])
    ?(markdown = Tui_message.Rendered) ?(animations = true) ?(frame = 0)
    ?(agent_index = 0) ?model_name ?duration ?tokens_per_second ?copy_icon
    ?diff_view ?diff_wrap ?(pending = false) ?(theme = theme) m =
  Tui_message.message_lines_flat ~color ~theme ~thinking ~tps
    ~expanded_reasoning ~expanded_groups ~markdown ~animations ~frame
    ~agent_index ?model_name ?duration ?tokens_per_second ?copy_icon
    ?diff_view ?diff_wrap ~pending ~width m

let () =
  case "spinner" (fun () ->
      List.iter
        (fun f -> out_str (Tui_message.spinner_frame f))
        [ 0; 1; 2; 3; 9; 10; 11; 25; -1; 1000003 ]);
  case "knight_rider" (fun () ->
      List.iter
        (fun f ->
          let p, fw, hold, hp, ht, mp, mt = Tui_message.knight_rider_state f in
          Printf.printf "|%d %d %b %b %d %d %d %d\n" f p fw hold hp ht mp mt;
          out_str (Tui_message.knight_rider_line ~frame:f ()))
        [ 0; 1; 7; 8; 16; 17; 23; 24; 30; 53; 54; 100; -5 ];
      out_str (Tui_message.knight_rider_line ~color:false ~frame:10 ());
      out_str (Tui_message.knight_rider_line ~animations:false ~frame:10 ()));
  case "interrupt_hint" (fun () ->
      out_str (Tui_message.interrupt_hint ~armed:true ());
      out_str (Tui_message.interrupt_hint ~armed:false ());
      out_str (Tui_message.interrupt_hint ~color:false ~armed:true ()));
  case "duration_ms" (fun () ->
      List.iter
        (fun d -> Printf.printf "|%d %s\n" d (Tui_message.duration_ms d))
        [ 0; 1; 999; 1000; 1500; 59999; 60000; 61000; 3599999; 3600000;
          3661000; 86400000; 90061000; -5; 123456789; 45000; 250 ]);
  case "verbosity" (fun () ->
      List.iter
        (fun s ->
          Printf.printf "|%s %s\n" s
            (Tui_message.string_of_verbosity (Tui_message.verbosity_of_string s)))
        [ "low"; "medium"; "high"; "x"; "" ]);
  case "wrap" (fun () ->
      let texts =
        [ "hello world this is a wrap test";
          "supercalifragilisticexpialidocious and more";
          "a  b   c    d";
          "one\ntwo three\nfour";
          "\228\189\160\229\165\189\228\184\150\231\149\140 hello \228\184\150\231\149\140";
          "x"; ""; "  lead trail  " ]
      in
      List.iter
        (fun w -> List.iter (fun t -> out_lines (Tui_message.wrap w t)) texts)
        [ 10; 20; 40; 3 ];
      List.iter
        (fun t -> out_lines (Tui_message.wrap 1 t))
        [ "ab cd"; "x"; "hello" ]);
  case "wrap_styled" (fun () ->
      let texts =
        [ "\027[31mred text here\027[0m plain";
          "\027[1mbold\027[0m and \027[38;5;196mcolor256\027[0m end";
          "no styles at all in this one";
          "\027[38;2;10;20;30mrgb\027[0m x" ]
      in
      List.iter
        (fun w ->
          List.iter (fun t -> out_lines (Tui_message.wrap_styled w t)) texts)
        [ 10; 20; 5 ]);
  case "inline" (fun () ->
      let texts =
        [ "plain text only"; "**bold** and *italic* and ***both*** end";
          "`code span` after"; "[link text](https://example.com/a)";
          "![img alt](http://x/y.png) after"; "see https://example.com/path?q=1 now";
          "mail me at bob@example.com please"; "&amp; &lt;tag&gt; &quot;q&quot; &#39;";
          "<https://auto.example/x>"; "<b>html</b> text"; "\\*escaped\\* stars";
          "[ref link][r1] and [shortcut]"; "~~strike~~ text"; "__under__ _em_";
          "a***"; "***"; "**unclosed"; "`unclosed"; "[bad](no close";
          "snake_case_name stays"; "5 * 3 * 2 math"; "a_b_c_d";
          "<div class=\"x\">inner</div>"; "http://bare.example.com/a,b." ]
      in
      List.iter
        (fun mode ->
          List.iter
            (fun t ->
              out_str
                (Tui_message.inline_markdown ~theme ~color:true ~mode
                   ~base_fg:theme.Tui_theme.markdown.text t))
            texts)
        [ Tui_message.Rendered; Tui_message.Source ];
      List.iter
        (fun t ->
          out_str
            (Tui_message.inline_markdown ~theme ~color:false
               ~mode:Tui_message.Rendered
               ~base_fg:theme.Tui_theme.markdown.text t))
        texts);
  case "syntax" (fun () ->
      let cases =
        [ (Some "ocaml", "let x = 42 in (* comment *) x + 1");
          (Some "ocaml", "module M = struct let f s = \"hi\\n\" end");
          (Some "python", "def f(x): return x * 2  # TODO fix");
          (Some "javascript", "const s = `tpl ${name} end`; // note");
          (Some "typescript", "interface A { x: number }");
          (Some "rust", "fn main() { let v: Vec<i32> = vec![1, 2]; }");
          (Some "go", "func main() { fmt.Println(\"hi\") }");
          (Some "json", "{\"key\": [1, 2.5, true, null]}");
          (Some "diff", "+added line");
          (Some "diff", "-removed line");
          (Some "diff", "@@ -1,2 +3,4 @@");
          (Some "markdown", "# Heading **bold**");
          (Some "bash", "echo $HOME | grep -n foo # comment");
          (Some "c", "int main(void) { /* block */ return 0; }");
          (None, "plain line with 123 and \"str\"");
          (Some "unknownlang", "whatever 42");
          (Some "python", "x = 'single' + \"double\" + 0x1F + 1e5");
          (Some "javascript", "let a = /regex/; obj.method(@dec)");
          (Some "html", "<div class=\"a\">text</div>") ]
      in
      List.iter
        (fun (lang, line) ->
          let run color =
            match lang with
            | Some l -> Tui_message.syntax_line ~theme ~color ~lang:l line
            | None -> Tui_message.syntax_line ~theme ~color line
          in
          out_str (run true);
          out_str (run false))
        cases);
  case "markdown" (fun () ->
      let docs =
        [ "# Title\n\nHello **world**, this is a paragraph that should wrap nicely at some width.\n";
          "## Sub heading\n\n- item one\n- item two with `code`\n  - nested item\n- [ ] task open\n- [x] task done\n";
          "> quoted line\n> more quote\n\nplain after\n";
          "```ocaml\nlet x = 1\nlet y = x + 2\n```\n";
          "```\nno lang fence\nline2\n```\n";
          "| Name | Value |\n| --- | ---: |\n| alpha | 1 |\n| beta | 22 |\n";
          "Setext Title\n============\n\nbody text\n";
          "para one\ncontinued line\n\n---\n\npara two\n";
          "1. first\n2. second\n3. third\n";
          "text with [a link](https://example.com) and ![img](x.png) inline\n";
          "    indented code block\n    second line\n\nafter\n";
          "<div>\nraw html\n</div>\n\ntext\n";
          "line with trailing spaces  \nhard break next\n";
          "a very long paragraph with many words to force wrapping across multiple lines when the width is small enough to matter here\n";
          "" ]
      in
      List.iter
        (fun w ->
          List.iter
            (fun d -> out_lines (Tui_message.markdown_lines ~width:w d))
            docs)
        [ 80; 40 ];
      List.iter
        (fun d ->
          out_lines (Tui_message.markdown_lines ~color:false ~width:60 d);
          out_lines
            (Tui_message.markdown_lines ~mode:Tui_message.Source ~width:60 d);
          out_lines (Tui_message.markdown_lines ~theme:theme_light ~width:60 d))
        docs;
      let e, b, c = Tui_message.cache_stats Tui_message.markdown_line_cache in
      Printf.printf "|stats %d %d %d\n" e b c);
  case "diff" (fun () ->
      let patch =
        "--- a/file.txt\n+++ b/file.txt\n@@ -1,3 +1,4 @@\n context\n-old line\n+new line\n+added\n@@ -10,2 +11,2 @@\n ctx2\n-x\n+y\n"
      in
      List.iter
        (fun (view, wrap, w) ->
          out_lines (Tui_message.diff_lines ~view ~wrap ~width:w patch))
        [ (Tui_message.Unified, Tui_message.Wrap_word, 80);
          (Tui_message.Split, Tui_message.Wrap_word, 80);
          (Tui_message.Auto, Tui_message.Wrap_word, 130);
          (Tui_message.Auto, Tui_message.Wrap_word, 60);
          (Tui_message.Unified, Tui_message.Wrap_none, 30);
          (Tui_message.Split, Tui_message.Wrap_none, 40) ];
      out_lines (Tui_message.diff_lines ~width:80 "");
      out_lines (Tui_message.diff_lines ~width:80 "no hunks here\njust text\n");
      out_lines
        (Tui_message.diff_lines ~width:20
           "@@ -1,1 +1,1 @@\n-a very long removed line that exceeds width\n+a very long added line that exceeds width too\n"));
  case "flat_user" (fun () ->
      out_lines (flat (mk_user "u1" 1000L "hello there"));
      out_lines (flat ~pending:true (mk_user "u1" 1000L "pending text"));
      out_lines (flat ~width:20 (mk_user "u1" 1000L "a longer user message that wraps"));
      out_lines (flat ~color:false (mk_user "u1" 1000L "no color"));
      let m =
        User
          { base = base "u2" 1000L; text = "with files";
            files =
              Some
                [ Object
                    [ ("type", String "file"); ("filename", String "a.txt");
                      ("source", Object [ ("uri", String "file:///a.txt") ]) ];
                  Object [ ("type", String "file") ];
                  Object [ ("type", String "image") ] ];
            agents = Some [ Object [ ("name", String "build") ] ];
            skills = Some [ Object [ ("id", String "s1") ] ] }
      in
      out_lines (flat m));
  case "flat_assistant_text" (fun () ->
      out_lines (flat (mk_assistant "a1" 2000L [ text_part "Hello **world**" ]));
      out_lines
        (flat
           (mk_assistant "a1" 2000L
              [ text_part "# Head\n\nPara text here.\n\n- one\n- two\n" ]));
      out_lines (flat ~markdown:Tui_message.Source (mk_assistant "a1" 2000L [ text_part "**raw** md" ]));
      out_lines (flat ~width:30 (mk_assistant "a1" 2000L [ text_part "wrapping assistant text for width test" ]));
      out_lines (flat (mk_assistant "a1" 2000L []));
      out_lines (flat (mk_assistant "a1" 2000L [ text_part "" ])));
  case "flat_reasoning" (fun () ->
      let m =
        mk_assistant "a2" 2000L
          [ reasoning_part "**Plan**\n\nstep one\nstep two" (Some 2100L) (Some 2600L);
            text_part "answer" ]
      in
      out_lines (flat m);
      out_lines (flat ~thinking:Tui_message.Show m);
      out_lines (flat ~expanded_reasoning:true m);
      out_lines (flat ~expanded_groups:[ "a2:0" ] m);
      let m2 =
        mk_assistant "a2" 2000L
          [ reasoning_part "thinking..." (Some 2100L) None; text_part "partial" ]
      in
      out_lines (flat m2);
      out_lines (flat ~animations:false m2);
      let m3 =
        mk_assistant "a2" 2000L
          [ reasoning_part "first" (Some 2100L) (Some 2200L);
            reasoning_part "second" (Some 2300L) (Some 2500L);
            text_part "done" ]
      in
      out_lines (flat m3);
      out_lines (flat ~expanded_groups:[ "a2:0" ] m3);
      let m4 = mk_assistant "a2" 2000L [ reasoning_part "[REDACTED] secret" (Some 2100L) (Some 2200L) ] in
      out_lines (flat m4));
  case "flat_tools" (fun () ->
      let shell_done =
        tool_part "t1" "shell"
          (completed_state
             [ ("command", String "ls -la") ]
             [ ToolText { text = "file1\nfile2\n" } ]
             (Some [ ("exit", Int 0) ]))
          2100L (Some 2400L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ shell_done ]));
      let shell_run =
        tool_part "t1" "shell"
          (running_state [ ("command", String "sleep 9") ] [])
          2100L None
      in
      out_lines (flat (mk_assistant "a3" 2000L [ shell_run ]));
      let shell_err =
        tool_part "t1" "shell"
          (error_state [ ("command", String "bad") ]
             (err "unknown" "boom") None None)
          2100L (Some 2300L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ shell_err ]));
      let read_done =
        tool_part "t2" "read"
          (completed_state
             [ ("path", String "/tmp/x.txt"); ("offset", Int 5) ]
             [ ToolText { text = "content here" } ] None)
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ read_done ]));
      let glob_done =
        tool_part "t3" "glob"
          (completed_state [ ("pattern", String "*.ml") ]
             [ ToolText { text = "a.ml\nb.ml\nc.ml" } ] None)
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ glob_done ]));
      let grep_done =
        tool_part "t4" "grep"
          (completed_state [ ("pattern", String "foo") ]
             [ ToolText { text = "x.ml:1: foo bar" } ] None)
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ grep_done ]));
      let fetch_done =
        tool_part "t5" "webfetch"
          (completed_state [ ("url", String "https://example.com") ]
             [ ToolText { text = "page body" } ] None)
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ fetch_done ]));
      let search_done =
        tool_part "t6" "websearch"
          (completed_state [ ("query", String "ocaml") ]
             [ ToolText { text = "results" } ] None)
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ search_done ]));
      let write_done =
        tool_part "t7" "write"
          (completed_state
             [ ("path", String "/tmp/new.txt"); ("content", String "hi\nthere") ]
             [ ToolText { text = "ok" } ] None)
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ write_done ]));
      let edit_done =
        tool_part "t8" "edit"
          (completed_state
             [ ("path", String "/tmp/x.txt") ]
             [ ToolText { text = "edited" } ]
             (Some
                [ ( "files",
                    Array
                      [ Object
                          [ ("relativePath", String "x.txt");
                            ( "patch",
                              String "@@ -1,1 +1,1 @@\n-old\n+new\n" ) ] ] ) ]))
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ edit_done ]));
      out_lines (flat ~width:4 (mk_assistant "a3" 2000L [ edit_done ]));
      let patch_done =
        tool_part "t9" "patch"
          (completed_state
             [ ("patchText", String "*** Begin Patch\n*** Update File: x\n@@\n-a\n+b\n*** End Patch") ]
             [ ToolText { text = "patched" } ] None)
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ patch_done ]));
      let sub_done =
        tool_part "t10" "subagent"
          (completed_state
             [ ("description", String "explore code"); ("agent", String "general") ]
             [ ToolText { text = "sub result" } ] None)
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ sub_done ]));
      let exec_done =
        tool_part "t11" "execute"
          (completed_state []
             [ ToolText { text = "done" } ]
             (Some
                [ ( "toolCalls",
                    Array
                      [ Object
                          [ ("tool", String "read"); ("status", String "completed");
                            ("input", Object [ ("path", String "x"); ("n", Int 3); ("f", Float 1.5); ("b", Bool true) ]) ];
                        Object
                          [ ("tool", String "shell"); ("status", String "error");
                            ("input", Object []) ] ] );
                  ( "files",
                    Array
                      [ Object
                          [ ("file", String "x.txt"); ("status", String "modified");
                            ("patch", String "@@ -1,1 +1,1 @@\n-a\n+b\n");
                            ("additions", Int 1); ("deletions", Int 1) ] ] ) ]))
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ exec_done ]));
      let todo_done =
        tool_part "t12" "todowrite"
          (completed_state
             [ ( "todos",
                 Array
                   [ Object [ ("content", String "first"); ("status", String "completed") ];
                     Object [ ("content", String "second"); ("status", String "in_progress") ];
                     Object [ ("content", String "third"); ("status", String "pending") ] ] ) ]
             [ ToolText { text = "ok" } ] None)
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ todo_done ]));
      let q_done =
        tool_part "t13" "question"
          (completed_state
             [ ( "questions",
                 Array
                   [ Object
                       [ ("question", String "Which one?");
                         ( "options",
                           Array
                             [ Object [ ("label", String "A") ];
                               Object [ ("label", String "B") ] ] ) ] ] ) ]
             [ ToolText { text = "answered" } ]
             (Some [ ("answers", Array [ Array [ String "A" ] ]) ]))
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ q_done ]));
      let skill_done =
        tool_part "t14" "skill"
          (completed_state [ ("name", String "pdf") ]
             [ ToolText { text = "loaded" } ] None)
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ skill_done ]));
      let generic_done =
        tool_part "t15" "custom_tool"
          (completed_state
             [ ("alpha", String "x"); ("beta", Int 42); ("gamma", Float 2.5);
               ("delta", Bool false) ]
             [ ToolText { text = "generic out" } ] None)
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ generic_done ]));
      let stream_part =
        tool_part "t16" "shell" (Streaming { input = "ls" }) 2100L None
      in
      out_lines (flat (mk_assistant "a3" 2000L [ stream_part ]));
      let denied =
        tool_part "t17" "shell"
          (error_state [ ("command", String "rm -rf /") ]
             (err "tool.denied" "denied by user") None None)
          2100L (Some 2200L)
      in
      out_lines (flat (mk_assistant "a3" 2000L [ denied ])));
  case "flat_footer" (fun () ->
      let done_msg =
        with_assistant (mk_assistant "a4" 2000L [ text_part "final answer" ])
          (fun a ->
            { a with a_finish = Some "stop"; a_completed = Some 6500L;
              a_tokens = Some (tokens 100.0 50.0 10.0 0.0 0.0);
              a_tft = Some 2500L; a_streamed = Some 6000L })
      in
      out_lines (flat done_msg);
      out_lines (flat ~copy_icon:`Copy done_msg);
      out_lines (flat ~copy_icon:`Check done_msg);
      out_lines (flat ~model_name:"My Model" done_msg);
      out_lines (flat ~tokens_per_second:12.5 done_msg);
      out_lines (flat ~agent_index:3 done_msg);
      out_lines (flat ~agent_index:(-1) done_msg);
      out_lines (flat ~theme:theme_light done_msg);
      let err_msg =
        with_assistant (mk_assistant "a4" 2000L [ text_part "partial" ])
          (fun a ->
            { a with a_finish = Some "error"; a_completed = Some 3000L;
              a_error = Some (err "unknown" "something broke") })
      in
      out_lines (flat err_msg);
      let free_msg =
        with_assistant (mk_assistant "a4" 2000L [])
          (fun a ->
            { a with a_finish = Some "error"; a_completed = Some 3000L;
              a_error =
                Some
                  { type_ = "provider.free-limit";
                    message = "Free usage limit reached"; status = Some 429;
                    retryAfterMs = Some 3600000 } })
      in
      out_lines (flat free_msg);
      let retry_msg =
        with_assistant (mk_assistant "a4" 2000L [ text_part "trying" ])
          (fun a ->
            { a with
              a_retry =
                Some
                  { attempt = 2; at = 1700000060000L;
                    error = err "provider.rate-limit" "slow down" } })
      in
      out_lines (flat retry_msg);
      let interrupt_msg =
        with_assistant (mk_assistant "a4" 2000L [ text_part "cut" ])
          (fun a ->
            { a with a_finish = Some "error"; a_completed = Some 3000L;
              a_error = Some (err "unknown" "Step interrupted") })
      in
      out_lines (flat interrupt_msg));
  case "flat_misc" (fun () ->
      out_lines
        (flat
           (AgentSelected
              { base = base "m1" 1000L; agent = "plan"; previous = Some "build" }));
      out_lines
        (flat
           (AgentSelected
              { base = base "m1" 1000L; agent = "build"; previous = None }));
      out_lines
        (flat
           (ModelSelected
              { base = base "m2" 1000L;
                model = { id = "gpt-y"; providerID = "openai"; variant = Some "high" };
                previous =
                  Some { id = "gpt-x"; providerID = "openai"; variant = None } }));
      out_lines
        (flat
           (ModelSelected
              { base = base "m2" 1000L;
                model = { id = "gpt-y"; providerID = "openai"; variant = None };
                previous = None }));
      out_lines
        (flat
           (System
              { base = base "m3" 1000L; text = "sys text";
                description = Some "desc" }));
      out_lines
        (flat
           (Synthetic
              { base =
                  { id = "m4"; time_created = 1000L;
                    metadata =
                      Some
                        [ ( "instruction",
                            Object
                              [ ( "paths",
                                  Array [ String "/a/AGENTS.md"; String "/b/README.md" ] ) ] ) ] };
                text = "synthetic body"; description = Some "instructions" }));
      out_lines
        (flat
           (Idle { base = base "m5" 1000L; outcome = "completed"; error = None }));
      out_lines
        (flat
           (Idle
              { base = base "m5" 1000L; outcome = "error";
                error = Some (err "unknown" "idle err") }));
      out_lines
        (flat
           (LocationSwitched
              { base = base "m6" 1000L;
                location = { directory = "/work"; workspaceID = Some "ws1" };
                projectID = Some "p1"; subpath = Some "sub";
                previous =
                  Some
                    ( { directory = "/old"; workspaceID = None }, Some "p0", None ) }));
      out_lines
        (flat
           (Skill
              { base = base "m7" 1000L; skill = "pdf"; name = "PDF Tools";
                text = "skill body" }));
      out_lines
        (flat
           (Shell
              { base = base "m8" 1000L; shellID = "sh1"; command = "ls";
                status = "exited"; exit = Some 0.0;
                output =
                  Some { output = "a\nb\n"; cursor = 4; size = 4; truncated = false };
                time_completed = Some 2000L }));
      out_lines
        (flat
           (Shell
              { base = base "m8" 1000L; shellID = "sh1"; command = "sleep 5";
                status = "running"; exit = None; output = None;
                time_completed = None }));
      out_lines
        (flat
           (Shell
              { base = base "m8" 1000L; shellID = "sh1"; command = "bad";
                status = "timeout"; exit = Some 124.0;
                output =
                  Some { output = "partial"; cursor = 7; size = 7; truncated = true };
                time_completed = Some 2000L }));
      out_lines
        (flat
           (Compaction
              { base = base "m9" 1000L; reason = "auto";
                status = Compaction_running { summary = "working..." } }));
      out_lines
        (flat
           (Compaction
              { base = base "m9" 1000L; reason = "manual";
                status =
                  Compaction_completed
                    { model = None; credentialID = None; native_messages = None;
                      native_extra = []; summary = "summary text";
                      cost = Some 0.5;
                      tokens = Some (tokens 1000.0 200.0 0.0 0.0 0.0) } }));
      out_lines
        (flat
           (Compaction
              { base = base "m9" 1000L; reason = "auto";
                status =
                  Compaction_failed
                    { error = err "aborted" "user aborted"; cost = None;
                      tokens = None } })));
  case "turn_metrics" (fun () ->
      let msgs =
        [ mk_user "u1" 1000L "q";
          with_assistant
            (mk_assistant "a1" 2000L
               [ reasoning_part "think" (Some 2100L) (Some 2600L);
                 text_part "ans" ])
            (fun a ->
              { a with a_finish = Some "stop"; a_completed = Some 6500L;
                a_tokens = Some (tokens 100.0 50.0 10.0 0.0 0.0);
                a_tft = Some 2500L; a_streamed = Some 6000L });
          mk_user "u2" 7000L "q2";
          with_assistant (mk_assistant "a2" 8000L [ text_part "ans2" ])
            (fun a ->
              { a with a_finish = Some "stop"; a_completed = Some 9000L;
                a_tokens = Some (tokens 10.0 20.0 0.0 0.0 0.0);
                a_tft = Some 8200L; a_streamed = Some 8800L }) ]
      in
      List.iter
        (fun m ->
          match Tui_message.turn_tokens_per_second msgs m with
          | Some v -> Printf.printf "|%s tps %s\n" (Message.id m) (string_of_float v)
          | None -> Printf.printf "|%s tps none\n" (Message.id m))
        msgs;
      let map = Tui_message.turn_metrics_map msgs in
      List.iter
        (fun m ->
          let id = Message.id m in
          match Hashtbl.find_opt map id with
          | Some (dur, tps) ->
              Printf.printf "|metric %s %s %s\n" id
                (match dur with Some d -> string_of_int d | None -> "-")
                (match tps with Some v -> string_of_float v | None -> "-")
          | None -> Printf.printf "|metric %s absent\n" id)
        msgs;
      let hidden_msgs =
        [ mk_user "u1" 1000L "q";
          with_assistant (mk_assistant "a1" 2000L [ text_part "x" ])
            (fun a ->
              { a with a_finish = Some "stop"; a_completed = Some 3000L;
                a_tokens = Some (tokens 0.0 10.0 500.0 0.0 0.0);
                a_tft = Some 2100L; a_streamed = Some 2900L }) ]
      in
      List.iter
        (fun m ->
          match Tui_message.turn_tokens_per_second hidden_msgs m with
          | Some v -> Printf.printf "|h %s tps %s\n" (Message.id m) (string_of_float v)
          | None -> Printf.printf "|h %s tps none\n" (Message.id m))
        hidden_msgs);
  case "group_keys" (fun () ->
      let msgs =
        [ mk_assistant "a1" 2000L
            [ reasoning_part "one" (Some 2100L) (Some 2200L);
              text_part "mid";
              reasoning_part "two" (Some 2300L) (Some 2400L);
              reasoning_part "three" (Some 2500L) (Some 2600L) ];
          mk_user "u1" 1000L "q" ]
      in
      List.iter out_str (Tui_message.reasoning_group_keys msgs);
      List.iter
        (fun m ->
          Printf.printf "|static %s %b\n" (Message.id m)
            (Tui_message.message_static m))
        msgs;
      Printf.printf "|height %d\n" (Tui_message.chunk_height [ "a"; ""; "b" ]);
      Printf.printf "|height %d\n" (Tui_message.chunk_height []));
  case "projection" (fun () ->
      let msgs =
        [ mk_user "u1" 1000L "question one";
          with_assistant
            (mk_assistant "a1" 2000L
               [ reasoning_part "**Plan** steps" (Some 2100L) (Some 2600L);
                 tool_part "t1" "read"
                   (completed_state [ ("path", String "x.txt") ]
                      [ ToolText { text = "body" } ] None)
                   2700L (Some 2800L);
                 tool_part "t2" "grep"
                   (completed_state [ ("pattern", String "foo") ]
                      [ ToolText { text = "hits" } ] None)
                   2900L (Some 3000L);
                 text_part "final **answer**" ])
            (fun a ->
              { a with a_finish = Some "stop"; a_completed = Some 6500L;
                a_tokens = Some (tokens 100.0 50.0 10.0 0.0 0.0);
                a_tft = Some 2500L; a_streamed = Some 6000L }) ]
      in
      List.iter
        (fun (verb, grp) ->
          out_lines
            (Tui_message.message_lines ~verbosity:verb ~grouping:grp ~width:80
               (List.nth msgs 1));
          out_lines
            (Tui_message.message_lines ~verbosity:verb ~grouping:grp ~width:80
               (List.nth msgs 0)))
        [ (Tui_message.Low, Tui_message.Grouping_auto);
          (Tui_message.Medium, Tui_message.Grouping_auto);
          (Tui_message.High, Tui_message.Grouping_auto);
          (Tui_message.Low, Tui_message.Grouping_none) ];
      out_lines
        (Tui_message.message_lines ~expanded_groups:[ "a1:0" ] ~width:80
           (List.nth msgs 1));
      out_lines
        (Tui_message.message_lines ~thinking:Tui_message.Show ~width:80
           (List.nth msgs 1));
      out_lines
        (Tui_message.message_lines ~copy_icon:`Check ~width:80
           (List.nth msgs 1)));
  case "chunks" (fun () ->
      let msgs =
        [ mk_user "u1" 1000L "question one";
          with_assistant
            (mk_assistant "a1" 2000L
               [ reasoning_part "thinking" (Some 2100L) (Some 2600L);
                 tool_part "t1" "shell"
                   (completed_state [ ("command", String "ls") ]
                      [ ToolText { text = "out" } ] None)
                   2700L (Some 2800L);
                 text_part "answer text" ])
            (fun a ->
              { a with a_finish = Some "stop"; a_completed = Some 6500L;
                a_tokens = Some (tokens 100.0 50.0 10.0 0.0 0.0);
                a_tft = Some 2500L; a_streamed = Some 6000L });
          mk_user "u2" 7000L "follow up";
          with_assistant (mk_assistant "a2" 8000L [ text_part "second answer" ])
            (fun a -> { a with a_finish = Some "stop"; a_completed = Some 9000L }) ]
      in
      let tagged = Tui_message.message_chunks_tagged ~width:80 msgs in
      out_chunks (List.map snd tagged);
      Printf.printf "|tagged %d\n" (List.length tagged);
      List.iter
        (fun (m, lines) -> Printf.printf "|tag %s %d\n" (Message.id m) (List.length lines))
        tagged;
      let tagged2 = Tui_message.message_chunks_tagged ~width:80 msgs in
      out_chunks (List.map snd tagged2);
      let e, b, c = Tui_message.cache_stats Tui_message.message_cache in
      Printf.printf "|msgstats %d %d %d\n" e b c;
      out_chunks (Tui_message.message_chunks ~width:80 msgs);
      out_lines (Tui_message.render_messages ~width:80 msgs);
      List.iter
        (fun (id, row) -> Printf.printf "|footer %s %d\n" id row)
        (Tui_message.assistant_footer_rows ~width:80 msgs);
      List.iter
        (fun (key, row) -> Printf.printf "|group %s %d\n" key row)
        (Tui_message.group_summary_rows ~width:80 msgs);
      let total, offset, lines =
        Tui_message.render_messages_window ~width:80 ~height:5 ~offset:None msgs
      in
      Printf.printf "|win %d %d\n" total offset;
      out_lines lines;
      let total, offset, lines =
        Tui_message.render_messages_window ~width:80 ~height:3
          ~offset:(Some 1) msgs
      in
      Printf.printf "|win %d %d\n" total offset;
      out_lines lines;
      let total, offset, lines =
        Tui_message.render_messages_window ~width:80 ~height:100
          ~offset:(Some 999) msgs
      in
      Printf.printf "|win %d %d\n" total offset;
      out_lines lines)
