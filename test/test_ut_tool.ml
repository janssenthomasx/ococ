open Ocaml_opencode_lib

(* Ported pure-decision cases from packages/core/test/tool-*.test.ts.
   Each group names the original file and case. Effect-harness cases that
   need the durable registry, live filesystem layers, image resizer,
   network transports, or concurrency are listed in the commit report
   as not ported. *)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let write path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let read_file path =
  let ic = open_in_bin path in
  let buf = Buffer.create 256 in
  (try
     while true do
       Buffer.add_channel buf ic 4096
     done
   with End_of_file -> ());
  close_in ic;
  Buffer.contents buf

let allow _ = true
let deny _ = false

let () =
  let dir = Filename.temp_file "ut_tool" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  write (dir ^ "/a.txt") "one\ntwo\nthree\n";

  (* tool-read.test.ts: rejects a zero limit before reading *)
  (match
     Tool_read.execute ~cwd:dir ~authorize:allow
       { path = "a.txt"; offset = None; limit = Some 0 }
   with
   | Error msg -> assert (msg = "Limit must be a positive integer")
   | Ok _ -> assert false);
  (* tool-read.test.ts: asks for external_directory approval before
     reading an external absolute path *)
  let reqs =
    Tool_read.permission_requests ~cwd:dir
      { path = "/etc/hostname"; offset = None; limit = None }
  in
  assert (List.map (fun (r : Tool_read.permission_request) -> r.action) reqs
          = [ "external_directory"; "read" ]);
  (* tool-read.test.ts: does not read when permission is denied *)
  (match
     Tool_read.execute ~cwd:dir ~authorize:deny
       { path = "a.txt"; offset = None; limit = None }
   with
   | Error _ -> ()
   | Ok _ -> assert false);
  (* tool-read.test.ts: returns missing paths as model-visible tool
     failures; ranks same-folder suggestions and shows at most three *)
  write (dir ^ "/report-one.txt") "x";
  write (dir ^ "/report-two.txt") "x";
  write (dir ^ "/report-three.txt") "x";
  write (dir ^ "/report-four.txt") "x";
  (match
     Tool_read.execute ~cwd:dir ~authorize:allow
       { path = "report.txt"; offset = None; limit = None }
   with
   | Error msg ->
       assert (contains msg "report.txt");
       let count = ref 0 in
       List.iter
         (fun name -> if contains msg name then incr count)
         [ "report-one.txt"; "report-two.txt"; "report-three.txt";
           "report-four.txt" ];
       assert (!count <= 3)
   | Ok _ -> assert false);
  (* tool-read.test.ts: lists a bounded directory page through read;
     normalizes a zero directory offset in the model heading *)
  (match
     Tool_read.execute ~cwd:dir ~authorize:allow
       { path = "."; offset = Some 0; limit = Some 2 }
   with
   | Ok { output = Tool_read.Directory { entries; next }; _ } ->
       assert (List.length entries = 2);
       assert (next <> None)
   | _ -> assert false);
  (* tool-read.test.ts: forwards a negative offset and shows the real
     line numbers and continuation *)
  (match
     Tool_read.execute ~cwd:dir ~authorize:allow
       { path = "a.txt"; offset = Some (-2); limit = None }
   with
   | Ok { output = Tool_read.Text { content; offset; _ }; _ } ->
       assert (offset = 2);
       assert (contains content "two")
   | _ -> assert false);
  (* tool-read.test.ts: returns a small PNG as native media instead of
     durable base64 text; returns PDFs as native media *)
  write (dir ^ "/img.png") "\137PNG\r\n\026\nrest";
  (match
     Tool_read.execute ~cwd:dir ~authorize:allow
       { path = "img.png"; offset = None; limit = None }
   with
   | Ok { output = Tool_read.Media { mime; _ }; _ } ->
       assert (mime = "image/png")
   | _ -> assert false);
  write (dir ^ "/doc.pdf") "%PDF-1.7\nbody";
  (match
     Tool_read.execute ~cwd:dir ~authorize:allow
       { path = "doc.pdf"; offset = None; limit = None }
   with
   | Ok { output = Tool_read.Media { mime; _ }; _ } ->
       assert (mime = "application/pdf")
   | _ -> assert false);
  (* tool-read.test.ts: returns supported image contents despite a
     misleading binary extension *)
  write (dir ^ "/img.bin") "\137PNG\r\n\026\nrest";
  (match
     Tool_read.execute ~cwd:dir ~authorize:allow
       { path = "img.bin"; offset = None; limit = None }
   with
   | Ok { output = Tool_read.Media { mime; _ }; _ } ->
       assert (mime = "image/png")
   | _ -> assert false);

  (* tool-edit.test.ts: rejects no-op, empty, missing, and ambiguous
     exact replacements *)
  write (dir ^ "/e.txt") "foo bar foo\n";
  let edit old_string new_string replace_all =
    Tool_edit.Edit.execute ~cwd:dir ~authorize:allow
      { path = "e.txt"; old_string; new_string; replace_all }
  in
  (match edit "foo" "foo" false with Error _ -> () | Ok _ -> assert false);
  (match edit "" "x" false with Error _ -> () | Ok _ -> assert false);
  (match edit "missing" "x" false with Error _ -> () | Ok _ -> assert false);
  (match edit "foo" "baz" false with Error _ -> () | Ok _ -> assert false);
  assert (read_file (dir ^ "/e.txt") = "foo bar foo\n");
  (* tool-edit.test.ts: replaces every exact occurrence when
     replaceAll is true *)
  (match edit "foo" "baz" true with
   | Ok result -> assert (result.replacements = 2)
   | Error msg -> failwith msg);
  assert (read_file (dir ^ "/e.txt") = "baz bar baz\n");
  (* tool-edit.test.ts: does not write when edit approval is denied;
     denied edit does not disclose whether oldString matches *)
  write (dir ^ "/e.txt") "secret\n";
  (match
     Tool_edit.Edit.execute ~cwd:dir ~authorize:deny
       { path = "e.txt"; old_string = "secret"; new_string = "x";
         replace_all = false }
   with
   | Error msg -> assert (not (contains msg "secret"))
   | Ok _ -> assert false);
  assert (read_file (dir ^ "/e.txt") = "secret\n");
  (* tool-edit.test.ts: preserves BOM and CRLF line endings *)
  write (dir ^ "/crlf.txt") "\xEF\xBB\xBFone\r\ntwo\r\n";
  (match
     Tool_edit.Edit.execute ~cwd:dir ~authorize:allow
       { path = "crlf.txt"; old_string = "two"; new_string = "2";
         replace_all = false }
   with
   | Ok _ -> ()
   | Error msg -> failwith msg);
  assert (read_file (dir ^ "/crlf.txt") = "\xEF\xBB\xBFone\r\n2\r\n");
  (* tool-edit.test.ts: refuses to rewrite a file that is not valid
     UTF-8 *)
  write (dir ^ "/bad.txt") "a\xFFb\n";
  (match
     Tool_edit.Edit.execute ~cwd:dir ~authorize:allow
       { path = "bad.txt"; old_string = "a"; new_string = "x";
         replace_all = false }
   with
   | Error _ -> ()
   | Ok _ -> assert false);
  assert (read_file (dir ^ "/bad.txt") = "a\xFFb\n");
  (* tool-edit.test.ts: normalizes Unicode typography only after exact
     matching fails (curly quotes) *)
  write (dir ^ "/uni.txt") "say \xE2\x80\x9Chi\xE2\x80\x9D\n";
  (match
     Tool_edit.Edit.execute ~cwd:dir ~authorize:allow
       { path = "uni.txt"; old_string = "say \"hi\""; new_string = "say bye";
         replace_all = false }
   with
   | Ok _ -> assert (read_file (dir ^ "/uni.txt") = "say bye\n")
   | Error msg -> failwith msg);
  (* tool-edit.test.ts: ignores trailing whitespace while preserving
     untouched lines *)
  write (dir ^ "/tw.txt") "keep  \nmatch   \nkeep2\n";
  (match
     Tool_edit.Edit.execute ~cwd:dir ~authorize:allow
       { path = "tw.txt"; old_string = "match"; new_string = "done";
         replace_all = false }
   with
   | Ok _ -> assert (contains (read_file (dir ^ "/tw.txt")) "keep  \n")
   | Error msg -> failwith msg);

  (* tool-write.test.ts: registers and creates a relative file;
     creates missing parent directories *)
  (match
     Tool_edit.Write.execute ~cwd:dir ~authorize:allow
       { path = "deep/nested/new.txt"; content = "hello\n" }
   with
   | Ok result -> assert (not result.existed)
   | Error msg -> failwith msg);
  assert (read_file (dir ^ "/deep/nested/new.txt") = "hello\n");
  (* tool-write.test.ts: overwrites a relative existing file *)
  (match
     Tool_edit.Write.execute ~cwd:dir ~authorize:allow
       { path = "deep/nested/new.txt"; content = "bye\n" }
   with
   | Ok result -> assert result.existed
   | Error msg -> failwith msg);
  assert (read_file (dir ^ "/deep/nested/new.txt") = "bye\n");
  (* tool-write.test.ts: preserves exactly one BOM when overwriting
     existing files *)
  write (dir ^ "/bom.txt") "\xEF\xBB\xBFold";
  (match
     Tool_edit.Write.execute ~cwd:dir ~authorize:allow
       { path = "bom.txt"; content = "new" }
   with
   | Ok _ -> ()
   | Error msg -> failwith msg);
  let bom_content = read_file (dir ^ "/bom.txt") in
  assert (contains bom_content "new");
  assert (String.length bom_content = 3 + 3);
  (* tool-write.test.ts: does not write when approval is denied *)
  (match
     Tool_edit.Write.execute ~cwd:dir ~authorize:deny
       { path = "denied.txt"; content = "x" }
   with
   | Error _ -> assert (not (Sys.file_exists (dir ^ "/denied.txt")))
   | Ok _ -> assert false);

  (* tool-search.test.ts (glob/grep permission + execution decisions) *)
  let greqs =
    Tool_glob.permission_requests ~cwd:dir
      { pattern = "*.txt"; path = None; hidden = None; limit = None }
  in
  assert (List.exists
            (fun (r : Tool_glob.permission_request) -> r.action = "glob")
            greqs);
  (match
     Tool_glob.execute ~cwd:dir ~authorize:allow
       { pattern = "*.txt"; path = None; hidden = None; limit = Some 100 }
   with
   | Ok result ->
       assert (List.exists
                 (fun (e : Tool_glob.entry) -> contains e.path "a.txt")
                 result.entries)
   | Error msg -> failwith msg);
  (match
     Tool_grep.execute ~cwd:dir ~authorize:allow
       { pattern = "two"; path = Some "a.txt"; include_ = None;
         literal = Some true; case_sensitive = None; limit = None }
   with
   | Ok result ->
       assert (result.count >= 1);
       assert (List.exists
                 (fun (m : Tool_grep.match_) -> m.line = 2)
                 result.matches)
   | Error msg -> failwith msg);
  (* tool-search.test.ts: denied search does not execute *)
  (match
     Tool_grep.execute ~cwd:dir ~authorize:deny
       { pattern = "two"; path = None; include_ = None; literal = None;
         case_sensitive = None; limit = None }
   with
   | Error _ -> ()
   | Ok _ -> assert false);

  (* tool-shell.test.ts: treats a foreground timeout of zero as the
     default timeout (command still runs to completion) *)
  (match
     Tool_bash.execute ~authorize:(fun _ -> Ok ()) ~cwd:dir
       { command = "printf hi"; workdir = None; timeout = Some 0;
         background = None }
   with
   | Ok output ->
       assert (output.exit_code = Some 0);
       assert (contains output.output "hi")
   | Error msg -> failwith msg);
  (* tool-shell.test.ts: external-directory rejection stops execution *)
  (match
     Tool_bash.execute ~authorize:(fun _ -> Error "denied") ~cwd:dir
       { command = "touch marker-xyz"; workdir = None; timeout = None;
         background = None }
   with
   | Error _ -> assert (not (Sys.file_exists (dir ^ "/marker-xyz")))
   | Ok _ -> assert false);
  (* tool-shell.test.ts: command splitting for permission resources *)
  let cmds = Tool_bash.split_commands "ls -la && echo done | wc -l" in
  assert (List.length cmds >= 2);
  let sreqs =
    Tool_bash.permission_requests ~cwd:dir
      { command = "ls"; workdir = None; timeout = None; background = None }
  in
  assert (List.exists
            (fun (r : Tool_bash.permission_request) -> r.action = "shell")
            sreqs);
  (* tool-output / shell truncation decision *)
  let big = String.concat "\n" (List.init 3000 (fun i -> string_of_int i)) in
  let truncated, was_truncated =
    Tool_bash.truncate_output ~full_output_path:"/tmp/x" big
  in
  assert was_truncated;
  assert (String.length truncated < String.length big);

  (* tool-subagent.test.ts: subagent_join wording simplifies idle
     wording while leaving flag-off unchanged *)
  let join_desc = Tool_task.Subagent.description ~join:true () in
  let plain_desc = Tool_task.Subagent.description () in
  assert (contains join_desc "goes idle");
  assert (contains plain_desc "each time the child goes idle");
  assert (Tool_task.Subagent.default_depth_limit = 2);

  (* tool-question.test.ts: registers question and projects user
     answers; keeps dismissed questions out of model-facing output *)
  let questions : Tool_task.Question.prompt list =
    [ { question = "Pick one?"; header = "Pick";
        options = [ { label = "A"; description = "first" } ];
        multiple = None } ]
  in
  let content = Tool_task.Question.to_model_content questions [ [ "A" ] ] in
  assert (contains content "\"Pick one?\"=\"A\"");
  let unanswered = Tool_task.Question.to_model_content questions [ [] ] in
  assert (contains unanswered "Unanswered");
  assert (Tool_task.Question.cancelled_message
          = "The user dismissed this question");
  let field = Tool_task.Question.to_field (List.hd questions) 0 in
  assert (field.key = "q0" && field.custom);

  (* tool-todo.test.ts: is absent unless experimental.todo is enabled;
     registers todowrite and summarizes the update *)
  assert (not (Tool_task.Todo.available ~enabled:false));
  assert (Tool_task.Todo.available ~enabled:true);
  let todos : Tool_task.Todo.info list =
    [ { content = "a"; status = Completed };
      { content = "b"; status = In_progress } ]
  in
  let summary = Tool_task.Todo.summarize todos in
  assert (contains summary "1/2 completed");
  assert (contains summary "In progress: \"b\"");
  assert (Tool_task.Todo.summarize [] = "Todos cleared");
  (match
     Tool_task.Todo.execute ~authorize:deny { todos }
   with
   | Error _ -> ()
   | Ok _ -> assert false);

  (* tool-webfetch.test.ts: defaults format and rejects invalid
     timeout controls *)
  let input = Tool_web.Webfetch.default_input "https://example.com" in
  assert (input.format = Tool_web.Webfetch.Markdown);
  assert (Tool_web.Webfetch.format_of_string "text"
          = Some Tool_web.Webfetch.Text);
  assert (Tool_web.Webfetch.format_of_string "bogus" = None);
  (* tool-webfetch.test.ts: rejects non-HTTP schemes before permission
     or transport; rejects credentials *)
  (match Tool_web.Webfetch.validate_url "ftp://example.com/x" with
   | Error _ -> ()
   | Ok () -> assert false);
  (match Tool_web.Webfetch.validate_url "https://user:pass@example.com/" with
   | Error _ -> ()
   | Ok () -> assert false);
  (match Tool_web.Webfetch.validate_url "https://example.com/a#frag" with
   | Ok () -> ()
   | Error msg -> failwith msg);
  (* tool-webfetch.test.ts: matches rules against the URL as written
     without the fragment *)
  let wreq =
    Tool_web.Webfetch.permission_request
      { url = "https://example.com/a#frag"; format = Markdown;
        timeout = None }
  in
  assert (wreq.resources = [ "https://example.com/a" ]);
  (* tool-webfetch.test.ts: ports HTML text and markdown conversions
     without active content *)
  let html =
    "<h1>Hello</h1><script>bad()</script><p>world <strong>wide</strong> \
     <product-name>today</product-name></p><style>.bad {}</style>"
  in
  assert (Tool_web.Webfetch.extract_text_from_html html
          = "Helloworld wide today");
  assert (Tool_web.Webfetch.convert_html_to_markdown html
          = "# Hello\n\nworld **wide** today");
  (* tool-webfetch.test.ts: renders headings, inline semantics, links,
     images, breaks, and thematic breaks *)
  let md =
    Tool_web.Webfetch.convert_html_to_markdown
      "<h2>Read <em>this</em></h2><p>docs</p><hr><p><del>old</del></p>"
  in
  assert (contains md "## Read *this*");
  assert (contains md "---");
  assert (contains md "~~old~~");
  (* tool-webfetch.test.ts: decodes entities *)
  assert (contains
            (Tool_web.Webfetch.convert_html_to_markdown
               "<p>fish &amp; chips &lt;3</p>")
            "fish & chips");
  (* tool-webfetch.test.ts: omits active and fallback content while
     retaining surrounding prose *)
  let md2 =
    Tool_web.Webfetch.convert_html_to_markdown
      "<p>before</p><iframe>hidden</iframe><p>after</p>"
  in
  assert (contains md2 "before" && contains md2 "after");
  assert (not (contains md2 "hidden"));

  (* tool-websearch.test.ts: uses the concise no-results fallback;
     asserts permission before delegating *)
  assert (Tool_web.Websearch.to_model_content []
          = "No search results found. Please try a different query.");
  let sreq =
    Tool_web.Websearch.permission_request { query = "ocaml" }
  in
  assert (sreq.action = "websearch" && sreq.resources = [ "ocaml" ]);
  let hit : Tool_web.Websearch.search_result =
    { url = "https://example.com"; title = Some "Example";
      content = Some "body"; published = None }
  in
  assert (contains (Tool_web.Websearch.to_model_content [ hit ]) "Example");

  (* tool-skill.test.ts / skill-discovery: skill URI addressing
     decisions (pure) *)
  assert (Instructions.is_uri "skill://demo");
  assert (not (Instructions.is_uri "demo"));
  (match Instructions.parse_address "skill://demo" with
   | Some addr -> assert (addr.address_id = "demo")
   | None -> assert false);
  assert (Instructions.is_safe_segment "demo-skill");
  assert (not (Instructions.is_safe_segment "../escape"));

  print_endline "test_ut_tool ok"
