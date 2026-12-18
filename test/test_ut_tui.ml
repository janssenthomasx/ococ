(* Ported pure-decision unit tests from opencode
   packages/tui/test and packages/cli/test. Each group names the
   original file and test case. Effect/subprocess/renderer cases are
   not ported (see commit message). *)
open Ocaml_opencode_lib

let contains haystack needle = Tui_util.contains_sub haystack needle

let () =
  (* tui/test/util/path-format.test.ts:
     "formats relative, home, and foreign paths" *)
  let fmt = Tui_util.format_path in
  assert (fmt ~base:"/work/project" (Some ".") = ".");
  assert (fmt ~base:"/work/project" (Some "../shared/a.ts") = "/work/shared/a.ts");
  assert (fmt ~base:"/work" ~home:"/home/test" (Some "/home/test/project") = "~/project");
  assert (fmt ~base:"/work" ~forward_slashes:true (Some "src\\a.ts") = "src/a.ts");
  assert (fmt ~base:"/work" (Some "C:/") = "C:/");
  assert (
    fmt ~base:"/work" ~forward_slashes:true (Some "C:\\Users\\tester")
    = "C:/Users/tester");
  assert (
    fmt ~base:"C:\\work\\project" ~forward_slashes:true
      (Some "..\\shared\\a.ts")
    = "C:/work/shared/a.ts");
  assert (
    fmt ~base:"C:\\work" ~home:"C:\\Users\\test"
      (Some "C:\\Users\\test\\project")
    = "~/project");

  (* tui/test/util/locale.test.ts: all 4 cases *)
  assert (Tui_util.truncate_width "abcdefgh" 5 = "abcd…");
  assert (Tui_util.truncate_width "ab界cd" 5 = "ab界…");
  assert (Tui_util.truncate_width "abcdefgh" 1 = "…");
  assert (Tui_util.truncate_width "abcdefgh" 0 = "");
  assert (Tui_util.take_width "ab界cd" 4 = "ab界");
  assert (
    Tui_util.graphemes "a👨‍👩‍👧‍👦b"
    = [ "a"; "👨‍👩‍👧‍👦"; "b" ]);
  assert (Tui_util.locale_number 999949. = "999.9K");
  assert (Tui_util.locale_number 999950. = "1.0M");
  assert (Tui_util.locale_number 1000000. = "1.0M");
  List.iter
    (fun (width, expected) ->
      assert (Tui_util.truncate_middle "abcdefghij" width = expected))
    [
      (0, ""); (1, "…"); (2, "a…"); (3, "a…j"); (4, "ab…j");
      (9, "abcd…ghij");
    ];
  assert (Tui_util.truncate_middle "abcd" 4 = "abcd");
  assert (Tui_util.truncate_middle "abcd" 10 = "abcd");
  assert (Tui_util.truncate_middle "a" 1 = "a");

  (* tui/test/util/filetype.test.ts: all 3 cases *)
  assert (Tui_util.filetype (Some "component.tsx") = Some "typescript");
  assert (Tui_util.filetype (Some "script.js") = Some "typescript");
  assert (Tui_util.filetype (Some "main.py") = Some "python");
  assert (Tui_util.filetype (Some "README.unknown") = None);
  assert (
    List.map
      (fun name -> Tui_util.filetype (Some name))
      [ "script.sh"; "script.bash"; "script.zsh"; "script.ksh" ]
    = [ Some "bash"; Some "bash"; Some "bash"; Some "bash" ]);
  assert (Tui_util.filetype None = Some "none");
  assert (Tui_util.filetype (Some "") = Some "none");

  (* tui/test/util/marquee.test.ts: all 6 cases *)
  assert (Tui_util.marquee_text "Short" 10 8 = "Short");
  assert (not (Tui_util.marquee_overflows "Exact fit" 9));
  assert (Tui_util.marquee_overflows "Exact fit" 8);
  assert (Tui_util.marquee_text "A long session title" 8 0 = "A long s");
  assert (Tui_util.marquee_text "A long session title" 8 2 = "long ses");
  assert (Tui_util.marquee_text "A long session title" 8 15 = "title · ");
  assert (Tui_util.marquee_text "A long session title" 8 20 = " · A lon");
  let title = "A long session title" in
  assert (
    Tui_util.marquee_text title 8 (Tui_util.marquee_cycle_width title - 3)
    = " · A lon");
  assert (
    Tui_util.marquee_text title 8 (Tui_util.marquee_cycle_width title)
    = "A long s");
  assert (
    Tui_util.marquee_text_parts "A · title" 6 7
    = List.map
        (fun (value, separator) -> { Tui_util.value; separator })
        [
          ("l", false); ("e", false); (" ", false); ("·", true);
          (" ", false); ("A", false);
        ]);
  assert (
    (List.hd (Tui_util.marquee_text_parts "A · title" 6 2)).separator
    = false);
  let frame = Tui_util.marquee_text "Plan 🧭 the release" 8 5 in
  assert (frame = "🧭 the r");
  assert (Tui_util.string_width frame <= 8);

  (* tui/test/util/connected-provider.test.ts: 7 table cases *)
  let connected counts providers models =
    Tui_util.has_connected_provider
      ~integration_connection_counts:counts ~provider_ids:providers ~models
  in
  assert (not (connected [] [] []));
  assert (
    not
      (connected [ 0 ] [ "opencode"; "ollama" ]
         [ ("opencode", Some "active") ]));
  assert (connected [ 1 ] [] []);
  assert (connected [ 1 ] [] []);
  assert (
    connected [] [ "opencode"; "ollama" ]
      [ ("opencode", Some "active"); ("ollama", Some "active") ]);
  assert (
    not
      (connected [] [ "opencode"; "ollama" ]
         [ ("ollama", Some "deprecated") ]));
  assert (
    not (connected [] [ "opencode" ] [ ("ollama", Some "active") ]));

  (* tui/test/util/model.test.ts: all 5 cases *)
  let parsed = Tui_util.parse_model "provider/org/model" in
  assert (parsed.provider_id = "provider" && parsed.model_id = "org/model");
  let parsed = Tui_util.parse_model "invalid" in
  assert (parsed.provider_id = "invalid" && parsed.model_id = "");
  let ref_ variant =
    { Tui_util.provider_id = "anthropic"; model_id = "sonnet"; variant }
  in
  assert (Tui_util.format_model_ref (ref_ (Some "thinking")) = "anthropic/sonnet/thinking");
  assert (Tui_util.format_model_ref (ref_ None) = "anthropic/sonnet");
  assert (
    Tui_util.switch_label (ref_ (Some "thinking"))
    = "Switched model to anthropic/sonnet/thinking");
  let models =
    [
      ("openai", "gpt-5.5-fast", "GPT-5.5 Fast");
      ("anthropic", "sonnet", "Claude Sonnet");
    ]
  in
  assert (
    Tui_util.switch_label ~models
      { provider_id = "openai"; model_id = "gpt-5.5-fast"; variant = Some "high" }
    = "Switched model to GPT-5.5 Fast (high)");
  assert (
    Tui_util.switch_label ~models (ref_ None)
    = "Switched model to Claude Sonnet");
  assert (
    Tui_util.switch_label ~models (ref_ (Some "default"))
    = "Switched model to Claude Sonnet");
  assert (
    Tui_util.switch_label ~models
      { provider_id = "removed"; model_id = "gone"; variant = Some "high" }
    = "Switched model to removed/gone/high");
  let previous =
    {
      Tui_util.provider_id = "openai";
      model_id = "gpt-5.5";
      variant = Some "medium";
    }
  in
  assert (
    Tui_util.switch_label ~previous { previous with variant = Some "high" }
    = "Switched variant to high");
  assert (
    Tui_util.switch_label ~previous { previous with variant = None }
    = "Switched variant to default");
  assert (
    Tui_util.switch_label ~previous (ref_ (Some "high"))
    = "Switched model to anthropic/sonnet/high");

  (* tui/test/util/session.test.ts: all 3 cases *)
  let node id parent_id = { Tui_util.id; parent_id } in
  let sessions =
    [
      node "root" None;
      node "child-a" (Some "root");
      node "grandchild-a" (Some "child-a");
      node "great-grandchild-a" (Some "grandchild-a");
      node "grandchild-a2" (Some "child-a");
      node "child-b" (Some "root");
      node "grandchild-b" (Some "child-b");
    ]
  in
  assert (
    List.map
      (fun (s, prefix) -> (s.Tui_util.id, prefix))
      (Tui_util.session_family sessions "great-grandchild-a")
    = [
        ("child-a", ""); ("grandchild-a", "├─ ");
        ("great-grandchild-a", "│  └─ "); ("grandchild-a2", "└─ ");
        ("child-b", ""); ("grandchild-b", "└─ ");
      ]);
  let job kind job_id session_id child_session_id title =
    { Tui_util.kind; job_id; session_id; child_session_id; title }
  in
  let jobs =
    [
      job "codemode" "cm_grandchild" "grandchild" None None;
      job "subagent" "sub_nested" "child" (Some "grandchild") None;
    ]
  in
  let parent id = if id = "child" then Some "session" else None in
  let owned session =
    List.map
      (fun j -> j.Tui_util.job_id)
      (Tui_util.owned_jobs jobs session parent)
  in
  assert (owned "child" = [ "sub_nested" ]);
  assert (owned "session" = [ "sub_nested" ]);
  assert (owned "grandchild" = [ "cm_grandchild"; "sub_nested" ]);
  let script_job = job "codemode" "cm_1" "session" None None in
  assert (
    Tui_util.script_label [ "\n  // Build both\nawait 1" ] script_job
    = "// Build both");
  assert (
    Tui_util.script_label [] { script_job with title = Some "Build" }
    = "Build");
  assert (Tui_util.script_label [] script_job = "Script");

  (* tui/test/util/added-patch.test.ts: all 3 cases *)
  let patch =
    "diff --git a/new.txt b/new.txt\nnew file mode 100644\n--- /dev/null\n\
     +++ b/new.txt\n@@ -0,0 +1,5 @@\n+one\n+++value beginning with plus \
     signs\n+three\n+four\n+five"
  in
  (match Tui_util.split_added_patch patch 2 with
   | None -> assert false
   | Some chunks ->
       assert (List.map (fun (c : Tui_util.added_patch_chunk) -> c.rows) chunks = [ 2; 2; 1 ]);
       assert (
         List.concat_map (fun (c : Tui_util.added_patch_chunk) -> c.lines) chunks
         = [
             "+one"; "+++value beginning with plus signs"; "+three";
             "+four"; "+five";
           ]);
       assert (
         List.for_all
           (fun c ->
             Tui_util.starts_with "diff --git a/new.txt b/new.txt" c.Tui_util.patch)
           chunks);
       assert (contains (List.nth chunks 1).patch "@@ -0,0 +3,2 @@"));
  let patch =
    "--- /dev/null\n+++ b/new.txt\n@@ -0,0 +1,3 @@\n+one\n+two\n+three\n\
     \\ No newline at end of file\n"
  in
  (match Tui_util.split_added_patch patch 2 with
   | None -> assert false
   | Some chunks ->
       assert (List.length chunks = 2);
       assert (not (contains (List.hd chunks).patch "No newline"));
       assert (
         contains (List.nth chunks 1).patch
           "+three\n\\ No newline at end of file"));
  assert (Tui_util.split_added_patch "@@ -1 +1 @@\n-before\n+after" 2 = None);
  assert (Tui_util.split_added_patch "@@ -0,0 +1,3 @@\n+one\n+two" 2 = None);
  assert (Tui_util.split_added_patch "@@ -0,0 +1,2 @@\n+one\n two" 2 = None);

  (* tui/test/util/permission.test.ts:
     "preserves permission roots and self-contained metadata" *)
  let present action resources metadata =
    Tui_util.permission_presentation ~action ~resources ~metadata
  in
  assert (
    (present "external_directory" [ "/*" ] []).title
    = "Access external directory /");
  assert (
    (present "external_directory" [ "C:/*" ] []).title
    = "Access external directory C:/");
  let webfetch = present "webfetch" [] [ ("url", "https://example.com") ] in
  assert (webfetch.title = "WebFetch https://example.com");
  assert (webfetch.lines = [ "URL: https://example.com" ]);
  let websearch = present "websearch" [] [ ("query", "releases") ] in
  assert (websearch.title = "Web Search \"releases\"");
  assert (websearch.lines = [ "Query: releases" ]);
  let publish =
    present "artifact_publish"
      [ "console:opencode.ai:org_1:private" ]
      [
        ("title", "Report"); ("provider", "console");
        ("destination", "console:opencode.ai:org_1");
        ("visibility", "private");
      ]
  in
  assert (publish.title = "Publish \"Report\" to console:opencode.ai:org_1 (private)");
  assert (publish.lines = []);

  (* tui/test/cli/tui/permission.test.ts:
     "uses the permission action when a surface has no display title" *)
  assert (Tui_util.permission_semantic_label "shell" None = "Permission required: shell");
  assert (
    Tui_util.permission_semantic_label "edit" (Some "Edit fixture.txt")
    = "Permission required: Edit fixture.txt");

  (* tui/test/util/error-details.test.ts: both cases *)
  let text, prompt =
    Tui_util.error_details ~title:"Server plugin: example"
      ~error:"Plugin failed to load"
      ~context:"Status: failed\nRuntime: server\nSource: /project/plugin.ts"
      ~diagnostic_ref:"err_a1b2c3d4" ()
  in
  assert (
    text
    = "Server plugin: example\nStatus: failed\nRuntime: server\nSource: \
       /project/plugin.ts\nError: Plugin failed to load\nReference: \
       err_a1b2c3d4");
  assert (contains prompt text);
  assert (contains prompt "Find the server log entry matching reference err_a1b2c3d4");
  assert (contains prompt "If the server logs are not accessible");
  assert (contains prompt "Do not expose credentials.");
  let text, prompt =
    Tui_util.error_details ~title:"MCP server: example"
      ~error:"Connection refused" ()
  in
  assert (text = "MCP server: example\nError: Connection refused");
  assert (contains prompt text);
  assert (not (contains prompt "matching reference"));
  assert (not (contains text "undefined"));

  (* tui/test/util/presentation.test.ts: all 4 cases (rows only) *)
  assert (Tui_util.epilogue_rows () = None);
  assert (
    Tui_util.epilogue_rows ~session:("A session", "ses_123") ()
    = Some [ "  Session   A session"; "  Continue  opencode -s ses_123" ]);
  assert (
    Tui_util.epilogue_rows ~updated_version:"2.0.0" ()
    = Some [ "  Run opencode to use 2.0.0" ]);
  assert (
    Tui_util.epilogue_rows ~session:("A session", "ses_123")
      ~updated_version:"2.0.0" ()
    = Some
        [
          "  Run opencode to use 2.0.0"; "  Session   A session";
          "  Continue  opencode -s ses_123";
        ]);

  (* tui/test/cli/tui/collapse-tool-output.test.ts:
     "limits command input and output to the same line budget" *)
  let command =
    String.concat "\n"
      (List.init 8 (fun i -> "command " ^ string_of_int (i + 1)))
  in
  let output =
    String.concat "\n"
      (List.init 4 (fun i -> "output " ^ string_of_int (i + 1)))
  in
  let collapsed, overflow =
    Tui_util.collapse_tool_output ("$ " ^ command ^ "\n\n" ^ output) 10 1000
  in
  assert overflow;
  assert (List.length (String.split_on_char '\n' collapsed) = 10);
  assert (contains collapsed "$ command 1");
  assert (contains collapsed "command 8\n\noutput 1…");
  assert (not (contains collapsed "output 2"));

  (* tui/test/cli/tui/thinking.test.ts: reasoningSummary, all 5 cases *)
  assert (
    Tui_message.reasoning_summary
      "**Continuing Quality Review**\n\nDetails.\n\n**Next section**\n\nMore."
    = (Some "Continuing Quality Review", "Details.\n\n**Next section**\n\nMore."));
  assert (
    Tui_message.reasoning_summary "**Continuing Quality Review**"
    = (Some "Continuing Quality Review", ""));
  assert (
    Tui_message.reasoning_summary
      "**Continuing Quality Review**\n\n    const value = true\n"
    = (Some "Continuing Quality Review", "    const value = true"));
  assert (
    Tui_message.reasoning_summary "**Important:** keep this in the body."
    = (None, "**Important:** keep this in the body."));
  assert (Tui_message.reasoning_summary "Details only." = (None, "Details only."));

  (* tui/test/prompt/parse.test.ts: both cases *)
  let range input =
    let parsed = Tui_util.parse_file_line_range input in
    (parsed.base, parsed.line_range)
  in
  assert (
    List.map range
      [
        "src/app.ts#7"; "src/app.ts#12-20"; "src/app.ts#12-";
        "src/app.ts#12-12"; "src/app.ts#bad"; "src/app.ts#";
        "report#2026.md"; "#notes.md"; "#3"; "report#2026.md#3";
        "report#2026.md#3-10"; "#notes.md#3"; "src/app.ts";
      ]
    = [
        ("src/app.ts", Some (7, Some 7));
        ("src/app.ts", Some (12, Some 20));
        ("src/app.ts", Some (12, None));
        ("src/app.ts", Some (12, Some 12));
        ("src/app.ts#bad", None);
        ("src/app.ts#", None);
        ("report#2026.md", None);
        ("#notes.md", None);
        ("#3", None);
        ("report#2026.md", Some (3, Some 3));
        ("report#2026.md", Some (3, Some 10));
        ("#notes.md", Some (3, Some 3));
        ("src/app.ts", None);
      ]);
  assert (
    List.map Tui_util.strip_file_line_range
      [ "report#2026.md"; "#notes.md"; "report#2026.md#3"; "src/app.ts#12-20" ]
    = [ "report#2026.md"; "#notes.md"; "report#2026.md"; "src/app.ts" ]);
  assert (Tui_util.parse_slash_head "/editor\rfirst" = Some ("editor\rfirst", "", 13));
  assert (
    Tui_util.parse_slash_head ~any_whitespace:true "/editor\rfirst"
    = Some ("editor", "first", 7));
  assert (Tui_util.parse_slash_head "editor" = None);

  (* tui/test/prompt/traits.test.ts: all 3 cases *)
  assert (
    Tui_util.prompt_traits ~mode:"normal" ~autocomplete_visible:false
    = (Some [ "tab" ], None));
  assert (
    Tui_util.prompt_traits ~mode:"normal" ~autocomplete_visible:true
    = (Some [ "escape"; "navigate"; "submit"; "tab" ], None));
  assert (
    Tui_util.prompt_traits ~mode:"shell" ~autocomplete_visible:false
    = (None, Some "SHELL"));

  (* tui/test/mini/variant.shared.test.ts: all 4 cases *)
  assert (
    Mini_service.resolve_variant ~input:(Some "max") ~session:(Some "high")
      ~saved:(Some "low") ~variants:[ "low"; "high" ]
    = Some "max");
  assert (
    Mini_service.resolve_variant ~input:(Some "default")
      ~session:(Some "high") ~saved:(Some "low") ~variants:[ "low"; "high" ]
    = None);
  assert (
    Mini_service.resolve_variant ~input:None ~session:(Some "high")
      ~saved:(Some "low") ~variants:[ "low"; "high" ]
    = Some "high");
  assert (
    Mini_service.resolve_variant ~input:None ~session:(Some "missing")
      ~saved:(Some "low") ~variants:[ "low"; "high" ]
    = Some "low");
  assert (Mini_service.cycle_variant None [ "low"; "high" ] = Some "low");
  assert (
    Mini_service.cycle_variant (Some "default") [ "low"; "high" ]
    = Some "low");
  assert (
    Mini_service.cycle_variant (Some "low") [ "low"; "high" ] = Some "high");
  assert (Mini_service.cycle_variant (Some "high") [ "low"; "high" ] = None);
  assert (Mini_service.cycle_variant None [] = None);
  let model_ref = Model_ref.make ~provider_id:"openai" ~model_id:"gpt-5" () in
  assert (Mini_service.format_model_label ~providers:[] model_ref None = "gpt-5 · openai");
  assert (
    Mini_service.format_model_label ~providers:[] model_ref (Some "high")
    = "gpt-5 · openai · high");
  let providers =
    [
      {
        Mini_service.id = "openai";
        name = "OpenAI";
        models =
          [
            {
              Mini_service.id = "gpt-5";
              name = "GPT-5";
              cost_input = None;
              status = "active";
              variants = [];
            };
          ];
      };
    ]
  in
  assert (
    Mini_service.format_model_label ~providers model_ref None
    = "GPT-5 · OpenAI");
  assert (
    Mini_service.format_model_label ~providers model_ref (Some "high")
    = "GPT-5 · OpenAI · high");

  (* cli/test/auth-login-choices.test.ts: both cases *)
  let integration ?(metadata_source = None) ?(methods = [ Auth_login.Key_method { label = None; form = None } ])
      ?(connections = []) id name =
    { Auth_login.id; name; metadata_source; methods; connections; experimental_status = None }
  in
  let credential id =
    Auth_models.Credential_connection
      { id; label = "Go"; method_name = "key"; status = None; identity = None }
  in
  let choices =
    Auth_login.login_choices
      [
        integration "mistral" "Mistral";
        integration "github-copilot" "GitHub Copilot";
        integration "claude-agent" "Claude Agent";
        integration "anthropic" "Anthropic";
        integration "openai" "OpenAI";
        integration "google-ai-plan" "Google AI Ultra plan";
        integration ~metadata_source:(Some "mcp") "linear" "Linear";
        integration ~metadata_source:(Some "mcp") "github" "GitHub";
        integration "opencode" "OpenCode Console";
        integration ~connections:[ credential "go" ] "opencode-go" "OpenCode Go";
        integration
          ~methods:[ Auth_login.Env_method { names = [ "UNUSED_KEY" ] } ]
          "unused" "Unused";
      ]
  in
  assert (
    List.map
      (fun c -> (c.Auth_login.value, c.label, c.category, c.connected))
      choices
    = [
        ("github", "GitHub", "MCP", false);
        ("linear", "Linear", "MCP", false);
        ("opencode-go", "OpenCode Go", "Popular", true);
        ("opencode", "OpenCode Console", "Popular", false);
        ("google-ai-plan", "Google AI Ultra plan", "Popular", false);
        ("openai", "OpenAI", "Popular", false);
        ("anthropic", "Anthropic", "Popular", false);
        ("claude-agent", "Claude Agent", "Popular", false);
        ("github-copilot", "GitHub Copilot", "Popular", false);
        ("mistral", "Mistral", "Services", false);
      ]);
  let choices =
    Auth_login.login_choices
      [
        integration "opencode" "OpenCode Console";
        integration
          ~connections:
            [ Auth_models.Env_connection { name = "OPENCODE_API_KEY"; status = None } ]
          "opencode-go" "OpenCode Go";
      ]
  in
  assert (List.map (fun c -> c.Auth_login.value) choices = [ "opencode" ]);

  (* cli/test/cors.test.ts: origin validation table from
     "rejects empty lists, invalid origins..." plus valid origins *)
  List.iter
    (fun origin -> assert (Service.valid_cors_origin origin))
    [
      "http://192.0.2.10:3001"; "https://app.example.com";
      "https://replacement.example.com"; "http://localhost:3000";
    ];
  List.iter
    (fun origin -> assert (not (Service.valid_cors_origin origin)))
    [
      ""; " "; ","; "not-a-url"; "*"; "null"; "ftp://app.example.com";
      "https://app.example.com/"; "https://app.example.com/path";
      "https://app.example.com?query=1"; "https://app.example.com#fragment";
      "https://user:password@app.example.com";
    ];

  (* tui/test/keybind.test.ts:
     "binds agent cycling only to shift+tab by default" (footer hint
     surface; full keybind config resolution not yet in lib) *)
  assert (contains Tui.footer_hints "shift+tab agents");

  print_endline "test_ut_tui ok"
