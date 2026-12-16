open Ocaml_opencode_lib

let contains s sub =
  let ls = String.length s and lsub = String.length sub in
  let rec go i = i + lsub <= ls && (String.sub s i lsub = sub || go (i + 1)) in
  lsub = 0 || go 0

let tool name ?(pinned = false) ?(order = 0) description =
  Codemode.Tool
    {
      Codemode.name;
      description;
      signature = name ^ "(input: {}): unknown";
      pinned;
      order;
    }

let () =
  (* model-policy *)
  assert (
    Codemode.model_tools_hidden ~websearch:true ~full_codemode:true ()
    = [ "glob"; "grep"; "webfetch" ]);
  assert (
    Codemode.model_tools_hidden ~websearch:false ~full_codemode:false
      ~model:("gpt-5", "gpt-5") ()
    = [ "websearch"; "edit"; "write" ]);
  assert (
    Codemode.model_tools_hidden ~websearch:true ~full_codemode:false
      ~model:("claude", "claude") ()
    = [ "patch" ]);
  assert (not (Codemode.uses_patch ~id:"gpt-4o" ~model_id:"gpt-4o"));
  assert (not (Codemode.uses_patch ~id:"gpt-oss" ~model_id:"gpt-oss"));
  (* mode/extensions/description *)
  assert (Codemode.run_extensions Codemode.plain_mode = [ "fetch" ]);
  assert (
    Codemode.run_extensions
      { Codemode.full = true; agents = true; repl = true; subagent = false }
    = [ "fetch"; "path"; "bun"; "agents" ]);
  let desc = Codemode.execute_description ~full:true ~repl:true ~wait:true in
  assert (contains desc "Persistent REPL");
  assert (contains desc "// @input: readme <<'END'");
  assert (contains desc "wait` tool");
  let desc = Codemode.execute_description ~full:false ~repl:false ~wait:false in
  assert (contains desc "Each call is a fresh program");
  assert (not (contains desc "@input"));
  (* qualified/find *)
  assert (Codemode.qualified_name ~namespace:"github" "get_issue" = "github.get_issue");
  assert (
    Codemode.find_tool [ ("github_get_issue", "github.get_issue") ]
      "github.get_issue"
    = Some ("github_get_issue", "github.get_issue"));
  (* catalog build/render *)
  let catalog =
    Codemode.build_catalog
      [
        tool "read" ~pinned:true "Read a file.\nMore detail.";
        tool "zeta" ~order:2 "Zeta tool. Extra.";
        tool "alpha" ~order:1 "Alpha tool";
        Codemode.Namespace
          {
            name = "github";
            description = Some "GitHub tools";
            tools =
              [
                tool "get_issue" ~pinned:true "Get an issue.";
                tool "list_repos" "List repos.";
              ];
          };
      ]
  in
  let rendered = Codemode.render_catalog catalog in
  assert (contains rendered "# Code Mode");
  assert (contains rendered "## Tools");
  assert (contains rendered "- read(input: {}): unknown // Read a file.");
  assert (contains rendered "  // More detail.");
  assert (contains rendered "Other tools (look up the signature");
  assert (contains rendered "- tools.alpha // Alpha tool");
  assert (contains rendered "- tools.zeta // Zeta tool.");
  assert (contains rendered "## Namespaces");
  assert (contains rendered "- github // GitHub tools (more: search)");
  assert (contains rendered "  - get_issue(input: {}): unknown // Get an issue.");
  (* empty catalog *)
  assert (
    Codemode.render_catalog (Codemode.build_catalog [])
    = Codemode.empty_catalog_text);
  assert (Codemode.update_catalog (Codemode.build_catalog []) (Codemode.build_catalog []) = None);
  (* update diff: pin alpha *)
  let catalog2 =
    Codemode.build_catalog
      [
        tool "read" ~pinned:true "Read a file.\nMore detail.";
        tool "alpha" ~pinned:true ~order:1 "Alpha tool";
      ]
  in
  (match Codemode.update_catalog catalog catalog2 with
  | Some text ->
      assert (contains text "Code Mode catalog updated.");
      assert (contains text "alpha(input: {}): unknown")
  | None -> assert false);
  assert (Codemode.update_catalog catalog catalog = None);
  (* tool expression bracket notation *)
  assert (Codemode.tool_expression "github.get-issue" = "tools.github[\"get-issue\"]");
  (* input blocks *)
  (match
     Codemode.parse_input_blocks
       "// @input: readme <<'END'\nhello\nworld\nEND\nawait tools.write({ content: inputs.readme })"
   with
  | Ok parsed ->
      assert (parsed.Codemode.inputs = Some [ ("readme", "hello\nworld") ]);
      assert (contains parsed.Codemode.code "await tools.write")
  | Error _ -> assert false);
  (match Codemode.parse_input_blocks "// @input: a <<'END'\nx" with
  | Error error -> assert (contains error.Codemode.message "has no closing END line")
  | Ok _ -> assert false);
  (match
     Codemode.parse_input_blocks
       "// @input: a <<'END'\nx\nEND\n// @input: a <<'END'\ny\nEND\ncode()"
   with
  | Error error -> assert (contains error.Codemode.message "duplicate input block name")
  | Ok _ -> assert false);
  (* api path *)
  assert (Codemode.api_path "opencode:///api/session?x=1" = Ok "/api/session?x=1");
  (match Codemode.api_path "opencode://host/api/session" with
  | Error message -> assert (contains message "Invalid opencode URI")
  | Ok _ -> assert false);
  (* agents display *)
  let row =
    Codemode.agents_display "llm"
      [
        Message.String "classify this";
        Message.Object [ ("label", Message.String "triage") ];
      ]
  in
  assert (List.assoc_opt "prompt" row = Some (Message.String "classify this"));
  assert (List.assoc_opt "label" row = Some (Message.String "triage"));
  (* format result *)
  let text =
    Codemode.format_result ~ok:true ~value:(Some (Message.String "done"))
      ~error_message:"" ~error_kind:"" ~suggestions:[] ~warnings:[]
      ~logs:[ "hi" ] []
  in
  assert (text = "done\n\nLogs:\nhi");
  let text =
    Codemode.format_result ~ok:false ~value:None ~error_message:"boom"
      ~error_kind:"ToolFailure" ~suggestions:[]
      ~warnings:[] ~logs:[]
      [
        { Codemode.tool = "read"; status = "completed"; input = None };
        { Codemode.tool = "write"; status = "error"; input = None };
      ]
  in
  assert (contains text "Failed call: write({})");
  assert (contains text "Tool calls that already ran");
  (* cap input *)
  let shown = ref 0 in
  let capped =
    Codemode.cap_input shown
      (Message.Object [ ("s", Message.String (String.make 20_000 'x')) ])
  in
  (match capped with
  | Message.Object [ ("s", Message.String s) ] ->
      assert (contains s "[4000 more chars]")
  | _ -> assert false);
  print_endline "test_codemode ok"
