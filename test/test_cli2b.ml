open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("failed: " ^ name)

let parse text =
  match Json.parse text with Ok value -> value | Error _ -> failwith text

let diagnostics_of text =
  let normalized, diagnostics = Config_load.normalize_legacy (parse text) in
  (normalized, diagnostics)

let has_path diagnostics path =
  List.exists (fun (d : Config.diagnostic) -> d.path = path) diagnostics

let () =
  (* Nested atomic schemas: invalid leaves drop, siblings stay. *)
  let normalized, diagnostics =
    diagnostics_of
      {|{"media":{"image":{"auto_resize":"yes","max_width":0,"max_height":100}},"tool_output":{"max_lines":-1,"max_bytes":10},"websearch":{"provider":5},"worktree":{"directory":"  "},"warming":{"prompt":1,"interval":"soon","duration":"5 minutes"},"references":{"good":"x","bad":{"branch":1},"git":{"repository":"r","hidden":true}},"enterprise":{"url":5}}|}
  in
  check "media auto_resize diag"
    (has_path diagnostics [ "media"; "image"; "auto_resize" ]);
  check "media max_width diag"
    (has_path diagnostics [ "media"; "image"; "max_width" ]);
  check "tool_output diag" (has_path diagnostics [ "tool_output"; "max_lines" ]);
  check "websearch dropped" (Json.find "websearch" normalized = None);
  check "worktree dropped" (Json.find "worktree" normalized = None);
  check "warming interval diag" (has_path diagnostics [ "warming"; "interval" ]);
  check "references bad diag" (has_path diagnostics [ "references"; "bad" ]);
  check "enterprise url diag" (has_path diagnostics [ "enterprise"; "url" ]);
  (match Json.find "media" normalized with
   | Some media -> (
       match Json.find "image" media with
       | Some image ->
           check "media sibling kept"
             (Json.find "max_height" image = Some (Json.Number "100"))
       | None -> failwith "media image")
   | None -> failwith "media");
  (* Valid nested values survive untouched. *)
  let normalized, diagnostics =
    diagnostics_of
      {|{"websearch":false,"worktree":{"directory":" wt "},"warming":true,"references":{"a":{"path":"/x"}}}|}
  in
  check "valid nested no diag" (diagnostics = []);
  check "worktree trimmed"
    (match Json.find "worktree" normalized with
     | Some worktree ->
         Json.find "directory" worktree = Some (Json.String "wt")
     | None -> false);
  (* List diagnostics carry the item index (decodeList path). *)
  let _, diagnostics =
    diagnostics_of {|{"instructions":["a",5],"enabled_providers":[5]}|}
  in
  check "instructions index diag"
    (has_path diagnostics [ "instructions"; "1" ]);
  check "enabled_providers index diag"
    (has_path diagnostics [ "enabled_providers"; "0" ]);
  (* key=value flag validation (mcp --env/--header, api --param). *)
  (match
     Cli.parse_spec ~command:"opencode mcp add"
       ~value_flags:[ ("--env", "--env") ] ~bool_flags:[] [ "foo"; "--env"; "bad" ]
   with
   | Error message ->
       check "key=value wording"
         (message
          = "\n  Invalid value for flag --env: \"bad\". Expected: \
             Invalid key=value format. Expected format: key=value, \
             got: bad")
   | Ok _ -> failwith "key=value accepted");
  (match
     Cli.parse_spec ~command:"opencode mcp add"
       ~value_flags:[ ("--env", "--env") ] ~bool_flags:[] [ "foo"; "--env"; "k=" ]
   with
   | Error message ->
       check "key=value empty wording"
         (String.length message > 0
         && String.length message > 30)
   | Ok _ -> failwith "key= accepted");
  (* OPENCODE_LOG_LEVEL ranks (minimumLogLevel). *)
  Unix.putenv "OPENCODE_LOG_LEVEL" "ERROR";
  check "log level error" (Cli.log_level_rank () = 3);
  Unix.putenv "OPENCODE_LOG_LEVEL" "bogus";
  check "log level bogus is info" (Cli.log_level_rank () = 1);
  Unix.putenv "OPENCODE_LOG_LEVEL" "debug";
  check "log level debug" (Cli.log_level_rank () = 0);
  (* Env gates for project/claude config. *)
  Unix.putenv "OPENCODE_DISABLE_PROJECT_CONFIG" "1";
  check "project config disabled" (not (Cli.project_config_enabled ()));
  Unix.putenv "OPENCODE_DISABLE_PROJECT_CONFIG" "0";
  check "project config enabled" (Cli.project_config_enabled ());
  Unix.putenv "OPENCODE_DISABLE_CLAUDE_CODE" "true";
  check "claude skills disabled" (not (Cli.claude_skills_enabled ()));
  check "claude prompt disabled" (not (Cli.claude_prompt_enabled ()));
  Unix.putenv "OPENCODE_DISABLE_CLAUDE_CODE" "";
  Unix.putenv "OPENCODE_DISABLE_CLAUDE_CODE_SKILLS" "1";
  check "claude skills only" (not (Cli.claude_skills_enabled ()));
  check "claude prompt still" (Cli.claude_prompt_enabled ());
  (* Auth import error wording. *)
  let store = Credential.create_store () in
  (match Auth_login.import_text store "not json" with
   | Error message -> check "auth import json" (message = "Expected a valid JSON string")
   | Ok _ -> failwith "auth import accepted");
  (match Auth_login.import_text store "{}" with
   | Error message -> check "auth import array" (message = "Expected array")
   | Ok _ -> failwith "auth import object accepted");
  print_endline "test_cli2b ok"
