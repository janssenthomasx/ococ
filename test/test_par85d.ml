(* par85d: remaining-tools parity — namespace decode/gates,
   input/output schemas, automation View, artifact folder source,
   MCP content shaping, structured_output, request_secret and
   classify decode. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let obj fields = Message.Object fields
let str value = Message.String value

let decode_issues path input =
  match Tool_namespace.find_path path with
  | Some definition -> (
      match Tool_namespace.decode definition input with
      | Ok () -> []
      | Error issues -> issues)
  | None -> failwith ("no definition " ^ path)

let has_issue path input field =
  List.mem_assoc field (decode_issues path input)

let schema_json schemas name =
  match List.assoc_opt name schemas with
  | Some schema -> Json.to_string (Tool_loop.json_of_message schema)
  | None -> failwith ("no schema " ^ name)

let contains haystack needle =
  let len = String.length needle in
  let rec go i =
    i + len <= String.length haystack
    && (String.sub haystack i len = needle || go (i + 1))
  in
  go 0

let () =
  (* --- namespace input decode --- *)
  check "rename empty title"
    (has_issue "opencode.session.rename"
       (obj [ ("title", str "") ]) "title");
  check "rename bad session"
    (has_issue "opencode.session.rename"
       (obj [ ("sessionID", str "x"); ("title", str "t") ]) "sessionID");
  check "rename ok"
    (decode_issues "opencode.session.rename"
       (obj [ ("title", str " t ") ])
     = []);
  check "models limit low"
    (has_issue "opencode.models" (obj [ ("limit", Message.Int 0) ]) "limit");
  check "models limit high"
    (has_issue "opencode.models" (obj [ ("limit", Message.Int 101) ]) "limit");
  check "models offset neg"
    (has_issue "opencode.models" (obj [ ("offset", Message.Int (-1)) ])
       "offset");
  check "session create empty prompt"
    (has_issue "opencode.session.create" (obj [ ("prompt", str "") ])
       "prompt");
  check "session prompt empty text"
    (has_issue "opencode.session.prompt"
       (obj [ ("sessionID", str "ses_1"); ("text", str "") ]) "text");
  check "search offset neg"
    (has_issue "opencode.session.search" (obj [ ("offset", Message.Int (-1)) ])
       "offset");
  check "read message pattern"
    (has_issue "opencode.session.read"
       (obj [ ("sessionID", str "ses_1"); ("messageID", str "x") ])
       "messageID");
  check "forward port bounds"
    (has_issue "machine.forward"
       (obj
          [
            ( "from",
              obj [ ("machine", str "gpu"); ("port", Message.Int 0) ] );
            ("to", obj [ ("machine", str "pro"); ("port", Message.Int 80) ]);
          ])
       "from.port");
  check "forward machine pattern"
    (has_issue "machine.forward"
       (obj
          [
            ( "from",
              obj [ ("machine", str "GPU"); ("port", Message.Int 80) ] );
            ("to", obj [ ("machine", str "pro"); ("port", Message.Int 80) ]);
          ])
       "from.machine");
  check "artifact files non-string"
    (has_issue "opencode.artifact_create"
       (obj
          [
            ("title", str "t");
            ("files", obj [ ("index.html", Message.Int 1) ]);
          ])
       "files.index.html");
  check "artifact visibility enum"
    (has_issue "opencode.artifact_create"
       (obj [ ("title", str "t"); ("visibility", str "friends") ])
       "visibility");
  check "artifact id pattern"
    (has_issue "opencode.artifact_read" (obj [ ("id", str "x") ]) "id");
  check "automation name empty"
    (has_issue "automation.create"
       (obj
          [
            ("name", str "");
            ( "trigger",
              obj [ ("type", str "every"); ("every", str "1 hour") ] );
            ( "action",
              obj [ ("type", str "shell"); ("command", str "ls") ] );
          ])
       "name");
  check "automation trigger union"
    (has_issue "automation.create"
       (obj
          [
            ("name", str "n");
            ("trigger", obj [ ("type", str "whenever") ]);
            ( "action",
              obj [ ("type", str "shell"); ("command", str "ls") ] );
          ])
       "trigger.type");
  check "automation action target"
    (has_issue "automation.create"
       (obj
          [
            ("name", str "n");
            ( "trigger",
              obj [ ("type", str "every"); ("every", str "1 hour") ] );
            ( "action",
              obj
                [
                  ("type", str "prompt");
                  ("prompt", str "hi");
                  ("to", obj [ ("session", str "nope") ]);
                ] );
          ])
       "action.to.session");
  check "automation update expires false ok"
    (decode_issues "automation.update"
       (obj [ ("id", str "aut_1"); ("expires", Message.Bool false) ])
     = []);
  check "automation id pattern"
    (has_issue "automation.pause" (obj [ ("id", str "x") ]) "id");

  (* --- local environment gates --- *)
  let enabled path ~local ~local_id =
    match Tool_namespace.find_path path with
    | Some definition ->
        Tool_namespace.enabled ~local ~local_id Tool_namespace.all_gates
          definition
    | None -> false
  in
  check "move needs local"
    (enabled "opencode.session.move" ~local:true ~local_id:false
    && not (enabled "opencode.session.move" ~local:false ~local_id:true));
  check "worktree needs local"
    (not (enabled "opencode.worktree_create" ~local:false ~local_id:true));
  check "cross-session needs local"
    (not (enabled "opencode.session.create" ~local:false ~local_id:true)
    && not (enabled "opencode.session.prompt" ~local:false ~local_id:true));
  check "machine needs local id"
    (enabled "machine.list" ~local:false ~local_id:true
    && not (enabled "machine.list" ~local:true ~local_id:false));
  check "automation needs local id"
    (enabled "automation.list" ~local:false ~local_id:true
    && not (enabled "automation.list" ~local:true ~local_id:false));

  (* --- schemas --- *)
  let input name = schema_json Runner_provider.tool_schemas name in
  let output name = schema_json Runner_provider.tool_output_schemas name in
  check "artifact files record"
    (contains (input "opencode_artifact_create")
       {|"additionalProperties":{"type":"string"}|});
  check "artifact visibility enum schema"
    (contains (input "opencode_artifact_create") {|"public"|});
  check "models bounds schema"
    (contains (input "opencode_models") {|"maximum":100|});
  check "forward port schema"
    (contains (input "machine_forward") {|"maximum":65535|});
  check "automation trigger union schema"
    (contains (input "automation_create") {|"const":"event"|});
  check "automation action union schema"
    (contains (input "automation_create") {|"const":"shell"|});
  check "request_secret pattern schema"
    (contains (input "request_secret") {|^[A-Z_][A-Z0-9_]*$|}
    && contains (input "request_secret") {|"maxLength":128|});
  check "media start minLength"
    (contains (input "generate_video") {|"minLength":1|});
  List.iter
    (fun name ->
      check ("output schema " ^ name)
        (List.mem_assoc name Runner_provider.tool_output_schemas))
    [
      "generate_image";
      "generate_video";
      "opencode_session_rename";
      "opencode_session_move";
      "opencode_worktree_create";
      "opencode_worktree_list";
      "opencode_worktree_remove";
      "opencode_models";
      "opencode_session_create";
      "opencode_session_prompt";
      "opencode_session_search";
      "opencode_session_read";
      "opencode_session_interrupt";
      "opencode_artifact_create";
      "opencode_artifact_read";
      "opencode_artifact_update";
      "opencode_artifact_delete";
      "opencode_list_mcp_resources";
      "opencode_read_mcp_resource";
      "opencode_list_mcp_events";
      "machine_list";
      "machine_copy";
      "machine_move";
      "machine_forward";
      "machine_unforward";
      "automation_create";
      "automation_update";
      "automation_pause";
      "automation_resume";
      "automation_list";
      "automation_delete";
    ];
  check "automation view output fields"
    (contains (output "automation_create") {|"nextDueAt"|});

  (* --- automation View --- *)
  let item =
    Json.Object
      [
        ("id", Json.String "aut_1");
        ("name", Json.String "n");
        ( "trigger",
          Json.Object
            [ ("type", Json.String "every"); ("every", Json.String "1 hour") ]
        );
        ("tz", Json.String "Asia/Shanghai");
        ( "action",
          Json.Object
            [ ("type", Json.String "prompt"); ("prompt", Json.String "hi") ] );
        ("status", Json.String "active");
        ("nextDueAt", Json.Number "1767225600000");
        ("expires", Json.Number "1767225600000");
        ("timeout", Json.String "10 minutes");
        ("runCount", Json.Number "2");
        ("projectID", Json.String "proj");
        ("sessionID", Json.String "ses_1");
        ("directory", Json.String "/tmp");
        ( "time",
          Json.Object
            [ ("created", Json.Number "1"); ("updated", Json.Number "2") ] );
      ]
  in
  let view = Tool_namespace_wire.automation_view item in
  let view_text = Json.to_string view in
  check "view time string tz"
    (contains view_text {|"nextDueAt":"2026-01-01T08:00:00.000+08:00"|});
  check "view no info extras"
    (not (contains view_text "projectID")
    && not (contains view_text "\"directory\"")
    && not (contains view_text "\"time\""));
  check "view action to filled"
    (contains view_text {|"to":{"session":"ses_1"}|});
  let summary =
    Tool_namespace.automation_summary (Tool_loop.message_of_json view)
  in
  check "summary next/expires"
    (contains summary "next 2026-01-01T08:00:00.000+08:00"
    && contains summary "expires 2026-01-01T08:00:00.000+08:00"
    && contains summary "timeout 10 minutes");

  (* --- artifact folder source --- *)
  let tmp = Filename.temp_file "par85d" "" in
  Sys.remove tmp;
  Unix.mkdir tmp 0o755;
  let write path content =
    let oc = open_out_bin (Filename.concat tmp path) in
    output_string oc content;
    close_out oc
  in
  Unix.mkdir (Filename.concat tmp "dist") 0o755;
  Unix.mkdir (Filename.concat tmp "dist/assets") 0o755;
  Unix.mkdir (Filename.concat tmp "dist/node_modules") 0o755;
  write "dist/artifact.json"
    {|{"assets":"assets","server":"server.js","bindings":[{"migrations":["migrations"]}]}|};
  write "dist/assets/index.html" "<h1>hi</h1>";
  write "dist/assets/.hidden" "secret";
  write "dist/server.js" "serve";
  write "dist/unlisted.txt" "nope";
  Unix.mkdir (Filename.concat tmp "dist/migrations") 0o755;
  write "dist/migrations/001.sql" "create";
  write "dist/node_modules/pkg.js" "dep";
  let env : Tool_namespace_wire.env =
    {
      session_id = "ses_test";
      store = Session_store.create_store ();
      deep = Session_deep.make_state ();
      agents = Agent.registry_of (Agent.builtins ~home:tmp ());
      catalog = [];
      project_id = "proj";
      directory = tmp;
      home = tmp;
      gates = Tool_namespace.all_gates;
      persist = (fun _ -> ());
      deliver_prompt = (fun ~session_id:_ ~text:_ ~delivery:_ ~origin:_ -> ());
      interrupt_session = (fun _ -> ());
      worktree =
        (fun () ->
          ( {
              Worktree.store = Worktree.store_create ();
              local = true;
              load_settings =
                (fun _ -> Ok (Worktree.default_settings ~data_dir:tmp
                                ~project_id:"proj"));
              on_updated = (fun _ -> ());
            },
            { Worktree.id = "proj"; worktree = tmp; start_command = None } ));
      server_state = Server_gap.make_state ~directory:tmp ~project_id:"proj" ();
      mcp =
        (fun () ->
          Mcp_wiring.of_config ~directory:tmp ~version:"test"
            ~credentials:(Credential.create_store ()) Config.empty);
    }
  in
  (match Tool_namespace_wire.read_folder env "dist" with
   | Error message -> failwith ("read_folder: " ^ message)
   | Ok files ->
       let paths = List.map fst files in
       check "manifest declared only"
         (List.mem "artifact.json" paths
         && List.mem "assets/index.html" paths
         && List.mem "server.js" paths
         && List.mem "migrations/001.sql" paths
         && not (List.mem "unlisted.txt" paths)
         && not (List.mem "assets/.hidden" paths)
         && not (List.mem "node_modules/pkg.js" paths)));
  write "plain.txt" "x";
  (match Tool_namespace_wire.read_folder env "plain.txt" with
   | Error message ->
       check "non-folder wording" (message = "plain.txt is not a folder")
   | Ok _ -> check "non-folder wording" false);
  (match Tool_namespace_wire.read_folder env "missing" with
   | Error message ->
       check "missing folder wording" (message = "Unable to read missing")
   | Ok _ -> check "missing folder wording" false);
  Unix.symlink "plain.txt" (Filename.concat tmp "dist/assets/link.txt");
  (match Tool_namespace_wire.read_folder env "dist" with
   | Error message ->
       check "symlink refusal"
         (message
          = "Can't publish assets/link.txt: symlinks and special files \
             aren't published")
   | Ok _ -> check "symlink refusal" false);

  (* --- structured_output: content only --- *)
  let context =
    Tool_loop.make_context ~session_id:"ses_test" ~cwd:tmp
      ~structured_output:(fun _ -> Ok "Result recorded and returned to the script.")
      ()
  in
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c1" ~name:"structured_output" (obj []))
  in
  (match settled.outcome with
   | Tool_loop.Completed { output; _ } ->
       check "structured_output no output" (output = None)
   | _ -> check "structured_output no output" false);

  (* --- media decode via dispatch --- *)
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c2" ~name:"generate_image"
         (obj [ ("prompt", str "") ]))
  in
  (match settled.outcome with
   | Tool_loop.Failed error ->
       check "empty prompt invalid arguments"
         (contains error.message "Invalid arguments")
   | _ -> check "empty prompt invalid arguments" false);
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c3" ~name:"generate_video"
         (obj [ ("prompt", str "x"); ("start", str "") ]))
  in
  (match settled.outcome with
   | Tool_loop.Failed error ->
       check "empty start invalid arguments"
         (contains error.message "Invalid arguments")
   | _ -> check "empty start invalid arguments" false);

  (* --- request_secret decode + cancelled metadata --- *)
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c4" ~name:"request_secret"
         (obj [ ("name", str "lower") ]))
  in
  (match settled.outcome with
   | Tool_loop.Failed error ->
       check "secret name pattern"
         (contains error.message "Invalid arguments")
   | _ -> check "secret name pattern" false);
  (match
     Tool_hooks.Env_secret.execute_with_metadata
       ~authorize:(fun _ -> true)
       ~list:(fun () -> [])
       ~ask:(fun _ -> Tool_hooks.Env_secret.Cancelled (Some "cancelled"))
       { Tool_hooks.Env_secret.name = "TOKEN"; reason = None; scope = None }
   with
   | Error (_, Some metadata) ->
       check "secret cancelled metadata"
         (contains (Json.to_string metadata) {|"cancelled":true|})
   | _ -> check "secret cancelled metadata" false);
  (match
     Tool_hooks.Env_secret.execute_with_metadata
       ~authorize:(fun _ -> true)
       ~list:(fun () -> [])
       ~ask:(fun _ ->
         Tool_hooks.Env_secret.Answered
           { status = "skipped"; scope = None })
       { Tool_hooks.Env_secret.name = "TOKEN"; reason = None; scope = None }
   with
   | Error (_, Some metadata) ->
       check "secret skipped metadata"
         (contains (Json.to_string metadata) {|"skipped":true|})
   | _ -> check "secret skipped metadata" false);

  (* --- classify decode --- *)
  (match
     Tool_cd_classify.Classify.decode_issues
       (obj [ ("questions", Message.Array []) ])
   with
   | Error issues ->
       check "classify missing input"
         (List.assoc_opt "input" issues = Some "Missing key")
   | Ok _ -> check "classify missing input" false);
  (match
     Tool_cd_classify.Classify.decode_issues
       (obj
          [
            ("input", str "x");
            ( "questions",
              Message.Array
                [
                  obj
                    [
                      ("type", str "choice");
                      ("name", str "q");
                      ("instructions", str "pick");
                      ( "choices",
                        Message.Array
                          [ obj [ ("value", Message.Int 3); ("extra", str "y") ] ]
                      );
                      ("bogus", str "strip me");
                    ];
                ] );
          ])
   with
   | Ok payload ->
       let text = Json.to_string (Tool_loop.json_of_message payload) in
       check "classify strips excess"
         (not (contains text "bogus") && not (contains text "extra"))
   | Error _ -> check "classify strips excess" false);

  print_endline "test_par85d ok"
