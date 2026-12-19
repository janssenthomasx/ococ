(* Remaining built-ins in the model tool table: registry
   classification (codemode:false direct, full-codemode pinned),
   Tool.snapshot filtering (hidden/policy/todo/websearch/delegate),
   schemas, and dispatch for todowrite/question/webfetch/hosted. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("assert failed: " ^ name)

let names tools =
  List.map (fun (tool : Provider_openai.tool) -> tool.name) tools

let full_mode = { Codemode.plain_mode with full = true }

let () =
  (* Registry: all built-ins with original ids/actions/codemode. *)
  check "registry names"
    (Tool_loop.names
    = [
        "read"; "glob"; "grep"; "edit"; "write"; "patch"; "shell";
        "question"; "subagent"; "todowrite"; "webfetch"; "websearch";
        "skill"; "wait"; "cancel"; "request_secret"; "generate_image";
        "generate_video"; "cd"; "classify";
      ]
      @ List.map Tool_namespace.effective_name Tool_namespace.definitions);
  let codemode_of name =
    (Option.get (Tool_loop.find name)).Tool_loop.codemode
  in
  check "direct set"
    (List.for_all
       (fun name -> codemode_of name = Tool_loop.Direct)
       [
         "glob"; "grep"; "question"; "subagent"; "todowrite"; "webfetch";
         "skill"; "wait"; "cancel"; "request_secret";
       ]);
  check "full set"
    (List.for_all
       (fun name -> codemode_of name = Tool_loop.Full_codemode)
       [ "read"; "edit"; "write"; "patch"; "shell"; "websearch" ]);
  check "media codemode pinned"
    (List.for_all
       (fun name ->
         codemode_of name = Tool_loop.Codemode
         && (Option.get (Tool_loop.find name)).pinned)
       [ "generate_image"; "generate_video" ]);
  check "todo id/action"
    ((Option.get (Tool_loop.find "todowrite")).id = "opencode.tool.todo"
    && (Option.get (Tool_loop.find "write")).permission_action = "edit");

  (* Plain snapshot: direct sorted + execute; todowrite off without
     the flag, websearch hidden without an integration, patch hidden
     for non-GPT models only when a model is given. *)
  check "plain names"
    (names (Lazy.force Runner_provider.default_tools)
    = [
        "edit"; "glob"; "grep"; "patch"; "question"; "read"; "shell";
        "skill"; "subagent"; "webfetch"; "write"; "execute";
      ]);
  check "todo+websearch on"
    (names
       (Runner_provider.model_tools ~todo_enabled:true ~websearch:true ())
    = [
        "edit"; "glob"; "grep"; "patch"; "question"; "read"; "shell";
        "skill"; "subagent"; "todowrite"; "webfetch"; "websearch"; "write";
        "execute";
      ]);
  check "gpt hides edit/write"
    (names
       (Runner_provider.model_tools ~model:("gpt-5", "gpt-5") ())
    = [
        "glob"; "grep"; "patch"; "question"; "read"; "shell"; "skill";
        "subagent"; "webfetch"; "execute";
      ]);
  check "non-gpt hides patch"
    (not
       (List.mem "patch"
          (names
             (Runner_provider.model_tools
                ~model:("claude-sonnet-4-5", "claude-sonnet-4-5") ()))));
  check "delegate off hides subagent"
    (not
       (List.mem "subagent"
          (names (Runner_provider.model_tools ~delegate:false ()))));
  check "denied action hides write+edit+patch"
    (names
       (Runner_provider.model_tools ~denied_actions:[ "edit" ] ())
    = [
        "glob"; "grep"; "question"; "read"; "shell"; "skill"; "subagent";
        "webfetch"; "execute";
      ]);
  check "hidden param"
    (not
       (List.mem "question"
          (names (Runner_provider.model_tools ~hidden:[ "question" ] ()))));

  (* Full codemode: pinned leave direct, glob/grep/webfetch hidden
     by model policy, direct built-ins stay, execute last. *)
  check "full names"
    (names
       (Runner_provider.model_tools ~mode:full_mode ~todo_enabled:true
          ~websearch:true ())
    = [ "cancel"; "question"; "skill"; "subagent"; "todowrite"; "execute" ]);
  (* Execute denied: everything direct again, no execute. *)
  check "denied names"
    (names
       (Runner_provider.model_tools ~mode:full_mode ~execute_denied:true
          ~todo_enabled:true ~websearch:true ())
    = List.sort String.compare
        ([
           "cancel"; "edit"; "patch"; "question"; "read"; "shell"; "skill";
           "subagent"; "todowrite"; "websearch"; "write";
         ]
        @ List.map Tool_namespace.effective_name
            Tool_namespace.definitions));

  (* Schemas carry the original field descriptions. *)
  let tool name =
    List.find
      (fun (t : Provider_openai.tool) -> t.name = name)
      (Runner_provider.model_tools ~todo_enabled:true ~websearch:true ())
  in
  let schema_text name = Tool_loop.json_to_string (tool name).input_schema in
  check "question schema"
    (String.length (schema_text "question") > 0
    && (tool "question").description = (match List.find_opt (fun (n, _, _) -> n = "question") Tool_wire.overrides with Some (_, d, _) -> d | None -> Tool_task.Question.description));
  check "subagent schema fields"
    (let text = schema_text "subagent" in
     List.for_all
       (fun (field, _) ->
         let needle = "\"" ^ field ^ "\"" in
         let rec contains i =
           i + String.length needle <= String.length text
           && (String.sub text i (String.length needle) = needle
              || contains (i + 1))
         in
         contains 0)
       Tool_task.Subagent.field_descriptions);
  check "webfetch schema"
    ((tool "webfetch").description = Tool_web.Webfetch.description);

  (* Codemode catalog entries: namespace tools by dotted path in
     plain mode; full adds the pinned direct tools. *)
  check "plain catalog namespace"
    (List.map
       (fun (entry : Codemode_exec.tool_entry) -> entry.path)
       (Codemode_exec.registry_entries ())
    = List.map Tool_namespace.qualified_path Tool_namespace.definitions);
  check "full catalog pinned"
    (List.map
       (fun (entry : Codemode_exec.tool_entry) -> entry.path)
       (Codemode_exec.registry_entries ~mode:full_mode ())
    = [ "read"; "edit"; "write"; "patch"; "shell"; "websearch" ]
      @ List.map Tool_namespace.qualified_path Tool_namespace.definitions);

  (* Dispatch: todowrite settles and replaces state. *)
  let allow_all =
    Permission.from_rules
      [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ] ]
  in
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test"
      ~policy:allow_all ()
  in
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c1" ~name:"todowrite"
         (Message.Object
            [
              ( "todos",
                Message.Array
                  [
                    Message.Object
                      [
                        ("content", Message.String "ship it");
                        ("status", Message.String "in_progress");
                      ];
                  ] );
            ]))
  in
  (match settled.outcome with
   | Tool_loop.Completed { content = [ Message.ToolText { text } ]; _ } ->
       check "todo content"
         (text = "Todos updated: 0/1 completed, 1 in progress. In progress: \"ship it\"")
   | _ -> check "todo completed" false);
  check "todo state" (List.length context.todo_state.current = 1);

  (* Dispatch: question through the host form hook; without one it
     settles the cancelled wording, not unknown-tool. *)
  let question_input =
    Message.Object
      [
        ( "questions",
          Message.Array
            [
              Message.Object
                [
                  ("question", Message.String "Which?");
                  ("header", Message.String "Pick");
                  ( "options",
                    Message.Array
                      [
                        Message.Object
                          [
                            ("label", Message.String "Red");
                            ("description", Message.String "warm");
                          ];
                      ] );
                ];
            ] );
      ]
  in
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c2" ~name:"question" question_input)
  in
  (match settled.outcome with
   | Tool_loop.Failed error ->
       check "question no host"
         (error.message = Tool_task.Question.cancelled_message)
   | _ -> check "question no host" false);
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test"
      ~policy:allow_all
      ~question_ask:(fun _ ->
        Tool_task.Question.Answered
          [ ("q0", Tool_task.Question.Single "Red") ])
      ()
  in
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c3" ~name:"question" question_input)
  in
  (match settled.outcome with
   | Tool_loop.Completed { content = [ Message.ToolText { text } ]; _ } ->
       check "question answered"
         (text
         = "User has answered your questions: \"Which?\"=\"Red\". You can now continue with the user's answers in mind.")
   | _ -> check "question answered" false);

  (* Dispatch: websearch/subagent hosted hooks and fallbacks. *)
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c4" ~name:"websearch"
         (Message.Object [ ("query", Message.String "ocaml") ]))
  in
  (match settled.outcome with
   | Tool_loop.Failed error ->
       check "websearch fallback"
         (error.message = "Unable to search the web for ocaml")
   | _ -> check "websearch fallback" false);
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test"
      ~policy:allow_all
      ~websearch_handler:(fun _ -> Ok ("hits", None, None))
      ~subagent_handler:(fun _ -> Ok ("launched", None, None))
      ()
  in
  List.iter
    (fun (name, expected) ->
      let settled =
        Tool_loop.execute_call context
          (Tool_loop.call ~id:"c5" ~name (Message.Object []))
      in
      match settled.outcome with
      | Tool_loop.Completed { content = [ Message.ToolText { text } ]; _ } ->
          check (name ^ " hosted") (text = expected)
      | _ -> check (name ^ " hosted") false)
    [ ("websearch", "hits"); ("subagent", "launched") ];

  (* Dispatch: webfetch invalid URL settles leaf wording. *)
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c6" ~name:"webfetch"
         (Message.Object [ ("url", Message.String "mailto:a@b.c") ]))
  in
  (match settled.outcome with
   | Tool_loop.Failed error ->
       check "webfetch invalid"
         (error.message = "URL must use http:// or https://")
   | _ -> check "webfetch invalid" false);
  print_endline "test_model_tools ok"
