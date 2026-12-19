(* execute + structured_output in the model tool table:
   Tool.snapshot definitions (direct sorted, execute last, full
   pinned codemode-only, execute-denied direct fallback) and
   structured_output visibility/settlement
   (tool/plugin/codemode-agents.ts). *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("assert failed: " ^ name)
let names tools =
  List.map (fun (tool : Provider_openai.tool) -> tool.name) tools

let schema =
  Message.Object
    [
      ("type", Message.String "object");
      ( "properties",
        Message.Object
          [ ("answer", Message.Object [ ("type", Message.String "integer") ]) ]
      );
      ("required", Message.Array [ Message.String "answer" ]);
    ]

let child_with_schema () =
  let store = Session_store.create_store () in
  let parent =
    match Session_store.create store ~title:"parent" () with
    | Ok session -> session
    | Error _ -> failwith "parent"
  in
  let child =
    match
      Session_store.create store ~parentID:parent.Session.id
        ~agent:"general" ~title:"child" ()
    with
    | Ok session -> session
    | Error _ -> failwith "child"
  in
  child.metadata <-
    Some
      [
        ( "codemodeAgent",
          Json.Object
            [
              ("childID", Json.String child.id);
              ("structured", Json.Bool true);
              ("kind", Json.String "agent");
              ( "schema",
                Json.Object
                  [
                    ("type", Json.String "object");
                    ( "properties",
                      Json.Object
                        [
                          ( "answer",
                            Json.Object [ ("type", Json.String "integer") ] );
                        ] );
                    ("required", Json.Array [ Json.String "answer" ]);
                  ] );
              ("wrapped", Json.Bool false);
            ] );
      ];
  child

let () =
  (* Plain snapshot: direct sorted, execute appended, no
     structured_output without a schema child. *)
  let plain = (Lazy.force Runner_provider.default_tools) in
  check "plain names"
    (names plain
    = [ "edit"; "glob"; "grep"; "patch"; "question"; "read"; "shell";
        "skill"; "subagent"; "webfetch"; "write"; "execute" ]);
  let execute = List.nth plain (List.length plain - 1) in
  check "execute description"
    (String.length execute.description > 0
    && execute.description
       = (match List.find_opt (fun (n, _, _) -> n = "execute") Tool_wire.overrides with Some (_, d, _) -> d | None -> ""));
  (match execute.input_schema with
   | Message.Object fields ->
       check "execute required code"
         (List.assoc_opt "required" fields
         = Some (Message.Array [ Message.String "code" ]));
       (match List.assoc_opt "properties" fields with
        | Some (Message.Object properties) ->
            check "plain no timeout/background"
              (List.assoc_opt "timeout" properties = None
              && List.assoc_opt "background" properties = None)
        | _ -> check "execute properties" false)
   | _ -> check "execute schema object" false);

  (* Full codemode: pinned tools leave the direct table, execute
     gains timeout/background inputs. *)
  let full_mode = { Codemode.plain_mode with full = true } in
  let full = Runner_provider.model_tools ~mode:full_mode () in
  check "full names"
    (names full = [ "cancel"; "question"; "skill"; "subagent"; "execute" ]);
  let full_execute = List.nth full (List.length full - 1) in
  (match full_execute.input_schema with
   | Message.Object fields -> (
       match List.assoc_opt "properties" fields with
       | Some (Message.Object properties) ->
           check "full timeout/background"
             (List.assoc_opt "timeout" properties <> None
             && List.assoc_opt "background" properties <> None)
       | _ -> check "full properties" false)
   | _ -> check "full schema object" false);

  (* Policy denying execute: no execute, codemode tools direct. *)
  let denied =
    Runner_provider.model_tools ~mode:full_mode ~execute_denied:true ()
  in
  check "denied names"
    (names denied
    = List.sort String.compare
        ([ "cancel"; "edit"; "patch"; "question"; "read"; "shell"; "skill";
           "subagent"; "write" ]
        @ List.map Tool_namespace.effective_name
            Tool_namespace.definitions));

  (* structured_output joins direct tools with the child's schema. *)
  let with_structured =
    Runner_provider.model_tools ~structured_schema:schema ()
  in
  check "structured names"
    (names with_structured
    = [ "edit"; "glob"; "grep"; "patch"; "question"; "read"; "shell";
        "skill"; "structured_output"; "subagent"; "webfetch"; "write";
        "execute" ]);
  let structured =
    List.find
      (fun (tool : Provider_openai.tool) -> tool.name = "structured_output")
      with_structured
  in
  check "structured schema" (structured.input_schema = schema);
  check "structured description"
    (structured.description = Runner_provider.structured_output_description);

  (* Settlement through Tool_loop with the marker handler. *)
  let child = child_with_schema () in
  check "expected output"
    (Codemode_agents_wire.expected_output child <> None);
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:child.id
      ~structured_output:
        (Codemode_agents_wire.structured_output_handler child)
      ()
  in
  let ok_call =
    Tool_loop.call ~id:"call_1" ~name:"structured_output"
      (Message.Object [ ("answer", Message.Int 42) ])
  in
  (match (Tool_loop.execute_call context ok_call).outcome with
   | Tool_loop.Completed { content = [ Message.ToolText { text } ]; _ } ->
       check "structured ok text"
         (text = "Result recorded and returned to the script.")
   | _ -> check "structured ok" false);
  let bad_call =
    Tool_loop.call ~id:"call_2" ~name:"structured_output"
      (Message.Object [ ("answer", Message.String "no") ])
  in
  (match (Tool_loop.execute_call context bad_call).outcome with
   | Tool_loop.Failed error ->
       check "structured mismatch wording"
         (String.length error.message > 50
         && String.sub error.message 0 44
            = "The result does not match the required schem")
   | _ -> check "structured mismatch" false);

  (* No expected output, and inside execute: original failures. *)
  let plain_context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_plain" ()
  in
  (match (Tool_loop.execute_call plain_context ok_call).outcome with
   | Tool_loop.Failed error ->
       check "structured no-expected wording"
         (error.message
         = "structured_output only works in an agent started by a Code Mode script with a schema.")
   | _ -> check "structured no-expected" false);
  let codemode_context = { context with Tool_loop.codemode = true } in
  (match (Tool_loop.execute_call codemode_context ok_call).outcome with
   | Tool_loop.Failed error ->
       check "structured inside execute wording"
         (error.message
         = "structured_output must be called directly, not inside execute.")
   | _ -> check "structured inside execute" false);

  (* execute settles through the registered host. *)
  let host =
    Codemode_exec.spawn
      ~entries:(Codemode_exec.registry_entries ())
      ~handler:(Codemode_exec.registry_handler plain_context)
      ()
  in
  Codemode_exec.register ~session_id:"ses_plain" ~mode:Codemode.plain_mode
    host;
  let execute_call =
    Tool_loop.call ~id:"call_3" ~name:"execute"
      (Message.Object [ ("code", Message.String "let x = 20 + 22 in return x") ])
  in
  (match (Tool_loop.execute_call plain_context execute_call).outcome with
   | Tool_loop.Completed { content = [ Message.ToolText { text } ]; _ } ->
       check "execute result" (String.length text > 0)
   | _ -> check "execute settles" false);
  Codemode_exec.unregister ~session_id:"ses_plain";
  print_endline "test_execute_tool ok"
