(* codemode executor: compile/search/tool-runtime/repl/job/agents,
   aligned with packages/codemode + core codemode semantics *)
open Ocaml_opencode_lib

let entries =
  [
    {
      Codemode_exec.path = "read";
      description = "Read a file";
      signature = "tools.read(input: { path: string }): Promise<string>";
      freeform = false;
      parameters = [];
      namespace_description = [];
      input_schema = None;
      output_schema = None;
      pinned = false;
    };
    {
      Codemode_exec.path = "github.get_issue";
      description = "Get a GitHub issue";
      signature = "tools.github.get_issue(input: { id: number }): Promise<object>";
      freeform = false;
      parameters = [];
      namespace_description = [];
      input_schema = None;
      output_schema = None;
      pinned = false;
    };
    {
      Codemode_exec.path = "github.list_issues";
      description = "List GitHub issues";
      signature = "tools.github.list_issues(input: {}): Promise<array>";
      freeform = false;
      parameters = [];
      namespace_description = [];
      input_schema = None;
      output_schema = None;
      pinned = false;
    };
  ]

let handler =
  {
    Codemode_exec.call_tool =
      (fun path _input ->
        match path with
        | "read" -> Ok (Message.String "file-content")
        | "github.get_issue" ->
            Ok (Message.Object [ ("title", Message.String "bug") ])
        | _ -> Ok Message.Null);
    agents =
      Some
        {
          Codemode_exec.agent =
            (fun _ -> Ok (Message.String "agent-result"));
          llm = (fun _ -> Ok (Message.String "llm-result"));
          agent_start =
            (fun _ -> Ok (Message.Object [ ("id", Message.String "w1") ]));
          worker =
            (fun op _ ->
              Ok (Message.String ("worker-" ^ op)));
        };
  }

let value_of = function
  | Codemode_exec.Success { value; _ } -> value
  | Codemode_exec.Failure { error; _ } ->
      failwith ("expected success: " ^ error.kind ^ " " ^ error.message)

let () =
  let host = Codemode_exec.spawn ~entries ~handler () in
  (* compile *)
  assert (Codemode_exec.compile host "return 1" = Ok ());
  (match Codemode_exec.compile host "return (" with
  | Error d -> assert (d.kind = "ParseError")
  | Ok () -> assert false);
  (* plain execute, final expression, sessionID, logs *)
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1" "1 + 2")
    = Message.Int 3);
  assert (
    value_of (Codemode_exec.execute host ~session_id:"ses_1" "return sessionID")
    = Message.String "ses_1");
  (match
     Codemode_exec.execute host ~session_id:"ses_1"
       "console.log('hi'); return 7"
   with
  | Codemode_exec.Success { logs; _ } -> assert (logs = [ "hi" ])
  | _ -> assert false);
  (* tool call + search *)
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1"
         "return await tools.read({ path: 'x' })")
    = Message.String "file-content");
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1"
         "const r = await search('github issue'); return r.items.length > 0")
    = Message.Bool true);
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1"
         "const r = await search({ namespace: 'github' }); return r.items.length")
    = Message.Int 2);
  (* unknown tool diagnostic with suggestion *)
  (match
     Codemode_exec.execute host ~session_id:"ses_1"
       "return await tools.reed({})"
   with
  | Codemode_exec.Failure { error; _ } ->
      assert (error.kind = "UnknownTool");
      assert (error.suggestions = [ "Use search to find available tools." ])
  | _ -> assert false);
  (* namespace not callable *)
  (match
     Codemode_exec.execute host ~session_id:"ses_1"
       "return await tools.github({})"
   with
  | Codemode_exec.Failure { error; _ } -> assert (error.kind = "UnknownTool")
  | _ -> assert false);
  (* input blocks *)
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1"
         "// @input: readme <<'END'\nhello\nEND\nreturn inputs.readme")
    = Message.String "hello");
  (* no timers *)
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1"
         "return typeof setTimeout")
    = Message.String "undefined");
  (* agents mode *)
  let agents_mode = { Codemode.plain_mode with agents = true } in
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1" ~mode:agents_mode
         "return await llm('classify')")
    = Message.String "llm-result");
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1" ~mode:agents_mode
         "const w = await agent.start({}); return await w.ask('hi')")
    = Message.String "worker-ask");
  (* repl persistence + redeclaration + snapshot/restore *)
  let repl_mode = { Codemode.plain_mode with repl = true } in
  ignore
    (Codemode_exec.execute host ~session_id:"ses_repl" ~mode:repl_mode
       "let count = 41; function inc() { return ++count }");
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_repl" ~mode:repl_mode
         "return inc()")
    = Message.Int 42);
  ignore
    (Codemode_exec.execute host ~session_id:"ses_repl" ~mode:repl_mode
       "let count = 100");
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_repl" ~mode:repl_mode
         "return count")
    = Message.Int 100);
  let snap = Codemode_exec.snapshot host ~session_id:"ses_repl" in
  let snap = Codemode_exec.snapshot_of_json (Codemode_exec.snapshot_to_json snap) in
  Codemode_exec.drop_session host ~session_id:"ses_repl";
  Codemode_exec.restore host snap;
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_repl" ~mode:repl_mode
         "return count")
    = Message.Int 100);
  assert (List.mem "count" (Codemode_exec.bindings host ~session_id:"ses_repl"));
  (* job background + wait *)
  let full_mode = { Codemode.plain_mode with full = true } in
  (match
     Codemode_exec.execute_tool host ~session_id:"ses_1" ~mode:full_mode
       (Message.Object
          [
            ("code", Message.String "return 9");
            ("background", Message.Bool true);
          ])
   with
  | Ok (text, Some job_id, _) ->
      assert (text = Codemode_exec.started_text ~wait:false job_id);
      (match Codemode_exec.wait_job job_id with
      | Some outcome -> assert (value_of outcome = Message.Int 9)
      | None -> assert false)
  | _ -> assert false);
  (* execute tool registration through tool_loop *)
  Codemode_exec.register ~session_id:"ses_loop" ~mode:Codemode.plain_mode host;
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_loop" ()
  in
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c1" ~name:"execute"
         (Message.Object [ ("code", Message.String "return 5") ]))
  in
  (match settled.outcome with
  | Tool_loop.Completed { output = Some (Message.String "5"); _ } -> ()
  | _ -> assert false);
  Codemode_exec.unregister ~session_id:"ses_loop";
  (* maxToolCalls *)
  let limited =
    Codemode_exec.spawn ~entries ~handler
      ~limits:{ Codemode_exec.no_limits with max_tool_calls = Some 1 }
      ()
  in
  (match
     Codemode_exec.execute limited ~session_id:"ses_1"
       "await tools.read({}); return await tools.read({})"
   with
  | Codemode_exec.Failure { error; _ } ->
      assert (error.kind = "ToolCallLimitExceeded")
  | _ -> assert false);
  Codemode_exec.shutdown limited;
  Codemode_exec.shutdown host;
  print_endline "test_codemode_exec ok"
