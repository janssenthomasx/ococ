(* codemode executor: OCaml programs in-process; JS/TS programs get
   the migration error (JS host deleted). compile/search/tool-runtime/
   job, aligned with packages/codemode + core codemode semantics *)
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

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let migration_failure = function
  | Codemode_exec.Failure { error; _ } ->
      assert (contains error.message "JS/TS codemode program is not supported");
      assert (contains error.message "Migrate the program to OCaml codemode")
  | Codemode_exec.Success _ -> assert false

let () =
  let host = Codemode_exec.spawn ~entries ~handler () in
  (* compile: OCaml ok / parse error; JS is the migration error *)
  assert (Codemode_exec.compile host "let x = 1 in return x" = Ok ());
  (match Codemode_exec.compile host "let x = (1 in return x" with
  | Error d -> assert (d.kind = "ParseError")
  | Ok () -> assert false);
  (match Codemode_exec.compile host "return 1" with
  | Error d ->
      assert (contains d.message "JS/TS codemode program is not supported")
  | Ok () -> assert false);
  (* plain execute, session_id, logs *)
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1" "let x = 1 + 2 in return x")
    = Message.Int 3);
  assert (
    value_of (Codemode_exec.execute host ~session_id:"ses_1" "return session_id")
    = Message.String "ses_1");
  (match
     Codemode_exec.execute host ~session_id:"ses_1"
       "let _x = log \"hi\" in return 7"
   with
  | Codemode_exec.Success { logs; _ } -> assert (logs = [ "hi" ])
  | _ -> assert false);
  (* JS/TS programs never run: migration error *)
  migration_failure
    (Codemode_exec.execute host ~session_id:"ses_1" "return 1 + 2");
  migration_failure
    (Codemode_exec.execute host ~session_id:"ses_1"
       "const r = await tools.read({ path: 'x' }); return r");
  (* tool call + search *)
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1"
         "let r = tools.read { path = \"x\" } in return r")
    = Message.String "file-content");
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1"
         "let r = search \"github issue\" in return (List.length r.items > 0)")
    = Message.Bool true);
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1"
         "let r = search {|{\"namespace\":\"github\"}|} in return (List.length r.items)")
    = Message.Int 2);
  (* unknown tool diagnostic *)
  (match
     Codemode_exec.execute host ~session_id:"ses_1"
       "let r = tools.reed {|{}|} in return r"
   with
  | Codemode_exec.Failure { error; _ } ->
      assert (contains error.message "Unknown tool 'reed'")
  | _ -> assert false);
  (* namespace not callable *)
  (match
     Codemode_exec.execute host ~session_id:"ses_1"
       "let r = tools.github {|{}|} in return r"
   with
  | Codemode_exec.Failure { error; _ } ->
      assert (contains error.message "is not callable, it is a namespace")
  | _ -> assert false);
  (* input blocks *)
  assert (
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1"
         "// @input: readme <<'END'\nhello\nEND\nlet x = inputs.readme in return x")
    = Message.String "hello");
  (* no timers / host globals in the OCaml evaluator *)
  (match
     Codemode_exec.execute host ~session_id:"ses_1"
       "let x = setTimeout in return x"
   with
  | Codemode_exec.Failure _ -> ()
  | Codemode_exec.Success _ -> assert false);
  (* agents globals were JS-only: migration error, never a spawn *)
  let agents_mode = { Codemode.plain_mode with agents = true } in
  migration_failure
    (Codemode_exec.execute host ~session_id:"ses_1" ~mode:agents_mode
       "return await llm('classify')");
  migration_failure
    (Codemode_exec.execute host ~session_id:"ses_1" ~mode:agents_mode
       "const w = await agent.start({}); return await w.ask('hi')");
  (* repl bindings were JS-host state: JS repl programs migrate, and
     snapshots are empty (OCaml programs are fresh each call) *)
  let repl_mode = { Codemode.plain_mode with repl = true } in
  migration_failure
    (Codemode_exec.execute host ~session_id:"ses_repl" ~mode:repl_mode
       "let count = 41; function inc() { return ++count }");
  let snap = Codemode_exec.snapshot host ~session_id:"ses_repl" in
  let snap =
    Codemode_exec.snapshot_of_json (Codemode_exec.snapshot_to_json snap)
  in
  assert (snap.bindings = Message.Object []);
  Codemode_exec.drop_session host ~session_id:"ses_repl";
  Codemode_exec.restore host snap;
  assert (Codemode_exec.bindings host ~session_id:"ses_repl" = []);
  (* job background + wait (OCaml program through the journal) *)
  let full_mode = { Codemode.plain_mode with full = true } in
  (match
     Codemode_exec.execute_tool host ~session_id:"ses_1" ~mode:full_mode
       (Message.Object
          [
            ("code", Message.String "let x = 9 in return x");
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
         (Message.Object [ ("code", Message.String "let x = 5 in return x") ]))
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
       "let a = tools.read {|{}|} in let b = tools.read {|{}|} in return b"
   with
  | Codemode_exec.Failure { error; _ } ->
      assert (contains error.message "Tool call limit of 1 exceeded")
  | _ -> assert false);
  Codemode_exec.shutdown limited;
  Codemode_exec.shutdown host;
  print_endline "test_codemode_exec ok"
