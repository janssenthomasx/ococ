open Ocaml_opencode_lib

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

let read path =
  let ic = open_in_bin path in
  let buf = Buffer.create 256 in
  (try
     while true do
       Buffer.add_channel buf ic 256
     done
   with End_of_file -> ());
  close_in ic;
  Buffer.contents buf

let allow_all =
  Permission.from_rules
    [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ] ]

let obj fields = Message.Object fields
let str value = Message.String value

let completed_text settled =
  match settled.Tool_loop.outcome with
  | Tool_loop.Completed { content; _ } ->
      String.concat "\n"
        (List.filter_map
           (function Message.ToolText { text } -> Some text | _ -> None)
           content)
  | Tool_loop.Failed error -> failwith ("tool failed: " ^ error.message)
  | Tool_loop.Declined -> failwith "tool declined"

let failed_error settled =
  match settled.Tool_loop.outcome with
  | Tool_loop.Failed error -> error
  | _ -> failwith "expected failed tool"

let turn_of events =
  match Turn.complete (Turn.fold events) with
  | Ok turn -> turn
  | Error message -> failwith message

let tool_call_event id name input =
  Turn.Tool_call
    {
      id;
      name;
      namespace = None;
      input;
      providerExecuted = None;
      native = None;
    }

let finish_event =
  Turn.Finish
    {
      finish = { Turn.reason = Turn.Tool_calls; detail = None; raw = None };
      usage = None;
      native = None;
    }

let () =
  (* Registry: the built-ins in order, permission actions. *)
  assert (
    Tool_loop.names
    = [ "read"; "glob"; "grep"; "edit"; "write"; "patch"; "shell";
        "question"; "subagent"; "todowrite"; "webfetch"; "websearch";
        "skill"; "wait"; "cancel"; "request_secret"; "generate_image";
        "generate_video"; "cd"; "classify" ]
      @ List.map Tool_namespace.effective_name Tool_namespace.definitions);
  assert (
    List.map (fun (d : Tool_loop.definition) -> d.id) Tool_loop.registry
    = [
        "opencode.tool.read";
        "opencode.tool.glob";
        "opencode.tool.grep";
        "opencode.tool.edit";
        "opencode.tool.write";
        "opencode.tool.patch";
        "opencode.tool.shell";
        "opencode.tool.question";
        "opencode.tool.subagent";
        "opencode.tool.todo";
        "opencode.tool.webfetch";
        "opencode.tool.websearch";
        "opencode.tool.skill";
        "opencode.tool.wait";
        "opencode.tool.cancel";
        "opencode.tool.env-secret";
        "opencode.tool.image-generate";
        "opencode.tool.video-generate";
        "opencode.tool.cd";
        "opencode.tool.classify";
      ]
      @ List.map
          (fun (d : Tool_namespace.definition) -> d.id)
          Tool_namespace.definitions);
  assert (
    (Option.get (Tool_loop.find "write")).permission_action = "edit");
  assert (Tool_loop.find "bash" = None);
  let dir = Filename.temp_file "tool_loop" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  write (dir ^ "/a.txt") "hello needle\nsecond\n";
  let context =
    Tool_loop.make_context ~cwd:dir ~session_id:"ses_test"
      ~message_id:"msg_test" ~policy:allow_all ()
  in
  let run name input =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"call1" ~name input)
  in
  (* read dispatch + model content + settled state *)
  let settled = run "read" (obj [ ("path", str "a.txt") ]) in
  assert (contains (completed_text settled) "1: hello needle");
  (match settled.content with
   | Message.Tool tool -> (
       match tool.state with
       | Message.Completed completed ->
           assert (
             List.assoc_opt "path" completed.input = Some (str "a.txt"));
           assert (
             List.assoc_opt "truncated" (Option.get completed.metadata)
             = Some (Message.Bool false))
       | _ -> assert false)
   | _ -> assert false);
  (* tool result backfill shape *)
  let result_json = Tool_loop.tool_result_json settled in
  assert (contains (Tool_loop.json_to_string result_json) "\"type\":\"tool-result\"");
  assert (contains (Tool_loop.json_to_string result_json) "\"type\":\"text\"");
  (* glob / grep dispatch *)
  assert (contains (completed_text (run "glob" (obj [ ("pattern", str "*.txt") ]))) "a.txt");
  assert (
    contains
      (completed_text (run "grep" (obj [ ("pattern", str "needle") ])))
      "hello needle");
  (* write then edit dispatch *)
  assert (
    contains
      (completed_text
         (run "write"
            (obj [ ("path", str "b.txt"); ("content", str "one\n") ])))
      "Created file successfully: b.txt");
  assert (
    contains
      (completed_text
         (run "edit"
            (obj
               [
                 ("path", str "b.txt");
                 ("oldString", str "one");
                 ("newString", str "two");
               ])))
      "Edited b.txt (1 replacement)");
  assert (read (dir ^ "/b.txt") = "two\n");
  (* shell dispatch, exit code notice is model content *)
  assert (
    contains
      (completed_text (run "shell" (obj [ ("command", str "printf hi") ])))
      "hi");
  let shell_failed =
    run "shell" (obj [ ("command", str "printf out; exit 3") ])
  in
  assert (contains (completed_text shell_failed) "Exit code: 3");
  (* unknown tool wording *)
  let unknown = run "bash" (obj [ ("command", str "ls") ]) in
  let error = failed_error unknown in
  assert (error.type_ = "tool.execution");
  assert (
    error.message
    = "No tool named \"bash\" is currently available. Please use a tool \
       from the available tool list.");
  (* invalid arguments wording *)
  let invalid = run "read" (obj [ ("offset", str "x") ]) in
  let error = failed_error invalid in
  assert (contains error.message "Invalid arguments for tool \"read\":");
  assert (contains error.message "- path: is missing");
  assert (contains error.message "- offset: Expected an integer");
  assert (contains error.message "Update the arguments and call the tool again.");
  (* tool error stays model-visible *)
  let missing = run "read" (obj [ ("path", str "nope.txt") ]) in
  assert ((failed_error missing).type_ = "tool.execution");
  assert (contains (failed_error missing).message "File not found");
  (* provider-executed calls are not run locally *)
  let hosted =
    Tool_loop.execute_call context
      (Tool_loop.call ~provider_executed:true ~id:"h1" ~name:"read"
         (obj [ ("path", str "a.txt") ]))
  in
  assert ((failed_error hosted).type_ = "tool.result-missing");
  assert (
    (failed_error hosted).message = "Provider did not return a tool result");
  (* last step refusal *)
  let last_context =
    Tool_loop.make_context ~cwd:dir ~session_id:"ses_test" ~policy:allow_all
      ~last_step:true ()
  in
  let refused =
    Tool_loop.execute_call last_context
      (Tool_loop.call ~id:"c" ~name:"read" (obj [ ("path", str "a.txt") ]))
  in
  assert ((failed_error refused).message = "Tools are disabled on the last step.");
  (* permission: deny rule is model-visible permission.rejected *)
  let deny_context =
    Tool_loop.make_context ~cwd:dir ~session_id:"ses_test"
      ~policy:
        (Permission.from_rules
           [
             [
               {
                 Permission.action = "read";
                 resource = "*";
                 effect = Permission.Deny;
               };
             ];
           ])
      ()
  in
  let denied =
    Tool_loop.execute_call deny_context
      (Tool_loop.call ~id:"c" ~name:"read" (obj [ ("path", str "a.txt") ]))
  in
  assert ((failed_error denied).type_ = "permission.rejected");
  assert ((failed_error denied).message = "Permission denied: read");
  (* permission: ask once, then always saves the approval *)
  let asks = ref 0 in
  let ask_context =
    Tool_loop.make_context ~cwd:dir ~session_id:"ses_test"
      ~ask:(fun _ ->
        incr asks;
        (Permission.Always, None))
      ()
  in
  let read_call =
    Tool_loop.call ~id:"c" ~name:"read" (obj [ ("path", str "a.txt") ])
  in
  ignore (completed_text (Tool_loop.execute_call ask_context read_call));
  ignore (completed_text (Tool_loop.execute_call ask_context read_call));
  assert (!asks = 1);
  (* permission: reject with feedback is Corrected, model continues *)
  let corrected_context =
    Tool_loop.make_context ~cwd:dir ~session_id:"ses_test"
      ~ask:(fun _ -> (Permission.Reject, Some "use grep instead"))
      ()
  in
  let corrected = Tool_loop.execute_call corrected_context read_call in
  assert ((failed_error corrected).type_ = "permission.rejected");
  assert ((failed_error corrected).message = "use grep instead");
  (* permission: reject without feedback declines and stops the batch *)
  let decline_context =
    Tool_loop.make_context ~cwd:dir ~session_id:"ses_test"
      ~ask:(fun _ -> (Permission.Reject, None))
      ()
  in
  let batch =
    Tool_loop.execute_calls decline_context
      [
        read_call;
        Tool_loop.call ~id:"c2" ~name:"write"
          (obj [ ("path", str "c.txt"); ("content", str "x") ]);
      ]
  in
  (match batch with
   | [ first; second ] ->
       assert (first.outcome = Tool_loop.Declined);
       assert ((failed_error second).type_ = "aborted");
       assert (
         (failed_error second).message = "Tool execution interrupted");
       assert (not (Sys.file_exists (dir ^ "/c.txt")))
   | _ -> assert false);
  (* settle_turn: needs continuation, malformed input, hosted missing *)
  let turn =
    turn_of
      [
        tool_call_event "call1" "read" (obj [ ("path", str "a.txt") ]);
        Turn.Tool_input_error
          { id = "call2"; name = "grep"; namespace = None; raw = "{bad" };
        finish_event;
      ]
  in
  let step = Tool_loop.settle_turn context turn in
  assert step.needs_continuation;
  assert (not step.declined);
  assert (List.length step.settled = 2);
  let malformed = List.nth step.settled 1 in
  assert ((failed_error malformed).type_ = "tool.input-json");
  assert (contains (failed_error malformed).message "Input excerpt (first 4 of 4 characters):");
  (* multi-step loop: tool step, then final text step *)
  let script = ref 0 in
  let history_seen = ref [] in
  let loop =
    Tool_loop.run_loop context
      ~next:(fun ~step ~last_step history ->
        ignore last_step;
        history_seen := history;
        incr script;
        if step = 1 then
          Ok
            (turn_of
               [
                 tool_call_event "call1" "read"
                   (obj [ ("path", str "a.txt") ]);
                 finish_event;
               ])
        else
          Ok
            (turn_of
               [
                 Turn.Text_delta { id = "t1"; text = "done"; native = None };
                 Turn.Finish
                   {
                     finish =
                       { Turn.reason = Turn.Stop; detail = None; raw = None };
                     usage = None;
                     native = None;
                   };
               ]))
      ()
  in
  assert (loop.loop_outcome = Tool_loop.Done);
  assert (List.length loop.steps = 2);
  assert (List.length !history_seen = 1);
  let first_step = (List.hd !history_seen).result in
  assert (
    contains
      (Tool_loop.json_to_string
         (Tool_loop.tool_result_json (List.hd first_step.settled)))
      "hello needle");
  (* max_steps: final step refuses tools and ends the loop *)
  let loop =
    Tool_loop.run_loop context ~max_steps:2
      ~next:(fun ~step:_ ~last_step:_ _history ->
        Ok
          (turn_of
             [
               tool_call_event "call1" "read" (obj [ ("path", str "a.txt") ]);
               finish_event;
             ]))
      ()
  in
  assert (loop.loop_outcome = Tool_loop.Done);
  assert (List.length loop.steps = 2);
  let final_step = List.nth loop.steps 1 in
  assert (not final_step.needs_continuation);
  assert (
    (failed_error (List.hd final_step.settled)).message
    = "Tools are disabled on the last step.");
  print_endline "test_tool_loop ok"
