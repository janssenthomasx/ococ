open Ocaml_opencode_lib

(* Duplicate tool call ID self-heal: polluted history (model
   switch replay, gateways reusing ids across turns) must lower
   to unique ids without dropping any call's result, and the
   compaction window must be clean too. *)

let model = { Message.id = "iceman"; providerID = "opencode"; variant = None }

let tool id state =
  Message.Tool
    {
      id;
      name = "bash";
      executed = None;
      native = None;
      state;
      time_created = 0L;
      time_ran = None;
      time_completed = None;
    }

let completed input content =
  Message.Completed { input; content; metadata = None }

let tool_ids history =
  List.concat_map
    (function
      | Message.Assistant { content; _ } ->
          List.filter_map
            (function Message.Tool { id; _ } -> Some id | _ -> None)
            content
      | _ -> [])
    history

let () =
  let dup =
    [
      Message.user "hi";
      Message.assistant ~agent:"build" ~model
        [
          tool "call_1"
            (completed
               [ ("command", Message.String "ls") ]
               [ Message.ToolText { text = "out" } ]);
          (* duplicate: native window tool-result replay, empty *)
          tool "call_1" (completed [] []);
          tool "call_2"
            (Message.Running { input = []; metadata = []; data = None });
        ];
      Message.assistant ~agent:"build" ~model
        [
          (* duplicate across messages, settled later *)
          tool "call_2"
            (completed [] [ Message.ToolText { text = "done" } ]);
        ];
    ]
  in
  let window = Compaction.window_history dup in
  assert (tool_ids window = [ "call_1"; "call_1_dup1"; "call_2"; "call_2_dup1" ]);
  (* merged state keeps output + input *)
  (match window with
   | _ :: Message.Assistant { content; _ } :: _ -> (
       match content with
       | [
           Message.Tool
             {
               state =
                 Message.Completed
                   {
                     input = [ ("command", Message.String "ls") ];
                     content = [ Message.ToolText { text = "out" } ];
                     _;
                   };
               _;
             };
           Message.Tool { id = "call_1_dup1"; _ };
           Message.Tool
             {
               state =
                 Message.Completed
                   { content = [ Message.ToolText { text = "done" } ]; _ };
               _;
             };
         ] ->
           ()
       | _ -> assert false)
   | _ -> assert false);
  (* dedupe is idempotent / clean history untouched *)
  assert (tool_ids (Compaction.window_history window) = tool_ids window);
  print_endline "test_dupcall ok"
