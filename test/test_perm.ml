open Ocaml_opencode_lib

let policy effect =
  Permission.from_rules
    [
      [
        {
          Permission.action = "websearch";
          resource = "*";
          effect;
        };
      ];
    ]

let handler_calls = ref 0

let websearch_handler _input =
  incr handler_calls;
  Ok ("search results", None, None)

let run ~policy ~ask =
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_perm"
      ~message_id:"msg_perm" ~policy ~ask ~websearch_handler ()
  in
  Tool_loop.execute_call context
    (Tool_loop.call ~id:"call_ws" ~name:"websearch"
       (Message.Object [ ("query", Message.String "opencode 2.6") ]))

let () =
  (* Form presenter seam: no presenter -> None (caller fallback);
     installed presenter receives title/fields/timeout verbatim. *)
  assert (
    Form_present.present ~session_id:None ~title:"Web Search" ~fields:[]
      ~timeout_ms:(Some 60_000)
    = None);
  let seen = ref None in
  Form_present.presenter :=
    Some
      (fun ~session_id:_ ~title ~fields ~timeout_ms ->
        seen := Some (title, fields, timeout_ms);
        Some
          (Form_present.Answered
             [ ("choice", Json.String "allow") ]));
  let field =
    {
      Form_present.key = "choice";
      title = None;
      description =
        Some "Allow OpenCode to search the web for up-to-date information?";
      type_ = "string";
      required = true;
      custom = false;
      default = None;
      options =
        [
          ("allow", "Allow search via Exa, Parallel", None);
          ("choose", "Choose another provider", None);
          ("disable", "Disable web search", None);
        ];
    }
  in
  (match
     Form_present.present ~session_id:None ~title:"Web Search"
       ~fields:[ field ] ~timeout_ms:(Some 60_000)
   with
  | Some (Form_present.Answered [ ("choice", Json.String "allow") ]) -> ()
  | _ -> assert false);
  (match !seen with
  | Some ("Web Search", [ seen_field ], Some 60_000) ->
      assert (seen_field = field)
  | _ -> assert false);
  Form_present.presenter := None;
  (* websearch permission.assert: ask reaches the surface ask
     with action websearch, resources [query], save ["*"];
     Once executes the handler. *)
  handler_calls := 0;
  let asked = ref None in
  let settled =
    run ~policy:(policy Permission.Ask) ~ask:(fun request ->
        asked := Some request;
        (Permission.Once, None))
  in
  (match settled.Tool_loop.outcome with
  | Tool_loop.Completed _ -> ()
  | _ -> assert false);
  assert (!handler_calls = 1);
  (match !asked with
  | Some request ->
      assert (request.Permission.action = "websearch");
      assert (request.resources = [ "opencode 2.6" ]);
      assert (request.save = Some [ "*" ])
  | None -> assert false);
  (* Reject declines without executing. *)
  handler_calls := 0;
  let settled =
    run ~policy:(policy Permission.Ask) ~ask:(fun _ ->
        (Permission.Reject, None))
  in
  (match settled.Tool_loop.outcome with
  | Tool_loop.Declined -> ()
  | _ -> assert false);
  assert (!handler_calls = 0);
  (* Deny blocks without asking or executing. *)
  handler_calls := 0;
  let settled =
    run ~policy:(policy Permission.Deny) ~ask:(fun _ ->
        assert false)
  in
  (match settled.Tool_loop.outcome with
  | Tool_loop.Failed _ -> ()
  | _ -> assert false);
  assert (!handler_calls = 0);
  (* Allow (the build-agent default) executes without asking. *)
  handler_calls := 0;
  let settled =
    run ~policy:(policy Permission.Allow) ~ask:(fun _ -> assert false)
  in
  (match settled.Tool_loop.outcome with
  | Tool_loop.Completed _ -> ()
  | _ -> assert false);
  assert (!handler_calls = 1);
  print_endline "test_perm ok"
