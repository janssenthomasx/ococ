open Ocaml_opencode_lib

(* Tool-call continuation + permission ask regression:
   - Permission blocking registry: wait_reply resolves via
     resolve_pending (serve reply route), reject cascades.
   - Tool_loop authorize: ask Once/Always/Reject settle, saved
     approvals persist across calls.
   - Tui_live permission footer: request -> lines show options,
     return replies Once. *)

let check name cond =
  if not cond then failwith ("check failed: " ^ name)

let () =
  (* blocking registry *)
  let request =
    Permission.make_request ~session_id:"ses_test" ~action:"read"
      ~resources:[ ".env" ] ~save:[ "*" ] ()
  in
  let answer = ref None in
  let waiter =
    Thread.create
      (fun () -> answer := Some (Permission.wait_reply request))
      ()
  in
  Thread.delay 0.1;
  check "pending visible"
    (Permission.find_pending request.id <> None);
  check "pending listed"
    (List.exists
       (fun r -> r.Permission.id = request.id)
       (Permission.pending_requests ()));
  check "resolve"
    (Permission.resolve_pending ~request_id:request.id
       ~reply:Permission.Once ());
  Thread.join waiter;
  check "answer once" (!answer = Some (Permission.Once, None));
  check "pending cleared" (Permission.find_pending request.id = None);
  check "resolve unknown false"
    (not
       (Permission.resolve_pending ~request_id:"per_nope"
          ~reply:Permission.Once ()));

  (* reject cascade same session+message *)
  let source = { Permission.message_id = "msg_1"; id = "call_1" } in
  let r1 =
    Permission.make_request ~session_id:"ses_test" ~action:"edit"
      ~resources:[ "a.txt" ] ~source ()
  in
  let r2 =
    Permission.make_request ~session_id:"ses_test" ~action:"shell"
      ~resources:[ "ls" ]
      ~source:{ source with id = "call_2" } ()
  in
  let answers = Array.make 2 None in
  let threads =
    List.mapi
      (fun i r ->
        Thread.create
          (fun () -> answers.(i) <- Some (Permission.wait_reply r))
          ())
      [ r1; r2 ]
  in
  Thread.delay 0.1;
  ignore
    (Permission.resolve_pending ~request_id:r1.id
       ~reply:Permission.Reject ~message:"no" ());
  List.iter Thread.join threads;
  check "cascade both rejected"
    (Array.for_all
       (fun a -> a = Some (Permission.Reject, Some "no"))
       answers);

  (* tool_loop authorize ask paths *)
  let policy =
    Permission.from_rules
      [ [
        { Permission.action = "*"; resource = "*"; effect = Permission.Allow };
        {
          Permission.action = "read";
          resource = "*.env";
          effect = Permission.Ask;
        };
      ] ]
  in
  let saved = ref [] in
  let asks = ref 0 in
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test" ~policy
      ~saved
      ~ask:(fun _ ->
        incr asks;
        (Permission.Always, None))
      ()
  in
  let call = Tool_loop.call ~id:"call_1" ~name:"read" Message.Null in
  check "authorize always"
    (Tool_loop.authorize context call ~action:"read"
       ~resources:[ ".env" ] ~save:(Some [ "*" ]));
  check "asked once" (!asks = 1);
  check "saved approval settles next"
    (Tool_loop.authorize context call ~action:"read"
       ~resources:[ ".env" ] ~save:(Some [ "*" ])
    && !asks = 1);
  let rejecting =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test" ~policy
      ~ask:(fun _ -> (Permission.Reject, Some "no thanks"))
      ()
  in
  check "reject corrected"
    (match
       Tool_loop.authorize rejecting call ~action:"read"
         ~resources:[ ".env" ] ~save:(Some [ "*" ])
     with
     | _ -> false
     | exception Tool_loop.Corrected_call feedback ->
         feedback = "no thanks");

  (* noninteractive / auto replies *)
  check "run auto once"
    (Permission.noninteractive_reply ~auto:true request
    = (Permission.Once, None));
  check "run no-auto reject feedback"
    (match Permission.noninteractive_reply ~auto:false request with
     | Permission.Reject, Some _ -> true
     | _ -> false);
  check "tui autoaccept once"
    (Permission.auto_reply ~mode:Permission.Autoaccept request
    = Some Permission.Once);
  check "required not autoaccepted"
    (Permission.auto_reply ~mode:Permission.Autoaccept
       { request with required = true }
    = None);

  print_endline "test_tool_hang ok"
