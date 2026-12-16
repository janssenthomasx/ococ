open Ocaml_opencode_lib
open Permission

let rule action resource effect = { action; resource; effect }

let () =
  (* Wildcard.match *)
  assert (wildcard_match "src/main.ml" "src/*");
  assert (wildcard_match "src/a/b.ml" "src/*");
  assert (wildcard_match "file1.txt" "file?.txt");
  assert (not (wildcard_match "file12.txt" "file?.txt"));
  assert (wildcard_match "a+b" "a+b");
  assert (not (wildcard_match "aab" "a+b"));
  assert (wildcard_match "git status" "git *");
  assert (wildcard_match "git" "git *");
  assert (not (wildcard_match "gitx" "git *"));
  assert (wildcard_match "src\\main.ml" "src/*");
  assert (wildcard_match ~ignore_case:true "SRC/Main.ML" "src/*");
  assert (not (wildcard_match "SRC/Main.ML" "src/*"));
  (* default ask, last match wins *)
  let policy =
    from_rules
      [
        [
          rule "read" "*" Allow;
          rule "read" "*.env" Ask;
          rule "read" "*.env.example" Allow;
          rule "edit" "*" Deny;
        ];
      ]
  in
  assert ((evaluate policy "read" "src/main.ml").effect = Allow);
  assert ((evaluate policy "read" ".env").effect = Ask);
  assert ((evaluate policy "read" ".env.example").effect = Allow);
  assert ((evaluate policy "shell" "ls").effect = Ask);
  assert ((evaluate policy "shell" "ls").resource = "*");
  (* evaluate_all lattice deny > ask > allow *)
  assert (evaluate_all policy "read" [ "a.ml"; ".env" ] = Ask);
  assert (evaluate_all policy "edit" [ "a.ml" ] = Deny);
  assert (evaluate_all policy "read" [] = Allow);
  (* override layer *)
  let layered = override policy [ [ rule "edit" "docs/*" Allow ] ] in
  assert ((evaluate layered "edit" "docs/a.md").effect = Allow);
  assert ((evaluate layered "edit" "src/a.ml").effect = Deny);
  (* fallback saved approvals settle ask, never override deny *)
  let with_saved =
    fallback policy (saved_policy [ ("read", ".env"); ("edit", "src/a.ml") ])
  in
  assert ((evaluate with_saved "read" ".env").effect = Allow);
  assert ((evaluate with_saved "edit" "src/a.ml").effect = Deny);
  (* explicit action needs a rule naming it *)
  let blanket = from_rules [ [ rule "*" "*" Allow ] ] in
  assert ((evaluate blanket "read" "x").effect = Allow);
  assert ((evaluate blanket "artifact_publish" "x").effect = Ask);
  let explicit =
    from_rules
      [ [ rule "*" "*" Allow; rule "artifact_publish" "*" Allow ] ]
  in
  assert ((evaluate explicit "artifact_publish" "x").effect = Allow);
  (* reachable / denied / relevant / scoped *)
  assert (is_action_denied (from_rules [ [ rule "edit" "*" Deny ] ]) "edit");
  assert (
    not
      (is_action_denied
         (from_rules [ [ rule "edit" "*" Deny; rule "edit" "docs/*" Allow ] ])
         "edit"));
  assert (has_deny policy "edit");
  assert (List.length (relevant policy "read") = 3);
  assert (
    scoped_rules
      (from_rules [ [ rule "read" "*.env" Ask; rule "read" "*" Allow ] ])
      "read"
    = []);
  (* agent defaults + missing agent *)
  assert (
    (evaluate (from_rules [ explore_permissions ]) "read" ".env").effect
    = Ask);
  assert (
    (evaluate (from_rules [ explore_permissions ]) "edit" "x").effect = Deny);
  assert (
    (evaluate (from_rules [ missing_agent_permissions ]) "read" "x").effect
    = Deny);
  assert (
    (evaluate (from_rules [ build_permissions ]) "question" "*").effect
    = Allow);
  (* v1 action renaming + home expansion *)
  assert (normalize_action "bash" = "shell");
  assert (normalize_action "apply_patch" = "edit");
  assert (normalize_action "task" = "subagent");
  assert (
    expand_permissions ~home:"/home/u" [ rule "read" "~/secret" Deny ]
    = [ rule "read" "/home/u/secret" Deny ]);
  assert (
    expand_permissions ~home:"/home/u" [ rule "shell" "$HOME/x" Deny ]
    = [ rule "shell" "$HOME/x" Deny ]);
  (* site saving *)
  assert (site "https://opencode.ai/docs" = [ "https://opencode.ai"; "https://opencode.ai/*" ]);
  assert (site "https://opencode.ai@evil.com/" = [ "https://opencode.ai@evil.com/" ]);
  assert (site "https://*" = []);
  (* decide: deny message, ask, unattended *)
  let req =
    make_request ~session_id:"ses_1" ~action:"edit" ~resources:[ "src/a.ml" ]
      ()
  in
  (match decide ~policy ~saved:[] req with
   | Denied blocked ->
       assert (blocked_message blocked = "Permission denied: edit")
   | _ -> assert false);
  let ask_req =
    make_request ~session_id:"ses_1" ~action:"shell" ~resources:[ "ls" ] ()
  in
  (match decide ~policy ~saved:[] ask_req with
   | Asking _ -> ()
   | _ -> assert false);
  (match
     decide ~policy ~saved:[] ~unattended:[ rule "shell" "ls" Allow ] ask_req
   with
   | Allowed -> ()
   | _ -> assert false);
  (match decide ~policy ~saved:[] ~unattended:[] ask_req with
   | Denied blocked ->
       assert (
         blocked_message blocked
         = "Permission shell needs approval, and nobody is present to give it")
   | _ -> assert false);
  (* --auto semantics *)
  assert (mode_of ~auto:true ~config_mode:Prompt = Autoaccept);
  assert (auto_reply ~mode:Autoaccept ask_req = Some Once);
  assert (
    auto_reply ~mode:Autoaccept { ask_req with required = true } = None);
  assert (noninteractive_reply ~auto:true ask_req = (Once, None));
  assert (
    noninteractive_reply ~auto:false ask_req
    = (Reject, Some permission_rejected_feedback));
  assert (
    noninteractive_requested_message ask_req
    = "permission requested: shell (ls); auto-rejecting");
  (* pending store: ask, always saves and settles, reject cascades *)
  let store = create_store ~policy:(from_rules [ [ rule "read" "*" Ask ] ]) in
  let r1 =
    make_request ~id:"per_1" ~session_id:"ses_1" ~action:"read"
      ~resources:[ "a.txt" ] ~save:[ "*" ]
      ~source:{ message_id = "msg_1"; id = "call_1" } ()
  in
  let r2 =
    make_request ~id:"per_2" ~session_id:"ses_1" ~action:"read"
      ~resources:[ "b.txt" ] ~save:[ "*" ]
      ~source:{ message_id = "msg_1"; id = "call_2" } ()
  in
  assert (ask store r1 = Ok Ask);
  assert (ask store r2 = Ok Ask);
  assert (ask store r1 = Error (Already_exists "per_1"));
  assert (
    error_message (Already_exists "per_1")
    = "Permission request already pending: per_1");
  assert (reply store ~request_id:"per_1" ~reply:Always () = Ok ());
  assert (list_pending store = []);
  assert (store.saved = [ ("read", "*") ]);
  assert (reply store ~request_id:"per_9" ~reply:Once () = Error (Not_found "per_9"));
  let store2 = create_store ~policy:empty in
  let r3 =
    make_request ~id:"per_3" ~session_id:"ses_1" ~action:"shell"
      ~resources:[ "ls" ] ~source:{ message_id = "msg_2"; id = "call_3" } ()
  in
  let r4 =
    make_request ~id:"per_4" ~session_id:"ses_1" ~action:"shell"
      ~resources:[ "pwd" ] ~source:{ message_id = "msg_2"; id = "call_4" } ()
  in
  assert (ask store2 r3 = Ok Ask);
  assert (ask store2 r4 = Ok Ask);
  assert (reply store2 ~request_id:"per_3" ~reply:Reject ~message:"no" () = Ok ());
  assert (list_pending store2 = []);
  print_endline "test_permission ok"
