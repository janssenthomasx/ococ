open Ocaml_opencode_lib

(* 2.6.0 audit, bug-class fix only: experimental.subagent_depth
   was parsed from config and named in the depth-limit error, but
   never read -- every depth check used the default 2. The read
   side now honors it (default unchanged). *)

let () =
  let limit_of = Tool_task.Subagent.depth_limit_of_experimental in
  assert (Tool_task.Subagent.default_depth_limit = 2);
  assert (limit_of None = 2);
  assert (limit_of (Some (Json.Object [])) = 2);
  assert (
    limit_of
      (Some (Json.Object [ ("subagent_depth", Json.Number "1") ]))
    = 1);
  assert (
    limit_of
      (Some (Json.Object [ ("subagent_depth", Json.Number "3") ]))
    = 3);
  assert (
    limit_of
      (Some (Json.Object [ ("subagent_depth", Json.Number "0") ]))
    = 0);
  (* malformed values keep the default, as config decoding drops
     them before this point anyway *)
  assert (
    limit_of
      (Some (Json.Object [ ("subagent_depth", Json.Number "-1") ]))
    = 2);
  assert (
    limit_of
      (Some (Json.Object [ ("subagent_depth", Json.String "3") ]))
    = 2);
  assert (limit_of (Some (Json.String "x")) = 2);

  (* depth semantics under a configured limit: root -> child ->
     grandchild is two levels; limit 1 stops the child spawning,
     limit 3 lets the grandchild spawn once more *)
  let store = Session_store.create_store () in
  let root = Session.create_new () in
  let child = Session.create_new ~parentID:root.Session.id () in
  let grandchild = Session.create_new ~parentID:child.Session.id () in
  List.iter
    (fun session -> ignore (Session_store.put store session))
    [ root; child; grandchild ];
  let reached ~limit session =
    Tool_task.Subagent.depth_reached ~store ~limit session
  in
  assert (reached ~limit:2 root = None);
  assert (reached ~limit:2 child = None);
  assert (reached ~limit:2 grandchild = Some 2);
  assert (reached ~limit:1 root = None);
  assert (reached ~limit:1 child = Some 1);
  assert (reached ~limit:3 grandchild = None);
  assert (reached ~limit:0 root = Some 0);

  (* execute honors the configured limit end to end *)
  let agents = Agent.registry_of (Agent.builtins ~home:"/tmp" ()) in
  let input : Tool_task.Subagent.input =
    {
      agent = "general";
      description = "nested";
      prompt = "work";
      model = None;
      session_id = None;
    }
  in
  (match
     Tool_task.Subagent.execute ~store ~agents
       ~authorize:(fun _ -> true)
       ~parent_session_id:child.Session.id ~depth_limit:1 input
   with
  | Error message ->
      assert (
        message
        = "Subagent depth limit reached (1). Increase \
           \"experimental.subagent_depth\" to allow nested subagents.")
  | Ok _ -> assert false);
  (match
     Tool_task.Subagent.execute ~store ~agents
       ~authorize:(fun _ -> true)
       ~parent_session_id:grandchild.Session.id ~depth_limit:3 input
   with
  | Ok _ -> ()
  | Error message -> failwith message);
  print_endline "test_v260 ok"
