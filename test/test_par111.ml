(* par111 goal backlog vs original: changed-event during drive,
   ACP usage interrupted settle, title push write points,
   codemode background idle, synthetic inbox, config disable
   goal plugin. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("par111: " ^ name)

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  go 0

let config_with_plugins plugins =
  {
    Config.empty with
    plugins = Some (List.map (fun p -> Json.String p) plugins);
  }

let () =
  (* config disable goal plugin: supervisor sequential evaluation *)
  let enabled plugins =
    Plugin.builtin_enabled_of_config (config_with_plugins plugins)
      "opencode.goal"
  in
  check "goal enabled by default" (enabled []);
  check "goal removed exact" (not (enabled [ "-opencode.goal" ]));
  check "goal removed wildcard" (not (enabled [ "-opencode.*" ]));
  check "goal removed star" (not (enabled [ "-*" ]));
  check "goal re-added exact" (enabled [ "-opencode.goal"; "opencode.goal" ]);
  check "goal re-added star" (enabled [ "-opencode.*"; "*" ]);
  check "guarded survives"
    (Plugin.builtin_enabled_of_config (config_with_plugins [ "-*" ])
       "opencode.config.policy");
  (* command.list drops builtin goal when disabled, config goal stays *)
  let names config =
    Server_seed.commands config
    |> List.filter_map (fun command ->
           match Json.find "name" command with
           | Some (Json.String name) -> Some name
           | _ -> None)
  in
  check "commands keep goal" (List.mem "goal" (names Config.empty));
  check "commands drop goal"
    (not (List.mem "goal" (names (config_with_plugins [ "-opencode.goal" ]))));
  let config_goal =
    {
      (config_with_plugins [ "-opencode.goal" ]) with
      commands =
        Some [ ("goal", Json.Object [ ("template", Json.String "mine") ]) ];
    }
  in
  check "config goal survives disable" (List.mem "goal" (names config_goal));
  (* TUI completion builtin merge respects goal_enabled *)
  let displays options =
    List.map (fun (o : Tui_input.completion_option) -> String.trim o.display) options
  in
  check "completion has goal"
    (List.mem "/goal" (displays (Tui_slash.completion_options ())));
  check "completion drops goal"
    (not
       (List.mem "/goal"
          (displays (Tui_slash.completion_options ~goal_enabled:false ()))));
  (* codemode background idle gate *)
  let goal : Goal.state =
    {
      id = "g1";
      objective = "ship";
      status = Goal.Active;
      reason = None;
      rounds = 0;
      max_rounds = Goal.max_rounds;
      stalls = None;
      boot = "boot1";
      updated_at = 1000.;
    }
  in
  let bg kind session_id : Goal.background =
    { kind; session_id; command = "" }
  in
  check "own codemode waits"
    (Goal.idle_gate ~goal:(Some goal) ~boot:"boot1" ~session_id:"s1"
       ~background:[ bg Goal.Codemode "s1" ]
     = Some Goal.Idle_none);
  check "child codemode does not wait"
    (Goal.idle_gate ~goal:(Some goal) ~boot:"boot1" ~session_id:"s1"
       ~background:[ bg Goal.Codemode "child" ]
     = None);
  (* ACP interrupted settle shape: cancelled + usage *)
  let usage : Acp.usage =
    {
      input_tokens = 30;
      output_tokens = 3;
      reasoning_tokens = 0;
      cache_read_tokens = 0;
      cache_write_tokens = 0;
    }
  in
  let response =
    Json.to_string
      (Acp.prompt_response ~terminal:Acp.Interrupted ~usage ())
  in
  check "acp cancelled" (contains response "\"stopReason\":\"cancelled\"");
  check "acp usage carried" (contains response "\"totalTokens\":33");
  let refusal =
    Json.to_string
      (Acp.prompt_response ~terminal:Acp.Failed
         ~error:"provider.content-filter" ~usage ())
  in
  check "acp refusal" (contains refusal "\"stopReason\":\"refusal\"");
  (* synthetic inbox: goal ops admit, delivery honored *)
  let store = Session_store.create_store () in
  let session =
    match Session_store.create store () with
    | Ok session -> session
    | Error _ -> failwith "session"
  in
  let session_id = Session.id session in
  let deep = Session_deep.make_state () in
  let wakes = ref [] in
  let enqueued = ref [] in
  let titles = ref [] in
  let ops =
    Cli_wire.goal_ops ~deep
      ~wake:(fun ~session_id ~inbox_id ->
        wakes := (session_id, inbox_id) :: !wakes)
      ~on_enqueued:(fun ~session_id ~inbox_id ~item ->
        enqueued := (session_id, inbox_id, item) :: !enqueued)
      ~on_title_changed:(fun ~session_id ~title ->
        titles := (session_id, title) :: !titles)
      ~store ~db:None
      ~generate:(fun ~session_id:_ ~prompt:_ -> Ok "{}")
      ~emit_changed:(fun ~session_id:_ _ -> ())
      ~persist:(fun _ -> ()) ~compact:(fun ~session_id:_ -> ()) ()
  in
  ops.synthetic ~session_id ~text:"kickoff" ~description:(Some "goal")
    ~metadata:[ ("source", Message.String "goal") ]
    ~delivery:Session_runner.Queue;
  check "queue synthetic not in history" (Session.history session = []);
  let inbox = Session_deep.inbox_list deep session_id in
  check "queue synthetic in inbox" (List.length inbox = 1);
  let item = List.hd inbox in
  check "inbox kind/delivery"
    (item.kind = "synthetic" && item.delivery = "queue");
  check "wake_on_restart set" item.wake_on_restart;
  check "enqueued published" (List.length !enqueued = 1);
  check "wake called" (List.length !wakes = 1);
  (* steer promote at step boundary does not take queue; idle does *)
  check "steer boundary keeps queue"
    (Session_deep.promote_inbox deep session = 0);
  check "idle boundary promotes queue"
    (Session_deep.promote_inbox ~reach:`Input deep session = 1);
  check "promoted synthetic in history"
    (match Session.history session with
     | [ Message.Synthetic _ ] -> true
     | _ -> false);
  (* staged revert suppresses synthetic wake *)
  Session_deep.(
    Hashtbl.replace deep.reverts session_id
      { message_id = "msg_x"; snapshot = None; files = [] });
  let wakes_before = List.length !wakes in
  ops.synthetic ~session_id ~text:"held" ~description:None ~metadata:[]
    ~delivery:Session_runner.Steer;
  check "staged revert no wake" (List.length !wakes = wakes_before);
  check "held synthetic admitted"
    (List.length (Session_deep.inbox_list deep session_id) = 1);
  (* prompt commits revert and admits as user *)
  ops.prompt ~session_id
    ~input:
      {
        Goal_wire.text = "obj";
        files = [];
        agents = [];
        skills = [];
        delivery = Session_runner.Queue;
      }
    ~text:"kickoff prompt" ~metadata:[];
  check "prompt committed revert"
    (Session_deep.revert_of deep session_id = None);
  check "prompt in inbox"
    (List.exists
       (fun (item : Session_deep.inbox_item) ->
         item.kind = "user" && item.delivery = "queue")
       (Session_deep.inbox_list deep session_id));
  (* title write point callback *)
  ops.update_title ~session_id ~title:"New title";
  check "title callback" (!titles = [ (session_id, "New title") ]);
  check "title stored" (session.title = Some "New title");
  (* rename tool hook *)
  let renamed = ref [] in
  Tool_namespace_wire.on_title_changed :=
    Some (fun ~session_id ~title -> renamed := (session_id, title) :: !renamed);
  let worktree_service : Worktree.service =
    {
      Worktree.store = Worktree.store_create ();
      local = true;
      load_settings =
        (fun _ ->
          Ok (Worktree.default_settings ~data_dir:"/tmp" ~project_id:"proj"));
      on_updated = (fun _ -> ());
    }
  in
  let env : Tool_namespace_wire.env =
    {
      session_id;
      store;
      deep;
      agents = Agent.registry_of [];
      catalog = [];
      project_id = "proj";
      directory = "/tmp";
      home = "/tmp";
      gates = Tool_namespace.all_gates;
      persist = (fun _ -> ());
      deliver_prompt =
        (fun ~session_id:_ ~text:_ ~delivery:_ ~origin:_ -> ());
      interrupt_session = (fun _ -> ());
      worktree =
        (fun () ->
          ( worktree_service,
            { Worktree.id = "proj"; worktree = "/tmp"; start_command = None } ));
      server_state =
        Server_gap.make_state ~directory:"/tmp" ~project_id:"proj" ();
      mcp =
        (fun () ->
          Mcp_wiring.of_config ~directory:"/tmp" ~version:"test"
            ~credentials:(Credential.create_store ()) Config.empty);
    }
  in
  (match
     Tool_namespace_wire.handler env "opencode.session.rename"
       (Message.Object [ ("title", Message.String "Renamed") ])
   with
   | Ok _ -> ()
   | Error message -> failwith ("rename tool: " ^ message));
  check "rename tool title hook" (!renamed = [ (session_id, "Renamed") ]);
  Tool_namespace_wire.on_title_changed := None;
  print_endline "test_par111 ok"
