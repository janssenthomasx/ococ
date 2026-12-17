open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let contains haystack needle =
  let rec find i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || find (i + 1))
  in
  find 0

let () =
  (* --- ACP child internal projection (translate.ts route) --- *)
  let turn ~session_id:_ ~prompt:_ ~emit:_ = Ok (Json.Object []) in
  let server = Acp.create_server ~turn () in
  let child =
    {
      Acp.child_id = "ses_child";
      parent_id = "ses_root";
      depth = 2;
      child_title = Some "kid";
    }
  in
  let emitted = ref [] in
  server.Acp.current_emit <- Some (fun n -> emitted := n :: !emitted);
  server.Acp.capabilities <-
    { Acp.no_capabilities with child_session_updates = true };
  (* Internal text/tool updates project inside the ext
     notification too: _meta identity, scoped toolCallId and
     title prefix (child.ts project runs before routing). *)
  Acp.emit_child_live server ~root_session_id:"ses_root" child
    (Acp.Child_update (Acp.agent_message_chunk ~message_id:"msg_1" "hi"));
  Acp.emit_child_live server ~root_session_id:"ses_root" child
    (Acp.Child_update
       (Acp.pending_tool_call ~cwd:"/tmp" ~tool_call_id:"call_1"
          ~tool_name:"read" ~input:None));
  let rendered = Json.to_string (Json.Array (List.rev !emitted)) in
  check "child update ext projected"
    (contains rendered "opencode/session/child_update"
    && contains rendered "\"depth\":2"
    && contains rendered "opencode/child-session"
    && contains rendered "ses_child:call_1"
    && contains rendered "kid: ");
  emitted := [];
  server.Acp.capabilities <- Acp.no_capabilities;
  Acp.emit_child_live server ~root_session_id:"ses_root" child
    (Acp.Child_update (Acp.agent_message_chunk ~message_id:"msg_2" "yo"));
  let rendered = Json.to_string (Json.Array (List.rev !emitted)) in
  check "child update fallback projected on root"
    (List.length !emitted = 1
    && contains rendered "session/update"
    && contains rendered "\"sessionId\":\"ses_root\""
    && contains rendered "opencode/child-session");
  (* Permission ask from a child: scoped toolCallId, prefixed
     title, _meta identity (permission.ts). *)
  let request =
    Permission.make_request ~session_id:"ses_child" ~action:"read"
      ~resources:[ "/tmp/x" ] ~tool_name:"read"
      ~source:{ Permission.id = "call_9"; message_id = "msg_9" }
      ()
  in
  let params =
    Json.to_string (Acp.permission_params ~child ~cwd:"/tmp" request)
  in
  check "permission child projected"
    (contains params "ses_child:call_9"
    && contains params "kid: "
    && contains params "opencode/child-session"
    && contains params "\"depth\":2");
  check "elicitation title prefix"
    (Acp.child_prefix_title (Some child) "Pick one" = "kid: Pick one"
    && Acp.child_tool_call_id (Some child) "call_1" = "ses_child:call_1"
    && Acp.child_tool_call_id None "call_1" = "call_1");

  (* --- internal-flag registry rebuild --- *)
  let flags enabled =
    List.map
      (fun key ->
        ( key,
          {
            Server_seed.enabled = List.mem key enabled;
            source = "test";
          } ))
      [ "todo"; "artifacts"; "full_codemode"; "sqlite_fts" ]
  in
  let registry = Flag_service.make_registry (flags [ "artifacts" ]) in
  check "registry initial"
    (Flag_service.registry_rebuilds registry = 1
    && List.mem "opencode_artifact_create"
         (Flag_service.registry_gated registry).registered
    && not
         (List.mem "todowrite"
            (Flag_service.registry_gated registry).registered));
  check "unrelated edit no rebuild"
    (not (Flag_service.refresh_registry registry (flags [ "artifacts" ]))
    && Flag_service.registry_rebuilds registry = 1);
  check "flag flip rebuilds once"
    (Flag_service.refresh_registry registry (flags [ "artifacts"; "todo" ])
    && Flag_service.registry_rebuilds registry = 2
    && List.mem "todowrite"
         (Flag_service.registry_gated registry).registered);
  check "same snapshot again no rebuild"
    (not
       (Flag_service.refresh_registry registry
          (flags [ "artifacts"; "todo" ]))
    && Flag_service.registry_rebuilds registry = 2);

  (* --- repository-cache injection through Reference service --- *)
  let ensured = ref [] in
  let scheduled = ref [] in
  let published = ref 0 in
  let service =
    Reference.make_service ~repos:"/tmp/repos"
      ~ensure:(fun input -> ensured := input :: !ensured)
      ~publish:(fun () -> incr published)
      ~schedule:(fun delay callback ->
        scheduled := (delay, callback) :: !scheduled;
        fun () -> ())
  in
  Reference.transform service (fun editor ->
      editor.Reference.add "docs"
        (Reference.Git
           {
             repository = "github.com/acme/docs";
             branch = Some "main";
             description = Some "Docs";
             hidden = None;
           });
      editor.Reference.add "local"
        (Reference.Local
           { path = "/tmp/local"; description = None; hidden = None }));
  let infos = Reference.list service in
  check "reference list materializes paths"
    (List.length infos = 2
    && List.exists
         (fun (info : Reference.info) ->
           info.name = "docs"
           && contains info.path "github.com/acme/docs@main")
         infos);
  check "git reference ensured daily, local skipped"
    (List.length !ensured = 1
    && (List.hd !ensured).Reference.refresh = "daily"
    && (List.hd !ensured).branch = Some "main");
  check "hourly polling scheduled while git exists"
    (List.exists (fun (delay, _) -> delay = 60 * 60 * 1000) !scheduled);
  check "reference.updated published" (!published >= 1);
  print_endline "test_wire7 ok"
