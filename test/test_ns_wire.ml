(* Namespace host handler wiring: session rename/move/create/
   prompt/search/read/interrupt, worktree, models output, artifact
   + automation over the server-gap collections, machine list/
   transfer validation, MCP refusal, gates, artifact description. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  go 0

let obj fields = Message.Object fields
let str value = Message.String value

let content_of = function
  | Ok (content, _, _) -> content
  | Error message -> failwith ("unexpected error: " ^ message)

let output_of = function
  | Ok (_, Some output, _) -> output
  | Ok _ -> failwith "missing output"
  | Error message -> failwith ("unexpected error: " ^ message)

let error_of = function
  | Error message -> message
  | Ok (content, _, _) -> failwith ("unexpected ok: " ^ content)

let () =
  let tmp =
    Filename.concat (Filename.get_temp_dir_name ())
      ("ns-wire-" ^ string_of_int (Unix.getpid ()))
  in
  Unix.mkdir tmp 0o755;
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let caller =
    match
      Session_store.create store ~projectID:"proj" ~agent:"build"
        ~model:{ Message.id = "m1"; providerID = "opencode"; variant = None }
        ~title:"Caller" ~location:{ directory = tmp; workspaceID = None } ()
    with
    | Ok session -> session
    | Error _ -> failwith "caller"
  in
  Session.add_user caller "hello namespace world";
  ignore
    (Session.add_message caller
       (Message.assistant_text ~agent:"build"
          ~model:{ Message.id = "m1"; providerID = "opencode"; variant = None }
          "namespace answer"));
  let delivered = ref [] in
  let interrupted = ref [] in
  let catalog : Models_catalog.catalog =
    let model id name released family : Models_catalog.model_info =
      {
        id;
        model_id = id;
        provider_id = "opencode";
        canonical = None;
        type_ = "chat";
        family;
        name;
        package = None;
        settings = None;
        headers = None;
        body = None;
        capabilities =
          {
            tools = true;
            input = [ "text" ];
            output = [ "text" ];
            temperature = None;
          reasoning_updates = None;
          tools_async = None;
          reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
          };
        variants =
          [
            {
              Models_catalog.id = "high";
              settings = None;
              headers = None;
              body = None;
            };
          ];
        released = float_of_int released;
        cost =
          [
            {
              Models_catalog.tier_size = None;
              input = 1.;
              output = 2.;
              cache_read = 0.;
              cache_write = 0.;
            };
          ];
        status = "active";
        enabled = true;
        speed = None;
        promotion = None;
        limit_context = 1000;
        limit_input = None;
        limit_output = 100;
      }
    in
    [
      {
        Models_catalog.provider =
          {
            id = "opencode";
            canonical = None;
            integration_id = None;
            name = "OpenCode";
            activation = Models_catalog.Auto;
            package = "@opencode-ai/opencode";
            settings = None;
            headers = None;
            body = None;
            identity = None;
          };
        models =
          [
            model "m1" "Model One" 2000 (Some "m");
            model "m0" "Model Zero" 1000 (Some "m");
          ];
        environment = [];
      };
    ]
  in
  let worktree_service =
    {
      Worktree.store = Worktree.store_create ();
      local = true;
      load_settings =
        (fun _ ->
          Ok
            (Worktree.default_settings ~data_dir:tmp ~project_id:"proj"));
      on_updated = (fun _ -> ());
    }
  in
  ignore
    (Worktree.store_create_row worktree_service.store ~project_id:"proj"
       ~directory:tmp ());
  let env : Tool_namespace_wire.env =
    {
      session_id = caller.Session.id;
      store;
      deep;
      agents = Agent.registry_of (Agent.builtins ~home:tmp ());
      catalog;
      project_id = "proj";
      directory = tmp;
      home = tmp;
      gates = Tool_namespace.all_gates;
      persist = (fun _ -> ());
      deliver_prompt =
        (fun ~session_id ~text ~delivery ~origin ->
          delivered := (session_id, text, delivery, origin) :: !delivered);
      interrupt_session = (fun id -> interrupted := id :: !interrupted);
      worktree =
        (fun () ->
          ( worktree_service,
            { Worktree.id = "proj"; worktree = tmp; start_command = None } ));
      server_state = Server_gap.make_state ~directory:tmp ~project_id:"proj" ();
      mcp =
        (fun () ->
          Mcp_wiring.of_config ~directory:tmp ~version:"test"
            ~credentials:(Credential.create_store ()) Config.empty);
    }
  in
  let call path input = Tool_namespace_wire.handler env path input in

  (* rename current + explicit, empty title leaf, unknown session *)
  check "rename content"
    (content_of (call "opencode.session.rename" (obj [ ("title", str "  New title ") ]))
    = "Renamed session " ^ caller.id ^ " to New title.");
  check "rename applied" (caller.title = Some "New title");
  check "rename unknown"
    (contains
       (error_of
          (call "opencode.session.rename"
             (obj [ ("sessionID", str "ses_nope"); ("title", str "x") ])))
       "Unable to rename session ses_nope");

  (* models: grouped providers, own first, family hiding, cost *)
  let models = output_of (call "opencode.models" (obj [])) in
  let models_json = Tool_namespace_wire.json_of_message models in
  check "models total hides older family"
    (Json.find "total" models_json = Some (Json.Number "1"));
  check "models grouped"
    (contains (Json.to_string models_json) "\"id\":\"opencode/m1\""
    && contains (Json.to_string models_json) "\"variants\":[\"high\"]"
    && contains (Json.to_string models_json) "\"name\":\"OpenCode\"");
  let models_all =
    output_of (call "opencode.models" (obj [ ("all", Message.Bool true) ]))
  in
  check "models all"
    (Json.find "total" (Tool_namespace_wire.json_of_message models_all)
    = Some (Json.Number "2"));

  (* session create + prompt + interrupt *)
  let created =
    call "opencode.session.create"
      (obj [ ("title", str "Child"); ("prompt", str "do it") ])
  in
  check "create content"
    (contains (content_of created) "Initial prompt delivered.");
  let child_id =
    match output_of created with
    | Message.Object fields -> (
        match List.assoc_opt "sessionID" fields with
        | Some (Message.String id) -> id
        | _ -> failwith "child id")
    | _ -> failwith "child output"
  in
  check "create delivered"
    (List.exists
       (fun (id, text, delivery, origin) ->
         id = child_id && text = "do it" && delivery = "steer"
         && origin = caller.id)
       !delivered);
  check "create bad agent"
    (contains
       (error_of
          (call "opencode.session.create" (obj [ ("agent", str "nope") ])))
       "Agent nope can't run a session.");
  check "create bad directory"
    (contains
       (error_of
          (call "opencode.session.create"
             (obj [ ("directory", str "missing-dir") ])))
       "Directory does not exist:");
  check "prompt queued"
    (content_of
       (call "opencode.session.prompt"
          (obj
             [
               ("sessionID", str child_id);
               ("text", str "later");
               ("queue", Message.Bool true);
             ]))
    = "Prompt delivered to session " ^ child_id ^ ".");
  check "prompt unknown"
    (contains
       (error_of
          (call "opencode.session.prompt"
             (obj [ ("sessionID", str "ses_nope"); ("text", str "x") ])))
       "Unable to prompt session ses_nope");
  check "interrupt self"
    (error_of
       (call "opencode.session.interrupt"
          (obj [ ("sessionID", str caller.id) ]))
    = Tool_namespace.interrupt_self_error);
  check "interrupt child"
    (content_of
       (call "opencode.session.interrupt" (obj [ ("sessionID", str child_id) ]))
    = "Interrupted session " ^ child_id ^ "."
    && List.mem child_id !interrupted);

  (* search + read *)
  let search =
    output_of
      (call "opencode.session.search" (obj [ ("query", str "namespace") ]))
  in
  check "search results"
    (contains
       (Json.to_string (Tool_namespace_wire.json_of_message search))
       "namespace answer");
  let listing = output_of (call "opencode.session.search" (obj [])) in
  check "search listing"
    (contains
       (Json.to_string (Tool_namespace_wire.json_of_message listing))
       "\"sessions\"");
  let read =
    output_of
      (call "opencode.session.read" (obj [ ("sessionID", str caller.id) ]))
  in
  check "read messages"
    (contains
       (Json.to_string (Tool_namespace_wire.json_of_message read))
       "hello namespace world");
  check "read unknown message"
    (contains
       (error_of
          (call "opencode.session.read"
             (obj
                [
                  ("sessionID", str caller.id);
                  ("messageID", str "msg_nope");
                ])))
       "not found in session");

  (* move idle session *)
  let sub = Filename.concat tmp "sub" in
  Unix.mkdir sub 0o755;
  check "move content"
    (content_of
       (call "opencode.session.move"
          (obj [ ("sessionID", str child_id); ("directory", str "sub") ]))
    = "Moved session " ^ child_id ^ " to " ^ sub ^ ".");

  (* worktree list/remove failure wording *)
  let listed = output_of (call "opencode.worktree_list" (obj [])) in
  check "worktree list"
    (contains
       (Json.to_string (Tool_namespace_wire.json_of_message listed))
       "worktrees");
  check "worktree remove invalid"
    (contains
       (error_of
          (call "opencode.worktree_remove" (obj [ ("directory", str sub) ])))
       "it is not a worktree of this project");

  (* artifact create/read/update/delete over server collections *)
  let artifact =
    call "opencode.artifact_create"
      (obj
         [
           ("title", str "Demo");
           ( "files",
             obj [ ("index.html", str "<h1>hi</h1>") ] );
         ])
  in
  check "artifact published"
    (contains (content_of artifact) "Published Demo (art_");
  let artifact_id =
    match output_of artifact with
    | Message.Object fields -> (
        match List.assoc_opt "id" fields with
        | Some (Message.String id) -> id
        | _ -> failwith "artifact id")
    | _ -> failwith "artifact output"
  in
  check "artifact read"
    (contains
       (content_of
          (call "opencode.artifact_read" (obj [ ("id", str artifact_id) ])))
       ("Demo (" ^ artifact_id));
  check "artifact update"
    (contains
       (content_of
          (call "opencode.artifact_update"
             (obj
                [
                  ("id", str artifact_id);
                  ("files", obj [ ("index.html", str "<h1>bye</h1>") ]);
                ])))
       "Updated Demo");
  check "artifact delete"
    (content_of
       (call "opencode.artifact_delete" (obj [ ("id", str artifact_id) ]))
    = "Deleted " ^ artifact_id);
  check "artifact description dynamic"
    (contains (Tool_namespace_wire.artifact_create_description ())
       "Default provider (local [static; local])");

  (* automation create/list/pause/resume/delete *)
  let automation =
    call "automation.create"
      (obj
         [
           ("name", str "Ping");
           ( "trigger",
             obj [ ("type", str "every"); ("every", str "1h") ] );
           ( "action",
             obj
               [
                 ("type", str "shell");
                 ("command", str "echo hi");
               ] );
         ])
  in
  check "automation created" (contains (content_of automation) "Created:");
  let automation_id =
    match output_of automation with
    | Message.Object fields -> (
        match List.assoc_opt "id" fields with
        | Some (Message.String id) -> id
        | _ -> failwith "automation id")
    | _ -> failwith "automation output"
  in
  check "automation list"
    (contains (content_of (call "automation.list" (obj []))) "Ping");
  check "automation pause"
    (contains
       (content_of
          (call "automation.pause" (obj [ ("id", str automation_id) ])))
       "Paused:");
  check "automation resume"
    (contains
       (content_of
          (call "automation.resume" (obj [ ("id", str automation_id) ])))
       "Resumed:");
  check "automation delete"
    (content_of
       (call "automation.delete" (obj [ ("id", str automation_id) ]))
    = "Deleted automation " ^ automation_id ^ ".");

  (* machine list + transfer validation + unforward *)
  let machines = output_of (call "machine.list" (obj [])) in
  check "machine list"
    (contains
       (Json.to_string (Tool_namespace_wire.json_of_message machines))
       "\"machines\"");
  check "machine copy local only"
    (contains
       (error_of
          (call "machine.copy"
             (obj [ ("from", str "/tmp/a"); ("to", str "/tmp/b") ])))
       "At least one path must be on a machine");
  check "machine unforward unknown"
    (match output_of (call "machine.unforward" (obj [ ("id", str "nope") ])) with
    | Message.Object fields ->
        List.assoc_opt "removed" fields = Some (Message.Bool false)
    | _ -> false);

  (* MCP refusal wording *)
  check "mcp events unknown"
    (contains
       (error_of
          (call "opencode.list_mcp_events" (obj [ ("server", str "nope") ])))
       "is not connected or sends no events");
  check "mcp resources empty catalog"
    (contains
       (content_of (call "opencode.list_mcp_resources" (obj [])))
       "\"resources\":[]");

  (* gates: disabled groups refuse + leave the model table *)
  let gated_env =
    {
      env with
      gates =
        Tool_namespace_wire.gates_of ~machines:false ~automations:false
          ~artifacts:false ~session_search:false;
    }
  in
  check "gate automation"
    (contains
       (error_of (Tool_namespace_wire.handler gated_env "automation.list" (obj [])))
       "no host service");
  let denied_names =
    Runner_provider.model_tools ~execute_denied:true
      ~gates:gated_env.gates ()
    |> List.map (fun (t : Provider_openai.tool) -> t.name)
  in
  check "gate model table"
    (not (List.mem "machine_list" denied_names)
    && not (List.mem "automation_create" denied_names)
    && not (List.mem "opencode_artifact_create" denied_names)
    && not (List.mem "opencode_session_search" denied_names)
    && List.mem "opencode_session_rename" denied_names);
  let entries =
    Codemode_exec.registry_entries ~gates:gated_env.gates
      ~artifact_description:(Tool_namespace_wire.artifact_create_description ())
      ()
  in
  check "gate catalog entries"
    (not
       (List.exists
          (fun (e : Codemode_exec.tool_entry) -> e.path = "machine.list")
          entries));
  let entries =
    Codemode_exec.registry_entries
      ~artifact_description:(Tool_namespace_wire.artifact_create_description ())
      ()
  in
  check "catalog artifact description"
    (List.exists
       (fun (e : Codemode_exec.tool_entry) ->
         e.path = "opencode.artifact_create"
         && contains e.description "Default provider (local")
       entries);
  check "catalog enclosing namespace description"
    (List.exists
       (fun (e : Codemode_exec.tool_entry) ->
         e.path = "opencode.session.rename"
         && e.namespace_description <> [])
       entries);

  print_endline "test_ns_wire ok"
