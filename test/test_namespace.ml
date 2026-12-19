(* Namespace tools in the registry: effective names, qualified Code
   Mode paths, catalog entries, model-table placement, gates, leaf
   validation/content, dispatch through the host handler. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let names tools =
  List.map (fun (t : Provider_openai.tool) -> t.name) tools

let () =
  (* 29 namespace definitions, unique effective names and paths. *)
  check "count" (List.length Tool_namespace.definitions = 29);
  let effective =
    List.map Tool_namespace.effective_name Tool_namespace.definitions
  in
  check "unique effective"
    (List.length (List.sort_uniq String.compare effective) = 29);
  check "flatten session"
    (List.mem "opencode_session_rename" effective
    && List.mem "opencode_worktree_create" effective
    && List.mem "machine_forward" effective
    && List.mem "automation_create" effective
    && List.mem "opencode_artifact_read" effective);
  check "qualified"
    (match Tool_namespace.find_effective "opencode_session_rename" with
    | Some d -> Tool_namespace.qualified_path d = "opencode.session.rename"
    | None -> false);
  check "registry has them"
    (List.for_all
       (fun name -> Tool_loop.find name <> None)
       effective);
  let rename = Option.get (Tool_loop.find "opencode_session_rename") in
  check "definition fields"
    (rename.namespace = Some "opencode.session"
    && rename.leaf_name = "rename"
    && rename.codemode = Tool_loop.Codemode
    && Tool_loop.qualified_path rename = "opencode.session.rename");
  let remove = Option.get (Tool_loop.find "opencode_worktree_remove") in
  check "worktree_remove edit permission + pinned"
    (remove.permission_action = "edit" && remove.pinned);
  let models = Option.get (Tool_loop.find "opencode_models") in
  check "models idempotent" models.idempotent;
  check "namespace descriptions"
    (List.length Tool_namespace.namespace_descriptions = 3);

  (* Plain snapshot: namespace tools stay in Code Mode, direct table
     unchanged; execute denied makes them direct (flattened, sorted). *)
  check "plain direct unchanged"
    (not (List.mem "machine_list" (names (Lazy.force Runner_provider.default_tools))));
  let denied =
    names
      (Runner_provider.model_tools ~execute_denied:true ~todo_enabled:true
         ~websearch:true ())
  in
  check "denied direct includes namespace"
    (List.mem "opencode_session_rename" denied
    && List.mem "machine_list" denied
    && List.mem "automation_delete" denied
    && not (List.mem "execute" denied));
  (* Gates drop gated groups from the direct table. *)
  let gated =
    names
      (Runner_provider.model_tools ~execute_denied:true
         ~gates:
           {
             Tool_namespace.machines = false;
             automations = false;
             artifacts = false;
             session_search = false;
           }
         ())
  in
  check "gates"
    (not (List.mem "machine_list" gated)
    && not (List.mem "automation_list" gated)
    && not (List.mem "opencode_artifact_create" gated)
    && not (List.mem "opencode_session_search" gated)
    && List.mem "opencode_session_rename" gated
    && List.mem "opencode_models" gated);
  (* Schemas exist for every namespace tool. *)
  let denied_tools =
    Runner_provider.model_tools ~execute_denied:true ()
  in
  check "schemas"
    (List.for_all
       (fun name ->
         match
           List.find_opt
             (fun (t : Provider_openai.tool) -> t.name = name)
             denied_tools
         with
         | Some tool ->
             String.length (Tool_loop.json_to_string tool.input_schema) > 20
         | None -> false)
       effective);

  (* Codemode catalog: dotted paths, namespace descriptions. *)
  let entries = Codemode_exec.registry_entries () in
  let paths =
    List.map (fun (e : Codemode_exec.tool_entry) -> e.path) entries
  in
  check "catalog paths"
    (List.mem "opencode.session.rename" paths
    && List.mem "machine.list" paths
    && List.mem "automation.create" paths
    && List.mem "opencode.models" paths
    && not (List.mem "read" paths));
  check "catalog count" (List.length entries = 29);
  let machine_list =
    List.find
      (fun (e : Codemode_exec.tool_entry) -> e.path = "machine.list")
      entries
  in
  check "catalog namespace description"
    (machine_list.namespace_description <> []);

  (* Leaf validation and content wording. *)
  check "rename empty"
    (Tool_namespace.rename_title
       (Message.Object [ ("title", Message.String "  ") ])
     = Error "Session title must not be empty");
  check "artifact source xor"
    (Tool_namespace.artifact_source (Message.Object []) = Error "Pass either files or directory");
  check "transfer no machine"
    (match Tool_namespace.transfer_check ~from:"/tmp/a" ~to_:"/tmp/b" with
    | Error message -> String.starts_with ~prefix:"At least one path" message
    | Ok () -> false);
  check "transfer same machine"
    (match Tool_namespace.transfer_check ~from:"gpu:~/a" ~to_:"gpu:~/b" with
    | Error _ -> true
    | Ok () -> false);
  check "transfer ok"
    (Tool_namespace.transfer_check ~from:"gpu:~/a" ~to_:"/tmp/b" = Ok ());
  check "automation summary"
    (Tool_namespace.automation_list_content ~now:"2026-12-17T00:00:00Z" []
     = "Now: 2026-12-17T00:00:00Z\nNo automations.");
  check "mcp ui filtered" (not (Tool_namespace.mcp_visible "ui://app/view"));
  let entry provider_id id name released family : Tool_namespace.model_entry =
    {
      provider_id;
      provider_name = provider_id;
      id;
      name;
      released;
      family;
    }
  in
  let page, total, next =
    Tool_namespace.models_search ~own:(Some "opencode") ~query:None
      ~provider:None ~all:false ~limit:2 ~offset:0
      [
        entry "anthropic" "claude-1" "Claude 1" 100 (Some "claude");
        entry "anthropic" "claude-2" "Claude 2" 200 (Some "claude");
        entry "opencode" "free-1" "Free 1" 50 None;
      ]
  in
  check "models own first + family hide + paging"
    (total = 2 && next = None
    && List.map (fun (e : Tool_namespace.model_entry) -> e.id) page
       = [ "free-1"; "claude-2" ]);

  (* Dispatch: validation first, then host handler by qualified path;
     no handler settles unavailable, unknown stays unknown. *)
  let allow_all =
    Permission.from_rules
      [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ] ]
  in
  let seen = ref [] in
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test"
      ~policy:allow_all
      ~namespace_handler:(fun path input ->
        seen := path :: !seen;
        ignore input;
        Ok
          ( "Renamed session ses_test to Title.",
            Some
              (Message.Object
                 [
                   ("sessionID", Message.String "ses_test");
                   ("title", Message.String "Title");
                 ]),
            None ))
      ()
  in
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c1" ~name:"opencode_session_rename"
         (Message.Object [ ("title", Message.String "Title") ]))
  in
  check "dispatch handler"
    (!seen = [ "opencode.session.rename" ]
    &&
    match settled.outcome with
    | Tool_loop.Completed _ -> true
    | _ -> false);
  let settled =
    Tool_loop.execute_call context
      (Tool_loop.call ~id:"c2" ~name:"opencode_session_interrupt"
         (Message.Object [ ("sessionID", Message.String "ses_test") ]))
  in
  check "interrupt self refused"
    (match settled.outcome with
    | Tool_loop.Failed error ->
        error.message = "A session can't interrupt itself or a session above it"
    | _ -> false);
  let bare =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test"
      ~policy:allow_all ()
  in
  let settled =
    Tool_loop.execute_call bare
      (Tool_loop.call ~id:"c3" ~name:"machine_list" (Message.Object []))
  in
  check "no handler unavailable"
    (match settled.outcome with
    | Tool_loop.Failed error ->
        String.starts_with ~prefix:"Unable to run machine.list" error.message
    | _ -> false);
  print_endline "test_namespace ok"
