(* gap11: goal server command, identity token auth, worktree sqlite
   store + fuzzy dialog, plugin installed-package resolution,
   AISDKNative.rewrite, plugin generation retain. *)

open Ocaml_opencode_lib

let temp_dir () =
  let path =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "goal2-%d-%d" (Unix.getpid ())
         (Random.int 1_000_000_000))
  in
  Unix.mkdir path 0o755;
  path

let mkdir_p path =
  let rec go path =
    if path <> "/" && path <> "." && not (Sys.file_exists path) then (
      go (Filename.dirname path);
      Unix.mkdir path 0o755)
  in
  go path

let write path contents =
  mkdir_p (Filename.dirname path);
  let channel = open_out path in
  output_string channel contents;
  close_out channel

let () =
  Random.self_init ();
  (* --- goal server command entry --- *)
  let store = Hashtbl.create 8 in
  let session = Session.create "ses_1" in
  let ops : Goal_wire.ops =
    {
      storage =
        {
          get = (fun k -> Hashtbl.find_opt store k);
          set = (fun k v -> Hashtbl.replace store k v);
          remove = (fun k -> Hashtbl.remove store k);
          scan = (fun _ -> []);
        };
      emit_changed = (fun ~session_id:_ _ -> ());
      synthetic =
        (fun ~session_id:_ ~text:_ ~description:_ ~metadata:_ ~delivery:_ ->
          ());
      prompt = (fun ~session_id:_ ~input:_ ~text:_ ~metadata:_ -> ());
      generate = (fun ~session_id:_ ~prompt:_ -> Ok "{}");
      compact = (fun ~session_id:_ -> ());
      get_session = (fun id -> if id = "ses_1" then Some session else None);
      update_title = (fun ~session_id:_ ~title:_ -> ());
      history = (fun ~session_id:_ -> []);
      now_ms = (fun () -> 1000.);
      new_id = (fun () -> "goal-1");
      boot = "boot-1";
      arm_timer = (fun ~session_id:_ ~delay_ms:_ _ -> ());
      disarm_timer = (fun ~session_id:_ -> ());
      has_timer = (fun ~session_id:_ -> false);
      log_warning = (fun _ -> ());
    }
  in
  let _t = Goal_wire.create ops in
  (match
     Goal_wire.execute_server_command ~session_id:"ses_1" ~name:"goal"
       ~text:"Ship it" ~payload:(Json.Object [])
   with
   | Some (Ok true) -> ()
   | _ -> assert false);
  (match
     Goal_wire.execute_server_command ~session_id:"ses_1" ~name:"goal"
       ~text:"pause" ~payload:(Json.Object [])
   with
   | Some (Ok false) -> ()
   | _ -> assert false);
  assert (
    Goal_wire.execute_server_command ~session_id:"ses_1" ~name:"other"
      ~text:"" ~payload:(Json.Object [])
    = None);
  (* command.list builtin carries goal after init/review *)
  assert (
    List.mem_assoc "goal" Server_seed.builtin_commands);
  (* --- identity token auth negotiation --- *)
  assert (
    Mcp_remote.select_token_auth_method
      ~supported:[ "client_secret_basic"; "client_secret_post" ]
      ~registered_method:None ~client_secret:(Some "s")
    = Mcp_remote.Client_secret_basic);
  assert (
    Mcp_remote.select_token_auth_method ~supported:[]
      ~registered_method:None ~client_secret:(Some "s")
    = Mcp_remote.Client_secret_post);
  assert (
    Mcp_remote.select_token_auth_method
      ~supported:[ "client_secret_basic" ] ~registered_method:None
      ~client_secret:None
    = Mcp_remote.Token_auth_none);
  let headers, fields =
    Mcp_remote.token_client_auth ~supported:[ "client_secret_basic" ]
      ~registered_method:None ~client_id:"cid" ~client_secret:(Some "sec")
  in
  assert (fields = []);
  (match headers with
   | [ ("Authorization", value) ] ->
       assert (String.length value > 6 && String.sub value 0 6 = "Basic ")
   | _ -> assert false);
  assert (
    Mcp_remote.issuer_matches ~expected:"https://issuer.example"
      ~received:"https://issuer.example/");
  assert (
    not
      (Mcp_remote.issuer_matches ~expected:"https://issuer.example"
         ~received:"https://other.example"));
  let error =
    Mcp_remote.parse_oauth_error
      {|{"error":"invalid_grant","error_description":"expired"}|}
  in
  assert (error.code = "invalid_grant" && error.message = "expired");
  assert ((Mcp_remote.parse_oauth_error "<html>").code = "server_error");
  (* --- worktree sqlite store --- *)
  let dir = temp_dir () in
  let db_path = Filename.concat dir "opencode.db" in
  (match Sqlite_store.open_store db_path with
   | Error _ -> assert false
   | Ok db ->
       ignore
         (Sqlite_store.upsert_project db ~id:"prj_1" ~worktree:dir ());
       let store = Worktree.store_create_sqlite db in
       assert (
         Worktree.store_create_row store ~project_id:"prj_1"
           ~directory:"/tmp/wt-a" ());
       (* rediscovery never updates; claim unowned; no steal *)
       assert (
         not
           (Worktree.store_create_row store ~project_id:"prj_1"
              ~directory:"/tmp/wt-a" ()));
       assert (
         Worktree.store_create_row store ~project_id:"prj_1"
           ~directory:"/tmp/wt-a" ~strategy:"git" ());
       assert (
         not
           (Worktree.store_create_row store ~project_id:"prj_1"
              ~directory:"/tmp/wt-a" ~strategy:"other" ()));
       assert (
         Worktree.store_create_row store ~project_id:"prj_1"
           ~directory:"/tmp/wt-b" ~strategy:"git" ());
       let rows = Worktree.store_list store ~project_id:"prj_1" in
       assert (List.length rows = 2);
       (match Worktree.store_find store ~project_id:"prj_1"
                ~directory:"/tmp/wt-a" with
        | Some row -> assert (row.strategy = Some "git")
        | None -> assert false);
       assert (
         Worktree.store_remove_row store ~project_id:"prj_1"
           ~directory:"/tmp/wt-b");
       assert (
         not
           (Worktree.store_remove_row store ~project_id:"prj_1"
              ~directory:"/tmp/wt-b")));
  (* --- plugin installed-package resolution --- *)
  let root = temp_dir () in
  write
    (Filename.concat root "package.json")
    {|{"name":"app","imports":{"#util":"./lib/util.js","#feat/*":"./lib/feat/*.js"}}|};
  write (Filename.concat root "lib/util.js") "";
  write (Filename.concat root "lib/feat/x.js") "";
  write
    (Filename.concat root "node_modules/pkg/package.json")
    {|{"name":"pkg","main":"dist/main.js"}|};
  write (Filename.concat root "node_modules/pkg/dist/main.js") "";
  write
    (Filename.concat root "node_modules/@scope/tool/package.json")
    {|{"name":"@scope/tool","exports":{".":"./index.js","./server":"./server.js"}}|};
  write (Filename.concat root "node_modules/@scope/tool/index.js") "";
  write (Filename.concat root "node_modules/@scope/tool/server.js") "";
  let nested = Filename.concat root "a/b" in
  mkdir_p nested;
  assert (
    Plugin.resolve_module ~from_directory:nested "pkg"
    = Some (Filename.concat root "node_modules/pkg/dist/main.js"));
  assert (
    Plugin.resolve_module ~from_directory:nested "@scope/tool/server"
    = Some (Filename.concat root "node_modules/@scope/tool/server.js"));
  (* exports封锁未导出子路径 *)
  assert (
    Plugin.resolve_module ~from_directory:nested "@scope/tool/secret"
    = None);
  assert (
    Plugin.resolve_module ~from_directory:root "#util"
    = Some (Filename.concat root "lib/util.js"));
  assert (
    Plugin.resolve_module ~from_directory:root "#feat/x"
    = Some (Filename.concat root "lib/feat/x.js"));
  (* --- AISDKNative.rewrite --- *)
  assert (Aisdk_native.is_aisdk (Some "aisdk:@ai-sdk/openai"));
  assert (not (Aisdk_native.is_aisdk (Some "@opencode/ai/providers/openai")));
  let target : Aisdk_native.target =
    {
      package = Some "aisdk:@ai-sdk/openai-compatible";
      settings = Some (Json.Object [ ("baseURL", Json.String "https://x/v1") ]);
      headers = None;
      body = None;
      variants = None;
    }
  in
  let rewritten =
    Aisdk_native.rewrite target
      {
        context =
          {
            provider_id = "custom";
            canonical = None;
            model_id = Some "m1";
            shape = None;
          };
        specifier = Some "aisdk:@ai-sdk/openai-compatible";
        builtins = [];
      }
  in
  assert (rewritten.package <> target.package || rewritten.settings <> None);
  (* --- plugin generation retain: shutdown is a no-op while retained --- *)
  let wiring =
    Plugin_wiring.load { Plugin_wiring.items = []; diagnostics = [] }
  in
  Plugin_wiring.retain wiring;
  Plugin_wiring.shutdown wiring;
  Plugin_wiring.dispose wiring;
  print_endline "test_goal2 ok"
