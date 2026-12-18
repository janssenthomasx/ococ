(* cli wiring batch 12: AISDKNative rewrite/native call sites in
   the catalog, plugin installed ~name, mcp apps flag resolution,
   config observers/tool-output/snapshot registration, worktree
   sqlite store, live overlay on message reads. *)
open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("test_cli_wire3: " ^ name)

let temp_dir () =
  let dir = Filename.temp_file "opencode-wire3-" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  dir

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let mkdir_p path =
  let rec go path =
    if path <> "" && path <> "/" && not (Sys.file_exists path) then begin
      go (Filename.dirname path);
      Unix.mkdir path 0o700
    end
  in
  go path

let fixture =
  {|{
  "anthropic": {
    "id": "anthropic", "name": "Anthropic", "env": ["ANTHROPIC_API_KEY"],
    "models": {
      "claude-x": {
        "id": "claude-x", "type": "chat", "name": "Claude X",
        "release_date": "2026-01-15",
        "modalities": {"input": ["text"], "output": ["text"]},
        "capabilities": {"tools": {"supported": true}, "reasoning": {"supported": false}},
        "api": {"messages": {"sdk": {"aisdk": "@ai-sdk/anthropic"}}}
      },
      "claude-y": {
        "id": "claude-y", "type": "chat", "name": "Claude Y",
        "release_date": "2026-01-15",
        "modalities": {"input": ["text"], "output": ["text"]},
        "capabilities": {"tools": {"supported": true}, "reasoning": {"supported": false}},
        "api": {"messages": {"sdk": {"aisdk": "@ai-sdk/unknown-thing"}}}
      }
    }
  }
}|}

let () =
  (* models-dev.ts route package: aisdk names with a native
     replacement resolve through AISDKNative.native; unknown names
     keep the aisdk: prefix. *)
  let catalog =
    match Models_catalog.decode_catalog_text fixture with
    | Ok catalog -> catalog
    | Error error -> failwith (Json.error_to_string error)
  in
  let claude_x = Option.get (Models_catalog.find_model catalog "anthropic" "claude-x") in
  check "aisdk native package"
    (claude_x.package = Some "@opencode/ai/providers/anthropic");
  let claude_y = Option.get (Models_catalog.find_model catalog "anthropic" "claude-y") in
  let anthropic =
    List.find (fun s -> s.Models_catalog.provider.id = "anthropic") catalog
  in
  check "aisdk unknown prefix"
    (Option.value claude_y.package ~default:anthropic.provider.package
     = "aisdk:@ai-sdk/unknown-thing");

  (* provider.ts/model.ts update rewrite: a configured legacy
     package is replaced by its native package and legacy
     settings headers/extraBody translate to headers/body. *)
  let config =
    match
      Config.parse_text
        {|{
          "providers": {
            "custom": {
              "name": "Custom",
              "package": "aisdk:@ai-sdk/openai-compatible",
              "settings": {
                "baseURL": "https://custom.example/v1",
                "headers": {"x-custom": "1"},
                "extraBody": {"temperature": 0.5}
              },
              "models": {"only": {"name": "Only"}}
            }
          }
        }|}
    with
    | Ok (config, _) -> config
    | Error error -> failwith (Json.error_to_string error)
  in
  let merged, _ = Models_catalog.apply_config catalog config in
  let custom =
    List.find (fun s -> s.Models_catalog.provider.id = "custom") merged
  in
  check "provider rewrite package"
    (custom.provider.package = "@opencode/ai/providers/openai-compatible");
  check "provider rewrite headers"
    (custom.provider.headers = Some [ ("x-custom", "1") ]);
  check "provider rewrite body"
    (match custom.provider.body with
     | Some body ->
         Option.bind (Json.find "temperature" body) Json.as_float = Some 0.5
     | None -> false);
  check "provider rewrite settings drop legacy keys"
    (match custom.provider.settings with
     | Some settings ->
         Json.find "headers" settings = None
         && Json.find "extraBody" settings = None
         && Option.bind (Json.find "baseURL" settings) Json.as_string
            = Some "https://custom.example/v1"
     | None -> false);

  (* plugin/module.ts installed {directory, name}: the name makes
     entrypoint resolution follow package.json main, which the
     local convention (server/index) would miss. *)
  let root = temp_dir () in
  let installed_dir =
    Filename.concat (Filename.concat root "node_modules") "my-plugin"
  in
  mkdir_p installed_dir;
  write (Filename.concat installed_dir "package.json")
    {|{"name":"my-plugin","main":"entry.js"}|};
  write (Filename.concat installed_dir "entry.js") "export default {}";
  let item =
    Plugin_wiring.installed
      {
        Plugin_wiring.target = "my-plugin@1.0.0";
        options = [];
        kind = Plugin_wiring.Configured;
        name = None;
      }
      ~directory:installed_dir ~name:(Some "my-plugin")
  in
  (* JS entries resolve via package.json main, then fail with
     the OCaml-plugin migration error naming that entrypoint
     (Bun/Node plugin host removed). *)
  check "installed entrypoint via name"
    (match Plugin_wiring.entrypoint_of item with
     | Error message ->
         let needle = Filename.concat installed_dir "entry.js" in
         let rec contains i =
           i + String.length needle <= String.length message
           && (String.sub message i (String.length needle) = needle
               || contains (i + 1))
         in
         contains 0
     | Ok _ -> false);
  check "installed features server"
    (Plugin_wiring.features_of item).Plugin.server;

  (* mcp_apps flag: off by default on the latest channel,
     experimental config turns it on; the registry carries the
     resolved value. *)
  let entry experimental =
    Config_load.Document
      {
        path = None;
        info =
          {
            Config.empty with
            Config.extra = [ ("experimental", Json.Object experimental) ];
          };
      }
  in
  let flag entries =
    Server_seed.resolve_flags ~channel:"latest" entries
    |> List.assoc_opt "mcp_apps"
    |> Option.map (fun (state : Server_seed.flag_state) -> state.enabled)
  in
  check "mcp_apps latest default off" (flag [] = Some false);
  check "mcp_apps configured on"
    (flag [ entry [ ("mcp_apps", Json.Bool true) ] ] = Some true);
  check "mcp_apps off"
    (flag [ entry [ ("mcp_apps", Json.Bool false) ] ] = Some false);
  let credentials = Credential.create_store () in
  let registry =
    Mcp_wiring.of_config ~directory:root ~version:"2.5.1" ~apps:false
      ~credentials Config.empty
  in
  check "mcp registry apps" (not registry.Mcp_wiring.apps);

  (* Config observers registration: shell/tool-output/snapshot/
     worktree keys apply at create and reapply on reload. *)
  let paths =
    {
      Global_paths.home = root;
      data = Filename.concat root "data";
      cache = Filename.concat root "cache";
      config = Filename.concat root "config";
      state = Filename.concat root "state";
      tmp = Filename.concat root "tmp";
      bin = Filename.concat root "bin";
      log = Filename.concat root "log";
      repos = Filename.concat root "repos";
      db = Filename.concat root "opencode.db";
    }
  in
  let config_entry info =
    Config_load.Document { path = None; info }
  in
  let wire =
    Config_wire.create ~paths ~directory:root ~project_id:"proj"
      ~entries:
        [
          config_entry
            {
              Config.empty with
              shell = Some "/bin/zsh";
              snapshots = Some false;
              extra =
                [
                  ( "tool_output",
                    Json.Object
                      [
                        ("max_lines", Json.Number "10");
                        ("max_bytes", Json.Number "100");
                      ] );
                  ( "worktree",
                    Json.Object
                      [ ("directory", Json.String "worktrees") ] );
                ];
            };
        ]
  in
  check "observer shell" (wire.Config_wire.shell.Shell_select.shell = Some "/bin/zsh");
  check "observer tool_output limits"
    (wire.tool_output.Tool_output.limits.max_lines = 10
    && wire.tool_output.limits.max_bytes = 100);
  check "observer snapshot disabled"
    (not (Snapshot.enabled wire.snapshot));
  check "observer worktree directory"
    (!(wire.worktree_directory) = Some (Filename.concat root "worktrees"));
  Config_wire.reload wire
    [
      config_entry
        {
          Config.empty with
          extra =
            [
              ( "tool_output",
                Json.Object [ ("max_lines", Json.Number "5") ] );
            ];
        };
    ];
  check "observer reload tool_output"
    (wire.tool_output.limits.max_lines = 5
    && wire.tool_output.limits.max_bytes = Tool_output.max_bytes);
  check "observer reload shell cleared"
    (wire.shell.Shell_select.shell = None);

  (* step.ts tool-output bounding at settlement: a failed tool's
     message is truncated to the configured limits. *)
  let output = Tool_output.create ~data:paths.data () in
  output.limits.max_bytes <- 20;
  let context =
    Tool_loop.make_context ~cwd:root ~session_id:"ses_test"
      ~policy:
        (Permission.from_rules
           [
             [
               {
                 Permission.action = "*";
                 resource = "*";
                 effect = Permission.Allow;
               };
             ];
           ])
      ~tool_output:output ()
  in
  let turn : Turn.result =
    {
      content =
        [
          Message.Tool
            {
              id = "call_1";
              name = "read";
              executed = None;
              native = None;
              state =
                Message.Running
                  {
                    input = [ ("path", Message.String "/nonexistent-xyz") ];
                    metadata = [];
                    data = None;
                  };
              time_created = Message.now_ms ();
              time_ran = None;
              time_completed = None;
            };
        ];
      usage = None;
      tokens =
        {
          Message.input = 0.;
          output = 0.;
          reasoning = 0.;
          cache_read = 0.;
          cache_write = 0.;
        };
      finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
      invalid = [];
      time_first_token = None;
      time_streamed = None;
    }
  in
  let settled = Tool_loop.settle_turn context turn in
  (match settled.settled with
   | [ one ] -> (
       match one.outcome with
       | Tool_loop.Failed error ->
           check "failed tool message bounded"
             (String.starts_with ~prefix:"File not found: /non\n[showing"
                error.message)
       | _ -> check "failed tool outcome" false)
   | _ -> check "one settled" false);

  (* Worktree sqlite store: seed_root writes through the sqlite
     backend and the row is visible from a fresh wiring. *)
  let db_path = Filename.concat root "worktree.db" in
  (match Sqlite_store.open_store db_path with
   | Error _ -> check "open sqlite" false
   | Ok db ->
       ignore
         (Sqlite_store.upsert_project db ~id:"proj" ~worktree:root ());
       let project : Worktree.project =
         { id = "proj"; worktree = root; start_command = None }
       in
       let wiring =
         Worktree_wire.make_sqlite ~db ~data_dir:paths.data
           ~resolve_project:(fun id ->
             if id = "proj" then Some project else None)
           ()
       in
       Worktree_wire.seed_root wiring project;
       let rows =
         Worktree.store_list wiring.service.store ~project_id:"proj"
       in
       check "worktree sqlite seed" (List.length rows = 1));

  (* Live overlay on message reads: streamed text overlays the
     stored part in session.message responses. *)
  let store = Session_store.create_store () in
  let session =
    match Session_store.create store ~projectID:"proj" () with
    | Ok session -> session
    | Error _ -> failwith "create session"
  in
  let model : Message.model_ref =
    { id = "m"; providerID = "p"; variant = None }
  in
  let message =
    Message.assistant ~agent:"build" ~model
      [ Message.Text { text = ""; native = None } ]
  in
  ignore (Session.add_message session message);
  Live_overlay.Live_text.set (Message.id message) "streamed";
  let ctx = Server_handlers.make_context ~directory:root store in
  (match
     Server_handlers.session_message ctx
       [ ("sessionID", session.Session.id); ("messageID", Message.id message) ]
   with
   | Ok response ->
       check "live overlay read"
         (let needle = "streamed" in
          let rec contains i =
            i + String.length needle <= String.length response.body
            && (String.sub response.body i (String.length needle) = needle
               || contains (i + 1))
          in
          contains 0)
   | Error _ -> check "live overlay read" false);
  Live_overlay.Live_text.clear (Message.id message);

  print_endline "test_cli_wire3 ok"
