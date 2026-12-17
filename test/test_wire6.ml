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
  (* --- codemode extension rows/metadata --- *)
  let handler =
    {
      Codemode_exec.call_tool = (fun _ _ -> Ok (Message.String "done"));
      agents =
        Some
          {
            Codemode_exec.agent =
              (fun _ -> Ok (Message.String "agent-out"));
            llm = (fun _ -> Ok (Message.String "llm-out"));
            agent_start = (fun _ -> Ok (Message.Object []));
            worker = (fun _ _ -> Ok (Message.String "worker-out"));
          };
    }
  in
  let host = Codemode_exec.spawn ~entries:[] ~handler () in
  let mode = { Codemode.plain_mode with full = true; agents = true } in
  let tmp = Filename.temp_file "wire6" ".txt" in
  let progress = ref [] in
  let code =
    Printf.sprintf
      "await Bun.write(%S, 'hello'); const text = await Bun.file(%S).text(); \
       const found = await new Bun.Glob('*.txt').scan({cwd: %S}); const a = await agent('do it', {label: 'lbl'}); const l \
       = await llm('summarize'); return text + a + l"
      tmp tmp (Filename.dirname tmp)
  in
  (match
     Codemode_exec.execute_tool_full host ~session_id:"ses_wire6" ~mode
       ~progress:(fun metadata -> progress := metadata :: !progress)
       (Message.Object [ ("code", Message.String code) ])
   with
  | Ok (result : Codemode_exec.execute_result) ->
      if result.error then failwith ("execute error: " ^ result.text);
      let names =
        List.map
          (fun (c : Codemode_exec.tool_call_record) -> c.name)
          (result.tool_calls : Codemode_exec.tool_call_record list)
      in
      check "extension rows present"
        (names = [ "write"; "read"; "glob"; "agent"; "llm" ]);
      check "extension rows completed"
        (List.for_all
           (fun (c : Codemode_exec.tool_call_record) ->
             c.status = "completed")
           (result.tool_calls : Codemode_exec.tool_call_record list));
      let input_of name =
        List.find_opt
          (fun (c : Codemode_exec.tool_call_record) -> c.Codemode_exec.name = name)
          (result.tool_calls : Codemode_exec.tool_call_record list)
        |> Option.map (fun (c : Codemode_exec.tool_call_record) -> c.Codemode_exec.input)
      in
      check "write row input path"
        (input_of "write"
        = Some (Some (Message.Object [ ("path", Message.String tmp) ])));
      check "glob row input pattern"
        (input_of "glob"
        = Some
            (Some (Message.Object [ ("pattern", Message.String "*.txt") ])));
      check "agent row display"
        (match input_of "agent" with
        | Some (Some (Message.Object fields)) ->
            List.assoc_opt "prompt" fields
            = Some (Message.String "do it")
            && List.assoc_opt "label" fields
               = Some (Message.String "lbl")
        | _ -> false);
      let metadata =
        Codemode_exec.progress_metadata result.files (result.tool_calls : Codemode_exec.tool_call_record list)
      in
      let rendered =
        Json.to_string
          (Acp.json_of_message (Message.Object metadata))
      in
      check "metadata toolCalls carries extension rows"
        (contains rendered "\"tool\":\"write\""
        && contains rendered "\"tool\":\"agent\"")
  | Error message -> failwith ("execute: " ^ message));
  check "progress published for extension rows" (!progress <> []);
  Codemode_exec.shutdown host;
  Sys.remove tmp;

  (* --- ACP replay files/compaction/pagination --- *)
  let user =
    Message.User
      {
        base = Message.base ();
        text = "look";
        files =
          Some
            [
              Message.Object
                [
                  ("name", Message.String "pic.png");
                  ("mime", Message.String "image/png");
                  ("data", Message.String "aGk=");
                ];
              Message.Object
                [
                  ("name", Message.String "notes.txt");
                  ("mime", Message.String "text/plain");
                  ("data", Message.String "aGVsbG8=");
                ];
              Message.Object
                [
                  ("name", Message.String "remote.bin");
                  ("mime", Message.String "application/octet-stream");
                  ( "source",
                    Message.Object
                      [
                        ("type", Message.String "uri");
                        ("uri", Message.String "https://example.com/x.bin");
                      ] );
                ];
              Message.Object
                [
                  ("name", Message.String "local.txt");
                  ("mime", Message.String "text/plain");
                  ( "source",
                    Message.Object
                      [
                        ("type", Message.String "uri");
                        ("uri", Message.String "file:///tmp/local.txt");
                      ] );
                ];
            ];
        agents = None;
        skills = None;
      }
  in
  let updates = Acp.replay_updates ~cwd:"/tmp" user in
  let rendered = Json.to_string (Json.Array updates) in
  check "replay user text + image + resource + link, remote dropped"
    (List.length updates = 4
    && contains rendered "\"type\":\"image\""
    && contains rendered "hello"
    && contains rendered "\"type\":\"resource_link\"");
  let compaction status =
    Message.Compaction
      { base = Message.base (); reason = "auto"; status }
  in
  let completed =
    Message.Compaction_completed
      {
        model = None;
        credentialID = None;
        native_messages = None;
        summary = "sum";
        cost = None;
        tokens = None;
      }
  in
  let standard =
    Acp.replay_updates ~compaction:true ~cwd:"/tmp" (compaction completed)
  in
  check "replay compaction standard"
    (contains (Json.to_string (Json.Array standard)) "compaction_update");
  let marker = Acp.replay_updates ~cwd:"/tmp" (compaction completed) in
  check "replay compaction marker"
    (contains (Json.to_string (Json.Array marker)) "opencode/compaction");
  check "replay running compaction dropped"
    (Acp.replay_updates ~compaction:true ~cwd:"/tmp"
       (compaction (Message.Compaction_running { summary = "" }))
    = []);
  let failed =
    Message.Compaction_failed
      {
        error =
          {
            Message.type_ = "compaction.failed";
            message = "line1\nline2";
            status = None;
            retryAfterMs = None;
          };
        cost = None;
        tokens = None;
      }
  in
  check "replay compaction failed display"
    (contains
       (Json.to_string
          (Json.Array
             (Acp.replay_updates ~compaction:true ~cwd:"/tmp"
                (compaction failed))))
       "Compaction failed");
  (* pagination: 450 messages -> pages of 200/200/50 *)
  let session = Session.create_new () in
  for i = 1 to 450 do
    Session.add_user session (Printf.sprintf "m%d" i)
  done;
  let pages = Acp.replay_pages ~cwd:"/tmp" session in
  check "replay pages 200/200/50"
    (List.map List.length pages = [ 200; 200; 50 ]);

  (* --- ACP live child emit --- *)
  let turn ~session_id:_ ~prompt:_ ~emit:_ = Ok (Json.Object []) in
  let server = Acp.create_server ~turn () in
  let child =
    {
      Acp.child_id = "ses_child";
      parent_id = "ses_root";
      depth = 1;
      child_title = Some "kid";
    }
  in
  let emitted = ref [] in
  server.Acp.current_emit <- Some (fun n -> emitted := n :: !emitted);
  server.Acp.capabilities <-
    { Acp.no_capabilities with child_session_updates = true };
  Acp.emit_child_live server ~root_session_id:"ses_root" child
    (Acp.Child_status { status = "running"; error = None });
  Acp.emit_child_live server ~root_session_id:"ses_root" child
    (Acp.Child_update
       (Acp.agent_message_chunk ~message_id:"msg_1" "hi"));
  let rendered = Json.to_string (Json.Array (List.rev !emitted)) in
  check "child live ext notifications"
    (contains rendered "opencode/session/child_update"
    && contains rendered "\"status\":\"running\""
    && contains rendered "ses_child");
  emitted := [];
  server.Acp.capabilities <- Acp.no_capabilities;
  Acp.emit_child_live server ~root_session_id:"ses_root" child
    (Acp.Child_status { status = "completed"; error = None });
  Acp.emit_child_live server ~root_session_id:"ses_root" child
    (Acp.Child_update
       (Acp.pending_tool_call ~cwd:"/tmp" ~tool_call_id:"call_1"
          ~tool_name:"read" ~input:None));
  let rendered = Json.to_string (Json.Array (List.rev !emitted)) in
  check "child live fallback projected, status dropped"
    (List.length !emitted = 1
    && contains rendered "session/update"
    && contains rendered "ses_child:call_1"
    && contains rendered "kid: ");

  (* --- artifact bundle assets/server_files (Console consumption) --- *)
  let bundle_of files =
    match Server_gap.normalize_artifact_files files with
    | Error _ -> failwith "normalize"
    | Ok files -> (
        match Server_gap.read_artifact_bundle files None None with
        | Ok bundle -> bundle
        | Error _ -> failwith "bundle")
  in
  let server_only =
    bundle_of
      [
        ( "artifact.json",
          "{\"server\":\"server.js\",\"bindings\":[{\"name\":\"DB\",\"kind\":\"sqlite\",\"migrations\":[\"migrations\"]}]}"
        );
        ("server.js", "export default {}");
        ("migrations/001.sql", "create table t (id int)");
        ("stray.txt", "not published");
      ]
  in
  check "server-only assets empty" (server_only.assets = []);
  check "server-only server_files carry bundle+migrations"
    (List.map fst server_only.server_files
    = [ "server.js"; "migrations/001.sql" ]);
  check "server-only published drops stray"
    (not (List.mem_assoc "stray.txt" server_only.published));
  let with_assets =
    bundle_of
      [
        ("artifact.json", "{\"assets\":\"dist\",\"server\":\"server.js\"}");
        ("dist/index.html", "<html></html>");
        ("dist/app.js", "js");
        ("server.js", "srv");
      ]
  in
  check "assets stripped"
    (List.map fst with_assets.assets = [ "index.html"; "app.js" ]);
  check "entry stripped" (with_assets.entry = "index.html");
  check "server_files separate"
    (List.map fst with_assets.server_files = [ "server.js" ]);
  let plain = bundle_of [ ("index.html", "<html></html>"); ("a.txt", "a") ] in
  check "no manifest all assets, no server files"
    (List.length plain.assets = 2 && plain.server_files = []);
  (* Console publish consumes assets only, entry at root *)
  let sent = ref [] in
  let transport : Artifact_provider.console_transport =
   fun ~method_ ~path ~body ->
    sent := (method_, path, body) :: !sent;
    if contains path "prepare" then
      Ok (200, "{\"missing\":[]}")
    else Ok (200, "{\"url\":\"https://console.example/a\"}")
  in
  let storage = Hashtbl.create 4 in
  let provider =
    Artifact_provider.console_provider ~transport
      ~credential:(fun () -> None)
      ~storage_get:(Hashtbl.find_opt storage)
      ~storage_set:(Hashtbl.replace storage)
      ~storage_remove:(Hashtbl.remove storage)
      ~wakes:false
  in
  let input : Artifact_provider.publish_input =
    {
      id = "art_123456";
      title = "My Page";
      entry = with_assets.entry;
      visibility = "private";
      destination = "console:ws";
      manifest = Server_gap.manifest_json with_assets.manifest;
      assets = with_assets.assets;
      server_files = with_assets.server_files;
      receipt = None;
      session_id = None;
    }
  in
  (match provider.create input with
  | Ok published ->
      check "console publish url" (published.url <> None)
  | Error message -> failwith ("console create: " ^ message));
  let prepare_body =
    List.find_map
      (fun (_, path, body) ->
        if contains path "prepare" then body else None)
      !sent
    |> Option.value ~default:""
  in
  check "console prepare assets only, no server files"
    (contains prepare_body "index.html"
    && contains prepare_body "app.js"
    && not (contains prepare_body "server.js"));

  print_endline "test_wire6 ok"
