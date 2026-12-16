open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let request_of method_ path ?(headers = []) ?(body = "") () =
  let header_lines =
    List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers
    |> String.concat ""
  in
  match
    Http_server.parse_request
      (Printf.sprintf "%s %s HTTP/1.1\r\n%scontent-length: %d\r\n\r\n%s"
         method_ path header_lines (String.length body) body)
  with
  | Ok request -> request
  | Error message -> failwith message

let call state method_ path ?headers ?body () =
  Http_server.handle ~handler:(Server_gap.handler state)
    (request_of method_ path ?headers ?body ())

let json_of response =
  match Json.parse response.Http_server.body with
  | Ok value -> value
  | Error e -> failwith (Json.error_to_string e)

let string_field name json =
  match Json.find name json with Some (Json.String s) -> s | _ -> ""

let data_of response =
  match Json.find "data" (json_of response) with
  | Some data -> data
  | None -> failwith "missing data envelope"

let tag_of response = string_field "_tag" (json_of response)

let temp_dir () =
  let dir = Filename.temp_file "server2" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let () =
  (* protocol census: ServerDefinitions events + error table *)
  List.iter
    (fun type_ ->
      assert_true ("event " ^ type_) (Protocol.is_event_type type_))
    [
      "session.asset.added";
      "session.asset.updated";
      "session.asset.removed";
      "worktree.updated";
      "worktree.resolved";
    ];
  assert_true "durable worktree.resolved"
    (Protocol.is_durable_event_type "worktree.resolved");
  assert_true "ephemeral text delta"
    (not (Protocol.is_durable_event_type "session.text.delta"));
  assert_true "durable text ended"
    (Protocol.is_durable_event_type "session.text.ended");
  assert_true "vcs init error status"
    (Protocol.error_status "VcsInitNotSupportedError" = Some 501);
  assert_true "217 routes" (List.length Protocol.routes = 217);

  (* fs: read/list/find/write/watch over a temp location *)
  let dir = temp_dir () in
  Unix.mkdir (dir ^ "/sub") 0o755;
  write_file (dir ^ "/hello.txt") "hello world";
  write_file (dir ^ "/sub/nested.md") "# nested";
  let state = Server_gap.make_state ~directory:dir () in
  let response = call state "GET" "/api/fs/read/hello.txt" () in
  assert_eq "fs.read status" "200" (string_of_int response.status);
  assert_eq "fs.read body" "hello world" response.body;
  assert_true "fs.read etag"
    (List.mem_assoc "etag" response.headers);
  let etag = List.assoc "etag" response.headers in
  let response =
    call state "GET" "/api/fs/read/hello.txt"
      ~headers:[ ("if-none-match", etag) ] ()
  in
  assert_eq "fs.read 304" "304" (string_of_int response.status);
  let response =
    call state "GET" "/api/fs/read/hello.txt"
      ~headers:[ ("range", "bytes=0-4") ] ()
  in
  assert_eq "fs.read range status" "206" (string_of_int response.status);
  assert_eq "fs.read range body" "hello" response.body;
  let response =
    call state "GET" "/api/fs/read/hello.txt"
      ~headers:[ ("range", "bytes=99-100") ] ()
  in
  assert_eq "fs.read 416" "416" (string_of_int response.status);
  let response = call state "GET" "/api/fs/read/../etc/passwd" () in
  assert_eq "fs.read escape 404" "404" (string_of_int response.status);
  assert_eq "fs.read escape tag" "FileNotFoundError" (tag_of response);
  let response = call state "GET" "/api/fs/list" () in
  assert_eq "fs.list status" "200" (string_of_int response.status);
  (match data_of response with
  | Json.Array entries ->
      assert_true "fs.list entries" (List.length entries = 2);
      assert_eq "fs.list dir first" "sub/"
        (string_field "path" (List.hd entries))
  | _ -> failwith "fs.list data");
  let response = call state "GET" "/api/fs/find?query=nested" () in
  (match data_of response with
  | Json.Array (first :: _) ->
      assert_eq "fs.find hit" "sub/nested.md" (string_field "path" first)
  | _ -> failwith "fs.find data");
  let response =
    call state "POST" "/api/experimental/fs/write?path=out/deep.txt"
      ~body:"written" ()
  in
  assert_eq "fs.write status" "200" (string_of_int response.status);
  assert_true "fs.write file"
    (Sys.file_exists (dir ^ "/out/deep.txt"));
  let response =
    call state "POST" "/api/experimental/fs/watch"
      ~body:"{\"path\":\"hello.txt\"}" ()
  in
  assert_eq "fs.watch 204" "204" (string_of_int response.status);
  let response =
    call state "POST" "/api/experimental/fs/watch"
      ~body:"{\"path\":\"missing.txt\"}" ()
  in
  assert_eq "fs.watch missing 404" "404" (string_of_int response.status);
  let response =
    call state "DELETE" "/api/experimental/fs/watch"
      ~body:"{\"path\":\"hello.txt\"}" ()
  in
  assert_eq "fs.unwatch 204" "204" (string_of_int response.status);

  (* vcs: init/info/branches/status/diff/base in a temp repo *)
  let repo = temp_dir () in
  let state = Server_gap.make_state ~directory:repo () in
  let response = call state "GET" "/api/vcs" () in
  (match data_of response with
  | Json.Object fields ->
      assert_true "vcs no provider" (not (List.mem_assoc "provider" fields))
  | _ -> failwith "vcs info");
  let response = call state "POST" "/api/vcs/init?provider=bogus" () in
  assert_eq "vcs.init unknown" "400" (string_of_int response.status);
  let response = call state "POST" "/api/vcs/init" () in
  assert_eq "vcs.init 204" "204" (string_of_int response.status);
  let response = call state "POST" "/api/vcs/init" () in
  assert_eq "vcs.init conflict" "409" (string_of_int response.status);
  assert_eq "vcs.init conflict tag" "ConflictError" (tag_of response);
  write_file (repo ^ "/a.txt") "one\ntwo\n";
  let response = call state "GET" "/api/vcs/status" () in
  (match data_of response with
  | Json.Array (first :: _) ->
      assert_eq "vcs.status file" "a.txt" (string_field "file" first);
      assert_eq "vcs.status kind" "added" (string_field "status" first)
  | _ -> failwith "vcs.status data");
  let response = call state "GET" "/api/vcs/diff?mode=working" () in
  assert_eq "vcs.diff status" "200" (string_of_int response.status);
  let response = call state "GET" "/api/vcs/branch" () in
  assert_eq "vcs.branch status" "200" (string_of_int response.status);
  let response = call state "GET" "/api/vcs/base" () in
  assert_eq "vcs.base status" "200" (string_of_int response.status);

  (* websearch / rpc / job / skill.file / debug evict *)
  let response =
    call state "POST" "/api/websearch" ~body:"{\"query\":\"x\"}" ()
  in
  assert_eq "websearch provider required" "400"
    (string_of_int response.status);
  let response =
    call state "POST" "/api/websearch"
      ~body:"{\"query\":\"x\",\"providerID\":\"nope\"}" ()
  in
  assert_true "websearch not found message"
    (String.length (string_field "message" (json_of response)) > 0);
  let response =
    call state "POST" "/api/rpc/my-rpc/do-thing" ~body:"{\"input\":1}" ()
  in
  assert_eq "rpc unavailable status" "400" (string_of_int response.status);
  assert_eq "rpc unavailable tag" "RpcError" (tag_of response);
  assert_eq "rpc unavailable type" "rpc.unavailable"
    (string_field "type" (json_of response));
  let response =
    call state "POST" "/api/experimental/job/job_1/cancel" ()
  in
  assert_eq "job.cancel 204" "204" (string_of_int response.status);
  Server_gap.seed state "skill"
    [
      Json.Object
        [
          ("id", Json.String "demo");
          ("name", Json.String "demo");
          ("location", Json.String (dir ^ "/SKILL.md"));
        ];
    ];
  write_file (dir ^ "/extra.txt") "skill file";
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.seed state "skill"
    [
      Json.Object
        [
          ("id", Json.String "demo");
          ("name", Json.String "demo");
          ("location", Json.String (dir ^ "/SKILL.md"));
        ];
    ];
  let response =
    call state "GET" "/api/experimental/skill/demo/file/extra.txt" ()
  in
  assert_eq "skill.file status" "200" (string_of_int response.status);
  assert_eq "skill.file body" "skill file" response.body;
  let response =
    call state "GET" "/api/experimental/skill/nope/file/extra.txt" ()
  in
  assert_eq "skill.file 404 tag" "SkillNotFoundError" (tag_of response);
  let response = call state "DELETE" "/api/debug/location" () in
  assert_eq "debug evict 204" "204" (string_of_int response.status);

  (* integration / mcp / plugin *)
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.seed state "integration"
    [
      Json.Object
        [
          ("id", Json.String "github");
          ("name", Json.String "GitHub");
          ( "methods",
            Json.Array
              [
                Json.Object
                  [
                    ("type", Json.String "command");
                    ("id", Json.String "gh");
                    ("label", Json.String "gh");
                    ("command", Json.Array [ Json.String "gh" ]);
                  ];
              ] );
          ("connections", Json.Array []);
        ];
    ];
  let response = call state "GET" "/api/integration/github" () in
  assert_eq "integration.get" "200" (string_of_int response.status);
  let response = call state "GET" "/api/integration/nope" () in
  assert_eq "integration.get 404" "IntegrationNotFoundError"
    (tag_of response);
  let response =
    call state "POST" "/api/integration/github/connect/key"
      ~body:"{\"key\":\"secret\"}" ()
  in
  assert_eq "integration key 204" "204" (string_of_int response.status);
  let response =
    call state "POST" "/api/integration/github/connect/oauth"
      ~body:"{\"methodID\":\"oauth\"}" ()
  in
  assert_eq "oauth connect 200" "200" (string_of_int response.status);
  let attempt_id = string_field "attemptID" (data_of response) in
  assert_true "oauth attempt id" (attempt_id <> "");
  let response =
    call state "GET"
      ("/api/integration/github/connect/oauth/" ^ attempt_id)
      ()
  in
  assert_eq "oauth status pending" "pending"
    (string_field "status" (data_of response));
  let response =
    call state "POST"
      ("/api/integration/github/connect/oauth/" ^ attempt_id ^ "/complete")
      ~body:"{}" ()
  in
  assert_eq "oauth complete 204" "204" (string_of_int response.status);
  let response =
    call state "GET" "/api/integration/github/connect/oauth/nope" ()
  in
  assert_eq "oauth status 404" "IntegrationAttemptNotFoundError"
    (tag_of response);
  let response =
    call state "POST" "/api/integration/github/connect/command"
      ~body:"{\"methodID\":\"missing\"}" ()
  in
  assert_eq "command method 404" "IntegrationMethodNotFoundError"
    (tag_of response);
  let response =
    call state "POST" "/api/integration/github/connect/command"
      ~body:"{\"methodID\":\"gh\"}" ()
  in
  assert_eq "command connect 200" "200" (string_of_int response.status);

  let response =
    call state "PUT" "/api/experimental/mcp/demo"
      ~body:"{\"config\":{\"type\":\"local\",\"command\":[\"true\"]}}" ()
  in
  assert_eq "mcp.add 204" "204" (string_of_int response.status);
  let response =
    call state "POST" "/api/experimental/mcp/demo/connect" ()
  in
  assert_eq "mcp.connect 204" "204" (string_of_int response.status);
  let response =
    call state "POST" "/api/experimental/mcp/nope/connect" ()
  in
  assert_eq "mcp.connect 404" "McpServerNotFoundError" (tag_of response);
  let response = call state "GET" "/api/mcp/resource" () in
  assert_eq "mcp catalog 200" "200" (string_of_int response.status);
  let response =
    call state "POST" "/api/experimental/client-mcp/token?name=client1" ()
  in
  assert_eq "mcp token forbidden" "403" (string_of_int response.status);
  let response =
    call state "POST" "/api/experimental/client-mcp/token?name=client1"
      ~headers:[ ("x-opencode-ticket", "1") ] ()
  in
  assert_eq "mcp token 200" "200" (string_of_int response.status);
  assert_true "mcp token ticket"
    (string_field "ticket" (data_of response) <> "");
  let response =
    call state "DELETE" "/api/experimental/mcp/demo" ()
  in
  assert_eq "mcp.remove 204" "204" (string_of_int response.status);

  Server_gap.seed state "plugin"
    [
      Json.Object
        [
          ("id", Json.String "plug");
          ( "source",
            Json.Object
              [
                ("type", Json.String "package");
                ("target", Json.String "plug@1");
              ] );
          ("features", Json.Object []);
          ( "state",
            Json.Object [ ("status", Json.String "active") ] );
        ];
    ];
  let response = call state "GET" "/api/plugin/gui?id=plug" () in
  assert_eq "plugin.gui 404" "PluginNotFoundError" (tag_of response);
  let response =
    call state "POST" "/api/plugin/check" ~body:"{\"target\":\"nope\"}" ()
  in
  assert_eq "plugin.check unknown" "400" (string_of_int response.status);
  let response = call state "POST" "/api/plugin/check" ~body:"{}" () in
  assert_eq "plugin.check 200" "200" (string_of_int response.status);
  let response =
    call state "POST" "/api/plugin/update"
      ~body:"{\"targets\":[\"nope\"]}" ()
  in
  assert_eq "plugin.update unknown" "400" (string_of_int response.status);

  (* push lifecycle *)
  let device = "123e4567-e89b-12d3-a456-426614174000" in
  let response =
    call state "PUT" ("/api/experimental/push/device/" ^ device)
      ~body:
        "{\"callbackURL\":\"https://example.com/cb\",\"expiresAt\":9999999999999,\"publicKey\":\"BGsX0fLhLEJH+Lzm5WOkQPJ3A32BLeszoPShOUXYmMKWT+NC4v4af5uO5+tKfA+eFivOM1drMV7Oy7ZAaDe/UfU=\",\"platform\":\"ios\",\"name\":\"phone\"}"
      ()
  in
  assert_eq "push register 200" "200" (string_of_int response.status);
  assert_true "push public key"
    (string_field "publicKey" (data_of response) <> "");
  let response = call state "GET" "/api/experimental/push" () in
  (match Json.find "devices" (data_of response) with
  | Some (Json.Array [ _ ]) -> ()
  | _ -> failwith "push devices");
  let response =
    call state "PUT"
      ("/api/experimental/push/device/" ^ device ^ "/session/ses_1")
      ~body:"{\"level\":\"attention\"}" ()
  in
  assert_eq "push bell" "attention" (string_field "level" (data_of response));
  let response =
    call state "PUT" "/api/experimental/push/settings"
      ~body:"{\"paused\":true}" ()
  in
  assert_eq "push settings" "200" (string_of_int response.status);
  let response =
    call state "DELETE" ("/api/experimental/push/device/" ^ device) ()
  in
  assert_eq "push remove 204" "204" (string_of_int response.status);
  let response =
    call state "PATCH" ("/api/experimental/push/device/" ^ device)
      ~body:"{\"paused\":true}" ()
  in
  assert_eq "push update 404" "PushDeviceNotFoundError" (tag_of response);

  (* artifacts gated, then CRUD + view *)
  let state = Server_gap.make_state ~directory:dir () in
  let response = call state "GET" "/api/experimental/artifacts" () in
  assert_eq "artifacts gated" "403" (string_of_int response.status);
  Server_gap.set_flags state
    (Json.Object [ ("artifacts", Json.Bool true) ]);
  let response =
    call state "POST" "/api/experimental/artifacts"
      ~body:
        "{\"title\":\"Demo\",\"files\":{\"index.html\":\"<h1>hi</h1>\"}}"
      ()
  in
  assert_eq "artifact create" "200" (string_of_int response.status);
  let artifact_id = string_field "id" (data_of response) in
  let response =
    call state "GET" ("/api/experimental/artifacts/" ^ artifact_id) ()
  in
  assert_eq "artifact get" "200" (string_of_int response.status);
  let response =
    call state "GET"
      ("/api/experimental/artifacts/" ^ artifact_id ^ "/view")
      ()
  in
  assert_eq "artifact view redirect" "308" (string_of_int response.status);
  let response =
    call state "GET"
      ("/api/experimental/artifacts/" ^ artifact_id ^ "/view/")
      ()
  in
  assert_eq "artifact view body" "<h1>hi</h1>" response.body;
  let response =
    call state "DELETE" ("/api/experimental/artifacts/" ^ artifact_id) ()
  in
  assert_eq "artifact delete" "204" (string_of_int response.status);

  (* automations gated, then lifecycle *)
  let state = Server_gap.make_state ~directory:dir () in
  let response = call state "GET" "/api/experimental/automation" () in
  assert_eq "automation gated" "403" (string_of_int response.status);
  Server_gap.set_flags state
    (Json.Object [ ("automations", Json.Bool true) ]);
  let response =
    call state "POST" "/api/experimental/automation"
      ~body:
        ("{\"name\":\"nightly\",\"directory\":\"" ^ dir
       ^ "\",\"trigger\":{\"type\":\"every\",\"every\":\"1h\"},\"action\":{\"type\":\"shell\",\"command\":\"true\"}}")
      ()
  in
  assert_eq "automation create" "200" (string_of_int response.status);
  let automation_id = string_field "id" (data_of response) in
  let response =
    call state "POST"
      ("/api/experimental/automation/" ^ automation_id ^ "/pause")
      ()
  in
  assert_eq "automation paused" "paused"
    (string_field "status" (data_of response));
  let response =
    call state "POST"
      ("/api/experimental/automation/" ^ automation_id ^ "/run")
      ()
  in
  assert_eq "automation run paused 400" "400"
    (string_of_int response.status);
  let response =
    call state "POST"
      ("/api/experimental/automation/" ^ automation_id ^ "/resume")
      ()
  in
  assert_eq "automation resumed" "active"
    (string_field "status" (data_of response));
  let response =
    call state "POST"
      ("/api/experimental/automation/" ^ automation_id ^ "/run")
      ()
  in
  assert_eq "automation run 200" "200" (string_of_int response.status);

  (* blobs *)
  let state = Server_gap.make_state ~directory:dir () in
  let response =
    call state "POST" "/api/experimental/blob?name=a.txt"
      ~headers:[ ("content-type", "text/plain") ] ~body:"blob-bytes" ()
  in
  assert_eq "blob create" "200" (string_of_int response.status);
  let blob_id = string_field "id" (data_of response) in
  let response =
    call state "GET" ("/api/experimental/blob/" ^ blob_id ^ "/content") ()
  in
  assert_eq "blob content" "blob-bytes" response.body;
  let response =
    call state "GET" ("/api/experimental/blob/" ^ blob_id ^ "/content")
      ~headers:[ ("range", "bytes=0-3") ] ()
  in
  assert_eq "blob range" "blob" response.body;
  assert_eq "blob range status" "206" (string_of_int response.status);
  let response =
    call state "PATCH" ("/api/experimental/blob/" ^ blob_id)
      ~body:"{\"name\":\"b.txt\"}" ()
  in
  assert_eq "blob update name" "b.txt" (string_field "name" (data_of response));
  let response =
    call state "DELETE" ("/api/experimental/blob/" ^ blob_id) ()
  in
  assert_eq "blob remove" "204" (string_of_int response.status);
  let response =
    call state "GET" ("/api/experimental/blob/" ^ blob_id) ()
  in
  assert_eq "blob gone" "BlobNotFoundError" (tag_of response);

  (* secrets gated, then set/list/remove without leaking value *)
  let state = Server_gap.make_state ~directory:dir () in
  let response = call state "GET" "/api/experimental/secret" () in
  assert_eq "secret gated" "403" (string_of_int response.status);
  Server_gap.set_flags state
    (Json.Object [ ("env_secrets", Json.Bool true) ]);
  let response =
    call state "PUT" "/api/experimental/secret"
      ~body:"{\"name\":\"MY_KEY\",\"value\":\"shh\",\"scope\":\"global\"}" ()
  in
  assert_eq "secret set" "200" (string_of_int response.status);
  assert_true "secret no value"
    (Json.find "value" (data_of response) = None);
  let response =
    call state "PUT" "/api/experimental/secret"
      ~body:"{\"name\":\"PATH\",\"value\":\"x\",\"scope\":\"global\"}" ()
  in
  assert_eq "secret reserved" "400" (string_of_int response.status);
  let response = call state "GET" "/api/experimental/secret" () in
  (match data_of response with
  | Json.Array [ item ] ->
      assert_eq "secret list name" "MY_KEY" (string_field "name" item)
  | _ -> failwith "secret list");
  let response =
    call state "DELETE"
      "/api/experimental/secret?name=MY_KEY&scope=global" ()
  in
  assert_eq "secret remove" "204" (string_of_int response.status);

  (* browser tunnel plain request rejection *)
  let response = call state "GET" "/api/experimental/browser/tunnel" () in
  assert_eq "browser tunnel 400" "400" (string_of_int response.status);

  (* credential / project / permission.saved *)
  let response =
    call state "POST" "/api/credential"
      ~body:
        "{\"id\":\"cred_1\",\"integrationID\":\"github\",\"value\":{\"type\":\"key\",\"key\":\"k\"}}"
      ()
  in
  assert_eq "credential create" "200" (string_of_int response.status);
  let response =
    call state "POST" "/api/credential"
      ~body:
        "{\"id\":\"cred_1\",\"integrationID\":\"github\",\"value\":{\"type\":\"key\",\"key\":\"k\"}}"
      ()
  in
  assert_eq "credential conflict" "409" (string_of_int response.status);
  let response =
    call state "PATCH" "/api/credential/cred_1"
      ~body:"{\"label\":\"work\"}" ()
  in
  assert_eq "credential update" "204" (string_of_int response.status);
  let response = call state "DELETE" "/api/credential/cred_1" () in
  assert_eq "credential remove" "204" (string_of_int response.status);
  Server_gap.seed state "project"
    [
      Json.Object
        [
          ("id", Json.String "prj_1");
          ("canonical", Json.String dir);
          ("sandboxes", Json.Array []);
        ];
    ];
  let response =
    call state "PATCH" "/api/project/prj_1" ~body:"{\"name\":\"Demo\"}" ()
  in
  assert_eq "project update name" "Demo"
    (string_field "name" (json_of response));
  let response =
    call state "PATCH" "/api/project/nope" ~body:"{}" ()
  in
  assert_eq "project update 404" "ProjectNotFoundError" (tag_of response);
  Server_gap.seed state "permission_saved"
    [
      Json.Object
        [
          ("id", Json.String "psv_1");
          ("projectID", Json.String "prj_1");
          ("action", Json.String "read");
          ("resource", Json.String "*");
        ];
    ];
  let response =
    call state "PATCH" "/api/permission/saved/psv_1"
      ~body:"{\"resource\":\"src/**\"}" ()
  in
  assert_eq "saved update" "src/**"
    (string_field "resource" (data_of response));
  let response =
    call state "PATCH" "/api/permission/saved/nope" ~body:"{}" ()
  in
  assert_eq "saved 404" "PermissionSavedNotFoundError" (tag_of response);

  (* session operations through Server_handlers *)
  let store = Session_store.create_store () in
  let session =
    match Session_store.create store ~title:"demo" () with
    | Ok session -> session
    | Error _ -> failwith "create session"
  in
  let session_id = Session.id session in
  let ctx =
    Server_handlers.make_context ~directory:dir ~project_id:"prj_1" store
  in
  let scall method_ path ?headers ?body () =
    Http_server.handle ~handler:(Server_handlers.handler ctx)
      (request_of method_ path ?headers ?body ())
  in
  let base = "/api/session/" ^ session_id in
  let response =
    scall "POST" (base ^ "/permission")
      ~body:"{\"action\":\"read\",\"resources\":[\"src/**\"]}" ()
  in
  assert_eq "permission create" "200" (string_of_int response.status);
  assert_eq "permission effect ask" "ask"
    (string_field "effect" (data_of response));
  let request_id = string_field "id" (data_of response) in
  let response = scall "GET" (base ^ "/permission") () in
  (match data_of response with
  | Json.Array [ _ ] -> ()
  | _ -> failwith "permission list");
  let response =
    scall "POST" (base ^ "/permission/" ^ request_id ^ "/reply")
      ~body:"{\"decision\":\"once\"}" ()
  in
  assert_eq "permission reply" "204" (string_of_int response.status);
  let response =
    scall "POST" (base ^ "/command")
      ~body:"{\"name\":\"nope\",\"text\":\"\"}" ()
  in
  assert_eq "command not found" "CommandNotFoundError" (tag_of response);
  let response =
    scall "POST" (base ^ "/synthetic") ~body:"{\"text\":\"note\"}" ()
  in
  assert_eq "synthetic 200" "200" (string_of_int response.status);
  assert_eq "synthetic type" "synthetic"
    (string_field "type" (data_of response));
  let response =
    scall "POST" (base ^ "/shell") ~body:"{\"command\":\"true\"}" ()
  in
  assert_eq "shell 204" "204" (string_of_int response.status);
  let response =
    scall "POST" ("/api/experimental/session/" ^ session_id ^ "/wait") ()
  in
  assert_eq "wait 204" "204" (string_of_int response.status);
  let response = scall "POST" (base ^ "/background") () in
  assert_eq "background 204" "204" (string_of_int response.status);
  let response =
    scall "PUT" (base ^ "/environment")
      ~body:"{\"variables\":{\"A\":\"1\"}}" ()
  in
  assert_eq "environment 204" "204" (string_of_int response.status);
  let response =
    scall "POST" (base ^ "/view") ~body:"{\"idle\":123}" ()
  in
  assert_eq "view 204" "204" (string_of_int response.status);
  let response = scall "GET" (base ^ "/context") () in
  assert_eq "context 200" "200" (string_of_int response.status);
  let response =
    scall "GET"
      ("/api/experimental/session/" ^ session_id ^ "/context/usage")
      ()
  in
  assert_eq "context usage" session_id
    (string_field "sessionID" (data_of response));
  let response =
    scall "GET"
      ("/api/experimental/session/" ^ session_id ^ "/context/raw")
      ()
  in
  assert_eq "context raw 200" "200" (string_of_int response.status);
  let response =
    scall "GET" ("/api/experimental/session/" ^ session_id ^ "/asset") ()
  in
  assert_eq "asset gated 503" "503" (string_of_int response.status);
  let response =
    scall "GET" ("/api/experimental/session/" ^ session_id ^ "/log") ()
  in
  assert_eq "log 200" "200" (string_of_int response.status);
  assert_true "log synced"
    (let needle = "log.synced" in
     let rec go i =
       i + String.length needle <= String.length response.body
       && (String.sub response.body i (String.length needle) = needle
          || go (i + 1))
     in
     go 0);
  let response =
    scall "GET" "/api/experimental/session/stats?timezone=Bogus/Zone" ()
  in
  assert_eq "stats bad tz" "400" (string_of_int response.status);
  let response = scall "GET" "/api/experimental/session/stats" () in
  assert_eq "stats 200" "200" (string_of_int response.status);
  let entries =
    "/api/experimental/session/" ^ session_id ^ "/instructions/entries"
  in
  let response =
    scall "PUT" (entries ^ "/my.key") ~body:"{\"value\":{\"a\":1}}" ()
  in
  assert_eq "instructions put" "204" (string_of_int response.status);
  let response = scall "GET" entries () in
  (match data_of response with
  | Json.Array [ item ] ->
      assert_eq "instructions key" "my.key" (string_field "key" item)
  | _ -> failwith "instructions list");
  let response = scall "DELETE" (entries ^ "/my.key") () in
  assert_eq "instructions remove" "204" (string_of_int response.status);
  let response =
    scall "POST" (base ^ "/generate") ~body:"{\"prompt\":\"hi\"}" ()
  in
  assert_eq "generate unavailable" "503" (string_of_int response.status);
  let response =
    scall "GET" ("/api/experimental/session/" ^ session_id ^ "/export") ()
  in
  assert_eq "export 200" "200" (string_of_int response.status);
  let response = scall "GET" (base ^ "/diff") () in
  assert_eq "diff 200" "200" (string_of_int response.status);
  let response =
    scall "POST" "/api/experimental/session/import"
      ~body:
        ("{\"info\":{\"id\":\"" ^ session_id
       ^ "\"},\"messages\":[]}")
      ()
  in
  assert_eq "import conflict" "409" (string_of_int response.status);
  let response =
    scall "POST"
      ("/api/experimental/session/" ^ session_id ^ "/skill")
      ~body:"{\"id\":\"nope\"}" ()
  in
  assert_eq "skill not found" "SkillNotFoundError" (tag_of response);
  let response = scall "GET" "/api/session/ses_missing/context" () in
  assert_eq "context 404" "SessionNotFoundError" (tag_of response);

  print_endline "test_server2 ok"
