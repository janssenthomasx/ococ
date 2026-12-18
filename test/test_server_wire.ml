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
      (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\n%scontent-length: %d\r\n\r\n%s"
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
  let dir = Filename.temp_file "server_wire" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let flags state =
  Server_gap.set_flags state
    (Json.Object
       [
         ("artifacts", Json.Bool true);
         ("automations", Json.Bool true);
         ("env_secrets", Json.Bool true);
       ])

let seed_integration state =
  Server_gap.seed state "integration"
    [
      Json.Object
        [
          ("id", Json.String "github");
          ("name", Json.String "GitHub");
          ("methods", Json.Array []);
          ("connections", Json.Array []);
        ];
    ]

let () =
  let dir = temp_dir () in
  let db_path = Filename.concat dir "opencode.db" in
  let db =
    match Sqlite_store.open_store db_path with
    | Ok db -> db
    | Error error -> failwith (Sqlite_store.error_to_string error)
  in
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.attach_db state db;
  flags state;
  seed_integration state;

  (* artifact create persists row + snapshot *)
  let response =
    call state "POST" "/api/experimental/artifacts"
      ~body:
        "{\"title\":\"Demo\",\"files\":{\"index.html\":\"<h1>hi</h1>\",\"sub/a.txt\":\"A\"}}"
      ()
  in
  assert_eq "artifact create" "200" (string_of_int response.status);
  let artifact_id = string_field "id" (data_of response) in
  assert_true "artifact snapshot on disk"
    (Sys.file_exists
       (Filename.concat dir ("artifacts/" ^ artifact_id ^ "/index.html")));

  (* automation create + pause persists *)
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

  (* blob create persists bytes under blobs/<sha256> *)
  let response =
    call state "POST" "/api/experimental/blob?name=a.txt"
      ~headers:[ ("content-type", "text/plain") ] ~body:"blob-bytes" ()
  in
  assert_eq "blob create" "200" (string_of_int response.status);
  let blob_id = string_field "id" (data_of response) in
  let hash = Provider_bedrock.sha256_hex "blob-bytes" in
  assert_true "blob bytes on disk"
    (Sys.file_exists (Filename.concat dir ("blobs/" ^ hash)));

  (* secret set persists env_secret row *)
  let response =
    call state "PUT" "/api/experimental/secret"
      ~body:"{\"name\":\"MY_KEY\",\"value\":\"shh\",\"scope\":\"global\"}" ()
  in
  assert_eq "secret set" "200" (string_of_int response.status);

  (* push register + bell + settings persist in kv *)
  let device = "123e4567-e89b-12d3-a456-426614174000" in
  let response =
    call state "PUT" ("/api/experimental/push/device/" ^ device)
      ~body:
        "{\"callbackURL\":\"https://example.com/cb\",\"expiresAt\":9999999999999,\"publicKey\":\"BGsX0fLhLEJH+Lzm5WOkQPJ3A32BLeszoPShOUXYmMKWT+NC4v4af5uO5+tKfA+eFivOM1drMV7Oy7ZAaDe/UfU=\",\"platform\":\"ios\",\"name\":\"phone\"}"
      ()
  in
  assert_eq "push register" "200" (string_of_int response.status);
  let server_key = string_field "publicKey" (data_of response) in
  assert_true "push server key" (server_key <> "");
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

  (* credential create + integration connect land in credential table *)
  let response =
    call state "POST" "/api/credential"
      ~body:
        "{\"id\":\"cred_1\",\"integrationID\":\"github\",\"value\":{\"type\":\"key\",\"key\":\"k1\"}}"
      ()
  in
  assert_eq "credential create" "200" (string_of_int response.status);
  let response =
    call state "POST" "/api/integration/github/connect/key"
      ~body:"{\"key\":\"k2\",\"label\":\"work\"}" ()
  in
  assert_eq "connect key 204" "204" (string_of_int response.status);
  let response =
    call state "POST" "/api/integration/github/connect/external"
      ~body:"{\"methodID\":\"gh-cli\"}" ()
  in
  assert_eq "connect external 204" "204" (string_of_int response.status);
  (match Sqlite_store.credential_all db with
  | Ok entries ->
      assert_eq "credential rows" "3" (string_of_int (List.length entries));
      let active =
        List.filter (fun (entry : Credential.entry) -> entry.active) entries
      in
      assert_eq "one active" "1" (string_of_int (List.length active))
  | Error error -> failwith (Sqlite_store.error_to_string error));

  (* fresh state over the same db reloads everything *)
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.attach_db state db;
  flags state;
  seed_integration state;
  let response =
    call state "GET" ("/api/experimental/artifacts/" ^ artifact_id) ()
  in
  assert_eq "artifact reload get" "200" (string_of_int response.status);
  let response =
    call state "GET"
      ("/api/experimental/artifacts/" ^ artifact_id ^ "/view/")
      ()
  in
  assert_eq "artifact reload view" "<h1>hi</h1>" response.body;
  let response =
    call state "GET" ("/api/experimental/automation/" ^ automation_id) ()
  in
  assert_eq "automation reload status" "paused"
    (string_field "status" (data_of response));
  let response =
    call state "GET" ("/api/experimental/blob/" ^ blob_id ^ "/content") ()
  in
  assert_eq "blob reload content" "blob-bytes" response.body;
  let response = call state "GET" "/api/experimental/secret" () in
  (match data_of response with
  | Json.Array [ item ] ->
      assert_eq "secret reload name" "MY_KEY" (string_field "name" item);
      assert_true "secret reload no value" (Json.find "value" item = None)
  | _ -> failwith "secret reload list");
  let response = call state "GET" "/api/experimental/push" () in
  let data = data_of response in
  (match Json.find "devices" data with
  | Some (Json.Array [ item ]) ->
      assert_eq "push reload device" device (string_field "id" item);
      assert_true "push reload no callback"
        (Json.find "callbackURL" item = None)
  | _ -> failwith "push reload devices");
  (match Json.find "settings" data with
  | Some settings ->
      assert_true "push reload paused"
        (Json.find "paused" settings = Some (Json.Bool true))
  | None -> failwith "push reload settings");
  (* re-register with same phone key keeps the server key *)
  let response =
    call state "PUT" ("/api/experimental/push/device/" ^ device)
      ~body:
        "{\"callbackURL\":\"https://example.com/cb2\",\"expiresAt\":9999999999999,\"publicKey\":\"BGsX0fLhLEJH+Lzm5WOkQPJ3A32BLeszoPShOUXYmMKWT+NC4v4af5uO5+tKfA+eFivOM1drMV7Oy7ZAaDe/UfU=\",\"platform\":\"ios\",\"name\":\"phone\"}"
      ()
  in
  assert_eq "push re-register keeps key" server_key
    (string_field "publicKey" (data_of response));
  let response = call state "GET" "/api/credential" () in
  (match data_of response with
  | Json.Array items ->
      assert_eq "credential reload rows" "3"
        (string_of_int (List.length items))
  | _ -> failwith "credential reload list");

  (* deletes remove persisted rows *)
  let response =
    call state "DELETE" ("/api/experimental/artifacts/" ^ artifact_id) ()
  in
  assert_eq "artifact delete" "204" (string_of_int response.status);
  assert_true "artifact snapshot removed"
    (not
       (Sys.file_exists (Filename.concat dir ("artifacts/" ^ artifact_id))));
  let response =
    call state "DELETE" ("/api/experimental/blob/" ^ blob_id) ()
  in
  assert_eq "blob delete" "204" (string_of_int response.status);
  assert_true "blob bytes removed"
    (not (Sys.file_exists (Filename.concat dir ("blobs/" ^ hash))));
  let response =
    call state "DELETE" "/api/experimental/secret?name=MY_KEY&scope=global" ()
  in
  assert_eq "secret delete" "204" (string_of_int response.status);
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.attach_db state db;
  flags state;
  let response =
    call state "GET" ("/api/experimental/artifacts/" ^ artifact_id) ()
  in
  assert_eq "artifact gone after reload" "404"
    (string_of_int response.status);
  let response = call state "GET" "/api/experimental/secret" () in
  (match data_of response with
  | Json.Array [] -> ()
  | _ -> failwith "secret gone after reload");

  (* hook dispatch: websearch executor + rpc handler registries *)
  Server_gap.websearch_executor_hook :=
    Some
      (fun payload ->
        Ok
          (Json.Object
             [
               ("providerID", Json.String "fake");
               ("query", Option.value (Json.find "query" payload) ~default:Json.Null);
               ("results", Json.Array []);
             ]));
  let response =
    call state "POST" "/api/websearch"
      ~body:"{\"query\":\"hello\"}" ()
  in
  assert_eq "websearch hook status" "200" (string_of_int response.status);
  assert_eq "websearch hook provider" "fake"
    (string_field "providerID" (data_of response));
  Server_gap.websearch_executor_hook := None;
  Server_gap.rpc_handler_hook :=
    Some
      (fun ~rpc_id ~method_ ~input ->
        if rpc_id = "demo" && method_ = "echo" then
          Ok input
        else Error ("rpc.not_found", "RPC not found: " ^ rpc_id, None));
  let response =
    call state "POST" "/api/rpc/demo/echo"
      ~body:"{\"input\":{\"x\":1}}" ()
  in
  assert_eq "rpc hook status" "200" (string_of_int response.status);
  let response =
    call state "POST" "/api/rpc/nope/echo" ~body:"{}" ()
  in
  assert_true "rpc hook error" (response.status >= 400);
  assert_true "rpc hook tag" (tag_of response <> "");
  Server_gap.rpc_handler_hook := None;
  print_endline "test_server_wire ok"
