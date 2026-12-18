open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec go i =
    i + m <= n && (String.sub haystack i m = needle || go (i + 1))
  in
  go 0

let drain sub =
  let rec go acc =
    match Server_sse.poll sub with
    | Some (Ok frame) -> go (frame :: acc)
    | _ -> List.rev acc
  in
  go []

let types_of frames =
  List.filter_map
    (fun frame ->
      match Json.parse (String.trim (String.sub frame 5 (String.length frame - 5))) with
      | Ok json -> (
          match Json.find "type" json with
          | Some (Json.String type_) -> Some type_
          | _ -> None)
      | Error _ -> None)
    frames

let () =
  (* --- serve turn events on the SSE bus --- *)
  let bus = Server_sse.create_bus () in
  let producer = Server_events.create bus in
  let sub = Server_sse.subscribe bus () in
  let model : Message.model_ref =
    { id = "m1"; providerID = "p1"; variant = None }
  in
  let publisher =
    Server_events.turn_publisher producer ~session_id:"ses_1"
      ~agent:"build" ~model ~assistant_message_id:"msg_1" ()
  in
  Server_events.turn_begin publisher ();
  Server_events.turn_step_start publisher ~index:1;
  let publish = Server_events.turn_publish_event publisher in
  publish (Turn.Reasoning_start { id = "r1"; native = None });
  publish (Turn.Reasoning_delta { id = "r1"; text = "think"; native = None });
  publish
    (Turn.Reasoning_end { id = "r1"; text = None; native = None });
  publish (Turn.Text_start { id = "t1"; native = None });
  publish (Turn.Text_delta { id = "t1"; text = "hel"; native = None });
  publish (Turn.Text_delta { id = "t1"; text = "lo"; native = None });
  publish (Turn.Text_end { id = "t1"; text = None; native = None });
  publish
    (Turn.Tool_input_start
       {
         id = "call_1";
         name = "read";
         namespace = None;
         providerExecuted = None;
         native = None;
       });
  publish
    (Turn.Tool_input_delta
       { id = "call_1"; name = "read"; namespace = None; text = "{}" });
  publish
    (Turn.Tool_call
       {
         id = "call_1";
         name = "read";
         namespace = None;
         input = Message.Object [];
         providerExecuted = None;
         native = None;
       });
  publish
    (Turn.Tool_progress
       { id = "call_1"; metadata = [ ("toolCalls", Message.Int 1) ] });
  publish
    (Turn.Finish
       {
         finish =
           { Turn.reason = Turn.Tool_calls; detail = None; raw = None };
         usage =
           Some
             {
               Turn.empty_usage with
               nonCachedInputTokens = Some 10.;
               outputTokens = Some 5.;
             };
         native = None;
       });
  publish
    (Turn.Tool_result
       {
         id = "call_1";
         name = "read";
         namespace = None;
         result =
           Message.Object
             [
               ("type", Message.String "text");
               ("value", Message.String "contents");
             ];
         providerExecuted = None;
         native = None;
         metadata = None;
       });
  (* step 2 rotates the assistant message and settles step 1 *)
  Server_events.turn_step_start publisher ~index:2;
  let second_id = Server_events.turn_assistant_message_id publisher in
  assert_true "step2 rotates assistant id" (second_id <> "msg_1");
  publish (Turn.Text_start { id = "t2"; native = None });
  publish (Turn.Text_delta { id = "t2"; text = "done"; native = None });
  publish (Turn.Text_end { id = "t2"; text = None; native = None });
  publish
    (Turn.Finish
       {
         finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
         usage = None;
         native = None;
       });
  Server_events.turn_finish publisher ~outcome:(Ok ());
  let frames = drain sub in
  let types = types_of frames in
  let expected =
    [
      "session.execution.started";
      "session.status";
      "session.step.started";
      "session.step.first-token";
      "session.reasoning.started";
      "session.reasoning.delta";
      "session.reasoning.ended";
      "session.text.started";
      "session.text.delta";
      "session.text.ended";
      "session.tool.input.started";
      "session.tool.input.delta";
      "session.tool.input.ended";
      "session.tool.called";
      "session.tool.progress";
      "session.tool.success";
      "session.step.ended";
      "session.step.started";
      "session.step.first-token";
      "session.text.started";
      "session.text.delta";
      "session.text.ended";
      "session.step.streamed";
      "session.step.ended";
      "session.execution.succeeded";
      "session.status";
      "session.idle";
    ]
  in
  if types <> expected then
    failwith
      ("turn event sequence:\n" ^ String.concat "\n" types);
  let all = String.concat "" frames in
  assert_true "text delta batched" (contains all "\"delta\":\"hello\"");
  assert_true "step ended tokens" (contains all "\"input\":10");
  assert_true "tool success content" (contains all "contents");
  assert_true "second step id" (contains all second_id);

  (* failure turn: step.failed + execution.failed + idle *)
  let bus = Server_sse.create_bus () in
  let producer = Server_events.create bus in
  let sub = Server_sse.subscribe bus () in
  let publisher =
    Server_events.turn_publisher producer ~session_id:"ses_2"
      ~agent:"build" ~model ~assistant_message_id:"msg_2" ()
  in
  Server_events.turn_begin publisher ();
  Server_events.turn_publish_event publisher
    (Turn.Text_start { id = "t1"; native = None });
  Server_events.turn_finish publisher
    ~outcome:
      (Error
         {
           Message.type_ = "provider.free-limit";
           message = "Free usage limit reached";
           status = None;
           retryAfterMs = None;
         });
  let types = types_of (drain sub) in
  assert_true "failure sequence"
    (types
    = [
        "session.execution.started";
        "session.status";
        "session.step.started";
        "session.step.first-token";
        "session.text.started";
        "session.step.streamed";
        "session.text.ended";
        "session.step.failed";
        "session.execution.failed";
        "session.status";
        "session.idle";
      ]);

  (* --- web bundle from OPENCODE_WEB_DIR (diskAssets) --- *)
  let dir = Filename.temp_file "server13web" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let write name body =
    let channel = open_out_bin (Filename.concat dir name) in
    output_string channel body;
    close_out channel
  in
  write "index.html" "<html>disk shell</html>";
  write "app.js" "disk-app";
  Unix.mkdir (Filename.concat dir "_assets") 0o755;
  write "_assets/chunk.js" "chunk";
  Http_server.register_web_disk_root dir;
  let req path : Http_server.request =
    { method_ = "GET"; path; query = []; headers = []; body = "" }
  in
  let handler _ _ _ = None in
  let response = Http_server.handle ~handler (req "/app.js") in
  assert_true "disk app.js" (response.body = "disk-app");
  let response = Http_server.handle ~handler (req "/_assets/chunk.js") in
  assert_true "disk chunk" (response.body = "chunk");
  let response = Http_server.handle ~handler (req "/session/abc") in
  assert_true "disk shell fallback" (response.body = "<html>disk shell</html>");
  let response = Http_server.handle ~handler (req "/../secret") in
  assert_true "disk traversal refused" (response.body <> "disk-app");
  write "app.js" "disk-app-v2";
  let response = Http_server.handle ~handler (req "/app.js") in
  assert_true "disk picks up overwrite" (response.body = "disk-app-v2");
  Sys.remove (Filename.concat dir "app.js");
  let response = Http_server.handle ~handler (req "/app.js") in
  assert_true "disk removed 404" (response.status = 404);
  Http_server.register_web_disk_root "";
  Http_server.register_web_assets ~files:[] ~brotli:[];

  (* --- artifact server non-local provider --- *)
  let store = Hashtbl.create 4 in
  let destination = ref "cloud:ws1" in
  let provider : Artifact_provider.provider =
    {
      id = "cloud";
      name = "Cloud";
      capabilities = [ "static"; "spa" ];
      audiences = [ "private"; "public" ];
      default_audience = "private";
      prompt = "cloud prompt";
      destination = (fun _target -> Ok !destination);
      create =
        (fun input ->
          Hashtbl.replace store input.id input.assets;
          Ok { Artifact_provider.url = Some ("https://cloud.example/" ^ input.id); receipt = None });
      update =
        (fun id input ->
          Hashtbl.replace store id input.assets;
          Ok { Artifact_provider.url = Some ("https://cloud.example/" ^ id ^ "/v2"); receipt = None });
      read =
        (fun id _receipt ->
          match Hashtbl.find_opt store id with
          | Some assets -> Ok assets
          | None -> Error "gone");
      delete =
        (fun id _receipt ->
          Hashtbl.remove store id;
          Ok ());
    }
  in
  let registry = Artifact_provider.create_registry () in
  Artifact_provider.add registry provider;
  Artifact_provider.set_default registry "cloud";
  Artifact_provider.active := registry;
  let dir = Filename.temp_file "server13art" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.set_flags state
    (Json.Object [ ("artifacts", Json.Bool true) ]);
  let request_of method_ path ?(body = "") () =
    match
      Http_server.parse_request
        (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
           method_ path (String.length body) body)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  let call method_ path ?body () =
    Http_server.handle ~handler:(Server_gap.handler state)
      (request_of method_ path ?body ())
  in
  let data_of response =
    match Json.parse response.Http_server.body with
    | Ok json -> (
        match Json.find "data" json with
        | Some data -> data
        | None -> failwith ("missing data: " ^ response.body))
    | Error e -> failwith (Json.error_to_string e)
  in
  let str_field name json =
    match Json.find name json with
    | Some (Json.String value) -> Some value
    | _ -> None
  in
  (* providers list: default first *)
  let response = call "GET" "/api/experimental/artifacts/providers" () in
  (match data_of response with
   | Json.Array (first :: _) ->
       assert_true "cloud default first"
         (str_field "id" first = Some "cloud")
   | _ -> failwith "providers shape");
  (* create via default (cloud), spa supported there *)
  let body =
    Json.to_string
      (Json.Object
         [
           ("title", Json.String "Site");
           ( "files",
             Json.Object
               [
                 ( "artifact.json",
                   Json.String {|{"assets":"dist","spa":true}|} );
                 ("dist/index.html", Json.String "<h1>v1</h1>");
               ] );
         ])
  in
  let response = call "POST" "/api/experimental/artifacts" ~body () in
  assert_true "cloud create 200" (response.status = 200);
  let info = data_of response in
  let id = Option.value (str_field "id" info) ~default:"" in
  assert_true "cloud provider recorded"
    (str_field "provider" info = Some "cloud");
  assert_true "cloud url"
    (contains (Option.value (str_field "url" info) ~default:"")
       "cloud.example");
  assert_true "cloud visibility default"
    (str_field "visibility" info = Some "private");
  assert_true "assets stripped to provider"
    (match Hashtbl.find_opt store id with
     | Some assets -> List.mem_assoc "index.html" assets
     | None -> false);
  (* live read merges over snapshot *)
  Hashtbl.replace store id [ ("index.html", "<h1>live</h1>") ];
  let response = call "GET" ("/api/experimental/artifacts/" ^ id) () in
  let content = data_of response in
  assert_true "live source" (str_field "source" content = Some "live");
  (match Json.find "files" content with
   | Some (Json.Object files) ->
       assert_true "live file merged"
         (List.assoc_opt "dist/index.html" files
          = Some (Json.String "<h1>live</h1>"));
       assert_true "manifest kept"
         (List.mem_assoc "artifact.json" files)
   | _ -> failwith "live files shape");
  (* update through provider *)
  let body =
    Json.to_string
      (Json.Object
         [
           ( "files",
             Json.Object
               [
                 ( "artifact.json",
                   Json.String {|{"assets":"dist","spa":true}|} );
                 ("dist/index.html", Json.String "<h1>v2</h1>");
               ] );
         ])
  in
  let response =
    call "PATCH" ("/api/experimental/artifacts/" ^ id) ~body ()
  in
  assert_true "cloud update 200" (response.status = 200);
  assert_true "cloud update url"
    (contains
       (Option.value (str_field "url" (data_of response)) ~default:"")
       "/v2");
  (* destination pin: moved workspace refuses update/delete *)
  destination := "cloud:ws2";
  let response =
    call "PATCH" ("/api/experimental/artifacts/" ^ id) ~body ()
  in
  assert_true "pinned update refused" (response.status >= 400);
  assert_true "pinned wording"
    (contains response.body "Switch back to change or delete it");
  let response = call "DELETE" ("/api/experimental/artifacts/" ^ id) () in
  assert_true "pinned delete refused" (response.status >= 400);
  assert_true "record kept" (Hashtbl.mem store id);
  (* snapshot read while pinned elsewhere *)
  let response = call "GET" ("/api/experimental/artifacts/" ^ id) () in
  assert_true "pinned snapshot source"
    (str_field "source" (data_of response) = Some "snapshot");
  destination := "cloud:ws1";
  let response = call "DELETE" ("/api/experimental/artifacts/" ^ id) () in
  assert_true "cloud delete 204" (response.status = 204);
  assert_true "host deleted" (not (Hashtbl.mem store id));
  (* unknown provider *)
  let body =
    Json.to_string
      (Json.Object
         [
           ("title", Json.String "X");
           ("provider", Json.String "nope");
           ( "files",
             Json.Object [ ("index.html", Json.String "x") ] );
         ])
  in
  let response = call "POST" "/api/experimental/artifacts" ~body () in
  assert_true "unknown provider refused" (response.status >= 400);
  assert_true "unknown provider tag"
    (contains response.body "ProviderNotFoundError");
  Artifact_provider.active := Artifact_provider.create_registry ();
  print_endline "test_server13 ok"
