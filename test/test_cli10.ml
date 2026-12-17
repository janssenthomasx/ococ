(* Batch24 cli10: payload deep unions, session generate 503,
   oauth-complete order, websearch provider_required, plugin
   JSONC edits, SIMULATE backend, FFF indexer. *)

open Ocaml_opencode_lib

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "%s: expected %S got %S" name expected actual)

let contains hay needle =
  let n = String.length hay and m = String.length needle in
  let rec go i = i + m <= n && (String.sub hay i m = needle || go (i + 1)) in
  go 0

let assert_contains name hay needle =
  if not (contains hay needle) then
    failwith (Printf.sprintf "%s: %S lacks %S" name hay needle)

let req meth path body : Http_server.request =
  { Http_server.method_ = meth; path; query = []; headers = []; body }

let dispatch ctx meth path body =
  match Protocol.match_route ~method_:meth ~path with
  | None -> failwith ("route missing: " ^ meth ^ " " ^ path)
  | Some (route, params) -> (
      match Server_handlers.handler ctx (req meth path body) route params with
      | Some response -> response
      | None -> failwith ("no handler: " ^ path))

let () =
  let store = Session_store.create_store () in
  let ctx = Server_handlers.make_context store in
  let session =
    match Session_store.create store () with
    | Ok session -> session
    | Error _ -> failwith "create session"
  in
  let sid = session.Session.id in
  let prompt body = dispatch ctx "POST" ("/api/session/" ^ sid ^ "/prompt") body in
  (* deep union: agents[{}] missing name, mention/source nesting *)
  let r = prompt {|{"text":"hi","agents":[{}],"resume":false}|} in
  assert_eq "agents missing name status" "400" (string_of_int r.status);
  assert_contains "agents missing name" r.body
    {|Missing key\n  at [\"agents\"][0][\"name\"]|};
  let r =
    prompt
      {|{"text":"hi","files":[{"uri":"file:///x","mention":{}}],"resume":false}|}
  in
  assert_contains "mention missing start" r.body
    {|Missing key\n  at [\"files\"][0][\"mention\"][\"start\"]|};
  let r =
    prompt
      {|{"text":"hi","files":[{"uri":"file:///x","source":{"type":"uri"}}],"resume":false}|}
  in
  assert_contains "source missing uri" r.body
    {|Missing key\n  at [\"files\"][0][\"source\"][\"uri\"]|};
  let r = prompt {|{"text":"hi","skills":[{"id":1}],"resume":false}|} in
  assert_contains "skill id wording" r.body
    {|Expected Skill.ID\n  at [\"skills\"][0][\"id\"]|};
  (* Form.Field variants *)
  let form body = dispatch ctx "POST" ("/api/session/" ^ sid ^ "/form") body in
  let r = form {|{"title":"t","fields":[{"key":"k","type":"multiselect","options":1}]}|} in
  assert_contains "multiselect options" r.body
    {|Expected array\n  at [\"fields\"][0][\"options\"]|};
  let r = form {|{"title":"t","fields":[{"key":"k","type":"external","url":1}]}|} in
  assert_contains "external url" r.body
    {|Expected string\n  at [\"fields\"][0][\"url\"]|};
  let r = form {|{"title":"t","fields":[]}|} in
  assert_contains "fields nonempty" r.body {|Missing key\n  at [\"fields\"][0]|};
  let r =
    form
      {|{"title":"t","fields":[{"key":"k","type":"string","minLength":-1}]}|}
  in
  assert_contains "minLength range" r.body
    "Expected a value greater than or equal to 0";
  (* Permission.Source nested *)
  let r =
    dispatch ctx "POST"
      ("/api/session/" ^ sid ^ "/permission")
      {|{"action":"a","resources":["r"],"source":{"type":"tool"}}|}
  in
  assert_contains "source messageID" r.body
    {|Missing key\n  at [\"source\"][\"messageID\"]|};
  (* generate: files/skills excess stripped, not payload-decoded;
     no hook -> 503 with message before service (errors.ts order) *)
  Server_handlers.generate_hook := None;
  let r =
    dispatch ctx "POST"
      ("/api/session/" ^ sid ^ "/generate")
      {|{"prompt":"hi","files":[1],"model":{"providerID":1}}|}
  in
  assert_eq "generate excess status" "503" (string_of_int r.status);
  assert_eq "generate 503 body"
    {|{"_tag":"ServiceUnavailableError","message":"Session generation is unavailable","service":"session generation"}|}
    r.body;
  (* error envelope order: InvalidRequest message,kind,field *)
  Server_gap.websearch_executor_hook :=
    Some (fun _ -> Error Server_gap.Websearch_provider_required);
  let state = Server_gap.make_state () in
  Server_gap.seed state "websearch"
    [ Json.Object [ ("id", Json.String "exa"); ("name", Json.String "Exa") ] ];
  let r =
    match Protocol.match_route ~method_:"POST" ~path:"/api/websearch" with
    | Some (route, params) ->
        Option.get
          (Server_gap.handler state
             (req "POST" "/api/websearch" {|{"query":"hi"}|})
             route params)
    | None -> failwith "websearch route"
  in
  assert_eq "websearch required status" "400" (string_of_int r.status);
  assert_eq "websearch required body"
    {|{"_tag":"InvalidRequestError","message":"Web search provider is required","kind":"websearch_provider_required","field":"providerID"}|}
    r.body;
  Server_gap.websearch_executor_hook :=
    Some (fun _ -> Error Server_gap.Websearch_disabled);
  let r =
    match Protocol.match_route ~method_:"POST" ~path:"/api/websearch" with
    | Some (route, params) ->
        Option.get
          (Server_gap.handler state
             (req "POST" "/api/websearch" {|{"query":"hi"}|})
             route params)
    | None -> failwith "websearch route"
  in
  assert_contains "websearch disabled" r.body "websearch_disabled";
  Server_gap.websearch_executor_hook := None;
  (* oauth-complete order: integration before attempt *)
  let oauth path body =
    match Protocol.match_route ~method_:"POST" ~path with
    | Some (route, params) ->
        Option.get (Server_gap.handler state (req "POST" path body) route params)
    | None -> failwith ("oauth route " ^ path)
  in
  let r = oauth "/api/integration/nope/connect/oauth/att_nope/complete" "{}" in
  assert_contains "oauth integration first" r.body "IntegrationNotFoundError";
  Server_gap.seed state "integration"
    [ Json.Object [ ("id", Json.String "anthropic") ] ];
  let r =
    oauth "/api/integration/anthropic/connect/oauth/att_nope/complete" "{}"
  in
  assert_contains "oauth attempt second" r.body
    "IntegrationAttemptNotFoundError";
  (* plugin JSONC: comments/formatting survive the plugins edit *)
  let text =
    "{\n  // keep me\n  \"model\": \"x/y\",\n  \"plugins\": [\n    \"plug-a\", // first\n    \"plug-b\",\n  ],\n}\n"
  in
  (match
     Jsonc_edit.modify text [ "plugins" ]
       (Json.Array [ Json.String "plug-b" ])
   with
   | Some updated ->
       assert_eq "jsonc remove"
         "{\n  // keep me\n  \"model\": \"x/y\",\n  \"plugins\": [\n    \"plug-b\"\n  ],\n}\n"
         updated
   | None -> failwith "jsonc modify");
  (match
     Jsonc_edit.modify "{\"plugins\":[\"plug-a\",\"plug-b\"],\"model\":\"x/y\"}\n"
       [ "plugins" ] (Json.Array [ Json.String "plug-b" ])
   with
   | Some updated ->
       assert_eq "jsonc compact"
         "{\"plugins\":[\n    \"plug-b\"\n  ],\"model\":\"x/y\"}\n" updated
   | None -> failwith "jsonc compact modify");
  (match
     Jsonc_edit.modify "{\n  // keep\n  \"model\": \"x/y\"\n}\n" [ "plugins" ]
       (Json.Array [ Json.String "plug-a" ])
   with
   | Some updated ->
       assert_contains "jsonc insert keeps comment" updated "// keep";
       assert_contains "jsonc insert plugins" updated "\"plug-a\""
   | None -> failwith "jsonc insert");
  (* mcp add JSONC *)
  let text =
    Mcp.add_to_config_text "{\n  // keep\n  \"model\": \"p/m\"\n}\n" "fs"
      (Mcp.Local
         {
           command = [ "npx" ];
           cwd = None;
           environment = None;
           disabled = None;
           codemode = None;
           timeout = None;
           protocol = None;
           pool = None;
         })
  in
  assert_contains "mcp jsonc comment" text "// keep";
  assert_contains "mcp jsonc server" text "\"fs\"";
  (* SIMULATE: transport denied, no real network *)
  Unix.putenv "OPENCODE_SIMULATE" "1";
  let request =
    Provider_transport.make_request ~url:"https://example.com/v1"
      ~body:"{}" ()
  in
  (match Provider_transport.send_collect request with
   | Error error ->
       assert_contains "simulate denied" error.message
         "Simulation denied unregistered network destination: POST https://example.com/v1"
   | Ok _ -> failwith "simulate must deny");
  Unix.putenv "OPENCODE_SIMULATE" "0";
  (* FFF indexer: gitignore honoured, empty query lists root+all *)
  let dir = Filename.temp_file "cli10-fff" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  Unix.mkdir (Filename.concat dir ".git") 0o755;
  Unix.mkdir (Filename.concat dir "src") 0o755;
  let write path content =
    let oc = open_out (Filename.concat dir path) in
    output_string oc content;
    close_out oc
  in
  write ".gitignore" "ignored.txt\n";
  write "ignored.txt" "x";
  write "src/main.ml" "x";
  write "README.md" "x";
  let entries =
    Fs_search.find ~directory:dir ~query:"" ~kind:None ~limit:50
  in
  let paths = List.map (fun (e : Fs_search.entry) -> e.path) entries in
  assert_contains "fff root" (String.concat "," paths) "/";
  if List.mem "ignored.txt" paths then
    failwith "fff must honour gitignore";
  if not (List.mem "src/main.ml" paths) then failwith "fff lists files";
  let entries =
    Fs_search.find ~directory:dir ~query:"ignored" ~kind:None ~limit:50
  in
  if
    List.exists
      (fun (e : Fs_search.entry) -> e.path = "ignored.txt")
      entries
  then failwith "fff ignored search";
  Unix.putenv "OPENCODE_DISABLE_FFF" "1";
  (* index cache is per directory; ripgrep layer empty query is [] *)
  let entries =
    Fs_search.find ~directory:dir ~query:"" ~kind:None ~limit:50
  in
  assert_eq "ripgrep empty" "0" (string_of_int (List.length entries));
  Unix.putenv "OPENCODE_DISABLE_FFF" "0";
  print_endline "test_cli10 ok"
