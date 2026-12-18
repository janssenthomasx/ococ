open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par67: " ^ name)

let stmt action resource effect =
  { Permission.m_action = action; m_resource = resource; m_effect = effect; m_message = "Blocked by configuration policy" }

let request ?save ?(metadata = []) action resources =
  Permission.make_request ~session_id:"ses_test" ~action ~resources ?save
    ~metadata ()

let allow_all =
  Permission.from_rules
    [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ] ]

let () =
  (* tool.use deny blocks even when agent policy allows *)
  let managed = [ stmt "tool.use" "shell:rm *" "deny" ] in
  (match
     Permission.decide ~managed ~policy:allow_all ~saved:[]
       (request "shell" [ "rm -rf /" ])
   with
  | Permission.Denied blocked ->
      check "tool.use deny message"
        (blocked.Permission.reason = Some "Blocked by configuration policy")
  | _ -> check "tool.use deny" false);
  (* earliest statement wins: managed deny before user allow *)
  let managed =
    [ stmt "tool.use" "shell:*" "deny"; stmt "tool.use" "shell:*" "allow" ]
  in
  (match
     Permission.decide ~managed ~policy:allow_all ~saved:[]
       (request "shell" [ "ls" ])
   with
  | Permission.Denied _ -> ()
  | _ -> check "earliest wins" false);
  (* experimental.tool.auto deny forces a required ask, no save *)
  let managed = [ stmt "experimental.tool.auto" "edit:*" "deny" ] in
  (match
     Permission.decide ~managed ~policy:allow_all
       ~saved:[ ("edit", "*") ]
       (request ~save:[ "*" ] "edit" [ "a.txt" ])
   with
  | Permission.Asking req ->
      check "auto ask required" req.Permission.required;
      check "auto ask no save" (req.Permission.save = None)
  | _ -> check "auto ask" false);
  (* unattended + auto deny = denied nobody present *)
  (match
     Permission.decide ~managed ~policy:allow_all ~saved:[]
       ~unattended:
         [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ]
       (request "edit" [ "a.txt" ])
   with
  | Permission.Denied _ -> ()
  | _ -> check "auto unattended deny" false);
  (* permission.save deny ignores saved approvals and strips save *)
  let managed = [ stmt "experimental.permission.save" "read:*" "deny" ] in
  let ask_policy =
    Permission.from_rules
      [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Ask } ] ]
  in
  (match
     Permission.decide ~managed ~policy:ask_policy ~saved:[ ("read", "*") ]
       (request ~save:[ "*" ] "read" [ "a.txt" ])
   with
  | Permission.Asking req -> check "save stripped" (req.Permission.save = None)
  | _ -> check "save deny asks" false);
  (* decision for other actions *)
  check "provider deny"
    (Managed_policy.denied
       [ stmt "provider.use" "openai" "deny" ]
       "provider.use" "openai");
  check "provider default allow"
    (not (Managed_policy.denied [] "provider.use" "openai"));
  (* opaque shell: metadata reason + shell deny -> ask *)
  let managed = [ stmt "tool.use" "shell:git *" "deny" ] in
  (match
     Permission.decide ~managed ~policy:allow_all ~saved:[]
       (request ~metadata:[ ("reason", "unanalyzable") ] "shell"
          [ "echo $(curl x)" ])
   with
  | Permission.Asking _ -> ()
  | _ -> check "opaque shell ask" false);
  (* remote skill pull with injected fetch *)
  let cache = Filename.temp_file "par67-cache" "" in
  Sys.remove cache;
  Unix.mkdir cache 0o755;
  let index =
    {|{"skills":[{"name":"demo","version":"1","files":["SKILL.md","ref/a.md"]},{"name":"../evil","files":["SKILL.md"]},{"name":"nomanifest","files":["x.md"]}]}|}
  in
  let fetch ~url ~headers:_ =
    if Filename.check_suffix url "index.json" then Some (200, index)
    else if Filename.check_suffix url "demo/SKILL.md" then
      Some (200, "---\nname: demo\ndescription: Demo skill\n---\nDo demo.")
    else if Filename.check_suffix url "demo/ref/a.md" then Some (200, "ref")
    else None
  in
  let dirs = Skill_discovery.pull ~fetch ~cache "https://example.com/skills" in
  check "pull one dir" (List.length dirs = 1);
  let root = List.hd dirs in
  check "pull manifest" (Sys.file_exists (Filename.concat root "SKILL.md"));
  check "pull nested"
    (Sys.file_exists (Filename.concat root "ref/a.md"));
  check "pull version file"
    (Sys.file_exists (Filename.concat root ".opencode-version"));
  let skills = Instructions.load_skills ~pull:(fun _ -> dirs)
      [ Instructions.Url_source "https://example.com/skills" ] in
  check "remote skill loaded"
    (List.exists (fun (s : Instructions.skill) -> s.id = "demo") skills);
  (* index failure returns [] even with cache present *)
  let dirs2 =
    Skill_discovery.pull ~fetch:(fun ~url:_ ~headers:_ -> None) ~cache
      "https://example.com/skills"
  in
  check "index failure empty" (dirs2 = []);
  (* version bump with a failing file keeps old cache *)
  let index2 =
    {|{"skills":[{"name":"demo","version":"2","files":["SKILL.md","missing.md"]}]}|}
  in
  let fetch2 ~url ~headers:_ =
    if Filename.check_suffix url "index.json" then Some (200, index2)
    else if Filename.check_suffix url "demo/SKILL.md" then
      Some (200, "---\nname: demo\ndescription: V2\n---\nV2.")
    else None
  in
  let dirs3 = Skill_discovery.pull ~fetch:fetch2 ~cache "https://example.com/skills" in
  check "failed refresh keeps root" (dirs3 = dirs);
  let content =
    let channel = open_in_bin (Filename.concat root "SKILL.md") in
    let text = really_input_string channel (in_channel_length channel) in
    close_in channel;
    text
  in
  check "failed refresh keeps old content"
    (let needle = "Do demo" in
     let rec contains i =
       i + String.length needle <= String.length content
       && (String.sub content i (String.length needle) = needle
          || contains (i + 1))
     in
     contains 0);
  (* is_url URL.canParse semantics *)
  check "is_url upper" (Instructions.is_url "HTTPS://example.com/x");
  check "is_url no slashes" (Instructions.is_url "http:example.com/x");
  check "is_url path" (not (Instructions.is_url "skills/local"));

  (* plugin.use: deny matches spec; wildcard allow never lifts a
     scheme target *)
  check "plugin deny spec"
    (Managed_policy.plugin_denied
       [ stmt "plugin.use" "evil-plugin" "deny" ]
       ~target:"evil-plugin" ~spec:"evil-plugin");
  check "plugin wildcard allow scheme"
    (Managed_policy.plugin_denied
       [
         stmt "plugin.use" "git:*" "allow";
         stmt "plugin.use" "*" "deny";
       ]
       ~target:"git+https://example.com/x" ~spec:"git+https://example.com/x");
  (* server pair + integration connect policy over HTTP *)
  let call_gap state method_ path body =
    let request =
      match
        Http_server.parse_request
          (Printf.sprintf
             "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
             method_ path (String.length body) body)
      with
      | Ok request -> request
      | Error message -> failwith message
    in
    Http_server.handle ~handler:(Server_gap.handler state) request
  in
  let policy action resource effect =
    Json.Object
      [
        ("action", Json.String action);
        ("resource", Json.String resource);
        ("effect", Json.String effect);
      ]
  in
  let state = Server_gap.make_state ~directory:"/work" () in
  Server_gap.set_policies state
    [
      policy "experimental.server.pair" "*" "deny";
      policy "integration.connect" "openai" "deny";
    ];
  Server_gap.seed state "integration"
    [ Json.Object [ ("id", Json.String "openai") ] ];
  let response = call_gap state "POST" "/api/pair" "" in
  check "pair policy 403" (response.Http_server.status = 403);
  let response =
    call_gap state "POST" "/api/integration/openai/connect/key"
      {|{"key":"x"}|}
  in
  check "integration connect policy 400"
    (response.Http_server.status = 400);
  check "integration connect policy kind"
    (match Json.parse response.body with
     | Ok json -> Json.find "kind" json = Some (Json.String "integration_policy")
     | Error _ -> false);
  (* session.skill activation publishes + wakes; resume:false does not *)
  Server_gap.seed Server_gap.default_state "skill"
    [
      Json.Object
        [
          ("id", Json.String "demo");
          ("name", Json.String "Demo");
          ("content", Json.String "Do demo.");
        ];
    ];
  let store = Session_store.create_store () in
  let session =
    match Session_store.create store () with
    | Ok session -> session
    | Error _ -> failwith "create session"
  in
  let published = ref [] in
  let woken = ref [] in
  let ctx =
    Server_handlers.make_context ~directory:"/work"
      ~prompt_wake:(fun id -> woken := id :: !woken)
      ~on_skill_activated:(fun ~session_id ~id ~name ~text ->
        published := (session_id, id, name, text) :: !published)
      store
  in
  let call_session body =
    let request =
      match
        Http_server.parse_request
          (Printf.sprintf
             "POST /api/experimental/session/%s/skill HTTP/1.1\r\nhost: \
              localhost\r\ncontent-length: %d\r\n\r\n%s"
             session.Session.id (String.length body) body)
      with
      | Ok request -> request
      | Error message -> failwith message
    in
    Http_server.handle ~handler:(Server_handlers.handler ctx) request
  in
  let response = call_session {|{"id":"demo","resume":false}|} in
  check "session skill 204" (response.Http_server.status = 204);
  check "session skill published"
    (!published = [ (session.Session.id, "demo", "Demo", "Do demo.") ]);
  check "session skill no wake" (!woken = []);
  let response = call_session {|{"id":"missing"}|} in
  check "session skill missing 404" (response.Http_server.status = 404);

  (* same-document last statement wins; earliest document wins *)
  let doc policies =
    Config_load.Document
      { path = None; info = { Config.empty with policies = Some policies } }
  in
  let pol action resource effect =
    Json.Object
      [
        ("action", Json.String action);
        ("resource", Json.String resource);
        ("effect", Json.String effect);
      ]
  in
  let statements =
    Managed_policy.statements_of_entries
      [ doc [ pol "provider.use" "openai" "deny"; pol "provider.use" "openai" "allow" ] ]
  in
  check "same doc last wins"
    (not (Managed_policy.denied statements "provider.use" "openai"));
  let statements =
    Managed_policy.statements_of_entries
      [
        doc [ pol "provider.use" "openai" "deny" ];
        doc [ pol "provider.use" "openai" "allow" ];
      ]
  in
  check "earliest doc wins"
    (Managed_policy.denied statements "provider.use" "openai");
  (* prompt skills: first mention carries text, repeat does not;
     mention preserved; [] omits *)
  (match
     Server_handlers.materialize_prompt_skills
       (Server_handlers.make_context (Session_store.create_store ()))
       "."
       (match
          Json.parse
            {|{"skills":[{"id":"demo","mention":"@demo"},{"id":"demo","mention":"@demo"}]}|}
        with
       | Ok value -> value
       | Error _ -> failwith "parse")
   with
  | Ok (Some (Json.Array [ first; second ])) ->
      check "first mention text" (Json.find "text" first <> None);
      check "repeat mention no text" (Json.find "text" second = None);
      check "mention preserved"
        (Json.find "mention" second = Some (Json.String "@demo"))
  | _ -> check "prompt skills materialize" false);
  check "empty skills omitted"
    (Server_handlers.materialize_prompt_skills
       (Server_handlers.make_context (Session_store.create_store ()))
       "."
       (Json.Object [ ("skills", Json.Array []) ])
     = Ok None);
  (* serve permission create goes through managed decide and the
     pending request carries metadata.required *)
  Server_gap.set_policies Server_gap.default_state
    [ policy "experimental.tool.auto" "edit:*" "deny" ];
  let request =
    match
      Http_server.parse_request
        (Printf.sprintf
           "POST /api/session/%s/permission HTTP/1.1\r\nhost: \
            localhost\r\ncontent-length: %d\r\n\r\n%s"
           session.Session.id
           (String.length {|{"action":"edit","resources":["a.txt"],"save":["*"]}|})
           {|{"action":"edit","resources":["a.txt"],"save":["*"]}|})
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  let response =
    Http_server.handle ~handler:(Server_handlers.handler ctx) request
  in
  check "permission create ask"
    (match Json.parse response.body with
     | Ok json -> (
         match Json.find "data" json with
         | Some data -> Json.find "effect" data = Some (Json.String "ask")
         | None -> false)
     | Error _ -> false);
  let pending =
    List.find_opt
      (fun (r : Permission.request) -> r.session_id = session.Session.id)
      (Permission.pending_requests ())
  in
  check "permission pending required"
    (match pending with
     | Some r ->
         r.required && r.save = None
         && (match Json.find "metadata" (Server_handlers.permission_request_json r) with
             | Some metadata ->
                 Json.find "required" metadata = Some (Json.Bool true)
             | None -> false)
     | None -> false);
  Server_gap.set_policies Server_gap.default_state [];
  print_endline "par67 ok"
