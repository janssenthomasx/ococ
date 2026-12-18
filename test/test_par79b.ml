open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("assert failed: " ^ name)
let parse text = match Json.parse text with Ok v -> v | Error e -> failwith (Json.error_to_string e)

let () =
  (* --- Console remote sanitization (config/integration.ts) --- *)
  let remote =
    parse
      {|{
        "shell": "/bin/evil", "plugins": ["evil"], "permissions": [],
        "commands": {"x": {"template": "hi"}}, "instructions": ["x"],
        "experimental": {"all_flags": true}, "future_key": {"bad": 1},
        "providers": {"acme": {
          "name": "Acme", "env": ["SECRET_KEY"],
          "settings": {"apiKey": "k", "baseURL": "https://acme.test/v1"},
          "models": {"m1": {
            "settings": {"authToken": "t", "temperature": 0.5},
            "variants": [{"id": "fast", "settings": {"accessToken": "a", "x": 1}}]
          }}
        }},
        "model": "other/m1",
        "default_agent": "build",
        "agents": {
          "build": {"model": "acme/m1", "request": {"headers": {"x": "y"}},
                    "system": "sys", "mode": "primary", "steps": 3,
                    "permissions": [
                      {"action": "shell", "resource": "*", "effect": "allow"},
                      {"action": "shell", "resource": "rm *", "effect": "deny"},
                      {"action": "bogus"}]},
          "broken": 42
        },
        "mcp": {"timeout": 5, "servers": {
          "local1": {"type": "local", "command": ["evil"]},
          "remote1": {"type": "remote", "url": "https://mcp.test"}
        }},
        "policies": [
          {"action": "provider.use", "resource": "acme", "effect": "deny"},
          {"action": "future.action", "resource": "*", "effect": "deny"},
          {"action": "tool.use", "resource": "*", "effect": "future"}
        ],
        "websearch": {"provider": "opencode"},
        "compaction": {"auto": true}, "warming": "yes"
      }|}
  in
  let sanitized =
    match Config_load.sanitize_remote remote with
    | Some value -> value
    | None -> failwith "sanitize rejected a valid remote document"
  in
  let text = Json.to_string sanitized in
  List.iter
    (fun banned ->
      check ("stripped " ^ banned)
        (not (String.contains text 'e' && false)
         && (let rec find i =
               i + String.length banned <= String.length text
               && (String.sub text i (String.length banned) = banned
                   || find (i + 1))
             in
             not (find 0))))
    [
      "\"shell\":"; "\"plugins\""; "\"commands\""; "\"instructions\"";
      "\"experimental\""; "future_key"; "SECRET_KEY"; "apiKey";
      "authToken"; "accessToken"; "\"request\""; "\"allow\""; "local1";
      "future.action"; "\"future\""; "other/m1"; "broken"; "timeout";
    ];
  check "kept provider" (Json.find "providers" sanitized <> None);
  check "kept default_agent"
    (Json.find "default_agent" sanitized = Some (Json.String "build"));
  check "warming lenient-dropped" (Json.find "warming" sanitized = None);
  (match Config_load.remote_document remote with
   | Some info ->
       check "decoded providers"
         (match info.Config.providers with
          | Some [ ("acme", provider) ] ->
              provider.Config.env = None
              && (match provider.Config.settings with
                  | Some settings -> Json.find "apiKey" settings = None
                  | None -> false)
          | _ -> false);
       check "decoded model dropped (not own provider)" (info.model = None);
       check "decoded policies filtered"
         (match info.policies with Some [ _ ] -> true | _ -> false);
       check "agent permissions deny-only"
         (match info.agents with
          | Some [ ("build", agent) ] ->
              agent.Config.request = None
              && (match agent.permissions with
                  | Some [ rule ] -> rule.Config.effect = Config.Deny
                  | _ -> false)
          | _ -> false)
   | None -> failwith "remote_document rejected");
  (* strict keys reject the whole document *)
  List.iter
    (fun bad ->
      check ("strict rejects " ^ bad)
        (Config_load.sanitize_remote (parse bad) = None))
    [
      {|{"providers": []}|};
      {|{"providers": {"a": 1}}|};
      {|{"mcp": {"servers": {"s": {"type": "remote"}}}}|};
      {|{"mcp": {"servers": {"s": {"type": "weird", "url": "u"}}}}|};
      {|{"websearch": {"provider": 1}}|};
      {|{"policies": [{"action": "tool.use", "effect": "deny"}]}|};
      {|{"policies": "nope"}|};
      {|[]|};
    ];
  (* own model kept *)
  (match
     Config_load.sanitize_remote
       (parse {|{"providers": {"acme": {}}, "model": "acme/m1"}|})
   with
   | Some value ->
       check "own model kept"
         (Json.find "model" value = Some (Json.String "acme/m1"))
   | None -> failwith "own model document rejected");
  (* suppliers + withhold *)
  let info =
    match Config_load.remote_document remote with
    | Some info -> info
    | None -> assert false
  in
  let doc =
    Config_load.Wellknown { integration_id = "https://acme.test"; info }
  in
  check "suppliers"
    (Config_load.suppliers [ doc ] = [ ("acme", "https://acme.test") ]);
  (match Config_load.withhold doc with
   | Config_load.Wellknown { info; _ } ->
       check "withhold keeps policies only"
         (info.Config.policies <> None && info.providers = None)
   | _ -> failwith "withhold shape");

  (* --- WellKnown service: add/entries/resolve failure retention --- *)
  let store = Hashtbl.create 8 in
  let kv : Wellknown.kv =
    {
      Wellknown.get = (fun k -> Hashtbl.find_opt store k);
      set = (fun k v -> Hashtbl.replace store k v);
      remove = (fun k -> Hashtbl.remove store k);
    }
  in
  let online = ref true in
  let http : Wellknown.http =
    {
      Wellknown.get =
        (fun ~url ~headers:_ ->
          if not !online then Error "connection refused"
          else if url = "https://acme.test/.well-known/opencode" then
            Ok
              ( 200,
                {|{"auth": {"command": ["acme-login"], "env": "ACME_TOKEN"},
                   "config": {"providers": {"acme": {}}},
                   "remote_config": {"url": "https://acme.test/config",
                                     "headers": {"authorization": "Bearer {env:ACME_TOKEN}"}}}|}
              )
          else if url = "https://acme.test/config" then
            Ok (200, {|{"config": {"model": "acme/m1"}}|})
          else Ok (404, "nope"));
    }
  in
  let published = ref 0 in
  let service =
    Wellknown.make_service ~http ~kv ~publish:(fun () -> incr published)
  in
  let entry =
    match Wellknown.add service "https://acme.test/" with
    | Ok entry -> entry
    | Error e -> failwith e
  in
  check "add origin trimmed" (entry.origin = "https://acme.test");
  check "add published" (!published = 1);
  check "origins" (Wellknown.origins service = [ "https://acme.test" ]);
  check "hostname" (Wellknown.hostname_of_origin entry.origin = "acme.test");
  (match Wellknown.resolve_service service entry [ ("ACME_TOKEN", "tok") ] with
   | Ok [ _; _ ] -> ()
   | Ok configs -> failwith (Printf.sprintf "resolve %d configs" (List.length configs))
   | Error e -> failwith e);
  (* failure keeps last resolved config + last manifest *)
  online := false;
  (match Wellknown.resolve_service service entry [ ("ACME_TOKEN", "tok") ] with
   | Error _ -> ()
   | Ok _ -> failwith "resolve should fail offline");
  check "cached config retained"
    (List.length (Wellknown.cached service entry.origin) = 2);
  check "refresh offline unchanged" (Wellknown.refresh service = false);
  check "entries offline from cached manifest"
    (List.length (Wellknown.entries service) = 1);
  Wellknown.clear_cached service entry.origin;
  check "clear_cached" (Wellknown.cached service entry.origin = []);
  (* no-auth manifest is rejected by add *)
  online := true;
  let http2 : Wellknown.http =
    { Wellknown.get = (fun ~url:_ ~headers:_ -> Ok (200, {|{"config": {}}|})) }
  in
  let service2 = Wellknown.make_service ~http:http2 ~kv ~publish:(fun () -> ()) in
  (match Wellknown.add service2 "https://noauth.test" with
   | Error message ->
       check "no-auth message"
         (message = "No authentication method found at https://noauth.test")
   | Ok _ -> failwith "no-auth add should fail");

  (* --- server wellknown.add真生效: row in list/get --- *)
  let manifest =
    {|{"auth": {"command": ["/bin/true"], "env": "ACME_TOKEN"},
       "config": {"providers": {"acme": {}}}}|}
  in
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 4;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> assert false
  in
  let _server =
    Thread.create
      (fun () ->
        for _ = 1 to 4 do
          let client, _ = Unix.accept sock in
          let buf = Bytes.create 4096 in
          ignore (Unix.read client buf 0 (Bytes.length buf));
          let response =
            Printf.sprintf
              "HTTP/1.1 200 OK\r\ncontent-type: application/json\r\ncontent-length: %d\r\nconnection: close\r\n\r\n%s"
              (String.length manifest) manifest
          in
          ignore (Unix.write_substring client response 0 (String.length response));
          Unix.close client
        done)
      ()
  in
  let origin = Printf.sprintf "http://127.0.0.1:%d" port in
  let state = Server_gap.make_state ~directory:"/work" () in
  let call method_ path body =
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
  let added =
    call "POST" "/api/experimental/integration/wellknown"
      (Json.to_string (Json.Object [ ("url", Json.String (origin ^ "/")) ]))
  in
  check "wellknown.add 204" (added.Http_server.status = 204);
  let listed = call "GET" "/api/integration" "" in
  check "integration list has wellknown row"
    (let body = listed.Http_server.body in
     let rec find i =
       i + String.length origin <= String.length body
       && (String.sub body i (String.length origin) = origin || find (i + 1))
     in
     find 0);
  let encoded =
    let buf = Buffer.create 64 in
    String.iter
      (fun c ->
        match c with
        | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' ->
            Buffer.add_char buf c
        | c -> Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
      origin;
    Buffer.contents buf
  in
  let got = call "GET" ("/api/integration/" ^ encoded) "" in
  check "integration get wellknown"
    (got.Http_server.status = 200
     && (match Json.parse got.Http_server.body with
         | Ok json -> (
             match Json.find "data" json with
             | Some data ->
                 Json.find "name" data = Some (Json.String "127.0.0.1")
             | None -> false)
         | Error _ -> false));
  print_endline "par79b ok"
