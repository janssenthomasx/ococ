(* Differential oracle for the identity_wire crate: prints
   canonical lines from the OCaml original
   (lib/identity_wire.ml) with stub dependency modules
   carrying the real surfaces (Identity pure functions,
   Credential types, Auth_models/Connect/Auth_login shapes,
   Mcp_wiring SHA-1 integration ids) and a scripted
   Identity.create_service. *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let opt_esc = function Some s -> esc s | None -> "-"
let line s = print_string (s ^ "\n")

let parse s =
  match Json.parse s with Ok v -> v | Error _ -> Json.Null

let info_canon = function
  | Identity.Oidc o ->
      Printf.sprintf "oidc:%s|%s|%s|%s|%s|%s|%s|%s" (esc o.name)
        (esc o.issuer) (esc o.client_id) (opt_esc o.client_secret)
        (opt_esc o.scope)
        (match o.token with
         | Some Identity.Access -> "access"
         | Some Identity.Id -> "id"
         | None -> "-")
        (match o.callback_port with
         | Some p -> string_of_int p
         | None -> "-")
        (opt_esc o.redirect_uri)
  | Identity.Command c ->
      Printf.sprintf "cmd:%s|%s" (esc c.command_name)
        (String.concat "," (List.map esc c.argv))

let status_canon = function
  | Some (s : Auth_models.status) ->
      Printf.sprintf "%s|%s" (esc s.message) (opt_esc s.url)
  | None -> "-"

let connection_canon = function
  | Auth_models.Credential_connection c ->
      Printf.sprintf "cred:%s|%s|%s|%s|%s" (esc c.id) (esc c.label)
        (esc c.method_name) (status_canon c.status) (opt_esc c.identity)
  | Auth_models.Env_connection e ->
      Printf.sprintf "env:%s|%s" (esc e.name) (status_canon e.status)

let method_canon = function
  | Auth_login.Key_method _ -> "key"
  | Auth_login.OAuth_method m ->
      Printf.sprintf "oauth:%s|%s|%s" (esc m.id) (esc m.label)
        (match m.form with Some _ -> "form" | None -> "-")
  | Auth_login.Command_method m ->
      Printf.sprintf "command:%s|%s" (esc m.id) (esc m.label)
  | Auth_login.External_method m ->
      Printf.sprintf "external:%s|%s" (esc m.id) (esc m.label)
  | Auth_login.Env_method m ->
      "env:" ^ String.concat "," (List.map esc m.names)

let integration_canon (i : Connect.integration) =
  Printf.sprintf "%s|%s|%s|[%s]|[%s]|%s" (esc i.id) (esc i.name)
    (opt_esc i.metadata_source)
    (String.concat ";" (List.map method_canon i.methods))
    (String.concat ";" (List.map connection_canon i.connections))
    (status_canon i.experimental_status)

let entry ?identities ?providers () : Config.t = { identities; providers }

let provider ?name ?identity () : Config.provider = { name; identity }

let oidc_json name issuer client_id extra =
  parse
    (Printf.sprintf
       "{\"type\":\"oidc\",\"name\":%s,\"issuer\":%s,\"client_id\":%s%s}"
       (Json.to_string (Json.String name))
       (Json.to_string (Json.String issuer))
       (Json.to_string (Json.String client_id))
       extra)

let jwt_ada =
  "eyJhbGciOiJub25lIn0.eyJlbWFpbCI6ImFkYUBleGFtcGxlLmNvbSIsInByZWZlcnJlZF91c2VybmFtZSI6ImFkYSIsIm5hbWUiOiJBZGEgTCIsImV4cCI6MTg5MzQ1NjAwMH0.sig"

let jwt_bob =
  "eyJhbGciOiJub25lIn0.eyJwcmVmZXJyZWRfdXNlcmFtZSI6ImJvYiIsIm5hbWUiOiJCb2IifQ.sig"

let jwt_cid = "eyJhbGciOiJub25lIn0.eyJuYW1lIjoiQ2lkIn0.sig"
let jwt_exp = "eyJhbGciOiJub25lIn0.eyJleHAiOjE4OTM0NTYwMDB9.sig"

let oauth_cred ?(method_id = "oidc") ?(issuer = "https://issuer.example")
    ?(client_id = "client-1") ?id_token ?(rejected = false) () :
    Credential.value =
  let fields =
    [ ("issuer", Json.String issuer); ("client_id", Json.String client_id) ]
    @ (match id_token with
       | Some t -> [ ("idToken", Json.String t) ]
       | None -> [])
    @ if rejected then [ ("rejected", Json.Bool true) ] else []
  in
  Credential.OAuth
    {
      method_id;
      refresh = "r";
      access = "a";
      expires = 0;
      metadata = Some fields;
    }

let () =
  (* info_of_json *)
  let info_cases =
    [
      "{\"type\":\"oidc\",\"name\":\"Corp\",\"issuer\":\"https://issuer.example\",\"client_id\":\"client-1\"}";
      "{\"type\":\"oidc\",\"name\":\"Corp\",\"issuer\":\"https://issuer.example\",\"client_id\":\"client-1\",\"client_secret\":\"s3cret\",\"scope\":\"openid profile\",\"token\":\"id\",\"callback_port\":8080,\"redirect_uri\":\"http://localhost/cb\"}";
      "{\"type\":\"oidc\",\"name\":\"Corp\",\"issuer\":\"i\",\"client_id\":\"c\",\"token\":\"access\"}";
      "{\"type\":\"oidc\",\"name\":\"Corp\",\"issuer\":\"i\",\"client_id\":\"c\",\"token\":\"weird\"}";
      "{\"type\":\"oidc\",\"name\":\"Corp\",\"issuer\":\"i\",\"client_id\":\"c\",\"callback_port\":0}";
      "{\"type\":\"oidc\",\"name\":\"Corp\",\"issuer\":\"i\",\"client_id\":\"c\",\"callback_port\":65535}";
      "{\"type\":\"oidc\",\"name\":\"Corp\",\"issuer\":\"i\",\"client_id\":\"c\",\"callback_port\":65536}";
      "{\"type\":\"oidc\",\"name\":\"Corp\",\"issuer\":\"i\",\"client_id\":\"c\",\"callback_port\":3.0}";
      "{\"type\":\"oidc\",\"name\":\"Corp\",\"issuer\":\"i\",\"client_id\":\"c\",\"callback_port\":3.5}";
      "{\"type\":\"oidc\",\"name\":\"Corp\",\"issuer\":\"i\",\"client_id\":\"c\",\"callback_port\":\"80\"}";
      "{\"type\":\"oidc\",\"name\":\"Corp\",\"issuer\":\"i\"}";
      "{\"type\":\"oidc\",\"issuer\":\"i\",\"client_id\":\"c\"}";
      "{\"type\":\"command\",\"name\":\"Helper\",\"command\":[\"/bin/helper\",\"--flag\"]}";
      "{\"type\":\"command\",\"name\":\"Helper\",\"command\":[]}";
      "{\"type\":\"command\",\"name\":\"Helper\",\"command\":[\"x\",7]}";
      "{\"type\":\"command\",\"name\":\"Helper\",\"command\":\"x\"}";
      "{\"type\":\"command\",\"command\":[\"x\"]}";
      "{\"type\":\"other\",\"name\":\"X\"}";
      "{\"name\":\"X\"}";
      "[]";
      "\"str\"";
      "42";
    ]
  in
  List.iteri
    (fun i text ->
      let out =
        match Identity.info_of_json (parse text) with
        | Some info -> info_canon info
        | None -> "NONE"
      in
      line (Printf.sprintf "info %d %s" i out))
    info_cases;
  (* configured / providers folds *)
  let entries =
    [
      entry
        ~identities:
          [
            ("corp", oidc_json "Corp" "https://issuer.example" "client-1" "");
            ("helper", parse "{\"type\":\"command\",\"name\":\"Helper\",\"command\":[\"h\"]}");
            ("bad", parse "{\"type\":\"oidc\",\"name\":\"B\"}");
          ]
        ~providers:
          [
            ("p1", provider ~identity:"corp" ~name:"Provider One" ());
            ("p2", provider ());
            ("p3", provider ~identity:"helper" ());
          ]
        ();
      entry
        ~identities:
          [
            ("corp", oidc_json "Corp2" "https://other.example" "client-2" ",\"token\":\"id\"");
            ("extra", oidc_json "Extra" "https://extra.example" "client-3" "");
          ]
        ~providers:[ ("p1", provider ~identity:"extra" ()) ]
        ();
      entry ();
    ]
  in
  line
    ("configured "
    ^ String.concat ";"
        (List.map
           (fun (id, info) -> esc id ^ "=" ^ info_canon info)
           (Identity_wire.configured entries)));
  line
    ("providers "
    ^ String.concat ";"
        (List.map
           (fun (id, (identity, name)) ->
             Printf.sprintf "%s=%s|%s" (esc id) (esc identity) (opt_esc name))
           (Identity_wire.providers entries)));
  (* provider_headers *)
  let mk_service () =
    Identity_wire.service () ~entries
      ~credentials:(fun _ -> None) ~save:(fun _ _ -> ())
  in
  let headers_canon = function
    | Ok hs ->
        "OK "
        ^ String.concat ";"
            (List.map (fun (k, v) -> esc k ^ ":" ^ esc v) hs)
    | Error e -> "ERR " ^ esc e
  in
  Identity.token_script := [ ("corp", Ok "tok123") ];
  Identity.headers_script := Ok None;
  line
    ("ph1 "
    ^ headers_canon
        (Identity_wire.provider_headers (mk_service ()) ~identity:"corp"
           ~headers:None));
  Identity.headers_script :=
    Ok (Some [ ("X-Custom", "v"); ("Authorization", "Bearer old") ]);
  line
    ("ph2 "
    ^ headers_canon
        (Identity_wire.provider_headers (mk_service ()) ~identity:"corp"
           ~headers:(Some [ ("X-A", "1") ])));
  Identity.headers_script :=
    Ok (Some [ ("X-Token", "tok123"); ("Authorization", "Bearer old") ]);
  line
    ("ph3 "
    ^ headers_canon
        (Identity_wire.provider_headers (mk_service ()) ~identity:"corp"
           ~headers:(Some [ ("X-Token", "{identity:corp}") ])));
  line
    ("ph4 "
    ^ headers_canon
        (Identity_wire.provider_headers (mk_service ()) ~identity:"corp"
           ~headers:(Some [ ("X-Token", "{identity:other}") ])));
  Identity.token_script := [ ("corp", Error "no token") ];
  line
    ("ph5 "
    ^ headers_canon
        (Identity_wire.provider_headers (mk_service ()) ~identity:"corp"
           ~headers:None));
  Identity.token_script := [ ("corp", Ok "tok123") ];
  Identity.headers_script := Error "fill failed";
  line
    ("ph6 "
    ^ headers_canon
        (Identity_wire.provider_headers (mk_service ()) ~identity:"corp"
           ~headers:None));
  (* shared_groups + status_of *)
  let cred_cases =
    [
      oauth_cred ~issuer:"https://other.example" ~client_id:"client-2" ();
      oauth_cred ~issuer:"https://other.example/" ~client_id:"client-2" ~rejected:true ();
      oauth_cred ~issuer:"https://other.example" ~client_id:"client-2" ~id_token:jwt_ada ();
      oauth_cred ~issuer:"https://other.example" ~client_id:"client-9" ();
      oauth_cred ~method_id:"other" ~issuer:"https://other.example" ~client_id:"client-2" ();
      Credential.Key { key = "k"; metadata = None };
      Credential.External { method_id = "ext"; metadata = None };
    ]
  in
  List.iter
    (fun pid ->
      let groups = Identity_wire.shared_groups ~entries ~provider_id:pid in
      line
        (Printf.sprintf "shared %s [%s]" (esc pid)
           (String.concat ";"
              (List.map
                 (fun (g : Auth_models.shared_group) ->
                   Printf.sprintf "%s|%s|[%s]" (esc g.identity_name)
                     (esc g.shared_integration_id)
                     (String.concat ","
                        (List.map
                           (fun c -> status_canon (g.status_of c))
                           cred_cases)))
                 groups))))
    [ "p1"; "p3"; "p2"; "nope" ];
  (* register_connect *)
  let base_integration id name : Connect.integration =
    {
      id;
      name;
      metadata_source = None;
      methods =
        [
          Auth_login.Key_method { label = None; form = None };
          Auth_login.OAuth_method { id = "own"; label = "Own OAuth"; form = None };
        ];
      connections =
        [
          Auth_models.Credential_connection
            {
              id = "own1";
              label = "own label";
              method_name = "key";
              status = None;
              identity = None;
            };
        ];
      experimental_status = None;
    }
  in
  let integrations =
    [
      base_integration "p1" "P One";
      base_integration "p3" "P Three";
      base_integration "p2" "P Two";
      base_integration "plain" "Plain";
    ]
  in
  let cred_entry id value : Credential.entry =
    { id; integration_id = "identity:extra"; label = "l"; active = true; value }
  in
  let run_register label ~required ~credentials ~credential_entries =
    let out =
      Identity_wire.register_connect ~entries ~required ~credentials
        ~credential_entries integrations
    in
    line
      (label ^ " "
      ^ String.concat ";" (List.map integration_canon out))
  in
  run_register "reg1" ~required:true
    ~credentials:(fun _ -> None)
    ~credential_entries:(fun _ -> []);
  run_register "reg2" ~required:false
    ~credentials:(fun _ -> None)
    ~credential_entries:(fun _ -> []);
  run_register "reg3" ~required:true
    ~credentials:(fun id ->
      if id = "identity:extra" then
        Some (oauth_cred ~issuer:"https://extra.example" ~client_id:"client-3" ~id_token:jwt_ada ())
      else None)
    ~credential_entries:(fun _ -> []);
  run_register "reg4" ~required:true
    ~credentials:(fun _ -> None)
    ~credential_entries:(fun id ->
      if id = "identity:extra" then
        [
          cred_entry "c1"
            (oauth_cred ~issuer:"https://extra.example" ~client_id:"client-3" ~id_token:jwt_bob ());
          cred_entry "c2" (Credential.Key { key = "k"; metadata = None });
          cred_entry "c3"
            (oauth_cred ~issuer:"https://extra.example" ~client_id:"client-3" ~id_token:jwt_cid ());
        ]
      else []);
  run_register "reg5" ~required:true
    ~credentials:(fun id ->
      if id = "identity:extra" then
        Some (oauth_cred ~issuer:"https://extra.example" ~client_id:"client-3" ~id_token:jwt_exp ())
      else None)
    ~credential_entries:(fun _ -> []);
  (* mcp wiring *)
  let remote ?identity ?(oauth = Mcp.Oauth_default) url : Mcp.server_config =
    Mcp.Remote
      {
        Mcp.url;
        headers = None;
        oauth;
        identity;
        disabled = None;
        codemode = None;
        timeout = None;
        protocol = None;
        pool = None;
      }
  in
  let local : Mcp.server_config =
    Mcp.Local
      {
        Mcp.command = [ "srv" ];
        cwd = None;
        environment = None;
        disabled = None;
        codemode = None;
        timeout = None;
        protocol = None;
        pool = None;
      }
  in
  let mcp_cases =
    [
      ("srv", local);
      ("srv", remote "https://mcp.example/x");
      ("srv", remote ~oauth:Mcp.Oauth_disabled "https://mcp.example/x");
      ("srv", remote ~oauth:(Mcp.Oauth_config { client_id = None; client_secret = None; scope = None; callback_port = None; redirect_uri = None; auth_server_metadata_url = None }) "https://mcp.example/x");
      ("srv", remote ~identity:"extra" "https://mcp.example/x");
      ("srv", remote ~identity:"helper" "https://mcp.example/x");
      ("srv", remote ~identity:"ghost" "https://mcp.example/x");
      ("other name", remote "https://mcp.example/x");
      ("srv", remote "https://mcp.example/y");
      ("s\xc3\xa9rver", remote "https://mcp.example/x");
    ]
  in
  List.iteri
    (fun i (name, server) ->
      line
        (Printf.sprintf "mcpcred %d %s" i
           (opt_esc
              (Identity_wire.mcp_credentials_integration ~name server)));
      let reg =
        match Identity_wire.mcp_registration ~entries ~name server with
        | Some r ->
            Printf.sprintf "%s|%s|%s" (esc r.integration_id)
              (method_canon r.method_) (opt_esc r.identity)
        | None -> "NONE"
      in
      line (Printf.sprintf "mcpreg %d %s" i reg))
    mcp_cases
