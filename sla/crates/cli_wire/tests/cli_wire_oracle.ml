(* Oracle harness: mirrors cli_wire_harness.sla scene by scene
   against the real lib/cli_wire.ml with scripted stubs. *)

let out s = print_endline s
let bs b = if b then "true" else "false"
let ns = string_of_int

let pj text =
  match Json.parse text with Ok value -> value | Error _ -> Json.Null

let fields_of = function
  | Json.Object fields -> fields
  | _ -> []

let cfg tag extra_text identities_text providers =
  Config.make ~tag ~extra:(fields_of (pj extra_text))
    ~identities:(Some (fields_of (pj identities_text)))
    ~providers:(Some providers)

let prov id name identity : Config.provider = { name; identity }

let show_config tag (c : Config.t) =
  out
    (tag ^ "|cfg|" ^ c.tag ^ "|extra="
    ^ Json.to_string (Json.Object c.extra));
  out
    (tag ^ "|cfg|" ^ c.tag ^ "|identities="
    ^ Json.to_string
        (Json.Object (Option.value c.identities ~default:[])));
  List.iter
    (fun (id, (p : Config.provider)) ->
      out
        (tag ^ "|cfg|" ^ c.tag ^ "|provider|" ^ id ^ "|"
        ^ Option.value p.name ~default:"-"
        ^ "|"
        ^ Option.value p.identity ~default:"-"))
    (Option.value c.providers ~default:[])

let keys = [ "todo"; "identity_status"; "opencode_api"; "full_codemode"; "env_secrets"; "nope" ]

let scene_flags () =
  Unix.putenv "OPENCODE_FLAGS" "";
  let c1 =
    cfg "c1" "{\"experimental\":{\"todo\":true,\"identity_status\":true,\"all_flags\":false}}"
      "{}" []
  in
  let c2 = cfg "c2" "{\"experimental\":{\"todo\":false}}" "{}" [] in
  let c3 = cfg "c3" "{}" "{}" [] in
  let entries =
    [
      Config_load.Document { path = "c1"; info = c1 };
      Config_load.Directory "somedir";
      Config_load.Integration
        { integration_id = "i2"; organization = None; info = c2 };
      Config_load.Wellknown { integration_id = "w3"; info = c3 };
    ]
  in
  let configs = Cli_wire.entries_configs entries in
  out ("entries|" ^ ns (List.length configs));
  List.iter (show_config "entries") configs;
  List.iter
    (fun key ->
      List.iter
        (fun channel ->
          out
            ("flag|" ^ channel ^ "|" ^ key ^ "|"
            ^ bs (Cli_wire.flag_enabled ~channel entries key)))
        [ "latest"; "dev"; "local" ])
    keys;
  Unix.putenv "OPENCODE_FLAGS" " todo , -identity_status, all, todo ";
  List.iter
    (fun key ->
      out
        ("flag|env|" ^ key ^ "|"
        ^ bs (Cli_wire.flag_enabled ~channel:"latest" entries key)))
    keys;
  Unix.putenv "OPENCODE_FLAGS" "-all,todo";
  List.iter
    (fun key ->
      out
        ("flag|env2|" ^ key ^ "|"
        ^ bs (Cli_wire.flag_enabled ~channel:"dev" entries key)))
    keys;
  List.iter
    (fun (key, (state : Server_seed.flag_state)) ->
      out ("flagstate|" ^ key ^ "|" ^ bs state.enabled ^ "|" ^ state.source))
    (Server_seed.resolve_flags ~channel:"dev" entries);
  Unix.putenv "OPENCODE_FLAGS" "";
  let cx =
    cfg "cx" "{\"experimental\":{\"all_flags\":true,\"todo\":true}}" "{}" []
  in
  let entries2 = [ Config_load.Document { path = "cx"; info = cx } ] in
  List.iter
    (fun key ->
      out
        ("flag|allflags|" ^ key ^ "|"
        ^ bs (Cli_wire.flag_enabled ~channel:"latest" entries2 key)))
    keys

let cred_s = function
  | Credential.Key { key; _ } -> "key:" ^ key
  | Credential.External { method_id; _ } -> "external:" ^ method_id
  | Credential.OAuth { method_id; access; expires; metadata; _ } ->
      "oauth:" ^ method_id ^ ":" ^ access ^ ":" ^ ns expires ^ ":"
      ^ (match metadata with
         | Some fields -> Json.to_string (Json.Object fields)
         | None -> "-")

let oauth access expires metadata =
  Credential.OAuth
    { method_id = "oidc"; refresh = "r1"; access; expires; metadata }

let entry id iid label value : Credential.entry =
  { id; integration_id = iid; label; active = true; value }

let scene_credentials () =
  let store =
    [
      entry "c1" "prov1" "one" (Credential.Key { key = "k1"; metadata = None });
      entry "c2" "prov1" "two" (oauth "acc2" 0 (Some []));
      entry "c3" "prov2" "three"
        (Credential.External { method_id = "ext1"; metadata = None });
    ]
  in
  (match Cli_wire.latest_credential_value store "prov1" with
   | Some value -> out ("latest|prov1|true|" ^ cred_s value)
   | None -> out "latest|prov1|false");
  (match Cli_wire.latest_credential_value store "nope" with
   | Some _ -> out "latest|nope|true"
   | None -> out "latest|nope|false");
  match Cli_wire.latest_credential_value store "prov2" with
  | Some value -> out ("latest|prov2|true|" ^ cred_s value)
  | None -> out "latest|prov2|false"

let jwt1 = "h.eyJlbWFpbCI6ImFAYi5jIiwibmFtZSI6IkEiLCJleHAiOjE5MDAwMDAwMDB9.s"
let jwt_exp = "h.eyJleHAiOjEwMDAwMDAwMDB9.s"

let meta_owned =
  Some
    [
      ("issuer", Json.String "https://issuer.example");
      ("client_id", Json.String "client1");
      ("idToken", Json.String jwt1);
    ]

let meta_bad =
  Some
    [
      ("issuer", Json.String "https://other.example");
      ("client_id", Json.String "client1");
    ]

let idn1_text =
  "{\"corp\":{\"type\":\"oidc\",\"name\":\"Corp SSO\",\"issuer\":\"https://issuer.example/\",\"client_id\":\"client1\"},\"idtok\":{\"type\":\"oidc\",\"name\":\"ID Tok\",\"issuer\":\"https://issuer.example\",\"client_id\":\"client1\",\"token\":\"id\"},\"cmdid\":{\"type\":\"command\",\"name\":\"Cmd Id\",\"command\":[\"get-token\",\"--fast\"]},\"broken\":{\"type\":\"oidc\",\"name\":\"X\"}}"

let provs =
  [
    ("prov1", prov "prov1" (Some "Provider One") (Some "corp"));
    ("prov2", prov "prov2" None (Some "cmdid"));
    ("prov3", prov "prov3" None (Some "ghost"));
    ("prov4", prov "prov4" None None);
  ]

let env : Oauth_exec.env =
  {
    now_ms = (fun () -> 1700000000000);
    transport = (fun _ -> Error "no transport script");
  }

let make_save store =
  fun ~integration_id value ->
    store :=
      List.map
        (fun (e : Credential.entry) ->
          if e.integration_id = integration_id then { e with value } else e)
        !store;
    Trace.add ("save|" ^ integration_id ^ "|ok");
    Ok ()

let show_token service tag id use_token =
  match service.Identity.token id with
  | Ok token -> out (tag ^ "true|" ^ token)
  | Error error ->
      out
        (tag ^ "false|"
        ^ if use_token then Identity.error_message error
          else Identity.error_message error)

let identity_entries () =
  [
    Config_load.Document
      {
        path = "idcfg";
        info = cfg "idcfg" "{}" idn1_text provs;
      };
  ]

let scene_identity_a () =
  let store =
    ref
      [
        entry "s1" "identity:corp" "saved"
          (oauth "access-1" 1900000000000 meta_owned);
        entry "s2" "identity:idtok" "saved2"
          (oauth "access-2" 1900000000000
             (Some
                [
                  ("issuer", Json.String "https://issuer.example/");
                  ("client_id", Json.String "client1");
                  ("idToken", Json.String jwt1);
                ]));
      ]
  in
  let t0 = Trace.count () in
  let service =
    Cli_wire.identity_service ~env ~entries:(identity_entries ())
      ~credentials:!store ~save:(make_save store)
  in
  Trace.flush_from t0;
  show_token service "token|corp|" "corp" true;
  show_token service "token|idtok|" "idtok" true;
  show_token service "token|ghost|" "ghost" false;
  show_token service "token|broken|" "broken" false;
  service

let hdr_text pairs =
  "{"
  ^ String.concat ","
      (List.map
         (fun (k, v) ->
           Json.to_string (Json.String k) ^ ":" ^ Json.to_string (Json.String v))
         pairs)
  ^ "}"

let scene_identity_b service =
  let show_pheaders tag hdrs =
    match
      Identity_wire.provider_headers service ~identity:"corp"
        ~headers:(Some hdrs)
    with
    | Ok filled -> out (tag ^ "true|" ^ hdr_text filled)
    | Error error -> out (tag ^ "false|" ^ Identity.error_message error)
  in
  show_pheaders "pheaders|corp|"
    [ ("X-Auth", "tok {identity:corp} end"); ("Authorization", "Bearer old") ];
  show_pheaders "pheaders|bearer|"
    [ ("Authorization", "Bearer old"); ("X-Other", "v") ];
  (match service.Identity.headers None with
   | Ok None -> out "headers|none|true|false"
   | Ok (Some _) -> out "headers|none|true|true"
   | Error _ -> out "headers|none|false|false");
  (match service.Identity.headers (Some [ ("X", "{identity:ghost}") ]) with
   | Ok _ -> out "headers|ghost|true|"
   | Error error ->
       out ("headers|ghost|false|" ^ Identity.error_message error));
  Identity.command_runs :=
    [ ("get-token\000--fast", Identity.Run_ok (0, "cmd-token-1\n", false)) ];
  let t1 = Trace.count () in
  (match service.Identity.token "cmdid" with
   | Ok token ->
       Trace.flush_from t1;
       out ("token|cmd|true|" ^ token)
   | Error error ->
       Trace.flush_from t1;
       out ("token|cmd|false|" ^ Identity.error_message error));
  let t2 = Trace.count () in
  (match service.Identity.token "cmdid" with
   | Ok token ->
       Trace.flush_from t2;
       out ("token|cmd-cache|true|" ^ token)
   | Error error ->
       Trace.flush_from t2;
       out ("token|cmd-cache|false|" ^ Identity.error_message error));
  let provider =
    Cli_wire.mcp_identity_provider service ~server:"srv1" ~identity:"corp"
  in
  (match provider.Mcp_remote.token () with
   | Some token -> out ("mcp|token|true|" ^ token)
   | None -> out "mcp|token|false|");
  (match
     provider.Mcp_remote.on_unauthorized
       { Mcp_remote.resource_metadata_url = None; scope = None }
   with
   | Ok () -> out "mcp|unauth|ok"
   | Error message -> out ("mcp|unauth|" ^ message));
  let ghost_provider =
    Cli_wire.mcp_identity_provider service ~server:"srv1" ~identity:"ghost"
  in
  (match ghost_provider.Mcp_remote.token () with
   | Some _ -> out "mcp|token-ghost|true"
   | None -> out "mcp|token-ghost|false");
  match
    ghost_provider.Mcp_remote.on_unauthorized
      { Mcp_remote.resource_metadata_url = None; scope = None }
  with
  | Ok () -> out "mcp|unauth-ghost|ok"
  | Error message -> out ("mcp|unauth-ghost|" ^ message)

let refresh_entries identities_text =
  [
    Config_load.Document
      { path = "rcfg"; info = cfg "rcfg" "{}" identities_text [] };
  ]

let corp_idn =
  "{\"corp\":{\"type\":\"oidc\",\"name\":\"Corp SSO\",\"issuer\":\"https://issuer.example\",\"client_id\":\"client1\"}}"

let scene_refresh tag outcome use_token =
  let store =
    ref
      [
        entry "r1" "identity:corp" "old"
          (oauth "old-acc" 1700000010000 meta_owned);
      ]
  in
  Identity.refresh_queue := [ outcome ];
  let service =
    Cli_wire.identity_service ~env ~entries:(refresh_entries corp_idn)
      ~credentials:!store ~save:(make_save store)
  in
  let t = Trace.count () in
  match service.Identity.token "corp" with
  | Ok token ->
      Trace.flush_from t;
      out (tag ^ "true|" ^ token)
  | Error error ->
      Trace.flush_from t;
      out
        (tag ^ "false|"
        ^ if use_token then "" else Identity.error_message error)

let scene_identity_c () =
  scene_refresh "token|refresh|"
    (Ok (oauth "new-acc" 1900000000000 meta_owned))
    true;
  scene_refresh "token|rejected|"
    (Error (Identity.Refresh_rejected "refused"))
    false;
  (* not owned *)
  let store =
    ref [ entry "r1" "identity:corp" "bad" (oauth "acc" 1900000000000 meta_bad) ]
  in
  let service =
    Cli_wire.identity_service ~env ~entries:(refresh_entries corp_idn)
      ~credentials:!store ~save:(make_save store)
  in
  show_token service "token|notowned|" "corp" false;
  (* id token expired *)
  let store2 =
    ref
      [
        entry "r1" "identity:idtok" "exp"
          (oauth "acc" 1900000000000
             (Some
                [
                  ("issuer", Json.String "https://issuer.example");
                  ("client_id", Json.String "client1");
                  ("idToken", Json.String jwt_exp);
                ]));
      ]
  in
  Identity.refresh_queue := [];
  let service2 =
    Cli_wire.identity_service ~env
      ~entries:
        (refresh_entries
           "{\"idtok\":{\"type\":\"oidc\",\"name\":\"ID Tok\",\"issuer\":\"https://issuer.example\",\"client_id\":\"client1\",\"token\":\"id\"}}")
      ~credentials:!store2 ~save:(make_save store2)
  in
  show_token service2 "token|idexpired|" "idtok" false;
  (* command failures *)
  let cmd_case stdout exit_code tag use_token =
    let store = ref [] in
    Identity.command_runs :=
      [ ("get-token\000--fast", Identity.Run_ok (exit_code, stdout, false)) ];
    let service =
      Cli_wire.identity_service ~env
        ~entries:
          (refresh_entries
             "{\"cmdid\":{\"type\":\"command\",\"name\":\"Cmd Id\",\"command\":[\"get-token\",\"--fast\"]}}")
        ~credentials:!store ~save:(make_save store)
    in
    (match service.Identity.token "cmdid" with
     | Ok token -> out (tag ^ "true|" ^ token)
     | Error error -> out (tag ^ "false|" ^ Identity.error_message error));
    ignore use_token;
    service
  in
  ignore (cmd_case "" 3 "token|cmdexit|" false);
  ignore
    (cmd_case "{\"token\":\"jtok\",\"expires_at\":1900000000}" 0
       "token|cmdjson|" true);
  let iso_service =
    cmd_case
      "{\"token\":\"jtok\",\"expires_at\":\"2030-01-02T03:04:05.250+01:30\"}"
      0 "token|cmdiso|" true
  in
  out ("cmdiso|expires|" ^ ns (iso_service.Identity.cache_expires "cmdid"));
  ignore
    (cmd_case "{\"token\":\"jtok\",\"expires_at\":\"junk\"}" 0
       "token|cmdbadexp|" false)

let mk_integration id name : Connect.integration =
  {
    id;
    name;
    metadata_source = None;
    methods = [ Auth_login.Key_method { label = None; form = None } ];
    connections = [ Auth_models.Env_connection { name = "API_KEY"; status = None } ];
    experimental_status = None;
  }

let show_integration tag (v : Connect.integration) =
  out
    (tag ^ "|int|" ^ v.id ^ "|" ^ v.name ^ "|"
    ^ Option.value v.metadata_source ~default:"-"
    ^ "|"
    ^ (match v.experimental_status with
       | Some status -> status.message
       | None -> "-"));
  List.iter
    (fun m ->
      let kind_s, mid, label =
        match m with
        | Auth_login.Key_method { label; _ } ->
            ("key", "key", Option.value label ~default:"-")
        | Auth_login.OAuth_method { id; label; _ } -> ("oauth", id, label)
        | Auth_login.Command_method { id; label; _ } -> ("command", id, label)
        | Auth_login.External_method { id; label; _ } -> ("external", id, label)
        | Auth_login.Env_method _ -> ("env", "env", "-")
      in
      out (tag ^ "|method|" ^ v.id ^ "|" ^ kind_s ^ "|" ^ mid ^ "|" ^ label))
    v.methods;
  List.iter
    (function
      | Auth_models.Credential_connection { id; label; method_name; status; identity } ->
          out
            (tag ^ "|conn|" ^ v.id ^ "|cred|" ^ id ^ "|" ^ label ^ "|"
            ^ method_name ^ "|"
            ^ (match status with Some s -> s.message | None -> "-")
            ^ "|"
            ^ Option.value identity ~default:"-")
      | Auth_models.Env_connection { name; _ } ->
          out (tag ^ "|conn|" ^ v.id ^ "|env|" ^ name))
    v.connections

let scene_connect () =
  let entries =
    [
      Config_load.Document
        {
          path = "cncfg";
          info =
            cfg "cncfg" "{\"experimental\":{\"identity_status\":true}}" idn1_text
              provs;
        };
    ]
  in
  let store =
    [
      entry "s1" "identity:corp" "saved"
        (oauth "access-1" 1900000000000 meta_owned);
      entry "s0" "identity:corp" "older"
        (oauth "access-0" 1900000000000 meta_bad);
    ]
  in
  let ints =
    [
      mk_integration "prov1" "P1";
      mk_integration "prov2" "P2";
      mk_integration "prov3" "P3";
      mk_integration "prov4" "P4";
      mk_integration "other" "Other";
    ]
  in
  List.iter (show_integration "connect")
    (Cli_wire.connect_integrations ~entries ~credentials:store ints);
  List.iter (show_integration "connect2")
    (Cli_wire.connect_integrations ~entries ~credentials:[]
       [ mk_integration "prov1" "P1" ])

let scene_attach () =
  let deep = Session_deep.create () in
  let t0 = Trace.count () in
  Cli_wire.attach_serve_db ~deep ~db:None ~directory:"/dir"
    ~project_id:"proj1";
  Trace.flush_from t0;
  let db = Sqlite_store.make ~token:7 ~path:"/data/opencode.db" in
  let t1 = Trace.count () in
  Cli_wire.attach_serve_db ~deep ~db:(Some db) ~directory:"/dir"
    ~project_id:"proj1";
  Trace.flush_from t1;
  let t2 = Trace.count () in
  Cli_wire.attach_serve_db ~deep ~db:(Some db) ~directory:"/dir"
    ~project_id:"proj1";
  (match Session_deep.db_of deep with
   | Some attached when attached == db -> Trace.add "deep.attach_db|same"
   | _ -> ());
  Trace.flush_from t2

let scene_compact () =
  Message.reset_counter ();
  let store = Session_store.create () in
  Session_store.add store (Session.create "ses1");
  let deep = Session_deep.create () in
  let t0 = Trace.count () in
  ignore (Cli_wire.compact_admission ~deep ~store ~session_id:"ses1");
  Trace.flush_from t0;
  let t1 = Trace.count () in
  ignore (Cli_wire.compact_admission ~deep ~store ~session_id:"ses1");
  Trace.flush_from t1;
  let t2 = Trace.count () in
  ignore (Cli_wire.compact_admission ~deep ~store ~session_id:"ghost");
  Trace.flush_from t2;
  out ("compact|inbox|" ^ ns (List.length deep.Session_deep.inbox));
  List.iter
    (fun item ->
      out
        ("compact|item|" ^ item.Session_deep.id ^ "|" ^ item.kind ^ "|"
        ^ item.delivery ^ "|" ^ ns item.admitted_after))
    deep.Session_deep.inbox;
  Message.reset_counter ();
  let store9 = Session_store.create () in
  let ses = Session.create "ses1" in
  ignore
    (Session.add_message ses
       (Message.User
          {
            base =
              { id = "msg_1"; metadata = []; time_created = 1700000000000L };
            text = "hi";
            files = None;
            agents = None;
            skills = None;
          }));
  Session_store.add store9 ses;
  let deep9 = Session_deep.create () in
  let t3 = Trace.count () in
  ignore (Cli_wire.compact_admission ~deep:deep9 ~store:store9 ~session_id:"ses1");
  Trace.flush_from t3

let storage_set storage key value =
  storage.Goal_wire.set key value;
  Trace.add ("storage.set|" ^ key)

let storage_set_mem storage key value =
  storage.Goal_wire.set key value;
  Trace.add ("storage.set|" ^ key ^ "|" ^ Json.to_string value)

let storage_get storage key =
  let value = storage.Goal_wire.get key in
  Trace.add
    ("storage.get|" ^ key ^ "|"
    ^ match value with Some v -> Json.to_string v | None -> "none")

let storage_scan storage prefix =
  let rows = storage.Goal_wire.scan prefix in
  Trace.add ("storage.scan|" ^ prefix ^ "|" ^ ns (List.length rows));
  List.iter
    (fun (key, value) ->
      Trace.add ("scan.row|" ^ key ^ "|" ^ Json.to_string value))
    rows

let storage_remove storage key =
  storage.Goal_wire.remove key;
  Trace.add ("storage.remove|" ^ key)

let scene_storage () =
  out
    ("namespace|"
    ^ Cli_wire.plugin_storage_namespace "opencode.goal");
  out ("namespace|empty|" ^ Cli_wire.plugin_storage_namespace "");
  out ("namespace|utf|" ^ Cli_wire.plugin_storage_namespace "aB09");
  let t0 = Trace.count () in
  Trace.add "storage.init|memory";
  let mem = Cli_wire.goal_storage ~db:None () in
  storage_set_mem mem "session:ses1" (pj "{\"id\":\"g1\"}");
  storage_set_mem mem "session:ses2" (pj "{\"id\":\"g2\"}");
  storage_set_mem mem "other" (pj "[1,2]");
  storage_get mem "session:ses1";
  storage_get mem "missing";
  storage_scan mem "session:";
  storage_remove mem "session:ses1";
  storage_get mem "session:ses1";
  storage_scan mem "";
  Trace.flush_from t0;
  Sqlite_store.reset_tables ();
  let db = Sqlite_store.make ~token:7 ~path:"/data/opencode.db" in
  let t1 = Trace.count () in
  let dbs = Cli_wire.goal_storage ~db:(Some db) () in
  storage_set dbs "session:ses1" (pj "{\"id\":\"g1\"}");
  storage_set dbs "session:ses1" (pj "{\"id\":\"g1b\"}");
  storage_set dbs "session:ses2" (pj "{\"id\":\"g2\"}");
  Sqlite_store.seed_kv
    (Cli_wire.plugin_storage_namespace "opencode.goal" ^ "session:bad")
    "not json";
  storage_get dbs "session:ses1";
  storage_get dbs "session:bad";
  storage_scan dbs "session:";
  storage_remove dbs "session:ses2";
  storage_scan dbs "session:";
  Trace.flush_from t1

let scene_timers () =
  ignore (Unix.sigprocmask Unix.SIG_BLOCK [ Sys.sigalrm ]);
  let deadlines : (string * float) list ref = ref [] in
  let alarm () =
    match !deadlines with
    | [] -> 0
    | entries ->
        let earliest =
          List.fold_left (fun acc (_, d) -> min acc d) infinity entries
        in
        max 1 (int_of_float (ceil (earliest -. Unix.gettimeofday ())))
  in
  let arm session delay cb =
    Trace.add ("timer.arm|" ^ session ^ "|" ^ ns delay);
    deadlines :=
      (session, Unix.gettimeofday () +. (float_of_int delay /. 1000.))
      :: List.filter (fun (id, _) -> id <> session) !deadlines;
    Cli_wire.arm_timer ~session_id:session ~delay_ms:delay cb;
    Trace.add ("alarm|" ^ ns (alarm ()))
  in
  let fire () =
    Cli_wire.fire_due_timers ();
    let now = Unix.gettimeofday () in
    deadlines := List.filter (fun (_, d) -> d > now) !deadlines;
    Trace.add ("alarm|" ^ ns (alarm ()))
  in
  let sleep_until target =
    let rec go () =
      let remaining = target -. Unix.gettimeofday () in
      if remaining > 0. then begin
        ignore (Unix.select [] [] [] (min remaining 0.05));
        go ()
      end
    in
    go ()
  in
  let t0 = Trace.count () in
  let start = Unix.gettimeofday () in
  Trace.add "timers.install";
  arm "ses1" 2000 (fun () -> Trace.add "timer.fire|cb|ses1|1");
  arm "ses2" 1000 (fun () ->
      Trace.add "timer.fire|raised|ses2";
      raise (Failure "boom"));
  arm "ses1" 5000 (fun () -> Trace.add "timer.fire|ses1");
  out
    ("timer|has|ses1|"
    ^ bs (Cli_wire.has_timer ~session_id:"ses1")
    ^ "|"
    ^ bs (Cli_wire.has_timer ~session_id:"ghost"));
  sleep_until (start +. 1.05);
  fire ();
  sleep_until (start +. 5.05);
  fire ();
  arm "ses3" (-1000) (fun () -> Trace.add "timer.fire|cb|ses3|1");
  fire ();
  arm "ses4" 3000 (fun () -> ());
  Trace.add "timer.disarm|ses4";
  deadlines := List.filter (fun (id, _) -> id <> "ses4") !deadlines;
  Cli_wire.disarm_timer ~session_id:"ses4";
  Trace.add ("alarm|" ^ ns (alarm ()));
  arm "ses5" 3000 (fun () -> ());
  Trace.add "timer.disarm_all";
  deadlines := [];
  Cli_wire.disarm_all_timers ();
  Trace.add ("alarm|" ^ ns (alarm ()));
  Trace.flush_from t0;
  let t1 = Trace.count () in
  Trace.add "timer.disarm|x";
  Cli_wire.disarm_timer ~session_id:"x";
  Trace.add "timer.disarm_all";
  Cli_wire.disarm_all_timers ();
  Trace.flush_from t1

let boot_shape_ok boot =
  String.length boot = 36
  && boot.[8] = '-' && boot.[13] = '-' && boot.[18] = '-' && boot.[23] = '-'
  && boot.[14] = '4'
  && List.mem boot.[19] [ '8'; '9'; 'a'; 'b' ]
  &&
  let rec go i =
    i >= 36
    || (List.mem i [ 8; 13; 18; 23 ]
        || (let c = boot.[i] in
            (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')))
       && go (i + 1)
  in
  go 0

let scene_boot () =
  let boot = Lazy.force Cli_wire.boot_id in
  out ("boot|" ^ boot);
  out ("bootfmt|" ^ bs (boot_shape_ok boot));
  out ("boot|again|" ^ Lazy.force Cli_wire.boot_id)

let meta1 : (string * Message.json) list =
  [
    ("goalID", Message.String "g1");
    ("n", Message.Int 42);
    ("f", Message.Float 1.5);
    ("big", Message.Float 1234567.0);
    ("small", Message.Float 0.0000123456789);
  ]

let make_ops ?deep store db =
  Cli_wire.goal_ops ?deep
    ~wake:(fun ~session_id ~inbox_id ->
      Trace.add ("wake|" ^ session_id ^ "|" ^ inbox_id))
    ~on_enqueued:(fun ~session_id ~inbox_id ~item ->
      Trace.add
        ("enqueued|" ^ session_id ^ "|" ^ inbox_id ^ "|"
        ^ Json.to_string item);
      Trace.add ("goal_admit|ok|" ^ inbox_id))
    ~on_title_changed:(fun ~session_id ~title ->
      Trace.add ("title_changed|" ^ session_id ^ "|" ^ title))
    ~store ~db
    ~generate:(fun ~session_id:_ ~prompt:_ -> Ok "")
    ~emit_changed:(fun ~session_id state ->
      Trace.add
        ("emit_changed|" ^ session_id ^ "|"
        ^ match state with
          | Some state -> Json.to_string (Goal.state_to_json state)
          | None -> "none"))
    ~persist:(fun session -> Trace.add ("persist|" ^ session.Session.id))
    ~compact:(fun ~session_id:_ -> ())
    ()

let scene_goal_a () =
  Message.reset_counter ();
  let store = Session_store.create () in
  let ses = Session.create "ses1" in
  ignore
    (Session.add_message ses
       (Message.User
          {
            base =
              { id = "m0"; metadata = []; time_created = 1700000000000L };
            text = "first";
            files = None;
            agents = None;
            skills = None;
          }));
  Session_store.add store ses;
  let deep = Session_deep.create () in
  let ops = make_ops ~deep store None in
  let t0 = Trace.count () in
  ops.Goal_wire.synthetic ~session_id:"ses1" ~text:"syn text"
    ~description:(Some "desc1") ~metadata:meta1
    ~delivery:Session_runner.Steer;
  ops.Goal_wire.synthetic ~session_id:"ses1" ~text:"syn2" ~description:None
    ~metadata:meta1 ~delivery:Session_runner.Queue;
  Trace.flush_from t0;
  out ("goal|inbox|" ^ ns (List.length deep.Session_deep.inbox));
  List.iter
    (fun item ->
      out
        ("goal|item|" ^ item.Session_deep.id ^ "|" ^ item.kind ^ "|"
        ^ bs item.wake_on_restart ^ "|"
        ^ Json.to_string (Session_deep.inbox_item_json item)))
    deep.Session_deep.inbox;
  (store, deep, ops)

let msg_s message =
  let base = Message.base_of message in
  let meta_s =
    if base.metadata = [] then ""
    else
      "|meta="
      ^ Json.to_string
          (Json.Object
             (List.map
                (fun (k, v) -> (k, Runner_provider.json_of_message_json v))
                base.metadata))
  in
  let conv_s name items =
    match items with
    | None -> ""
    | Some items ->
        "|" ^ name ^ "="
        ^ Json.to_string
            (Json.Array (List.map Runner_provider.json_of_message_json items))
  in
  match message with
  | Message.Synthetic { text; description; _ } ->
      "synthetic:" ^ text
      ^ (match description with Some d -> "|desc=" ^ d | None -> "")
      ^ meta_s
  | Message.User { text; files; agents; skills; _ } ->
      "user:" ^ text ^ meta_s ^ conv_s "files" files
      ^ conv_s "agents" agents ^ conv_s "skills" skills

let scene_goal_b (store, deep, ops) =
  Session_deep.stage_revert deep "ses1" "m0";
  (match Session_store.get store "ses1" with
   | Some ses -> ses.Session.revert <- Some "m0"
   | None -> ());
  let t1 = Trace.count () in
  ops.Goal_wire.synthetic ~session_id:"ses1" ~text:"syn3" ~description:None
    ~metadata:meta1 ~delivery:Session_runner.Steer;
  Trace.flush_from t1;
  let input : Goal_wire.prompt_input =
    {
      text = "";
      files = [ pj "{\"path\":\"a.txt\"}" ];
      agents = [ pj "{\"name\":\"build\"}" ];
      skills = [];
      delivery = Session_runner.Queue;
    }
  in
  let t2 = Trace.count () in
  ops.Goal_wire.prompt ~session_id:"ses1" ~input ~text:"do it" ~metadata:meta1;
  Trace.flush_from t2;
  out
    ("goal|msgs|"
    ^ ns
        (match Session_store.get store "ses1" with
         | Some ses -> Session.count ses
         | None -> 0));
  let t3 = Trace.count () in
  ops.Goal_wire.update_title ~session_id:"ses1" ~title:"New Title";
  ops.Goal_wire.update_title ~session_id:"ghost" ~title:"Nope";
  (match Session_store.get store "ghost" with
   | None -> Trace.add "title|none|ghost"
   | Some _ -> ());
  let history = ops.Goal_wire.history ~session_id:"ses1" in
  Trace.add ("history|ses1|" ^ ns (List.length history));
  List.iter
    (fun m -> Trace.add ("history.msg|" ^ Message.id m ^ "|" ^ msg_s m))
    history;
  let history_g = ops.Goal_wire.history ~session_id:"ghost" in
  Trace.add ("history|ghost|" ^ ns (List.length history_g));
  Trace.flush_from t3;
  (* no-deep fallback *)
  Message.reset_counter ();
  let store2 = Session_store.create () in
  Session_store.add store2 (Session.create "ses1");
  let ops2 = make_ops store2 None in
  let t4 = Trace.count () in
  Session_store.trace_nodeep := true;
  ops2.Goal_wire.synthetic ~session_id:"ses1" ~text:"fallback syn"
    ~description:(Some "d") ~metadata:meta1
    ~delivery:Session_runner.Steer;
  let input2 : Goal_wire.prompt_input =
    {
      text = "";
      files = [ pj "{\"path\":\"a.txt\"}" ];
      agents = [];
      skills = [ pj "{\"name\":\"build\"}" ];
      delivery = Session_runner.Steer;
    }
  in
  ops2.Goal_wire.prompt ~session_id:"ses1" ~input:input2
    ~text:"fallback prompt" ~metadata:meta1;
  ops2.Goal_wire.prompt ~session_id:"ghost" ~input:input2 ~text:"lost"
    ~metadata:meta1;
  Session_store.trace_nodeep := false;
  (match Hashtbl.find_opt store2 "ghost" with
   | None -> Trace.add "append|none|ghost"
   | Some _ -> ());
  let history2 = ops2.Goal_wire.history ~session_id:"ses1" in
  Trace.add ("history|ses1|" ^ ns (List.length history2));
  List.iter
    (fun m -> Trace.add ("history.msg|" ^ Message.id m ^ "|" ^ msg_s m))
    history2;
  Trace.flush_from t4

let goal_seed_json id objective status reason rounds boot =
  Json.Object
    ([
       ("id", Json.String id);
       ("objective", Json.String objective);
       ("status", Json.String status);
     ]
    @ (match reason with
       | Some r -> [ ("reason", Json.String r) ]
       | None -> [])
    @ [
        ("rounds", Json.Number (ns rounds));
        ("maxRounds", Json.Number "50");
        ("boot", Json.String boot);
        ("updatedAt", Json.Number "1699999000000");
      ])

let scene_goal_c () =
  let store = Session_store.create () in
  Session_store.add store (Session.create "ses1");
  Session_store.add store (Session.create "ses2");
  let seeds =
    [
      ("session:ses1", goal_seed_json "g1" "obj" "active" None 2 "other-boot");
      ( "session:ses2",
        goal_seed_json "g2" "obj2" "paused" (Some "r") 1 "other-boot" );
      ("session:gone", goal_seed_json "g3" "obj3" "active" None 0 "other-boot");
      ("session:bad", pj "{\"id\":\"g4\"}");
    ]
  in
  let t0 = Trace.count () in
  let throwaway = Cli_wire.goal_storage ~db:None () in
  List.iter (fun (k, v) -> storage_set_mem throwaway k v) seeds;
  Goal_wire.expect_memory := true;
  Goal_wire.memory_seed := seeds;
  let goal =
    Cli_wire.goal_create ~store ~db:None
      ~generate:(fun ~session_id:_ ~prompt:_ -> Ok "")
      ~emit_changed:(fun ~session_id state ->
        Trace.add
          ("emit_changed|" ^ session_id ^ "|"
          ^ match state with
            | Some state -> Json.to_string (Goal.state_to_json state)
            | None -> "none"))
      ~persist:(fun _ -> ())
      ~compact:(fun ~session_id:_ -> ())
      ()
  in
  storage_scan goal.Goal_wire.ops.storage "session:";
  Trace.flush_from t0;
  Goal_wire.expect_memory := false;
  (* db sweep *)
  Sqlite_store.reset_tables ();
  let store4 = Session_store.create () in
  Session_store.add store4 (Session.create "ses1");
  let db = Sqlite_store.make ~token:7 ~path:"/data/opencode.db" in
  let t1 = Trace.count () in
  let seed_value = goal_seed_json "g1" "obj" "active" None 2 "other-boot" in
  let namespace = Cli_wire.plugin_storage_namespace "opencode.goal" in
  ignore
    (Sqlite_store.exec db
       (Printf.sprintf
          "INSERT INTO kv (key, value, time_created, time_updated) VALUES \
           (%s, %s, %d, %d) ON CONFLICT(key) DO UPDATE SET value = \
           excluded.value, time_updated = excluded.time_updated;"
          (Sqlite_store.sql_text (namespace ^ "session:ses1"))
          (Sqlite_store.sql_text (Json.to_string seed_value))
          1700000000000 1700000000000));
  Trace.add "storage.set|session:ses1";
  ignore
    (Cli_wire.goal_create ~store:store4 ~db:(Some db)
       ~generate:(fun ~session_id:_ ~prompt:_ -> Ok "")
       ~emit_changed:(fun ~session_id state ->
         Trace.add
           ("emit_changed|" ^ session_id ^ "|"
           ^ match state with
             | Some state -> Json.to_string (Goal.state_to_json state)
             | None -> "none"))
       ~persist:(fun _ -> ())
       ~compact:(fun ~session_id:_ -> ())
       ());
  Trace.flush_from t1

let show_agent tag (a : Agent.info) =
  let model_s =
    match a.model with
    | Some ref ->
        ref.Model_ref.provider_id ^ "/" ^ ref.model_id ^ "#"
        ^ Option.value ref.variant ~default:"-"
    | None -> "-"
  in
  out
    (tag ^ "|agent|" ^ a.id ^ "|" ^ a.name ^ "|" ^ Agent.mode_to_string a.mode
    ^ "|" ^ bs a.hidden ^ "|"
    ^ Option.value a.description ~default:"-"
    ^ "|"
    ^ Option.value a.system ~default:"-"
    ^ "|" ^ model_s ^ "|" ^ Agent.rest_json a)

let show_registry tag (agents : Agent.registry) catalog commands default_model =
  List.iter (show_agent tag) agents.Agent.agents;
  out (tag ^ "|default|" ^ Option.value agents.default ~default:"-");
  List.iter
    (fun (snapshot : Models_catalog.snapshot) ->
      out
        (tag ^ "|provider|" ^ snapshot.provider.id ^ "|"
        ^ snapshot.provider.name ^ "|"
        ^ Json.to_string snapshot.provider.json
        ^ "|env=" ^ ns (List.length snapshot.environment));
      List.iter
        (fun (model : Models_catalog.model_info) ->
          out
            (tag ^ "|model|" ^ snapshot.provider.id ^ "|" ^ model.id ^ "|"
            ^ model.name ^ "|" ^ Json.to_string model.json))
        snapshot.models)
    catalog;
  List.iter
    (fun (name, description) ->
      out (tag ^ "|command|" ^ name ^ "|" ^ Option.value description ~default:"-"))
    commands;
  match default_model with
  | Some (ref : Model_ref.t) ->
      out (tag ^ "|default_model|" ^ ref.provider_id ^ "/" ^ ref.model_id)
  | None -> out (tag ^ "|default_model|-")

let seed_state () =
  let a1 : Agent.info =
    {
      (Agent.default_info "build") with
      description = Some "main agent";
      system = Some "sys";
      model =
        Some
          { Model_ref.provider_id = "p1"; model_id = "m1"; variant = Some "high" };
      color = Some "red";
      steps = Some 5;
      instructions = Some "ins";
      permissions = [ "*:*:allow" ];
    }
  in
  let a2 : Agent.info =
    { (Agent.default_info "explore") with mode = Agent.Subagent; hidden = true }
  in
  let registry : Agent.registry =
    { agents = [ a1; a2 ]; default = Some "build" }
  in
  let catalog : Models_catalog.snapshot list =
    [
      {
        provider =
          {
            id = "p1";
            name = "Provider 1";
            json = pj "{\"id\":\"p1\",\"name\":\"Provider 1\"}";
          };
        models =
          [
            {
              id = "m1";
              name = "Model 1";
              json =
                pj
                  "{\"id\":\"m1\",\"providerID\":\"p1\",\"name\":\"Model 1\",\"limit\":{\"context\":1000}}";
            };
            {
              id = "m2";
              name = "Model 2";
              json =
                pj "{\"id\":\"m2\",\"providerID\":\"p1\",\"name\":\"Model 2\"}";
            };
          ];
        environment = [ "P1_KEY" ];
      };
    ]
  in
  let commands = [ ("goal", Some "goal cmd"); ("help", None) ] in
  (registry, catalog, commands, a1)

let scene_seed () =
  let registry, catalog, commands, a1 = seed_state () in
  out
    ("seed|"
    ^ Json.to_string
        (Cli_wire.plugin_seed_state ~agents:registry ~catalog ~commands));
  out ("seed|agent|" ^ Json.to_string (Cli_wire.agent_seed_json a1));
  let transforms =
    pj
      "{\"agent\":{\"agents\":[{\"id\":\"build\",\"name\":\"Build2\",\"mode\":\"all\",\"hidden\":true,\"description\":\"new desc\",\"model\":{\"providerID\":\"p2\",\"id\":\"mx\"}},{\"id\":\"newagent\",\"system\":\"s2\"},{\"name\":\"noid\"}],\"default\":\"newagent\"},\"provider\":[{\"provider\":{\"id\":\"p2\",\"name\":\"Provider 2\"},\"models\":[{\"id\":\"mx\",\"providerID\":\"p2\",\"name\":\"MX\"},{\"id\":\"bad\"}]}],\"model\":{\"models\":{\"p2\":[{\"id\":\"my\",\"providerID\":\"p2\",\"name\":\"MY\"}]},\"defaultModel\":{\"providerID\":\"p2\",\"modelID\":\"my\"}},\"command\":[{\"name\":\"goal\",\"description\":\"goal v2\"},{\"name\":\"extra\"},{\"description\":\"noname\"}]}"
  in
  let agents, catalog, commands, dm =
    Cli_wire.merge_transforms ~agents:registry ~catalog ~commands transforms
  in
  show_registry "merge" agents catalog commands dm;
  let agents, catalog, commands, dm =
    Cli_wire.merge_transforms ~agents ~catalog ~commands (pj "{}")
  in
  show_registry "merge2" agents catalog commands dm;
  let agents, catalog, commands, dm =
    Cli_wire.merge_transforms ~agents ~catalog ~commands
      (pj
         "{\"agent\":{\"agents\":\"nope\"},\"provider\":[],\"command\":\"x\",\"model\":{\"models\":[]}}")
  in
  show_registry "merge3" agents catalog commands dm;
  seed_state ()

let install_fn target =
  match target with
  | "pkg-a" ->
      Trace.add "plugin.install|pkg-a|/installed/pkg-a|pkg-a-name";
      Ok ("/installed/pkg-a", "pkg-a-name")
  | _ ->
      Trace.add ("plugin.install|" ^ target ^ "|err");
      Error "install failed"

let installed_items () : Plugin_wiring.plan_item list =
  [
    { target = "./localplug"; options = []; kind = Plugin_wiring.Discovered; name = None };
    {
      target = "/installed/pkg-a";
      options = [ ("k", Json.Number "1") ];
      kind = Plugin_wiring.Configured;
      name = Some "pkg-a-name";
    };
    { target = "pkg-b"; options = []; kind = Plugin_wiring.Configured; name = None };
  ]

let set_fingerprint registry catalog commands =
  let seed =
    Cli_wire.plugin_seed_state ~agents:registry ~catalog ~commands
  in
  Plugin_wiring.fingerprint_ref :=
    Digest.to_hex
      (Digest.string
         (Json.to_string seed
         ^ String.concat "\n"
             (List.map
                (fun (item : Plugin_wiring.plan_item) ->
                  item.target ^ Json.to_string (Json.Object item.options))
                (installed_items ()))));
  Plugin_wiring.fingerprint_traced := false

let print_merge_lines wiring =
  match wiring with
  | None -> Trace.add "push_hook.clear"
  | Some wiring ->
      List.iter
        (fun (plugin : Plugin_wiring.loaded_plugin) ->
          if plugin.loaded <> None then
            Trace.add ("plugin.merge|" ^ plugin.target)
          else Trace.add ("plugin.failed|" ^ plugin.target))
        wiring.Plugin_wiring.plugins;
      if Server_gap.has_hook Server_gap.default_state then
        Trace.add "push_hook.set"
      else Trace.add "push_hook.clear"

let notif : Push_sender.notification =
  {
    id = "n1";
    type_ = "turn";
    session_id = "ses1";
    directory = "/dir";
    time = 1700000000;
    title = "Orig";
    body = "Body";
    data = pj "{\"a\":1}";
    attention = true;
  }

let scene_load_a (registry, catalog, commands, _) =
  Plugin_wiring.plan_script := [];
  Plugin_wiring.load_script := [];
  let t0 = Trace.count () in
  let _, _, _, _, wiring =
    Cli_wire.load_plugins ~install:(Some install_fn) ~config_directories:[]
      ~config_directory:"/cfg" ~entries:[] ~agents:registry ~catalog ~commands
  in
  print_merge_lines wiring;
  Trace.flush_from t0;
  out
    ("load0|wiring|"
    ^ match wiring with Some w -> ns w.Plugin_wiring.wid | None -> "-1");
  Plugin_wiring.plan_script :=
    [
      { target = "./localplug"; options = []; kind = Plugin_wiring.Discovered; name = None };
      {
        target = "pkg-a";
        options = [ ("k", Json.Number "1") ];
        kind = Plugin_wiring.Configured;
        name = None;
      };
      { target = "pkg-b"; options = []; kind = Plugin_wiring.Configured; name = None };
    ];
  Plugin_wiring.load_script :=
    [
      ( "./localplug",
        ( true,
          "{\"command\":[{\"name\":\"localcmd\",\"description\":\"lc\"}]}",
          false,
          0,
          "",
          "" ) );
      ( "/installed/pkg-a",
        ( true,
          "{\"agent\":{\"agents\":[{\"id\":\"build\",\"name\":\"Build3\"}]}}",
          true,
          0,
          "{\"title\":\"Edited\",\"skip\":false,\"attention\":false,\"data\":{\"x\":1}}",
          "" ) );
    ];
  set_fingerprint registry catalog commands;
  let t1 = Trace.count () in
  let agents, catalog1, commands1, dm, wiring =
    Cli_wire.load_plugins ~install:(Some install_fn) ~config_directories:[]
      ~config_directory:"/cfg" ~entries:[] ~agents:registry ~catalog ~commands
  in
  print_merge_lines wiring;
  Trace.flush_from t1;
  out
    ("load1|wiring|"
    ^ match wiring with Some w -> ns w.Plugin_wiring.wid | None -> "-1");
  show_registry "load1" agents catalog1 commands1 dm;
  let t2 = Trace.count () in
  let kind, edited, _error =
    Server_gap.invoke_push Server_gap.default_state notif
  in
  Trace.flush_from t2;
  out
    ("push|res|" ^ ns kind ^ "|" ^ edited.title ^ "|" ^ edited.body ^ "|"
    ^ bs edited.attention ^ "|" ^ Json.to_string edited.data);
  set_fingerprint registry catalog commands;
  let t3 = Trace.count () in
  let _, _, _, _, wiring =
    Cli_wire.load_plugins ~install:(Some install_fn) ~config_directories:[]
      ~config_directory:"/cfg" ~entries:[] ~agents:registry ~catalog ~commands
  in
  print_merge_lines wiring;
  Trace.flush_from t3;
  out
    ("load2|wiring|"
    ^ match wiring with Some w -> ns w.Plugin_wiring.wid | None -> "-1");
  (catalog, commands)

let set_trig trig_kind trig_err trig_text =
  Plugin_wiring.load_script :=
    List.map
      (fun (target, (loaded, transforms, push_hook, _, _, _)) ->
        if target = "/installed/pkg-a" then
          (target, (loaded, transforms, push_hook, trig_kind, trig_text, trig_err))
        else (target, (loaded, transforms, push_hook, trig_kind, trig_text, trig_err)))
      !Plugin_wiring.load_script

let scene_load_b (catalog, commands) =
  let reg2 : Agent.registry =
    { agents = [ Agent.default_info "solo" ]; default = None }
  in
  set_trig 1 "hook failed" "";
  set_fingerprint reg2 catalog commands;
  let t4 = Trace.count () in
  let _, _, _, _, wiring =
    Cli_wire.load_plugins ~install:(Some install_fn) ~config_directories:[]
      ~config_directory:"/cfg" ~entries:[] ~agents:reg2 ~catalog ~commands
  in
  print_merge_lines wiring;
  Trace.flush_from t4;
  out
    ("load3|wiring|"
    ^ match wiring with Some w -> ns w.Plugin_wiring.wid | None -> "-1");
  let t5 = Trace.count () in
  let kind, _, error = Server_gap.invoke_push Server_gap.default_state notif in
  Trace.flush_from t5;
  out ("push|err|" ^ ns kind ^ "|" ^ error);
  set_trig 0 "" "{\"skip\":true}";
  set_fingerprint reg2 catalog commands;
  let t6 = Trace.count () in
  let _, _, _, _, wiring =
    Cli_wire.load_plugins ~install:(Some install_fn) ~config_directories:[]
      ~config_directory:"/cfg" ~entries:[] ~agents:reg2 ~catalog ~commands
  in
  print_merge_lines wiring;
  Trace.flush_from t6;
  let t7 = Trace.count () in
  let kind, _, _ = Server_gap.invoke_push Server_gap.default_state notif in
  Trace.flush_from t7;
  out ("push|skip|" ^ ns kind);
  Plugin_wiring.plan_script := [];
  let t8 = Trace.count () in
  let _, _, _, _, wiring =
    Cli_wire.load_plugins ~install:(Some install_fn) ~config_directories:[]
      ~config_directory:"/cfg" ~entries:[] ~agents:reg2 ~catalog ~commands
  in
  print_merge_lines wiring;
  Trace.flush_from t8;
  let t9 = Trace.count () in
  let kind, _, _ = Server_gap.invoke_push Server_gap.default_state notif in
  Trace.flush_from t9;
  out ("push|inline|" ^ ns kind)

let scene_worktree () =
  let t0 = Trace.count () in
  let project = Cli_wire.worktree_project ~db:None ~id:"proj1" ~worktree:"/wt" in
  Trace.add
    ("worktree.project|" ^ project.id ^ "|" ^ project.worktree ^ "|start="
    ^ Option.value project.start_command ~default:"none");
  Sqlite_store.reset_tables ();
  Sqlite_store.seed_project "proj1" (Some "{\"start\":\"make run\"}");
  Sqlite_store.seed_project "proj2" (Some "not json");
  Sqlite_store.seed_project "proj3" (Some "{\"other\":1}");
  let db = Sqlite_store.make ~token:7 ~path:"/data/opencode.db" in
  List.iter
    (fun (id, worktree) ->
      let project =
        Cli_wire.worktree_project ~db:(Some db) ~id ~worktree
      in
      Trace.add
        ("worktree.project|" ^ project.id ^ "|" ^ project.worktree
        ^ "|start="
        ^ Option.value project.start_command ~default:"none"))
    [ ("proj1", "/wt"); ("proj2", "/wt2"); ("proj3", "/wt3"); ("ghost", "/wt4") ];
  Trace.flush_from t0

let scene_v1 () =
  (try Unix.mkdir "/data" 0o755 with _ -> ());
  (try Unix.mkdir "/repo" 0o755 with _ -> ());
  (try Unix.mkdir "/plain" 0o755 with _ -> ());
  let oc = open_out "/data/opencode.db" in
  close_out oc;
  Worktree.discover_script := [ ("/repo", Some "/repo-top"); ("/plain", None) ];
  Project_id.script := [ ("/repo", "pid-repo"); ("/plain", "pid-plain") ];
  Sqlite_store.open_script := [ ("/data/bad.db", Error "cannot open") ];
  let t0 = Trace.count () in
  List.iter
    (fun directory ->
      match Cli_wire.resolve_directory directory with
      | Some resolved ->
          Trace.add
            ("v1.resolve|" ^ directory ^ "|" ^ resolved.project_id ^ "|"
            ^ resolved.project_canonical ^ "|"
            ^ Option.value resolved.project_vcs ~default:"none")
      | None -> Trace.add ("v1.resolve|none|" ^ directory))
    [ "/repo"; "/plain"; "/missing" ];
  V1_migration.run_result := Ok V1_migration.Completed;
  (match Cli_wire.run_v1_migration ~db_path:":memory:" ~data_dir:"/data" with
   | Ok _ -> Trace.add "v1.run|completed"
   | Error _ -> Trace.add "v1.run|error|memory");
  ignore (Cli_wire.run_v1_migration ~db_path:"/data/opencode.db" ~data_dir:"/data");
  V1_migration.run_result := Error "disk full";
  ignore (Cli_wire.run_v1_migration ~db_path:"/data/opencode.db" ~data_dir:"/data");
  (match Cli_wire.run_v1_migration ~db_path:"/data/bad.db" ~data_dir:"/data" with
   | Ok _ -> Trace.add "v1.run|completed"
   | Error error ->
       Trace.add ("v1.run|error|" ^ Sqlite_store.error_to_string error));
  Trace.add "v1.start|skip";
  Cli_wire.start_v1_migration ~db_path:":memory:" ~data_dir:"/data";
  Trace.add "v1.start|skip";
  Cli_wire.start_v1_migration ~db_path:"/data/absent.db" ~data_dir:"/data";
  V1_migration.run_result := Ok V1_migration.Completed;
  Trace.add "v1.start|fork";
  let trace_file = "/tmp/cw_v1_trace.txt" in
  (try Sys.remove trace_file with _ -> ());
  Unix.putenv "CW_TRACE_FILE" trace_file;
  Cli_wire.start_v1_migration ~db_path:"/data/opencode.db" ~data_dir:"/data";
  ignore (Unix.select [] [] [] 0.3);
  Unix.putenv "CW_TRACE_FILE" "";
  (try
     let ic = open_in trace_file in
     let rec read_all () =
       match input_line ic with
       | line ->
           Trace.add line;
           read_all ()
       | exception End_of_file -> ()
     in
     read_all ();
     close_in ic
   with _ -> ());
  Trace.add "v1.start|reaped";
  let status_line db_path =
    Trace.add
      ("v1.status|" ^ Json.to_string (Cli_wire.v1_status_json ~db_path))
  in
  status_line ":memory:";
  status_line "/data/absent.db";
  V1_migration.status_script := V1_migration.Required;
  ignore (Cli_wire.v1_status_json ~db_path:"/data/opencode.db");
  V1_migration.status_script :=
    V1_migration.Running
      { label = "Importing sessions"; numerator = None; denominator = None };
  ignore (Cli_wire.v1_status_json ~db_path:"/data/opencode.db");
  V1_migration.status_script := V1_migration.Error "boom";
  ignore (Cli_wire.v1_status_json ~db_path:"/data/opencode.db");
  status_line "/data/bad.db";
  Trace.flush_from t0

let scene_relays () =
  let urls =
    [
      "https://relay.example.com";
      "http://relay.example.com:8080/path?q=1#frag";
      "https://relay.example.com:0";
      "https://relay.example.com:65536";
      "https://relay.example.com:65535";
      "ftp://relay.example.com";
      "https://user@relay.example.com";
      "https://-bad.example.com";
      "https://bad-.example.com";
      "https://a..b.com";
      "https://192.168.0.1";
      "https://192.168.0.256";
      "https://123.456";
      "https://example.123";
      "https://[::1]:8443";
      "https://[::1]";
      "https://[::1";
      "https://[::1]:abc";
      "https://exa mple.com";
      "https://example.com\\path";
      "https://";
      "http://a";
      "https://example.com.";
      "https://example.com:080";
      "https://exam_ple.com";
      "HTTPS://example.com";
      "https://example.com:99999999999999999999";
    ]
  in
  List.iter
    (fun url ->
      out ("relay|" ^ Trace.esc url ^ "|" ^ bs (Cli_wire.relay_url_valid url)))
    urls;
  let show tag entries show_len =
    match Cli_wire.machine_relays_of_entries entries with
    | None ->
        out (tag ^ "false");
        []
    | Some urls ->
        if show_len then out (tag ^ "true|" ^ ns (List.length urls))
        else out (tag ^ "true");
        urls
  in
  let entries = ref [] in
  ignore (show "relays|none|" !entries false);
  entries :=
    !entries
    @ [
        Config_load.Document
          {
            path = "r1";
            info =
              cfg "r1" "{\"experimental\":{\"machine_relays\":false}}" "{}" [];
          };
      ];
  ignore (show "relays|false|" !entries true);
  entries :=
    !entries
    @ [
        Config_load.Directory "rd";
        Config_load.Integration
          {
            integration_id = "r2";
            organization = None;
            info =
              cfg "r2"
                "{\"experimental\":{\"machine_relays\":[\"https://a.example.com\",\"http://b.example.com:9000\"]}}"
                "{}" [];
          };
      ];
  let urls = show "relays|list|" !entries true in
  List.iter (fun url -> out ("relays|url|" ^ url)) urls;
  entries :=
    !entries
    @ [
        Config_load.Wellknown
          {
            integration_id = "r3";
            info =
              cfg "r3"
                "{\"experimental\":{\"machine_relays\":[\"https://a.example.com\",\"bad\"]}}"
                "{}" [];
          };
      ];
  ignore (show "relays|badlist|" !entries false);
  entries :=
    !entries
    @ [
        Config_load.Document
          {
            path = "r4";
            info =
              cfg "r4" "{\"experimental\":{\"machine_relays\":[]}}" "{}" [];
          };
      ];
  ignore (show "relays|empty|" !entries true);
  entries :=
    !entries
    @ [
        Config_load.Document
          {
            path = "r5";
            info =
              cfg "r5" "{\"experimental\":{\"machine_relays\":\"x\"}}" "{}" [];
          };
      ];
  ignore (show "relays|str|" !entries false)

let scene_pty () =
  let ptys =
    [
      "{\"directory\":\"/d\",\"instanceID\":\"i1\",\"ticket\":\"t1\",\"expiresAt\":123}";
      "{\"directory\":\"/d\",\"instanceID\":\"i1\",\"ticket\":\"t1\",\"expiresAt\":\"123\"}";
      "{\"directory\":\"/d\",\"instanceID\":\"i1\"}";
      "[1]";
      "junk";
      "{\"directory\":\"/d\",\"instanceID\":\"i1\",\"ticket\":\"t1\",\"expiresAt\":1.5,\"extra\":true}";
    ]
  in
  List.iteri
    (fun i text ->
      out
        ("pty|" ^ ns i ^ "|"
        ^ match Cli_wire.pty_handoff_of_string text with
          | Some value -> Json.to_string value
          | None -> "none"))
    ptys;
  out ("pty|warning|" ^ Cli_wire.pty_handoff_warning)

let scene_release () =
  let rel_case tag env_channel env_version branch run_number run_attempt
      now_iso =
    let channel, version =
      Cli_wire.release_identity ?env_channel ?env_version ~branch ?run_number
        ?run_attempt ~now_iso ()
    in
    out ("release|" ^ tag ^ "|" ^ channel ^ "|" ^ version)
  in
  rel_case "r1" None None "latest" None None "";
  rel_case "r2" (Some "beta") None "main" None None "2026-12-20T22:13:07Z";
  rel_case "r3" None (Some "3.0.0") "feat/x" None None "";
  rel_case "r4" None (Some "0.0.0-dev-1") "feat/x y" (Some "42") (Some "2") "";
  rel_case "r5" None None "" None None "2026-01-02T03:04:05";
  rel_case "r6" None None "-weird" (Some "7") (Some "1") "";
  rel_case "r7" (Some "") None "  spaced  " None None "short";
  rel_case "r8" None (Some "") "dev" None None ""

exception Pretty_exn of string

let scene_handler () =
  Printexc.register_printer (function
    | Pretty_exn s -> Some ("Failure(\"" ^ s ^ "\")")
    | _ -> None);
  out
    ("pretty|1|"
    ^ Trace.esc
        (Cli_wire.handler_error_pretty (Failure "boom")
           "Raised at Foo.bar\nCalled from Baz.qux\n"));
  out
    ("pretty|2|"
    ^ Trace.esc (Cli_wire.handler_error_pretty (Invalid_argument "bad arg") ""));
  out
    ("pretty|3|"
    ^ Trace.esc
        (Cli_wire.handler_error_pretty (Pretty_exn "x")
           "  \n  frame one  \n\nframe two\n"))

let scene_runners () =
  let t0 = Trace.count () in
  let store = Session_store.create () in
  let registry, _, _, _ = seed_state () in
  ignore
    (Cli_wire.formatter_of_config ~directory:"/dir"
       (cfg "c1" "{}" "{}" []));
  ignore
    (Cli_wire.session_runner ~store ~agents:registry ~cwd:"/cwd"
       ~provider:() ~title_provider:(fun _ -> ()) ~on_event:(fun _ -> ())
       ~formatter:() ~tool_output:(fun _ -> ()) ());
  ignore
    (Cli_wire.session_runner ~store ~agents:registry ~cwd:"/cwd"
       ~provider:() ());
  ignore
    (Cli_wire.multistep_runner ~surface:"tui" ~store ~agents:registry
       ~cwd:"/cwd" ~provider:() ~formatter:() ~permission_mode:"auto" ());
  ignore
    (Cli_wire.multistep_runner ~surface:"serve" ~store ~agents:registry
       ~cwd:"/cwd2" ~provider:() ~compaction:() ~permission_mode:"ask" ());
  Trace.flush_from t0;
  let convs =
    [
      "123";
      "-9223372036854775807";
      "1.5";
      "1e3";
      "0x10";
      "\"s\"";
      "[1,2.5,null,true]";
      "{\"a\":1e20,\"b\":0.00001,\"c\":1000000.0}";
    ]
  in
  List.iteri
    (fun i text ->
      out
        ("conv|" ^ ns i ^ "|"
        ^ Json.to_string
            (Runner_provider.json_of_message_json
               (Runner_provider.message_json_of_json (pj text)))))
    convs

let () =
  scene_flags ();
  scene_credentials ();
  let service = scene_identity_a () in
  scene_identity_b service;
  scene_identity_c ();
  scene_connect ();
  scene_attach ();
  scene_compact ();
  scene_storage ();
  scene_timers ();
  scene_boot ();
  let goal_state = scene_goal_a () in
  scene_goal_b goal_state;
  scene_goal_c ();
  let seed = scene_seed () in
  let load_state = scene_load_a seed in
  scene_load_b load_state;
  scene_worktree ();
  scene_v1 ();
  scene_relays ();
  scene_pty ();
  scene_release ();
  scene_handler ();
  scene_runners ();
  out "done"
