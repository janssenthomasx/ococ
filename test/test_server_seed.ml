(* Server list-endpoint seeding: real config/skill/mcp/plugin/
   integration/worktree data in schema Info shapes, config policy
   normalization and experimental flag resolution, mirroring
   packages/server/src/handlers/*.ts + core flag/resolve.ts +
   schema/config/policy.ts. *)

open Ocaml_opencode_lib

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  go 0

let json_text value = Json.to_string value

let () =
  (* command.list: builtins init/review + config commands, replace
     by name keeping order. *)
  let config =
    {
      Config.empty with
      commands =
        Some
          [
            ( "deploy",
              Json.Object
                [ ("description", Json.String "Deploy it");
                  ("template", Json.String "go") ] );
            ("init", Json.Object [ ("description", Json.String "Mine") ]);
          ];
    }
  in
  let commands = Server_seed.commands config in
  assert (List.length commands = 5);
  assert (contains (json_text (List.nth commands 0)) "\"name\":\"init\"");
  assert (contains (json_text (List.nth commands 0)) "\"description\":\"Mine\"");
  assert (contains (json_text (List.nth commands 1)) "\"name\":\"review\"");
  assert (contains (json_text (List.nth commands 2)) "\"name\":\"goal\"");
  assert (contains (json_text (List.nth commands 3)) "\"name\":\"automation\"");
  assert (contains (json_text (List.nth commands 4)) "\"name\":\"deploy\"");

  (* reference.list: local path resolution, git cache path, invalid
     alias dropped, hidden/description carried. *)
  let entries =
    [
      Config_load.Document
        {
          path = Some "/proj/opencode.json";
          info =
            {
              Config.empty with
              extra =
                [
                  ( "references",
                    Json.Object
                      [
                        ("docs", Json.String "./docs");
                        ( "lib",
                          Json.Object
                            [
                              ( "repository",
                                Json.String "https://github.com/acme/lib.git" );
                              ("branch", Json.String "main");
                              ("hidden", Json.Bool true);
                            ] );
                        ("bad alias", Json.String "./x");
                      ] );
                ];
            };
        };
    ]
  in
  let references =
    Server_seed.references ~directory:"/proj" ~home:"/home/u"
      ~repos:"/data/repos" entries
  in
  assert (List.length references = 2);
  let docs = json_text (List.nth references 0) in
  assert (contains docs "\"path\":\"/proj/docs\"");
  assert (contains docs "\"type\":\"local\"");
  let lib = json_text (List.nth references 1) in
  assert (contains lib "\"path\":\"/data/repos/github.com/acme/lib@main\"");
  assert (contains lib "\"hidden\":true");

  (* skill.list Info shape. *)
  let skills =
    Server_seed.skills
      [
        {
          Instructions.id = "demo";
          name = "demo";
          description = Some "Demo skill";
          autoinvoke = Some false;
          path = "/skills/demo/SKILL.md";
          content = "body";
          files = [];
          origin_server = None;
        };
      ]
  in
  let skill = json_text (List.hd skills) in
  assert (contains skill "\"autoinvoke\":false");
  assert (contains skill "\"content\":\"body\"");

  (* mcp.list sorted, status tagged, integrationID carried. *)
  let mcp =
    Server_seed.mcp_servers
      [
        ( { Mcp.name = "zeta"; status = Mcp.Disabled; title = None }, None );
        ( { Mcp.name = "alpha";
            status = Mcp.Needs_auth "sign in";
            title = Some "Alpha" },
          Some "mcp_abc" );
      ]
  in
  assert (contains (json_text (List.hd mcp)) "\"name\":\"alpha\"");
  assert (contains (json_text (List.hd mcp)) "\"status\":\"needs_auth\"");
  assert (contains (json_text (List.hd mcp)) "\"integrationID\":\"mcp_abc\"");

  (* integration.list methods/connections shapes. *)
  let integrations =
    Server_seed.integrations
      [
        {
          Auth_login.id = "acme";
          name = "Acme";
          metadata_source = None;
          experimental_status = None;
          methods =
            [
              Auth_login.Key_method { label = None; form = None };
              Auth_login.Env_method { names = [ "ACME_KEY" ] };
              Auth_login.OAuth_method
                { id = "acme-oauth"; label = "Sign in"; form = None };
            ];
          connections =
            [
              Auth_models.Env_connection { name = "ACME_KEY"; status = None };
            ];
        };
      ]
  in
  let integration = json_text (List.hd integrations) in
  assert (contains integration "\"type\":\"key\"");
  assert (contains integration "\"names\":[\"ACME_KEY\"]");
  assert (contains integration "\"type\":\"oauth\"");
  assert (contains integration "\"type\":\"env\"");

  (* policy normalization incl. legacy integration.use prefixes. *)
  let policy_entries =
    [
      Config_load.Document
        {
          path = None;
          info =
            {
              Config.empty with
              policies =
                Some
                  [
                    Json.Object
                      [
                        ("action", Json.String "integration.use");
                        ("resource", Json.String "mcp:github");
                        ("effect", Json.String "deny");
                      ];
                    Json.Object
                      [
                        ("action", Json.String "provider.use");
                        ("resource", Json.String "acme");
                        ("effect", Json.String "allow");
                      ];
                    Json.Object
                      [
                        ("action", Json.String "bogus.use");
                        ("resource", Json.String "*");
                        ("effect", Json.String "allow");
                      ];
                  ];
            };
        };
    ]
  in
  let policies = Server_seed.policies policy_entries in
  assert (List.length policies = 2);
  assert (contains (json_text (List.hd policies)) "\"action\":\"mcp.use\"");
  assert (contains (json_text (List.hd policies)) "\"resource\":\"github\"");

  (* flag resolution: env > config experimental > default;
     opt-in-only skip wildcards; local-only off in release. *)
  let flag_entries =
    [
      Config_load.Document
        {
          path = None;
          info =
            {
              Config.empty with
              extra =
                [
                  ( "experimental",
                    Json.Object
                      [
                        ("full_codemode", Json.Bool true);
                        ("all_flags", Json.Bool true);
                      ] );
                ];
            };
        };
    ]
  in
  let getenv = function
    | "OPENCODE_FLAGS" -> Some "all,-mcp_apps,todo"
    | _ -> None
  in
  let flags =
    Server_seed.resolve_flags ~getenv ~channel:"latest" flag_entries
  in
  let enabled key = (List.assoc key flags).Server_seed.enabled in
  let source key = (List.assoc key flags).Server_seed.source in
  assert (enabled "full_codemode" && source "full_codemode" = "env");
  assert (not (enabled "mcp_apps"));
  assert (enabled "todo");
  assert (not (enabled "env_secrets"));
  assert (not (enabled "opencode_api"));
  assert (enabled "machines");
  let ui = json_text (Server_seed.flag_ui_json flags) in
  assert (contains ui "\"full_codemode\":true");
  assert (contains ui "\"mcp_apps\":false");
  assert (contains ui "\"env_secrets\":false");
  (* release default: everything off without env/config. *)
  let plain =
    Server_seed.resolve_flags ~getenv:(fun _ -> None) ~channel:"latest" []
  in
  assert (not (List.assoc "machines" plain).enabled);
  let dev =
    Server_seed.resolve_flags ~getenv:(fun _ -> None) ~channel:"dev" []
  in
  assert ((List.assoc "machines" dev).enabled);
  assert (not (List.assoc "todo" dev).enabled);
  assert ((List.assoc "opencode_api" dev).enabled);

  (* seeding + handler dispatch over the seeded collections. *)
  let state = Server_gap.make_state ~directory:"/proj" () in
  Server_seed.seed state
    {
      Server_seed.config;
      entries = policy_entries @ flag_entries;
      directory = "/proj";
      home = "/home/u";
      repos = "/data/repos";
      project_id = "prj_1";
      channel = "latest";
      skills = [];
      mcp_statuses = [];
      plugin_infos =
        [
          {
            Plugin.id = Some "acme.plugin";
            source = Plugin.Local "/proj/.opencode/plugin/acme.ts";
            features = { Plugin.no_features with server = true };
            state = Plugin.Active;
          };
        ];
      integrations = [];
      permission_saved = [ ("shell", "git *") ];
      permission_requests = [];
      forms = [];
      shells = [];
      ptys = [];
    };
  let route operation =
    List.find
      (fun (route : Protocol.route) -> route.operation = operation)
      Protocol.routes
  in
  let request : Http_server.request =
    {
      method_ = "GET";
      path = "/";
      query = [];
      headers = [];
      body = "";
    }
  in
  let body operation =
    match Server_gap.handler state request (route operation) [] with
    | Some response -> response.Http_server.body
    | None -> failwith ("no handler for " ^ operation)
  in
  assert (contains (body "command.list") "\"name\":\"deploy\"");
  assert (contains (body "plugin.list") "\"id\":\"acme.plugin\"");
  assert (contains (body "permission.saved.list") "\"action\":\"shell\"");
  assert (contains (body "permission.saved.list") "\"projectID\":\"prj_1\"");
  assert (contains (body "permission.request.list") "\"data\":[]");
  assert (contains (body "experimental.flag.get") "\"full_codemode\":true");
  assert (contains (body "worktree.list") "\"location\"");
  print_endline "test_server_seed ok"
