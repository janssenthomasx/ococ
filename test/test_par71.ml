open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par71: " ^ name)

let policy action resource effect =
  Json.Object
    [
      ("action", Json.String action);
      ("resource", Json.String resource);
      ("effect", Json.String effect);
    ]

let info policies =
  { Config.empty with Config.policies = Some policies }

let () =
  (* Console organization message follows deciding statement *)
  let entries =
    [
      Config_load.Integration
        {
          integration_id = "opencode";
          organization = Some "Acme";
          info = info [ policy "tool.use" "shell:*" "deny" ];
        };
    ]
  in
  let statements = Managed_policy.statements_of_entries entries in
  check "acme message"
    ((List.hd statements).Permission.m_message = "Blocked by Acme's policy");
  let entries =
    [
      Config_load.Integration
        {
          integration_id = "opencode";
          organization = None;
          info = info [ policy "tool.use" "shell:*" "deny" ];
        };
    ]
  in
  check "unnamed org message"
    ((List.hd (Managed_policy.statements_of_entries entries))
       .Permission.m_message
    = "Blocked by your organization's policy");
  (* authored before console: authored decides *)
  let entries =
    [
      Config_load.Document
        {
          path = None;
          info = info [ policy "tool.use" "shell:*" "deny" ];
        };
      Config_load.Integration
        {
          integration_id = "opencode";
          organization = Some "Acme";
          info = info [ policy "tool.use" "shell:*" "allow" ];
        };
    ]
  in
  let statements = Managed_policy.statements_of_entries entries in
  let request =
    Permission.make_request ~session_id:"ses_t" ~action:"shell"
      ~resources:[ "ls" ] ()
  in
  (match Permission.managed_tool_policy statements request with
   | Some (Permission.Managed_deny message) ->
       check "authored decides" (message = "Blocked by configuration policy")
   | _ -> check "authored decides" false);
  (* server seed carries message; pair/integration wording *)
  let seeded =
    Server_seed.policies_evaluation
      [
        Config_load.Integration
          {
            integration_id = "opencode";
            organization = Some "Acme";
            info =
              info
                [
                  policy "experimental.server.pair" "*" "deny";
                  policy "integration.connect" "github" "deny";
                ];
          };
      ]
  in
  let state = Server_gap.make_state () in
  Server_gap.set_policies state seeded;
  check "pair org message"
    (Server_gap.pair_denied_message state
    = Some "Blocked by Acme's policy: remote access is turned off");
  check "integration org message"
    (match Server_gap.integration_connect_denied state "github" with
     | Some response ->
         String.length response.Http_server.body > 0
         && (try
               ignore
                 (String.index response.Http_server.body 'A');
               true
             with Not_found -> false)
     | None -> false);
  (* MCP origin prefix *)
  let skill : Instructions.skill =
    {
      id = "srv:demo";
      name = "demo";
      description = None;
      autoinvoke = None;
      path = "skill://srv:demo/SKILL.md";
      content = "body";
      files = [];
      origin_server = Some "srv";
    }
  in
  check "mcp prefix"
    (Instructions.instructions_text skill
    = "This skill comes from MCP server \"srv\", not from this machine.\n\nbody");
  let _dir, prepared = Instructions.prepare skill in
  check "prepare prefix"
    (let needle = "This skill comes from MCP server" in
     let rec find i =
       i + String.length needle <= String.length prepared
       && (String.sub prepared i (String.length needle) = needle
          || find (i + 1))
     in
     find 0);
  print_endline "test_par71 ok"
