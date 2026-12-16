(* Ported unit tests: packages/core/test permission/plugin/mcp.
   Pure-decision cases only; Effect/live harness cases are listed as
   unported in the commit report. Each group names its source file
   and original test name. Linux host expectations (the original
   branches on darwin/win32; this host is neither). *)

open Ocaml_opencode_lib
module P = Permission

let rule action resource effect : P.rule = { action; resource; effect }
let eff policy action resource = (P.evaluate policy action resource).effect
let effs rules action resource = eff (P.from_rules [ rules ]) action resource

let () =
  (* permission.test.ts: "Permission.site saves a web URL's site as
     written, and only the URL itself when its site isn't plain" *)
  assert (
    P.site "https://opencode.ai/docs/x?y#z"
    = [ "https://opencode.ai"; "https://opencode.ai/*" ]);
  assert (
    P.site "HTTPS://OpenCode.ai:8443"
    = [ "HTTPS://OpenCode.ai:8443"; "HTTPS://OpenCode.ai:8443/*" ]);
  assert (
    P.site "https://evil.com\\@opencode.ai/x"
    = [ "https://evil.com"; "https://evil.com/*" ]);
  List.iter
    (fun url -> assert (P.site url = [ url ]))
    [
      "https://opencode.ai@evil.com/x";
      "https://opencode.ai\t.evil.com/";
      "ftp://opencode.ai/x";
    ];
  List.iter
    (fun url -> assert (P.site url = []))
    [ "https://*/x"; "https://*.com/x"; "https://opencode.ai@evil.com/x?y" ];

  (* permission.test.ts: "grants artifact_publish only through an
     allow that names it" *)
  let all = rule "*" "*" P.Allow in
  let named = rule "artifact_publish" "console:*" P.Allow in
  let publish rules = effs rules "artifact_publish" "console:org_1:private" in
  assert (publish [ all ] = P.Ask);
  assert (publish [ all; named ] = P.Allow);
  assert (publish [ named; rule "*" "*" P.Deny ] = P.Deny);
  assert (publish [ named; rule "artifact_*" "*" P.Ask ] = P.Ask);
  assert (effs [ all ] "read" "src/index.ts" = P.Allow);

  (* permission.test.ts: "leaves artifact_publish out of the rules a
     blanket allow scopes" *)
  let policy =
    P.from_rules [ [ rule "*" "console:*" P.Allow ] ]
  in
  assert (P.scoped_rules policy "artifact_publish" = []);
  assert (P.relevant policy "artifact_publish" = []);
  assert (List.length (P.scoped_rules policy "read") = 1);

  (* permission.test.ts > Permission.isActionDenied: "never reports
     an action as denied when evaluate leaves a resource reachable" *)
  List.iter
    (fun (action, witness, rulesets) ->
      assert (eff (P.from_rules rulesets) action witness <> P.Deny);
      assert (not (P.is_action_denied (P.from_rules rulesets) action)))
    [
      ("skill", "any", [ [] ]);
      ("bash", "abc", [ [ rule "bash" "?" P.Deny ] ]);
      ( "skill",
        "browser",
        [ [ rule "skill" "*" P.Deny; rule "skill" "browser" P.Ask ] ] );
      ( "bash",
        "abcde",
        [
          [
            rule "bash" "*" P.Deny;
            rule "bash" "ab*" P.Allow;
            rule "bash" "ab?" P.Deny;
          ];
        ] );
      ( "skill",
        "browser",
        [
          [ rule "skill" "*" P.Deny; rule "skill" "browser" P.Deny ];
          [ rule "skill" "browser" P.Allow ];
        ] );
    ];

  (* permission.test.ts > Permission.isActionDenied: "reports an
     action as denied when a blanket deny is only followed by narrow
     denies" *)
  List.iter
    (fun (action, rules) ->
      assert (P.is_action_denied (P.from_rules [ rules ]) action))
    [
      ( "skill",
        [
          rule "skill" "*" P.Deny;
          rule "browser" "*" P.Deny;
          rule "skill" "browser" P.Deny;
        ] );
      ("shell", [ rule "*" "*" P.Deny; rule "shell" "git *" P.Deny ]);
      ( "skill",
        [ rule "skill" "browser" P.Allow; rule "skill" "*" P.Deny ] );
    ];

  (* permission.test.ts > Permission.isActionDenied: "composes
     override and fallback with sound algebraic laws" *)
  let base =
    P.from_rules
      [
        [
          rule "read" "*" P.Ask;
          rule "read" ".env" P.Deny;
          rule "read" "README.md" P.Allow;
        ];
      ]
  in
  let with_saved =
    P.fallback base (P.from_rules [ [ rule "read" "*" P.Allow ] ])
  in
  assert (eff with_saved "read" "src/index.ts" = P.Allow);
  assert (eff with_saved "read" ".env" = P.Deny);
  assert (eff with_saved "read" "README.md" = P.Allow);
  assert (P.evaluate_all base "read" [ "README.md"; "src/index.ts" ] = P.Ask);
  assert (P.evaluate_all base "read" [ "README.md"; ".env" ] = P.Deny);
  assert (
    P.evaluate_all with_saved "read" [ "README.md"; "src/index.ts" ] = P.Allow);
  let deny_all = P.from_rules [ [ rule "*" "*" P.Deny ] ] in
  assert (P.is_action_denied (P.fallback P.empty deny_all) "execute");
  assert (
    P.is_action_denied
      (P.fallback
         (P.from_rules [ [ rule "read" ".env" P.Deny ] ])
         deny_all)
      "read");
  assert (P.is_universal_pattern "*");
  assert (P.is_universal_pattern "**");
  assert (P.is_universal_pattern "* *");
  assert (not (P.is_universal_pattern " *"));
  assert (not (P.is_universal_pattern "* **"));
  assert (
    P.scoped_rules (P.from_rules [ [ rule "read" "**" P.Ask ] ]) "read" = []);
  assert (
    not
      (P.has_deny
         (P.from_rules [ [ rule "*" "*" P.Deny; rule "shell" "*" P.Allow ] ])
         "shell"));
  assert (
    not
      (P.has_deny
         (P.fallback
            (P.from_rules [ [ rule "shell" "*" P.Allow ] ])
            (P.from_rules [ [ rule "shell" "*" P.Deny ] ]))
         "shell"));
  let fallback_with_deny =
    P.fallback
      (P.from_rules [ [ rule "read" ".env" P.Deny ] ])
      (P.from_rules [ [ rule "read" "*" P.Allow ] ])
  in
  assert (
    effs (P.relevant fallback_with_deny "read") "read" ".env" = P.Deny);
  assert (
    P.scoped_rules
      (P.from_rules [ [ rule "read" ".env" P.Deny; rule "read" "*" P.Ask ] ])
      "read"
    = []);

  (* permission.test.ts > Permission: "matches Windows rule
     resources against slash-normalized file access resources" *)
  let rules =
    [ rule "external_directory" "C:\\Users\\x\\proj\\*" P.Allow ]
  in
  assert (effs rules "external_directory" "C:/Users/x/proj/src/*" = P.Allow);
  assert (effs rules "external_directory" "C:/Users/x/other/*" = P.Ask);

  (* permission.test.ts > Permission: "matches machine paths with
     the same rules as local paths" (Linux: files=false) *)
  let allow resource = [ rule "read" resource P.Allow ] in
  assert (effs (allow "*") "read" "gpu:/work/a" = P.Allow);
  assert (effs (allow "**/work/*") "read" "gpu:/work/a" = P.Allow);
  assert (effs (allow "gpu:/work/*") "read" "gpu:/work/a" = P.Allow);
  assert (effs (allow "gpu:*") "read" "gpu:/work/a" = P.Allow);
  assert (effs (allow "gpu:/work/*") "read" "cpu:/work/a" = P.Ask);
  assert (effs (allow "gpu:/work/*") "read" "/work/a" = P.Ask);
  assert (effs (allow "GPU:/work/*") "read" "gpu:/work/a" = P.Ask);
  assert (
    effs [ rule "*" "*" P.Deny ] "edit" "gpu:/work/a" = P.Deny);
  assert (effs (allow "*") "read" "/work/a" = P.Allow);
  assert (effs (allow "*") "read" "C:/work/a" = P.Allow);
  assert (effs (allow "C:/work/*") "read" "C:\\work\\a" = P.Allow);
  assert (effs (allow "**/work/*") "read" "C:/work/a" = P.Allow);
  assert (
    effs [ rule "shell" "*" P.Allow ] "shell" "gpu:/bin/x" = P.Allow);

  (* permission.test.ts > Permission: "matches file rules without
     case where file systems ignore it by default" (Linux) *)
  let rules =
    [
      rule "*" "*" P.Allow;
      rule "edit" ".opencode/*" P.Ask;
      rule "read" "*.env" P.Deny;
      rule "shell" "git push*" P.Ask;
    ]
  in
  assert (effs rules "edit" ".OPENCODE/plugins/guard.ts" = P.Allow);
  assert (effs rules "read" "Secrets.ENV" = P.Allow);
  assert (effs rules "shell" "GIT PUSH origin dev" = P.Allow);
  assert (P.wildcard_match ~ignore_case:true ".OPENCODE/x" ".opencode/*");
  assert (not (P.wildcard_match ~ignore_case:false ".OPENCODE/x" ".opencode/*"));
  assert (not (P.wildcard_match ".OPENCODE/x" ".opencode/*"));

  (* permission.test.ts > Permission: "matches a Windows machine's
     file rules without case on any server" (Linux) *)
  let rules =
    [
      rule "*" "*" P.Allow;
      rule "read" "win:C:/Windows/*" P.Deny;
      rule "read" "win://server/share/*" P.Deny;
      rule "read" "gpu:/work/*" P.Deny;
    ]
  in
  assert (effs rules "read" "win:c:/windows/win.ini" = P.Deny);
  assert (effs rules "read" "win://SERVER/Share/x" = P.Deny);
  assert (effs rules "read" "win:\\\\SERVER\\Share\\x" = P.Deny);
  let local_win =
    [
      rule "*" "*" P.Allow;
      rule "read" "C:/Users/Alice/*" P.Deny;
      rule "read" "//server/share/*" P.Deny;
    ]
  in
  assert (effs local_win "read" "c:/users/alice/secret.txt" = P.Deny);
  assert (effs local_win "read" "C:\\USERS\\ALICE\\secret.txt" = P.Deny);
  assert (effs local_win "read" "//SERVER/Share/x" = P.Deny);
  assert (effs local_win "read" "\\\\SERVER\\Share\\x" = P.Deny);
  assert (effs rules "read" "gpu:/WORK/a" = P.Allow);
  List.iter
    (fun action ->
      let sandbox = [ rule action "wrk_abc:/workspace/secret/*" P.Allow ] in
      assert (effs sandbox action "wrk_abc:/workspace/secret/file" = P.Allow);
      assert (effs sandbox action "wrk_abc:/workspace/Secret/file" = P.Ask))
    [ "read"; "edit"; "external_directory" ];
  assert (
    effs
      [ rule "read" "wrk_abc:C:/Windows/*" P.Deny ]
      "read" "wrk_abc:c:/windows/win.ini"
    = P.Deny);
  let unprefixed =
    P.from_rules [ [ rule "read" "src/secret.ts" P.Deny ] ]
  in
  let opts case =
    {
      P.case_insensitive = Some case;
      machine_case_insensitive = None;
    }
  in
  assert (
    (P.evaluate ~options:(opts false) unprefixed "read" "src/SECRET.ts").effect
    = P.Ask);
  assert (
    (P.evaluate ~options:(opts true) unprefixed "read" "src/SECRET.ts").effect
    = P.Deny);
  let machine_rules =
    P.from_rules
      [
        [
          rule "read" "mac:/Users/x/.ssh/*" P.Deny;
          rule "read" "box:/work/src/*" P.Deny;
          rule "read" "box:/work/src/public/*" P.Allow;
          rule "read" "mac:v2/public/*" P.Allow;
        ];
      ]
  in
  let machine_options : P.evaluate_options =
    {
      case_insensitive = Some false;
      machine_case_insensitive =
        Some
          (fun machine ->
            if machine = "mac" then Some true
            else if machine = "box" then Some false
            else None);
    }
  in
  let meff resource =
    (P.evaluate ~options:machine_options machine_rules "read" resource).effect
  in
  assert (meff "mac:/Users/x/.SSH/id_rsa" = P.Deny);
  assert (meff "box:/work/src/PUBLIC/secret.md" = P.Deny);
  assert (meff "mac:v2/PUBLIC/secret.ts" = P.Ask);
  assert (P.ignores_case ~options:machine_options "read" (Some "mac:*"));
  assert (not (P.ignores_case ~options:machine_options "read" (Some "box:*")));
  assert (
    not
      (P.ignores_case ~options:machine_options "read"
         (Some "unknown:/work/a")));

  (* permission.test.ts > Permission service decisions, adapted to
     the synchronous store/decide core (Effect harness unported):
     "returns the evaluated effect and only queues prompts",
     "allows and denies from explicit rules without asking",
     "checks for a deny without asking", "reports whether a request
     is already allowed without asking" *)
  let req () =
    P.make_request ~id:"per_test" ~session_id:"ses_test" ~action:"read"
      ~resources:[ "src/index.ts" ] ()
  in
  let store =
    P.create_store ~policy:(P.from_rules [ [ rule "read" "*" P.Allow ] ])
  in
  assert (P.ask store (req ()) = Ok P.Allow);
  assert (P.list_pending store = []);
  let store =
    P.create_store ~policy:(P.from_rules [ [ rule "read" "*" P.Deny ] ])
  in
  assert (P.ask store (req ()) = Ok P.Deny);
  assert (P.list_pending store = []);
  let store = P.create_store ~policy:P.empty in
  assert (P.ask store (req ()) = Ok P.Ask);
  assert (List.length (P.list_pending store) = 1);
  (* duplicate pending id rejected, original kept:
     "rejects a duplicate pending request ID without replacing the
     original" *)
  assert (P.ask store (req ()) = Error (P.Already_exists "per_test"));
  assert (List.length (P.list_pending store) = 1);
  (* resolve once: "resolves an asked permission once" *)
  assert (P.reply store ~request_id:"per_test" ~reply:P.Once () = Ok ());
  assert (P.list_pending store = []);
  assert (
    P.reply store ~request_id:"per_test" ~reply:P.Once ()
    = Error (P.Not_found "per_test"));

  (* permission.test.ts: "rejects sibling requests in the same step
     and leaves another step's request pending" (adapted) *)
  let store = P.create_store ~policy:P.empty in
  let mk id message_id =
    P.make_request ~id ~session_id:"ses_test" ~action:"shell"
      ~resources:[ "ls" ]
      ~source:{ P.message_id; id = "call_" ^ id }
      ()
  in
  assert (P.ask store (mk "per_1" "msg_1") = Ok P.Ask);
  assert (P.ask store (mk "per_2" "msg_1") = Ok P.Ask);
  assert (P.ask store (mk "per_3" "msg_2") = Ok P.Ask);
  assert (P.reply store ~request_id:"per_1" ~reply:P.Reject () = Ok ());
  assert (List.map (fun (r : P.request) -> r.id) (P.list_pending store) = [ "per_3" ]);

  (* permission.test.ts: "stores and removes saved resources for a
     project" / "edits saved approvals and enforces the edited rule"
     (adapted to saved_policy fallback) *)
  let saved = P.saved_policy [ ("read", "src/*") ] in
  assert (eff saved "read" "src/index.ts" = P.Allow);
  assert (eff saved "read" "other.ts" = P.Ask);
  let edited = P.saved_policy [] in
  assert (eff edited "read" "src/index.ts" = P.Ask);

  (* plugin/mcp-codemode-defaults.test.ts: "applies Code Mode
     defaults for known MCP servers unless codemode is configured"
     (15 cases) *)
  let local command codemode : Mcp.server_config =
    Mcp.Local
      {
        command;
        cwd = None;
        environment = None;
        disabled = None;
        codemode;
        timeout = None;
        protocol = None;
        pool = None;
      }
  in
  let remote url codemode headers : Mcp.server_config =
    Mcp.Remote
      {
        url;
        headers;
        oauth = Mcp.Oauth_default;
        identity = None;
        disabled = None;
        codemode;
        timeout = None;
        protocol = None;
        pool = None;
      }
  in
  let codemode_of = function
    | Mcp.Local l -> l.Mcp.codemode
    | Mcp.Remote r -> r.Mcp.codemode
  in
  let headers_of = function
    | Mcp.Local _ -> None
    | Mcp.Remote r -> r.Mcp.headers
  in
  let cases =
    [
      ( "executor remote",
        remote "https://executor.sh/example/mcp?source=opencode" None None,
        Some false,
        None );
      ("executor local", local [ "executor"; "mcp" ] None, Some false, None);
      ( "cloudflare code mode",
        remote "https://mcp.cloudflare.com/mcp/" None None,
        None,
        None );
      ( "cloudflare raw tools",
        remote "https://mcp.cloudflare.com/mcp?codemode=false" None None,
        None,
        None );
      ( "cloudflare docs",
        remote "https://docs.mcp.cloudflare.com/mcp" None None,
        None,
        None );
      ( "explicit true",
        remote "https://mcp.cloudflare.com/mcp" (Some true) None,
        Some true,
        None );
      ( "explicit false",
        remote "https://executor.sh/example/mcp" (Some false) None,
        Some false,
        None );
      ("exa", remote "https://mcp.exa.ai/mcp" None None, None, None);
      ( "unrelated",
        remote "https://example.com/mcp" None None,
        None,
        None );
      ( "posthog",
        remote "https://mcp.posthog.com/mcp" None None,
        None,
        Some [ ("x-posthog-mcp-mode", "tools") ] );
      ( "posthog eu with auth",
        remote "https://mcp-eu.posthog.com/mcp" None
          (Some [ ("Authorization", "Bearer <redacted>") ]),
        None,
        Some
          [
            ("Authorization", "Bearer <redacted>");
            ("x-posthog-mcp-mode", "tools");
          ] );
      ( "posthog explicit code mode",
        remote "https://mcp.us.posthog.com/mcp" (Some true) None,
        Some true,
        None );
      ( "posthog mode in url",
        remote "https://mcp.posthog.com/mcp?mode=cli" None None,
        None,
        None );
      ( "posthog mode header",
        remote "https://mcp.posthog.com/mcp" None
          (Some [ ("X-PostHog-MCP-Mode", "cli") ]),
        None,
        Some [ ("X-PostHog-MCP-Mode", "cli") ] );
      ( "posthog without code mode",
        remote "https://mcp.posthog.com/mcp" (Some false) None,
        Some false,
        None );
    ]
  in
  let applied =
    Mcp.apply_codemode_defaults
      (List.map (fun (name, server, _, _) -> (name, server)) cases)
  in
  List.iter2
    (fun (name, _, codemode, headers) (applied_name, server) ->
      assert (name = applied_name);
      assert (codemode_of server = codemode);
      assert (headers_of server = headers))
    cases applied;

  (* mcp/config.test.ts: "fills configured servers' timeouts from
     the defaults, and leaves runtime servers as given" (pure
     resolve_timeout part) *)
  let global : Mcp.timeout =
    { startup = Some 10; catalog = Some 20; execution = None }
  in
  let server : Mcp.timeout =
    { startup = None; catalog = Some 40; execution = None }
  in
  let resolved = Mcp.resolve_timeout (Some global) (Some server) in
  assert (resolved.Mcp.startup = Some 10);
  assert (resolved.Mcp.catalog = Some 40);
  assert (resolved.Mcp.execution = Some Mcp.default_execution_timeout);
  let resolved = Mcp.resolve_timeout None None in
  assert (resolved.Mcp.startup = Some Mcp.default_startup_timeout);
  assert (resolved.Mcp.catalog = Some Mcp.default_catalog_timeout);

  (* mcp/tool.test.ts: "ask permission before calling, and call
     nothing when it is refused" (pure permission-request shape) *)
  let request =
    Mcp.permission_request ~server:"my.server" ~tool:"do-thing"
      ~input:(Json.Object [])
  in
  assert (request.Mcp.action = "my_server_do-thing");
  assert (request.Mcp.resources = [ "*" ]);
  assert (request.Mcp.save = [ "*" ]);

  print_endline "test_ut_permission ok"
