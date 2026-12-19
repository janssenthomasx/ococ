(* Differential oracle for lib/managed_policy.ml. Mirrors
   managed_policy_harness.sla scenario for scenario. *)
module MP = Managed_policy
module P = Permission

let b v = if v then "1" else "0"

let wm_cases =
  [
    ("abc", "abc", false);
    ("abc", "a?c", false);
    ("abc", "a*", false);
    ("abc", "*c", false);
    ("abc", "a*d", false);
    ("", "*", false);
    ("", "?", false);
    ("a", "?", false);
    ("ab", "?", false);
    ("foo", "foo *", false);
    ("foo bar", "foo *", false);
    ("foobar", "foo *", false);
    ("foo ", "foo *", false);
    ("a\\b", "a/b", false);
    ("a/b", "a\\b", false);
    ("aaab", "*a*a*b", false);
    ("aaac", "*a*a*b", false);
    ("\xF0\x9D\x84\x9E", "?", false);
    ("\xF0\x9D\x84\x9E", "??", false);
    ("\xF0\x9D\x84\x9E", "\xF0\x9D\x84\x9E", false);
    ("\xFFa", "\xFFa", false);
    ("\xFF", "?", false);
    ("\xC3", "?", false);
    ("\xC3\xA9", "?", false);
    ("\xC0\x80", "??", false);
    ("*", "*", false);
    ("a*b", "a?b", false);
    ("foo  x", "foo *", false);
    ("", " *", false);
    (" x", " *", false);
    ("AbC", "aBc", true);
    ("\xC3\x80", "\xC3\xA0", true);
    ("\xC3\x97", "\xC3\x97", true);
    ("\xCE\x91", "\xCE\xB1", true);
    ("\xD0\x90", "\xD0\xB0", true);
    ("\xE2\x84\xAA", "k", true);
    ("\xC5\xB8", "\xC3\xBF", true);
    ("\xC5\xBF", "s", true);
    ("\xCE\xA3", "\xCF\x82", true);
    ("\xCF\x83", "\xCE\xA3", true);
    ("AbC", "abc", false);
  ]

let () =
  List.iteri
    (fun i (input, pattern, ic) ->
      Printf.printf "wm%d=%s\n" i (b (P.wildcard_match ~ignore_case:ic input pattern)))
    wm_cases

let ic_cases =
  let d = P.default_options in
  let ci_true = { P.case_insensitive = Some true; machine_case_insensitive = None } in
  let mach name v =
    {
      P.case_insensitive = None;
      machine_case_insensitive =
        Some (fun prefix -> if prefix = name then v else None);
    }
  in
  let mach_ci name v =
    {
      P.case_insensitive = Some true;
      machine_case_insensitive =
        Some (fun prefix -> if prefix = name then v else None);
    }
  in
  [
    ("tool.use", None, d);
    ("read", None, d);
    ("read", Some "C:/x", d);
    ("read", Some "C:\\x", d);
    ("read", Some "//srv/x", d);
    ("read", Some "\\\\srv", d);
    ("read", Some "/home/x", d);
    ("read", Some "local:C:/x", d);
    ("read", Some "wrk_abc:C:/x", d);
    ("read", Some "wrk_abc:/x", d);
    ("read", Some "myhost:/x", d);
    ("read", Some "myhost:~", d);
    ("read", Some "myhost:*", d);
    ("read", Some "myhost:relative", d);
    ("read", Some "x:/y", d);
    ("read", Some "a:b:c", d);
    ("edit", Some "C:/x", d);
    ("external_directory", Some "wrk_x", d);
    ("read", Some "/x", ci_true);
    ("read", Some "wrk_abc:/x", ci_true);
    ("read", Some "myhost:/x", mach "myhost" (Some true));
    ("read", Some "myhost:/x", mach_ci "myhost" (Some false));
    ("read", Some "myhost:/x", mach "other" (Some true));
    ("read", Some "LOCAL:C:/x", d);
    ("read", Some "wrk_:C:/x", d);
    ("read", Some "a-b:C:/x", d);
  ]

let () =
  List.iteri
    (fun i (action, resource, options) ->
      Printf.printf "ic%d=%s\n" i (b (P.ignores_case ~options action resource)))
    ic_cases

let jobj fields = Json.Object fields
let jstr s = Json.String s

let policy action resource effect =
  jobj [ ("action", jstr action); ("resource", jstr resource); ("effect", jstr effect) ]

let show_statements tag statements =
  Printf.printf "%s_count=%d\n" tag (List.length statements);
  List.iteri
    (fun i s ->
      Printf.printf "%s_%d=%s|%s|%s|%s\n" tag i s.P.m_action s.P.m_resource
        s.P.m_effect s.P.m_message)
    statements

let policies1 =
  [
    policy "tool.use" "shell:*" "deny";
    policy "tool.use" "*" "allow";
    jobj
      [
        ("action", jstr "read");
        ("resource", jstr "/secret/*");
        ("effect", jstr "deny");
        ("message", jstr "no secrets");
      ];
    policy "read" "*" "allow";
    policy "bad" "x" "maybe";
    jobj [ ("action", jstr "x"); ("effect", jstr "deny") ];
    jstr "notanobject";
    jobj
      [
        ("action", jstr "dup");
        ("action", jstr "dup2");
        ("resource", jstr "r");
        ("effect", jstr "deny");
      ];
  ]

let () =
  let statements = MP.statements_of_json policies1 in
  show_statements "st1" statements;
  let show_decision tag action resource =
    Printf.printf "%s=%s\n" tag (MP.decision statements action resource)
  in
  show_decision "dec_shell" "tool.use" "shell:ls";
  show_decision "dec_tool" "tool.use" "read:x";
  show_decision "dec_secret" "read" "/secret/k";
  show_decision "dec_public" "read" "/public";
  show_decision "dec_unknown" "unknown" "x";
  Printf.printf "denied_shell=%s\n" (b (MP.denied statements "tool.use" "shell:ls"));
  let ci_statements =
    MP.statements_of_json [ policy "tool.use" "C:/Data/*" "deny" ]
  in
  let idx_of = function Some _ -> "some" | None -> "none" in
  Printf.printf "match_toolface=%s\n"
    (idx_of
       (P.managed_match ~tool_action:"read" ~tool_resource:"C:/Data/x"
          ci_statements "tool.use" "c:/data/x"));
  Printf.printf "match_plain=%s\n"
    (idx_of (P.managed_match ci_statements "tool.use" "c:/data/x"))

let doc policies : Config_load.entry =
  Config_load.Document { path = None; info = { Config.policies } }

let () =
  let e1 =
    MP.statements_of_entries
      [ doc (Some [ policy "tool.use" "*" "allow"; policy "tool.use" "shell:*" "deny" ]) ]
  in
  show_statements "e1" e1;
  Printf.printf "e1_dec=%s\n" (MP.decision e1 "tool.use" "shell:ls");
  let e2 =
    MP.statements_of_entries
      [
        doc (Some [ policy "tool.use" "shell:*" "deny" ]);
        doc (Some [ policy "tool.use" "*" "allow" ]);
      ]
  in
  Printf.printf "e2_dec=%s\n" (MP.decision e2 "tool.use" "shell:ls");
  let e3 =
    MP.statements_of_entries
      [
        Config_load.Integration
          {
            integration_id = "console";
            organization = Some "Acme";
            info = { Config.policies = Some [ policy "provider.use" "*" "deny" ] };
          };
      ]
  in
  show_statements "e3" e3;
  let e4 =
    MP.statements_of_entries
      [
        Config_load.Integration
          {
            integration_id = "console";
            organization = None;
            info = { Config.policies = Some [ policy "provider.use" "*" "deny" ] };
          };
      ]
  in
  show_statements "e4" e4;
  let e5 =
    MP.statements_of_entries
      [
        Config_load.Wellknown
          {
            integration_id = "https://example.com";
            info = { Config.policies = Some [ policy "websearch.use" "*" "deny" ] };
          };
      ]
  in
  show_statements "e5" e5;
  let e6 =
    MP.statements_of_entries
      [ Config_load.Directory "/x"; doc None; doc (Some []) ]
  in
  show_statements "e6" e6

let cred_store =
  let entry id integration_id active value : Credential.entry =
    { id; integration_id; label = id; active; value }
  in
  {
    Credential.rows =
      [
        {
          Credential.entry =
            entry "cred_b" "anthropic" false
              (Credential.OAuth
                 {
                   method_id = "m";
                   refresh = "r";
                   access = "a";
                   expires = 0;
                   metadata =
                     Some [ ("orgID", jstr "org1"); ("accountID", jstr "acc1") ];
                 });
          seq = 5;
        };
        {
          Credential.entry =
            entry "cred_a" "anthropic" true
              (Credential.Key
                 { key = "k"; metadata = Some [ ("accountID", jstr "acc2") ] });
          seq = 1;
        };
        {
          Credential.entry =
            entry "cred_c" "anthropic" true
              (Credential.External
                 {
                   method_id = "m";
                   metadata =
                     Some [ ("orgID", jstr ""); ("accountID", jstr "acc3") ];
                 });
          seq = 1;
        };
        {
          Credential.entry =
            entry "cred_d" "openai" true
              (Credential.Key { key = "k"; metadata = None });
          seq = 9;
        };
      ];
  }

let show_opt tag = function
  | Some v -> Printf.printf "%s=%s\n" tag v
  | None -> Printf.printf "%s=-\n" tag

let () =
  List.iteri
    (fun i row ->
      show_opt
        (Printf.sprintf "acct%d" i)
        (MP.account_of_value row.Credential.entry.Credential.value))
    cred_store.Credential.rows;
  show_opt "acct_nonstring"
    (MP.account_of_value
       (Credential.Key
          {
            key = "k";
            metadata = Some [ ("orgID", Json.Number "7"); ("accountID", jstr "acc9") ];
          }));
  show_opt "acct_dupkey"
    (MP.account_of_value
       (Credential.Key
          {
            key = "k";
            metadata = Some [ ("orgID", jstr ""); ("orgID", jstr "org2") ];
          }));
  (match Credential.active_entry cred_store "anthropic" with
   | Some e -> Printf.printf "active_anthropic=%s\n" e.Credential.id
   | None -> Printf.printf "active_anthropic=-\n");
  Printf.printf "res_acct=%s\n" (MP.integration_resource "anthropic" (Some "acc3"));
  Printf.printf "res_bare=%s\n" (MP.integration_resource "anthropic" None);
  let deny_acct =
    MP.statements_of_json [ policy "integration.use" "anthropic#acc3" "deny" ]
  in
  let deny_bare =
    MP.statements_of_json [ policy "integration.use" "anthropic" "deny" ]
  in
  let deny_openai =
    MP.statements_of_json [ policy "integration.use" "openai" "deny" ]
  in
  Printf.printf "intdenied_acct=%s\n"
    (b (MP.integration_denied deny_acct cred_store "anthropic"));
  Printf.printf "intdenied_bare=%s\n"
    (b (MP.integration_denied deny_bare cred_store "anthropic"));
  Printf.printf "intdenied_openai=%s\n"
    (b (MP.integration_denied deny_openai cred_store "openai"));
  Printf.printf "intdenied_missing=%s\n"
    (b (MP.integration_denied deny_openai cred_store "missing"))

let () =
  let st1 =
    MP.statements_of_json
      [ policy "plugin.use" "npm:evil*" "deny"; policy "plugin.use" "*" "allow" ]
  in
  Printf.printf "plug1=%s\n"
    (b (MP.plugin_denied st1 ~target:"npm:evil-pkg" ~spec:"npm:evil-pkg@1"));
  Printf.printf "plug2=%s\n"
    (b (MP.plugin_denied st1 ~target:"npm:good" ~spec:"npm:good@1"));
  let st2 =
    MP.statements_of_json [ policy "plugin.use" "git+https://x/*" "deny" ]
  in
  Printf.printf "plug3=%s\n"
    (b (MP.plugin_denied st2 ~target:"git+https://x/repo" ~spec:"git+https://x/repo"));
  let st3 =
    MP.statements_of_json
      [ policy "plugin.use" "git:*" "allow"; policy "plugin.use" "*" "deny" ]
  in
  Printf.printf "plug4=%s\n"
    (b (MP.plugin_denied st3 ~target:"git+https://h/r" ~spec:"git+https://h/r"));
  Printf.printf "plug5=%s\n"
    (b (MP.plugin_denied st3 ~target:"/abs/path" ~spec:"/abs/path"));
  let st4 = MP.statements_of_json [ policy "plugin.use" "*" "allow" ] in
  Printf.printf "plug6=%s\n" (b (MP.plugin_denied st4 ~target:"git+x" ~spec:"git+x"));
  let st5 =
    MP.statements_of_json
      [ policy "plugin.use" "a*" "allow"; policy "plugin.use" "*" "deny" ]
  in
  Printf.printf "plug7=%s\n" (b (MP.plugin_denied st5 ~target:"abc" ~spec:"abc"));
  let st6 = MP.statements_of_json [ policy "tool.use" "*" "deny" ] in
  Printf.printf "plug8=%s\n" (b (MP.plugin_denied st6 ~target:"x" ~spec:"x"));
  let st7 =
    MP.statements_of_json [ policy "plugin.use" "spec-only" "deny" ]
  in
  Printf.printf "plug9=%s\n"
    (b (MP.plugin_denied st7 ~target:"resolved" ~spec:"spec-only"))
