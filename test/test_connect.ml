open Ocaml_opencode_lib

let cred id label =
  Auth_models.Credential_connection
    { id; label; method_name = "oauth"; status = None; identity = None }

let key_method label =
  Auth_login.Key_method { label; form = None }

let oauth id label = Auth_login.OAuth_method { id; label; form = None }

let item id name methods connections =
  Connect.integration ~id ~name ~methods ~connections ()

let () =
  (* integrationOptions: priority order, go hidden without a saved
     key, claude-agent listed under anthropic *)
  let list =
    [
      item "google" "Gemini API key" [ key_method None ] [];
      item "anthropic" "Anthropic" [ key_method None ] [];
      item "claude-agent" "Claude Agent"
        [ Auth_login.External_method { id = "claude-login"; label = "Claude Agent"; form = None } ]
        [ cred "c1" "Claude Agent" ];
      item "opencode-go" "OpenCode Go" [ key_method None ] [];
      item "opencode" "OpenCode"
        [ oauth "device" "OpenCode account"; key_method (Some "API key (service account)") ]
        [];
      item "zeta" "Zeta" [ key_method None ] [];
      item "alpha" "Alpha" [] [ Auth_models.Env_connection { name = "ALPHA_KEY"; status = None } ];
      Connect.integration ~metadata_source:"mcp" ~id:"mcp_x" ~name:"MCP X"
        ~methods:[ oauth "oauth" "Sign in" ] ~connections:[] ();
    ]
  in
  let rows = Connect.rows list in
  assert (
    List.map (fun (r : Connect.row) -> r.value) rows
    = [ "opencode"; "anthropic"; "google"; "alpha"; "zeta" ]);
  (* anthropic row offers claude-agent account: check + summary + manage *)
  let anthropic = List.nth rows 1 in
  assert (anthropic.gutter_check && anthropic.action = `Manage);
  assert (anthropic.footer = Some "Claude Agent");
  assert (anthropic.category = "Popular");
  assert (String.length anthropic.search_text > 0);
  (* env-only row disabled with Environment only *)
  let alpha = List.nth rows 3 in
  assert (alpha.disabled && alpha.description = Some "Environment only");
  assert (alpha.footer = Some "$ALPHA_KEY" && alpha.gutter_check);
  (* go appears once a key is saved *)
  let with_go =
    List.map
      (fun (i : Connect.integration) ->
        if i.id = "opencode-go" then
          { i with connections = [ cred "g1" "OpenCode Go" ] }
        else i)
      list
  in
  assert (
    List.map (fun (r : Connect.row) -> r.value) (Connect.rows with_go)
    = [ "opencode"; "opencode-go"; "anthropic"; "google"; "alpha"; "zeta" ]);
  (* MCP row only via integrationID *)
  assert (
    List.map (fun (r : Connect.row) -> r.value)
      (Connect.rows ~integration_id:"mcp_x" list)
    = [ "mcp_x" ]);
  (* connection summary *)
  assert (Connect.connection_summary [] = "");
  assert (
    Connect.connection_summary [ cred "a" "A"; cred "b" "B" ]
    = "2 connections");
  (* choices: oauth before key across members *)
  let anthropic_item = List.nth list 1 in
  let members = Connect.members anthropic_item list in
  assert (List.map (fun (m : Connect.integration) -> m.id) members
          = [ "anthropic"; "claude-agent" ]);
  let choices = Connect.choices members in
  assert (
    List.map (fun (c : Connect.choice) -> Connect.method_title c.method_)
      choices
    = [ "Claude Agent"; "API key" ]);
  (* manage accounts: active first per member, identity blocks add *)
  let accounts = Connect.accounts members in
  assert (List.length accounts = 1 && (List.hd accounts).active);
  assert (Connect.adding_account members choices);
  let identity_members =
    [
      item "x" "X" [ oauth "oauth" "Sign in" ]
        [
          Auth_models.Credential_connection
            {
              id = "i1";
              label = "me";
              method_name = "oauth";
              status = None;
              identity = Some "Acme";
            };
        ];
    ]
  in
  assert (
    not
      (Connect.adding_account identity_members
         (Connect.choices identity_members)));
  let identity_account = List.hd (Connect.accounts identity_members) in
  assert (
    Connect.confirm_delete_title ~delete_shortcut:"ctrl+d" identity_account
    = "Press ctrl+d again to sign out of Acme");
  assert (
    Connect.disconnected_toast ~integration_name:"X" ~identity:(Some "Acme")
    = "Signed out of Acme everywhere");
  assert (
    Connect.disconnected_toast ~integration_name:"X" ~identity:None
    = "Disconnected X");
  assert (Connect.rename_label "  work  " = Some "work");
  assert (Connect.rename_label "   " = None);
  assert (Connect.account_select identity_account = Connect.Already_active);
  (* status account reconnects / opens url *)
  let status_account =
    {
      identity_account with
      active = false;
      status = Some { Auth_models.message = "expired"; url = Some "https://x" };
    }
  in
  assert (
    Connect.account_select status_account
    = Connect.Open_status_url "https://x");
  (* key method *)
  assert (Connect.key_submit "" = None);
  assert (Connect.key_submit "sk-1" = Some "sk-1");
  assert (
    Connect.key_title anthropic_item (key_method None) = "Connect Anthropic");
  (* oauth code copy *)
  let attempt : Connect.attempt =
    {
      attempt_id = "a1";
      url = "https://example.com/device";
      instructions = "Enter code: R283-GOUEO";
      notice = None;
      mode = `Auto;
      paste = false;
      expires_ms = 1000;
    }
  in
  assert (Connect.oauth_code attempt.instructions = Some "R283-GOUEO");
  assert (Connect.copy_value attempt = "R283-GOUEO");
  assert (Connect.copy_action_title attempt = "copy code");
  assert (Connect.oauth_code "no code here" = None);
  assert (Connect.paste_submit "  " = `Open);
  assert (Connect.poll_step ~oauth:true Connect.Complete = Connect.Poll_connected);
  assert (
    Connect.poll_step ~oauth:true Connect.Expired
    = Connect.Poll_toast_close "Authorization expired");
  assert (
    Connect.poll_step ~oauth:false Connect.Expired
    = Connect.Poll_toast_close "Authentication expired");
  assert (
    Connect.poll_error ~now_ms:500 ~expires_ms:1000 ~not_found:true
      ~message:"x"
    = Connect.Poll_again);
  assert (
    Connect.poll_error ~now_ms:1500 ~expires_ms:1000 ~not_found:true
      ~message:"x"
    = Connect.Poll_toast_close "x");
  (* link rows *)
  assert (Connect.link_rows ~terminal_width:80 "https://a.b/c" = [ "https://a.b/c" ]);
  assert (List.length (Connect.link_rows ~terminal_width:40 (String.make 200 'x')) = 2);
  (* connected toast *)
  let updated =
    item "opencode" "OpenCode" [] [ cred "n1" "Acme Org" ]
  in
  assert (
    Connect.connected_toast ~integration_name:"OpenCode" ~before_ids:[]
      ~updated:(Some updated)
    = "Connected OpenCode as Acme Org");
  let unnamed = item "opencode" "OpenCode" [] [ cred "n1" "OpenCode" ] in
  assert (
    Connect.connected_toast ~integration_name:"OpenCode" ~before_ids:[]
      ~updated:(Some unnamed)
    = "Connected OpenCode");
  (* hasConnectedProvider *)
  assert (
    not
      (Connect.has_connected_provider ~integrations:[ anthropic_item ]
         ~provider_ids:[ "opencode" ]
         ~models:[ ("opencode", "active") ]));
  assert (
    Connect.has_connected_provider ~integrations:[]
      ~provider_ids:[ "anthropic" ]
      ~models:[ ("anthropic", "active") ]);
  assert (
    not
      (Connect.has_connected_provider ~integrations:[]
         ~provider_ids:[ "anthropic" ]
         ~models:[ ("anthropic", "deprecated") ]));
  (* console server normalize / legacy rewrite / headers *)
  assert (
    Connect.normalize_server "https://opencode.ai/console/"
    = Ok "https://opencode.ai/console");
  assert (Result.is_error (Connect.normalize_server "ftp://x"));
  assert (
    Connect.console_server [ ("server", Json.String "https://console.opencode.ai/console") ]
    = "https://opencode.ai/console/console");
  assert (Connect.console_server [] = Connect.console_default_server);
  assert (
    Connect.console_headers ~access:"tok"
      ~metadata:[ ("orgID", Json.String "org1") ]
    = [ ("authorization", "Bearer tok"); ("x-org-id", "org1") ]);
  (* device flow *)
  let url, body =
    Connect.console_device_code_request
      ~server:Connect.console_default_server
  in
  assert (url = "https://opencode.ai/console/auth/device/code");
  assert (Json.to_string body <> "");
  assert (Connect.console_instructions "ABCD-EFGH" = "Enter code: ABCD-EFGH");
  assert (
    Connect.device_poll_step (`Error "slow_down") = Connect.Device_slow_down);
  assert (
    Connect.device_next_interval_ms ~interval_ms:5000 Connect.Device_slow_down
    = 10000);
  assert (
    Connect.device_poll_step (`Error "access_denied")
    = Connect.Device_failed "Device authorization failed: access_denied");
  (* org choice *)
  assert (
    Connect.console_choose_org ~org_id:None
      [ ("o2", "Beta"); ("o1", "Alpha") ]
    = Ok (Some ("o1", "Alpha")));
  assert (Connect.console_choose_org ~org_id:None [] = Ok None);
  assert (Result.is_error (Connect.console_choose_org ~org_id:(Some "nope") []));
  (* builtin list starts with OpenCode console + google ai plan *)
  let builtins = Connect.builtin_integrations ~connections_of:(fun _ -> []) in
  assert ((List.hd builtins).id = "opencode");
  assert (List.exists (fun (i : Connect.integration) -> i.id = "google-ai-plan") builtins);
  assert (List.exists (fun (i : Connect.integration) -> i.id = "github-copilot") builtins);
  assert (List.exists (fun (i : Connect.integration) -> i.id = "gitlab") builtins);
  let builtin_rows = Connect.rows builtins in
  assert ((List.hd builtin_rows).value = "opencode");
  (* /connect dispatch opens the integration dialog *)
  let session = Session.create_new ~title:"t" () in
  let tui =
    Tui.create ~model:"m" ~provider:"p" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  let state =
    Tui_app.create ~width:120 ~height:30 ~integrations:builtins tui
  in
  let state, action = Tui_app.dispatch_slash state "connect" in
  assert (
    action = Tui_app.Connect_selected "" && Tui_app.dialog_open state);
  let state2, _ = Tui_app.dispatch_slash state "login" in
  assert (Tui_app.dialog_open state2);
  let rendered =
    Tui_app.render_lines ~color:false ~width:120 ~height:30 state
    |> String.concat "\n"
  in
  let contains needle =
    let h = String.length rendered and n = String.length needle in
    let rec go i =
      i + n <= h && (String.sub rendered i n = needle || go (i + 1))
    in
    go 0
  in
  assert (contains "Connect an integration");
  assert (contains "OpenCode");
  print_endline "test_connect ok"
