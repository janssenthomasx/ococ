(* Differential oracle for the connect crate: runs the
   real lib/connect.ml (+ real lib/auth_login.ml,
   lib/auth_models.ml, lib/json.ml, lib/provider_plugins.ml,
   lib/tui_util.ml; mirror stubs for Credential, Fuzzy,
   Models_catalog, Tui_theme, Tui_dialog, Tui). Mirrors
   connect_harness.sla line for line: same scenarios, same
   canonical prints. *)

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if n >= 32 && n < 127 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents buf

let bstr b = if b then "true" else "false"
let ostr = function None -> "-" | Some s -> esc s
let jstr j = esc (Json.to_string j)
let ojstr = function None -> "-" | Some j -> jstr j
let fstr f = Printf.sprintf "%g" f
let ofstr = function None -> "-" | Some f -> fstr f
let oistr = function None -> "-" | Some n -> string_of_int n

let out fmt = Printf.printf (fmt ^^ "\n")

let status_str = function
  | None -> "-"
  | Some (s : Auth_models.status) ->
      Printf.sprintf "st(%s,%s)" (esc s.message) (ostr s.url)

let conn_str = function
  | Auth_models.Credential_connection { id; label; method_name; status; identity } ->
      Printf.sprintf "cred(id=%s,label=%s,method=%s,status=%s,identity=%s)"
        (esc id) (esc label) (esc method_name) (status_str status)
        (ostr identity)
  | Auth_models.Env_connection { name; status } ->
      Printf.sprintf "env(name=%s,status=%s)" (esc name) (status_str status)

let when_str when_ =
  String.concat ","
    (List.map
       (fun (key, op, value) -> Printf.sprintf "%s:%s:%s" (esc key) (esc op) (jstr value))
       when_)

let pairs_str pairs =
  String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) pairs)

let field_str (f : Auth_login.form_field) =
  Printf.sprintf
    "F key=%s type=%s title=%s desc=%s req=%s hidden=%s when=[%s] fmt=%s \
     minl=%s maxl=%s pat=%s min=%s max=%s mini=%s maxi=%s opts=[%s] \
     odesc=[%s] ph=%s custom=%s def=%s url=%s"
    (esc f.key) (esc f.field_type) (ostr f.title) (ostr f.description)
    (bstr f.required) (bstr f.hidden) (when_str f.when_) (ostr f.format)
    (oistr f.min_length) (oistr f.max_length) (ostr f.pattern)
    (ofstr f.minimum) (ofstr f.maximum) (oistr f.min_items)
    (oistr f.max_items) (pairs_str f.options)
    (pairs_str f.option_descriptions) (ostr f.placeholder) (bstr f.custom)
    (ojstr f.default) (ostr f.url)

let print_form label = function
  | None -> out "%s FORM -" label
  | Some fields ->
      out "%s FORM %d" label (List.length fields);
      List.iter (fun f -> out "%s %s" label (field_str f)) fields

let print_method label = function
  | Auth_login.Key_method { label = l; form } ->
      out "%s M key label=%s" label (ostr l);
      print_form label form
  | Auth_login.OAuth_method { id; label = l; form } ->
      out "%s M oauth id=%s label=%s" label (esc id) (esc l);
      print_form label form
  | Auth_login.Command_method { id; label = l; command } ->
      out "%s M command id=%s label=%s cmd=[%s]" label (esc id) (esc l)
        (String.concat "," (List.map esc command))
  | Auth_login.External_method { id; label = l; form } ->
      out "%s M external id=%s label=%s" label (esc id) (esc l);
      print_form label form
  | Auth_login.Env_method { names } ->
      out "%s M env names=[%s]" label (String.concat "," (List.map esc names))

let print_integration label (item : Connect.integration) =
  out "%s I id=%s name=%s meta=%s exp=%s methods=%d conns=%d" label
    (esc item.id) (esc item.name) (ostr item.metadata_source)
    (status_str item.experimental_status)
    (List.length item.methods) (List.length item.connections);
  List.iter (print_method label) item.methods;
  List.iter (fun c -> out "%s C %s" label (conn_str c)) item.connections

let ids_str items =
  String.concat "," (List.map (fun (i : Connect.integration) -> esc i.id) items)

let row_str (r : Connect.row) =
  Printf.sprintf
    "R title=%s value=%s search=%s desc=%s footer=%s fw=%s cat=%s dis=%s \
     gut=%s act=%s"
    (esc r.title) (esc r.value) (esc r.search_text) (ostr r.description)
    (ostr r.footer) (bstr r.footer_warning) (esc r.category)
    (bstr r.disabled) (bstr r.gutter_check)
    (match r.action with `Manage -> "manage" | `Select_method -> "select")

let account_str (a : Connect.account) =
  Printf.sprintf "A member=%s cred=%s label=%s identity=%s status=%s active=%s"
    (esc a.member_id) (esc a.credential_id) (esc a.label) (ostr a.identity)
    (status_str a.status) (bstr a.active)

let choice_str (c : Connect.choice) =
  Printf.sprintf "CH int=%s title=%s value=%s" (esc c.integration.id)
    (esc (Connect.method_title c.method_))
    (esc (Connect.method_value c.method_))

let kind_str = function
  | Tui_dialog.Commands -> "commands"
  | Tui_dialog.Model -> "model"
  | Tui_dialog.Agent -> "agent"
  | Tui_dialog.Sessions -> "sessions"

let size_str = function
  | Tui_dialog.Medium -> "medium"
  | Tui_dialog.Large -> "large"
  | Tui_dialog.Xlarge -> "xlarge"

let item_str (it : Tui_dialog.item) =
  Printf.sprintf
    "O value=%s title=%s desc=%s sdesc=%s footer=%s sfoot=%s cat=%s \
     search=%s cur=%s dis=%s sug=%s fdang=%s fso=%s details=[%s] \
     detail=%s gutter=%s fwarn=%s bg=%s fg=%s"
    (esc it.value) (esc it.title) (ostr it.description)
    (ostr it.search_description) (ostr it.footer) (ostr it.search_footer)
    (ostr it.category) (esc it.search_text) (bstr it.current)
    (bstr it.disabled) (bstr it.suggested) (bstr it.footer_danger)
    (bstr it.footer_selected_only)
    (String.concat "," (List.map esc it.details))
    (ostr it.detail) (ostr it.gutter) (bstr it.footer_warning)
    (ostr it.row_bg) (ostr it.row_fg)

let print_dialog label (d : Tui_dialog.state) =
  out
    "%s D kind=%s title=%s ph=%s filter=%s sel=%d cur=%s flat=%s thr=%s \
     size=%s fsec=%d nav=%s soff=%d srev=%s desc=%s sit=%s rf=%s empty=%s \
     nomatch=%s eerr=%s skip=%s btns=[%s] ftext=%s hide=%s ctr=%s fit=%s \
     nd=%s ce=%s bgd=%s txd=%s fa=[%s] opts=%d"
    label (kind_str d.kind) (esc d.title) (esc d.title_placeholder)
    (esc d.filter) d.selected (ostr d.current) (bstr d.flat)
    (fstr d.filter_threshold) (size_str d.size) d.footer_secondary
    (bstr d.navigated) d.scroll_offset (bstr d.scroll_reveal)
    (ostr d.description) (bstr d.search_in_title) (bstr d.render_filter)
    (ostr d.empty_view) (ostr d.no_match_view) (bstr d.empty_error)
    (bstr d.skip_filter)
    (String.concat "," (List.map esc d.buttons))
    (ostr d.footer_text) (bstr d.hide_list) (bstr d.centered) (bstr d.fit)
    (bstr d.new_designs) (bstr d.color_enabled)
    (esc d.theme.Tui_theme.background_action_destructive.focused)
    (esc d.theme.Tui_theme.text_action_destructive.focused)
    (pairs_str d.footer_actions)
    (List.length d.options);
  List.iter (fun it -> out "%s %s" label (item_str it)) d.options;
  out "%s V [%s]" label
    (String.concat ","
       (List.map (fun (it : Tui_dialog.item) -> esc it.value)
          (Tui_dialog.visible_options d)))

(* ---- builders ---- *)

let cred ?(method_name = "key") ?status ?identity id label =
  Auth_models.Credential_connection { id; label; method_name; status; identity }

let envc ?status name = Auth_models.Env_connection { name; status }

let st ?url message : Auth_models.status = { message; url }

let integ ?meta ?exp id name methods conns =
  Connect.integration ?metadata_source:meta ?experimental_status:exp ~id ~name
    ~methods ~connections:conns ()

let keym ?label ?form () = Auth_login.Key_method { label; form }
let oauthm ?form id label = Auth_login.OAuth_method { id; label; form }
let cmdm id label command = Auth_login.Command_method { id; label; command }
let extm ?form id label = Auth_login.External_method { id; label; form }
let envm names = Auth_login.Env_method { names }

let field = Auth_login.form_field

let explicit_theme : Tui_theme.t =
  {
    Tui_theme.background_action_destructive = { Tui_theme.focused = "#112233" };
    text_action_destructive = { Tui_theme.focused = "#445566" };
  }

(* ---- S01 constants ---- *)

let () =
  out "== S01 constants";
  out "dialog_title=%s" (esc Connect.dialog_title);
  out "empty_text=%s" (esc Connect.empty_text);
  out "no_match_text=%s" (esc Connect.no_match_text);
  out "sign_in_required=%s" (esc Connect.sign_in_required);
  out "environment_only=%s" (esc Connect.environment_only);
  out "add_account_title=%s" (esc Connect.add_account_title);
  out "connected_accounts_category=%s" (esc Connect.connected_accounts_category);
  out "rename_title=%s" (esc Connect.rename_title);
  out "rename_placeholder=%s" (esc Connect.rename_placeholder);
  out "rename_key=%s" (esc Connect.rename_key);
  out "delete_key=%s" (esc Connect.delete_key);
  out "copy_key=%s" (esc Connect.copy_key);
  out "rename_action_title=%s" (esc Connect.rename_action_title);
  out "delete_action_title_new=%s" (esc (Connect.delete_action_title ~new_designs:true));
  out "delete_action_title_old=%s" (esc (Connect.delete_action_title ~new_designs:false));
  out "key_placeholder=%s" (esc Connect.key_placeholder);
  out "starting_authorization=%s" (esc Connect.starting_authorization);
  out "waiting_authorization=%s" (esc Connect.waiting_authorization);
  out "authorization_expired=%s" (esc Connect.authorization_expired);
  out "authentication_expired=%s" (esc Connect.authentication_expired);
  out "starting_command=%s" (esc Connect.starting_command);
  out "waiting_command=%s" (esc Connect.waiting_command);
  out "connecting_external=%s" (esc Connect.connecting_external);
  out "copied_to_clipboard=%s" (esc Connect.copied_to_clipboard);
  out "could_not_open_browser=%s" (esc Connect.could_not_open_browser);
  out "poll_interval_ms=%d" Connect.poll_interval_ms;
  out "copy_shortcut=%s" (esc Connect.copy_shortcut);
  out "code_placeholder=%s" (esc Connect.code_placeholder);
  out "paste_placeholder=%s" (esc Connect.paste_placeholder);
  out "paste_waiting_text=%s" (esc Connect.paste_waiting_text);
  out "skip_title=%s" (esc Connect.skip_title);
  out "type_your_own_title=%s" (esc Connect.type_your_own_title);
  out "continue_title=%s" (esc Connect.continue_title);
  out "open_link_title_opened=%s" (esc (Connect.open_link_title ~opened:true));
  out "open_link_title_fresh=%s" (esc (Connect.open_link_title ~opened:false));
  out "i_finished_title=%s" (esc Connect.i_finished_title);
  out "opening_link=%s" (esc Connect.opening_link);
  out "connected_sync=[%s]" (String.concat "," (List.map esc Connect.connected_sync));
  out "console_default_server=%s" (esc Connect.console_default_server);
  out "console_client_id=%s" (esc Connect.console_client_id);
  out "console_method_id=%s" (esc Connect.console_method_id);
  out "console_method_label=%s" (esc Connect.console_method_label);
  out "console_key_label=%s" (esc Connect.console_key_label);
  out "console_integration_id=%s" (esc Connect.console_integration_id);
  out "console_integration_name=%s" (esc Connect.console_integration_name);
  out "console_env=[%s]" (String.concat "," (List.map esc Connect.console_env));
  out "console_config_path=%s" (esc Connect.console_config_path);
  out "console_poll_interval_ms=%d" Connect.console_poll_interval_ms;
  out "console_poll_jitter_ms=%d" Connect.console_poll_jitter_ms;
  out "console_revoke_timeout_ms=%d" Connect.console_revoke_timeout_ms;
  out "console_signed_out_message=%s" (esc Connect.console_signed_out_message);
  out "console_sso_none=%s" (esc (Connect.console_sso_message None));
  out "console_sso_some=%s" (esc (Connect.console_sso_message (Some "Acme")));
  out "console_lists_header=%s" (esc Connect.console_lists_header);
  out "console_config_url=%s" (esc (Connect.console_config_url ~server:"https://srv"));
  out "console_user_url=%s" (esc (Connect.console_user_url ~server:"https://srv"));
  out "console_orgs_url=%s" (esc (Connect.console_orgs_url ~server:"https://srv"));
  out "google_ai_plan_id=%s" (esc Connect.google_ai_plan_id);
  out "google_ai_plan_name=%s" (esc Connect.google_ai_plan_name);
  out "google_ai_plan_method_id=%s" (esc Connect.google_ai_plan_method_id);
  out "google_ai_plan_label=%s" (esc Connect.google_ai_plan_label);
  out "google_integration_name=%s" (esc Connect.google_integration_name);
  out "google_key_label=%s" (esc Connect.google_key_label);
  out "chatgpt_method_id=%s" (esc Connect.chatgpt_method_id);
  out "chatgpt_label=%s" (esc Connect.chatgpt_label);
  out "claude_agent_name=%s" (esc Connect.claude_agent_name);
  out "claude_agent_method_id=%s" (esc Connect.claude_agent_method_id);
  out "claude_agent_label=%s" (esc Connect.claude_agent_label);
  out "dialog_width_medium=%d" (Tui_dialog.dialog_width Tui_dialog.Medium);
  out "dialog_width_large=%d" (Tui_dialog.dialog_width Tui_dialog.Large);
  out "dialog_width_xlarge=%d" (Tui_dialog.dialog_width Tui_dialog.Xlarge);
  out "dialog_inset=%d" Tui_dialog.dialog_inset

(* ---- S02 options ---- *)

let () =
  out "== S02 options";
  let l1 =
    [
      integ "zeta" "Zeta" [ keym () ] [];
      integ "google" "Google" [ keym () ] [];
      integ "alpha" "Alpha" [ keym () ] [];
      integ "opencode" "OpenCode" [ oauthm "device" "OpenCode account" ] [];
      integ "anthropic" "Anthropic" [ keym () ] [];
      integ "claude-agent" "Claude Agent" [ extm "claude-login" "Claude Agent" ] [];
      integ "opencode-go" "OpenCode Go" [ keym () ] [];
      integ "beta" "alpha" [ keym () ] [];
      integ "aaa" "Alpha" [ keym () ] [];
      integ "google-ai-plan" "Google AI Ultra plan" [ oauthm "google" "Sign in" ] [];
      integ "openai" "OpenAI" [ keym () ] [];
      integ "github-copilot" "Copilot" [ oauthm "device" "Login" ] [];
    ]
  in
  out "options_l1=[%s]" (ids_str (Connect.options l1));
  let l2 =
    [
      integ "claude-agent" "Claude Agent" [ extm "claude-login" "Claude Agent" ] [];
      integ "opencode-go" "OpenCode Go" [ keym () ] [ cred "g1" "go-key" ];
      integ "opencode-go2" "Go Two" [ keym () ] [ envc "GO_KEY" ];
    ]
  in
  out "options_l2=[%s]" (ids_str (Connect.options l2));
  out "options_empty=[%s]" (ids_str (Connect.options []));
  let l3 =
    [
      integ "x1" "b" [ keym () ] [];
      integ "x2" "A" [ keym () ] [];
      integ "x3" "a" [ keym () ] [];
      integ "x0" "a" [ keym () ] [];
    ]
  in
  out "options_l3=[%s]" (ids_str (Connect.options l3))

(* ---- S03 visible ---- *)

let () =
  out "== S03 visible";
  let list =
    [
      integ "normal" "Normal" [ keym () ] [];
      integ ~meta:"mcp" "mcp-one" "MCP One" [ keym () ] [];
      integ ~meta:"catalog" "cat" "Cat" [ keym () ] [];
      integ "opencode" "OpenCode" [ oauthm "device" "OpenCode account" ] [];
    ]
  in
  out "visible_none=[%s]" (ids_str (Connect.visible list));
  out "visible_mcp=[%s]" (ids_str (Connect.visible ~integration_id:"mcp-one" list));
  out "visible_missing=[%s]" (ids_str (Connect.visible ~integration_id:"nope" list));
  out "visible_normal=[%s]" (ids_str (Connect.visible ~integration_id:"normal" list))

(* ---- S04 members/choices/connect_methods ---- *)

let () =
  out "== S04 members choices";
  let anthropic =
    integ "anthropic" "Anthropic"
      [ envm [ "ANTHROPIC_API_KEY" ]; keym ~label:"Anthropic key" (); oauthm "browser" "Browser" ]
      []
  in
  let claude =
    integ "claude-agent" "Claude Agent"
      [ extm "claude-login" "Claude Agent"; keym () ]
      []
  in
  let list = [ anthropic; claude ] in
  out "members_anthropic=[%s]" (ids_str (Connect.members anthropic list));
  out "members_claude=[%s]" (ids_str (Connect.members claude list));
  List.iter
    (fun c -> out "choice %s" (choice_str c))
    (Connect.choices (Connect.members anthropic list));
  let solo =
    integ "solo" "Solo"
      [
        keym ~label:"K1" ();
        envm [ "S1" ];
        oauthm "browser" "B";
        keym ~label:"K2" ();
        cmdm "cmd" "Cmd" [ "run"; "x" ];
        envm [ "S2" ];
      ]
      []
  in
  out "connect_methods_solo:";
  List.iter (print_method "solo") (Connect.connect_methods solo);
  out "choices_solo:";
  List.iter
    (fun c -> out "choice %s" (choice_str c))
    (Connect.choices [ solo ])

(* ---- S05 summaries ---- *)

let () =
  out "== S05 summaries";
  let cases =
    [
      ("empty", []);
      ("one_cred", [ cred "c1" "work" ]);
      ("one_env", [ envc "FOO" ]);
      ("two_cred", [ cred "c1" "a"; cred "c2" "b" ]);
      ("env_cred", [ envc "FOO"; cred "c1" "a" ]);
      ("cred_env_cred", [ cred "c1" "a"; envc "FOO"; cred "c2" "b" ]);
      ("three_env", [ envc "A"; envc "B"; envc "C" ]);
    ]
  in
  List.iter
    (fun (name, conns) ->
      out "summary_%s=%s" name (esc (Connect.connection_summary conns));
      let item = integ "x" "X" [] conns in
      out "credconns_%s=[%s]" name
        (String.concat ","
           (List.map conn_str (Connect.credential_connections item))))
    cases

(* ---- S06 rows ---- *)

let row_list =
  [
    integ "envonly" "Env Only" [ envm [ "FOO" ] ] [ envc "FOO" ];
    integ "connected" "Connected" [ keym () ] [ cred "c1" "work" ];
    integ "needsauth" "Needs Auth" [ oauthm "browser" "Browser" ]
      [ cred ~status:(st ~url:"https://auth.example" "expired") "c1" "main" ];
    integ ~exp:(st "sign in") "expstatus" "Exp Status" [ keym () ] [];
    integ "envstatus" "Env Status" [ envm [ "BAR" ]; keym () ]
      [ envc ~status:(st "env expired") "BAR" ];
    integ "multiconn" "Multi" [ keym () ] [ cred "c1" "a"; cred "c2" "b" ];
    integ "anthropic" "Anthropic" [ keym () ] [ cred "a1" "ant" ];
    integ "claude-agent" "Claude Agent" [ extm "claude-login" "Claude Agent" ]
      [ cred ~status:(st "claude expired") "k1" "claude" ];
    integ ~exp:(st "exp two") "expfirst" "Exp First" [ keym () ] [];
    integ "firstconn" "First Conn" [ keym () ]
      [ cred "f1" "one"; cred ~status:(st "second") "f2" "two" ];
    integ "opencode" "OpenCode" [ oauthm "device" "OpenCode account" ] [];
    integ "envonly2" "Env Only Two" [ envm [ "Z" ] ] [];
  ]

let () =
  out "== S06 rows";
  List.iter (fun r -> out "row %s" (row_str r)) (Connect.rows row_list);
  out "rows_anthropic:";
  List.iter
    (fun r -> out "row %s" (row_str r))
    (Connect.rows ~integration_id:"anthropic" row_list)

(* ---- S07 dialog ---- *)

let () =
  out "== S07 dialog";
  print_dialog "dlg" (Connect.dialog row_list);
  print_dialog "dlg_anthropic" (Connect.dialog ~integration_id:"anthropic" row_list);
  print_dialog "dlg_empty" (Connect.dialog []);
  print_dialog "dlg_themed"
    (Connect.dialog ~theme:explicit_theme ~color_enabled:false row_list)

(* ---- S08 auto_connect_action ---- *)

let () =
  out "== S08 auto";
  let action_str = function `Manage -> "manage" | `Select_method -> "select" in
  let anthropic = integ "anthropic" "Anthropic" [ keym () ] [] in
  let claude_cred =
    integ "claude-agent" "Claude Agent" [ extm "claude-login" "Claude Agent" ]
      [ cred "k1" "claude" ]
  in
  let claude_none =
    integ "claude-agent" "Claude Agent" [ extm "claude-login" "Claude Agent" ] []
  in
  out "auto_member_cred=%s"
    (action_str (Connect.auto_connect_action [ anthropic; claude_cred ] anthropic));
  out "auto_none=%s"
    (action_str (Connect.auto_connect_action [ anthropic; claude_none ] anthropic));
  let env_only = integ "e" "E" [ envm [ "X" ] ] [ envc "X" ] in
  out "auto_env=%s" (action_str (Connect.auto_connect_action [ env_only ] env_only))

(* ---- S09 accounts ---- *)

let accounts_members =
  [
    integ "anthropic" "Anthropic" [ keym () ]
      [
        cred "a1" "zeta";
        envc "ANTHROPIC_API_KEY";
        cred ~identity:"idp" "a2" "alpha";
        cred "a3" "alpha";
      ];
    integ "claude-agent" "Claude Agent" [ extm "claude-login" "Claude Agent" ]
      [ cred "c1" "mid" ];
  ]

let () =
  out "== S09 accounts";
  List.iter
    (fun a -> out "account %s" (account_str a))
    (Connect.accounts accounts_members);
  List.iter
    (fun a -> out "sorted %s" (account_str a))
    (Connect.sorted_accounts accounts_members);
  let some_choices =
    Connect.choices [ integ "x" "X" [ keym () ] [] ]
  in
  out "adding_identity=%s"
    (bstr (Connect.adding_account accounts_members some_choices));
  let plain_members =
    [ integ "anthropic" "Anthropic" [ keym () ] [ cred "a1" "one" ] ]
  in
  out "adding_plain=%s" (bstr (Connect.adding_account plain_members some_choices));
  out "adding_nochoices=%s" (bstr (Connect.adding_account plain_members []));
  let acct identity : Connect.account =
    {
      member_id = "anthropic";
      credential_id = "a1";
      label = "one";
      identity;
      status = None;
      active = true;
    }
  in
  out "confirm_identity=%s"
    (esc (Connect.confirm_delete_title ~delete_shortcut:"ctrl+d" (acct (Some "idp"))));
  out "confirm_plain=%s"
    (esc (Connect.confirm_delete_title ~delete_shortcut:"ctrl+d" (acct None)));
  let select_str = function
    | Connect.Open_status_url url -> "url:" ^ esc url
    | Connect.Reconnect id -> "reconnect:" ^ esc id
    | Connect.Activate id -> "activate:" ^ esc id
    | Connect.Already_active -> "already"
  in
  let acct2 status active : Connect.account =
    {
      member_id = "anthropic";
      credential_id = "a9";
      label = "x";
      identity = None;
      status;
      active;
    }
  in
  out "select_url=%s"
    (select_str (Connect.account_select (acct2 (Some (st ~url:"https://u" "m")) false)));
  out "select_status=%s"
    (select_str (Connect.account_select (acct2 (Some (st "m")) true)));
  out "select_active=%s" (select_str (Connect.account_select (acct2 None true)));
  out "select_inactive=%s" (select_str (Connect.account_select (acct2 None false)));
  out "rename_hidden_add_none=%s" (bstr (Connect.rename_hidden ~selected:"add" ~identity:None));
  out "rename_hidden_add_some=%s" (bstr (Connect.rename_hidden ~selected:"add" ~identity:(Some "i")));
  out "rename_hidden_x_some=%s" (bstr (Connect.rename_hidden ~selected:"x" ~identity:(Some "i")));
  out "rename_hidden_x_none=%s" (bstr (Connect.rename_hidden ~selected:"x" ~identity:None));
  out "delete_hidden_add=%s" (bstr (Connect.delete_hidden ~selected:"add"));
  out "delete_hidden_x=%s" (bstr (Connect.delete_hidden ~selected:"x"));
  let rename_cases =
    [ "  hello  "; ""; "   "; "\t\n x \r"; "\012x\012"; "\011x"; "a b"; "x" ]
  in
  List.iteri
    (fun i v -> out "rename_%d=%s" i (ostr (Connect.rename_label v)))
    rename_cases;
  out "toast_identity=%s"
    (esc (Connect.disconnected_toast ~integration_name:"Anthropic" ~identity:(Some "idp")));
  out "toast_plain=%s"
    (esc (Connect.disconnected_toast ~integration_name:"Anthropic" ~identity:None))

(* ---- S10 accounts_dialog ---- *)

let () =
  out "== S10 accounts_dialog";
  let members =
    [
      integ "anthropic" "Anthropic" [ keym (); oauthm "browser" "Browser" ]
        [ cred "a2" "alpha"; cred "a1" "zeta" ];
    ]
  in
  let choices = Connect.choices members in
  print_dialog "ad_default"
    (Connect.accounts_dialog ~new_designs:true members choices);
  print_dialog "ad_deleting_themed"
    (Connect.accounts_dialog ~theme:explicit_theme ~new_designs:true
       ~deleting:"a1" members choices);
  print_dialog "ad_deleting_plain"
    (Connect.accounts_dialog ~new_designs:true ~deleting:"a1" members choices);
  print_dialog "ad_selected_a2"
    (Connect.accounts_dialog ~new_designs:true ~selected:"a2" members choices);
  print_dialog "ad_selected_a2_legacy"
    (Connect.accounts_dialog ~new_designs:false ~selected:"a2" members choices);
  print_dialog "ad_selected_missing"
    (Connect.accounts_dialog ~new_designs:true ~selected:"missing" members choices);
  let id_members =
    [
      integ "anthropic" "Anthropic" [ keym () ]
        [ cred ~identity:"idp" "a2" "alpha"; cred "a1" "zeta" ];
    ]
  in
  let id_choices = Connect.choices id_members in
  print_dialog "ad_identity"
    (Connect.accounts_dialog ~new_designs:true id_members id_choices);
  print_dialog "ad_identity_selected"
    (Connect.accounts_dialog ~new_designs:true ~selected:"a2" id_members id_choices);
  let empty_members = [ integ "anthropic" "Anthropic" [ envm [ "X" ] ] [] ] in
  print_dialog "ad_empty"
    (Connect.accounts_dialog ~new_designs:true empty_members [])

(* ---- S11 methods ---- *)

let () =
  out "== S11 methods";
  let methods =
    [
      ("key_none", keym ());
      ("key_label", keym ~label:"Lbl" ());
      ("oauth", oauthm "browser" "Browser");
      ("command", cmdm "cmd" "Cmd" [ "run" ]);
      ("external", extm "ext" "Ext");
      ("env", envm [ "X" ]);
    ]
  in
  List.iter
    (fun (name, m) ->
      out "title_%s=%s" name (esc (Connect.method_title m));
      out "value_%s=%s" name (esc (Connect.method_value m)))
    methods;
  let open_str = function
    | Connect.Open_key c -> "key:" ^ esc c.integration.id
    | Connect.Open_oauth c -> "oauth:" ^ esc c.integration.id
    | Connect.Open_command c -> "command:" ^ esc c.integration.id
    | Connect.Open_external c -> "external:" ^ esc c.integration.id
  in
  List.iter
    (fun (name, m) ->
      let c : Connect.choice =
        { integration = integ "ix" "IX" [] []; method_ = m }
      in
      out "open_%s=%s" name (open_str (Connect.open_action c)))
    methods;
  let x = integ "x" "XName" [] [] in
  out "key_title_label=%s" (esc (Connect.key_title x (keym ~label:"My Label" ())));
  out "key_title_none=%s" (esc (Connect.key_title x (keym ())));
  out "key_title_oauth=%s" (esc (Connect.key_title x (oauthm "b" "B")));
  out "select_method_title=%s" (esc (Connect.select_method_title "XName"));
  let two =
    [
      integ "one" "One" [ oauthm "browser" "B1"; keym () ] [];
      integ "two" "Two" [ extm "e1" "E1" ] [];
    ]
  in
  let choices = Connect.choices two in
  print_dialog "md_new" (Connect.method_dialog ~new_designs:true (List.hd two) choices);
  print_dialog "md_legacy"
    (Connect.method_dialog ~new_designs:false (List.hd two) choices);
  out "key_submit_empty=%s" (ostr (Connect.key_submit ""));
  out "key_submit_x=%s" (ostr (Connect.key_submit "secret"));
  out "code_submit_empty=%s" (ostr (Connect.code_submit ""));
  out "code_submit_x=%s" (ostr (Connect.code_submit "123456"))

(* ---- S12 attempts ---- *)

let () =
  out "== S12 attempts";
  let poll_str = function
    | Connect.Poll_again -> "again"
    | Connect.Poll_connected -> "connected"
    | Connect.Poll_toast_close m -> "toast:" ^ esc m
  in
  out "poll_pending_none=%s" (poll_str (Connect.poll_step ~oauth:true (Connect.Pending None)));
  out "poll_pending_msg=%s" (poll_str (Connect.poll_step ~oauth:false (Connect.Pending (Some "working"))));
  out "poll_complete=%s" (poll_str (Connect.poll_step ~oauth:true Connect.Complete));
  out "poll_failed=%s" (poll_str (Connect.poll_step ~oauth:true (Connect.Failed "boom")));
  out "poll_expired_oauth=%s" (poll_str (Connect.poll_step ~oauth:true Connect.Expired));
  out "poll_expired_other=%s" (poll_str (Connect.poll_step ~oauth:false Connect.Expired));
  out "poll_err_again=%s"
    (poll_str (Connect.poll_error ~now_ms:100 ~expires_ms:200 ~not_found:true ~message:"nf"));
  out "poll_err_at=%s"
    (poll_str (Connect.poll_error ~now_ms:200 ~expires_ms:200 ~not_found:true ~message:"nf"));
  out "poll_err_after=%s"
    (poll_str (Connect.poll_error ~now_ms:300 ~expires_ms:200 ~not_found:true ~message:"nf"));
  out "poll_err_found=%s"
    (poll_str (Connect.poll_error ~now_ms:100 ~expires_ms:200 ~not_found:false ~message:"err"));
  let code_cases =
    [
      "Enter code: R283-GOUEO now";
      "code ABCD-EFGH";
      "ABCD-EFGHIJ";
      "abcd-efgh";
      "ABC-EFGH";
      "XABCD-EFGH";
      "ABCD-EFG";
      "zz ABCD-EFGH";
      "AB1D-2FGH";
      "ABCD_EFGH";
      "ABCD-EFGH-IJKL";
      "";
      "A";
      "1234-56789";
    ]
  in
  List.iteri
    (fun i s -> out "oauth_code_%d=%s" i (ostr (Connect.oauth_code s)))
    code_cases;
  let attempt instructions : Connect.attempt =
    {
      attempt_id = "t1";
      url = "https://example.com/auth";
      instructions;
      notice = None;
      mode = `Auto;
      paste = false;
      expires_ms = 1000;
    }
  in
  out "copy_value_code=%s" (esc (Connect.copy_value (attempt "code AB12-CD34")));
  out "copy_value_url=%s" (esc (Connect.copy_value (attempt "open the link")));
  out "copy_title_code=%s" (esc (Connect.copy_action_title (attempt "AB12-CD34")));
  out "copy_title_url=%s" (esc (Connect.copy_action_title (attempt "none")));
  out "open_key_new=%s" (esc (Connect.open_key ~new_designs:true));
  out "open_key_old=%s" (esc (Connect.open_key ~new_designs:false));
  let paste_str = function
    | `Open -> "open"
    | `Complete v -> "complete:" ^ esc v
  in
  out "paste_empty=%s" (paste_str (Connect.paste_submit ""));
  out "paste_ws=%s" (paste_str (Connect.paste_submit "  \t "));
  out "paste_url=%s" (paste_str (Connect.paste_submit " https://x "));
  out "paste_x=%s" (paste_str (Connect.paste_submit "x"));
  let link_cases =
    [
      (80, "https://example.com/auth");
      (80, String.make 54 'a');
      (80, String.make 55 'a');
      (80, "https://example.com/some/path?query=1&other=2&more=3&extra=4");
      (80, "/" ^ String.make 60 'a');
      (20, "https://example.com/some/path?query=1");
      (5, "https://example.com/auth");
      (2, "https://example.com/auth");
      (80, "https://example.com/" ^ String.concat "" (List.init 30 (fun _ -> "\228\184\173")));
      (80, "https://example.com/" ^ String.concat "" (List.init 30 (fun _ -> "e\204\129")));
      (80, "https://example.com/\240\159\145\168\226\128\141\240\159\145\169\226\128\141\240\159\145\167" ^ String.make 40 'x');
      (80, "https://example.com/\240\159\135\186\240\159\135\184" ^ String.make 40 'y');
      (80, "https://example.com/\027[31m" ^ String.make 50 'z');
      (80, "https://example.com/\027[31mred\027[0m" ^ String.make 50 'w');
      (10, "https://example.com/" ^ String.concat "" (List.init 10 (fun _ -> "\228\184\173")));
    ]
  in
  List.iteri
    (fun i (tw, url) ->
      out "link_%d=[%s]" i
        (String.concat "|" (List.map esc (Connect.link_rows ~terminal_width:tw url))))
    link_cases

(* ---- S13 form_plan ---- *)

let () =
  out "== S13 form_plan";
  let f1 = field ~key:"f1" "string" in
  let f2 = field ~hidden:true ~key:"f2" "string" in
  let f3 = field ~hidden:true ~key:"f3" "external" in
  let f4 = field ~when_:[ ("mode", "eq", Json.String "a") ] ~key:"f4" "string" in
  let f5 = field ~when_:[ ("mode", "neq", Json.String "a") ] ~key:"f5" "string" in
  let f6a = field ~when_:[ ("tags", "eq", Json.String "3") ] ~key:"f6a" "string" in
  let f6b = field ~when_:[ ("tags", "eq", Json.String "true") ] ~key:"f6b" "string" in
  let f6c = field ~when_:[ ("tags", "eq", Json.Number "3") ] ~key:"f6c" "string" in
  let f6d = field ~when_:[ ("tags", "eq", Json.Bool true) ] ~key:"f6d" "string" in
  let f6e = field ~when_:[ ("tags", "eq", Json.String "y") ] ~key:"f6e" "string" in
  let f7 = field ~when_:[ ("mode", "eq", Json.String "zzz") ] ~key:"f7" "external" in
  let f8 =
    field
      ~when_:[ ("mode", "eq", Json.String "a"); ("level", "eq", Json.Number "2") ]
      ~key:"f8" "string"
  in
  let f9 =
    field
      ~when_:
        [
          ( "cfg",
            "eq",
            Json.Object [ ("b", Json.Number "2"); ("a", Json.Number "1") ] );
        ]
      ~key:"f9" "string"
  in
  let f10 = field ~when_:[ ("n", "eq", Json.Number "1") ] ~key:"f10" "string" in
  let f11 = field ~when_:[ ("n", "eq", Json.Number "nan") ] ~key:"f11" "string" in
  let f12 = field ~when_:[ ("n", "neq", Json.Number "nan") ] ~key:"f12" "string" in
  let fields = [ f1; f2; f3; f4; f5; f6a; f6b; f6c; f6d; f6e; f7; f8; f9; f10; f11; f12 ] in
  let answer =
    [
      ("mode", Json.String "a");
      ("level", Json.Number "2");
      ("tags", Json.Array [ Json.String "x"; Json.String "3"; Json.Bool true ]);
      ("cfg", Json.Object [ ("a", Json.Number "1"); ("b", Json.Number "2") ]);
      ("n", Json.Number "1.0");
    ]
  in
  let plan_str plan =
    String.concat ","
      (List.map
         (function
           | `Default (f : Auth_login.form_field) -> "def:" ^ esc f.key
           | `Ask (f : Auth_login.form_field) -> "ask:" ^ esc f.key)
         plan)
  in
  out "plan_full=[%s]" (plan_str (Connect.form_plan fields answer));
  out "plan_empty=[%s]" (plan_str (Connect.form_plan fields []));
  out "plan_mode_b=[%s]"
    (plan_str (Connect.form_plan fields [ ("mode", Json.String "b") ]));
  let nan_answer = [ ("n", Json.Number "nan") ] in
  out "plan_nan=[%s]" (plan_str (Connect.form_plan [ f11; f12 ] nan_answer))

(* ---- S14 boolean_options ---- *)

let () =
  out "== S14 boolean_options";
  let bopts_str d =
    String.concat ","
      (List.map
         (fun (label, v) -> esc label ^ "=" ^ bstr v)
         (Connect.boolean_options ~default:d))
  in
  out "bopts_none=[%s]" (bopts_str None);
  out "bopts_true=[%s]" (bopts_str (Some (Json.Bool true)));
  out "bopts_false=[%s]" (bopts_str (Some (Json.Bool false)));
  out "bopts_string=[%s]" (bopts_str (Some (Json.String "x")))

(* ---- S15 form_validate_value ---- *)

let () =
  out "== S15 validate";
  let v label f value =
    out "val_%s=%s" label (ostr (Connect.form_validate_value f value))
  in
  let req_string = field ~required:true ~key:"k" "string" in
  let opt_string = field ~key:"k" "string" in
  v "req_none" req_string None;
  v "opt_none" opt_string None;
  v "req_empty" req_string (Some (Json.String ""));
  let req_multi = field ~required:true ~key:"k" "multiselect" in
  v "req_multi_empty" req_multi (Some (Json.Array []));
  let req_number = field ~required:true ~key:"k" "number" in
  v "req_number_empty" req_number (Some (Json.String ""));
  v "opt_empty" opt_string (Some (Json.String ""));
  let minl = field ~min_length:3 ~key:"k" "string" in
  v "minl_short" minl (Some (Json.String "ab"));
  v "minl_ok" minl (Some (Json.String "abc"));
  let maxl = field ~max_length:2 ~key:"k" "string" in
  v "maxl_long" maxl (Some (Json.String "abc"));
  v "maxl_ok" maxl (Some (Json.String "ab"));
  let minmax = field ~min_length:5 ~max_length:2 ~key:"k" "string" in
  v "minmax_both" minmax (Some (Json.String "abc"));
  let pat = field ~pattern:"^[a-z]+$" ~key:"k" "string" in
  v "pat_ok" pat (Some (Json.String "abc"));
  v "pat_bad" pat (Some (Json.String "ab1"));
  let pat_inv = field ~pattern:"(" ~key:"k" "string" in
  v "pat_invalid" pat_inv (Some (Json.String "x"));
  let pat_q = field ~pattern:"a{2,1}" ~key:"k" "string" in
  v "pat_quant" pat_q (Some (Json.String "aa"));
  let pat_empty = field ~pattern:"" ~key:"k" "string" in
  v "pat_empty" pat_empty (Some (Json.String "x"));
  let pat_d = field ~pattern:"\\d{2,3}" ~key:"k" "string" in
  v "pat_d_ok" pat_d (Some (Json.String "a12b"));
  v "pat_d_bad" pat_d (Some (Json.String "a1b"));
  let pat_nc = field ~pattern:"[^0-9]" ~key:"k" "string" in
  v "pat_nc_bad" pat_nc (Some (Json.String "5"));
  v "pat_nc_ok" pat_nc (Some (Json.String "a"));
  let pat_g = field ~pattern:"(ab|cd)+$" ~key:"k" "string" in
  v "pat_g_ok" pat_g (Some (Json.String "xabcd"));
  v "pat_g_bad" pat_g (Some (Json.String "xabce"));
  let pat_url = field ~pattern:"^https?://\\S+$" ~key:"k" "string" in
  v "pat_url_ok" pat_url (Some (Json.String "https://x"));
  v "pat_url_space" pat_url (Some (Json.String "http://a b"));
  v "pat_url_ftp" pat_url (Some (Json.String "ftp://x"));
  let pat_cd = field ~pattern:"[\\d]" ~key:"k" "string" in
  v "pat_cd_d" pat_cd (Some (Json.String "d"));
  v "pat_cd_5" pat_cd (Some (Json.String "5"));
  let pat_dot = field ~pattern:"a.c" ~key:"k" "string" in
  v "pat_dot_nl" pat_dot (Some (Json.String "a\nc"));
  v "pat_dot_ok" pat_dot (Some (Json.String "abc"));
  let pat_z = field ~pattern:"a{0}" ~key:"k" "string" in
  v "pat_zero" pat_z (Some (Json.String "b"));
  let pat_end = field ~pattern:"x$" ~key:"k" "string" in
  v "pat_end_nl" pat_end (Some (Json.String "x\n"));
  v "pat_end_ok" pat_end (Some (Json.String "x"));
  let pat_qx = field ~pattern:"(?x)a" ~key:"k" "string" in
  v "pat_qx" pat_qx (Some (Json.String "a"));
  let pat_bc = field ~pattern:"[a-" ~key:"k" "string" in
  v "pat_bracket" pat_bc (Some (Json.String "a"));
  let pat_bs = field ~pattern:"\\" ~key:"k" "string" in
  v "pat_backslash" pat_bs (Some (Json.String "a"));
  let pat_ss = field ~pattern:"a**" ~key:"k" "string" in
  v "pat_starstar_ok" pat_ss (Some (Json.String "a*"));
  v "pat_starstar_bad" pat_ss (Some (Json.String "aa"));
  let email = field ~format:"email" ~key:"k" "string" in
  v "email_ok" email (Some (Json.String "a@b.co"));
  v "email_nodot" email (Some (Json.String "a@b"));
  v "email_space" email (Some (Json.String "a b@c.d"));
  v "email_twoat" email (Some (Json.String "a@@b.c"));
  v "email_nolocal" email (Some (Json.String "@b.c"));
  v "email_dotdom" email (Some (Json.String "a@.c"));
  let uri = field ~format:"uri" ~key:"k" "string" in
  v "uri_ok" uri (Some (Json.String "https://x"));
  v "uri_bare" uri (Some (Json.String "x"));
  v "uri_short" uri (Some (Json.String "a:b"));
  v "uri_noscheme" uri (Some (Json.String ":b"));
  v "uri_norest" uri (Some (Json.String "a:"));
  v "uri_space" uri (Some (Json.String "a b:c"));
  v "uri_digit" uri (Some (Json.String "1a:b"));
  v "uri_chars" uri (Some (Json.String "a+b-c.d:e"));
  let date = field ~format:"date" ~key:"k" "string" in
  v "date_leap" date (Some (Json.String "2024-02-29"));
  v "date_noleap" date (Some (Json.String "2023-02-29"));
  v "date_month" date (Some (Json.String "2024-13-01"));
  v "date_short" date (Some (Json.String "2024-1-1"));
  v "date_year0" date (Some (Json.String "0000-02-29"));
  v "date_day0" date (Some (Json.String "2024-01-00"));
  let dt = field ~format:"date-time" ~key:"k" "string" in
  v "dt_date" dt (Some (Json.String "2024-01-01"));
  v "dt_t" dt (Some (Json.String "2024-01-01T10:00"));
  v "dt_space" dt (Some (Json.String "2024-01-01 10:00"));
  v "dt_x" dt (Some (Json.String "2024-01-01X"));
  v "dt_bad" dt (Some (Json.String "2024-02-30T"));
  let opts = field ~options:[ ("a", "A"); ("b", "B") ] ~key:"k" "string" in
  v "opts_ok" opts (Some (Json.String "a"));
  v "opts_bad" opts (Some (Json.String "c"));
  let opts_custom =
    field ~options:[ ("a", "A"); ("b", "B") ] ~custom:true ~key:"k" "string"
  in
  v "opts_custom" opts_custom (Some (Json.String "c"));
  v "string_number" opt_string (Some (Json.Number "3"));
  v "string_bool" opt_string (Some (Json.Bool true));
  v "string_null" opt_string (Some Json.Null);
  let number = field ~key:"k" "number" in
  v "number_string" number (Some (Json.String "3"));
  v "number_abc" number (Some (Json.Number "abc"));
  v "number_inf" number (Some (Json.Number "1e999"));
  v "number_nan" number (Some (Json.Number "nan"));
  v "number_ok" number (Some (Json.Number "3.5"));
  v "number_neg" number (Some (Json.Number "-2.5e3"));
  let integer = field ~key:"k" "integer" in
  v "integer_frac" integer (Some (Json.Number "3.5"));
  v "integer_ok" integer (Some (Json.Number "3.0"));
  v "integer_exp" integer (Some (Json.Number "1e2"));
  v "integer_neg" integer (Some (Json.Number "-7"));
  let minf = field ~minimum:2.5 ~key:"k" "number" in
  v "min_below" minf (Some (Json.Number "2"));
  v "min_equal" minf (Some (Json.Number "2.5"));
  let maxf = field ~maximum:0.000012345 ~key:"k" "number" in
  v "max_above" maxf (Some (Json.Number "1"));
  let minbig = field ~minimum:1000000. ~key:"k" "number" in
  v "min_big" minbig (Some (Json.Number "5"));
  let minneg0 = field ~minimum:(-0.0) ~key:"k" "number" in
  v "min_neg0" minneg0 (Some (Json.Number "-1"));
  let minhuge = field ~minimum:123456789. ~key:"k" "number" in
  v "min_huge" minhuge (Some (Json.Number "0"));
  let maxhalf = field ~maximum:0.5 ~key:"k" "number" in
  v "max_half" maxhalf (Some (Json.Number "1"));
  let mine5 = field ~minimum:1e-5 ~key:"k" "number" in
  v "min_e5" mine5 (Some (Json.Number "0"));
  let minround = field ~minimum:999999.5 ~key:"k" "number" in
  v "min_round" minround (Some (Json.Number "0"));
  let min0001 = field ~minimum:0.0001 ~key:"k" "number" in
  v "min_0001" min0001 (Some (Json.Number "0"));
  let mindec = field ~minimum:123.456 ~key:"k" "number" in
  v "min_dec" mindec (Some (Json.Number "0"));
  let min2675 = field ~minimum:2.675 ~key:"k" "number" in
  v "min_2675" min2675 (Some (Json.Number "0"));
  let minhex = field ~minimum:20. ~key:"k" "number" in
  v "number_hex" minhex (Some (Json.Number "0x1p4"));
  v "number_hex_nop" minhex (Some (Json.Number "0x10"));
  let max500 = field ~maximum:500. ~key:"k" "number" in
  v "number_underscore" max500 (Some (Json.Number "1_000"));
  v "number_leadspace" number (Some (Json.Number " 3"));
  v "number_trailspace" number (Some (Json.Number "3 "));
  v "number_plus" number (Some (Json.Number "+3"));
  v "number_dot" number (Some (Json.Number ".5"));
  v "number_trail_dot" number (Some (Json.Number "5."));
  v "number_underflow" number (Some (Json.Number "1e-999"));
  let boolean = field ~key:"k" "boolean" in
  v "bool_ok" boolean (Some (Json.Bool false));
  v "bool_string" boolean (Some (Json.String "yes"));
  v "bool_number" boolean (Some (Json.Number "1"));
  let multi = field ~options:[ ("a", "A"); ("b", "B") ] ~key:"k" "multiselect" in
  let multi_min =
    field ~options:[ ("a", "A"); ("b", "B") ] ~min_items:2 ~key:"k" "multiselect"
  in
  v "multi_min" multi_min (Some (Json.Array [ Json.String "a" ]));
  let multi_max =
    field ~options:[ ("a", "A"); ("b", "B") ] ~max_items:1 ~key:"k" "multiselect"
  in
  v "multi_max" multi_max (Some (Json.Array [ Json.String "a"; Json.String "b" ]));
  v "multi_bad" multi (Some (Json.Array [ Json.String "a"; Json.String "c" ]));
  v "multi_numitem" multi (Some (Json.Array [ Json.Number "1" ]));
  let multi_custom =
    field ~options:[ ("a", "A") ] ~custom:true ~key:"k" "multiselect"
  in
  v "multi_custom" multi_custom (Some (Json.Array [ Json.String "c" ]));
  v "multi_string" multi (Some (Json.String "a"));
  v "multi_ok" multi (Some (Json.Array [ Json.String "b" ]));
  let external_f = field ~key:"k" "external" in
  v "external_string" external_f (Some (Json.String "x"));
  v "external_number" external_f (Some (Json.Number "1"));
  let datetype = field ~key:"k" "date" in
  v "datetype" datetype (Some (Json.String "x"))

(* ---- S16 form initials ---- *)

let () =
  out "== S16 initials";
  let ti label f = out "text_%s=%s" label (esc (Connect.form_text_initial f)) in
  ti "string" (field ~default:(Json.String "hi") ~key:"k" "string");
  ti "number" (field ~default:(Json.Number "3.50") ~key:"k" "string");
  ti "true" (field ~default:(Json.Bool true) ~key:"k" "string");
  ti "false" (field ~default:(Json.Bool false) ~key:"k" "string");
  ti "null" (field ~default:Json.Null ~key:"k" "string");
  ti "array" (field ~default:(Json.Array []) ~key:"k" "string");
  ti "none" (field ~key:"k" "string");
  let ci label f = out "custom_%s=%s" label (esc (Connect.form_custom_initial f)) in
  ci "z" (field ~options:[ ("a", "A"); ("b", "B") ] ~custom:true
            ~default:(Json.String "z") ~key:"k" "string");
  ci "a" (field ~options:[ ("a", "A"); ("b", "B") ] ~custom:true
            ~default:(Json.String "a") ~key:"k" "string");
  ci "nocustom" (field ~options:[ ("a", "A") ] ~default:(Json.String "z") ~key:"k" "string");
  ci "nooptions" (field ~custom:true ~default:(Json.String "z") ~key:"k" "string");
  ci "number" (field ~options:[ ("a", "A") ] ~custom:true
                 ~default:(Json.Number "3") ~key:"k" "string");
  let si label f = out "selected_%s=%d" label (Connect.form_selected_initial f) in
  si "bool_true" (field ~default:(Json.Bool true) ~key:"k" "boolean");
  si "bool_false" (field ~default:(Json.Bool false) ~key:"k" "boolean");
  si "bool_none" (field ~key:"k" "boolean");
  si "bool_string" (field ~default:(Json.String "x") ~key:"k" "boolean");
  si "str_b" (field ~options:[ ("a", "A"); ("b", "B"); ("c", "C") ]
                ~default:(Json.String "b") ~key:"k" "string");
  si "str_z_custom" (field ~options:[ ("a", "A"); ("b", "B"); ("c", "C") ]
                       ~custom:true ~default:(Json.String "z") ~key:"k" "string");
  si "str_z" (field ~options:[ ("a", "A"); ("b", "B") ]
                ~default:(Json.String "z") ~key:"k" "string");
  si "str_none" (field ~options:[ ("a", "A") ] ~key:"k" "string");
  si "str_number" (field ~options:[ ("a", "A") ] ~default:(Json.Number "1") ~key:"k" "string");
  si "number_type" (field ~default:(Json.Number "1") ~key:"k" "number");
  let mi label f =
    out "multi_%s=[%s]" label
      (String.concat "," (List.map esc (Connect.form_multi_initial f)))
  in
  mi "mixed" (field
                ~default:(Json.Array [ Json.String "a"; Json.Number "1"; Json.String "b" ])
                ~key:"k" "multiselect");
  mi "string" (field ~default:(Json.String "a") ~key:"k" "multiselect");
  mi "none" (field ~key:"k" "multiselect");
  out "external_enabled_true=%s" (bstr (Connect.external_finished_enabled ~opened:true));
  out "external_enabled_false=%s" (bstr (Connect.external_finished_enabled ~opened:false))

(* ---- S17 connected_toast ---- *)

let () =
  out "== S17 toast";
  let toast name before updated =
    esc (Connect.connected_toast ~integration_name:name ~before_ids:before ~updated)
  in
  out "toast_none=%s" (toast "X" [ "c1" ] None);
  out "toast_no_new=%s"
    (toast "X" [ "c1" ] (Some (integ "x" "X" [] [ cred "c1" "work" ])));
  out "toast_new=%s"
    (toast "X" [ "c1" ] (Some (integ "x" "X" [] [ cred "c1" "old"; cred "c3" "work" ])));
  out "toast_prefixed=%s"
    (toast "X" [] (Some (integ "x" "X" [] [ cred "c3" "X work" ])));
  out "toast_exact=%s" (toast "X" [] (Some (integ "x" "X" [] [ cred "c3" "X" ])));
  out "toast_xy=%s" (toast "X" [] (Some (integ "x" "X" [] [ cred "c3" "Xy" ])));
  out "toast_console=%s"
    (toast "OpenCode" [] (Some (integ "opencode" "OpenCode" [] [ cred "c1" "OpenCode Console" ])));
  out "toast_short=%s"
    (toast "OpenCode" [] (Some (integ "opencode" "OpenCode" [] [ cred "c1" "OpenCod" ])));
  out "toast_env=%s" (toast "X" [] (Some (integ "x" "X" [] [ envc "FOO" ])));
  out "toast_two_new=%s"
    (toast "X" [] (Some (integ "x" "X" [] [ cred "c1" "first"; cred "c2" "second" ])));
  out "toast_empty_label=%s"
    (toast "X" [] (Some (integ "x" "X" [] [ cred "c1" "" ])))

(* ---- S18 connected provider ---- *)

let () =
  out "== S18 connected_provider";
  let has integrations provider_ids models =
    bstr (Connect.has_connected_provider ~integrations ~provider_ids ~models)
  in
  let sug integrations provider_ids models =
    bstr (Connect.connect_suggested ~integrations ~provider_ids ~models)
  in
  let with_conn = [ integ "x" "X" [] [ envc "FOO" ] ] in
  let no_conn = [ integ "x" "X" [] [] ] in
  out "has_conn=%s" (has with_conn [] []);
  out "has_model=%s" (has no_conn [ "openai" ] [ ("openai", "active") ]);
  out "has_opencode=%s" (has no_conn [ "opencode" ] [ ("opencode", "active") ]);
  out "has_deprecated=%s" (has no_conn [ "openai" ] [ ("openai", "deprecated") ]);
  out "has_unknown=%s" (has no_conn [ "openai" ] [ ("unknown", "active") ]);
  out "has_noproviders=%s" (has no_conn [] [ ("openai", "active") ]);
  out "has_empty=%s" (has [] [] []);
  out "sug_conn=%s" (sug with_conn [] []);
  out "sug_empty=%s" (sug [] [] [])

(* ---- S19 normalize_server ---- *)

let () =
  out "== S19 normalize_server";
  let ns label input =
    out "ns_%s=%s" label
      (match Connect.normalize_server input with
       | Ok v -> "ok:" ^ esc v
       | Error e -> "err:" ^ esc e)
  in
  ns "console" "https://opencode.ai/console";
  ns "slashes" "https://opencode.ai/console///";
  ns "localhost" "http://localhost:4000/";
  ns "bare" "http://a";
  ns "path" "http://a/b/c";
  ns "ftp" "ftp://a";
  ns "noscheme" "a";
  ns "emptyscheme" "://a";
  ns "emptyauth" "http:///x";
  ns "onlyscheme" "http://";
  ns "upper" "HTTP://a";
  ns "query" "https://a?b";
  ns "doubleslash" "https://a//";
  ns "portcolon" "http://a:/";
  ns "xscheme" "x://a";
  ns "oneslash" "http:/a";
  ns "trailpath" "http://a/b/";
  ns "empty" ""

(* ---- S20 console_server / headers ---- *)

let () =
  out "== S20 console_server";
  let cs label metadata = out "cs_%s=%s" label (esc (Connect.console_server metadata)) in
  cs "empty" [];
  cs "custom" [ ("server", Json.String "https://example.com/x") ];
  cs "number" [ ("server", Json.Number "3") ];
  cs "legacy" [ ("server", Json.String "https://console.opencode.ai") ];
  cs "legacy_path" [ ("server", Json.String "https://console.opencode.ai/api") ];
  cs "legacy_evil" [ ("server", Json.String "https://console.opencode.ai.evil.com") ];
  cs "legacy_port" [ ("server", Json.String "https://console.opencode.ai:443/x") ];
  cs "other_key" [ ("orgID", Json.String "o1") ];
  let hdrs label metadata =
    out "hdrs_%s=[%s]" label
      (pairs_str (Connect.console_headers ~access:"tok" ~metadata))
  in
  hdrs "org" [ ("orgID", Json.String "org1") ];
  hdrs "org_number" [ ("orgID", Json.Number "3") ];
  hdrs "none" []

(* ---- S21 console requests ---- *)

let () =
  out "== S21 console_requests";
  let url, body = Connect.console_device_code_request ~server:"https://srv" in
  out "device_code_url=%s" (esc url);
  out "device_code_body=%s" (jstr body);
  out "instructions=%s" (esc (Connect.console_instructions "ABC-123"));
  let vu label server uri =
    out "vu_%s=%s" label
      (match Connect.console_verification_url ~server uri with
       | Ok v -> "ok:" ^ esc v
       | Error e -> "err:" ^ esc e)
  in
  vu "absolute" "https://srv" "https://verify.example/x";
  vu "absolute_http" "https://srv" "http://v";
  vu "relative" "https://srv" "verify";
  vu "relative_slash" "https://srv" "/verify";
  vu "ftp" "https://srv" "ftp://v";
  vu "empty_https" "https://srv" "https://";
  vu "empty" "https://srv" "";
  let poll_str = function
    | Connect.Device_pending -> "pending"
    | Connect.Device_slow_down -> "slow"
    | Connect.Device_failed m -> "failed:" ^ esc m
    | Connect.Device_token -> "token"
  in
  out "dp_token=%s" (poll_str (Connect.device_poll_step `Token));
  out "dp_pending=%s" (poll_str (Connect.device_poll_step (`Error "authorization_pending")));
  out "dp_slow=%s" (poll_str (Connect.device_poll_step (`Error "slow_down")));
  out "dp_denied=%s" (poll_str (Connect.device_poll_step (`Error "access_denied")));
  out "dp_empty=%s" (poll_str (Connect.device_poll_step (`Error "")));
  out "interval_slow=%d"
    (Connect.device_next_interval_ms ~interval_ms:5000 Connect.Device_slow_down);
  out "interval_pending=%d"
    (Connect.device_next_interval_ms ~interval_ms:5000 Connect.Device_pending);
  out "interval_token=%d"
    (Connect.device_next_interval_ms ~interval_ms:5000 Connect.Device_token);
  out "interval_failed=%d"
    (Connect.device_next_interval_ms ~interval_ms:5000 (Connect.Device_failed "x"));
  let url, body =
    Connect.console_device_token_request ~server:"https://srv" ~device_code:"dc1"
  in
  out "device_token_url=%s" (esc url);
  out "device_token_body=%s" (jstr body);
  let url, body =
    Connect.console_refresh_request ~server:"https://srv" ~refresh:"rt1"
  in
  out "refresh_url=%s" (esc url);
  out "refresh_body=%s" (jstr body);
  let url, params =
    Connect.console_revoke_request ~server:"https://srv" ~refresh:"rt1"
  in
  out "revoke_url=%s" (esc url);
  out "revoke_params=[%s]" (pairs_str params)

(* ---- S22 orgs / metadata ---- *)

let () =
  out "== S22 orgs";
  let orgs = [ ("b", "Beta"); ("a", "Alpha"); ("c", "Alpha") ] in
  let choose label org_id orgs =
    out "choose_%s=%s" label
      (match Connect.console_choose_org ~org_id orgs with
       | Ok None -> "ok:none"
       | Ok (Some (id, name)) -> "ok:" ^ esc id ^ "=" ^ esc name
       | Error e -> "err:" ^ esc e)
  in
  choose "unscoped" None orgs;
  choose "scoped" (Some "b") orgs;
  choose "missing" (Some "zzz") orgs;
  choose "empty" None [];
  let meta_str metadata =
    String.concat ","
      (List.map (fun (k, v) -> esc k ^ "=" ^ jstr v) metadata)
  in
  out "credmeta_org=[%s]"
    (meta_str
       (Connect.console_credential_metadata ~server:"https://srv"
          ~account_id:"acc1" ~email:"e@example.com" ~org:(Some ("o1", "Org One"))));
  out "credmeta_noorg=[%s]"
    (meta_str
       (Connect.console_credential_metadata ~server:"https://srv"
          ~account_id:"acc1" ~email:"e@example.com" ~org:None));
  out "label_org=%s"
    (ostr (Connect.console_label [ ("orgName", Json.String "Org One") ]));
  out "label_number=%s"
    (ostr (Connect.console_label [ ("orgName", Json.Number "3") ]));
  out "label_missing=%s" (ostr (Connect.console_label []));
  let refresh label metadata org_id =
    out "refresh_%s=[%s]" label
      (meta_str (Connect.console_refresh_metadata ~metadata ~org_id))
  in
  refresh "none" [ ("server", Json.String "s"); ("orgID", Json.String "o1") ] None;
  refresh "same"
    [
      ("server", Json.String "s");
      ("orgID", Json.String "o1");
      ("orgName", Json.String "Name1");
      ("x", Json.Number "1");
    ]
    (Some "o1");
  refresh "different"
    [
      ("server", Json.String "s");
      ("orgID", Json.String "o1");
      ("orgName", Json.String "Name1");
    ]
    (Some "o2");
  refresh "noorg" [ ("server", Json.String "s") ] (Some "o9");
  refresh "nameless"
    [ ("orgID", Json.String "o1"); ("orgName", Json.Number "3") ]
    (Some "o1")

(* ---- S23 oauth_form ---- *)

let () =
  out "== S23 oauth_form";
  let oform label integration_id method_id =
    print_form label (Connect.oauth_form integration_id method_id)
  in
  oform "github_device" "github-copilot" "device";
  oform "github_browser" "github-copilot" "browser";
  oform "snowflake_key" "snowflake-cortex" "key";
  oform "snowflake_browser" "snowflake-cortex" "browser";
  oform "litellm_browser" "litellm" "browser";
  oform "litellm_key" "litellm" "key";
  oform "unknown" "unknown" "x";
  Unix.putenv "GITLAB_INSTANCE_URL" "";
  oform "gitlab_empty" "gitlab" "pkce";
  Unix.putenv "GITLAB_INSTANCE_URL" "   ";
  oform "gitlab_ws" "gitlab" "pkce";
  Unix.putenv "GITLAB_INSTANCE_URL" " https://git.example.com/ ";
  oform "gitlab_set" "gitlab" "pkce";
  Unix.putenv "GITLAB_INSTANCE_URL" ""

(* ---- S24 builtin_integrations ---- *)

let () =
  out "== S24 builtin";
  let connections_of = function
    | "opencode" -> [ cred "c1" "console" ]
    | "github-copilot" -> [ envc "COPILOT_GITHUB_TOKEN" ]
    | _ -> []
  in
  let builtins = Connect.builtin_integrations ~connections_of in
  out "builtin_count=%d" (List.length builtins);
  List.iteri
    (fun i item -> print_integration (Printf.sprintf "bi%d" i) item)
    builtins;
  Unix.putenv "GITLAB_INSTANCE_URL" "https://git.example.com";
  let builtins2 = Connect.builtin_integrations ~connections_of in
  List.iteri
    (fun i item -> print_integration (Printf.sprintf "bj%d" i) item)
    builtins2;
  Unix.putenv "GITLAB_INSTANCE_URL" ""

(* ---- S25 of/to auth_login ---- *)

let () =
  out "== S25 of_to";
  let al : Auth_login.integration =
    {
      id = "x";
      name = "XName";
      metadata_source = Some "catalog";
      methods = [ keym ~label:"K" (); oauthm "browser" "B" ];
      connections = [ cred "c1" "one" ];
      experimental_status = Some (st "exp");
    }
  in
  print_integration "of" (Connect.of_auth_login al);
  let back = Connect.to_auth_login (Connect.of_auth_login al) in
  out "to_id=%s name=%s meta=%s exp=%s methods=%d conns=%d" (esc back.id)
    (esc back.name) (ostr back.metadata_source)
    (status_str back.experimental_status)
    (List.length back.methods) (List.length back.connections);
  let made =
    Connect.integration ~id:"y" ~name:"YName" ~methods:[] ~connections:[] ()
  in
  print_integration "made" made

(* ---- S26 pattern battery ---- *)

let () =
  out "== S26 pattern";
  let pm label pattern value =
    out "pm_%s=%s" label
      (match Connect.form_pattern_match pattern value with
       | None -> "invalid"
       | Some b -> bstr b)
  in
  pm "empty_pat" "" "x";
  pm "empty_both" "" "";
  pm "anchor_start" "^a" "ba";
  pm "anchor_start_ok" "^a" "ab";
  pm "anchor_end" "a$" "ab";
  pm "group_alt" "^(a|b)c$" "bc";
  pm "group_nested" "^((a|b)c)+$" "acbc";
  pm "nc_group" "^(?:ab)+$" "abab";
  pm "lazy" "^a+?b$" "aab";
  pm "brace_open" "a{2,}" "a";
  pm "brace_open_ok" "a{2,}" "aaa";
  pm "brace_bad" "a{x}" "a{x}";
  pm "brace_unclosed" "a{2" "a{2";
  pm "class_range" "^[a-c]+$" "abcba";
  pm "class_dash_end" "^[a-]+$" "a-a";
  pm "class_rbracket" "^[]a]+$" "]a]";
  pm "class_escape" "^[\\]]+$" "]]";
  pm "word" "^\\w+$" "a_1";
  pm "notword" "^\\W+$" "- ";
  pm "space" "^\\s$" "\012";
  pm "notspace" "^\\S+$" "ab";
  pm "digit_neg" "^\\D+$" "ab";
  pm "esc_n" "^a\\nb$" "a\nb";
  pm "esc_dot" "^a\\.b$" "a.b";
  pm "esc_dot_bad" "^a\\.b$" "axb";
  pm "group_quant_zero" "^(ab){0}c$" "c";
  pm "group_empty_alt" "^(a|)b$" "b";
  pm "trailing_rparen" "a)" "a";
  pm "unclosed_group" "(a" "a";
  pm "star_group" "^(a*)*$" "aaa";
  pm "star_group_empty" "^(a*)*$" "";
  pm "alt_empty" "a|" "b";
  pm "caret_mid" "a^b" "ab";
  pm "dollar_mid" "a$b" "ab";
  pm "big_quant" "^a{100}$" (String.make 100 'a');
  pm "big_quant_short" "^a{100}$" (String.make 99 'a')
