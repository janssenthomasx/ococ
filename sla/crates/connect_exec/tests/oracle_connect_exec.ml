(* Oracle for connect_exec: the real lib/connect_exec.ml over
   stub Tui_app/Connect/Auth_login/Tui_screens/Auth_models
   surfaces, driven by the same scripted host env as the SLA
   harness (G117). *)

module CE = Connect_exec

let cred id label identity : Auth_models.connection =
  Auth_models.Credential_connection
    { id; label; method_name = "m"; status = None; identity }

let env_conn name : Auth_models.connection =
  Auth_models.Env_connection { name; status = None }

let oauth_method id : Auth_login.method_ =
  Auth_login.OAuth_method { id; label = id; form = [] }

let key_method : Auth_login.method_ =
  Auth_login.Key_method { label = None; form = [] }

let env_method : Auth_login.method_ = Auth_login.Env_method { names = [ "K" ] }

let cmd_method id : Auth_login.method_ =
  Auth_login.Command_method { id; label = id; command = "run" }

let ext_method id : Auth_login.method_ =
  Auth_login.External_method { id; label = id; form = [] }

let integration id name methods connections : Connect.integration =
  { id; name; metadata_source = None; methods; connections; experimental_status = None }

let base_integrations () =
  [
    integration "anthropic" "Anthropic"
      [ oauth_method "oauth1"; key_method; env_method ]
      [ cred "c1" "Anthropic work" None ];
    integration "claude-agent" "Claude Agent" [ oauth_method "oauth2" ]
      [ cred "c2" "Agent key" (Some "agent@example.com") ];
    integration "openai" "OpenAI"
      [ cmd_method "cmd1"; ext_method "ext1" ] [];
  ]

type scripts = {
  mutable snapshot : Connect.integration list;
  key_scripts : (string * (string * string * string option) option * (unit, string) result) list;
  external_scripts : ((string * string) * (string * string * string option) option * (unit, string) result) list;
  oauth_connect_scripts : ((string * string) * (Auth_login.attempt, string) result) list;
  oauth_queues : (string * (Auth_login.attempt_status, string) result list ref) list;
  oauth_adds : (string * (string * string * string option) option) list;
  oauth_complete_scripts : (string * (string * string * string option) option * (unit, string) result) list;
  cmd_connect_scripts : ((string * string) * (Auth_login.command_attempt, string) result) list;
  cmd_queues : (string * (Auth_login.command_status, string) result list ref) list;
  cmd_adds : (string * (string * string * string option) option) list;
  open_url_scripts : (string * (unit, string) result) list;
  copy_scripts : (string * bool) list;
  rename_scripts : (string * (unit, string) result) list;
  remove_scripts : (string * (unit, string) result) list;
  activate_scripts : (string * (unit, string) result) list;
  on_connected : (string -> Tui_app.state -> Tui_app.state) option;
  now_ms : int ref;
  log : string list ref;
}

let empty_scripts snapshot =
  {
    snapshot;
    key_scripts = [];
    external_scripts = [];
    oauth_connect_scripts = [];
    oauth_queues = [];
    oauth_adds = [];
    oauth_complete_scripts = [];
    cmd_connect_scripts = [];
    cmd_queues = [];
    cmd_adds = [];
    open_url_scripts = [];
    copy_scripts = [];
    rename_scripts = [];
    remove_scripts = [];
    activate_scripts = [];
    on_connected = None;
    now_ms = ref 5000;
    log = ref [];
  }

let logf s fmt = Printf.ksprintf (fun e -> s.log := !(s.log) @ [ e ]) fmt

let answer_canon = function
  | None -> "none"
  | Some answers ->
      "some["
      ^ String.concat ","
          (List.map (fun (k, v) -> k ^ "=" ^ Json.to_string v) answers)
      ^ "]"

let add_connection s integration_id add =
  match add with
  | None -> ()
  | Some (id, label, identity) ->
      s.snapshot <-
        List.map
          (fun (item : Connect.integration) ->
            if item.id = integration_id then
              { item with connections = item.connections @ [ cred id label identity ] }
            else item)
          s.snapshot

let store_rename s credential_id label =
  s.snapshot <-
    List.map
      (fun (item : Connect.integration) ->
        {
          item with
          connections =
            List.map
              (function
                | Auth_models.Credential_connection c when c.id = credential_id ->
                    Auth_models.Credential_connection { c with label }
                | other -> other)
              item.connections;
        })
      s.snapshot

let store_remove s credential_id =
  s.snapshot <-
    List.map
      (fun (item : Connect.integration) ->
        {
          item with
          connections =
            List.filter
              (function
                | Auth_models.Credential_connection c -> c.id <> credential_id
                | Auth_models.Env_connection _ -> true)
              item.connections;
        })
      s.snapshot

let find_index pred list =
  let rec go i = function
    | [] -> None
    | x :: rest -> if pred x then Some i else go (i + 1) rest
  in
  go 0 list

let store_activate s credential_id =
  let activate_in (item : Connect.integration) =
    let conns = item.connections in
    let first_cred =
      find_index
        (function Auth_models.Credential_connection _ -> true | _ -> false)
        conns
    in
    let target =
      find_index
        (function
          | Auth_models.Credential_connection c -> c.id = credential_id
          | _ -> false)
        conns
    in
    match (first_cred, target) with
    | Some f, Some t when f <> t ->
        let arr = Array.of_list conns in
        let moved = arr.(t) in
        for k = t downto f + 1 do
          arr.(k) <- arr.(k - 1)
        done;
        arr.(f) <- moved;
        { item with connections = Array.to_list arr }
    | _ -> item
  in
  s.snapshot <- List.map activate_in s.snapshot

let make_env s : CE.env =
  let client : Auth_login.client =
    {
      connect_key =
        (fun ~integration_id ~key ~answer ->
          logf s "connect_key(%s,%s,%s)" integration_id key (answer_canon answer);
          match List.find_opt (fun (id, _, _) -> id = integration_id) s.key_scripts with
          | Some (_, add, result) ->
              (match result with Ok () -> add_connection s integration_id add | Error _ -> ());
              result
          | None -> Ok ());
      connect_external =
        (fun ~integration_id ~method_id ~answer ->
          logf s "connect_external(%s,%s,%s)" integration_id method_id (answer_canon answer);
          match
            List.find_opt
              (fun ((i, m), _, _) -> i = integration_id && m = method_id)
              s.external_scripts
          with
          | Some (_, add, result) ->
              (match result with Ok () -> add_connection s integration_id add | Error _ -> ());
              result
          | None -> Ok ());
      oauth_connect =
        (fun ~integration_id ~method_id ~answer ~label:_ ->
          logf s "oauth_connect(%s,%s,%s,label=none)" integration_id method_id (answer_canon answer);
          match
            List.find_opt
              (fun ((i, m), _) -> i = integration_id && m = method_id)
              s.oauth_connect_scripts
          with
          | Some (_, result) -> result
          | None ->
              Ok
                {
                  Auth_login.attempt_id = "con_default";
                  url = "https://example.com/oauth";
                  instructions = "";
                  mode = "auto";
                  paste = false;
                  notice = None;
                  created_ms = 0;
                  expires_ms = 0;
                });
      oauth_status =
        (fun ~integration_id ~attempt_id ->
          logf s "oauth_status(%s,%s)" integration_id attempt_id;
          match List.assoc_opt attempt_id s.oauth_queues with
          | Some q -> (
              match !q with
              | [] -> Ok Auth_login.Pending
              | r :: rest ->
                  q := rest;
                  (match r with
                   | Ok Auth_login.Complete ->
                       add_connection s integration_id
                         (Option.value (List.assoc_opt attempt_id s.oauth_adds) ~default:None)
                   | _ -> ());
                  r)
          | None -> Ok Auth_login.Pending);
      oauth_complete =
        (fun ~integration_id ~attempt_id ~code ->
          logf s "oauth_complete(%s,%s,%s)" integration_id attempt_id code;
          match List.find_opt (fun (id, _, _) -> id = attempt_id) s.oauth_complete_scripts with
          | Some (_, add, result) ->
              (match result with Ok () -> add_connection s integration_id add | Error _ -> ());
              result
          | None -> Ok ());
      oauth_cancel =
        (fun ~integration_id ~attempt_id ->
          logf s "oauth_cancel(%s,%s)" integration_id attempt_id);
      command_connect =
        (fun ~integration_id ~method_id ->
          logf s "command_connect(%s,%s)" integration_id method_id;
          match
            List.find_opt
              (fun ((i, m), _) -> i = integration_id && m = method_id)
              s.cmd_connect_scripts
          with
          | Some (_, result) -> result
          | None ->
              Ok
                {
                  Auth_login.command_attempt_id = "cmd_default";
                  command_created_ms = 0;
                  command_expires_ms = 0;
                });
      command_status =
        (fun ~integration_id ~attempt_id ->
          logf s "command_status(%s,%s)" integration_id attempt_id;
          match List.assoc_opt attempt_id s.cmd_queues with
          | Some q -> (
              match !q with
              | [] -> Ok (Auth_login.Command_pending None)
              | r :: rest ->
                  q := rest;
                  (match r with
                   | Ok Auth_login.Command_complete ->
                       add_connection s integration_id
                         (Option.value (List.assoc_opt attempt_id s.cmd_adds) ~default:None)
                   | _ -> ());
                  r)
          | None -> Ok (Auth_login.Command_pending None));
      command_cancel =
        (fun ~integration_id ~attempt_id ->
          logf s "command_cancel(%s,%s)" integration_id attempt_id);
    }
  in
  {
    CE.client;
    integrations = (fun () -> s.snapshot);
    open_url =
      (fun url ->
        logf s "open_url(%s)" url;
        Option.value (List.assoc_opt url s.open_url_scripts) ~default:(Ok ()));
    copy =
      (fun value ->
        logf s "copy(%s)" value;
        Option.value (List.assoc_opt value s.copy_scripts) ~default:true);
    rename_credential =
      (fun credential_id label ->
        logf s "rename_credential(%s,%s)" credential_id label;
        let result = Option.value (List.assoc_opt credential_id s.rename_scripts) ~default:(Ok ()) in
        (match result with Ok () -> store_rename s credential_id label | Error _ -> ());
        result);
    remove_credential =
      (fun credential_id ->
        logf s "remove_credential(%s)" credential_id;
        let result = Option.value (List.assoc_opt credential_id s.remove_scripts) ~default:(Ok ()) in
        (match result with Ok () -> store_remove s credential_id | Error _ -> ());
        result);
    activate_credential =
      (fun credential_id ->
        logf s "activate_credential(%s)" credential_id;
        let result = Option.value (List.assoc_opt credential_id s.activate_scripts) ~default:(Ok ()) in
        (match result with Ok () -> store_activate s credential_id | Error _ -> ());
        result);
    on_connected = s.on_connected;
    now_ms = (fun () -> !(s.now_ms));
  }

(* --- canon --- *)

let variant_name = function
  | Tui_screens.Toast_info -> "info"
  | Tui_screens.Toast_success -> "success"
  | Tui_screens.Toast_warning -> "warning"
  | Tui_screens.Toast_error -> "error"

let toast_canon (t : Tui_screens.toast) = variant_name t.variant ^ ":" ^ t.message

let opt_str = function None -> "-" | Some s -> s

let prompt_canon (p : Tui_app.connect_prompt) =
  Printf.sprintf "p(%s,%s,%s,%s,%d)" p.cp_integration p.cp_title
    (opt_str p.cp_error) p.cp_text p.cp_cursor

let attempt_canon (a : Connect.attempt) =
  Printf.sprintf "att(%s,%s,%s,%s,%s,%b,%d)" a.attempt_id a.url a.instructions
    (opt_str a.notice)
    (match a.mode with `Code -> "code" | `Auto -> "auto")
    a.paste a.expires_ms

let account_canon (a : Connect.account) =
  Printf.sprintf "%s:%s:%s:%s:%b" a.member_id a.credential_id a.label
    (opt_str a.identity) a.active

let view_canon = function
  | None -> "none"
  | Some (Tui_app.Connect_accounts { integration_id; accounts; deleting }) ->
      Printf.sprintf "accounts(%s,%s,[%s])" integration_id (opt_str deleting)
        (String.concat "," (List.map account_canon accounts))
  | Some (Tui_app.Connect_methods { integration_id }) ->
      Printf.sprintf "methods(%s)" integration_id
  | Some (Tui_app.Connect_key p) -> "key(" ^ prompt_canon p ^ ")"
  | Some (Tui_app.Connect_oauth { integration_id; title; attempt; message }) ->
      Printf.sprintf "oauth(%s,%s,%s,%s)" integration_id title
        (match attempt with None -> "-" | Some a -> attempt_canon a)
        message
  | Some (Tui_app.Connect_oauth_code (p, a)) ->
      Printf.sprintf "oauth_code(%s,%s)" (prompt_canon p) (attempt_canon a)
  | Some (Tui_app.Connect_oauth_paste (p, a)) ->
      Printf.sprintf "oauth_paste(%s,%s)" (prompt_canon p) (attempt_canon a)
  | Some (Tui_app.Connect_command { integration_id; title; output; message }) ->
      Printf.sprintf "command(%s,%s,%s,%s)" integration_id title output message
  | Some (Tui_app.Connect_rename_account { integration_id; credential_id; text; cursor }) ->
      Printf.sprintf "rename(%s,%s,%s,%d)" integration_id credential_id text cursor
  | Some (Tui_app.Connect_form f) ->
      Printf.sprintf "form(%s,%s,%b,%b)" f.cf_integration f.cf_method f.cf_opened
        f.cf_opening

let conn_canon = function
  | Auth_models.Credential_connection c ->
      Printf.sprintf "C:%s:%s:%s" c.id c.label (opt_str c.identity)
  | Auth_models.Env_connection e -> "E:" ^ e.name

let ints_canon ints =
  String.concat ";"
    (List.map
       (fun (i : Connect.integration) ->
         Printf.sprintf "%s{%s}[%s]" i.id i.name
           (String.concat "," (List.map conn_canon i.connections)))
       ints)

let state_canon (st : Tui_app.state) =
  let cur =
    match st.toast_queue.current with None -> "-" | Some t -> toast_canon t
  in
  let q =
    match st.toast_queue.queue with
    | [] -> "-"
    | qs -> String.concat "," (List.map toast_canon qs)
  in
  let oc =
    match st.on_connected_log with [] -> "-" | l -> String.concat "," l
  in
  Printf.sprintf "view=%s toast=%s tq=%s|%s oc=%s ints=%s"
    (view_canon st.connect_view) (opt_str st.toast) cur q oc
    (ints_canon st.integrations)

let exec_canon (t : CE.t) =
  let pend =
    match t.CE.pending with
    | None -> "-"
    | Some p ->
        Printf.sprintf "%s:%s:%d:%b:%b" p.CE.integration_id p.CE.attempt_id
          p.CE.expires_ms p.CE.command p.CE.mode_code
  in
  let ans =
    match t.CE.answers with
    | None -> "-"
    | Some (id, mid, answers) ->
        Printf.sprintf "%s:%s:[%s]" id mid
          (String.concat ","
             (List.map (fun (k, v) -> k ^ "=" ^ Json.to_string v) answers))
  in
  let before =
    match t.CE.before_ids with [] -> "-" | l -> String.concat "," l
  in
  Printf.sprintf "pend=%s ans=%s before=%s name=%s polling=%d" pend ans before
    t.CE.integration_name
    (if CE.polling t then 1 else 0)

let step s t st label =
  let log = match !(s.log) with [] -> "-" | l -> String.concat ";" l in
  Printf.printf "S %s :: %s :: %s :: log=%s\n" label (state_canon st)
    (exec_canon t) log

let base_state view : Tui_app.state =
  {
    connect_view = view;
    integrations = base_integrations ();
    toast_queue = Tui_screens.toast_empty;
    toast = None;
    on_connected_log = [];
  }

let prompt id title : Tui_app.connect_prompt =
  { cp_integration = id; cp_title = title; cp_error = None; cp_text = ""; cp_cursor = 0 }

let form_view opened opening : Tui_app.connect_view =
  Tui_app.Connect_form
    {
      cf_integration = "openai";
      cf_method = "ext1";
      cf_title = "External";
      cf_answers = [];
      cf_done = [];
      cf_selected = 0;
      cf_editing = false;
      cf_text = "";
      cf_cursor = 0;
      cf_error = None;
      cf_opened = opened;
      cf_opening = opening;
      cf_multi = [];
      cf_filter = "";
    }

let auth_attempt id mode paste expires : Auth_login.attempt =
  {
    attempt_id = id;
    url = "https://example.com/" ^ id;
    instructions = "go";
    mode;
    paste;
    notice = Some "note";
    created_ms = 0;
    expires_ms = expires;
  }

let picker tag : (string -> Tui_app.state -> Tui_app.state) option =
  Some
    (fun integration_id st ->
      { st with on_connected_log = st.on_connected_log @ [ tag ^ ":" ^ integration_id ] })

let () =
  (* 1 key flow ok *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      key_scripts =
        [ ("anthropic", Some ("c9", "Work laptop", None), Ok ()) ];
    }
  in
  let t = CE.create (make_env s) in
  let st = base_state (Some (Tui_app.Connect_key (prompt "anthropic" "API key"))) in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("anthropic", "key")) in
  step s t st "key1-stash";
  let st = CE.handle t st (Tui_app.Connect_key_submit ("anthropic", "sk-1")) in
  step s t st "key1-submit";

  (* 2 key err *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      key_scripts = [ ("anthropic", None, Error "bad key") ];
    }
  in
  let t = CE.create (make_env s) in
  let st = base_state (Some (Tui_app.Connect_key (prompt "anthropic" "API key"))) in
  let st = CE.handle t st (Tui_app.Connect_key_submit ("anthropic", "sk-2")) in
  step s t st "key2-err";

  (* 3 form answer stash + submit *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      key_scripts =
        [ ("anthropic", Some ("c9", "Anthropic", None), Ok ()) ];
    }
  in
  let t = CE.create (make_env s) in
  let st = base_state (Some (Tui_app.Connect_key (prompt "anthropic" "API key"))) in
  let st =
    CE.handle t st
      (Tui_app.Connect_form_answer
         ("anthropic", "key", [ ("region", Json.String "eu"); ("n", Json.Number "3") ]))
  in
  step s t st "key3-stash";
  let st = CE.handle t st (Tui_app.Connect_key_submit ("anthropic", "sk-3")) in
  step s t st "key3-submit";

  (* 4 answer mismatch *)
  let s = empty_scripts (base_integrations ()) in
  let t = CE.create (make_env s) in
  let st = base_state (Some (Tui_app.Connect_key (prompt "claude-agent" "API key"))) in
  let st =
    CE.handle t st
      (Tui_app.Connect_form_answer ("anthropic", "key", [ ("region", Json.String "eu") ]))
  in
  let st = CE.handle t st (Tui_app.Connect_key_submit ("claude-agent", "sk-4")) in
  step s t st "key4-mismatch";

  (* 5 oauth auto *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      oauth_connect_scripts =
        [ (("anthropic", "oauth1"), Ok (auth_attempt "con1" "auto" false 10000)) ];
      oauth_queues =
        [
          ( "con1",
            ref [ Ok Auth_login.Pending; Ok Auth_login.Complete ] );
        ];
      oauth_adds = [ ("con1", Some ("c9", "Anthropic new", None)) ];
    }
  in
  let t = CE.create (make_env s) in
  let st =
    base_state
      (Some
         (Tui_app.Connect_oauth
            { integration_id = "anthropic"; title = "Sign in"; attempt = None; message = "" }))
  in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("anthropic", "oauth1")) in
  step s t st "oauth5-start";
  let st, keep = CE.poll t st in
  Printf.printf "S oauth5-poll1 keep=%b\n" keep;
  step s t st "oauth5-poll1";
  let st, keep = CE.poll t st in
  Printf.printf "S oauth5-poll2 keep=%b\n" keep;
  step s t st "oauth5-poll2";

  (* 6 oauth code *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      oauth_connect_scripts =
        [ (("anthropic", "oauth1"), Ok (auth_attempt "con2" "code" false 10000)) ];
      oauth_complete_scripts =
        [ ("con2", Some ("c9", "Codey", None), Ok ()) ];
    }
  in
  let t = CE.create (make_env s) in
  let st =
    base_state
      (Some
         (Tui_app.Connect_oauth
            { integration_id = "anthropic"; title = "Sign in"; attempt = None; message = "" }))
  in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("anthropic", "oauth1")) in
  step s t st "oauth6-start";
  let st, keep = CE.poll t st in
  Printf.printf "S oauth6-poll keep=%b\n" keep;
  step s t st "oauth6-poll";
  let st = CE.handle t st (Tui_app.Connect_oauth_complete ("anthropic", "1234")) in
  step s t st "oauth6-complete";

  (* 7 oauth code err *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      oauth_connect_scripts =
        [ (("anthropic", "oauth1"), Ok (auth_attempt "con3" "code" false 10000)) ];
      oauth_complete_scripts = [ ("con3", None, Error "wrong code") ];
    }
  in
  let t = CE.create (make_env s) in
  let st =
    base_state
      (Some
         (Tui_app.Connect_oauth
            { integration_id = "anthropic"; title = "Sign in"; attempt = None; message = "" }))
  in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("anthropic", "oauth1")) in
  let st = CE.handle t st (Tui_app.Connect_oauth_complete ("anthropic", "0000")) in
  step s t st "oauth7-err";

  (* 8 oauth paste *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      oauth_connect_scripts =
        [ (("anthropic", "oauth1"), Ok (auth_attempt "con4" "auto" true 10000)) ];
      oauth_queues = [ ("con4", ref [ Ok Auth_login.Complete ]) ];
      oauth_adds = [ ("con4", Some ("c9", "Pastey", None)) ];
    }
  in
  let t = CE.create (make_env s) in
  let st =
    base_state
      (Some
         (Tui_app.Connect_oauth
            { integration_id = "anthropic"; title = "Sign in"; attempt = None; message = "" }))
  in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("anthropic", "oauth1")) in
  step s t st "oauth8-start";
  let st = CE.handle t st (Tui_app.Connect_oauth_complete ("anthropic", "tok")) in
  step s t st "oauth8-complete";
  let st, keep = CE.poll t st in
  Printf.printf "S oauth8-poll keep=%b\n" keep;
  step s t st "oauth8-poll";

  (* 9 oauth failed / expired *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      oauth_connect_scripts =
        [ (("anthropic", "oauth1"), Ok (auth_attempt "con5" "auto" false 10000)) ];
      oauth_queues = [ ("con5", ref [ Ok (Auth_login.Failed "denied") ]) ];
    }
  in
  let t = CE.create (make_env s) in
  let st =
    base_state
      (Some
         (Tui_app.Connect_oauth
            { integration_id = "anthropic"; title = "Sign in"; attempt = None; message = "" }))
  in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("anthropic", "oauth1")) in
  let st, _ = CE.poll t st in
  step s t st "oauth9-failed";
  let s =
    {
      (empty_scripts (base_integrations ())) with
      oauth_connect_scripts =
        [ (("anthropic", "oauth1"), Ok (auth_attempt "con6" "auto" false 10000)) ];
      oauth_queues = [ ("con6", ref [ Ok Auth_login.Expired ]) ];
    }
  in
  let t = CE.create (make_env s) in
  let st =
    base_state
      (Some
         (Tui_app.Connect_oauth
            { integration_id = "anthropic"; title = "Sign in"; attempt = None; message = "" }))
  in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("anthropic", "oauth1")) in
  let st, _ = CE.poll t st in
  step s t st "oauth9-expired";

  (* 10 not-found retry then expire *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      oauth_connect_scripts =
        [ (("anthropic", "oauth1"), Ok (auth_attempt "con7" "auto" false 10000)) ];
      oauth_queues =
        [
          ( "con7",
            ref
              [
                Error "IntegrationNotFound: reloading";
                Error "integration not found";
              ] );
        ];
      now_ms = ref 5000;
    }
  in
  let t = CE.create (make_env s) in
  let st =
    base_state
      (Some
         (Tui_app.Connect_oauth
            { integration_id = "anthropic"; title = "Sign in"; attempt = None; message = "" }))
  in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("anthropic", "oauth1")) in
  let st, keep = CE.poll t st in
  Printf.printf "S oauth10-retry keep=%b\n" keep;
  step s t st "oauth10-retry";
  s.now_ms := 20000;
  let st, keep = CE.poll t st in
  Printf.printf "S oauth10-expired keep=%b\n" keep;
  step s t st "oauth10-expired";

  (* 11 dialog closed cancels *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      oauth_connect_scripts =
        [ (("anthropic", "oauth1"), Ok (auth_attempt "con8" "auto" false 10000)) ];
    }
  in
  let t = CE.create (make_env s) in
  let st =
    base_state
      (Some
         (Tui_app.Connect_oauth
            { integration_id = "anthropic"; title = "Sign in"; attempt = None; message = "" }))
  in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("anthropic", "oauth1")) in
  let st = { st with connect_view = None } in
  let st, keep = CE.poll t st in
  Printf.printf "S oauth11-closed keep=%b\n" keep;
  step s t st "oauth11-closed";

  (* 12 command flow *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      cmd_connect_scripts =
        [
          ( ("openai", "cmd1"),
            Ok
              {
                Auth_login.command_attempt_id = "cmd1a";
                command_created_ms = 0;
                command_expires_ms = 20000;
              } );
        ];
      cmd_queues =
        [
          ( "cmd1a",
            ref
              [
                Ok (Auth_login.Command_pending (Some "line1"));
                Ok (Auth_login.Command_pending None);
                Ok Auth_login.Command_complete;
              ] );
        ];
      cmd_adds = [ ("cmd1a", Some ("c5", "Cmd", None)) ];
    }
  in
  let t = CE.create (make_env s) in
  let st =
    base_state
      (Some
         (Tui_app.Connect_command
            { integration_id = "openai"; title = "Run"; output = ""; message = "" }))
  in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("openai", "cmd1")) in
  step s t st "cmd12-start";
  let st, _ = CE.poll t st in
  step s t st "cmd12-poll1";
  let st, _ = CE.poll t st in
  step s t st "cmd12-poll2";
  let st, keep = CE.poll t st in
  Printf.printf "S cmd12-poll3 keep=%b\n" keep;
  step s t st "cmd12-poll3";

  (* 13 command failed/expired/connect-err *)
  let mk_cmd status =
    let s =
      {
        (empty_scripts (base_integrations ())) with
        cmd_connect_scripts =
          [
            ( ("openai", "cmd1"),
              Ok
                {
                  Auth_login.command_attempt_id = "cmd2a";
                  command_created_ms = 0;
                  command_expires_ms = 20000;
                } );
          ];
        cmd_queues = [ ("cmd2a", ref [ status ]) ];
      }
    in
    let t = CE.create (make_env s) in
    let st =
      base_state
        (Some
           (Tui_app.Connect_command
              { integration_id = "openai"; title = "Run"; output = ""; message = "" }))
    in
    let st = CE.handle t st (Tui_app.Connect_method_selected ("openai", "cmd1")) in
    let st, _ = CE.poll t st in
    (s, t, st)
  in
  let s, t, st = mk_cmd (Ok (Auth_login.Command_failed "exit 1")) in
  step s t st "cmd13-failed";
  let s, t, st = mk_cmd (Ok Auth_login.Command_expired) in
  step s t st "cmd13-expired";
  let s =
    {
      (empty_scripts (base_integrations ())) with
      cmd_connect_scripts = [ (("openai", "cmd1"), Error "no shell") ];
    }
  in
  let t = CE.create (make_env s) in
  let st =
    base_state
      (Some
         (Tui_app.Connect_command
            { integration_id = "openai"; title = "Run"; output = ""; message = "" }))
  in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("openai", "cmd1")) in
  step s t st "cmd13-connect-err";

  (* 14 external ok/err *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      external_scripts =
        [ (("openai", "ext1"), Some ("c6", "OpenAI ext", None), Ok ()) ];
    }
  in
  let t = CE.create (make_env s) in
  let st = base_state (Some (form_view false true)) in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("openai", "ext1")) in
  step s t st "ext14-ok";
  let s =
    {
      (empty_scripts (base_integrations ())) with
      external_scripts = [ (("openai", "ext1"), None, Error "ext fail") ];
    }
  in
  let t = CE.create (make_env s) in
  let st = base_state (Some (form_view false true)) in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("openai", "ext1")) in
  step s t st "ext14-err";

  (* 15 open_url branches *)
  let s = empty_scripts (base_integrations ()) in
  let t = CE.create (make_env s) in
  let st = base_state (Some (form_view false true)) in
  let st = CE.handle t st (Tui_app.Connect_oauth_open "https://x.example") in
  step s t st "open15-form-ok";
  let s =
    {
      (empty_scripts (base_integrations ())) with
      open_url_scripts = [ ("https://x.example", Error "no browser") ];
    }
  in
  let t = CE.create (make_env s) in
  let st = base_state (Some (form_view true true)) in
  let st = CE.handle t st (Tui_app.Connect_oauth_open "https://x.example") in
  step s t st "open15-form-err-opened";
  let st = base_state (Some (form_view false true)) in
  let st = CE.handle t st (Tui_app.Connect_oauth_open "https://x.example") in
  step s t st "open15-form-err";
  let st =
    base_state
      (Some
         (Tui_app.Connect_accounts
            { integration_id = "anthropic"; accounts = []; deleting = None }))
  in
  let st = CE.handle t st (Tui_app.Connect_oauth_open "https://x.example") in
  step s t st "open15-accounts-err";
  let st =
    base_state
      (Some
         (Tui_app.Connect_oauth
            { integration_id = "anthropic"; title = "Sign in"; attempt = None; message = "" }))
  in
  let st = CE.handle t st (Tui_app.Connect_oauth_open "https://x.example") in
  step s t st "open15-oauth-err";
  let s = empty_scripts (base_integrations ()) in
  let t = CE.create (make_env s) in
  let st = CE.handle t st (Tui_app.Connect_oauth_open "https://x.example") in
  step s t st "open15-oauth-ok";

  (* 16 copy *)
  let s = empty_scripts (base_integrations ()) in
  let t = CE.create (make_env s) in
  let st = base_state None in
  let st = CE.handle t st (Tui_app.Connect_oauth_copy "https://x.example") in
  step s t st "copy16-ok";
  let st = CE.handle t st (Tui_app.Connect_oauth_copy "https://x.example") in
  step s t st "copy16-ok-again";
  let s =
    {
      (empty_scripts (base_integrations ())) with
      copy_scripts = [ ("v", false) ];
    }
  in
  let t = CE.create (make_env s) in
  let st = CE.handle t st (Tui_app.Connect_oauth_copy "v") in
  step s t st "copy16-fail";

  (* 17 activate *)
  let ints =
    [
      integration "anthropic" "Anthropic"
        [ oauth_method "oauth1"; key_method ]
        [ cred "c1" "One" None; cred "c0" "Zero" None; env_conn "ENVK" ];
      integration "claude-agent" "Claude Agent" [ oauth_method "oauth2" ]
        [ cred "c2" "Agent key" (Some "agent@example.com") ];
    ]
  in
  let s = { (empty_scripts ints) with snapshot = ints } in
  let t = CE.create (make_env s) in
  let st = { (base_state None) with integrations = ints } in
  let st = CE.handle t st (Tui_app.Connect_account_activate "c0") in
  step s t st "act17-ok";
  let s =
    {
      (empty_scripts ints) with
      snapshot = ints;
      activate_scripts = [ ("c1", Error "activate denied") ];
    }
  in
  let t = CE.create (make_env s) in
  let st = { (base_state None) with integrations = ints } in
  let st = CE.handle t st (Tui_app.Connect_account_activate "c1") in
  step s t st "act17-err";
  let st = CE.handle t st (Tui_app.Connect_account_activate "ghost") in
  step s t st "act17-ghost";

  (* 18 rename *)
  let s = empty_scripts (base_integrations ()) in
  let t = CE.create (make_env s) in
  let st = base_state None in
  let st = CE.handle t st (Tui_app.Connect_account_rename ("c1", "New label")) in
  step s t st "ren18-ok";
  let s =
    {
      (empty_scripts (base_integrations ())) with
      rename_scripts = [ ("c1", Error "rename denied") ];
    }
  in
  let t = CE.create (make_env s) in
  let st = base_state None in
  let st = CE.handle t st (Tui_app.Connect_account_rename ("c1", "New label")) in
  step s t st "ren18-err";
  let st = CE.handle t st (Tui_app.Connect_account_rename ("ghost", "X")) in
  step s t st "ren18-ghost";

  (* 19 delete *)
  let s = empty_scripts (base_integrations ()) in
  let t = CE.create (make_env s) in
  let st = base_state None in
  let st = CE.handle t st (Tui_app.Connect_account_delete "c2") in
  step s t st "del19-signout";
  let s = empty_scripts (base_integrations ()) in
  let t = CE.create (make_env s) in
  let st = base_state None in
  let st = CE.handle t st (Tui_app.Connect_account_delete "c1") in
  step s t st "del19-reopen";
  let ints =
    [ integration "anthropic" "Anthropic" [ key_method ] [ cred "c1" "One" None ] ]
  in
  let s = { (empty_scripts ints) with snapshot = ints } in
  let t = CE.create (make_env s) in
  let st = { (base_state None) with integrations = ints } in
  let st = CE.handle t st (Tui_app.Connect_account_delete "c1") in
  step s t st "del19-disconnect";
  let s =
    {
      (empty_scripts (base_integrations ())) with
      remove_scripts = [ ("c1", Error "remove denied") ];
    }
  in
  let t = CE.create (make_env s) in
  let st = base_state None in
  let st = CE.handle t st (Tui_app.Connect_account_delete "c1") in
  step s t st "del19-err";

  (* 20 unknown method / env method / oauth connect err *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      oauth_connect_scripts =
        [ (("anthropic", "nope"), Ok (auth_attempt "con9" "auto" false 10000)) ];
    }
  in
  let t = CE.create (make_env s) in
  let st =
    base_state
      (Some
         (Tui_app.Connect_oauth
            { integration_id = "anthropic"; title = "Sign in"; attempt = None; message = "" }))
  in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("anthropic", "nope")) in
  step s t st "unk20-method";
  let s = empty_scripts (base_integrations ()) in
  let t = CE.create (make_env s) in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("anthropic", "env")) in
  step s t st "unk20-env";
  let s =
    {
      (empty_scripts (base_integrations ())) with
      oauth_connect_scripts = [ (("anthropic", "oauth1"), Error "oauth down") ];
    }
  in
  let t = CE.create (make_env s) in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("anthropic", "oauth1")) in
  step s t st "unk20-oauth-err";

  (* 21 on_connected variants *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      key_scripts = [ ("anthropic", Some ("c9", "Work", None), Ok ()) ];
      on_connected = picker "picker";
    }
  in
  let t = CE.create (make_env s) in
  let st = base_state (Some (Tui_app.Connect_key (prompt "anthropic" "API key"))) in
  let st = CE.handle t st (Tui_app.Connect_key_submit ("anthropic", "sk")) in
  step s t st "oc21-env-picker";
  let s =
    {
      (empty_scripts (base_integrations ())) with
      key_scripts = [ ("anthropic", Some ("c9", "Work", None), Ok ()) ];
      on_connected = picker "picker";
    }
  in
  let t = CE.create (make_env s) in
  CE.set_on_connected t None;
  let st = base_state (Some (Tui_app.Connect_key (prompt "anthropic" "API key"))) in
  let st = CE.handle t st (Tui_app.Connect_key_submit ("anthropic", "sk")) in
  step s t st "oc21-override-none";
  let s =
    {
      (empty_scripts (base_integrations ())) with
      key_scripts = [ ("anthropic", Some ("c9", "Work", None), Ok ()) ];
    }
  in
  let t = CE.create (make_env s) in
  CE.set_on_connected t (picker "mcp");
  let st = base_state (Some (Tui_app.Connect_key (prompt "anthropic" "API key"))) in
  let st = CE.handle t st (Tui_app.Connect_key_submit ("anthropic", "sk")) in
  step s t st "oc21-override-picker";

  (* 22 toast prefix edges + ghost integration *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      key_scripts =
        [
          ("anthropic", Some ("c9", "Anth", None), Ok ());
          ("ghost", Some ("cg", "Ghosty", None), Ok ());
        ];
    }
  in
  let t = CE.create (make_env s) in
  let st = base_state (Some (Tui_app.Connect_key (prompt "anthropic" "API key"))) in
  let st = CE.handle t st (Tui_app.Connect_key_submit ("anthropic", "sk")) in
  step s t st "toast22-short-label";
  let st = CE.handle t st (Tui_app.Connect_key_submit ("ghost", "sk")) in
  step s t st "toast22-ghost";

  (* 23 poll/complete without pending; other action *)
  let s = empty_scripts (base_integrations ()) in
  let t = CE.create (make_env s) in
  let st = base_state None in
  let st, keep = CE.poll t st in
  Printf.printf "S idle23-poll keep=%b\n" keep;
  step s t st "idle23-poll";
  let st = CE.handle t st (Tui_app.Connect_oauth_complete ("anthropic", "x")) in
  step s t st "idle23-complete";
  let st = CE.handle t st Tui_app.Other_action in
  step s t st "idle23-other";

  (* 24 methods view attempt no-op + members choices *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      oauth_connect_scripts =
        [ (("anthropic", "oauth2"), Ok (auth_attempt "con10" "auto" false 10000)) ];
      oauth_queues = [ ("con10", ref [ Ok Auth_login.Complete ]) ];
      oauth_adds = [ ("con10", Some ("c9", "Membery", None)) ];
    }
  in
  let t = CE.create (make_env s) in
  let st = base_state (Some (Tui_app.Connect_methods { integration_id = "anthropic" })) in
  let st = CE.handle t st (Tui_app.Connect_method_selected ("anthropic", "oauth2")) in
  step s t st "mem24-start";
  let st, _ = CE.poll t st in
  step s t st "mem24-poll";

  (* 25 key err in oauth view (set_connect_error no-op) *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      key_scripts = [ ("anthropic", None, Error "bad key") ];
    }
  in
  let t = CE.create (make_env s) in
  let st =
    base_state
      (Some
         (Tui_app.Connect_oauth
            { integration_id = "anthropic"; title = "Sign in"; attempt = None; message = "" }))
  in
  let st = CE.handle t st (Tui_app.Connect_key_submit ("anthropic", "sk")) in
  step s t st "key25-err-oauthview";

  (* 26 form answer oauth (answer forwarded) *)
  let s =
    {
      (empty_scripts (base_integrations ())) with
      oauth_connect_scripts =
        [ (("anthropic", "oauth1"), Ok (auth_attempt "con11" "auto" false 10000)) ];
    }
  in
  let t = CE.create (make_env s) in
  let st =
    base_state
      (Some
         (Tui_app.Connect_oauth
            { integration_id = "anthropic"; title = "Sign in"; attempt = None; message = "" }))
  in
  let st =
    CE.handle t st
      (Tui_app.Connect_form_answer
         ("anthropic", "oauth1", [ ("scope", Json.String "all") ]))
  in
  step s t st "form26-oauth-answer"
