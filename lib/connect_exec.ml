(* /connect executor: the effects behind dialog-integration.tsx
   (beginKey/beginOAuth/beginExternal/CommandStarting, OAuthAuto /
   CommandPending 500ms polling, OAuthCode/OAuthAuto paste
   completion, manageConnections activate/rename/delete,
   connected() toast + sync). Tui_app stays pure and emits
   actions; this module performs them through the same
   Auth_login.client the CLI auth flow uses (console device flow,
   Oauth_exec providers, command attempts) and feeds attempts,
   command output and errors back through the set_connect_*
   setters. The wiring loop calls [poll] on a 500ms wake while
   [polling] holds; closing the subview cancels the attempt
   (onCleanup), a settled attempt is not cancelled. *)

type env = {
  client : Auth_login.client;
  integrations : unit -> Connect.integration list;
  open_url : string -> (unit, string) result;
  copy : string -> bool;
  rename_credential : string -> string -> (unit, string) result;
  remove_credential : string -> (unit, string) result;
  activate_credential : string -> (unit, string) result;
  (* app.tsx provider.connect onConnected -> openAfterSignIn model
     picker; None closes the dialog (connected()). *)
  on_connected : (string -> Tui_app.state -> Tui_app.state) option;
  now_ms : unit -> int;
}

type pending = {
  integration_id : string;
  attempt_id : string;
  expires_ms : int;
  command : bool;
  mode_code : bool; (* OAuthCode: no status poll, complete settles *)
}

type t = {
  env : env;
  mutable on_connected_override :
    (string -> Tui_app.state -> Tui_app.state) option option;
  mutable pending : pending option;
  mutable answers : (string * string * (string * Json.t) list) option;
  mutable before_ids : string list;
  mutable integration_name : string;
}

let create env =
  {
    env;
    on_connected_override = None;
    pending = None;
    answers = None;
    before_ids = [];
    integration_name = "";
  }

let integrations t = t.env.integrations ()

(* Entry points differ: provider.connect/model dialog return to
   the model picker, MCP sign-in returns to DialogMcp, the prompt
   warning just closes. The caller sets the return per entry. *)
let set_on_connected t on_connected =
  t.on_connected_override <- Some on_connected
let polling t = t.pending <> None

let toast state variant message =
  Tui_app.show_toast state (Tui_screens.toast_make ~variant message)

let toast_error state message =
  toast state Tui_screens.Toast_error message

let refresh t state = Tui_app.set_integrations state (integrations t)

let credential_ids integration =
  Connect.credential_connections integration
  |> List.filter_map (function
       | Auth_models.Credential_connection { id; _ } -> Some id
       | Auth_models.Env_connection _ -> None)

let find_integration t id =
  List.find_opt (fun item -> item.Connect.id = id) (integrations t)

(* connected(): invalidate + sync integration/model/provider
   (here: refresh the integration snapshot the dialog and model
   picker read), toast who signed in, then onConnected or clear. *)
let connected t state integration_id =
  t.pending <- None;
  t.answers <- None;
  let state = refresh t state in
  let updated = find_integration t integration_id in
  let name =
    match updated with
    | Some item -> item.Connect.name
    | None -> t.integration_name
  in
  let message =
    Connect.connected_toast ~integration_name:name
      ~before_ids:t.before_ids ~updated
  in
  let state =
    toast (Tui_app.close_connect state) Tui_screens.Toast_success message
  in
  match
    match t.on_connected_override with
    | Some override -> override
    | None -> t.env.on_connected
  with
  | Some on_connected -> on_connected integration_id state
  | None -> state

let fail_close t state message =
  t.pending <- None;
  toast_error (Tui_app.close_connect state) message

let attempt_of_auth (attempt : Auth_login.attempt) : Connect.attempt =
  {
    Connect.attempt_id = attempt.attempt_id;
    url = attempt.url;
    instructions = attempt.instructions;
    notice = attempt.notice;
    mode = (if attempt.mode = "code" then `Code else `Auto);
    paste = attempt.paste;
    expires_ms = attempt.expires_ms;
  }

(* openMethod dispatch. [answer] is Some when a form was answered
   (even all-skipped), None for a direct method selection. *)
let start_method t state ~integration_id ~method_id ~answer =
  let integration = find_integration t integration_id in
  (match integration with
   | Some item ->
       t.before_ids <- credential_ids item;
       t.integration_name <- item.Connect.name
   | None -> ());
  let method_ =
    match integration with
    | None -> None
    | Some item ->
        let members = Connect.members item (integrations t) in
        Connect.choices members
        |> List.find_opt (fun choice ->
               Connect.method_value choice.Connect.method_ = method_id)
        |> Option.map (fun choice -> choice.Connect.method_)
  in
  match method_ with
  | Some (Auth_login.Key_method _) ->
      (* KeyMethod view is open; stash the form answer for submit. *)
      t.answers <-
        Some (integration_id, method_id, Option.value answer ~default:[]);
      state
  | Some (Auth_login.Command_method _) -> (
      match
        t.env.client.Auth_login.command_connect ~integration_id ~method_id
      with
      | Ok started ->
          t.pending <-
            Some
              {
                integration_id;
                attempt_id = started.command_attempt_id;
                expires_ms = started.command_expires_ms;
                command = true;
                mode_code = false;
              };
          Tui_app.set_connect_command_output state ~output:""
            ~message:Connect.waiting_command
      | Error message -> fail_close t state message)
  | Some (Auth_login.External_method _) -> (
      match
        t.env.client.Auth_login.connect_external ~integration_id ~method_id
          ~answer
      with
      | Ok () -> connected t state integration_id
      | Error message -> fail_close t state message)
  | Some (Auth_login.OAuth_method _) | None -> (
      (* Unknown method ids still go to the client: identity and
         plugin methods may not be in the snapshot list. *)
      match
        t.env.client.Auth_login.oauth_connect ~integration_id ~method_id
          ~answer ~label:None
      with
      | Ok attempt ->
          t.pending <-
            Some
              {
                integration_id;
                attempt_id = attempt.attempt_id;
                expires_ms = attempt.expires_ms;
                command = false;
                mode_code = attempt.mode = "code";
              };
          Tui_app.set_connect_attempt state (attempt_of_auth attempt)
      | Error message -> fail_close t state message)
  | Some (Auth_login.Env_method _) -> state

let reopen_accounts t state integration_id =
  let state = refresh t state in
  match find_integration t integration_id with
  | Some integration -> Tui_app.open_connect_accounts state integration
  | None -> Tui_app.close_connect state

let integration_of_credential t credential_id =
  integrations t
  |> List.find_opt (fun item ->
         List.mem credential_id (credential_ids item))

let handle t state (action : Tui_app.action) =
  match action with
  | Tui_app.Connect_method_selected (integration_id, method_id) ->
      start_method t state ~integration_id ~method_id ~answer:None
  | Tui_app.Connect_form_answer (integration_id, method_id, answers) ->
      start_method t state ~integration_id ~method_id
        ~answer:(Some answers)
  | Tui_app.Connect_key_submit (integration_id, key) -> (
      let answer =
        match t.answers with
        | Some (id, _method, answers) when id = integration_id ->
            Some answers
        | _ -> None
      in
      (match find_integration t integration_id with
       | Some item ->
           t.before_ids <- credential_ids item;
           t.integration_name <- item.Connect.name
       | None -> ());
      match
        t.env.client.Auth_login.connect_key ~integration_id ~key ~answer
      with
      | Ok () -> connected t state integration_id
      | Error message -> Tui_app.set_connect_error state message)
  | Tui_app.Connect_oauth_complete (integration_id, code) -> (
      match t.pending with
      | None -> state
      | Some pending -> (
          match
            t.env.client.Auth_login.oauth_complete ~integration_id
              ~attempt_id:pending.attempt_id ~code
          with
          | Ok () ->
              if pending.mode_code then connected t state integration_id
              else state (* paste: the poll settles *)
          | Error message -> Tui_app.set_connect_error state message))
  | Tui_app.Connect_oauth_open url -> (
      let in_form =
        match state.Tui_app.connect_view with
        | Some (Tui_app.Connect_form _) -> true
        | _ -> false
      in
      let in_accounts =
        match state.Tui_app.connect_view with
        | Some (Tui_app.Connect_accounts _) -> true
        | _ -> false
      in
      match t.env.open_url url with
      | Ok () ->
          if in_form then Tui_app.set_connect_external_opened state true
          else state
      | Error message ->
          if in_form then
            (* externalAnswer: opened stays false, retry offered *)
            Tui_app.set_connect_external_opened state false
          else if in_accounts then toast_error state message
          else toast_error state Connect.could_not_open_browser)
  | Tui_app.Connect_oauth_copy value ->
      if t.env.copy value then
        toast state Tui_screens.Toast_info Connect.copied_to_clipboard
      else toast_error state "Failed to copy to clipboard"
  | Tui_app.Connect_account_activate credential_id -> (
      let integration_id =
        Option.map
          (fun item -> item.Connect.id)
          (integration_of_credential t credential_id)
      in
      match t.env.activate_credential credential_id with
      | Ok () -> (
          match integration_id with
          | Some id -> reopen_accounts t state id
          | None -> refresh t state)
      | Error message -> toast_error state message)
  | Tui_app.Connect_account_rename (credential_id, label) -> (
      let integration = integration_of_credential t credential_id in
      match t.env.rename_credential credential_id label with
      | Ok () -> (
          match integration with
          | Some item -> reopen_accounts t state item.Connect.id
          | None -> refresh t state)
      | Error message ->
          let state = toast_error state message in
          (match integration with
           | Some item ->
               Tui_app.set_connect_view state
                 (Some
                    (Tui_app.Connect_rename_account
                       {
                         integration_id = item.Connect.id;
                         credential_id;
                         text = label;
                         cursor = String.length label;
                       }))
           | None -> state))
  | Tui_app.Connect_account_delete credential_id -> (
      let integration = integration_of_credential t credential_id in
      let identity, count, name =
        match integration with
        | Some item ->
            let members = Connect.members item (integrations t) in
            let accounts = Connect.accounts members in
            let identity =
              match
                List.find_opt
                  (fun account ->
                    account.Connect.credential_id = credential_id)
                  accounts
              with
              | Some account -> account.Connect.identity
              | None -> None
            in
            (identity, List.length accounts, item.Connect.name)
        | None -> (None, 0, "")
      in
      match t.env.remove_credential credential_id with
      | Ok () ->
          if count <= 1 then
            toast
              (refresh t (Tui_app.close_connect state))
              Tui_screens.Toast_success
              (Connect.disconnected_toast ~integration_name:name ~identity)
          else (
            match integration with
            | Some item -> reopen_accounts t state item.Connect.id
            | None -> refresh t state)
      | Error message -> (
          let state = toast_error state message in
          match integration with
          | Some item -> reopen_accounts t state item.Connect.id
          | None -> state))
  | _ -> state

let cancel t pending =
  if pending.command then
    t.env.client.Auth_login.command_cancel
      ~integration_id:pending.integration_id
      ~attempt_id:pending.attempt_id
  else
    t.env.client.Auth_login.oauth_cancel
      ~integration_id:pending.integration_id
      ~attempt_id:pending.attempt_id

let is_not_found message =
  let lower = String.lowercase_ascii message in
  let contains needle =
    let nlen = String.length needle and hlen = String.length lower in
    let rec go i =
      i + nlen <= hlen
      && (String.sub lower i nlen = needle || go (i + 1))
    in
    go 0
  in
  contains "integrationnotfound" || contains "integration not found"

(* One 500ms poll tick. Returns the next state and whether the
   wiring loop should keep waking. *)
let poll t state =
  match t.pending with
  | None -> (state, false)
  | Some pending ->
      if state.Tui_app.connect_view = None then (
        (* dialog closed under the attempt: onCleanup cancels *)
        cancel t pending;
        t.pending <- None;
        (state, false))
      else if pending.mode_code then (state, true)
      else if pending.command then
        match
          t.env.client.Auth_login.command_status
            ~integration_id:pending.integration_id
            ~attempt_id:pending.attempt_id
        with
        | Ok (Auth_login.Command_pending output) ->
            ( Tui_app.set_connect_command_output state
                ~output:(Option.value output ~default:"")
                ~message:Connect.waiting_command,
              true )
        | Ok Auth_login.Command_complete ->
            (connected t state pending.integration_id, false)
        | Ok (Auth_login.Command_failed message) ->
            (fail_close t state message, false)
        | Ok Auth_login.Command_expired ->
            (fail_close t state Connect.authentication_expired, false)
        | Error message ->
            if is_not_found message && t.env.now_ms () < pending.expires_ms
            then (state, true)
            else (
              cancel t pending;
              (fail_close t state message, false))
      else
        match
          t.env.client.Auth_login.oauth_status
            ~integration_id:pending.integration_id
            ~attempt_id:pending.attempt_id
        with
        | Ok Auth_login.Pending -> (state, true)
        | Ok Auth_login.Complete ->
            (connected t state pending.integration_id, false)
        | Ok (Auth_login.Failed message) ->
            (fail_close t state message, false)
        | Ok Auth_login.Expired ->
            (fail_close t state Connect.authorization_expired, false)
        | Error message ->
            if is_not_found message && t.env.now_ms () < pending.expires_ms
            then (state, true)
            else (
              cancel t pending;
              (fail_close t state message, false))
