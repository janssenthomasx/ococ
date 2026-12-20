(* Stub of lib/tui_app.ml: only the state surface connect_exec
   touches. Setters are verbatim; the accounts dialog state is
   replaced by the accounts data it displays (Connect.accounts
   over members), matching the SLA mirror. *)

type connect_prompt = {
  cp_integration : string;
  cp_title : string;
  cp_error : string option;
  cp_text : string;
  cp_cursor : int;
}

type connect_form = {
  cf_integration : string;
  cf_method : string;
  cf_title : string;
  cf_answers : (string * Json.t) list;
  cf_done : string list;
  cf_selected : int;
  cf_editing : bool;
  cf_text : string;
  cf_cursor : int;
  cf_error : string option;
  cf_opened : bool;
  cf_opening : bool;
  cf_multi : string list;
  cf_filter : string;
}

type connect_view =
  | Connect_accounts of {
      integration_id : string;
      accounts : Connect.account list;
      deleting : string option;
    }
  | Connect_methods of { integration_id : string }
  | Connect_key of connect_prompt
  | Connect_oauth of {
      integration_id : string;
      title : string;
      attempt : Connect.attempt option;
      message : string;
    }
  | Connect_oauth_code of connect_prompt * Connect.attempt
  | Connect_oauth_paste of connect_prompt * Connect.attempt
  | Connect_command of {
      integration_id : string;
      title : string;
      output : string;
      message : string;
    }
  | Connect_rename_account of {
      integration_id : string;
      credential_id : string;
      text : string;
      cursor : int;
    }
  | Connect_form of connect_form

type action =
  | Connect_key_submit of string * string
  | Connect_account_activate of string
  | Connect_account_rename of string * string
  | Connect_account_delete of string
  | Connect_oauth_open of string
  | Connect_oauth_copy of string
  | Connect_oauth_complete of string * string
  | Connect_form_answer of string * string * (string * Json.t) list
  | Connect_method_selected of string * string
  | Other_action

type state = {
  connect_view : connect_view option;
  integrations : Connect.integration list;
  toast_queue : Tui_screens.toast_queue;
  toast : string option;
  on_connected_log : string list;
}

let set_integrations state integrations = { state with integrations }

let show_toast ?now state toast =
  let now = Option.value now ~default:0.0 in
  {
    state with
    toast_queue = Tui_screens.toast_show ~now_ms:now state.toast_queue toast;
    toast = Some toast.Tui_screens.message;
  }

let close_connect state = { state with connect_view = None }

let set_connect_view state view = { state with connect_view = view }

let set_connect_attempt state attempt =
  match state.connect_view with
  | Some (Connect_oauth { integration_id; title; _ }) ->
      let prompt =
        {
          cp_integration = integration_id;
          cp_title = title;
          cp_error = None;
          cp_text = "";
          cp_cursor = 0;
        }
      in
      if attempt.Connect.mode = `Code then
        set_connect_view state (Some (Connect_oauth_code (prompt, attempt)))
      else if attempt.paste then
        set_connect_view state
          (Some (Connect_oauth_paste (prompt, attempt)))
      else
        set_connect_view state
          (Some
             (Connect_oauth
                {
                  integration_id;
                  title;
                  attempt = Some attempt;
                  message = Connect.waiting_authorization;
                }))
  | _ -> state

let set_connect_command_output state ~output ~message =
  match state.connect_view with
  | Some (Connect_command view) ->
      set_connect_view state
        (Some (Connect_command { view with output; message }))
  | _ -> state

let set_connect_external_opened state opened =
  match state.connect_view with
  | Some (Connect_form form) ->
      set_connect_view state
        (Some
           (Connect_form
              { form with cf_opened = form.cf_opened || opened; cf_opening = false }))
  | _ -> state

let set_connect_error state error =
  match state.connect_view with
  | Some (Connect_key prompt) ->
      set_connect_view state
        (Some (Connect_key { prompt with cp_error = Some error }))
  | Some (Connect_oauth_code (prompt, attempt)) ->
      set_connect_view state
        (Some
           (Connect_oauth_code
              ({ prompt with cp_error = Some error }, attempt)))
  | Some (Connect_oauth_paste (prompt, attempt)) ->
      set_connect_view state
        (Some
           (Connect_oauth_paste
              ({ prompt with cp_error = Some error }, attempt)))
  | _ -> state

let open_connect_accounts state integration =
  let members = Connect.members integration state.integrations in
  let accounts = Connect.accounts members in
  set_connect_view state
    (Some
       (Connect_accounts
          { integration_id = integration.id; accounts; deleting = None }))
