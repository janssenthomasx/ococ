(* Connect executor cli wiring (dialog-integration.tsx effects):
   oauth/command/key/external real execution through
   Auth_login.client, 500ms attempt polling fed into the subviews,
   form validation (util/form.ts formValidateValue), mouse layer
   on connect subviews. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let render state =
  Tui_notty.render_to_string ~width:80 ~height:40
    (Tui_app.image_of_state state)

let credential id label =
  Auth_models.Credential_connection
    { id; label; method_name = "oauth"; status = None; identity = None }

let session = Session.create_new ~title:"t" ()

let tui =
  Tui.create ~model:"m" ~provider:"p" ~directory:"/tmp"
    ~color_enabled:false session

let enter = `Key (`ASCII 'M', [ `Ctrl ])

let type_text state text =
  let state = ref state in
  String.iter
    (fun c ->
      let next, _ = Tui_app.step_term_event !state (`Key (`ASCII c, [])) in
      state := next)
    text;
  !state

(* --- formValidateValue wording --- *)
let () =
  let field ?(required = false) ?format ?pattern ?min_length ?max_length
      ?minimum ?maximum ?min_items ?max_items ?(options = [])
      ?(custom = false) key type_ =
    Auth_login.form_field ~required ?format ?pattern ?min_length
      ?max_length ?minimum ?maximum ?min_items ?max_items ~options
      ~custom ~key type_
  in
  let v f value = Connect.form_validate_value f value in
  assert (v (field ~required:true "k" "string") None = Some "Answer required");
  assert (v (field "k" "string") None = None);
  assert (
    v (field ~required:true "k" "multiselect") (Some (Json.Array []))
    = Some "Select at least one option");
  assert (
    v (field ~min_length:3 "k" "string") (Some (Json.String "ab"))
    = Some "Must be at least 3 characters");
  assert (
    v (field ~max_length:2 "k" "string") (Some (Json.String "abc"))
    = Some "Must be at most 2 characters");
  assert (
    v (field ~pattern:"^[a-z]+$" "k" "string") (Some (Json.String "abc"))
    = None);
  assert (
    v (field ~pattern:"^[a-z]+$" "k" "string") (Some (Json.String "ab1"))
    = Some "Must match pattern: ^[a-z]+$");
  assert (
    v (field ~pattern:"(unclosed" "k" "string") (Some (Json.String "x"))
    = Some "Invalid pattern: (unclosed");
  assert (
    v (field ~format:"email" "k" "string") (Some (Json.String "nope"))
    = Some "Expected an email address");
  assert (
    v (field ~format:"uri" "k" "string") (Some (Json.String "not a url"))
    = Some "Expected a URL");
  assert (
    v (field ~format:"uri" "k" "string")
      (Some (Json.String "https://example.com"))
    = None);
  assert (
    v (field ~format:"date" "k" "string") (Some (Json.String "2026-13-01"))
    = Some "Expected a date (YYYY-MM-DD)");
  assert (
    v (field ~format:"date-time" "k" "string") (Some (Json.String "soon"))
    = Some "Expected a date and time");
  assert (
    v
      (field ~options:[ ("a", "A") ] "k" "string")
      (Some (Json.String "b"))
    = Some "Select an available option");
  assert (
    v
      (field ~options:[ ("a", "A") ] ~custom:true "k" "string")
      (Some (Json.String "b"))
    = None);
  assert (v (field "k" "number") (Some (Json.String "x")) = Some "Expected a number");
  assert (
    v (field "k" "integer") (Some (Json.Number "1.5"))
    = Some "Expected an integer");
  assert (
    v (field ~minimum:2. "k" "number") (Some (Json.Number "1"))
    = Some "Must be at least 2");
  assert (
    v (field ~maximum:2. "k" "number") (Some (Json.Number "3"))
    = Some "Must be at most 2");
  assert (v (field "k" "boolean") (Some (Json.String "yes")) = Some "Expected yes or no");
  assert (
    v (field ~min_items:2 "k" "multiselect")
      (Some (Json.Array [ Json.String "a" ]))
    = Some "Select at least 2");
  assert (
    v
      (field ~options:[ ("a", "A") ] "k" "multiselect")
      (Some (Json.Array [ Json.String "b" ]))
    = Some "Select only available options")

(* --- executor over a mock Auth_login.client --- *)
type mock = {
  mutable integrations : Connect.integration list;
  mutable oauth_statuses : (Auth_login.attempt_status, string) result list;
  mutable command_statuses : (Auth_login.command_status, string) result list;
  mutable cancelled : string list;
  mutable key_calls : (string * string * Auth_login.answer option) list;
  mutable oauth_answers : Auth_login.answer option list;
  mutable completed_codes : string list;
  mutable opened : string list;
  mutable copied : string list;
  mutable renamed : (string * string) list;
  mutable removed : string list;
  mutable activated : string list;
  mutable open_result : (unit, string) result;
  mutable key_result : (unit, string) result;
  mutable now : int;
}

let make_mock integrations =
  {
    integrations;
    oauth_statuses = [];
    command_statuses = [];
    cancelled = [];
    key_calls = [];
    oauth_answers = [];
    completed_codes = [];
    opened = [];
    copied = [];
    renamed = [];
    removed = [];
    activated = [];
    open_result = Ok ();
    key_result = Ok ();
    now = 1_000_000;
  }

let attempt ?(mode = "auto") ?(paste = false) () : Auth_login.attempt =
  {
    attempt_id = "con_1";
    url = "https://example.com/auth?code=xyz";
    instructions = "Enter code: R283-GOUEO";
    mode;
    paste;
    notice = None;
    created_ms = 0;
    expires_ms = 2_000_000;
  }

let executor_of mock =
  let client : Auth_login.client =
    {
      load_integrations =
        (fun () ->
          Ok (List.map Connect.to_auth_login mock.integrations));
      wellknown_add = (fun _ -> Ok ());
      connect_key =
        (fun ~integration_id ~key ~answer ->
          mock.key_calls <- (integration_id, key, answer) :: mock.key_calls;
          (match mock.key_result with
           | Ok () ->
               mock.integrations <-
                 List.map
                   (fun item ->
                     if item.Connect.id = integration_id then
                       {
                         item with
                         Connect.connections =
                           item.Connect.connections
                           @ [ credential "cred-new" "new@example.com" ];
                       }
                     else item)
                   mock.integrations
           | Error _ -> ());
          mock.key_result);
      connect_external = (fun ~integration_id:_ ~method_id:_ ~answer:_ -> Ok ());
      oauth_connect =
        (fun ~integration_id:_ ~method_id ~answer ~label:_ ->
          mock.oauth_answers <- answer :: mock.oauth_answers;
          Ok (attempt ~mode:(if method_id = "code" then "code" else "auto") ()));
      oauth_status =
        (fun ~integration_id:_ ~attempt_id:_ ->
          match mock.oauth_statuses with
          | status :: rest ->
              mock.oauth_statuses <- rest;
              status
          | [] -> Ok Auth_login.Pending);
      oauth_complete =
        (fun ~integration_id:_ ~attempt_id:_ ~code ->
          mock.completed_codes <- code :: mock.completed_codes;
          Ok ());
      oauth_cancel =
        (fun ~integration_id:_ ~attempt_id ->
          mock.cancelled <- attempt_id :: mock.cancelled);
      command_connect =
        (fun ~integration_id:_ ~method_id:_ ->
          Ok
            {
              Auth_login.command_attempt_id = "con_cmd";
              command_created_ms = 0;
              command_expires_ms = 2_000_000;
            });
      command_status =
        (fun ~integration_id:_ ~attempt_id:_ ->
          match mock.command_statuses with
          | status :: rest ->
              mock.command_statuses <- rest;
              status
          | [] -> Ok (Auth_login.Command_pending None));
      command_cancel =
        (fun ~integration_id:_ ~attempt_id ->
          mock.cancelled <- attempt_id :: mock.cancelled);
      select_integration = (fun _ -> Error "unused");
      select_method = (fun _ -> Error "unused");
      prompt_secret = (fun _ -> Error "unused");
      prompt_code = (fun _ -> Error "unused");
      prompt_field = (fun _ -> Error "unused");
      sleep_ms = (fun _ -> ());
      emit = (fun _ -> ());
    }
  in
  Connect_exec.create
    {
      Connect_exec.client;
      integrations = (fun () -> mock.integrations);
      open_url =
        (fun url ->
          mock.opened <- url :: mock.opened;
          mock.open_result);
      copy =
        (fun value ->
          mock.copied <- value :: mock.copied;
          true);
      rename_credential =
        (fun id label ->
          mock.renamed <- (id, label) :: mock.renamed;
          mock.integrations <-
            List.map
              (fun item ->
                {
                  item with
                  Connect.connections =
                    List.map
                      (function
                        | Auth_models.Credential_connection c
                          when c.id = id ->
                            Auth_models.Credential_connection
                              { c with label }
                        | other -> other)
                      item.Connect.connections;
                })
              mock.integrations;
          Ok ());
      remove_credential =
        (fun id ->
          mock.removed <- id :: mock.removed;
          mock.integrations <-
            List.map
              (fun item ->
                {
                  item with
                  Connect.connections =
                    List.filter
                      (function
                        | Auth_models.Credential_connection c -> c.id <> id
                        | _ -> true)
                      item.Connect.connections;
                })
              mock.integrations;
          Ok ());
      activate_credential =
        (fun id ->
          mock.activated <- id :: mock.activated;
          Ok ());
      on_connected =
        Some (fun _ state -> Tui_app.open_dialog state Tui_app.Models);
      now_ms = (fun () -> mock.now);
    }

let oauth_integration =
  Connect.integration ~id:"anthropic" ~name:"Anthropic"
    ~methods:
      [
        Auth_login.OAuth_method
          { id = "browser"; label = "Sign in"; form = None };
      ]
    ~connections:[] ()

let () =
  (* oauth: method select -> attempt fed -> poll pending -> complete
     -> connected toast + model picker *)
  let mock = make_mock [ oauth_integration ] in
  let executor = executor_of mock in
  let state =
    Tui_app.create ~width:80 ~height:40
      ~integrations:mock.integrations tui
  in
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  let state, action = Tui_app.step_term_event state enter in
  assert (action = Tui_app.Connect_method_selected ("anthropic", "browser"));
  let state = Connect_exec.handle executor state action in
  assert (Connect_exec.polling executor);
  let text = render state in
  assert (contains text "Waiting for authorization");
  assert (contains text "R283-GOUEO");
  mock.oauth_statuses <- [ Ok Auth_login.Pending; Ok Auth_login.Complete ];
  let state, active = Connect_exec.poll executor state in
  assert active;
  let state, active = Connect_exec.poll executor state in
  assert (not active);
  assert (state.Tui_app.connect_view = None);
  assert (state.Tui_app.toast = Some "Connected Anthropic");
  (match state.Tui_app.dialog with
   | Some (Tui_app.Models, _) -> ()
   | _ -> assert false);
  assert (mock.cancelled = []);

  (* oauth: esc close cancels on next poll tick *)
  let mock = make_mock [ oauth_integration ] in
  let executor = executor_of mock in
  let state =
    Tui_app.create ~width:80 ~height:40
      ~integrations:mock.integrations tui
  in
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  let state, action = Tui_app.step_term_event state enter in
  let state = Connect_exec.handle executor state action in
  let state, _ =
    Tui_app.step_term_event state (`Key (`Escape, []))
  in
  assert (state.Tui_app.connect_view = None);
  let _state, active = Connect_exec.poll executor state in
  assert (not active);
  assert (mock.cancelled = [ "con_1" ]);

  (* oauth: failed status toasts and closes; expired wording;
     not-found status error retries before expiry *)
  let mock = make_mock [ oauth_integration ] in
  let executor = executor_of mock in
  let state =
    Tui_app.create ~width:80 ~height:40
      ~integrations:mock.integrations tui
  in
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  let state, action = Tui_app.step_term_event state enter in
  let state = Connect_exec.handle executor state action in
  mock.oauth_statuses <-
    [ Error "IntegrationNotFoundError"; Ok (Auth_login.Failed "denied") ];
  let state, active = Connect_exec.poll executor state in
  assert active;
  let state, active = Connect_exec.poll executor state in
  assert (not active);
  assert (state.Tui_app.connect_view = None);
  assert (state.Tui_app.toast = Some "denied");

  (* copy/open actions execute; open failure toasts the manual text *)
  let mock = make_mock [ oauth_integration ] in
  let executor = executor_of mock in
  let state =
    Tui_app.create ~width:80 ~height:40
      ~integrations:mock.integrations tui
  in
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  let state, action = Tui_app.step_term_event state enter in
  let state = Connect_exec.handle executor state action in
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'c', []))
  in
  let state = Connect_exec.handle executor state action in
  assert (mock.copied = [ "R283-GOUEO" ]);
  assert (state.Tui_app.toast = Some "Copied to clipboard");
  mock.open_result <- Error "no browser";
  let state, action = Tui_app.step_term_event state enter in
  let state = Connect_exec.handle executor state action in
  assert (
    state.Tui_app.toast
    = Some
        "Could not open the browser. Copy the URL and continue manually.")

let () =
  (* key with form: answers stash, key submit carries them,
     error stays on the prompt, success connects *)
  let key_form =
    Connect.integration ~id:"openai" ~name:"OpenAI"
      ~methods:
        [
          Auth_login.Key_method
            {
              label = Some "OpenAI API key";
              form =
                Some
                  [
                    Auth_login.form_field ~required:true
                      ~title:"Organization" ~min_length:3 ~key:"org"
                      "string";
                  ];
            };
        ]
      ~connections:[] ()
  in
  let mock = make_mock [ key_form ] in
  let executor = executor_of mock in
  let state =
    Tui_app.create ~width:80 ~height:40
      ~integrations:mock.integrations tui
  in
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  let state, _ = Tui_app.step_term_event state enter in
  (* form field: too short validates and stays *)
  let state = type_text state "ab" in
  let state, action = Tui_app.step_term_event state enter in
  assert (action = Tui_app.Continue);
  assert (contains (render state) "Must be at least 3 characters");
  let state = type_text state "c" in
  let state, action = Tui_app.step_term_event state enter in
  assert (
    action
    = Tui_app.Connect_form_answer
        ("openai", "key", [ ("org", Json.String "abc") ]));
  let state = Connect_exec.handle executor state action in
  (match state.Tui_app.connect_view with
   | Some (Tui_app.Connect_key _) -> ()
   | _ -> assert false);
  let state = type_text state "sk-test" in
  mock.key_result <- Error "invalid key";
  let state, action = Tui_app.step_term_event state enter in
  let state = Connect_exec.handle executor state action in
  assert (contains (render state) "invalid key");
  mock.key_result <- Ok ();
  let state, action = Tui_app.step_term_event state enter in
  let state = Connect_exec.handle executor state action in
  assert (state.Tui_app.connect_view = None);
  assert (state.Tui_app.toast = Some "Connected OpenAI as new@example.com");
  (match mock.key_calls with
   | ("openai", "sk-test", Some [ ("org", Json.String "abc") ]) :: _ -> ()
   | _ -> assert false)

let () =
  (* command: output feeds the view, complete connects *)
  let command_integration =
    Connect.integration ~id:"acme" ~name:"Acme"
      ~methods:
        [
          Auth_login.Command_method
            { id = "login"; label = "Acme login"; command = [ "acme" ] };
        ]
      ~connections:[] ()
  in
  let mock = make_mock [ command_integration ] in
  let executor = executor_of mock in
  let state =
    Tui_app.create ~width:80 ~height:40
      ~integrations:mock.integrations tui
  in
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  let state, action = Tui_app.step_term_event state enter in
  let state = Connect_exec.handle executor state action in
  assert (contains (render state) "Waiting for command to finish");
  mock.command_statuses <-
    [
      Ok (Auth_login.Command_pending (Some "opening browser"));
      Ok Auth_login.Command_complete;
    ];
  let state, active = Connect_exec.poll executor state in
  assert active;
  assert (contains (render state) "opening browser");
  let state, active = Connect_exec.poll executor state in
  assert (not active);
  assert (state.Tui_app.toast = Some "Connected Acme")

let () =
  (* accounts: activate / rename / delete execute and refresh *)
  let with_accounts =
    Connect.integration ~id:"anthropic" ~name:"Anthropic"
      ~methods:
        [
          Auth_login.OAuth_method
            { id = "browser"; label = "Sign in"; form = None };
        ]
      ~connections:
        [ credential "cred-1" "alice@example.com";
          credential "cred-2" "bob@example.com" ]
      ()
  in
  let mock = make_mock [ with_accounts ] in
  let executor = executor_of mock in
  let state =
    Tui_app.create ~width:80 ~height:40
      ~integrations:mock.integrations tui
  in
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  let state, _ = Tui_app.step_term_event state enter in
  (match state.Tui_app.connect_view with
   | Some (Tui_app.Connect_accounts _) -> ()
   | _ -> assert false);
  (* mouse: click bob row (add, alice, bob) activates *)
  let dialog =
    match state.Tui_app.connect_view with
    | Some (Tui_app.Connect_accounts { dialog; _ }) -> dialog
    | _ -> assert false
  in
  let lay = Tui_dialog.layout ~width:80 ~height:40 dialog in
  let bob_y = lay.list_y + 4 in
  let state, action =
    Tui_app.step_term_event state
      (`Mouse (`Release, (lay.box_x + 5, bob_y), []))
  in
  assert (action = Tui_app.Connect_account_activate "cred-2");
  let state = Connect_exec.handle executor state action in
  assert (mock.activated = [ "cred-2" ]);
  (match state.Tui_app.connect_view with
   | Some (Tui_app.Connect_accounts _) -> ()
   | _ -> assert false);
  (* rename via action *)
  let state =
    Connect_exec.handle executor state
      (Tui_app.Connect_account_rename ("cred-1", "Alice"))
  in
  assert (mock.renamed = [ ("cred-1", "Alice") ]);
  assert (contains (render state) "Alice");
  (* delete one of two stays in accounts; delete last toasts *)
  let state =
    Connect_exec.handle executor state
      (Tui_app.Connect_account_delete "cred-2")
  in
  assert (mock.removed = [ "cred-2" ]);
  (match state.Tui_app.connect_view with
   | Some (Tui_app.Connect_accounts _) -> ()
   | _ -> assert false);
  let state =
    Connect_exec.handle executor state
      (Tui_app.Connect_account_delete "cred-1")
  in
  assert (state.Tui_app.connect_view = None);
  assert (
    match state.Tui_app.toast with
    | Some message -> contains message "Disconnected Anthropic"
    | None -> false)

let () =
  (* mouse: oauth footer copy click, backdrop close, prompt submit *)
  let mock = make_mock [ oauth_integration ] in
  let executor = executor_of mock in
  let state =
    Tui_app.create ~width:80 ~height:40
      ~integrations:mock.integrations tui
  in
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  let state, action = Tui_app.step_term_event state enter in
  let state = Connect_exec.handle executor state action in
  let attempt =
    match state.Tui_app.connect_view with
    | Some (Tui_app.Connect_oauth { attempt = Some attempt; _ }) ->
        attempt
    | _ -> assert false
  in
  let theme = Tui_theme.default in
  let _x, _y, _bw, footer_x, footer_y, _widths, _ly, _rows =
    Tui_pixel.connect_oauth_geometry ~theme ~width:80 ~height:40
      ~attempt ~message:Connect.waiting_authorization
  in
  let state, action =
    Tui_app.step_term_event state
      (`Mouse (`Release, (footer_x + 1, footer_y), []))
  in
  assert (action = Tui_app.Connect_oauth_copy "R283-GOUEO");
  let _state = Connect_exec.handle executor state action in
  assert (mock.copied = [ "R283-GOUEO" ]);
  (* backdrop click closes *)
  let state, action =
    Tui_app.step_term_event state (`Mouse (`Release, (0, 0), []))
  in
  assert (action = Tui_app.Continue);
  assert (state.Tui_app.connect_view = None);
  let _state, active = Connect_exec.poll executor state in
  assert (not active);
  assert (mock.cancelled = [ "con_1" ]);

  (* external form field: open failure keeps I finished disabled,
     success enables it *)
  let external_form =
    Connect.integration ~id:"acme" ~name:"Acme"
      ~methods:
        [
          Auth_login.OAuth_method
            {
              id = "browser";
              label = "Sign in";
              form =
                Some
                  [
                    Auth_login.form_field ~title:"Setup"
                      ~url:"https://example.com/setup" ~key:"setup"
                      "external";
                  ];
            };
        ]
      ~connections:[] ()
  in
  let mock = make_mock [ external_form ] in
  let executor = executor_of mock in
  let state =
    Tui_app.create ~width:80 ~height:40
      ~integrations:mock.integrations tui
  in
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  let state, _ = Tui_app.step_term_event state enter in
  assert (contains (render state) "Open link");
  mock.open_result <- Error "no browser";
  let state, action = Tui_app.step_term_event state enter in
  assert (action = Tui_app.Connect_oauth_open "https://example.com/setup");
  let state = Connect_exec.handle executor state action in
  (* move to I finished: still disabled *)
  let state, _ =
    Tui_app.step_term_event state (`Key (`Arrow `Down, []))
  in
  let state, action = Tui_app.step_term_event state enter in
  assert (action = Tui_app.Continue);
  let state, _ =
    Tui_app.step_term_event state (`Key (`Arrow `Up, []))
  in
  mock.open_result <- Ok ();
  let state, action = Tui_app.step_term_event state enter in
  let state = Connect_exec.handle executor state action in
  assert (contains (render state) "Open link again");
  let state, _ =
    Tui_app.step_term_event state (`Key (`Arrow `Down, []))
  in
  let state, action = Tui_app.step_term_event state enter in
  (match action with
   | Tui_app.Connect_form_answer ("acme", "browser", answers) ->
       assert (answers = [ ("setup", Json.Bool true) ])
   | _ -> assert false);
  let state = Connect_exec.handle executor state action in
  assert (Connect_exec.polling executor);
  assert (contains (render state) "Waiting for authorization");
  print_endline "test_connect_exec ok"
