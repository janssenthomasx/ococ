(* Connect subviews pixel layer + legacy variant + app flow
   (component/dialog-integration.tsx, ui/dialog.tsx legacyFooter,
   ui/dialog-select.tsx legacy rows, ui/dialog-prompt.tsx legacy). *)

open Ocaml_opencode_lib

let theme = Tui_theme.default

let render ~width ~height img =
  Tui_notty.render_to_string ~width ~height img

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let credential id label ?status () =
  Auth_models.Credential_connection
    { id; label; method_name = "oauth"; status; identity = None }

let anthropic =
  Connect.integration ~id:"anthropic" ~name:"Anthropic"
    ~methods:
      [
        Auth_login.OAuth_method
          { id = "browser"; label = "Sign in with Claude"; form = None };
        Auth_login.Key_method { label = None; form = None };
      ]
    ~connections:
      [
        credential "cred-1" "alice@example.com" ();
        credential "cred-2" "bob@example.com"
          ~status:{ Auth_models.message = "needs_auth"; url = None }
          ();
      ]
    ()

let openai =
  Connect.integration ~id:"openai" ~name:"OpenAI"
    ~methods:
      [ Auth_login.Key_method { label = Some "OpenAI API key"; form = None } ]
    ~connections:[] ()

let integrations = [ anthropic; openai ]

let () =
  (* --- main list: gutter check + sign-in footer warning --- *)
  let dialog = Connect.dialog ~theme integrations in
  let img = Tui_pixel.select_image ~theme ~width:80 ~height:40 dialog in
  let text = render ~width:80 ~height:40 img in
  assert (contains text "Connect an integration");
  assert (contains text "Popular");
  assert (contains text "Anthropic");
  assert (contains text "2 connections");

  (* --- accounts: add + sorted accounts + footer actions --- *)
  let members = Connect.members anthropic integrations in
  let choices = Connect.choices members in
  let accounts =
    Connect.accounts_dialog ~theme ~new_designs:true members choices
  in
  let text =
    render ~width:80 ~height:40
      (Tui_pixel.select_image ~theme ~width:80 ~height:40 accounts)
  in
  assert (contains text "Add account");
  assert (contains text "Connected accounts");
  assert (contains text "alice@example.com");
  (* rename/remove hidden while "add" is selected *)
  assert (not (contains text "remove account"));
  let accounts =
    Connect.accounts_dialog ~theme ~new_designs:true
      ~selected:"cred-1" members choices
  in
  let text =
    render ~width:80 ~height:40
      (Tui_pixel.select_image ~theme ~width:80 ~height:40 accounts)
  in
  assert (contains text "rename");
  assert (contains text "remove account");
  assert (contains text "ctrl+d");
  (* legacy: delete wording, plain footer, no band *)
  let accounts_legacy =
    Connect.accounts_dialog ~theme ~new_designs:false
      ~selected:"cred-1" members choices
  in
  let legacy_text =
    render ~width:80 ~height:40
      (Tui_pixel.select_image ~new_designs:false ~theme ~width:80
         ~height:40 accounts_legacy)
  in
  assert (contains legacy_text "delete");
  assert (not (contains legacy_text "remove account"));
  (* delete-confirm row title *)
  let confirming =
    Connect.accounts_dialog ~theme ~new_designs:true
      ~selected:"cred-1" ~deleting:"cred-1" members choices
  in
  let text =
    render ~width:80 ~height:40
      (Tui_pixel.select_image ~theme ~width:80 ~height:40 confirming)
  in
  assert (contains text "again to confirm");

  (* --- method select: filter only legacy --- *)
  let methods_new =
    Connect.method_dialog ~theme ~new_designs:true anthropic choices
  in
  assert (not methods_new.render_filter);
  let methods_legacy =
    Connect.method_dialog ~theme ~new_designs:false anthropic choices
  in
  assert methods_legacy.render_filter;
  let text =
    render ~width:80 ~height:40
      (Tui_pixel.select_image ~theme ~width:80 ~height:40 methods_new)
  in
  assert (contains text "Connect Anthropic");
  assert (contains text "Sign in with Claude");
  assert (contains text "API key");

  (* --- OAuth view: band copy/open vs legacy open o / copy c --- *)
  let attempt : Connect.attempt =
    {
      attempt_id = "att-1";
      url = "https://example.com/oauth/authorize?code=xyz";
      instructions = "Enter code: R283-GOUEO";
      notice = None;
      mode = `Auto;
      paste = false;
      expires_ms = 0;
    }
  in
  let oauth_new =
    Tui_pixel.connect_oauth_view_image ~theme ~width:80 ~height:40
      ~title:"Sign in with Claude" ~url:attempt.url
      ~instructions:attempt.instructions
      ~message:Connect.waiting_authorization ~copy_title:"copy code"
      ~can_copy:true ~can_open:true ()
  in
  let text = render ~width:80 ~height:40 oauth_new in
  assert (contains text "copy code");
  assert (contains text "open link");
  assert (contains text "Waiting for authorization");
  let oauth_legacy =
    Tui_pixel.connect_oauth_view_image ~new_designs:false ~theme
      ~width:80 ~height:40 ~title:"Sign in with Claude" ~url:attempt.url
      ~instructions:attempt.instructions
      ~message:Connect.waiting_authorization ~copy_title:"copy code"
      ~can_copy:true ~can_open:true ()
  in
  let text = render ~width:80 ~height:40 oauth_legacy in
  assert (contains text "open o");
  assert (contains text "copy c");
  assert (not (contains text "open link"));

  (* --- command view: large bleed output + esc close --- *)
  let command =
    Tui_pixel.connect_command_view_image ~theme ~width:100 ~height:40
      ~title:"Login command" ~output:"opening browser\n"
      ~message:Connect.waiting_command ()
  in
  let text = render ~width:100 ~height:40 command in
  assert (contains text "esc close");
  assert (contains text "opening browser");
  assert (contains text "Waiting for command to finish");

  (* --- key prompt: error description; legacy submit footer --- *)
  let key_new =
    Tui_pixel.connect_key_image ~theme ~width:80 ~height:40
      ~title:"Connect OpenAI" ~error:"Invalid API key" ~value:"sk-"
      ~cursor:3 ()
  in
  let text = render ~width:80 ~height:40 key_new in
  assert (contains text "Invalid API key");
  assert (contains text "Submit");
  let key_legacy =
    Tui_pixel.connect_key_image ~new_designs:false ~theme ~width:80
      ~height:40 ~title:"Connect OpenAI" ~value:"" ~cursor:0 ()
  in
  let text = render ~width:80 ~height:40 key_legacy in
  assert (contains text "API key");
  assert (contains text "submit enter");
  assert (not (contains text "Submit"));

  (* --- oauth code / paste prompts --- *)
  let code =
    Tui_pixel.connect_oauth_code_image ~theme ~width:80 ~height:40
      ~title:"Sign in" ~attempt ~value:"" ~cursor:0 ()
  in
  let text = render ~width:80 ~height:40 code in
  assert (contains text "Authorization code");
  assert (contains text "R283-GOUEO");
  let paste =
    Tui_pixel.connect_oauth_paste_image ~theme ~width:80 ~height:40
      ~title:"Sign in" ~attempt ~value:"" ~cursor:0 ()
  in
  let text = render ~width:80 ~height:40 paste in
  assert (contains text "Redirect URL");
  assert (contains text "copy link");

  (* --- string choice numbered rows + footer --- *)
  let choice =
    Tui_pixel.connect_string_choice_image ~theme ~width:80 ~height:40
      ~title:"Select GitHub deployment type"
      ~rows:[ ("GitHub.com", None); ("GitHub Enterprise", None) ]
      ~selected:0 ~editing:false ~value:"" ~required:true ()
  in
  let text = render ~width:80 ~height:40 choice in
  assert (contains text "1. GitHub.com");
  assert (contains text "2. GitHub Enterprise");
  assert (contains text "3. Type your own answer");
  assert (contains text "confirm");

  (* --- app flow: connect -> accounts -> rename/delete keys --- *)
  let session = Session.create_new ~title:"t" () in
  let tui =
    Tui.create ~model:"m" ~provider:"p" ~directory:"/tmp"
      ~color_enabled:false session
  in
  let state =
    Tui_app.create ~width:80 ~height:40 ~integrations tui
  in
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  assert (Tui_app.dialog_open state);
  let enter = `Key (`ASCII 'M', [ `Ctrl ]) in
  let state = ref state in
  String.iter
    (fun c ->
      let next, _ =
        Tui_app.step_term_event !state (`Key (`ASCII c, []))
      in
      state := next)
    "anthropic";
  let state, action = Tui_app.step_term_event !state enter in
  assert (action = Tui_app.Continue);
  (match state.Tui_app.connect_view with
   | Some (Tui_app.Connect_accounts _) -> ()
   | _ -> assert false);
  let text =
    render ~width:80 ~height:40 (Tui_app.image_of_state state)
  in
  assert (contains text "Add account");
  (* down to alice, ctrl+d arms, ctrl+d again deletes *)
  let down = `Key (`Arrow `Down, []) in
  let state, _ = Tui_app.step_term_event state down in
  let ctrl_d = `Key (`ASCII 'D', [ `Ctrl ]) in
  let state, action = Tui_app.step_term_event state ctrl_d in
  assert (action = Tui_app.Continue);
  let text =
    render ~width:80 ~height:40 (Tui_app.image_of_state state)
  in
  assert (contains text "again to confirm");
  let _state, action = Tui_app.step_term_event state ctrl_d in
  assert (action = Tui_app.Connect_account_delete "cred-1");

  (* --- app flow: single key method -> key prompt -> submit --- *)
  let state =
    Tui_app.create ~width:80 ~height:40 ~integrations:[ openai ] tui
  in
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  let state, _ = Tui_app.step_term_event state enter in
  (match state.Tui_app.connect_view with
   | Some (Tui_app.Connect_key _) -> ()
   | _ -> assert false);
  let state = ref state in
  String.iter
    (fun c ->
      let next, _ =
        Tui_app.step_term_event !state (`Key (`ASCII c, []))
      in
      state := next)
    "sk-test";
  let _state, action = Tui_app.step_term_event !state enter in
  assert (action = Tui_app.Connect_key_submit ("openai", "sk-test"));

  (* --- app flow: oauth attempt feed + copy/open keys --- *)
  let oauth_only =
    Connect.integration ~id:"anthropic" ~name:"Anthropic"
      ~methods:
        [
          Auth_login.OAuth_method
            { id = "browser"; label = "Sign in"; form = None };
        ]
      ~connections:[] ()
  in
  let state =
    Tui_app.create ~width:80 ~height:40 ~integrations:[ oauth_only ] tui
  in
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  let state, action = Tui_app.step_term_event state enter in
  assert (
    action = Tui_app.Connect_method_selected ("anthropic", "browser"));
  let state = Tui_app.set_connect_attempt state attempt in
  let _state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'c', []))
  in
  assert (action = Tui_app.Connect_oauth_copy "R283-GOUEO");
  let _state, action = Tui_app.step_term_event state enter in
  assert (action = Tui_app.Connect_oauth_open attempt.url);

  (* --- legacy via experiments config --- *)
  let screens =
    {
      Tui_screens.default_data with
      experiments_config = [ ("new-designs", false) ];
    }
  in
  let state =
    Tui_app.create ~width:80 ~height:40 ~integrations ~screens tui
  in
  assert (not (Tui_app.new_designs state));
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  let state = ref state in
  String.iter
    (fun c ->
      let next, _ =
        Tui_app.step_term_event !state (`Key (`ASCII c, []))
      in
      state := next)
    "anthropic";
  let state, _ = Tui_app.step_term_event !state enter in
  let text =
    render ~width:80 ~height:40 (Tui_app.image_of_state state)
  in
  assert (contains text "Add account");

  print_endline "test_tui_connect2 ok"
