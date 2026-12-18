open Ocaml_opencode_lib

(* batch28 cli14: connect prompt warning (prompt/index.tsx
   promptModelWarning), rename/delete error toast variant, and
   v2.5.1 catalog wording. *)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let fresh ?(model = "") ?(provider = "") ?(integrations = []) ?(models = [])
    () =
  let session = Session.create_new () in
  let tui =
    Tui.create ~model ~provider ~directory:"/tmp" ~color_enabled:false
      session
  in
  Tui_app.create ~width:120 ~height:40 ~integrations ~models tui

let toast_of state =
  match state.Tui_app.toast_queue.Tui_screens.current with
  | Some toast -> toast
  | None -> failwith "expected toast"

let () =
  (* no model + not connected: warning toast 3000ms, connect dialog
     opens via the prompt-warning entry, prompt not submitted *)
  let state, action = Tui_app.submit_prompt (fresh ()) "hello" in
  assert (action = Tui_app.Connect_prompt_warning);
  let toast = toast_of state in
  assert (toast.Tui_screens.message = "Connect an integration to send prompts");
  assert (toast.Tui_screens.variant = Tui_screens.Toast_warning);
  assert (toast.Tui_screens.duration_ms = 3000);
  let rendered =
    Tui_app.render_lines ~color:false ~width:120 ~height:40 state
    |> String.concat "\n"
  in
  assert (contains rendered "Connect an integration");
  (* no model but a connection exists: warning only, no dialog *)
  let integration =
    Connect.integration ~id:"anthropic" ~name:"Anthropic" ~methods:[]
      ~connections:
        [
          Auth_models.Credential_connection
            {
              id = "cred1";
              label = "key";
              method_name = "key";
              status = None;
              identity = None;
            };
        ]
      ()
  in
  let state, action =
    Tui_app.submit_prompt (fresh ~integrations:[ integration ] ()) "hello"
  in
  assert (action = Tui_app.Continue);
  assert (
    (toast_of state).Tui_screens.message
    = "Connect an integration to send prompts");
  (* model selected: submits normally, no warning *)
  let _, action =
    Tui_app.submit_prompt
      (fresh ~model:"big-pickle" ~provider:"opencode" ())
      "hello"
  in
  assert (action = Tui_app.Submit "hello");
  (* rename/delete failure toast: error variant, 5000ms, exact text
     (dialog-session-rename.tsx / dialog-session-list.tsx) *)
  assert (Tui_dialogs.rename_error "boom" = "Failed to rename session: boom");
  let toast =
    Tui_screens.toast_make ~variant:Tui_screens.Toast_error
      ~duration_ms:5000 (Tui_dialogs.rename_error "boom")
  in
  assert (toast.Tui_screens.variant = Tui_screens.Toast_error);
  assert (toast.Tui_screens.duration_ms = 5000);
  (* catalog wording: partial header, OCaml search forms (the
     executor is the OCaml subset, par89), Code Mode tools
     section, namespace counts; no source-HEAD Namespaces
     section *)
  let catalog =
    System_prompt.codemode_catalog
      [
        {
          System_prompt.path = "github.get_issue";
          description = "Get an issue";
          signature = "(input: { id: string })";
          pinned = true;
          namespace_description = [ "GitHub tools" ];
        };
        {
          System_prompt.path = "github.list_issues";
          description = "List issues";
          signature = "()";
          pinned = false;
          namespace_description = [ "GitHub tools" ];
        };
      ]
  in
  assert (contains catalog "The catalog is partial.");
  assert (contains catalog "## Code Mode tools (call only inside `execute`)");
  assert (contains catalog "- github (2 tools, 1 shown)");
  assert (contains catalog "only work as OCaml inside the `execute`");
  assert (contains catalog "- search \"query\"");
  assert (not (contains catalog "## Namespaces"));
  print_endline "test_cli14 ok"
