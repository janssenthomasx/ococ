(* /connect logic fixes vs dialog-integration.tsx / dialog-model.tsx:
   Search placeholder, method values span members without collision,
   renderFilter=false ignores typing, builtin key forms survive,
   openAfterSignIn filters to the connected integration. *)

open Ocaml_opencode_lib

let integration id name methods =
  Connect.integration ~id ~name ~methods ~connections:[] ()

let key label = Auth_login.Key_method { label; form = None }

let () =
  (* list dialog placeholder is DialogSelect's default Search *)
  let anthropic =
    integration "anthropic" "Anthropic" [ key None ]
  in
  let claude_agent =
    integration "claude-agent" "Claude Agent"
      [
        Auth_login.External_method
          { id = "claude-login"; label = "Claude Agent"; form = None };
        key (Some "Agent key");
      ]
  in
  let list = [ anthropic; claude_agent ] in
  let dialog = Connect.dialog list in
  assert (dialog.Tui_dialog.title_placeholder = "Search");
  (* method values carry the integration id: two key methods across
     members stay distinct choices *)
  let members = Connect.members anthropic list in
  let choices = Connect.choices members in
  let method_dialog =
    Connect.method_dialog ~new_designs:true anthropic choices
  in
  let values =
    List.map
      (fun (item : Tui_dialog.item) -> item.value)
      method_dialog.Tui_dialog.options
  in
  assert (List.mem "anthropic\nkey" values);
  assert (List.mem "claude-agent\nkey" values);
  assert (List.mem "claude-agent\nclaude-login" values);
  (* renderFilter=false (new designs method select): typing does
     not filter the list away *)
  let dialog, _ = Tui_dialog.step method_dialog (Tui_dialog.Char "z") in
  assert (dialog.Tui_dialog.filter = "");
  assert (List.length (Tui_dialog.visible_options dialog) = 3);
  (* builtin key forms: cloudflare account field, snowflake
     account form on the key method *)
  let builtin =
    Connect.builtin_integrations ~connections_of:(fun _ -> [])
  in
  let form_of id =
    let item =
      List.find (fun (item : Connect.integration) -> item.id = id) builtin
    in
    List.find_map
      (function
        | Auth_login.Key_method { form; _ } -> form | _ -> None)
      item.methods
  in
  (match form_of "cloudflare-workers-ai" with
   | Some fields ->
       assert (
         List.exists
           (fun (field : Auth_login.form_field) ->
             field.key = "accountId" && field.required)
           fields)
   | None -> assert false);
  (match form_of "snowflake-cortex" with
   | Some fields ->
       assert (
         List.exists
           (fun (field : Auth_login.form_field) -> field.key = "account")
           fields)
   | None -> assert false);
  (* openAfterSignIn: picker filtered to the connected
     integration, google-ai-plan preset selects its model *)
  let model provider_id model_id : Tui_dialog.model_entry =
    {
      provider_id;
      provider_name = provider_id;
      model_id;
      name = model_id;
      favorite = false;
      free = false;
      detail_text = None;
      recent_rank = None; favorite_rank = None;
    }
  in
  let session = Session.create_new ~title:"t" () in
  let tui =
    Tui.create ~model:"m" ~provider:"p" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  let state =
    Tui_app.create ~width:120 ~height:30
      ~models:[ model "anthropic" "claude-sonnet-5"; model "openai" "gpt-5" ]
      tui
  in
  let state = Tui_app.open_after_sign_in state "anthropic" in
  (match state.Tui_app.dialog with
   | Some (Tui_app.Models, dialog) ->
       let values =
         List.map
           (fun (item : Tui_dialog.item) -> item.value)
           (Tui_dialog.visible_options dialog)
       in
       assert (values = [ "anthropic/claude-sonnet-5" ])
   | _ -> assert false);
  let state =
    Tui_app.create ~width:120 ~height:30
      ~models:[ model "google-ai-plan" "gemini-4-hydrogen" ] tui
  in
  let state =
    {
      state with
      Tui_app.model_variants =
        [ ("google-ai-plan/gemini-4-hydrogen", [ "low"; "high" ]) ];
    }
  in
  let state = Tui_app.open_after_sign_in state "google-ai-plan" in
  assert (state.Tui_app.dialog = None);
  assert (state.Tui_app.variant_current = Some "high");
  print_endline "test_connect2 ok"
