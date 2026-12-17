open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let () =
  (* Credential.Value three shapes round-trip through JSON text. *)
  let key =
    Credential.Key
      { key = "sk-test"; metadata = Some [ ("region", Json.String "us") ] }
  in
  assert (
    Credential.value_to_string key
    = {|{"type":"key","key":"sk-test","metadata":{"region":"us"}}|});
  assert (Credential.value_of_string (Credential.value_to_string key) = Ok key);
  let oauth =
    Credential.OAuth
      {
        method_id = "oauth-method";
        refresh = "refresh-token";
        access = "access-token";
        expires = 1893456000000;
        metadata = None;
      }
  in
  assert (Credential.value_of_string (Credential.value_to_string oauth) = Ok oauth);
  assert (Credential.method_name oauth = "oauth");
  assert (Credential.expiring ~now_ms:1893456000000 oauth);
  assert (
    not
      (Credential.expiring ~now_ms:0
         (Credential.OAuth
            {
              method_id = "m";
              refresh = "r";
              access = "a";
              expires = 0;
              metadata = None;
            })));
  let external_ =
    Credential.External { method_id = "aws"; metadata = None }
  in
  assert (
    Credential.value_of_string (Credential.value_to_string external_)
    = Ok external_);
  (* Legacy key shape: configuration merges over metadata on decode. *)
  (match
     Credential.value_of_string
       {|{"type":"key","key":"k","metadata":{"a":"1","b":"old"},"configuration":{"b":"new"}}|}
   with
   | Ok (Credential.Key { metadata = Some metadata; _ }) ->
       assert (List.assoc_opt "a" metadata = Some (Json.String "1"));
       assert (List.assoc_opt "b" metadata = Some (Json.String "new"))
   | _ -> assert false);
  (* Invalid values are rejected. *)
  assert (Result.is_error (Credential.value_of_string {|{"type":"nope"}|}));
  assert (
    Result.is_error
      (Credential.value_of_string
         {|{"type":"oauth","methodID":"m","refresh":"r","access":"a","expires":-1}|}));
  (* Entry round-trip keeps integrationID/active field names. *)
  let entry =
    {
      Credential.id = "cred_test";
      integration_id = "anthropic";
      label = "default";
      active = true;
      value = key;
    }
  in
  assert (Credential.entry_of_string (Credential.entry_to_string entry) = Ok entry);
  assert (contains (Credential.entry_to_string entry) {|"integrationID":"anthropic"|});
  (* Store semantics: default label, activation, ordering, removal. *)
  let store = Credential.create_store () in
  let first =
    Credential.create store ~id:"cred_1" ~integration_id:"anthropic" key
  in
  assert (first.label = "default" && first.active);
  let second =
    Credential.create store ~id:"cred_2" ~integration_id:"anthropic"
      ~label:"work" ~activate:false oauth
  in
  assert (not second.active);
  assert (
    List.map (fun (e : Credential.entry) -> e.id) (Credential.list store "anthropic")
    = [ "cred_2"; "cred_1" ]);
  let third =
    Credential.create store ~id:"cred_3" ~integration_id:"anthropic" external_
  in
  assert third.active;
  assert (
    Option.map (fun (e : Credential.entry) -> e.id)
      (Credential.active_entry store "anthropic")
    = Some "cred_3");
  assert (Credential.activate store "cred_2");
  assert (
    Option.map (fun (e : Credential.entry) -> e.id)
      (Credential.active_entry store "anthropic")
    = Some "cred_2");
  assert (Credential.remove store "cred_2");
  assert (
    Option.map (fun (e : Credential.entry) -> e.id)
      (Credential.active_entry store "anthropic")
    = Some "cred_3");
  assert (Credential.update store "cred_1" ~label:"renamed" ());
  assert (
    Option.map (fun (e : Credential.entry) -> e.label)
      (Credential.get store "cred_1")
    = Some "renamed");
  (* auth list default/json output. *)
  let getenv = function "ANTHROPIC_API_KEY" -> Some "sk-test" | _ -> None in
  let integrations =
    [
      Auth_models.integration_of_store ~store ~id:"anthropic" ~name:"Anthropic"
        ~env_names:[ "ANTHROPIC_API_KEY"; "MISSING_KEY" ] ~getenv ();
      { Auth_models.id = "openai"; name = "OpenAI"; connections = [] };
    ]
  in
  let default_output =
    Auth_models.auth_list_output ~format:Auth_models.Default integrations
  in
  assert (contains default_output "Anthropic");
  assert (contains default_output "stored");
  assert (contains default_output "ANTHROPIC_API_KEY");
  assert (contains default_output "environment");
  assert (not (contains default_output "OpenAI"));
  assert (
    Auth_models.auth_list_output ~format:Auth_models.Default []
    = "No authenticated integrations\n");
  let json_output =
    Auth_models.auth_list_output ~format:Auth_models.Json integrations
  in
  assert (contains json_output {|"id": "anthropic"|});
  assert (contains json_output {|"type": "credential"|});
  assert (contains json_output {|"type": "env"|});
  assert (contains json_output {|"name": "ANTHROPIC_API_KEY"|});
  assert (Auth_models.auth_list_output ~format:Auth_models.Json [] = "[]\n");
  (* models output: providerID/modelID, sorted, empty means silent. *)
  assert (Auth_models.models_output [] = "");
  assert (
    Auth_models.models_output
      [
        { Auth_models.provider_id = "openai"; id = "gpt-test" };
        { Auth_models.provider_id = "anthropic"; id = "claude-test" };
        { Auth_models.provider_id = "anthropic"; id = "claude-a" };
      ]
    = "anthropic/claude-a\nanthropic/claude-test\nopenai/gpt-test\n");
  print_endline "test_auth_models ok"
