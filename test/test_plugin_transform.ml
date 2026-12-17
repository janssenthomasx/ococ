open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let write_file path content =
  let channel = open_out path in
  output_string channel content;
  close_out channel

(* Compile an OCaml plugin fixture with the SDK (test_sqplugin
   pattern); the repo root is found by walking up so this works
   under both dune exec (cwd = repo root) and dune runtest
   (cwd = _build/default/test). *)
let repo_root () =
  let rec go dir depth =
    if
      Sys.file_exists (Filename.concat dir "lib/plugin_sdk.ml")
      && Sys.file_exists (Filename.concat dir "dune-project")
    then dir
    else if depth = 0 then failwith "repo root not found"
    else go (Filename.dirname dir) (depth - 1)
  in
  go (Sys.getcwd ()) 8

let compile_plugin ~dir ~name source =
  let repo = repo_root () in
  write_file (Filename.concat dir (name ^ ".ml")) source;
  let output = Filename.concat dir name in
  let command =
    Printf.sprintf
      "cp %s %s %s && cd %s && ocamlopt -thread -o %s unix.cmxa \
       threads.cmxa json.ml plugin_sdk.ml %s"
      (Filename.quote (Filename.concat repo "lib/json.ml"))
      (Filename.quote (Filename.concat repo "lib/plugin_sdk.ml"))
      (Filename.quote dir) (Filename.quote dir) (Filename.quote output)
      (Filename.quote (name ^ ".ml"))
  in
  if Sys.command command <> 0 then failwith ("compile plugin " ^ name);
  output

let obj fields = Json.Object fields
let str value = Json.String value

let () =
  (* --- OCaml agent editor: update creates, id forced, default --- *)
  let editor, get_state = Plugin_transform.agent_editor Plugin_transform.empty_agents in
  editor.agent_update "build" (fun agent ->
      Plugin_transform.set_field "description" (str "Build it") agent
      |> Plugin_transform.set_field "id" (str "hacked"));
  editor.agent_update "explore" (fun agent ->
      Plugin_transform.set_field "mode" (str "subagent") agent);
  editor.agent_default (Some "explore");
  let state = get_state () in
  check "agent created by update"
    (Plugin_transform.string_field "description"
       (Option.get (editor.agent_get "build"))
     = Some "Build it");
  check "agent id forced"
    (Plugin_transform.string_field "id"
       (Option.get (editor.agent_get "build"))
     = Some "build");
  (* subagent default is not selectable: falls back to build first *)
  check "agent list selected first"
    (Plugin_transform.string_field "id"
       (List.hd (Plugin_transform.agent_list_sorted state))
     = Some "build");
  editor.agent_remove "build";
  check "agent removed" (editor.agent_get "build" = None);

  (* --- command editor: add replaces, info shape --- *)
  let editor, get_state = Plugin_transform.command_editor [] in
  editor.command_add
    (obj [ ("name", str "hi"); ("description", str "Say hi") ]);
  editor.command_add (obj [ ("name", str "hi") ]);
  check "command replaced once" (List.length (get_state ()) = 1);
  check "command not found wording"
    (Plugin_transform.command_not_found "nope" = "Command not found: nope");

  (* --- provider editor: add/update/models --- *)
  let editor, get_state = Plugin_transform.provider_editor [] in
  editor.provider_add
    {
      provider = obj [ ("id", str "acme"); ("name", str "Acme") ];
      models = [ ("m1", obj [ ("id", str "m1") ]) ];
      source_connection = None;
    };
  editor.provider_update "acme" (fun provider ->
      Plugin_transform.set_field "name" (str "Acme 2") provider);
  editor.provider_models_update "acme" "m2" (fun model ->
      Plugin_transform.set_field "name" (str "Model 2") model);
  editor.provider_models_remove "acme" "m1";
  let record = Option.get (editor.provider_get "acme") in
  check "provider updated"
    (Plugin_transform.string_field "name" record.provider = Some "Acme 2");
  check "provider models edited"
    (List.map fst record.models = [ "m2" ]);
  editor.provider_update "ghost" (fun provider -> provider);
  check "provider update creates empty"
    (editor.provider_get "ghost" <> None);
  editor.provider_remove "ghost";
  check "provider removed" (List.length (get_state ()) = 1);

  (* --- model editor: cannot create provider, default, provider view --- *)
  let state : Plugin_transform.model_state =
    {
      models = [ ("acme", [ ("m1", obj [ ("id", str "m1") ]) ]) ];
      default_model = None;
      providers = get_state ();
    }
  in
  let editor, get_state = Plugin_transform.model_editor state in
  editor.model_update "nope" "x" (fun model -> model);
  check "model update cannot create provider"
    (editor.model_get "nope" "x" = None);
  editor.model_update "acme" "m1" (fun model ->
      Plugin_transform.set_field "disabled" (Json.Bool true) model);
  check "model updated"
    (Plugin_transform.field "disabled"
       (Option.get (editor.model_get "acme" "m1"))
     = Some (Json.Bool true));
  editor.model_default_set "acme" "m1";
  check "model default" (editor.model_default_get () = Some ("acme", "m1"));
  check "model provider view" (editor.model_provider_get "acme" <> None);
  editor.model_remove "acme" "m1";
  check "model removed" ((get_state ()).models = [ ("acme", []) ]);

  (* --- replayable registry: order, dispose rebuilds --- *)
  let registry =
    Plugin_transform.registry (fun () ->
        fst (Plugin_transform.agent_editor Plugin_transform.empty_agents))
  in
  let dispose_first =
    Plugin_transform.register registry (fun editor ->
        editor.agent_update "build" (fun agent ->
            Plugin_transform.set_field "description" (str "first") agent))
  in
  let _dispose_second =
    Plugin_transform.register registry (fun editor ->
        editor.agent_update "build" (fun agent ->
            Plugin_transform.set_field "description" (str "second") agent))
  in
  let editor = Plugin_transform.rebuild registry in
  check "transforms replay in order"
    (Plugin_transform.string_field "description"
       (Option.get (editor.agent_get "build"))
     = Some "second");
  dispose_first ();
  let editor = Plugin_transform.reload registry in
  check "dispose removes only its transform"
    (Plugin_transform.string_field "description"
       (Option.get (editor.agent_get "build"))
     = Some "second");

  (* --- session/credential client dispatch --- *)
  let calls = ref [] in
  let client : Plugin_transform.client =
    {
      session =
        (fun name params ->
          calls := (name, params) :: !calls;
          Ok (obj [ ("data", Json.Array []) ]));
      credential_activate =
        (fun params ->
          calls := ("credential.activate", params) :: !calls;
          Ok Json.Null);
      agent_list = (fun _ -> Ok (obj [ ("data", Json.Array []) ]));
      agent_get =
        (fun id -> Plugin_transform.not_found "Agent" id);
      provider_list = (fun () -> Ok (obj [ ("data", Json.Array []) ]));
      provider_get =
        (fun id -> Plugin_transform.not_found "Provider" id);
      model_list = (fun _ -> Ok (obj [ ("data", Json.Array []) ]));
      model_default = (fun () -> Ok (obj [ ("data", Json.Null) ]));
      command_list = (fun () -> Ok (obj [ ("data", Json.Array []) ]));
      reload = (fun _ -> Ok Json.Null);
    }
  in
  let handler = Plugin_transform.reverse_handler client in
  check "session methods complete"
    (List.length Plugin_transform.session_methods = 16
    && List.mem "prompt" Plugin_transform.session_methods
    && List.mem "wait" Plugin_transform.session_methods);
  check "credential activate only"
    (Plugin_transform.credential_methods = [ "activate" ]);
  (match
     handler "session.command"
       (obj [ ("name", str "hi"); ("sessionID", str "ses_1") ])
   with
   | Ok _ ->
       let _, params = List.hd !calls in
       check "session.command renames name"
         (Plugin_transform.string_field "command" params = Some "hi")
   | Error message -> failwith message);
  check "session form dispatch"
    (Result.is_ok (handler "session.form.list" (obj [])));
  check "session instructions dispatch"
    (Result.is_ok (handler "session.instructions.entry.put" (obj [])));
  check "credential dispatch"
    (Result.is_ok
       (handler "credential.activate" (obj [ ("credentialID", str "c1") ])));
  check "agent get not found wording"
    (handler "agent.get" (obj [ ("agentID", str "nope") ])
     = Error "Agent not found: nope");
  check "unknown reverse rejected"
    (Result.is_error (handler "session.bogus" (obj [])));

  (* --- OCaml plugin: transform snapshot + session/credential client --- *)
  let dir = Filename.temp_file "plugin-transform" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let plugin =
    compile_plugin ~dir ~name:"transform_plugin"
      {|open Plugin_sdk

let obj fields = Json.Object fields
let str value = Json.String value

let () =
  serve_server
    { (default_server ~id:"test.transform") with
      commands =
        [ { name = "hello"; description = Some "Say hello";
            run =
              (fun invocation ->
                let session_id =
                  match Json.find "sessionID" invocation with
                  | Some value -> value
                  | None -> Json.Null
                in
                let prompt =
                  match Json.find "prompt" invocation with
                  | Some value -> value
                  | None -> Json.Null
                in
                match
                  call_host "session.prompt"
                    (obj [ ("sessionID", session_id); ("prompt", prompt) ])
                with
                | Ok _ -> Ok ()
                | Error message -> Error message) } ];
      transforms =
        (fun () ->
          obj
            [ ( "agent",
                obj
                  [ ( "agents",
                      Json.Array
                        [ obj
                            [ ("id", str "build");
                              ("description", str "from plugin") ];
                          obj
                            [ ("id", str "mine"); ("mode", str "primary") ] ] );
                    ("default", str "mine") ] );
              ( "command",
                Json.Array
                  [ obj
                      [ ("name", str "hello");
                        ("description", str "Say hello") ] ] );
              ( "provider",
                Json.Array
                  [ obj
                      [ ( "provider",
                          obj [ ("id", str "acme"); ("name", str "Acme") ] );
                        ( "models",
                          Json.Array
                            [ obj
                                [ ("id", str "m1");
                                  ("name", str "Model One") ] ] ) ] ] );
              ( "model",
                obj
                  [ ( "models",
                      obj
                        [ ( "acme",
                            obj
                              [ ( "m1",
                                  obj
                                    [ ("id", str "m1");
                                      ("disabled", Json.Bool true) ] ) ] );
                          ( "ghost",
                            obj
                              [ ( "x",
                                  obj
                                    [ ("id", str "x");
                                      ("disabled", Json.Bool true) ] ) ] )
                        ] );
                    ( "defaultModel",
                      obj
                        [ ("providerID", str "acme"); ("modelID", str "m1") ]
                    ) ] ) ]);
      on_load =
        (fun _ ->
          match call_host "session.list" (obj []) with
          | Error message -> Error message
          | Ok sessions -> (
              let count =
                match Json.find "data" sessions with
                | Some (Json.Array items) -> List.length items
                | _ -> 0
              in
              if count <> 1 then Error "session.list failed"
              else
                match
                  call_host "credential.activate"
                    (obj [ ("credentialID", str "cred_1") ])
                with
                | Error message -> Error message
                | Ok _ -> (
                    match call_host "agent.list" (obj []) with
                    | Ok agents when Json.find "data" agents <> None -> Ok ()
                    | Ok _ -> Error "agent.list failed"
                    | Error message -> Error message))) }
|};
  in
  let reverse_calls = ref [] in
  let on_reverse method_name params =
    reverse_calls := (method_name, params) :: !reverse_calls;
    match method_name with
    | "session.list" ->
        Ok (obj [ ("data", Json.Array [ obj [ ("id", str "ses_1") ] ]) ])
    | "session.prompt" -> Ok (obj [ ("data", Json.Null) ])
    | "credential.activate" -> Ok Json.Null
    | "agent.list" -> Ok (obj [ ("data", Json.Array []) ])
    | "agent.reload" | "command.reload" | "provider.reload" | "model.reload" ->
        Ok Json.Null
    | _ -> Error ("Reverse RPC is not available: " ^ method_name)
  in
  (match Plugin_js.spawn_ocaml ~on_reverse ~program:plugin () with
   | Error message -> failwith ("spawn: " ^ message)
   | Ok host ->
       let state =
         obj
           [
             ( "model",
               obj
                 [
                   ( "models",
                     obj
                       [
                         ( "acme",
                           obj [ ("m1", obj [ ("id", str "m1") ]) ] );
                       ] );
                 ] );
           ]
       in
       (match Plugin_js.load ~state host ~path:plugin with
        | Error message -> failwith ("load: " ^ message)
        | Ok loaded ->
            check "command registered"
              (List.map (fun (c : Plugin_js.command_info) -> c.name)
                 loaded.commands
               = [ "hello" ]);
            let transforms = loaded.transforms in
            let agent =
              match Plugin_transform.field "agent" transforms with
              | Some value -> value
              | None -> failwith "no agent transforms"
            in
            check "agent default from transform"
              (Plugin_transform.string_field "default" agent = Some "mine");
            let provider =
              match Plugin_transform.field "provider" transforms with
              | Some (Json.Array [ record ]) -> record
              | _ -> failwith "no provider record"
            in
            (match Plugin_transform.field "models" provider with
             | Some (Json.Array [ model ]) ->
                 check "provider model edited"
                   (Plugin_transform.string_field "name" model
                    = Some "Model One")
             | _ -> failwith "provider models missing");
            let model_state =
              match Plugin_transform.field "model" transforms with
              | Some value -> value
              | None -> failwith "no model transforms"
            in
            (match Plugin_transform.field "defaultModel" model_state with
             | Some default ->
                 check "model default set"
                   (Plugin_transform.string_field "modelID" default
                    = Some "m1")
             | None -> failwith "model default missing");
            check "session.list called"
              (List.exists (fun (name, _) -> name = "session.list")
                 !reverse_calls);
            check "credential.activate called"
              (List.exists
                 (fun (name, _) -> name = "credential.activate")
                 !reverse_calls);
            (match
               Plugin_js.command_execute host ~plugin_id:loaded.id
                 ~name:"hello"
                 ~invocation:
                   (obj
                      [
                        ("sessionID", str "ses_1");
                        ("prompt", obj [ ("text", str "hi") ]);
                      ])
             with
             | Ok () ->
                 check "command execute prompts session"
                   (List.exists (fun (name, _) -> name = "session.prompt")
                      !reverse_calls)
             | Error message -> failwith ("command_execute: " ^ message));
            check "command not found"
              (match
                 Plugin_js.command_execute host ~plugin_id:loaded.id
                   ~name:"nope" ~invocation:(obj [])
               with
               | Error message ->
                   String.length message >= 18
                   && String.sub message 0 18 = "Command not found:"
               | Ok () -> false));
       Plugin_js.shutdown host);
  print_endline "test_plugin_transform ok"
