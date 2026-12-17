open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let write_file path content =
  let channel = open_out path in
  output_string channel content;
  close_out channel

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

  (* --- JS plugin: transform editors + session/credential client --- *)
  let dir = Filename.temp_file "plugin-transform" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let plugin = Filename.concat dir "transform.mjs" in
  write_file plugin
    {|export default {
  id: "test.transform",
  setup: async (ctx) => {
    const reg = ctx.agent.transform((editor) => {
      editor.update("build", (agent) => { agent.description = "from plugin"; });
      editor.update("mine", (agent) => { agent.mode = "primary"; });
      editor.default("mine");
    });
    ctx.command.transform((editor) => {
      editor.add({ name: "hello", description: "Say hello",
        execute: async (input) => {
          await ctx.session.prompt({ sessionID: input.sessionID, prompt: input.prompt });
        } });
    });
    ctx.provider.transform((editor) => {
      editor.add({ info: { id: "acme", name: "Acme" }, models: [{ id: "m1" }] });
      editor.models.update("acme", "m1", (model) => { model.name = "Model One"; });
    });
    ctx.model.transform((editor) => {
      editor.update("acme", "m1", (model) => { model.disabled = true; });
      editor.update("ghost", "x", (model) => { model.disabled = true; });
      editor.default.set("acme", "m1");
    });
    const sessions = await ctx.session.list({});
    if (!sessions.data || sessions.data.length !== 1) throw new Error("session.list failed");
    await ctx.credential.activate({ credentialID: "cred_1" });
    const agents = await ctx.agent.list({});
    if (!agents.data) throw new Error("agent.list failed");
    return async () => { await reg.dispose(); };
  },
};
|};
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
  (match Plugin_js.spawn ~on_reverse () with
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
