(* Batch26 server16: compaction retry hook context, artifact
   reload snapshot refresh, shared sign-in auth resolution. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_server16: " ^ name)

let () = Unix.putenv "OPENCODE_PLUGIN_RUNTIME" "legacy" (* JS host coverage; product default is OCaml-only *)
let () =
  (* --- compaction retry hook receives session/agent/model --- *)
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let session =
    Session.create_new ~agent:"build"
      ~model:{ Message.id = "m1"; providerID = "p1"; variant = None }
      ()
  in
  ignore (Session_store.put store session);
  for i = 1 to 40 do
    ignore
      (Session.add_message session
         (Message.user (String.make 400 (Char.chr (97 + (i mod 26))))))
  done;
  let seen = ref [] in
  let calls = ref 0 in
  let ops =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           incr calls;
           if !calls < 2 then
             Error
               ( {
                   Message.type_ = "rate-limit";
                   message = "slow down";
                   status = Some 429;
                   retryAfterMs = None;
                 },
                 None )
           else
             Ok
               {
                 Compaction_exec.text =
                   "## Objective\n- ship it\n\n## Next Move\n1. continue";
                 usage = None;
               }))
      with
      limit_of =
        (fun _ -> { Compaction.context = 20_000; input = 0; output = 16_000 });
      retry_sleep = (fun _ -> ());
      retry_hook =
        (fun ~session_id ~agent ~model ~attempt ~error:_ ~delay_ms ->
          seen := (session_id, agent, model.Message.id, attempt) :: !seen;
          Some delay_ms);
    }
  in
  let exec = Compaction_exec.create ~deep ~store ~ops in
  ignore (Compaction_exec.compact exec ~session_id:(Session.id session) ());
  check "compaction retry hook context"
    (!seen = [ (Session.id session, "build", "m1", 2) ]);

  (* --- artifact reload snapshot replaces loaded providers --- *)
  let loaded : Plugin_js.loaded =
    {
      id = "plug1";
      form = Plugin_js.Promise_form;
      hooks = [];
      tools = [];
      rpcs = [];
      commands = [];
      transforms = Json.Object [];
      artifact_providers = [];
      artifact_default = None;
      vcs_providers = [];
      vcs_default = None;
      worktree_providers = [];
      worktree_default = None;
    }
  in
  Plugin_js.apply_artifact_reload loaded
    (Json.Object
       [
         ( "artifactProviders",
           Json.Array
             [
               Json.Object
                 [
                   ("id", Json.String "mine");
                   ("name", Json.String "Mine");
                   ("capabilities", Json.Array [ Json.String "static" ]);
                   ("audiences", Json.Array [ Json.String "team" ]);
                   ("defaultAudience", Json.String "team");
                   ("prompt", Json.String "p");
                   ("hasRead", Json.Bool true);
                 ];
             ] );
         ("artifactDefault", Json.String "mine");
       ]);
  check "artifact reload providers"
    (match loaded.artifact_providers with
     | [ info ] ->
         info.artifact_id = "mine" && info.has_read
         && info.default_audience = "team"
     | _ -> false);
  check "artifact reload default" (loaded.artifact_default = Some "mine");
  Plugin_js.apply_artifact_reload loaded
    (Json.Object
       [ ("artifactProviders", Json.Array []); ("artifactDefault", Json.Null) ]);
  check "artifact reload clears"
    (loaded.artifact_providers = [] && loaded.artifact_default = None);

  (* --- shared sign-in connections + connection entry --- *)
  let credentials = Credential.create_store () in
  let own =
    Credential.create credentials ~id:"cred_own" ~integration_id:"gw"
      (Credential.Key { key = "own-key"; metadata = None })
  in
  let shared1 =
    Credential.create credentials ~id:"cred_s1"
      ~integration_id:"identity:acme"
      (Credential.OAuth
         {
           method_id = "oidc";
           refresh = "r1";
           access = "a1";
           expires = 0;
           metadata = None;
         })
  in
  let shared2 =
    Credential.create credentials ~id:"cred_s2"
      ~integration_id:"identity:acme"
      (Credential.OAuth
         {
           method_id = "oidc";
           refresh = "r2";
           access = "a2";
           expires = 0;
           metadata = None;
         })
  in
  ignore (own, shared1);
  let entry =
    Credential.connection_entry credentials ~integration_id:"gw"
      ~shared_integration_ids:[ "identity:acme" ] ()
  in
  check "connection entry shared first reversed"
    (Option.map (fun (e : Credential.entry) -> e.id) entry
     = Some shared2.id);
  check "connection credential id shared"
    (Credential.connection_credential_id credentials ~integration_id:"gw"
       ~shared_integration_ids:[ "identity:acme" ] ()
     = Some shared2.id);
  let connections =
    Auth_models.connections ~store:credentials ~integration_id:"gw"
      ~env_names:[ "GW_KEY" ]
      ~getenv:(fun name -> if name = "GW_KEY" then Some "env" else None)
      ~shared:
        [
          {
            Auth_models.identity_name = "Acme SSO";
            shared_integration_id = "identity:acme";
            status_of = (fun _ -> None);
          };
        ]
      ()
  in
  check "shared connections first reversed then own then env"
    (List.map
       (function
         | Auth_models.Credential_connection { id; identity; _ } ->
             id ^ ":" ^ Option.value identity ~default:"-"
         | Auth_models.Env_connection { name; _ } -> "env:" ^ name)
       connections
     = [
         "cred_s2:Acme SSO";
         "cred_s1:Acme SSO";
         "cred_own:-";
         "env:GW_KEY";
       ]);

  (* --- JS artifact reload refreshes wiring snapshot + listener --- *)
  let root = Filename.temp_file "server16" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let config_dir = Filename.concat root "config" in
  let plugin_dir = Filename.concat config_dir "plugin" in
  Unix.mkdir config_dir 0o755;
  Unix.mkdir plugin_dir 0o755;
  let channel = open_out (Filename.concat plugin_dir "art.js") in
  output_string channel
    {|export default {
  id: "test.art16",
  setup: async (ctx) => {
    let version = 1;
    ctx.experimental.artifact.transform((editor) => {
      editor.add({
        id: "mine" + version,
        name: "Mine " + version,
        capabilities: ["static"],
        audiences: ["public"],
        defaultAudience: "public",
        prompt: "v" + version,
        destination: async (target) => "mine:" + target.id,
        create: async (input) => ({ url: "https://mine.example/" + input.id }),
        update: async (id) => ({ url: "https://mine.example/" + id }),
        delete: async () => {},
      });
      editor.default.set("mine" + version);
    });
    version = 2;
    await ctx.experimental.artifact.reload();
  },
};
|};
  close_out channel;
  let reloads = ref 0 in
  Plugin_wiring.on_artifact_reload (fun () -> incr reloads);
  let plan =
    Plugin_wiring.plan ~config_directories:[ config_dir ]
      ~config_directory:root []
  in
  let wiring = Plugin_wiring.load plan in
  check "artifact reload listener fired" (!reloads >= 1);
  check "artifact reload default refreshed"
    (Plugin_wiring.artifact_default wiring = Some "mine2");
  check "artifact reload provider refreshed"
    (match Plugin_wiring.artifact_providers wiring with
     | [ provider ] -> provider.id = "mine2" && provider.prompt = "v2"
     | _ -> false);
  Plugin_wiring.shutdown wiring;
  print_endline "test_server16 ok"
