(* Batch26 server16: compaction retry hook context, artifact
   reload snapshot refresh, shared sign-in auth resolution. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_server16: " ^ name)

let write_file path content =
  let channel = open_out_bin path in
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
               ( Session_runner.provider_error
                   {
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
        (fun ~session_id ~agent ~model ~attempt ~error:_ ~body:_ ~delay_ms ->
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

  (* --- OCaml artifact reload refreshes wiring snapshot + listener --- *)
  let root = Filename.temp_file "server16" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let config_dir = Filename.concat root "config" in
  let plugin_dir = Filename.concat config_dir "plugin/art" in
  Unix.mkdir config_dir 0o755;
  Unix.mkdir (Filename.concat config_dir "plugin") 0o755;
  Unix.mkdir plugin_dir 0o755;
  ignore
    (compile_plugin ~dir:plugin_dir ~name:"server"
       {|open Plugin_sdk

(* Registered as v1; during load the plugin reloads its
   artifact providers as v2 through the artifact.reload
   reverse RPC, refreshing the wiring snapshot. *)
let provider version =
  { id = "mine" ^ string_of_int version;
    name = "Mine " ^ string_of_int version;
    capabilities = [ "static" ]; audiences = [ "public" ];
    default_audience = "public";
    prompt = "v" ^ string_of_int version; has_read = false;
    run =
      (fun ~op ~input ->
        let id =
          match Json.find "id" input with
          | Some (Json.String value) -> value
          | _ -> ""
        in
        match op with
        | "destination" ->
            Ok (Json.Object [ ("destination", Json.String ("mine:" ^ id)) ])
        | "create" | "update" ->
            Ok
              (Json.Object
                 [ ("url", Json.String ("https://mine.example/" ^ id)) ])
        | "delete" -> Ok Json.Null
        | _ -> Error ("unknown artifact op: " ^ op)) }

let () =
  serve_server
    { (default_server ~id:"test.art16") with
      artifact_providers = [ provider 1 ];
      artifact_default = Some "mine1";
      on_load =
        (fun _ ->
          match
            call_host "artifact.reload"
              (Json.Object
                 [ ("pluginID", Json.String "test.art16");
                   ( "artifactProviders",
                     Json.Array
                       [ Json.Object
                           [ ("id", Json.String "mine2");
                             ("name", Json.String "Mine 2");
                             ( "capabilities",
                               Json.Array [ Json.String "static" ] );
                             ( "audiences",
                               Json.Array [ Json.String "public" ] );
                             ("defaultAudience", Json.String "public");
                             ("prompt", Json.String "v2");
                             ("hasRead", Json.Bool false) ] ] );
                   ("artifactDefault", Json.String "mine2") ])
          with
          | Ok _ -> Ok ()
          | Error message -> Error message) }
|});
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
