(* modellist: /model only-free investigation. Original
   (dialog-model.tsx + core/model.ts available + provider.ts
   snapshot): signed-out free-only is original; connected =
   integration connections (stored credential OR env) or a listed
   non-opencode model. Gaps fixed: provider_available ignored
   integration_id, connected_ids ignored plugin env connections
   (COPILOT_GITHUB_TOKEN etc.), and local/gateway model discovery
   decoders were never wired, so ollama/lmstudio/vllm and
   discovery-configured gateways never contributed models. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_modellist: " ^ name)

let snapshot id integration_id environment =
  {
    Models_catalog.provider =
      {
        (Models_catalog.empty_provider id) with
        integration_id;
        activation = Models_catalog.Auto;
      };
    models = [ Models_catalog.empty_model id "m1" ];
    environment;
  }

let getenv_of pairs name = List.assoc_opt name pairs

let () =
  (* integration_id connection makes provider available *)
  let snap = snapshot "openai-codex" (Some "openai") [] in
  check "integration-id connected"
    (Models_catalog.provider_available ~getenv:(getenv_of [])
       ~connected_ids:[ "openai" ] snap);
  check "integration-id not connected"
    (not
       (Models_catalog.provider_available ~getenv:(getenv_of [])
          ~connected_ids:[] snap));
  (* catalog env connection *)
  let snap = snapshot "anthropic" (Some "anthropic") [ "ANTHROPIC_API_KEY" ] in
  check "env connected"
    (Models_catalog.provider_available
       ~getenv:(getenv_of [ ("ANTHROPIC_API_KEY", "x") ])
       ~connected_ids:[] snap);
  check "signed out unavailable"
    (not
       (Models_catalog.provider_available ~getenv:(getenv_of [])
          ~connected_ids:[] snap));
  (* plugin env descriptors exist for env-only connections *)
  let copilot =
    List.find_opt
      (fun (p : Provider_plugins.plugin) -> p.provider_id = "github-copilot")
      Provider_plugins.all
  in
  check "copilot env method"
    (match copilot with
     | Some plugin ->
         plugin.methods
         |> List.exists (fun (m : Provider_plugins.auth_method) ->
                m.kind = Provider_plugins.Env
                && List.mem "COPILOT_GITHUB_TOKEN" m.env_names)
     | None -> false);
  (* local discovery decoders (wired in cli compute_catalog) *)
  let tags =
    match
      Json.parse
        {|{"models":[{"name":"llama3.1:latest","model":"llama3.1:latest","details":{"family":"llama"}}]}|}
    with
    | Ok json -> json
    | Error _ -> failwith "tags parse"
  in
  let show _ =
    match
      Json.parse
        {|{"capabilities":["completion","tools","vision"],"details":{"family":"llama"},"model_info":{"llama.context_length":131072}}|}
    with
    | Ok json -> Some json
    | Error _ -> None
  in
  (match Provider_plugins.Ollama.decode ~tags ~show with
   | [ model ] ->
       check "ollama id" (model.id = "llama3.1:latest");
       check "ollama tools" model.tools;
       check "ollama vision" model.vision;
       check "ollama context" (model.context = Some 131072)
   | _ -> check "ollama decode" false);
  let lm =
    match
      Json.parse
        {|{"models":[{"type":"llm","key":"qwen","display_name":"Qwen","loaded_instances":[],"max_context_length":32768,"capabilities":{"vision":false,"trained_for_tool_use":true}}]}|}
    with
    | Ok json -> json
    | Error _ -> failwith "lm parse"
  in
  (match Provider_plugins.Lmstudio.decode lm with
   | [ model ] ->
       check "lmstudio id" (model.id = "qwen");
       check "lmstudio tools" model.tools
   | _ -> check "lmstudio decode" false);
  print_endline "test_modellist ok"
