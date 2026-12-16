open Ocaml_opencode_lib

let fixture =
  {|{
  "anthropic": {
    "id": "anthropic", "name": "Anthropic", "env": ["ANTHROPIC_API_KEY"],
    "models": {
      "claude-sonnet": {
        "id": "claude-sonnet", "type": "chat", "name": "Claude Sonnet",
        "family": "claude-sonnet", "release_date": "2026-01-15",
        "modalities": {"input": ["text/plain", "image/png", "application/pdf"], "output": ["text/plain"]},
        "capabilities": {"tools": {"supported": true}, "reasoning": {"supported": true, "effort": ["low", "high"]}, "temperature": true},
        "limit": {"context": 200000, "output": 64000},
        "cost": {"text": {"input": {"price": 3, "cache": {"read": 0.3, "write": {"5m": 3.75}}}, "output": {"price": 15}}},
        "api": {"messages": {"base_url": "https://api.anthropic.com", "sdk": {"opencodeai": "@opencode/ai/providers/anthropic"}}}
      },
      "claude-old": {
        "id": "claude-old", "type": "chat", "name": "Claude Old", "status": "deprecated",
        "release_date": "2024-01-01",
        "modalities": {"input": ["text"], "output": ["text"]},
        "capabilities": {"tools": {"supported": true}, "reasoning": {"supported": false}},
        "api": {"messages": {"sdk": {"aisdk": "@ai-sdk/anthropic"}}}
      },
      "broken": {"id": "broken"}
    }
  },
  "openai": {
    "id": "openai", "name": "OpenAI", "env": ["OPENAI_API_KEY"],
    "models": {
      "gpt-x": {
        "id": "gpt-x", "type": "chat", "name": "GPT X", "family": "gpt",
        "release_date": "2026-06-01",
        "modalities": {"input": ["text"], "output": ["text"]},
        "capabilities": {"tools": {"supported": true}, "reasoning": {"supported": false}},
        "api": {"responses": {"base_url": "https://api.openai.com/v1", "sdk": {"aisdk": "@ai-sdk/openai"}}}
      },
      "img-x": {
        "id": "img-x", "type": "image", "name": "Image X",
        "release_date": "2026-06-01",
        "modalities": {"input": ["text"], "output": ["image/png"]},
        "capabilities": {"tools": {"supported": false}, "reasoning": {"supported": false}},
        "api": {"images": {"sdk": {"opencodeai": "@opencode/ai/providers/openai/images"}}}
      }
    }
  },
  "openai-codex": {
    "id": "openai-codex", "name": "Codex", "env": [],
    "models": {"gpt-x": {
      "id": "gpt-x", "type": "chat", "name": "GPT X", "release_date": "2026-06-01",
      "modalities": {"input": ["text"], "output": ["text"]},
      "capabilities": {"tools": {"supported": true}, "reasoning": {"supported": false}},
      "api": {"responses": {"sdk": {"aisdk": "@ai-sdk/openai"}}}
    }}
  },
  "legacy": {
    "id": "legacy", "name": "Legacy", "env": ["LEGACY_KEY"], "npm": "@ai-sdk/openai-compatible",
    "api": "https://legacy.example/v1",
    "models": {"old-1": {
      "id": "old-1", "name": "Old One", "release_date": "2025-03-01",
      "tool_call": true, "cost": {"input": 1, "output": 2, "cache_read": 0.1},
      "limit": {"context": 32000, "output": 4096}
    }}
  }
}|}

let () =
  let catalog =
    match Models_catalog.decode_catalog_text fixture with
    | Ok catalog -> catalog
    | Error error -> failwith (Json.error_to_string error)
  in
  (* openai-codex never becomes a provider; broken model skipped. *)
  assert (List.length catalog = 3);
  let anthropic =
    List.find
      (fun s -> s.Models_catalog.provider.id = "anthropic")
      catalog
  in
  assert (anthropic.environment = [ "ANTHROPIC_API_KEY" ]);
  assert (anthropic.provider.activation = Models_catalog.Auto);
  assert (List.length anthropic.models = 2);
  let sonnet =
    Option.get (Models_catalog.find_model catalog "anthropic" "claude-sonnet")
  in
  assert (sonnet.capabilities.input = [ "text"; "image"; "pdf" ]);
  assert (sonnet.limit_context = 200_000 && sonnet.limit_output = 64_000);
  assert (List.map (fun (v : Models_catalog.variant) -> v.id) sonnet.variants = [ "low"; "high" ]);
  (* Variant.resolve spells the anthropic-messages effort settings. *)
  assert (
    List.map
      (fun (v : Models_catalog.variant) ->
        Option.map Json.to_string v.settings)
      sonnet.variants
    = [
        Some {|{"thinking":{"type":"adaptive","display":"summarized"},"effort":"low"}|};
        Some {|{"thinking":{"type":"adaptive","display":"summarized"},"effort":"high"}|};
      ]);
  (match sonnet.cost with
   | [ cost ] ->
       assert (cost.input = 3. && cost.output = 15.);
       assert (cost.cache_read = 0.3 && cost.cache_write = 3.75)
   | _ -> assert false);
  (* prepare drops deprecated models. *)
  let prepared = Models_catalog.prepare catalog in
  assert (Models_catalog.find_model prepared "anthropic" "claude-old" = None);
  (* v1 provider converted: aisdk package, flat cost, limits. *)
  let legacy = Option.get (Models_catalog.find_model catalog "legacy" "old-1") in
  assert (legacy.limit_context = 32_000);
  (match legacy.cost with
   | [ cost ] -> assert (cost.input = 1. && cost.cache_read = 0.1)
   | _ -> assert false);
  (* env availability: empty value is unset, non-empty connects. *)
  let getenv_empty _ = Some "" in
  let getenv_anthropic = function
    | "ANTHROPIC_API_KEY" -> Some "sk-test"
    | _ -> None
  in
  let available_none =
    Models_catalog.available_catalog ~getenv:getenv_empty ~connected_ids:[]
      prepared
  in
  assert (available_none = []);
  let available =
    Models_catalog.available_catalog ~getenv:getenv_anthropic
      ~connected_ids:[] prepared
  in
  assert (List.length available = 1);
  (* available models: enabled chat only, newest first. *)
  let models = Models_catalog.available_models prepared in
  assert (
    List.map (fun (m : Models_catalog.model_info) -> m.id) models
    = [ "gpt-x"; "claude-sonnet"; "old-1" ]);
  (* default: configured, then recent, then first available text. *)
  let configured =
    Option.get
      (match Model_ref.parse "anthropic/claude-sonnet#high" with
       | Ok ref -> Some ref
       | Error _ -> None)
  in
  let default =
    Models_catalog.default_model prepared ~configured:(Some configured)
      ~recent:(Some ("openai", "gpt-x"))
  in
  assert ((Option.get default).id = "claude-sonnet");
  let default =
    Models_catalog.default_model prepared ~configured:None
      ~recent:(Some ("legacy", "old-1"))
  in
  assert ((Option.get default).id = "old-1");
  let default =
    Models_catalog.default_model prepared ~configured:None ~recent:None
  in
  assert ((Option.get default).id = "gpt-x");
  (* resolve_ref wording. *)
  assert (
    Models_catalog.resolve_ref prepared "anthropic/claude-sonnet#high"
    = Ok configured);
  (match Models_catalog.resolve_ref prepared "anthropic/claude-sonnet#max" with
   | Error message ->
       assert (
         message
         = "Variant \"max\" is not available for \
            \"anthropic/claude-sonnet\". Available: low, high.")
   | Ok _ -> assert false);
  (match Models_catalog.resolve_ref prepared "openai/img-x" with
   | Error message ->
       assert (
         message
         = "Model \"openai/img-x\" is an image model; subagents need a \
            chat model. Use the models tool to find one.")
   | Ok _ -> assert false);
  (match Models_catalog.resolve_ref prepared "nope" with
   | Error message ->
       assert (
         message
         = "Invalid model \"nope\". Use \"providerID/modelID\" or \
            \"providerID/modelID#variant\".")
   | Ok _ -> assert false);
  (* config overlay: canonical copy, model override, new provider,
     configured default. *)
  let config =
    match
      Config.parse_text
        {|{
          "model": "mine/fast",
          "providers": {
            "mine": {
              "canonical": "anthropic",
              "name": "Mine",
              "settings": {"baseURL": "https://mine.example", "apiKey": "sk-mine"},
              "models": {
                "fast": {"modelID": "claude-sonnet", "name": "Fast", "limit": {"output": 1024}},
                "off": {"modelID": "claude-sonnet", "disabled": true}
              }
            },
            "custom": {
              "name": "Custom", "package": "@ai-sdk/openai-compatible",
              "models": {"only": {"name": "Only"}}
            }
          }
        }|}
    with
    | Ok (config, _) -> config
    | Error error -> failwith (Json.error_to_string error)
  in
  let merged, default_ref = Models_catalog.apply_config prepared config in
  assert (
    Option.map Model_ref.to_string default_ref = Some "mine/fast");
  let mine =
    List.find (fun s -> s.Models_catalog.provider.id = "mine") merged
  in
  assert (mine.provider.activation = Models_catalog.Enabled);
  assert (mine.provider.name = "Mine");
  let fast = Option.get (Models_catalog.find_model merged "mine" "fast") in
  assert (fast.name = "Fast" && fast.model_id = "claude-sonnet");
  assert (fast.limit_output = 1024 && fast.limit_context = 200_000);
  let off = Option.get (Models_catalog.find_model merged "mine" "off") in
  assert (not off.enabled);
  let only = Option.get (Models_catalog.find_model merged "custom" "only") in
  assert (only.limit_context = 200_000 && only.capabilities.tools);
  (* configured provider is available without env (activation enabled),
     and its apiKey is visible to the availability check. *)
  assert (
    Models_catalog.provider_available ~getenv:getenv_empty
      ~connected_ids:[] mine);
  assert (Models_catalog.configured_api_key mine.provider = Some "sk-mine");
  (* cache entry shape round-trips through a file. *)
  let entry =
    Models_catalog.make_cache_entry ~updated_at:1_000. ~version:"2.5.1"
      ~digest:(Some "abc") ~etag:(Some "\"etag\"") merged
  in
  assert (Models_catalog.cache_usable ~app_version:"2.5.1" entry);
  assert (not (Models_catalog.cache_usable ~app_version:"2.6.0" entry));
  assert (Models_catalog.cache_fresh ~now_ms:2_000. entry.meta);
  assert (
    not
      (Models_catalog.cache_fresh
         ~now_ms:(1_000. +. float_of_int (Models_catalog.cache_ttl_ms + 1))
         entry.meta));
  let path = Filename.temp_file "models-catalog-cache" ".json" in
  Models_catalog.write_cache_file path entry;
  let loaded = Option.get (Models_catalog.read_cache_file path) in
  Sys.remove path;
  assert (loaded.version = "2.5.1" && loaded.meta.digest = Some "abc");
  let restored = Option.get (Models_catalog.catalog_of_cache_entry loaded) in
  assert (List.length restored = List.length merged);
  let restored_fast =
    Option.get (Models_catalog.find_model restored "mine" "fast")
  in
  assert (restored_fast.name = "Fast" && restored_fast.limit_output = 1024);
  assert (Models_catalog.cache_key Models_catalog.default_source = "models-dev:v8:catalog");
  (* Hash.fast = SHA-1 hex of the source (util/hash.ts) *)
  assert (
    Models_catalog.cache_key "https://example.com"
    = "models-dev:v8:catalog:327c3fda87ce286848a574982ddd0b7c7487f816");
  assert (
    Models_catalog.catalog_path
    = "/experimental/v2.0/api.json?type=chat,decision,image,video,realtime,embedding,transcription,speech&include=openai-codex,openai-chatgpt");
  print_endline "test_models_catalog ok"
