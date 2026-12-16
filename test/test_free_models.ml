open Ocaml_opencode_lib

let model_json ~id ~name ~released ~input ~output ?status () =
  Printf.sprintf
    {|"%s": {
      "id": "%s", "type": "chat", "name": "%s", "release_date": "%s"%s,
      "modalities": {"input": ["text/plain"], "output": ["text/plain"]},
      "capabilities": {"tools": {"supported": true}, "reasoning": {"supported": false}},
      "limit": {"context": 200000, "output": 32000},
      "cost": {"text": {"input": {"price": %s, "cache": {"read": 0}}, "output": {"price": %s}}},
      "api": {"chat-completions": {"base_url": "https://opencode.ai/inference/openai/v1",
        "sdk": {"aisdk": "@ai-sdk/openai-compatible", "opencodeai": "@opencode/ai/providers/openai-compatible"}}}
    }|}
    id id name released
    (match status with
     | Some status -> Printf.sprintf {|, "status": "%s"|} status
     | None -> "")
    input output

let fixture =
  Printf.sprintf
    {|{
  "opencode": {
    "id": "opencode", "name": "OpenCode", "env": ["OPENCODE_API_KEY"],
    "models": {
      %s, %s, %s, %s, %s
    }
  },
  "opencode-go": {
    "id": "opencode-go", "name": "OpenCode Go", "env": ["OPENCODE_API_KEY"],
    "models": { %s, %s }
  },
  "anthropic": {
    "id": "anthropic", "name": "Anthropic", "env": ["ANTHROPIC_API_KEY"],
    "models": { %s }
  }
}|}
    (model_json ~id:"big-pickle" ~name:"Big Pickle" ~released:"2025-10-17"
       ~input:"0" ~output:"0" ())
    (model_json ~id:"deepseek-v4.1-flash-free" ~name:"DeepSeek V4.1 Flash Free"
       ~released:"2026-10-17" ~input:"0" ~output:"0" ())
    (model_json ~id:"new-free" ~name:"New Free" ~released:"2026-12-01"
       ~input:"0" ~output:"5" ())
    (model_json ~id:"paid-1" ~name:"Paid One" ~released:"2026-12-10"
       ~input:"2" ~output:"8" ())
    (model_json ~id:"old-free" ~name:"Old Free" ~released:"2025-01-01"
       ~input:"0" ~output:"0" ~status:"deprecated" ())
    (model_json ~id:"go-free" ~name:"Go Free" ~released:"2026-11-01"
       ~input:"0" ~output:"0" ())
    (model_json ~id:"go-paid" ~name:"Go Paid" ~released:"2026-11-02"
       ~input:"1" ~output:"4" ())
    (model_json ~id:"claude-x" ~name:"Claude X" ~released:"2026-12-11"
       ~input:"3" ~output:"15" ())

let no_env _ = None

let env_of pairs name = List.assoc_opt name pairs

let ids models =
  List.map (fun (model : Models_catalog.model_info) -> model.id) models

let () =
  (* Provider definition matches the snapshot/plugin identity. *)
  assert (Free_models.provider_definition.id = "opencode");
  assert (Free_models.provider_definition.name = "OpenCode");
  assert (Free_models.provider_definition.environment = [ "OPENCODE_API_KEY" ]);
  assert (Free_models.plugin_id = "opencode.provider.opencode");
  assert (
    List.map
      (fun (method_ : Free_models.auth_method) -> method_.label)
      Free_models.auth_methods
    = [ "OpenCode account"; "API key (service account)" ]);

  (* OPENCODE_DISABLE_FREE_MODELS parsing: only 1/true, any case. *)
  assert (Free_models.disable_free_of_value (Some "1"));
  assert (Free_models.disable_free_of_value (Some "TRUE"));
  assert (not (Free_models.disable_free_of_value (Some "0")));
  assert (not (Free_models.disable_free_of_value (Some "yes")));
  assert (not (Free_models.disable_free_of_value None));

  let catalog =
    match Models_catalog.decode_catalog_text fixture with
    | Ok catalog -> Models_catalog.prepare catalog
    | Error error -> failwith (Json.error_to_string error)
  in
  let snapshot =
    match Free_models.opencode_snapshot catalog with
    | Some snapshot -> snapshot
    | None -> failwith "opencode snapshot missing"
  in
  (* Deprecated free model dropped by prepare; paid kept. *)
  assert (ids snapshot.models |> List.mem "old-free" |> not);
  let find id =
    List.find
      (fun (model : Models_catalog.model_info) -> model.id = id)
      snapshot.models
  in
  assert (Free_models.is_free_model (find "big-pickle"));
  (* Output price does not affect free recognition. *)
  assert (Free_models.is_free_model (find "new-free"));
  assert (not (Free_models.is_free_model (find "paid-1")));
  assert (Free_models.has_paid_input (find "paid-1"));
  assert (not (Free_models.has_paid_input (find "big-pickle")));

  (* Signed out: provider enabled with public placeholder, paid
     opencode models disabled, other providers untouched. *)
  assert (
    Free_models.access ~getenv:no_env ~connected:false catalog
    = Free_models.Signed_out_free);
  let prepared = Free_models.prepare ~getenv:no_env ~connected:false catalog in
  let prepared_snapshot =
    match Free_models.opencode_snapshot prepared with
    | Some snapshot -> snapshot
    | None -> failwith "prepared snapshot missing"
  in
  assert (prepared_snapshot.provider.activation = Models_catalog.Enabled);
  assert (Free_models.settings_api_key prepared_snapshot = Some "public");
  let prepared_find id =
    List.find
      (fun (model : Models_catalog.model_info) -> model.id = id)
      prepared_snapshot.models
  in
  assert (prepared_find "big-pickle").enabled;
  assert (not (prepared_find "paid-1").enabled);
  (* The public placeholder is not a real key for the model transform,
     but counts as set for the provider transform (idempotent). *)
  assert (
    not
      (Free_models.model_has_key ~getenv:no_env ~connected:false
         prepared_snapshot));
  assert (
    Free_models.provider_has_key ~getenv:no_env ~connected:false
      prepared_snapshot);
  assert (
    Free_models.prepare ~getenv:no_env ~connected:false prepared = prepared);

  (* Available free models need no key; preferred free order wins
     over release order for the default. *)
  let free =
    Free_models.available_free_models ~getenv:no_env ~connected:false
      ~connected_ids:[] catalog
  in
  assert (ids free = [ "big-pickle"; "deepseek-v4.1-flash-free"; "new-free" ]);
  let default =
    Free_models.default_model ~getenv:no_env ~connected:false
      ~connected_ids:[] ~configured:None ~recent:None catalog
  in
  assert (
    Option.map (fun (model : Models_catalog.model_info) -> model.id) default
    = Some "big-pickle");
  (* A configured paid model is disabled signed out: fall back to free. *)
  let configured =
    Some
      (Model_ref.make ~provider_id:"opencode" ~model_id:"paid-1" ())
  in
  let default =
    Free_models.default_model ~getenv:no_env ~connected:false
      ~connected_ids:[] ~configured ~recent:None catalog
  in
  assert (
    Option.map (fun (model : Models_catalog.model_info) -> model.id) default
    = Some "big-pickle");

  (* With an env key or a connection, nothing is disabled and no
     placeholder is installed. *)
  let with_key = env_of [ ("OPENCODE_API_KEY", "secret") ] in
  assert (
    Free_models.access ~getenv:with_key ~connected:false catalog
    = Free_models.Has_key);
  assert (Free_models.prepare ~getenv:with_key ~connected:false catalog = catalog);
  assert (Free_models.prepare ~getenv:no_env ~connected:true catalog = catalog);
  let default =
    Free_models.default_model ~getenv:with_key ~connected:false
      ~connected_ids:[] ~configured ~recent:None catalog
  in
  assert (
    Option.map (fun (model : Models_catalog.model_info) -> model.id) default
    = Some "paid-1");
  (* Empty env value counts as unset. *)
  let empty_key = env_of [ ("OPENCODE_API_KEY", "") ] in
  assert (
    Free_models.access ~getenv:empty_key ~connected:false catalog
    = Free_models.Signed_out_free);

  (* Disable switch: no placeholder, free models of opencode and
     opencode-go removed, paid models remain but stay disabled
     without a key. *)
  let disabled_env = env_of [ ("OPENCODE_DISABLE_FREE_MODELS", "true") ] in
  assert (
    Free_models.access ~getenv:disabled_env ~connected:false catalog
    = Free_models.Free_disabled);
  let prepared =
    Free_models.prepare ~getenv:disabled_env ~connected:false catalog
  in
  let snapshot =
    match Free_models.opencode_snapshot prepared with
    | Some snapshot -> snapshot
    | None -> failwith "snapshot missing"
  in
  assert (snapshot.provider.activation = Models_catalog.Auto);
  assert (Free_models.settings_api_key snapshot = None);
  assert (ids snapshot.models = [ "paid-1" ]);
  let go =
    List.find
      (fun (snapshot : Models_catalog.snapshot) ->
        snapshot.provider.id = "opencode-go")
      prepared
  in
  assert (ids go.models = [ "go-paid" ]);
  assert (
    Free_models.available_free_models ~getenv:disabled_env ~connected:false
      ~connected_ids:[] catalog
    = []);

  (* Fetch request shape: default source, catalog path, UA, ETag. *)
  let request =
    Free_models.fetch_request ~user_agent:"opencode/test" ~etag:"\"abc\"" ()
  in
  assert (
    request.url
    = "https://models.opencode.ai/experimental/v2.0/api.json?type=chat,decision,image,video,realtime,embedding,transcription,speech&include=openai-codex,openai-chatgpt");
  assert (
    request.headers
    = [ ("User-Agent", "opencode/test"); ("If-None-Match", "\"abc\"") ]);
  assert (Free_models.fallback_url () = None);
  assert (
    Free_models.fallback_url ~source:"https://mirror.example" ()
    = Some "https://mirror.example/api.json");
  assert (Free_models.cache_key Free_models.default_source = "models-dev:v8:catalog");
  assert (
    Free_models.cache_meta_key Free_models.default_source
    = "models-dev:v8:catalog:meta");

  (* SHA-256 body digest matches the known vector for "abc". *)
  assert (
    Free_models.body_digest "abc"
    = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad");
  assert (
    Free_models.body_digest ""
    = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855");

  (* Mock fetch responses: 304, error, empty, catalog. *)
  let response status etag body : Free_models.fetch_response =
    { status; etag; body }
  in
  assert (
    Free_models.decode_fetch_response (response 304 None "")
    = Ok Free_models.Not_modified);
  assert (
    match Free_models.decode_fetch_response (response 500 None "no") with
    | Error _ -> true
    | Ok _ -> false);
  assert (
    Free_models.decode_fetch_response (response 200 None "{}")
    = Ok Free_models.Empty_catalog);
  let updated_catalog, updated_etag, updated_digest =
    match
      Free_models.decode_fetch_response (response 200 (Some "\"e1\"") fixture)
    with
    | Ok (Free_models.Updated { catalog; etag; digest; _ }) ->
        (catalog, etag, digest)
    | _ -> failwith "expected updated catalog"
  in
  assert (updated_etag = Some "\"e1\"");
  assert (updated_digest = Free_models.body_digest fixture);
  assert (Free_models.opencode_snapshot updated_catalog <> None);

  (* Refresh gating: TTL, version, force, ETag only with digest. *)
  let meta : Models_catalog.cache_meta =
    {
      updated_at = 1_000_000.;
      digest = Some "d1";
      etag = Some "\"e1\"";
      version = Some "2.5.1";
    }
  in
  assert (
    not
      (Free_models.should_refresh ~now_ms:1_100_000. ~force:false
         ~app_version:"2.5.1" (Some meta)));
  assert (
    Free_models.should_refresh
      ~now_ms:(1_000_000. +. float_of_int Free_models.cache_ttl_ms)
      ~force:false ~app_version:"2.5.1" (Some meta));
  assert (
    Free_models.should_refresh ~now_ms:1_100_000. ~force:true
      ~app_version:"2.5.1" (Some meta));
  assert (
    Free_models.should_refresh ~now_ms:1_100_000. ~force:false
      ~app_version:"9.9.9" (Some meta));
  assert (
    Free_models.revalidate_etag ~force:false (Some meta) = Some "\"e1\"");
  assert (Free_models.revalidate_etag ~force:true (Some meta) = None);
  assert (
    Free_models.revalidate_etag ~force:false
      (Some { meta with digest = None })
    = None);

  (* Apply refresh: changed catalog writes cache and refreshes;
     identical body and 304 only touch metadata; empty is ignored. *)
  let first =
    Free_models.apply_refresh ~now_ms:2_000_000. ~app_version:"2.5.1"
      ~stored:None
      (Free_models.Updated
         { catalog = updated_catalog; date_costs = []; etag = updated_etag; digest = updated_digest })
  in
  assert first.refreshed;
  let entry =
    match first.entry with Some entry -> entry | None -> failwith "no entry"
  in
  assert (entry.version = "2.5.1");
  assert (entry.meta.digest = Some updated_digest);
  let identical =
    Free_models.apply_refresh ~now_ms:3_000_000. ~app_version:"2.5.1"
      ~stored:(Some entry)
      (Free_models.Updated
         { catalog = updated_catalog; date_costs = []; etag = Some "\"e2\""; digest = updated_digest })
  in
  assert (not identical.refreshed);
  assert (
    Option.map
      (fun (entry : Models_catalog.cache_entry) -> entry.meta.updated_at)
      identical.entry
    = Some 3_000_000.);
  assert (
    Option.bind identical.entry (fun entry -> entry.meta.etag) = Some "\"e2\"");
  let not_modified =
    Free_models.apply_refresh ~now_ms:4_000_000. ~app_version:"2.5.1"
      ~stored:identical.entry Free_models.Not_modified
  in
  assert (not not_modified.refreshed);
  assert (not_modified.catalog <> None);
  let empty =
    Free_models.apply_refresh ~now_ms:5_000_000. ~app_version:"2.5.1"
      ~stored:not_modified.entry Free_models.Empty_catalog
  in
  assert (not empty.refreshed);
  assert (empty.entry = not_modified.entry);

  (* Populate precedence. *)
  assert (
    Free_models.choose_populate ~file:true ~pending:true ~cache:true
      ~bundled:true ~fetch_enabled:true
    = Free_models.File_catalog);
  assert (
    Free_models.choose_populate ~file:false ~pending:true ~cache:true
      ~bundled:true ~fetch_enabled:true
    = Free_models.Pending_refresh);
  assert (
    Free_models.choose_populate ~file:false ~pending:false ~cache:true
      ~bundled:true ~fetch_enabled:true
    = Free_models.Cache);
  assert (
    Free_models.choose_populate ~file:false ~pending:false ~cache:false
      ~bundled:true ~fetch_enabled:true
    = Free_models.Bundled_snapshot);
  assert (
    Free_models.choose_populate ~file:false ~pending:false ~cache:false
      ~bundled:false ~fetch_enabled:true
    = Free_models.Fetch);
  assert (
    Free_models.choose_populate ~file:false ~pending:false ~cache:false
      ~bundled:false ~fetch_enabled:false
    = Free_models.Empty);

  print_endline "test_free_models ok"
