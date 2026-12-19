(* par95: catalog alignment.
   - models-dev.ts modelInfo stamps settings.provider (the real
     host id) only for the compatible packages
     (@opencode/ai/providers/openai-compatible and
     anthropic-compatible); responses packages get no provider
     setting. Differential vs original v2.5.1 serve /api/model:
     muse-ember-1.1-free (openai/responses) and
     subq-savant-1.4-free (openai-compatible/responses) had an
     extra settings.provider in ococ.
   - core/model.ts snapshot merge adds no provider setting.
   - Background discovery overlay: snapshots a discovery pass
     changed/added fold over a newer catalog (local.ts /
     discovery.ts poll + provider reload). *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_par95: " ^ name)

let model_json id package =
  Printf.sprintf
    {|"%s": {
        "id": "%s", "type": "chat", "name": "%s",
        "release_date": "2026-01-01",
        "modalities": {"input": ["text"], "output": ["text"]},
        "capabilities": {"tools": {"supported": true},
                         "reasoning": {"supported": false}},
        "limit": {"context": 1000, "output": 100},
        "cost": {"text": {"input": {"price": 0}, "output": {"price": 0}}},
        "api": {"chat-completions": {
          "base_url": "https://example.test/v1",
          "sdk": {"opencodeai": "%s"}}}
      }|}
    id id id package

let fixture =
  Printf.sprintf
    {|{
  "host": {
    "id": "host", "name": "Host", "env": [],
    "models": {%s, %s, %s}
  },
  "ahost": {
    "id": "ahost", "name": "AHost", "env": [],
    "models": {%s}
  }
}|}
    (model_json "compat" "@opencode/ai/providers/openai-compatible")
    (model_json "resp" "@opencode/ai/providers/openai/responses")
    (model_json "compat-resp"
       "@opencode/ai/providers/openai-compatible/responses")
    (model_json "acompact" "@opencode/ai/providers/anthropic-compatible")

let settings_of catalog provider_id model_id =
  let snap =
    List.find
      (fun (s : Models_catalog.snapshot) -> s.provider.id = provider_id)
      catalog
  in
  let model =
    List.find
      (fun (m : Models_catalog.model_info) -> m.id = model_id)
      snap.models
  in
  let json = Models_catalog.snapshot_model_json snap.provider model in
  Json.find "settings" json

let provider_setting settings =
  Option.bind settings (Json.find "provider")
  |> Option.fold ~none:None ~some:Json.as_string

let () =
  let catalog =
    match Models_catalog.decode_catalog_text fixture with
    | Ok catalog -> catalog
    | Error error -> failwith (Json.error_to_string error)
  in
  check "compatible package carries host id"
    (provider_setting (settings_of catalog "host" "compat") = Some "host");
  check "anthropic-compatible carries host id"
    (provider_setting (settings_of catalog "ahost" "acompact")
     = Some "ahost");
  check "openai/responses has no provider setting"
    (provider_setting (settings_of catalog "host" "resp") = None);
  check "openai-compatible/responses has no provider setting"
    (provider_setting (settings_of catalog "host" "compat-resp") = None);
  (* Snapshot merge alone stamps nothing: a config-style provider
     and model with no settings stay setting-free. *)
  let provider = Models_catalog.empty_provider "cfg" in
  let model = Models_catalog.empty_model "cfg" "m1" in
  let merged = Models_catalog.snapshot_model provider model in
  check "snapshot merge adds no settings" (merged.settings = None);
  (* Discovery overlay diff/apply. *)
  let snap id models =
    {
      Models_catalog.provider = Models_catalog.empty_provider id;
      models;
      environment = [];
    }
  in
  let base = [ snap "a" []; snap "b" [] ] in
  let discovered =
    [
      snap "a" [];
      snap "b" [ Models_catalog.empty_model "b" "m1" ];
      snap "ollama" [ Models_catalog.empty_model "ollama" "fake:latest" ];
    ]
  in
  let overlay = Models_catalog.discovery_overlay ~base discovered in
  check "overlay keeps changed and added only"
    (List.map
       (fun (s : Models_catalog.snapshot) -> s.provider.id)
       overlay
     = [ "b"; "ollama" ]);
  let newer = [ snap "a" [ Models_catalog.empty_model "a" "new" ]; snap "b" [] ] in
  let applied = Models_catalog.apply_discovery_overlay newer overlay in
  check "overlay folds over newer catalog"
    (List.map
       (fun (s : Models_catalog.snapshot) ->
         (s.provider.id, List.length s.models))
       applied
     = [ ("a", 1); ("b", 1); ("ollama", 1) ]);
  check "empty overlay is identity"
    (Models_catalog.apply_discovery_overlay newer [] = newer)
