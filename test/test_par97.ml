(* par97: subscription discovery background poll merge.
   - copilot/digitalocean/litellm/console join local/gateway in
     the background discovery pass (ProviderRefresh.start:
     background at startup, poll, reload on change), so CLI/serve
     startup no longer waits on their HTTP.
   - Poll merge distinguishes a successful empty list (overlay
     entry cleared, catalog snapshot shows again — local.ts
     loaded.models = []) from a failed poll (previous overlay
     kept — local.ts attempt catch / SharedCache keep). *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_par97: " ^ name)

let snap id models =
  {
    Models_catalog.provider = Models_catalog.empty_provider id;
    models;
    environment = [];
  }

let ids overlay =
  List.map
    (fun (s : Models_catalog.snapshot) ->
      (s.provider.id, List.length s.models))
    overlay

let () =
  let previous =
    [
      snap "github-copilot" [ Models_catalog.empty_model "github-copilot" "live" ];
      snap "ollama" [ Models_catalog.empty_model "ollama" "fake:latest" ];
      snap "litellm" [ Models_catalog.empty_model "litellm" "gpt-x" ];
    ]
  in
  (* Successful empty everywhere: overlay clears entirely. *)
  check "empty success clears overlay"
    (Models_catalog.merge_discovery_overlay ~previous ~failed:[] []
     = []);
  (* Failed copilot+ollama, litellm empty success: failed keep
     their previous snapshots, litellm clears. *)
  check "failure keeps, empty clears"
    (ids
       (Models_catalog.merge_discovery_overlay ~previous
          ~failed:[ "github-copilot"; "ollama" ] [])
     = [ ("github-copilot", 1); ("ollama", 1) ]);
  (* Failed with a catalog fallback in the new overlay and a
     previous live list: previous wins over the fallback. *)
  let fallback = [ snap "github-copilot" [] ] in
  check "previous wins over failed fallback"
    (ids
       (Models_catalog.merge_discovery_overlay ~previous
          ~failed:[ "github-copilot" ] fallback)
     = [ ("github-copilot", 1) ]);
  (* Failed with no previous: the fallback stands. *)
  check "failed fallback stands without previous"
    (ids
       (Models_catalog.merge_discovery_overlay ~previous:[]
          ~failed:[ "github-copilot" ] fallback)
     = [ ("github-copilot", 0) ]);
  (* Updated entry replaces; untouched previous entries absent
     from the new overlay (sign-out / removed config) clear. *)
  let updated =
    [
      snap "ollama"
        [
          Models_catalog.empty_model "ollama" "a";
          Models_catalog.empty_model "ollama" "b";
        ];
    ]
  in
  check "updated replaces, absent clears"
    (ids
       (Models_catalog.merge_discovery_overlay ~previous ~failed:[]
          updated)
     = [ ("ollama", 2) ]);
  (* Clearing the overlay restores the catalog snapshot. *)
  let catalog = [ snap "ollama" []; snap "github-copilot" [] ] in
  let applied =
    Models_catalog.apply_discovery_overlay catalog previous
  in
  check "overlay folds over catalog"
    (ids applied
     = [ ("ollama", 1); ("github-copilot", 1); ("litellm", 1) ]);
  check "cleared overlay restores catalog"
    (Models_catalog.apply_discovery_overlay catalog [] = catalog)
