type cost = { input:float; output:float }
type variant = { id:string }
type capabilities = { input:string list; output:string list }
type model_info = { provider_id:string; model_id:string; name:string;
                    status:string; capabilities:capabilities;
                    limit_context:int; variants:variant list;
                    cost:cost list; release:string }
type provider = { id:string; name:string }
type snapshot = { provider:provider; models:model_info list }
type catalog = snapshot list
(* available_models face: scripted order = catalog order minus
   models whose status is "unavailable" (the wiring filters
   deprecated itself); logged *)
let available_models catalog =
  let models =
    List.concat_map (fun s -> s.models) catalog
    |> List.filter (fun m -> m.status <> "unavailable") in
  Twlog.logf "models_catalog.available_models n=%d ids=%s"
    (List.length models)
    (Twlog.list_s (List.map (fun m -> m.provider_id ^ "/" ^ m.model_id) models));
  models
