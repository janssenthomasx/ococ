(* Mirror stub: Models_catalog find_model surface. The real
   catalog is a snapshot list; find_model matches provider_id
   and id across all models, which a flat model list preserves. *)

type variant = { id : string }

type model_info = { id : string; provider_id : string; variants : variant list }

type catalog = model_info list

let find_model catalog provider_id model_id =
  List.find_opt
    (fun (model : model_info) ->
      model.provider_id = provider_id && model.id = model_id)
    catalog
