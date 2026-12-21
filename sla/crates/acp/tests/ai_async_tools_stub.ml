let async_tool_names_of_settings settings = match settings with Some (Json.Object f) -> (match List.assoc_opt "asyncTools" f with Some (Json.Array items) -> List.filter_map Json.as_string items | Some (Json.Object fields) -> List.filter_map (fun (k,v)->if v=Json.Bool true then Some k else None) fields | _ -> []) | _ -> []
let mark_responses_body ~async_names ~running_ids body =
  match body with Json.Object fields -> Json.Object (fields @ [("asyncTools", Json.Array (List.map (fun s->Json.String s) async_names)); ("runningIds", Json.Array (List.map (fun s->Json.String s) running_ids))]) | _ -> body

let async_enabled_for_catalog ~catalog_async ~protocol_async_tools ~provider:_ ~model_id:_ ~settings:_ =
  match catalog_async with Some v -> v | None -> protocol_async_tools
