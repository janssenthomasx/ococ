type metadata = (string * Json.t) list
type value = Key of { key : string; metadata : metadata option } | OAuth of { method_id : string; refresh : string; access : string; expires : int; metadata : metadata option } | External of { method_id : string; metadata : metadata option }
type entry = { id : string; integration_id : string; label : string; active : bool; value : value }
type store = { rows : entry list }
let list store integration_id = List.filter (fun e -> e.integration_id = integration_id) store.rows
let active_entry store integration_id =
  let rows = list store integration_id in
  match List.find_opt (fun e -> e.active) rows with Some _ as e -> e | None -> (match rows with e :: _ -> Some e | [] -> None)
let get store id = List.find_opt (fun e -> e.id = id) store.rows
let remove _store _id = ()
let create_id () = "cred_1"
let value_to_string _value = "{}"
let create_store () = { rows = [] }
let all store = store.rows
let active_entry store integration_id = List.find_opt (fun e -> e.integration_id = integration_id && e.active) store.rows
let list store integration_id = List.filter (fun e -> e.integration_id = integration_id) store.rows
let subscribe_switched _store _callback = ()
let activate _store _id = ()
let unique_label _store ~integration_id:_ label = label
let create _store ?label:_ ?activate:_ ~integration_id:_ _value = ()
let update _store _id ?label:_ ?value:_ () = true
