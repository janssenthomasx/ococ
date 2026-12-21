type state = { policies : Json.t list; collections : (string, Json.t list ref) Hashtbl.t }
let default_state = { policies=[]; collections=Hashtbl.create 8 }
let collection state name = match Hashtbl.find_opt state.collections name with Some r -> r | None -> let r = ref [] in Hashtbl.add state.collections name r; r
let policy_effect _state _action _id = None
let record_event _state _type _payload = ()
let record_event_id _state ~id:_ _type _payload = ()
let shell_registry _state = { Shell_registry.next=0 }
let flag_enabled _state _flag = false
let db_of _state = None
let set_asset_publish _state (_f : string -> string -> Sqlite_store.asset_row -> unit) = ()
let asset_follow _state _id = ()
let asset_follow_sync _state _id = ()
let set_push_session_lookup _state _f = ()
let set_automation_prompt _state _f = ()
let opened_locations _state = []
let record_location _state _directory = ()
let default_handler _request _route _params = Some { Http_server.status=404; headers=[]; body="" }
