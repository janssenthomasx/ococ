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
let job_json _job = Json.Object []
let codemode_job_json ~id:_ ~session_id:_ ~status:_ ~started_at:_ ~completed_at:_ = Json.Object []
let configure ?password:_ ?directory:_ ?project_id:_ ?machine_relays:_ ?pty_handoff:_ () = ()
let pty_registry _state = Pty.make_registry ()
let rpc_handler_hook : (rpc_id:string -> method_:string -> input:Json.t option -> (Json.t option, string * string * Json.t option) result) option ref = ref None
let seed _state _name _items = ()
let set_automation_directory_config _state _f = ()
let set_automation_event_source _state _f = ()
let set_automation_session_agent _state _f = ()
let set_automation_wake _state _f = ()
let set_automation_watch_check _state _f = ()
let set_config_reload _state _f = ()
let set_flags _state _flags = ()
let set_migration_status _state _status = ()
let set_skill_provider _state _f = ()
type websearch_error = Websearch_provider_required | Websearch_provider_not_found of string | Websearch_disabled | Websearch_request_failed of string
let websearch_executor_hook : (Json.t -> (Json.t, websearch_error) result) option ref = ref None
type watch_update =
  | Watch_position of { cursor : string }
  | Watch_event of { event : Json.t; cursor : string; truncated : bool }
let extra_job_items : (unit -> Json.t list) ref = ref (fun () -> [])
let extra_job_cancel : (string -> bool) ref = ref (fun _ -> false)
