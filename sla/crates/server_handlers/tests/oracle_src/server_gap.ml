(* Oracle stub for Server_gap: the scripted host seam the session
   handlers read (collections, policies, flags, events, locations,
   db, shell registry, asset follow, default handler). Semantics
   copied from lib/server_gap.ml where the handlers observe them. *)

type state = {
  directory : string;
  collections : (string, Json.t list ref) Hashtbl.t;
  mutable policies : Json.t list;
  mutable flags : Json.t;
  mutable events : (string * Json.t * string option) list;
  mutable opened_locations : (string * float * float) list;
  mutable db : Sqlite_store.t option;
  mutable shell : Shell_registry.registry option;
  mutable asset_publish :
    (string -> string -> Sqlite_store.asset_row -> unit) option;
  mutable asset_following : string list;
  mutable push_session_lookup :
    (string -> Push_sender.session_info option) option;
  mutable automation_prompt :
    (Json.t ->
     int ->
     string ->
     Json.t ->
     (string * string option * string option, string) result)
    option;
}

let make_state ?(directory = "/tmp/shfix/work") () =
  {
    directory;
    collections = Hashtbl.create 16;
    policies = [];
    flags = Json.Null;
    events = [];
    opened_locations = [];
    db = None;
    shell = None;
    asset_publish = None;
    asset_following = [];
    push_session_lookup = None;
    automation_prompt = None;
  }

let default_state = make_state ()

let collection state name =
  match Hashtbl.find_opt state.collections name with
  | Some items -> items
  | None ->
      let items = ref [] in
      Hashtbl.replace state.collections name items;
      items

let seed state name items = (collection state name) := items

let set_policies state policies = state.policies <- policies
let set_flags state flags = state.flags <- flags

let string_field json name =
  Option.bind (Json.find name json) Json.as_string

let policy_statement state action resource =
  List.find_map
    (fun policy ->
      match
        ( string_field policy "action",
          string_field policy "resource",
          string_field policy "effect" )
      with
      | Some a, Some r, Some effect
        when a = action && Permission.wildcard_match resource r ->
          Some
            ( effect,
              Option.value (string_field policy "message")
                ~default:"Blocked by configuration policy" )
      | _ -> None)
    state.policies

let policy_effect state action resource =
  Option.map fst (policy_statement state action resource)

let flag_enabled state name =
  match Json.find name state.flags with
  | Some (Json.Bool value) -> value
  | _ -> (
      match Sys.getenv_opt "OPENCODE_FLAGS" with
      | Some overrides ->
          String.split_on_char ',' overrides
          |> List.exists (fun item -> Http_server.trim item = name)
      | None -> false)

let record_event state type_ data =
  state.events <- state.events @ [ (type_, data, None) ]

let record_event_id state ~id type_ data =
  state.events <- state.events @ [ (type_, data, Some id) ]

let drain_events state =
  let events = state.events in
  state.events <- [];
  List.map (fun (type_, data, _) -> (type_, data)) events

let drain_events_with_id state =
  let events = state.events in
  state.events <- [];
  events

let record_location state directory =
  let now = Unix.gettimeofday () *. 1000. in
  if List.exists (fun (dir, _, _) -> dir = directory) state.opened_locations
  then
    state.opened_locations <-
      List.map
        (fun (dir, created, active) ->
          if dir = directory then (dir, created, now) else (dir, created, active))
        state.opened_locations
  else
    state.opened_locations <-
      state.opened_locations @ [ (directory, now, now) ]

let opened_locations state =
  if state.opened_locations = [] && state.directory <> "" then
    record_location state state.directory;
  state.opened_locations

let db_of state = state.db

let shell_registry state =
  match state.shell with
  | Some registry -> registry
  | None ->
      let registry =
        Shell_registry.make ~output_dir:"/tmp/shfix/shell"
          ~directory:state.directory ()
      in
      state.shell <- Some registry;
      registry

let set_asset_publish state hook = state.asset_publish <- Some hook

let asset_follow state session_id =
  if not (List.mem session_id state.asset_following) then
    state.asset_following <- state.asset_following @ [ session_id ];
  session_id

let asset_following state session_id = List.mem session_id state.asset_following

(* Scripted catch-up: (type, row) diffs applied to the asset table,
   then published like asset_publish_diff (added/updated only when
   shown after, removed only when shown before). *)
let script_asset_diffs : (string * Sqlite_store.asset_row) list ref = ref []

let asset_publish_diff state session_id shown_before shown_after diff =
  let publish type_ row =
    match state.asset_publish with
    | Some hook -> hook type_ session_id row
    | None ->
        record_event state type_
          (Json.Object
             [
               ("sessionID", Json.String session_id);
               ("assetID", Json.String row.Sqlite_store.asset_id);
             ])
  in
  List.iter
    (fun row ->
      if List.mem row.Sqlite_store.asset_id shown_after then
        publish "session.asset.added" row)
    diff.Sqlite_store.added;
  List.iter
    (fun row ->
      if List.mem row.Sqlite_store.asset_id shown_after then
        publish "session.asset.updated" row)
    diff.Sqlite_store.updated;
  List.iter
    (fun row ->
      if List.mem row.Sqlite_store.asset_id shown_before then
        publish "session.asset.removed" row)
    diff.Sqlite_store.removed

let asset_follow_sync state session_id =
  Host_log.log ("asset_follow " ^ session_id);
  ignore (asset_follow state session_id);
  match state.db with
  | None -> ()
  | Some db ->
      let shown () =
        match Sqlite_store.list_session_assets db session_id with
        | Ok rows -> List.map (fun row -> row.Sqlite_store.asset_id) rows
        | Error _ -> []
      in
      let shown_before = shown () in
      let added = ref [] and updated = ref [] and removed = ref [] in
      List.iter
        (fun (type_, row) ->
          if type_ = "session.asset.removed" then begin
            Sqlite_store.script_assets :=
              List.filter
                (fun other ->
                  other.Sqlite_store.asset_id <> row.Sqlite_store.asset_id)
                !Sqlite_store.script_assets;
            removed := !removed @ [ row ]
          end
          else begin
            if
              List.exists
                (fun other ->
                  other.Sqlite_store.asset_id = row.Sqlite_store.asset_id)
                !Sqlite_store.script_assets
            then
              Sqlite_store.script_assets :=
                List.map
                  (fun other ->
                    if other.Sqlite_store.asset_id = row.Sqlite_store.asset_id
                    then row
                    else other)
                  !Sqlite_store.script_assets
            else
              Sqlite_store.script_assets :=
                !Sqlite_store.script_assets @ [ row ];
            if type_ = "session.asset.updated" then
              updated := !updated @ [ row ]
            else added := !added @ [ row ]
          end)
        !script_asset_diffs;
      let shown_after = shown () in
      asset_publish_diff state session_id shown_before shown_after
        {
          Sqlite_store.added = !added;
          updated = !updated;
          removed = !removed;
        }

let set_push_session_lookup state lookup =
  state.push_session_lookup <- Some lookup

let set_automation_prompt state hook = state.automation_prompt <- Some hook

let script_default : (string * Http_server.response option) list ref = ref []

let default_handler _request (route : Protocol.route) _params =
  match List.assoc_opt route.Protocol.operation !script_default with
  | Some response -> response
  | None -> None
