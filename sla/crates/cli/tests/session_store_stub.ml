type t = { mutable sessions : Session.t list }
let make () = { sessions=[] }
type order = Asc | Desc
type parent_filter = All | Root | Parent of string
type error = Not_found of string
let get store id = List.find_opt (fun (s:Session.t) -> s.id = id) store.sessions
let list store ?(order=Desc) ?(parent=All) ?search:_ ?directory:_ ?project_id:_ ?subpath:_ ?archived:_ ?limit:_ () = store.sessions
let create store ?id ?parentID:_ ?projectID:_ ?agent:_ ?model:_ ?title:_ ?location ?subpath:_ ?metadata:_ ?permissions:_ () =
  let directory = match location with Some (loc:Session.location) -> loc.directory | None -> "/" in
  let session = Session.make ~id:(Option.value id ~default:"ses_1") ~directory in
  store.sessions <- store.sessions @ [session]; Ok session
let remove store id = if get store id = None then Error (Not_found id) else (store.sessions <- List.filter (fun (s:Session.t) -> s.id <> id) store.sessions; Ok ())
let children store id = List.filter (fun (s:Session.t) -> s.parentID = Some id) store.sessions
let messages store id ~order:_ () = match get store id with None -> Error (Not_found id) | Some s -> Ok s.messages
let find_message_owner _store _id = None
let load_uncached store id = get store id
let take limit items = List.filteri (fun i _ -> i < limit) items
let create_store () = make ()
let put store (session : Session.t) = store.sessions <- session :: List.filter (fun (s:Session.t) -> s.id <> session.id) store.sessions; session
