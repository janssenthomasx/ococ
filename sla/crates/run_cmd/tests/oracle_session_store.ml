(* Session_store stub: in-memory model transcribed from
   lib/session_store.ml get/create/list semantics (existing
   id returns the recorded session, missing parent is the
   only create error, project/location/subpath/metadata/
   permissions inherit from the parent, list filters
   parent/directory/archived and sorts Desc by
   time_updated then id). Backend persistence, eviction,
   search and subpath/project filters are not on the
   run_cmd path. Insertion order is kept for canonical
   dumps (the SLA model is a Vec in creation order). *)

type error = Not_found of string
type order = Asc | Desc
type parent_filter = All | Root | Parent of string

type t = { mutable sessions : Session.t list }

let create_store () = { sessions = [] }

let get store session_id =
  List.find_opt (fun s -> s.Session.id = session_id) store.sessions

let get_metadata = get

let put store session =
  (match get store session.Session.id with
   | Some _ ->
       store.sessions <-
         List.map
           (fun s -> if s.Session.id = session.Session.id then session else s)
           store.sessions
   | None -> store.sessions <- store.sessions @ [ session ]);
  session

let create store ?id ?parentID ?projectID ?agent ?model ?title ?location
    ?subpath ?metadata ?permissions () =
  let session_id =
    match id with Some id -> id | None -> Message.create_session_id ()
  in
  match get store session_id with
  | Some recorded -> Ok recorded
  | None -> (
      let parent =
        Option.bind parentID (fun parent_id -> get_metadata store parent_id)
      in
      match (parentID, parent) with
      | Some parent_id, None -> Error (Not_found parent_id)
      | _ ->
          let session =
            Session.create ?parentID
              ?projectID:
                (match projectID with
                 | Some _ -> projectID
                 | None -> Option.map (fun p -> p.Session.projectID) parent)
              ?agent ?model ?title
              ?location:
                (match location with
                 | Some _ -> location
                 | None -> Option.map (fun p -> p.Session.location) parent)
              ?subpath:
                (match subpath with
                 | Some _ -> subpath
                 | None -> Option.bind parent (fun p -> p.Session.subpath))
              ?metadata:
                (match metadata with
                 | Some _ -> metadata
                 | None -> Option.bind parent (fun p -> p.Session.metadata))
              ?permissions:
                (match permissions with
                 | Some _ -> permissions
                 | None ->
                     Option.bind parent (fun p -> p.Session.permissions))
              session_id
          in
          Ok (put store session))

let compare_sessions order a b =
  let by_updated = Int64.compare a.Session.time_updated b.Session.time_updated in
  let by =
    if by_updated <> 0 then by_updated else String.compare a.Session.id b.Session.id
  in
  match order with Asc -> by | Desc -> -by

let matches ~parent ~directory ~archived session =
  (match parent with
   | All -> true
   | Root -> session.Session.parentID = None
   | Parent parent_id -> session.Session.parentID = Some parent_id)
  && (match directory with
      | None -> true
      | Some d -> session.Session.location.directory = d)
  && match archived with
     | None -> true
     | Some true -> session.Session.time_archived <> None
     | Some false -> session.Session.time_archived = None

let take limit items =
  let rec go n = function
    | [] -> []
    | _ when n <= 0 -> []
    | item :: rest -> item :: go (n - 1) rest
  in
  go limit items

let list store ?(order = Desc) ?(parent = All) ?search:_ ?directory
    ?project_id:_ ?subpath:_ ?archived ?(limit = 50) () =
  if limit <= 0 then []
  else
    store.sessions
    |> List.filter (matches ~parent ~directory ~archived)
    |> List.sort (compare_sessions order)
    |> take limit
