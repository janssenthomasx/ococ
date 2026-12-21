(* Stub face of lib/session_store.ml: in-memory store with the
   create/get/list/remove semantics acp observes (no backend):
   create returns the recorded session on id hit, inherits parent
   project/location/subpath/metadata/permissions, Not_found on a
   missing parent; list sorts by (time_updated, id), Desc negated,
   limit applied; remove deletes the descendant tree preorder. *)
type error = Not_found of string
type order = Asc | Desc
type t = { mutable sessions : Session.t list }
let create_store () = { sessions = [] }
let get store id = List.find_opt (fun s -> Session.id s = id) store.sessions
let get_metadata = get
let put store session =
  store.sessions <-
    session :: List.filter (fun s -> Session.id s <> Session.id session) store.sessions;
  session
let create store ?id ?parentID ?projectID ?agent ?model ?title ?location
    ?subpath ?metadata ?permissions () =
  let session_id =
    match id with Some id -> id | None -> Message.create_session_id ()
  in
  match get store session_id with
  | Some recorded -> Ok recorded
  | None -> (
      let parent = Option.bind parentID (get store) in
      match (parentID, parent) with
      | Some parent_id, None -> Error (Not_found parent_id)
      | _ ->
          let session =
            Session.create ?parentID
              ?projectID:(match projectID with Some _ -> projectID
                          | None -> Option.map (fun p -> p.Session.projectID) parent)
              ?agent ?model ?title
              ?location:(match location with Some _ -> location
                         | None -> Option.map (fun p -> p.Session.location) parent)
              ?subpath:(match subpath with Some _ -> subpath
                        | None -> Option.bind parent (fun p -> p.Session.subpath))
              ?metadata:(match metadata with Some _ -> metadata
                         | None -> Option.bind parent (fun p -> p.Session.metadata))
              ?permissions:(match permissions with Some _ -> permissions
                            | None -> Option.bind parent (fun p -> p.Session.permissions))
              session_id
          in
          Ok (put store session))
let compare_sessions order a b =
  let by_updated = Int64.compare a.Session.time_updated b.Session.time_updated in
  let by = if by_updated <> 0 then by_updated else String.compare a.Session.id b.Session.id in
  match order with Asc -> by | Desc -> -by
let list store ?(order = Desc) ?(limit = 50) () =
  if limit <= 0 then []
  else
    let sorted = List.sort (compare_sessions order) store.sessions in
    let rec take n = function
      | [] -> [] | _ when n = 0 -> [] | x :: r -> x :: take (n - 1) r
    in
    take limit sorted
let children store session_id =
  List.filter (fun s -> s.Session.parentID = Some session_id) store.sessions
let remove store session_id =
  match get store session_id with
  | None -> Error (Not_found session_id)
  | Some _ ->
      let seen = Hashtbl.create 16 in
      let rec collect id =
        if Hashtbl.mem seen id then []
        else begin
          Hashtbl.add seen id ();
          id :: List.concat_map (fun c -> collect (Session.id c)) (children store id)
        end
      in
      let ids = collect session_id in
      store.sessions <-
        List.filter (fun s -> not (List.mem (Session.id s) ids)) store.sessions;
      Ok ()
