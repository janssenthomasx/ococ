(* Stub: lib/session_store.ml surface tool_namespace_wire uses,
   backend-free semantics of the real module: get/load_uncached
   read the table (load_uncached falls back to a scripted backend
   load map so the wire's uncached-history arm is exercised),
   list sorts Desc by (time_updated, id) and takes limit, create
   mirrors the real parent-inheritance + existing-id behavior. *)

type error = Not_found of string
type order = Asc | Desc
type parent_filter = All | Root | Parent of string

type t = {
  table : (string, Session.t) Hashtbl.t;
  backend_loads : (string, Session.t) Hashtbl.t;
  backend_rows : Session.t list ref;
}

let create_store () =
  {
    table = Hashtbl.create 16;
    backend_loads = Hashtbl.create 4;
    backend_rows = ref [];
  }

let put store session =
  Hashtbl.replace store.table session.Session.id session;
  session

(* Backend row (metadata, listed) + full load (load_uncached). *)
let set_backend store ~metadata ~full =
  store.backend_rows := metadata :: !(store.backend_rows);
  Hashtbl.replace store.backend_loads full.Session.id full

let get store session_id =
  match Hashtbl.find_opt store.table session_id with
  | Some _ as found -> found
  | None -> (
      match Hashtbl.find_opt store.backend_loads session_id with
      | Some session ->
          ignore (put store session);
          Some session
      | None -> None)

let load_uncached store session_id =
  match Hashtbl.find_opt store.table session_id with
  | Some _ as found -> found
  | None -> Hashtbl.find_opt store.backend_loads session_id

let get_metadata store session_id = get store session_id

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
                 | None ->
                     Option.bind parent (fun p -> p.Session.subpath))
              ?metadata:
                (match metadata with
                 | Some _ -> metadata
                 | None ->
                     Option.bind parent (fun p -> p.Session.metadata))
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

let matches ~parent session =
  match parent with
  | All -> true
  | Root -> session.Session.parentID = None
  | Parent parent_id -> session.Session.parentID = Some parent_id

let take limit items =
  let rec go n = function
    | [] -> []
    | _ when n <= 0 -> []
    | item :: rest -> item :: go (n - 1) rest
  in
  go limit items

let list store ?(order = Desc) ?(parent = All) ?search ?directory
    ?project_id ?subpath ?archived ?(limit = 50) () =
  ignore (search, directory, project_id, subpath, archived);
  if limit <= 0 then []
  else
    let cached =
      Hashtbl.fold (fun _ session acc -> session :: acc) store.table []
    in
    let cached_ids = List.map (fun s -> s.Session.id) cached in
    let merged =
      List.filter (matches ~parent) cached
      @ List.filter
          (fun session ->
            (not (List.mem session.Session.id cached_ids))
            && matches ~parent session)
          !(store.backend_rows)
    in
    merged |> List.sort (compare_sessions order) |> take limit

let children store session_id =
  list store ~parent:(Parent session_id) ~limit:max_int ()
