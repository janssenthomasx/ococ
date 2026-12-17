(* In-memory session store mirroring opencode core session semantics:
   packages/core/src/session.ts (create/get/list/remove) and
   packages/core/src/session/store.ts (list ordering and filters,
   messages paging).

   Semantics carried over:
   - create with an existing id returns the recorded session;
     create with a parentID requires the parent to exist
     (NotFoundError otherwise); children keep parentID.
   - list defaults to order desc by time.updated, tie-broken by id
     in the same direction, with the Session.list default limit 50.
   - parentID filter: absent means all, null means root sessions
     only, an id means that parent's children.
   - search matches the title case-insensitively, with % and _ as
     wildcards (the original titlePattern GLOB translation).
   - remove deletes the parent before its children, recursively,
     and fails when the session does not exist.
   - messages default to order desc (newest first) by sequence,
     with optional limit and type filter.

   directory/project/subpath/archived filters match Session.Info;
   children inherit the parent's project/location/metadata unless
   the creator supplies its own (session-metadata.ts). *)

type error = Not_found of string

type order = Asc | Desc

type parent_filter = All | Root | Parent of string

type t = { table : (string, Session.t) Hashtbl.t }

let create_store () = { table = Hashtbl.create 16 }

let get store session_id = Hashtbl.find_opt store.table session_id

let put store session =
  Hashtbl.replace store.table (Session.id session) session;
  session

let create store ?id ?parentID ?projectID ?agent ?model ?title ?location
    ?subpath ?metadata ?permissions () =
  let session_id =
    match id with Some id -> id | None -> Message.create_session_id ()
  in
  match get store session_id with
  | Some recorded -> Ok recorded
  | None -> (
      match parentID with
      | Some parent_id when get store parent_id = None ->
          Error (Not_found parent_id)
      | _ ->
          let parent =
            Option.bind parentID (fun parent_id -> get store parent_id)
          in
          let session =
            Session.create ?parentID
              ?projectID:
                (match projectID with
                 | Some _ -> projectID
                 | None ->
                     Option.map (fun p -> p.Session.projectID) parent)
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
              ?permissions session_id
          in
          Ok (put store session))

let lowercase = String.lowercase_ascii

(* % matches any run, _ matches one character, case-insensitive,
   as in the original title search. *)
let title_matches search title =
  let pattern = lowercase search and text = lowercase title in
  let plen = String.length pattern and tlen = String.length text in
  let rec go pi ti =
    if pi = plen then ti = tlen
    else
      match pattern.[pi] with
      | '%' ->
          let rec try_from k =
            k <= tlen && (go (pi + 1) k || try_from (k + 1))
          in
          try_from ti
      | '_' -> ti < tlen && go (pi + 1) (ti + 1)
      | c -> ti < tlen && text.[ti] = c && go (pi + 1) (ti + 1)
  in
  go 0 0

let take limit items =
  let rec go n = function
    | [] -> []
    | _ when n <= 0 -> []
    | item :: rest -> item :: go (n - 1) rest
  in
  go limit items

let compare_sessions order a b =
  let by_updated = Int64.compare a.Session.time_updated b.Session.time_updated in
  let by =
    if by_updated <> 0 then by_updated else String.compare a.Session.id b.Session.id
  in
  match order with Asc -> by | Desc -> -by

let list store ?(order = Desc) ?(parent = All) ?search ?directory
    ?project_id ?subpath ?archived ?(limit = 50) () =
  Hashtbl.fold (fun _ session acc -> session :: acc) store.table []
  |> List.filter (fun session ->
         (match parent with
          | All -> true
          | Root -> session.Session.parentID = None
          | Parent parent_id -> session.Session.parentID = Some parent_id)
         && (match directory with
             | None -> true
             | Some d -> session.Session.location.directory = d)
         && (match project_id with
             | None -> true
             | Some p -> session.Session.projectID = p)
         && (match subpath with
             | None -> true
             | Some sp -> session.Session.subpath = Some sp)
         && (match archived with
             | None -> true
             | Some true -> session.Session.time_archived <> None
             | Some false -> session.Session.time_archived = None)
         &&
         match search with
         | None -> true
         | Some pattern ->
             Option.fold ~none:false
               ~some:(title_matches ("%" ^ pattern ^ "%"))
               session.Session.title)
  |> List.sort (compare_sessions order)
  |> take limit

let children store session_id = list store ~parent:(Parent session_id) ~limit:max_int ()

let rec remove store session_id =
  match get store session_id with
  | None -> Error (Not_found session_id)
  | Some _ ->
      (* session.ts remove: interrupt + awaitIdle first (blocked
         permission/form asks settle so the drain can end), cancel
         owned jobs, clear environment, publish Deleted (permission
         reject + form cancel + transport close hooks), delete the
         parent before recursing into children. A drain removing
         its own session cannot await itself. *)
      ignore (Session_execution.interrupt session_id);
      Permission.reject_session session_id;
      Session_execution.settle_asks session_id;
      if not (Session_execution.is_owner session_id) then
        Session_execution.await_idle session_id;
      Background_jobs.cancel_session session_id;
      let child_sessions = children store session_id in
      Session_environment.clear Session_environment.global session_id;
      Hashtbl.remove store.table session_id;
      Session_execution.notify_deleted session_id;
      List.iter
        (fun child -> ignore (remove store (Session.id child)))
        child_sessions;
      Ok ()

let delete = remove

(* session.update (plugin/host.ts session.update, session.ts
   archive): title replaces when given; archived true stamps
   time.archived once (later updates keep the first stamp),
   archived false clears it. *)
let update store session_id ?title ?archived () =
  match get store session_id with
  | None -> Error (Not_found session_id)
  | Some session ->
      (match title with
       | Some title -> session.Session.title <- Some title
       | None -> ());
      (match archived with
       | Some true ->
           if session.Session.time_archived = None then
             session.Session.time_archived <- Some (Message.now_ms ())
       | Some false -> session.Session.time_archived <- None
       | None -> ());
      Session.touch session;
      Ok session

let archive store session_id = update store session_id ~archived:true ()
let unarchive store session_id = update store session_id ~archived:false ()

let append_message store session_id message =
  match get store session_id with
  | None -> Error (Not_found session_id)
  | Some session -> Ok (Session.add_message session message)

let messages store session_id ?(order = Desc) ?limit ?type_ () =
  match get store session_id with
  | None -> Error (Not_found session_id)
  | Some session ->
      let history = Session.history session in
      let filtered =
        match type_ with
        | None -> history
        | Some wanted ->
            List.filter
              (fun message -> Message.type_name message = wanted)
              history
      in
      let ordered =
        match order with Asc -> filtered | Desc -> List.rev filtered
      in
      Ok (match limit with None -> ordered | Some n -> take n ordered)
