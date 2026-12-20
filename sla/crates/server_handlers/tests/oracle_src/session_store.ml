(* Oracle stub for Session_store: the no-backend semantics of
   lib/session_store.ml (cache is the only store), with an
   insertion-ordered list table for determinism. *)

type error = Not_found of string

type order = Asc | Desc

type parent_filter = All | Root | Parent of string

type backend = {
  load : string -> Session.t option;
  load_metadata : string -> Session.t option;
  list :
    order:order ->
    parent:parent_filter ->
    search:string option ->
    directory:string option ->
    project_id:string option ->
    subpath:string option ->
    archived:bool option ->
    limit:int ->
    Session.t list;
  save : Session.t -> bool;
  remove : string -> unit;
  message_owner : string -> (string * Message.t) option;
}

type t = { mutable table : Session.t list; mutable backend : backend option }

let create_store () = { table = []; backend = None }

let set_backend store backend = store.backend <- Some backend

let set_cache_limits _store ~max_hydrated:_ ~max_hydrated_bytes:_ = ()

let get store session_id =
  List.find_opt (fun session -> Session.id session = session_id) store.table

let load_uncached store session_id = get store session_id

let get_metadata store session_id = get store session_id

let is_cached store session_id = get store session_id <> None

let cached_ids store = List.map Session.id store.table

let forget store session_id =
  store.table <-
    List.filter (fun session -> Session.id session <> session_id) store.table

let put store session =
  let id = Session.id session in
  if List.exists (fun other -> Session.id other = id) store.table then
    store.table <-
      List.map
        (fun other -> if Session.id other = id then session else other)
        store.table
  else store.table <- store.table @ [ session ];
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

let uppercase_cp cp =
  if cp >= 0x61 && cp <= 0x7A then [ cp - 32 ]
  else if cp = 0xDF then [ 0x53; 0x53 ]
  else if cp = 0x131 then [ 0x49 ]
  else if cp = 0x17F then [ 0x53 ]
  else if cp >= 0xE0 && cp <= 0xFE && cp <> 0xF7 then [ cp - 32 ]
  else if cp = 0xFF then [ 0x178 ]
  else if cp = 0xB5 then [ 0x39C ]
  else if cp >= 0x101 && cp <= 0x12F && cp mod 2 = 1 then [ cp - 1 ]
  else if cp >= 0x133 && cp <= 0x137 && cp mod 2 = 1 then [ cp - 1 ]
  else if cp >= 0x13A && cp <= 0x148 && cp mod 2 = 0 then [ cp - 1 ]
  else if cp >= 0x14B && cp <= 0x177 && cp mod 2 = 1 then [ cp - 1 ]
  else if cp >= 0x17A && cp <= 0x17E && cp mod 2 = 0 then [ cp - 1 ]
  else if cp >= 0x3B1 && cp <= 0x3C1 then [ cp - 32 ]
  else if cp = 0x3C2 then [ 0x3A3 ]
  else if cp >= 0x3C3 && cp <= 0x3CB then [ cp - 32 ]
  else if cp >= 0x450 && cp <= 0x45F then [ cp - 80 ]
  else if cp >= 0x430 && cp <= 0x44F then [ cp - 32 ]
  else if cp >= 0xFF41 && cp <= 0xFF5A then [ cp - 32 ]
  else [ cp ]

let title_case_variants cp =
  let single = function [ one ] -> [ one ] | _ -> [] in
  List.fold_left
    (fun acc variant ->
      if List.mem variant acc then acc else acc @ [ variant ])
    []
    ([ cp ] @ single (Fuzzy.lowercase_cp cp) @ single (uppercase_cp cp))

let title_matches search title =
  let pattern = Array.of_list (Fuzzy.codepoints search) in
  let text = Array.of_list (Fuzzy.codepoints title) in
  let plen = Array.length pattern and tlen = Array.length text in
  let rec go pi ti =
    if pi = plen then ti = tlen
    else
      match pattern.(pi) with
      | 0x25 ->
          let rec try_from k =
            k <= tlen && (go (pi + 1) k || try_from (k + 1))
          in
          try_from ti
      | 0x5F -> ti < tlen && go (pi + 1) (ti + 1)
      | cp ->
          ti < tlen
          && List.mem text.(ti) (title_case_variants cp)
          && go (pi + 1) (ti + 1)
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

let matches ~parent ~search ~directory ~project_id ~subpath ~archived session =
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
  | None | Some "" -> true
  | Some pattern ->
      Option.fold ~none:false
        ~some:(title_matches ("%" ^ pattern ^ "%"))
        session.Session.title

let list store ?(order = Desc) ?(parent = All) ?search ?directory
    ?project_id ?subpath ?archived ?(limit = 50) () =
  if limit <= 0 then []
  else
    List.filter
      (matches ~parent ~search ~directory ~project_id ~subpath ~archived)
      store.table
    |> List.sort (compare_sessions order)
    |> take limit

let children store session_id =
  list store ~parent:(Parent session_id) ~limit:max_int ()

let find_message_owner store message_id =
  List.find_map
    (fun session ->
      Session.history session
      |> List.find_opt (fun message -> Message.id message = message_id)
      |> Option.map (fun message -> (Session.id session, message)))
    store.table

let remove store session_id =
  match get_metadata store session_id with
  | None -> Error (Not_found session_id)
  | Some _ ->
      let seen = ref [] in
      let rec collect id =
        if List.mem id !seen then []
        else begin
          seen := id :: !seen;
          id
          :: List.concat_map
               (fun child -> collect (Session.id child))
               (children store id)
        end
      in
      let ids = collect session_id in
      List.iteri
        (fun _index id ->
          ignore (Session_execution.interrupt id);
          Permission.reject_session id;
          Session_execution.settle_asks id;
          if not (Session_execution.is_owner id) then
            Session_execution.await_idle id;
          Background_jobs.cancel_session id;
          Session_environment.clear Session_environment.global id;
          forget store id;
          Session_execution.notify_deleted id)
        ids;
      Ok ()

let delete = remove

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
