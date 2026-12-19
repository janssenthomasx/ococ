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
   the creator supplies its own (session-metadata.ts).

   Lazy loading: a store may carry a [backend] (installed by
   Store_wiring over SQLite). The cache then holds only sessions
   materialized on demand; opening the store loads no session
   history at all, which keeps startup RSS independent of how many
   sessions/messages the database holds.

   - [get] on a cache miss loads that one session with full history
     through [backend.load], caches it, and returns it. An unknown
     id still returns [None]. Identity is stable once cached: later
     [get]s return the same object, so direct field mutation (the
     replica's pervasive style) stays visible to every holder.
   - [list]/[children] never load history and never cache what they
     return. They merge the cached sessions with metadata rows from
     [backend.list] (history-less copies, discarded after the call,
     so a later [get] still loads the real history instead of
     returning a history-less copy as if it were full). The cached
     copy wins for a given id, since it may carry unsaved mutations;
     filters, ordering, and limit are applied to the merged set.
     Callers that need a listed session's history (or will mutate /
     persist it) must re-[get] it by id; treating a listed metadata
     copy as the live session would lose its history.
   - [remove]/[update]/[append_message]/[messages] and [create]
     with a parentID work for not-yet-loaded sessions: existence
     and parent inheritance read metadata only, the rest go through
     [get]. [remove] also deletes through [backend.remove], so a
     removed session cannot resurrect on the next [get]/[list].

   Hydrate LRU: at most [max_hydrated] sessions (and roughly
   [max_hydrated_bytes] of history) stay materialized. Eviction
   drops only the history, never the session shell, so object
   identity and metadata mutations survive for live holders; the
   next [get] refills the same object from the backend, merging
   any messages appended while evicted. Only sessions known to be
   persisted are evictable (backend-loaded, or marked through
   [mark_persisted] after a write-through save): a never-persisted
   draft's history is the only copy and is never dropped. Before
   dropping, a session whose fingerprint changed since load/save
   is written back through [backend.save]; if that fails the
   session stays hydrated. Sessions with a running turn
   (Session_execution.is_active) are pinned. Without a backend
   nothing is evictable: the cache is the only store. *)

type error = Not_found of string

type order = Asc | Desc

type parent_filter = All | Root | Parent of string

(* Persistent backing installed by Store_wiring. All callbacks are
   total: a backend failure (closed store, unreadable row) reads as
   absence rather than raising into callers that speak [option].
   - [load]: full session with history, or [None] if unknown.
   - [load_metadata]: session row without history, uncached.
   - [list]: metadata rows satisfying the filters, ordered like
     [list] below, at most [limit] of them. The backend must apply
     the filters itself (including [subpath]/[search] corner cases
     its query language cannot express, by post-filtering), so the
     merged-limit argument in [list] holds.
   - [save]: write the session (metadata + history) through;
     false on failure, which keeps the session hydrated.
   - [remove]: persistent recursive delete; unknown ids are a no-op.
   - [message_owner]: owning session id and message for a message
     id, without materializing sessions. *)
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

(* One cached session. [evicted] means the history was dropped by
   the hydrate LRU and [session.messages_rev] holds only messages
   appended since (usually none); [get] refills it. [persisted]
   gates evictability; [fingerprint] is the load/save snapshot the
   save-on-evict check compares against. *)
type entry = {
  session : Session.t;
  mutable last_access : int;
  mutable bytes : int;
  mutable persisted : bool;
  mutable evicted : bool;
  mutable fingerprint : string;
}

type t = {
  table : (string, entry) Hashtbl.t;
  mutable backend : backend option;
  mutable clock : int;
  mutable hydrated_bytes_total : int;
  mutable max_hydrated : int;
  mutable max_hydrated_bytes : int;
  (* Guards [table] check/load/insert so two threads racing a cache
     miss materialize one object, not two divergent copies. Held
     across [backend.load] (which never calls back into the store)
     but never across settle/await in [remove]. *)
  mutex : Mutex.t;
}

(* Defaults: 32 hydrated histories / ~96MB estimated history bytes.
   Generous enough that interactive session switching never
   thrashes, far below the 1G RSS ceiling even with several large
   tool-output histories resident. *)
let default_max_hydrated = 32
let default_max_hydrated_bytes = 96 * 1024 * 1024

let create_store () =
  {
    table = Hashtbl.create 16;
    backend = None;
    clock = 0;
    hydrated_bytes_total = 0;
    max_hydrated = default_max_hydrated;
    max_hydrated_bytes = default_max_hydrated_bytes;
    mutex = Mutex.create ();
  }

let set_cache_limits store ~max_hydrated ~max_hydrated_bytes =
  store.max_hydrated <- max_hydrated;
  store.max_hydrated_bytes <- max_hydrated_bytes

let set_backend store backend = store.backend <- Some backend

let with_lock store f =
  Mutex.lock store.mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock store.mutex) f

(* Estimated resident history size. reachable_words traverses the
   message graph (strings are leaves); called on insert/refill and
   during eviction scans, never on the plain [get] hit path. *)
let estimate_bytes session =
  Obj.reachable_words (Obj.repr session.Session.messages_rev)
  * (Sys.word_size / 8)

(* Load/save snapshot for the save-on-evict check. Direct field
   mutation has no dirty tracking, so compare the fields callers
   actually mutate in place (title/agent/model/cost/archive stamps)
   plus history length and time_updated (add_message touches it).
   In-place message-content mutation mid-turn is covered by the
   is_active pin: a streaming session is never evicted. *)
let fingerprint session =
  Printf.sprintf "%d|%Ld|%s|%s|%s|%g|%s"
    (Session.count session) session.Session.time_updated
    (Option.value session.Session.title ~default:"")
    (Option.value session.Session.agent ~default:"")
    (match session.Session.model with
     | Some model -> model.Message.id ^ "/" ^ model.Message.providerID
     | None -> "")
    session.Session.cost
    (match session.Session.time_archived with
     | Some t -> Int64.to_string t
     | None -> "")

let touch store entry =
  store.clock <- store.clock + 1;
  entry.last_access <- store.clock

let hydrated_count_locked store =
  Hashtbl.fold
    (fun _ entry acc -> if entry.evicted then acc else acc + 1)
    store.table 0

let hydrated_count store =
  with_lock store (fun () -> hydrated_count_locked store)

let hydrated_bytes store = store.hydrated_bytes_total

(* Drop [entry]'s history. Caller holds the lock and has checked
   evictability. Save-on-evict first when the fingerprint moved;
   a failed save keeps the history resident. *)
let evict_locked store backend entry =
  let session = entry.session in
  let clean = fingerprint session = entry.fingerprint in
  if (not clean) && not (backend.save session) then false
  else begin
    if not clean then entry.fingerprint <- fingerprint session;
    session.Session.messages_rev <- [];
    session.Session.history_cache <- None;
    store.hydrated_bytes_total <-
      store.hydrated_bytes_total - entry.bytes;
    entry.bytes <- 0;
    entry.evicted <- true;
    true
  end

(* Enforce the hydrate caps, evicting least-recently-used histories
   first. [protect] (the session just accessed) and sessions with a
   running turn are pinned; drafts (not persisted) and backend-less
   stores never evict. A single history larger than the byte cap
   stays resident until a later access makes it evictable, so the
   caps bound the steady state, not one live session. *)
let evict_if_needed_locked store ~protect =
  match store.backend with
  | None -> ()
  | Some backend ->
      let rec loop () =
        let count = hydrated_count_locked store in
        if
          count <= store.max_hydrated
          && store.hydrated_bytes_total <= store.max_hydrated_bytes
        then ()
        else
          let candidate =
            Hashtbl.fold
              (fun id entry acc ->
                if
                  entry.evicted || not entry.persisted || id = protect
                  || Session_execution.is_active id
                then acc
                else
                  match acc with
                  | None -> Some entry
                  | Some best ->
                      if entry.last_access < best.last_access then
                        Some entry
                      else acc)
              store.table None
          in
          match candidate with
          | None -> ()
          | Some entry ->
              if evict_locked store backend entry then loop ()
              else
                (* Save failed: pin it for this pass by refreshing
                   its access stamp so the scan moves on instead of
                   retrying the same entry forever. *)
                touch store entry;
                loop ()
      in
      loop ()

let insert_locked store ~persisted session =
  let id = Session.id session in
  (match Hashtbl.find_opt store.table id with
   | Some old when not old.evicted ->
       store.hydrated_bytes_total <-
         store.hydrated_bytes_total - old.bytes
   | _ -> ());
  let entry =
    {
      session;
      last_access = 0;
      bytes = estimate_bytes session;
      persisted;
      evicted = false;
      fingerprint = fingerprint session;
    }
  in
  touch store entry;
  store.hydrated_bytes_total <-
    store.hydrated_bytes_total + entry.bytes;
  Hashtbl.replace store.table id entry;
  entry

(* Cached session shell, hydrated or history-evicted. Access
   through here counts as use for the LRU (append paths, wiring). *)
let cached store session_id =
  with_lock store (fun () ->
      match Hashtbl.find_opt store.table session_id with
      | Some entry ->
          touch store entry;
          Some entry.session
      | None -> None)

let is_cached store session_id =
  with_lock store (fun () -> Hashtbl.mem store.table session_id)

let cached_count store = with_lock store (fun () -> Hashtbl.length store.table)

let cached_ids store =
  with_lock store (fun () ->
      Hashtbl.fold (fun id _ acc -> id :: acc) store.table [])

(* Cache-only drop: no settle, no notify, no backend delete. For
   refresh paths that want the next [get] to reload from the
   backend while leaving persistent state alone. *)
let forget store session_id =
  with_lock store (fun () ->
      match Hashtbl.find_opt store.table session_id with
      | Some entry ->
          if not entry.evicted then
            store.hydrated_bytes_total <-
              store.hydrated_bytes_total - entry.bytes;
          Hashtbl.remove store.table session_id
      | None -> ())

(* Write-through save landed for this session: its history is now
   evictable, with the current state as the clean fingerprint. *)
let mark_persisted store session_id =
  with_lock store (fun () ->
      match Hashtbl.find_opt store.table session_id with
      | Some entry ->
          entry.persisted <- true;
          if not entry.evicted then
            entry.fingerprint <- fingerprint entry.session
      | None -> ())

(* Refill an evicted entry's history into the same object, merging
   messages appended while evicted (newest, not yet in the backend)
   after the loaded history. Metadata stays the shell's: it may
   carry unsaved mutations, and the cached copy wins as elsewhere.
   Returns false when the backend no longer has the session. *)
let refill_locked store backend entry =
  match backend.load (Session.id entry.session) with
  | None -> false
  | Some loaded ->
      let loaded_history = Session.history loaded in
      let loaded_ids = List.map Message.id loaded_history in
      let appended =
        List.rev entry.session.Session.messages_rev
        |> List.filter (fun m -> not (List.mem (Message.id m) loaded_ids))
      in
      entry.session.Session.messages_rev <-
        List.rev (loaded_history @ appended);
      entry.session.Session.history_cache <- None;
      entry.evicted <- false;
      entry.bytes <- estimate_bytes entry.session;
      store.hydrated_bytes_total <-
        store.hydrated_bytes_total + entry.bytes;
      entry.fingerprint <- fingerprint entry.session;
      true

let get store session_id =
  with_lock store (fun () ->
      match Hashtbl.find_opt store.table session_id with
      | Some entry when not entry.evicted ->
          touch store entry;
          Some entry.session
      | Some entry -> (
          match store.backend with
          | None ->
              touch store entry;
              Some entry.session
          | Some backend ->
              if refill_locked store backend entry then begin
                touch store entry;
                evict_if_needed_locked store ~protect:session_id;
                Some entry.session
              end
              else None)
      | None -> (
          match store.backend with
          | None -> None
          | Some backend -> (
              match backend.load session_id with
              | Some session ->
                  ignore (insert_locked store ~persisted:true session);
                  evict_if_needed_locked store ~protect:session_id;
                  Some session
              | None -> None)))

(* Full session without retaining it: the cached copy when present
   (unsaved mutations visible), otherwise a backend load that is
   not inserted into the cache. For whole-database scans (stats,
   search) that must see every history without pinning them all in
   RSS afterwards. The returned uncached copy must not be mutated
   or persisted as if it were the live session. A history-evicted
   cached shell is refilled first (it is the live object), which
   counts as use for the LRU. *)
let load_uncached store session_id =
  match
    with_lock store (fun () -> Hashtbl.find_opt store.table session_id)
  with
  | Some entry when not entry.evicted ->
      with_lock store (fun () -> touch store entry);
      Some entry.session
  | Some _ -> get store session_id
  | None -> (
      match store.backend with
      | None -> None
      | Some backend -> backend.load session_id)

(* Metadata without history and without caching: cached copy when
   present, else the backend row. Existence checks and parent
   inheritance use this so they never pull a history in. Does not
   count as LRU use. *)
let get_metadata store session_id =
  match
    with_lock store (fun () -> Hashtbl.find_opt store.table session_id)
  with
  | Some entry -> Some entry.session
  | None -> (
      match store.backend with
      | None -> None
      | Some backend -> backend.load_metadata session_id)

(* Insert/replace a locally-held session. Not evictable until
   [mark_persisted]: the caller may hold the only copy. Replacing
   an entry with the same object keeps its persisted flag. *)
let put store session =
  with_lock store (fun () ->
      let id = Session.id session in
      let persisted =
        match Hashtbl.find_opt store.table id with
        | Some old -> old.persisted && old.session == session
        | None -> false
      in
      ignore (insert_locked store ~persisted session);
      evict_if_needed_locked store ~protect:id);
  session

let create store ?id ?parentID ?projectID ?agent ?model ?title ?location
    ?subpath ?metadata ?permissions () =
  let session_id =
    match id with Some id -> id | None -> Message.create_session_id ()
  in
  match get store session_id with
  | Some recorded -> Ok recorded
  | None -> (
      (* Parent inheritance needs only the parent's metadata; do
         not materialize its history just to create a child. *)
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
              ?permissions:
                (match permissions with
                 | Some _ -> permissions
                 | None ->
                     Option.bind parent (fun p -> p.Session.permissions))
              session_id
          in
          Ok (put store session))

(* store.ts titlePattern: a search character matches itself plus its
   single-character lower/upper forms (JS toLowerCase/toUpperCase,
   multi-character forms dropped); % and _ are the only wildcards.
   Lowercase reuses Fuzzy.lowercase_cp's ranges; uppercase mirrors
   them plus the single-character specials. *)
let uppercase_cp cp =
  if cp >= 0x61 && cp <= 0x7A then [ cp - 32 ]
  else if cp = 0xDF then [ 0x53; 0x53 ] (* ß -> SS, dropped by caller *)
  else if cp = 0x131 then [ 0x49 ] (* ı -> I *)
  else if cp = 0x17F then [ 0x53 ] (* ſ -> S *)
  else if cp >= 0xE0 && cp <= 0xFE && cp <> 0xF7 then [ cp - 32 ]
  else if cp = 0xFF then [ 0x178 ]
  else if cp = 0xB5 then [ 0x39C ] (* µ -> Μ *)
  else if cp >= 0x101 && cp <= 0x12F && cp mod 2 = 1 then [ cp - 1 ]
  else if cp >= 0x133 && cp <= 0x137 && cp mod 2 = 1 then [ cp - 1 ]
  else if cp >= 0x13A && cp <= 0x148 && cp mod 2 = 0 then [ cp - 1 ]
  else if cp >= 0x14B && cp <= 0x177 && cp mod 2 = 1 then [ cp - 1 ]
  else if cp >= 0x17A && cp <= 0x17E && cp mod 2 = 0 then [ cp - 1 ]
  else if cp >= 0x3B1 && cp <= 0x3C1 then [ cp - 32 ]
  else if cp = 0x3C2 then [ 0x3A3 ] (* ς -> Σ *)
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

(* % matches any run, _ matches one character (code point),
   case-insensitive, as in the original title search. *)
let title_matches search title =
  let pattern = Array.of_list (Fuzzy.codepoints search) in
  let text = Array.of_list (Fuzzy.codepoints title) in
  let plen = Array.length pattern and tlen = Array.length text in
  let rec go pi ti =
    if pi = plen then ti = tlen
    else
      match pattern.(pi) with
      | 0x25 (* % *) ->
          let rec try_from k =
            k <= tlen && (go (pi + 1) k || try_from (k + 1))
          in
          try_from ti
      | 0x5F (* _ *) -> ti < tlen && go (pi + 1) (ti + 1)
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
    let cached_sessions =
      with_lock store (fun () ->
          Hashtbl.fold (fun _ entry acc -> entry.session :: acc) store.table [])
    in
    let backend_rows =
      match store.backend with
      | None -> []
      | Some backend ->
          (* Fetch [limit + cached] metadata rows. A backend row is
             dropped from the merge only when its id is cached (the
             cached copy, evaluated separately, wins), so at most
             [cached] fetched rows can be dropped; the remaining
             fetched rows still cover the merged top-[limit]: any
             backend-only row beyond the fetch has at least [limit]
             backend-only rows ranked above it in the same order.
             Cached sessions that match only through unsaved
             mutations enter through the cached side and need no
             backend slot. *)
          let fetch_limit =
            if limit >= max_int / 2 then max_int
            else limit + List.length cached_sessions
          in
          backend.list ~order ~parent ~search ~directory ~project_id
            ~subpath ~archived ~limit:fetch_limit
    in
    let cached_ids =
      List.fold_left
        (fun acc session -> Session.id session :: acc)
        [] cached_sessions
    in
    let merged =
      List.filter
        (matches ~parent ~search ~directory ~project_id ~subpath ~archived)
        cached_sessions
      @ List.filter
          (fun session ->
            (not (List.mem (Session.id session) cached_ids))
            && matches ~parent ~search ~directory ~project_id ~subpath
                 ~archived session)
          backend_rows
    in
    merged |> List.sort (compare_sessions order) |> take limit

let children store session_id = list store ~parent:(Parent session_id) ~limit:max_int ()

(* Message-id owner lookup without materializing every session:
   cached histories first (they may hold unsaved messages), then
   the backend's indexed lookup. *)
let find_message_owner store message_id =
  let from_cache =
    with_lock store (fun () ->
        Hashtbl.fold (fun _ entry acc -> entry.session :: acc) store.table [])
    |> List.find_map (fun session ->
           Session.history session
           |> List.find_opt (fun message -> Message.id message = message_id)
           |> Option.map (fun message -> (Session.id session, message)))
  in
  match from_cache with
  | Some _ as found -> found
  | None -> (
      match store.backend with
      | None -> None
      | Some backend -> backend.message_owner message_id)

let remove store session_id =
  match get_metadata store session_id with
  | None -> Error (Not_found session_id)
  | Some _ ->
      (* Collect the descendant tree (preorder: parent before
         children) before any deletion: the backend delete is
         recursive, so unloaded descendants would otherwise be
         gone before their settle/notify could run. [children]
         merges cached and backend metadata, so unloaded
         descendants are included without loading histories. *)
      let seen = Hashtbl.create 16 in
      let rec collect id =
        if Hashtbl.mem seen id then []
        else begin
          Hashtbl.add seen id ();
          id
          :: List.concat_map
               (fun child -> collect (Session.id child))
               (children store id)
        end
      in
      let ids = collect session_id in
      (* session.ts remove: interrupt + awaitIdle first (blocked
         permission/form asks settle so the drain can end), cancel
         owned jobs, clear environment, publish Deleted (permission
         reject + form cancel + transport close hooks), delete the
         parent before recursing into children. A drain removing
         its own session cannot await itself. The persistent delete
         runs once, for the root, after its cache entry drops and
         before Deleted publishes, mirroring Store_wiring's old
         DB-first order closely enough that hooks never observe a
         half-deleted tree in the database. *)
      List.iteri
        (fun index id ->
          ignore (Session_execution.interrupt id);
          Permission.reject_session id;
          Session_execution.settle_asks id;
          if not (Session_execution.is_owner id) then
            Session_execution.await_idle id;
          Background_jobs.cancel_session id;
          Session_environment.clear Session_environment.global id;
          forget store id;
          if index = 0 then
            Option.iter
              (fun backend -> backend.remove session_id)
              store.backend;
          Session_execution.notify_deleted id)
        ids;
      Ok ()

let delete = remove

(* session.update (plugin/host.ts session.update, session.ts
   archive): title replaces when given; archived true stamps
   time.archived once (later updates keep the first stamp),
   archived false clears it. Goes through [get], so updating an
   unloaded session materializes it (with history) first. *)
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
