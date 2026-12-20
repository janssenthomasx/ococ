(* Mirror stub for lib/session_store.ml: the lazy-cache
   semantics Store_wiring installs its backend into (get /
   put / cached / forget / mark_persisted / list merge /
   remove tree / take / title matching / hydrate eviction
   by count), transcribed from the real module. Threading,
   byte accounting and settle hooks are out of scope: the
   differential is single-threaded and byte caps never bind
   at scenario scale. *)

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

type entry = {
  session : Session.t;
  mutable last_access : int;
  mutable persisted : bool;
  mutable evicted : bool;
  mutable fingerprint : string;
}

type t = {
  table : (string, entry) Hashtbl.t;
  mutable backend : backend option;
  mutable clock : int;
  mutable max_hydrated : int;
}

let create_store () =
  {
    table = Hashtbl.create 16;
    backend = None;
    clock = 0;
    max_hydrated = 32;
  }

let set_backend store backend = store.backend <- Some backend

let set_cache_limits store ~max_hydrated ~max_hydrated_bytes =
  ignore max_hydrated_bytes;
  store.max_hydrated <- max_hydrated

let fingerprint session =
  Printf.sprintf "%d|%Ld|%s|%s|%s|%g|%s"
    (Session.count session) session.Session.time_updated
    (Option.value session.Session.title ~default:"")
    (Option.value session.Session.agent ~default:"")
    (match session.Session.model with
     | Some model -> model.Message.id ^ "/" ^ model.Message.providerID
     | None -> "")
    0.
    (match session.Session.time_archived with
     | Some t -> Int64.to_string t
     | None -> "")

let touch store entry =
  store.clock <- store.clock + 1;
  entry.last_access <- store.clock

let hydrated_count store =
  Hashtbl.fold
    (fun _ entry acc -> if entry.evicted then acc else acc + 1)
    store.table 0

let evict_locked store backend entry =
  let session = entry.session in
  let clean = fingerprint session = entry.fingerprint in
  if (not clean) && not (backend.save session) then false
  else begin
    if not clean then entry.fingerprint <- fingerprint session;
    session.Session.messages_rev <- [];
    session.Session.history_cache <- None;
    entry.evicted <- true;
    ignore store;
    true
  end

let evict_if_needed_locked store ~protect =
  match store.backend with
  | None -> ()
  | Some backend ->
      let rec loop () =
        if hydrated_count store <= store.max_hydrated then ()
        else
          let candidate =
            Hashtbl.fold
              (fun id entry acc ->
                if entry.evicted || not entry.persisted || id = protect then
                  acc
                else
                  match acc with
                  | None -> Some entry
                  | Some best ->
                      if entry.last_access < best.last_access then Some entry
                      else acc)
              store.table None
          in
          match candidate with
          | None -> ()
          | Some entry ->
              if evict_locked store backend entry then loop ()
              else begin
                touch store entry;
                loop ()
              end
      in
      loop ()

let insert_locked store ~persisted session =
  let id = Session.id session in
  let entry =
    {
      session;
      last_access = 0;
      persisted;
      evicted = false;
      fingerprint = fingerprint session;
    }
  in
  touch store entry;
  Hashtbl.replace store.table id entry;
  entry

let cached store session_id =
  match Hashtbl.find_opt store.table session_id with
  | Some entry ->
      touch store entry;
      Some entry.session
  | None -> None

let cached_ids store = Hashtbl.fold (fun id _ acc -> id :: acc) store.table []

(* Driver observability: (persisted, evicted) for a cached id. *)
let entry_state store session_id =
  match Hashtbl.find_opt store.table session_id with
  | Some entry -> Some (entry.persisted, entry.evicted)
  | None -> None

let forget store session_id = Hashtbl.remove store.table session_id

let mark_persisted store session_id =
  match Hashtbl.find_opt store.table session_id with
  | Some entry ->
      entry.persisted <- true;
      if not entry.evicted then entry.fingerprint <- fingerprint entry.session
  | None -> ()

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
      entry.fingerprint <- fingerprint entry.session;
      ignore store;
      true

let get store session_id =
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
          | None -> None))

let get_metadata store session_id =
  match Hashtbl.find_opt store.table session_id with
  | Some entry -> Some entry.session
  | None -> (
      match store.backend with
      | None -> None
      | Some backend -> backend.load_metadata session_id)

let put store session =
  let id = Session.id session in
  let persisted =
    match Hashtbl.find_opt store.table id with
    | Some old -> old.persisted && old.session == session
    | None -> false
  in
  ignore (insert_locked store ~persisted session);
  evict_if_needed_locked store ~protect:id;
  session

(* --- title matching (transcribed) --- *)

let decode s i =
  let n = String.length s in
  let byte j = Char.code s.[j] in
  let cont j = j < n && byte j >= 0x80 && byte j < 0xC0 in
  let c = byte i in
  if c < 0x80 then (c, 1)
  else if c >= 0xC2 && c < 0xE0 && cont (i + 1) then
    (((c land 0x1F) lsl 6) lor (byte (i + 1) land 0x3F), 2)
  else if
    c >= 0xE0 && c < 0xF0 && i + 2 < n && cont (i + 1) && cont (i + 2)
    && (match c with
       | 0xE0 -> byte (i + 1) >= 0xA0
       | 0xED -> byte (i + 1) < 0xA0
       | _ -> true)
  then
    ( ((c land 0x0F) lsl 12)
      lor ((byte (i + 1) land 0x3F) lsl 6)
      lor (byte (i + 2) land 0x3F),
      3 )
  else if
    c >= 0xF0 && c <= 0xF4 && i + 3 < n && cont (i + 1) && cont (i + 2)
    && cont (i + 3)
    && (match c with
       | 0xF0 -> byte (i + 1) >= 0x90
       | 0xF4 -> byte (i + 1) < 0x90
       | _ -> true)
  then
    ( ((c land 0x07) lsl 18)
      lor ((byte (i + 1) land 0x3F) lsl 12)
      lor ((byte (i + 2) land 0x3F) lsl 6)
      lor (byte (i + 3) land 0x3F),
      4 )
  else (0xFFFD, 1)

let codepoints s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let cp, step = decode s i in
      go (i + step) (cp :: acc)
  in
  go 0 []

let lowercase_cp cp =
  if cp >= 0x41 && cp <= 0x5A then [ cp + 32 ]
  else if cp = 0x130 then [ 0x69; 0x307 ]
  else if cp >= 0xC0 && cp <= 0xDE && cp <> 0xD7 then [ cp + 32 ]
  else if cp >= 0x100 && cp <= 0x12F && cp mod 2 = 0 then [ cp + 1 ]
  else if cp >= 0x132 && cp <= 0x137 && cp mod 2 = 0 then [ cp + 1 ]
  else if cp >= 0x139 && cp <= 0x148 && cp mod 2 = 1 then [ cp + 1 ]
  else if cp >= 0x14A && cp <= 0x177 && cp mod 2 = 0 then [ cp + 1 ]
  else if cp = 0x178 then [ 0xFF ]
  else if cp >= 0x179 && cp <= 0x17E && cp mod 2 = 1 then [ cp + 1 ]
  else if cp >= 0x391 && cp <= 0x3A1 then [ cp + 32 ]
  else if cp >= 0x3A3 && cp <= 0x3AB then [ cp + 32 ]
  else if cp >= 0x400 && cp <= 0x40F then [ cp + 80 ]
  else if cp >= 0x410 && cp <= 0x42F then [ cp + 32 ]
  else if cp >= 0xFF21 && cp <= 0xFF3A then [ cp + 32 ]
  else if cp = 0x212A then [ 0x6B ]
  else if cp = 0x212B then [ 0xE5 ]
  else [ cp ]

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
    ([ cp ] @ single (lowercase_cp cp) @ single (uppercase_cp cp))

let title_matches search title =
  let pattern = Array.of_list (codepoints search) in
  let text = Array.of_list (codepoints title) in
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
  && match search with
     | None | Some "" -> true
     | Some pattern ->
         Option.fold ~none:false
           ~some:(title_matches ("%" ^ pattern ^ "%"))
           session.Session.title

let list store ?(order = Desc) ?(parent = All) ?search ?directory ?project_id
    ?subpath ?archived ?(limit = 50) () =
  if limit <= 0 then []
  else
    let cached_sessions =
      Hashtbl.fold (fun _ entry acc -> entry.session :: acc) store.table []
    in
    let backend_rows =
      match store.backend with
      | None -> []
      | Some backend ->
          let fetch_limit =
            if limit >= max_int / 2 then max_int
            else limit + List.length cached_sessions
          in
          backend.list ~order ~parent ~search ~directory ~project_id ~subpath
            ~archived ~limit:fetch_limit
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

let children store session_id =
  list store ~parent:(Parent session_id) ~limit:max_int ()

let find_message_owner store message_id =
  let from_cache =
    Hashtbl.fold (fun _ entry acc -> entry.session :: acc) store.table []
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
      List.iteri
        (fun index id ->
          forget store id;
          if index = 0 then
            Option.iter
              (fun backend -> backend.remove session_id)
              store.backend)
        ids;
      Ok ()
