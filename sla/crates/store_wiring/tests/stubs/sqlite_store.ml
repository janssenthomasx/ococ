(* Mirror stub for lib/sqlite_store.ml: an in-memory disk
   registry standing in for the sqlite3 CLI backend. Only
   the surface Store_wiring (and the Migrations mirror)
   exercises is implemented, with the real module's
   observable semantics: error shapes, cli_path / sql_text
   encodings, full_tables, credential ordering and
   activation rules, session list filters/order/limits,
   append seq allocation, closed-connection respawn for
   file databases and the :memory: reopen refusal.
   The oracle driver seeds disks through [Mirror] and
   materializes a real sqlite file from the same state so
   Store_wiring.probe runs against real sqlite3 output. *)

type error =
  | Sqlite_error of string
  | Not_found of string
  | Decode_error of string
  | Invalid of string

let error_to_string = function
  | Sqlite_error message -> message
  | Not_found id -> "not found: " ^ id
  | Decode_error message -> message
  | Invalid message -> message

let ( let* ) = Result.bind

let cli_path path =
  if path = ":memory:" || path = "" || path.[0] <> '-' then path
  else "./" ^ path

let hex_encode s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let hex_decode s =
  let digit c =
    match c with
    | '0' .. '9' -> Char.code c - Char.code '0'
    | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
    | _ -> invalid_arg "bad hex"
  in
  if String.length s mod 2 <> 0 then invalid_arg "bad hex";
  String.init (String.length s / 2) (fun i ->
      Char.chr ((digit s.[2 * i] * 16) + digit s.[(2 * i) + 1]))

let sql_text s = "CAST(x'" ^ hex_encode s ^ "' AS TEXT)"
let sql_text_opt = function None -> "NULL" | Some s -> sql_text s
let sql_int64 v = Int64.to_string v
let sql_int v = string_of_int v
let sql_bool v = if v then "1" else "0"

let full_tables =
  [ "account_state"; "account"; "control_account"; "artifact"; "automation"; "blob_v2"; "codemode_repl_blob_ref"; "codemode_repl_blob"; "codemode_repl_session"; "credential"; "env_secret"; "event_sequence"; "event"; "job"; "kv"; "machine"; "permission"; "project_directory"; "project"; "blob_ref_v2"; "instruction_blob"; "instruction_entry"; "instruction_state"; "blob_ref"; "blob"; "session_asset"; "session_inbox"; "session_message"; "session_part"; "session_v2"; "space"; "workspace"; "worktree" ]

type session_location = {
  project_id : string;
  directory : string;
  slug : string;
  version : string;
  workspace_id : string option;
  path : string option;
}

(* --- mirror disk state --- *)

type cred_row = {
  cid : string;
  cintegration : string option;
  clabel : string;
  cvalue : string;
  cactive : int option;
  ccreated : int64;
  cseq : int;
}

type sess_row = {
  sid : string;
  sparent : string option;
  sproject : string;
  sdirectory : string;
  sworkspace : string option;
  spath : string option;
  sslug : string;
  sversion : string;
  stitle : string option;
  sagent : string option;
  smodel : Message.model_ref option;
  screated : int64;
  supdated : int64;
  sarchived : int64 option;
  smsgs : (int * Message.t) list;
}

type instr_row = {
  isession : string;
  ikey : string;
  ivalue : string option;
  iremoved : bool;
}

type project_row = {
  pid : string;
  pworktree : string;
  pvcs : string option;
  pname : string option;
  pcreated : int64;
  pupdated : int64;
}

type drizzle =
  | No_drizzle
  | Drizzle_names of string option list
  | Drizzle_created of string list

type file_state = Absent | Zero | Corrupt | Normal

type disk = {
  dpath : string;
  dtables : string list ref;
  djournal : string list ref;
  ddrizzle : drizzle ref;
  dcreds : cred_row list ref;
  dcred_seq : int ref;
  dsessions : sess_row list ref;
  dinstr : instr_row list ref;
  dprojects : project_row list ref;
  dkv : (string * string) list ref;
  dauth : (string * string) list ref;
  dfile : file_state ref;
  dlog : string list ref;
  dfail_tags : string list ref;
  dfail_migrations : string list ref;
  dfail_open : bool ref;
}

let registry : (string, disk) Hashtbl.t = Hashtbl.create 16
let memory_counter = ref 0

let fresh_disk path =
  {
    dpath = path;
    dtables = ref [];
    djournal = ref [];
    ddrizzle = ref No_drizzle;
    dcreds = ref [];
    dcred_seq = ref 0;
    dsessions = ref [];
    dinstr = ref [];
    dprojects = ref [];
    dkv = ref [];
    dauth = ref [];
    dfile = ref Absent;
    dlog = ref [];
    dfail_tags = ref [];
    dfail_migrations = ref [];
    dfail_open = ref false;
  }

let disk_of_path path =
  match Hashtbl.find_opt registry path with
  | Some disk -> disk
  | None ->
      let disk = fresh_disk path in
      Hashtbl.replace registry path disk;
      disk

type t = {
  path : string;
  disk : disk;
  schema : bool;
  mutable closed : bool;
  mutable media_blob : bool;
  mutable blob_dir : string option;
}

let contains hay needle =
  let n = String.length hay and m = String.length needle in
  let rec go i =
    if i + m > n then false
    else if String.sub hay i m = needle then true
    else go (i + 1)
  in
  m = 0 || go 0

let cast_literals sql =
  let out = ref [] in
  let n = String.length sql in
  let i = ref 0 in
  while !i < n do
    if !i + 7 < n && String.sub sql !i 7 = "CAST(x'" then begin
      let j = ref (!i + 7) in
      while !j < n && sql.[!j] <> '\'' do
        incr j
      done;
      out := hex_decode (String.sub sql (!i + 7) (!j - !i - 7)) :: !out;
      i := !j
    end
    else incr i
  done;
  List.rev !out

let apply_schema disk =
  List.iter
    (fun table ->
      if not (List.mem table !(disk.dtables)) then
        disk.dtables := !(disk.dtables) @ [ table ])
    full_tables

let open_store ?(sqlite3 = "sqlite3") ?(schema = true) path =
  ignore sqlite3;
  if path = ":memory:" then begin
    incr memory_counter;
    let disk = fresh_disk (Printf.sprintf ":memory:#%d" !memory_counter) in
    if schema then apply_schema disk;
    Ok { path; disk; schema; closed = false; media_blob = false; blob_dir = None }
  end
  else
    let disk = disk_of_path path in
    if !(disk.dfail_open) then Error (Sqlite_error "scripted failure: open")
    else begin
      if schema then apply_schema disk;
      if !(disk.dfile) = Absent then disk.dfile := Normal;
      Ok { path; disk; schema; closed = false; media_blob = false; blob_dir = None }
    end

let close store = store.closed <- true

let ensure_conn store =
  if not store.closed then Ok ()
  else if store.path = ":memory:" then
    Error
      (Sqlite_error
         "sqlite3 connection is closed and :memory: cannot be reopened")
  else begin
    store.closed <- false;
    if store.schema then apply_schema store.disk;
    Ok ()
  end

let fail_check store text =
  match
    List.find_opt (fun tag -> contains text tag) !(store.disk.dfail_tags)
  with
  | Some tag -> Error (Sqlite_error ("scripted failure: " ^ tag))
  | None -> Ok ()

let fail_op store op =
  if List.mem op !(store.disk.dfail_tags) then
    Error (Sqlite_error ("scripted failure: " ^ op))
  else Ok ()

let journal_add disk id =
  if not (List.mem "migration" !(disk.dtables)) then
    disk.dtables := !(disk.dtables) @ [ "migration" ];
  if not (List.mem id !(disk.djournal)) then
    disk.djournal := !(disk.djournal) @ [ id ]

let exec store script =
  let* () = ensure_conn store in
  store.disk.dlog := !(store.disk.dlog) @ [ script ];
  let* () = fail_check store script in
  let disk = store.disk in
  if contains script "CREATE TABLE IF NOT EXISTS \"migration\"" then begin
    if not (List.mem "migration" !(disk.dtables)) then
      disk.dtables := !(disk.dtables) @ [ "migration" ];
    Ok []
  end
  else if contains script "SELECT name," then begin
    (match !(disk.ddrizzle) with
     | Drizzle_names names ->
         List.iter
           (function Some name -> journal_add disk name | None -> ())
           names
     | _ -> ());
    Ok []
  end
  else if contains script "INTO \"migration\"" then begin
    List.iter (journal_add disk) (cast_literals script);
    Ok []
  end
  else Ok []

let query store _columns rest =
  let* () = ensure_conn store in
  let* () = fail_check store rest in
  if contains rest "ORDER BY id ASC" then
    Ok
      (List.map
         (fun id -> [ Some id ])
         (List.sort String.compare !(store.disk.djournal)))
  else if contains rest "\"migration\"" then
    Ok (List.map (fun id -> [ Some id ]) !(store.disk.djournal))
  else Ok []

let now_ms () = Message.now_ms ()

(* --- sessions --- *)

let find_row disk id = List.find_opt (fun row -> row.sid = id) !(disk.dsessions)

let session_of_row row =
  let session =
    Session.create ?parentID:row.sparent ~projectID:row.sproject
      ?agent:row.sagent ?model:row.smodel ?title:row.stitle
      ~location:
        { Session.directory = row.sdirectory; workspaceID = row.sworkspace }
      ?subpath:row.spath ~time_created:row.screated
      ~time_updated:row.supdated ?time_archived:row.sarchived row.sid
  in
  session

let session_with_history row =
  let session = session_of_row row in
  let ordered =
    List.sort (fun (a, _) (b, _) -> compare a b) row.smsgs
    |> List.map snd
  in
  session.Session.messages_rev <- List.rev ordered;
  session

let get_session store session_id =
  let* () = ensure_conn store in
  let* () = fail_op store "get_session" in
  match find_row store.disk session_id with
  | None -> Ok None
  | Some row -> Ok (Some (session_with_history row))

let get_session_metadata store session_id =
  let* () = ensure_conn store in
  let* () = fail_op store "get_session_metadata" in
  match find_row store.disk session_id with
  | None -> Ok None
  | Some row -> Ok (Some (session_of_row row))

let row_of_session ?location (session : Session.t) existing =
  let project_id, directory, workspace_id, path, slug, version =
    match location with
    | Some loc ->
        ( loc.project_id,
          loc.directory,
          loc.workspace_id,
          loc.path,
          loc.slug,
          loc.version )
    | None -> (
        match existing with
        | Some row when session.Session.projectID = Session.global_project_id ->
            ( row.sproject,
              row.sdirectory,
              row.sworkspace,
              row.spath,
              row.sslug,
              row.sversion )
        | _ ->
            ( session.Session.projectID,
              session.Session.location.directory,
              session.Session.location.workspaceID,
              session.Session.subpath,
              (match existing with Some row -> row.sslug | None -> ""),
              (match existing with Some row -> row.sversion | None -> "") ))
  in
  {
    sid = session.Session.id;
    sparent = session.Session.parentID;
    sproject = project_id;
    sdirectory = directory;
    sworkspace = workspace_id;
    spath = path;
    sslug = slug;
    sversion = version;
    stitle = session.Session.title;
    sagent = session.Session.agent;
    smodel = session.Session.model;
    screated =
      (match existing with
       | Some row -> row.screated
       | None -> session.Session.time_created);
    supdated = session.Session.time_updated;
    sarchived = session.Session.time_archived;
    smsgs = (match existing with Some row -> row.smsgs | None -> []);
  }

let put_session store ?location (session : Session.t) =
  let* () = ensure_conn store in
  let disk = store.disk in
  match find_row disk session.Session.id with
  | Some existing ->
      let row = row_of_session ?location session (Some existing) in
      disk.dsessions :=
        List.map (fun r -> if r.sid = row.sid then row else r) !(disk.dsessions);
      Ok session
  | None -> (
      match location with
      | None ->
          Error
            (Invalid
               "session_location is required to insert a new session row \
                (project_id, directory, slug, version are NOT NULL)")
      | Some _ ->
          let row = row_of_session ?location session None in
          disk.dsessions := !(disk.dsessions) @ [ row ];
          Ok session)

let save_session store ?location (session : Session.t) =
  let* () = ensure_conn store in
  let* () = fail_op store "save_session" in
  let* _ = put_session store ?location session in
  let disk = store.disk in
  let indexed = List.mapi (fun seq message -> (seq, message)) (Session.history session) in
  disk.dsessions :=
    List.map
      (fun r -> if r.sid = session.Session.id then { r with smsgs = indexed } else r)
      !(disk.dsessions);
  Ok session

let create_session store ?id ?parentID ?agent ?model ?title ~location () =
  let* () = ensure_conn store in
  let session_id =
    match id with Some id -> id | None -> Message.create_session_id ()
  in
  let* existing = get_session store session_id in
  match existing with
  | Some recorded -> Ok recorded
  | None ->
      let parent_ok =
        match parentID with
        | None -> true
        | Some parent_id -> find_row store.disk parent_id <> None
      in
      if not parent_ok then
        Error (Not_found (Option.value parentID ~default:""))
      else
        let session = Session.create ?parentID ?agent ?model ?title session_id in
        put_session store ~location session

let list_sessions store ?(order = Session_store.Desc)
    ?(parent = Session_store.All) ?search ?directory ?project_id ?archived
    ?(limit = 50) () =
  let* () = ensure_conn store in
  let* () = fail_op store "list_sessions" in
  let matches row =
    (match parent with
     | Session_store.All -> true
     | Session_store.Root -> row.sparent = None
     | Session_store.Parent parent_id -> row.sparent = Some parent_id)
    && (match search with
        | Some pattern when pattern <> "" ->
            (match row.stitle with
             | Some title ->
                 Session_store.title_matches ("%" ^ pattern ^ "%") title
             | None -> false)
        | _ -> true)
    && (match directory with
        | Some d -> row.sdirectory = d
        | None -> true)
    && (match project_id with
        | Some p -> row.sproject = p
        | None -> true)
    && (match archived with
        | Some true -> row.sarchived <> None
        | Some false -> row.sarchived = None
        | None -> true)
  in
  let sorted =
    List.filter matches !(store.disk.dsessions)
    |> List.sort (fun a b ->
           let by_updated = Int64.compare a.supdated b.supdated in
           let by =
             if by_updated <> 0 then by_updated
             else String.compare a.sid b.sid
           in
           match order with Session_store.Asc -> by | Desc -> -by)
  in
  let limited =
    if limit < 0 then sorted else Session_store.take limit sorted
  in
  Ok (List.map session_of_row limited)

let children store session_id =
  list_sessions store ~parent:(Session_store.Parent session_id) ~limit:max_int
    ()

let remove_session store session_id =
  let* () = ensure_conn store in
  let* () = fail_op store "remove_session" in
  let disk = store.disk in
  if find_row disk session_id = None then Error (Not_found session_id)
  else begin
    let rec collect acc id =
      if List.mem id acc then acc
      else
        List.fold_left collect (id :: acc)
          (List.filter_map
             (fun row -> if row.sparent = Some id then Some row.sid else None)
             !(disk.dsessions))
    in
    let ids = collect [] session_id in
    disk.dsessions :=
      List.filter (fun row -> not (List.mem row.sid ids)) !(disk.dsessions);
    disk.dinstr :=
      List.filter (fun row -> not (List.mem row.isession ids)) !(disk.dinstr);
    Ok ()
  end

let append_message store session_id message =
  let* () = ensure_conn store in
  let* () = fail_op store "append_message" in
  let disk = store.disk in
  match find_row disk session_id with
  | None -> Error (Not_found session_id)
  | Some row ->
      if
        List.exists
          (fun (_, m) -> Message.id m = Message.id message)
          row.smsgs
      then
        Error (Sqlite_error "UNIQUE constraint failed: session_message.id")
      else
        let seq =
          List.fold_left (fun acc (s, _) -> max acc (s + 1)) 0 row.smsgs
        in
        disk.dsessions :=
          List.map
            (fun r ->
              if r.sid = session_id then
                {
                  r with
                  smsgs = r.smsgs @ [ (seq, message) ];
                  supdated = now_ms ();
                }
              else r)
            !(disk.dsessions);
        Ok seq

let messages store session_id ?(order = Session_store.Desc) ?limit ?type_ () =
  let* () = ensure_conn store in
  let* () = fail_op store "messages" in
  match find_row store.disk session_id with
  | None -> Error (Not_found session_id)
  | Some row ->
      let filtered =
        List.filter
          (fun (_, m) ->
            match type_ with
            | None -> true
            | Some wanted -> Message.type_name m = wanted)
          row.smsgs
      in
      let sorted =
        List.sort
          (fun (a, _) (b, _) ->
            match order with
            | Session_store.Asc -> compare a b
            | Desc -> compare b a)
          filtered
      in
      let limited =
        match limit with
        | None -> sorted
        | Some n -> if n < 0 then sorted else Session_store.take n sorted
      in
      Ok (List.map snd limited)

let get_message store message_id =
  let* () = ensure_conn store in
  let* () = fail_op store "get_message" in
  let found =
    List.find_map
      (fun row ->
        List.find_map
          (fun (_, m) ->
            if Message.id m = message_id then Some (row.sid, m) else None)
          row.smsgs)
      !(store.disk.dsessions)
  in
  Ok found

(* --- instruction entries --- *)

let instruction_entries store session_id =
  let* () = ensure_conn store in
  Ok
    (List.filter_map
       (fun row ->
         if row.isession <> session_id then None
         else if row.iremoved then None
         else
           match row.ivalue with
           | Some value when value <> "" -> (
               match Json.parse value with
               | Ok json -> Some (row.ikey, json)
               | Error _ -> None)
           | _ -> None)
       !(store.disk.dinstr))

let instruction_entry_put store session_id key value =
  let* () = ensure_conn store in
  let disk = store.disk in
  let stored =
    match value with
    | Some json -> (Some (Json.to_string json), false)
    | None -> (None, true)
  in
  if
    List.exists
      (fun row -> row.isession = session_id && row.ikey = key)
      !(disk.dinstr)
  then
    disk.dinstr :=
      List.map
        (fun row ->
          if row.isession = session_id && row.ikey = key then
            { row with ivalue = fst stored; iremoved = snd stored }
          else row)
        !(disk.dinstr)
  else
    disk.dinstr :=
      !(disk.dinstr)
      @ [
          {
            isession = session_id;
            ikey = key;
            ivalue = fst stored;
            iremoved = snd stored;
          };
        ];
  Ok ()

let set_media_blob store ~enabled ~blob_dir =
  store.media_blob <- enabled;
  store.blob_dir <- blob_dir

let upsert_project store ~id ~worktree ?vcs ?name () =
  let* () = ensure_conn store in
  let disk = store.disk in
  let now = now_ms () in
  if List.exists (fun p -> p.pid = id) !(disk.dprojects) then
    disk.dprojects :=
      List.map
        (fun p -> if p.pid = id then { p with pvcs = vcs; pupdated = now } else p)
        !(disk.dprojects)
  else
    disk.dprojects :=
      !(disk.dprojects)
      @ [
          {
            pid = id;
            pworktree = worktree;
            pvcs = vcs;
            pname = name;
            pcreated = now;
            pupdated = now;
          };
        ];
  Ok ()

(* --- credentials --- *)

let cred_of_row row =
  match row.cintegration with
  | None -> Ok None
  | Some integration_id -> (
      match Credential.value_of_string row.cvalue with
      | Ok value ->
          Ok
            (Some
               {
                 Credential.id = row.cid;
                 integration_id;
                 label = row.clabel;
                 active = (row.cactive = Some 1);
                 value;
               })
      | Error message -> Error (Decode_error message))

let active_rank = function None -> 0 | Some 0 -> 1 | Some _ -> 2

let credential_rows store rows =
  let sorted =
    List.sort
      (fun a b ->
        let by_active = compare (active_rank a.cactive) (active_rank b.cactive) in
        if by_active <> 0 then by_active
        else
          let by_created = Int64.compare a.ccreated b.ccreated in
          if by_created <> 0 then by_created
          else String.compare a.cid b.cid)
      rows
  in
  let rec go = function
    | [] -> Ok []
    | row :: rest ->
        let* rest = go rest in
        let* entry = cred_of_row row in
        Ok (match entry with Some entry -> entry :: rest | None -> rest)
  in
  go sorted

let credential_all store =
  let* () = ensure_conn store in
  let* () = fail_op store "credential_all" in
  credential_rows store !(store.disk.dcreds)

let credential_list store integration_id =
  let* () = ensure_conn store in
  credential_rows store
    (List.filter
       (fun row -> row.cintegration = Some integration_id)
       !(store.disk.dcreds))

let credential_get store id =
  let* () = ensure_conn store in
  match List.find_opt (fun row -> row.cid = id) !(store.disk.dcreds) with
  | None -> Ok None
  | Some row -> cred_of_row row

let credential_active store integration_id =
  let* () = ensure_conn store in
  let candidates =
    List.filter
      (fun row -> row.cintegration = Some integration_id)
      !(store.disk.dcreds)
    |> List.sort (fun a b ->
           let by_active =
             compare (active_rank b.cactive) (active_rank a.cactive)
           in
           if by_active <> 0 then by_active
           else
             let by_created = Int64.compare b.ccreated a.ccreated in
             if by_created <> 0 then by_created
             else String.compare b.cid a.cid)
  in
  match candidates with
  | [] -> Ok None
  | row :: _ -> cred_of_row row

let set_cred_active store integration_id active_id =
  store.disk.dcreds :=
    List.map
      (fun row ->
        if row.cintegration = Some integration_id then
          { row with cactive = Some (if row.cid = active_id then 1 else 0) }
        else row)
      !(store.disk.dcreds)

let credential_create store ?id ?label ?activate ~integration_id value =
  let* () = ensure_conn store in
  let* () = fail_op store "credential_create" in
  let id = Option.value id ~default:(Credential.create_id ()) in
  if List.exists (fun row -> row.cid = id) !(store.disk.dcreds) then
    Error (Invalid ("credential already exists: " ^ id))
  else
    let* current = credential_active store integration_id in
    let activate =
      match activate with Some false -> Option.is_none current | _ -> true
    in
    let entry =
      {
        Credential.id;
        integration_id;
        label = Option.value label ~default:"default";
        active = activate;
        value;
      }
    in
    (if activate then set_cred_active store integration_id id
     else
       match current with
       | Some current when not current.Credential.active ->
           store.disk.dcreds :=
             List.map
               (fun row ->
                 if row.cid = current.Credential.id then
                   { row with cactive = Some 1 }
                 else row)
               !(store.disk.dcreds)
       | _ -> ());
    store.disk.dcred_seq := !(store.disk.dcred_seq) + 1;
    store.disk.dcreds :=
      !(store.disk.dcreds)
      @ [
          {
            cid = id;
            cintegration = Some integration_id;
            clabel = entry.Credential.label;
            cvalue = Credential.value_to_string value;
            cactive = Some (if activate then 1 else 0);
            ccreated = now_ms ();
            cseq = !(store.disk.dcred_seq);
          };
        ];
    Ok entry

let credential_activate store id =
  let* () = ensure_conn store in
  let* entry = credential_get store id in
  match entry with
  | None -> Ok false
  | Some entry ->
      let* current = credential_active store entry.Credential.integration_id in
      (match current with
       | Some current when current.Credential.id = id -> Ok true
       | _ ->
           set_cred_active store entry.Credential.integration_id id;
           Ok true)

let credential_update store id ?label ?value () =
  let* () = ensure_conn store in
  let* entry = credential_get store id in
  match entry with
  | None -> Ok false
  | Some entry ->
      if label = None && value = None then Ok true
      else if label = Some entry.Credential.label && value = None then
        Ok true
      else begin
        store.disk.dcreds :=
          List.map
            (fun row ->
              if row.cid = id then
                {
                  row with
                  clabel = Option.value label ~default:row.clabel;
                  cvalue =
                    (match value with
                     | Some value -> Credential.value_to_string value
                     | None -> row.cvalue);
                }
              else row)
            !(store.disk.dcreds);
        Ok true
      end

let credential_remove store id =
  let* () = ensure_conn store in
  let* entry = credential_get store id in
  match entry with
  | None ->
      if not (List.exists (fun row -> row.cid = id) !(store.disk.dcreds))
      then Ok false
      else begin
        store.disk.dcreds :=
          List.filter (fun row -> row.cid <> id) !(store.disk.dcreds);
        Ok true
      end
  | Some entry ->
      let* current = credential_active store entry.Credential.integration_id in
      let was_active =
        match current with
        | Some current -> current.Credential.id = id
        | None -> false
      in
      store.disk.dcreds :=
        List.filter (fun row -> row.cid <> id) !(store.disk.dcreds);
      if not was_active then Ok true
      else
        let replacement =
          List.filter
            (fun row ->
              row.cintegration = Some entry.Credential.integration_id)
            !(store.disk.dcreds)
          |> List.sort (fun a b ->
                 let by_created = Int64.compare b.ccreated a.ccreated in
                 if by_created <> 0 then by_created
                 else String.compare b.cid a.cid)
        in
        (match replacement with
         | row :: _ ->
             set_cred_active store entry.Credential.integration_id row.cid;
             Ok true
         | [] -> Ok true)

(* --- driver mirror surface --- *)

module Mirror = struct
  let disk = disk_of_path
  let set_tables path tables = (disk path).dtables := tables
  let set_journal path ids = (disk path).djournal := ids
  let set_drizzle_names path names = (disk path).ddrizzle := Drizzle_names names
  let set_drizzle_created path entries =
    (disk path).ddrizzle := Drizzle_created entries

  let set_file_state path state = (disk path).dfile := state
  let set_fail_tags path tags = (disk path).dfail_tags := tags
  let set_fail_migrations path ids = (disk path).dfail_migrations := ids
  let set_fail_open path flag = (disk path).dfail_open := flag

  let set_auth path filepath content =
    let disk = disk path in
    disk.dauth :=
      (match content with
       | Some content -> (filepath, content) :: List.filter (fun (p, _) -> p <> filepath) !(disk.dauth)
       | None -> List.filter (fun (p, _) -> p <> filepath) !(disk.dauth))

  let set_kv path key value =
    let disk = disk path in
    disk.dkv :=
      (key, value) :: List.filter (fun (k, _) -> k <> key) !(disk.dkv)

  let add_cred path ~id ~integration ~label ~value ~active ~created =
    let disk = disk path in
    disk.dcred_seq := !(disk.dcred_seq) + 1;
    disk.dcreds :=
      !(disk.dcreds)
      @ [
          {
            cid = id;
            cintegration = integration;
            clabel = label;
            cvalue = value;
            cactive = active;
            ccreated = created;
            cseq = !(disk.dcred_seq);
          };
        ]

  let add_session path row =
    let disk = disk path in
    disk.dsessions := !(disk.dsessions) @ [ row ]

  let session_row ~id ~parent ~project ~directory ~workspace ~path ~slug
      ~version ~title ~agent ~model ~created ~updated ~archived ~msgs =
    {
      sid = id;
      sparent = parent;
      sproject = project;
      sdirectory = directory;
      sworkspace = workspace;
      spath = path;
      sslug = slug;
      sversion = version;
      stitle = title;
      sagent = agent;
      smodel = model;
      screated = created;
      supdated = updated;
      sarchived = archived;
      smsgs = msgs;
    }

  let update_session path id f =
    let disk = disk path in
    disk.dsessions :=
      List.map (fun row -> if row.sid = id then f row else row) !(disk.dsessions)

  let delete_session path id =
    let disk = disk path in
    disk.dsessions := List.filter (fun row -> row.sid <> id) !(disk.dsessions)

  let clear_log path = (disk path).dlog := []
  let log path = !((disk path).dlog)
  let tables path = !((disk path).dtables)
  let journal path = !((disk path).djournal)
  let creds path = !((disk path).dcreds)
  let sessions path = !((disk path).dsessions)
  let projects path = !((disk path).dprojects)
  let kv path = !((disk path).dkv)
  let instr path = !((disk path).dinstr)
  let file_state path = !((disk path).dfile)
  let drizzle path = !((disk path).ddrizzle)
  let auth_file store filepath = List.assoc_opt filepath !(store.disk.dauth)

  let cred_exists_integration store integration_id =
    List.exists
      (fun row -> row.cintegration = Some integration_id)
      !(store.disk.dcreds)

  let insert_cred_raw store ~id ~integration ~label ~value ~created =
    let disk = store.disk in
    disk.dcred_seq := !(disk.dcred_seq) + 1;
    disk.dcreds :=
      !(disk.dcreds)
      @ [
          {
            cid = id;
            cintegration = Some integration;
            clabel = label;
            cvalue = value;
            cactive = None;
            ccreated = created;
            cseq = !(disk.dcred_seq);
          };
        ]

  let kv_get store key = List.assoc_opt key !(store.disk.dkv)

  let kv_set store key value =
    let disk = store.disk in
    disk.dkv := (key, value) :: List.filter (fun (k, _) -> k <> key) !(disk.dkv)
end
