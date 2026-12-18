(* VideoGeneration service (core/src/video-generation.ts): each job
   is a kv record under [video:<id>] written once the provider
   accepted it, so a restart resumes polling. One server per
   database polls and downloads: the holder of the [video-leader]
   lease (TTL 1min). Every 5s each server drops records 24h after
   their job finished (a running job counts as finished at its 2h
   deadline); finished videos are blobs and stay until deleted.
   The provider's remote id never leaves this service. *)

let prefix = "video:"
let leader_key = "video-leader"
let leader_ttl_ms = 60_000
let poll_interval_s = 5.0
let deadline_ms = 2 * 60 * 60 * 1000
let retention_ms = 24 * 60 * 60 * 1000
let unsupported_message = "Video generation is not supported in this runtime"

(* Download failures worth another try (2 retries, exponential 1s). *)
let retryable_reason = function
  | "provider" | "overloaded" | "rate_limit" -> true
  | _ -> false

type record =
  | Running of {
      remote : string;
      session_id : string option;
      name : string option;
      model : Json.t;
      location : Json.t;
      created : int;
    }
  | Completed of {
      blobs : string list;
      finished : int;
      model : Json.t;
      location : Json.t;
      created : int;
    }
  | Error_record of {
      reason : string;
      error : string;
      finished : int;
      model : Json.t;
      location : Json.t;
      created : int;
    }

let created_of = function
  | Running r -> r.created
  | Completed r -> r.created
  | Error_record r -> r.created

let model_of = function
  | Running r -> r.model
  | Completed r -> r.model
  | Error_record r -> r.model

let location_of = function
  | Running r -> r.location
  | Completed r -> r.location
  | Error_record r -> r.location

(* A job that never recorded finishing is treated as finished at
   its deadline. *)
let expired record now =
  let finished =
    match record with
    | Running r -> r.created + deadline_ms
    | Completed r -> r.finished
    | Error_record r -> r.finished
  in
  finished + retention_ms <= now

let encode record =
  let fields model location created =
    [
      ("model", model);
      ("location", location);
      ("created", Json.Number (string_of_int created));
    ]
  in
  match record with
  | Running r ->
      Json.Object
        ([
           ("status", Json.String "running");
           ("remote", Json.String r.remote);
         ]
        @ (match r.session_id with
           | Some id -> [ ("sessionID", Json.String id) ]
           | None -> [])
        @ (match r.name with
           | Some name -> [ ("name", Json.String name) ]
           | None -> [])
        @ fields r.model r.location r.created)
  | Completed r ->
      Json.Object
        ([
           ("status", Json.String "completed");
           ("blobs", Json.Array (List.map (fun id -> Json.String id) r.blobs));
           ("finished", Json.Number (string_of_int r.finished));
         ]
        @ fields r.model r.location r.created)
  | Error_record r ->
      Json.Object
        ([
           ("status", Json.String "error");
           ("reason", Json.String r.reason);
           ("error", Json.String r.error);
           ("finished", Json.Number (string_of_int r.finished));
         ]
        @ fields r.model r.location r.created)

let decode json =
  let string name =
    match Json.find name json with
    | Some (Json.String value) -> Some value
    | _ -> None
  in
  let int name =
    match Json.find name json with
    | Some value -> Option.map int_of_float (Json.as_float value)
    | None -> None
  in
  match (string "status", Json.find "model" json, Json.find "location" json, int "created") with
  | Some "running", Some model, Some location, Some created -> (
      match string "remote" with
      | Some remote ->
          Some
            (Running
               {
                 remote;
                 session_id = string "sessionID";
                 name = string "name";
                 model;
                 location;
                 created;
               })
      | None -> None)
  | Some "completed", Some model, Some location, Some created -> (
      match (Json.find "blobs" json, int "finished") with
      | Some (Json.Array items), Some finished ->
          let blobs =
            List.filter_map
              (function Json.String id -> Some id | _ -> None)
              items
          in
          if List.length blobs = List.length items then
            Some (Completed { blobs; finished; model; location; created })
          else None
      | _ -> None)
  | Some "error", Some model, Some location, Some created -> (
      match (string "reason", string "error", int "finished") with
      | Some reason, Some error, Some finished ->
          Some
            (Error_record { reason; error; finished; model; location; created })
      | _ -> None)
  | _ -> None

(* Where the job's [index]th video is saved: the path itself for
   the first, then [cat-1.mp4], [cat-2.mp4], ... (win32 extname
   for drive/UNC paths, posix for absolute, host otherwise). *)
let video_path file index =
  if index = 0 then file
  else
    let windows =
      let len = String.length file in
      (len >= 3
       && ((file.[0] >= 'A' && file.[0] <= 'Z')
          || (file.[0] >= 'a' && file.[0] <= 'z'))
       && file.[1] = ':'
       && (file.[2] = '\\' || file.[2] = '/'))
      || (len >= 2 && file.[0] = '\\' && file.[1] = '\\')
      || (len >= 2 && file.[0] = '/' && file.[1] = '/')
    in
    let extension =
      if windows then
        (* path.win32.extname: last dot after last separator *)
        let rec last_sep i =
          if i < 0 then -1
          else if file.[i] = '\\' || file.[i] = '/' then i
          else last_sep (i - 1)
        in
        let sep = last_sep (String.length file - 1) in
        let base =
          String.sub file (sep + 1) (String.length file - sep - 1)
        in
        if base = "." || base = ".." then ""
        else
          match String.rindex_opt base '.' with
          | Some 0 -> ""
          | Some dot -> String.sub base dot (String.length base - dot)
          | None -> ""
      else Filename.extension file
    in
    String.sub file 0 (String.length file - String.length extension)
    ^ Printf.sprintf "-%d" index ^ extension

(* formatVideoMessage / toJobProgress over a running status'
   progress fields (queue/refining/rendered/window/step/phase). *)
type progress_fields = {
  queue_position : float option;
  queue_wait_seconds : float option;
  phase : string option;
  refine_step : float option;
  refine_total : float option;
  rendered_seconds : float option;
  window : float option;
  total_windows : float option;
  step : float option;
  total_steps : float option;
  progress : float option;
  eta_seconds : float option;
  preview_urls : string list;
}

let empty_progress =
  {
    queue_position = None;
    queue_wait_seconds = None;
    phase = None;
    refine_step = None;
    refine_total = None;
    rendered_seconds = None;
    window = None;
    total_windows = None;
    step = None;
    total_steps = None;
    progress = None;
    eta_seconds = None;
    preview_urls = [];
  }

let round value = int_of_float (Float.round value)

let format_video_message (status : progress_fields) =
  match status.queue_position with
  | Some position when position > 0. ->
      let parts = [ Printf.sprintf "Queued (#%d)" (round position) ] in
      let parts =
        match status.queue_wait_seconds with
        | Some wait when wait > 0. ->
            parts @ [ Printf.sprintf "~%ds wait" (round wait) ]
        | _ -> parts
      in
      Some (String.concat " \xc2\xb7 " parts)
  | _ ->
      let refining =
        match status.phase with
        | Some phase -> String.lowercase_ascii phase = "refining"
        | None -> false
      in
      if refining then
        match (status.refine_step, status.refine_total) with
        | Some step, Some total ->
            Some
              (Printf.sprintf "Refining %d of %d" (round step) (round total))
        | _ -> Some "Refining"
      else
        let parts = [] in
        let parts =
          match status.rendered_seconds with
          | Some rendered ->
              parts @ [ Printf.sprintf "%ds rendered" (round rendered) ]
          | None -> parts
        in
        let parts =
          match (status.window, status.total_windows) with
          | Some window, Some total ->
              parts
              @ [ Printf.sprintf "Window %d/%d" (round window) (round total) ]
          | _ -> parts
        in
        let parts =
          match (status.step, status.total_steps) with
          | Some step, Some total when total > 0. ->
              parts
              @ [ Printf.sprintf "Step %d/%d" (round step) (round total) ]
          | _ -> parts
        in
        if parts <> [] then Some (String.concat " \xc2\xb7 " parts)
        else
          match status.phase with
          | Some phase when phase <> "" ->
              Some
                (String.make 1 (Char.uppercase_ascii phase.[0])
                ^ String.sub phase 1 (String.length phase - 1))
          | _ -> None

let to_job_progress (status : progress_fields) : Json.t option =
  let queued =
    match status.queue_position with Some p -> p > 0. | None -> false
  in
  let refining =
    match status.phase with
    | Some phase -> String.lowercase_ascii phase = "refining"
    | None -> false
  in
  let progress, total =
    match status.progress with
    | Some _ as progress -> (progress, None)
    | None ->
        if refining then
          match (status.refine_step, status.refine_total) with
          | Some step, Some total when total > 0. -> (Some step, Some total)
          | _ -> (None, None)
        else
          match (status.window, status.total_windows) with
          | Some window, Some total when total > 0. ->
              (Some window, Some total)
          | _ -> (
              match (status.step, status.total_steps) with
              | Some step, Some total when total > 0. ->
                  (Some step, Some total)
              | _ -> (None, None))
  in
  let number name = function
    | Some value -> [ (name, Json.Number (Printf.sprintf "%g" value)) ]
    | None -> []
  in
  let fields =
    number "progress" progress @ number "total" total
    @ (match format_video_message status with
       | Some message -> [ ("message", Json.String message) ]
       | None -> [])
    @ (match
         match status.phase with
         | Some _ as phase -> phase
         | None -> if queued then Some "queued" else None
       with
       | Some phase -> [ ("phase", Json.String phase) ]
       | None -> [])
    @ number "etaSeconds" status.eta_seconds
    @
    if status.preview_urls = [] then []
    else
      [
        ( "previews",
          Json.Array (List.map (fun url -> Json.String url) status.preview_urls)
        );
      ]
  in
  if fields = [] then None else Some (Json.Object fields)

(* ---------- blob storage (blob-store.ts over blob_v2) ---------- *)

let blob_kind_of_mime mime =
  let has prefix =
    String.length mime >= String.length prefix
    && String.sub mime 0 (String.length prefix) = prefix
  in
  if has "image/" then "image"
  else if has "video/" then "video"
  else if has "audio/" then "audio"
  else "file"

let mkdir_p dir =
  let rec go path =
    if path <> "/" && path <> "." && path <> "" && not (Sys.file_exists path)
    then begin
      go (Filename.dirname path);
      Unix.mkdir path 0o700
    end
  in
  go dir

type service = {
  db : Sqlite_store.t;
  blob_dir : string;
  owner : string;
  mutex : Mutex.t;
  checking : (string, unit) Hashtbl.t;
  mutable polling : bool;
  mutable wake : bool;
}

let make_service ~db ~blob_dir =
  {
    db;
    blob_dir;
    owner =
      Printf.sprintf "%d-%d-%d" (Unix.getpid ())
        (int_of_float (Unix.gettimeofday () *. 1000.))
        (Random.int 1_000_000_000);
    mutex = Mutex.create ();
    checking = Hashtbl.create 8;
    polling = false;
    wake = false;
  }

let blob_file service hash = Filename.concat service.blob_dir hash

let write_blob service ?session_id ?name ?duration_ms ~mime bytes =
  let hash = Provider_bedrock.sha256_hex bytes in
  mkdir_p service.blob_dir;
  let path = blob_file service hash in
  if not (Sys.file_exists path) then begin
    let channel = open_out_bin path in
    output_string channel bytes;
    close_out channel
  end;
  let id = "blob_" ^ Message.Identifier.descending () in
  let now = Int64.to_int (Sqlite_store.now_ms ()) in
  ignore
    (Sqlite_store.exec service.db
       ("INSERT OR REPLACE INTO blob_v2 (id, session_id, hash, mime, \
         bytes, name, width, height, duration_ms, metadata, \
         time_created, time_updated) VALUES ("
       ^ String.concat ", "
           [
             Sqlite_store.sql_text id;
             Sqlite_store.sql_text_opt session_id;
             Sqlite_store.sql_text hash;
             Sqlite_store.sql_text mime;
             string_of_int (String.length bytes);
             Sqlite_store.sql_text_opt name;
             "NULL";
             "NULL";
             (match duration_ms with
              | Some ms -> string_of_int ms
              | None -> "NULL");
             "NULL";
             string_of_int now;
             string_of_int now;
           ]
       ^ ");"));
  id

let blob_info service id =
  match
    Sqlite_store.query_one service.db
      [
        "session_id"; "hash"; "mime"; "bytes"; "name"; "width"; "height";
        "duration_ms"; "metadata"; "time_created"; "time_updated";
      ]
      ("FROM blob_v2 WHERE id = " ^ Sqlite_store.sql_text id)
  with
  | Ok
      (Some
         [
           session_id; Some hash; Some mime; Some bytes; name; width; height;
           duration_ms; metadata; Some created; Some updated;
         ]) ->
      if not (Sys.file_exists (blob_file service hash)) then None
      else
        Some
          (Json.Object
             ([
                ("type", Json.String (blob_kind_of_mime mime));
                ("id", Json.String id);
              ]
             @ (match session_id with
                | Some session_id -> [ ("sessionID", Json.String session_id) ]
                | None -> [])
             @ [
                 ("mime", Json.String mime);
                 ("bytes", Json.Number bytes);
               ]
             @ (match name with
                | Some name -> [ ("name", Json.String name) ]
                | None -> [])
             @ (match metadata with
                | Some raw -> (
                    match Json.parse raw with
                    | Ok value -> [ ("metadata", value) ]
                    | Error _ -> [])
                | None -> [])
             @ [
                 ( "time",
                   Json.Object
                     [
                       ("created", Json.Number created);
                       ("updated", Json.Number updated);
                     ] );
               ]
             @ (match (width, height) with
                | Some width, Some height ->
                    [
                      ( "size",
                        Json.Object
                          [
                            ("width", Json.Number width);
                            ("height", Json.Number height);
                          ] );
                    ]
                | _ -> [])
             @
             match duration_ms with
             | Some duration -> [ ("durationMs", Json.Number duration) ]
             | None -> []))
  | _ -> None

let blob_bytes service id =
  match
    Sqlite_store.query_one service.db [ "hash" ]
      ("FROM blob_v2 WHERE id = " ^ Sqlite_store.sql_text id)
  with
  | Ok (Some [ Some hash ]) -> (
      let path = blob_file service hash in
      try
        let channel = open_in_bin path in
        let bytes = really_input_string channel (in_channel_length channel) in
        close_in channel;
        Some bytes
      with Sys_error _ | End_of_file -> None)
  | _ -> None

let remove_blob service id =
  let hash =
    match
      Sqlite_store.query_one service.db [ "hash" ]
        ("FROM blob_v2 WHERE id = " ^ Sqlite_store.sql_text id)
    with
    | Ok (Some [ Some hash ]) -> Some hash
    | _ -> None
  in
  ignore
    (Sqlite_store.exec service.db
       ("DELETE FROM blob_v2 WHERE id = " ^ Sqlite_store.sql_text id ^ ";"));
  match hash with
  | Some hash -> (
      match
        Sqlite_store.query_one service.db [ "count(*)" ]
          ("FROM blob_v2 WHERE hash = " ^ Sqlite_store.sql_text hash)
      with
      | Ok (Some [ Some "0" ]) ->
          (try Sys.remove (blob_file service hash) with Sys_error _ -> ())
      | _ -> ())
  | None -> ()

(* ---------- records ---------- *)

let load service id =
  match Kv.get service.db (prefix ^ id) with
  | Some json -> decode json
  | None -> None

let store service id record = Kv.set service.db (prefix ^ id) (encode record)

let remove_record service id = Kv.remove service.db (prefix ^ id)

type outcome =
  | Completed_outcome of string list
  | Error_outcome of string * string

(* Writes the outcome only if the job is still running; one
   cancelled meanwhile keeps its record and drops what this server
   downloaded. Returns whether the write landed. *)
let finish service id (job : record) outcome now =
  let record =
    match outcome with
    | Completed_outcome blobs ->
        Completed
          {
            blobs;
            finished = now;
            model = model_of job;
            location = location_of job;
            created = created_of job;
          }
    | Error_outcome (reason, error) ->
        Error_record
          {
            reason;
            error;
            finished = now;
            model = model_of job;
            location = location_of job;
            created = created_of job;
          }
  in
  let updated =
    match
      Sqlite_store.exec service.db
        ("UPDATE kv SET value = "
        ^ Sqlite_store.sql_text (Json.to_string (encode record))
        ^ ", time_updated = " ^ string_of_int now ^ " WHERE key = "
        ^ Sqlite_store.sql_text (prefix ^ id)
        ^ " AND json_extract(value, '$.status') = 'running' RETURNING key;")
    with
    | Ok lines -> List.exists (fun line -> String.trim line <> "") lines
    | Error _ -> false
  in
  if (not updated) && match outcome with Completed_outcome _ -> true | _ -> false
  then
    (match outcome with
     | Completed_outcome blobs ->
         List.iter (remove_blob service) blobs
     | Error_outcome _ -> ());
  updated

(* Public job shape (schema/generate.ts VideoJob): running, error
   with reason, or completed with blob infos (deleted blobs
   dropped; all gone is NotFound). *)
let public_job service id now =
  match load service id with
  | None -> None
  | Some record when expired record now -> None
  | Some (Running _) ->
      Some
        (Json.Object
           [ ("id", Json.String id); ("status", Json.String "running") ])
  | Some (Error_record r) ->
      Some
        (Json.Object
           [
             ("id", Json.String id);
             ("status", Json.String "error");
             ("reason", Json.String r.reason);
             ("error", Json.String r.error);
           ])
  | Some (Completed r) ->
      let infos = List.filter_map (blob_info service) r.blobs in
      if infos = [] then None
      else
        Some
          (Json.Object
             [
               ("id", Json.String id);
               ("status", Json.String "completed");
               ("blobs", Json.Array infos);
             ])

(* ---------- polling ---------- *)

type downloaded = {
  bytes : string;
  mime : string;
  duration_ms : int option;
}

type provider_status =
  | Status_running of progress_fields
  | Status_completed
  | Status_failed of string
  | Status_other of string

type callbacks = {
  status : id:string -> record -> (provider_status, string) result;
  (* Download every video, all or nothing; error is
     (reason, message) for the retryable-reason check. *)
  download :
    id:string -> record -> (downloaded list, string * string) result;
  cancel : id:string -> record -> unit;
  progress : id:string -> Json.t -> unit;
}

let check service callbacks ~retry_delay_s id now =
  match load service id with
  | Some (Running r as job) ->
      if now >= r.created + deadline_ms then
        ignore
          (finish service id job
             (Error_outcome
                ( "unknown",
                  "The provider had no result 2h after submission" ))
             now)
      else
        (* A status read that fails is tried again at the next
           check: the provider may be briefly unavailable. *)
        let status =
          match callbacks.status ~id job with
          | Ok status -> status
          | Error _ -> Status_running empty_progress
        in
        (match status with
         | Status_running fields -> (
             match to_job_progress fields with
             | Some progress -> callbacks.progress ~id progress
             | None -> ())
         | Status_failed message ->
             ignore
               (finish service id job
                  (Error_outcome ("failed", message))
                  now)
         | Status_other other ->
             ignore
               (finish service id job
                  (Error_outcome
                     ( other,
                       Printf.sprintf "The provider reported the job as %s"
                         other ))
                  now)
         | Status_completed ->
             let rec attempt retries_left delay =
               match callbacks.download ~id job with
               | Ok videos -> Ok videos
               | Error (reason, _message)
                 when retries_left > 0 && retryable_reason reason ->
                   if delay > 0. then Thread.delay delay;
                   attempt (retries_left - 1) (delay *. 2.)
               | Error (_reason, message) -> Error message
             in
             let outcome =
               match attempt 2 retry_delay_s with
               | Error message -> Error_outcome ("failed", message)
               | Ok videos ->
                   (* All or nothing: a job never reports only some
                      of its videos; an empty video fails it. *)
                   let written = ref [] in
                   let failure = ref None in
                   List.iteri
                     (fun index video ->
                       if !failure = None then
                         if video.bytes = "" then
                           failure :=
                             Some "The provider returned an empty video"
                         else
                           let blob =
                             write_blob service ?session_id:r.session_id
                               ?name:
                                 (Option.map
                                    (fun name -> video_path name index)
                                    r.name)
                               ?duration_ms:video.duration_ms ~mime:video.mime
                               video.bytes
                           in
                           written := !written @ [ blob ])
                     videos;
                   (match !failure with
                    | Some message ->
                        List.iter (remove_blob service) !written;
                        Error_outcome ("failed", message)
                    | None -> Completed_outcome !written)
             in
             ignore (finish service id job outcome now))
  | _ -> ()

(* Records that can't be read are removed with the expired ones. A
   claim that fails counts as not leading, so two servers never
   poll at once. *)
let tick service callbacks ~retry_delay_s now =
  let rows = Kv.scan_all service.db ~limit:500. prefix in
  let running =
    List.filter_map
      (fun (entry : Kv.entry) ->
        let id =
          String.sub entry.key (String.length prefix)
            (String.length entry.key - String.length prefix)
        in
        match decode entry.value with
        | None ->
            Kv.remove service.db entry.key;
            None
        | Some record when expired record now ->
            Kv.remove service.db entry.key;
            None
        | Some (Running _) -> Some id
        | Some _ -> None)
      rows
  in
  let leading =
    running <> []
    &&
    let lease =
      Kv.Leader_lease.make service.db ~key:leader_key ~owner:service.owner
        ~ttl:leader_ttl_ms
    in
    Kv.Leader_lease.claim lease now
  in
  if leading then
    List.iter
      (fun id ->
        let fresh =
          Mutex.lock service.mutex;
          let fresh = not (Hashtbl.mem service.checking id) in
          if fresh then Hashtbl.replace service.checking id ();
          Mutex.unlock service.mutex;
          fresh
        in
        if fresh then
          ignore
            (Thread.create
               (fun () ->
                 (try check service callbacks ~retry_delay_s id now
                  with _ -> ());
                 Mutex.lock service.mutex;
                 Hashtbl.remove service.checking id;
                 Mutex.unlock service.mutex)
               ()))
      running

let wake service =
  Mutex.lock service.mutex;
  service.wake <- true;
  Mutex.unlock service.mutex

let start_polling service callbacks ~retry_delay_s ~now_ms =
  Mutex.lock service.mutex;
  let start = not service.polling in
  if start then service.polling <- true;
  Mutex.unlock service.mutex;
  if start then
    ignore
      (Thread.create
         (fun () ->
           while true do
             (try tick service callbacks ~retry_delay_s (now_ms ())
              with _ -> ());
             let rec wait waited =
               Mutex.lock service.mutex;
               let wake = service.wake in
               service.wake <- false;
               Mutex.unlock service.mutex;
               if wake || waited >= poll_interval_s then ()
               else begin
                 Thread.delay 0.1;
                 wait (waited +. 0.1)
               end
             in
             wait 0.
           done)
         ())

(* cancel: recorded cancelled first, the running check stops, and
   the provider cancel is best-effort forked. *)
let cancel service callbacks id now =
  match load service id with
  | None -> false
  | Some (Running _ as job) ->
      ignore
        (finish service id job
           (Error_outcome
              ("cancelled", "The video generation was cancelled"))
           now);
      Mutex.lock service.mutex;
      Hashtbl.remove service.checking id;
      Mutex.unlock service.mutex;
      ignore
        (Thread.create
           (fun () -> try callbacks.cancel ~id job with _ -> ())
           ());
      true
  | Some _ -> true
