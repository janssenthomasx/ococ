(* Generic blob store, aligned with opencode
   packages/core/src/blob-store.ts: every blob is a file under
   <data>/blobs/<sha256>, shared by blobs with the same bytes and
   read-only (0o400); blob_v2 holds one row per blob. Writes land
   in <id>.part (0o600), fsync, then publish by rename inside the
   same transaction as the row insert; a failed write leaves no
   blob and no file. Remove checks blob_ref_v2 in the same write
   transaction (InUse), list paginates by (time_created, id)
   anchor cursors carrying their filter, and released hashes are
   reclaimed only once no row names them. *)

type error =
  | Not_found of string
  | In_use of string
  | Invalid_cursor
  | Unavailable of string

let error_message = function
  | Not_found id -> "Blob not found: " ^ id
  | In_use id -> "Blob " ^ id ^ " is still referenced by a session"
  | Invalid_cursor -> "Invalid cursor"
  | Unavailable message -> message

let is_hash value =
  String.length value = 64
  && String.for_all
       (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))
       value

(* BlobStore.ID: blob_ + 12 hex + 14 alphanumerics. *)
let is_id value =
  String.length value = 5 + 12 + 14
  && String.sub value 0 5 = "blob_"
  && String.for_all
       (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))
       (String.sub value 5 12)
  &&
  let alnum c =
    (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
  in
  String.for_all alnum (String.sub value 17 14)

let create_id () = "blob_" ^ Message.Identifier.descending ()

let mkdir_p dir =
  let rec go path =
    if path <> "/" && path <> "." && path <> "" && not (Sys.file_exists path)
    then begin
      go (Filename.dirname path);
      try Unix.mkdir path 0o700 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  go dir

let path dir hash = Filename.concat dir hash

(* Stored files are read-only; Windows won't delete or replace a
   read-only file, so it is made writable again first. *)
let unlink target =
  (try Unix.chmod target 0o600 with _ -> ());
  try Sys.remove target with _ -> ()

(* A file already there has the same bytes, so the new one is
   dropped rather than renamed over it; that includes losing a
   race to another write of the same bytes. *)
let publish dir part hash =
  let target = path dir hash in
  if Sys.file_exists target then begin
    unlink part;
    Ok ()
  end
  else begin
    (try Unix.chmod part 0o400 with _ -> ());
    try
      Unix.rename part target;
      Ok ()
    with Unix.Unix_error (_, message, _) ->
      if Sys.file_exists target then begin
        unlink part;
        Ok ()
      end
      else Error message
  end

(* Write [bytes] to [part] (0o600, exclusive) and fsync before
   returning, mirroring handle.writeAll + handle.sync. *)
let write_part part bytes =
  let fd =
    Unix.openfile part [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] 0o600
  in
  Fun.protect
    ~finally:(fun () -> try Unix.close fd with _ -> ())
    (fun () ->
      let rec loop offset =
        if offset < String.length bytes then
          let written =
            Unix.write_substring fd bytes offset (String.length bytes - offset)
          in
          loop (offset + written)
      in
      loop 0;
      Unix.fsync fd)

let unavailable id cause =
  Unavailable (Printf.sprintf "Could not store blob %s: %s" id cause)

(* BlobStore.stage: make sure the bytes are on disk under their
   hash, without adding a blob row. *)
let stage dir bytes =
  let hash = Provider_bedrock.sha256_hex bytes in
  try
    mkdir_p dir;
    let target = path dir hash in
    if Sys.file_exists target then begin
      (* Files stored before they were made read-only become so
         here, before a session hands their path out. *)
      (try Unix.chmod target 0o400 with _ -> ());
      Ok hash
    end
    else begin
      let part = Filename.concat dir (create_id () ^ ".part") in
      (match
         try
           write_part part bytes;
           publish dir part hash
         with
         | Unix.Unix_error (_, message, _) -> Error message
         | Sys_error message -> Error message
       with
      | Ok () -> Ok hash
      | Error message ->
          unlink part;
          Error
            (Unavailable
               (Printf.sprintf "Could not store blob bytes %s: %s" hash
                  message)))
    end
  with
  | Unix.Unix_error (_, message, _) ->
      Error
        (Unavailable
           (Printf.sprintf "Could not store blob bytes %s: %s" hash message))
  | Sys_error message ->
      Error
        (Unavailable
           (Printf.sprintf "Could not store blob bytes %s: %s" hash message))

(* --- rows / Info --- *)

type row = {
  id : string;
  session_id : string option;
  hash : string;
  mime : string;
  bytes : string;
  name : string option;
  width : string option;
  height : string option;
  duration_ms : string option;
  metadata : string option;
  created : string;
  updated : string;
}

let columns =
  [
    "id"; "session_id"; "hash"; "mime"; "bytes"; "name"; "width"; "height";
    "duration_ms"; "metadata"; "time_created"; "time_updated";
  ]

let row_of = function
  | [
      Some id; session_id; Some hash; Some mime; Some bytes; name; width;
      height; duration_ms; metadata; Some created; Some updated;
    ] ->
      Some
        {
          id;
          session_id;
          hash;
          mime;
          bytes;
          name;
          width;
          height;
          duration_ms;
          metadata;
          created;
          updated;
        }
  | _ -> None

let kind_of_mime mime =
  let starts prefix =
    String.length mime >= String.length prefix
    && String.sub mime 0 (String.length prefix) = prefix
  in
  if starts "image/" then "image"
  else if starts "video/" then "video"
  else if starts "audio/" then "audio"
  else "file"

(* toInfo: which facts a blob has depends on its type. *)
let info_of_row row =
  let base =
    [ ("id", Json.String row.id) ]
    @ (match row.session_id with
      | Some session_id -> [ ("sessionID", Json.String session_id) ]
      | None -> [])
    @ [ ("mime", Json.String row.mime); ("bytes", Json.Number row.bytes) ]
    @ (match row.name with
      | Some name -> [ ("name", Json.String name) ]
      | None -> [])
    @ (match row.metadata with
      | Some raw -> (
          match Json.parse raw with
          | Ok value -> [ ("metadata", value) ]
          | Error _ -> [])
      | None -> [])
    @ [
        ( "time",
          Json.Object
            [
              ("created", Json.Number row.created);
              ("updated", Json.Number row.updated);
            ] );
      ]
  in
  let size =
    match (row.width, row.height) with
    | Some width, Some height ->
        [
          ( "size",
            Json.Object
              [ ("width", Json.Number width); ("height", Json.Number height) ]
          );
        ]
    | _ -> []
  in
  let duration =
    match row.duration_ms with
    | Some duration -> [ ("durationMs", Json.Number duration) ]
    | None -> []
  in
  let kind = kind_of_mime row.mime in
  let extra =
    match kind with
    | "image" -> size
    | "video" -> size @ duration
    | "audio" -> duration
    | _ -> []
  in
  Json.Object ((("type", Json.String kind) :: base) @ extra)

let find_row db id =
  match
    Sqlite_store.query_one db columns
      ("FROM blob_v2 WHERE id = " ^ Sqlite_store.sql_text id)
  with
  | Ok (Some fields) -> row_of fields
  | _ -> None

let get db id =
  match find_row db id with
  | Some row -> Ok (info_of_row row)
  | None -> Error (Not_found id)

(* --- write --- *)

let write db dir ?session_id ?name ?mime bytes =
  let id = create_id () in
  let part = Filename.concat dir (id ^ ".part") in
  let cleanup () = unlink part in
  try
    mkdir_p dir;
    write_part part bytes;
    let hash = Provider_bedrock.sha256_hex bytes in
    let head =
      String.sub bytes 0 (min 64 (String.length bytes))
    in
    (* The type read from the first bytes wins over the claimed. *)
    let mime =
      match Mime.detect_media_type head with
      | Some detected -> detected
      | None -> Option.value mime ~default:"application/octet-stream"
    in
    let now = Int64.to_int (Sqlite_store.now_ms ()) in
    let row =
      {
        id;
        session_id;
        hash;
        mime;
        bytes = string_of_int (String.length bytes);
        name;
        width = None;
        height = None;
        duration_ms = None;
        metadata = None;
        created = string_of_int now;
        updated = string_of_int now;
      }
    in
    (* The row and the file land together. *)
    let landed =
      Sqlite_store.transaction db (fun () ->
          match
            Sqlite_store.exec db
              ("INSERT INTO blob_v2 (id, session_id, hash, mime, bytes, \
                name, width, height, duration_ms, metadata, time_created, \
                time_updated) VALUES ("
              ^ String.concat ", "
                  [
                    Sqlite_store.sql_text id;
                    Sqlite_store.sql_text_opt session_id;
                    Sqlite_store.sql_text hash;
                    Sqlite_store.sql_text mime;
                    row.bytes;
                    Sqlite_store.sql_text_opt name;
                    "NULL";
                    "NULL";
                    "NULL";
                    "NULL";
                    row.created;
                    row.updated;
                  ]
              ^ ");")
          with
          | Ok _ -> publish dir part hash
          | Error _ as error ->
              Error (Sqlite_store.error_to_string (match error with Error e -> e | Ok _ -> assert false)))
    in
    match landed with
    | Ok (Ok ()) -> Ok (info_of_row row)
    | Ok (Error message) ->
        cleanup ();
        Error (unavailable id message)
    | Error error ->
        cleanup ();
        Error (unavailable id (Sqlite_store.error_to_string error))
  with
  | Unix.Unix_error (_, message, _) ->
      cleanup ();
      Error (unavailable id message)
  | Sys_error message ->
      cleanup ();
      Error (unavailable id message)

(* --- list with anchor cursors --- *)

let base64url_encode s =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let rec go i =
    if i < String.length s then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < String.length s then Char.code s.[i + 1] else 0 in
      let c = if i + 2 < String.length s then Char.code s.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      if i + 1 < String.length s then
        Buffer.add_char buf alphabet.[((b land 15) lsl 2) lor (c lsr 6)];
      if i + 2 < String.length s then Buffer.add_char buf alphabet.[c land 63];
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let base64url_decode s =
  let value c =
    match c with
    | 'A' .. 'Z' -> Char.code c - Char.code 'A'
    | 'a' .. 'z' -> Char.code c - Char.code 'a' + 26
    | '0' .. '9' -> Char.code c - Char.code '0' + 52
    | '-' -> 62
    | '_' -> 63
    | _ -> -1
  in
  let n = String.length s in
  if n = 0 || n mod 4 = 1 then None
  else
    let buf = Buffer.create (n * 3 / 4) in
    let rec go i acc bits =
      if i = n then Some (Buffer.contents buf)
      else
        let v = value s.[i] in
        if v < 0 then None
        else
          let acc = (acc lsl 6) lor v and bits = bits + 6 in
          if bits >= 8 then begin
            Buffer.add_char buf (Char.chr ((acc lsr (bits - 8)) land 0xff));
            go (i + 1) acc (bits - 8)
          end
          else go (i + 1) acc bits
    in
    go 0 0 0

type anchor = {
  session_id : string option;
  mime : string option;
  time : string;
  id : string;
  previous : bool;
}

(* ListCursor: base64url of JSON {sessionID?,mime?,time,id,
   direction}; a cursor carries its filter. *)
let cursor_of_anchor anchor =
  let fields =
    (match anchor.session_id with
    | Some session_id -> [ ("sessionID", Json.String session_id) ]
    | None -> [])
    @ (match anchor.mime with
      | Some mime -> [ ("mime", Json.String mime) ]
      | None -> [])
    @ [
        ("time", Json.Number anchor.time);
        ("id", Json.String anchor.id);
        ( "direction",
          Json.String (if anchor.previous then "previous" else "next") );
      ]
  in
  base64url_encode (Json.to_string (Json.Object fields))

let anchor_of_cursor cursor =
  match base64url_decode cursor with
  | None -> Error Invalid_cursor
  | Some text -> (
      match Json.parse text with
      | Error _ -> Error Invalid_cursor
      | Ok json -> (
          let string_field name =
            match Json.find name json with
            | Some (Json.String value) -> Some value
            | _ -> None
          in
          let time =
            match Json.find "time" json with
            | Some (Json.Number value) -> Some value
            | _ -> None
          in
          match (time, string_field "id", string_field "direction") with
          | Some time, Some id, Some direction
            when is_id id
                 && (direction = "previous" || direction = "next")
                 && int_of_string_opt time <> None ->
              Ok
                {
                  session_id = string_field "sessionID";
                  mime = string_field "mime";
                  time;
                  id;
                  previous = direction = "previous";
                }
          | _ -> Error Invalid_cursor))

let list db ?session_id ?mime ?limit ?cursor () =
  let limit = Option.value limit ~default:50 in
  let anchor_result =
    match cursor with
    | None -> Ok None
    | Some cursor -> (
        match anchor_of_cursor cursor with
        | Ok anchor -> Ok (Some anchor)
        | Error _ as error -> error)
  in
  match anchor_result with
  | Error _ as error -> error
  | Ok anchor ->
      let session_id, mime =
        match anchor with
        | Some anchor -> (anchor.session_id, anchor.mime)
        | None -> (session_id, mime)
      in
      let previous =
        match anchor with Some anchor -> anchor.previous | None -> false
      in
      let conditions =
        (match session_id with
        | Some session_id ->
            [ "session_id = " ^ Sqlite_store.sql_text session_id ]
        | None -> [])
        @ (match mime with
          | Some mime ->
              [
                Printf.sprintf "substr(mime, 1, length(%s)) = %s"
                  (Sqlite_store.sql_text mime)
                  (Sqlite_store.sql_text mime);
              ]
          | None -> [])
        @
        match anchor with
        | None -> []
        | Some anchor ->
            let time = Sqlite_store.sql_text anchor.time in
            let id = Sqlite_store.sql_text anchor.id in
            if previous then
              [
                Printf.sprintf
                  "(time_created > CAST(%s AS INTEGER) OR (time_created = \
                   CAST(%s AS INTEGER) AND id < %s))"
                  time time id;
              ]
            else
              [
                Printf.sprintf
                  "(time_created < CAST(%s AS INTEGER) OR (time_created = \
                   CAST(%s AS INTEGER) AND id > %s))"
                  time time id;
              ]
      in
      let where =
        match conditions with
        | [] -> ""
        | _ -> "WHERE " ^ String.concat " AND " conditions ^ " "
      in
      let order =
        if previous then "ORDER BY time_created ASC, id DESC"
        else "ORDER BY time_created DESC, id ASC"
      in
      match
        Sqlite_store.query db columns
          (Printf.sprintf "FROM blob_v2 %s%s LIMIT %d" where order limit)
      with
      | Error error -> Error (Unavailable (Sqlite_store.error_to_string error))
      | Ok rows ->
          let rows = List.filter_map row_of rows in
          let rows = if previous then List.rev rows else rows in
          let cursor_for direction row =
            cursor_of_anchor
              {
                session_id;
                mime;
                time = row.created;
                id = row.id;
                previous = direction;
              }
          in
          let previous_cursor =
            match rows with
            | first :: _ -> Some (cursor_for true first)
            | [] -> None
          in
          let next_cursor =
            match List.rev rows with
            | last :: _ -> Some (cursor_for false last)
            | [] -> None
          in
          Ok (List.map info_of_row rows, previous_cursor, next_cursor)

(* --- content --- *)

(* The bytes, or the given range of them. A missing file is
   NotFound even though the row (and get/list) still answer. *)
let content db dir id ?range () =
  match find_row db id with
  | None -> Error (Not_found id)
  | Some row ->
      if not (is_hash row.hash) then Error (Not_found id)
      else
        let target = path dir row.hash in
        if not (Sys.file_exists target) then Error (Not_found id)
        else
          let offset, length =
            match range with
            | Some (offset, length) -> (offset, length)
            | None -> (0, int_of_string row.bytes)
          in
          try
            let fd = Unix.openfile target [ Unix.O_RDONLY ] 0 in
            Fun.protect
              ~finally:(fun () -> try Unix.close fd with _ -> ())
              (fun () ->
                ignore (Unix.lseek fd offset Unix.SEEK_SET);
                let buf = Bytes.create length in
                let rec loop filled =
                  if filled >= length then filled
                  else
                    let read = Unix.read fd buf filled (length - filled) in
                    if read = 0 then filled else loop (filled + read)
                in
                let filled = loop 0 in
                Ok (row, Bytes.sub_string buf 0 filled))
          with Unix.Unix_error _ -> Error (Not_found id)

(* --- update / remove --- *)

let update db id ?name ?metadata () =
  if name = None && metadata = None then get db id
  else
    match find_row db id with
    | None -> Error (Not_found id)
    | Some _ ->
        let now = Int64.to_int (Sqlite_store.now_ms ()) in
        let assignments =
          (match name with
          | Some name -> [ "name = " ^ Sqlite_store.sql_text name ]
          | None -> [])
          @ (match metadata with
            | Some metadata ->
                [
                  "metadata = "
                  ^ Sqlite_store.sql_text (Json.to_string metadata);
                ]
            | None -> [])
          @ [ "time_updated = " ^ string_of_int now ]
        in
        (match
           Sqlite_store.exec db
             ("UPDATE blob_v2 SET " ^ String.concat ", " assignments
             ^ " WHERE id = " ^ Sqlite_store.sql_text id ^ ";")
         with
        | Ok _ -> get db id
        | Error error ->
            Error (Unavailable (Sqlite_store.error_to_string error)))

(* In one write transaction with the reference check, so a write
   of the same bytes can't land between them and lose its file. *)
let remove db dir id =
  let outcome = ref (Error (Not_found id)) in
  let result =
    Sqlite_store.transaction db (fun () ->
        match
          Sqlite_store.query_one db [ "blob_id" ]
            ("FROM blob_ref_v2 WHERE blob_id = " ^ Sqlite_store.sql_text id
           ^ " LIMIT 1")
        with
        | Ok (Some _) -> outcome := Error (In_use id)
        | _ -> (
            match find_row db id with
            | None -> outcome := Error (Not_found id)
            | Some row -> (
                ignore
                  (Sqlite_store.exec db
                     ("DELETE FROM blob_v2 WHERE id = "
                     ^ Sqlite_store.sql_text id ^ ";"));
                match
                  Sqlite_store.query_one db [ "id" ]
                    ("FROM blob_v2 WHERE hash = "
                    ^ Sqlite_store.sql_text row.hash ^ " LIMIT 1")
                with
                | Ok (Some _) -> outcome := Ok ()
                | _ ->
                    if is_hash row.hash then unlink (path dir row.hash);
                    outcome := Ok ())))
  in
  match result with
  | Ok () -> !outcome
  | Error error -> Error (Unavailable (Sqlite_store.error_to_string error))

(* --- release / reclaim --- *)

let released : (string, unit) Hashtbl.t = Hashtbl.create 16
let released_mutex = Mutex.create ()
let reclaim_thread_started = ref false

let reclaim db dir =
  Mutex.lock released_mutex;
  let hashes = Hashtbl.fold (fun hash () acc -> hash :: acc) released [] in
  Hashtbl.clear released;
  Mutex.unlock released_mutex;
  List.iter
    (fun hash ->
      if is_hash hash then
        let result =
          Sqlite_store.transaction db (fun () ->
              match
                Sqlite_store.query_one db [ "id" ]
                  ("FROM blob_v2 WHERE hash = " ^ Sqlite_store.sql_text hash
                 ^ " LIMIT 1")
              with
              | Ok (Some _) -> ()
              | Ok None -> unlink (path dir hash)
              | Error _ -> raise Exit)
        in
        match result with
        | Ok () -> ()
        | Error _ ->
            (* Tried again on the next pass, such as when the
               database was busy. *)
            Mutex.lock released_mutex;
            Hashtbl.replace released hash ();
            Mutex.unlock released_mutex)
    hashes

(* Hashes whose rows were deleted inside a transaction that may
   still roll back: each file goes shortly after (5s reclaim
   pass), once a fresh transaction finds no row with its hash.
   Only hashes released here are touched, never the whole folder. *)
let release db dir hashes =
  Mutex.lock released_mutex;
  List.iter (fun hash -> Hashtbl.replace released hash ()) hashes;
  let start = not !reclaim_thread_started in
  if start then reclaim_thread_started := true;
  Mutex.unlock released_mutex;
  if start then
    ignore
      (Thread.create
         (fun () ->
           while true do
             Thread.delay 5.0;
             try reclaim db dir with _ -> ()
           done)
         ())

let flush_released db dir = reclaim db dir
